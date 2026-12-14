"""Qualify the pipeline audit, the independent unreachable-statement fixture, the backend
policy revision controls and slice 1's mutation-control waivers against mutated specification,
interface and control modules.

Run with `lake env python3 -B` after building the workspace, under the mutation-controls gate's
time and memory bounds (scripts/checks/compiler/mutation_controls.sh). Each mutant rebuilds the mutated
module and every module the observing files load that imports it, in every library of the
workspace, from Lean's import graph; all mutants of the run share one bounded build pool
(scripts/checks/lib/mutant_build.py). A mutant whose loaded modules are inconsistent, or whose
library does not compile, is a harness error (exit 2) and never counts as a rejection.

The gate checks the working audit. For differential qualification, pass audit files from other
revisions as positional arguments to the same command.

`--shard K/N` (before any audit file) builds and judges only shard K of the N shards `shards`
assigns: each variant to exactly one shard, by its planned module builds, the same partition on
every run of the same tree. CI runs every shard of one N in its own job (`.github/workflows/
lean_action_ci.yml`, "Mutation controls (Lean, shard K of N)"), so no variant is dropped.
"""

from concurrent.futures import ThreadPoolExecutor
import hashlib
import os
from pathlib import Path
import re
import sys
import tempfile
import threading

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "lib"))
from mutant_build import (HarnessError, Measurement, Variant, build_variants, configure, errors,  # noqa: E402
                          harness_main, module_graph, observer_options, run_lean)

# Measured peak resident sets of this leg's Lean processes, each with its Lean thread count and run
# (mutant_build.configure: the largest is the declared peak, the most threads the thread cap).
MEASUREMENTS = [
    Measurement(1638, 1, "x86-64 Linux, CI run 46934101647"),
    Measurement(1818, 1, "x86-64 Linux, CI run 48915650431 (refusal shard 1 of 2)"),
    # The waiver judge (`lean --run waiver_kill.lean`) holds the Lean elaborator's modules beside
    # the control's imports.
    Measurement(2543, 1, "x86-64 Linux, local run 2026-12-12 of waiver_cases (round 9 judge, isolated "
                         "negations and records)"),
]


PIPELINE = Path("Concrete/Interfaces/Pipeline.lean")
AUDIT = Path("scripts/checks/compiler/stage_end_to_end_audit.lean")
LEXER = (
    "def PassFunctions.lexer (passes : PassFunctions grammar language lang profile) : Stage Source LexRefusal TokenStream where\n"
    "  run := passes.lex\n"
    "  kind := .directProof\n"
    "  inputInvariant := Source.WF\n"
    "  outputInvariant stream := stream.parserView.WF ∧ TokensOrdered stream.parserView\n"
    "  success := Lexes\n"
    "  refusal := LexRefuses"
)
LLVM_EMIT = (
    "  | ⟨.llvm, target, maxSlots, maxStack, maxWork⟩, passes =>\n"
    "    { run := emitGuarded (language := language) passes.emit\n"
    "      kind := .namedPremise \"P_print\"\n"
    "      inputInvariant := BIR.WF (language := language)\n"
    "      outputInvariant := fun output => ∃ bir : BIR lang ⟨.llvm, target, maxSlots, maxStack, maxWork⟩, LLVMMetadataMatches bir output\n"
    "      success := fun bir output =>\n"
    "        firstUnsupported (language := language) bir = none ∧\n"
    "        LLVMMetadataMatches bir output\n"
    "      refusal := fun bir failure =>\n"
    "        (LCBInput.trapCapacity < bir.sites.size ∧\n"
    "          failure = .resource (LCBInput.trapCapacityRefusal bir.sites.size)) ∨\n"
    "        (¬ (LCBInput.trapCapacity < bir.sites.size) ∧\n"
    "          ∃ cause, firstUnsupported (language := language) bir = some cause ∧\n"
    "            failure = .unsupportedFeature ⟨.llvm, target, maxSlots, maxStack, maxWork⟩ cause)\n"
    "      trust := P_print (language := language) }"
)
PRINT = "  let source := BIR.Execution (language := language)"
PPRINT_DECL = "def P_print (bir : BIR lang profile) (output : LLVMInput profile) : Prop :="
PPRINT_INLINE_EXAMPLE = (
    "-- Two-module LLVM `P_print` binds `output.packageBytes` (both `.component` and `.launcher`).\n"
    "example {profile : Profile} (bir : BIR (sliceLoweringLanguage slice0) profile)\n"
    "    (out : LLVMInput profile) :\n"
    "    out.packageBytes.component = out.bytesAt .component ∧\n"
    "    out.packageBytes.launcher = out.bytesAt .launcher ∧\n"
    "    (P_print (language := sliceLanguage slice0) bir out →\n"
    "      ProgramSafe (BIR.Execution (language := sliceLanguage slice0)) bir →\n"
    "      ¬ llvmBehaviors (E := (sliceLanguage slice0).operands.Event) out.packageBytes .wrong) :=\n"
    "  ⟨rfl, rfl, fun hp hsafe hwrong => hp hsafe .wrong hwrong⟩"
)
DECODER = "ByteArray → Option UInt8"
WITNESS = f"(fun (decode : {DECODER}) => decode ByteArray.empty ≠ none)"
VIA_ID = f"¬ (id Exists) {WITNESS}"
EXISTS = f"∃ decode : {DECODER}, decode ByteArray.empty ≠ none"
W_U64 = "∃ decode : ByteArray → UInt64, decode output.packageBytes.component = 0"


def lexer(field, value):
    if field == "inputInvariant":
        return LEXER.replace("  inputInvariant := Source.WF", f"  inputInvariant := {value}")
    if field == "success":
        return LEXER.replace("  success := Lexes", f"  success := {value}")
    if field == "trust":
        return LEXER + f"\n  trust := {value}"
    raise ValueError(f"unsupported lexer field {field}")


def llvm_emit_trust(value, kind=None):
    out = LLVM_EMIT.replace("      trust := P_print (language := language) }",
                            f"      trust := {value} }}")
    if kind is not None:
        out = out.replace('      kind := .namedPremise "P_print"', f"      kind := {kind}")
    return out


# The print conjunct makes trust impossible, while the implication makes it vacuous.
# An existential over a relation or model can also hide in a success field.
# Includes live shadow-module controls for ISS-0131 / Codex round-2 counterexamples (4a, 4b, 4c, 5a, 5b).
MUTATIONS = [
    ("ready-id", LEXER, lexer("inputInvariant", f"fun x => Source.WF x ∧ ({VIA_ID})")),
    ("print-conjunct", PRINT, f"  ({VIA_ID}) ∧\n" + PRINT),
    ("print-guard", PRINT, f"  ({VIA_ID}) →\n" + PRINT),
    ("llvm-final-true", LLVM_EMIT, llvm_emit_trust("fun _ _ => True", kind=".directProof")),
    ("success-id-relation", LEXER, lexer("success",
     "fun x y => ¬ (id Exists) (fun (meaning : Source → TokenStream → Prop) => meaning x y)")),
    ("success-id-model", LEXER, lexer("success",
     "fun _ _ => ¬ (id Exists) (fun (model : CoreLanguage) => model = model)")),
    ("ready-option-decoder", LEXER, lexer("inputInvariant",
     f"fun x => Source.WF x ∧ Nonempty ((some ((decode : {DECODER}) → "
     "PLift (decode ByteArray.empty = none))).getD PUnit)")),
    ("ready-exists", LEXER, lexer("inputInvariant",
     f"fun x => Source.WF x ∧ ¬ ({EXISTS})")),
    ("print-exists", PRINT, f"  (({EXISTS}) → False) →\n" + PRINT),
    ("print-let-exists", PRINT, f"  let witness := {EXISTS}\n  (¬ witness) →\n" + PRINT),
    ("print-neg-exists-prop", PRINT,
     f"  let W := {W_U64}\n  ¬ (∃ _ : W, True) →\n" + PRINT),
    ("print-match-decide", PRINT,
     f"  open Classical in\n  let W := {W_U64}\n"
     "  (match decide W with | true => False | false => True) →\n" + PRINT),
    ("print-fn-eq", PRINT,
     "  ((fun d : ByteArray → UInt64 => d output.packageBytes.component) =\n"
     "    (fun _ : ByteArray → UInt64 => (0 : UInt64))) →\n" + PRINT),
    ("print-local-lcb-ns", PPRINT_DECL,
     "private def _root_.LeanCompilerBackend.EvilPrintGuard (bs : ByteArray) : Prop :=\n"
     "  ¬ ∃ decode : ByteArray → UInt64, decode bs = 0\n"
     + PPRINT_DECL + "\n"
     "  _root_.LeanCompilerBackend.EvilPrintGuard output.packageBytes.component →"),
    ("print-custom-lt", PPRINT_DECL,
     "@[instance_reducible] private def evilPrintLT (bs : ByteArray) : LT Unit :=\n"
     "  ⟨fun _ _ => ¬ ∃ decode : ByteArray → UInt64, decode bs = 0⟩\n"
     + PPRINT_DECL + "\n"
     "  @LT.lt Unit (evilPrintLT output.packageBytes.component) () () →"),
    ("success-exists", LEXER, lexer("success",
     "fun x y => (∃ meaning : Source → TokenStream → Prop, meaning x y) → False")),
    ("trust-id", LLVM_EMIT, llvm_emit_trust(f"fun _ _ => {VIA_ID}")),
    ("trust-let", LLVM_EMIT, llvm_emit_trust(f"fun _ _ => let witness := {EXISTS}; ¬ witness")),
    ("trust-projection", LLVM_EMIT, llvm_emit_trust(f"fun _ _ => (True, ¬ ({EXISTS})).2")),
]


def check(path, env):
    """`lean --json` on an observing file, with the options `observer_options` derives for it."""
    return run_lean(["--json", path], env, observer_options(path))


def verdict(audit, env):
    result = check(audit, env)
    if result.returncode == 0:
        return "accepted"
    found = [error for _, error in errors(result.stdout)]
    if result.returncode != 1 or not found or not all(
            "open semantic binder" in error or
            ("unsolved goals" in error and ("FixedTrust" in error or "AllowedTrust" in error))
            for error in found):
        raise HarnessError(f"{audit}: unexpected Lean failure\n{result.stdout}{result.stderr}")
    return "rejected"


def variant(label, roots, graph, path, source, old, new):
    """The workspace with one site of `path` replaced; every module `roots` load that imports it is
    rebuilt against it by `build_variants`."""
    if source.count(old) != 1:
        raise HarnessError(f"{path}: expected one occurrence of {old!r}")
    return Variant(label, roots, {path: source.replace(old, new)}, graph)


class Case:
    """One variant, what to observe once it is built, and how to judge the observation."""

    def __init__(self, variant, observe, judge):
        self.variant, self.observe, self.judge = variant, observe, judge


def built(observe):
    """Observe only a variant that compiled and that Lean would load as built."""
    def run(variant):
        variant.require_built()
        return observe(variant)
    return run


def audit_cases(audits):
    source = PIPELINE.read_text()
    if source.count(PPRINT_INLINE_EXAMPLE) != 1:
        raise HarnessError(f"{PIPELINE}: expected one occurrence of PPRINT_INLINE_EXAMPLE")
    graph = module_graph(audits)
    print("mutation", *(audit.name for audit in audits), sep="\t")
    passing = [("pristine", LEXER, LEXER),
               ("wrapped-true", LEXER, lexer("trust", "fun _ _ => id True"))]
    cases = []
    for label, old, new in [*passing, *MUTATIONS]:
        variant_src = source
        if old in (PRINT, PPRINT_DECL):
            variant_src = variant_src.replace(PPRINT_INLINE_EXAMPLE, "")

        def judge(outcomes, label=label, accepted=(label, old, new) in passing):
            print(label, *outcomes, sep="\t", flush=True)
            if accepted:
                if any(result != "accepted" for result in outcomes):
                    raise SystemExit(f"an audit failed on the {label} pipeline")
            elif outcomes[-1] != "rejected":
                raise SystemExit(f"working audit accepted {label}")

        cases.append(Case(variant(f"audit {label}", audits, graph, PIPELINE, variant_src, old, new),
                          built(lambda v: [verdict(audit, v.env) for audit in audits]), judge))
    return cases


def unreachable_cases():
    spec = Path("ConcreteSpec/Spec/Surface0.lean")
    source = spec.read_text()
    emitter = Path("scripts/checks/compiler/slice0_bir.lean")
    rows = Path("tests/manifest.tsv").read_text().splitlines()
    [row] = [line for line in rows if line.startswith("source_after_return\t")]
    _, path, expectation, _ = row.split("\t")
    path = path.removeprefix("con:")
    old = "| .ret _ _ :: next :: _ => .error (.unreachable next.span)"
    operand = "| .ret _ _ :: .ret (.integer _ _ operand) _ :: _ => .error (.unreachable operand)"
    graph = module_graph([emitter])
    cases = []
    for label, replacement in [("pristine", old), ("operand", operand + "\n    " + old)]:
        def observe(variant):
            output = variant.directory / "output"
            output.mkdir()
            return variant.summary(), run_lean(
                ["--run", emitter, "source", path, path, output, "x86_64-linux", *expectation.split()],
                variant.env, observer_options(emitter))

        def judge(observation, label=label, expected=0 if label == "pristine" else 14):
            rebuilt, result = observation
            if result.returncode != expected or (expected and "spec reports" not in result.stderr):
                raise SystemExit(f"{label}: unexpected fixture result {result.returncode}\n"
                                 f"{result.stdout}{result.stderr}")
            print(f"unreachable fixture ({label}, {rebuilt}): {result.returncode} {result.stderr.strip()}",
                  flush=True)

        cases.append(Case(variant(f"unreachable {label}", [emitter], graph, spec, source, old, replacement),
                          built(observe), judge))
    return cases


def unbuildable_dependent_case(roots, graph, policy, source):
    """Negative control: hiding a definition that a dependent uses (Rules lists
    `BackendPolicy.rules`) leaves a library that does not compile. The pool must report the
    dependent as the variant's failure, which `require_built` turns into a harness error; it is
    never a rejection."""
    site = "def rules : List RuleId :="

    def observe(variant):
        try:
            variant.require_built()
        except HarnessError as stop:
            return str(stop)
        return None

    def judge(message):
        if message is None:
            raise SystemExit("a mutant whose dependents cannot use it built anyway")
        if "a dependent of the changed modules" not in message:
            raise SystemExit(f"an unbuildable dependent was not reported as a harness error:\n{message}")
        print(f"ok   control: harness error: {message.splitlines()[0]}", flush=True)

    return Case(variant("backend unbuildable-dependent", roots, graph, policy, source, site, "private " + site),
                observe, judge)


def backend_policy_cases():
    policy = Path("ConcreteSpec/Spec/BackendPolicy.lean")
    source = policy.read_text()
    targets = [
        (Path("ConcreteChecks/StageInterfaces/BackendPolicyAndLCBJob.lean"), 2),
        (Path("scripts/checks/compiler/rule_registry.lean"), 1),
    ]
    roots = [target for target, _ in targets]
    pristine = "def intWidthRule : RuleId := ⟨``IntWidthSupported, 1⟩"
    mutations = [
        ("pristine", pristine, pristine, None),
        ("intWidthRule-rev-3", pristine,
         "def intWidthRule : RuleId := ⟨``IntWidthSupported, 3⟩", "BackendPolicy.IntWidthSupported"),
        ("operationRule-rev-3", "def operationRule : RuleId := ⟨``OperationSupported, 1⟩",
         "def operationRule : RuleId := ⟨``OperationSupported, 3⟩", "BackendPolicy.OperationSupported"),
        ("storageFormRule-rev-3", "def storageFormRule : RuleId := ⟨``StorageFormSupported, 1⟩",
         "def storageFormRule : RuleId := ⟨``StorageFormSupported, 3⟩", "BackendPolicy.StorageFormSupported"),
        ("callRule-rev-3", "def callRule : RuleId := ⟨``CallSupported, 1⟩",
         "def callRule : RuleId := ⟨``CallSupported, 3⟩", "BackendPolicy.CallSupported"),
    ]
    graph = module_graph(roots)
    cases = [unbuildable_dependent_case(roots, graph, policy, source)]
    for label, old, new, expected_rule in mutations:
        def observe(variant):
            return variant.summary(), [(target, min_errors, check(target, variant.env))
                                       for target, min_errors in targets]

        def judge(observation, label=label, expected_rule=expected_rule):
            rebuilt, results = observation
            for target, min_errors, result in results:
                if expected_rule is None:
                    if result.returncode != 0:
                        raise SystemExit(f"{label} ({target}): pristine check failed\n"
                                         f"{result.stdout}{result.stderr}")
                    print(f"backend policy revision ({label}, {target.name}, {rebuilt}): accepted", flush=True)
                else:
                    found = [error for _, error in errors(result.stdout)]
                    if (result.returncode != 1 or len(found) < min_errors
                            or not all("Tactic `decide` proved that the proposition" in error
                                       and expected_rule in error for error in found)):
                        raise SystemExit(f"{label} ({target}): expected {min_errors}+ decide failures "
                                         f"(rc={result.returncode})\n{result.stdout}{result.stderr}")
                    print(f"backend policy revision ({label}, {target.name}, {rebuilt}): "
                          f"rejected ({len(found)} controls)", flush=True)

        cases.append(Case(variant(f"backend {label}", roots, graph, policy, source, old, new),
                          built(observe), judge))
    return cases


def pinned_proof_case(label, changed, old, new, control, theorem, site=None, diagnostic=(),
                      context=(), adapt=lambda source: source, imports=(), opens=(),
                      counterexample=None):
    """Replay the repository proof and check rejection or an incompatible result."""
    roots = [changed.with_suffix("").as_posix().replace("/", "."), *imports]
    graph = module_graph(roots)
    source = changed.read_text()
    controls = (Path("ConcreteChecks/StageInterfaces") / f"{control}.lean").read_text()
    anchor = f"\ntheorem {theorem}"
    if controls.count(anchor) != 1:
        raise HarnessError(f"{control}: expected exactly one theorem {theorem}")
    proof = controls.split(anchor, 1)[1].split("\n\n", 1)[0]
    lines = [
        *[f"import {root}" for root in roots],
        "",
        "open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface",
        *[f"open {namespace}" for namespace in opens],
        "set_option warningAsError true",
        *[line for line in controls.splitlines() if line.startswith(context)],
    ]
    lines += ["", f"theorem {theorem}{proof}"]
    text = "\n".join(lines) + "\n"
    if counterexample is None:
        sites = [number for number, line in enumerate(text.splitlines(), 1) if line.startswith(site)]
        if len(sites) != 1:
            raise HarnessError(f"{theorem}: expected exactly one proof site {site!r}")
        target, = sites
        mutant_text = text
    else:
        # A counterexample may be derived from the replayed theorem instead of pinned twice.
        original, replacement = counterexample(proof) if callable(counterexample) else counterexample
        if original not in proof:
            raise HarnessError(f"{theorem}: missing counterexample anchor {original!r}")
        mutant_text = text.replace(proof, proof.replace(original, replacement), 1)

    def observe(variant, mutated=False):
        probe = variant.directory / "StageContractProbe.lean"
        probe.write_text(mutant_text if mutated else text)
        return check(probe, variant.env)

    def judge(result, expected):
        if expected == 0:
            if result.returncode != 0:
                raise HarnessError(f"{label}: pristine proof failed\n{result.stdout}{result.stderr}")
            print(f"ok   {label}: pristine proof compiles", flush=True)
            return
        if counterexample is not None:
            if result.returncode != 0:
                raise HarnessError(f"{label}: counterexample proof failed\n{result.stdout}{result.stderr}")
            print(f"ok   {label}: kernel verified the conflicting result", flush=True)
            return
        found = errors(result.stdout)
        if (result.returncode != 1 or len(found) != 1 or found[0][0] != target
                or not found[0][1].startswith(diagnostic[0])
                or not all(fragment in found[0][1] for fragment in diagnostic[1:])):
            raise HarnessError(f"{label}: expected {diagnostic!r} at {theorem}:{target}\n"
                               f"{result.stdout}{result.stderr}")
        print(f"ok   {label}: {theorem} rejected at line {target}", flush=True)

    if source.count(old) != 1:
        raise HarnessError(f"{changed}: expected exactly one mutation site for {label}")
    mutant = Variant(label, roots, {changed: adapt(source.replace(old, new))}, graph)
    return [
        Case(Variant(f"{label} pristine", roots, {}, graph), built(observe),
             lambda result: judge(result, 0)),
        Case(mutant, built(lambda variant: observe(variant, mutated=True)),
             lambda result: judge(result, 1)),
    ]


def stage_failure_cases():
    outcome = "  | .invalidInput _ | .validationFailed .. => .internal"
    resource_outcome = "  | .resource _ | .unsupportedProfile _ | .unsupportedFeature .. | .lcbLinkingUnavailable =>"
    work = (
        "    fun memory r => (∃ b, r = .resource b ∧ b.rule = ⟨``Profile.maxSSAWork, 1⟩ ∧\n"
        "                  b.limit = profile.maxSSAWork ∧ b.limit < b.measured)\n"
        "            ∨ "
    )
    invalid = (
        "(r = .invalidInput ⟨``Memory.SSAResidualChecksSupported, 1⟩ ∧\n"
        "                memory.SSAResidualChecksSupported = false)"
    )
    validation = "(∃ rule site, r = .validationFailed rule site)\n            ∨ "
    clause = work + validation + invalid + ", fun _ _ => True⟩"
    return [
        *pinned_proof_case(
            "resource failure exit class", Path("Concrete/Interfaces/Carriers.lean"),
            resource_outcome,
            "  | .resource _ => .internal\n" + resource_outcome.replace(".resource _ | ", ""),
            "CarrierControls", "resource_incomplete", "  rfl",
            ("Tactic `rfl` failed", "StageFailure.resource", "FailureClass.incomplete")),
        *pinned_proof_case(
            "buildSSA admits work exhaustion", PIPELINE, clause,
            clause.replace(work, "    fun memory r => "),
            "Refusals", "buildSSA_work_refusal", "  change (∃ b : ResourceRefusal",
            ("'change' tactic failed", "StageFailure.validationFailed", ".buildSSA.refusal")),
        *pinned_proof_case(
            "validation failure exit class", Path("Concrete/Interfaces/Carriers.lean"),
            outcome, "  | .invalidInput _ => .internal\n  | .validationFailed .. => .refused",
            "CarrierControls", "validationFailed_internal", "  rfl",
            ("Tactic `rfl` failed", ".refused", ".internal")),
        *pinned_proof_case(
            "buildSSA excludes unrelated invalid input", PIPELINE, clause,
            clause.replace(invalid, "(∃ rule, r = .invalidInput rule)").replace("fun memory r", "fun _ r"),
            "Refusals", "buildSSA_invalidInput_iff", "  change ((∃ b : ResourceRefusal",
            ("'change' tactic failed", "StageFailure.validationFailed", ".buildSSA.refusal")),
    ]


def prove_candidate_dependent_stage(source):
    """Keep the mutant type-correct by proving validation with its stricter account requirement."""
    replacements = [
        (
            "  exact ⟨IRPass.toStage_run_none pass h, hwf, _, PassPostLang.identity hwf⟩",
            "  refine ⟨IRPass.toStage_run_none pass h, hwf, ?_⟩\n"
            "  simp only [IRPass.toStage, h]\n"
            "  exact ⟨True.intro, _, PassPostLang.identity hwf⟩",
        ),
        (
            "        ∃ acc, PassPostLang (language := language) input candidate acc := by",
            "        PassPostLang (language := language) input candidate account := by",
        ),
        (
            "    exact (hval.1 input candidate hwf (IRPass.toStage_run_some pass hpass)).2",
            "    have post := (hval.1 input candidate hwf (IRPass.toStage_run_some pass hpass)).2\n"
            "    simp only [IRPass.toStage, hpass] at post\n"
            "    exact post.2",
        ),
        (
            "        exact ⟨hwf, _, PassPostLang.identity hwf⟩",
            "        exact ⟨hwf, (IRPass.toStage_fallback pass hwf hpass).2.2⟩",
        ),
        (
            "        obtain ⟨acc, post⟩ := hall input output account hwf hpass\n"
            "        exact ⟨post.1, acc, post⟩",
            "        have post := hall input output account hwf hpass\n"
            "        refine ⟨post.1, ?_⟩\n"
            "        simp only [IRPass.toStage, hpass]\n"
            "        exact ⟨True.intro, post⟩",
        ),
        (
            "    ⟨account, exactAccount input candidate account wf ran⟩",
            "    exactAccount input candidate account wf ran",
        ),
    ]
    for old, new in replacements:
        expected = 2 if old.lstrip().startswith("∃ acc,") else 1
        if source.count(old) != expected:
            raise HarnessError(f"pass success mutant: expected {expected} sites for {old!r}")
        source = source.replace(old, new)
    return source


def stage_success_cases():
    return pinned_proof_case(
        "pass success depends on candidates", PIPELINE,
        "  success input output := ∃ account, PassPostLang (language := language) input output account",
        "  success input output :=\n"
        "    match pass input with\n"
        "    | some (candidate, account) => output = candidate ∧ PassPostLang (language := language) input candidate account\n"
        "    | none => output = input ∧ ∃ account, PassPostLang (language := language) input input account",
        "PassListControls", "stage_success_independent_of_returned_account", "  rfl",
        ("Tactic `rfl` failed", "first", "second"),
        context=("private abbrev s0Core ", "private abbrev s0Lang ", "private def llvmProfile "),
        adapt=prove_candidate_dependent_stage)


def residual_add_injectivity_cases():
    return pinned_proof_case(
        "residual add targets may be reused", Path("Concrete/Interfaces/Contracts.lean"),
        "    (pairs.map Prod.fst).Nodup ∧ (pairs.map Prod.snd).Nodup ∧",
        "    (pairs.map Prod.fst).Nodup ∧ True ∧",
        "Memory/SharedOrigin", "residual_adds_match_requires_distinct_guards",
        "  have unique :", ("Type mismatch", "True", "Nodup"),
    )


def work_limit_cases():
    producer = Path("Concrete/Memory/ReferenceSSA.lean")
    observer = "Memory/WorkLimit"
    fixture = (
        "ConcreteChecks.StageInterfaces.Memory.EntryReentrySource",
        "ConcreteChecks.StageInterfaces.D5Core",
    )
    namespaces = (
        "Concrete.Memory", "Concrete.Memory.ReferenceSSA", "StageInterfaceControls.EntryReentry",
    )
    # Replay the registered fixture against the variant without loading its compiled proofs.
    context = (
        "set_option maxRecDepth ", "set_option maxHeartbeats ",
        "private def registeredWork ", "  let passes := { ConcreteChecks.",
        "    { profile with maxSSAWork := limit }", "  (registry passes).buildSSA.run ",
    )
    # The renaming check still runs; only its success is replaced by an exhausted-work refusal.
    renaming = (
        " ← (SSARenamingCheck.checkProducerRenaming memory ssa rfl).mapError\n"
        "    (fun failure => failure.toStageFailure profile)\n"
    )
    finish = f"  let checked{renaming}  return (ssa, checked.2)"
    report = "    (fun failure => failure.toStageFailure profile)"
    return [
        *pinned_proof_case(
            "SSA work refusal under budget", producer, finish,
            f"  let _{renaming}"
            "  throw (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, "
            "profile.maxSSAWork + 1, profile.maxSSAWork⟩)",
            observer, "work_fixture_succeeds_under_budget",
            context=context, imports=fixture, opens=namespaces,
            counterexample=(".isOk = true", ".isOk = false"),
        ),
        *pinned_proof_case(
            "SSA work reports the wrong attempted step", producer, report,
            "    (fun failure => match failure.toStageFailure profile with\n"
            "      | .resource bound => .resource { bound with measured := bound.measured + 1 }\n"
            "      | other => other)",
            observer, "work_fixture_reports_first_excess_attempt",
            context=context, imports=fixture, opens=namespaces,
            counterexample=reported_successor,
        ),
    ]


def reported_successor(proof):
    """The attempted step the theorem pins, and the next step, which the kernel must also accept
    once the observer reports one more attempted step."""
    measured = set(re.findall(r"refusal\.measured = (\d+)", proof))
    if len(measured) != 1:
        raise HarnessError(f"expected one pinned attempted step, found {sorted(measured)}")
    step, = measured
    return step, str(int(step) + 1)


def build_ssa_reachability_cases():
    """The final producer must build an admitted program with a call and an entry backedge."""
    producer = Path("Concrete/Memory/ReferenceSSA.lean")
    roots = ["Concrete.Memory.ReferenceSSA", "ConcreteChecks.StageInterfaces.Memory.EntryReentrySource"]
    graph = module_graph(roots)
    source = producer.read_text()
    declaration = re.search(r"^def buildSSA\b.*?(?=\n\S|\Z)", source, re.MULTILINE | re.DOTALL)
    if declaration is None:
        raise HarnessError(f"{producer}: missing buildSSA declaration")
    text = declaration.group().rstrip()
    signature, assignment, _ = text.partition(":=")
    if not assignment:
        raise HarnessError(f"{producer}: missing buildSSA body")
    header = signature.replace("(memory :", "(_memory :", 1)
    mutant = (source[:declaration.start()] + header + ":=\n"
              + "  .error (.validationFailed ⟨`Concrete.Interfaces.SSA.WF, 1⟩ .program)"
              + source[declaration.start() + len(text):])
    observer = """import Concrete.Memory.ReferenceSSA
import ConcreteChecks.StageInterfaces.Memory.EntryReentrySource

open Concrete.Memory.ReferenceSSA StageInterfaceControls.EntryReentry

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

theorem entry_reentry_reachable :
    (match buildSSA src with
     | .ok _ => true
     | .error _ => false) = EXPECTED := by decide +kernel
"""

    def observe(variant, mutated=False):
        probe = variant.directory / "BuildSSAReachability.lean"
        probe.write_text(observer.replace("EXPECTED", "false" if mutated else "true"))
        return check(probe, variant.env)

    def judge(result, mutated):
        if result.returncode != 0:
            raise HarnessError(f"entry_reentry_reachable: unexpected verdict\n{result.stdout}{result.stderr}")
        verdict = "rejects the always-failing builder" if mutated else "pristine proof compiles"
        print(f"ok   entry_reentry_reachable: {verdict}", flush=True)

    return [
        Case(Variant("buildSSA reachability pristine", roots, {}, graph), built(observe),
             lambda result: judge(result, False)),
        Case(Variant("always fail buildSSA validation", roots, {producer: mutant}, graph),
             built(lambda variant: observe(variant, mutated=True)), lambda result: judge(result, True)),
    ]


def validation_cases():
    control = Path("ConcreteChecks/Validation.lean")
    lockstep = Path("Concrete/Validation/Lockstep.lean")
    source = lockstep.read_text()
    graph = module_graph([control])
    old = ".reject lengthRule (lengthSite index)"
    new = ".reject lengthRule (lengthSite (index + 1))"
    mismatch_lines = {
        line for line, source_line in enumerate(control.read_text().splitlines(), 1)
        if '.reject "length" 1' in source_line
    }
    if len(mismatch_lines) != 2:
        raise HarnessError("expected both directions of the validation length mismatch")

    def judge(result, mutant):
        found = errors(result.stdout)
        if not mutant and result.returncode == 0:
            print("validation length mismatch: pristine accepted", flush=True)
            return
        if (mutant and result.returncode == 1
                and {line for line, _ in found} == mismatch_lines
                and all("Type mismatch" in message for _, message in found)):
            print("validation length mismatch: off-by-one mutant killed in both directions",
                  flush=True)
            return
        raise SystemExit(f"unexpected validation control result: {result.stdout}{result.stderr}")

    return [
        Case(variant(f"validation length mismatch {label}", [control], graph, lockstep,
                     source, old, replacement),
             built(lambda v: check(control, v.env)),
             lambda result, mutant=mutant: judge(result, mutant))
        for label, replacement, mutant in [("pristine", old, False), ("off-by-one", new, True)]
    ]


# The waiver judge: it elaborates a control file and decides each targeted control from the
# environment (its header gives the rule). Exit 0: every target refuted, everything else clean;
# 3: some target not refuted or something else failing; anything else: the judge could not read
# its input.
JUDGE = Path("scripts/checks/compiler/waiver_kill.lean")


def judged(path, env, options, theorems, record=None, reference=None, restated=()):
    """The waiver judge's run on the Lean file `path` under `options`, targeting `theorems`; with
    `record`, writing the accepted file's constants and the command adding each there; with
    `reference`, comparing the file with that record command by command, the targets `restated`
    being those whose statement the file changes on purpose."""
    flags = [*(["--record", record] if record else []), *(["--reference", reference] if reference else []),
             *(flag for name in sorted(restated) for flag in ("--restated", name))]
    return run_lean(["--run", JUDGE, path, *flags, *options, "--", *sorted(theorems)], env)


def publish(path, write):
    """Create `path` atomically with what `write(temporary)` puts in a fresh file beside it: the file
    is linked into place, never replacing one. An existing `path` with the same bytes is kept; one
    with other bytes is a harness error."""
    descriptor, name = tempfile.mkstemp(dir=path.parent, prefix=f".{path.name}.")
    os.close(descriptor)
    temporary = Path(name)
    try:
        write(temporary)
        try:
            os.link(temporary, path)
        except FileExistsError:
            if path.read_bytes() != temporary.read_bytes():
                raise HarnessError(f"{path}: a different file is already there") from None
    finally:
        temporary.unlink(missing_ok=True)


class Records:
    """Files made once per key and shared by concurrent observers. A key's files are named by a
    digest of the key alone (`paths`), never by the store's state, so two keys never share a file
    whatever the schedule; each file is written by `publish`, in a temporary directory the store
    holds while it lives. `make(key, paths)` writes the key's files and returns its result."""

    def __init__(self, make):
        self.temporary, self.make = tempfile.TemporaryDirectory(), make
        self.directory = Path(self.temporary.name)
        self.lock, self.entries = threading.Lock(), {}

    def paths(self, key, stem):
        """The (record, source) file paths of `key` (a (control path, text or None) pair)."""
        control, text = key
        encoded = f"{control}\0" + ("\0" if text is None else "\1" + text)
        name = f"{stem}-{hashlib.sha256(encoded.encode()).hexdigest()}"
        return self.directory / f"{name}.record", self.directory / f"{name}.lean"

    def get(self, key, stem):
        """The entry of `key` ({"result", "path"}), made by the first lookup; later lookups wait for it."""
        with self.lock:
            entry = self.entries.setdefault(key, {"lock": threading.Lock()})
        with entry["lock"]:
            if "result" not in entry:
                record, source = self.paths(key, stem)
                entry["result"], entry["path"] = self.make(key, (record, source)), record
        return entry


def records_control():
    """The record store's control: lookups of two keys running at once, each key's maker waiting
    for the other's, write each key's bytes to its own file; a key's paths do not change once
    another key is inserted (the round-10 review's schedule, where a path derived from the store's
    size gave a second lookup of one key the other's file); publishing other bytes over a file is
    refused."""
    both = threading.Barrier(2, timeout=60)

    def make(key, paths):
        both.wait()
        publish(paths[0], lambda path: path.write_text(repr(key)))
        return key

    store = Records(make)
    try:
        keys = [(Path("Control.lean"), None), (Path("Control.lean"), "text")]
        before = [store.paths(key, "Control") for key in keys]
        with ThreadPoolExecutor(max_workers=2) as pool:
            entries = list(pool.map(lambda key: store.get(key, "Control"), keys))
        entries += [store.get(key, "Control") for key in keys]
        if ([store.paths(key, "Control") for key in keys] != before or before[0] == before[1]
                or [entry["path"] for entry in entries] != [paths[0] for paths in before] * 2
                or [entry["path"].read_text() for entry in entries] != [repr(key) for key in keys] * 2):
            raise HarnessError("records control: two keys' records share or change a file")
        try:
            publish(entries[0]["path"], lambda path: path.write_text("other"))
        except HarnessError:
            pass
        else:
            raise HarnessError("records control: a different record replaced an existing one")
        publish(entries[0]["path"], lambda path: path.write_text(repr(keys[0])))
    finally:
        store.temporary.cleanup()
    print("ok   records control: concurrent keys keep their own record files", flush=True)


# Files the judge must not count as kills, each with what it targets and exactly the reasons it
# prints. A proposition Lean proves by induction, which `decide +kernel` fails to check at this
# depth with the kernel's application mismatch: its negation fails the same way. A true
# conclusion, `:=` and `by` on separate lines, whose proof reads the definition the mutant changed:
# the proof fails, and so does the same proof of the negation; a rewrite of the proof's `have`
# instead of the conclusion would prove it. A refuted target followed by an untargeted proof that
# ordinary Lean rejects (the round-8 review's reproducer): elaborated in the file's own state, the
# target's negation let `exact?` close the later proof; isolated, it does not.
TRUE_BUT_UNDECIDED = """opaque chosen : {b : Bool // b = true} := ⟨true, rfl⟩

def relay : Nat → Bool
  | 0 => chosen.val
  | n + 1 => relay n

theorem relay_true (n : Nat) : relay n = true := by
  induction n with
  | zero => exact chosen.property
  | succ _ ih => exact ih

theorem relay_deep : relay 100000 = true := by decide +kernel
"""
PROOF_READS_MUTANT = """def observed : Bool := OBSERVED

theorem excluded_middle :
    (observed || !observed) = true
    := by
  have h : observed = true := by decide
  decide
"""
NEGATION_LEAKS = """opaque actual (flag : Bool) : {v : Bool // v = flag} := ⟨flag, rfl⟩
def observed : Bool := false

theorem target : (actual observed).val = true := by exact (actual observed).property

theorem other : ((actual observed).val || !(actual observed).val) = true := by
  first
  | have h : (actual observed).val = false := by exact?
    simp [h]
  | have _ : observed = true := by rfl
    simp
"""
NOT_KILLS = [
    ("true proposition whose decide +kernel fails", TRUE_BUT_UNDECIDED, {"relay_deep"},
     {"relay_deep: its negation reports an error"}),
    ("true conclusion whose proof reads the mutated definition",
     PROOF_READS_MUTANT.replace("OBSERVED", "false"), {"excluded_middle"},
     {"excluded_middle: its negation reports an error"}),
    ("refuted target before a broken untargeted proof", NEGATION_LEAKS, {"target"},
     {"the command at line 6, not a targeted control, reports an error",
      "other depends on [propext, sorryAx]"}),
]
# The second file's unmutated twin: the judge accepts it.
NOT_KILL_TWINS = [("true conclusion whose proof reads the definition, unmutated",
                   PROOF_READS_MUTANT.replace("OBSERVED", "true"))]

# Files judged against the judge's record of an unmutated file: each with that file, what it
# targets, the targets it restates (`--restated`) and exactly the reasons it prints (none: accepted).
# The round-9 review's two reproducers. A statement whose elaboration reads whether the twin exists:
# the control fails as written for `true = true` while its proof proves `false = false`; judged
# against the statement elaborated after its twin, that proof counted as a kill. A target and an
# untargeted theorem under its name, each declared by its own command, the second deleted: owned by
# name prefix, the deletion went unnoticed. The deletion's twin keeps the untargeted theorem and is
# accepted, and without `--restated` the same file is refused for its changed statement.
# The round-10 review's reproducer: an untargeted theorem whose name starts with `_` replaced by a
# `where` declaration of the target with another type; judged generated by its name, it went
# unchecked. A target's own `where` declaration changed, and an untargeted definition moved into
# another command (a `mutual` block), are refused too: a written declaration outside a targeted
# theorem cannot change or move.
READS_TWIN = """import Lean.Elab.Frontend
open Lean Elab Term

elab "subject" : term => do
  let twin := Name.str (Name.mkSimple "target") "negation"
  let ofTwin := (← getDeclName?) == some twin || (← getEnv).contains twin
  return mkConst (if ofTwin then Name.str (Name.mkSimple "Bool") "false" else Name.str (Name.mkSimple "Bool") "true")

theorem target : subject = true := by PROOF
"""
UNDER_TARGET = """theorem target : STATEMENT = true := by decide

theorem target.unrelated : True := trivial
"""
INTO_WHERE = """theorem target : true = true := by decide
theorem target._unrelated : True := trivial
"""
WHERE = """theorem target : STATEMENT = true := by decide
where
  _helper : HELPER
"""
# A file's own option: `sorry` is a warning, not an error, so neither the targeted command's
# `where` declaration nor its twin's reports one, and only the axiom audit can refuse it.
WARNINGS = "set_option warningAsError false\n"
MOVED = """def first : Nat := 1
def second : Nat := 2
theorem target : STATEMENT = true := by decide
"""
RECORDED = [
    ("proof of another proposition than the statement", READS_TWIN.replace("PROOF", "rfl"),
     READS_TWIN.replace("PROOF", "exact (rfl : false = false)"), {"target"}, set(),
     {"target: its negation's type is not `P = false` for its statement's `P`"}),
    ("untargeted theorem under a target's name deleted", UNDER_TARGET.replace("STATEMENT", "true"),
     UNDER_TARGET.replace("STATEMENT", "false").replace("\ntheorem target.unrelated : True := trivial\n", ""),
     {"target"}, {"target"}, {"target.unrelated of the reference is missing"}),
    ("untargeted theorem under a target's name kept", UNDER_TARGET.replace("STATEMENT", "true"),
     UNDER_TARGET.replace("STATEMENT", "false"), {"target"}, {"target"}, None),
    ("target's statement changed without --restated", UNDER_TARGET.replace("STATEMENT", "true"),
     UNDER_TARGET.replace("STATEMENT", "false"), {"target"}, set(),
     {"target: its statement is not the reference's"}),
    ("untargeted theorem moved into the target's where with another type", INTO_WHERE,
     "theorem target : false = true := by decide\nwhere\n  _unrelated : False → False := id\n",
     {"target"}, {"target"},
     {"target._unrelated does not elaborate as in the reference",
      "target._unrelated is added by another command than in the reference"}),
    ("target's where declaration changed",
     WHERE.replace("STATEMENT", "true").replace("HELPER", "True := trivial"),
     WHERE.replace("STATEMENT", "false").replace("HELPER", "False → False := id"),
     {"target"}, {"target"}, {"target._helper does not elaborate as in the reference"}),
    ("target's where declaration kept",
     WHERE.replace("STATEMENT", "true").replace("HELPER", "True := trivial"),
     WHERE.replace("STATEMENT", "false").replace("HELPER", "True := trivial"),
     {"target"}, {"target"}, None),
    ("target's where declaration proved by sorry (the round-11 review's reproducer)",
     WARNINGS + WHERE.replace("STATEMENT", "true").replace("HELPER", "True := trivial"),
     WARNINGS + WHERE.replace("STATEMENT", "false").replace("HELPER", "True := by sorry"),
     {"target"}, {"target"}, {"target._helper depends on [sorryAx]"}),
    ("untargeted definition moved into another command", MOVED.replace("STATEMENT", "true"),
     "mutual\n" + MOVED.replace("STATEMENT", "false").replace("theorem", "end\ntheorem"),
     {"target"}, {"target"}, {"second is added by another command than in the reference"}),
]


def waiver_cases():
    """Slice 1's mutation-control waivers (R-0499): removing only one waived effect or comparison
    of an instrumented checker refutes exactly the controls that target it, and the unmutated
    controls pass. The judge (`JUDGE`) decides a kill from the elaborated environment: each
    targeted control `P = true` fails as written and its twin, the same proof of `P = false`
    elaborated in isolation from the rest of the file, is an axiom-clean theorem whose type is that
    negation of the same `P`, the one elaborated before the control's command; no other command
    reports an error, every other declaration is axiom-clean, and the file matches, command by
    command, the judge's record of the unmutated control file against the unmutated workspace (a
    target's statement included, unless the probe restates it). The manifest controls read their
    fixtures from the suite by id: a key naming no case refutes exactly the control that reads it.
    The files of `NOT_KILLS` are not counted as kills, and those of `RECORDED`, judged against the
    record of their unmutated file, are refused, each for exactly its listed reasons (or accepted,
    those without reasons)."""
    manifest = Path("ConcreteChecks/Conformance/ManifestWaiver.lean")
    manifest_controls = Path("ConcreteChecks/Conformance/Slice1ManifestMutations.lean")
    source = Path("ConcreteChecks/StageInterfaces/Frontend/Slice1Waiver.lean")
    source_controls = Path("ConcreteChecks/StageInterfaces/Frontend/Slice1Mutations.lean")
    mutants = [
        ("manifest pin-gate waiver removed", manifest,
         "def gateW (w : Option Refusal) (r : Refusal) : Stop :=\n"
         "  if waives w r then .unselected else .refused r",
         "def gateW (_ : Option Refusal) (r : Refusal) : Stop :=\n  .refused r",
         manifest_controls, {"missing_pin_not_isolated", "unsupported_pin_not_isolated"}),
        ("manifest pin value waiver removed", manifest,
         "(waivable w ((pin? doc).mapError .schema) none)",
         "(waivable none ((pin? doc).mapError .schema) none)",
         manifest_controls, {"noncanonical_pin_not_isolated"}),
        ("read waiver operand-slot comparison removed", source,
         "  | .read p s x c, position, slot, cause, y => p == position && s == slot && c == cause && x == y",
         "  | .read p _ x c, position, _, cause, y => p == position && c == cause && x == y",
         source_controls, {"read_waiver_compares_slot"}),
    ]
    # Edits of a control itself, checked as a copy in the variant's directory against the
    # unchanged workspace, with the control's own options; each with the targets whose statement
    # it changes (`--restated`).
    probes = [
        ("missing-pin control reads a nonexistent case", manifest_controls,
         '(match waivedOnce "missing-pin" with', '(match waivedOnce "missing-pin-absent" with',
         {"missing_pin_not_isolated"}, {"missing_pin_not_isolated"}),
    ]
    # Edits of an untargeted declaration that still elaborate without error: only the comparison
    # with the unmutated record refuses them, each for exactly its reason.
    namespace = "ConcreteChecks.Conformance.Slice1ManifestMutations"
    statement = ("/-- The suite's slice 1 schema is the 0.1 schema at the stage that admits every "
                 "policy key. -/\n"
                 "theorem decodeManifest_eq (text : String) :\n"
                 "    decodeManifest text = decodeWith (schemaV0_1At PolicyKey.all) text := rfl\n")
    drifts = [
        ("untargeted statement changed", statement,
         statement.replace("decodeManifest text = decodeWith (schemaV0_1At PolicyKey.all) text",
                           "decodeWith (schemaV0_1At PolicyKey.all) text = decodeManifest text"),
         {f"{namespace}.decodeManifest_eq does not elaborate as in the reference"}),
        ("untargeted declaration removed", statement, "",
         {f"{namespace}.decodeManifest_eq of the reference is missing"}),
    ]
    def make(key, paths):
        """The judge's record of the key's control (or of its file text, under the control's
        options) against the unmutated workspace (the process's LEAN_PATH); a harness error unless
        the judge accepts it."""
        (control, text), (path, source) = key, paths
        if text is None:
            source = control
        else:
            publish(source, lambda temporary: temporary.write_text(text))
        outcome = []

        def write(temporary):
            outcome.append(judged(source, None, observer_options(control), set(), record=temporary))
            if outcome[0].returncode != 0:
                raise HarnessError(f"{control}: the judge did not record the unmutated control "
                                   f"(exit {outcome[0].returncode})\n{outcome[0].stdout}{outcome[0].stderr}")
        publish(path, write)
        return outcome[0]

    records = Records(make)

    def record(control, text=None):
        """The judge's record of `control` (or of the file `text`), made once per (control, text)."""
        return records.get((control, text), control.stem)

    def judge(result, label, theorems):
        if result.returncode != 0:
            raise SystemExit(f"{label}: the judge did not refute exactly {sorted(theorems)} with the "
                             f"other controls clean (exit {result.returncode})\n"
                             f"{result.stdout}{result.stderr}")
        verdict = f"refuted by exactly {', '.join(sorted(theorems))}" if theorems else "accepted"
        print(f"ok   {label}: {verdict}", flush=True)

    def judge_reasons(result, label, reasons, verdict):
        prefix = "waiver_kill: not refuted: "
        found = {line[len(prefix):] for line in result.stdout.splitlines() if line.startswith(prefix)}
        if result.returncode != 3 or found != reasons:
            raise SystemExit(f"{label}: expected exit 3 for exactly {sorted(reasons)}, got exit "
                             f"{result.returncode} for {sorted(found)}\n{result.stdout}{result.stderr}")
        print(f"ok   {label}: {verdict}", flush=True)

    def observe(path, text, options, theorems, reference, restated):
        def run(v):
            target = path
            if text is not None:
                target = v.directory / f"{path.stem}Probe.lean"
                target.write_text(text)
            return judged(target, v.env, options, theorems,
                          reference=record(*reference)["path"] if reference else None, restated=restated)
        return run

    def case(label, control, text, theorems, changes=None, judgement=None, reference=None, restated=()):
        """`reference`: the (control, text) pair whose record the run is compared with."""
        return Case(Variant(label, [control], changes or {}, module_graph([control])),
                    built(observe(control, text, observer_options(control), theorems, reference, restated)),
                    judgement or (lambda result: judge(result, label, theorems)))

    # The unmutated controls: the judge's record of each, which it accepts.
    cases = [Case(Variant(f"waiver controls pristine ({control.stem})", [control], {},
                          module_graph([control])),
                  built(lambda v, control=control: record(control)["result"]),
                  lambda result, label=f"waiver controls pristine ({control.stem})":
                      judge(result, label, set()))
             for control in (manifest_controls, source_controls)]
    for label, changed, old, new, control, theorems in mutants:
        text = changed.read_text()
        if text.count(old) != 1:
            raise HarnessError(f"{changed}: expected one occurrence of {old!r}")
        cases.append(case(label, control, None, theorems, {changed: text.replace(old, new)},
                          reference=(control, None)))
    for label, control, old, new, theorems, restated in probes:
        text = control.read_text()
        if text.count(old) != 1:
            raise HarnessError(f"{control}: expected one occurrence of {old!r}")
        cases.append(case(label, control, text.replace(old, new), theorems, reference=(control, None),
                          restated=restated))
    text = manifest_controls.read_text()
    for label, old, new, reasons in drifts:
        if text.count(old) != 1:
            raise HarnessError(f"{manifest_controls}: expected one occurrence of {old!r}")
        cases.append(case(label, manifest_controls, text.replace(old, new), set(),
                          reference=(manifest_controls, None),
                          judgement=lambda result, label=label, reasons=reasons:
                              judge_reasons(result, label, reasons, "refused by the record")))
    # The judge's own controls, against the unchanged workspace.
    for label, text in NOT_KILL_TWINS:
        cases.append(case(label, manifest_controls, text, set()))
    for label, text, theorems, reasons in NOT_KILLS:
        cases.append(case(label, manifest_controls, text, theorems,
                          judgement=lambda result, label=label, reasons=reasons:
                              judge_reasons(result, label, reasons, "not counted as a kill")))
    for label, base, text, theorems, restated, reasons in RECORDED:
        cases.append(case(label, manifest_controls, text, theorems, reference=(manifest_controls, base),
                          restated=restated,
                          judgement=None if reasons is None else
                              lambda result, label=label, reasons=reasons:
                                  judge_reasons(result, label, reasons, "refused against its record")))
    return cases


def shards(cases, count):
    """`count` lists that partition `cases`, each in the cases' order. Each case's weight is its
    variant's planned module builds; the heaviest case not yet placed goes to the lightest shard
    (ties by label, then by shard number), so the partition depends on the import graph and the
    labels alone."""
    loads, members = [0] * count, [[] for _ in range(count)]
    for n in sorted(range(len(cases)), key=lambda n: (-len(cases[n].variant.rebuilt), cases[n].variant.label)):
        k = min(range(count), key=lambda k: (loads[k], k))
        members[k].append(n)
        loads[k] += len(cases[n].variant.rebuilt)
    placed = sorted(n for shard in members for n in shard)
    if placed != list(range(len(cases))):
        raise HarnessError("the shards do not place every variant exactly once")
    return [[cases[n] for n in sorted(shard)] for shard in members]


def shard_argument(arguments):
    """(K, N, remaining arguments) for a leading `--shard K/N`, else (1, 1, arguments)."""
    if arguments[:1] != ["--shard"]:
        return 1, 1, arguments
    match = re.fullmatch(r"([1-9][0-9]*)/([1-9][0-9]*)", arguments[1] if len(arguments) > 1 else "")
    if match is None or int(match[1]) > int(match[2]):
        raise HarnessError("usage: refusal_mutation_controls.py [--shard K/N] [AUDIT...] with 1 <= K <= N")
    return int(match[1]), int(match[2]), arguments[2:]


def main():
    configure(MEASUREMENTS)
    records_control()
    index, count, arguments = shard_argument(sys.argv[1:])
    audits = [Path(path).resolve() for path in arguments] + [AUDIT.resolve()]
    cases = [
        *audit_cases(audits), *unreachable_cases(), *backend_policy_cases(),
        *stage_failure_cases(), *stage_success_cases(), *build_ssa_reachability_cases(),
        *residual_add_injectivity_cases(), *work_limit_cases(), *validation_cases(), *waiver_cases(),
    ]
    observers = {case.variant.label: case.observe for case in cases}
    if len(observers) != len(cases):
        raise HarnessError("two variants share a label")
    planned = sum(len(case.variant.rebuilt) for case in cases)
    cases = shards(cases, count)[index - 1]
    print(f"refusal shard {index} of {count}: {len(cases)} of {len(observers)} variants, "
          f"{sum(len(case.variant.rebuilt) for case in cases)} of {planned} module builds", flush=True)
    results = build_variants([case.variant for case in cases],
                             lambda variant: observers[variant.label](variant))
    for case, result in zip(cases, results):
        case.judge(result)


if __name__ == "__main__":
    harness_main(main)
