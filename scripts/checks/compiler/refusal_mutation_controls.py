"""Qualify the pipeline audit, the independent unreachable-statement fixture and the backend
policy revision controls against mutated specification and interface modules.

Run with `lake env python3 -B` after building the workspace, under the mutation-controls gate's
time and memory bounds (scripts/checks/compiler/mutation_controls.sh). Each mutant rebuilds the mutated
module and every module the observing files load that imports it, in every library of the
workspace, from Lean's import graph; all mutants of the run share one bounded build pool
(scripts/checks/lib/mutant_build.py). A mutant whose loaded modules are inconsistent, or whose
library does not compile, is a harness error (exit 2) and never counts as a rejection.

The gate checks the working audit. For differential qualification, pass audit files from other
revisions as positional arguments to the same command.
"""

from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "lib"))
from mutant_build import (HarnessError, Measurement, Variant, build_variants, configure, errors,  # noqa: E402
                          harness_main, module_graph, observer_options, run_lean)

# Measured peak resident sets of this leg's Lean processes, each with its Lean thread count and run
# (mutant_build.configure: the largest is the declared peak, the most threads the thread cap).
MEASUREMENTS = [
    Measurement(1638, 1, "x86-64 Linux, CI run 46934101647"),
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
    "  | ⟨.llvm, target, maxSlots, maxStack⟩, passes =>\n"
    "    { run := emitGuarded (language := language) passes.emit\n"
    "      kind := .namedPremise \"P_print\"\n"
    "      inputInvariant := BIR.WF (language := language)\n"
    "      outputInvariant := fun output => ∃ bir : BIR lang ⟨.llvm, target, maxSlots, maxStack⟩, LLVMMetadataMatches bir output\n"
    "      success := fun bir output =>\n"
    "        firstUnsupported (language := language) bir = none ∧\n"
    "        LLVMMetadataMatches bir output\n"
    "      refusal := fun bir failure =>\n"
    "        ∃ cause, firstUnsupported (language := language) bir = some cause ∧\n"
    "          failure = .unsupportedFeature ⟨.llvm, target, maxSlots, maxStack⟩ cause\n"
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


def pinned_proof_case(label, changed, old, new, control, theorem, site, diagnostic,
                      context=(), adapt=lambda source: source):
    """Replay the named repository proof against a consistent variant library."""
    roots = [changed.with_suffix("").as_posix().replace("/", ".")]
    graph = module_graph(roots)
    source = changed.read_text()
    controls = (Path("ConcreteChecks/StageInterfaces") / f"{control}.lean").read_text()
    anchor = f"\ntheorem {theorem}"
    if controls.count(anchor) != 1:
        raise HarnessError(f"{control}: expected exactly one theorem {theorem}")
    proof = controls.split(anchor, 1)[1].split("\n\n", 1)[0]
    lines = [
        f"import {roots[0]}",
        "",
        "open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface",
        "set_option warningAsError true",
        *[line for line in controls.splitlines() if line.startswith(context)],
    ]
    lines += ["", f"theorem {theorem}{proof}"]
    text = "\n".join(lines) + "\n"
    sites = [number for number, line in enumerate(text.splitlines(), 1) if line.startswith(site)]
    if len(sites) != 1:
        raise HarnessError(f"{theorem}: expected exactly one proof site {site!r}")
    target, = sites

    def observe(variant):
        probe = variant.directory / "StageContractProbe.lean"
        probe.write_text(text)
        return check(probe, variant.env)

    def judge(result, expected):
        if expected == 0:
            if result.returncode != 0:
                raise HarnessError(f"{label}: pristine proof failed\n{result.stdout}{result.stderr}")
            print(f"ok   {label}: pristine proof compiles", flush=True)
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
        Case(mutant, built(observe),
             lambda result: judge(result, 1)),
    ]


def stage_failure_cases():
    outcome = "  | .invalidInput _ | .validationFailed .. => .internal"
    clause = "    fun _ r => ∃ rule site, r = .validationFailed rule site, fun _ _ => True⟩"
    return [
        *pinned_proof_case(
            "validation failure exit class", Path("Concrete/Interfaces/Carriers.lean"),
            outcome, "  | .invalidInput _ => .internal\n  | .validationFailed .. => .refused",
            "CarrierControls", "validationFailed_internal", "  rfl",
            ("Tactic `rfl` failed", ".refused", ".internal")),
        *pinned_proof_case(
            "buildSSA excludes invalid input", PIPELINE, clause,
            "    fun _ _ => True, fun _ _ => True⟩",
            "Refusals", "buildSSA_invalidInput_excluded", "  change ∃ rejectedRule",
            ("'change' tactic failed", "StageFailure.validationFailed", ".buildSSA.refusal")),
    ]


def restore_exact_account_proofs(source):
    """Use the producer-dependent proof obligations with the reverted success field."""
    fallback = """  refine ⟨IRPass.toStage_run_none pass h, hwf, ?_⟩
  dsimp only [IRPass.toStage]
  rw [h]
  exact ⟨rfl, PassPostLang.identity hwf⟩"""
    validated = """theorem IRPass.toStage_validated_iff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {k : IRPoint} (pass : IRPass lang profile k) :
    (pass.toStage (language := language)).Validated ↔
      ∀ input candidate account, AtLang.WF (language := language) input →
        pass input = some (candidate, account) →
        PassPostLang (language := language) input candidate account := by
  constructor
  · intro hval input candidate account hwf hpass
    have hrun : Graph (pass.toStage (language := language)).run input candidate :=
      IRPass.toStage_run_some pass hpass
    have hok := (hval.1 input candidate hwf hrun).2
    dsimp only [IRPass.toStage] at hok
    rw [hpass] at hok
    exact hok.2
  · intro hall
    constructor
    · intro input output hwf ran
      change pass.runOrIdentity input = .ok output at ran
      unfold IRPass.runOrIdentity at ran
      cases hpass : pass input with
      | none =>
        rw [hpass] at ran
        cases Except.ok.inj ran
        have hid := PassPostLang.identity (language := language) hwf
        refine ⟨hwf, ?_⟩
        dsimp only [IRPass.toStage]
        rw [hpass]
        exact ⟨rfl, hid⟩
      | some pair =>
        rcases pair with ⟨candidate, account⟩
        rw [hpass] at ran
        cases Except.ok.inj ran
        have hpost := hall input output account hwf hpass
        refine ⟨hpost.1, ?_⟩
        dsimp only [IRPass.toStage]
        rw [hpass]
        exact ⟨rfl, hpost⟩
    · intro input failure _ ran
      change pass.runOrIdentity input = .error failure at ran
      unfold IRPass.runOrIdentity at ran
      cases hpass : pass input with
      | none => rw [hpass] at ran; cases ran
      | some pair => rw [hpass] at ran; cases ran"""
    folded = """theorem foldPasses_validated_iff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {k : IRPoint} (passes : List (IRPass lang profile k)) :
    (foldPasses (language := language) passes).Validated ↔
      ∀ pass ∈ passes, (pass.toStage (language := language)).Validated := by
  induction passes with
  | nil => exact ⟨fun _ _ hm => (List.not_mem_nil hm).elim, fun _ => Pipeline.Validated.done⟩
  | cons pass rest ih =>
    constructor
    · intro hval p hp
      have ⟨hpass, hrest⟩ : (pass.toStage (language := language)).Validated ∧
          (foldPasses (language := language) rest).Validated := by
        cases rest with
        | nil =>
          cases hval with
          | last hv => exact ⟨hv, .done⟩
        | cons _ _ =>
          cases hval with
          | next hv _ htail => exact ⟨hv, htail⟩
      rcases List.mem_cons.mp hp with rfl | htail
      · exact hpass
      · exact (ih.mp hrest) p htail
    · intro hall
      exact foldPasses_cons_validated (hall pass List.mem_cons_self)
        (ih.mpr fun p hp => hall p (List.mem_cons_of_mem _ hp))"""
    source = source.replace(
        "  exact ⟨IRPass.toStage_run_none pass h, hwf, _, PassPostLang.identity hwf⟩", fallback,
    )
    start = source.index("theorem IRPass.toStage_validated_iff")
    end = source.index("theorem IRPass.toStage_validated_of_exactAccount", start)
    source = source[:start] + validated + "\n\n" + source[end:]
    source = source.replace(
        "(IRPass.toStage_validated_iff pass).mpr fun input candidate account wf ran =>\n"
        "    ⟨account, exactAccount input candidate account wf ran⟩",
        "(IRPass.toStage_validated_iff pass).mpr exactAccount",
    )
    start = source.index("theorem foldPasses_validated_iff")
    end = source.index("theorem foldPasses_trusted", start)
    source = source[:start] + folded + "\n\n" + source[end:]
    return source.replace(
        "((foldPasses_validated_iff passes).mpr fun pass mem => (IRPass.toStage_validated_iff pass).mp (hpasses pass mem))",
        "((foldPasses_validated_iff passes).mpr hpasses)",
    )


def stage_success_cases():
    return pinned_proof_case(
        "pass success depends on candidates", PIPELINE,
        "  success input output := ∃ account, PassPostLang (language := language) input output account",
        "  success input output :=\n"
        "    match pass input with\n"
        "    | some (candidate, account) => output = candidate ∧ PassPostLang (language := language) input candidate account\n"
        "    | none => output = input ∧ PassPostLang (language := language) input input (Account.identityFor input)",
        "PassListControls", "stage_success_independent_of_returned_account", "  rfl",
        ("Tactic `rfl` failed", "first", "second"),
        context=("private abbrev s0Core ", "private abbrev s0Lang ", "private def llvmProfile "),
        adapt=restore_exact_account_proofs)


def build_ssa_reachability_cases():
    """Recheck the structural theorem with its totality proof local to the observer."""
    memory = Path("Concrete/Memory")
    producer = memory / "ReferenceSSA.lean"
    origins = memory / "ReferenceSSAOrigins.lean"
    sound = (memory / "ReferenceSSASound.lean").read_text()
    structural = (memory / "ReferenceSSAValidation.lean").read_text()
    helper = sound.split("\ntheorem buildSSA_of_functionsFormed", 1)[1].split(
        "\nend Concrete.Memory.ReferenceSSA", 1)[0].rstrip()
    proof_start = "theorem buildSSA_structural"
    proof = structural[structural.index(proof_start):].split("\n\n", 1)[0]
    header, body = proof.split(":= by\n", 1)
    local_proof = "have buildSSA_of_functionsFormed" + helper
    imports = sorted({
        line for line in (sound + structural).splitlines()
        if line.startswith("import ") and line != "import Concrete.Memory.ReferenceSSASound"
    })
    observer = "\n".join(imports) + (
        "\n\nnamespace Concrete.Memory.ReferenceSSA\n"
        "\nopen ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces\n\n"
    ) + header + ":= by\n" + "\n".join(
        f"  {line}" for line in local_proof.splitlines()
    ) + "\n" + body + "\n\nend Concrete.Memory.ReferenceSSA\n"
    target = next(i for i, line in enumerate(observer.splitlines(), 1)
                  if line.strip() == "simp only [run,bind,Except.bind]")
    roots = [line.removeprefix("import ") for line in imports]
    graph = module_graph(roots)
    source = producer.read_text()
    start = source.index(" := do\n", source.index("def buildSSA ")) + len(" := ")
    end = source.index("\n\ntheorem buildSSA_registerFormation", start)
    source = source[:start] + ".error (.validationFailed ⟨``SSA.RegisterFormation, 1⟩ .program)" + source[end:]
    source = source.replace("(memory : EarlyMem slice profile) : Except StageFailure (EarlySSA slice profile)",
                            "(_memory : EarlyMem slice profile) : Except StageFailure (EarlySSA slice profile)")

    def vacuous_success_proofs(text, count):
        import re
        result, changed = re.subn(r"(?m)^  unfold buildSSA at hOk\n(?:(?!\n\n)[\s\S])*",
                                  "  cases hOk", text)
        if changed != count:
            raise HarnessError(f"expected {count} successful-build proof adaptations, got {changed}")
        return result

    mutant = Variant("always fail buildSSA validation", roots, {
        producer: vacuous_success_proofs(source, 2),
        origins: vacuous_success_proofs(origins.read_text(), 1),
    }, graph)

    def observe(variant):
        probe = variant.directory / "BuildSSAReachability.lean"
        probe.write_text(observer)
        return check(probe, variant.env)

    def judge(result, mutated):
        if not mutated and result.returncode == 0:
            print("ok   buildSSA_structural: pristine proof compiles", flush=True)
            return
        found = errors(result.stdout)
        if mutated and result.returncode == 1 and found and all(
                line == target and error == "`simp` made no progress" for line, error in found):
            print("ok   buildSSA_structural: rejects the always-failing builder", flush=True)
            return
        raise HarnessError(f"buildSSA_structural: unexpected verdict\n{result.stdout}{result.stderr}")

    return [
        Case(Variant("buildSSA reachability pristine", roots, {}, graph), built(observe),
             lambda result: judge(result, False)),
        Case(mutant, built(observe), lambda result: judge(result, True)),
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


def main():
    configure(MEASUREMENTS)
    audits = [Path(path).resolve() for path in sys.argv[1:]] + [AUDIT.resolve()]
    cases = [
        *audit_cases(audits), *unreachable_cases(), *backend_policy_cases(),
        *stage_failure_cases(), *stage_success_cases(), *build_ssa_reachability_cases(),
        *validation_cases(),
    ]
    observers = {case.variant.label: case.observe for case in cases}
    if len(observers) != len(cases):
        raise HarnessError("two variants share a label")
    results = build_variants([case.variant for case in cases],
                             lambda variant: observers[variant.label](variant))
    for case, result in zip(cases, results):
        case.judge(result)


if __name__ == "__main__":
    harness_main(main)
