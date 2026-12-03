"""Qualify the pipeline audit, the independent unreachable-statement fixture and the backend
policy revision controls against mutated specification and interface modules. Also qualify the
shared validator's typed length-mismatch diagnostic.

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
        raise HarnessError(f"unexpected validation control result: {result.stdout}{result.stderr}")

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
    cases = [*audit_cases(audits), *unreachable_cases(), *backend_policy_cases(), *validation_cases()]
    observers = {case.variant.label: case.observe for case in cases}
    if len(observers) != len(cases):
        raise HarnessError("two variants share a label")
    results = build_variants([case.variant for case in cases],
                             lambda variant: observers[variant.label](variant))
    for case, result in zip(cases, results):
        case.judge(result)


if __name__ == "__main__":
    harness_main(main)
