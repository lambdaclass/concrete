"""Qualify the memory-exhaustion rollback proofs against mutants of the committed step and of the
placement sequence (Concrete/Interfaces/Contracts.lean).

Run with `lake env python3 -B` after building the workspace, under the mutation-controls gate's
bounds (scripts/checks/compiler/mutation_controls.sh). The observed module is
Concrete/Memory/TransferRollbackControl.lean. Its import closure must not reach a module that
proves anything about `Memory.Step` or `WriteParams` other than Contracts itself, so that a
one-site mutant of Contracts leaves every other module of the closure type-correct. Each mutant
rebuilds the dependents of Contracts in that closure (scripts/checks/lib/mutant_build.py), then
compiles the control with every pinned statement appended (`pin_*`, so that weakening a theorem
fails the run) and with the mutant's refutation probe. Errors are attributed to the declaration
that contains them.

Lean keeps a declaration whose proof fails in the environment, proved by `sorryAx`, and a
declaration that cites it compiles without an error. So the observed text also asks
`#print axioms` of every pinned declaration, its pin and the probe: a declaration that compiles
but depends on `sorryAx` is tainted, it compiles only through a failed one.

A mutant's verdict is one of:
- killed: its target declaration fails, and nothing else does, and its refutation probe (a kernel
  proof that the target's statement is false under the mutant) compiles without `sorryAx`;
  declarations tainted by the target (its pin, a theorem that cites it) are reported;
- survived: the target compiles under the mutant;
- not-refuted: the target fails but the probe does not compile, so the failure may be a proof
  script's, not a false statement's;
- tainted: the target fails and the probe compiles, but only through a failed declaration
  (`sorryAx`), so it refutes nothing;
- overkilled: a declaration other than the target and the probe fails, or `head_only_rollback`
  (which every mutant must leave true, independently of the target) or its pin is tainted, so the
  kill is not specific;
- mutant-inconsistent: a rebuilt module of the closure does not compile under the mutant;
- anchor-missing: the mutated text does not occur exactly once in Contracts.
Every mutant must be killed; two controls must not be (`CONTROLS`). Without a mutant, every
declaration compiles and every probe fails.
Exit 1 on any other verdict, 2 on a harness error.

The former mutant "WriteParams.cons premise `if exhausting then False else Writes`" (exhaustion
only before a write) is retired: the fixture's jump can always exhaust at its head
(`WriteParams.exhausted` covers the whole list at the checkpoint, which `ParamOutcome` and
`ParamsValid.exhausted_of_no_space` admit; `exhaustion_at_head`), so that mutant left the rollback
claim true and never tested a write followed by a rollback. Its successors are the bytes-only
`Step` mutant (a rollback that keeps the written bytes) and the `WriteParams.cons` false-only
mutant (no exhaustion after a write), each killed by a compiling kernel refutation.
"""

import json
from pathlib import Path
import re
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "lib"))
from mutant_build import (HarnessError, Measurement, Variant, build_variants, configure, dependents,  # noqa: E402
                          errors, harness_main, module_graph, observer_options, run_lean)

# Measured peak resident sets of this leg's Lean processes, each with its Lean thread count and run
# (mutant_build.configure: the largest is the declared peak, the most threads the thread cap).
MEASUREMENTS = [
    Measurement(1266, 1, "x86-64 Linux, CI run 46934101647"),
    Measurement(1308, 1, "x86-64 Linux, R-0743 window 4a, 2026-12-03"),
]

CONTROL = Path("Concrete/Memory/TransferRollbackControl.lean")
CONTRACTS = Path("Concrete/Interfaces/Contracts.lean")
CONTRACTS_MODULE = "Concrete.Interfaces.Contracts"
# Modules that prove facts about `Step` or `WriteParams` and so must stay out of the closure.
EXCLUDED = ("Concrete.Memory.Execution", "Concrete.Memory.Refinement", "Concrete.Memory.TransferProgress")
NAMESPACE = "Concrete.Memory.TransferRollbackControl"

# The pinned statements, exactly as the control states them.
PINS = {
    "exhaustion_at_head": """
    (program true).StepOutcome (language := Language) forced (openByte 2) true ∧
      (openByte 2).bytes = forced.bytes""",
    "exhausting_write_path": """
    ∃ partialState, (program true).StepOutcome (language := Language) forced partialState true ∧
      partialState.bytes ≠ forced.bytes""",
    "rollback_after_write": """
    (program true).HandoffWF (language := Language) ∧ exec.finite (program true) forced ∧
    (∃ partialState, (program true).StepOutcome (language := Language) forced partialState true ∧
      partialState.bytes ≠ forced.bytes) ∧
    exec.step (program true) forced {forced with resourceExhausted := true} ∧
    exec.result (program true) {forced with resourceExhausted := true} .resourceExhausted ∧
    ∀ next, exec.step (program true) forced next → next = {forced with resourceExhausted := true}""",
    "head_only_rollback": """
    (∃ partialState, headOnly.StepOutcome (language := Language) headState partialState true) ∧
    ∀ next, headOnly.Step (language := Language) headState next → next.bytes = headState.bytes""",
}

# Kernel refutations, one per mutant: each proves the negation of a claim the pristine control
# proves (so it never compiles without its mutant).
PROBES = {
    "probe_rollback_keeps_written_bytes": """
theorem probe_rollback_keeps_written_bytes :
    ¬ ∀ next, exec.step (program true) forced next → next.bytes = forced.bytes := by
  intro restores
  obtain ⟨partialState, outcome, differs⟩ := exhausting_write_path
  let kept : State := {forced with resourceExhausted := true, bytes := partialState.bytes}
  have step : exec.step (program true) forced kept := by
    with_unfolding_all exact ⟨rfl, ⟨partialState, outcome, rfl⟩, [], rfl⟩
  exact differs (restores kept step)""",
    "probe_no_exhaustion_after_write": """
theorem probe_no_exhaustion_after_write :
    ¬ ∃ partialState, (program true).StepOutcome (language := Language) forced partialState true ∧
      partialState.bytes ≠ forced.bytes := by
  rintro ⟨partialState, outcome, differs⟩
  obtain ⟨path, -⟩ := jump_outcome true rfl outcome
  cases path with
  | exhausted _ => exact differs rfl""",
    # Not a refutation: it compiles under the bytes-only mutant only by citing the failed target,
    # whose uniqueness clause is false there. The taint check must refuse it (`CONTROLS`).
    "probe_cites_target": """
theorem probe_cites_target : False := by
  obtain ⟨partialState, outcome, differs⟩ := exhausting_write_path
  let kept : State := {forced with resourceExhausted := true, bytes := partialState.bytes}
  have step : exec.step (program true) forced kept := by
    with_unfolding_all exact ⟨rfl, ⟨partialState, outcome, rfl⟩, [], rfl⟩
  have unique := rollback_after_write.2.2.2.2.2 kept step
  have restored : kept.bytes = forced.bytes := by rw [unique]
  exact differs restored""",
}

STEP_CLAUSE = (
    "    next = {state with resourceExhausted := true} ∧\n"
    "      ∃ partialState, memory.StepOutcome state partialState true startDefinitions"
)
CONS = (
    "  | cons {ty} {place : MemoryPlace _ ty} {params value values state started stored next exhausting ceiling} :\n"
    "      (if state.live.contains place.logical.root then started = state\n"
    "        else memory.Begins state place.logical.root started ceiling) →\n"
    "      memory.Writes started place value stored ceiling →\n"
    "      WriteParams memory params values stored next exhausting ceiling →\n"
    "      WriteParams memory (⟨ty, place⟩ :: params) (value :: values) state next exhausting ceiling"
)


def replace_once(text, old, new):
    """`text` with its one occurrence of `old` replaced; anything else is a harness error, so an
    edit to the anchor cannot turn a replacement into a silent no-op."""
    if text.count(old) != 1:
        raise HarnessError(f"expected one occurrence of {old!r} in {text!r}")
    return text.replace(old, new)


# The binder stays, in its place and typed, so positional patterns over `cons` keep their meaning.
# Every occurrence of `exhausting` in CONS is replaced, each exactly once.
def cons_false_only():
    text = replace_once(CONS, "stored next exhausting ceiling}", "stored next} {exhausting : Bool} {ceiling}")
    text = replace_once(text, "params values stored next exhausting ceiling →", "params values stored next false ceiling →")
    text = replace_once(text, "state next exhausting ceiling", "state next false ceiling")
    if "exhausting ceiling" in text:
        raise HarnessError(f"the false-only mutant still threads `exhausting`: {text!r}")
    return text
UNAVAILABLE = "(¬ memory.ParamSpaceFits (⟨ty, place⟩ :: params) state) →"

# (label, old, new, target, probe); every one must be killed.
MUTANTS = [
    ("bytes-only Step: an exhausted step commits the abandoned state's bytes", STEP_CLAUSE,
     "    ∃ partialState, memory.StepOutcome state partialState true startDefinitions ∧\n"
     "      next = {state with resourceExhausted := true, bytes := partialState.bytes}",
     "rollback_after_write", "probe_rollback_keeps_written_bytes"),
    ("WriteParams.cons false-only: no exhaustion after a write", CONS, cons_false_only,
     "exhausting_write_path", "probe_no_exhaustion_after_write"),
]
# Disabling failure altogether: Contracts' own progress theorem (ParamsValid.exhausted_of_no_space)
# no longer type-checks, at `WriteParams.exhausted`.
NO_FAILURE = ("WriteParams.exhausted impossible", UNAVAILABLE, "False →")
# Controls, with their expected verdicts. A Step whose conjuncts are swapped means the same: its
# target's proof script breaks but its probe cannot compile, so it is not a kill (`not-refuted`),
# and `head_only_rollback`, whose proof does not depend on the branch's shape, still compiles. The
# bytes-only mutant observed through a probe that cites the failed target is not a kill either:
# the probe compiles, but only through `sorryAx` (`tainted`, distinct from a probe that does not
# compile, so the control proves the taint branch is reached). A
# Step whose docstring changes survives: rebuilding the closure alone kills nothing.
STEP_DOC = "A failed reservation inside a compound transfer commits no partial writes or effects."
CONTROLS = [
    ("control: Step conjuncts swapped", STEP_CLAUSE,
     "    (∃ partialState, memory.StepOutcome state partialState true startDefinitions) ∧\n"
     "      next = {state with resourceExhausted := true}",
     "rollback_after_write", "probe_rollback_keeps_written_bytes", "not-refuted"),
    ("control: a probe that compiles only through its failed target", STEP_CLAUSE,
     "    ∃ partialState, memory.StepOutcome state partialState true startDefinitions ∧\n"
     "      next = {state with resourceExhausted := true, bytes := partialState.bytes}",
     "rollback_after_write", "probe_cites_target", "tainted"),
    ("control: Step docstring reworded", STEP_DOC,
     "A failed reservation inside a compound transfer commits none of its writes or effects.",
     "rollback_after_write", "probe_rollback_keeps_written_bytes", "survived"),
]

# Must compile without `sorryAx` under every mutant: they cannot depend on any target.
INDEPENDENT = ("head_only_rollback", "pin_head_only_rollback")
AXIOMS = "#print axioms "
DECLARATION = re.compile(r"^(?:@\[[^\]]*\]\s*)?(?:(?:private|protected|noncomputable|partial)\s+)*"
                         r"(?:theorem|lemma|def|abbrev|instance|example|structure|inductive|opaque)\b\s*([^\s:({\[]*)")


def code(text):
    """`text` without Lean comments (block comments do not nest in the files checked here)."""
    text = re.sub(r"/-.*?-/", "", text, flags=re.S)
    return re.sub(r"--[^\n]*", "", text)


# An equation-lemma owner line (ISS-0085) for a family every definition has. It realizes the
# equations of whatever definition the name denotes, a mutant's included, so it cannot break.
OWNER_LINE = re.compile(r"^#guard_msgs \(drop info\) in #print axioms \S+\.(?:eq_def|eq_1|eq_unfold)$", re.M)


def check_closure(graph):
    reached = [module for module in EXCLUDED if module in graph]
    if reached:
        raise SystemExit(f"{CONTROL}'s import closure reaches {', '.join(reached)}, which prove facts "
                         "about Step or WriteParams")
    for module in dependents(graph, {CONTRACTS_MODULE}):
        if module == CONTRACTS_MODULE:
            continue
        path = Path(*module.split(".")).with_suffix(".lean")
        if re.search(r"\bStep\b|\bWriteParams\b", OWNER_LINE.sub("", code(path.read_text(encoding="utf-8")))):
            raise SystemExit(f"{path} imports Contracts, is in the control's closure and names Step or "
                             "WriteParams: a mutant of either would break it")
    print(f"ok   {CONTROL}: {len(graph)} modules in its closure, none of {', '.join(EXCLUDED)}; "
          f"no rebuilt module but Contracts names Step or WriteParams", flush=True)


def queried(probes):
    """The declarations whose axioms the observed text prints."""
    return [*PINS, *(f"pin_{name}" for name in PINS), *probes]


def observed_text(probes):
    pins = "\n".join(f"theorem pin_{name} :{statement} :=\n  {name}\n" for name, statement in PINS.items())
    queries = "".join(f"{AXIOMS}{name}\n" for name in queried(probes))
    return (CONTROL.read_text(encoding="utf-8") + f"\nnamespace {NAMESPACE}\n\n"
            "open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface\n\n"
            + pins + "".join(PROBES[probe] + "\n" for probe in probes) + "\n" + queries
            + f"\nend {NAMESPACE}\n")


def failing_declarations(text, output):
    """({declaration name: [error, ...]}, {queried name: depends on sorryAx}) for a `lean --json`
    run on `text`. An error in a `#print axioms` query belongs to the queried name, so a queried
    declaration that does not exist fails; a queried name without an answer is a harness error."""
    starts, queries = [], {}
    for number, line in enumerate(text.splitlines(), start=1):
        match = DECLARATION.match(line)
        if line.startswith(AXIOMS):
            queries[number] = line.removeprefix(AXIOMS).strip()
            starts.append((number, queries[number]))
        elif match:
            starts.append((number, match.group(1) or f"example@{number}"))
    found = {}
    for line, error in errors(output):
        owner = next((name for start, name in reversed(starts) if line is not None and start <= line), None)
        if owner is None:
            raise HarnessError(f"an error outside every declaration (line {line}): {error}")
        found.setdefault(owner, []).append(error)
    tainted = {}
    for row in output.splitlines():
        if row.startswith("{"):
            message = json.loads(row)
            line = message.get("pos", {}).get("line")
            if message.get("severity") == "information" and line in queries:
                tainted[queries[line]] = tainted.get(queries[line], False) or "sorryAx" in message["data"]
    missing = [name for line, name in queries.items() if name not in tainted and name not in found]
    if missing:
        raise HarnessError(f"no `#print axioms` answer for {', '.join(missing)}")
    return found, {name for name, sorry in tainted.items() if sorry}


def observe_control(variant, probes):
    """({declaration: errors}, tainted declarations) for the control compiled with the pins and
    `probes` in `variant`."""
    text = observed_text(probes)
    observed = variant.directory / "observed" / CONTROL.name
    observed.parent.mkdir()
    observed.write_text(text, encoding="utf-8")
    result = run_lean(["--json", observed], variant.env, observer_options(CONTROL))
    if result.returncode not in (0, 1) or (result.returncode == 1) != bool(errors(result.stdout)):
        raise HarnessError(f"{variant.label}: unexpected Lean result (exit {result.returncode})\n"
                           f"{result.stdout}{result.stderr}")
    return failing_declarations(text, result.stdout)


def first_lines(failing):
    return "; ".join(f"{name}: {errs[0].splitlines()[0]}" for name, errs in sorted(failing.items()))


def mutant_verdict(variant, target, probe):
    """(verdict, detail) for a pinned-theorem mutant."""
    if variant.failure is not None:
        failure = variant.failure
        return "mutant-inconsistent", (f"{failure.module} ({failure.cause}) does not compile: "
                                       + "; ".join(error.splitlines()[0] for _, error in failure.errors()[:3]))
    problems = variant.problems()
    if problems:
        raise HarnessError(f"{variant.label}: the variant is inconsistent: {'; '.join(problems)}")
    failing, tainted = observe_control(variant, [probe])
    others = {name: errs for name, errs in failing.items() if name not in (target, probe)}
    if others:
        return "overkilled", f"also fails at {first_lines(others)}"
    dependent = sorted(name for name in INDEPENDENT if name in tainted)
    if dependent:
        return "overkilled", f"{', '.join(dependent)} compile only through a failed declaration"
    if target not in failing:
        return "survived", f"{target} compiles"
    if probe in failing:
        return "not-refuted", f"{target} fails but {probe} does not compile: {first_lines({probe: failing[probe]})}"
    if probe in tainted:
        return "tainted", f"{target} fails but {probe} compiles only through a failed declaration (sorryAx)"
    through = sorted(tainted - {target})
    return "killed", (f"{target} fails ({failing[target][0].splitlines()[0]}), {probe} compiles without sorryAx, "
                      f"every other declaration compiles"
                      + (f"; tainted by {target}: {', '.join(through)}" if through else ""))


def no_failure_verdict(variant):
    failure = variant.failure
    if failure is None:
        return "survived", "Contracts compiles with WriteParams.exhausted disabled"
    found = [error for _, error in failure.errors()]
    if not failure.changed or not found or not all("WriteParams.exhausted" in e and "False" in e for e in found):
        return "mutant-inconsistent", f"{failure.module} ({failure.cause}) fails elsewhere: {found[:3]}"
    return "killed", f"Contracts rejects it at WriteParams.exhausted ({len(found)} errors)"


def pristine_verdict(variant):
    variant.require_built()
    failing, tainted = observe_control(variant, list(PROBES))
    unexpected = {name: errs for name, errs in failing.items() if name not in PROBES}
    if unexpected:
        raise SystemExit(f"the pristine control fails: {first_lines(unexpected)}")
    if tainted - set(PROBES):
        raise SystemExit(f"pristine declarations depend on sorryAx: {', '.join(sorted(tainted - set(PROBES)))}")
    compiled = [probe for probe in PROBES if probe not in failing]
    if compiled:
        raise SystemExit(f"probes compile without their mutants: {', '.join(compiled)}")
    return "ok", f"every pinned declaration compiles; probes {', '.join(PROBES)} do not"


def literal_copy_variants():
    interface = Path("ConcreteSpec/StageInterface.lean")
    source = interface.read_text()
    field = "  literalCopy : ∀ ty bytes v, literal ty bytes = some v → operands.isCopy ty = true"
    proof = (
        "  literalCopy := by\n"
        "    intro ty bytes value h\n"
        "    cases ty with\n"
        "    | scalar _ => rfl\n"
        "    | nominal _ => contradiction"
    )
    if source.count(field) != 1 or source.count(proof) != 1:
        raise HarnessError("literalCopy mutation anchors changed")
    roots = ["ConcreteSpec.StageInterface"]
    graph = module_graph(roots)
    weak = source.replace(field, "  literalCopy : True").replace(proof, "  literalCopy := trivial")
    return [
        Variant("linear literal witness control", roots, {}, graph),
        Variant("literalCopy weakened", roots, {interface: weak}, graph),
    ]


def literal_copy_verdict(variant):
    variant.require_built()
    probe = variant.directory / "LinearLiteral.lean"
    probe.write_text("""import ConcreteSpec.StageInterface

open ConcreteSpec.Core ConcreteSpec.StageInterface

def badType : DeclId := ⟨earlyEntry.module, ⟨"Linear"⟩⟩

def admitsLinearLiteral : CoreLanguage :=
  { sliceLanguage slice0 with
    literal := fun _ _ => some (.other badType)
    literalCopy := True.intro }

theorem linear_literal_admitted :
    admitsLinearLiteral.literal (.nominal badType) [] = some (.other badType) ∧
    admitsLinearLiteral.operands.isCopy (.nominal badType) = false := ⟨rfl, rfl⟩

#print axioms linear_literal_admitted
""")
    result = run_lean(["--json", probe], variant.env, observer_options(probe))
    found = errors(result.stdout)
    if variant.label == "linear literal witness control":
        if result.returncode == 1 and len(found) == 1 and "True.intro" in found[0][1]:
            return "ok", "the original law rejects construction of the witness"
    elif result.returncode == 0 and "linear_literal_admitted" in result.stdout and "sorryAx" not in result.stdout:
        return "killed", "the kernel proves that the weakened law admits a linear literal"
    raise HarnessError(f"{variant.label}: unexpected linear-literal verdict\n{result.stdout}{result.stderr}")


def address_variants():
    formation = Path("Concrete/Interfaces/Formation.lean")
    source = formation.read_text()
    roots = [Path("ConcreteChecks/StageInterfaces/Memory/AddressFormation.lean")]
    graph = module_graph(roots)
    old = (
        "    (memory : Memory lang profile) : Prop :=\n"
        "  ∀ fn ∈ memory.functions, ∀ b ∈ fn.2.2.blocks.toList, ∀ op ∈ b.body,\n"
        "    ∀ addr ∈ op.instruction.addressOperands, addr.2.storage = .materialized"
    )
    check = (
        "    (memory : Memory lang profile) : Bool :=\n"
        "  memory.functions.all fun fn => fn.2.2.blocks.toList.all fun b => b.body.all fun op =>\n"
        "    op.instruction.addressOperands.all fun addr => addr.2.storage == .materialized"
    )
    proof = (
        "  simp only [checkAddressesMaterialized, AddressesMaterialized, List.all_eq_true, beq_iff_eq]"
    )
    if any(source.count(anchor) != 1 for anchor in (old, check, proof)):
        raise HarnessError("address-materialization mutation anchors changed")
    mutant = (source.replace(old, "    (_memory : Memory lang profile) : Prop := True")
              .replace(check, "    (_memory : Memory lang profile) : Bool := true")
              .replace(proof, "  simp [checkAddressesMaterialized, AddressesMaterialized]"))
    return [
        Variant("address operand clause control", roots, {}, graph),
        Variant("address materialization omitted", roots, {formation: mutant}, graph),
    ]


def address_verdict(variant):
    variant.require_built()
    [path] = variant.roots
    text = path.read_text()
    if variant.label == "address operand clause control":
        result = run_lean(["--json", path], variant.env, observer_options(path))
        if result.returncode == 0:
            return "ok", "the clause accepts materialized addresses and rejects virtual addresses"
    else:
        witness = """
theorem virtual_address_admitted (project : Project) (origin : Origin) (profile : Profile) :
    (candidate project origin profile .virtual).checkAddressesMaterialized = true := rfl

#print axioms virtual_address_admitted

"""
        probe = variant.directory / "AddressClauseProbe.lean"
        probe.write_text(text.replace("end StageInterfaceControls.AddressFormation",
                                      witness + "end StageInterfaceControls.AddressFormation"))
        reject_start = next(i for i, line in enumerate(text.splitlines(), 1)
                            if line.startswith("theorem rejects_virtual_address"))
        result = run_lean(["--json", probe], variant.env, observer_options(path))
        found = errors(result.stdout)
        if (result.returncode == 1 and found and all(
                line in (reject_start, reject_start + 1) and "checkAddressesMaterialized" in error
                for line, error in found)
                and "virtual_address_admitted' depends on axioms:" in result.stdout
                and "sorryAx" not in result.stdout):
            return "killed", "the omitted clause admits a virtual address"
    raise HarnessError(f"{variant.label}: unexpected address verdict\n{result.stdout}{result.stderr}")


def adapt_hosted_step_proofs(source, view, shape):
    """The mutants still preserve effects and leave the source observation unchanged."""
    effects_head = f"theorem {view}.step_effects "
    absent_head = f"theorem {view}.terminalObservation_none_of_step "
    equality = "⟨⟨_, _⟩, eq⟩" if shape == "swapped" else "⟨_, _, eq⟩"
    witness = "⟨⟨p, hP⟩, -⟩" if shape == "swapped" else "⟨p, hP, -⟩"
    start = source.index(effects_head)
    end = source.index("\n\n", start)
    effects = replace_once(source[start:end],
                           "    · obtain ⟨rfl, -⟩ := hS\n      exact ⟨[], by simp⟩",
                           f"    · obtain {equality} := hS\n      exact ⟨[], by rw [eq]; simp⟩")
    source = source[:start] + effects + source[end:]
    start = source.index(absent_head)
    end = source.index("\n\n", start)
    absent = replace_once(source[start:end], "⟨-, p, hP⟩", witness)
    return source[:start] + absent + source[end:]


REG_VIEW_STEP = (
    "    n = {s with resourceExhausted := true} ∧ ∃ p, rv.StepOutcome s p true"
)
REG_VIEW_COMMITS = (
    "    ∃ p, rv.StepOutcome s p true ∧ n = {s with resourceExhausted := true, bytes := p.bytes}"
)
REG_VIEW_CONTROL = Path("Concrete/Memory/RegViewTransferRollbackControl.lean")
REG_VIEW_NAMESPACE = "Concrete.Memory.RegViewTransferRollbackControl"
REG_VIEW_PROBE = """
open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.TransferRollbackControl

theorem probe_committed_register_bytes :
    ¬ ∀ next, groupedView.Step (language := Language) (openByte 2) next →
      next.resourceExhausted = true → next = {openByte 2 with resourceExhausted := true} := by
  intro rollback
  obtain ⟨abandoned, run, differs⟩ := grouped_exhausting_write
  let kept : State := {openByte 2 with resourceExhausted := true, bytes := abandoned.bytes}
  have step : groupedView.Step (language := Language) (openByte 2) kept := by
    with_unfolding_all exact ⟨abandoned, run, rfl⟩
  exact differs (congrArg (·.bytes) (rollback kept step rfl))

#print axioms grouped_transfer_rollback
#print axioms probe_committed_register_bytes
"""
SYNTHETIC_TRAP = "  | .synthetic _ _ => none"


def register_view_variants(source):
    graph = module_graph([REG_VIEW_CONTROL])
    failure = replace_once(source, REG_VIEW_STEP, REG_VIEW_COMMITS)
    failure = adapt_hosted_step_proofs(failure, "RegView", "bytes")
    start = source.index("def RegView.opTrap ")
    end = source.index("\n\n", start)
    trap = replace_once(source[start:end], SYNTHETIC_TRAP,
                        "  | .synthetic _ _ => rv.metaView.origins.head?.map (fun origin => (.overflow, origin))")
    trap = source[:start] + trap + source[end:]
    roots = [REG_VIEW_CONTROL]
    return [
        Variant("register transfer rollback control", roots, {}, graph),
        Variant("RegView.Step commits abandoned bytes", roots, {CONTRACTS: failure}, graph,
                skip=["Concrete.Memory.RegViewTransferRollbackControl"]),
        Variant("RegView.opTrap observes synthetic glue", roots, {CONTRACTS: trap}, graph),
    ]


def register_view_verdict(variant):
    if variant.label == "RegView.opTrap observes synthetic glue":
        failure = variant.failure
        if failure is None or failure.module != CONTRACTS_MODULE:
            raise HarnessError(f"{variant.label}: Contracts did not reject the mutation")
        mutated = variant.changes[CONTRACTS]
        start = next(i for i, line in enumerate(mutated.splitlines(), 1)
                     if line.startswith("theorem RegView.terminalObservation_none_of_step"))
        end = next(i for i, line in enumerate(mutated.splitlines(), 1)
                   if line.startswith("theorem RegView.hostedResult_none_of_step"))
        found = failure.errors()
        if found and all(line is not None and start <= line < end for line, _ in found):
            return "killed", "the observation proof rejects a trap result from synthetic glue"
        raise HarnessError(f"{variant.label}: unexpected build failure {found}")

    variant.require_built()
    probe = variant.directory / "RegViewRollback.lean"
    text = REG_VIEW_CONTROL.read_text() + f"\nnamespace {REG_VIEW_NAMESPACE}\n" + REG_VIEW_PROBE + f"\nend {REG_VIEW_NAMESPACE}\n"
    probe.write_text(text)
    result = run_lean(["--json", probe], variant.env, observer_options(REG_VIEW_CONTROL))
    failing, tainted = failing_declarations(text, result.stdout)
    if result.returncode != 1:
        raise HarnessError(f"{variant.label}: unexpected Lean result (exit {result.returncode})")
    if variant.label == "register transfer rollback control":
        if set(failing) == {"probe_committed_register_bytes"} and "grouped_transfer_rollback" not in tainted:
            return "ok", "the rollback pin compiles and the refutation fails"
    elif set(failing) == {"grouped_transfer_rollback"} and "probe_committed_register_bytes" not in tainted:
        return "killed", "the rollback pin fails and the kernel proves that bytes can be committed"
    raise HarnessError(f"{variant.label}: unexpected observer failures {first_lines(failing)}, tainted {tainted}")


def main():
    configure(MEASUREMENTS)
    source = CONTRACTS.read_text(encoding="utf-8")
    graph = module_graph([CONTROL])
    check_closure(graph)
    labels, variants, verdicts = [], [], {}
    pristine = Variant("pristine", [CONTROL], {}, graph)
    verdicts["pristine"] = pristine_verdict
    variants.append(pristine)
    expected = {label: "killed" for label, *_ in [*MUTANTS, NO_FAILURE]}
    expected.update({label: verdict for label, *_, verdict in CONTROLS})
    for label, old, new, target, probe in [*MUTANTS, (*NO_FAILURE, None, None),
                                           *(control[:5] for control in CONTROLS)]:
        new = new() if callable(new) else new
        count = source.count(old)
        if count != 1:
            print(f"verdict\t{label}\tanchor-missing\t{count} occurrences of the mutated text in {CONTRACTS}",
                  flush=True)
            labels.append((label, "anchor-missing"))
            continue
        patched = source.replace(old, new)
        if old == STEP_CLAUSE:
            shape = "swapped" if "bytes :=" not in new else "bytes"
            patched = adapt_hosted_step_proofs(patched, "Memory", shape)
        variant = Variant(label, [CONTROL], {CONTRACTS: patched}, graph)
        verdicts[label] = (no_failure_verdict if target is None else
                           lambda v, target=target, probe=probe: mutant_verdict(v, target, probe))
        variants.append(variant)
    for variant in literal_copy_variants():
        variants.append(variant)
        verdicts[variant.label] = literal_copy_verdict
    for variant in address_variants():
        variants.append(variant)
        verdicts[variant.label] = address_verdict
    expected.update({
        "linear literal witness control": "ok",
        "literalCopy weakened": "killed",
        "address operand clause control": "ok",
        "address materialization omitted": "killed",
    })
    for variant in register_view_variants(source):
        variants.append(variant)
        verdicts[variant.label] = register_view_verdict
        expected[variant.label] = "ok" if variant.label == "register transfer rollback control" else "killed"
    results = build_variants(variants, lambda variant: verdicts[variant.label](variant))
    for variant, (verdict, detail) in zip(variants, results):
        print(f"verdict\t{variant.label}\t{verdict}\t{detail} ({variant.summary()})", flush=True)
        if variant is not pristine:
            labels.append((variant.label, verdict))
    wrong = [f"{label}: {verdict}, expected {expected[label]}" for label, verdict in labels
             if verdict != expected[label]]
    if wrong:
        raise SystemExit("unexpected verdicts: " + "; ".join(wrong))
    print(f"ok   every memory-exhaustion mutant is killed ({len(MUTANTS) + 5}); "
          f"the controls are {', '.join(verdict for *_, verdict in CONTROLS)}", flush=True)


if __name__ == "__main__":
    harness_main(main)
