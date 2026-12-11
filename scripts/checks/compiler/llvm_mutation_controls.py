"""Qualify exact LLVM output and the BIR oracle against isolated printer mutations.

Usage: llvm_mutation_controls.py FIXTURES, the Lean file of the LLVM fixtures (mutation_controls.sh
llvm owns its path and builds its import closure with `lake setup-file`). Run with
`lake env python3 -B` inside the Nix devshell and under the compiler test gate's time and memory
bounds. Each mutant rebuilds the mutated
module and every module the fixtures load that imports it, from Lean's import graph; all mutants
share one bounded build pool (scripts/checks/lib/mutant_build.py). A mutant whose loaded modules
are inconsistent, or whose library does not compile, is a harness error (exit 2).
"""

import os
from pathlib import Path
import sys
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "lib"))
from mutant_build import (HarnessError, Measurement, Variant, build_variants, configure, harness_main,  # noqa: E402
                          module_graph, observer_options, run_lean, run_measured)

# Measured peak resident sets of this leg's Lean processes, each with its Lean thread count and run
# (mutant_build.configure: the largest is the declared peak, the most threads the thread cap).
MEASUREMENTS = [
    Measurement(1269, 1, "x86-64 Linux, CI run 46934101647"),
    Measurement(1101, 1, "aarch64-macos, CI run 46934101647"),
]


LLVM = Path("Concrete/Backend/LLVM.lean")
IR = Path("Concrete/Backend/LLVMIR.lean")
RUNTIME = Path("Concrete/Backend/Runtime.lean")
RETURN_LOCAL = "(.integer .u8, operandAt 8 a) (.integer .u32)"
TOKEN = "def Immediate.token (v : Immediate) : String := decimal v.value"
PIECE = "  | .immediate v before after => String.singleton before.char ++ v.token ++ String.singleton after.char"
MUTATIONS = (
    (
        "equal-width copy zero",
        LLVM,
        "(operandAt (Width.ofCore target).bits a) (.immediate (.natural 0))",
        "(operandAt (Width.ofCore target).bits a) (.immediate (.natural 1))",
    ),
    (
        "checked call immediate moved to the local slot",
        LLVM,
        "[(i, operandAt width.bits a), (i, operandAt width.bits b)]",
        "(match a, b with\n"
        "       | .imm .., .reg _ => [(i, operandAt width.bits b), (i, operandAt width.bits a)]\n"
        "       | _, _ => [(i, operandAt width.bits a), (i, operandAt width.bits b)])",
    ),
    (
        "arithmetic encoded at the immediate tag width",
        LLVM,
        "(operandAt width.bits a) (operandAt width.bits b)",
        "(operandAt (match a with | .imm t _ => (toCore t).bits | _ => width.bits) a) "
        "(operandAt (match b with | .imm t _ => (toCore t).bits | _ => width.bits) b)",
    ),
    (
        "trap result word left wider than i32",
        LLVM,
        "(.natural (toBits .u32 (Int.ofNat (256 + s))))",
        "(.natural (256 + s))",
    ),
    (
        "right immediate moved between sibling additions",
        LLVM,
        "phis p j b ++ b.insts.flatMap inst ++ term j b.term) ++\n  [.endFunction]",
        "phis p j b ++ (match b.insts.flatMap inst with\n"
        "      | .instruction (.bin d .add ty lhs (.immediate value)) ::\n"
        "        .instruction (.bin e .add ty' lhs' (.local source)) :: rest =>\n"
        "        if ty == ty' then\n"
        "          .instruction (.bin d .add ty lhs (.local source)) ::\n"
        "          .instruction (.bin e .add ty' lhs' (.immediate value)) :: rest\n"
        "        else b.insts.flatMap inst\n"
        "      | items => items) ++ term j b.term) ++\n  [.endFunction]",
    ),
    (
        "phi predecessor plus one",
        LLVM,
        "(operandAt ((ty pty).integerWidth.getD 1) (args.getD k (.imm .u8 0)), Label.block pred)\n    .instruction",
        "(operandAt ((ty pty).integerWidth.getD 1) (args.getD k (.imm .u8 0)), Label.block (pred + 1))\n    .instruction",
    ),
    (
        "extract indices swapped",
        LLVM,
        "pair (.overflow d) 0),\n     .instruction (.extract (.register f) pair (.overflow d) 1)",
        "pair (.overflow d) 1),\n     .instruction (.extract (.register f) pair (.overflow d) 0)",
    ),
    (
        "trap result word off by one",
        LLVM,
        "(.natural (toBits .u32 (Int.ofNat (256 + s))))",
        "(.natural (toBits .u32 (Int.ofNat (257 + s))))",
    ),
    (
        "return zero-extension target changed from i32 to i64",
        LLVM,
        RETURN_LOCAL,
        "(.integer .u8, operandAt 8 a) (.integer .u64)",
    ),
    (
        "operand encoding plus one",
        LLVM,
        ".immediate (.natural (toBitsAtWidth width v))",
        ".immediate (.natural (toBitsAtWidth width v + 1))",
    ),
    (
        "write descriptor changed to 3",
        RUNTIME,
        "[(i32, .immediate (.natural 2)), (.ptr",
        "[(i32, .immediate (.natural 3)), (.ptr",
    ),
    (
        "switch destinations rotated",
        RUNTIME,
        "(Immediate.natural (toBits .u32 (Int.ofNat i)), Label.trapSite i)",
        "(Immediate.natural (toBits .u32 (Int.ofNat i)), Label.trapSite (i + 1))",
    ),
    (
        "first two switch destinations swapped",
        RUNTIME,
        "(Immediate.natural (toBits .u32 (Int.ofNat i)), Label.trapSite i)",
        "(Immediate.natural (toBits .u32 (Int.ofNat i)), "
        "Label.trapSite (if diagnostics.length < 2 then i else if i = 0 then 1 else if i = 1 then 0 else i))",
    ),
    (
        "Core u64 mapped to LLVM i32",
        IR,
        "| .u64 | .i64 => .u64",
        "| .u64 => .u32\n  | .i64 => .u64",
    ),
    (
        "Core i64 mapped to LLVM i32",
        IR,
        "| .u64 | .i64 => .u64",
        "| .u64 => .u64\n  | .i64 => .u32",
    ),
    (
        "render i32 as i64",
        IR,
        "  | .integer ty => numbered .integer ty.bits",
        "  | .integer .u32 => numbered .integer 64\n  | .integer ty => numbered .integer ty.bits",
    ),
    ("%ret prefix becomes 0", IR, '| .result => "%ret"', '| .result => "0"'),
    (
        "%ret result becomes bare 0",
        IR,
        "| .numbered p n => p.text ++ decimal n",
        '| .numbered .result _ => "0"\n  | .numbered p n => p.text ++ decimal n',
    ),
    *(
        (
            f"render immediate {value} as {spelling}",
            IR,
            TOKEN,
            TOKEN.replace(":= decimal v.value", f':= if v.value = {value} then "{spelling}" else decimal v.value'),
        )
        for value, spelling in [(0, "zeroinitializer"), (0, "-0"), (17, "1_7")]
    ),
    (
        "drop the space before a negative operand",
        IR,
        PIECE,
        '  | .immediate v before after => if v.value = 17 then "-17" ++ String.singleton after.char\n'
        '      else String.singleton before.char ++ v.token ++ String.singleton after.char',
    ),
    (
        "underscore replaces operand comma",
        IR,
        PIECE,
        '  | .immediate v before .comma => String.singleton before.char ++ v.token ++ "_"\n' + PIECE,
    ),
    (
        "left operand duplicated",
        IR,
        "  | .bin dst op ty lhs rhs =>\n    assign dst ++ (arithmetic op ++ text \" \" ++ "
        "typeCode ty ++ arg lhs .comma ++ arg rhs .newline)",
        "  | .bin dst op ty lhs _ =>\n    assign dst ++ (arithmetic op ++ text \" \" ++ "
        "typeCode ty ++ arg lhs .comma ++ arg lhs .newline)",
    ),
)


BENIGN = (
    "double reversal of BIR instructions",
    LLVM,
    "phis p j b ++ b.insts.flatMap inst ++ term j b.term) ++\n  [.endFunction]",
    "phis p j b ++ b.insts.reverse.reverse.flatMap inst ++ term j b.term) ++\n  [.endFunction]",
)

# The fixtures file, set from the one command-line argument by main (mutation_controls.sh owns it).
FIXTURES = None
GOLDEN = Path("tests/golden/slice0_llvm.txt")
NATIVE = "scripts/checks/lib/slice0_native.sh"


def emit(*args, env=None):
    status, stdout, stderr = run_lean(["--run", FIXTURES, *args], env, observer_options(FIXTURES), text=False)
    if status != 0:
        raise HarnessError(f"{FIXTURES} {' '.join(args)} failed (exit {status})\n"
                           f"{stderr.decode('utf-8', errors='replace')}")
    return stdout


def compare_output(actual, expected):
    if actual == expected:
        return True
    # Find the first differing byte, including a missing or surplus suffix.
    offset = next((i for i, (a, b) in enumerate(zip(actual, expected)) if a != b),
                  min(len(actual), len(expected)))
    print(f"LLVM exact output differs at byte {offset}: "
          f"expected {expected[offset:offset + 24]!r}, got {actual[offset:offset + 24]!r}")
    return False


def mutant(label, graph, path, before, after, skip=()):
    """The library with one definition site of `path` changed; every module the fixtures load that
    imports it (from Lean's import graph) is rebuilt against it by `build_variants`."""
    source = path.read_text(encoding="utf-8")
    if source.count(before) != 1 or before == after:
        raise HarnessError(f"{path}: mutation must change exactly one definition site")
    return Variant(label, [FIXTURES], {path: source.replace(before, after)}, graph, skip)


def observe_native(directory, fixture, env=None):
    directory.mkdir(parents=True, exist_ok=True)
    (directory / "llvm.ll").write_bytes(emit(f"{fixture}-module", env=env))
    status, output, _, _ = run_measured(["bash", NATIVE, directory, "-", "llvm"], dict(os.environ))
    if status != 0:
        raise HarnessError(f"{NATIVE} {directory} failed (exit {status})\n"
                           f"{output.decode('utf-8', errors='replace')}")
    status, stdout, stderr, _ = run_measured([directory / "llvm.exe"], dict(os.environ), merge=False)
    return status, stdout, stderr


# Require exact changed observations from valid executables.
DIFFERENTIAL = {
    "operand encoding plus one": ("return", (18, b"", b"")),
    "first two switch destinations swapped": (
        "trap", (134, b"", 'concrete: trap: overflow at src/ñandú "x".con:1:1 (site 0)\n'.encode("utf-8"))
    ),
}


def observe_mutation(variant):
    """The mutant's exact output and, for a differential control, its native observation."""
    variant.require_built()
    output = emit(env=variant.env)
    native = None
    if variant.label in DIFFERENTIAL:
        fixture, _ = DIFFERENTIAL[variant.label]
        native = observe_native(variant.directory / "native", fixture, variant.env)
    return output, native


def judge_mutation(variant, observation, expected, oracles, *, benign=False):
    output, native = observation
    if compare_output(output, expected) != benign:
        raise SystemExit(f"{variant.label}: unexpected exact-output result")
    if variant.label in DIFFERENTIAL:
        fixture, planted = DIFFERENTIAL[variant.label]
        if native == oracles[fixture] or native != planted:
            raise SystemExit(f"{variant.label}: unexpected native observation {native!r}")
        print(f"ok   differential control: {fixture} observation disagrees with the BIR oracle")
    verdict = "preserves exact output" if benign else "rejected by exact output"
    print(f"ok   {variant.label}: {verdict} ({variant.summary()})", flush=True)


def skipped_dependent(graph):
    """Negative control: a mutant that links a dependent of the changed module instead of
    rebuilding it is reported, so a harness that skips one cannot pass."""
    description, path, before, after = next(m for m in MUTATIONS if m[1] == IR)
    rebuilt = mutant("full", graph, path, before, after).rebuilt
    if len(rebuilt) < 2:
        raise HarnessError(f"{path} has no dependent among the fixtures' modules to skip")
    # The last module in build order is imported by no other rebuilt module.
    skipped = rebuilt[-1]
    return mutant(f"control: {description} linking {skipped}", graph, path, before, after,
                  skip={skipped}), path, skipped, rebuilt


def main():
    global FIXTURES
    if len(sys.argv) != 2 or not Path(sys.argv[1]).is_file():
        raise HarnessError("usage: llvm_mutation_controls.py FIXTURES (an existing Lean file)")
    FIXTURES = sys.argv[1]
    configure(MEASUREMENTS)
    missing = DIFFERENTIAL.keys() - {description for description, *_ in MUTATIONS}
    if missing:
        raise HarnessError(f"differential controls without mutations: {', '.join(sorted(missing))}")
    expected = GOLDEN.read_bytes()
    if not compare_output(emit(), expected):
        raise SystemExit(f"LLVM printer drifted from {GOLDEN}")
    print("ok   LLVM full-module and byte-constant exact output", flush=True)
    with tempfile.TemporaryDirectory() as scratch:
        directory = Path(scratch)
        oracles = {}
        for fixture in ("return", "trap", "widths"):
            status, stderr = emit(f"{fixture}-observation").split(b"\n", 1)
            oracles[fixture] = (int(status), b"", stderr)
            if observe_native(directory / fixture, fixture) != oracles[fixture]:
                raise SystemExit(f"unmodified LLVM disagrees with the BIR oracle on {fixture}")
            print(f"ok   unmodified LLVM agrees with the BIR oracle on {fixture}", flush=True)
    graph = module_graph([FIXTURES])
    control, path, skipped, rebuilt = skipped_dependent(graph)
    mutants = [mutant(description, graph, path_, before, after) for description, path_, before, after in MUTATIONS]
    benign = mutant(BENIGN[0], graph, *BENIGN[1:])
    variants = [control, *mutants, benign]

    def observe(variant):
        if variant is control:
            if variant.failure is not None:
                raise HarnessError(f"{variant.label}: {variant.failure}")
            return variant.problems()
        return observe_mutation(variant)

    results = build_variants(variants, observe)
    problems = results[0]
    if not any(skipped in problem for problem in problems):
        raise SystemExit(f"skipping {skipped} when {path} changes went unreported: {problems}")
    print(f"ok   control: a mutant of {path} that links its dependent {skipped} is refused "
          f"({len(rebuilt)} modules rebuilt: {', '.join(rebuilt)})", flush=True)
    for variant, observation in zip(mutants, results[1:-1]):
        judge_mutation(variant, observation, expected, oracles)
    judge_mutation(benign, results[-1], expected, oracles, benign=True)


if __name__ == "__main__":
    harness_main(main)
