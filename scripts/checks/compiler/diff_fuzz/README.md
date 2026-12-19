# Slice 0 differential testing corpus

Generate the corpus from the repository root. The output directory must be
absent and its parent must exist.

```sh
nix develop -c env LEAN_NUM_THREADS=4 lake env lean -M 16000 --run \
  scripts/checks/compiler/diff_fuzz/Slice0.lean generate slice0-v2:20261207:0 64 corpus

nix develop -c env LEAN_NUM_THREADS=4 lake env lean -M 16000 --run \
  scripts/checks/compiler/diff_fuzz/Slice0.lean replay slice0-v2:20261207:45 case-45

nix develop -c env LEAN_NUM_THREADS=4 lake env lean -M 16000 --run \
  scripts/checks/compiler/diff_fuzz/Slice0.lean self-test
```

A key has the form `slice0-v2:<campaign>:<index>`. Both numbers use canonical
unsigned 64-bit decimal. A campaign starts at index zero. Its mandatory prefix
includes arithmetic and process boundaries, binding reuse, operand and statement
order, LCB boundary chains, and single-defect source templates. The seeded tail
varies expression shape, literals, prior-local reads, statement count, and layout.
It also mutates generated programs with encoding, syntax, and unsupported-operator
cases. Bindings may first be read in any later statement, and a local read can
form a whole expression. Version 2 supersedes the review draft's version 1 keys.
A given key selects the same source bytes independently of the campaign length.
Changes to key-to-source mapping require a new seed version.

Each case has an exact-byte `source.con` and a `record.json` containing the replay
key, source, expected class, and coverage. Source text is UTF-8 when it decodes
successfully. Invalid UTF-8 is stored as a JSON byte array. An overflow prediction
carries the zero-based addition ordinal in evaluation order. Refusal case labels
identify the input defect and are separate from the future located rule IDs.
The 1,024-digit control is a source refusal for an out-of-range literal. The
1,025-digit control records `scanner-exhaustion` with a separate
`sourceRefusal` field for the declarative result. The shrinker preserves this
distinction. The checked LCB boundary chains have 120 through 123 additions,
which lower to 480, 484, 488, and 492 definitions and values. Their source
expectation is exit 42.
`coverage.json` counts cases with each label, once per case. The counts describe
generated inputs. Backend admission and route coverage require observations
from the downstream runners.

After an actual discrepancy, pass its predicate to `shrink`. It must compare the
same routes and recognize the same failure on each candidate. Successive candidates
decrease a structural weight and preserve the expected class. The result is a
local minimum under the implemented reductions. Pass it to `writeCase` to save
`minimized.con`, `minimizedSource`, and `minimizedExpected` alongside the original
and its replay key. In generation and replay, the minimized record fields are null.

The generated corpus gate runs as a separate step in the CI gates shard.
After building `concrete` and `ConcreteChecks.Exhaustive.Expect` (the CI step builds the
latter before its bound), run it locally with:

```sh
nix develop --command lake build concrete ConcreteChecks.Exhaustive.Expect
LEAN_NUM_THREADS=4 nix develop --command bash -ec 'source scripts/checks/lib/gate_env.sh; gate_limits 64 40000; exec bash scripts/checks/lib/bounded.sh 180 lean -M 16000 -DwarningAsError=true --run scripts/checks/compiler/diff_fuzz/Gate.lean'
```

The standalone shared runner calls `bounded_run` for the whole Lean gate.
Its 180-second budget combines the previous 60-second generator and 120-second
corpus budgets. The existing `gate_limits` helper applies the original caps.
On the development host (2026-12-19) the whole gate took 119 s with a peak RSS
of 2.06 GB, of which the campaign took 113 s. The campaign was sized to keep
that margin for the CI runners. 300 cases took 175 s.
The shared watchdog's deadline and retry controls are in
[`lake_packages.sh`](../../lake_packages.sh#L533).

## The comparison with the specification

The gate runs the generator self-test, the planted controls below, and then the
first 200 cases of campaign `slice0-v2:20261207:0`
(`caseCount` in [`Corpus.lean`](Corpus.lean)). Each case, accepted or refused,
mutated and invalid-encoding cases included, is judged on both routes and both
backends, and so is the unmutated program of each mutated case.

- The specification's side is `Exhaustive.specification` on the same source
  bytes at `src/main.con`. It is the evaluator the
  [exhaustive harness](../../../../ConcreteChecks/Exhaustive/Harness.lean)
  and the fixture inventory are judged against. Where the scanner stops at its
  digit limit (`Exhaustive.scannerCutoff`), the compiler must print that
  resource line instead.
- The specification does not model backend resource limits. The boundary
  chains (cases 10 to 13) carry the generator's exact prediction of the LCB
  limit on the checked route (`boundsOf`). The compiler runs them on the checked
  route only, because on the unchecked route each stops at the SSA work limit
  after about 37 s (ISS-0196). The specification still answers both routes.
  Elsewhere, an LCB stop at a resource limit on a program the specification
  gives a return or a trap is the compiler declining. It is counted and listed,
  not judged a disagreement. In the 200 cases these are 23 inputs, all on the
  unchecked route, at the LCB value ceiling (for example 518 values against
  488 for case 36). An LLVM limit, or any limit on a program the specification
  refuses, is a disagreement.
- The compiler's side is what the registered stages report in process on the
  x86-64 Linux profile: `Driver.sourceLimitRefusal` and `Driver.carriers`.
  A refusal is rendered as `concrete build` prints it (`Refusal.renderIn` and
  its exit status). An accepted program's Memory and BIR carriers, the BIR
  being the emitter's input, are evaluated by `Memory.Evaluate.evaluate` and
  `BIR.Evaluate.evaluate`. Each is sound for its registered execution.
- A return must have the same exit status and no stderr. A trap must have the
  same exit status and the same stderr bytes. A refusal must exit 1 with one
  line that opens at the same stage and cites the same rule, revision, line,
  column and byte range (`Exhaustive.printsRefusal`, the predicate the
  exhaustive harness judges a build's stderr with).
- The generator's tree prediction stays its own expectation. It must agree with
  the specification's outcome class on both routes, reported under the subject
  `generator`. It guides shrinking but never decides the verdict.

Any disagreement fails the gate. The gate prints the replay key, every
differing field, and a record that holds the original source and, for the
first three discrepancies, the shrunk one (`report`). Shrinking keeps a candidate only
when the same comparison reports the same subject and outcome classes.

The planted controls go through the same comparison on real results. Eight
change the compiler's observation: a return status, a trap line, a trap status,
a refusal's byte range, its rule revision, its exit status, an LLVM limit in
place of a return, and an LCB limit in place of a refusal. Five change the
specification's answer: a return value, a trap line, a refusal column, a rule
revision, and the lexical stage in place of encoding. Three change the demand:
the source refusal in place of the scanner's limit, the scanner's limit for a
literal at the limit, and another LCB resource at the limit. Each must be
reported, and only on the planted subjects. A last control plants a wrong
return and shrinks it through the same comparison to the smallest return it
changes.

On 2026-12-19 the 200 cases (249 inputs with the repaired programs) showed no
disagreement between the compiler and the specification. Every label that
`requiredCoverage` names occurs in the campaign. The gate prints the campaign's
`coverage.json` counts.

## Integration dependencies

- What this gate covers of the
  [differential closure condition](../../../../docs/decisions.md#closure-2026-12-07-differential):
  the in-process comparison above. What it does not cover: the emitted bytes are
  not run. Assembly, linking and the native images are judged only by the
  exhaustive harness and by the installed campaign below. That campaign is not
  in scope here, and the owner is being asked to move it after slice 0. The
  condition is not recorded as met.
- After 7d, wire the installed CLI's checked and unchecked routes for both
  backends on all three targets. Compare exact return/trap observations,
  including stderr and trap location, and distinguish compiler refusal, backend
  limits, timeout, and infrastructure failure. Include target, route, backend,
  and effective policy in discrepancy records. Run the installed campaign and
  qualify its discrepancy predicates with the wrong-result and trap mutants.
- Manifest generation and manifest-policy differential checks belong to the
  follow-up campaign alongside the installed runner.
