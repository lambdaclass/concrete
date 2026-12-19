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
unsigned 64-bit decimal. The key of a mutated case's repaired program, its
program without the mutation, ends in `:repaired`; `replay` refuses it for a case
that is not mutated. A campaign starts at index zero. Its mandatory prefix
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
It loads its imports already built. `Gate.lean imports` prints them: the imports
of `Corpus.lean` and `Slice0.lean` as Lean parses their headers, but `Slice0`,
which the gate builds itself, and the toolchain's `Init`, `Std` and `Lean`. The
CI step builds exactly these before its bound starts. Run it locally with:

```sh
LEAN_NUM_THREADS=4 nix develop --command bash -ec 'imports=$(lean --run scripts/checks/compiler/diff_fuzz/Gate.lean imports); lake build $imports'
LEAN_NUM_THREADS=4 nix develop --command bash -ec 'source scripts/checks/lib/gate_env.sh; gate_limits 64 40000; exec bash scripts/checks/lib/bounded.sh 180 lean -M 16000 -DwarningAsError=true --run scripts/checks/compiler/diff_fuzz/Gate.lean'
LEAN_NUM_THREADS=4 nix develop --command bash -ec 'source scripts/checks/lib/gate_env.sh; gate_limits 64 40000; exec bash scripts/checks/lib/bounded.sh 120 lean -M 16000 -DwarningAsError=true --run scripts/checks/compiler/diff_fuzz/Gate.lean orchestration'
```

The third command is the gate's orchestration check (below), which CI runs
after the gate, under its own bound.

The standalone shared runner calls `bounded_run` for the whole Lean gate.
Its 180-second budget combines the previous 60-second generator and 120-second
corpus budgets. The existing `gate_limits` helper applies the original caps.
On the development host (2026-12-19) the whole gate took 142 s with a peak RSS
of 2.09 GB, of which the campaign took 119 s; the generator build, its self-test
and the 29 controls took the remaining 23 s. The
campaign was sized to keep a margin for the CI runners; 300 cases took 175 s
before this change. Shrinking stops 160 s after `Gate.lean` starts
(`shrinkDeadline`; `Gate.lean` passes its start as `SLICE0_GATE_STARTED`), which
is after Lean has loaded it, a moment after the bound starts. A run the bound
stops prints nothing (`bounded_run`), so the deadline is what lets a failing gate
end within the bound with its records.
The shared watchdog's deadline and retry controls are in
[`lake_packages.sh`](../../lake_packages.sh#L533).

## The comparison with the specification

The gate runs the generator self-test, the planted controls below, and then the
first 200 cases of campaign `slice0-v2:20261207:0`
(`caseCount` in [`Corpus.lean`](Corpus.lean)). Each case, accepted or refused,
mutated and invalid-encoding cases included, and the repaired program of each
mutated case, is judged on both backends, and on both routes except the
boundary chains (cases 10 to 13), which run on the checked route only.

- The specification's side is `Exhaustive.specification` on the same source
  bytes at `src/main.con`. It is the evaluator the
  [exhaustive harness](../../../../ConcreteChecks/Exhaustive/Harness.lean)
  and the fixture inventory are judged against. Where the scanner stops at its
  digit limit (`Exhaustive.scannerCutoff`), the compiler must print that
  resource line instead. The specification answers both routes for every case.
- The compiler's side is `Driver.buildCarriers` on the x86-64 Linux profile:
  the checks of `concrete build` in their order (the `.con` rule and the source
  limits, the chain, the LCB body assembly), with the chain of the route. On the checked
  route its refusal is `Driver.buildRefusal`, which is defined as that refusal
  and stated with the registered chain by `buildRefusal_eq_build`;
  `concrete build` does not run the unchecked route. A refusal is rendered as
  `concrete build` prints it (`Refusal.renderIn` and its exit status). An
  accepted program's Memory and BIR carriers, the registered run's
  (`buildCarriers_built`), are evaluated by `Memory.Evaluate.evaluate` and
  `BIR.Evaluate.evaluate`. Each is sound for its registered execution.
- A return must have the same exit status and no stderr. A trap must have the
  same exit status and the same stderr bytes. A refusal must exit 1 with one
  line that opens at the same stage and cites the same rule, revision, line,
  column and byte range (`Exhaustive.printsRefusal`, in
  [`Print.lean`](../../../../ConcreteChecks/Exhaustive/Print.lean), the
  predicate the exhaustive harness judges a build's stderr with).
- The specification does not model the LCB backend's job limits. Where LCB
  gives an answer, or stops with exit 2 after the run reached the emitter, the
  gate measures the emitted LCB body: the run's output, or the registered
  emitter's output before its job validation on the BIR carrier the run handed
  it (`Driver.handoff`; `Driver.carriers` is defined as `handoff` and then
  the emitter). It lists the sizes the validator limits with its limits, in the
  order the validator checks them (`Backend.LCBLimits.sizes`, which `mem_sizes`
  proves is exactly `BodySize`). Where a size is above its limit and the
  specification gives a return or a trap on that route, the compiler must stop
  with exit 2 and the line of the first size above its limit
  (`firstAbove`; `validateJob_first` proves that a job-limit refusal states
  exactly that size). Anywhere else it must give the specification's answer.
  Every other resource stop, LLVM's included, is a disagreement. The gate
  lists each accepted stop with that size and the line printed, and the set of
  inputs that stop, with their subject and resource, is pinned
  (`expectedStops`) and compared input by input: an input whose stops are not
  the pins on its key (a duplicated pin included) fails the gate and gets a
  replay record (the case itself, where the comparison agreed on it). The gate
  passes all of `expectedStops`: a pin whose key is no input of the campaign
  (an index outside it, the repaired key of a case that is not mutated, or a
  malformed key) fails it with no record, since there is no input, and so do
  pins not in campaign order.
- The generator's tree prediction is also checked, but the compiler is never
  judged against it. It must agree with the specification's outcome class on
  both routes, and on the checked route of each boundary chain with the first
  size above its limit (none at 120 additions; 484 and 488 definitions against
  480, then 492 values against 488). A disagreement is a discrepancy under the
  subject `generator` and fails the gate like any other.
- The boundary chains run on the checked route only, because on the unchecked
  route each stops at the SSA work limit after about 37 s (ISS-0196), which the
  exhaustive harness's inventory checks (`lcb_value_limit.con`).

Any disagreement fails the gate, and so does an input the comparison cannot
judge (a carrier its evaluator does not finish, for example); the campaign goes
on past both. The gate prints the replay key and every differing field at once
(`examine`). The gate runs, in this order, the generator self-test, the
planted controls, the campaign, and a record for each failing input in turn
(`report`, which never throws); only then does it state its problems. Nothing
in the gate's run (`orchestrate`) throws before every record is printed: the
self-test and each planted control are run for their result, and a failure is
collected, not raised, so a regression of the compiler or the evaluator that
also breaks a control (or the real results the controls are made from) still
leaves the campaign to run. The report controls run before the campaign and
shrink with no deadline (or with one already past), so under a regression
their shrinking runs before the campaign; it ends at a local minimum, and if it
takes too long the gate fails at its time bound. A
discrepancy is shrunk under the same comparison: each candidate is judged on
the failing route and backend alone, and kept only when the comparison reports
the same subject and outcome classes; a candidate the comparison cannot judge
does not reproduce it. A boundary chain's predicted size belongs to the case
alone, so it is recorded with the case itself. Shrinking stops at
`shrinkDeadline`, 160 s after `Gate.lean` starts, and does not start after it;
every candidate kept reproduces the discrepancy, so each failing input gets a
record with the smallest case found, and the gate says when the deadline
stopped one, or why an input was not shrunk. A record is shrunk on the input's
first discrepancy only. Where that is a boundary chain's predicted size, which
only the case itself shows, any other discrepancy of that input is replayed
from the case's key, unshrunk: shrinking it would mean shrinking a chain of 120
or more additions one addition at a time, over a hundred compilations, too slow
for the gate's bound.

The planted controls change one input of the comparison on a real case, and
each must be reported on exactly the planted subjects (none for the one that
must pass). The replacements are real results: a result changed in one field,
another case's observations or sizes, or the compiler run at another SSA work
budget.

- On the compiler's side (12): a return status, a trap line, a trap status, a
  refusal's byte range, its rule revision, a source refusal at exit 2, a limit
  stop at exit 1, an LLVM stop at an SSA work budget of 1 in place of a
  return, case 13's LCB limit stop in place of case 45's return, case 12's LCB
  stop in place of case 13's, case 10's returns in place of case 13's stop,
  and the line of case 13's second size above its limit (definitions 492
  against 480) in place of the first (values 492 against 488).
- On the limit rule (4): a stop where no size is above its limit, case 13's
  stop and body on a program the specification refuses, case 12's body sizes
  on case 13 (reported under `generator` and on the refusal), and the
  scanner's cutoff before case 13's body, which must pass.
- On the specification's side (7): a return value, a trap line, a refusal
  column, a rule revision, the lexical stage in place of encoding, no scanner
  cutoff past the digit limit, and case 15's cutoff at the limit.
- Through `examine` and `report`, the campaign's own functions, with no
  shrinking deadline (6): a wrong
  nonzero return planted on case 5 and on case 102's repaired program shrinks
  to `return 1;` with a key that replays the input; on boundary chain 12, with
  the deadline already past, the record holds the case itself; case 12's body
  sizes on case 13 give a `generator` discrepancy that is recorded with case 13
  itself; on case 5, where every smaller candidate cannot be judged (its
  carriers get no evaluation steps), the record holds the case itself; and an
  input that cannot be judged at all is recorded unshrunk.

On 2026-12-19 the 200 cases (249 inputs with the repaired programs) showed no
disagreement between the compiler and the specification. 26 inputs stopped at
an LCB limit, each at the first size of the body above its limit (the set
`expectedStops` pins): the checked boundary chains
11 to 13, and 23 inputs on the unchecked route, where small programs exceed the
LCB limits (case 36: 25 additions, 518 values against 488; ISS-0207). Every
label that `requiredCoverage` names occurs in the campaign. The gate prints the
campaign's `coverage.json` counts.

## The orchestration check

`Gate.lean orchestration` runs the gate's whole run (`orchestrate`: the planted
controls, the campaign, the records, the pins) on cases 5 and 13, against the
pins of `expectedStops` on those cases' keys only (the gate itself passes all
of them), under three regressions planted on every comparison of it, the
controls' included (`Plant.over`; `orchestrationChecks` in
[`Corpus.lean`](Corpus.lean)), with shrinking past its deadline. Each run must
end, not throw, and two things are checked:

- the records, as `report` gave them to `orchestrate`, are for exactly the
  stated keys in campaign order, and each is the record of its key's input
  replayed from the key, with that input as its smallest case (`caseRecord`),
  made the stated way: stopped at the deadline for a discrepancy, unshrunk for
  an input not judged or recorded for its stops. Replacing the campaign's
  `report` call with `pure ()` fails the check (run on 2026-12-19);
- the controls' problems: one starting with the stated prefix, or none.

The regressions:

- an evaluation bound of zero steps: cases 5 and 13 cannot be judged and are
  recorded unshrunk; making the controls fails (`controls: `), since case 10's
  returns cannot be had;
- case 13's checked LCB body one value larger, with the line the compiler then
  prints: case 13 differs from the generator's predicted size (a boundary
  discrepancy) and is recorded, stopped at the deadline; some control fails
  (`control `; on 2026-12-19, 4 of the 29);
- case 13's checked LCB body and limit stop on case 5: the comparison accepts
  the stop, which is not pinned, so case 5 is recorded unshrunk for its stops
  alone; no control fails.

On the development host (2026-12-19) it took 51 s with a peak RSS of 2.09 GB.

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
