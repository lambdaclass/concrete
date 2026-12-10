# Wrong-compiler catalogue for slice 0, rounds 1 to 3

Owner goal (2026-12-09): check that the theorems are strong enough, not only that the checks
run. Each mutant is one small, plausible miscompilation: one or more exact source sites of the
compiler (or of its pinned LCB dependency) replaced by others. A mutant that builds, passes every
registered check and changes what a program does is a survivor: a finding that a theorem is too
weak, or that no theorem covers that code.

The registry and runner are
[`scripts/checks/compiler/wrong_compiler.lean`](../../scripts/checks/compiler/wrong_compiler.lean).
Each mutant's `patches` there are its exact edits. `--check` confirms that every site occurs
exactly once at the checkout (after the mutant's earlier patches). The measure of the accepted
language is
[`scripts/checks/compiler/row_coverage.lean`](../../scripts/checks/compiler/row_coverage.lean).
The exact statements of the theorems whose absence lets the test-only mutants through are in
[`scripts/checks/compiler/wrong_compiler_gaps.lean`](../../scripts/checks/compiler/wrong_compiler_gaps.lean)
(statements only, elaborated against the current definitions; nothing there is proved).

## How a run works

A run applies one mutant at a time in a scratch worktree under `.lake/wrong-compiler`, with at
most two at once, `LEAN_NUM_THREADS=4`, incremental builds from a copy of the checkout's `.lake`,
and a `timeout` on every step. A step that times out makes the verdict `INCOMPLETE`, never a kill,
a pass or a survivor. That includes a witness executable that outlives its 10 s bound, which
`timeout --verbose` reports apart from the program's own status (a program may exit 124). For
each mutant the runner records:

1. the seal (`scripts/checks/stage_interfaces.sh`);
2. the **theorem build**: `lake build` of `theoremTargets` (`Concrete.Stages`,
   `Concrete.Slice0EndToEnd`, `Concrete.Driver.Refines`, `Concrete.Chain.NativeLinks` and the CLI
   `concrete`). If it fails nothing else runs. The verdict is `killed: build` only when some error
   that is not a linter's lies inside a `theorem` or `lemma`; otherwise it says `examples only, no
   theorem` or `no theorem error`. The CLI target brings in modules outside the closure of the
   four headline modules (`Concrete.Native.Plan`, `Concrete.Native.Publication`,
   `Concrete.Native.Build`, `Concrete.Native.Runner`). A theorem error there is a theorem of the
   CLI's native build, not of the headline refinement, and the table says so;
3. otherwise the default `lake build`, which adds the kernel-evaluated fixtures in
   `Concrete.Certificate` and `ConcreteChecks` (`fixtures`);
4. the registered rows: `scripts/checks/compiler/tests.sh rows` on the checkout's own manifest
   (`rows`). `tests.sh` first builds the library `Concrete`, which holds the
   `Concrete.Certificate` fixtures. When those fail, no row runs;
5. the witness rows, in a second `tests.sh rows` pass whose manifest puts the mutant's witness
   rows first and skips the controls, so a witness row never decides whether a registered check
   passes. When the fixtures stop `tests.sh`, the witness rows' emit step runs through the narrow
   emitter `slice0_bir.lean` (`import Concrete.Stages`) instead, without the native step;
6. `concrete build` of the mutant's CLI witnesses on both backends, compared with the observation
   the pristine compiler gives.

The verdict names the registered checks that fail (`seal`, `fixtures`, `rows`) and what the mutant
does to programs:

- `miscompiles`: a different observation;
- `REFUSES A VALID PROGRAM`: a compile-time refusal of a program the pristine compiler accepts,
  naming the refusing validator or public code;
- `CRASHES`: a failed build without one of the CLI's refusal classes.

A refusal or a crash is reported as that outcome and never as a kill (new in round 3). It is the
mutant's own behaviour change, which the headline theorems allow because they are stated for runs
that succeed. The checks that also fail are named after it. A registered row that fails because
the mutant refuses to build it counts as that effect, not as a failing check. A mutant that
miscompiles while every registered check passes is a `SURVIVOR`.

Results are appended to `results.tsv`, one row per attempt, with the commit and tree measured. The
runner refuses to start when a tracked file differs from `HEAD`, because the tree fixes the
compiler, the mutant definitions and the verdict rules. `--resume` takes each mutant's latest
row, failed attempts included. It skips the mutant only when that row's verdict is final and the
row was measured at the current tree.

Controls. A control's verdict must have a required prefix and its witness must contain a
required text, or the runner reports `CONTROL FAILED` and exits 2:

- `pristine`: no change. Every step must pass, and every witness of the catalogue must match its
  expected observation, so each expectation is measured on the unchanged compiler.
- `C1-planted-survivor`: the LLVM component decodes the literal 177 as 178. No row or fixture
  uses 177, and the LLVM emitter is outside the refinement theorems (`P_print`). It must be
  reported `SURVIVOR` with `llvm exit 178`.
- `C2-replay-differs`: in `buildSelection`, right after the replay run, one zero byte is appended
  to each linked executable the replay wrote and to the bytes its trace records for it, and the
  altered trace is accepted again. The original run is untouched whatever the paths. Each run's
  retained files match its own trace, and trace acceptance does not pin a linker's output bytes,
  so only the comparison of the build with its replay can see the difference. The compiler then
  refuses every build, which the runner reports as `REFUSES A VALID PROGRAM`. The control requires
  that verdict with the comparison's own message, `native build differs from its pinned replay`.
  Round 2 planted the byte in `readOutput` for any stage path containing `replay`, which a
  checkout or `--out` path could also match (round-2 review). Round 3 moves the plant to the
  replay run itself.

Re-run from the repository root inside `nix develop`, after `lake build` and
`lake build concrete`, with every tracked change committed:

    lake env lean --run scripts/checks/compiler/wrong_compiler.lean --check
    lake env lean --run scripts/checks/compiler/wrong_compiler.lean --jobs 2 [--resume] [ID...]
    lake env lean --run scripts/checks/compiler/row_coverage.lean
    lake env lean scripts/checks/compiler/wrong_compiler_gaps.lean

The run creates the two scratch worktrees `.lake/wrong-compiler/slot1` and `slot2` and its logs
under `.lake/wrong-compiler/results`. After a run, remove them with
`git worktree remove --force .lake/wrong-compiler/slotN`; the next run creates them again.

## Revision measured

Round 3 ran the pristine control, both controls and all 41 mutants at commit `d8592d70b`
(tree `2e26fc0f06e140a86cd73631a1813ca627d080c0`) in one run. Every result row in
`.lake/wrong-compiler/results/results.tsv` carries that commit and tree; the table is not
tracked. The later commits on the branch change only this file and
`scripts/checks/compiler/wrong_compiler_gaps.lean`. Neither is read by the runner, by `tests.sh`
or by any target of the theorem build or the default build. Round 1 (`baded5379`, restamped
`943118af0`) and round 2 (`2bfb0ff98` to `38bd1a909`) results are superseded and are not reused:
the round-3 runner changes the verdict rules, the witness pass, P2, R1 and C2.

The pristine control passed the seal, the theorem build (491 jobs), `lake build` (378 jobs) and
`tests.sh rows` (83 examples, 135 backend runs, `dual_route_harness: PASS=79 FAIL=0`), and all 14
witnesses matched. (Round 2's 87 examples and 143 backend runs counted the witness rows, which
round 3 runs in their own pass.)

## Results

"Theorem build fails" means a `theorem` stops building in a module of `theoremTargets`. The
declarations given are the first ones with an error, from the runner's build log. For P1 and P3
that module is one only the CLI imports, not one in the closure of the four headline modules.
"Refuses a valid program" means the compiler refuses, at compile time, a witness the pristine
compiler accepts. No wrong program is emitted, but no theorem rules that out, because the headline
theorems are stated for runs that succeed.

| id | stage | mutation | outcome | evidence |
|---|---|---|---|---|
| C1-planted-survivor | control | LLVM decodes literal 177 as 178 | **SURVIVOR** (required) | every check passes; `lit177`: llvm exit 178, lcb exit 177 (pristine 177 on both) |
| C2-replay-differs | control | the replay run's linked executables get one extra byte | refuses every build (required, with the comparison's message) | `chain`: `TOOL-FAILURE: incomplete (llvm native build differs from its pinned replay)`; registered row `lcb_value_limit [llvm]: build failed`; no other registered check fails |
| F1-lit-255-as-254 | front end | literal 255 scanned as 254 | theorem build fails | `Concrete/Lex.lean` `integerDigits_witness`, `integerDigits_complete` (and `decide` examples) |
| F2-leading-zero-accepted | front end | decimal leading-zero refusal dropped | theorem build fails | `Lex.lean` `integerDigits_witness`, `integerDigits_complete` |
| F3-unreachable-accepted | front end (sealed) | STMT-14 refusal dropped | seal + theorem build | seal FAIL; `ConcreteSpec/StageInterface.lean` `body_spec` |
| F4-checked-add-wraps | lowering | every add marked statically discharged | theorem build fails | `Concrete/Core/LowerMIR.lean` `lowerWith_consumesEvidence`, `mir_simulate_rows` |
| F5-overflow-trap-dropped | SSA | overflow guard branches to the continuation on both arms | **refuses a valid program**; fixtures fail | theorem build passes; 9 fixture modules fail (e.g. `ConcreteChecks/StageInterfaces/Memory/EntryReentry.lean:44` `register_entry_reentry`, `Concrete.Certificate`); rows not run; `residual_trap`: `stage validation failed: Concrete.Memory.SSARenaming.ResidualGuard` |
| L1-let-order-swapped | lowering | a binding's instructions placed after the rest of the block | theorem build fails | `LowerMIR.lean` `lowerBindings_spec`, `lowerBindings_prefix` |
| L2-flag-reuses-result-register | SSA | overflow flag gets the result's register | **refuses a valid program**; fixtures fail | theorem build passes; 9 fixture modules fail; rows not run; `residual_trap`, `residual_fits`: `stage validation failed: Concrete.Interfaces.SSA.WF` |
| L3-return-wrong-binding | lowering | `return` reads the previously numbered local | theorem build fails | `LowerMIR.lean` `lowerProgram_promotion`, `mir_simulate_rows` |
| L4-discharge-misindexed | lowering | both addition forms of `lowerBinding` look up the next site's discharge (`pos + 1`) | theorem build fails | `LowerMIR.lean` `lowerBindings_spec`, `lowerBinding_prefix` |
| L5-literal-off-by-one | lowering | u8 literal encoded one too high | theorem build fails | `LowerMIR.lean` `add_safety_eq` |
| S1-add-operands-swapped | SSA | residual add's operands swapped | **refuses a valid program**; fixtures fail | theorem build passes; 9 fixture modules fail; rows not run; `residual_trap`, `residual_fits`: `stage validation failed: Concrete.Memory.SSARenaming.InstRenames.addWithOverflow` |
| S2-op-dropped | SSA | an ordinary (discharged) add dropped | **refuses a valid program**; fixtures fail | theorem build passes; 5 fixture modules fail; rows not run; `chain`: `INTERNAL: … stage validation failed: Concrete.Interfaces.SSA.WF` |
| S3-bir-branch-swapped | BIR | BIR formation swaps branch arms | theorem build fails | `Concrete/BIR/Build.lean` `allocateTerminator_restores` |
| S4-bir-instruction-dropped | BIR | each block's last instruction dropped | theorem build fails | `BIR/Build.lean` `lowerBlockArray_restores`, `lowerBlockArray_total` |
| S5-bir-trap-index-off | BIR | trap names the slot after its table entry | theorem build fails | `BIR/Build.lean` `allocateTerminator_restores` |
| S6-ssa-handoff-check-skipped | evidence | SSA handoff validator not run | theorem build fails | `Concrete/Memory/ReferenceSSAValidation.lean:87` `buildSSAImage_result` (statement needs the validator: `ssa.WF`, through `checkHandoff_iff`); `buildSSAImage_eq_candidate` also fails, by proof shape only (its statement still holds) |
| S7-renaming-check-skipped | evidence | SSA renaming validator not run | theorem build fails | `ReferenceSSAValidation.lean:92` `buildSSAImage_result` (statement needs `Nonempty (CheckedRenaming …)`); `buildSSAImage_eq_candidate` fails by proof shape only |
| N1-lcb-trap-word-off | LCB | LCB body returns the next slot's trap word | theorem build fails | `Concrete/Backend/ValidateEmit.lean` `sim_terminal` |
| N2-runtime-trap-status-133 | runtime (sealed) | LCB runtime exits 133 instead of 134 on a trap | seal + fixtures + rows; no theorem | theorem build passes; seal FAIL; `ConcreteChecks/StageInterfaces/BoundaryCleanup.lean:89` `qbeDiagnostics_short`; 13 LCB rows fail, e.g. `FAIL overflow [lcb]: status 133 (expected 134)` |
| N3-trap-message-changed | LCB | emitted trap line says `overfluw` | theorem build fails | `Concrete/Backend/EmitLCB.lean` `emitBIRUnvalidated_structural`, `emitBIRUnvalidated_ok_of_wf` |
| N4-lcb-frame-8-short | native (LCB dependency) | AMD64 prologue reserves 8 bytes less than the frame | **not stopped**, no witness change | everything passes; see weak spot 3 |
| N5-runtime-trap-write-dropped | runtime (sealed) | LCB runtime exits 134 without writing the trap line | seal + fixtures + rows; no theorem | theorem build passes; seal FAIL; `BoundaryCleanup.lean:89`; 13 LCB trap rows fail with empty stderr |
| N6-lcb-overflow-bound-off | LCB | adapter's overflow compare against `2^bits + 1` | theorem build fails | `Concrete/Backend/LCBWordLemmas.lean` `checkedOp_steps` |
| N7-runtime-exit-threshold-255 | runtime (sealed) | LCB runtime treats 255 as a trap word | seal + fixtures + rows; no theorem | theorem build passes; seal FAIL; `BoundaryCleanup.lean:89`; `FAIL boundary [lcb]: status 134 (expected 255)` and 2 more |
| V1-llvm-return-sext | LLVM | component sign-extends a u8 return word | rows only; no theorem | `FAIL source_boundary [llvm]: status 134 (expected 255)`; `lit255`: llvm exit 134 |
| V2-llvm-trap-word-off | LLVM | component returns `257 + slot` on a trap | rows only; no theorem | `source_trap [llvm]` and 4 more LLVM rows print the runtime's error line instead of the trap line |
| V3-llvm-overflow-signed | LLVM | an unsigned residual add calls the signed overflow intrinsic | theorem build fails | `Concrete/Backend/EmitLLVM.lean` `intrinsicDeclarations_globals` |
| V4-llvm-edge-split-dropped | LLVM | a branch to one parameterized block on both arms is not split | **not stopped**, no witness change | no slice 0 program has the shape (the overflow guard's arms go to different blocks) |
| V5-llvm-literal-left-refused | LLVM | LLVM refuses an operation whose left operand is a literal | theorem build fails | `EmitLLVM.lean` `emitInst_no_global` |
| V6-llvm-trap-word-saturates | LLVM | LLVM trap word saturates at slot 1 | **SURVIVOR: miscompiles** | every check passes; witness row `trap_slot2` on LLVM prints the trap line of site 1 instead of site 2; LCB is right |
| P1-launcher-gets-component | publication | LLVM plan writes the component as `launcher.ll` | theorem build fails (CLI module) | `Concrete/Native/Plan.lean` `llvmPlan_ok` |
| P2-inventory-digests-inputs | publication | `Trace.inventory` alone hashes each job's inputs under its output names | rows only, two checks; no theorem | the CLI publishes the wrong inventory; the dual-route harness fails it twice, independently: `sha256sum -c` (`component.o`, `launcher.o`, `llvm.exe: FAILED`, "published inventory or runtime receipt check failed") and `native_trace_check.lean` (`unexpected ordered outputs for LLVM-component-object`, "published native traces failed validation"); `chain` runs correctly |
| P3-inventory-validation-or | publication | inventory validation uses `\|\|` instead of `&&` | theorem build fails (CLI module) | `Concrete/Native/Publication.lean` `validate_inventory` |
| P4-replay-comparison-dropped | publication | native build no longer compared with its pinned replay | **not stopped**, no witness change | everything passes; see C2 and P5 |
| P5-replay-dropped-and-differs | publication | P4 and C2's plant together | **not stopped**, no witness change | with the comparison gone, the replay difference goes unnoticed (the replay's bytes are discarded, so the published executables are right) |
| P6-retained-check-dropped | publication | both `verifyRetained` calls removed | **not stopped**, no witness change | equivalent while no retained file changes during the build |
| E1-link-inputs-premise-dropped | evidence | `P_link_inputs` replaced by `True` in the LCB-path premises | theorem build fails | `Concrete/Chain/NativeLinks.lean` `lcb_output_linkInputs` |
| E2-cli-unchecked-route-key | evidence | `concrete build` selects its claim with the unchecked route key | **not stopped**, equivalent | `checked_overflow` is still refused statically and `chain` is unchanged: the CLI's phases (`Registry.sourcePhaseOf`, `finishOf`) ignore the key's route |
| R1-ident-digit-refused | front end | the production identifier scanner `scanIdentBody` stops an identifier body at a digit (so `u8` splits too) | theorem build fails | `Concrete/Lex.lean:915` `scanIdentBody_sound`, `:927` `scanIdentBody_complete`, `:1531` `decimal_prefixed_refused` |
| R2-ssa-self-add-refused | SSA | SSA producer refuses a residual add of a value to itself | **refuses a valid program**; fixtures fail | theorem build passes; one fixture module fails, `ConcreteChecks/StageInterfaces/Memory/SharedOrigin.lean`, in three theorems: `shared_origin_has_structural_output` (:69), `shared_origin_certificate` (:79) and `one_guard_cannot_cover_two_adds` (:102). Every registered row passes. `self_add`: `stage validation failed: Concrete.Interfaces.Memory.HandoffWF`. That refusal stopped the witness pass before `residual_trap` ran, so `residual_trap` is unobserved |
| R3-ssa-budget-cut | driver | default SSA work budget 64000000 cut to 640000 | **refuses a valid program**; fixtures fail | theorem build passes; `Concrete/Certificate.lean` `raisedManifest_project` and the examples pinning the default; rows not run; `many_adds`: `BACKEND-LIMIT: … attempted tick 640,001 exceeds budgets.ssa-work-ticks = 640,000` (pristine exit 42) |

Summary of the 41 mutants (the controls C1 and C2 are not counted):

| outcome | count | mutants |
|---|---|---|
| theorem build fails | 22 | F1–F4, L1, L3–L5, S3–S7, N1, N3, N6, V3, V5, E1, R1, P1, P3 (P1 and P3 in CLI modules; F3 also by the seal) |
| refuses a valid program; theorem build passes, fixtures fail | 6 | F5, L2, S1, S2, R2, R3 |
| miscompiles; stopped by seal, fixtures and rows, no theorem | 3 | N2, N5, N7 |
| miscompiles or publishes wrong files; stopped by rows only, no theorem | 3 | V1, V2, P2 |
| not stopped, no witness change | 6 | N4, P4, P5, P6, V4, E2 |
| **survivors** (every check passes, a witness changes) | 1 | V6 |

Controls: `pristine` ok; C1 `SURVIVOR` with `llvm exit 178`; C2 refused with the replay comparison's
own message. Both required verdicts held.

Changes from round 2. P7 (P2 plus the removal of `verifyRetained`) is gone: round 3's P2 patches
`Trace.inventory` alone, which `verifyRetained` never reads, so P2 is now the test P7 was. R1 now
changes the scanner the lexer runs (`scanIdentBody`). Round 2 changed `identContinue?`, which only
the lemma `identContinue?_iff` and an example read. R1 still dies in the theorem build, at
`scanIdentBody_sound`/`_complete`, the per-token soundness and completeness theorems.
`Lex.lex_correct` states only soundness of a successful lexing.

## Coverage of the accepted language

The theorems say nothing about which programs are accepted, and LLVM's code generation, the
runtime and the published files are outside them, so for those the rows are the only check.
`row_coverage.lean` runs every accepted `con:` row through `Driver.uncheckedCore` (the registered
unchecked route's lexer, parser, elaborator, eligibility and typing), decodes the slice-0 program
and matches it against 36 shapes of the accepted language. It refuses (exit 1):

- a manifest line that is not four tab-separated fields;
- a duplicate or empty row id;
- an accepted row whose expectation is not exactly one of the manifest header's forms:
  `exit STATUS STDERR` (status at most 255, stderr `-` or lowercase hex pairs),
  `trap KIND INDEX STDERR` (non-empty stderr) or `llvm exit STATUS lcb resource RESOURCE BOUND MEASURED`;
- an accepted row that the front end refuses.

Spelling (comments, whitespace, grouping, radix and suffix refusals) is left out: per-token
completeness and soundness theorems in `Concrete/Lex.lean` (`identifier_complete`,
`integerLiteral_complete`, …) and the parser's `parseStream_exhaustive` and `parseStream_parity`
cover it. Non-ASCII binder names are not a shape. Slice 0 identifiers are ASCII by specification
(`IdentStart` and `IdentContinue`, `ConcreteSpec/Spec/Surface0.lean:118-124`), so no accepted
program has one. Round 2 counted that shape (round-2 review). The `bir:` rows are hand-built
BIR, not source programs, and are not counted.

At `d8592d70b`: **30 of 36 shapes are hit by 12 accepted source rows.** Missed:

| shape | what could hide there | witness in the catalogue |
|---|---|---|
| `literal + local` | operand-order bugs in a backend (V5) | `lit_plus_local` |
| `local + itself` | aliasing of the two operands (R2) | `self_add` |
| a named binding never read | dead-code elimination that drops a trapping add | none |
| binder name with a digit | identifier scanning (R1) | `digit_binder` |
| exit 128..254 | sign handling of a return word that 255 does not reveal (C1) | `lit177` |
| trap at slot 2 or later | trap-word encoding for later slots (V6) | `trap_slot2` |

The witnesses are the runner's, not registered rows: this round changes no row.

## Survivors

- **V6-llvm-trap-word-saturates** (`Concrete/Backend/EmitLLVM.lean:283`). The LLVM component
  returns trap word `256 + min slot 1`. Every theorem, fixture and registered row passes, because
  no registered row traps after slot 1. A program whose third residual addition overflows prints
  the second site's trap line on LLVM. LCB is right. This is weak spot 1.
- C1 is the planted survivor and is reported as one, as required.

## Weak spots and the roadmap rows that close them

| # | weak spot | mutants | what stops them today | closed by |
|---|---|---|---|---|
| 1 | The LLVM emitter's values (`P_print`). `registered_refines` and `run_refines` cover the LCB backend. On LLVM, `EmitLLVM`'s structural theorems pin shapes (intrinsic declarations, `emitBIR_ok_of_wf`: V3 and V5 die), but no theorem pins return or trap words. | V1, V2, V6 (survivor), C1 | rows that happen to use the value (V1, V2); nothing for V6 | [R-0754](../../ROADMAP.md#r-0754): every LLVM image is checked directly or through a whole-image equivalence to the checked LCB image. A defined semantics for the emitted IR subset is [R-0755](../../ROADMAP.md#r-0755). Until then, rows for `trap at slot 2 or later` and `exit 128..254` would stop V6 and C1. |
| 2 | The LCB runtime's bytes (`Concrete/Backend/Runtime.lean`, sealed; `P_rt`, `P_trap_site`, `P_lcb_runtime_lowering`). The theorem build passes under all three runtime mutants. | N2, N5, N7 | the seal, the `BoundaryCleanup` fixture and LCB rows | [R-0754](../../ROADMAP.md#r-0754): its done-when (3) requires that altered runtime bytes be refused. The premise catalogue names R-0621 as owner of `P_rt` and `P_trap_site` (`Concrete/PremiseCatalog.lean:132`, `:136`). |
| 3 | The AMD64 printer on `x86_64-linux`, under two premises. `P_lcb_compatibility` covers the slice 0 body. `P_lcb_runtime_lowering` covers the runtime, which `lowerRuntime` (`Concrete/Native/Plan.lean:59-65`) lowers through the same `AMD64.emitModuleValidated`. The runtime's functions are not leaves: `main` calls `$concrete_body`, `$concrete_rt_write_all`, `$_exit` and `$abort`, and `concrete_rt_write_all` calls `$write` with values live across the call. N4 leaves every runtime function with a non-zero frame calling libc with `%rsp ≡ 8 (mod 16)`, and the return address of each call lands in that function's lowest frame slot. That every row passes shows only that this libc and today's register assignment tolerate it, not that no slice 0 program can observe it. | N4 | nothing | [R-0754](../../ROADMAP.md#r-0754)'s checker decodes the published image with its own ISA decoder and runs it from the entry point, so the frame bytes it checks are the ones that run. |
| 4 | The replay comparison (`Concrete.Native.buildSelection`, listed under `P_build_orchestration`, `Concrete/PremiseCatalog.lean:161-168`; replay by digest under `P_digest_binding`, `:170-173`). Nothing else sees a replay difference. | P4, P5, C2 | C2 shows the comparison is live; with it gone, nothing notices | [7d.4](../decisions.md#step-7d-implementation-and-whole-path-gate): the pinned-rebuild replay through the same Lean runner, and an offline replay checker with a soundness theorem. |
| 5 | The published sha256 inventory (`Concrete.Native.Trace.inventory`, listed under `P_digest_binding`). No theorem ties the inventory to the files it names. | P2, P6 | two dual-route harness checks on the CLI's published files: `sha256sum -c` and `native_trace_check.lean`'s comparison of trace output digests with the inventory | [7d.4](../decisions.md#step-7d-implementation-and-whole-path-gate): the Lean SHA-256 and canonical framing with a registered typed image claim, field-coverage checks and transactional receipt writing. |
| 6 | Acceptance. The headline theorems hold for runs that succeed, so a mutant that refuses valid programs is stopped by a theorem only where a stage has its own completeness theorem: the lexer (`scanIdentBody_complete`: R1), the LLVM emitter (`emitBIR_ok_of_wf`: V5) and the validators (`checkHandoff_iff`). The SSA producer has none. | F5, L2, S1, S2, R2, R3 | fixtures; the rows too, when they can run | [R-0759](../../ROADMAP.md#r-0759) (its no-over-refusal clause; `NoInternalFailure` in the gaps file) and its decided budget rule (`DefaultBudgetIsDecided`). |
| 7 | Fixtures hide the rows. `tests.sh rows` builds the library `Concrete` (with the `Concrete.Certificate` fixtures) first, so when a fixture there fails no registered row runs. | F5, L2, S1, S2, R3 | the fixtures | No roadmap row. Building only `Concrete.Stages` and the CLI before the rows would let them run past a fixture failure. That is a change to `tests.sh`, which this round does not make (no new shell). Recorded as a finding. |

E2 is equivalent: `Driver.run_refines` does not mention the literal key, and the CLI's phases
ignore the route. V4 and P6 are equivalent on slice 0: V4's shape does not occur, and P6 removes a
check that a correct build never triggers.

## Missing theorems for the mutants no theorem stops

Each mutant stopped only by tests, fixtures or the seal (and the survivor V6) is stopped by one of
the statements in
[`wrong_compiler_gaps.lean`](../../scripts/checks/compiler/wrong_compiler_gaps.lean). There it is
a `def … : Prop` giving the exact statement; the file says nothing is proved.

| mutants | missing theorem | roadmap row |
|---|---|---|
| F5, L2, S1, S2, R2 | `NoInternalFailure`: no registered run on any profile and route fails with a failure the CLI reports as `INTERNAL` (exit 4) | [R-0759](../../ROADMAP.md#r-0759) |
| R3 | `DefaultBudgetIsDecided decided`: `Driver.ssaWorkOf settings = settings.ssaWorkTicks.getD decided`, with `decided` the spec's constant | [R-0759](../../ROADMAP.md#r-0759) |
| N2, N5, N7, V1, V2, V6, N4 | `ImageCheckerSound accepts`: an image the checker accepts decodes and is `ImageCorrect` for every native model | [R-0754](../../ROADMAP.md#r-0754) |
| P2 | `InventoryDigestsRetainedFiles`: `Trace.inventory plan trace` lists exactly the digests of `trace.files plan` | 7d.4 |

## Open items

- **The LCB verified path on `aarch64-macos`** (`.lcbVerified`, `Concrete/Theorem.lean:193-195`)
  is not measured. This host is `Linux x86_64`. On it the LCB body and runtime go through the
  compatibility path (`lcbPath .x86_64Linux = .lcbCompatibility`; `lowerRuntime` uses
  `AMD64.emitModuleValidated`). The rows and witnesses link and run the executables on the host, so
  a mutant in `LeanCompilerBackend.Verified` (the analogue of N4 in its frame layout) or in
  `AArch64.emitModuleValidated` with `macos := true` cannot be observed here. The only arm64 macOS
  hosts this project uses are CI's `macos-15` runners (`.github/workflows/lean_action_ci.yml`).
  Reaching them needs a pushed branch, and writers do not push. The theorem build of such mutants
  is host-independent and could run here, but without the host leg a "not stopped" verdict would
  mean nothing. The leg is open and unqualified: no result in this file covers `.lcbVerified`.
  To close it, add those mutants to the registry and run the runner (which supports `Darwin arm64`
  in `hostTarget`) on a macOS arm64 host.
- Registered rows for the missed shapes: a trap at slot 2 or later (stops V6), an exit in 128..254,
  `literal + local`, `local + itself` through an added local, and a dead `let` whose addition traps
  on the unchecked route.
- A dead-code mutant in the SSA producer for the `named binding never read` shape.
