# Wrong-compiler catalogue for slice 0, rounds 1 and 2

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

## How a run works

A run applies one mutant at a time in a scratch worktree under `.lake/wrong-compiler`, with at
most two at once, `LEAN_NUM_THREADS=4`, incremental builds from a copy of the checkout's `.lake`,
and a `timeout` on every step (a timed-out step makes the verdict `INCOMPLETE`, never a kill or a
pass). For each mutant it records:

1. the seal (`scripts/checks/stage_interfaces.sh`);
2. the **theorem build**, for every mutant (new in round 2): `lake build` of the modules of the
   headline theorems and the CLI (`theoremTargets`: `Concrete.Stages`, `Concrete.Slice0EndToEnd`,
   `Concrete.Driver.Refines`, `Concrete.Chain.NativeLinks`, `concrete`). If it fails, the mutant
   is `killed: build` and nothing else runs;
3. otherwise the default `lake build`, which adds the kernel-evaluated fixtures in
   `Concrete.Certificate` and `ConcreteChecks`;
4. `scripts/checks/compiler/tests.sh rows`, with the mutant's witness rows appended after the
   registered rows. `tests.sh` first builds the library `Concrete`, which holds the
   `Concrete.Certificate` fixtures. When those fail no row runs, and the runner instead runs the
   witness rows' emit step through the narrow emitter `scripts/checks/compiler/slice0_bir.lean`
   (`import Concrete.Stages`), which checks the BIR and Memory oracles. The native step doesn't
   run then;
5. `concrete build` of the mutant's CLI witnesses on both backends, compared with the pristine
   observation.

The verdict names the registered checks that fail (`seal`, `fixtures`, `rows`) and what the mutant
does to its witnesses: `miscompiles` (a different observation, or a different refusal of a program
the pristine compiler also refuses) or `refuses a valid program` (a refusal at compile time of a
program the pristine compiler accepts). With no failing check, a witness change is a `SURVIVOR`.
A `killed: build` counts only when the theorem build itself fails. In round 2, every such kill
was checked to have at least one `theorem` among its errors (the theorem build also elaborates
the `example`s inside those modules, so an `example` alone would not count). The first theorems
are listed in the table.

Controls. A control's verdict must have a required prefix and its witness must contain a
required text, or the runner reports `CONTROL FAILED` and exits 2:

- `pristine`: no change. Every step must pass and every witness of the catalogue must match its
  expected observation, so each witness's expectation is measured on the unchanged compiler.
- `C1-planted-survivor`: the LLVM component decodes the literal 177 as 178. No row or fixture
  uses 177, and the LLVM emitter is outside the refinement theorems (`P_print`). It must be
  reported `SURVIVOR` with `llvm exit 178`. This shows the runner reports a survivor when there
  is one.
- `C2-replay-differs`: when the replay directory's linked executable is read back, one zero byte
  is appended to the file and to its recorded bytes. Each run's retained files still match its
  own trace, so only the comparison of the build with its replay can see the difference. It must
  be killed with `native build differs from its pinned replay`. The first plant (an extra newline
  in the replay's in-process runtime lowering) was refused earlier, by trace acceptance (`job 1's
  output is not the pinned backend's lowering of its input`), so it did not isolate the
  comparison. It was replaced at `c7c995750`.

Re-run from the repository root inside `nix develop`, after `lake build` and
`lake build concrete`:

    lake env lean --run scripts/checks/compiler/wrong_compiler.lean --check
    lake env lean --run scripts/checks/compiler/wrong_compiler.lean --jobs 2 [--resume] [ID...]
    lake env lean --run scripts/checks/compiler/row_coverage.lean

## Revisions measured

Round 2 ran every mutant again with the theorem build first:

- at `2bfb0ff98`: C1 and 39 mutants (all but C2, P5, R2 and R3, which were run again later);
- at `140b68e17`: C2 and P5 with the replacement plant, and R3 with the 120-addition witness;
- at `fb80ad1d6`: the pristine control with every witness of the catalogue;
- at `38bd1a909`: R2, with its self-add witness as a trap row and the runner rerunning the
  registered rows when a witness row stops `tests.sh` (at `fb80ad1d6` R2's witness stopped
  `tests.sh` before the dual-route harness, and the runner counted that as a row failure).

These revisions differ from each other and from round 1's `baded5379` only in
`scripts/checks/compiler/wrong_compiler.lean`, `scripts/checks/compiler/row_coverage.lean` and
this file. None of them is a Lake target or read by `tests.sh`, so the compiler under test is the
same. The runner changes after `2bfb0ff98` touch only C2's plant, the witnesses, and the case of
a witness row that stops `tests.sh`, which no earlier verdict hit (checked: every other rows log
either ends with the `tests:` summary or stops at a registered failure or at the fixtures). The
raw tables are `.lake/wrong-compiler/results/results.tsv` (final) and `results-2a.tsv` to
`results-2c.tsv` (earlier passes), and are not tracked. The pristine control passed the seal, the
theorem build, `lake build` (374 jobs) and `tests.sh rows` (87 examples, 143 backend runs,
`dual_route_harness: PASS=79 FAIL=0`), and all 13 witnesses matched.

## Results

"Theorem build fails" means a theorem in a module the headline theorems import stops building;
the declarations given are the first with errors. "Refuses a valid program" means the compiler
refuses, at compile time, a witness the pristine compiler accepts. That outcome is sound (no
wrong program is emitted), but no theorem rules it out: the headline theorems are stated for runs
that succeed.

| id | stage | mutation | what stops it | evidence |
|---|---|---|---|---|
| C1-planted-survivor | control | LLVM decodes literal 177 as 178 | **SURVIVOR** (required) | all checks pass; witness `lit177`: llvm exit 178 (pristine 177), lcb exit 177 |
| C2-replay-differs | control | replay's linked executable gets one extra byte | rows (required: killed by the replay comparison) | every build refused: `chain`: `TOOL-FAILURE: incomplete (llvm native build differs from its pinned replay)`; `lcb_value_limit [llvm]: build failed` |
| F1-lit-255-as-254 | front end | literal 255 scanned as 254 | theorem build fails | `Concrete/Lex.lean` `integerDigits_witness`, `integerDigits_complete`; Lex `decide` examples |
| F2-leading-zero-accepted | front end | decimal leading-zero refusal dropped | theorem build fails | `Lex.lean` `integerDigits_witness`, `integerDigits_complete`; leading-zero examples |
| F3-unreachable-accepted | front end (sealed) | STMT-14 unreachable-statement refusal dropped | seal + theorem build | seal FAIL; `ConcreteSpec/StageInterface.lean` `body_spec` |
| F4-checked-add-wraps | front end / lowering | every add marked statically discharged, so checked `+` wraps | theorem build fails | `Concrete/Core/LowerMIR.lean` `lowerWith_consumesEvidence`, `mir_simulate_rows` |
| F5-overflow-trap-dropped | SSA | overflow guard branches to the continuation on both arms | fixtures; witness refused | 9 fixture modules fail (e.g. `ConcreteChecks/StageInterfaces/Memory/EntryReentry.lean:44`, `Concrete/Certificate.lean`); theorem build passes; `residual_trap`: `stage validation failed: Concrete.Memory.SSARenaming.ResidualGuard` |
| L1-let-order-swapped | lowering | a binding's instructions placed after the rest of the block | theorem build fails | `LowerMIR.lean` `lowerBindings_spec`, `lowerBindings_prefix`, `mir_simulate_rows` |
| L2-flag-reuses-result-register | SSA | overflow flag gets the result's register | fixtures; witness refused | 9 fixture modules fail; theorem build passes; `residual_trap`: `stage validation failed: Concrete.Interfaces.SSA.WF` |
| L3-return-wrong-binding | lowering | `return` reads the previously numbered local | theorem build fails | `LowerMIR.lean` `lowerProgram_promotion`, `mir_simulate_rows` |
| L4-discharge-misindexed | lowering | a binding looks up the next site's discharge | theorem build fails | `LowerMIR.lean` `lowerBindings_spec`, `lowerBindings_prefix` |
| L5-literal-off-by-one | lowering | u8 literal encoded one too high | theorem build fails | `LowerMIR.lean` `add_safety_eq`, `sbm_readAtom` |
| S1-add-operands-swapped | SSA | residual add's operands swapped | fixtures; witness refused | 9 fixture modules fail; theorem build passes; `residual_trap`: `stage validation failed: Concrete.Memory.SSARenaming.InstRenames.addWithOverflow` |
| S2-op-dropped | SSA | an ordinary (discharged) add dropped | fixtures; witness refused | 5 fixture modules fail; theorem build passes; `chain`: `stage validation failed: Concrete.Interfaces.SSA.WF` |
| S3-bir-branch-swapped | BIR | BIR formation swaps branch arms | theorem build fails | `Concrete/BIR/Build.lean` `allocateTerminator_restores` |
| S4-bir-instruction-dropped | BIR | each block's last instruction dropped | theorem build fails | `BIR/Build.lean` `lowerBlockArray_restores`, `lowerBlockArray_total` |
| S5-bir-trap-index-off | BIR | trap names the slot after its table entry | theorem build fails | `BIR/Build.lean` `allocateTerminator_restores` |
| S6-ssa-handoff-check-skipped | evidence | SSA handoff validator not run | theorem build fails | `Concrete/Memory/ReferenceSSAValidation.lean` `buildSSAImage_eq_candidate`, `buildSSAImage_result` |
| S7-renaming-check-skipped | evidence | SSA renaming validator not run | theorem build fails | `ReferenceSSAValidation.lean` `buildSSAImage_eq_candidate`, `buildSSAImage_result` |
| N1-lcb-trap-word-off | LCB | LCB body returns the next slot's trap word | theorem build fails | `Concrete/Backend/ValidateEmit.lean` `sim_terminal` |
| N2-runtime-trap-status-133 | runtime (sealed) | LCB runtime exits 133 instead of 134 on a trap | seal + fixtures + rows (no theorem) | seal FAIL; fixture `ConcreteChecks/StageInterfaces/BoundaryCleanup.lean:89` `qbeDiagnostics_short`; theorem build passes; 13 LCB rows fail, e.g. `FAIL overflow [lcb]: status 133 (expected 134)` |
| N3-trap-message-changed | LCB | emitted trap line says `overfluw` | theorem build fails | `Concrete/Backend/EmitLCB.lean` `emitBIRUnvalidated_structural`, `emitBIRUnvalidated_ok_of_wf` |
| N4-lcb-frame-8-short | native (LCB dependency) | AMD64 prologue reserves 8 bytes less than the frame | **not stopped**, no witness change | everything passes; see weak spot 3 |
| N5-runtime-trap-write-dropped | runtime (sealed) | LCB runtime exits 134 without writing the trap line | seal + fixtures + rows (no theorem) | seal FAIL; `BoundaryCleanup.lean:89`; theorem build passes; LCB trap rows fail with empty stderr |
| N6-lcb-overflow-bound-off | LCB | adapter's overflow compare against `2^bits + 1` | theorem build fails | `Concrete/Backend/LCBWordLemmas.lean` `checkedOp_steps` |
| N7-runtime-exit-threshold-255 | runtime (sealed) | LCB runtime treats 255 as a trap word | seal + fixtures + rows (no theorem) | seal FAIL; `BoundaryCleanup.lean:89`; theorem build passes; `FAIL boundary [lcb]: status 134 (expected 255)` and 2 more |
| V1-llvm-return-sext | LLVM | component sign-extends a u8 return word | rows only (no theorem) | `FAIL source_boundary [llvm]: status 134 (expected 255)`; `lit255`: llvm exit 134 |
| V2-llvm-trap-word-off | LLVM | component returns `257 + slot` on a trap | rows only (no theorem) | `source_trap [llvm]` names the wrong site; 5 LLVM rows fail |
| V3-llvm-overflow-signed | LLVM | an unsigned residual add calls the signed overflow intrinsic | theorem build fails | `Concrete/Backend/EmitLLVM.lean` `intrinsicDeclarations_globals` (the declared intrinsic is the one of the add's type), and the intrinsic examples at `:1712`, `:1814` |
| V4-llvm-edge-split-dropped | LLVM | a branch to one parameterized block on both arms is not split | **not stopped**, no witness change | no slice 0 program has that shape (the overflow guard's arms go to different blocks); rows and witnesses pass |
| V5-llvm-literal-left-refused | LLVM | LLVM refuses an operation whose left operand is a literal | theorem build fails | `EmitLLVM.lean` `emitInst_no_global`, `emitInst_ok_of_supported` (the emitter accepts well-formed BIR) |
| V6-llvm-trap-word-saturates | LLVM | LLVM trap word saturates at slot 1 (`256 + min slot 1`) | **SURVIVOR: miscompiles** | every check passes; witness row `trap_slot2` on LLVM prints `trap_slot2.con:3:19 (site 1)` instead of `:4:14 (site 2)`; LCB is right |
| P1-launcher-gets-component | publication | LLVM plan writes the component as `launcher.ll` | theorem build fails | `Concrete/Native/Plan.lean` `llvmPlan_ok` |
| P2-inventory-digests-inputs | publication | sha256 inventory hashes each job's inputs under its output names | rows only (run-time check) | `lcb_value_limit [llvm]: build failed`; `chain`: `TOOL-FAILURE: … retained build file changed during native build: component.o` |
| P3-inventory-validation-or | publication | inventory validation uses `\|\|` instead of `&&` | theorem build fails | `Concrete/Native/Publication.lean` `validate_inventory` |
| P4-replay-comparison-dropped | publication | native build no longer compared with its pinned replay | **not stopped**, no witness change | everything passes; see C2 and P5 |
| P5-replay-dropped-and-differs | publication | P4 and C2 together | **not stopped**, no witness change | everything passes: with the comparison gone, the replay difference C2 plants goes unnoticed (the replay's bytes are discarded, so the published executables are right) |
| P6-retained-check-dropped | publication | both `verifyRetained` calls removed | **not stopped**, no witness change | equivalent while the inventory is right |
| P7-inventory-and-check-dropped | publication | P2 with its run-time check removed | rows only (shell check) | the CLI publishes the wrong inventory; `dual-route harness` fails: `sha256sum -c` reports `component.o`, `launcher.o`, `llvm.exe: FAILED`; `chain` runs correctly |
| E1-link-inputs-premise-dropped | evidence | `P_link_inputs` replaced by `True` in the LCB-path premises | theorem build fails | `Concrete/Chain/NativeLinks.lean` `lcb_output_linkInputs` |
| E2-cli-runs-unchecked-route | evidence | `concrete build` selects the unchecked route key | **not stopped**, equivalent | CLI outputs byte-identical to pristine (round 1) |
| R1-ident-digit-refused | front end | lexer stops an identifier at a digit | theorem build fails | `Concrete/Lex.lean:647` `identContinue?_iff` |
| R2-ssa-self-add-refused | SSA | SSA producer refuses a residual add of a value to itself | fixtures; witness refused | only `ConcreteChecks/StageInterfaces/Memory/SharedOrigin.lean:69` `shared_origin_has_structural_output` fails (it happens to add a local to itself); theorem build passes; every registered row passes (rerun alone after the witness stopped `tests.sh`); `self_add` (trap on the unchecked route): `compiler failure: stage validation failed: Concrete.Interfaces.Memory.HandoffWF` |
| R3-ssa-budget-cut | driver | default SSA work budget 64000000 cut to 640000 | fixtures; witness refused | `Concrete/Certificate.lean` `raisedManifest_project` and the examples pinning the default; theorem build passes; rows not run (fixtures); `many_adds`: `BACKEND-LIMIT: … attempted tick 640,001 exceeds budgets.ssa-work-ticks = 640,000` (pristine exit 42) |

Summary of 44 mutants (C1 and C2 are controls, counted separately):

| outcome | count | mutants |
|---|---|---|
| theorem build fails | 22 | F1–F4, L1, L3–L5, S3–S7, N1, N3, N6, P1, P3, E1, V3, V5, R1 (F3 also by the seal) |
| theorem build passes; fixtures fail; the witness is refused at compile time | 6 | F5, L2, S1, S2, R2, R3 |
| theorem build passes; stopped by seal, fixtures and rows | 3 | N2, N5, N7 |
| theorem build passes; stopped by rows only | 4 | V1, V2, P2, P7 |
| not stopped, no witness change | 6 | N4, P4, P5, P6, V4, E2 |
| **survivors** (every check passes, a witness changes) | 1 | V6 |

Controls: `pristine` ok; C1 reported `SURVIVOR` with `llvm exit 178`; C2 killed by the replay
comparison's own refusal. Both required verdicts held.

## Coverage of the accepted language

The theorems say nothing about which programs are accepted, and LLVM's code generation, the
runtime and the published files are outside them. So for those, the rows are the only check.
`row_coverage.lean` runs every accepted `con:` row (expectation `exit`, `trap` or `llvm exit`)
through the registered lexer, parser, elaborator, eligibility and typing, decodes the slice-0
program (`CoreInput.decode`) and matches it against 37 shapes of the accepted language. Spelling
(comments, whitespace, grouping, radix and suffix refusals) is left out because the lexer's and
parser's completeness theorems (`Lex` `*_iff`, `Parse.parseStream_parity` and
`parseStream_exhaustive`) cover every input. The `bir:` rows are hand-built BIR, not source
programs, and are not counted.

At `fb80ad1d6`: **30 of 37 shapes are hit by 12 accepted source rows.** Missed:

| shape | what could hide there | witness added |
|---|---|---|
| `literal + local` | operand-order bugs in a backend (V5) | `lit_plus_local` |
| `local + itself` | aliasing of the two operands (R2) | `self_add` |
| a named binding never read | dead-code elimination that drops a trapping add | — |
| binder name with a digit | lexer refusal (R1, proved complete) | `digit_binder` |
| binder name with a non-ASCII letter | lexer refusal (proved complete) | — |
| exit 128..254 | sign handling of a return word that 255 does not reveal (C1) | `lit177` |
| trap at slot 2 or later | trap-word encoding for later slots (V6) | `trap_slot2` |

The witnesses are the runner's, not registered rows: this round changes no row. Turning the
missed shapes into registered rows is listed under the next round.

## Survivors

- **V6-llvm-trap-word-saturates** (`Concrete/Backend/EmitLLVM.lean:283`). The LLVM component
  returns trap word `256 + min slot 1`. Every theorem, fixture and registered row passes, because
  no registered row traps after slot 1. A program whose third residual addition overflows prints
  the second site's trap line on LLVM (`trap_slot2.con:3:19 (site 1)` instead of `:4:14 (site
  2)`) with status 134. LCB is right. This is weak spot 1.
- C1 is the planted survivor and is reported as one, as required.

## Weak spots and the roadmap rows that close them

| # | weak spot | mutants | what stops them today | closed by |
|---|---|---|---|---|
| 1 | The LLVM emitter's values. `registered_refines` and `run_refines` cover the LCB backend. On LLVM, `EmitLLVM`'s structural theorems pin shapes (intrinsic declarations, `emitBIR_ok_of_wf`, so V3 and V5 die), but no theorem pins return or trap words. | V1, V2, V6 (survivor), C1 | rows that happen to use the value (V1, V2); nothing for V6 | [R-0754](../../ROADMAP.md#r-0754): every LLVM image is checked directly or reaches the checked LCB image's conclusions through a whole-image equivalence (its LLVM images clause); a body-only equivalence does not pass. A defined semantics for the emitted IR subset is [R-0755](../../ROADMAP.md#r-0755), after slice 0. Until then, rows for the shapes coverage misses (`trap at slot 2 or later`, `exit 128..254`) would stop V6 and C1. |
| 2 | The LCB runtime's bytes (`Concrete/Backend/Runtime.lean`, sealed; premises `P_rt`, `P_trap_site`, `P_lcb_runtime_lowering`). The theorem build passes under all three runtime mutants. | N2, N5, N7 | the seal, the `BoundaryCleanup` fixture and LCB rows | [R-0754](../../ROADMAP.md#r-0754): for an image the checker accepts, runtime lowering, the runtime and trap rendering leave the trusted base, and its done-when (3) requires that altered runtime bytes be refused. The premise catalogue names R-0621 as owner of `P_rt` and `P_trap_site` (`Concrete/PremiseCatalog.lean:132`, `:136`); R-0754 discharges them for checked images. |
| 3 | The AMD64 frame (`P_lcb_compatibility` on x86_64 Linux). The misplaced slot lands in the red zone of a leaf body, so no slice 0 program can see it. | N4 | nothing | [R-0754](../../ROADMAP.md#r-0754)'s checker decodes the published image with its own ISA decoder and runs it from the entry point, so the frame bytes it checks are the ones that run. |
| 4 | The replay comparison. Nothing else sees a replay difference. | P4, P5, C2 | C2 shows the comparison is live; with it gone, nothing notices | [7d.4](../decisions.md#step-7d-implementation-and-whole-path-gate): the pinned-rebuild replay through the same Lean runner and an offline replay checker with a soundness theorem. |
| 5 | The published sha256 inventory. No theorem ties the inventory to the bytes it names. | P2, P6, P7 | the run-time retained-file check (P2); with it removed, only the dual-route harness's `sha256sum -c` (P7, a shell check in `tests.sh`) | [7d.4](../decisions.md#step-7d-implementation-and-whole-path-gate): the Lean SHA-256 and canonical framing with a registered typed image claim, field-coverage checks and transactional receipt writing; `P_digest_binding` remains only where a digest stands for bytes. |
| 6 | Acceptance. The headline theorems hold for runs that succeed, so a mutant that refuses valid programs is stopped only where a stage has its own completeness theorem (the lexer: R1; the LLVM emitter's `emitBIR_ok_of_wf`: V5; the validators' `checkHandoff_iff`). The SSA producer has none. | F5, L2, S1, S2, R2, R3 | fixtures, and the rows when they can run | [R-0744](../../ROADMAP.md#r-0744) lists "completeness for our own compiler's output" and "false rejections" among the costs its design reviews evaluate, but no row's done-when states that the registered chain accepts every valid slice-0 program, and R-0754 and 7d.4 concern accepted programs only. Recorded as a finding for the owner. |
| 7 | Fixtures hide the rows. `tests.sh rows` builds the library `Concrete` (with the `Concrete.Certificate` fixtures) first, so when a fixture there fails no registered row runs. | F5, L2, S1, S2, R3 | the fixtures | No roadmap row. Building only `Concrete.Stages` and the CLI before the rows would let them run past a fixture failure; that is a change to `tests.sh`, which this round does not make (no new shell). Recorded as a finding. |

E2 (the CLI route key) is equivalent: `Driver.run_refines` does not mention the literal key, and
the outputs are byte-identical. V4 and P6 are equivalent on slice 0: V4's shape does not occur,
and P6 removes a check that a correct inventory never triggers.

## Next round

- Registered rows for the missed shapes: a trap at slot 2 or later (stops V6), an exit in
  128..254 (stops C1-like bugs), `literal + local`, `local + itself` through an added local, and a
  dead `let` whose addition traps on the unchecked route.
- Mutants in the LCB dependency's verified path (`aarch64-macos`, `.lcbVerified`) on that host, to
  compare with N4.
- A dead-code mutant in the SSA producer for the `named binding never read` shape.
- Remove the scratch worktrees under `.lake/wrong-compiler` (`git worktree remove`) once no rerun
  needs them.
