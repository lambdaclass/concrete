# Wrong-compiler catalogue for slice 0, round 1

Owner goal (2026-12-09): check that the theorems are strong enough, not only that the checks
run. Each mutant is one small, plausible miscompilation, one exact source site of the compiler
(or of its pinned LCB dependency) replaced by another. A mutant that builds, passes every
registered check and changes a program's behaviour is a survivor: a finding that a theorem is
too weak.

The registry and runner are
[`scripts/checks/compiler/wrong_compiler.lean`](../../scripts/checks/compiler/wrong_compiler.lean).
Each mutant's `old`/`new` strings there are its exact patch. `--check` confirms that every site
occurs exactly once at the checkout. A run applies one mutant at a time in a scratch worktree
under `.lake/wrong-compiler`, with at most two at once, `LEAN_NUM_THREADS=4`, incremental builds
from a copy of the checkout's `.lake`, and a `timeout` on every step. It records:

1. the seal (`scripts/checks/stage_interfaces.sh`);
2. `lake build` of the default targets. If that fails, it also runs the *theorem build*: the
   modules of the headline theorems and the CLI (`theoremTargets`: `Concrete.Stages`,
   `Concrete.Slice0EndToEnd`, `Concrete.Driver.Refines`, `Concrete.Chain.NativeLinks`,
   `concrete`), without the kernel-evaluated fixtures in `Concrete.Certificate` and
   `ConcreteChecks`;
3. `scripts/checks/compiler/tests.sh rows`, with the mutant's witness rows appended. `tests.sh`
   first builds the library `Concrete`, which contains the `Concrete.Certificate` fixtures. When
   those fail, no row runs, and the runner instead runs the witness rows' emit step through the
   narrow emitter `scripts/checks/compiler/slice0_bir.lean` (`import Concrete.Stages`). That
   checks the BIR and Memory oracles against the row's expectation. The native step doesn't run;
4. `concrete build` of the mutant's witness sources on both backends, compared with the
   pristine observation.

Re-run from the repository root inside `nix develop`, after `lake build` and
`lake build concrete`:

    lake env lean --run scripts/checks/compiler/wrong_compiler.lean --check
    lake env lean --run scripts/checks/compiler/wrong_compiler.lean --jobs 2 [ID...]

## Revisions measured

The pristine control and the first 20 mutants ran at `2460a3fa1`. The next 12 ran at `bc94b1da4`
(round 1b, `--resume`). The seven mutants whose default build failed only in fixture modules
(F5, L2, S1, S2, N2, N5, N7) were rerun at `baded5379`, which adds the theorem build and the
emitter fallback below. The three revisions differ only in the runner file itself, which is not
a Lake target and is not read by `tests.sh`. The raw table is `results.tsv` under
`.lake/wrong-compiler/results`, and is not tracked. For the 18 other build
kills, the failing module is inside the import closure of the theorem build (checked against the
`import` lines of `Concrete.Stages`, `Concrete.Slice0EndToEnd`, `Concrete.Driver.Refines`,
`Concrete.Chain.NativeLinks` and `Main`), so the theorem build would fail as well. The pristine
control passed the seal, `lake build` (374 jobs) and `tests.sh rows` (85 examples, 139 backend
runs, `dual_route_harness: PASS=79 FAIL=0`), and all seven witnesses matched.

## Results

"Theorem build fails" means a proof (or a kernel example) in a module the headline theorems
import stops building. The declaration given is the first one with an error. "Validator" means
the registered producer validator refuses the program at compile time; the theorem assumes it
accepted. That refusal is sound, and no wrong program is emitted.

| id | stage | mutation | what stops it | evidence |
|---|---|---|---|---|
| F1-lit-255-as-254 | front end | literal 255 scanned as 254 | theorem build fails | `Concrete/Lex.lean:1481` `integerDigits_witness`; `:1504` `integerDigits_complete`; Lex `decide` examples at `:1749`, `:1760`, `:1768` |
| F2-leading-zero-accepted | front end | decimal leading-zero refusal dropped | theorem build fails | `Concrete/Lex.lean:1482` `integerDigits_witness`; `:1770`, `:1771` leading-zero examples |
| F3-unreachable-accepted | front end (sealed) | STMT-14 unreachable-statement refusal dropped | seal + theorem build | seal FAIL; `ConcreteSpec/StageInterface.lean:1770` `body_spec` |
| F4-checked-add-wraps | front end / lowering | every add marked statically discharged, so checked `+` wraps | theorem build fails | `Concrete/Core/LowerMIR.lean:2375` `lowerWith_consumesEvidence`; `:4559` `mir_simulate_rows` |
| F5-overflow-trap-dropped | SSA | overflow guard branches to the continuation on both arms | fixtures + validator | fixtures fail (`Concrete/Certificate.lean:1596` `overflowPairLCB`, `:2220` `overflowLLVMCarriers`, and `ConcreteChecks` structural-output examples such as `Memory/FieldRead.lean:97`); the theorem build passes; witness `residual_trap` (unchecked route): `compiler failure: stage validation failed: Concrete.Memory.SSARenaming.ResidualGuard` |
| L1-let-order-swapped | lowering | a binding's instructions placed after the rest of the block | theorem build fails | `LowerMIR.lean:1072` `lowerBindings_spec`; `:1815` `lowerBindings_prefix`; `:4378` `mir_simulate_rows` |
| L2-flag-reuses-result-register | SSA | overflow flag gets the result's register | fixtures + validator | fixtures fail (`Concrete/Certificate.lean:1596` `overflowPairLCB`, `:2220` `overflowLLVMCarriers`, and `ConcreteChecks` structural-output examples such as `Memory/FieldRead.lean:97`); the theorem build passes; witness `residual_trap`: `stage validation failed: Concrete.Interfaces.SSA.WF` |
| L3-return-wrong-binding | lowering | `return` reads the previously numbered local | theorem build fails | `LowerMIR.lean:1849` `lowerProgram_promotion`; `:4280` `mir_simulate_rows` |
| L4-discharge-misindexed | lowering | a binding looks up the next site's discharge | theorem build fails | `LowerMIR.lean:1072` `lowerBindings_spec`; `:1800` `lowerBindings_prefix` |
| L5-literal-off-by-one | lowering | u8 literal encoded one too high | theorem build fails | `LowerMIR.lean:662` `add_safety_eq`; `:3469` `sbm_readAtom` |
| S1-add-operands-swapped | SSA | residual add's operands swapped | fixtures + validator | fixtures fail (`Concrete/Certificate.lean:1596` `overflowPairLCB`, `:2220` `overflowLLVMCarriers`, and `ConcreteChecks` structural-output examples such as `Memory/FieldRead.lean:97`); the theorem build passes; witness `residual_trap`: `stage validation failed: Concrete.Memory.SSARenaming.InstRenames.addWithOverflow` |
| S2-op-dropped | SSA | an ordinary (discharged) add dropped | fixtures + validator | fixtures fail (`Concrete/Certificate.lean:1584`, `:2066`–`:2226`, and `ConcreteChecks` `Memory/SharedOrigin.lean:69`, `DriverRefusals.lean:215`); the theorem build passes; witness `chain` through `concrete build`: `INTERNAL: compiler failure: stage validation failed: Concrete.Interfaces.SSA.WF` |
| S3-bir-branch-swapped | BIR | BIR formation swaps branch arms | theorem build fails | `Concrete/BIR/Build.lean:231` `allocateTerminator_restores` |
| S4-bir-instruction-dropped | BIR | each block's last instruction dropped | theorem build fails | `BIR/Build.lean:267` `lowerBlockArray_restores`; `:763` `lowerBlockArray_total` |
| S5-bir-trap-index-off | BIR | trap names the slot after its table entry | theorem build fails | `BIR/Build.lean:234` `allocateTerminator_restores` |
| S6-ssa-handoff-check-skipped | evidence | SSA handoff validator (`checkHandoff`) not run | theorem build fails | `Concrete/Memory/ReferenceSSAValidation.lean:36` `buildSSAImage_eq_candidate`; `:87` `buildSSAImage_result` |
| S7-renaming-check-skipped | evidence | SSA renaming validator not run | theorem build fails | `ReferenceSSAValidation.lean:42` `buildSSAImage_eq_candidate`; `:92` `buildSSAImage_result` |
| N1-lcb-trap-word-off | LCB | LCB body returns the next slot's trap word | theorem build fails | `Concrete/Backend/ValidateEmit.lean:3633` `sim_terminal` |
| N2-runtime-trap-status-133 | runtime (sealed) | LCB runtime exits 133 instead of 134 on a trap | seal + fixtures + rows (no theorem) | seal FAIL; fixture `ConcreteChecks/StageInterfaces/BoundaryCleanup.lean:89` `qbeDiagnostics_short` fails; the theorem build passes; 14 LCB rows fail, e.g. `FAIL overflow [lcb]: status 133 (expected 134)`; see finding 6 |
| N3-trap-message-changed | LCB | emitted trap line says `overfluw` | theorem build fails | `Concrete/Backend/EmitLCB.lean:1089` `emitBIRUnvalidated_structural`; `:2451` `emitBIRUnvalidated_ok_of_wf` |
| N4-lcb-frame-8-short | native (LCB dependency) | AMD64 prologue reserves 8 bytes less than the frame | **not stopped**, no behaviour change observed | seal, build, rows (83 examples, 135 runs) and witnesses `chain`, `lets` all pass; see finding 1 |
| N5-runtime-trap-write-dropped | runtime (sealed) | LCB runtime exits 134 without writing the trap line | seal + fixtures + rows (no theorem) | seal FAIL; fixture `ConcreteChecks/StageInterfaces/BoundaryCleanup.lean:89` `qbeDiagnostics_short` fails; the theorem build passes; 14 LCB rows fail, e.g. `FAIL overflow [lcb]: status 134 (expected 134), stderr ` (empty); see finding 6 |
| N6-lcb-overflow-bound-off | LCB | adapter's overflow compare against `2^bits + 1` | theorem build fails | `Concrete/Backend/LCBWordLemmas.lean:1089` `checkedOp_steps` |
| N7-runtime-exit-threshold-255 | runtime (sealed) | LCB runtime treats 255 as a trap word | seal + fixtures + rows (no theorem) | seal FAIL; fixture `ConcreteChecks/StageInterfaces/BoundaryCleanup.lean:89` `qbeDiagnostics_short` fails; the theorem build passes; `FAIL boundary [lcb]: status 134 (expected 255)` and 2 more; witness `lit255`: lcb exit 134 with 39 stderr bytes; see finding 6 |
| V1-llvm-return-sext | LLVM | component sign-extends a u8 return word | rows only (no theorem) | `FAIL source_boundary [llvm]: status 134 (expected 255)`, stderr `concrete: runtime: invalid result word`; witness `lit255`: llvm exit 134 with 39 stderr bytes (pristine 255, none); see finding 2 |
| V2-llvm-trap-word-off | LLVM | component returns `257 + slot` on a trap | rows only (no theorem) | `FAIL source_trap [llvm]`: the trap line names `site 3` for site 2; the last slot's trap gives `concrete: runtime: invalid result word` (`source_legal_binder_trap`, `source_two_site_second_trap`); 5 LLVM rows fail; see finding 2 |
| P1-launcher-gets-component | publication | LLVM plan writes the component as `launcher.ll` | theorem build fails | `Concrete/Native/Plan.lean:213` `llvmPlan_ok` |
| P2-inventory-digests-inputs | publication | sha256 inventory hashes each job's inputs under its output names | rows only (run-time check) | `slice0: tests/slice0/lcb_value_limit.con [llvm]: build failed`; witness `chain`: `TOOL-FAILURE: … retained build file changed during native build: component.o`; see finding 3 |
| P3-inventory-validation-or | publication | inventory validation uses `\|\|` instead of `&&` | theorem build fails | `Concrete/Native/Publication.lean:22` `validate_inventory` |
| P4-replay-comparison-dropped | publication | native build no longer compared with its pinned replay | **not stopped**, no behaviour change | seal, build, rows and witness pass; see finding 4 |
| E1-link-inputs-premise-dropped | evidence | `P_link_inputs` replaced by `True` in the LCB-path premises | theorem build fails | `Concrete/Chain/NativeLinks.lean:336` `lcb_output_linkInputs` |
| E2-cli-runs-unchecked-route | evidence | `concrete build` selects the unchecked route key | **not stopped**, equivalent | seal, build, rows and witness pass; the CLI outputs are byte-identical to pristine (see finding 5) |

Summary of 32 mutants:

| outcome | count | mutants |
|---|---|---|
| theorem build fails | 19 | F1–F4, L1, L3–L5, S3–S7, N1, N3, N6, P1, P3, E1 (F3 also by the seal) |
| theorem build passes; fixtures fail and the validator refuses the witness at compile time | 4 | F5, L2, S1, S2 |
| theorem build passes; stopped by seal, fixtures and rows | 3 | N2, N5, N7 |
| theorem build passes; stopped by rows only | 3 | V1, V2, P2 |
| not stopped, no behaviour change observed | 3 | N4, P4, E2 |
| survivors (behaviour change, every check passes) | 0 | — |

Verdict strings in `results.tsv`: 18 `killed: build`, 1 `killed: seal + build`, 4
`killed: fixtures + refusal`, 3 `killed: seal + fixtures + rows`, 3 `killed: rows`, 3
`not stopped (no witness change)`.

## Findings

No mutant survived: none built, passed every check and changed the behaviour of a program
it compiled. The points below are where a theorem does not stop a mutant, either because the
code is outside the theorems (a premise) or because the mutant is equivalent. Each names the
premise or theorem involved. None is fixed here.

1. **N4, LCB AMD64 frame size (premise `P_lcb_compatibility`).** On `x86_64-linux`,
   `Concrete.lcbPath` is `.lcbCompatibility` (`Concrete/Theorem.lean:193`), so LCB's AMD64
   printer (`.lake/packages/lean-compiler-backend/LeanCompilerBackend/AMD64.lean:493`) is covered
   only by the premise. The slice 0 body is a leaf that addresses its slots from `%rbp`. For the
   `chain` program the pristine frame is 32 bytes (`subq $32, %rsp`, slots down to `-32(%rbp)`).
   With the mutant, the lowest slot sits 8 bytes below `%rsp`. That is inside the System V red
   zone, which a leaf never clobbers, so no slice 0 program can observe the change. It becomes
   observable once a body calls a function or runs on a target without a red zone. No theorem or
   check covers this site. [R-0754](../../ROADMAP.md#r-0754)'s final-image checker is where it
   should be stopped.
2. **V1, V2: the LLVM emitter is not under a refinement theorem (premise `P_print`).**
   `Slice0EndToEnd.registered_refines` and `Driver.run_refines` are stated for LCB profiles.
   The LLVM component's printing of return and trap words (`Concrete/Backend/EmitLLVM.lean:283`
   and the return `zext`) builds under both mutants. Only the boundary and trap rows stop them,
   because those rows happen to use 255 and the trap words. A mutant in the LLVM emitter that
   changes only values the rows don't exercise would survive (next round).
3. **P2, the published sha256 inventory.** No theorem relates the published inventory to the
   bytes it names. The mutant is stopped at run time by the runner's retained-file verification
   (`TOOL-FAILURE: … retained build file changed during native build`), so `concrete build`
   refuses and publishes nothing.
4. **P4, the replay comparison is not pinned.** Deleting the check that compares a native build
   with its pinned replay (`Concrete/Native/Build.lean`) builds and passes every row. The
   builds are deterministic, so behaviour is unchanged. But nothing would notice the check being
   lost, and no control plants a replay difference that this check must refuse.
5. **E2, the CLI route key only names the claim.** With `.unchecked` in `keyOf`
   (`Concrete/Driver/Build.lean:76`), the CLI selects `slice0Instance b .unchecked`. Its
   `sourcePhaseOf`/`finishOf` run the checked chain (`front`, `afterAdmission`) at both routes, so
   residual and static overflows are still refused (`AdditionFits`). A probe on
   `let a: u8 = 7; return a + 1;` gave byte-identical outputs to pristine, `runtime-premises.txt`
   included. The mutant is equivalent. Note that `Driver.run_refines` does not mention the IO
   driver's literal key, so the build doesn't notice the claim identity changing.
6. **The LCB runtime's bytes (N2, N5, N7; `Concrete/Backend/Runtime.lean`, sealed).** The
   theorem build passes under all three mutants, so no theorem in it constrains the runtime's
   trap status, its trap write or its exit-word threshold. The premise catalogue lists the
   runtime's behaviour as `P_rt` and `P_trap_site` (`Concrete/PremiseCatalog.lean:132`, `:136`).
   What stops these mutants is the seal, which pins the file's bytes, the `BoundaryCleanup`
   fixture, and 3 to 14 rows each. Outside a reseal round, the seal alone would refuse them.
7. **Fixture kills in front of validators (F5, L2, S1, S2).** In the default build, these are
   stopped only by kernel-evaluated fixtures that pin particular outputs:
   `Concrete.Certificate`'s overflow-pair and carrier examples and `ConcreteChecks`
   structural-output examples. With the fixtures set aside, the theorems still hold. The
   registered validators refuse each witness at compile time (`SSARenaming.ResidualGuard`,
   `SSA.WF`, `SSARenaming.InstRenames.addWithOverflow`), so no wrong program is produced, and
   `buildSSAImage_eq_candidate` (S6, S7) shows those validators cannot be skipped. The theorems
   don't promise acceptance, though. A mutant that makes the compiler refuse valid programs is
   stopped only by fixtures and rows. Because `tests.sh rows` builds `Concrete` first, a
   fixture failure also hides every row, so for these four the rows give no evidence.

## Next round

- LLVM emitter mutants aimed at values and shapes the rows don't cover: literal decoding
  (`decodeLiteralArg`), the overflow intrinsic's signedness, edge splitting. These should show
  finding 2 as a real survivor, or show that rows cover more than expected.
- A replay-difference control for finding 4, and a mutant that removes the retained-file
  verification behind P2.
- Mutants in the LCB dependency's verified path (`aarch64-macos`, `.lcbVerified`), run on that
  host, to contrast with finding 1.
- Mutants that turn into acceptance changes (over-strict refusals): the theorems don't promise
  acceptance, so only rows and fixtures can stop them. Measure how much of the accepted language
  the rows cover.
- Run the theorem build for every mutant (not only after a fixture failure), so each kill is
  attributed to a theorem without relying on the import-closure argument above.
