# The Concrete compiler: slice 0 design (provisional)

PROVISIONAL. The Slice 0 prototype compiles standalone `.con` files through both native backends. This guide also retains the original Slice 0 design sketch (revision 8, 2026-11-06). Slice 0 is built before the owner freezes Core (`A2c`) and makes no normative claim before that freeze. [Decision](../docs/decisions.md#decided-project-proof-infrastructure).

## Running the current slice

The driver accepts a canonical project-relative `.con` path. A root `Concrete.toml` is optional. If present, it must pin the language rules with `language-rules-version = "0.1"`, and it may raise or tighten the SSA checker's work limit with `[budgets] ssa-work-ticks` ([decision](../docs/decisions.md#decided-2026-12-06-language-rules-pin)). Step 7c refuses every other table or key before compilation. The [stack-budget amendment](../docs/decisions.md#amendment-2026-12-06-stack-budget) adds `[policy] max-stack-bytes` with its enforcement at slice 0 closure. From the repository root, enter `nix develop` and run:

```sh
LEAN_NUM_THREADS=2 lake build concrete
.lake/build/bin/concrete build tests/slice0/answer.con -o build/answer
```

On success, `build/answer` contains `llvm.exe` and `lcb.exe`. Both return 42 for the checked-in file, whose last byte is a newline. The [kernel-checked driver controls](#supporting-theorems) run the same registered pipeline on embedded sources.
Use `--backend llvm` or `--backend lcb` for a single executable. The Lean runner executes the
native tool policy's jobs in a stage, lowers the LCB runtime shim in process, verifies the retained
files, and requires a replay in another directory to agree. The Lake-built CLI flushes the selected
language-rules version before publication. Use exit status 0 to confirm
publication. Each backend retains an ordered job trace and a SHA-256 inventory of its inputs,
objects and image, and its evidence receipt (`<backend>.receipt`) and pre-link certificate
(`<backend>.certificate`): the record of the run that the checked replay terms re-run, bound to
the exact source, root manifest, route, backend, target and tool pins
([Native/Receipt.lean](Native/Receipt.lean)). Each image also has its detached certificate
(`<backend>.cert`) or a note of why it has none (`<backend>.cert-refused`), and the LCB image its
image-validated receipt (`lcb.image-receipt`) or a note of why it has none
(`lcb.image-receipt-refused`) ([Native/Build.lean](Native/Build.lean)), and its stack fact
(`<backend>.stack-fact`): the image's stack bound, its status and premises, and the verdict on the
project's stack limit ([Native/StackFact.lean](Native/StackFact.lean)). The build receipt
`runtime-premises.txt` lists the open environment premises for loading, stack provisioning,
launch admission, OS liveness, stderr and exit progress, agreement with the target ISA, and the
fidelity of the process model to the operating system.

### Slice 1 driver follow-ups

- R-0576, R-0589 and
  R-0603 own the project decoder beyond the step 7c allowlist (the pin and `[budgets]`; slice 0's `[policy] max-stack-bytes`
  lands with its enforcement at slice 0 closure), its later
  key spellings and revisions,
  project and dependency identity resolution, and the CI requirement for a recorded assumption
  diff. The recognizer accepts the whole TOML 1.0.0 grammar within its byte and nesting bounds
  (floats, date-times, arrays of tables and every other value and header form) and classifies each
  value by type, so valid TOML outside the selected schema is a pin, key or value refusal
  (`MANIFEST-PIN`, `MANIFEST-KEY`, `MANIFEST-VALUE`), and only text that is not TOML is
  `MANIFEST-SYNTAX`. R-0589 owns indexed key and table lookups, the admission judgment, and
  correspondence theorems for the driver checks. The Lean policy checker
  can exercise typed requirements against slice 0 MIR and returns per-function coverage. It reports
  missing stack evidence explicitly. Inherited policy conjunction has a regression control.
  Independent compiler fact derivations and their soundness belong to R-0575.
  The general inherited-scope proof and registry examples for the remaining clause variants
  stay under R-0576. Typed assumption identities and set diffs are available for the future
  revision-aware CI reader.
- R-0586 owns grant decoding, the authority-backed Core oracle and trace serialization.
  The authority evaluator can now replay typed launch grants and return their event trace.
  The Core replay boundary accepts a supplied startup configuration and oracle and returns
  the evaluator's events, ending and residual state. Compare the same checked
  slice 1 source through the reference and native paths under R-0698 once the native pipeline
  accepts the slice 1 constructs and explicit abort. R-0586 also owns validation of grant identity
  uniqueness before issuing grants.
- [Q8.6](../docs/decisions.md#decided-2026-11-05-core) requires the full retained dependency
  closure. R-0505 ([Verified growth](../ROADMAP.md#e-verified-growth)) owns binding and validating the runtime loader and system
  libraries as part of final-image validation. R-0509 owns the trusted toolchain inventory.
  The current replay covers the emitted inputs, objects and image. R-0578
  owns sharing the typed launcher input boundary with LCB. R-0509 also owns coverage of the
  CLI root in the environment-level axiom and example scans.

Choose an absent output path. The CLI resolves ancestor symlinks and rejects an existing
entry at the destination, including an empty directory, a file or a dangling symlink.
Replacing a published generation is refused. After checking that the normalized destination
is absent, the CLI creates missing parent directories. Those parents can remain after a failed
build.

Both CLIs build in a fresh sibling stage, validate its exact regular-file inventory and
flush output before publishing it with one directory rename. Under the
output-directory exclusivity premise, other processes preserve the chosen destination and its
ancestor entries from destination resolution through rename or cleanup, and the owned stage
from acquisition, including filesystem aliases. The exact inventory guarantee also requires
the Lean runtime premise to supply complete successful `readDir` listings. Lean 4.35's POSIX
`readDir` can report success after a partial enumeration. A failed build preserves its
primary refusal. Successful cleanup removes
the owned stage. Interruption or cleanup failure can leave a private stage, and a later build
allocates a fresh one.
The transaction provides atomic visibility during normal execution. It uses no fsync
and makes no host-failure durability claim. Replay catches incomplete output after power loss.

`scripts/checks/compiler/tests.sh` also compiles the `con:` manifest rows. For trap rows it
first checks that admission refuses, then runs the same lowering stages without the
evidence and compares both native observations.

## Scope

This document describes **the Slice-0 compiler prototype**: its stages, IRs, proof strategy, premises and gates. For the frozen slice-indexed stage-interface contracts replacing these provisional Slice-0 carriers at cutover, see [docs/compiler/STAGE_INTERFACES.md](../docs/compiler/STAGE_INTERFACES.md). For the frontier compiler architecture research series (`R-0730`–`R-0742`—including the cutover's closed per-IR pass slots and split optimizing-pass provenance rule, multi-obligation BIR/LCB validators, private proved-convertible `LayoutPlan` synthesis, non-vacuous cost preservation, safe open modules, `QueryDB`, and Stage-0 day-one foundations), see [docs/proposals/compiler-architecture/README.md](../docs/proposals/compiler-architecture/README.md). Language rules are not restated here. They live in `ConcreteSpec`, and this document links to them:
- the scalar Core fragment and its embedding in [`ConcreteSpec/Spec/Slice0.lean`](../ConcreteSpec/Spec/Slice0.lean);
- its behaviour theorems: [`ConcreteSpec/Proofs/Slice0.lean`](../ConcreteSpec/Proofs/Slice0.lean);
- what the parent process observes, including the trap status and the trap line: [`ConcreteSpec/Spec/Observation.lean`](../ConcreteSpec/Spec/Observation.lean);
- the Slice 0 lexical and grammatical judgments in [`ConcreteSpec/Spec/Surface0.lean`](../ConcreteSpec/Spec/Surface0.lean).

The conformance manifest includes hand-written BIR programs, Concrete source files and CLI cases. The `bir:`, `con:` and `cli:` rows in `tests/manifest.tsv` select the corresponding runner.

## The pipeline

`concrete build` runs one pipeline: the checked route of the registered Slice 0 pipeline (`Concrete/Interfaces/Pipeline.lean`) on the production bundle `Driver.production`, at `Driver.productionProfile backend target` ([driver adoption](../docs/compiler/STAGE_INTERFACES.md#driver-adoption-r-0743-step-7c)). The kernel checks `Driver.production = Slice0EndToEnd.passes` by `rfl` (`Driver.production_eq`). The driver loads the input (`Stages.Input`), runs the registered front end (lexer, parser, elaborator, admission) as `Driver.sourcePhase` before it reads the configured native target, so a source refusal wins over a tool failure, and then runs the rest of the chain (MIR, Memory, SSA, BIR, emission) as `Driver.finish` once per backend. `Driver.build_eq_phases` proves the two phases are exactly `Driver.build`, and `Driver.run_erase` that the driver's typed run is the registry's run. Registry failures map to CLI refusals through the total `StageFailure.toRefusal`, which keeps each failure's exit code. The files written are determined by the registered output: `component.ll` and `launcher.ll` are its bytes (`LLVMInput.bytesAt`), `lcb_body.s` is the assembly `EmitLCB.assemble` produces from the LCB output's body and `lcb_rt.ssa` is its `runtimeInput`.

The scalar modules (`MIR.lean`, `Memory.lean`, `SSA.lean`, `BIR.lean`, `Backend/LLVM.lean`, `Backend/LCB.lean`) no longer feed `concrete build`. They remain as test oracles and audited theorems for the `bir:` manifest rows and several checks (ISS-0158). The rest of this section describes them where it says scalar.

**CheckedCore and lowering.** The scalar prototype embeds the spec’s Slice 0 fragment into Core. Admission records a binder and known value for each addition its evidence proves safe. MIR projects the matching token to an optional integer. Scalar Memory evaluates ordered stores over a table of local values. The indexed interfaces specify the richer memory, occurrence and provenance contracts for cutover.

The compiler imports `Slice0.Program` and `Slice0.toCore` through `Concrete/Core.lean`. `Admission.prepareParsed` uses `SurfacePreparation.prepareSurface0` for the surface AST. A residual addition in the conformance route retains its operands and operator span. SSA emits an overflow check and a branch to a trap block for that addition. The unchecked route still checks eligibility and static rules.

**Proof strategy per pass**

| Pass | Current evidence |
|---|---|
| Bytes → loaded source | `Driver.bytes_refines` and `Driver.bytes_refines_llvm` restate the driver theorems from the bytes `concrete build` reads (`Driver.BuildBytes`: the `SOURCE` argument, `Concrete.toml` or its absence, the source file), with path admission, the `.con` rule, the manifest's resolution and the single-file load inside the proof (`BuildBytes.run_ok`). `selectBuild` loads through `BuildBytes.loadVia` with the CLI's reads (`BuildBytes.cliLocate`, `cliReadManifest`, `cliReadSource`), which `BuildBytes.loadCli_reads` proves, in `IO`, is `BuildBytes.load` of the bytes those reads return; that the argument and the reads are the user's argument and the files' bytes is a Lean runtime premise of the trusted-base table. On every byte input the front end refuses with a cited, located refusal (or, for an admitted argument that names no `.con` file, the CLI's usage refusal, which cites no rule) or lexes and parses (`BuildBytes.front_total`); `ConcreteChecks.FrontendFallback` bans panics and default fallbacks from its compiled code. |
| Lexer | Successful lexing implies the lexical judgment (`Lex.lex_correct`). |
| Parser | Proved directly by the certified `sliceParser slice0` + frozen `Elab.surfaceProgram` cutover (`Parse.parseStream_derives`, `Parse.parseStream_parity`, `Parse.parseStreamWithRefusal_ne_error_none`, `Concrete.FrontendPremises.parse_discharged`). |
| Elaboration | `Frontend.Validate.elaborator_sound` covers the registered elaborator when wired to `IntegratedCore.elaborate`. `registeredSlice0Parsed_refines` proves source safety and hosted refinement from the registered parse tree through elaboration, eligibility and typing for `ConcreteSpec.Slice0Source.Execution`. `registeredSlice0ParsedAdmitted_refines` covers the checked route through registered admission. |
| Admission, MIR and Memory | `MIR.lower_correct` uses `Admission.admit_never_traps`. `Memory.lower_correct` and `Memory.lower_admitted_correct` preserve the Core outcome through the scalar Memory lowering. |
| Registered Memory → SSA | `ssaRenaming_refines` proves whole-program behavioral refinement from the renaming check and Memory handoff invariant. `ReferenceSSA.buildSSA_validated` proves the registry’s SSA validation hypothesis for the reference producer, and `Premises.registeredMemorySSA_refines` proves the behavioral conjunct of `BuildsSSA` on the SSA edge wired to that producer. |
| Registered source → LCB | `Slice0EndToEnd.registered_refines` composes both Slice 0 routes of the reference registry bundle (`Slice0EndToEnd.passes`) on LCB profiles, from the parsed source to the emitted LCB output: source safety and behavioral refinement. Its only hypothesis is that the run succeeds; applying it to the run the installed `concrete` executable performs relies on the Lean kernel, compiler and runtime premises of the trusted-base table. `concrete build` runs this bundle on the checked route (`Driver.production_eq`), and the theorem covers that run's output as the `LCBInput` carrier (`Driver.finish_lcb_ran`, `Driver.run_refines`), not the files written from it (the assembly of its body and its runtime input). LCB's observation model has no resource-exhaustion observation, so the theorem says nothing about exhaustion; it excludes exhaustion only in the Memory execution matched to a terminating LCB execution. The step to the native image, `Premises.Slice0LCBImage`, over the handoff from the exact registered output to the image (`Premises.RegistryLCBHandoffs`), is proved under the named LCB-path premises (`Slice0EndToEnd.registered_lcb_image`). |
| Scalar SSA → BIR | The SSA validator proves BIR well-formedness and the return value or trap kind on the recorded Memory/BIR pair. `SSA.lower_wf` and `SSA.lower_correct` give the two results. Exact source provenance is a separate obligation. |
| BIR → LCB adapter | The LCB adapter theorem applies to well-formed BIR that the adapter accepts. |
| Registered source → LLVM | On LLVM profiles every registered edge before `emit` is validated, and the emitter edge is trusted under the LLVM printer premise at its exact output, the `LLVMInput` carrier. Under that premise alone, `Slice0EndToEnd.registered_refines_llvm` proves on both routes that the source is safe and that every behavior the opaque `llvmBehaviors` gives the exact component and launcher bytes is a source behavior. |
| Native | For an aarch64-linux LCB image whose detached certificate and checks against the registered run accept it, `concrete build` publishes an image-validated receipt (`lcb.image-receipt`, `NativeImage.Receipt.issue`). For every build with one, on either route, `NativeImage.Receipt.issue_image` proves the source-to-image correspondence of the traced image without the LCB-path premises, with its launch conditions in the conclusion, and `Native.lcb_exe_image` that the published `lcb.exe` is that image. Compiled code makes the receipt's checks, so the receipt records them as compiler-checked. `concrete verify`, the [release audit](../docs/decisions.md#decided-2026-12-30-kernel-replay-release-audit), has the Lean kernel check that the published `lcb.exe` and `lcb.cert` pass them for the source (`Native.Verify.lcbImage`; with `--compiled`, compiled code evaluates the same term and says so), and `Native.Verify.lcbImage_sound` derives the correspondence of the published image from that. Every other image claim is conditional on its named premises: an LCB image without such a receipt, and every LLVM image, which is not independently checked. The verifier's reference registry (`ImageTheorem.nativeReference`) registers aarch64-linux, its process specification under its execution policy, and no other target. For an aarch64-linux image that `NativeImage.Arm64Check.check` accepts against the certificate its bytes determine (`Arm64Check.certificateOf`), whose published file agrees with those bytes, `NativeImage.Arm64Claim.imageClaim` proves the conditional-stack claim over the Slice 0 source semantics at the image's checked stack demand, given that the profile's image stack bound covers that demand, a source observation of the program whose status and stderr the certificate's observation reads, and a launch ready at the certificate's window (the producer's controls: `ConcreteChecks.NativeImage.ImageReceipt`); an image-validated receipt binding replays such a claim through the registry (`Certificate.ImageBindingReplays`, the conjunct `Certificate.ValidatedReceiptChecks` adds to the registered receipt checks), which gives the image step's source-to-image correspondence (`Certificate.ValidatedReceiptChecks.sourceImageObservations`). For LCB the step from the registered output to the image, `Premises.Slice0LCBImage` over the handoff `Premises.RegistryLCBHandoffs`, is proved under the named LCB-path premises (`Chain.lcb_outputImage`). For LLVM, `Premises.RegistryLLVMPremises` states the native premises at the module pair of an `LLVMInput` carrier, including the LLVM module well-formedness and semantics premises, which the LLVM printer premise does not supply, and `Slice0EndToEnd.registered_llvm_image` proves the source-to-image correspondence under those and the printer premise, for every build whose handoff consumes the run's module pair (`Premises.RegistryLLVMHandoffs`). The native conformance test builds the checked-in fixtures on both backends. |

**The scalar BIR contract.** BIR defines integer and flag values, the site table used to decode trap results, and a frame-slot count. Final-image stack bytes require separate evidence about the native artifact and launcher.
BIR is the one boundary that both backends read. It is designed for both from the start:
- block-argument SSA;
- `add.ovf` returns `(value, flag)`;
- `br`/`condbr`;
- a trap terminator that indexes the site table.

The LLVM emitter uses overflow intrinsics. For supported widths the LCB adapter expands overflow checks using word operations and comparisons.

**Both backends run in slice 0.**

The **LLVM printer** is unverified. Its premise covers the bytes the CLI writes (`LLVMInput.packageBytes`).

The **BIR → LCB-IR adapter** is the first backend proof target. `adapter_correct` states that the adapter's output, under **LCB's own semantics** (`LeanCompilerBackend.Verified.Source`, the `ssa-int-v2` profile, imported and never restated), has the BIR behaviour. It is proved (`Proof.adapter_correct`) for every WF program the adapter accepts (`adapt p = .ok f`). The backend contract is complete (owner, 2026-11-08): `LCB.emit : Program → Except Refusal (Source.Function × SiteTable)` represents adaptation failure, `LCB.artifact` builds only from a successful `emit`, and `Proof.emit_correct` (success implies correctness), `Proof.artifact_of_emit_error` (a refusal produces no artifact, for every target) and `Proof.artifact_correct` (every artifact comes from a correct `emit`) state it.

The adapter's output is handed to LCB **in process**, as the value: on `aarch64-macos` through LCB's verified first path (`Verified.compileFunction`), on the Linux targets through LCB's compatibility backends (`Verified.reify`, then `AMD64`/`AArch64.emitModuleValidated`). No printer or importer sits between the adapter and LCB. The QBE text of the body is a debug dump only. The conformance gate checks the LCB job profile for paired executable fixtures on the two CI hosts.

**The `adapter_correct` proof, in layers** (in `Backend/LCB.lean`, namespace `Proof`):
1. *Values* (proved): `enc` represents an integer as its 32-bit word and a flag as 0/1; `binaryBits_exact`, `wrap_word` (the mask-and-rebias expansion computes `wrap t`) and `flag_word` (the unsigned compare is exactly `inRange`), over the profile's types.
2. *Instructions*: the invariant is: `env.size = f.valueWidths.size = valueCount p`, every width is `word`, and for every register `r` with BIR `lookup benv r = some v` (the newest binding: BIR's list shadows on loops where LCB overwrites a slot), `env[id r] = some (enc v)`, and every current integer binding `.int t x` is in range (`t.inRange x`: `Agrees` alone would let a `.u8` register hold `2^32`, whose word is 0, and then the overflow flags differ; immediates are in range by WF, results by `wrap_inRange`, and block arguments carry it). From the instruction's first position, the expansion's steps reach the next position with the invariant extended by the result (and flag); every operand read succeeds at width `word`, and BIR's operands stay in range (for `flag_word`). Needs: register ids injective, intermediate ids disjoint from register ids, every id below `valueCount`. Proved so far: the environment lemmas (`Agrees`, `read_operand`, `write_ok`, `agrees_set_other`, `agrees_define`) and the step lemmas for each expansion, from its first position with word-width slots: `bin_steps` (4 steps, `word (wrap t (x op y))` at `n + 3`), `binOvf_steps` (6 steps, also `enc (.bool (!t.inRange (x op y)))` at `n + 5`, for in-range operands) and `trunc_steps` (3 steps, `word (wrap to x)` at `n + 2`). With the numbering facts (`numberingOk`: intermediates are no register's id, every id is below `valueCount`), `inst_sim` carries the invariant (agreement, range, size) through any one instruction, with the result (and flag) bound, in `Inst.width ins` LCB steps (the adapter's `Inst.width`). Layer 3 so far: the adapted body's shape (`adapt_block`, `adapt_widths`, `block_insts`: instruction `i`'s expansion starts at `instPos b i`; `block_size`: the terminator follows the last one) and `body_sim`: the LCB steps of a block's instructions keep the invariant through BIR's `execInsts`. Terminators: `ret_sim` and `trap_sim` (LCB returns `enc v`, and the word `256 + s`), and `transfer_ok`: along an edge whose every phi has one arm from the predecessor (WF's `t ≠ e`), LCB reads every phi from the old environment and then writes them. `edge_sim`: along the only edge `j → t` (WF's `t ≠ e` makes a taken `condbr` arm the only one), LCB's `transfer` lands at `t`'s first position with the invariant for BIR's `enter`: each parameter's slot holds its new value, every other register keeps its slot. `runBlock_sim` composes them over BIR's `runBlock` (by fuel): an exit or a trap is matched by LCB returning its encoding, running out of fuel by at least `fuel` LCB steps (each block transition is at least one LCB step: the terminator's `transfer`). Layer 4: `initial_ok` (the entry block, no phis since WF's entry has no parameters, an empty environment of size `valueCount p`) and **`adapter_correct_run`**: for `WF p` and `adapt p = .ok f`, `run p fuel = exited c` gives `HasBehavior f #[] (.returned (word c))`, `trapped s` gives `.returned (word (256 + s))`, and running out of fuel at every fuel gives `.diverges` (`steps_prefix`). All under LCB's own `Source` semantics, with only `propext`, `Classical.choice` and `Quot.sound`. Then, closing the statement:
   - *BIR progress* (`Concrete/BIR/Progress.lean`): `run_progress`: for `WF p`, every `run p fuel` is `outOfFuel` or `Outcome.Encodable` (an exit below 256, a trap at a site of a table of at most `maxSites`), so never `stuck`; the invariant `Typed` (every register in the block's scope is bound to a value of its type, in range) is block-local, extended by each instruction as `Block.wf` extends the scope and established at entry from the arguments (registers distinct, from WF's `eraseDups` check). `behaviour_diverges_iff` (any program): `behaviour p = .diverges` iff `run p fuel = .outOfFuel` at every fuel.
   - *Uniqueness*: `hasBehavior_unique` (from LCB's `step_deterministic`): a function has at most one `Source.HasBehavior` on given arguments (two returns return the same value; a return excludes divergence).
   - *Bridge*: `adapter_correct_behaviour`: the adapted body returns the word `w` with `behaviour p = decode p.sites w` (by `decode_encode`, which keeps the site lookup and the trap kind), or diverges exactly when BIR diverges.
   - **`adapter_correct`**: `WF p → adapt p = .ok f → bodyResult f r → r.behaviour p.sites = behaviour p`, with `bodyResult` defined in `Backend/LCB.lean` as below. Axioms: `propext`, `Classical.choice`, `Quot.sound`.
   - **`emit_correct`** lifts the adapter proof to successful emission of a function and site table. Well-formed BIR may use integer widths outside the scalar adapter’s domain.
3. *Blocks*: `execInsts` against those steps; `ret` and `trap` against LCB's `returned`; `br`/`condbr` against `transfer`: the target exists, each phi has exactly one arm from this predecessor (WF's `t ≠ e`), destinations are distinct (distinct registers), and all arms are read from the OLD environment before any destination is written, which is BIR's `enter` (all arguments evaluated before binding), including loop-carried swaps; the new state is at position 0.
4. *Runs*: under `WF p` and `adapt p = .ok f`, `Source.initial f #[] = .ok s₀` (entry block exists with no phis, no parameters, an empty environment of size `valueCount p`); then `run p fuel = exited c` or `trapped s` gives `HasBehavior f #[] (.returned (word (encode o)))`. Divergence: each BIR block transition is at least one LCB `Step` (BIR fuel counts blocks, LCB counts instructions and terminators), so BIR running out of fuel at every fuel gives arbitrarily long LCB prefixes, i.e. `HasBehavior f #[] .diverges`. BIR progress (a WF program never gets stuck) is needed only to make exit, trap and divergence exhaustive.

Two refactors make layers 2–4 tractable, and both are done: `runBlock` names blocks by index (as LCB's state does), and the numbering is a closed function of position (`blockBase`, `instBase`, `regId`), which LCB's canonical-form check accepts for every example.

LCB lowering, runtime lowering, assembly and linking have distinct entries in the [trusted base](../docs/compiler/STAGE_INTERFACES.md#slice-0-trusted-base).

LCB is a pinned lake dependency (`require` with an exact rev, LCB's upstream lock recorded). Concrete builds it as a Lake dependency with Lean v4.35.0 and no Mathlib. The pinned upstream revision declares v4.34.1 for standalone builds; its sources also build under Concrete’s v4.35.0 toolchain.

**The encoded result, with one decoding runtime.** The compiled body returns an encoded result. The separately emitted launcher calls the body and performs runtime I/O.

Each backend emits `main`'s body as a function `concrete_body() -> w`, a 32-bit word, whose return value **encodes** the behaviour:
- `exited c` returns `c` (0–255);
- a trap at site `s` returns `256 + s.idx`. The runtime's site table maps the index to the trap's kind, typed `SiteId` and span.

The adapter uses the integer, comparison, branch, phi and return instructions of LCB's imported source profile.

This separates a normal return of 134 from a trap, whose encoding starts at 256.

Both launchers call `concrete_body` and decode its word using the runtime emitted by [Backend/Runtime.lean](Backend/Runtime.lean).

| Body word | Runtime action |
|---|---|
| Below 256 | Exit with that status. |
| `256 + i`, with an entry at index `i` | Attempt to write the entry's trap line and a newline to fd 2, then exit 134 even if the write returns zero or an error. |
| `256 + i`, with no entry at index `i` | Attempt to write `concrete: runtime: invalid result word` and a newline to fd 2, then call `abort()`. The Lean decoder gives `.stuck`. |

The image proposition `ImageCorrect` uses `ImagePremises.runtimeSafety` and `runtime` for runtime refinement, and `trapRenderingSafety` and `trapRendering` for the specified trap and stderr observation. Launch admission, stack adequacy, and run readiness qualify the final image claim. [Generated trusted-base table](../docs/compiler/STAGE_INTERFACES.md#slice-0-trusted-base).


## Layout (lean root, few cohesive folders)

Main.lean at the repository root implements the CLI. Concrete/Driver/Registry.lean runs the registered pipeline after Concrete/Stages.lean loads the input; it does not import the source-to-LCB theorem, which Concrete/Driver/Refines.lean connects to it (`Driver.production_eq`, `Driver.run_refines`). Concrete/PremiseCatalog.lean lists its premises, which `concrete facts` reports. Concrete/Theorem.lean states the image claim, and Concrete/Certificate.lean defines the receipt schema and its open premises. The per-build Lean certificate emitter is planned.

| Files under `Concrete/` | Purpose |
|---|---|
| `Lex.lean`, `Parse.lean`, `LL1.lean` | Lexer, table parser, and compatibility re-export of the spec's LL(1) definitions. |
| `Core.lean`, `Elab.lean`, `Admission.lean`, `Refusal.lean` | Core embedding, surface sites, preparation and admission, and diagnostics. |
| `MIR.lean`, `Memory.lean`, `SSA.lean` | Scalar lowering and validation. Memory proves `lower_correct`, `lower_admitted_correct` and `lower_unchecked_correct`. |
| `BIR.lean`, `BIR/Progress.lean`, `BIR/Evaluate.lean` | Backend IR, `binOvf_spec`, progress for well-formed BIR, and a fuel-bounded evaluator for the Slice 0 BIR subset (`Evaluate.evaluate_sound`: a successful evaluation is an execution of `Interfaces.BIR.Execution` with that observation; the conformance suite and the dual-route gate check each registered run's BIR carrier with it, whose `BIR.WF` is `Driver.carriers_bir_wf`). |
| `CFG.lean`, `Origins.lean`, `Memory/Lowering.lean`, `Memory/Placement.lean`, `Memory/Refinement.lean`, `Memory/RunLemmas.lean`, `Memory/Evaluate.lean`, `IntegratedCore.lean`, `IntegratedCore/` | CFGs, provenance, indexed Memory lowering, placement and exhaustion proofs, generic run lemmas, a fuel-bounded evaluator for the Slice 0 Memory subset (`Evaluate.evaluate_sound`: a successful evaluation is an execution of `Interfaces.Memory.Execution` with that observation; the conformance suite checks each fixture's registered Memory carrier with it), and the integrated Core bridge. |
| `Interfaces/` — `Behavior.lean`, `Carriers.lean`, `Contracts.lean`, `Pipeline.lean`, `SurfaceElaboration.lean` | Slice-indexed refinement, IR types, stage contracts, registry and structural elaboration. |
| `Backend/` | LLVM IR and printer (`LLVMIR.lean`, `LLVM.lean`), the proof that the printed bytes determine the BIR's behaviors (`LLVMDetermines.lean`, with `LLVMText.lean` and `LLVMMachine.lean`), LCB adapter, runtime and observation bridge. |
| `Driver/` | Project and reference boundaries in `Project.lean` and `Reference.lean`, and the registered pipeline the CLI runs in `Registry.lean`. |
| `Artifact/` | Canonical framing and digests in `Encoding.lean` and `Sha256.lean`. |
| `Validation/` | Nat-keyed radix tries, deterministic step budgets and lockstep list checks. |

`tests/slice0/` holds active Concrete source fixtures. Compiler gates are in `scripts/checks/compiler/` and shared helpers in `scripts/checks/lib/`.

The root inventory (`scripts/checks/root_inventory.txt`) lists each new root entry in the same change that creates it. An unlisted entry fails the check, and so does a listed entry that is missing.

## Frontend specifications

- **Lexing.** `ConcreteSpec.Surface0.Lexes` is an independent byte-level judgment. `Lex.lex_correct` proves soundness against it. Individual token classes have scanner soundness, completeness and uniqueness lemmas listed in `Concrete/Premises.lean`.
- **The grammar as data.** Every grammar the parser uses is a `CheckedGrammar` with a proof
  that `ll1` returns `true`. The check in `ConcreteSpec/Spec/LL1.lean` verifies closure of the
  computed nullable, FIRST and FOLLOW sets and disjointness of the prediction sets.
  `ll1_sound` shows that at most one production of a nonterminal is predicted for any lookahead.
  The Slice 0, Slice 1 and shared recognition projections prove the check by `decide`.
  The driver parser runs the certified 78-production `ConcreteSpec.StageGrammar.sliceParser slice0`
  paired with the frozen `Elab.surfaceProgram` decoder (`Parse.parseStream_derives`,
  `Parse.parseStream_parity`, `Parse.parseStreamWithRefusal_ne_error_none`).
  Later slices extend the shared surface grammar and must pass the same LL(1) check.
- **`Derives : List Token → Surface0.Program → Prop`** binds token payloads as well as token kinds.
- **Elaboration.** `ConcreteSpec/Spec/Surface0.lean` defines `Lexes`, `Derives` and `checkBody`. `Concrete/SourcePreparationProof.lean` proves the declarative `Elaborates` relation and execution preservation. `Slice0Source.Execution` uses the surface small-step rules. `Concrete/SourceCoreRefinement.lean` connects them to the hosted Core execution after static checking.
- **Refusals.** The driver distinguishes syntax errors, decided forms outside the supported grammar, and checker refusals. The manifest exercises each class.

## Behaviours: the fuel-free semantic interface

Scalar Core, MIR and Memory are compared on outcomes. BIR's `behaviour` distinguishes exits, traps, divergence and stuck executions. The image proposition also compares observable traces and the diagnostic bytes reported by a native process. Its launch and liveness premises are listed below.

Both CLI entry points now run the typed plans described in [the Nix build
contract](../nix/README.md#build-plan-and-runner-7d2). The Bash build helper drives
the independent fixture, sanitizer, reproducibility, mutation and dual-route checks.

## Premises and target profile

The Slice 0 trusted base is registered in [PremiseCatalog.lean](PremiseCatalog.lean)
and listed with its Lean boundaries in the [stage interfaces](../docs/compiler/STAGE_INTERFACES.md).
Run `concrete facts` to report these assumptions. LLVM builds are unproven.
The native build policy supports x86-64 Linux, AArch64 Linux and AArch64 macOS.
LCB adapter correctness uses the imported source semantics. Native image correctness
requires the named image premises; the verifier's reference registry
(`ImageTheorem.nativeReference`) registers only aarch64-linux, and a native claim on another
target has no reference to be stated over.

## The source-to-LCB theorem

On LCB profiles the registered output of the run `concrete build` makes, not the files it
writes or the executable it publishes, is the subject of `Concrete.Slice0EndToEnd.registered_refines`
([source-to-LCB theorem](Slice0EndToEnd.lean)): every successful run of either Slice 0
route of the reference registry bundle on an LCB profile gives source safety and
behavioral refinement of the source program by the emitted LCB output. The run's success is
the theorem's only hypothesis. Applying it to the run the installed `concrete` executable
performs relies on the Lean kernel, compiler and runtime premises of the trusted-base table.
`Driver.finish_lcb_ran` and `Driver.run_refines` carry it to the LCB output of the run `concrete
build` makes. The theorem stops at that output, the `LCBInput` carrier: the files the CLI writes
are the assembly `EmitLCB.assemble` produces from its body and its runtime-input bytes, and
relating that output to the native image is `Premises.Slice0LCBImage`, quantified over builds
whose handoff consumes that exact output (`Premises.RegistryLCBHandoffs`) under the LCB-path
premises at it (`Premises.RegistryLCBPremises`) and proved under them
(`Slice0EndToEnd.registered_lcb_image`).

On LLVM profiles `Slice0EndToEnd.registered_refines_llvm` is the counterpart, under one more
hypothesis, the LLVM printer premise at the bundle's emitter: the source program is safe, and
every behavior the opaque `llvmBehaviors` gives the exact component and launcher bytes
(`LLVMInput.packageBytes`) is a source behavior. `Driver.run_refines_llvm` and
`Driver.bytes_refines_llvm` restate it for the driver's run. The native image is a separate step,
`Slice0EndToEnd.registered_llvm_image`, also under the premises `Premises.RegistryLLVMPremises`
states at the module pair; slice 0 does not independently check the LLVM image a build produces
([2026-12-16](../docs/decisions.md#decided-2026-12-16-llvm-images-slice1)). `concrete facts` reports
this boundary and every open premise.

[`Concrete/Theorem.lean`](Theorem.lean) keeps the native vocabulary these statements use: tool
pins and resolution (`Profile`, `ToolInvocation`, `NativeTools`), the registry's type
(`NativeReferenceRegistry`), the
native semantic models (`NativeModels`), launch and run readiness, the residual image
premises (`ImagePremises`) and the image-correctness shape (`ImageCorrect`). The composed
image theorem stated over the removed scalar run (`compile_correct` and the
`CompileCorrectUnderReference` obligations) was removed with that run in R-0743 step 7c.
The registry itself, `nativeReference`, is in
[`NativeImage/Reference.lean`](NativeImage/Reference.lean), outside the executable's imports:
R-0754 registers aarch64-linux, R-0505 the other targets.

[`Concrete/Contracts.lean`](Contracts.lean) derives reachable prefixes, terminal and stuck
states, and infinite runs from initialized transition systems. The lowering simulations
use those same transitions and account for steps that make no source progress. Maximal
refinement compares divergent traces as well as terminal observations. The path-indexed Core
model uses the spec evaluator. The BIR evaluator and imported LCB steps are interpreted in
[`Backend/Observation.lean`](Backend/Observation.lean), which contains the result-word
projection. Process observations include exit status, trap kind, diagnostic site and exact
stderr bytes. The separate origin relation binds the table entries to source byte ranges.

The BIR slot limit applies before emission. Final-image stack adequacy and launch admission
govern finite-prefix safety. Maximal behavior also needs OS liveness and progress through
short stderr writes and exit. The verifier selects the decoder, decoded-machine semantics and
raw-byte process semantics from its native target registry. R-0754 registers aarch64-linux
(`NativeImage/Arm64Process.lean`); LP0 / R-0505 owns the other targets.

[`Concrete/Certificate.lean`](Certificate.lean) defines the receipt schema: pre-link
certificates, optional executable notes, external receipts and refusal certificates, with a
single acyclic evidence graph that identifies dependencies for revocation. The validation
propositions indexed by the removed scalar run were removed with it. What does not depend on
that run is stated at the registered evidence boundary, with controls
([`ConcreteChecks/Certificate/`](../ConcreteChecks/Certificate), which check the producer's
records: every certificate and receipt there is `Evidence.Produce`'s on a test build, or that
record with one field changed, and no control takes a digest equation from its caller):
`PreLinkToolsMatch` binds the certificate's tool pins to the replay resolver and to the
handoff from the exact registered LCB output (`Premises.RegistryLCBHandoffs`);
`NoteMatches` binds a note to the build's linked image; `ReceiptGraphChecks` validates
the receipt's evidence graph, including the exact final-image dependencies;
`ReceiptEnvelope` checks the schema version, executable and pre-link certificate digests,
replay commands and execution trust against the replay context; `PreLinkEnvelope` checks the
certificate's schema version, build identity, lowering path and LCB input digests (including
the trap table's) against the input, the context, the registered output and its build;
`RegistryLLVMPreLinkChecks` checks an LLVM certificate's envelope, the digests of the exact
module bytes of the registered LLVM output and of the build's two objects, its tool pins and
link inputs; `RegistryReceiptChecks`
composes these for LCB builds of the registered run. Both take the instance and codec the
certificate's recorded claim (key, statement, format and evidence version) and profile select from
the claim registration through the selection `concrete build` shares (`Driver.selectClaim`,
`SelectedReceiptChecks`, `SelectedLLVMPreLinkChecks`): the instance is the registration's for the
key (`Driver.selectClaim_ok`; the CLI's registration is `Driver.cliClaims`). Both
bind the BIR carrier and output to that instance's run at the profile the certificate records
(`InstanceRunAt`), and the BIR and trap-table digests are of that run's carriers. What that binds differs by profile field: the
recorded target selects the run's emitter, so a certificate whose target disagrees with the run
is refused; the SSA work limit is bound exactly to the replayed project's (`ProjectMatches`); the
BIR slot bound is a lower bound the run enforces, so a recorded bound below the program's frame is
refused (the run refuses there), while any recorded bound the frame fits passes with the same run;
and the image stack bound is not read by the run, but is bound exactly to the replayed project's
(`ProjectMatches`: the manifest's `[policy] max-stack-bytes`, or the 8 MiB default
`Driver.productionImageStackBytes`), so a certificate recording any other image stack bound is
refused. `concrete build` enforces it on the linked image (`Driver.imageStackRefusal`), and an image
claim's demand is within it;
`RegistryRefusalChecks` validates a
refusal certificate by replaying the refusal at its recorded stage and profile through the
registered driver (`RegistryRefusalAt`: the source stage, `Driver.sourceStage`, with the source
limits before the source phase; the stage of the target phase, `Driver.stagedAfterAdmission`, at
exactly the recorded profile; or the stack policy on the recorded image), which is `concrete build`'s
refusal whenever that build selects the stage (`RegistryRefusalAt.build`, `.of_build`); and `DriverAttestedReplay`
requires the published bytes to preserve the linked image's decoding, admission, readiness
and behavior. Still open (ISS-0157): the frontend, BIR and backend correspondence evidence
over registered values and the LLVM route's handoff. The image-validated binding replays its
claim over the source program the registered frontend reads, through the reference registry
(`Certificate.ImageBindingReplays`, the conjunct `Certificate.ValidatedReceiptChecks` adds to
`RegistryReceiptChecks`; the base receipt checks alone do not establish it), and only at a Slice 0
selection, the semantics the claim is stated against (`ValidatedReceiptChecks.imageValidated_slice0`).
Checked final-image claims (`ImageClaim`) prove correctness directly for the executable, without
the intermediate backend contracts; on aarch64-linux a claim also proves the image premises
relating the process to the decoded machine (`ImagePremises.decoder`, `decodedExecution`,
`decodedLiveness`; `NativeImage.Arm64Claim.decodedPremises`). A proved-stack claim's replay
establishes `ImageTheorem.ImageStackAdequate`, the catalog's image-stack proposition: the exact
executable's stack demand (determined from its bytes by the target's checker,
`ImageTheorem.TargetReference.stackDemand`) is within the profile's stack bound and every
admitted launch provides it. Readiness (`LaunchReady`) asks each launch for that demand, not for
the profile's bound. Which catalog premises each kind of image-validated receipt keeps open
(`ImageClaim.openPremises`) is printed in the image-validated receipt column of the
trusted-base table in `docs/compiler/STAGE_INTERFACES.md` and, as the `[image receipt: …]`
suffix of a premise's line, in `concrete facts`; the trusted-base gate computes each of these
lines. The runtime receipt (`runtime-premises.txt`, `Premises.runtimeReceipt`) lists only the
residual environment premises (`Premises.runtimePremises`), each on such a line. `ImagePremises.loader` is the
modeled refinement from the `linked` view to the `loaded` view; the checked claim proves
correctness over the reference's `platform.process` instead. Registering a
`TargetReference` supplies neither that refinement nor a correspondence between
`platform.process` and real OS execution. Only aarch64-linux registers one, so only an
aarch64-linux LCB build has an image-validated receipt, beside its driver-attested `lcb.receipt`. The fidelity
of `platform.process` to real execution is a catalog premise of its own, stated at
`ImageTheorem.TargetReference.process`. Canonical framing and hashing have implementations. Certificate emission and
bounded offline replay remain roadmap work (R-0552).

The structural SSA validator checks operands, fresh definitions, ordered continuation
arguments, the complete trap-site entry, and the return. `SSA.lower_wf` establishes BIR
well-formedness, and `SSA.lower_correct` relates the recorded Memory and BIR programs. Forward edges give the validator's block-count fuel bound.

### Supporting theorems

- `BIR.binOvf_spec` gives the wrapped result and the exact out-of-range flag when the operands resolve to the two integer arguments.
- `LCB.Proof.adapter_correct` and `emit_correct` apply to accepted well-formed BIR against LCB's imported `Source.Function` semantics.
- `ConcreteChecks.StageInterfaces.DriverRefusals` checks in the kernel, with no hypotheses, the refusals and acceptances of fixed sources on the pipeline `concrete build` runs (`Driver.run` on `Driver.production`). [Driver controls](../ConcreteChecks/StageInterfaces/DriverRefusals.lean).

## Per-compilation certificate emission (proposed)

**Proposed certificate emission under R-0552.** The sketch would emit a Lean module per compilation and have the kernel check it. It names the scalar pipeline that preceded the registry cutover (`Stages.compile`, removed in R-0743 step 7c); a certificate for the shipped build binds the registered run (`Driver.run`) instead:

```lean
def srcBytes : ByteArray := ...      -- the exact input
def expected : Stages.Output := ...  -- the exact tokens, AST, Core, evidence, MIR, Memory and BIR
-- one entry per edge, each checked by `decide` on that ONE stage function:
theorem e_lex   : Lex.lex srcBytes = .ok expected.toks := by decide
theorem e_parse : Parse.parse input.eof expected.toks = .ok expected.ast := by decide
-- … e_elab, e_admit, e_lower, e_memory, e_ssa
theorem cert_compile : Stages.compile input = .ok expected :=
  Stages.compile_of_edges input … e_lex e_parse e_elab e_admit e_lower e_memory e_ssa
-- An LCB artifact requires successful shared compilation and successful LCB preparation.
-- Compose the adapter and LCB profile checks to certify preparation.
theorem cert_lcb : Stages.prepareLCB expected.bir = .ok expectedLCB :=
  Stages.prepareLCB_of_edges expected.bir expectedLCB e_adapter e_profile
theorem cert_lexes : Surface0.Lexes srcBytes expected.toks := Lex.lex_correct e_lex
theorem cert_parse_elab : Surface0.derivesB expected.toks expected.ast &&
    Surface0.elabB expected.ast expected.p = true := by decide
```

The certificate keeps `e_lex` to establish the exact lexer output and derives `cert_lexes` from the universal theorem. The certificate design uses Boolean checkers with soundness lemmas for `Derives` and `Elab`. Together with `cert_lexes`, their judgments give `Denotes src p` for this compilation, so `compile_correct_cert` needs only `NativePremises`.

A **refusal certificate** proves the relevant stage returned `.error r` for each refused example.

**What is proved and what is attested:**
- The kernel would prove that the exact source maps to the registered output and check the requested backend inputs.
- The driver would compare the ordered LLVM link inputs (`component.ll`, `launcher.ll`) with their expected renderings, or hand LCB the checked value, and record the toolchain store paths and image digest.
- The association between the source, the text, the toolchain and the image, and therefore `Built`, is **attested** by the driver plus the nix store, and listed in the trust inventory. A digest is identity, not correspondence.

**Budget, and the per-pass design.** The time and size of each certificate are measured and gated. The LL(1) table is a precomputed constant.

The certificate format is a **list of per-edge entries**, composed by the proved `compile_of_edges` (above). In slice 0, each edge is still checked by `decide` running that stage in the kernel, so in total the kernel does run the whole compiler. That is accepted for **slice 0 only**. Later, each edge carries a witness that is small and linear in program size: a name-binding map, an ANF map, an SSA dominance witness, or a register assignment. A proved validator checks the witness, and the universal pass theorem composes with it. From then on, the kernel never re-runs the whole compiler (R-0552/R-0521).

### Checker-first validation kit

[The checker-first decision](../docs/decisions.md#decided-2026-12-02-checker-first) governs the
structural pass conversion. `Validation/Trie.lean` provides persistent Nat-keyed tables and
proves lookup after insertion and agreement with first-binding-wins association lists.
`Checker.run` returns a verdict and the attempted step count. A step suspends the work until
fuel is available. Success and rule rejection report the exact steps performed. Exhaustion reports
`budget + 1`, counting the first unpermitted step without evaluating it. This gives resource
refusals a measured count strictly above the limit. The public run lemmas cover step counts under
larger budgets, replay at the exact cost of a finished run, and sequencing with the remaining
budget. Pass authors put each unit of validation work inside a step. `foldList` and `foldPairs`
thread state through metered element checks and spend one step per constructor inspection,
including the final inspection. `forPairs` is the stateless
specialization. Its soundness theorem gives equal-length coverage and the element relation at
every position.

Run the [kernel benchmark](../scripts/proofs/validation-kernel-bench.sh) with
`nix develop --command bash scripts/proofs/validation-kernel-bench.sh 64`.
Each variant checks the same dense keys in order and spends exactly two steps per row plus one
for the end of the lists. The direct computation is a linear control. The timings are medians
of five wall-time measurements of kernel admission of an `Eq.refl true` proof. The measurements
exclude Lean startup and construction and declaration of the closed input data. The
`trie_insert_lookup_ns` variant starts with an empty trie and times insertion followed by lookup
of each inserted binding inside the kernel. The `trie_ns` variant times lookup on a prebuilt trie.

The lookup-only baseline used one Lean worker on x86-64 Linux (Ryzen 9 9950X3D, Lean 4.35.0).
Times below are in milliseconds.

| Keys | Direct control | Binary trie | List scan | Array index |
| ---: | ---: | ---: | ---: | ---: |
| 64 | 8.534 | 14.136 | 67.024 | 73.105 |
| 128 | 17.175 | 35.447 | 306.274 | 301.378 |
| 256 | 41.594 | 81.975 | 1398.733 | 1298.031 |
| 512 | 81.694 | 180.158 | 5913.325 | 5459.343 |
| 8× / 1× | 9.57× | 12.74× | 88.23× | 74.68× |

Use `nix develop --command bash scripts/proofs/validation-kernel-bench.sh 1024 trie` to
measure both trie variants and the direct control at larger sizes.

| Keys | Direct control | Binary trie |
| ---: | ---: | ---: |
| 1024 | 227.293 | 571.141 |
| 2048 | 491.865 | 1284.437 |
| 4096 | 975.798 | 2624.007 |
| 8192 | 2071.174 | 5675.697 |
| 8× / 1× | 9.11× | 9.94× |

The dense trie sweep meets the 10.5× comparison at this scale. The Memory→SSA checker will
have its own workload and replay measurements.

## Stage registry (historical scalar design)

**Historical scalar registry design.** The indexed registry and its conditional composition theorem are in `Concrete/Interfaces/Pipeline.lean`. The scalar `Stages.compile` composes its stage functions directly. The indexed contracts and their composition are audited by `scripts/checks/compiler/stage_end_to_end_audit.lean`. The following snippet and gate describe the earlier proposal.

```lean
/-- The contracts are fixed per stage in ONE table and stated about the stage function itself. -/
def lowerContract (f : Core.Program × Tokens → Except Refusal MIR.Program) : Prop :=
  ∀ p t m, WellScoped p → TokensValid p t → f (p, t) = .ok m →
    m.WF ∧ MIR.behaviour m = Core.behaviour p
-- … one per stage: lex, parse, elab, admit (check + tokens), lower, memory, ssa,
--   and the two backend emits

inductive Evidence (C : Prop) where
  | proof (h : C)
  | native {ι} (B : ι → Backend) (C' : ι → Prop) (hC : C = ∀ i, C' i)
      (h : ∀ i N T, NativePremises (B i) N T → C' i)  -- the stage's OWN backend family

structure Stage (A B : Type) (Contract : (A → Except Refusal B) → Prop) where
  run : A → Except Refusal B
  evidence : Evidence (Contract run)
```

The contract is an index, not a field, and it is applied to `run`. So `Contract := True` is impossible unless the golden table says so, and an unrelated theorem doesn't typecheck. The digest gate checks the contract table's definitions. The backend emits are stages too. Each has `native` evidence for its own backend family, as the golden table fixes. For the adapter it is `ι := Unit`, `B _ := lcb`. For the printer it is `ι := (String → BodyResult → Prop)`, `B M := llvm M`, so the contract is `∀ M, …`, with `M` in scope. `emit_correct` turns LCB's evidence into `proof`. The glue between stages is stated as theorems:
- `pre₀`: any bytes are an admissible input;
- `postᵢ → preᵢ₊₁`;
- `compile_spec`.

The gate:
- enumerates the constants `compile` calls, independently, from its elaborated term;
- requires each one to be a registered stage, and each stage to be called;
- compares the premise fields with a golden list;
- compares the digests of the definitions those premises mention (`Behaviour`, the `behaviour` functions, `WF`, `frameSlots`, `TargetProfile`, `Native`) with a golden file.

Changing what a premise means therefore fails CI, just like adding one: holes only shrink.

## Facts query (planned)

**Proposed facts query under R-0575.** The following table specifies intended report contents. The public driver supports build, help and the Slice 0 trusted-base query `concrete facts`. `Concrete/Driver/Project.lean` has an initial `mirFacts` helper.

**One derivation.** `derive : Accepted → FnId → Report` runs over the whole lowered bundle, so BIR slot counts are visible to it. Here `Accepted := { out // ∃ T src, compile T src = .ok out }`: facts are derived only for compiler-accepted outputs, never for arbitrary data. Each fact is a typed judgment `Fact.Holds`. `derive_sound` covers **every** status:
- `established` → `Holds`;
- `conditional(as)` → `Premises`-fields `as` imply `Holds`;
- `refuted(w)` → `w` is a checked counter-witness;
- `notEstablished(blocker, site)` → the site exists and `blocker` names a missing evidence kind;
- `notApplicable` → the fact's subject is absent;
- coverage counts → examined sites = enumerated sites.

Human output, JSON and future policies all render the same `Report`.

**The scope is explicit.** Each fact is a **source/Core fact** or an **artifact fact**. Artifact facts are about the executable, which includes the C runtime, startup and the linker. They are never unconditional in slice 0: at best they are `conditional` on the native premises, and otherwise `notEstablished`.

| Fact (scope) | Intended Slice 0 report |
|---|---|
| Authority: capabilities and grants (source) | `established`: requires no capabilities. This is about authority only, and never printed as "touches nothing". |
| Allocation (source) | `established`: none. |
| Allocation (artifact) | `notEstablished`: crt/startup are not modeled. |
| Memory reads/writes (source) | `established`: own locals only. |
| Implicit trap sites (source) | One per `+`, with a typed `SiteId` and a span. Each is `established` as "cannot trap", with the operator span, binder and known value, linked to the program’s admission evidence. |
| Trapping (artifact, behavioural) | `conditional` on the backend premises: no run traps. |
| Trap code present (artifact, structural) | `notEstablished`: no artifact inspection yet. Behavioural premises allow unreachable trap code in an observationally equivalent image. |
| `Result` errors, abort, allocation failure, foreign failure | `notApplicable`. |
| Trusted / FFI / opaque (source) | `established`: none. |
| Trusted / FFI / opaque (artifact) | `notEstablished`: no link-map or symbol-inventory evidence yet. Behavioural premises can't establish this, because an observationally equal image may still contain foreign code. |
| Termination (source) | `established` (`slice0_exits`). |
| Termination (artifact) | Conditional on the selected backend's image and environment premises in the [generated trusted-base table](../docs/compiler/STAGE_INTERFACES.md#slice-0-trusted-base). |
| Recursion depth bound | `established`: 0, since there are no calls. |
| May block | `established`: no. |
| BIR frame slots (IR) | `established`: *n*. Reported as slots, never as bytes. |
| Stack bytes (artifact) | `conditional` on the premises `concrete facts` lists, for an aarch64-linux image the final-image checker accepts; otherwise `notEstablished`. Published per image as `<backend>.stack-fact`. |
| Bounded (derived: terminates ∧ stack bound ∧ no blocking) | `notEstablished`: not composed from its parts. |

**Identity and replay.** Every report carries:
- typed function and site identities;
- the schema version `concrete-facts/0` and the semantics version;
- the digests of the compiler, spec, target, backend (LLVM or LCB, with the pinned LCB rev) and artifact. Artifact facts are per backend artifact, and their premise identities are per backend;
- the replay command.

R-0575 extends the facts command with per-file and per-function reports.

## Gates

1. **Compiler build:** `lake build Concrete`, with warnings as errors and `autoImplicit` off.
2. **Axioms and trust.** The indexed LLVM boundary includes the opaque `llvmBehaviors` in `Concrete/Interfaces/Pipeline.lean`.
   The trust ban (`scripts/proofs/trust_ban.sh`) checks both `ConcreteSpec` and `Concrete`:
   sources, every constant, import-closure coverage and examples retained as named declarations.
   The compiler import allow-list enumerates existing modules under `ConcreteSpec`, `Concrete`, `Lean` and the pinned `LeanCompilerBackend`. It also permits the single pinned module `Std.Data.HashMap.Lemmas`, used by SSA. [Import check](../scripts/proofs/lean_lex.py).
   The trusted-base golden (gate 9) also fixes each headline theorem's axioms (a `sorryAx` fails it).
   R-0553 owns the compiler totality audit. R-0702 owns external re-checking of the spec and compiler proof closures, in coordination with R-0553. [The external re-check](../scripts/proofs/external.sh) exports every theorem of `ConcreteSpec`, `ConcreteSpecEvidence` and `Concrete` with its transitive declaration dependencies, compares the declarations with Lean's environment, and checks both exports with con-leche in verified mode and nanoda; it runs nightly and for every release (`.github/workflows/kernel-audit.yml`), not on a landing.
3. **Premise registry and stage coverage.** The trusted-base gate checks the premise table. The indexed pipeline has a separate stage and end-to-end contract audit.
4. **Conformance, both backends:** each `bir:` row in `tests/manifest.tsv` runs through:
   - the Lean `run`;
   - the LLVM-native executable;
   - the LCB-native executable.

   All three must give the same observation, and each must match the row's `expect`. The conformance manifest includes hand-written BIR programs, Concrete source files and CLI cases.

   The [LLVM rendering fixtures](../scripts/checks/compiler/llvm_rendering.lean) compare
   full modules byte for byte against the [golden](../tests/golden/slice0_llvm.txt).
   The corpus includes every signed and unsigned integer tag, 64-bit narrowing
   with high bits set, raw BIR width boundaries and runtime byte escapes.
   The trusted-base audit records the theorem that LLVM's width mapping agrees
   with Core for every integer tag. The well-formed width fixture also runs
   natively and its observation must match the Lean BIR oracle.
   The mutation controls rebuild the modified printer and check the same golden.
   Native controls must disagree with the Lean BIR oracle on the changed exit
   value and on the exact trap line when the runtime routes to the wrong site.
   To compare the generated LLVM with the golden, run these commands inside `nix develop`.

   ```sh
   lake build Concrete
   llvm_fixture=$(mktemp)
   lake env lean --run scripts/checks/compiler/llvm_rendering.lean > "$llvm_fixture"
   diff -u tests/golden/slice0_llvm.txt "$llvm_fixture"
   ```

   An intended printer change needs a reviewed golden update.

   **Native observations.** The gate compares each run with its fixture's expected status and exact stderr bytes, and requires empty stdout. Three cases exercise shell status 134. [Manifest](../tests/manifest.tsv) · [Invalid-word control](../scripts/checks/compiler/slice0_bir.lean).

   | Case | Expected stderr | Meaning |
   |---|---|---|
   | Hand-written `bir:return134` | Empty | Normal exit 134 |
   | Trap fixture | The expected site's exact trap line plus one newline | Language trap |
   | Control returning word 257 with a one-entry table | `concrete: runtime: invalid result word` plus one newline | Runtime abort on an invalid word |

   A different byte sequence fails the fixture comparison. The comparator self-tests use forged status, stderr and stdout files for a status-134 trap. They exercise an exact match, newline, status and stdout mismatches, an unexpected timeout, runner failure and an unsupported profile. [Comparator and controls](../scripts/checks/compiler/tests.sh).

   Slice 0 has no grants and cannot produce a startup refusal. The native manifest has no normal exit-125 fixture, and the comparator has no startup-refusal control. The Slice 1 Lean reference-driver check exercises refusal before evaluation and checks status 125 for a missing or mismatched grant. [Reference check](../scripts/checks/compiler/slice1_driver.lean).

   The `llvm exit STATUS lcb resource RESOURCE BOUND MEASURED` row runs the public build command in each backend mode and checks the native LLVM exit and the LCB resource diagnostic. The CLI
   diagnostic rows check the diagnostic and exit status for an invalid backend, a non-canonical
   source path, an unknown native target, a failed native policy load, and a failed build-input write.

   The compiler CLI exits 0 for a successful build or help, 1 for a source refusal
   (`SYNTAX`, `SLICE-0`, `CORE-CHECK`, or a `MANIFEST-*` refusal), 2 for an incomplete build
   (including lexer `RESOURCE` limits), 3 for `USAGE`, and 4 for `INTERNAL`.
   Native build failures use `incomplete (reason)`. This includes
   operational failures (`TOOL-FAILURE`) such as an unavailable native tool, a failed link,
   or a failed CLI output write. If stderr cannot carry a diagnostic, the CLI still exits 2.
   Compiler invariant failures use `INTERNAL`.

   The current gate checks manifest observations and refusal controls. A `pending-refusal` row checks the exit status and refusal class. A structured `refuse` row also checks the rule and source origins. Source trap fixtures must refuse admission before the conformance route exercises the residual check through both native backends.
5. **Source differential.** Seeded source fuzzing is planned.
6. **Unchecked differential.** The conformance gate compares the manifest trap observations, including stderr, with both backends on x86-64 Linux and AArch64 macOS.
7. **Certificates.** General acceptance and refusal certificate emission is a roadmap obligation.
8. **Reproducibility.** CI compares the emitted fixture artifacts from independent builds and compares the manifests from two Linux runners. See [Reproducible builds](#reproducible-builds-owner-2026-11-07).
9. **Trusted base.** The gate checks registry stage coverage, the stage-interface table, and `Premises.report` with the theorem axiom closure and toolchain pins against `tests/golden/slice0_trusted_base.txt`.
10. **Sanitizers** (owner, 2026-11-07; UBSan dropped by the owner, 2026-11-08; implemented in `scripts/checks/compiler/slice0_artifacts.sh`): each paired executable fixture also runs built with LLVM ASan in CI, and must give the same observation with no sanitizer report. ASan instruments only functions marked `sanitize_address`, which clang's C front end adds and the printed IR lacks, so the sanitizer build adds it to every definition (the native helper's sanitizer mode); a control body with an out-of-bounds load must be reported. There is no UBSan leg: UBSan's checks are inserted by clang's C front end, so on LLVM IR input it checks nothing. No C is compiled in slice 0. The LLVM printer premise constrains only the opaque `llvmBehaviors` predicate on the output's package bytes: for a safe BIR program it excludes `.wrong` and matches each termination and divergence, with its trace, to a BIR execution. It defines no LLVM IR semantics, poison or `unreachable`; module well-formedness and the link from `llvmBehaviors` to a native LLVM model are the separate, uninstantiated LLVM module well-formedness and semantics premises.
11. **Binary size** (owner, 2026-11-07; implemented, same script): the size of each paired fixture's executable (bytes and text size, pinned `llvm-size`), per backend and target, is recorded per run in `sizes.tsv`, uploaded with the job. Report-only: it never fails a run. **Compile time** (owner, 2026-11-08; same script, report-only): each example's emit step (the Lean emitter, Lean start-up included) and native step (clang and LCB's command line) in wall-clock milliseconds, next to its budget (the step's time bound), in `compile_times.tsv`.
12. **Stack bound** (owner, 2026-11-07; implemented in the same script and `lib/stack_bound.py`; the `aarch64-macos` run check with LLDB, 2026-11-08): a stack bound for the analyzed Concrete code in each paired fixture's linked executables, checked against a run on the two CI targets. The analysis follows every path of the Concrete-owned code, instruction by instruction from an explicit set of modelled instructions, (`main`, `concrete_rt_write_all`, `concrete_body`) over the disassembly's control-flow graph, tracking the stack and frame pointers' depth below `main`'s entry and every byte addressed relative to them (so the red zone), refusing an access deeper than the target's red zone below the stack pointer (128 bytes on x86-64 System V and on Apple arm64, none under AAPCS64 on Linux: deeper bytes may be overwritten by a signal handler), and fails closed on anything it does not model (an instruction outside the set, another stack-pointer write, frame- or link-register writeback, an indirect branch or call, a stack pointer copied out, an indexed stack address, a stack read of bytes the function has not itself written on every path since its last call (so no stale saved frame pointer is ever loaded), a saved slot read other than by the modelled restore, two depths meeting, recursion, a call to a function neither owned nor a PLT/stub). The external calls (`write`, `_exit`, `abort`) are listed with the depth at their entry; their own use, and that `_exit` and `abort` do not return, are the libc premise. On x86-64 Linux the run check single-steps the owned code under the pinned gdb and requires the measured depth to be within the bound, for a complete run only (stopped first at `main`, back at each external call's return address, no signal, the expected exit status). The measured depth is the lowest of the stack pointer and every stack byte a stepped instruction addresses (`lib/stack_access.py` evaluates each memory operand), so a red-zone access is counted, and one deeper than the red zone is an error. A control links a `main` that stores at the red zone's edge without moving the stack pointer and requires bound 128 and measured 128 (on AArch64 it first allocates and frees a 144-byte frame with a pre-indexed store, judged against the new stack pointer, so 144); with a 120-byte red zone the same run gives no measurement. On Mach-O each stub entry's imported symbol comes from the indirect symbol table (the Mach-O indirect-symbol view of `llvm-objdump`), since the disassembly names only the `__stubs` section. On `aarch64-macos` the run check is the same, under Apple's LLDB (`/usr/bin/lldb`, `lib/stack_measure_lldb.py`; an external call's return address is the link register); LLDB is not pinned (Apple's signed debugserver is the only one allowed to attach), so its version is printed in the gate log. `stack.tsv` records bound, measurement and externals.

Facts-schema goldens are a roadmap obligation.

**Negative controls in the original gate design** (planned coverage includes):
- a deleted pass theorem;
- an unrelated theorem substituted as a stage's evidence;
- a silently omitted stage;
- an extra or strengthened premise;
- a changed premise-definition digest;
- a certificate for the wrong source, BIR, `.ll` or LCB-IR;
- a swapped executable or toolchain;
- a reject-all compiler;
- a printer that drops the overflow check (gate 6);
- an adapter that drops the overflow check (gate 6, LCB leg);
- an LCB output whose exit status disagrees with LLVM's (gate 4);
- a grammar edit that creates an LL(1) conflict;
- a lexer that splits a token;
- a facts derivation that reports a false status;
- `partial` added to a stage.

Heavy runs (native builds, differentials, certificates) run on concrete-ci-2 or GitHub runners, never as full local runs.

## Owner decisions (2026-11-06)

1. The November 6 CLI design included build and a planned per-function facts query.
2. A decided form outside Slice 0 (`0x2a`, `let mut`, `if`) gets an unsupported-form refusal. Uppercase `0x2A` gives a lexical `SYNTAX` error.
3. Leading-zero literals such as `007` are refused: one form per number. This is recorded in `ConcreteSpec/Spec/Surface0.lean`.
4. The trap site that the executable reports is a named catalog premise now, the trap-site premise, until a proof replaces it.
5. Both backends are in slice 0. The default build requests both. A build checks the LCB profile
   only when it requests LCB (decided-2026-11-23-slice0-and-roadmap-answers, answer 6).
6. The [November 21 decision](../docs/decisions.md#decided-2026-11-21-secrets-after-1-0) defers the November 6 information-flow and constant-time design, including its proposed slice 0 security fact fields, until after 1.0.
7. OS sandboxing of the launcher is out of scope for the compiler.

8. The trap line is `concrete: trap: <kind> at <path>:<line>:<col> (site <id>)`: the path relative to the project root with forward slashes, line and column 1-based (owner, 2026-11-06). The compiler implements it in `Backend/Runtime.lean` (`trapLine`), from the site table's `Loc`; the trap-site premise covers the executable writing it.
9. STMT-14 refuses the first statement after an unconditional return. The parser preserves the
   statement list and spans. The surface body check runs in elaboration before conversion to Core
   and gives `CORE-CHECK` with the span from the statement keyword through its semicolon.
   Legacy builtin names whose spelling has yet to be decided, such as `alloc_array`,
   `free_array`, `vec_pop` and `string_length`, remain ordinary identifiers
   (decided-2026-11-23-slice0-and-roadmap-answers, answers 1a and 2a).
   `byte_at` remains reserved under [Q4.6](../docs/decisions.md#decided-2026-11-05-core) and the [November 24 clarification](../docs/decisions.md#decided-2026-11-24-builtin-names).
10. The rule identity design pairs each Lean rule name with a revision. Its use throughout report headers and the proposed facts query is a follow-up.

## Follow-ups (recorded after the final review round, round 8)

These follow-ups record the earlier design. The roadmap governs staging.

- **Premises to prove:**
  - a proof of the decoding entry against a libc model (the runtime premise).
- Production LCB toolchain correctness remains conditional on the premises for the native or compatibility path selected by the host.
- **Encoded result.** It works while LCB's verified profile has no calls, memory or traps. When it gains them, revisit the encoding: an external trap call, or a multi-function encoding.
- **SSA:** extend the slot-to-register relation and edge witnesses to joins, back edges, and
  call/return states as those constructs arrive. The slice-0 proof uses forward edges to bound
  termination. Later proofs will need to account for potentially unbounded execution.
- **Certificates:** move from per-edge `decide` to per-edge witnesses checked by proved validators (R-0552/R-0521), with con-leche/nanoda replay.
- **Artifact facts:**
  - a link-map and symbol inventory, for trusted/FFI/opaque code;
  - structural trap-code inspection;
  - stack bytes from the final artifact plus the launcher's reservation (R-0505 final-image checks);
  - final-image validation against LCB's ISA model.
- **Trusted base:** a minimal direct-syscall launcher written in Concrete and compiled through the verified path. It does no OS sandboxing (out of scope).
- **Mono:** when it lands, admission re-runs after it (Q6.3), and the tokens are re-validated for each instance.
- **Integrated Core:** when A2i/R-0571 lands, point `Concrete/Core.lean` at it (or delete it and import the spec directly).
- **The spec's pre-decision admission rule** (`knownViolates`-only refusal, `RangeOk`, R-0574). It does not bite slice 0, where every value is known. It must be closed before the language grows unknown values.
- **Generated views:** the stage, premise and fact tables here become views of the Lean registries, gated against drift.
- **Slice order after Slice 0.** The current slice sequence is the [Vertical slices table in ROADMAP.md](../ROADMAP.md#vertical-slices).
- **BIR well-formedness** makes dominance hold by construction: values cross blocks only as block arguments, every operand is defined earlier in its own block, and every non-entry block has a predecessor. That a well-formed program never reads an undefined register is proved (`run_progress`, `Concrete/BIR/Progress.lean`).

## What LCB must provide

LCB is our own project. The items below track work for LCB. Concrete pins LCB at
`add88486a8582c48ee64f6e4a5814da4b6bc72d6`. LCB's scaling gate covers numbered
validation and the x86-64 Linux and AArch64 macOS emitters. Separate compatibility
emitter cases scale the block count, phi count, and phi fan-in. The gate also
counts byte comparisons for long names that differ at the first byte as suffix
length and lookup count vary independently. LCB's `compiler-build.json` records
build identity `07e88fd21b416369e3d52bb841cc38943deab16738eac0d7e6770ef74c54249c`.
Each LCB definition's equation lemmas are realized in its defining module, so no
importer, in LCB or in Concrete, exports its own realization (ISS-0085).
The pin also adds typed high-multiply proofs and an execution-closure audit. The audit rejects
reachable partial definitions and unaudited externs, requires equality proofs
using only standard axioms for reachable `csimp` substitutions, checks
that the shipped executables import only `Init`, `Std`, and backend modules,
and compares the stock Lean build's generated C and Lean module artifacts byte
for byte with the audit build. Wire packets use header v2 with semantics
`ssa-int-v2` / `a64-leaf-v2`. LCB refuses packets with the old header or
semantics identifiers. `CodeInput.version` stays 1.

**LCB follow-ups for the trusted base:**
1. A public entry `compileSource : Target → Symbol → Source.Function → Except Error Artifact`. Today the compiler builds LCB's `FunctionJob` itself (`Concrete/Backend/LCB.lean`, `assemble`).
2. The verified first path for `x86_64-linux`. It exists only for `aarch64-apple-darwin` leaf functions; x86-64 goes through the compatibility backend, a larger unverified base.
3. Larger resource limits on the first path: 64 blocks, 488 values and 480 definitions per function (`Verified/Canonical.lean`). Slice programs can exceed them. `BACKEND-LIMIT` reports
   `incomplete (LCB backend: RESOURCE: MEASURED exceeds limit LIMIT)` and exits 2. LLVM is
   available independently through `--backend llvm`. Unsupported adapter widths use
   `BACKEND-PROFILE` and also exit 2.
4. Object emission (LCB V04), so assembly text and the system assembler leave the path.

**Slice 2 prerequisites provided by LCB's first path (Apple AArch64).** LCB's verified profile now has `word` (32-bit) and `long` (64-bit) values, `add sub mul and or xor`, the shifts `shiftLeft logicalRight arithmeticRight` (count modulo the width), `mulHighUnsigned mulHighSigned` (accepted only at `long`), division and remainder (`unsignedDiv unsignedRem signedDiv signedRem`; a zero divisor or signed minimum by −1 is stuck, so the adapter must branch to a trap before them), and the comparisons `eq unsignedLT unsignedLE signedLT signedLE` (word result). The proposed Slice 2 adapter would carry every integer as a `long`: exact for types up to 32 bits; 64-bit overflow uses the high multiply and, for add/sub, `xor`/`and`/compare. Still absent and optional while every integer is a `long`: width conversion (`word`↔`long` extension and truncation).

**Still needed for the Linux targets:** compatibility reification (`Verified.reify`
in LCB's `Verified/Canonical.lean`) now returns `unsupportedBinary` for both
high multiplies. The compatibility IR still needs these operations, or Linux
needs a verified path that supports them, before the adapter can lower slice 2's
64-bit multiply overflow checks there. Slice 0 emits neither operation.

## Not in slice 0

- Mono Core.
- Grants, the launcher's startup refusal (125) and events.
- The LP0 proven path: LCB's own theorems composed with `adapter_correct`, proving the verified path's native lowering premise. It comes right after the functions-and-calls slice (slice 4 in the earlier numbering, slice 5 now). In slice 0 LCB already runs, unverified, with the adapter proof first.
- An LLVM-IR semantics. An LLVM-IR model and proofs for the exact emitted bytes are needed to prove the LLVM printer premise.
- Information flow and constant time are deferred to [after 1.0](../ROADMAP.md#after-10).

## Reproducible builds (owner, 2026-11-07)

The same source, compiler revision, toolchain pins and target must produce byte-identical BIR,
LLVM text, LCB input and output, objects and executables. `nix develop --command bash
scripts/checks/compiler/build_identity.sh` prints the canonical identity: the compiler commit, a digest of
the working-tree content of every tracked input with `source_tree=clean|dirty` (so a local edit never
reports a committed identity), Lean, clang/LLVM, the Nix inputs, the LCB revision and the target. It
fails unless every dependency checkout is at the revision `lake-manifest.json` pins with no
modified or untracked (not ignored) file. The
per-artifact facts report is planned to include this identity.

The reproducibility gate (`scripts/checks/compiler/slice0_repro.sh`) makes two independent builds from different source paths and TMPDIRs. Each compiles its dependencies and the LCB executable with the Lake artifact cache disabled. Each build checks the hand-written BIR inventory. For `pending-refusal` rows, each build checks only the exit status and refusal class. For `refuse` rows, it also checks the expected rule and source span. The gate excludes both kinds of refusal from the cross-build comparison. It builds the executable rows natively, skipping CLI and backend-limit cases. For each executable `bir:` or `con:` row, the gate compares SHA-256 digests across builds for the listed BIR and LCB dumps, emitted text, assembly, objects and executables. Negative controls cover a flipped byte, a missing artifact and a differing inventory. The separate conformance gate also exercises the source front end.

Both native gates use `scripts/checks/lib/slice0_native.sh` (a build helper, not a gate): the Nix-pinned clang 21 (`CONCRETE_SLICE0_CLANG`; the
shell's general `clang` is unchanged), an environment reduced to `PATH`, `HOME` and `TMPDIR`
(reduced, not hermetic), fixed relative object names and link order, epoch 1, UTC/C locale, no
debug information, path prefix maps, and no ELF build ID or Mach-O UUID (`ZERO_AR_DATE=1` on
both paths). The printers traverse ordered lists/arrays (including stable first-occurrence
intrinsic deduplication); site paths are project-relative source data. They emit no clock,
hostname or temporary path. CI repeats this on x86-64 Linux and AArch64 macOS and compares the
complete Linux manifests from two independent runners. Different targets are never compared.
Changes to these pins change the build identity; no reproducibility claim spans different
toolchains or targets.

The native gates use `scripts/checks/lib/limits.sh` and `bounded_run`. A second timeout makes the gate incomplete. The Linux conformance and reproducibility gates cap per-process address space at 64 GiB. The artifact gate makes a separate allowance for ASan's shadow address space. On Darwin the CI host supplies the memory bound.
