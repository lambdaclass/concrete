import ConcreteChecks.NativeImage.ImageClaims
import ConcreteChecks.NativeImage.TableControls
import Concrete.NativeImage.ReturnCheck

/-!
# Controls of the O-IW check (R-0754, milestone 3, part A)

`ReturnCheck.returnCheck` is run against the runtime input of the registered LCB run of each Slice 0
test source (`Driver.carriers` at the production profile, kernel-evaluated: the checked route for
`answer`, the unchecked route for `trap`, whose committed image is the unchecked-trap image), and
the committed LCB image of that source. The kernel evaluates
each run's trap-site lines (`TrapEntry.diagnosticLine`), and the producer's
`Slice0EndToEnd.registered_runtimeMatches` gives the runtime input as their rendering
(`runtimeInput_of_lines`), so the kernel never renders the runtime text:

- `answer_returnCheck`, `trap_returnCheck`: each image is accepted against its own source's runtime
  input. `ReturnCheck.returnCheck_sound` then gives, for each, `Arm64Claim.TableLinked` at the
  registered output, the image's call site and `Arm64Claim.Reaches` under the registered policy
  (`answer_linked`, `trap_linked`);
- `answer_trapInput_refused`, `trap_answerInput_refused`: each image is refused against the other
  source's runtime input. The reach check accepts the image (`answerLcb_reached`,
  `trapLcb_reached`), so the refusal is the table's: the image dispatches its own table, not the
  other output's;
- `answerLcb_site_reached`, `trapLcb_site_reached`: the reach check gives `Arm64Claim.Reaches` at
  the call site each image's bytes determine (`ImageClaims.answerLcb_callSite`,
  `trapLcb_callSite`);
- `overwritten_refused`: the `trap` image whose return handler zeroes the first word of `site1`
  before writing it (`TableControls.overwritten`, whose file bytes of `.data` are the committed
  image's) is refused against the `trap` source's runtime input, by the table check: the table the
  handler dispatches is not the rendered one.

Each of these refusals goes through `ReturnCheck.tableCheck_sound`, not a kernel evaluation of the
check.

The returns check (plan step 4, `ReturnCheck.returnsCheck`), kernel-evaluated with the certificate
each image's bytes determine as a literal (`ReturnCheck.returnsCheck_eq`):

- `answerLcb_returns`, `trapLcb_returns`: the committed `answer` and `trap` LCB images are accepted,
  returning 42 and 257 under every arm64 profile. `ReturnCheck.returnsCheck_sound` then gives that
  every return from each body into its site, in every execution from every launch Linux admits for
  the image (provisioned or not), returns 42 and 257 (`answerLcb_returnWords`,
  `trapLcb_returnWords`);
- `unstored_refused`: the `answer` image with the body's `str w9, [sp]` replaced by `nop`
  (`unstored`), so the body's next instruction loads a stack slot the run never stored. The final-image
  checker and the reach check accept it (`unstored_checked`, `unstored_reached`): from the zero
  reference window the load reads 0. The returns check refuses it: from the lazy reference window,
  `ReturnCheck.looseStop` refuses the state at that load, before `Arm64Check.follow` executes it.
  Below an unprovisioned launch's stack mapping that slot may be the vDSO's or a segment's byte;
- `reentry_refused`: the `answer` image whose `main` tests a slot of its frame that nothing stores
  (`ldr w9, [sp, #0x10]`) and whose trap block sets `w0` to 7 and branches to the body's `ret`
  (`reentry`). The final-image checker and the reach check accept it (`reentry_checked`,
  `reentry_reached`): from the zero reference window the slot reads 0 and the run exits as
  `answer`'s does. `reentry_unconfined` isolates the returns check's refusal: the return site lies
  outside the body, and under every arm64 profile the returns run returns 42 and only the confinement check (plan
  step 4c, `Arm64Confine.confineCheck`) refuses. Beyond the `answer` image, which it accepts, the
  check sees only the patched load, `mov` and branch into the body. The second return, with 7, of a
  launch whose slot holds 256 or more is the reason for the control, not a theorem here. The table
  check refuses `reentry` too (not stated here), so on the route the control does not isolate the
  simulation check (ISS-0185).

The body run (plan step 5, `ReturnCheck.bodyWord`), kernel-evaluated on each registered run's LCB
body together with its site lines (`answerRun_input`, `trapRun_input`: 42 and 257):

- `answer_imageReturnWords`, `trap_imageReturnWords`: O-IW at the committed `answer` and `trap` LCB
  images (`Arm64Claim.ImageReturnWords`) for their registered runs under the registered aarch64-linux
  policy, from `ReturnCheck.imageReturnWords` with both checks' acceptance;
- `answer_trapBody_refused`, `trap_answerBody_refused`: the simulation check refuses each image
  against the other source's registered body, whose word differs from the one the returns check
  accepts the image with.

The route (plan step 6): `answer_wordsCheck`, `trap_wordsCheck`, the O-IW checks the receipt's
producer runs (`ReturnCheck.wordsCheck`) accept the `answer` image against its registered checked run
and the `trap` image against its registered unchecked run. The producer's controls
(`Receipt.issue`) are in `ImageReceipt`.
-/

namespace ConcreteChecks.NativeImage.ReturnCheckControls

open Concrete Concrete.ImageTheorem
open Concrete.NativeImage Concrete.NativeImage.Arm64Claim Concrete.NativeImage.ReturnCheck
open Concrete.NativeImage.ImageReplay (referenceLaunch)
open ConcreteChecks.NativeImage.ImageClaims
open ConcreteChecks.NativeImage.Fixtures (aarch64Linux_answer_lcb aarch64Linux_trap_lcb)
open ConcreteChecks.NativeImage.CheckWitnesses (answerLcbCert trapLcbCert answerLcb_derived trapLcb_derived
  answerLcb_checked trapLcb_checked)
open Concrete.Backend.Runtime (qbeDiagnostics)
open Concrete.NativeImage.Receipt (registered_of)
open Concrete.NativeImage.Arm64Check (certificateOf check)
open Concrete.NativeImage.Elf64 (LEBytes readLEFrom aarch64Linux)

/-- **The registered run's runtime input renders its site lines**: for the carriers of a registered
LCB run at the production profile whose trap sites resolve to `diagnostics` in the source's project,
the runtime input is `diagnostics`' rendering (`Slice0EndToEnd.registered_runtimeMatches`). The
kernel then evaluates the site lines, not the rendered runtime text. -/
theorem runtimeInput_of_lines {route : Interfaces.Route} {input : ConcreteSpec.StageInterface.Source}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile}
    (ran : Driver.carriers (Driver.production lcbProfile) route input = .ok c) {diagnostics : List String}
    (lines : (c.output : Interfaces.LCBInput lcbProfile).sites.toList.mapM
      (·.diagnosticLine input.project) = some diagnostics) :
    (c.output : Interfaces.LCBInput lcbProfile).runtimeInput = (qbeDiagnostics diagnostics).toUTF8 := by
  obtain ⟨d, lines', rendered⟩ := Slice0EndToEnd.registered_runtimeMatches route (registered_of ran)
  rw [lines, Option.some.injEq] at lines'
  exact lines' ▸ rendered

/-- The runtime input of the registered checked LCB run of `answerInput` at the production profile
renders the empty table (the run has no trap site), and its LCB body returns 42 (`bodyWord`). -/
theorem answerRun_input :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      (c.output : Interfaces.LCBInput lcbProfile).runtimeInput = (qbeDiagnostics []).toUTF8 ∧
      bodyWord (c.output : Interfaces.LCBInput lcbProfile).body = some 42 :=
  have evaluated : Driver.KernelEval.carriersTest (Driver.production ⟨.lcb, .aarch64Linux,
      Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork⟩)
      .checked answerInput.stageSource
      (fun c => decide ((c.output : Interfaces.LCBInput lcbProfile).sites.toList.mapM
        (·.diagnosticLine answerInput.stageSource.project) = some [] ∧
        bodyWord (c.output : Interfaces.LCBInput lcbProfile).body = some 42)) = true := by
    unfold answerInput; decide +kernel
  have ⟨c, ran, test⟩ := Driver.KernelEval.carriers_of_test evaluated
  have ⟨lines, word⟩ := of_decide_eq_true test
  ⟨c, ran, runtimeInput_of_lines ran lines, word⟩

/-- The runtime input of the registered unchecked LCB run of `trapInput` at the production profile
renders the `trap` source's four lines (its trap sites resolve to them), and its LCB body returns
257 (`bodyWord`). -/
theorem trapRun_input :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked trapInput.stageSource = .ok c ∧
      (c.output : Interfaces.LCBInput lcbProfile).runtimeInput = (qbeDiagnostics trapDiagnostics).toUTF8 ∧
      bodyWord (c.output : Interfaces.LCBInput lcbProfile).body = some 257 :=
  have evaluated : Driver.KernelEval.carriersTest (Driver.production ⟨.lcb, .aarch64Linux,
      Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork⟩)
      .unchecked trapInput.stageSource
      (fun c => decide ((c.output : Interfaces.LCBInput lcbProfile).sites.toList.mapM
        (·.diagnosticLine trapInput.stageSource.project) = some trapDiagnostics ∧
        bodyWord (c.output : Interfaces.LCBInput lcbProfile).body = some 257)) = true := by
    unfold trapInput; decide +kernel
  have ⟨c, ran, test⟩ := Driver.KernelEval.carriers_of_test evaluated
  have ⟨lines, word⟩ := of_decide_eq_true test
  ⟨c, ran, runtimeInput_of_lines ran lines, word⟩

/-! ## The reach -/

/-- The reference launch provisions the committed `answer` LCB image's window. -/
theorem answerLcb_provisioned :
    LaunchWitness.provisioned Elf64.aarch64Linux aarch64Linux_answer_lcb answerLcbCert referenceLaunch =
      true := by decide +kernel

/-- The reference launch provisions the committed `trap` LCB image's window. -/
theorem trapLcb_provisioned :
    LaunchWitness.provisioned Elf64.aarch64Linux aarch64Linux_trap_lcb trapLcbCert referenceLaunch =
      true := by decide +kernel

/-- The reach check accepts the committed `answer` LCB image. -/
theorem answerLcb_reached : reachCheck aarch64Linux_answer_lcb = true := by
  rw [reachCheck_eq answerLcb_derived answerLcb_checked answerLcb_provisioned]
  decide +kernel

/-- The reach check accepts the committed `trap` LCB image. -/
theorem trapLcb_reached : reachCheck aarch64Linux_trap_lcb = true := by
  rw [reachCheck_eq trapLcb_derived trapLcb_checked trapLcb_provisioned]
  decide +kernel

/-- **The `answer` LCB image returns from `concrete_body` into its site** under the registered
policy, from the reach check (`reachCheck_sound`) at the call site its bytes determine. -/
theorem answerLcb_site_reached (views : Models productionProfile rfl) :
    Reaches (aarch64LinuxPolicy.models views) answerLcbFile answerLcbBody 2163356#64 := by
  obtain ⟨body, ret, site, reaches⟩ :=
    reachCheck_sound answerLcb_reached (file := answerLcbFile) (bytesOf_agree _) views
  rw [answerLcb_callSite, Option.some.injEq, Prod.mk.injEq] at site
  obtain ⟨rfl, rfl⟩ := site
  exact reaches

/-- **The `trap` LCB image returns from `concrete_body` into its site** under the registered
policy. -/
theorem trapLcb_site_reached (views : Models productionProfile rfl) :
    Reaches (aarch64LinuxPolicy.models views) trapLcbFile trapLcbBody 2164028#64 := by
  obtain ⟨body, ret, site, reaches⟩ :=
    reachCheck_sound trapLcb_reached (file := trapLcbFile) (bytesOf_agree _) views
  rw [trapLcb_callSite, Option.some.injEq, Prod.mk.injEq] at site
  obtain ⟨rfl, rfl⟩ := site
  exact reaches

/-! ## The table -/

theorem answerLcb_table :
    linkedTableWith aarch64Linux_answer_lcb.length aarch64Linux_answer_lcb.get = some [] :=
  (linkedTable_of_agree (bytesOf_agree _)).symm.trans answerLcb_linkedTable

theorem trapLcb_table :
    linkedTableWith aarch64Linux_trap_lcb.length aarch64Linux_trap_lcb.get =
      some (tableLines trapDiagnostics) :=
  (linkedTable_of_agree (bytesOf_agree _)).symm.trans trapLcb_linkedTable

/-- The `trap` source's lines, read back from the linked table, are its diagnostics. -/
theorem trap_lineTexts : (tableLines trapDiagnostics).mapM lineText = some trapDiagnostics := by
  decide +kernel

/-! ## The producer route -/

/-- **The `answer` LCB image passes the O-IW check against its registered output.** -/
theorem answer_returnCheck :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput aarch64Linux_answer_lcb = true := by
  obtain ⟨c, ran, input, -⟩ := answerRun_input
  refine ⟨c, ran, ?_⟩
  simp only [returnCheck, tableCheck_of answerLcb_table rfl input, answerLcb_reached, Bool.and_self]

/-- **The `trap` LCB image passes the O-IW check against its registered output.** -/
theorem trap_returnCheck :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked trapInput.stageSource = .ok c ∧
      returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput aarch64Linux_trap_lcb = true := by
  obtain ⟨c, ran, input, -⟩ := trapRun_input
  refine ⟨c, ran, ?_⟩
  simp only [returnCheck, tableCheck_of trapLcb_table trap_lineTexts input, trapLcb_reached,
    Bool.and_self]

/-- **What the check gives for the `answer` image**: the table linked into it is the one the
registered output's runtime input renders, and its call site is reached under the registered
policy. -/
theorem answer_linked {profile : Profile} {aarch64 : profile.target = .aarch64Linux}
    (views : Models profile aarch64) :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ output : Interfaces.LCBInput (Premises.RegistryLCBProfile profile),
        output.runtimeInput = (c.output : Interfaces.LCBInput lcbProfile).runtimeInput →
        TableLinked output answerLcbFile ∧ ∃ body ret, callSite answerLcbFile = some (body, ret) ∧
          Reaches (aarch64LinuxPolicy.models views) answerLcbFile body ret := by
  obtain ⟨c, ran, accepted⟩ := answer_returnCheck
  exact ⟨c, ran, fun output same =>
    returnCheck_sound (output := output) (same ▸ accepted) (bytesOf_agree _) views⟩

/-- **What the check gives for the `trap` image.** -/
theorem trap_linked {profile : Profile} {aarch64 : profile.target = .aarch64Linux}
    (views : Models profile aarch64) :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked trapInput.stageSource = .ok c ∧
      ∀ output : Interfaces.LCBInput (Premises.RegistryLCBProfile profile),
        output.runtimeInput = (c.output : Interfaces.LCBInput lcbProfile).runtimeInput →
        TableLinked output trapLcbFile ∧ ∃ body ret, callSite trapLcbFile = some (body, ret) ∧
          Reaches (aarch64LinuxPolicy.models views) trapLcbFile body ret := by
  obtain ⟨c, ran, accepted⟩ := trap_returnCheck
  exact ⟨c, ran, fun output same =>
    returnCheck_sound (output := output) (same ▸ accepted) (bytesOf_agree _) views⟩

/-! ## Refusals

Each refusal goes through `ReturnCheck.tableCheck_sound`: an accepted table check would make the
image's linked table the one the runtime input renders, which the image's own linked table refutes.
The kernel evaluates no rendering here. -/

/-- The `trap` source's table is not empty. -/
theorem trap_tableLines_ne : tableLines trapDiagnostics ≠ [] :=
  List.cons_ne_nil _ _

/-- **The `answer` image is refused against the `trap` source's registered runtime input**, at the
table: its reach check accepts it (`answerLcb_reached`). -/
theorem answer_trapInput_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked trapInput.stageSource = .ok c ∧
      returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput aarch64Linux_answer_lcb = false ∧
      reachCheck aarch64Linux_answer_lcb = true := by
  obtain ⟨c, ran, input, -⟩ := trapRun_input
  refine ⟨c, ran, Bool.eq_false_iff.mpr fun accepted => ?_, answerLcb_reached⟩
  simp only [returnCheck, Bool.and_eq_true] at accepted
  have linked := (tableCheck_sound accepted.1).2 trapDiagnostics input
  rw [answerLcb_table, Option.some.injEq] at linked
  exact trap_tableLines_ne linked.symm

/-- **The `trap` image is refused against the `answer` source's registered runtime input**, at the
table: its reach check accepts it (`trapLcb_reached`). -/
theorem trap_answerInput_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput aarch64Linux_trap_lcb = false ∧
      reachCheck aarch64Linux_trap_lcb = true := by
  obtain ⟨c, ran, input, -⟩ := answerRun_input
  refine ⟨c, ran, Bool.eq_false_iff.mpr fun accepted => ?_, trapLcb_reached⟩
  simp only [returnCheck, Bool.and_eq_true] at accepted
  have linked := (tableCheck_sound accepted.1).2 [] input
  rw [trapLcb_table, Option.some.injEq] at linked
  exact trap_tableLines_ne linked

/-- **A handler that overwrites a line before writing it is refused** against the `trap` source's
registered runtime input, by the table check: the table it dispatches is not the rendered one
(`TableControls.overwritten_refused`). -/
theorem overwritten_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked trapInput.stageSource = .ok c ∧
      tableCheckWith (c.output : Interfaces.LCBInput lcbProfile).runtimeInput TableControls.overwritten.length
        TableControls.overwritten.get = false := by
  obtain ⟨c, ran, input, -⟩ := trapRun_input
  exact ⟨c, ran, Bool.eq_false_iff.mpr fun accepted =>
    TableControls.overwritten_refused ((tableCheck_sound accepted).2 trapDiagnostics input)⟩

/-! ## The returns (plan step 4) -/

/-- The returns check accepts the committed `answer` LCB image, which returns 42. -/
theorem answerLcb_returns : returnsCheck aarch64Linux_answer_lcb = some 42 := by
  rw [returnsCheck_eq answerLcb_derived answerLcb_checked]
  decide +kernel

/-- The returns check accepts the committed `trap` LCB image, which returns 257 (the first table
line). -/
theorem trapLcb_returns : returnsCheck aarch64Linux_trap_lcb = some 257 := by
  rw [returnsCheck_eq trapLcb_derived trapLcb_checked]
  decide +kernel

/-- **Every return of the `answer` LCB image's body returns 42**, at the call site its bytes
determine, in every execution from every launch Linux admits for it (provisioned or not). -/
theorem answerLcb_returnWords :
    ∀ env : Arm64Process.Env, Arm64Process.Admitted answerLcbFile env → ∀ p q,
      Arm64Run.Steps env.profile.pageSize (Arm64Process.initialState answerLcbFile env) p →
      BodyReturn env.profile.pageSize answerLcbBody 2163356#64 p q → returnWord q = 42 := by
  obtain ⟨cert, body, ret, derived, -, site, words⟩ :=
    returnsCheck_sound answerLcb_returns (file := answerLcbFile) (bytesOf_agree _)
  rw [answerLcb_callSite, Option.some.injEq, Prod.mk.injEq] at site
  obtain ⟨rfl, rfl⟩ := site
  exact words

/-- **Every return of the `trap` LCB image's body returns 257**, at the call site its bytes
determine, in every execution from every launch Linux admits for it (provisioned or not). -/
theorem trapLcb_returnWords :
    ∀ env : Arm64Process.Env, Arm64Process.Admitted trapLcbFile env → ∀ p q,
      Arm64Run.Steps env.profile.pageSize (Arm64Process.initialState trapLcbFile env) p →
      BodyReturn env.profile.pageSize trapLcbBody 2164028#64 p q → returnWord q = 257 := by
  obtain ⟨cert, body, ret, derived, -, site, words⟩ :=
    returnsCheck_sound trapLcb_returns (file := trapLcbFile) (bytesOf_agree _)
  rw [trapLcb_callSite, Option.some.injEq, Prod.mk.injEq] at site
  obtain ⟨rfl, rfl⟩ := site
  exact words

/-- The word `unstored` replaces: the body's `str w9, [sp]`. -/
theorem unstored_field : readLEFrom aarch64Linux_answer_lcb.get 0x16c 4 = 0xb90003e9 := by
  decide +kernel

/-- The `answer` LCB image with the body's `str w9, [sp]` (file offset `0x16c`) replaced by `nop`
(`0xd503201f`): the next instruction, `ldr w9, [sp]`, loads the slot the body no longer stores. -/
def unstored : LEBytes := ElfControls.patch aarch64Linux_answer_lcb 0x16c 4 0xd503201f

/-- The certificate `unstored`'s bytes determine: the `answer` image's, with the `nop` row and exit
status 0 (the load reads the zero window). -/
def unstoredCert : Arm64Check.Certificate :=
  ⟨⟨0, []⟩, 64, 41, CheckWitnesses.answerLcbCode.map
    (fun r => if r.1 = 2163052 then (2163052, Arm64Launch.Form.nop) else r), .stop⟩

theorem unstored_derived : certificateOf unstored = some unstoredCert := by decide +kernel
theorem unstored_checked : check unstored unstoredCert = true := by decide +kernel
theorem unstored_provisioned :
    LaunchWitness.provisioned aarch64Linux unstored unstoredCert referenceLaunch = true := by
  decide +kernel

/-- The reach check accepts `unstored`: from the zero reference window, the load reads 0. -/
theorem unstored_reached : reachCheck unstored = true := by
  rw [reachCheck_eq unstored_derived unstored_checked unstored_provisioned]
  decide +kernel

/-- **The returns check refuses `unstored`**: from the lazy reference window, `looseStop` refuses the
state at the load of the unstored slot, before `follow` executes it. The final-image checker and the
reach check accept the image. -/
theorem unstored_refused :
    check unstored unstoredCert = true ∧ reachCheck unstored = true ∧ returnsCheck unstored = none := by
  refine ⟨unstored_checked, unstored_reached, ?_⟩
  rw [returnsCheck_eq unstored_derived unstored_checked]
  decide +kernel

/-- The words `reentry` replaces: `main`'s `ldr w9, [sp]` after the call (file offset `0x2a4`), and
the first two instructions of `main`'s trap block, `ldr w9, [sp]` and `mov w10, #0x100` (`0x2d8`,
`0x2dc`). -/
theorem reentry_fields :
    readLEFrom aarch64Linux_answer_lcb.get 0x2a4 4 = 0xb94003e9 ∧
      readLEFrom aarch64Linux_answer_lcb.get 0x2d8 4 = 0xb94003e9 ∧
      readLEFrom aarch64Linux_answer_lcb.get 0x2dc 4 = 0x5280200a := by
  decide +kernel

/-- The `answer` LCB image with `main`'s test of the body's result reading a slot of `main`'s frame
that nothing stores (`ldr w9, [sp, #0x10]`, `0xb94013e9`), and its trap block replaced by
`mov w0, #7` (`0x528000e0`) and a branch to the body's `ret` (`b 0x2101a8`, `0x17ffffb3`). From the
zero reference window the slot reads 0, so the reference run exits as the `answer` image's does. The
image is built so that a launch whose slot holds 256 or more would take the trap block and enter the
body after the return (the relation `Arm64AnyLaunch.Loose` does not constrain an unstored slot); no
theorem here exhibits such an execution. -/
def reentry : LEBytes :=
  ElfControls.patch (ElfControls.patch (ElfControls.patch aarch64Linux_answer_lcb
    0x2a4 4 0xb94013e9) 0x2d8 4 0x528000e0) 0x2dc 4 0x17ffffb3

/-- The certificate `reentry`'s bytes determine: the `answer` image's, with the load's row changed
(the reference run does not visit the trap block). -/
def reentryCert : Arm64Check.Certificate :=
  { CheckWitnesses.answerLcbCert with
    code := CheckWitnesses.answerLcbCode.map (fun r =>
      if r.1 = 2163364 then (2163364, Arm64Launch.Form.ldr .W32 .W32 false (.gpr 9#5) .sp 0x10#64)
      else r) }

theorem reentry_derived : certificateOf reentry = some reentryCert := by decide +kernel
theorem reentry_checked : check reentry reentryCert = true := by decide +kernel
theorem reentry_provisioned :
    LaunchWitness.provisioned aarch64Linux reentry reentryCert referenceLaunch = true := by
  decide +kernel

/-- The reach check accepts `reentry`. -/
theorem reentry_reached : reachCheck reentry = true := by
  rw [reachCheck_eq reentry_derived reentry_checked reentry_provisioned]
  decide +kernel

/-- **Of the returns check's parts, only the confinement check refuses `reentry`**: its return site
lies outside its body, and under every arm64 profile the returns run reaches a return from the body
into the site that returns 42, and the confinement check (`Arm64Confine.confineCheck`) refuses the
state that return reaches. -/
theorem reentry_unconfined :
    (match callSiteWith reentry.length reentry.get with
      | some (body, ret) =>
        retOutside body ret && Elf64.arm64Profiles.all fun p =>
          match Elf64.parseWith p reentry.length (Elf64.readLEFrom reentry.get) with
          | .ok h =>
            match returnsIn p h reentry.get reentryCert.window body ret with
            | some q =>
              returnWord q == 42 && !Arm64Confine.confineCheck
                (Arm64AnyLaunch.lazyState p h reentry.get (p.userLimit - reentryCert.window)
                  p.userLimit).mem (p.userLimit - reentryCert.window) p.userLimit body q
            | none => false
          | .error _ => false
      | none => false) = true := by
  decide +kernel

/-- **The returns check refuses `reentry`**; the final-image checker and the reach check accept it. -/
theorem reentry_refused :
    check reentry reentryCert = true ∧ reachCheck reentry = true ∧ returnsCheck reentry = none := by
  refine ⟨reentry_checked, reentry_reached, ?_⟩
  rw [returnsCheck_eq reentry_derived reentry_checked]
  decide +kernel

/-! ## The body run (plan step 5) -/

/-- **O-IW at the committed `answer` LCB image**, for the registered checked run of `answerInput`
under the registered aarch64-linux policy, from the two checks (`ReturnCheck.imageReturnWords`):
the O-IW check (`answer_returnCheck`) and the simulation check, whose returns word (42,
`answerLcb_returns`) is the registered LCB body's (`answerRun_input`). -/
theorem answer_imageReturnWords (views : Models productionProfile rfl) :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ImageReturnWords views (c.output : Interfaces.LCBInput lcbProfile) answerLcbFile := by
  obtain ⟨c, ran, input, word⟩ := answerRun_input
  have accepted : returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput
      aarch64Linux_answer_lcb = true := by
    simp only [returnCheck, tableCheck_of answerLcb_table rfl input, answerLcb_reached, Bool.and_self]
  have simulated : simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body
      aarch64Linux_answer_lcb = true :=
    simulateCheck_of answerLcb_returns word
  exact ⟨c, ran, imageReturnWords views .checked (registered_of ran) accepted simulated (bytesOf_agree _)⟩

/-- **O-IW at the committed `trap` LCB image**, for the registered unchecked run of `trapInput`
under the registered aarch64-linux policy: the returns word 257 is the registered LCB body's. -/
theorem trap_imageReturnWords (views : Models productionProfile rfl) :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked trapInput.stageSource = .ok c ∧
      ImageReturnWords views (c.output : Interfaces.LCBInput lcbProfile) trapLcbFile := by
  obtain ⟨c, ran, input, word⟩ := trapRun_input
  have accepted : returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput
      aarch64Linux_trap_lcb = true := by
    simp only [returnCheck, tableCheck_of trapLcb_table trap_lineTexts input, trapLcb_reached,
      Bool.and_self]
  have simulated : simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body
      aarch64Linux_trap_lcb = true :=
    simulateCheck_of trapLcb_returns word
  exact ⟨c, ran, imageReturnWords views .unchecked (registered_of ran) accepted simulated (bytesOf_agree _)⟩

/-- **The route's O-IW checks accept the committed `answer` LCB image** against the registered
checked run of `answerInput` (`ReturnCheck.wordsCheck`: the O-IW check and the simulation check). -/
theorem answer_wordsCheck :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      wordsCheck (c.output : Interfaces.LCBInput lcbProfile) aarch64Linux_answer_lcb = true := by
  obtain ⟨c, ran, input, word⟩ := answerRun_input
  refine ⟨c, ran, ?_⟩
  simp only [wordsCheck, returnCheck, tableCheck_of answerLcb_table rfl input, answerLcb_reached,
    simulateCheck_of answerLcb_returns word, Bool.and_self]

/-- **The route's O-IW checks accept the committed `trap` LCB image** against the registered
unchecked run of `trapInput`. -/
theorem trap_wordsCheck :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked trapInput.stageSource = .ok c ∧
      wordsCheck (c.output : Interfaces.LCBInput lcbProfile) aarch64Linux_trap_lcb = true := by
  obtain ⟨c, ran, input, word⟩ := trapRun_input
  refine ⟨c, ran, ?_⟩
  simp only [wordsCheck, returnCheck, tableCheck_of trapLcb_table trap_lineTexts input, trapLcb_reached,
    simulateCheck_of trapLcb_returns word, Bool.and_self]

/-- **The simulation check refuses the `answer` image against the `trap` source's registered
body**: the returns check accepts the image with 42 (`answerLcb_returns`), and that body returns
257. -/
theorem answer_trapBody_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked trapInput.stageSource = .ok c ∧
      returnsCheck aarch64Linux_answer_lcb = some 42 ∧
      simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body aarch64Linux_answer_lcb = false := by
  obtain ⟨c, ran, -, word⟩ := trapRun_input
  exact ⟨c, ran, answerLcb_returns, simulateCheck_refused answerLcb_returns word (by decide)⟩

/-- **The simulation check refuses the `trap` image against the `answer` source's registered
body**: the returns check accepts the image with 257 (`trapLcb_returns`), and that body returns
42. -/
theorem trap_answerBody_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      returnsCheck aarch64Linux_trap_lcb = some 257 ∧
      simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body aarch64Linux_trap_lcb = false := by
  obtain ⟨c, ran, -, word⟩ := answerRun_input
  exact ⟨c, ran, trapLcb_returns, simulateCheck_refused trapLcb_returns word (by decide)⟩

end ConcreteChecks.NativeImage.ReturnCheckControls
