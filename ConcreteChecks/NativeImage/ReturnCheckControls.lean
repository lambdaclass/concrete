import ConcreteChecks.NativeImage.ImageReceipt
import ConcreteChecks.NativeImage.TableControls
import Concrete.NativeImage.ReturnCheck

/-!
# Controls of the O-IW check (R-0754, milestone 3, part A)

`ReturnCheck.returnCheck` is run against the runtime input of the registered LCB run of each Slice 0
test source (`Driver.carriers` at the production profile, kernel-evaluated: the checked route for
`answer`, the unchecked route for `trap`, whose committed image is the unchecked-trap image; the
checked route refuses `trap`), and the committed LCB image of that source. The kernel evaluates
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

Each refusal goes through `ReturnCheck.tableCheck_sound`, not a kernel evaluation of the check.
-/

namespace ConcreteChecks.NativeImage.ReturnCheckControls

open Concrete Concrete.ImageTheorem
open Concrete.NativeImage Concrete.NativeImage.Arm64Claim Concrete.NativeImage.ReturnCheck
open Concrete.NativeImage.ImageReplay (referenceLaunch)
open ConcreteChecks.NativeImage.ImageClaims
open ConcreteChecks.NativeImage.ImageReceipt (answerLcb_provisioned trapLcb_provisioned)
open ConcreteChecks.NativeImage.Fixtures (aarch64Linux_answer_lcb aarch64Linux_trap_lcb)
open ConcreteChecks.NativeImage.CheckWitnesses (answerLcbCert trapLcbCert answerLcb_derived trapLcb_derived
  answerLcb_checked trapLcb_checked)
open Concrete.Backend.Runtime (qbeDiagnostics)
open Concrete.NativeImage.Receipt (lcbProfile)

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
  have output : Driver.run (Driver.production lcbProfile) route input = .ok c.output := by
    rw [← Driver.carriers_output, ran]; rfl
  have erased := Driver.run_erase (Driver.production lcbProfile) route input
  rw [output] at erased
  obtain ⟨d, lines', rendered⟩ := Slice0EndToEnd.registered_runtimeMatches route erased.symm
  rw [lines, Option.some.injEq] at lines'
  exact lines' ▸ rendered

/-- The runtime input of the registered checked LCB run of `answerInput` at the production profile
renders the empty table: the run has no trap site. -/
theorem answerRun_input :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      (c.output : Interfaces.LCBInput lcbProfile).runtimeInput = (qbeDiagnostics []).toUTF8 :=
  have evaluated : Driver.KernelEval.carriersTest (Driver.production ⟨.lcb, .aarch64Linux,
      Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork⟩)
      .checked answerInput.stageSource
      (fun c => decide ((c.output : Interfaces.LCBInput lcbProfile).sites.toList.mapM
        (·.diagnosticLine answerInput.stageSource.project) = some [])) = true := by
    unfold answerInput; decide +kernel
  have ⟨c, ran, lines⟩ := Driver.KernelEval.carriers_of_test evaluated
  ⟨c, ran, runtimeInput_of_lines ran (of_decide_eq_true lines)⟩

/-- The runtime input of the registered unchecked LCB run of `trapInput` at the production profile
renders the `trap` source's four lines: its trap sites resolve to them. -/
theorem trapRun_input :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked trapInput.stageSource = .ok c ∧
      (c.output : Interfaces.LCBInput lcbProfile).runtimeInput = (qbeDiagnostics trapDiagnostics).toUTF8 :=
  have evaluated : Driver.KernelEval.carriersTest (Driver.production ⟨.lcb, .aarch64Linux,
      Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork⟩)
      .unchecked trapInput.stageSource
      (fun c => decide ((c.output : Interfaces.LCBInput lcbProfile).sites.toList.mapM
        (·.diagnosticLine trapInput.stageSource.project) = some trapDiagnostics)) = true := by
    unfold trapInput; decide +kernel
  have ⟨c, ran, lines⟩ := Driver.KernelEval.carriers_of_test evaluated
  ⟨c, ran, runtimeInput_of_lines ran (of_decide_eq_true lines)⟩

/-! ## The reach -/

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
theorem answerLcb_site_reached (views : Models Receipt.productionProfile rfl) :
    Reaches (aarch64LinuxPolicy.models views) answerLcbFile answerLcbBody 2163356#64 := by
  obtain ⟨body, ret, site, reaches⟩ :=
    reachCheck_sound answerLcb_reached (file := answerLcbFile) (bytesOf_agree _) views
  rw [answerLcb_callSite, Option.some.injEq, Prod.mk.injEq] at site
  obtain ⟨rfl, rfl⟩ := site
  exact reaches

/-- **The `trap` LCB image returns from `concrete_body` into its site** under the registered
policy. -/
theorem trapLcb_site_reached (views : Models Receipt.productionProfile rfl) :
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
  obtain ⟨c, ran, input⟩ := answerRun_input
  refine ⟨c, ran, ?_⟩
  simp only [returnCheck, tableCheckWith, answerLcb_table, answerLcb_reached, input, List.mapM_nil,
    Option.pure_def, decide_true, Bool.and_self]

/-- **The `trap` LCB image passes the O-IW check against its registered output.** -/
theorem trap_returnCheck :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked trapInput.stageSource = .ok c ∧
      returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput aarch64Linux_trap_lcb = true := by
  obtain ⟨c, ran, input⟩ := trapRun_input
  refine ⟨c, ran, ?_⟩
  simp only [returnCheck, tableCheckWith, trapLcb_table, trap_lineTexts, trapLcb_reached, input,
    decide_true, Bool.and_self]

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
theorem trap_tableLines_ne : tableLines trapDiagnostics ≠ [] := by
  simp [tableLines, trapDiagnostics]

/-- **The `answer` image is refused against the `trap` source's registered runtime input**, at the
table: its reach check accepts it (`answerLcb_reached`). -/
theorem answer_trapInput_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked trapInput.stageSource = .ok c ∧
      returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput aarch64Linux_answer_lcb = false ∧
      reachCheck aarch64Linux_answer_lcb = true := by
  obtain ⟨c, ran, input⟩ := trapRun_input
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
  obtain ⟨c, ran, input⟩ := answerRun_input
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
  obtain ⟨c, ran, input⟩ := trapRun_input
  exact ⟨c, ran, Bool.eq_false_iff.mpr fun accepted =>
    TableControls.overwritten_refused ((tableCheck_sound accepted).2 trapDiagnostics input)⟩

end ConcreteChecks.NativeImage.ReturnCheckControls
