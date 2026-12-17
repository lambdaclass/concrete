import ConcreteChecks.Evidence.Replay.Fixtures
import ConcreteChecks.Evidence.ReplayLLVM.Fixtures

/-!
# Replay controls of the production profile (R-0743 step 7d.4)

Both checked terms require the receipt's certificate to record the production profile with its tool
pins (`Certificate.ProductionProfile`): the BIR slot bound the build fixes,
a profile listing exactly the pinned invocations, in order, and those invocations' roles exactly the
backend plan's handoff roles, in order (`Certificate.lcbRoles`, `Certificate.llvmRoles`). Each is
decided by the receipt alone; with the target, the SSA work limit and the image stack budget, which the
terms bind to the verifier's target and the project's selection, they fix the whole profile
(`Certificate.ProductionProfile.iff`), and no two pins name one invocation
(`Certificate.ProductionProfile.pins_unique`).

Each control is a receipt the producer records without its guards (`Produce.lcbRecord`,
`Produce.llvmRecord`) on the answer program's registered checked run on `x86_64-linux`, the
compatibility path, at a profile and tool pins that differ from the production profile with the
plan's fixture pins (`lcbPins`, `llvmPins`) in exactly one place. On such a receipt each term is
exactly the record limits and `ProductionProfile` (`lcbAt_outcome`, `llvmAt_outcome`, from
`Produce.lcbRecord_check_profile` and `Produce.llvmRecord_check_profile`), and each receipt is within
the limits, so the term's verdict is `ProductionProfile`'s:

* the production profile with the plan's pins: accepted;
* the BIR slot bound one past the production bound: refused;
* a pin whose invocation the profile does not list (the last pin's tool renamed): refused;
* an invocation the profile lists with no pin (the last pin dropped): refused;
* contradictory pins: one pin's invocation replaced by another pin's, with its own digest, the
  profile listing both (so the invocation lists agree and two pins assign one invocation two
  digests): refused;
* no pins and a profile listing none (the roles the handoff premises read are missing): refused;
* for LLVM, the LCB plan's pins with a profile listing them (another backend's roles): refused.

The image stack budget is the project's (`Certificate.ProjectMatches`): the receipt recorded at 4096 bytes is
accepted against the manifest that sets that limit and refused without it, where the budget is the 8 MiB
default.

The kernel evaluates the run, the record and the limits of each.
-/

namespace ConcreteChecks.Evidence.ReplayProfile

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- `p` listing the invocations of `tools`. -/
private def listing (p : ImageTheorem.Profile) (tools : List PinnedInvocation) : ImageTheorem.Profile :=
  { p with tools := tools.map (·.invocation) }

/-- `tools` with its last pin's tool renamed. -/
private def renamedLast (tools : List PinnedInvocation) : List PinnedInvocation :=
  tools.dropLast ++ (tools.getLast?.map fun pin =>
    { pin with invocation := { pin.invocation with tool := pin.invocation.tool ++ "-other" } }).toList

/-- `tools` with its second pin's invocation replaced by its first's, under digest 12: two pins
naming one invocation with two digests. -/
private def contradictory (tools : List PinnedInvocation) : List PinnedInvocation :=
  match tools with
  | first :: _ :: rest => first :: ⟨first.invocation, fixture .tool 12⟩ :: rest
  | tools => tools

/-- The production profile on `x86_64-linux` with its BIR slot bound one past production. -/
private def wideSlots (p : ImageTheorem.Profile) : ImageTheorem.Profile :=
  { p with maxBIRSlots := Driver.productionBIRSlots + 1 }

/-- The production profile on `x86_64-linux` at a 4096-byte image stack budget. -/
private def smallStack (p : ImageTheorem.Profile) : ImageTheorem.Profile := { p with maxImageStackBytes := 4096 }

/-- The manifest that sets that budget. -/
private def smallManifest : ByteArray := "language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = 4096\n".toUTF8

set_option maxRecDepth 100000

private theorem smallManifest_limits :
    (manifestSelection (some smallManifest)).map (·.2.2) = some (Driver.productionSSAWork, 4096) := by
  decide +kernel

/-- A project whose budget is not the recorded one gives no `ProjectMatches`. -/
private theorem unmatched {p : ImageTheorem.Profile} (small : p.maxImageStackBytes = 4096)
    {identity : Driver.Project.ManifestIdentity} {version : ConcreteSpec.Project.LanguageRulesVersion}
    {manifest : Option ByteArray}
    (limits : (manifestSelection manifest).map (·.2.2) =
      some (Driver.productionSSAWork, Driver.productionImageStackBytes)) :
    ¬ ProjectMatches manifest identity version p.maxSSAWork p.maxImageStackBytes := by
  intro h
  unfold ProjectMatches at h
  rw [h, small] at limits
  exact absurd (show (4096 : Nat) = Driver.productionImageStackBytes from
    congrArg (·.2) (Option.some.inj limits)) (by decide)

/-! ## LCB -/

/-- The verifier's inputs: the checked build on `x86_64-linux`, the compatibility path, with no
published body. -/
private abbrev lcbBuild : Replay.BuildInputs := Replay.build .checked .x86_64Linux .empty

/-- Those inputs with the project's root manifest `manifest`. -/
private abbrev lcbFor (manifest : Option ByteArray) : Replay.BuildInputs := { lcbBuild with manifest }

/-- What the producer without its guards records for the build `i` on the registered checked run at profile
`p` with tool pins `tools`. -/
private def lcbAt (p : ImageTheorem.Profile) (tools : List PinnedInvocation) (i : Replay.BuildInputs := lcbBuild) :
    Option Receipt :=
  match Driver.selectClaim Replay.registry (Replay.key .checked) ⟨Premises.RegistryLCBProfile p, rfl⟩
      Replay.claim with
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) .checked
        (Sanity.answerInput.stageSourceFor ConcreteSpec.StageInterface.slice0) with
    | some (.ok c) =>
      Produce.lcbRecord i Replay.claim p tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c)
    | _ => none
  | .error _ => none

/-- **On a record of `lcbAt` the checked term is the record limits and `ProductionProfile`**
(`Produce.lcbRecord_check_profile`), for every profile of the verifier's target at the project's
limits: the compatibility path assembles no body. -/
private theorem lcbAt_outcome_for (manifest : Option ByteArray) (p : ImageTheorem.Profile)
    (tools : List PinnedInvocation) (target : p.target = .x86_64Linux)
    (limits : (manifestSelection manifest).map (·.2.2) = some (p.maxSSAWork, p.maxImageStackBytes)) :
    (lcbAt p tools (lcbFor manifest)).map (fun r => (Records.within (Records.receiptFile.encode r),
        Replay.replay (lcbFor manifest) r)) =
      (lcbAt p tools (lcbFor manifest)).map (fun r => (Records.within (Records.receiptFile.encode r),
        Records.within (Records.receiptFile.encode r) && decide (ProductionProfile lcbRoles p tools))) := by
  cases recorded : lcbAt p tools (lcbFor manifest) with
  | none => rfl
  | some r =>
    unfold lcbAt at recorded
    split at recorded
    · rename_i sel selected
      split at recorded
      · rename_i c sparse
        have checked := Produce.lcbRecord_check_profile (i := lcbFor manifest) selected sparse target
          Replay.claimFor_format.1 limits recorded
        rw [Option.map_some, Option.map_some, show Replay.replay (lcbFor manifest) r = _ from checked]
        rfl
      · cases recorded
    · cases recorded

private theorem lcbAt_outcome (p : ImageTheorem.Profile) (tools : List PinnedInvocation)
    (target : p.target = .x86_64Linux)
    (limits : (p.maxSSAWork, p.maxImageStackBytes) = (Driver.productionSSAWork, Driver.productionImageStackBytes)) :
    (lcbAt p tools).map (fun r => (Records.within (Records.receiptFile.encode r), Replay.replay lcbBuild r)) =
      (lcbAt p tools).map (fun r => (Records.within (Records.receiptFile.encode r),
        Records.within (Records.receiptFile.encode r) && decide (ProductionProfile lcbRoles p tools))) :=
  lcbAt_outcome_for (some Replay.manifest) p tools target (by rw [limits]; exact Replay.claimFor_format.2.2)

-- The production profile with the plan's pins: within the limits, accepted.
example : (lcbAt (listing (Replay.profile .x86_64Linux) (lcbPins .x86_64Linux)) (lcbPins .x86_64Linux)).map
      (fun r => (Records.within (Records.receiptFile.encode r), Replay.replay lcbBuild r)) = some (true, true) := by
  rw [lcbAt_outcome _ _ rfl rfl]
  decide +kernel

-- The BIR slot bound one past production: within the limits, refused.
example : (lcbAt (wideSlots (listing (Replay.profile .x86_64Linux) (lcbPins .x86_64Linux))) (lcbPins .x86_64Linux)).map
      (fun r => (Records.within (Records.receiptFile.encode r), Replay.replay lcbBuild r)) = some (true, false) := by
  rw [lcbAt_outcome _ _ rfl rfl]
  decide +kernel

/-- The receipt recorded for the build `i` at the 4096-byte budget. -/
private def lcbSmall (i : Replay.BuildInputs) : Option Receipt :=
  lcbAt (smallStack (listing (Replay.profile .x86_64Linux) (lcbPins .x86_64Linux))) (lcbPins .x86_64Linux) i

-- A 4096-byte image stack budget: within the limits, accepted against the manifest that sets it.
example : (lcbSmall (lcbFor (some smallManifest))).map (fun r => (Records.within (Records.receiptFile.encode r),
    Replay.replay (lcbFor (some smallManifest)) r)) = some (true, true) := by
  unfold lcbSmall
  rw [lcbAt_outcome_for _ _ _ rfl smallManifest_limits]
  decide +kernel

-- The same budget for the project that does not set it: within the limits, refused by the project binding.
example : ∃ r, lcbSmall lcbBuild = some r ∧ Records.within (Records.receiptFile.encode r) = true ∧
    Replay.replay lcbBuild r = false := by
  have evaluated : (lcbSmall lcbBuild).map (fun r => (Records.within (Records.receiptFile.encode r),
      decide (r.certificate.profile.maxImageStackBytes = 4096))) = some (true, true) := by decide +kernel
  obtain ⟨r, recorded, facts⟩ := Option.map_eq_some_iff.mp evaluated
  obtain ⟨within, small⟩ := Prod.mk.inj facts
  refine ⟨r, recorded, within, Bool.eq_false_iff.mpr fun passed => ?_⟩
  obtain ⟨r', decoded, _, _, _, _, _, _, checks, _⟩ := Replay.check_sound passed
  cases (Wire.Codec.readBounded_eq_some_iff Records.receiptFile).2 ⟨rfl, within⟩ |>.symm.trans decoded
  exact unmatched (of_decide_eq_true small) Replay.claimFor_format.2.2 checks.2.2.2.2.1

-- A pin whose invocation the profile does not list: within the limits, refused.
example : (lcbAt (listing (Replay.profile .x86_64Linux) (lcbPins .x86_64Linux)) (renamedLast (lcbPins .x86_64Linux))).map
      (fun r => (Records.within (Records.receiptFile.encode r), Replay.replay lcbBuild r)) = some (true, false) := by
  rw [lcbAt_outcome _ _ rfl rfl]
  decide +kernel

-- An invocation the profile lists with no pin: within the limits, refused.
example : (lcbAt (listing (Replay.profile .x86_64Linux) (lcbPins .x86_64Linux)) ((lcbPins .x86_64Linux).dropLast)).map
      (fun r => (Records.within (Records.receiptFile.encode r), Replay.replay lcbBuild r)) = some (true, false) := by
  rw [lcbAt_outcome _ _ rfl rfl]
  decide +kernel

-- Contradictory pins, the profile listing both: within the limits, refused.
example : (lcbAt (listing (Replay.profile .x86_64Linux) (contradictory (lcbPins .x86_64Linux))) (contradictory (lcbPins .x86_64Linux))).map
      (fun r => (Records.within (Records.receiptFile.encode r), Replay.replay lcbBuild r)) = some (true, false) := by
  rw [lcbAt_outcome _ _ rfl rfl]
  decide +kernel

-- No pins and a profile listing none: within the limits, refused.
example : (lcbAt (listing (Replay.profile .x86_64Linux) []) ([])).map
      (fun r => (Records.within (Records.receiptFile.encode r), Replay.replay lcbBuild r)) = some (true, false) := by
  rw [lcbAt_outcome _ _ rfl rfl]
  decide +kernel

/-! ## LLVM -/

/-- The verifier's inputs: the checked LLVM build on `x86_64-linux`, in single-file mode. -/
private abbrev llvmBuild : Replay.LLVMBuildInputs := ReplayLLVM.build .checked

/-- Those inputs with the project's root manifest `manifest`. -/
private abbrev llvmFor (manifest : Option ByteArray) : Replay.LLVMBuildInputs := { llvmBuild with manifest }

/-- The registration records the checked LLVM claim in the library's record format. -/
private theorem llvmClaim_format : ReplayLLVM.claim.format = Records.format := by decide +kernel

/-- What the LLVM producer without its guards records for the build `i` on the registered checked run at
profile `p` with tool pins `tools`. -/
private def llvmAt (p : ImageTheorem.Profile) (tools : List PinnedInvocation)
    (i : Replay.LLVMBuildInputs := llvmBuild) : Option Receipt :=
  match Driver.selectClaim ReplayLLVM.registry (ReplayLLVM.key .checked) ⟨Premises.RegistryLLVMProfile p, rfl⟩
      ReplayLLVM.claim with
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) .checked
        (Sanity.answerInput.stageSourceFor ConcreteSpec.StageInterface.slice0) with
    | some (.ok c) =>
      Produce.llvmRecord i ReplayLLVM.claim p tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c)
    | _ => none
  | .error _ => none

/-- **On a record of `llvmAt` the checked term is the record limits and `ProductionProfile`**
(`Produce.llvmRecord_check_profile`), for every profile of the verifier's target at the single-file
limits. -/
private theorem llvmAt_outcome_for (manifest : Option ByteArray) (p : ImageTheorem.Profile)
    (tools : List PinnedInvocation) (target : p.target = .x86_64Linux)
    (limits : (manifestSelection manifest).map (·.2.2) = some (p.maxSSAWork, p.maxImageStackBytes)) :
    (llvmAt p tools (llvmFor manifest)).map (fun r => (Records.within (Records.receiptFile.encode r),
        ReplayLLVM.replay (llvmFor manifest) r)) =
      (llvmAt p tools (llvmFor manifest)).map (fun r => (Records.within (Records.receiptFile.encode r),
        Records.within (Records.receiptFile.encode r) && decide (ProductionProfile llvmRoles p tools))) := by
  cases recorded : llvmAt p tools (llvmFor manifest) with
  | none => rfl
  | some r =>
    unfold llvmAt at recorded
    split at recorded
    · rename_i sel selected
      split at recorded
      · rename_i c sparse
        have checked := Produce.llvmRecord_check_profile (i := llvmFor manifest) selected sparse target
          llvmClaim_format limits recorded
        rw [Option.map_some, Option.map_some, show ReplayLLVM.replay (llvmFor manifest) r = _ from checked]
      · cases recorded
    · cases recorded

private theorem llvmAt_outcome (p : ImageTheorem.Profile) (tools : List PinnedInvocation)
    (target : p.target = .x86_64Linux)
    (limits : (p.maxSSAWork, p.maxImageStackBytes) = (Driver.productionSSAWork, Driver.productionImageStackBytes)) :
    (llvmAt p tools).map (fun r => (Records.within (Records.receiptFile.encode r), ReplayLLVM.replay llvmBuild r)) =
      (llvmAt p tools).map (fun r => (Records.within (Records.receiptFile.encode r),
        Records.within (Records.receiptFile.encode r) && decide (ProductionProfile llvmRoles p tools))) :=
  llvmAt_outcome_for none p tools target (by rw [limits]; rfl)

-- The production profile with the plan's pins: within the limits, accepted.
example : (llvmAt (listing ReplayLLVM.profile (llvmPins .x86_64Linux)) (llvmPins .x86_64Linux)).map
      (fun r => (Records.within (Records.receiptFile.encode r), ReplayLLVM.replay llvmBuild r)) = some (true, true) := by
  rw [llvmAt_outcome _ _ rfl rfl]
  decide +kernel

-- The BIR slot bound one past production: within the limits, refused.
example : (llvmAt (wideSlots (listing ReplayLLVM.profile (llvmPins .x86_64Linux))) (llvmPins .x86_64Linux)).map
      (fun r => (Records.within (Records.receiptFile.encode r), ReplayLLVM.replay llvmBuild r)) = some (true, false) := by
  rw [llvmAt_outcome _ _ rfl rfl]
  decide +kernel

/-- The receipt recorded for the build `i` at the 4096-byte budget. -/
private def llvmSmall (i : Replay.LLVMBuildInputs) : Option Receipt :=
  llvmAt (smallStack (listing ReplayLLVM.profile (llvmPins .x86_64Linux))) (llvmPins .x86_64Linux) i

-- A 4096-byte image stack budget: within the limits, accepted against the manifest that sets it.
example : (llvmSmall (llvmFor (some smallManifest))).map (fun r => (Records.within (Records.receiptFile.encode r),
    ReplayLLVM.replay (llvmFor (some smallManifest)) r)) = some (true, true) := by
  unfold llvmSmall
  rw [llvmAt_outcome_for _ _ _ rfl smallManifest_limits]
  decide +kernel

-- The same budget for the project that does not set it: within the limits, refused by the project binding.
example : ∃ r, llvmSmall llvmBuild = some r ∧ Records.within (Records.receiptFile.encode r) = true ∧
    ReplayLLVM.replay llvmBuild r = false := by
  have evaluated : (llvmSmall llvmBuild).map (fun r => (Records.within (Records.receiptFile.encode r),
      decide (r.certificate.profile.maxImageStackBytes = 4096))) = some (true, true) := by decide +kernel
  obtain ⟨r, recorded, facts⟩ := Option.map_eq_some_iff.mp evaluated
  obtain ⟨within, small⟩ := Prod.mk.inj facts
  refine ⟨r, recorded, within, Bool.eq_false_iff.mpr fun passed => ?_⟩
  obtain ⟨r', decoded, _, _, _, _, _, checks, _⟩ := Replay.checkLLVM_sound passed
  cases (Wire.Codec.readBounded_eq_some_iff Records.receiptFile).2 ⟨rfl, within⟩ |>.symm.trans decoded
  exact unmatched (of_decide_eq_true small) rfl checks.2.2.2.2.1

-- A pin whose invocation the profile does not list: within the limits, refused.
example : (llvmAt (listing ReplayLLVM.profile (llvmPins .x86_64Linux)) (renamedLast (llvmPins .x86_64Linux))).map
      (fun r => (Records.within (Records.receiptFile.encode r), ReplayLLVM.replay llvmBuild r)) = some (true, false) := by
  rw [llvmAt_outcome _ _ rfl rfl]
  decide +kernel

-- An invocation the profile lists with no pin: within the limits, refused.
example : (llvmAt (listing ReplayLLVM.profile (llvmPins .x86_64Linux)) ((llvmPins .x86_64Linux).dropLast)).map
      (fun r => (Records.within (Records.receiptFile.encode r), ReplayLLVM.replay llvmBuild r)) = some (true, false) := by
  rw [llvmAt_outcome _ _ rfl rfl]
  decide +kernel

-- Contradictory pins, the profile listing both: within the limits, refused.
example : (llvmAt (listing ReplayLLVM.profile (contradictory (llvmPins .x86_64Linux))) (contradictory (llvmPins .x86_64Linux))).map
      (fun r => (Records.within (Records.receiptFile.encode r), ReplayLLVM.replay llvmBuild r)) = some (true, false) := by
  rw [llvmAt_outcome _ _ rfl rfl]
  decide +kernel

-- No pins and a profile listing none: within the limits, refused.
example : (llvmAt (listing ReplayLLVM.profile []) ([])).map
      (fun r => (Records.within (Records.receiptFile.encode r), ReplayLLVM.replay llvmBuild r)) = some (true, false) := by
  rw [llvmAt_outcome _ _ rfl rfl]
  decide +kernel

-- The LCB plan's pins, the profile listing them: within the limits, refused.
example : (llvmAt (listing ReplayLLVM.profile (lcbPins .x86_64Linux)) (lcbPins .x86_64Linux)).map
      (fun r => (Records.within (Records.receiptFile.encode r), ReplayLLVM.replay llvmBuild r)) = some (true, false) := by
  rw [llvmAt_outcome _ _ rfl rfl]
  decide +kernel

end ConcreteChecks.Evidence.ReplayProfile
