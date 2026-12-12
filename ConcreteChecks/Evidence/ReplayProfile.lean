import ConcreteChecks.Evidence.Replay.Fixtures
import ConcreteChecks.Evidence.ReplayLLVM.Fixtures

/-!
# Replay controls of the production profile (R-0743 step 7d.4)

Both checked terms require the receipt's certificate to record the production profile with its tool
pins (`Certificate.ProductionProfile`): the BIR slot bound and the image stack bound the build fixes,
a profile listing exactly the pinned invocations, in order, and those invocations' roles exactly the
backend plan's handoff roles, in order (`Certificate.lcbRoles`, `Certificate.llvmRoles`). Each is
decided by the receipt alone; with the target and the SSA work limit, which the terms bind to the
verifier's target and the project's selection, they fix the whole profile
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
* the image stack bound one past the production bound: refused;
* a pin whose invocation the profile does not list (the last pin's tool renamed): refused;
* an invocation the profile lists with no pin (the last pin dropped): refused;
* contradictory pins: one pin's invocation replaced by another pin's, with its own digest, the
  profile listing both (so the invocation lists agree and two pins assign one invocation two
  digests): refused;
* no pins and a profile listing none (the roles the handoff premises read are missing): refused;
* for LLVM, the LCB plan's pins with a profile listing them (another backend's roles): refused.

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

/-- The production profile on `x86_64-linux` with its image stack bound one past production. -/
private def wideStack (p : ImageTheorem.Profile) : ImageTheorem.Profile :=
  { p with maxImageStackBytes := Driver.productionImageStackBytes + 1 }

set_option maxRecDepth 100000

/-! ## LCB -/

/-- The verifier's inputs: the checked build on `x86_64-linux`, the compatibility path, with no
published body. -/
private abbrev lcbBuild : Replay.BuildInputs := Replay.build .checked .x86_64Linux .empty

/-- What the producer without its guards records on the registered checked run at profile `p` with
tool pins `tools`. -/
private def lcbAt (p : ImageTheorem.Profile) (tools : List PinnedInvocation) : Option Receipt :=
  match Driver.selectClaim Replay.registry (Replay.key .checked) ⟨Premises.RegistryLCBProfile p, rfl⟩
      Replay.claim with
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) .checked
        (Sanity.answerInput.stageSourceFor ConcreteSpec.StageInterface.slice0) with
    | some (.ok c) =>
      Produce.lcbRecord lcbBuild Replay.claim p tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c)
    | _ => none
  | .error _ => none

/-- **On a record of `lcbAt` the checked term is the record limits and `ProductionProfile`**
(`Produce.lcbRecord_check_profile`), for every profile of the verifier's target at the project's
SSA work limit: the compatibility path assembles no body. -/
private theorem lcbAt_outcome (p : ImageTheorem.Profile) (tools : List PinnedInvocation)
    (target : p.target = .x86_64Linux) (work : p.maxSSAWork = Driver.productionSSAWork) :
    (lcbAt p tools).map (fun r => (Records.within (Records.receiptFile.encode r), Replay.replay lcbBuild r)) =
      (lcbAt p tools).map (fun r => (Records.within (Records.receiptFile.encode r),
        Records.within (Records.receiptFile.encode r) && decide (ProductionProfile lcbRoles p tools))) := by
  cases recorded : lcbAt p tools with
  | none => rfl
  | some r =>
    unfold lcbAt at recorded
    split at recorded
    · rename_i sel selected
      split at recorded
      · rename_i c sparse
        have checked := Produce.lcbRecord_check_profile (i := lcbBuild) selected sparse target
          Replay.claimFor_format.1 (by rw [work]; exact Replay.claimFor_format.2.2) recorded
        rw [Option.map_some, Option.map_some, show Replay.replay lcbBuild r = _ from checked]
        rfl
      · cases recorded
    · cases recorded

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

-- The image stack bound one past production: within the limits, refused.
example : (lcbAt (wideStack (listing (Replay.profile .x86_64Linux) (lcbPins .x86_64Linux))) (lcbPins .x86_64Linux)).map
      (fun r => (Records.within (Records.receiptFile.encode r), Replay.replay lcbBuild r)) = some (true, false) := by
  rw [lcbAt_outcome _ _ rfl rfl]
  decide +kernel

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

/-- The registration records the checked LLVM claim in the library's record format. -/
private theorem llvmClaim_format : ReplayLLVM.claim.format = Records.format := by decide +kernel

/-- What the LLVM producer without its guards records on the registered checked run at profile `p`
with tool pins `tools`. -/
private def llvmAt (p : ImageTheorem.Profile) (tools : List PinnedInvocation) : Option Receipt :=
  match Driver.selectClaim ReplayLLVM.registry (ReplayLLVM.key .checked) ⟨Premises.RegistryLLVMProfile p, rfl⟩
      ReplayLLVM.claim with
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) .checked
        (Sanity.answerInput.stageSourceFor ConcreteSpec.StageInterface.slice0) with
    | some (.ok c) =>
      Produce.llvmRecord llvmBuild ReplayLLVM.claim p tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c)
    | _ => none
  | .error _ => none

/-- **On a record of `llvmAt` the checked term is the record limits and `ProductionProfile`**
(`Produce.llvmRecord_check_profile`), for every profile of the verifier's target at the single-file
SSA work limit. -/
private theorem llvmAt_outcome (p : ImageTheorem.Profile) (tools : List PinnedInvocation)
    (target : p.target = .x86_64Linux) (work : p.maxSSAWork = Driver.productionSSAWork) :
    (llvmAt p tools).map (fun r => (Records.within (Records.receiptFile.encode r), ReplayLLVM.replay llvmBuild r)) =
      (llvmAt p tools).map (fun r => (Records.within (Records.receiptFile.encode r),
        Records.within (Records.receiptFile.encode r) && decide (ProductionProfile llvmRoles p tools))) := by
  cases recorded : llvmAt p tools with
  | none => rfl
  | some r =>
    unfold llvmAt at recorded
    split at recorded
    · rename_i sel selected
      split at recorded
      · rename_i c sparse
        have checked := Produce.llvmRecord_check_profile (i := llvmBuild) selected sparse target
          llvmClaim_format (by rw [work]; rfl) recorded
        rw [Option.map_some, Option.map_some, show ReplayLLVM.replay llvmBuild r = _ from checked]
      · cases recorded
    · cases recorded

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

-- The image stack bound one past production: within the limits, refused.
example : (llvmAt (wideStack (listing ReplayLLVM.profile (llvmPins .x86_64Linux))) (llvmPins .x86_64Linux)).map
      (fun r => (Records.within (Records.receiptFile.encode r), ReplayLLVM.replay llvmBuild r)) = some (true, false) := by
  rw [llvmAt_outcome _ _ rfl rfl]
  decide +kernel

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
