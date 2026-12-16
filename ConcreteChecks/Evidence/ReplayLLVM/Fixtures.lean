import Concrete.Evidence.Produce
import Concrete.Driver.Slice0Registration
import ConcreteChecks.Evidence.Fixture

/-!
# Kernel replay controls: the LLVM fixtures (R-0743 step 7d.4)

The inputs and the produced receipt the LLVM replay controls share
(`ConcreteChecks.Evidence.ReplayLLVM`, header): the CLI's registration, the answer program in
single-file mode, the replay environment's 32-byte fixtures, and the producer's receipt of the
checked build on `x86_64-linux` (`Produce.llvmReceipt`).
-/

namespace ConcreteChecks.Evidence.ReplayLLVM

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- The CLI's registration of Slice 0, with an evidence reader that accepts nothing. -/
def registry : ClaimRegistry := slice0Claims ⟨fun _ _ => False⟩

/-- The LLVM instance key of `route` for Slice 0. -/
def key (route : Interfaces.Route) : Driver.InstanceKey :=
  ⟨ConcreteSpec.StageInterface.slice0, .llvm, route⟩

/-- The claim the registration records for the checked LLVM key. -/
def claim : Driver.ClaimId :=
  ((registry.claims (key .checked)).map (·.claim)).getD ⟨key .checked, .anonymous, 0, 0⟩

/-- The production LLVM profile on `x86_64-linux`, listing the invocations of the LLVM plan's
fixture pins (`llvmPins`). -/
def profile : ImageTheorem.Profile :=
  ⟨.x86_64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork,
   (llvmPins .x86_64Linux).map (·.invocation)⟩

/-- The replay environment: fixture compiler and specification digests, no replay commands, one
execution-trust entry. -/
def env : Replay.Environment :=
  ⟨fixture .compiler 1, fixture .spec 2, [], ["fixture execution trust"]⟩

/-- The native digests: fixture object, link-input and executable digests. -/
def native : Replay.LLVMNativeDigests :=
  ⟨fixture .objectFile 3, fixture .objectFile 4, [fixture .linkInput 5, fixture .linkInput 6],
    fixture .executable 7⟩

/-- The verifier's inputs with route `route` and target `target` (`x86_64-linux` unless given), in
single-file mode. -/
def build (route : Interfaces.Route) (target : Backend.LCB.Target := .x86_64Linux) :
    Replay.LLVMBuildInputs :=
  ⟨ConcreteSpec.StageInterface.slice0, route, target, Sanity.answerInput, none, env, native⟩

set_option maxRecDepth 100000

/-- The kernel evaluates the LLVM producer on the run: it records a receipt. -/
theorem produced : (Produce.llvmReceipt registry claim profile (llvmPins .x86_64Linux) (build .checked)).isSome = true := by
  decide +kernel

/-- The produced receipt. -/
def receipt : Receipt := (Produce.llvmReceipt registry claim profile (llvmPins .x86_64Linux) (build .checked)).get produced

/-- The checked term on the file of receipt `r`, with the verifier's inputs `i`. -/
def replay (i : Replay.LLVMBuildInputs) (r : Receipt) : Bool :=
  Replay.checkLLVM registry ⟨i, Records.receiptFile.encode r⟩

/-- The produced receipt, as the producer returns it. -/
theorem receipt_eq : Produce.llvmReceipt registry claim profile (llvmPins .x86_64Linux) (build .checked) = some receipt :=
  (Option.some_get produced).symm

/-- **What the checked term decides of a receipt with the produced certificate**
(`Produce.llvmReceipt_check_fields`): exactly the record limits, the receipt's own fields and the
admission of its two graphs against a Slice 0 run, which has no SSA-pass fields
(`Certificate.ssaFieldsOf_other`), so neither graph may hold an SSA-pass node. -/
theorem replay_fields {r : Receipt} (cert : r.certificate = receipt.certificate)
    (digest : r.certificateDigest = receipt.certificateDigest) :
    replay (build .checked) r =
      (Records.within (Records.receiptFile.encode r) &&
        (decide (Replay.ReceiptFieldChecks env native.executable r .llvm) && decide (Replay.Admits none r))) := by
  obtain ⟨fields, other, -, decided⟩ := Produce.llvmReceipt_check_fields receipt_eq
  rw [other (by decide)] at decided
  exact decided cert digest

/-- The produced receipt passes its own field checks (`Produce.receiptOf_fields`). -/
theorem receipt_fields : Replay.ReceiptFieldChecks env native.executable receipt .llvm := by
  obtain ⟨_, _, _, _, _, _, _, _, _, _, -, -, recorded, -⟩ := Produce.llvmReceipt_spec receipt_eq
  obtain ⟨_, -, graph, -⟩ := Produce.llvmReceipt_check_fields receipt_eq
  rw [recorded] at graph ⊢
  exact Produce.receiptOf_fields graph .llvm

/-- The produced receipt's two graphs are admitted against a Slice 0 run, which has no SSA-pass fields
(`Produce.receiptOf_attested`, `Certificate.ssaFieldsOf_other`). -/
theorem receipt_admits : Replay.Admits none receipt := by
  obtain ⟨_, _, _, _, _, _, _, _, _, _, -, -, recorded, -⟩ := Produce.llvmReceipt_spec receipt_eq
  obtain ⟨_, other, graph, -⟩ := Produce.llvmReceipt_check_fields receipt_eq
  obtain rfl := other (by decide)
  rw [recorded] at graph ⊢
  exact (Produce.receiptOf_attested graph).2.2

end ConcreteChecks.Evidence.ReplayLLVM
