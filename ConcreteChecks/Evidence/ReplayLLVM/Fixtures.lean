import Concrete.Evidence.Produce
import Concrete.Driver.Slice0Registration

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

/-- The production native profile on `x86_64-linux`, with no tool pins. -/
def profile : ImageTheorem.Profile :=
  ⟨.x86_64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork, []⟩

/-- A fixture digest of the replay environment: 32 copies of `b`. -/
def fixture (d : DigestDomain) (b : UInt8) : Digest d := ⟨⟨(List.replicate 32 b).toArray⟩, rfl⟩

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
theorem produced : (Produce.llvmReceipt registry claim profile [] (build .checked)).isSome = true := by
  decide +kernel

/-- The produced receipt. -/
def receipt : Receipt := (Produce.llvmReceipt registry claim profile [] (build .checked)).get produced

/-- The checked term on the file of receipt `r`, with the verifier's inputs `i`. -/
def replay (i : Replay.LLVMBuildInputs) (r : Receipt) : Bool :=
  Replay.checkLLVM registry ⟨i, Records.receiptFile.encode r⟩

end ConcreteChecks.Evidence.ReplayLLVM
