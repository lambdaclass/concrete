import Concrete.Evidence.Carriers
import Concrete.Evidence.Produce

/-!
# Carrier codec controls (R-0743 step 7d.4, ISS-0160)

Codec-level controls for content the `Repr` text carried and the previous kernel-evaluable
encoding did not: a value's type index, a name and a layout. Each pair differs in that one
component and the kernel evaluates their canonical encodings as different; the registered-run
substitution controls are in `ConcreteChecks.Certificate.Substitution` ("Content-sensitive
substitutions"). The
kernel also reads a canonical carrier encoding back and refuses a re-tagged one.

The whole-carrier controls (last section) take the carriers of a registered run, the BIR carrier
and the LCB output of the answer program's checked run that the kernel evaluates, and read each
carrier's whole encoding back through its codec, and refuse it truncated by one byte or extended by
one.
-/

namespace ConcreteChecks.Evidence.Carriers

open Concrete.Evidence.Wire Canonical
open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

private def mainModule : ModuleId := ⟨⟨⟨"app"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by simp⟩

-- A register at two types: the dependent pair writes the type index.
example : encode (⟨.scalar (.int .u8), ⟨3⟩⟩ : Σ t : EarlyTy, SSAValue EarlyTy t) ≠
    encode (⟨.scalar .bool, ⟨3⟩⟩ : Σ t : EarlyTy, SSAValue EarlyTy t) := by decide +kernel

-- A function signature that differs only in its result type.
example : encode (⟨[], some (.scalar (.int .u8))⟩ : FunctionSignature EarlyTy) ≠
    encode (⟨[], some (.scalar (.int .u16))⟩ : FunctionSignature EarlyTy) := by decide +kernel

-- Two functions that differ only in their name.
example : encode (⟨mainModule, ⟨"main"⟩⟩ : FnId) ≠ encode (⟨mainModule, ⟨"mian"⟩⟩ : FnId) := by
  decide +kernel

-- Two layouts that differ only in alignment, and two that differ only in a field offset.
example : encode (Layout.scalar 1 1) ≠ encode (Layout.scalar 1 2) := by decide +kernel
example : encode (⟨2, 1, .cons ⟨.struct ⟨mainModule, ⟨"S"⟩⟩, ⟨"f"⟩⟩ 0 (.scalar 1 1) .nil⟩ : Layout) ≠
    encode (⟨2, 1, .cons ⟨.struct ⟨mainModule, ⟨"S"⟩⟩, ⟨"f"⟩⟩ 1 (.scalar 1 1) .nil⟩ : Layout) := by
  decide +kernel

-- A layout reads back; the same bytes with the `nil` fields re-tagged as `cons` are refused.
example : ((codec Layout).read (encode (Layout.scalar 1 1))).isSome = true := by decide +kernel
example : (codec Layout).read ((encode (Layout.scalar 1 1)).set 11 1) = none := by decide +kernel

-- A module path must be nonempty: the encoding of an empty path is refused.
example : (codec ModuleId).read (encode ((⟨⟨"app"⟩, ⟨⟨"0"⟩⟩⟩, []) : PackageId × List ConcreteSpec.Name)) =
    none := by decide +kernel

/-! ## Whole carriers of a registered run -/

/-- The LCB profile of the registered run. -/
private abbrev lcbAnswer : Profile :=
  Concrete.Premises.RegistryLCBProfile Concrete.ImageTheorem.Sanity.sampleProfile

/-- `test` of the carriers of the registered checked LCB run of the answer program, which the kernel
evaluates through the certified sparse parse (`Driver.KernelEval.carriers_of_sparse`). -/
private def onAnswer (test : Concrete.Driver.Carriers slice0 lcbAnswer → Bool) : Bool :=
  match Concrete.Driver.KernelEval.carriersSparse (Concrete.Driver.production lcbAnswer) .checked
      Concrete.ImageTheorem.Sanity.answerInput.stageSource with
  | some (.ok c) => test c
  | _ => false

/-- A codec reads `bytes` back to a value whose encoding is `bytes`. -/
private def readsBack {α : Type} [Canonical α] (bytes : List UInt8) : Bool :=
  ((codec α).read bytes).map encode == some bytes

-- The run's whole BIR carrier reads back; truncated by one byte or extended by one, it is refused.
example : onAnswer (fun c =>
    readsBack (α := BIR (sliceLoweringLanguage slice0) lcbAnswer) (encode c.bir) &&
    ((codec (BIR (sliceLoweringLanguage slice0) lcbAnswer)).read (encode c.bir).dropLast).isNone &&
    ((codec (BIR (sliceLoweringLanguage slice0) lcbAnswer)).read (encode c.bir ++ [0])).isNone) = true := by
  decide +kernel

-- The run's whole LCB output (source function, jobs, trap table and runtime input) reads back;
-- truncated by one byte or extended by one, it is refused.
example : onAnswer (fun c =>
    readsBack (α := LCBInput lcbAnswer) (encode (show LCBInput lcbAnswer from c.output)) &&
    ((codec (LCBInput lcbAnswer)).read (encode (show LCBInput lcbAnswer from c.output)).dropLast).isNone &&
    ((codec (LCBInput lcbAnswer)).read (encode (show LCBInput lcbAnswer from c.output) ++ [0])).isNone) = true := by
  decide +kernel

end ConcreteChecks.Evidence.Carriers
