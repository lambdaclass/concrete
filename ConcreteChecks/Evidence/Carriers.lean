import Concrete.Evidence.Carriers

/-!
# Carrier codec controls (R-0743 step 7d.4, ISS-0160)

Codec-level controls for content the `Repr` text carried and the previous kernel-evaluable
encoding did not: a value's type index, a name and a layout. Each pair differs in that one
component and the kernel evaluates their canonical encodings as different; the registered-run
substitution controls are in `Concrete.Certificate` ("Content-sensitive substitutions"). The
kernel also reads a canonical carrier encoding back and refuses a re-tagged one.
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

end ConcreteChecks.Evidence.Carriers
