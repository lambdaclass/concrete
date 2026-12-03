import Concrete.Memory.ReferenceSSA
import Concrete.Memory.Lowering

namespace StageInterfaceControls.OriginlessSSA

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private abbrev L := sliceLanguage slice0
private abbrev lang := sliceLoweringLanguage slice0
private abbrev profile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩
private abbrev ty : EarlyTy := .scalar (.int .u8)
private def slot : MemoryPlace EarlyTy ty := ⟨⟨⟨0⟩, []⟩, .materialized⟩

/-- A materialized argument is passed through a second block and returned. No
instruction or trap supplies a location for a synthetic load or parameter store. -/
private def memory : Interfaces.Memory lang profile :=
  let seed := Concrete.Memory.bindReturnControl slice0
  { project := seed.project, entry := seed.entry, signatures := [(seed.entry, ⟨[ty], some ty⟩)]
    storage := [(seed.entry, [(⟨0⟩, .materialized)])]
    layouts := [(seed.entry, [(⟨0⟩, .scalar 1 1)])]
    functions := [(seed.entry, [(⟨0⟩, ty)], ⟨⟨7⟩, #[
      ⟨⟨7⟩, [⟨ty, slot⟩], [], .jump ⟨⟨8⟩, []⟩, []⟩,
      ⟨⟨8⟩, [], [], .ret (some ⟨ty, .copy slot⟩), []⟩]⟩)] }

private def value (i : Nat) : Sigma (LegacySSAValue EarlyTy) := ⟨ty, ⟨i⟩⟩
private def useValue (i : Nat) : Sigma (LegacySSARead EarlyTy lang.literal) := ⟨ty, .value ⟨i⟩⟩
private def expected : LegacySSA lang profile :=
  { project := memory.project, entry := memory.entry, signatures := memory.signatures, layouts := memory.layouts
    functions := [(memory.entry, [(⟨0⟩, ty)], ⟨⟨0⟩, #[
      ⟨⟨0⟩, [value 0], [], .jump ⟨⟨8⟩, [useValue 0]⟩, []⟩,
      ⟨⟨8⟩, [value 1], [], .jump ⟨⟨9⟩, [useValue 1]⟩, []⟩,
      ⟨⟨9⟩, [value 2], [], .ret (some (useValue 2)), []⟩]⟩)] }

theorem forwards_materialized_argument :
    memory.HandoffWF (language := L) ∧ memory.origins = [] ∧
    Concrete.Memory.ReferenceSSA.buildSSA (slice := slice0) memory = .ok expected ∧
    expected.WF (language := L) ∧ expected.origins = [] := by
  letI := L.typeDecidableEq
  exact ⟨(Concrete.Memory.checkHandoff_iff _).mp (by decide +kernel), rfl, by with_unfolding_all rfl,
    ⟨(LegacySSA.checkRegisterFormation_eq_true_iff _).mp (by decide +kernel),
      (Concrete.Memory.checkView_iff _).mp (by decide +kernel)⟩, rfl⟩

end StageInterfaceControls.OriginlessSSA
