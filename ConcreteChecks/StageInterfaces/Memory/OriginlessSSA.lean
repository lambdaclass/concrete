import Concrete.Memory.ReferenceSSAValidation
import ConcreteChecks.KernelRefl
import Concrete.Validation.RegisterFormation
import Concrete.Memory.Lowering

namespace StageInterfaceControls.OriginlessSSA

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA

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

private def value (i : Nat) : Sigma (SSAValue EarlyTy) := ⟨ty, ⟨i⟩⟩
private def useValue (i : Nat) : Sigma (SSARead EarlyTy lang.literal) := ⟨ty, .value ⟨i⟩⟩
private def expected : SSA lang profile :=
  { project := memory.project, entry := memory.entry, signatures := memory.signatures, layouts := memory.layouts
    functions := [(memory.entry, [(⟨0⟩, ty)], ⟨⟨10⟩, #[
      ⟨⟨10⟩, [value 1], [.synthetic (.entryPrologue memory.entry)
        (.transfer [⟨ty, slot.logical⟩] [useValue 1])], .jump ⟨⟨7⟩, []⟩, []⟩,
      ⟨⟨7⟩, [], [], .jump ⟨⟨9⟩, []⟩, []⟩,
      ⟨⟨9⟩, [], [], .jump ⟨⟨8⟩, []⟩, []⟩,
      ⟨⟨8⟩, [], [.synthetic (.returnVal memory.entry ⟨8⟩) (.load .copy ⟨0⟩ slot.logical)],
        .ret (some (useValue 0)), []⟩]⟩)] }

theorem forwards_materialized_argument :
    memory.HandoffWF (language := L) ∧ memory.origins = [] ∧
    Concrete.Memory.ReferenceSSA.buildSSA (slice := slice0) memory = .ok expected ∧
    expected.WF (language := L) ∧ expected.origins = [] := by
  letI := L.typeDecidableEq
  have lowered : Register.lowerFunctions memory.storage memory.functions = .ok expected.functions := by
    kernel_rfl
  have accepted : (buildSSA (slice := slice0) memory).isOk = true := by decide +kernel
  have built := buildSSA_eq_candidate (memory := memory) (functions := expected.functions) lowered accepted
  have shape : Register.candidate memory expected.functions = expected := by kernel_rfl
  rw [shape] at built
  exact ⟨(Concrete.Memory.checkHandoff_iff _).mp (by decide +kernel), rfl, built,
    buildSSA_wf built, rfl⟩

end StageInterfaceControls.OriginlessSSA
