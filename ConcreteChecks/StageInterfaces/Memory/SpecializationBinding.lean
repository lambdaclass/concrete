import Concrete.Memory.Validate
import Concrete.SealedEquations.Interfaces.Carriers
import Concrete.SealedEquations.Interfaces.Contracts
import Concrete.SealedEquations.Interfaces.Formation
import ConcreteSpec.CoreEquations

set_option maxRecDepth 65536
set_option maxHeartbeats 4000000
namespace ConcreteChecks.SpecializationBinding
open Concrete Concrete.Memory Concrete.Memory.Validate Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private abbrev language := sliceLanguage slice0
private abbrev low := sliceLoweringLanguage slice0
private abbrev profile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096⟩
private abbrev u8 : EarlyTy := .scalar (.int .u8)
private abbrev boolTy : EarlyTy := .scalar .bool
private abbrev p2 : Place EarlyTy boolTy := ⟨⟨2⟩, []⟩
private abbrev p0 : Place EarlyTy u8 := ⟨⟨0⟩, []⟩
private abbrev p1 : Place EarlyTy u8 := ⟨⟨1⟩, []⟩
private abbrev base : MIR low profile := bindReturnControl slice0
private def origin : Origin := base.functions[0].2.2.blocks[0].body[0].origin
private abbrev term := Terminator (Sigma (Read EarlyTy low.literal)) (Read EarlyTy low.literal low.bool)
private def block (id : Nat) (body : List (MIRInst low)) (ending : term) : Validate.MIRBlock low :=
  ⟨⟨id⟩, [], body.map (⟨origin, ·⟩), ending, []⟩
private def jump (id : Nat) : term := .jump ⟨⟨id⟩, []⟩

private def mir : MIR low profile :=
  {base with
    signatures := [(base.entry, ⟨[boolTy], some u8⟩)]
    functions := [(base.entry, [(⟨0⟩, u8), (⟨1⟩, u8), (⟨2⟩, boolTy)],
    ⟨⟨0⟩, #[{block 0 [.bind p0 (.literal ⟨[42]⟩)] (.branch (.copy p2) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩) with params := [⟨boolTy, p2⟩]},
      block 1 [.bind p1 (.literal ⟨[1]⟩)] (jump 3), block 2 [] (jump 3),
      block 3 [.bind p1 (.literal ⟨[2]⟩)] (jump 4),
      block 4 [] (.ret (some ⟨u8, .copy p0⟩))]⟩)]}

private theorem admitted : mir.HandoffWF (language := language) ∧
    mir.promotionView.InstructionsFormed language ∧ mir.promotionView.DefinitelyBound (language := language) := by
  letI := language.typeDecidableEq
  refine ⟨?_, (Interfaces.Memory.checkInstructionsFormed_iff ..).mp (by decide +kernel),
    (Interfaces.Memory.checkDefinitelyBound_iff _).mp (by decide +kernel)⟩
  refine ⟨?_, ?_, (Concrete.Memory.checkPromotion_iff _).mp (by with_unfolding_all rfl)⟩
  · exact (checkView_iff (language := language) _).mp (by decide +kernel)
  · intro fn locals g mem root ty h need
    simp only [mir, base, List.mem_singleton] at mem
    cases mem
    rcases List.mem_cons.mp h with member | remaining
    · cases member
      exact ⟨_, rfl, by decide⟩
    · rcases List.mem_cons.mp remaining with member | last
      · cases member; exact ⟨_, rfl, by decide⟩
      · cases List.mem_singleton.mp last
        rcases need with ns | escapes
        · cases ns
        · have nope := (escapes_iff (language := language) mir base.entry ⟨2⟩).mpr escapes
          exact Bool.noConfusion (show false = true by exact nope)

/-- The diamond produces only the six incoming lifetime states reached from entry.
Root 0 is available at the return in every one of the specialized paths. -/
theorem five_block_specialization :
    let dst := specializeMIR mir
    (dst.functions[0]'(by decide +kernel)).2.2.blocks.toList.map Block.id = [⟨0⟩, ⟨2⟩, ⟨4⟩, ⟨6⟩, ⟨7⟩, ⟨9⟩] ∧
    dst.promotionView.DefinitelyBound (language := language) ∧
    ∃ out, lowerMemory mir = .ok out ∧ out.DefinitelyBound (language := language) ∧
      out.InstructionsFormed language ∧ out.VirtualParamsWF ∧ PreservesOrigins mir.origins out.origins := by
  intro dst
  obtain ⟨out, ran⟩ := lowerMemory_ok_of_wf admitted.1
  exact ⟨by cbv, specializeMIR_definitelyBound admitted.1 admitted.2.2,
    out, ran, lowerMemory_definitelyBound admitted.1 admitted.2.2 ran,
    lowerMemory_instructionsFormed admitted.1 admitted.2.1 ran,
    lowerMemory_virtualParamsWF admitted.1 ((Interfaces.Memory.checkVirtualParams_iff _).mp (by decide +kernel)) ran,
    (lowerMemory_lowersMemory admitted.1 ran).2.2.1⟩

end ConcreteChecks.SpecializationBinding
