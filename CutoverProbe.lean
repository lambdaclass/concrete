import ConcreteChecks.StageInterfaces.Memory.EntryReentrySource
import Concrete.Memory.ReferenceSSA
import Concrete.BIR.Build
open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open StageInterfaceControls.EntryReentry
set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

namespace StageInterfaceControls.CutoverProbe

private def input : Memory.ReferenceSSA.EarlyMem slice0 profile :=
  let op : MemoryInst low := .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) p ()
    (.cons (.literal ⟨[1]⟩) (.cons (.literal ⟨[2]⟩) .nil)) [] []
  let b : MemoryBlock low := ⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, op⟩],
    .ret (some ⟨u8, .literal ⟨[42]⟩⟩), []⟩
  { src with
    signatures := [(base.entry, ⟨[], some u8⟩)]
    functions := [(base.entry, [(⟨0⟩, u8)], ⟨⟨0⟩, #[b]⟩)]
    storage := [(base.entry, [(⟨0⟩, .materialized)])]
    layouts := [(base.entry, [(⟨0⟩, .scalar 1 1)])]
    mutableLocals := [] }

/-- The same admitted input crosses the two SSA-to-BIR edges with different
outcomes at the profile's zero-slot limit. There are no operation checks. -/
theorem materialized_add_changes_slot_refusal :
    input.HandoffWF (language := L) ∧
    (∃ ssa, Concrete.Memory.ReferenceSSA.buildLegacySSA input = .ok ssa ∧
      ssa.frameSlots = 1 ∧ Concrete.BIR.Build.buildBIR ssa =
        .error (.resource (Concrete.BIR.Build.frameSlotRefusal 1 0))) ∧
    (∃ ssa bir, Concrete.Memory.ReferenceSSA.buildSSA input = .ok ssa ∧
      ssa.frameSlots = 0 ∧ Concrete.BIR.Build.build ssa = .ok bir) := by
  refine ⟨?_, ?_, ?_⟩
  · letI := L.typeDecidableEq
    exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)
  · with_unfolding_all exact ⟨_, rfl, rfl, rfl⟩
  · with_unfolding_all exact ⟨_, _, rfl, rfl, rfl⟩

end StageInterfaceControls.CutoverProbe
