import Concrete.Memory
import ConcreteChecks.StageInterfaces.Fixtures

/-! `Memory.VirtualRootsCopy` reads the root class and declared type through `classAt` and
`rootType` (the 2026-12-04 reseal, step7-list item 6). Two function rows for one key sit
outside `TablesWF`: the earlier row is the one every lookup reads. Its root has a non-Copy
nominal type, and a later duplicate row declares the same root as `u8`. The membership
reading used before the reseal accepts this table through the later row; the lookup
statement and its executable check refuse it. Under `TablesWF` the two readings agree
(`Concrete.Memory.virtualRootsCopy_iff_mem`). -/

open Concrete Concrete.Interfaces
open ConcreteSpec Core Core.SourcePathSpan StageInterface

namespace StageInterfaceControls.VirtualRootsLookup

private abbrev Lowering := sliceLoweringLanguage slice0
private abbrev Language := sliceLanguage slice0

private def fn : FnId := Exec.Demo.mainF
private def root : PlaceId := ⟨0⟩
private def nominal : Language.operands.Ty := .nominal ⟨fn.module, ⟨"Empty"⟩⟩
private def byte : Language.operands.Ty := .scalar (.int .u8)
private def emptyGraph : MemoryGraph Lowering := ⟨⟨0⟩, #[]⟩

/-- The earlier row declares the root non-Copy; the later duplicate declares it `u8`. -/
private def shadowed : Interfaces.Memory Lowering testProfile where
  project := Project.singleton mainSourcePath (SourceText.ofBytes [])
  entry := fn
  signatures := []
  functions := [(fn, [(root, nominal)], emptyGraph), (fn, [(root, byte)], emptyGraph)]
  layouts := []
  storage := [(fn, [(root, .virtual)])]

/-- The membership reading in force before the reseal. -/
private def VirtualRootsCopyMem (memory : Interfaces.Memory Lowering testProfile) : Prop :=
  ∀ fn classes root, (fn, classes) ∈ memory.storage → (root, .virtual) ∈ classes →
    ∃ locals graph ty, (fn, locals, graph) ∈ memory.functions ∧ (root, ty) ∈ locals ∧
      Language.operands.isCopy ty = true

/-- The duplicate row lets the membership reading accept the non-Copy virtual root. -/
theorem shadowed_membership_accepts : VirtualRootsCopyMem shadowed := by
  intro f classes r table virtual
  cases List.mem_singleton.mp table
  cases List.mem_singleton.mp virtual
  exact ⟨[(root, byte)], emptyGraph, byte, List.mem_cons_of_mem _ (List.mem_singleton_self _),
    List.mem_singleton_self _, rfl⟩

/-- The authoritative lookup reads the earlier row, so the contract and its check refuse. -/
theorem shadowed_lookup_refuses :
    ¬ shadowed.VirtualRootsCopy (language := Language) ∧
      Concrete.Memory.checkVirtualRootsCopy (language := Language) shadowed = false := by
  have refused : ¬ shadowed.VirtualRootsCopy (language := Language) := by
    intro copy
    obtain ⟨ty, declared, copied⟩ := copy fn root (by with_unfolding_all rfl)
    have first : ty = nominal := by
      have h : some nominal = some ty := by with_unfolding_all exact declared
      exact (Option.some.inj h).symm
    subst first
    cases copied
  refine ⟨refused, ?_⟩
  cases checked : Concrete.Memory.checkVirtualRootsCopy (language := Language) shadowed with
  | false => rfl
  | true => exact (refused ((Concrete.Memory.checkVirtualRootsCopy_iff shadowed).mp checked)).elim

/-- The table is outside `TablesWF`: the function key repeats. -/
theorem shadowed_not_tablesWF : ¬ shadowed.TablesWF := by
  intro tables
  have nodup := tables.1
  simp [shadowed] at nodup

end StageInterfaceControls.VirtualRootsLookup
