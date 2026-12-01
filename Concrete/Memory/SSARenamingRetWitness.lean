import Concrete.Memory.SSARenamingProgWitness

/-!
# An observed top-level return (IR1 spike, unsealed; rd38 task 3)

The `ret (some _)` variant of `SSARenamingProgWitness`. One function returning a `u8`, one block:

```
B0: begin x; bind x := 7; ret x
```

`x` (root `1`) is a virtual `u8` local. Both instructions are renamings: `begin x` is erased and
`bind x := 7` renames `x` to the literal `7`, so the lowered block has an empty body and returns
the literal (`ret 7`). The return operand is a renamed read (`ReadRenames.virtualCopy` through the
map after the bind).

- `rP`: the `ProgramRenaming`, by computation;
- the chain (`rRelF`): the source stutters twice (`rBeginX`, `rBind`), the target does not move,
  and the two states at the return are related by `ProgRel` (`LiftStep.stutter_land`);
- `rObs`: the source observes the return of `7`, and the register view observes the same outcome,
  by `terminalObservation_returned_agree` at the related states (not by evaluating the target).
-/

namespace Concrete.Memory.SSARenamingSpike
namespace RetWitness
open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface
open EdgeWitness (u8)
open ProgWitness (pLanguage pLanguage_preservesOwnIdsBounded)

variable (o : Origin)

/-- The literal `7` of type `u8`. -/
abbrev r7 : witnessLowering.literal u8 := ⟨[7]⟩

/-- `x`, the returned virtual root. -/
abbrev rX : MemoryPlace EarlyTy u8 := ⟨⟨⟨1⟩, []⟩, .virtual⟩

/-- The source body: `begin x; bind x := 7`. -/
def rBody : List (LocatedOp (MemoryInst witnessLowering)) :=
  [⟨o, .beginLifetime ⟨1⟩⟩, ⟨o, .bind rX (.literal r7)⟩]

/-- The source block: the body, then `ret x`. -/
def rBlk : MemoryBlock witnessLowering := ⟨⟨0⟩, [], rBody o, .ret (some ⟨u8, .copy rX⟩), []⟩

/-- The source program. -/
def rMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩)]
  functions := [(witnessFn, [(⟨1⟩, u8)], ⟨⟨0⟩, #[rBlk o]⟩)]
  layouts := [(witnessFn, [])]
  storage := [(witnessFn, [(⟨1⟩, .virtual)])]
  mutableLocals := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

/-- The lowered program (base `0`: no materialized local): an empty body returning `7`. -/
def rSSA : SpikeSSA witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩)]
  functions := [(witnessFn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨u8, .literal r7⟩), [o, o]⟩]⟩)]
  layouts := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

theorem rFormed : SpikeSSA.Formed (language := pLanguage) (rSSA o) :=
  SpikeSSA.Formed.of_decide (language := pLanguage) (rSSA o) rfl

abbrev rRV : SpikeRegView witnessLowering witnessProfile := (rSSA o).regView (language := pLanguage)

theorem rNoMat {p : PlaceId} (h : (rMem o).classAt (language := pLanguage) witnessFn p = some .materialized) :
    False := by
  by_cases hp : p = ⟨1⟩
  · subst hp; simp [Memory.classAt, rMem, AList.lookup] at h
  · simp [Memory.classAt, rMem, AList.lookup, Ne.symm hp] at h

theorem rGraphAt {fn : FnId} (h : ((rMem o).graphAt (language := pLanguage) fn).isSome) : fn = witnessFn := by
  refine Classical.byContradiction fun hf => ?_
  simp [Memory.graphAt, rMem, AList.lookup, Ne.symm hf] at h

/-- The renaming witness: the block maps to itself, under the empty entry map. -/
def rW : RenamingWitness EarlyTy witnessLowering.literal := ⟨some, fun _ _ => none⟩

theorem rCompat : FrameCompat (language := pLanguage) (rMem o) (rSSA o) witnessFn 0 where
  baseEq := rfl
  matRootType := fun _ hp => (rNoMat o hp).elim
  matClass := fun _ hp => (rNoMat o hp).elim
  matLayout := fun _ hp => (rNoMat o hp).elim
  matMutable := fun _ hp => (rNoMat o hp).elim

theorem rGraph : (rMem o).graphAt (language := pLanguage) witnessFn = some ⟨⟨0⟩, #[rBlk o]⟩ := rfl

/-- The map after the body: `x` renamed to the literal `7`. -/
def rRhoEnd : Rho EarlyTy witnessLowering.literal := updateRho (fun _ => none) ⟨1⟩ (some ⟨u8, .literal r7⟩)

/-- Both instructions rename with no lowered op. -/
theorem rInsts :
    InstsRename (language := pLanguage) (rMem o) witnessFn ⟨0⟩ 0 (fun _ => none) (rBody o) [] [o, o] (rRhoEnd) :=
  .cons (.beginVirtual rfl) .nil
    (InstsRename.cons (language := pLanguage) (.bindVirtual (ReadRenames.literal (language := pLanguage) r7)) .nil .nil)

def rBlkB : MemoryBlock witnessLowering :=
  ((rRV o).metaView.functions.head?.map fun f => f.2.2.blocks[0]?).join.getD ⟨⟨0⟩, [], [], .invalid, []⟩

/-- The return clause: the operand `x` renames to the literal `7` (`ReadRenames.virtualCopy`). -/
theorem rJump :
    JumpRenames (language := pLanguage) (rMem o) (rRV o) 0 witnessFn rW ⟨0⟩ rRhoEnd (.ret (some ⟨u8, .copy rX⟩)) :=
  ⟨⟨0⟩, rBlkB o, rfl, fun s hs => by
    rw [blockAt_eq_blockOf]; simp only [hs]; with_unfolding_all rfl,
    ⟨.literal r7, rRhoEnd, .virtualCopy ⟨1⟩ _ rfl, by with_unfolding_all rfl⟩⟩

theorem rRenamingOf {g : MemoryGraph witnessLowering}
    (hg : (rMem o).graphAt (language := pLanguage) witnessFn = some g) :
    RenamingOf (language := pLanguage) (rMem o) (rRV o) 0 witnessFn g ((rSSA o).blocksOf witnessFn) rW := by
  rw [rGraph] at hg; cases hg
  refine ⟨by simp [rW], ?_⟩
  intro mBlk hm
  obtain rfl : mBlk = rBlk o := List.mem_singleton.mp hm
  exact ⟨⟨0⟩, [], [o, o], rRhoEnd, rfl, by with_unfolding_all rfl, rInsts o, rJump o⟩

theorem rEntries {g : MemoryGraph witnessLowering}
    (hg : (rMem o).graphAt (language := pLanguage) witnessFn = some g) :
    EntryRenames (language := pLanguage) (rMem o) (rRV o) 0 witnessFn rW := by
  rw [rGraph] at hg; cases hg
  unfold EntryRenames
  exact ⟨⟨⟨0⟩, #[rBlk o]⟩, ((rRV o).metaView.graphAt witnessFn).getD ⟨⟨0⟩, #[]⟩, rBlk o,
    rBlkB o, [], rfl, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl,
    by with_unfolding_all rfl, rfl, by with_unfolding_all rfl, List.nodup_nil, List.nodup_nil,
    by simp, rfl, rfl⟩

/-- **The `ProgramRenaming` of the variant.** -/
def rP : ProgramRenaming (language := pLanguage) (rMem o) (rSSA o) where
  witnessOf := fun _ => rW
  header := ⟨rfl, rfl, rfl, rfl⟩
  compat := fun fn h => by cases rGraphAt o h; exact rCompat o
  renamingOf := fun fn g hg => by
    cases rGraphAt o (by rw [hg]; rfl); exact rRenamingOf o hg
  defined := fun fn => by
    by_cases hf : fn = witnessFn
    · subst hf; rfl
    · simp [Memory.graphAt, rMem, rSSA, AList.lookup, Ne.symm hf]
  entries := fun fn g hg => by
    cases rGraphAt o (by rw [hg]; rfl); exact rEntries o hg

/-! ## The entry state and the two stutters -/

abbrev rQ0 : MemoryRegisters pLanguage witnessProfile := (rRV o).entryState

theorem rInitial : (rRV o).Initial (rQ0 o) :=
  ⟨⟨rfl, rfl, ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩,
    ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩, by with_unfolding_all rfl,
    rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, _, by with_unfolding_all rfl⟩

theorem rProgRel0 :
    (rMem o).Initial (language := pLanguage) (rQ0 o) ∧
      ProgRel (language := pLanguage) (rMem o) (rSSA o) (rP o) (fun _ => none) [] [] [] (rQ0 o) (rQ0 o) := by
  obtain ⟨g, -, hI, hPR⟩ := initial_progRel (rP o) (rInitial o)
  exact ⟨hI, hPR⟩

theorem rLayoutsWF : (rMem o).LayoutsWF := by
  intro t ht sl hs
  simp only [rMem, List.mem_cons, List.mem_nil_iff, or_false] at ht
  subst ht
  simp at hs

theorem rPP : (rMem o).PromotionPlacesWF pLanguage :=
  (Memory.checkPromotionPlaces_iff pLanguage (rMem o)).mp (by with_unfolding_all rfl)

theorem rWF_step {q n : MemoryRegisters pLanguage witnessProfile} {ch : StepChoice pLanguage}
    (h : (rMem o).StateWF (language := pLanguage) q) (hM : (rMem o).StepWith (language := pLanguage) ch q n) :
    (rMem o).StateWF (language := pLanguage) n :=
  h.step pLanguage_preservesOwnIdsBounded (Memory.VirtualPlacesWhole.of_promotionPlacesWF (rPP o))
    (Memory.step_iff_stepWith.mpr ⟨ch, hM⟩)

/-- The value `7`. -/
def r7v : pLanguage.operands.Val := .scalar (.int .u8 7)

/-- Source, after `begin x` (virtual: only `live` changes). -/
abbrev rB : MemoryRegisters pLanguage witnessProfile :=
  MemoryRegisters.advance { rQ0 o with live := [⟨1⟩] }

/-- Source, after `bind x := 7`: `x` is initialized with virtual value `7` (a record; `rWritesX`
ties it to the write). -/
def rXs : MemoryRegisters pLanguage witnessProfile :=
  { rB o with initialized := [⟨1⟩], virtualValues := [(⟨1⟩, r7v)] }

theorem rWritesX : (rMem o).writeValue (language := pLanguage) (rB o) rX r7v = some (rXs o) := by
  with_unfolding_all rfl

/-- Source, at the return. -/
abbrev rF : MemoryRegisters pLanguage witnessProfile := (rXs o).advance

abbrev rC : StepChoice pLanguage := ⟨[], none⟩

theorem rMB : (rMem o).StepWith (language := pLanguage) rC (rQ0 o) (rB o) := by
  unfold Memory.StepWith
  simp only [show (rB o).resourceExhausted = false by with_unfolding_all rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨rBlk o, by with_unfolding_all rfl, ?_⟩
  rw [show (rQ0 o).instruction = 0 by with_unfolding_all rfl]
  refine ⟨rfl, ?_⟩
  simp only [Bool.false_eq_true, ↓reduceIte]
  exact ⟨none, _, rfl, ⟨List.not_mem_nil, Or.inl ⟨by with_unfolding_all rfl, rfl, rfl⟩⟩, rfl⟩

theorem rMX : (rMem o).StepWith (language := pLanguage) rC (rB o) (rF o) := by
  unfold Memory.StepWith
  simp only [show (rF o).resourceExhausted = false by with_unfolding_all rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨rBlk o, by with_unfolding_all rfl, ?_⟩
  rw [show (rB o).instruction = 1 by with_unfolding_all rfl]
  exact ⟨rfl, r7v, rB o, rXs o, by with_unfolding_all rfl,
    ⟨rfl, ⟨⟨by with_unfolding_all rfl, fun _ => by with_unfolding_all rfl⟩, ⟨(fun h => nomatch h),
      by with_unfolding_all rfl, ⟨by with_unfolding_all rfl, fun h => nomatch h⟩⟩⟩⟩, rfl⟩

theorem rWF0 : (rMem o).StateWF (language := pLanguage) (rQ0 o) := Memory.StateWF.initial (rProgRel0 o).1
theorem rWF0' : (rRV o).metaView.StateWF (language := pLanguage) (rQ0 o) := Memory.StateWF.initial (rInitial o).1
theorem rWFB : (rMem o).StateWF (language := pLanguage) (rB o) := rWF_step o (rWF0 o) (rMB o)
theorem rWFF : (rMem o).StateWF (language := pLanguage) (rF o) := rWF_step o (rWFB o) (rMX o)

theorem rRes0' : ResidentHandles (language := pLanguage) (rRV o).metaView (rQ0 o) :=
  ResidentHandles.initial ⟨rfl, rfl, rfl⟩

/-- **`begin x` stutters** (virtual). -/
theorem rBeginX {rho stk} (hPR : ProgRel (language := pLanguage) (rMem o) (rSSA o) (rP o) rho [] [] stk (rQ0 o) (rQ0 o)) :
    LiftStep (language := pLanguage) (rP o) stk (rQ0 o) (rQ0 o) ⟨.stutter, 0, 0⟩ :=
  begin_prog_target_step_safe (rP o) (rFormed o) hPR (mBlk := rBlk o) (by with_unfolding_all rfl)
    (orig := o) (x := ⟨1⟩) (by with_unfolding_all rfl) (rWF0 o) (rWF0' o) (rLayoutsWF o)
    (ResidentHandles.initial ⟨rfl, rfl, rfl⟩) (rRes0' o) ⟨_, Memory.step_iff_stepWith.mpr ⟨_, rMB o⟩⟩
    (by with_unfolding_all rfl)

/-- **`bind x := 7` stutters** (a literal: no load, `pre = 0`). -/
theorem rBind {rho stk} (hPR : ProgRel (language := pLanguage) (rMem o) (rSSA o) (rP o) rho [] [] stk (rB o) (rQ0 o)) :
    LiftStep (language := pLanguage) (rP o) stk (rB o) (rQ0 o) ⟨.stutter, 0, 0⟩ :=
  bindAssign_prog_target_step_safe (rP o) (rFormed o) hPR (mBlk := rBlk o)
    (by with_unfolding_all rfl) (Or.inl rfl) (orig := o) (by with_unfolding_all rfl) (rPP o)
    (rWFB o) (rWF0' o) (rLayoutsWF o) (rRes0' o)
    ⟨_, Memory.step_iff_stepWith.mpr ⟨_, rMX o⟩⟩ (by with_unfolding_all rfl)

/-- **The chain lands at the return.** Two source stutters; the target stays at its entry, which is
already at the lowered block's `ret 7`. -/
theorem rRelF : ∃ rho, ProgRel (language := pLanguage) (rMem o) (rSSA o) (rP o) rho [] [] [] (rF o) (rQ0 o) := by
  obtain ⟨rhoB, hB⟩ := (rBeginX o (rProgRel0 o).2).stutter_land (language := pLanguage)
    (Q := (rSSA o).Forced) (rLayoutsWF o) (rWF0 o).matSized (.refl _) (rMB o)
  exact (rBind o hB).stutter_land (language := pLanguage) (Q := (rSSA o).Forced) (rLayoutsWF o)
    (rWFB o).matSized (.refl _) (rMX o)

/-- **The observed return agrees.** The source at the return observes the return of `7` (by
computation), and the register view at the related state observes the same outcome
(`terminalObservation_returned_agree`). -/
theorem rObs : ∃ status,
    (rMem o).terminalObservation (language := pLanguage) (rF o) = some (.returned status ByteArray.empty) ∧
      (rRV o).terminalObservation (language := pLanguage) (rQ0 o) = some (.returned status ByteArray.empty) := by
  obtain ⟨status, hObs⟩ : ∃ status, (rMem o).terminalObservation (language := pLanguage) (rF o) =
      some (.returned status ByteArray.empty) := ⟨_, by with_unfolding_all rfl⟩
  refine ⟨status, hObs, ?_⟩
  obtain ⟨rho, hR⟩ := rRelF o
  exact terminalObservation_returned_agree (rP o) (rFormed o) hR (srcM := rBlk o) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl ⟨rfl, rfl, show (⟨1⟩ : PlaceId) ∈ [⟨1⟩] from List.mem_singleton.mpr rfl,
    show (⟨1⟩ : PlaceId) ∈ [⟨1⟩] from List.mem_singleton.mpr rfl, rfl⟩ (rWFF o) (rWF0' o) hObs

end RetWitness
end Concrete.Memory.SSARenamingSpike
