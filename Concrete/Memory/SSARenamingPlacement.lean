import Concrete.Memory.SSARenaming
import Concrete.Memory.Execution

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

def atPoint (q : (MemoryRegisters language profile)) (block : BlockId) (instruction : Nat) : (MemoryRegisters language profile) :=
  {q with block, instruction}

/-- Placement and writes consult frame metadata but do not consult CFG bodies
or the program counter. -/
structure PlacementMetadata (source target : Memory lang profile)
    (scope : FnId → PlaceId → Prop) : Prop where
  types : ∀ fn root, scope fn root → source.rootType fn root = target.rootType fn root
  classes : ∀ fn root, scope fn root → source.classAt fn root = target.classAt fn root
  layouts : source.layouts = target.layouts
  mutable : ∀ fn root, scope fn root →
    ((AList.lookup source.mutableLocals fn).getD []).contains root =
      ((AList.lookup target.mutableLocals fn).getD []).contains root
  declarations : source.declarations = target.declarations

variable {scope : FnId → PlaceId → Prop}

private theorem PlacementMetadata.layoutAt {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (fn root) : m.layoutAt fn root = s.layoutAt fn root := by
  unfold Memory.layoutAt
  rw [h.layouts]

private theorem PlacementMetadata.validPlace {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (tracked : scope q.frame dst.logical.root) :
    m.validPlace q dst = s.validPlace (atPoint q block pc) dst := by
  unfold Memory.validPlace
  rw [h.classes _ _ tracked, h.types _ _ tracked]
  rfl

private theorem PlacementMetadata.zeroRoot {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (fn root) : m.zeroRoot fn root = s.zeroRoot fn root := by
  unfold Memory.zeroRoot
  rw [h.layoutAt]

private theorem PlacementMetadata.rangeAt {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : Place _ ty) :
    m.rangeAt q dst = s.rangeAt (atPoint q block pc) dst := by
  unfold Memory.rangeAt
  rw [h.layoutAt]
  rfl

private theorem PlacementMetadata.loadBacking {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (ceiling) (tracked : scope q.frame dst.logical.root) :
    m.loadBacking q dst ceiling = s.loadBacking (atPoint q block pc) dst ceiling := by
  unfold Memory.loadBacking
  rw [h.validPlace q block pc dst tracked]
  change (if _ then none else _) = _
  simp only [atPoint, h.zeroRoot]
  unfold Memory.loadMaterialized
  rw [h.rangeAt q block pc]
  rfl

theorem PlacementMetadata.loadValue {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (ceiling) (tracked : scope q.frame dst.logical.root) :
    m.loadValue q dst ceiling = s.loadValue (atPoint q block pc) dst ceiling := by
  unfold Memory.loadValue
  rw [h.loadBacking q block pc dst ceiling tracked]
  rfl

theorem loadValue_advance {m : Memory lang profile} (q : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace _ ty) :
    m.loadValue q.advance place = m.loadValue q place :=
  (PlacementMetadata.loadValue (m := m) (s := m) (scope := fun _ _ => True)
    ⟨fun _ _ _ => rfl, fun _ _ _ => rfl, rfl, fun _ _ _ => rfl, rfl⟩
    q q.block (q.instruction + 1) place _ trivial).symm

private theorem PlacementMetadata.discardRemainder {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (copy ceiling) (tracked : scope q.frame dst.logical.root) :
    m.discardRemainder q dst copy ceiling =
      s.discardRemainder (atPoint q block pc) dst copy ceiling := by
  unfold Memory.discardRemainder
  rw [h.loadBacking q block pc dst ceiling tracked, h.declarations]
  rfl

private theorem PlacementMetadata.mayInitialize {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (ceiling) (tracked : scope q.frame dst.logical.root) :
    m.mayInitialize q dst ceiling = s.mayInitialize (atPoint q block pc) dst ceiling := by
  unfold Memory.mayInitialize
  rw [h.discardRemainder q block pc dst _ _ tracked]
  rfl

private theorem PlacementMetadata.ownerView {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    (root : PlaceId) (ty : language.operands.Ty) (status) (tracked : scope q.frame root) :
    m.ownerView q root ty status = s.ownerView (atPoint q block pc) root ty status := by
  unfold Memory.ownerView
  rw [h.mutable _ _ tracked]
  rfl

theorem PlacementMetadata.readValue {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : MemoryRegisters language profile) (block pc)
    {ty : language.operands.Ty} (read : MemoryRead _ lang.literal ty)
    (tracked : match read with | .literal _ => True | .copy p | .move p => scope q.frame p.logical.root) :
    (m.readValue q read).map (fun (v, next) => (v, atPoint next block pc)) =
      s.readValue (atPoint q block pc) read := by
  cases read with
  | literal lit =>
    rw [Memory.readLiteral_eq, Memory.readLiteral_eq, Option.map_map]
    rfl
  | copy place =>
    simp only [Memory.readValue]
    rw [h.ownerView q block pc _ _ _ tracked, h.loadValue q block pc place _ tracked]
    split
    · rfl
    · cases s.loadValue (atPoint q block pc) place <;> rfl
  | move place =>
    simp only [Memory.readValue]
    rw [h.ownerView q block pc _ _ _ tracked, h.loadValue q block pc place _ tracked]
    cases Own.move (s.ownerView (atPoint q block pc) place.logical.root ty .owned).1
        (s.ownerView (atPoint q block pc) place.logical.root ty .owned).2 <;>
      cases s.loadValue (atPoint q block pc) place <;> first | rfl | split <;> rfl

private theorem PlacementMetadata.authorizeWrite {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (ceiling) (tracked : scope q.frame dst.logical.root) :
    m.authorizeWrite q dst ceiling = s.authorizeWrite (atPoint q block pc) dst ceiling := by
  unfold Memory.authorizeWrite Memory.writeOwnerView
  rw [h.discardRemainder q block pc dst _ _ tracked, h.discardRemainder q block pc dst _ _ tracked, h.ownerView q block pc _ _ _ tracked]
  rfl

private theorem PlacementMetadata.writeValue {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (value : language.operands.Val) (ceiling)
    (tracked : scope q.frame dst.logical.root) :
    (m.writeValue q dst value ceiling).map (fun n => atPoint n block pc) =
      s.writeValue (atPoint q block pc) dst value ceiling := by
  unfold Memory.writeValue
  dsimp only
  rw [h.mayInitialize q block pc dst ceiling tracked]
  have live : (atPoint q block pc).live = q.live := rfl
  rw [live]
  by_cases allowed : (!q.live.contains dst.logical.root ||
      !s.mayInitialize (atPoint q block pc) dst ceiling) = true
  · simp only [allowed, ite_true, Option.map_none]
  · simp only [allowed]
    rw [h.authorizeWrite q block pc dst ceiling tracked]
    cases auth : s.authorizeWrite (atPoint q block pc) dst ceiling with
    | none => rfl
    | some owners =>
      let wrote := Memory.markWritten q dst owners
      have moved : Memory.markWritten (atPoint q block pc) dst owners = atPoint wrote block pc := rfl
      simp only [bind, Option.bind, moved]
      have fr : (atPoint wrote block pc).frame = (Memory.markWritten q dst owners).frame := rfl
      have vv : (atPoint wrote block pc).virtualValues = (Memory.markWritten q dst owners).virtualValues := rfl
      have zv : (atPoint wrote block pc).zeroValues = (Memory.markWritten q dst owners).zeroValues := rfl
      have heap : (atPoint wrote block pc).bytes = (Memory.markWritten q dst owners).bytes := rfl
      cases storage : dst.storage
      · simp only [vv, Bool.false_eq_true, ite_false]
        cases Memory.replaceLocal (language := language) (Memory.markWritten q dst owners).virtualValues dst.logical value <;> rfl
      · simp only [fr, h.zeroRoot, zv, heap, Bool.false_eq_true, ite_false]
        by_cases zero : s.zeroRoot (Memory.markWritten q dst owners).frame dst.logical.root = true
        · simp only [zero, ite_true]
          cases Memory.replaceLocal (language := language) (Memory.markWritten q dst owners).zeroValues dst.logical value <;> rfl
        · simp only [zero]
          rw [h.rangeAt (Memory.markWritten q dst owners) block pc]
          change Option.map _ (Option.bind (s.rangeAt (atPoint wrote block pc) dst.logical) _) = _
          cases s.rangeAt (atPoint wrote block pc) dst.logical with
          | none => rfl
          | some range =>
            cases Memory.byteRuns (language := language) profile.memoryTarget ty value with
            | none => rfl
            | some runs =>
              dsimp only [Option.bind]
              cases Memory.storeRuns profile.memoryTarget ceiling range runs (Memory.markWritten q dst owners).bytes <;> rfl


theorem writesPoint {m : Memory lang profile} {q n : (MemoryRegisters language profile)} {ty : language.operands.Ty}
    {dst : MemoryPlace _ ty} {value ceiling} (tick : m.Writes q dst value n ceiling) :
    n.block = q.block ∧ n.instruction = q.instruction ∧ n.frame = q.frame ∧ n.callers = q.callers ∧
      n.effects = q.effects ∧ n.resourceExhausted = q.resourceExhausted := by
  have write := tick.2.2.1
  unfold Memory.writeValue at write
  dsimp only at write
  split at write
  · cases write
  cases auth : m.authorizeWrite q dst ceiling with
  | none => rw [auth] at write; cases write
  | some own =>
    rw [auth] at write
    simp only [bind, Option.bind] at write
    split at write
    · cases z : Memory.replaceLocal (language := language) (Memory.markWritten q dst own).virtualValues dst.logical value <;> rw [z] at write
      · cases write
      · cases Option.some.inj write
        exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
    · split at write
      · cases z : Memory.replaceLocal (language := language) (Memory.markWritten q dst own).zeroValues dst.logical value <;> rw [z] at write
        · cases write
        · cases Option.some.inj write
          exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
      · cases range : m.rangeAt (Memory.markWritten q dst own) dst.logical <;> rw [range] at write
        · cases write
        · rename_i physical
          dsimp only at write
          cases valueRuns : Memory.byteRuns (language := language) profile.memoryTarget ty value <;> rw [valueRuns] at write
          · cases write
          · rename_i runs
            dsimp only at write
            cases store : Memory.storeRuns profile.memoryTarget ceiling physical runs (Memory.markWritten q dst own).bytes <;> rw [store] at write
            · cases write
            · cases Option.some.inj write
              exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩

theorem PlacementMetadata.writes {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    {q n : (MemoryRegisters language profile)} {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {value} {ceiling}
    (tick : m.Writes q dst value n ceiling) (block pc)
    (tracked : scope q.frame dst.logical.root) :
    s.Writes (atPoint q block pc) dst value (atPoint n block pc) ceiling := by
  have sameFrame : n.frame = q.frame := (writesPoint tick).2.2.1
  obtain ⟨⟨valid, copy⟩, layout, write, load, backing⟩ := tick
  refine ⟨⟨(h.validPlace q block pc dst tracked).symm ▸ valid, copy⟩, ?_, ?_, ?_, ?_⟩
  · intro materialized
    obtain ⟨l, found, size⟩ := layout materialized
    exact ⟨l, (h.layoutAt _ _).symm ▸ found, size⟩
  · rw [← h.writeValue q block pc dst value ceiling tracked, write]
    rfl
  · rw [← h.loadValue n block pc dst ceiling (sameFrame.symm ▸ tracked)]
    exact load
  · intro materialized
    rcases backing materialized with zero | ⟨range, runs, loc, bytes, nonempty, extent⟩
    · exact .inl ((h.zeroRoot _ _).symm ▸ zero)
    · exact .inr ⟨range, runs, (h.rangeAt n block pc dst.logical).symm ▸ loc, bytes, nonempty, extent⟩

theorem PlacementMetadata.begins {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    {q n : (MemoryRegisters language profile)} {root ceiling} (tick : m.Begins q root n ceiling) (block pc)
    (tracked : scope q.frame root) :
    s.Begins (atPoint q block pc) root (atPoint n block pc) ceiling := by
  obtain ⟨fresh, ⟨cls, rfl⟩ | ⟨cls, layout, found, zero | alloc⟩⟩ := tick
  · exact ⟨fresh, .inl ⟨(h.classes _ _ tracked).symm ▸ cls, rfl⟩⟩
  · obtain ⟨size, rfl⟩ := zero
    exact ⟨fresh, .inr ⟨(h.classes _ _ tracked).symm ▸ cls, layout, (h.layoutAt _ _).symm ▸ found, .inl ⟨size, rfl⟩⟩⟩
  · obtain ⟨size, space, base, id, bytes, placed, rfl⟩ := alloc
    exact ⟨fresh, .inr ⟨(h.classes _ _ tracked).symm ▸ cls, layout, (h.layoutAt _ _).symm ▸ found,
      .inr ⟨size, space, base, id, bytes, placed, rfl⟩⟩⟩

theorem PlacementMetadata.symm {m s : Memory lang profile} (h : PlacementMetadata m s scope) :
    PlacementMetadata s m scope :=
  ⟨fun fn root tracked => (h.types fn root tracked).symm,
    fun fn root tracked => (h.classes fn root tracked).symm, h.layouts.symm,
    fun fn root tracked => (h.mutable fn root tracked).symm, h.declarations.symm⟩

private theorem PlacementMetadata.freshLayoutsFrom {m s : Memory lang profile}
    (h : PlacementMetadata m s (fun _ _ => True)) (fn : FnId) (live roots : List PlaceId) :
    m.freshLayoutsFrom fn live roots = s.freshLayoutsFrom fn live roots := by
  induction roots generalizing live with
  | nil => rfl
  | cons root rest ih =>
    simp only [Memory.freshLayoutsFrom, h.classes _ _ trivial, h.layoutAt, ih]

theorem PlacementMetadata.fits {m s : Memory lang profile} (h : PlacementMetadata m s (fun _ _ => True))
    (q : (MemoryRegisters language profile)) (block pc) (params : List (Sigma (MemoryPlace language.operands.Ty))) :
    m.ParamSpaceFits params q ↔ s.ParamSpaceFits params (atPoint q block pc) := by
  unfold Memory.ParamSpaceFits Memory.freshLayouts
  rw [h.freshLayoutsFrom]
  rfl

theorem PlacementMetadata.writeParams {m s : Memory lang profile} (h : PlacementMetadata m s (fun _ _ => True))
    {params values} {q n : (MemoryRegisters language profile)} {mode ceiling} (tick : m.WriteParams params values q n mode ceiling)
    (block pc) : s.WriteParams params values (atPoint q block pc) (atPoint n block pc) mode ceiling := by
  induction tick with
  | nil => exact .nil _
  | @cons ty p params value values start opened saved n mode ceiling beginTick writeTick _ ih =>
    refine .cons ?_ (h.writes writeTick block pc trivial) ih
    change (if start.live.contains p.logical.root then atPoint opened block pc = atPoint start block pc
      else s.Begins (atPoint start block pc) p.logical.root (atPoint opened block pc) ceiling)
    by_cases live : start.live.contains p.logical.root = true
    · simp only [live, ite_true] at beginTick ⊢
      exact congrArg (fun q => atPoint q block pc) beginTick
    · simp only [live] at beginTick ⊢
      exact h.begins beginTick block pc trivial
  | exhausted absent =>
    exact .exhausted (fun fit => absent ((h.fits _ block pc _).mpr fit))

private theorem PlacementMetadata.resident {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    (q : (MemoryRegisters language profile)) (block pc) (root : PlaceId) (range : Hybrid.Range) :
    m.resident q root range = s.resident (atPoint q block pc) root range := by
  unfold Memory.resident
  rw [h.layoutAt]
  rfl

theorem PlacementMetadata.checkpoint {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    (q : (MemoryRegisters language profile)) (block pc ceiling) :
    m.TransferCheckpoint q ceiling ↔ s.TransferCheckpoint (atPoint q block pc) ceiling := by
  unfold Memory.TransferCheckpoint
  simp only [h.resident q block pc]
  rfl

private theorem PlacementMetadata.ceiling {m s : Memory lang profile} (h : PlacementMetadata m s (fun _ _ => True))
    (q : (MemoryRegisters language profile)) (block pc) (roots : List PlaceId) :
    m.transferCeiling q roots = s.transferCeiling (atPoint q block pc) roots := by
  unfold Memory.transferCeiling Memory.freshLayouts
  rw [h.freshLayoutsFrom]
  rfl

theorem PlacementMetadata.paramOutcome {m s : Memory lang profile} (h : PlacementMetadata m s (fun _ _ => True))
    {params values} {q n : (MemoryRegisters language profile)} {mode} (tick : m.ParamOutcome params values q n mode)
    (block pc) : s.ParamOutcome params values (atPoint q block pc) (atPoint n block pc) mode := by
  cases mode
  · exact h.writeParams tick block pc
  · obtain ⟨failed, ⟨fits, next, path⟩, unavailable⟩ := tick
    refine ⟨h.writeParams failed block pc, ⟨?_, atPoint next block pc, ?_⟩,
      fun existsSpace => unavailable ((h.fits _ block pc _).mpr existsSpace)⟩
    · rw [← h.ceiling]
      exact (h.checkpoint q block pc _).mp fits
    · rw [← h.ceiling]
      exact h.writeParams path block pc

theorem beginsPoint {m : Memory lang profile} {q n : (MemoryRegisters language profile)} {root ceiling}
    (tick : m.Begins q root n ceiling) :
    n.block = q.block ∧ n.instruction = q.instruction ∧ n.frame = q.frame ∧ n.callers = q.callers ∧
      n.effects = q.effects ∧ n.resourceExhausted = q.resourceExhausted := by
  rcases tick.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩

theorem writeParamsPoint {m : Memory lang profile} {q n : (MemoryRegisters language profile)} {params values mode ceiling}
    (step : m.WriteParams params values q n mode ceiling) :
    n.block = q.block ∧ n.instruction = q.instruction ∧ n.frame = q.frame ∧ n.callers = q.callers ∧
      n.effects = q.effects ∧ n.resourceExhausted = q.resourceExhausted := by
  induction step with
  | nil | exhausted => exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
  | @cons ty dst params value values before opened saved last mode ceiling start tick rest ih =>
    have startPoint : opened.block = before.block ∧ opened.instruction = before.instruction ∧
        opened.frame = before.frame ∧ opened.callers = before.callers ∧
        opened.effects = before.effects ∧ opened.resourceExhausted = before.resourceExhausted := by
      split at start
      · subst_vars
        exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
      · exact beginsPoint start
    obtain ⟨b, i, f, c, e, flag⟩ := startPoint
    obtain ⟨b', i', f', c', e', flag'⟩ := writesPoint tick
    exact ⟨ih.1.trans (b'.trans b), ih.2.1.trans (i'.trans i),
      ih.2.2.1.trans (f'.trans f), ih.2.2.2.1.trans (c'.trans c),
      ih.2.2.2.2.1.trans (e'.trans e), ih.2.2.2.2.2.trans (flag'.trans flag)⟩

theorem paramOutcomePoint {m : Memory lang profile} {q n : (MemoryRegisters language profile)} {params values mode}
    (tick : m.ParamOutcome params values q n mode) :
    n.block = q.block ∧ n.instruction = q.instruction ∧ n.frame = q.frame ∧ n.callers = q.callers ∧
      n.effects = q.effects ∧ n.resourceExhausted = q.resourceExhausted := by
  cases mode
  · exact writeParamsPoint tick
  · exact writeParamsPoint tick.1

theorem atPoint_twice (q : (MemoryRegisters language profile)) (b b' : BlockId) (i i' : Nat) :
    atPoint (atPoint q b i) b' i' = atPoint q b' i' := rfl

theorem atPoint_self (q : (MemoryRegisters language profile)) : atPoint q q.block q.instruction = q := by
  rcases q with ⟨⟨_, _, _, _, _, _, _, _, _, _⟩, _, _, _, _, _, _⟩
  rfl

theorem PlacementMetadata.begins_same {m s : Memory lang profile} (h : PlacementMetadata m s (fun _ _ => True))
    {q n : (MemoryRegisters language profile)} {root ceiling} (step : m.Begins q root n ceiling) :
    s.Begins q root n ceiling := by
  have ⟨blk, pc, _⟩ := beginsPoint step
  have tick := h.begins step q.block q.instruction trivial
  have same : atPoint n q.block q.instruction = n := by rw [← blk, ← pc, atPoint_self]
  simpa only [atPoint_self, same] using tick

theorem PlacementMetadata.beginExhausted_same {m s : Memory lang profile} (h : PlacementMetadata m s (fun _ _ => True))
    {q : (MemoryRegisters language profile)} {root} (tick : m.BeginExhausted q root) : s.BeginExhausted q root := by
  refine ⟨?_, fun ⟨next, normal⟩ => tick.unavailable ⟨next, h.symm.begins_same normal⟩⟩
  obtain ⟨next, widened⟩ := tick.valid
  have bound : m.transferCeiling q [root] = s.transferCeiling q [root] := by
    simpa only [atPoint_self] using h.ceiling q q.block q.instruction [root]
  exact ⟨next, bound ▸ h.begins_same widened⟩

theorem PlacementMetadata.canEnd {m s : Memory lang profile} (h : PlacementMetadata m s (fun _ _ => True))
    (q : (MemoryRegisters language profile)) (block pc) (root : PlaceId) :
    m.canEnd q root = s.canEnd (atPoint q block pc) root := by
  unfold Memory.canEnd Memory.endOwnerView
  simp only [h.types _ _ trivial, h.classes _ _ trivial, h.loadBacking q block pc _ _ trivial,
    h.ownerView q block pc _ _ _ trivial, h.declarations]
  rfl

theorem PlacementMetadata.canEnd_same {m s : Memory lang profile} (h : PlacementMetadata m s (fun _ _ => True))
    (q : (MemoryRegisters language profile)) (root : PlaceId) : m.canEnd q root = s.canEnd q root := by
  simpa only [atPoint_self] using h.canEnd q q.block q.instruction root

end Concrete.Memory.SSARenaming
