import Concrete.Memory.SSARenaming
import Concrete.Memory.Execution

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

theorem viewOutcome {rv : RegView lang profile} {q n : (MemoryRegisters language profile)} {mode : Bool}
    {body : List (MemoryViewOp lang)} {block : MemoryBlock lang}
    (fetched : rv.bodyAt q.frame q.block = some body)
    (metadata : rv.metaView.blockAt q = some block) :
    rv.StepOutcome q n mode ↔
      match body[q.instruction]? with
      | some op => rv.opStep q n op mode
      | none => q.instruction = body.length ∧ rv.metaView.ControlStep q n block.ending mode := by
  unfold RegView.StepOutcome
  constructor
  · rintro ⟨bs, blk, hb, hk, step⟩
    cases Option.some.inj (hb.symm.trans fetched)
    cases Option.some.inj (hk.symm.trans metadata)
    cases hi : body[q.instruction]? <;> simpa only [hi] using step
  · intro h
    refine ⟨body, block, fetched, metadata, ?_⟩
    cases hi : body[q.instruction]? <;> simpa only [hi] using h

theorem memoryOutcome {memory : Memory lang profile} {q n : (MemoryRegisters language profile)} {mode : Bool}
    {block : MemoryBlock lang} (found : memory.blockAt q = some block) :
    memory.StepOutcome q n mode ↔
      match block.body[q.instruction]? with
      | some op => memory.InstructionStepWith q n false false op.instruction mode
      | none => q.instruction = block.body.length ∧ memory.ControlStep q n block.ending mode := by
  unfold Memory.StepOutcome
  constructor
  · rintro ⟨blk, other, step⟩
    cases Option.some.inj (other.symm.trans found)
    cases hi : block.body[q.instruction]? <;> simpa only [hi] using step
  · intro step
    refine ⟨block, found, ?_⟩
    cases hi : block.body[q.instruction]? <;> simpa only [hi] using step

theorem memoryEndOutcome {memory : Memory lang profile} {q n : (MemoryRegisters language profile)} {mode : Bool}
    {block : MemoryBlock lang} (found : memory.blockAt q = some block)
    (pc : block.body[q.instruction]? = none) :
    memory.StepOutcome q n mode ↔
      q.instruction = block.body.length ∧ memory.ControlStep q n block.ending mode := by
  apply (memoryOutcome found).trans
  rw [pc]

/-- A field binding may change its destination, but it preserves the field and its type. -/
theorem BindingsRename.fields {before after : Rho language.operands.Ty lang.literal}
    {source target} (rename : BindingsRename before source target after) :
    source.map (fun b => (b.1, b.2.1)) = target.map (fun b => (b.1, b.2.1)) := by
  induction rename with
  | nil => rfl
  | cons _ _ ih => exact congrArg (List.cons _) ih

/-- The two reads have already been aligned by operand simulation. This lemma
aligns field extraction independently of how the destinations are written. -/
theorem BindingsRename.values {before after : Rho language.operands.Ty lang.literal}
    {source target} (rename : BindingsRename before source target after) (value : language.operands.Val) :
    source.mapM (fun b => language.field value [b.1]) =
      target.mapM (fun b => language.field value [b.1]) := by
  induction rename with
  | nil => rfl
  | cons _ _ ih =>
    simp only [List.mapM_cons, ih]

/-- Local backward simulation for destructure. Read alignment includes the
ownership effect of consuming the aggregate. Placement alignment compares
the entire batch, including rollback on allocation failure. -/
theorem destructure_step {source target : Memory lang profile} {p q q' : (MemoryRegisters language profile)}
    {ty : language.operands.Ty} {src : MemoryPlace _ ty} {aggregate : SSAAggregate _ ty}
    {fields bindings} {before readEnv after : Rho language.operands.Ty lang.literal}
    {base : Nat} {exhausting : Bool} {related : (MemoryRegisters language profile) → (MemoryRegisters language profile) → Prop}
    (_aggregate : AggregateRenames before src aggregate readEnv)
    (destinations : BindingsRename readEnv fields bindings after)
    (declarations : source.declarations = target.declarations)
    (read : ∀ v qt, target.readValue q
          (if language.operands.isCopy ty then .copy (match aggregate with
            | .register r => BIR.register base r
            | .materialized place => ⟨place, .materialized⟩)
          else .move (match aggregate with
            | .register r => BIR.register base r
            | .materialized place => ⟨place, .materialized⟩)) = some (v, qt) →
      ∃ pt, source.readValue p (if language.operands.isCopy ty then .copy src else .move src) =
        some (v, pt) ∧ related pt qt)
    (writes : ∀ values pt qt qs, related pt qt →
      target.ParamOutcome (bindings.map fun b => ⟨b.2.1, decodeDest base b.2.2⟩)
        values qt qs exhausting →
      ∃ ps, source.ParamOutcome (fields.map Prod.snd) values pt ps exhausting ∧
        related ps.advance qs.advance)
    (step : target.InstructionStepWith q q' false true
      (decodeInst base (.destructure aggregate bindings)) exhausting) :
    ∃ p', source.InstructionStep p p' false (.destructure src fields) exhausting ∧ related p' q' := by
  obtain ⟨value, qt, values, qs, hread, hfields, hvalues, hwrites, rfl⟩ := step
  obtain ⟨pt, hread', hrel⟩ := read value qt hread
  obtain ⟨ps, hwrites', hrel'⟩ := writes values pt qt qs hrel (by simpa only [List.map_map, Function.comp_def] using hwrites)
  refine ⟨ps.advance, ⟨value, pt, values, ps, hread', ?_, ?_, hwrites', rfl⟩, hrel'⟩
  · rw [declarations, destinations.fields]
    simpa only [List.map_map, Function.comp_def] using hfields
  · rw [destinations.values]
    simpa only [List.mapM_map, Function.comp_def] using hvalues

/-- Slice execution has no field projection, so a nonempty destructure
cannot extract the values required by its instruction step. -/
theorem slice_destructure_no_step {slice : Slice} {profile : Profile}
    {memory : Memory (sliceLoweringLanguage slice) profile}
    {q next : MemoryRegisters (sliceLanguage slice) profile} {ty : EarlyTy}
    {src : MemoryPlace EarlyTy ty} {bindings} {mode : Bool}
    (nonempty : bindings ≠ []) :
    ¬ memory.InstructionStep q next false (.destructure src bindings) mode := by
  rcases bindings with _ | ⟨binding, rest⟩
  · exact (nonempty rfl).elim
  · rintro ⟨value, _, fields, _, _, _, extracted, _, _⟩
    change (none : Option (List EarlyValue)) = some fields at extracted
    cases extracted

/-- Both destinations are written in sum-then-flag order. For an existing
overflow instruction the source already owns both slots, so the backward
placement obligation recovers the two source writes from the target batch. -/
theorem addWithOverflow_step {source target : Memory lang profile} {p q q' : (MemoryRegisters language profile)}
    {t : IntTy} {dst : MemoryPlace _ (lang.intTy t)} {flag : MemoryPlace _ lang.bool}
    {lhs rhs : MemoryRead _ lang.literal (lang.intTy t)} {dst' : SSADest _ (lang.intTy t)}
    {flag' : SSADest _ lang.bool} {lhs' rhs' : SSARead _ lang.literal (lang.intTy t)}
    {base : Nat} {related : (MemoryRegisters language profile) → (MemoryRegisters language profile) → Prop}
    (disjoint : placesDisjoint dst.logical flag.logical)
    (readLeft : ∀ v qt, target.readValue q (BIR.registerRead base lhs') = some (v, qt) →
      ∃ pt, source.readValue p lhs = some (v, pt) ∧ related pt qt)
    (readRight : ∀ pt qt v qu, related pt qt →
      target.readValue qt (BIR.registerRead base rhs') = some (v, qu) →
      ∃ pu, source.readValue pt rhs = some (v, pu) ∧ related pu qu)
    (writes : ∀ sum overflow pt qt qs, related pt qt →
      target.ParamOutcome [⟨_, decodeDest base dst'⟩, ⟨_, decodeDest base flag'⟩]
        [sum, overflow] qt qs false →
      ∃ pm ps, source.Writes pt dst sum pm ∧ source.Writes pm flag overflow ps ∧
        related ps.advance qs.advance)
    (step : target.InstructionStepWith q q' false true
      (decodeInst base (.addWithOverflow t dst' flag' lhs' rhs'))) :
    ∃ p', source.InstructionStep p p' false (.addWithOverflow t dst flag lhs rhs) ∧ related p' q' := by
  obtain ⟨intTy, boolTy, _, l, qt, r, qu, x, y, qs, hl, hr, hx, hy, hw, rfl⟩ := step
  obtain ⟨pt, hl', hrel⟩ := readLeft l qt hl
  obtain ⟨pu, hr', hrel'⟩ := readRight pt qt r qu hrel hr
  obtain ⟨pm, ps, hsum, hflag, next⟩ := writes _ _ pu qu qs hrel' hw
  exact ⟨ps.advance, ⟨intTy, boolTy, disjoint, l, pt, r, pu, x, y, ps,
    hl', hr', hx, hy, ⟨pm, hsum, hflag⟩, rfl⟩, next⟩

/-- An instruction or edge that writes only virtual roots has no allocation
choice. Each node supplies a successful write and its virtual class. -/
inductive VirtualWrites (m : Memory lang profile) :
    List (Sigma (MemoryPlace language.operands.Ty)) → List language.operands.Val → (MemoryRegisters language profile) → (MemoryRegisters language profile) → Prop where
  | nil (q : (MemoryRegisters language profile)) : VirtualWrites m [] [] q q
  | cons {ty} {dst : MemoryPlace language.operands.Ty ty} {dests v vs q opened saved last} :
      m.classAt (language := language) q.frame dst.logical.root = some .virtual →
      (if q.live.contains dst.logical.root then opened = q else
        m.Begins q dst.logical.root opened) →
      m.Writes opened dst v saved →
      VirtualWrites m dests vs saved last →
      VirtualWrites m (⟨ty, dst⟩ :: dests) (v :: vs) q last

private theorem virtualBeginUnique {m : Memory lang profile} {q a b : (MemoryRegisters language profile)} {root : PlaceId}
    (cls : m.classAt (language := language) q.frame root = some .virtual)
    (left : if q.live.contains root then a = q else m.Begins q root a)
    (right : if q.live.contains root then b = q else m.Begins q root b) : a = b := by
  by_cases live : q.live.contains root = true
  · simp only [live, ite_true] at left right
    exact left.trans right.symm
  · simp only [live] at left right
    rcases left.2 with ⟨_, left⟩ | ⟨bad, _⟩
    · rcases right.2 with ⟨_, right⟩ | ⟨bad, _⟩
      · exact left.trans right.symm
      · have impossible := cls.symm.trans bad
        cases impossible
    · have impossible := cls.symm.trans bad
      cases impossible

theorem VirtualWrites.fixed {m : Memory lang profile} {params values} {q last n : (MemoryRegisters language profile)}
    (path : VirtualWrites m params values q last) :
    m.WriteParams params values q n false ↔ n = last := by
  induction path generalizing n with
  | nil q =>
    constructor
    · intro h
      cases h
      rfl
    · rintro rfl
      exact .nil _
  | cons cls start write tail ih =>
    constructor
    · intro h
      cases h with
      | cons start' write' tail' =>
        cases virtualBeginUnique cls start start'
        cases Option.some.inj (write.2.2.1.symm.trans write'.2.2.1)
        exact ih.mp tail'
    · rintro rfl
      exact .cons start write (ih.mpr rfl)

theorem VirtualWrites.outcome {m : Memory lang profile} {params values} {q last n : (MemoryRegisters language profile)}
    {mode : Bool} (path : VirtualWrites m params values q last)
    (fits : m.ParamSpaceFits params q) :
    m.ParamOutcome params values q n mode ↔ mode = false ∧ n = last := by
  cases mode
  · exact path.fixed.trans (and_iff_right rfl).symm
  · exact ⟨fun h => (h.2.2 fits).elim, fun h => nomatch h.1⟩

end Concrete.Memory.SSARenaming
