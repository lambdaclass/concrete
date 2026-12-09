import Concrete.SSA.ZSTErasure
import Concrete.BIR.Build

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

/-- The number of retained operations strictly before the source instruction pointer. -/
def projectedPC {Op : Type} (kept : Op → Bool) (body : List Op) (pc : Nat) : Nat :=
  ((body.take pc).filter kept).length

private theorem filter_drop_projectedPC {Op : Type} (kept : Op → Bool)
    (body : List Op) (pc : Nat) :
    (body.filter kept).drop (projectedPC kept body pc) = (body.drop pc).filter kept := by
  have decomposition := congrArg (List.filter kept) (List.take_append_drop pc body)
  rw [List.filter_append] at decomposition
  unfold projectedPC
  rw [← decomposition, List.drop_left]

/-- Fetch the same retained operation after translating the instruction pointer. -/
theorem fetch_projectedPC {Op : Type} {kept : Op → Bool} {body : List Op} {pc : Nat} {op : Op}
    (fetched : body[pc]? = some op) (retained : kept op = true) :
    (body.filter kept)[projectedPC kept body pc]? = some op := by
  have dropped : (body.drop pc)[0]? = some op := by simpa [List.getElem?_drop] using fetched
  have filtered := congrArg (fun ops : List Op => ops[0]?) (filter_drop_projectedPC kept body pc)
  rw [List.getElem?_drop, Nat.add_zero] at filtered
  cases suffix : body.drop pc with
  | nil => simp [suffix] at dropped
  | cons head rest =>
    simp [suffix] at dropped
    subst head
    simpa [suffix, retained] using filtered

/-- Stepping a retained instruction advances both PCs; an erased instruction advances only the
source PC. The premise is the actual source fetch. -/
theorem projectedPC_advance {Op : Type} {kept : Op → Bool} {body : List Op} {pc : Nat} {op : Op}
    (fetched : body[pc]? = some op) :
    projectedPC kept body (pc + 1) =
      projectedPC kept body pc + (if kept op then 1 else 0) := by
  have within : pc < body.length := List.getElem?_eq_some_iff.mp fetched |>.choose
  unfold projectedPC
  rw [List.take_succ_eq_append_getElem within, List.filter_append, List.length_append]
  have eq : body[pc] = op := (List.getElem?_eq_some_iff.mp fetched).choose_spec
  rw [eq]
  cases selected : kept op <;> simp [selected]

/-- A source terminator translates to the end of the retained body. -/
theorem projectedPC_end {Op : Type} (kept : Op → Bool) (body : List Op) :
    projectedPC kept body body.length = (body.filter kept).length := by
  simp [projectedPC]

/-- Each skipped operation decreases the finite stuttering measure. -/
theorem skipped_measure_decreases {Op : Type} {body : List Op} {pc : Nat} {op : Op}
    (fetched : body[pc]? = some op) : body.length - (pc + 1) < body.length - pc := by
  have within : pc < body.length := List.getElem?_eq_some_iff.mp fetched |>.choose
  omega




private theorem zstReplay_append {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} (env : Declarations)
    (ty : language.operands.Ty) (component : ZSTComponent) (state : ZSTTypestate)
    (leading suffix : List (SSAOp lang)) :
    zstReplay language env ty component state (leading ++ suffix) =
      (zstReplay language env ty component state leading).bind
        (fun middle => zstReplay language env ty component middle suffix) := by
  exact List.foldlM_append

/-- Extract the typestate before an actual fetched operation from the replay of its block. -/
private theorem replay_at_fetch {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {env : Declarations} {ty : language.operands.Ty} {component : ZSTComponent}
    {initial final : ZSTTypestate} {body : List (SSAOp lang)} {pc : Nat} {op : SSAOp lang}
    (replayed : zstReplay language env ty component initial body = some final)
    (fetched : body[pc]? = some op) :
    ∃ before after,
      zstReplay language env ty component initial (body.take pc) = some before ∧
      zstStep language env ty component before op = some after ∧
      zstReplay language env ty component after (body.drop (pc + 1)) = some final := by
  have fetchSuffix : (body.drop pc)[0]? = some op := by simpa [List.getElem?_drop] using fetched
  have splitBody := List.take_append_drop pc body
  rw [← splitBody, zstReplay_append] at replayed
  cases dropped : body.drop pc with
  | nil => simp [dropped] at fetchSuffix
  | cons head suffix =>
    simp [dropped] at fetchSuffix
    subst head
    have nextSuffix : body.drop (pc + 1) = suffix := by
      simpa using congrArg (List.drop 1) dropped
    rw [nextSuffix]
    cases first : zstReplay language env ty component initial (body.take pc) with
    | none => simp [first] at replayed
    | some before =>
      simp only [first, dropped, Option.bind_some] at replayed
      change (zstStep language env ty component before op).bind
        (fun state => zstReplay language env ty component state suffix) = some final at replayed
      cases stepped : zstStep language env ty component before op with
      | none => simp [stepped] at replayed
      | some after =>
        exact ⟨before, after, rfl, stepped, by simpa [stepped] using replayed⟩




/-- A valid certificate supplies the typestate on both sides of a fetched instruction. -/
theorem certificate_replay_at_fetch {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {env : Declarations} {layouts}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang}
    {ty : language.operands.Ty} {component : ZSTComponent} {id : BlockId} {pc : Nat}
    {initial : ZSTTypestate} {op : SSAOp lang}
    (valid : ZSTComponentValidIn language env layouts locals graph ty component)
    (claimed : AList.lookup component.blockStates id = some initial)
    (fetched : (graph.blocks.toList.find? (·.id == id)).bind (fun b => b.body[pc]?) = some op) :
    ∃ block before after final,
      graph.blocks.toList.find? (·.id == id) = some block ∧
      zstReplay language env ty component initial (block.body.take pc) = some before ∧
      zstStep language env ty component before op = some after ∧
      zstReplay language env ty component after (block.body.drop (pc + 1)) = some final ∧
      zstTerminatorOk component final block.ending = true := by
  obtain ⟨block, found, final, replayed, ending⟩ := valid.2.2.2.2.2.2 id initial claimed
  rw [found, Option.bind_some] at fetched
  obtain ⟨before, after, leading, step, suffix⟩ := replay_at_fetch replayed fetched
  exact ⟨block, before, after, final, found, leading, step, suffix, ending⟩

theorem eraseBlock_fetch {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {certificate : List ZSTComponent} {fn : FnId}
    {block : Block (Sigma (SSAValue language.operands.Ty)) (SSAOp lang)
      (Terminator (Sigma (SSARead language.operands.Ty lang.literal))
        (SSARead language.operands.Ty lang.literal lang.bool))}
    {pc : Nat} {op : SSAOp lang} (fetched : block.body[pc]? = some op)
    (retained : owner certificate fn op = none) :
    (eraseBlock certificate fn block).body[
      projectedPC (fun operation => (owner certificate fn operation).isNone) block.body pc]? =
      some op :=
  fetch_projectedPC fetched (by simp [retained])

private theorem foldl_filter_add_le {α : Type} (weight : α → Nat) (kept : α → Bool)
    (rows : List α) (initial : Nat) :
    ((rows.filter kept).foldl (fun n row => n + weight row) initial) ≤
      rows.foldl (fun n row => n + weight row) initial := by
  have invariant (rest : List α) (a b : Nat) (le : a ≤ b) :
      (rest.filter kept).foldl (fun n row => n + weight row) a ≤
        rest.foldl (fun n row => n + weight row) b := by
    induction rest generalizing a b with
    | nil => exact le
    | cons row rest ih =>
      cases selected : kept row <;> simp only [List.filter_cons, selected, Bool.false_eq_true,
        ↓reduceIte, List.foldl_cons]
      · apply ih
        omega
      · exact ih _ _ (Nat.add_le_add_right le _)
  exact invariant rows initial initial (Nat.le_refl _)

private theorem foldl_compare {α β : Type} (left : Nat → α → Nat) (right : Nat → β → Nat)
    (project : β → α) (rows : List β) (a b : Nat) (ordered : a ≤ b)
    (tick : ∀ p q row, p ≤ q → left p (project row) ≤ right q row) :
    (rows.map project).foldl left a ≤ rows.foldl right b := by
  induction rows generalizing a b with
  | nil => exact ordered
  | cons row rows ih =>
    simp only [List.map_cons, List.foldl_cons]
    exact ih _ _ (tick _ _ _ ordered)

private def blockSlots {Ty T : Type} {lang : LoweringLanguage Ty} (slots : Nat)
    (block : Block (Sigma (SSAValue Ty)) (SSAOp lang) T) : Nat :=
  block.body.foldl (fun count op => count + op.slotCount) (slots + block.params.length)

private theorem blockSlots_mono {Ty T : Type} {lang : LoweringLanguage Ty}
    (block : Block (Sigma (SSAValue Ty)) (SSAOp lang) T) {a b : Nat} (le : a ≤ b) :
    blockSlots a block ≤ blockSlots b block := by
  unfold blockSlots
  induction block.body generalizing a b with
  | nil => exact Nat.add_le_add_right le _
  | cons op rest ih =>
    simp only [List.foldl_cons]
    have left : a + block.params.length + op.slotCount = a + op.slotCount + block.params.length := by omega
    have right : b + block.params.length + op.slotCount = b + op.slotCount + block.params.length := by omega
    rw [left, right]
    exact ih (Nat.add_le_add_right le _)

private theorem eraseBlock_slots_le {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    (certificate : List ZSTComponent) (fn : FnId)
    (block : Block (Sigma (SSAValue language.operands.Ty)) (SSAOp lang)
      (Terminator (Sigma (SSARead language.operands.Ty lang.literal))
        (SSARead language.operands.Ty lang.literal lang.bool)))
    {a b : Nat} (le : a ≤ b) :
    blockSlots a (eraseBlock certificate fn block) ≤ blockSlots b block := by
  apply Nat.le_trans _ (blockSlots_mono block le)
  exact foldl_filter_add_le SSAOp.slotCount (fun op => (owner certificate fn op).isNone)
    block.body (a + block.params.length)

/-- Erasure removes definitions and keeps all block parameters, so it cannot increase the charge
at the BIR builder's existing frame-slot boundary. -/
theorem erase_frameSlots_le {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (certificate : List ZSTComponent) (ir : SSA lang profile) :
    (erase certificate ir).frameSlots ≤ ir.frameSlots := by
  let project (row : FnId × (LocalTypes language.operands.Ty × SSAGraph lang)) :=
    let (fn, locals, graph) := row
    (fn, locals.filter (fun entry : PlaceId × language.operands.Ty =>
        !(erasedRoots certificate fn).contains entry.1),
      { graph with blocks := graph.blocks.map (eraseBlock certificate fn) })
  let count (largest : Nat) (row : FnId × (LocalTypes language.operands.Ty × SSAGraph lang)) :=
    max largest (row.2.2.blocks.foldl blockSlots 0)
  change (List.map project ir.functions).foldl count 0 ≤ ir.functions.foldl count 0
  apply foldl_compare count count project ir.functions 0 0 (Nat.le_refl _)
  rintro a b ⟨fn, locals, graph⟩ ordered
  dsimp only [count, project]
  have blocks : (graph.blocks.map (eraseBlock certificate fn)).foldl blockSlots 0 ≤
      graph.blocks.foldl blockSlots 0 := by
    simp only [← Array.foldl_toList, Array.toList_map]
    exact foldl_compare blockSlots blockSlots (eraseBlock certificate fn) graph.blocks.toList 0 0
      (Nat.le_refl _) (fun _ _ block le => eraseBlock_slots_le certificate fn block le)
  omega

/-- A released projection of an input within the BIR frame limit reaches the BIR builder's
formed output. The output and its well-formedness are obtained from the two producers. -/
theorem release_buildBIR {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {input output : SSA lang profile} {certificate : List ZSTComponent}
    {witness : Account}
    (released : release language input certificate = some (output, witness))
    (within : input.frameSlots ≤ profile.maxBIRSlots) :
    ∃ bir, Concrete.BIR.Build.build output = .ok bir ∧ bir.WF (language := language) := by
  obtain ⟨_, projected, formed, _⟩ := release_sound released
  have fits : output.frameSlots ≤ profile.maxBIRSlots := by
    rw [projected]
    exact Nat.le_trans (erase_frameSlots_le _ input) within
  obtain ⟨bir, built⟩ := Concrete.BIR.Build.build_ok_of_wf formed fits
  exact ⟨bir, built, (Concrete.BIR.Build.build_success formed built).1⟩

end Concrete.SSA.ZSTErasure
