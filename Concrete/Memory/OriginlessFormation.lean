import Concrete.Memory.ReferenceRegisters
import Concrete.Memory.ReferenceSSATables

/-! The origin-free lowering carries whole roots as block arguments. Its only
SSA definitions are fresh parameters, and each terminator reads its own block's
parameters or a literal that occurred in the source graph. -/
namespace Concrete.Memory.ReferenceSSA
open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {slice : Slice} {profile : Profile}
private abbrev Params := List (Sigma (SSAValue EarlyTy))
private abbrev MRead := Sigma (MemoryRead EarlyTy (Literal EarlyTy))
private abbrev R := Sigma (SSARead EarlyTy (Literal EarlyTy))
private abbrev SEdge := CFGEdge R

private def Good (slice : Slice) (ps : Params) (r : R) : Prop :=
  match r with
  | ⟨ty, .literal lit⟩ => ((EarlyLang slice).literal ty lit.encoding).isSome = true
  | ⟨ty, .value v⟩ => (⟨ty, v⟩ : Sigma (SSAValue EarlyTy)) ∈ ps

private def EnvGood (ps : Params) (env : EarlySSAEnv slice) : Prop :=
  ∀ root r, env root = some r → Good slice ps r

private theorem lookup_good {ps : Params} {env : EarlySSAEnv slice} (h : EnvGood ps env)
    {root ty r} (found : lookupTyped env root ty = some r) : Good slice ps ⟨ty,r⟩ :=
  h root _ (lookupTyped_eq_some_iff.mp found)

private theorem source_read {t : MemoryTerm (EarlyLowering slice)} {r : MRead}
    (h : r ∈ terminatorReads t) : r.2.formationOperand ∈ t.formationOperands := by
  cases t with
  | jump _ => exact List.mem_map_of_mem h
  | trap _ _ | invalid => cases h
  | branch test yes no =>
    rcases List.mem_cons.mp h with rfl | h
    · exact .head _
    · exact .tail _ (List.mem_map_of_mem (f := fun a : MRead => a.2.formationOperand) h)
  | ret opt =>
    cases opt with
    | none => cases h
    | some a => cases List.mem_singleton.mp h; exact .head _

private theorem whole_read_good {ps : Params} {env : EarlySSAEnv slice} {ls : LocalTypes EarlyTy} {ty}
    {r : MemoryRead EarlyTy (Literal EarlyTy) ty} {s}
    (h : EnvGood ps env) (valid : r.formationOperand.check (EarlyLang slice) ls = true)
    (found : wholeRootRead env r = some s) : Good slice ps ⟨ty,s⟩ := by
  cases r with
  | literal l => cases found; exact valid
  | copy p | move p => exact lookup_good h found

private theorem bind_good {ps : Params} {env : EarlySSAEnv slice} (he : EnvGood ps env)
    (params : List (Sigma (MemoryPlace EarlyTy))) {args : List R} (ha : ∀ r ∈ args, Good slice ps r) :
    EnvGood ps (bindWholeRoots env params args) := by
  induction params generalizing args env with
  | nil => exact he
  | cons p tail ih =>
    cases args with
    | nil => exact he
    | cons r rs =>
      apply ih (args := rs) (env := env.set p.2.logical.root r) ?_ (fun x h => ha x (.tail _ h))
      intro k read eq
      unfold SSAEnv.set at eq
      split at eq
      · cases eq; exact ha _ (.head _)
      · exact he _ _ eq

private theorem slots_good (slots : List (PlaceId × EarlyTy)) (ps : Params) :
    EnvGood ps (envFromSlots (slice := slice) slots ps) := by
  induction slots generalizing ps with
  | nil => exact fun _ _ h => nomatch h
  | cons x xs ih =>
    cases ps with
    | nil => exact fun _ _ h => nomatch h
    | cons v vs =>
      intro root r h
      simp only [envFromSlots, SSAEnv.set] at h
      split at h
      · cases h; exact List.mem_cons_self
      · have ok := ih vs root r h
        rcases r with ⟨t,lit | reg⟩
        · exact List.Mem.tail _ ok
        · exact ok

private theorem mapM_info {α β γ : Type} (f : α → Option β) (a : α → γ) (b : β → γ)
    (P : β → Prop) (xs : List α) {ys} (run : xs.mapM f = some ys)
    (one : ∀ x ∈ xs, ∀ y, f x = some y → a x = b y ∧ P y) :
    xs.map a = ys.map b ∧ ∀ y ∈ ys, P y := by
  induction xs generalizing ys with
  | nil => cases run; exact ⟨rfl, fun _ h => nomatch h⟩
  | cons x xs ih =>
    rw [List.mapM_cons] at run
    cases hx : f x with
    | none => simp [hx] at run
    | some y =>
      cases ht : xs.mapM f with
      | none => simp [hx, ht] at run
      | some rest =>
        simp [hx, ht] at run
        subst ys
        obtain ⟨eq, hys⟩ := ih ht (fun z hz => one z (.tail _ hz))
        obtain ⟨e, hy⟩ := one x (.head _) y hx
        exact ⟨by simp only [List.map_cons, eq, e], fun z hz => (List.mem_cons.mp hz).elim (fun h => h ▸ hy) (hys z)⟩

private theorem edge_good {graph : EarlyMemGraph slice} {ps : Params} {env : EarlySSAEnv slice}
    {ls : LocalTypes EarlyTy} {roots : List (PlaceId × EarlyTy)} {edge out}
    (he : EnvGood ps env) (inputs : ∀ a ∈ edge.arguments, a.2.formationOperand.check (EarlyLang slice) ls = true)
    (run : originlessEdge graph roots env edge = some out) :
    (∃ b ∈ graph.blocks.toList, out.target = ⟨b.id.id + 1⟩) ∧
    out.arguments.map Sigma.fst = roots.map Prod.snd ∧ ∀ r ∈ out.arguments, Good slice ps r := by
  simp only [originlessEdge, bind, Option.bind, pure] at run
  split at run <;> try contradiction
  rename_i block target
  dsimp only at run
  split at run <;> try contradiction
  rename_i args hargs
  dsimp only at run
  split at run <;> try contradiction
  rename_i forwards hf
  cases run
  obtain ⟨_, ag⟩ := mapM_info _ Sigma.fst Sigma.fst (Good slice ps) edge.arguments hargs (by
    intro r hr y h
    try dsimp only at h
    split at h <;> try contradiction
    rename_i v get
    try dsimp only at h
    cases h
    exact ⟨rfl, whole_read_good he (inputs r hr) get⟩)
  obtain ⟨types, good⟩ := mapM_info _ Prod.snd Sigma.fst (Good slice ps) roots hf (by
    rintro ⟨root,ty⟩ _ y h
    try dsimp only at h
    split at h <;> try contradiction
    rename_i v get
    try dsimp only at h
    cases h
    exact ⟨rfl, lookup_good (bind_good he block.params ag) get⟩)
  rw [← Array.find?_toList] at target
  have flag : (block.id == edge.target) = true := List.find?_some (p := fun x : EarlyMemBlock slice => x.id == edge.target) target
  have id := beq_iff_eq.mp flag
  exact ⟨⟨_, List.mem_of_find?_eq_some target, by rw [id]⟩, types.symm, good⟩

private abbrev EdgeGood (graph : EarlyMemGraph slice) (roots : List (PlaceId × EarlyTy))
    (sink e : SEdge) : Prop :=
  e = sink ∨ (∃ b ∈ graph.blocks.toList, e.target = ⟨b.id.id + 1⟩) ∧ e.arguments.map Sigma.fst = roots.map Prod.snd

private def ReturnOK (result : Option EarlyTy) : RegTerminator (EarlyLowering slice) → Prop
  | .ret val => val.map Sigma.fst = result
  | .invalid => False
  | _ => True

private theorem term_good {graph : EarlyMemGraph slice} {ps : Params} {env : EarlySSAEnv slice}
    {ls : LocalTypes EarlyTy} {roots : List (PlaceId × EarlyTy)} (sinkId : BlockId)
    (t : MemoryTerm (EarlyLowering slice)) {result : Option EarlyTy}
    (he : EnvGood ps env) (inputs : ∀ a ∈ terminatorReads t, a.2.formationOperand.check (EarlyLang slice) ls = true)
    (ret : match t with | .ret v => v.map Sigma.fst = result | .invalid => False | _ => True) :
    let sink : SEdge := ⟨sinkId, []⟩
    let out := RegTerminator.ofSSA (originlessTerm graph roots env sink t)
    (∀ edge ∈ out.successors, EdgeGood graph roots sink edge) ∧ ReturnOK result out ∧
      ∀ r ∈ out.reads, Good slice ps r := by
  let sink : SEdge := ⟨sinkId, []⟩
  have edge (e : CFGEdge MRead) (args : ∀ r ∈ e.arguments, r ∈ terminatorReads t) :
      let out := (originlessEdge graph roots env e).getD sink
      EdgeGood graph roots sink out ∧ ∀ r ∈ out.arguments, Good slice ps r := by
    cases h : originlessEdge graph roots env e with
    | none => exact ⟨.inl rfl, fun _ h => nomatch h⟩
    | some out =>
      obtain ⟨target, types, good⟩ := edge_good he (fun r hm => inputs r (args r hm)) h
      exact ⟨.inr ⟨target, types⟩, good⟩
  have stuck : (∀ e ∈ [sink], EdgeGood graph roots sink e) ∧ True ∧ ∀ r ∈ sink.arguments, Good slice ps r :=
    ⟨fun _ h => .inl (List.mem_singleton.mp h), trivial, fun _ h => nomatch h⟩
  cases t with
  | jump e =>
    obtain ⟨dst, rs⟩ := edge e (fun _ h => h)
    exact ⟨fun _ h => List.mem_singleton.mp h ▸ dst, trivial, rs⟩
  | branch test yes no =>
    obtain ⟨left, ly⟩ := edge yes (fun r h => .tail _ (List.mem_append_left _ h))
    obtain ⟨right, rn⟩ := edge no (fun r h => .tail _ (List.mem_append_right _ h))
    simp only [originlessTerm]
    cases h : wholeRootRead env test with
    | none => exact stuck
    | some cond =>
      refine ⟨?_, trivial, ?_⟩
      · intro e hm
        rcases List.mem_cons.mp hm with rfl | last
        · exact left
        · cases List.mem_singleton.mp last; exact right
      · intro r hm
        rcases List.mem_cons.mp hm with rfl | more
        · exact whole_read_good he (inputs _ (.head _)) h
        · exact (List.mem_append.mp more).elim (ly r) (rn r)
  | ret opt =>
    cases opt with
    | none => exact ⟨nofun, ret, nofun⟩
    | some p =>
      simp only [originlessTerm]
      cases h : wholeRootRead env p.2 with
      | none => exact stuck
      | some v =>
        exact ⟨nofun, ret, fun r hr => List.mem_singleton.mp hr ▸ whole_read_good he (inputs _ (.head _)) h⟩
  | invalid | trap _ _ => exact stuck

end Concrete.Memory.ReferenceSSA
