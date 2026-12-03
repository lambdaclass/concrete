import Concrete.Memory.ReferenceRegisters
import Concrete.Memory.ReferenceSSATables
import Concrete.Memory.Lowering

/-! The origin-free lowering carries whole roots as block arguments. Its only
SSA definitions are fresh parameters, and each terminator reads its own block's
parameters or a literal that occurred in the source graph. -/
namespace Concrete.Memory.ReferenceSSA
open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {slice : Slice} {profile : Profile}
private abbrev Params := List (Sigma (LegacySSAValue EarlyTy))
private abbrev MRead := Sigma (MemoryRead EarlyTy (Literal EarlyTy))
private abbrev R := Sigma (LegacySSARead EarlyTy (Literal EarlyTy))
private abbrev SEdge := CFGEdge R

private def Good (slice : Slice) (ps : Params) (r : R) : Prop :=
  match r with
  | ⟨ty, .literal lit⟩ => ((EarlyLang slice).literal ty lit.encoding).isSome = true
  | ⟨ty, .value v⟩ => (⟨ty, v⟩ : Sigma (LegacySSAValue EarlyTy)) ∈ ps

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
      unfold LegacySSAEnv.set at eq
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
      simp only [envFromSlots, LegacySSAEnv.set] at h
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

private def ReturnOK (result : Option EarlyTy) : LegacyRegTerminator (EarlyLowering slice) → Prop
  | .ret val => val.map Sigma.fst = result
  | .invalid => False
  | _ => True

private def MemoryReturnOK (result : Option EarlyTy) : MemoryTerm (EarlyLowering slice) → Prop
  | .ret v => v.map Sigma.fst = result
  | .invalid => False
  | _ => True

private theorem term_good {graph : EarlyMemGraph slice} {ps : Params} {env : EarlySSAEnv slice}
    {ls : LocalTypes EarlyTy} {roots : List (PlaceId × EarlyTy)} (sinkId : BlockId)
    (t : MemoryTerm (EarlyLowering slice)) {result : Option EarlyTy}
    (he : EnvGood ps env) (inputs : ∀ a ∈ terminatorReads t, a.2.formationOperand.check (EarlyLang slice) ls = true)
    (ret : MemoryReturnOK (slice := slice) result t) :
    let sink : SEdge := ⟨sinkId, []⟩
    let out := LegacyRegTerminator.ofSSA (originlessTerm graph roots env sink t)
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

private theorem good_valid {ps : Params} {r : R} (good : Good slice ps r) {decls target}
    (params : ∀ p ∈ ps, typeValid (EarlyLang slice) decls target p.1 = true) :
    typeValid (EarlyLang slice) decls target r.1 = true := by
  obtain ⟨ty, rd⟩ := r
  cases rd with
  | value v => exact params ⟨ty,v⟩ good
  | literal l =>
    obtain ⟨v, hv⟩ := Option.isSome_iff_exists.mp good
    obtain ⟨sc, valid⟩ := slice_literal_scalar hv
    simp only [typeValid, valid, Option.isSome_some, Bool.true_or]

private theorem seeds_good {g : EarlyMemGraph slice} {ps : Params} {args : List R} (ls : LocalTypes EarlyTy)
    (entry : ∀ r ∈ args, Good slice ps r)
    (terms : ∀ b ∈ g.blocks.toList, ∀ r ∈ terminatorReads b.ending,
      r.2.formationOperand.check (EarlyLang slice) ls = true) :
    ∀ x ∈ originlessSeeds g ls args, Good slice ps x.2 := by
  intro x hx
  obtain ⟨⟨root,ty⟩, _, found⟩ := List.mem_filterMap.mp hx
  dsimp only at found
  obtain ⟨r, hr, rfl⟩ := Option.map_eq_some_iff.mp found
  rcases List.mem_append.mp (List.mem_of_find?_eq_some hr) with a | lit
  · exact entry r a
  · obtain ⟨⟨t,rd⟩, hm, eq⟩ := List.mem_filterMap.mp lit
    obtain ⟨b,hb,ht⟩ := List.mem_flatMap.mp hm
    cases rd <;> cases eq
    exact terms _ hb _ ht

private theorem good_scoped {ps : Params} {r : R} (h : Good slice ps r) : ReadIn (paramDefs ps) r.2 := by
  rcases r with ⟨ty, rd⟩
  cases rd with
  | literal _ => trivial
  | value v => exact List.mem_map_of_mem (f := fun p : Sigma (LegacySSAValue EarlyTy) => (p.2.id, p.1)) h

private theorem good_literal {ps : Params} {r : R} (h : Good slice ps r) :
    legacyReadLiteralOk (EarlyLang slice) (lang := EarlyLowering slice) r = true := by
  rcases r with ⟨ty, rd⟩
  cases rd with | literal _ => exact h | value _ => rfl

private theorem alloc_finish (types : List EarlyTy) (first : Nat) :
    (allocFreshParams types first).2 = first + types.length := by
  induction types generalizing first with
  | nil => rfl
  | cons t ts ih => simp only [allocFreshParams, ih, List.length_cons]; omega

private theorem alloc_ids (types : List EarlyTy) (first : Nat) :
    (paramDefs (allocFreshParams types first).1).map Prod.fst = List.range' first types.length := by
  induction types generalizing first with
  | nil => rfl
  | cons t ts ih => exact congrArg (first :: ·) (ih (first+1))

private theorem heads_ids (g : EarlyMemGraph slice) (roots : List (PlaceId × EarlyTy)) (first : Nat) (sink : SEdge)
    (blocks : List (EarlyMemBlock slice)) (index : Nat) :
    ((((blocks.zipIdx index).map (originlessHead g roots first sink)).flatMap allBlockDefs).map Prod.fst) =
      List.range' (first + index * roots.length) (blocks.length * roots.length) := by
  induction blocks generalizing index with
  | nil => simp
  | cons b bs ih =>
    simp only [List.zipIdx_cons, List.map_cons, List.flatMap_cons, List.map_append, ih, List.length_cons]
    change ((paramDefs (allocFreshParams (roots.map Prod.snd) _).1 ++ []).map Prod.fst ++ _) = _
    rw [List.append_nil, alloc_ids, List.length_map]
    simp only [Nat.add_mul, Nat.one_mul]
    rw [← Nat.add_assoc first, List.range'_append_1, Nat.add_comm roots.length]

private theorem sink_bound {blocks : List (EarlyMemBlock slice)} (initial : Nat) :
    initial ≤ blocks.foldl (fun n b => max n (b.id.id + 2)) initial ∧
    ∀ b ∈ blocks, b.id.id + 2 ≤ blocks.foldl (fun n b => max n (b.id.id + 2)) initial := by
  induction blocks generalizing initial with
  | nil => exact ⟨Nat.le_refl _, nofun⟩
  | cons b bs ih =>
    obtain ⟨bound, all⟩ := ih (max initial (b.id.id + 2))
    refine ⟨Nat.le_trans (Nat.le_max_left ..) bound, ?_⟩
    intro x hx
    rcases List.mem_cons.mp hx with rfl | h
    · exact Nat.le_trans (Nat.le_max_right ..) bound
    · exact all x h

private abbrev blockNorm (b : EarlySSABlock slice) :
    Block (Sigma (LegacySSAValue EarlyTy)) (LocatedOp (LegacySSAInst (EarlyLowering slice))) (LegacyRegTerminator (EarlyLowering slice)) :=
  ⟨b.id, b.params, b.body, LegacyRegTerminator.ofSSA b.ending, b.boundaryOrigins⟩

private theorem empty_formed {prog : LegacyNormalizedRegProgram (EarlyLowering slice) profile} {fn ls entry blocks sig}
    (loc : (List.map Prod.fst ls).Nodup ∧ ∀ p ∈ ls, typeValid (EarlyLang slice) prog.declarations profile.memoryTarget p.2 = true)
    (found : AList.lookup prog.signatures fn = some sig)
    (start : ∃ b ∈ blocks, b.id = entry ∧ b.params.map Sigma.fst = sig.parameters)
    (nodes : (blocks.map Block.id).Nodup) (unique : ((blocks.flatMap allBlockDefs).map Prod.fst).Nodup)
    (facts : ∀ b ∈ blocks, b.body = [] ∧
      (∀ p ∈ b.params, typeValid (EarlyLang slice) prog.declarations profile.memoryTarget p.1 = true) ∧
      (∀ e ∈ (LegacyRegTerminator.ofSSA b.ending).successors, ∃ target ∈ blocks, target.id = e.target ∧
        e.arguments.map Sigma.fst = target.params.map Sigma.fst) ∧
      ReturnOK sig.result (LegacyRegTerminator.ofSSA b.ending) ∧
      ∀ r ∈ (LegacyRegTerminator.ofSSA b.ending).reads, Good slice b.params r) :
    LegacyFunctionRegisterFormed (EarlyLang slice) prog fn ls (normalizedBlocks entry blocks) := by
  have scope := registerScope_of_blocks entry blocks nodes unique (by
    intro b hb
    obtain ⟨empty, _, _, _, reads⟩ := facts b hb
    constructor
    · rw [empty]; exact .nil _
    · intro r hr
      simpa [allBlockDefs, empty, bodyDefs] using good_scoped (reads _ hr))
  obtain ⟨eb, hm, key, types⟩ := start
  refine ⟨loc.1, loc.2, scope.nodes, sig, found, ⟨blockNorm eb, List.mem_map_of_mem hm, key, types⟩,
    scope.definitions, ?_, ?_⟩
  · intro d hd
    obtain ⟨b, hb, atb⟩ := List.mem_flatMap.mp hd
    obtain ⟨old, ho, rfl⟩ := List.mem_map.mp hb
    obtain ⟨empty, valid, _⟩ := facts old ho
    dsimp only at atb
    rw [empty] at atb
    rcases List.mem_append.mp atb with param | impossible
    · obtain ⟨p, member, rfl⟩ := List.mem_map.mp param
      exact valid p member
    · cases impossible
  · intro b hb
    obtain ⟨old, ho, rfl⟩ := List.mem_map.mp hb
    obtain ⟨empty, _, edges, ret, reads⟩ := facts old ho
    refine ⟨?_, ?_, fun r hr => good_literal (reads r hr), scope.endingUses _ hb, ?_⟩
    · intro e he
      obtain ⟨dest, hd, idEq, tys⟩ := edges e he
      exact ⟨blockNorm dest, List.mem_map_of_mem hd, idEq, tys⟩
    · dsimp only
      cases he : LegacyRegTerminator.ofSSA old.ending <;> simp only [he, ReturnOK] at ret ⊢ <;> exact ret
    · intro op hop
      change op ∈ old.body.zipIdx at hop
      rw [empty] at hop
      cases hop

private theorem normalized_successors (term : EarlySSATerm slice) :
    (LegacyRegTerminator.ofSSA term).successors = term.successors := by cases term <;> rfl

/-- Even with no location available for load/store instructions, direct root forwarding
produces a formed function at the declared signature. -/
theorem originlessGraph_formed {m : EarlyMem slice profile} (wf : m.HandoffWF (language := EarlyLang slice))
    {fn ls g} (hm : (fn, ls, g) ∈ m.functions) {entry : EarlyMemBlock slice}
    (lookup : g.blocks.find? (·.id == g.entry) = some entry)
    (prog : LegacyNormalizedRegProgram (EarlyLowering slice) profile)
    (decls : prog.declarations = m.declarations) (sigs : prog.signatures = m.signatures) :
    let out := originlessGraph g ls entry
    LegacyFunctionRegisterFormed (EarlyLang slice) prog fn (physicalLocals m.storage fn ls)
      (normalizedBlocks out.entry out.blocks.toList) := by
  obtain ⟨_, cfg, sig, found, ⟨original, ho, idEq, entryTypes⟩, signatures⟩ := wf.tablesWF.2.2.2.2.2.2 _ _ _ hm
  have atEntry := Concrete.Memory.findBlock_of_mem cfg.1 ho
  rw [idEq] at atEntry
  cases Option.some.inj (lookup.symm.trans atEntry)
  let ep := (allocFreshParams (entry.params.map Sigma.fst) 0).1
  let first := (allocFreshParams (entry.params.map Sigma.fst) 0).2
  let args : List R := ep.map fun p => ⟨p.1,.value p.2⟩
  let seeds := originlessSeeds g ls args
  let roots := seeds.map fun (p,r) => (p,r.1)
  let env := bindWholeRoots (slice := slice) (fun root => AList.lookup seeds root) entry.params args
  let values : List R := seeds.map fun (root, fallback) =>
    ⟨fallback.1, (lookupTyped env root fallback.1).getD fallback.2⟩
  let begin : EarlySSABlock slice := ⟨⟨0⟩, ep, [], .jump ⟨⟨g.entry.id+1⟩,values⟩, []⟩
  let sid : BlockId := ⟨g.blocks.toList.foldl (fun n b => max n (b.id.id+2)) 1⟩
  let sink : SEdge := ⟨sid, []⟩
  let heads := g.blocks.toList.zipIdx.map (originlessHead g roots first sink)
  let stop : EarlySSABlock slice := ⟨sid, [], [], .jump sink, []⟩
  let used := heads.any (fun b => b.ending.successors.any (·.target == sid))
  let exits := if used then [stop] else []
  let blocks := begin :: (heads ++ exits)
  have asGraph : (originlessGraph g ls entry).blocks.toList = blocks := List.toList_toArray ..
  dsimp only
  rw [asGraph]
  have entrySig : ep.map Sigma.fst = sig.parameters := (allocFreshParams_types ..).trans entryTypes
  have validParams : ∀ p ∈ ep, typeValid (EarlyLang slice) prog.declarations profile.memoryTarget p.1 = true := by
    intro p hp
    rw [decls]
    exact (wf.tablesFormed.signatureTypes _ (AList.lookup_mem found)).1 _ (entrySig ▸ List.mem_map_of_mem hp)
  have terms (b : EarlyMemBlock slice) (hb : b ∈ g.blocks.toList) (r : MRead) (hr : r ∈ terminatorReads b.ending) :=
    (wf.promotion.1 _ hm _ hb).2.2 _ (source_read hr)
  have argsGood : ∀ r ∈ args, Good slice ep r := by
    intro r hr
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hr
    exact hp
  have seedGood := seeds_good ls argsGood terms
  have rootsValid : ∀ t ∈ roots.map Prod.snd, typeValid (EarlyLang slice) prog.declarations profile.memoryTarget t = true := by
    intro t ht
    obtain ⟨x, hx, rfl⟩ := List.mem_map.mp ht
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hx
    exact good_valid (seedGood p hp) validParams
  have initialGood : EnvGood ep env := bind_good (fun root r h => seedGood _ (AList.lookup_mem h)) entry.params argsGood
  have beginGood : ∀ r ∈ values, Good slice ep r := by
    intro r hr
    obtain ⟨⟨root, fb⟩, hf, rfl⟩ := List.mem_map.mp hr
    cases h : lookupTyped env root fb.1 with
    | none => simpa only [h, Option.getD_none] using seedGood (root,fb) hf
    | some v => simpa only [h, Option.getD_some] using lookup_good initialGood h
  have beginTys : values.map Sigma.fst = roots.map Prod.snd := by simp only [values, roots, List.map_map, Function.comp_def]
  have target (b : EarlyMemBlock slice) (hb : b ∈ g.blocks.toList) :
      ∃ sb ∈ heads, sb.id = ⟨b.id.id+1⟩ ∧ sb.params.map Sigma.fst = roots.map Prod.snd := by
    obtain ⟨i, hi⟩ := List.mem_iff_getElem?.mp hb
    exact ⟨_, List.mem_map.mpr ⟨(b,i), List.mk_mem_zipIdx_iff_getElem?.mpr hi, rfl⟩, rfl, allocFreshParams_types ..⟩
  have exitsOnly (b : EarlySSABlock slice) (hb : b ∈ exits) : b = stop := by
    unfold exits at hb
    split at hb
    · exact List.mem_singleton.mp hb
    · cases hb
  have high := sink_bound (blocks := g.blocks.toList) 1
  have headBounds (id) (h : id ∈ heads.map Block.id) : 0 < id.id ∧ id.id < sid.id := by
    obtain ⟨b, hb, rfl⟩ := List.mem_map.mp h
    obtain ⟨⟨old,i⟩, hi, rfl⟩ := List.mem_map.mp hb
    have bound := high.2 old (List.fst_mem_of_mem_zipIdx hi)
    change 0 < old.id.id + 1 ∧ old.id.id + 1 < _
    exact ⟨Nat.zero_lt_succ _, Nat.lt_of_lt_of_le (Nat.lt_succ_self _) bound⟩
  have headNodes : (heads.map Block.id).Nodup := by
    have eq : heads.map Block.id = (g.blocks.toList.map Block.id).map (fun id => (⟨id.id+1⟩ : BlockId)) := by
      simpa only [heads, List.map_map, Function.comp_def, originlessHead] using
        congrArg (List.map fun (b : EarlyMemBlock slice) => (⟨b.id.id+1⟩ : BlockId)) (List.zipIdx_map_fst 0 g.blocks.toList)
    rw [eq, List.Nodup, List.pairwise_map]
    apply cfg.1.imp
    rintro ⟨a⟩ ⟨b⟩ ne eq
    exact ne (congrArg BlockId.mk (Nat.add_right_cancel (congrArg BlockId.id eq)))
  have nodes : (blocks.map Block.id).Nodup := by
    change (begin.id :: (heads ++ exits).map Block.id).Nodup
    rw [List.map_append, List.nodup_cons, List.nodup_append]
    refine ⟨?_, headNodes, ?_, ?_⟩
    · intro h
      rcases List.mem_append.mp h with head | last
      · exact Nat.lt_irrefl 0 (headBounds _ head).1
      · obtain ⟨b, hb, eq⟩ := List.mem_map.mp last
        have z := congrArg BlockId.id ((exitsOnly b hb) ▸ eq)
        exact Nat.not_le_of_lt (Nat.lt_of_lt_of_le (by decide : 0 < 1) high.1) (Nat.le_of_eq z)
    · unfold exits
      split <;> simp
    · intro x hx y hy eq
      obtain ⟨b, hb, rfl⟩ := List.mem_map.mp hy
      rw [exitsOnly b hb] at eq
      exact Nat.ne_of_lt (headBounds _ hx).2 (congrArg BlockId.id eq)
  have emptyExit : exits.flatMap allBlockDefs = [] := by unfold exits; split <;> rfl
  have unique : ((blocks.flatMap allBlockDefs).map Prod.fst).Nodup := by
    change ((allBlockDefs begin ++ (heads ++ exits).flatMap allBlockDefs).map Prod.fst).Nodup
    rw [List.flatMap_append, emptyExit, List.append_nil, List.map_append]
    change (((paramDefs ep ++ []).map Prod.fst) ++ _).Nodup
    rw [List.append_nil, heads_ids, Nat.zero_mul, Nat.add_zero, alloc_ids, List.length_map]
    have pos : first = entry.params.length := by simp only [first, alloc_finish, List.length_map, Nat.zero_add]
    have app := List.range'_append_1 (s := 0) (m := entry.params.length) (n := g.blocks.toList.length * roots.length)
    simp only [Nat.zero_add] at app
    rw [pos, app]
    exact List.nodup_range' ..
  change LegacyFunctionRegisterFormed _ _ _ _ (normalizedBlocks ⟨0⟩ blocks)
  apply empty_formed (decls ▸ physicalLocals_formed wf hm) (sigs ▸ found) ⟨begin, .head _, rfl, entrySig⟩ nodes unique
  intro sb hs
  rcases List.mem_cons.mp hs with rfl | more
  · refine ⟨rfl, validParams, ?_, trivial, beginGood⟩
    intro e he
    cases List.mem_singleton.mp he
    obtain ⟨b,hb,k,tys⟩ := target entry ho
    exact ⟨b, .tail _ (List.mem_append_left _ hb), idEq ▸ k, beginTys.trans tys.symm⟩
  rcases List.mem_append.mp more with hh | hx
  · obtain ⟨⟨b,i⟩, hidx, rfl⟩ := List.mem_map.mp hh
    have hb := List.fst_mem_of_mem_zipIdx hidx
    let ps := (allocFreshParams (roots.map Prod.snd) (first+i*roots.length)).1
    obtain ⟨edges, ret, reads⟩ := term_good (ps := ps) sid b.ending (slots_good roots ps) (terms b hb) (result := sig.result) (by
      have src := (signatures b hb).1
      cases h : b.ending <;> simp only [h, MemoryReturnOK] at src ⊢ <;> exact src)
    refine ⟨rfl, ?_, ?_, ret, reads⟩
    · intro p hp
      exact rootsValid _ ((allocFreshParams_types (roots.map Prod.snd) _).symm ▸ List.mem_map_of_mem hp)
    · intro e he
      rcases edges e he with same | ⟨⟨old, hOld, key⟩, types⟩
      · subst e
        have live : used = true := List.any_eq_true.mpr ⟨_, hh, List.any_eq_true.mpr ⟨sink, normalized_successors _ ▸ he, by simp [sink]⟩⟩
        exact ⟨stop, .tail _ (List.mem_append_right _ (by simp [exits, live])), rfl, rfl⟩
      · obtain ⟨out, hm, k, form⟩ := target old hOld
        exact ⟨out, .tail _ (List.mem_append_left _ hm), k.trans key.symm, types.trans form.symm⟩
  · have est := exitsOnly sb hx
    subst sb
    exact ⟨rfl, nofun, fun e he => List.mem_singleton.mp he ▸ ⟨stop, .tail _ (List.mem_append_right _ hx), rfl, rfl⟩,
      trivial, nofun⟩

end Concrete.Memory.ReferenceSSA
