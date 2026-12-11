import Concrete.SSA.ZSTErasure
import Concrete.Memory.Lowering

/-!
# The projection's account accounts for every occurrence

`account certificate ir` (in `SSA.ZSTErasure`) builds, block by block, the account of the
projection `erase certificate ir`: each kept located instruction, boundary and trap is mapped to
its source, and each removed located instruction is eliminated with the zero-sized reason of the
component that owns it. `account_accountsFor` proves that on a well-formed carrier with a valid
certificate the account exists and satisfies `AccountsForLang` for the projection: every
occurrence of the input is mapped or eliminated, mapped outputs keep their source's origin and
trap identity, and every elimination is a zero-sized occurrence of a certified component
(`AtLang.ZSTEliminates`). `release` (`SSA.ZSTErasure`) therefore does not run
`checkAccountsForLang`; `ZSTErasure/Release.release_sound` uses this theorem instead.

The block-level lemmas hold for every certificate and block. `account_eliminated_justified` and
`account_accountsFor_of_keys` use only unique function names, unique block ids in each function
and the certificate's validity (the component's typestate actions); `account_accountsFor` takes
the uniqueness from formation (`keys_unique_of_formed`).

The decomposition and its proofs were produced with automated provers (Goedel-Prover-V3) and
Claude helpers against commit 1a0dafd5e and kernel-checked; they were ported here unchanged in
meaning, with shared helpers de-duplicated.
-/

namespace Concrete.SSA.ZSTErasure

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

/-! ## List and association-list facts

Private to this module, except `lookup_isSome_iff_mem_keys` and `eq_of_map_nodup`, which
`ZSTErasure/WF` uses too. -/

theorem lookup_isSome_iff_mem_keys {κ α : Type} [DecidableEq κ] (l : AList κ α) (k : κ) :
    (AList.lookup l k).isSome = true ↔ k ∈ List.map Prod.fst l := by
  induction l with
  | nil => simp [AList.lookup]
  | cons a l ih =>
    obtain ⟨k', v⟩ := a
    simp only [AList.lookup, List.map_cons, List.mem_cons]
    by_cases h : k' = k
    · simp [h]
    · simp [h, ih, Ne.symm h]

private theorem lookup_eq_none_of_not_mem_keys {κ β : Type} [DecidableEq κ] {l : AList κ β} {k : κ}
    (h : k ∉ List.map Prod.fst l) : AList.lookup l k = none :=
  Option.not_isSome_iff_eq_none.mp fun found => h ((lookup_isSome_iff_mem_keys l k).mp found)

private theorem zipIdx_map_snd_nodup {α β : Type} (L : List α) (n : Nat) (g : Nat → β)
    (inj : Function.Injective g) : ((L.zipIdx n).map (fun q => g q.2)).Nodup := by
  have : (L.zipIdx n).map (fun q => g q.2) = ((L.zipIdx n).map Prod.snd).map g := by
    rw [List.map_map]; rfl
  rw [this, List.zipIdx_map_snd]
  exact (List.nodup_range' (s := n) (n := L.length)).map g (fun a b h e => h (inj e))

private theorem filterMap_keys_sublist {α β γ : Type} (f : α → Option (β × γ)) (g : α → β)
    (hf : ∀ a x, f a = some x → x.1 = g a) :
    ∀ L : List α, ((L.filterMap f).map Prod.fst).Sublist (L.map g) := by
  intro L
  induction L with
  | nil => simp
  | cons a L ih =>
    rw [List.filterMap_cons]
    cases h : f a with
    | none => simp only [List.map_cons]; exact ih.cons _
    | some x => simp only [List.map_cons, hf a x h]; exact ih.cons_cons _

private theorem flatMap_keys_nodup {X β K : Type} (G : List X) (κ : X → K) (tag : Occurrence → K)
    (f : X → List (Occurrence × β)) (hG : (G.map κ).Nodup)
    (htag : ∀ x ∈ G, ∀ e ∈ f x, tag e.1 = κ x)
    (hnd : ∀ x ∈ G, ((f x).map Prod.fst).Nodup) :
    ((G.flatMap f).map Prod.fst).Nodup := by
  induction G with
  | nil => simp
  | cons x G ih =>
    rw [List.map_cons, List.nodup_cons] at hG
    rw [List.flatMap_cons, List.map_append, List.nodup_append]
    refine ⟨hnd x (by simp), ih hG.2 (fun y hy => htag y (by simp [hy])) (fun y hy => hnd y (by simp [hy])), ?_⟩
    intro a ha b hb hab
    subst hab
    simp only [List.mem_map] at ha hb
    obtain ⟨e, he, rfl⟩ := ha
    obtain ⟨e', he', hee⟩ := hb
    rw [List.mem_flatMap] at he'
    obtain ⟨y, hy, he'⟩ := he'
    have t1 := htag x (by simp) e he
    have t2 := htag y (by simp [hy]) e' he'
    rw [hee] at t2
    apply hG.1
    rw [List.mem_map]
    exact ⟨y, hy, t2.symm.trans t1⟩

theorem eq_of_map_nodup {X K : Type} (G : List X) (κ : X → K) (h : (G.map κ).Nodup) {x y : X}
    (hx : x ∈ G) (hy : y ∈ G) (e : κ x = κ y) : x = y := by
  induction G with
  | nil => simp at hx
  | cons z G ih =>
    rw [List.map_cons, List.nodup_cons] at h
    rw [List.mem_cons] at hx hy
    rcases hx with rfl | hx <;> rcases hy with rfl | hy
    · rfl
    · exact absurd (List.mem_map.mpr ⟨y, hy, e.symm⟩) h.1
    · exact absurd (List.mem_map.mpr ⟨x, hx, e⟩) h.1
    · exact ih h.2 hx hy

private theorem occurrence_eq {a b : Occurrence} (h1 : a.fn = b.fn) (h2 : a.block = b.block)
    (h3 : a.slot = b.slot) : a = b := by
  cases a; cases b
  simp only at h1 h2 h3
  subst h1 h2 h3
  rfl

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

/-- The component `owner` selects is certified, of the function, and mentioned by the op. -/
theorem owner_some {certificate : List ZSTComponent} {fn : FnId} {op : SSAOp lang} {component : ZSTComponent}
    (selected : owner (language := language) certificate fn op = some component) :
    component ∈ certificate ∧ component.fn = fn ∧ op.mentionsZST component = true := by
  change certificate.find?
      (fun component => component.fn == fn && op.mentionsZST component) = some component at selected
  induction certificate with
  | nil =>
      simp [List.find?] at selected
  | cons c cs ih =>
      cases hpc :
          (fun component => component.fn == fn && op.mentionsZST component) c with
      | false =>
          simp [List.find?, hpc] at selected
          rcases ih selected with ⟨hmem, hfn, hmentions⟩
          exact ⟨List.mem_cons_of_mem c hmem, hfn, hmentions⟩
      | true =>
          simp [List.find?, hpc] at selected
          subst component
          simp only [Bool.and_eq_true] at hpc
          exact ⟨by simp, beq_iff_eq.mp hpc.1, hpc.2⟩

/-! ## One block's account -/

def eliminatedEntry (certificate : List ZSTComponent) (fn : FnId) (bid : BlockId)
    (p : SSAOp lang × Nat) : Option (Occurrence × EliminationReason) :=
  match owner (language := language) certificate fn p.1, p.1 with
  | some c, .located _ _ => some (⟨fn, bid, .instruction p.2⟩, .zeroSizedRepresentation c)
  | _, _ => none

def mappedEntry (fn : FnId) (bid : BlockId) (q : (SSAOp lang × Nat) × Nat) :
    Option (Occurrence × List Occurrence) :=
  match q.1.1 with
  | .located _ _ => some (⟨fn, bid, .instruction q.2⟩, [⟨fn, bid, .instruction q.1.2⟩])
  | .synthetic _ _ => none

theorem blockAccount_fold (certificate : List ZSTComponent) (fn : FnId) (bid : BlockId)
    (F : AList Occurrence (List Occurrence) × AList Occurrence EliminationReason × Nat →
      SSAOp lang × Nat → AList Occurrence (List Occurrence) × AList Occurrence EliminationReason × Nat)
    (hF : ∀ m e n op i, F (m, e, n) (op, i) =
      (m ++ (if (owner (language := language) certificate fn op).isNone then
          (mappedEntry fn bid ((op, i), n)).toList else []),
        e ++ (eliminatedEntry (language := language) certificate fn bid (op, i)).toList,
        n + if (owner (language := language) certificate fn op).isNone then 1 else 0)) :
    ∀ (l : List (SSAOp lang)) (k : Nat) m e n, (l.zipIdx k).foldl F (m, e, n) =
      (m ++ (((l.zipIdx k).filter (fun p => (owner (language := language) certificate fn p.1).isNone)).zipIdx n).filterMap (mappedEntry fn bid),
       e ++ (l.zipIdx k).filterMap (eliminatedEntry (language := language) certificate fn bid),
       n + l.countP (fun op => (owner (language := language) certificate fn op).isNone)) := by
  intro l
  induction l with
  | nil => intro k m e n; simp
  | cons op l ih =>
    intro k m e n
    rw [List.zipIdx_cons, List.foldl_cons, hF, ih]
    by_cases hk : (owner (language := language) certificate fn op).isNone = true
    · cases hm : mappedEntry fn bid ((op, k), n) <;>
        cases he : eliminatedEntry (language := language) certificate fn bid (op, k) <;>
        simp [hk, hm, he, List.zipIdx_cons] <;> omega
    · cases he : eliminatedEntry (language := language) certificate fn bid (op, k) <;>
        simp [hk, he]

theorem blockAccount_eliminated_eq (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    (blockAccount (language := language) certificate fn block).2 =
      block.body.zipIdx.filterMap (eliminatedEntry (language := language) certificate fn block.id) := by
  unfold blockAccount
  simp only []
  rw [blockAccount_fold certificate fn block.id]
  · simp
  · intro m e n op i
    cases op <;> cases h : owner (language := language) certificate fn _ <;> simp [h, mappedEntry, eliminatedEntry]

theorem blockAccount_mapped_eq (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    (blockAccount (language := language) certificate fn block).1 =
      ((block.body.zipIdx.filter (fun p => (owner (language := language) certificate fn p.1).isNone)).zipIdx).filterMap (mappedEntry fn block.id) ++
      block.boundaryOrigins.zipIdx.map (fun p => ((⟨fn, block.id, .boundary p.2⟩ : Occurrence), [(⟨fn, block.id, .boundary p.2⟩ : Occurrence)])) ++
      (match block.ending with
        | .trap _ _ => [((⟨fn, block.id, .trap⟩ : Occurrence), [(⟨fn, block.id, .trap⟩ : Occurrence)])]
        | _ => []) := by
  unfold blockAccount
  simp only []
  rw [blockAccount_fold certificate fn block.id]
  · simp
    rcases block with ⟨id, params, body, ending, bo⟩
    cases ending <;> rfl
  · intro m e n op i
    cases op <;> cases h : owner (language := language) certificate fn _ <;> simp [h, mappedEntry, eliminatedEntry]

theorem zipIdx_filter_map_fst (certificate : List ZSTComponent) (fn : FnId) (body : List (SSAOp lang)) :
    (body.zipIdx.filter (fun p => (owner (language := language) certificate fn p.1).isNone)).map Prod.fst =
      body.filter (fun op => (owner (language := language) certificate fn op).isNone) := by
  have := (List.filter_map (f := Prod.fst) (p := fun op => (owner (language := language) certificate fn op).isNone)
    (l := body.zipIdx)).symm
  rw [List.zipIdx_map_fst] at this
  exact this

theorem blockAccount_mapped_mem (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang)
    {entry : Occurrence × List Occurrence}
    (h : entry ∈ (blockAccount (language := language) certificate fn block).1) :
    (∃ i j o inst, block.body[i]? = some (RegOp.located o inst) ∧
        owner (language := language) certificate fn (RegOp.located o inst : SSAOp lang) = none ∧
        (eraseBlock (language := language) certificate fn block).body[j]? = some (RegOp.located o inst) ∧
        entry = (⟨fn, block.id, .instruction j⟩, [⟨fn, block.id, .instruction i⟩])) ∨
      (∃ i o, block.boundaryOrigins[i]? = some o ∧
        entry = (⟨fn, block.id, .boundary i⟩, [⟨fn, block.id, .boundary i⟩])) ∨
      (∃ k o, block.ending = .trap k o ∧ entry = (⟨fn, block.id, .trap⟩, [⟨fn, block.id, .trap⟩])) := by
  rw [blockAccount_mapped_eq] at h
  simp only [List.mem_append, List.mem_filterMap, List.mem_map] at h
  rcases h with (⟨⟨⟨op, i⟩, j⟩, hq, hm⟩ | ⟨⟨o, i⟩, hp, rfl⟩) | htrap
  · unfold mappedEntry at hm
    split at hm
    · rename_i o inst hop
      cases hm
      simp only at hop
      subst hop
      left
      have hK := List.mem_zipIdx_iff_getElem?.mp hq
      have hK' := congrArg (Option.map Prod.fst) hK
      rw [← List.getElem?_map, zipIdx_filter_map_fst] at hK'
      have hmemK := List.fst_mem_of_mem_zipIdx hq
      rw [List.mem_filter] at hmemK
      have hb := List.mem_zipIdx_iff_getElem?.mp hmemK.1
      refine ⟨i, j, o, inst, hb, ?_, hK', rfl⟩
      simpa using hmemK.2
    · cases hm
  · right; left
    exact ⟨i, o, List.mem_zipIdx_iff_getElem?.mp hp, rfl⟩
  · right; right
    rcases block with ⟨id, params, body, ending, bo⟩
    cases ending <;> simp at htrap
    subst htrap
    exact ⟨_, _, rfl, rfl⟩

theorem blockAccount_eliminated_key (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang)
    {x : Occurrence} (h : x ∈ List.map Prod.fst (blockAccount (language := language) certificate fn block).2) :
    ∃ i o inst c, block.body[i]? = some (RegOp.located o inst) ∧
      owner (language := language) certificate fn (RegOp.located o inst : SSAOp lang) = some c ∧
      x = ⟨fn, block.id, .instruction i⟩ := by
  rw [blockAccount_eliminated_eq] at h
  simp only [List.mem_map, List.mem_filterMap] at h
  obtain ⟨_, ⟨⟨op, i⟩, hmem, he⟩, rfl⟩ := h
  rw [List.mem_zipIdx_iff_getElem?] at hmem
  unfold eliminatedEntry at he
  split at he
  · rename_i c o inst hown hop
    cases he
    simp only at hop hown hmem
    subst hop
    exact ⟨i, o, inst, c, hmem, hown, rfl⟩
  · cases he

theorem blockAccount_mapped_shape (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    ∃ T : List (Occurrence × List Occurrence),
      (blockAccount (language := language) certificate fn block).1 =
        ((block.body.zipIdx.filter (fun p => (owner (language := language) certificate fn p.1).isNone)).zipIdx).filterMap (mappedEntry fn block.id) ++
        block.boundaryOrigins.zipIdx.map (fun p => ((⟨fn, block.id, .boundary p.2⟩ : Occurrence), [(⟨fn, block.id, .boundary p.2⟩ : Occurrence)])) ++ T ∧
      ((T = [] ∧ ∀ k o, block.ending ≠ .trap k o) ∨ ∃ k o, block.ending = .trap k o ∧ T = [((⟨fn, block.id, .trap⟩ : Occurrence), [(⟨fn, block.id, .trap⟩ : Occurrence)])]) := by
  refine ⟨_, blockAccount_mapped_eq certificate fn block, ?_⟩
  rcases block with ⟨id, params, body, ending, bo⟩
  cases ending <;> simp

theorem occurrences_instruction (fn : FnId) (block : SSABlock lang) {i : Nat} {o : Origin} {inst : SSAInst lang}
    (h : block.body[i]? = some (RegOp.located o inst)) :
    ((⟨fn, block.id, .instruction i⟩ : Occurrence), o) ∈ Block.occurrences fn block Terminator.trapOrigin := by
  unfold Block.occurrences
  simp only [List.mem_append, List.mem_filterMap]
  left; left
  exact ⟨(RegOp.located o inst, i), List.mem_zipIdx_iff_getElem?.mpr h, rfl⟩

theorem occurrences_boundary (fn : FnId) (block : SSABlock lang) {i : Nat} {o : Origin}
    (h : block.boundaryOrigins[i]? = some o) :
    ((⟨fn, block.id, .boundary i⟩ : Occurrence), o) ∈ Block.occurrences fn block Terminator.trapOrigin := by
  unfold Block.occurrences
  simp only [List.mem_append, List.mem_map]
  left; right
  exact ⟨(o, i), List.mem_zipIdx_iff_getElem?.mpr h, rfl⟩

theorem occurrences_trap (fn : FnId) (block : SSABlock lang) {k : TrapKind} {o : Origin}
    (h : block.ending = .trap k o) :
    ((⟨fn, block.id, .trap⟩ : Occurrence), o) ∈ Block.occurrences fn block Terminator.trapOrigin := by
  unfold Block.occurrences
  rw [h]
  simp [Terminator.trapOrigin]

theorem occurrences_mem (fn : FnId) (block : SSABlock lang) {x : Occurrence × Origin}
    (h : x ∈ Block.occurrences fn block Terminator.trapOrigin) :
    (∃ i inst, block.body[i]? = some (RegOp.located x.2 inst) ∧ x.1 = ⟨fn, block.id, .instruction i⟩) ∨
      (∃ i, block.boundaryOrigins[i]? = some x.2 ∧ x.1 = ⟨fn, block.id, .boundary i⟩) ∨
      (∃ k, block.ending = .trap k x.2 ∧ x.1 = ⟨fn, block.id, .trap⟩) := by
  unfold Block.occurrences at h
  simp only [List.mem_append, List.mem_filterMap, List.mem_map] at h
  rcases h with (⟨⟨op, i⟩, hm, hx⟩ | ⟨⟨o, i⟩, hm, rfl⟩) | ht
  · rw [List.mem_zipIdx_iff_getElem?] at hm
    cases op with
    | located o inst =>
      simp only [Option.some.injEq] at hx
      subst hx
      exact Or.inl ⟨i, inst, hm, rfl⟩
    | synthetic _ _ => simp at hx
  · exact Or.inr (Or.inl ⟨i, List.mem_zipIdx_iff_getElem?.mp hm, rfl⟩)
  · right; right
    rcases block with ⟨id, params, body, ending, bo⟩
    cases ending <;> simp [Terminator.trapOrigin] at ht
    subst ht
    exact ⟨_, rfl, rfl⟩

theorem mappedEntry_keys (fn : FnId) (bid : BlockId) (K : List (SSAOp lang × Nat)) (n : Nat)
    (g : SSAOp lang × Nat → Option (Occurrence × Origin))
    (hg : ∀ op i m, (mappedEntry fn bid ((op, i), m)).map Prod.fst = (g (op, m)).map Prod.fst) :
    List.map Prod.fst ((K.zipIdx n).filterMap (mappedEntry fn bid)) =
      List.map Prod.fst (((K.map Prod.fst).zipIdx n).filterMap g) := by
  rw [List.map_filterMap, List.map_filterMap, List.zipIdx_map, List.filterMap_map]
  congr 1
  funext q
  obtain ⟨⟨op, i⟩, m⟩ := q
  exact hg op i m

theorem mappedEntry_keys_zero (fn : FnId) (bid : BlockId) (K : List (SSAOp lang × Nat)) (L : List (SSAOp lang))
    (hL : K.map Prod.fst = L)
    (g : SSAOp lang × Nat → Option (Occurrence × Origin))
    (hg : ∀ op i m, (mappedEntry fn bid ((op, i), m)).map Prod.fst = (g (op, m)).map Prod.fst) :
    List.map Prod.fst (K.zipIdx.filterMap (mappedEntry fn bid)) =
      List.map Prod.fst (L.zipIdx.filterMap g) := by
  subst hL
  exact mappedEntry_keys fn bid K 0 g hg

/-- Each mapped account entry has one source in the same block, and trap slots correspond. -/
theorem blockAccount_sources_singleton (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    ∀ entry ∈ (blockAccount (language := language) certificate fn block).1,
      ∃ src, entry.2 = [src] ∧ src.fn = fn ∧ src.block = block.id ∧
        entry.1.fn = fn ∧ entry.1.block = block.id ∧
        (entry.1.slot = .trap ↔ src.slot = .trap) := by
  intro entry hentry
  rw [blockAccount_mapped_eq] at hentry
  simp only [List.mem_append, List.mem_filterMap, List.mem_map] at hentry
  rcases hentry with (⟨q, _, hq⟩ | ⟨p, _, rfl⟩) | htrap
  · unfold mappedEntry at hq
    split at hq
    · cases hq; simp
    · cases hq
  · simp
  · rcases block with ⟨id, params, body, ending, bo⟩
    cases ending <;> simp at htrap
    subst htrap; simp

/-- Each eliminated account entry is a removed located instruction with its owner component. -/
theorem blockAccount_eliminated_spec (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    ∀ entry ∈ (blockAccount (language := language) certificate fn block).2,
      ∃ index origin inst component,
        block.body[index]? = some (RegOp.located origin inst) ∧
        owner (language := language) certificate fn (RegOp.located origin inst : SSAOp lang) = some component ∧
        entry = (⟨fn, block.id, .instruction index⟩, .zeroSizedRepresentation component) := by
  intro entry hentry
  rw [blockAccount_eliminated_eq] at hentry
  simp only [List.mem_filterMap] at hentry
  obtain ⟨⟨op, i⟩, hmem, he⟩ := hentry
  rw [List.mem_zipIdx_iff_getElem?] at hmem
  unfold eliminatedEntry at he
  split at he
  · rename_i c o inst hown hop
    cases he
    simp only at hop hown hmem
    subst hop
    exact ⟨i, o, inst, c, hmem, hown, rfl⟩
  · cases he

/-- The mapped keys of one block's account are distinct. -/
theorem blockAccount_mapped_keys_nodup (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    (List.map Prod.fst (blockAccount (language := language) certificate fn block).1).Nodup := by
  have hinjI : Function.Injective (fun j : Nat => (⟨fn, block.id, .instruction j⟩ : Occurrence)) := by
    intro a b h; simpa using h
  have hinjB : Function.Injective (fun j : Nat => (⟨fn, block.id, .boundary j⟩ : Occurrence)) := by
    intro a b h; simpa using h
  have nA := ((filterMap_keys_sublist (mappedEntry (lang := lang) fn block.id) (fun q => (⟨fn, block.id, .instruction q.2⟩ : Occurrence))
    (by
      intro q x hq
      unfold mappedEntry at hq
      split at hq
      · cases hq; rfl
      · cases hq) ((block.body.zipIdx.filter (fun p => (owner (language := language) certificate fn p.1).isNone)).zipIdx))).nodup (zipIdx_map_snd_nodup (block.body.zipIdx.filter (fun p => (owner (language := language) certificate fn p.1).isNone)) 0 _ hinjI)
  have nB : (List.map Prod.fst (block.boundaryOrigins.zipIdx.map (fun p => ((⟨fn, block.id, .boundary p.2⟩ : Occurrence), [(⟨fn, block.id, .boundary p.2⟩ : Occurrence)])))).Nodup := by
    rw [List.map_map]
    exact zipIdx_map_snd_nodup _ 0 _ hinjB
  have hA : ∀ a ∈ List.map Prod.fst (((block.body.zipIdx.filter (fun p => (owner (language := language) certificate fn p.1).isNone)).zipIdx).filterMap (mappedEntry fn block.id)), ∃ j, a = ⟨fn, block.id, .instruction j⟩ := by
    intro a ha
    simp only [List.mem_map, List.mem_filterMap] at ha
    obtain ⟨x, ⟨q, _, hq⟩, rfl⟩ := ha
    unfold mappedEntry at hq
    split at hq
    · cases hq; exact ⟨_, rfl⟩
    · cases hq
  have hB : ∀ a ∈ List.map Prod.fst (block.boundaryOrigins.zipIdx.map (fun p => ((⟨fn, block.id, .boundary p.2⟩ : Occurrence), [(⟨fn, block.id, .boundary p.2⟩ : Occurrence)]))), ∃ j, a = ⟨fn, block.id, .boundary j⟩ := by
    intro a ha
    simp only [List.map_map, List.mem_map] at ha
    obtain ⟨p, _, rfl⟩ := ha
    exact ⟨_, rfl⟩
  obtain ⟨T, hEq, hT⟩ := blockAccount_mapped_shape certificate fn block
  rw [hEq]
  simp only [List.map_append, List.nodup_append]
  refine ⟨⟨nA, nB, fun a ha b hb heq => ?_⟩, ?_, ?_⟩
  · obtain ⟨j, rfl⟩ := hA a ha; obtain ⟨k, rfl⟩ := hB b hb; cases heq
  · rcases hT with ⟨rfl, _⟩ | ⟨_, _, _, rfl⟩ <;> simp
  · intro a ha b hb heq
    rcases hT with ⟨rfl, _⟩ | ⟨_, _, _, rfl⟩
    · simp at hb
    · simp only [List.map_cons, List.map_nil, List.mem_singleton] at hb
      subst hb
      rw [List.mem_append] at ha
      rcases ha with ha | ha
      · obtain ⟨j, rfl⟩ := hA a ha; cases heq
      · obtain ⟨j, rfl⟩ := hB a ha; cases heq

/-- The eliminated keys of one block's account are distinct. -/
theorem blockAccount_eliminated_keys_nodup (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    (List.map Prod.fst (blockAccount (language := language) certificate fn block).2).Nodup := by
  rw [blockAccount_eliminated_eq]
  have hinjI : Function.Injective (fun j : Nat => (⟨fn, block.id, .instruction j⟩ : Occurrence)) := by
    intro a b h; simpa using h
  refine ((filterMap_keys_sublist (eliminatedEntry (language := language) certificate fn block.id)
    (fun q => (⟨fn, block.id, .instruction q.2⟩ : Occurrence)) ?_ _)).nodup (zipIdx_map_snd_nodup _ 0 _ hinjI)
  intro q x hq
  unfold eliminatedEntry at hq
  split at hq
  · cases hq; rfl
  · cases hq

/-- No mapped source of one block's account is also eliminated. -/
theorem blockAccount_disjoint (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    ∀ entry ∈ (blockAccount (language := language) certificate fn block).1, ∀ src ∈ entry.2,
      src ∉ List.map Prod.fst (blockAccount (language := language) certificate fn block).2 := by
  intro entry hentry src hsrc hel
  obtain ⟨i', o', inst', c, hb', hown', rfl⟩ := blockAccount_eliminated_key certificate fn block hel
  rcases blockAccount_mapped_mem certificate fn block hentry with
    ⟨i, j, o, inst, hb, hown, _, rfl⟩ | ⟨i, o, _, rfl⟩ | ⟨k, o, _, rfl⟩
  · simp only [List.mem_singleton, Occurrence.mk.injEq, OccurrenceSlot.instruction.injEq, true_and] at hsrc
    subst hsrc
    rw [hb] at hb'
    cases hb'
    rw [hown] at hown'
    cases hown'
  · simp at hsrc
  · simp at hsrc

/-- The mapped keys of one block's account are exactly the occurrences of the erased block. -/
theorem blockAccount_outputs (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    List.map Prod.fst (blockAccount (language := language) certificate fn block).1 =
      List.map Prod.fst (Block.occurrences fn (eraseBlock (language := language) certificate fn block)
        Terminator.trapOrigin) := by
  obtain ⟨T, hEq, hT⟩ := blockAccount_mapped_shape certificate fn block
  rw [hEq]
  unfold Block.occurrences
  simp only [List.map_append]
  congr 1
  · congr 1
    · refine mappedEntry_keys_zero fn block.id _ _ ?hL _ ?hg
      case hL => rw [zipIdx_filter_map_fst]; rfl
      case hg => intro op i m; cases op <;> rfl
    · simp [eraseBlock, List.map_map, Function.comp_def]
  · rcases hT with ⟨rfl, hk⟩ | ⟨k, o, hk, rfl⟩
    · rcases block with ⟨id, params, body, ending, bo⟩
      cases ending <;> simp_all [eraseBlock, Terminator.trapOrigin]
    · simp [eraseBlock, hk, Terminator.trapOrigin]

/-- Every occurrence of the source block is mapped or eliminated. -/
theorem blockAccount_covers (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    ∀ src ∈ List.map Prod.fst (Block.occurrences fn block Terminator.trapOrigin),
      (∃ entry ∈ (blockAccount (language := language) certificate fn block).1, src ∈ entry.2) ∨
        src ∈ List.map Prod.fst (blockAccount (language := language) certificate fn block).2 := by
  intro src hsrc
  simp only [List.mem_map] at hsrc
  obtain ⟨x, hx, rfl⟩ := hsrc
  rcases occurrences_mem fn block hx with ⟨i, inst, hb, hk⟩ | ⟨i, hb, hk⟩ | ⟨k, hk', hk⟩
  · rw [hk]
    cases hown : owner (language := language) certificate fn (RegOp.located x.2 inst : SSAOp lang) with
    | none =>
      left
      have hmem : (RegOp.located x.2 inst, i) ∈
          block.body.zipIdx.filter (fun p => (owner (language := language) certificate fn p.1).isNone) := by
        rw [List.mem_filter]
        exact ⟨List.mem_zipIdx_iff_getElem?.mpr hb, by simp [hown]⟩
      obtain ⟨j, hj⟩ := List.mem_iff_getElem?.mp hmem
      refine ⟨(⟨fn, block.id, .instruction j⟩, [⟨fn, block.id, .instruction i⟩]), ?_, by simp⟩
      rw [blockAccount_mapped_eq]
      simp only [List.mem_append, List.mem_filterMap]
      left; left
      exact ⟨((RegOp.located x.2 inst, i), j), List.mem_zipIdx_iff_getElem?.mpr hj, rfl⟩
    | some c =>
      right
      rw [blockAccount_eliminated_eq]
      simp only [List.mem_map, List.mem_filterMap]
      refine ⟨(⟨fn, block.id, .instruction i⟩, .zeroSizedRepresentation c),
        ⟨(RegOp.located x.2 inst, i), List.mem_zipIdx_iff_getElem?.mpr hb, ?_⟩, rfl⟩
      simp [eliminatedEntry, hown]
  · left
    rw [hk]
    refine ⟨(⟨fn, block.id, .boundary i⟩, [⟨fn, block.id, .boundary i⟩]), ?_, by simp⟩
    rw [blockAccount_mapped_eq]
    simp only [List.mem_append, List.mem_map]
    left; right
    exact ⟨(x.2, i), List.mem_zipIdx_iff_getElem?.mpr hb, rfl⟩
  · left
    rw [hk]
    refine ⟨(⟨fn, block.id, .trap⟩, [⟨fn, block.id, .trap⟩]), ?_, by simp⟩
    rw [blockAccount_mapped_eq, hk']
    simp

/-- Every mapped source and every eliminated key is an occurrence of the source block. -/
theorem blockAccount_sources_are_inputs (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    (∀ entry ∈ (blockAccount (language := language) certificate fn block).1, ∀ src ∈ entry.2,
        src ∈ List.map Prod.fst (Block.occurrences fn block Terminator.trapOrigin)) ∧
      ∀ src ∈ List.map Prod.fst (blockAccount (language := language) certificate fn block).2,
        src ∈ List.map Prod.fst (Block.occurrences fn block Terminator.trapOrigin) := by
  constructor
  · intro entry hentry src hsrc
    rcases blockAccount_mapped_mem certificate fn block hentry with
      ⟨i, j, o, inst, hb, _, _, rfl⟩ | ⟨i, o, hb, rfl⟩ | ⟨k, o, hk, rfl⟩
    · simp only [List.mem_singleton] at hsrc
      subst hsrc
      exact List.mem_map_of_mem (f := Prod.fst) (occurrences_instruction fn block hb)
    · simp only [List.mem_singleton] at hsrc
      subst hsrc
      exact List.mem_map_of_mem (f := Prod.fst) (occurrences_boundary fn block hb)
    · simp only [List.mem_singleton] at hsrc
      subst hsrc
      exact List.mem_map_of_mem (f := Prod.fst) (occurrences_trap fn block hk)
  · intro src hsrc
    obtain ⟨i, o, inst, c, hb, _, rfl⟩ := blockAccount_eliminated_key certificate fn block hsrc
    exact List.mem_map_of_mem (f := Prod.fst) (occurrences_instruction fn block hb)

theorem eraseBlock_nil (fn : FnId) (block : SSABlock lang) :
    eraseBlock (language := language) [] fn block = block := by
  rcases block with ⟨id, params, body, ending, bo⟩
  simp [eraseBlock, owner]

theorem occurrences_keys_nodup (fn : FnId) (block : SSABlock lang) :
    (List.map Prod.fst (Block.occurrences fn block Terminator.trapOrigin)).Nodup := by
  have h17 := blockAccount_mapped_keys_nodup (language := language) [] fn block
  rw [blockAccount_outputs (language := language) [] fn block, eraseBlock_nil] at h17
  exact h17

/-- A mapped output carries the origin of its source. -/
theorem blockAccount_origins (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    ∀ entry ∈ (blockAccount (language := language) certificate fn block).1, ∀ src ∈ entry.2,
      AList.lookup (Block.occurrences fn (eraseBlock (language := language) certificate fn block)
          Terminator.trapOrigin) entry.1 =
        AList.lookup (Block.occurrences fn block Terminator.trapOrigin) src := by
  intro entry hentry src hsrc
  have nE := occurrences_keys_nodup fn (eraseBlock (language := language) certificate fn block)
  have nB := occurrences_keys_nodup fn block
  rcases blockAccount_mapped_mem certificate fn block hentry with
    ⟨i, j, o, inst, hb, _, hE, rfl⟩ | ⟨i, o, hb, rfl⟩ | ⟨k, o, hk, rfl⟩
  · simp only [List.mem_singleton] at hsrc
    subst hsrc
    have h1 : AList.lookup (Block.occurrences fn (eraseBlock (language := language) certificate fn block)
        Terminator.trapOrigin) ⟨fn, block.id, .instruction j⟩ = some o :=
      AList.lookup_of_mem nE (occurrences_instruction fn _ hE)
    have h2 : AList.lookup (Block.occurrences fn block Terminator.trapOrigin)
        ⟨fn, block.id, .instruction i⟩ = some o :=
      AList.lookup_of_mem nB (occurrences_instruction fn _ hb)
    rw [h1, h2]
  · simp only [List.mem_singleton] at hsrc
    subst hsrc
    have h1 : AList.lookup (Block.occurrences fn (eraseBlock (language := language) certificate fn block)
        Terminator.trapOrigin) ⟨fn, block.id, .boundary i⟩ = some o :=
      AList.lookup_of_mem nE (occurrences_boundary fn (eraseBlock (language := language) certificate fn block) hb)
    have h2 : AList.lookup (Block.occurrences fn block Terminator.trapOrigin)
        ⟨fn, block.id, .boundary i⟩ = some o :=
      AList.lookup_of_mem nB (occurrences_boundary fn _ hb)
    rw [h1, h2]
  · simp only [List.mem_singleton] at hsrc
    subst hsrc
    have h1 : AList.lookup (Block.occurrences fn (eraseBlock (language := language) certificate fn block)
        Terminator.trapOrigin) ⟨fn, block.id, .trap⟩ = some o :=
      AList.lookup_of_mem nE (occurrences_trap fn (eraseBlock (language := language) certificate fn block) hk)
    have h2 : AList.lookup (Block.occurrences fn block Terminator.trapOrigin)
        ⟨fn, block.id, .trap⟩ = some o :=
      AList.lookup_of_mem nB (occurrences_trap fn _ hk)
    rw [h1, h2]

theorem blockAccount_eliminated_tag (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang)
    {e : Occurrence × EliminationReason} (he : e ∈ (blockAccount (language := language) certificate fn block).2) :
    e.1.fn = fn ∧ e.1.block = block.id := by
  obtain ⟨i, o, inst, c, _, _, h⟩ := blockAccount_eliminated_key certificate fn block (List.mem_map_of_mem (f := Prod.fst) he)
  rw [h]; exact ⟨rfl, rfl⟩

/-- Every occurrence of a block lies in its function and block. -/
theorem occurrences_tag (fn : FnId) (block : SSABlock lang) {p : Occurrence × Origin}
    (h : p ∈ Block.occurrences fn block Terminator.trapOrigin) :
    p.1.fn = fn ∧ p.1.block = block.id := by
  rcases occurrences_mem fn block h with ⟨_, _, _, he⟩ | ⟨_, _, he⟩ | ⟨_, _, he⟩ <;> rw [he] <;> exact ⟨rfl, rfl⟩

/-! ## The whole account -/

/-- The projection's account exists when function names and each function's block ids are unique. -/
theorem account_isSome (certificate : List ZSTComponent) (ir : SSA lang profile)
    (fnsUnique : (List.map Prod.fst ir.functions).Nodup)
    (blocksUnique : ∀ entry ∈ ir.functions, (entry.2.2.blocks.toList.map Block.id).Nodup) :
    (account (language := language) certificate ir).isSome = true := by
  unfold account Account.mkChecked
  simp only [List.flatMap_assoc, List.flatMap_map]
  rw [dite_eq_left ?h1, dite_eq_left ?h2, dite_eq_left ?h3, dite_eq_left ?h4]
  · rfl
  case h1 =>
    refine flatMap_keys_nodup ir.functions Prod.fst Occurrence.fn _ fnsUnique ?_ ?_
    · intro x _ e he
      rw [List.mem_flatMap] at he
      obtain ⟨b, _, he⟩ := he
      obtain ⟨_, _, _, _, h, _⟩ := blockAccount_sources_singleton certificate x.1 b e he
      exact h
    · intro x hx
      refine flatMap_keys_nodup _ Block.id Occurrence.block _ (blocksUnique x hx) ?_ ?_
      · intro b _ e he
        obtain ⟨_, _, _, _, _, h, _⟩ := blockAccount_sources_singleton certificate x.1 b e he
        exact h
      · intro b _
        exact blockAccount_mapped_keys_nodup certificate x.1 b
  case h2 =>
    intro entry he
    rw [List.mem_flatMap] at he
    obtain ⟨x, _, he⟩ := he
    rw [List.mem_flatMap] at he
    obtain ⟨b, _, he⟩ := he
    obtain ⟨src, h, _⟩ := blockAccount_sources_singleton certificate x.1 b entry he
    rw [h]; simp
  case h3 =>
    refine flatMap_keys_nodup ir.functions Prod.fst Occurrence.fn _ fnsUnique ?_ ?_
    · intro x _ e he
      rw [List.mem_flatMap] at he
      obtain ⟨b, _, he⟩ := he
      exact (blockAccount_eliminated_tag certificate x.1 b he).1
    · intro x hx
      refine flatMap_keys_nodup _ Block.id Occurrence.block _ (blocksUnique x hx) ?_ ?_
      · intro b _ e he
        exact (blockAccount_eliminated_tag certificate x.1 b he).2
      · intro b _
        exact blockAccount_eliminated_keys_nodup certificate x.1 b
  case h4 =>
    intro entry he src hsrc
    rw [List.mem_flatMap] at he
    obtain ⟨x, hx, he⟩ := he
    rw [List.mem_flatMap] at he
    obtain ⟨b, hb, he⟩ := he
    apply lookup_eq_none_of_not_mem_keys
    intro hmem
    rw [List.mem_map] at hmem
    obtain ⟨e', he', hkey⟩ := hmem
    rw [List.mem_flatMap] at he'
    obtain ⟨y, hy, he'⟩ := he'
    rw [List.mem_flatMap] at he'
    obtain ⟨b', hb', he'⟩ := he'
    obtain ⟨src', hs, hsfn, hsblk, _⟩ := blockAccount_sources_singleton certificate x.1 b entry he
    rw [hs, List.mem_singleton] at hsrc
    subst hsrc
    have t := blockAccount_eliminated_tag certificate y.1 b' he'
    rw [hkey] at t
    have hxy : x = y := eq_of_map_nodup ir.functions Prod.fst fnsUnique hx hy (hsfn.symm.trans t.1)
    subst hxy
    have hbb : b = b' := eq_of_map_nodup _ Block.id (blocksUnique x hx) hb hb' (hsblk.symm.trans t.2)
    subst hbb
    exact blockAccount_disjoint certificate x.1 b entry he src (by simp [hs]) (List.mem_map.mpr ⟨e', he', hkey⟩)

/-- Every eliminated occurrence of the account is a zero-sized occurrence of a valid component. -/
theorem account_eliminated_justified {certificate : List ZSTComponent} {ir : SSA lang profile} {witness : Account}
    (fnsUnique : (List.map Prod.fst ir.functions).Nodup)
    (blocksUnique : ∀ entry ∈ ir.functions, (entry.2.2.blocks.toList.map Block.id).Nodup)
    (valid : ZSTValid language ir certificate)
    (accounted : account (language := language) certificate ir = some witness)
    {occ : Occurrence} {reason : EliminationReason}
    (eliminated : AList.lookup witness.eliminated occ = some reason) :
    ∃ component, reason = .zeroSizedRepresentation component ∧
      AtLang.ZSTEliminates (language := language) (point := .ssa) ir component occ := by
  unfold account at accounted
  obtain ⟨_, hel⟩ := (Account.mkChecked_eq_some_iff _ _ _).mp accounted
  have hmem := AList.lookup_mem eliminated
  rw [hel] at hmem
  simp only [List.mem_flatMap, List.mem_map] at hmem
  obtain ⟨e, ⟨⟨fn, locals0, graph0⟩, ha, b, hb, rfl⟩, he⟩ := hmem
  obtain ⟨index, o, inst, component, hbody, hown, hentry⟩ := blockAccount_eliminated_spec certificate fn b _ he
  simp only [Prod.mk.injEq] at hentry
  obtain ⟨rfl, rfl⟩ := hentry
  obtain ⟨hcert, hcfn, hment⟩ := owner_some hown
  have hvalid := valid.1 component hcert
  obtain ⟨locals, graph, ty, hlook, hty, hin⟩ := hvalid
  have hlook' : AList.lookup ir.functions fn = some (locals0, graph0) := AList.lookup_of_mem fnsUnique ha
  rw [hcfn, hlook'] at hlook
  simp only [Option.some.injEq, Prod.mk.injEq] at hlook
  obtain ⟨rfl, rfl⟩ := hlook
  have hblocks : (graph0.blocks.toList.map Block.id).Nodup := blocksUnique _ ha
  have hopmem : (RegOp.located o inst : SSAOp lang) ∈ b.body := List.mem_of_getElem? hbody
  have hsome := (hin.2.2.2.2.1 b hb).2.1 _ hopmem hment
  obtain ⟨action, hact⟩ := Option.isSome_iff_exists.mp hsome
  refine ⟨component, rfl, ⟨_, _, ty, hcfn ▸ hlook', hty, hin⟩, hcfn.symm, action, ?_⟩
  have hfind : graph0.blocks.toList.find? (·.id == b.id) = some b := by
    rw [Array.find?_toList]
    exact Concrete.Memory.findBlock_of_mem hblocks hb
  unfold ZSTComponent.occurrenceAction
  simp only [hcfn, hlook', hty, hfind, hbody, Option.bind_eq_bind, Option.bind_some]
  exact hact

/-- Function names and each function's block ids are unique in a well-formed carrier. -/
theorem keys_unique_of_formed {ir : SSA lang profile} (formed : SSA.WF (language := language) ir) :
    (List.map Prod.fst ir.functions).Nodup ∧
      ∀ entry ∈ ir.functions, (entry.2.2.blocks.toList.map Block.id).Nodup := by
  refine ⟨(SSA.RegisterFormation.formed formed.1).functionsNodup, ?_⟩
  intro entry ha
  obtain ⟨_, _, _, _, _, _, _, _, _, _, graphFormed⟩ := formed.1
  obtain ⟨_, _, nodes, _, _, _, _, _, _⟩ := graphFormed _
    (List.mem_map_of_mem (f := fun (x : FnId × LocalTypes language.operands.Ty × SSAGraph lang) =>
      (x.1, x.2.1, normalizeSSAGraph x.2.2)) ha)
  simpa [normalizeSSAGraph, List.map_map, Function.comp_def] using nodes

/-- **The account accounts for the projection**, given only unique function names and unique
block ids in each function, with a valid certificate: the projection's account exists and
satisfies `AccountsForLang` for `erase certificate ir`. It eliminates exactly the removed located
instructions, each with the zero-sized reason of its certified owner, and maps every other
occurrence to its source. -/
theorem account_accountsFor_of_keys {certificate : List ZSTComponent} {ir : SSA lang profile}
    (fnsNodup : (List.map Prod.fst ir.functions).Nodup)
    (blocksNodup : ∀ entry ∈ ir.functions, (entry.2.2.blocks.toList.map Block.id).Nodup)
    (valid : ZSTValid language ir certificate) :
    ∃ witness, account (language := language) certificate ir = some witness ∧
      AccountsForLang (language := language) (point := .ssa) ir
        (erase (language := language) certificate ir) witness := by
  obtain ⟨witness, hw⟩ := Option.isSome_iff_exists.mp (account_isSome (language := language) certificate ir fnsNodup blocksNodup)
  refine ⟨witness, hw, ?_⟩
  have hw' := hw
  unfold account at hw'
  obtain ⟨hM, hE⟩ := (Account.mkChecked_eq_some_iff _ _ _).mp hw'
  have memM : ∀ e, e ∈ witness.mapped ↔ ∃ x ∈ ir.functions, ∃ b ∈ x.2.2.blocks.toList,
      e ∈ (blockAccount (language := language) certificate x.1 b).1 := by
    intro e
    rw [hM]
    simp only [List.flatMap_assoc, List.flatMap_map, List.mem_flatMap]
  have memE : ∀ e, e ∈ witness.eliminated ↔ ∃ x ∈ ir.functions, ∃ b ∈ x.2.2.blocks.toList,
      e ∈ (blockAccount (language := language) certificate x.1 b).2 := by
    intro e
    rw [hE]
    simp only [List.flatMap_assoc, List.flatMap_map, List.mem_flatMap]
  have occA : AtLang.occurrences (point := .ssa) ir = ir.functions.flatMap (fun x =>
      x.2.2.blocks.toList.flatMap (fun b => Block.occurrences x.1 b Terminator.trapOrigin)) := by
    simp [AtLang.occurrences, SSA.occurrences, CFG.occurrences]
  have occB : AtLang.occurrences (point := .ssa) (erase (language := language) certificate ir) =
      ir.functions.flatMap (fun x => x.2.2.blocks.toList.flatMap (fun b =>
        Block.occurrences x.1 (eraseBlock (language := language) certificate x.1 b) Terminator.trapOrigin)) := by
    simp [AtLang.occurrences, SSA.occurrences, CFG.occurrences, erase, List.flatMap_map, Array.toList_map]
  have ndA : (List.map Prod.fst (AtLang.occurrences (point := .ssa) ir)).Nodup := by
    rw [occA]
    refine flatMap_keys_nodup ir.functions Prod.fst Occurrence.fn _ fnsNodup ?_ ?_
    · intro x _ p hp
      obtain ⟨b, _, hp⟩ := List.mem_flatMap.mp hp
      exact (occurrences_tag x.1 b hp).1
    · intro x hx
      refine flatMap_keys_nodup _ Block.id Occurrence.block _ (blocksNodup x hx) ?_ ?_
      · intro b _ p hp; exact (occurrences_tag x.1 b hp).2
      · intro b _; exact occurrences_keys_nodup x.1 b
  have ndB : (List.map Prod.fst (AtLang.occurrences (point := .ssa) (erase (language := language) certificate ir))).Nodup := by
    rw [occB]
    refine flatMap_keys_nodup ir.functions Prod.fst Occurrence.fn _ fnsNodup ?_ ?_
    · intro x _ p hp
      obtain ⟨b, _, hp⟩ := List.mem_flatMap.mp hp
      exact (occurrences_tag x.1 _ hp).1
    · intro x hx
      refine flatMap_keys_nodup _ Block.id Occurrence.block _ (blocksNodup x hx) ?_ ?_
      · intro b _ p hp; exact (occurrences_tag x.1 _ hp).2
      · intro b _; exact occurrences_keys_nodup x.1 _
  have liftA : ∀ x ∈ ir.functions, ∀ b ∈ x.2.2.blocks.toList, ∀ p,
      p ∈ Block.occurrences x.1 b Terminator.trapOrigin → p ∈ AtLang.occurrences (point := .ssa) ir := by
    intro x hx b hb p hp
    rw [occA]
    exact List.mem_flatMap.mpr ⟨x, hx, List.mem_flatMap.mpr ⟨b, hb, hp⟩⟩
  have liftB : ∀ x ∈ ir.functions, ∀ b ∈ x.2.2.blocks.toList, ∀ p,
      p ∈ Block.occurrences x.1 (eraseBlock (language := language) certificate x.1 b) Terminator.trapOrigin →
        p ∈ AtLang.occurrences (point := .ssa) (erase (language := language) certificate ir) := by
    intro x hx b hb p hp
    rw [occB]
    exact List.mem_flatMap.mpr ⟨x, hx, List.mem_flatMap.mpr ⟨b, hb, hp⟩⟩
  have trapEq : AtLang.trapEntries (point := .ssa) (erase (language := language) certificate ir) =
      AtLang.trapEntries (point := .ssa) ir := by
    show List.flatMap (fun (x : FnId × LocalTypes language.operands.Ty × SSAGraph lang) =>
        x.2.2.blocks.toList.flatMap fun blk =>
          match Terminator.trapEntry blk.ending with
          | some entry => [((⟨x.1, blk.id, .trap⟩ : Occurrence), entry)]
          | none => []) (erase (language := language) certificate ir).functions =
      List.flatMap (fun (x : FnId × LocalTypes language.operands.Ty × SSAGraph lang) =>
        x.2.2.blocks.toList.flatMap fun blk =>
          match Terminator.trapEntry blk.ending with
          | some entry => [((⟨x.1, blk.id, .trap⟩ : Occurrence), entry)]
          | none => []) ir.functions
    simp [erase, List.flatMap_map, Array.toList_map, eraseBlock]
  delta AccountsForLang Account.Valid
  refine ⟨⟨?v1, ?v2, ?v3, ?v4, ?v5⟩, ?origins, ?traps, ?elims⟩
  case v1 =>
    intro out hout
    obtain ⟨e, he, rfl⟩ := List.mem_map.mp hout
    obtain ⟨x, hx, b, hb, heb⟩ := (memM e).mp he
    have hk : e.1 ∈ List.map Prod.fst (Block.occurrences x.1 (eraseBlock (language := language) certificate x.1 b)
        Terminator.trapOrigin) := by
      rw [← blockAccount_outputs]; exact List.mem_map_of_mem heb
    obtain ⟨p, hp, hpe⟩ := List.mem_map.mp hk
    exact List.mem_map.mpr ⟨p, liftB x hx b hb p hp, hpe⟩
  case v2 =>
    intro out hout
    rw [occB] at hout
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hout
    obtain ⟨x, hx, hp⟩ := List.mem_flatMap.mp hp
    obtain ⟨b, hb, hp⟩ := List.mem_flatMap.mp hp
    have hk : p.1 ∈ List.map Prod.fst (blockAccount (language := language) certificate x.1 b).1 := by
      rw [blockAccount_outputs]; exact List.mem_map_of_mem hp
    obtain ⟨e, he, hep⟩ := List.mem_map.mp hk
    obtain ⟨src, hs, _⟩ := blockAccount_sources_singleton certificate x.1 b e he
    exact ⟨src, (Account.mapsTo_iff_mem_mapped _ _ _).mpr ⟨e.2, by rw [← hep]; exact (memM e).mpr ⟨x, hx, b, hb, he⟩, by simp [hs]⟩⟩
  case v3 =>
    intro out src h
    obtain ⟨srcs, he, hs⟩ := (Account.mapsTo_iff_mem_mapped _ _ _).mp h
    obtain ⟨x, hx, b, hb, heb⟩ := (memM _).mp he
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp ((blockAccount_sources_are_inputs certificate x.1 b).1 _ heb src hs)
    exact List.mem_map_of_mem (liftA x hx b hb p hp)
  case v4 =>
    intro src hsrc
    obtain ⟨e, he, rfl⟩ := List.mem_map.mp hsrc
    obtain ⟨x, hx, b, hb, heb⟩ := (memE e).mp he
    obtain ⟨p, hp, hpe⟩ := List.mem_map.mp ((blockAccount_sources_are_inputs certificate x.1 b).2 e.1 (List.mem_map_of_mem heb))
    exact List.mem_map.mpr ⟨p, liftA x hx b hb p hp, hpe⟩
  case v5 =>
    intro src hsrc
    rw [occA] at hsrc
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hsrc
    obtain ⟨x, hx, hp⟩ := List.mem_flatMap.mp hp
    obtain ⟨b, hb, hp⟩ := List.mem_flatMap.mp hp
    rcases blockAccount_covers certificate x.1 b p.1 (List.mem_map_of_mem hp) with ⟨e, he, hs⟩ | hk
    · left
      exact ⟨e.1, (Account.mapsTo_iff_mem_mapped _ _ _).mpr ⟨e.2, (memM e).mpr ⟨x, hx, b, hb, he⟩, hs⟩⟩
    · right
      obtain ⟨⟨k, r⟩, he', hkey⟩ := List.mem_map.mp hk
      simp only at hkey
      subst hkey
      exact ⟨r, AList.lookup_of_mem witness.eliminatedKeysNodup ((memE _).mpr ⟨x, hx, b, hb, he'⟩)⟩
  case origins =>
    intro out hout
    rw [occB] at hout
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hout
    obtain ⟨x, hx, hp⟩ := List.mem_flatMap.mp hp
    obtain ⟨b, hb, hp⟩ := List.mem_flatMap.mp hp
    have hk : p.1 ∈ List.map Prod.fst (blockAccount (language := language) certificate x.1 b).1 := by
      rw [blockAccount_outputs]; exact List.mem_map_of_mem hp
    obtain ⟨e, he, hep⟩ := List.mem_map.mp hk
    obtain ⟨src, hs, _⟩ := blockAccount_sources_singleton certificate x.1 b e he
    have hsrc : src ∈ e.2 := by simp [hs]
    refine ⟨src, (Account.mapsTo_iff_mem_mapped _ _ _).mpr ⟨e.2, by rw [← hep]; exact (memM e).mpr ⟨x, hx, b, hb, he⟩, hsrc⟩, ?_⟩
    obtain ⟨⟨qk, qo⟩, hq, hqk⟩ := List.mem_map.mp ((blockAccount_sources_are_inputs certificate x.1 b).1 e he src hsrc)
    simp only at hqk
    subst hqk
    have l2 : AList.lookup (Block.occurrences x.1 b Terminator.trapOrigin) qk = some qo :=
      AList.lookup_of_mem (occurrences_keys_nodup x.1 b) hq
    have l1 := (blockAccount_origins certificate x.1 b e he qk hsrc).trans l2
    have hm1 := AList.lookup_mem l1
    unfold AtLang.originOf
    rw [← hep, AList.lookup_of_mem ndB (liftB x hx b hb _ hm1), AList.lookup_of_mem ndA (liftA x hx b hb _ hq)]
  case traps =>
    intro out src h
    obtain ⟨srcs, he, hs⟩ := (Account.mapsTo_iff_mem_mapped _ _ _).mp h
    obtain ⟨x, hx, b, hb, heb⟩ := (memM _).mp he
    obtain ⟨src', hs', hfn, hblk, hefn, heblk, hiff⟩ := blockAccount_sources_singleton certificate x.1 b _ heb
    dsimp only at hs' hefn heblk hiff
    rw [hs', List.mem_singleton] at hs
    subst hs
    refine ⟨hiff, fun htrap => ?_⟩
    have heq : out = src := occurrence_eq (hefn.trans hfn.symm) (heblk.trans hblk.symm)
      (htrap.trans (hiff.mp htrap).symm)
    rw [heq]
    unfold AtLang.trapIdentityOf AtLang.trapEntryOf
    rw [trapEq]
    rfl
  case elims =>
    intro src reason h
    obtain ⟨component, rfl, hz⟩ := account_eliminated_justified fnsNodup blocksNodup valid hw h
    exact .zeroSizedRepresentation hz

/-- **The account accounts for the projection.** On a well-formed carrier with a valid
certificate, the projection's account exists and satisfies `AccountsForLang` for
`erase certificate ir` (`account_accountsFor_of_keys`, which uses only the unique function names
and block ids formation gives). -/
theorem account_accountsFor {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) (valid : ZSTValid language ir certificate) :
    ∃ witness, account (language := language) certificate ir = some witness ∧
      AccountsForLang (language := language) (point := .ssa) ir
        (erase (language := language) certificate ir) witness :=
  account_accountsFor_of_keys (keys_unique_of_formed formed).1 (keys_unique_of_formed formed).2 valid

end Concrete.SSA.ZSTErasure
