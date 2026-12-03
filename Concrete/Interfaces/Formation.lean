import Concrete.Interfaces.Carriers

/-!
# Register formation, backend feature policy scanning, and intra-IR occurrence accounting

Pinned interface module providing:
- `Account.mkChecked`: runtime checked constructor for `Account`;
- `LegacyRegisterFormation`: decidable well-formedness contract for `SSA` and `BIR` register CFGs
  (opcode/signature validity, literal decoding, place/layout validity, function/block inventory,
  call/return signatures, edge arguments, unique typed register definitions including distinct
  `dst`/`flag` on `addWithOverflow`, dominance of every use including terminators, and local
  structure in unreachable blocks). Its `{language : CoreLanguage}` implicit follows the
  `Contracts.lean`/`Pipeline.lean` convention (`LegacySSA.WF`, `LegacyBIR.WF`) and is instantiated by F7 as
  `sliceLanguage s` when `lang = sliceLoweringLanguage s`;
- `legacyFirstUnsupported`: deterministic stored-order backend feature scanner over `BIR` tied
  directly to `ConcreteSpec.Core.BackendPolicy.supportsFeature` and projecting to
  `RegisteredRule` (likewise instantiated by F7 with `language := sliceLanguage s`);
- `LegacyAccountsFor`: intra-IR occurrence-accounting contract across all four `IRPoint`s with
  full observable trap identity preservation (kind, operation ID, stable key, span, and
  rendered diagnostic bytes), account-relative well-founded pure/non-trapping `.deadValue`
  justification (handling dead-value chains and dead uses in removed unreachable blocks while
  rejecting self-justifying cycles), identity law, unconditional intermediate-occurrence
  composition soundness, and direct composition under `ComposedEliminationsJustified`.
-/

namespace Concrete.Interfaces

open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

/-! ## Private list and association-list lemmas -/

private theorem alist_lookup_mem {κ α : Type} [DecidableEq κ] {l : AList κ α} {k : κ} {v : α}
    (h : AList.lookup l k = some v) : (k, v) ∈ l := by
  induction l with
  | nil => cases h
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [AList.lookup] at h
    split at h
    · rename_i heq; subst heq; cases Option.some.inj h; exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (ih h)

private theorem alist_lookup_of_mem {κ α : Type} [DecidableEq κ] {l : AList κ α}
    (hn : (List.map Prod.fst l).Nodup) {k : κ} {v : α} (h : (k, v) ∈ l) :
    AList.lookup l k = some v := by
  induction l with
  | nil => cases h
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    rw [List.map_cons, List.nodup_cons] at hn
    rcases List.mem_cons.mp h with heq | htl
    · cases heq; simp [AList.lookup]
    · have hne : k' ≠ k := fun eq => hn.1 (eq ▸ List.mem_map.mpr ⟨(k, v), htl, rfl⟩)
      simp [AList.lookup, hne]
      exact ih hn.2 htl

private theorem alist_lookup_append {κ α : Type} [DecidableEq κ] (l₁ l₂ : AList κ α) (k : κ) :
    AList.lookup (l₁ ++ l₂) k = match AList.lookup l₁ k with
      | some v => some v
      | none => AList.lookup l₂ k := by
  induction l₁ with
  | nil => rfl
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [List.cons_append, AList.lookup]
    split
    · rfl
    · exact ih

private theorem alist_lookup_filter_key {κ α : Type} [DecidableEq κ]
    (p : κ → Bool) (l : AList κ α) (k : κ) :
    AList.lookup (l.filter fun entry => p entry.1) k =
      if p k then AList.lookup l k else none := by
  induction l with
  | nil => cases p k <;> rfl
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [List.filter_cons]
    cases hpk' : p k'
    · simp only [Bool.false_eq_true, ↓reduceIte, ih, AList.lookup]
      cases hpk : p k
      · rfl
      · simp only [↓reduceIte]
        split
        · rename_i heq; subst heq; rw [hpk'] at hpk; cases hpk
        · rfl
    · simp only [↓reduceIte, AList.lookup]
      split
      · rename_i heq; subst heq; simp [hpk']
      · exact ih

private theorem list_find?_some {α : Type} {l : List α} {p : α → Bool} {x : α}
    (h : l.find? p = some x) :
    ∃ pre post, l = pre ++ x :: post ∧ (∀ y ∈ pre, p y = false) ∧ p x = true := by
  induction l with
  | nil => cases h
  | cons a rest ih =>
    simp only [List.find?] at h
    cases hpa : p a
    · simp only [hpa] at h
      obtain ⟨pre, post, rfl, hpre, hpx⟩ := ih h
      refine ⟨a :: pre, post, rfl, ?_, hpx⟩
      intro y hy
      rcases List.mem_cons.mp hy with rfl | hrest
      · exact hpa
      · exact hpre y hrest
    · simp only [hpa, Option.some.injEq] at h
      subst h
      exact ⟨[], rest, rfl, (fun _ hm => nomatch hm), hpa⟩

private theorem list_find?_none_iff {α : Type} {l : List α} {p : α → Bool} :
    l.find? p = none ↔ ∀ x ∈ l, p x = false := by
  induction l with
  | nil => simp [List.find?]
  | cons a rest ih =>
    simp only [List.find?]
    cases hpa : p a
    · simp only [ih]
      constructor
      · intro h x hx
        rcases List.mem_cons.mp hx with rfl | hrest
        · exact hpa
        · exact h x hrest
      · intro h x hx
        exact h x (List.mem_cons_of_mem a hx)
    · constructor
      · intro h; cases h
      · intro h
        have hfalse := h a List.mem_cons_self
        rw [hpa] at hfalse
        cases hfalse

private def decidable_of_bool_iff {P : Prop} (b : Bool) (h : b = true ↔ P) : Decidable P :=
  match b, h with
  | true, h => isTrue (h.mp rfl)
  | false, h => isFalse fun hp => Bool.noConfusion (h.mpr hp)

/-! ## Checked runtime constructor for `Account` -/

/-- Runtime-checked constructor for `Account`. Verifies all four structural invariants
without requiring compile-time `decide` proofs, returning `none` if any invariant fails. -/
def Account.mkChecked
    (mapped : AList Occurrence (List Occurrence))
    (eliminated : AList Occurrence EliminationReason) : Option Account :=
  if h1 : (List.map Prod.fst mapped).Nodup then
    if h2 : ∀ entry ∈ mapped, entry.2.Nodup then
      if h3 : (List.map Prod.fst eliminated).Nodup then
        if h4 : ∀ entry ∈ mapped, ∀ src ∈ entry.2, AList.lookup eliminated src = none then
          some ⟨mapped, eliminated, h1, h2, h3, h4⟩
        else none
      else none
    else none
  else none

theorem Account.mkChecked_eq_some_iff
    (mapped : AList Occurrence (List Occurrence))
    (eliminated : AList Occurrence EliminationReason) (account : Account) :
    Account.mkChecked mapped eliminated = some account ↔
      account.mapped = mapped ∧ account.eliminated = eliminated := by
  unfold Account.mkChecked
  constructor
  · intro h
    split at h
    · split at h
      · split at h
        · split at h
          · cases Option.some.inj h; exact ⟨rfl, rfl⟩
          · cases h
        · cases h
      · cases h
    · cases h
  · rintro ⟨hm, he⟩
    cases account with
    | mk m e h1 h2 h3 h4 =>
      dsimp only at hm he
      subst hm he
      rw [dite_eq_left h1, dite_eq_left h2, dite_eq_left h3, dite_eq_left h4]

theorem Account.mkChecked_isSome_iff
    (mapped : AList Occurrence (List Occurrence))
    (eliminated : AList Occurrence EliminationReason) :
    (Account.mkChecked mapped eliminated).isSome = true ↔
      (List.map Prod.fst mapped).Nodup ∧
      (∀ entry ∈ mapped, entry.2.Nodup) ∧
      (List.map Prod.fst eliminated).Nodup ∧
      (∀ entry ∈ mapped, ∀ src ∈ entry.2, AList.lookup eliminated src = none) := by
  unfold Account.mkChecked
  split
  · rename_i h1
    split
    · rename_i h2
      split
      · rename_i h3
        split
        · rename_i h4
          simp only [Option.isSome_some, true_iff]
          exact ⟨h1, h2, h3, h4⟩
        · rename_i h4
          simp only [Option.isSome_none, Bool.false_eq_true, false_iff]
          intro h; exact h4 h.2.2.2
      · rename_i h3
        simp only [Option.isSome_none, Bool.false_eq_true, false_iff]
        intro h; exact h3 h.2.2.1
    · rename_i h2
      simp only [Option.isSome_none, Bool.false_eq_true, false_iff]
      intro h; exact h2 h.2.1
  · rename_i h1
    simp only [Option.isSome_none, Bool.false_eq_true, false_iff]
    intro h; exact h1 h.1

theorem Account.mkChecked_of_account (account : Account) :
    Account.mkChecked account.mapped account.eliminated = some account :=
  (Account.mkChecked_eq_some_iff account.mapped account.eliminated account).mpr ⟨rfl, rfl⟩

/-! ## Finite-graph reachability and dominance -/

/-- Directed path in a finite graph `(nodes, edges)` from `start` to `target` whose
vertices all belong to `nodes` and avoid `avoid` (when `some d`). -/
inductive GraphPath {α : Type} (nodes : List α) (edges : List (α × α))
    (avoid : Option α) : α → α → Prop where
  | refl {b : α} :
      b ∈ nodes → avoid ≠ some b → GraphPath nodes edges avoid b b
  | snoc {a b c : α} :
      GraphPath nodes edges avoid a b → (b, c) ∈ edges →
      c ∈ nodes → avoid ≠ some c → GraphPath nodes edges avoid a c

/-- `target` is reachable from `entry` in `(nodes, edges)`. -/
def Reachable {α : Type} (nodes : List α) (edges : List (α × α)) (entry target : α) : Prop :=
  GraphPath nodes edges none entry target

/-- `dom` dominates `target` from `entry`: no directed path from `entry` to `target`
in `(nodes, edges)` avoids `dom`. -/
def Dominates {α : Type} (nodes : List α) (edges : List (α × α)) (entry dom target : α) : Prop :=
  ¬ GraphPath nodes edges (some dom) entry target

def notAvoided {α : Type} [DecidableEq α] (avoid : Option α) (v : α) : Bool :=
  match avoid with
  | none => true
  | some d => v != d

private theorem notAvoided_eq_true_iff {α : Type} [DecidableEq α] (avoid : Option α) (v : α) :
    notAvoided avoid v = true ↔ avoid ≠ some v := by
  cases avoid with
  | none => simp [notAvoided]
  | some d =>
    simp only [notAvoided, bne_iff_ne, ne_eq, Option.some.injEq]
    exact ⟨fun h heq => h heq.symm, fun h heq => h heq.symm⟩

def expandGraph {α : Type} [DecidableEq α] (nodes : List α) (edges : List (α × α))
    (avoid : Option α) (reached : List α) : List α :=
  nodes.filter fun v =>
    notAvoided avoid v &&
      (reached.contains v || edges.any fun e => reached.contains e.1 && e.2 == v)

def reachGraphLoop {α : Type} [DecidableEq α] (nodes : List α) (edges : List (α × α))
    (avoid : Option α) : Nat → List α → List α
  | 0, acc => acc
  | fuel + 1, acc =>
    let next := expandGraph nodes edges avoid acc
    if next == acc then acc else reachGraphLoop nodes edges avoid fuel next

/-- Executable fixed-point reachability on `(nodes, edges)` starting at `entry` and
avoiding `avoid`. Terminates early as soon as an iteration stabilizes. -/
def reachGraph {α : Type} [DecidableEq α] (nodes : List α) (edges : List (α × α))
    (avoid : Option α) (entry : α) : List α :=
  let init := nodes.filter fun v => v == entry && notAvoided avoid v
  reachGraphLoop nodes edges avoid nodes.length init

private def reachGraphIter {α : Type} [DecidableEq α] (nodes : List α) (edges : List (α × α))
    (avoid : Option α) : Nat → List α → List α
  | 0, acc => acc
  | n + 1, acc => reachGraphIter nodes edges avoid n (expandGraph nodes edges avoid acc)

private theorem reachGraphIter_fixed {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (avoid : Option α) {acc : List α}
    (hfix : expandGraph nodes edges avoid acc = acc) :
    ∀ n, reachGraphIter nodes edges avoid n acc = acc
  | 0 => rfl
  | n + 1 => by
    simp only [reachGraphIter, hfix]
    exact reachGraphIter_fixed nodes edges avoid hfix n

private theorem reachGraphLoop_eq_iter {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (avoid : Option α) :
    ∀ n acc, reachGraphLoop nodes edges avoid n acc = reachGraphIter nodes edges avoid n acc
  | 0, _ => rfl
  | n + 1, acc => by
    simp only [reachGraphLoop, reachGraphIter]
    cases h : (expandGraph nodes edges avoid acc == acc)
    · simp only [Bool.false_eq_true, ↓reduceIte]
      exact reachGraphLoop_eq_iter nodes edges avoid n _
    · simp only [↓reduceIte]
      have hfix : expandGraph nodes edges avoid acc = acc := eq_of_beq h
      rw [hfix, reachGraphIter_fixed nodes edges avoid hfix n]

private def reachGraphSteps {α : Type} [DecidableEq α] (nodes : List α) (edges : List (α × α))
    (avoid : Option α) (entry : α) : Nat → List α
  | 0 => nodes.filter fun v => v == entry && notAvoided avoid v
  | n + 1 => expandGraph nodes edges avoid (reachGraphSteps nodes edges avoid entry n)

private theorem reachGraphIter_step {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (avoid : Option α) :
    ∀ n acc, reachGraphIter nodes edges avoid (n + 1) acc =
      expandGraph nodes edges avoid (reachGraphIter nodes edges avoid n acc)
  | 0, _ => rfl
  | n + 1, acc => by
    simp only [reachGraphIter]
    exact reachGraphIter_step nodes edges avoid n (expandGraph nodes edges avoid acc)

private theorem reachGraphIter_eq_steps {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (avoid : Option α) (entry : α) :
    ∀ n, reachGraphIter nodes edges avoid n
        (nodes.filter fun v => v == entry && notAvoided avoid v) =
      reachGraphSteps nodes edges avoid entry n
  | 0 => rfl
  | n + 1 => by
    rw [reachGraphIter_step, reachGraphIter_eq_steps nodes edges avoid entry n]
    rfl

private theorem reachGraph_eq_steps {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (avoid : Option α) (entry : α) :
    reachGraph nodes edges avoid entry = reachGraphSteps nodes edges avoid entry nodes.length := by
  unfold reachGraph
  rw [reachGraphLoop_eq_iter, reachGraphIter_eq_steps]

private theorem reachGraphSteps_sound {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (avoid : Option α) (entry : α) :
    ∀ k u, u ∈ reachGraphSteps nodes edges avoid entry k → GraphPath nodes edges avoid entry u
  | 0, u, hu => by
    have hf := List.mem_filter.mp hu
    have hcond := Bool.and_eq_true_iff.mp hf.2
    have heq : u = entry := eq_of_beq hcond.1
    subst heq
    exact .refl hf.1 ((notAvoided_eq_true_iff avoid u).mp hcond.2)
  | k + 1, u, hu => by
    have hf := List.mem_filter.mp hu
    have hcond := Bool.and_eq_true_iff.mp hf.2
    have hna : avoid ≠ some u := (notAvoided_eq_true_iff avoid u).mp hcond.1
    rcases Bool.or_eq_true_iff.mp hcond.2 with hprev | hany
    · exact reachGraphSteps_sound nodes edges avoid entry k u (List.mem_of_elem_eq_true hprev)
    · obtain ⟨⟨a, b⟩, hedge, hmatch⟩ := List.any_eq_true.mp hany
      have hm := Bool.and_eq_true_iff.mp hmatch
      have hpa := reachGraphSteps_sound nodes edges avoid entry k a (List.mem_of_elem_eq_true hm.1)
      have hbu : b = u := eq_of_beq hm.2
      subst hbu
      exact .snoc hpa hedge hf.1 hna

private theorem reachGraphSteps_subset {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (avoid : Option α) (entry : α) :
    ∀ k u, u ∈ reachGraphSteps nodes edges avoid entry k →
      u ∈ nodes ∧ notAvoided avoid u = true
  | 0, u, hu => by
    have hf := List.mem_filter.mp hu
    exact ⟨hf.1, (Bool.and_eq_true_iff.mp hf.2).2⟩
  | k + 1, u, hu => by
    have hf := List.mem_filter.mp hu
    exact ⟨hf.1, (Bool.and_eq_true_iff.mp hf.2).1⟩

private theorem reachGraphSteps_mono_succ {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (avoid : Option α) (entry : α) (k : Nat) {u : α}
    (hu : u ∈ reachGraphSteps nodes edges avoid entry k) :
    u ∈ reachGraphSteps nodes edges avoid entry (k + 1) := by
  obtain ⟨hmem, hna⟩ := reachGraphSteps_subset nodes edges avoid entry k u hu
  refine List.mem_filter.mpr ⟨hmem, ?_⟩
  simp only [hna, Bool.true_and, List.elem_eq_true_of_mem hu, Bool.true_or]

private theorem reachGraphSteps_mono {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (avoid : Option α) (entry : α) {k₁ k₂ : Nat}
    (hle : k₁ ≤ k₂) {u : α} (hu : u ∈ reachGraphSteps nodes edges avoid entry k₁) :
    u ∈ reachGraphSteps nodes edges avoid entry k₂ := by
  induction hle with
  | refl => exact hu
  | step _ ih => exact reachGraphSteps_mono_succ nodes edges avoid entry _ ih

private inductive RevWalk {α : Type} (nodes : List α) (edges : List (α × α))
    (avoid : Option α) : α → α → List α → Prop where
  | single {a : α} :
      a ∈ nodes → avoid ≠ some a → RevWalk nodes edges avoid a a [a]
  | step {a b c : α} {rest : List α} :
      RevWalk nodes edges avoid a b rest → (b, c) ∈ edges →
      c ∈ nodes → avoid ≠ some c → RevWalk nodes edges avoid a c (c :: rest)

private theorem graphPath_to_revWalk {α : Type} {nodes : List α} {edges : List (α × α)}
    {avoid : Option α} {a b : α} (hp : GraphPath nodes edges avoid a b) :
    ∃ w, RevWalk nodes edges avoid a b w := by
  induction hp with
  | refl hb hna => exact ⟨[_], .single hb hna⟩
  | snoc _ hedge hc hna ih =>
    obtain ⟨w, hw⟩ := ih
    exact ⟨_ :: w, .step hw hedge hc hna⟩

private theorem revWalk_mem_nodes {α : Type} {nodes : List α} {edges : List (α × α)}
    {avoid : Option α} {a b : α} {w : List α} (hw : RevWalk nodes edges avoid a b w) :
    ∀ x ∈ w, x ∈ nodes := by
  induction hw with
  | single ha _ =>
    intro x hx
    cases List.mem_singleton.mp hx
    exact ha
  | step _ _ hc _ ih =>
    intro x hx
    rcases List.mem_cons.mp hx with rfl | hrest
    · exact hc
    · exact ih x hrest

private theorem revWalk_suffix_of_mem {α : Type} {nodes : List α} {edges : List (α × α)}
    {avoid : Option α} {a b c : α} {w : List α}
    (hw : RevWalk nodes edges avoid a b w) (hnd : w.Nodup) (hc : c ∈ w) :
    ∃ w', RevWalk nodes edges avoid a c w' ∧ w'.Nodup := by
  induction hw with
  | single ha hna =>
    cases List.mem_singleton.mp hc
    exact ⟨[_], .single ha hna, hnd⟩
  | step hrest _ _ _ ih =>
    rw [List.nodup_cons] at hnd
    rcases List.mem_cons.mp hc with rfl | hmem
    · exact ⟨_, .step hrest ‹_› ‹_› ‹_›, List.nodup_cons.mpr hnd⟩
    · exact ih hnd.2 hmem

private theorem revWalk_to_nodup {α : Type} [DecidableEq α] {nodes : List α} {edges : List (α × α)}
    {avoid : Option α} {a b : α} {w : List α} (hw : RevWalk nodes edges avoid a b w) :
    ∃ w', RevWalk nodes edges avoid a b w' ∧ w'.Nodup := by
  induction hw with
  | single ha hna =>
    exact ⟨[_], .single ha hna, List.nodup_cons.mpr ⟨List.not_mem_nil, List.nodup_nil⟩⟩
  | @step _ c _ _ hedge hc hna ih =>
    obtain ⟨w', hw', hnd⟩ := ih
    by_cases hmem : c ∈ w'
    · exact revWalk_suffix_of_mem hw' hnd hmem
    · exact ⟨c :: w', .step hw' hedge hc hna, List.nodup_cons.mpr ⟨hmem, hnd⟩⟩

private theorem length_erase_of_mem {α : Type} [DecidableEq α] {xs : List α} {a : α}
    (h : a ∈ xs) : (xs.erase a).length + 1 = xs.length := by
  induction xs with
  | nil => cases h
  | cons x rest ih =>
    simp only [List.erase_cons]
    by_cases hxa : x = a
    · subst hxa; simp
    · have hbeq : (x == a) = false := beq_false_of_ne hxa
      simp only [hbeq, Bool.false_eq_true, ↓reduceIte, List.length_cons]
      rcases List.mem_cons.mp h with rfl | hrest
      · exact absurd rfl hxa
      · have := ih hrest; omega

private theorem mem_erase_of_ne {α : Type} [DecidableEq α] {xs : List α} {a b : α}
    (hne : b ≠ a) (hb : b ∈ xs) : b ∈ xs.erase a := by
  induction xs with
  | nil => cases hb
  | cons x rest ih =>
    simp only [List.erase_cons]
    by_cases hxa : x = a
    · subst hxa
      simp only [beq_self_eq_true]
      rcases List.mem_cons.mp hb with rfl | hrest
      · exact absurd rfl hne
      · exact hrest
    · have hbeq : (x == a) = false := beq_false_of_ne hxa
      simp only [hbeq]
      rcases List.mem_cons.mp hb with rfl | hrest
      · exact List.mem_cons_self
      · exact List.mem_cons_of_mem x (ih hrest)

private theorem nodup_subset_length_le {α : Type} [DecidableEq α] :
    ∀ (w nodes : List α), w.Nodup → (∀ x ∈ w, x ∈ nodes) → w.length ≤ nodes.length
  | [], _, _, _ => Nat.zero_le _
  | a :: rest, nodes, hnd, hsub => by
    rw [List.nodup_cons] at hnd
    have ha : a ∈ nodes := hsub a List.mem_cons_self
    have hsub' : ∀ x ∈ rest, x ∈ nodes.erase a := fun x hx =>
      mem_erase_of_ne (fun eq => hnd.1 (eq ▸ hx)) (hsub x (List.mem_cons_of_mem a hx))
    have hle := nodup_subset_length_le rest (nodes.erase a) hnd.2 hsub'
    have her := length_erase_of_mem ha
    simp only [List.length_cons]
    omega

private theorem revWalk_mem_steps {α : Type} [DecidableEq α] {nodes : List α}
    {edges : List (α × α)} {avoid : Option α} {a b : α} {w : List α}
    (hw : RevWalk nodes edges avoid a b w) :
    b ∈ reachGraphSteps nodes edges avoid a (w.length - 1) := by
  induction hw with
  | single ha hna =>
    refine List.mem_filter.mpr ⟨ha, ?_⟩
    simp only [beq_self_eq_true, Bool.true_and, (notAvoided_eq_true_iff avoid _).mpr hna]
  | @step b c rest hrest hedge hc hna ih =>
    have hpos : 0 < rest.length := by
      cases hrest <;> simp
    have hlen : (c :: rest).length - 1 = (rest.length - 1) + 1 := by
      simp only [List.length_cons]; omega
    rw [hlen]
    refine List.mem_filter.mpr ⟨hc, ?_⟩
    simp only [(notAvoided_eq_true_iff avoid c).mpr hna, Bool.true_and]
    apply Bool.or_eq_true_iff.mpr
    right
    exact List.any_eq_true.mpr ⟨(b, c), hedge, by
      simp only [List.contains_eq_mem, ih, decide_true, beq_self_eq_true, Bool.and_self]⟩

theorem mem_reachGraph_iff {α : Type} [DecidableEq α] (nodes : List α) (edges : List (α × α))
    (avoid : Option α) (entry u : α) :
    u ∈ reachGraph nodes edges avoid entry ↔ GraphPath nodes edges avoid entry u := by
  rw [reachGraph_eq_steps]
  constructor
  · exact reachGraphSteps_sound nodes edges avoid entry nodes.length u
  · intro hp
    obtain ⟨w, hw⟩ := graphPath_to_revWalk hp
    obtain ⟨w', hw', hnd⟩ := revWalk_to_nodup hw
    have hsub := revWalk_mem_nodes hw'
    have hle : w'.length - 1 ≤ nodes.length :=
      Nat.le_trans (Nat.sub_le _ _) (nodup_subset_length_le w' nodes hnd hsub)
    exact reachGraphSteps_mono nodes edges avoid entry hle (revWalk_mem_steps hw')

def checkReachable {α : Type} [DecidableEq α] (nodes : List α) (edges : List (α × α))
    (entry target : α) : Bool :=
  (reachGraph nodes edges none entry).contains target

def checkDominates {α : Type} [DecidableEq α] (nodes : List α) (edges : List (α × α))
    (entry dom target : α) : Bool :=
  !(reachGraph nodes edges (some dom) entry).contains target

theorem checkReachable_eq_true_iff {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (entry target : α) :
    checkReachable nodes edges entry target = true ↔ Reachable nodes edges entry target := by
  unfold checkReachable Reachable
  rw [List.contains_eq_mem, decide_eq_true_eq, mem_reachGraph_iff]

theorem checkDominates_eq_true_iff {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (entry dom target : α) :
    checkDominates nodes edges entry dom target = true ↔ Dominates nodes edges entry dom target := by
  unfold checkDominates Dominates
  rw [Bool.not_eq_true', List.contains_eq_mem, decide_eq_false_iff_not, mem_reachGraph_iff]

instance instDecidableReachable {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (entry target : α) : Decidable (Reachable nodes edges entry target) :=
  decidable_of_bool_iff (checkReachable nodes edges entry target)
    (checkReachable_eq_true_iff nodes edges entry target)

instance instDecidableDominates {α : Type} [DecidableEq α] (nodes : List α)
    (edges : List (α × α)) (entry dom target : α) : Decidable (Dominates nodes edges entry dom target) :=
  decidable_of_bool_iff (checkDominates nodes edges entry dom target)
    (checkDominates_eq_true_iff nodes edges entry dom target)

/-! ## `LegacyRegisterFormation` for `SSA` and `BIR` -/

/-- Closed sum identifying the two register-based CFG carriers (`SSA` and `BIR`). -/
inductive LegacyRegisterIR {Ty : Type} (lang : LoweringLanguage Ty) (profile : Profile) where
  | ssa (ir : LegacySSA lang profile)
  | bir (ir : LegacyBIR lang profile)

/-- Intra-block position where a register is defined. -/
inductive DefPoint where
  | param
  | inst (index : Nat)
  deriving DecidableEq, Repr

/-- Exact definition site of a register inside a function CFG. -/
structure DefSite where
  block : BlockId
  point : DefPoint
  deriving DecidableEq, Repr

/-- Intra-block position where a register is used. -/
inductive UsePoint where
  | inst (index : Nat)
  | term
  deriving DecidableEq, Repr

/-- Exact use site of a register inside a function CFG. -/
structure UseSite where
  block : BlockId
  point : UsePoint
  deriving DecidableEq, Repr

/-- Strict intra-block ordering between a definition and a use in the same block.
Block parameters precede all body instructions and terminators; an instruction at index `i`
precedes strictly later instructions `j > i` and the block terminator. -/
def DefPoint.strictlyBefore : DefPoint → UsePoint → Bool
  | .param, _ => true
  | .inst i, .inst j => decide (i < j)
  | .inst _, .term => true

/-- Dominance of a definition site over a use site inside a function CFG:
within the same block, strict program order applies (including in unreachable blocks);
across distinct blocks, every CFG path from `entry` to `useSite.block` must pass through
`defSite.block`. -/
def DefSite.DominatesUse (nodes : List BlockId) (edges : List (BlockId × BlockId))
    (entry : BlockId) (defSite : DefSite) (useSite : UseSite) : Prop :=
  if defSite.block = useSite.block then
    defSite.point.strictlyBefore useSite.point = true
  else
    Dominates nodes edges entry defSite.block useSite.block

def DefSite.checkDominatesUse (nodes : List BlockId) (edges : List (BlockId × BlockId))
    (entry : BlockId) (defSite : DefSite) (useSite : UseSite) : Bool :=
  if defSite.block == useSite.block then
    defSite.point.strictlyBefore useSite.point
  else
    checkDominates nodes edges entry defSite.block useSite.block

theorem DefSite.checkDominatesUse_eq_true_iff (nodes : List BlockId) (edges : List (BlockId × BlockId))
    (entry : BlockId) (defSite : DefSite) (useSite : UseSite) :
    defSite.checkDominatesUse nodes edges entry useSite = true ↔
      defSite.DominatesUse nodes edges entry useSite := by
  unfold DefSite.checkDominatesUse DefSite.DominatesUse
  by_cases h : defSite.block = useSite.block
  · simp [h]
  · simp [h, checkDominates_eq_true_iff]

/-- Flatten typed `Args` into a list of existentially typed reads in evaluation order. -/
def Args.toReads {Ty : Type} {Lit : Ty → Type} :
    {types : List Ty} → Args (LegacySSARead Ty Lit) types → List (Sigma (LegacySSARead Ty Lit))
  | _, .nil => []
  | _, .cons arg rest => ⟨_, arg⟩ :: rest.toReads

/-- All register definitions `(id, ty)` introduced by one `LegacySSAInst`.
Two-result `addWithOverflow` introduces both `dst` and `flag`; duplicate-free checking
therefore forbids aliasing `dst` and `flag`. -/
def LegacySSAInst.defs {Ty : Type} {lang : LoweringLanguage Ty} : LegacySSAInst lang → List (Nat × Ty)
  | .op (ty := ty) dst .. => [(dst.id, ty)]
  | .addWithOverflow t dst flag _ _ => [(dst.id, lang.intTy t), (flag.id, lang.bool)]
  | .load (ty := ty) dst _ => [(dst.id, ty)]
  | .destructure _ bindings => bindings.map fun (_, dst) => (dst.2.id, dst.1)
  | .call _ (some ⟨ty, dst⟩) _ => [(dst.id, ty)]
  | .store .. | .beginLifetime _ | .endLifetime _ | .call _ none _ => []

/-- All `LegacySSARead` operands evaluated by one `LegacySSAInst` in left-to-right order. -/
def LegacySSAInst.reads {Ty : Type} {lang : LoweringLanguage Ty} :
    LegacySSAInst lang → List (Sigma (LegacySSARead Ty lang.literal))
  | .op _ _ args _ => args.toReads
  | .addWithOverflow t _ _ lhs rhs => [⟨lang.intTy t, lhs⟩, ⟨lang.intTy t, rhs⟩]
  | .store (ty := ty) _ src => [⟨ty, src⟩]
  | .call _ _ args => args
  | .load .. | .destructure .. | .beginLifetime _ | .endLifetime _ => []

/-- All register uses `(id, ty)` occurring in one `LegacySSAInst` (including register-backed
`destructure` sources). -/
def LegacySSAInst.regUses {Ty : Type} {lang : LoweringLanguage Ty} (inst : LegacySSAInst lang) :
    List (Nat × Ty) :=
  let fromReads := inst.reads.filterMap fun
    | ⟨ty, .value v⟩ => some (v.id, ty)
    | ⟨_, .literal _⟩ => none
  match inst with
  | .destructure (ty := ty) (.register v) _ => (v.id, ty) :: fromReads
  | _ => fromReads

def Terminator.regReads {Ty : Type} {lang : LoweringLanguage Ty} :
    Terminator (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool) →
      List (Sigma (LegacySSARead Ty lang.literal))
  | .jump edge => edge.arguments
  | .branch test yes no => ⟨lang.bool, test⟩ :: (yes.arguments ++ no.arguments)
  | .ret (some arg) => [arg]
  | .ret none | .trap _ _ | .invalid => []

def LegacyBIRTerm.successors {Arg Cond : Type} : LegacyBIRTerm Arg Cond → List (CFGEdge Arg)
  | .jump edge => [edge]
  | .branch _ yes no => [yes, no]
  | .ret _ | .trap _ => []

def LegacyBIRTerm.regReads {Ty : Type} {lang : LoweringLanguage Ty} :
    LegacyBIRTerm (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool) →
      List (Sigma (LegacySSARead Ty lang.literal))
  | .jump edge => edge.arguments
  | .branch test yes no => ⟨lang.bool, test⟩ :: (yes.arguments ++ no.arguments)
  | .ret (some arg) => [arg]
  | .ret none | .trap _ => []

/-- Unified terminator summary for `SSA` and `BIR` register CFGs. -/
inductive LegacyRegTerminator {Ty : Type} (lang : LoweringLanguage Ty) where
  | jump (next : CFGEdge (Sigma (LegacySSARead Ty lang.literal)))
  | branch (test : LegacySSARead Ty lang.literal lang.bool)
      (yes no : CFGEdge (Sigma (LegacySSARead Ty lang.literal)))
  | ret (value : Option (Sigma (LegacySSARead Ty lang.literal)))
  | trapOk
  | invalid

def LegacyRegTerminator.ofSSA {Ty : Type} {lang : LoweringLanguage Ty} :
    Terminator (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool) →
      LegacyRegTerminator lang
  | .jump edge => .jump edge
  | .branch test yes no => .branch test yes no
  | .ret value => .ret value
  | .trap _ _ => .trapOk
  | .invalid => .invalid

def LegacyRegTerminator.ofBIR {Ty : Type} {lang : LoweringLanguage Ty} (siteCount : Nat) :
    LegacyBIRTerm (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool) →
      LegacyRegTerminator lang
  | .jump edge => .jump edge
  | .branch test yes no => .branch test yes no
  | .ret value => .ret value
  | .trap slot => if slot.index < siteCount then .trapOk else .invalid

def LegacyRegTerminator.successors {Ty : Type} {lang : LoweringLanguage Ty} :
    LegacyRegTerminator lang → List (CFGEdge (Sigma (LegacySSARead Ty lang.literal)))
  | .jump edge => [edge]
  | .branch _ yes no => [yes, no]
  | .ret _ | .trapOk | .invalid => []

def LegacyRegTerminator.reads {Ty : Type} {lang : LoweringLanguage Ty} :
    LegacyRegTerminator lang → List (Sigma (LegacySSARead Ty lang.literal))
  | .jump edge => edge.arguments
  | .branch test yes no => ⟨lang.bool, test⟩ :: (yes.arguments ++ no.arguments)
  | .ret (some arg) => [arg]
  | .ret none | .trapOk | .invalid => []

def LegacyRegTerminator.regUses {Ty : Type} {lang : LoweringLanguage Ty} (term : LegacyRegTerminator lang) :
    List (Nat × Ty) :=
  term.reads.filterMap fun
    | ⟨ty, .value v⟩ => some (v.id, ty)
    | ⟨_, .literal _⟩ => none

/-- List-backed normalized CFG used by `LegacyRegisterFormation` (avoids `Array.map` so
kernel `decide` reduces directly on closed fixtures). -/
structure LegacyNormalizedCFG {Ty : Type} (lang : LoweringLanguage Ty) where
  entry : BlockId
  blocks : List (Block (Sigma (LegacySSAValue Ty)) (LocatedOp (LegacySSAInst lang)) (LegacyRegTerminator lang))

/-- Normalized register CFG view shared by `SSA` and `BIR`. -/
structure LegacyNormalizedRegProgram {Ty : Type} (lang : LoweringLanguage Ty) (profile : Profile) where
  entry : FnId
  signatures : AList FnId (FunctionSignature Ty)
  functions : AList FnId (LocalTypes Ty × LegacyNormalizedCFG lang)
  layouts : AList FnId (AList PlaceId Layout)
  mutableLocals : AList FnId (List PlaceId)
  declarations : Declarations

def LegacyRegisterIR.normalize {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    LegacyRegisterIR lang profile → LegacyNormalizedRegProgram lang profile
  | .ssa s =>
    { entry := s.entry
      signatures := s.signatures
      functions := List.map (fun (fn, locals, graph) =>
        (fn, locals, ⟨graph.entry, graph.blocks.toList.map fun blk =>
          ⟨blk.id, blk.params, blk.body, LegacyRegTerminator.ofSSA blk.ending, blk.boundaryOrigins⟩⟩)) s.functions
      layouts := s.layouts
      mutableLocals := s.mutableLocals
      declarations := s.declarations }
  | .bir b =>
    { entry := b.entry
      signatures := b.signatures
      functions := List.map (fun (fn, locals, graph) =>
        (fn, locals, ⟨graph.entry, graph.blocks.toList.map fun blk =>
          ⟨blk.id, blk.params, blk.body, LegacyRegTerminator.ofBIR b.sites.size blk.ending, blk.boundaryOrigins⟩⟩)) b.functions
      layouts := b.layouts
      mutableLocals := b.mutableLocals
      declarations := b.declarations }

/-- Whether `ty` is a fixed-width integer scalar in `language`. -/
def isIntType (language : CoreLanguage) (ty : language.operands.Ty) : Bool :=
  match language.scalarType ty with
  | some (.int _) => true
  | _ => false

/-- A type is valid in `(language, declarations, target)` if it is a scalar type or
a declared aggregate/nominal type with a valid spec layout. -/
def typeValid (language : CoreLanguage) (declarations : Declarations) (target : Target)
    (ty : language.operands.Ty) : Bool :=
  (language.scalarType ty).isSome || (language.layout declarations target ty).isSome

/-- Decidable opcode and operand/result signature check for `LegacySSAInst.op`.
Covers `.read`, all `.arithmetic` machine operators (including shift count typing),
and the early nominal constructors/destructors (`constructEmpty`, `destructureEmpty`). -/
def opcodeSignatureOk (language : CoreLanguage) (declarations : Declarations) (target : Target)
    (opcode : Operator) (types : List language.operands.Ty) (ty : language.operands.Ty)
    (addresses : List (Sigma (Place language.operands.Ty))) : Bool :=
  letI := language.typeDecidableEq
  typeValid language declarations target ty &&
  types.all (typeValid language declarations target) &&
  match opcode with
  | .read =>
    addresses.isEmpty &&
    match types with
    | [inputTy] => decide (inputTy = ty)
    | _ => false
  | .arithmetic op =>
    addresses.isEmpty &&
    match types with
    | [lhsTy, rhsTy] =>
      isIntType language ty &&
      decide (lhsTy = ty) &&
      if op.countOperand then isIntType language rhsTy else decide (rhsTy = ty)
    | _ => false
  | .named name =>
    if name == ⟨"constructEmpty"⟩ then
      addresses.isEmpty && types.isEmpty && (language.scalarType ty).isNone
    else if name == ⟨"destructureEmpty"⟩ then
      addresses.isEmpty &&
      (language.scalarType ty == some .unit) &&
      match types with
      | [argTy] => (language.scalarType argTy).isNone
      | _ => false
    else false

/-- Decidable place validity against a function's local table and `language.fieldType`. -/
def placeValid (language : CoreLanguage) (locals : LocalTypes language.operands.Ty)
    {ty : language.operands.Ty} (place : Place language.operands.Ty ty) : Bool :=
  letI := language.typeDecidableEq
  match AList.lookup locals place.root with
  | none => false
  | some rootTy =>
    match place.path.foldlM language.fieldType rootTy with
    | none => false
    | some resolvedTy => decide (resolvedTy = ty)

/-- Collect every register definition `(regId, (ty, defSite))` in a normalized function CFG
in stored block/parameter/instruction order. -/
def functionDefTable {Ty : Type} {lang : LoweringLanguage Ty}
    (graph : LegacyNormalizedCFG lang) :
    AList Nat (Ty × DefSite) :=
  graph.blocks.flatMap fun blk =>
    (blk.params.map fun p => (p.2.id, (p.1, ⟨blk.id, .param⟩))) ++
    (blk.body.zipIdx.flatMap fun (op, idx) =>
      op.instruction.defs.map fun (id, ty) => (id, (ty, ⟨blk.id, .inst idx⟩)))

/-- Formation inspects the bytes of a literal and the root/path of a place. A register
operand has no local check here. Its declaration and dominance are checked in the CFG. -/
inductive OperandFact (Ty : Type) where
  | literal (ty : Ty) (bytes : List UInt8)
  | place {ty : Ty} (p : Place Ty ty)
  | register

def OperandFact.check (language : CoreLanguage) (locals : LocalTypes language.operands.Ty) :
    OperandFact language.operands.Ty → Bool
  | .literal ty bytes => (language.literal ty bytes).isSome
  | .place p => placeValid language locals p
  | .register => true

/-- Every literal accepted by the slice decoder has a scalar source type. -/
theorem slice_literal_scalar {slice : Slice} {ty : EarlyTy} {bytes : List UInt8} {value : EarlyValue}
    (decoded : (sliceLanguage slice).literal ty bytes = some value) :
    ∃ scalar, (sliceLanguage slice).scalarType ty = some scalar := by
  cases ty with
  | scalar t => exact ⟨t, rfl⟩
  | nominal _ => cases decoded

def LegacySSARead.formationOperand {Ty : Type} {ty : Ty} : LegacySSARead Ty (Literal Ty) ty → OperandFact Ty
  | .literal lit => .literal ty lit.encoding
  | .value _ => .register

def MemoryRead.formationOperand {Ty : Type} {ty : Ty} : MemoryRead Ty (Literal Ty) ty → OperandFact Ty
  | .literal lit => .literal ty lit.encoding
  | .copy place | .move place => .place place.logical

/-- A register read contributes only its literal decoding obligation. -/
def legacyReadLiteralOk (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (read : Sigma (LegacySSARead language.operands.Ty lang.literal)) : Bool :=
  read.2.formationOperand.check language []

/-- All local formation information carried by an instruction in either representation.
The operation cases retain indexed types, including the types of address operands. -/
inductive InstructionAction (Ty : Type) where
  | transfer
  | op (opcode : Operator) (types : List Ty) (result : Ty) (addresses : List (Sigma (Place Ty)))
  | overflow (width : IntTy) (integer flag : Ty)
  | lifetime (root : PlaceId)
  | destructure (aggregate : Ty) (fields : List (FieldId × Ty))
  | call (callee : FnId) (params : List Ty) (result : Option Ty)

def InstructionAction.check (language : CoreLanguage) (decls : Declarations) (target : Target)
    (sigs : AList FnId (FunctionSignature language.operands.Ty)) (locals : LocalTypes language.operands.Ty) :
    InstructionAction language.operands.Ty → Bool :=
  letI := language.typeDecidableEq
  fun
  | .transfer => true
  | .op code tys ty addresses =>
    opcodeSignatureOk language decls target code tys ty addresses &&
    addresses.all fun p => placeValid language locals p.2
  | .overflow t int flag =>
    (language.scalarType int == some (.int t)) && (language.scalarType flag == some .bool)
  | .lifetime root => (AList.lookup locals root).isSome
  | .destructure ty fields =>
    (language.scalarType ty).isNone && decide (fields.map Prod.fst).Nodup &&
    fields.all fun (field, fieldTy) =>
      match language.fieldType ty field with
      | some actual => decide (actual = fieldTy)
      | none => false
  | .call callee params result =>
    match AList.lookup sigs callee with
    | none => false
    | some sig => decide (params = sig.parameters) && decide (result = sig.result)

structure InstructionFacts (Ty : Type) where
  operands : List (OperandFact Ty)
  action : InstructionAction Ty

def InstructionFacts.check (language : CoreLanguage) (decls : Declarations) (target : Target)
    (sigs : AList FnId (FunctionSignature language.operands.Ty)) (locals : LocalTypes language.operands.Ty)
    (facts : InstructionFacts language.operands.Ty) : Bool :=
  facts.operands.all (OperandFact.check language locals) && facts.action.check language decls target sigs locals

def Args.formationOperands {Ty : Type} {F : Ty → Type}
    (project : ∀ {ty}, F ty → OperandFact Ty) : {tys : List Ty} → Args F tys → List (OperandFact Ty)
  | _, .nil => []
  | _, .cons x xs => project x :: xs.formationOperands project

def LegacySSAInst.formationFacts {Ty : Type} {lang : LoweringLanguage Ty} : LegacySSAInst lang → InstructionFacts Ty
  | .op (opcode := code) (types := tys) (ty := ty) _ _ args addresses =>
    ⟨args.formationOperands LegacySSARead.formationOperand, .op code tys ty addresses⟩
  | .addWithOverflow t _ _ l r =>
    ⟨[l.formationOperand, r.formationOperand], .overflow t (lang.intTy t) lang.bool⟩
  | .load _ place => ⟨[.place place], .transfer⟩
  | .store place src => ⟨[src.formationOperand, .place place], .transfer⟩
  | .beginLifetime root | .endLifetime root => ⟨[], .lifetime root⟩
  | .destructure (ty := ty) src bindings =>
    ⟨match src with | .register _ => [] | .materialized p => [.place p],
     .destructure ty (bindings.map fun (field, v) => (field, v.1))⟩
  | .call fn dst args =>
    ⟨args.map (fun a => a.2.formationOperand), .call fn (args.map Sigma.fst) (dst.map Sigma.fst)⟩

def MemoryInst.formationFacts {Ty : Type} {lang : LoweringLanguage Ty} : MemoryInst lang → InstructionFacts Ty
  | .bind dst src | .assign dst src => ⟨[src.formationOperand, .place dst.logical], .transfer⟩
  | .op (opcode := code) (types := tys) (ty := ty) dst _ args _ addresses =>
    ⟨.place dst.logical :: args.formationOperands MemoryRead.formationOperand,
     .op code tys ty (addresses.map fun p => ⟨p.1, p.2.logical⟩)⟩
  | .addWithOverflow t dst flag l r =>
    ⟨[l.formationOperand, r.formationOperand, .place dst.logical, .place flag.logical],
     .overflow t (lang.intTy t) lang.bool⟩
  | .beginLifetime root | .endLifetime root => ⟨[], .lifetime root⟩
  | .destructure (ty := ty) src bindings =>
    ⟨.place src.logical :: bindings.map (fun p => .place p.2.2.logical),
     .destructure ty (bindings.map fun (field, dst) => (field, dst.1))⟩
  | .call fn dst args _ =>
    ⟨args.map (fun a => a.2.formationOperand) ++ dst.toList.map (fun p => .place p.2.logical),
     .call fn (args.map Sigma.fst) (dst.map Sigma.fst)⟩

def MemoryTerm.formationOperands {Ty : Type} {lang : LoweringLanguage Ty} :
    MemoryTerm lang → List (OperandFact Ty)
  | .ret arg => arg.toList.map fun a => a.2.formationOperand
  | .jump edge => edge.arguments.map fun a => a.2.formationOperand
  | .branch test yes no =>
    test.formationOperand :: (yes.arguments ++ no.arguments).map (fun a => a.2.formationOperand)
  | .trap .. | .invalid => []

/-- Places whose reads, writes or addresses are translated during promotion. -/
def MemoryRead.promotionPlaces {Ty : Type} {Lit : Ty → Type} {ty : Ty} :
    MemoryRead Ty Lit ty → List (Sigma (MemoryPlace Ty))
  | .literal _ => []
  | .copy p | .move p => [⟨ty, p⟩]

def Args.promotionPlaces {Ty : Type} {Lit : Ty → Type} :
    {tys : List Ty} → Args (MemoryRead Ty Lit) tys → List (Sigma (MemoryPlace Ty))
  | _, .nil => []
  | _, .cons read rest => read.promotionPlaces ++ rest.promotionPlaces

def MemoryInst.promotionPlaces {Ty : Type} {lang : LoweringLanguage Ty} :
    MemoryInst lang → List (Sigma (MemoryPlace Ty))
  | .bind d r | .assign d r => ⟨_, d⟩ :: r.promotionPlaces
  | .op d _ args _ addresses => ⟨_, d⟩ :: (args.promotionPlaces ++ addresses)
  | .addWithOverflow _ d f l r => ⟨_, d⟩ :: ⟨_, f⟩ :: (l.promotionPlaces ++ r.promotionPlaces)
  | .beginLifetime _ | .endLifetime _ => []
  | .destructure src bindings => ⟨_, src⟩ :: bindings.map Prod.snd
  | .call _ dst args _ => dst.toList ++ args.flatMap fun a => a.2.promotionPlaces

def MemoryTerm.promotionPlaces {Ty : Type} {lang : LoweringLanguage Ty} :
    MemoryTerm lang → List (Sigma (MemoryPlace Ty))
  | .ret arg => arg.toList.flatMap fun a => a.2.promotionPlaces
  | .jump edge => edge.arguments.flatMap fun a => a.2.promotionPlaces
  | .branch test yes no =>
    test.promotionPlaces ++ (yes.arguments ++ no.arguments).flatMap fun a => a.2.promotionPlaces
  | .trap .. | .invalid => []

def MemoryBlock.promotionPlaces {Ty : Type} {lang : LoweringLanguage Ty} (block : MemoryBlock lang) :
    List (Sigma (MemoryPlace Ty)) :=
  block.params ++ block.body.flatMap (fun op => op.instruction.promotionPlaces) ++ block.ending.promotionPlaces

/-- Every virtual place in this inventory denotes a whole register value. -/
def WholeVirtual {Ty : Type} (places : List (Sigma (MemoryPlace Ty))) : Prop :=
  ∀ p ∈ places, p.2.storage = .virtual → p.2.logical.path = []

def Memory.VirtualPlacesWhole {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) : Prop :=
  ∀ fn ∈ memory.functions, ∀ b ∈ fn.2.2.blocks.toList, WholeVirtual (MemoryBlock.promotionPlaces b)

/-- Addresses are taken only from materialized places. -/
def MemoryInst.addressOperands {Ty : Type} {lang : LoweringLanguage Ty} :
    MemoryInst lang → List (Sigma (MemoryPlace Ty))
  | .op _ _ _ _ addresses => addresses
  | _ => []

def Memory.AddressesMaterialized {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) : Prop :=
  ∀ fn ∈ memory.functions, ∀ b ∈ fn.2.2.blocks.toList, ∀ op ∈ b.body,
    ∀ addr ∈ op.instruction.addressOperands, addr.2.storage = .materialized

def Memory.checkAddressesMaterialized {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) : Bool :=
  memory.functions.all fun fn => fn.2.2.blocks.toList.all fun b => b.body.all fun op =>
    op.instruction.addressOperands.all fun addr => addr.2.storage == .materialized

theorem Memory.checkAddressesMaterialized_iff {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (memory : Memory lang profile) :
    memory.checkAddressesMaterialized = true ↔ memory.AddressesMaterialized := by
  simp only [checkAddressesMaterialized, AddressesMaterialized, List.all_eq_true, beq_iff_eq]

/-- Each promoted place agrees with its storage classification and has a type suitable
for an SSA definition, including the result of loading a projected field. -/
def Memory.PromotionPlacesWF (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Memory lang profile) : Prop :=
  memory.VirtualPlacesWhole ∧ memory.AddressesMaterialized ∧
    ∀ fn ∈ memory.functions, ∀ b ∈ fn.2.2.blocks.toList, ∀ p ∈ MemoryBlock.promotionPlaces b,
      AList.lookup ((AList.lookup memory.storage fn.1).getD []) p.2.logical.root = some p.2.storage ∧
      typeValid language memory.declarations profile.memoryTarget p.1 = true

def Memory.checkPromotionPlaces (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Memory lang profile) : Bool :=
  (memory.functions.all fun fn => fn.2.2.blocks.toList.all fun b =>
    (MemoryBlock.promotionPlaces b).all fun p => decide (p.2.storage = .virtual → p.2.logical.path = [])) &&
  (memory.checkAddressesMaterialized &&
    memory.functions.all fun fn =>
      let classes := (AList.lookup memory.storage fn.1).getD []
      fn.2.2.blocks.toList.all fun b => (MemoryBlock.promotionPlaces b).all fun p =>
        (AList.lookup classes p.2.logical.root == some p.2.storage) &&
        typeValid language memory.declarations profile.memoryTarget p.1)

theorem Memory.checkPromotionPlaces_iff (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Memory lang profile) :
    memory.checkPromotionPlaces language = true ↔ memory.PromotionPlacesWF language := by
  simp only [checkPromotionPlaces, PromotionPlacesWF, VirtualPlacesWhole, WholeVirtual,
    checkAddressesMaterialized_iff, List.all_eq_true, Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq]

/-- Virtual block parameters name distinct roots in the renaming environment.
Materialized destinations are written in order and may overlap. -/
def VirtualParamDestinations {Ty : Type} (params : List (Sigma (MemoryPlace Ty))) : Prop :=
  let ps := params.filter fun p => p.2.storage == .virtual
  (ps.map (fun p => p.2.logical.root)).Nodup

def Memory.VirtualParamsWF {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) : Prop :=
  ∀ fn ∈ memory.functions, ∀ b ∈ fn.2.2.blocks.toList, VirtualParamDestinations b.params

def Memory.checkVirtualParams {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) : Bool :=
  memory.functions.all fun fn => fn.2.2.blocks.toList.all fun b =>
    let ps := b.params.filter (fun p => p.2.storage == .virtual)
    decide (ps.map (fun p => p.2.logical.root)).Nodup

theorem Memory.checkVirtualParams_iff {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) :
    memory.checkVirtualParams = true ↔ memory.VirtualParamsWF := by
  simp only [checkVirtualParams, VirtualParamsWF, VirtualParamDestinations, List.all_eq_true,
    decide_eq_true_eq]

/-- These checks include instruction destinations, block parameters and terminators, whose
operands do not all occur in an opcode's argument list. They inspect every stored block. -/
def Memory.InstructionsFormed (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Memory lang profile) : Prop :=
  ∀ fn ∈ memory.functions, ∀ b ∈ fn.2.2.blocks.toList,
    (∀ param ∈ b.params, placeValid language fn.2.1 param.2.logical = true) ∧
    (∀ op ∈ b.body, op.instruction.formationFacts.check language memory.declarations
      profile.memoryTarget memory.signatures fn.2.1 = true) ∧
    ∀ operand ∈ MemoryTerm.formationOperands b.ending, operand.check language fn.2.1 = true

def Memory.checkInstructionsFormed (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Memory lang profile) : Bool :=
  memory.functions.all fun fn => fn.2.2.blocks.toList.all fun b =>
    b.params.all (fun p => placeValid language fn.2.1 p.2.logical) &&
    (b.body.all (fun op => op.instruction.formationFacts.check language memory.declarations
      profile.memoryTarget memory.signatures fn.2.1) &&
     (MemoryTerm.formationOperands b.ending).all (OperandFact.check language fn.2.1))

theorem Memory.checkInstructionsFormed_iff (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Memory lang profile) :
    memory.checkInstructionsFormed language = true ↔ memory.InstructionsFormed language := by
  simp only [checkInstructionsFormed, InstructionsFormed, List.all_eq_true, Bool.and_eq_true]

private theorem registerOperand_check (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (locals : LocalTypes language.operands.Ty) (a : Sigma (LegacySSARead _ lang.literal)) :
    a.2.formationOperand.check language locals = legacyReadLiteralOk language a := by
  obtain ⟨_, r⟩ := a
  cases r <;> rfl

private theorem registerArgs_check (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (locals : LocalTypes language.operands.Ty) {tys}
    (args : Args (LegacySSARead _ lang.literal) tys) :
    (args.formationOperands LegacySSARead.formationOperand).all (OperandFact.check language locals) =
      args.toReads.all (legacyReadLiteralOk language) := by
  induction args with
  | nil => rfl
  | cons r rs ih => simp only [Args.formationOperands, Args.toReads, List.all_cons, ih,
      registerOperand_check language locals ⟨_, r⟩]

/-- Local structural formation on a register instruction. -/
def legacyInstLocalOk (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (decls : Declarations) (target : Target) (sigs : AList FnId (FunctionSignature language.operands.Ty))
    (locals : LocalTypes language.operands.Ty) (inst : LegacySSAInst lang) : Bool :=
  inst.formationFacts.check language decls target sigs locals

/-- Equivalence to the original register-local clauses. This lets existing consumers project
literal, opcode, place, destructure and call facts without depending on the shared representation. -/
theorem legacyInstLocalOk_eq (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (declarations : Declarations) (target : Target) (signatures : AList FnId (FunctionSignature language.operands.Ty))
    (locals : LocalTypes language.operands.Ty) (inst : LegacySSAInst lang) :
    legacyInstLocalOk language declarations target signatures locals inst = (
  letI := language.typeDecidableEq
  inst.reads.all (legacyReadLiteralOk language) &&
  match inst with
  | @LegacySSAInst.op _ _ opcode types ty _ _ _ addresses =>
    opcodeSignatureOk language declarations target opcode types ty addresses &&
    addresses.all fun p => placeValid language locals p.2
  | .addWithOverflow t _ _ _ _ =>
    (language.scalarType (lang.intTy t) == some (.int t)) &&
    (language.scalarType lang.bool == some .bool)
  | .load _ src => placeValid language locals src
  | .store dst _ => placeValid language locals dst
  | .beginLifetime place | .endLifetime place => (AList.lookup locals place).isSome
  | .destructure (ty := ty) src bindings =>
    let srcOk := match src with
      | .register _ => true
      | .materialized place => placeValid language locals place
    srcOk && (language.scalarType ty).isNone &&
    decide (bindings.map Prod.fst).Nodup &&
    bindings.all fun (field, ⟨fieldTy, _⟩) =>
      match language.fieldType ty field with
      | some actualTy => decide (actualTy = fieldTy)
      | none => false
  | .call callee dst args =>
    match AList.lookup signatures callee with
    | none => false
    | some calleeSig =>
      decide (args.map Sigma.fst = calleeSig.parameters) &&
      decide (dst.map Sigma.fst = calleeSig.result)) := by
  letI := language.typeDecidableEq
  cases inst <;> simp only [LegacySSAInst.formationFacts, InstructionFacts.check, InstructionAction.check, legacyInstLocalOk,
    LegacySSAInst.reads, List.all_nil, List.all_cons, Bool.true_and, Bool.and_true, OperandFact.check,
    List.map_map, Function.comp_def, List.all_map, registerArgs_check]
  case addWithOverflow t dst flag l r => cases l <;> cases r <;> rfl
  case store p r => cases r <;> rfl
  case destructure src fields =>
    cases src <;> simp [List.all_cons, OperandFact.check, Bool.and_assoc] <;> rfl
  case call fn dst args =>
    congr 1
    induction args with
    | nil => rfl
    | cons x xs ih =>
      simp only [List.all_cons, ih]
      exact congrArg (fun valid => valid && xs.all (legacyReadLiteralOk language)) (registerOperand_check language locals x)


/-- Declarative well-formedness of one normalized register function CFG. -/
def LegacyFunctionRegisterFormed (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (prog : LegacyNormalizedRegProgram lang profile)
    (fn : FnId) (locals : LocalTypes language.operands.Ty)
    (graph : LegacyNormalizedCFG lang) :
    Prop :=
  let nodes := graph.blocks.map Block.id
  let edges := graph.blocks.flatMap fun blk =>
    blk.ending.successors.map fun edge => (blk.id, edge.target)
  let defs := functionDefTable graph
  (List.map Prod.fst locals).Nodup ∧
  (∀ entry ∈ locals, typeValid language prog.declarations profile.memoryTarget entry.2 = true) ∧
  nodes.Nodup ∧
  (∃ sig, AList.lookup prog.signatures fn = some sig ∧
    (∃ entryBlk ∈ graph.blocks, entryBlk.id = graph.entry ∧
      entryBlk.params.map Sigma.fst = sig.parameters) ∧
    (List.map Prod.fst defs).Nodup ∧
    (∀ d ∈ defs, typeValid language prog.declarations profile.memoryTarget d.2.1 = true) ∧
    ∀ blk ∈ graph.blocks,
      (∀ edge ∈ blk.ending.successors,
        ∃ tgt ∈ graph.blocks, tgt.id = edge.target ∧
          edge.arguments.map Sigma.fst = tgt.params.map Sigma.fst) ∧
      (match blk.ending with
        | .ret operand => operand.map Sigma.fst = sig.result
        | .invalid => False
        | _ => True) ∧
      (∀ r ∈ blk.ending.reads, legacyReadLiteralOk language r = true) ∧
      (∀ use ∈ blk.ending.regUses,
        ∃ defSite, AList.lookup defs use.1 = some (use.2, defSite) ∧
          defSite.DominatesUse nodes edges graph.entry ⟨blk.id, .term⟩) ∧
      ∀ pair ∈ blk.body.zipIdx,
        legacyInstLocalOk language prog.declarations profile.memoryTarget prog.signatures locals pair.1.instruction = true ∧
        ∀ use ∈ pair.1.instruction.regUses,
          ∃ defSite, AList.lookup defs use.1 = some (use.2, defSite) ∧
            defSite.DominatesUse nodes edges graph.entry ⟨blk.id, .inst pair.2⟩)

/-- Formation facts for the tables copied by promotion. Signature-only declarations are
allowed. A layout row, even an empty one, belongs to a defined function. -/
structure TablesFormed (language : CoreLanguage) (decls : Declarations) (target : Target)
    (signatures : AList FnId (FunctionSignature language.operands.Ty))
    (functions layouts : List FnId) : Prop where
  signatureTypes : ∀ s ∈ signatures,
    (∀ p ∈ s.2.parameters, typeValid language decls target p = true) ∧
    (∀ r ∈ s.2.result.toList, typeValid language decls target r = true)
  layoutOwners : ∀ fn ∈ layouts, fn ∈ functions
  functionSignatures : ∀ fn ∈ functions, (AList.lookup signatures fn).isSome = true

def checkTablesFormed (language : CoreLanguage) (decls : Declarations) (target : Target)
    (signatures : AList FnId (FunctionSignature language.operands.Ty))
    (functions layouts : List FnId) : Bool :=
  signatures.all (fun s => s.2.parameters.all (typeValid language decls target) &&
    s.2.result.toList.all (typeValid language decls target)) &&
  layouts.all (fun fn => decide (fn ∈ functions)) &&
  functions.all (fun fn => (AList.lookup signatures fn).isSome)

theorem checkTablesFormed_iff (language : CoreLanguage) (decls : Declarations) (target : Target)
    (signatures : AList FnId (FunctionSignature language.operands.Ty)) (functions layouts : List FnId) :
    checkTablesFormed language decls target signatures functions layouts = true ↔
      TablesFormed language decls target signatures functions layouts := by
  simp only [checkTablesFormed, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq]
  exact ⟨fun ⟨⟨s, l⟩, f⟩ => ⟨s, l, f⟩, fun h => ⟨⟨h.signatureTypes, h.layoutOwners⟩, h.functionSignatures⟩⟩

/-- Declarative well-formedness of a normalized register program (`SSA` or `BIR`). -/
def LegacyNormalizedRegProgram.Formed (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (prog : LegacyNormalizedRegProgram lang profile) : Prop :=
  (List.map Prod.fst prog.functions).Nodup ∧
  (List.map Prod.fst prog.signatures).Nodup ∧
  (List.map Prod.fst prog.layouts).Nodup ∧
  (List.map Prod.fst prog.mutableLocals).Nodup ∧
  (List.map Prod.fst prog.declarations).Nodup ∧
  (AList.lookup prog.functions prog.entry).isSome = true ∧
  TablesFormed language prog.declarations profile.memoryTarget prog.signatures
    (List.map Prod.fst prog.functions) (List.map Prod.fst prog.layouts) ∧
  (∀ fnEntry ∈ prog.functions,
    ∀ localEntry ∈ fnEntry.2.1,
      ∃ fnLayouts layout,
        AList.lookup prog.layouts fnEntry.1 = some fnLayouts ∧
        AList.lookup fnLayouts localEntry.1 = some layout ∧
        language.layout prog.declarations profile.memoryTarget localEntry.2 = some layout ∧
        layout.WellFormed profile.memoryTarget = true) ∧
  (∀ layEntry ∈ prog.layouts,
    (List.map Prod.fst layEntry.2).Nodup ∧
    ∃ locals graph,
      AList.lookup prog.functions layEntry.1 = some (locals, graph) ∧
      ∀ slot ∈ layEntry.2,
        ∃ ty, AList.lookup locals slot.1 = some ty ∧
          language.layout prog.declarations profile.memoryTarget ty = some slot.2 ∧
          slot.2.WellFormed profile.memoryTarget = true) ∧
  (∀ mutEntry ∈ prog.mutableLocals,
    ∃ locals graph,
      AList.lookup prog.functions mutEntry.1 = some (locals, graph) ∧
      ∀ root ∈ mutEntry.2, (AList.lookup locals root).isSome = true) ∧
  ∀ fnEntry ∈ prog.functions,
    LegacyFunctionRegisterFormed language prog fnEntry.1 fnEntry.2.1 fnEntry.2.2

/-- Closed sum identifying the two register-based CFG carriers (`SSA` and `BIR`). -/
inductive RegisterIR {Ty : Type} (lang : LoweringLanguage Ty) (profile : Profile) where
  | ssa (ir : SSA lang profile)
  | bir (ir : BIR lang profile)

def BIRTerm.successors {Arg Cond : Type} : BIRTerm Arg Cond → List (CFGEdge Arg)
  | .jump edge => [edge]
  | .branch _ yes no => [yes, no]
  | .ret _ | .trap _ => []

/-- Unified terminator summary for `SSA` and `BIR` register CFGs. -/
inductive RegTerminator {Ty : Type} (lang : LoweringLanguage Ty) where
  | jump (next : CFGEdge (Sigma (SSARead Ty lang.literal)))
  | branch (test : SSARead Ty lang.literal lang.bool)
      (yes no : CFGEdge (Sigma (SSARead Ty lang.literal)))
  | ret (value : Option (Sigma (SSARead Ty lang.literal)))
  | trapOk
  | invalid

def RegTerminator.ofSSA {Ty : Type} {lang : LoweringLanguage Ty} :
    Terminator (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool) →
      RegTerminator lang
  | .jump edge => .jump edge
  | .branch test yes no => .branch test yes no
  | .ret value => .ret value
  | .trap _ _ => .trapOk
  | .invalid => .invalid

def RegTerminator.ofBIR {Ty : Type} {lang : LoweringLanguage Ty} (siteCount : Nat) :
    BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool) →
      RegTerminator lang
  | .jump edge => .jump edge
  | .branch test yes no => .branch test yes no
  | .ret value => .ret value
  | .trap slot => if slot.index < siteCount then .trapOk else .invalid

def RegTerminator.successors {Ty : Type} {lang : LoweringLanguage Ty} :
    RegTerminator lang → List (CFGEdge (Sigma (SSARead Ty lang.literal)))
  | .jump edge => [edge]
  | .branch _ yes no => [yes, no]
  | .ret _ | .trapOk | .invalid => []

def RegTerminator.reads {Ty : Type} {lang : LoweringLanguage Ty} :
    RegTerminator lang → List (Sigma (SSARead Ty lang.literal))
  | .jump edge => edge.arguments
  | .branch test yes no => ⟨lang.bool, test⟩ :: (yes.arguments ++ no.arguments)
  | .ret (some arg) => [arg]
  | .ret none | .trapOk | .invalid => []

def RegTerminator.regUses {Ty : Type} {lang : LoweringLanguage Ty} (term : RegTerminator lang) :
    List (Nat × Ty) :=
  term.reads.filterMap fun
    | ⟨ty, .value v⟩ => some (v.id, ty)
    | ⟨_, .literal _⟩ => none

/-- List-backed normalized CFG used by `RegisterFormation` (avoids `Array.map` so
kernel `decide` reduces directly on closed fixtures). -/
structure NormalizedCFG {Ty : Type} (lang : LoweringLanguage Ty) where
  entry : BlockId
  blocks : List (Block (Sigma (SSAValue Ty)) (SSAOp lang) (RegTerminator lang))

/-- Normalized register CFG view shared by `SSA` and `BIR`. -/
structure NormalizedRegProgram {Ty : Type} (lang : LoweringLanguage Ty) (profile : Profile) where
  entry : FnId
  signatures : AList FnId (FunctionSignature Ty)
  functions : AList FnId (LocalTypes Ty × NormalizedCFG lang)
  layouts : AList FnId (AList PlaceId Layout)
  mutableLocals : AList FnId (List PlaceId)
  declarations : Declarations

def normalizeSSAGraph {Ty : Type} {lang : LoweringLanguage Ty} (graph : SSAGraph lang) :
    NormalizedCFG lang :=
  ⟨graph.entry, graph.blocks.toList.map fun b =>
    ⟨b.id, b.params, b.body, RegTerminator.ofSSA b.ending, b.boundaryOrigins⟩⟩

def RegisterIR.normalize {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    RegisterIR lang profile → NormalizedRegProgram lang profile
  | .ssa s =>
    { entry := s.entry
      signatures := s.signatures
      functions := AList.map (fun (locals, graph) => (locals, normalizeSSAGraph graph)) s.functions
      layouts := s.layouts
      mutableLocals := s.mutableLocals
      declarations := s.declarations }
  | .bir b =>
    { entry := b.entry
      signatures := b.signatures
      functions := List.map (fun (fn, locals, graph) =>
        (fn, locals, ⟨graph.entry, graph.blocks.toList.map fun blk =>
          ⟨blk.id, blk.params, blk.body, RegTerminator.ofBIR b.sites.size blk.ending, blk.boundaryOrigins⟩⟩)) b.functions
      layouts := b.layouts
      mutableLocals := b.mutableLocals
      declarations := b.declarations }

def Args.ssaReads {Ty : Type} {Lit : Ty → Type} :
    {types : List Ty} → Args (SSARead Ty Lit) types → List (Sigma (SSARead Ty Lit))
  | _, .nil => []
  | _, .cons arg rest => ⟨_, arg⟩ :: rest.ssaReads

/-- Register definitions in the same order used by the register view. -/
def SSAOp.defs {Ty : Type} {lang : LoweringLanguage Ty} (op : SSAOp lang) : List (Nat × Ty) :=
  (opDefs op).map fun d => (d.2.id, d.1)

def SSAInst.reads {Ty : Type} {lang : LoweringLanguage Ty} :
    SSAInst lang → List (Sigma (SSARead Ty lang.literal))
  | .op _ _ args _ _ => args.ssaReads
  | .addWithOverflow t _ _ lhs rhs => [⟨lang.intTy t, lhs⟩, ⟨lang.intTy t, rhs⟩]
  | .assign (ty := ty) _ src => [⟨ty, src⟩]
  | .call _ _ args _ => args
  | .destructure .. | .beginLifetime _ | .endLifetime _ => []

/-- All register uses `(id, ty)` occurring in one `SSAInst` (including register-backed
`destructure` sources). -/
def SSAInst.regUses {Ty : Type} {lang : LoweringLanguage Ty} (inst : SSAInst lang) :
    List (Nat × Ty) :=
  let fromReads := inst.reads.filterMap fun
    | ⟨ty, .value v⟩ => some (v.id, ty)
    | ⟨_, .literal _⟩ => none
  match inst with
  | .destructure (ty := ty) (.register v) _ => (v.id, ty) :: fromReads
  | _ => fromReads


def SSAOp.regUses {Ty : Type} {lang : LoweringLanguage Ty} : SSAOp lang → List (Nat × Ty)
  | .located _ inst => inst.regUses
  | .synthetic _ (.load ..) => []
  | .synthetic _ (.transfer _ args) =>
    args.filterMap fun
      | ⟨ty, .value v⟩ => some (v.id, ty)
      | ⟨_, .literal _⟩ => none

def registerFunctionDefTable {Ty : Type} {lang : LoweringLanguage Ty}
    (graph : NormalizedCFG lang) :
    AList Nat (Ty × DefSite) :=
  graph.blocks.flatMap fun blk =>
    (blk.params.map fun p => (p.2.id, (p.1, ⟨blk.id, .param⟩))) ++
    (blk.body.zipIdx.flatMap fun (op, idx) =>
      op.defs.map fun (id, ty) => (id, (ty, ⟨blk.id, .inst idx⟩)))

def pathsOverlap (left right : List FieldId) : Bool :=
  left.isPrefixOf right || right.isPrefixOf left

/-- Two logical places are disjoint when their roots differ or their paths do not overlap. -/
def placesDisjoint {Ty : Type} {ty₁ ty₂ : Ty} (left : Place Ty ty₁) (right : Place Ty ty₂) : Prop :=
  left.root ≠ right.root ∨ pathsOverlap left.path right.path = false

instance {Ty : Type} {ty₁ ty₂ : Ty} (left : Place Ty ty₁) (right : Place Ty ty₂) :
    Decidable (placesDisjoint left right) := by
  unfold placesDisjoint
  infer_instance

def SSARead.formationOperand {Ty : Type} {ty : Ty} : SSARead Ty (Literal Ty) ty → OperandFact Ty
  | .literal lit => .literal ty lit.encoding
  | .value _ => .register

def ssaReadLiteralOk (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (read : Sigma (SSARead language.operands.Ty lang.literal)) : Bool :=
  read.2.formationOperand.check language []


def SSADest.formationOperands {Ty : Type} {ty : Ty} : SSADest Ty ty → List (OperandFact Ty)
  | .reg _ => []
  | .place p => [.place p]

def SSAInst.formationFacts {Ty : Type} {lang : LoweringLanguage Ty} : SSAInst lang → InstructionFacts Ty
  | .op (opcode := code) (types := tys) (ty := ty) dst _ args _ addresses =>
    ⟨dst.formationOperands ++ args.formationOperands SSARead.formationOperand, .op code tys ty addresses⟩
  | .addWithOverflow t dst flag l r =>
    ⟨[l.formationOperand, r.formationOperand] ++ dst.formationOperands ++ flag.formationOperands,
      .overflow t (lang.intTy t) lang.bool⟩
  | .assign dst src => ⟨[src.formationOperand, .place dst], .transfer⟩
  | .beginLifetime root | .endLifetime root => ⟨[], .lifetime root⟩
  | .destructure (ty := ty) src bindings =>
    ⟨(match src with | .register _ => [] | .materialized p => [.place p]) ++
      bindings.flatMap (fun b => b.2.2.formationOperands),
      .destructure ty (bindings.map fun (field, dst) => (field, dst.1))⟩
  | .call fn dst args _ =>
    ⟨args.map (fun a => a.2.formationOperand) ++ dst.toList.flatMap (fun d => d.2.formationOperands),
      .call fn (args.map Sigma.fst) (dst.map Sigma.fst)⟩

def SSAInst.checks {Ty : Type} {lang : LoweringLanguage Ty} : SSAInst lang → List OperationCheck
  | .op _ _ _ checks _ | .call _ _ _ checks => checks
  | _ => []

def ssaOpLocalOk (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (decls : Declarations) (target : Target) (sigs : AList FnId (FunctionSignature language.operands.Ty))
    (locals : LocalTypes language.operands.Ty) : SSAOp lang → Bool
  | .located _ inst =>
    inst.checks.all (·.disposition != .residual) &&
      inst.formationFacts.check language decls target sigs locals &&
      (match inst with
       | .addWithOverflow _ (.place dst) (.place flag) .. => decide (placesDisjoint dst flag)
       | _ => true)
  | .synthetic _ (.load _ _ src) => placeValid language locals src
  | .synthetic _ (.transfer dests args) =>
    letI := language.typeDecidableEq
    decide (args.map Sigma.fst = dests.map Sigma.fst) &&
      dests.all (fun d => placeValid language locals d.2) && args.all (ssaReadLiteralOk language)

def FunctionRegisterFormed (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (prog : NormalizedRegProgram lang profile)
    (fn : FnId) (locals : LocalTypes language.operands.Ty)
    (graph : NormalizedCFG lang) :
    Prop :=
  let nodes := graph.blocks.map Block.id
  let edges := graph.blocks.flatMap fun blk =>
    blk.ending.successors.map fun edge => (blk.id, edge.target)
  let defs := registerFunctionDefTable graph
  (List.map Prod.fst locals).Nodup ∧
  (∀ entry ∈ locals, typeValid language prog.declarations profile.memoryTarget entry.2 = true) ∧
  nodes.Nodup ∧
  (∃ sig, AList.lookup prog.signatures fn = some sig ∧
    (∃ entryBlk ∈ graph.blocks, entryBlk.id = graph.entry ∧
      entryBlk.params.map Sigma.fst = sig.parameters) ∧
    (List.map Prod.fst defs).Nodup ∧
    (∀ d ∈ defs, typeValid language prog.declarations profile.memoryTarget d.2.1 = true) ∧
    ∀ blk ∈ graph.blocks,
      (∀ edge ∈ blk.ending.successors,
        ∃ tgt ∈ graph.blocks, tgt.id = edge.target ∧
          edge.arguments.map Sigma.fst = tgt.params.map Sigma.fst) ∧
      (match blk.ending with
        | .ret operand => operand.map Sigma.fst = sig.result
        | .invalid => False
        | _ => True) ∧
      (∀ r ∈ blk.ending.reads, ssaReadLiteralOk language r = true) ∧
      (∀ use ∈ blk.ending.regUses,
        ∃ defSite, AList.lookup defs use.1 = some (use.2, defSite) ∧
          defSite.DominatesUse nodes edges graph.entry ⟨blk.id, .term⟩) ∧
      ∀ pair ∈ blk.body.zipIdx,
        ssaOpLocalOk language prog.declarations profile.memoryTarget prog.signatures locals pair.1 = true ∧
        ∀ use ∈ pair.1.regUses,
          ∃ defSite, AList.lookup defs use.1 = some (use.2, defSite) ∧
            defSite.DominatesUse nodes edges graph.entry ⟨blk.id, .inst pair.2⟩)

def NormalizedRegProgram.Formed (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (prog : NormalizedRegProgram lang profile) : Prop :=
  (List.map Prod.fst prog.functions).Nodup ∧
  (List.map Prod.fst prog.signatures).Nodup ∧
  (List.map Prod.fst prog.layouts).Nodup ∧
  (List.map Prod.fst prog.mutableLocals).Nodup ∧
  (List.map Prod.fst prog.declarations).Nodup ∧
  (AList.lookup prog.functions prog.entry).isSome = true ∧
  TablesFormed language prog.declarations profile.memoryTarget prog.signatures
    (List.map Prod.fst prog.functions) (List.map Prod.fst prog.layouts) ∧
  (∀ fnEntry ∈ prog.functions,
    ∀ localEntry ∈ fnEntry.2.1,
      ∃ fnLayouts layout,
        AList.lookup prog.layouts fnEntry.1 = some fnLayouts ∧
        AList.lookup fnLayouts localEntry.1 = some layout ∧
        language.layout prog.declarations profile.memoryTarget localEntry.2 = some layout ∧
        layout.WellFormed profile.memoryTarget = true) ∧
  (∀ layEntry ∈ prog.layouts,
    (List.map Prod.fst layEntry.2).Nodup ∧
    ∃ locals graph,
      AList.lookup prog.functions layEntry.1 = some (locals, graph) ∧
      ∀ slot ∈ layEntry.2,
        ∃ ty, AList.lookup locals slot.1 = some ty ∧
          language.layout prog.declarations profile.memoryTarget ty = some slot.2 ∧
          slot.2.WellFormed profile.memoryTarget = true) ∧
  (∀ mutEntry ∈ prog.mutableLocals,
    ∃ locals graph,
      AList.lookup prog.functions mutEntry.1 = some (locals, graph) ∧
      ∀ root ∈ mutEntry.2, (AList.lookup locals root).isSome = true) ∧
  ∀ fnEntry ∈ prog.functions,
    FunctionRegisterFormed language prog fnEntry.1 fnEntry.2.1 fnEntry.2.2

def RegisterFormation {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : RegisterIR lang profile) : Prop :=
  ir.normalize.Formed language

abbrev SSA.RegisterFormation {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ssa : SSA lang profile) : Prop :=
  Concrete.Interfaces.RegisterFormation (language := language) (.ssa ssa)

abbrev BIR.RegisterFormation {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : BIR lang profile) : Prop :=
  Concrete.Interfaces.RegisterFormation (language := language) (.bir bir)

/-- Executable formation checker for one normalized register function CFG. -/
def legacyCheckFunctionRegisterFormed (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (prog : LegacyNormalizedRegProgram lang profile)
    (fn : FnId) (locals : LocalTypes language.operands.Ty)
    (graph : LegacyNormalizedCFG lang) :
    Bool :=
  letI := language.typeDecidableEq
  let nodes := graph.blocks.map Block.id
  let edges := graph.blocks.flatMap fun blk =>
    blk.ending.successors.map fun edge => (blk.id, edge.target)
  let defs := functionDefTable graph
  decide (List.map Prod.fst locals).Nodup &&
  locals.all (fun entry => typeValid language prog.declarations profile.memoryTarget entry.2) &&
  decide nodes.Nodup &&
  match AList.lookup prog.signatures fn with
  | none => false
  | some sig =>
    (graph.blocks.any fun entryBlk =>
      entryBlk.id == graph.entry && decide (entryBlk.params.map Sigma.fst = sig.parameters)) &&
    decide (List.map Prod.fst defs).Nodup &&
    defs.all (fun d => typeValid language prog.declarations profile.memoryTarget d.2.1) &&
    graph.blocks.all fun blk =>
      (blk.ending.successors.all fun edge =>
        graph.blocks.any fun tgt =>
          tgt.id == edge.target && decide (edge.arguments.map Sigma.fst = tgt.params.map Sigma.fst)) &&
      (match blk.ending with
        | .ret operand => decide (operand.map Sigma.fst = sig.result)
        | .invalid => false
        | _ => true) &&
      blk.ending.reads.all (legacyReadLiteralOk language) &&
      (blk.ending.regUses.all fun use =>
        match AList.lookup defs use.1 with
        | none => false
        | some (defTy, defSite) =>
          decide (defTy = use.2) && defSite.checkDominatesUse nodes edges graph.entry ⟨blk.id, .term⟩) &&
      blk.body.zipIdx.all fun pair =>
        legacyInstLocalOk language prog.declarations profile.memoryTarget prog.signatures locals pair.1.instruction &&
        pair.1.instruction.regUses.all fun use =>
          match AList.lookup defs use.1 with
          | none => false
          | some (defTy, defSite) =>
            decide (defTy = use.2) && defSite.checkDominatesUse nodes edges graph.entry ⟨blk.id, .inst pair.2⟩

/-- Executable formation checker for a normalized register program. -/
def LegacyNormalizedRegProgram.checkFormed (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (prog : LegacyNormalizedRegProgram lang profile) : Bool :=
  decide (List.map Prod.fst prog.functions).Nodup &&
  decide (List.map Prod.fst prog.signatures).Nodup &&
  decide (List.map Prod.fst prog.layouts).Nodup &&
  decide (List.map Prod.fst prog.mutableLocals).Nodup &&
  decide (List.map Prod.fst prog.declarations).Nodup &&
  (AList.lookup prog.functions prog.entry).isSome &&
  prog.signatures.all (fun s =>
    s.2.parameters.all (typeValid language prog.declarations profile.memoryTarget) &&
    s.2.result.toList.all (typeValid language prog.declarations profile.memoryTarget)) &&
  prog.functions.all (fun fnEntry =>
    fnEntry.2.1.all fun localEntry =>
      match AList.lookup prog.layouts fnEntry.1 with
      | none => false
      | some fnLayouts =>
        match AList.lookup fnLayouts localEntry.1 with
        | none => false
        | some layout =>
          decide (language.layout prog.declarations profile.memoryTarget localEntry.2 = some layout) &&
          layout.WellFormed profile.memoryTarget) &&
  prog.layouts.all (fun layEntry =>
    decide (List.map Prod.fst layEntry.2).Nodup &&
    match AList.lookup prog.functions layEntry.1 with
    | none => false
    | some (locals, _) =>
      layEntry.2.all fun slot =>
        match AList.lookup locals slot.1 with
        | none => false
        | some ty =>
          decide (language.layout prog.declarations profile.memoryTarget ty = some slot.2) &&
          slot.2.WellFormed profile.memoryTarget) &&
  prog.mutableLocals.all (fun mutEntry =>
    match AList.lookup prog.functions mutEntry.1 with
    | none => false
    | some (locals, _) =>
      mutEntry.2.all fun root => (AList.lookup locals root).isSome) &&
  prog.functions.all fun fnEntry =>
    legacyCheckFunctionRegisterFormed language prog fnEntry.1 fnEntry.2.1 fnEntry.2.2

private theorem checkUseDominated_iff (language : CoreLanguage)
    (nodes : List BlockId) (edges : List (BlockId × BlockId)) (entry : BlockId)
    (defs : AList Nat (language.operands.Ty × DefSite))
    (use : Nat × language.operands.Ty) (useSite : UseSite) :
    (letI := language.typeDecidableEq
      match AList.lookup defs use.1 with
      | none => false
      | some (defTy, defSite) =>
        decide (defTy = use.2) && defSite.checkDominatesUse nodes edges entry useSite) = true ↔
      ∃ defSite, AList.lookup defs use.1 = some (use.2, defSite) ∧
        defSite.DominatesUse nodes edges entry useSite := by
  letI := language.typeDecidableEq
  cases hlook : AList.lookup defs use.1 with
  | none =>
    simp
  | some pair =>
    rcases pair with ⟨defTy, defSite⟩
    simp only [Bool.and_eq_true, decide_eq_true_eq, DefSite.checkDominatesUse_eq_true_iff]
    constructor
    · rintro ⟨rfl, hdom⟩
      exact ⟨defSite, rfl, hdom⟩
    · rintro ⟨ds, heq, hdom⟩
      rcases Prod.mk.inj (Option.some.inj heq) with ⟨rfl, rfl⟩
      exact ⟨rfl, hdom⟩

private theorem legacyCheckFunctionRegisterFormed_eq_true_iff (language : CoreLanguage)
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (prog : LegacyNormalizedRegProgram lang profile)
    (fn : FnId) (locals : LocalTypes language.operands.Ty)
    (graph : LegacyNormalizedCFG lang) :
    legacyCheckFunctionRegisterFormed language prog fn locals graph = true ↔
      LegacyFunctionRegisterFormed language prog fn locals graph := by
  letI := language.typeDecidableEq
  unfold legacyCheckFunctionRegisterFormed LegacyFunctionRegisterFormed
  dsimp only
  cases hsig : AList.lookup prog.signatures fn with
  | none =>
    simp
  | some sig =>
    simp only [Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true, Option.some.injEq,
      exists_eq_left']
    constructor
    · rintro ⟨⟨⟨hlocNd, hlocTy⟩, hnodNd⟩, ⟨⟨⟨hentry, hdefNd⟩, hdefTy⟩, hblks⟩⟩
      refine ⟨hlocNd, hlocTy, hnodNd, ?_, hdefNd, hdefTy, ?_⟩
      · obtain ⟨eb, hebMem, hebCond⟩ := List.any_eq_true.mp hentry
        have hc := Bool.and_eq_true_iff.mp hebCond
        exact ⟨eb, hebMem, eq_of_beq hc.1, of_decide_eq_true hc.2⟩
      · intro blk hblk
        have hb := hblks blk hblk
        rcases hb with ⟨⟨⟨⟨hedges, hend⟩, htermLits⟩, htermUses⟩, hbody⟩
        refine ⟨?_, ?_, htermLits, ?_, ?_⟩
        · intro edge hedge
          obtain ⟨tgt, htgtMem, htgtCond⟩ := List.any_eq_true.mp (hedges edge hedge)
          have hc := Bool.and_eq_true_iff.mp htgtCond
          exact ⟨tgt, htgtMem, eq_of_beq hc.1, of_decide_eq_true hc.2⟩
        · cases he : blk.ending with
          | jump _ => trivial
          | branch _ _ _ => trivial
          | ret operand => rw [he] at hend; exact of_decide_eq_true hend
          | trapOk => trivial
          | invalid => rw [he] at hend; cases hend
        · intro use huse
          exact (checkUseDominated_iff language _ _ _ _ use ⟨blk.id, .term⟩).mp (htermUses use huse)
        · intro pair hpair
          have hp := hbody pair hpair
          refine ⟨hp.1, fun use huse => ?_⟩
          exact (checkUseDominated_iff language _ _ _ _ use ⟨blk.id, .inst pair.2⟩).mp (hp.2 use huse)
    · rintro ⟨hlocNd, hlocTy, hnodNd, ⟨eb, hebMem, hebId, hebParams⟩, hdefNd, hdefTy, hblks⟩
      refine ⟨⟨⟨hlocNd, hlocTy⟩, hnodNd⟩, ⟨⟨⟨?_, hdefNd⟩, hdefTy⟩, ?_⟩⟩
      · exact List.any_eq_true.mpr ⟨eb, hebMem, by simp [hebId, hebParams]⟩
      · intro blk hblk
        obtain ⟨hedges, hend, htermLits, htermUses, hbody⟩ := hblks blk hblk
        refine ⟨⟨⟨⟨?_, ?_⟩, htermLits⟩, ?_⟩, ?_⟩
        · intro edge hedge
          obtain ⟨tgt, htgtMem, htgtId, htgtArgs⟩ := hedges edge hedge
          exact List.any_eq_true.mpr ⟨tgt, htgtMem, by simp [htgtId, htgtArgs]⟩
        · cases he : blk.ending with
          | jump _ => rfl
          | branch _ _ _ => rfl
          | ret operand => rw [he] at hend; exact decide_eq_true hend
          | trapOk => rfl
          | invalid => rw [he] at hend; exact hend.elim
        · intro use huse
          exact (checkUseDominated_iff language _ _ _ _ use ⟨blk.id, .term⟩).mpr (htermUses use huse)
        · intro pair hpair
          obtain ⟨hloc, huses⟩ := hbody pair hpair
          exact ⟨hloc, fun use huse =>
            (checkUseDominated_iff language _ _ _ _ use ⟨blk.id, .inst pair.2⟩).mpr (huses use huse)⟩

private theorem LegacyNormalizedRegProgram.checkFormed_eq_true_iff (language : CoreLanguage)
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (prog : LegacyNormalizedRegProgram lang profile) :
    prog.checkFormed language = true ↔ prog.Formed language := by
  unfold LegacyNormalizedRegProgram.checkFormed LegacyNormalizedRegProgram.Formed
  simp only [Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true]
  constructor
  · rintro ⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨hfnNd, hsigNd⟩, hlayNd⟩, hmutNd⟩, hdeclNd⟩, hentry⟩, hsigTy⟩, hfnLay⟩, hlayInv⟩, hmutInv⟩, hfns⟩
    refine ⟨hfnNd, hsigNd, hlayNd, hmutNd, hdeclNd, hentry, ⟨hsigTy, ?_, ?_⟩, ?_, ?_, ?_, ?_⟩
    · intro fn hfn
      obtain ⟨row, hrow, rfl⟩ := List.mem_map.mp hfn
      have owners := (hlayInv row hrow).2
      cases found : AList.lookup prog.functions row.1 with
      | none => simp [found] at owners
      | some val => exact List.mem_map.mpr ⟨_, alist_lookup_mem found, rfl⟩
    · intro fn hfn
      obtain ⟨row, hrow, rfl⟩ := List.mem_map.mp hfn
      obtain ⟨sig, hs, _⟩ :=
        ((legacyCheckFunctionRegisterFormed_eq_true_iff language prog _ _ _).mp (hfns row hrow)).2.2.2
      simp [hs]
    · intro fnEntry hfn localEntry hloc
      have h := hfnLay fnEntry hfn localEntry hloc
      cases hl1 : AList.lookup prog.layouts fnEntry.1 with
      | none => simp [hl1] at h
      | some fnLayouts =>
        simp only [hl1] at h
        cases hl2 : AList.lookup fnLayouts localEntry.1 with
        | none => simp [hl2] at h
        | some layout =>
          simp only [hl2, Bool.and_eq_true, decide_eq_true_eq] at h
          exact ⟨fnLayouts, layout, rfl, hl2, h.1, h.2⟩
    · intro layEntry hlay
      obtain ⟨hnd, hrest⟩ := hlayInv layEntry hlay
      refine ⟨hnd, ?_⟩
      cases hfn : AList.lookup prog.functions layEntry.1 with
      | none => simp [hfn] at hrest
      | some pair =>
        rcases pair with ⟨locals, graph⟩
        simp only [hfn, List.all_eq_true] at hrest
        refine ⟨locals, graph, rfl, fun slot hslot => ?_⟩
        have hs := hrest slot hslot
        cases hlt : AList.lookup locals slot.1 with
        | none => simp [hlt] at hs
        | some ty =>
          simp only [hlt, Bool.and_eq_true, decide_eq_true_eq] at hs
          exact ⟨ty, rfl, hs.1, hs.2⟩
    · intro mutEntry hmut
      have h := hmutInv mutEntry hmut
      cases hfn : AList.lookup prog.functions mutEntry.1 with
      | none => simp [hfn] at h
      | some pair =>
        rcases pair with ⟨locals, graph⟩
        simp only [hfn, List.all_eq_true] at h
        exact ⟨locals, graph, rfl, h⟩
    · intro fnEntry hfn
      exact (legacyCheckFunctionRegisterFormed_eq_true_iff language prog _ _ _).mp (hfns fnEntry hfn)
  · rintro ⟨hfnNd, hsigNd, hlayNd, hmutNd, hdeclNd, hentry, hsigTy, hfnLay, hlayInv, hmutInv, hfns⟩
    refine ⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨hfnNd, hsigNd⟩, hlayNd⟩, hmutNd⟩, hdeclNd⟩, hentry⟩, hsigTy.signatureTypes⟩, ?_⟩, ?_⟩, ?_⟩, ?_⟩
    · intro fnEntry hfn localEntry hloc
      obtain ⟨fnLayouts, layout, hl1, hl2, hmatch, hwf⟩ := hfnLay fnEntry hfn localEntry hloc
      simp [hl1, hl2, hmatch, hwf]
    · intro layEntry hlay
      obtain ⟨hnd, locals, graph, hfn, hslots⟩ := hlayInv layEntry hlay
      refine ⟨hnd, ?_⟩
      simp only [hfn, List.all_eq_true]
      intro slot hslot
      obtain ⟨ty, hlt, hmatch, hwf⟩ := hslots slot hslot
      simp [hlt, hmatch, hwf]
    · intro mutEntry hmut
      obtain ⟨locals, graph, hfn, hroots⟩ := hmutInv mutEntry hmut
      simp only [hfn, List.all_eq_true]
      exact hroots
    · intro fnEntry hfn
      exact (legacyCheckFunctionRegisterFormed_eq_true_iff language prog _ _ _).mpr (hfns fnEntry hfn)

/-- Register formation contract for `SSA` and `BIR` CFGs. Enforces:
1. Function, signature, layout, mutable-local, and declaration inventory uniqueness and entry presence;
2. Recursive `Layout.WellFormed` and spec-layout agreement for every materialized local;
3. Valid block inventory, edge targets, and typed edge arguments (including in unreachable blocks);
4. Call and return signature matching and exclusion of invalid terminators / out-of-bounds trap slots;
5. Opcode/signature validity, place validity, and literal decoding;
6. Function-wide unique typed register definitions (including distinct `dst`/`flag` on `addWithOverflow`);
7. Dominance of every register use in body instructions and terminators (with strict intra-block
   order enforced even in unreachable blocks).

Note: `{language : CoreLanguage}` follows the repository's `{language : CoreLanguage}
{lang : LoweringLanguage language.operands.Ty}` parameterization (`LegacySSA.WF`, `LegacyBIR.WF`, `LegacyBuildsSSA`,
`LegacyBuildsBIR` in `Contracts.lean`/`Pipeline.lean`, because `LoweringLanguage` in `Carriers.lean` is
indexed only by `Ty`). Freeze unit F7 instantiates `language := sliceLanguage s` whenever
`lang = sliceLoweringLanguage s` (on `At s profile .ssa` / `At s profile .bir`). -/
def LegacyRegisterFormation {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : LegacyRegisterIR lang profile) : Prop :=
  ir.normalize.Formed language

/-- Executable register-formation decision procedure matching `LegacyRegisterFormation`. -/
def legacyCheckRegisterFormation {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : LegacyRegisterIR lang profile) : Bool :=
  ir.normalize.checkFormed language

theorem legacyCheckRegisterFormation_eq_true_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (ir : LegacyRegisterIR lang profile) :
    legacyCheckRegisterFormation (language := language) ir = true ↔
      LegacyRegisterFormation (language := language) ir :=
  LegacyNormalizedRegProgram.checkFormed_eq_true_iff language ir.normalize

instance instDecidableLegacyRegisterFormation {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (ir : LegacyRegisterIR lang profile) : Decidable (LegacyRegisterFormation (language := language) ir) :=
  decidable_of_bool_iff (legacyCheckRegisterFormation (language := language) ir)
    (legacyCheckRegisterFormation_eq_true_iff ir)

abbrev LegacySSA.RegisterFormation {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ssa : LegacySSA lang profile) : Prop :=
  Concrete.Interfaces.LegacyRegisterFormation (language := language) (.ssa ssa)

abbrev LegacySSA.checkRegisterFormation {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (ssa : LegacySSA lang profile) :
    Bool :=
  Concrete.Interfaces.legacyCheckRegisterFormation (language := language) (.ssa ssa)

theorem LegacySSA.checkRegisterFormation_eq_true_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (ssa : LegacySSA lang profile) :
    ssa.checkRegisterFormation (language := language) = true ↔
      ssa.RegisterFormation (language := language) :=
  Concrete.Interfaces.legacyCheckRegisterFormation_eq_true_iff (.ssa ssa)

abbrev LegacyBIR.RegisterFormation {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : LegacyBIR lang profile) : Prop :=
  Concrete.Interfaces.LegacyRegisterFormation (language := language) (.bir bir)

abbrev LegacyBIR.checkRegisterFormation {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (bir : LegacyBIR lang profile) :
    Bool :=
  Concrete.Interfaces.legacyCheckRegisterFormation (language := language) (.bir bir)

theorem LegacyBIR.checkRegisterFormation_eq_true_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (bir : LegacyBIR lang profile) :
    bir.checkRegisterFormation (language := language) = true ↔
      bir.RegisterFormation (language := language) :=
  Concrete.Interfaces.legacyCheckRegisterFormation_eq_true_iff (.bir bir)

/-! ### Projection lemmas from `LegacyRegisterFormation` -/

theorem LegacySSA.RegisterFormation.functions_nodup {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {ssa : LegacySSA lang profile}
    (h : ssa.RegisterFormation (language := language)) :
    (List.map Prod.fst ssa.functions).Nodup := by
  have hnd := h.1
  change (List.map Prod.fst (List.map (fun (fn, locals, graph) =>
    (fn, locals, (⟨graph.entry, graph.blocks.toList.map fun blk =>
      ⟨blk.id, blk.params, blk.body, LegacyRegTerminator.ofSSA blk.ending, blk.boundaryOrigins⟩⟩ :
      LegacyNormalizedCFG lang))) ssa.functions)).Nodup at hnd
  rw [List.map_map] at hnd
  exact hnd

theorem LegacySSA.RegisterFormation.entry_mem {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {ssa : LegacySSA lang profile}
    (h : ssa.RegisterFormation (language := language)) :
    ssa.entry ∈ List.map Prod.fst ssa.functions := by
  have hentry := h.2.2.2.2.2.1
  cases hlook : AList.lookup (LegacyRegisterIR.ssa ssa).normalize.functions ssa.entry with
  | none =>
    change (AList.lookup (LegacyRegisterIR.ssa ssa).normalize.functions ssa.entry).isSome = true at hentry
    rw [hlook] at hentry
    cases hentry
  | some val =>
    have hmem := alist_lookup_mem hlook
    unfold LegacyRegisterIR.normalize at hmem
    dsimp only at hmem
    obtain ⟨orig, horig, heq⟩ := List.mem_map.mp hmem
    exact List.mem_map.mpr ⟨orig, horig, (Prod.mk.inj heq).1⟩

theorem LegacySSA.RegisterFormation.no_invalid_terminator {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {ssa : LegacySSA lang profile}
    (h : ssa.RegisterFormation (language := language))
    {fn locals graph} (hfn : (fn, locals, graph) ∈ ssa.functions)
    {blk} (hblk : blk ∈ graph.blocks.toList) :
    blk.ending ≠ .invalid := by
  intro hinv
  have hnormMem : (fn, locals, (⟨graph.entry, graph.blocks.toList.map fun b =>
      ⟨b.id, b.params, b.body, LegacyRegTerminator.ofSSA b.ending, b.boundaryOrigins⟩⟩ :
      LegacyNormalizedCFG lang)) ∈
      (LegacyRegisterIR.ssa ssa).normalize.functions := by
    unfold LegacyRegisterIR.normalize
    dsimp only
    exact List.mem_map.mpr ⟨(fn, locals, graph), hfn, rfl⟩
  have hfnFormed := h.2.2.2.2.2.2.2.2.2.2 _ hnormMem
  obtain ⟨_, _, _, _, _, hblks⟩ := hfnFormed.2.2.2
  have hblkNorm : (⟨blk.id, blk.params, blk.body,
      LegacyRegTerminator.ofSSA blk.ending, blk.boundaryOrigins⟩ :
      Block _ _ (LegacyRegTerminator lang)) ∈
      (graph.blocks.toList.map fun b =>
        ⟨b.id, b.params, b.body, LegacyRegTerminator.ofSSA b.ending, b.boundaryOrigins⟩) :=
    List.mem_map.mpr ⟨blk, hblk, rfl⟩
  have hend := (hblks _ hblkNorm).2.1
  rw [hinv] at hend
  exact hend

theorem LegacyRegisterFormation.layouts_wf {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ir : LegacyRegisterIR lang profile} (h : LegacyRegisterFormation (language := language) ir)
    {fn fnLayouts} (hfn : (fn, fnLayouts) ∈ ir.normalize.layouts)
    {place layout} (hslot : (place, layout) ∈ fnLayouts) :
    layout.WellFormed profile.memoryTarget = true := by
  obtain ⟨_, _, _, _, hslots⟩ := h.2.2.2.2.2.2.2.2.1 (fn, fnLayouts) hfn
  obtain ⟨_, _, _, hwf⟩ := hslots (place, layout) hslot
  exact hwf

theorem LegacyBIR.RegisterFormation.functions_nodup {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {bir : LegacyBIR lang profile}
    (h : bir.RegisterFormation (language := language)) :
    (List.map Prod.fst bir.functions).Nodup := by
  have hnd := h.1
  change (List.map Prod.fst (List.map (fun (fn, locals, graph) =>
    (fn, locals, (⟨graph.entry, graph.blocks.toList.map fun blk =>
      ⟨blk.id, blk.params, blk.body, LegacyRegTerminator.ofBIR bir.sites.size blk.ending, blk.boundaryOrigins⟩⟩ :
      LegacyNormalizedCFG lang))) bir.functions)).Nodup at hnd
  rw [List.map_map] at hnd
  exact hnd

theorem LegacyBIR.RegisterFormation.entry_mem {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {bir : LegacyBIR lang profile}
    (h : bir.RegisterFormation (language := language)) :
    bir.entry ∈ List.map Prod.fst bir.functions := by
  have hentry := h.2.2.2.2.2.1
  cases hlook : AList.lookup (LegacyRegisterIR.bir bir).normalize.functions bir.entry with
  | none =>
    change (AList.lookup (LegacyRegisterIR.bir bir).normalize.functions bir.entry).isSome = true at hentry
    rw [hlook] at hentry
    cases hentry
  | some val =>
    have hmem := alist_lookup_mem hlook
    unfold LegacyRegisterIR.normalize at hmem
    dsimp only at hmem
    obtain ⟨orig, horig, heq⟩ := List.mem_map.mp hmem
    exact List.mem_map.mpr ⟨orig, horig, (Prod.mk.inj heq).1⟩

theorem LegacyBIR.RegisterFormation.trapSlots_in_bounds {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {bir : LegacyBIR lang profile}
    (h : bir.RegisterFormation (language := language))
    {fn locals graph} (hfn : (fn, locals, graph) ∈ bir.functions)
    {blk} (hblk : blk ∈ graph.blocks.toList) {slot : TrapIndex}
    (htrap : blk.ending = .trap slot) :
    slot.index < bir.sites.size := by
  have hnormMem : (fn, locals, (⟨graph.entry, graph.blocks.toList.map fun b =>
      ⟨b.id, b.params, b.body, LegacyRegTerminator.ofBIR bir.sites.size b.ending, b.boundaryOrigins⟩⟩ :
      LegacyNormalizedCFG lang)) ∈
      (LegacyRegisterIR.bir bir).normalize.functions := by
    unfold LegacyRegisterIR.normalize
    dsimp only
    exact List.mem_map.mpr ⟨(fn, locals, graph), hfn, rfl⟩
  have hfnFormed := h.2.2.2.2.2.2.2.2.2.2 _ hnormMem
  obtain ⟨sig, _, _, _, _, hblks⟩ := hfnFormed.2.2.2
  have hblkNorm : (⟨blk.id, blk.params, blk.body,
      LegacyRegTerminator.ofBIR bir.sites.size blk.ending, blk.boundaryOrigins⟩ :
      Block _ _ (LegacyRegTerminator lang)) ∈
      (graph.blocks.toList.map fun b =>
        ⟨b.id, b.params, b.body, LegacyRegTerminator.ofBIR bir.sites.size b.ending, b.boundaryOrigins⟩) :=
    List.mem_map.mpr ⟨blk, hblk, rfl⟩
  have hend := (hblks _ hblkNorm).2.1
  rw [htrap] at hend
  unfold LegacyRegTerminator.ofBIR at hend
  by_cases hlt : slot.index < bir.sites.size
  · exact hlt
  · simp [hlt] at hend

private theorem nodup_of_append_left {α : Type} {xs ys : List α} (h : (xs ++ ys).Nodup) : xs.Nodup := by
  induction xs with
  | nil => exact List.nodup_nil
  | cons a rest ih =>
    rw [List.cons_append, List.nodup_cons] at h
    exact List.nodup_cons.mpr ⟨fun hm => h.1 (List.mem_append_left ys hm), ih h.2⟩

private theorem nodup_of_append_right {α : Type} {xs ys : List α} (h : (xs ++ ys).Nodup) : ys.Nodup := by
  induction xs with
  | nil => exact h
  | cons _ rest ih =>
    rw [List.cons_append, List.nodup_cons] at h
    exact ih h.2

private theorem nodup_flatMap_elem {α β : Type} {xs : List α} {f : α → List β}
    (h : (xs.flatMap f).Nodup) {x : α} (hx : x ∈ xs) : (f x).Nodup := by
  induction xs with
  | nil => cases hx
  | cons a rest ih =>
    rw [List.flatMap_cons] at h
    rcases List.mem_cons.mp hx with rfl | hrest
    · exact nodup_of_append_left h
    · exact ih (nodup_of_append_right h) hrest

/-- Well-formed register IR forbids aliasing the wrapped-result and overflow-flag destinations
of `LegacySSAInst.addWithOverflow`. -/
theorem LegacyRegisterFormation.addWithOverflow_dst_ne_flag {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ir : LegacyRegisterIR lang profile} (h : LegacyRegisterFormation (language := language) ir)
    {fn locals graph} (hfn : (fn, locals, graph) ∈ ir.normalize.functions)
    {blk} (hblk : blk ∈ graph.blocks)
    {op : LocatedOp (LegacySSAInst lang)} {idx : Nat} (hop : (op, idx) ∈ blk.body.zipIdx)
    {t dst flag lhs rhs} (hinst : op.instruction = .addWithOverflow t dst flag lhs rhs) :
    dst.id ≠ flag.id := by
  have hfnFormed := h.2.2.2.2.2.2.2.2.2.2 _ hfn
  obtain ⟨_, _, _, hdefsNd, _, _⟩ := hfnFormed.2.2.2
  unfold functionDefTable at hdefsNd
  rw [List.map_flatMap] at hdefsNd
  have hblkNd := nodup_flatMap_elem hdefsNd hblk
  rw [List.map_append] at hblkNd
  have hbodyNd := nodup_of_append_right hblkNd
  rw [List.map_flatMap] at hbodyNd
  have hopNd := nodup_flatMap_elem hbodyNd hop
  dsimp only at hopNd
  rw [hinst] at hopNd
  simp only [LegacySSAInst.defs, List.map_cons, List.map_nil, List.nodup_cons, List.mem_singleton] at hopNd
  exact hopNd.1

/-! ## `legacyFirstUnsupported`: deterministic backend feature policy scanner over `BIR` -/

private def typeWidthCause {profile : Profile} (language : CoreLanguage) (fn : FnId)
    (pos : FeaturePosition) (ty : language.operands.Ty) : List (FeatureCause profile) :=
  match language.scalarType ty with
  | some (.int intTy) => [.unsupportedWidth intTy fn pos]
  | _ => []

/-- Blocks of a `LegacyBIRGraph` reachable from `graph.entry`. -/
def BIR.reachableBlocks {Ty : Type} {lang : LoweringLanguage Ty} (graph : BIRGraph lang) :
    List BlockId :=
  let nodes := graph.blocks.toList.map Block.id
  let edges := graph.blocks.toList.flatMap fun blk =>
    blk.ending.successors.map fun edge => (blk.id, edge.target)
  reachGraph nodes edges none graph.entry

/-- Functions of a `BIR` program reachable from `bir.entry` via calls inside reachable blocks. -/
def BIR.reachableFunctions {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : BIR lang profile) : List FnId :=
  let fnNames := List.map Prod.fst bir.functions
  let callEdges := bir.functions.flatMap fun (fn, _, graph) =>
    let rBlocks := BIR.reachableBlocks graph
    graph.blocks.toList.flatMap fun blk =>
      if rBlocks.contains blk.id then
        blk.body.filterMap fun op =>
          match op with
          | .located _ (.call callee _ _ _) => some (fn, callee)
          | _ => none
      else []
  reachGraph fnNames callEdges none bir.entry

/-- The storage classes of explicit SSA destinations, in instruction order. -/
def SSADest.isRegister {Ty : Type} {ty : Ty} : SSADest Ty ty → Bool
  | .reg _ => true
  | .place _ => false

def SSAInst.destinations {Ty : Type} {lang : LoweringLanguage Ty} :
    SSAInst lang → List (Sigma (SSADest Ty))
  | .op dst .. => [⟨_, dst⟩]
  | .addWithOverflow _ dst flag .. => [⟨_, dst⟩, ⟨_, flag⟩]
  | .destructure _ bindings => bindings.map Prod.snd
  | .call _ dst .. => dst.toList
  | _ => []

/-- Storage forms excluded by register-view collapse. An empty transfer is still synthetic. -/
def SSAOp.collapseStorageForms {Ty : Type} {lang : LoweringLanguage Ty} :
    SSAOp lang → List BackendPolicy.StorageForm
  | .synthetic _ (.transfer ..) => [.store]
  | .synthetic _ (.load ..) => [.load]
  | .located _ (.assign ..) => [.store]
  | .located _ inst =>
    inst.destinations.filterMap fun dst => if dst.2.isRegister then none else some .store

theorem SSAOp.located_registers_of_collapseStorageForms {Ty : Type} {lang : LoweringLanguage Ty}
    {op : SSAOp lang} (h : op.collapseStorageForms = []) :
    ∃ origin inst, op = .located origin inst ∧ ∀ dst ∈ inst.destinations, dst.2.isRegister = true := by
  cases op with
  | synthetic _ inst => cases inst <;> simp [SSAOp.collapseStorageForms] at h
  | located origin inst =>
    refine ⟨origin, inst, rfl, ?_⟩
    intro dst hd
    cases hn : dst.2.isRegister with
    | true => rfl
    | false =>
      have hm : BackendPolicy.StorageForm.store ∈
          SSAOp.collapseStorageForms (RegOp.located origin inst : SSAOp lang) := by
        cases inst <;> simp only [SSAOp.collapseStorageForms]
        all_goals
          first
          | exact List.mem_cons_self
          | exact List.mem_filterMap.mpr ⟨dst, hd, by simp [hn]⟩
      simp [h] at hm

def BIR.CollapseStorageReady {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : BIR lang profile) : Prop :=
  ∀ fn ∈ bir.functions, ∀ block ∈ fn.2.2.blocks.toList, ∀ op ∈ block.body,
    op.collapseStorageForms = []

/-- Candidate backend-feature occurrences of one `SSAInst` in fixed per-occurrence precedence:
storage form, then call form, then operation, then integer widths (destination(s) then operands). -/
private def instFeatureCandidates {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (bir : BIR lang profile) (fn : FnId) (entryReachable : Bool) (pos : FeaturePosition)
    (op : SSAOp lang) : List (FeatureCause profile) :=
  op.collapseStorageForms.map (fun form => .unsupportedStorage form fn pos) ++
  match op with
  | .located _ (.op (opcode := opcode) (types := types) (ty := ty) _ _ _ _ addresses) =>
    let storage :=
      if addresses.isEmpty then [.unsupportedStorage .registerOnly fn pos]
      else [.unsupportedStorage .addressOperand fn pos]
    let op := [.unsupportedOperation (Operator.policyOperation opcode) fn pos]
    let widths :=
      typeWidthCause language fn pos ty ++
      types.flatMap (typeWidthCause language fn pos) ++
      addresses.flatMap (fun p => typeWidthCause language fn pos p.1)
    storage ++ op ++ widths
  | .located _ (.addWithOverflow t _ _ _ _) =>
    [.unsupportedOperation .addWithOverflow fn pos, .unsupportedWidth t fn pos]
  | .synthetic _ (.transfer ..) => []
  | .synthetic _ (.load _ (ty := ty) _ _) =>
    typeWidthCause language fn pos ty
  | .located _ (.assign (ty := ty) _ _) =>
    typeWidthCause language fn pos ty
  | .located _ (.beginLifetime _) =>
    [.unsupportedStorage .beginLifetime fn pos]
  | .located _ (.endLifetime _) =>
    [.unsupportedStorage .endLifetime fn pos]
  | .located _ (.destructure (ty := ty) src bindings) =>
    let form := match src with
      | .register _ => BackendPolicy.StorageForm.destructureRegister
      | .materialized _ => .destructureMaterialized
    .unsupportedStorage form fn pos ::
      (typeWidthCause language fn pos ty ++
        bindings.flatMap fun (_, ⟨fty, _⟩) => typeWidthCause language fn pos fty)
  | .located _ (.call callee dst args _) =>
    let form :=
      if !entryReachable then BackendPolicy.CallForm.unreachableCall
      else if (AList.lookup bir.functions callee).isSome then .reachableInternalCall
      else .foreignCall
    .unsupportedCall form (some callee) fn pos ::
      ((dst.toList.flatMap fun d => typeWidthCause language fn pos d.1) ++
        args.flatMap fun a => typeWidthCause language fn pos a.1)

#guard_msgs (drop info) in #print axioms instFeatureCandidates.eq_1

private def termFeatureCandidates {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (fn : FnId) (pos : FeaturePosition)
    (ending : BIRTerm (Sigma (SSARead language.operands.Ty lang.literal))
      (SSARead language.operands.Ty lang.literal lang.bool)) :
    List (FeatureCause profile) :=
  match ending with
  | .jump edge => edge.arguments.flatMap fun a => typeWidthCause language fn pos a.1
  | .branch _ yes no =>
    (yes.arguments ++ no.arguments).flatMap fun a => typeWidthCause language fn pos a.1
  | .ret (some arg) => typeWidthCause language fn pos arg.1
  | .ret none | .trap _ => []

#guard_msgs (drop info) in #print axioms termFeatureCandidates.eq_1

/-- Every backend-feature candidate in `bir` in deterministic stored order:
for each function in `bir.functions`: signature parameters, signature result, local declarations,
and then for each block in `graph.blocks`: block parameters, body instructions (with fixed
per-occurrence precedence storage → call → operation → integer widths), and terminator. -/
def BIR.featureCandidates {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (bir : BIR lang profile) : List (FeatureCause profile) :=
  let rFns := bir.reachableFunctions
  bir.functions.flatMap fun (fn, locals, graph) =>
    let fnReach := rFns.contains fn
    let rBlocks := BIR.reachableBlocks graph
    let sigCandidates := match AList.lookup bir.signatures fn with
      | none => []
      | some sig =>
        (sig.parameters.zipIdx.flatMap fun (ty, idx) =>
          typeWidthCause language fn (.signatureParam idx) ty) ++
        (sig.result.toList.flatMap fun ty =>
          typeWidthCause language fn .signatureResult ty)
    let localCandidates := locals.flatMap fun (place, ty) =>
      typeWidthCause language fn (.localDecl place) ty
    let blockCandidates := graph.blocks.toList.flatMap fun blk =>
      let entryReachable := fnReach && rBlocks.contains blk.id
      let paramCands := blk.params.zipIdx.flatMap fun (p, idx) =>
        typeWidthCause language fn (.blockParam blk.id idx) p.1
      let bodyCands := blk.body.zipIdx.flatMap fun (op, idx) =>
        instFeatureCandidates (language := language) bir fn entryReachable
          (.instruction blk.id idx) op
      let termCands := termFeatureCandidates (language := language) fn (.terminator blk.id) blk.ending
      paramCands ++ bodyCands ++ termCands
    sigCandidates ++ localCandidates ++ blockCandidates

/-- Return the first unsupported backend feature in `bir` under `profile.policyProfile`,
scanning functions and blocks in stored order with fixed per-occurrence precedence.
Every returned cause is guaranteed to fail `BackendPolicy.supportsFeature profile.policyProfile`.

Note: `{language : CoreLanguage}` matches `RegisterFormation`, `SSA.WF`, and `BIR.WF`; freeze
unit F7 instantiates `language := sliceLanguage s` whenever `lang = sliceLoweringLanguage s`
(on `At s profile .bir`). -/
def firstUnsupported {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : BIR lang profile) : Option (FeatureCause profile) :=
  (bir.featureCandidates (language := language)).find? fun cause =>
    !BackendPolicy.supportsFeature profile.policyProfile cause.feature

theorem firstUnsupported_collapseStorageReady {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {bir : BIR lang profile}
    (ok : firstUnsupported (language := language) bir = none) : bir.CollapseStorageReady := by
  intro fn hfn block hb op ho
  cases hforms : op.collapseStorageForms with
  | nil => rfl
  | cons form forms =>
    obtain ⟨⟨candidate, idx⟩, hidx, same⟩ := List.mem_map.mp
      (show op ∈ (block.body.zipIdx).map Prod.fst by simpa using ho)
    change candidate = op at same
    subst candidate
    let pos := FeaturePosition.instruction block.id idx
    let cause : FeatureCause profile := .unsupportedStorage form fn.1 pos
    have hc : cause ∈ bir.featureCandidates (language := language) := by
      apply List.mem_flatMap.mpr
      refine ⟨fn, hfn, ?_⟩
      obtain ⟨fn, locals, graph⟩ := fn
      apply List.mem_append_right
      apply List.mem_flatMap.mpr
      refine ⟨block, hb, ?_⟩
      apply List.mem_append_left
      apply List.mem_append_right
      apply List.mem_flatMap.mpr
      refine ⟨(_, idx), hidx, ?_⟩
      apply List.mem_append_left
      exact List.mem_map.mpr ⟨form, by simp [hforms], rfl⟩
    have hf : form ∈ op.collapseStorageForms := by rw [hforms]; exact List.mem_cons_self
    have excluded : form = .store ∨ form = .load := by
      cases op with
      | synthetic _ inst =>
        cases inst <;> simp_all [SSAOp.collapseStorageForms]
      | located _ inst =>
        cases inst <;> simp only [SSAOp.collapseStorageForms] at hf
        all_goals
          first
          | exact Or.inl (List.mem_singleton.mp hf)
          | obtain ⟨dst, _, h⟩ := List.mem_filterMap.mp hf
            split at h
            · cases h
            · exact Or.inl (Option.some.inj h).symm
    have hbad : BackendPolicy.supportsFeature profile.policyProfile cause.feature = false := by
      rcases excluded with rfl | rfl <;> rfl
    have impossible := List.find?_eq_none.mp ok cause hc
    simp [hbad] at impossible

def LegacyBIR.reachableBlocks {Ty : Type} {lang : LoweringLanguage Ty} (graph : LegacyBIRGraph lang) :
    List BlockId :=
  let nodes := graph.blocks.toList.map Block.id
  let edges := graph.blocks.toList.flatMap fun blk =>
    blk.ending.successors.map fun edge => (blk.id, edge.target)
  reachGraph nodes edges none graph.entry

/-- Functions of a `BIR` program reachable from `bir.entry` via calls inside reachable blocks. -/
def LegacyBIR.reachableFunctions {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : LegacyBIR lang profile) : List FnId :=
  let fnNames := List.map Prod.fst bir.functions
  let callEdges := bir.functions.flatMap fun (fn, _, graph) =>
    let rBlocks := LegacyBIR.reachableBlocks graph
    graph.blocks.toList.flatMap fun blk =>
      if rBlocks.contains blk.id then
        blk.body.filterMap fun op =>
          match op.instruction with
          | .call callee _ _ => some (fn, callee)
          | _ => none
      else []
  reachGraph fnNames callEdges none bir.entry

/-- Candidate backend-feature occurrences of one `LegacySSAInst` in fixed per-occurrence precedence:
storage form, then call form, then operation, then integer widths (destination(s) then operands). -/
private def legacyInstFeatureCandidates {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (bir : LegacyBIR lang profile) (fn : FnId) (entryReachable : Bool) (pos : FeaturePosition)
    (inst : LegacySSAInst lang) : List (FeatureCause profile) :=
  match inst with
  | @LegacySSAInst.op _ _ opcode types ty _ _ _ addresses =>
    let storage :=
      if addresses.isEmpty then [.unsupportedStorage .registerOnly fn pos]
      else [.unsupportedStorage .addressOperand fn pos]
    let op := [.unsupportedOperation (Operator.policyOperation opcode) fn pos]
    let widths :=
      typeWidthCause language fn pos ty ++
      types.flatMap (typeWidthCause language fn pos) ++
      addresses.flatMap (fun p => typeWidthCause language fn pos p.1)
    storage ++ op ++ widths
  | .addWithOverflow t _ _ _ _ =>
    [.unsupportedOperation .addWithOverflow fn pos, .unsupportedWidth t fn pos]
  | .load (ty := ty) _ _ =>
    .unsupportedStorage .load fn pos :: typeWidthCause language fn pos ty
  | .store (ty := ty) _ _ =>
    .unsupportedStorage .store fn pos :: typeWidthCause language fn pos ty
  | .beginLifetime _ =>
    [.unsupportedStorage .beginLifetime fn pos]
  | .endLifetime _ =>
    [.unsupportedStorage .endLifetime fn pos]
  | .destructure (ty := ty) src bindings =>
    let form := match src with
      | .register _ => BackendPolicy.StorageForm.destructureRegister
      | .materialized _ => .destructureMaterialized
    .unsupportedStorage form fn pos ::
      (typeWidthCause language fn pos ty ++
        bindings.flatMap fun (_, ⟨fty, _⟩) => typeWidthCause language fn pos fty)
  | .call callee dst args =>
    let form :=
      if !entryReachable then BackendPolicy.CallForm.unreachableCall
      else if (AList.lookup bir.functions callee).isSome then .reachableInternalCall
      else .foreignCall
    .unsupportedCall form (some callee) fn pos ::
      ((dst.toList.flatMap fun d => typeWidthCause language fn pos d.1) ++
        args.flatMap fun a => typeWidthCause language fn pos a.1)

private def legacyTermFeatureCandidates {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (fn : FnId) (pos : FeaturePosition)
    (ending : LegacyBIRTerm (Sigma (LegacySSARead language.operands.Ty lang.literal))
      (LegacySSARead language.operands.Ty lang.literal lang.bool)) :
    List (FeatureCause profile) :=
  match ending with
  | .jump edge => edge.arguments.flatMap fun a => typeWidthCause language fn pos a.1
  | .branch _ yes no =>
    (yes.arguments ++ no.arguments).flatMap fun a => typeWidthCause language fn pos a.1
  | .ret (some arg) => typeWidthCause language fn pos arg.1
  | .ret none | .trap _ => []

/-- Every backend-feature candidate in `bir` in deterministic stored order:
for each function in `bir.functions`: signature parameters, signature result, local declarations,
and then for each block in `graph.blocks`: block parameters, body instructions (with fixed
per-occurrence precedence storage → call → operation → integer widths), and terminator. -/
def LegacyBIR.featureCandidates {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (bir : LegacyBIR lang profile) : List (FeatureCause profile) :=
  let rFns := bir.reachableFunctions
  bir.functions.flatMap fun (fn, locals, graph) =>
    let fnReach := rFns.contains fn
    let rBlocks := LegacyBIR.reachableBlocks graph
    let sigCandidates := match AList.lookup bir.signatures fn with
      | none => []
      | some sig =>
        (sig.parameters.zipIdx.flatMap fun (ty, idx) =>
          typeWidthCause language fn (.signatureParam idx) ty) ++
        (sig.result.toList.flatMap fun ty =>
          typeWidthCause language fn .signatureResult ty)
    let localCandidates := locals.flatMap fun (place, ty) =>
      typeWidthCause language fn (.localDecl place) ty
    let blockCandidates := graph.blocks.toList.flatMap fun blk =>
      let entryReachable := fnReach && rBlocks.contains blk.id
      let paramCands := blk.params.zipIdx.flatMap fun (p, idx) =>
        typeWidthCause language fn (.blockParam blk.id idx) p.1
      let bodyCands := blk.body.zipIdx.flatMap fun (op, idx) =>
        legacyInstFeatureCandidates (language := language) bir fn entryReachable
          (.instruction blk.id idx) op.instruction
      let termCands := legacyTermFeatureCandidates (language := language) fn (.terminator blk.id) blk.ending
      paramCands ++ bodyCands ++ termCands
    sigCandidates ++ localCandidates ++ blockCandidates


theorem BIR.lookup_toLegacy_functions {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : BIR lang profile) (fn : FnId) :
    AList.lookup bir.toLegacy.functions fn =
      (AList.lookup bir.functions fn).map (fun (locals, graph) => (locals, BIR.toLegacyGraph graph)) := by
  unfold BIR.toLegacy
  dsimp only
  induction bir.functions with
  | nil => rfl
  | cons entry entries ih =>
    obtain ⟨key, locals, graph⟩ := entry
    by_cases h : key = fn <;> simp [AList.lookup, h, ih]

theorem BIR.reachableBlocks_toLegacy {Ty : Type} {lang : LoweringLanguage Ty} (g : BIRGraph lang) :
    LegacyBIR.reachableBlocks (BIR.toLegacyGraph g) = BIR.reachableBlocks g := by
  simp only [LegacyBIR.reachableBlocks, BIR.reachableBlocks, BIR.toLegacyGraph, Array.toList_map,
    List.map_map, List.flatMap_map]
  congr 1
  apply congrArg List.flatten
  apply List.map_congr_left
  intro b _
  have h (term : BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
      ((BIR.legacyTerm term).successors.map fun edge => (b.id, edge.target)) =
        term.successors.map (fun edge => (b.id, edge.target)) := by
    cases term <;> rfl
  exact h b.ending

private def finalCallee {Ty : Type} {lang : LoweringLanguage Ty} : SSAOp lang → Option FnId
  | .located _ (.call fn ..) => some fn
  | _ => none

private def legacyCallee {Ty : Type} {lang : LoweringLanguage Ty} (op : LocatedOp (LegacySSAInst lang)) :
    Option FnId :=
  match op.instruction with | .call fn .. => some fn | _ => none

private theorem legacy_callee {Ty : Type} {lang : LoweringLanguage Ty}
    (op : SSAOp lang) (ready : op.collapseStorageForms = []) :
    (BIR.legacyOp op).bind legacyCallee = finalCallee op := by
  obtain ⟨origin, inst, rfl, slots⟩ := SSAOp.located_registers_of_collapseStorageForms ready
  cases inst with
  | op dst => cases dst <;> rfl
  | addWithOverflow _ dst flag => cases dst <;> cases flag <;> rfl
  | call _ dst =>
    rcases dst with _ | ⟨ty, dst⟩
    · rfl
    · have h := slots ⟨ty, dst⟩ List.mem_cons_self
      cases dst <;> first | contradiction | rfl
  | destructure src fields =>
    unfold BIR.legacyOp
    let conv : Option (List (FieldId × Sigma (LegacySSAValue Ty))) :=
      fields.mapM fun x => do
        let v ← BIR.legacyDest x.2.2
        return (x.1, ⟨x.2.1, v⟩)
    change (conv.bind fun fields => some (⟨origin, .destructure _ fields⟩ :
      LocatedOp (LegacySSAInst lang))).bind legacyCallee = _
    cases conv <;> rfl
  | _ => rfl

private theorem legacy_calls {Ty : Type} {lang : LoweringLanguage Ty}
    (fn : FnId) (body : List (SSAOp lang))
    (ready : ∀ op ∈ body, op.collapseStorageForms = []) :
    ((body.filterMap BIR.legacyOp).filterMap fun op => (legacyCallee op).map (fn, ·)) =
      body.filterMap fun op => (finalCallee op).map (fn, ·) := by
  induction body with
  | nil => rfl
  | cons op body ih =>
    have same := legacy_callee op (ready op List.mem_cons_self)
    have tail := ih fun op mem => ready op (List.mem_cons_of_mem _ mem)
    simp only [List.filterMap_cons, ← same]
    cases BIR.legacyOp op <;> simp only [Option.bind_none, Option.bind_some, Option.map_none,
      List.filterMap_cons, tail]

private theorem legacy_reachableFunctions {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : BIR lang profile) (ready : bir.CollapseStorageReady) :
    bir.toLegacy.reachableFunctions = bir.reachableFunctions := by
  unfold LegacyBIR.reachableFunctions BIR.reachableFunctions
  simp only [BIR.toLegacy, List.map_map, List.flatMap_map]
  congr 1
  apply congrArg List.flatten
  apply List.map_congr_left
  rintro ⟨fn, locals, graph⟩ hf
  simp only [BIR.toLegacyGraph, Array.toList_map, List.flatMap_map]
  apply congrArg List.flatten
  apply List.map_congr_left
  intro b hb
  have hr := BIR.reachableBlocks_toLegacy graph
  simp only [BIR.toLegacyGraph] at hr
  simp only [BIR.toLegacyBlock, hr]
  split
  · have l : (fun op : LocatedOp (LegacySSAInst lang) => match op.instruction with
        | .call callee .. => some (fn, callee)
        | _ => none) = (fun op => (legacyCallee op).map (fn, ·)) := by
      funext op
      cases op with
      | mk origin inst => cases inst <;> rfl
    have r : (fun op : SSAOp lang => match op with
        | .located _ (.call callee ..) => some (fn, callee)
        | _ => none) = (fun op => (finalCallee op).map (fn, ·)) := by
      funext op
      cases op with
      | synthetic => rfl
      | located origin inst => cases inst <;> rfl
    rw [l, r]
    exact legacy_calls fn b.body (ready _ hf _ hb)
  · rfl


private theorem legacy_field_types {Ty : Type}
    (fields : List (FieldId × Sigma (SSADest Ty))) (old : List (FieldId × Sigma (LegacySSAValue Ty)))
    (converted : (fields.mapM fun x => do
      let dst ← BIR.legacyDest x.2.2
      return (x.1, (⟨x.2.1, dst⟩ : Sigma (LegacySSAValue Ty)))) = some old) :
    old.map (fun f => f.2.1) = fields.map (fun f => f.2.1) := by
  induction fields generalizing old with
  | nil =>
    obtain rfl : [] = old := Option.some.inj converted
    rfl
  | cons x xs ih =>
    obtain ⟨field, ty, dst⟩ := x
    rw [List.mapM_cons] at converted
    cases dst with
    | place => cases converted
    | reg dst =>
      dsimp only [BIR.legacyDest, bind, Option.bind, pure] at converted
      split at converted
      · cases converted
      · rename_i tail
        obtain rfl := Option.some.inj converted
        simp only [List.map_cons, ih _ tail]

private theorem legacy_inst_candidates {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : BIR lang profile) (fn : FnId) (reachable : Bool) (pos : FeaturePosition)
    (op : SSAOp lang) (ready : op.collapseStorageForms = [])
    (old : LocatedOp (LegacySSAInst lang)) (converted : BIR.legacyOp op = some old) :
    legacyInstFeatureCandidates (language := language) bir.toLegacy fn reachable pos old.instruction =
      instFeatureCandidates (language := language) bir fn reachable pos op := by
  obtain ⟨origin, inst, rfl, slots⟩ := SSAOp.located_registers_of_collapseStorageForms ready
  cases inst with
  | op dst =>
    have h := slots ⟨_, dst⟩ List.mem_cons_self
    cases dst with
    | place => cases h
    | reg dst =>
      have eq := Option.some.inj converted
      subst old
      simp only [instFeatureCandidates, ready, List.map_nil, List.nil_append,
        legacyInstFeatureCandidates]
  | addWithOverflow _ dst flag =>
    have hd := slots ⟨_, dst⟩ List.mem_cons_self
    have hf := slots ⟨_, flag⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
    cases dst <;> cases flag <;> try contradiction
    have eq := Option.some.inj converted
    subst old
    simp only [instFeatureCandidates, ready, List.map_nil, List.nil_append, legacyInstFeatureCandidates]
  | assign => cases ready
  | beginLifetime =>
    have eq := Option.some.inj converted
    subst old
    rfl
  | endLifetime =>
    have eq := Option.some.inj converted
    subst old
    rfl
  | destructure src fields =>
    simp only [BIR.legacyOp, bind, Option.bind, pure] at converted
    split at converted
    · cases converted
    · rename_i h
      have types := legacy_field_types fields _ h
      obtain rfl := (Option.some.inj converted).symm
      cases src <;>
        simp only [instFeatureCandidates, ready, List.map_nil, List.nil_append,
          legacyInstFeatureCandidates]
      all_goals
        congr 2
        simp only [← List.flatMap_map]
        rw [types]
  | call callee dst args =>
    have look : (AList.lookup bir.toLegacy.functions callee).isSome = (AList.lookup bir.functions callee).isSome := by
      rw [BIR.lookup_toLegacy_functions, Option.isSome_map]
    have argTypes : (args.map BIR.legacyOperand).flatMap (fun a => typeWidthCause (profile := profile) language fn pos a.1) =
        args.flatMap (fun a => typeWidthCause (profile := profile) language fn pos a.1) := by
      simp only [List.flatMap_map]
      rfl
    cases dst with
    | none =>
      have eq := Option.some.inj converted
      subst old
      simp only [instFeatureCandidates, ready, List.map_nil, List.nil_append,
        legacyInstFeatureCandidates, look, argTypes]
      rfl
    | some dst =>
      have h := slots dst List.mem_cons_self
      obtain ⟨ty, dst⟩ := dst
      cases dst with
      | place => cases h
      | reg dst =>
        have eq := Option.some.inj converted
        subst old
        simp only [instFeatureCandidates, ready, List.map_nil, List.nil_append,
          legacyInstFeatureCandidates, look, argTypes]
        rfl


theorem SSAOp.legacyOp_isSome_of_storageReady {Ty : Type} {lang : LoweringLanguage Ty}
    (op : SSAOp lang) (ready : op.collapseStorageForms = []) : (BIR.legacyOp op).isSome = true := by
  obtain ⟨origin, inst, rfl, regs⟩ := SSAOp.located_registers_of_collapseStorageForms ready
  cases inst with
  | op dst =>
    have h := regs ⟨_, dst⟩ List.mem_cons_self
    cases dst <;> first | contradiction | rfl
  | addWithOverflow _ dst flag =>
    have h₁ := regs ⟨_, dst⟩ List.mem_cons_self
    have h₂ := regs ⟨_, flag⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
    cases dst <;> cases flag <;> first | contradiction | rfl
  | call _ dst =>
    rcases dst with _ | ⟨ty, dst⟩
    · rfl
    · have h := regs ⟨ty, dst⟩ List.mem_cons_self
      cases dst <;> first | contradiction | rfl
  | destructure src fields =>
    have conv : ∃ out : List (FieldId × Sigma (LegacySSAValue Ty)),
        (fields.mapM fun x => do
          let v ← BIR.legacyDest x.2.2
          return (x.1, (⟨x.2.1, v⟩ : Sigma (LegacySSAValue Ty)))) = some out := by
      change ∀ dst ∈ fields.map Prod.snd, dst.2.isRegister = true at regs
      clear ready
      induction fields with
      | nil => exact ⟨[], rfl⟩
      | cons x xs ih =>
        obtain ⟨out, conv⟩ := ih (fun dst found => regs dst (List.mem_cons_of_mem _ found))
        obtain ⟨field, ty, dst⟩ := x
        have h := regs ⟨ty, dst⟩ (by simp)
        cases dst with
        | place => cases h
        | reg dst =>
          refine ⟨(field, ⟨ty, ⟨dst.id⟩⟩) :: out, ?_⟩
          rw [List.mapM_cons, conv]
          rfl
    obtain ⟨out, conv⟩ := conv
    simp only [BIR.legacyOp]
    erw [conv]
    rfl
  | _ => rfl

private theorem legacy_body_candidates {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : BIR lang profile) (fn : FnId) (reachable : Bool) (block : BlockId)
    (body : List (SSAOp lang)) (ready : ∀ op ∈ body, op.collapseStorageForms = []) (start : Nat) :
    ((body.filterMap BIR.legacyOp).zipIdx start).flatMap (fun (op, i) =>
        legacyInstFeatureCandidates (language := language) bir.toLegacy fn reachable (.instruction block i) op.instruction) =
      (body.zipIdx start).flatMap (fun (op, i) =>
        instFeatureCandidates (language := language) bir fn reachable (.instruction block i) op) := by
  induction body generalizing start with
  | nil => rfl
  | cons op rest ih =>
    have good := ready op List.mem_cons_self
    cases eq : BIR.legacyOp op with
    | none =>
      have present := op.legacyOp_isSome_of_storageReady good
      simp [eq] at present
    | some translated =>
      simp only [List.filterMap_cons, eq, List.zipIdx_cons, List.flatMap_cons, legacy_inst_candidates _ _ _ _ _ good _ eq]
      rw [ih (fun op mem => ready op (List.mem_cons_of_mem _ mem))]

private theorem legacy_term_candidates {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (fn : FnId) (pos : FeaturePosition)
    (term : BIRTerm (Sigma (SSARead _ lang.literal)) (SSARead _ lang.literal lang.bool)) :
    legacyTermFeatureCandidates (language := language) (profile := profile) fn pos (BIR.legacyTerm term) =
      termFeatureCandidates (language := language) fn pos term := by
  cases term with
  | ret value => cases value <;> rfl
  | jump => simp only [BIR.legacyTerm, legacyTermFeatureCandidates, termFeatureCandidates, List.flatMap_map]; rfl
  | branch =>
    simp only [BIR.legacyTerm, legacyTermFeatureCandidates, termFeatureCandidates, ← List.map_append, List.flatMap_map]
    rfl
  | trap => rfl

private theorem legacy_params_candidates {language : CoreLanguage} {profile : Profile} (fn : FnId) (block : BlockId)
    (params : List (Sigma (SSAValue language.operands.Ty))) (start : Nat) :
    ((params.map fun p => (⟨p.1, ⟨p.2.id⟩⟩ : Sigma (LegacySSAValue _))).zipIdx start).flatMap
        (fun (p, idx) => typeWidthCause (profile := profile) language fn (.blockParam block idx) p.1) =
      (params.zipIdx start).flatMap
        (fun (p, idx) => typeWidthCause language fn (.blockParam block idx) p.1) := by
  induction params generalizing start with
  | nil => rfl
  | cons p ps ih => simp only [List.map_cons, List.zipIdx_cons, List.flatMap_cons, ih]

theorem BIR.featureCandidates_toLegacy {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : BIR lang profile) (ready : bir.CollapseStorageReady) :
    bir.toLegacy.featureCandidates (language := language) = bir.featureCandidates (language := language) := by
  unfold LegacyBIR.featureCandidates BIR.featureCandidates
  rw [legacy_reachableFunctions bir ready]
  simp only [BIR.toLegacy, List.flatMap_map]
  apply congrArg List.flatten
  apply List.map_congr_left
  rintro ⟨fn, locals, graph⟩ hf
  simp only [BIR.toLegacyGraph, Array.toList_map, List.flatMap_map]
  congr 1
  apply congrArg List.flatten
  apply List.map_congr_left
  intro b hb
  have reachable := BIR.reachableBlocks_toLegacy graph
  simp only [BIR.toLegacyGraph] at reachable
  simp only [BIR.toLegacyBlock, reachable, legacy_params_candidates, legacy_term_candidates]
  exact congrArg (fun body => _ ++ body ++ _)
    (legacy_body_candidates bir fn _ b.id b.body (ready _ hf _ hb) 0)



private theorem legacy_read_fact {Ty : Type} {ty : Ty} (read : SSARead Ty (Literal Ty) ty) :
    (BIR.legacyRead read).formationOperand = read.formationOperand := by
  cases read <;> rfl

private theorem legacy_args_facts {Ty : Type} {types : List Ty} (args : Args (SSARead Ty (Literal Ty)) types) :
    (BIR.legacyArgs args).formationOperands LegacySSARead.formationOperand =
      args.formationOperands SSARead.formationOperand := by
  induction args with
  | nil => rfl
  | cons arg rest ih => simp only [BIR.legacyArgs, Args.formationOperands, legacy_read_fact, ih]

/-- The legacy proof carrier has the same register definitions and local operand facts on the
register-only fragment. -/
theorem SSAOp.legacyInstFacts {Ty : Type} {lang : LoweringLanguage Ty}
    {origin : Origin} {inst : SSAInst lang} {old : LocatedOp (LegacySSAInst lang)}
    (ready : SSAOp.collapseStorageForms (.located origin inst) = [])
    (converted : BIR.legacyOp (.located origin inst) = some old) :
    old.instruction.defs = SSAOp.defs (.located origin inst) ∧
    old.instruction.formationFacts = inst.formationFacts := by
  obtain ⟨_, _, eq, regs⟩ := SSAOp.located_registers_of_collapseStorageForms ready
  obtain ⟨rfl, rfl⟩ := RegOp.located.inj eq
  cases inst with
  | op dst =>
    have h := regs ⟨_, dst⟩ List.mem_cons_self
    cases dst with
    | place => cases h
    | reg dst =>
      obtain rfl := (Option.some.inj converted).symm
      constructor
      · rfl
      · simp only [LegacySSAInst.formationFacts, SSAInst.formationFacts, legacy_args_facts]
        rfl
  | addWithOverflow _ dst flag =>
    have hd := regs ⟨_, dst⟩ List.mem_cons_self
    have hf := regs ⟨_, flag⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
    cases dst <;> cases flag <;> try contradiction
    obtain rfl := (Option.some.inj converted).symm
    constructor
    · rfl
    · simp only [LegacySSAInst.formationFacts, SSAInst.formationFacts, legacy_read_fact]
      rfl
  | assign => cases ready
  | beginLifetime =>
    obtain rfl := (Option.some.inj converted).symm
    exact ⟨rfl, rfl⟩
  | endLifetime =>
    obtain rfl := (Option.some.inj converted).symm
    exact ⟨rfl, rfl⟩
  | call callee dst args =>
    have reads : (args.map BIR.legacyOperand).map (fun a => a.2.formationOperand) =
        args.map (fun a => a.2.formationOperand) := by
      simp only [List.map_map, Function.comp_def, BIR.legacyOperand, legacy_read_fact]
    cases dst with
    | none =>
      obtain rfl := (Option.some.inj converted).symm
      constructor
      · rfl
      · simp [LegacySSAInst.formationFacts, SSAInst.formationFacts, reads, List.map_map,
          Function.comp_def, BIR.legacyOperand]
    | some dst =>
      have h := regs dst List.mem_cons_self
      obtain ⟨ty, dst⟩ := dst
      cases dst with
      | place => cases h
      | reg dst =>
        obtain rfl := (Option.some.inj converted).symm
        constructor
        · rfl
        · simp [LegacySSAInst.formationFacts, SSAInst.formationFacts, reads, List.map_map,
            Function.comp_def, BIR.legacyOperand, SSADest.formationOperands]
  | destructure src fields =>
    have bundled : ∀ (out : List (FieldId × Sigma (LegacySSAValue Ty))),
        (fields.mapM fun x => do
          let dst ← BIR.legacyDest x.2.2
          return (x.1, (⟨x.2.1, dst⟩ : Sigma (LegacySSAValue Ty)))) = some out →
        (out.map (fun f => (f.2.2.id, f.2.1))) =
          ((fields.flatMap (fun b => destDefs b.2.2)).map fun d => (d.2.id, d.1)) ∧
        out.map (fun (f, d) => (f, d.1)) = fields.map (fun (f, d) => (f, d.1)) ∧
        fields.flatMap (fun b => b.2.2.formationOperands) = [] := by
      clear eq ready converted regs
      induction fields with
      | nil =>
        intro out eq
        obtain rfl := (Option.some.inj eq).symm
        exact ⟨rfl, rfl, rfl⟩
      | cons field fields ih =>
        intro out conv
        obtain ⟨field, ty, dst⟩ := field
        rw [List.mapM_cons] at conv
        cases dst with
        | place => cases conv
        | reg dst =>
          dsimp only [BIR.legacyDest, bind, Option.bind, pure] at conv
          split at conv
          · cases conv
          · rename_i tail
            obtain rfl := (Option.some.inj conv).symm
            obtain ⟨defs, fieldsEq, noPlace⟩ := ih _ tail
            simp only [List.map_cons, List.flatMap_cons, destDefs, List.singleton_append,
              SSADest.formationOperands, List.nil_append, defs, fieldsEq]
            exact ⟨trivial, trivial, noPlace⟩
    simp only [BIR.legacyOp, bind, Option.bind, pure] at converted
    split at converted
    · cases converted
    · rename_i conv
      obtain rfl := (Option.some.inj converted).symm
      obtain ⟨defs, fieldsEq, noPlace⟩ := bundled _ conv
      cases src <;>
        simp only [LegacySSAInst.defs, SSAOp.defs, opDefs, defs, LegacySSAInst.formationFacts,
          SSAInst.formationFacts, fieldsEq, noPlace, List.append_nil, and_self]

/-- Return the first unsupported backend feature in `bir` under `profile.policyProfile`,
scanning functions and blocks in stored order with fixed per-occurrence precedence.
Every returned cause is guaranteed to fail `BackendPolicy.supportsFeature profile.policyProfile`.

Note: `{language : CoreLanguage}` matches `LegacyRegisterFormation`, `LegacySSA.WF`, and `LegacyBIR.WF`; freeze
unit F7 instantiates `language := sliceLanguage s` whenever `lang = sliceLoweringLanguage s`
(on `At s profile .bir`). -/
def legacyFirstUnsupported {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : LegacyBIR lang profile) : Option (FeatureCause profile) :=
  (bir.featureCandidates (language := language)).find? fun cause =>
    !BackendPolicy.supportsFeature profile.policyProfile cause.feature

/-- Project `legacyFirstUnsupported bir` to its single owning `RegisteredRule`. -/
def legacyFirstUnsupportedRule {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : LegacyBIR lang profile) : Option RegisteredRule :=
  (legacyFirstUnsupported (language := language) bir).map FeatureCause.rule

/-- Policy soundness (F4 carry-over): every cause returned by `legacyFirstUnsupported` violates
the profile's executable backend policy (`supportsFeature profile.policyProfile cause.feature = false`). -/
theorem legacyFirstUnsupported_policy_false {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {cause : FeatureCause profile}
    (h : legacyFirstUnsupported (language := language) bir = some cause) :
    BackendPolicy.supportsFeature profile.policyProfile cause.feature = false := by
  obtain ⟨_, _, _, _, hneg⟩ := list_find?_some h
  cases hs : BackendPolicy.supportsFeature profile.policyProfile cause.feature
  · rfl
  · rw [hs] at hneg; cases hneg

theorem legacyFirstUnsupported_not_supported {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {cause : FeatureCause profile}
    (h : legacyFirstUnsupported (language := language) bir = some cause) :
    ¬ BackendPolicy.FeatureSupported profile.policyProfile cause.feature := by
  intro hsup
  have htrue := (BackendPolicy.supportsFeature_eq_true_iff profile.policyProfile cause.feature).mpr hsup
  rw [legacyFirstUnsupported_policy_false h] at htrue
  cases htrue

theorem legacyFirstUnsupported_checkFeature_error {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {cause : FeatureCause profile}
    (h : legacyFirstUnsupported (language := language) bir = some cause) :
    BackendPolicy.checkFeature profile.policyProfile cause.feature = .error cause.rule.val := by
  rw [BackendPolicy.checkFeature_error_iff]
  exact ⟨legacyFirstUnsupported_not_supported h, cause.rule_val⟩

theorem legacyFirstUnsupported_rule_eq {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {cause : FeatureCause profile}
    (h : legacyFirstUnsupported (language := language) bir = some cause) :
    legacyFirstUnsupportedRule (language := language) bir = some cause.rule ∧
      cause.rule.val = cause.feature.ruleId ∧
      cause.rule.val ∈ BackendPolicy.rules := by
  refine ⟨by simp [legacyFirstUnsupportedRule, h], cause.rule_val, ?_⟩
  rw [cause.rule_val]
  exact BackendPolicy.featureRule_mem cause.feature

theorem BIR.firstUnsupported_toLegacy {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (bir : BIR lang profile) (supported : firstUnsupported (language := language) bir = none) :
    legacyFirstUnsupported (language := language) bir.toLegacy = none := by
  unfold legacyFirstUnsupported
  rw [BIR.featureCandidates_toLegacy bir (firstUnsupported_collapseStorageReady supported)]
  exact supported

theorem legacyFirstUnsupported_none_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (bir : LegacyBIR lang profile) :
    legacyFirstUnsupported (language := language) bir = none ↔
      ∀ cause ∈ bir.featureCandidates (language := language),
        BackendPolicy.FeatureSupported profile.policyProfile cause.feature := by
  unfold legacyFirstUnsupported
  rw [list_find?_none_iff]
  constructor
  · intro hall cause hmem
    have hnot := hall cause hmem
    apply (BackendPolicy.supportsFeature_eq_true_iff profile.policyProfile cause.feature).mp
    cases hs : BackendPolicy.supportsFeature profile.policyProfile cause.feature
    · rw [hs] at hnot; cases hnot
    · rfl
  · intro hall cause hmem
    have htrue := (BackendPolicy.supportsFeature_eq_true_iff profile.policyProfile cause.feature).mpr
      (hall cause hmem)
    simp [htrue]

theorem legacyFirstUnsupported_is_earliest {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {cause : FeatureCause profile}
    (h : legacyFirstUnsupported (language := language) bir = some cause) :
    ∃ pre post,
      bir.featureCandidates (language := language) = pre ++ cause :: post ∧
      (∀ prev ∈ pre, BackendPolicy.FeatureSupported profile.policyProfile prev.feature) ∧
      ¬ BackendPolicy.FeatureSupported profile.policyProfile cause.feature := by
  obtain ⟨pre, post, hsplit, hpre, _⟩ := list_find?_some h
  refine ⟨pre, post, hsplit, ?_, legacyFirstUnsupported_not_supported h⟩
  intro prev hmem
  have hnot := hpre prev hmem
  apply (BackendPolicy.supportsFeature_eq_true_iff profile.policyProfile prev.feature).mp
  cases hs : BackendPolicy.supportsFeature profile.policyProfile prev.feature
  · rw [hs] at hnot; cases hnot
  · rfl

/-! ## `LegacyAccountsFor`: intra-IR occurrence accounting with identity and composition laws -/

private def cfgReachableBlocks {P I T : Type} (succs : T → List BlockId)
    (graph : CFG P I T) : List BlockId :=
  let nodes := graph.blocks.toList.map Block.id
  let edges := graph.blocks.toList.flatMap fun blk =>
    (succs blk.ending).map fun tgt => (blk.id, tgt)
  reachGraph nodes edges none graph.entry

private def progReachableFunctions {Ty P I T : Type}
    (succs : T → List BlockId) (calleeOf : I → Option FnId)
    (entry : FnId) (functions : AList FnId (LocalTypes Ty × CFG P I T)) :
    List FnId :=
  let fnNames := List.map Prod.fst functions
  let callEdges := functions.flatMap fun (fn, _, graph) =>
    let rBlocks := cfgReachableBlocks succs graph
    graph.blocks.toList.flatMap fun blk =>
      if rBlocks.contains blk.id then
        blk.body.filterMap fun op => (calleeOf op).map (fn, ·)
      else []
  reachGraph fnNames callEdges none entry

private def mirSuccs {Ty : Type} {lang : LoweringLanguage Ty}
    (t : Terminator (Sigma (Read Ty lang.literal)) (Read Ty lang.literal lang.bool)) : List BlockId :=
  (Terminator.successors t).map CFGEdge.target

private def memSuccs {Ty : Type} {lang : LoweringLanguage Ty}
    (t : MemoryTerm lang) : List BlockId :=
  (Terminator.successors t).map CFGEdge.target

private def ssaSuccs {Ty : Type} {lang : LoweringLanguage Ty}
    (t : Terminator (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool)) :
    List BlockId :=
  (Terminator.successors t).map CFGEdge.target

private def birSuccs {Ty : Type} {lang : LoweringLanguage Ty}
    (t : LegacyBIRTerm (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool)) :
    List BlockId :=
  (LegacyBIRTerm.successors t).map CFGEdge.target

private def mirCallee {Ty : Type} {lang : LoweringLanguage Ty} : MIRInst lang → Option FnId
  | .call callee .. => some callee
  | _ => none

private def memCallee {Ty : Type} {lang : LoweringLanguage Ty} : MemoryInst lang → Option FnId
  | .call callee .. => some callee
  | _ => none

private def ssaCallee {Ty : Type} {lang : LoweringLanguage Ty} : LegacySSAInst lang → Option FnId
  | .call callee .. => some callee
  | _ => none

/-- Entry-reachable functions at any IR point (following only calls inside reachable blocks). -/
def AtLang.reachableFunctions {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → List FnId
  | .mir, mir => progReachableFunctions mirSuccs (mirCallee ∘ LocatedOp.instruction) mir.entry mir.functions
  | .memory, mem => progReachableFunctions memSuccs (memCallee ∘ LocatedOp.instruction) mem.entry mem.functions
  | .ssa, ssa => progReachableFunctions ssaSuccs (ssaCallee ∘ LocatedOp.instruction) ssa.entry ssa.functions
  | .bir, bir => progReachableFunctions birSuccs (ssaCallee ∘ LocatedOp.instruction) bir.entry bir.functions

/-- Whether `block` is unreachable from `fn`'s entry block in `ir`. -/
def AtLang.blockUnreachable {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → FnId → BlockId → Bool
  | .mir, mir, fn, block =>
    match AList.lookup mir.functions fn with
    | none => true
    | some (_, graph) => !(cfgReachableBlocks mirSuccs graph).contains block
  | .memory, mem, fn, block =>
    match AList.lookup mem.functions fn with
    | none => true
    | some (_, graph) => !(cfgReachableBlocks memSuccs graph).contains block
  | .ssa, ssa, fn, block =>
    match AList.lookup ssa.functions fn with
    | none => true
    | some (_, graph) => !(cfgReachableBlocks ssaSuccs graph).contains block
  | .bir, bir, fn, block =>
    match AList.lookup bir.functions fn with
    | none => true
    | some (_, graph) => !(cfgReachableBlocks birSuccs graph).contains block

/-- Whether an `Operator` is unconditionally pure and non-trapping. -/
def Operator.isPure : Operator → Bool
  | .read => true
  | .arithmetic (.wrapping _) => true
  | .arithmetic (.saturating _) => true
  | .arithmetic (.plain _) => false
  | .named _ => false

private def readIsCopyOrLit {Ty : Type} {Lit : Ty → Type} {ty : Ty} : Read Ty Lit ty → Bool
  | .literal _ | .copy _ => true
  | .move _ => false

private def argsCopyOrLit {Ty : Type} {Lit : Ty → Type} :
    {types : List Ty} → Args (Read Ty Lit) types → Bool
  | _, .nil => true
  | _, .cons arg rest => readIsCopyOrLit arg && argsCopyOrLit rest

private def memReadIsCopyOrLit {Ty : Type} {Lit : Ty → Type} {ty : Ty} :
    MemoryRead Ty Lit ty → Bool
  | .literal _ | .copy _ => true
  | .move _ => false

private def memArgsCopyOrLit {Ty : Type} {Lit : Ty → Type} :
    {types : List Ty} → Args (MemoryRead Ty Lit) types → Bool
  | _, .nil => true
  | _, .cons arg rest => memReadIsCopyOrLit arg && memArgsCopyOrLit rest

private def mirInstPure {Ty : Type} {lang : LoweringLanguage Ty} : MIRInst lang → Bool
  | .bind _ src => readIsCopyOrLit src
  | @MIRInst.op _ _ opcode _ _ _ _ args checks addresses =>
    addresses.isEmpty && argsCopyOrLit args &&
      checks.all (fun c => c.disposition != .residual) && Operator.isPure opcode
  | .assign .. | .endLifetime _ | .destructure .. | .call .. => false

private def memInstPure {Ty : Type} {lang : LoweringLanguage Ty} : MemoryInst lang → Bool
  | .bind dst src => dst.storage == .virtual && memReadIsCopyOrLit src
  | @MemoryInst.op _ _ opcode _ _ dst _ args checks addresses =>
    dst.storage == .virtual && addresses.isEmpty && memArgsCopyOrLit args &&
      checks.all (fun c => c.disposition != .residual) && Operator.isPure opcode
  | .addWithOverflow _ dst flag lhs rhs =>
    dst.storage == .virtual && flag.storage == .virtual &&
      memReadIsCopyOrLit lhs && memReadIsCopyOrLit rhs
  | .assign .. | .beginLifetime _ | .endLifetime _ | .destructure .. | .call .. => false

private def legacySsaInstPure {Ty : Type} {lang : LoweringLanguage Ty} : LegacySSAInst lang → Bool
  | @LegacySSAInst.op _ _ opcode _ _ _ _ _ addresses => addresses.isEmpty && Operator.isPure opcode
  | .addWithOverflow .. => true
  | .load .. | .store .. | .beginLifetime _ | .endLifetime _ | .destructure .. | .call .. => false

private def cfgOccurrencePure {Ty P I T : Type} (instPure : I → Bool)
    (functions : AList FnId (LocalTypes Ty × CFG P I T)) (occ : Occurrence) : Bool :=
  match AList.lookup functions occ.fn with
  | none => false
  | some (_, graph) =>
    match graph.blocks.find? (·.id == occ.block) with
    | none => false
    | some blk =>
      match occ.slot with
      | .instruction idx =>
        match blk.body[idx]? with
        | none => false
        | some op => instPure op
      | .boundary idx => decide (idx < blk.boundaryOrigins.length)
      | .trap => false

/-- Whether `occ` in `ir` is an unconditionally pure, non-trapping value/boundary occurrence
(never a `.trap`, `.call`, memory mutation, or lifetime op). -/
def AtLang.occurrencePure {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → Occurrence → Bool
  | .mir, mir, occ => cfgOccurrencePure (mirInstPure ∘ LocatedOp.instruction) mir.functions occ
  | .memory, mem, occ => cfgOccurrencePure (memInstPure ∘ LocatedOp.instruction) mem.functions occ
  | .ssa, ssa, occ => cfgOccurrencePure (legacySsaInstPure ∘ LocatedOp.instruction) ssa.functions occ
  | .bir, bir, occ => cfgOccurrencePure (legacySsaInstPure ∘ LocatedOp.instruction) bir.functions occ

private def readUsedPlaces {Ty : Type} {Lit : Ty → Type} {ty : Ty} : Read Ty Lit ty → List PlaceId
  | .literal _ => []
  | .copy place | .move place => [place.root]

private def argsUsedPlaces {Ty : Type} {Lit : Ty → Type} :
    {types : List Ty} → Args (Read Ty Lit) types → List PlaceId
  | _, .nil => []
  | _, .cons arg rest => readUsedPlaces arg ++ argsUsedPlaces rest

private def mirInstDefPlaces {Ty : Type} {lang : LoweringLanguage Ty} : MIRInst lang → List PlaceId
  | .bind dst _ | .op dst .. => [dst.root]
  | .assign .. | .endLifetime _ | .destructure .. | .call .. => []

private def mirInstUsedPlaces {Ty : Type} {lang : LoweringLanguage Ty} : MIRInst lang → List PlaceId
  | .bind _ src => readUsedPlaces src
  | .assign dst src => dst.root :: readUsedPlaces src
  | .op _ _ args _ addresses => argsUsedPlaces args ++ addresses.map (fun p => p.2.root)
  | .endLifetime place => [place]
  | .destructure src _ => [src.root]
  | .call _ _ args _ => args.flatMap fun a => readUsedPlaces a.2

private def mirTermUsedPlaces {Ty : Type} {lang : LoweringLanguage Ty} :
    Terminator (Sigma (Read Ty lang.literal)) (Read Ty lang.literal lang.bool) → List PlaceId
  | .jump edge => edge.arguments.flatMap fun a => readUsedPlaces a.2
  | .branch test yes no =>
    readUsedPlaces test ++ (yes.arguments ++ no.arguments).flatMap fun a => readUsedPlaces a.2
  | .ret (some arg) => readUsedPlaces arg.2
  | .ret none | .trap _ _ | .invalid => []

private def memReadUsedPlaces {Ty : Type} {Lit : Ty → Type} {ty : Ty} :
    MemoryRead Ty Lit ty → List PlaceId
  | .literal _ => []
  | .copy place | .move place => [place.logical.root]

private def memArgsUsedPlaces {Ty : Type} {Lit : Ty → Type} :
    {types : List Ty} → Args (MemoryRead Ty Lit) types → List PlaceId
  | _, .nil => []
  | _, .cons arg rest => memReadUsedPlaces arg ++ memArgsUsedPlaces rest

private def memInstDefPlaces {Ty : Type} {lang : LoweringLanguage Ty} : MemoryInst lang → List PlaceId
  | .bind dst _ | .op dst .. => [dst.logical.root]
  | .addWithOverflow _ dst flag _ _ => [dst.logical.root, flag.logical.root]
  | .assign .. | .beginLifetime _ | .endLifetime _ | .destructure .. | .call .. => []

private def memInstUsedPlaces {Ty : Type} {lang : LoweringLanguage Ty} : MemoryInst lang → List PlaceId
  | .bind _ src => memReadUsedPlaces src
  | .assign dst src =>
    (if dst.logical.path.isEmpty then [] else [dst.logical.root]) ++ memReadUsedPlaces src
  | .op _ _ args _ addresses => memArgsUsedPlaces args ++ addresses.map (fun p => p.2.logical.root)
  | .addWithOverflow _ _ _ lhs rhs => memReadUsedPlaces lhs ++ memReadUsedPlaces rhs
  | .beginLifetime _ | .endLifetime _ => []
  | .destructure src _ => [src.logical.root]
  | .call _ _ args _ => args.flatMap fun a => memReadUsedPlaces a.2

private def memTermUsedPlaces {Ty : Type} {lang : LoweringLanguage Ty} :
    MemoryTerm lang → List PlaceId
  | .jump edge => edge.arguments.flatMap fun a => memReadUsedPlaces a.2
  | .branch test yes no =>
    memReadUsedPlaces test ++ (yes.arguments ++ no.arguments).flatMap fun a => memReadUsedPlaces a.2
  | .ret (some arg) => memReadUsedPlaces arg.2
  | .ret none | .trap _ _ | .invalid => []

private def ssaInstDefIds {Ty : Type} {lang : LoweringLanguage Ty} (inst : LegacySSAInst lang) : List Nat :=
  inst.defs.map Prod.fst

private def legacySsaInstUseIds {Ty : Type} {lang : LoweringLanguage Ty} (inst : LegacySSAInst lang) : List Nat :=
  inst.regUses.map Prod.fst

private def ssaTermUseIds {Ty : Type} {lang : LoweringLanguage Ty}
    (term : Terminator (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool)) :
    List Nat :=
  (Terminator.regReads term).filterMap fun
    | ⟨_, .value v⟩ => some v.id
    | ⟨_, .literal _⟩ => none

private def birTermUseIds {Ty : Type} {lang : LoweringLanguage Ty}
    (term : LegacyBIRTerm (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool)) :
    List Nat :=
  (LegacyBIRTerm.regReads term).filterMap fun
    | ⟨_, .value v⟩ => some v.id
    | ⟨_, .literal _⟩ => none

private def cfgOccurrenceUnused {Ty P I T Id : Type} [DecidableEq Id]
    (instDefs : I → List Id) (instUses : I → List Id) (termUses : T → List Id)
    (functions : AList FnId (LocalTypes Ty × CFG P (LocatedOp I) T)) (occ : Occurrence) : Bool :=
  match AList.lookup functions occ.fn with
  | none => false
  | some (_, graph) =>
    match graph.blocks.find? (·.id == occ.block) with
    | none => false
    | some blk =>
      match occ.slot with
      | .instruction idx =>
        match blk.body[idx]? with
        | none => false
        | some op =>
          let defs := instDefs op.instruction
          let uses := graph.blocks.toList.flatMap fun b =>
            (b.body.flatMap fun instr => instUses instr.instruction) ++ termUses b.ending
          defs.all fun id => !uses.contains id
      | .boundary idx => decide (idx < blk.boundaryOrigins.length)
      | .trap => false

/-- Whether `occ` in `ir` defines no value/place used anywhere in its enclosing function CFG
(across all blocks, preserving `LegacyRegisterFormation` on unreachable blocks as well).
Boundary origins define no values and are unused metadata; `.trap` occurrences are never unused. -/
def AtLang.occurrenceUnused {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → Occurrence → Bool
  | .mir, mir, occ => cfgOccurrenceUnused mirInstDefPlaces mirInstUsedPlaces mirTermUsedPlaces mir.functions occ
  | .memory, mem, occ => cfgOccurrenceUnused memInstDefPlaces memInstUsedPlaces memTermUsedPlaces mem.functions occ
  | .ssa, ssa, occ => cfgOccurrenceUnused ssaInstDefIds legacySsaInstUseIds ssaTermUseIds ssa.functions occ
  | .bir, bir, occ => cfgOccurrenceUnused ssaInstDefIds legacySsaInstUseIds birTermUseIds bir.functions occ

private def cfgOccurrenceUsers {Ty P I T Id : Type} [DecidableEq Id]
    (instDefs : I → List Id) (instUses : I → List Id)
    (functions : AList FnId (LocalTypes Ty × CFG P I T)) (occ : Occurrence) :
    List Occurrence :=
  match AList.lookup functions occ.fn with
  | none => []
  | some (_, graph) =>
    match graph.blocks.find? (·.id == occ.block) with
    | none => []
    | some blk =>
      match occ.slot with
      | .instruction idx =>
        match blk.body[idx]? with
        | none => []
        | some op =>
          let defs := instDefs op
          graph.blocks.toList.flatMap fun b =>
            b.body.zipIdx.filterMap fun (instr, j) =>
              let uses := instUses instr
              if defs.any fun id => uses.contains id then
                some ⟨occ.fn, b.id, .instruction j⟩
              else none
      | .boundary _ | .trap => []

private def cfgOccurrenceTermUserBlocks {Ty P I T Id : Type} [DecidableEq Id]
    (instDefs : I → List Id) (termUses : T → List Id)
    (functions : AList FnId (LocalTypes Ty × CFG P I T)) (occ : Occurrence) :
    List BlockId :=
  match AList.lookup functions occ.fn with
  | none => []
  | some (_, graph) =>
    match graph.blocks.find? (·.id == occ.block) with
    | none => []
    | some blk =>
      match occ.slot with
      | .instruction idx =>
        match blk.body[idx]? with
        | none => []
        | some op =>
          let defs := instDefs op
          graph.blocks.toList.filterMap fun b =>
            let uses := termUses b.ending
            if defs.any fun id => uses.contains id then
              some b.id
            else none
      | .boundary _ | .trap => []

/-- Instruction occurrences in `occ`'s enclosing function CFG that use any value/place defined
by `occ` (including self-uses, so cyclic value dependencies cannot justify themselves).
Boundary origins define no values and have no users; `.trap` and absent occurrences are rejected
by `AtLang.occurrencePure`. -/
def AtLang.occurrenceUsers {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → Occurrence → List Occurrence
  | .mir, mir, occ => cfgOccurrenceUsers (mirInstDefPlaces ∘ LocatedOp.instruction) (mirInstUsedPlaces ∘ LocatedOp.instruction) mir.functions occ
  | .memory, mem, occ => cfgOccurrenceUsers (memInstDefPlaces ∘ LocatedOp.instruction) (memInstUsedPlaces ∘ LocatedOp.instruction) mem.functions occ
  | .ssa, ssa, occ => cfgOccurrenceUsers (ssaInstDefIds ∘ LocatedOp.instruction) (legacySsaInstUseIds ∘ LocatedOp.instruction) ssa.functions occ
  | .bir, bir, occ => cfgOccurrenceUsers (ssaInstDefIds ∘ LocatedOp.instruction) (legacySsaInstUseIds ∘ LocatedOp.instruction) bir.functions occ

/-- Blocks in `occ`'s enclosing function CFG whose terminator uses any value/place defined
by `occ`. -/
def AtLang.occurrenceTermUserBlocks {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → Occurrence → List BlockId
  | .mir, mir, occ => cfgOccurrenceTermUserBlocks (mirInstDefPlaces ∘ LocatedOp.instruction) mirTermUsedPlaces mir.functions occ
  | .memory, mem, occ => cfgOccurrenceTermUserBlocks (memInstDefPlaces ∘ LocatedOp.instruction) memTermUsedPlaces mem.functions occ
  | .ssa, ssa, occ => cfgOccurrenceTermUserBlocks (ssaInstDefIds ∘ LocatedOp.instruction) ssaTermUseIds ssa.functions occ
  | .bir, bir, occ => cfgOccurrenceTermUserBlocks (ssaInstDefIds ∘ LocatedOp.instruction) birTermUseIds bir.functions occ

/-- Look up the `Origin` attached to occurrence `occ` in `ir`. -/
def AtLang.originOf {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} {point : IRPoint}
    (ir : AtLang lang profile point) (occ : Occurrence) : Option Origin :=
  AList.lookup (AtLang.occurrences ir) occ

/-- Project carrying source files and paths for `ir` at any IR insertion point. -/
def AtLang.project {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → Project
  | .mir, mir => MIR.project mir
  | .memory, mem => Memory.project mem
  | .ssa, ssa => LegacySSA.project ssa
  | .bir, bir => LegacyBIR.project bir

/-- Extract the `TrapEntry` (`kind` and `origin`) of a `Terminator` when it is `.trap`. -/
def Terminator.trapEntry {A C : Type} : Terminator A C → Option TrapEntry
  | .trap kind origin => some ⟨kind, origin⟩
  | _ => none

private def cfgTrapEntries {Ty P I T : Type} (trapEntry : T → Option TrapEntry)
    (functions : AList FnId (LocalTypes Ty × CFG P I T)) :
    AList Occurrence TrapEntry :=
  functions.flatMap fun (fn, _, graph) =>
    graph.blocks.toList.flatMap fun blk =>
      match trapEntry blk.ending with
      | some entry => [(⟨fn, blk.id, .trap⟩, entry)]
      | none => []

/-- Enumerate every `.trap` terminator occurrence together with its `TrapEntry` (`kind` and `origin`)
in stored order, mirroring `AtLang.occurrences`. -/
def AtLang.trapEntries {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → AList Occurrence TrapEntry
  | .mir, mir => cfgTrapEntries Terminator.trapEntry mir.functions
  | .memory, mem => cfgTrapEntries Terminator.trapEntry mem.functions
  | .ssa, ssa => cfgTrapEntries Terminator.trapEntry ssa.functions
  | .bir, bir => cfgTrapEntries (fun
      | .trap slot => bir.sites[slot.index]?
      | _ => none) bir.functions

/-- Look up the `TrapEntry` (`kind` and `origin`) attached to occurrence `occ` in `ir`. -/
def AtLang.trapEntryOf {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (occ : Occurrence) : Option TrapEntry :=
  AList.lookup (AtLang.trapEntries ir) occ

/-- Canonical UTF-8 diagnostic bytes rendered for `entry` in `project`, derived from
`TrapEntry.diagnosticLine` (matching `Contracts.trapDiagnostic` byte-for-byte). -/
def TrapEntry.renderedBytes (entry : TrapEntry) (project : Project) : Option (List UInt8) :=
  (entry.diagnosticLine project).map fun line => line.toUTF8.data.toList

/-- Full observable identity of a `.trap` occurrence:
- `kind`: trap kind (`TrapKind`);
- `origin`: operation ID (`origin.operation`), lexical span (`origin.lexical`), and
  persistent evidence key (`origin.evidenceKey`);
- `renderedBytes`: canonical UTF-8 diagnostic bytes rendered in the program's issuing `Project`. -/
structure TrapIdentity where
  kind : TrapKind
  origin : Origin
  renderedBytes : Option (List UInt8)
  deriving DecidableEq, Repr

def TrapIdentity.ofEntry (project : Project) (entry : TrapEntry) : TrapIdentity :=
  ⟨entry.kind, entry.origin, entry.renderedBytes project⟩

/-- Look up the full observable `TrapIdentity` (kind, operation ID, stable key, span, and
rendered diagnostic bytes) attached to `.trap` occurrence `occ` in `ir`. -/
def AtLang.trapIdentityOf {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (occ : Occurrence) : Option TrapIdentity :=
  (AtLang.trapEntryOf ir occ).map (TrapIdentity.ofEntry (AtLang.project ir))

private theorem alist_lookup_flatMap {κ α β : Type} [DecidableEq κ] (xs : List β)
    (f : β → AList κ α) (k : κ) :
    AList.lookup (xs.flatMap f) k =
      xs.findSome? fun x => AList.lookup (f x) k := by
  induction xs with
  | nil => rfl
  | cons a rest ih =>
    rw [List.flatMap_cons, alist_lookup_append, List.findSome?_cons, ih]
    cases AList.lookup (f a) k <;> rfl

private theorem findSome?_map_option {α β γ : Type} (xs : List α) (f : α → Option β) (g : β → γ) :
    xs.findSome? (fun x => (f x).map g) = (xs.findSome? f).map g := by
  induction xs with
  | nil => rfl
  | cons a rest ih =>
    simp only [List.findSome?_cons]
    cases f a with
    | none => exact ih
    | some b => rfl

private theorem alist_lookup_isSome_of_mem_map_fst {κ α : Type} [DecidableEq κ] {l : AList κ α}
    {k : κ} (h : k ∈ List.map Prod.fst l) : ∃ v, AList.lookup l k = some v := by
  induction l with
  | nil => cases h
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [List.map_cons, List.mem_cons] at h
    simp only [AList.lookup]
    split
    · exact ⟨v', rfl⟩
    · rename_i hne
      rcases h with rfl | htl
      · exact absurd rfl hne
      · exact ih htl

private theorem alist_lookup_zipIdx_slot_ne {α : Type} (fn : FnId) (block : BlockId)
    (mkSlot : Nat → OccurrenceSlot) (hne : ∀ n, mkSlot n ≠ .trap)
    (f : α → Origin) (xs : List α) (k : Nat) {occ : Occurrence} (htrap : occ.slot = .trap) :
    AList.lookup ((xs.zipIdx k).map fun p => (Occurrence.mk fn block (mkSlot p.2), f p.1)) occ = none := by
  induction xs generalizing k with
  | nil => rfl
  | cons a rest ih =>
    simp only [List.zipIdx_cons, List.map_cons, AList.lookup]
    split
    · rename_i heq
      have hslot := congrArg Occurrence.slot heq
      dsimp only at hslot
      rw [htrap] at hslot
      exact absurd hslot (hne k)
    · exact ih (k + 1)

private theorem alist_lookup_block_occurrences_trap {P I T : Type} (fn : FnId)
    (blk : Block P (LocatedOp I) T) (trapEntry : T → Option TrapEntry)
    {occ : Occurrence} (htrap : occ.slot = .trap) :
    AList.lookup (blk.legacyOccurrences fn fun t => (trapEntry t).map TrapEntry.origin) occ =
      (AList.lookup (match trapEntry blk.ending with
        | some entry => [(⟨fn, blk.id, .trap⟩, entry)]
        | none => []) occ).map TrapEntry.origin := by
  unfold Block.legacyOccurrences
  rw [alist_lookup_append, alist_lookup_append]
  have h1 : AList.lookup (blk.body.zipIdx.map fun p => (Occurrence.mk fn blk.id (.instruction p.2), p.1.origin)) occ = none :=
    alist_lookup_zipIdx_slot_ne fn blk.id OccurrenceSlot.instruction (fun _ h => by cases h) LocatedOp.origin blk.body 0 htrap
  have h2 : AList.lookup (blk.boundaryOrigins.zipIdx.map fun p => (Occurrence.mk fn blk.id (.boundary p.2), p.1)) occ = none :=
    alist_lookup_zipIdx_slot_ne fn blk.id OccurrenceSlot.boundary (fun _ h => by cases h) id blk.boundaryOrigins 0 htrap
  rw [h1, h2]
  dsimp only
  cases trapEntry blk.ending with
  | none => rfl
  | some entry =>
    simp only [Option.map_some, AList.lookup]
    split <;> rfl

private theorem alist_lookup_cfg_occurrences_trap {Ty P I T : Type} (trapEntry : T → Option TrapEntry)
    (functions : AList FnId (LocalTypes Ty × CFG P (LocatedOp I) T))
    {occ : Occurrence} (htrap : occ.slot = .trap) :
    AList.lookup (functions.flatMap fun (fn, _, graph) =>
        graph.legacyOccurrences fn fun t => (trapEntry t).map TrapEntry.origin) occ =
      (AList.lookup (cfgTrapEntries trapEntry functions) occ).map TrapEntry.origin := by
  unfold cfgTrapEntries CFG.legacyOccurrences
  rw [alist_lookup_flatMap, alist_lookup_flatMap, ← findSome?_map_option]
  congr 1
  funext entry
  rcases entry with ⟨fn, locals, graph⟩
  rw [alist_lookup_flatMap, alist_lookup_flatMap, ← findSome?_map_option]
  congr 1
  funext blk
  exact alist_lookup_block_occurrences_trap fn blk trapEntry htrap

private theorem terminator_trapOrigin_eq {A C : Type} :
    (Terminator.trapOrigin : Terminator A C → Option Origin) =
      fun t => (Terminator.trapEntry t).map TrapEntry.origin := by
  funext t
  cases t <;> rfl

private theorem bir_trapEntryOf_map_origin {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (bir : LegacyBIR lang profile) {occ : Occurrence} (htrap : occ.slot = .trap) :
    (AList.lookup (cfgTrapEntries (fun
        | .trap slot => bir.sites[slot.index]?
        | _ => none) bir.functions) occ).map TrapEntry.origin =
      AList.lookup (LegacyBIR.occurrences bir) occ := by
  have hEq := (alist_lookup_cfg_occurrences_trap
    (fun (t : LegacyBIRTerm (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool)) =>
      match t with
      | .trap slot => bir.sites[slot.index]?
      | _ => none)
    bir.functions htrap).symm
  refine hEq.trans ?_
  unfold LegacyBIR.occurrences
  congr 1
  refine congrArg (List.flatMap · bir.functions) ?_
  funext entry
  rcases entry with ⟨fn, locals, graph⟩
  dsimp only
  congr 1
  funext t
  cases t <;> rfl

/-- On every `.trap` occurrence, `AtLang.trapEntryOf` projects to the exact same `Origin` as
`AtLang.originOf` (unconditionally, without requiring duplicate-free function/block tables). -/
theorem AtLang.trapEntryOf_map_origin {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} :
    {point : IRPoint} → (ir : AtLang lang profile point) →
    {occ : Occurrence} → occ.slot = .trap →
    (AtLang.trapEntryOf ir occ).map TrapEntry.origin = AtLang.originOf ir occ
  | .mir, mir, occ, htrap => by
    change (AList.lookup (cfgTrapEntries Terminator.trapEntry mir.functions) occ).map TrapEntry.origin =
      AList.lookup (MIR.occurrences mir) occ
    unfold MIR.occurrences
    rw [terminator_trapOrigin_eq]
    exact (alist_lookup_cfg_occurrences_trap Terminator.trapEntry mir.functions htrap).symm
  | .memory, mem, occ, htrap => by
    change (AList.lookup (cfgTrapEntries Terminator.trapEntry mem.functions) occ).map TrapEntry.origin =
      AList.lookup (Memory.occurrences mem) occ
    unfold Memory.occurrences
    rw [terminator_trapOrigin_eq]
    exact (alist_lookup_cfg_occurrences_trap Terminator.trapEntry mem.functions htrap).symm
  | .ssa, ssa, occ, htrap => by
    change (AList.lookup (cfgTrapEntries Terminator.trapEntry ssa.functions) occ).map TrapEntry.origin =
      AList.lookup (LegacySSA.occurrences ssa) occ
    unfold LegacySSA.occurrences
    rw [terminator_trapOrigin_eq]
    exact (alist_lookup_cfg_occurrences_trap Terminator.trapEntry ssa.functions htrap).symm
  | .bir, bir, _, htrap => bir_trapEntryOf_map_origin bir htrap

/-- Every `.trap` occurrence listed in `AtLang.occurrences ir` has a defined `TrapEntry` and
`TrapIdentity`. -/
theorem AtLang.trapIdentityOf_some_of_mem {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point)
    {occ : Occurrence} (hmem : occ ∈ (AtLang.occurrences ir).map Prod.fst)
    (htrap : occ.slot = .trap) :
    ∃ entry, AtLang.trapEntryOf ir occ = some entry ∧
      AtLang.trapIdentityOf ir occ = some (TrapIdentity.ofEntry (AtLang.project ir) entry) := by
  obtain ⟨orig, horig⟩ := alist_lookup_isSome_of_mem_map_fst hmem
  have hmap := AtLang.trapEntryOf_map_origin ir htrap
  change (AtLang.trapEntryOf ir occ).map TrapEntry.origin = AList.lookup (AtLang.occurrences ir) occ at hmap
  rw [horig] at hmap
  cases hentry : AtLang.trapEntryOf ir occ with
  | none => rw [hentry] at hmap; cases hmap
  | some entry =>
    exact ⟨entry, rfl, by simp [AtLang.trapIdentityOf, hentry]⟩

/-- Equality of `TrapIdentity` implies exact equality of all five preserved observable trap fields:
trap kind, operation ID, persistent evidence key, lexical span, and rendered UTF-8 diagnostic bytes. -/
theorem TrapIdentity.eq_fields {p₁ p₂ : Project} {e₁ e₂ : TrapEntry}
    (h : TrapIdentity.ofEntry p₁ e₁ = TrapIdentity.ofEntry p₂ e₂) :
    e₁.kind = e₂.kind ∧
    e₁.origin.operation = e₂.origin.operation ∧
    e₁.origin.evidenceKey = e₂.origin.evidenceKey ∧
    e₁.origin.lexical = e₂.origin.lexical ∧
    e₁.renderedBytes p₁ = e₂.renderedBytes p₂ := by
  unfold TrapIdentity.ofEntry at h
  obtain ⟨hk, ho, hb⟩ := TrapIdentity.mk.inj h
  exact ⟨hk, congrArg Origin.operation ho, congrArg Origin.evidenceKey ho,
    congrArg Origin.lexical ho, hb⟩

/-- Declarative well-founded justification of `reason` for eliminating occurrence `occ` from `ir`
relative to `account`:
- `.unreachableFunction`: enclosing function is unreachable from `ir.entry`;
- `.unreachableBlock`: enclosing function or block is unreachable;
- `.deadValue`: occurrence is pure and non-trapping, every instruction occurrence in its
  enclosing function CFG that uses a defined value/place is also eliminated by `account` with a
  strictly smaller well-founded justification, and every block whose terminator uses a defined
  value/place is unreachable (or in an unreachable function) with all of its occurrences
  eliminated and justified by `account`.

Because `EliminationJustified` is inductive (least fixed point), chains of pure dead values and
pure values used only inside removed unreachable blocks are accepted in one pass, while
self-justifying value cycles (such as `x = read y; y = read x`) cannot derive `.deadValue`. -/
inductive EliminationJustified {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    Occurrence → EliminationReason → Prop where
  | unreachableFunction {occ : Occurrence} :
      occ.fn ∉ AtLang.reachableFunctions ir →
      EliminationJustified ir account occ .unreachableFunction
  | unreachableBlock {occ : Occurrence} :
      (occ.fn ∉ AtLang.reachableFunctions ir ∨
        AtLang.blockUnreachable ir occ.fn occ.block = true) →
      EliminationJustified ir account occ .unreachableBlock
  | deadValue {occ : Occurrence} :
      AtLang.occurrencePure ir occ = true →
      (∀ u ∈ AtLang.occurrenceUsers ir occ, account.Eliminated u) →
      (∀ u ∈ AtLang.occurrenceUsers ir occ, ∀ reasonU,
        AList.lookup account.eliminated u = some reasonU →
        EliminationJustified ir account u reasonU) →
      (∀ blk ∈ AtLang.occurrenceTermUserBlocks ir occ,
        occ.fn ∉ AtLang.reachableFunctions ir ∨
          AtLang.blockUnreachable ir occ.fn blk = true) →
      (∀ blk ∈ AtLang.occurrenceTermUserBlocks ir occ,
        ∀ o ∈ (AtLang.occurrences ir).map Prod.fst,
          o.fn = occ.fn → o.block = blk → account.Eliminated o) →
      (∀ blk ∈ AtLang.occurrenceTermUserBlocks ir occ,
        ∀ o ∈ (AtLang.occurrences ir).map Prod.fst,
          o.fn = occ.fn → o.block = blk → ∀ reasonO,
          AList.lookup account.eliminated o = some reasonO →
          EliminationJustified ir account o reasonO) →
      EliminationJustified ir account occ .deadValue

/-- Monotonicity of `EliminationJustified` when extending `account.eliminated`. -/
theorem EliminationJustified.mono {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} {ir : AtLang lang profile point} {acc₁ acc₂ : Account}
    (hsub : ∀ occ r, AList.lookup acc₁.eliminated occ = some r →
      AList.lookup acc₂.eliminated occ = some r)
    {occ : Occurrence} {reason : EliminationReason}
    (h : EliminationJustified ir acc₁ occ reason) :
    EliminationJustified ir acc₂ occ reason := by
  induction h with
  | unreachableFunction hfn => exact .unreachableFunction hfn
  | unreachableBlock hblk => exact .unreachableBlock hblk
  | deadValue hpure husersElim _ htermUnreach htermElim _ ihUsers ihTerms =>
    refine .deadValue hpure ?_ ?_ htermUnreach ?_ ?_
    · intro u hu
      obtain ⟨r, hr⟩ := husersElim u hu
      exact ⟨r, hsub u r hr⟩
    · intro u hu rU hlook2
      obtain ⟨r, hr1⟩ := husersElim u hu
      have hr2 := hsub u r hr1
      rw [hr2] at hlook2
      cases Option.some.inj hlook2
      exact ihUsers u hu _ hr1
    · intro blk hblk o ho hfn hbe
      obtain ⟨r, hr⟩ := htermElim blk hblk o ho hfn hbe
      exact ⟨r, hsub o r hr⟩
    · intro blk hblk o ho hfn hbe rO hlook2
      obtain ⟨r, hr1⟩ := htermElim blk hblk o ho hfn hbe
      have hr2 := hsub o r hr1
      rw [hr2] at hlook2
      cases Option.some.inj hlook2
      exact ihTerms blk hblk o ho hfn hbe _ hr1

private def justifyStep {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (known : List Occurrence)
    (occ : Occurrence) : EliminationReason → Bool
  | .unreachableFunction => !(AtLang.reachableFunctions ir).contains occ.fn
  | .unreachableBlock =>
    !(AtLang.reachableFunctions ir).contains occ.fn ||
      AtLang.blockUnreachable ir occ.fn occ.block
  | .deadValue =>
    AtLang.occurrencePure ir occ &&
    ((AtLang.occurrenceUsers ir occ).all fun u => known.contains u) &&
    ((AtLang.occurrenceTermUserBlocks ir occ).all fun blk =>
      (!(AtLang.reachableFunctions ir).contains occ.fn ||
        AtLang.blockUnreachable ir occ.fn blk) &&
      (((AtLang.occurrences ir).map Prod.fst).all fun o =>
        !(o.fn == occ.fn && o.block == blk) || known.contains o))

private theorem justifyStep_mono {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) {k₁ k₂ : List Occurrence}
    (hsub : ∀ x ∈ k₁, x ∈ k₂) {occ : Occurrence} {reason : EliminationReason}
    (h : justifyStep ir k₁ occ reason = true) :
    justifyStep ir k₂ occ reason = true := by
  cases reason with
  | unreachableFunction => exact h
  | unreachableBlock => exact h
  | deadValue =>
    simp only [justifyStep, Bool.and_eq_true, List.all_eq_true, List.contains_eq_mem,
      decide_eq_true_eq] at h ⊢
    obtain ⟨⟨hpure, husers⟩, hterms⟩ := h
    refine ⟨⟨hpure, fun u hu => hsub u (husers u hu)⟩, fun blk hblk => ?_⟩
    refine ⟨(hterms blk hblk).1, fun o ho => ?_⟩
    have hob := (hterms blk hblk).2 o ho
    rw [Bool.or_eq_true] at hob ⊢
    rcases hob with hne | hmem
    · exact Or.inl hne
    · exact Or.inr (by simpa [decide_eq_true_eq] using hsub o (of_decide_eq_true hmem))

private def expandJustified {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    (known : List Occurrence) : List Occurrence :=
  (account.eliminated.filter fun entry =>
    justifyStep ir known entry.1 entry.2).map Prod.fst

private theorem mem_expandJustified_iff {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point)
    (account : Account) (known : List Occurrence) (u : Occurrence) :
    u ∈ expandJustified ir account known ↔
      ∃ r, AList.lookup account.eliminated u = some r ∧ justifyStep ir known u r = true := by
  unfold expandJustified
  rw [List.mem_map]
  constructor
  · rintro ⟨⟨k, r⟩, hmem, rfl⟩
    have hf := List.mem_filter.mp hmem
    exact ⟨r, alist_lookup_of_mem account.eliminatedKeysNodup hf.1, hf.2⟩
  · rintro ⟨r, hlook, hstep⟩
    exact ⟨(u, r), List.mem_filter.mpr ⟨alist_lookup_mem hlook, hstep⟩, rfl⟩

private def justifiedLoop {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    Nat → List Occurrence → List Occurrence
  | 0, acc => acc
  | fuel + 1, acc =>
    let next := expandJustified ir account acc
    if next == acc then acc else justifiedLoop ir account fuel next

/-- Executable least fixed point of justified eliminated occurrences in `account.eliminated`.
Terminates early once an iteration stabilizes; bounded by `account.eliminated.length` steps. -/
private def justifiedEliminated {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    List Occurrence :=
  justifiedLoop ir account account.eliminated.length []

private def justifiedIter {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    Nat → List Occurrence → List Occurrence
  | 0, acc => acc
  | n + 1, acc => justifiedIter ir account n (expandJustified ir account acc)

private theorem justifiedIter_fixed {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    {acc : List Occurrence} (hfix : expandJustified ir account acc = acc) :
    ∀ n, justifiedIter ir account n acc = acc
  | 0 => rfl
  | n + 1 => by
    simp only [justifiedIter, hfix]
    exact justifiedIter_fixed ir account hfix n

private theorem justifiedLoop_eq_iter {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    ∀ n acc, justifiedLoop ir account n acc = justifiedIter ir account n acc
  | 0, _ => rfl
  | n + 1, acc => by
    simp only [justifiedLoop, justifiedIter]
    cases h : (expandJustified ir account acc == acc)
    · simp only [Bool.false_eq_true, ↓reduceIte]
      exact justifiedLoop_eq_iter ir account n _
    · simp only [↓reduceIte]
      have hfix : expandJustified ir account acc = acc := eq_of_beq h
      rw [hfix, justifiedIter_fixed ir account hfix n]

private def justifiedSteps {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    Nat → List Occurrence
  | 0 => []
  | n + 1 => expandJustified ir account (justifiedSteps ir account n)

private theorem justifiedIter_step {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    ∀ n acc, justifiedIter ir account (n + 1) acc =
      expandJustified ir account (justifiedIter ir account n acc)
  | 0, _ => rfl
  | n + 1, acc => by
    simp only [justifiedIter]
    exact justifiedIter_step ir account n (expandJustified ir account acc)

private theorem justifiedIter_eq_steps {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    ∀ n, justifiedIter ir account n [] = justifiedSteps ir account n
  | 0 => rfl
  | n + 1 => by
    rw [justifiedIter_step, justifiedIter_eq_steps ir account n]
    rfl

private theorem justifiedEliminated_eq_steps {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    justifiedEliminated ir account = justifiedSteps ir account account.eliminated.length := by
  unfold justifiedEliminated
  rw [justifiedLoop_eq_iter, justifiedIter_eq_steps]

private theorem justifiedSteps_sub_succ {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    ∀ k x, x ∈ justifiedSteps ir account k → x ∈ justifiedSteps ir account (k + 1)
  | 0, _, hx => nomatch hx
  | k + 1, x, hx => by
    obtain ⟨r, hlook, hstep⟩ := (mem_expandJustified_iff ir account _ x).mp hx
    exact (mem_expandJustified_iff ir account _ x).mpr
      ⟨r, hlook, justifyStep_mono ir (justifiedSteps_sub_succ ir account k) hstep⟩

private theorem filter_length_le_and_eq {α : Type} (l : List α) (p q : α → Bool)
    (himp : ∀ x ∈ l, p x = true → q x = true) :
    (l.filter p).length ≤ (l.filter q).length ∧
    ((l.filter p).length = (l.filter q).length → l.filter p = l.filter q) := by
  induction l with
  | nil => exact ⟨Nat.le_refl 0, fun _ => rfl⟩
  | cons a rest ih =>
    obtain ⟨hle, heq⟩ := ih (fun x hx => himp x (List.mem_cons_of_mem a hx))
    cases hpa : p a with
    | false =>
      cases hqa : q a with
      | false =>
        simp only [List.filter_cons, hpa, hqa, Bool.false_eq_true, ↓reduceIte]
        exact ⟨hle, heq⟩
      | true =>
        simp only [List.filter_cons, hpa, hqa, Bool.false_eq_true, ↓reduceIte, List.length_cons]
        exact ⟨Nat.le_succ_of_le hle, fun h => absurd h (Nat.ne_of_lt (Nat.lt_succ_of_le hle))⟩
    | true =>
      have hqa : q a = true := himp a List.mem_cons_self hpa
      simp only [List.filter_cons, hpa, hqa, ↓reduceIte, List.length_cons]
      refine ⟨Nat.succ_le_succ hle, fun h => ?_⟩
      exact congrArg (a :: ·) (heq (Nat.succ.inj h))

private theorem justifiedSteps_length_lt_of_ne {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    (k : Nat) (hne : justifiedSteps ir account k ≠ justifiedSteps ir account (k + 1)) :
    (justifiedSteps ir account k).length < (justifiedSteps ir account (k + 1)).length := by
  cases k with
  | zero =>
    change ([] : List Occurrence).length < (justifiedSteps ir account 1).length
    cases hs : justifiedSteps ir account 1 with
    | nil => exact absurd hs.symm hne
    | cons _ _ => simp
  | succ m =>
    have hpair := filter_length_le_and_eq account.eliminated
      (fun e => justifyStep ir (justifiedSteps ir account m) e.1 e.2)
      (fun e => justifyStep ir (justifiedSteps ir account (m + 1)) e.1 e.2)
      (fun e _ he => justifyStep_mono ir (justifiedSteps_sub_succ ir account m) he)
    change ((account.eliminated.filter _).map Prod.fst).length <
      ((account.eliminated.filter _).map Prod.fst).length
    rw [List.length_map, List.length_map]
    cases Nat.eq_or_lt_of_le hpair.1 with
    | inl heq =>
      exact absurd (congrArg (List.map Prod.fst) (hpair.2 heq)) hne
    | inr hlt => exact hlt

private theorem justifiedSteps_add_of_eq {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    {k : Nat} (heq : justifiedSteps ir account k = justifiedSteps ir account (k + 1)) :
    ∀ d, justifiedSteps ir account (k + d) = justifiedSteps ir account k
  | 0 => rfl
  | d + 1 => by
    change expandJustified ir account (justifiedSteps ir account (k + d)) = _
    rw [justifiedSteps_add_of_eq ir account heq d]
    exact heq.symm

private theorem justifiedSteps_fixed {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    expandJustified ir account (justifiedSteps ir account account.eliminated.length) =
      justifiedSteps ir account account.eliminated.length := by
  let N := account.eliminated.length
  change justifiedSteps ir account (N + 1) = justifiedSteps ir account N
  by_cases h : justifiedSteps ir account N = justifiedSteps ir account (N + 1)
  · exact h.symm
  · exfalso
    have hneAll : ∀ j, j ≤ N →
        justifiedSteps ir account j ≠ justifiedSteps ir account (j + 1) := by
      intro j hj heq
      have hN := justifiedSteps_add_of_eq ir account heq (N - j)
      have hN1 := justifiedSteps_add_of_eq ir account heq (N + 1 - j)
      have h1 : j + (N - j) = N := Nat.add_sub_of_le hj
      have h2 : j + (N + 1 - j) = N + 1 := Nat.add_sub_of_le (Nat.le_succ_of_le hj)
      rw [h1] at hN
      rw [h2] at hN1
      exact h (hN.trans hN1.symm)
    have hgrow : ∀ j, j ≤ N + 1 → j ≤ (justifiedSteps ir account j).length := by
      intro j
      induction j with
      | zero => intro _; exact Nat.zero_le _
      | succ m ih =>
        intro hm
        have hprev := ih (Nat.le_of_succ_le hm)
        have hlt := justifiedSteps_length_lt_of_ne ir account m
          (hneAll m (Nat.le_of_succ_le_succ hm))
        exact Nat.succ_le_of_lt (Nat.lt_of_le_of_lt hprev hlt)
    have hbig := hgrow (N + 1) (Nat.le_refl _)
    have hle : (justifiedSteps ir account (N + 1)).length ≤ N := by
      change ((account.eliminated.filter _).map Prod.fst).length ≤ account.eliminated.length
      rw [List.length_map]
      exact List.length_filter_le _ _
    exact absurd (Nat.le_trans hbig hle) (Nat.not_succ_le_self N)

private theorem eliminationJustified_of_justifyStep {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    {known : List Occurrence}
    (hknown : ∀ u ∈ known, ∃ r, AList.lookup account.eliminated u = some r ∧
      EliminationJustified ir account u r)
    {occ : Occurrence} {reason : EliminationReason}
    (hstep : justifyStep ir known occ reason = true) :
    EliminationJustified ir account occ reason := by
  cases reason with
  | unreachableFunction =>
    simp only [justifyStep, Bool.not_eq_true', List.contains_eq_mem,
      decide_eq_false_iff_not] at hstep
    exact .unreachableFunction hstep
  | unreachableBlock =>
    simp only [justifyStep, Bool.or_eq_true, Bool.not_eq_true', List.contains_eq_mem,
      decide_eq_false_iff_not] at hstep
    exact .unreachableBlock hstep
  | deadValue =>
    simp only [justifyStep, Bool.and_eq_true, List.all_eq_true, List.contains_eq_mem,
      decide_eq_true_eq] at hstep
    obtain ⟨⟨hpure, husers⟩, hterms⟩ := hstep
    refine .deadValue hpure ?_ ?_ ?_ ?_ ?_
    · intro u hu
      obtain ⟨r, hlook, _⟩ := hknown u (husers u hu)
      exact ⟨r, hlook⟩
    · intro u hu rU hlookU
      obtain ⟨r, hlook, hEJ⟩ := hknown u (husers u hu)
      rw [hlook] at hlookU
      cases Option.some.inj hlookU
      exact hEJ
    · intro blk hblk
      have hreach := (hterms blk hblk).1
      simp only [Bool.or_eq_true, Bool.not_eq_true', decide_eq_false_iff_not] at hreach
      exact hreach
    · intro blk hblk o ho hfn hblkeq
      have hob := (hterms blk hblk).2 o ho
      simp only [hfn, hblkeq, beq_self_eq_true, Bool.and_self, Bool.not_true, Bool.false_or,
        decide_eq_true_eq] at hob
      obtain ⟨r, hlook, _⟩ := hknown o hob
      exact ⟨r, hlook⟩
    · intro blk hblk o ho hfn hblkeq rO hlookO
      have hob := (hterms blk hblk).2 o ho
      simp only [hfn, hblkeq, beq_self_eq_true, Bool.and_self, Bool.not_true, Bool.false_or,
        decide_eq_true_eq] at hob
      obtain ⟨r, hlook, hEJ⟩ := hknown o hob
      rw [hlook] at hlookO
      cases Option.some.inj hlookO
      exact hEJ

private theorem justifiedSteps_sound {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    ∀ k u, u ∈ justifiedSteps ir account k →
      ∃ r, AList.lookup account.eliminated u = some r ∧
        EliminationJustified ir account u r
  | 0, _, hu => nomatch hu
  | k + 1, u, hu => by
    obtain ⟨r, hlook, hstep⟩ := (mem_expandJustified_iff ir account _ u).mp hu
    exact ⟨r, hlook, eliminationJustified_of_justifyStep ir account
      (justifiedSteps_sound ir account k) hstep⟩

private theorem justifyStep_complete {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    {occ : Occurrence} {reason : EliminationReason}
    (h : EliminationJustified ir account occ reason) :
    justifyStep ir (justifiedEliminated ir account) occ reason = true := by
  have hfix : expandJustified ir account (justifiedEliminated ir account) =
      justifiedEliminated ir account := by
    rw [justifiedEliminated_eq_steps]
    exact justifiedSteps_fixed ir account
  induction h with
  | unreachableFunction hfn =>
    simp [justifyStep, List.contains_eq_mem, hfn]
  | unreachableBlock hblk =>
    simp only [justifyStep, Bool.or_eq_true, Bool.not_eq_true', List.contains_eq_mem,
      decide_eq_false_iff_not]
    exact hblk
  | deadValue hpure husersElim _ htermUnreach htermElim _ ihUsers ihTerms =>
    simp only [justifyStep, Bool.and_eq_true, List.all_eq_true, List.contains_eq_mem,
      decide_eq_true_eq]
    refine ⟨⟨hpure, ?_⟩, ?_⟩
    · intro u hu
      obtain ⟨rU, hlookU⟩ := husersElim u hu
      have hstepU := ihUsers u hu rU hlookU
      rw [← hfix]
      exact (mem_expandJustified_iff ir account _ u).mpr ⟨rU, hlookU, hstepU⟩
    · intro blk hblk
      refine ⟨?_, ?_⟩
      · simp only [Bool.or_eq_true, Bool.not_eq_true', decide_eq_false_iff_not]
        exact htermUnreach blk hblk
      · intro o ho
        rw [Bool.or_eq_true]
        cases hc : (o.fn == _ && o.block == blk)
        · left; rfl
        · right
          have hpair := Bool.and_eq_true_iff.mp hc
          have hfn := eq_of_beq hpair.1
          have hbe := eq_of_beq hpair.2
          obtain ⟨rO, hlookO⟩ := htermElim blk hblk o ho hfn hbe
          have hstepO := ihTerms blk hblk o ho hfn hbe rO hlookO
          have hmemO : o ∈ justifiedEliminated ir account := by
            rw [← hfix]
            exact (mem_expandJustified_iff ir account _ o).mpr ⟨rO, hlookO, hstepO⟩
          exact decide_eq_true hmemO

/-- Decidable check justifying an `EliminationReason` for occurrence `occ` in `ir`
relative to `account`. -/
def checkEliminationJustified {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    (occ : Occurrence) (reason : EliminationReason) : Bool :=
  justifyStep ir (justifiedEliminated ir account) occ reason

theorem checkEliminationJustified_eq_true_iff {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point)
    (account : Account) (occ : Occurrence) (reason : EliminationReason) :
    checkEliminationJustified ir account occ reason = true ↔
      EliminationJustified ir account occ reason := by
  unfold checkEliminationJustified
  constructor
  · intro h
    refine eliminationJustified_of_justifyStep ir account ?_ h
    rw [justifiedEliminated_eq_steps]
    exact justifiedSteps_sound ir account account.eliminated.length
  · exact justifyStep_complete ir account

private theorem mem_justifiedEliminated_iff {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point)
    (account : Account) {occ : Occurrence} {reason : EliminationReason}
    (hlook : AList.lookup account.eliminated occ = some reason) :
    occ ∈ justifiedEliminated ir account ↔ EliminationJustified ir account occ reason := by
  constructor
  · intro hmem
    rw [justifiedEliminated_eq_steps] at hmem
    obtain ⟨r, hr, hEJ⟩ := justifiedSteps_sound ir account account.eliminated.length occ hmem
    rw [hlook] at hr
    cases Option.some.inj hr
    exact hEJ
  · intro hEJ
    have hstep := justifyStep_complete ir account hEJ
    have hfix : expandJustified ir account (justifiedEliminated ir account) =
        justifiedEliminated ir account := by
      rw [justifiedEliminated_eq_steps]
      exact justifiedSteps_fixed ir account
    rw [← hfix]
    exact (mem_expandJustified_iff ir account _ occ).mpr ⟨reason, hlook, hstep⟩

instance instDecidableEliminationJustified {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point)
    (account : Account) (occ : Occurrence) (reason : EliminationReason) :
    Decidable (EliminationJustified ir account occ reason) :=
  decidable_of_bool_iff (checkEliminationJustified ir account occ reason)
    (checkEliminationJustified_eq_true_iff ir account occ reason)

instance instDecidableEliminationJustifiedAt {slice : Slice} {profile : Profile}
    {point : IRPoint} (ir : At slice profile point)
    (account : Account) (occ : Occurrence) (reason : EliminationReason) :
    Decidable (EliminationJustified ir account occ reason) :=
  decidable_of_bool_iff (checkEliminationJustified ir account occ reason)
    (checkEliminationJustified_eq_true_iff ir account occ reason)

instance instDecidableEliminationJustifiedMIR {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (ir : MIR lang profile) (account : Account)
    (occ : Occurrence) (reason : EliminationReason) :
    Decidable (EliminationJustified (point := .mir) ir account occ reason) :=
  decidable_of_bool_iff (checkEliminationJustified (point := .mir) ir account occ reason)
    (checkEliminationJustified_eq_true_iff (point := .mir) ir account occ reason)

instance instDecidableEliminationJustifiedMemory {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (ir : Memory lang profile) (account : Account)
    (occ : Occurrence) (reason : EliminationReason) :
    Decidable (EliminationJustified (point := .memory) ir account occ reason) :=
  decidable_of_bool_iff (checkEliminationJustified (point := .memory) ir account occ reason)
    (checkEliminationJustified_eq_true_iff (point := .memory) ir account occ reason)

instance instDecidableEliminationJustifiedSSA {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (ir : LegacySSA lang profile) (account : Account)
    (occ : Occurrence) (reason : EliminationReason) :
    Decidable (EliminationJustified (point := .ssa) ir account occ reason) :=
  decidable_of_bool_iff (checkEliminationJustified (point := .ssa) ir account occ reason)
    (checkEliminationJustified_eq_true_iff (point := .ssa) ir account occ reason)

instance instDecidableEliminationJustifiedBIR {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (ir : LegacyBIR lang profile) (account : Account)
    (occ : Occurrence) (reason : EliminationReason) :
    Decidable (EliminationJustified (point := .bir) ir account occ reason) :=
  decidable_of_bool_iff (checkEliminationJustified (point := .bir) ir account occ reason)
    (checkEliminationJustified_eq_true_iff (point := .bir) ir account occ reason)

/-- Generic intra-IR occurrence-accounting contract `LegacyAccountsForLang a b account`:
1. `account` is `Valid` between the occurrence address sets of `a` and `b`;
2. Every output occurrence in `b` retains the `Origin` of at least one of its mapped contributors
   (supporting copying and fusion without forging or swapping origins);
3. Trap preservation: a mapped pair `(out, src)` has `out.slot = .trap ↔ src.slot = .trap`
   (traps neither appear from non-traps nor hide inside non-trap occurrences), and every mapped
   `.trap` occurrence preserves its full observable `TrapIdentity` (trap kind, operation ID,
   stable evidence key, lexical span, and rendered diagnostic bytes in its issuing `Project`);
4. Every eliminated source `(src, reason)` in `account.eliminated` satisfies
   `EliminationJustified a account src reason` (well-founded relative to `account`).

Ordinary value/control optimizations that make previously impure or reachable occurrences pure or
unreachable in `b` (such as constant folding, branch folding keeping the dead block, or inlining
keeping the callee for a later dead-code pass) are accepted without a monotonicity restriction. -/
def LegacyAccountsForLang {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (a b : AtLang lang profile point) (account : Account) : Prop :=
  let occsA := (AtLang.occurrences a).map Prod.fst
  let occsB := (AtLang.occurrences b).map Prod.fst
  account.Valid occsA occsB ∧
  (∀ out ∈ occsB, ∃ src, account.MapsTo out src ∧ AtLang.originOf b out = AtLang.originOf a src) ∧
  (∀ out src, account.MapsTo out src →
    (out.slot = .trap ↔ src.slot = .trap) ∧
    (out.slot = .trap → AtLang.trapIdentityOf b out = AtLang.trapIdentityOf a src)) ∧
  (∀ src reason, AList.lookup account.eliminated src = some reason →
    EliminationJustified a account src reason)

/-- Frozen occurrence-accounting contract at the repository-selected slice, profile, and IR point. -/
def LegacyAccountsFor {slice : Slice} {profile : Profile} {point : IRPoint}
    (a b : At slice profile point) (account : Account) : Prop :=
  LegacyAccountsForLang a b account

/-- Executable decision procedure for `LegacyAccountsForLang`. -/
def legacyCheckAccountsForLang {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (a b : AtLang lang profile point) (account : Account) : Bool :=
  let occsA := (AtLang.occurrences a).map Prod.fst
  let occsB := (AtLang.occurrences b).map Prod.fst
  let justified := justifiedEliminated a account
  (account.mapped.all fun entry => occsB.contains entry.1) &&
  (occsB.all fun out => !(account.sourcesOf out).isEmpty) &&
  (account.mapped.all fun entry => entry.2.all fun src => occsA.contains src) &&
  (account.eliminated.all fun entry => occsA.contains entry.1) &&
  (occsA.all fun src =>
    (account.mapped.any fun entry => entry.2.contains src) ||
    (AList.lookup account.eliminated src).isSome) &&
  (occsB.all fun out =>
    (account.sourcesOf out).any fun src => AtLang.originOf b out == AtLang.originOf a src) &&
  (account.mapped.all fun entry =>
    entry.2.all fun src =>
      ((entry.1.slot == .trap) == (src.slot == .trap)) &&
      (if entry.1.slot == .trap then
        AtLang.trapIdentityOf b entry.1 == AtLang.trapIdentityOf a src
      else true)) &&
  (account.eliminated.all fun entry => justified.contains entry.1)

def legacyCheckAccountsFor {slice : Slice} {profile : Profile} {point : IRPoint}
    (a b : At slice profile point) (account : Account) : Bool :=
  legacyCheckAccountsForLang a b account

private theorem bool_beq_iff (x y : Bool) : (x == y) = true ↔ (x = true ↔ y = true) := by
  cases x <;> cases y <;> decide

theorem legacyCheckAccountsForLang_eq_true_iff {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (a b : AtLang lang profile point) (account : Account) :
    legacyCheckAccountsForLang a b account = true ↔ LegacyAccountsForLang a b account := by
  unfold legacyCheckAccountsForLang LegacyAccountsForLang Account.Valid
  dsimp only
  simp only [Bool.and_eq_true, List.all_eq_true, List.any_eq_true, List.contains_eq_mem,
    decide_eq_true_eq]
  constructor
  · rintro ⟨⟨⟨⟨⟨⟨⟨h1, h2⟩, h3⟩, h4⟩, h5⟩, h6⟩, h7⟩, h8⟩
    refine ⟨⟨?_, ?_, ?_, ?_, ?_⟩, ?_, ?_, ?_⟩
    · intro out hout
      obtain ⟨entry, hentry, rfl⟩ := List.mem_map.mp hout
      exact h1 entry hentry
    · intro out hout
      have hne := h2 out hout
      cases hs : account.sourcesOf out with
      | nil => simp [hs] at hne
      | cons src rest =>
        exact ⟨src, by simp [Account.MapsTo, hs]⟩
    · intro out src hmaps
      obtain ⟨srcs, hmem, hsrc⟩ := (account.mapsTo_iff_mem_mapped out src).mp hmaps
      exact h3 (out, srcs) hmem src hsrc
    · intro src hsrc
      obtain ⟨entry, hentry, rfl⟩ := List.mem_map.mp hsrc
      exact h4 entry hentry
    · intro src hsrc
      rcases Bool.or_eq_true_iff.mp (h5 src hsrc) with hmap | helim
      · exact Or.inl ((account.mapped_iff_any src).mpr (by simpa only [List.contains_eq_mem] using hmap))
      · exact Or.inr ((account.eliminated_iff_isSome src).mpr helim)
    · intro out hout
      obtain ⟨src, hsrc, heq⟩ := h6 out hout
      exact ⟨src, hsrc, eq_of_beq heq⟩
    · intro out src hmaps
      obtain ⟨srcs, hmem, hsrc⟩ := (account.mapsTo_iff_mem_mapped out src).mp hmaps
      obtain ⟨hslotEq, hid⟩ := h7 (out, srcs) hmem src hsrc
      refine ⟨?_, ?_⟩
      · have hiff := (bool_beq_iff (out.slot == .trap) (src.slot == .trap)).mp hslotEq
        simpa [beq_iff_eq] using hiff
      · intro htrap
        simp only [htrap, beq_self_eq_true, ↓reduceIte] at hid
        exact eq_of_beq hid
    · intro src reason hlook
      exact (mem_justifiedEliminated_iff a account hlook).mp (h8 (src, reason) (alist_lookup_mem hlook))
  · rintro ⟨⟨hv1, hv2, hv3, hv4, hv5⟩, horig, htrap, helim⟩
    refine ⟨⟨⟨⟨⟨⟨⟨?_, ?_⟩, ?_⟩, ?_⟩, ?_⟩, ?_⟩, ?_⟩, ?_⟩
    · intro entry hentry
      exact hv1 entry.1 (List.mem_map.mpr ⟨entry, hentry, rfl⟩)
    · intro out hout
      obtain ⟨src, hsrc⟩ := hv2 out hout
      cases hs : account.sourcesOf out with
      | nil => simp [Account.MapsTo, hs] at hsrc
      | cons _ _ => rfl
    · intro entry hentry src hsrc
      exact hv3 entry.1 src ((account.mapsTo_iff_mem_mapped entry.1 src).mpr ⟨entry.2, hentry, hsrc⟩)
    · intro entry hentry
      exact hv4 entry.1 (List.mem_map.mpr ⟨entry, hentry, rfl⟩)
    · intro src hsrc
      apply Bool.or_eq_true_iff.mpr
      rcases hv5 src hsrc with hmap | hel
      · exact Or.inl (by simpa only [List.contains_eq_mem] using (account.mapped_iff_any src).mp hmap)
      · exact Or.inr ((account.eliminated_iff_isSome src).mp hel)
    · intro out hout
      obtain ⟨src, hsrc, heq⟩ := horig out hout
      exact ⟨src, hsrc, beq_iff_eq.mpr heq⟩
    · intro entry hentry src hsrc
      have hmaps := (account.mapsTo_iff_mem_mapped entry.1 src).mpr ⟨entry.2, hentry, hsrc⟩
      obtain ⟨hslotIff, hid⟩ := htrap entry.1 src hmaps
      refine ⟨?_, ?_⟩
      · apply (bool_beq_iff (entry.1.slot == .trap) (src.slot == .trap)).mpr
        simpa [beq_iff_eq] using hslotIff
      · cases hs : (entry.1.slot == .trap)
        · simp
        · simp only [↓reduceIte]
          exact beq_iff_eq.mpr (hid (eq_of_beq hs))
    · intro entry hentry
      have hlook := alist_lookup_of_mem account.eliminatedKeysNodup hentry
      exact (mem_justifiedEliminated_iff a account hlook).mpr (helim entry.1 entry.2 hlook)

theorem legacyCheckAccountsFor_eq_true_iff {slice : Slice} {profile : Profile} {point : IRPoint}
    (a b : At slice profile point) (account : Account) :
    legacyCheckAccountsFor a b account = true ↔ LegacyAccountsFor a b account :=
  legacyCheckAccountsForLang_eq_true_iff a b account

instance instDecidableLegacyAccountsForLang {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (a b : AtLang lang profile point) (account : Account) :
    Decidable (LegacyAccountsForLang a b account) :=
  decidable_of_bool_iff (legacyCheckAccountsForLang a b account)
    (legacyCheckAccountsForLang_eq_true_iff a b account)

instance instDecidableLegacyAccountsForLangMIR {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (a b : MIR lang profile) (account : Account) :
    Decidable (LegacyAccountsForLang (point := .mir) a b account) :=
  decidable_of_bool_iff (legacyCheckAccountsForLang (point := .mir) a b account)
    (legacyCheckAccountsForLang_eq_true_iff (point := .mir) a b account)

instance instDecidableLegacyAccountsForLangMemory {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (a b : Memory lang profile) (account : Account) :
    Decidable (LegacyAccountsForLang (point := .memory) a b account) :=
  decidable_of_bool_iff (legacyCheckAccountsForLang (point := .memory) a b account)
    (legacyCheckAccountsForLang_eq_true_iff (point := .memory) a b account)

instance instDecidableLegacyAccountsForLangSSA {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (a b : LegacySSA lang profile) (account : Account) :
    Decidable (LegacyAccountsForLang (point := .ssa) a b account) :=
  decidable_of_bool_iff (legacyCheckAccountsForLang (point := .ssa) a b account)
    (legacyCheckAccountsForLang_eq_true_iff (point := .ssa) a b account)

instance instDecidableLegacyAccountsForLangBIR {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (a b : LegacyBIR lang profile) (account : Account) :
    Decidable (LegacyAccountsForLang (point := .bir) a b account) :=
  decidable_of_bool_iff (legacyCheckAccountsForLang (point := .bir) a b account)
    (legacyCheckAccountsForLang_eq_true_iff (point := .bir) a b account)

instance instDecidableLegacyAccountsFor {slice : Slice} {profile : Profile} {point : IRPoint}
    (a b : At slice profile point) (account : Account) :
    Decidable (LegacyAccountsFor a b account) :=
  decidable_of_bool_iff (legacyCheckAccountsFor a b account)
    (legacyCheckAccountsFor_eq_true_iff a b account)

instance instDecidableLegacyAccountsForMIR {slice : Slice} {profile : Profile}
    (a b : MIR (sliceLoweringLanguage slice) profile) (account : Account) :
    Decidable (LegacyAccountsFor (point := .mir) a b account) :=
  decidable_of_bool_iff (legacyCheckAccountsFor (point := .mir) a b account)
    (legacyCheckAccountsFor_eq_true_iff (point := .mir) a b account)

instance instDecidableLegacyAccountsForMemory {slice : Slice} {profile : Profile}
    (a b : Memory (sliceLoweringLanguage slice) profile) (account : Account) :
    Decidable (LegacyAccountsFor (point := .memory) a b account) :=
  decidable_of_bool_iff (legacyCheckAccountsFor (point := .memory) a b account)
    (legacyCheckAccountsFor_eq_true_iff (point := .memory) a b account)

instance instDecidableLegacyAccountsForSSA {slice : Slice} {profile : Profile}
    (a b : LegacySSA (sliceLoweringLanguage slice) profile) (account : Account) :
    Decidable (LegacyAccountsFor (point := .ssa) a b account) :=
  decidable_of_bool_iff (legacyCheckAccountsFor (point := .ssa) a b account)
    (legacyCheckAccountsFor_eq_true_iff (point := .ssa) a b account)

instance instDecidableLegacyAccountsForBIR {slice : Slice} {profile : Profile}
    (a b : LegacyBIR (sliceLoweringLanguage slice) profile) (account : Account) :
    Decidable (LegacyAccountsFor (point := .bir) a b account) :=
  decidable_of_bool_iff (legacyCheckAccountsFor (point := .bir) a b account)
    (legacyCheckAccountsFor_eq_true_iff (point := .bir) a b account)

/-- Projection lemma: under `LegacyAccountsForLang a b account`, every output `.trap` occurrence `out`
in `b` maps solely from `.trap` occurrences `src` in `a` preserving all five observable trap
fields: trap kind, operation ID, persistent evidence key, lexical span, and rendered diagnostic
bytes. -/
theorem LegacyAccountsForLang.trap_preserves_fields {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} {a b : AtLang lang profile point} {account : Account}
    (h : LegacyAccountsForLang a b account) {out src : Occurrence}
    (hout : out ∈ (AtLang.occurrences b).map Prod.fst) (htrap : out.slot = .trap)
    (hmaps : account.MapsTo out src) :
    src.slot = .trap ∧
    ∃ entryA entryB,
      AtLang.trapEntryOf a src = some entryA ∧
      AtLang.trapEntryOf b out = some entryB ∧
      entryB.kind = entryA.kind ∧
      entryB.origin.operation = entryA.origin.operation ∧
      entryB.origin.evidenceKey = entryA.origin.evidenceKey ∧
      entryB.origin.lexical = entryA.origin.lexical ∧
      entryB.renderedBytes (AtLang.project b) = entryA.renderedBytes (AtLang.project a) := by
  obtain ⟨hval, _, htrapClause, _⟩ := h
  obtain ⟨hslotIff, hidEq⟩ := htrapClause out src hmaps
  have hsrcTrap : src.slot = .trap := hslotIff.mp htrap
  have hsrcMem : src ∈ (AtLang.occurrences a).map Prod.fst := hval.2.2.1 out src hmaps
  obtain ⟨entryA, heA, hidA⟩ := AtLang.trapIdentityOf_some_of_mem a hsrcMem hsrcTrap
  obtain ⟨entryB, heB, hidB⟩ := AtLang.trapIdentityOf_some_of_mem b hout htrap
  have heq := hidEq htrap
  rw [hidB, hidA] at heq
  have hfields := TrapIdentity.eq_fields (Option.some.inj heq)
  exact ⟨hsrcTrap, entryA, entryB, heA, heB, hfields⟩

/-! ### Identity, composition, and per-image justification laws for `LegacyAccountsFor` -/

/-- Identity law: `Account.identityFor a` unconditionally accounts for `a → a`. -/
theorem LegacyAccountsForLang.identity {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (a : AtLang lang profile point) :
    LegacyAccountsForLang a a (Account.identityFor a) := by
  unfold LegacyAccountsForLang Account.identityFor
  refine ⟨Account.identity_valid _, ?_, ?_, ?_⟩
  · intro out hout
    exact ⟨out, (Account.mapsTo_identity_iff _ out out).mpr ⟨hout, rfl⟩, rfl⟩
  · intro out src hmaps
    obtain ⟨_, rfl⟩ := (Account.mapsTo_identity_iff _ out src).mp hmaps
    exact ⟨Iff.rfl, fun _ => rfl⟩
  · intro _ _ hlook
    cases hlook

theorem LegacyAccountsFor.identity {slice : Slice} {profile : Profile} {point : IRPoint}
    (a : At slice profile point) :
    LegacyAccountsFor a a (Account.identityFor a) :=
  LegacyAccountsForLang.identity a

private theorem compose_eliminated_lookup_cases (first second : Account)
    {src : Occurrence} {reason : EliminationReason}
    (hlook : AList.lookup (Account.compose first second).eliminated src = some reason) :
    AList.lookup first.eliminated src = some reason ∨
      (¬ (Account.compose first second).Mapped src ∧
        AList.lookup first.eliminated src = none ∧
        first.Mapped src ∧
        (∃ occB, first.MapsTo occB src ∧ AList.lookup second.eliminated occB = some reason) ∧
        (∀ occB, first.MapsTo occB src → second.Eliminated occB)) := by
  have hElimComp : (Account.compose first second).Eliminated src := ⟨reason, hlook⟩
  obtain ⟨hNotMapped, hFirstOrSecond⟩ := (Account.eliminated_compose_iff first second src).mp hElimComp
  have hmem := alist_lookup_mem hlook
  unfold Account.compose at hmem
  dsimp only at hmem
  rcases List.mem_append.mp hmem with hfirst | hsecond
  · left
    exact alist_lookup_of_mem first.eliminatedKeysNodup (List.mem_filter.mp hfirst).1
  · right
    obtain ⟨x, _, hmap⟩ := List.mem_filterMap.mp hsecond
    cases hcond : ((Account.compose first second).mapped.any fun e => e.2.contains x) ||
        (AList.lookup (first.eliminated.filter fun entry =>
          !((Account.compose first second).mapped.any fun e => e.2.contains entry.1)) x).isSome
    · change (if ((Account.compose first second).mapped.any fun e => e.2.contains x) ||
          (AList.lookup (first.eliminated.filter fun entry =>
            !((Account.compose first second).mapped.any fun e => e.2.contains entry.1)) x).isSome
        then none
        else match (first.imagesOf x).mapM (AList.lookup second.eliminated) with
          | some (reason :: _) => some (x, reason)
          | _ => none) = some (src, reason) at hmap
      rw [hcond] at hmap
      simp only [Bool.false_eq_true, ↓reduceIte] at hmap
      cases hm : (first.imagesOf x).mapM (AList.lookup second.eliminated) with
      | none => simp [hm] at hmap
      | some rs =>
        cases rs with
        | nil => simp [hm] at hmap
        | cons r0 rs' =>
          simp only [hm, Option.some.injEq, Prod.mk.injEq] at hmap
          obtain ⟨rfl, rfl⟩ := hmap
          have hcondBoth := Bool.or_eq_false_iff.mp hcond
          have hLookFilt : AList.lookup (first.eliminated.filter fun entry =>
              !((Account.compose first second).mapped.any fun e => e.2.contains entry.1)) x =
              if !((Account.compose first second).mapped.any fun e => e.2.contains x) then
                AList.lookup first.eliminated x
              else none :=
            alist_lookup_filter_key
              (fun k => !((Account.compose first second).mapped.any fun e => e.2.contains k))
              first.eliminated x
          have hFirstNone : AList.lookup first.eliminated x = none := by
            have hIsSomeFalse := hcondBoth.2
            rw [hLookFilt, hcondBoth.1] at hIsSomeFalse
            simp only [Bool.not_false, ↓reduceIte] at hIsSomeFalse
            cases hl : AList.lookup first.eliminated x with
            | none => rfl
            | some r => rw [hl] at hIsSomeFalse; cases hIsSomeFalse
          have hSecondAll : first.Mapped x ∧ ∀ occB, first.MapsTo occB x → second.Eliminated occB := by
            rcases hFirstOrSecond with ⟨r1, hr1⟩ | hS
            · rw [hFirstNone] at hr1; cases hr1
            · exact hS
          cases himgs : first.imagesOf x with
          | nil =>
            rw [himgs] at hm
            simp [List.mapM_nil, pure] at hm
          | cons occB rest =>
            rw [himgs, List.mapM_cons] at hm
            cases hl2 : AList.lookup second.eliminated occB with
            | none => simp [hl2, bind, Option.bind] at hm
            | some rB =>
              simp only [hl2, bind, Option.bind] at hm
              cases hrest : rest.mapM (AList.lookup second.eliminated) with
              | none => simp [hrest] at hm
              | some _ =>
                simp only [hrest, pure, Option.some.injEq, List.cons.injEq] at hm
                obtain ⟨rfl, _⟩ := hm
                have hmemImg : occB ∈ first.imagesOf x := by rw [himgs]; exact List.mem_cons_self
                exact ⟨hNotMapped, hFirstNone, hSecondAll.1,
                  ⟨occB, (first.mem_imagesOf_iff x occB).mp hmemImg, hl2⟩, hSecondAll.2⟩
    · change (if ((Account.compose first second).mapped.any fun e => e.2.contains x) ||
          (AList.lookup (first.eliminated.filter fun entry =>
            !((Account.compose first second).mapped.any fun e => e.2.contains entry.1)) x).isSome
        then none
        else match (first.imagesOf x).mapM (AList.lookup second.eliminated) with
          | some (reason :: _) => some (x, reason)
          | _ => none) = some (src, reason) at hmap
      rw [hcond] at hmap
      simp at hmap

private theorem lookup_compose_eliminated_of_first (first second : Account)
    {src : Occurrence} {reason : EliminationReason}
    (h : AList.lookup first.eliminated src = some reason) :
    AList.lookup (Account.compose first second).eliminated src = some reason := by
  have hNotMapped : ¬ (Account.compose first second).Mapped src := by
    rintro ⟨occC, hmaps⟩
    obtain ⟨occB, _, hmaps1⟩ := (Account.mapsTo_compose_iff first second occC src).mp hmaps
    exact Account.not_eliminated_of_mapped first ⟨occB, hmaps1⟩ ⟨reason, h⟩
  obtain ⟨r', hr'⟩ := (Account.eliminated_compose_iff first second src).mpr
    ⟨hNotMapped, Or.inl ⟨reason, h⟩⟩
  rcases compose_eliminated_lookup_cases first second hr' with hfirst | ⟨_, hNone, _, _, _⟩
  · rw [h] at hfirst
    cases Option.some.inj hfirst
    exact hr'
  · rw [h] at hNone
    cases hNone

/-- Explicit premise for collapsing two sequential occurrence accounts `first` (`a → b`) and
`second` (`b → c`) into a direct `LegacyAccountsForLang a c (Account.compose first second)`:
every elimination `(srcA, reason)` recorded in `(Account.compose first second).eliminated`
is justified in the source `a` relative to `Account.compose first second`.

Eliminations inherited from `first.eliminated` are automatically justified in `a` by
`LegacyAccountsForLang a b first` (via monotonicity of `EliminationJustified`). This premise is
therefore needed only for sources that survived `first` into intermediate occurrences in `b`
and were eliminated by `second` (when `first` did not enable a new syntactic elimination in `b`).
When `first` enables a new elimination in `b` (such as branch folding making a trap block
unreachable before dead-block elimination removes it), sequential composition remains sound
through the intermediate IR `b` via `LegacyAccountsForLang.compose_through_intermediate`. -/
def ComposedEliminationsJustified {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} (a : AtLang lang profile point) (first second : Account) : Prop :=
  ∀ srcA reason,
    AList.lookup (Account.compose first second).eliminated srcA = some reason →
    EliminationJustified a (Account.compose first second) srcA reason

/-- Executable decision procedure for `ComposedEliminationsJustified`. -/
def checkComposedEliminationsJustified {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (a : AtLang lang profile point)
    (first second : Account) : Bool :=
  let comp := Account.compose first second
  let justified := justifiedEliminated a comp
  comp.eliminated.all fun entry => justified.contains entry.1

theorem checkComposedEliminationsJustified_eq_true_iff {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (a : AtLang lang profile point)
    (first second : Account) :
    checkComposedEliminationsJustified a first second = true ↔
      ComposedEliminationsJustified a first second := by
  unfold checkComposedEliminationsJustified ComposedEliminationsJustified
  dsimp only
  simp only [List.all_eq_true, List.contains_eq_mem, decide_eq_true_eq]
  constructor
  · intro hall srcA reason hlook
    exact (mem_justifiedEliminated_iff a (Account.compose first second) hlook).mp
      (hall (srcA, reason) (alist_lookup_mem hlook))
  · intro h entry hentry
    have hlook := alist_lookup_of_mem (Account.compose first second).eliminatedKeysNodup hentry
    exact (mem_justifiedEliminated_iff a (Account.compose first second) hlook).mpr
      (h entry.1 entry.2 hlook)

instance instDecidableComposedEliminationsJustified {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} (a : AtLang lang profile point)
    (first second : Account) : Decidable (ComposedEliminationsJustified a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified a first second)
    (checkComposedEliminationsJustified_eq_true_iff a first second)

instance instDecidableComposedEliminationsJustifiedAt {slice : Slice} {profile : Profile}
    {point : IRPoint} (a : At slice profile point)
    (first second : Account) : Decidable (ComposedEliminationsJustified a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified a first second)
    (checkComposedEliminationsJustified_eq_true_iff a first second)

instance instDecidableComposedEliminationsJustifiedMIR {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (a : MIR lang profile) (first second : Account) :
    Decidable (ComposedEliminationsJustified (point := .mir) a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified (point := .mir) a first second)
    (checkComposedEliminationsJustified_eq_true_iff (point := .mir) a first second)

instance instDecidableComposedEliminationsJustifiedMemory {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (a : Memory lang profile) (first second : Account) :
    Decidable (ComposedEliminationsJustified (point := .memory) a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified (point := .memory) a first second)
    (checkComposedEliminationsJustified_eq_true_iff (point := .memory) a first second)

instance instDecidableComposedEliminationsJustifiedSSA {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (a : LegacySSA lang profile) (first second : Account) :
    Decidable (ComposedEliminationsJustified (point := .ssa) a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified (point := .ssa) a first second)
    (checkComposedEliminationsJustified_eq_true_iff (point := .ssa) a first second)

instance instDecidableComposedEliminationsJustifiedBIR {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (a : LegacyBIR lang profile) (first second : Account) :
    Decidable (ComposedEliminationsJustified (point := .bir) a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified (point := .bir) a first second)
    (checkComposedEliminationsJustified_eq_true_iff (point := .bir) a first second)

/-- Unconditional intermediate-occurrence composition soundness: given `LegacyAccountsForLang a b first`
and `LegacyAccountsForLang b c second`, `Account.compose first second` is always valid between `a` and
`c`, every output occurrence in `c` traces through an intermediate occurrence `midB` in `b`
preserving `Origin`, every mapped pair preserves `.trap` status and full `TrapIdentity` through
`midB`, and every eliminated source `srcA` in the composed ledger is either justified directly in
`a` (eliminated by `first`) or mapped by `first` with EVERY intermediate image `occB` in `b`
eliminated by `second` and justified in `b`. -/
theorem LegacyAccountsForLang.compose_through_intermediate
    {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} {a b c : AtLang lang profile point} {first second : Account}
    (h1 : LegacyAccountsForLang a b first) (h2 : LegacyAccountsForLang b c second) :
    let occsA := (AtLang.occurrences a).map Prod.fst
    let occsB := (AtLang.occurrences b).map Prod.fst
    let occsC := (AtLang.occurrences c).map Prod.fst
    let comp := Account.compose first second
    comp.Valid occsA occsC ∧
    (∀ outC ∈ occsC, ∃ midB ∈ occsB, ∃ srcA ∈ occsA,
      second.MapsTo outC midB ∧ first.MapsTo midB srcA ∧ comp.MapsTo outC srcA ∧
      AtLang.originOf c outC = AtLang.originOf b midB ∧
      AtLang.originOf b midB = AtLang.originOf a srcA) ∧
    (∀ outC srcA, comp.MapsTo outC srcA →
      ∃ midB ∈ occsB, second.MapsTo outC midB ∧ first.MapsTo midB srcA ∧
        (outC.slot = .trap ↔ midB.slot = .trap) ∧
        (midB.slot = .trap ↔ srcA.slot = .trap) ∧
        (outC.slot = .trap →
          AtLang.trapIdentityOf c outC = AtLang.trapIdentityOf b midB ∧
          AtLang.trapIdentityOf b midB = AtLang.trapIdentityOf a srcA)) ∧
    (∀ srcA reason, AList.lookup comp.eliminated srcA = some reason →
      (AList.lookup first.eliminated srcA = some reason ∧ EliminationJustified a first srcA reason) ∨
      (¬ comp.Mapped srcA ∧ first.Mapped srcA ∧
        (∃ occB ∈ occsB, first.MapsTo occB srcA ∧
          AList.lookup second.eliminated occB = some reason ∧
          EliminationJustified b second occB reason) ∧
        (∀ occB, first.MapsTo occB srcA →
          ∃ reasonB, AList.lookup second.eliminated occB = some reasonB ∧
            EliminationJustified b second occB reasonB))) := by
  obtain ⟨hv1, horig1, htrap1, helim1⟩ := h1
  obtain ⟨hv2, horig2, htrap2, helim2⟩ := h2
  refine ⟨Account.compose_valid hv1 hv2, ?_, ?_, ?_⟩
  · intro outC houtC
    obtain ⟨midB, hmaps2, heq2⟩ := horig2 outC houtC
    have hmidInB := hv2.2.2.1 outC midB hmaps2
    obtain ⟨srcA, hmaps1, heq1⟩ := horig1 midB hmidInB
    have hsrcInA := hv1.2.2.1 midB srcA hmaps1
    exact ⟨midB, hmidInB, srcA, hsrcInA, hmaps2, hmaps1,
      (Account.mapsTo_compose_iff first second outC srcA).mpr ⟨midB, hmaps2, hmaps1⟩,
      heq2, heq1⟩
  · intro outC srcA hmapsC
    obtain ⟨midB, hmaps2, hmaps1⟩ := (Account.mapsTo_compose_iff first second outC srcA).mp hmapsC
    have hmidInB := hv2.2.2.1 outC midB hmaps2
    obtain ⟨hslot2, hid2⟩ := htrap2 outC midB hmaps2
    obtain ⟨hslot1, hid1⟩ := htrap1 midB srcA hmaps1
    refine ⟨midB, hmidInB, hmaps2, hmaps1, hslot2, hslot1, fun htrapC => ?_⟩
    exact ⟨hid2 htrapC, hid1 (hslot2.mp htrapC)⟩
  · intro srcA reason hlook
    rcases compose_eliminated_lookup_cases first second hlook with
      hfirst | ⟨hNotMapped, _, hMapped1, ⟨occB, hmaps1, hlook2⟩, hAllElim⟩
    · exact Or.inl ⟨hfirst, helim1 srcA reason hfirst⟩
    · refine Or.inr ⟨hNotMapped, hMapped1, ?_, ?_⟩
      · obtain ⟨srcs, hmemM, _⟩ := (first.mapsTo_iff_mem_mapped occB srcA).mp hmaps1
        have hoccBInB := hv1.1 occB (List.mem_map.mpr ⟨(occB, srcs), hmemM, rfl⟩)
        exact ⟨occB, hoccBInB, hmaps1, hlook2, helim2 occB reason hlook2⟩
      · intro occB' hmaps1'
        obtain ⟨reasonB, hlook2'⟩ := hAllElim occB' hmaps1'
        exact ⟨reasonB, hlook2', helim2 occB' reasonB hlook2'⟩

/-- Exact characterization of direct composition: given `LegacyAccountsForLang a b first` and
`LegacyAccountsForLang b c second`, `LegacyAccountsForLang a c (Account.compose first second)` holds
if and only if every composed elimination is justified in the source `a`. -/
theorem LegacyAccountsForLang.compose_iff {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} {a b c : AtLang lang profile point} {first second : Account}
    (h1 : LegacyAccountsForLang a b first) (h2 : LegacyAccountsForLang b c second) :
    LegacyAccountsForLang a c (Account.compose first second) ↔
      ComposedEliminationsJustified a first second := by
  constructor
  · intro hcomp
    exact hcomp.2.2.2
  · intro hElim
    obtain ⟨hv, horig, htrap, _⟩ := LegacyAccountsForLang.compose_through_intermediate h1 h2
    refine ⟨hv, ?_, ?_, hElim⟩
    · intro outC houtC
      obtain ⟨_, _, srcA, _, _, _, hmapsC, heq2, heq1⟩ := horig outC houtC
      exact ⟨srcA, hmapsC, heq2.trans heq1⟩
    · intro outC srcA hmapsC
      obtain ⟨_, _, _, _, hslot2, hslot1, hid⟩ := htrap outC srcA hmapsC
      refine ⟨hslot2.trans hslot1, fun htrapC => ?_⟩
      obtain ⟨h2eq, h1eq⟩ := hid htrapC
      exact h2eq.trans h1eq

/-- Composition law: if `first` accounts for `a → b`, `second` accounts for `b → c`, and
each composed elimination is justified in `a` (`ComposedEliminationsJustified a first second`),
then `Account.compose first second` accounts for `a → c`. -/
theorem LegacyAccountsForLang.compose {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} {a b c : AtLang lang profile point} {first second : Account}
    (h1 : LegacyAccountsForLang a b first) (h2 : LegacyAccountsForLang b c second)
    (hElim : ComposedEliminationsJustified a first second) :
    LegacyAccountsForLang a c (Account.compose first second) :=
  (LegacyAccountsForLang.compose_iff h1 h2).mpr hElim

theorem LegacyAccountsFor.compose {slice : Slice} {profile : Profile} {point : IRPoint}
    {a b c : At slice profile point} {first second : Account}
    (h1 : LegacyAccountsFor a b first) (h2 : LegacyAccountsFor b c second)
    (hElim : ComposedEliminationsJustified a first second) :
    LegacyAccountsFor a c (Account.compose first second) :=
  LegacyAccountsForLang.compose h1 h2 hElim

/-- Intermediate-pullback composition corollary: if every source occurrence `srcA` eliminated only
at the second stage (not surviving into `c`, not eliminated by `first`, and mapped by `first` to
an intermediate occurrence `occB` eliminated by `second` with `reason`) pulls its elimination
justification back from `b` to `a`, then `Account.compose first second` accounts for `a → c`. -/
theorem LegacyAccountsForLang.compose_of_second_pullback
    {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} {a b c : AtLang lang profile point} {first second : Account}
    (h1 : LegacyAccountsForLang a b first) (h2 : LegacyAccountsForLang b c second)
    (hPullback : ∀ srcA occB reason,
      ¬ (Account.compose first second).Mapped srcA →
      AList.lookup first.eliminated srcA = none →
      first.MapsTo occB srcA →
      AList.lookup second.eliminated occB = some reason →
      EliminationJustified b second occB reason →
      EliminationJustified a (Account.compose first second) srcA reason) :
    LegacyAccountsForLang a c (Account.compose first second) := by
  refine LegacyAccountsForLang.compose h1 h2 fun srcA reason hlook => ?_
  rcases compose_eliminated_lookup_cases first second hlook with
    hfirst | ⟨hNotMapped, hFirstNone, _, ⟨occB, hmaps1, hlook2⟩, _⟩
  · exact EliminationJustified.mono
      (fun _ _ h => lookup_compose_eliminated_of_first first second h)
      (h1.2.2.2 srcA reason hfirst)
  · exact hPullback srcA occB reason hNotMapped hFirstNone hmaps1 hlook2
      (h2.2.2.2 occB reason hlook2)

theorem LegacyAccountsFor.compose_of_second_pullback {slice : Slice} {profile : Profile} {point : IRPoint}
    {a b c : At slice profile point} {first second : Account}
    (h1 : LegacyAccountsFor a b first) (h2 : LegacyAccountsFor b c second)
    (hPullback : ∀ srcA occB reason,
      ¬ (Account.compose first second).Mapped srcA →
      AList.lookup first.eliminated srcA = none →
      first.MapsTo occB srcA →
      AList.lookup second.eliminated occB = some reason →
      EliminationJustified b second occB reason →
      EliminationJustified a (Account.compose first second) srcA reason) :
    LegacyAccountsFor a c (Account.compose first second) :=
  LegacyAccountsForLang.compose_of_second_pullback h1 h2 hPullback

/-- Per-image elimination soundness (F4 carry-over): although `Account.compose` retains only
the first image's `EliminationReason` in its composed `eliminated` ledger, `LegacyAccountsFor`
verifies the elimination justification in the intermediate IR `b` for EVERY image `occB` of
`srcA`. -/
theorem LegacyAccountsForLang.compose_all_images_justified {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {point : IRPoint} {a b c : AtLang lang profile point}
    {first second : Account}
    (h1 : LegacyAccountsForLang a b first) (h2 : LegacyAccountsForLang b c second)
    {srcA occB : Occurrence} {reasonB : EliminationReason}
    (himg : first.MapsTo occB srcA)
    (helim : AList.lookup second.eliminated occB = some reasonB) :
    occB ∈ (AtLang.occurrences b).map Prod.fst ∧ EliminationJustified b second occB reasonB := by
  obtain ⟨srcs, hmem, _⟩ := (first.mapsTo_iff_mem_mapped occB srcA).mp himg
  exact ⟨h1.1.1 occB (List.mem_map.mpr ⟨(occB, srcs), hmem, rfl⟩), h2.2.2.2 occB reasonB helim⟩

/-- Congruence under exact `MapsTo` and `eliminated`-lookup equality. -/
theorem LegacyAccountsForLang.congr {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {point : IRPoint} {a b : AtLang lang profile point} {w₁ w₂ : Account}
    (hmaps : ∀ out src, w₁.MapsTo out src ↔ w₂.MapsTo out src)
    (hkeysM : ∀ out, out ∈ List.map Prod.fst w₁.mapped ↔ out ∈ List.map Prod.fst w₂.mapped)
    (helim : ∀ src, AList.lookup w₁.eliminated src = AList.lookup w₂.eliminated src) :
    LegacyAccountsForLang a b w₁ ↔ LegacyAccountsForLang a b w₂ := by
  have hkeysE : ∀ src, src ∈ List.map Prod.fst w₁.eliminated ↔ src ∈ List.map Prod.fst w₂.eliminated := by
    intro src
    constructor
    · intro hmem
      obtain ⟨⟨k, r⟩, hkr, rfl⟩ := List.mem_map.mp hmem
      have hl1 := alist_lookup_of_mem w₁.eliminatedKeysNodup hkr
      rw [helim] at hl1
      exact List.mem_map.mpr ⟨(k, r), alist_lookup_mem hl1, rfl⟩
    · intro hmem
      obtain ⟨⟨k, r⟩, hkr, rfl⟩ := List.mem_map.mp hmem
      have hl2 := alist_lookup_of_mem w₂.eliminatedKeysNodup hkr
      rw [← helim] at hl2
      exact List.mem_map.mpr ⟨(k, r), alist_lookup_mem hl2, rfl⟩
  have hmapped : ∀ src, w₁.Mapped src ↔ w₂.Mapped src := fun src =>
    ⟨fun ⟨o, h⟩ => ⟨o, (hmaps o src).mp h⟩, fun ⟨o, h⟩ => ⟨o, (hmaps o src).mpr h⟩⟩
  have helimP : ∀ src, w₁.Eliminated src ↔ w₂.Eliminated src := fun src => by
    unfold Account.Eliminated; rw [helim]
  have hsub12 : ∀ occ r, AList.lookup w₁.eliminated occ = some r →
      AList.lookup w₂.eliminated occ = some r := fun occ _ h => (helim occ).symm.trans h
  have hsub21 : ∀ occ r, AList.lookup w₂.eliminated occ = some r →
      AList.lookup w₁.eliminated occ = some r := fun occ _ h => (helim occ).trans h
  constructor
  · rintro ⟨⟨v1, v2, v3, v4, v5⟩, ho, ht, he⟩
    exact ⟨⟨fun o h => v1 o ((hkeysM o).mpr h),
      fun o h => let ⟨s, hs⟩ := v2 o h; ⟨s, (hmaps o s).mp hs⟩,
      fun o s h => v3 o s ((hmaps o s).mpr h),
      fun s h => v4 s ((hkeysE s).mpr h),
      fun s h => (v5 s h).imp (hmapped s).mp (helimP s).mp⟩,
      fun o h => let ⟨s, hs, eq⟩ := ho o h; ⟨s, (hmaps o s).mp hs, eq⟩,
      fun o s hs => ht o s ((hmaps o s).mpr hs),
      fun s r hl => EliminationJustified.mono hsub12 (he s r ((helim s).trans hl))⟩
  · rintro ⟨⟨v1, v2, v3, v4, v5⟩, ho, ht, he⟩
    exact ⟨⟨fun o h => v1 o ((hkeysM o).mp h),
      fun o h => let ⟨s, hs⟩ := v2 o h; ⟨s, (hmaps o s).mpr hs⟩,
      fun o s h => v3 o s ((hmaps o s).mp h),
      fun s h => v4 s ((hkeysE s).mp h),
      fun s h => (v5 s h).imp (hmapped s).mpr (helimP s).mpr⟩,
      fun o h => let ⟨s, hs, eq⟩ := ho o h; ⟨s, (hmaps o s).mpr hs, eq⟩,
      fun o s hs => ht o s ((hmaps o s).mp hs),
      fun s r hl => EliminationJustified.mono hsub21 (he s r ((helim s).symm.trans hl))⟩

/-- A located computation can justify dead-value elimination only when it writes
virtual registers and has no residual trap. Synthetic operations have no such justification. -/
def ssaInstPure {Ty : Type} {lang : LoweringLanguage Ty} : SSAOp lang → Bool
  | .located _ (.op (opcode := opcode) (.reg _) _ _ checks addresses) =>
    addresses.isEmpty && checks.all (·.disposition != .residual) && Operator.isPure opcode
  | .located _ (.addWithOverflow _ (.reg _) (.reg _) ..) => true
  | _ => false

def ssaInstUseIds {Ty : Type} {lang : LoweringLanguage Ty} (op : SSAOp lang) : List Nat :=
  op.regUses.map Prod.fst

private def regOpDefIds {Ty : Type} {lang : LoweringLanguage Ty} (op : SSAOp lang) : List Nat :=
  op.defs.map Prod.fst

#guard_msgs (drop info) in #print axioms regOpDefIds.eq_1

private def regTermUseIds {Ty : Type} {lang : LoweringLanguage Ty} (term : RegTerminator lang) :
    List Nat := term.regUses.map Prod.fst

#guard_msgs (drop info) in #print axioms regTermUseIds.eq_1

private def regCallee {Ty : Type} {lang : LoweringLanguage Ty} : SSAOp lang → Option FnId
  | .located _ (.call callee ..) => some callee
  | _ => none

#guard_msgs (drop info) in #print axioms regCallee.eq_1

private def regSSASuccs {Ty : Type} {lang : LoweringLanguage Ty}
    (term : Terminator (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    List BlockId := term.successors.map CFGEdge.target

#guard_msgs (drop info) in #print axioms regSSASuccs.eq_1

private def regBIRSuccs {Ty : Type} {lang : LoweringLanguage Ty}
    (term : BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    List BlockId := term.successors.map CFGEdge.target

def RegisterIR.occurrences {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    RegisterIR lang profile → List (Occurrence × Origin)
  | .ssa input => input.occurrences
  | .bir input => input.occurrences

def RegisterIR.reachableFunctions {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    RegisterIR lang profile → List FnId
  | .ssa input => progReachableFunctions regSSASuccs regCallee input.entry input.functions
  | .bir input => input.reachableFunctions

def RegisterIR.blockUnreachable {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (ir : RegisterIR lang profile) (fn : FnId) (block : BlockId) : Bool :=
  match ir with
  | .ssa input =>
    match AList.lookup input.functions fn with
    | none => true
    | some (_, graph) => !(cfgReachableBlocks regSSASuccs graph).contains block
  | .bir input =>
    match AList.lookup input.functions fn with
    | none => true
    | some (_, graph) => !(BIR.reachableBlocks graph).contains block

def RegisterIR.occurrencePure {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    RegisterIR lang profile → Occurrence → Bool
  | .ssa input => cfgOccurrencePure ssaInstPure input.functions
  | .bir input => cfgOccurrencePure ssaInstPure input.functions

def RegisterIR.occurrenceUsers {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    RegisterIR lang profile → Occurrence → List Occurrence
  | .ssa input => cfgOccurrenceUsers regOpDefIds ssaInstUseIds input.functions
  | .bir input => cfgOccurrenceUsers regOpDefIds ssaInstUseIds input.functions

def RegisterIR.occurrenceTermUserBlocks {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    RegisterIR lang profile → Occurrence → List BlockId
  | .ssa input => cfgOccurrenceTermUserBlocks regOpDefIds (regTermUseIds ∘ RegTerminator.ofSSA) input.functions
  | .bir input => cfgOccurrenceTermUserBlocks regOpDefIds
      (regTermUseIds ∘ RegTerminator.ofBIR input.sites.size) input.functions

def RegisterIR.originOf {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (ir : RegisterIR lang profile) (occ : Occurrence) : Option Origin :=
  AList.lookup ir.occurrences occ

def RegisterIR.trapIdentityOf {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (ir : RegisterIR lang profile) (occ : Occurrence) : Option TrapIdentity :=
  match ir with
  | .ssa input =>
    (AList.lookup (cfgTrapEntries Terminator.trapEntry input.functions) occ).map
      (TrapIdentity.ofEntry input.project)
  | .bir input =>
    (AList.lookup (cfgTrapEntries (fun
      | .trap slot => input.sites[slot.index]?
      | _ => none) input.functions) occ).map (TrapIdentity.ofEntry input.project)

inductive RegisterIR.EliminationJustified {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (ir : RegisterIR lang profile) (account : Account) :
    Occurrence → EliminationReason → Prop where
  | unreachableFunction {occ : Occurrence} :
      occ.fn ∉ RegisterIR.reachableFunctions ir →
      RegisterIR.EliminationJustified ir account occ .unreachableFunction
  | unreachableBlock {occ : Occurrence} :
      (occ.fn ∉ RegisterIR.reachableFunctions ir ∨
        RegisterIR.blockUnreachable ir occ.fn occ.block = true) →
      RegisterIR.EliminationJustified ir account occ .unreachableBlock
  | deadValue {occ : Occurrence} :
      RegisterIR.occurrencePure ir occ = true →
      (∀ u ∈ RegisterIR.occurrenceUsers ir occ, account.Eliminated u) →
      (∀ u ∈ RegisterIR.occurrenceUsers ir occ, ∀ reasonU,
        AList.lookup account.eliminated u = some reasonU →
        RegisterIR.EliminationJustified ir account u reasonU) →
      (∀ blk ∈ RegisterIR.occurrenceTermUserBlocks ir occ,
        occ.fn ∉ RegisterIR.reachableFunctions ir ∨
          RegisterIR.blockUnreachable ir occ.fn blk = true) →
      (∀ blk ∈ RegisterIR.occurrenceTermUserBlocks ir occ,
        ∀ o ∈ (RegisterIR.occurrences ir).map Prod.fst,
          o.fn = occ.fn → o.block = blk → account.Eliminated o) →
      (∀ blk ∈ RegisterIR.occurrenceTermUserBlocks ir occ,
        ∀ o ∈ (RegisterIR.occurrences ir).map Prod.fst,
          o.fn = occ.fn → o.block = blk → ∀ reasonO,
          AList.lookup account.eliminated o = some reasonO →
          RegisterIR.EliminationJustified ir account o reasonO) →
      RegisterIR.EliminationJustified ir account occ .deadValue

def RegisterIR.AccountsFor {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (a b : RegisterIR lang profile) (account : Account) : Prop :=
  let occsA := (RegisterIR.occurrences a).map Prod.fst
  let occsB := (RegisterIR.occurrences b).map Prod.fst
  account.Valid occsA occsB ∧
  (∀ out ∈ occsB, ∃ src, account.MapsTo out src ∧ RegisterIR.originOf b out = RegisterIR.originOf a src) ∧
  (∀ out src, account.MapsTo out src →
    (out.slot = .trap ↔ src.slot = .trap) ∧
    (out.slot = .trap → RegisterIR.trapIdentityOf b out = RegisterIR.trapIdentityOf a src)) ∧
  (∀ src reason, AList.lookup account.eliminated src = some reason →
    RegisterIR.EliminationJustified a account src reason)

abbrev SSA.AccountsFor {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (a b : SSA lang profile) (account : Account) : Prop :=
  RegisterIR.AccountsFor (.ssa a) (.ssa b) account

abbrev BIR.AccountsFor {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (a b : BIR lang profile) (account : Account) : Prop :=
  RegisterIR.AccountsFor (.bir a) (.bir b) account

/-! ## Controls for `Account.mkChecked`, `LegacyRegisterFormation`, `legacyFirstUnsupported`, and `LegacyAccountsFor` -/

section Controls

private def ctrlProj : Project := Project.singleton mainSourcePath (SourceText.ofBytes [52, 50])
private def ctrlSpan : FileSpan := ⟨⟨0⟩, 0, 1, 1, 1⟩
private def ctrlMain : FnId :=
  ⟨⟨⟨⟨"pkg"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by decide⟩, ⟨"main"⟩⟩
private def ctrlHelper : FnId := { ctrlMain with name := ⟨"helper"⟩ }
private def ctrlExtern : FnId := { ctrlMain with name := ⟨"extern_fn"⟩ }
private def ctrlOrigin (site : Nat) : Origin :=
  ⟨⟨site⟩, ctrlSpan, ⟨.function ctrlMain, ⟨[]⟩⟩⟩

private def ctrlLCB : Profile := ⟨.lcb, .x86_64Linux, 64, 4096, 1000000⟩
private def ctrlLLVM : Profile := ⟨.llvm, .x86_64Linux, 64, 4096, 1000000⟩

private abbrev s0Lang := sliceLoweringLanguage slice0
private abbrev s0Core := sliceLanguage slice0
private abbrev u8Ty : EarlyTy := s0Lang.intTy .u8
private abbrev u32Ty : EarlyTy := s0Lang.intTy .u32
private abbrev boolTy : EarlyTy := s0Lang.bool

private def ctrlOcc (fn : FnId) (blk : Nat) (slot : OccurrenceSlot) : Occurrence :=
  ⟨fn, ⟨blk⟩, slot⟩

-- Control 1: `Account.mkChecked` accepts valid runtime inputs and rejects every invariant violation.
example :
    let o1 := ctrlOcc ctrlMain 0 (.instruction 0)
    let o2 := ctrlOcc ctrlMain 0 (.instruction 1)
    let o3 := ctrlOcc ctrlMain 0 (.instruction 2)
    (Account.mkChecked [(o2, [o1])] [(o3, .deadValue)]).isSome = true ∧
    Account.mkChecked [(o2, [o1]), (o2, [o3])] [] = none ∧
    Account.mkChecked [(o2, [o1, o1])] [] = none ∧
    Account.mkChecked [] [(o1, .deadValue), (o1, .unreachableBlock)] = none ∧
    Account.mkChecked [(o2, [o1])] [(o1, .deadValue)] = none := by
  decide

-- Well-formed checked-add BIR program parameterized by integer width (`u8` or `u32`).
private def checkedAddBIR (profile : Profile) (t : IntTy) (litBytes : List UInt8) :
    LegacyBIR s0Lang profile :=
  let ty := s0Lang.intTy t
  let sumV : LegacySSAValue EarlyTy ty := ⟨0⟩
  let flgV : LegacySSAValue EarlyTy boolTy := ⟨1⟩
  let lit : LegacySSARead EarlyTy s0Lang.literal ty := .literal ⟨litBytes⟩
  let b0 : Block _ _ _ :=
    ⟨⟨0⟩, [],
      [⟨ctrlOrigin 0, .addWithOverflow t sumV flgV lit lit⟩],
      .branch (.value flgV) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩
  let b1 : Block _ _ _ := ⟨⟨1⟩, [], [], .trap ⟨0⟩, []⟩
  let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .ret (some ⟨ty, .value sumV⟩), []⟩
  ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some ty⟩)],
    [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2]⟩)], [], #[⟨.overflow, ctrlOrigin 0⟩], [], []⟩

-- Control 2: `LegacyRegisterFormation` accepts valid `u8`/`u32` checked-add, zero-slot self-loop,
-- and parameterized loop, and rejects aliased `dst`/`flag`, sibling non-dominance, bad literal,
-- bad opcode signature, out-of-bounds trap index, and unreachable-block local defects.
example :
    let goodU8 := checkedAddBIR ctrlLCB .u8 [20]
    let goodU32 := checkedAddBIR ctrlLCB .u32 [20, 0, 0, 0]
    let zeroLoop : LegacyBIR s0Lang ctrlLCB :=
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩]⟩)], [], #[], [], []⟩
    let paramLoop : LegacyBIR s0Lang ctrlLCB :=
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .jump ⟨⟨1⟩, [⟨u8Ty, .literal ⟨[1]⟩⟩]⟩, []⟩
      let b1 : Block _ _ _ :=
        ⟨⟨1⟩, [⟨u8Ty, ⟨0⟩⟩],
          [⟨ctrlOrigin 0, .addWithOverflow .u8 ⟨1⟩ ⟨2⟩ (.value ⟨0⟩) (.literal ⟨[1]⟩)⟩],
          .branch (.value ⟨2⟩) ⟨⟨1⟩, [⟨u8Ty, .value ⟨1⟩⟩]⟩ ⟨⟨2⟩, []⟩, []⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2]⟩)], [], #[], [], []⟩
    let aliased : LegacyBIR s0Lang ctrlLCB :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨ctrlOrigin 0, .addWithOverflow .u8 ⟨0⟩ ⟨0⟩ (.literal ⟨[1]⟩) (.literal ⟨[1]⟩)⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let siblingNonDom : LegacyBIR s0Lang ctrlLCB :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨ctrlOrigin 0, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[1]⟩)⟩],
          .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩
      let b1 : Block _ _ _ :=
        ⟨⟨1⟩, [],
          [⟨ctrlOrigin 1, .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨2⟩ ()
            (.cons (.literal ⟨[7]⟩) .nil)⟩],
          .ret (some ⟨u8Ty, .value ⟨2⟩⟩), []⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .value ⟨2⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2]⟩)], [], #[], [], []⟩
    let badLit := checkedAddBIR ctrlLCB .u32 [20]
    let badTrapIdx : LegacyBIR s0Lang ctrlLCB :=
      { goodU8 with sites := #[] }
    let badUnreachable : LegacyBIR s0Lang ctrlLCB :=
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
      let dead : Block _ _ _ :=
        ⟨⟨1⟩, [],
          [⟨ctrlOrigin 1, .op (opcode := .named ⟨"bogus"⟩) (types := []) (ty := u8Ty) ⟨0⟩ () .nil⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, dead]⟩)], [], #[], [], []⟩
    goodU8.RegisterFormation (language := s0Core) ∧
    goodU32.RegisterFormation (language := s0Core) ∧
    zeroLoop.RegisterFormation (language := s0Core) ∧
    paramLoop.RegisterFormation (language := s0Core) ∧
    ¬ aliased.RegisterFormation (language := s0Core) ∧
    ¬ siblingNonDom.RegisterFormation (language := s0Core) ∧
    ¬ badLit.RegisterFormation (language := s0Core) ∧
    ¬ badTrapIdx.RegisterFormation (language := s0Core) ∧
    ¬ badUnreachable.RegisterFormation (language := s0Core) := by
  decide

-- Control 3: `legacyFirstUnsupported` accepts `u8` on both backends, accepts `u32` on LLVM, refuses `u32`
-- on LCB with `IntWidthSupported`, allows unreachable calls, refuses reachable internal/foreign
-- calls, and enforces operation-before-width precedence (`div` on `u32` cites `OperationSupported`).
example :
    let u8LCB := checkedAddBIR ctrlLCB .u8 [20]
    let u32LLVM := checkedAddBIR ctrlLLVM .u32 [20, 0, 0, 0]
    let u32LCB := checkedAddBIR ctrlLCB .u32 [20, 0, 0, 0]
    let unreachCall : LegacyBIR s0Lang ctrlLCB :=
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
      let dead : Block _ _ _ :=
        ⟨⟨1⟩, [], [⟨ctrlOrigin 1, .call ctrlHelper (some ⟨u8Ty, ⟨0⟩⟩) []⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      let h0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[1]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩), (ctrlHelper, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, dead]⟩), (ctrlHelper, [], ⟨⟨0⟩, #[h0]⟩)], [], #[], [], []⟩
    let reachCall : LegacyBIR s0Lang ctrlLCB :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨ctrlOrigin 1, .call ctrlHelper (some ⟨u8Ty, ⟨0⟩⟩) []⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      let h0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[1]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩), (ctrlHelper, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩), (ctrlHelper, [], ⟨⟨0⟩, #[h0]⟩)], [], #[], [], []⟩
    let reachForeign : LegacyBIR s0Lang ctrlLCB :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨ctrlOrigin 1, .call ctrlExtern (some ⟨u8Ty, ⟨0⟩⟩) []⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩), (ctrlExtern, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let divU32 : LegacyBIR s0Lang ctrlLCB :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨ctrlOrigin 0, .op (opcode := .arithmetic (.plain .div)) (types := [u32Ty, u32Ty])
            (ty := u32Ty) ⟨0⟩ () (.cons (.literal ⟨[4, 0, 0, 0]⟩) (.cons (.literal ⟨[2, 0, 0, 0]⟩) .nil))⟩],
          .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    legacyFirstUnsupported (language := s0Core) u8LCB = none ∧
    legacyFirstUnsupported (language := s0Core) u32LLVM = none ∧
    legacyFirstUnsupported (language := s0Core) u32LCB =
      some (.unsupportedWidth .u32 ctrlMain .signatureResult) ∧
    (legacyFirstUnsupportedRule (language := s0Core) u32LCB).map Subtype.val =
      some BackendPolicy.intWidthRule ∧
    legacyFirstUnsupported (language := s0Core) unreachCall = none ∧
    legacyFirstUnsupported (language := s0Core) reachCall =
      some (.unsupportedCall .reachableInternalCall (some ctrlHelper) ctrlMain (.instruction ⟨0⟩ 0)) ∧
    legacyFirstUnsupported (language := s0Core) reachForeign =
      some (.unsupportedCall .foreignCall (some ctrlExtern) ctrlMain (.instruction ⟨0⟩ 0)) ∧
    legacyFirstUnsupported (language := s0Core) divU32 =
      some (.unsupportedOperation (.arithmetic (.plain .div)) ctrlMain (.instruction ⟨0⟩ 0)) := by
  decide

-- Control 4: `LegacyAccountsFor` accepts identity, valid block renaming, and valid composition;
-- rejects swapped trap origins, lost shared-origin occurrences, false elimination reasons,
-- and F4 carry-over second-image false elimination reasons hidden by `composeEliminated`.
example :
    let orig1 := ctrlOrigin 1
    let orig2 := ctrlOrigin 2
    let birA : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩],
          .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩
      let b1 : Block _ _ _ := ⟨⟨1⟩, [], [], .trap ⟨0⟩, []⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .trap ⟨1⟩, []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2]⟩)], [],
        #[⟨.overflow, orig1⟩, ⟨.overflow, orig2⟩], [], []⟩
    let birSwappedTraps : At slice0 ctrlLCB .bir :=
      { birA with sites := #[⟨.overflow, orig2⟩, ⟨.overflow, orig1⟩] }
    let birDupCopy : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩,
           ⟨orig1, .addWithOverflow .u8 ⟨2⟩ ⟨3⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩],
          .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let birSingle : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩],
          .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let birEmpty : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let i0 := ctrlOcc ctrlMain 0 (.instruction 0)
    let i1 := ctrlOcc ctrlMain 0 (.instruction 1)
    let t1 := ctrlOcc ctrlMain 1 .trap
    let t2 := ctrlOcc ctrlMain 2 .trap
    let dropSecondWithoutElim : Account := { mapped := [(i0, [i0])], eliminated := [] }
    let badTrapElim : Account :=
      { mapped := [(i0, [i0]), (t2, [t2])], eliminated := [(t1, .deadValue)] }
    let copyAcc : Account := { mapped := [(i0, [i0]), (i1, [i0])], eliminated := [] }
    let secondBadImg : Account :=
      { mapped := [], eliminated := [(i0, .deadValue), (i1, .unreachableBlock)] }
    let secondGoodImg : Account :=
      { mapped := [], eliminated := [(i0, .deadValue), (i1, .deadValue)] }
    LegacyAccountsFor birA birA (Account.identityFor birA) ∧
    ¬ LegacyAccountsFor birA birSwappedTraps (Account.identityFor birA) ∧
    ¬ LegacyAccountsFor birDupCopy birSingle dropSecondWithoutElim ∧
    ¬ LegacyAccountsFor birA birA badTrapElim ∧
    LegacyAccountsFor birSingle birDupCopy copyAcc ∧
    ¬ LegacyAccountsFor birDupCopy birEmpty secondBadImg ∧
    LegacyAccountsFor birDupCopy birEmpty secondGoodImg ∧
    LegacyAccountsFor birSingle birEmpty (Account.compose copyAcc secondGoodImg) := by
  decide

-- Control 5: SSA formation (valid SSA, `.invalid` terminator in unreachable block,
-- same-block use-before-def in unreachable block, diamond merge non-dominance),
-- internal `u32` width check in a `u8`-returning function, storage refusal (`.load`),
-- and `LegacyAccountsFor` nonidentity block renaming + uncalled vs called helper elimination.
example :
    let orig1 := ctrlOrigin 1
    let goodSSA : LegacySSA s0Lang ctrlLCB :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[20]⟩) (.literal ⟨[22]⟩)⟩],
          .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩
      let b1 : Block _ _ _ := ⟨⟨1⟩, [], [], .trap .overflow orig1, []⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2]⟩)], [], [], []⟩
    let ssaInvalidDead : LegacySSA s0Lang ctrlLCB :=
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
      let dead : Block _ _ _ := ⟨⟨1⟩, [], [], .invalid, []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, dead]⟩)], [], [], []⟩
    let ssaDeadUseBeforeDef : LegacySSA s0Lang ctrlLCB :=
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
      let dead : Block _ _ _ :=
        ⟨⟨1⟩, [],
          [⟨orig1, .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨1⟩ () (.cons (.value ⟨0⟩) .nil)⟩,
           ⟨orig1, .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨0⟩ () (.cons (.literal ⟨[1]⟩) .nil)⟩],
          .ret (some ⟨u8Ty, .value ⟨1⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, dead]⟩)], [], [], []⟩
    let diamondNonDom : LegacyBIR s0Lang ctrlLCB :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[1]⟩)⟩],
          .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩
      let b1 : Block _ _ _ :=
        ⟨⟨1⟩, [],
          [⟨orig1, .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨2⟩ () (.cons (.literal ⟨[7]⟩) .nil)⟩],
          .jump ⟨⟨3⟩, []⟩, []⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .jump ⟨⟨3⟩, []⟩, []⟩
      let b3 : Block _ _ _ := ⟨⟨3⟩, [], [], .ret (some ⟨u8Ty, .value ⟨2⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2, b3]⟩)], [], #[], [], []⟩
    let bodyU32InU8 : LegacyBIR s0Lang ctrlLCB :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig1, .addWithOverflow .u32 ⟨0⟩ ⟨1⟩ (.literal ⟨[1, 0, 0, 0]⟩) (.literal ⟨[2, 0, 0, 0]⟩)⟩],
          .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let loadBIR : LegacyBIR s0Lang ctrlLCB :=
      let p0 : PlaceId := ⟨0⟩
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig1, .load (ty := u8Ty) ⟨0⟩ ⟨p0, []⟩⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [(p0, u8Ty)], ⟨⟨0⟩, #[b0]⟩)],
        [(ctrlMain, [(p0, Layout.scalar 1 1)])], #[], [], []⟩
    let birBlock0 : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let birBlock10 : At slice0 ctrlLCB .bir :=
      let b10 : Block _ _ _ :=
        ⟨⟨10⟩, [],
          [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨10⟩, #[b10]⟩)], [], #[], [], []⟩
    let renameAcc : Account :=
      { mapped := [(ctrlOcc ctrlMain 10 (.instruction 0), [ctrlOcc ctrlMain 0 (.instruction 0)])],
        eliminated := [] }
    let withUncalled : At slice0 ctrlLCB .bir :=
      let m0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
      let h0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩), (ctrlHelper, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[m0]⟩), (ctrlHelper, [], ⟨⟨0⟩, #[h0]⟩)], [], #[], [], []⟩
    let withCalled : At slice0 ctrlLCB .bir :=
      let m0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig1, .call ctrlHelper (some ⟨u8Ty, ⟨0⟩⟩) []⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      let h0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩), (ctrlHelper, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[m0]⟩), (ctrlHelper, [], ⟨⟨0⟩, #[h0]⟩)], [], #[], [], []⟩
    let mainOnly : At slice0 ctrlLCB .bir :=
      let m0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[m0]⟩)], [], #[], [], []⟩
    let dropUncalledAcc : Account :=
      { mapped := [], eliminated := [(ctrlOcc ctrlHelper 0 (.instruction 0), .unreachableFunction)] }
    let dropCalledAcc : Account :=
      { mapped := [],
        eliminated := [(ctrlOcc ctrlMain 0 (.instruction 0), .unreachableFunction),
          (ctrlOcc ctrlHelper 0 (.instruction 0), .unreachableFunction)] }
    goodSSA.RegisterFormation (language := s0Core) ∧
    ¬ ssaInvalidDead.RegisterFormation (language := s0Core) ∧
    ¬ ssaDeadUseBeforeDef.RegisterFormation (language := s0Core) ∧
    ¬ diamondNonDom.RegisterFormation (language := s0Core) ∧
    bodyU32InU8.RegisterFormation (language := s0Core) ∧
    legacyFirstUnsupported (language := s0Core) bodyU32InU8 =
      some (.unsupportedWidth .u32 ctrlMain (.instruction ⟨0⟩ 0)) ∧
    loadBIR.RegisterFormation (language := s0Core) ∧
    legacyFirstUnsupported (language := s0Core) loadBIR =
      some (.unsupportedStorage .load ctrlMain (.instruction ⟨0⟩ 0)) ∧
    LegacyAccountsFor birBlock0 birBlock10 renameAcc ∧
    LegacyAccountsFor withUncalled mainOnly dropUncalledAcc ∧
    ¬ LegacyAccountsFor withCalled mainOnly dropCalledAcc := by
  decide

-- Control 6 (F6b round 2):
-- - Trap preservation rejects kind changes (BIR and SSA), rendered-byte changes (altered project
--   file path with identical `TrapKind` and `Origin`), and disguising a `.trap` as a `.boundary`;
-- - Non-monotone optimizer passes are accepted: constant folding (`plain add 1 2 → read 3`),
--   branch folding keeping the now-dead trap block (`brA → brFolded`), dead-block elimination
--   (`brFolded → brDeleted`), and inlining keeping the callee for a later dead-code pass;
-- - Direct collapse of `brA → brFolded → brDeleted` fails `ComposedEliminationsJustified` while
--   sequential composition through `brFolded` is sound via `compose_through_intermediate`;
-- - `.deadValue` rejects eliminating a used pure instruction and accepts an unused pure one.
private def ctrlOtherPath : SourcePath :=
  ⟨SourceText.ofBytes [97, 46, 99, 111, 110], by decide⟩

private def ctrlOtherProj : Project :=
  Project.singleton ctrlOtherPath (SourceText.ofBytes [52, 50])

example :
    let orig1 := ctrlOrigin 1
    let orig2 := ctrlOrigin 2
    let mkBranch (proj : Project) (k : TrapKind)
        (term0 : LegacyBIRTerm (Sigma (LegacySSARead EarlyTy s0Lang.literal)) (LegacySSARead EarlyTy s0Lang.literal s0Lang.bool)) :
        At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩], term0, []⟩
      let b1 : Block _ _ _ := ⟨⟨1⟩, [], [], .trap ⟨0⟩, []⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨proj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)], [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2]⟩)], [],
        #[⟨k, orig1⟩], [], []⟩
    let brA := mkBranch ctrlProj .overflow (.branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩)
    let brKind := mkBranch ctrlProj .divisionByZero (.branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩)
    let brOtherPath := mkBranch ctrlOtherProj .overflow (.branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩)
    let brFolded := mkBranch ctrlProj .overflow (.jump ⟨⟨2⟩, []⟩)
    let brDeleted : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩],
          .jump ⟨⟨2⟩, []⟩, []⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)], [(ctrlMain, [], ⟨⟨0⟩, #[b0, b2]⟩)], [],
        #[⟨.overflow, orig1⟩], [], []⟩
    let brDisguisedTrap : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig1, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩],
          .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩
      let b1 : Block _ _ _ := ⟨⟨1⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), [orig1]⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)], [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2]⟩)], [],
        #[], [], []⟩
    let mkSSATrap (k : TrapKind) : At slice0 ctrlLCB .ssa :=
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .trap k orig1, []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)], [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], [], []⟩
    let ssaOverflow := mkSSATrap .overflow
    let ssaDivZero := mkSSATrap .divisionByZero
    let mkOp (useAdd : Bool) : At slice0 ctrlLCB .bir :=
      let inst : LegacySSAInst s0Lang :=
        if useAdd then
          .op (opcode := .arithmetic (.plain .add)) (types := [u8Ty, u8Ty]) (ty := u8Ty) ⟨0⟩ ()
            (.cons (.literal ⟨[1]⟩) (.cons (.literal ⟨[2]⟩) .nil))
        else
          .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨0⟩ () (.cons (.literal ⟨[3]⟩) .nil)
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [⟨orig1, inst⟩], .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)], [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let unusedRead : At slice0 ctrlLCB .bir :=
      let inst : LegacySSAInst s0Lang :=
        .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨0⟩ () (.cons (.literal ⟨[3]⟩) .nil)
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [⟨orig1, inst⟩], .ret (some ⟨u8Ty, .literal ⟨[3]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)], [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let emptyRet3 : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[3]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)], [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let calledProg : At slice0 ctrlLCB .bir :=
      let m0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig1, .call ctrlHelper (some ⟨u8Ty, ⟨0⟩⟩) []⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      let h0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig2, .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨0⟩ () (.cons (.literal ⟨[7]⟩) .nil)⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩), (ctrlHelper, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[m0]⟩), (ctrlHelper, [], ⟨⟨0⟩, #[h0]⟩)], [], #[], [], []⟩
    let inlinedKeepCallee : At slice0 ctrlLCB .bir :=
      let m0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig2, .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨0⟩ () (.cons (.literal ⟨[7]⟩) .nil)⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      let h0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig2, .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨0⟩ () (.cons (.literal ⟨[7]⟩) .nil)⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩), (ctrlHelper, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[m0]⟩), (ctrlHelper, [], ⟨⟨0⟩, #[h0]⟩)], [], #[], [], []⟩
    let inlinedMainOnly : At slice0 ctrlLCB .bir :=
      let m0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [⟨orig2, .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨0⟩ () (.cons (.literal ⟨[7]⟩) .nil)⟩],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[m0]⟩)], [], #[], [], []⟩
    let i0 := ctrlOcc ctrlMain 0 (.instruction 0)
    let t1 := ctrlOcc ctrlMain 1 .trap
    let b1Bound := ctrlOcc ctrlMain 1 (.boundary 0)
    let h0i0 := ctrlOcc ctrlHelper 0 (.instruction 0)
    let disguiseAcc : Account := { mapped := [(i0, [i0]), (b1Bound, [t1])], eliminated := [] }
    let dceTrapAcc : Account := { mapped := [(i0, [i0])], eliminated := [(t1, .unreachableBlock)] }
    let dropI0Acc : Account := { mapped := [], eliminated := [(i0, .deadValue)] }
    let inlineAcc : Account :=
      { mapped := [(i0, [i0, h0i0]), (h0i0, [h0i0])], eliminated := [] }
    let dceCalleeAcc : Account :=
      { mapped := [(i0, [i0])], eliminated := [(h0i0, .unreachableFunction)] }
    ¬ LegacyAccountsFor brA brKind (Account.identityFor brA) ∧
    ¬ LegacyAccountsFor brA brOtherPath (Account.identityFor brA) ∧
    ¬ LegacyAccountsFor ssaOverflow ssaDivZero (Account.identityFor ssaOverflow) ∧
    ¬ LegacyAccountsFor brA brDisguisedTrap disguiseAcc ∧
    LegacyAccountsFor (mkOp true) (mkOp false) (Account.identityFor (mkOp true)) ∧
    LegacyAccountsFor brA brFolded (Account.identityFor brA) ∧
    brFolded.RegisterFormation (language := s0Core) ∧
    LegacyAccountsFor brFolded brDeleted dceTrapAcc ∧
    ¬ ComposedEliminationsJustified brA (Account.identityFor brA) dceTrapAcc ∧
    ¬ LegacyAccountsFor brA brDeleted (Account.compose (Account.identityFor brA) dceTrapAcc) ∧
    LegacyAccountsFor calledProg inlinedKeepCallee inlineAcc ∧
    LegacyAccountsFor inlinedKeepCallee inlinedMainOnly dceCalleeAcc ∧
    ¬ LegacyAccountsFor (mkOp false) emptyRet3 dropI0Acc ∧
    LegacyAccountsFor unusedRead emptyRet3 dropI0Acc ∧
    ¬ EliminationJustified brFolded dceTrapAcc i0 .deadValue := by
  decide

-- Control 7 (F6b round 3): account-relative well-founded `.deadValue`:
-- - Dead-value chain `x = read 1; y = read x; ret 0` → `ret 0` accepted in one pass and via
--   two-pass composition (`ComposedEliminationsJustified`);
-- - Pure definition used only in an unreachable block (instruction and/or terminator) removed
--   together with that block in one pass is accepted;
-- - Value used by a surviving occurrence (reachable or unreachable block) marked `.deadValue`
--   is rejected, and a self-justifying cycle `x = read y; y = read x` marked `.deadValue` is
--   rejected by well-foundedness.
example :
    let orig1 := ctrlOrigin 1
    let orig2 := ctrlOrigin 2
    let rdLit (r : Nat) (v : UInt8) : LegacySSAInst s0Lang :=
      .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨r⟩ () (.cons (.literal ⟨[v]⟩) .nil)
    let rdVal (dst src : Nat) : LegacySSAInst s0Lang :=
      .op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) ⟨dst⟩ () (.cons (.value ⟨src⟩) .nil)
    let chainA : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig1, rdLit 0 1⟩, ⟨orig2, rdVal 1 0⟩],
          .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let chainMid : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig1, rdLit 0 1⟩], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let ret0 : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let unreachInstUse : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig1, rdLit 0 1⟩], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      let b1 : Block _ _ _ :=
        ⟨⟨1⟩, [], [⟨orig2, rdVal 1 0⟩], .ret (some ⟨u8Ty, .value ⟨1⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1]⟩)], [], #[], [], []⟩
    let unreachTermUse : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig1, rdLit 0 1⟩], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      let b1 : Block _ _ _ := ⟨⟨1⟩, [], [], .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1]⟩)], [], #[], [], []⟩
    let unreachKeepB1 : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      let b1 : Block _ _ _ :=
        ⟨⟨1⟩, [], [⟨orig2, rdVal 1 0⟩], .ret (some ⟨u8Ty, .value ⟨1⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1]⟩)], [], #[], [], []⟩
    let chainKeepY : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig2, rdVal 1 0⟩], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let cycleProg : At slice0 ctrlLCB .bir :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [], [⟨orig1, rdVal 0 1⟩, ⟨orig2, rdVal 1 0⟩],
          .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let i0 := ctrlOcc ctrlMain 0 (.instruction 0)
    let i1 := ctrlOcc ctrlMain 0 (.instruction 1)
    let b1i0 := ctrlOcc ctrlMain 1 (.instruction 0)
    let dropBothChain : Account :=
      { mapped := [], eliminated := [(i0, .deadValue), (i1, .deadValue)] }
    let dropYFirst : Account :=
      { mapped := [(i0, [i0])], eliminated := [(i1, .deadValue)] }
    let dropXSecond : Account :=
      { mapped := [], eliminated := [(i0, .deadValue)] }
    let dropUnreachInst : Account :=
      { mapped := [], eliminated := [(i0, .deadValue), (b1i0, .unreachableBlock)] }
    let dropXKeepB1 : Account :=
      { mapped := [(b1i0, [b1i0])], eliminated := [(i0, .deadValue)] }
    let dropXKeepY : Account :=
      { mapped := [(i0, [i1])], eliminated := [(i0, .deadValue)] }
    LegacyAccountsFor chainA ret0 dropBothChain ∧
    LegacyAccountsFor chainA chainMid dropYFirst ∧
    LegacyAccountsFor chainMid ret0 dropXSecond ∧
    ComposedEliminationsJustified chainA dropYFirst dropXSecond ∧
    LegacyAccountsFor chainA ret0 (Account.compose dropYFirst dropXSecond) ∧
    LegacyAccountsFor unreachInstUse ret0 dropUnreachInst ∧
    LegacyAccountsFor unreachTermUse ret0 dropXSecond ∧
    ¬ LegacyAccountsFor chainA chainKeepY dropXKeepY ∧
    ¬ LegacyAccountsFor unreachInstUse unreachKeepB1 dropXKeepB1 ∧
    ¬ LegacyAccountsFor cycleProg ret0 dropBothChain := by
  decide

end Controls

end Concrete.Interfaces

-- Realize equation lemmas here so importers share the definer’s realization.
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.AtLang.originOf.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyBIRTerm.regReads.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyBIRTerm.successors.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.DefPoint.strictlyBefore.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.DefSite.DominatesUse.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryBlock.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.formationFacts.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryRead.formationOperand.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryRead.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryTerm.formationOperands.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryTerm.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Reachable.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyRegTerminator.ofBIR.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyRegTerminator.ofSSA.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyRegTerminator.reads.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.expandGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.functionDefTable.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.isIntType.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.opcodeSignatureOk.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.placeValid.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.reachGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.typeValid.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyRegisterIR.normalize.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.addressOperands.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.addressOperands._sparseCasesOn_1.else_eq

/-! Equation owners for the final SSA and BIR API. -/
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.normalize.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.normalize.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.ofSSA.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.ofSSA.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.ofBIR.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.ofBIR.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.successors.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.successors.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.reads.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.reads.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.regUses.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.ssaReads.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.ssaReads.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.defs.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.reads.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.reads.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.regUses.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.regUses.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.regUses.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.registerFunctionDefTable.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.placesDisjoint.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSARead.formationOperand.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSARead.formationOperand.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSADest.formationOperands.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSADest.formationOperands.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.formationFacts.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.formationFacts.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.checks.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.checks.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.ssaOpLocalOk.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.ssaOpLocalOk.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.FunctionRegisterFormed.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.NormalizedRegProgram.Formed.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterFormation.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.collapseStorageForms.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.collapseStorageForms.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSADest.isRegister.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSADest.isRegister.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.destinations.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.destinations.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIRTerm.successors.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIRTerm.successors.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.reachableBlocks.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.reachableFunctions.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.featureCandidates.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.firstUnsupported.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.CollapseStorageReady.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.ssaInstPure.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.ssaInstPure.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.ssaInstUseIds.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.occurrences.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.occurrences.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.AccountsFor.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.normalizeSSAGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.pathsOverlap.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.FunctionRegisterFormed._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.ssaReadLiteralOk.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.reachableFunctions.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.blockUnreachable.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.occurrencePure.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.occurrenceUsers.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.occurrenceTermUserBlocks.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.originOf.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegisterIR.trapIdentityOf.eq_1
