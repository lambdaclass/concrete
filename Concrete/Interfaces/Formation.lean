import Concrete.Interfaces.Carriers

/-!
# Register formation, backend feature policy scanning, and intra-IR occurrence accounting

Pinned interface module providing:
- `Account.mkChecked`: runtime checked constructor for `Account`;
- `RegisterFormation`: decidable well-formedness contract for `SSA` and `BIR` register CFGs
  (opcode/signature validity, literal decoding, place/layout validity, function/block inventory,
  call/return signatures, edge arguments, unique typed register definitions including distinct
  `dst`/`flag` on `addWithOverflow`, dominance of every use including terminators, and local
  structure in unreachable blocks). Its `{language : CoreLanguage}` implicit follows the
  `Contracts.lean`/`Pipeline.lean` convention (`SSA.WF`, `BIR.WF`) and is instantiated by F7 as
  `sliceLanguage s` when `lang = sliceLoweringLanguage s`;
- `firstUnsupported`: deterministic stored-order backend feature scanner over `BIR` tied
  directly to `ConcreteSpec.Core.BackendPolicy.supportsFeature` and projecting to
  `RegisteredRule` (likewise instantiated by F7 with `language := sliceLanguage s`);
- `AccountsFor`: intra-IR occurrence-accounting contract across all four `IRPoint`s with
  full observable trap identity preservation (kind, operation ID, stable key, span, and
  rendered diagnostic bytes), account-relative well-founded pure/non-trapping `.deadValue`
  justification (handling dead-value chains and dead uses in removed unreachable blocks while
  rejecting self-justifying cycles), identity law, unconditional intermediate-occurrence
  composition soundness, and direct composition under `ComposedEliminationsJustified`. The
  accounting contract is indexed by the Core language, which supplies the recognizer behind
  the SSA-only `.zeroSizedRepresentation` reason;
- `ZSTValid`/`checkZST`: the zero-sized representation certificate for SSA, with its executable
  component checker (`ZSTComponentValid`, `checkZSTComponent`) replaying root and token
  typestates through every claimed block.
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

/-- Decidable opcode and operand/result signature check for `SSAInst.op`.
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

def MemoryRead.formationOperand {Ty : Type} {ty : Ty} : MemoryRead Ty (Literal Ty) ty → OperandFact Ty
  | .literal lit => .literal ty lit.encoding
  | .copy place | .move place => .place place.logical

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

abbrev SSA.RegisterFormation {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ssa : SSA lang profile) : Prop :=
  Concrete.Interfaces.RegisterFormation (language := language) (.ssa ssa)

abbrev BIR.RegisterFormation {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : BIR lang profile) : Prop :=
  Concrete.Interfaces.RegisterFormation (language := language) (.bir bir)
/-! ## `firstUnsupported`: deterministic backend feature policy scanner over `BIR` -/

private def typeWidthCause {profile : Profile} (language : CoreLanguage) (fn : FnId)
    (pos : FeaturePosition) (ty : language.operands.Ty) : List (FeatureCause profile) :=
  match language.scalarType ty with
  | some (.int intTy) => [.unsupportedWidth intTy fn pos]
  | _ => []

/-- Blocks of a `BIRGraph` reachable from `graph.entry`. -/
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

/-! ### Filtering bodies introduces no unsupported backend feature

An intra-IR pass that only filters block bodies and local declarations (the zero-sized
erasure) keeps every signature, block parameter and terminator, keeps each surviving operation
unchanged and only removes call edges. So each unsupported feature the scanner finds in the
filtered program is found in the original, at the same non-instruction position or at the
position of the same surviving operation (`featureCandidates_filterBodies`). -/

/-- Keep the operations of each block body that `keep` accepts for the function, and the locals
`locals` keeps, leaving block ids, parameters, terminators and origins in place. -/
def filterBodies {Locals Param Op Term : Type} (locals : FnId → Locals → Locals)
    (keep : FnId → Op → Bool) (row : FnId × Locals × CFG Param Op Term) :
    FnId × Locals × CFG Param Op Term :=
  (row.1, locals row.1 row.2.1,
    ⟨row.2.2.entry, row.2.2.blocks.map fun block => { block with body := block.body.filter (keep row.1) }⟩)

/-- The features of a width cause, wherever it is. -/
private def typeWidthFeatures (language : CoreLanguage) (ty : language.operands.Ty) :
    List BackendPolicy.Feature :=
  match language.scalarType ty with
  | some (.int intTy) => [.intWidth intTy]
  | _ => []

/-- The feature of each cause form. Stated here by `rfl`, so that no equation lemma of
`FeatureCause.feature` or `BackendPolicy.supportsFeature` is generated outside its owner. -/
private theorem feature_width {profile : Profile} (ty : IntTy) (fn : FnId) (pos : FeaturePosition) :
    (FeatureCause.unsupportedWidth (_profile := profile) ty fn pos).feature = .intWidth ty := rfl

private theorem feature_operation {profile : Profile} (op : BackendPolicy.Operation) (fn : FnId)
    (pos : FeaturePosition) :
    (FeatureCause.unsupportedOperation (_profile := profile) op fn pos).feature = .operation op := rfl

private theorem feature_storage {profile : Profile} (form : BackendPolicy.StorageForm) (fn : FnId)
    (pos : FeaturePosition) :
    (FeatureCause.unsupportedStorage (_profile := profile) form fn pos).feature = .storage form := rfl

private theorem feature_call {profile : Profile} (form : BackendPolicy.CallForm)
    (callee : Option FnId) (fn : FnId) (pos : FeaturePosition) :
    (FeatureCause.unsupportedCall (_profile := profile) form callee fn pos).feature = .call form := rfl

private theorem supportsFeature_call (policy : BackendPolicy.Profile) (form : BackendPolicy.CallForm) :
    BackendPolicy.supportsFeature policy (.call form) = BackendPolicy.supportsCall policy form := rfl

private theorem typeWidthCause_features {profile : Profile} (language : CoreLanguage) (fn : FnId)
    (pos : FeaturePosition) (ty : language.operands.Ty) :
    (typeWidthCause (profile := profile) language fn pos ty).map FeatureCause.feature =
      typeWidthFeatures language ty := by
  unfold typeWidthCause typeWidthFeatures
  split <;> rfl

private theorem typeWidthCause_at {profile : Profile} {language : CoreLanguage} {fn : FnId}
    {pos : FeaturePosition} {ty : language.operands.Ty} {cause : FeatureCause profile}
    (member : cause ∈ typeWidthCause language fn pos ty) : cause.fn = fn ∧ cause.position = pos := by
  unfold typeWidthCause at member
  split at member
  · cases List.mem_singleton.mp member
    exact ⟨rfl, rfl⟩
  · cases member

private theorem flatMap_typeWidthCause_at {profile : Profile} {language : CoreLanguage}
    {α : Type} {fn : FnId} {pos : FeaturePosition} {ty : α → language.operands.Ty} {items : List α}
    {cause : FeatureCause profile}
    (member : cause ∈ items.flatMap fun item => typeWidthCause language fn pos (ty item)) :
    cause.fn = fn ∧ cause.position = pos := by
  obtain ⟨_, _, inner⟩ := List.mem_flatMap.mp member
  exact typeWidthCause_at inner

private theorem termFeatureCandidates_at {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {fn : FnId}
    {pos : FeaturePosition}
    {ending : BIRTerm (Sigma (SSARead language.operands.Ty lang.literal))
      (SSARead language.operands.Ty lang.literal lang.bool)} {cause : FeatureCause profile}
    (member : cause ∈ termFeatureCandidates (language := language) fn pos ending) :
    cause.fn = fn ∧ cause.position = pos := by
  unfold termFeatureCandidates at member
  split at member <;>
    first | exact flatMap_typeWidthCause_at member | exact typeWidthCause_at member | cases member

/-- Every cause of `causes` is at function `fn` and position `pos`. -/
private def AllAt {profile : Profile} (fn : FnId) (pos : FeaturePosition)
    (causes : List (FeatureCause profile)) : Prop :=
  ∀ cause ∈ causes, cause.fn = fn ∧ cause.position = pos

private theorem allAt_nil {profile : Profile} {fn : FnId} {pos : FeaturePosition} :
    AllAt (profile := profile) fn pos [] := fun _ member => nomatch member

private theorem allAt_cons {profile : Profile} {fn : FnId} {pos : FeaturePosition}
    {cause : FeatureCause profile} {causes : List (FeatureCause profile)}
    (head : cause.fn = fn ∧ cause.position = pos) (tail : AllAt fn pos causes) :
    AllAt fn pos (cause :: causes) := by
  intro other member
  rcases List.mem_cons.mp member with rfl | rest
  · exact head
  · exact tail other rest

private theorem allAt_append {profile : Profile} {fn : FnId} {pos : FeaturePosition}
    {left right : List (FeatureCause profile)} (onLeft : AllAt fn pos left)
    (onRight : AllAt fn pos right) : AllAt fn pos (left ++ right) := by
  intro cause member
  rcases List.mem_append.mp member with inLeft | inRight
  · exact onLeft cause inLeft
  · exact onRight cause inRight

private theorem allAt_typeWidthCause {profile : Profile} {language : CoreLanguage} {fn : FnId}
    {pos : FeaturePosition} {ty : language.operands.Ty} :
    AllAt (profile := profile) fn pos (typeWidthCause language fn pos ty) :=
  fun _ member => typeWidthCause_at member

private theorem allAt_flatMap {profile : Profile} {α : Type} {fn : FnId} {pos : FeaturePosition}
    {items : List α} {causes : α → List (FeatureCause profile)}
    (each : ∀ item, AllAt fn pos (causes item)) : AllAt fn pos (items.flatMap causes) := by
  intro cause member
  obtain ⟨item, _, inner⟩ := List.mem_flatMap.mp member
  exact each item cause inner

private theorem allAt_storage {profile : Profile} {fn : FnId} {pos : FeaturePosition}
    {forms : List BackendPolicy.StorageForm} :
    AllAt (profile := profile) fn pos (forms.map fun form => .unsupportedStorage form fn pos) := by
  intro cause member
  obtain ⟨_, _, rfl⟩ := List.mem_map.mp member
  exact ⟨rfl, rfl⟩

private theorem instFeatureCandidates_at {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {bir : BIR lang profile}
    {fn : FnId} {reach : Bool} {pos : FeaturePosition} {op : SSAOp lang}
    {cause : FeatureCause profile}
    (member : cause ∈ instFeatureCandidates (language := language) bir fn reach pos op) :
    cause.fn = fn ∧ cause.position = pos := by
  have all : AllAt fn pos (instFeatureCandidates (language := language) bir fn reach pos op) := by
    unfold instFeatureCandidates
    refine allAt_append allAt_storage ?_
    split
    all_goals
      repeat' first
        | exact ⟨rfl, rfl⟩
        | exact allAt_nil
        | exact allAt_typeWidthCause
        | exact allAt_storage
        | (intro; exact allAt_typeWidthCause)
        | apply allAt_append
        | apply allAt_cons
        | apply allAt_flatMap
        | split
  exact all cause member

/-- A cause whose features list agrees with another's has a counterpart there. -/
private theorem exists_feature_of_map_eq {profile : Profile} {causes others : List (FeatureCause profile)}
    (same : causes.map FeatureCause.feature = others.map FeatureCause.feature)
    {cause : FeatureCause profile} (member : cause ∈ causes) :
    ∃ other ∈ others, other.feature = cause.feature := by
  have mapped : cause.feature ∈ others.map FeatureCause.feature :=
    same ▸ List.mem_map_of_mem member
  obtain ⟨other, otherMember, feature⟩ := List.mem_map.mp mapped
  exact ⟨other, otherMember, feature⟩

/-- The scanner's candidates of an operation other than a call do not depend on the program,
the function, reachability or the position, up to the features they name. -/
private theorem instFeatureCandidates_features {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (bir other : BIR lang profile)
    (fn fn' : FnId) (reach reach' : Bool) (pos pos' : FeaturePosition) (op : SSAOp lang)
    (notCall : ∀ origin callee dst args checks, op ≠ .located origin (.call callee dst args checks)) :
    (instFeatureCandidates (language := language) bir fn reach pos op).map FeatureCause.feature =
      (instFeatureCandidates (language := language) other fn' reach' pos' op).map
        FeatureCause.feature := by
  cases op with
  | synthetic origin inst =>
    cases inst <;>
      simp only [instFeatureCandidates, List.map_append, List.map_map, Function.comp_def,
        feature_storage, typeWidthCause_features, List.map_nil]
  | located origin inst =>
    cases inst with
    | call callee dst args checks => exact (notCall origin callee dst args checks rfl).elim
    | _ =>
      simp only [instFeatureCandidates, List.map_append, List.map_map, Function.comp_def,
        feature_width, feature_operation, feature_storage, List.map_flatMap, typeWidthCause_features, List.map_cons, List.map_nil,
        apply_ite (List.map FeatureCause.feature)]

/-- An unsupported candidate of an operation in a program whose reachability and function table
are those of `bir`, or reach less, is a candidate of the operation in `bir` with the same
feature. -/
private theorem instFeatureCandidates_relocate {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {bir out : BIR lang profile}
    {fn : FnId} {reach reach' : Bool} {pos pos' : FeaturePosition} {op : SSAOp lang}
    {cause : FeatureCause profile}
    (member : cause ∈ instFeatureCandidates (language := language) out fn reach' pos' op)
    (unsupported : BackendPolicy.supportsFeature profile.policyProfile cause.feature = false)
    (reaches : reach' = true → reach = true)
    (lookup : ∀ callee, (AList.lookup out.functions callee).isSome =
      (AList.lookup bir.functions callee).isSome) :
    ∃ source ∈ instFeatureCandidates (language := language) bir fn reach pos op,
      source.feature = cause.feature := by
  by_cases call : ∃ origin callee dst args checks, op = .located origin (.call callee dst args checks)
  · obtain ⟨origin, callee, dst, args, checks, rfl⟩ := call
    unfold instFeatureCandidates at member ⊢
    rcases List.mem_append.mp member with storage | rest
    · obtain ⟨form, formMember, rfl⟩ := List.mem_map.mp storage
      exact ⟨_, List.mem_append_left _ (List.mem_map_of_mem formMember), rfl⟩
    · dsimp only at rest ⊢
      rcases List.mem_cons.mp rest with rfl | widths
      · have reachable : reach' = true := by
          cases reach' with
          | true => rfl
          | false =>
            have supported : BackendPolicy.supportsCall profile.policyProfile .unreachableCall = true := by
              obtain ⟨backend, _⟩ := profile.policyProfile
              cases backend <;> rfl
            simp only [Bool.not_false, ↓reduceIte, feature_call, supportsFeature_call, supported,
              Bool.true_eq_false] at unsupported
        refine ⟨_, List.mem_append_right _ List.mem_cons_self, ?_⟩
        simp only [reachable, reaches reachable, lookup callee, Bool.not_true, Bool.false_eq_true,
          ↓reduceIte, feature_call]
      · obtain ⟨other, otherMember, feature⟩ := exists_feature_of_map_eq
          (others := (dst.toList.flatMap fun d => typeWidthCause language fn pos d.1) ++
            args.flatMap fun a => typeWidthCause language fn pos a.1)
          (by simp only [List.map_append, List.map_flatMap, typeWidthCause_features]) widths
        exact ⟨other, List.mem_append_right _ (List.mem_cons_of_mem _ otherMember), feature⟩
  · have notCall : ∀ origin callee dst args checks,
        op ≠ .located origin (.call callee dst args checks) :=
      fun origin callee dst args checks equal => call ⟨origin, callee, dst, args, checks, equal⟩
    exact exists_feature_of_map_eq
      (instFeatureCandidates_features out bir fn fn reach' reach pos' pos op notCall) member

private theorem graphPath_mono_edges {α : Type} {nodes : List α} {edges edges' : List (α × α)}
    {avoid : Option α} {a b : α} (sub : ∀ edge ∈ edges, edge ∈ edges')
    (path : GraphPath nodes edges avoid a b) : GraphPath nodes edges' avoid a b := by
  induction path with
  | refl member avoided => exact .refl member avoided
  | snoc _ edge member avoided ih => exact .snoc ih (sub _ edge) member avoided

private theorem reachableBlocks_filter {Ty : Type} {lang : LoweringLanguage Ty}
    (keep : SSAOp lang → Bool) (graph : BIRGraph lang) :
    BIR.reachableBlocks (⟨graph.entry, graph.blocks.map fun block =>
      { block with body := block.body.filter keep }⟩ : BIRGraph lang) =
      BIR.reachableBlocks graph := by
  simp only [BIR.reachableBlocks, Array.toList_map, List.map_map, List.flatMap_map,
    Function.comp_def]

private theorem lookup_filterBodies {Locals Param Op Term : Type}
    (locals : FnId → Locals → Locals) (keep : FnId → Op → Bool)
    (rows : AList FnId (Locals × CFG Param Op Term)) (callee : FnId) :
    (AList.lookup (List.map (filterBodies locals keep) rows) callee).isSome =
      (AList.lookup rows callee).isSome := by
  induction rows with
  | nil => rfl
  | cons row rest ih =>
    obtain ⟨fn, decls, graph⟩ := row
    simp only [List.map_cons, filterBodies, AList.lookup]
    split <;> simp_all

private theorem reachableFunctions_filterBodies {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {bir out : BIR lang profile} (locals : FnId → LocalTypes Ty → LocalTypes Ty)
    (keep : FnId → SSAOp lang → Bool)
    (functions : out.functions = List.map (filterBodies locals keep) bir.functions)
    (entry : out.entry = bir.entry) {fn : FnId}
    (member : fn ∈ out.reachableFunctions) : fn ∈ bir.reachableFunctions := by
  unfold BIR.reachableFunctions at member ⊢
  rw [mem_reachGraph_iff] at member ⊢
  rw [entry] at member
  have names : List.map Prod.fst out.functions = List.map Prod.fst bir.functions := by
    rw [functions, List.map_map]
    rfl
  rw [names] at member
  refine graphPath_mono_edges ?_ member
  intro edge edgeMember
  rw [functions] at edgeMember
  simp only [List.flatMap_map, List.mem_flatMap] at edgeMember ⊢
  obtain ⟨⟨source, decls, graph⟩, rowMember, blockEdge⟩ := edgeMember
  refine ⟨(source, decls, graph), rowMember, ?_⟩
  simp only [filterBodies, reachableBlocks_filter, Array.toList_map, List.mem_map] at blockEdge ⊢
  obtain ⟨_, ⟨block, blockMember, rfl⟩, callEdge⟩ := blockEdge
  refine ⟨block, blockMember, ?_⟩
  dsimp only at callEdge
  split at callEdge
  · rename_i reachable
    rw [ite_eq_left reachable]
    obtain ⟨op, opMember, found⟩ := List.mem_filterMap.mp callEdge
    exact List.mem_filterMap.mpr ⟨op, (List.mem_filter.mp opMember).1, found⟩
  · cases callEdge

/-- **Filtering bodies introduces no unsupported feature.** Let `out` be `bir` with its block
bodies and local declarations filtered (signatures unchanged, kept locals among the original
ones). Each candidate the backend scanner finds in `out` that the profile does not support is
either a candidate of `bir` at the same position, which is not an instruction, or has the
feature of a candidate of `bir` at the position of an operation the filter keeps. -/
theorem featureCandidates_filterBodies {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {bir out : BIR lang profile}
    (locals : FnId → LocalTypes language.operands.Ty → LocalTypes language.operands.Ty)
    (keep : FnId → SSAOp lang → Bool)
    (kept : ∀ fn decls, ∀ decl ∈ locals fn decls, decl ∈ decls)
    (functions : out.functions = List.map (filterBodies locals keep) bir.functions)
    (entry : out.entry = bir.entry) (signatures : out.signatures = bir.signatures)
    {cause : FeatureCause profile}
    (member : cause ∈ out.featureCandidates (language := language))
    (unsupported : BackendPolicy.supportsFeature profile.policyProfile cause.feature = false) :
    (cause ∈ bir.featureCandidates (language := language) ∧
        ∀ block index, cause.position ≠ .instruction block index) ∨
      ∃ row ∈ bir.functions, row.1 = cause.fn ∧ ∃ block ∈ row.2.2.blocks.toList, ∃ index op,
        block.body[index]? = some op ∧ keep row.1 op = true ∧
        ∃ source ∈ bir.featureCandidates (language := language), source.fn = row.1 ∧
          source.position = .instruction block.id index ∧ source.feature = cause.feature := by
  unfold BIR.featureCandidates at member
  rw [functions] at member
  obtain ⟨_, mapped, inRow⟩ := List.mem_flatMap.mp member
  obtain ⟨⟨fn, decls, graph⟩, rowMember, rfl⟩ := List.mem_map.mp mapped
  simp only [filterBodies, signatures, reachableBlocks_filter, Array.toList_map] at inRow
  have notInstruction : ∀ {other : FeaturePosition}, cause.position = other →
      (∀ block index, other ≠ .instruction block index) →
      ∀ block index, cause.position ≠ .instruction block index :=
    fun same distinct block index equal => distinct block index (same ▸ equal)
  rcases List.mem_append.mp inRow with sigOrLocal | blocks
  · left
    rcases List.mem_append.mp sigOrLocal with sig | localDecl
    · refine ⟨?_, ?_⟩
      · unfold BIR.featureCandidates
        exact List.mem_flatMap.mpr ⟨_, rowMember, List.mem_append_left _ (List.mem_append_left _ sig)⟩
      split at sig
      · cases sig
      · rcases List.mem_append.mp sig with param | result
        · obtain ⟨_, _, inner⟩ := List.mem_flatMap.mp param
          exact notInstruction (typeWidthCause_at inner).2 fun _ _ => nofun
        · obtain ⟨_, _, inner⟩ := List.mem_flatMap.mp result
          exact notInstruction (typeWidthCause_at inner).2 fun _ _ => nofun
    · obtain ⟨decl, declMember, inner⟩ := List.mem_flatMap.mp localDecl
      refine ⟨?_, ?_⟩
      · unfold BIR.featureCandidates
        exact List.mem_flatMap.mpr ⟨_, rowMember, List.mem_append_left _ (List.mem_append_right _
          (List.mem_flatMap.mpr ⟨decl, kept _ _ _ declMember, inner⟩))⟩
      exact notInstruction (typeWidthCause_at inner).2 fun _ _ => nofun
  · obtain ⟨_, filtered, inBlock⟩ := List.mem_flatMap.mp blocks
    obtain ⟨block, blockMember, rfl⟩ := List.mem_map.mp filtered
    dsimp only at inBlock
    rcases List.mem_append.mp inBlock with paramOrBody | term
    · rcases List.mem_append.mp paramOrBody with param | body
      · left
        refine ⟨?_, ?_⟩
        · unfold BIR.featureCandidates
          exact List.mem_flatMap.mpr ⟨_, rowMember, List.mem_append_right _ (List.mem_flatMap.mpr
            ⟨block, blockMember, List.mem_append_left _ (List.mem_append_left _ param)⟩)⟩
        obtain ⟨_, _, inner⟩ := List.mem_flatMap.mp param
        exact notInstruction (typeWidthCause_at inner).2 fun _ _ => nofun
      · right
        obtain ⟨⟨op, filteredIndex⟩, zipMember, inOp⟩ := List.mem_flatMap.mp body
        have opFiltered := List.mem_of_getElem? (List.mk_mem_zipIdx_iff_getElem?.mp zipMember)
        obtain ⟨opMember, keeps⟩ := List.mem_filter.mp opFiltered
        obtain ⟨index, found⟩ := List.mem_iff_getElem?.mp opMember
        have reaches : (out.reachableFunctions.contains fn &&
              (BIR.reachableBlocks graph).contains block.id) = true →
            (bir.reachableFunctions.contains fn &&
              (BIR.reachableBlocks graph).contains block.id) = true := by
          simp only [Bool.and_eq_true, List.contains_iff_mem]
          exact fun ⟨reachable, inGraph⟩ =>
            ⟨reachableFunctions_filterBodies locals keep functions entry reachable, inGraph⟩
        have lookup : ∀ callee, (AList.lookup out.functions callee).isSome =
            (AList.lookup bir.functions callee).isSome := fun callee => by
          rw [functions]
          exact lookup_filterBodies locals keep bir.functions callee
        obtain ⟨source, sourceMember, feature⟩ :=
          instFeatureCandidates_relocate (pos := .instruction block.id index) inOp unsupported
            reaches lookup
        have at_ := instFeatureCandidates_at sourceMember
        refine ⟨(fn, decls, graph), rowMember, (instFeatureCandidates_at inOp).1.symm, block,
          blockMember, index, op, found, keeps, source, ?_, at_.1, at_.2, feature⟩
        unfold BIR.featureCandidates
        exact List.mem_flatMap.mpr ⟨_, rowMember, List.mem_append_right _ (List.mem_flatMap.mpr
          ⟨block, blockMember, List.mem_append_left _ (List.mem_append_right _
            (List.mem_flatMap.mpr ⟨(op, index), List.mk_mem_zipIdx_iff_getElem?.mpr found,
              sourceMember⟩))⟩)⟩
    · left
      refine ⟨?_, ?_⟩
      · unfold BIR.featureCandidates
        exact List.mem_flatMap.mpr ⟨_, rowMember, List.mem_append_right _ (List.mem_flatMap.mpr
          ⟨block, blockMember, List.mem_append_right _ term⟩)⟩
      exact notInstruction (termFeatureCandidates_at term).2 fun _ _ => nofun

/-! ## `AccountsFor`: intra-IR occurrence accounting with identity and composition laws -/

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
    (t : Terminator (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    List BlockId :=
  (Terminator.successors t).map CFGEdge.target

private def birSuccs {Ty : Type} {lang : LoweringLanguage Ty}
    (t : BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    List BlockId :=
  (BIRTerm.successors t).map CFGEdge.target

private def mirCallee {Ty : Type} {lang : LoweringLanguage Ty} : MIRInst lang → Option FnId
  | .call callee .. => some callee
  | _ => none

private def memCallee {Ty : Type} {lang : LoweringLanguage Ty} : MemoryInst lang → Option FnId
  | .call callee .. => some callee
  | _ => none

private def ssaCallee {Ty : Type} {lang : LoweringLanguage Ty} : SSAOp lang → Option FnId
  | .located _ (.call callee ..) => some callee
  | _ => none

/-- Entry-reachable functions at any IR point (following only calls inside reachable blocks). -/
def AtLang.reachableFunctions {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → List FnId
  | .mir, mir => progReachableFunctions mirSuccs (mirCallee ∘ LocatedOp.instruction) mir.entry mir.functions
  | .memory, mem => progReachableFunctions memSuccs (memCallee ∘ LocatedOp.instruction) mem.entry mem.functions
  | .ssa, ssa => progReachableFunctions ssaSuccs (ssaCallee) ssa.entry ssa.functions
  | .bir, bir => progReachableFunctions birSuccs (ssaCallee) bir.entry bir.functions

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

/-- A located computation can justify dead-value elimination only when it writes
virtual registers and has no residual trap. Synthetic operations have no such justification. -/
def ssaInstPure {Ty : Type} {lang : LoweringLanguage Ty} : SSAOp lang → Bool
  | .located _ (.op (opcode := opcode) (.reg _) _ _ checks addresses) =>
    addresses.isEmpty && checks.all (·.disposition != .residual) && Operator.isPure opcode
  | .located _ (.addWithOverflow _ (.reg _) (.reg _) ..) => true
  | _ => false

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
  | .ssa, ssa, occ => cfgOccurrencePure ssaInstPure ssa.functions occ
  | .bir, bir, occ => cfgOccurrencePure ssaInstPure bir.functions occ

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

private def ssaOpDefIds {Ty : Type} {lang : LoweringLanguage Ty} (inst : SSAOp lang) : List Nat :=
  inst.defs.map Prod.fst

private def ssaOpUseIds {Ty : Type} {lang : LoweringLanguage Ty} (inst : SSAOp lang) : List Nat :=
  inst.regUses.map Prod.fst

private def ssaTermUseIds {Ty : Type} {lang : LoweringLanguage Ty}
    (term : Terminator (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    List Nat :=
  ((RegTerminator.ofSSA term).reads).filterMap fun
    | ⟨_, .value v⟩ => some v.id
    | ⟨_, .literal _⟩ => none

private def birTermUseIds {Ty : Type} {lang : LoweringLanguage Ty}
    (term : BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    List Nat :=
  (RegTerminator.ofBIR 0 term).reads.filterMap fun
    | ⟨_, .value v⟩ => some v.id
    | ⟨_, .literal _⟩ => none

private def cfgOccurrenceUnused {Ty P I T Id : Type} [DecidableEq Id]
    (instDefs : I → List Id) (instUses : I → List Id) (termUses : T → List Id)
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
        | some op =>
          let defs := instDefs op
          let uses := graph.blocks.toList.flatMap fun b =>
            (b.body.flatMap fun instr => instUses instr) ++ termUses b.ending
          defs.all fun id => !uses.contains id
      | .boundary idx => decide (idx < blk.boundaryOrigins.length)
      | .trap => false

/-- Whether `occ` in `ir` defines no value/place used anywhere in its enclosing function CFG
(across all blocks, preserving `RegisterFormation` on unreachable blocks as well).
Boundary origins define no values and are unused metadata; `.trap` occurrences are never unused. -/
def AtLang.occurrenceUnused {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → Occurrence → Bool
  | .mir, mir, occ => cfgOccurrenceUnused (mirInstDefPlaces ∘ LocatedOp.instruction) (mirInstUsedPlaces ∘ LocatedOp.instruction) mirTermUsedPlaces mir.functions occ
  | .memory, mem, occ => cfgOccurrenceUnused (memInstDefPlaces ∘ LocatedOp.instruction) (memInstUsedPlaces ∘ LocatedOp.instruction) memTermUsedPlaces mem.functions occ
  | .ssa, ssa, occ => cfgOccurrenceUnused ssaOpDefIds ssaOpUseIds ssaTermUseIds ssa.functions occ
  | .bir, bir, occ => cfgOccurrenceUnused ssaOpDefIds ssaOpUseIds birTermUseIds bir.functions occ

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
  | .ssa, ssa, occ => cfgOccurrenceUsers ssaOpDefIds ssaOpUseIds ssa.functions occ
  | .bir, bir, occ => cfgOccurrenceUsers ssaOpDefIds ssaOpUseIds bir.functions occ

/-- Blocks in `occ`'s enclosing function CFG whose terminator uses any value/place defined
by `occ`. -/
def AtLang.occurrenceTermUserBlocks {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → Occurrence → List BlockId
  | .mir, mir, occ => cfgOccurrenceTermUserBlocks (mirInstDefPlaces ∘ LocatedOp.instruction) mirTermUsedPlaces mir.functions occ
  | .memory, mem, occ => cfgOccurrenceTermUserBlocks (memInstDefPlaces ∘ LocatedOp.instruction) memTermUsedPlaces mem.functions occ
  | .ssa, ssa, occ => cfgOccurrenceTermUserBlocks ssaOpDefIds ssaTermUseIds ssa.functions occ
  | .bir, bir, occ => cfgOccurrenceTermUserBlocks ssaOpDefIds birTermUseIds bir.functions occ

/-- Look up the `Origin` attached to occurrence `occ` in `ir`. -/
def AtLang.originOf {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} {point : IRPoint}
    (ir : AtLang lang profile point) (occ : Occurrence) : Option Origin :=
  AList.lookup (AtLang.occurrences ir) occ

/-- Project carrying source files and paths for `ir` at any IR insertion point. -/
def AtLang.project {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → Project
  | .mir, mir => MIR.project mir
  | .memory, mem => Memory.project mem
  | .ssa, ssa => SSA.project ssa
  | .bir, bir => BIR.project bir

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
    AList.lookup (blk.locatedOccurrences fn fun t => (trapEntry t).map TrapEntry.origin) occ =
      (AList.lookup (match trapEntry blk.ending with
        | some entry => [(⟨fn, blk.id, .trap⟩, entry)]
        | none => []) occ).map TrapEntry.origin := by
  unfold Block.locatedOccurrences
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
        graph.locatedOccurrences fn fun t => (trapEntry t).map TrapEntry.origin) occ =
      (AList.lookup (cfgTrapEntries trapEntry functions) occ).map TrapEntry.origin := by
  unfold cfgTrapEntries CFG.locatedOccurrences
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

private theorem alist_lookup_register_block_occurrences_trap {P I S T : Type} (fn : FnId)
    (blk : Block P (RegOp I S) T) (trapEntry : T → Option TrapEntry)
    {occ : Occurrence} (htrap : occ.slot = .trap) :
    AList.lookup (blk.occurrences fn fun t => (trapEntry t).map TrapEntry.origin) occ =
      (AList.lookup (match trapEntry blk.ending with
        | some entry => [(⟨fn, blk.id, .trap⟩, entry)]
        | none => []) occ).map TrapEntry.origin := by
  unfold Block.occurrences
  rw [alist_lookup_append, alist_lookup_append]
  have h2 : AList.lookup (blk.boundaryOrigins.zipIdx.map fun p => (Occurrence.mk fn blk.id (.boundary p.2), p.1)) occ = none :=
    alist_lookup_zipIdx_slot_ne fn blk.id OccurrenceSlot.boundary (fun _ h => by cases h) id blk.boundaryOrigins 0 htrap
  split
  · rename_i found
    split at found
    · rename_i lookup
      obtain ⟨⟨op, idx⟩, _, eq⟩ := List.mem_filterMap.mp (alist_lookup_mem lookup)
      cases op with
      | located =>
        have slot := congrArg Occurrence.slot (Option.some.inj eq |> congrArg Prod.fst)
        simp [htrap] at slot
      | synthetic => cases eq
    · rw [h2] at found
      contradiction
  · dsimp only
    cases trapEntry blk.ending with
    | none => rfl
    | some entry =>
      simp only [Option.map_some, AList.lookup]
      split <;> rfl

private theorem alist_lookup_register_cfg_occurrences_trap {Ty P I S T : Type} (trapEntry : T → Option TrapEntry)
    (functions : AList FnId (LocalTypes Ty × CFG P (RegOp I S) T))
    {occ : Occurrence} (htrap : occ.slot = .trap) :
    AList.lookup (functions.flatMap fun (fn, _, graph) =>
        graph.occurrences fn fun t => (trapEntry t).map TrapEntry.origin) occ =
      (AList.lookup (cfgTrapEntries trapEntry functions) occ).map TrapEntry.origin := by
  unfold cfgTrapEntries CFG.occurrences
  rw [alist_lookup_flatMap, alist_lookup_flatMap, ← findSome?_map_option]
  congr 1
  funext entry
  rcases entry with ⟨fn, locals, graph⟩
  rw [alist_lookup_flatMap, alist_lookup_flatMap, ← findSome?_map_option]
  congr 1
  funext blk
  exact alist_lookup_register_block_occurrences_trap fn blk trapEntry htrap

private theorem bir_trapEntryOf_map_origin {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (bir : BIR lang profile) {occ : Occurrence} (htrap : occ.slot = .trap) :
    (AList.lookup (cfgTrapEntries (fun
        | .trap slot => bir.sites[slot.index]?
        | _ => none) bir.functions) occ).map TrapEntry.origin =
      AList.lookup (BIR.occurrences bir) occ := by
  have hEq := (alist_lookup_register_cfg_occurrences_trap
    (fun (t : BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) =>
      match t with
      | .trap slot => bir.sites[slot.index]?
      | _ => none)
    bir.functions htrap).symm
  refine hEq.trans ?_
  unfold BIR.occurrences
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
      AList.lookup (SSA.occurrences ssa) occ
    unfold SSA.occurrences
    rw [terminator_trapOrigin_eq]
    exact (alist_lookup_register_cfg_occurrences_trap Terminator.trapEntry ssa.functions htrap).symm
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

/-! ## Zero-sized components (SSA)

A zero-sized component of one SSA function is a set of materialized roots whose layouts are
empty and a set of registers. Together they carry a single linear token of one nominal type.
The token is built by a constructor that the Core language recognizes (`zeroSizedConstructor`).
It moves between roots and registers through whole-root move loads and stores, and is consumed
by an empty destructure. Every use of a member of the component in the function is one of these
actions, so erasing the component removes no observable computation. Validity replays the
typestate of every root (dead, live without a value, live holding the token) and register
(unset, held, spent) through each block the descriptor claims. Lifetimes begin only on dead
roots and end only on emptied roots. A normal return happens only after every token is
consumed. A trap, at a terminator or inside an instruction, may happen in any state. -/

/-- The roots named by a register destination. -/
def SSADest.roots {Ty : Type} {ty : Ty} : SSADest Ty ty → List PlaceId
  | .reg _ => []
  | .place target => [target.root]

/-- The roots named by a destructure source. -/
def SSAAggregate.roots {Ty : Type} {ty : Ty} : SSAAggregate Ty ty → List PlaceId
  | .register _ => []
  | .materialized source => [source.root]

/-- Every root a register operation names: destinations, materialized sources and addresses. -/
def SSAOp.placeRoots {Ty : Type} {lang : LoweringLanguage Ty} : SSAOp lang → List PlaceId
  | .located _ (.op dst _ _ _ addresses) => dst.roots ++ addresses.map (·.2.root)
  | .located _ (.addWithOverflow _ dst flag _ _) => dst.roots ++ flag.roots
  | .located _ (.destructure src bindings) => src.roots ++ bindings.flatMap (·.2.2.roots)
  | .located _ (.assign dst _) => [dst.root]
  | .located _ (.beginLifetime place) => [place]
  | .located _ (.endLifetime place) => [place]
  | .located _ (.call _ dst _ _) => dst.toList.flatMap (·.2.roots)
  | .synthetic _ (.transfer dests _) => dests.map (·.2.root)
  | .synthetic _ (.load _ _ src) => [src.root]

/-- Whether `op` names a root or a register of `component`. -/
def SSAOp.mentionsZST {Ty : Type} {lang : LoweringLanguage Ty} (component : ZSTComponent)
    (op : SSAOp lang) : Bool :=
  op.placeRoots.any component.roots.contains ||
    (op.defs ++ op.regUses).any fun use => component.values.contains use.1

/-- One action of a zero-sized component on its roots and registers. -/
inductive ZSTAction where
  | begin (root : PlaceId)
  | finish (root : PlaceId)
  | construct (root : PlaceId)
  | load (token : Nat) (root : PlaceId)
  | store (root : PlaceId) (token : Nat)
  | destructRoot (root : PlaceId)
  | destructToken (token : Nat)
  deriving DecidableEq, Repr

/-- The action of `op` on `component`, whose nominal type is `ty`, if `op` is one: a lifetime
of one of its roots, a recognized constructor writing one whole root, a whole-root move load
into or store from one of its registers, or an empty destructure of a whole root or register.
Every participant belongs to the component and has its type. The constructor reads nothing,
names no address and carries no check. -/
def zstAction (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (env : Declarations) (ty : language.operands.Ty) (component : ZSTComponent) :
    SSAOp lang → Option ZSTAction
  | .located _ (.beginLifetime root) =>
    if component.roots.contains root then some (.begin root) else none
  | .located _ (.endLifetime root) =>
    if component.roots.contains root then some (.finish root) else none
  | .located _ (@SSAInst.op _ _ opcode _ result (.place ⟨root, []⟩) _ .nil [] []) =>
    letI := language.typeDecidableEq
    if component.roots.contains root && decide (result = ty) &&
        language.zeroSizedConstructor env opcode [] result then some (.construct root)
    else none
  | .synthetic _ (.load .move (ty := loaded) token ⟨root, []⟩) =>
    letI := language.typeDecidableEq
    if component.roots.contains root && component.values.contains token.id &&
        decide (loaded = ty) then some (.load token.id root)
    else none
  | .located _ (.assign (ty := stored) ⟨root, []⟩ (.value token)) =>
    letI := language.typeDecidableEq
    if component.roots.contains root && component.values.contains token.id &&
        decide (stored = ty) then some (.store root token.id)
    else none
  | .located _ (.destructure (ty := source) (.materialized ⟨root, []⟩) []) =>
    letI := language.typeDecidableEq
    if component.roots.contains root && decide (source = ty) then some (.destructRoot root)
    else none
  | .located _ (.destructure (ty := source) (.register token) []) =>
    letI := language.typeDecidableEq
    if component.values.contains token.id && decide (source = ty) then
      some (.destructToken token.id)
    else none
  | _ => none

/-- Move root `root` from typestate `pre` to `post`. -/
def ZSTTypestate.moveRoot (state : ZSTTypestate) (root : PlaceId) (pre post : ZSTRootState) :
    Option ZSTTypestate :=
  if AList.lookup state.roots root = some pre then
    some { state with roots := AList.update state.roots root fun _ => post }
  else none

/-- Move register `token` from typestate `pre` to `post`. -/
def ZSTTypestate.moveToken (state : ZSTTypestate) (token : Nat) (pre post : ZSTTokenState) :
    Option ZSTTypestate :=
  if AList.lookup state.tokens token = some pre then
    some { state with tokens := AList.update state.tokens token fun _ => post }
  else none

/-- The typestate after one action, if the action is allowed. -/
def ZSTTypestate.apply (state : ZSTTypestate) : ZSTAction → Option ZSTTypestate
  | .begin root => state.moveRoot root .dead .uninitialized
  | .finish root => state.moveRoot root .uninitialized .dead
  | .construct root => state.moveRoot root .uninitialized .initialized
  | .load token root =>
    (state.moveRoot root .initialized .uninitialized).bind (·.moveToken token .unset .held)
  | .store root token =>
    (state.moveToken token .held .spent).bind (·.moveRoot root .uninitialized .initialized)
  | .destructRoot root => state.moveRoot root .initialized .uninitialized
  | .destructToken token => state.moveToken token .held .spent

/-- Every root dead and every register unset, as at function entry. -/
def ZSTTypestate.initial (component : ZSTComponent) : ZSTTypestate :=
  ⟨component.roots.map (·, .dead), component.values.map (·, .unset)⟩

/-- No root holds the token and no register holds it unconsumed. -/
def ZSTTypestate.discharged (component : ZSTComponent) (state : ZSTTypestate) : Bool :=
  component.roots.all (fun root => AList.lookup state.roots root != some .initialized) &&
    component.values.all fun token => AList.lookup state.tokens token != some .held

/-- One operation of the replay: an operation that names the component must be one of its
actions, and the action must be allowed. Any other operation leaves the typestate unchanged. -/
def zstStep (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (env : Declarations) (ty : language.operands.Ty) (component : ZSTComponent)
    (state : ZSTTypestate) (op : SSAOp lang) : Option ZSTTypestate :=
  if op.mentionsZST component then (zstAction language env ty component op).bind state.apply
  else some state

/-- Replay a block body from `state`. -/
def zstReplay (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (env : Declarations) (ty : language.operands.Ty) (component : ZSTComponent)
    (state : ZSTTypestate) (body : List (SSAOp lang)) : Option ZSTTypestate :=
  body.foldlM (zstStep language env ty component) state

/-- The terminator obligation of a block left in typestate `state`: every successor is claimed
with exactly that typestate, and a normal return is discharged. Traps have no obligation. -/
def zstTerminatorOk {Ty : Type} {lang : LoweringLanguage Ty} (component : ZSTComponent)
    (state : ZSTTypestate)
    (term : Terminator (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    Bool :=
  term.successors.all (fun edge => AList.lookup component.blockStates edge.target == some state) &&
    match term with
    | .ret _ => ZSTTypestate.discharged component state
    | _ => true

/-- The nominal type of a component in a function: the local type of its first root. -/
def ZSTComponent.typeIn {Ty : Type} (locals : LocalTypes Ty) (component : ZSTComponent) :
    Option Ty :=
  component.roots.head?.bind (AList.lookup locals)

/-- The empty layout of a root, read from the function's layout table. -/
def ZSTComponent.rootLayout (layouts : Option (AList PlaceId Layout)) (root : PlaceId) :
    Option Layout :=
  layouts.bind (AList.lookup · root)

/-- Validity of `component` against one function with locals `locals`, CFG `graph` and layout
table `layouts`, at nominal type `ty`:
- the roots are nonempty and distinct, and the registers are distinct;
- every root is a local of type `ty` with an empty layout;
- in every block, reachable or not, no block parameter is a register of the component, every
  operation that names the component is one of its actions, and the terminator reads none of
  its registers;
- the entry block is claimed with the initial typestate, and every claimed block replays from
  its claimed typestate to one that meets its terminator obligation. -/
def ZSTComponentValidIn (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (env : Declarations) (layouts : Option (AList PlaceId Layout))
    (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang)
    (ty : language.operands.Ty) (component : ZSTComponent) : Prop :=
  component.roots ≠ [] ∧ component.roots.Nodup ∧ component.values.Nodup ∧
  (∀ root ∈ component.roots, AList.lookup locals root = some ty ∧
    ∃ layout, ZSTComponent.rootLayout layouts root = some layout ∧ layout.size = 0) ∧
  (∀ block ∈ graph.blocks.toList,
    (∀ param ∈ block.params, param.2.id ∉ component.values) ∧
    (∀ op ∈ block.body, op.mentionsZST component = true →
      (zstAction language env ty component op).isSome = true) ∧
    (∀ use ∈ (RegTerminator.ofSSA block.ending).regUses, use.1 ∉ component.values)) ∧
  AList.lookup component.blockStates graph.entry = some (ZSTTypestate.initial component) ∧
  ∀ id state, AList.lookup component.blockStates id = some state →
    ∃ block, graph.blocks.toList.find? (·.id == id) = some block ∧
      ∃ final, zstReplay language env ty component state block.body = some final ∧
        zstTerminatorOk component final block.ending = true

/-- **Validity of one zero-sized component** of `ir`: its function exists, and the component is
valid there at the type of its first root (`ZSTComponentValidIn`). -/
def ZSTComponentValid (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : SSA lang profile) (component : ZSTComponent) : Prop :=
  ∃ locals graph ty, AList.lookup ir.functions component.fn = some (locals, graph) ∧
    component.typeIn locals = some ty ∧
    ZSTComponentValidIn language ir.declarations (AList.lookup ir.layouts component.fn)
      locals graph ty component

/-- Executable check of `ZSTComponentValidIn`. -/
def checkZSTComponentIn (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (env : Declarations) (layouts : Option (AList PlaceId Layout))
    (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang)
    (ty : language.operands.Ty) (component : ZSTComponent) : Bool :=
  letI := language.typeDecidableEq
  !component.roots.isEmpty && decide component.roots.Nodup && decide component.values.Nodup &&
  component.roots.all (fun root => decide (AList.lookup locals root = some ty) &&
    (ZSTComponent.rootLayout layouts root).any (·.size == 0)) &&
  graph.blocks.toList.all (fun block =>
    block.params.all (fun param => !component.values.contains param.2.id) &&
    block.body.all (fun op => !op.mentionsZST component ||
      (zstAction language env ty component op).isSome) &&
    (RegTerminator.ofSSA block.ending).regUses.all fun use => !component.values.contains use.1) &&
  AList.lookup component.blockStates graph.entry == some (ZSTTypestate.initial component) &&
  component.blockStates.all fun (id, state) =>
    AList.lookup component.blockStates id != some state ||
      match graph.blocks.toList.find? (·.id == id) with
      | none => false
      | some block =>
        match zstReplay language env ty component state block.body with
        | none => false
        | some final => zstTerminatorOk component final block.ending

theorem checkZSTComponentIn_iff (language : CoreLanguage)
    {lang : LoweringLanguage language.operands.Ty}
    (env : Declarations) (layouts : Option (AList PlaceId Layout))
    (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang)
    (ty : language.operands.Ty) (component : ZSTComponent) :
    checkZSTComponentIn language env layouts locals graph ty component = true ↔
      ZSTComponentValidIn language env layouts locals graph ty component := by
  letI := language.typeDecidableEq
  unfold checkZSTComponentIn ZSTComponentValidIn
  simp only [Bool.and_eq_true, Bool.not_eq_true', List.isEmpty_eq_false_iff, decide_eq_true_eq,
    List.all_eq_true, Option.any_eq_true, beq_iff_eq, Bool.or_eq_true, List.contains_eq_mem,
    decide_eq_false_iff_not, bne_iff_ne, ne_eq]
  constructor
  · rintro ⟨⟨⟨⟨⟨⟨nonempty, rootsNodup⟩, valuesNodup⟩, rootsOk⟩, blocksOk⟩, entry⟩, claimed⟩
    refine ⟨nonempty, rootsNodup, valuesNodup, ?_, ?_, entry, ?_⟩
    · intro root member
      obtain ⟨typed, layout, found, empty⟩ := rootsOk root member
      exact ⟨typed, layout, found, empty⟩
    · intro block member
      obtain ⟨⟨params, ops⟩, term⟩ := blocksOk block member
      refine ⟨params, ?_, term⟩
      intro op opMember mentions
      rcases ops op opMember with silent | some
      · rw [mentions] at silent; cases silent
      · exact some
    · intro id state found
      have entryOk := claimed (id, state) (alist_lookup_mem found)
      rcases entryOk with shadowed | replayed
      · exact absurd found shadowed
      · revert replayed
        split
        · intro h; cases h
        · rename_i block located
          split
          · intro h; cases h
          · rename_i final replay
            intro termOk
            exact ⟨block, located, final, replay, termOk⟩
  · rintro ⟨nonempty, rootsNodup, valuesNodup, rootsOk, blocksOk, entry, claimed⟩
    refine ⟨⟨⟨⟨⟨⟨nonempty, rootsNodup⟩, valuesNodup⟩, rootsOk⟩, ?_⟩, entry⟩, ?_⟩
    · intro block member
      obtain ⟨params, ops, term⟩ := blocksOk block member
      refine ⟨⟨params, ?_⟩, term⟩
      intro op opMember
      cases mentions : op.mentionsZST component
      · exact Or.inl rfl
      · exact Or.inr (ops op opMember mentions)
    · rintro ⟨id, state⟩ _
      by_cases found : AList.lookup component.blockStates id = some state
      · right
        obtain ⟨block, located, final, replay, termOk⟩ := claimed id state found
        simp only [located, replay, termOk]
      · exact Or.inl found

instance (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (env : Declarations) (layouts : Option (AList PlaceId Layout))
    (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang)
    (ty : language.operands.Ty) (component : ZSTComponent) :
    Decidable (ZSTComponentValidIn language env layouts locals graph ty component) :=
  decidable_of_iff _ (checkZSTComponentIn_iff language env layouts locals graph ty component)

/-- Executable check of `ZSTComponentValid`. -/
def checkZSTComponent (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : SSA lang profile) (component : ZSTComponent) : Bool :=
  match AList.lookup ir.functions component.fn with
  | none => false
  | some (locals, graph) =>
    match component.typeIn locals with
    | none => false
    | some ty =>
      checkZSTComponentIn language ir.declarations (AList.lookup ir.layouts component.fn)
        locals graph ty component

theorem checkZSTComponent_iff (language : CoreLanguage)
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (ir : SSA lang profile)
    (component : ZSTComponent) :
    checkZSTComponent language ir component = true ↔ ZSTComponentValid language ir component := by
  unfold checkZSTComponent ZSTComponentValid
  constructor
  · intro h
    split at h
    · cases h
    · rename_i locals graph found
      split at h
      · cases h
      · rename_i ty typed
        exact ⟨locals, graph, ty, found, typed,
          (checkZSTComponentIn_iff language _ _ locals graph ty component).mp h⟩
  · rintro ⟨locals, graph, ty, found, typed, valid⟩
    simp only [found, typed]
    exact (checkZSTComponentIn_iff language _ _ locals graph ty component).mpr valid

instance (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : SSA lang profile) (component : ZSTComponent) :
    Decidable (ZSTComponentValid language ir component) :=
  decidable_of_iff _ (checkZSTComponent_iff language ir component)

/-- The action of the located instruction at occurrence `occ`, if `occ` is an instruction of
`component`'s function. -/
def ZSTComponent.occurrenceAction (language : CoreLanguage)
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (ir : SSA lang profile)
    (component : ZSTComponent) (occ : Occurrence) : Option ZSTAction := do
  let (locals, graph) ← AList.lookup ir.functions component.fn
  let ty ← component.typeIn locals
  let block ← graph.blocks.toList.find? (·.id == occ.block)
  let .instruction index := occ.slot | none
  let op@(.located _ _) ← block.body[index]? | none
  zstAction language ir.declarations ty component op

/-- Occurrence `occ` belongs to `component`: it lies in the component's function and is a
located instruction whose operation is one of the component's actions. Boundary and trap
occurrences never belong to a component. -/
def ZSTComponentOccurs (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : SSA lang profile) (component : ZSTComponent) (occ : Occurrence) :
    Prop :=
  occ.fn = component.fn ∧ ∃ action, component.occurrenceAction language ir occ = some action

/-- Executable check of `ZSTComponentOccurs`. -/
def checkZSTComponentOccurs (language : CoreLanguage)
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (ir : SSA lang profile)
    (component : ZSTComponent) (occ : Occurrence) : Bool :=
  occ.fn == component.fn && (component.occurrenceAction language ir occ).isSome

theorem checkZSTComponentOccurs_iff (language : CoreLanguage)
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (ir : SSA lang profile)
    (component : ZSTComponent) (occ : Occurrence) :
    checkZSTComponentOccurs language ir component occ = true ↔
      ZSTComponentOccurs language ir component occ := by
  simp only [checkZSTComponentOccurs, ZSTComponentOccurs, Bool.and_eq_true, beq_iff_eq,
    Option.isSome_iff_exists]

instance (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : SSA lang profile) (component : ZSTComponent) (occ : Occurrence) :
    Decidable (ZSTComponentOccurs language ir component occ) :=
  decidable_of_iff _ (checkZSTComponentOccurs_iff language ir component occ)

/-- Two components of one function share no root and no register. -/
def ZSTComponent.Disjoint (left right : ZSTComponent) : Prop :=
  left.fn ≠ right.fn ∨
    ((∀ root ∈ left.roots, root ∉ right.roots) ∧ ∀ token ∈ left.values, token ∉ right.values)

instance (left right : ZSTComponent) : Decidable (ZSTComponent.Disjoint left right) := by
  unfold ZSTComponent.Disjoint
  infer_instance

/-- **The zero-sized representation certificate** for `ir`: every listed component is valid,
and distinct entries are disjoint. -/
def ZSTValid (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : SSA lang profile) (certificate : List ZSTComponent) : Prop :=
  (∀ component ∈ certificate, ZSTComponentValid language ir component) ∧
    certificate.Pairwise ZSTComponent.Disjoint

/-- Executable check of a zero-sized representation certificate. -/
def checkZST (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : SSA lang profile) (certificate : List ZSTComponent) : Bool :=
  certificate.all (checkZSTComponent language ir) && decide (certificate.Pairwise ZSTComponent.Disjoint)

theorem checkZST_iff (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : SSA lang profile) (certificate : List ZSTComponent) :
    checkZST language ir certificate = true ↔ ZSTValid language ir certificate := by
  simp only [checkZST, ZSTValid, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq,
    checkZSTComponent_iff]

/-- A passing certificate check establishes the certificate's validity. -/
theorem checkZST_sound {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {ir : SSA lang profile} {certificate : List ZSTComponent}
    (checked : checkZST language ir certificate = true) : ZSTValid language ir certificate :=
  (checkZST_iff language ir certificate).mp checked

instance (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : SSA lang profile) (certificate : List ZSTComponent) :
    Decidable (ZSTValid language ir certificate) :=
  decidable_of_iff _ (checkZST_iff language ir certificate)

/-- Occurrence `occ` of `ir` may be eliminated as part of `component`. Only an SSA carrier has
zero-sized components; at every other point this never holds. -/
def AtLang.ZSTEliminates {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} : {point : IRPoint} → AtLang lang profile point → ZSTComponent →
      Occurrence → Prop
  | .ssa, ssa, component, occ =>
    ZSTComponentValid language ssa component ∧ ZSTComponentOccurs language ssa component occ
  | .mir, _, _, _ | .memory, _, _, _ | .bir, _, _, _ => False

/-- Executable check of `AtLang.ZSTEliminates`. -/
def AtLang.checkZSTEliminates {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} :
    {point : IRPoint} → AtLang lang profile point → ZSTComponent → Occurrence → Bool
  | .ssa, ssa, component, occ =>
    checkZSTComponent language ssa component && checkZSTComponentOccurs language ssa component occ
  | .mir, _, _, _ | .memory, _, _, _ | .bir, _, _, _ => false

theorem AtLang.checkZSTEliminates_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {point : IRPoint}
    (ir : AtLang lang profile point) (component : ZSTComponent) (occ : Occurrence) :
    AtLang.checkZSTEliminates (language := language) ir component occ = true ↔
      AtLang.ZSTEliminates (language := language) ir component occ := by
  cases point with
  | ssa =>
    simp only [AtLang.checkZSTEliminates, AtLang.ZSTEliminates, Bool.and_eq_true]
    exact and_congr (checkZSTComponent_iff language _ component)
      (checkZSTComponentOccurs_iff language _ component occ)
  | mir | memory | bir => simp [AtLang.checkZSTEliminates, AtLang.ZSTEliminates]

/-- Declarative well-founded justification of `reason` for eliminating occurrence `occ` from `ir`
relative to `account`:
- `.unreachableFunction`: enclosing function is unreachable from `ir.entry`;
- `.unreachableBlock`: enclosing function or block is unreachable;
- `.deadValue`: occurrence is pure and non-trapping, every instruction occurrence in its
  enclosing function CFG that uses a defined value/place is also eliminated by `account` with a
  strictly smaller well-founded justification, and every block whose terminator uses a defined
  value/place is unreachable (or in an unreachable function) with all of its occurrences
  eliminated and justified by `account`.
- `.zeroSizedRepresentation component`: `ir` is an SSA carrier, `component` is a valid
  zero-sized component of it (`ZSTComponentValid`), and `occ` is one of its actions
  (`ZSTComponentOccurs`). The descriptor is read from the reason and validated against `ir`.

Because `EliminationJustified` is inductive (least fixed point), chains of pure dead values and
pure values used only inside removed unreachable blocks are accepted in one pass, while
self-justifying value cycles (such as `x = read y; y = read x`) cannot derive `.deadValue`. -/
inductive EliminationJustified {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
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
  | zeroSizedRepresentation {occ : Occurrence} {component : ZSTComponent} :
      AtLang.ZSTEliminates (language := language) ir component occ →
      EliminationJustified ir account occ (.zeroSizedRepresentation component)

/-- Monotonicity of `EliminationJustified` when extending `account.eliminated`. -/
theorem EliminationJustified.mono {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} {ir : AtLang lang profile point} {acc₁ acc₂ : Account}
    (hsub : ∀ occ r, AList.lookup acc₁.eliminated occ = some r →
      AList.lookup acc₂.eliminated occ = some r)
    {occ : Occurrence} {reason : EliminationReason}
    (h : EliminationJustified ir acc₁ occ reason) :
    EliminationJustified ir acc₂ occ reason := by
  induction h with
  | unreachableFunction hfn => exact .unreachableFunction hfn
  | unreachableBlock hblk => exact .unreachableBlock hblk
  | zeroSizedRepresentation hzst => exact .zeroSizedRepresentation hzst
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

private def justifyStep {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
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
  | .zeroSizedRepresentation component => AtLang.checkZSTEliminates (language := language) ir component occ

private theorem justifyStep_mono {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) {k₁ k₂ : List Occurrence}
    (hsub : ∀ x ∈ k₁, x ∈ k₂) {occ : Occurrence} {reason : EliminationReason}
    (h : justifyStep ir k₁ occ reason = true) :
    justifyStep ir k₂ occ reason = true := by
  cases reason with
  | unreachableFunction => exact h
  | unreachableBlock => exact h
  | zeroSizedRepresentation => exact h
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

private def expandJustified {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    (known : List Occurrence) : List Occurrence :=
  (account.eliminated.filter fun entry =>
    justifyStep ir known entry.1 entry.2).map Prod.fst

private theorem mem_expandJustified_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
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

private def justifiedLoop {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    Nat → List Occurrence → List Occurrence
  | 0, acc => acc
  | fuel + 1, acc =>
    let next := expandJustified ir account acc
    if next == acc then acc else justifiedLoop ir account fuel next

/-- Executable least fixed point of justified eliminated occurrences in `account.eliminated`.
Terminates early once an iteration stabilizes; bounded by `account.eliminated.length` steps. -/
private def justifiedEliminated {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    List Occurrence :=
  justifiedLoop ir account account.eliminated.length []

private def justifiedIter {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    Nat → List Occurrence → List Occurrence
  | 0, acc => acc
  | n + 1, acc => justifiedIter ir account n (expandJustified ir account acc)

private theorem justifiedIter_fixed {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    {acc : List Occurrence} (hfix : expandJustified ir account acc = acc) :
    ∀ n, justifiedIter ir account n acc = acc
  | 0 => rfl
  | n + 1 => by
    simp only [justifiedIter, hfix]
    exact justifiedIter_fixed ir account hfix n

private theorem justifiedLoop_eq_iter {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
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

private def justifiedSteps {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    Nat → List Occurrence
  | 0 => []
  | n + 1 => expandJustified ir account (justifiedSteps ir account n)

private theorem justifiedIter_step {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    ∀ n acc, justifiedIter ir account (n + 1) acc =
      expandJustified ir account (justifiedIter ir account n acc)
  | 0, _ => rfl
  | n + 1, acc => by
    simp only [justifiedIter]
    exact justifiedIter_step ir account n (expandJustified ir account acc)

private theorem justifiedIter_eq_steps {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    ∀ n, justifiedIter ir account n [] = justifiedSteps ir account n
  | 0 => rfl
  | n + 1 => by
    rw [justifiedIter_step, justifiedIter_eq_steps ir account n]
    rfl

private theorem justifiedEliminated_eq_steps {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    justifiedEliminated ir account = justifiedSteps ir account account.eliminated.length := by
  unfold justifiedEliminated
  rw [justifiedLoop_eq_iter, justifiedIter_eq_steps]

private theorem justifiedSteps_sub_succ {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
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

private theorem justifiedSteps_length_lt_of_ne {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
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

private theorem justifiedSteps_add_of_eq {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    {k : Nat} (heq : justifiedSteps ir account k = justifiedSteps ir account (k + 1)) :
    ∀ d, justifiedSteps ir account (k + d) = justifiedSteps ir account k
  | 0 => rfl
  | d + 1 => by
    change expandJustified ir account (justifiedSteps ir account (k + d)) = _
    rw [justifiedSteps_add_of_eq ir account heq d]
    exact heq.symm

private theorem justifiedSteps_fixed {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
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

private theorem eliminationJustified_of_justifyStep {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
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
  | zeroSizedRepresentation component =>
    exact .zeroSizedRepresentation ((AtLang.checkZSTEliminates_iff ir component occ).mp hstep)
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

private theorem justifiedSteps_sound {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account) :
    ∀ k u, u ∈ justifiedSteps ir account k →
      ∃ r, AList.lookup account.eliminated u = some r ∧
        EliminationJustified ir account u r
  | 0, _, hu => nomatch hu
  | k + 1, u, hu => by
    obtain ⟨r, hlook, hstep⟩ := (mem_expandJustified_iff ir account _ u).mp hu
    exact ⟨r, hlook, eliminationJustified_of_justifyStep ir account
      (justifiedSteps_sound ir account k) hstep⟩

private theorem justifyStep_complete {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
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
  | zeroSizedRepresentation hzst =>
    exact (AtLang.checkZSTEliminates_iff ir _ _).mpr hzst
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
def checkEliminationJustified {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    (occ : Occurrence) (reason : EliminationReason) : Bool :=
  justifyStep ir (justifiedEliminated ir account) occ reason

theorem checkEliminationJustified_eq_true_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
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

private theorem mem_justifiedEliminated_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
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

instance instDecidableEliminationJustified {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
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

instance instDecidableEliminationJustifiedMIR {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : MIR lang profile) (account : Account)
    (occ : Occurrence) (reason : EliminationReason) :
    Decidable (EliminationJustified (point := .mir) ir account occ reason) :=
  decidable_of_bool_iff (checkEliminationJustified (point := .mir) ir account occ reason)
    (checkEliminationJustified_eq_true_iff (point := .mir) ir account occ reason)

instance instDecidableEliminationJustifiedMemory {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : Memory lang profile) (account : Account)
    (occ : Occurrence) (reason : EliminationReason) :
    Decidable (EliminationJustified (point := .memory) ir account occ reason) :=
  decidable_of_bool_iff (checkEliminationJustified (point := .memory) ir account occ reason)
    (checkEliminationJustified_eq_true_iff (point := .memory) ir account occ reason)

instance instDecidableEliminationJustifiedSSA {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : SSA lang profile) (account : Account)
    (occ : Occurrence) (reason : EliminationReason) :
    Decidable (EliminationJustified (point := .ssa) ir account occ reason) :=
  decidable_of_bool_iff (checkEliminationJustified (point := .ssa) ir account occ reason)
    (checkEliminationJustified_eq_true_iff (point := .ssa) ir account occ reason)

instance instDecidableEliminationJustifiedBIR {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : BIR lang profile) (account : Account)
    (occ : Occurrence) (reason : EliminationReason) :
    Decidable (EliminationJustified (point := .bir) ir account occ reason) :=
  decidable_of_bool_iff (checkEliminationJustified (point := .bir) ir account occ reason)
    (checkEliminationJustified_eq_true_iff (point := .bir) ir account occ reason)

/-- Generic intra-IR occurrence-accounting contract `AccountsForLang a b account`:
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
def AccountsForLang {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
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
def AccountsFor {slice : Slice} {profile : Profile} {point : IRPoint}
    (a b : At slice profile point) (account : Account) : Prop :=
  AccountsForLang a b account

/-- Executable decision procedure for `AccountsForLang`. -/
def checkAccountsForLang {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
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

def checkAccountsFor {slice : Slice} {profile : Profile} {point : IRPoint}
    (a b : At slice profile point) (account : Account) : Bool :=
  checkAccountsForLang a b account

private theorem bool_beq_iff (x y : Bool) : (x == y) = true ↔ (x = true ↔ y = true) := by
  cases x <;> cases y <;> decide

theorem checkAccountsForLang_eq_true_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {point : IRPoint} (a b : AtLang lang profile point) (account : Account) :
    checkAccountsForLang a b account = true ↔ AccountsForLang a b account := by
  unfold checkAccountsForLang AccountsForLang Account.Valid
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

theorem checkAccountsFor_eq_true_iff {slice : Slice} {profile : Profile} {point : IRPoint}
    (a b : At slice profile point) (account : Account) :
    checkAccountsFor a b account = true ↔ AccountsFor a b account :=
  checkAccountsForLang_eq_true_iff a b account

instance instDecidableAccountsForLang {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {point : IRPoint} (a b : AtLang lang profile point) (account : Account) :
    Decidable (AccountsForLang a b account) :=
  decidable_of_bool_iff (checkAccountsForLang a b account)
    (checkAccountsForLang_eq_true_iff a b account)

instance instDecidableAccountsForLangMIR {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (a b : MIR lang profile) (account : Account) :
    Decidable (AccountsForLang (point := .mir) a b account) :=
  decidable_of_bool_iff (checkAccountsForLang (point := .mir) a b account)
    (checkAccountsForLang_eq_true_iff (point := .mir) a b account)

instance instDecidableAccountsForLangMemory {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (a b : Memory lang profile) (account : Account) :
    Decidable (AccountsForLang (point := .memory) a b account) :=
  decidable_of_bool_iff (checkAccountsForLang (point := .memory) a b account)
    (checkAccountsForLang_eq_true_iff (point := .memory) a b account)

instance instDecidableAccountsForLangSSA {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (a b : SSA lang profile) (account : Account) :
    Decidable (AccountsForLang (point := .ssa) a b account) :=
  decidable_of_bool_iff (checkAccountsForLang (point := .ssa) a b account)
    (checkAccountsForLang_eq_true_iff (point := .ssa) a b account)

instance instDecidableAccountsForLangBIR {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (a b : BIR lang profile) (account : Account) :
    Decidable (AccountsForLang (point := .bir) a b account) :=
  decidable_of_bool_iff (checkAccountsForLang (point := .bir) a b account)
    (checkAccountsForLang_eq_true_iff (point := .bir) a b account)

instance instDecidableAccountsFor {slice : Slice} {profile : Profile} {point : IRPoint}
    (a b : At slice profile point) (account : Account) :
    Decidable (AccountsFor a b account) :=
  decidable_of_bool_iff (checkAccountsFor a b account)
    (checkAccountsFor_eq_true_iff a b account)

instance instDecidableAccountsForMIR {slice : Slice} {profile : Profile}
    (a b : MIR (sliceLoweringLanguage slice) profile) (account : Account) :
    Decidable (AccountsFor (point := .mir) a b account) :=
  decidable_of_bool_iff (checkAccountsFor (point := .mir) a b account)
    (checkAccountsFor_eq_true_iff (point := .mir) a b account)

instance instDecidableAccountsForMemory {slice : Slice} {profile : Profile}
    (a b : Memory (sliceLoweringLanguage slice) profile) (account : Account) :
    Decidable (AccountsFor (point := .memory) a b account) :=
  decidable_of_bool_iff (checkAccountsFor (point := .memory) a b account)
    (checkAccountsFor_eq_true_iff (point := .memory) a b account)

instance instDecidableAccountsForSSA {slice : Slice} {profile : Profile}
    (a b : SSA (sliceLoweringLanguage slice) profile) (account : Account) :
    Decidable (AccountsFor (point := .ssa) a b account) :=
  decidable_of_bool_iff (checkAccountsFor (point := .ssa) a b account)
    (checkAccountsFor_eq_true_iff (point := .ssa) a b account)

instance instDecidableAccountsForBIR {slice : Slice} {profile : Profile}
    (a b : BIR (sliceLoweringLanguage slice) profile) (account : Account) :
    Decidable (AccountsFor (point := .bir) a b account) :=
  decidable_of_bool_iff (checkAccountsFor (point := .bir) a b account)
    (checkAccountsFor_eq_true_iff (point := .bir) a b account)

/-- Projection lemma: under `AccountsForLang a b account`, every output `.trap` occurrence `out`
in `b` maps solely from `.trap` occurrences `src` in `a` preserving all five observable trap
fields: trap kind, operation ID, persistent evidence key, lexical span, and rendered diagnostic
bytes. -/
theorem AccountsForLang.trap_preserves_fields {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {point : IRPoint} {a b : AtLang lang profile point} {account : Account}
    (h : AccountsForLang a b account) {out src : Occurrence}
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

/-! ### Identity, composition, and per-image justification laws for `AccountsFor` -/

/-- Identity law: `Account.identityFor a` unconditionally accounts for `a → a`. -/
theorem AccountsForLang.identity {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (a : AtLang lang profile point) :
    AccountsForLang a a (Account.identityFor a) := by
  unfold AccountsForLang Account.identityFor
  refine ⟨Account.identity_valid _, ?_, ?_, ?_⟩
  · intro out hout
    exact ⟨out, (Account.mapsTo_identity_iff _ out out).mpr ⟨hout, rfl⟩, rfl⟩
  · intro out src hmaps
    obtain ⟨_, rfl⟩ := (Account.mapsTo_identity_iff _ out src).mp hmaps
    exact ⟨Iff.rfl, fun _ => rfl⟩
  · intro _ _ hlook
    cases hlook

theorem AccountsFor.identity {slice : Slice} {profile : Profile} {point : IRPoint}
    (a : At slice profile point) :
    AccountsFor a a (Account.identityFor a) :=
  AccountsForLang.identity a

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
`second` (`b → c`) into a direct `AccountsForLang a c (Account.compose first second)`:
every elimination `(srcA, reason)` recorded in `(Account.compose first second).eliminated`
is justified in the source `a` relative to `Account.compose first second`.

Eliminations inherited from `first.eliminated` are automatically justified in `a` by
`AccountsForLang a b first` (via monotonicity of `EliminationJustified`). This premise is
therefore needed only for sources that survived `first` into intermediate occurrences in `b`
and were eliminated by `second` (when `first` did not enable a new syntactic elimination in `b`).
When `first` enables a new elimination in `b` (such as branch folding making a trap block
unreachable before dead-block elimination removes it), sequential composition remains sound
through the intermediate IR `b` via `AccountsForLang.compose_through_intermediate`. -/
def ComposedEliminationsJustified {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} (a : AtLang lang profile point) (first second : Account) : Prop :=
  ∀ srcA reason,
    AList.lookup (Account.compose first second).eliminated srcA = some reason →
    EliminationJustified a (Account.compose first second) srcA reason

/-- Executable decision procedure for `ComposedEliminationsJustified`. -/
def checkComposedEliminationsJustified {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {point : IRPoint} (a : AtLang lang profile point)
    (first second : Account) : Bool :=
  let comp := Account.compose first second
  let justified := justifiedEliminated a comp
  comp.eliminated.all fun entry => justified.contains entry.1

theorem checkComposedEliminationsJustified_eq_true_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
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

instance instDecidableComposedEliminationsJustified {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {point : IRPoint} (a : AtLang lang profile point)
    (first second : Account) : Decidable (ComposedEliminationsJustified a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified a first second)
    (checkComposedEliminationsJustified_eq_true_iff a first second)

instance instDecidableComposedEliminationsJustifiedAt {slice : Slice} {profile : Profile}
    {point : IRPoint} (a : At slice profile point)
    (first second : Account) : Decidable (ComposedEliminationsJustified a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified a first second)
    (checkComposedEliminationsJustified_eq_true_iff a first second)

instance instDecidableComposedEliminationsJustifiedMIR {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (a : MIR lang profile) (first second : Account) :
    Decidable (ComposedEliminationsJustified (point := .mir) a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified (point := .mir) a first second)
    (checkComposedEliminationsJustified_eq_true_iff (point := .mir) a first second)

instance instDecidableComposedEliminationsJustifiedMemory {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (a : Memory lang profile) (first second : Account) :
    Decidable (ComposedEliminationsJustified (point := .memory) a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified (point := .memory) a first second)
    (checkComposedEliminationsJustified_eq_true_iff (point := .memory) a first second)

instance instDecidableComposedEliminationsJustifiedSSA {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (a : SSA lang profile) (first second : Account) :
    Decidable (ComposedEliminationsJustified (point := .ssa) a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified (point := .ssa) a first second)
    (checkComposedEliminationsJustified_eq_true_iff (point := .ssa) a first second)

instance instDecidableComposedEliminationsJustifiedBIR {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (a : BIR lang profile) (first second : Account) :
    Decidable (ComposedEliminationsJustified (point := .bir) a first second) :=
  decidable_of_bool_iff (checkComposedEliminationsJustified (point := .bir) a first second)
    (checkComposedEliminationsJustified_eq_true_iff (point := .bir) a first second)

/-- Unconditional intermediate-occurrence composition soundness: given `AccountsForLang a b first`
and `AccountsForLang b c second`, `Account.compose first second` is always valid between `a` and
`c`, every output occurrence in `c` traces through an intermediate occurrence `midB` in `b`
preserving `Origin`, every mapped pair preserves `.trap` status and full `TrapIdentity` through
`midB`, and every eliminated source `srcA` in the composed ledger is either justified directly in
`a` (eliminated by `first`) or mapped by `first` with EVERY intermediate image `occB` in `b`
eliminated by `second` and justified in `b`. -/
theorem AccountsForLang.compose_through_intermediate
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} {a b c : AtLang lang profile point} {first second : Account}
    (h1 : AccountsForLang a b first) (h2 : AccountsForLang b c second) :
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

/-- Exact characterization of direct composition: given `AccountsForLang a b first` and
`AccountsForLang b c second`, `AccountsForLang a c (Account.compose first second)` holds
if and only if every composed elimination is justified in the source `a`. -/
theorem AccountsForLang.compose_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} {a b c : AtLang lang profile point} {first second : Account}
    (h1 : AccountsForLang a b first) (h2 : AccountsForLang b c second) :
    AccountsForLang a c (Account.compose first second) ↔
      ComposedEliminationsJustified a first second := by
  constructor
  · intro hcomp
    exact hcomp.2.2.2
  · intro hElim
    obtain ⟨hv, horig, htrap, _⟩ := AccountsForLang.compose_through_intermediate h1 h2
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
theorem AccountsForLang.compose {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} {a b c : AtLang lang profile point} {first second : Account}
    (h1 : AccountsForLang a b first) (h2 : AccountsForLang b c second)
    (hElim : ComposedEliminationsJustified a first second) :
    AccountsForLang a c (Account.compose first second) :=
  (AccountsForLang.compose_iff h1 h2).mpr hElim

theorem AccountsFor.compose {slice : Slice} {profile : Profile} {point : IRPoint}
    {a b c : At slice profile point} {first second : Account}
    (h1 : AccountsFor a b first) (h2 : AccountsFor b c second)
    (hElim : ComposedEliminationsJustified a first second) :
    AccountsFor a c (Account.compose first second) :=
  AccountsForLang.compose h1 h2 hElim

/-- Intermediate-pullback composition corollary: if every source occurrence `srcA` eliminated only
at the second stage (not surviving into `c`, not eliminated by `first`, and mapped by `first` to
an intermediate occurrence `occB` eliminated by `second` with `reason`) pulls its elimination
justification back from `b` to `a`, then `Account.compose first second` accounts for `a → c`. -/
theorem AccountsForLang.compose_of_second_pullback
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} {a b c : AtLang lang profile point} {first second : Account}
    (h1 : AccountsForLang a b first) (h2 : AccountsForLang b c second)
    (hPullback : ∀ srcA occB reason,
      ¬ (Account.compose first second).Mapped srcA →
      AList.lookup first.eliminated srcA = none →
      first.MapsTo occB srcA →
      AList.lookup second.eliminated occB = some reason →
      EliminationJustified b second occB reason →
      EliminationJustified a (Account.compose first second) srcA reason) :
    AccountsForLang a c (Account.compose first second) := by
  refine AccountsForLang.compose h1 h2 fun srcA reason hlook => ?_
  rcases compose_eliminated_lookup_cases first second hlook with
    hfirst | ⟨hNotMapped, hFirstNone, _, ⟨occB, hmaps1, hlook2⟩, _⟩
  · exact EliminationJustified.mono
      (fun _ _ h => lookup_compose_eliminated_of_first first second h)
      (h1.2.2.2 srcA reason hfirst)
  · exact hPullback srcA occB reason hNotMapped hFirstNone hmaps1 hlook2
      (h2.2.2.2 occB reason hlook2)

theorem AccountsFor.compose_of_second_pullback {slice : Slice} {profile : Profile} {point : IRPoint}
    {a b c : At slice profile point} {first second : Account}
    (h1 : AccountsFor a b first) (h2 : AccountsFor b c second)
    (hPullback : ∀ srcA occB reason,
      ¬ (Account.compose first second).Mapped srcA →
      AList.lookup first.eliminated srcA = none →
      first.MapsTo occB srcA →
      AList.lookup second.eliminated occB = some reason →
      EliminationJustified b second occB reason →
      EliminationJustified a (Account.compose first second) srcA reason) :
    AccountsFor a c (Account.compose first second) :=
  AccountsForLang.compose_of_second_pullback h1 h2 hPullback

/-- Per-image elimination soundness (F4 carry-over): although `Account.compose` retains only
the first image's `EliminationReason` in its composed `eliminated` ledger, `AccountsFor`
verifies the elimination justification in the intermediate IR `b` for EVERY image `occB` of
`srcA`. -/
theorem AccountsForLang.compose_all_images_justified {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {point : IRPoint} {a b c : AtLang lang profile point}
    {first second : Account}
    (h1 : AccountsForLang a b first) (h2 : AccountsForLang b c second)
    {srcA occB : Occurrence} {reasonB : EliminationReason}
    (himg : first.MapsTo occB srcA)
    (helim : AList.lookup second.eliminated occB = some reasonB) :
    occB ∈ (AtLang.occurrences b).map Prod.fst ∧ EliminationJustified b second occB reasonB := by
  obtain ⟨srcs, hmem, _⟩ := (first.mapsTo_iff_mem_mapped occB srcA).mp himg
  exact ⟨h1.1.1 occB (List.mem_map.mpr ⟨(occB, srcs), hmem, rfl⟩), h2.2.2.2 occB reasonB helim⟩

/-- Congruence under exact `MapsTo` and `eliminated`-lookup equality. -/
theorem AccountsForLang.congr {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {point : IRPoint} {a b : AtLang lang profile point} {w₁ w₂ : Account}
    (hmaps : ∀ out src, w₁.MapsTo out src ↔ w₂.MapsTo out src)
    (hkeysM : ∀ out, out ∈ List.map Prod.fst w₁.mapped ↔ out ∈ List.map Prod.fst w₂.mapped)
    (helim : ∀ src, AList.lookup w₁.eliminated src = AList.lookup w₂.eliminated src) :
    AccountsForLang a b w₁ ↔ AccountsForLang a b w₂ := by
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

/-- Occurrence `occ` of a register carrier may be eliminated as part of `component`: only an SSA
carrier has zero-sized components (`AtLang.ZSTEliminates`). -/
def RegisterIR.ZSTEliminates {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} :
    RegisterIR lang profile → ZSTComponent → Occurrence → Prop
  | .ssa input, component, occ =>
    ZSTComponentValid language input component ∧ ZSTComponentOccurs language input component occ
  | .bir _, _, _ => False

inductive RegisterIR.EliminationJustified {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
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
  | zeroSizedRepresentation {occ : Occurrence} {component : ZSTComponent} :
      RegisterIR.ZSTEliminates (language := language) ir component occ →
      RegisterIR.EliminationJustified ir account occ (.zeroSizedRepresentation component)

def RegisterIR.AccountsFor {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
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

abbrev SSA.AccountsFor {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (a b : SSA lang profile) (account : Account) : Prop :=
  RegisterIR.AccountsFor (.ssa a) (.ssa b) account

abbrev BIR.AccountsFor {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (a b : BIR lang profile) (account : Account) : Prop :=
  RegisterIR.AccountsFor (.bir a) (.bir b) account


end Concrete.Interfaces

-- Realize equation lemmas here so importers share the definer’s realization.
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.AtLang.originOf.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.DefPoint.strictlyBefore.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.DefSite.DominatesUse.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryBlock.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.formationFacts.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryRead.formationOperand.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryRead.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryTerm.formationOperands.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryTerm.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Reachable.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.expandGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.isIntType.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.opcodeSignatureOk.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.placeValid.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.reachGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.typeValid.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.promotionPlaces.eq_1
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
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.OperandFact.check.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.OperandFact.check.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.OperandFact.check.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.formationOperands.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.formationOperands.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.formationOperands.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.InstructionFacts.check.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.zstAction.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.zstAction._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.zstAction._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.zstAction._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.zstAction._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.zstAction._sparseCasesOn_5.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.mentionsZST.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.InstructionAction.check.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.InstructionAction.check.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.InstructionAction.check.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.InstructionAction.check.eq_4
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.InstructionAction.check.eq_5
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.InstructionAction.check.eq_6
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSADest.roots.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSADest.roots.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.placeRoots.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.placeRoots.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.placeRoots.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.placeRoots.eq_4
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.placeRoots.eq_5
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.placeRoots.eq_6
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.placeRoots.eq_7
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.placeRoots.eq_8
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAOp.placeRoots.eq_9
