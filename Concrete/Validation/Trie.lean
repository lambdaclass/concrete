namespace Concrete.Validation

/-- A persistent radix trie. Each node holds the value for the key ending at that node. -/
inductive Trie (α : Type) where
  | empty
  | node (value : Option α) (even odd : Trie α)
  deriving DecidableEq

namespace Trie

/-- Low bits first, omitting the leading one of the positive encoding of a key. -/
private def bits : Nat → Nat → List Bool
  | 0, _ => []
  | fuel + 1, n => (n % 2 == 1) :: bits fuel (n / 2)

private def path (key : Nat) : List Bool :=
  bits (key + 1).log2 (key + 1)

private def decode : List Bool → Nat
  | [] => 1
  | bit :: rest => 2 * decode rest + if bit then 1 else 0

private theorem decode_bits (fuel n : Nat) (lo : 2 ^ fuel ≤ n) (hi : n < 2 ^ (fuel + 1)) :
    decode (bits fuel n) = n := by
  induction fuel generalizing n with
  | zero =>
    change 1 ≤ n at lo
    change n < 2 at hi
    change 1 = n
    omega
  | succ fuel ih =>
    rw [Nat.pow_succ] at lo hi
    have smaller := ih (n / 2) (by omega) (by omega)
    change 2 * decode (bits fuel (n / 2)) + (if n % 2 == 1 then 1 else 0) = n
    rw [smaller]
    simp only [beq_iff_eq]
    split <;> omega

private theorem decode_path (key : Nat) : decode (path key) = key + 1 := by
  apply decode_bits
  · exact Nat.log2_self_le (by omega)
  · exact Nat.lt_log2_self

private theorem path_injective {a b : Nat} (h : path a = path b) : a = b := by
  have decoded := congrArg decode h
  rw [decode_path, decode_path] at decoded
  exact Nat.succ.inj decoded

private def find {α : Type} : List Bool → Trie α → Option α
  | _, .empty => none
  | [], .node value _ _ => value
  | false :: rest, .node _ even _ => find rest even
  | true :: rest, .node _ _ odd => find rest odd

private def put {α : Type} (value : α) : List Bool → Trie α → Trie α
  | [], .empty => .node (some value) .empty .empty
  | [], .node _ even odd => .node (some value) even odd
  | false :: rest, .empty => .node none (put value rest .empty) .empty
  | true :: rest, .empty => .node none .empty (put value rest .empty)
  | false :: rest, .node old even odd => .node old (put value rest even) odd
  | true :: rest, .node old even odd => .node old even (put value rest odd)

-- Matching the quotient forces each halved numeral once before descending the trie.
private def findKey {α : Type} (n : Nat) : Trie α → Option α
  | .empty => none
  | .node value even odd =>
    match Nat.div n 2 with
    | 0 => value
    | smaller + 1 =>
      match Nat.beq (Nat.mod n 2) 1 with
      | false => findKey (smaller + 1) even
      | true => findKey (smaller + 1) odd

/-- Follow low bits of `key + 1` until the leading one or an empty subtree. -/
def lookup {α : Type} (tree : Trie α) (key : Nat) : Option α :=
  findKey (key + 1) tree

private theorem findKey_eq_find {α : Type} (tree : Trie α) (fuel n : Nat)
    (lo : 2 ^ fuel ≤ n) (hi : n < 2 ^ (fuel + 1)) :
    findKey n tree = find (bits fuel n) tree := by
  induction fuel generalizing n tree with
  | zero =>
    change 1 ≤ n at lo
    change n < 2 at hi
    have one : n = 1 := by omega
    subst n
    cases tree <;> rfl
  | succ fuel ih =>
    rw [Nat.pow_succ] at lo hi
    have lo' : 2 ^ fuel ≤ n / 2 := by omega
    have hi' : n / 2 < 2 ^ (fuel + 1) := by omega
    have positive : 0 < n / 2 := Nat.lt_of_lt_of_le (Nat.two_pow_pos fuel) lo'
    cases tree with
    | empty => simp [findKey, find]
    | node value even odd =>
      simp only [findKey, bits]
      change (match n / 2 with
        | 0 => value
        | smaller + 1 =>
          match n % 2 == 1 with
          | false => findKey (smaller + 1) even
          | true => findKey (smaller + 1) odd) = _
      cases hdiv : n / 2 with
      | zero => omega
      | succ smaller =>
        rw [hdiv] at lo' hi'
        cases h : (n % 2 == 1) <;> simpa [find, h] using
          ih (if n % 2 == 1 then odd else even) (smaller + 1) lo' hi'

private theorem lookup_eq_find {α : Type} (tree : Trie α) (key : Nat) :
    tree.lookup key = find (path key) tree := by
  apply findKey_eq_find
  · exact Nat.log2_self_le (by omega)
  · exact Nat.lt_log2_self

/-- Replace a binding or add a new one, sharing all untouched subtrees. -/
def insert {α : Type} (tree : Trie α) (key : Nat) (value : α) : Trie α :=
  put value (path key) tree

private theorem find_put {α : Type} (value : α) (updated query : List Bool) (tree : Trie α) :
    find query (put value updated tree) = if query = updated then some value else find query tree := by
  induction updated generalizing query tree with
  | nil =>
    cases query with
    | nil => cases tree <;> rfl
    | cons head tail => cases head <;> cases tree <;> simp [put, find]
  | cons bit rest ih =>
    cases bit <;> cases query with
    | nil => cases tree <;> simp [put, find]
    | cons head tail => cases head <;> cases tree <;> simp [put, find, ih]

@[simp] theorem lookup_empty {α : Type} (key : Nat) :
    (Trie.empty : Trie α).lookup key = none := by
  rfl

theorem lookup_insert {α : Type} (tree : Trie α) (key query : Nat) (value : α) :
    (tree.insert key value).lookup query = if query = key then some value else tree.lookup query := by
  rw [lookup_eq_find, insert, find_put, ← lookup_eq_find]
  by_cases same : query = key
  · subst query
    simp
  · have different : path query ≠ path key := fun h => same (path_injective h)
    simp [same, different]

/-- The association-list model uses first binding wins. -/
def assocLookup {α : Type} (key : Nat) : List (Nat × α) → Option α
  | [] => none
  | (stored, value) :: rest => if key = stored then some value else assocLookup key rest

/-- Build a trie from an association list, preserving first binding wins. -/
def ofAssoc {α : Type} : List (Nat × α) → Trie α
  | [] => .empty
  | (key, value) :: rest => (ofAssoc rest).insert key value

theorem lookup_ofAssoc {α : Type} (entries : List (Nat × α)) (key : Nat) :
    (ofAssoc entries).lookup key = assocLookup key entries := by
  induction entries with
  | nil => exact lookup_empty key
  | cons head tail ih =>
    obtain ⟨stored, value⟩ := head
    simp only [ofAssoc, assocLookup, lookup_insert, ih]

end Trie
end Concrete.Validation
