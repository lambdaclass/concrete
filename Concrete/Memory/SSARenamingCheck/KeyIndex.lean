import Concrete.Memory.SSARenamingCheck.Work
import ConcreteSpec.Proofs.Basics

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private def natKey (n : Nat) (tail : List Bool) : List Bool :=
  if n = 0 then false :: tail
  else true :: (n % 2 == 1) :: natKey (n / 2) tail
termination_by n

private theorem natKey_inj {a b : Nat} {xs ys : List Bool}
    (same : natKey a xs = natKey b ys) : a = b ∧ xs = ys := by
  by_cases ha : a = 0 <;> by_cases hb : b = 0 <;>
    rw [natKey.eq_1 (n := a), natKey.eq_1 (n := b)] at same <;>
    simp only [ha, hb, ite_true, ite_false] at same
  · simp_all
  · exact Bool.noConfusion (List.cons.inj same).1
  · exact Bool.noConfusion (List.cons.inj same).1
  ·
    obtain ⟨bit, rest⟩ := List.cons.inj (List.cons.inj same).2
    obtain ⟨quotient, tail⟩ := natKey_inj rest
    have parity : a % 2 = b % 2 := by
      by_cases h : a % 2 = 1
      · have hb : b % 2 = 1 := by
          have eq : (b % 2 == 1) = true := by simpa [h] using bit.symm
          exact beq_iff_eq.mp eq
        omega
      · have hb : b % 2 ≠ 1 := by
          intro eq
          have eq' : (a % 2 == 1) = true := by simpa [eq] using bit
          exact h (beq_iff_eq.mp eq')
        omega
    exact ⟨by omega, tail⟩
termination_by a

private def natKeyM (site : Occurrence) (n : Nat) (tail : List Bool) :
    CheckM { path // path = natKey n tail } := do
  tick site
  if h : n = 0 then
    return ⟨false :: tail, by rw [natKey.eq_1, ite_eq_left h]⟩
  else
    tick site
    let rest ← natKeyM site (n / 2) tail
    return ⟨true :: (n % 2 == 1) :: rest.val, by rw [rest.property]; exact (ite_eq_right h).symm.trans (natKey.eq_1 n tail).symm⟩
termination_by n

private def listKey {α : Type} (encode : α → List Bool → List Bool) :
    List α → List Bool → List Bool
  | [], tail => false :: tail
  | x :: rest, tail => true :: encode x (listKey encode rest tail)

private theorem listKey_inj {α : Type} {encode : α → List Bool → List Bool}
    (inj : ∀ {a b : α} {xs ys}, encode a xs = encode b ys → a = b ∧ xs = ys)
    {as bs : List α} {xs ys : List Bool}
    (same : listKey encode as xs = listKey encode bs ys) : as = bs ∧ xs = ys := by
  induction as generalizing bs with
  | nil => cases bs <;> simp_all [listKey]
  | cons a as ih =>
    cases bs with
    | nil => simp [listKey] at same
    | cons b bs =>
      obtain ⟨rfl, rest⟩ := inj (List.cons.inj same).2
      obtain ⟨rfl, rfl⟩ := ih rest
      exact ⟨rfl, rfl⟩

private def listKeyM {α : Type} (site : Occurrence)
    (encode : α → List Bool → List Bool)
    (encodeM : (a : α) → (tail : List Bool) → CheckM { path // path = encode a tail }) :
    (values : List α) → (tail : List Bool) → CheckM { path // path = listKey encode values tail }
  | [], tail => do
    tick site
    return ⟨false :: tail, rfl⟩
  | a :: rest, tail => do
    tick site
    let suffix ← listKeyM site encode encodeM rest tail
    let path ← encodeM a suffix.val
    return ⟨true :: path.val, by rw [path.property, suffix.property]; rfl⟩

private def charKey (c : Char) := natKey c.toNat

private theorem charKey_inj {a b : Char} {xs ys : List Bool}
    (same : charKey a xs = charKey b ys) : a = b ∧ xs = ys :=
  let ⟨codes, tails⟩ := natKey_inj same
  ⟨Char.toNat_inj.mp codes, tails⟩

private def textKey (name : ConcreteSpec.Name) (tail : List Bool) : List Bool :=
  listKey charKey name.text.toList tail

private def textKeyM (site : Occurrence) (name : ConcreteSpec.Name) (tail : List Bool) :
    CheckM { path // path = textKey name tail } := do
  let chars ← meteredNameChars site name
  let path ← listKeyM site charKey (fun c => natKeyM site c.toNat) chars.val tail
  return ⟨path.val, by rw [path.property, chars.property]; rfl⟩

private theorem textKey_inj {a b : ConcreteSpec.Name} {xs ys : List Bool}
    (same : textKey a xs = textKey b ys) : a = b ∧ xs = ys := by
  obtain ⟨texts, tails⟩ := listKey_inj charKey_inj same
  refine ⟨?_, tails⟩
  cases a
  cases b
  simpa using String.toList_injective texts

private def fnKey (fn : FnId) (tail : List Bool) : List Bool :=
  textKey fn.module.package.name (textKey fn.module.package.version.token
    (listKey textKey fn.module.path (textKey fn.name tail)))

private def fnKeyM (site : Occurrence) (fn : FnId) (tail : List Bool) :
    CheckM { path // path = fnKey fn tail } := do
  let name ← textKeyM site fn.name tail
  let path ← listKeyM site textKey (textKeyM site) fn.module.path name.val
  let version ← textKeyM site fn.module.package.version.token path.val
  let package ← textKeyM site fn.module.package.name version.val
  return ⟨package.val, by rw [package.property, version.property, path.property, name.property]; rfl⟩

private theorem fnKey_inj {a b : FnId} {xs ys : List Bool}
    (same : fnKey a xs = fnKey b ys) : a = b ∧ xs = ys := by
  obtain ⟨pkg, rest⟩ := textKey_inj same
  obtain ⟨ver, rest⟩ := textKey_inj rest
  obtain ⟨path, rest⟩ := listKey_inj textKey_inj rest
  obtain ⟨name, tails⟩ := textKey_inj rest
  obtain ⟨⟨⟨pkgA, ⟨verA⟩⟩, pathA, _⟩, nameA⟩ := a
  obtain ⟨⟨⟨pkgB, ⟨verB⟩⟩, pathB, _⟩, nameB⟩ := b
  simp_all

private def slotKey : OccurrenceSlot → List Bool
  | .instruction index => false :: natKey index []
  | .boundary index => true :: false :: natKey index []
  | .trap => [true, true]

private theorem slotKey_inj {a b : OccurrenceSlot} (same : slotKey a = slotKey b) : a = b := by
  cases a <;> cases b <;> simp only [slotKey, List.cons.injEq, Bool.false_eq_true,
    Bool.true_eq_false, false_and, true_and] at same
  all_goals first | contradiction | rfl | exact congrArg _ (natKey_inj same).1

private def slotKeyM (site : Occurrence) (slot : OccurrenceSlot) :
    CheckM { path // path = slotKey slot } := do
  tick site
  match known : slot with
  | .instruction index =>
    let key ← natKeyM site index []
    return ⟨false :: key.val, by rw [known, key.property]; rfl⟩
  | .boundary index =>
    tick site
    let key ← natKeyM site index []
    return ⟨true :: false :: key.val, by rw [known, key.property]; rfl⟩
  | .trap =>
    tick site
    return ⟨[true, true], by rw [known]; rfl⟩

private def occKey (key : Occurrence) := fnKey key.fn (natKey key.block.id (slotKey key.slot))

private theorem occKey_inj {a b : Occurrence} (same : occKey a = occKey b) : a = b := by
  obtain ⟨fn, rest⟩ := fnKey_inj same
  obtain ⟨block, slot⟩ := natKey_inj rest
  have slot := slotKey_inj slot
  obtain ⟨fnA, ⟨blockA⟩, slotA⟩ := a
  obtain ⟨fnB, ⟨blockB⟩, slotB⟩ := b
  simp_all

class DistinctKey (α : Type) where
  path : α → List Bool
  path_injective : ∀ {a b}, path a = path b → a = b
  pathM : (site : Occurrence) → (a : α) → CheckM { path' // path' = path a }

instance : DistinctKey Nat where
  path n := natKey n []
  path_injective h := (natKey_inj h).1
  pathM site n := natKeyM site n []

instance : DistinctKey PlaceId where
  path place := natKey place.id []
  path_injective h := by
    have same := (natKey_inj h).1
    cases ‹PlaceId›
    cases ‹PlaceId›
    simp_all
  pathM site place := natKeyM site place.id []

instance : DistinctKey BlockId where
  path block := natKey block.id []
  path_injective h := by
    have same := (natKey_inj h).1
    cases ‹BlockId›
    cases ‹BlockId›
    simp_all
  pathM site block := natKeyM site block.id []

instance : DistinctKey FnId where
  path fn := fnKey fn []
  path_injective h := (fnKey_inj h).1
  pathM site fn := fnKeyM site fn []

instance : DistinctKey Occurrence where
  path := occKey
  path_injective := occKey_inj
  pathM site occ := do
    let slot ← slotKeyM site occ.slot
    let block ← natKeyM site occ.block.id slot.val
    let fn ← fnKeyM site occ.fn block.val
    return ⟨fn.val, by rw [fn.property, block.property, slot.property]; rfl⟩


/-- Binary paths give a deterministic index whose work depends on key size.
A branch examines one key bit, even when many rows have the same prefix. -/
inductive KeyTrie (α : Type) where
  | empty
  | node (value : Option α) (zero one : KeyTrie α)

namespace KeyTrie

variable {α : Type}

private def value : KeyTrie α → Option α
  | .empty => none
  | .node value _ _ => value

private def child (trie : KeyTrie α) (bit : Bool) : KeyTrie α :=
  match trie with
  | .empty => .empty
  | .node _ zero one => if bit then one else zero

private def lookup (trie : KeyTrie α) : List Bool → Option α
  | [] => trie.value
  | bit :: rest => (trie.child bit).lookup rest

private theorem lookup_empty (key : List Bool) :
    (empty : KeyTrie α).lookup key = none := by
  induction key <;> simp [lookup, value, child, *]

private def putChild (trie : KeyTrie α) (bit : Bool) (new : KeyTrie α) : KeyTrie α :=
  if bit then .node trie.value (trie.child false) new
  else .node trie.value new (trie.child true)

private theorem putChild_value (trie : KeyTrie α) (bit : Bool) (new : KeyTrie α) :
    (trie.putChild bit new).value = trie.value := by cases bit <;> rfl

private theorem putChild_child (trie : KeyTrie α) (bit query : Bool) (new : KeyTrie α) :
    (trie.putChild bit new).child query = if bit = query then new else trie.child query := by
  cases bit <;> cases query <;> rfl

private def find (site : Occurrence) (trie : KeyTrie α) :
    (key : List Bool) → CheckM { found // found = trie.lookup key }
  | [] => do
    tick site
    return ⟨trie.value, rfl⟩
  | bit :: rest => do
    tick site
    let hit ← find site (trie.child bit) rest
    return ⟨hit.val, hit.property⟩

private structure Updated (trie : KeyTrie α) (key : List Bool) (value : α) where
  old : Option α
  old_eq : old = trie.lookup key
  result : KeyTrie α
  lookup_eq : ∀ query, result.lookup query = if key = query then some value else trie.lookup query

/-- Insert and return the previous entry in one visit to the key's path. -/
private def put (site : Occurrence) (trie : KeyTrie α) (value : α) :
    (key : List Bool) → CheckM (Updated trie key value)
  | [] => do
    tick site
    return ⟨trie.value, rfl, .node (some value) (trie.child false) (trie.child true), by
      intro query
      cases query with
      | nil => rfl
      | cons bit rest => cases bit <;> rfl⟩
  | bit :: rest => do
    tick site
    let next ← put site (trie.child bit) value rest
    return ⟨next.old, next.old_eq, trie.putChild bit next.result, by
      intro query
      cases query with
      | nil => exact putChild_value ..
      | cons test suffix =>
        simp only [lookup, putChild_child, List.cons.injEq]
        by_cases same : bit = test
        · subst test
          simpa using next.lookup_eq suffix
        · simp [same]⟩

end KeyTrie

/-- A first-match association list indexed by the encodings of its keys. -/
private structure TrieIndex {κ α : Type} [DecidableEq κ] [DistinctKey κ] (rows : AList κ α) where
  trie : KeyTrie α
  lookup_eq : ∀ key, trie.lookup (DistinctKey.path key) = AList.lookup rows key

private def TrieIndex.buildWith {κ α : Type} [DecidableEq κ] [DistinctKey κ]
    (site : Occurrence) (uniqueRule : Option RuleId) :
    (rows : AList κ α) → CheckM { _index : TrieIndex rows //
      uniqueRule.isSome → (List.map Prod.fst rows).Nodup }
  | [] => pure ⟨⟨.empty, fun _ => KeyTrie.lookup_empty _⟩, fun _ => .nil⟩
  | (key, value) :: rows => do
    tick site
    let rest ← TrieIndex.buildWith site uniqueRule rows
    let path ← DistinctKey.pathM site key
    let inserted ← rest.val.trie.put site value path.val
    let enough ← match known : uniqueRule with
      | none => pure (⟨fun h => by simp [known] at h⟩ :
          PLift (uniqueRule.isSome → key ∉ List.map Prod.fst rows))
      | some rule =>
        match prior : inserted.old with
        | some _ => reject rule site
        | none =>
          pure (⟨fun _ member => by
            obtain ⟨row, inside, eq⟩ := List.mem_map.mp member
            obtain ⟨k, v⟩ := row
            change k = key at eq
            subst k
            obtain ⟨_, found⟩ := AList.lookup_isSome_of_mem inside
            rw [inserted.old_eq, path.property, rest.val.lookup_eq, found] at prior
            contradiction⟩ : PLift (uniqueRule.isSome → key ∉ List.map Prod.fst rows))
    return ⟨⟨inserted.result, by
      intro query
      rw [inserted.lookup_eq, path.property, rest.val.lookup_eq, AList.lookup_cons]
      by_cases eq : key = query
      · simp [eq]
      · have different : DistinctKey.path key ≠ DistinctKey.path query :=
          fun same => eq (DistinctKey.path_injective same)
        simp [eq, different]⟩,
      fun h => List.nodup_cons.mpr ⟨enough.down h, rest.property h⟩⟩

private def shortTable (site : Occurrence) {α : Type} :
    (limit : Nat) → (rows : List α) → CheckM { short : Bool // short = decide (rows.length ≤ limit) }
  | _, [] => pure ⟨true, rfl⟩
  | 0, _ :: _ => do
    tick site
    return ⟨false, rfl⟩
  | limit + 1, _ :: rest => do
    tick site
    let tail ← shortTable site limit rest
    return ⟨tail.val, by rw [tail.property]; simp⟩

/-- Keep bounded tables in their original representation. Larger tables
resolve exact keys by following a binary path, independent of table size. -/
inductive KeyIndex {κ α : Type} [DecidableEq κ] [DistinctKey κ] : AList κ α → Type where
  | small (rows : AList κ α) (bound : rows.length ≤ 8) : KeyIndex rows
  | large {rows : AList κ α} (table : TrieIndex rows) : KeyIndex rows

def KeyIndex.build {κ α : Type} [DecidableEq κ] [DistinctKey κ] (site : Occurrence)
    (rows : AList κ α) : CheckM (KeyIndex rows) := do
  let small ← shortTable site 8 rows
  if short : small.val = true then
    return .small rows (of_decide_eq_true (small.property.symm.trans short))
  else
    return .large (← TrieIndex.buildWith site none rows).val

def KeyIndex.buildUnique {κ α : Type} [DecidableEq κ] [DistinctKey κ] [EqualityWork κ]
    (site : Occurrence) (rule : RuleId) (rows : AList κ α) :
    CheckM { _index : KeyIndex rows // (List.map Prod.fst rows).Nodup } := do
  let small ← shortTable site 8 rows
  if short : small.val = true then
    let keys ← mapRows site Prod.fst rows
    let unique ← checkDistinctSmall rule site keys.val
    return ⟨.small rows (of_decide_eq_true (small.property.symm.trans short)), keys.property ▸ unique.down⟩
  else
    let checked ← TrieIndex.buildWith site (some rule) rows
    return ⟨.large checked.val, checked.property rfl⟩

def KeyIndex.find {κ α : Type} [DecidableEq κ] [DistinctKey κ] [EqualityWork κ]
    (site : Occurrence) {rows : AList κ α} (index : KeyIndex rows) (key : κ) :
    CheckM { result // result = AList.lookup rows key } :=
  match rows, index with
  | _, .small rows _ => meteredLookup site key rows
  | _, .large table => do
    let path ← DistinctKey.pathM site key
    let found ← table.trie.find site path.val
    return ⟨found.val, by rw [found.property, path.property, table.lookup_eq]⟩

/-- Check all keys by following their paths once, retaining list uniqueness
evidence for the checker. -/
def checkDistinctIndexed {α : Type} [DecidableEq α] [DistinctKey α] [EqualityWork α]
    (rule : RuleId) (site : Occurrence) (keys : List α) : CheckM (PLift keys.Nodup) := do
  let small ← shortTable site 8 keys
  if small.val then
    checkDistinctSmall rule site keys
  else
    let rows ← mapRows site (fun key => (key, ())) keys
    let checked ← TrieIndex.buildWith site (some rule) rows.val
    return ⟨by simpa [rows.property, List.map_map, Function.comp_def] using checked.property rfl⟩

end Concrete.Memory.SSARenamingCheck
