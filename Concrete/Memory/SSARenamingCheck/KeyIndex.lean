import Concrete.Memory.SSARenamingCheck.BindingWork
import ConcreteSpec.Proofs.Basics

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

-- A continuing chunk contributes exactly 32 payload bits. The final
-- (scalar) chunk uses the short representation, so small keys stay small.
def chunkBits (n : Nat) : Nat → List Bool → List Bool
  | 0, tail => tail
  | width + 1, tail => (n % 2 == 1) :: chunkBits (n / 2) width tail

private theorem chunkBits_inj {width a b : Nat} {xs ys : List Bool}
    (ha : a < 2 ^ width) (hb : b < 2 ^ width)
    (same : chunkBits a width xs = chunkBits b width ys) : a = b ∧ xs = ys := by
  induction width generalizing a b with
  | zero => exact ⟨by simp at ha hb; omega, same⟩
  | succ width ih =>
    obtain ⟨bit, rest⟩ := List.cons.inj same
    have parity : a % 2 = b % 2 := by
      have eq : (a % 2 = 1) ↔ (b % 2 = 1) := by
        exact (beq_iff_eq (a := a % 2) (b := 1)).symm.trans
          ((congrArg (· = true) bit).to_iff.trans (beq_iff_eq (a := b % 2) (b := 1)))
      omega
    rw [Nat.pow_succ] at ha hb
    obtain ⟨quotient, tail⟩ := ih (by omega) (by omega) rest
    exact ⟨by omega, tail⟩

def shortKey (n : Nat) (tail : List Bool) : List Bool :=
  if n = 0 then false :: tail
  else true :: (n % 2 == 1) :: shortKey (n / 2) tail
termination_by n

private theorem shortKey_inj {a b : Nat} {xs ys : List Bool}
    (same : shortKey a xs = shortKey b ys) : a = b ∧ xs = ys := by
  by_cases ha : a = 0 <;> by_cases hb : b = 0 <;>
    rw [shortKey.eq_1 (n := a), shortKey.eq_1 (n := b)] at same <;>
    simp only [ha, hb, ite_true, ite_false] at same
  · simp_all
  · exact Bool.noConfusion (List.cons.inj same).1
  · exact Bool.noConfusion (List.cons.inj same).1
  · obtain ⟨bit, rest⟩ := List.cons.inj (List.cons.inj same).2
    obtain ⟨quotient, tail⟩ := shortKey_inj rest
    have parity : a % 2 = b % 2 := by
      have eq : (a % 2 = 1) ↔ (b % 2 = 1) := by
        exact (beq_iff_eq (a := a % 2) (b := 1)).symm.trans
          ((congrArg (· = true) bit).to_iff.trans (beq_iff_eq (a := b % 2) (b := 1)))
      omega
    exact ⟨by omega, tail⟩
termination_by a

def natKey (n : Nat) (tail : List Bool) : List Bool :=
  if n < 2 ^ 32 then false :: shortKey n tail
  else true :: chunkBits (n % 2 ^ 32) 32 (natKey (n / 2 ^ 32) tail)
termination_by n
decreasing_by exact Nat.div_lt_self (by omega) (by decide)

private theorem natKey_inj {a b : Nat} {xs ys : List Bool}
    (same : natKey a xs = natKey b ys) : a = b ∧ xs = ys := by
  by_cases ha : a < 2 ^ 32 <;> by_cases hb : b < 2 ^ 32 <;>
    rw [natKey.eq_1 (n := a), natKey.eq_1 (n := b)] at same <;>
    simp only [ha, hb, ite_true, ite_false] at same
  · exact shortKey_inj (List.cons.inj same).2
  · exact Bool.noConfusion (List.cons.inj same).1
  · exact Bool.noConfusion (List.cons.inj same).1
  · obtain ⟨low, rest⟩ := chunkBits_inj (width := 32)
      (Nat.mod_lt a (by decide)) (Nat.mod_lt b (by decide)) (List.cons.inj same).2
    obtain ⟨high, tail⟩ := natKey_inj rest
    exact ⟨by omega, tail⟩
termination_by a
decreasing_by exact Nat.div_lt_self (by omega) (by decide)

def natKeyM (site : Occurrence) (n : Nat) (tail : List Bool) :
    CheckM { path // path = natKey n tail } := do
  -- `Nat.log2` reads the operand's width, one unit reserved before it runs.
  tick site
  let words := n.log2 / 32 + 1
  chargeCount site words
  if h : n < 2 ^ 32 then
    -- Each bit of the scalar suffix needs at most two list cells.
    chargeCount site (2 * (n.log2 + 1) + 2)
    return ⟨false :: shortKey n tail, by rw [natKey.eq_1, ite_eq_left h]⟩
  else
    -- Modulo and division traverse the wide operand once per word,
    -- with the width reserved before either operation.
    chargeCount site (2 * words + 33)
    let rest ← natKeyM site (n / 2 ^ 32) tail
    return ⟨true :: chunkBits (n % 2 ^ 32) 32 rest.val, by
      rw [rest.property, natKey.eq_1 (n := n), ite_eq_right h]⟩
termination_by n
decreasing_by exact Nat.div_lt_self (by omega) (by decide)

def listKey {α : Type} (encode : α → List Bool → List Bool) :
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

def listKeyM {α : Type} (site : Occurrence)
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

def charKey (c : Char) := natKey c.toNat

private theorem charKey_inj {a b : Char} {xs ys : List Bool}
    (same : charKey a xs = charKey b ys) : a = b ∧ xs = ys :=
  let ⟨codes, tails⟩ := natKey_inj same
  ⟨Char.toNat_inj.mp codes, tails⟩

def textKey (name : ConcreteSpec.Name) (tail : List Bool) : List Bool :=
  listKey charKey name.text.toList tail

def textKeyM (site : Occurrence) (name : ConcreteSpec.Name) (tail : List Bool) :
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

def fnKey (fn : FnId) (tail : List Bool) : List Bool :=
  textKey fn.module.package.name (textKey fn.module.package.version.token
    (listKey textKey fn.module.path (textKey fn.name tail)))

def fnKeyM (site : Occurrence) (fn : FnId) (tail : List Bool) :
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

def slotKey : OccurrenceSlot → List Bool
  | .instruction index => false :: natKey index []
  | .boundary index => true :: false :: natKey index []
  | .trap => [true, true]

private theorem slotKey_inj {a b : OccurrenceSlot} (same : slotKey a = slotKey b) : a = b := by
  cases a <;> cases b <;> simp only [slotKey, List.cons.injEq, Bool.false_eq_true,
    Bool.true_eq_false, false_and, true_and] at same
  all_goals first | contradiction | rfl | exact congrArg _ (natKey_inj same).1

def slotKeyM (site : Occurrence) (slot : OccurrenceSlot) :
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



/-- A prefix code both identifies its value and preserves the appended suffix.
Composing these codes avoids equating distinct identifiers with a shared prefix. -/
structure PathCodec (α : Type) where
  prepend : α → List Bool → List Bool
  injective : ∀ {a b xs ys}, prepend a xs = prepend b ys → a = b ∧ xs = ys
  prependM : (site : Occurrence) → (a : α) → (tail : List Bool) →
    CheckM { encoded // encoded = prepend a tail }

def PathCodec.project {α β : Type} (codec : PathCodec β) (project : α → β)
    (injective : ∀ {a b}, project a = project b → a = b) : PathCodec α where
  prepend a := codec.prepend (project a)
  injective eq :=
    let ⟨value, tail⟩ := codec.injective eq
    ⟨injective value, tail⟩
  prependM site a := codec.prependM site (project a)

def PathCodec.pair {α β : Type} (first : PathCodec α) (second : PathCodec β) :
    PathCodec (α × β) where
  prepend pair tail := first.prepend pair.1 (second.prepend pair.2 tail)
  injective eq :=
    let ⟨left, rest⟩ := first.injective eq
    let ⟨right, tail⟩ := second.injective rest
    ⟨Prod.ext left right, tail⟩
  prependM site pair tail := do
    let right ← second.prependM site pair.2 tail
    let left ← first.prependM site pair.1 right.val
    return ⟨left.val, by rw [left.property, right.property]⟩

def PathCodec.sum {α β : Type} (left : PathCodec α) (right : PathCodec β) :
    PathCodec (Sum α β) where
  prepend
    | .inl a, tail => false :: left.prepend a tail
    | .inr b, tail => true :: right.prepend b tail
  injective := by
    intro a b xs ys h
    cases a <;> cases b
    · obtain ⟨same, tail⟩ := left.injective (List.cons.inj h).2
      exact ⟨congrArg Sum.inl same, tail⟩
    · exact Bool.noConfusion (List.cons.inj h).1
    · exact Bool.noConfusion (List.cons.inj h).1
    · obtain ⟨same, tail⟩ := right.injective (List.cons.inj h).2
      exact ⟨congrArg Sum.inr same, tail⟩
  prependM site
    | .inl a, tail => do
      tick site
      let rest ← left.prependM site a tail
      return ⟨false :: rest.val, by rw [rest.property]⟩
    | .inr b, tail => do
      tick site
      let rest ← right.prependM site b tail
      return ⟨true :: rest.val, by rw [rest.property]⟩

def PathCodec.list {α : Type} (codec : PathCodec α) : PathCodec (List α) :=
  ⟨listKey codec.prepend, listKey_inj codec.injective,
    fun site => listKeyM site codec.prepend (codec.prependM site)⟩

@[instance_reducible] private def PathCodec.complete {α : Type} (codec : PathCodec α) : DistinctKey α :=
  ⟨fun a => codec.prepend a [], fun eq => (codec.injective eq).1,
    fun site a => codec.prependM site a []⟩

def natCodec : PathCodec Nat := ⟨natKey, natKey_inj, natKeyM⟩
def nameCodec : PathCodec ConcreteSpec.Name := ⟨textKey, textKey_inj, textKeyM⟩
def fnCodec : PathCodec FnId := ⟨fnKey, fnKey_inj, fnKeyM⟩

def spanCodec : PathCodec FileSpan :=
  (natCodec.pair (natCodec.pair (natCodec.pair (natCodec.pair natCodec)))).project
    (fun span => (span.file.index, span.startOffset, span.endOffset, span.line, span.col)) (by
      intro a b eq
      obtain ⟨⟨fileA⟩, startA, stopA, lineA, colA⟩ := a
      obtain ⟨⟨fileB⟩, startB, stopB, lineB, colB⟩ := b
      simp_all)

def segmentNameCode : SegmentName → Sum ConcreteSpec.Name (Sum ConcreteSpec.Name Nat)
  | .named name => .inl name
  | .pinned label => .inr (.inl label)
  | .ordinal index => .inr (.inr index)

def segmentCodec : PathCodec KeySegment :=
  (natCodec.pair ((nameCodec.sum (nameCodec.sum natCodec)).project segmentNameCode (by
    intro a b eq
    cases a <;> cases b <;> simp_all [segmentNameCode]))).project
    (fun segment => (segment.kind.ctorIdx, segment.name)) (by
      intro a b eq
      obtain ⟨kindA, nameA⟩ := a
      obtain ⟨kindB, nameB⟩ := b
      have names : nameA = nameB := (Prod.mk.inj eq).2
      subst nameB
      have kinds : kindA.ctorIdx = kindB.ctorIdx := (Prod.mk.inj eq).1
      cases kindA <;> cases kindB <;> first | rfl | contradiction)

def ownerCode : StableOwner → Sum FnId (Sum FnId FnId)
  | .function fn => .inl fn
  | .declaration decl => .inr (.inl ⟨decl.module, decl.name⟩)
  | .constant const => .inr (.inr ⟨const.module, const.name⟩)

def ownerCodec : PathCodec StableOwner :=
  (fnCodec.sum (fnCodec.sum fnCodec)).project ownerCode (by
    intro a b eq
    cases a <;> cases b <;> simp_all [ownerCode]
    · rename_i a b
      cases a
      cases b
      simp_all
    · rename_i a b
      cases a
      cases b
      simp_all)

def originCodec : PathCodec Origin :=
  (natCodec.pair (spanCodec.pair (ownerCodec.pair segmentCodec.list))).project
    (fun origin => (origin.operation.id, origin.lexical, origin.evidenceKey.owner,
      origin.evidenceKey.relative.path)) (by
      intro a b eq
      obtain ⟨⟨siteA⟩, spanA, ownerA, ⟨pathA⟩⟩ := a
      obtain ⟨⟨siteB⟩, spanB, ownerB, ⟨pathB⟩⟩ := b
      simp_all)

instance : DistinctKey Origin := originCodec.complete

private def bindingNodeCode (node : BindingNode) : Sum Bool Nat := by
  cases node with
  | start => exact .inl false
  | failure => exact .inl true
  | block id => exact .inr id.id

instance : DistinctKey BindingNode :=
  (( (natCodec.project (fun b : Bool => b.toNat) (by
      intro a b eq
      cases a <;> cases b <;> simp_all)).sum natCodec).project bindingNodeCode (by
    intro a b eq
    cases a <;> cases b <;> first | rfl | simp_all [bindingNodeCode]
    rename_i a b
    cases a
    cases b
    simp_all <;> rfl)).complete

/-- Binary paths give a deterministic index whose work depends on key size.
A branch examines one key bit, even when many rows have the same prefix. -/
inductive KeyTrie (α : Type) where
  | empty
  | node (value : Option α) (zero one : KeyTrie α)

namespace KeyTrie

variable {α : Type}

def value : KeyTrie α → Option α
  | .empty => none
  | .node value _ _ => value

def child (trie : KeyTrie α) (bit : Bool) : KeyTrie α :=
  match trie with
  | .empty => .empty
  | .node _ zero one => if bit then one else zero

def lookup (trie : KeyTrie α) : List Bool → Option α
  | [] => trie.value
  | bit :: rest => (trie.child bit).lookup rest

private theorem lookup_empty (key : List Bool) :
    (empty : KeyTrie α).lookup key = none := by
  induction key <;> simp [lookup, value, child, *]

def putChild (trie : KeyTrie α) (bit : Bool) (new : KeyTrie α) : KeyTrie α :=
  if bit then .node trie.value (trie.child false) new
  else .node trie.value new (trie.child true)

private theorem putChild_value (trie : KeyTrie α) (bit : Bool) (new : KeyTrie α) :
    (trie.putChild bit new).value = trie.value := by cases bit <;> rfl

private theorem putChild_child (trie : KeyTrie α) (bit query : Bool) (new : KeyTrie α) :
    (trie.putChild bit new).child query = if bit = query then new else trie.child query := by
  cases bit <;> cases query <;> rfl

def find (site : Occurrence) (trie : KeyTrie α) :
    (key : List Bool) → CheckM { found // found = trie.lookup key }
  | [] => do
    tick site
    return ⟨trie.value, rfl⟩
  | bit :: rest => do
    tick site
    let hit ← find site (trie.child bit) rest
    return ⟨hit.val, hit.property⟩

structure Updated (trie : KeyTrie α) (key : List Bool) (value : α) where
  old : Option α
  old_eq : old = trie.lookup key
  result : KeyTrie α
  lookup_eq : ∀ query, result.lookup query = if key = query then some value else trie.lookup query

/-- Insert and return the previous entry in one visit to the key's path. -/
def put (site : Occurrence) (trie : KeyTrie α) (value : α) :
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

/-- A finite map keyed by distinct keys, held in a key trie. A read or a write encodes its key
with the key's metered encoder and visits one trie node per key bit, one tick each. -/
structure KeyMap (κ α : Type) [DistinctKey κ] where
  private trie : KeyTrie α

namespace KeyMap

variable {κ α : Type} [DistinctKey κ]

def empty : KeyMap κ α := ⟨.empty⟩

/-- The value at `key`, the specification of `find`. -/
def get (map : KeyMap κ α) (key : κ) : Option α :=
  map.trie.lookup (DistinctKey.path key)

theorem get_empty (key : κ) : (empty : KeyMap κ α).get key = none :=
  KeyTrie.lookup_empty _

/-- Read the value at `key`. -/
def find (site : Occurrence) (map : KeyMap κ α) (key : κ) :
    CheckM { found // found = map.get key } := do
  let path ← DistinctKey.pathM site key
  let hit ← map.trie.find site path.val
  return ⟨hit.val, by rw [hit.property, path.property]; rfl⟩

/-- Replace the value at `key`. -/
def insert [DecidableEq κ] (site : Occurrence) (map : KeyMap κ α) (key : κ) (value : α) :
    CheckM { result : KeyMap κ α //
      ∀ query, result.get query = if key = query then some value else map.get query } := do
  let path ← DistinctKey.pathM site key
  let updated ← map.trie.put site value path.val
  return ⟨⟨updated.result⟩, fun query => by
    change updated.result.lookup (DistinctKey.path query) = _
    rw [updated.lookup_eq, path.property]
    by_cases same : key = query
    · subst same
      simp
    · have distinct : DistinctKey.path key ≠ DistinctKey.path query :=
        fun eq => same (DistinctKey.path_injective eq)
      simp [distinct, same, get]⟩

end KeyMap

/-- Group values by key, retaining their input order within each group. -/
def bucketValues {κ α : Type} [DecidableEq κ] (rows : List (κ × α)) (key : κ) : List α :=
  (rows.filter fun row => row.1 == key).map Prod.snd

#guard_msgs (drop info) in #print axioms bucketValues.congr_simp

structure KeyBuckets {κ α : Type} [DecidableEq κ] [DistinctKey κ] (rows : List (κ × α)) where
  private trie : KeyTrie (List α)
  private lookup_eq : ∀ key, (trie.lookup (DistinctKey.path key)).getD [] = bucketValues rows key

def KeyBuckets.build {κ α : Type} [DecidableEq κ] [DistinctKey κ] (site : Occurrence) :
    (rows : List (κ × α)) → CheckM (KeyBuckets rows)
  | [] => pure ⟨.empty, fun key => by simp [KeyTrie.lookup_empty, bucketValues]⟩
  | (key, value) :: rows => do
    tick site
    let tail ← KeyBuckets.build site rows
    let path ← DistinctKey.pathM site key
    let old ← tail.trie.find site path.val
    let added ← tail.trie.put site (value :: old.val.getD []) path.val
    return ⟨added.result, fun query => by
      rw [added.lookup_eq]
      by_cases same : key = query
      · subst query
        have previous := old.property.trans (congrArg tail.trie.lookup path.property)
        simp [bucketValues, previous, path.property, tail.lookup_eq]
      · have different : path.val ≠ DistinctKey.path query :=
          fun eq => same (DistinctKey.path_injective (path.property.symm.trans eq))
        simp [bucketValues, same, different, tail.lookup_eq, beq_iff_eq]⟩

def KeyBuckets.find {κ α : Type} [DecidableEq κ] [DistinctKey κ] (site : Occurrence)
    {rows : List (κ × α)} (buckets : KeyBuckets rows) (key : κ) :
    CheckM { result // result = bucketValues rows key } := do
  let path ← DistinctKey.pathM site key
  let hit ← buckets.trie.find site path.val
  return ⟨hit.val.getD [], by rw [hit.property, path.property, buckets.lookup_eq]⟩

/-- A first-match association list indexed by the encodings of its keys. -/
structure TrieIndex {κ α : Type} [DecidableEq κ] [DistinctKey κ] (rows : AList κ α) where
  trie : KeyTrie α
  lookup_eq : ∀ key, trie.lookup (DistinctKey.path key) = AList.lookup rows key

def TrieIndex.buildWith {κ α : Type} [DecidableEq κ] [DistinctKey κ]
    (site : Occurrence) (uniqueRule : Option CheckRule) :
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

def shortTable (site : Occurrence) {α : Type} :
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
    (site : Occurrence) (rule : CheckRule) (rows : AList κ α) :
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

/-- A CFG block table preserves the first match in storage order. -/
abbrev BlockIndex {P I T : Type} (blocks : Array (Block P I T)) :=
  KeyIndex (blocks.toList.map fun b => (b.id, b))

def BlockIndex.build {P I T : Type} (site : Occurrence) (blocks : Array (Block P I T)) :
    CheckM (BlockIndex blocks) := do
  let rows ← meteredArrayRows site blocks
  let keyed ← mapRows site (fun b => (b.id, b)) rows.val
  let table ← KeyIndex.build site keyed.val
  return cast (congrArg (fun entries => KeyIndex entries)
    (keyed.property.trans (congrArg (List.map fun b => (b.id, b)) rows.property))) table

private theorem lookup_block {P I T : Type} (blocks : List (Block P I T)) (id : BlockId) :
    AList.lookup (blocks.map fun b => (b.id, b)) id = blocks.find? (·.id == id) := by
  induction blocks with
  | nil => rfl
  | cons b rest ih =>
    by_cases h : b.id = id
    · simp [AList.lookup, List.find?, h]
    · simp [AList.lookup, List.find?, h, ih, Bool.eq_false_iff.mpr (fun eq => h (eq_of_beq eq))]

def BlockIndex.find {P I T : Type} (site : Occurrence) {blocks : Array (Block P I T)}
    (table : BlockIndex blocks) (id : BlockId) :
    CheckM { result // result = blocks.find? (·.id == id) } := do
  let hit ← KeyIndex.find site table id
  return ⟨hit.val, by rw [hit.property, lookup_block, Array.find?_toList]⟩

/-- Check all keys by following their paths once, retaining list uniqueness
evidence for the checker. -/
def checkDistinctIndexed {α : Type} [DecidableEq α] [DistinctKey α] [EqualityWork α]
    (rule : CheckRule) (site : Occurrence) (keys : List α) : CheckM (PLift keys.Nodup) := do
  let small ← shortTable site 8 keys
  if small.val then
    checkDistinctSmall rule site keys
  else
    let rows ← mapRows site (fun key => (key, ())) keys
    let checked ← TrieIndex.buildWith site (some rule) rows.val
    return ⟨by simpa [rows.property, List.map_map, Function.comp_def] using checked.property rfl⟩


inductive KeyMembers (α : Type) where
  | small (keys : List α) (slots : Nat) (bound : keys.length + slots = 8)
  | paths (table : KeyTrie Unit) (keys : List α)

private def KeyMembers.Has {α : Type} [DistinctKey α] (set : KeyMembers α) (key : α) : Prop :=
  match set with
  | .small keys _ _ => key ∈ keys
  | .paths table _ => table.lookup (DistinctKey.path key) = some ()

private def KeyMembers.keys {α : Type} : KeyMembers α → List α
  | .small keys _ _ | .paths _ keys => keys

structure KeySet {α : Type} [DistinctKey α] (rows : List α) where
  stored : KeyMembers α
  members : ∀ key, stored.Has key ↔ key ∈ rows
  listed : ∀ key, key ∈ stored.keys ↔ key ∈ rows
  unique : stored.keys.Nodup

def KeySet.keys {α : Type} [DistinctKey α] {rows : List α} (set : KeySet rows) : List α :=
  set.stored.keys

theorem KeySet.mem_keys {α : Type} [DistinctKey α] {rows : List α}
    (set : KeySet rows) (key : α) : key ∈ set.keys ↔ key ∈ rows := set.listed key

def KeySet.insert {α : Type} [DecidableEq α] [BEq α] [LawfulBEq α]
    [DistinctKey α] [EqualityWork α] (site : Occurrence) {rows : List α}
    (set : KeySet rows) (key : α) : CheckM (KeySet (key :: rows)) :=
  match saved : set.stored with
  | .small keys slots bound => do
    let hit ← meteredContains site keys key
    have spec (query : α) : query ∈ keys ↔ query ∈ rows := by
      simpa only [saved, KeyMembers.Has] using set.members query
    have keysUnique : keys.Nodup := by
      simpa only [saved, KeyMembers.keys] using set.unique
    if found : hit.val = true then
      have member : key ∈ rows := (spec key).mp
        (List.contains_iff_mem.mp (hit.property.symm.trans found))
      have kept (query : α) : query ∈ keys ↔ query ∈ key :: rows := by
        rw [spec]
        exact ⟨List.mem_cons_of_mem _, fun inside =>
          (List.mem_cons.mp inside).elim (fun same => same.symm ▸ member) id⟩
      return ⟨.small keys slots bound, kept, kept, keysUnique⟩
    else
      have absent : key ∉ keys := fun member =>
        found (hit.property.trans (List.contains_iff_mem.mpr member))
      have unique : (key :: keys).Nodup := List.nodup_cons.mpr ⟨absent, keysUnique⟩
      match left : slots with
      | n + 1 =>
        have fits : (key :: keys).length + n = 8 := by simp [left] at bound ⊢; omega
        have added (query : α) : query ∈ key :: keys ↔ query ∈ key :: rows := by
          simp only [List.mem_cons, spec]
        return ⟨.small (key :: keys) n fits, added, added, unique⟩
      | 0 =>
        let entries ← mapRows site (fun k => (k, ())) (key :: keys)
        let table ← TrieIndex.buildWith site none entries.val
        return ⟨.paths table.val.trie (key :: keys), fun query => by
          change table.val.trie.lookup (DistinctKey.path query) = some () ↔ query ∈ key :: rows
          rw [table.val.lookup_eq, entries.property]
          constructor
          · intro found
            obtain ⟨stored, inside, same⟩ := List.mem_map.mp (AList.lookup_mem found)
            have keyEq := (Prod.mk.inj same).1
            subst stored
            simpa only [List.mem_cons, spec] using inside
          · intro inside
            have entry : (query, ()) ∈ (key :: keys).map (fun k => (k, ())) := by
              apply List.mem_map_of_mem
              simpa only [List.mem_cons, spec] using inside
            obtain ⟨⟨⟩, found⟩ := AList.lookup_isSome_of_mem entry
            exact found,
          fun query => by
            change query ∈ key :: keys ↔ query ∈ key :: rows
            simp only [List.mem_cons, spec], unique⟩
  | .paths trie keys => do
    let path ← DistinctKey.pathM site key
    let inserted ← trie.put site () path.val
    let all := if inserted.old.isSome then keys else key :: keys
    have listed (query : α) : query ∈ all ↔ query ∈ key :: rows := by
      have old : query ∈ keys ↔ query ∈ rows := by
        simpa only [saved, KeyMembers.keys] using set.listed query
      cases previous : inserted.old with
      | none => simp [all, previous, old]
      | some mark =>
        cases mark
        have found := set.members key
        rw [saved, KeyMembers.Has, ← path.property, ← inserted.old_eq, previous] at found
        simp only [all, previous, Option.isSome_some, ite_true, old]
        exact ⟨List.mem_cons_of_mem _, fun inside =>
          (List.mem_cons.mp inside).elim
            (fun same => same.symm ▸ found.mp rfl) id⟩
    have keysUnique : keys.Nodup := by
      simpa only [saved, KeyMembers.keys] using set.unique
    have unique : all.Nodup := by
      cases previous : inserted.old with
      | none =>
        have absent : key ∉ keys := by
          intro member
          have listedKey := set.listed key
          rw [saved, KeyMembers.keys] at listedKey
          have known := (set.members key).mpr (listedKey.mp member)
          rw [saved, KeyMembers.Has, ← path.property, ← inserted.old_eq, previous] at known
          contradiction
        simpa [all, previous] using List.nodup_cons.mpr ⟨absent, keysUnique⟩
      | some _ => simpa [all, previous] using keysUnique
    return ⟨.paths inserted.result all, fun query => by
      have spec := set.members query
      rw [saved, KeyMembers.Has] at spec
      change inserted.result.lookup (DistinctKey.path query) = some () ↔ query ∈ key :: rows
      rw [inserted.lookup_eq, path.property]
      by_cases eq : key = query
      · simp [eq]
      · have different : DistinctKey.path key ≠ DistinctKey.path query :=
          fun same => eq (DistinctKey.path_injective same)
        simp [different, spec, Ne.symm eq], listed, unique⟩

def KeySet.empty {α : Type} [DistinctKey α] : KeySet ([] : List α) :=
  ⟨.small [] 8 rfl, fun _ => Iff.rfl, fun _ => Iff.rfl, .nil⟩

def KeySet.build {α : Type} [DecidableEq α] [BEq α] [LawfulBEq α]
    [DistinctKey α] [EqualityWork α] (site : Occurrence) :
    (rows : List α) → CheckM (KeySet rows)
  | [] => pure KeySet.empty
  | key :: rest => do
    tick site
    let tail ← KeySet.build site rest
    tail.insert site key

def KeySet.contains {α : Type} [DecidableEq α] [BEq α] [LawfulBEq α]
    [DistinctKey α] [EqualityWork α] (site : Occurrence)
    {rows : List α} (set : KeySet rows) (key : α) :
    CheckM { found : Bool // found = rows.contains key } := do
  have characterize (found : Bool) (hit : found = true ↔ set.stored.Has key) :
      found = rows.contains key :=
    Bool.eq_iff_iff.mpr (hit.trans ((set.members key).trans List.contains_iff_mem.symm))
  match saved : set.stored with
  | .small keys _ _ =>
    let hit ← meteredContains site keys key
    return ⟨hit.val, characterize hit.val (by
      rw [saved, KeyMembers.Has, hit.property, List.contains_iff_mem])⟩
  | .paths trie _ =>
    let path ← DistinctKey.pathM site key
    let hit ← trie.find site path.val
    return ⟨hit.val.isSome, characterize hit.val.isSome (by
      rw [saved, KeyMembers.Has, ← (hit.property.trans (congrArg trie.lookup path.property))]
      cases hit.val with
      | none => simp
      | some value => cases value; simp)⟩

def dedupIndexedLoop {α : Type} [DecidableEq α] [BEq α] [LawfulBEq α]
    [DistinctKey α] [EqualityWork α] (site : Occurrence) :
    (rows : List α) → {seen : List α} → KeySet seen →
    CheckM { result : List α // result = List.eraseDupsBy.loop (· == ·) rows seen }
  | [], seen, _ => do
    let result ← reverseRows site seen
    return ⟨result.val, result.property⟩
  | a :: rest, seen, index => do
    tick site
    let hit ← index.contains site a
    match h : hit.val with
    | true =>
      let tail ← dedupIndexedLoop site rest index
      return ⟨tail.val, by
        simp only [tail.property, List.eraseDupsBy.loop, ← List.contains_eq_any_beq,
          ← hit.property, h]⟩
    | false =>
      let added ← index.insert site a
      let tail ← dedupIndexedLoop site rest added
      return ⟨tail.val, by
        simp only [tail.property, List.eraseDupsBy.loop, ← List.contains_eq_any_beq,
          ← hit.property, h]⟩

def dedupIndexed {α : Type} [DecidableEq α] [BEq α] [LawfulBEq α]
    [DistinctKey α] [EqualityWork α] (site : Occurrence) (rows : List α) :
    CheckM { result : List α // result = rows.eraseDups } :=
  dedupIndexedLoop site rows KeySet.empty

def KeySet.requireMember {α : Type} [DecidableEq α] [BEq α] [LawfulBEq α]
    [DistinctKey α] [EqualityWork α] (site : Occurrence) (rule : CheckRule)
    {rows : List α} (set : KeySet rows) (key : α) : CheckM (PLift (key ∈ rows)) :=
  match saved : set.stored with
  | .small keys _ _ => do
    let hit ← meteredContains site keys key
    let accepted ← require rule site (hit.val = true)
    return ⟨(set.members key).mp (by
      rw [saved, KeyMembers.Has]
      exact List.contains_iff_mem.mp (hit.property.symm.trans accepted.down))⟩
  | .paths trie _ => do
    let path ← DistinctKey.pathM site key
    let hit ← trie.find site path.val
    let accepted ← require rule site hit.val.isSome
    return ⟨(set.members key).mp (by
      rw [saved, KeyMembers.Has, ← (hit.property.trans (congrArg trie.lookup path.property))]
      obtain ⟨⟨⟩, found⟩ := Option.isSome_iff_exists.mp accepted.down
      exact found)⟩

-- Equation lemmas realized here, for the modules that use them (ISS-0085).
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingCheck.natKeyM.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingCheck.KeyIndex.small.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingCheck.TrieIndex.mk.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingCheck.KeySet.mk.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingCheck.KeySet.contains.congr_simp

end Concrete.Memory.SSARenamingCheck
