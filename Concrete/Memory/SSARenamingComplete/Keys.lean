import Concrete.Memory.SSARenamingCheck.KeyIndex
import Concrete.Memory.SSARenamingComplete.Work

/-!
# The checker's key tables pass

Encoding a key, and building or reading an index, a set or a bucket table over keys, refuse nothing:
each needs some work and then gives the result its type fixes. Only the uniqueness checks
(`passes_checkDistinctIndexed`, `passes_buildUnique`) and the membership check
(`passes_requireMember`) ask for something, and they pass when it holds.
-/

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

/-! ## Key encodings -/

section Encodings

variable (site : Occurrence) {α β : Type}

theorem passes_natKeyM (n : Nat) (tail : List Bool) : Passes (natKeyM site n tail) := by
  rw [natKeyM]
  refine (passes_tick site).seq fun _ => (passes_chargeCount site _).seq fun _ => ?_
  split
  · exact (passes_chargeCount site _).seq fun _ => .pure trivial
  · exact (passes_chargeCount site _).seq fun _ => (passes_natKeyM (n / 2 ^ 32) tail).seq fun _ => .pure trivial
termination_by n
decreasing_by exact Nat.div_lt_self (by omega) (by decide)

theorem passes_listKeyM {encode : α → List Bool → List Bool}
    {encodeM : (a : α) → (tail : List Bool) → CheckM { path // path = encode a tail }}
    (each : ∀ a tail, Passes (encodeM a tail)) :
    (values : List α) → (tail : List Bool) → Passes (listKeyM site encode encodeM values tail)
  | [], _ => (passes_tick site).seq fun _ => .pure trivial
  | a :: rest, tail => (passes_tick site).seq fun _ => (passes_listKeyM each rest tail).seq fun _ =>
      (each a _).seq fun _ => .pure trivial

theorem passes_textKeyM (name : ConcreteSpec.Name) (tail : List Bool) : Passes (textKeyM site name tail) :=
  ((passes_chargeCount site _).seq fun _ => .pure trivial).seq fun _ =>
    (passes_listKeyM site (fun c => passes_natKeyM site c.toNat) _ tail).seq fun _ => .pure trivial

theorem passes_fnKeyM (fn : FnId) (tail : List Bool) : Passes (fnKeyM site fn tail) :=
  (passes_textKeyM site _ _).seq fun _ => (passes_listKeyM site (passes_textKeyM site) _ _).seq fun _ =>
    (passes_textKeyM site _ _).seq fun _ => (passes_textKeyM site _ _).seq fun _ => .pure trivial

theorem passes_slotKeyM (slot : OccurrenceSlot) : Passes (slotKeyM site slot) := by
  refine (passes_tick site).seq fun _ => ?_
  cases slot with
  | instruction index => exact (passes_natKeyM site index []).seq fun _ => .pure trivial
  | boundary index => exact (passes_tick site).seq fun _ => (passes_natKeyM site index []).seq fun _ => .pure trivial
  | trap => exact (passes_tick site).seq fun _ => .pure trivial

end Encodings

/-- Encoding a key never refuses. -/
class EncodesOnly (κ : Type) [DistinctKey κ] : Prop where
  passes : ∀ site (key : κ), Passes (DistinctKey.pathM site key)

instance : EncodesOnly Nat := ⟨fun site n => passes_natKeyM site n []⟩
instance : EncodesOnly PlaceId := ⟨fun site place => passes_natKeyM site place.id []⟩
instance : EncodesOnly BlockId := ⟨fun site block => passes_natKeyM site block.id []⟩
instance : EncodesOnly FnId := ⟨fun site fn => passes_fnKeyM site fn []⟩
instance : EncodesOnly Occurrence := ⟨fun site occ => (passes_slotKeyM site occ.slot).seq fun _ =>
  (passes_natKeyM site _ _).seq fun _ => (passes_fnKeyM site _ _).seq fun _ => .pure trivial⟩

/-- A codec's encoder never refuses. -/
def PathCodec.Runs {α : Type} (codec : PathCodec α) : Prop := ∀ site a tail, Passes (codec.prependM site a tail)

section Codecs

variable {α β : Type}

theorem PathCodec.Runs.pair {first : PathCodec α} {second : PathCodec β} (left : first.Runs)
    (right : second.Runs) : (first.pair second).Runs :=
  fun site a tail => (right site a.2 tail).seq fun _ => (left site a.1 _).seq fun _ => .pure trivial

theorem PathCodec.Runs.sum {first : PathCodec α} {second : PathCodec β} (left : first.Runs)
    (right : second.Runs) : (first.sum second).Runs
  | site, .inl a, tail => (passes_tick site).seq fun _ => (left site a tail).seq fun _ => .pure trivial
  | site, .inr b, tail => (passes_tick site).seq fun _ => (right site b tail).seq fun _ => .pure trivial

theorem PathCodec.Runs.list {codec : PathCodec α} (runs : codec.Runs) : codec.list.Runs :=
  fun site values tail => passes_listKeyM site (runs site) values tail

theorem runs_natCodec : natCodec.Runs := passes_natKeyM
theorem runs_nameCodec : nameCodec.Runs := passes_textKeyM
theorem runs_fnCodec : fnCodec.Runs := passes_fnKeyM

theorem runs_spanCodec : spanCodec.Runs := fun site _ tail =>
  (runs_natCodec.pair (runs_natCodec.pair (runs_natCodec.pair (runs_natCodec.pair runs_natCodec)))) site _ tail

theorem runs_segmentCodec : segmentCodec.Runs := fun site segment tail =>
  (((runs_nameCodec.sum (runs_nameCodec.sum runs_natCodec)) site (segmentNameCode segment.name) tail).seq fun _ =>
    (runs_natCodec site _ _).seq fun _ => .pure trivial)

theorem runs_ownerCodec : ownerCodec.Runs := fun site owner tail =>
  (runs_fnCodec.sum (runs_fnCodec.sum runs_fnCodec)) site (ownerCode owner) tail

theorem runs_originCodec : originCodec.Runs := fun site _ tail =>
  (runs_natCodec.pair (runs_spanCodec.pair (runs_ownerCodec.pair runs_segmentCodec.list))) site _ tail

end Codecs

instance : EncodesOnly Origin := ⟨fun site origin => runs_originCodec site origin []⟩

instance : EncodesOnly BindingNode := ⟨fun site node => by
  cases node <;> exact (passes_tick site).seq fun _ => (passes_natKeyM site _ _).seq fun _ => .pure trivial⟩

instance : ChargesOnly BindingNode := ⟨fun site node => by
  cases node with
  | block id => exact ChargesOnly.passes site id
  | start | failure => exact .pure trivial⟩

/-! ## Tables -/

section Tables

variable (site : Occurrence) {κ α : Type}

theorem KeyTrie.passes_find : (trie : KeyTrie α) → (key : List Bool) → Passes (trie.find site key)
  | _, [] => (passes_tick site).seq fun _ => .pure trivial
  | trie, bit :: rest => (passes_tick site).seq fun _ => (passes_find (trie.child bit) rest).seq fun _ => .pure trivial

theorem KeyTrie.passes_put (value : α) : (trie : KeyTrie α) → (key : List Bool) → Passes (trie.put site value key)
  | _, [] => (passes_tick site).seq fun _ => .pure trivial
  | trie, bit :: rest => (passes_tick site).seq fun _ => (passes_put value (trie.child bit) rest).seq fun _ =>
      .pure trivial

variable [DecidableEq κ] [DistinctKey κ] [EncodesOnly κ]

theorem passes_buckets : (rows : List (κ × α)) → Passes (KeyBuckets.build site rows)
  | [] => .pure trivial
  | (key, _) :: rows => (passes_tick site).seq fun _ => (passes_buckets rows).seq fun _ =>
      (EncodesOnly.passes site key).seq fun _ => (KeyTrie.passes_find site _ _).seq fun _ =>
      (KeyTrie.passes_put site _ _ _).seq fun _ => .pure trivial

theorem passes_bucketFind {rows : List (κ × α)} (buckets : KeyBuckets rows) (key : κ) :
    Passes (buckets.find site key) :=
  (EncodesOnly.passes site key).seq fun _ => (KeyTrie.passes_find site _ _).seq fun _ => .pure trivial

theorem passes_buildWith (unique : Option CheckRule) :
    (rows : AList κ α) → (unique.isSome → (List.map Prod.fst rows).Nodup) →
    Passes (TrieIndex.buildWith site unique rows)
  | [], _ => .pure trivial
  | (key, value) :: rows, distinct => by
    refine (passes_tick site).seq fun _ => (passes_buildWith unique rows fun h =>
      (List.nodup_cons.mp (distinct h)).2).seq fun rest => (EncodesOnly.passes site key).seq fun path =>
      (KeyTrie.passes_put site _ _ _).seq fun inserted => ?_
    split
    · exact .pure trivial
    · split
      · next prior =>
        rw [inserted.old_eq, path.property, rest.val.lookup_eq] at prior
        exact ((List.nodup_cons.mp (distinct rfl)).1 (List.mem_map.mpr
          ⟨_, AList.lookup_mem prior, rfl⟩)).elim
      · exact .pure trivial

omit [DecidableEq κ] [DistinctKey κ] [EncodesOnly κ] in
theorem passes_shortTable : (limit : Nat) → (rows : List α) → Passes (shortTable site limit rows)
  | 0, [] | _ + 1, [] => .pure trivial
  | 0, _ :: _ => (passes_tick site).seq fun _ => .pure trivial
  | limit + 1, _ :: rest => (passes_tick site).seq fun _ => (passes_shortTable limit rest).seq fun _ => .pure trivial

theorem passes_indexBuild (rows : AList κ α) : Passes (KeyIndex.build site rows) := by
  refine (passes_shortTable site 8 rows).seq fun _ => ?_
  split
  · exact .pure trivial
  · exact (passes_buildWith site none rows nofun).seq fun _ => .pure trivial

variable [EqualityWork κ] [ChargesOnly κ]

theorem passes_buildUnique {rule : CheckRule} {rows : AList κ α} (distinct : (List.map Prod.fst rows).Nodup) :
    Passes (KeyIndex.buildUnique site rule rows) := by
  refine (passes_shortTable site 8 rows).seq fun _ => ?_
  split
  · refine (passes_mapRows site _ rows).seq fun keys => ?_
    exact (passes_checkDistinctSmall site (keys.property.symm ▸ distinct)).seq fun _ => .pure trivial
  · exact (passes_buildWith site (some rule) rows fun _ => distinct).seq fun _ => .pure trivial

theorem passes_indexFind {rows : AList κ α} (index : KeyIndex rows) (key : κ) : Passes (index.find site key) := by
  cases index with
  | small => exact passes_meteredLookup site key rows
  | large table => exact (EncodesOnly.passes site key).seq fun _ => (KeyTrie.passes_find site _ _).seq fun _ => .pure trivial

theorem passes_blockIndex {P I T : Type} (blocks : Array (Block P I T)) : Passes (BlockIndex.build site blocks) :=
  (passes_meteredArrayRows site blocks).seq fun _ => (passes_mapRows site _ _).seq fun _ =>
    (passes_indexBuild site _).seq fun _ => .pure trivial

theorem passes_blockFind {P I T : Type} {blocks : Array (Block P I T)} (table : BlockIndex blocks) (id : BlockId) :
    Passes (table.find site id) :=
  (passes_indexFind site table id).seq fun _ => .pure trivial

theorem passes_checkDistinctIndexed {rule : CheckRule} {keys : List κ} (distinct : keys.Nodup) :
    Passes (checkDistinctIndexed rule site keys) := by
  refine (passes_shortTable site 8 keys).seq fun _ => ?_
  split
  · exact passes_checkDistinctSmall site distinct
  · refine (passes_mapRows site _ keys).seq fun rows => ?_
    refine (passes_buildWith site (some rule) rows.val fun _ => ?_).seq fun _ => .pure trivial
    simpa [rows.property, List.map_map, Function.comp_def] using distinct

variable [BEq κ] [LawfulBEq κ]

theorem passes_setInsert {rows : List κ} (set : KeySet rows) (key : κ) : Passes (set.insert site key) := by
  unfold KeySet.insert
  split
  · refine (passes_meteredContains site _ key).seq fun _ => ?_
    split
    · exact .pure trivial
    · split
      · exact .pure trivial
      · exact (passes_mapRows site _ _).seq fun _ => (passes_buildWith site none _ nofun).seq fun _ => .pure trivial
  · exact (EncodesOnly.passes site key).seq fun _ => (KeyTrie.passes_put site _ _ _).seq fun _ => .pure trivial

theorem passes_setBuild : (rows : List κ) → Passes (KeySet.build site rows)
  | [] => .pure trivial
  | key :: rest => (passes_tick site).seq fun _ => (passes_setBuild rest).seq fun set => passes_setInsert site set key

theorem passes_setContains {rows : List κ} (set : KeySet rows) (key : κ) : Passes (set.contains site key) := by
  unfold KeySet.contains
  split
  · exact (passes_meteredContains site _ key).seq fun _ => .pure trivial
  · exact (EncodesOnly.passes site key).seq fun _ => (KeyTrie.passes_find site _ _).seq fun _ => .pure trivial

theorem passes_dedupIndexedLoop : (rows : List κ) → {seen : List κ} → (set : KeySet seen) →
    Passes (dedupIndexedLoop site rows set)
  | [], _, _ => (passes_reverseRows site _).seq fun _ => .pure trivial
  | a :: rest, _, set => (passes_tick site).seq fun _ => (passes_setContains site set a).seq fun _ => by
    split
    · exact (passes_dedupIndexedLoop rest set).seq fun _ => .pure trivial
    · exact (passes_setInsert site set a).seq fun added => (passes_dedupIndexedLoop rest added).seq fun _ => .pure trivial

theorem passes_dedupIndexed (rows : List κ) : Passes (dedupIndexed site rows) :=
  passes_dedupIndexedLoop site rows KeySet.empty

theorem passes_requireMember {rule : CheckRule} {rows : List κ} (set : KeySet rows) {key : κ} (member : key ∈ rows) :
    Passes (set.requireMember site rule key) := by
  have has := (set.members key).mpr member
  unfold KeySet.requireMember
  split
  · next keys _ _ saved =>
    rw [saved] at has
    exact (passes_meteredContains site keys key).seq fun hit =>
      (passes_require site (hit.property.trans (List.contains_iff_mem.mpr has))).seq fun _ => .pure trivial
  · next trie _ saved =>
    rw [saved] at has
    refine (EncodesOnly.passes site key).seq fun path => (KeyTrie.passes_find site _ _).seq fun hit =>
      (passes_require site ?_).seq fun _ => .pure trivial
    rw [hit.property, path.property]
    exact Option.isSome_iff_exists.mpr ⟨_, has⟩

end Tables

end Concrete.Memory.SSARenamingCheck
