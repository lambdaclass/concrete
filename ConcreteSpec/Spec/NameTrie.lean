import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Work

namespace ConcreteSpec

/-- A persistent binary trie. A key can end at an interior node, so a name
and its proper extensions can all be present. -/
inductive NameTrie (α : Type) where
  | empty
  | node (value : Option α) (zero one : NameTrie α)

namespace NameTrie
variable {α : Type}

/-- Look up a key and count the nodes inspected, including the terminal
or empty node. -/
def lookupWithWork : List Bool → NameTrie α → WorkM (Option α)
  | _, .empty => (WorkM.charge 1).bind fun _ => pure none
  | [], .node value _ _ => (WorkM.charge 1).bind fun _ => pure value
  | bit :: rest, .node _ zero one =>
    (lookupWithWork rest (if bit then one else zero)).bind fun value =>
      (WorkM.charge 1).bind fun _ => pure value

/-- Replace the value at a key and count the nodes visited and rebuilt.
Each branch charges a constant tick for the visit and a tick for the rebuild. -/
def insertWithWork (value : α) : List Bool → NameTrie α → WorkM (NameTrie α)
  | [], .empty => (WorkM.charge 2).bind fun _ => pure (.node (some value) .empty .empty)
  | [], .node _ zero one => (WorkM.charge 2).bind fun _ => pure (.node (some value) zero one)
  | bit :: rest, tree =>
    let (old, zero, one) := match tree with
      | .empty => (none, .empty, .empty)
      | .node old zero one => (old, zero, one)
    if bit then
      (insertWithWork value rest one).bind fun next =>
        (WorkM.charge 2).bind fun _ => pure (.node old zero next)
    else
      (insertWithWork value rest zero).bind fun next =>
        (WorkM.charge 2).bind fun _ => pure (.node old next one)

/-! ### Constant-stack compiled forms

`lookupWithWork` and `insertWithWork` descend once per key bit (eight per byte of a name), and
neither recursive call is a tail call. The compiler runs the forms below in their place
(`@[csimp]`, proved equal, cost included), so a long name does not grow the native stack (audit
2026-12-11 B6, round 3). Each walks the key with the reviewed constant-stack traversal
`WorkM.loop` and charges as it goes, so the code that runs is metered step by step. They come
before every caller, so that each caller's compiled code uses them. -/

private theorem WorkM.eq_of {β : Type} {a b : WorkM β}
    (result : a.result = b.result) (cost : a.cost = b.cost) : a = b := by
  cases a; cases b; cases result; cases cost; rfl

/-- One bit of `lookupWithWork`'s descent: an empty node ends the lookup, an interior node
moves to the child the bit selects. -/
private def lookupStep (tree : NameTrie α) (bit : Bool) (_ : List Bool) :
    WorkM (Sum (Option α) (NameTrie α)) :=
  match tree with
  | .empty => (WorkM.charge 1).bind fun _ => pure (.inl none)
  | .node _ zero one => (WorkM.charge 1).bind fun _ => pure (.inr (if bit then one else zero))

/-- The node a lookup ends at, once the key is consumed. -/
private def lookupDone : NameTrie α → WorkM (Option α)
  | .empty => (WorkM.charge 1).bind fun _ => pure none
  | .node value _ _ => (WorkM.charge 1).bind fun _ => pure value

/-- The compiled form of `lookupWithWork` (`lookupWithWork_eq_tr`). -/
def lookupWithWorkTR (key : List Bool) (tree : NameTrie α) : WorkM (Option α) :=
  WorkM.loop lookupStep lookupDone tree key

@[csimp] theorem lookupWithWork_eq_tr : @lookupWithWork = @lookupWithWorkTR := by
  funext α key tree
  unfold lookupWithWorkTR
  induction key generalizing tree with
  | nil => cases tree <;> rfl
  | cons bit rest ih =>
    rw [WorkM.loop_cons]
    cases tree with
    | empty => rfl
    | node value zero one =>
      apply WorkM.eq_of
      · simp only [lookupWithWork, lookupStep, ← ih, WorkM.bind, WorkM.charge, Pure.pure,
          WorkM.pure]
      · simp only [lookupWithWork, lookupStep, ← ih, WorkM.bind, WorkM.charge, Pure.pure,
          WorkM.pure]
        omega

/-- Reattach a visited path, innermost node first, one tick per frame: each frame is the bit
taken, the node's value and the sibling not taken. -/
private def rebuildStep (tree : NameTrie α) (frame : Bool × Option α × NameTrie α)
    (_ : List (Bool × Option α × NameTrie α)) : WorkM (Sum (NameTrie α) (NameTrie α)) :=
  let (bit, old, sibling) := frame
  (WorkM.charge 1).bind fun _ =>
    pure (.inr (if bit then .node old sibling tree else .node old tree sibling))

private def rebuild (frames : List (Bool × Option α × NameTrie α)) (tree : NameTrie α) :
    WorkM (NameTrie α) :=
  WorkM.loop rebuildStep pure tree frames

/-- One bit of `insertWithWork`'s descent, one tick for the visit; the frame it pushes is
rebuilt, for a second tick, by `rebuild`. -/
private def insertStep (tree : NameTrie α × List (Bool × Option α × NameTrie α)) (bit : Bool)
    (_ : List Bool) :
    WorkM (Sum (NameTrie α) (NameTrie α × List (Bool × Option α × NameTrie α))) :=
  let (tree, frames) := tree
  let (old, zero, one) := match tree with
    | .empty => (none, .empty, .empty)
    | .node old zero one => (old, zero, one)
  (WorkM.charge 1).bind fun _ =>
    pure (.inr (if bit then (one, (true, old, zero) :: frames)
      else (zero, (false, old, one) :: frames)))

/-- The node a key ends at gets the value, then the path is rebuilt. -/
private def insertDone (value : α) (tree : NameTrie α × List (Bool × Option α × NameTrie α)) :
    WorkM (NameTrie α) :=
  let (tree, frames) := tree
  let leaf := match tree with
    | .empty => NameTrie.node (some value) .empty .empty
    | .node _ zero one => .node (some value) zero one
  (WorkM.charge 2).bind fun _ => rebuild frames leaf

private theorem rebuild_cons (frame : Bool × Option α × NameTrie α)
    (frames : List (Bool × Option α × NameTrie α)) (tree : NameTrie α) :
    rebuild (frame :: frames) tree =
      (WorkM.charge 1).bind fun _ =>
        rebuild frames (if frame.1 then .node frame.2.1 frame.2.2 tree
          else .node frame.2.1 tree frame.2.2) := by
  obtain ⟨bit, old, sibling⟩ := frame
  apply WorkM.eq_of <;>
    simp only [rebuild, rebuildStep, WorkM.loop_cons, WorkM.bind, WorkM.charge, Pure.pure,
      WorkM.pure]

/-- Descending with `frames` already pushed is the recursive insert below them, rebuilt by the
frames, at one extra tick per frame. -/
private theorem insertLoop_eq (value : α) (key : List Bool) (tree : NameTrie α)
    (frames : List (Bool × Option α × NameTrie α)) :
    WorkM.loop insertStep (insertDone value) (tree, frames) key =
      (insertWithWork value key tree).bind fun next => rebuild frames next := by
  induction key generalizing tree frames with
  | nil =>
    cases tree <;> apply WorkM.eq_of <;>
      simp only [WorkM.loop_nil, insertDone, insertWithWork, WorkM.bind, WorkM.charge,
        Pure.pure, WorkM.pure, Nat.add_zero]
  | cons bit rest ih =>
    rw [WorkM.loop_cons]
    cases tree <;> cases bit <;> apply WorkM.eq_of <;>
      simp only [insertStep, insertWithWork, ih, rebuild_cons, WorkM.bind, WorkM.charge,
        Pure.pure, WorkM.pure, Nat.add_zero, ite_true, ite_false,
        Bool.false_eq_true] <;> omega

/-- The compiled form of `insertWithWork` (`insertWithWork_eq_tr`). -/
def insertWithWorkTR (value : α) (key : List Bool) (tree : NameTrie α) : WorkM (NameTrie α) :=
  WorkM.loop insertStep (insertDone value) (tree, []) key

@[csimp] theorem insertWithWork_eq_tr : @insertWithWork = @insertWithWorkTR := by
  funext α value key tree
  apply WorkM.eq_of <;>
    simp only [insertWithWorkTR, insertLoop_eq, rebuild, WorkM.loop_nil, WorkM.bind, Pure.pure,
      WorkM.pure, Nat.add_zero]

def lookup (key : List Bool) (tree : NameTrie α) : Option α × Nat :=
  let run := lookupWithWork key tree
  (run.result, run.cost)

def insert (value : α) (key : List Bool) (tree : NameTrie α) : NameTrie α × Nat :=
  let run := insertWithWork value key tree
  (run.result, run.cost)

theorem lookup_work_le (key : List Bool) (tree : NameTrie α) :
    (lookup key tree).2 ≤ key.length + 1 := by
  change (lookupWithWork key tree).cost ≤ _
  induction key generalizing tree with
  | nil => cases tree <;> simp [lookupWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  | cons bit rest ih =>
    cases tree with
    | empty => simp [lookupWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
    | node value zero one => simpa [lookupWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] using ih (if bit then one else zero)

theorem insert_work_eq (value : α) (key : List Bool) (tree : NameTrie α) :
    (insert value key tree).2 = 2 * (key.length + 1) := by
  change (insertWithWork value key tree).cost = _
  induction key generalizing tree with
  | nil => cases tree <;> rfl
  | cons bit rest ih =>
    cases tree <;> cases bit <;> simp [insertWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, ih] <;> omega

theorem lookup_insert (value : α) (key query : List Bool) (tree : NameTrie α) :
    (lookup query (insert value key tree).1).1 =
      if query = key then some value else (lookup query tree).1 := by
  change (lookupWithWork query (insertWithWork value key tree).result).result =
    if query = key then some value else (lookupWithWork query tree).result
  induction key generalizing query tree with
  | nil => cases query with
    | nil => cases tree <;> rfl
    | cons bit rest => cases tree <;> cases bit <;> simp [insertWithWork, lookupWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  | cons bit rest ih =>
    cases query with
    | nil => cases tree <;> cases bit <;> rfl
    | cons head tail =>
      cases tree <;> cases bit <;> cases head <;> simp [insertWithWork, lookupWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, ih]

private def byteBits (c : UInt8) : List Bool :=
  List.ofFn fun i : Fin 8 => c.toNat.testBit i

private theorem byteBits_inj {c d : UInt8} (h : byteBits c = byteBits d) : c = d := by
  apply UInt8.toNat_inj.mp
  apply Nat.eq_of_testBit_eq
  intro i
  by_cases hi : i < 8
  · have e := congrArg (fun l : List Bool => l[i]?) h
    simpa only [byteBits, List.getElem?_ofFn, hi, dite_eq_left, Option.some.injEq] using e
  · have bound (k : UInt8) : k.toNat < 2 ^ i :=
      Nat.lt_of_lt_of_le k.toBitVec.isLt (Nat.pow_le_pow_right (by decide) (by omega))
    rw [Nat.testBit_lt_two_pow (bound c), Nat.testBit_lt_two_pow (bound d)]

def key (name : Name) : List Bool := name.text.toByteArray.data.toList.flatMap byteBits

theorem key_length (name : Name) : (key name).length = 8 * name.text.utf8ByteSize := by
  have length (bytes : List UInt8) : (bytes.flatMap byteBits).length = 8 * bytes.length := by
    induction bytes with
    | nil => rfl
    | cons c cs ih => simp [byteBits, ih]; omega
  rw [key, length, Array.length_toList]
  rfl

private theorem bits_inj {cs ds : List UInt8} (h : cs.flatMap byteBits = ds.flatMap byteBits) :
    cs = ds := by
  induction cs generalizing ds with
  | nil =>
    cases ds with
    | nil => rfl
    | cons d ds =>
      have e := congrArg List.length h
      simp only [List.flatMap_nil, List.flatMap_cons, List.length_nil, List.length_append,
        byteBits, List.length_ofFn] at e
      omega
  | cons c cs ih =>
    cases ds with
    | nil =>
      have e := congrArg List.length h
      simp only [List.flatMap_nil, List.flatMap_cons, List.length_nil, List.length_append,
        byteBits, List.length_ofFn] at e
      omega
    | cons d ds =>
      simp only [List.flatMap_cons] at h
      have e := List.append_inj h (by simp only [byteBits, List.length_ofFn])
      rw [byteBits_inj e.1, ih e.2]

theorem key_inj {s t : Name} : key s = key t ↔ s = t := by
  constructor
  · intro h
    have text : s.text = t.text := by
      apply String.toByteArray_inj.mp
      cases hs : s.text.toByteArray with
      | mk bs =>
        cases ht : t.text.toByteArray with
        | mk bt =>
          simp only [key, hs, ht] at h
          exact congrArg ByteArray.mk (Array.toList_inj.mp (bits_inj h))
    cases s
    cases t
    exact congrArg Name.mk text
  · rintro rfl
    rfl

/-- The membership invariant used by ordered declaration checks. -/
def Represents (tree : NameTrie Unit) (names : List Name) : Prop :=
  ∀ name, (lookup (key name) tree).1.isSome = decide (name ∈ names)

theorem represents_empty : Represents .empty [] := by
  intro name
  unfold key
  cases name.text.toByteArray.data.toList <;> rfl

theorem Represents.insert {tree : NameTrie Unit} {names : List Name} (h : tree.Represents names)
    (name : Name) : (insert () (key name) tree).1.Represents (name :: names) := by
  intro query
  rw [lookup_insert]
  by_cases e : query = name
  · simp [e]
  · simpa [key_inj, List.mem_cons, e] using h query

/-- Encoding a name walks its UTF-8 bytes and emits eight bits per byte. -/
def encode (name : Name) : WorkM (List Bool) := do
  WorkM.charge (25 * name.text.utf8ByteSize)
  return key name

/-- Obtain a lookup result with both the encoding and the trie visits charged. -/
def lookupName (name : Name) (tree : NameTrie α) : WorkM (Option α) := do
  let path ← encode name
  lookupWithWork path tree

def insertName (name : Name) (value : α) (tree : NameTrie α) : WorkM (NameTrie α) := do
  let path ← encode name
  insertWithWork value path tree

theorem lookupName_result (name : Name) (tree : NameTrie α) :
    (lookupName name tree).result = (lookup (key name) tree).1 := rfl

theorem lookupName_cost (name : Name) (tree : NameTrie α) :
    (lookupName name tree).cost = 25 * name.text.utf8ByteSize + (lookup (key name) tree).2 := rfl

theorem insertName_result (name : Name) (value : α) (tree : NameTrie α) :
    (insertName name value tree).result = (insert value (key name) tree).1 := rfl

theorem insertName_cost (name : Name) (value : α) (tree : NameTrie α) :
    (insertName name value tree).cost = 25 * name.text.utf8ByteSize + (insert value (key name) tree).2 := rfl

/-- A declaration's identifier processing allowance: an allowance per UTF-8 byte for
encoding and walking the key, plus a constant per declaration visit. -/
def declarationBudget (name : Name) : Nat :=
  49 * name.text.utf8ByteSize + 4

/-- Encode each name once. Bind charges encoding, lookup, checking and
insertion, including the work already spent on a refused declaration. -/
def indexDeclarationsWork {δ ε : Type} (name : δ → Name) (duplicate : Nat → δ → ε)
    (check : Nat → δ → WorkM (Except ε Unit)) :
    NameTrie Unit → Nat → List δ → WorkM (Except ε (NameTrie Unit))
  | seen, _, [] => pure (.ok seen)
  | seen, i, d :: rest => do
    let path ← encode (name d)
    WorkM.charge 1
    let found ← lookupWithWork path seen
    if found.isSome then
      return .error (duplicate i d)
    else
      match ← check i d with
      | .error issue => return .error issue
      | .ok () =>
        let next ← insertWithWork () path seen
        indexDeclarationsWork name duplicate check next (i + 1) rest

def indexDeclarations {δ ε : Type} (name : δ → Name) (duplicate : Nat → δ → ε)
    (check : Nat → δ → Except ε Unit × Nat) (seen : NameTrie Unit) (i : Nat) (decls : List δ) :
    Except ε (NameTrie Unit) × Nat :=
  let indexed := indexDeclarationsWork name duplicate (fun n d => WorkM.account (check n d)) seen i decls
  (indexed.result, indexed.cost)

theorem indexDeclarations_nil {δ ε : Type} (name : δ → Name) (duplicate : Nat → δ → ε)
    (check : Nat → δ → Except ε Unit × Nat) (seen : NameTrie Unit) (i : Nat) :
    indexDeclarations name duplicate check seen i [] = (.ok seen, 0) := rfl

theorem indexDeclarations_cons {δ ε : Type} (name : δ → Name) (duplicate : Nat → δ → ε)
    (check : Nat → δ → Except ε Unit × Nat) (seen : NameTrie Unit) (i : Nat) (d : δ) (rest : List δ) :
    indexDeclarations name duplicate check seen i (d :: rest) =
    let written := name d
    let path := key written
    let (found, looked) := lookup path seen
    let work := 25 * written.text.utf8ByteSize + 1 + looked
    if found.isSome then (.error (duplicate i d), work)
    else
      match check i d with
      | (.error err, checked) => (.error err, work + checked)
      | (.ok (), checked) =>
        let (next, inserted) := insert () path seen
        let (result, tail) := indexDeclarations name duplicate check next (i + 1) rest
        (result, work + checked + inserted + tail) := by
  simp only [indexDeclarations, indexDeclarationsWork, Bind.bind, Pure.pure, encode,
    WorkM.bind, WorkM.charge, WorkM.pure, WorkM.account, lookup, insert]
  by_cases found : (lookupWithWork (key (name d)) seen).result.isSome = true
  · simp only [found, ↓reduceIte, Nat.add_zero, Nat.add_assoc]
  · cases h : check i d with
    | mk result spent =>
      cases result with
      | error => simp [found, Nat.add_assoc]
      | ok u => cases u; simp [found, Nat.add_assoc]

/-- A caller needing only validation projects away the completed index. -/
def checkDeclarations {δ ε : Type} (name : δ → Name) (duplicate : Nat → δ → ε)
    (check : Nat → δ → Except ε Unit × Nat) (seen : NameTrie Unit) (i : Nat) (decls : List δ) :
    Except ε Unit × Nat :=
  let (result, work) := indexDeclarations name duplicate check seen i decls
  (result.map (fun _ => ()), work)

theorem checkDeclarations_cons {δ ε : Type} (name : δ → Name) (duplicate : Nat → δ → ε)
    (check : Nat → δ → Except ε Unit × Nat) (seen : NameTrie Unit) (i : Nat) (d : δ) (rest : List δ) :
    checkDeclarations name duplicate check seen i (d :: rest) =
      let written := name d
      let path := key written
      let (found, looked) := lookup path seen
      let work := 25 * written.text.utf8ByteSize + 1 + looked
      if found.isSome then (.error (duplicate i d), work)
      else
        match check i d with
        | (.error err, checked) => (.error err, work + checked)
        | (.ok (), checked) =>
          let (next, inserted) := insert () path seen
          let (result, tail) := checkDeclarations name duplicate check next (i + 1) rest
          (result, work + checked + inserted + tail) := by
  simp only [checkDeclarations, indexDeclarations_cons]
  split
  · rfl
  · split <;> rfl

theorem indexDeclarations_represents {δ ε : Type} (name : δ → Name) (duplicate : Nat → δ → ε)
    (check : Nat → δ → Except ε Unit × Nat) (seen : NameTrie Unit) (names : List Name)
    (represents : seen.Represents names) (i : Nat) (decls : List δ) {index : NameTrie Unit}
    (built : (indexDeclarations name duplicate check seen i decls).1 = .ok index) :
    index.Represents (decls.reverse.map name ++ names) := by
  induction decls generalizing seen names i with
  | nil => cases built; simpa using represents
  | cons d rest ih =>
    simp only [indexDeclarations_cons] at built
    split at built
    · contradiction
    · split at built
      · contradiction
      · simpa [List.reverse_cons, List.map_append, List.append_assoc] using
          ih _ _ (represents.insert (name d)) (i + 1) built

theorem indexDeclarations_work_le {δ ε : Type} (name : δ → Name) (duplicate : Nat → δ → ε)
    (check : Nat → δ → Except ε Unit × Nat) (checkBudget : δ → Nat)
    (check_work : ∀ i d, (check i d).2 ≤ checkBudget d)
    (seen : NameTrie Unit) (i : Nat) (decls : List δ) :
    (indexDeclarations name duplicate check seen i decls).2 ≤
      (decls.map fun d => declarationBudget (name d) + checkBudget d).sum := by
  induction decls generalizing seen i with
  | nil => exact Nat.le_refl 0
  | cons d rest ih =>
    have looked := lookup_work_le (key (name d)) seen
    have inserted := insert_work_eq () (key (name d)) seen
    have checked := check_work i d
    have length := key_length (name d)
    simp only [indexDeclarations_cons, List.map_cons, List.sum_cons, declarationBudget]
    split
    · omega
    · cases hc : check i d with
      | mk result work =>
        cases result with
        | error err =>
          simp only [hc] at checked ⊢
          omega
        | ok u =>
          cases u
          simp only [hc] at checked ⊢
          have tail := ih (insert () (key (name d)) seen).1 (i + 1)
          simp only [declarationBudget] at tail
          omega

theorem checkDeclarations_work_le {δ ε : Type} (name : δ → Name) (duplicate : Nat → δ → ε)
    (check : Nat → δ → Except ε Unit × Nat) (checkBudget : δ → Nat)
    (check_work : ∀ i d, (check i d).2 ≤ checkBudget d)
    (seen : NameTrie Unit) (i : Nat) (decls : List δ) :
    (checkDeclarations name duplicate check seen i decls).2 ≤
      (decls.map fun d => declarationBudget (name d) + checkBudget d).sum :=
  indexDeclarations_work_le name duplicate check checkBudget check_work seen i decls

end NameTrie
end ConcreteSpec

-- Realize the traversal equations at their definer for the stage proofs.
#guard_msgs (drop info) in #print axioms ConcreteSpec.NameTrie.indexDeclarations.eq_1
