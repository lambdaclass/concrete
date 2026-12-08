import ConcreteSpec.Spec.NameTrie
import ConcreteSpec.Spec.Slice1Ownership

namespace ConcreteSpec
open Core (AList)

/-- The Core checker indexes numeric binding identities and retains their insertion order
separately. Updating an entry leaves that order intact. -/
structure IndexedContext where
  private mk ::
  entries : NameTrie Entry
  order : List Var

namespace IndexedContext

private def widthCharge (width : Nat) : Nat :=
  width + width + width + width

private theorem widthCharge_eq (width : Nat) : widthCharge width = 4 * width := by
  unfold widthCharge
  omega

private def bitsWithWork : Nat → Nat → List Bool × Nat
  | 0, _ => ([], 1)
  | fuel + 1, n =>
    let tail := bitsWithWork fuel (n / 2)
    ((n % 2 == 1) :: tail.1, tail.2 + widthCharge (fuel + 1))

private def bits (fuel n : Nat) : List Bool := (bitsWithWork fuel n).1

/-- Encode the low bits of the positive identity once. At each iteration the
halved numeral's bit width is one less, and bounds its small-divisor arithmetic. -/
private def keyWithWork (x : Var) : List Bool × Nat :=
  let positive := x.id + 1
  let lowBits := positive.log2
  let encoded := bitsWithWork lowBits positive
  (encoded.1, encoded.2 + widthCharge (lowBits + 1))

def key (x : Var) : List Bool := (keyWithWork x).1

def keyBudget (x : Var) : Nat := (keyWithWork x).2

private theorem bits_length (fuel n : Nat) : (bits fuel n).length = fuel := by
  induction fuel generalizing n with
  | zero => rfl
  | succ fuel ih =>
    change (bits fuel (n / 2)).length + 1 = fuel + 1
    rw [ih]

private theorem bits_work_le (fuel n : Nat) :
    (bitsWithWork fuel n).2 ≤ 4 * fuel * fuel + 1 := by
  induction fuel generalizing n with
  | zero => exact Nat.le_refl 1
  | succ fuel ih =>
    have tail := ih (n / 2)
    change (bitsWithWork fuel (n / 2)).2 + widthCharge (fuel + 1) ≤ _
    rw [widthCharge_eq, Nat.mul_succ 4 fuel, Nat.add_mul, Nat.mul_succ (4 * fuel) fuel, Nat.mul_succ 4 fuel]
    omega

theorem key_length (x : Var) : (key x).length = (x.id + 1).log2 :=
  bits_length _ _

theorem keyBudget_work_le (x : Var) :
    keyBudget x ≤ 4 * ((x.id + 1).log2 + 1) * ((x.id + 1).log2 + 1) + 1 := by
  generalize widthEq : (x.id + 1).log2 = fuel
  have work := bits_work_le fuel (x.id + 1)
  unfold keyBudget keyWithWork
  simp only [widthEq, widthCharge_eq]
  rw [Nat.mul_succ 4 fuel, Nat.add_mul, Nat.mul_succ (4 * fuel) fuel]
  omega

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

private theorem decode_key (x : Var) : decode (key x) = x.id + 1 :=
  decode_bits _ _ (Nat.log2_self_le (by omega)) Nat.lt_log2_self

theorem key_inj {x y : Var} : key x = key y ↔ x = y := by
  constructor
  · intro same
    have ids := congrArg decode same
    rw [decode_key, decode_key] at ids
    cases x; cases y
    exact congrArg Var.mk (Nat.succ.inj ids)
  · rintro rfl
    rfl

def empty : IndexedContext := ⟨.empty, []⟩

def lookupWithWork (ctx : IndexedContext) (x : Var) : Option Entry × Nat :=
  let encoded := keyWithWork x
  let found := NameTrie.lookup encoded.1 ctx.entries
  (found.1, encoded.2 + found.2)

def bindWithWork (ctx : IndexedContext) (x : Var) (entry : Entry) : IndexedContext × Nat :=
  let encoded := keyWithWork x
  let inserted := NameTrie.insert entry encoded.1 ctx.entries
  (⟨inserted.1, x :: ctx.order⟩, encoded.2 + inserted.2 + 1)

def markWithWork (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) :
    IndexedContext × Nat :=
  let encoded := keyWithWork x
  let inserted := NameTrie.insert (entry.read moved) encoded.1 ctx.entries
  (⟨inserted.1, ctx.order⟩, encoded.2 + inserted.2 + 1)

def lookup (ctx : IndexedContext) (x : Var) : Option Entry :=
  (ctx.lookupWithWork x).1

def bind (ctx : IndexedContext) (x : Var) (entry : Entry) : IndexedContext :=
  (ctx.bindWithWork x entry).1

def mark (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) : IndexedContext :=
  (ctx.markWithWork x moved entry).1

theorem bind_order (ctx : IndexedContext) (x : Var) (entry : Entry) :
    (ctx.bind x entry).order = x :: ctx.order := rfl

theorem mark_order (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) :
    (ctx.mark x moved entry).order = ctx.order := rfl

theorem lookup_empty (x : Var) : empty.lookup x = none := by
  change (NameTrie.lookup (key x) .empty).1 = none
  cases key x <;> rfl

theorem lookup_bind (ctx : IndexedContext) (x q : Var) (entry : Entry) :
    (ctx.bind x entry).lookup q = if q = x then some entry else ctx.lookup q := by
  change (NameTrie.lookup (key q) (NameTrie.insert entry (key x) ctx.entries).1).1 = _
  simp only [NameTrie.lookup_insert, key_inj]
  rfl

theorem lookup_mark (ctx : IndexedContext) (x q : Var) (moved : Bool) (entry : Entry) :
    (ctx.mark x moved entry).lookup q =
      if q = x then some (entry.read moved) else ctx.lookup q := by
  change (NameTrie.lookup (key q) (NameTrie.insert (entry.read moved) (key x) ctx.entries).1).1 = _
  simp only [NameTrie.lookup_insert, key_inj]
  rfl

theorem lookupWithWork_result (ctx : IndexedContext) (x : Var) :
    (ctx.lookupWithWork x).1 = ctx.lookup x := rfl

theorem bindWithWork_result (ctx : IndexedContext) (x : Var) (entry : Entry) :
    (ctx.bindWithWork x entry).1 = ctx.bind x entry := rfl

theorem markWithWork_result (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) :
    (ctx.markWithWork x moved entry).1 = ctx.mark x moved entry := rfl

theorem lookupWithWork_bound (ctx : IndexedContext) (x : Var) :
    (ctx.lookupWithWork x).2 ≤ keyBudget x + (key x).length + 1 := by
  have probes := NameTrie.lookup_work_le (key x) ctx.entries
  change keyBudget x + (NameTrie.lookup (key x) ctx.entries).2 ≤ _
  omega

theorem bindWithWork_cost (ctx : IndexedContext) (x : Var) (entry : Entry) :
    (ctx.bindWithWork x entry).2 = keyBudget x + 2 * ((key x).length + 1) + 1 := by
  change keyBudget x + (NameTrie.insert entry (key x) ctx.entries).2 + 1 = _
  rw [NameTrie.insert_work_eq]

theorem markWithWork_cost (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) :
    (ctx.markWithWork x moved entry).2 = keyBudget x + 2 * ((key x).length + 1) + 1 := by
  change keyBudget x + (NameTrie.insert (entry.read moved) (key x) ctx.entries).2 + 1 = _
  rw [NameTrie.insert_work_eq]


/-- Charge the visit and reserve one tick for each row's final reversal. -/
private def snapshotRowsWithWork (ctx : IndexedContext) :
    List Var → Ctx → Nat → Ctx × Nat
  | [], reversed, work => (reversed.reverse, work)
  | x :: rest, reversed, work =>
    let found := ctx.lookupWithWork x
    let next := match found.1 with
      | some entry => (x, entry) :: reversed
      | none => reversed
    snapshotRowsWithWork ctx rest next (work + found.2 + 2)

def snapshotWithWork (ctx : IndexedContext) : Ctx × Nat :=
  snapshotRowsWithWork ctx ctx.order [] 0

/-- Recover the reference context in newest-first order for finishing checks
and discharge issuance. -/
def snapshot (ctx : IndexedContext) : Ctx := ctx.snapshotWithWork.1

private theorem snapshotRows_result (ctx : IndexedContext) (rows : List Var)
    (reversed : Ctx) (work : Nat) :
    (snapshotRowsWithWork ctx rows reversed work).1 =
      reversed.reverse ++ rows.filterMap (fun x => (ctx.lookup x).map (x, ·)) := by
  induction rows generalizing reversed work with
  | nil => simp [snapshotRowsWithWork]
  | cons x rest ih =>
    simp only [snapshotRowsWithWork, lookupWithWork_result, ih, List.filterMap_cons]
    cases ctx.lookup x <;> simp [List.reverse_cons, List.append_assoc]

theorem snapshot_eq (ctx : IndexedContext) :
    ctx.snapshot = ctx.order.filterMap (fun x => (ctx.lookup x).map (x, ·)) := by
  simp [snapshot, snapshotWithWork, snapshotRows_result]

/-- The allowance is a number computed from the indexed identities. -/
def snapshotBudget : List Var → Nat
  | [] => 0
  | x :: rest => keyBudget x + (key x).length + 3 + snapshotBudget rest

private theorem snapshotRows_bound (ctx : IndexedContext) (rows : List Var)
    (reversed : Ctx) (work : Nat) :
    (snapshotRowsWithWork ctx rows reversed work).2 ≤
      work + snapshotBudget rows := by
  induction rows generalizing reversed work with
  | nil => simp [snapshotRowsWithWork, snapshotBudget]
  | cons x rest ih =>
    have head := lookupWithWork_bound ctx x
    simp only [snapshotRowsWithWork, snapshotBudget]
    exact Nat.le_trans (ih _ _) (by omega)

theorem snapshotWithWork_bound (ctx : IndexedContext) :
    ctx.snapshotWithWork.2 ≤ snapshotBudget ctx.order := by
  simpa [snapshotWithWork] using snapshotRows_bound ctx ctx.order [] 0

end IndexedContext
end ConcreteSpec

-- Realize the executable equations in their defining module.
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.bind.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.empty.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.lookup.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.mark.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.snapshot.eq_1
