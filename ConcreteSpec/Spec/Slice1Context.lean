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

/-- Reference order: low bits first, omitting the leading one. -/
private def bits : Nat → Nat → List Bool
  | 0, _ => []
  | fuel + 1, n => (n % 2 == 1) :: bits fuel (n / 2)

/-- Walk the fixed-width indices backwards so that cons produces the original
least-significant-bit first order. The metering model counts indexed bit queries. -/
private def bitsWork (n : Nat) : Nat → WorkM (List Bool) → WorkM (List Bool)
  | 0, acc => acc
  | fuel + 1, acc =>
    let next := WorkM.bind acc fun rows =>
      WorkM.bind (WorkM.charge 4) fun _ => pure (n.testBit fuel :: rows)
    bitsWork n fuel next

private theorem bits_succ (fuel n : Nat) :
    bits (fuel + 1) n = bits fuel n ++ [n.testBit fuel] := by
  induction fuel generalizing n with
  | zero =>
    simp only [bits, List.nil_append, Nat.testBit_zero]
    congr 1
  | succ fuel ih =>
    change (n % 2 == 1) :: bits (fuel + 1) (n / 2) =
      ((n % 2 == 1) :: bits fuel (n / 2)) ++ [n.testBit (fuel + 1)]
    rw [← Nat.testBit_div_two, List.cons_append, ← ih (n / 2)]

private theorem bitsWork_result (n fuel : Nat) (acc : WorkM (List Bool)) :
    (bitsWork n fuel acc).result = bits fuel n ++ acc.result := by
  induction fuel generalizing acc with
  | zero => rfl
  | succ fuel ih =>
    simp only [bitsWork, ih, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, bits_succ,
      List.append_assoc, List.singleton_append]

private theorem bitsWork_cost (n fuel : Nat) (acc : WorkM (List Bool)) :
    (bitsWork n fuel acc).cost = acc.cost + 4 * fuel := by
  induction fuel generalizing acc with
  | zero => simp [bitsWork]
  | succ fuel ih =>
    simp only [bitsWork, ih, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, Nat.mul_succ]
    omega

private def keyWork (x : Var) : WorkM (List Bool) :=
  let positive := x.id + 1
  let lowBits := positive.log2
  let setup := WorkM.bind (WorkM.charge (4 + lowBits + lowBits + lowBits + lowBits + 1))
    fun _ => pure []
  bitsWork positive lowBits setup

def key (x : Var) : List Bool := (keyWork x).result

def keyBudget (x : Var) : Nat := (keyWork x).cost

theorem key_eq_bits (x : Var) : key x = bits (x.id + 1).log2 (x.id + 1) := by
  simp [key, keyWork, bitsWork_result, WorkM.bind, Pure.pure, WorkM.pure]

private theorem bits_length (fuel n : Nat) : (bits fuel n).length = fuel := by
  induction fuel generalizing n with
  | zero => rfl
  | succ fuel ih =>
    change (bits fuel (n / 2)).length + 1 = fuel + 1
    rw [ih]

theorem key_length (x : Var) : (key x).length = (x.id + 1).log2 := by
  rw [key_eq_bits, bits_length]

theorem keyBudget_work_eq (x : Var) :
    keyBudget x = 8 * (x.id + 1).log2 + 5 := by
  simp only [keyBudget, keyWork, bitsWork_cost, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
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
  key_eq_bits x ▸ decode_bits _ _ (Nat.log2_self_le (by omega)) Nat.lt_log2_self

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

def lookupWithWork (ctx : IndexedContext) (x : Var) : WorkM (Option Entry) :=
  WorkM.bind (keyWork x) fun encoded =>
    WorkM.account (NameTrie.lookup encoded ctx.entries)

def bindWithWork (ctx : IndexedContext) (x : Var) (entry : Entry) : WorkM IndexedContext :=
  WorkM.bind (keyWork x) fun encoded =>
    WorkM.bind (WorkM.account (NameTrie.insert entry encoded ctx.entries)) fun entries =>
      WorkM.bind (WorkM.charge 1) fun _ => pure ⟨entries, x :: ctx.order⟩

def markWithWork (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) :
    WorkM IndexedContext :=
  WorkM.bind (keyWork x) fun encoded =>
    WorkM.bind (WorkM.account (NameTrie.insert (entry.read moved) encoded ctx.entries)) fun entries =>
      WorkM.bind (WorkM.charge 1) fun _ => pure ⟨entries, ctx.order⟩

def lookup (ctx : IndexedContext) (x : Var) : Option Entry :=
  (ctx.lookupWithWork x).result

def bind (ctx : IndexedContext) (x : Var) (entry : Entry) : IndexedContext :=
  (ctx.bindWithWork x entry).result

def mark (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) : IndexedContext :=
  (ctx.markWithWork x moved entry).result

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
    (ctx.lookupWithWork x).result = ctx.lookup x := rfl

theorem bindWithWork_result (ctx : IndexedContext) (x : Var) (entry : Entry) :
    (ctx.bindWithWork x entry).result = ctx.bind x entry := rfl

theorem markWithWork_result (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) :
    (ctx.markWithWork x moved entry).result = ctx.mark x moved entry := rfl

theorem lookupWithWork_bound (ctx : IndexedContext) (x : Var) :
    (ctx.lookupWithWork x).cost ≤ keyBudget x + (key x).length + 1 := by
  have probes := NameTrie.lookup_work_le (key x) ctx.entries
  change keyBudget x + (NameTrie.lookup (key x) ctx.entries).2 ≤ _
  omega

/-- Before the first binding, a novelty check charges the encoder and one empty
trie probe, even at the upper end of each identity width. -/
theorem lookup_empty_power_cost (width : Nat) :
    (empty.lookupWithWork ⟨2 ^ width - 1⟩).cost = 8 * width + 6 := by
  have positive : 1 ≤ 2 ^ width := Nat.two_pow_pos width
  have id : 2 ^ width - 1 + 1 = 2 ^ width := by omega
  have probe (encoded : List Bool) : (NameTrie.lookup (α := Entry) encoded .empty).2 = 1 := by
    cases encoded <;> rfl
  change keyBudget ⟨2 ^ width - 1⟩ + (NameTrie.lookup (key ⟨2 ^ width - 1⟩) .empty).2 = _
  rw [probe, keyBudget_work_eq]
  change 8 * (2 ^ width - 1 + 1).log2 + 5 + 1 = _
  rw [id, Nat.log2_two_pow]

theorem bindWithWork_cost (ctx : IndexedContext) (x : Var) (entry : Entry) :
    (ctx.bindWithWork x entry).cost = keyBudget x + 2 * ((key x).length + 1) + 1 := by
  change keyBudget x + ((NameTrie.insert entry (key x) ctx.entries).2 + (1 + 0)) = _
  rw [NameTrie.insert_work_eq]
  omega

theorem markWithWork_cost (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) :
    (ctx.markWithWork x moved entry).cost = keyBudget x + 2 * ((key x).length + 1) + 1 := by
  change keyBudget x + ((NameTrie.insert (entry.read moved) (key x) ctx.entries).2 + (1 + 0)) = _
  rw [NameTrie.insert_work_eq]
  omega


/-- Charge each lookup and visit. The terminal reversal charges the emitted rows. -/
private def snapshotRowWork (ctx : IndexedContext) (x : Var) (acc : WorkM Ctx) : WorkM Ctx :=
  WorkM.bind acc fun reversed =>
    WorkM.bind (ctx.lookupWithWork x) fun found =>
      WorkM.bind (WorkM.charge 1) fun _ =>
        pure (match found with
          | some entry => (x, entry) :: reversed
          | none => reversed)

private def snapshotRowsWithWork (ctx : IndexedContext) :
    List Var → WorkM Ctx → WorkM Ctx
  | [], acc => WorkM.bind acc WorkM.reverse
  | x :: rest, acc => snapshotRowsWithWork ctx rest (snapshotRowWork ctx x acc)

def snapshotWithWork (ctx : IndexedContext) : WorkM Ctx :=
  snapshotRowsWithWork ctx ctx.order (pure [])

/-- Recover the reference context in newest-first order for finishing checks
and discharge issuance. -/
def snapshot (ctx : IndexedContext) : Ctx := ctx.snapshotWithWork.result

private theorem snapshotRows_result (ctx : IndexedContext) (rows : List Var) (acc : WorkM Ctx) :
    (snapshotRowsWithWork ctx rows acc).result =
      acc.result.reverse ++ rows.filterMap (fun x => (ctx.lookup x).map (x, ·)) := by
  induction rows generalizing acc with
  | nil => simp [snapshotRowsWithWork, WorkM.bind]
  | cons x rest ih =>
    simp only [snapshotRowsWithWork, ih, snapshotRowWork, WorkM.bind, WorkM.charge,
      Pure.pure, WorkM.pure, lookupWithWork_result, List.filterMap_cons]
    cases ctx.lookup x <;> simp [List.reverse_cons, List.append_assoc]

theorem snapshot_eq (ctx : IndexedContext) :
    ctx.snapshot = ctx.order.filterMap (fun x => (ctx.lookup x).map (x, ·)) := by
  simp [snapshot, snapshotWithWork, snapshotRows_result, Pure.pure, WorkM.pure]

/-- The allowance is a number computed from the indexed identities. -/
def snapshotBudget : List Var → Nat
  | [] => 0
  | x :: rest => keyBudget x + (key x).length + 3 + snapshotBudget rest

private theorem snapshotRows_bound (ctx : IndexedContext) (rows : List Var) (acc : WorkM Ctx) :
    (snapshotRowsWithWork ctx rows acc).cost ≤
      acc.cost + acc.result.length + snapshotBudget rows := by
  induction rows generalizing acc with
  | nil => simp [snapshotRowsWithWork, snapshotBudget, WorkM.bind]
  | cons x rest ih =>
    have head := lookupWithWork_bound ctx x
    simp only [snapshotRowsWithWork, snapshotBudget]
    apply Nat.le_trans (ih _)
    simp only [snapshotRowWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
    cases (ctx.lookupWithWork x).result <;> simp only [List.length_cons] <;> omega

theorem snapshotWithWork_bound (ctx : IndexedContext) :
    ctx.snapshotWithWork.cost ≤ snapshotBudget ctx.order := by
  simpa [snapshotWithWork, Pure.pure, WorkM.pure] using snapshotRows_bound ctx ctx.order (pure [])

end IndexedContext
end ConcreteSpec

-- Realize the executable equations in their defining module.
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.bind.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.empty.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.lookup.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.mark.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.snapshot.eq_1
