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

private def bits : Nat → Nat → List Bool
  | 0, _ => []
  | fuel + 1, n => (n % 2 == 1) :: bits fuel (n / 2)

def key (x : Var) : List Bool :=
  bits (x.id + 1).log2 (x.id + 1)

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

def lookup (ctx : IndexedContext) (x : Var) : Option Entry :=
  (NameTrie.lookup (key x) ctx.entries).1

def bind (ctx : IndexedContext) (x : Var) (entry : Entry) : IndexedContext :=
  ⟨(NameTrie.insert entry (key x) ctx.entries).1, x :: ctx.order⟩

def mark (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) : IndexedContext :=
  ⟨(NameTrie.insert (entry.read moved) (key x) ctx.entries).1, ctx.order⟩

/-- Recover the reference context in newest-first order when publishing evidence or
checking the terminator. Statement checks use the index directly. -/
def snapshot (ctx : IndexedContext) : Ctx :=
  ctx.order.filterMap fun x => (ctx.lookup x).map (x, ·)

end IndexedContext
end ConcreteSpec

-- Realize the executable equations in their defining module.
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.bind.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.empty.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.lookup.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.mark.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.snapshot.eq_1
