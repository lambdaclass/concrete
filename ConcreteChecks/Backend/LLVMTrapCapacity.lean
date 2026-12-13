import Concrete.Backend.ValidateEmit
import Concrete.Driver.Registry

/-!
# The LLVM trap capacity on the registered route (audit 2026-12-11, B1)

On 1ccd0d32 the registered production LLVM emitter accepted a well-formed BIR with
`2 ^ 32 - 255` trap sites and printed its trap at slot `2 ^ 32 - 256` as `ret i32 0`, an ordinary
exit 0: the trap word `256 + slot` wraps modulo `2 ^ 32`. The registered emit stage now refuses
any BIR with more than `LCBInput.trapCapacity` sites on LLVM, as it does on LCB.

Both controls take their BIR from the producer: the registered unchecked LLVM route on
`tests/slice0/overflow.con` (`Driver.carriers`, the kernel evaluating it with the parser run from
the certified sparse engine), whose `200 + 100` lowers to one overflow trap site.

* `small_emits`: that BIR has one site, and the production bundle's emit stage accepts it.
* `wrap_refused`: that BIR with its sites replaced by `n` copies of any site, for every `n` above
  the capacity, is refused by the same emit stage with the capacity refusal. Only the site count
  changes, and it is symbolic, so no array of that size is built.
-/

namespace ConcreteChecks.LLVMTrapCapacity

open Concrete Concrete.Interfaces
open ConcreteSpec.StageInterface

private abbrev prof : Profile := ⟨.llvm, .x86_64Linux, 1024, 8388608, 64000000⟩

/-- `tests/slice0/overflow.con`, byte for byte. -/
def overflowText : String := "fn main() -> u8 { return 200 + 100; }\n"

@[irreducible] def overflowInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/overflow.con" overflowText.toUTF8).toOption.get (by decide +kernel)

/-- The registered unchecked LLVM run of `overflow.con` gives carriers whose BIR has one trap site,
and the registered emit stage accepts that BIR. -/
theorem small_emits :
    ∃ c, Driver.carriers (Driver.production prof) .unchecked overflowInput.stageSource = .ok c ∧
      c.bir.sites.size = 1 ∧ ((registry (Driver.production prof)).emit.run c.bir).toBool = true := by
  have evaluated : Driver.KernelEval.carriersTest (Driver.production prof) .unchecked
      overflowInput.stageSource (fun c => c.bir.sites.size == 1 &&
        ((registry (Driver.production prof)).emit.run c.bir).toBool) = true := by
    unfold overflowInput; decide +kernel
  obtain ⟨c, ran, test⟩ := Driver.KernelEval.carriers_of_test evaluated
  rw [Bool.and_eq_true, beq_iff_eq] at test
  exact ⟨c, ran, test.1, test.2⟩

/-- Above the capacity the registered emit stage refuses that BIR, whatever its sites and their
number. -/
theorem wrap_refused :
    ∃ c, Driver.carriers (Driver.production prof) .unchecked overflowInput.stageSource = .ok c ∧
      ∀ (site : TrapEntry) (n : Nat), LCBInput.trapCapacity < n →
        (registry (Driver.production prof)).emit.run { c.bir with sites := Array.replicate n site } =
          .error (.resource (LCBInput.trapCapacityRefusal n)) := by
  obtain ⟨c, ran, -⟩ := small_emits
  refine ⟨c, ran, fun site n above => ?_⟩
  let mutated : BIR _ prof := { c.bir with sites := Array.replicate n site }
  have size : mutated.sites.size = n := Array.size_replicate
  have refused := Backend.ValidateEmit.emitGuarded_llvm_capacity (language := sliceLanguage slice0)
    (Driver.production prof).emit mutated (by rw [size]; exact above)
  rw [size] at refused
  exact refused

end ConcreteChecks.LLVMTrapCapacity
