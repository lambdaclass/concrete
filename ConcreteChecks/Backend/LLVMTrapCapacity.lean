import Concrete.Backend.ValidateEmit
import Concrete.Driver.Registry

/-!
# The LLVM trap capacity on the registered route (audit 2026-12-11, B1)

On 1ccd0d32 the registered production LLVM emitter accepted a well-formed BIR with
`2 ^ 32 - 255` trap sites and printed its trap at slot `2 ^ 32 - 256` as `ret i32 0`, an ordinary
exit 0: the trap word `256 + slot` wraps modulo `2 ^ 32`. The registered emit stage now refuses
any BIR with more than `LCBInput.trapCapacity` sites on LLVM, as it does on LCB.

* `wrap_refused`: the BIR shape of the audit's counterexample, for every site count above the
  capacity, is refused by the production bundle's emit stage with the capacity refusal. On
  1ccd0d32 this statement is false (the stage returned `.ok`).
* `small_emits`: the same shape with one site still emits.

The sites are `Array.replicate n entry` for a symbolic `n`, so no array of that size is built.
-/

namespace ConcreteChecks.LLVMTrapCapacity

open Concrete Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

private abbrev low : LoweringLanguage (sliceLanguage slice0).operands.Ty := sliceLoweringLanguage slice0
private abbrev prof : Profile := ⟨.llvm, .x86_64Linux, 1024, 8388608, 64000000⟩

private def mainFn : FnId := ⟨⟨⟨⟨"p"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by decide⟩, ⟨"main"⟩⟩

private def project : Project := Project.singleton mainSourcePath (SourceText.ofBytes [97])

private def entry : TrapEntry :=
  ⟨.overflow, ⟨⟨0⟩, ⟨⟨0⟩, 0, 1, 1, 1⟩, ⟨.function mainFn, ⟨[]⟩⟩⟩⟩

/-- One block that traps at `slot`, with `n` copies of one trap site. -/
private def trapBIR (slot : Nat) (n : Nat) : BIR low prof :=
  { project
    entry := mainFn
    signatures := [(mainFn, ⟨[], some (.scalar (.int .u8))⟩)]
    functions := [(mainFn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .trap ⟨slot⟩, []⟩]⟩)]
    layouts := []
    sites := Array.replicate n entry
    mutableLocals := []
    declarations := [] }

/-- Above the capacity the registered emit stage refuses, whatever the site count. -/
theorem wrap_refused (n : Nat) (above : LCBInput.trapCapacity < n) :
    (registry (Driver.production prof)).emit.run (trapBIR (2 ^ 32 - 256) n) =
      .error (.resource (LCBInput.trapCapacityRefusal n)) := by
  have size : (trapBIR (2 ^ 32 - 256) n).sites.size = n := Array.size_replicate
  have refused := Backend.ValidateEmit.emitGuarded_llvm_capacity (language := sliceLanguage slice0)
    (Driver.production prof).emit (trapBIR (2 ^ 32 - 256) n) (size ▸ above)
  rw [size] at refused
  exact refused

/-- Within the capacity the same shape emits. -/
theorem small_emits :
    ((registry (Driver.production prof)).emit.run (trapBIR 0 1)).toBool = true := by
  decide +kernel

end ConcreteChecks.LLVMTrapCapacity
