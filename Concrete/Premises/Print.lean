import Concrete.Backend.ValidateEmit

/-!
# The registered printer premise

`P_registered_print` is the catalog's printer proposition (`P_print`) on the exact successful
output of a bundle's registered LLVM edge. It sits below `Concrete.Slice0EndToEnd`, whose LLVM
chain witnesses are conditional on it, and below the premise report.
-/

namespace Concrete.Premises

open Interfaces ConcreteSpec.StageInterface

/-- The frozen printer premise on the exact successful output of the LLVM edge. -/
def P_registered_print {slice : Slice} {target : Backend.LCB.Target}
    {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice ⟨.llvm, target, maxSlots, maxStack, maxWork⟩) : Prop :=
  ∀ bir output, Interfaces.BIR.WF (language := sliceLanguage slice) bir →
    (registry passes).emit.run bir = .ok output →
    P_print (language := sliceLanguage slice) bir output

/-- Wiring the registered emitter to production gives exactly the printer
hypothesis of `emit_sound_llvm_of_print`. -/
theorem registered_print_iff_emit {slice : Slice} {target : Backend.LCB.Target}
    {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice ⟨.llvm, target, maxSlots, maxStack, maxWork⟩)
    (hEmit : passes.emit = Backend.ValidateEmit.emit (language := sliceLanguage slice)) :
    P_registered_print passes ↔ Backend.ValidateEmit.LLVMPrintContract (slice := slice)
      (target := target) (maxSlots := maxSlots) (maxStack := maxStack) (maxWork := maxWork) := by
  unfold P_registered_print Backend.ValidateEmit.LLVMPrintContract
  have sameRun (bir : Interfaces.BIR (sliceLoweringLanguage slice)
      ⟨.llvm, target, maxSlots, maxStack, maxWork⟩)
      (hCap : ¬ LCBInput.trapCapacity < bir.sites.size) :
      (registry passes).emit.run bir =
        Backend.EmitLLVM.emitBIR (language := sliceLanguage slice) bir := by
    change emitGuarded (language := sliceLanguage slice) passes.emit bir = _
    rw [hEmit, Backend.ValidateEmit.emitGuarded_emit_llvm bir hCap]
  constructor
  · intro h bir output wf hCap run
    exact h bir output wf ((sameRun bir hCap).trans run)
  · intro h bir output wf run
    have hCap : ¬ LCBInput.trapCapacity < bir.sites.size :=
      Backend.ValidateEmit.emitGuarded_llvm_within (language := sliceLanguage slice)
        (emitFn := passes.emit) run
    exact h bir output wf hCap ((sameRun bir hCap).symm.trans run)

/-- **The LLVM emitter's contract under the printer premise of its bundle.** On any bundle wired to
the registered emitter, the exact printer premise of that bundle (`P_registered_print`) gives the
emitter's soundness. The registered LLVM chains bind their emitter slot to this theorem, so the
hypothesis their coverage leaves is the catalog premise's own proposition at the chain's bundle. -/
theorem emit_sound_of_registered_print {slice : Slice} {target : Backend.LCB.Target}
    {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice ⟨.llvm, target, maxSlots, maxStack, maxWork⟩)
    (hEmit : passes.emit = Backend.ValidateEmit.emit (language := sliceLanguage slice))
    (print : P_registered_print passes) : Stage.Sound passes .emit :=
  Backend.ValidateEmit.emit_sound_llvm_of_print passes hEmit
    ((registered_print_iff_emit passes hEmit).mp print)

end Concrete.Premises
