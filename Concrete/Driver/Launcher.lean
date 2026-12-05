import Concrete.Backend.LLVM
import Concrete.Backend.ProvisionalRuntime

/-! Native link inputs for Q8.4–Q8.6. Both inputs are derived from the same BIR program, so the
launcher's trap sites and the component's trap indices have the same source. The final image and
its dependency closure are supplied by the native build and publication boundary. -/

namespace Concrete.Driver.Launcher
open Concrete.Backend

structure LLVMInputs where
  private mk ::
  program : BIR.Program

def prepareLLVM (program : BIR.Program) : Option LLVMInputs :=
  if BIR.wf program then some ⟨program⟩ else none

def LLVMInputs.component (inputs : LLVMInputs) : String :=
  LLVM.print inputs.program

private def bodyDeclaration : LLVM.Item := .declare (.integer .u32) .body []

private def launcherText (program : BIR.Program) : String :=
  LLVM.render (bodyDeclaration :: Runtime.llvmItems program.sites)

def LLVMInputs.launcher (inputs : LLVMInputs) : String :=
  launcherText inputs.program

/-- Exact tool inputs, in component then launcher order. -/
def renderedBytes (program : BIR.Program) : ByteArray × ByteArray :=
  ((LLVM.print program).toUTF8, (launcherText program).toUTF8)

theorem prepareLLVM_bytes {program : BIR.Program} {inputs : LLVMInputs}
    (prepared : prepareLLVM program = some inputs) :
    (inputs.component.toUTF8, inputs.launcher.toUTF8) = renderedBytes program := by
  unfold prepareLLVM at prepared
  split at prepared
  · cases prepared
    rfl
  · contradiction

/-- Check the exact retained link inputs against the prepared pair before making a linkage claim. -/
def LLVMInputs.matches (inputs : LLVMInputs) (component launcher : String) : Bool :=
  inputs.component == component && inputs.launcher == launcher

end Concrete.Driver.Launcher
