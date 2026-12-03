import Concrete.Backend.ValidateEmit
import ConcreteChecks.StageInterfaces.Fixtures

open Concrete
open Concrete.Interfaces
open ConcreteSpec Core Core.SourcePathSpan StageInterface StageGrammar

namespace StageInterfaceControls

def macLLVM : Profile := ⟨.llvm, .aarch64Macos, 2, 4096, 1000000⟩

def lcbReturnJob (status : BitVec 32) : LCBInput testProfile :=
  let body : LeanCompilerBackend.Verified.Source.Function :=
    ⟨.word, #[], #[], #[⟨#[], #[], .ret (.literal (.word status))⟩]⟩
  ⟨body, [], #[], (Backend.Runtime.qbeDiagnostics []).toUTF8⟩

/-! These fixtures use the carriers consumed by the registered backend stages. -/

def birReturnBlock (alternate : Bool) :
    Block (Sigma (SSAValue Unit)) (SSAOp testLowering)
      (BIRTerm (Sigma (SSARead Unit testLowering.literal)) (SSARead Unit testLowering.literal ())) :=
  let literal : UInt8 := if alternate then 42 else 0
  ⟨⟨0⟩, [], [], .ret (some ⟨(), .literal ⟨[literal]⟩⟩), []⟩

def birReturn (project : Project) (alternate : Bool) : BIR testLowering testProfile :=
  {(testBIR project (profile := testProfile)) with
    functions := [(Exec.Demo.mainF, [], ⟨⟨0⟩, #[birReturnBlock alternate]⟩)]}

abbrev birExecution := BIR.Execution (language := testLanguage)
  (lang := testLowering) (profile := testProfile)

def finalBirReturnBlock (alternate : Bool) :
    Block (Sigma (SSAValue Unit)) (SSAOp testLowering)
      (BIRTerm (Sigma (SSARead Unit testLowering.literal)) (SSARead Unit testLowering.literal ())) :=
  let literal : UInt8 := if alternate then 42 else 0
  ⟨⟨0⟩, [], [], .ret (some ⟨(), .literal ⟨[literal]⟩⟩), []⟩

def finalBirReturn (project : Project) (alternate : Bool) : BIR testLowering testProfile :=
  ⟨project, Exec.Demo.mainF, [(Exec.Demo.mainF, ⟨[], some ()⟩)],
    [(Exec.Demo.mainF, [], ⟨⟨0⟩, #[finalBirReturnBlock alternate]⟩)], [], #[], [], []⟩

abbrev finalBirExecution := BIR.Execution (language := testLanguage)
  (lang := testLowering) (profile := testProfile)

private def unusedBackendControlRule : RuleId := ⟨`StageInterfaceControls.unusedBackendControl, 1⟩

/-- Build a Slice 0 `Passes` bundle whose `emit` field is `fn`. -/
def backendControlPassesWithEmit (profile : Profile)
    (fn : BIR (sliceLoweringLanguage slice0) profile → Except StageFailure (BackendOutput profile)) :
    Passes slice0 profile where
  lex _ := .error (.missingFile ⟨0⟩)
  elaborate _ := .error (.invalidTree ⟨0⟩)
  checkCore _ := .error (.fragment (.unsupportedSlice slice0))
  lowerCore _ := .error (.invalidInput unusedBackendControlRule)
  lowerUnchecked _ := .error (.invalidInput unusedBackendControlRule)
  lowerMemory _ := .error (.invalidInput unusedBackendControlRule)
  buildSSA _ := .error (.invalidInput unusedBackendControlRule)
  buildBIR _ := .error (.invalidInput unusedBackendControlRule)
  emit := fn

def backendControlPasses (profile : Profile) : Passes slice0 profile :=
  backendControlPassesWithEmit profile (Backend.ValidateEmit.emit (language := (sliceLanguage slice0)))

end StageInterfaceControls
