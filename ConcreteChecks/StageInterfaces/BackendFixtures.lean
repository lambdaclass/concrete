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

/-! Commit 5 deletes the legacy return graph and execution fixtures after their registry callers switch. -/

def birReturnBlock (alternate : Bool) :
    Block (Sigma (LegacySSAValue Unit)) (LocatedOp (LegacySSAInst testLowering))
      (LegacyBIRTerm (Sigma (LegacySSARead Unit testLowering.literal)) (LegacySSARead Unit testLowering.literal ())) :=
  let literal : UInt8 := if alternate then 42 else 0
  ⟨⟨0⟩, [], [], .ret (some ⟨(), .literal ⟨[literal]⟩⟩), []⟩

def birReturn (project : Project) (alternate : Bool) : LegacyBIR testLowering testProfile :=
  {(testBIR project (profile := testProfile)) with
    functions := [(Exec.Demo.mainF, [], ⟨⟨0⟩, #[birReturnBlock alternate]⟩)]}

abbrev birExecution := LegacyBIR.Execution (language := testLanguage)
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

end StageInterfaceControls
