import Concrete.Elab
import Concrete.SourcePreparationProof

namespace Concrete.Admission

/-- Compose structural elaboration and spec preparation for the pre-cutover driver. -/
def prepareParsed (purpose : ConcreteSpec.StageInterface.SurfacePreparation.Purpose)
    (ast : ConcreteSpec.Surface0.Program) : Except Refusal Elab.Output := do
  let prepared ← (ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0 ast purpose).mapError Refusal.source
  return Elab.LocatedOutput.erase prepared

theorem prepareParsed_purpose_indep
    (p₁ p₂ : ConcreteSpec.StageInterface.SurfacePreparation.Purpose)
    (ast : ConcreteSpec.Surface0.Program) :
    prepareParsed p₁ ast = prepareParsed p₂ ast := rfl

open ConcreteSpec.StageInterface (EarlyProgram)
open ConcreteSpec.StageInterface.SurfacePreparation
  (Purpose prepareSurface0 prepareSurface0_elaborates prepareSurface0_hasReturn
    prepareSurface0_preservesExecution prepareSurface0_preservesLocated runLocated)

theorem prepareParsed_payload {purpose : Purpose} {ast : ConcreteSpec.Surface0.Program}
    {out : Elab.Output} (prepared : prepareParsed purpose ast = .ok out) :
    ∃ located : EarlyProgram, prepareSurface0 ast purpose = .ok located ∧
      Elab.LocatedOutput.erase located = out := by
  cases h : prepareSurface0 ast purpose with
  | error reason => simp [prepareParsed, h, Except.mapError, Bind.bind, Except.bind] at prepared
  | ok located =>
    simp [prepareParsed, h, Except.mapError, Bind.bind, Except.bind,
      Pure.pure, Except.pure] at prepared
    exact ⟨located, rfl, prepared⟩

theorem prepareParsed_elaborates {purpose : Purpose} {ast : ConcreteSpec.Surface0.Program}
    {out : Elab.Output} (prepared : prepareParsed purpose ast = .ok out) :
    ImageTheorem.Elaborates purpose ast out := by
  obtain ⟨located, ok, rfl⟩ := prepareParsed_payload prepared
  exact prepareSurface0_elaborates ast purpose ok

/-- Both driver preparation modes preserve the returned value and the first
trapping source operation. -/
theorem prepareParsed_preservesLocated {purpose : Purpose} {ast : ConcreteSpec.Surface0.Program}
    {out : Elab.Output} (prepared : prepareParsed purpose ast = .ok out) :
    ConcreteSpec.Slice0Source.run ast = runLocated out.located := by
  obtain ⟨located, ok, rfl⟩ := prepareParsed_payload prepared
  exact prepareSurface0_preservesLocated ast purpose ok

/-- The former scalar frontend premise follows from the source-to-Core proof. -/
theorem prepareParsed_preservesExecution {purpose : Purpose} {ast : ConcreteSpec.Surface0.Program}
    {out : Elab.Output} (prepared : prepareParsed purpose ast = .ok out) :
    let core := Core.toCore out.program
    Elab.eval ast = Core.run core (core.body.length + 1) := by
  obtain ⟨located, ok, rfl⟩ := prepareParsed_payload prepared
  obtain ⟨shape, body⟩ := prepareSurface0_hasReturn ast purpose ok
  simpa only [Elab.eval, body, Elab.Output.program, Elab.LocatedOutput.erase] using
    prepareSurface0_preservesExecution ast purpose ok

/-- The statically known result of an addition, indexed by the Core binder for that operation. -/
structure Token where
  binding : ConcreteSpec.Var
  value : Int
  deriving DecidableEq

structure Output where
  private mk ::
  core : Elab.Output
  tokens : List Token

private def record (acc : ConcreteSpec.Ctx × List Token) (stmt : Core.Stmt) :
    ConcreteSpec.Ctx × List Token :=
  let (ctx, tokens) := acc
  let known := ConcreteSpec.knownExpr ctx stmt.e.toCore
  let tokens := match stmt.e, known with
    | .add .., some (.int .u8 value) => ⟨stmt.x, value⟩ :: tokens
    | _, _ => tokens
  ((stmt.x, { ty := .scalar (.int .u8), live := true, used := false, known }) :: ctx, tokens)

def evidence (p : Core.Program) : List Token := (p.body.foldl record ([], [])).2.reverse

private def refusal (out : Elab.Output) (reason : ConcreteSpec.Admission.Refusal) : Refusal :=
  match (ConcreteSpec.StageInterface.AdmissionView.zero out.located).render reason with
  | some cause => .source cause
  | none => .missingLocation reason

def checkWith (policy : ConcreteSpec.ArithmeticPolicy) (out : Elab.Output) :=
  (ConcreteSpec.checkProgramWith policy (Core.toCore out.program)).mapError (refusal out)

def check (out : Elab.Output) : Except Refusal Output := do
  let _ ← checkWith .static out
  return ⟨out, evidence out.program⟩

theorem check_evidence {src : Elab.Output} {out : Output} (h : check src = .ok out) :
    out.core = src ∧ out.tokens = evidence src.program := by
  cases ran : checkWith .static src <;> simp [check, ran, Bind.bind, Except.bind] at h
  cases h
  exact ⟨rfl, rfl⟩

theorem admit_checked {src : Elab.Output} {out : Output} (h : check src = .ok out) :
    Core.Checked (Core.toCore out.core.program) := by
  rw [(check_evidence h).1]
  apply (ConcreteSpec.checkProgram_iff _).1
  cases ran : ConcreteSpec.checkProgram (Core.toCore src.program) with
  | ok evidence => exact ⟨_, rfl⟩
  | error r => simp [check, checkWith, ConcreteSpec.checkProgram] at h ran
               rw [ran] at h
               cases h

theorem admit_never_traps {src : Elab.Output} {out : Output} (h : check src = .ok out)
    (fuel : Nat) (trap : ConcreteSpec.Trap) :
    Core.run (Core.toCore out.core.program) fuel ≠ .trap trap :=
  Core.slice0_never_traps (admit_checked h) fuel trap

end Concrete.Admission
