import Concrete.Backend.EmitLCB
import Concrete.Refusal
import LeanCompilerBackend.Verified.Job

/-! Driver refusals for LCB job validation and in-process assembly failures. The
registered driver and the BIR adapter share these maps. -/

namespace Concrete.Backend.LCB

/-- The compiler constructs the job and its plans. A failed structural check signals
an invariant violation. Valid input can exceed the admission profile or its resource limits. -/
def jobRefusal : LeanCompilerBackend.Verified.CompileError → Refusal
  | .admission (.resourceLimit resource measured limit) =>
    .backendResource "LCB" resource measured limit
  | .admission (.unsupported feature) => .backendProfile "LCB" feature
  | .admission (error@(.unsupportedHighMultiplyWidth ..)) =>
    .backendProfile "LCB" error.message
  | e => .internal s!"LCB job: {repr e}"

theorem jobRefusal_exitCode (e : LeanCompilerBackend.Verified.CompileError) :
    (jobRefusal e).exitCode = (Interfaces.StageFailure.invalidLCBJob e).outcome.exitCode := by
  cases e <;> try rfl
  rename_i cause
  cases cause <;> rfl

/-- Map pure `EmitLCB.AssembleError` to provisional `Refusal`. -/
def assembleRefusal : EmitLCB.AssembleError → Refusal
  | .compile e => jobRefusal e
  | .unsupportedReifyBinary op =>
    .backendProfile "LCB" s!"compatibility reification does not support {op.constructorName}"
  | .compatValidate e => .internal s!"LCB compatibility module: {e}"
  | .compatEmit e => .internal s!"LCB compatibility emitter: {e}"

end Concrete.Backend.LCB
