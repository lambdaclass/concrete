import ConcreteSpec.Spec.Slice1SourceSemantics
import ConcreteSpec.Proofs.Surface1

namespace ConcreteSpecEvidence.Slice1Source
open ConcreteSpec
open ConcreteSpec.Surface1 (Elaborated SourceProgram elaborate)
open ConcreteSpec.Slice1Source (Result)

/-- Core outcomes retain an abort site ID. Compare its written span and retain
the overflow kind, since Core does not report a location for arithmetic traps. -/
def agrees (source : Result) (out : Elaborated) : Bool :=
  let core := ConcreteSpec.run out.core (out.core.body.length + 1)
  match source, core with
  | .exit a, .exit b => a == b
  | .aborted span, .aborted site => decide (out.sites.lookup site = some span)
  | .failed (.trap a _), .trap b => decide (a = b)
  | .failed (.stuck a), .stuck b => decide (a = b)
  | _, _ => false

private def agreement (src : SourceProgram) : Bool :=
  (elaborate src).any (agrees (Slice1Source.run src))

open ConcreteSpec.Surface1.Witness

theorem witness_agreement (f : Fixture) : agreement (ast f) = true := by
  cases f <;> decide

theorem source_examples_agree :
    [consumeThenAbortInput, freshDestructuringInput, wildcardCopyInput, overflowInput,
      liveLinearAtReturnInput, useAfterMoveInput, wildcardLinearInput].all agreement = true := by
  decide

/-- These syntax trees were already refused by elaboration. There is no Core
program to run. The execution judgment remains independent of that refusal. -/
theorem source_examples_without_core :
    ([codeAfterAbortInput, otherCallInput, reservedAbortInput, localCannotShadowStructInput,
      nominalMismatchInput, bareLinearReadInput, moveCopyInput, nonSliceTypeInput].map
        (fun src => ((elaborate src).isNone, Slice1Source.run src))) =
      [(true, .failed (.stuck .typeError)), (true, .failed (.stuck .typeError)),
       (true, .exit 1), (true, .exit 1), (true, .failed (.stuck .typeError)),
       (true, .failed (.stuck .wrongMode)), (true, .failed (.stuck .wrongMode)),
       (true, .failed (.stuck .typeError))] := by
  decide

end ConcreteSpecEvidence.Slice1Source
