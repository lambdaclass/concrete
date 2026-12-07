import ConcreteSpec.Proofs.Surface1
import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Slice1SourceSemantics
import ConcreteSpec.Spec.Slice1Syntax
import ConcreteSpec.Spec.Surface0
import ConcreteSpec.Surface1
import ConcreteSpec.Surface1Elaboration

namespace ConcreteSpecEvidence.Slice1Source
open ConcreteSpec
open ConcreteSpec.Surface1 (Elaborated SourceProgram SourcePermitted elaborate)
open ConcreteSpec.Core (AList SiteId)
open ConcreteSpec.Slice1Source (Result)

/-- Core outcomes retain an abort site ID. Compare its written span and retain
the overflow kind, since Core does not report a location for arithmetic traps. -/
def agreesOutcome (source : Result) (sites : List (SiteId × Surface0.Span)) (core : Outcome) : Bool :=
  match source, core with
  | .exit a, .exit b => a == b
  | .aborted span, .aborted site => decide (sites.lookup site = some span)
  | .failed (.trap a _), .trap b => decide (a = b)
  | .failed (.stuck a), .stuck b => decide (a = b)
  | _, _ => false

def coreOutcome (out : Elaborated) : Outcome :=
  ConcreteSpec.run out.core (out.core.body.length + 1)

def agrees (source : Result) (out : Elaborated) : Bool :=
  agreesOutcome source out.sites (coreOutcome out)

/-- Follow Core execution through its emitted statements to recover the first
trapping operator from the producer's origin table. -/
def firstOverflow (out : Elaborated) : Option Surface0.Span :=
  let rec find (env : Env) : List (Stmt × Surface0.Span) → Option Surface0.Span
    | [] => none
    | (stmt, span) :: rest =>
      match execStmt out.core.decls env stmt with
      | .ok next => find next rest
      | .trap .arithmeticOverflow => some span
      | .stuck _ => none
  find [] (out.core.body.zip out.origins)

def locatedOverflowAgrees (source : Result) (out : Elaborated) : Bool :=
  agrees source out && match source with
    | .failed (.trap .arithmeticOverflow span) => decide (firstOverflow out = some span)
    | _ => false

/-- The order control exchanges the two independent operand computations,
carrying each computation's origin with it. -/
def swapFirstOperands (out : Elaborated) : Option Elaborated := do
  let left :: right :: rest := out.core.body | none
  let lhs :: rhs :: origins := out.origins | none
  return { out with core := { out.core with body := right :: left :: rest }
                    origins := rhs :: lhs :: origins }

/-- Keep the value and all effects of the first destructure except for the
transition of its source slot to moved. Resume with the ordinary Core runner. -/
def dropFirstConsumption (out : Elaborated) : Option Outcome := do
  let init :: (take@(.letStruct _ _ (.atom (.move binding)))) :: rest := out.core.body | none
  let .ok before := execStmt out.core.decls [] init | none
  let some slot := AList.lookup before binding | none
  let .ok after := execStmt out.core.decls before take | none
  let retained := AList.update after binding fun _ => slot
  return runBody out.core.decls (rest.length + 1) retained rest out.core.ending

private def agreement (src : SourceProgram) : Bool :=
  (elaborate src).any (agrees (Slice1Source.run src))

open ConcreteSpec.Surface1.Witness

theorem witness_agreement (f : Fixture) : agreement (ast f) = true := by
  cases f <;> decide

theorem source_examples_agree :
    [consumeThenAbortInput, freshDestructuringInput, wildcardCopyInput, overflowInput,
      liveLinearAtReturnInput, useAfterMoveInput, wildcardLinearInput].all agreement = true := by
  decide

/-- These syntax trees are refused before execution, by preparation or by the Core checker. There
is no admitted Core program to run. The execution judgment remains independent of that refusal. -/
theorem source_examples_without_core :
    ([codeAfterAbortInput, otherCallInput, reservedAbortInput, localCannotShadowStructInput,
      nominalMismatchInput, bareLinearReadInput, moveCopyInput, nonSliceTypeInput].map
        (fun src => (!decide (SourcePermitted src), Slice1Source.run src))) =
      [(true, .failed (.stuck .typeError)), (true, .failed (.stuck .typeError)),
       (true, .exit 1), (true, .exit 1), (true, .failed (.stuck .typeError)),
       (true, .failed (.stuck .wrongMode)), (true, .failed (.stuck .wrongMode)),
       (true, .failed (.stuck .typeError))] := by
  decide

end ConcreteSpecEvidence.Slice1Source
