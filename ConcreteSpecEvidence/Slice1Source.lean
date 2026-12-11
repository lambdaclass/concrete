import ConcreteSpec.Spec.Outcome
import ConcreteSpec.Spec.Transition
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

/-- Source and Core terminals agree when their exit codes are equal, or when they trap with the
same kind at the same written operation: the Core site resolves through the elaboration's site
table to the source's span. Stuck states agree on their reason. -/
def agreesTerminal (sites : List (SiteId × Surface0.Span)) :
    Transition.SourceOutcome Surface0.Span → Transition.SourceOutcome SiteId → Bool
  | .returned a, .returned b => decide (a = b)
  | .trapped ka span, .trapped kb site => decide (ka = kb) && decide (sites.lookup site = some span)
  | _, _ => false

def agreesOutcome (source : Result) (sites : List (SiteId × Surface0.Span)) (core : Outcome) : Bool :=
  match source, core with
  | .done s, .done c => agreesTerminal sites s c
  | .stuck a, .stuck b => decide (a = b)
  | _, _ => false

def coreOutcome (out : Elaborated) : Outcome :=
  ConcreteSpec.run out.core (out.core.body.length + 1)

def agrees (source : Result) (out : Elaborated) : Bool :=
  agreesOutcome source out.sites (coreOutcome out)

/-- The order control exchanges the two independent operand computations. Each computation
carries its written origin and its trap site with it: a site is its statement's position, so the
first two site keys exchange too. -/
def swapFirstOperands (out : Elaborated) : Option Elaborated := do
  let left :: right :: rest := out.core.body | none
  let lhs :: rhs :: origins := out.origins | none
  let swap (site : SiteId) : SiteId :=
    if site = ⟨0⟩ then ⟨1⟩ else if site = ⟨1⟩ then ⟨0⟩ else site
  return { core := { out.core with body := right :: left :: rest }
           sites := out.sites.map fun (site, span) => (swap site, span)
           origins := rhs :: lhs :: origins }

/-- Keep the value and all effects of the first destructure except for the
transition of its source slot to moved. Resume with the ordinary Core runner at the next
statement position. -/
def dropFirstConsumption (out : Elaborated) : Option Outcome := do
  let init :: (take@(.letStruct _ _ (.atom (.move binding)))) :: rest := out.core.body | none
  let .ok before := execStmt out.core.decls [] init | none
  let some slot := AList.lookup before binding | none
  let .ok after := execStmt out.core.decls before take | none
  let retained := AList.update after binding fun _ => slot
  return runBody out.core.decls (rest.length + 1) 2 retained rest out.core.ending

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
      [(true, .stuck .typeError), (true, .stuck .typeError),
       (true, .done (.returned 1)), (true, .done (.returned 1)), (true, .stuck .typeError),
       (true, .stuck .wrongMode), (true, .stuck .wrongMode),
       (true, .stuck .typeError)] := by
  decide

end ConcreteSpecEvidence.Slice1Source
