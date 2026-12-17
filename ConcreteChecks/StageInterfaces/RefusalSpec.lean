import Concrete.Driver.NoOverRefusal
import ConcreteChecks.StageInterfaces.DriverRefusals

/-!
Controls for `Concrete.Driver.Refusals`.

* For each lexical, parser, surface and Core rule: one program the production run refuses under
  that rule, which the specification forbids under that rule alone (`forbids_unique`), and a
  near-miss it accepts.
* Programs with two surface violations, refused under the first in source order alone.
* Primary locations: the rows of the decided freeze table and one program per other rule, each
  refused at a stated span, which is the only one the specification's verdict is located at
  (`forbidsAt_unique`), so no other span satisfies `refusal_sound`'s verdict.
* A struct pattern and a typed name in programs that differ only in the binding form, compared
  by their parser-stage judgments alone.
* A program the two routes forbid under different rules: at most one rule per route.
* For the resource and domain classes:
  * the digit limit, with its measurement at exactly the reported span, the span of the first
    digit past the limit; the adjacent digit's span, which the measurement excludes and a
    weakening that keeps only a lower bound admits; and two malformed tokens that no digit-limit verdict covers: a radix prefix with
    no digits, and a zero run one digit past the limit, which the lexer reports as a leading zero;
  * a missing entry file;
  * a backend resource refusal, in the resource class, which of `accepted_or_stopped`'s outcomes is
    the SSA work budget alone, with the work the run's own program needs above it; and for work, frame
    slots, trap sites and an LCB block count, a measurement at or below the limit, which no
    `BudgetStop` covers;
  * a stage failure that carries a checker refusal, which the backend classes exclude.

Evidence comes from the driver's own run. The kernel evaluates the chain with the parser run
taken from the certified sparse engine (`Driver.KernelEval.run_of_sparse`). The module's
theorems supply the specification's verdict:

* on a lexical refusal, `lexical_forbids` applied to the registered lexer's refusal;
* on a parser refusal, `parse_refusal_sound` applied to that run;
* on a surface refusal, `surface_forbids` applied to the same lexer and parser outputs;
* on a Core refusal, `refusal_sound` applied to that run, whose other classes the reported
  cause excludes;
* for the near-miss, `not_forbids_of_ok`, which forbids it under no rule.

Each near-miss changes only the violating text. Where removing the violation would leave a
local unused or unbound, it also adds the one use or binding that keeps the near-miss inside
slice 0.
-/

namespace ConcreteChecks.StageInterfaces.RefusalSpec

open Concrete Concrete.Driver Concrete.Driver.Refusals Concrete.Interfaces
open Concrete.Lex (LexesTo DigitLimitMeasured lexesTo_of_lexStream lexStream_of_lexesTo lexesTo_unique
  measured_of_lexStream)
open ConcreteSpec.Core ConcreteSpec.StageInterface
open ConcreteChecks.StageInterfaces.DriverRefusals (sourceOf profile)

/-- The rule a sparse run of `text` reports through a parser failure, if it fails there. -/
private def parseRuleSparse (route : Route) (text : String) : Option RuleId :=
  match Driver.KernelEval.runSparse (Driver.production profile) route (sourceOf text) with
  | some (.error (.parse refusal)) => (RefusalCause.ofParseRefusal? refusal).map (·.rule)
  | _ => none

/-- The production run refuses `text` with a parser failure reporting `rule`, and the
specification forbids `text` under exactly `rule` and no other rule. -/
def RefusedUnder (route : Route) (text : String) (rule : RuleId) : Prop :=
  (∃ refusal cause, Driver.run (Driver.production profile) route (sourceOf text) = .error (.parse refusal) ∧
    (Failure.parse refusal).sourceCause = some cause ∧ cause.rule = rule) ∧
  Forbids route (sourceOf text) rule ∧ ∀ other, Forbids route (sourceOf text) other → other = rule

/-- The parser stage of the specification forbids `text` under the rule a sparse run reports
through a parser failure (`parse_refusal_sound`). -/
private theorem parseForbids_of_sparse {route : Route} {text : String} {rule : RuleId}
    (h : parseRuleSparse route text = some rule) :
    ∃ refusal cause, Driver.run (Driver.production profile) route (sourceOf text) = .error (.parse refusal) ∧
      (Failure.parse refusal).sourceCause = some cause ∧ cause.rule = rule ∧
      ParseForbids (sourceOf text) rule := by
  unfold parseRuleSparse at h
  split at h
  · rename_i refusal sparse
    have ran := Driver.KernelEval.run_of_sparse sparse
    obtain ⟨cause, reported, parseForbidden⟩ := parse_refusal_sound rfl ran
    have citation : cause.rule = rule := by
      change (RefusalCause.ofParseRefusal? refusal).map (·.rule) = some rule at h
      change RefusalCause.ofParseRefusal? refusal = some cause at reported
      rw [reported] at h
      exact Option.some.inj h
    exact ⟨refusal, cause, ran, reported, citation, citation ▸ parseForbidden.forbids⟩
  · cases h

private theorem refusedUnder_of_sparse {route : Route} {text : String} {rule : RuleId}
    (h : parseRuleSparse route text = some rule) : RefusedUnder route text rule := by
  obtain ⟨refusal, cause, ran, reported, citation, parseForbidden⟩ := parseForbids_of_sparse h
  exact ⟨⟨refusal, cause, ran, reported, citation⟩, .parse parseForbidden,
    fun _ other => forbids_of_parse_unique parseForbidden other⟩

/-- The production run accepts `text`, and the specification forbids it under no rule. -/
def Accepted (route : Route) (text : String) : Prop :=
  (Driver.run (Driver.production profile) route (sourceOf text)).isOk = true ∧
  ∀ rule, ¬ Forbids route (sourceOf text) rule

private theorem accepted_of_ok {route : Route} {text : String}
    (ok : (Driver.run (Driver.production profile) route (sourceOf text)).isOk = true) :
    Accepted route text :=
  ⟨ok, fun _ => by
    cases ran : Driver.run (Driver.production profile) route (sourceOf text) with
    | ok _ => exact not_forbids_of_ok ran
    | error _ => rw [ran] at ok; cases ok⟩

/-- The registered lexer and the sparse slice-0 parser accept `text`. -/
private def parsesSparse (text : String) : Bool :=
  match Concrete.Lex.lexStream (sourceOf text) with
  | .error _ => false
  | .ok stream =>
    match (Parse.KernelEval.runEarlySparse stream.parserView).2 with
    | some (.ok _) => true
    | _ => false

/-- The parser stage of the specification forbids `text` under no rule when the registered lexer
and the sparse slice-0 parser accept it (`not_parseForbids_of_parsed`). -/
private theorem not_parseForbids_of_sparse {text : String} (h : parsesSparse text = true) {rule : RuleId} :
    ¬ ParseForbids (sourceOf text) rule := by
  unfold parsesSparse at h
  split at h
  · cases h
  · rename_i stream lexed
    split at h
    · rename_i ast parsed
      exact not_parseForbids_of_parsed lexed (Parse.KernelEval.parserEntry_run_of_sparse parsed)
    · cases h

-- Slice0Rules.Parsed@1: a missing semicolon leaves no derivation in any slice.
example : RefusedUnder .checked r"fn main() -> u8 { return 42 }" ⟨``Slice0Rules.Parsed, 1⟩ ∧
    RefusedUnder .unchecked r"fn main() -> u8 { return 42 }" ⟨``Slice0Rules.Parsed, 1⟩ ∧
    Accepted .checked r"fn main() -> u8 { return 42; }" ∧
    Accepted .unchecked r"fn main() -> u8 { return 42; }" :=
  ⟨refusedUnder_of_sparse (by decide +kernel), refusedUnder_of_sparse (by decide +kernel),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.AdmittedProduction@3: a struct pattern derives only in a later slice. The near-miss
-- changes only the binding form, to a typed name, which also binds the `x` the return reads; the
-- eligibility control in the Core rules compares the parser-stage judgments alone.
example : RefusedUnder .checked r"fn main() -> u8 { let x {} = 42; return x; }"
      ⟨``Slice0Rules.AdmittedProduction, 3⟩ ∧
    RefusedUnder .unchecked r"fn main() -> u8 { let x {} = 42; return x; }"
      ⟨``Slice0Rules.AdmittedProduction, 3⟩ ∧
    Accepted .checked r"fn main() -> u8 { let x: u8 = 42; return x; }" ∧
    Accepted .unchecked r"fn main() -> u8 { let x: u8 = 42; return x; }" :=
  ⟨refusedUnder_of_sparse (by decide +kernel), refusedUnder_of_sparse (by decide +kernel),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.DecimalLiteral@1: a hexadecimal literal derives only in a later slice.
example : RefusedUnder .checked r"fn main() -> u8 { return 0x2a; }" ⟨``Slice0Rules.DecimalLiteral, 1⟩ ∧
    RefusedUnder .unchecked r"fn main() -> u8 { return 0x2a; }" ⟨``Slice0Rules.DecimalLiteral, 1⟩ ∧
    Accepted .checked r"fn main() -> u8 { return 42; }" ∧
    Accepted .unchecked r"fn main() -> u8 { return 42; }" :=
  ⟨refusedUnder_of_sparse (by decide +kernel), refusedUnder_of_sparse (by decide +kernel),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

/-- The rule surface preparation reports on the program the registered lexer and the sparse
parser read from `text`, if it refuses that program. -/
private def preparedRuleSparse (text : String) : Option RuleId :=
  match Concrete.Lex.lexStream (sourceOf text) with
  | .error _ => none
  | .ok stream =>
    match (Parse.KernelEval.runEarlySparse stream.parserView).2 with
    | some (.ok ast) =>
      match preparedTree ast with
      | some (.error cause) => some cause.rule
      | _ => none
    | _ => none

/-- The rule a sparse run of `text` reports through its source cause, if it fails with one. -/
private def sourceRuleSparse (route : Route) (text : String) : Option RuleId :=
  match Driver.KernelEval.runSparse (Driver.production profile) route (sourceOf text) with
  | some (.error failure) => failure.sourceCause.map (·.rule)
  | _ => none

/-- The production run refuses `text` with a failure whose source cause reports `rule`, and the
specification forbids `text` under exactly `rule` and no other rule. -/
def SurfaceRefusedUnder (route : Route) (text : String) (rule : RuleId) : Prop :=
  (∃ failure cause, Driver.run (Driver.production profile) route (sourceOf text) = .error failure ∧
    failure.sourceCause = some cause ∧ cause.rule = rule) ∧
  Forbids route (sourceOf text) rule ∧ ∀ other, Forbids route (sourceOf text) other → other = rule

/-- A rule the specification forbids `text` under is the only one (`forbids_unique`). -/
private theorem only {route : Route} {text : String} {rule : RuleId}
    (forbidden : Forbids route (sourceOf text) rule) :
    Forbids route (sourceOf text) rule ∧ ∀ other, Forbids route (sourceOf text) other → other = rule :=
  ⟨forbidden, fun _ other => forbids_unique other forbidden⟩

/-- The run's reported rule, read off a sparse run. -/
private theorem reported_of_sparse {route : Route} {text : String} {rule : RuleId}
    (reported : sourceRuleSparse route text = some rule) :
    ∃ failure cause, Driver.run (Driver.production profile) route (sourceOf text) = .error failure ∧
      failure.sourceCause = some cause ∧ cause.rule = rule := by
  unfold sourceRuleSparse at reported
  split at reported
  · rename_i failure sparse
    cases cause : failure.sourceCause with
    | none => rw [cause] at reported; cases reported
    | some cause' =>
      rw [cause] at reported
      exact ⟨failure, cause', Driver.KernelEval.run_of_sparse sparse, cause, Option.some.inj reported⟩
  · cases reported

private theorem surfaceRefusedUnder_of_sparse {route : Route} {text : String} {rule : RuleId}
    (reported : sourceRuleSparse route text = some rule)
    (prepared : preparedRuleSparse text = some rule) : SurfaceRefusedUnder route text rule := by
  refine ⟨reported_of_sparse reported, ?_⟩
  unfold preparedRuleSparse at prepared
  split at prepared
  · cases prepared
  · rename_i stream lexed
    split at prepared
    · rename_i ast parsed
      split at prepared
      · rename_i cause refused
        cases prepared
        exact only (surface_forbids rfl lexed (Parse.KernelEval.parserEntry_run_of_sparse parsed) refused).forbids
      · cases prepared
    · cases prepared

/-- The issue of the registered lexer's lexical refusal of `text`, if it refuses with one. -/
private def lexIssue (text : String) : Option LexIssue :=
  match Concrete.Lex.lexStream (sourceOf text) with
  | .error (.source (.lexical issue _)) => some issue
  | _ => none

/-- The run reports `Slice0Rules.Lexed@2` for `text` and the registered lexer refuses it with a
lexical issue other than the digit limit; the specification forbids `text` under `Lexed@2`
(`lexical_forbids`). -/
private theorem lexicalRefusedUnder {route : Route} {text : String} {issue : LexIssue}
    (reported : sourceRuleSparse route text = some ⟨``Slice0Rules.Lexed, 2⟩)
    (lexed : lexIssue text = some issue) (notLimit : ∀ limit, issue ≠ .digitLimit limit) :
    SurfaceRefusedUnder route text ⟨``Slice0Rules.Lexed, 2⟩ := by
  refine ⟨reported_of_sparse reported, ?_⟩
  unfold lexIssue at lexed
  split at lexed
  · rename_i issue' span refused
    cases lexed
    exact only (lexical_forbids rfl refused notLimit).forbids
  · cases lexed

/-- `text` is refused under the surface rule `rule` on both routes. -/
private theorem refusedBoth {text : String} {rule : RuleId}
    (checked : sourceRuleSparse .checked text = some rule)
    (unchecked : sourceRuleSparse .unchecked text = some rule)
    (prepared : preparedRuleSparse text = some rule) :
    SurfaceRefusedUnder .checked text rule ∧ SurfaceRefusedUnder .unchecked text rule :=
  ⟨surfaceRefusedUnder_of_sparse checked prepared, surfaceRefusedUnder_of_sparse unchecked prepared⟩

/-- `text` is accepted on both routes. -/
private theorem acceptedBoth {text : String}
    (checked : (Driver.run (Driver.production profile) .checked (sourceOf text)).isOk = true)
    (unchecked : (Driver.run (Driver.production profile) .unchecked (sourceOf text)).isOk = true) :
    Accepted .checked text ∧ Accepted .unchecked text :=
  ⟨accepted_of_ok checked, accepted_of_ok unchecked⟩

-- Slice0Rules.EntryName@1: the entry function is not named `main`.
example : (SurfaceRefusedUnder .checked r"fn mian() -> u8 { return 42; }" ⟨``Slice0Rules.EntryName, 1⟩ ∧
      SurfaceRefusedUnder .unchecked r"fn mian() -> u8 { return 42; }" ⟨``Slice0Rules.EntryName, 1⟩) ∧
    (Accepted .checked r"fn main() -> u8 { return 42; }" ∧
      Accepted .unchecked r"fn main() -> u8 { return 42; }") :=
  ⟨refusedBoth (by decide +kernel) (by decide +kernel) (by decide +kernel),
    acceptedBoth (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))
      (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.NamedBinding@1 is shadowed at the driver: a wildcard binding derives only in a
-- later slice, so the parser refuses it under AdmittedProduction@3, exactly and alone, before
-- surface preparation could report NamedBinding@1.
example : RefusedUnder .checked r"fn main() -> u8 { let _: u8 = 42; return 42; }"
      ⟨``Slice0Rules.AdmittedProduction, 3⟩ ∧
    RefusedUnder .unchecked r"fn main() -> u8 { let _: u8 = 42; return 42; }"
      ⟨``Slice0Rules.AdmittedProduction, 3⟩ ∧
    Accepted .checked r"fn main() -> u8 { let x: u8 = 42; return x; }" ∧
    Accepted .unchecked r"fn main() -> u8 { let x: u8 = 42; return x; }" :=
  ⟨refusedUnder_of_sparse (by decide +kernel), refusedUnder_of_sparse (by decide +kernel),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.FreshLocal@1: a second binding of a name already in scope.
example : (SurfaceRefusedUnder .checked r"fn main() -> u8 { let x: u8 = 42; let x: u8 = x; return x; }"
        ⟨``Slice0Rules.FreshLocal, 1⟩ ∧
      SurfaceRefusedUnder .unchecked r"fn main() -> u8 { let x: u8 = 42; let x: u8 = x; return x; }"
        ⟨``Slice0Rules.FreshLocal, 1⟩) ∧
    (Accepted .checked r"fn main() -> u8 { let x: u8 = 42; let y: u8 = x; return y; }" ∧
      Accepted .unchecked r"fn main() -> u8 { let x: u8 = 42; let y: u8 = x; return y; }") :=
  ⟨refusedBoth (by decide +kernel) (by decide +kernel) (by decide +kernel),
    acceptedBoth (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))
      (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.UnreservedLocal@2: a local named after an intrinsic.
example : (SurfaceRefusedUnder .checked r"fn main() -> u8 { let widen: u8 = 42; return widen; }"
        ⟨``Slice0Rules.UnreservedLocal, 2⟩ ∧
      SurfaceRefusedUnder .unchecked r"fn main() -> u8 { let widen: u8 = 42; return widen; }"
        ⟨``Slice0Rules.UnreservedLocal, 2⟩) ∧
    (Accepted .checked r"fn main() -> u8 { let width: u8 = 42; return width; }" ∧
      Accepted .unchecked r"fn main() -> u8 { let width: u8 = 42; return width; }") :=
  ⟨refusedBoth (by decide +kernel) (by decide +kernel) (by decide +kernel),
    acceptedBoth (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))
      (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.LocalBound@1: a reference to a name not in scope.
example : (SurfaceRefusedUnder .checked r"fn main() -> u8 { let x: u8 = 42; return y; }"
        ⟨``Slice0Rules.LocalBound, 1⟩ ∧
      SurfaceRefusedUnder .unchecked r"fn main() -> u8 { let x: u8 = 42; return y; }"
        ⟨``Slice0Rules.LocalBound, 1⟩) ∧
    (Accepted .checked r"fn main() -> u8 { let x: u8 = 42; return x; }" ∧
      Accepted .unchecked r"fn main() -> u8 { let x: u8 = 42; return x; }") :=
  ⟨refusedBoth (by decide +kernel) (by decide +kernel) (by decide +kernel),
    acceptedBoth (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))
      (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.ExpectedTypeLiteral@1: a suffixed integer literal.
example : (SurfaceRefusedUnder .checked r"fn main() -> u8 { return 42u8; }"
        ⟨``Slice0Rules.ExpectedTypeLiteral, 1⟩ ∧
      SurfaceRefusedUnder .unchecked r"fn main() -> u8 { return 42u8; }"
        ⟨``Slice0Rules.ExpectedTypeLiteral, 1⟩) ∧
    (Accepted .checked r"fn main() -> u8 { return 42; }" ∧
      Accepted .unchecked r"fn main() -> u8 { return 42; }") :=
  ⟨refusedBoth (by decide +kernel) (by decide +kernel) (by decide +kernel),
    acceptedBoth (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))
      (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.ReachableBody@1: a statement after the return.
example : (SurfaceRefusedUnder .checked r"fn main() -> u8 { return 42; return 7; }"
        ⟨``Slice0Rules.ReachableBody, 1⟩ ∧
      SurfaceRefusedUnder .unchecked r"fn main() -> u8 { return 42; return 7; }"
        ⟨``Slice0Rules.ReachableBody, 1⟩) ∧
    (Accepted .checked r"fn main() -> u8 { return 42; }" ∧
      Accepted .unchecked r"fn main() -> u8 { return 42; }") :=
  ⟨refusedBoth (by decide +kernel) (by decide +kernel) (by decide +kernel),
    acceptedBoth (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))
      (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.Returns@1: the body ends without returning.
example : (SurfaceRefusedUnder .checked r"fn main() -> u8 { let x: u8 = 42; }"
        ⟨``Slice0Rules.Returns, 1⟩ ∧
      SurfaceRefusedUnder .unchecked r"fn main() -> u8 { let x: u8 = 42; }"
        ⟨``Slice0Rules.Returns, 1⟩) ∧
    (Accepted .checked r"fn main() -> u8 { let x: u8 = 42; return x; }" ∧
      Accepted .unchecked r"fn main() -> u8 { let x: u8 = 42; return x; }") :=
  ⟨refusedBoth (by decide +kernel) (by decide +kernel) (by decide +kernel),
    acceptedBoth (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))
      (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Precedence within the surface stage: with two violations in one sum, the run reports the left
-- operand's and the specification forbids the program under that rule alone; swapping the operands
-- swaps the rule.
example : (SurfaceRefusedUnder .checked r"fn main() -> u8 { return y + 42u8; }" ⟨``Slice0Rules.LocalBound, 1⟩ ∧
      SurfaceRefusedUnder .unchecked r"fn main() -> u8 { return y + 42u8; }" ⟨``Slice0Rules.LocalBound, 1⟩) ∧
    (SurfaceRefusedUnder .checked r"fn main() -> u8 { return 42u8 + y; }"
        ⟨``Slice0Rules.ExpectedTypeLiteral, 1⟩ ∧
      SurfaceRefusedUnder .unchecked r"fn main() -> u8 { return 42u8 + y; }"
        ⟨``Slice0Rules.ExpectedTypeLiteral, 1⟩) :=
  ⟨refusedBoth (by decide +kernel) (by decide +kernel) (by decide +kernel),
    refusedBoth (by decide +kernel) (by decide +kernel) (by decide +kernel)⟩

-- Precedence across statements: an unbound operand in a binding precedes a statement after the
-- return.
example : SurfaceRefusedUnder .checked r"fn main() -> u8 { let x: u8 = y; return x; return 7; }"
      ⟨``Slice0Rules.LocalBound, 1⟩ ∧
    SurfaceRefusedUnder .unchecked r"fn main() -> u8 { let x: u8 = y; return x; return 7; }"
      ⟨``Slice0Rules.LocalBound, 1⟩ :=
  refusedBoth (by decide +kernel) (by decide +kernel) (by decide +kernel)

/-- The production run refuses `text` with a failure whose source cause reports `rule`, and the
run's verdict holds. -/
def ReportedUnder (route : Route) (text : String) (rule : RuleId) : Prop :=
  ∃ failure cause, Driver.run (Driver.production profile) route (sourceOf text) = .error failure ∧
    failure.sourceCause = some cause ∧ cause.rule = rule ∧
    Verdict profile route (sourceOf text) failure

private theorem reportedUnder_of_sparse {route : Route} {text : String} {rule : RuleId}
    (reported : sourceRuleSparse route text = some rule) : ReportedUnder route text rule := by
  unfold sourceRuleSparse at reported
  split at reported
  · rename_i failure sparse
    have ran := Driver.KernelEval.run_of_sparse sparse
    cases cause : failure.sourceCause with
    | none => rw [cause] at reported; cases reported
    | some cause' =>
      rw [cause] at reported
      exact ⟨failure, cause', ran, cause, Option.some.inj reported, refusal_sound ran⟩
  · cases reported

-- Slice0Rules.Lexed@2: a decimal literal with a leading zero has no lexical derivation.
example : SurfaceRefusedUnder .checked r"fn main() -> u8 { return 042; }" ⟨``Slice0Rules.Lexed, 2⟩ ∧
    SurfaceRefusedUnder .unchecked r"fn main() -> u8 { return 042; }" ⟨``Slice0Rules.Lexed, 2⟩ ∧
    Accepted .checked r"fn main() -> u8 { return 42; }" ∧
    Accepted .unchecked r"fn main() -> u8 { return 42; }" :=
  ⟨lexicalRefusedUnder (issue := .integer .leadingZero) (by decide +kernel) (by decide +kernel)
      (fun _ different => by cases different),
    lexicalRefusedUnder (issue := .integer .leadingZero) (by decide +kernel) (by decide +kernel)
      (fun _ different => by cases different),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

/-- A refusal the run reports under a rule other than the digit limit's is forbidden by the
specification under exactly that rule: of `refusal_sound`'s classes, the source is in the slice-0
domain, the reported rule is not the digit limit's, and a backend failure reports no source cause. -/
private theorem exactRefusedUnder {route : Route} {text : String} {rule : RuleId}
    (reported : sourceRuleSparse route text = some rule)
    (notLimit : rule ≠ ⟨``Slice0Rules.WithinLimit, 1⟩) : SurfaceRefusedUnder route text rule := by
  obtain ⟨failure, cause, ran, some, sameRule⟩ := reported_of_sparse reported
  refine ⟨⟨failure, cause, ran, some, sameRule⟩, ?_⟩
  cases refusal_sound ran with
  | outsideDomain outside => exact (outside ⟨rfl, rfl⟩).elim
  | forbidden some' forbidden =>
    rw [some] at some'
    cases some'
    rw [← sameRule]
    exact only forbidden.forbids
  | digitLimit _ _ =>
    cases some
    exact (notLimit (by rw [← sameRule]; rfl)).elim
  | backendResource _ none _ | backendPolicy _ none _ | backendValidator _ none _ =>
    rw [some] at none
    cases none

/-! ### Core rules -/

-- Slice0Rules.LocalsUsed@1: a local never read.
example : SurfaceRefusedUnder .checked r"fn main() -> u8 { let x: u8 = 42; return 42; }"
      ⟨``Slice0Rules.LocalsUsed, 1⟩ ∧
    SurfaceRefusedUnder .unchecked r"fn main() -> u8 { let x: u8 = 42; return 42; }"
      ⟨``Slice0Rules.LocalsUsed, 1⟩ ∧
    Accepted .checked r"fn main() -> u8 { let x: u8 = 42; return x; }" ∧
    Accepted .unchecked r"fn main() -> u8 { let x: u8 = 42; return x; }" :=
  ⟨exactRefusedUnder (by decide +kernel) (by decide), exactRefusedUnder (by decide +kernel) (by decide),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.AdmittedProduction@3, eligibility alone: the parser-stage judgments of a struct
-- pattern and of a typed name, in programs that differ only in the binding form. The parser stage
-- forbids the struct pattern under `AdmittedProduction@3`, and forbids the typed name under no
-- rule: the registered lexer and slice-0 parser accept it (`not_parseForbids_of_parsed`), whatever
-- later stages decide.
example : ParseForbids (sourceOf r"fn main() -> u8 { let x {} = 42; return 42; }")
      ⟨``Slice0Rules.AdmittedProduction, 3⟩ ∧
    ∀ rule, ¬ ParseForbids (sourceOf r"fn main() -> u8 { let x: u8 = 42; return 42; }") rule := by
  obtain ⟨-, -, -, -, -, forbidden⟩ := parseForbids_of_sparse (route := .checked)
    (rule := ⟨``Slice0Rules.AdmittedProduction, 3⟩)
    (text := r"fn main() -> u8 { let x {} = 42; return 42; }") (by decide +kernel)
  exact ⟨forbidden, fun _ => not_parseForbids_of_sparse (by decide +kernel)⟩

-- Slice0Rules.LiteralTyped@1: a literal outside `u8`.
example : SurfaceRefusedUnder .checked r"fn main() -> u8 { return 256; }" ⟨``Slice0Rules.LiteralTyped, 1⟩ ∧
    SurfaceRefusedUnder .unchecked r"fn main() -> u8 { return 256; }" ⟨``Slice0Rules.LiteralTyped, 1⟩ ∧
    Accepted .checked r"fn main() -> u8 { return 255; }" ∧
    Accepted .unchecked r"fn main() -> u8 { return 255; }" :=
  ⟨exactRefusedUnder (by decide +kernel) (by decide), exactRefusedUnder (by decide +kernel) (by decide),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Precedence within the Core stage: a literal outside `u8` in the first statement precedes the
-- local the return leaves unused.
example : SurfaceRefusedUnder .checked r"fn main() -> u8 { let x: u8 = 256; return 42; }"
      ⟨``Slice0Rules.LiteralTyped, 1⟩ ∧
    SurfaceRefusedUnder .unchecked r"fn main() -> u8 { let x: u8 = 256; return 42; }"
      ⟨``Slice0Rules.LiteralTyped, 1⟩ :=
  ⟨exactRefusedUnder (by decide +kernel) (by decide), exactRefusedUnder (by decide +kernel) (by decide)⟩

-- Slice0Rules.AdditionFits@1 (the checked route's static arithmetic policy): the checked route
-- refuses a constant sum outside `u8`, and the near-miss fits. The unchecked route checks the sum
-- at run time (it traps on overflow), so it accepts the overflowing sum itself and the
-- specification forbids it there under no rule.
example : SurfaceRefusedUnder .checked r"fn main() -> u8 { return 200 + 56; }" ⟨``Slice0Rules.AdditionFits, 1⟩ ∧
    Accepted .checked r"fn main() -> u8 { return 200 + 55; }" ∧
    Accepted .unchecked r"fn main() -> u8 { return 200 + 56; }" :=
  ⟨exactRefusedUnder (by decide +kernel) (by decide),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- At most one rule per route (`forbids_unique` fixes the route): the two routes forbid the same
-- program under different rules. The checked route refuses the overflowing constant sum under
-- `AdditionFits@1` alone; the unchecked route checks the sum at run time and refuses the local
-- the return leaves unread, under `LocalsUsed@1` alone. The rules differ.
example : SurfaceRefusedUnder .checked r"fn main() -> u8 { let x: u8 = 200 + 56; return 42; }"
      ⟨``Slice0Rules.AdditionFits, 1⟩ ∧
    SurfaceRefusedUnder .unchecked r"fn main() -> u8 { let x: u8 = 200 + 56; return 42; }"
      ⟨``Slice0Rules.LocalsUsed, 1⟩ ∧
    (⟨``Slice0Rules.AdditionFits, 1⟩ : RuleId) ≠ ⟨``Slice0Rules.LocalsUsed, 1⟩ :=
  ⟨exactRefusedUnder (by decide +kernel) (by decide), exactRefusedUnder (by decide +kernel) (by decide),
    by decide⟩

/-! ### Primary locations -/

/-- Bytes `start` to `stop` of a one-line entry file. -/
private def at' (start stop : Nat) : FileSpan := ⟨⟨0⟩, start, stop, 1, start + 1⟩

/-- The rule and primary span a sparse run of `text` reports, if it fails with a source cause. -/
private def locatedSparse (route : Route) (text : String) : Option (RuleId × FileSpan) :=
  match Driver.KernelEval.runSparse (Driver.production profile) route (sourceOf text) with
  | some (.error failure) => failure.sourceCause.map fun cause => (cause.rule, cause.primary)
  | _ => none

/-- The production run refuses `text` under `rule` at `location`, and the specification forbids
`text` under `rule` at `location`. -/
def LocatedUnder (route : Route) (text : String) (rule : RuleId) (location : FileSpan) : Prop :=
  (∃ failure cause, Driver.run (Driver.production profile) route (sourceOf text) = .error failure ∧
    failure.sourceCause = some cause ∧ cause.rule = rule ∧ cause.primary = location) ∧
  ForbidsAt reportedLocations route (sourceOf text) rule location

/-- `LocatedUnder`, and the specification's verdict is located nowhere else. -/
def OnlyLocatedUnder (route : Route) (text : String) (rule : RuleId) (location : FileSpan) : Prop :=
  LocatedUnder route text rule location ∧
  ∀ other elsewhere, ForbidsAt reportedLocations route (sourceOf text) other elsewhere →
    other = rule ∧ elsewhere = location

/-- The location `refusal_sound` gives the run's refusal. -/
private theorem located_of_sparse {route : Route} {text : String} {rule : RuleId} {location : FileSpan}
    (reported : locatedSparse route text = some (rule, location))
    (notLimit : rule ≠ ⟨``Slice0Rules.WithinLimit, 1⟩) : LocatedUnder route text rule location := by
  unfold locatedSparse at reported
  split at reported
  · rename_i failure sparse
    have ran := Driver.KernelEval.run_of_sparse sparse
    obtain ⟨cause, some', same⟩ := Option.map_eq_some_iff.mp reported
    cases same
    refine ⟨⟨failure, cause, ran, some', rfl, rfl⟩, ?_⟩
    cases refusal_sound ran with
    | outsideDomain outside => exact (outside ⟨rfl, rfl⟩).elim
    | forbidden some'' forbidden =>
      rw [some'] at some''
      cases some''
      exact forbidden
    | digitLimit _ _ =>
      cases some'
      exact (notLimit rfl).elim
    | backendResource _ none _ | backendPolicy _ none _ | backendValidator _ none _ =>
      rw [some'] at none
      cases none
  · cases reported

private theorem only_located {route : Route} {text : String} {rule : RuleId} {location : FileSpan}
    (reported : locatedSparse route text = some (rule, location))
    (notLimit : rule ≠ ⟨``Slice0Rules.WithinLimit, 1⟩) : OnlyLocatedUnder route text rule location :=
  have located := located_of_sparse reported notLimit
  ⟨located, fun _ _ other =>
    have ⟨sameRule, sameLocation⟩ := forbidsAt_unique located.2 other
    ⟨sameRule.symm, sameLocation.symm⟩⟩

-- The decided freeze table (docs/decisions.md#decided-2026-11-28-refusal-precedence): each row's
-- rule at its bytes, on both routes.
example : ∀ route,
    OnlyLocatedUnder route r"fn main() -> u8 { return ; @ }" ⟨``Slice0Rules.Lexed, 2⟩ (at' 27 28) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { return ; }" ⟨``Slice0Rules.Parsed, 1⟩ (at' 25 26) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { return missing }" ⟨``Slice0Rules.Parsed, 1⟩ (at' 33 34) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { let Option {} = 1" ⟨``Slice0Rules.Parsed, 1⟩ (at' 35 35) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { return missing; }" ⟨``Slice0Rules.LocalBound, 1⟩ (at' 25 32) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { let Option {} = 1; return 0; }"
      ⟨``Slice0Rules.AdmittedProduction, 3⟩ (at' 29 30) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { let Option: u8 = 1; return Option; }"
      ⟨``Slice0Rules.UnreservedLocal, 2⟩ (at' 22 28) := by
  intro route
  cases route <;>
    exact ⟨only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide)⟩

-- A lexical refusal has one location, both ends of it (`Concrete.Lex.LexicalStop.unique`): of the
-- spans starting at the `@`, the verdict admits only the one character. A longer, empty, reversed or
-- past-the-end span is not a location of the verdict, and neither is a later start.
example : ∀ route start stop,
    ForbidsAt reportedLocations route (sourceOf r"fn main() -> u8 { return ; @ }")
      ⟨``Slice0Rules.Lexed, 2⟩ (at' start stop) → start = 27 ∧ stop = 28 := by
  intro route start stop other
  have only : OnlyLocatedUnder route r"fn main() -> u8 { return ; @ }" ⟨``Slice0Rules.Lexed, 2⟩
      (at' 27 28) := by
    cases route <;> exact only_located (by decide +kernel) (by decide)
  have same := (only.2 _ _ other).2
  exact ⟨congrArg (·.startOffset) same, congrArg (·.endOffset) same⟩

-- What is reported today inside a refused unit (finding F3): a leading zero at the second digit, a
-- missing digit at what stands in its place, a word that is no suffix whole, a string at the
-- escape's letter and at the end of the file, a byte literal at the missing quote, and a comment at
-- the forbidden scalar.
example : ∀ route,
    OnlyLocatedUnder route r"fn main() -> u8 { return 042; }" ⟨``Slice0Rules.Lexed, 2⟩ (at' 26 27) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { return 0x; }" ⟨``Slice0Rules.Lexed, 2⟩ (at' 27 28) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { return 1u99; }" ⟨``Slice0Rules.Lexed, 2⟩ (at' 26 29) ∧
    OnlyLocatedUnder route r#"fn main() -> u8 { return "a\q"; }"# ⟨``Slice0Rules.Lexed, 2⟩ (at' 28 29) ∧
    OnlyLocatedUnder route r#"fn main() -> u8 { return "a"# ⟨``Slice0Rules.Lexed, 2⟩ (at' 27 27) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { return '\n; }" ⟨``Slice0Rules.Lexed, 2⟩ (at' 28 29) ∧
    OnlyLocatedUnder route (r"fn main() -> u8 { // a" ++ "\x01") ⟨``Slice0Rules.Lexed, 2⟩ (at' 22 23) := by
  intro route
  cases route <;>
    exact ⟨only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide)⟩

-- The freeze table's `AdditionFits@1`, at the `+` of the checked route.
example : OnlyLocatedUnder .checked r"fn main() -> u8 { return 255 + 1; }" ⟨``Slice0Rules.AdditionFits, 1⟩
    (at' 29 30) :=
  only_located (by decide +kernel) (by decide)

-- The other rules the precedence decision locates: a statement after `return`, and `}`.
example : ∀ route,
    OnlyLocatedUnder route r"fn main() -> u8 { return 42; return 7; }" ⟨``Slice0Rules.ReachableBody, 1⟩
      (at' 29 38) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { let x: u8 = 42; }" ⟨``Slice0Rules.Returns, 1⟩ (at' 34 35) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { return 0x2a; }" ⟨``Slice0Rules.DecimalLiteral, 1⟩
      (at' 25 29) := by
  intro route
  cases route <;>
    exact ⟨only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide)⟩

-- What is reported today for the rules whose location no decision fixes (findings in
-- `Concrete/Driver/Refusals.lean`): the entry name, the second binder, the suffixed literal, the
-- literal outside `u8`, and for an unused local the `return` (finding F1).
example : ∀ route,
    OnlyLocatedUnder route r"fn mian() -> u8 { return 42; }" ⟨``Slice0Rules.EntryName, 1⟩ (at' 3 7) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { let x: u8 = 42; let x: u8 = x; return x; }"
      ⟨``Slice0Rules.FreshLocal, 1⟩ (at' 38 39) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { return 1 + 42u8; }" ⟨``Slice0Rules.ExpectedTypeLiteral, 1⟩
      (at' 29 33) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { return 1 + 256; }" ⟨``Slice0Rules.LiteralTyped, 1⟩
      (at' 29 32) ∧
    OnlyLocatedUnder route r"fn main() -> u8 { let x: u8 = 42; return 42; }" ⟨``Slice0Rules.LocalsUsed, 1⟩
      (at' 34 44) := by
  intro route
  cases route <;>
    exact ⟨only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide),
      only_located (by decide +kernel) (by decide)⟩

/-! ### Resource and domain classes

For these refusals the control shows the run's failure and the verdict `refusal_sound` assigns it.
-/

/-- A decimal literal of exactly the scanner's digit bound (`Lex.integerDigitLimit`). -/
private def boundDigits : String := String.ofList (List.replicate Concrete.Lex.integerDigitLimit '9')

-- Slice0Rules.WithinLimit@1 (resource limit): one digit past the scanner's digit bound. At the
-- bound the registered lexer accepts the literal, so the control isolates the limit; that the
-- language forbids neither program for its length is the point of the resource class.
set_option maxHeartbeats 1000000 in
example : ReportedUnder .checked (r"fn main() -> u8 { return 9" ++ boundDigits ++ "; }")
      ⟨``Slice0Rules.WithinLimit, 1⟩ ∧
    ReportedUnder .unchecked (r"fn main() -> u8 { return 9" ++ boundDigits ++ "; }")
      ⟨``Slice0Rules.WithinLimit, 1⟩ ∧
    (Concrete.Lex.lexStream (sourceOf (r"fn main() -> u8 { return " ++ boundDigits ++ "; }"))).isOk =
      true :=
  ⟨reportedUnder_of_sparse (by decide +kernel), reportedUnder_of_sparse (by decide +kernel),
    by decide +kernel⟩

/-- The limit and span of the registered lexer's digit-limit refusal of `text`, if it refuses
with one. -/
private def digitLimitTag (text : String) : Option (Nat × ConcreteSpec.Surface0.Span) :=
  match Concrete.Lex.lexStream (sourceOf text) with
  | .error (.source (.lexical (.digitLimit limit) span)) => some (limit, span)
  | _ => none

/-- The registered lexer's digit-limit refusal at the span it reports carries the measurement
there (`measured_of_lexStream`). -/
private theorem measured_of_tag {text : String} {limit : Nat} {span : ConcreteSpec.Surface0.Span}
    (tagged : digitLimitTag text = some (limit, span)) :
    Concrete.Lex.lexStream (sourceOf text) = .error (.source (.lexical (.digitLimit limit) span)) ∧
      DigitLimitMeasured (sourceOf text) limit span := by
  unfold digitLimitTag at tagged
  split at tagged
  · rename_i limit' span' refused
    cases tagged
    exact ⟨refused, measured_of_lexStream refused⟩
  · cases tagged

/-- No digit-limit measurement holds for a source whose entry file decodes to at most
`Lex.integerDigitLimit` scalars: the measured run lies in the decoded scalars
(`Lex.digitRunExceeds_length`). -/
private theorem not_measured {text : String}
    (short : (match (sourceOf text).project.fileAt (sourceOf text).entryFile with
      | some file =>
        match Concrete.Lex.decodeUtf8 (ByteArray.mk file.source.toBytes.toArray).data.toList with
        | .ok scalars => decide (scalars.length ≤ Concrete.Lex.integerDigitLimit)
        | .error _ => true
      | none => true) = true) (limit : Nat) (span : ConcreteSpec.Surface0.Span) :
    ¬ DigitLimitMeasured (sourceOf text) limit span := by
  rintro ⟨rfl, file, found, exceeds⟩
  obtain ⟨scalars, decodes, over⟩ := Concrete.Lex.digitRunExceeds_length exceeds
  rw [found] at short
  dsimp only at short
  rw [Concrete.Lex.decode_ok_iff.mpr decodes] at short
  exact absurd (of_decide_eq_true short) (Nat.not_le.mpr over)

/-- No digit-limit measurement holds for a source whose entry file decodes to zero digits alone:
the literal through the first digit past the limit would start with two zeros, and no integer
literal does (`Lex.integerLiteral_not_zero_zero`). -/
private theorem not_measured_zeros {text : String}
    (zeros : (match (sourceOf text).project.fileAt (sourceOf text).entryFile with
      | some file =>
        match Concrete.Lex.decodeUtf8 (ByteArray.mk file.source.toBytes.toArray).data.toList with
        | .ok scalars => scalars.all (· == 48)
        | .error _ => true
      | none => true) = true) (limit : Nat) (span : ConcreteSpec.Surface0.Span) :
    ¬ DigitLimitMeasured (sourceOf text) limit span := by
  rintro ⟨rfl, file, found, scalars, decodes, -, before, radix, digitInput, digits, rest, split, -, run,
    over, literal, -⟩
  rw [found] at zeros
  dsimp only at zeros
  rw [Concrete.Lex.decode_ok_iff.mpr decodes] at zeros
  have zero : ∀ c ∈ before ++ (radix.basePrefix ++ (digits ++ rest)), c = 48 := by
    rw [← Concrete.Lex.digitRun_split run, ← split]
    intro c member
    simpa using List.all_eq_true.mp zeros c member
  have over : Concrete.Lex.integerDigitLimit < digits.length := Nat.lt_of_not_le over
  cases radix with
  | binary => exact absurd (zero 98 (by simp [ConcreteSpec.Surface0.Radix.basePrefix])) (by decide)
  | octal => exact absurd (zero 111 (by simp [ConcreteSpec.Surface0.Radix.basePrefix])) (by decide)
  | hexadecimal => exact absurd (zero 120 (by simp [ConcreteSpec.Surface0.Radix.basePrefix])) (by decide)
  | decimal =>
    rcases digits with _ | ⟨a, _ | ⟨b, digits⟩⟩
    · exact absurd over (Nat.not_lt.mpr (Nat.zero_le _))
    · exact absurd over (Nat.not_lt.mpr (show 1 ≤ Concrete.Lex.integerDigitLimit by decide))
    · have ha : a = 48 := zero a (by simp)
      have hb : b = 48 := zero b (by simp)
      subst ha hb
      exact Concrete.Lex.integerLiteral_not_zero_zero literal

/-- A source span of one digit, starting at byte `start`. -/
private def digitAt (start : Nat) : ConcreteSpec.Surface0.Span := ⟨start, start + 1, 1, start + 1, ⟨0⟩⟩

/-- The radices of integer literals. -/
private def radices : List ConcreteSpec.Surface0.Radix := [.decimal, .binary, .octal, .hexadecimal]

/-- Where a run of digits starts: if `excess` follows `X` in `scalars`, its scalars are all
digits, it reaches past offset `j`, the scalar at `j` is no digit and no digit follows offset
`j + 1 + excess.length`, then the run starts at `j + 1`. -/
private theorem run_starts {digit : Nat → Prop} {scalars X excess : List Nat} {j : Nat}
    (within : X ++ excess <+: scalars) (digits : ∀ d ∈ excess, digit d) (long : j < excess.length)
    (left : ∀ a ∈ (scalars.drop j).take 1, ¬ digit a)
    (right : ∀ a ∈ scalars.drop (j + 1 + excess.length), ¬ digit a) : X.length = j + 1 := by
  obtain ⟨tail, rfl⟩ := within
  rcases Nat.lt_trichotomy X.length (j + 1) with short | same | far
  · -- The scalar at `j` is a digit of the run.
    have at_j : excess[j - X.length] ∈ ((X ++ excess ++ tail).drop j).take 1 := by
      rw [List.mem_iff_getElem?]
      refine ⟨0, ?_⟩
      rw [List.getElem?_take_of_lt (by omega), List.getElem?_drop, Nat.add_zero, List.append_assoc,
        List.getElem?_append_right (by omega), List.getElem?_append_left (by omega)]
      simp
    exact (left _ at_j (digits _ (List.getElem_mem _))).elim
  · exact same
  · -- The run's last digit lies past offset `j + 1 + excess.length`.
    have last : excess[excess.length - 1] ∈ (X ++ excess ++ tail).drop (j + 1 + excess.length) := by
      rw [List.mem_iff_getElem?]
      refine ⟨X.length + (excess.length - 1) - (j + 1 + excess.length), ?_⟩
      rw [List.getElem?_drop, show j + 1 + excess.length + (X.length + (excess.length - 1) -
          (j + 1 + excess.length)) = X.length + (excess.length - 1) by omega, List.append_assoc,
        List.getElem?_append_right (by omega), List.getElem?_append_left (by omega)]
      simp
    exact (right _ last (digits _ (List.getElem_mem _))).elim

/-- Linear facts about the decoded scalars `scalars` of file `fileId` that locate a digit-limit
measurement: `j < Lex.integerDigitLimit + 1`; the scalar at `j` is no digit of any radix, and no
scalar from offset `j + 1 + (Lex.integerDigitLimit + 1)` on is; of the radix prefixes, only the
decimal radix's (empty) one ends the first `j + 1` scalars; and the first digit past the limit in
the `Lex.integerDigitLimit + 1` scalars after offset `j`, read as decimal, is at `target`. -/
private def RunAt (fileId : ConcreteSpec.Core.FileId) (scalars : List Nat) (j : Nat)
    (target : ConcreteSpec.Surface0.Span) : Prop :=
  j < Concrete.Lex.integerDigitLimit + 1 ∧
    (∀ a ∈ (scalars.drop j).take 1, ∀ radix ∈ radices, ¬ ConcreteSpec.Surface0.BaseDigit radix a) ∧
    (∀ a ∈ scalars.drop (j + 1 + (Concrete.Lex.integerDigitLimit + 1)), ∀ radix ∈ radices,
      ¬ ConcreteSpec.Surface0.BaseDigit radix a) ∧
    (∀ radix ∈ radices, radix.basePrefix <:+ scalars.take (j + 1) → radix = .decimal) ∧
    Concrete.Lex.excessDigitSpan fileId ((scalars.take (j + 1)).foldl ConcreteSpec.Surface0.Position.advance {})
      .decimal ((scalars.drop (j + 1)).take (Concrete.Lex.integerDigitLimit + 1))
      Concrete.Lex.integerDigitLimit = target

private instance (fileId : ConcreteSpec.Core.FileId) (scalars : List Nat) (j : Nat)
    (target : ConcreteSpec.Surface0.Span) : Decidable (RunAt fileId scalars j target) := by
  unfold RunAt
  infer_instance

/-- Every digit-limit measurement of `text` is at `target` when the decoded entry file has the
facts `RunAt` at `j`: the measured literal's radix prefix and first `Lex.integerDigitLimit + 1`
digits lie in the decoded scalars (`Lex.digitRunExceeds_located`), so they start at `j + 1`
(`run_starts`), in the decimal radix, and the span is the one `RunAt` computes. -/
private theorem measured_at {text : String} {target : ConcreteSpec.Surface0.Span} (j : Nat)
    (located : (match (sourceOf text).project.fileAt (sourceOf text).entryFile with
      | some file =>
        match Concrete.Lex.decodeUtf8 (ByteArray.mk file.source.toBytes.toArray).data.toList with
        | .ok scalars => decide (RunAt (sourceOf text).entryFile scalars j target)
        | .error _ => false
      | none => false) = true) {limit : Nat} {span : ConcreteSpec.Surface0.Span}
    (measured : DigitLimitMeasured (sourceOf text) limit span) : span = target := by
  obtain ⟨rfl, file, found, exceeds⟩ := measured
  obtain ⟨scalars, decodes, before, radix, excess, within, length, digits, rfl⟩ :=
    Concrete.Lex.digitRunExceeds_located exceeds
  rw [found] at located
  dsimp only at located
  rw [Concrete.Lex.decode_ok_iff.mpr decodes] at located
  obtain ⟨long, left, right, decimal, located⟩ := of_decide_eq_true located
  have listed : radix ∈ radices := by cases radix <;> decide
  have start : (before ++ radix.basePrefix).length = j + 1 :=
    run_starts (digit := ConcreteSpec.Surface0.BaseDigit radix) (by simpa using within) digits
      (by omega) (fun a member => left a member radix listed)
      (fun a member => right a (by rwa [length] at member) radix listed)
  obtain ⟨tail, rfl⟩ := within
  have regroup : before ++ (radix.basePrefix ++ excess) ++ tail =
      (before ++ radix.basePrefix) ++ (excess ++ tail) := by simp
  rw [regroup, ← start, List.take_left] at decimal located
  rw [List.drop_left, ← length, List.take_left] at located
  obtain rfl := decimal radix listed ⟨before, rfl⟩
  simpa [ConcreteSpec.Surface0.Radix.basePrefix] using located

/-- The over-limit literal: it starts at byte 25 and has one digit more than the scanner's digit
bound. -/
private def overLimit : String := r"fn main() -> u8 { return 9" ++ boundDigits ++ "; }"

/-- A weakening of the digit-limit measurement: some span of the source is measured, and `span`
starts no earlier than `limit`. It admits spans the measurement excludes. -/
private def WeakMeasured (input : Source) (limit : Nat) (span : ConcreteSpec.Surface0.Span) : Prop :=
  (∃ measured, DigitLimitMeasured input limit measured) ∧ limit ≤ span.start

-- The digit limit is a measurement, not a tag. The over-limit literal's digits run from byte 25
-- through byte 1049, so its first digit past the limit is at [1049, 1050). The registered lexer's
-- digit-limit refusal reports exactly that span and carries the measurement there, and every
-- digit-limit measurement of the source is at that span (`measured_at`): the adjacent digit at
-- [1048, 1049) is no measured location. The weakening `WeakMeasured` admits [1048, 1049), so it
-- fails this control. A radix prefix with no digits is a malformed token: no digit-limit verdict
-- covers it, whatever limit and span a scanner tagged it with, and the run refuses it under
-- `Lexed@2`, exactly.
set_option maxHeartbeats 1000000 in
example : (Concrete.Lex.lexStream (sourceOf overLimit) =
        .error (.source (.lexical (.digitLimit Concrete.Lex.integerDigitLimit) (digitAt 1049))) ∧
        DigitLimitMeasured (sourceOf overLimit) Concrete.Lex.integerDigitLimit (digitAt 1049)) ∧
    (∀ limit span, DigitLimitMeasured (sourceOf overLimit) limit span → span = digitAt 1049) ∧
    ¬ DigitLimitMeasured (sourceOf overLimit) Concrete.Lex.integerDigitLimit (digitAt 1048) ∧
    WeakMeasured (sourceOf overLimit) Concrete.Lex.integerDigitLimit (digitAt 1048) ∧
    (∀ limit span, ¬ DigitLimitMeasured (sourceOf r"fn main() -> u8 { return 0x; }") limit span) ∧
    SurfaceRefusedUnder .checked r"fn main() -> u8 { return 0x; }" ⟨``Slice0Rules.Lexed, 2⟩ := by
  have reported := measured_of_tag (text := overLimit) (limit := Concrete.Lex.integerDigitLimit)
    (span := digitAt 1049) (by decide +kernel)
  have located : ∀ limit span, DigitLimitMeasured (sourceOf overLimit) limit span → span = digitAt 1049 :=
    fun _ _ => measured_at 24 (by decide +kernel)
  exact ⟨reported, located,
    fun adjacent => absurd (located _ _ adjacent) (by decide),
    ⟨⟨_, reported.2⟩, by decide⟩,
    not_measured (by decide +kernel), exactRefusedUnder (by decide +kernel) (by decide)⟩

/-- `Lex.integerDigitLimit + 1` zero digits: a decimal run longer than the limit whose first two
digits are already a leading zero. -/
private def zeroRun : String := String.ofList (List.replicate (Concrete.Lex.integerDigitLimit + 1) '0')

/-- The registered lexer refuses `text` with a decimal leading zero. -/
private def leadingZeroTag (text : String) : Bool :=
  match Concrete.Lex.lexStream (sourceOf text) with
  | .error (.source (.lexical (.integer .leadingZero) _)) => true
  | _ => false

-- A digit run longer than the limit is not a digit-limit refusal when the literal is malformed
-- before the first digit past the limit: the registered lexer reports a leading zero on the zero
-- run, the run refuses it under `Lexed@2`, exactly, and no digit-limit verdict covers it, whatever
-- limit and span it carries (`not_measured_zeros`).
set_option maxHeartbeats 1000000 in
example : leadingZeroTag zeroRun = true ∧
    SurfaceRefusedUnder .checked zeroRun ⟨``Slice0Rules.Lexed, 2⟩ ∧
    ∀ limit span, ¬ Verdict profile .checked (sourceOf zeroRun)
      (.lex (.source (.lexical (.digitLimit limit) span))) := by
  have refused : SurfaceRefusedUnder .checked zeroRun ⟨``Slice0Rules.Lexed, 2⟩ :=
    exactRefusedUnder (by decide +kernel) (by decide)
  refine ⟨by decide +kernel, refused, fun limit span verdict => ?_⟩
  cases verdict with
  | outsideDomain outside => exact outside ⟨rfl, rfl⟩
  | forbidden reported forbidden =>
    cases reported
    have same := refused.2.2 _ forbidden.forbids
    change (⟨``Slice0Rules.WithinLimit, 1⟩ : RuleId) = _ at same
    exact absurd same (by decide)
  | digitLimit _ measured => exact not_measured_zeros (by decide +kernel) limit span measured

/-- A source whose entry file is missing. -/
private def missingEntry (text : String) : Source := { sourceOf text with entryFile := ⟨1⟩ }

/-- A missing entry file is outside the slice-0 domain, and the specification forbids the source
under no rule: every `Forbids` constructor reads the entry file. -/
private theorem not_forbids_missing {route : Route} {input : Source} {rule : RuleId}
    (missing : (input.project.fileAt input.entryFile).isSome = false) : ¬ Forbids route input rule := by
  intro forbidden
  have file : ∃ file, input.project.fileAt input.entryFile = some file := by
    cases forbidden with
    | lexical _ found _ => exact ⟨_, found⟩
    | parse parseForbidden =>
      cases parseForbidden with
      | malformed _ lexes _ | outsideProduction _ lexes _ _ _ | nonDecimal _ lexes _ _ _ =>
        obtain ⟨file, found, -⟩ := lexes
        exact ⟨file, found⟩
    | surface _ lexes _ _ | core _ lexes _ _ _ =>
      obtain ⟨file, found, -⟩ := lexes
      exact ⟨file, found⟩
  obtain ⟨_, found⟩ := file
  rw [found] at missing
  cases missing

/-- The run on `input` stops at the registered lexer with a missing entry file. -/
private def missingSparse (route : Route) (input : Source) : Bool :=
  match Driver.KernelEval.runSparse (Driver.production profile) route input with
  | some (.error (.lex (.missingFile _))) => true
  | _ => false

private theorem missing_of_sparse {route : Route} {input : Source} (h : missingSparse route input = true) :
    ∃ file, Driver.run (Driver.production profile) route input = .error (.lex (.missingFile file)) := by
  unfold missingSparse at h
  split at h
  · rename_i file sparse
    exact ⟨file, Driver.KernelEval.run_of_sparse sparse⟩
  · cases h

/-- The entry file of `missingEntry` is missing. -/
private theorem missing :
    ((missingEntry r"fn main() -> u8 { return 42; }").project.fileAt
      (missingEntry r"fn main() -> u8 { return 42; }").entryFile).isSome = false := by
  decide +kernel

-- Outside the domain: with the entry file missing, the run refuses before lexing, the input is
-- outside the slice-0 domain (`Verdict.outsideDomain`'s premise), and the specification forbids
-- it under no rule. The same text as the entry file is accepted.
example : (∃ file, Driver.run (Driver.production profile) .checked (missingEntry r"fn main() -> u8 { return 42; }") =
        .error (.lex (.missingFile file))) ∧
    ¬ (Source.WF (missingEntry r"fn main() -> u8 { return 42; }") ∧
      (missingEntry r"fn main() -> u8 { return 42; }").slice = slice0) ∧
    (∀ rule, ¬ Forbids .checked (missingEntry r"fn main() -> u8 { return 42; }") rule) ∧
    Accepted .checked r"fn main() -> u8 { return 42; }" :=
  ⟨missing_of_sparse (by decide +kernel), fun ⟨wf, _⟩ => Bool.false_ne_true (missing.symm.trans wf),
    fun _ => not_forbids_missing missing,
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

/-- The production profile with no SSA validation budget. -/
private abbrev noWork : Profile := { profile with maxSSAWork := 0 }

/-- The refusal of the SSA work budget at `noWork`: it stops at the first unit past the limit 0. -/
private def noWorkRefusal : ResourceRefusal := ⟨⟨``Profile.maxSSAWork, 1⟩, 1, 0⟩

/-- The run at `noWork` stops at a backend stage with `noWorkRefusal`. -/
private def resourceSparse (route : Route) (text : String) : Bool :=
  match Driver.KernelEval.runSparse (Driver.production noWork) route (sourceOf text) with
  | some (.error (.stage (.resource bound))) => decide (bound.rule = noWorkRefusal.rule ∧ bound.measured = 1 ∧ bound.limit = 0)
  | _ => false

/-- A backend resource refusal is classified as a backend resource refusal, so the front end
accepts the program: of `refusal_sound`'s classes, the source is in the slice-0 domain, a backend
failure reports no source cause, and a resource refusal is in the resource class. -/
private theorem backend_of_sparse {route : Route} {text : String} (h : resourceSparse route text = true) :
    Driver.run (Driver.production noWork) route (sourceOf text) = .error (.stage (.resource noWorkRefusal)) ∧
      (Failure.stage (.resource noWorkRefusal)).sourceCause = none ∧ FrontAccepts noWork route (sourceOf text) ∧
      backendClass (.resource noWorkRefusal) = .resource := by
  unfold resourceSparse at h
  split at h
  · rename_i bound sparse
    obtain rfl : bound = noWorkRefusal := by
      obtain ⟨_, _, _⟩ := bound
      obtain ⟨rfl, rfl, rfl⟩ := of_decide_eq_true h
      rfl
    have ran := Driver.KernelEval.run_of_sparse sparse
    refine ⟨ran, rfl, ?_, rfl⟩
    cases refusal_sound ran with
    | outsideDomain outside => exact (outside ⟨rfl, rfl⟩).elim
    | forbidden reported _ => cases reported
    | backendResource accepted _ _ => exact accepted
    | backendPolicy _ _ cls => cases cls
    | backendValidator _ _ cls => cases cls
  · cases h

-- A backend refusal: with no SSA validation budget, the run refuses a program the front end accepts
-- with a resource limit that reports no source cause (`Verdict.backendResource`). At the production
-- profile the run accepts the program, so the specification forbids it under no rule.
example : (Driver.run (Driver.production noWork) .checked (sourceOf r"fn main() -> u8 { return 42; }") =
        .error (.stage (.resource noWorkRefusal)) ∧ (Failure.stage (.resource noWorkRefusal)).sourceCause = none ∧
        FrontAccepts noWork .checked (sourceOf r"fn main() -> u8 { return 42; }") ∧
        backendClass (.resource noWorkRefusal) = .resource) ∧
    Accepted .checked r"fn main() -> u8 { return 42; }" :=
  ⟨backend_of_sparse (by decide +kernel),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

/-- Two resource refusals with different rule names are different. -/
private theorem otherBudget {a b : ResourceRefusal} {goal : Prop}
    (same : StageFailure.resource a = .resource b) (other : a.rule.name ≠ b.rule.name) : goal := by
  cases same; exact (other rfl).elim

-- No over-refusal, at a budget: with no SSA validation budget, `accepted_or_stopped` leaves the run
-- of a program no rule forbids only its named stops, and this one is the SSA work budget, with the
-- work the check of the run's own program needs. The premise that no rule forbids the program comes
-- from its acceptance at the production profile: `Forbids` does not mention the profile.
example : ∃ memory units out,
    NoOverRefusal.RunMemory noWork memory .checked (sourceOf r"fn main() -> u8 { return 42; }") ∧
    NoOverRefusal.RenamingWork memory units out ∧ 0 < units := by
  obtain ⟨ran, -⟩ := backend_of_sparse (route := .checked)
    (text := r"fn main() -> u8 { return 42; }") (by decide +kernel)
  have accepted : Accepted .checked r"fn main() -> u8 { return 42; }" :=
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))
  rcases NoOverRefusal.accepted_or_stopped (profile := noWork) (route := .checked)
      (input := sourceOf r"fn main() -> u8 { return 42; }") rfl rfl accepted.2 with
    ⟨_, ok⟩ | ⟨_, _, limited, -⟩ | ⟨failure, refused, memory, computed, stop⟩
  · rw [ran] at ok; cases ok
  · rw [ran] at limited; cases limited
  · rw [ran] at refused
    cases refused
    generalize same : StageFailure.resource noWorkRefusal = failure at stop
    cases stop with
    | ssaWork needs over => exact ⟨memory, _, _, computed, needs, over⟩
    | frameSlots => exact otherBudget same (by
        dsimp only [noWorkRefusal, BIR.Build.frameSlotRefusal, LCBInput.trapCapacityRefusal]; decide)
    | trapSites => exact otherBudget same (by
        dsimp only [noWorkRefusal, BIR.Build.frameSlotRefusal, LCBInput.trapCapacityRefusal]; decide)
    | lcbJob => cases same

-- A measurement at or below its limit is not a budget stop, for any run. Work: when the check of the
-- run's program needs no more than the budget, the work refusal is not a `BudgetStop`.
example {profile : Profile} {memory : Memory.ReferenceSSA.EarlyMem slice0 profile} {units : Nat} {out}
    (needs : NoOverRefusal.RenamingWork memory units out) (within : units ≤ profile.maxSSAWork) (actual : Nat) :
    ¬ NoOverRefusal.BudgetStop profile memory
      (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, actual, profile.maxSSAWork⟩) := by
  generalize same : StageFailure.resource _ = failure
  intro stop
  cases stop with
  | ssaWork needs' over => rw [(needs.unique needs').1] at within; omega
  | frameSlots => exact otherBudget same (by
          dsimp only [noWorkRefusal, BIR.Build.frameSlotRefusal, LCBInput.trapCapacityRefusal]; decide)
  | trapSites => exact otherBudget same (by
          dsimp only [noWorkRefusal, BIR.Build.frameSlotRefusal, LCBInput.trapCapacityRefusal]; decide)
  | lcbJob => cases same

-- Frame slots: when the run's SSA fits the limit, no frame-slot refusal is a `BudgetStop`.
example {profile : Profile} {memory : Memory.ReferenceSSA.EarlyMem slice0 profile} {ssa}
    (built : (registry (Driver.production profile)).buildSSA.run memory = .ok ssa)
    (within : ssa.1.frameSlots ≤ profile.maxBIRSlots) (actual : Nat) :
    ¬ NoOverRefusal.BudgetStop profile memory
      (.resource (BIR.Build.frameSlotRefusal actual profile.maxBIRSlots)) := by
  generalize same : StageFailure.resource _ = failure
  intro stop
  cases stop with
  | ssaWork => exact otherBudget same (by
          dsimp only [noWorkRefusal, BIR.Build.frameSlotRefusal, LCBInput.trapCapacityRefusal]; decide)
  | frameSlots built' over => cases built.symm.trans built'; omega
  | trapSites => exact otherBudget same (by
          dsimp only [noWorkRefusal, BIR.Build.frameSlotRefusal, LCBInput.trapCapacityRefusal]; decide)
  | lcbJob => cases same

-- Trap sites: when the run's BIR fits the capacity, no trap-site refusal is a `BudgetStop`.
example {profile : Profile} {memory : Memory.ReferenceSSA.EarlyMem slice0 profile} {bir}
    (built : NoOverRefusal.RunBIR memory bir) (within : bir.sites.size ≤ LCBInput.trapCapacity) (actual : Nat) :
    ¬ NoOverRefusal.BudgetStop profile memory (.resource (LCBInput.trapCapacityRefusal actual)) := by
  generalize same : StageFailure.resource _ = failure
  intro stop
  cases stop with
  | ssaWork => exact otherBudget same (by
          dsimp only [noWorkRefusal, BIR.Build.frameSlotRefusal, LCBInput.trapCapacityRefusal]; decide)
  | frameSlots => exact otherBudget same (by
          dsimp only [noWorkRefusal, BIR.Build.frameSlotRefusal, LCBInput.trapCapacityRefusal]; decide)
  | trapSites built' over =>
    obtain ⟨_, first, second⟩ := built
    obtain ⟨_, first', second'⟩ := built'
    cases first.symm.trans first'
    cases second.symm.trans second'
    omega
  | lcbJob => cases same

-- LCB: no job-limit refusal whose measured size is within its limit, equality included, is a `BudgetStop`,
-- whatever the resource.
private theorem lcbWithin {profile : Profile} {memory : Memory.ReferenceSSA.EarlyMem slice0 profile}
    {resource : String} {measured limit : Nat} (within : measured ≤ limit) :
    ¬ NoOverRefusal.BudgetStop profile memory
      (.invalidLCBJob (.admission (.resourceLimit resource measured limit))) := by
  generalize same : StageFailure.invalidLCBJob _ = failure
  intro stop
  cases stop with
  | lcbJob _ _ _ over => cases same; omega
  | ssaWork | frameSlots | trapSites => cases same

-- The measured mutant: a validator that refuses above 12 blocks while reporting the limit 64 is not
-- covered on the 13 blocks it refuses.
example {profile : Profile} {memory : Memory.ReferenceSSA.EarlyMem slice0 profile} :
    ¬ NoOverRefusal.BudgetStop profile memory
      (.invalidLCBJob (.admission (.resourceLimit "blocks" 13 64))) :=
  lcbWithin (by decide)

/-- The unchecked route's front end accepts `text`, by the sparse engine's run. -/
private def coreSparseOk (text : String) : Bool :=
  match Driver.KernelEval.uncheckedCoreSparse (Driver.production profile) (sourceOf text) with
  | some (.ok _) => true
  | _ => false

private theorem frontAccepts_of_sparse {text : String} (h : coreSparseOk text = true) :
    FrontAccepts profile .unchecked (sourceOf text) := by
  unfold coreSparseOk at h
  split at h
  · rename_i core sparse
    exact ⟨core, Driver.KernelEval.uncheckedCore_of_sparse sparse⟩
  · cases h

-- The backend classes are restricted to failures that report no source cause. A stage failure
-- carrying a checker refusal (the unchecked route's form of a surface or Core refusal) of a
-- program the front end accepts is in a backend class (`backendClass` sends it to the validator
-- class) and is in the slice-0 domain, but no verdict covers it: only the restriction excludes
-- the backend classes, and the specification forbids the accepted program under no rule.
example : FrontAccepts profile .unchecked (sourceOf r"fn main() -> u8 { return 42; }") ∧
    ∀ cause, backendClass (.admission (.refused cause)) = .validator ∧
      ¬ Verdict profile .unchecked (sourceOf r"fn main() -> u8 { return 42; }")
        (.stage (.admission (.refused cause))) := by
  have accepted : Accepted .unchecked r"fn main() -> u8 { return 42; }" :=
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))
  refine ⟨frontAccepts_of_sparse (by decide +kernel), fun cause => ⟨rfl, fun verdict => ?_⟩⟩
  cases verdict with
  | outsideDomain outside => exact outside ⟨rfl, rfl⟩
  | forbidden _ forbidden => exact accepted.2 _ forbidden.forbids
  | backendResource _ none _ | backendPolicy _ none _ | backendValidator _ none _ => cases none

end ConcreteChecks.StageInterfaces.RefusalSpec
