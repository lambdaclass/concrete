import Concrete.Driver.Refusals
import ConcreteChecks.StageInterfaces.DriverRefusals

/-!
Controls for `Concrete.Driver.Refusals`: for each lexical, parser and surface rule, one program
the production run refuses under that rule, which the specification forbids under that rule
alone (`forbids_unique`), and a near-miss it accepts; and programs with two surface violations,
refused under the first in source order alone. Evidence comes from the
driver's own run (the kernel evaluates the chain with the parser run taken from the certified
sparse engine, `Driver.KernelEval.run_of_sparse`) and the module's theorems: the specification's
verdict on a lexical refusal is `lexical_forbids` applied to the registered lexer's refusal, on a
parser refusal `parse_refusal_sound` applied to that run, on a surface refusal `surface_forbids`
applied to the same lexer and parser outputs, and the near-miss is forbidden under no rule by
`not_forbids_of_ok`. Each near-miss changes only the violating text, plus, where
removing the violation leaves a local unused or unbound, the one use or binding that keeps the
near-miss inside slice 0.
-/

namespace ConcreteChecks.StageInterfaces.RefusalSpec

open Concrete Concrete.Driver Concrete.Driver.Refusals Concrete.Interfaces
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

private theorem refusedUnder_of_sparse {route : Route} {text : String} {rule : RuleId}
    (h : parseRuleSparse route text = some rule) : RefusedUnder route text rule := by
  unfold parseRuleSparse at h
  split at h
  · rename_i refusal sparse
    have ran := Driver.KernelEval.run_of_sparse sparse
    obtain ⟨cause, reported, parseForbidden⟩ := parse_refusal_sound rfl ran
    have forbidden : Forbids route (sourceOf text) cause.rule := .parse parseForbidden
    have citation : cause.rule = rule := by
      change (RefusalCause.ofParseRefusal? refusal).map (·.rule) = some rule at h
      change RefusalCause.ofParseRefusal? refusal = some cause at reported
      rw [reported] at h
      exact Option.some.inj h
    rw [citation] at forbidden parseForbidden
    exact ⟨⟨refusal, cause, ran, reported, citation⟩, forbidden,
      fun _ other => forbids_of_parse_unique parseForbidden other⟩
  · cases h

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

-- Slice0Rules.Parsed@1: a missing semicolon leaves no derivation in any slice.
example : RefusedUnder .checked r"fn main() -> u8 { return 42 }" ⟨``Slice0Rules.Parsed, 1⟩ ∧
    RefusedUnder .unchecked r"fn main() -> u8 { return 42 }" ⟨``Slice0Rules.Parsed, 1⟩ ∧
    Accepted .checked r"fn main() -> u8 { return 42; }" ∧
    Accepted .unchecked r"fn main() -> u8 { return 42; }" :=
  ⟨refusedUnder_of_sparse (by decide +kernel), refusedUnder_of_sparse (by decide +kernel),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.AdmittedProduction@3: a struct pattern derives only in a later slice.
example : RefusedUnder .checked r"fn main() -> u8 { let x {} = 42; return 42; }"
      ⟨``Slice0Rules.AdmittedProduction, 3⟩ ∧
    RefusedUnder .unchecked r"fn main() -> u8 { let x {} = 42; return 42; }"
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
        exact only (surface_forbids rfl lexed (Parse.KernelEval.parserEntry_run_of_sparse parsed) refused)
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
    exact only (lexical_forbids rfl refused notLimit)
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

/-! ### Transported and resource classes

For a Core-checker or resource refusal, the control shows the rule the run reports and the verdict
`refusal_sound` assigns that run; the specification link for the Core checker is the next round's
(the module header of `Concrete.Driver.Refusals` lists it). -/

-- Slice0Rules.LocalsUsed@1 (Core checker, transported): a local never read.
example : ReportedUnder .checked r"fn main() -> u8 { let x: u8 = 42; return 42; }"
      ⟨``Slice0Rules.LocalsUsed, 1⟩ ∧
    ReportedUnder .unchecked r"fn main() -> u8 { let x: u8 = 42; return 42; }"
      ⟨``Slice0Rules.LocalsUsed, 1⟩ ∧
    Accepted .checked r"fn main() -> u8 { let x: u8 = 42; return x; }" ∧
    Accepted .unchecked r"fn main() -> u8 { let x: u8 = 42; return x; }" :=
  ⟨reportedUnder_of_sparse (by decide +kernel), reportedUnder_of_sparse (by decide +kernel),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.LiteralTyped@1 (Core checker, transported): a literal outside `u8`.
example : ReportedUnder .checked r"fn main() -> u8 { return 256; }" ⟨``Slice0Rules.LiteralTyped, 1⟩ ∧
    ReportedUnder .unchecked r"fn main() -> u8 { return 256; }" ⟨``Slice0Rules.LiteralTyped, 1⟩ ∧
    Accepted .checked r"fn main() -> u8 { return 255; }" ∧
    Accepted .unchecked r"fn main() -> u8 { return 255; }" :=
  ⟨reportedUnder_of_sparse (by decide +kernel), reportedUnder_of_sparse (by decide +kernel),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

-- Slice0Rules.AdditionFits@1 (checked-overflow admission, transported): the checked route
-- refuses a constant sum outside `u8`; the near-miss fits, and the unchecked route, which wraps,
-- accepts the overflowing sum itself.
example : ReportedUnder .checked r"fn main() -> u8 { return 200 + 56; }" ⟨``Slice0Rules.AdditionFits, 1⟩ ∧
    Accepted .checked r"fn main() -> u8 { return 200 + 55; }" ∧
    Accepted .unchecked r"fn main() -> u8 { return 200 + 56; }" :=
  ⟨reportedUnder_of_sparse (by decide +kernel),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)),
    accepted_of_ok (Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel))⟩

/-- A decimal literal of exactly the scanner's digit bound (`Lex.integerDigitLimit`). -/
private def boundDigits : String := String.ofList (List.replicate Concrete.Lex.integerDigitLimit '9')

-- Slice0Rules.WithinLimit@1 (resource limit): one digit past the scanner's digit bound. At the
-- bound the registered lexer accepts the literal, so the control isolates the limit; that the
-- language forbids neither program for its length is the point of the resource class.
set_option maxHeartbeats 1000000 in
example : ReportedUnder .checked ("fn main() -> u8 { return 9" ++ boundDigits ++ "; }")
      ⟨``Slice0Rules.WithinLimit, 1⟩ ∧
    ReportedUnder .unchecked ("fn main() -> u8 { return 9" ++ boundDigits ++ "; }")
      ⟨``Slice0Rules.WithinLimit, 1⟩ ∧
    (Concrete.Lex.lexStream (sourceOf ("fn main() -> u8 { return " ++ boundDigits ++ "; }"))).isOk =
      true :=
  ⟨reportedUnder_of_sparse (by decide +kernel), reportedUnder_of_sparse (by decide +kernel),
    by decide +kernel⟩

end ConcreteChecks.StageInterfaces.RefusalSpec
