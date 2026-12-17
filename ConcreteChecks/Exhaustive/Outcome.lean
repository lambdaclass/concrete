import ConcreteChecks.Exhaustive.Programs
import ConcreteSpec.Spec.Rules

/-!
# The source result of a slice-0 program on one route

`Outcome` is what the specification says of a source file on a route, and what
docs/grammar/slice0-fixtures.json records as expected: the program returns, or traps at its first
failing operator, or is refused. `Exhaustive.Expect` computes it from the specification,
`Exhaustive.Inventory` reads it from the inventory, and `Outcome.differences` compares the two field
by field, so a wrong expectation is reported under the name of the field that is wrong.
-/

namespace Exhaustive

open ConcreteSpec.Core (RuleId)

/-- A half-open byte range of the source file, with the one-based line and byte column of its
first byte. -/
structure Place where
  start : Nat
  stop : Nat
  line : Nat
  column : Nat
  deriving BEq, Repr

/-- The stage whose judgment refuses the program, in the order of
docs/decisions.md#decided-2026-11-28-refusal-precedence. `encoding` and `lex` cite the same rule. -/
inductive Stage where
  | encoding | lex | parse | eligibility | surface | core
  deriving BEq, Repr

def Stage.all : List Stage := [.encoding, .lex, .parse, .eligibility, .surface, .core]

def Stage.render : Stage → String
  | .encoding => "encoding" | .lex => "lex" | .parse => "parse" | .eligibility => "eligibility"
  | .surface => "surface" | .core => "core"

/-- A located refusal. `required` is the least slice whose grammar derives the program, on an
eligibility refusal. -/
structure Refused where
  stage : Stage
  rule : RuleId
  place : Place
  required : Option Nat

/-- The first failing operator of a run, and the number its diagnostic prints after `site`. -/
structure Trapped where
  kind : String
  place : Place
  site : Nat

inductive Outcome where
  /-- The program returns the mathematical value `value`; its process exits with `exit`. -/
  | returns (value exit : Nat)
  /-- The program stops at `trap`; its process exits with `exit`. -/
  | traps (exit : Nat) (trap : Trapped)
  | refuses (refused : Refused)

def ruleText (r : RuleId) : String := s!"{r.name}@{r.rev}"

def Place.render (p : Place) : String := s!"{p.line}:{p.column} {p.start}..{p.stop}"

def Outcome.render : Outcome → String
  | .returns value exit => s!"returns {value}, exit {exit}"
  | .traps exit t => s!"traps {t.kind} at {t.place.render} site {t.site}, exit {exit}"
  | .refuses r =>
    s!"refused at {r.stage.render} by {ruleText r.rule} at {r.place.render}" ++
      (match r.required with | some n => s!", required slice {n}" | none => "")

/-- The names of the differing fields among `(name, expected, actual)`, each with both values. -/
private def fields (compared : List (String × String × String)) : List (String × String) :=
  compared.filterMap fun (name, expected, actual) =>
    if expected == actual then none else some (name, s!"expected {expected}, found {actual}")

private def placeFields (expected actual : Place) : List (String × String × String) :=
  [("span", s!"{expected.start}..{expected.stop}", s!"{actual.start}..{actual.stop}"),
   ("line", toString expected.line, toString actual.line),
   ("column", toString expected.column, toString actual.column)]

/-- Every field in which two outcomes of one source on one route differ, by name; `outcome` alone
when one returns, traps or is refused and the other does not. -/
def Outcome.differences (expected actual : Outcome) : List (String × String) :=
  match expected, actual with
  | .returns value exit, .returns value' exit' =>
    fields [("value", toString value, toString value'), ("exit status", toString exit, toString exit')]
  | .traps exit t, .traps exit' t' =>
    fields ([("exit status", toString exit, toString exit'), ("trap kind", t.kind, t'.kind)] ++
      (placeFields t.place t'.place).map (fun (name, values) => ("trap " ++ name, values)) ++
      [("trap site", toString t.site, toString t'.site)])
  | .refuses r, .refuses r' =>
    fields ([("stage", r.stage.render, r'.stage.render),
      ("rule", toString r.rule.name, toString r'.rule.name),
      ("rule revision", toString r.rule.rev, toString r'.rule.rev)] ++ placeFields r.place r'.place ++
      [("required slice", toString r.required, toString r'.required)])
  | _, _ => [("outcome", s!"expected: {expected.render}; found: {actual.render}")]

/-- The line the decided runtime diagnostic writes to stderr for `t` in the file at `path`
(docs/decisions.md#decided-project-runtime-2026-11-06). Written here from the decision, so that the
specification's bytes are compared with it and not with themselves. -/
def Trapped.line (t : Trapped) (path : String) : String :=
  let kind := if t.kind == "arithmeticOverflow" then "overflow" else t.kind
  s!"concrete: trap: {kind} at {path}:{t.place.line}:{t.place.column} (site {t.site})\n"

end Exhaustive
