import ConcreteChecks.Exhaustive.Outcome
import Concrete.Refusal

/-!
# What the compiler prints for an answer

A refusal is judged by the text the compiler prints (`Concrete.Refusal.renderIn`). The exhaustive
harness judges the stderr of a `concrete build` with these predicates, and the generated corpus
(`scripts/checks/compiler/diff_fuzz`) judges the refusal the registered stages return, rendered the
same way. They read the compiler's output format, so they are kept apart from the specification's answer
(`Exhaustive.Expect`).
-/

namespace Exhaustive

open ConcreteSpec.Core

/-- Whether the line the compiler prints opens as a refusal at `stage` by `rule` at byte `start` does
(`Concrete.Refusal.renderIn`): `encoding` and `lex` cite the same rule and differ only
here. The rule, cited at the end of the line, tells apart the stages that open alike. The entry point's
own message is recognized by the rule's name, at whatever revision `rule` cites. -/
def opensAs (stage : Stage) (rule : String) (start : Nat) (line : String) : Bool :=
  let syntax_ := "SYNTAX: syntax error: "
  let encoding := s!"{syntax_}invalid source at byte "
  match stage with
  | .encoding => line.startsWith s!"{encoding}{start}: "
  | .lex | .parse => line.startsWith syntax_ && !line.startsWith encoding
  | .eligibility => line.startsWith "SLICE-0: not supported in slice 0: "
  | .surface =>
    line.startsWith (if rule.startsWith s!"{``ConcreteSpec.Core.Slice0Rules.EntryName}@" then
      "SLICE-0: expected the entry point 'main' " else "CORE-CHECK: checker refusal: ")
  | .core => line.startsWith "CORE-CHECK: checker refusal: "

/-- Whether `err`, the whole stderr of a build of the file at `path`, is the refusal
`Expected.refuse stage rule start stop line col`: one line, ending in a newline, that opens as a
refusal at `stage` (`opensAs`) and ends with the citation of `rule` at that place. -/
def printsRefusal (stage : Stage) (rule : String) (start stop line col : Nat) (path err : String) : Bool :=
  let cite := s!" [rule {rule}, {path}:{line}:{col}, bytes {start}..{stop}]\n"
  opensAs stage rule start err && err.endsWith cite && (err.splitOn "\n").length == 2

/-- The line the compiler prints when its scanner stops at the first digit past `limit`, at `place`
of the file at `path`, citing `rule`. -/
def scannerLimitLine (limit : Nat) (rule : RuleId) (place : Place) (path : String) : String :=
  s!"RESOURCE: integer digit at byte {place.start} exceeds limit {limit} \
    [rule {ruleText rule}, {path}:{place.line}:{place.column}, bytes {place.start}..{place.stop}]\n"

/-- The line the compiler prints when `backend` (`LCB` or `LLVM`) stops at its limit on `resource`, having
measured `measured`. -/
def backendLimitLine (backend resource : String) (measured limit : Nat) : String :=
  let what := if resource == "ssa-work-ticks" then
      s!"SSA checking: attempted tick {Concrete.groupedDigits measured} exceeds \
        `budgets.ssa-work-ticks` = {Concrete.groupedDigits limit} in `Concrete.toml`"
    else s!"{resource}: {measured} exceeds limit {limit}"
  s!"BACKEND-LIMIT: incomplete ({backend} backend: {what})\n"


end Exhaustive
