import Concrete.Driver.Refusals
import ConcreteChecks.StageInterfaces.DriverRefusals

/-!
Controls for `Concrete.Driver.Refusals`: for each parser rule, one program the production run
refuses and a near-miss it accepts. Evidence comes from the driver's own run (the kernel evaluates
the chain with the parser run taken from the certified sparse engine,
`Driver.KernelEval.run_of_sparse`) and the module's theorems: the specification's verdict on a
refused program is `parse_refusal_sound` applied to that run, and the near-miss is forbidden under
no rule by `not_forbids_of_ok`. Each pair differs only in the violating text.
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
    obtain ⟨cause, reported, forbidden⟩ := parse_refusal_sound rfl ran
    have citation : cause.rule = rule := by
      change (RefusalCause.ofParseRefusal? refusal).map (·.rule) = some rule at h
      change RefusalCause.ofParseRefusal? refusal = some cause at reported
      rw [reported] at h
      exact Option.some.inj h
    rw [citation] at forbidden
    exact ⟨⟨refusal, cause, ran, reported, citation⟩, forbidden,
      fun _ other => (forbids_unique forbidden other).symm⟩
  · cases h

/-- The production run accepts `text`, and the specification forbids it under no rule. -/
def Accepted (route : Route) (text : String) : Prop :=
  (Driver.run (Driver.production profile) route (sourceOf text)).isOk = true ∧
  ∀ rule, ¬ Forbids route (sourceOf text) rule

private theorem accepted_of_ok {route : Route} {text : String}
    (ok : (Driver.run (Driver.production profile) route (sourceOf text)).isOk = true) :
    Accepted route text :=
  ⟨ok, fun _ => not_forbids_of_ok ok⟩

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

end ConcreteChecks.StageInterfaces.RefusalSpec
