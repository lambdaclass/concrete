import ConcreteChecks.Certificate.Receipt

/-!
# Certificate controls: Carriers

Helpers of the carrier-substitution controls of `Concrete.Certificate`: the second registered
programs, the uniqueness of a registered run's carriers, the evaluation of two registered runs
together (`carriers_of_eval₂`), and the test codec's trap-table and BIR prefixes. The kernel
evaluations of the registered runs are in `CarriersChecked` and `CarriersUnchecked`; the controls
that need both are in `CarriersSubstitution`.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

/-! #### Substitution between registered carriers

The BIR-digest and trap-table-digest controls of `ConcreteChecks.Certificate.Receipt` change a
digest's bytes. The controls of `CarriersSubstitution` record the digest of another registered
program's carrier instead: the registered unchecked run of the overflow program, whose trap table
has one entry, against the registered checked run of `return 20 + 22`, whose trap table is empty.
The test codec's encodings of a trap table and of a BIR carrier begin with the table's entry
count (`trapTableBytes_count`), which the kernel evaluates on both runs. -/

/-- The overflow program of the registered unchecked-route controls. -/
def overflowInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/sum.con"
    r#"// overflow control
fn main() -> u8 {
return 250 + 6;
}
"#.toUTF8).toOption.get (by rfl)

/-- A registered run the kernel evaluates, with the parser run from the certified sparse engine
(`Driver.KernelEval.carriers_of_sparse`), to carriers satisfying `test`. -/
theorem carriers_of_eval {profile : Interfaces.Profile} {route : Interfaces.Route}
    {input : Stages.Input} {test : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile → Bool}
    (h : (match Driver.KernelEval.carriersSparse (Driver.production profile) route input.stageSource with
      | some (.ok c) => test c
      | _ => false) = true) :
    ∃ c, Driver.carriers (Driver.production profile) route input.stageSource = .ok c ∧ test c = true := by
  revert h
  cases sparse : Driver.KernelEval.carriersSparse (Driver.production profile) route input.stageSource with
  | none => intro h; cases h
  | some result =>
    cases result with
    | error _ => intro h; cases h
    | ok c => intro h; exact ⟨c, Driver.KernelEval.carriers_of_sparse sparse, h⟩

/-- The carriers of a successful run are determined by it. -/
theorem carriers_unique {profile : Interfaces.Profile} {route : Interfaces.Route}
    {input : Stages.Input} {c c' : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile}
    (ran : Driver.carriers (Driver.production profile) route input.stageSource = .ok c)
    (ran' : Driver.carriers (Driver.production profile) route input.stageSource = .ok c') : c = c' :=
  Except.ok.inj (ran.symm.trans ran')

/-- A trap table's encoding begins with its entry count, whatever follows it. -/
private theorem trapTableBytes_count (sites : Interfaces.TrapTable) (rest : ByteArray) :
    (trapTableBytes sites ++ rest).extract 0 8 = natBytes sites.size := by
  unfold trapTableBytes
  rw [ByteArray.append_assoc]
  exact ByteArray.extract_append_eq_left rfl

/-- Encodings of trap tables with no entry and with one entry differ, whatever follows them. -/
theorem trapTableBytes_ne {sites sites' : Interfaces.TrapTable} (rest rest' : ByteArray)
    (empty : sites.size = 0) (one : sites'.size = 1) :
    trapTableBytes sites' ++ rest' ≠ trapTableBytes sites ++ rest := by
  intro same
  have prefixes := congrArg (·.extract 0 8) same
  simp only [trapTableBytes_count, empty, one] at prefixes
  exact absurd prefixes (by decide)

/-- The LCB profile of the receipt controls, whose recorded SSA work limit is the default. -/
abbrev lcbSample : Interfaces.Profile :=
  Premises.RegistryLCBProfile sampleProfile

/-- The answer program with another second operand. -/
def answerOtherInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer.con"
    r#"fn main() -> u8 { return 20 + 21; }"#.toUTF8).toOption.get (by rfl)

/-- Another overflow program, with its one overflow check at another operation and span. -/
def overflowOtherInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/overflow.con"
    r#"fn main() -> u8 { return 255 + 1; }"#.toUTF8).toOption.get (by rfl)

/-- Two registered runs the kernel evaluates, as `carriers_of_eval` does one, to carriers
satisfying a joint `test`. -/
theorem carriers_of_eval₂ {profile : Interfaces.Profile} {route route' : Interfaces.Route}
    {input input' : Stages.Input}
    {test : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile →
      Driver.Carriers ConcreteSpec.StageInterface.slice0 profile → Bool}
    (h : (match Driver.KernelEval.carriersSparse (Driver.production profile) route input.stageSource,
        Driver.KernelEval.carriersSparse (Driver.production profile) route' input'.stageSource with
      | some (.ok c), some (.ok c') => test c c'
      | _, _ => false) = true) :
    ∃ c c', Driver.carriers (Driver.production profile) route input.stageSource = .ok c ∧
      Driver.carriers (Driver.production profile) route' input'.stageSource = .ok c' ∧
      test c c' = true := by
  revert h
  cases sparse : Driver.KernelEval.carriersSparse (Driver.production profile) route input.stageSource with
  | none => intro h; cases h
  | some result =>
    cases sparse' : Driver.KernelEval.carriersSparse (Driver.production profile) route' input'.stageSource with
    | none => cases result <;> intro h <;> cases h
    | some result' =>
      cases result with
      | error _ => intro h; cases h
      | ok c =>
        cases result' with
        | error _ => intro h; cases h
        | ok c' => intro h; exact ⟨c, c', Driver.KernelEval.carriers_of_sparse sparse,
            Driver.KernelEval.carriers_of_sparse sparse', h⟩

/-- The kernel-evaluable prefix of a BIR carrier's test encoding: its trap table's encoding,
then its instruction stream. -/
def birPrefix {profile : Interfaces.Profile} (b : RegistryBIR profile) : ByteArray :=
  trapTableBytes b.sites ++ TestBIRBytes.program b

/-- BIR carriers whose kernel-evaluable prefixes have equal sizes and differ have different test
encodings, whatever their texts. -/
theorem bir_ne {profile profile' : Interfaces.Profile} {b : RegistryBIR profile}
    {b' : RegistryBIR profile'} (sizes : (birPrefix b).size = (birPrefix b').size)
    (differ : birPrefix b ≠ birPrefix b') : testClaimCodec.bir b ≠ testClaimCodec.bir b' := by
  intro same
  unfold birPrefix at sizes differ
  have prefixes := congrArg (·.extract 0 (trapTableBytes b.sites ++ TestBIRBytes.program b).size) same
  simp only [testClaimCodec, ← ByteArray.append_assoc] at prefixes
  rw [ByteArray.extract_append_eq_left rfl, ByteArray.extract_append_eq_left sizes] at prefixes
  exact differ prefixes

end ConcreteChecks.Certificate
