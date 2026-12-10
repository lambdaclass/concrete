import ConcreteChecks.Certificate.CarriersChecked
import ConcreteChecks.Certificate.CarriersUnchecked

/-!
# Certificate controls: CarriersSubstitution

Controls of `Concrete.Certificate`: substitution between registered carriers. A certificate of the
registered checked run of `return 20 + 22` that records the BIR digest or the trap-table digest
of the registered unchecked run of the overflow program is refused (the runs are evaluated in
`CarriersChecked` and `CarriersUnchecked`).

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

/-! #### Substitution between registered carriers -/

/-- **BIR carrier substitution.** The receipt of the registered answer run whose certificate
records the BIR digest of the registered overflow run's BIR carrier is refused. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource =
      .ok overflow) (assembly : String) :
    ¬ checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.bir answer.output assembly
        ({ · with bir := testCodec.hash .bir (testClaimCodec.bir overflow.bir) })) := by
  intro h
  obtain ⟨a, _, ranA, _, sizesA⟩ := answerPairLCB
  obtain ⟨o, _, ranO, _, sizesO⟩ := overflowPairLCB
  cases carriers_unique ran ranA
  cases carriers_unique ranOverflow ranO
  simp only [Bool.and_eq_true, beq_iff_eq] at sizesA sizesO
  exact trapTableBytes_ne _ _ sizesA.1.1.1.2 sizesO.1.1.1.1.1.1 (congrArg Digest.bytes h.2.1.2.2.2.1)

/-- **Trap-table substitution.** The receipt of the registered answer run whose certificate
records the trap-table digest of the registered overflow run's output is refused. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource =
      .ok overflow) (assembly : String) :
    ¬ checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.bir answer.output assembly fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with siteTable := testCodec.hash .siteTable (testCodec.sites overflow.output.sites) }
        | other => other }) := by
  intro h
  obtain ⟨a, _, ranA, _, sizesA⟩ := answerPairLCB
  obtain ⟨o, _, ranO, _, sizesO⟩ := overflowPairLCB
  cases carriers_unique ran ranA
  cases carriers_unique ranOverflow ranO
  simp only [Bool.and_eq_true, beq_iff_eq] at sizesA sizesO
  have differ := trapTableBytes_ne ByteArray.empty ByteArray.empty sizesA.1.1.1.1 sizesO.1.1.1.1.2
  simp only [ByteArray.append_empty] at differ
  exact differ (congrArg Digest.bytes h.2.1.2.2.2.2.2.2.2.2.1)

end ConcreteChecks.Certificate
