import ConcreteChecks.Certificate.Carriers

/-!
# Certificate controls: CarriersChecked

Controls of `Concrete.Certificate`: the registered checked runs of `return 20 + 22` and
`return 20 + 21` at the LCB profile of the receipt controls, evaluated together in the kernel
(`answerPairLCB`), and the BIR content substitution between them.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

/-- The registered checked runs of `return 20 + 22` and `return 20 + 21` at that profile: both
BIR trap tables empty, the first's output trap table empty, and kernel-evaluable BIR prefixes of
equal size that differ. -/
theorem answerPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource = .ok b ∧
      (a.output.sites.size == 0 && a.bir.sites.size == 0 && b.bir.sites.size == 0 &&
        (birPrefix a.bir).size == (birPrefix b.bir).size && decide (birPrefix a.bir ≠ birPrefix b.bir)) = true :=
  carriers_of_eval₂ (by decide +kernel)


/-! #### Content-sensitive substitutions

The two controls of `CarriersSubstitution` tell the registered carriers apart only by their trap
tables' entry counts. These pin the content the digests encode.

* The registered checked runs of `return 20 + 22` and `return 20 + 21` have identical trap
  tables (both empty: each discharges its one overflow check) and instruction streams that
  differ in an add operand. Recording the second's BIR digest in the first's certificate is
  refused by the full receipt check, so a BIR encoder that records only the trap table
  (`trapTableBytes b.sites`), or only its entry count, fails this control.
* The registered unchecked runs of the overflow program (`overflowInput`) and of
  `return 255 + 1` each have one trap-table entry, at different operations and spans, in their
  BIR carriers and in their outputs (controls in `CarriersUnchecked`). Recording the second's trap-table digest in the first's certificate is refused, so a
  trap-table encoder that records only the entry count fails this control. Recording the
  second's BIR digest is refused too; a BIR encoder's trap-table part is not isolated by it,
  since each trap entry's origin is also its operation's in the instruction stream, so no pair
  of registered carriers differs in trap entries alone.

The registered checked runs these controls evaluate have empty trap tables, so no checked run
hosts a same-count, different-entry substitution under `RegistryReceiptChecks`, whose last
conjunct is the checked run (`InstanceRunAt`). The trap-table content controls are therefore
stated on `PreLinkEnvelope`, the conjunct of `RegistryReceiptChecks` that carries every digest
equation, at the registered unchecked runs' certificates, which pass it
(`registeredEnvelope` in `CarriersUnchecked`). -/

/-- **BIR content substitution.** The receipt of the registered answer run whose certificate
records the BIR digest of the registered run of `return 20 + 21`, whose trap table is identical
(both empty), is refused. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource =
      .ok other) (assembly : String) :
    ¬ checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.bir answer.output assembly
        ({ · with bir := testCodec.hash .bir (testClaimCodec.bir other.bir) })) := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := answerPairLCB
  cases carriers_unique ran ranA
  cases carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at test
  obtain ⟨⟨_, sizes⟩, differ⟩ := test
  exact bir_ne sizes differ (congrArg Digest.bytes h.2.1.2.2.2.1).symm

end ConcreteChecks.Certificate
