import ConcreteChecks.Certificate.Carriers

/-!
# Certificate controls: CarriersUnchecked

Controls of `Concrete.Certificate`: the registered unchecked runs of the overflow program and of
`return 255 + 1` at the LCB profile of the receipt controls, evaluated together in the kernel
(`overflowPairLCB`), and the trap-table and BIR content substitutions between them, stated on
`PreLinkEnvelope` (see `CarriersChecked` for why).

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

/-- The registered unchecked runs of the two overflow programs at that profile: one entry in
each BIR trap table and in each output trap table; the outputs' trap-table encodings differ, and
the kernel-evaluable BIR prefixes have equal sizes and differ. -/
theorem overflowPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource = .ok b ∧
      (a.bir.sites.size == 1 && b.bir.sites.size == 1 &&
        a.output.sites.size == 1 && b.output.sites.size == 1 &&
        decide (testCodec.sites a.output.sites ≠ testCodec.sites b.output.sites) &&
        (birPrefix a.bir).size == (birPrefix b.bir).size && decide (birPrefix a.bir ≠ birPrefix b.bir)) = true :=
  carriers_of_eval₂ (by decide +kernel)


/-- The certificate of a registered build passes the envelope: schema version, identity, LCB
lowering path, BIR digest and LCB inputs. -/
private theorem registeredEnvelope (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    PreLinkEnvelope testClaimCodec receiptContext input
      (registeredCertificate input bir output (registeredBuild output assembly)) bir output
      (registeredBuild output assembly) :=
  ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩

/-- The registered unchecked overflow run's certificate passes the envelope. -/
example : ∃ a : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample,
    Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok a ∧
    ∀ assembly, PreLinkEnvelope testClaimCodec receiptContext overflowInput
      (registeredCertificate overflowInput a.bir a.output (registeredBuild a.output assembly))
      a.bir a.output (registeredBuild a.output assembly) :=
  let ⟨a, _, ranA, _, _⟩ := overflowPairLCB
  ⟨a, ranA, registeredEnvelope overflowInput a.bir a.output⟩

/-- **Trap-table content substitution.** The certificate of the registered unchecked overflow
run that records the trap-table digest of the registered unchecked run of `return 255 + 1`,
whose trap table has as many entries, is refused by the envelope. -/
example {overflow other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok overflow)
    (ranOther : Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource =
      .ok other) (assembly : String) :
    ¬ PreLinkEnvelope testClaimCodec receiptContext overflowInput
      ({ registeredCertificate overflowInput overflow.bir overflow.output
          (registeredBuild overflow.output assembly) with
        inputs := match (registeredCertificate overflowInput overflow.bir overflow.output
            (registeredBuild overflow.output assembly)).inputs with
          | .lcb i => .lcb { i with siteTable := testCodec.hash .siteTable (testCodec.sites other.output.sites) }
          | inputs => inputs })
      overflow.bir overflow.output (registeredBuild overflow.output assembly) := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := overflowPairLCB
  cases carriers_unique ran ranA
  cases carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at test
  obtain ⟨⟨⟨_, differ⟩, _⟩, _⟩ := test
  exact differ (congrArg Digest.bytes h.2.2.2.2.2.2.2.2.1).symm

/-- **BIR substitution between same-count trap tables.** The certificate of the registered
unchecked overflow run that records the BIR digest of the registered unchecked run of
`return 255 + 1`, whose BIR trap table has as many entries, is refused by the envelope. -/
example {overflow other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok overflow)
    (ranOther : Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource =
      .ok other) (assembly : String) :
    ¬ PreLinkEnvelope testClaimCodec receiptContext overflowInput
      ({ registeredCertificate overflowInput overflow.bir overflow.output
          (registeredBuild overflow.output assembly) with
        bir := testCodec.hash .bir (testClaimCodec.bir other.bir) })
      overflow.bir overflow.output (registeredBuild overflow.output assembly) := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := overflowPairLCB
  cases carriers_unique ran ranA
  cases carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at test
  obtain ⟨⟨_, sizes⟩, differ⟩ := test
  exact bir_ne sizes differ (congrArg Digest.bytes h.2.2.2.1).symm

end ConcreteChecks.Certificate
