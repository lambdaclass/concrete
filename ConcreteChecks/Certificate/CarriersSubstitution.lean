import ConcreteChecks.Certificate.Carriers

/-!
# Certificate controls: CarriersSubstitution

Controls of `Concrete.Certificate`: substitution between registered carriers. The registered
checked LCB runs of `return 20 + 22` and `return 20 + 21` and the registered unchecked LCB runs of
the overflow program and of `return 255 + 1`, at the LCB profile of the receipt controls, are
evaluated in the kernel, two at a time (`answerPairLCB`, `overflowPairLCB`). A certificate of the
answer run that records the BIR or trap-table digest of the overflow run, or the BIR digest of
`return 20 + 21`, is refused by the receipt check, and a certificate of the overflow run that
records the trap-table or BIR digest of `return 255 + 1` is refused by the envelope.

The two pair evaluations are this module's cost: each runs as one kernel check, one after the
other. Each states that the two BIR prefixes differ as their byte lists (`data.toList`); deciding
`≠` on the two `ByteArray`s instead took the module to about 4.2 GiB of resident memory. The module elaborates in about 16 s at about 2.2 GiB (Linux,
`LEAN_NUM_THREADS=4`, 2026-12-10). Keeping both evaluations in one module, which `ProfileCarriers`
imports, keeps them and the LLVM pair evaluations of `ProfileCarriers` from building at the same
time.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. The helpers another module of `ConcreteChecks.Certificate` uses are no longer
`private`. After the move, `answerPairLCB` and `overflowPairLCB` state the prefix difference on
the byte lists, and the controls that use it turn that into `≠` on the prefixes for `bir_ne`;
the controls' statements are unchanged.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

/-! #### Substitution between registered carriers -/

/-- The registered checked runs of `return 20 + 22` and `return 20 + 21` at that profile: both
BIR trap tables empty, the first's output trap table empty, and kernel-evaluable BIR prefixes of
equal size that differ. -/
private theorem answerPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource = .ok b ∧
      (a.output.sites.size == 0 && a.bir.sites.size == 0 && b.bir.sites.size == 0 &&
        (birPrefix a.bir).size == (birPrefix b.bir).size &&
        (birPrefix a.bir).data.toList != (birPrefix b.bir).data.toList) = true :=
  carriers_of_eval₂ (by decide +kernel)

/-- The registered unchecked runs of the two overflow programs at that profile: one entry in
each BIR trap table and in each output trap table; the outputs' trap-table encodings differ, and
the kernel-evaluable BIR prefixes have equal sizes and differ. -/
private theorem overflowPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource = .ok b ∧
      (a.bir.sites.size == 1 && b.bir.sites.size == 1 &&
        a.output.sites.size == 1 && b.output.sites.size == 1 &&
        decide (testCodec.sites a.output.sites ≠ testCodec.sites b.output.sites) &&
        (birPrefix a.bir).size == (birPrefix b.bir).size &&
        (birPrefix a.bir).data.toList != (birPrefix b.bir).data.toList) = true :=
  carriers_of_eval₂ (by decide +kernel)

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

/-! #### Content-sensitive substitutions

The two controls above tell the registered carriers apart only by their trap tables' entry
counts. These pin the content the digests encode.

* The registered checked runs of `return 20 + 22` and `return 20 + 21` have identical trap
  tables (both empty: each discharges its one overflow check) and instruction streams that
  differ in an add operand. Recording the second's BIR digest in the first's certificate is
  refused by the full receipt check, so a BIR encoder that records only the trap table
  (`trapTableBytes b.sites`), or only its entry count, fails this control.
* The registered unchecked runs of the overflow program (`overflowInput`) and of
  `return 255 + 1` each have one trap-table entry, at different operations and spans, in their
  BIR carriers and in their outputs. Recording the second's trap-table digest in the first's certificate is refused, so a
  trap-table encoder that records only the entry count fails this control. Recording the
  second's BIR digest is refused too; a BIR encoder's trap-table part is not isolated by it,
  since each trap entry's origin is also its operation's in the instruction stream, so no pair
  of registered carriers differs in trap entries alone.

The registered checked runs these controls evaluate have empty trap tables, so no checked run
hosts a same-count, different-entry substitution under `RegistryReceiptChecks`, whose last
conjunct is the checked run (`InstanceRunAt`). The trap-table content controls are therefore
stated on `PreLinkEnvelope`, the conjunct of `RegistryReceiptChecks` that carries every digest
equation, at the registered unchecked runs' certificates, which pass it
(`registeredEnvelope`). -/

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
  simp only [Bool.and_eq_true, beq_iff_eq, bne_iff_ne] at test
  obtain ⟨⟨_, sizes⟩, differ⟩ := test
  exact bir_ne sizes (differ ∘ congrArg (fun p : ByteArray => p.data.toList)) (congrArg Digest.bytes h.2.1.2.2.2.1).symm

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
  simp only [Bool.and_eq_true, beq_iff_eq, bne_iff_ne] at test
  obtain ⟨⟨_, sizes⟩, differ⟩ := test
  exact bir_ne sizes (differ ∘ congrArg (fun p : ByteArray => p.data.toList)) (congrArg Digest.bytes h.2.2.2.1).symm

end ConcreteChecks.Certificate
