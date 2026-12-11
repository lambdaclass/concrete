import ConcreteChecks.Certificate.Fixtures

/-!
# Carrier substitution controls of the LCB receipt checks (R-0743 step 7d.4)

The controls of `ConcreteChecks.Certificate` that substitute, for one carrier digest of the
producer's certificate of a registered run, the producer's digest of another registered run's
carrier. Each concludes `Sha256Collision` (`Digest.sha_ne`): the checks recompute the digest of the
run's own carrier, the canonical encodings of the two carriers differ (the kernel compares them as
lists), and the producer records both digests (`lcbShape_sha`), so no digest equation is taken from
the caller.
-/

namespace Concrete.Certificate

open ImageTheorem
open ImageTheorem.Sanity
open Concrete.Evidence (Digest DigestDomain Sha256Collision)
open Concrete.Evidence.Wire.Canonical (payload payload_injective payload_ne_of)
open Controls

/-! #### Substitution between registered carriers

The digest controls of `ConcreteChecks.Certificate` record a digest other than the producer's. These
record the producer's digest of another registered program's carrier instead (that program's
certificate's, `lcbCertificateOf`).
Every carrier digest hashes the carrier's canonical encoding
(`Wire.Canonical.payload`), which is injective (`payload_injective`), so once the two carriers
differ, the checks accepting a substitution implies a SHA-256 collision (`Sha256Collision`, through
`Digest.sha_ne`); the kernel evaluates, on both registered runs, which part of the carriers differs
and which parts agree, so each control isolates the part it targets. -/

open Evidence.Wire.Canonical (encode) in
/-- The registered checked runs of `return 20 + 22` and `return 20 + 21` at that profile: the
first's BIR and output trap tables are empty, the two BIR trap tables are equal, and the BIR
instruction parts (`functions`), the LCB source functions and the LCB jobs differ. -/
private theorem answerPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource = .ok b ∧
      a.output.sites.size = 0 ∧ a.bir.sites.size = 0 ∧ payload a.bir.sites = payload b.bir.sites ∧
      payload a.bir.functions ≠ payload b.bir.functions ∧ payload a.output.body ≠ payload b.output.body ∧
      payload (Backend.LCBJob.lcbFunctionJob a.output.body) ≠
        payload (Backend.LCBJob.lcbFunctionJob b.output.body) := by
  obtain ⟨a, b, ranA, ranB, test⟩ := carriers_of_eval₂ (profile := lcbSample) (route := .checked)
    (route' := .checked) (input := answerInput) (input' := answerOtherInput)
    (test := fun a b => a.output.sites.size == 0 && a.bir.sites.size == 0 &&
      decide (encode a.bir.sites = encode b.bir.sites) &&
      decide (encode a.bir.functions ≠ encode b.bir.functions) &&
      decide (encode a.output.body ≠ encode b.output.body) &&
      decide (encode (Backend.LCBJob.lcbFunctionJob a.output.body) ≠
        encode (Backend.LCBJob.lcbFunctionJob b.output.body)))
    (by decide +kernel)
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at test
  obtain ⟨⟨⟨⟨⟨output, bir⟩, sites⟩, functions⟩, body⟩, job⟩ := test
  exact ⟨a, b, ranA, ranB, output, bir, payload_eq sites, payload_ne functions, payload_ne body, payload_ne job⟩

open Evidence.Wire.Canonical (encode) in
/-- The registered unchecked runs of the two overflow programs at that profile: one entry in
each BIR trap table and in each output trap table, output trap tables that differ, and BIR
carriers that differ. -/
private theorem overflowPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource = .ok b ∧
      a.bir.sites.size = 1 ∧ a.output.sites.size = 1 ∧
      payload a.output.sites ≠ payload b.output.sites ∧ payload a.bir ≠ payload b.bir := by
  obtain ⟨a, b, ranA, ranB, test⟩ := carriers_of_eval₂ (profile := lcbSample) (route := .unchecked)
    (route' := .unchecked) (input := overflowInput) (input' := overflowOtherInput)
    (test := fun a b => a.bir.sites.size == 1 && b.bir.sites.size == 1 &&
      a.output.sites.size == 1 && b.output.sites.size == 1 &&
      decide (encode a.output.sites ≠ encode b.output.sites) && decide (encode a.bir ≠ encode b.bir))
    (by decide +kernel)
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at test
  obtain ⟨⟨⟨⟨⟨bir, -⟩, output⟩, -⟩, sites⟩, carrier⟩ := test
  exact ⟨a, b, ranA, ranB, bir, output, payload_ne sites, payload_ne carrier⟩

open Evidence.Wire.Canonical (encode) in
/-- The registered checked runs of one program text under two paths: equal BIR trap tables,
equal BIR instruction parts, equal LCB source functions, and BIR carriers that differ (in the
project's file path, a name). -/
private theorem renamedPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .checked answerRenamedInput.stageSource = .ok b ∧
      payload a.bir.sites = payload b.bir.sites ∧ payload a.bir.functions = payload b.bir.functions ∧
      payload a.output.body = payload b.output.body ∧ payload a.bir.project ≠ payload b.bir.project := by
  obtain ⟨a, b, ranA, ranB, test⟩ := carriers_of_eval₂ (profile := lcbSample) (route := .checked)
    (route' := .checked) (input := answerInput) (input' := answerRenamedInput)
    (test := fun a b => decide (encode a.bir.sites = encode b.bir.sites) &&
      decide (encode a.bir.functions = encode b.bir.functions) &&
      decide (encode a.output.body = encode b.output.body) &&
      decide (encode a.bir.project ≠ encode b.bir.project))
    (by decide +kernel)
  simp only [Bool.and_eq_true, decide_eq_true_eq] at test
  obtain ⟨⟨⟨sites, functions⟩, body⟩, project⟩ := test
  exact ⟨a, b, ranA, ranB, payload_eq sites, payload_eq functions, payload_eq body, payload_ne project⟩

open Evidence.Wire.Canonical (encode) in
/-- The registered checked runs of one program with its local named `first` and `other`: equal
BIR trap tables, equal LCB source functions (the LCB function has no names), and BIR
instruction parts that differ (in the evidence keys that name the local). -/
private theorem localPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .checked firstInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .checked otherLocalInput.stageSource = .ok b ∧
      payload a.bir.sites = payload b.bir.sites ∧ payload a.output.body = payload b.output.body ∧
      payload a.bir.functions ≠ payload b.bir.functions := by
  obtain ⟨a, b, ranA, ranB, test⟩ := carriers_of_eval₂ (profile := lcbSample) (route := .checked)
    (route' := .checked) (input := firstInput) (input' := otherLocalInput)
    (test := fun a b => decide (encode a.bir.sites = encode b.bir.sites) &&
      decide (encode a.output.body = encode b.output.body) &&
      decide (encode a.bir.functions ≠ encode b.bir.functions))
    (by decide +kernel)
  simp only [Bool.and_eq_true, decide_eq_true_eq] at test
  obtain ⟨⟨sites, body⟩, functions⟩ := test
  exact ⟨a, b, ranA, ranB, payload_eq sites, payload_eq body, payload_ne functions⟩

/-- **BIR carrier substitution.** The receipt of the registered answer run whose certificate
records the producer's BIR digest of the registered overflow run's BIR carrier passes the checks
only if SHA-256 collides: their trap tables have different entry counts. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource =
      .ok overflow) (assembly assembly' : String)
    {c : PreLinkCertificate} (certified : lcbCertificateOf ⟨.checked, answerInput, answer, ran⟩ assembly = some c)
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LCBInputs} {stack' : Nat} (certifiedOverflow :
      lcbCertificateOf ⟨.unchecked, overflowInput, overflow, ranOverflow⟩ assembly' = some (lcbShape .unchecked id' b' inputs' stack'))
    {r : Receipt} (recorded : receiptFor { c with bir := b' } = some r) :
    checksOf .checked answerInput answer.bir answer.output assembly r → Sha256Collision := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain ⟨a, _, ranA, _, outputA, birA, -⟩ := answerPairLCB
  obtain ⟨o, _, ranO, _, birO, outputO, -⟩ := overflowPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOverflow ranO
  exact Digest.sha_ne (payload_ne_of (·.sites) (sites_payload_ne (by simp only; omega)))
    (lcbShape_sha certifiedOverflow).1 h.2.1.2.2.2.1

/-- **Trap-table substitution.** The receipt of the registered answer run whose certificate
records the producer's trap-table digest of the registered overflow run's output passes the checks
only if SHA-256 collides. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource =
      .ok overflow) (assembly assembly' : String)
    {c : PreLinkCertificate} (certified : lcbCertificateOf ⟨.checked, answerInput, answer, ran⟩ assembly = some c)
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LCBInputs} {stack' : Nat} (certifiedOverflow :
      lcbCertificateOf ⟨.unchecked, overflowInput, overflow, ranOverflow⟩ assembly' = some (lcbShape .unchecked id' b' inputs' stack'))
    {r : Receipt} (recorded : receiptFor (lcbChange ({ · with siteTable := inputs'.siteTable }) c) = some r) :
    checksOf .checked answerInput answer.bir answer.output assembly r → Sha256Collision := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain ⟨a, _, ranA, _, outputA, birA, -⟩ := answerPairLCB
  obtain ⟨o, _, ranO, _, birO, outputO, -⟩ := overflowPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOverflow ranO
  exact Digest.sha_ne (sites_payload_ne (by simp only; omega)) (lcbShape_sha certifiedOverflow).2.2.2
    h.2.1.2.2.2.2.2.2.2.2.1

/-! #### Content-sensitive substitutions

The two controls above tell the registered carriers apart by their trap tables' entry counts.
These pin the content the digests encode, one part at a time.

* **Instruction part.** The registered checked runs of `return 20 + 22` and `return 20 + 21` have
  equal BIR trap tables (both empty: each discharges its one overflow check) and BIR instruction
  parts that differ in an add operand. Recording the second's BIR digest in the first's
  certificate passes only if SHA-256 collides, so a BIR encoder that records only the trap table
  fails this control. The same pair's LCB source functions and jobs differ, and recording the
  second's function or job digest passes only if SHA-256 collides.
* **Trap-table part.** The registered unchecked runs of the overflow program above and of
  `return 255 + 1` each have one trap-table entry, at different operations and spans. Recording
  the second's output trap-table digest in the first's certificate passes only if SHA-256
  collides, so a trap-table encoder that records only the entry count fails. No pair of registered BIR carriers differs in
  trap entries alone, since each entry's origin is also its operation's in the instruction part;
  the BIR encoder's trap-table part is isolated by a carrier that is the registered answer run's
  with only its trap table replaced by the registered overflow run's, whose digest is the one the
  producer (`Evidence.Produce.lcbCertificate`) records for that carrier.
* **Content the `Repr` text carried (ISS-0160).** One program text under two paths gives BIR
  carriers with equal trap tables, equal instruction parts and equal LCB source functions, that
  differ only in the project's file path, a name. One program with its local named `first` and
  `other` (names of equal length, so every span agrees) gives BIR carriers with equal trap tables
  and equal LCB source functions whose instruction parts differ only in the evidence keys that
  name the local. Recording either pair's second BIR digest in the first's certificate passes
  only if SHA-256 collides. The kernel-evaluable prefix the previous test encoder hashed (trap
  entries, and operations with their sites and spans but not their evidence keys) could tell
  neither pair apart. Slice 0's programs are all of type `u8` and admit no mutable local, so no registered
  pair differs in a type, a layout or mutability alone; the codec writes all three
  (`Evidence.Carriers`, "The rule").

The registered checked runs these controls evaluate have empty trap tables, so no checked run
hosts a same-count, different-entry substitution. The trap-table content controls are therefore
stated at the registered unchecked runs, on their receipts' `RegistryReceiptChecks` at the
unchecked selection, under the claim the unchecked route names; the producer's receipt of such a
run passes those checks, and one under the checked claim is refused (the route control below). -/

/-- **BIR instruction substitution.** The receipt of the registered answer run whose certificate
records the producer's BIR digest of the registered run of `return 20 + 21`, whose trap table is
equal, passes the checks only if SHA-256 collides. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource =
      .ok other) (assembly assembly' : String)
    {c : PreLinkCertificate} (certified : lcbCertificateOf ⟨.checked, answerInput, answer, ran⟩ assembly = some c)
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LCBInputs} {stack' : Nat} (certifiedOther :
      lcbCertificateOf ⟨.checked, answerOtherInput, other, ranOther⟩ assembly' = some (lcbShape .checked id' b' inputs' stack'))
    {r : Receipt} (recorded : receiptFor { c with bir := b' } = some r) :
    checksOf .checked answerInput answer.bir answer.output assembly r → Sha256Collision := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain ⟨a, b, ranA, ranB, -, -, -, functions, -⟩ := answerPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  exact Digest.sha_ne (payload_ne_of (·.functions) (Ne.symm functions)) (lcbShape_sha certifiedOther).1
    h.2.1.2.2.2.1

/-- **LCB source-function substitution.** The receipt of the registered answer run whose
certificate records the producer's LCB source-function digest of the registered run of
`return 20 + 21` passes the checks only if SHA-256 collides. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource =
      .ok other) (assembly assembly' : String)
    {c : PreLinkCertificate} (certified : lcbCertificateOf ⟨.checked, answerInput, answer, ran⟩ assembly = some c)
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LCBInputs} {stack' : Nat} (certifiedOther :
      lcbCertificateOf ⟨.checked, answerOtherInput, other, ranOther⟩ assembly' = some (lcbShape .checked id' b' inputs' stack'))
    {r : Receipt} (recorded : receiptFor (lcbChange ({ · with function := inputs'.function }) c) = some r) :
    checksOf .checked answerInput answer.bir answer.output assembly r → Sha256Collision := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain ⟨a, b, ranA, ranB, -, -, -, -, body, -⟩ := answerPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  exact Digest.sha_ne (Ne.symm body) (lcbShape_sha certifiedOther).2.1 h.2.1.2.2.2.2.2.2.1

/-- **LCB job substitution.** The receipt of the registered answer run whose certificate records
the producer's LCB job digest of the registered run of `return 20 + 21` passes the checks only if
SHA-256 collides. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource =
      .ok other) (assembly assembly' : String)
    {c : PreLinkCertificate} (certified : lcbCertificateOf ⟨.checked, answerInput, answer, ran⟩ assembly = some c)
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LCBInputs} {stack' : Nat} (certifiedOther :
      lcbCertificateOf ⟨.checked, answerOtherInput, other, ranOther⟩ assembly' = some (lcbShape .checked id' b' inputs' stack'))
    {r : Receipt} (recorded : receiptFor (lcbChange ({ · with job := inputs'.job }) c) = some r) :
    checksOf .checked answerInput answer.bir answer.output assembly r → Sha256Collision := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain ⟨a, b, ranA, ranB, -, -, -, -, -, job⟩ := answerPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  exact Digest.sha_ne (Ne.symm job) (lcbShape_sha certifiedOther).2.2.1 h.2.1.2.2.2.2.2.2.2.1

/-- **BIR substitution by path (ISS-0160).** The receipt of the registered answer run whose
certificate records the producer's BIR digest of the registered run of the same text under another
path, whose trap table, instruction part and LCB source function are equal, passes the checks only
if SHA-256 collides. -/
example {answer renamed : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranRenamed : Driver.carriers (Driver.production lcbSample) .checked answerRenamedInput.stageSource =
      .ok renamed) (assembly assembly' : String)
    {c : PreLinkCertificate} (certified : lcbCertificateOf ⟨.checked, answerInput, answer, ran⟩ assembly = some c)
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LCBInputs} {stack' : Nat} (certifiedRenamed :
      lcbCertificateOf ⟨.checked, answerRenamedInput, renamed, ranRenamed⟩ assembly' = some (lcbShape .checked id' b' inputs' stack'))
    {r : Receipt} (recorded : receiptFor { c with bir := b' } = some r) :
    checksOf .checked answerInput answer.bir answer.output assembly r → Sha256Collision := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain ⟨a, b, ranA, ranB, -, -, -, project⟩ := renamedPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranRenamed ranB
  exact Digest.sha_ne (payload_ne_of (·.project) (Ne.symm project)) (lcbShape_sha certifiedRenamed).1
    h.2.1.2.2.2.1

/-- **BIR substitution by a local's name (ISS-0160).** The certificate of the registered run with
the local `first` that records the producer's BIR digest of the registered run with the local
`other`, whose trap table and LCB source function are equal, passes the envelope only if SHA-256
collides. -/
example {first other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked firstInput.stageSource = .ok first)
    (ranOther : Driver.carriers (Driver.production lcbSample) .checked otherLocalInput.stageSource =
      .ok other) (assembly assembly' : String)
    {c : PreLinkCertificate} (_certified : lcbCertificateOf ⟨.checked, firstInput, first, ran⟩ assembly = some c)
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LCBInputs} {stack' : Nat} (certifiedOther :
      lcbCertificateOf ⟨.checked, otherLocalInput, other, ranOther⟩ assembly' = some (lcbShape .checked id' b' inputs' stack')) :
    PreLinkEnvelope receiptContext firstInput { c with bir := b' } first.bir first.output
      (registeredBuild first.output assembly) → Sha256Collision := by
  intro h
  obtain ⟨a, b, ranA, ranB, -, -, functions⟩ := localPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  exact Digest.sha_ne (payload_ne_of (·.functions) (Ne.symm functions)) (lcbShape_sha certifiedOther).1 h.2.2.2.1

/-- **The certificate's claim is the run's route's.** A receipt of the registered unchecked run
claims the unchecked guarantee, or it is refused. The fixture derives the claim from the run
(`lcbCertificateOf`): the producer's certificate of the registered unchecked run records the
unchecked claim, and its receipt passes the receipt checks at the unchecked selection
(`receiptChecksAt`). The negative control is the form the fixture replaced, as a local copy
(`freeRoute`): the producer's certificate of a run's carriers under a route and claim the caller
names. On the same run it issues a certificate recording the checked claim for the unchecked
carriers, whose receipt the checks at the unchecked selection refuse by the claim check alone. The
kernel evaluates the run, the assembly, both certificates and both receipts: nothing is assumed of
the run, the assembly or a digest. -/
example :
    let freeRoute (run : LCBRun) (assembly : String) (route : Interfaces.Route) : Option PreLinkCertificate :=
      (Evidence.Produce.lcbCertificate { lcbInputs run assembly with route } (testClaim .lcb route) sampleProfile
        samplePins run.carriers.bir run.carriers.output run.fields).map ({ · with evidenceGraph := certificateGraph })
    ∃ run : LCBRun, run.route = .unchecked ∧ run.input = overflowInput ∧
    ∃ assembly, Backend.EmitLCB.assemble run.carriers.output = .ok assembly ∧
    (∃ c r, lcbCertificateOf run assembly = some c ∧ c.claim = testClaim .lcb .unchecked ∧ receiptFor c = some r ∧
      checksOf run.route run.input run.carriers.bir run.carriers.output assembly r) ∧
    (∃ c r, freeRoute run assembly .checked = some c ∧ c.claim = testClaim .lcb .checked ∧ receiptFor c = some r ∧
      ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly r) := by
  intro freeRoute
  obtain ⟨run, route, input, produced⟩ := run_of_eval (profile := lcbSample) (route := .unchecked) (input := overflowInput)
    (test := fun run => match Backend.EmitLCB.assemble run.carriers.output with
      | .ok assembly =>
        ((lcbCertificateOf run assembly).bind receiptFor).isSome &&
          ((freeRoute run assembly .checked).bind receiptFor).isSome
      | .error _ => false)
    (by decide +kernel)
  revert produced
  cases assembled : Backend.EmitLCB.assemble run.carriers.output with
  | error _ => intro h; cases h
  | ok assembly =>
    intro produced
    obtain ⟨derived, free⟩ := Bool.and_eq_true_iff.mp produced
    obtain ⟨r, receipt⟩ := Option.isSome_iff_exists.mp derived
    obtain ⟨c, certified, recorded⟩ := Option.bind_eq_some_iff.mp receipt
    obtain ⟨r', receipt'⟩ := Option.isSome_iff_exists.mp free
    obtain ⟨c', certified', recorded'⟩ := Option.bind_eq_some_iff.mp receipt'
    obtain ⟨-, stack₀, id₀, b₀, inputs₀, -, -, -, -, rfl⟩ := lcbCertificateOf_spec certified
    have issued := certified'
    simp only [freeRoute, Option.map_eq_some_iff] at issued
    obtain ⟨c'', produced', rfl⟩ := issued
    obtain ⟨-, stack, id, b, inputs, -, -, -, -, rfl⟩ := Evidence.Produce.lcbCertificate_spec produced'
    refine ⟨run, route, input, assembly, assembled,
      ⟨_, r, certified, by rw [route], recorded, receiptChecksAt run assembled rfl certified recorded⟩,
      ⟨_, r', certified', rfl, recorded', ?_⟩⟩
    obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded'
    rintro ⟨_, h⟩
    have claimed := congrArg (·.key.route) h.2.2.2.2.2.2.2.2.1
    rw [route] at claimed
    exact absurd claimed nofun

/-- **Trap-table content substitution.** The receipt of the registered unchecked overflow run
whose certificate records the producer's trap-table digest of the registered unchecked run of
`return 255 + 1`, whose trap table has as many entries, passes the checks only if SHA-256 collides. -/
example {overflow other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok overflow)
    (ranOther : Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource =
      .ok other) (assembly assembly' : String)
    {c : PreLinkCertificate} (certified : lcbCertificateOf ⟨.unchecked, overflowInput, overflow, ran⟩ assembly = some c)
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LCBInputs} {stack' : Nat} (certifiedOther :
      lcbCertificateOf ⟨.unchecked, overflowOtherInput, other, ranOther⟩ assembly' = some (lcbShape .unchecked id' b' inputs' stack'))
    {r : Receipt} (recorded : receiptFor (lcbChange ({ · with siteTable := inputs'.siteTable }) c) = some r) :
    checksOf .unchecked overflowInput overflow.bir overflow.output assembly r → Sha256Collision := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain ⟨a, b, ranA, ranB, -, -, sites, -⟩ := overflowPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  exact Digest.sha_ne (Ne.symm sites) (lcbShape_sha certifiedOther).2.2.2 h.2.1.2.2.2.2.2.2.2.2.1

/-- **BIR substitution between same-count trap tables.** The receipt of the registered unchecked
overflow run whose certificate records the producer's BIR digest of the registered unchecked run of
`return 255 + 1`, whose BIR trap table has as many entries, passes the checks only if SHA-256
collides. -/
example {overflow other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok overflow)
    (ranOther : Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource =
      .ok other) (assembly assembly' : String)
    {c : PreLinkCertificate} (certified : lcbCertificateOf ⟨.unchecked, overflowInput, overflow, ran⟩ assembly = some c)
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LCBInputs} {stack' : Nat} (certifiedOther :
      lcbCertificateOf ⟨.unchecked, overflowOtherInput, other, ranOther⟩ assembly' = some (lcbShape .unchecked id' b' inputs' stack'))
    {r : Receipt} (recorded : receiptFor { c with bir := b' } = some r) :
    checksOf .unchecked overflowInput overflow.bir overflow.output assembly r → Sha256Collision := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain ⟨a, b, ranA, ranB, -, -, -, bir⟩ := overflowPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  exact Digest.sha_ne (Ne.symm bir) (lcbShape_sha certifiedOther).1 h.2.1.2.2.2.1

/-- **BIR trap-table part.** The certificate of the registered answer run that records the
producer's BIR digest (`Evidence.Produce.lcbCertificate`, on the run's inputs) of its own BIR
carrier with only the trap table replaced by the registered overflow run's passes the envelope only
if SHA-256 collides. The replaced carrier is no run's, so its digest is taken from the producer on
that carrier directly rather than from `lcbCertificateOf`. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource =
      .ok overflow) (assembly : String)
    {c : PreLinkCertificate} (_certified : lcbCertificateOf ⟨.checked, answerInput, answer, ran⟩ assembly = some c)
    {hybrid : PreLinkCertificate} (certifiedHybrid :
      Evidence.Produce.lcbCertificate (lcbInputs ⟨.checked, answerInput, answer, ran⟩ assembly) (testClaim .lcb .checked)
        sampleProfile samplePins { answer.bir with sites := overflow.bir.sites } answer.output
        (ssaFieldsOf (Driver.production lcbSample) answer) = some hybrid) :
    PreLinkEnvelope receiptContext answerInput { c with bir := hybrid.bir } answer.bir answer.output
      (registeredBuild answer.output assembly) → Sha256Collision := by
  intro h
  obtain ⟨-, stack', id', b', inputs', -, -, hybridBIR, -, rfl⟩ := Evidence.Produce.lcbCertificate_spec certifiedHybrid
  obtain ⟨a, _, ranA, _, outputA, birA, -⟩ := answerPairLCB
  obtain ⟨o, _, ranO, _, birO, outputO, -⟩ := overflowPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOverflow ranO
  exact Digest.sha_ne (payload_ne_of (·.sites) (sites_payload_ne (by simp only; omega)))
    (Digest.shaList_eq .bir _ ▸ hybridBIR) h.2.2.2.1

end Concrete.Certificate
