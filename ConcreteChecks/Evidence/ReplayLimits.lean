import Concrete.Evidence.Produce
import Concrete.Driver.Slice0Registration
import ConcreteChecks.Evidence.Fixture

/-!
# Replay-level controls of the record limits (R-0743 step 7d.4)

Each checked term is its record limits and the same checks of the record read without them
(`Replay.check_eq_within`, `Replay.checkLLVM_eq_within`, `Replay.checkRefusal_eq_within`). These
controls show that the limits are what refuses: each is a receipt the guard-free term
(`Replay.checkWith Records.receiptFile.read`) accepts, recorded on the registered run by the producer
without its guards (`Produce.lcbRecord`), whose file the checked term refuses one past a bound and
accepts at it. A replay that decoded without the guard would accept the receipt past the bound,
so each control fails.

The receipts are recorded on the answer program's registered checked run at the production LCB
profile of `x86_64-linux`, the compatibility path, where replay assembles no body; that the
guard-free term accepts each is `Produce.lcbRecord_checkWith`.

* **Width** (numbers of at most ten LEB128 bytes): the claim's evidence version, at `2 ^ 70 - 1`
  (ten bytes) and `2 ^ 70` (eleven), recorded by a registration that registers the claim at that
  version (`versioned`): the production profile fixes every recorded resource bound, and a
  project's budgets are at most `2 ^ 63 - 1`. The kernel evaluates the run, the record and the limits.
* **Count** (at most `2 ^ 16` children per node): the execution-trust list the environment and the
  receipt carry, with `2 ^ 16` and `2 ^ 16 + 1` empty entries.
* **Length** (at most 1 MiB of tree after the magic): a receipt whose one execution-trust entry pads
  its tree to exactly `2 ^ 20` bytes, and one whose entry is one byte longer.
* **Depth** (at most 64 nested nodes): no receipt nests more than 22 nodes nor any refusal
  certificate more than 38 (`Records.receipt_depth`, `Records.refusalCertificate_depth`, read off
  the instances by the `Wire.Canonical.depth_le_*` lemmas), so the depth bound decides every record file
  as any bound of at least that depth does (`Records.within_receipt`, `Records.within_refusal`): it
  refuses no record a guard-free term accepts, and no replay-level control can show it refusing one.
  The controls here show that each checked term refuses a file of 65 nested nodes, for every
  registry and input, before any typed decoding (the limits are the first conjunct of each term),
  while the file of 64 is within the limits and refused only by the typed decoders.

The count and length controls evaluate the run and the record once, with an empty execution-trust
list (`base_spec`); the receipts with the large lists are that record with the list
(`recordOn_trust`: the run, the certificate and its digest do not read the list), and what the
limits decide of them follows from the base record's tree and the list's lengths
(`within_trust`, from `Wire.Tree.within_encode`), with no evaluation of the scan over the large
files.

Beyond the bound, every file longer than the magic and 1 MiB is refused by all three terms, for
every input (the end of the file).
-/

namespace ConcreteChecks.Evidence.ReplayLimits

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- The CLI's registration of Slice 0, with an evidence reader that accepts nothing. -/
private def registry : ClaimRegistry := slice0Claims ⟨fun _ _ => False⟩

private def key : Driver.InstanceKey := ⟨ConcreteSpec.StageInterface.slice0, .lcb, .checked⟩

/-- The claim the registration records for the checked LCB key. -/
private def claim : Driver.ClaimId :=
  ((registry.claims key).map (·.claim)).getD ⟨key, .anonymous, 0, 0⟩

private def native : Replay.NativeDigests :=
  ⟨fixture .objectFile 3, fixture .objectFile 4, [fixture .linkInput 5], fixture .executable 7⟩

/-- The verifier's inputs on `x86_64-linux` in single-file mode, with execution-trust list `trust`. -/
private def build (trust : List String) : Replay.BuildInputs :=
  ⟨⟨ConcreteSpec.StageInterface.slice0, .checked, .x86_64Linux, Sanity.answerInput, none, .empty,
    ⟨fixture .compiler 1, fixture .spec 2, [], trust⟩, native⟩, .empty⟩

/-- The production LCB profile on `x86_64-linux` (`ProductionProfile`), listing the invocations of
the LCB plan's fixture pins (`lcbPins`). -/
private def profile : ImageTheorem.Profile :=
  ⟨.x86_64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork,
   (lcbPins .x86_64Linux).map (·.invocation)⟩

/-- What the producer without its guards records on the run `registry` selects for `claim` at the
production profile, with the execution-trust list `trust`. -/
private def recordWith (registry : ClaimRegistry) (claim : Driver.ClaimId) (trust : List String) :
    Option Receipt :=
  match Driver.selectClaim registry key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim with
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) .checked
        (Sanity.answerInput.stageSourceFor ConcreteSpec.StageInterface.slice0) with
    | some (.ok c) =>
      Produce.lcbRecord (build trust) claim profile (lcbPins .x86_64Linux) c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c)
    | _ => none
  | .error _ => none

/-- What the producer without its guards records on the registered run, with the execution-trust
list `trust`. -/
private def recordOn (trust : List String) : Option Receipt := recordWith registry claim trust

/-- The claim is in the library's record format. -/
private theorem claim_format : claim.format = Records.format := by decide +kernel

/-- **On a record of `recordWith` the checked term is exactly the record limits**, for a claim in
the library's record format: the guard-free term accepts it (`Produce.lcbRecord_checkWith`: the
profile is the production profile of the verifier's target, the compatibility path, where replay
assembles no body, at the project's SSA work limit), and the checked term is the limits and the
guard-free term (`Replay.check_eq_within`). -/
private theorem recordWith_check (registry : ClaimRegistry) {claim : Driver.ClaimId}
    (format : claim.format = Records.format) (trust : List String) :
    (recordWith registry claim trust).map (fun r => Replay.checkWith Records.receiptFile.read registry
        ⟨build trust, Records.receiptFile.encode r⟩) = (recordWith registry claim trust).map (fun _ => true) ∧
      (recordWith registry claim trust).map (fun r => Replay.check registry ⟨build trust, Records.receiptFile.encode r⟩) =
        (recordWith registry claim trust).map (fun r => Records.within (Records.receiptFile.encode r)) := by
  have accepted : ∀ r, recordWith registry claim trust = some r →
      Replay.checkWith Records.receiptFile.read registry ⟨build trust, Records.receiptFile.encode r⟩ = true := by
    intro r recorded
    unfold recordWith at recorded
    split at recorded
    · rename_i sel selected
      split at recorded
      · rename_i c sparse
        rw [Produce.lcbRecord_checkWith (i := build trust) selected sparse rfl format rfl ⟨rfl, rfl, rfl, rfl⟩
          recorded]
        rfl
      · cases recorded
    · cases recorded
  cases recorded : recordWith registry claim trust with
  | none => exact ⟨rfl, rfl⟩
  | some r =>
    refine ⟨by simp [accepted r recorded], ?_⟩
    simp only [Option.map_some, Replay.check_eq_within]
    rw [accepted r recorded, Bool.and_true]

/-- `recordWith_check` at the registered claim. -/
private theorem recordOn_check (trust : List String) :
    (recordOn trust).map (fun r => Replay.checkWith Records.receiptFile.read registry
        ⟨build trust, Records.receiptFile.encode r⟩) = (recordOn trust).map (fun _ => true) ∧
      (recordOn trust).map (fun r => Replay.check registry ⟨build trust, Records.receiptFile.encode r⟩) =
        (recordOn trust).map (fun r => Records.within (Records.receiptFile.encode r)) :=
  recordWith_check registry claim_format trust

set_option maxRecDepth 100000

/-! ## The execution-trust list

The count and length controls vary the one receipt field the run, the certificate and the
certificate's digest do not read: the execution-trust list the environment hands the producer. So
every receipt they use is the receipt recorded with an empty list (`base`, evaluated once by the
kernel), with that list (`recordOn_trust`), and what the limits decide of it is what they decide of
the base receipt and of the list's tree (`within_trust`): the large lists are read through their
lengths, never evaluated. -/

/-- The producer without its guards records the certificate the same way whatever the environment's
execution-trust list is, and puts the list in the receipt. -/
private theorem lcbRecord_trust (trust : List String) (p : ImageTheorem.Profile)
    {slice : ConcreteSpec.StageInterface.Slice} {q : Interfaces.Profile}
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) q) (output : Interfaces.LCBInput q)
    (fields : SSAFields) :
    Produce.lcbRecord (build trust) claim p (lcbPins .x86_64Linux) bir output fields =
      (Produce.lcbRecord (build []) claim p (lcbPins .x86_64Linux) bir output fields).map ({ · with executionTrust := trust }) := by
  have same : Produce.lcbCertificate (build trust) claim p (lcbPins .x86_64Linux) bir output fields =
      Produce.lcbCertificate (build []) claim p (lcbPins .x86_64Linux) bir output fields := rfl
  unfold Produce.lcbRecord
  rw [same]
  cases Produce.lcbCertificate (build []) claim p (lcbPins .x86_64Linux) bir output fields with
  | none => rfl
  | some c =>
    show (Produce.receipt _ _ c) = (Produce.receipt _ _ c).map _
    unfold Produce.receipt
    cases Digest.shaList .preLinkCertificate (Wire.Canonical.encode c) <;> rfl

/-- **The receipt recorded with execution-trust list `trust`** is the one recorded with none, with
that list. -/
private theorem recordOn_trust (trust : List String) :
    recordOn trust = (recordOn []).map ({ · with executionTrust := trust }) := by
  unfold recordOn recordWith
  split
  · split
    · exact lcbRecord_trust trust _ _ _ _
    · rfl
  · rfl

open Wire.Canonical (toTree) in
/-- A receipt's tree: its fields' trees, in declaration order, as right-nested pairs. -/
private theorem receipt_tree (r : Receipt) : toTree r =
    .node 0 [toTree r.executable, .node 0 [toTree r.note, .node 0 [toTree r.certificate,
      .node 0 [toTree r.certificateDigest, .node 0 [toTree r.binding, .node 0 [toTree r.evidenceGraph,
      .node 0 [toTree r.facts, .node 0 [toTree r.openPremises,
      .node 0 [toTree r.executionTrust, toTree r.replay]]]]]]]]] := rfl

private abbrev limits : Wire.Tree.Limits := Codecs.recordLimits

open Wire.Canonical (toTree) in
/-- The tree of a receipt with execution-trust list `trust` is as long as that with none, less the
empty list's three bytes, and the list's. -/
private theorem encode_trust (r : Receipt) (trust : List String) :
    (toTree { r with executionTrust := trust }).encode.length + 3 =
      (toTree { r with executionTrust := [] }).encode.length + (toTree trust).encode.length := by
  have empty : (toTree ([] : List String)).encode.length = 3 := rfl
  rw [receipt_tree, receipt_tree]
  simp only [Wire.Tree.encode, Wire.Tree.encodeAll, List.length_cons, List.length_append, List.length_nil]
  omega

open Wire.Canonical (toTree) in
/-- The tree of a receipt with execution-trust list `trust` fits the record limits when that with
none does and the list's tree fits, enclosed by the nine pairs around it. -/
private theorem fits_trust (r : Receipt) (trust : List String) :
    Wire.Tree.fits limits 0 (toTree { r with executionTrust := trust }) =
      (Wire.Tree.fits limits 0 (toTree { r with executionTrust := [] }) &&
        Wire.Tree.fits limits 9 (toTree trust)) := by
  have empty : Wire.Tree.fits limits 9 (toTree ([] : List String)) = true := by decide
  rw [receipt_tree, receipt_tree]
  simp only [Wire.Tree.fits_pair (L := limits) (by decide) (by decide), empty, Bool.and_true]
  cases Wire.Tree.fits limits 9 (toTree trust) <;> simp

open Wire.Canonical (toTree) in
/-- **What the limits decide of a receipt with execution-trust list `trust`**: its length, from
that of the receipt with none and the list's tree, and that both fit. -/
private theorem within_trust (r : Receipt) (trust : List String) :
    Records.within (Records.receiptFile.encode { r with executionTrust := trust }) =
      (decide ((toTree { r with executionTrust := [] }).encode.length + (toTree trust).encode.length ≤
          2 ^ 20 + 3) &&
        Wire.Tree.fits limits 0 (toTree { r with executionTrust := [] }) &&
        Wire.Tree.fits limits 9 (toTree trust)) := by
  rw [Records.within_file]
  change Wire.Tree.within _ (Wire.Canonical.encode _) = _
  rw [Wire.Canonical.encode_eq, Wire.Tree.within_encode, fits_trust, Bool.and_assoc]
  congr 1
  have := encode_trust r trust
  exact decide_eq_decide.mpr ⟨fun h => by change _ ≤ 2 ^ 20 at h; omega,
    fun h => by change _ ≤ 2 ^ 20; omega⟩

open Wire.Canonical (toTree) in
/-- A receipt's file: the magic, then its tree. -/
private theorem file_length (r : Receipt) :
    (Records.receiptFile.encode r).length = Codecs.magic.length + (toTree r).encode.length := by
  show (Codecs.magic ++ Wire.Canonical.encode r).length = _
  rw [List.length_append, Wire.Canonical.encode_eq]

/-- `n` empty execution-trust entries. -/
private abbrev empties (n : Nat) : List String := List.replicate n ""

open Wire.Canonical (toTree) in
private theorem empties_tree (n : Nat) : toTree (empties n) = .node 0 (List.replicate n (.bytes [])) := by
  show Wire.Tree.node 0 ((List.replicate n "").map toTree) = _
  rw [List.map_replicate]
  rfl

open Wire.Canonical (toTree) in
private theorem empties_length (n : Nat) :
    (toTree (empties n)).encode.length = 2 + (Wire.Codec.natBytes n).length + 2 * n := by
  have zero : Wire.Codec.nat.encode 0 = [0] := rfl
  have count : Wire.Codec.nat.encode n = Wire.Codec.natBytes n := rfl
  have leaf : (Wire.Tree.bytes []).encode.length = 2 := rfl
  rw [empties_tree, Wire.Tree.encode, List.length_cons, List.length_append, List.length_append,
    List.length_replicate, zero, count, Wire.Tree.encodeAll_replicate_length, leaf]
  simp only [List.length_cons, List.length_nil]
  omega

open Wire.Canonical (toTree) in
private theorem empties_fits {n : Nat} (narrow : (Wire.Codec.natBytes n).length ≤ 10) :
    Wire.Tree.fits limits 9 (toTree (empties n)) = decide (n ≤ 2 ^ 16) := by
  have leaf : Wire.Tree.fits limits (9 + 1) (.bytes []) = true := by decide
  have zero : (Wire.Codec.natBytes 0).length = 1 := rfl
  rw [empties_tree]
  simp only [Wire.Tree.fits, List.length_replicate, Wire.Tree.fitsAll_replicate leaf, Bool.and_true]
  rw [Bool.eq_iff_iff]
  simp only [limits, Codecs.recordLimits, zero, narrow, decide_true, Bool.and_eq_true, decide_eq_true_eq]
  exact ⟨fun h => decide_eq_true_iff.mp h.1.2, fun h => ⟨⟨⟨by decide, trivial⟩, decide_eq_true_iff.mpr h⟩, rfl⟩⟩

/-- Text of `n` bytes: the letter `a`, `n` times. -/
private def pad (n : Nat) : String := String.ofList (List.replicate n 'a')

private theorem pad_bytes (n : Nat) : (pad n).toUTF8.data.toList = List.replicate n 97 := by
  have letter : String.utf8EncodeChar 'a' = [97] := by decide
  rw [pad, String.toUTF8, String.toByteArray_ofList, List.utf8Encode, List.toList_data_toByteArray,
    List.flatMap_replicate, letter]
  induction n with
  | zero => rfl
  | succ n ih => rw [List.replicate_succ, List.flatten_cons, ih]; rfl

open Wire.Canonical (toTree) in
private theorem pad_tree (n : Nat) : toTree [pad n] = .node 0 [.bytes (List.replicate n 97)] := by
  show Wire.Tree.node 0 [Wire.Tree.bytes (pad n).toUTF8.data.toList] = _
  rw [pad_bytes]

open Wire.Canonical (toTree) in
private theorem pad_length (n : Nat) :
    (toTree [pad n]).encode.length = 4 + (Wire.Codec.natBytes n).length + n := by
  have zero : Wire.Codec.nat.encode 0 = [0] := rfl
  have one : Wire.Codec.nat.encode 1 = [1] := rfl
  rw [pad_tree]
  simp only [Wire.Tree.encode, Wire.Tree.encodeAll, zero, one, Wire.Codec.bytes_encode, List.length_cons,
    List.length_append, List.length_nil, List.length_replicate]
  omega

open Wire.Canonical (toTree) in
private theorem pad_fits (n : Nat) :
    Wire.Tree.fits limits 9 (toTree [pad n]) = decide ((Wire.Codec.natBytes n).length ≤ 10) := by
  have zero : (Wire.Codec.natBytes 0).length = 1 := rfl
  have one : (Wire.Codec.natBytes 1).length = 1 := rfl
  rw [pad_tree]
  simp [Wire.Tree.fits, Wire.Tree.fitsAll, limits, Codecs.recordLimits, zero, one]

/-- The receipt recorded at the production profile with an empty execution-trust list. -/
private def base : Option Receipt := recordOn []

open Wire.Canonical (toTree) in
/-- The length of a receipt's tree with an empty execution-trust list. -/
private def baseLength (r : Receipt) : Nat := (toTree { r with executionTrust := [] }).encode.length

/-- The length of the text that, as the one execution-trust entry, brings the base receipt's tree to
exactly 1 MiB (`pad_length`, `encode_trust`). -/
private def padding : Nat := (base.map fun r => 2 ^ 20 - baseLength r - 4).getD 0

open Wire.Canonical (toTree) in
/-- What the kernel evaluates of the base receipt, once: it is recorded, fits the limits, is at least
`2 ^ 18` bytes shorter than 1 MiB, and the padding's length takes three LEB128 bytes, as does one
more. -/
private theorem base_spec : ∃ r, base = some r ∧
    Wire.Tree.fits limits 0 (toTree { r with executionTrust := [] }) = true ∧ baseLength r + 2 ^ 18 ≤ 2 ^ 20 ∧
    padding = 2 ^ 20 - baseLength r - 4 ∧ (Wire.Codec.natBytes padding).length = 3 ∧
    (Wire.Codec.natBytes (padding + 1)).length = 3 := by
  have facts : base.map (fun r => Wire.Tree.fits limits 0 (toTree { r with executionTrust := [] }) &&
      decide (baseLength r + 2 ^ 18 ≤ 2 ^ 20) && decide (padding = 2 ^ 20 - baseLength r - 4) &&
      decide ((Wire.Codec.natBytes padding).length = 3) &&
      decide ((Wire.Codec.natBytes (padding + 1)).length = 3)) = some true := by
    decide +kernel
  cases recorded : base with
  | none => rw [recorded] at facts; cases facts
  | some r =>
    rw [recorded] at facts
    simp only [Option.map_some, Option.some.injEq, Bool.and_eq_true, decide_eq_true_eq] at facts
    exact ⟨r, rfl, facts.1.1.1.1, facts.1.1.1.2, facts.1.1.2, facts.1.2, facts.2⟩

/-! ## Width

The production profile fixes every resource bound the certificate records (`ProductionProfile`),
and a project's stack budget and SSA work limit are at most `2 ^ 63 - 1`, nine LEB128 bytes. The
number the control widens is the claim's evidence version, which replay reads only as the
registered claim's (`Driver.selectClaim`): a registration that records the checked LCB key's claim
at evidence version `version` (`versioned`), on whose run the producer records the receipt. -/

/-- The CLI's registration, recording the checked LCB key's claim at evidence version `version`. -/
private def versioned (version : Nat) : ClaimRegistry :=
  { registry with
    claims := fun k => (registry.claims k).map fun e => { e with claim := { e.claim with evidenceVersion := version } } }

/-- The registered claim at evidence version `version`. -/
private def claimAt (version : Nat) : Driver.ClaimId := { claim with evidenceVersion := version }

/-- What the producer without its guards records on the run of `versioned version`, with the
execution-trust list `trust`. -/
private abbrev recordAt (version : Nat) (trust : List String) : Option Receipt :=
  recordWith (versioned version) (claimAt version) trust

-- At ten LEB128 bytes the claim's evidence version is within the limits and replay accepts the
-- receipt; at eleven the guard-free term still accepts it and replay refuses it.
example : (recordAt (2 ^ 70 - 1) ["fixture execution trust"]).map (fun r => Replay.check
      (versioned (2 ^ 70 - 1)) ⟨build ["fixture execution trust"], Records.receiptFile.encode r⟩) = some true ∧
    (recordAt (2 ^ 70) ["fixture execution trust"]).map (fun r => Replay.checkWith Records.receiptFile.read
      (versioned (2 ^ 70)) ⟨build ["fixture execution trust"], Records.receiptFile.encode r⟩) = some true ∧
    (recordAt (2 ^ 70) ["fixture execution trust"]).map (fun r => Replay.check (versioned (2 ^ 70))
      ⟨build ["fixture execution trust"], Records.receiptFile.encode r⟩) = some false := by
  obtain ⟨_, atBound⟩ := recordWith_check (versioned (2 ^ 70 - 1)) (claim := claimAt (2 ^ 70 - 1))
    claim_format ["fixture execution trust"]
  obtain ⟨past, past'⟩ := recordWith_check (versioned (2 ^ 70)) (claim := claimAt (2 ^ 70)) claim_format
    ["fixture execution trust"]
  rw [atBound, past, past']
  decide +kernel

/-! ## Count -/

-- With `2 ^ 16` execution-trust entries the receipt is within the limits and replay accepts it;
-- with `2 ^ 16 + 1` the guard-free term still accepts it and replay refuses it.
example : (recordOn (empties (2 ^ 16))).map (fun r => Replay.check registry
      ⟨build (empties (2 ^ 16)), Records.receiptFile.encode r⟩) = some true ∧
    (recordOn (empties (2 ^ 16 + 1))).map (fun r => Replay.checkWith
      Records.receiptFile.read registry ⟨build (empties (2 ^ 16 + 1)), Records.receiptFile.encode r⟩) =
      some true ∧
    (recordOn (empties (2 ^ 16 + 1))).map (fun r => Replay.check registry
      ⟨build (empties (2 ^ 16 + 1)), Records.receiptFile.encode r⟩) = some false := by
  obtain ⟨_, atBound⟩ := recordOn_check (empties (2 ^ 16))
  obtain ⟨past, past'⟩ := recordOn_check (empties (2 ^ 16 + 1))
  obtain ⟨r, recorded, fit, short, -⟩ := base_spec
  have recorded : recordOn [] = some r := recorded
  have wide : (Wire.Codec.natBytes (2 ^ 16)).length = 3 ∧ (Wire.Codec.natBytes (2 ^ 16 + 1)).length = 3 := by
    decide +kernel
  simp only [baseLength] at short
  refine ⟨?_, ?_, ?_⟩
  · rw [atBound, recordOn_trust, recorded]
    simp only [Option.map_some, within_trust, empties_length, empties_fits (n := 2 ^ 16) (by rw [wide.1]; decide), fit, wide.1]
    simp
    omega
  · rw [past, recordOn_trust, recorded]
    rfl
  · rw [past', recordOn_trust, recorded]
    simp only [Option.map_some, within_trust, empties_fits (n := 2 ^ 16 + 1) (by rw [wide.2]; decide)]
    simp

/-! ## Length -/

-- The receipt whose tree is exactly 1 MiB (its file the magic and 1 MiB) is within the limits and
-- replay accepts it; one byte longer, the guard-free term still accepts it and replay refuses it.
example : (recordOn [pad padding]).map
      (fun r => (Records.receiptFile.encode r).length) = some (Codecs.magic.length + 2 ^ 20) ∧
    (recordOn [pad padding]).map (fun r => Replay.check registry
      ⟨build [pad padding], Records.receiptFile.encode r⟩) = some true ∧
    (recordOn [pad (padding + 1)]).map
      (fun r => (Records.receiptFile.encode r).length) = some (Codecs.magic.length + 2 ^ 20 + 1) ∧
    (recordOn [pad (padding + 1)]).map (fun r => Replay.checkWith
      Records.receiptFile.read registry ⟨build [pad (padding + 1)], Records.receiptFile.encode r⟩) =
      some true ∧
    (recordOn [pad (padding + 1)]).map (fun r => Replay.check registry
      ⟨build [pad (padding + 1)], Records.receiptFile.encode r⟩) = some false := by
  obtain ⟨_, atBound⟩ := recordOn_check [pad padding]
  obtain ⟨past, past'⟩ := recordOn_check [pad (padding + 1)]
  obtain ⟨r, recorded, fit, short, padded, wide, wide'⟩ := base_spec
  have recorded : recordOn [] = some r := recorded
  have at_length := encode_trust r [pad padding]
  have past_length := encode_trust r [pad (padding + 1)]
  rw [pad_length] at at_length past_length
  simp only [baseLength] at short padded
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · rw [recordOn_trust, recorded]
    simp only [Option.map_some, file_length, Option.some.injEq]
    omega
  · rw [atBound, recordOn_trust, recorded]
    simp only [Option.map_some, within_trust, pad_length, pad_fits, fit, wide]
    simp
    omega
  · rw [recordOn_trust, recorded]
    simp only [Option.map_some, file_length, Option.some.injEq]
    omega
  · rw [past, recordOn_trust, recorded]
    rfl
  · rw [past', recordOn_trust, recorded]
    simp only [Option.map_some, within_trust, pad_length, pad_fits, fit, wide']
    simp
    omega

/-! ## Depth

No receipt nests more than 22 nodes nor any refusal certificate more than 38
(`Records.receipt_depth`, `Records.refusalCertificate_depth`), so the depth bound refuses no
record a guard-free term accepts (`Records.within_receipt`, `Records.within_refusal`), the
produced receipts above among them. It bounds the decoder's work on hostile input, and every term
applies it before decoding: `Codec.readBounded` reads only what the limits accept, and the limits are
the first conjunct of each term. -/

/-- `n` nested nodes, each with one child, around a number. -/
private def nested : Nat → Wire.Tree
  | 0 => .nat 0
  | n + 1 => .node 0 [nested n]

/-- A record file whose tree is `n` nested nodes. -/
private def deep (n : Nat) : List UInt8 := Codecs.magic ++ (nested n).encode

-- Sixty-four nested nodes are within the limits, and only the typed decoders refuse them;
-- sixty-five are refused by the limits.
private theorem deep_limits : Records.within (deep 64) = true ∧ Records.receiptFile.read (deep 64) = none ∧
    Records.refusalFile.read (deep 64) = none ∧ Records.within (deep 65) = false := by
  decide +kernel

-- So each term refuses the file of sixty-five nested nodes before decoding it, for every registry
-- and input.
example (registry : ClaimRegistry) (i : Replay.BuildInputs) :
    Replay.check registry ⟨i, deep 65⟩ = false := by
  rw [Replay.check_eq_within, deep_limits.2.2.2, Bool.false_and]

example (registry : ClaimRegistry) (i : Replay.LLVMBuildInputs) :
    Replay.checkLLVM registry ⟨i, deep 65⟩ = false := by
  rw [Replay.checkLLVM_eq_within, deep_limits.2.2.2, Bool.false_and]

example (i : Replay.RefusalBuildInputs) : Replay.checkRefusal ⟨i, deep 65⟩ = false := by
  rw [Replay.checkRefusal_eq_within, deep_limits.2.2.2, Bool.false_and]

example : Records.receiptFile.readBounded Records.within (deep 65) = none ∧
    Records.refusalFile.readBounded Records.within (deep 65) = none := by
  simp [Wire.Codec.readBounded, deep_limits.2.2.2]

/-! ## Length beyond the bound, for every input -/

/-- A file longer than the magic and 1 MiB is past the record limits. -/
private theorem within_long {file : List UInt8} (long : Codecs.magic.length + 2 ^ 20 < file.length) :
    Records.within file = false := by
  unfold Records.within
  exact Wire.Tree.within_of_long (by simp only [List.length_drop, Codecs.recordLimits]; omega)

-- Every receipt file longer than the magic and 1 MiB is refused by the LCB and LLVM terms, and every
-- refusal-certificate file by the refusal term, for every registry and input.
example (registry : ClaimRegistry) (i : Replay.Inputs)
    (long : Codecs.magic.length + 2 ^ 20 < i.receipt.length) : Replay.check registry i = false := by
  rw [Replay.check_eq_within, within_long long, Bool.false_and]

example (registry : ClaimRegistry) (i : Replay.LLVMInputs)
    (long : Codecs.magic.length + 2 ^ 20 < i.receipt.length) : Replay.checkLLVM registry i = false := by
  rw [Replay.checkLLVM_eq_within, within_long long, Bool.false_and]

example (i : Replay.RefusalInputs) (long : Codecs.magic.length + 2 ^ 20 < i.file.length) :
    Replay.checkRefusal i = false := by
  rw [Replay.checkRefusal_eq_within, within_long long, Bool.false_and]

end ConcreteChecks.Evidence.ReplayLimits
