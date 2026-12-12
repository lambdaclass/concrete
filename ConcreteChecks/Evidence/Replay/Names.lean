import ConcreteChecks.Evidence.Replay

/-!
# Kernel replay controls: name components in a record (R-0743 step 7d.4)

The canonical name codec's refusals (`ConcreteChecks.Evidence.Tree`), on the record path, from a
produced baseline: the receipt file of the checked build's publication (`receipt`, from
`Produce.lcbPublish`), which the checked term accepts with the published body
(`accepted`, from `Produce.lcbPublish_check`). Each mutation changes only the bytes of the last component of the
claim's statement (`Concrete.Premises.Slice0SourceToLCB`): the mutated file is the baseline file with
that component's bytes replaced, every other byte the same (`renamed_bytes`).

* A string component that is not valid UTF-8, and one tagged neither string nor number, do not read
  as a name component, so the claim's statement does not read as a name, so the file does not read
  as a receipt (`renamed_unread`: every other part of its tree is a produced value's), and the
  checked term refuses the file for every registry and input (`Replay.check_unread`).
* A valid component of the same length reads back: the file reads as exactly the produced receipt
  with its claim's statement the other name, with no field restored before the comparison.

The kernel evaluates only the claim's statement and the three components. It does not decode a
whole file: the produced receipt's tree is handled symbolically (`receiptWith`), since decoding
its file would force every SHA-256 the producer recorded (19.7 s and 5.4 GB for the decoding alone,
measured in round 9).
-/

namespace ConcreteChecks.Evidence.Replay

open Concrete Concrete.Evidence Concrete.Evidence.Wire Concrete.Certificate Concrete.ImageTheorem
open Concrete.Evidence.Wire.Canonical (toTree ofTree)

/-! ## A receipt's tree with its claim's statement replaced -/

/-- The tree of receipt `r` with its claim's statement written as the tree `name`: the receipt's
canonical tree (`Records`: executable, note, then the certificate, claim first; the claim's format,
key, then statement) with that one subtree replaced. -/
private def receiptWith (r : Receipt) (name : Tree) : Tree :=
  let c := r.certificate
  .node 0 [toTree r.executable, .node 0 [toTree r.note, .node 0 [
    .node 0 [.node 0 [toTree c.claim.format, .node 0 [toTree c.claim.key, .node 0 [name, toTree c.claim.evidenceVersion]]],
      toTree (c.identity, c.profile, c.loweringPath, c.bir, c.inputs, c.orderedLinkInputs, c.tools, c.evidenceGraph,
        c.policyMaxStackBytes)],
    toTree (r.certificateDigest, r.binding, r.evidenceGraph, r.facts, r.openPremises, r.executionTrust, r.replay)]]]

/-- With the statement's own tree, it is the receipt's tree. -/
private theorem receiptWith_self (r : Receipt) : receiptWith r (toTree r.certificate.claim.statement) = toTree r :=
  rfl

/-- With a name's tree, it is the tree of the receipt with that statement. -/
private theorem receiptWith_name (r : Receipt) (s : Lean.Name) :
    receiptWith r (toTree s) =
      toTree { r with certificate := { r.certificate with claim := { r.certificate.claim with statement := s } } } :=
  rfl

/-- Only the statement's bytes depend on the replaced subtree: the receipt's bytes are a fixed
prefix, the subtree's bytes and a fixed suffix. -/
private theorem receiptWith_encode (r : Receipt) :
    ∃ pre post : List UInt8, ∀ name, (receiptWith r name).encode = pre ++ name.encode ++ post := by
  let c := r.certificate
  let pair : List UInt8 := 2 :: (Codec.nat.encode 0 ++ Codec.nat.encode 2)
  refine ⟨pair ++ (toTree r.executable).encode ++ pair ++ (toTree r.note).encode ++ pair ++ pair ++ pair ++
      (toTree c.claim.format).encode ++ pair ++ (toTree c.claim.key).encode ++ pair,
    (toTree c.claim.evidenceVersion).encode ++
      (toTree (c.identity, c.profile, c.loweringPath, c.bir, c.inputs, c.orderedLinkInputs, c.tools,
        c.evidenceGraph, c.policyMaxStackBytes)).encode ++
      (toTree (r.certificateDigest, r.binding, r.evidenceGraph, r.facts, r.openPremises, r.executionTrust,
        r.replay)).encode, fun name => ?_⟩
  simp [receiptWith, pair, Tree.encode, Tree.encodeAll, c]

/-- The statement subtree of a receipt's tree (`receiptWith`). -/
private def statementOf : Tree → Tree
  | .node 0 [_, .node 0 [_, .node 0 [.node 0 [.node 0 [_, .node 0 [_, .node 0 [name, _]]], _], _]]] => name
  | t => t

/-- **Refusal at the statement.** A receipt file whose tree is a receipt's with a statement tree
that does not read as a name is no receipt's file. -/
private theorem renamed_unread {r : Receipt} {name : Tree} (unread : (ofTree name : Option Lean.Name) = none) :
    Records.receiptFile.read (Codecs.magic ++ (receiptWith r name).encode) = none := by
  refine Codec.read_eq_none_of fun a same => ?_
  have same : Codecs.magic ++ (receiptWith r name).encode = Codecs.magic ++ Canonical.encode a := same
  have trees : receiptWith r name = receiptWith a (toTree a.certificate.claim.statement) := by
    rw [receiptWith_self]
    exact Tree.codec.encode_injective ((Tree.encodeTR_eq _).trans
      (((List.append_cancel_left same).trans (Canonical.encode_eq a)).trans (Tree.encodeTR_eq _).symm))
  have named : name = toTree a.certificate.claim.statement := congrArg statementOf trees
  rw [named, Canonical.ofTree_toTree] at unread
  cases unread

/-- A receipt file whose tree is a receipt's with a name's tree for its statement reads as that
receipt with that statement. -/
private theorem renamed_read (r : Receipt) (s : Lean.Name) :
    Records.receiptFile.read (Codecs.magic ++ (receiptWith r (toTree s)).encode) =
      some { r with certificate := { r.certificate with claim := { r.certificate.claim with statement := s } } } := by
  rw [receiptWith_name, ← Canonical.encode_eq]
  exact Records.receiptFile.read_encode _

/-! ## The components -/

/-- The claim statement's last component, as the name codec writes it: a string component. -/
private def component : List UInt8 := Canonical.encode (Sum.inl "Slice0SourceToLCB" : String ⊕ Nat)

/-- A string component that is valid UTF-8, of the same length. -/
private def valid : List UInt8 := Canonical.encode (Sum.inl "Slice0SourceToLCX" : String ⊕ Nat)

/-- The component with the first two bytes of its string not valid UTF-8 (`C0 AF`, an overlong `/`),
of the same length. -/
private def invalid : List UInt8 :=
  Canonical.encode (Sum.inl (0xC0 :: 0xAF :: "ice0SourceToLCB".toUTF8.data.toList) : List UInt8 ⊕ Nat)

/-- The component with its tag byte set to `2`: the codec tags a string component `0` and a number
component `1`. -/
private def untagged : List UInt8 := component.set 1 2

/-- The bytes of the registered claim's statement. -/
private def statementBytes : List UInt8 := Canonical.encode claim.statement

/-- Where the last component starts in them. -/
private def at₀ : Nat := statementBytes.length - component.length

/-- The statement's bytes before its last component. -/
private def statementHead : List UInt8 := statementBytes.take at₀

/-- The statement's bytes with its last component replaced by `new`, read as a tree (any leaf bytes
are a tree). -/
private def statementWith (new : List UInt8) : Tree :=
  ((Tree.read (statementHead ++ new)).map (·.1)).getD (.nat 0)

set_option maxRecDepth 100000

/-- The statement's bytes end with the component; each replacement is one tree whose bytes are the
statement's with only the component replaced; the replaced components are as described: the tags
(`0` string, `1` number), a valid one that reads as the other name, and two that do not read as a name
component and leave a statement that does not read as a name. -/
private theorem components :
    statementBytes = statementHead ++ component ∧
    (statementWith valid).encode = statementHead ++ valid ∧
    (statementWith invalid).encode = statementHead ++ invalid ∧
    (statementWith untagged).encode = statementHead ++ untagged ∧
    component.take 2 = [2, 0] ∧ (Canonical.encode (Sum.inr 5 : String ⊕ Nat)).take 2 = [2, 1] ∧
    (statementWith valid).encode = Canonical.encode `Concrete.Premises.Slice0SourceToLCX ∧
    (Canonical.codec (String ⊕ Nat)).read invalid = none ∧ (Canonical.codec (String ⊕ Nat)).read untagged = none ∧
    (ofTree (statementWith invalid) : Option Lean.Name).isNone = true ∧
    (ofTree (statementWith untagged) : Option Lean.Name).isNone = true := by
  decide +kernel

/-! ## The controls -/

/-- The baseline file with its claim's statement written as `name`. -/
private def renamed (name : Tree) : List UInt8 := Codecs.magic ++ (receiptWith receipt name).encode

/-- **Only the name's bytes change.** The baseline file is a prefix, the component and a suffix;
each mutated file is the same prefix, the replacement and the same suffix. -/
theorem renamed_bytes : ∃ pre post : List UInt8,
    Records.receiptFile.encode receipt = pre ++ component ++ post ∧
    renamed (statementWith valid) = pre ++ valid ++ post ∧
    renamed (statementWith invalid) = pre ++ invalid ++ post ∧
    renamed (statementWith untagged) = pre ++ untagged ++ post := by
  obtain ⟨pre, post, encoded⟩ := receiptWith_encode receipt
  obtain ⟨whole, hvalid, hinvalid, huntagged, -⟩ := components
  have claimed : receipt.certificate.claim = claim := (Produce.lcbPublish_certificate publication_eq).1
  refine ⟨Codecs.magic ++ pre ++ statementHead, post, ?_, ?_, ?_, ?_⟩
  · have file : Records.receiptFile.encode receipt =
        Codecs.magic ++ (receiptWith receipt (toTree receipt.certificate.claim.statement)).encode := by
      rw [receiptWith_self, ← Canonical.encode_eq]
      rfl
    rw [file, encoded, claimed, ← Canonical.encode_eq,
      show Canonical.encode claim.statement = statementBytes from rfl, whole]
    simp only [List.append_assoc]
  all_goals
    simp only [renamed, encoded, hvalid, hinvalid, huntagged, List.append_assoc]

/-- A valid component of the same length reads back: the file reads as exactly the produced receipt
with its claim's statement the other name. -/
example : Records.receiptFile.read (renamed (statementWith valid)) =
    some { receipt with certificate := { receipt.certificate with
      claim := { receipt.certificate.claim with statement := `Concrete.Premises.Slice0SourceToLCX } } } := by
  obtain ⟨-, -, -, -, -, -, named, -⟩ := components
  have same : (statementWith valid).encode = (toTree `Concrete.Premises.Slice0SourceToLCX).encode :=
    named.trans (Canonical.encode_eq _)
  rw [renamed, Tree.codec.encode_injective (b := toTree `Concrete.Premises.Slice0SourceToLCX)
    ((Tree.encodeTR_eq _).trans (same.trans (Tree.encodeTR_eq _).symm))]
  exact renamed_read receipt _

/-- **Malformed UTF-8.** The file with the component's string not valid UTF-8 does not read: its
statement does not read as a name. The checked term accepts the baseline and refuses this file, for
every registry and input. -/
example : replay (build .checked .aarch64Macos bodyFile) receipt = true ∧
    Records.receiptFile.read (renamed (statementWith invalid)) = none ∧
    ∀ (registry : ClaimRegistry) (i : Replay.BuildInputs),
      Replay.check registry ⟨i, renamed (statementWith invalid)⟩ = false := by
  obtain ⟨-, -, -, -, -, -, -, -, -, unread, -⟩ := components
  have unread := renamed_unread (r := receipt) (Option.isNone_iff_eq_none.mp unread)
  exact ⟨accepted, unread, fun _ _ => Replay.check_unread unread⟩

/-- **Unknown tag.** The file with the component tagged neither string nor number does not read: its
statement does not read as a name. The checked term accepts the baseline and refuses this file, for
every registry and input. -/
example : replay (build .checked .aarch64Macos bodyFile) receipt = true ∧
    Records.receiptFile.read (renamed (statementWith untagged)) = none ∧
    ∀ (registry : ClaimRegistry) (i : Replay.BuildInputs),
      Replay.check registry ⟨i, renamed (statementWith untagged)⟩ = false := by
  obtain ⟨-, -, -, -, -, -, -, -, -, -, unread⟩ := components
  have unread := renamed_unread (r := receipt) (Option.isNone_iff_eq_none.mp unread)
  exact ⟨accepted, unread, fun _ _ => Replay.check_unread unread⟩

end ConcreteChecks.Evidence.Replay
