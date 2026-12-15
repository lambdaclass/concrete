import Concrete.Evidence.Tree

/-!
# The SSA-pass payload and its canonical encoding

The data of the Slice 1 SSA-pass evidence (`SSAPassPayload`), its fields (`toFields`, inverse to
`ofFields`) and its canonical encoding (obligation 1 of "Obligations for 7d.4",
`docs/compiler/STAGE_INTERFACES.md`). The type is here, apart from the Slice 1 bundle and its
proofs (`Concrete.Driver.Slice1Evidence`), so that the evidence schema (`Concrete.Evidence.Schema`)
can carry a payload without importing them.

**Encoding.** A payload over a digest type `G` with a canonical tree is written as its fields
(`toFields`, nested pairs `G × Nat × G × Nat` by the rule of `Concrete.Evidence.Tree`) and read back
through `ofFields`. `decode_encode` and `encode_of_decode` are the round trip both ways: reading the
encoding of a payload gives the payload back, and a payload read from bytes re-encodes to exactly
those bytes.
-/

namespace Concrete.Driver.Slice1

open Concrete.Evidence.Wire Concrete.Evidence.Wire.Canonical

/-- **The SSA-pass evidence payload**, over the carrier digest type `G`. `built` and `given` are
the digest of the carrier `buildSSA` hands off and the work beside it. `passed` and `left` are the
digest of the carrier the registered SSA passes hand on and the work they leave. -/
structure SSAPassPayload (G : Type) where
  built : G
  given : Nat
  passed : G
  left : Nat
  deriving DecidableEq

variable {G : Type}

/-- **The payload's fields** in declaration order. -/
def SSAPassPayload.toFields (p : SSAPassPayload G) : G × Nat × G × Nat :=
  (p.built, p.given, p.passed, p.left)

/-- The payload whose fields are `fields`. -/
def SSAPassPayload.ofFields (fields : G × Nat × G × Nat) : SSAPassPayload G :=
  ⟨fields.1, fields.2.1, fields.2.2.1, fields.2.2.2⟩

/-- Decoding a payload's fields gives the payload back. -/
theorem SSAPassPayload.ofFields_toFields (p : SSAPassPayload G) : ofFields p.toFields = p := rfl

/-- Every tuple is the fields of the payload decoded from it. -/
theorem SSAPassPayload.toFields_ofFields (fields : G × Nat × G × Nat) :
    (ofFields fields).toFields = fields := rfl

/-- A payload is determined by its fields. -/
theorem SSAPassPayload.toFields_injective {p q : SSAPassPayload G} (same : p.toFields = q.toFields) :
    p = q := by
  rw [← ofFields_toFields p, same, ofFields_toFields]

/-- **The canonical tree of a payload**: the tree of its fields, read back through `ofFields`. -/
instance [Canonical G] : Canonical (SSAPassPayload G) :=
  ofEquiv (β := G × Nat × G × Nat) SSAPassPayload.ofFields SSAPassPayload.toFields
    SSAPassPayload.ofFields_toFields

/-- The payload's bytes are the bytes of its fields. -/
theorem SSAPassPayload.encode_eq [Canonical G] (p : SSAPassPayload G) :
    Canonical.encode p = Canonical.encode p.toFields := by
  rw [Canonical.encode_eq, Canonical.encode_eq]; rfl

/-- **Round trip, encoding first.** Decoding the encoding of a payload gives that payload back. -/
theorem SSAPassPayload.decode_encode [Canonical G] (p : SSAPassPayload G) :
    (codec (SSAPassPayload G)).read (Canonical.encode p) = some p :=
  Canonical.read_encode p

/-- **Round trip, decoding first.** A payload decoded from `bytes` re-encodes to exactly `bytes`. -/
theorem SSAPassPayload.encode_of_decode [Canonical G] {bytes : List UInt8} {p : SSAPassPayload G}
    (decoded : (codec (SSAPassPayload G)).read bytes = some p) : Canonical.encode p = bytes :=
  (Canonical.read_eq_some_iff.mp decoded).symm

end Concrete.Driver.Slice1
