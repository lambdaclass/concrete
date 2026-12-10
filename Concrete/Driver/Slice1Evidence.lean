import Concrete.Driver.Slice1

/-!
# The SSA-pass evidence payload of a Slice 1 run

The receipt's SSA-pass node names its evidence by a digest. The evidence is the data
`SSAPassPayload`: the digest of the carrier `buildSSA` hands off, the work beside it, the digest
of the carrier the registered SSA passes hand on and the work they leave. It carries no proof
term. A proof term in `Prop` has no bytes to hash, and propositions that hold are equal, so a
digest stated over one would bind nothing. The replay instead reruns the registered SSA passes
from the run's own `buildSSA` output and compares the payload with what they hand on
(`SSAPassPayload.replay`). `SSAPassExact` then comes from the run, not from the evidence
(`DigestReplays.sound`).

**Codec.** `SSAPassPayload.encode` writes the payload as the first digest's 32 bytes, the given
work in canonical unsigned LEB128, the second digest's 32 bytes and the work left in LEB128.
`SSAPassPayload.read` accepts a byte string exactly when it is a payload's encoding
(`SSAPassPayload.read_eq_some_iff`). It refuses a digest shorter than 32 bytes, an overlong or
truncated LEB128 number, and trailing bytes. It sets no size limit; a receipt is read within its
own limit. The layout is that of the `Wire.Codec` composite
`((fixed 32).pair nat).pair ((fixed 32).pair nat)` of `Concrete.Evidence.Wire` on
`wip/slice0-step7d4`, and the LEB128 definitions below (`natBytes`, `natDecode`) are copied from
it, because that branch is not merged here. That the two codecs agree is not proved here. Proving
it and deleting this copy is item 3 of obligation 3(d) of `Concrete.SSA.ZSTErasure`.

**Digests.** Two functions stay parameters, because their implementations belong to 7d.4.
`ssaDigest` is the digest of an SSA carrier, partial so that it can fail closed. `hash` is the
evidence hash of a byte string. The node's digest `d` replays at a run when some bytes hash to
`d`, decode to a payload, and that payload replays at the run (`DigestReplays`). The hash
assumption is explicit and appears only where it is used: `Binding hash`, under which equal
digests come from equal bytes, is the premise of `DigestReplays.payload_eq`.
-/

namespace Concrete.Driver.Slice1

open Concrete.Interfaces ConcreteSpec.StageInterface

/-- A digest as data: exactly 32 bytes. -/
abbrev DigestBytes := {bytes : List UInt8 // bytes.length = 32}

/-- **The SSA-pass evidence payload.** `built` and `given` are the digest of the carrier
`buildSSA` hands off and the work beside it. `passed` and `left` are the digest of the carrier the
registered SSA passes hand on and the work they leave. -/
structure SSAPassPayload where
  built : DigestBytes
  given : Nat
  passed : DigestBytes
  left : Nat
  deriving DecidableEq

/-! ## Codec -/

/-- The LEB128 bytes of `n`, with `fuel` bounding the recursion (`natBytes` supplies `n`). -/
private def natBytesAux : Nat → Nat → List UInt8
  | 0, n => [n.toUInt8]
  | fuel + 1, n =>
    if n < 128 then [n.toUInt8] else (n % 128 + 128).toUInt8 :: natBytesAux fuel (n / 128)

/-- The canonical unsigned LEB128 encoding of `n`. -/
private def natBytes (n : Nat) : List UInt8 := natBytesAux n n

private theorem natBytesAux_fuel {n fuel : Nat} (h : n ≤ fuel) :
    natBytesAux fuel n = natBytes n := by
  induction n using Nat.strongRecOn generalizing fuel with
  | _ n ih =>
    unfold natBytes
    cases fuel with
    | zero =>
      obtain rfl : n = 0 := Nat.le_zero.mp h
      rfl
    | succ fuel =>
      cases n with
      | zero => rfl
      | succ m =>
        simp only [natBytesAux]
        split
        · rfl
        · have lt : (m + 1) / 128 < m + 1 := Nat.div_lt_self (by omega) (by decide)
          rw [ih _ lt (by omega), ih _ lt (by omega)]

private theorem natBytes_eq (n : Nat) :
    natBytes n = if n < 128 then [n.toUInt8] else (n % 128 + 128).toUInt8 :: natBytes (n / 128) := by
  cases n with
  | zero => rfl
  | succ m =>
    conv => lhs; unfold natBytes
    simp only [natBytesAux]
    split
    · rfl
    · rw [natBytesAux_fuel (by omega)]

/-- Decode canonical LEB128: a continuation byte must be followed by a nonzero remainder. -/
private def natDecode : List UInt8 → Option (Nat × List UInt8)
  | [] => none
  | b :: rest =>
    if b.toNat < 128 then some (b.toNat, rest)
    else match natDecode rest with
      | some (m, rest') => if m = 0 then none else some (b.toNat - 128 + 128 * m, rest')
      | none => none

private theorem toUInt8_toNat_of_lt {n : Nat} (h : n < 256) : n.toUInt8.toNat = n := by
  simp [Nat.toUInt8, Nat.mod_eq_of_lt h]

private theorem uint8_eq_of_toNat {a : UInt8} {n : Nat} (h : n = a.toNat) : n.toUInt8 = a := by
  apply UInt8.toNat_inj.mp
  rw [toUInt8_toNat_of_lt (h ▸ a.toNat_lt), h]

private theorem natDecode_complete (n : Nat) (rest : List UInt8) :
    natDecode (natBytes n ++ rest) = some (n, rest) := by
  induction n using Nat.strongRecOn with
  | _ n ih =>
    rw [natBytes_eq]
    split
    · rename_i small
      simp [natDecode, toUInt8_toNat_of_lt (by omega : n < 256), small]
    · rename_i big
      have hb : (n % 128 + 128).toUInt8.toNat = n % 128 + 128 :=
        toUInt8_toNat_of_lt (by omega)
      have lt : n / 128 < n := Nat.div_lt_self (by omega) (by decide)
      simp only [List.cons_append, natDecode, hb, ih _ lt]
      have : ¬ (n % 128 + 128 < 128) := by omega
      have nz : n / 128 ≠ 0 := by omega
      simp only [this, ↓reduceIte, nz, Option.some.injEq, Prod.mk.injEq, and_true]
      omega

private theorem natDecode_sound {bytes rest : List UInt8} {n : Nat}
    (h : natDecode bytes = some (n, rest)) : bytes = natBytes n ++ rest := by
  induction bytes generalizing n with
  | nil => cases h
  | cons b tail ih =>
    simp only [natDecode] at h
    split at h
    · rename_i small
      cases h
      rw [natBytes_eq]
      simp only [small, ↓reduceIte, uint8_eq_of_toNat rfl, List.singleton_append]
    · rename_i big
      split at h
      · rename_i m rest' decoded
        split at h
        · cases h
        · rename_i nz
          cases h
          have hb := b.toNat_lt
          rw [ih decoded, natBytes_eq (b.toNat - 128 + 128 * m)]
          have notSmall : ¬ (b.toNat - 128 + 128 * m < 128) := by
            have : 1 ≤ m := Nat.pos_of_ne_zero nz
            omega
          simp only [notSmall, ↓reduceIte]
          have hmod : (b.toNat - 128 + 128 * m) % 128 + 128 = b.toNat := by omega
          have hdiv : (b.toNat - 128 + 128 * m) / 128 = m := by omega
          rw [hmod, hdiv, uint8_eq_of_toNat rfl]
          rfl
      · cases h

/-- Exactly 32 bytes, with no length prefix. -/
private def digestDecode (bytes : List UInt8) : Option (DigestBytes × List UInt8) :=
  if h : (bytes.take 32).length = 32 then some (⟨bytes.take 32, h⟩, bytes.drop 32) else none

private theorem digestDecode_complete (digest : DigestBytes) (rest : List UInt8) :
    digestDecode (digest.val ++ rest) = some (digest, rest) := by
  obtain ⟨bytes, len⟩ := digest
  have take : (bytes ++ rest).take 32 = bytes := by
    rw [List.take_append_of_le_length (by omega), List.take_of_length_le (by omega)]
  have drop : (bytes ++ rest).drop 32 = rest := by
    rw [List.drop_append_of_le_length (by omega), List.drop_of_length_le (by omega),
      List.nil_append]
  unfold digestDecode
  split
  · simp only [Option.some.injEq, Prod.mk.injEq, drop, and_true]
    exact Subtype.ext take
  · rename_i short
    exact absurd (by rw [take]; exact len) short

private theorem digestDecode_sound {bytes rest : List UInt8} {digest : DigestBytes}
    (h : digestDecode bytes = some (digest, rest)) : bytes = digest.val ++ rest := by
  unfold digestDecode at h
  split at h
  · cases h
    exact (List.take_append_drop 32 bytes).symm
  · cases h

/-- **The payload's encoding**: `built`, `given`, `passed`, `left`, in order. -/
def SSAPassPayload.encode (p : SSAPassPayload) : List UInt8 :=
  p.built.val ++ natBytes p.given ++ (p.passed.val ++ natBytes p.left)

/-- Decode a payload's encoding from the front of `bytes`, returning what follows it. -/
private def SSAPassPayload.decode (bytes : List UInt8) : Option (SSAPassPayload × List UInt8) :=
  match digestDecode bytes with
  | none => none
  | some (built, r₁) =>
    match natDecode r₁ with
    | none => none
    | some (given, r₂) =>
      match digestDecode r₂ with
      | none => none
      | some (passed, r₃) =>
        match natDecode r₃ with
        | none => none
        | some (left, r₄) => some (⟨built, given, passed, left⟩, r₄)

private theorem SSAPassPayload.decode_encode (p : SSAPassPayload) (rest : List UInt8) :
    SSAPassPayload.decode (p.encode ++ rest) = some (p, rest) := by
  unfold SSAPassPayload.decode SSAPassPayload.encode
  simp only [List.append_assoc, digestDecode_complete, natDecode_complete]

private theorem SSAPassPayload.decode_sound {bytes rest : List UInt8} {p : SSAPassPayload}
    (h : SSAPassPayload.decode bytes = some (p, rest)) : bytes = p.encode ++ rest := by
  unfold SSAPassPayload.decode at h
  split at h
  · cases h
  · rename_i built r₁ d₁
    split at h
    · cases h
    · rename_i given r₂ d₂
      split at h
      · cases h
      · rename_i passed r₃ d₃
        split at h
        · cases h
        · rename_i left r₄ d₄
          cases h
          rw [digestDecode_sound d₁, natDecode_sound d₂, digestDecode_sound d₃, natDecode_sound d₄]
          simp only [SSAPassPayload.encode, List.append_assoc]

/-- Decode a whole byte string as a payload, refusing trailing bytes. -/
def SSAPassPayload.read (bytes : List UInt8) : Option SSAPassPayload :=
  match SSAPassPayload.decode bytes with
  | some (p, []) => some p
  | _ => none

/-- **Canonicity.** A byte string reads as `p` exactly when it is `p`'s encoding. -/
theorem SSAPassPayload.read_eq_some_iff {bytes : List UInt8} {p : SSAPassPayload} :
    SSAPassPayload.read bytes = some p ↔ bytes = p.encode := by
  constructor
  · intro h
    unfold SSAPassPayload.read at h
    split at h
    · cases h
      rename_i decoded
      simpa using SSAPassPayload.decode_sound decoded
    · cases h
  · rintro rfl
    unfold SSAPassPayload.read
    rw [show p.encode = p.encode ++ [] from (List.append_nil _).symm,
      SSAPassPayload.decode_encode]

/-! ## Replay -/

variable {profile : Profile}

/-- **What a payload says of a run's SSA endpoints**: the carrier digests and the work, field by
field. -/
def SSAPassPayload.Names
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option DigestBytes)
    (p : SSAPassPayload) (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Prop :=
  ssaDigest built.1 = some p.built ∧ p.given = built.2 ∧ ssaDigest passed.1 = some p.passed ∧
    p.left = passed.2

instance (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option DigestBytes)
    (p : SSAPassPayload) (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Decidable (p.Names ssaDigest built passed) :=
  inferInstanceAs (Decidable (_ ∧ _))

/-- **Replay of a payload at a run.** Rerun the registered SSA passes from `built`, the run's
`buildSSA` output with the work beside it, and check that the payload names `built` and what the
passes hand on. -/
def SSAPassPayload.replay
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option DigestBytes)
    (p : SSAPassPayload) (built : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Bool :=
  match (registry (passes profile)).ssaPasses.run built with
  | .ok passed => decide (p.Names ssaDigest built passed)
  | .error _ => false

/-- The payload the producer issues for a run's endpoints, or `none` when a carrier has no
digest. -/
def ssaPassPayload (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option DigestBytes)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Option SSAPassPayload :=
  match ssaDigest built.1, ssaDigest passed.1 with
  | some b, some q => some ⟨b, built.2, q, passed.2⟩
  | _, _ => none

/-- The payload the producer issues for a run replays at that run. -/
theorem ssaPassPayload_replays
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option DigestBytes}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat} {p : SSAPassPayload}
    (ran : (registry (passes profile)).ssaPasses.run built = .ok passed)
    (issued : ssaPassPayload ssaDigest built passed = some p) :
    p.replay ssaDigest built = true := by
  unfold ssaPassPayload at issued
  split at issued
  · rename_i b q hb hq
    cases issued
    unfold SSAPassPayload.replay
    rw [ran]
    exact decide_eq_true ⟨hb, rfl, hq, rfl⟩
  · cases issued

/-- **The node digest replays at a run.** Some bytes hash to `d` under the evidence hash `hash`,
decode to a payload, and that payload replays at the run whose `buildSSA` handed off `built`. -/
def DigestReplays {D : Type} (hash : List UInt8 → Option D)
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option DigestBytes) (d : D)
    (built : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Prop :=
  ∃ bytes p, hash bytes = some d ∧ SSAPassPayload.read bytes = some p ∧
    p.replay ssaDigest built = true

/-- **Replay soundness.** When a node digest `d` replays at the run whose `buildSSA` handed off
`built`, some payload `p` has encoding hashing to `d` and names the run's endpoints. These are
`built` and what the registered SSA passes hand on from it, and they are related by
`SSAPassExact`. -/
theorem DigestReplays.sound {D : Type} {hash : List UInt8 → Option D}
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option DigestBytes} {d : D}
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {built : SSA (sliceLoweringLanguage sliceOne) profile × Nat}
    (ssaBuilt : (registry (passes profile)).buildSSA.run memory = .ok built)
    (accepted : DigestReplays hash ssaDigest d built) :
    ∃ (p : SSAPassPayload) (passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat),
      hash p.encode = some d ∧
      (registry (passes profile)).ssaPasses.run built = .ok passed ∧
      SSAPassExact profile built passed ∧ p.Names ssaDigest built passed := by
  obtain ⟨bytes, p, hashed, decoded, replayed⟩ := accepted
  obtain rfl := SSAPassPayload.read_eq_some_iff.mp decoded
  unfold SSAPassPayload.replay at replayed
  split at replayed
  · rename_i passed ran
    exact ⟨p, passed, hashed, ran, ssaPasses_exact profile ssaBuilt ran,
      of_decide_eq_true replayed⟩
  · cases replayed

/-- The evidence hash binds: two byte strings with the same digest are equal. This is the
content of the catalog premise `P_digest_binding` for the evidence domain. -/
def Binding {D : Type} (hash : List UInt8 → Option D) : Prop :=
  ∀ a b d, hash a = some d → hash b = some d → a = b

/-- **A node digest names one payload.** Under `Binding hash`, the payloads that a node digest
replays at two runs are equal. -/
theorem DigestReplays.payload_eq {D : Type} {hash : List UInt8 → Option D} (binding : Binding hash)
    {d : D} {p p' : SSAPassPayload} (hashed : hash p.encode = some d)
    (hashed' : hash p'.encode = some d) : p = p' := by
  have same : p.encode = p'.encode := binding _ _ _ hashed hashed'
  have read : SSAPassPayload.read p'.encode = some p := SSAPassPayload.read_eq_some_iff.mpr same.symm
  have read' : SSAPassPayload.read p'.encode = some p' := SSAPassPayload.read_eq_some_iff.mpr rfl
  exact Option.some.inj (read.symm.trans read')

end Concrete.Driver.Slice1
