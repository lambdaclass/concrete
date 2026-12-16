import Concrete.Artifact.Sha256

/-!
# Digest preimage framing (A13)

A frame is ASCII decimal byte length (no leading zeroes, except zero), ASCII colon, then
exactly that many bytes. The digest preimage (`digestInput`) is the literal bytes
`Concrete/0-dev:`, the framed reserved domain `digest`, a framed role label, a framed canonical
decimal slot number and the framed exact payload bytes, proved injective in role, slot and
payload (`digestInput_injective`). A payload path or its displayed representation is never a
surrogate for the payload bytes.

This module is the preimage layer of the one evidence hash route: `Concrete.Evidence.Digest`
hashes each evidence domain in its own role (`DigestDomain.role`, injective), slot 0, and owns
the one digest type. The payload is a structured value's canonical tree (`Concrete.Evidence.Tree`:
carriers, records and their components) or, for the domains
that bind files (source, manifest, compiler, specification, LLVM modules, runtime input,
assemblies, objects, link inputs, tools, executables), the file's exact bytes. `digestInput_size_lt`
bounds the preimage of a payload below 2^60 bytes under SHA-256's message bound.
`digestHeader` is the preimage without its payload (`digestInput_eq_header`), so the
kernel-evaluable route `Evidence.Digest.shaList` hashes the header's bytes followed by a payload
given as a list. The provisional record envelope this module used to define (`RecordKind`,
`encode`) and its second digest type are removed: an evidence record file is the magic and the
record's tree (`Concrete.Evidence.Records.file`).
D4/E3 remains open pending a recorded unanimous verdict on the exact plan-v4 step.
A future local-variable codec must satisfy ISS-0060 for both encoding and decoding.
-/

namespace Concrete.Artifact

private def frameHeader (size : Nat) : ByteArray :=
  size.repr.toByteArray.push 0x3a

private def appendFrame (out bytes : ByteArray) : ByteArray :=
  out ++ frameHeader bytes.size ++ bytes

private def frame (bytes : ByteArray) : ByteArray :=
  frameHeader bytes.size ++ bytes

private def appendFrames (out : ByteArray) (fields : List ByteArray) : ByteArray :=
  fields.foldl appendFrame out

/-- Encode a sequence of fields, including a sequence nested inside another field. -/
def encodeFrames (fields : List ByteArray) : ByteArray :=
  appendFrames ByteArray.empty fields

private def encodeDomain (domain : String) (fields : List ByteArray) : ByteArray :=
  appendFrames "Concrete/0-dev:".toByteArray (domain.toByteArray :: fields)

/-- Domains for payloads referenced by pre-link evidence and the single-build receipt: one per
evidence digest domain (`Concrete.Evidence.DigestDomain.role`, a bijection onto these roles). -/
inductive PayloadRole where
  | source | compiler | spec | bir
  | llvmModule | lcbSource | lcbJob | assembly
  | runtime | siteTable | tool
  | executable | certificate
  /-- The exact bytes of a project's root `Concrete.toml`, recorded in a certificate's build
  identity (`Concrete.Driver.Project.ManifestIdentity`). -/
  | manifest
  /-- The exact bytes of a build's published `sha256sum` inventory (`<backend>.link.sha256`,
  `Concrete.Native.Trace.inventory`), which a detached image certificate binds. -/
  | inventory
  /-- The canonical encoding of an SSA carrier, named by a Slice 1 SSA-pass payload
  (`Concrete.Driver.Slice1.SSAPassPayload`). -/
  | ssa
  /-- Evidence payloads with no role above, one role per evidence digest domain
  (`Concrete.Evidence.DigestDomain.role`, injective): object files, link inputs, executable
  notes, refusal certificates, kernel evidence and receipts. -/
  | objectFile | linkInput | executableNote | refusalCertificate | evidence | receipt
  deriving DecidableEq, Repr

def PayloadRole.label : PayloadRole → String
  | .source => "source"
  | .compiler => "compiler"
  | .spec => "spec"
  | .bir => "bir"
  | .llvmModule => "llvm-module"
  | .lcbSource => "lcb-source"
  | .lcbJob => "lcb-job"
  | .assembly => "assembly"
  | .runtime => "runtime"
  | .siteTable => "site-table"
  | .tool => "tool"
  | .executable => "executable"
  | .certificate => "certificate"
  | .manifest => "manifest"
  | .inventory => "inventory"
  | .ssa => "ssa"
  | .objectFile => "object-file"
  | .linkInput => "link-input"
  | .executableNote => "executable-note"
  | .refusalCertificate => "refusal-certificate"
  | .evidence => "evidence"
  | .receipt => "receipt"

def PayloadRole.all : List PayloadRole :=
  [.source, .compiler, .spec, .bir, .llvmModule, .lcbSource, .lcbJob, .assembly,
   .runtime, .siteTable, .tool, .executable, .certificate, .manifest, .inventory, .ssa, .objectFile,
   .linkInput, .executableNote, .refusalCertificate, .evidence, .receipt]

theorem PayloadRole.mem_all (role : PayloadRole) : role ∈ all := by
  cases role <;> decide

/-- The byte sequence hashed for a payload in its schema-assigned role and slot. -/
def digestInput (role : PayloadRole) (slot : Nat) (payload : ByteArray) : ByteArray :=
  encodeDomain "digest" [role.label.toByteArray, slot.repr.toByteArray, payload]

/-- The preimage bytes before the payload: the literal prefix, the framed domain, role label and
slot, and the frame header of a payload of `size` bytes. -/
def digestHeader (role : PayloadRole) (slot size : Nat) : ByteArray :=
  appendFrames "Concrete/0-dev:".toByteArray
    ["digest".toByteArray, role.label.toByteArray, slot.repr.toByteArray] ++ frameHeader size

/-- The preimage is its header followed by the payload's exact bytes. -/
theorem digestInput_eq_header (role : PayloadRole) (slot : Nat) (payload : ByteArray) :
    digestInput role slot payload = digestHeader role slot payload.size ++ payload := by
  simp [digestInput, encodeDomain, appendFrames, appendFrame, digestHeader, ByteArray.append_assoc]

private theorem decimal_injective {a b : Nat} (h : a.repr.toByteArray = b.repr.toByteArray) :
    a = b := by
  have hs := congrArg String.toList (String.toByteArray_inj.mp h)
  rw [Nat.toList_repr, Nat.toList_repr] at hs
  simpa only [Nat.ofDigitChars_ten_toDigits] using
    congrArg (fun digits => Nat.ofDigitChars 10 digits 0) hs

private theorem decimal_no_colon (n : Nat) (b : UInt8)
    (hb : b ∈ n.repr.toByteArray.data.toList) : (b != 0x3a) = true := by
  rw [← String.utf8Encode_toList, Nat.toList_repr] at hb
  simp only [List.utf8Encode, List.toList_data_toByteArray] at hb
  obtain ⟨c, hc, hb⟩ := List.mem_flatMap.mp hb
  have hd := Char.isDigit_iff_toNat.mp (Nat.isDigit_of_mem_toDigits (by decide) (by decide) hc)
  have hlt : c.toNat < 128 := by
    change 48 ≤ c.toNat ∧ c.toNat ≤ 57 at hd
    omega
  have henc : String.utf8EncodeChar c = [c.toUInt8] := by
    have ha : c.val.toNat ≤ 127 := show c.toNat ≤ 127 by omega
    simp only [String.utf8EncodeChar, ha, ↓reduceIte]
    rfl
  rw [henc, List.mem_singleton] at hb
  subst b
  apply bne_iff_ne.mpr
  intro he
  have hn := congrArg UInt8.toNat he
  change c.toNat % 256 = 58 at hn
  change 48 ≤ c.toNat ∧ c.toNat ≤ 57 at hd
  omega

private theorem frame_prefix (bytes rest : ByteArray) :
    (frame bytes ++ rest).data.toList.takeWhile (· != 0x3a) = bytes.size.repr.toByteArray.data.toList := by
  change ((bytes.size.repr.toByteArray.push 0x3a ++ bytes ++ rest).data.toList).takeWhile
    (· != 0x3a) = _
  simp only [ByteArray.toList_data_append, ByteArray.data_push, Array.toList_push,
    List.append_assoc, List.singleton_append]
  rw [List.takeWhile_append_of_pos (fun b hb => decimal_no_colon _ b hb)]
  simp

private theorem frame_cancel {a b tailA tailB : ByteArray}
    (h : frame a ++ tailA = frame b ++ tailB) : a = b ∧ tailA = tailB := by
  have hp := congrArg (fun bytes : ByteArray => bytes.data.toList.takeWhile (· != 0x3a)) h
  rw [frame_prefix, frame_prefix] at hp
  have hs : a.size = b.size := decimal_injective (by
    simpa [ByteArray.ext_iff] using hp)
  simp only [frame, hs, ByteArray.append_assoc] at h
  exact (ByteArray.append_eq_append_iff_of_size_eq_left hs).mp
    ((ByteArray.append_right_inj _).mp h)

private theorem appendFrames_prefix (out : ByteArray) (fields : List ByteArray) :
    appendFrames out fields = out ++ encodeFrames fields := by
  induction fields generalizing out with
  | nil => simp [appendFrames, encodeFrames]
  | cons bytes fields ih =>
    change appendFrames (appendFrame out bytes) fields =
      out ++ appendFrames (appendFrame ByteArray.empty bytes) fields
    rw [ih (appendFrame out bytes), ih (appendFrame ByteArray.empty bytes)]
    simp [appendFrame, ByteArray.append_assoc]

private theorem encodeFrames_cons (bytes : ByteArray) (fields : List ByteArray) :
    encodeFrames (bytes :: fields) = frame bytes ++ encodeFrames fields := by
  change appendFrames (appendFrame ByteArray.empty bytes) fields = _
  rw [appendFrames_prefix]
  simp [appendFrame, frame]

/-- A framed sequence uniquely determines the number, boundaries and bytes of its fields. -/
theorem encodeFrames_injective {xs ys : List ByteArray}
    (h : encodeFrames xs = encodeFrames ys) : xs = ys := by
  have nonempty (a : ByteArray) (tail : List ByteArray) :
      encodeFrames (a :: tail) ≠ encodeFrames [] := by
    intro he
    have hs := congrArg ByteArray.size he
    simp [encodeFrames_cons, frame, frameHeader, show encodeFrames [] = ByteArray.empty from rfl] at hs
  induction xs generalizing ys with
  | nil =>
    cases ys with
    | nil => rfl
    | cons b bs => exact (nonempty b bs h.symm).elim
  | cons a as ih =>
    cases ys with
    | nil => exact (nonempty a as h).elim
    | cons b bs =>
      simp only [encodeFrames_cons] at h
      obtain ⟨rfl, ht⟩ := frame_cancel h
      rw [ih ht]

private theorem eq_of_mapped_eq {α : Type} {xs : List α} {f : α → String}
    (hd : (xs.map f).Nodup) {a b : α} (ha : a ∈ xs) (hb : b ∈ xs) (he : f a = f b) :
    a = b := by
  obtain ⟨i, hi, hia⟩ := List.mem_iff_getElem.mp ha
  obtain ⟨j, hj, hjb⟩ := List.mem_iff_getElem.mp hb
  have hij : i = j := (hd.getElem_inj (hi := by simpa) (hj := by simpa)).mp (by
    simpa [hia, hjb] using he)
  subst j
  exact hia.symm.trans hjb

private theorem domain_fields_eq {a b : String} {xs ys : List ByteArray}
    (h : encodeDomain a xs = encodeDomain b ys) : a = b ∧ xs = ys := by
  unfold encodeDomain at h
  rw [appendFrames_prefix, appendFrames_prefix, ByteArray.append_right_inj] at h
  have he := encodeFrames_injective h
  simpa [String.toByteArray_inj] using he

/-- Digest preimages uniquely determine their role, slot and payload bytes. -/
theorem digestInput_injective {a b : PayloadRole} {i j : Nat} {x y : ByteArray}
    (h : digestInput a i x = digestInput b j y) : a = b ∧ i = j ∧ x = y := by
  have hf := (domain_fields_eq h).2
  simp only [List.cons.injEq, and_true] at hf
  exact ⟨eq_of_mapped_eq (by decide) (PayloadRole.mem_all a) (PayloadRole.mem_all b)
    (String.toByteArray_inj.mp hf.1), decimal_injective hf.2.1, hf.2.2⟩


private theorem utf8Encode_size_le (l : List Char) : l.utf8Encode.size ≤ 4 * l.length := by
  induction l with
  | nil => simp
  | cons c l ih =>
    rw [List.utf8Encode_cons, ByteArray.size_append, List.utf8Encode_singleton,
      List.size_toByteArray, String.length_utf8EncodeChar, List.length_cons]
    have := Char.utf8Size_le_four c
    omega

/-- The decimal header of a frame is at most four bytes per digit. -/
private theorem decimal_size_le (n : Nat) : n.repr.toByteArray.size ≤ 4 * n.repr.length := by
  rw [← String.utf8Encode_toList, String.length]
  exact utf8Encode_size_le _

private theorem appendFrames_size (out : ByteArray) (fields : List ByteArray) :
    (appendFrames out fields).size =
      out.size + (fields.map fun f => f.size.repr.toByteArray.size + 1 + f.size).sum := by
  induction fields generalizing out with
  | nil => simp [appendFrames]
  | cons f fields ih =>
    simp only [appendFrames, List.foldl_cons] at ih ⊢
    rw [ih]
    simp [appendFrame, frameHeader, ByteArray.size_append, ByteArray.size_push]
    omega

private theorem label_size_le (role : PayloadRole) : role.label.toByteArray.size ≤ 19 := by
  cases role <;> decide

/-- A digest preimage in slot 0 of a payload below `2^60` bytes is below `2^61` bytes, so SHA-256
accepts it (`Sha256.hash_isSome_iff`). -/
theorem digestInput_size_lt {payload : ByteArray} (role : PayloadRole) (small : payload.size < 2^60) :
    (digestInput role 0 payload).size < 2^61 := by
  have digits : payload.size.repr.length ≤ 19 :=
    (Nat.length_repr_le_iff (by decide)).mpr (by omega)
  have header := decimal_size_le payload.size
  have labelDigits : role.label.toByteArray.size.repr.length ≤ 19 :=
    (Nat.length_repr_le_iff (by decide)).mpr (by have := label_size_le role; omega)
  have labelHeader := decimal_size_le role.label.toByteArray.size
  have label := label_size_le role
  unfold digestInput encodeDomain
  rw [appendFrames_size]
  simp only [List.map_cons, List.map_nil, List.sum_cons, List.sum_nil]
  have fixed : ("Concrete/0-dev:".toByteArray.size + ("digest".toByteArray.size.repr.toByteArray.size + 1 +
      "digest".toByteArray.size)) + ((0 : Nat).repr.toByteArray.size.repr.toByteArray.size + 1 +
      (0 : Nat).repr.toByteArray.size) ≤ 64 := by decide
  omega

end Concrete.Artifact
