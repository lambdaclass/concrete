/-!
# Canonical evidence wire format (R-0743 step 7d.4)

Every value that distributed evidence records or hashes (a receipt and its records, and the BIR,
LCB source-function, LCB job, trap-table, LCB input and LLVM module carriers whose digests a
certificate records, ISS-0160) is written in one binary format. A `Codec α` pairs an encoder with a prefix decoder and carries
one proof obligation, `Codec.exact`:

  `decode bytes = some (a, rest) ↔ bytes = encode a ++ rest`.

Read left to right, a decoder accepts only the canonical encoding of the value it returns,
followed by the unread rest: no overlong number, no other tag, no invalid UTF-8, no slack.
Read right to left, it is the round trip. From it follow, for every codec (`Codec.read` decodes
a whole byte string):

* round trip: `read (encode a) = some a` (`Codec.read_encode`);
* injectivity: `encode a = encode b → a = b` (`Codec.encode_injective`);
* canonicity: `read bytes = some a ↔ bytes = encode a` (`Codec.read_eq_some_iff`): a byte string
  that is not exactly some value's encoding is refused;
* prefix freedom: `encode a ++ r = encode b ++ r' → a = b ∧ r = r'` (`Codec.encode_append_inj`).

Every encoding is nonempty (`Codec.nonempty`), so a decoder consumes at least one byte per value
and a list decoder runs at most once per input byte whatever count it reads.

## The format

* A natural number is unsigned LEB128: seven bits per byte, least significant first, the high bit
  set on every byte but the last, and the last byte nonzero unless it is the only one. The
  decoder refuses an overlong form, so each number has one encoding.
* A byte string is its length, then its bytes. A string is its UTF-8 bytes as a byte string; the
  decoder refuses invalid UTF-8.
* A pair is its components in order. A sum, an option and a Boolean carry one tag byte, `0` or
  `1`; any other tag is refused. A list is its length, then its elements in order. A value of a
  finite enumeration is its index in the enumeration's fixed list, as a natural number.
* A structure or inductive type is written through a bijection with a composite of the above
  (`Codec.map`), or a partial bijection where only some composites denote a value
  (`Codec.ofPartial`): a slice index below the number of slices, a bit vector below its bound.
* A digest is its fixed number of bytes with no length prefix (`Codec.fixed`).
* A structured carrier (BIR, LCB function and job, trap table, LCB input, LLVM module) is a
  canonical tree (`Concrete.Evidence.Tree`): one self-delimiting form for recursive and indexed
  families, whose codec is a `Codec` like every other.

Decoders are structural recursions over the byte list or over a count, with no `partial`
definition, so the kernel evaluates them: `concrete verify`'s kernel replay decodes a receipt
inside the kernel (`Concrete.Evidence.Codecs`, "Kernel replay"). Text is validated structurally
(`utf8Valid`; `utf8Decode` is proved equal to `String.fromUTF8?`, whose own validator is
well-founded recursion), in linear time, and the decoded text is the validated bytes themselves.
Byte strings and fixed-width fields are split with `List.take` and `List.drop` (`takeExact`), so
only their own bytes are inspected. Compiled code runs `take` and `drop` as loops (their
tail-recursive `csimp` implementations); the kernel unfolds their structural definitions, whose
nesting is the field's length.

This module has no notion of schema version: a record stores its format once, in its claim
(`Concrete.Evidence.Codecs.claimCodec`), and a new field is a new version, never an optional or
skippable one, since a canonical decoder must refuse content it does not know.
-/

namespace Concrete.Evidence.Wire

/-- A canonical codec: an encoder and a prefix decoder that accepts exactly the encodings. -/
structure Codec (α : Type) where
  encode : α → List UInt8
  decode : List UInt8 → Option (α × List UInt8)
  /-- The decoder returns `a` and leaves `rest` exactly when the input is `a`'s encoding
  followed by `rest`. -/
  exact : ∀ bytes a rest, decode bytes = some (a, rest) ↔ bytes = encode a ++ rest
  /-- Every encoding has at least one byte. -/
  nonempty : ∀ a, encode a ≠ []

namespace Codec

variable {α β : Type}

theorem decode_encode (c : Codec α) (a : α) (rest : List UInt8) :
    c.decode (c.encode a ++ rest) = some (a, rest) :=
  (c.exact _ _ _).2 rfl

/-- **Prefix freedom.** An encoding followed by anything determines the value and the rest. -/
theorem encode_append_inj (c : Codec α) {a b : α} {r r' : List UInt8}
    (h : c.encode a ++ r = c.encode b ++ r') : a = b ∧ r = r' := by
  have ha := c.decode_encode a r
  rw [h, c.decode_encode] at ha
  cases ha
  exact ⟨rfl, rfl⟩

/-- **Injectivity.** Distinct values have distinct encodings. -/
theorem encode_injective (c : Codec α) {a b : α} (h : c.encode a = c.encode b) : a = b :=
  (c.encode_append_inj (r := []) (r' := []) (by rw [h])).1

/-- The decoder refuses the empty input. -/
theorem decode_nil (c : Codec α) : c.decode [] = none := by
  cases h : c.decode [] with
  | none => rfl
  | some p =>
    obtain ⟨a, rest⟩ := p
    have e := (c.exact _ _ _).1 h
    exact absurd (List.append_eq_nil_iff.mp e.symm).1 (c.nonempty a)

/-- Decode a whole byte string: the decoded value, when nothing is left over. -/
def read (c : Codec α) (bytes : List UInt8) : Option α :=
  match c.decode bytes with
  | some (a, []) => some a
  | _ => none

/-- **Canonicity.** A whole byte string decodes to `a` exactly when it is `a`'s encoding. -/
theorem read_eq_some_iff (c : Codec α) {bytes : List UInt8} {a : α} :
    c.read bytes = some a ↔ bytes = c.encode a := by
  constructor
  · intro h
    unfold read at h
    split at h
    · cases h
      rename_i decoded
      simpa using (c.exact _ _ _).1 decoded
    · cases h
  · rintro rfl
    unfold read
    rw [show c.encode a = c.encode a ++ [] from (List.append_nil _).symm, c.decode_encode]

/-- **Round trip.** -/
theorem read_encode (c : Codec α) (a : α) : c.read (c.encode a) = some a :=
  c.read_eq_some_iff.2 rfl

/-- A byte string that is no value's encoding is refused. -/
theorem read_eq_none_of {c : Codec α} {bytes : List UInt8} (h : ∀ a, bytes ≠ c.encode a) :
    c.read bytes = none := by
  cases r : c.read bytes with
  | none => rfl
  | some a => exact absurd (c.read_eq_some_iff.1 r) (h a)

/-! ## Explicit size limit

An untrusted record is decoded only below an explicit byte limit (`readWithin`). Every value's
encoding is nonempty, so the limit bounds everything a decoder reads: no list count, byte-string
length or string length exceeds it, every number it reads has at most that many LEB128 bytes, so
is below `128 ^ limit` (`natBytes_length_lt`), and every decoder's recursion depth is at most the
limit. A schema states its own limit (`Concrete.Evidence.Codecs.receiptLimit`). -/

/-- Decode a whole byte string of at most `limit` bytes. -/
def readWithin (c : Codec α) (limit : Nat) (bytes : List UInt8) : Option α :=
  if bytes.length ≤ limit then c.read bytes else none

/-- **Bounded canonicity.** -/
theorem readWithin_eq_some_iff (c : Codec α) {limit : Nat} {bytes : List UInt8} {a : α} :
    c.readWithin limit bytes = some a ↔ bytes = c.encode a ∧ (c.encode a).length ≤ limit := by
  unfold readWithin
  split
  · rename_i within
    rw [c.read_eq_some_iff]
    exact ⟨fun h => ⟨h, h ▸ within⟩, fun h => h.1⟩
  · rename_i over
    simp only [reduceCtorEq, false_iff, not_and]
    rintro rfl
    exact over

/-- A byte string over the limit is refused, whatever it encodes. -/
theorem readWithin_over (c : Codec α) {limit : Nat} {bytes : List UInt8} (over : limit < bytes.length) :
    c.readWithin limit bytes = none := by
  unfold readWithin
  rw [ite_eq_right_iff.2 (fun h => absurd h (by omega))]

/-! ## Combinators -/

/-- A codec through a partial bijection: `into` reads a value back from its representation,
`outOf` writes it, and only representations `into` accepts denote values. -/
def ofPartial (c : Codec α) (into : α → Option β) (outOf : β → α)
    (into_outOf : ∀ b, into (outOf b) = some b)
    (outOf_into : ∀ a b, into a = some b → outOf b = a) : Codec β where
  encode b := c.encode (outOf b)
  decode bytes := match c.decode bytes with
    | some (a, rest) => (into a).map fun b => (b, rest)
    | none => none
  exact bytes b rest := by
    constructor
    · intro h
      split at h
      · rename_i a rest' decoded
        cases hi : into a with
        | none => rw [hi] at h; cases h
        | some b' =>
          rw [hi] at h
          cases h
          rw [(c.exact _ _ _).1 decoded, outOf_into _ _ hi]
      · cases h
    · rintro rfl
      simp only [c.decode_encode, into_outOf, Option.map_some]
  nonempty b := c.nonempty _

/-- A codec through a bijection. -/
def map (c : Codec α) (into : α → β) (outOf : β → α) (into_outOf : ∀ b, into (outOf b) = b)
    (outOf_into : ∀ a, outOf (into a) = a) : Codec β :=
  c.ofPartial (fun a => some (into a)) outOf (fun b => by rw [into_outOf])
    (fun a b h => by cases h; exact outOf_into a)

/-- One byte. -/
def byte : Codec UInt8 where
  encode b := [b]
  decode
    | b :: rest => some (b, rest)
    | [] => none
  exact bytes b rest := by
    cases bytes with
    | nil => simp
    | cons x xs => simp [eq_comm]
  nonempty _ := List.cons_ne_nil _ _

/-! ### Natural numbers: canonical unsigned LEB128 -/

/-- The LEB128 bytes of `n`, with `fuel` bounding the recursion (`natBytes` supplies `n`). -/
def natBytesAux : Nat → Nat → List UInt8
  | 0, n => [n.toUInt8]
  | fuel + 1, n =>
    if n < 128 then [n.toUInt8] else (n % 128 + 128).toUInt8 :: natBytesAux fuel (n / 128)

/-- The canonical LEB128 encoding of `n`. -/
def natBytes (n : Nat) : List UInt8 := natBytesAux n n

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
        · rename_i big
          have lt : (m + 1) / 128 < m + 1 := Nat.div_lt_self (by omega) (by decide)
          rw [ih _ lt (by omega), ih _ lt (by omega)]

/-- The unfolding of `natBytes`. -/
theorem natBytes_eq (n : Nat) :
    natBytes n = if n < 128 then [n.toUInt8] else (n % 128 + 128).toUInt8 :: natBytes (n / 128) := by
  cases n with
  | zero => rfl
  | succ m =>
    conv => lhs; unfold natBytes
    simp only [natBytesAux]
    split
    · rfl
    · rw [natBytesAux_fuel (by omega)]

/-- A number whose encoding has `k` bytes is below `128 ^ k`: a byte limit is an integer limit. -/
theorem natBytes_length_lt (n : Nat) : n < 128 ^ (natBytes n).length := by
  induction n using Nat.strongRecOn with
  | _ n ih =>
    rw [natBytes_eq]
    split
    · simp only [List.length_singleton, Nat.pow_one]; omega
    · rename_i big
      have lt := ih (n / 128) (Nat.div_lt_self (by omega) (by decide))
      simp only [List.length_cons, Nat.pow_succ]
      omega

/-- Decode canonical LEB128: a continuation byte must be followed by a nonzero remainder. -/
def natDecode : List UInt8 → Option (Nat × List UInt8)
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

/-- Natural numbers in canonical unsigned LEB128. -/
def nat : Codec Nat where
  encode := natBytes
  decode := natDecode
  exact bytes n rest := ⟨natDecode_sound, fun h => h ▸ natDecode_complete n rest⟩
  nonempty n := by
    rw [natBytes_eq]
    split <;> exact List.cons_ne_nil _ _

/-! ### Products, sums and options -/

/-- Two values in order. -/
def pair (ca : Codec α) (cb : Codec β) : Codec (α × β) where
  encode p := ca.encode p.1 ++ cb.encode p.2
  decode bytes := match ca.decode bytes with
    | some (a, rest) => match cb.decode rest with
      | some (b, rest') => some ((a, b), rest')
      | none => none
    | none => none
  exact bytes p rest := by
    constructor
    · intro h
      split at h
      · rename_i a r da
        split at h
        · rename_i b r' db
          cases h
          rw [(ca.exact _ _ _).1 da, (cb.exact _ _ _).1 db, List.append_assoc]
        · cases h
      · cases h
    · rintro rfl
      simp only [List.append_assoc, ca.decode_encode, cb.decode_encode]
  nonempty p h := ca.nonempty p.1 (List.append_eq_nil_iff.mp h).1

/-- A tag byte, `0` for the left and `1` for the right, then the value. -/
def sum (ca : Codec α) (cb : Codec β) : Codec (α ⊕ β) where
  encode
    | .inl a => 0 :: ca.encode a
    | .inr b => 1 :: cb.encode b
  decode
    | 0 :: rest => (ca.decode rest).map fun (a, r) => (.inl a, r)
    | 1 :: rest => (cb.decode rest).map fun (b, r) => (.inr b, r)
    | _ => none
  exact bytes s rest := by
    constructor
    · intro h
      split at h
      · rename_i tail
        cases d : ca.decode tail with
        | none => rw [d] at h; cases h
        | some p =>
          rw [d] at h
          cases h
          simp [(ca.exact _ _ _).1 d]
      · rename_i tail
        cases d : cb.decode tail with
        | none => rw [d] at h; cases h
        | some p =>
          rw [d] at h
          cases h
          simp [(cb.exact _ _ _).1 d]
      · cases h
    · rintro rfl
      cases s with
      | inl a => simp [ca.decode_encode]
      | inr b => simp [cb.decode_encode]
  nonempty s := by cases s <;> exact List.cons_ne_nil _ _

/-- Booleans: one tag byte, `0` or `1`. -/
def bool : Codec Bool where
  encode b := [if b then 1 else 0]
  decode
    | 0 :: rest => some (false, rest)
    | 1 :: rest => some (true, rest)
    | _ => none
  exact bytes b rest := by
    constructor
    · intro h
      split at h <;> cases h <;> rfl
    · rintro rfl
      cases b <;> rfl
  nonempty _ := List.cons_ne_nil _ _

/-- `none` is the tag `0`; `some a` is the tag `1`, then `a`. -/
def option (c : Codec α) : Codec (Option α) where
  encode
    | none => [0]
    | some a => 1 :: c.encode a
  decode
    | 0 :: rest => some (none, rest)
    | 1 :: rest => (c.decode rest).map fun (a, r) => (some a, r)
    | _ => none
  exact bytes o rest := by
    constructor
    · intro h
      split at h
      · cases h; rfl
      · rename_i tail
        cases d : c.decode tail with
        | none => rw [d] at h; cases h
        | some p =>
          rw [d] at h
          cases h
          simp [(c.exact _ _ _).1 d]
      · cases h
    · rintro rfl
      cases o with
      | none => rfl
      | some a => simp [c.decode_encode]
  nonempty o := by cases o <;> exact List.cons_ne_nil _ _

/-! ### Lists -/

/-- Decode exactly `count` elements in order. Each element consumes at least one byte, so the
recursion fails once the input runs out, whatever `count` is. -/
def elements (c : Codec α) : Nat → List UInt8 → Option (List α × List UInt8)
  | 0, bytes => some ([], bytes)
  | count + 1, bytes => match c.decode bytes with
    | some (a, rest) => match elements c count rest with
      | some (as, rest') => some (a :: as, rest')
      | none => none
    | none => none

/-- The elements' encodings, concatenated. -/
def concat (c : Codec α) (as : List α) : List UInt8 := as.flatMap c.encode

private theorem elements_exact (c : Codec α) (count : Nat) (bytes : List UInt8) (as : List α)
    (rest : List UInt8) :
    elements c count bytes = some (as, rest) ↔ as.length = count ∧ bytes = concat c as ++ rest := by
  induction count generalizing bytes as with
  | zero =>
    cases as with
    | nil => simp [elements, concat, eq_comm]
    | cons a as => simp [elements]
  | succ count ih =>
    constructor
    · intro h
      simp only [elements] at h
      split at h
      · rename_i a r da
        split at h
        · rename_i as' r' de
          cases h
          obtain ⟨len, rfl⟩ := (ih _ _).1 de
          refine ⟨by simp [len], ?_⟩
          rw [(c.exact _ _ _).1 da]
          simp [concat, List.append_assoc]
        · cases h
      · cases h
    · rintro ⟨len, rfl⟩
      cases as with
      | nil => cases len
      | cons a as =>
        simp only [List.length_cons, Nat.add_right_cancel_iff] at len
        have de := (ih (concat c as ++ rest) as).2 ⟨len, rfl⟩
        simp only [concat, List.flatMap_cons, List.append_assoc] at de ⊢
        simp only [elements, c.decode_encode, de]

/-- A list: its length, then its elements in order. -/
def list (c : Codec α) : Codec (List α) where
  encode as := natBytes as.length ++ concat c as
  decode bytes := match nat.decode bytes with
    | some (count, rest) => elements c count rest
    | none => none
  exact bytes as rest := by
    constructor
    · intro h
      split at h
      · rename_i count r dn
        obtain ⟨len, rfl⟩ := (elements_exact c _ _ _ _).1 h
        rw [(nat.exact _ _ _).1 dn, List.append_assoc, len]
        rfl
      · cases h
    · rintro rfl
      rw [List.append_assoc]
      change (match natDecode (natBytes as.length ++ (concat c as ++ rest)) with
        | some (count, rest) => elements c count rest
        | none => none) = _
      rw [natDecode_complete]
      exact (elements_exact c _ _ _ _).2 ⟨rfl, rfl⟩
  nonempty as h := nat.nonempty as.length (List.append_eq_nil_iff.mp h).1

/-- An array, as the list of its elements. -/
def array (c : Codec α) : Codec (Array α) :=
  (list c).map List.toArray Array.toList (fun _ => rfl) (fun _ => rfl)

/-! ### Byte strings and text -/

/-- Split off exactly `n` bytes, inspecting only those. Compiled code runs `List.take` and
`List.drop` as loops (their tail-recursive `csimp` implementations); kernel reduction unfolds
their structural definitions, nested `n` deep. -/
def takeExact (n : Nat) (bytes : List UInt8) : Option (List UInt8 × List UInt8) :=
  let pre := bytes.take n
  if pre.length = n then some (pre, bytes.drop n) else none

theorem takeExact_eq_some_iff {n : Nat} {bytes pre rest : List UInt8} :
    takeExact n bytes = some (pre, rest) ↔ pre.length = n ∧ bytes = pre ++ rest := by
  unfold takeExact
  simp only []
  constructor
  · intro h
    split at h
    · rename_i len
      cases h
      exact ⟨len, (List.take_append_drop n bytes).symm⟩
    · cases h
  · rintro ⟨len, rfl⟩
    subst len
    simp

/-- A byte string: its length, then its bytes. -/
def bytes : Codec (List UInt8) where
  encode bs := natBytes bs.length ++ bs
  decode input := match natDecode input with
    | some (n, rest) => takeExact n rest
    | none => none
  exact input bs rest := by
    constructor
    · intro h
      split at h
      · rename_i n r dn
        obtain ⟨len, rfl⟩ := takeExact_eq_some_iff.1 h
        rw [natDecode_sound dn, len, List.append_assoc]
      · cases h
    · rintro rfl
      rw [List.append_assoc]
      change (match natDecode (natBytes bs.length ++ (bs ++ rest)) with
        | some (n, rest) => takeExact n rest
        | none => none) = _
      rw [natDecode_complete]
      exact takeExact_eq_some_iff.2 ⟨rfl, rfl⟩
  nonempty bs h := nat.nonempty bs.length (List.append_eq_nil_iff.mp h).1

theorem bytes_encode (bs : List UInt8) : bytes.encode bs = natBytes bs.length ++ bs := rfl

/-- A `ByteArray`, as a byte string. -/
def byteArray : Codec ByteArray :=
  bytes.map (fun bs => ⟨bs.toArray⟩) (fun b => b.data.toList) (fun _ => rfl) (fun _ => rfl)

/-! ### Text

UTF-8 is validated structurally: `utf8Step` reads one scalar with core's decoder
(`ByteArray.utf8DecodeChar?`) from at most four bytes, and `utf8Valid` repeats it as a tail call,
building nothing, so the kernel evaluates it in linear time without nesting. `utf8Decode` then
takes the bytes themselves as the text (`String.ofByteArray`), so the decoded text is not rebuilt
from scalars. It is proved equal to `String.fromUTF8?` (`utf8Decode_eq_fromUTF8?`), whose
validator is well-founded recursion. -/

/-- One UTF-8 scalar at the front of `bytes`, read from at most four bytes. -/
def utf8Step (bytes : List UInt8) : Option (Char × List UInt8) :=
  match (ByteArray.mk (bytes.take 4).toArray).utf8DecodeChar? 0 with
  | some c => some (c, bytes.drop c.utf8Size)
  | none => none

theorem utf8Step_sound {bytes rest : List UInt8} {c : Char} (h : utf8Step bytes = some (c, rest)) :
    bytes = String.utf8EncodeChar c ++ rest := by
  unfold utf8Step at h
  split at h
  · rename_i c' dec
    cases h
    have e := congrArg (fun b : ByteArray => b.data.toList) (ByteArray.eq_of_utf8DecodeChar?_eq_some dec)
    simp only [ByteArray.toList_data_append, List.toList_data_toByteArray] at e
    have len : (String.utf8EncodeChar c).length = c.utf8Size := String.length_utf8EncodeChar _
    generalize ByteArray.data _ = X at e
    have hb : bytes = String.utf8EncodeChar c ++ (X.toList ++ bytes.drop 4) := by
      conv => lhs; rw [← List.take_append_drop 4 bytes]
      rw [e, List.append_assoc]
    rw [hb, ← len, List.drop_left]
  · cases h

theorem utf8Step_complete (c : Char) (rest : List UInt8) :
    utf8Step (String.utf8EncodeChar c ++ rest) = some (c, rest) := by
  have len : (String.utf8EncodeChar c).length = c.utf8Size := String.length_utf8EncodeChar _
  have hle : (String.utf8EncodeChar c).length ≤ 4 := len ▸ c.utf8Size_le_four
  have split : ByteArray.mk (List.take 4 (String.utf8EncodeChar c ++ rest)).toArray =
      (String.utf8EncodeChar c).toByteArray ++
        ByteArray.mk (rest.take (4 - (String.utf8EncodeChar c).length)).toArray := by
    apply ByteArray.ext
    simp [List.take_append, List.take_of_length_le hle, ByteArray.data_append]
  unfold utf8Step
  rw [split, ByteArray.utf8DecodeChar?_utf8EncodeChar_append]
  simp only [← len, List.drop_left]

/-- The scalars of `bytes`, at most `fuel` of them (each takes at least one byte). -/
def utf8Chars : Nat → List UInt8 → Option (List Char)
  | _, [] => some []
  | 0, _ :: _ => none
  | fuel + 1, b :: bs => match utf8Step (b :: bs) with
    | some (c, rest) => (utf8Chars fuel rest).map (c :: ·)
    | none => none

theorem utf8Chars_sound {fuel : Nat} {bytes : List UInt8} {cs : List Char}
    (h : utf8Chars fuel bytes = some cs) : bytes = cs.flatMap String.utf8EncodeChar := by
  induction fuel generalizing bytes cs with
  | zero =>
    cases bytes with
    | nil => cases h; rfl
    | cons b bs => cases h
  | succ fuel ih =>
    cases bytes with
    | nil => cases h; rfl
    | cons b bs =>
      simp only [utf8Chars] at h
      split at h
      · rename_i c rest step
        cases hc : utf8Chars fuel rest with
        | none => rw [hc] at h; cases h
        | some cs' =>
          rw [hc] at h
          cases h
          rw [utf8Step_sound step, ih hc, List.flatMap_cons]
      · cases h

theorem utf8Chars_complete (cs : List Char) {fuel : Nat}
    (enough : (cs.flatMap String.utf8EncodeChar).length ≤ fuel) :
    utf8Chars fuel (cs.flatMap String.utf8EncodeChar) = some cs := by
  induction cs generalizing fuel with
  | nil => cases fuel <;> rfl
  | cons c cs ih =>
    have pos : 0 < (String.utf8EncodeChar c).length := by
      rw [String.length_utf8EncodeChar]; exact c.utf8Size_pos
    rw [List.flatMap_cons] at enough ⊢
    rw [List.length_append] at enough
    obtain ⟨fuel, rfl⟩ : ∃ f, fuel = f + 1 := ⟨fuel - 1, by omega⟩
    obtain ⟨b, bs, hbs⟩ : ∃ b bs, String.utf8EncodeChar c ++ cs.flatMap String.utf8EncodeChar = b :: bs := by
      cases he : String.utf8EncodeChar c with
      | nil => rw [he] at pos; simp at pos
      | cons b bs => exact ⟨b, bs ++ _, rfl⟩
    rw [hbs]
    simp only [utf8Chars]
    rw [← hbs, utf8Step_complete]
    simp only [ih (fuel := fuel) (by omega), Option.map_some]

/-- Whether `bytes` are at most `fuel` valid UTF-8 scalars: `utf8Chars` with no scalar list
built, the form the kernel evaluates (each step is a tail call). -/
def utf8Valid : Nat → List UInt8 → Bool
  | _, [] => true
  | 0, _ :: _ => false
  | fuel + 1, b :: bs => match utf8Step (b :: bs) with
    | some (_, rest) => utf8Valid fuel rest
    | none => false

theorem utf8Valid_eq (fuel : Nat) (bytes : List UInt8) :
    utf8Valid fuel bytes = (utf8Chars fuel bytes).isSome := by
  induction fuel generalizing bytes with
  | zero => cases bytes <;> rfl
  | succ fuel ih =>
    cases bytes with
    | nil => rfl
    | cons b bs =>
      simp only [utf8Valid, utf8Chars]
      split
      · rename_i c rest _
        rw [ih]
        cases utf8Chars fuel rest <;> rfl
      · rfl

private theorem toByteArray_flatMap (cs : List Char) :
    (⟨(cs.flatMap String.utf8EncodeChar).toArray⟩ : ByteArray) = List.utf8Encode cs := by
  apply ByteArray.ext
  simp [List.utf8Encode]

private theorem isValidUTF8_of_utf8Valid {bytes : List UInt8}
    (h : utf8Valid bytes.length bytes = true) : ByteArray.IsValidUTF8 ⟨bytes.toArray⟩ := by
  rw [utf8Valid_eq] at h
  obtain ⟨cs, hc⟩ := Option.isSome_iff_exists.mp h
  rw [utf8Chars_sound hc, toByteArray_flatMap]
  exact ⟨cs, rfl⟩

/-- The text whose UTF-8 bytes `bytes` are, if they are valid UTF-8: the bytes themselves, with
the validity `utf8Valid` establishes (no scalar list is built or re-encoded, so inspecting the
decoded text in the kernel costs no more than the bytes). -/
def utf8Decode (bytes : List UInt8) : Option String :=
  if h : utf8Valid bytes.length bytes = true then
    some (String.ofByteArray ⟨bytes.toArray⟩ (isValidUTF8_of_utf8Valid h))
  else none

private theorem toUTF8_toList (s : String) :
    s.toUTF8.data.toList = s.toList.flatMap String.utf8EncodeChar := by
  have e : s.toUTF8 = s.toList.utf8Encode := by
    conv => lhs; rw [← String.ofList_toList (s := s)]
    simp [String.toUTF8_eq_toByteArray]
  rw [e]; simp [List.utf8Encode]

/-- Valid bytes are valid by `utf8Valid`. -/
private theorem utf8Valid_of_isValidUTF8 {bytes : List UInt8}
    (valid : ByteArray.IsValidUTF8 ⟨bytes.toArray⟩) : utf8Valid bytes.length bytes = true := by
  obtain ⟨m, hm⟩ := valid
  have d : bytes = m.flatMap String.utf8EncodeChar := by
    have := congrArg (fun b : ByteArray => b.data.toList) hm
    simpa [List.utf8Encode] using this
  rw [utf8Valid_eq, d, utf8Chars_complete _ (Nat.le_refl _)]
  rfl

theorem utf8Decode_toUTF8 (s : String) : utf8Decode s.toUTF8.data.toList = some s := by
  have valid : ByteArray.IsValidUTF8 ⟨s.toUTF8.data.toList.toArray⟩ := by
    simpa [String.toUTF8_eq_toByteArray] using s.isValidUTF8
  unfold utf8Decode
  simp only [utf8Valid_of_isValidUTF8 valid, ↓reduceDIte, Option.some.injEq]
  cases s
  simp [String.toUTF8_eq_toByteArray]

theorem toUTF8_of_utf8Decode {bytes : List UInt8} {s : String} (h : utf8Decode bytes = some s) :
    s.toUTF8.data.toList = bytes := by
  unfold utf8Decode at h
  split at h
  · cases h
    simp [String.toUTF8_eq_toByteArray]
  · cases h

/-- **The structural decoder is `String.fromUTF8?`.** -/
theorem utf8Decode_eq_fromUTF8? (bytes : List UInt8) :
    utf8Decode bytes = String.fromUTF8? ⟨bytes.toArray⟩ := by
  unfold utf8Decode String.fromUTF8?
  by_cases valid : ByteArray.IsValidUTF8 ⟨bytes.toArray⟩
  · simp only [utf8Valid_of_isValidUTF8 valid, valid, ↓reduceDIte]
    rfl
  · have invalid : ¬ utf8Valid bytes.length bytes = true := fun h => valid (isValidUTF8_of_utf8Valid h)
    simp only [invalid, valid, ↓reduceDIte]
    rfl

/-- Text: its UTF-8 bytes, as a byte string. The decoder refuses invalid UTF-8 (`utf8Decode`, equal
to `String.fromUTF8?`). -/
def string : Codec String :=
  bytes.ofPartial utf8Decode (fun s => s.toUTF8.data.toList) utf8Decode_toUTF8
    (fun _ _ h => toUTF8_of_utf8Decode h)

/-- Exactly `width` bytes, with no length prefix (a digest). Decoding inspects only those bytes. -/
def fixed (width : Nat) (pos : 0 < width) : Codec {bs : List UInt8 // bs.length = width} where
  encode bs := bs.val
  decode input := match h : takeExact width input with
    | some (pre, rest) => some (⟨pre, (takeExact_eq_some_iff.1 h).1⟩, rest)
    | none => none
  exact input bs rest := by
    obtain ⟨bs, len⟩ := bs
    constructor
    · intro h
      split at h
      · rename_i pre rest' taken
        cases h
        exact (takeExact_eq_some_iff.1 taken).2
      · cases h
    · rintro rfl
      split
      · rename_i pre rest' taken
        obtain ⟨len', same⟩ := takeExact_eq_some_iff.1 taken
        have := List.append_inj same.symm (by rw [len, len'])
        obtain ⟨rfl, rfl⟩ := this
        rfl
      · rename_i none
        rw [takeExact_eq_some_iff.2 ⟨len, rfl⟩] at none
        cases none
  nonempty bs h := by
    have := bs.property
    rw [h] at this
    simp at this
    omega

/-! ### Finite enumerations -/

/-- A value of a finite type, as its index in the type's fixed list of values. -/
def enum [DecidableEq α] (values : List α) (complete : ∀ a, a ∈ values) (nodup : values.Nodup) :
    Codec α :=
  nat.ofPartial (fun i => values[i]?) (fun a => values.idxOf a)
    (fun a => List.getElem?_eq_some_iff.mpr
      ⟨List.idxOf_lt_length_iff.mpr (complete a), List.getElem_idxOf _⟩)
    (fun i a h => by
      obtain ⟨lt, rfl⟩ := List.getElem?_eq_some_iff.mp h
      exact nodup.idxOf_getElem i lt)

/-- A bit vector, as its value below `2 ^ width`. -/
def bitVec (width : Nat) : Codec (BitVec width) :=
  nat.ofPartial (fun n => if n < 2 ^ width then some (BitVec.ofNat width n) else none) BitVec.toNat
    (fun v => by simp [v.isLt])
    (fun n v h => by
      split at h
      · cases h
        rename_i lt
        simp [Nat.mod_eq_of_lt lt]
      · cases h)

end Codec

end Concrete.Evidence.Wire
