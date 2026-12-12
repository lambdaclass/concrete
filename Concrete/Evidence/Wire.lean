/-!
# Canonical evidence wire format (R-0743 step 7d.4)

Every value that distributed evidence records or hashes (a receipt and its records, and the BIR,
LCB source-function, LCB job, trap-table, LCB input and LLVM module carriers whose digests a
certificate records, ISS-0160) is written in one binary format: a canonical tree
(`Concrete.Evidence.Tree`) whose leaves are the two primitives of this module, natural numbers and
byte strings. There is no second structured format: records, their components (digests,
identities, profiles, claims, names) and carriers are all trees, and a record file is the magic
`concrete-evidence` followed by the record's tree (`Concrete.Evidence.Records.file`).

A `Codec α` pairs an encoder with a prefix decoder and carries one proof obligation,
`Codec.exact`:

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

Every encoding is nonempty (`Codec.nonempty`), so a decoder consumes at least one byte per value.

## The primitives

* A natural number is unsigned LEB128: seven bits per byte, least significant first, the high bit
  set on every byte but the last, and the last byte nonzero unless it is the only one. Each
  number has one encoding.
* A byte string is its length, then its bytes.
* Text is a byte string of its UTF-8; reading it refuses invalid UTF-8 (`utf8Decode`).

## Decoders

A codec built by `Codec.ofRoundTrip` reads with a lenient reader that is only required to read
encodings back, then accepts only if re-encoding the value gives exactly the bytes at the front of
the input (`stripPrefix`, which inspects only those bytes). Canonicity therefore needs no proof
about the reader. The LEB128 reader (`natRead`) is a loop with an accumulator, the value so far
and the scale of the next byte, so it neither nests nor builds an intermediate list. Every decoder
is structural recursion over the byte list or a count, with no `partial` definition, so the kernel
evaluates it: `concrete verify`'s kernel replay decodes a receipt inside the kernel
(`Concrete.Evidence.Codecs`, "Kernel replay"). Text is validated by a tail-recursive loop
(`utf8Valid`; `utf8Decode` is proved equal to `String.fromUTF8?`, whose own validator is
well-founded recursion), in linear time, and the decoded text is the validated bytes themselves.
Byte strings are split with `List.take` and `List.drop` (`takeExact`), so only their own bytes are
inspected.

An untrusted record is read only through `Codec.readBounded`, with a decidable bound on its bytes
that the schema states (`Concrete.Evidence.Wire.Tree.Limits`: the whole length, every number's width,
every node's count and the nesting depth).

This module has no notion of schema version: a record stores its format once, in its claim
(`Driver.ClaimId.format`), and a new field is a new version, never an optional or skippable one,
since a canonical decoder must refuse content it does not know.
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

/-! ## Bounded reads

An untrusted byte string is decoded only if a decidable bound `within` accepts it
(`readBounded`). The bound is the schema's: `Concrete.Evidence.Wire.Tree.Limits` bounds the length,
every number's width in bytes, every node's count and the nesting depth, so the decoders' work and
recursion depth are bounded before they run. A bound only refuses: what `readBounded` accepts is
exactly an encoding the bound accepts (`readBounded_eq_some_iff`). -/

/-- Decode a whole byte string that the bound `within` accepts. -/
def readBounded (c : Codec α) (within : List UInt8 → Bool) (bytes : List UInt8) : Option α :=
  if within bytes then c.read bytes else none

/-- **Bounded canonicity.** -/
theorem readBounded_eq_some_iff (c : Codec α) {within : List UInt8 → Bool} {bytes : List UInt8}
    {a : α} : c.readBounded within bytes = some a ↔ bytes = c.encode a ∧ within (c.encode a) = true := by
  unfold readBounded
  split
  · rename_i ok
    rw [c.read_eq_some_iff]
    exact ⟨fun h => ⟨h, h ▸ ok⟩, fun h => h.1⟩
  · rename_i over
    simp only [reduceCtorEq, false_iff, not_and]
    rintro rfl
    simpa using over

/-- A byte string the bound refuses is refused, whatever it encodes. -/
theorem readBounded_refused (c : Codec α) {within : List UInt8 → Bool} {bytes : List UInt8}
    (refused : within bytes = false) : c.readBounded within bytes = none := by
  simp [readBounded, refused]

/-! ## Codecs from a reader -/

/-- `bytes` without the prefix `pre`, if it starts with it; inspects only `pre.length` bytes. -/
def stripPrefix : List UInt8 → List UInt8 → Option (List UInt8)
  | [], bytes => some bytes
  | _ :: _, [] => none
  | p :: pre, b :: bytes => if p = b then stripPrefix pre bytes else none

theorem stripPrefix_eq_some_iff {pre bytes rest : List UInt8} :
    stripPrefix pre bytes = some rest ↔ bytes = pre ++ rest := by
  induction pre generalizing bytes with
  | nil => simp [stripPrefix, eq_comm]
  | cons p pre ih =>
    cases bytes with
    | nil => simp [stripPrefix]
    | cons b bytes =>
      simp only [stripPrefix, List.cons_append, List.cons.injEq]
      split
      · rename_i same; subst same; simp [ih]
      · rename_i differ; simp only [reduceCtorEq, false_iff, not_and]; exact fun h => absurd h.symm differ

/-- A codec from an encoder and a prefix reader that reads every encoding back. The decoder
accepts what the reader returns only if the input starts with exactly its re-encoding, and returns
the input after it, so it is exact with no proof that the reader itself is canonical. -/
def ofRoundTrip (enc : α → List UInt8) (dec : List UInt8 → Option (α × List UInt8))
    (roundTrip : ∀ a rest, dec (enc a ++ rest) = some (a, rest)) (nonempty : ∀ a, enc a ≠ []) :
    Codec α where
  encode := enc
  decode bytes := match dec bytes with
    | some (a, _) => (stripPrefix (enc a) bytes).map fun rest => (a, rest)
    | none => none
  exact bytes a rest := by
    constructor
    · intro h
      split at h
      · rename_i a' _ _
        cases stripped : stripPrefix (enc a') bytes with
        | none => rw [stripped] at h; cases h
        | some r =>
          rw [stripped] at h
          cases h
          exact stripPrefix_eq_some_iff.1 stripped
      · cases h
    · rintro rfl
      rw [roundTrip]
      simp [stripPrefix_eq_some_iff.2 rfl]
  nonempty := nonempty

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

/-- Read LEB128 at most `fuel` bytes long, with an accumulator: `value` is the number read so far
and `scale` the weight of the next byte's seven bits. A loop: it neither nests nor builds a list.
It is lenient (it reads overlong forms); `nat` refuses them by re-encoding. -/
def natRead (value scale : Nat) : Nat → List UInt8 → Option (Nat × List UInt8)
  | 0, _ => none
  | _ + 1, [] => none
  | fuel + 1, b :: rest =>
    if b.toNat < 128 then some (value + b.toNat * scale, rest)
    else natRead (value + (b.toNat - 128) * scale) (128 * scale) fuel rest

private theorem toUInt8_toNat_of_lt {n : Nat} (h : n < 256) : n.toUInt8.toNat = n := by
  simp [Nat.toUInt8, Nat.mod_eq_of_lt h]

/-- The reader reads every canonical encoding back within its length. -/
theorem natRead_natBytes (n : Nat) {value scale fuel : Nat} (rest : List UInt8)
    (enough : (natBytes n).length ≤ fuel) :
    natRead value scale fuel (natBytes n ++ rest) = some (value + n * scale, rest) := by
  induction n using Nat.strongRecOn generalizing value scale fuel with
  | _ n ih =>
    rw [natBytes_eq] at enough ⊢
    obtain ⟨fuel, rfl⟩ : ∃ f, fuel = f + 1 := ⟨fuel - 1, by split at enough <;> simp at enough <;> omega⟩
    split
    · rename_i small
      simp [natRead, toUInt8_toNat_of_lt (by omega : n < 256), small]
    · rename_i big
      have hb : (n % 128 + 128).toUInt8.toNat = n % 128 + 128 := toUInt8_toNat_of_lt (by omega)
      have lt : n / 128 < n := Nat.div_lt_self (by omega) (by decide)
      simp only [big, ↓reduceIte, List.length_cons] at enough
      have split : n % 128 + 128 * (n / 128) = n := Nat.mod_add_div n 128
      have sum : value + n % 128 * scale + n / 128 * (128 * scale) = value + n * scale := by
        conv => rhs; rw [← split]
        rw [Nat.add_mul, Nat.mul_assoc, Nat.mul_comm (n / 128) (128 * scale), Nat.mul_assoc,
          Nat.mul_comm scale (n / 128), Nat.add_assoc]
      have inner := ih (n / 128) lt (value := value + n % 128 * scale) (scale := 128 * scale)
        (fuel := fuel) (by omega)
      simp only [List.cons_append, natRead, hb, show ¬ (n % 128 + 128 < 128) by omega, ↓reduceIte,
        Nat.add_sub_cancel, inner, sum]

/-- The reader refuses a canonical encoding longer than its fuel: it runs out reading continuation
bytes. -/
theorem natRead_natBytes_short (n : Nat) {value scale fuel : Nat} (rest : List UInt8)
    (short : fuel < (natBytes n).length) : natRead value scale fuel (natBytes n ++ rest) = none := by
  induction n using Nat.strongRecOn generalizing value scale fuel with
  | _ n ih =>
    rw [natBytes_eq] at short ⊢
    cases fuel with
    | zero => rfl
    | succ fuel =>
      split
      · rename_i small
        simp only [small, ↓reduceIte, List.length_singleton] at short
        omega
      · rename_i big
        have hb : (n % 128 + 128).toUInt8.toNat = n % 128 + 128 := toUInt8_toNat_of_lt (by omega)
        simp only [big, ↓reduceIte, List.length_cons] at short
        simp only [List.cons_append, natRead, hb, show ¬ (n % 128 + 128 < 128) by omega, ↓reduceIte]
        exact ih (n / 128) (Nat.div_lt_self (by omega) (by decide)) (by omega)

/-- The reader at width `width` reads a canonical encoding exactly when it is at most `width`
bytes long. -/
theorem natRead_width (n width : Nat) (rest : List UInt8) :
    natRead 0 1 width (natBytes n ++ rest) =
      if (natBytes n).length ≤ width then some (n, rest) else none := by
  split
  · rename_i fits
    simpa using natRead_natBytes n (value := 0) (scale := 1) rest fits
  · exact natRead_natBytes_short n rest (by omega)

theorem natBytes_length_pos (n : Nat) : 0 < (natBytes n).length := by
  rw [natBytes_eq]
  split <;> simp

private theorem natBytes_ne_nil (n : Nat) : natBytes n ≠ [] := by
  rw [natBytes_eq]
  split <;> exact List.cons_ne_nil _ _

/-- Natural numbers in canonical unsigned LEB128: read by the loop `natRead`, accepted only when
re-encoding gives the bytes read. -/
def nat : Codec Nat :=
  ofRoundTrip natBytes (fun bytes => natRead 0 1 bytes.length bytes)
    (fun n rest => by
      have := natRead_natBytes n (value := 0) (scale := 1) (fuel := (natBytes n ++ rest).length) rest
        (by simp)
      simpa using this)
    natBytes_ne_nil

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
  decode input := match nat.decode input with
    | some (n, rest) => takeExact n rest
    | none => none
  exact input bs rest := by
    constructor
    · intro h
      split at h
      · rename_i n r dn
        obtain ⟨len, rfl⟩ := takeExact_eq_some_iff.1 h
        rw [(nat.exact _ _ _).1 dn, len, List.append_assoc]
        rfl
      · cases h
    · rintro rfl
      rw [List.append_assoc]
      change (match nat.decode (nat.encode bs.length ++ (bs ++ rest)) with
        | some (n, rest) => takeExact n rest
        | none => none) = _
      rw [decode_encode]
      exact takeExact_eq_some_iff.2 ⟨rfl, rfl⟩
  nonempty bs h := nat.nonempty bs.length (List.append_eq_nil_iff.mp h).1

theorem bytes_encode (bs : List UInt8) : bytes.encode bs = natBytes bs.length ++ bs := rfl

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

end Codec

end Concrete.Evidence.Wire

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- `Concrete.Evidence.Tree` unfolds `Codec.bytes`, `Codec.nat` and `Codec.ofRoundTrip` and rewrites under
-- `Codec.mk`, so these are realized here.
#guard_msgs (drop info) in #print axioms Concrete.Evidence.Wire.Codec.bytes.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Evidence.Wire.Codec.nat.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Evidence.Wire.Codec.ofRoundTrip.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Evidence.Wire.Codec.mk.congr_simp
