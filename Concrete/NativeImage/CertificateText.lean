/-!
# The text layer of the detached image certificate (R-0754, milestone 3, part C)

The detached certificate (`Concrete.NativeImage.CertificateFile`) is ASCII text: lines, each
ending in a newline (byte 10), each line tokens separated by one space (byte 32). This module
gives that layer and the token codecs, with the facts the certificate's round trip uses:

- `render` writes lines of tokens; `lines` reads text back into lines of tokens.
  `lines_render`: for every list of lines, each nonempty and of tokens that are nonempty
  printable ASCII other than the space (`tokenOk`), `lines (render ls) = some ls`;
- `Field α`: a token codec for `α` with `parse (print a) = some a` and `tokenOk (print a) = true` for
  every `a`. Instances: `Nat` (decimal), `Bool` (`true`, `false`), `BitVec n` (hexadecimal with a
  `0x` prefix) and the enumerations the certificate names (by `enumField`, from a list of names).
  `hexNat` and `parseHexNat` are the hexadecimal codec of a `Nat`; `hexBytes` and `parseHexBytes`
  write and read bytes as two lower-case hexadecimal digits each.

A codec's parser may accept more than its printer writes (a leading zero, for instance): the
certificate reader refuses every text that is not the writer's output of what it parsed
(`CertificateFile.parse`), so only the printers' output is read. Numerals are written least
digits last, without leading zeros, by `numeral`.
-/

namespace Concrete.NativeImage.CertificateText

/-- Text as bytes. -/
abbrev Bytes := List UInt8

/-- The bytes of an ASCII string literal. -/
def ascii (s : String) : Bytes := s.toList.map fun c => c.toNat.toUInt8

def space : UInt8 := 32
def newline : UInt8 := 10

/-- A token's byte: printable ASCII other than the space (`!` to `~`). -/
def printable (b : UInt8) : Bool := decide (33 ≤ b.toNat) && decide (b.toNat ≤ 126)

/-- A token: nonempty, of printable bytes. -/
def tokenOk (t : Bytes) : Bool := !t.isEmpty && t.all printable

theorem ne_of_printable {b : UInt8} (h : printable b = true) : b ≠ space ∧ b ≠ newline := by
  simp only [printable, Bool.and_eq_true, decide_eq_true_eq] at h
  refine ⟨fun e => ?_, fun e => ?_⟩ <;> subst e <;> simp [space, newline] at h

/-! ## Splitting and joining -/

/-- The piece of `l` before the first `sep` and the pieces after it. -/
def splitOn (sep : UInt8) : Bytes → Bytes × List Bytes
  | [] => ([], [])
  | b :: rest =>
    let p := splitOn sep rest
    if b = sep then ([], p.1 :: p.2) else (b :: p.1, p.2)

/-- `splitOn` in tail position: the bytes of the current piece reversed in `cur`, the pieces before
it reversed in `done`. -/
def splitOnGo (sep : UInt8) : Bytes → Bytes → List Bytes → List Bytes
  | [], cur, done => (cur.reverse :: done).reverse
  | b :: rest, cur, done =>
    if b = sep then splitOnGo sep rest [] (cur.reverse :: done) else splitOnGo sep rest (b :: cur) done

theorem splitOnGo_eq (sep : UInt8) : ∀ (l cur : Bytes) (done : List Bytes),
    splitOnGo sep l cur done = done.reverse ++ ((cur.reverse ++ (splitOn sep l).1) :: (splitOn sep l).2)
  | [], cur, done => by simp [splitOnGo, splitOn]
  | b :: rest, cur, done => by
    by_cases h : b = sep
    · simp [splitOnGo, splitOn, h, splitOnGo_eq sep rest]
    · simp [splitOnGo, splitOn, h, splitOnGo_eq sep rest]

/-- `splitOn` by `splitOnGo`, which compiled code runs instead (`splitOn_eq_splitOnTR`), so reading a
long text does not grow the stack. -/
def splitOnTR (sep : UInt8) (l : Bytes) : Bytes × List Bytes :=
  match splitOnGo sep l [] [] with
  | p :: ps => (p, ps)
  | [] => ([], [])

@[csimp] theorem splitOn_eq_splitOnTR : @splitOn = @splitOnTR := by
  funext sep l
  simp [splitOnTR, splitOnGo_eq]

/-- The pieces of `l` between the occurrences of `sep`. -/
def pieces (sep : UInt8) (l : Bytes) : List Bytes := (splitOn sep l).1 :: (splitOn sep l).2

/-- The pieces joined by `sep`. -/
def joinWith (sep : UInt8) : List Bytes → Bytes
  | [] => []
  | [t] => t
  | t :: ts => t ++ sep :: joinWith sep ts

theorem splitOn_append {sep : UInt8} {t : Bytes} (ht : ∀ b ∈ t, b ≠ sep) (rest : Bytes) :
    splitOn sep (t ++ rest) = (t ++ (splitOn sep rest).1, (splitOn sep rest).2) := by
  induction t with
  | nil => rfl
  | cons b t ih =>
    have hb : b ≠ sep := ht b (List.mem_cons_self ..)
    have := ih fun c hc => ht c (List.mem_cons_of_mem _ hc)
    simp [splitOn, hb, this]

theorem pieces_joinWith {sep : UInt8} :
    ∀ {ts : List Bytes}, ts ≠ [] → (∀ t ∈ ts, ∀ b ∈ t, b ≠ sep) → pieces sep (joinWith sep ts) = ts
  | [], h, _ => absurd rfl h
  | [t], _, ht => by
    have := splitOn_append (ht t (List.mem_singleton_self _)) []
    simp only [List.append_nil] at this
    simp [pieces, joinWith, this, splitOn]
  | t :: u :: ts, _, ht => by
    have hsplit := splitOn_append (ht t (List.mem_cons_self ..)) (sep :: joinWith sep (u :: ts))
    have ih := pieces_joinWith (ts := u :: ts) (List.cons_ne_nil _ _)
      fun v hv => ht v (List.mem_cons_of_mem _ hv)
    simp only [pieces] at ih
    simp only [joinWith, pieces, hsplit, splitOn, ite_true, List.append_nil, ih]

/-! ## Lines of tokens -/

/-- **The text of lines of tokens**: each line's tokens joined by a space, each line ended by a
newline. -/
def render (ls : List (List Bytes)) : Bytes := (ls.map fun l => joinWith space l ++ [newline]).flatten

/-- **The lines of tokens of a text**: `none` unless the text is empty or ends in a newline. A
line's tokens are its pieces between spaces (so two adjacent spaces read as an empty token, which
no printer writes). -/
def lines (text : Bytes) : Option (List (List Bytes)) :=
  match (pieces newline text).reverse with
  | [] :: rest => some (rest.reverse.map (pieces space))
  | _ => none

/-- Lines the text layer reads back: each nonempty, of tokens. -/
def LinesOk (ls : List (List Bytes)) : Prop := ∀ l ∈ ls, l ≠ [] ∧ ∀ t ∈ l, tokenOk t = true

theorem tokenOk_ne {t : Bytes} (h : tokenOk t = true) : ∀ b ∈ t, b ≠ space ∧ b ≠ newline := by
  simp only [tokenOk, Bool.and_eq_true, List.all_eq_true] at h
  exact fun b hb => ne_of_printable (h.2 b hb)

theorem joinWith_no {sep : UInt8} {c : UInt8} (hc : c ≠ sep) :
    ∀ {ts : List Bytes}, (∀ t ∈ ts, ∀ b ∈ t, b ≠ c) → ∀ b ∈ joinWith sep ts, b ≠ c
  | [], _ => by simp [joinWith]
  | [t], h => by simpa [joinWith] using h t (List.mem_singleton_self _)
  | t :: u :: ts, h => by
    intro b hb
    simp only [joinWith, List.mem_append, List.mem_cons] at hb
    rcases hb with hb | rfl | hb
    · exact h t (List.mem_cons_self ..) b hb
    · exact fun e => hc e.symm
    · exact joinWith_no hc (ts := u :: ts) (fun v hv => h v (List.mem_cons_of_mem _ hv)) b hb

theorem render_pieces {ls : List (List Bytes)} (ok : LinesOk ls) :
    pieces newline (render ls) = ls.map (joinWith space) ++ [[]] := by
  induction ls with
  | nil => rfl
  | cons l ls ih =>
    have nol : ∀ b ∈ joinWith space l, b ≠ newline :=
      joinWith_no (by decide) fun t ht b hb => (tokenOk_ne ((ok l (List.mem_cons_self ..)).2 t ht) b hb).2
    have ih := ih fun l' h' => ok l' (List.mem_cons_of_mem _ h')
    have hsplit := splitOn_append nol (newline :: render ls)
    simp only [pieces] at ih
    simp only [render, List.map_cons, List.flatten_cons, List.append_assoc, List.cons_append,
      List.nil_append] at hsplit ⊢
    simp only [render] at ih
    simp only [pieces, hsplit, splitOn, ite_true, List.append_nil, ih]

/-- **The text layer's round trip**: reading the text of lines of tokens gives the lines. -/
theorem lines_render {ls : List (List Bytes)} (ok : LinesOk ls) : lines (render ls) = some ls := by
  unfold lines
  rw [render_pieces ok, List.reverse_append]
  simp only [List.reverse_cons, List.reverse_nil, List.nil_append, List.cons_append,
    List.reverse_reverse, List.map_map, Option.some.injEq]
  conv => rhs; rw [← List.map_id ls]
  apply List.map_congr_left
  intro l hl
  have ⟨ne, toks⟩ := ok l hl
  exact pieces_joinWith ne fun t ht b hb => (tokenOk_ne (toks t ht) b hb).1

/-! ## Numerals -/

/-- The digit `d` (below 16) as a lower-case hexadecimal digit. -/
def digitByte (d : Nat) : UInt8 := if d < 10 then (48 + d).toUInt8 else (87 + d).toUInt8

/-- The value of a lower-case hexadecimal digit. -/
def digitOf (b : UInt8) : Option Nat :=
  if 48 ≤ b.toNat ∧ b.toNat ≤ 57 then some (b.toNat - 48)
  else if 97 ≤ b.toNat ∧ b.toNat ≤ 102 then some (b.toNat - 87) else none

theorem digit_facts : ∀ d, d < 16 → digitOf (digitByte d) = some d ∧ printable (digitByte d) = true ∧
    digitByte d ≠ 120 := by decide

/-- The digits of `n` in base `b`, least first (`fuel` bounds the recursion; `n` is enough). -/
def rdigits (b : Nat) : Nat → Nat → List Nat
  | 0, n => [n]
  | fuel + 1, n => if n < b then [n] else n % b :: rdigits b fuel (n / b)

/-- The number whose digits, least first, in base `b` are these. -/
def rval (b : Nat) : List Nat → Nat
  | [] => 0
  | d :: ds => d + b * rval b ds

theorem rval_rdigits (b : Nat) : ∀ fuel n, rval b (rdigits b fuel n) = n
  | 0, n => by simp [rdigits, rval]
  | fuel + 1, n => by
    unfold rdigits
    split
    · simp [rval]
    · simp only [rval, rval_rdigits b fuel]; exact Nat.mod_add_div n b

theorem rdigits_lt {b : Nat} (hb : 2 ≤ b) : ∀ fuel n, n ≤ fuel → ∀ d ∈ rdigits b fuel n, d < b
  | 0, n, h => by simp only [rdigits, List.mem_singleton]; omega
  | fuel + 1, n, h => by
    unfold rdigits
    split
    · intro d hd; simp only [List.mem_singleton] at hd; omega
    · intro d hd
      simp only [List.mem_cons] at hd
      rcases hd with rfl | hd
      · exact Nat.mod_lt _ (by omega)
      · refine rdigits_lt hb fuel (n / b) ?_ d hd
        have : n / b < n := Nat.div_lt_self (by omega) (by omega)
        omega

theorem rdigits_ne_nil (b : Nat) : ∀ fuel n, rdigits b fuel n ≠ []
  | 0, _ => by simp [rdigits]
  | _ + 1, _ => by unfold rdigits; split <;> simp

/-- **The numeral of `n` in base `b`** (10 or 16): its digits, most significant first, without
leading zeros (`0` for zero). -/
def numeral (b n : Nat) : Bytes := (rdigits b n n).reverse.map digitByte

/-- The number a numeral in base `b` names, if every byte is a digit below `b`. -/
def ofNumeral (b : Nat) (t : Bytes) : Option Nat := do
  let ds ← t.mapM digitOf
  if !ds.isEmpty && ds.all (· < b) then some (rval b ds.reverse) else none

theorem mapM_digitOf : ∀ {ds : List Nat}, (∀ d ∈ ds, d < 16) → (ds.map digitByte).mapM digitOf = some ds
  | [], _ => rfl
  | d :: ds, h => by
    simp only [List.map_cons, List.mapM_cons, (digit_facts d (h d (List.mem_cons_self ..))).1,
      mapM_digitOf fun e he => h e (List.mem_cons_of_mem _ he)]
    rfl

theorem ofNumeral_numeral {b : Nat} (hb : 2 ≤ b) (hb16 : b ≤ 16) (n : Nat) :
    ofNumeral b (numeral b n) = some n := by
  have lt := rdigits_lt hb n n (Nat.le_refl _)
  unfold ofNumeral numeral
  rw [mapM_digitOf (fun d hd => by have := lt d (List.mem_reverse.mp hd); omega)]
  have ne := rdigits_ne_nil b n n
  simp only [Option.bind_eq_bind, Option.bind_some, List.isEmpty_reverse, List.all_reverse,
    List.reverse_reverse, rval_rdigits]
  have hall : (rdigits b n n).all (· < b) = true := List.all_eq_true.mpr fun d hd => decide_eq_true (lt d hd)
  cases h : rdigits b n n with
  | nil => exact absurd h ne
  | cons d ds => simp_all

theorem numeral_ok {b : Nat} (hb : 2 ≤ b) (hb16 : b ≤ 16) (n : Nat) :
    numeral b n ≠ [] ∧ ∀ c ∈ numeral b n, printable c = true ∧ c ≠ 120 := by
  have lt := rdigits_lt hb n n (Nat.le_refl _)
  refine ⟨by simp [numeral, rdigits_ne_nil], ?_⟩
  intro c hc
  simp only [numeral, List.mem_map, List.mem_reverse] at hc
  obtain ⟨d, hd, rfl⟩ := hc
  have := digit_facts d (by have := lt d hd; omega)
  exact ⟨this.2.1, this.2.2⟩

/-! ## Token codecs -/

/-- **A token codec**: every value prints to a token its parser reads back. -/
class Field (α : Type) where
  print : α → Bytes
  parse : Bytes → Option α
  parse_print : ∀ a, parse (print a) = some a
  print_ok : ∀ a, tokenOk (print a) = true

attribute [simp] Field.parse_print

theorem tokenOk_of {t : Bytes} (ne : t ≠ []) (h : ∀ c ∈ t, printable c = true) : tokenOk t = true := by
  simp only [tokenOk, Bool.and_eq_true, Bool.not_eq_true', List.isEmpty_eq_false_iff, List.all_eq_true]
  exact ⟨ne, h⟩

instance : Field Nat where
  print := numeral 10
  parse := ofNumeral 10
  parse_print := ofNumeral_numeral (by decide) (by decide)
  print_ok n := tokenOk_of (numeral_ok (by decide) (by decide) n).1
    fun c hc => ((numeral_ok (by decide) (by decide) n).2 c hc).1

/-- `0x`. -/
def hexPrefix : Bytes := [48, 120]

/-- A number in hexadecimal, with the `0x` prefix. -/
def hexNat (n : Nat) : Bytes := hexPrefix ++ numeral 16 n

def parseHexNat : Bytes → Option Nat
  | 48 :: 120 :: rest => ofNumeral 16 rest
  | _ => none

theorem parseHexNat_hexNat (n : Nat) : parseHexNat (hexNat n) = some n :=
  ofNumeral_numeral (by decide) (by decide) n

theorem hexNat_ok (n : Nat) : tokenOk (hexNat n) = true := by
  refine tokenOk_of (by simp [hexNat, hexPrefix]) fun c hc => ?_
  simp only [hexNat, hexPrefix, List.cons_append, List.nil_append, List.mem_cons] at hc
  rcases hc with rfl | rfl | hc
  · decide
  · decide
  · exact ((numeral_ok (by decide) (by decide) n).2 c hc).1

instance (n : Nat) : Field (BitVec n) where
  print x := hexNat x.toNat
  parse t := (parseHexNat t).bind fun v => if h : v < 2 ^ n then some (BitVec.ofNatLT v h) else none
  parse_print x := by simp [parseHexNat_hexNat, x.isLt]
  print_ok x := hexNat_ok x.toNat

/-- A codec of a finite type by the names of its values: `parse` finds the first value of `all`
with the name. -/
def enumParse {α : Type} (name : α → Bytes) (all : List α) (t : Bytes) : Option α :=
  all.find? fun a => name a == t

/-- The enumeration codec: a name for each value, a list of every value, and the facts that the
first value with each value's name is that value and that each name is a token. -/
@[instance_reducible] def enumField {α : Type} (name : α → Bytes) (all : List α)
    (first : ∀ a, enumParse name all (name a) = some a) (ok : ∀ a, tokenOk (name a) = true) : Field α :=
  ⟨name, enumParse name all, first, ok⟩

instance : Field Bool :=
  enumField (fun b => if b then ascii "true" else ascii "false") [true, false] (by decide) (by decide)

/-! ## Bytes in hexadecimal -/

/-- A byte as two lower-case hexadecimal digits. -/
def hexByte (b : UInt8) : Bytes := [digitByte (b.toNat / 16), digitByte (b.toNat % 16)]

/-- Bytes as two hexadecimal digits each. -/
def hexBytes (bs : List UInt8) : Bytes := bs.flatMap hexByte

/-- Bytes from pairs of hexadecimal digits. -/
def parseHexBytes : Bytes → Option (List UInt8)
  | [] => some []
  | [_] => none
  | hi :: lo :: rest => do
    let h ← digitOf hi
    let l ← digitOf lo
    if h < 16 ∧ l < 16 then (parseHexBytes rest).map ((16 * h + l).toUInt8 :: ·) else none

theorem parseHexBytes_hexBytes : ∀ bs, parseHexBytes (hexBytes bs) = some bs
  | [] => rfl
  | b :: bs => by
    have h1 := digit_facts (b.toNat / 16) (by have := b.toNat_lt; omega)
    have h2 := digit_facts (b.toNat % 16) (Nat.mod_lt _ (by decide))
    simp only [hexBytes, List.flatMap_cons, hexByte, List.cons_append, List.nil_append] at *
    simp only [parseHexBytes, h1.1, h2.1, Option.bind_eq_bind, Option.bind_some]
    have ih := parseHexBytes_hexBytes bs
    simp only [hexBytes] at ih
    rw [ih]
    have hb : (16 * (b.toNat / 16) + b.toNat % 16).toUInt8 = b := by
      rw [Nat.div_add_mod]; exact UInt8.ofNat_toNat
    simp [hb, Nat.mod_lt _ (show 16 > 0 by decide), show b.toNat / 16 < 16 by have := b.toNat_lt; omega]

theorem hexBytes_printable (bs : List UInt8) : ∀ c ∈ hexBytes bs, printable c = true := by
  intro c hc
  simp only [hexBytes, List.mem_flatMap, hexByte, List.mem_cons, List.not_mem_nil, or_false] at hc
  obtain ⟨b, -, rfl | rfl⟩ := hc
  · exact (digit_facts _ (by have := b.toNat_lt; omega)).2.1
  · exact (digit_facts _ (Nat.mod_lt _ (by decide))).2.1

end Concrete.NativeImage.CertificateText
