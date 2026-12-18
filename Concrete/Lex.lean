import Concrete.Interfaces.Carriers
import Concrete.Refusal
import ConcreteSpec.Proofs.Surface0
import ConcreteSpec.Spec.GrammarVocab

/-!
# Settled lexer components

Total byte-list UTF-8 decoding and source checking, ASCII identifiers, the four settled whitespace
scalars, line comments and maximal trivia scanning. Strings and comments refuse raw Cc,
U+2028/U+2029 and bidi controls with internal errors; comments alone permit raw TAB. Byte literals
have printable-ASCII raw scalars and exactly the six decided escapes; labels are quote plus an
identifier. Longest match uses an arbitrary table. Integers implement decimal and the lowercase
`0x`/`0b`/`0o` bases, lowercase hexadecimal digits and eight suffixes. Malformed adjacent text is
one refused token, and decimal leading-zero refusal is retained. The slice-0 entry point
combines these components using the word and punctuation classifications in Surface0.
Error constructors are internal data, not
diagnostic wording. Offsets are zero-based byte offsets;
truncation points at EOF. Error offsets satisfy the declarative first-failure judgments
in Surface0; source NUL/BOM offsets point to the start of the refused scalar.
-/


namespace Concrete.Lex
open ConcreteSpec.Surface0
open ConcreteSpec
export ConcreteSpec.Surface0 (encodes_scalar decodes_unique encodes_nonempty)

export ConcreteSpec.StageInterface (DecodeReason)

/-- A refusal and its zero-based byte offset (EOF for missing bytes). -/
structure DecodeError where
  offset : Nat
  reason : DecodeReason
  deriving DecidableEq, Repr

/-- Classify a refused lead. Continuation bytes cannot start a scalar. -/
def leadReason (a : UInt8) : DecodeReason :=
  if a.toNat < 0xC0 then .unexpectedContinuation
  else if a.toNat < 0xC2 then .overlong else .tooLarge

/-- Classify a refused second byte after a permitted lead. -/
def secondReason (a b : UInt8) : DecodeReason :=
  if !Borrow.cont b.toNat then .invalidContinuation
  else if (a.toNat = 0xE0 ∧ b.toNat < 0xA0) ∨
      (a.toNat = 0xF0 ∧ b.toNat < 0x90) then .overlong
  else if a.toNat = 0xED then .surrogate else .tooLarge

/-- One consumed scalar, with its independent encoding and input decomposition.
Proof fields are erased; the executable result stores only the chunk, value and suffix. -/
structure ScalarStep (input : List UInt8) where
  chunk : List UInt8
  value : Nat
  rest : List UInt8
  encodes : Utf8.Encodes value chunk
  split : input = chunk ++ rest

/-- A successful step strictly reduces the unconsumed bytes. -/
theorem ScalarStep.shorter {input : List UInt8} (s : ScalarStep input) :
    s.rest.length < input.length := by
  have hn := encodes_nonempty s.encodes
  have hl := congrArg List.length s.split
  simp only [List.length_append] at hl
  have : 0 < s.chunk.length := List.length_pos_iff.mpr hn
  omega

/-- Whether a second byte can follow this three- or four-byte lead. -/
def secondOk (a b : UInt8) : Bool :=
  Borrow.cont b.toNat &&
  (!(a.toNat == 0xE0) || 0xA0 ≤ b.toNat) &&
  (!(a.toNat == 0xED) || b.toNat ≤ 0x9F) &&
  (!(a.toNat == 0xF0) || 0x90 ≤ b.toNat) &&
  (!(a.toNat == 0xF4) || b.toNat ≤ 0x8F)

/-- Decode exactly one scalar. Dispatch on the lead before inspecting further bytes;
each continuation is checked before the next byte is inspected. -/
def decodeStep (off : Nat) (input : List UInt8) : Except DecodeError (ScalarStep input) :=
  match input with
  | [] => .error ⟨off, .truncated⟩
  | a :: bs =>
    if ha : Utf8.One a then .ok ⟨[a], a.toNat, bs, ⟨ha, rfl⟩, rfl⟩
    else if a.toNat < 0xC2 ∨ 0xF4 < a.toNat then .error ⟨off, leadReason a⟩
    else match bs with
    | [] => .error ⟨off + 1, .truncated⟩
    | b :: bs =>
      if hb : Utf8.Two a b then
        .ok ⟨[a,b], (a.toNat - 0xC0) * 64 + (b.toNat - 0x80), bs, ⟨hb, rfl⟩, rfl⟩
      else if a.toNat < 0xE0 ∨ !secondOk a b then .error ⟨off + 1, secondReason a b⟩
      else match bs with
      | [] => .error ⟨off + 2, .truncated⟩
      | c :: bs =>
        if hc : Utf8.Three a b c then
          .ok ⟨[a,b,c], (a.toNat - 0xE0) * 4096 + (b.toNat - 0x80) * 64 +
            (c.toNat - 0x80), bs, ⟨hc, rfl⟩, rfl⟩
        else if a.toNat < 0xF0 ∨ !Borrow.cont c.toNat then
          .error ⟨off + 2, .invalidContinuation⟩
        else match bs with
        | [] => .error ⟨off + 3, .truncated⟩
        | d :: bs =>
          if hd : Utf8.Four a b c d then
            .ok ⟨[a,b,c,d], (a.toNat - 0xF0) * 262144 + (b.toNat - 0x80) * 4096 +
              (c.toNat - 0x80) * 64 + (d.toNat - 0x80), bs, ⟨hd, rfl⟩, rfl⟩
          else .error ⟨off + 3, .invalidContinuation⟩

/-- A permitted three-byte row admits its second byte. -/
theorem secondOk_three {a b c : UInt8} (h : Utf8.Three a b c) : secondOk a b = true := by
  simp only [Utf8.three_iff] at h
  simp [secondOk, Borrow.cont, Bool.and_eq_true, Bool.or_eq_true]
  omega

/-- A permitted four-byte row admits its second byte. -/
theorem secondOk_four {a b c d : UInt8} (h : Utf8.Four a b c d) : secondOk a b = true := by
  simp only [Utf8.four_iff] at h
  simp [secondOk, Borrow.cont, Bool.and_eq_true, Bool.or_eq_true]
  omega

/-- A declarative encoding makes the scalar step succeed with that value and suffix. -/
theorem decodeStep_complete {c : Nat} {chunk bs : List UInt8}
    (h : Utf8.Encodes c chunk) (off : Nat) :
    ∃ s, decodeStep off (chunk ++ bs) = .ok s ∧ s.value = c ∧ s.rest = bs := by
  match chunk with
  | [] => exact False.elim h
  | [a] =>
    change Utf8.One a ∧ c = _ at h
    obtain ⟨hr, he⟩ := h
    subst c
    refine ⟨⟨[a], a.toNat, bs, ⟨hr, rfl⟩, rfl⟩, ?_, rfl, rfl⟩
    simp only [List.cons_append, List.nil_append, decodeStep, hr, ↓reduceDIte]
  | [a,b] =>
    change Utf8.Two a b ∧ c = _ at h
    obtain ⟨hr, he⟩ := h
    subst c
    have h1 : ¬ Utf8.One a := by
      have hh := (Utf8.two_iff a b).mp hr
      rw [Utf8.one_iff]; omega
    have hl : ¬ (a.toNat < 0xC2 ∨ 0xF4 < a.toNat) := by
      have hh := (Utf8.two_iff a b).mp hr
      omega
    refine ⟨⟨[a,b], (a.toNat - 0xC0) * 64 + (b.toNat - 0x80), bs, ⟨hr, rfl⟩, rfl⟩, ?_, rfl, rfl⟩
    simp only [List.cons_append, List.nil_append, decodeStep, hr, h1, hl, ↓reduceDIte, ↓reduceIte]
  | [a,b,d] =>
    change Utf8.Three a b d ∧ c = _ at h
    obtain ⟨hr, he⟩ := h
    subst c
    have h1 : ¬ Utf8.One a := by
      have hh := (Utf8.three_iff a b d).mp hr
      rw [Utf8.one_iff]; omega
    have h2 : ¬ Utf8.Two a b := by
      have hh := (Utf8.three_iff a b d).mp hr
      rw [Utf8.two_iff]; omega
    have hl : ¬ (a.toNat < 0xC2 ∨ 0xF4 < a.toNat) := by
      have hh := (Utf8.three_iff a b d).mp hr
      omega
    have hs := secondOk_three hr
    have hm : ¬ (a.toNat < 0xE0 ∨ (!secondOk a b) = true) := by
      have hh := (Utf8.three_iff a b d).mp hr
      simp only [hs, Bool.not_true, Bool.false_eq_true, or_false]
      omega
    refine ⟨⟨[a,b,d], (a.toNat - 0xE0) * 4096 + (b.toNat - 0x80) * 64 + (d.toNat - 0x80), bs, ⟨hr, rfl⟩, rfl⟩, ?_, rfl, rfl⟩
    simp only [List.cons_append, List.nil_append, decodeStep, hr, h1, h2, hl, hm, ↓reduceDIte, ↓reduceIte]
  | [a,b,d,e] =>
    change Utf8.Four a b d e ∧ c = _ at h
    obtain ⟨hr, he⟩ := h
    subst c
    have h1 : ¬ Utf8.One a := by
      have hh := (Utf8.four_iff a b d e).mp hr
      rw [Utf8.one_iff]; omega
    have h2 : ¬ Utf8.Two a b := by
      have hh := (Utf8.four_iff a b d e).mp hr
      rw [Utf8.two_iff]; omega
    have h3 : ¬ Utf8.Three a b d := by
      have hh := (Utf8.four_iff a b d e).mp hr
      rw [Utf8.three_iff]; omega
    have hl : ¬ (a.toNat < 0xC2 ∨ 0xF4 < a.toNat) := by
      have hh := (Utf8.four_iff a b d e).mp hr
      omega
    have hs := secondOk_four hr
    have hm : ¬ (a.toNat < 0xE0 ∨ (!secondOk a b) = true) := by
      have hh := (Utf8.four_iff a b d e).mp hr
      simp only [hs, Bool.not_true, Bool.false_eq_true, or_false]
      omega
    have ht : ¬ (a.toNat < 0xF0 ∨ (!Borrow.cont d.toNat) = true) := by
      have hh := (Utf8.four_iff a b d e).mp hr
      simp [Borrow.cont]
      omega
    refine ⟨⟨[a,b,d,e], (a.toNat - 0xF0) * 262144 + (b.toNat - 0x80) * 4096 + (d.toNat - 0x80) * 64 + (e.toNat - 0x80), bs, ⟨hr, rfl⟩, rfl⟩, ?_, rfl, rfl⟩
    simp only [List.cons_append, List.nil_append, decodeStep, hr, h1, h2, h3, hl, hm, ht, ↓reduceDIte, ↓reduceIte]
  | _ :: _ :: _ :: _ :: _ :: _ => exact False.elim h

/-- An error from a scalar step has exactly the declarative first-failure offset. -/
theorem decodeStep_error_first {off : Nat} {input : List UInt8} {e : DecodeError}
    (h : decodeStep off input = .error e) :
    ∃ k, ScalarFailure input k ∧ e.offset = off + k := by
  unfold decodeStep at h
  split at h
  · cases h
    exact ⟨0, scalarFailure_nil, by simp⟩
  · rename_i a bs
    split at h
    · cases h
    · rename_i ha
      split at h
      · rename_i bad
        cases h
        refine ⟨0, scalarFailure_byte (by simp) scalarPrefix_nil (by rintro ⟨_, hf⟩; exact hf) ?_, by simp⟩
        simp only [List.take_succ_cons, List.take_zero, scalarPrefix_one]
        rw [Utf8.one_iff] at ha
        omega
      · rename_i lead
        split at h
        · cases h
          refine ⟨1, ?_, rfl⟩
          apply scalarFailure_eof
          · rw [scalarPrefix_one, Utf8.one_iff] at *; omega
          · rintro ⟨v, hv⟩; exact ha hv.1
        · rename_i b bs
          split at h
          · cases h
          · rename_i hb
            split at h
            · rename_i bad
              cases h
              refine ⟨1, scalarFailure_byte (by simp) ?_ (by
                simp only [List.take_succ_cons, List.take_zero]
                rintro ⟨_, hf⟩; exact ha hf.1) ?_, rfl⟩
              · simp only [List.take_succ_cons, List.take_zero, scalarPrefix_one]
                rw [Utf8.one_iff] at ha
                omega
              · simp only [List.take_succ_cons, List.take_zero, scalarPrefix_two]
                simp only [Utf8.two_iff, Utf8.three_iff, Utf8.four_iff] at *
                simp [secondOk, Borrow.cont] at bad
                have : (0x80 : UInt8).toNat = 128 := rfl
                omega
            · rename_i second
              split at h
              · cases h
                refine ⟨2, ?_, rfl⟩
                apply scalarFailure_eof
                · rw [scalarPrefix_two]
                  simp only [Utf8.two_iff, Utf8.three_iff, Utf8.four_iff] at *
                  simp [secondOk, Borrow.cont] at second
                  have : (0x80 : UInt8).toNat = 128 := rfl
                  omega
                · rintro ⟨v, hv⟩; exact hb hv.1
              · rename_i c bs
                split at h
                · cases h
                · rename_i hc
                  split at h
                  · rename_i bad
                    cases h
                    refine ⟨2, scalarFailure_byte (by simp) ?_ (by
                simp only [List.take_succ_cons, List.take_zero]
                rintro ⟨_, hf⟩; exact hb hf.1) ?_, rfl⟩
                    · simp only [List.take_succ_cons, List.take_zero, scalarPrefix_two]
                      simp only [Utf8.two_iff, Utf8.three_iff, Utf8.four_iff] at *
                      simp [secondOk, Borrow.cont] at second
                      have : (0x80 : UInt8).toNat = 128 := rfl
                      omega
                    · simp only [List.take_succ_cons, List.take_zero, scalarPrefix_three]
                      simp only [Utf8.three_iff, Utf8.four_iff] at *
                      simp [Borrow.cont] at bad
                      omega
                  · rename_i third
                    split at h
                    · cases h
                      refine ⟨3, ?_, rfl⟩
                      apply scalarFailure_eof
                      · rw [scalarPrefix_three]
                        simp only [Utf8.three_iff, Utf8.four_iff] at *
                        simp [secondOk, Borrow.cont] at second
                        simp [Borrow.cont] at third
                        have : (0x80 : UInt8).toNat = 128 := rfl
                        omega
                      · rintro ⟨v, hv⟩; exact hc hv.1
                    · rename_i d bs
                      split at h
                      · cases h
                      · rename_i hd
                        cases h
                        refine ⟨3, scalarFailure_byte (by simp) ?_ (by
                simp only [List.take_succ_cons, List.take_zero]
                rintro ⟨_, hf⟩; exact hc hf.1) ?_, rfl⟩
                        · simp only [List.take_succ_cons, List.take_zero, scalarPrefix_three]
                          simp only [Utf8.three_iff, Utf8.four_iff] at *
                          simp [secondOk, Borrow.cont] at second
                          simp [Borrow.cont] at third
                          have : (0x80 : UInt8).toNat = 128 := rfl
                          omega
                        · simpa only [List.take_succ_cons, List.take_zero, scalarPrefix_four] using hd

/-- Common decoder/source driver. The accumulator makes recursion tail recursive;
source refusals happen before the recursive call, as do scalar-step errors. -/
private def decodeLoopSpec (source : Bool) (off : Nat) (input : List UInt8) (acc : List Nat) :
    Except DecodeError (List Nat) :=
  match _hinput : input with
  | [] => .ok acc.reverse
  | _ :: _ =>
    match decodeStep off input with
    | .error e => .error e
    | .ok s =>
      if source && s.value == 0 then .error ⟨off, .nul⟩
      else if source && s.value == 0xFEFF then .error ⟨off, .bom⟩
      else decodeLoopSpec source (off + s.chunk.length) s.rest (s.value :: acc)
termination_by input.length
decreasing_by simpa only [_hinput] using s.shorter

/-- Each successful scalar consumes at least one byte, so one unit of fuel per byte suffices. -/
def decodeFuel (source : Bool) :
    Nat → Nat → List UInt8 → List Nat → Except DecodeError (List Nat)
  | _, _, [], acc => .ok acc.reverse
  | 0, off, _ :: _, _ => .error ⟨off, .truncated⟩
  | fuel + 1, off, a :: bs, acc =>
    match decodeStep off (a :: bs) with
    | .error e => .error e
    | .ok s =>
      if source && s.value == 0 then .error ⟨off, .nul⟩
      else if source && s.value == 0xFEFF then .error ⟨off, .bom⟩
      else decodeFuel source fuel (off + s.chunk.length) s.rest (s.value :: acc)

/-- Decode by structural recursion so concrete source checks reduce in the kernel. -/
def decodeLoop (source : Bool) (off : Nat) (input : List UInt8) (acc : List Nat) :
    Except DecodeError (List Nat) :=
  decodeFuel source input.length off input acc

private theorem decodeFuel_suffices (source : Bool) (fuel off : Nat)
    (input : List UInt8) (acc : List Nat) (bound : input.length ≤ fuel) :
    decodeFuel source fuel off input acc = decodeLoopSpec source off input acc := by
  induction fuel generalizing off input acc with
  | zero =>
    have h : input = [] := List.length_eq_zero_iff.mp (by omega)
    subst input
    rw [decodeLoopSpec.eq_def]
    rfl
  | succ fuel ih =>
    rw [decodeLoopSpec.eq_def]
    cases input with
    | nil => rfl
    | cons a bs =>
      cases h : decodeStep off (a :: bs) with
      | error e => simp [decodeFuel, h]
      | ok step =>
        simp only [decodeFuel, h]
        split
        · rfl
        · split
          · rfl
          · apply ih
            have := step.shorter
            omega

private theorem decodeLoop_eq_spec (source : Bool) (off : Nat) (input : List UInt8)
    (acc : List Nat) : decodeLoop source off input acc = decodeLoopSpec source off input acc :=
  decodeFuel_suffices source input.length off input acc (Nat.le_refl _)

/-- Decode UTF-8 from a byte offset. -/
def decodeAt (off : Nat) (bs : List UInt8) : Except DecodeError (List Nat) :=
  decodeLoop false off bs []
/-- Decode from byte zero. -/
def decodeUtf8 (bs : List UInt8) : Except DecodeError (List Nat) := decodeAt 0 bs
/-- Check source restrictions while decoding, short circuiting at the first refusal. -/
def sourceAt (off : Nat) (bs : List UInt8) : Except DecodeError (List Nat) :=
  decodeLoop true off bs []
/-- Source checking from byte zero. Item 30 excludes raw NUL and U+FEFF everywhere;
Q4.2 concerns static text values, which can contain NUL via the `\0` escape. -/
def checkSource (bs : List UInt8) : Except DecodeError (List Nat) := sourceAt 0 bs

/-- The source flag adds exactly the raw-source scalar restrictions of item 30. -/
def Allowed (source : Bool) (cs : List Nat) : Prop :=
  ∀ c ∈ cs, source = true → c ≠ 0 ∧ c ≠ 0xFEFF

/-- Loop success decomposes into the accumulated prefix and a valid remaining decoding. -/
theorem decodeLoop_sound (source : Bool) (off : Nat) (input : List UInt8)
    (acc out : List Nat) (h : decodeLoop source off input acc = .ok out) :
    ∃ cs, Utf8.Decodes input cs ∧ Allowed source cs ∧ out = acc.reverse ++ cs := by
  rw [decodeLoop_eq_spec] at h
  induction off, input, acc using decodeLoopSpec.induct source generalizing out with
  | case1 off acc =>
    rw [decodeLoopSpec.eq_def] at h
    exact ⟨[], .nil, by simp [Allowed], by simpa using (Except.ok.inj h).symm⟩
  | case2 off acc a bs e he =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [he] at h
    cases h
  | case3 off acc a bs s hs hn =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [hs, hn, ↓reduceIte] at h
    cases h
  | case4 off acc a bs s hs hn hb =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [hs, hn, hb, Bool.false_eq_true, ↓reduceIte] at h
    cases h
  | case5 off acc a bs s hs hn hb ih =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [hs, hn, hb, Bool.false_eq_true, ↓reduceIte] at h
    obtain ⟨cs, hd, good, hout⟩ := ih out h
    refine ⟨s.value :: cs, ?_, ?_, ?_⟩
    · exact Eq.mpr (congrArg (fun bytes => Utf8.Decodes bytes (s.value :: cs)) s.split)
        (.cons s.encodes hd)
    · intro c hc hsrc
      rcases List.mem_cons.mp hc with he | ht
      · subst c
        simp only [hsrc, Bool.true_and, beq_iff_eq] at hn hb
        exact ⟨hn, hb⟩
      · exact good c ht hsrc
    · simpa only [List.reverse_cons, List.append_assoc, List.singleton_append] using hout

/-- A declarative decoding is accepted by the loop with exactly its accumulated prefix. -/
theorem decodeLoop_complete {input : List UInt8} {cs : List Nat}
    (h : Utf8.Decodes input cs) (source : Bool) (good : Allowed source cs)
    (off : Nat) (acc : List Nat) :
    decodeLoop source off input acc = .ok (acc.reverse ++ cs) := by
  rw [decodeLoop_eq_spec]
  induction h generalizing off acc with
  | nil => simp only [decodeLoopSpec, List.append_nil]
  | @cons c chunk bs cs enc tail ih =>
    obtain ⟨s, hs, hv, hr⟩ := decodeStep_complete (bs := bs) enc off
    have hn : chunk ++ bs ≠ [] := by
      intro he
      exact encodes_nonempty enc (List.append_eq_nil_iff.mp he).1
    have gn := good c (by simp)
    have gt : Allowed source cs := fun x hx => good x (by simp [hx])
    rw [decodeLoopSpec.eq_def]
    split
    · contradiction
    · rw [hs]
      have h0 : ¬ (source && c == 0) = true := by
        simp only [Bool.and_eq_true, beq_iff_eq]
        rintro ⟨ht, he⟩
        exact (gn ht).1 he
      have hB : ¬ (source && c == 0xFEFF) = true := by
        simp only [Bool.and_eq_true, beq_iff_eq]
        rintro ⟨ht, he⟩
        exact (gn ht).2 he
      simp only [hr, hv, h0, hB, Bool.false_eq_true, ↓reduceIte]
      simpa only [List.reverse_cons, List.append_assoc, List.singleton_append] using
        ih gt (off + s.chunk.length) (c :: acc)

/-- Every success satisfies the independent decoding judgment. -/
theorem decodeAt_sound (bs : List UInt8) (off : Nat) (cs : List Nat)
    (h : decodeAt off bs = .ok cs) : Utf8.Decodes bs cs := by
  obtain ⟨ds, hd, _, he⟩ := decodeLoop_sound false off bs [] cs h
  simpa using he ▸ hd

/-- Every declarative decoding is accepted at any starting offset. -/
theorem decodeAt_complete {bs : List UInt8} {cs : List Nat} (h : Utf8.Decodes bs cs)
    (off : Nat) : decodeAt off bs = .ok cs :=
  decodeLoop_complete h false (by simp [Allowed]) off []

/-- Successful decoding is sound. -/
theorem decodeUtf8_sound {bs : List UInt8} {cs : List Nat}
    (h : decodeUtf8 bs = .ok cs) : Utf8.Decodes bs cs := decodeAt_sound bs 0 cs h

/-- Every declarative decoding is returned by the decoder. -/
theorem decodeUtf8_complete {bs : List UInt8} {cs : List Nat}
    (h : Utf8.Decodes bs cs) : decodeUtf8 bs = .ok cs := decodeAt_complete h 0

/-- Successful source checking is exactly decoding with item 30's restrictions. -/
theorem sourceAt_iff (off : Nat) (bs : List UInt8) (cs : List Nat) :
    sourceAt off bs = .ok cs ↔
      decodeAt off bs = .ok cs ∧ ∀ c ∈ cs, c ≠ 0 ∧ c ≠ 0xFEFF := by
  constructor
  · intro h
    obtain ⟨ds, hd, good, he⟩ := decodeLoop_sound true off bs [] cs h
    simp only [List.reverse_nil, List.nil_append] at he
    subst ds
    exact ⟨decodeAt_complete hd off, fun c hc => good c hc rfl⟩
  · rintro ⟨hd, good⟩
    exact decodeLoop_complete (decodeAt_sound bs off cs hd) true
      (fun c hc _ => good c hc) off []

/-- A successful source check has the stated scalars and satisfies `SourceOk`. -/
theorem checkSource_sound {bs : List UInt8} {cs : List Nat}
    (h : checkSource bs = .ok cs) :
    Utf8.Decodes bs cs ∧ (∀ c ∈ cs, c ≠ 0 ∧ c ≠ 0xFEFF) ∧ SourceOk bs := by
  obtain ⟨hd, hs⟩ := (sourceAt_iff 0 bs cs).mp h
  have dec := decodeUtf8_sound hd
  exact ⟨dec, hs, cs, dec, hs⟩

/-- Every source-valid decoding is returned with exactly its scalars. -/
theorem checkSource_complete {bs : List UInt8} {cs : List Nat}
    (hd : Utf8.Decodes bs cs) (hs : ∀ c ∈ cs, c ≠ 0 ∧ c ≠ 0xFEFF) :
    checkSource bs = .ok cs :=
  (sourceAt_iff 0 bs cs).mpr ⟨decodeUtf8_complete hd, hs⟩

/-- Successful decoding is exactly the declarative relation. -/
theorem decode_ok_iff {bs : List UInt8} {cs : List Nat} :
    decodeUtf8 bs = .ok cs ↔ Utf8.Decodes bs cs :=
  ⟨decodeUtf8_sound, decodeUtf8_complete⟩

/-- Refusal rules out every declarative decoding. -/
theorem decode_error_not_decodes {bs : List UInt8} {e : DecodeError}
    (h : decodeUtf8 bs = .error e) : ∀ cs, ¬ Utf8.Decodes bs cs := by
  intro cs hd
  have hs := decodeUtf8_complete hd
  rw [h] at hs
  cases hs

/-- UTF-8 loop errors report the first declarative failure, independent of the accumulator. -/
theorem decodeLoop_error_first (off : Nat) (input : List UInt8) (acc : List Nat)
    {e : DecodeError} (h : decodeLoop false off input acc = .error e) :
    ∃ k, FirstError input k ∧ e.offset = off + k := by
  rw [decodeLoop_eq_spec] at h
  induction off, input, acc using decodeLoopSpec.induct false with
  | case1 off acc => rw [decodeLoopSpec.eq_def] at h; cases h
  | case2 off acc a bs e' he =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [he] at h
    cases h
    obtain ⟨k, hf, hk⟩ := decodeStep_error_first he
    exact ⟨k, firstError_here hf (by simp), hk⟩
  | case3 off acc a bs s hs hn => simp at hn
  | case4 off acc a bs s hs hn hb => simp at hb
  | case5 off acc a bs s hs hn hb ih =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [hs, Bool.false_and, Bool.false_eq_true, ↓reduceIte] at h
    obtain ⟨k, hf, hk⟩ := ih h
    refine ⟨s.chunk.length + k, ?_, by omega⟩
    exact Eq.mpr (congrArg (fun bytes => FirstError bytes (s.chunk.length + k)) s.split)
      (firstError_cons s.encodes hf)

/-- Decoder errors return exactly the first byte with no well-formed scalar continuation,
or EOF for an unfinished scalar; previously completed scalars form a valid prefix. -/
theorem decode_error_first {bs : List UInt8} {e : DecodeError}
    (h : decodeUtf8 bs = .error e) : FirstError bs e.offset := by
  obtain ⟨k, hf, hk⟩ := decodeLoop_error_first 0 bs [] h
  simp only [Nat.zero_add] at hk
  exact hk ▸ hf

/-- Once decoding refuses, its offset is exactly the unique declarative first error. -/
theorem decode_error_offset_iff {bs : List UInt8} {e : DecodeError} {k : Nat}
    (h : decodeUtf8 bs = .error e) : FirstError bs k ↔ e.offset = k := by
  have hf := decode_error_first h
  constructor
  · exact firstError_unique hf
  · intro he; exact he ▸ hf

/-- Every declarative first error is returned, at exactly its stated offset. -/
theorem decode_error_complete {bs : List UInt8} {k : Nat} (hf : FirstError bs k) :
    ∃ e, decodeUtf8 bs = .error e ∧ e.offset = k := by
  cases he : decodeUtf8 bs with
  | ok cs => exact False.elim (firstError_not_decodes hf cs (decodeUtf8_sound he))
  | error e => exact ⟨e, rfl, firstError_unique (decode_error_first he) hf⟩

/-- Decoder failure, including its offset, is exactly the declarative first error. -/
theorem decode_error_iff {bs : List UInt8} {k : Nat} :
    (∃ e, decodeUtf8 bs = .error e ∧ e.offset = k) ↔ FirstError bs k := by
  constructor
  · rintro ⟨e, he, hk⟩
    exact hk ▸ decode_error_first he
  · exact decode_error_complete

/-- Source loop errors stop at the first invalid or forbidden scalar. -/
theorem sourceLoop_error_first (off : Nat) (input : List UInt8) (acc : List Nat)
    {e : DecodeError} (h : decodeLoop true off input acc = .error e) :
    ∃ k, SourceFailure input k ∧ e.offset = off + k := by
  rw [decodeLoop_eq_spec] at h
  induction off, input, acc using decodeLoopSpec.induct true with
  | case1 off acc => rw [decodeLoopSpec.eq_def] at h; cases h
  | case2 off acc a bs e' he =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [he] at h
    cases h
    obtain ⟨k, hf, hk⟩ := decodeStep_error_first he
    exact ⟨k, .utf8 (by simp) hf, hk⟩
  | case3 off acc a bs s hs hn =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [hs, hn, ↓reduceIte] at h
    cases h
    have hv : s.value = 0 := by simpa using hn
    refine ⟨0, ?_, by simp⟩
    exact Eq.mpr (congrArg (fun bytes => SourceFailure bytes 0) s.split)
      (.nul (hv ▸ s.encodes))
  | case4 off acc a bs s hs hn hb =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [hs, hn, hb, Bool.false_eq_true, ↓reduceIte] at h
    cases h
    have hv : s.value = 0xFEFF := by simpa using hb
    refine ⟨0, ?_, by simp⟩
    exact Eq.mpr (congrArg (fun bytes => SourceFailure bytes 0) s.split)
      (.bom (hv ▸ s.encodes))
  | case5 off acc a bs s hs hn hb ih =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [hs, hn, hb, Bool.false_eq_true, ↓reduceIte] at h
    obtain ⟨k, hf, hk⟩ := ih h
    have h0 : s.value ≠ 0 := by simpa using hn
    have hB : s.value ≠ 0xFEFF := by simpa using hb
    refine ⟨s.chunk.length + k, ?_, by omega⟩
    exact Eq.mpr (congrArg (fun bytes => SourceFailure bytes (s.chunk.length + k)) s.split)
      (.cons s.encodes h0 hB hf)

/-- Source checking reports the first source failure, with scalar-start NUL/BOM offsets. -/
theorem checkSource_error_first {bs : List UInt8} {e : DecodeError}
    (h : checkSource bs = .error e) : SourceFailure bs e.offset := by
  obtain ⟨k, hf, hk⟩ := sourceLoop_error_first 0 bs [] h
  simp only [Nat.zero_add] at hk
  exact hk ▸ hf

/-- A byte-order mark (U+FEFF, the bytes `EF BB BF`) stands at byte `offset`, after whole scalars. -/
def MarkAt (bytes : List UInt8) (offset : Nat) : Prop :=
  (∃ cs, Utf8.Decodes (bytes.take offset) cs) ∧ (bytes.drop offset).take 3 = [0xEF, 0xBB, 0xBF]

private theorem mark_encodes : Utf8.Encodes 0xFEFF [0xEF, 0xBB, 0xBF] := by
  refine ⟨?_, by decide⟩
  rw [Utf8.three_iff]
  decide

private theorem encodes_mark {chunk : List UInt8} (enc : Utf8.Encodes 0xFEFF chunk) :
    chunk = [0xEF, 0xBB, 0xBF] := by
  match chunk, enc with
  | [a], ⟨one, value⟩ =>
    rw [Utf8.one_iff] at one
    omega
  | [a, b], ⟨two, value⟩ =>
    rw [Utf8.two_iff] at two
    omega
  | [a, b, c], ⟨three, value⟩ =>
    rw [Utf8.three_iff] at three
    have ha : a = 0xEF := UInt8.toNat_inj.mp (show a.toNat = 239 by omega)
    have hb : b = 0xBB := UInt8.toNat_inj.mp (show b.toNat = 187 by omega)
    have hc : c = 0xBF := UInt8.toNat_inj.mp (show c.toNat = 191 by omega)
    rw [ha, hb, hc]
  | [a, b, c, d], ⟨four, value⟩ =>
    rw [Utf8.four_iff] at four
    omega

private theorem markAt_zero {input : List UInt8} (mark : MarkAt input 0) :
    ∃ rest, input = [0xEF, 0xBB, 0xBF] ++ rest :=
  ⟨input.drop 3, by rw [← mark.2, List.drop_zero, List.take_append_drop]⟩

private theorem markAt_cons {c : Nat} {chunk rest : List UInt8} {k : Nat} (enc : Utf8.Encodes c chunk) :
    MarkAt (chunk ++ rest) (chunk.length + k) ↔ MarkAt rest k := by
  unfold MarkAt
  rw [List.take_length_add_append, List.drop_length_add_append]
  refine and_congr_left fun _ => ⟨fun ⟨_, decodes⟩ => ?_, fun ⟨_, decodes⟩ => ⟨_, .cons enc decodes⟩⟩
  obtain ⟨_, -, tail⟩ := decodes_head_inv enc decodes
  exact ⟨_, tail⟩

private theorem scalarFailure_not_mark {input : List UInt8} {k : Nat} (failed : ScalarFailure input k) :
    ¬ MarkAt input k := by
  rintro ⟨⟨cs, decodes⟩, mark⟩
  generalize taken : input.take k = before at decodes
  cases decodes with
  | nil =>
    rcases List.take_eq_nil_iff.mp taken with zero | empty
    · subst zero
      obtain ⟨rest, same⟩ := markAt_zero ⟨⟨[], .nil⟩, mark⟩
      exact scalarFailure_no_head mark_encodes (same ▸ failed)
    · subst empty
      simp at mark
  | cons enc _ => exact scalarPrefix_unfinished_no_head (failed.1 k (Nat.le_refl _)) failed.2.1 enc taken

private theorem decodeStep_error_reason {off : Nat} {input : List UInt8} {e : DecodeError}
    (h : decodeStep off input = .error e) : e.reason ≠ .bom := by
  unfold decodeStep at h
  repeat' split at h
  all_goals cases h
  all_goals simp only [leadReason, secondReason, ne_eq]
  all_goals repeat' split
  all_goals simp

/-- The source check reports the reason `bom` exactly when a byte-order mark stands where it
stops. -/
private theorem sourceLoop_error_mark (off : Nat) (input : List UInt8) (acc : List Nat)
    {e : DecodeError} (h : decodeLoop true off input acc = .error e) :
    ∃ k, e.offset = off + k ∧ (e.reason = .bom ↔ MarkAt input k) := by
  rw [decodeLoop_eq_spec] at h
  induction off, input, acc using decodeLoopSpec.induct true with
  | case1 off acc => rw [decodeLoopSpec.eq_def] at h; cases h
  | case2 off acc a bs e' he =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [he] at h
    cases h
    obtain ⟨k, failed, same⟩ := decodeStep_error_first he
    exact ⟨k, same, fun bom => (decodeStep_error_reason he bom).elim,
      fun mark => (scalarFailure_not_mark failed mark).elim⟩
  | case3 off acc a bs s hs hn =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [hs, hn, ↓reduceIte] at h
    cases h
    have zero : s.value = 0 := by simpa using hn
    refine ⟨0, by simp, nofun, fun mark => ?_⟩
    obtain ⟨rest, same⟩ := markAt_zero mark
    have value := (encodes_step_unique s.encodes mark_encodes (s.split.symm.trans same)).1
    rw [zero] at value
    cases value
  | case4 off acc a bs s hs hn hb =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [hs, hn, hb, Bool.false_eq_true, ↓reduceIte] at h
    cases h
    have bom : s.value = 0xFEFF := by simpa using hb
    refine ⟨0, by simp, fun _ => ⟨⟨[], .nil⟩, ?_⟩, fun _ => rfl⟩
    have chunk := encodes_mark (bom ▸ s.encodes)
    refine (congrArg (fun bytes => (bytes.drop 0).take 3) s.split).trans ?_
    rw [chunk]
    rfl
  | case5 off acc a bs s hs hn hb ih =>
    rw [decodeLoopSpec.eq_def] at h
    simp only [hs, hn, hb, Bool.false_eq_true, ↓reduceIte] at h
    obtain ⟨k, same, mark⟩ := ih h
    refine ⟨s.chunk.length + k, by omega, mark.trans ?_⟩
    rw [← markAt_cons (rest := s.rest) s.encodes]
    exact iff_of_eq (congrArg (MarkAt · (s.chunk.length + k)) s.split.symm)

theorem checkSource_error_mark {bs : List UInt8} {e : DecodeError} (h : checkSource bs = .error e) :
    e.reason = .bom ↔ MarkAt bs e.offset := by
  obtain ⟨k, same, mark⟩ := sourceLoop_error_mark 0 bs [] h
  simp only [Nat.zero_add] at same
  exact same ▸ mark

/-- A refused source has no permitted declarative decoding. -/
theorem checkSource_error_not_sourceOk {bs : List UInt8} {e : DecodeError}
    (h : checkSource bs = .error e) : ¬ SourceOk bs := by
  rintro ⟨cs, hd, good⟩
  have hs := checkSource_complete hd good
  rw [h] at hs
  cases hs

/-- Successful source checking is exactly source-valid value decoding. -/
theorem checkSource_ok_iff {bs : List UInt8} {cs : List Nat} :
    checkSource bs = .ok cs ↔ Utf8.Decodes bs cs ∧ ∀ c ∈ cs, c ≠ 0 ∧ c ≠ 0xFEFF := by
  constructor
  · intro h; exact ⟨(checkSource_sound h).1, (checkSource_sound h).2.1⟩
  · rintro ⟨hd, good⟩; exact checkSource_complete hd good

/-- A source error's offset is exactly the unique declarative source failure. -/
theorem checkSource_error_offset_iff {bs : List UInt8} {e : DecodeError} {k : Nat}
    (h : checkSource bs = .error e) : SourceFailure bs k ↔ e.offset = k := by
  have hf := checkSource_error_first h
  constructor
  · exact sourceFailure_unique hf
  · intro he; exact he ▸ hf

/-- Every declarative source failure is returned at its exact offset. -/
theorem checkSource_error_complete {bs : List UInt8} {k : Nat} (hf : SourceFailure bs k) :
    ∃ e, checkSource bs = .error e ∧ e.offset = k := by
  cases he : checkSource bs with
  | ok cs => exact False.elim (sourceFailure_not_sourceOk hf (checkSource_sound he).2.2)
  | error e => exact ⟨e, rfl, sourceFailure_unique (checkSource_error_first he) hf⟩

/-- Source refusal, including its offset, is exactly the declarative first source failure. -/
theorem checkSource_error_iff {bs : List UInt8} {k : Nat} :
    (∃ e, checkSource bs = .error e ∧ e.offset = k) ↔ SourceFailure bs k := by
  constructor
  · rintro ⟨e, he, hk⟩; exact hk ▸ checkSource_error_first he
  · exact checkSource_error_complete

/-- Test the settled ASCII identifier-start predicate. -/
def identStart? (c : Nat) : Bool := decide (IdentStart c)

/-- Test the settled ASCII identifier-continuation predicate. -/
def identContinue? (c : Nat) : Bool := decide (IdentContinue c)

/-- The start test agrees with the declarative predicate. -/
theorem identStart?_iff (c : Nat) : identStart? c = true ↔ IdentStart c := by
  simp [identStart?]

/-- The continuation test agrees with the declarative predicate. -/
theorem identContinue?_iff (c : Nat) : identContinue? c = true ↔ IdentContinue c := by
  simp [identContinue?]

/-- Test exactly the four settled whitespace scalars. -/
def whitespace? (c : Nat) : Bool := decide (Whitespace c)

/-- The whitespace test agrees with the declarative predicate. -/
theorem whitespace?_iff (c : Nat) : whitespace? c = true ↔ Whitespace c := by
  simp [whitespace?]

/-- Internal comment refusals; constructor names are not user-visible diagnostics. -/
inductive CommentError where
  | rawForbidden (c : Nat)
  deriving DecidableEq, Repr

/-- Skip a comment body, retaining its first LF or CR. Tail recursive, with raw refusals. -/
def scanLine : List Nat → Except CommentError (List Nat)
  | [] => .ok []
  | c :: cs =>
    if c = 10 ∨ c = 13 then .ok (c :: cs)
    else if CommentRaw c then scanLine cs else .error (.rawForbidden c)

/-- Skip a line comment only when its two opening slashes are present. -/
def lineComment : List Nat → Except CommentError (Option (List Nat))
  | 47 :: 47 :: cs =>
    match scanLine cs with
    | .ok rest => .ok (some rest)
    | .error e => .error e
  | _ => .ok none

/-- A successful body scan satisfies the declarative stopping and raw-scalar rules. -/
theorem scanLine_sound {cs out : List Nat}
    (h : scanLine cs = .ok out) : CommentBody cs out := by
  induction cs generalizing out with
  | nil => cases Except.ok.inj h; exact .eof
  | cons c cs ih =>
    by_cases hl : c = 10
    · subst c
      simp only [scanLine, true_or, ↓reduceIte] at h
      cases Except.ok.inj h
      exact .lf cs
    · by_cases hr : c = 13
      · subst c
        simp only [scanLine, hl, false_or, ↓reduceIte] at h
        cases Except.ok.inj h
        exact .cr cs
      · by_cases hc : CommentRaw c
        · simp only [scanLine, hl, hr, hc, ↓reduceIte] at h
          exact .cons hl hr hc (ih h)
        · simp [scanLine, hl, hr, hc] at h

/-- Every declarative body suffix is returned successfully. -/
theorem scanLine_complete {cs rest : List Nat} (h : CommentBody cs rest) :
    scanLine cs = .ok rest := by
  induction h with
  | eof => rfl
  | lf rest => simp [scanLine]
  | cr rest => simp [scanLine]
  | cons hl hr hc _ ih => simp [scanLine, hl, hr, hc, ih]

/-- Successful line-comment scanning satisfies the independent judgment. -/
theorem lineComment_sound {cs out : List Nat}
    (h : lineComment cs = .ok (some out)) : LineComment cs out := by
  unfold lineComment at h
  split at h
  · rename_i input
    cases hscan : scanLine input with
    | error e => simp [hscan] at h
    | ok rest =>
      simp only [hscan, Except.ok.injEq, Option.some.injEq] at h
      cases h
      exact .intro (scanLine_sound hscan)
  · cases h

/-- Every declarative comment is recognized with the same suffix. -/
theorem lineComment_complete {cs out : List Nat}
    (h : LineComment cs out) : lineComment cs = .ok (some out) := by
  cases h with
  | intro hb => simp [lineComment, scanLine_complete hb]

/-- Successful comment skipping is exactly the declarative relation. -/
theorem lineComment_some_iff {cs out : List Nat} :
    lineComment cs = .ok (some out) ↔ LineComment cs out :=
  ⟨lineComment_sound, lineComment_complete⟩

/-- A non-comment result is exactly absence of an opening double slash.
Malformed comment bodies produce errors rather than a non-comment result. -/
theorem lineComment_none_iff {cs : List Nat} :
    lineComment cs = .ok none ↔ ∀ tail, cs ≠ 47 :: 47 :: tail := by
  unfold lineComment
  split
  · rename_i input
    cases scanLine input <;> simp
  · rename_i h
    simp only [true_iff]
    exact h

/-- A comment error is exactly an opening double slash with no valid body suffix. -/
theorem lineComment_error_iff {cs : List Nat} :
    (∃ e, lineComment cs = .error e) ↔
      ∃ body, cs = 47 :: 47 :: body ∧ ∀ out, ¬ CommentBody body out := by
  constructor
  · rintro ⟨e, he⟩
    unfold lineComment at he
    split at he
    · rename_i body
      refine ⟨body, rfl, ?_⟩
      intro out hb
      simp [scanLine_complete hb] at he
    · cases he
  · rintro ⟨body, rfl, hb⟩
    cases hs : scanLine body with
    | error e => exact ⟨e, by simp [lineComment, hs]⟩
    | ok out => exact (hb out (scanLine_sound hs)).elim

/-- A comment body's remainder is no longer than its input. -/
theorem commentBody_rest_length_le {input rest : List Nat}
    (h : CommentBody input rest) : rest.length ≤ input.length := by
  induction h with
  | eof => simp
  | lf rest => simp
  | cr rest => simp
  | cons _ _ _ _ ih => simp only [List.length_cons]; omega

/-- Scanning a line comment consumes at least its two slashes. -/
theorem lineComment_rest_length_lt {input rest : List Nat}
    (h : LineComment input rest) : rest.length < input.length := by
  cases h with
  | intro hb =>
    have hle := commentBody_rest_length_le hb
    simp only [List.length_cons]
    omega

/-- Structural tail-recursive scanner used with fuel at least the input length.
Comment errors propagate immediately; no discarded trivia prefix is constructed. -/
def skipTriviaAux : Nat → List Nat → Except CommentError (List Nat)
  | _, [] => .ok []
  | 0, cs => .ok cs
  | fuel + 1, c :: input =>
    if Whitespace c then skipTriviaAux fuel input
    else
      match lineComment (c :: input) with
      | .ok (some rest) => skipTriviaAux fuel rest
      | .ok none => .ok (c :: input)
      | .error e => .error e

/-- Skip a maximal run of whitespace scalars and valid line comments, returning its suffix. -/
def skipTrivia (cs : List Nat) : Except CommentError (List Nat) :=
  skipTriviaAux cs.length cs

/-- With enough fuel, a successful structural scan satisfies the maximal-trivia judgment. -/
theorem skipTriviaAux_sound {cs out : List Nat}
    (fuel : Nat) (hfuel : cs.length ≤ fuel) (h : skipTriviaAux fuel cs = .ok out) :
    Trivia cs out := by
  induction fuel generalizing cs out with
  | zero =>
    cases cs with
    | nil =>
      cases Except.ok.inj h
      exact .stop [] (by intro c cs h; cases h) (by intro cs h; cases h)
    | cons c input => simp at hfuel
  | succ fuel ih =>
    cases cs with
    | nil =>
      cases Except.ok.inj h
      exact .stop [] (by intro c cs h; cases h) (by intro cs h; cases h)
    | cons c input =>
      by_cases hw : Whitespace c
      · rw [skipTriviaAux.eq_def] at h
        simp only [hw, ↓reduceIte] at h
        exact .whitespace hw (ih (by simp only [List.length_cons] at hfuel; omega) h)
      · rw [skipTriviaAux.eq_def] at h
        simp only [hw, ↓reduceIte] at h
        cases hline : lineComment (c :: input) with
        | error e => simp [hline] at h
        | ok scanned =>
          cases scanned with
          | none =>
            simp only [hline] at h
            cases Except.ok.inj h
            apply Trivia.stop
            · intro d ds heq; cases heq; exact hw
            · exact lineComment_none_iff.mp hline
          | some rest =>
            simp only [hline] at h
            have hcomment := lineComment_sound hline
            apply Trivia.comment hcomment
            apply ih _ h
            have hlt := lineComment_rest_length_lt hcomment
            simp only [List.length_cons] at hfuel hlt
            omega

/-- With enough fuel, every declarative suffix is the structural scanner's result. -/
theorem skipTriviaAux_complete {cs out : List Nat}
    (h : Trivia cs out) (fuel : Nat) (hfuel : cs.length ≤ fuel) :
    skipTriviaAux fuel cs = .ok out := by
  induction h generalizing fuel with
  | stop rest hw hc =>
    cases rest with
    | nil => cases fuel <;> rfl
    | cons c input =>
      have hline : lineComment (c :: input) = .ok none :=
        lineComment_none_iff.mpr hc
      cases fuel with
      | zero => simp at hfuel
      | succ fuel =>
        rw [skipTriviaAux.eq_def]
        simp only [hw c input rfl, ↓reduceIte, hline]
  | whitespace hw _ ih =>
    cases fuel with
    | zero => simp at hfuel
    | succ fuel =>
      rw [skipTriviaAux.eq_def]
      simp only [hw, ↓reduceIte]
      exact ih fuel (by simp only [List.length_cons] at hfuel; omega)
  | comment hl _ ih =>
    cases hl with
    | intro hb =>
      cases fuel with
      | zero => simp at hfuel
      | succ fuel =>
        have hline := lineComment_complete (LineComment.intro hb)
        have hlt := lineComment_rest_length_lt (LineComment.intro hb)
        have hrec := ih fuel (by simp only [List.length_cons] at hfuel hlt; omega)
        rw [skipTriviaAux.eq_def]
        simp only [show ¬ Whitespace 47 from by decide, ↓reduceIte, hline]
        exact hrec

/-- A successful public trivia scan satisfies the independent maximal-trivia judgment. -/
theorem skipTrivia_sound {cs out : List Nat}
    (h : skipTrivia cs = .ok out) : Trivia cs out :=
  skipTriviaAux_sound cs.length (Nat.le_refl _) h

/-- Every declarative maximal-trivia suffix is the scanner's result. -/
theorem skipTrivia_complete {cs out : List Nat}
    (h : Trivia cs out) : skipTrivia cs = .ok out :=
  skipTriviaAux_complete h cs.length (Nat.le_refl _)

/-- Maximal-trivia suffixes are unique. -/
theorem trivia_unique {cs out₁ out₂ : List Nat}
    (h₁ : Trivia cs out₁) (h₂ : Trivia cs out₂) : out₁ = out₂ := by
  have h := (skipTrivia_complete h₁).symm.trans (skipTrivia_complete h₂)
  exact Except.ok.inj h

/-- Scan the longest identifier-continuation run. -/
def scanIdentBody : List Nat → List Nat × List Nat
  | [] => ([], [])
  | c :: cs =>
    if IdentContinue c then let (body, rest) := scanIdentBody cs; (c :: body, rest)
    else ([], c :: cs)

/-- Scan an ASCII identifier only when its first scalar is a settled start scalar. -/
def identifier : List Nat → Option (List Nat × List Nat)
  | [] => none
  | c :: cs =>
    if IdentStart c then
      let (body, rest) := scanIdentBody cs
      some (c :: body, rest)
    else none

/-- The continuation scanner satisfies the independent maximal-run judgment. -/
theorem scanIdentBody_sound (cs : List Nat) :
    IdentBody cs (scanIdentBody cs).1 (scanIdentBody cs).2 := by
  induction cs with
  | nil =>
    exact .stop [] (by intro c cs h; cases h)
  | cons c cs ih =>
    by_cases hc : IdentContinue c
    · simpa [scanIdentBody, hc] using IdentBody.cons hc ih
    · simpa [scanIdentBody, hc] using
        IdentBody.stop (c :: cs) (by intro d ds h; cases h; exact hc)

/-- Every declarative continuation decomposition is the scanner's result. -/
theorem scanIdentBody_complete {cs body rest : List Nat} (h : IdentBody cs body rest) :
    scanIdentBody cs = (body, rest) := by
  induction h with
  | stop rest hc =>
    cases rest with
    | nil => rfl
    | cons c cs => simp [scanIdentBody, hc c cs rfl]
  | cons hc _ ih => simp [scanIdentBody, hc, ih]

/-- Successful identifier scanning satisfies the independent judgment. -/
theorem identifier_sound {cs : List Nat} {out : List Nat × List Nat}
    (h : identifier cs = some out) : Identifier cs out := by
  cases cs with
  | nil => simp [identifier] at h
  | cons c cs =>
    by_cases hc : IdentStart c
    · simp only [identifier, hc, ↓reduceIte, Option.some.injEq] at h
      cases h
      exact .intro hc (scanIdentBody_sound cs)
    · simp [identifier, hc] at h

/-- Every declarative identifier is recognized with the same lexeme and remainder. -/
theorem identifier_complete {cs : List Nat} {out : List Nat × List Nat}
    (h : Identifier cs out) : identifier cs = some out := by
  cases h with
  | intro hc hb => simp [identifier, hc, scanIdentBody_complete hb]

/-- Identifier decompositions are unique. -/
theorem identifier_unique {cs : List Nat} {out₁ out₂ : List Nat × List Nat}
    (h₁ : Identifier cs out₁) (h₂ : Identifier cs out₂) : out₁ = out₂ := by
  have h := (identifier_complete h₁).symm.trans (identifier_complete h₂)
  exact Option.some.inj h

/-- Decode exactly the six settled string escapes. -/
def decodeEscape : Nat → Option Nat
  | 110 => some 10
  | 116 => some 9
  | 114 => some 13
  | 92 => some 92
  | 34 => some 34
  | 48 => some 0
  | _ => none

/-- Every scanner-approved string escape is in the declarative escape relation. -/
theorem decodeEscape_sound {escaped decoded : Nat} (h : decodeEscape escaped = some decoded) :
    StringEscape escaped decoded := by
  unfold decodeEscape at h
  split at h <;> simp_all [StringEscape]

/-- Every declarative string escape is decoded to its settled scalar. -/
theorem decodeEscape_complete {escaped decoded : Nat} (h : StringEscape escaped decoded) :
    decodeEscape escaped = some decoded := by
  rcases h with (⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩)
  all_goals rfl

export ConcreteSpec.StageInterface (StringError)

/-- Prepending a decoded scalar consumes one raw scalar or two escape scalars (`raw`).
On failure, shift the offending scalar index by exactly that source width. -/
def stringPrepend (raw : List Nat) (c : Nat) :
    Except (StringError × Nat) (List Nat × List Nat × List Nat) →
    Except (StringError × Nat) (List Nat × List Nat × List Nat)
  | .error (reason, offset) => .error (reason, raw.length + offset)
  | .ok (taken, decoded, rest) => .ok (raw ++ taken, c :: decoded, rest)

/-- Scan a string body after its opening quote, refusing every owner-forbidden raw scalar.
Returns the scalars it consumed (the closing quote included), their decoding and the rest. The
consumed scalars are built by the scan itself, so a caller never measures the rest of the file to
find them (ISS-0200). -/
def stringBody : List Nat → Except (StringError × Nat) (List Nat × List Nat × List Nat)
  | [] => .error (.unterminated, 0)
  | 34 :: rest => .ok ([34], [], rest)
  | 92 :: escaped :: input =>
    match decodeEscape escaped with
    | some decoded => stringPrepend [92, escaped] decoded (stringBody input)
    | none => .error (.invalidEscape escaped, 1)
  | 92 :: [] => .error (.unterminated, 1)
  | c :: input =>
    if ForbiddenRaw c then .error (.rawForbidden c, 0) else stringPrepend [c] c (stringBody input)

/-- Successful prepending exposes the successful tail: its consumed and decoded lists. -/
theorem stringPrepend_ok {raw : List Nat} {c : Nat}
    {r : Except (StringError × Nat) (List Nat × List Nat × List Nat)}
    {out : List Nat × List Nat × List Nat} (h : stringPrepend raw c r = .ok out) :
    ∃ taken decoded rest, r = .ok (taken, decoded, rest) ∧ out = (raw ++ taken, c :: decoded, rest) := by
  cases r with
  | error e => simp [stringPrepend] at h
  | ok tail =>
    obtain ⟨taken, decoded, rest⟩ := tail
    cases Except.ok.inj h
    exact ⟨taken, decoded, rest, rfl, rfl⟩

/-- Every scanner result satisfies the independent string-body judgment, and the consumed scalars
are exactly the input before the rest. -/
theorem stringBody_sound {cs taken decoded rest : List Nat}
    (h : stringBody cs = .ok (taken, decoded, rest)) :
    StringBody cs (decoded, rest) ∧ cs = taken ++ rest := by
  induction cs using stringBody.induct generalizing taken decoded rest with
  | case1 => simp [stringBody] at h
  | case2 rest =>
    cases Except.ok.inj h
    exact ⟨.close rest, rfl⟩
  | case3 escaped input decodedScalar he ih =>
    simp only [stringBody, he] at h
    obtain ⟨taken, decoded, rest, ht, same⟩ := stringPrepend_ok h
    cases same
    obtain ⟨body, split⟩ := ih ht
    exact ⟨.escape (decodeEscape_sound he) body, by rw [split]; rfl⟩
  | case4 escaped input he => simp [stringBody, he] at h
  | case5 => simp [stringBody] at h
  | case6 c input hq hb hl hraw => simp [stringBody, hraw] at h
  | case7 c input hq hb hl hraw ih =>
    simp only [stringBody, hraw, ↓reduceIte] at h
    obtain ⟨taken, decoded, rest, ht, same⟩ := stringPrepend_ok h
    cases same
    have hb' : c ≠ 92 := by
      intro heq
      cases input with
      | nil => exact hl heq rfl
      | cons escaped tail => exact hb escaped tail heq rfl
    obtain ⟨body, split⟩ := ih ht
    exact ⟨.raw ⟨hq, hb', hraw⟩ body, by rw [split]; rfl⟩

/-- Every declarative string body is recognized with the same decoding and remainder. -/
theorem stringBody_complete {cs : List Nat} {out : List Nat × List Nat}
    (h : StringBody cs out) : ∃ taken, stringBody cs = .ok (taken, out.1, out.2) := by
  induction h with
  | close rest => exact ⟨_, rfl⟩
  | @raw c _ _ _ hraw _ ih =>
    obtain ⟨taken, ih⟩ := ih
    exact ⟨c :: taken, by simp [stringBody, hraw.1, hraw.2.1, hraw.2.2, ih, stringPrepend]⟩
  | @escape escaped _ _ _ _ he _ ih =>
    obtain ⟨taken, ih⟩ := ih
    exact ⟨92 :: escaped :: taken, by simp [stringBody, decodeEscape_complete he, ih, stringPrepend]⟩

/-- String-body decompositions are unique. -/
theorem stringBody_unique {cs : List Nat} {out₁ out₂ : List Nat × List Nat}
    (h₁ : StringBody cs out₁) (h₂ : StringBody cs out₂) : out₁ = out₂ := by
  obtain ⟨_, h₁⟩ := stringBody_complete h₁
  obtain ⟨_, h₂⟩ := stringBody_complete h₂
  have same := Except.ok.inj (h₁.symm.trans h₂)
  exact congrArg Prod.snd same

/-- What the scanner consumed, opening quote included, is what the two lengths give: the spelling
the string arm of `nextToken` computed before ISS-0200 by measuring the rest of the file. -/
theorem stringBody_spelling {cs taken decoded rest : List Nat}
    (h : stringBody cs = .ok (taken, decoded, rest)) :
    (34 :: cs).take ((34 :: cs).length - rest.length) = 34 :: taken := by
  obtain ⟨_, rfl⟩ := stringBody_sound h
  rw [← List.cons_append, List.length_append, Nat.add_sub_cancel, List.take_left]

/-- Decode exactly the six byte escapes decided by the owner on 2026-11-08. -/
def decodeByteEscape : Nat → Option Nat
  | 110 => some 10
  | 116 => some 9
  | 114 => some 13
  | 92 => some 92
  | 39 => some 39
  | 48 => some 0
  | _ => none

/-- Every scanner-approved byte escape is in the decided relation. -/
theorem decodeByteEscape_sound {escaped decoded : Nat}
    (h : decodeByteEscape escaped = some decoded) : ByteEscape escaped decoded := by
  unfold decodeByteEscape at h
  split at h <;> simp_all [ByteEscape]

/-- Every decided byte escape is decoded to its specified value. -/
theorem decodeByteEscape_complete {escaped decoded : Nat} (h : ByteEscape escaped decoded) :
    decodeByteEscape escaped = some decoded := by
  rcases h with (⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩)
  all_goals rfl

export ConcreteSpec.StageInterface (ByteError)

/-- Scan exactly the decided byte literal. Other quote-led inputs are left for labels. -/
def byteLiteral : List Nat → Except ByteError (Option (List Nat × Nat × List Nat))
  | 39 :: 92 :: escaped :: 39 :: rest =>
    match decodeByteEscape escaped with
    | some decoded => .ok (some ([39, 92, escaped, 39], decoded, rest))
    | none => .error (.invalidEscape escaped)
  | 39 :: 92 :: escaped :: _ =>
    match decodeByteEscape escaped with
    | some _ => .error .unterminated
    | none => .error (.invalidEscape escaped)
  | 39 :: 92 :: [] => .error .unterminated
  | 39 :: c :: 39 :: rest =>
    if ByteRaw c then .ok (some ([39, c, 39], c, rest)) else .error (.invalidRaw c)
  | _ => .ok none

/-- Successful byte scanning satisfies the independent literal judgment. -/
theorem byteLiteral_sound {cs : List Nat} {out : List Nat × Nat × List Nat}
    (h : byteLiteral cs = .ok (some out)) : ByteLiteral cs out := by
  unfold byteLiteral at h
  split at h
  · split at h
    · rename_i decoded hdecode
      cases Except.ok.inj h
      apply ByteLiteral.escaped (decodeByteEscape_sound hdecode)
      have he := decodeByteEscape_sound hdecode
      rcases he with (⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ |
        ⟨rfl, rfl⟩) <;> decide
    · cases h
  · split at h <;> cases h
  · cases h
  · split at h
    · cases Except.ok.inj h
      exact .raw (by assumption)
    · cases h
  · cases h

/-- Every declarative byte literal is recognized with the same value and remainder. -/
theorem byteLiteral_complete {cs : List Nat} {out : List Nat × Nat × List Nat}
    (h : ByteLiteral cs out) : byteLiteral cs = .ok (some out) := by
  cases h with
  | raw hraw => simp [byteLiteral, hraw, hraw.2.2.2]
  | escaped he _ => simp [byteLiteral, decodeByteEscape_complete he]

/-- Byte literal decompositions, including decoded values, are unique. -/
theorem byteLiteral_unique {cs : List Nat} {out₁ out₂ : List Nat × Nat × List Nat}
    (h₁ : ByteLiteral cs out₁) (h₂ : ByteLiteral cs out₂) : out₁ = out₂ := by
  exact Option.some.inj (Except.ok.inj
    ((byteLiteral_complete h₁).symm.trans (byteLiteral_complete h₂)))

/-- Only inputs lacking both an escape opener and a one-scalar closing quote can be
left for another token class. In particular, escape-led inputs can never be labels. -/
theorem byteLiteral_none_iff {cs : List Nat} :
    byteLiteral cs = .ok none ↔
      (∀ tail, cs ≠ 39 :: 92 :: tail) ∧
      (∀ c rest, cs ≠ 39 :: c :: 39 :: rest) := by
  unfold byteLiteral
  split
  · rename_i e rest
    cases decodeByteEscape e <;> simp
  · rename_i e tail _
    cases decodeByteEscape e <;> simp
  · simp
  · rename_i c rest _
    split <;> simp
  · rename_i hescape hbad hshort hraw
    simp only [true_iff]
    constructor
    · intro tail heq
      subst cs
      cases tail with
      | nil => exact hshort rfl
      | cons e rest => exact hbad e rest rfl
    · intro c rest heq
      exact hraw c rest heq

example : byteLiteral [39,92,39] = .error .unterminated := by rfl
example : byteLiteral [39,92,110] = .error .unterminated := by rfl
example : byteLiteral [39,92] = .error .unterminated := by rfl
example : byteLiteral [39,92,110,97,39] = .error .unterminated := by rfl

/-- Scan quote followed by an identifier as a label. -/
def label : List Nat → Option (List Nat × List Nat)
  | 39 :: input =>
    match identifier input with
    | some (name, rest) => some (39 :: name, rest)
    | none => none
  | _ => none

/-- Successful label scanning satisfies the independent judgment. -/
theorem label_sound {cs : List Nat} {out : List Nat × List Nat}
    (h : label cs = some out) : Label cs out := by
  unfold label at h
  split at h
  · split at h
    · rename_i name rest hid
      cases Option.some.inj h
      exact .intro (identifier_sound hid)
    · cases h
  · cases h

/-- Every declarative label is recognized with the same lexeme and remainder. -/
theorem label_complete {cs : List Nat} {out : List Nat × List Nat}
    (h : Label cs out) : label cs = some out := by
  cases h with
  | intro hi => simp [label, identifier_complete hi]

/-- Label decompositions are unique. -/
theorem label_unique {cs : List Nat} {out₁ out₂ : List Nat × List Nat}
    (h₁ : Label cs out₁) (h₂ : Label cs out₂) : out₁ = out₂ := by
  have h := (label_complete h₁).symm.trans (label_complete h₂)
  exact Option.some.inj h

/-- Strip a token from the front of an input, or report that it is not a prefix. -/
def prefixRest : List Nat → List Nat → Option (List Nat)
  | [], input => some input
  | _ :: _, [] => none
  | a :: token, b :: input => if a = b then prefixRest token input else none

/-- Successful prefix stripping gives the corresponding concatenation. -/
theorem prefixRest_sound {token input rest : List Nat} (h : prefixRest token input = some rest) :
    input = token ++ rest := by
  induction token generalizing input with
  | nil =>
    cases Option.some.inj h
    rfl
  | cons a token ih =>
    cases input with
    | nil => simp [prefixRest] at h
    | cons b input =>
      by_cases hab : a = b
      · subst b
        simp only [prefixRest, ↓reduceIte] at h
        simp only [List.cons_append]
        rw [ih h]
      · simp [prefixRest, hab] at h

/-- Every concatenated prefix is stripped to exactly its suffix. -/
theorem prefixRest_complete {token input rest : List Nat} (h : input = token ++ rest) :
    prefixRest token input = some rest := by
  subst input
  induction token with
  | nil => rfl
  | cons a token ih => simp [prefixRest, ih]

/-- Scan an arbitrary table for a longest nonempty prefix. Ties choose the earlier entry, but
any equal-length prefixes of one input are the same scalar list. -/
def longestMatchAux (input : List Nat) : List (List Nat) → Option (List Nat × List Nat)
  | [] => none
  | token :: table =>
    match prefixRest token input with
    | none => longestMatchAux input table
    | some rest =>
      if token = [] then longestMatchAux input table
      else
        match longestMatchAux input table with
        | none => some (token, rest)
        | some (other, otherRest) =>
          if other.length < token.length then some (token, rest) else some (other, otherRest)

/-- Longest match over the supplied abstract table; this is not a Concrete token set. -/
def longestMatch (table : List (List Nat)) (input : List Nat) : Option (List Nat × List Nat) :=
  longestMatchAux input table

/-- A tail-table longest match remains longest when the head cannot be a nonempty match. -/
theorem longestMatch_cons_of_no_match {token : List Nat} {table : List (List Nat)}
    {input : List Nat} {out : Option (List Nat × List Nat)}
    (h : LongestMatch table input out)
    (hhead : ∀ rest, token ≠ [] → input ≠ token ++ rest) :
    LongestMatch (token :: table) input out := by
  cases h with
  | none hnone =>
    apply LongestMatch.none
    intro other hother hne rest hprefix
    rcases List.mem_cons.mp hother with rfl | hmem
    · exact hhead rest hne hprefix
    · exact hnone other hmem hne rest hprefix
  | @some other otherRest hmem hne hprefix hmax =>
    apply LongestMatch.some (List.mem_cons_of_mem _ hmem) hne hprefix
    intro candidate hcandidate tail htail
    rcases List.mem_cons.mp hcandidate with rfl | htailMem
    · by_cases hempty : candidate = []
      · subst candidate; simp
      · exact (hhead tail hempty htail).elim
    · exact hmax candidate htailMem tail htail

/-- The table scanner always returns a declarative longest match, including `none`. -/
theorem longestMatchAux_sound (table : List (List Nat)) (input : List Nat) :
    LongestMatch table input (longestMatchAux input table) := by
  induction table with
  | nil =>
    apply LongestMatch.none
    intro token h
    cases h
  | cons token table ih =>
    cases hp : prefixRest token input with
    | none =>
      simp only [longestMatchAux, hp]
      apply longestMatch_cons_of_no_match ih
      intro rest _ hprefix
      rw [prefixRest_complete hprefix] at hp
      cases hp
    | some rest =>
      have hprefix := prefixRest_sound hp
      by_cases hne : token = []
      · subst token
        simp only [longestMatchAux, hp, ↓reduceIte]
        exact longestMatch_cons_of_no_match ih (fun _ h => (h rfl).elim)
      · simp only [longestMatchAux, hp, hne, ↓reduceIte]
        cases htail : longestMatchAux input table with
        | none =>
          rw [htail] at ih <;> simp only
          cases ih with
          | none hnone =>
            apply LongestMatch.some (by simp) hne hprefix
            intro other hother tail htailPrefix
            rcases List.mem_cons.mp hother with rfl | hmem
            · exact Nat.le_refl _
            · by_cases hempty : other = []
              · subst other; simp
              · exact (hnone other hmem hempty tail htailPrefix).elim
        | some out =>
          cases out with
          | mk other otherRest =>
            rw [htail] at ih <;> simp only
            cases ih with
            | some hmem hneOther hprefixOther hmax =>
              by_cases hlt : other.length < token.length
              · simp only [hlt, ↓reduceIte]
                apply LongestMatch.some (by simp) hne hprefix
                intro candidate hcandidate tail htailPrefix
                rcases List.mem_cons.mp hcandidate with rfl | hcandidateMem
                · exact Nat.le_refl _
                · exact Nat.le_trans (hmax candidate hcandidateMem tail htailPrefix)
                    (Nat.le_of_lt hlt)
              · simp only [hlt, ↓reduceIte]
                apply LongestMatch.some (List.mem_cons_of_mem _ hmem) hneOther hprefixOther
                intro candidate hcandidate tail htailPrefix
                rcases List.mem_cons.mp hcandidate with rfl | hcandidateMem
                · exact Nat.le_of_not_gt hlt
                · exact hmax candidate hcandidateMem tail htailPrefix

/-- The public longest-match scanner satisfies the independent judgment. -/
theorem longestMatch_sound (table : List (List Nat)) (input : List Nat) :
    LongestMatch table input (longestMatch table input) :=
  longestMatchAux_sound table input

/-- Longest-match outcomes are unique, including the remainder and the no-match outcome. -/
theorem longestMatch_unique {table : List (List Nat)} {input : List Nat}
    {out₁ out₂ : Option (List Nat × List Nat)}
    (h₁ : LongestMatch table input out₁) (h₂ : LongestMatch table input out₂) : out₁ = out₂ := by
  cases h₁ with
  | none hnone =>
    cases h₂ with
    | none => rfl
    | @some token rest hmem hne hprefix _ => exact (hnone token hmem hne rest hprefix).elim
  | @some token rest hmem hne hprefix hmax =>
    cases h₂ with
    | none hnone => exact (hnone token hmem hne rest hprefix).elim
    | @some other otherRest hmemOther _ hprefixOther hmaxOther =>
      have hlen : token.length = other.length :=
        Nat.le_antisymm (hmaxOther token hmem rest hprefix)
          (hmax other hmemOther otherRest hprefixOther)
      have htoken : token = other := by
        calc
          token = (token ++ rest).take token.length := by simp
          _ = input.take token.length := by rw [← hprefix]
          _ = input.take other.length := by rw [hlen]
          _ = (other ++ otherRest).take other.length := by rw [hprefixOther]
          _ = other := by simp
      subst other
      have hrest : rest = otherRest := by
        calc
          rest = (token ++ rest).drop token.length := by simp
          _ = input.drop token.length := by rw [← hprefix]
          _ = (token ++ otherRest).drop token.length := by rw [hprefixOther]
          _ = otherRest := by simp
      subst otherRest
      rfl

/-- Every declarative longest match is exactly the scanner's result. -/
theorem longestMatch_complete {table : List (List Nat)} {input : List Nat}
    {out : Option (List Nat × List Nat)} (h : LongestMatch table input out) :
    longestMatch table input = out :=
  longestMatch_unique (longestMatch_sound table input) h

/-- Scan the maximal valid digit run for a base. -/
def scanDigits (radix : Radix) : List Nat → List Nat × List Nat
  | [] => ([], [])
  | c :: cs =>
    if BaseDigit radix c then let (digits, rest) := scanDigits radix cs; (c :: digits, rest)
    else ([], c :: cs)

/-- The digit scanner satisfies the independent maximal-run judgment. -/
theorem scanDigits_sound (radix : Radix) (cs : List Nat) :
    DigitRun radix cs (scanDigits radix cs).1 (scanDigits radix cs).2 := by
  induction cs with
  | nil => exact .stop [] (by intro c cs h; cases h)
  | cons c cs ih =>
    by_cases hc : BaseDigit radix c
    · simpa [scanDigits, hc] using DigitRun.cons hc ih
    · simpa [scanDigits, hc] using
        DigitRun.stop (c :: cs) (by intro d ds h; cases h; exact hc)

/-- Every declarative digit decomposition is the scanner's result. -/
theorem scanDigits_complete {radix : Radix} {cs digits rest : List Nat}
    (h : DigitRun radix cs digits rest) : scanDigits radix cs = (digits, rest) := by
  induction h with
  | stop rest hc =>
    cases rest with
    | nil => rfl
    | cons c cs => simp [scanDigits, hc c cs rfl]
  | cons hc _ ih => simp [scanDigits, hc, ih]

/-- Decode the empty suffix or exactly one of the eight integer-type suffixes. -/
def decodeSuffix (suffix : List Nat) : Option (Option ConcreteSpec.IntTy) :=
  if suffix = [] then some none
  else if suffix = intTySpelling .i8 then some (some .i8)
  else if suffix = intTySpelling .i16 then some (some .i16)
  else if suffix = intTySpelling .i32 then some (some .i32)
  else if suffix = intTySpelling .i64 then some (some .i64)
  else if suffix = intTySpelling .u8 then some (some .u8)
  else if suffix = intTySpelling .u16 then some (some .u16)
  else if suffix = intTySpelling .u32 then some (some .u32)
  else if suffix = intTySpelling .u64 then some (some .u64)
  else none

/-- Every scanner-approved suffix is in the declarative suffix relation. -/
theorem decodeSuffix_sound {suffix : List Nat} {typeSuffix : Option ConcreteSpec.IntTy}
    (h : decodeSuffix suffix = some typeSuffix) : SuffixAccepted suffix typeSuffix := by
  unfold decodeSuffix at h
  repeat first | split at h | (solve | simp_all [SuffixAccepted])

/-- Every declarative suffix is decoded to its specified optional type. -/
theorem decodeSuffix_complete {suffix : List Nat} {typeSuffix : Option ConcreteSpec.IntTy}
    (h : SuffixAccepted suffix typeSuffix) : decodeSuffix suffix = some typeSuffix := by
  rcases h with (⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ |
    ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩) <;> decide

export ConcreteSpec.StageInterface (IntegerError)

def finishIntegerDigits (radix : Radix) (digitOut : List Nat × List Nat) :
    Except IntegerError (Option IntegerToken) :=
  let suffixOut := scanIdentBody digitOut.2
  match digitOut.1 with
  | [] => if radix = .decimal then .ok none else .error (.missingDigits radix)
  | digits =>
    if DigitsAccepted radix digits then
      match decodeSuffix suffixOut.1 with
      | some typeSuffix =>
        .ok (some ⟨radix.basePrefix ++ digits ++ suffixOut.1,
          positionalValue radix digits, typeSuffix, suffixOut.2⟩)
      | none => .error (.invalidSuffix suffixOut.1)
    else .error .leadingZero

/-- Unbounded reference scanner for the literal correspondence proofs. -/
def integerDigits (radix : Radix) (input : List Nat) : Except IntegerError (Option IntegerToken) :=
  finishIntegerDigits radix (scanDigits radix input)

/-- Select exactly a lowercase non-decimal prefix, or decimal with no consumed prefix. -/
def splitRadix : List Nat → Radix × List Nat
  | 48 :: 98 :: rest => (.binary, rest)
  | 48 :: 111 :: rest => (.octal, rest)
  | 48 :: 120 :: rest => (.hexadecimal, rest)
  | input => (.decimal, input)

/-- The selected radix and digit input reassemble the original input. -/
theorem splitRadix_spec (cs : List Nat) :
    cs = (splitRadix cs).1.basePrefix ++ (splitRadix cs).2 := by
  unfold splitRadix
  split <;> rfl

/-- Scan an integer, leaving nonnumeric input for other token scanners. -/
def integerLiteral (cs : List Nat) : Except IntegerError (Option IntegerToken) :=
  integerDigits (splitRadix cs).1 (splitRadix cs).2

private theorem integerDigits_witness {radix : Radix} {input : List Nat} {out : IntegerToken}
    (h : integerDigits radix input = .ok (some out)) :
    ∃ digits suffixInput suffix,
      DigitRun radix input digits suffixInput ∧ DigitsAccepted radix digits ∧
      IdentBody suffixInput suffix out.rest ∧ SuffixAccepted suffix out.suffix ∧
      out.lexeme = radix.basePrefix ++ digits ++ suffix ∧
      out.value = positionalValue radix digits := by
  unfold integerDigits finishIntegerDigits at h
  generalize hd : scanDigits radix input = digitOut at h
  cases digitOut with
  | mk digits suffixInput =>
    generalize hi : scanIdentBody suffixInput = suffixOut at h
    cases suffixOut with
    | mk suffix rest =>
      have hrun : DigitRun radix input digits suffixInput := by
        have hs := scanDigits_sound radix input
        rw [hd] at hs
        exact hs
      have hident : IdentBody suffixInput suffix rest := by
        have hs := scanIdentBody_sound suffixInput
        rw [hi] at hs
        exact hs
      cases digits with
      | nil =>
        by_cases hr : radix = .decimal
        · subst radix; simp at h
        · simp [hr] at h
      | cons d ds =>
        by_cases hacc : DigitsAccepted radix (d :: ds)
        · simp only [hacc, ↓reduceIte] at h
          cases hs : decodeSuffix suffix with
          | none => simp [hs] at h
          | some typeSuffix =>
            simp only [hs] at h
            cases Except.ok.inj h
            exact ⟨_, _, _, hrun, hacc, hident, decodeSuffix_sound hs, rfl, rfl⟩
        · simp [hacc] at h

/-- Successful based-digit scanning satisfies the independent integer judgment. -/
theorem integerDigits_sound {radix : Radix} {input : List Nat} {out : IntegerToken}
    (h : integerDigits radix input = .ok (some out)) :
    IntegerLiteral (radix.basePrefix ++ input) out := by
  obtain ⟨digits, suffixInput, suffix, hrun, hacc, hident, hsuffix, hlexeme, hvalue⟩ :=
    integerDigits_witness h
  cases out
  subst_vars
  exact .intro rfl hrun hacc hident hsuffix

/-- Every declarative based-digit decomposition is recognized by its radix scanner. -/
theorem integerDigits_complete {radix : Radix} {input digits suffixInput suffix rest : List Nat}
    {typeSuffix : Option ConcreteSpec.IntTy}
    (hrun : DigitRun radix input digits suffixInput) (hacc : DigitsAccepted radix digits)
    (hident : IdentBody suffixInput suffix rest) (hsuffix : SuffixAccepted suffix typeSuffix) :
    integerDigits radix input = .ok (some ⟨radix.basePrefix ++ digits ++ suffix,
      positionalValue radix digits, typeSuffix, rest⟩) := by
  simp only [integerDigits, finishIntegerDigits, scanDigits_complete hrun, scanIdentBody_complete hident]
  cases digits with
  | nil => simp [DigitsAccepted] at hacc
  | cons d ds => simp only [hacc, ↓reduceIte, decodeSuffix_complete hsuffix]

/-- Successful integer scanning satisfies the independent judgment. -/
theorem integerLiteral_sound {cs : List Nat} {out : IntegerToken}
    (h : integerLiteral cs = .ok (some out)) : IntegerLiteral cs out := by
  unfold integerLiteral at h
  generalize hs : splitRadix cs = split at h
  cases split with
  | mk radix input =>
    have hspec := splitRadix_spec cs
    rw [hs] at hspec
    rw [hspec]
    exact integerDigits_sound h

/-- A decimal judgment cannot have a lowercase base prefix: its suffix candidate begins with
that prefix's letter, which none of the eight accepted suffixes starts with. -/
theorem decimal_prefixed_refused {c : Nat} {tail digits suffixInput suffix rest : List Nat}
    {typeSuffix : Option ConcreteSpec.IntTy} (hdigit : ¬ BaseDigit .decimal c)
    (hcontinue : IdentContinue c) (hci : c ≠ 105) (hcu : c ≠ 117)
    (hrun : DigitRun .decimal (48 :: c :: tail) digits suffixInput)
    (hident : IdentBody suffixInput suffix rest) (hsuffix : SuffixAccepted suffix typeSuffix) :
    False := by
  have hd := scanDigits_complete hrun
  simp [scanDigits, hdigit] at hd
  cases hd
  have hi := scanIdentBody_complete hident
  have hfirst : scanIdentBody (c :: tail) =
      (c :: (scanIdentBody tail).1, (scanIdentBody tail).2) := by
    simp [scanIdentBody, hcontinue]
  rw [hfirst] at hi
  cases hi
  rcases hsuffix with (⟨hs, _⟩ | ⟨hs, _⟩ | ⟨hs, _⟩ | ⟨hs, _⟩ | ⟨hs, _⟩ |
    ⟨hs, _⟩ | ⟨hs, _⟩ | ⟨hs, _⟩ | ⟨hs, _⟩) <;>
    simp [intTySpelling, hci, hcu] at hs

/-- An integer literal's radix prefix is the one `splitRadix` selects: a decimal run never
starts with `0b`, `0o` or `0x` (`decimal_prefixed_refused`). -/
theorem splitRadix_of_integer {radix : Radix} {digitInput digits suffixInput suffix rest : List Nat}
    {typeSuffix : Option ConcreteSpec.IntTy} (hrun : DigitRun radix digitInput digits suffixInput)
    (hident : IdentBody suffixInput suffix rest) (hsuffix : SuffixAccepted suffix typeSuffix) :
    splitRadix (radix.basePrefix ++ digitInput) = (radix, digitInput) := by
  cases radix with
  | binary | octal | hexadecimal => rfl
  | decimal =>
    cases digitInput with
    | nil => rfl
    | cons c tail =>
      by_cases hc : c = 48
      · subst c
        cases tail with
        | nil => rfl
        | cons d rest =>
          by_cases hb : d = 98
          · subst d
            exact (decimal_prefixed_refused (by decide) (by decide) (by decide) (by decide)
              hrun hident hsuffix).elim
          · by_cases ho : d = 111
            · subst d
              exact (decimal_prefixed_refused (by decide) (by decide) (by decide) (by decide)
                hrun hident hsuffix).elim
            · by_cases hx : d = 120
              · subst d
                exact (decimal_prefixed_refused (by decide) (by decide) (by decide) (by decide)
                  hrun hident hsuffix).elim
              · simp [splitRadix, hb, ho, hx, Radix.basePrefix]
      · simp [splitRadix, hc, Radix.basePrefix]

/-- Every declarative integer is recognized with the same token and remainder. -/
theorem integerLiteral_complete {cs : List Nat} {out : IntegerToken}
    (h : IntegerLiteral cs out) : integerLiteral cs = .ok (some out) := by
  cases h with
  | intro hinput hrun hacc hident hsuffix =>
    cases hinput
    unfold integerLiteral
    rw [splitRadix_of_integer hrun hident hsuffix]
    exact integerDigits_complete hrun hacc hident hsuffix

/-- Integer-literal decompositions are unique. -/
theorem integerLiteral_unique {cs : List Nat} {out₁ out₂ : IntegerToken}
    (h₁ : IntegerLiteral cs out₁) (h₂ : IntegerLiteral cs out₂) : out₁ = out₂ := by
  have h := (integerLiteral_complete h₁).symm.trans (integerLiteral_complete h₂)
  exact Option.some.inj (Except.ok.inj h)

/-! ## Kernel-checked conformance cases -/


/-- Equality of `Except` results for kernel-evaluated conformance cases. -/
local instance {error ok : Type} [DecidableEq error] [DecidableEq ok] :
    DecidableEq (Except error ok) := by
  intro x y
  cases x with
  | error e => cases y with
    | error f => exact decidable_of_iff (e = f) ⟨congrArg Except.error, Except.error.inj⟩
    | ok _ => exact isFalse (by intro h; cases h)
  | ok cs => cases y with
    | error _ => exact isFalse (by intro h; cases h)
    | ok ds => exact decidable_of_iff (cs = ds) ⟨congrArg Except.ok, Except.ok.inj⟩

example : decodeUtf8 [65, 95, 57] = .ok [65, 95, 57] := by decide
example : decodeUtf8 [0xC2, 0xA2] = .ok [0xA2] := by decide
example : decodeUtf8 [0xE2, 0x82, 0xAC] = .ok [0x20AC] := by decide
example : decodeUtf8 [0xF0, 0x9F, 0x98, 0x80] = .ok [0x1F600] := by decide
example : decodeUtf8 [0xC0, 0x80] = .error ⟨0, .overlong⟩ := by decide
example : decodeUtf8 [0xED, 0xA0, 0x80] = .error ⟨1, .surrogate⟩ := by decide
example : decodeUtf8 [0xF4, 0x90, 0x80, 0x80] = .error ⟨1, .tooLarge⟩ := by decide
example : decodeUtf8 [0xE2, 0x82] = .error ⟨2, .truncated⟩ := by decide
example : decodeUtf8 [0x80] = .error ⟨0, .unexpectedContinuation⟩ := by decide
example : checkSource [0] = .error ⟨0, .nul⟩ := by decide
example : checkSource [0xEF, 0xBB, 0xBF] = .error ⟨0, .bom⟩ := by decide
example : checkSource [65, 0] = .error ⟨1, .nul⟩ := by decide
example : checkSource [65, 0xEF, 0xBB, 0xBF] = .error ⟨1, .bom⟩ := by decide
example : checkSource [0, 0x80] = .error ⟨0, .nul⟩ := by decide
example : checkSource [0xC2, 0xA2, 0] = .error ⟨2, .nul⟩ := by decide
example : checkSource [65] = .ok [65] := by decide
example : identStart? 0xE9 = false ∧ identContinue? 0xE9 = false := by decide

example : lineComment [47,47,32,120,10,114,101,115,116] =
    .ok (some [10,114,101,115,116]) := by decide
example : lineComment [47,47,32,120,13] = .ok (some [13]) := by decide
example : lineComment [47,47,32,120] = .ok (some []) := by decide
example : lineComment [47,47,9,120,10] = .ok (some [10]) := by decide
example : lineComment [47,42,32,120,32,42,47] = .ok none := by decide

example : lineComment [47,47,0] = .error (.rawForbidden 0) := by decide
example : lineComment [47,47,8] = .error (.rawForbidden 8) := by decide
example : lineComment [47,47,11] = .error (.rawForbidden 11) := by decide
example : lineComment [47,47,31] = .error (.rawForbidden 31) := by decide
example : lineComment [47,47,127] = .error (.rawForbidden 127) := by decide
example : lineComment [47,47,159] = .error (.rawForbidden 159) := by decide
example : lineComment [47,47,0x2028] = .error (.rawForbidden 0x2028) := by decide
example : lineComment [47,47,0x2029] = .error (.rawForbidden 0x2029) := by decide
example : lineComment [47,47,0x061C] = .error (.rawForbidden 0x061C) := by decide
example : lineComment [47,47,0x200E] = .error (.rawForbidden 0x200E) := by decide
example : lineComment [47,47,0x200F] = .error (.rawForbidden 0x200F) := by decide
example : lineComment [47,47,0x202A] = .error (.rawForbidden 0x202A) := by decide
example : lineComment [47,47,0x202E] = .error (.rawForbidden 0x202E) := by decide
example : lineComment [47,47,0x2066] = .error (.rawForbidden 0x2066) := by decide
example : lineComment [47,47,0x2069] = .error (.rawForbidden 0x2069) := by decide
example :
    CommentRaw 9 ∧ CommentRaw 32 ∧ CommentRaw 126 ∧ CommentRaw 160 ∧
    CommentRaw 0x061B ∧ CommentRaw 0x061D ∧ CommentRaw 0x200D ∧ CommentRaw 0x2010 ∧
    CommentRaw 0x2027 ∧ CommentRaw 0x202F ∧ CommentRaw 0x2065 ∧ CommentRaw 0x206A := by decide

example : skipTrivia [32,65] = .ok [65] := by decide
example : skipTrivia [9,65] = .ok [65] := by decide
example : skipTrivia [10,65] = .ok [65] := by decide
example : skipTrivia [13,65] = .ok [65] := by decide
example : skipTrivia [13,10,65] = .ok [65] := by decide
example : skipTrivia [47,47,120,10,65] = .ok [65] := by decide
example : skipTrivia [47,47,9,120,10,65] = .ok [65] := by decide
example : skipTrivia [47,47,120,13,65] = .ok [65] := by decide
example : skipTrivia [47,47,120] = .ok [] := by decide
example : skipTrivia [47,47,0] = .error (.rawForbidden 0) := by decide
example : skipTrivia [9,32,47,47,120,13,10,65] =
    .ok [65] := by decide

example : skipTrivia [47,42,32,42,47] = .ok [47,42,32,42,47] := by decide
example : skipTrivia [35,33,65] = .ok [35,33,65] := by decide
example : skipTrivia [0xA0,32] = .ok [0xA0,32] := by decide
example : skipTrivia [0xFEFF,32] = .ok [0xFEFF,32] := by decide
example : skipTrivia [47] = .ok [47] := by decide
example : skipTrivia [65,32] = .ok [65,32] := by decide

example : identifier [65,98,99,33] = some ([65,98,99], [33]) := by decide
example : identifier [97,98,99] = some ([97,98,99], []) := by decide
example : identifier [95,48,57] = some ([95,48,57], []) := by decide
example : ([65,98,99] : List Nat) ≠ [97,98,99] := by decide
example : identifier [48,98,99] = none := by decide
example : identifier [0xE9,65] = none := by decide

example : stringBody [92,110,34,65] = .ok ([92,110,34], [10], [65]) := by decide
example : stringBody [92,110,92,116,92,114,92,92,92,34,92,48,34,65] =
    .ok ([92,110,92,116,92,114,92,92,92,34,92,48,34], [10,9,13,92,34,0], [65]) := by decide
example : stringBody [92,113,34] = .error (.invalidEscape 113, 1) := by decide
example : stringBody [] = .error (.unterminated, 0) := by rfl
example : stringBody [92,110] = .error (.unterminated, 2) := by rfl
example : stringBody [92] = .error (.unterminated, 1) := by rfl
example : stringBody [32,126,160,34] = .ok ([32,126,160,34], [32,126,160], []) := by decide

example :
    stringBody [0,34] = .error (.rawForbidden 0, 0) ∧
    stringBody [9,34] = .error (.rawForbidden 9, 0) ∧
    stringBody [10,34] = .error (.rawForbidden 10, 0) ∧
    stringBody [13,34] = .error (.rawForbidden 13, 0) ∧
    stringBody [31,34] = .error (.rawForbidden 31, 0) ∧
    stringBody [127,34] = .error (.rawForbidden 127, 0) ∧
    stringBody [159,34] = .error (.rawForbidden 159, 0) := by and_intros <;> decide
example :
    stringBody [0x2028,34] = .error (.rawForbidden 0x2028, 0) ∧
    stringBody [0x2029,34] = .error (.rawForbidden 0x2029, 0) ∧
    stringBody [0x061C,34] = .error (.rawForbidden 0x061C, 0) ∧
    stringBody [0x200E,34] = .error (.rawForbidden 0x200E, 0) ∧
    stringBody [0x200F,34] = .error (.rawForbidden 0x200F, 0) ∧
    stringBody [0x202A,34] = .error (.rawForbidden 0x202A, 0) ∧
    stringBody [0x202E,34] = .error (.rawForbidden 0x202E, 0) ∧
    stringBody [0x2066,34] = .error (.rawForbidden 0x2066, 0) ∧
    stringBody [0x2069,34] = .error (.rawForbidden 0x2069, 0) := by and_intros <;> decide
example :
    StringRaw 32 ∧ StringRaw 126 ∧ StringRaw 160 ∧
    StringRaw 0x061B ∧ StringRaw 0x061D ∧ StringRaw 0x200D ∧ StringRaw 0x2010 ∧
    StringRaw 0x2027 ∧ StringRaw 0x202F ∧ StringRaw 0x2065 ∧ StringRaw 0x206A := by decide

example : byteLiteral [39,97,39,65] = .ok (some ([39,97,39], 97, [65])) := by decide
example : byteLiteral [39,32,39] = .ok (some ([39,32,39], 32, [])) := by decide
example : byteLiteral [39,126,39] = .ok (some ([39,126,39], 126, [])) := by decide
example : byteLiteral [39,31,39] = .error (.invalidRaw 31) := by decide
example : byteLiteral [39,127,39] = .error (.invalidRaw 127) := by decide
example : byteLiteral [39,0xE9,39] = .error (.invalidRaw 0xE9) := by decide
example : ¬ ByteRaw 39 ∧ ¬ ByteRaw 92 := by decide
example : byteLiteral [39,92,110,39] = .ok (some ([39,92,110,39], 10, [])) := by decide
example : byteLiteral [39,92,116,39] = .ok (some ([39,92,116,39], 9, [])) := by decide
example : byteLiteral [39,92,114,39] = .ok (some ([39,92,114,39], 13, [])) := by decide
example : byteLiteral [39,92,48,39] = .ok (some ([39,92,48,39], 0, [])) := by decide
example : byteLiteral [39,92,92,39] = .ok (some ([39,92,92,39], 92, [])) := by decide
example : byteLiteral [39,92,39,39] = .ok (some ([39,92,39,39], 39, [])) := by decide
example : byteLiteral [39,92,34,39] = .error (.invalidEscape 34) := by decide
example : byteLiteral [39,92,120,52,49,39] = .error (.invalidEscape 120) := by decide
example : byteLiteral [39,97] = .ok none := by decide
example : byteLiteral [39,97,98] = .ok none := by decide
example : label [39,97] = some ([39,97], []) := by decide
example : label [39,97,98] = some ([39,97,98], []) := by decide

-- Arbitrary numeric lists only: this is deliberately not a Concrete token table.
example : longestMatch [[1], [1,2,3], [1,2], [9]] [1,2,4] = some ([1,2], [4]) := by decide
example : longestMatch [[1,2], [1,2]] [1,2,3] = some ([1,2], [3]) := by decide
example : longestMatch [[], [1,2], [3]] [1,9] = none := by decide
example : longestMatch [[1], []] [] = none := by decide

example : integerLiteral ("1i23".toList.map Char.toNat) =
    .error (.invalidSuffix ("i23".toList.map Char.toNat)) := by decide
example : integerLiteral ("1u23".toList.map Char.toNat) =
    .error (.invalidSuffix ("u23".toList.map Char.toNat)) := by decide
example : decodeSuffix ("i32".toList.map Char.toNat) = some (some .i32) := by decide
example : decodeSuffix ("u32".toList.map Char.toNat) = some (some .u32) := by decide
example : integerLiteral [48,32] = .ok (some ⟨[48], 0, none, [32]⟩) := by decide
example : integerLiteral [48,65] = .error (.invalidSuffix [65]) := by decide
example : integerLiteral [55] = .ok (some ⟨[55], 7, none, []⟩) := by decide
example : integerLiteral [50,48,48,32] = .ok (some ⟨[50,48,48], 200, none, [32]⟩) := by decide
example : integerLiteral [50,48,48,117,56] =
    .ok (some ⟨[50,48,48,117,56], 200, some .u8, []⟩) := by decide
example : integerLiteral [49,105,56] = .ok (some ⟨[49,105,56], 1, some .i8, []⟩) := by decide
example : integerLiteral [48,98,49,48,49] = .ok (some ⟨[48,98,49,48,49], 5, none, []⟩) := by decide
example : integerLiteral [48,111,49,55] = .ok (some ⟨[48,111,49,55], 15, none, []⟩) := by decide
example : integerLiteral [48,120,102,102] = .ok (some ⟨[48,120,102,102], 255, none, []⟩) := by decide
example : integerLiteral [48,120,49,102] = .ok (some ⟨[48,120,49,102], 31, none, []⟩) := by decide
example : integerLiteral [48,98,48,48] = .ok (some ⟨[48,98,48,48], 0, none, []⟩) := by decide
example : integerLiteral [48,111,48,55] = .ok (some ⟨[48,111,48,55], 7, none, []⟩) := by decide
example : integerLiteral [48,120,48,102] = .ok (some ⟨[48,120,48,102], 15, none, []⟩) := by decide

example : integerLiteral [48,98,49,48,49,105,49,54] =
    .ok (some ⟨[48,98,49,48,49,105,49,54], 5, some .i16, []⟩) := by decide
example : integerLiteral [48,111,49,55,105,51,50] =
    .ok (some ⟨[48,111,49,55,105,51,50], 15, some .i32, []⟩) := by decide
example : integerLiteral [48,120,102,102,105,54,52] =
    .ok (some ⟨[48,120,102,102,105,54,52], 255, some .i64, []⟩) := by decide
example : integerLiteral [48,98,49,117,49,54] =
    .ok (some ⟨[48,98,49,117,49,54], 1, some .u16, []⟩) := by decide
example : integerLiteral [48,111,55,117,51,50] =
    .ok (some ⟨[48,111,55,117,51,50], 7, some .u32, []⟩) := by decide
example : integerLiteral [48,120,102,117,54,52] =
    .ok (some ⟨[48,120,102,117,54,52], 15, some .u64, []⟩) := by decide
example : integerLiteral [48,120,102,102,117,56] =
    .ok (some ⟨[48,120,102,102,117,56], 255, some .u8, []⟩) := by decide

example : integerLiteral [48,48,55] = .error .leadingZero := by decide
example : integerLiteral [48,48] = .error .leadingZero := by decide
example : integerLiteral [48,120] = .error (.missingDigits .hexadecimal) := by decide
example : integerLiteral [48,98] = .error (.missingDigits .binary) := by decide
example : integerLiteral [48,111] = .error (.missingDigits .octal) := by decide
example : integerLiteral [65] = .ok none := by decide

example :
    integerLiteral [48,88,102,102] = .error (.invalidSuffix [88,102,102]) ∧
    integerLiteral [48,66,49] = .error (.invalidSuffix [66,49]) ∧
    integerLiteral [48,79,55] = .error (.invalidSuffix [79,55]) ∧
    integerLiteral [48,120,65] = .error (.missingDigits .hexadecimal) ∧
    integerLiteral [48,120,70] = .error (.missingDigits .hexadecimal) ∧
    integerLiteral [48,120,49,65] = .error (.invalidSuffix [65]) ∧
    integerLiteral [48,120,49,70] = .error (.invalidSuffix [70]) := by decide
example :
    integerLiteral [49,50,51,117,57] = .error (.invalidSuffix [117,57]) ∧
    integerLiteral [50,48,48,85,56] = .error (.invalidSuffix [85,56]) ∧
    integerLiteral [49,102,51,50] = .error (.invalidSuffix [102,51,50]) ∧
    integerLiteral [48,120,102,102,117,57] = .error (.invalidSuffix [117,57]) ∧
    integerLiteral [50,48,48,117,56,102,111,111] =
      .error (.invalidSuffix [117,56,102,111,111]) ∧
    integerLiteral [49,117,56,117,56] = .error (.invalidSuffix [117,56,117,56]) := by decide
example :
    integerLiteral [49,95,50] = .error (.invalidSuffix [95,50]) ∧
    integerLiteral [49,50,97,98,99] = .error (.invalidSuffix [97,98,99]) ∧
    integerLiteral [48,98,49,48,50] = .error (.invalidSuffix [50]) ∧
    integerLiteral [48,111,55,56] = .error (.invalidSuffix [56]) ∧
    integerLiteral [48,120,49,103] = .error (.invalidSuffix [103]) := by decide

example : decodeUtf8 [0xC2,65] = .error ⟨1, .invalidContinuation⟩ := by decide
example : decodeUtf8 [0xE2,0x82,65] = .error ⟨2, .invalidContinuation⟩ := by decide
example : decodeUtf8 [0xF0,0x90,0x80,65] = .error ⟨3, .invalidContinuation⟩ := by decide
example : decodeUtf8 [65,0x80] = .error ⟨1, .unexpectedContinuation⟩ := by decide
example : decodeUtf8 [0xC2] = .error ⟨1, .truncated⟩ := by decide
example : decodeUtf8 [0xE0,0x80] = .error ⟨1, .overlong⟩ := by decide

end Concrete.Lex

namespace Concrete.Lex
open ConcreteSpec.Surface0

/-- R-0528, lexer-policy revision 1: maximum digits per integer token, excluding
the radix prefix and type suffix. An earlier decimal leading zero precedes the limit;
the first excess valid digit precedes any malformed suffix. Whole-source decoding still runs first. -/
def integerDigitLimit : Nat := 1024

/-- Stop at the first excess valid digit. No magnitude or suffix is computed here. -/
def boundedDigits (radix : Radix) : Nat → List Nat → Option (List Nat × List Nat)
  | _, [] => some ([], [])
  | budget, c :: cs =>
    if BaseDigit radix c then
      match budget with
      | 0 => none
      | budget + 1 => (boundedDigits radix budget cs).map fun (digits, rest) => (c :: digits, rest)
    else some ([], c :: cs)

private theorem boundedDigits_spec (radix : Radix) (budget : Nat) (input : List Nat) :
    boundedDigits radix budget input =
      if (scanDigits radix input).1.length ≤ budget then some (scanDigits radix input) else none := by
  induction input generalizing budget with
  | nil => simp [boundedDigits, scanDigits]
  | cons c cs ih =>
    by_cases hc : BaseDigit radix c
    · cases budget with
      | zero =>
        simp only [boundedDigits, scanDigits, hc, ↓reduceIte]
        cases scanDigits radix cs <;> simp
      | succ budget =>
        simp only [boundedDigits, scanDigits, hc, ↓reduceIte, ih budget]
        cases scanDigits radix cs with
        | mk ds rest =>
          by_cases hn : ds.length ≤ budget
          · simp [hn]
          · simp [hn]
    · cases budget <;> simp [boundedDigits, scanDigits, hc]

theorem boundedDigits_eq {radix : Radix} {budget : Nat} {input : List Nat}
    {result : List Nat × List Nat} (h : boundedDigits radix budget input = some result) :
    scanDigits radix input = result := by
  rw [boundedDigits_spec] at h
  split at h
  · exact Option.some.inj h
  · contradiction

/-- Decoded literals whose parser-facing terminals currently carry no payload. -/
inductive LosslessValue where
  | parsed (value : TokenValue)
  | stringLiteral (text : String)
  | byteLiteral (byte : UInt8)
  | label (name : String)
  deriving DecidableEq, Repr

def LosslessValue.parserValue : LosslessValue → TokenValue
  | .parsed value => value
  | .stringLiteral _ => .fixed .stringLiteral
  | .byteLiteral _ => .fixed .byteLiteral
  | .label _ => .fixed .label

/-- Source-order pieces. Each trivia run between tokens is trailing trivia of the
previous token and leading trivia of the next, with a single stored range. -/
inductive Piece where
  | token (value : LosslessValue) (span : Span)
  | whitespace (span : Span)
  | lineComment (span : Span)
  deriving DecidableEq, Repr

def Piece.span : Piece → Span
  | .token _ span | .whitespace span | .lineComment span => span

def Piece.parserToken : Piece → Option Token
  | .token value span => some ⟨value.parserValue, span⟩
  | _ => none

def recordSpace (fileId : ConcreteSpec.Core.FileId) (start stop : Position) : List Piece → List Piece
  | .whitespace span :: rest => .whitespace { span with stop := stop.byte } :: rest
  | pieces => .whitespace (start.span stop fileId) :: pieces

def extendComment (fileId : ConcreteSpec.Core.FileId) (start stop : Position) : List Piece → List Piece
  | .lineComment span :: rest => .lineComment { span with stop := stop.byte } :: rest
  | pieces => .lineComment (start.span stop fileId) :: pieces

private theorem recordSpace_view (fileId : ConcreteSpec.Core.FileId) (start stop : Position) (pieces : List Piece) :
    (recordSpace fileId start stop pieces).reverse.filterMap Piece.parserToken =
      pieces.reverse.filterMap Piece.parserToken := by
  cases pieces with
  | nil => rfl
  | cons piece rest => cases piece <;> simp [recordSpace, List.filterMap_cons, Piece.parserToken]

private theorem extendComment_view (fileId : ConcreteSpec.Core.FileId) (start stop : Position) (pieces : List Piece) :
    (extendComment fileId start stop pieces).reverse.filterMap Piece.parserToken =
      pieces.reverse.filterMap Piece.parserToken := by
  cases pieces with
  | nil => rfl
  | cons piece rest => cases piece <;> simp [extendComment, List.filterMap_cons, Piece.parserToken]

def punctuationToken (input : List Nat) : Option (TokenValue × List Nat × List Nat) := do
  let (lexeme, rest) ← longestMatch punctuationScalars input
  let entry ← punctuation.attach.find? fun e => e.val.1 == scalarText lexeme
  return (.fixed entry.val.2 (punctuation_fixed entry.property), lexeme, rest)

/-- Completeness for the premises of `Tokenizes.punct`. Each declarative
longest spelling is emitted with the kind assigned to it by the catalog. -/
private theorem punctuation_of_longest {input spelling rest kind}
    (longest : LongestMatch punctuationScalars input (some (spelling, rest)))
    (member : (scalarText spelling, kind) ∈ punctuation) :
    punctuationToken input = some (.fixed kind (punctuation_fixed member), spelling, rest) := by
  have catalog : ∀ e ∈ punctuation.attach,
      punctuation.attach.find? (fun p => p.val.1 == e.val.1) = some e := by decide
  let e : {p // p ∈ punctuation} := ⟨(scalarText spelling, kind), member⟩
  have found := catalog e (List.mem_attach ..)
  simp only [punctuationToken, longestMatch_complete longest, bind, Option.bind, e] at *
  rw [found]
  rfl

/-- For every punctuation token in a declarative tokenization, lookup returns
the same terminal, spelling and unconsumed suffix. -/
theorem punctuationToken_complete {input spelling rest value}
    (token : Tokenizes input spelling rest value) (kind : value.kind ∈ punctuation.map Prod.snd) :
    punctuationToken input = some (value, spelling, rest) := by
  cases token with
  | punct longest member => exact punctuation_of_longest longest member
  | word =>
    unfold wordValue at kind
    split at kind
    · exact False.elim ((by decide : Terminal.ident ∉ punctuation.map Prod.snd) kind)
    · rename_i entry found
      have disjoint : ∀ e ∈ wordTokens, e.2 ∉ punctuation.map Prod.snd := by decide
      exact False.elim (disjoint entry (List.mem_of_find?_eq_some found) kind)
  | integer => exact False.elim ((by decide : Terminal.integer ∉ punctuation.map Prod.snd) kind)
  | string => exact False.elim ((by decide : Terminal.stringLiteral ∉ punctuation.map Prod.snd) kind)
  | byte => exact False.elim ((by decide : Terminal.byteLiteral ∉ punctuation.map Prod.snd) kind)
  | label => exact False.elim ((by decide : Terminal.label ∉ punctuation.map Prod.snd) kind)

def punct (input : List Nat) : Option (LosslessValue × List Nat × List Nat) :=
  (punctuationToken input).map fun (value, spelling, rest) => (.parsed value, spelling, rest)

def lexFailure (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (issue : ConcreteSpec.StageInterface.LexIssue) : Refusal :=
  let stop := (input.head?.map pos.advance).getD pos
  .source (.lexical issue (pos.span stop fileId))

/-- Select a range of source scalars, preserving UTF-8 byte and line coordinates.
A missing scalar at EOF has an empty range. -/
def literalFailure (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (offset width : Nat) (issue : ConcreteSpec.StageInterface.LexIssue) : Refusal :=
  let (before, rest) := input.splitAt offset
  let start := before.foldl Position.advance pos
  let stop := (rest.take width).foldl Position.advance start
  .source (.lexical issue (start.span stop fileId))

def integerFailure (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (radix : Radix) (digits : List Nat) (reason : IntegerError) : Refusal :=
  let (offset, width) := match reason with
    | .missingDigits _ => (radix.basePrefix.length, 1)
    | .leadingZero => (1, 1)
    | .invalidSuffix suffix => (radix.basePrefix.length + digits.length, suffix.length)
  literalFailure fileId pos input offset width (.integer reason)

/-- On overflow the first two digits are already available. A decimal leading
zero fails at the second digit, before a later resource boundary. -/
def digitRunFailure (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (radix : Radix) (digitInput : List Nat) (limit : Nat) : Refusal :=
  if 1 < limit ∧ ¬ DigitsAccepted radix (digitInput.take 2) then
    integerFailure fileId pos input radix [] .leadingZero
  else literalFailure fileId pos input (radix.basePrefix.length + limit) 1 (.digitLimit limit)

def byteFailure (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (reason : ByteError) : Refusal :=
  let offset := match reason with
    | .invalidRaw _ => 1
    | .invalidEscape _ => 2
    | .unterminated => 3
  literalFailure fileId pos input offset 1 (.byte reason)

/-- Once label recognition has also failed, a quote still commits the scanner
to a byte literal. A valid raw byte leaves only the closing quote to check. -/
def unrecognizedToken (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat) : Refusal :=
  match input with
  | 39 :: c :: _ =>
    if ByteRaw c then literalFailure fileId pos input 2 1 (.byte .unterminated)
    else byteFailure fileId pos input (.invalidRaw c)
  | [39] => literalFailure fileId pos input 1 1 (.byte .unterminated)
  | _ => lexFailure fileId pos input .character

/-- The bytes an encoding refusal covers: the whole scalar for a refused U+FEFF (`EF BB BF`, the
same three bytes the manifest's syntax refusal cites for a byte-order mark), otherwise the byte the
decoder stopped at. -/
def encodingWidth : DecodeReason → Nat
  | .bom => 3
  | _ => 1

def encodingFailure (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) (error : DecodeError) : Refusal :=
  let pos : Position := (src.data.toList.take error.offset).foldl (fun p b => p.advanceByte b.toNat) {}
  let stop := ((src.data.toList.drop error.offset).take (encodingWidth error.reason)).foldl
    (fun p b => p.advanceByte b.toNat) pos
  .source (.lexical (.encoding error.reason) (pos.span stop fileId))

def nextToken (fileId : ConcreteSpec.Core.FileId) (input : List Nat) (pos : Position) :
    Except Refusal (LosslessValue × List Nat × List Nat) := do
  if let some (name, rest) := identifier input then
    return (.parsed (wordValue (scalarText name)), name, rest)
  let (radix, digitInput) := splitRadix input
  let some digits := boundedDigits radix integerDigitLimit digitInput
    | throw (digitRunFailure fileId pos input radix digitInput integerDigitLimit)
  match finishIntegerDigits radix digits with
  | .ok (some i) => return (.parsed (.integer i.value radix i.suffix), i.lexeme, i.rest)
  | .error reason => throw (integerFailure fileId pos input radix digits.1 reason)
  | .ok none =>
    if let some p := punct input then return p
    if let 34 :: cs := input then
      match stringBody cs with
      | .ok (taken, decoded, rest) => return (.stringLiteral (scalarText decoded), 34 :: taken, rest)
      | .error reason => throw (literalFailure fileId pos input (1 + reason.2) 1 (.string reason.1))
    match byteLiteral input with
    | .error reason => throw (byteFailure fileId pos input reason)
    | .ok (some (lexeme, decoded, rest)) => return (.byteLiteral (UInt8.ofNat decoded), lexeme, rest)
    | .ok none =>
      if let some (lexeme, rest) := label input then return (.label (scalarText lexeme.tail), lexeme, rest)
      else throw (unrecognizedToken fileId pos input)

-- The budget is one step per input scalar. Every successful step consumes at least one.
def tokens (fileId : ConcreteSpec.Core.FileId) : Nat → List Nat → Position → Bool → List Piece → Except Refusal (List Piece)
  | _, [], _, _, acc => .ok acc.reverse
  | 0, _, _, _, _ => .error (.internal "lexer exhausted its progress bound")
  | fuel + 1, input@(c :: cs), pos, comment, acc => do
    if comment && c != 10 && c != 13 then
      if decide (CommentRaw c) then
        let stop := pos.advance c
        tokens fileId fuel cs stop true (extendComment fileId pos stop acc)
      else throw (lexFailure fileId pos input .comment)
    else if whitespace? c then
      let stop := pos.advance c
      tokens fileId fuel cs stop false (recordSpace fileId pos stop acc)
    else if let 47 :: 47 :: rest := input then
      let stop := (pos.advance 47).advance 47
      tokens fileId fuel rest stop true (.lineComment (pos.span stop fileId) :: acc)
    else
      let (value, lexeme, rest) ← nextToken fileId input pos
      let stop := lexeme.foldl Position.advance pos
      tokens fileId fuel rest stop false (.token value (pos.span stop fileId) :: acc)

/-- Reassemble contiguous ranges in a single traversal of the original bytes. -/
private def replay : List Piece → List UInt8 → List UInt8 → List UInt8
  | [], _, acc => acc.reverse
  | piece :: rest, bytes, acc =>
    let width := piece.span.stop - piece.span.start
    let (raw, tail) := bytes.splitAt width
    replay rest tail (raw.reverseAux acc)

/-- Decoded payloads are tied to the independent scalar-level lexical judgments. -/
def LosslessValue.Payload (value : LosslessValue) (input spelling rest : List Nat) : Prop :=
  match value with
  | .parsed (.fixed kind _) => kind ≠ .stringLiteral ∧ kind ≠ .byteLiteral ∧ kind ≠ .label
  | .parsed _ => True
  | .stringLiteral text => ∃ body decoded, input = 34 :: body ∧
      StringBody body (decoded, rest) ∧ text = scalarText decoded
  | .byteLiteral byte => ∃ decoded, ByteLiteral input (spelling, decoded, rest) ∧
      byte = UInt8.ofNat decoded
  | .label name => Label input (spelling, rest) ∧ name = scalarText spelling.tail

private theorem punct_sound {input lexeme rest : List Nat} {value : LosslessValue}
    (h : punct input = some (value, lexeme, rest)) :
    Tokenizes input lexeme rest value.parserValue ∧ value.Payload input lexeme rest := by
  cases hm : longestMatch punctuationScalars input with
  | none => simp [punct, punctuationToken, hm] at h
  | some pair =>
    obtain ⟨spelling, tail⟩ := pair
    cases hf : punctuation.attach.find? (fun e => e.val.1 == scalarText spelling) with
    | none => simp [punct, punctuationToken, hm, hf] at h
    | some entry =>
      obtain ⟨⟨s, kind⟩, hmemb⟩ := entry
      have heq := List.find?_some hf
      change (s == scalarText spelling) = true at heq
      have same := eq_of_beq heq
      subst s
      simp [punct, punctuationToken, hm, hf] at h
      obtain ⟨rfl, rfl, rfl⟩ := h
      refine ⟨.punct (hm ▸ longestMatch_sound punctuationScalars input) hmemb, ?_⟩
      have allowed : ∀ entry ∈ punctuation,
          entry.2 ≠ .stringLiteral ∧ entry.2 ≠ .byteLiteral ∧ entry.2 ≠ .label := by decide
      exact allowed _ hmemb

theorem stringBody_suffix {input : List Nat} {out : List Nat × List Nat}
    (h : StringBody input out) : ∃ taken, input = taken ++ out.2 := by
  induction h with
  | close rest => exact ⟨[34], rfl⟩
  | raw _ _ ih =>
    obtain ⟨taken, rfl⟩ := ih
    exact ⟨_ :: taken, rfl⟩
  | escape _ _ ih =>
    obtain ⟨taken, rfl⟩ := ih
    exact ⟨92 :: _ :: taken, rfl⟩

private theorem nextToken_payload {fileId} {input lexeme rest : List Nat} {pos : Position}
    {value : LosslessValue} (h : nextToken fileId input pos = .ok (value, lexeme, rest)) :
    Tokenizes input lexeme rest value.parserValue ∧ value.Payload input lexeme rest := by
  unfold nextToken at h
  split at h
  · rename_i name tail hi
    cases Except.ok.inj h
    refine ⟨.word (identifier_sound hi), ?_⟩
    unfold wordValue
    split
    · trivial
    · rename_i entry found
      exact (show ∀ e ∈ wordTokens, e.2 ≠ .stringLiteral ∧ e.2 ≠ .byteLiteral ∧ e.2 ≠ .label by decide)
        entry (List.mem_of_find?_eq_some found)
  · cases hb : boundedDigits (splitRadix input).1 integerDigitLimit (splitRadix input).2 with
    | none => simp [hb] at h
    | some digitOut =>
      simp only [hb] at h
      split at h
      · rename_i i hi
        cases Except.ok.inj h
        have hi' : integerDigits (splitRadix input).1 (splitRadix input).2 = .ok (some i) := by
          simpa only [integerDigits, boundedDigits_eq hb] using hi
        obtain ⟨digits, suffixInput, suffix, hrun, hacc, hident, hsuffix, he, hv⟩ :=
          integerDigits_witness hi'
        rw [he, hv]
        refine ⟨?_, trivial⟩
        exact Eq.mpr (congrArg (fun src => Tokenizes src _ _ _) (splitRadix_spec input))
          (.integer hrun hacc hident hsuffix)
      · contradiction
      · split at h
        · rename_i p hp
          cases Except.ok.inj h
          exact punct_sound hp
        · split at h
          · rename_i body _ _ _
            cases hs : stringBody body with
            | error _ =>
              rw [hs] at h
              contradiction
            | ok pair =>
              obtain ⟨taken, decoded, tail⟩ := pair
              simp [hs, pure, Except.pure] at h
              obtain ⟨rfl, rfl, rfl⟩ := h
              obtain ⟨hbody, split⟩ := stringBody_sound hs
              exact ⟨.string hbody (by rw [split]; rfl), ⟨_, _, rfl, hbody, rfl⟩⟩
          ·
            split at h
            · contradiction
            · rename_i spelling decoded tail hb
              cases Except.ok.inj h
              exact ⟨.byte (byteLiteral_sound hb), ⟨_, byteLiteral_sound hb, rfl⟩⟩
            · rename_i hb
              split at h
              · rename_i spelling tail hl
                cases Except.ok.inj h
                refine ⟨.label (label_sound hl) ?_, ⟨label_sound hl, rfl⟩⟩
                intro bytes decoded tail hbyte
                rw [byteLiteral_complete hbyte] at hb
                simp at hb
              · contradiction

theorem nextToken_sound {fileId} {input lexeme rest : List Nat} {pos : Position}
    {value : LosslessValue} (h : nextToken fileId input pos = .ok (value, lexeme, rest)) :
    Tokenizes input lexeme rest value.parserValue :=
  (nextToken_payload h).1

private theorem advance_width {c : Nat} {chunk : List UInt8}
    (h : Utf8.Encodes c chunk) (pos : Position) :
    (pos.advance c).byte = pos.byte + chunk.length := by
  have hw : (if c < 0x80 then 1 else if c < 0x800 then 2
      else if c < 0x10000 then 3 else 4) = chunk.length := by
    by_cases h1 : c < 0x80 <;> by_cases h2 : c < 0x800 <;> by_cases h3 : c < 0x10000
    all_goals
      simp only [h1, h2, h3, ite_false, ite_true]
      unfold Utf8.Encodes at h
      split at h <;> simp only [Utf8.one_iff, Utf8.two_iff, Utf8.three_iff, Utf8.four_iff] at h <;>
        simp only [List.length_cons, List.length_nil] <;> omega
  by_cases hcr : (c == 13) = true <;> by_cases hlf : (c == 10) = true <;>
    simp [Position.advance, ConcreteSpec.Core.Position.step, hw, hcr, hlf]

theorem decoded_width {bytes : List UInt8} {cs : List Nat}
    (h : Utf8.Decodes bytes cs) (pos : Position) :
    (cs.foldl Position.advance pos).byte = pos.byte + bytes.length := by
  induction h generalizing pos with
  | nil => simp
  | cons enc _ ih => simp [ih, advance_width enc, Nat.add_assoc]

/-- A digit run longer than two digits keeps its leading-zero verdict on its first two digits. -/
private theorem digitsAccepted_take_two {radix : Radix} {a b : Nat} {rest : List Nat}
    (h : DigitsAccepted radix (a :: b :: rest)) : DigitsAccepted radix [a, b] := by
  by_cases ha : a = 48
  · subst ha
    exact h
  · simp [DigitsAccepted]

theorem digitRun_split {radix : Radix} {input digits rest : List Nat}
    (h : DigitRun radix input digits rest) : input = digits ++ rest := by
  induction h with
  | stop => rfl
  | cons _ _ ih => simp [ih]

private theorem identBody_split {input body rest : List Nat} (h : IdentBody input body rest) :
    input = body ++ rest := by
  induction h with
  | stop => rfl
  | cons _ _ ih => simp [ih]

theorem token_split {input spelling rest : List Nat} {value : TokenValue}
    (h : Tokenizes input spelling rest value) : input = spelling ++ rest ∧ spelling ≠ [] := by
  cases h with
  | word h =>
    cases h with
    | intro _ hb => exact ⟨congrArg (_ :: ·) (identBody_split hb), by simp⟩
  | integer hrun hacc hbody _ =>
    refine ⟨by rw [digitRun_split hrun, identBody_split hbody]; simp [List.append_assoc], ?_⟩
    rename_i radix digitInput digits suffixInput suffix rest ty
    cases digits <;> simp_all [DigitsAccepted]
  | string hb he =>
    refine ⟨he, ?_⟩
    intro hn
    obtain ⟨taken, htake⟩ := stringBody_suffix hb
    simp only [hn, List.nil_append] at he
    have lengths := congrArg List.length htake
    simp only [List.length_append, ← he, List.length_cons] at lengths
    omega
  | byte h => cases h <;> exact ⟨rfl, by simp⟩
  | label h _ =>
    cases h with
    | intro h => cases h with
      | intro _ hb => exact ⟨congrArg (39 :: _ :: ·) (identBody_split hb), by simp⟩
  | punct h _ => cases h with | some _ hn he _ => exact ⟨he, hn⟩

/-- The suffix is the actual remaining decoded input. An open comment is used
only while scanning; the public stream requires every piece to be closed. -/
inductive PieceMeaning (fileId : ConcreteSpec.Core.FileId) (start : Position) : Bool → List Nat → List Nat → Piece → Prop
  | whitespace {spelling rest} : spelling ≠ [] → (∀ c ∈ spelling, Whitespace c) →
      PieceMeaning fileId start false spelling rest
        (.whitespace (start.span (spelling.foldl Position.advance start) fileId))
  | comment {openComment body rest} :
      (∀ c ∈ body, c ≠ 10 ∧ c ≠ 13 ∧ CommentRaw c) →
      (openComment = false → LineComment (47 :: 47 :: (body ++ rest)) rest) →
      PieceMeaning fileId start openComment (47 :: 47 :: body) rest
        (.lineComment (start.span ((47 :: 47 :: body).foldl Position.advance start) fileId))
  | token {spelling rest value} :
      Trivia (spelling ++ rest) (spelling ++ rest) →
      Tokenizes (spelling ++ rest) spelling rest value.parserValue →
      value.Payload (spelling ++ rest) spelling rest →
      PieceMeaning fileId start false spelling rest (.token value (start.span (spelling.foldl Position.advance start) fileId))

/-- Each consecutive byte slice decodes to the scalars that determine the piece's
kind, payload and location. The cursor advances by those same scalars. -/
inductive PieceStream (fileId : ConcreteSpec.Core.FileId) : Position → List UInt8 → List Nat → List Piece → Prop
  | nil {pos} : PieceStream fileId pos [] [] []
  | cons {pos chunk bytes spelling suffix piece rest} :
      Utf8.Decodes chunk spelling → PieceMeaning fileId pos false spelling suffix piece →
      PieceStream fileId (spelling.foldl Position.advance pos) bytes suffix rest →
      PieceStream fileId pos (chunk ++ bytes) (spelling ++ suffix) (piece :: rest)

private inductive Scanned (fileId : ConcreteSpec.Core.FileId) : Bool → List Nat → List Nat → Position → List Piece → Prop
  | nil {rest} : Scanned fileId false [] rest {} []
  | cons {openComment consumed pos spelling suffix piece pieces} :
      Scanned fileId false consumed (spelling ++ suffix) pos pieces →
      PieceMeaning fileId pos openComment spelling suffix piece →
      Scanned fileId openComment (consumed ++ spelling) suffix
        (spelling.foldl Position.advance pos) (piece :: pieces)

private theorem commentBody_prepend {body rest : List Nat}
    (raw : ∀ c ∈ body, c ≠ 10 ∧ c ≠ 13 ∧ CommentRaw c)
    (stop : CommentBody rest rest) : CommentBody (body ++ rest) rest := by
  induction body with
  | nil => exact stop
  | cons c cs ih =>
    obtain ⟨lf, cr, valid⟩ := raw c (by simp)
    exact .cons lf cr valid (ih (fun d hd => raw d (by simp [hd])))

private theorem Scanned.finish {fileId : ConcreteSpec.Core.FileId} {openComment consumed suffix pos acc}
    (h : Scanned fileId openComment consumed suffix pos acc)
    (stop : openComment = true → CommentBody suffix suffix) :
    Scanned fileId false consumed suffix pos acc := by
  cases openComment with
  | false => exact h
  | true =>
    cases h with
    | cons hs hm =>
      cases hm with
      | comment hb _ => exact .cons hs (.comment hb (fun _ => .intro (commentBody_prepend hb (stop rfl))))

private theorem Scanned.space {fileId : ConcreteSpec.Core.FileId} {consumed pos acc c cs}
    (h : Scanned fileId false consumed (c :: cs) pos acc) (hc : Whitespace c) :
    Scanned fileId false (consumed ++ [c]) cs (pos.advance c) (recordSpace fileId pos (pos.advance c) acc) := by
  have fresh : PieceMeaning fileId pos false [c] cs (.whitespace (pos.span (pos.advance c) fileId)) :=
    .whitespace (by simp) (by simpa using hc)
  cases h with
  | nil => exact .cons .nil fresh
  | @cons _ pre start spelling _ piece pieces hs hm =>
    cases hm with
    | @whitespace spelling _ _ hw =>
      have hw' : ∀ d ∈ spelling ++ [c], Whitespace d := by
        simp only [List.mem_append, List.mem_singleton]
        intro d hd
        rcases hd with hd | rfl
        · exact hw d hd
        · exact hc
      have hs' : Scanned fileId false pre ((spelling ++ [c]) ++ cs) start pieces := by
        simpa only [List.append_assoc, List.singleton_append] using hs
      simpa only [recordSpace, List.append_assoc, List.foldl_append, List.foldl_cons,
        List.foldl_nil, Position.span] using Scanned.cons hs' (.whitespace (by simp) hw')
    | comment hb stop => exact .cons (.cons hs (.comment hb stop)) fresh
    | token trivia ht hp => exact .cons (.cons hs (.token trivia ht hp)) fresh

private theorem Scanned.comment {fileId : ConcreteSpec.Core.FileId} {consumed pos acc c cs}
    (h : Scanned fileId true consumed (c :: cs) pos acc) (hc : c ≠ 10 ∧ c ≠ 13 ∧ CommentRaw c) :
    Scanned fileId true (consumed ++ [c]) cs (pos.advance c) (extendComment fileId pos (pos.advance c) acc) := by
  cases h with
  | @cons _ pre start spelling _ piece pieces hs hm =>
    cases hm with
    | @comment _ body _ hb _ =>
      have hb' : ∀ d ∈ body ++ [c], d ≠ 10 ∧ d ≠ 13 ∧ CommentRaw d := by
        simp only [List.mem_append, List.mem_singleton]
        intro d hd
        rcases hd with hd | rfl
        · exact hb d hd
        · exact hc
      have hs' : Scanned fileId false pre ((47 :: 47 :: (body ++ [c])) ++ cs) start pieces := by
        simpa only [List.cons_append, List.append_assoc, List.singleton_append, List.nil_append] using hs
      simpa only [extendComment, ← List.cons_append, List.append_assoc, List.foldl_append,
        List.foldl_cons, List.foldl_nil, Position.span] using
          Scanned.cons hs' (.comment hb' (by simp) :
            PieceMeaning fileId start true (47 :: 47 :: (body ++ [c])) cs _)

private theorem tokens_scanned (fileId : ConcreteSpec.Core.FileId) (fuel : Nat) (input consumed : List Nat) (pos : Position)
    (comment : Bool) (acc out : List Piece) (h : tokens fileId fuel input pos comment acc = .ok out)
    (ha : Scanned fileId comment consumed input pos acc) :
    Scanned fileId false (consumed ++ input) [] (input.foldl Position.advance pos) out.reverse := by
  induction fuel generalizing input consumed pos comment acc with
  | zero =>
    cases input with
    | nil => cases Except.ok.inj h; simpa using ha.finish (fun _ => .eof)
    | cons => contradiction
  | succ fuel ih =>
    cases input with
    | nil => cases Except.ok.inj h; simpa using ha.finish (fun _ => .eof)
    | cons c cs =>
      simp only [tokens] at h
      split at h
      · rename_i hc
        have hcontinue : comment = true ∧ c ≠ 10 ∧ c ≠ 13 := by
          simpa [Bool.and_eq_true, and_assoc] using hc
        obtain ⟨rfl, hlf, hcr⟩ := hcontinue
        split at h
        · rename_i hraw
          simpa only [List.append_assoc, List.singleton_append, List.foldl_cons] using
            ih cs (consumed ++ [c]) (pos.advance c) true _ h
              (ha.comment ⟨hlf, hcr, of_decide_eq_true hraw⟩)
        · contradiction
      · rename_i hstop
        have closed := ha.finish (by
          intro hc
          have newline : c = 10 ∨ c = 13 := by
            simp [hc] at hstop
            omega
          rcases newline with rfl | rfl
          · exact .lf cs
          · exact .cr cs)
        split at h
        · rename_i hw
          simpa only [List.append_assoc, List.singleton_append, List.foldl_cons] using
            ih cs (consumed ++ [c]) (pos.advance c) false _ h
              (closed.space ((whitespace?_iff c).mp hw))
        · rename_i hw
          split at h
          · rename_i tail he
            cases he
            simpa only [List.append_assoc, List.cons_append, List.nil_append, List.foldl_cons,
              List.foldl_nil] using
              ih tail (consumed ++ [47, 47]) _ true _ h
                (.cons closed (.comment (body := []) (by simp) (by simp)))
          · rename_i notComment
            cases ht : nextToken fileId (c :: cs) pos with
            | error e => simp [ht, bind, Except.bind] at h
            | ok triple =>
              obtain ⟨value, spelling, tail⟩ := triple
              simp only [ht, bind, Except.bind] at h
              obtain ⟨htoken, hp⟩ := nextToken_payload ht
              obtain ⟨he, _⟩ := token_split htoken
              have trivia : Trivia (c :: cs) (c :: cs) :=
                .stop _ (by intro d ds heq; cases heq; simpa [whitespace?_iff] using hw) notComment
              have hm : PieceMeaning fileId pos false spelling tail
                  (.token value (pos.span (spelling.foldl Position.advance pos) fileId)) :=
                .token (he ▸ trivia) (he ▸ htoken) (he ▸ hp)
              change Scanned fileId false (consumed ++ (c :: cs)) [] ((c :: cs).foldl Position.advance pos) out.reverse
              rw [he, List.foldl_append, ← List.append_assoc]
              exact ih tail _ _ false _ h (.cons (he ▸ closed) hm)

private theorem split_decodes (consumed : List Nat) {tail : List Nat} {bytes : List UInt8}
    (h : Utf8.Decodes bytes (consumed ++ tail)) :
    ∃ first last, bytes = first ++ last ∧ Utf8.Decodes first consumed ∧ Utf8.Decodes last tail := by
  induction consumed generalizing bytes with
  | nil => exact ⟨[], bytes, rfl, .nil, h⟩
  | cons c cs ih =>
    cases h with
    | @cons _ chunk rest _ hc hr =>
      obtain ⟨first, last, rfl, hf, hl⟩ := ih hr
      exact ⟨chunk ++ first, last, (List.append_assoc ..).symm, .cons hc hf, hl⟩

private theorem Scanned.close {fileId : ConcreteSpec.Core.FileId} {openComment consumed pos suffix pieces}
    (h : Scanned fileId openComment consumed suffix pos pieces) (closed : openComment = false)
    {bytes rest tail} (hd : Utf8.Decodes bytes consumed) (ht : PieceStream fileId pos rest suffix tail) :
    PieceStream fileId {} (bytes ++ rest) (consumed ++ suffix) (pieces.reverse ++ tail) := by
  induction h generalizing bytes rest tail with
  | nil => cases hd; exact ht
  | @cons openComment pre start spelling suffix piece pieces hs hm ih =>
    subst openComment
    obtain ⟨first, last, rfl, hf, hl⟩ := split_decodes pre hd
    simpa only [List.append_assoc, List.reverse_cons, List.singleton_append] using
      ih rfl hf (PieceStream.cons hl hm ht)

theorem PieceMeaning.span_eq {fileId : ConcreteSpec.Core.FileId} {pos openComment spelling suffix piece}
    (h : PieceMeaning fileId pos openComment spelling suffix piece) :
    piece.span = pos.span (spelling.foldl Position.advance pos) fileId := by
  cases h <;> rfl

theorem PieceMeaning.spelling_nonempty {fileId : ConcreteSpec.Core.FileId}
    {pos openComment spelling suffix piece} (h : PieceMeaning fileId pos openComment spelling suffix piece) :
    spelling ≠ [] := by
  cases h with
  | whitespace ne _ => exact ne
  | comment => simp
  | token _ ht _ => exact (token_split ht).2

/-- One copy of the exact bytes, scoped to all ranges in this stream. -/
structure LosslessStream where
  private mk ::
  source : ByteArray
  fileId : ConcreteSpec.Core.FileId
  pieces : List Piece
  meaning : ∃ scalars, PieceStream fileId {} source.data.toList scalars pieces

def LosslessStream.parserView (stream : LosslessStream) : List Token :=
  stream.pieces.filterMap Piece.parserToken

def LosslessStream.reconstruct (stream : LosslessStream) : List UInt8 :=
  replay stream.pieces stream.source.data.toList []

private theorem PieceStream.replay_eq {fileId : ConcreteSpec.Core.FileId} {pos bytes scalars pieces} (h : PieceStream fileId pos bytes scalars pieces)
    (acc : List UInt8) : replay pieces bytes acc = acc.reverse ++ bytes := by
  induction h generalizing acc with
  | nil => simp [replay]
  | @cons pos chunk bytes spelling suffix piece rest hd hm _ ih =>
    simp only [replay, hm.span_eq, Position.span, decoded_width hd, Nat.add_sub_cancel_left,
      List.splitAt_eq, List.take_left, List.drop_left]
    rw [ih, List.reverseAux_eq, List.reverse_append, List.reverse_reverse, List.append_assoc]

/-- The ranges form an ordered, gap-free partition of the retained bytes. -/
theorem LosslessStream.reconstruct_eq (stream : LosslessStream) :
    stream.reconstruct = stream.source.data.toList := by
  simpa only [LosslessStream.reconstruct, List.reverse_nil, List.nil_append] using
    stream.meaning.choose_spec.replay_eq []

/-- The stream of a successful decode and scan. -/
def LosslessStream.ofScan {src : ByteArray} {fileId : ConcreteSpec.Core.FileId} {cs : List Nat}
    {pieces : List Piece} (decoded : checkSource src.data.toList = .ok cs)
    (scanned : tokens fileId cs.length cs {} false [] = .ok pieces) : LosslessStream :=
  ⟨src, fileId, pieces, by
    have scan := tokens_scanned fileId cs.length cs [] {} false [] pieces scanned .nil
    refine ⟨cs, ?_⟩
    simpa using scan.close rfl (checkSource_sound decoded).1 (.nil (pos := cs.foldl Position.advance {}))⟩

@[simp] theorem LosslessStream.ofScan_pieces {src : ByteArray} {fileId : ConcreteSpec.Core.FileId}
    {cs : List Nat} {pieces : List Piece} (decoded : checkSource src.data.toList = .ok cs)
    (scanned : tokens fileId cs.length cs {} false [] = .ok pieces) :
    (LosslessStream.ofScan decoded scanned).pieces = pieces := rfl

def lexLossless (src : ByteArray) (fileId : ConcreteSpec.Core.FileId := ⟨0⟩) : Except Refusal LosslessStream :=
  match hs : checkSource src.data.toList with
  | .error e => .error (encodingFailure src fileId e)
  | .ok cs =>
    match ht : tokens fileId cs.length cs {} false [] with
    | .error e => .error e
    | .ok _ => .ok (.ofScan hs ht)

def lex (src : ByteArray) (fileId : ConcreteSpec.Core.FileId := ⟨0⟩) : Except Refusal (List Token) :=
  (lexLossless src fileId).map LosslessStream.parserView

theorem lexLossless_origin {src : ByteArray} {fileId : ConcreteSpec.Core.FileId}
    {stream : LosslessStream} (h : lexLossless src fileId = .ok stream) :
    stream.source = src ∧ stream.fileId = fileId := by
  unfold lexLossless at h
  split at h
  · contradiction
  · split at h
    · contradiction
    · cases Except.ok.inj h
      exact ⟨rfl, rfl⟩

/-- A successful stream reconstructs the exact source bytes from its stored ranges. -/
theorem lexLossless_roundTrip {src : ByteArray} {fileId : ConcreteSpec.Core.FileId} {stream : LosslessStream}
    (h : lexLossless src fileId = .ok stream) : stream.reconstruct = src.data.toList := by
  rw [stream.reconstruct_eq, (lexLossless_origin h).1]

/-- Every emitted piece is justified by a consecutive slice of the original UTF-8
bytes and the independent lexical judgments for its decoded scalars. -/
theorem lexLossless_pieces {src : ByteArray} {fileId : ConcreteSpec.Core.FileId} {stream : LosslessStream}
    (h : lexLossless src fileId = .ok stream) :
    ∃ scalars, PieceStream fileId {} src.data.toList scalars stream.pieces := by
  obtain ⟨hs, hf⟩ := lexLossless_origin h
  rw [← hs, ← hf]
  exact stream.meaning

/-- Every piece retains the stream's file-table index after extraction. -/
theorem PieceStream.pieceFileId {fileId : ConcreteSpec.Core.FileId} {pos bytes scalars pieces}
    (meaning : PieceStream fileId pos bytes scalars pieces) {piece : Piece}
    (member : piece ∈ pieces) : piece.span.fileId = fileId := by
  induction meaning with
  | nil => simp at member
  | cons _ hm _ ih =>
    rcases List.mem_cons.mp member with rfl | tail
    · rw [hm.span_eq]
      rfl
    · exact ih tail

section ProjectLexer
open ConcreteSpec.Core.SourcePathSpan

/-- The issuing table resolves the file and supplies all bytes for its pieces. -/
structure ProjectStream (project : Project) (fileId : ConcreteSpec.Core.FileId) where
  file : File
  pieces : List Piece
  issued : project.fileAt fileId = some file
  meaning : ∃ scalars, PieceStream fileId {} file.source.toBytes scalars pieces

/-- Resolve a file in the issuing table and lex its exact bytes. The stream
retains the loaded file, so it shares the source already held by the project. -/
def lexProject (project : Project) (fileId : ConcreteSpec.Core.FileId) :
    Except Refusal (ProjectStream project fileId) :=
  match hf : project.fileAt fileId with
  | none => .error (.internal s!"unknown project file ID {fileId.index}")
  | some file =>
    let bytes : ByteArray := ⟨file.source.toBytes.toArray⟩
    match hs : lexLossless bytes fileId with
    | .error e => .error e
    | .ok stream => .ok ⟨file, stream.pieces, hf, by simpa [bytes] using lexLossless_pieces hs⟩

/-- Issue a range for source rebinding only from a piece belonging to this stream. -/
def ProjectStream.scopePiece {project : Project} {fileId : ConcreteSpec.Core.FileId}
    (stream : ProjectStream project fileId) (piece : Piece) (_member : piece ∈ stream.pieces) :
    Option (ScopedSpan project) :=
  projectSpanAt project fileId piece.span.start piece.span.stop

end ProjectLexer

private theorem prependTrivia {fileId : ConcreteSpec.Core.FileId} {pos : Position} {taken input : List Nat} {out : List Token}
    (prepend : ∀ {rest}, Trivia input rest → Trivia (taken ++ input) rest)
    (h : TokenStream fileId (taken.foldl Position.advance pos) input out) :
    TokenStream fileId pos (taken ++ input) out := by
  cases h with
  | eof h => exact .eof (prepend h)
  | @cons _ trivia remaining lexeme rest value out ht htkn hs =>
    have ht' : Trivia ((taken ++ trivia) ++ remaining) remaining := by
      rw [List.append_assoc]
      exact prepend ht
    rw [← List.append_assoc]
    simpa only [List.foldl_append] using TokenStream.cons
      (pos := pos) (trivia := taken ++ trivia) ht' htkn
      (by simpa only [List.foldl_append] using hs)

-- Inside a comment, expose the consumed body separately so its opener can turn it
-- into trivia. The position of the remaining stream includes every consumed scalar.
private theorem tokens_sound (fileId : ConcreteSpec.Core.FileId) (fuel : Nat) (input : List Nat) (pos : Position)
    (comment : Bool) (acc out : List Piece) (h : tokens fileId fuel input pos comment acc = .ok out) :
    ∃ suffix, out.filterMap Piece.parserToken = acc.reverse.filterMap Piece.parserToken ++ suffix ∧
      if comment then ∃ body rest, input = body ++ rest ∧ CommentBody input rest ∧
        TokenStream fileId (body.foldl Position.advance pos) rest suffix
      else TokenStream fileId pos input suffix := by
  induction fuel generalizing input pos comment acc out with
  | zero =>
    cases input with
    | nil =>
      cases Except.ok.inj h
      have eof : TokenStream fileId pos [] [] := .eof (.stop [] (by simp) (by simp))
      refine ⟨[], by simp, ?_⟩
      cases comment
      · exact eof
      · exact ⟨[], [], rfl, .eof, eof⟩
    | cons c cs => contradiction
  | succ fuel ih =>
    cases input with
    | nil =>
      cases Except.ok.inj h
      have eof : TokenStream fileId pos [] [] := .eof (.stop [] (by simp) (by simp))
      refine ⟨[], by simp, ?_⟩
      cases comment
      · exact eof
      · exact ⟨[], [], rfl, .eof, eof⟩
    | cons c cs =>
      cases comment
      · simp only [tokens, Bool.false_and, Bool.false_eq_true, ↓reduceIte] at h
        split at h
        · rename_i hw
          obtain ⟨suffix, he, hs⟩ := ih cs (pos.advance c) false (recordSpace fileId pos (pos.advance c) acc) out h
          exact ⟨suffix, by simpa only [recordSpace_view] using he, prependTrivia (taken := [c])
            (Trivia.whitespace ((whitespace?_iff c).mp hw)) hs⟩
        · rename_i hw
          split at h
          · rename_i tail heq
            cases heq
            obtain ⟨suffix, he, body, rest, hb, hc, hs⟩ :=
              ih tail ((pos.advance 47).advance 47) true
                (.lineComment (pos.span ((pos.advance 47).advance 47) fileId) :: acc) out h
            simp [List.filterMap_cons, Piece.parserToken] at he
            have hs' : TokenStream fileId pos ((47 :: 47 :: body) ++ rest) suffix :=
              prependTrivia (fun ht => by
                simp only [List.cons_append, ← hb]
                exact .comment (.intro hc) ht) hs
            exact ⟨suffix, by simpa only [List.filterMap_reverse] using he, by simpa only [Bool.false_eq_true, ↓reduceIte, List.cons_append, ← hb] using hs'⟩
          · rename_i hn
            cases ht : nextToken fileId (c :: cs) pos with
            | error e => simp [ht, bind, Except.bind] at h
            | ok triple =>
              obtain ⟨value, lexeme, tail⟩ := triple
              let stop := lexeme.foldl Position.advance pos
              let piece := Piece.token value (pos.span stop fileId)
              let tok : Token := ⟨value.parserValue, pos.span stop fileId⟩
              simp only [ht, bind, Except.bind] at h
              obtain ⟨suffix, he, hs⟩ := ih tail stop false (piece :: acc) out h
              refine ⟨tok :: suffix, by simpa [piece, tok, Piece.parserToken, List.append_assoc] using he, ?_⟩
              exact TokenStream.cons (trivia := [])
                (.stop _ (by intro d ds heq; cases heq; simpa [whitespace?_iff] using hw) hn)
                (nextToken_sound ht) hs
      · simp only [tokens, Bool.true_and] at h
        by_cases hc : c ≠ 10 ∧ c ≠ 13
        · have hcontinue : (c != 10 && c != 13) = true := by simpa using hc
          simp only [hcontinue, ↓reduceIte] at h
          split at h
          · rename_i hraw
            obtain ⟨suffix, he, body, rest, hb, hbody, hs⟩ :=
              ih cs (pos.advance c) true (extendComment fileId pos (pos.advance c) acc) out h
            exact ⟨suffix, by simpa only [extendComment_view] using he, c :: body, rest, congrArg (c :: ·) hb,
              .cons hc.1 hc.2 (of_decide_eq_true hraw) hbody, hs⟩
          · contradiction
        · have hstop : c = 10 ∨ c = 13 := by omega
          have hcontinue : (c != 10 && c != 13) = false := by
            rcases hstop with rfl | rfl <;> decide
          have hw : Whitespace c := by rcases hstop with rfl | rfl <;> decide
          simp only [hcontinue, Bool.false_eq_true, ↓reduceIte, (whitespace?_iff c).mpr hw] at h
          obtain ⟨suffix, he, hs⟩ := ih cs (pos.advance c) false (recordSpace fileId pos (pos.advance c) acc) out h
          refine ⟨suffix, by simpa only [recordSpace_view] using he, [], c :: cs, rfl, ?_, prependTrivia (taken := [c])
            (Trivia.whitespace hw) hs⟩
          rcases hstop with rfl | rfl
          · exact .lf cs
          · exact .cr cs

/-- The lossless scanner projects to the independent parser-facing lexical relation. -/
theorem lexLossless_correct {src : ByteArray} {fileId : ConcreteSpec.Core.FileId} {result : LosslessStream}
    (h : lexLossless src fileId = .ok result) : Lexes src result.parserView fileId := by
  unfold lexLossless at h
  split at h
  · contradiction
  · rename_i cs hs
    split at h
    · contradiction
    · rename_i pieces ht
      cases Except.ok.inj h
      obtain ⟨suffix, he, stream⟩ := tokens_sound fileId cs.length cs {} false [] pieces ht
      obtain ⟨decodes, allowed, _⟩ := checkSource_sound hs
      exact ⟨cs, decodes, allowed, by simpa [LosslessStream.parserView, he] using stream⟩

/-- Every successful compiler lexing result satisfies the surface lexical relation. -/
theorem lex_correct {src : ByteArray} {fileId : ConcreteSpec.Core.FileId} {toks : List Token} (h : lex src fileId = .ok toks) :
    Lexes src toks fileId := by
  cases hs : lexLossless src fileId with
  | error e => simp [lex, hs, Except.map] at h
  | ok result =>
    simp [lex, hs, Except.map] at h
    subst toks
    exact lexLossless_correct hs

/-! The scanner before ISS-0200. The string body returned its decoding and the rest, and the token
scanner found a literal's spelling by measuring the rest of the file. The two definitions are kept as
they were, as references: `stringBody_eq_previous` and `nextToken_eq_previous` state that the change
moved no result, for every input. -/

private def previousStringPrepend (c consumed : Nat) : Except (StringError × Nat) (List Nat × List Nat) →
    Except (StringError × Nat) (List Nat × List Nat)
  | .error (reason, offset) => .error (reason, consumed + offset)
  | .ok (decoded, rest) => .ok (c :: decoded, rest)

private def previousStringBody : List Nat → Except (StringError × Nat) (List Nat × List Nat)
  | [] => .error (.unterminated, 0)
  | 34 :: rest => .ok ([], rest)
  | 92 :: escaped :: input =>
    match decodeEscape escaped with
    | some decoded => previousStringPrepend decoded 2 (previousStringBody input)
    | none => .error (.invalidEscape escaped, 1)
  | 92 :: [] => .error (.unterminated, 1)
  | c :: input =>
    if ForbiddenRaw c then .error (.rawForbidden c, 0) else previousStringPrepend c 1 (previousStringBody input)

private theorem stringPrepend_eq_previous (raw : List Nat) (c : Nat)
    (scanned : Except (StringError × Nat) (List Nat × List Nat × List Nat)) :
    (stringPrepend raw c scanned).map Prod.snd = previousStringPrepend c raw.length (scanned.map Prod.snd) := by
  cases scanned <;> rfl

/-- **The string body with its consumed scalars dropped is the one before ISS-0200**: the same decoding
and rest, and the same refusal at the same offset. -/
theorem stringBody_eq_previous (cs : List Nat) :
    (stringBody cs).map Prod.snd = previousStringBody cs := by
  induction cs using stringBody.induct with
  | case1 | case2 | case5 => rfl
  | case3 escaped input decoded found ih =>
    simp only [stringBody, previousStringBody, found, stringPrepend_eq_previous, ih, List.length_cons,
      List.length_nil]
  | case4 escaped input absent => simp only [stringBody, previousStringBody, absent, Except.map]
  | case6 c input notQuote notEscape notEnd forbidden =>
    cases input <;> simp [stringBody, previousStringBody, forbidden, Except.map]
  | case7 c input notQuote notEscape notEnd allowed ih =>
    have now : stringBody (c :: input) = stringPrepend [c] c (stringBody input) := by
      cases input <;> simp [stringBody, allowed]
    have before : previousStringBody (c :: input) = previousStringPrepend c 1 (previousStringBody input) := by
      cases input <;> simp [previousStringBody, allowed]
    rw [now, before, stringPrepend_eq_previous, ih]
    rfl

private def previousLosslessToken (fileId : ConcreteSpec.Core.FileId) (input : List Nat) (pos : Position) :
    Except Refusal (LosslessValue × List Nat × List Nat) := do
  if let some (name, rest) := identifier input then
    return (.parsed (wordValue (scalarText name)), name, rest)
  let (radix, digitInput) := splitRadix input
  let some digits := boundedDigits radix integerDigitLimit digitInput
    | throw (digitRunFailure fileId pos input radix digitInput integerDigitLimit)
  match finishIntegerDigits radix digits with
  | .ok (some i) => return (.parsed (.integer i.value radix i.suffix), i.lexeme, i.rest)
  | .error reason => throw (integerFailure fileId pos input radix digits.1 reason)
  | .ok none =>
    if let some p := punct input then return p
    if let 34 :: cs := input then
      match previousStringBody cs with
      | .ok (decoded, rest) =>
        return (.stringLiteral (scalarText decoded), input.take (input.length - rest.length), rest)
      | .error reason => throw (literalFailure fileId pos input (1 + reason.2) 1 (.string reason.1))
    match byteLiteral input with
    | .error reason => throw (byteFailure fileId pos input reason)
    | .ok (some (lexeme, decoded, rest)) => return (.byteLiteral (UInt8.ofNat decoded), lexeme, rest)
    | .ok none =>
      if let some (lexeme, rest) := label input then return (.label (scalarText lexeme.tail), lexeme, rest)
      else throw (unrecognizedToken fileId pos input)

/-- **The token scanner is the one before ISS-0200**: the same value, spelling and rest, and the same
refusal at the same span. -/
theorem nextToken_eq_previous : @nextToken = @previousLosslessToken := by
  funext fileId input pos
  unfold nextToken previousLosslessToken
  simp only [← stringBody_eq_previous]
  cases identifier input with
  | some => rfl
  | none =>
    simp only
    split
    · split
      · rfl
      · rfl
      · cases punct input with
        | some => rfl
        | none =>
          by_cases quote : ∃ cs, input = 34 :: cs
          · obtain ⟨cs, rfl⟩ := quote
            cases scanned : stringBody cs with
            | error => simp only [scanned]; rfl
            | ok out =>
              obtain ⟨taken, decoded, rest⟩ := out
              simp only [scanned, Except.map, stringBody_spelling scanned]
          · simp only
            split
            · exact (quote ⟨_, rfl⟩).elim
            · rfl
    · rfl

-- Reference projection from before the lossless stream. The optional bound
-- qualifies the exact digit runs visited by that scanner, using the full run length.
private def previousNextToken (fileId : ConcreteSpec.Core.FileId) (budget : Option Nat) (input : List Nat) (pos : Position) :
    Except Refusal (TokenValue × List Nat × List Nat) := do
  if let some (name, rest) := identifier input then
    return (wordValue (scalarText name), name, rest)
  if let some bound := budget then
    if bound < (scanDigits (splitRadix input).1 (splitRadix input).2).1.length then
      throw (digitRunFailure fileId pos input (splitRadix input).1 (splitRadix input).2 bound)
  match integerLiteral input with
  | .ok (some i) => return (.integer i.value (splitRadix input).1 i.suffix, i.lexeme, i.rest)
  | .error reason => throw (integerFailure fileId pos input (splitRadix input).1 (scanDigits (splitRadix input).1 (splitRadix input).2).1 reason)
  | .ok none =>
    if let some p := punctuationToken input then return p
    if let 34 :: cs := input then
      match previousStringBody cs with
      | .ok (_, rest) => return (.fixed .stringLiteral, input.take (input.length - rest.length), rest)
      | .error reason => throw (literalFailure fileId pos input (1 + reason.2) 1 (.string reason.1))
    match byteLiteral input with
    | .error reason => throw (byteFailure fileId pos input reason)
    | .ok (some (lexeme, _, rest)) => return (.fixed .byteLiteral, lexeme, rest)
    | .ok none =>
      if let some (lexeme, rest) := label input then return (.fixed .label, lexeme, rest)
      else throw (unrecognizedToken fileId pos input)

private def previousTokens (budget : Option Nat) (fileId : ConcreteSpec.Core.FileId) : Nat → List Nat → Position → Bool → List Token → Except Refusal (List Token)
  | _, [], _, _, acc => .ok acc.reverse
  | 0, _, _, _, _ => .error (.internal "lexer exhausted its progress bound")
  | fuel + 1, input@(c :: cs), pos, comment, acc => do
    if comment && c != 10 && c != 13 then
      if decide (CommentRaw c) then previousTokens budget fileId fuel cs (pos.advance c) true acc
      else throw (lexFailure fileId pos input .comment)
    else if whitespace? c then previousTokens budget fileId fuel cs (pos.advance c) false acc
    else if let 47 :: 47 :: rest := input then
      previousTokens budget fileId fuel rest ((pos.advance 47).advance 47) true acc
    else
      let (value, lexeme, rest) ← previousNextToken fileId budget input pos
      let stop := lexeme.foldl Position.advance pos
      previousTokens budget fileId fuel rest stop false (⟨value, pos.span stop fileId⟩ :: acc)

private def previousLex (budget : Option Nat) (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) : Except Refusal (List Token) := do
  match checkSource src.data.toList with
  | .error e => throw (encodingFailure src fileId e)
  | .ok cs => previousTokens budget fileId cs.length cs {} false []

private def projectToken (result : LosslessValue × List Nat × List Nat) :
    TokenValue × List Nat × List Nat :=
  (result.1.parserValue, result.2)

private theorem punct_projects (input : List Nat) :
    (punct input).map projectToken = punctuationToken input := by
  cases h : punctuationToken input with
  | none => simp [punct, h]
  | some triple => obtain ⟨v, s, r⟩ := triple; simp [punct, h, projectToken, LosslessValue.parserValue]

private theorem nextToken_projects (fileId : ConcreteSpec.Core.FileId) (input : List Nat) (pos : Position) :
    (nextToken fileId input pos).map projectToken =
      previousNextToken fileId (some integerDigitLimit) input pos := by
  unfold nextToken previousNextToken integerLiteral integerDigits
  cases hi : identifier input with
  | some result => cases result; simp [projectToken, LosslessValue.parserValue, pure, Except.pure, Except.map]
  | none =>
    simp only [boundedDigits_spec]
    by_cases hn : (scanDigits (splitRadix input).1 (splitRadix input).2).1.length ≤ integerDigitLimit
    · have hlt : ¬integerDigitLimit < (scanDigits (splitRadix input).1 (splitRadix input).2).1.length := by
        omega
      simp only [hn, hlt, ↓reduceIte, bind, Except.bind, pure, Except.pure]
      split
      · rfl
      · rfl
      · rw [← punct_projects input]
        cases hp : punct input with
        | some result => cases result; rfl
        | none =>
          simp only [Option.map]
          split
          · rename_i _ _ body _
            rw [← stringBody_eq_previous]
            cases hs : stringBody body with
            | ok result =>
              obtain ⟨taken, decoded, rest⟩ := result
              simp only [Except.map, projectToken, stringBody_spelling hs]
              rfl
            | error reason => rfl
          · split
            · rfl
            · rfl
            · split <;> rfl
    · have hlt : integerDigitLimit < (scanDigits (splitRadix input).1 (splitRadix input).2).1.length := by
        omega
      simp only [hn, hlt, ↓reduceIte]
      rfl

private theorem tokens_project (fileId : ConcreteSpec.Core.FileId) (fuel : Nat) (input : List Nat) (pos : Position)
    (comment : Bool) (acc : List Piece) :
    (tokens fileId fuel input pos comment acc).map (List.filterMap Piece.parserToken) =
      previousTokens (some integerDigitLimit) fileId fuel input pos comment
        (acc.filterMap Piece.parserToken) := by
  induction fuel generalizing input pos comment acc with
  | zero => cases input <;> simp [tokens, previousTokens, Except.map]
  | succ fuel ih =>
    cases input with
    | nil => simp [tokens, previousTokens, Except.map]
    | cons c cs =>
      simp only [tokens, previousTokens]
      split
      · split
        · rw [ih]
          congr 1
          simpa only [List.filterMap_reverse, List.reverse_inj] using extendComment_view fileId pos (pos.advance c) acc
        · rfl
      · split
        · rw [ih]
          congr 1
          simpa only [List.filterMap_reverse, List.reverse_inj] using recordSpace_view fileId pos (pos.advance c) acc
        · split
          · rw [ih]
            rfl
          · rw [← nextToken_projects]
            cases ht : nextToken fileId (c :: cs) pos with
            | error => rfl
            | ok result =>
              obtain ⟨value, spelling, rest⟩ := result
              exact ih rest _ false _

/-- The parser view equals the previous scanner with precisely the new digit
budget applied. The reference checks the full run; production stops at overflow. -/
theorem lex_projection (src : ByteArray) (fileId : ConcreteSpec.Core.FileId := ⟨0⟩) :
    lex src fileId = previousLex (some integerDigitLimit) src fileId := by
  unfold lex lexLossless previousLex
  split
  · rename_i error hs
    rw [hs]
    rfl
  · rename_i cs hs
    conv => rhs; rw [hs]
    have h := tokens_project fileId cs.length cs {} false []
    split
    · rename_i error ht
      simpa only [ht, Except.map, List.filterMap_nil] using h
    · rename_i pieces ht
      simpa only [ht, Except.map, List.filterMap_nil, LosslessStream.parserView, LosslessStream.ofScan_pieces] using h

/-! These controls reduce the production entry points in the kernel. -/

private def literalRefusal (text : String) (start stop : Nat) (issue : ConcreteSpec.StageInterface.LexIssue) : Prop :=
  let cause := ConcreteSpec.StageInterface.RefusalCause.lexical issue ⟨start, stop, 1, start + 1, ⟨0⟩⟩
  lex text.toUTF8 = .error (.source cause) ∧ cause.rule = ⟨``ConcreteSpec.Core.Slice0Rules.Lexed, 2⟩

example : literalRefusal "01" 1 2 (.integer .leadingZero) ∧
    literalRefusal "1z" 1 2 (.integer (.invalidSuffix [122])) ∧
    literalRefusal "0x" 2 2 (.integer (.missingDigits .hexadecimal)) ∧
    literalRefusal "\"a\\q\"" 3 4 (.string (.invalidEscape 113)) ∧
    literalRefusal "\"a" 2 2 (.string .unterminated) ∧
    literalRefusal "'\\q'" 2 3 (.byte (.invalidEscape 113)) ∧
    literalRefusal "'é'" 1 3 (.byte (.invalidRaw 233)) := by
  exact ⟨⟨rfl, rfl⟩, ⟨rfl, rfl⟩, ⟨rfl, rfl⟩, ⟨rfl, rfl⟩, ⟨rfl, rfl⟩, ⟨rfl, rfl⟩, rfl, rfl⟩

private def payloadSource : ByteArray := " //é\r\n\"a\\n\" '\\t' 'loop //tail".toUTF8

example : (lexLossless payloadSource).map LosslessStream.pieces = .ok [
    .whitespace ⟨0, 1, 1, 1, ⟨0⟩⟩, .lineComment ⟨1, 5, 1, 2, ⟨0⟩⟩, .whitespace ⟨5, 7, 1, 6, ⟨0⟩⟩,
    .token (.stringLiteral "a\n") ⟨7, 12, 2, 1, ⟨0⟩⟩, .whitespace ⟨12, 13, 2, 6, ⟨0⟩⟩,
    .token (.byteLiteral 9) ⟨13, 17, 2, 7, ⟨0⟩⟩, .whitespace ⟨17, 18, 2, 11, ⟨0⟩⟩,
    .token (.label "loop") ⟨18, 23, 2, 12, ⟨0⟩⟩, .whitespace ⟨23, 24, 2, 17, ⟨0⟩⟩,
    .lineComment ⟨24, 30, 2, 18, ⟨0⟩⟩] := rfl

example : (lexLossless payloadSource).map LosslessStream.reconstruct =
    .ok payloadSource.data.toList := rfl

example : lex payloadSource = .ok [
    ⟨.fixed .stringLiteral, ⟨7, 12, 2, 1, ⟨0⟩⟩⟩, ⟨.fixed .byteLiteral, ⟨13, 17, 2, 7, ⟨0⟩⟩⟩,
    ⟨.fixed .label, ⟨18, 23, 2, 12, ⟨0⟩⟩⟩] := rfl

example : lex ("// lead\n" ++ r#"fn main()->u8{ return 255; } // tail"#).toUTF8 = .ok [
    ⟨.fixed .fn, ⟨8, 10, 2, 1, ⟨0⟩⟩⟩, ⟨.name "main", ⟨11, 15, 2, 4, ⟨0⟩⟩⟩,
    ⟨.fixed .lparen, ⟨15, 16, 2, 8, ⟨0⟩⟩⟩, ⟨.fixed .rparen, ⟨16, 17, 2, 9, ⟨0⟩⟩⟩,
    ⟨.fixed .arrow, ⟨17, 19, 2, 10, ⟨0⟩⟩⟩, ⟨.fixed .u8, ⟨19, 21, 2, 12, ⟨0⟩⟩⟩,
    ⟨.fixed .lbrace, ⟨21, 22, 2, 14, ⟨0⟩⟩⟩, ⟨.fixed .return_, ⟨23, 29, 2, 16, ⟨0⟩⟩⟩,
    ⟨.integer 255 .decimal none, ⟨30, 33, 2, 23, ⟨0⟩⟩⟩,
    ⟨.fixed .semi, ⟨33, 34, 2, 26, ⟨0⟩⟩⟩, ⟨.fixed .rbrace, ⟨35, 36, 2, 28, ⟨0⟩⟩⟩] := rfl

example : lex "01bad".toUTF8 = .error (.source (.lexical (.integer .leadingZero) ⟨1, 2, 1, 2, ⟨0⟩⟩)) := rfl

example : boundedDigits .hexadecimal 2 [97, 102, 117, 56] = some ([97, 102], [117, 56]) := rfl
example : boundedDigits .hexadecimal 2 [97, 102, 48, 117, 56] = none := rfl

end Concrete.Lex

namespace Concrete.Lex
open ConcreteSpec.Surface0

/-- Every scanner refusal is a typed lexical source cause, covering both
lexical syntax/encoding errors and the scanner's `.digitLimit` resource refusal. -/
def scannerFailure : Refusal → Prop
  | .source (.lexical ..) => True
  | _ => False

/-! ### Where reading a refused unit stops

`UnitStop` fixes the span of every lexical refusal other than encoding errors and the digit limit:
the scalars `inner` of the refused unit that are read first, then the scalars `cited` the refusal
points at. It is stated over the lexical relation's own judgments, one case per kind of unit.
Each unit has one stop (`UnitStop.unique`). -/

/-- Reading the string body `body` stops after `offset` scalars: at its end, at a raw scalar
strings forbid, or at a scalar that names no escape. -/
inductive StringStop : List Nat → Nat → Prop
  | unterminated : StringStop [] 0
  | escapeEnd : StringStop [92] 1
  | forbidden {c : Nat} {rest : List Nat} : c ≠ 34 → c ≠ 92 → ForbiddenRaw c → StringStop (c :: rest) 0
  | escape {escaped : Nat} {rest : List Nat} : (∀ decoded, ¬ StringEscape escaped decoded) →
      StringStop (92 :: escaped :: rest) 1
  | raw {c offset : Nat} {rest : List Nat} : StringRaw c → StringStop rest offset →
      StringStop (c :: rest) (1 + offset)
  | escaped {escaped decoded offset : Nat} {rest : List Nat} : StringEscape escaped decoded →
      StringStop rest offset → StringStop (92 :: escaped :: rest) (2 + offset)

/-- `unit` is the radix prefix of `radix` followed by `input`; a decimal reading is not available
when the text starts with another radix's prefix. -/
def SelectsRadix (unit : List Nat) (radix : Radix) (input : List Nat) : Prop :=
  unit = radix.basePrefix ++ input ∧
    (radix = .decimal → ∀ other : Radix, other ≠ .decimal → ¬ other.basePrefix <+: unit)

/-- Reading the refused text `unit` gets through `inner` and stops at `cited`. A missing part at
the end of the file is cited as no scalars. -/
inductive UnitStop : List Nat → List Nat → List Nat → Prop
  /-- A scalar no comment admits raw. -/
  | comment {raw rest : List Nat} {c : Nat} : (∀ d ∈ raw, d ≠ 10 ∧ d ≠ 13 ∧ CommentRaw d) →
      c ≠ 10 → c ≠ 13 → ¬ CommentRaw c → UnitStop (47 :: 47 :: raw ++ c :: rest) (47 :: 47 :: raw) [c]
  /-- A radix prefix with no digit of that radix after it: what stands in the digit's place. -/
  | missingDigits {unit input : List Nat} {radix : Radix} : SelectsRadix unit radix input →
      radix ≠ .decimal → (∀ c cs, input = c :: cs → ¬ BaseDigit radix c) →
      UnitStop unit radix.basePrefix (input.take 1)
  /-- A decimal run of two or more digits starting with zero: its second digit. -/
  | leadingZero {c : Nat} {rest : List Nat} : BaseDigit .decimal c → UnitStop (48 :: c :: rest) [48] [c]
  /-- Digits followed by a word that is no integer suffix: that whole word. -/
  | suffix {unit input digits suffixInput suffix rest : List Nat} {radix : Radix} :
      SelectsRadix unit radix input → DigitRun radix input digits suffixInput →
      DigitsAccepted radix digits → IdentBody suffixInput suffix rest →
      (∀ ty, ¬ SuffixAccepted suffix ty) → UnitStop unit (radix.basePrefix ++ digits) suffix
  /-- A string whose body stops (`StringStop`): the scalar there. -/
  | string {body : List Nat} {offset : Nat} : StringStop body offset →
      UnitStop (34 :: body) (34 :: body.take offset) ((body.drop offset).take 1)
  /-- A quote at the end of the file. -/
  | quoteEnd : UnitStop [39] [39] []
  /-- A quote and a backslash at the end of the file. -/
  | byteEscapeEnd : UnitStop [39, 92] [39, 92] []
  /-- A byte escape that is not decided: the scalar naming it. -/
  | byteEscape {escaped : Nat} {rest : List Nat} : (∀ decoded, ¬ ByteEscape escaped decoded) →
      UnitStop (39 :: 92 :: escaped :: rest) [39, 92] [escaped]
  /-- A byte escape without its closing quote: what stands in the quote's place. -/
  | byteEscapeOpen {escaped decoded : Nat} {rest : List Nat} : ByteEscape escaped decoded →
      (∀ tail, rest ≠ 39 :: tail) → UnitStop (39 :: 92 :: escaped :: rest) [39, 92, escaped] (rest.take 1)
  /-- A quoted scalar no byte literal admits raw. -/
  | byteRaw {c : Nat} {rest : List Nat} : c ≠ 92 → ¬ ByteRaw c → UnitStop (39 :: c :: rest) [39] [c]
  /-- A quoted scalar without its closing quote: what stands in the quote's place. -/
  | byteOpen {c : Nat} {rest : List Nat} : ByteRaw c → (∀ tail, rest ≠ 39 :: tail) →
      UnitStop (39 :: c :: rest) [39, c] (rest.take 1)
  /-- Text that starts no comment, number, string or quoted form: its first scalar. -/
  | character {unit : List Nat} : (∀ body, unit ≠ 47 :: 47 :: body) →
      (∀ c rest, unit = c :: rest → ¬ BaseDigit .decimal c ∧ c ≠ 34 ∧ c ≠ 39) →
      UnitStop unit [] (unit.take 1)

private theorem stringBody_stop {cs : List Nat} {reason : StringError} {offset : Nat}
    (h : stringBody cs = .error (reason, offset)) : StringStop cs offset := by
  have shifted {c : Nat} {raw : List Nat} {r : Except (StringError × Nat) (List Nat × List Nat × List Nat)}
      {reason offset} (h : stringPrepend raw c r = .error (reason, offset)) :
      ∃ before, r = .error (reason, before) ∧ offset = raw.length + before := by
    cases r with
    | error e =>
      cases h
      exact ⟨_, rfl, rfl⟩
    | ok => cases h
  induction cs using stringBody.induct generalizing reason offset with
  | case1 => cases h; exact .unterminated
  | case2 => cases h
  | case3 escaped input decoded found ih =>
    simp only [stringBody, found] at h
    obtain ⟨_, before, rfl⟩ := shifted h
    exact .escaped (decodeEscape_sound found) (ih before)
  | case4 escaped input absent =>
    simp only [stringBody, absent] at h
    cases h
    refine .escape fun decoded is => ?_
    rw [decodeEscape_complete is] at absent
    cases absent
  | case5 => cases h; exact .escapeEnd
  | case6 c input notQuote notEscape notEnd raw =>
    have notSlash : c ≠ 92 := by
      intro same
      cases input with
      | nil => exact notEnd same rfl
      | cons escaped tail => exact notEscape escaped tail same rfl
    simp only [stringBody, raw, ↓reduceIte] at h
    cases h
    exact .forbidden notQuote notSlash raw
  | case7 c input notQuote notEscape notEnd raw ih =>
    have notSlash : c ≠ 92 := by
      intro same
      cases input with
      | nil => exact notEnd same rfl
      | cons escaped tail => exact notEscape escaped tail same rfl
    simp only [stringBody, raw, ↓reduceIte] at h
    obtain ⟨_, before, rfl⟩ := shifted h
    exact .raw ⟨notQuote, notSlash, raw⟩ (ih before)

private theorem StringStop.stringBody {cs : List Nat} {offset : Nat} (h : StringStop cs offset) :
    ∃ reason, stringBody cs = .error (reason, offset) := by
  induction h with
  | unterminated | escapeEnd => exact ⟨_, rfl⟩
  | @forbidden c _ notQuote notSlash raw =>
    exact ⟨.rawForbidden c, by simp [Lex.stringBody, notSlash, raw]⟩
  | @escape escaped _ undecided =>
    have absent : decodeEscape escaped = none := by
      cases found : decodeEscape escaped with
      | none => rfl
      | some decoded => exact (undecided _ (decodeEscape_sound found)).elim
    exact ⟨.invalidEscape escaped, by simp [Lex.stringBody, absent]⟩
  | raw is _ ih =>
    obtain ⟨reason, found⟩ := ih
    exact ⟨reason, by simp [Lex.stringBody, is.1, is.2.1, is.2.2, found, stringPrepend]⟩
  | escaped is _ ih =>
    obtain ⟨reason, found⟩ := ih
    exact ⟨reason, by simp [Lex.stringBody, decodeEscape_complete is, found, stringPrepend]⟩

private theorem splitRadix_selects (input : List Nat) :
    SelectsRadix input (splitRadix input).1 (splitRadix input).2 := by
  refine ⟨splitRadix_spec input, fun decimal other notDecimal ⟨rest, same⟩ => ?_⟩
  subst same
  cases other with
  | decimal => exact notDecimal rfl
  | binary | octal | hexadecimal => cases decimal

private theorem SelectsRadix.splitRadix {unit input : List Nat} {radix : Radix}
    (h : SelectsRadix unit radix input) : splitRadix unit = (radix, input) := by
  obtain ⟨rfl, only⟩ := h
  cases radix with
  | binary | octal | hexadecimal => rfl
  | decimal =>
    have none (other : Radix) (ne : other ≠ .decimal) := only rfl other ne
    change Lex.splitRadix input = (.decimal, input)
    unfold Lex.splitRadix
    split
    · exact (none .binary nofun ⟨_, rfl⟩).elim
    · exact (none .octal nofun ⟨_, rfl⟩).elim
    · exact (none .hexadecimal nofun ⟨_, rfl⟩).elim
    · rfl

/-- The stop the scanner's own functions compute for a refused unit; `UnitStop.computed` proves
every stop is this one, which is how stops are unique. -/
private def stopOf : List Nat → List Nat × List Nat
  | 47 :: 47 :: body =>
    let admitted := fun c => decide (c ≠ 10 ∧ c ≠ 13 ∧ CommentRaw c)
    (47 :: 47 :: body.takeWhile admitted, (body.dropWhile admitted).take 1)
  | 34 :: body =>
    match stringBody body with
    | .error (_, offset) => (34 :: body.take offset, (body.drop offset).take 1)
    | .ok _ => ([], [])
  | [39] => ([39], [])
  | [39, 92] => ([39, 92], [])
  | 39 :: 92 :: escaped :: rest =>
    if (decodeByteEscape escaped).isSome then ([39, 92, escaped], rest.take 1) else ([39, 92], [escaped])
  | 39 :: c :: rest => if ByteRaw c then ([39, c], rest.take 1) else ([39], [c])
  | unit =>
    let (radix, input) := splitRadix unit
    let (digits, suffixInput) := scanDigits radix input
    if digits = [] then
      if radix = .decimal then ([], unit.take 1) else (radix.basePrefix, input.take 1)
    else if DigitsAccepted radix digits then (radix.basePrefix ++ digits, (scanIdentBody suffixInput).1)
    else ([48], (unit.drop 1).take 1)

/-- A unit whose first scalar is a decimal digit is read as a number. -/
private theorem stopOf_digit {c : Nat} {rest : List Nat} (digit : BaseDigit .decimal c) :
    stopOf (c :: rest) =
      let (radix, input) := splitRadix (c :: rest)
      let (digits, suffixInput) := scanDigits radix input
      if digits = [] then
        if radix = .decimal then ([], [c]) else (radix.basePrefix, input.take 1)
      else if DigitsAccepted radix digits then (radix.basePrefix ++ digits, (scanIdentBody suffixInput).1)
      else ([48], rest.take 1) := by
  have low : 48 ≤ c := digit.1
  have high : c ≤ 57 := digit.2
  unfold stopOf
  split <;> first | rfl | (rename_i same; cases same; omega)

private theorem UnitStop.computed {unit inner cited : List Nat} (h : UnitStop unit inner cited) :
    stopOf unit = (inner, cited) := by
  cases h with
  | @comment raw rest c admitted notLF notCR bad =>
    have split : ∀ xs : List Nat, (∀ d ∈ xs, d ≠ 10 ∧ d ≠ 13 ∧ CommentRaw d) →
        (xs ++ c :: rest).takeWhile (fun c => decide (c ≠ 10 ∧ c ≠ 13 ∧ CommentRaw c)) = xs ∧
        (xs ++ c :: rest).dropWhile (fun c => decide (c ≠ 10 ∧ c ≠ 13 ∧ CommentRaw c)) = c :: rest := by
      intro xs all
      induction xs with
      | nil => simp [bad]
      | cons x xs ih =>
        have here := all x List.mem_cons_self
        have tail := ih fun d member => all d (List.mem_cons_of_mem _ member)
        simp only [List.cons_append, List.takeWhile_cons, List.dropWhile_cons, here, ne_eq,
          not_false_eq_true, and_self, decide_true, ↓reduceIte, tail]
    obtain ⟨taken, left⟩ := split raw admitted
    simp only [List.cons_append, stopOf, taken, left, List.take_succ_cons, List.take_zero]
  | @missingDigits _ input radix selects notDecimal noDigit =>
    have none : scanDigits radix input = ([], input) := scanDigits_complete (.stop _ noDigit)
    have split := selects.splitRadix
    obtain ⟨rfl, -⟩ := selects
    have head : ∃ cs, radix.basePrefix ++ input = 48 :: cs := by
      cases radix with
      | decimal => exact (notDecimal rfl).elim
      | binary | octal | hexadecimal => exact ⟨_, rfl⟩
    obtain ⟨cs, same⟩ := head
    rw [same] at split ⊢
    rw [stopOf_digit (by decide), split]
    simp only [none, ↓reduceIte, notDecimal]
  | @leadingZero c rest digit =>
    have split : splitRadix (48 :: c :: rest) = (.decimal, 48 :: c :: rest) := by
      have low : 48 ≤ c := digit.1
      have high : c ≤ 57 := digit.2
      unfold Lex.splitRadix
      split <;> first | (rename_i same; cases same; omega) | rfl
    refine (stopOf_digit (by decide)).trans ?_
    rw [split]
    have zero : BaseDigit .decimal 48 := by decide
    simp only [scanDigits, zero, digit, ↓reduceIte, reduceCtorEq, DigitsAccepted, ne_eq,
      not_true_eq_false, List.take_succ_cons, List.take_zero]
  | @suffix _ input digits suffixInput suffix rest radix selects run accepted ident refused =>
    have split := selects.splitRadix
    have digitsRead := scanDigits_complete run
    have identRead := scanIdentBody_complete ident
    obtain ⟨rfl, -⟩ := selects
    have some' : digits ≠ [] := by rintro rfl; exact accepted
    have head : ∃ c cs, radix.basePrefix ++ input = c :: cs ∧ BaseDigit .decimal c := by
      cases radix with
      | binary | octal | hexadecimal => exact ⟨48, _, rfl, by decide⟩
      | decimal =>
        cases run with
        | stop => exact (some' rfl).elim
        | cons digit _ => exact ⟨_, _, rfl, digit⟩
    obtain ⟨c, cs, same, digit⟩ := head
    rw [same] at split ⊢
    rw [stopOf_digit digit, split]
    simp only [digitsRead, some', ↓reduceIte, accepted, identRead]
  | string stop =>
    obtain ⟨reason, found⟩ := stop.stringBody
    simp only [stopOf, found]
  | quoteEnd | byteEscapeEnd => rfl
  | @byteEscape escaped rest undecided =>
    have absent : decodeByteEscape escaped = none := by
      cases found : decodeByteEscape escaped with
      | none => rfl
      | some decoded => exact (undecided _ (decodeByteEscape_sound found)).elim
    simp [stopOf, absent]
  | byteEscapeOpen is _ => simp [stopOf, decodeByteEscape_complete is]
  | @byteRaw c rest notSlash notRaw =>
    unfold stopOf
    split <;> simp_all
  | @byteOpen c rest raw _ =>
    have notSlash := raw.2.2.2
    unfold stopOf
    split <;> simp_all
  | character noComment start =>
    cases unit with
    | nil => rfl
    | cons c rest =>
      obtain ⟨notDigit, notString, notQuote⟩ := start c rest rfl
      have split : splitRadix (c :: rest) = (.decimal, c :: rest) := by
        unfold Lex.splitRadix
        split <;> first
          | (rename_i same; cases same; exact (notDigit (by decide)).elim)
          | rfl
      unfold stopOf
      split
      · rename_i same; exact (noComment _ same).elim
      · rename_i same; exact (notString (List.cons.inj same).1).elim
      iterate 4 rename_i same; exact (notQuote (List.cons.inj same).1).elim
      rw [split]
      simp only [scanDigits, notDigit, ↓reduceIte, List.take_succ_cons, List.take_zero]

/-- **A refused unit has one stop.** -/
theorem UnitStop.unique {unit inner cited inner' cited' : List Nat} (h : UnitStop unit inner cited)
    (h' : UnitStop unit inner' cited') : inner = inner' ∧ cited = cited' := by
  have same := h.computed.symm.trans h'.computed
  exact ⟨congrArg Prod.fst same, congrArg Prod.snd same⟩

/-- The refusal `e` of the text `input`, which starts at `pos`, is a lexical one; unless it is the
digit limit, its span is the text's stop (`UnitStop`). -/
private def InUnit (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (e : Refusal) : Prop :=
  ∃ inner cited issue,
    e = .source (.lexical issue ((inner.foldl Position.advance pos).span
      (cited.foldl Position.advance (inner.foldl Position.advance pos)) fileId)) ∧
    ((∀ limit, issue ≠ .digitLimit limit) → UnitStop input inner cited)

private theorem InUnit.scannerFailure {fileId : ConcreteSpec.Core.FileId} {pos : Position}
    {input : List Nat} {e : Refusal} (h : InUnit fileId pos input e) : scannerFailure e := by
  obtain ⟨_, _, _, rfl, -⟩ := h
  trivial

private theorem literalFailure_inUnit (fileId : ConcreteSpec.Core.FileId) (pos : Position)
    {input : List Nat} {offset width : Nat} {issue : ConcreteSpec.StageInterface.LexIssue}
    (stop : (∀ limit, issue ≠ .digitLimit limit) →
      UnitStop input (input.take offset) ((input.drop offset).take width)) :
    InUnit fileId pos input (literalFailure fileId pos input offset width issue) :=
  ⟨_, _, issue, by simp only [literalFailure, List.splitAt_eq], stop⟩

/-- A nonempty digit run is refused only in decimal, for a leading zero before another digit. -/
private theorem digitsRefused_zero {radix : Radix} {digits : List Nat} (some' : digits ≠ [])
    (refused : ¬ DigitsAccepted radix digits) :
    radix = .decimal ∧ ∃ c more, digits = 48 :: c :: more := by
  unfold DigitsAccepted at refused
  split at refused
  · exact (some' rfl).elim
  · exact (refused trivial).elim
  · rename_i tail notOne
    cases tail with
    | nil => exact (notOne rfl).elim
    | cons c more => exact ⟨Decidable.not_not.mp refused, c, more, rfl⟩
  · exact (refused trivial).elim

private theorem integerFailure_inUnit (fileId : ConcreteSpec.Core.FileId) (pos : Position)
    {input digitInput : List Nat} {radix : Radix} {reason : IntegerError}
    (selects : SelectsRadix input radix digitInput)
    (failed : finishIntegerDigits radix (scanDigits radix digitInput) = .error reason) :
    InUnit fileId pos input (integerFailure fileId pos input radix (scanDigits radix digitInput).1 reason) := by
  have run := scanDigits_sound radix digitInput
  generalize scanDigits radix digitInput = out at run failed
  obtain ⟨digits, suffixInput⟩ := out
  have ident := scanIdentBody_sound suffixInput
  have same := selects.1
  unfold finishIntegerDigits at failed
  dsimp only at failed run
  split at failed
  · split at failed
    · cases failed
    · rename_i notDecimal
      cases failed
      refine literalFailure_inUnit fileId pos fun _ => ?_
      rw [same, List.take_left, List.drop_left, ← same]
      cases run with
      | stop _ noDigit => exact .missingDigits selects notDecimal noDigit
  · split at failed
    · rename_i accepted
      split at failed
      · cases failed
      · rename_i unknown
        cases failed
        refine literalFailure_inUnit fileId pos fun _ => ?_
        have parts : input = (radix.basePrefix ++ digits) ++
            ((scanIdentBody suffixInput).1 ++ (scanIdentBody suffixInput).2) := by
          rw [same, digitRun_split run, List.append_assoc]
          congr 2
          exact identBody_split ident
        have length : radix.basePrefix.length + digits.length = (radix.basePrefix ++ digits).length :=
          List.length_append.symm
        dsimp only
        rw [length]
        conv => arg 2; rw [parts, List.take_left]
        conv => arg 3; rw [parts, List.drop_left, List.take_left]
        refine .suffix selects run accepted ident fun ty is => ?_
        rw [decodeSuffix_complete is] at unknown
        cases unknown
    · rename_i refused
      cases failed
      have decimal := digitsRefused_zero (radix := radix) (digits := digits)
        (by assumption) refused
      obtain ⟨rfl, c, more, rfl⟩ := decimal
      refine literalFailure_inUnit fileId pos fun _ => ?_
      cases run with
      | cons _ run =>
        cases run with
        | cons digit _ =>
          rw [same]
          exact .leadingZero digit

private theorem byteFailure_inUnit (fileId : ConcreteSpec.Core.FileId) (pos : Position)
    {input : List Nat} {reason : ByteError} (failed : byteLiteral input = .error reason) :
    InUnit fileId pos input (byteFailure fileId pos input reason) := by
  have decided {escaped decoded : Nat} (found : decodeByteEscape escaped = some decoded) :=
    decodeByteEscape_sound found
  have undecided {escaped : Nat} (absent : decodeByteEscape escaped = none) (decoded : Nat) :
      ¬ ByteEscape escaped decoded := fun is => by
    rw [decodeByteEscape_complete is] at absent
    cases absent
  unfold byteLiteral at failed
  split at failed
  · split at failed <;> cases failed
    rename_i absent
    exact literalFailure_inUnit (offset := 2) fileId pos fun _ => .byteEscape (undecided absent)
  · rename_i escaped rest notClosed
    split at failed <;> cases failed
    · rename_i _ found
      exact literalFailure_inUnit (offset := 3) fileId pos fun _ =>
        .byteEscapeOpen (decided found) fun tail same => notClosed tail same
    · rename_i absent
      exact literalFailure_inUnit (offset := 2) fileId pos fun _ => .byteEscape (undecided absent)
  · cases failed
    exact literalFailure_inUnit (offset := 3) fileId pos fun _ => .byteEscapeEnd
  · rename_i c rest notEscape
    split at failed <;> cases failed
    rename_i raw
    exact literalFailure_inUnit (offset := 1) fileId pos fun _ =>
      .byteRaw (by rintro rfl; exact notEscape rfl) raw
  · cases failed

/-- Every refusal of one token other than the digit limit is located at the stop of the text the
token was to be read from. -/
private theorem nextToken_inUnit {fileId : ConcreteSpec.Core.FileId}
    {input : List Nat} {pos : Position} {e : Refusal} (noComment : ∀ body, input ≠ 47 :: 47 :: body)
    (h : nextToken fileId input pos = .error e) : InUnit fileId pos input e := by
  unfold nextToken at h
  cases hi : identifier input with
  | some result => cases result; simp [hi, Pure.pure, Except.pure] at h
  | none =>
    simp only [hi] at h
    have selects := splitRadix_selects input
    cases hr : splitRadix input with
    | mk radix digitInput =>
      rw [hr] at selects
      simp only [hr] at h
      cases hb : boundedDigits radix integerDigitLimit digitInput with
      | none =>
        simp only [hb, throw, throwThe, MonadExceptOf.throw] at h
        cases h
        unfold digitRunFailure
        split
        · rename_i zero
          obtain ⟨same, -⟩ := selects
          have run := scanDigits_sound radix digitInput
          rw [boundedDigits_spec] at hb
          split at hb
          · cases hb
          rename_i long
          have two : 2 ≤ (scanDigits radix digitInput).1.length := by
            have := show integerDigitLimit = 1024 from rfl
            omega
          generalize scanDigits radix digitInput = out at run two
          obtain ⟨digits, suffixInput⟩ := out
          have prefixTwo : digitInput.take 2 = digits.take 2 := by
            rw [digitRun_split run, List.take_append_of_le_length two]
          obtain ⟨rfl, c, more, first⟩ := digitsRefused_zero (digits := digits.take 2)
            (by intro none; rw [List.take_eq_nil_iff] at none; rcases none with none | none
                · omega
                · subst none; exact absurd two (by simp)) (prefixTwo ▸ zero.2)
          refine literalFailure_inUnit fileId pos fun _ => ?_
          cases run with
          | stop => exact absurd two (by simp)
          | cons _ run =>
            cases run with
            | stop => exact absurd two (by simp)
            | cons digit _ =>
              cases first
              rw [same]
              exact .leadingZero digit
        · exact literalFailure_inUnit fileId pos fun notLimit => (notLimit _ rfl).elim
      | some digits =>
        obtain rfl := boundedDigits_eq hb
        simp only [hb] at h
        cases hf : finishIntegerDigits radix (scanDigits radix digitInput) with
        | error reason =>
          simp only [hf, throw, throwThe, MonadExceptOf.throw] at h
          cases h
          exact integerFailure_inUnit fileId pos selects hf
        | ok res =>
          cases res with
          | some i => simp [hf, Pure.pure, Except.pure] at h
          | none =>
            have notDigit : ∀ c rest, input = c :: rest → ¬ BaseDigit .decimal c := by
              rintro c rest rfl digit
              have run := scanDigits_sound radix digitInput
              unfold finishIntegerDigits at hf
              split at hf
              · rename_i empty
                split at hf
                · rename_i decimal
                  subst decimal
                  obtain ⟨same, -⟩ := selects
                  change _ = digitInput at same
                  subst same
                  rw [empty] at run
                  generalize (scanDigits .decimal (c :: rest)).2 = after at run
                  cases run with
                  | stop _ noDigit => exact noDigit _ _ rfl digit
                · cases hf
              · split at hf
                · dsimp only at hf
                  split at hf <;> cases hf
                · cases hf
            simp only [hf] at h
            cases hp : punct input with
            | some p => simp [hp, Pure.pure, Except.pure] at h
            | none =>
              simp only [hp] at h
              have tail : (∀ rest, input ≠ 34 :: rest) →
                  ((match byteLiteral input with
                  | .error reason => Except.error (byteFailure fileId pos input reason)
                  | .ok (some (lexeme, decoded, rest)) =>
                    Except.ok (LosslessValue.byteLiteral (UInt8.ofNat decoded), lexeme, rest)
                  | .ok none =>
                    if let some (lexeme, rest) := label input then
                      Except.ok (LosslessValue.label (scalarText lexeme.tail), lexeme, rest)
                    else Except.error (unrecognizedToken fileId pos input)) :
                    Except Refusal (LosslessValue × List Nat × List Nat)) = .error e →
                  InUnit fileId pos input e := by
                intro noString ht
                cases hbl : byteLiteral input with
                | error reason =>
                  simp only [hbl] at ht
                  cases ht
                  exact byteFailure_inUnit fileId pos hbl
                | ok res =>
                  cases res with
                  | some triple => simp [hbl] at ht
                  | none =>
                    cases hlab : label input with
                    | some pair => simp [hbl, hlab] at ht
                    | none =>
                      simp only [hbl, hlab] at ht
                      cases ht
                      obtain ⟨noEscape, open'⟩ := byteLiteral_none_iff.mp hbl
                      unfold unrecognizedToken
                      split
                      · rename_i c rest
                        have notSlash : c ≠ 92 := by rintro rfl; exact noEscape _ rfl
                        split
                        · rename_i raw
                          exact literalFailure_inUnit fileId pos fun _ =>
                            .byteOpen raw fun tail same => open' c tail (by rw [same])
                        · rename_i raw
                          exact literalFailure_inUnit (offset := 1) fileId pos fun _ => .byteRaw notSlash raw
                      · exact literalFailure_inUnit fileId pos fun _ => .quoteEnd
                      · rename_i notQuoted notQuote
                        refine ⟨[], input.take 1, .character, ?_, fun _ => .character noComment fun c rest same =>
                          ⟨notDigit c rest same, fun is => noString rest (is ▸ same), fun is => ?_⟩⟩
                        · cases input <;> rfl
                        · subst is
                          cases rest with
                          | nil => exact notQuote same
                          | cons d rest => exact notQuoted d rest same
              cases input with
              | nil =>
                exact tail nofun (by simpa [Bind.bind, Except.bind, Pure.pure, Except.pure,
                  throw, throwThe, MonadExceptOf.throw] using h)
              | cons c cs =>
                by_cases hq : c = 34
                · subst hq
                  cases hs : stringBody cs with
                  | ok pair =>
                    cases pair
                    simp [hs, Pure.pure, Except.pure] at h
                  | error reason =>
                    simp only [hs, Bind.bind, Except.bind,
                      throw, throwThe, MonadExceptOf.throw] at h
                    cases h
                    refine literalFailure_inUnit fileId pos fun _ => ?_
                    rw [Nat.add_comm 1]
                    exact .string (stringBody_stop hs)
                · split at h
                  · rename_i _ heq; cases heq; exact (hq rfl).elim
                  · exact tail (fun rest same => hq (List.cons.inj same).1) (by simpa [Bind.bind, Except.bind, Pure.pure, Except.pure,
                      throw, throwThe, MonadExceptOf.throw] using h)

private theorem tokens_failure {fileId : ConcreteSpec.Core.FileId} (fuel : Nat)
    (input : List Nat) (pos : Position) (comment : Bool) (acc : List Piece) {e : Refusal}
    (bound : input.length ≤ fuel) (h : tokens fileId fuel input pos comment acc = .error e) :
    scannerFailure e := by
  induction fuel generalizing input pos comment acc with
  | zero =>
    have : input = [] := List.length_eq_zero_iff.mp (by omega)
    subst input
    contradiction
  | succ fuel ih =>
    cases input with
    | nil => contradiction
    | cons c cs =>
      simp only [List.length_cons] at bound
      simp only [tokens] at h
      split at h
      · split at h
        · exact ih _ _ _ _ (by omega) h
        · cases h; trivial
      · split at h
        · exact ih _ _ _ _ (by omega) h
        · split at h
          · rename_i tail eqn
            cases eqn
            simp only [List.length_cons] at bound
            exact ih _ _ _ _ (by omega) h
          · rename_i noComment
            cases ht : nextToken fileId (c :: cs) pos with
            | error err =>
              simp [ht, Bind.bind, Except.bind] at h
              subst err
              exact (nextToken_inUnit noComment ht).scannerFailure
            | ok result =>
              obtain ⟨value, spelling, rest⟩ := result
              have ⟨he, hn⟩ := token_split (nextToken_sound ht)
              have lengths := congrArg List.length he
              simp only [List.length_cons, List.length_append] at lengths
              have positive := List.length_pos_iff.mpr hn
              exact ih rest _ _ _ (by omega) (by simpa [ht, Bind.bind, Except.bind] using h)

theorem lexLossless_failure {src : ByteArray} {fileId : ConcreteSpec.Core.FileId}
    {e : Refusal} (h : lexLossless src fileId = .error e) : scannerFailure e := by
  unfold lexLossless at h
  split at h
  · cases h; trivial
  · split at h
    · rename_i _ ht
      cases h
      exact tokens_failure _ _ _ _ _ (Nat.le_refl _) ht
    · contradiction


/-! ## Scanner completeness

`lexLossless_correct` is soundness: every scan satisfies the declarative lexical relation
`Lexes`. `lexLossless_complete` is the converse up to the scanner's resource limit: a source with
a `Lexes` derivation is scanned to exactly that token list, unless an integer digit run exceeds
`integerDigitLimit` (`Slice0Rules.WithinLimit@1`). Every other scanner refusal therefore
certifies that the source has no lexical derivation (`lexLossless_refuses_not_lexes`). -/

/-- The scanner's resource refusal: an integer digit run exceeds its configured limit. -/
def DigitLimitRefusal {α : Type} (result : Except Refusal α) : Prop :=
  ∃ limit span, result = .error (.source (.lexical (.digitLimit limit) span))

theorem identifier_of_not_start {c : Nat} {cs : List Nat} (h : ¬ IdentStart c) :
    identifier (c :: cs) = none := by
  simp [identifier, h]

theorem splitRadix_of_not_zero {c : Nat} {cs : List Nat} (h : c ≠ 48) :
    splitRadix (c :: cs) = (.decimal, c :: cs) := by
  unfold splitRadix
  split <;> simp_all

theorem boundedDigits_of_not_digit {c : Nat} {cs : List Nat} (h : ¬ BaseDigit .decimal c)
    (budget : Nat) : boundedDigits .decimal budget (c :: cs) = some ([], c :: cs) := by
  cases budget <;> simp [boundedDigits, h]

theorem finishIntegerDigits_nil (rest : List Nat) :
    finishIntegerDigits .decimal ([], rest) = .ok none := by
  simp [finishIntegerDigits]

theorem punctuationToken_of_head {c : Nat} {cs : List Nat}
    (h : ∀ token ∈ punctuationScalars, token.head? ≠ some c) : punctuationToken (c :: cs) = none := by
  have none : longestMatch punctuationScalars (c :: cs) = none := by
    refine longestMatch_complete (.none fun token member nonempty rest same => ?_)
    cases token with
    | nil => exact nonempty rfl
    | cons d ds =>
      cases same
      exact h _ member rfl
  simp [punctuationToken, none]

theorem punct_of_head {c : Nat} {cs : List Nat}
    (h : ∀ token ∈ punctuationScalars, token.head? ≠ some c) : punct (c :: cs) = none := by
  simp [punct, punctuationToken_of_head h]

private theorem punctuation_heads :
    ∀ token ∈ punctuationScalars, ∀ d ds, token = d :: ds →
      ¬ IdentStart d ∧ ¬ BaseDigit .decimal d ∧ d ≠ 34 ∧ d ≠ 39 := by
  have heads : ∀ token ∈ punctuationScalars, ∀ d ∈ token.head?,
      d ∈ ([40, 41, 123, 125, 45, 58, 61, 59, 43, 42, 47, 37] : List Nat) := by decide
  intro token member d ds same
  have listed := heads token member d (by simp [same])
  simp only [List.mem_cons, List.not_mem_nil, or_false] at listed
  rcases listed with h | h | h | h | h | h | h | h | h | h | h | h <;> subst h <;>
    decide

theorem quote_not_punct :
    (∀ token ∈ punctuationScalars, token.head? ≠ some 34) ∧
      ∀ token ∈ punctuationScalars, token.head? ≠ some 39 := by
  constructor <;> intro token member same <;> cases token with
  | nil => cases same
  | cons d ds =>
    cases same
    first
    | exact (punctuation_heads _ member _ _ rfl).2.2.1 rfl
    | exact (punctuation_heads _ member _ _ rfl).2.2.2 rfl

/-- On a single-quoted input the scanner reaches its byte-literal and label branches. -/
private theorem nextToken_quote {fileId : ConcreteSpec.Core.FileId} {pos : Position} {cs : List Nat}
    {lexeme rest : List Nat} :
    (∀ {decoded}, byteLiteral (39 :: cs) = .ok (some (lexeme, decoded, rest)) →
      nextToken fileId (39 :: cs) pos = .ok (.byteLiteral (UInt8.ofNat decoded), lexeme, rest)) ∧
    (byteLiteral (39 :: cs) = .ok none → label (39 :: cs) = some (lexeme, rest) →
      nextToken fileId (39 :: cs) pos = .ok (.label (scalarText lexeme.tail), lexeme, rest)) := by
  unfold nextToken
  rw [identifier_of_not_start (by decide)]
  simp only [splitRadix_of_not_zero (show (39 : Nat) ≠ 48 by decide),
    boundedDigits_of_not_digit (show ¬ BaseDigit .decimal 39 by decide),
    finishIntegerDigits_nil, punct_of_head quote_not_punct.2]
  refine ⟨fun byte => ?_, fun noByte named => ?_⟩
  · rw [byte]; rfl
  · rw [noByte]; dsimp only; rw [named]; rfl

/-- **One-token completeness.** Every declarative token is scanned with its spelling, suffix and
parser value, unless its digit run exceeds the scanner's limit. -/
private theorem nextToken_complete {fileId : ConcreteSpec.Core.FileId} {input lexeme rest : List Nat}
    {value : TokenValue} (pos : Position) (token : Tokenizes input lexeme rest value) :
    (∃ scanned, nextToken fileId input pos = .ok (scanned, lexeme, rest) ∧
      scanned.parserValue = value) ∨
    value.kind = .integer ∧ DigitLimitRefusal (nextToken fileId input pos) := by
  cases token with
  | word ident =>
    refine .inl ⟨.parsed (wordValue (scalarText lexeme)), ?_, rfl⟩
    unfold nextToken
    rw [identifier_complete ident]
    rfl
  | @integer radix digitInput digits suffixInput suffix rest ty hrun hacc hident hsuffix =>
    have split := splitRadix_of_integer hrun hident hsuffix
    have notIdent : identifier (radix.basePrefix ++ digitInput) = none := by
      cases radix with
      | binary | octal | hexadecimal => exact identifier_of_not_start (by decide)
      | decimal =>
        cases hrun with
        | stop => simp [DigitsAccepted] at hacc
        | cons digit _ =>
          refine identifier_of_not_start fun start => ?_
          obtain ⟨lo, hi⟩ : 48 ≤ _ ∧ _ ≤ 57 := digit
          rcases (start : (65 ≤ _ ∧ _ ≤ 90) ∨ (97 ≤ _ ∧ _ ≤ 122) ∨ _ = 95) with ⟨a, b⟩ | ⟨a, b⟩ | e <;>
            omega
    unfold nextToken
    rw [notIdent]
    simp only [split]
    cases bounded : boundedDigits radix integerDigitLimit digitInput with
    | some scanned =>
      have scannedEq : scanned = (digits, suffixInput) :=
        (boundedDigits_eq bounded).symm.trans (scanDigits_complete hrun)
      subst scannedEq
      have finished := integerDigits_complete hrun hacc hident hsuffix
      rw [integerDigits, scanDigits_complete hrun] at finished
      dsimp only
      rw [finished]
      exact .inl ⟨_, rfl, rfl⟩
    | none =>
      refine .inr ⟨rfl, ?_⟩
      have long : integerDigitLimit < digits.length := by
        have := boundedDigits_spec radix integerDigitLimit digitInput
        rw [bounded, scanDigits_complete hrun] at this
        split at this
        · cases this
        · rename_i over
          exact Nat.lt_of_not_le over
      have accepted : DigitsAccepted radix (digitInput.take 2) := by
        rw [digitRun_split hrun]
        match digits, hacc, long with
        | a :: b :: tail, hacc, _ => exact digitsAccepted_take_two hacc
      simp only [digitRunFailure, accepted, not_true, and_false, ite_false]
      exact ⟨_, _, rfl⟩
  | @string body spelling decoded rest bodyOk split =>
    unfold nextToken
    rw [identifier_of_not_start (by decide)]
    simp only [splitRadix_of_not_zero (show (34 : Nat) ≠ 48 by decide),
      boundedDigits_of_not_digit (show ¬ BaseDigit .decimal 34 by decide),
      finishIntegerDigits_nil, punct_of_head quote_not_punct.1]
    obtain ⟨taken, scanned⟩ := stringBody_complete bodyOk
    rw [scanned]
    refine .inl ⟨.stringLiteral (scalarText decoded), ?_, rfl⟩
    have spelled : lexeme = 34 :: taken :=
      List.append_cancel_right (split.symm.trans (congrArg (34 :: ·) (stringBody_sound scanned).2))
    rw [spelled]
    rfl
  | byte literal =>
    have scanned := byteLiteral_complete literal
    cases literal <;> exact .inl ⟨_, nextToken_quote.1 scanned, rfl⟩
  | label literal notByte =>
    cases literal with
    | @intro input name rest ident =>
      have noByte : byteLiteral (39 :: input) = .ok none := by
        cases ident with
        | @intro c tail body rest start _ =>
          have notQuoteEscape : c ≠ 92 := by rintro rfl; exact absurd start (by decide)
          have raw : ByteRaw c := by
            show 32 ≤ c ∧ c ≤ 126 ∧ c ≠ 39 ∧ c ≠ 92
            rcases (start : (65 ≤ c ∧ c ≤ 90) ∨ (97 ≤ c ∧ c ≤ 122) ∨ c = 95) with ⟨a, b⟩ | ⟨a, b⟩ | e <;>
              omega
          unfold byteLiteral
          split
          · rename_i h; cases h; exact absurd rfl notQuoteEscape
          · rename_i h; cases h; exact absurd rfl notQuoteEscape
          · rename_i h; cases h; exact absurd rfl notQuoteEscape
          · rename_i d tail' h
            cases h
            exact (notByte _ _ _ (.raw raw)).elim
          · rfl
      exact .inl ⟨_, nextToken_quote.2 noByte (label_complete (.intro ident)), rfl⟩
  | punct longest member =>
    have found := punctuation_of_longest longest member
    cases longest with
    | some table nonempty split _ =>
      cases lexeme with
      | nil => exact (nonempty rfl).elim
      | cons d ds =>
        subst split
        obtain ⟨notStart, notDigit, -, -⟩ := punctuation_heads _ table d ds rfl
        refine .inl ⟨.parsed (.fixed _ (punctuation_fixed member)), ?_, rfl⟩
        unfold nextToken
        rw [List.cons_append, identifier_of_not_start notStart]
        simp only [splitRadix_of_not_zero (show d ≠ 48 by rintro rfl; exact notDigit (by decide)),
          boundedDigits_of_not_digit notDigit, finishIntegerDigits_nil]
        rw [← List.cons_append]
        simp only [punct, found]
        rfl

/-- The parser tokens of the pieces the scanner has accumulated (in reverse). -/
private abbrev accView (acc : List Piece) : List Token := acc.reverse.filterMap Piece.parserToken

private theorem trivia_rest_length_le {input rest : List Nat} (h : Trivia input rest) :
    rest.length ≤ input.length := by
  induction h with
  | stop => exact Nat.le_refl _
  | whitespace _ _ ih => simp only [List.length_cons]; omega
  | comment comment _ ih => have := lineComment_rest_length_lt comment; omega

/-- The end of a maximal trivia run starts no further trivia. -/
private theorem trivia_stop {input rest : List Nat} (h : Trivia input rest) :
    (∀ c cs, rest = c :: cs → ¬ Whitespace c) ∧ ∀ cs, rest ≠ 47 :: 47 :: cs := by
  induction h with
  | stop _ notSpace notComment => exact ⟨notSpace, notComment⟩
  | whitespace _ _ ih => exact ih
  | comment _ _ ih => exact ih

private theorem prefix_cons {c : Nat} {input taken rest : List Nat} (same : c :: input = taken ++ rest)
    (shorter : rest.length ≤ input.length) : ∃ taken', taken = c :: taken' ∧ input = taken' ++ rest := by
  cases taken with
  | nil =>
    subst same
    simp at shorter
    omega
  | cons d taken' =>
    cases same
    exact ⟨taken', rfl, rfl⟩

private theorem commentBody_prefix {input rest : List Nat} (h : CommentBody input rest) :
    ∃ taken, input = taken ++ rest := by
  induction h with
  | eof | lf | cr => exact ⟨[], rfl⟩
  | cons _ _ _ _ ih => obtain ⟨taken, rfl⟩ := ih; exact ⟨_ :: taken, rfl⟩

private theorem trivia_prefix {input rest : List Nat} (h : Trivia input rest) :
    ∃ taken, input = taken ++ rest := by
  induction h with
  | stop => exact ⟨[], rfl⟩
  | whitespace _ _ ih => obtain ⟨taken, rfl⟩ := ih; exact ⟨_ :: taken, rfl⟩
  | comment comment _ ih =>
    obtain ⟨taken, rfl⟩ := ih
    cases comment with
    | intro body =>
      obtain ⟨taken', rfl⟩ := commentBody_prefix body
      exact ⟨47 :: 47 :: (taken' ++ taken), by simp⟩

/-- In a line comment the scanner consumes the comment body up to its terminator. -/
private theorem tokens_commentBody {fileId : ConcreteSpec.Core.FileId} {input rest : List Nat}
    (h : CommentBody input rest) : ∀ (fuel : Nat) (pos : Position) (acc : List Piece) (taken : List Nat),
    input = taken ++ rest → input.length ≤ fuel →
    ∃ fuel' acc', rest.length ≤ fuel' ∧ accView acc' = accView acc ∧
      tokens fileId fuel input pos true acc =
        tokens fileId fuel' rest (taken.foldl Position.advance pos) true acc' := by
  induction h with
  | eof | lf | cr =>
    intro fuel pos acc taken same bound
    cases List.self_eq_append_left.mp same
    exact ⟨fuel, acc, bound, rfl, rfl⟩
  | @cons c input rest notLf notCr raw _ ih =>
    intro fuel pos acc taken same bound
    obtain ⟨taken', rfl, rfl⟩ := prefix_cons same (by
      have := commentBody_rest_length_le ‹CommentBody input rest›; simp; omega)
    cases fuel with
    | zero => simp at bound
    | succ fuel =>
      obtain ⟨fuel', acc', bound', view, step⟩ :=
        ih fuel (pos.advance c) (extendComment fileId pos (pos.advance c) acc) taken' rfl
          (by simpa using bound)
      refine ⟨fuel', acc', bound', view.trans (extendComment_view ..), ?_⟩
      rw [List.foldl_cons, ← step]
      simp [tokens, notLf, notCr, raw]

/-- A comment ends at EOF or at a line break, where the scanner leaves comment mode. -/
private theorem tokens_close {fileId : ConcreteSpec.Core.FileId} {input rest : List Nat}
    (h : CommentBody input rest) (fuel : Nat) (pos : Position) (acc : List Piece) :
    tokens fileId fuel rest pos true acc = tokens fileId fuel rest pos false acc := by
  induction h with
  | eof => cases fuel <;> rfl
  | lf | cr => cases fuel <;> simp [tokens]
  | cons _ _ _ _ ih => exact ih

/-- The scanner consumes a maximal trivia run without emitting a parser token. -/
private theorem tokens_trivia {fileId : ConcreteSpec.Core.FileId} {input rest : List Nat}
    (h : Trivia input rest) : ∀ (fuel : Nat) (pos : Position) (acc : List Piece) (taken : List Nat),
    input = taken ++ rest → input.length ≤ fuel →
    ∃ fuel' acc', rest.length ≤ fuel' ∧ accView acc' = accView acc ∧
      tokens fileId fuel input pos false acc =
        tokens fileId fuel' rest (taken.foldl Position.advance pos) false acc' := by
  induction h with
  | stop =>
    intro fuel pos acc taken same bound
    cases List.self_eq_append_left.mp same
    exact ⟨fuel, acc, bound, rfl, rfl⟩
  | @whitespace c input rest space trivia ih =>
    intro fuel pos acc taken same bound
    obtain ⟨taken', rfl, rfl⟩ := prefix_cons same (trivia_rest_length_le trivia)
    cases fuel with
    | zero => simp at bound
    | succ fuel =>
      obtain ⟨fuel', acc', bound', view, step⟩ :=
        ih fuel (pos.advance c) (recordSpace fileId pos (pos.advance c) acc) taken' rfl
          (by simpa using bound)
      refine ⟨fuel', acc', bound', view.trans (recordSpace_view ..), ?_⟩
      rw [List.foldl_cons, ← step]
      have : whitespace? c = true := (whitespace?_iff c).mpr space
      simp [tokens, this]
  | @comment input middle rest comment trivia ih =>
    intro fuel pos acc taken same bound
    cases comment with
    | @intro body _ commentBody =>
      obtain ⟨takenBody, rfl⟩ := commentBody_prefix commentBody
      obtain ⟨takenMiddle, rfl⟩ := trivia_prefix trivia
      have takenEq : taken = 47 :: 47 :: (takenBody ++ takenMiddle) := by
        apply List.append_cancel_right (bs := rest)
        rw [← same]
        simp
      subst takenEq
      cases fuel with
      | zero => simp at bound
      | succ fuel =>
        obtain ⟨fuel₁, acc₁, bound₁, view₁, step₁⟩ :=
          tokens_commentBody commentBody fuel ((pos.advance 47).advance 47)
            (.lineComment (pos.span ((pos.advance 47).advance 47) fileId) :: acc) takenBody rfl
            (by simp at bound ⊢; omega)
        obtain ⟨fuel₂, acc₂, bound₂, view₂, step₂⟩ :=
          ih fuel₁ (takenBody.foldl Position.advance ((pos.advance 47).advance 47)) acc₁ takenMiddle rfl
            bound₁
        refine ⟨fuel₂, acc₂, bound₂, view₂.trans (view₁.trans (by simp [accView, Piece.parserToken])), ?_⟩
        rw [List.foldl_cons, List.foldl_cons, List.foldl_append, ← step₂, ← tokens_close commentBody,
          ← step₁]
        simp [tokens, whitespace?]
        exact fun white => absurd white (show ¬ Whitespace 47 by decide)

/-- **Stream completeness.** From a declarative token stream the scanner emits exactly its
tokens, unless an integer digit run exceeds the scanner's limit. -/
private theorem tokens_complete {fileId : ConcreteSpec.Core.FileId} {pos : Position}
    {input : List Nat} {toks : List Token} (h : TokenStream fileId pos input toks) :
    ∀ (fuel : Nat) (acc : List Piece), input.length ≤ fuel →
    (∃ pieces, tokens fileId fuel input pos false acc = .ok pieces ∧
      pieces.filterMap Piece.parserToken = accView acc ++ toks) ∨
    DigitLimitRefusal (tokens fileId fuel input pos false acc) := by
  induction h with
  | @eof pos input trivia =>
    intro fuel acc bound
    obtain ⟨fuel', acc', -, view, step⟩ := tokens_trivia trivia fuel pos acc input (by simp) bound
    refine .inl ⟨acc'.reverse, ?_, by simpa using view⟩
    rw [step]
    cases fuel' <;> rfl
  | @cons pos taken remaining lexeme rest value toks trivia token _ ih =>
    intro fuel acc bound
    obtain ⟨fuel', acc', bound', view, step⟩ := tokens_trivia trivia fuel pos acc taken rfl bound
    rw [step]
    obtain ⟨notSpace, notComment⟩ := trivia_stop trivia
    obtain ⟨split, nonempty⟩ := token_split token
    obtain ⟨c, cs, same⟩ : ∃ c cs, remaining = c :: cs := by
      cases lexeme with
      | nil => exact (nonempty rfl).elim
      | cons c cs => exact ⟨c, cs ++ rest, split⟩
    let start := taken.foldl Position.advance pos
    cases fuel' with
    | zero => subst same; simp at bound'
    | succ fuel'' =>
      have stepToken : tokens fileId (fuel'' + 1) remaining start false acc' =
          (do
            let (value, lexeme, rest) ← nextToken fileId remaining start
            tokens fileId fuel'' rest (lexeme.foldl Position.advance start) false
              (.token value (start.span (lexeme.foldl Position.advance start) fileId) :: acc')) := by
        subst same
        have space : whitespace? c = false := by
          cases hw : whitespace? c with
          | false => rfl
          | true => exact (notSpace c cs rfl ((whitespace?_iff c).mp hw)).elim
        cases cs with
        | nil => simp only [tokens, Bool.false_and, Bool.false_eq_true, ↓reduceIte, space]
        | cons d tail =>
          by_cases slash : c = 47 ∧ d = 47
          · obtain ⟨rfl, rfl⟩ := slash
            exact (notComment tail rfl).elim
          · simp only [tokens, Bool.false_and, Bool.false_eq_true, ↓reduceIte, space]
      rw [stepToken]
      rcases nextToken_complete start token with ⟨scanned, scan, parsed⟩ | ⟨-, limit, span, scan⟩
      · rw [scan]
        have shorter : rest.length ≤ fuel'' := by
          rw [split] at bound'
          simp only [List.length_append] at bound'
          have := List.length_pos_iff.mpr nonempty
          omega
        rcases ih fuel'' _ shorter with ⟨pieces, run, emitted⟩ | limited
        · refine .inl ⟨pieces, run, ?_⟩
          rw [emitted, accView, List.reverse_cons, List.filterMap_append, ← accView, view]
          simp [Piece.parserToken, parsed, start]
        · exact .inr limited
      · rw [scan]
        exact .inr ⟨limit, span, rfl⟩

/-- **Scanner completeness.** A source with a lexical derivation is scanned to exactly that
token list, unless an integer digit run exceeds the scanner's limit (`DigitLimitRefusal`, the
resource rule `Slice0Rules.WithinLimit@1`). -/
theorem lexLossless_complete {src : ByteArray} {fileId : ConcreteSpec.Core.FileId}
    {toks : List Token} (h : Lexes src toks fileId) :
    (∃ stream, lexLossless src fileId = .ok stream ∧ stream.parserView = toks) ∨
      DigitLimitRefusal (lexLossless src fileId) := by
  obtain ⟨cs, decodes, allowed, stream⟩ := h
  have checked := checkSource_complete decodes allowed
  unfold lexLossless
  split
  · rename_i e failed
    rw [checked] at failed
    cases failed
  · rename_i cs' scanned
    rw [checked] at scanned
    cases scanned
    rcases tokens_complete stream cs.length [] (Nat.le_refl _) with ⟨pieces, run, emitted⟩ | limited
    · split
      · rename_i e failed
        rw [run] at failed
        cases failed
      · rename_i pieces' succeeded
        rw [run] at succeeded
        cases succeeded
        exact .inl ⟨_, rfl, by simpa [LosslessStream.parserView] using emitted⟩
    · obtain ⟨limit, span, run⟩ := limited
      split
      · rename_i e failed
        rw [run] at failed
        cases failed
        exact .inr ⟨limit, span, rfl⟩
      · rename_i pieces' succeeded
        rw [run] at succeeded
        cases succeeded

/-- A scanner refusal other than the digit limit certifies that the source has no lexical
derivation, for any file identifier recorded in its spans. -/
theorem lexLossless_refuses_not_lexes {src : ByteArray} {fileId : ConcreteSpec.Core.FileId}
    {issue : ConcreteSpec.StageInterface.LexIssue} {span : Span}
    (refused : lexLossless src fileId = .error (.source (.lexical issue span)))
    (notLimit : ∀ limit, issue ≠ .digitLimit limit) (toks : List Token) :
    ¬ Lexes src toks fileId := fun lexes => by
  rcases lexLossless_complete lexes with ⟨stream, scanned, -⟩ | ⟨limit, span', limited⟩
  · rw [refused] at scanned
    cases scanned
  · rw [refused] at limited
    cases limited
    exact notLimit limit rfl

/-! ## The digit limit is a measurement

The scanner's `.digitLimit` refusal is not taken on its tag. `DigitRunExceeds` states, with the
lexical relation's judgments, what the scanner measures and where it reports it:

* reading the decoded scalars as trivia and complete tokens (`ScannedTo`) reaches an integer
  literal's radix prefix and its maximal digit run (`DigitRun`), and the run's length is not
  within the limit (`¬ Slice0Rules.WithinLimit`);
* the literal up to and including the first digit past the limit is itself an integer literal
  with no suffix (`IntegerLiteral`), so its digits are accepted in their radix: a decimal run that
  starts with two zeros is a malformed token, not a measurement;
* the reported span is that digit's (`excessDigitSpan`).

Token recognition stops at the first digit past the limit. The measurement still reads the rest of
the input: the whole file decodes to permitted scalars (`Utf8.Decodes`, checked before any token
is read), and the maximal-run judgment `DigitRun` covers the rest of the run and checks that the
scalar after it, when present, is no digit of the radix. The reported span depends only on the
file identifier, the position where the radix prefix starts (read from the scalars before it), the
radix prefix and the first `limit + 1` digits (`digitRunExceeds_located`). `lexLossless_digitLimit`
proves that every digit-limit refusal of the scanner satisfies it, with the configured limit
`integerDigitLimit` and the reported span. -/

/-- Reading `input` from a token start as trivia and complete tokens reaches `remaining`, a token
start that no trivia precedes (`Trivia.stop`). Unlike `TokenStream`, it need not reach the end of
the input. -/
inductive ScannedTo : List Nat → List Nat → Prop
  | here {trivia remaining : List Nat} :
      Trivia (trivia ++ remaining) remaining → ScannedTo (trivia ++ remaining) remaining
  | token {trivia remaining lexeme rest final : List Nat} {value : TokenValue} :
      Trivia (trivia ++ remaining) remaining → Tokenizes remaining lexeme rest value →
      ScannedTo rest final → ScannedTo (trivia ++ remaining) final

/-- The span of the first digit past `limit` in the digit run `digits` of an integer literal whose
radix prefix starts at `start`. -/
def excessDigitSpan (fileId : ConcreteSpec.Core.FileId) (start : Position) (radix : Radix)
    (digits : List Nat) (limit : Nat) : Span :=
  let first := (radix.basePrefix ++ digits.take limit).foldl Position.advance start
  first.span (((digits.drop limit).take 1).foldl Position.advance first) fileId

/-- **The digit-limit measurement.** The bytes decode to permitted scalars `before ++ literal`.
Reading them as trivia and complete tokens reaches `literal`, an integer literal's radix prefix
and maximal digit run in that radix, whose length `Slice0Rules.WithinLimit` refuses against
`limit`. The prefix of the literal through the first digit past `limit` is an integer literal, and
`span` is that digit's span in file `fileId`. -/
def DigitRunExceeds (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) (limit : Nat)
    (span : Span) : Prop :=
  ∃ scalars, Utf8.Decodes src.data.toList scalars ∧ (∀ c ∈ scalars, c ≠ 0 ∧ c ≠ 0xFEFF) ∧
    ∃ before radix digitInput digits rest, scalars = before ++ (radix.basePrefix ++ digitInput) ∧
      ScannedTo scalars (radix.basePrefix ++ digitInput) ∧ DigitRun radix digitInput digits rest ∧
      ¬ ConcreteSpec.Core.Slice0Rules.WithinLimit (digits.length, limit) ∧
      IntegerLiteral (radix.basePrefix ++ digits.take (limit + 1))
        ⟨radix.basePrefix ++ digits.take (limit + 1), positionalValue radix (digits.take (limit + 1)),
          none, []⟩ ∧
      span = excessDigitSpan fileId (before.foldl Position.advance {}) radix digits limit

private theorem scannedTo_prepend {taken input remaining : List Nat}
    (prepend : ∀ {rest}, Trivia input rest → Trivia (taken ++ input) rest)
    (h : ScannedTo input remaining) : ScannedTo (taken ++ input) remaining := by
  cases h with
  | @here trivia remaining ht =>
    have ht' : Trivia ((taken ++ trivia) ++ remaining) remaining := by
      rw [List.append_assoc]
      exact prepend ht
    rw [← List.append_assoc]
    exact .here ht'
  | @token trivia remaining' lexeme rest final value ht htkn hs =>
    have ht' : Trivia ((taken ++ trivia) ++ remaining') remaining' := by
      rw [List.append_assoc]
      exact prepend ht
    rw [← List.append_assoc]
    exact .token ht' htkn hs

private theorem literalFailure_issue {fileId : ConcreteSpec.Core.FileId} {pos : Position}
    {input : List Nat} {offset width : Nat} {issue issue' : ConcreteSpec.StageInterface.LexIssue}
    {span : Span} (h : literalFailure fileId pos input offset width issue = .source (.lexical issue' span)) :
    issue' = issue := by
  unfold literalFailure at h
  injection h with h
  injection h with h
  exact h.symm

private theorem lexFailure_issue {fileId : ConcreteSpec.Core.FileId} {pos : Position}
    {input : List Nat} {issue issue' : ConcreteSpec.StageInterface.LexIssue} {span : Span}
    (h : lexFailure fileId pos input issue = .source (.lexical issue' span)) : issue' = issue := by
  unfold lexFailure at h
  injection h with h
  injection h with h
  exact h.symm

/-- The scanner's digit-limit span, one scalar at `basePrefix.length + limit`, is the span of the
first digit past `limit`. -/
private theorem literalFailure_excess {fileId : ConcreteSpec.Core.FileId} {pos : Position}
    {radix : Radix} {digits rest : List Nat} {limit : Nat}
    {issue issue' : ConcreteSpec.StageInterface.LexIssue} {span : Span} (long : limit < digits.length)
    (h : literalFailure fileId pos (radix.basePrefix ++ (digits ++ rest))
      (radix.basePrefix.length + limit) 1 issue = .source (.lexical issue' span)) :
    span = excessDigitSpan fileId pos radix digits limit := by
  simp only [literalFailure, List.splitAt_eq, Refusal.source.injEq,
    ConcreteSpec.StageInterface.RefusalCause.lexical.injEq] at h
  rw [← h.2, List.take_length_add_append, List.drop_length_add_append,
    List.take_append_of_le_length (Nat.le_of_lt long),
    List.drop_append_of_le_length (Nat.le_of_lt long),
    List.take_append_of_le_length (by rw [List.length_drop]; omega)]
  rfl

/-- Every digit of a run is a digit of its radix. -/
private theorem digitRun_digits {radix : Radix} {input digits rest : List Nat}
    (h : DigitRun radix input digits rest) : ∀ d ∈ digits, BaseDigit radix d := by
  induction h with
  | stop => simp
  | cons hc _ ih =>
    intro d hd
    rcases List.mem_cons.mp hd with rfl | hd
    · exact hc
    · exact ih d hd

/-- A list of digits of a radix is its own maximal run. -/
private theorem digitRun_whole {radix : Radix} :
    ∀ {digits : List Nat}, (∀ d ∈ digits, BaseDigit radix d) → DigitRun radix digits digits []
  | [], _ => .stop [] (by intro c cs h; cases h)
  | d :: ds, all =>
    .cons (all d List.mem_cons_self) (digitRun_whole fun e he => all e (List.mem_cons_of_mem _ he))

/-- Acceptance of at least two digits is decided by the first two. -/
private theorem digitsAccepted_of_take_two {radix : Radix} {digits : List Nat}
    (h : DigitsAccepted radix (digits.take 2)) (two : 2 ≤ digits.length) : DigitsAccepted radix digits := by
  match digits, two with
  | a :: b :: rest, _ =>
    by_cases ha : a = 48
    · subst ha
      exact h
    · cases rest <;> simp_all [DigitsAccepted]

/-- A run longer than `limit ≥ 1` whose first two digits are accepted reads, through its first
digit past `limit`, as an integer literal with no suffix. -/
private theorem integerLiteral_through {radix : Radix} {input digits rest : List Nat} {limit : Nat}
    (run : DigitRun radix input digits rest) (long : limit < digits.length) (one : 1 ≤ limit)
    (accepted : DigitsAccepted radix (digits.take 2)) :
    IntegerLiteral (radix.basePrefix ++ digits.take (limit + 1))
      ⟨radix.basePrefix ++ digits.take (limit + 1), positionalValue radix (digits.take (limit + 1)),
        none, []⟩ := by
  have whole : DigitRun radix (digits.take (limit + 1)) (digits.take (limit + 1)) [] :=
    digitRun_whole fun d hd => digitRun_digits run d (List.mem_of_mem_take hd)
  have acc : DigitsAccepted radix (digits.take (limit + 1)) := by
    refine digitsAccepted_of_take_two ?_ ?_
    · rw [List.take_take, Nat.min_eq_left (by omega)]
      exact accepted
    · rw [List.length_take]
      omega
  have lit := IntegerLiteral.intro (radix := radix) (suffix := []) (rest := []) (typeSuffix := none)
    rfl whole acc (.stop [] (by intro c cs h; cases h)) (.inl ⟨rfl, rfl⟩)
  rwa [List.append_nil] at lit

/-- A decimal literal never starts with two zeros, and no other radix prefix does. -/
theorem integerLiteral_not_zero_zero {cs : List Nat} {token : IntegerToken} :
    ¬ IntegerLiteral (48 :: 48 :: cs) token := by
  rintro ⟨split, run, accepted, -, -⟩
  rename_i radix _ _ _ _ _ _
  cases radix with
  | binary | octal | hexadecimal => cases split
  | decimal =>
    change _ = _ ++ _ at split
    simp only [Radix.basePrefix, List.nil_append] at split
    subst split
    cases run with
    | stop _ notDigit => exact notDigit _ _ rfl (by decide)
    | cons _ run =>
      cases run with
      | stop _ notDigit => exact notDigit _ _ rfl (by decide)
      | cons => exact accepted rfl

/-- What a digit-limit refusal of a token starting at `start` measures in the digit input of
radix `radix`: a maximal run longer than `limit` whose first two digits are accepted, reported at
the span of its first digit past `limit`. -/
private def Excess (fileId : ConcreteSpec.Core.FileId) (limit : Nat) (span : Span) (start : Position)
    (radix : Radix) (digitInput : List Nat) : Prop :=
  ∃ digits rest, DigitRun radix digitInput digits rest ∧ limit < digits.length ∧
    DigitsAccepted radix (digits.take 2) ∧ span = excessDigitSpan fileId start radix digits limit

/-- A digit-limit refusal of one token measures a maximal digit run longer than the configured
limit after the radix prefix the token starts with, whose first two digits are accepted, and
reports the span of its first digit past the limit. -/
private theorem nextToken_digitLimit {fileId : ConcreteSpec.Core.FileId} {input : List Nat}
    {pos : Position} {limit : Nat} {span : Span}
    (h : nextToken fileId input pos = .error (.source (.lexical (.digitLimit limit) span))) :
    limit = integerDigitLimit ∧ ∃ radix digitInput, input = radix.basePrefix ++ digitInput ∧
      Excess fileId limit span pos radix digitInput := by
  unfold nextToken at h
  split at h
  · cases h
  rcases hsplit : splitRadix input with ⟨radix, digitInput⟩
  simp only [hsplit] at h
  cases bounded : boundedDigits radix integerDigitLimit digitInput with
  | none =>
    simp only [bounded] at h
    have long : integerDigitLimit < (scanDigits radix digitInput).1.length := by
      have := boundedDigits_spec radix integerDigitLimit digitInput
      rw [bounded] at this
      split at this
      · cases this
      · exact Nat.lt_of_not_le ‹_›
    simp only [throw, throwThe, MonadExceptOf.throw, Except.error.injEq] at h
    unfold digitRunFailure at h
    split at h
    · unfold integerFailure at h
      simp only at h
      cases literalFailure_issue h
    · rename_i notZero
      cases literalFailure_issue h
      have input_eq : input = radix.basePrefix ++ digitInput := by
        have := splitRadix_spec input
        rw [hsplit] at this
        exact this
      have run := scanDigits_sound radix digitInput
      have digits_eq := digitRun_split run
      have accepted : DigitsAccepted radix (digitInput.take 2) :=
        Classical.not_not.mp (not_and.mp notZero (by decide))
      rw [digits_eq, List.take_append_of_le_length (by unfold integerDigitLimit at long; omega)]
        at accepted
      rw [input_eq, digits_eq] at h
      exact ⟨rfl, radix, digitInput, input_eq, _, _, run, long, accepted, literalFailure_excess long h⟩
  | some digits =>
    simp only [bounded] at h
    split at h
    · cases h
    · rename_i reason _
      simp only [throw, throwThe, MonadExceptOf.throw, Except.error.injEq] at h
      cases reason <;> cases literalFailure_issue h
    · split at h
      · cases h
      split at h
      · split at h
        · cases h
        · simp only [throw, throwThe, MonadExceptOf.throw, bind, Except.bind, Except.error.injEq] at h
          cases literalFailure_issue h
      split at h
      · rename_i reason _
        simp only [throw, throwThe, MonadExceptOf.throw, Except.error.injEq] at h
        cases reason <;> cases literalFailure_issue h
      · cases h
      · split at h
        · cases h
        · simp only [throw, throwThe, MonadExceptOf.throw, Except.error.injEq] at h
          unfold unrecognizedToken at h
          split at h
          · split at h
            · cases literalFailure_issue h
            · unfold byteFailure at h
              cases literalFailure_issue h
          · cases literalFailure_issue h
          · cases lexFailure_issue h

/-- A digit-limit refusal of the token loop measures an over-long digit run at a token start the
loop reaches by trivia and complete tokens, at the position the scalars before it advance `pos`
to. Inside a comment the comment body comes first. -/
private theorem tokens_digitLimit (fileId : ConcreteSpec.Core.FileId) (fuel : Nat) (input : List Nat)
    (pos : Position) (comment : Bool) (acc : List Piece) {limit : Nat} {span : Span}
    (h : tokens fileId fuel input pos comment acc = .error (.source (.lexical (.digitLimit limit) span))) :
    limit = integerDigitLimit ∧ ∃ before radix digitInput,
      input = before ++ (radix.basePrefix ++ digitInput) ∧
      Excess fileId limit span (before.foldl Position.advance pos) radix digitInput ∧
      if comment then ∃ body rest', input = body ++ rest' ∧ CommentBody input rest' ∧
        ScannedTo rest' (radix.basePrefix ++ digitInput)
      else ScannedTo input (radix.basePrefix ++ digitInput) := by
  induction fuel generalizing input pos comment acc with
  | zero =>
    cases input with
    | nil => cases h
    | cons c cs => cases h
  | succ fuel ih =>
    cases input with
    | nil => cases h
    | cons c cs =>
      cases comment
      · simp only [tokens, Bool.false_and, Bool.false_eq_true, ↓reduceIte] at h
        split at h
        · rename_i hw
          obtain ⟨same, before, radix, digitInput, split, excess, scanned⟩ := ih cs (pos.advance c) false _ h
          exact ⟨same, c :: before, radix, digitInput, by rw [split]; rfl, excess,
            scannedTo_prepend (taken := [c]) (Trivia.whitespace ((whitespace?_iff c).mp hw)) scanned⟩
        · rename_i hw
          split at h
          · rename_i tail heq
            cases heq
            obtain ⟨same, before, radix, digitInput, split, excess, body, rest', hb, hc, scanned⟩ :=
              ih tail ((pos.advance 47).advance 47) true _ h
            refine ⟨same, 47 :: 47 :: before, radix, digitInput, by rw [split]; rfl, excess, ?_⟩
            have scanned' : ScannedTo ((47 :: 47 :: body) ++ rest') (radix.basePrefix ++ digitInput) :=
              scannedTo_prepend (fun ht => by
                simp only [List.cons_append, ← hb]
                exact .comment (.intro hc) ht) scanned
            simpa only [Bool.false_eq_true, ↓reduceIte, List.cons_append, ← hb] using scanned'
          · rename_i hn
            have start : Trivia (c :: cs) (c :: cs) :=
              .stop _ (by intro d ds heq; cases heq; simpa [whitespace?_iff] using hw) hn
            cases ht : nextToken fileId (c :: cs) pos with
            | error e =>
              simp only [ht, bind, Except.bind] at h
              cases h
              obtain ⟨same, radix, digitInput, split, excess⟩ := nextToken_digitLimit ht
              refine ⟨same, [], radix, digitInput, split, excess, ?_⟩
              have start' : Trivia ([] ++ (radix.basePrefix ++ digitInput)) (radix.basePrefix ++ digitInput) := by
                rw [List.nil_append, ← split]
                exact start
              have here := ScannedTo.here start'
              rw [List.nil_append, ← split] at here
              simpa only [Bool.false_eq_true, ↓reduceIte, split] using here
            | ok triple =>
              obtain ⟨value, lexeme, tail⟩ := triple
              simp only [ht, bind, Except.bind] at h
              obtain ⟨same, before, radix, digitInput, split, excess, scanned⟩ := ih tail _ false _ h
              have token := nextToken_sound ht
              refine ⟨same, lexeme ++ before, radix, digitInput, ?_, ?_,
                ScannedTo.token (trivia := []) start token scanned⟩
              · rw [(token_split token).1, split, List.append_assoc]
              · rw [List.foldl_append]
                exact excess
      · simp only [tokens, Bool.true_and] at h
        by_cases hc : c ≠ 10 ∧ c ≠ 13
        · have hcontinue : (c != 10 && c != 13) = true := by simpa using hc
          simp only [hcontinue, ↓reduceIte] at h
          split at h
          · rename_i hraw
            obtain ⟨same, before, radix, digitInput, split, excess, body, rest', hb, hbody, scanned⟩ :=
              ih cs (pos.advance c) true _ h
            exact ⟨same, c :: before, radix, digitInput, by rw [split]; rfl, excess, c :: body, rest',
              congrArg (c :: ·) hb, .cons hc.1 hc.2 (of_decide_eq_true ‹_›) hbody, scanned⟩
          · simp only [throw, throwThe, MonadExceptOf.throw, Except.error.injEq] at h
            cases lexFailure_issue h
        · have hstop : c = 10 ∨ c = 13 := by omega
          have hcontinue : (c != 10 && c != 13) = false := by
            rcases hstop with rfl | rfl <;> decide
          have hw : Whitespace c := by rcases hstop with rfl | rfl <;> decide
          simp only [hcontinue, Bool.false_eq_true, ↓reduceIte, (whitespace?_iff c).mpr hw] at h
          obtain ⟨same, before, radix, digitInput, split, excess, scanned⟩ := ih cs (pos.advance c) false _ h
          refine ⟨same, c :: before, radix, digitInput, by rw [split]; rfl, excess, [], c :: cs, rfl, ?_,
            scannedTo_prepend (taken := [c]) (Trivia.whitespace hw) scanned⟩
          rcases hstop with rfl | rfl
          · exact .lf cs
          · exact .cr cs

/-- **Digit-limit soundness.** Every digit-limit refusal of the scanner reports the configured
limit and the span of the first digit past it in a digit run that `Slice0Rules.WithinLimit`
refuses against it, whose prefix through that digit is an integer literal (`DigitRunExceeds`),
whatever follows the run. -/
theorem lexLossless_digitLimit {src : ByteArray} {fileId : ConcreteSpec.Core.FileId} {limit : Nat}
    {span : Span} (h : lexLossless src fileId = .error (.source (.lexical (.digitLimit limit) span))) :
    limit = integerDigitLimit ∧ DigitRunExceeds src fileId limit span := by
  unfold lexLossless at h
  split at h
  · rename_i e _
    unfold encodingFailure at h
    injection h with h
    injection h with h
    cases h
  · rename_i cs checked
    split at h
    · rename_i e scanned
      cases h
      obtain ⟨decodes, allowed, -⟩ := checkSource_sound checked
      obtain ⟨same, before, radix, digitInput, split, ⟨digits, rest, run, long, accepted, located⟩,
        scanned⟩ := tokens_digitLimit fileId cs.length cs {} false [] scanned
      refine ⟨same, cs, decodes, allowed, before, radix, digitInput, digits, rest, split, scanned, run,
        Nat.not_le.mpr long, integerLiteral_through run long ?_ accepted, located⟩
      rw [same]
      decide
    · cases h

/-- **The measured location.** The reported span is determined by the file identifier, the
literal's start, its radix and its first `limit + 1` digits: a radix prefix followed by
`limit + 1` digits of that radix starts after `before`, the whole lies in the decoded scalars, and
the span is the last of those digits' in file `fileId`, the first past the limit, measured from
the position `before` reaches. Nothing past that digit fixes it. -/
theorem digitRunExceeds_located {src : ByteArray} {fileId : ConcreteSpec.Core.FileId} {limit : Nat}
    {span : Span} (h : DigitRunExceeds src fileId limit span) :
    ∃ scalars, Utf8.Decodes src.data.toList scalars ∧ ∃ before radix excess,
      before ++ (radix.basePrefix ++ excess) <+: scalars ∧ excess.length = limit + 1 ∧
      (∀ d ∈ excess, BaseDigit radix d) ∧
      span = excessDigitSpan fileId (before.foldl Position.advance {}) radix excess limit := by
  obtain ⟨scalars, decodes, -, before, radix, digitInput, digits, rest, split, -, run, over, -, rfl⟩ := h
  have over : limit < digits.length := Nat.lt_of_not_le over
  refine ⟨scalars, decodes, before, radix, digits.take (limit + 1), ?_, ?_,
    fun d member => digitRun_digits run d (List.mem_of_mem_take member), ?_⟩
  · refine ⟨digits.drop (limit + 1) ++ rest, ?_⟩
    rw [split, digitRun_split run]
    simp only [List.append_assoc, List.take_append_drop, ← List.append_assoc (List.take _ _)]
  · simp only [List.length_take]
    omega
  · simp only [excessDigitSpan, List.take_take, List.drop_take]
    simp [Nat.min_eq_left (Nat.le_succ limit), Nat.add_sub_cancel_left]

private theorem scannedTo_length {input remaining : List Nat} (h : ScannedTo input remaining) :
    remaining.length ≤ input.length := by
  induction h with
  | here => simp
  | token _ token _ ih =>
    rw [(token_split token).1] at *
    simp only [List.length_append] at *
    omega

/-- The measured digit run lies in the decoded scalars, so it is no longer than they are: a
source of at most `limit` scalars never exceeds the digit limit. -/
theorem digitRunExceeds_length {src : ByteArray} {fileId : ConcreteSpec.Core.FileId} {limit : Nat}
    {span : Span} (h : DigitRunExceeds src fileId limit span) :
    ∃ scalars, Utf8.Decodes src.data.toList scalars ∧ limit < scalars.length := by
  obtain ⟨scalars, decodes, -, -, radix, digitInput, digits, rest, -, scanned, run, over, -⟩ := h
  refine ⟨scalars, decodes, ?_⟩
  have reached := scannedTo_length scanned
  rw [digitRun_split run] at reached
  have over : limit < digits.length := Nat.lt_of_not_le over
  simp only [List.length_append] at reached
  omega

/-! ## The location of a lexical refusal

`LexicalStop` is the span of the scanner's `Slice0Rules.Lexed@2` refusals, start and end. An
encoding refusal covers the byte at the first source failure (`SourceFailure`), or the three bytes
of a byte-order mark there (`MarkAt`). Any other refusal covers the stop (`UnitStop`) of the first
unit of the source that the lexical relation cannot read: everything before the unit is
whitespace, comments and tokens (`ReadTo`), and the unit itself is neither (`Unreadable`). A source
has at most one such span (`LexicalStop.unique`). Whether the decided location is that span or
starts at the unit's first byte is finding F3 of `ConcreteChecks/IndependentSpec/Compare.lean`,
which awaits an owner ruling. -/

/-- The scalars `before`, followed by `unit`, read as whitespace, line comments and tokens. Two
slashes always open a comment, never a token. -/
inductive ReadTo : List Nat → List Nat → Prop
  | start {unit : List Nat} : ReadTo [] unit
  | whitespace {c : Nat} {before unit : List Nat} :
      Whitespace c → ReadTo before unit → ReadTo (c :: before) unit
  | comment {body before unit : List Nat} :
      LineComment (47 :: 47 :: body ++ (before ++ unit)) (before ++ unit) → ReadTo before unit →
      ReadTo (47 :: 47 :: body ++ before) unit
  | token {lexeme before unit : List Nat} {value : TokenValue} :
      (∀ body, lexeme ++ (before ++ unit) ≠ 47 :: 47 :: body) →
      Tokenizes (lexeme ++ (before ++ unit)) lexeme (before ++ unit) value → ReadTo before unit →
      ReadTo (lexeme ++ before) unit

/-- The text `unit` starts with a comment the lexical relation refuses, or with text that is no
whitespace, no comment and no token. -/
inductive Unreadable : List Nat → Prop
  | comment {body : List Nat} :
      (¬ ∃ rest, LineComment (47 :: 47 :: body) rest) → Unreadable (47 :: 47 :: body)
  | token {c : Nat} {cs : List Nat} : ¬ Whitespace c → (∀ body, c :: cs ≠ 47 :: 47 :: body) →
      (¬ ∃ lexeme rest value, Tokenizes (c :: cs) lexeme rest value) → Unreadable (c :: cs)

/-- The span of the `width` bytes of `src` at byte `offset`, in file `fileId`. -/
def byteSpan (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) (offset width : Nat) : Span :=
  let start := (src.data.toList.take offset).foldl (fun pos byte => pos.advanceByte byte.toNat)
    ({} : Position)
  Position.span start (((src.data.toList.drop offset).take width).foldl
    (fun pos byte => pos.advanceByte byte.toNat) start) fileId

/-- The span of a lexical refusal, other than the digit limit, of the bytes `src` in file
`fileId`. -/
inductive LexicalStop (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) : Span → Prop
  /-- The byte where no permitted scalar continues; empty at the end of the file. -/
  | encoding {offset : Nat} : SourceFailure src.data.toList offset → ¬ MarkAt src.data.toList offset →
      LexicalStop src fileId (byteSpan src fileId offset 1)
  /-- A byte-order mark: its three bytes. -/
  | mark {offset : Nat} : SourceFailure src.data.toList offset → MarkAt src.data.toList offset →
      LexicalStop src fileId (byteSpan src fileId offset 3)
  /-- The stop of the first unit the lexical relation cannot read. -/
  | unit {before unit inner cited : List Nat} : Utf8.Decodes src.data.toList (before ++ unit) →
      (∀ c ∈ before ++ unit, c ≠ 0 ∧ c ≠ 0xFEFF) → ReadTo before unit → Unreadable unit →
      UnitStop unit inner cited →
      LexicalStop src fileId
        (let start := inner.foldl Position.advance (before.foldl Position.advance {})
         start.span (cited.foldl Position.advance start) fileId)

/-- The refusal `e` of text `input` starting at `pos` is at the stop of its first unreadable unit. -/
private def Stuck (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (e : Refusal) : Prop :=
  ∃ before unit, input = before ++ unit ∧ ReadTo before unit ∧ Unreadable unit ∧
    InUnit fileId (before.foldl Position.advance pos) unit e

/-- A comment body the lexical relation refuses: raw scalars, then one it does not admit raw. -/
private theorem not_commentBody {raw rest : List Nat} {c : Nat}
    (admitted : ∀ d ∈ raw, d ≠ 10 ∧ d ≠ 13 ∧ CommentRaw d) (notLF : c ≠ 10) (notCR : c ≠ 13)
    (bad : ¬ CommentRaw c) : ¬ ∃ out, CommentBody (raw ++ c :: rest) out := by
  induction raw with
  | nil =>
    rintro ⟨out, body⟩
    cases body with
    | lf => exact notLF rfl
    | cr => exact notCR rfl
    | cons _ _ raw _ => exact bad raw
  | cons d raw ih =>
    have here := admitted d List.mem_cons_self
    rintro ⟨out, body⟩
    cases body with
    | lf => exact here.1 rfl
    | cr => exact here.2.1 rfl
    | cons _ _ _ body => exact ih (fun d m => admitted d (List.mem_cons_of_mem _ m)) ⟨_, body⟩

/-- The token loop's refusals, other than the digit limit, are at the first unreadable unit's stop.
Inside a comment, either the comment's body is refused, at the first scalar it does not admit raw,
or the loop gets past it. -/
private theorem tokens_stuck (fileId : ConcreteSpec.Core.FileId) (fuel : Nat) (input : List Nat)
    (pos : Position) (comment : Bool) (acc : List Piece)
    {issue : ConcreteSpec.StageInterface.LexIssue} {span : Span} (notLimit : ∀ limit, issue ≠ .digitLimit limit)
    (h : tokens fileId fuel input pos comment acc = .error (.source (.lexical issue span))) :
    if comment then
      (∃ raw c rest, input = raw ++ c :: rest ∧ (∀ d ∈ raw, d ≠ 10 ∧ d ≠ 13 ∧ CommentRaw d) ∧
        c ≠ 10 ∧ c ≠ 13 ∧ ¬ CommentRaw c ∧
        span = (raw.foldl Position.advance pos).span ((raw.foldl Position.advance pos).advance c) fileId) ∨
      ∃ body rest, input = body ++ rest ∧ CommentBody input rest ∧
        Stuck fileId (body.foldl Position.advance pos) rest (.source (.lexical issue span))
    else Stuck fileId pos input (.source (.lexical issue span)) := by
  induction fuel generalizing input pos comment acc with
  | zero =>
    cases input with
    | nil => cases h
    | cons c cs => cases h
  | succ fuel ih =>
    cases input with
    | nil => cases h
    | cons c cs =>
      have space : ∀ {pos : Position}, Whitespace c →
          Stuck fileId (pos.advance c) cs (.source (.lexical issue span)) →
          Stuck fileId pos (c :: cs) (.source (.lexical issue span)) := by
        rintro pos white ⟨before, unit, rfl, read, bad, inside⟩
        exact ⟨c :: before, unit, rfl, .whitespace white read, bad, inside⟩
      cases comment
      · simp only [tokens, Bool.false_and, Bool.false_eq_true, ↓reduceIte] at h ⊢
        split at h
        · rename_i hw
          exact space ((whitespace?_iff c).mp hw) (ih cs (pos.advance c) false _ h)
        · rename_i hw
          split at h
          · rename_i tail heq
            cases heq
            rcases ih tail ((pos.advance 47).advance 47) true _ h with
              ⟨raw, c, rest, rfl, admitted, notLF, notCR, bad, rfl⟩ |
              ⟨body, rest, split, commentBody, before, unit, rfl, read, bad, inside⟩
            · exact ⟨[], _, rfl, .start, .comment fun ⟨rest, line⟩ => by
                cases line with
                | intro body => exact not_commentBody admitted notLF notCR bad ⟨rest, body⟩,
                47 :: 47 :: raw, [c], issue, rfl, fun _ => .comment admitted notLF notCR bad⟩
            · refine ⟨47 :: 47 :: body ++ before, unit, by rw [split]; simp, .comment ?_ read, bad, ?_⟩
              · rw [split] at commentBody
                exact .intro commentBody
              · rw [List.foldl_append]
                exact inside
          · rename_i hn
            cases ht : nextToken fileId (c :: cs) pos with
            | error e =>
              simp only [ht, bind, Except.bind] at h
              cases h
              refine ⟨[], _, rfl, .start, .token (fun white => hw ((whitespace?_iff c).mpr white)) hn ?_,
                nextToken_inUnit hn ht⟩
              rintro ⟨lexeme, rest, value, token⟩
              rcases nextToken_complete pos token with ⟨_, scanned, -⟩ | ⟨-, limit, _, limited⟩
              · rw [ht] at scanned
                cases scanned
              · rw [ht] at limited
                cases limited
                exact notLimit limit rfl
            | ok triple =>
              obtain ⟨value, lexeme, tail⟩ := triple
              simp only [ht, bind, Except.bind] at h
              obtain ⟨before, unit, rfl, read, bad, inside⟩ := ih tail _ false _ h
              have token := nextToken_sound ht
              refine ⟨lexeme ++ before, unit, ?_, .token (value := value.parserValue) ?_ ?_ read, bad, ?_⟩
              · rw [(token_split token).1, List.append_assoc]
              · rw [← (token_split token).1]
                exact hn
              · rw [(token_split token).1] at token
                exact token
              · rw [List.foldl_append]
                exact inside
      · simp only [tokens, Bool.true_and, ↓reduceIte] at h ⊢
        by_cases hc : c ≠ 10 ∧ c ≠ 13
        · have hcontinue : (c != 10 && c != 13) = true := by simpa using hc
          simp only [hcontinue, ↓reduceIte] at h
          split at h
          · rename_i hraw
            rcases ih cs (pos.advance c) true _ h with
              ⟨raw, d, rest, rfl, admitted, notLF, notCR, bad, rfl⟩ | ⟨body, rest, rfl, commentBody, stuck⟩
            · refine .inl ⟨c :: raw, d, rest, rfl, fun x member => ?_, notLF, notCR, bad, rfl⟩
              rcases List.mem_cons.mp member with rfl | member
              · exact ⟨hc.1, hc.2, of_decide_eq_true hraw⟩
              · exact admitted x member
            · exact .inr ⟨c :: body, rest, rfl, .cons hc.1 hc.2 (of_decide_eq_true hraw) commentBody, stuck⟩
          · rename_i hraw
            simp only [throw, throwThe, MonadExceptOf.throw, Except.error.injEq] at h
            cases h
            exact .inl ⟨[], c, cs, rfl, nofun, hc.1, hc.2, fun raw => hraw (decide_eq_true raw), rfl⟩
        · have hstop : c = 10 ∨ c = 13 := by omega
          have hcontinue : (c != 10 && c != 13) = false := by
            rcases hstop with rfl | rfl <;> decide
          have hw : Whitespace c := by rcases hstop with rfl | rfl <;> decide
          simp only [hcontinue, Bool.false_eq_true, ↓reduceIte, (whitespace?_iff c).mpr hw] at h
          refine .inr ⟨[], c :: cs, rfl, ?_, space hw (ih cs (pos.advance c) false _ h)⟩
          rcases hstop with rfl | rfl
          · exact .lf cs
          · exact .cr cs

/-- **The location of a lexical refusal.** Every scanner refusal other than the digit limit is at
the source's `LexicalStop`. -/
theorem lexLossless_stop {src : ByteArray} {fileId : ConcreteSpec.Core.FileId}
    {issue : ConcreteSpec.StageInterface.LexIssue} {span : Span}
    (refused : lexLossless src fileId = .error (.source (.lexical issue span)))
    (notLimit : ∀ limit, issue ≠ .digitLimit limit) : LexicalStop src fileId span := by
  unfold lexLossless at refused
  split at refused
  · rename_i e failed
    have first := checkSource_error_first failed
    have mark := checkSource_error_mark failed
    cases refused
    by_cases bom : e.reason = .bom
    · have width : encodingWidth e.reason = 3 := by rw [bom]; rfl
      rw [width]
      exact .mark first (mark.mp bom)
    · have width : encodingWidth e.reason = 1 := by
        unfold encodingWidth
        split
        · exact (bom ‹_›).elim
        · rfl
      rw [width]
      exact .encoding first fun at' => bom (mark.mpr at')
  · rename_i cs checked
    split at refused
    · rename_i e scanned
      cases refused
      obtain ⟨decodes, allowed, -⟩ := checkSource_sound checked
      obtain ⟨before, _, rfl, read, bad, inner, cited, _, same, stop⟩ :=
        tokens_stuck fileId cs.length cs {} false [] notLimit scanned
      cases same
      exact .unit decodes allowed read bad (stop notLimit)
    · cases refused

private theorem tokenStream_relabel {fileId : ConcreteSpec.Core.FileId} {pos : Position}
    {input : List Nat} {toks : List Token} (h : TokenStream fileId pos input toks)
    (other : ConcreteSpec.Core.FileId) :
    TokenStream other pos input
      (toks.map fun token => { token with span := { token.span with fileId := other } }) := by
  induction h with
  | eof trivia => exact .eof trivia
  | cons trivia token _ ih => exact .cons trivia token ih

/-- Derivability under the lexical relation does not depend on the file identifier its spans
record: relabelling every span gives a derivation for any other file. -/
theorem lexes_relabel {src : ByteArray} {toks : List Token} {fileId : ConcreteSpec.Core.FileId}
    (h : Lexes src toks fileId) (other : ConcreteSpec.Core.FileId) :
    Lexes src (toks.map fun token => { token with span := { token.span with fileId := other } }) other := by
  obtain ⟨cs, decodes, allowed, stream⟩ := h
  exact ⟨cs, decodes, allowed, tokenStream_relabel stream other⟩

/-- An integer token is an integer literal read in the radix the scanner selects. -/
private theorem tokenizes_integer {input lexeme rest : List Nat} {value : TokenValue}
    (h : Tokenizes input lexeme rest value) (kind : value.kind = .integer) :
    ∃ n ty, IntegerLiteral input ⟨lexeme, n, ty, rest⟩ ∧ value = .integer n (splitRadix input).1 ty := by
  cases h with
  | integer run accepted ident suffix =>
    rw [splitRadix_of_integer run ident suffix]
    exact ⟨_, _, .intro rfl run accepted ident suffix, rfl⟩
  | word =>
    unfold wordValue at kind
    split at kind
    · cases kind
    · rename_i entry found
      exact ((show ∀ e ∈ wordTokens, e.2 ≠ .integer by decide) entry
        (List.mem_of_find?_eq_some found) kind).elim
  | punct _ member =>
    exact ((show ∀ e ∈ punctuation, e.2 ≠ .integer by decide) _ member kind).elim
  | string | byte | label => cases kind

/-- Declarative tokens are unique: the spelling, remainder and parser value of the token at the
front of an input are determined by the input. -/
theorem tokenizes_unique {input lexeme lexeme' rest rest' : List Nat} {value value' : TokenValue}
    (h : Tokenizes input lexeme rest value) (h' : Tokenizes input lexeme' rest' value') :
    lexeme = lexeme' ∧ rest = rest' ∧ value = value' := by
  rcases nextToken_complete (fileId := ⟨0⟩) {} h with ⟨s, scan, parsed⟩ | ⟨kind, limited⟩ <;>
    rcases nextToken_complete (fileId := ⟨0⟩) {} h' with ⟨s', scan', parsed'⟩ | ⟨kind', limited'⟩
  · rw [scan] at scan'
    cases scan'
    exact ⟨rfl, rfl, parsed.symm.trans parsed'⟩
  · obtain ⟨_, _, limited'⟩ := limited'
    rw [scan] at limited'
    cases limited'
  · obtain ⟨_, _, limited⟩ := limited
    rw [scan'] at limited
    cases limited
  · obtain ⟨n, ty, literal, rfl⟩ := tokenizes_integer h kind
    obtain ⟨n', ty', literal', rfl⟩ := tokenizes_integer h' kind'
    cases integerLiteral_unique literal literal'
    exact ⟨rfl, rfl, rfl⟩

private theorem tokenStream_inv {fileId : ConcreteSpec.Core.FileId} {pos : Position} {input : List Nat}
    {toks : List Token} (h : TokenStream fileId pos input toks) :
    (Trivia input [] ∧ toks = []) ∨
    ∃ taken remaining lexeme rest value tail, input = taken ++ remaining ∧ Trivia input remaining ∧
      Tokenizes remaining lexeme rest value ∧
      TokenStream fileId (lexeme.foldl Position.advance (taken.foldl Position.advance pos)) rest tail ∧
      toks = ⟨value, (taken.foldl Position.advance pos).span
        (lexeme.foldl Position.advance (taken.foldl Position.advance pos)) fileId⟩ :: tail := by
  cases h with
  | eof trivia => exact .inl ⟨trivia, rfl⟩
  | cons trivia token stream => exact .inr ⟨_, _, _, _, _, _, rfl, trivia, token, stream, rfl⟩

private theorem tokenStream_unique {fileId : ConcreteSpec.Core.FileId} {pos : Position}
    {input : List Nat} {toks toks' : List Token} (h : TokenStream fileId pos input toks)
    (h' : TokenStream fileId pos input toks') : toks = toks' := by
  induction h generalizing toks' with
  | eof trivia =>
    rcases tokenStream_inv h' with ⟨-, rfl⟩ | ⟨_, remaining, _, _, _, _, -, trivia', token, -⟩
    · rfl
    · cases trivia_unique trivia trivia'
      exact ((token_split token).2 (List.append_eq_nil_iff.mp (token_split token).1.symm).1).elim
  | @cons pos taken remaining lexeme rest value tail trivia token _ ih =>
    rcases tokenStream_inv h' with ⟨trivia', -⟩ | ⟨taken', remaining', lexeme', rest', value', tail',
      same, trivia', token', stream', rfl⟩
    · cases trivia_unique trivia trivia'
      exact ((token_split token).2 (List.append_eq_nil_iff.mp (token_split token).1.symm).1).elim
    · cases trivia_unique trivia trivia'
      cases List.append_cancel_right same
      obtain ⟨rfl, rfl, rfl⟩ := tokenizes_unique token token'
      rw [ih stream']

/-- **The lexical relation is deterministic**: a source derives at most one token list. -/
theorem lexes_unique {src : ByteArray} {fileId : ConcreteSpec.Core.FileId} {toks toks' : List Token}
    (h : Lexes src toks fileId) (h' : Lexes src toks' fileId) : toks = toks' := by
  obtain ⟨cs, decodes, -, stream⟩ := h
  obtain ⟨cs', decodes', -, stream'⟩ := h'
  cases ConcreteSpec.Surface0.decodes_unique decodes decodes'
  exact tokenStream_unique stream stream'

/-- A token starts with no whitespace. -/
private theorem tokenizes_start {c : Nat} {cs lexeme rest : List Nat} {value : TokenValue}
    (token : Tokenizes (c :: cs) lexeme rest value) : ¬ Whitespace c := by
  generalize same : c :: cs = input at token
  cases token with
  | word name =>
    cases name with
    | intro start _ =>
      cases same
      unfold IdentStart at start
      unfold Whitespace
      omega
  | @integer radix input digits _ _ _ _ run accepted _ _ =>
    cases radix with
    | binary | octal | hexadecimal => cases same; decide
    | decimal =>
      cases run with
      | stop => exact accepted.elim
      | cons digit _ =>
        cases same
        have low : 48 ≤ c := digit.1
        unfold Whitespace
        omega
  | string => cases same; decide
  | byte literal => cases literal <;> cases same <;> decide
  | label name _ => cases name; cases same; decide
  | punct longest _ =>
    cases longest with
    | some member nonempty split _ =>
      have heads : ∀ spelling ∈ punctuationScalars, ∀ c ∈ spelling.head?, ¬ Whitespace c := by decide
      cases lexeme with
      | nil => exact (nonempty rfl).elim
      | cons d _ =>
        cases same.trans split
        exact heads _ member c rfl

/-- The first unreadable unit of a text is unique. -/
private theorem readTo_unique {before unit before' unit' : List Nat} (read : ReadTo before unit)
    (bad : Unreadable unit) (read' : ReadTo before' unit') (bad' : Unreadable unit')
    (same : before ++ unit = before' ++ unit') : unit = unit' := by
  have spaced {c : Nat} {cs : List Nat} (bad : Unreadable (c :: cs)) : ¬ Whitespace c := by
    cases bad with
    | comment => decide
    | token notWhite => exact notWhite
  have commented {text rest : List Nat} (bad : Unreadable text) : ¬ LineComment text rest := by
    rintro ⟨body⟩
    cases bad with
    | comment none => exact none ⟨_, .intro body⟩
    | token _ noComment _ => exact noComment _ rfl
  have tokenized {text lexeme rest : List Nat} {value : TokenValue} (bad : Unreadable text)
      (noComment : ∀ body, text ≠ 47 :: 47 :: body) : ¬ Tokenizes text lexeme rest value := by
    intro token
    cases bad with
    | comment => exact noComment _ rfl
    | token _ _ none => exact none ⟨_, _, _, token⟩
  have lined {c : Nat} {cs rest : List Nat} (line : LineComment (c :: cs) rest) :
      ¬ Whitespace c ∧ ∃ body, c :: cs = 47 :: 47 :: body := by
    cases line
    exact ⟨by decide, _, rfl⟩
  induction read generalizing before' with
  | start =>
    cases read' with
    | start => exact same
    | whitespace white =>
      subst same
      exact (spaced bad white).elim
    | comment line _ =>
      rw [List.append_assoc] at same
      subst same
      exact (commented bad line).elim
    | token noComment token _ =>
      rw [List.append_assoc] at same
      subst same
      exact (tokenized bad noComment token).elim
  | @whitespace c before unit white _ ih =>
    cases read' with
    | start =>
      subst same
      exact (spaced bad' white).elim
    | whitespace _ read' => exact ih bad read' (List.cons.inj same).2
    | comment line _ =>
      rw [List.append_assoc] at same
      rw [← same] at line
      exact ((lined line).1 white).elim
    | token _ token _ =>
      rw [List.append_assoc] at same
      rw [← same] at token
      exact (tokenizes_start token white).elim
  | @comment body before unit line _ ih =>
    rw [List.append_assoc] at same
    cases read' with
    | start => exact (commented bad' (show LineComment unit' _ from same ▸ line)).elim
    | whitespace white =>
      rw [show 47 :: 47 :: body ++ (before ++ unit) = _ from same] at line
      exact ((lined line).1 white).elim
    | comment line' read' =>
      rw [List.append_assoc] at same
      rw [same] at line
      exact ih bad read' (Option.some.inj (Except.ok.inj
        ((lineComment_complete line).symm.trans (lineComment_complete line'))))
    | token noComment _ _ =>
      rw [List.append_assoc] at same
      exact (noComment _ same.symm).elim
  | @token lexeme before unit value noComment token _ ih =>
    rw [List.append_assoc] at same
    cases read' with
    | start =>
      rw [show lexeme ++ (before ++ unit) = unit' from same] at token noComment
      exact (tokenized bad' noComment token).elim
    | whitespace white =>
      rw [same] at token
      exact (tokenizes_start token white).elim
    | comment _ _ =>
      rw [List.append_assoc] at same
      exact (noComment _ same).elim
    | token _ token' read' =>
      rw [List.append_assoc] at same
      rw [same] at token
      exact ih bad read' (tokenizes_unique token token').2.1

/-- **A source has at most one lexical stop.** -/
theorem LexicalStop.unique {src : ByteArray} {fileId : ConcreteSpec.Core.FileId} {span span' : Span}
    (h : LexicalStop src fileId span) (h' : LexicalStop src fileId span') : span = span' := by
  cases h with
  | encoding failed notMark =>
    cases h' with
    | encoding failed' _ => rw [sourceFailure_unique failed failed']
    | mark failed' mark => exact (notMark (sourceFailure_unique failed failed' ▸ mark)).elim
    | unit decodes allowed => exact (sourceFailure_not_sourceOk failed ⟨_, decodes, allowed⟩).elim
  | mark failed mark =>
    cases h' with
    | encoding failed' notMark => exact (notMark (sourceFailure_unique failed failed' ▸ mark)).elim
    | mark failed' _ => rw [sourceFailure_unique failed failed']
    | unit decodes allowed => exact (sourceFailure_not_sourceOk failed ⟨_, decodes, allowed⟩).elim
  | unit decodes allowed read bad stop =>
    cases h' with
    | encoding failed | mark failed =>
      exact (sourceFailure_not_sourceOk failed ⟨_, decodes, allowed⟩).elim
    | unit decodes' _ read' bad' stop' =>
      have same := ConcreteSpec.Surface0.decodes_unique decodes decodes'
      cases readTo_unique read bad read' bad' same
      cases List.append_cancel_right same
      obtain ⟨rfl, rfl⟩ := stop.unique stop'
      rfl
end Concrete.Lex

namespace Concrete.Lex
open ConcreteSpec.Surface0
namespace Bridge
open ConcreteSpec.StageInterface (FileSpan Source RetainedToken RawPiece)

/-- The semantic lexer already distinguishes the three decoded literal classes.
A plain fixed token is either a punctuation entry or a reserved word. -/
private theorem fixed_plain {input spelling tail : List Nat} {kind : Terminal} {plain : kind.IsFixed}
    (ht : Tokenizes input spelling tail (.fixed kind plain))
    (hp : (LosslessValue.parsed (.fixed kind plain)).Payload input spelling tail) :
    ConcreteSpec.StageInterface.Terminal.HasPayload kind = false := by
  generalize eqn : TokenValue.fixed kind plain = value at ht
  cases ht with
  | word h =>
    simp only [wordValue] at eqn
    split at eqn
    · contradiction
    · rename_i entry found
      cases eqn
      have allowed : ∀ entry ∈ wordTokens,
          ConcreteSpec.StageInterface.Terminal.HasPayload entry.2 = false := by decide
      exact allowed entry (List.mem_of_find?_eq_some found)
  | integer => contradiction
  | string => cases eqn; exact False.elim (hp.1 rfl)
  | byte => cases eqn; exact False.elim (hp.2.1 rfl)
  | label => cases eqn; exact False.elim (hp.2.2 rfl)
  | punct _ member =>
    cases eqn
    have allowed : ∀ e ∈ punctuation,
        ConcreteSpec.StageInterface.Terminal.HasPayload e.2 = false := by decide
    exact allowed _ member

theorem fixed_in_stream {fileId pos bytes scalars pieces kind plain span}
    (h : PieceStream fileId pos bytes scalars pieces)
    (member : Piece.token (.parsed (.fixed kind plain)) span ∈ pieces) :
    ConcreteSpec.StageInterface.Terminal.HasPayload kind = false := by
  induction h with
  | nil => contradiction
  | cons _ meaning _ ih =>
    rcases List.mem_cons.mp member with eqn | rest
    · subst_vars
      cases meaning with | token _ ht hp => exact fixed_plain ht hp
    · exact ih rest

abbrev RetainedPiece := RawPiece ⊕ RetainedToken

def fileSpan (s : Span) : FileSpan := ⟨s.fileId,s.start,s.stop,s.line,s.column⟩

def retainPiece (stream : LosslessStream) (piece : {p // p ∈ stream.pieces}) : RetainedPiece :=
  let raw (s : Span) : RawPiece := ⟨fileSpan s, stream.source.extract s.start s.stop⟩
  match eqn : piece.val with
  | .whitespace s | .lineComment s => .inl (raw s)
  | .token value s =>
    let decoded : ConcreteSpec.StageInterface.TokenValue := match hv : value with
      | .parsed (.fixed kind plain) => .fixed kind (by
          obtain ⟨_, meaning⟩ := stream.meaning
          exact fixed_in_stream meaning (by simpa only [eqn, hv] using piece.property :
            Piece.token (.parsed (.fixed kind plain)) s ∈ stream.pieces))
      | .parsed (.name name) => .name name
      | .parsed (.integer n radix suffix) => .integer n radix suffix
      | .stringLiteral text => .stringLiteral text.toUTF8.data.toList
      | .byteLiteral byte => .byteLiteral byte
      | .label name => .label ⟨name⟩
    .inr ⟨⟨fileSpan s, decoded⟩, (raw s).value⟩

/-- Each token is preceded by exactly its trivia. The final run belongs to EOF. -/
structure Runs where
  entries : List (List RawPiece × RetainedToken)
  trailing : List RawPiece

def Runs.prepend (p : RetainedPiece) (runs : Runs) : Runs :=
  match p with
  | .inr t => ⟨([],t) :: runs.entries, runs.trailing⟩
  | .inl raw =>
    match runs.entries with
    | [] => ⟨[],raw :: runs.trailing⟩
    | (before,t) :: rest => ⟨(raw :: before,t) :: rest,runs.trailing⟩

def group (pieces : List RetainedPiece) : Runs := pieces.foldr Runs.prepend ⟨[],[]⟩

def Runs.stream (runs : Runs) (source : Source) : ConcreteSpec.StageInterface.TokenStream :=
  ⟨source, (runs.entries.map Prod.snd).toArray,
    ((runs.entries.map (List.toArray ∘ Prod.fst)) ++ [runs.trailing.toArray]).toArray⟩

def retain (source : Source) (stream : LosslessStream) : ConcreteSpec.StageInterface.TokenStream :=
  (group (stream.pieces.attach.map (retainPiece stream))).stream source

end Bridge

/-- A scanner failure as the registered lexer's refusal: always a typed lexical cause. -/
def stageRefusal {src : ByteArray} {fileId : ConcreteSpec.Core.FileId} {e : Refusal}
    (h : lexLossless src fileId = .error e) : Concrete.Interfaces.LexRefusal :=
  have hf := lexLossless_failure h
  match e with
  | .source cause@(.lexical ..) => .source cause
  | .source (.parser ..) | .source (.surface ..) | .source (.core ..)
  | .path .. | .missingLocation _ | .backendResource .. | .ssaWork .. | .backendProfile ..
  | .sourceLimit .. | .toolFailure _ | .manifest _ | .usageError _ | .internal _ => False.elim hf

/-- Resolve the exact project file and retain the scanner's located pieces in
the registered representation. Scanner refusals retain their typed lexical cause. -/
def lexStream (source : ConcreteSpec.StageInterface.Source) :
    Except Concrete.Interfaces.LexRefusal ConcreteSpec.StageInterface.TokenStream :=
  match source.project.fileAt source.entryFile with
  | none => .error (.missingFile source.entryFile)
  | some file =>
    match h : lexLossless ⟨file.source.toBytes.toArray⟩ source.entryFile with
    | .ok stream => .ok (Bridge.retain source stream)
    | .error _ => .error (stageRefusal h)

end Concrete.Lex

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Lex.Bridge.Runs.stream.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.Bridge.fileSpan.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.Bridge.retain.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.ScalarStep.chunk.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.ScalarStep.rest.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.ScalarStep.value.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.decodeAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.decodeLoop.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.decodeUtf8.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.Bridge.Runs.prepend.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.Bridge.group.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.Piece.span.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.byteFailure.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.checkSource.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.encodingFailure.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.integerFailure.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.lexStream.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.longestMatch.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.sourceAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.stageRefusal.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Lex.stageRefusal.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.unrecognizedToken.eq_1
