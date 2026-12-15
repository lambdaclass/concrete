import Concrete.Backend.Runtime

/-!
# The rendered runtime input determines its diagnostics (R-0754, milestone 3, part A)

`qbeDiagnostics_injective`: two diagnostic tables whose runtime inputs
(`Backend.Runtime.qbeDiagnostics`) are equal strings are equal. Each line's data object is
`data $site{i} = { b N, b N, ... }`, one `b N` per UTF-8 byte of the line: the bytes are decimal,
no `}` occurs before the object's closing brace, no `,` inside an entry, and the objects end at
`data $bad`, whose seventh character (`b`) differs from a line object's (`s`). The proof reads the
rendered text up to that point and nothing after it. It is outside the sealed
`Concrete/Backend/Runtime.lean`, which it reads but does not change.
-/

namespace Concrete.NativeImage.RuntimeTable

open Concrete.Backend.Runtime

/-! ## Cancelling at a separator -/

/-- Two lists that are each a prefix without `c` followed by `c` agree on the prefix and on what
follows. -/
theorem cancel_at {c : Char} :
    ∀ {a b X Y : List Char}, c ∉ a → c ∉ b → a ++ c :: X = b ++ c :: Y → a = b ∧ X = Y
  | [], [], _, _, _, _, h => ⟨rfl, (List.cons.inj h).2⟩
  | [], y :: _, _, _, _, hb, h => absurd ((List.cons.inj h).1 ▸ List.mem_cons_self) hb
  | x :: _, [], _, _, ha, _, h => absurd ((List.cons.inj h).1 ▸ List.mem_cons_self) ha
  | x :: a, y :: b, _, _, ha, hb, h => by
    obtain ⟨hxy, h⟩ := List.cons.inj h
    obtain ⟨hab, hXY⟩ := cancel_at (fun m => ha (List.mem_cons_of_mem _ m))
      (fun m => hb (List.mem_cons_of_mem _ m)) h
    exact ⟨hxy ▸ hab ▸ rfl, hXY⟩

/-- Every element of an intercalation is in the separator or in a piece. -/
theorem mem_intercalate {P : Char → Prop} {sep : List Char} (hs : ∀ x ∈ sep, P x) :
    ∀ {l : List (List Char)}, (∀ p ∈ l, ∀ x ∈ p, P x) → ∀ x ∈ sep.intercalate l, P x
  | [], _, x, hx => by simp at hx
  | [p], hl, x, hx => by
    rw [List.intercalate_singleton] at hx
    exact hl p List.mem_cons_self x hx
  | p :: q :: l, hl, x, hx => by
    rw [List.intercalate_cons_of_ne_nil (List.cons_ne_nil q l)] at hx
    rcases List.mem_append.mp hx with hx | hx
    · rcases List.mem_append.mp hx with hx | hx
      · exact hl p List.mem_cons_self x hx
      · exact hs x hx
    · exact mem_intercalate hs (fun r hr => hl r (List.mem_cons_of_mem _ hr)) x hx

/-- **An intercalation by a separator starting with `c` determines its pieces** when no piece is
empty or contains `c`. -/
theorem intercalate_inj {c : Char} {rest : List Char} :
    ∀ {l₁ l₂ : List (List Char)}, (∀ p ∈ l₁, c ∉ p ∧ p ≠ []) → (∀ p ∈ l₂, c ∉ p ∧ p ≠ []) →
      (c :: rest).intercalate l₁ = (c :: rest).intercalate l₂ → l₁ = l₂
  | [], [], _, _, _ => rfl
  | [], p :: l, _, h₂, h => by
    have hp := (h₂ p List.mem_cons_self).2
    cases l with
    | nil => rw [List.intercalate_nil, List.intercalate_singleton] at h; exact absurd h.symm hp
    | cons q l =>
      rw [List.intercalate_nil, List.intercalate_cons_of_ne_nil (List.cons_ne_nil q l)] at h
      cases p with
      | nil => exact absurd rfl hp
      | cons => cases h
  | p :: l, [], h₁, _, h => by
    have hp := (h₁ p List.mem_cons_self).2
    cases l with
    | nil => rw [List.intercalate_nil, List.intercalate_singleton] at h; exact absurd h hp
    | cons q l =>
      rw [List.intercalate_nil, List.intercalate_cons_of_ne_nil (List.cons_ne_nil q l)] at h
      cases p with
      | nil => exact absurd rfl hp
      | cons => cases h
  | p₁ :: l₁, p₂ :: l₂, h₁, h₂, h => by
    have c₁ := (h₁ p₁ List.mem_cons_self).1
    have c₂ := (h₂ p₂ List.mem_cons_self).1
    cases l₁ with
    | nil =>
      cases l₂ with
      | nil =>
        rw [List.intercalate_singleton, List.intercalate_singleton] at h
        rw [h]
      | cons q l =>
        rw [List.intercalate_singleton, List.intercalate_cons_of_ne_nil (List.cons_ne_nil q l)] at h
        exact absurd (h ▸ List.mem_append_left _ (List.mem_append_right _ List.mem_cons_self)) c₁
    | cons q₁ l₁ =>
      cases l₂ with
      | nil =>
        rw [List.intercalate_singleton, List.intercalate_cons_of_ne_nil (List.cons_ne_nil q₁ l₁)] at h
        exact absurd (h ▸ List.mem_append_left _ (List.mem_append_right _ List.mem_cons_self)) c₂
      | cons q₂ l₂ =>
        rw [List.intercalate_cons_of_ne_nil (List.cons_ne_nil q₁ l₁),
          List.intercalate_cons_of_ne_nil (List.cons_ne_nil q₂ l₂)] at h
        simp only [List.append_assoc, List.cons_append] at h
        obtain ⟨hp, hrest⟩ := cancel_at c₁ c₂ h
        have := intercalate_inj (fun p hp => h₁ p (List.mem_cons_of_mem _ hp))
          (fun p hp => h₂ p (List.mem_cons_of_mem _ hp)) (List.append_cancel_left hrest)
        rw [hp, this]

/-! ## Bytes as a list -/

theorem toList_loop (b : ByteArray) : ∀ (k i : Nat) (r : List UInt8), b.size - i = k →
    ByteArray.toList.loop b i r = r.reverse ++ b.data.toList.drop i := by
  have hlen : b.data.toList.length = b.size := Array.length_toList
  intro k
  induction k with
  | zero =>
    intro i r hk
    rw [ByteArray.toList.loop]
    have : ¬ i < b.size := by omega
    simp only [this, ↓reduceIte]
    rw [List.drop_eq_nil_of_le (by omega), List.append_nil]
  | succ k ih =>
    intro i r hk
    rw [ByteArray.toList.loop]
    have hi : i < b.size := by omega
    simp only [hi, ↓reduceIte]
    rw [ih (i + 1) _ (by omega), List.drop_eq_getElem_cons (by omega : i < b.data.toList.length)]
    simp only [List.reverse_cons, List.append_assoc, List.cons_append, List.nil_append]
    congr 2
    simp [ByteArray.get!, hi]

/-- `ByteArray.toList` lists the array's bytes. -/
theorem byteArray_toList (b : ByteArray) : b.toList = b.data.toList := by
  rw [ByteArray.toList, toList_loop b _ 0 [] rfl]
  rfl

/-! ## The text of a line's data object -/

/-- The decimal digits of `n`, as `toString` renders them. -/
theorem digit_of_mem {n : Nat} {x : Char} (hx : x ∈ (toString n).toList) : x.isDigit = true := by
  rw [Nat.toString_eq_repr, Nat.repr_eq_ofList_toDigits, String.toList_ofList] at hx
  exact Nat.isDigit_of_mem_toDigits (by decide) (by decide) hx

/-- One entry of a data object: `b`, a space and the byte's decimal value. -/
def entry (b : UInt8) : List Char := 'b' :: ' ' :: (toString b.toNat).toList

theorem toList_entry (b : UInt8) : (s!"b {b}").toList = entry b := by
  show ("b " ++ toString b.toNat).toList = _
  rw [String.toList_append]
  rfl

theorem entry_inj {a b : UInt8} (h : entry a = entry b) : a = b := by
  simp only [entry, List.cons.injEq, true_and] at h
  rw [Nat.toString_eq_repr, Nat.toString_eq_repr, Nat.toList_repr, Nat.toList_repr] at h
  have := congrArg (fun digits => Nat.ofDigitChars 10 digits 0) h
  simp only [Nat.ofDigitChars_ten_toDigits] at this
  exact UInt8.toNat_inj.mp this

/-- An entry's characters: `b`, a space and decimal digits. -/
theorem mem_entry {b : UInt8} {x : Char} (hx : x ∈ entry b) : x = 'b' ∨ x = ' ' ∨ x.isDigit = true := by
  rcases List.mem_cons.mp hx with h | hx
  · exact .inl h
  rcases List.mem_cons.mp hx with h | hx
  · exact .inr (.inl h)
  · exact .inr (.inr (digit_of_mem hx))

theorem toList_qbeBytes (s : String) :
    (qbeBytes s).toList = [',', ' '].intercalate (s.toUTF8.data.toList.map entry) := by
  unfold qbeBytes
  rw [String.toList_intercalate, List.map_map, byteArray_toList]
  congr 1
  exact List.map_congr_left fun b _ => toList_entry b

/-- A data object's bytes hold no `}`. -/
theorem brace_not_mem (s : String) : '}' ∉ (qbeBytes s).toList := by
  rw [toList_qbeBytes]
  intro hm
  have := mem_intercalate (P := fun x => x ≠ '}') (sep := [',', ' '])
    (by intro x hx; simp only [List.mem_cons, List.not_mem_nil, or_false] at hx; rcases hx with rfl | rfl <;> decide)
    (l := s.toUTF8.data.toList.map entry) (by
      intro p hp x hx
      obtain ⟨b, -, rfl⟩ := List.mem_map.mp hp
      rcases mem_entry hx with rfl | rfl | hd
      · decide
      · decide
      · rintro rfl; cases hd) _ hm
  exact this rfl

/-- **A data object's bytes determine the line**: equal `qbeBytes` renderings have equal UTF-8
bytes. -/
theorem qbeBytes_inj {s t : String} (h : qbeBytes s = qbeBytes t) : s = t := by
  have hl := congrArg String.toList h
  rw [toList_qbeBytes, toList_qbeBytes] at hl
  have ok : ∀ (u : String), ∀ p ∈ u.toUTF8.data.toList.map entry, ',' ∉ p ∧ p ≠ [] := by
    intro u p hp
    obtain ⟨b, -, rfl⟩ := List.mem_map.mp hp
    refine ⟨fun hm => ?_, List.cons_ne_nil _ _⟩
    rcases mem_entry hm with h | h | h
    · cases h
    · cases h
    · cases h
  have hm := intercalate_inj (ok s) (ok t) hl
  have hb := (List.map_inj_right fun _ _ e => entry_inj e).mp hm
  have : s.toUTF8.data = t.toUTF8.data := Array.toList_inj.mp hb
  exact String.toByteArray_inj.mp (by
    rw [← String.toUTF8_eq_toByteArray, ← String.toUTF8_eq_toByteArray]
    cases hs : s.toUTF8; cases ht : t.toUTF8
    rw [hs, ht] at this; cases this; rfl)

/-! ## The line objects -/

/-- The data object `qbeDiagnostics` renders for the line `x.2` at index `x.1` (`data $site{i}`),
restated to name it; `toList_qbeDiagnostics` shows it is the rendered one. -/
def object (x : Nat × String) : String := s!"data $site{x.1} = \{ {qbeBytes x.2} }\n"

theorem toList_object (i : Nat) (m : String) : (object (i, m)).toList =
    'd' :: 'a' :: 't' :: 'a' :: ' ' :: '$' :: 's' :: 'i' :: 't' :: 'e' ::
      ((toString i).toList ++ ' ' :: '=' :: ' ' :: '{' :: ' ' :: ((qbeBytes m).toList ++ [' ']) ++
        '}' :: ['\n']) := by
  show ("data $site" ++ toString i ++ r" = { " ++ qbeBytes m ++ " }\n").toList = _
  have e₁ : "data $site".toList = ['d', 'a', 't', 'a', ' ', '$', 's', 'i', 't', 'e'] := by decide
  have e₂ : r" = { ".toList = [' ', '=', ' ', '{', ' '] := by decide
  have e₃ : " }\n".toList = [' ', '}', '\n'] := by decide
  simp only [String.toList_append, e₁, e₂, e₃, List.append_assoc, List.cons_append, List.nil_append]

/-- **The line objects from index `n` determine their lines**, when each run of objects is followed
by `data $b`. -/
theorem objects_inj : ∀ {n : Nat} {d₁ d₂ : List String} {Y₁ Y₂ : List Char},
    ((indexedFrom n d₁).map object).flatMap String.toList ++
        'd' :: 'a' :: 't' :: 'a' :: ' ' :: '$' :: 'b' :: Y₁ =
      ((indexedFrom n d₂).map object).flatMap String.toList ++
        'd' :: 'a' :: 't' :: 'a' :: ' ' :: '$' :: 'b' :: Y₂ → d₁ = d₂
  | _, [], [], _, _, _ => rfl
  | n, [], m :: d, _, _, h => by
    simp only [indexedFrom, List.map_cons, List.flatMap_cons, toList_object, List.map_nil,
      List.flatMap_nil, List.nil_append, List.cons_append, List.append_assoc, List.cons.injEq] at h
    exact absurd h.2.2.2.2.2.2.1 (by decide)
  | n, m :: d, [], _, _, h => by
    simp only [indexedFrom, List.map_cons, List.flatMap_cons, toList_object, List.map_nil,
      List.flatMap_nil, List.nil_append, List.cons_append, List.append_assoc, List.cons.injEq] at h
    exact absurd h.2.2.2.2.2.2.1 (by decide)
  | n, m₁ :: d₁, m₂ :: d₂, _, _, h => by
    simp only [indexedFrom, List.map_cons, List.flatMap_cons, toList_object, List.cons_append,
      List.append_assoc, List.cons.injEq, true_and, List.append_cancel_left_eq] at h
    have nb : ∀ m : String, '}' ∉ (qbeBytes m).toList ++ [' '] := fun m hm => by
      rcases List.mem_append.mp hm with hm | hm
      · exact brace_not_mem m hm
      · simp at hm
    simp only [List.nil_append] at h
    obtain ⟨hq, hrest⟩ := cancel_at (nb m₁) (nb m₂)
      (by simpa only [List.append_assoc, List.cons_append, List.nil_append] using h)
    have hm := qbeBytes_inj (String.toList_injective (List.append_cancel_right hq))
    simp only [List.cons.injEq, true_and] at hrest
    rw [hm, objects_inj hrest]

/-- The rendered runtime input: the line objects, then `data $bad` and the rest. -/
theorem toList_qbeDiagnostics (d : List String) : ∃ Y, (qbeDiagnostics d).toList =
    ((indexedFrom 0 d).map object).flatMap String.toList ++
      'd' :: 'a' :: 't' :: 'a' :: ' ' :: '$' :: 'b' :: Y := by
  unfold qbeDiagnostics
  simp only [String.toList_append, String.toList_join, List.append_assoc]
  exact ⟨_, rfl⟩

/-- **The runtime input determines its diagnostics**: `qbeDiagnostics` is injective. -/
theorem qbeDiagnostics_injective {d₁ d₂ : List String} (h : qbeDiagnostics d₁ = qbeDiagnostics d₂) :
    d₁ = d₂ := by
  obtain ⟨Y₁, h₁⟩ := toList_qbeDiagnostics d₁
  obtain ⟨Y₂, h₂⟩ := toList_qbeDiagnostics d₂
  exact objects_inj (h₁.symm.trans ((congrArg String.toList h).trans h₂))

/-- **The runtime input's bytes determine its diagnostics.** -/
theorem runtimeInput_injective {d₁ d₂ : List String}
    (h : (qbeDiagnostics d₁).toUTF8 = (qbeDiagnostics d₂).toUTF8) : d₁ = d₂ :=
  qbeDiagnostics_injective (String.toByteArray_inj.mp h)

end Concrete.NativeImage.RuntimeTable
