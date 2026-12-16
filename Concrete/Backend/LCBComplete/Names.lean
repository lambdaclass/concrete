import LeanCompilerBackend.IR

/-!
# The names the package gives a numbered body

Body admission names value `i` `v<i>` and block `i` `b<i>`, then admits the named function. These
names are valid identifiers and distinct.
-/

namespace Concrete.Backend.LCBComplete

open LeanCompilerBackend

/-- `prefix ++ i`, as the package spells it. -/
def numbered (letter : Char) (i : Nat) : String := String.singleton letter ++ toString i

theorem numbered_injective {letter : Char} {i j : Nat} (same : numbered letter i = numbered letter j) : i = j := by
  have lists := congrArg String.toList same
  simp only [numbered, String.toList_append, String.toList_singleton, List.cons_append,
    List.nil_append, List.cons.injEq, true_and] at lists
  have digits := congrArg (fun digits => Nat.ofDigitChars 10 digits 0) lists
  simpa only [Nat.toString_eq_repr, Nat.toList_repr, Nat.ofDigitChars_ten_toDigits] using digits

theorem numbered_valid {letter : Char} (alpha : letter.isAlpha = true) (ascii : letter.toNat < 128) (i : Nat) :
    validIdentifier (numbered letter i) = true := by
  have chars : (numbered letter i).toList = letter :: Nat.toDigits 10 i := by
    simp only [numbered, String.toList_append, String.toList_singleton, List.cons_append, List.nil_append]
    exact congrArg _ Nat.toList_repr
  have full : (numbered letter i).isEmpty = false := by
    cases h : (numbered letter i).isEmpty
    · rfl
    · rw [String.isEmpty_iff.mp h] at chars; cases chars
  have digits : ∀ c ∈ Nat.toDigits 10 i, (c.toNat < 128) ∧ c.isAlphanum = true := fun c m => by
    have digit := Nat.isDigit_of_mem_toDigits (by decide) (by decide) m
    have range := Char.isDigit_iff_toNat.mp digit
    have : '9'.toNat = 57 := rfl
    exact ⟨by omega, by simp [Char.isAlphanum, digit]⟩
  have letters : ((numbered letter i).toList.all fun c =>
      c.toNat < 128 && (c.isAlphanum || c == '_' || c == '.' || c == '$')) = true := by
    rw [chars, List.all_cons, List.all_eq_true.mpr fun c m => by rw [(digits c m).2, decide_eq_true (digits c m).1]; rfl]
    simp [ascii, Char.isAlphanum, alpha]
  unfold validIdentifier
  rw [full, letters, chars, show (letter :: Nat.toDigits 10 i).head! = letter from rfl, alpha]
  rfl

end Concrete.Backend.LCBComplete
