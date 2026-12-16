/-!
# Success of a checker, step by step

`Ok x`: the check `x` succeeds. One lemma for each shape a `do` block of the pinned package's
checkers elaborates to.
-/

namespace Concrete.Backend.LCBComplete

/-- The run succeeds. -/
def Ok {ε α : Type} (x : Except ε α) : Prop := ∃ a, x = .ok a

/-- One round of a loop that does not stop it. -/
def Goes {ε β : Type} (x : Except ε (ForInStep β)) : Prop := ∃ next, x = .ok (.yield next)

namespace Ok

variable {ε α β : Type}

theorem pure (a : α) : Ok (.ok a : Except ε α) := ⟨a, rfl⟩

theorem bind {x : Except ε α} {k : α → Except ε β} (first : Ok x) (next : ∀ a, Ok (k a)) :
    Ok (x >>= k) := by
  obtain ⟨a, rfl⟩ := first
  exact next a

/-- A step whose result is known. -/
theorem known {x : Except ε α} {k : α → Except ε β} {a : α} (same : x = .ok a) (next : Ok (k a)) : Ok (x >>= k) := by
  rw [same]; exact next

/-- A step whose result has a property the rest uses. -/
theorem bindWith {x : Except ε α} {k : α → Except ε β} {P : α → Prop} (first : ∃ a, x = .ok a ∧ P a)
    (next : ∀ a, P a → Ok (k a)) : Ok (x >>= k) := by
  obtain ⟨a, rfl, has⟩ := first
  exact next a has

theorem map {x : Except ε α} {g : α → β} (ok : Ok x) : Ok (x.map g) := by
  obtain ⟨a, rfl⟩ := ok
  exact ⟨_, rfl⟩

/-- A guard that does not fire, then the rest. -/
theorem guard {c : Prop} [Decidable c] {e : ε} {k : Unit → Except ε β} (passes : ¬ c) (next : Ok (k ())) :
    Ok (if c then (throw e : Except ε Unit) >>= k else k ()) := by
  rw [ite_eq_right passes]; exact next

theorem yes {c : Prop} [Decidable c] {x y : Except ε α} (holds : c) (ok : Ok x) : Ok (if c then x else y) := by
  rw [ite_eq_left holds]; exact ok

theorem no {c : Prop} [Decidable c] {x y : Except ε α} (fails : ¬ c) (ok : Ok y) : Ok (if c then x else y) := by
  rw [ite_eq_right fails]; exact ok

/-- A loop whose every round goes on. -/
theorem list {rows : List α} {step : α → β → Except ε (ForInStep β)}
    (body : ∀ a ∈ rows, ∀ b, Goes (step a b)) : ∀ start, Ok (forIn rows start step) := by
  induction rows with
  | nil => exact fun start => ⟨start, rfl⟩
  | cons a rows ih =>
    intro start
    obtain ⟨next, ran⟩ := body a (.head _) start
    rw [List.forIn_cons, ran]
    exact ih (fun a m => body a (.tail _ m)) next

theorem array {rows : Array α} {step : α → β → Except ε (ForInStep β)}
    (body : ∀ a ∈ rows, ∀ b, Goes (step a b)) (start : β) : Ok (forIn rows start step) := by
  rw [← Array.forIn_toList]
  exact list (fun a m => body a (by simpa using m)) start

theorem range {n : Nat} {step : Nat → β → Except ε (ForInStep β)}
    (body : ∀ i < n, ∀ b, Goes (step i b)) (start : β) : Ok (forIn [:n] start step) := by
  rw [Std.Legacy.Range.forIn_eq_forIn_range']
  exact list (fun a m => body a (by simpa [Std.Legacy.Range.size] using List.mem_range'_1.mp m)) start

end Ok

namespace Goes

variable {ε α β : Type}

theorem go (b : β) : Goes (.ok (.yield b) : Except ε (ForInStep β)) := ⟨b, rfl⟩

theorem bind {x : Except ε α} {k : α → Except ε (ForInStep β)} (first : Ok x) (next : ∀ a, Goes (k a)) :
    Goes (x >>= k) := by
  obtain ⟨a, rfl⟩ := first
  exact next a

theorem guard {c : Prop} [Decidable c] {e : ε} {k : Unit → Except ε (ForInStep β)} (passes : ¬ c)
    (next : Goes (k ())) : Goes (if c then (throw e : Except ε Unit) >>= k else k ()) := by
  rw [ite_eq_right passes]; exact next

theorem no {c : Prop} [Decidable c] {x y : Except ε (ForInStep β)} (fails : ¬ c) (next : Goes y) :
    Goes (if c then x else y) := by
  rw [ite_eq_right fails]; exact next

/-- An optional part, then the rest. -/
theorem optional {γ : Type} {c : Prop} [Decidable c] {x : Except ε γ} {k : γ → Except ε (ForInStep β)} {state : γ}
    (first : c → Ok x) (rest : ∀ s, Goes (k s)) : Goes (if c then x >>= k else k state) := by
  split
  · exact .bind (first ‹_›) rest
  · exact rest _

end Goes

end Concrete.Backend.LCBComplete
