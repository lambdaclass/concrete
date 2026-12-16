import Concrete.Driver.Project
import Concrete.ExceptLemmas

/-!
# The stack limit a manifest sets

`Project.stackLimitAt?_limit`: for every manifest that resolves, the limit
`Project.stackLimitAt?` reads beside its key is the resolved `maxStackBytes`, so the key a stack-policy
refusal cites is that of the limit it enforces.
-/

namespace Concrete.Driver.Project

open Concrete.ExceptLemmas
open ConcreteSpec.Project
open ConcreteSpec.Project.Manifest

/-- A loop whose every successful step goes on and keeps an invariant of its state and of what is left
to do ends with it. -/
private theorem forIn_invariant {ε α β : Type _} {f : α → β → Except ε (ForInStep β)}
    (holds : List α → β → Prop)
    (step : ∀ x xs state next, holds (x :: xs) state → f x state = .ok next →
      ∃ state', next = .yield state' ∧ holds xs state') :
    ∀ {xs : List α} {init final : β}, holds xs init → (forIn xs init f : Except ε β) = .ok final →
      holds [] final
  | [], _, _, start, ran => by cases ran; exact start
  | x :: xs, init, final, start, ran => by
    rw [List.forIn_cons] at ran
    obtain ⟨next, stepped, rest⟩ := bind_eq_ok.mp ran
    obtain ⟨state, rfl, kept⟩ := step x xs init next start stepped
    exact forIn_invariant holds step kept rest

private theorem stackLimitIn?_cons (entry : Entry) (entries : List Entry) :
    stackLimitIn? (entry :: entries) = (stackLimitIn? entries).or
      (if entry.path = maxStackBytesPath then (maxStackBytes? entry.value).map (·, entry.key)
        else none) := by
  simp only [stackLimitIn?, List.reverse_cons, List.findSome?_append]
  congr 1
  simp only [List.findSome?]
  generalize (if entry.path = maxStackBytesPath then
    (maxStackBytes? entry.value).map (·, entry.key) else none) = found
  cases found <;> rfl

/-- The path of the one admitted key. -/
private theorem admittedKey?_path_eq {path : List String} {key : PolicyKey}
    (found : admittedKey? [.maxStackBytes] path = some key) :
    key = .maxStackBytes ∧ path = maxStackBytesPath := by
  unfold admittedKey? at found
  split at found
  · obtain ⟨spelled, admitted⟩ := Option.filter_eq_some_iff.mp found
    have same : key = .maxStackBytes := by simpa using admitted
    subst same
    exact ⟨rfl, by rw [← PolicyKey.spelling_ofSpelling? spelled]; rfl⟩
  · cases found

/-- The schema's stack limit is the one read beside its key. -/
private theorem schemaV0_1_stack {pin : Pin} {doc : Document} {settings : Settings}
    (accepted : schemaV0_1 pin doc = .ok settings) :
    settings.maxStackBytes = (stackLimitIn? doc.entries).map (·.1) := by
  unfold schemaV0_1 schemaV0_1At at accepted
  obtain ⟨_, -, accepted⟩ := bind_eq_ok.mp accepted
  obtain ⟨final, ran, done⟩ := bind_eq_ok.mp accepted
  have kept := forIn_invariant
    (fun entries (state : Option Nat × Option Nat × List PolicyKey) =>
      ((stackLimitIn? entries).map (·.1)).or state.2.1 = (stackLimitIn? doc.entries).map (·.1))
    (fun entry entries state next holds stepped => by
      rw [stackLimitIn?_cons] at holds
      dsimp only at stepped
      split at stepped
      · rename_i pin
        cases stepped
        exact ⟨_, rfl, by simpa [pin, show languageRulesVersionPath ≠ maxStackBytesPath by decide]
          using holds⟩
      split at stepped
      · rename_i ticks
        split at stepped
        · cases stepped
          exact ⟨_, rfl, by simpa [ticks, show ssaWorkTicksPath ≠ maxStackBytesPath by decide]
            using holds⟩
        · cases stepped
      split at stepped
      · rename_i found
        split at stepped
        · rename_i limit value
          cases stepped
          refine ⟨_, rfl, ?_⟩
          rw [ite_eq_left (admittedKey?_path_eq found).2, value] at holds
          rw [← holds]
          cases stackLimitIn? entries <;> rfl
        · cases stepped
      · rename_i other found
        exact absurd (admittedKey?_path_eq found).1 other
      · rename_i absent
        have unset : entry.path ≠ maxStackBytesPath := fun same => by
          rw [same, show maxStackBytesPath = PolicyKey.maxStackBytes.path from rfl,
            admittedKey?_path (by simp)] at absent
          cases absent
        generalize (if entry.value = .inlineTable then Item.table entry.path else .key entry.path) = item
          at stepped
        split at stepped
        · cases stepped
          exact ⟨_, rfl, by simpa [unset] using holds⟩
        · cases stepped)
    (by simp) ran
  cases done
  simpa [stackLimitIn?] using kept

/-- **The limit read beside its key is the resolved one**, for every manifest that resolves, and for
single-file mode, which has neither. -/
theorem stackLimitAt?_limit {manifest : Option ByteArray} {resolution : Resolution}
    (resolved : resolve manifest = .ok resolution) :
    (stackLimitAt? manifest).map (·.1) = resolution.settings.maxStackBytes := by
  cases manifest with
  | none =>
    obtain ⟨_, -, done⟩ := bind_eq_ok.mp resolved
    cases done
    rfl
  | some bytes =>
    obtain ⟨⟨version, settings⟩, decoded, done⟩ := bind_eq_ok.mp resolved
    have same : resolution.settings = settings := by
      dsimp only at done
      split at done
      · cases done; rfl
      · cases done
    rw [same]
    unfold decodeManifest at decoded
    obtain ⟨text, read, decoded⟩ := bind_eq_ok.mp decoded
    obtain ⟨doc, document, decoded⟩ := bind_eq_ok.mp decoded
    obtain ⟨pin, -, decoded⟩ := bind_eq_ok.mp decoded
    obtain ⟨selected, chosen, decoded⟩ := bind_eq_ok.mp decoded
    cases selectLanguage_ok (mapError_eq_ok.mp chosen)
    cases pin with
    | none => cases decoded
    | some pin =>
      simp only [schemaOf?_supported] at decoded
      obtain ⟨_, accepted, done⟩ := bind_eq_ok.mp decoded
      cases done
      rw [schemaV0_1_stack (mapError_eq_ok.mp accepted)]
      simp [stackLimitAt?, read, document, Except.toOption]

end Concrete.Driver.Project
