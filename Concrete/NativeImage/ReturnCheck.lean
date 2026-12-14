import Concrete.NativeImage.Arm64Claim
import Concrete.NativeImage.RuntimeTable

/-!
# O-IW at the checked image: the call site and the table (R-0754, milestone 3, part A)

`tableCheckWith runtimeInput len get` decides, from an image's exact bytes and the runtime input of
a registered output, the table part of O-IW at the image (`Arm64Claim.ImageReturnWords`, plan
step 2): the image has a call site (`Arm64Claim.callSite`) and a linked table
(`Arm64Claim.linkedTable`), each of its lines is UTF-8 text (`lineText`), and the runtime input is
those lines' rendering (`Backend.Runtime.qbeDiagnostics`). Since the rendering is injective
(`RuntimeTable.runtimeInput_injective`), every table whose rendering is the runtime input is the
linked one (`Arm64Claim.TableLinked`, `tableCheck_sound`).
-/

namespace Concrete.NativeImage.ReturnCheck

open Concrete.NativeImage.Arm64Claim
open Concrete.Backend.Runtime (qbeDiagnostics)

/-! ## The table (plan step 2) -/

/-- A line's bytes as text, if they are UTF-8. -/
def lineText (line : List UInt8) : Option String := String.fromUTF8? ⟨line.toArray⟩

theorem lineText_bytes {line : List UInt8} {s : String} (h : lineText line = some s) :
    s.toUTF8.data.toList = line := by
  unfold lineText String.fromUTF8? at h
  split at h
  · cases h; rfl
  · cases h

theorem lineTexts_lines : ∀ {lines : List (List UInt8)} {diagnostics : List String},
    lines.mapM lineText = some diagnostics → tableLines diagnostics = lines
  | [], _, h => by cases h; rfl
  | line :: lines, diagnostics, h => by
    simp only [List.mapM_cons, Option.bind_eq_bind, Option.bind_eq_some_iff, Option.pure_def,
      Option.some.injEq] at h
    obtain ⟨s, hs, rest, hrest, rfl⟩ := h
    simp only [tableLines, List.map_cons] at lineTexts_lines ⊢
    rw [lineText_bytes hs, lineTexts_lines hrest]

/-- **The table check** on the bytes `get` of length `len`: the image's linked table
(`Arm64Claim.linkedTableWith`) is UTF-8 text whose rendering is `runtimeInput`. -/
def tableCheckWith (runtimeInput : ByteArray) (len : Nat) (get : Nat → Option UInt8) : Bool :=
  match linkedTableWith len get with
  | some lines =>
    match lines.mapM lineText with
    | some diagnostics => decide (runtimeInput = (qbeDiagnostics diagnostics).toUTF8)
    | none => false
  | none => false

/-- A linked table has a call site: `linkedTable` starts from it. -/
theorem callSite_of_linkedTable {len : Nat} {get : Nat → Option UInt8} {lines : List (List UInt8)}
    (h : linkedTableWith len get = some lines) : ∃ body ret, callSiteWith len get = some (body, ret) := by
  unfold linkedTableWith at h
  unfold callSiteWith
  split at h
  · next hh t _ _ =>
    unfold linkedTableIn at h
    cases hc : callSiteIn hh get t with
    | none => rw [hc] at h; cases h
    | some site => exact ⟨site.1, site.2, rfl⟩
  · cases h

/-- **The table check is sound**: the image has a call site, and every table whose rendering is
`runtimeInput` is the table its return handler dispatches. -/
theorem tableCheck_sound {runtimeInput : ByteArray} {len : Nat} {get : Nat → Option UInt8}
    (accepted : tableCheckWith runtimeInput len get = true) :
    (∃ body ret, callSiteWith len get = some (body, ret)) ∧
      ∀ diagnostics, runtimeInput = (qbeDiagnostics diagnostics).toUTF8 →
        linkedTableWith len get = some (tableLines diagnostics) := by
  unfold tableCheckWith at accepted
  split at accepted
  · next lines linked =>
    split at accepted
    · next texts read =>
      rw [decide_eq_true_eq] at accepted
      refine ⟨callSite_of_linkedTable linked, fun diagnostics rendered => ?_⟩
      rw [RuntimeTable.runtimeInput_injective (rendered.symm.trans accepted), linked,
        lineTexts_lines read]
    · cases accepted
  · cases accepted

end Concrete.NativeImage.ReturnCheck
