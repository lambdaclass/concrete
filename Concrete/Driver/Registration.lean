import Concrete.Interfaces.Pipeline

/-!
# Registered executable instances

An executable instance is selected by its key: the slice, the backend and the route. The
profile it runs at must name the key's backend (`ProfileFor`), so an instance cannot be
run at another backend's profile. Executable registration does not depend on any proof or
report module: the chain proof (`Concrete.Chain`) and the trust report consume it.
-/

namespace Concrete.Driver

open Concrete.Interfaces ConcreteSpec.StageInterface

/-- The key that selects a registered instance. -/
structure InstanceKey where
  slice : Slice
  backend : BackendKind
  route : Route
  deriving DecidableEq, Repr

/-- A full compilation profile for backend `b`. -/
abbrev ProfileFor (b : BackendKind) := {p : Profile // p.backend = b}

/-- Select `profile` for backend `b`; `none` when it names another backend. -/
def ProfileFor.select? (b : BackendKind) (profile : Profile) : Option (ProfileFor b) :=
  if h : profile.backend = b then some ⟨profile, h⟩ else none

theorem ProfileFor.select?_eq_some {b : BackendKind} {profile : Profile} {p : ProfileFor b}
    (h : ProfileFor.select? b profile = some p) : p.val = profile := by
  unfold ProfileFor.select? at h
  split at h
  · cases h; rfl
  · cases h

/-- The executable part of a registered instance: its pass bundle at every profile of the
key's backend, at the key's slice. -/
structure ExecutableInstance (key : InstanceKey) where
  passes : (p : ProfileFor key.backend) → Passes key.slice p.val

/-- The claim a build records and a replay selects: the key, the claim's statement, the
receipt format and the evidence version. Build and replay select the instance, the claim and its
codec together by this identity and the full profile (`Certificate.selectClaim`). -/
structure ClaimId where
  key : InstanceKey
  statement : Lean.Name
  format : Nat
  evidenceVersion : Nat
  deriving DecidableEq, Repr

-- A profile of another backend is rejected at selection.
example (target : Backend.LCB.Target) (slots stack work : Nat) :
    ProfileFor.select? .lcb ⟨.llvm, target, slots, stack, work⟩ = none := rfl

end Concrete.Driver
