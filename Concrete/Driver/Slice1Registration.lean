import Concrete.Driver.Slice0Registration
import Concrete.Driver.Slice1Evidence

/-!
# The Slice 1 claims

The registration replay selects a Slice 1 run through (`slice1Claims`), next to the Slice 0
registration (`Driver.slice0Claims`). Its instance at every Slice 1 key is the Slice 1 bundle
(`slice1Instance`, `Driver.Slice1.passes`); no other slice is registered here. Its claim at a key
is `slice1Claim`: the statement `Driver.Slice1.SSAPassExact`, the per-run SSA-pass correspondence
that an admitted SSA-pass payload establishes at the selected run
(`Certificate.ssaPassCorrespondence_of_fact`), in the codec's format, at `slice1EvidenceVersion`.

**The bundle is derived from the registration** (`slice1Claims_inst`): a selection this
registration makes at a key is of a Slice 1 key and its instance is `slice1Instance`, so the run
it selects runs `Driver.Slice1.passes` at the selected profile. Replay therefore takes the bundle
from the selection, not from its caller.

**Not here.** `concrete build` does not select Slice 1: the CLI's registration (`Driver.cliClaims`)
stays Slice 0, and no Slice 1 chain is registered for the trusted-base report (`Driver.chains`).
-/

namespace Concrete.Driver

open Concrete.Interfaces ConcreteSpec.StageInterface

/-- The Slice 1 instance of `(backend, route)`: the Slice 1 bundle at every profile of `backend`. -/
def slice1Instance (backend : BackendKind) (route : Route) :
    ExecutableInstance ⟨sliceOne, backend, route⟩ :=
  ⟨fun p => Slice1.passes p.val⟩

/-- The instance this registration selects at a key: the Slice 1 instance at a Slice 1 key; every
other slice is refused. -/
def selectSlice1 (key : InstanceKey) : Except Refusal (ExecutableInstance key) :=
  match key with
  | ⟨slice, backend, route⟩ =>
    if h : slice = sliceOne then by subst h; exact .ok (slice1Instance backend route)
    else .error (.internal s!"no registered Slice 1 instance for slice {slice.val}")

/-- The evidence version of the Slice 1 claims. -/
def slice1EvidenceVersion : Nat := 1

/-- The Slice 1 claim of `key` in `format`: the per-run SSA-pass correspondence. -/
def slice1Claim (format : Nat) (key : InstanceKey) : ClaimId :=
  ⟨key, ``Concrete.Driver.Slice1.SSAPassExact, format, slice1EvidenceVersion⟩

/-- **The Slice 1 registration** over a Slice 1 codec of a codec family whose format is `format`:
the Slice 1 instance at each Slice 1 key (`selectSlice1`) and its claim in the codec's format. -/
def slice1Claims {Codec : Slice → Type} (format : {slice : Slice} → Codec slice → Nat)
    (codec : Codec sliceOne) : ClaimRegistry Codec where
  select := selectSlice1
  claims key :=
    if h : key.slice = sliceOne then
      some ⟨slice1Claim (format codec) key, cast (congrArg Codec h.symm) codec⟩
    else none
  format := format

/-- A selection of the Slice 1 registration is at a Slice 1 key. -/
theorem slice1Claims_slice {Codec : Slice → Type} {format : {slice : Slice} → Codec slice → Nat}
    {codec : Codec sliceOne} {key : InstanceKey} {p : ProfileFor key.backend} {claim : ClaimId}
    {sel : ClaimSelection Codec key p}
    (selected : selectClaim (slice1Claims (Codec := Codec) format codec) key p claim = .ok sel) :
    key.slice = sliceOne := by
  obtain ⟨slice, backend, route⟩ := key
  obtain ⟨inst, -⟩ := selectClaim_ok selected
  by_cases h : slice = sliceOne
  · exact h
  · simp only [slice1Claims, selectSlice1, h, dite_false] at inst
    cases inst

/-- **The selected instance is the Slice 1 instance**, derived from the registration: a selection
of the Slice 1 registration at a Slice 1 key runs the Slice 1 bundle. -/
theorem slice1Claims_inst {Codec : Slice → Type} {format : {slice : Slice} → Codec slice → Nat}
    {codec : Codec sliceOne} {backend : BackendKind} {route : Route} {p : ProfileFor backend}
    {claim : ClaimId} {sel : ClaimSelection Codec ⟨sliceOne, backend, route⟩ p}
    (selected : selectClaim (slice1Claims (Codec := Codec) format codec) ⟨sliceOne, backend, route⟩ p claim = .ok sel) :
    sel.inst = slice1Instance backend route := by
  obtain ⟨inst, -⟩ := selectClaim_ok selected
  exact (Except.ok.inj inst).symm

/-- A Slice 1 selection's carriers are those of the Slice 1 bundle's run on the selected route. -/
theorem slice1Claims_carriers {Codec : Slice → Type} {format : {slice : Slice} → Codec slice → Nat}
    {codec : Codec sliceOne} {backend : BackendKind} {route : Route} {p : ProfileFor backend}
    {claim : ClaimId} {sel : ClaimSelection Codec ⟨sliceOne, backend, route⟩ p}
    (selected : selectClaim (slice1Claims (Codec := Codec) format codec) ⟨sliceOne, backend, route⟩ p claim = .ok sel)
    (input : Source) :
    carriersFor sel.inst p input = carriers (Slice1.passes p.val) route input := by
  rw [slice1Claims_inst selected]
  rfl

end Concrete.Driver
