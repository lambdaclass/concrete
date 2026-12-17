import Concrete.Driver.StackPolicy
import Concrete.Premises

/-!
# The stack fact of a published image

`concrete build` publishes, beside each image, the file `<backend>.stack-fact`: the image's stack bound
(`Driver.imageStackDemand`, from its exact bytes), the bound's status, the project's budget, the
verdict, the bound's scope and the premises it rests on
(docs/decisions.md#amendment-2026-12-06-stack-budget, item 4). It is a report, not evidence: it is no
receipt, no replay reads it, and `concrete verify` recomputes it from the published image
(`Native.Reproduce.checkImageRecords`).
-/

namespace Concrete.Native

open Concrete.Backend

/-- A published image's stack fact: `demand` is its stack bound, if established, and `limit` the
project's `[policy] max-stack-bytes`, if set. -/
structure StackFact where
  backend : Interfaces.BackendKind
  target : LCB.Target
  demand : Option Nat
  limit : Option Nat
  deriving DecidableEq

namespace StackFact

/-- The fact of `image`. -/
def of (backend : Interfaces.BackendKind) (target : LCB.Target) (limit : Option Nat)
    (image : ByteArray) : StackFact :=
  ⟨backend, target, Driver.imageStackDemand target image, limit⟩

/-- The status of the bound and the verdict on the budget. -/
def verdict (fact : StackFact) : List String :=
  match fact.demand with
  | none =>
    let blocker := if Driver.checksImages fact.target then
        "the final-image checker does not accept the image"
      else s!"no final-image checker for {fact.target.name}"
    [s!"status: notEstablished ({blocker})", "verdict: notEstablished"]
  | some demand =>
    let within := demand ≤ fact.limit.getD Driver.productionImageStackBytes
    [s!"status: conditional on {", ".intercalate (Premises.stackFactPremises.map Premises.Key.id)}",
      s!"bound: {demand} bytes",
      s!"verdict: {if within then "within budget" else "over budget"}"]

/-- The bytes of the published file. -/
def render (fact : StackFact) : String :=
  let budget := match fact.limit with
    | some limit => s!"budget: {limit} bytes ([policy] max-stack-bytes)"
    | none => s!"budget: {Driver.productionImageStackBytes} bytes (default)"
  "\n".intercalate
    ([s!"stack bound of the {fact.backend.displayName} image for {fact.target.name}"] ++ fact.verdict ++
      [budget, s!"scope: {Premises.stackFactScope}"]) ++ "\n"

end StackFact

end Concrete.Native
