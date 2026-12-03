import Concrete.Memory.ReferenceSSA

namespace Concrete.Memory.ReferenceSSA.Register

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

/-- A physical copy creates a synthetic load at its operand site. It needs
no located instruction occurrence or additional source origin. -/
theorem lowerRead_materializedCopy {slice : Slice} {ty : EarlyTy} (site : CFGSite)
    (env : Env slice) (place : Place EarlyTy ty) (next : Nat) :
    lowerRead site env (.copy ⟨place, .materialized⟩) next =
      .ok ([.synthetic site (.load .copy ⟨next⟩ place)], .value ⟨next⟩, next + 1) := rfl

/-- A physical move keeps its read mode and uses the same structural site. -/
theorem lowerRead_materializedMove {slice : Slice} {ty : EarlyTy} (site : CFGSite)
    (env : Env slice) (place : Place EarlyTy ty) (next : Nat) :
    lowerRead site env (.move ⟨place, .materialized⟩) next =
      .ok ([.synthetic site (.load .move ⟨next⟩ place)], .value ⟨next⟩, next + 1) := rfl

end Concrete.Memory.ReferenceSSA.Register
