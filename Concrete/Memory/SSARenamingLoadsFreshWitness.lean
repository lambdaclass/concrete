import Concrete.Memory.SSARenamingPointRel

/-!
# Load freshness against the instruction's start map (IR1 spike, unsealed)

Negative witness for `LoadsFresh`. With `rho0 x = v`, the operand list `(move x, copy p)` renames to
`(v, v)` with the single load `v := load p`: `ArgsRename` accepts it, because the `move` drops `x`
from the map before the load is renamed, so a freshness check at the load (against the shrunk map)
passes. The lowered op would read the overwritten `v` for its first operand. `LoadsFresh`, the
clause `InstsRename.cons` checks against the map at the instruction's start, rejects it.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}

/-- The argument renaming accepts the clobbering load (no per-read freshness check). -/
theorem clobberingLoad_argsRename (siteOf : Nat → CFGSite) (ty : language.operands.Ty) (x : PlaceId)
    (p : Place language.operands.Ty ty) (v : SSAValue language.operands.Ty ty) :
    let rho0 : Rho language.operands.Ty lang.literal :=
      fun z => if z = x then some ⟨ty, .value v⟩ else none
    ArgsRename siteOf 0 rho0
      (.cons (.move ⟨⟨x, []⟩, .virtual⟩) (.cons (ReadMode.copy.toMemoryRead ⟨p, .materialized⟩) .nil))
      ([] ++ ([.synthetic (siteOf 1) (.load .copy v p)] ++ []))
      (.cons (.value v) (.cons (.value v) .nil)) (updateRho rho0 x none) :=
  .cons (.virtualMove x (.value v) (by simp)) (.cons (.materializedLoad .copy p v) .nil)

/-- **`LoadsFresh` rejects the clobbering load**, whatever follows it in the instruction's lowered
ops: the load writes `v`, which `rho0` names for `x` at the instruction's start. So no
`InstsRename.cons` lowers an instruction to these ops. -/
theorem clobberingLoad_not_loadsFresh (site : CFGSite) (ty : language.operands.Ty) (x : PlaceId)
    (p : Place language.operands.Ty ty) (v : SSAValue language.operands.Ty ty)
    (tail : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))) :
    let rho0 : Rho language.operands.Ty lang.literal :=
      fun z => if z = x then some ⟨ty, .value v⟩ else none
    ¬ LoadsFresh rho0 (.synthetic site (.load .copy v p) :: tail) := by
  intro rho0 h
  exact h x ⟨ty, .value v⟩ (by simp) (by simp [rho0]) List.mem_cons_self

end Concrete.Memory.SSARenamingSpike
