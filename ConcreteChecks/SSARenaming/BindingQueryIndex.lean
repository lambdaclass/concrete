import Concrete.Memory.SSARenamingCheck.BindingWork

/-!
# A binding query is evaluated only on the graph it was reserved on

`BindingQuery` is indexed by the graph and `isCopy` its reservation charged for, and both
binding-requirement evaluators take a query with the indices of the graph, or the cache, they
evaluate on. The positive control evaluates a reserved query on its own graph's cache. The
negative controls reserve on one graph (or under one `isCopy`) and evaluate on another's cache:
each is refused by elaboration with the index mismatch. The graphs and `isCopy` functions are
variables, so the controls cover every pair that is not definitionally equal, before the metering
audit (`scripts/checks/compiler/ssa_metering.lean`) runs. The negative controls are anonymous
`example`s: Lean's error recovery would add a named declaration whose body is `sorryAx` to the
module, and `scripts/proofs/axioms.sh` and `trust_ban.sh` refuse any `ConcreteChecks` declaration
that depends on it.
-/

namespace Concrete.SSARenamingControls.BindingQueryIndex

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Memory.SSARenamingCheck

/-- A later fact's reservation on `graph`, evaluated on the same graph's cache. -/
def sameGraph {lang : LoweringLanguage EarlyTy} (site : Occurrence) {graph : MemoryGraph lang}
    {isCopy : EarlyTy → Bool} (cache : BindingCache graph isCopy) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) : CheckM (List BindingRequirement) := do
  let query ← reserveCached site graph isCopy cache roots root ty
  return evaluateCachedRequirements cache query.val

/-- The first fact's reservation on `graph`, evaluated on the cache it built. -/
def sameGraphFirst {lang : LoweringLanguage EarlyTy} (site : Occurrence) (graph : MemoryGraph lang)
    (isCopy : EarlyTy → Bool) (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) :
    CheckM (List BindingRequirement) := do
  let first ← reserveFirst site graph isCopy roots root ty
  return evaluateCachedRequirements first.val.2 first.val.1

-- Reserved on `small`, evaluated on the cache of `large`.
/--
error: Application type mismatch: The argument
  query.val
has type
  BindingQuery small isCopy
but is expected to have type
  BindingQuery large isCopy
in the application
  evaluateCachedRequirements largeCache query.val
-/
#guard_msgs in
example {lang : LoweringLanguage EarlyTy} (site : Occurrence) {small large : MemoryGraph lang}
    {isCopy : EarlyTy → Bool} (smallCache : BindingCache small isCopy)
    (largeCache : BindingCache large isCopy) (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) :
    CheckM (List BindingRequirement) := do
  let query ← reserveCached site small isCopy smallCache roots root ty
  return evaluateCachedRequirements largeCache query.val

-- The first reservation on `small`, evaluated on the cache of `large`.
/--
error: Application type mismatch: The argument
  first.val.fst
has type
  BindingQuery small isCopy
but is expected to have type
  BindingQuery large isCopy
in the application
  evaluateCachedRequirements largeCache first.val.fst
-/
#guard_msgs in
example {lang : LoweringLanguage EarlyTy} (site : Occurrence) (small : MemoryGraph lang)
    {large : MemoryGraph lang} {isCopy : EarlyTy → Bool} (largeCache : BindingCache large isCopy)
    (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) : CheckM (List BindingRequirement) := do
  let first ← reserveFirst site small isCopy roots root ty
  return evaluateCachedRequirements largeCache first.val.1

-- Reserved under `isCopy`, evaluated on the same graph's cache under `other`.
/--
error: Application type mismatch: The argument
  query.val
has type
  BindingQuery graph isCopy
but is expected to have type
  BindingQuery graph other
in the application
  evaluateCachedRequirements otherCache query.val
-/
#guard_msgs in
example {lang : LoweringLanguage EarlyTy} (site : Occurrence) {graph : MemoryGraph lang}
    {isCopy other : EarlyTy → Bool} (cache : BindingCache graph isCopy)
    (otherCache : BindingCache graph other) (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) :
    CheckM (List BindingRequirement) := do
  let query ← reserveCached site graph isCopy cache roots root ty
  return evaluateCachedRequirements otherCache query.val

end Concrete.SSARenamingControls.BindingQueryIndex
