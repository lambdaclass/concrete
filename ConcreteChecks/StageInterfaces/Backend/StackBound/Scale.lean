import Lean.Elab.Command
import ConcreteChecks.StageInterfaces.Backend.StackBound.CallGraph

/-!
# Analyzer results at scale

Control 3 of `ConcreteChecks.StageInterfaces.Backend.StackBound`: a 30-layer diamond chain
(`2^30` call paths), whose analysis the kernel evaluates once, and 4,000-function graphs evaluated
by `run_cmd` (the Lean evaluator, not the kernel). These check results at scale; they measure no
running time.
-/

namespace ConcreteChecks.StageInterfaces.Backend.StackBound

open Concrete Concrete.Backend.StackBound
open ConcreteSpec.Core ConcreteSpec.Project

/-! ## B1 Results at Scale (Diamond Chain + 4,000-Function Graphs; No Timing) -/

/-- Build an `N`-layer diamond chain: `root (16)` → `(L_0, R_0)` → ... → `(L_{N-1}, R_{N-1})`
→ `sink (16)` with `2 * N + 2` nodes and, for `N ≥ 1`, `4 * N` edges and `2^N` distinct call paths.
Each `L_i` has frame `16` and each `R_i` has frame `32`, all call overheads `16`.
Exact worst-case bound = `16 + 16 + N * (32 + 16) + 16 = 48 * N + 48`. -/
private def diamondChain (layers : Nat) : CallGraph :=
  let sinkId := fnId "sink"
  let lId (k : Nat) := fnId s!"L_{k}"
  let rId (k : Nat) := fnId s!"R_{k}"
  let layerNodes (k : Nat) : List FunctionSummary :=
    let nextCalls :=
      if k + 1 == layers then [.direct sinkId 16]
      else [.direct (lId (k + 1)) 16, .direct (rId (k + 1)) 16]
    [ { id := lId k, frameBytes := 16, recursion := .forbidden, calls := nextCalls }
    , { id := rId k, frameBytes := 32, recursion := .forbidden, calls := nextCalls } ]
  let rootCalls :=
    if layers == 0 then [.direct sinkId 16]
    else [.direct (lId 0) 16, .direct (rId 0) 16]
  let rootNode : FunctionSummary :=
    { id := fnMain, frameBytes := 16, recursion := .forbidden, calls := rootCalls }
  let sinkNode : FunctionSummary :=
    { id := sinkId, frameBytes := 16, recursion := .forbidden, calls := [] }
  { functions := rootNode :: ((List.range layers).flatMap layerNodes) ++ [sinkNode] }

set_option maxRecDepth 16384 in
/-- Exponential-path DAG control: 30-layer diamond chain (62 functions, 120 edges,
`2^30 > 1.07 billion` paths) computes the exact bound `48 * 30 + 48 = 1488` bytes. -/
theorem f5_diamond_chain_30_fast :
    analyzeCallGraph (diamondChain 30) fnMain = .ok ⟨fnMain, 1488, []⟩ ∧
    checkStackBudget (diamondChain 30) fnMain 1488 [] = .ok ⟨fnMain, 1488, 1488, []⟩ ∧
    checkStackBudget (diamondChain 30) fnMain 1487 [] =
      .error ⟨⟨fnMain, .maxStackBytes 1487, .function, .contradicted⟩, some 1488, none⟩ := by
  -- The kernel evaluates the analysis once; both budget checks read that one report.
  have analysis : analyzeCallGraph (diamondChain 30) fnMain = .ok ⟨fnMain, 1488, []⟩ := by
    decide +kernel
  unfold checkStackBudget
  rw [analysis]
  exact ⟨rfl, by decide, by decide⟩

/-- Linear call chain of `n` functions (`c_0 → c_1 → ... → c_{n-1}`), each 16 B, 0 overhead.
Exact bound = `16 * n`. -/
private def chainGraph (n : Nat) : CallGraph :=
  let fns := (List.range n).map fun i =>
    { id := fnId s!"c_{i}", frameBytes := 16, recursion := .forbidden,
      calls := if i + 1 < n then [.direct (fnId s!"c_{i + 1}") 0] else [] }
  { functions := fns }

/-- Single `n`-node cyclic ring SCC (`r_0 → r_1 → ... → r_{n-1} → r_0`) with `.bounded 5` on
`r_0`, each 16 B, 0 overhead. Exact bound = `5 * 16 + 16 = 96`. -/
private def ringGraph (n : Nat) : CallGraph :=
  let fns := (List.range n).map fun i =>
    { id := fnId s!"r_{i}", frameBytes := 16,
      recursion := if i == 0 then .bounded 5 else .forbidden,
      calls := [.direct (fnId s!"r_{(i + 1) % n}") 0] }
  { functions := fns }

/-- Single `n`-node star SCC: hub `s_0` (`.bounded 3`) calls all spokes `s_1..s_{n-1}`, and each
spoke calls `s_0`; each 16 B, 0 overhead. Exact bound = `3 * 16 + 16 = 64`. -/
private def starSCCGraph (n : Nat) : CallGraph :=
  let hubCalls := (List.range (n - 1)).map fun j => .direct (fnId s!"s_{j + 1}") 0
  let hub : FunctionSummary :=
    { id := fnId "s_0", frameBytes := 16, recursion := .bounded 3, calls := hubCalls }
  let spokes := (List.range (n - 1)).map fun j =>
    { id := fnId s!"s_{j + 1}", frameBytes := 16, recursion := .forbidden,
      calls := [.direct (fnId "s_0") 0] }
  { functions := hub :: spokes }

/-- `pairs` chained 2-node cyclic SCCs (`2 * pairs` functions total): each pair `(pa_i, pb_i)` has
`pa_i` (`.bounded 1`, 8 B, calls `pb_i` with overhead 8) and `pb_i` (`.forbidden`, 8 B, calls
`pa_i` with overhead 8 and `pa_{i+1}` with overhead 8 if `i + 1 < pairs`).
Exact bound for `pairs ≥ 1` is `32 * pairs - 8`. -/
private def disjointPairsGraph (pairs : Nat) : CallGraph :=
  let fns := (List.range pairs).flatMap fun i =>
    let a := fnId s!"pa_{i}"
    let b := fnId s!"pb_{i}"
    let next := if i + 1 < pairs then [.direct (fnId s!"pa_{i + 1}") 8] else []
    [ { id := a, frameBytes := 8, recursion := .bounded 1, calls := [.direct b 8] }
    , { id := b, frameBytes := 8, recursion := .forbidden, calls := .direct a 8 :: next } ]
  { functions := fns }

/-- Premise-heavy graph: `pf_main` (16 B) calls `pf_leaf` (16 B) with overhead 0, and `pf_leaf` makes
`n` modelled foreign calls (overhead 0, 8 B) carrying `n` distinct premises, followed by the same
`n` premises again. Exact bound `16 + 16 + 8 = 40`; exact premise list `pf_0, ..., pf_{n-1}`.
Checks the exact deduplicated premise list at `n = 4000`. -/
private def premiseFanGraph (n : Nat) : CallGraph :=
  let sites := (List.range n).map fun i => CallSite.foreign "ext" 0 (some (8, premAt s!"pf_{i}"))
  { functions :=
      [ { id := fnId "pf_main", frameBytes := 16, recursion := .forbidden,
          calls := [.direct (fnId "pf_leaf") 0] }
      , { id := fnId "pf_leaf", frameBytes := 16, recursion := .forbidden, calls := sites ++ sites } ] }

private def premiseFanExpected (n : Nat) : Except StackBoundError StackBoundReport :=
  .ok ⟨fnId "pf_main", 40, (List.range n).map fun i => premAt s!"pf_{i}"⟩

/-- `n` distinct functions followed by a duplicate of `c_0` at the end. -/
private def dupAtEndGraph (n : Nat) : CallGraph :=
  let base := (chainGraph n).functions
  { functions := base ++ [{ id := fnId "c_0", frameBytes := 16, recursion := .forbidden, calls := [] }] }

-- B1 large-graph control (4,000 functions across all four topologies + duplicate-at-end +
-- 4,000 premises on one leaf + deterministic hash-index bucket distribution check). Results only.
open Lean Elab Command in
run_cmd liftCoreM do
  let n := 4000
  let chain := chainGraph n
  -- Deterministic hash-index verification on 4,000 functions: power-of-2 table >= 2*n,
  -- total entries = n, and bounded max bucket chain (catches regression to a single bucket / list).
  match buildFnIndex chain.functions.toArray with
  | .error dup => throwError s!"B1 control: unexpected duplicate in chainGraph {n}: {dup.name.text}"
  | .ok idx =>
    let mut total := 0
    let mut maxBucket := 0
    for bk in idx.buckets do
      total := total + bk.length
      if bk.length > maxBucket then maxBucket := bk.length
    unless idx.buckets.size == 8192 && total == n && maxBucket ≤ 12 do
      throwError s!"B1 control: bad FnIndex spread (buckets={idx.buckets.size}, total={total}, maxBucket={maxBucket})"
  unless analyzeCallGraph chain (fnId "c_0") == .ok ⟨fnId "c_0", 16 * n, []⟩ do
    throwError s!"B1 control: chainGraph {n} returned wrong bound"
  unless analyzeCallGraph (ringGraph n) (fnId "r_0") == .ok ⟨fnId "r_0", 96, []⟩ do
    throwError s!"B1 control: ringGraph {n} returned wrong bound"
  unless analyzeCallGraph (starSCCGraph n) (fnId "s_0") == .ok ⟨fnId "s_0", 64, []⟩ do
    throwError s!"B1 control: starSCCGraph {n} returned wrong bound"
  let pairs := 2000
  unless analyzeCallGraph (disjointPairsGraph pairs) (fnId "pa_0") ==
      .ok ⟨fnId "pa_0", 32 * pairs - 8, []⟩ do
    throwError s!"B1 control: disjointPairsGraph {pairs} returned wrong bound"
  unless analyzeCallGraph (dupAtEndGraph n) (fnId "c_0") == .error (.duplicateFunction (fnId "c_0")) do
    throwError s!"B1 control: dupAtEndGraph {n} did not refuse duplicate"
  unless analyzeCallGraph (premiseFanGraph n) (fnId "pf_main") == premiseFanExpected n do
    throwError s!"B1 control: premiseFanGraph {n} returned wrong report"

end ConcreteChecks.StageInterfaces.Backend.StackBound
