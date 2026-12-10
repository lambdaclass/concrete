import Concrete.Driver.Registry

/-!
# The SSA incoming-binding check builds no binding cache before its first reservation

`checkIncoming` is `@[csimp]`-replaced in compiled code by `checkIncomingFast`, which is
`checkIncomingWith` with the closure table `cachedTable`. That table's first fact reserves with
`reserveFirst`, which builds the graph's `BindingCache` (every block's binding event rows and the
reservation tally) while it charges. The metered reference (`checkIncomingWith site graph
(meteredTable site graph)`) builds no cache. Both spend the same ticks and give the same verdicts
(`checkIncoming_eq_checkIncomingFast`), so the checker's ticks cannot tell where a cache is built;
this control counts the Lean runtime's heartbeats instead (`IO.getNumHeartbeats`: the small
allocations of this thread), which are deterministic for a run once its constants are evaluated.
Each count is taken in three rounds; the first is a warm-up and the other two must agree.

It runs registered fixtures (by default `lcb_value_limit.con` and `bindings.con`) through the
production pipeline and, for every Memory function graph, measures the allocations of building the
graph's cache by its definition (`bindingCache`), which must be positive, and then requires:

- the whole check at zero ticks, at one tick less than it spends before its closure table
  (measured with a probe table), at exactly that many ticks (refused at the table's first tick)
  and at one more (the table's first tick passes and the first fact's reservation refuses, at
  2,072,206 ticks on `lcb_value_limit.con`): the reference's verdict (rule and site) and exactly
  the reference's allocation count. An implementation that builds the cache once the check reaches
  its table, before the first reservation, allocates the build in the last two;
- the closure table alone, on the graph's binding starts and read facts, at every budget below
  `tableBudgets` (refused at its first tick, then within the first fact's reservation): the
  reference's verdict; at zero ticks, exactly the reference's allocation count; and, where the
  first fact's reservation spends at least ten times `tableBudgets` units (so each refusal stops
  within its first tenth), at most half the build's allocations more than the reference. The
  first reservation builds its rows as it charges, so within it the count is not the reference's.

The same two requirements are applied to `forcedTable`, which is `cachedTable` after building the
graph's cache at table entry, before the table's first tick: each must refuse it, and its whole
check must allocate exactly the build more than the reference at the last two budgets above and
exactly the reference's count at the first two.
-/

open Concrete Concrete.Interfaces Concrete.Driver Concrete.Memory.SSARenamingCheck
open ConcreteSpec.StageInterface ConcreteSpec.Core Concrete.Memory.ReferenceSSA

/-- The closure table is compared with the reference at every budget below this: refused at its
first tick, then within the first fact's reservation. -/
private def tableBudgets := 64

/-- `value`, through a call the compiler cannot see through: a counted run that passes its inputs
through `fresh round` cannot be evaluated once, outside the counted region. -/
@[noinline] private def fresh {α : Type} (_round : Nat) (value : α) : α := value

/-- A verdict: the refused rule and site, or the rows and remaining ticks. -/
private abbrev Verdict := Sum (RuleId × Occurrence) (Nat × Nat)

private def verdict {graph : EarlyMemGraph slice0}
    (result : Except CheckFailure (IncomingAnalysis graph × Nat)) : Verdict :=
  match result with
  | .ok (analysis, rest) => .inr (analysis.rows.length, rest)
  | .error failure => .inl (failure.rule, failure.site)

/-- A closure table's verdict: the refused rule and site, or the rows and remaining ticks. -/
private def tableVerdict {spec : List ((PlaceId × EarlyTy) × List BindingNode)}
    (result : Except CheckFailure ({ rows // rows = spec } × Nat)) : Verdict :=
  match result with
  | .ok (rows, rest) => .inr (rows.val.length, rest)
  | .error failure => .inl (failure.rule, failure.site)

private def describe : Verdict → String
  | .inl (rule, site) => s!"refused {rule.name} rev {rule.rev} at {site.fn.name.text} block \
    {site.block.id} {repr site.slot}"
  | .inr (rows, rest) => s!"{rows} rows, {rest} ticks left"

/-- The heartbeats (small allocations) of evaluating `run round` and its verdict, in rounds 0, 1
and 2. Round 0 evaluates the constants the run uses; rounds 1 and 2 must allocate the same. -/
private def allocations (what : String) (run : Nat → Verdict) : IO (Nat × Verdict) := do
  let mut counts := #[]
  let mut observed := Sum.inr (0, 0)
  for round in [0:3] do
    let start ← IO.getNumHeartbeats
    observed := run round
    let stop ← IO.getNumHeartbeats
    counts := counts.push (stop - start)
  unless counts[1]! == counts[2]! do
    throw (IO.userError s!"{what}: allocations differ between rounds: {counts}")
  return (counts[2]!, observed)

/-- The units `checkIncomingWith` spends before it calls its closure table: a probe table that
refuses with the remaining budget in its rule revision. -/
private def tableCost (site : Occurrence) (graph : EarlyMemGraph slice0) (budget : Nat) : Option Nat :=
  match checkIncomingWith site graph (fun _ _ remaining => .error ⟨⟨`probe, remaining⟩, site⟩) budget with
  | .error ⟨⟨`probe, remaining⟩, _⟩ => some (budget - remaining)
  | _ => none

/-- Reads `cache`, so a caller's argument is built before the call; spends nothing. -/
@[noinline] private def keep {graph : EarlyMemGraph slice0} {isCopy : EarlyTy → Bool}
    (cache : BindingCache graph isCopy) : CheckM Unit :=
  fun remaining => .ok ((), remaining + cache.rows.length - cache.rows.length)

/-- The negative control: `cachedTable` after building the graph's cache at table entry, before
the table's first tick. Same ticks and verdicts as `cachedTable`. -/
private def forcedTable (site : Occurrence) (graph : EarlyMemGraph slice0) (roots : List BlockId)
    facts := do
  keep (bindingCache graph (sliceLanguage slice0).operands.isCopy)
  cachedTable site graph roots facts

/-- One graph's fixture: the closure table's inputs, its first reservation's units, the budget at
which the check reaches its closure table, and the allocations of building the cache. -/
private structure Fixture where
  name : String
  site : Occurrence
  graph : EarlyMemGraph slice0
  roots : List BlockId
  facts : List (PlaceId × EarlyTy)
  reach : Nat
  firstUnits : Nat
  build : Nat

/-- The whole check's budgets: zero, one tick before its closure table, at its first tick, and
one tick later at the first reservation. -/
private def Fixture.budgets (fixture : Fixture) : List Nat :=
  [0, fixture.reach - 1, fixture.reach, fixture.reach + 1]

/-- The whole check run by `run` (round, budget) and the reference at each of the fixture's
budgets: the reference's verdict, `run`'s, and its allocations minus the reference's. -/
private def wholeCheck (fixture : Fixture) (label : String)
    (run : Nat → Nat → Verdict) : IO (List (Nat × Verdict × Verdict × Int)) := do
  let { site, graph, .. } := fixture
  fixture.budgets.mapM fun budget => do
    let (reference, expected) ← allocations s!"{fixture.name}: reference check, {budget} ticks"
      fun round => verdict (checkIncomingWith (fresh round site) graph (meteredTable site graph) budget)
    let (count, observed) ← allocations s!"{fixture.name}: {label} check, {budget} ticks" (run · budget)
    return (budget, expected, observed, Int.ofNat count - Int.ofNat reference)

/-- The first failure of the whole-check requirement, if any. -/
private def wholeCheckFailure (fixture : Fixture) (label : String)
    (results : List (Nat × Verdict × Verdict × Int)) : Option String :=
  results.findSome? fun (budget, expected, observed, extra) =>
    if expected != observed then
      some s!"{fixture.name}: {label} check, {budget} ticks: {describe observed}, the reference \
        {describe expected}"
    else if !(observed matches .inl _) then
      some s!"{fixture.name}: {label} check, {budget} ticks: no refusal: {describe observed}"
    else if extra != 0 then
      some s!"{fixture.name}: {label} check, {budget} ticks: {extra} allocations more than the \
        reference (building the cache: {fixture.build})"
    else none

/-- The closure table run by `table` (round, budget) against the reference at every budget below
`tableBudgets`: the first failure of the closure-table requirement, if any, and the largest
excess of allocations over the reference. -/
private def tableFailure (fixture : Fixture) (label : String)
    (table : Nat → Nat → Verdict) : IO (Option String × Int) := do
  let { name, site, graph, roots, facts, .. } := fixture
  let counted := 10 * tableBudgets ≤ fixture.firstUnits
  let mut most : Int := 0
  for budget in List.range tableBudgets do
    let (reference, expected) ← allocations s!"{name}: reference closure table, {budget} ticks"
      fun round => tableVerdict (meteredTable (fresh round site) graph roots facts budget)
    let (count, observed) ← allocations s!"{name}: {label} closure table, {budget} ticks" (table · budget)
    let extra := Int.ofNat count - Int.ofNat reference
    most := max most extra
    if expected != observed then
      return (some s!"{name}: {label} closure table, {budget} ticks: {describe observed}, the \
        reference {describe expected}", most)
    unless observed matches .inl _ do
      return (some s!"{name}: {label} closure table, {budget} ticks: no refusal: {describe observed}", most)
    if budget == 0 && extra != 0 then
      return (some s!"{name}: {label} closure table, 0 ticks: {extra} allocations more than the \
        reference (building the cache: {fixture.build})", most)
    if counted && 2 * extra > fixture.build then
      return (some s!"{name}: {label} closure table, {budget} ticks: {extra} allocations more than \
        the reference, over half of building the cache ({fixture.build})", most)
  return (none, most)

private def fixture (file : String) (fn : FnId) (graph : EarlyMemGraph slice0) : IO Fixture := do
  let isCopy := (sliceLanguage slice0).operands.isCopy
  let site : Occurrence := ⟨fn, ⟨0⟩, .boundary 0⟩
  let name := s!"{file} {fn.name.text}"
  let some reach := tableCost site graph productionSSAWork
    | throw (IO.userError s!"{name}: the check refused before reaching its closure table")
  let .ok (analysis, _) := checkIncomingWith site graph (meteredTable site graph) productionSSAWork
    | throw (IO.userError s!"{name}: the check refused the fixture")
  let facts := analysis.rows.map Prod.fst
  let roots := graph.bindingStarts
  -- The units of the first fact's reservation, from the reference.
  let firstUnits := match facts.head? with
    | some (root, ty) =>
      match bindingRequirementsMetered site graph isCopy roots root ty productionSSAWork with
      | .ok (_, rest) => productionSSAWork - rest
      | .error _ => 0
    | none => 0
  let (build, _) ← allocations s!"{name}: building the binding cache" fun round =>
    let cache := bindingCache (fresh round graph) isCopy
    .inr (cache.rows.length, cache.tally.fixed)
  unless build > 0 do
    throw (IO.userError s!"{name}: building the binding cache allocates nothing")
  return { name, site, graph, roots, facts, reach, firstUnits, build }

/-- Run both requirements on one graph's compiled check, which must meet them, and on
`forcedTable`, which each must refuse. -/
private def checkGraph (fixture : Fixture) : IO Unit := do
  let { name, site, graph, roots, facts, reach, firstUnits, build } := fixture
  IO.println s!"{name}: {graph.blocks.size} blocks, {roots.length} binding starts, {facts.length} \
    read facts; building the binding cache allocates {build}; the closure table is reached after \
    {reach} ticks; the first reservation spends {firstUnits} units"
  let compiled ← wholeCheck fixture "compiled" fun round budget =>
    verdict (checkIncoming (fresh round site) graph budget)
  if let some failure := wholeCheckFailure fixture "compiled" compiled then
    throw (IO.userError failure)
  IO.println s!"  check at {fixture.budgets} ticks: the reference's verdicts and allocation counts"
  let (failure, most) ← tableFailure fixture "compiled" fun round budget =>
    tableVerdict (cachedTable (fresh round site) graph roots facts budget)
  if let some failure := failure then throw (IO.userError failure)
  IO.println <| s!"  closure table at 0 to {tableBudgets - 1} ticks: the reference's verdicts; at most \
    {most} allocations more than the reference" ++
    if 10 * tableBudgets ≤ firstUnits then "" else s!" (not bounded: under {10 * tableBudgets} units)"
  -- The negative control: each requirement refuses the cache built at table entry, and the
  -- variant's whole check differs from the reference exactly by the build where it reaches its table.
  let forced ← wholeCheck fixture "forced" fun round budget =>
    verdict (checkIncomingWith (fresh round site) graph (forcedTable site graph) budget)
  let some refusal := wholeCheckFailure fixture "forced" forced
    | throw (IO.userError s!"{name}: control: the check accepted the cache built at table entry")
  let expected := fixture.budgets.map fun budget => if budget < reach then (0 : Int) else build
  unless forced.map (·.2.2.2) == expected do
    throw (IO.userError s!"{name}: control: the cache built at table entry allocated \
      {forced.map (·.2.2.2)} more than the reference at {fixture.budgets} ticks, not {expected}")
  let (tableRefusal, _) ← tableFailure fixture "forced" fun round budget =>
    tableVerdict (forcedTable (fresh round site) graph roots facts budget)
  let some tableRefusal := tableRefusal
    | throw (IO.userError s!"{name}: control: the closure table accepted the cache built at entry")
  IO.println s!"  control: the cache built at table entry is refused: {refusal}; {tableRefusal}"

def main (args : List String) : IO Unit := do
  let files := if args.isEmpty then ["tests/slice0/lcb_value_limit.con", "tests/slice0/bindings.con"]
    else args
  for file in files do
    let bytes ← IO.FS.readBinFile file
    let some path := (Stages.Input.parsePath file).toOption
      | throw (IO.userError s!"{file}: not a source path")
    let some input := (Stages.Input.ofPath path bytes).toOption
      | throw (IO.userError s!"{file}: the loader refused the source")
    let profile := productionProfile .llvm .x86_64Linux productionSSAWork
    let .ok carriers := carriers (production profile) .checked input.stageSource
      | throw (IO.userError s!"{file}: the pipeline refused the fixture")
    if carriers.memory.functions.isEmpty then
      throw (IO.userError s!"{file}: no Memory function graph")
    for (fn, _, graph) in carriers.memory.functions do
      checkGraph (← fixture file fn graph)
  IO.println s!"ok   {files.length} fixture(s): the SSA incoming check and its closure table refuse at \
    zero ticks, at the table and at the first reservation with the reference's verdicts and \
    allocations; the cache built at table entry is refused"
