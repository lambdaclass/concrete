import Concrete.Driver.Registry

/-!
# The SSA incoming-binding check builds no binding cache before its first reservation

`checkIncoming` is `@[csimp]`-replaced in compiled code by `checkIncomingFast`, which is
`checkIncomingWith` with the closure table `cachedTable`. That table's first fact reserves with
`reserveFirst`, which builds the graph's `BindingCache` (every block's binding event rows and the
reservation tally) while it charges. This control runs registered fixtures (by default
`lcb_value_limit.con` and `bindings.con`) through the production pipeline and, for every Memory
function graph, compares the compiled check with the metered reference
(`checkIncomingWith site graph (meteredTable site graph)`) and `cachedTable` with `meteredTable`:

- the whole check at zero ticks, at one tick less than it spends before its closure table
  (measured with a probe table), at exactly that many ticks (refused at the table's first tick)
  and at one more (the table's first tick passes and the first fact's reservation refuses);
- the closure table alone, on the graph's binding starts and read facts, at every budget below
  `tableBudgets`: refused at its first tick, then within the first fact's reservation.

At every budget the two must give the same verdict: the same failure (rule and site), or the same
rows and remaining ticks, and each run must refuse. Building the graph's cache by its definition
(`bindingCache`) is timed (best of `rounds` runs), and so are:

- the zero-tick check, and every table refusal where the first fact's reservation spends at least
  ten times `tableBudgets` units (so each timed refusal stops within its first tenth), each of
  which must take under half of that build: an implementation that builds the cache before its
  first reservation spends at least that build in the refusal;
- the whole check at the closure table's boundary: refused at the table's first tick, and refused
  one tick later at the first reservation. The second may take at most half the build longer than
  the first: an implementation that builds the cache once the check reaches its table, before the
  first reservation, spends the whole build between the two. This comparison is made only where
  the check's run up to its table takes at most `boundaryRatio` times the build, since otherwise
  the variation of that run exceeds the build (on `lcb_value_limit.con` the run takes about 75
  times the build); at least one graph must be compared.
-/

open Concrete Concrete.Interfaces Concrete.Driver Concrete.Memory.SSARenamingCheck
open ConcreteSpec.StageInterface ConcreteSpec.Core Concrete.Memory.ReferenceSSA

private def rounds := 25

/-- The closure table is compared with the reference at every budget below this: refused at its
first tick, then within the first fact's reservation. -/
private def tableBudgets := 64

/-- The whole check is timed at its closure table's boundary only where its run up to the table
takes at most this many times building the binding cache. -/
private def boundaryRatio := 4

/-- `value`, through a call the compiler cannot see through: a timed run that passes its inputs
through `fresh round` cannot be evaluated once, outside the timed region. -/
@[noinline] private def fresh {α : Type} (_round : Nat) (value : α) : α := value

/-- The best of `rounds` wall-clock times of `run`, in nanoseconds, and its last result. Each run
gets its round, so a run whose inputs depend on it is evaluated inside its timed region. -/
private def best {α β : Type} (run : Nat → α) (observe : α → β) [Inhabited β] : IO (Nat × β) := do
  let mut fastest := 0
  let mut observed := default
  for round in [0:rounds] do
    let start ← IO.monoNanosNow
    observed := observe (run round)
    let stop ← IO.monoNanosNow
    if round == 0 || stop - start < fastest then fastest := stop - start
  return (fastest, observed)

/-- A verdict: the refused rule and site, or the rows and remaining ticks. -/
private abbrev Verdict := Sum (RuleId × Occurrence) (Nat × Nat)

private instance : Inhabited Verdict := ⟨.inr (0, 0)⟩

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

/-- The units `checkIncomingWith` spends before it calls its closure table: a probe table that
refuses with the remaining budget in its rule revision. -/
private def tableCost (site : Occurrence) (graph : EarlyMemGraph slice0) (budget : Nat) : Option Nat :=
  match checkIncomingWith site graph (fun _ _ remaining => .error ⟨⟨`probe, remaining⟩, site⟩) budget with
  | .error ⟨⟨`probe, remaining⟩, _⟩ => some (budget - remaining)
  | _ => none
/-- Run every comparison on one graph. Returns whether the whole check was timed at its closure
table's boundary. -/
private def checkGraph (file : String) (fn : FnId) (graph : EarlyMemGraph slice0) : IO Bool := do
  let isCopy := (sliceLanguage slice0).operands.isCopy
  let site : Occurrence := ⟨fn, ⟨0⟩, .boundary 0⟩
  let name := fn.name.text
  let some reach := tableCost site graph productionSSAWork
    | throw (IO.userError s!"{name}: the check refused before reaching its closure table")
  let .ok (analysis, _) := checkIncomingWith site graph (meteredTable site graph) productionSSAWork
    | throw (IO.userError s!"{name}: the check refused the fixture")
  let facts := analysis.rows.map Prod.fst
  let roots := graph.bindingStarts
  let (cacheNs, rows) ← best (fun round => let cache := bindingCache (fresh round graph) isCopy
      cache.rows.length + cache.tally.fixed) id
  IO.println s!"{file} {name}: {graph.blocks.size} blocks, {roots.length} binding starts, \
    {facts.length} read facts; building the binding cache ({rows} rows and units) {cacheNs} ns; \
    the closure table is reached after {reach} ticks"
  let agree := fun (what : String) (reference compiled : Verdict) => do
    unless reference == compiled do
      throw (IO.userError s!"{name}: {what}: the compiled check gave {describe compiled}, \
        the reference {describe reference}")
    unless compiled matches .inl _ do
      throw (IO.userError s!"{name}: {what}: no refusal: {describe compiled}")
  let fast := fun (what : String) (ns : Nat) => do
    unless ns * 2 < cacheNs do
      throw (IO.userError s!"{name}: {what} took {ns} ns, not under half of building the \
        binding cache ({cacheNs} ns)")
  for budget in [0, reach - 1, reach, reach + 1] do
    agree s!"check, {budget} ticks"
      (verdict (checkIncomingWith site graph (meteredTable site graph) budget))
      (verdict (checkIncoming site graph budget))
  let (zeroNs, _) ← best (fun round => checkIncoming (fresh round site) graph 0) verdict
  fast "check, 0 ticks" zeroNs
  IO.println s!"  check: the reference's verdicts at 0, {reach - 1}, {reach} and {reach + 1} ticks; \
    0 ticks: {zeroNs} ns"
  let (tableNs, _) ← best (fun round => checkIncoming (fresh round site) graph reach) verdict
  let boundary := tableNs ≤ boundaryRatio * cacheNs
  if boundary then
    let (reserveNs, _) ← best (fun round => checkIncoming (fresh round site) graph (reach + 1)) verdict
    unless reserveNs < tableNs + cacheNs / 2 do
      throw (IO.userError s!"{name}: the check refused at its first reservation ({reach + 1} ticks) in \
        {reserveNs} ns, at its closure table ({reach} ticks) in {tableNs} ns: more than half of \
        building the binding cache ({cacheNs} ns) apart")
    IO.println s!"  check at the closure table: refused at its first tick ({reach} ticks) in {tableNs} ns, \
      at the first reservation ({reach + 1} ticks) in {reserveNs} ns"
  else
    IO.println s!"  check at the closure table: not timed; the run up to it takes {tableNs} ns, more than \
      {boundaryRatio} times the build"
  -- The units of the first fact's reservation, from the reference.
  let firstUnits := match facts.head? with
    | some (root, ty) =>
      match bindingRequirementsMetered site graph isCopy roots root ty productionSSAWork with
      | .ok (_, rest) => productionSSAWork - rest
      | .error _ => 0
    | none => 0
  let timed := 10 * tableBudgets ≤ firstUnits
  let mut slowest := 0
  for budget in List.range tableBudgets do
    agree s!"closure table, {budget} ticks"
      (tableVerdict (meteredTable site graph roots facts budget))
      (tableVerdict (cachedTable site graph roots facts budget))
    if timed then
      let (tableNs, _) ← best (fun round => cachedTable (fresh round site) graph roots facts budget) tableVerdict
      fast s!"closure table, {budget} ticks" tableNs
      slowest := max slowest tableNs
  IO.println (s!"  closure table: the reference's verdicts at 0 to {tableBudgets - 1} ticks; the first \
    reservation spends {firstUnits} units; " ++
    if timed then s!"slowest refusal {slowest} ns" else s!"not timed (under {10 * tableBudgets} units)")
  return boundary

def main (args : List String) : IO Unit := do
  let files := if args.isEmpty then ["tests/slice0/lcb_value_limit.con", "tests/slice0/bindings.con"]
    else args
  let mut boundaries := 0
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
      if ← checkGraph file fn graph then boundaries := boundaries + 1
  unless boundaries > 0 do
    throw (IO.userError "no graph's check was timed at its closure table's boundary")
  IO.println s!"ok   {files.length} fixture(s): the SSA incoming check and its closure table refuse at \
    zero ticks, at the table and at the first reservation without building the binding cache; \
    {boundaries} graph(s) timed at the table's boundary"
