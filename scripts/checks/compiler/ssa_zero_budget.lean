import Concrete.Driver.Registry

/-!
# The SSA incoming-binding check builds no binding cache before its first reservation

`checkIncoming` is `@[csimp]`-replaced in compiled code by `checkIncomingFast`, which is
`checkIncomingWith` with the closure table `cachedTable`. That table's first fact reserves with
`bindingRequirementsFirst`, which builds the graph's `BindingCache` (every block's binding event
rows and the reservation tally) while it charges. This control runs the registered
`lcb_value_limit.con` fixture through the production pipeline and, for every Memory function
graph, compares the compiled check with the metered reference
(`checkIncomingWith site graph (meteredTable site graph)`) and `cachedTable` with `meteredTable`:

- the whole check at zero ticks, at one tick less than it spends before its closure table
  (measured with a probe table), at exactly that many ticks (refused at the table's first tick)
  and at one more (refused at the first fact's first charge);
- the closure table alone, on the graph's binding starts and read facts, at every budget below
  `tableBudgets`: refused at its first tick, then within the first fact's reservation.

At every budget the two must give the same verdict: the same failure (rule and site), or the same
rows and remaining ticks, and each run must refuse. The zero-tick check and every table refusal
are timed (best of `rounds` runs), as is building the graph's cache by its definition
(`bindingCache`), and each must take under a tenth of that build: an implementation that builds
the cache before its first reservation spends at least that build in the refusal. The refusals
at the table through the whole check are not timed: the check spends far longer before its table
than the build takes.
-/

open Concrete Concrete.Interfaces Concrete.Driver Concrete.Memory.SSARenamingCheck
open ConcreteSpec.StageInterface ConcreteSpec.Core Concrete.Memory.ReferenceSSA

private def rounds := 25

/-- The closure table is timed at every budget below this: its first reservation charges the
binding starts, then one unit per block, then one per block again and one per instruction of the
last block before it builds that block's events. -/
private def tableBudgets := 64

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

def main (args : List String) : IO Unit := do
  let file := args.headD "tests/slice0/lcb_value_limit.con"
  let bytes ← IO.FS.readBinFile file
  let some path := (Stages.Input.parsePath file).toOption
    | throw (IO.userError s!"{file}: not a source path")
  let some input := (Stages.Input.ofPath path bytes).toOption
    | throw (IO.userError s!"{file}: the loader refused the source")
  let profile := productionProfile .llvm .x86_64Linux productionSSAWork
  let .ok carriers := carriers (production profile) .checked input.stageSource
    | throw (IO.userError s!"{file}: the pipeline refused the fixture")
  let isCopy := (sliceLanguage slice0).operands.isCopy
  let mut graphs := 0
  for (fn, _, graph) in carriers.memory.functions do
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
      unless ns * 10 < cacheNs do
        throw (IO.userError s!"{name}: {what} took {ns} ns, not under a tenth of building the \
          binding cache ({cacheNs} ns)")
    for budget in [0, reach - 1, reach, reach + 1] do
      agree s!"check, {budget} ticks"
        (verdict (checkIncomingWith site graph (meteredTable site graph) budget))
        (verdict (checkIncoming site graph budget))
    let (zeroNs, _) ← best (fun round => checkIncoming (fresh round site) graph 0) verdict
    fast "check, 0 ticks" zeroNs
    IO.println s!"  check: the reference's verdicts at 0, {reach - 1}, {reach} and {reach + 1} ticks; \
      0 ticks: {zeroNs} ns"
    let mut slowest := 0
    for budget in List.range tableBudgets do
      agree s!"closure table, {budget} ticks"
        (tableVerdict (meteredTable site graph roots facts budget))
        (tableVerdict (cachedTable site graph roots facts budget))
      let (tableNs, _) ← best (fun round => cachedTable (fresh round site) graph roots facts budget) tableVerdict
      fast s!"closure table, {budget} ticks" tableNs
      slowest := max slowest tableNs
    IO.println s!"  closure table: the reference's verdicts at 0 to {tableBudgets - 1} ticks; slowest \
      refusal {slowest} ns"
    graphs := graphs + 1
  unless graphs > 0 do
    throw (IO.userError s!"{file}: no Memory function graph")
  IO.println s!"ok   {graphs} graph(s): the SSA incoming check and its closure table refuse at zero \
    ticks and at the first reservation without building the binding cache"
