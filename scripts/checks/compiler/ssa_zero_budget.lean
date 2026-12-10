import Concrete.Driver.Registry

/-!
# The SSA incoming-binding check stops before scanning the graph when no budget remains

`checkIncoming` is `@[csimp]`-replaced in compiled code by `checkIncomingFast`, which builds the
graph's `bindingCache` (every block's binding event rows and the reservation tally) only after the
first fact's metered reservation succeeds. This control runs the registered `lcb_value_limit.con`
fixture through the production pipeline and, for every Memory function graph, runs the compiled
check and the metered reference (`checkIncomingWith site graph (meteredTable site graph)`) with zero
remaining ticks. Both must refuse with the same failure, and the compiled refusal must take less
than a tenth of the time of building that graph's cache alone (best of `rounds` runs each): an
implementation that builds the cache before consulting the budget spends at least that time.
-/

open Concrete Concrete.Interfaces Concrete.Driver Concrete.Memory.SSARenamingCheck
open ConcreteSpec.StageInterface ConcreteSpec.Core Concrete.Memory.ReferenceSSA

private def rounds := 25

/-- The best of `rounds` wall-clock times of `run`, in nanoseconds, and its last result. -/
private def best {α : Type} (run : Unit → α) (size : α → Nat) : IO (Nat × Nat) := do
  let mut fastest := 0
  let mut observed := 0
  for round in [0:rounds] do
    let start ← IO.monoNanosNow
    observed := size (run ())
    let stop ← IO.monoNanosNow
    if round == 0 || stop - start < fastest then fastest := stop - start
  return (fastest, observed)

/-- A verdict as a number: rows and remaining ticks on success, the refused rule otherwise. -/
private def verdict {graph : EarlyMemGraph slice0}
    (result : Except CheckFailure (IncomingAnalysis graph × Nat)) : Nat :=
  match result with
  | .ok (analysis, rest) => (analysis.rows.length + 1) * 1000000000 + rest
  | .error failure => failure.rule.rev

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
    let (referenceNs, reference) ← best
      (fun _ => checkIncomingWith site graph (meteredTable site graph) 0) verdict
    let (compiledNs, compiled) ← best (fun _ => checkIncoming site graph 0) verdict
    let (cacheNs, rows) ← best (fun _ => bindingCache graph isCopy)
      (fun cache => cache.rows.length + cache.tally.fixed)
    IO.println s!"{file} {fn.name.text}: zero ticks, reference {referenceNs} ns, compiled \
      {compiledNs} ns; building the binding cache ({graph.blocks.size} blocks, {rows} rows and \
      units) {cacheNs} ns"
    unless reference == compiled && reference < 1000000000 do
      throw (IO.userError s!"{fn.name.text}: with zero ticks the compiled check gave {compiled}, \
        the reference {reference}")
    unless compiledNs * 10 < cacheNs do
      throw (IO.userError s!"{fn.name.text}: the compiled zero-tick refusal took {compiledNs} ns, \
        not under a tenth of building the binding cache ({cacheNs} ns)")
    graphs := graphs + 1
  unless graphs > 0 do
    throw (IO.userError s!"{file}: no Memory function graph")
  IO.println s!"ok   {graphs} graph(s): the zero-tick SSA incoming check refuses before scanning"
