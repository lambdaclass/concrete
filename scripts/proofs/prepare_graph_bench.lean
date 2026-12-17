import Concrete.Driver.Registry

/-!
# Memory preparation at many functions

Usage, inside `nix develop`:

    lake lean scripts/proofs/prepare_graph_bench.lean -- \
      --run scripts/proofs/prepare_graph_bench.lean tests/slice0/answer.con 256 1024 4096

Compiles the source through the production pipeline, takes its first MIR function, lists every
operation's destination as an address operand (so every function has address-taken roots in
`MIR.operations`), and runs `Memory.prepareGraph` on MIR programs of k copies of that function,
for each k given. Two identity families: each copy renamed in the source module, and each copy
keeping its name in its own module (same name, different module paths), which stays in separate
buckets only if the address table hashes the whole `FnId`. Prints the best of five wall-clock
times. Slice 0 sources take no addresses, so without the marking the address table is empty.
Refuses (nonzero exit) a missing, malformed or zero count, and a program `prepareGraph` refuses.
-/

open Concrete Concrete.Interfaces Concrete.Driver ConcreteSpec.StageInterface ConcreteSpec.Core

/-- The operation with its destination also listed as an address operand. -/
private def markAddress {Ty : Type} {lang : LoweringLanguage Ty} (op : LocatedOp (MIRInst lang)) :
    LocatedOp (MIRInst lang) :=
  match op.instruction with
  | .op dst operation args checks addresses =>
    { op with instruction := .op dst operation args checks (⟨_, dst⟩ :: addresses) }
  | _ => op

/-- `value`, through a call the compiler cannot see through, so a timed run whose input depends
on its round is evaluated inside its timed region. -/
@[noinline] private def fresh {α : Type} (_round : Nat) (value : α) : α := value

def main (args : List String) : IO Unit := do
  let file := args.headD "tests/slice0/answer.con"
  let bytes ← IO.FS.readBinFile file
  let some path := (Stages.Input.parsePath file).toOption
    | throw (IO.userError s!"{file}: not a source path")
  let some input := (Stages.Input.ofPath path bytes).toOption
    | throw (IO.userError s!"{file}: the loader refused the source")
  let profile := productionProfile .llvm .x86_64Linux productionSSAWork productionImageStackBytes
  let .ok carriers := carriers (production profile) .checked input.stageSource
    | throw (IO.userError s!"{file}: the pipeline refused the source")
  let some (fn, locals, graph) := carriers.mir.functions.head?
    | throw (IO.userError s!"{file}: no MIR function")
  let counts ← (args.drop 1).mapM fun count => match count.toNat? with
    | some n => if n > 0 then pure n else throw (IO.userError s!"count {count}: not positive")
    | none => throw (IO.userError s!"count {count}: not a natural number")
  if counts.isEmpty then throw (IO.userError "usage: <source> <count>...")
  let marked := { graph with blocks := graph.blocks.map fun b => { b with body := b.body.map markAddress } }
  for sameName in [false, true] do
    for count in counts do
      let functions := (List.range count).map fun i =>
        let copy : FnId := if sameName then
            { fn with module := { fn.module with path := fn.module.path ++ [⟨s!"m{i}"⟩],
                                                 path_nonempty := by simp } }
          else { fn with name := ⟨s!"{fn.name.text}{i}"⟩ }
        (copy, locals, marked)
      let mir : MIR (sliceLoweringLanguage slice0) profile :=
        { carriers.mir with functions := functions, signatures := [] }
      let mut fastest := 0
      let mut rows := 0
      for round in [0:5] do
        let start ← IO.monoNanosNow
        rows ← match Memory.prepareGraph (language := sliceLanguage slice0) (fresh round mir) with
          | .ok prepared => pure (prepared.functions.length + prepared.layouts.length)
          | .error _ => throw (IO.userError s!"{file} x{count}: prepareGraph refused the program")
        let stop ← IO.monoNanosNow
        if round == 0 || stop - start < fastest then fastest := stop - start
      let family := if sameName then "same name, one module each" else "renamed"
      IO.println s!"{file} x{count} ({family}): prepareGraph best of 5 {fastest / 1000} us, \
        {rows} rows, {mir.operations.length} operations"
