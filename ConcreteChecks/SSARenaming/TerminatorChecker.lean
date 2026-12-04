import ConcreteChecks.SSARenaming.Registered
import Concrete.Memory.SSARenamingCheck.Segment
import Concrete.Memory.SSARenamingCheck.Program
import ConcreteChecks.StageInterfaces.Memory.EntryReentryTerminating

namespace ConcreteChecks.SSARenaming.TerminatorChecker

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Memory.SSARenaming (ResidualAddContinuation)
open Concrete.Memory.SSARenamingCheck Concrete.Memory.SSARenamingCheck.Terminal
open StageInterfaceControls.EntryReentry (low origin u8 helper src)

set_option maxRecDepth 10000
set_option maxHeartbeats 12000000

private abbrev WitnessEdit := FnId → CheckWitness slice0 → CheckWitness slice0

/-- Run the registered producer, then check entry, segments and their actual exits.
Perturbations operate on the producer's output or allocation witness. -/
private def checkBuilt (memory : Mem) (mutate : Output → Output := id)
    (editWitness : WitnessEdit := fun _ => id) : Option (Except CheckFailure Unit) :=
  match edge.run memory with
  | .error _ => none
  | .ok produced => some <| (do
    let output := mutate produced
    let supported ← checkSegmentSupport memory ⟨memory.entry, ⟨0⟩, .boundary 0⟩
    for (fn, _, source) in memory.functions do
      let witness := editWitness fn (buildWitness source)
      let _ ← checkEntry memory output fn witness
      let some (_, graph) := AList.lookup output.functions fn
        | reject ⟨``SSA.functions, 1⟩ ⟨fn, source.entry, .boundary 0⟩
      let _ ← source.blocks.toList.foldlM (fun traps block => do
        let segment ← checkSegmentWithSupport memory output fn block.id witness supported traps
        let _ ← checkTerminator memory fn block.id graph witness segment.exit block.ending
        pure segment.traps) []
    pure () : CheckM Unit).run' 50000

example : checkBuilt destructureInput = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt edgeInput = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt src = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt residualInput = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt StageInterfaceControls.EntryReentry.Terminating.input =
    some (.ok ()) := by with_unfolding_all rfl

private abbrev params (a b : Nat) : List (Sigma (MemoryPlace EarlyTy)) :=
  [⟨u8, virtualByte a⟩, ⟨u8, virtualByte b⟩]

/-- Both parameters and both incoming bindings have identical types, so a
substitution of one register for the other passes the type checks. -/
private def virtualEdge : Mem :=
  let args : List (Sigma (MemoryRead EarlyTy low.literal)) :=
    [⟨u8, .copy (virtualByte 0)⟩, ⟨u8, .copy (virtualByte 1)⟩]
  let head : EarlyMemBlock slice0 := ⟨⟨0⟩, params 0 1, [], .jump ⟨⟨1⟩, args⟩, []⟩
  let next : EarlyMemBlock slice0 := ⟨⟨1⟩, params 2 3, [], .ret none, []⟩
  let main : EarlyMemBlock slice0 := ⟨⟨0⟩, [], [], ret42, []⟩
  { src with
    signatures := [(mainFn, ⟨[], some u8⟩), (helper, ⟨[u8, u8], none⟩)]
    functions := [(mainFn, [], ⟨⟨0⟩, #[main]⟩),
      (helper, [0, 1, 2, 3].map (fun i => (⟨i⟩, u8)), ⟨⟨0⟩, #[head, next]⟩)]
    storage := [(mainFn, []), (helper, [0, 1, 2, 3].map (fun i => (⟨i⟩, .virtual)))]
    layouts := [(mainFn, []), (helper, [])]
    mutableLocals := [] }

private def editBlock (fn : FnId) (select : EarlySSAGraph slice0 → EarlySSABlock slice0 → Bool)
    (edit : EarlySSABlock slice0 → EarlySSABlock slice0) (output : Output) : Output :=
  { output with functions := AList.update output.functions fn fun (locals, graph) =>
    (locals, { graph with blocks := graph.blocks.map fun b => if select graph b then edit b else b }) }

private def wrongReturn : Output → Output :=
  editBlock mainFn (fun _ block => block.id == ⟨0⟩) fun b => match b.ending with
    | .ret (some ⟨ty, _⟩) =>
      if h : u8 = ty then { b with ending := .ret (some ⟨ty, h ▸ (.literal ⟨[43]⟩ : SSARead EarlyTy low.literal u8)⟩) }
      else b
    | _ => b

private def wrongParameter : Output → Output :=
  editBlock helper (fun graph block => block.id == graph.entry) fun b => match b.ending with
    | .jump ⟨target, _ :: second :: rest⟩ => { b with ending := .jump ⟨target, second :: second :: rest⟩ }
    | _ => b

-- Preserve the first binding so the failure is the missing slot.
private def missingIncoming : Output → Output :=
  editBlock helper (fun _ block => block.id == ⟨0⟩) fun b => match b.ending with
    | .jump edge => { b with ending := .jump { edge with arguments := edge.arguments.dropLast } }
    | _ => b

private def wrongSuccessor : WitnessEdit := fun fn witness =>
  if fn = helper then
    { entries := AList.update witness.entries ⟨1⟩ fun (id, env) =>
      match env.bindings with
      | (root, _) :: (_, other) :: _ => (id, ⟨(root, other) :: env.bindings.drop 1⟩)
      | _ => (id, env) }
  else witness

/-- Redirect only the first residual guard's non-overflow edge to its
existing prologue. The guard still has distinct destinations, but the
prologue has no continuation parameter. -/
private def wrongContinuation : Output → Output :=
  fun output =>
    match AList.lookup output.functions mainFn with
    | none => output
    | some (_, graph) =>
      editBlock mainFn (fun _ b => b.id == ⟨0⟩) (fun b => match b.ending with
        | .branch test yes no => { b with ending := .branch test yes { no with target := graph.entry } }
        | _ => b) output

/-- Alias the two same-typed glue parameters and redirect both outgoing
arguments to the surviving register. The incoming argument list is unchanged. -/
private def aliasedGlue : Output → Output :=
  editBlock helper (fun graph block =>
    match graph.blocks.find? (·.id == ⟨0⟩) with
    | some { ending := .jump incoming, .. } => block.id == incoming.target
    | _ => false) fun b =>
      match b.params, b.ending with
      | first :: _ :: [], .jump ⟨target, arg :: _ :: []⟩ =>
        { b with params := [first, first], ending := .jump ⟨target, [arg, arg]⟩ }
      | _, _ => b

private def editSuccessorHead (edit : List (Sigma (SSAValue EarlyTy)) →
    List (Sigma (SSAValue EarlyTy))) : Output → Output :=
  editBlock helper (fun _ block => block.id == ⟨1⟩) fun b => { b with params := edit b.params }

/-- Alias the retained head's parameters and mirror that alias in the
allocation witness. Both transfers retain their original argument lists. -/
private def aliasedHead : Output → Output :=
  editSuccessorHead fun
    | [first, _] => [first, first]
    | params => params

private def aliasedHeadWitness : WitnessEdit := fun fn witness =>
  if fn = helper then
    { entries := AList.update witness.entries ⟨1⟩ fun (id, env) =>
      match env.bindings with
      | [first, (root, _)] => (id, ⟨[first, (root, first.2)]⟩)
      | _ => (id, env) }
  else witness

private def wrongHeadType : Output → Output :=
  editSuccessorHead fun
    | first :: rest => ⟨.scalar .bool, ⟨first.2.id⟩⟩ :: rest
    | [] => []

example : checkBuilt virtualEdge = some (.ok ()) := by with_unfolding_all rfl

private def physicalReturn : Mem :=
  { edgeInput with functions := AList.update edgeInput.functions mainFn fun (locals, graph) =>
      (locals, { graph with blocks := graph.blocks.map fun b =>
        if b.id = ⟨1⟩ then { b with ending := .ret (some ⟨u8, .copy (bytePlace 0)⟩) } else b }) }

private def discardedCall : Mem :=
  let main : MemoryBlock low := ⟨⟨0⟩, [], [⟨origin, .call helper none [] []⟩], ret42, []⟩
  let callee : MemoryBlock low := ⟨⟨0⟩, [], [], ret42, []⟩
  { virtualEdge with
    signatures := [(mainFn, ⟨[], some u8⟩), (helper, ⟨[], some u8⟩)]
    functions := [(mainFn, [], ⟨⟨0⟩, #[main]⟩), (helper, [], ⟨⟨0⟩, #[callee]⟩)]
    storage := [(mainFn, []), (helper, [])] }

private def carriedIncoming : Mem :=
  { virtualEdge with
    signatures := [(mainFn, ⟨[], some u8⟩), (helper, ⟨[u8, u8], some u8⟩)]
    functions := AList.update virtualEdge.functions helper fun (locals, graph) =>
      (locals, { graph with blocks := graph.blocks.map fun b =>
        if b.id = ⟨1⟩ then { b with ending := .ret (some ⟨u8, .copy (virtualByte 0)⟩) } else b }) }

example : checkBuilt physicalReturn = some (.ok ()) := by with_unfolding_all rfl
example : edge.run discardedCall =
    .error (.validationFailed ⟨``SSA.WF, 1⟩ .program) := by with_unfolding_all rfl
example : checkBuilt carriedIncoming = some (.ok ()) := by with_unfolding_all rfl

example : checkBuilt virtualEdge wrongReturn =
    some (.error ⟨⟨``TermRenames, 2⟩, ⟨mainFn, ⟨0⟩, .instruction 0⟩⟩) := by with_unfolding_all rfl

example :
    (match edge.run virtualEdge with
    | .error _ => none
    | .ok output =>
      some ((checkRenaming virtualEdge (wrongReturn output) (producerWitness virtualEdge)).map (fun _ => ()))) =
      some (.error ⟨⟨``TermRenames, 2⟩, ⟨mainFn, ⟨0⟩, .instruction 0⟩⟩) := by
  with_unfolding_all rfl

example : checkBuilt virtualEdge wrongParameter =
    some (.error ⟨⟨``SlotsRead, 1⟩, ⟨helper, ⟨3⟩, .boundary 0⟩⟩) := by with_unfolding_all rfl

example : checkBuilt virtualEdge missingIncoming =
    some (.error ⟨⟨``SlotsRead, 3⟩, ⟨helper, ⟨0⟩, .instruction 0⟩⟩) := by with_unfolding_all rfl

example : checkBuilt virtualEdge id wrongSuccessor =
    some (.error ⟨⟨``CheckEnv.rho_eq_of_comparison, 1⟩, ⟨helper, ⟨0⟩, .instruction 0⟩⟩) := by
  with_unfolding_all rfl

example : checkBuilt residualInput wrongContinuation =
    some (.error ⟨⟨``ResidualAddContinuation, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 1⟩⟩) := by
  with_unfolding_all rfl

example : checkBuilt virtualEdge aliasedGlue =
    some (.error ⟨⟨``EdgeRenames, 2⟩, ⟨helper, ⟨0⟩, .instruction 0⟩⟩) := by with_unfolding_all rfl

example : checkBuilt virtualEdge aliasedHead aliasedHeadWitness =
    some (.error ⟨⟨``EdgeRenames, 3⟩, ⟨helper, ⟨0⟩, .instruction 0⟩⟩) := by with_unfolding_all rfl

example : checkBuilt virtualEdge wrongHeadType =
    some (.error ⟨⟨``SlotsRead, 4⟩, ⟨helper, ⟨0⟩, .instruction 0⟩⟩) := by with_unfolding_all rfl

example : checkBuilt virtualEdge (editSuccessorHead List.dropLast) =
    some (.error ⟨⟨``SlotsRead, 5⟩, ⟨helper, ⟨0⟩, .instruction 0⟩⟩) := by with_unfolding_all rfl

end ConcreteChecks.SSARenaming.TerminatorChecker
