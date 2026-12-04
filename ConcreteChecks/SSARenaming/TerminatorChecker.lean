import ConcreteChecks.SSARenaming.Registered
import Concrete.Memory.SSARenamingCheck.Terminator

namespace ConcreteChecks.SSARenaming.TerminatorChecker

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Memory.SSARenamingCheck Concrete.Memory.SSARenamingCheck.Terminal
open StageInterfaceControls.EntryReentry (profile low base u8 helper src)

set_option maxRecDepth 10000
set_option maxHeartbeats 6000000

abbrev WitnessEdit := FnId → CheckWitness slice0 → CheckWitness slice0
abbrev SegmentHandoff := Mem → Output → FnId → BlockId → CheckWitness slice0 → CheckM (SegmentExit slice0)

/-- The registered stage is run before any perturbation of its output or
of the witness built from its source graph. -/
def checkBuilt (memory : Mem) (handoff : Option SegmentHandoff)
    (mutate : Output → Output := id) (editWitness : WitnessEdit := fun _ => id) :
    Option (Except CheckFailure Unit) :=
  match edge.run memory with
  | .error _ => none
  | .ok output => some <| (do
    let output := mutate output
    for (fn, _, source) in memory.functions do
      let witness := editWitness fn (buildWitness source)
      let _ ← checkEntry memory output fn witness
      if let some segment := handoff then
        let some (_, graph) := AList.lookup output.functions fn
          | reject ⟨``SSA.functions, 1⟩ ⟨fn, source.entry, .boundary 0⟩
        for block in source.blocks do
          let exit ← segment memory output fn block.id witness
          let _ ← checkTerminator memory fn block.id graph witness exit block.ending
    pure () : CheckM Unit).run' 50000

example : checkBuilt destructureInput none = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt residualInput none = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt edgeInput none = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt src none = some (.ok ()) := by with_unfolding_all rfl

private abbrev params (a b : Nat) : List (Sigma (MemoryPlace EarlyTy)) :=
  [⟨u8, virtualByte a⟩, ⟨u8, virtualByte b⟩]

/-- Both parameters and both incoming bindings have identical types, so a
substitution of one register for the other passes the type checks. -/
def virtualEdge : Mem :=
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

/-- The empty segment is the base case of the handoff protocol. Obtain its
environment and retained block by looking them up in the witness and output. -/
private def emptyHandoff : SegmentHandoff := fun memory output fn source witness => do
  let site : Occurrence := ⟨fn, source, .boundary 0⟩
  let rule : RuleId := ⟨``SegmentRenames.done, 1⟩
  let some src := memory.graphAt fn | reject rule site
  let some block := src.blocks.find? (·.id == source) | reject rule site
  let _ ← require rule site (block.body = [])
  let some (mapped, env) := AList.lookup witness.entries source | reject rule site
  let some (_, graph) := AList.lookup output.functions fn | reject rule site
  let some head := graph.blocks.find? (·.id == mapped) | reject rule site
  let _ ← require rule site (head.boundaryOrigins = [])
  return ⟨env, head.params.map (·.2.id), head, 0, env⟩

def editBlock (fn : FnId) (select : EarlySSAGraph slice0 → EarlySSABlock slice0 → Bool)
    (edit : EarlySSABlock slice0 → EarlySSABlock slice0) (output : Output) : Output :=
  { output with functions := AList.update output.functions fn fun (locals, graph) =>
    (locals, { graph with blocks := graph.blocks.map fun b => if select graph b then edit b else b }) }

def wrongReturn : Output → Output :=
  editBlock mainFn (fun _ block => block.id == ⟨0⟩) fun b => match b.ending with
    | .ret (some ⟨ty, _⟩) =>
      if h : u8 = ty then { b with ending := .ret (some ⟨ty, h ▸ (.literal ⟨[43]⟩ : SSARead EarlyTy low.literal u8)⟩) }
      else b
    | _ => b

def wrongParameter : Output → Output :=
  editBlock helper (fun graph block => block.id == graph.entry) fun b => match b.ending with
    | .jump ⟨target, _ :: second :: rest⟩ => { b with ending := .jump ⟨target, second :: second :: rest⟩ }
    | _ => b

def missingIncoming : Output → Output :=
  editBlock helper (fun _ block => block.id == ⟨0⟩) fun b => match b.ending with
    | .jump edge => { b with ending := .jump { edge with arguments := edge.arguments.drop 1 } }
    | _ => b

def wrongSuccessor : WitnessEdit := fun fn witness =>
  if fn = helper then
    { entries := AList.update witness.entries ⟨1⟩ fun (id, env) =>
      match env.bindings with
      | (root, _) :: (_, other) :: _ => (id, ⟨(root, other) :: env.bindings.drop 1⟩)
      | _ => (id, env) }
  else witness

/-- Redirect only the first residual guard's non-overflow edge to its
existing prologue. The guard still has distinct destinations, but the
prologue has no continuation parameter. -/
def wrongContinuation : Output → Output :=
  fun output =>
    match AList.lookup output.functions mainFn with
    | none => output
    | some (_, graph) =>
      editBlock mainFn (fun _ b => b.id == ⟨0⟩) (fun b => match b.ending with
        | .branch test yes no => { b with ending := .branch test yes { no with target := graph.entry } }
        | _ => b) output

private def result (run : Option (Except CheckFailure Unit)) : Option RuleId :=
  match run with
  | some (.error why) => some why.rule
  | _ => none

example : checkBuilt virtualEdge (some emptyHandoff) = some (.ok ()) := by with_unfolding_all rfl

example : result (checkBuilt virtualEdge (some emptyHandoff) wrongReturn) =
    some ⟨``TermRenames, 2⟩ := by with_unfolding_all rfl

example : result (checkBuilt virtualEdge (some emptyHandoff) wrongParameter) =
    some ⟨``SlotsRead, 1⟩ := by with_unfolding_all rfl

example : result (checkBuilt virtualEdge (some emptyHandoff) missingIncoming) =
    some ⟨``SlotsRead, 1⟩ := by with_unfolding_all rfl

example : result (checkBuilt virtualEdge (some emptyHandoff) id wrongSuccessor) =
    some ⟨``CheckEnv.rho_eq_of_comparison, 1⟩ := by with_unfolding_all rfl

end ConcreteChecks.SSARenaming.TerminatorChecker
