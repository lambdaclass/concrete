import ConcreteChecks.SSARenaming.Registered
import Concrete.Memory.SSARenamingCheck.Program

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Memory.SSARenaming Concrete.Memory.SSARenamingCheck
open StageInterfaceControls.EntryReentry (profile low L origin u8 helper src)

set_option maxRecDepth 10000
set_option maxHeartbeats 6000000

example : checkProduced destructureInput = some (.ok ()) := by with_unfolding_all rfl
example : checkProduced residualInput = some (.ok ()) := by with_unfolding_all rfl
example : checkProduced edgeInput = some (.ok ()) := by with_unfolding_all rfl
example : checkProduced src = some (.ok ()) := by with_unfolding_all rfl

private def callFixture : Mem :=
  let call : MemoryInst low := .call helper (some ⟨u8, virtualByte 0⟩) [] []
  let main : EarlyMemBlock slice0 := ⟨⟨0⟩, [],
    [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, call⟩, ⟨origin, call⟩], ret42, []⟩
  let called : EarlyMemBlock slice0 := ⟨⟨0⟩, [], [], ret42, []⟩
  { residualInput with
    signatures := [(mainFn, ⟨[], some u8⟩), (helper, ⟨[], some u8⟩)]
    functions := [(mainFn, [(⟨0⟩, u8)], ⟨⟨0⟩, #[main]⟩), (helper, [], ⟨⟨0⟩, #[called]⟩)]
    storage := [(mainFn, [(⟨0⟩, .virtual)]), (helper, [])]
    mutableLocals := [(mainFn, [⟨0⟩])] }

example : checkProduced callFixture = some (.ok ()) := by with_unfolding_all rfl

private def updateBlock (id : BlockId) (edit : SSABlock low → SSABlock low) (output : Output) : Output :=
  { output with functions := AList.update output.functions mainFn fun (locals, graph) =>
      (locals, { graph with blocks := graph.blocks.map fun b => if b.id = id then edit b else b }) }

private def updateInstruction (block : BlockId) (index : Nat) (edit : SSAInst low → SSAInst low) : Output → Output :=
  updateBlock block fun b =>
    { b with body := b.body.modify index fun
        | .located site inst => .located site (edit inst)
        | op => op }

private abbrev virtualFlag : MemoryPlace EarlyTy (.scalar .bool) := ⟨⟨⟨2⟩, []⟩, .virtual⟩

/-- Two distinct, already defined registers of the same type reach the add. -/
private def loadedFixture (residual : Bool) : Mem :=
  let left := bytePlace 0
  let right := bytePlace 1
  let op : MemoryInst low :=
    if residual then checkedAdd left (.copy left) (.copy right)
    else .addWithOverflow .u8 left virtualFlag (.copy left) (.copy right)
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, .bind left (literalByte 1)⟩,
     ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, .bind right (literalByte 2)⟩,
     ⟨origin, .beginLifetime ⟨2⟩⟩, ⟨origin, op⟩,
     ⟨origin, .endLifetime ⟨1⟩⟩, ⟨origin, .endLifetime ⟨0⟩⟩]
  { edgeInput with
    functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8), (⟨2⟩, .scalar .bool)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], body, ret42, []⟩]⟩)]
    storage := [(mainFn, [(⟨0⟩, .materialized), (⟨1⟩, .materialized), (⟨2⟩, .virtual)])] }

example : checkProduced (loadedFixture false) = some (.ok ()) := by with_unfolding_all rfl
example : checkProduced (loadedFixture true) = some (.ok ()) := by with_unfolding_all rfl
example : checkProduced (residualInputWith 1 2 true) = some (.ok ()) := by with_unfolding_all rfl

private def wrongRead : Output → Output :=
  updateInstruction ⟨0⟩ 6 fun
    | .addWithOverflow t dst flag (.value left) (.value _) =>
      .addWithOverflow t dst flag (.value left) (.value left)
    | inst => inst

example : checkProduced (loadedFixture false) wrongRead =
    some (.error ⟨⟨``InstRenames.addWithOverflow, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 5⟩⟩) := by
  with_unfolding_all rfl

private def wrongClass : Output → Output :=
  updateInstruction ⟨0⟩ 1 fun
    | .op (.place _) op args checks addresses => .op (.reg ⟨0⟩) op args checks addresses
    | inst => inst

example : checkProduced destructureInput wrongClass =
    some (.error ⟨⟨``DestRenames, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 1⟩⟩) := by with_unfolding_all rfl

private def reusedDefinition : Output → Output :=
  updateInstruction ⟨0⟩ 1 fun
    | .call callee (some ⟨ty, .reg reg⟩) args checks =>
      .call callee (some ⟨ty, .reg ⟨reg.id - 1⟩⟩) args checks
    | inst => inst

example : checkProduced callFixture reusedDefinition =
    some (.error ⟨⟨``Env.AvoidsDefs, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 2⟩⟩) := by with_unfolding_all rfl

private def wrongResultType : Output → Output :=
  updateInstruction ⟨0⟩ 0 fun
    | .call callee (some ⟨_, .reg reg⟩) args checks =>
      .call callee (some ⟨.scalar .bool, .reg ⟨reg.id⟩⟩) args checks
    | inst => inst

example : checkProduced callFixture wrongResultType =
    some (.error ⟨⟨``CallDestRenames, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 1⟩⟩) := by with_unfolding_all rfl

private def wrongCalleeResult (memory : Mem) : Mem :=
  { memory with signatures := AList.update memory.signatures helper fun signature =>
      { signature with result := some (.scalar .bool) } }

-- Build with the original signature, then change only the callee declaration.
example : checkProduced callFixture (mutateMemory := wrongCalleeResult) =
    some (.error ⟨⟨``CallResultChecked, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 1⟩⟩) := by
  with_unfolding_all rfl

/-- Both guards have the same lexical origin. Redirecting the second guard
to the first trap preserves that origin and must still fail. -/
private def reusedTrap : Output → Output :=
  updateBlock ⟨2⟩ fun b => match b.ending with
    | .branch test yes no => { b with ending := .branch test { yes with target := ⟨1⟩ } no }
    | _ => b

example : checkProduced residualInput reusedTrap =
    some (.error ⟨⟨``ResidualGuard, 1⟩, ⟨mainFn, ⟨1⟩, .trap⟩⟩) := by with_unfolding_all rfl

private def wrongTrapOrigin : Output → Output :=
  updateBlock ⟨3⟩ fun b => match b.ending with
    | .trap kind site => { b with ending := .trap kind { site with operation := ⟨99⟩ } }
    | _ => b

example : checkProduced residualInput wrongTrapOrigin =
    some (.error ⟨⟨``ResidualGuard, 1⟩, ⟨mainFn, ⟨3⟩, .trap⟩⟩) := by with_unfolding_all rfl


end ConcreteChecks.SSARenaming
