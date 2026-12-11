import ConcreteChecks.KernelRefl
import Concrete.Memory.SSARenamingSteps
import Concrete.Memory.ReferenceSSAValidation
import ConcreteChecks.StageInterfaces.Memory.EntryReentry
import Concrete.Memory.SSARenamingCheck.Program

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open StageInterfaceControls.EntryReentry (referencePasses profile low L base origin u8)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

abbrev edge := (registry referencePasses).buildSSA
abbrev Mem := EarlyMem slice0 profile
abbrev Output := Register.EarlySSA slice0 profile

abbrev mainFn := base.entry
def emptyId : DeclId := ⟨mainFn.module, ⟨"Empty"⟩⟩
abbrev emptyTy : EarlyTy := .nominal emptyId
abbrev emptyPlace : MemoryPlace EarlyTy emptyTy := ⟨⟨⟨0⟩, []⟩, .materialized⟩
abbrev ret42 : MemoryTerm low := .ret (some ⟨u8, .literal ⟨[42]⟩⟩)

def destructureInput : Mem :=
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩,
     ⟨origin, .op (opcode := .named ⟨"constructEmpty"⟩) (types := []) emptyPlace () .nil [] []⟩,
     ⟨origin, .destructure emptyPlace []⟩,
     ⟨origin, .endLifetime ⟨0⟩⟩]
  { project := base.project, entry := mainFn, signatures := base.signatures
    declarations := [(emptyId, ⟨emptyId.name, false, []⟩)]
    functions := [(mainFn, [(⟨0⟩, emptyTy)], ⟨⟨0⟩, #[⟨⟨0⟩, [], body, ret42, []⟩]⟩)]
    layouts := [(mainFn, [(⟨0⟩, .scalar 0 1)])]
    storage := [(mainFn, [(⟨0⟩, .materialized)])] }

abbrev virtualByte (id : Nat) : MemoryPlace EarlyTy u8 := ⟨⟨⟨id⟩, []⟩, .virtual⟩
abbrev literalByte (n : UInt8) : MemoryRead EarlyTy low.literal u8 := .literal ⟨[n]⟩

def checkedAdd (dst : MemoryPlace EarlyTy u8) (lhs rhs : MemoryRead EarlyTy low.literal u8) :
    MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8])
    dst () (.cons lhs (.cons rhs .nil)) [⟨0, .overflow, .residual⟩] []

def residualInputWith (x y : UInt8) (withInit : Bool := false) : Mem :=
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩] ++
    (if withInit then [⟨origin, .bind (virtualByte 0) (literalByte 7)⟩] else []) ++
    [⟨origin, checkedAdd (virtualByte 0) (literalByte x) (literalByte y)⟩,
     ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, checkedAdd (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩]
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], body, .ret (some ⟨u8, .copy (virtualByte 1)⟩), []⟩]⟩)]
    layouts := [(mainFn, [])], storage := [(mainFn, [(⟨0⟩, .virtual), (⟨1⟩, .virtual)])] }

abbrev residualInput : Mem := residualInputWith 1 2

abbrev bytePlace (id : Nat) : MemoryPlace EarlyTy u8 :=
  ⟨⟨⟨id⟩, []⟩, .materialized⟩

-- Root 0 is dead at the jump, while root 1 has already begun.
def edgeInput : Mem :=
  let args : List (Sigma (MemoryRead EarlyTy low.literal)) :=
    [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩]
  let head : MemoryBlock low := ⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨1⟩⟩],
    .jump ⟨⟨1⟩, args⟩, []⟩
  let tail : MemoryBlock low := ⟨⟨1⟩, [⟨u8, bytePlace 0⟩, ⟨u8, bytePlace 1⟩], [], ret42, []⟩
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8)], ⟨⟨0⟩, #[head, tail]⟩)]
    layouts := [(mainFn, [(⟨0⟩, .scalar 1 1), (⟨1⟩, .scalar 1 1)])]
    storage := [(mainFn, [(⟨0⟩, .materialized), (⟨1⟩, .materialized)])]
    mutableLocals := [(mainFn, [⟨0⟩, ⟨1⟩])] }

private abbrev jump (id : Nat) : Register.EarlySSATerm slice0 := .jump ⟨⟨id⟩, []⟩

private abbrev return42 : Register.EarlySSATerm slice0 := .ret (some ⟨u8, .literal ⟨[42]⟩⟩)

def destructureOutput : Output :=
  let body : List (SSAOp low) :=
    [.located origin (.beginLifetime ⟨0⟩),
     .located origin (.op (opcode := .named ⟨"constructEmpty"⟩) (types := [])
       (.place emptyPlace.logical) () .nil [] []),
     .located origin (.destructure (.materialized emptyPlace.logical) []),
     .located origin (.endLifetime ⟨0⟩)]
  Register.candidate destructureInput [(mainFn, [(⟨0⟩, emptyTy)], ⟨⟨1⟩,
    #[⟨⟨1⟩, [], [], jump 0, []⟩, ⟨⟨0⟩, [], body, return42, []⟩]⟩)]

private abbrev regRead (id : Nat) : Sigma (SSARead EarlyTy low.literal) := ⟨u8, .value ⟨id⟩⟩
private abbrev regParam (id : Nat) : Sigma (SSAValue EarlyTy) := ⟨u8, ⟨id⟩⟩

private def residualGraphWith (x y : UInt8) (withInit : Bool := false) : SSAGraph low := ⟨⟨5⟩, #[
  ⟨⟨5⟩, [], [], jump 0, []⟩,
  ⟨⟨0⟩, [], [.located origin (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩)
      (.literal ⟨[x]⟩) (.literal ⟨[y]⟩))],
    .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [regRead 0]⟩, (if withInit then [origin, origin] else [origin])⟩,
  ⟨⟨1⟩, [], [], .trap .overflow origin, []⟩,
  ⟨⟨2⟩, [regParam 2], [.located origin (.addWithOverflow .u8 (.reg ⟨3⟩) (.reg ⟨4⟩)
      (.value ⟨2⟩) (.literal ⟨[3]⟩))],
    .branch (.value ⟨4⟩) ⟨⟨3⟩, []⟩ ⟨⟨4⟩, [regRead 3, regRead 2]⟩, [origin]⟩,
  ⟨⟨3⟩, [], [], .trap .overflow origin, []⟩,
  ⟨⟨4⟩, [regParam 5, regParam 6], [], .ret (some (regRead 5)), []⟩]⟩

private abbrev residualGraph := residualGraphWith 1 2

def residualOutputWith (x y : UInt8) (withInit : Bool := false) : Output :=
  Register.candidate (residualInputWith x y withInit) [(mainFn, [], residualGraphWith x y withInit)]

abbrev residualOutput : Output := residualOutputWith 1 2

def edgeOutput : Output :=
  let transfer : SSAOp low := .synthetic (.jumpEdge mainFn ⟨0⟩ ⟨1⟩)
    (.transfer [⟨u8, (bytePlace 0).logical⟩, ⟨u8, (bytePlace 1).logical⟩]
      [⟨u8, .literal ⟨[7]⟩⟩, ⟨u8, .literal ⟨[9]⟩⟩])
  Register.candidate edgeInput [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8)], ⟨⟨3⟩, #[
    ⟨⟨3⟩, [], [], jump 0, []⟩,
    ⟨⟨0⟩, [], [.located origin (.beginLifetime ⟨1⟩)], jump 2, []⟩,
    ⟨⟨2⟩, [], [transfer], jump 1, []⟩,
    ⟨⟨1⟩, [], [], return42, []⟩]⟩)]

private theorem registered {m : Mem} {s : Output} (run : buildSSA m = .ok s) :
    s.WF (language := L) := buildSSA_wf run

/-- A carrier the registered producer builds is the registered edge's output, beside the work
the edge hands on, and satisfies the edge's output invariant. -/
theorem registeredRun {m : Mem} {s : Output} (built : buildSSA m = .ok s) :
    ∃ remaining, edge.run m = .ok (s, remaining) ∧ edge.outputInvariant (s, remaining) :=
  let ⟨remaining, run⟩ := buildSSA_withWork built
  ⟨remaining, run, buildSSA_wf built, buildSSAWithWork_within run⟩

theorem registeredCandidate {m : Mem} {functions} {expected : Output}
    (lowered : Register.lowerFunctions m.storage m.functions = .ok functions)
    (candidate : Register.candidate m functions = expected)
    (accepted : (buildSSA m).isOk = true) :
    buildSSA m = .ok expected :=
  candidate ▸ buildSSA_eq_candidate lowered accepted

def loweredFixtureOutput (m : Mem)
    (lowered : (Register.lowerFunctions m.storage m.functions).toOption.isSome = true) : Output :=
  Register.candidate m ((Register.lowerFunctions m.storage m.functions).toOption.get lowered)

theorem loweredFixtureOutput_built (m : Mem)
    (lowered : (Register.lowerFunctions m.storage m.functions).toOption.isSome = true)
    (accepted : (buildSSA m).isOk = true) :
    buildSSA m = .ok (loweredFixtureOutput m lowered) :=
  buildSSA_eq_candidate (except_eq_ok_get _ lowered) accepted

theorem destructureBuilt :
    buildSSA destructureInput = .ok destructureOutput ∧ destructureOutput.WF (language := L) := by
  have built := registeredCandidate (m := destructureInput) (expected := destructureOutput)
    (by with_unfolding_all rfl) (by kernel_rfl) (by decide +kernel)
  exact ⟨built, registered built⟩

theorem residualBuilt :
    buildSSA residualInput = .ok residualOutput ∧ residualOutput.WF (language := L) := by
  have built := registeredCandidate (m := residualInput) (expected := residualOutput)
    (by with_unfolding_all rfl) (by kernel_rfl) (by decide +kernel)
  exact ⟨built, registered built⟩

theorem edgeBuilt :
    buildSSA edgeInput = .ok edgeOutput ∧ edgeOutput.WF (language := L) := by
  have built := registeredCandidate (m := edgeInput) (expected := edgeOutput)
    (by with_unfolding_all rfl) (by kernel_rfl) (by decide +kernel)
  exact ⟨built, registered built⟩

private def checkedEdgeOutput : Output :=
  edgeOutput

private def boundaryOrigin : Origin :=
  { origin with operation := ⟨origin.operation.id + 1⟩ }

private def withBoundaryOrigins (origins : List Origin) : Mem :=
  let functions := AList.map (fun (locals, graph) =>
    let blocks := graph.blocks.map fun block =>
      if block.id = ⟨0⟩ then {block with boundaryOrigins := origins} else block
    (locals, {graph with blocks})) edgeInput.functions
  {edgeInput with functions}

private def boundaryInput : Mem := withBoundaryOrigins [boundaryOrigin]

private def boundaryLowered := Register.lowerFunctions boundaryInput.storage boundaryInput.functions

private theorem boundaryLoweredOk : boundaryLowered.toOption.isSome = true := by decide +kernel

private def checkedBoundaryOutput : Output :=
  Register.candidate boundaryInput (boundaryLowered.toOption.get boundaryLoweredOk)

theorem boundaryBuilt : buildSSA boundaryInput = .ok checkedBoundaryOutput :=
  buildSSA_eq_candidate (memory := boundaryInput)
    (except_eq_ok_get boundaryLowered boundaryLoweredOk) (by decide +kernel)

private def withoutOrigin (output : Output) : Output :=
  let functions := AList.map (fun (locals, graph) =>
    let blocks := graph.blocks.map fun block =>
      if block.id = ⟨0⟩ then {block with boundaryOrigins := block.boundaryOrigins.drop 1} else block
    (locals, {graph with blocks})) output.functions
  {output with functions}

private def indexedOriginsInput : Mem :=
  withBoundaryOrigins ((List.range 9).map fun index =>
    { boundaryOrigin with operation := ⟨boundaryOrigin.operation.id + index⟩ })

private def indexedOriginsSite : Occurrence := ⟨mainFn, ⟨0⟩, .boundary 0⟩

private def indexedOriginsVerdict (mutate : Output → Output) :
    Option (Except Concrete.Memory.SSARenamingCheck.CheckFailure Unit) :=
  match buildSSA indexedOriginsInput with
  | .error _ => none
  | .ok output =>
    let checked := Concrete.Memory.SSAStaticCheck.checkOriginsMetered indexedOriginsInput
      (mutate output) indexedOriginsSite
    some ((checked.run profile.maxSSAWork).map (fun _ => ()))

/-- Exercise the large origin index through the registered output, then
remove one origin and query the same preservation check. -/
theorem indexedOriginControls :
    indexedOriginsVerdict id = some (.ok ()) ∧
    indexedOriginsVerdict withoutOrigin =
      some (.error ⟨⟨``Concrete.Memory.SSAStaticCheck.checkOrigins, 1⟩, indexedOriginsSite⟩) :=
  ⟨by kernel_rfl, by kernel_rfl⟩

private def withRetypedLocal (output : Output) : Output :=
  let functions := AList.map (fun (locals, graph) =>
    let retyped := List.map (fun (root, ty) =>
      (root, if root = ⟨0⟩ then EarlyTy.scalar .bool else ty)) locals
    (retyped, graph)) output.functions
  {output with functions}

private def withReorderedMutableLocals (output : Output) : Output :=
  { output with mutableLocals := AList.map List.reverse output.mutableLocals }

open Concrete.Memory.SSAStaticCheck in
private def staticComponents (m : Mem) (s : Output) : List Bool :=
  [checkHeader m s, checkOrigins m s, checkDefined m s,
    m.functions.all (fun row => checkFrameCompat m s row.1),
    decide (s.mutableLocals = m.materializedMutableLocals), checkAdds m s]

open Concrete.Memory.SSAStaticCheck in
theorem registeredStaticControls :
    checkStatic edgeInput checkedEdgeOutput = true ∧
    checkStatic boundaryInput checkedBoundaryOutput = true ∧
    (let mutant := withoutOrigin checkedBoundaryOutput
     checkStatic boundaryInput mutant = false ∧
       staticComponents boundaryInput mutant = [true, false, true, true, true, true]) ∧
    (let mutant := {checkedEdgeOutput with entry := ⟨mainFn.module, ⟨"other"⟩⟩}
     checkStatic edgeInput mutant = false ∧
       staticComponents edgeInput mutant = [false, true, true, true, true, true]) ∧
    (let mutant := withRetypedLocal checkedEdgeOutput
     checkStatic edgeInput mutant = false ∧
       staticComponents edgeInput mutant = [true, true, true, false, true, true]) ∧
    (let mutant := withReorderedMutableLocals checkedEdgeOutput
     checkStatic edgeInput mutant = false ∧
       staticComponents edgeInput mutant = [true, true, true, true, false, true]) ∧
    edge.refusal edgeInput staticRefusal := by
  refine ⟨by decide +kernel, by decide +kernel, by decide +kernel, by decide +kernel,
    by decide +kernel, by decide +kernel, Or.inr (Or.inl ⟨_, _, rfl⟩)⟩

#guard_msgs (drop info) in #print axioms checkedEdgeOutput.eq_1
#guard_msgs (drop info) in #print axioms withoutOrigin.eq_1
#guard_msgs (drop info) in #print axioms withRetypedLocal.eq_1

private abbrev atInst (block idx : Nat) : Occurrence := ⟨mainFn, ⟨block⟩, .instruction idx⟩

/-- Both source adds share an origin, but the returned certificate reserves distinct guards. -/
theorem residualCertificate :
    (match buildSSA residualInput with
    | .ok output => Concrete.Memory.SSAStaticCheck.addPairs residualInput output
    | .error _ => none) =
      some [(atInst 0 1, atInst 0 0), (atInst 0 3, atInst 2 0)] := by decide +kernel

abbrev emptyRho : Rho EarlyTy low.literal := fun _ => none

abbrev continuationRho : Rho EarlyTy low.literal :=
  updateRho emptyRho ⟨0⟩ (some (regRead 2))


private abbrev firstNext : SSABlock low := residualGraph.blocks[3]
private abbrev firstEdge : CFGEdge (Sigma (SSARead EarlyTy low.literal)) := ⟨⟨2⟩, [regRead 0]⟩

theorem residualSupported : residualInput.SSAResidualChecksSupported = true := rfl

abbrev firstAddRho (withInit : Bool) : Rho EarlyTy low.literal :=
  if withInit then updateRho emptyRho ⟨0⟩ (some ⟨u8, .literal ⟨[7]⟩⟩) else emptyRho

private abbrev residualMemoryGraph : MemoryGraph low := (residualInput.functions[0]'(by decide)).2.2
private abbrev residualMemoryBlock : MemoryBlock low := residualMemoryGraph.blocks[0]

private def firstGuardLiteral (altered : Bool) : UInt8 := if altered then 4 else 1

/-- Recover the first guard from each fixture’s checked producer output. -/
private theorem firstCheckedAdd (altered : Bool)
    (built : buildSSA (residualInputWith (firstGuardLiteral altered) 2) =
      .ok (residualOutputWith (firstGuardLiteral altered) 2)) :
    InstRenames.ResidualAdd (residualInputWith (firstGuardLiteral altered) 2) (residualOutputWith (firstGuardLiteral altered) 2)
      mainFn ⟨0⟩ 1 emptyRho emptyRho
      ⟨origin, checkedAdd (virtualByte 0) (literalByte (firstGuardLiteral altered)) (literalByte 2)⟩ [] .u8 (virtualByte 0)
      ⟨0⟩ ⟨1⟩ (.literal ⟨[firstGuardLiteral altered]⟩) (.literal ⟨[2]⟩)
      (atInst 0 0) firstEdge firstNext ⟨2⟩ continuationRho := by
  let input := residualInputWith (firstGuardLiteral altered) 2
  let image := residualGraphWith (firstGuardLiteral altered) 2
  obtain ⟨checked⟩ := buildSSA_renaming
    (memory := input) (ssa := residualOutputWith (firstGuardLiteral altered) 2) built
  let graphForInput := (input.functions[0]'(by change 0 < 1; decide)).2.2
  let blockForInput := graphForInput.blocks[0]'(by change 0 < 1; decide)
  have renamed := checked.program.renamingOf mainFn graphForInput rfl blockForInput (.head _)
  rw [checked.witnessEq] at renamed
  obtain ⟨locals, graph, head, env, target, consumed, suffix, origins, found, boundary, segment, ending, evidence⟩ := renamed
  have sameGraph : (locals, graph) = ([], image) :=
    Option.some.inj (found.1.symm.trans (by with_unfolding_all rfl))
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj sameGraph
  let expectedBlock : SSABlock low := image.blocks[1]'(by change 1 < 6; decide)
  let witness := Concrete.Memory.SSARenamingCheck.producerWitness input mainFn
  have expectedHead : image.blocks.find? (fun b =>
      some b.id == witness.toRenamingWitness.blockMap blockForInput.id) =
      some expectedBlock := by
    cases altered <;> with_unfolding_all rfl
  have sameHead : head = expectedBlock :=
    Option.some.inj (found.2.symm.trans expectedHead)
  subst head
  have initial : witness.toRenamingWitness.entryRho blockForInput.id = emptyRho := by
    cases altered <;> with_unfolding_all rfl
  rw [initial] at segment
  generalize expectedBlock.body = body at segment
  cases segment with
  | ordinary first _ tail =>
    cases first with
    | beginMaterialized physical => cases physical
    | beginVirtual _ =>
      cases tail with
      | ordinary notResidual _ _ =>
        cases notResidual with
        | operation plain _ _ => exact (plain ⟨_, .head _, rfl, rfl⟩).elim
      | residual checkedAdd leadEq whole continuation =>
        rename_i loads afterReads t dst sum flag lhs rhs edge next param resume leading remaining
        obtain ⟨_, _, _, _, _, shape, left, right, loadsEq⟩ := checkedAdd.operands
        cases shape
        have mid := left.literalEnvironment
        cases mid
        have after := right.literalEnvironment
        cases after
        have lhsEq := left.literalOperand
        have rhsEq := right.literalOperand
        subst lhs
        subst rhs
        rw [left.literalLoads, right.literalLoads] at loadsEq
        subst loads
        obtain ⟨ls, g, block, i, lookup, _, stored, _, _, slot, _, fetched, nextAt, _, paired⟩ :=
          checkedAdd.guard.stored
        have sameRow : (ls, g) = ([], image) := Option.some.inj (lookup.symm.trans rfl)
        cases sameRow
        have sameBlock : block = expectedBlock :=
          Option.some.inj (stored.symm.trans rfl)
        subst block
        have zero : i = 0 := OccurrenceSlot.instruction.inj slot.symm
        subst i
        change some (RegOp.located origin (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩)
          (.literal ⟨[firstGuardLiteral altered]⟩) (.literal ⟨[2]⟩)) : SSAOp low) = _ at fetched
        cases fetched
        obtain ⟨_, _, yes, trap, branch, _, _, _, _, _, _, _, _, _, _, ix, argAt, paramAt⟩ := paired
        have branchShape : expectedBlock.ending =
            .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ firstEdge := rfl
        have branchEq := branchShape.symm.trans branch
        injection branchEq with _ _ sameEdge
        subst edge
        have sameNext : next = firstNext := Option.some.inj (nextAt.symm.trans rfl)
        subst next
        have indexZero : ix = 0 := by
          cases ix with
          | zero => rfl
          | succ n => cases argAt
        subst ix
        have sameParam : (⟨2⟩ : SSAValue EarlyTy u8) = param := by
          have equality : some (regParam 2) = some ⟨u8, param⟩ := paramAt
          exact eq_of_heq (Sigma.mk.inj (Option.some.inj equality)).2
        subst param
        have sameResume : resume = continuationRho := checkedAdd.continuation.2.2.1
        subst resume
        exact checkedAdd
  | residual impossible _ _ _ =>
    obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
    cases incompatible

theorem firstProducedRenaming :
    ∃ loads lhs rhs sum flag occurrence edge next param resume,
      InstRenames.ResidualAdd residualInput residualOutput mainFn ⟨0⟩ 1 emptyRho emptyRho
        ⟨origin, checkedAdd (virtualByte 0) (literalByte 1) (literalByte 2)⟩
        loads .u8 (virtualByte 0) sum flag lhs rhs occurrence edge next param resume ∧
      occurrence = atInst 0 loads.length := by
  exact ⟨[], _, _, _, _, _, _, _, _, _, firstCheckedAdd false residualBuilt.1, rfl⟩

theorem secondProducedRenaming :
    ∃ loads lhs rhs sum flag occurrence edge next param resume,
      InstRenames.ResidualAdd residualInput residualOutput mainFn ⟨0⟩ 3 continuationRho continuationRho
        ⟨origin, checkedAdd (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩
        loads .u8 (virtualByte 1) sum flag lhs rhs occurrence edge next param resume ∧
      occurrence = atInst 2 loads.length := by
  obtain ⟨checked⟩ := buildSSA_renaming residualBuilt.1
  have renamed := checked.program.renamingOf mainFn residualMemoryGraph rfl residualMemoryBlock (.head _)
  rw [checked.witnessEq] at renamed
  obtain ⟨locals, graph, head, env, target, consumed, suffix, origins, found, boundary, segment, ending, evidence⟩ := renamed
  have sameGraph : (locals, graph) = ([], residualGraph) :=
    Option.some.inj (found.1.symm.trans (by with_unfolding_all rfl))
  cases sameGraph
  have sameHead : head = residualGraph.blocks[1] := Option.some.inj
    (found.2.symm.trans (by with_unfolding_all rfl))
  subst head
  have initial : (Concrete.Memory.SSARenamingCheck.producerWitness residualInput mainFn).toRenamingWitness.entryRho
      residualMemoryBlock.id = emptyRho := by with_unfolding_all rfl
  rw [initial] at segment
  generalize residualGraph.blocks[1].body = body at segment
  cases segment with
  | ordinary first _ tail =>
    cases first with
    | beginMaterialized physical => cases physical
    | beginVirtual _ =>
      cases tail with
      | ordinary notResidual _ _ =>
        cases notResidual with
        | operation plain _ _ => exact (plain ⟨_, .head _, rfl, rfl⟩).elim
      | residual checkedAdd leadEq whole continuation =>
        rename_i loads afterReads t dst sum flag lhs rhs edge next param resume leading remaining
        obtain ⟨_, _, _, _, _, shape, left, right, loadsEq⟩ := checkedAdd.operands
        cases shape
        have mid := left.literalEnvironment
        cases mid
        have after := right.literalEnvironment
        cases after
        have sameLoads : loads = [] := by
          rw [left.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩),
            right.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)] at loadsEq
          exact loadsEq
        subst loads
        obtain ⟨ls, g, block, _, lookup, _, stored, _, _, _, _, _, nextAt, _, paired⟩ := checkedAdd.guard.stored
        have sameRow : (ls, g) = ([], residualGraph) := Option.some.inj (lookup.symm.trans rfl)
        cases sameRow
        have sameBlock : block = residualGraph.blocks[1] := Option.some.inj (stored.symm.trans rfl)
        subst block
        obtain ⟨_, _, yes, trap, branch, _, _, _, _, _, _, _, _, _, _, ix, argAt, paramAt⟩ := paired
        have branchShape : residualGraph.blocks[1].ending =
            .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ firstEdge := rfl
        have branchEq := branchShape.symm.trans branch
        injection branchEq with _ _ sameEdge
        subst edge
        have sameNext : next = firstNext := Option.some.inj (nextAt.symm.trans rfl)
        subst next
        have indexZero : ix = 0 := by
          cases ix with
          | zero => rfl
          | succ n => cases argAt
        subst ix
        have sameParam : (⟨2⟩ : SSAValue EarlyTy u8) = param := by
          have equality : some (regParam 2) = some ⟨u8, param⟩ := paramAt
          exact eq_of_heq (Sigma.mk.inj (Option.some.inj equality)).2
        subst param
        have sameResume : resume = continuationRho := checkedAdd.continuation.2.2.1
        subst resume
        change leading = [] at leadEq
        subst leading
        generalize firstNext.boundaryOrigins = nextOrigins at continuation
        cases continuation with
        | ordinary secondOpen _ tail =>
          cases secondOpen with
          | beginMaterialized physical => cases physical
          | beginVirtual _ =>
            cases tail with
            | ordinary notResidual _ _ =>
              cases notResidual with
              | operation plain _ _ => exact (plain ⟨_, .head _, rfl, rfl⟩).elim
            | residual secondAdd _ _ _ =>
              obtain ⟨_, _, _, _, _, shape, left, right, _⟩ := secondAdd.operands
              cases shape
              have mid := left.virtualCopyEnvironment
              cases mid
              have after := right.literalEnvironment
              cases after
              exact ⟨_, _, _, _, _, _, _, _, _, _, secondAdd, congrArg (atInst 2) (Nat.zero_add _)⟩
        | residual impossible _ _ _ =>
          obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
          cases incompatible
  | residual impossible _ _ _ =>
    obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
    cases incompatible

theorem initializedResidualBuilt :
    buildSSA (residualInputWith 255 2 true) = .ok (residualOutputWith 255 2 true) := by
  exact registeredCandidate (m := residualInputWith 255 2 true) (expected := residualOutputWith 255 2 true)
    (by with_unfolding_all rfl) (by kernel_rfl) (by decide +kernel)

set_option maxHeartbeats 1200000 in
theorem initializedTrapRenaming :
    ∃ edge next param resume, InstRenames.ResidualAdd (residualInputWith 255 2 true) (residualOutputWith 255 2 true)
      mainFn ⟨0⟩ 2 (firstAddRho true) (firstAddRho true)
      ⟨origin, checkedAdd (virtualByte 0) (literalByte 255) (literalByte 2)⟩ [] .u8 (virtualByte 0)
      ⟨0⟩ ⟨1⟩ (.literal ⟨[255]⟩) (.literal ⟨[2]⟩) (atInst 0 0) edge next param resume := by
  let memory := residualInputWith 255 2 true
  let sourceGraph := (memory.functions[0]'(by decide)).2.2
  let source := sourceGraph.blocks[0]'(by decide)
  let targetGraph := residualGraphWith 255 2 true
  let guard := targetGraph.blocks[1]'(by decide)
  obtain ⟨checked⟩ := buildSSA_renaming initializedResidualBuilt
  have renamed := checked.program.renamingOf mainFn sourceGraph rfl source (.head _)
  rw [checked.witnessEq] at renamed
  obtain ⟨locals, graph, head, _, _, _, _, _, found, _, segment, _, _⟩ := renamed
  have sameRow : (locals, graph) = ([], targetGraph) := Option.some.inj (found.1.symm.trans rfl)
  obtain ⟨localsEq, graphEq⟩ := Prod.mk.inj sameRow
  subst locals graph
  have sameHead : head = guard := Option.some.inj (found.2.symm.trans (by with_unfolding_all rfl))
  subst head
  have initial : (Concrete.Memory.SSARenamingCheck.producerWitness (residualInputWith 255 2 true) mainFn).toRenamingWitness.entryRho
      ⟨0⟩ = emptyRho := by with_unfolding_all rfl
  have initialAt : (Concrete.Memory.SSARenamingCheck.producerWitness (residualInputWith 255 2 true) mainFn).toRenamingWitness.entryRho
      source.id = emptyRho := initial
  rw [initialAt] at segment
  generalize guard.body = body at segment
  cases segment with
  | residual impossible _ _ _ =>
    obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
    cases incompatible
  | ordinary begin _ tail =>
    cases begin with
    | beginMaterialized wrong => cases wrong
    | beginVirtual _ =>
      cases tail with
      | residual impossible _ _ _ =>
        obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
        cases incompatible
      | ordinary bind _ tail =>
        cases bind with
        | bind read dest =>
          cases read.literalEnvironment
          cases read.literalOperand
          cases read.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)
          obtain ⟨rfl, rfl, rfl⟩ := dest.virtualParts
          cases tail with
          | ordinary notResidual _ _ =>
            cases notResidual with
            | operation plain _ _ => exact (plain ⟨_, .head _, rfl, rfl⟩).elim
          | residual add _ _ _ =>
            obtain ⟨_, _, _, _, _, shape, left, right, loadsEq⟩ := add.operands
            cases shape
            cases left.literalEnvironment
            cases right.literalEnvironment
            cases left.literalOperand
            cases right.literalOperand
            rw [left.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩),
              right.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)] at loadsEq
            cases loadsEq
            obtain ⟨locals, graph, block, idx, lookup, _, stored, _, _, slot, _, fetched, nextAt, _, paired⟩ :=
              add.guard.stored
            have sameRow : (locals, graph) = ([], targetGraph) := Option.some.inj (lookup.symm.trans rfl)
            obtain ⟨localsEq, graphEq⟩ := Prod.mk.inj sameRow
            subst locals graph
            have sameBlock : block = guard := Option.some.inj (stored.symm.trans rfl)
            subst block
            have zero : 0 = idx := OccurrenceSlot.instruction.inj slot
            subst idx
            change (some (.located origin (.addWithOverflow .u8
                (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[255]⟩) (.literal ⟨[2]⟩))) : Option (SSAOp low)) =
                some (.located origin (.addWithOverflow .u8
                  (.reg _) (.reg _) (.literal ⟨[255]⟩) (.literal ⟨[2]⟩))) at fetched
            cases fetched
            exact ⟨_, _, _, _, add⟩

-- The cross-pair uses the first guard from another producer run. Both
-- continuations bind the same sum register and carry no other values. Static
-- accounting cannot establish that the guard operands are the renamed source operands.
private abbrev wrongOutput := residualOutputWith 4 2
private abbrev wrongNext : SSABlock low := (residualGraphWith 4 2).blocks[3]
private abbrev wrongSource : LocatedOp (MemoryInst low) :=
  ⟨origin, checkedAdd (virtualByte 0) (literalByte 1) (literalByte 2)⟩

theorem wrongGuardBuilt : buildSSA (residualInputWith 4 2) = .ok wrongOutput :=
  registeredCandidate (by with_unfolding_all rfl) (by kernel_rfl) (by decide +kernel)

open Concrete.Memory.SSARenamingCheck in
theorem wrongGuardCheckerRefusal :
    (checkRenaming residualInput wrongOutput (producerWitness residualInput)).map (fun _ => ()) =
      .error ⟨⟨``InstRenames.addWithOverflow, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 1⟩⟩ := by
  with_unfolding_all rfl

private theorem alteredGuardForControl :
    InstRenames.ResidualAdd (residualInputWith 4 2) (residualOutputWith 4 2)
      mainFn ⟨0⟩ 1 emptyRho emptyRho
      ⟨origin, checkedAdd (virtualByte 0) (literalByte 4) (literalByte 2)⟩ [] .u8 (virtualByte 0)
      ⟨0⟩ ⟨1⟩ (.literal ⟨[4]⟩) (.literal ⟨[2]⟩) (atInst 0 0) firstEdge firstNext ⟨2⟩ continuationRho := by
  exact firstCheckedAdd true wrongGuardBuilt

theorem wrongGuardStillHasPairShape :
    GuardedAddPair residualInput wrongOutput (atInst 0 1) (atInst 0 0) := by
  obtain ⟨_, _, _, _, _, _, _, _, _, _, firstRenames, _⟩ := firstProducedRenaming
  obtain ⟨_, _, _, _, _, source, _, _, _⟩ := firstRenames.operands
  exact ⟨rfl, origin, .u8, .inl ⟨_, firstRenames.sourceAt, source.isResidualPlainAdd,
    alteredGuardForControl.guard.guardAt⟩⟩

theorem wrongGuardDestination :
    ResidualDestination (language := L) (lang := low) origin (t := .u8) (virtualByte 0) wrongNext ⟨2⟩ continuationRho :=
  alteredGuardForControl.destination

theorem wrongGuardContinuation :
    ResidualAddContinuation residualInput mainFn emptyRho (t := .u8) (virtualByte 0)
      ⟨0⟩ ⟨2⟩ firstEdge wrongNext continuationRho :=
  alteredGuardForControl.continuation

/-- Compare the source reads and target guard independently. Freshness is
left out of this comparison. -/
def UnlinkedResidualAdd (lhs rhs : SSARead EarlyTy low.literal u8) : Prop :=
  residualInput.InstructionAt (atInst 0 1) wrongSource ∧
  ResidualAddOperands (slice := slice0) mainFn ⟨0⟩ 1 emptyRho emptyRho
    wrongSource.instruction [] .u8 (virtualByte 0) lhs rhs ∧
  residualInput.SSAResidualChecksSupported = true ∧
  (∃ fetchedLhs fetchedRhs, ResidualGuard (language := L) wrongOutput mainFn origin .u8
    ⟨0⟩ ⟨1⟩ fetchedLhs fetchedRhs (atInst 0 0) firstEdge wrongNext ⟨2⟩) ∧
  ResidualDestination (language := L) (lang := low) origin (t := .u8) (virtualByte 0) wrongNext ⟨2⟩ continuationRho ∧
  ResidualAddContinuation residualInput mainFn emptyRho (t := .u8) (virtualByte 0)
    ⟨0⟩ ⟨2⟩ firstEdge wrongNext continuationRho

theorem wrongGuardAdmittedWithoutLink :
    UnlinkedResidualAdd (.literal ⟨[1]⟩) (.literal ⟨[2]⟩) := by
  obtain ⟨_, _, _, _, _, _, _, _, _, _, firstRenames, _⟩ := firstProducedRenaming
  obtain ⟨l, r, _, _, _, shape, left, right, split⟩ := firstRenames.operands
  cases shape
  change ReadRenames _ _ (.literal _) _ _ _ at left
  change ReadRenames _ _ (.literal _) _ _ _ at right
  have leftValue := left.literalOperand
  have rightValue := right.literalOperand
  have noLoads := split
  rw [left.literalLoads, right.literalLoads] at noLoads
  have operands := firstRenames.operands
  rw [noLoads, leftValue, rightValue] at operands
  exact ⟨firstRenames.sourceAt, operands, firstRenames.checks,
    ⟨_, _, alteredGuardForControl.guard⟩, wrongGuardDestination, wrongGuardContinuation⟩

theorem wrongGuardRefused (lhs rhs : SSARead EarlyTy low.literal u8) :
    ¬ InstRenames.ResidualAdd residualInput wrongOutput mainFn ⟨0⟩ 1 emptyRho emptyRho
      wrongSource [] .u8 (virtualByte 0)
      ⟨0⟩ ⟨1⟩ lhs rhs (atInst 0 0) firstEdge wrongNext ⟨2⟩ continuationRho := by
  intro rename
  obtain ⟨l, r, _, _, _, source, left, right, _⟩ := rename.operands
  cases source with
  | mk _ =>
    change ReadRenames _ _ (.literal _) _ _ _ at left
    change ReadRenames _ _ (.literal _) _ _ _ at right
    cases left
    cases right
    obtain ⟨locals, graph, block, idx, found, _, lookup, _, _, slot, _, inst, _, _, _⟩ := rename.guard.stored
    have pair : ([], residualGraphWith 4 2) = (locals, graph) := Option.some.inj found
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj pair
    have selected : (residualGraphWith 4 2).blocks[1] = block := Option.some.inj lookup
    subst block
    have index : 0 = idx := OccurrenceSlot.instruction.inj slot
    subst idx
    cases inst

/-- Changing only the field identifier invalidates the destructure witness. -/
theorem wrongFieldRefused (before after : Rho EarlyTy low.literal)
    (field wrong : FieldId) (different : field ≠ wrong) :
    ¬ InstRenames (language := L) destructureInput mainFn ⟨0⟩ 2 before
      ⟨origin, .destructure emptyPlace [(field, ⟨u8, bytePlace 1⟩)]⟩
      [.located origin (.destructure (.materialized emptyPlace.logical)
        [(wrong, ⟨u8, .place (bytePlace 1).logical⟩)])] [] after := by
  intro renames
  cases renames with
  | destructure _ bindings =>
    exact different (congrArg (fun xs => (xs.map Prod.fst).head?) bindings.fields |> Option.some.inj)

abbrev Refinement (m : Mem) (s : Output) :=
  BehaviorRefinement (Interfaces.Memory.Execution (language := L)) (SSA.Execution (language := L))
    (Interfaces.Memory.Execution (language := L)).result (SSA.Execution (language := L)).result m s

theorem destructureAdmitted : edge.inputInvariant destructureInput := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

theorem residualAdmitted : edge.inputInvariant residualInput := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

theorem edgeAdmitted : edge.inputInvariant edgeInput := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

theorem destructureStructure : BuildsSSAWith destructureInput destructureOutput True :=
  (buildSSA_static destructureBuilt.1).buildsSSAWith trivial

theorem residualStructure : BuildsSSAWith residualInput residualOutput True :=
  (buildSSA_static residualBuilt.1).buildsSSAWith trivial

theorem edgeStructure : BuildsSSAWith edgeInput edgeOutput True :=
  (buildSSA_static edgeBuilt.1).buildsSSAWith trivial

private abbrev EdgeState := MemoryRegisters L profile
abbrev edgeView := edgeOutput.regView (language := L)

private def reserveByte (s : EdgeState) (root : PlaceId) (base : Nat) : EdgeState :=
  let ptr : ConcreteSpec.Core.Mem.Ptr := ⟨⟨0⟩, base, some ⟨s.bytes.next⟩⟩
  {s with live := root :: s.live, materialized := (root, ⟨ptr, 1, 1⟩) :: s.materialized
          bytes := ⟨(⟨s.bytes.next⟩, ConcreteSpec.Core.Mem.candidate ⟨0⟩ base 1 1) :: s.bytes.blocks,
            s.bytes.next + 1⟩}

def headState : EdgeState := {edgeView.entryState with block := ⟨0⟩}
private def liveByte : EdgeState := reserveByte headState ⟨1⟩ 1
private def transferState : EdgeState := {liveByte with block := ⟨2⟩}
private def bothLive : EdgeState := reserveByte transferState ⟨0⟩ 2
private def seven : EarlyValue := .scalar (.int .u8 7)
private def nine : EarlyValue := .scalar (.int .u8 9)
private def firstWrite : EdgeState := (edgeView.metaView.writeValue bothLive (bytePlace 0) seven).getD bothLive
private def secondWrite : EdgeState := (edgeView.metaView.writeValue firstWrite (bytePlace 1) nine).getD firstWrite

theorem edgeDeadThenLive :
    ConcreteSpec.Transition.Steps (edgeView.Step (language := L)) edgeView.entryState transferState ∧
    (⟨0⟩ : PlaceId) ∉ transferState.live ∧ (⟨1⟩ : PlaceId) ∈ transferState.live ∧
    edgeView.Step (language := L) transferState secondWrite.advance ∧
    secondWrite.initialized = [⟨1⟩, ⟨0⟩] := by
  have startsFirst : edgeView.metaView.Begins headState ⟨1⟩ liveByte := by
    with_unfolding_all exact
      ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩
  have startsSecond : edgeView.metaView.Begins transferState ⟨0⟩ bothLive := by
    with_unfolding_all exact
      ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 2, ⟨1⟩, _, rfl, rfl⟩⟩⟩
  have writesFirst : edgeView.metaView.Writes bothLive (bytePlace 0) seven firstWrite := by
    with_unfolding_all
      refine ⟨⟨rfl, nofun⟩, fun _ => ⟨_, rfl, nofun, nofun⟩, rfl, rfl,
        fun _ => .inr ⟨_, [(0, [.init 7 none])], rfl, rfl, fun _ => ⟨0, _, .head _, by decide⟩, ?_⟩⟩
      intro off bytes member
      cases List.mem_singleton.mp member
      exact ⟨by decide, by decide, rfl⟩
  have writesSecond : edgeView.metaView.Writes firstWrite (bytePlace 1) nine secondWrite := by
    with_unfolding_all
      refine ⟨⟨rfl, nofun⟩, fun _ => ⟨_, rfl, nofun, nofun⟩, rfl, rfl,
        fun _ => .inr ⟨_, [(0, [.init 9 none])], rfl, rfl, fun _ => ⟨0, _, .head _, by decide⟩, ?_⟩⟩
      intro off bytes member
      cases List.mem_singleton.mp member
      exact ⟨by decide, by decide, rfl⟩
  refine ⟨.cons (b := headState) ?_ (.cons (b := liveByte.advance) ?_ (.cons ?_ (.nil _))),
    by decide +kernel, by decide +kernel, ?_, by with_unfolding_all rfl⟩
  · with_unfolding_all exact ⟨_, _, rfl, rfl, rfl, _, _, _, rfl, rfl, rfl, .nil _⟩
  · with_unfolding_all exact ⟨_, _, rfl, rfl, _, startsFirst, rfl⟩
  · with_unfolding_all exact ⟨_, _, rfl, rfl, rfl, _, _, _, rfl, rfl, rfl, .nil _⟩
  · with_unfolding_all exact ⟨_, _, rfl, rfl, _, _, _, rfl, rfl,
      .cons startsSecond writesFirst (.cons rfl writesSecond (.nil _)), rfl⟩


end ConcreteChecks.SSARenaming
