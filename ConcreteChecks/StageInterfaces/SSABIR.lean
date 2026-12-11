import Concrete.BIR.Build
import ConcreteChecks.StageInterfaces.BackendFixtures
import ConcreteChecks.StageInterfaces.Memory.Fields
import ConcreteChecks.StageInterfaces.Refinement
import Concrete.Memory.SSARenamingSim.EdgeParameters

open Concrete
open Concrete.Interfaces
open ConcreteSpec Core Core.SourcePathSpan StageInterface StageGrammar

namespace StageInterfaceControls

private abbrev physicalFieldLanguage : CoreLanguage :=
  {linearProjectedLanguage with
    layout := fun _ _ _ => some pairLayout
    zeroSizedConstructor := fun _ _ _ _ => false
    zeroSizedConstructorSound := fun _ _ _ _ h => absurd h Bool.false_ne_true}

private def physicalFields : MemoryRegisters physicalFieldLanguage testProfile :=
  {storeInitial with
    live := [storeRoot]
    initialized := [storeRoot]
    materialized := [(storeRoot, {storeRange with extent := 2})]
    bytes := ⟨[(⟨0⟩, {storeBlock with size := 2, bytes := [.init 17 none, .init 25 none]})], 1⟩}

private def physicalFieldSSA : SSA testLowering testProfile :=
  ⟨tabProject, Exec.Demo.mainF, [],
    [(Exec.Demo.mainF, [(storeRoot, ())], ⟨⟨0⟩, #[⟨⟨0⟩, [], [
      .synthetic (.instOperand Exec.Demo.mainF ⟨0⟩ 0 0) (.load .move (ty := ()) ⟨0⟩ ⟨storeRoot, [splitField]⟩),
      .synthetic (.instOperand Exec.Demo.mainF ⟨0⟩ 1 0) (.load .move (ty := ()) ⟨1⟩ ⟨storeRoot, [secondSplitField]⟩)],
      .ret none, []⟩]⟩)], [(Exec.Demo.mainF, [(storeRoot, pairLayout)])], [], []⟩

private def physicalFieldBIR : BIR testLowering testProfile :=
  (Concrete.BIR.Build.build physicalFieldSSA).toOption.get (by decide +kernel)

-- Both register stages consume a projected linear load through the shared
-- byte interpreter. The sibling remains readable from its separate range.
set_option maxRecDepth 4096 in
example :
    let memory := physicalFieldBIR.regView (language := physicalFieldLanguage) |>.metaView
    let first : MemoryRegisters physicalFieldLanguage testProfile :=
      {physicalFields with movedFields := [(storeRoot, [splitField])]}
    memory.readValue physicalFields (.move (ty := ()) ⟨⟨storeRoot, [splitField]⟩, .materialized⟩) =
      some (.scalar (.int .u8 17), first) ∧
    memory.readValue first (.move (ty := ()) ⟨⟨storeRoot, [splitField]⟩, .materialized⟩) = none ∧
    memory.readValue first (.move (ty := ()) ⟨⟨storeRoot, [secondSplitField]⟩, .materialized⟩) =
      some (.scalar (.int .u8 25), {first with
        movedFields := (storeRoot, [secondSplitField]) :: first.movedFields}) ∧
    ∃ next,
      (SSA.Execution (language := physicalFieldLanguage)).step physicalFieldSSA physicalFields next ∧
      (BIR.Execution (language := physicalFieldLanguage)).step physicalFieldBIR physicalFields next ∧
      next.movedFields = first.movedFields := by
  let memory := physicalFieldBIR.regView (language := physicalFieldLanguage) |>.metaView
  let first : MemoryRegisters physicalFieldLanguage testProfile :=
    {physicalFields with movedFields := [(storeRoot, [splitField])]}
  let place : MemoryPlace Unit () := ⟨⟨⟨storeRoot.id + 1⟩, []⟩, .virtual⟩
  let ready : MemoryRegisters physicalFieldLanguage testProfile :=
    {first with live := place.logical.root :: first.live}
  let stored : MemoryRegisters physicalFieldLanguage testProfile :=
    {ready with
      initialized := place.logical.root :: first.initialized
      virtualValues := [(place.logical.root, .scalar (.int .u8 17))]}
  refine ⟨by with_unfolding_all rfl, by with_unfolding_all rfl, by with_unfolding_all rfl,
    stored.advance, SSA.execution_step_iff.mpr ?_, ?_, rfl⟩
  · with_unfolding_all
      refine ⟨_, _, rfl, rfl, .scalar (.int .u8 17), first, stored, rfl, ?_, rfl⟩
      exact .cons (started := ready) ⟨nofun, .inl ⟨rfl, rfl⟩⟩
        ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩ (.nil _)
  · apply BIR.execution_step_iff.mpr
    with_unfolding_all
      refine ⟨_, _, rfl, rfl, .scalar (.int .u8 17), first, stored, rfl, ?_, rfl⟩
      exact .cons (started := ready) ⟨nofun, .inl ⟨rfl, rfl⟩⟩
        ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩ (.nil _)


private def splitRegisters : List (FieldId × Sigma (SSADest Unit)) :=
  [(splitField, ⟨(), .reg ⟨0⟩⟩), (secondSplitField, ⟨(), .reg ⟨1⟩⟩)]

private def splitSSA (project : Project) (dropSecond : Bool := false) : SSA testLowering testProfile :=
  ⟨project, Exec.Demo.mainF, [],
    [(Exec.Demo.mainF, [(storeRoot, ())], ⟨⟨0⟩, #[⟨⟨0⟩, [],
      [.located testOrigin (.destructure (.materialized (ty := ()) ⟨storeRoot, []⟩)
        (if dropSecond then splitRegisters.take 1 else splitRegisters))], .ret none, []⟩]⟩)],
    [(Exec.Demo.mainF, [(storeRoot, ⟨1, 1, .nil⟩)])], [], []⟩

private def splitBIR (project : Project) : BIR testLowering testProfile :=
  ⟨project, Exec.Demo.mainF, [],
    [(Exec.Demo.mainF, [(storeRoot, ())], ⟨⟨0⟩, #[⟨⟨0⟩, [],
      [.located testOrigin (.destructure (.materialized (ty := ()) ⟨storeRoot, []⟩)
        splitRegisters)], .ret none, []⟩]⟩)],
    [(Exec.Demo.mainF, [(storeRoot, ⟨1, 1, .nil⟩)])], #[], [], []⟩

def splitBefore : MemoryRegisters twoFieldLanguage testProfile :=
  {backingAfter ⟨0⟩ 1 with instruction := 0}

private def splitAfter : MemoryRegisters twoFieldLanguage testProfile :=
  {splitBefore with
    instruction := 1
    live := [⟨2⟩, ⟨1⟩, storeRoot]
    initialized := [⟨2⟩, ⟨1⟩]
    virtualValues := [(⟨2⟩, .scalar (.int .u8 25)), (⟨1⟩, .scalar (.int .u8 17))]}

def fieldRegister (id : Nat) : MemoryPlace Unit () := ⟨⟨⟨id⟩, []⟩, .virtual⟩

private def splitBlock : MemoryBlock testLowering := ⟨⟨0⟩, [],
  [⟨testOrigin, .destructure storePlace
    [(splitField, ⟨(), fieldRegister 1⟩), (secondSplitField, ⟨(), fieldRegister 2⟩)]⟩], .ret none, []⟩

private def splitMemory (project : Project) : Memory testLowering testProfile :=
  ⟨project, Exec.Demo.mainF, [],
    [(Exec.Demo.mainF, [(storeRoot, ()), (⟨1⟩, ()), (⟨2⟩, ())], ⟨⟨0⟩, #[splitBlock]⟩)],
    [(Exec.Demo.mainF, [(storeRoot, ⟨1, 1, .nil⟩)])],
    [(Exec.Demo.mainF, [(storeRoot, .materialized), (⟨1⟩, .virtual), (⟨2⟩, .virtual)])],
    [(Exec.Demo.mainF, [⟨1⟩, ⟨2⟩])], []⟩

private theorem splitShape :
    Memory.DestructureFields twoFieldLanguage [] () (.other ())
      [(splitField, ()), (secondSplitField, ())] := by
  refine ⟨by decide, [splitField, secondSplitField], rfl, ?_, ?_⟩
  · intro binding member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl
    · exact ⟨List.mem_cons_self .., rfl⟩
    · exact ⟨List.mem_cons_of_mem _ (List.mem_cons_self ..), rfl⟩
  · exact fun _ member missing => False.elim (missing member)

set_option maxRecDepth 3072 in
set_option maxHeartbeats 1000000 in
example (project : Project) :
    (splitMemory project).Step (language := twoFieldLanguage) splitBefore splitAfter ∧
    (SSA.Execution (language := twoFieldLanguage)).step (splitSSA project) splitBefore splitAfter ∧
    (BIR.Execution (language := twoFieldLanguage)).step (splitBIR project) splitBefore splitAfter ∧
    (splitMemory project).readValue (language := twoFieldLanguage) splitAfter (.move storePlace) = none ∧
    (splitMemory project).readValue (language := twoFieldLanguage) splitAfter (.move (fieldRegister 1)) =
      some (.scalar (.int .u8 17), {splitAfter with
        initialized := [⟨2⟩]
        virtualValues := [(⟨2⟩, .scalar (.int .u8 25))]}) := by
  have tick : (splitMemory project).InstructionStepWith (language := twoFieldLanguage) splitBefore splitAfter
      false false (.destructure storePlace
        [(splitField, ⟨(), fieldRegister 1⟩), (secondSplitField, ⟨(), fieldRegister 2⟩)]) := by
    refine ⟨.other (), {splitBefore with initialized := []},
      [.scalar (.int .u8 17), .scalar (.int .u8 25)], {splitAfter with instruction := 0},
      by with_unfolding_all rfl, splitShape, by with_unfolding_all rfl, ?_, rfl⟩
    let afterRead : MemoryRegisters twoFieldLanguage testProfile := {splitBefore with initialized := []}
    let first : MemoryRegisters twoFieldLanguage testProfile := {afterRead with
      live := [⟨1⟩, storeRoot]
      initialized := [⟨1⟩]
      virtualValues := [(⟨1⟩, .scalar (.int .u8 17))]}
    apply Memory.WriteParams.cons (started := {afterRead with live := [⟨1⟩, storeRoot]}) (stored := first)
    · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
    · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
    · apply Memory.WriteParams.cons (started := {first with live := [⟨2⟩, ⟨1⟩, storeRoot]})
      · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
      · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
      · exact .nil _
  let block : MemoryBlock testLowering := ⟨⟨0⟩, [],
    [⟨testOrigin, .destructure storePlace
      [(splitField, ⟨(), fieldRegister 1⟩), (secondSplitField, ⟨(), fieldRegister 2⟩)]⟩], .ret none, []⟩
  refine ⟨⟨block, by with_unfolding_all rfl, by with_unfolding_all exact tick⟩, ?_, ?_, ?_, ?_⟩
  · apply SSA.execution_step_iff.mpr
    with_unfolding_all
      refine ⟨_, _, rfl, rfl, .other (), {splitBefore with initialized := []},
        [.scalar (.int .u8 17), .scalar (.int .u8 25)], {splitAfter with instruction := 0},
        rfl, splitShape, rfl, ?_, rfl⟩
      exact .cons ⟨nofun, .inl ⟨rfl, rfl⟩⟩ ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
        (.cons ⟨nofun, .inl ⟨rfl, rfl⟩⟩ ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩ (.nil _))
  · apply BIR.execution_step_iff.mpr
    with_unfolding_all
      refine ⟨_, _, rfl, rfl, .other (), {splitBefore with initialized := []},
        [.scalar (.int .u8 17), .scalar (.int .u8 25)], {splitAfter with instruction := 0},
        rfl, splitShape, rfl, ?_, rfl⟩
      exact .cons ⟨nofun, .inl ⟨rfl, rfl⟩⟩ ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
        (.cons ⟨nofun, .inl ⟨rfl, rfl⟩⟩ ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩ (.nil _))
  · with_unfolding_all rfl
  · with_unfolding_all rfl

private abbrev copySplitLanguage : CoreLanguage :=
  {twoFieldLanguage with
    zeroSizedConstructor := fun _ _ _ _ => false
    zeroSizedConstructorSound := fun _ _ _ _ h => absurd h Bool.false_ne_true
    operands := {twoFieldLanguage.operands with isCopy := fun _ => true}
    literalCopy := by intros; rfl
    safety := fun _ => []}

private def copySplitGraph {T : Type} (ending : T) :
    CFG (Sigma (SSAValue Unit)) (SSAOp testLowering) T :=
  ⟨⟨0⟩, #[⟨⟨0⟩, [⟨(), ⟨0⟩⟩],
    [.located testOrigin (.destructure (.register (ty := ()) ⟨0⟩)
      [(splitField, ⟨(), .reg ⟨1⟩⟩), (secondSplitField, ⟨(), .reg ⟨2⟩⟩)])], ending, []⟩]⟩

private def copySplitSSA : SSA testLowering testProfile :=
  ⟨tabProject, Exec.Demo.mainF, [],
    [(Exec.Demo.mainF, [], copySplitGraph (.ret none))], [], [], []⟩

private def copySplitBIR : BIR testLowering testProfile :=
  ⟨tabProject, Exec.Demo.mainF, [],
    [(Exec.Demo.mainF, [], copySplitGraph (.ret none))], [], #[], [], []⟩

private def copySplitMIR : MIR testLowering testProfile :=
  let block : Block _ _ _ := ⟨⟨0⟩, [⟨(), ⟨storeRoot, []⟩⟩],
    [⟨testOrigin, .destructure (ty := ()) ⟨storeRoot, []⟩
      [(splitField, ⟨(), ⟨⟨1⟩, []⟩⟩), (secondSplitField, ⟨(), ⟨⟨2⟩, []⟩⟩)]⟩], .ret none, []⟩
  ⟨tabProject, Exec.Demo.mainF, [],
    [(Exec.Demo.mainF, [(storeRoot, ()), (⟨1⟩, ()), (⟨2⟩, ())], ⟨⟨0⟩, #[block]⟩)],
    [(Exec.Demo.mainF, [storeRoot, ⟨1⟩, ⟨2⟩])], []⟩

set_option maxRecDepth 4096 in
example :
    let memory := copySplitMIR.logicalView (language := copySplitLanguage)
    let before : MemoryRegisters copySplitLanguage testProfile :=
      {storeInitial with
        live := [storeRoot]
        initialized := [storeRoot]
        virtualValues := [(storeRoot, .other ())]}
    ∃ next, copySplitMIR.Step before next ∧ memory.Step before next ∧
      (SSA.Execution (language := copySplitLanguage)).step copySplitSSA before next ∧
      (BIR.Execution (language := copySplitLanguage)).step copySplitBIR before next ∧
      memory.readValue next (.copy (fieldRegister 0)) = some (.other (), next) ∧
      memory.readValue next (.copy (fieldRegister 1)) = some (.scalar (.int .u8 17), next) ∧
      memory.readValue next (.copy (fieldRegister 2)) = some (.scalar (.int .u8 25), next) := by
  intro memory before
  let first : MemoryRegisters copySplitLanguage testProfile :=
    {before with
      live := [⟨1⟩, storeRoot]
      initialized := [⟨1⟩, storeRoot]
      virtualValues := (⟨1⟩, .scalar (.int .u8 17)) :: before.virtualValues}
  let stored : MemoryRegisters copySplitLanguage testProfile :=
    {first with
      live := ⟨2⟩ :: first.live
      initialized := ⟨2⟩ :: first.initialized
      virtualValues := (⟨2⟩, .scalar (.int .u8 25)) :: first.virtualValues}
  let dests : List (FieldId × Sigma (MemoryPlace Unit)) :=
    [(splitField, ⟨(), fieldRegister 1⟩), (secondSplitField, ⟨(), fieldRegister 2⟩)]
  have tick : memory.InstructionStepWith before stored.advance false false
      (.destructure (fieldRegister 0) dests) := by
    refine ⟨.other (), before, [.scalar (.int .u8 17), .scalar (.int .u8 25)], stored,
      by with_unfolding_all rfl, ?_, by with_unfolding_all rfl, ?_, rfl⟩
    · exact ⟨splitShape.1, splitShape.2.choose, splitShape.2.choose_spec.1,
        splitShape.2.choose_spec.2.1, fun _ _ _ => ⟨(), rfl, rfl⟩⟩
    · apply Memory.WriteParams.cons (started := {before with live := first.live}) (stored := first)
      · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
      · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
      · apply Memory.WriteParams.cons (started := {first with live := stored.live})
        · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
        · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
        · exact .nil _
  refine ⟨stored.advance, ⟨rfl, tick⟩, ?_, ?_, ?_, rfl, rfl, rfl⟩
  · with_unfolding_all exact ⟨_, rfl, tick⟩
  all_goals
    with_unfolding_all
      refine ⟨rfl, ⟨_, _, rfl, rfl, .other (), before,
        [.scalar (.int .u8 17), .scalar (.int .u8 25)], stored, rfl, ?_, rfl, ?_, rfl⟩, [], rfl⟩
      · exact ⟨splitShape.1, splitShape.2.choose, splitShape.2.choose_spec.1,
          splitShape.2.choose_spec.2.1, fun _ _ _ => ⟨(), rfl, rfl⟩⟩
      · exact .cons ⟨nofun, .inl ⟨rfl, rfl⟩⟩ ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
          (.cons ⟨nofun, .inl ⟨rfl, rfl⟩⟩ ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩ (.nil _))

-- Each field register is consumed by its first move, even though the original
-- backing bytes remain allocated until the source root's lifetime ends.
set_option maxRecDepth 2048 in
example (project : Project) :
    let memory := splitMemory project
    let args : List (Sigma (MemoryRead Unit (Literal Unit))) :=
      [⟨(), .move (fieldRegister 1)⟩, ⟨(), .move (fieldRegister 2)⟩]
    let consumed : MemoryRegisters twoFieldLanguage testProfile :=
      {splitAfter with initialized := [], virtualValues := []}
    memory.readOperands (language := twoFieldLanguage) args splitAfter =
      some ([.scalar (.int .u8 17), .scalar (.int .u8 25)], consumed) ∧
    memory.readOperands (language := twoFieldLanguage) args consumed = none := by
  with_unfolding_all exact ⟨rfl, rfl⟩

-- A consuming split cannot omit a linear field.
set_option maxRecDepth 2048 in
example (project : Project) :
    ∀ next, ¬ (SSA.Execution (language := twoFieldLanguage)).step
      (splitSSA project true) splitBefore next := by
  intro next execution
  have raw := SSA.execution_step_iff.mp execution
  unfold RegView.Step at raw
  simp only [show splitBefore.resourceExhausted = false from rfl, Bool.false_eq_true, ↓reduceIte] at raw
  have noOutcome {q ex} (out : (splitSSA project true).regView.StepOutcome
      (language := twoFieldLanguage) splitBefore q ex) : False := by
    obtain ⟨body, _, fetch, _, tick⟩ := out
    let expected := RegView.bodyAt (language := twoFieldLanguage) (splitSSA project true).regView Exec.Demo.mainF ⟨0⟩
    have exactBody : expected = some body := fetch
    have eq : expected = some (expected.getD []) := by with_unfolding_all rfl
    have same := Option.some.inj (eq.symm.trans exactBody)
    subst body
    obtain ⟨_, _, _, _, _, shape, _, _, _⟩ := tick
    obtain ⟨_, fields, active, _, omitted⟩ := shape
    have same : some [splitField, secondSplitField] = some fields := active
    cases same
    obtain ⟨_, _, copy⟩ := omitted secondSplitField
      (List.mem_cons_of_mem _ (List.mem_cons_self ..)) (by decide)
    exact Bool.noConfusion copy

  split at raw
  · obtain ⟨_, _, out⟩ := raw
    exact noOutcome out
  · exact noOutcome raw

private def fullSplitProfile : Profile := {testProfile with maxBIRSlots := 4}

private def fullSplitState (state : MemoryRegisters twoFieldLanguage testProfile) :
    MemoryRegisters twoFieldLanguage fullSplitProfile :=
  ⟨state.toMemoryFrame, state.bytes, state.callers, state.effects, state.ownership,
    state.nextAddressId, state.resourceExhausted⟩

private def fullSplitBody (dropSecond : Bool := false) : List (SSAOp testLowering) :=
  let split : SSAInst testLowering := .destructure (.materialized (ty := ()) ⟨storeRoot, []⟩)
    (if dropSecond then splitRegisters.take 1 else splitRegisters)
  let sum : SSAInst testLowering := .op (opcode := .named ⟨"sumFields"⟩) (types := [(), ()]) (ty := ()) (.reg ⟨2⟩) ()
    (.cons (.value ⟨0⟩) (.cons (.value ⟨1⟩) .nil)) [] []
  [.beginLifetime storeRoot, .op (opcode := .named ⟨"constructEmpty"⟩) (ty := ()) (.reg ⟨3⟩) () .nil [] [],
    .assign (ty := ()) ⟨storeRoot, []⟩ (.value ⟨3⟩), split,
    .endLifetime storeRoot, sum].map (RegOp.located testOrigin)

private def fullSplitReturn : Option (Sigma (SSARead Unit testLowering.literal)) :=
  some ⟨(), .value ⟨2⟩⟩

private def fullSplitBIR (project : Project) (dropSecond : Bool := false) : BIR testLowering fullSplitProfile :=
  let block : Block _ _ _ := ⟨⟨0⟩, [], fullSplitBody dropSecond, .ret fullSplitReturn, []⟩
  ⟨project, Exec.Demo.mainF, [], [(Exec.Demo.mainF, [(storeRoot, ())], ⟨⟨0⟩, #[block]⟩)],
    (splitBIR project).layouts, #[], [], []⟩

private def fullSplitSSA (project : Project) : SSA testLowering fullSplitProfile :=
  let block : Block _ _ _ := ⟨⟨0⟩, [], fullSplitBody, .ret fullSplitReturn, []⟩
  ⟨project, Exec.Demo.mainF, [], [(Exec.Demo.mainF, [(storeRoot, ())], ⟨⟨0⟩, #[block]⟩)],
    (splitSSA project).layouts, [], []⟩

private def fullSplitMemory (project : Project) : Memory testLowering fullSplitProfile :=
  let memory := (fullSplitBIR project).regView (language := twoFieldLanguage) |>.metaView
  let body : List (MemoryInst testLowering) :=
    [.beginLifetime storeRoot, .op (opcode := .named ⟨"constructEmpty"⟩) storePlace () .nil,
      .destructure storePlace [(splitField, ⟨(), fieldRegister 1⟩),
        (secondSplitField, ⟨(), fieldRegister 2⟩)],
      .endLifetime storeRoot, .beginLifetime ⟨3⟩,
      .op (opcode := .named ⟨"sumFields"⟩) (fieldRegister 3) ()
        (.cons (.move (fieldRegister 1)) (.cons (.move (fieldRegister 2)) .nil))]
  let block : MemoryBlock testLowering :=
    ⟨⟨0⟩, [], body.map (LocatedOp.mk testOrigin), .ret (some ⟨(), .move (fieldRegister 3)⟩), []⟩
  {memory with
    functions := [(Exec.Demo.mainF, [(storeRoot, ()), (⟨1⟩, ()), (⟨2⟩, ()), (⟨3⟩, ())],
      ⟨⟨0⟩, #[block]⟩)]}

-- Starting with an empty machine, BIR allocates and stores the aggregate,
-- transfers its two linear fields, frees the aggregate and consumes both
-- fields to return 42.
set_option maxRecDepth 4096 in
set_option maxHeartbeats 1600000 in
private theorem fullSplitReturns (project : Project) :
    (BIR.Execution (language := twoFieldLanguage)).observes (fullSplitBIR project)
      (.returned 42 ByteArray.empty) ∧
    (∃ start finish : MemoryRegisters twoFieldLanguage fullSplitProfile,
      (fullSplitMemory project).Initial start ∧
      ConcreteSpec.Transition.Steps (fullSplitMemory project).Step start finish ∧
      (fullSplitMemory project).terminalObservation finish = some (.returned 42 ByteArray.empty)) := by
  let bir := fullSplitBIR project
  let exec := BIR.Execution (language := twoFieldLanguage) (lang := testLowering) (profile := fullSplitProfile)
  let start := RegView.entryState (language := twoFieldLanguage) bir.regView
  let allocated : MemoryRegisters twoFieldLanguage fullSplitProfile := fullSplitState (backingBefore ⟨0⟩ 1)
  let bound : MemoryRegisters twoFieldLanguage fullSplitProfile := fullSplitState (backingAfter ⟨0⟩ 1)
  let split : MemoryRegisters twoFieldLanguage fullSplitProfile := {fullSplitState splitAfter with instruction := 3}
  let freed := (split.bytes.free ⟨0⟩).getD Mem.Memory.empty
  let released : MemoryRegisters twoFieldLanguage fullSplitProfile :=
    {split with
      instruction := 4
      bytes := freed
      live := [⟨2⟩, ⟨1⟩]
      materialized := []}
  let finished : MemoryRegisters twoFieldLanguage fullSplitProfile :=
    {released with
      instruction := 5
      live := [⟨3⟩, ⟨2⟩, ⟨1⟩]
      initialized := [⟨3⟩]
      virtualValues := [(⟨3⟩, .scalar (.int .u8 42))]}
  have allocate : exec.step bir start allocated := by
    with_unfolding_all
      refine ⟨rfl, ⟨_, _, rfl, rfl, {allocated with instruction := 0},
        ⟨nofun, Or.inr ⟨rfl, ⟨1, 1, .nil⟩, rfl, Or.inr ?_⟩⟩, rfl⟩, [], rfl⟩
      exact ⟨by decide, ⟨0⟩, 1, ⟨0⟩, allocated.bytes, rfl, rfl⟩
  -- The register program first constructs into register 3. Storing it moves
  -- from synthetic root 4 into the materialized aggregate.
  let temp : MemoryRegisters twoFieldLanguage fullSplitProfile :=
    {allocated with
      instruction := 2
      live := [⟨4⟩, storeRoot]
      initialized := [⟨4⟩]
      virtualValues := [(⟨4⟩, .other ())]}
  let birBound : MemoryRegisters twoFieldLanguage fullSplitProfile :=
    {bound with instruction := 3, live := temp.live}
  let birSplit : MemoryRegisters twoFieldLanguage fullSplitProfile :=
    {split with instruction := 4, live := [⟨2⟩, ⟨1⟩, ⟨4⟩, storeRoot]}
  let birReleased : MemoryRegisters twoFieldLanguage fullSplitProfile :=
    {released with instruction := 5, live := [⟨2⟩, ⟨1⟩, ⟨4⟩]}
  let birFinished : MemoryRegisters twoFieldLanguage fullSplitProfile :=
    {finished with instruction := 6, live := [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨4⟩]}
  have construct : exec.step bir allocated temp := by
    with_unfolding_all
      refine ⟨rfl, ⟨_, _, rfl, rfl, [], allocated, [], .other (), [], _, {temp with instruction := 1},
        rfl, rfl, rfl, ⟨.inl ⟨rfl, rfl, rfl⟩, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩, [], rfl⟩
    apply Memory.WriteParams.cons (started := {allocated with live := temp.live})
    · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
    · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
    · exact .nil _
  have bind : exec.step bir temp birBound := by
    with_unfolding_all
      refine ⟨rfl, ⟨_, _, rfl, rfl, .other (), {temp with initialized := [], virtualValues := []}, {birBound with instruction := 2}, rfl, ?_, rfl⟩, [], rfl⟩
      refine ⟨⟨rfl, nofun⟩, fun _ => ⟨⟨1, 1, .nil⟩, rfl, ⟨nofun, nofun⟩⟩, rfl, rfl, ?_⟩
      intro _
      refine Or.inr ⟨backingRange ⟨0⟩ 1, [(0, [.init 42 none])], rfl, rfl,
        fun _ => ⟨0, [.init 42 none], List.mem_singleton_self _, nofun⟩, ?_⟩
      intro offset bytes member
      cases List.mem_singleton.mp member
      exact ⟨by decide, by simp, rfl⟩
  have moveFields : exec.step bir birBound birSplit := by
    let afterRead : MemoryRegisters twoFieldLanguage fullSplitProfile := {birBound with initialized := []}
    let first : MemoryRegisters twoFieldLanguage fullSplitProfile := {afterRead with
      live := [⟨1⟩, ⟨4⟩, storeRoot]
      initialized := [⟨1⟩]
      virtualValues := [(⟨1⟩, .scalar (.int .u8 17))]}
    with_unfolding_all
      refine ⟨rfl, ⟨_, _, rfl, rfl, .other (), afterRead,
        [.scalar (.int .u8 17), .scalar (.int .u8 25)], {birSplit with instruction := 3},
        rfl, splitShape, rfl, ?_, rfl⟩, [], rfl⟩
    apply Memory.WriteParams.cons (started := {afterRead with live := [⟨1⟩, ⟨4⟩, storeRoot]}) (stored := first)
    · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
    · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
    · apply Memory.WriteParams.cons (started := {first with live := [⟨2⟩, ⟨1⟩, ⟨4⟩, storeRoot]})
      · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
      · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
      · exact .nil _
  have release : exec.step bir birSplit birReleased := by
    with_unfolding_all
      exact ⟨rfl, ⟨_, _, rfl, rfl, {birReleased with instruction := 4},
        ⟨⟨by decide, rfl⟩,
          Or.inr ⟨rfl, Or.inr ⟨backingRange ⟨0⟩ 1, ⟨0⟩, freed, rfl, rfl, rfl, rfl⟩⟩⟩,
        rfl⟩, [], rfl⟩
  have add : exec.step bir birReleased birFinished := by
    let read : MemoryRegisters twoFieldLanguage fullSplitProfile :=
      {birReleased with initialized := [], virtualValues := []}
    let stored : MemoryRegisters twoFieldLanguage fullSplitProfile := {birFinished with instruction := 5}
    with_unfolding_all
      refine ⟨rfl, ⟨_, _, rfl, rfl, [.scalar (.int .u8 17), .scalar (.int .u8 25)], read,
        [], .scalar (.int .u8 42), [], Memory.operationStore read false, stored,
        rfl, rfl, rfl, ⟨.inr ⟨rfl, rfl, rfl⟩, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩, [], rfl⟩
    apply Memory.WriteParams.cons (started := {read with live := [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨4⟩]})
    · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
    · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
    · exact .nil _
  constructor
  · exact ⟨birFinished, ⟨start, rfl, .cons allocate (.cons construct (.cons bind (.cons moveFields
      (.cons release (.cons add (.nil _))))))⟩, by with_unfolding_all rfl⟩
  · let memory := fullSplitMemory project
    let ready : MemoryRegisters twoFieldLanguage fullSplitProfile :=
      {released with instruction := 5, live := [⟨3⟩, ⟨2⟩, ⟨1⟩]}
    let result : MemoryRegisters twoFieldLanguage fullSplitProfile := {finished with instruction := 6}
    have starts : memory.Initial start := by
      with_unfolding_all
        exact ⟨rfl, rfl, ⟨_, rfl, rfl⟩, ⟨_, rfl, rfl⟩, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
    have memoryAllocate : memory.Step start allocated := by
      obtain ⟨_, ⟨ops, _, fetched, _, tick⟩, _⟩ := allocate
      let expected := (RegView.bodyAt (language := twoFieldLanguage) bir.regView Exec.Demo.mainF ⟨0⟩).getD []
      have same : some expected = some ops := by with_unfolding_all exact fetched
      have eq := (Option.some.inj same).symm
      subst ops
      exact ⟨_, by with_unfolding_all rfl, by with_unfolding_all exact tick⟩
    have memoryBind : memory.Step allocated bound := by
      with_unfolding_all
        refine ⟨_, rfl, [], allocated, [], .other (), [], _, {bound with instruction := 1},
          rfl, rfl, rfl, ⟨.inl ⟨rfl, rfl, rfl⟩, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
        refine ⟨⟨rfl, nofun⟩, fun _ => ⟨⟨1, 1, .nil⟩, rfl, ⟨nofun, nofun⟩⟩, rfl, rfl, ?_⟩
        intro _
        refine Or.inr ⟨backingRange ⟨0⟩ 1, [(0, [.init 42 none])], rfl, rfl,
          fun _ => ⟨0, [.init 42 none], List.mem_singleton_self _, nofun⟩, ?_⟩
        intro offset bytes member
        cases List.mem_singleton.mp member
        exact ⟨by decide, by simp, rfl⟩
    have memoryMoveFields : memory.Step bound split := by
      let afterRead : MemoryRegisters twoFieldLanguage fullSplitProfile := {bound with initialized := []}
      let first : MemoryRegisters twoFieldLanguage fullSplitProfile := {afterRead with
        live := [⟨1⟩, storeRoot]
        initialized := [⟨1⟩]
        virtualValues := [(⟨1⟩, .scalar (.int .u8 17))]}
      with_unfolding_all
        refine ⟨_, rfl, .other (), afterRead,
          [.scalar (.int .u8 17), .scalar (.int .u8 25)], {split with instruction := 2},
          rfl, splitShape, rfl, ?_, rfl⟩
      apply Memory.WriteParams.cons (started := {afterRead with live := [⟨1⟩, storeRoot]}) (stored := first)
      · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
      · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
      · apply Memory.WriteParams.cons (started := {first with live := [⟨2⟩, ⟨1⟩, storeRoot]})
        · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
        · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
        · exact .nil _
    have memoryRelease : memory.Step split released := by
      with_unfolding_all
        exact ⟨_, rfl, {released with instruction := 3},
          ⟨⟨by decide, rfl⟩,
            Or.inr ⟨rfl, Or.inr ⟨backingRange ⟨0⟩ 1, ⟨0⟩, freed, rfl, rfl, rfl, rfl⟩⟩⟩,
          rfl⟩
    have openResult : memory.Step released ready := by
      with_unfolding_all exact ⟨_, rfl, {ready with instruction := 4},
        ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩, rfl⟩
    have sum : memory.Step ready result := by
      let read : MemoryRegisters twoFieldLanguage fullSplitProfile :=
        {ready with initialized := [], virtualValues := []}
      with_unfolding_all
        exact ⟨_, rfl, [.scalar (.int .u8 17), .scalar (.int .u8 25)], read,
          [], .scalar (.int .u8 42), [], Memory.operationStore read false,
          {result with instruction := 5}, rfl, rfl, rfl, ⟨.inr ⟨rfl, rfl, rfl⟩, rfl, rfl, rfl⟩, rfl,
          ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩, rfl⟩
    exact ⟨start, result, starts,
      .cons memoryAllocate (.cons memoryBind (.cons memoryMoveFields
        (.cons memoryRelease (.cons openResult (.cons sum (.nil _)))))),
      by with_unfolding_all rfl⟩

set_option maxRecDepth 2048 in
example (project : Project) :
    (SSA.Execution (language := twoFieldLanguage)).observes (fullSplitSSA project)
      (.returned 42 ByteArray.empty) := by
  with_unfolding_all exact (fullSplitReturns project).1

/-- The registered builder's output for `fullSplitSSA`. -/
private theorem fullSplitBuilt (project : Project) :
    Concrete.BIR.Build.build (fullSplitSSA project) = .ok (fullSplitBIR project) := by
  with_unfolding_all rfl

-- The reachable aggregate witness also satisfies the function-preservation check.
example (project : Project) :
    BuildsBIR (language := twoFieldLanguage) (fullSplitSSA project) (fullSplitBIR project) :=
  Concrete.BIR.Build.build_buildsBIR (fullSplitBuilt project)

-- Dropping a binding changes the decoded entry body, so the registered builder, which
-- re-encodes the entry graph exactly (`build_entryGraph_eq`), cannot produce this BIR.
-- The sealed `BuildsBIR` does not state the entry-graph shape; it refuses this carrier
-- through `BIR.PreservesProgram` (the control after `fullSplitSafe` below).
set_option maxRecDepth 2048 in
example (project : Project) :
    Concrete.BIR.Build.build (fullSplitSSA project) ≠ .ok (fullSplitBIR project true) := by
  intro built
  have bindings := congrArg (fun (bodies : Option (AList BlockId (List (MemoryViewOp testLowering)))) => do
    let blocks ← bodies
    let body ← blocks.lookup ⟨0⟩
    pure (body[3]?.map fun op => match (op : MemoryViewOp testLowering) with
      | .located _ (.destructure _ fields) => fields.length
      | _ => 0)) (Concrete.BIR.Build.build_entryGraph_eq (language := twoFieldLanguage) built).2
  have wrong : some (some 2) = some (some 1) := by with_unfolding_all exact bindings
  cases wrong

/-! ### Source safety of `fullSplitSSA`

The SSA program allocates its aggregate where the allocator chooses (`backingFits`), so its
reachable states are indexed by that choice. `FullSplit` lists them, together with the
exhausted states; every one either steps or has a result. -/

private abbrev fullSplitExec := SSA.Execution (language := twoFieldLanguage)
  (lang := testLowering) (profile := fullSplitProfile)

namespace FullSplit

def start : MemoryRegisters twoFieldLanguage fullSplitProfile :=
  ⟨⟨Exec.Demo.mainF, ⟨0⟩, 0, [], [], [], [], [], [], []⟩, Mem.Memory.empty, [], [], {}, 0, false⟩

def allocated (space : AddrSpace) (base : Nat) : MemoryRegisters twoFieldLanguage fullSplitProfile :=
  fullSplitState (backingBefore space base)

def constructed (space : AddrSpace) (base : Nat) : MemoryRegisters twoFieldLanguage fullSplitProfile :=
  {allocated space base with
    instruction := 2
    live := [⟨4⟩, storeRoot]
    initialized := [⟨4⟩]
    virtualValues := [(⟨4⟩, .other ())]}

def bound (space : AddrSpace) (base : Nat) : MemoryRegisters twoFieldLanguage fullSplitProfile :=
  {fullSplitState (backingAfter space base) with instruction := 3, live := [⟨4⟩, storeRoot]}

def split (space : AddrSpace) (base : Nat) : MemoryRegisters twoFieldLanguage fullSplitProfile :=
  {bound space base with
    instruction := 4
    live := [⟨2⟩, ⟨1⟩, ⟨4⟩, storeRoot]
    initialized := [⟨2⟩, ⟨1⟩]
    virtualValues := [(⟨2⟩, .scalar (.int .u8 25)), (⟨1⟩, .scalar (.int .u8 17))]}

def released (space : AddrSpace) (base : Nat) : MemoryRegisters twoFieldLanguage fullSplitProfile :=
  {split space base with
    instruction := 5
    bytes := ((split space base).bytes.free ⟨0⟩).getD Mem.Memory.empty
    live := [⟨2⟩, ⟨1⟩, ⟨4⟩]
    materialized := []}

def finished (space : AddrSpace) (base : Nat) : MemoryRegisters twoFieldLanguage fullSplitProfile :=
  {released space base with
    instruction := 6
    live := [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨4⟩]
    initialized := [⟨3⟩]
    virtualValues := [(⟨3⟩, .scalar (.int .u8 42))]}

end FullSplit

set_option maxRecDepth 4096 in
private theorem fullSplit_allocate (project : Project) (space : AddrSpace) (base : Nat)
    (fits : backingFits space base) :
    fullSplitExec.step (fullSplitSSA project) FullSplit.start (FullSplit.allocated space base) := by
  have alloc : Mem.Memory.empty.alloc fullSplitProfile.memoryTarget space base 1 1 =
      .ok (⟨0⟩, (FullSplit.allocated space base).bytes) := by
    unfold Mem.Memory.alloc
    have ok : Mem.Memory.empty.Fits fullSplitProfile.memoryTarget (Mem.candidate space base 1 1) := fits
    dsimp only
    rw [ite_eq_left ok]
    rfl
  with_unfolding_all
    refine ⟨rfl, ⟨_, _, rfl, rfl, {FullSplit.allocated space base with instruction := 0},
      ⟨nofun, Or.inr ⟨rfl, ⟨1, 1, .nil⟩, rfl, Or.inr ⟨by decide, space, base, ⟨0⟩, _, alloc, rfl⟩⟩⟩, rfl⟩, [], rfl⟩

set_option maxRecDepth 4096 in
private theorem fullSplit_construct (project : Project) (space : AddrSpace) (base : Nat) :
    fullSplitExec.step (fullSplitSSA project) (FullSplit.allocated space base)
      (FullSplit.constructed space base) := by
  with_unfolding_all
    refine ⟨rfl, ⟨_, _, rfl, rfl, [], FullSplit.allocated space base, [], .other (), [], _,
      {FullSplit.constructed space base with instruction := 1},
      rfl, rfl, rfl, ⟨.inl ⟨rfl, rfl, rfl⟩, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩, [], rfl⟩
  apply Memory.WriteParams.cons (started := {FullSplit.allocated space base with live := [⟨4⟩, storeRoot]})
  · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
  · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
  · exact .nil _

private theorem fullSplit_loaded (space : AddrSpace) (base : Nat) :
    (FullSplit.bound space base).bytes.load fullSplitProfile.memoryTarget
      (backingRange space base).ptr 1 1 = some [.init 42 none] := by
  unfold Mem.Memory.load
  rw [show (FullSplit.bound space base).bytes.access fullSplitProfile.memoryTarget
    (backingRange space base).ptr 1 1 = some (some (⟨0⟩, 0)) by
      simp [FullSplit.bound, fullSplitState, backingAfter, backingBefore, backingRange,
        Mem.Memory.access, Mem.Memory.block, AList.lookup, Mem.candidate, Nat.mod_one]]
  rfl

set_option maxRecDepth 4096 in
private theorem fullSplit_bind (project : Project) (space : AddrSpace) (base : Nat) :
    fullSplitExec.step (fullSplitSSA project) (FullSplit.constructed space base)
      (FullSplit.bound space base) := by
  let memory := ((fullSplitSSA project).regView (language := twoFieldLanguage)).metaView
  let read : MemoryRegisters twoFieldLanguage fullSplitProfile :=
    {FullSplit.constructed space base with initialized := [], virtualValues := []}
  have written : memory.writeValue read storePlace (.other ()) =
      some {FullSplit.bound space base with instruction := 2} := by
    simp [memory, read, Memory.writeValue, Memory.markWritten, Memory.storeRuns, Memory.atOffset,
      Memory.mayInitialize, Memory.authorizeWrite, Memory.writeOwnerView, Memory.ownerView,
      Memory.zeroRoot, Memory.rangeAt, Memory.byteRuns, Memory.layoutAt, fullSplitSSA, splitSSA,
      SSA.regView, storePlace, FullSplit.bound, FullSplit.constructed,
      FullSplit.allocated, fullSplitState, backingBefore, backingAfter, backingRange, storeBefore,
      storeInitial, storeRoot, Mem.Memory.store, Mem.Memory.access, Mem.Memory.block,
      Mem.Memory.modify, AList.lookup, AList.update, Mem.candidate, Nat.mod_one] <;> rfl
  have loaded := fullSplit_loaded space base
  with_unfolding_all
    refine ⟨rfl, ⟨_, _, rfl, rfl, .other (), read, {FullSplit.bound space base with instruction := 2},
      rfl, ?_, rfl⟩, [], rfl⟩
  refine ⟨⟨by with_unfolding_all rfl, nofun⟩, fun _ => ⟨⟨1, 1, .nil⟩, by with_unfolding_all rfl, ⟨nofun, nofun⟩⟩,
    written, ?_, ?_⟩
  · with_unfolding_all
      change (do
        let bytes ← (FullSplit.bound space base).bytes.load fullSplitProfile.memoryTarget
          (backingRange space base).ptr 1 1
        let value ← twoFieldLanguage.decodeOther fullSplitProfile.memoryTarget () bytes
        pure (CoreValue.other value)) = _
    rw [loaded]
    rfl
  intro _
  refine Or.inr ⟨backingRange space base, [(0, [.init 42 none])], by with_unfolding_all rfl,
    by with_unfolding_all rfl, fun _ => ⟨0, [.init 42 none], List.mem_singleton_self _, nofun⟩, ?_⟩
  intro offset bytes member
  cases List.mem_singleton.mp member
  exact ⟨Nat.le_refl 1, by simp, loaded⟩

set_option maxRecDepth 4096 in
private theorem fullSplit_moveFields (project : Project) (space : AddrSpace) (base : Nat) :
    fullSplitExec.step (fullSplitSSA project) (FullSplit.bound space base)
      (FullSplit.split space base) := by
  let memory := ((fullSplitSSA project).regView (language := twoFieldLanguage)).metaView
  let afterRead : MemoryRegisters twoFieldLanguage fullSplitProfile :=
    {FullSplit.bound space base with initialized := []}
  let first : MemoryRegisters twoFieldLanguage fullSplitProfile := {afterRead with
    live := [⟨1⟩, ⟨4⟩, storeRoot]
    initialized := [⟨1⟩]
    virtualValues := [(⟨1⟩, .scalar (.int .u8 17))]}
  have value : memory.loadValue (FullSplit.bound space base) storePlace = some (.other ()) := by
    with_unfolding_all
      change (do
        let bytes ← (FullSplit.bound space base).bytes.load fullSplitProfile.memoryTarget
          (backingRange space base).ptr 1 1
        let value ← twoFieldLanguage.decodeOther fullSplitProfile.memoryTarget () bytes
        pure (CoreValue.other value)) = _
    rw [fullSplit_loaded]
    rfl
  have read : memory.readValue (FullSplit.bound space base) (.move storePlace) =
      some (.other (), afterRead) := by
    simp only [Memory.readValue, value]
    with_unfolding_all rfl
  with_unfolding_all
    refine ⟨rfl, ⟨_, _, rfl, rfl, .other (), afterRead,
      [.scalar (.int .u8 17), .scalar (.int .u8 25)], {FullSplit.split space base with instruction := 3},
      read, splitShape, rfl, ?_, rfl⟩, [], rfl⟩
  apply Memory.WriteParams.cons (started := {afterRead with live := [⟨1⟩, ⟨4⟩, storeRoot]}) (stored := first)
  · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
  · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
  · apply Memory.WriteParams.cons (started := {first with live := [⟨2⟩, ⟨1⟩, ⟨4⟩, storeRoot]})
    · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
    · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
    · exact .nil _

set_option maxRecDepth 4096 in
private theorem fullSplit_release (project : Project) (space : AddrSpace) (base : Nat) :
    fullSplitExec.step (fullSplitSSA project) (FullSplit.split space base)
      (FullSplit.released space base) := by
  with_unfolding_all
    exact ⟨rfl, ⟨_, _, rfl, rfl, {FullSplit.released space base with instruction := 4},
      ⟨⟨.tail _ (.tail _ (.tail _ (.head _))), rfl⟩,
        Or.inr ⟨rfl, Or.inr ⟨backingRange space base, ⟨0⟩, _, rfl, rfl, rfl, rfl⟩⟩⟩,
      rfl⟩, [], rfl⟩

set_option maxRecDepth 4096 in
private theorem fullSplit_add (project : Project) (space : AddrSpace) (base : Nat) :
    fullSplitExec.step (fullSplitSSA project) (FullSplit.released space base)
      (FullSplit.finished space base) := by
  let read : MemoryRegisters twoFieldLanguage fullSplitProfile :=
    {FullSplit.released space base with initialized := [], virtualValues := []}
  let stored : MemoryRegisters twoFieldLanguage fullSplitProfile :=
    {FullSplit.finished space base with instruction := 5}
  with_unfolding_all
    refine ⟨rfl, ⟨_, _, rfl, rfl, [.scalar (.int .u8 17), .scalar (.int .u8 25)], read,
      [], .scalar (.int .u8 42), [], Memory.operationStore read false, stored,
      rfl, rfl, rfl, ⟨.inr ⟨rfl, rfl, rfl⟩, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩, [], rfl⟩
  apply Memory.WriteParams.cons (started := {read with live := [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨4⟩]})
  · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
  · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
  · exact .nil _

set_option maxRecDepth 4096 in
private theorem fullSplit_result (project : Project) (space : AddrSpace) (base : Nat) :
    fullSplitExec.result (fullSplitSSA project) (FullSplit.finished space base)
      (.returned 42 ByteArray.empty) := by
  with_unfolding_all rfl

private theorem fullSplit_normal (project : Project) {s q : MemoryRegisters twoFieldLanguage fullSplitProfile}
    (forward : fullSplitExec.step (fullSplitSSA project) s q) (done : q.resourceExhausted = false) :
    ((fullSplitSSA project).regView (language := twoFieldLanguage)).StepOutcome s q false := by
  have raw := SSA.execution_step_iff.mp forward
  unfold RegView.Step at raw
  split at raw
  · exact raw.elim
  · rw [ite_eq_right (by simp [done])] at raw
    exact raw

set_option maxRecDepth 4096 in
private theorem fullSplit_constructOnly (project : Project) (space : AddrSpace) (base : Nat)
    {next : MemoryRegisters twoFieldLanguage fullSplitProfile}
    (tick : ((fullSplitSSA project).regView (language := twoFieldLanguage)).StepOutcome
      (FullSplit.allocated space base) next false) :
    next = FullSplit.constructed space base := by
  have forward := fullSplit_normal project (fullSplit_construct project space base) rfl
  let expected := (RegView.bodyAt (language := twoFieldLanguage) (fullSplitSSA project).regView
    Exec.Demo.mainF ⟨0⟩).getD []
  obtain ⟨body, _, fetched, _, step⟩ := tick
  obtain ⟨body', _, fetched', _, step'⟩ := forward
  have same : some expected = some body := by with_unfolding_all exact fetched
  have same' : some expected = some body' := by with_unfolding_all exact fetched'
  cases Option.some.inj same
  cases Option.some.inj same'
  obtain ⟨values, afterReads, operands, result, effects, changed, stored, read, _, addr, op, _, params, rfl⟩ := step
  obtain ⟨values', afterReads', operands', result', effects', changed', stored', read', _, addr', op', _, params', done⟩ := step'
  have values_eq : some ([], FullSplit.allocated space base) = some (values, afterReads) := read
  have values_eq' : some ([], FullSplit.allocated space base) = some (values', afterReads') := read'
  cases values_eq
  cases values_eq'
  obtain ⟨⟨_, _, rfl⟩ | ⟨_, wrong, _⟩, _, rfl, rfl⟩ := op
  · obtain ⟨⟨_, _, rfl⟩ | ⟨_, wrong, _⟩, _, rfl, rfl⟩ := op'
    · simp only [Bool.false_or, ↓reduceIte] at params params'
      obtain ⟨_, rfl⟩ := Memory.SSARenaming.virtualParamOutcome_unique (fun row member => by
        cases List.mem_singleton.mp member
        with_unfolding_all rfl) params' params
      exact done.symm
    · cases wrong
  · cases wrong

set_option maxRecDepth 4096 in
private theorem fullSplit_bindOnly (project : Project) (space : AddrSpace) (base : Nat)
    {next : MemoryRegisters twoFieldLanguage fullSplitProfile}
    (tick : ((fullSplitSSA project).regView (language := twoFieldLanguage)).StepOutcome
      (FullSplit.constructed space base) next false) :
    next = FullSplit.bound space base := by
  have forward := fullSplit_normal project (fullSplit_bind project space base) rfl
  let expected := (RegView.bodyAt (language := twoFieldLanguage) (fullSplitSSA project).regView
    Exec.Demo.mainF ⟨0⟩).getD []
  obtain ⟨body, _, fetched, _, step⟩ := tick
  obtain ⟨body', _, fetched', _, step'⟩ := forward
  have same : some expected = some body := by with_unfolding_all exact fetched
  have same' : some expected = some body' := by with_unfolding_all exact fetched'
  cases Option.some.inj same
  cases Option.some.inj same'
  obtain ⟨value, afterRead, stored, read, writes, rfl⟩ := step
  obtain ⟨value', afterRead', stored', read', writes', done⟩ := step'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (read.symm.trans read'))
  cases Option.some.inj (writes.2.2.1.symm.trans writes'.2.2.1)
  exact done.symm

set_option maxRecDepth 4096 in
private theorem fullSplit_readAggregate (project : Project) (space : AddrSpace) (base : Nat) :
    ((fullSplitSSA project).regView (language := twoFieldLanguage)).metaView.readValue
      (FullSplit.bound space base) (.move storePlace) =
      some (.other (), {FullSplit.bound space base with initialized := []}) := by
  have value : ((fullSplitSSA project).regView (language := twoFieldLanguage)).metaView.loadValue
      (FullSplit.bound space base) storePlace = some (.other ()) := by
    with_unfolding_all
      change (do
        let bytes ← (FullSplit.bound space base).bytes.load fullSplitProfile.memoryTarget
          (backingRange space base).ptr 1 1
        let value ← twoFieldLanguage.decodeOther fullSplitProfile.memoryTarget () bytes
        pure (CoreValue.other value)) = _
    rw [fullSplit_loaded]
    rfl
  simp only [Memory.readValue, value]
  with_unfolding_all rfl

set_option maxRecDepth 4096 in
private theorem fullSplit_moveFieldsOnly (project : Project) (space : AddrSpace) (base : Nat)
    {next : MemoryRegisters twoFieldLanguage fullSplitProfile}
    (tick : ((fullSplitSSA project).regView (language := twoFieldLanguage)).StepOutcome
      (FullSplit.bound space base) next false) :
    next = FullSplit.split space base := by
  have forward := fullSplit_normal project (fullSplit_moveFields project space base) rfl
  let expected := (RegView.bodyAt (language := twoFieldLanguage) (fullSplitSSA project).regView
    Exec.Demo.mainF ⟨0⟩).getD []
  obtain ⟨body, _, fetched, _, step⟩ := tick
  obtain ⟨body', _, fetched', _, step'⟩ := forward
  have same : some expected = some body := by with_unfolding_all exact fetched
  have same' : some expected = some body' := by with_unfolding_all exact fetched'
  cases Option.some.inj same
  cases Option.some.inj same'
  obtain ⟨value, afterRead, fields, stored, read, _, picked, params, rfl⟩ := step
  obtain ⟨value', afterRead', fields', stored', read', _, picked', params', done⟩ := step'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (read.symm.trans read'))
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (read.symm.trans (fullSplit_readAggregate project space base)))
  cases Option.some.inj (picked.symm.trans picked')
  obtain ⟨_, rfl⟩ := Memory.SSARenaming.virtualParamOutcome_unique
    (fun row member => by
      rcases List.mem_cons.mp member with rfl | member
      · with_unfolding_all rfl
      rcases List.mem_cons.mp member with rfl | member
      · with_unfolding_all rfl
      cases member) params' params
  exact done.symm

set_option maxRecDepth 4096 in
private theorem fullSplit_releaseOnly (project : Project) (space : AddrSpace) (base : Nat)
    {next : MemoryRegisters twoFieldLanguage fullSplitProfile}
    (tick : ((fullSplitSSA project).regView (language := twoFieldLanguage)).StepOutcome
      (FullSplit.split space base) next false) :
    next = FullSplit.released space base := by
  have forward := fullSplit_normal project (fullSplit_release project space base) rfl
  let expected := (RegView.bodyAt (language := twoFieldLanguage) (fullSplitSSA project).regView
    Exec.Demo.mainF ⟨0⟩).getD []
  obtain ⟨body, _, fetched, _, step⟩ := tick
  obtain ⟨body', _, fetched', _, step'⟩ := forward
  have same : some expected = some body := by with_unfolding_all exact fetched
  have same' : some expected = some body' := by with_unfolding_all exact fetched'
  cases Option.some.inj same
  cases Option.some.inj same'
  obtain ⟨ended, ⟨_, ends⟩, rfl⟩ := step
  obtain ⟨ended', ⟨_, ends'⟩, done⟩ := step'
  have layout : some (⟨1, 1, .nil⟩ : Layout) =
      ((fullSplitSSA project).regView (language := twoFieldLanguage)).metaView.layoutAt (language := twoFieldLanguage) (FullSplit.split space base).frame storeRoot := by
    with_unfolding_all rfl
  have materialized : some StorageClass.materialized =
      ((fullSplitSSA project).regView (language := twoFieldLanguage)).metaView.classAt (language := twoFieldLanguage) (FullSplit.split space base).frame storeRoot := by
    with_unfolding_all rfl
  rcases ends with ⟨virtual, _⟩ | ⟨_, ⟨_, found, zero, _⟩ | ⟨range, block, bytes, look, prov, free, rfl⟩⟩
  · cases materialized.trans virtual
  · cases layout.trans found
    cases zero
  rcases ends' with ⟨virtual, _⟩ | ⟨_, ⟨_, found, zero, _⟩ | ⟨range', block', bytes', look', prov', free', rfl⟩⟩
  · cases materialized.trans virtual
  · cases layout.trans found
    cases zero
  cases look.symm.trans look'
  cases prov.symm.trans prov'
  cases free.symm.trans free'
  exact done.symm

private theorem twoField_operation_unique {env opcode types ty values target addresses before
    result effects after result' effects' after'}
    (left : twoFieldLanguage.operation env opcode types ty values target addresses before result effects after)
    (right : twoFieldLanguage.operation env opcode types ty values target addresses before
      result' effects' after') :
    result = result' ∧ effects = effects' ∧ after = after' := by
  obtain ⟨chosen, _, rfl, rfl⟩ := left
  obtain ⟨chosen', _, rfl, rfl⟩ := right
  refine ⟨?_, rfl, rfl⟩
  rcases chosen with ⟨_, values, rfl⟩ | ⟨_, values, rfl⟩ <;>
    rcases chosen' with ⟨_, values', rfl⟩ | ⟨_, values', rfl⟩
  all_goals first | rfl | (rw [values] at values'; cases values')

set_option maxRecDepth 4096 in
private theorem fullSplit_addOnly (project : Project) (space : AddrSpace) (base : Nat)
    {next : MemoryRegisters twoFieldLanguage fullSplitProfile}
    (tick : ((fullSplitSSA project).regView (language := twoFieldLanguage)).StepOutcome
      (FullSplit.released space base) next false) :
    next = FullSplit.finished space base := by
  have forward := fullSplit_normal project (fullSplit_add project space base) rfl
  let expected := (RegView.bodyAt (language := twoFieldLanguage) (fullSplitSSA project).regView
    Exec.Demo.mainF ⟨0⟩).getD []
  obtain ⟨body, _, fetched, _, step⟩ := tick
  obtain ⟨body', _, fetched', _, step'⟩ := forward
  have same : some expected = some body := by with_unfolding_all exact fetched
  have same' : some expected = some body' := by with_unfolding_all exact fetched'
  cases Option.some.inj same
  cases Option.some.inj same'
  obtain ⟨values, afterReads, operands, result, effects, changed, stored, read, _, addr, op, _, params, rfl⟩ := step
  obtain ⟨values', afterReads', operands', result', effects', changed', stored', read', _, addr', op', _, params', done⟩ := step'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (read.symm.trans read'))
  have known : some ([CoreValue.scalar (.int .u8 17), .scalar (.int .u8 25)],
      {FullSplit.released space base with initialized := [], virtualValues := []}) = some (values, afterReads) := by
    rw [← read]
    with_unfolding_all rfl
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj known)
  cases Option.some.inj (addr.symm.trans addr')
  obtain ⟨rfl, rfl, rfl⟩ := twoField_operation_unique op op'
  obtain ⟨_, _, _, rfl⟩ := op
  simp only [Bool.false_or, ↓reduceIte] at params params'
  obtain ⟨_, rfl⟩ := Memory.SSARenaming.virtualParamOutcome_unique (fun row member => by
    cases List.mem_singleton.mp member
    with_unfolding_all rfl) params' params
  exact done.symm

set_option maxRecDepth 4096 in
private theorem fullSplit_finishedStops (project : Project) (space : AddrSpace) (base : Nat)
    {next : MemoryRegisters twoFieldLanguage fullSplitProfile} {exhausting : Bool}
    (tick : ((fullSplitSSA project).regView (language := twoFieldLanguage)).StepOutcome
      (FullSplit.finished space base) next exhausting) : False := by
  let expected := (RegView.bodyAt (language := twoFieldLanguage) (fullSplitSSA project).regView
    Exec.Demo.mainF ⟨0⟩).getD []
  obtain ⟨body, _, fetched, found, step⟩ := tick
  have same : some expected = some body := by with_unfolding_all exact fetched
  cases Option.some.inj same
  have block : ((fullSplitSSA project).regView (language := twoFieldLanguage)).metaView.blockAt (language := twoFieldLanguage) (FullSplit.finished space base) =
      some ⟨⟨0⟩, [], [], .ret (some ⟨(), .move (fieldRegister 3)⟩), []⟩ := by
    with_unfolding_all rfl
  cases Option.some.inj (found.symm.trans block)
  obtain ⟨_, caller, rest, _, _, _, callers, _⟩ := step
  cases callers

set_option maxRecDepth 4096 in
private theorem fullSplit_allocateOnly (project : Project)
    {next : MemoryRegisters twoFieldLanguage fullSplitProfile}
    (tick : ((fullSplitSSA project).regView (language := twoFieldLanguage)).StepOutcome
      FullSplit.start next false) :
    ∃ space base, backingFits space base ∧ next = FullSplit.allocated space base := by
  let expected := (RegView.bodyAt (language := twoFieldLanguage) (fullSplitSSA project).regView
    Exec.Demo.mainF ⟨0⟩).getD []
  obtain ⟨body, _, fetched, _, step⟩ := tick
  have same : some expected = some body := by with_unfolding_all exact fetched
  cases Option.some.inj same
  obtain ⟨started, begins, rfl⟩ := step
  have layout : some (⟨1, 1, .nil⟩ : Layout) =
      ((fullSplitSSA project).regView (language := twoFieldLanguage)).metaView.layoutAt (language := twoFieldLanguage) FullSplit.start.frame storeRoot := by
    with_unfolding_all rfl
  have materialized : some StorageClass.materialized =
      ((fullSplitSSA project).regView (language := twoFieldLanguage)).metaView.classAt (language := twoFieldLanguage) FullSplit.start.frame storeRoot := by
    with_unfolding_all rfl
  rcases begins.2 with ⟨virtual, _⟩ | ⟨_, _, found, zero | allocated⟩
  · cases materialized.trans virtual
  · cases layout.trans found
    cases zero.1
  · cases layout.trans found
    obtain ⟨_, space, base, id, bytes, alloc, rfl⟩ := allocated
    have result : Mem.Memory.empty.alloc fullSplitProfile.memoryTarget space base 1 1 = .ok (id, bytes) := alloc
    unfold Mem.Memory.alloc at result
    dsimp only at result
    split at result
    · rename_i fits
      cases result
      exact ⟨space, base, fits, rfl⟩
    · contradiction

namespace FullSplit

/-- The stages of a `fullSplitSSA` run, indexed by the allocator's choice. -/
inductive Stage where
  | start
  | allocated (space : AddrSpace) (base : Nat)
  | constructed (space : AddrSpace) (base : Nat)
  | bound (space : AddrSpace) (base : Nat)
  | split (space : AddrSpace) (base : Nat)
  | released (space : AddrSpace) (base : Nat)
  | finished (space : AddrSpace) (base : Nat)

def Stage.state : Stage → MemoryRegisters twoFieldLanguage fullSplitProfile
  | .start => FullSplit.start
  | .allocated space base => FullSplit.allocated space base
  | .constructed space base => FullSplit.constructed space base
  | .bound space base => FullSplit.bound space base
  | .split space base => FullSplit.split space base
  | .released space base => FullSplit.released space base
  | .finished space base => FullSplit.finished space base

/-- A stage's state, or the state its exhausting step aborts into. -/
def phase : Stage × Bool → MemoryRegisters twoFieldLanguage fullSplitProfile
  | (stage, false) => stage.state
  | (stage, true) => {stage.state with resourceExhausted := true}

end FullSplit

private theorem fullSplit_stageLive (stage : FullSplit.Stage) :
    stage.state.resourceExhausted = false := by
  cases stage <;> rfl

private theorem fullSplit_stageNext (project : Project) (stage : FullSplit.Stage)
    {next : MemoryRegisters twoFieldLanguage fullSplitProfile}
    (tick : ((fullSplitSSA project).regView (language := twoFieldLanguage)).StepOutcome
      stage.state next false) :
    ∃ stage' : FullSplit.Stage, stage'.state = next := by
  cases stage with
  | start =>
    obtain ⟨space, base, _, rfl⟩ := fullSplit_allocateOnly project tick
    exact ⟨.allocated space base, rfl⟩
  | allocated space base => exact ⟨.constructed space base, (fullSplit_constructOnly project space base tick).symm⟩
  | constructed space base => exact ⟨.bound space base, (fullSplit_bindOnly project space base tick).symm⟩
  | bound space base => exact ⟨.split space base, (fullSplit_moveFieldsOnly project space base tick).symm⟩
  | split space base => exact ⟨.released space base, (fullSplit_releaseOnly project space base tick).symm⟩
  | released space base => exact ⟨.finished space base, (fullSplit_addOnly project space base tick).symm⟩
  | finished space base => exact (fullSplit_finishedStops project space base tick).elim

private theorem fullSplit_closed (project : Project) (p : FullSplit.Stage × Bool)
    (next : MemoryRegisters twoFieldLanguage fullSplitProfile)
    (step : fullSplitExec.step (fullSplitSSA project) (FullSplit.phase p) next) :
    ∃ q, FullSplit.phase q = next := by
  have raw := SSA.execution_step_iff.mp step
  unfold RegView.Step at raw
  obtain ⟨stage, exhausted⟩ := p
  cases exhausted with
  | true =>
    have dead : (FullSplit.phase (stage, true)).resourceExhausted = true := rfl
    rw [dead] at raw
    exact raw.elim
  | false =>
    have live : (FullSplit.phase (stage, false)).resourceExhausted = false := fullSplit_stageLive stage
    rw [live] at raw
    simp only [Bool.false_eq_true, ↓reduceIte] at raw
    split at raw
    · exact ⟨(stage, true), raw.1.symm⟩
    · obtain ⟨stage', rfl⟩ := fullSplit_stageNext project stage raw
      exact ⟨(stage', false), rfl⟩

private theorem fullSplit_progress (project : Project) (p : FullSplit.Stage × Bool) :
    (∃ next, fullSplitExec.step (fullSplitSSA project) (FullSplit.phase p) next) ∨
      ∃ o, fullSplitExec.result (fullSplitSSA project) (FullSplit.phase p) o := by
  obtain ⟨stage, exhausted⟩ := p
  cases exhausted with
  | true => exact .inr ⟨.resourceExhausted, by cases stage <;> with_unfolding_all rfl⟩
  | false =>
    cases stage with
    | start => exact .inl ⟨_, fullSplit_allocate project ⟨0⟩ 1 (by unfold backingFits; decide)⟩
    | allocated space base => exact .inl ⟨_, fullSplit_construct project space base⟩
    | constructed space base => exact .inl ⟨_, fullSplit_bind project space base⟩
    | bound space base => exact .inl ⟨_, fullSplit_moveFields project space base⟩
    | split space base => exact .inl ⟨_, fullSplit_release project space base⟩
    | released space base => exact .inl ⟨_, fullSplit_add project space base⟩
    | finished space base => exact .inr ⟨_, fullSplit_result project space base⟩

/-- Every reachable state of `fullSplitSSA`, for every legal allocation and with every
exhausting abort, steps or has a result. -/
private theorem fullSplitSafe (project : Project) : ProgramSafe fullSplitExec (fullSplitSSA project) := by
  intro state stuck
  obtain ⟨p, rfl⟩ := reachedPhase fullSplitExec (fullSplitSSA project) FullSplit.phase (.start, false)
    (fun s initial => by
      rw [SSA.execution_initial_iff.mp initial]
      with_unfolding_all rfl)
    (fullSplit_closed project) stuck.1
  rcases fullSplit_progress project p with ⟨next, step⟩ | ⟨o, result⟩
  · exact stuck.2.1 next step
  · exact stuck.2.2 o result

/-! ### The BIR that drops the second binding

`fullSplitBIR project true` runs the same allocation, construction and store as the SSA program,
then stops at the destructure that omits a linear field. -/

private abbrev droppedExec := BIR.Execution (language := twoFieldLanguage)
  (lang := testLowering) (profile := fullSplitProfile)

set_option maxRecDepth 4096 in
private theorem dropped_allocate (project : Project) :
    droppedExec.step (fullSplitBIR project true) FullSplit.start (FullSplit.allocated ⟨0⟩ 1) := by
  with_unfolding_all
    refine ⟨rfl, ⟨_, _, rfl, rfl, {FullSplit.allocated ⟨0⟩ 1 with instruction := 0},
      ⟨nofun, Or.inr ⟨rfl, ⟨1, 1, .nil⟩, rfl, Or.inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩, rfl⟩, [], rfl⟩

set_option maxRecDepth 4096 in
private theorem dropped_construct (project : Project) :
    droppedExec.step (fullSplitBIR project true) (FullSplit.allocated ⟨0⟩ 1)
      (FullSplit.constructed ⟨0⟩ 1) := by
  with_unfolding_all
    refine ⟨rfl, ⟨_, _, rfl, rfl, [], FullSplit.allocated ⟨0⟩ 1, [], .other (), [], _,
      {FullSplit.constructed ⟨0⟩ 1 with instruction := 1},
      rfl, rfl, rfl, ⟨.inl ⟨rfl, rfl, rfl⟩, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩, [], rfl⟩
  apply Memory.WriteParams.cons (started := {FullSplit.allocated ⟨0⟩ 1 with live := [⟨4⟩, storeRoot]})
  · with_unfolding_all exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
  · with_unfolding_all exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
  · exact .nil _

set_option maxRecDepth 4096 in
private theorem dropped_bind (project : Project) :
    droppedExec.step (fullSplitBIR project true) (FullSplit.constructed ⟨0⟩ 1)
      (FullSplit.bound ⟨0⟩ 1) := by
  with_unfolding_all
    refine ⟨rfl, ⟨_, _, rfl, rfl, .other (), {FullSplit.constructed ⟨0⟩ 1 with initialized := [], virtualValues := []},
      {FullSplit.bound ⟨0⟩ 1 with instruction := 2}, rfl, ?_, rfl⟩, [], rfl⟩
    refine ⟨⟨rfl, nofun⟩, fun _ => ⟨⟨1, 1, .nil⟩, rfl, ⟨nofun, nofun⟩⟩, rfl, rfl, ?_⟩
    intro _
    refine Or.inr ⟨backingRange ⟨0⟩ 1, [(0, [.init 42 none])], rfl, rfl,
      fun _ => ⟨0, [.init 42 none], List.mem_singleton_self _, nofun⟩, ?_⟩
    intro offset bytes member
    cases List.mem_singleton.mp member
    exact ⟨by decide, by simp, rfl⟩

set_option maxRecDepth 4096 in
private theorem dropped_stops (project : Project)
    {next : MemoryRegisters twoFieldLanguage fullSplitProfile} {exhausting : Bool}
    (tick : ((fullSplitBIR project true).regView (language := twoFieldLanguage)).StepOutcome
      (FullSplit.bound ⟨0⟩ 1) next exhausting) : False := by
  let expected := (RegView.bodyAt (language := twoFieldLanguage) (fullSplitBIR project true).regView
    Exec.Demo.mainF ⟨0⟩).getD []
  obtain ⟨body, _, fetched, _, step⟩ := tick
  have same : some expected = some body := by with_unfolding_all exact fetched
  cases Option.some.inj same
  obtain ⟨_, _, _, _, _, shape, _, _, _⟩ := step
  obtain ⟨_, fields, active, _, omitted⟩ := shape
  have same : some [splitField, secondSplitField] = some fields := active
  cases same
  obtain ⟨_, _, copy⟩ := omitted secondSplitField
    (List.mem_cons_of_mem _ (List.mem_cons_self ..)) (by decide)
  exact Bool.noConfusion copy

set_option maxRecDepth 4096 in
private theorem dropped_stuck (project : Project) :
    droppedExec.stuck (fullSplitBIR project true) (FullSplit.bound ⟨0⟩ 1) := by
  refine ⟨⟨FullSplit.start, by with_unfolding_all rfl,
    .cons (dropped_allocate project) (.cons (dropped_construct project) (.cons (dropped_bind project) (.nil _)))⟩,
    ?_, ?_⟩
  · intro next step
    have raw := BIR.execution_step_iff.mp step
    unfold RegView.Step at raw
    have live : (FullSplit.bound ⟨0⟩ 1 : MemoryRegisters twoFieldLanguage fullSplitProfile).resourceExhausted = false := rfl
    rw [live] at raw
    simp only [Bool.false_eq_true, ↓reduceIte] at raw
    split at raw
    · obtain ⟨_, _, out⟩ := raw
      exact dropped_stops project out
    · exact dropped_stops project raw
  · intro o observed
    have none : ((fullSplitBIR project true).regView (language := twoFieldLanguage)).hostedResult
        (FullSplit.bound ⟨0⟩ 1) = none := by
      with_unfolding_all rfl
    have wrong := (BIR.execution_result_iff.mp observed).symm.trans none
    cases wrong

-- The carrier that drops the second binding meets every static clause, and
-- `BIR.PreservesProgram` refuses it: the safe SSA program returns 42, while this
-- BIR reaches the destructure that omits a linear field and stops there.
set_option maxRecDepth 4096 in
private theorem dropped_refused (project : Project) :
    let ssa := fullSplitSSA project
    let bir := fullSplitBIR project true
    (bir.project = ssa.project ∧ bir.TrapSlotsWF ∧ bir.TrapsMatch ssa ∧ PreservesOrigins ssa.origins bir.origins ∧
      bir.frameSlots ≤ fullSplitProfile.maxBIRSlots ∧ BIR.EntryMatches (language := twoFieldLanguage) ssa bir) ∧
    ¬ BuildsBIR (language := twoFieldLanguage) ssa bir := by
  have origins : (fullSplitBIR project true).origins = (fullSplitSSA project).origins := by
    with_unfolding_all rfl
  refine ⟨⟨rfl, ?_, ?_, ⟨fun _ member => by rwa [origins] at member, fun _ member => by rwa [origins]⟩,
    Nat.le_of_ble_eq_true (by with_unfolding_all rfl), ⟨rfl, rfl⟩⟩, ?_⟩
  · intro fn member block included slot trap
    cases List.mem_singleton.mp member
    cases List.mem_singleton.mp included
    cases trap
  · intro fn member block included kind origin trap
    cases List.mem_singleton.mp member
    cases List.mem_singleton.mp included
    cases trap
  · intro builds
    exact (builds.refines (fullSplitSafe project)).2.2 _ (dropped_stuck project)

/-- The targeted edit: every destructure keeps only its first binding. -/
private def dropSecondBinding : SSAOp testLowering → SSAOp testLowering
  | .located origin (.destructure src bindings) => .located origin (.destructure src (bindings.take 1))
  | op => op

private def dropSecondBindings (bir : BIR testLowering fullSplitProfile) : BIR testLowering fullSplitProfile :=
  {bir with functions := List.map (fun row => (row.1, row.2.1,
    {row.2.2 with blocks := row.2.2.blocks.map fun block =>
      {block with body := block.body.map dropSecondBinding}})) bir.functions}

/-- `BIR.PreservesProgram` alone refuses the registered builder's output for `fullSplitSSA` once
its destructure drops the second binding: the edited output is `fullSplitBIR project true`. -/
example (project : Project) :
    let ssa := fullSplitSSA project
    ∃ output, Concrete.BIR.Build.build ssa = .ok output ∧
      BuildsBIR (language := twoFieldLanguage) ssa output ∧
      let bir := dropSecondBindings output
      (bir.project = ssa.project ∧ bir.TrapSlotsWF ∧ bir.TrapsMatch ssa ∧ PreservesOrigins ssa.origins bir.origins ∧
        bir.frameSlots ≤ fullSplitProfile.maxBIRSlots ∧ BIR.EntryMatches (language := twoFieldLanguage) ssa bir) ∧
      ¬ BuildsBIR (language := twoFieldLanguage) ssa bir := by
  have edited : dropSecondBindings (fullSplitBIR project) = fullSplitBIR project true := by
    with_unfolding_all rfl
  refine ⟨_, fullSplitBuilt project, Concrete.BIR.Build.build_buildsBIR (fullSplitBuilt project), ?_⟩
  rw [edited]
  exact dropped_refused project

private def returnSSA (project : Project) : SSA testLowering testProfile :=
  let block : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨(), .literal ⟨[0]⟩⟩), []⟩
  ⟨project, Exec.Demo.mainF, [], [(Exec.Demo.mainF, [], ⟨⟨0⟩, #[block]⟩)], [], [], []⟩

-- The substituted project leaves the reached behavior and all the old
-- handoff checks unchanged. The project equality rejects it on this edge.
set_option maxRecDepth 4096 in
example (original forged : Project) (different : forged ≠ original) :
    let ssa := returnSSA original
    let bir := birReturn forged false
    (bir.TrapSlotsWF ∧ bir.TrapsMatch ssa ∧ PreservesOrigins ssa.origins bir.origins ∧
      bir.frameSlots ≤ testProfile.maxBIRSlots ∧ BIR.EntryMatches (language := testLanguage) ssa bir ∧
      BIR.PreservesProgram (language := testLanguage) ssa bir) ∧
    ¬ BuildsBIR (language := testLanguage) ssa bir := by
  refine ⟨⟨?_, ?_, ?_, (by decide : 0 ≤ 3), ⟨rfl, rfl⟩, ?_⟩, ?_⟩
  · intro fn member block included index trap
    cases List.mem_singleton.mp member
    cases List.mem_singleton.mp included
    cases trap
  · intro fn member block included kind origin trap
    cases List.mem_singleton.mp member
    cases List.mem_singleton.mp included
    cases trap
  · exact ⟨nofun, nofun⟩
  · refine stationaryRefines _ _ _ _ storeInitial storeInitial
      (.returned 0 ByteArray.empty) (.returned 0 ByteArray.empty)
      (fun _ => by with_unfolding_all rfl) (fun _ => by with_unfolding_all rfl) ?_ ?_ ?_ ?_ ?_
    all_goals first
      | (intro o; with_unfolding_all exact ⟨fun h => (Option.some.inj h).symm, fun h => congrArg some h.symm⟩)
      | with_unfolding_all rfl
  · exact fun built => different built.1

/-! `BIR.EntryMatches` keeps only the designated entry and the declarations (the 2026-12-04
reseal). The controls below share the SSA program `returnSSA`, whose entry returns 0, and the
registered builder's output for it, `birReturn project false` (`returnBuilt`). -/

set_option maxRecDepth 4096 in
private theorem returnBuilt (project : Project) :
    Concrete.BIR.Build.build (returnSSA project) = .ok (birReturn project false) := by
  with_unfolding_all rfl

/-- A block that no edge reaches. -/
private def unreachableBlock : Block (Sigma (SSAValue Unit)) (SSAOp testLowering)
    (BIRTerm (Sigma (SSARead Unit testLowering.literal)) (SSARead Unit testLowering.literal ())) :=
  ⟨⟨1⟩, [], [], .ret (some ⟨(), .literal ⟨[7]⟩⟩), []⟩

/-- The targeted mutation: every graph gains `unreachableBlock`. -/
private def padGraphs (bir : BIR testLowering testProfile) : BIR testLowering testProfile :=
  {bir with functions := List.map (fun row => (row.1, row.2.1,
    {row.2.2 with blocks := row.2.2.blocks.push unreachableBlock})) bir.functions}

private theorem padGraphs_member {bir : BIR testLowering testProfile} {fn}
    (member : fn ∈ (padGraphs bir).functions) {block} (included : block ∈ fn.2.2.blocks.toList) :
    ∃ row ∈ bir.functions, fn.1 = row.1 ∧ (block ∈ row.2.2.blocks.toList ∨ block = unreachableBlock) := by
  obtain ⟨row, inRow, rfl⟩ := List.mem_map.mp member
  simp only [Array.toList_push, List.mem_append, List.mem_singleton] at included
  exact ⟨row, inRow, rfl, included⟩

/-- The added block ends in a return, so it names no trap slot. -/
private theorem padGraphs_trapSlotsWF {bir : BIR testLowering testProfile} (wf : bir.TrapSlotsWF) :
    (padGraphs bir).TrapSlotsWF := by
  intro fn member block included slot trap
  obtain ⟨row, inRow, _, old | rfl⟩ := padGraphs_member member included
  · exact wf row inRow block old slot trap
  · cases trap

/-- Every block of the unpadded graph remains, with its trap slot and the same table. -/
private theorem padGraphs_trapsMatch {ssa : SSA testLowering testProfile} {bir : BIR testLowering testProfile}
    (matched : bir.TrapsMatch ssa) : (padGraphs bir).TrapsMatch ssa := by
  intro fn member block included kind origin trap
  obtain ⟨after, inAfter, sameFn, next, inNext, sameId, rest⟩ :=
    matched fn member block included kind origin trap
  refine ⟨_, List.mem_map.mpr ⟨after, inAfter, rfl⟩, sameFn, next, ?_, sameId, rest⟩
  simp only [Array.toList_push, List.mem_append, List.mem_singleton]
  exact .inl inNext

set_option maxRecDepth 4096 in
private theorem builtInitial (project : Project) (x : MemoryRegisters testLanguage testProfile) :
    birExecution.initial (birReturn project false) x ↔ x = storeInitial := by
  with_unfolding_all rfl

set_option maxRecDepth 4096 in
private theorem builtResult (project : Project) :
    birExecution.result (birReturn project false) storeInitial (.returned 0 ByteArray.empty) := by
  with_unfolding_all rfl

set_option maxRecDepth 4096 in
private theorem paddedInitial (project : Project) (x : MemoryRegisters testLanguage testProfile) :
    birExecution.initial (padGraphs (birReturn project false)) x ↔ x = storeInitial := by
  with_unfolding_all rfl

set_option maxRecDepth 4096 in
private theorem paddedResult (project : Project) :
    birExecution.result (padGraphs (birReturn project false)) storeInitial (.returned 0 ByteArray.empty) := by
  with_unfolding_all rfl

set_option maxRecDepth 4096 in
private theorem paddedTrace (project : Project) :
    birExecution.trace (birReturn project false) storeInitial =
      birExecution.trace (padGraphs (birReturn project false)) storeInitial := by
  have source : birExecution.trace (birReturn project false) storeInitial = [] := by
    with_unfolding_all rfl
  have target : birExecution.trace (padGraphs (birReturn project false)) storeInitial = [] := by
    with_unfolding_all rfl
  rw [source, target]

/-- The padded builder output observes what the builder output observes: both return 0 from
the entry state, and the added block is never reached. -/
private theorem paddingRefines (project : Project) :
    BehaviorRefinement birExecution birExecution birExecution.result birExecution.result
      (birReturn project false) (padGraphs (birReturn project false)) :=
  stationaryRefines _ _ _ _ storeInitial storeInitial
    (.returned 0 ByteArray.empty) (.returned 0 ByteArray.empty)
    (builtInitial project) (paddedInitial project) (builtResult project) (paddedResult project)
    (builtResult project)
    (fun _ => ⟨fun h => (Option.some.inj ((paddedResult project).symm.trans h)).symm,
      fun h => h ▸ paddedResult project⟩)
    (paddedTrace project)

/-- The shape clauses dropped from `BIR.EntryMatches`: identical decoded entry graph and body. -/
private def EntryGraphIdentical (ssa : SSA testLowering testProfile) (bir : BIR testLowering testProfile) : Prop :=
  (ssa.regView (language := testLanguage)).metaView.graphAt (language := testLanguage) ssa.entry =
    (bir.regView (language := testLanguage)).metaView.graphAt (language := testLanguage) bir.entry ∧
  AList.lookup (ssa.regView (language := testLanguage)).bodies ssa.entry =
    AList.lookup (bir.regView (language := testLanguage)).bodies bir.entry

set_option maxRecDepth 4096 in
private theorem paddedShapeDiffers (project : Project) :
    ¬ EntryGraphIdentical (returnSSA project) (padGraphs (birReturn project false)) := by
  rintro ⟨graphs, _⟩
  have sizes := congrArg (fun graph => graph.map (·.blocks.size)) graphs
  have wrong : some 1 = some 2 := by with_unfolding_all exact sizes
  cases wrong

set_option maxRecDepth 4096 in
/-- Positive control: the registered builder's output with an unreachable block added. The
builder's `BuildsBIR` evidence carries over: the mutation keeps the project, entry, declarations
and origins, names no trap slot and adds no frame slot, and it refines the builder's output
(`paddingRefines`), so `BIR.PreservesProgram` composes. The identical-entry-graph clause would
refuse it. -/
example (project : Project) :
    BuildsBIR (language := testLanguage) (returnSSA project) (padGraphs (birReturn project false)) ∧
    ¬ EntryGraphIdentical (returnSSA project) (padGraphs (birReturn project false)) := by
  obtain ⟨sameProject, slots, traps, origins, _, entry, refines⟩ :=
    Concrete.BIR.Build.build_buildsBIR (language := testLanguage) (returnBuilt project)
  have sameOrigins : (padGraphs (birReturn project false)).origins = (birReturn project false).origins := by
    with_unfolding_all rfl
  have sameSlots : (padGraphs (birReturn project false)).frameSlots = (birReturn project false).frameSlots := by
    with_unfolding_all rfl
  refine ⟨⟨sameProject, padGraphs_trapSlotsWF slots, padGraphs_trapsMatch traps, sameOrigins ▸ origins,
    sameSlots ▸ ‹_›, entry, behaviorTrans refines (paddingRefines project)⟩, paddedShapeDiffers project⟩

set_option maxRecDepth 4096 in
/-- The builder's output with the returned literal changed from 0 to 42 meets every relaxed
static clause and is refused only by `BIR.PreservesProgram`. -/
private theorem fortyTwo_refused (project : Project) :
    let ssa := returnSSA project
    let bir := birReturn project true
    (bir.project = ssa.project ∧ bir.TrapSlotsWF ∧ bir.TrapsMatch ssa ∧
      PreservesOrigins ssa.origins bir.origins ∧ bir.frameSlots ≤ testProfile.maxBIRSlots ∧
      BIR.EntryMatches (language := testLanguage) ssa bir) ∧
    ¬ BuildsBIR (language := testLanguage) ssa bir := by
  refine ⟨⟨rfl, ?_, ?_, ⟨nofun, nofun⟩, (by decide : 0 ≤ 3), rfl, rfl⟩, ?_⟩
  · intro fn member block included index trap
    cases List.mem_singleton.mp member
    cases List.mem_singleton.mp included
    cases trap
  · intro fn member block included kind origin trap
    cases List.mem_singleton.mp member
    cases List.mem_singleton.mp included
    cases trap
  intro built
  have sourceResult : (SSA.Execution (language := testLanguage)).result (returnSSA project)
      storeInitial (.returned 0 ByteArray.empty) := by with_unfolding_all rfl
  have safe := stationarySafe (SSA.Execution (language := testLanguage)) (returnSSA project)
    storeInitial _ (fun _ h => by with_unfolding_all exact h) sourceResult
  obtain ⟨matched, _, _⟩ := built.refines safe
  have targetResult : birExecution.result (birReturn project true) storeInitial
      (.returned 42 ByteArray.empty) := by with_unfolding_all rfl
  obtain ⟨p, reached, result, _⟩ := matched storeInitial _
    ⟨storeInitial, by with_unfolding_all rfl, .nil _⟩ targetResult
  obtain rfl := reachableTerminal _ _ storeInitial _ (fun _ h => by with_unfolding_all exact h)
    sourceResult p reached
  have same := Option.some.inj (sourceResult.symm.trans result)
  cases same

/-- The targeted edit: every block returns the literal 42. -/
private def returnFortyTwo (bir : BIR testLowering testProfile) : BIR testLowering testProfile :=
  {bir with functions := List.map (fun row => (row.1, row.2.1,
    {row.2.2 with blocks := row.2.2.blocks.map fun block =>
      {block with ending := .ret (some ⟨(), .literal ⟨[42]⟩⟩)}})) bir.functions}

/-- Negative control: the registered builder's output for `returnSSA`, edited to return 42, meets
every relaxed static clause and is refused only by `BIR.PreservesProgram`. -/
example (project : Project) :
    let ssa := returnSSA project
    ∃ output, Concrete.BIR.Build.build ssa = .ok output ∧
      BuildsBIR (language := testLanguage) ssa output ∧
      let bir := returnFortyTwo output
      (bir.project = ssa.project ∧ bir.TrapSlotsWF ∧ bir.TrapsMatch ssa ∧
        PreservesOrigins ssa.origins bir.origins ∧ bir.frameSlots ≤ testProfile.maxBIRSlots ∧
        BIR.EntryMatches (language := testLanguage) ssa bir) ∧
      ¬ BuildsBIR (language := testLanguage) ssa bir := by
  have edited : returnFortyTwo (birReturn project false) = birReturn project true := by
    with_unfolding_all rfl
  refine ⟨_, returnBuilt project, Concrete.BIR.Build.build_buildsBIR (returnBuilt project), ?_⟩
  rw [edited]
  exact fortyTwo_refused project

end StageInterfaceControls
