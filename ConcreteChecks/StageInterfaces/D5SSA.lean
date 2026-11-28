import Concrete.Memory.Validate
import Concrete.Memory.Controls
import Concrete.SSA.Build
import ConcreteSpec.Proofs.Basics

/-! # D5 controls for the registered Memory-to-SSA edge

The positive controls run the constructor on the production MIR-to-Memory handoff.
They check the bind-and-return refinement, both observable guard outcomes, and
the discharged neighbor. The negative controls check the structural contracts and
identify two P3 outputs on which the frozen registry cannot validate any builder.
-/
namespace StageInterfaceControls.D5SSA

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Memory Concrete.Memory.Validate Concrete.SSA.Build
open Concrete.Contracts (Semantics)

private abbrev profile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096⟩
private abbrev lang := sliceLanguage slice0
private abbrev low := sliceLoweringLanguage slice0
private abbrev u8 : EarlyTy := .scalar (.int .u8)
private abbrev base : MIR low profile := bindReturnControl slice0
private abbrev mainFn := base.entry
private abbrev root : PlaceId := ⟨0⟩
private abbrev dst : Place EarlyTy u8 := ⟨root, []⟩
private abbrev memDst : MemoryPlace EarlyTy u8 := ⟨dst, .virtual⟩
private abbrev locals : LocalTypes EarlyTy := [(root, u8)]
private def origin : Origin := base.functions[0].2.2.blocks[0].body[0].origin

private def mutableMIR : MIR low profile :=
  { base with mutableLocals := [(mainFn, [root])] }

private abbrev residual : OperationCheck := ⟨0, .overflow, .residual⟩

private def nullaryMIR : MIR low profile :=
  let op : MIRInst low := .op (opcode := .arithmetic (.plain .add)) dst () .nil [residual] []
  { base with functions := [(mainFn, locals, ⟨⟨0⟩,
      #[⟨⟨0⟩, [], [⟨origin, op⟩], .ret (some ⟨u8, .copy dst⟩), []⟩]⟩)] }

private theorem handoff_of_one_u8 {mir : MIR low profile}
    (logical : (mir.logicalView (language := lang)).HandoffWF)
    (oneLocal : ∀ fn ls g, (fn, ls, g) ∈ mir.functions → ls = locals) :
    mir.HandoffWF (language := lang) := by
  refine ⟨logical, ?_⟩
  intro fn ls g member r ty loc _
  rw [oneLocal _ _ _ member] at loc
  cases List.mem_singleton.mp loc
  exact ⟨.scalar 1 1, rfl, by decide⟩

private theorem mutableMIR_wf : mutableMIR.HandoffWF (language := lang) := by
  letI := lang.typeDecidableEq
  apply handoff_of_one_u8
  · exact (checkHandoff_iff _).mp (by with_unfolding_all rfl)
  · intro fn ls g member
    cases List.mem_singleton.mp member
    rfl

private theorem nullaryMIR_wf : nullaryMIR.HandoffWF (language := lang) := by
  letI := lang.typeDecidableEq
  apply handoff_of_one_u8
  · exact (checkHandoff_iff _).mp (by with_unfolding_all rfl)
  · intro fn ls g member
    cases List.mem_singleton.mp member
    rfl

private abbrev src := Memory.Execution (language := lang) (lang := low) (profile := profile)
private abbrev tgt := SSA.Execution (language := lang) (lang := low) (profile := profile)
private abbrev ret42 : Concrete.Contracts.Observation := .returned 42 ByteArray.empty
private def start : MemoryRegisters lang profile :=
  ⟨⟨mainFn, ⟨0⟩, 0, [], [], [], [], [], [], []⟩, .empty, [], [], {}, 0, false⟩

private theorem empty_trace_of_return {A : Type} {sem : Semantics A Empty}
    {a : A} {q : sem.State} (result : sem.result a q ret42) : sem.trace a q = [] := by
  have stderr := sem.resultTrace a q ret42 result
  cases h : sem.trace a q with
  | nil => rfl
  | cons e _ =>
    rw [h] at stderr
    cases e with
    | effect event => exact nomatch event
    | stderr byte => cases stderr

/-- The actual P3 bind-and-return output promotes to a literal return. The target
starts in its terminal state. Every terminating execution matches the source's
exit 42 and empty trace, and the target cannot diverge or get stuck. -/
theorem bind_return_buildsSSA :
    ∃ mem ssa, lowerMemory base = .ok mem ∧ buildSSA mem = .ok ssa ∧
      mem.HandoffWF ∧ ssa.WF (language := lang) ∧ BuildsSSA (language := lang) mem ssa ∧
      src.observes mem ret42 ∧ tgt.observes ssa ret42 := by
  obtain ⟨mem, graph, observed⟩ := BindReturn.observes_42
  have lower : lowerMemory base = .ok mem := lowerMemory_eq_lowerGraph_of_ok graph
  have baseWF : base.HandoffWF (language := lang) := by
    letI := lang.typeDecidableEq
    apply handoff_of_one_u8 ((checkHandoff_iff _).mp (by with_unfolding_all rfl))
    intro fn ls g member
    cases List.mem_singleton.mp member
    rfl
  have wf := (lowerMemory_handoff baseWF lower).1
  let out : SSA low profile :=
    { project := base.project, entry := mainFn, signatures := base.signatures,
      functions := [(mainFn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [],
        .ret (some ⟨u8, .literal ⟨[42]⟩⟩), [origin, origin]⟩]⟩)], layouts := [(mainFn, [])] }
  have compiled : (lowerMemory base).bind buildSSA = .ok out := by with_unfolding_all rfl
  rw [lower] at compiled
  have ok : buildSSA mem = .ok out := compiled
  have initial : tgt.initial out start := by with_unfolding_all rfl
  have terminal : tgt.result out start ret42 := by with_unfolding_all rfl
  have only : ∀ q, tgt.finite out q → q = start := by
    rintro q ⟨i, hi, steps⟩
    have eq : i = start := hi.trans initial.symm
    rw [eq] at steps
    cases steps with
    | nil => rfl
    | cons tick _ => exact (tgt.terminal out start ret42 terminal _ tick).elim
  refine ⟨mem, out, lower, ok, wf, buildSSA_wf wf ok,
    (buildSSA_buildsSSA_iff ok).2 ?_, observed, start, ⟨_, initial, .nil _⟩, terminal⟩
  intro _
  constructor
  · intro q o reach result
    cases only q reach
    cases Option.some.inj (terminal.symm.trans result)
    obtain ⟨p, hp, resultP⟩ := observed
    exact ⟨p, hp, resultP, (empty_trace_of_return (sem := src) resultP).trans
      (empty_trace_of_return (sem := tgt) terminal).symm⟩
  constructor
  · intro run inf
    have eq : run 0 = start := inf.1.trans initial.symm
    have tick := inf.2 0
    rw [eq] at tick
    exact (tgt.terminal out start ret42 terminal _ tick).elim
  · rintro q ⟨reach, _, noResult⟩
    cases only q reach
    exact noResult _ terminal

private def addMIR (lhs rhs : UInt8) (mode : CheckDisposition) : MIR low profile :=
  let op : MIRInst low := .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) dst ()
    (.cons (.literal ⟨[lhs]⟩) (.cons (.literal ⟨[rhs]⟩) .nil)) [⟨0, .overflow, mode⟩] []
  { base with functions := [(mainFn, locals, ⟨⟨0⟩,
      #[⟨⟨0⟩, [], [⟨origin, op⟩], .ret (some ⟨u8, .copy dst⟩), []⟩]⟩)] }

private abbrev lhs (overflow : Bool) : UInt8 := if overflow then 255 else 20
private abbrev rhs (overflow : Bool) : UInt8 := if overflow then 1 else 22
private abbrev sum (overflow : Bool) : Int := if overflow then 0 else 42

private def guardBlock (overflow : Bool) : SSABlock low :=
  ⟨⟨0⟩, [], [⟨origin, .addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[lhs overflow]⟩)
    (.literal ⟨[rhs overflow]⟩)⟩], .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩
      ⟨⟨2⟩, [⟨u8, .value ⟨0⟩⟩]⟩, [origin]⟩

private def guardOutput (overflow : Bool) : SSA low profile :=
  { project := base.project, entry := mainFn, signatures := base.signatures,
    functions := [(mainFn, [], ⟨⟨0⟩, #[guardBlock overflow,
      ⟨⟨1⟩, [], [], .trap .overflow origin, []⟩,
      ⟨⟨2⟩, [⟨u8, ⟨2⟩⟩], [], .ret (some ⟨u8, .value ⟨2⟩⟩), []⟩]⟩)],
    layouts := [(mainFn, [])] }

private theorem addMIR_wf (overflow : Bool) :
    (addMIR (lhs overflow) (rhs overflow) .residual).HandoffWF (language := lang) := by
  letI := lang.typeDecidableEq
  apply handoff_of_one_u8
  · apply (checkHandoff_iff _).mp
    cases overflow <;> with_unfolding_all rfl
  · intro fn ls g member
    cases List.mem_singleton.mp member
    rfl

private abbrev viewBlock (overflow : Bool) (i : Fin 3) : MemoryBlock low :=
  let view := (guardOutput overflow).memoryView (language := lang)
  let fn := view.functions[0]'(Nat.zero_lt_succ _)
  fn.2.2.blocks[i.val]'(by with_unfolding_all exact i.isLt)

private abbrev val (n : Int) : EarlyValue := .scalar (.int .u8 n)

private def regState (block pc : Nat) (live initialized : List PlaceId)
    (values : AList PlaceId EarlyValue) : MemoryRegisters lang profile :=
  { start with block := ⟨block⟩, instruction := pc, live, initialized, virtualValues := values }

private abbrev reg0 : PlaceId := ⟨0⟩
private abbrev reg1 : PlaceId := ⟨1⟩
private abbrev reg2 : PlaceId := ⟨2⟩
private def pairState (overflow : Bool) (block pc : Nat) :=
  regState block pc [reg1, reg0] [reg1, reg0]
    [(reg1, .scalar (.bool overflow)), (reg0, val (sum overflow))]

private theorem guard_step (overflow : Bool) :
    tgt.step (guardOutput overflow) start (pairState overflow 0 1) := by
  let view := (guardOutput overflow).memoryView (language := lang)
  let mid0 := regState 0 0 [reg0] [] []
  let mid1 := regState 0 0 [reg0] [reg0] [(reg0, val (sum overflow))]
  let mid2 := regState 0 0 [reg1, reg0] [reg0] [(reg0, val (sum overflow))]
  let stored := pairState overflow 0 0
  let x : Int := if overflow then 255 else 20
  let y : Int := if overflow then 1 else 22
  have step : view.InstructionStepWith start (pairState overflow 0 1) false true
      (.addWithOverflow .u8 memDst ⟨⟨reg1, []⟩, .virtual⟩
        (.literal ⟨[lhs overflow]⟩) (.literal ⟨[rhs overflow]⟩)) false := by
    refine ⟨rfl, rfl, Or.inl (by decide), val x, start, val y, start, x, y, stored,
      ?_, ?_, rfl, rfl, ?_, rfl⟩
    · cases overflow <;> with_unfolding_all rfl
    · cases overflow <;> with_unfolding_all rfl
    · apply Memory.WriteParams.cons (started := mid0) (stored := mid1)
      · exact ⟨List.not_mem_nil, Or.inl ⟨rfl, rfl⟩⟩
      · cases overflow <;> exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
          by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
      · apply Memory.WriteParams.cons (started := mid2) (stored := stored)
        · exact ⟨by change reg1 ∉ [reg0]; decide, Or.inl ⟨rfl, rfl⟩⟩
        · cases overflow <;> exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
            by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
        · exact .nil _
  refine ⟨by cases overflow <;> with_unfolding_all rfl, ?_,
    ⟨[], by cases overflow <;> with_unfolding_all rfl⟩⟩
  with_unfolding_all exact ⟨viewBlock overflow 0, by with_unfolding_all rfl, step⟩

private def overflowObs : Concrete.Contracts.Observation :=
  .trapped 134 .overflow ⟨⟨0⟩, ⟨mainSourcePath.render.text, 1, 1⟩⟩
    s!"concrete: trap: overflow at {mainSourcePath.render.text}:1:1 (site 0)\n".toUTF8

private theorem guard_observes (overflow : Bool) :
    tgt.observes (guardOutput overflow) (if overflow then overflowObs else ret42) := by
  let s1 := pairState overflow 0 1
  have first := guard_step overflow
  cases overflow with
  | true =>
    let s2 := pairState true 1 0
    refine ⟨s2, ⟨start, by with_unfolding_all rfl, .cons first (.cons ?_ (.nil _))⟩,
      by with_unfolding_all rfl⟩
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    with_unfolding_all exact ⟨viewBlock true 0, by with_unfolding_all rfl, rfl, .scalar (.bool true), s1, true,
      by with_unfolding_all rfl, rfl, [], s1, viewBlock true 1, by with_unfolding_all rfl,
      by with_unfolding_all rfl, rfl, .nil _⟩
  | false =>
    let ids := [reg2, reg1, reg0]
    let values : AList PlaceId EarlyValue := [(reg1, .scalar (.bool false)), (reg0, val 42)]
    let s2 := regState 2 0 ids ids ((reg2, val 42) :: values)
    refine ⟨s2, ⟨start, by with_unfolding_all rfl, .cons first (.cons ?_ (.nil _))⟩,
      by with_unfolding_all rfl⟩
    refine ⟨by with_unfolding_all rfl, ?_, ⟨[], by with_unfolding_all rfl⟩⟩
    with_unfolding_all refine ⟨viewBlock false 0, by with_unfolding_all rfl, rfl, .scalar (.bool false), s1, false,
      by with_unfolding_all rfl, rfl, [val 42], s1, viewBlock false 2, by with_unfolding_all rfl,
      by with_unfolding_all rfl, rfl, ?_⟩
    with_unfolding_all apply Memory.WriteParams.cons (started := regState 2 0 ids [reg1, reg0] values) (stored := s2)
    · exact ⟨by decide, Or.inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
        by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
    · exact .nil _

/-- Exercise both sides of the emitted guard on actual P3 output. The true edge
reports the precise status, site and stderr. The false edge returns the wrapped value. -/
theorem residual_guard_runs (overflow : Bool) :
    ∃ mem ssa, lowerMemory (addMIR (lhs overflow) (rhs overflow) .residual) = .ok mem ∧
      buildSSA mem = .ok ssa ∧ ssa.WF (language := lang) ∧ ResidualAddsMatch mem ssa ∧
      tgt.observes ssa (if overflow then overflowObs else ret42) := by
  obtain ⟨mem, lower⟩ := lowerMemory_ok_of_wf (addMIR_wf overflow)
  have compiled : (lowerMemory (addMIR (lhs overflow) (rhs overflow) .residual)).bind buildSSA =
      .ok (guardOutput overflow) := by cases overflow <;> with_unfolding_all rfl
  rw [lower] at compiled
  have ok : buildSSA mem = .ok (guardOutput overflow) := compiled
  exact ⟨mem, _, lower, ok, buildSSA_wf (lowerMemory_handoff (addMIR_wf overflow) lower).1 ok,
    buildSSA_residualAddsMatch ok, guard_observes overflow⟩

private def addMemOp (mode : CheckDisposition) : LocatedOp (MemoryInst low) :=
  ⟨origin, .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) memDst ()
    (.cons (.literal ⟨[20]⟩) (.cons (.literal ⟨[22]⟩) .nil)) [⟨0, .overflow, mode⟩] []⟩

private def addMemBlock (mode : CheckDisposition) : MemoryBlock low :=
  ⟨⟨0⟩, [], [⟨origin, .beginLifetime root⟩, addMemOp mode],
    .ret (some ⟨u8, .copy memDst⟩), []⟩

private def addMem (mode : CheckDisposition) : Memory low profile :=
  { project := base.project, entry := mainFn, signatures := base.signatures,
    functions := [(mainFn, locals, ⟨⟨0⟩, #[addMemBlock mode]⟩)],
    layouts := [(mainFn, [])], storage := [(mainFn, [(root, .virtual)])] }

private theorem add_mem_from_P3 (mode : CheckDisposition) :
    lowerMemory (addMIR 20 22 mode) = .ok (addMem mode) := by cases mode <;> with_unfolding_all rfl

private def plainOutput : SSA low profile :=
  let plain : SSAInst low := .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8])
    (ty := u8) ⟨0⟩ () (.cons (.literal ⟨[20]⟩) (.cons (.literal ⟨[22]⟩) .nil)) []
  { guardOutput false with functions := [(mainFn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [⟨origin, plain⟩],
      .ret (some ⟨u8, .value ⟨0⟩⟩), [origin]⟩]⟩)] }

/-- Varying only the check disposition selects either a single plain add or the guarded graph. -/
theorem discharge_selects_plain_add :
    ((lowerMemory (addMIR 20 22 .discharged)).bind buildSSA = .ok plainOutput) ∧
    ((lowerMemory (addMIR 20 22 .residual)).bind buildSSA = .ok (guardOutput false)) := by
  rw [add_mem_from_P3, add_mem_from_P3]
  constructor <;> with_unfolding_all rfl

/-- Replacing a residual guard with the discharged straight-line graph loses the
mandatory branch, even though the operands, returned value and source site agree. -/
theorem dropped_guard_rejected : ¬ ResidualAddsMatch (addMem .residual) plainOutput := by
  intro matched
  have marked : (addMemOp .residual).instruction.HasResidualAdd :=
    ⟨residual, List.mem_singleton_self _, rfl, rfl⟩
  obtain ⟨_, _, _, _, _, graph, _, _, _, _, _, _, _, _, fnMem, _, _, _, guard, _⟩ :=
    matched.guards_of_residualAdd (List.mem_singleton_self _)
      (List.mem_singleton_self (addMemBlock .residual)) (List.Mem.tail _ (List.mem_singleton_self _)) marked
  cases List.mem_singleton.mp fnMem
  obtain ⟨block, blockMem, _, _, _, _, _, _, branch, _⟩ := guard
  cases List.mem_singleton.mp blockMem
  cases branch

/-- Inserting the guarded graph after discharge introduces a two-result operation
with no originating residual or two-result Memory instruction. -/
theorem spurious_guard_rejected : ¬ ResidualAddsMatch (addMem .discharged) (guardOutput false) := by
  intro matched
  have fnMem : (mainFn, [], (guardOutput false).functions[0].2.2) ∈ (guardOutput false).functions :=
    List.mem_singleton_self _
  have happened := matched.addWithOverflow_accounted fnMem
    (List.mem_cons_self (a := guardBlock false))
    (List.mem_singleton_self _)
  obtain ⟨_, _, _, srcFn, mb, hmb, op, hop, _, account⟩ := happened
  cases List.mem_singleton.mp srcFn
  cases List.mem_singleton.mp hmb
  have noMark : ∀ inst ∈ (addMemBlock .discharged).body, ¬ inst.instruction.HasResidualAdd := by
    intro op member
    rcases List.mem_cons.mp member with rfl | tail
    · exact id
    · cases List.mem_singleton.mp tail
      rintro ⟨c, hc, disp, _⟩
      cases List.mem_singleton.mp hc
      cases disp
  rcases account with ⟨_, _, _, _, _, _, _, _, hRes, _⟩ | retained
  · exact noMark op hop hRes.hasResidualAdd
  · rcases List.mem_cons.mp hop with rfl | tail
    · exact retained
    · cases List.mem_singleton.mp tail
      exact retained

private def materializedParam : Memory low profile :=
  let cell : MemoryPlace EarlyTy u8 := ⟨dst, .materialized⟩
  let add : MemoryInst low := .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8])
    cell () (.cons (.copy cell) (.cons (.literal ⟨[22]⟩) .nil)) [residual] []
  { addMem .residual with
    signatures := [(mainFn, ⟨[u8], some u8⟩)]
    functions := [(mainFn, locals, ⟨⟨0⟩, #[⟨⟨0⟩, [⟨u8, cell⟩], [⟨origin, add⟩],
      .ret (some ⟨u8, .copy cell⟩), []⟩]⟩)]
    storage := [(mainFn, [(root, .materialized)])]
    layouts := [(mainFn, [(root, .scalar 1 1)])]
    mutableLocals := [(mainFn, [root])] }

/-- Check the order of parameter initialization, operand loads, the guarded write
and the return read on a materialized mutable root. -/
theorem materialized_param_stores_and_loads :
    ∃ ssa, buildSSA materializedParam = .ok ssa ∧ ssa.WF (language := lang) ∧
      ResidualAddsMatch materializedParam ssa ∧ ssa.mutableLocals = [(mainFn, [root])] ∧
      ∃ graph, (mainFn, locals, graph) ∈ ssa.functions ∧
        graph.blocks.toList.map (·.body) =
          [[⟨origin, .beginLifetime root⟩, ⟨origin, .store dst (.value ⟨0⟩)⟩,
            ⟨origin, .load ⟨1⟩ dst⟩,
            ⟨origin, .addWithOverflow .u8 ⟨2⟩ ⟨3⟩ (.value ⟨1⟩) (.literal ⟨[22]⟩)⟩], [],
           [⟨origin, .store dst (.value ⟨4⟩)⟩, ⟨origin, .load ⟨5⟩ dst⟩]] := by
  letI := lang.typeDecidableEq
  have wf := (checkHandoff_iff materializedParam).mp (by with_unfolding_all rfl)
  let ssa := (buildSSA materializedParam).toOption.get (by with_unfolding_all rfl)
  have ok : buildSSA materializedParam = .ok ssa := by with_unfolding_all rfl
  refine ⟨ssa, ok, buildSSA_wf wf ok, buildSSA_residualAddsMatch ok,
    (buildSSA_metadata ok).2.2.2.2.2, ?_⟩
  with_unfolding_all exact ⟨_, List.mem_singleton_self _, rfl⟩

/-- Register formation requires a layout for every root in the mutable-local table. -/
private theorem mutable_has_layout {ssa : SSA low profile}
    (formed : ssa.RegisterFormation (language := lang))
    {fn roots} (entry : (fn, roots) ∈ ssa.mutableLocals) {r} (member : r ∈ roots) :
    ∃ slots d, AList.lookup ssa.layouts fn = some slots ∧ AList.lookup slots r = some d := by
  obtain ⟨_, _, _, _, _, _, _, layoutOf, _, mutableOf, _⟩ := formed
  obtain ⟨ls, graph, fnFound, rootFound⟩ := mutableOf (fn, roots) entry
  obtain ⟨ty, typed⟩ := Option.isSome_iff_exists.mp (rootFound r member)
  obtain ⟨slots, d, slotsFound, layoutFound, _⟩ :=
    layoutOf (fn, ls, graph) (AList.lookup_mem fnFound) (r, ty) (AList.lookup_mem typed)
  exact ⟨slots, d, slotsFound, layoutFound⟩

/-- P3 produces a virtual mutable root with no layout slot. On that very output
the frozen P4 success relation and output invariant are incompatible. -/
theorem mutable_handoff_no_ssa :
    ∃ mem, lowerMemory mutableMIR = .ok mem ∧ mem.HandoffWF ∧
      ∀ ssa, ssa.WF (language := lang) →
        BuildsSSA (language := lang) mem ssa → ssa.mutableLocals ≠ mem.mutableLocals := by
  obtain ⟨mem, run⟩ := lowerMemory_ok_of_wf mutableMIR_wf
  obtain ⟨wf, _, mutable⟩ := lowerMemory_handoff mutableMIR_wf run
  have layoutRun : (lowerMemory mutableMIR).toOption.map (·.layouts) =
      some [(mainFn, [])] := by with_unfolding_all rfl
  rw [run] at layoutRun
  have layout : mem.layouts = [(mainFn, [])] := Option.some.inj layoutRun
  refine ⟨mem, run, wf, ?_⟩
  intro ssa formed built kept
  have entry : (mainFn, [root]) ∈ ssa.mutableLocals := by
    rw [kept, mutable]
    exact List.mem_singleton_self _
  obtain ⟨slots, d, found, slot⟩ :=
    mutable_has_layout formed.registerFormation entry (List.mem_singleton_self root)
  rw [built.2.2.1, layout] at found
  change some [] = some slots at found
  cases Option.some.inj found
  cases slot

private def nullaryOp : LocatedOp (MemoryInst low) :=
  ⟨origin, .op (opcode := .arithmetic (.plain .add)) memDst () .nil [residual] []⟩

private def nullaryBlock : MemoryBlock low :=
  ⟨⟨0⟩, [], [⟨origin, .beginLifetime root⟩, nullaryOp],
    .ret (some ⟨u8, .copy memDst⟩), []⟩

/-- The residual marker triggers the frozen guard requirement even on an
instruction whose arity makes `ResidualPlainAdd` uninhabited. -/
theorem nullary_handoff_no_residual_match :
    ∃ mem, lowerMemory nullaryMIR = .ok mem ∧ mem.HandoffWF ∧
      ∀ ssa, ¬ ResidualAddsMatch mem ssa := by
  obtain ⟨mem, run⟩ := lowerMemory_ok_of_wf nullaryMIR_wf
  have fnsRun : (lowerMemory nullaryMIR).toOption.map (·.functions) =
      some [(mainFn, locals, ⟨⟨0⟩, #[nullaryBlock]⟩)] := by with_unfolding_all rfl
  rw [run] at fnsRun
  have fns : mem.functions = [(mainFn, locals, ⟨⟨0⟩, #[nullaryBlock]⟩)] := Option.some.inj fnsRun
  refine ⟨mem, run, (lowerMemory_handoff nullaryMIR_wf run).1, ?_⟩
  intro ssa matched
  have fnMem : (mainFn, locals, ⟨⟨0⟩, #[nullaryBlock]⟩) ∈ mem.functions :=
    by rw [fns]; exact List.mem_singleton_self _
  have marked : nullaryOp.instruction.HasResidualAdd :=
    ⟨residual, List.mem_singleton_self _, rfl, rfl⟩
  obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, typed, _⟩ :=
    matched.guards_of_residualAdd fnMem (List.mem_singleton_self nullaryBlock)
      (List.Mem.tail _ (List.mem_singleton_self nullaryOp)) marked
  cases typed

/-- On the two unrepresentable P3 outputs the constructor reports its respective
formation and malformed-add failures. The registered refusal relation is false on both. -/
theorem constructor_refusals :
    (lowerMemory mutableMIR).bind buildSSA = .error (.invalidInput invalidMemoryRule) ∧
    (lowerMemory nullaryMIR).bind buildSSA = .error (.invalidInput malformedResidualAddRule) := by
  constructor <;> with_unfolding_all rfl

/-- A total constructor cannot return a residual match on every frozen Memory handoff. -/
theorem no_total_residual_match
    (build : Memory low profile → Except StageFailure (SSA low profile)) :
    ¬ (∀ mem, mem.HandoffWF → ∃ ssa, build mem = .ok ssa ∧ ResidualAddsMatch mem ssa) := by
  obtain ⟨mem, _, wf, noMatch⟩ := nullary_handoff_no_residual_match
  intro total
  obtain ⟨ssa, _, matched⟩ := total mem wf
  exact noMatch ssa matched

/-- No implementation of the registered P4 stage can validate on its sealed domain. -/
theorem no_validated_buildSSA (passes : Passes slice0 profile) :
    ¬ (registry passes).buildSSA.Validated := by
  obtain ⟨mem, _, wf, noMatch⟩ := nullary_handoff_no_residual_match
  intro validated
  cases run : passes.buildSSA mem with
  | error reason => exact validated.2 mem reason wf run
  | ok ssa => exact noMatch ssa (validated.1 mem ssa wf run).2.1.residualAddsMatch

end StageInterfaceControls.D5SSA
