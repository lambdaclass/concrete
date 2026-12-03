import Concrete.Memory.SSARenamingSteps
import ConcreteSpec.Proofs.Scalar

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

section Fetch

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private def decodedHeader (base : Nat) (block : SSABlock lang) : MemoryBlock lang :=
  ⟨block.id, block.params.map (fun p => ⟨p.1, BIR.register base p.2⟩), [],
    lowerSSATerm base block.ending, block.boundaryOrigins⟩

private theorem registerBlock {ssa : SSA lang profile} {q : MemoryRegisters language profile}
    {locals graph block}
    (function : AList.lookup ssa.functions q.frame = some (locals, graph))
    (found : graph.blocks.find? (·.id == q.block) = some block) :
    (ssa.regView (language := language)).bodyAt q.frame q.block =
      some (block.body.map (decodeRegOp (graphBase locals graph))) ∧
    (ssa.regView (language := language)).metaView.blockAt q =
      some (decodedHeader (graphBase locals graph) block) := by
  constructor
  · unfold SSA.regView registerView RegView.bodyAt
    simp only [List.map_map, Function.comp_def]
    rw [show (List.map _ ssa.functions) = AList.map
      (fun (pair : LocalTypes _ × SSAGraph lang) => pair.2.blocks.toList.map fun b =>
        (b.id, b.body.map (decodeRegOp (graphBase pair.1 pair.2)))) ssa.functions from rfl,
      AList.lookup_map, function]
    change (AList.lookup (graph.blocks.toList.map fun b =>
      (b.id, b.body.map (decodeRegOp (graphBase locals graph)))) q.block) = _
    rw [show (graph.blocks.toList.map fun b =>
      (b.id, b.body.map (decodeRegOp (graphBase locals graph)))) =
      AList.map (List.map (decodeRegOp (graphBase locals graph)))
        (graph.blocks.toList.map fun b => (b.id, b.body)) from by simp [AList.map, List.map_map, Function.comp_def],
      AList.lookup_map]
    have lookup : AList.lookup (graph.blocks.toList.map fun b => (b.id, b.body)) q.block =
        (graph.blocks.find? (·.id == q.block)).map (·.body) := by
      rw [← Array.find?_toList]
      induction graph.blocks.toList with
      | nil => rfl
      | cons head tail ih =>
        rw [List.map_cons, AList.lookup_cons, List.find?_cons]
        by_cases eq : head.id = q.block
        · simp [eq]
        · have no : (head.id == q.block) = false := beq_eq_false_iff_ne.mpr eq
          simp [eq, no, ih]
    rw [lookup, found]
    rfl
  · unfold SSA.regView registerView Memory.blockAt Memory.graphAt
    simp only [List.map_map, Function.comp_def]
    let decode (pair : LocalTypes language.operands.Ty × SSAGraph lang) :
        LocalTypes language.operands.Ty × MemoryGraph lang :=
      let base := graphBase pair.1 pair.2
      (pair.1 ++ registerDecls base pair.2, ⟨pair.2.entry, pair.2.blocks.map (decodedHeader base)⟩)
    change ((AList.lookup (AList.map decode ssa.functions) q.frame).map Prod.snd).bind
      (fun graph => graph.blocks.find? (·.id == q.block)) = _
    rw [AList.lookup_map, function]
    change (graph.blocks.map (decodedHeader (graphBase locals graph))).find?
      (·.id == q.block) = _
    rw [Array.find?_map]
    change (graph.blocks.find? (·.id == q.block)).map _ = _
    rw [found]
    rfl

end Fetch

section Support

variable {slice : Slice} {profile : Profile}
variable {memory : Memory (sliceLoweringLanguage slice) profile} {occ : Occurrence}
variable {origin : Origin} {t : IntTy}
variable {dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t)}
variable {lhs rhs : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)}
variable {checks : List OperationCheck} {addresses : List (Sigma (MemoryPlace EarlyTy))}

/-- Specialize the registry preflight to a fetched residual plain add. -/
theorem residualSupportAt
    (supported : memory.SSAResidualChecksSupported = true)
    (fetched : memory.InstructionAt occ
      ⟨origin, .op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks addresses⟩)
    (residual : ∃ check ∈ checks, check.disposition = .residual) :
    addresses = [] ∧ ∀ check ∈ checks, check.disposition = .residual →
      check.discriminator = 0 ∧ check.trap = .overflow := by
  obtain ⟨locals, graph, block, idx, fnMem, blockMem, _, _, opAt⟩ := fetched
  unfold Memory.SSAResidualChecksSupported at supported
  dsimp only at supported
  have support := List.all_eq_true.mp
    (List.all_eq_true.mp (List.all_eq_true.mp supported _ fnMem) _ blockMem)
    _ (List.mem_of_getElem? opAt)
  dsimp only at support
  obtain ⟨active, member, disp⟩ := residual
  rw [Bool.or_eq_true] at support
  rcases support with discharged | checked
  · have absent := List.all_eq_true.mp discharged active member
    simp [disp] at absent
  · obtain ⟨shape, each⟩ := Bool.and_eq_true_iff.mp checked
    obtain ⟨shape, _⟩ := Bool.and_eq_true_iff.mp shape
    obtain ⟨_, noAddresses⟩ := Bool.and_eq_true_iff.mp shape
    refine ⟨List.isEmpty_iff.mp noAddresses, fun check member disp => ?_⟩
    have thisCheck := List.all_eq_true.mp each check member
    simpa [disp, Bool.and_eq_true, and_comm] using thisCheck

end Support

/-- Each active check on a supported residual addition is the width-specific
overflow test. Discharged checks can carry arbitrary metadata. -/
private theorem residual_firstTrap {slice : Slice} {checks : List OperationCheck}
    (supported : ∀ check ∈ checks, check.disposition = .residual →
      check.discriminator = 0 ∧ check.trap = .overflow)
    (residual : ∃ check ∈ checks, check.disposition = .residual)
    (t : IntTy) (x y : Int) :
    Memory.firstTrap (language := sliceLanguage slice) (.operator (.arithmetic (.plain .add)))
      [.scalar (.int t x), .scalar (.int t y)] checks =
      if checked t .add x y = .error .overflow then some .overflow else none := by
  unfold Memory.firstTrap
  generalize found : List.find? (fun check =>
    check.disposition == .residual && (sliceLanguage slice).checkTrap
      (.operator (.arithmetic (.plain .add))) check.discriminator
      [.scalar (.int t x), .scalar (.int t y)]) checks = selected
  cases selected with
  | none =>
    obtain ⟨check, member, disp⟩ := residual
    obtain ⟨disc, _⟩ := supported check member disp
    have absent := List.find?_eq_none.mp found check member
    rw [disc] at absent
    change ¬ (check.disposition == .residual &&
      ((t == t) && decide (checked t .add x y = .error .overflow))) = true at absent
    have noOverflow : checked t .add x y ≠ .error .overflow := by
      intro overflow
      simp [disp, overflow] at absent
    simp [noOverflow]
  | some check =>
    have member := List.mem_of_find?_eq_some found
    have active := List.find?_some found
    have disp : check.disposition = .residual :=
      eq_of_beq (Bool.and_eq_true_iff.mp active).1
    obtain ⟨disc, trap⟩ := supported check member disp
    have test := (Bool.and_eq_true_iff.mp active).2
    rw [disc] at test
    change ((t == t) && decide (checked t .add x y = .error .overflow)) = true at test
    have overflow : checked t .add x y = .error .overflow := by
      simpa using test
    simp [trap, overflow]

theorem residual_sum (t : IntTy) (x y : Int)
    (noOverflow : checked t .add x y ≠ .error .overflow) :
    plain t .add x y = .ok (wrapping t .add x y) := by
  have ok : ∃ r, checked t .add x y = .ok r := by
    change ∃ r, inRangeOr t (x + y) = .ok r
    unfold inRangeOr
    split
    · exact ⟨x + y, rfl⟩
    · exact (noOverflow (by simp [checked, inRangeOr, *])).elim
  obtain ⟨r, outcome⟩ := ok
  rw [wrapping_of_checked t .add x y r outcome]
  exact (plain_ok_iff t .add x y r).mpr outcome

section Execute

variable {slice : Slice} {profile : Profile}

/-- The true arm has exactly the source instruction's trap. The result
comparison at program level additionally uses the shared origin and project. -/
theorem residual_trap {memory : Memory (sliceLoweringLanguage slice) profile} {p afterReads : MemoryRegisters (sliceLanguage slice) profile}
    {t : IntTy} {dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t)}
    {lhs rhs : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)} {checks : List OperationCheck}
    {x y : Int} {occ : Occurrence} {origin : Origin}
    (read : memory.readArgs (.cons lhs (.cons rhs .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], afterReads))
    (supported : memory.SSAResidualChecksSupported = true)
    (fetched : memory.InstructionAt occ
      ⟨origin, .op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []⟩)
    (residual : ∃ check ∈ checks, check.disposition = .residual)
    (overflow : checked t .add x y = .error .overflow) :
    memory.instructionTrap p
      (.op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []) =
      some .overflow := by
  change (memory.readArgs (.cons lhs (.cons rhs .nil)) p).bind
    (fun r => Memory.firstTrap (.operator (.arithmetic (.plain .add))) r.1 checks) = _
  rw [read]
  simp [residual_firstTrap (residualSupportAt supported fetched residual).2 residual, overflow]

/-- The false arm commits exactly the wrapped sum. The reference continuation
carries it as a register argument and, for a materialized destination, writes
it via its initial assignment. -/
theorem residual_step {memory : Memory (sliceLoweringLanguage slice) profile} {p afterReads stored : MemoryRegisters (sliceLanguage slice) profile}
    {t : IntTy} {dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t)}
    {lhs rhs : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)} {checks : List OperationCheck}
    {x y : Int} {occ : Occurrence} {origin : Origin}
    (read : memory.readArgs (.cons lhs (.cons rhs .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], afterReads))
    (supported : memory.SSAResidualChecksSupported = true)
    (fetched : memory.InstructionAt occ
      ⟨origin, .op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []⟩)
    (residual : ∃ check ∈ checks, check.disposition = .residual)
    (noOverflow : checked t .add x y ≠ .error .overflow)
    (unaddressed : (Memory.operationStore afterReads false).addressedValues = [])
    (writes : memory.Writes afterReads dst (.scalar (.int t (wrapping t .add x y))) stored) :
    memory.InstructionStep p stored.advance false
      (.op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []) := by
  refine ⟨_, afterReads, [], .scalar (.int t (wrapping t .add x y)), [], _, stored, read, ?_, rfl, ?_, rfl, ?_, ?_⟩
  · simp [residual_firstTrap (residualSupportAt supported fetched residual).2 residual, noOverflow]
  · refine ⟨rfl, ?_, rfl, rfl⟩
    change (if t = t ∧ t = t ∧ t = t ∧ t = t then
      (plain t .add x y).map (CoreValue.scalar ∘ CVal.int t) else .stuck) = _
    simp [residual_sum t x y noOverflow, Res.map, Res.bind]
  · simpa only [Memory.prepareAddresses_nil, Memory.applyOperation_id unaddressed, Bool.or_self,
      Bool.false_eq_true, ite_false] using writes
  · exact (congrArg (fun effects => { stored.advance with effects }) (List.append_nil stored.effects)).symm

private abbrev SliceState (slice : Slice) (profile : Profile) :=
  MemoryRegisters (sliceLanguage slice) profile

private abbrev SliceRho (slice : Slice) :=
  Rho EarlyTy (sliceLoweringLanguage slice).literal

/-- Both PCs identify the segment boundary described by the guard witness. -/
structure GuardPoints (q guard : SliceState slice profile) (target : Occurrence) : Prop where
  frame : q.frame = target.fn
  block : q.block = target.block
  slot : target.slot = .instruction q.instruction
  guardFrame : guard.frame = q.frame
  guardBlock : guard.block = q.block
  guardPC : guard.instruction = q.instruction + 1

/-- The register-view prefix of a checked add, ending at its actual branch.
The writes are the target machine's ordered parameter batch. -/
theorem ResidualGuard.fetchSteps
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn origin t sum flag lhs rhs target edge next param}
    {q guard endState : SliceState slice profile}
    (witness : ResidualGuard (language := sliceLanguage slice) ssa fn origin t sum flag lhs rhs target edge next param)
    (points : GuardPoints q guard target)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome q guard false)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard endState false) :
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    machine.InstructionStepWith q guard false true
      (decodeInst base (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)) ∧
    ∃ yes trap graph locals,
      AList.lookup ssa.functions fn = some (locals, graph) ∧
      trap ∈ graph.blocks.toList ∧ trap.id = yes.target ∧ trap.params = [] ∧ trap.body = [] ∧
      trap.ending = .trap .overflow origin ∧
      graph.blocks.find? (·.id == edge.target) = some next ∧ next.id = edge.target ∧
      (∃ i : Nat, edge.arguments[i]? = some ⟨(sliceLoweringLanguage slice).intTy t, .value sum⟩ ∧
        next.params[i]? = some ⟨(sliceLoweringLanguage slice).intTy t, param⟩) ∧
      machine.ControlStep guard endState (lowerSSATerm base (.branch (.value flag) yes edge)) := by
  obtain ⟨locals, graph, block, idx, lookup, _, found, _, _, slot, last, op, nextFound, paired⟩ := witness.stored
  have idxEq : q.instruction = idx := OccurrenceSlot.instruction.inj (points.slot.symm.trans slot)
  have baseEq : SSA.baseOf (language := sliceLanguage slice) ssa fn = graphBase locals graph := by
    simp [SSA.baseOf, lookup]
  have fnEq : q.frame = fn := points.frame.trans witness.function
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q)
    (fnEq.symm ▸ lookup) (points.block.symm ▸ found)
  obtain ⟨bodyGuard, headerGuard⟩ := registerBlock (ssa := ssa) (q := guard)
    ((points.guardFrame.trans fnEq).symm ▸ lookup) ((points.guardBlock.trans points.block).symm ▸ found)
  obtain ⟨_, _, yes, trap, ending, _, trapMem, trapId, trapParams, trapBody, trapEnd,
    _, nextId, _, _, i, arg, bound⟩ := paired
  have addStep := (viewOutcome body header).mp add
  rw [List.getElem?_map, idxEq, op] at addStep
  have branchStep := (viewOutcome bodyGuard headerGuard).mp branch
  have guardPC : guard.instruction = block.body.length := (points.guardPC.trans (congrArg (· + 1) idxEq)).trans last
  rw [List.getElem?_map, List.getElem?_eq_none_iff.mpr (Nat.le_of_eq guardPC.symm)] at branchStep
  change _ ∧ _ at branchStep
  dsimp only
  rw [baseEq]
  refine ⟨addStep, yes, trap, graph, locals, lookup, trapMem, trapId, trapParams, trapBody, trapEnd,
    nextFound, nextId, ⟨i, arg, bound⟩, ?_⟩
  have lowered := branchStep.2
  change (ssa.regView (language := sliceLanguage slice)).metaView.ControlStep guard endState (lowerSSATerm (graphBase locals graph) block.ending) at lowered
  rw [ending] at lowered
  exact lowered

open ReferenceSSA.Register (carryBindings continuationPlan)

abbrev residualCarries {memory : Memory (sliceLoweringLanguage slice) profile}
    (fn : FnId) (before : SliceRho slice) {ty : EarlyTy} (dst : MemoryPlace EarlyTy ty) :=
  carryBindings ((AList.lookup memory.storage fn).getD []) before
    (if dst.storage = .virtual then some dst.logical.root else none)

/-- At the continuation, the wrapped result and the carried local values
are bound in transfer order. A materialized result is pending in the first
parameter until the continuation executes its leading assignment. -/
def ResidualContinuationValues (source : Memory (sliceLoweringLanguage slice) profile)
    {ty : EarlyTy} (dst : MemoryPlace EarlyTy ty) (base : Nat) (roots : List PlaceId)
    (next : SSABlock (sliceLoweringLanguage slice)) (p q : SliceState slice profile) : Prop :=
  ∃ value carried,
    source.loadValue (language := sliceLanguage slice) p dst = some value ∧
    roots.mapM (AList.lookup p.virtualValues) = some carried ∧
    next.params.mapM (fun param => AList.lookup q.virtualValues ⟨base + param.2.id⟩) = some (value :: carried)

private theorem skippedCarry {classes : AList PlaceId StorageClass} {before : SliceRho slice}
    {root} {entry : PlaceId × Sigma (SSARead EarlyTy (sliceLoweringLanguage slice).literal)}
    (inCarry : entry ∈ carryBindings classes before (some root)) : entry.1 ≠ root := by
  obtain ⟨⟨key, cls⟩, _, computed⟩ := List.mem_filterMap.mp inCarry
  change (if some root == some key then none else (before key).map (key, ·)) = some entry at computed
  by_cases eq : key = root
  · subst key
    simp at computed
  · cases h : before key with
    | none => simp [h, Ne.symm eq] at computed
    | some value =>
      simp [h, Ne.symm eq] at computed
      exact computed ▸ eq

private theorem nodupRegisterRoots (base : Nat) {ids : List Nat} (nodup : ids.Nodup) :
    (ids.map fun id => (⟨base + id⟩ : PlaceId)).Nodup := by
  induction ids with
  | nil => exact .nil
  | cons id rest ih =>
    obtain ⟨fresh, distinct⟩ := List.nodup_cons.mp nodup
    refine List.nodup_cons.mpr ⟨?_, ih distinct⟩
    rintro member
    obtain ⟨other, inside, eq⟩ := List.mem_map.mp member
    exact fresh (Nat.add_left_cancel (PlaceId.mk.inj eq) ▸ inside)

/-- Safe, reachable source execution at the located instruction. -/
structure ResidualSourcePoint (source : Memory (sliceLoweringLanguage slice) profile)
    (p : SliceState slice profile) (inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice))) : Prop where
  safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source
  reached : (Memory.Execution (language := sliceLanguage slice)).finite source p
  running : p.resourceExhausted = false
  fetch : ∃ block, source.blockAt p = some block ∧ block.body[p.instruction]? = some inst

private theorem residual_write_from_safe
    {source : Memory (sliceLoweringLanguage slice) profile} {p read : SliceState slice profile}
    {t : IntTy} {dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t)}
    {l r : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)}
    {checks : List OperationCheck} {origin : Origin} {x y : Int}
    (point : ResidualSourcePoint source p
      ⟨origin, .op (opcode := .arithmetic (.plain .add)) dst () (.cons l (.cons r .nil)) checks []⟩)
    (reads : source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], read))
    (safeCheck : Memory.firstTrap (language := sliceLanguage slice) (.operator (.arithmetic (.plain .add)))
      [.scalar (.int t x), .scalar (.int t y)] checks = none)
    (noOverflow : checked t .add x y ≠ .error .overflow)
    (unaddressed : (Memory.operationStore read false).addressedValues = []) :
    ∃ stored, source.Writes read dst (.scalar (.int t (wrapping t .add x y))) stored := by
  obtain ⟨block, blockAt, pc⟩ := point.fetch
  have noResult : source.hostedResult p = none := by
    have noTrap : source.instructionTrap p
        (.op (opcode := .arithmetic (.plain .add)) dst () (.cons l (.cons r .nil)) checks []) = none := by
      change (source.readArgs (.cons l (.cons r .nil)) p).bind
        (fun args => Memory.firstTrap (.operator (.arithmetic (.plain .add))) args.1 checks) = _
      rw [reads]
      exact safeCheck
    have absent : source.terminalObservation p = none := by
      unfold Memory.terminalObservation
      rw [point.running]
      simp only [Bool.false_eq_true, ite_false, blockAt, bind, Option.bind, pc, noTrap]
    simp [Memory.hostedResult, absent]
  have step : ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next := by
    by_cases existsTick : ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next
    · exact existsTick
    · refine (point.safe p ⟨point.reached, fun next tick => existsTick ⟨next, tick⟩, ?_⟩).elim
      intro o observed
      have result := Memory.execution_result_iff.mp observed
      rw [noResult] at result
      cases result
  obtain ⟨next, ticks⟩ := step
  obtain ⟨_, mode, outcome⟩ := (Memory.execution_step_iff.mp ticks).exists_outcome
  have tick := outcome.instructionAt blockAt pc
  cases mode with
  | true =>
    obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, impossible, _⟩ := tick
    exact impossible.elim
  | false =>
    obtain ⟨values, after, operands, result, effects, changed, stored, eval, _, args, run, _, write, _⟩ := tick
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (reads.symm.trans eval))
    change some [] = some operands at args
    cases Option.some.inj args
    obtain ⟨_, evaluated, rfl, rfl⟩ := run
    change (if t = t ∧ t = t ∧ t = t ∧ t = t then
      (plain t .add x y).map (CoreValue.scalar ∘ CVal.int t) else .stuck) = .ok result at evaluated
    simp [residual_sum t x y noOverflow, Res.map, Res.bind] at evaluated
    cases evaluated
    change source.Writes (Memory.applyOperation read false (Memory.operationStore read false))
      dst (.scalar (.int t (wrapping t .add x y))) stored at write
    rw [Memory.applyOperation_id unaddressed] at write
    exact ⟨stored, write⟩

/-- State facts at a residual add, after any synthetic operand loads.
Virtual roots carry their write permissions. A materialized write uses
source safety at the fetched, reachable instruction. -/
structure ResidualState
    (source target : Memory (sliceLoweringLanguage slice) profile) (base : Nat)
    (fn : FnId) (afterReads : SliceRho slice)
    (p q guard : SliceState slice profile) (inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice)))
    (t : IntTy) (dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (lhs rhs : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
    (sum : SSAValue EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (flag : SSAValue EarlyTy (sliceLoweringLanguage slice).bool) : Prop where
  inputs : ∀ l r, inst.instruction.ResidualPlainAdd t dst l r →
    OperandState source target base p q l lhs ∧
    ∀ v pt qt, source.readValue (language := sliceLanguage slice) p l = some (v, pt) →
      target.readValue (language := sliceLanguage slice) q (BIR.registerRead base lhs) = some (v, qt) →
      OperandState source target base pt qt r rhs
  ready : ∀ l r, inst.instruction.ResidualPlainAdd t dst l r → ∀ values pt,
    source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p = some (values, pt) →
    (Memory.operationStore pt false).addressedValues = [] ∧
    match dst.storage with
    | .virtual => dst.logical.path = [] ∧ ∃ owners, VirtualRootReady (language := sliceLanguage slice)
        source pt (ty := (sliceLoweringLanguage slice).intTy t) dst.logical.root owners
    | .materialized => ResidualSourcePoint source p inst
  flagAccess :
    let root := (BIR.register (language := sliceLanguage slice) base flag).logical.root
    let view := target.ownerView (language := sliceLanguage slice) guard root ((sliceLoweringLanguage slice).bool) .owned
    Own.ownerAccess view.1 view.2 .shared = true

  sumAccess : VirtualCopyReady (language := sliceLanguage slice) target guard
    (ty := (sliceLoweringLanguage slice).intTy t) ⟨base + sum.id⟩
  carry : ∀ l r, inst.instruction.ResidualPlainAdd t dst l r → ∀ values pt,
    source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p = some (values, pt) →
    let carried := residualCarries (memory := source) fn afterReads dst
    (target.readOperands (language := sliceLanguage slice)
      (carried.map fun entry => BIR.operand base entry.2) guard).map Prod.fst =
        carried.mapM fun entry => AList.lookup pt.virtualValues entry.1

/-- Simulate the fetched overflow operation and its stored guard. The true
edge witnesses the matching source trap. The false edge exposes the actual
continuation transfer, including the full argument and parameter batch. -/
theorem InstRenames.ResidualAdd.step
    {source : Memory (sliceLoweringLanguage slice) profile} {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs occurrence edge next param resume}
    {p q guard endState : SliceState slice profile}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs occurrence edge next param resume)
    (state : ResidualState source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) fn afterReads p q guard inst t dst lhs rhs sum flag)
    (points : GuardPoints q guard occurrence)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome q guard false)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard endState false) :
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    (source.instructionTrap (language := sliceLanguage slice) p inst.instruction = some .overflow ∧
      ∃ yes, machine.Transfer (lowerEdge base yes) guard endState ∧
        ssa.GuardAt (language := sliceLanguage slice) occurrence t inst.origin) ∨
    (∃ p', source.InstructionStep p p' false inst.instruction ∧
      ResidualDestination (language := sliceLanguage slice) inst.origin dst next param resume ∧
      machine.Transfer (lowerEdge base edge) guard endState ∧
      ResidualContinuationValues source dst base
        ((residualCarries (memory := source) fn afterReads dst).map Prod.fst) next p' endState) := by
  dsimp only
  obtain ⟨addStep, yes, trap, graph, locals, lookup, _, _, _, _, _, nextFound, _, _, branchStep⟩ :=
    rename.guard.fetchSteps points add branch
  obtain ⟨_, _, _, lv, qt, rv, qu, x, y, stored, hl, hr, hx, hy, writes, advance⟩ := addStep
  change lv = .scalar (.int t x) at hx
  change rv = .scalar (.int t y) at hy
  subst lv
  subst rv
  obtain ⟨l, r, middle, _, _, shape, left, right, _⟩ := rename.operands
  obtain ⟨leftState, rightState⟩ := state.inputs l r shape
  obtain ⟨pt, leftRead⟩ := left.eval leftState hl
  obtain ⟨pu, rightRead⟩ := right.eval (rightState _ _ _ leftRead hl) hr
  have reads : source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], pu) := by
    simp [Memory.readArgs, leftRead, rightRead, bind, Option.bind]
  have carried := state.carry l r shape _ _ reads
  obtain ⟨noAddresses, ready⟩ := state.ready l r shape _ _ reads
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  let machine := (ssa.regView (language := sliceLanguage slice)).metaView
  let sumPlace := BIR.register (language := sliceLanguage slice) base sum
  let flagPlace := BIR.register (language := sliceLanguage slice) base flag
  let wrapped : EarlyValue := .scalar (.int t (wrapping t .add x y))
  let overflow := decide (checked t .add x y = .error .overflow)
  change machine.WriteParams [⟨_, sumPlace⟩, ⟨_, flagPlace⟩]
    [wrapped, .scalar (.bool overflow)] qu stored false at writes
  have flagStored : machine.loadValue stored flagPlace = some (.scalar (.bool overflow)) := by
    cases writes with
    | cons _ _ tail =>
      cases tail with
      | cons _ write done =>
        cases done
        exact write.2.2.2.1
  have loadAtGuard : machine.loadValue guard flagPlace = some (.scalar (.bool overflow)) := by
    rw [advance]
    exact (loadValue_advance (m := machine) stored flagPlace).trans flagStored
  have flagRead : machine.readValue guard (.copy flagPlace) =
      some (.scalar (.bool overflow), guard) :=
    (Memory.copyRead_iff ..).mpr ⟨rfl, state.flagAccess, loadAtGuard, rfl⟩
  obtain ⟨value, readGuard, selected, testRead, test, transfer⟩ := branchStep
  change machine.readValue guard (.copy flagPlace) = some (value, readGuard) at testRead
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (flagRead.symm.trans testRead))
  change some overflow = some selected at test
  cases Option.some.inj test
  cases inst with
  | mk origin inst =>
    cases shape with
    | @mk op checks addresses residual =>
      obtain ⟨check, member, disp, _⟩ := residual
      have hasResidual : ∃ c ∈ checks, c.disposition = .residual := ⟨check, member, disp⟩
      have supported := residualSupportAt rename.checks rename.sourceAt hasResidual
      cases supported.1
      by_cases fails : checked t .add x y = .error .overflow
      · exact .inl ⟨residual_trap reads rename.checks rename.sourceAt hasResidual fails, yes,
          by simpa [overflow, fails] using transfer, rename.guard.guardAt⟩
      · have noAlias : sumPlace.logical.root ≠ flagPlace.logical.root := by
          obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, distinct, _⟩ := rename.guard.stored
          exact fun eq => distinct (Nat.add_left_cancel (PlaceId.mk.inj eq))
        have resultAtGuard : AList.lookup guard.virtualValues sumPlace.logical.root = some wrapped := by
          rw [advance, show stored.advance.virtualValues = stored.virtualValues from rfl]
          rw [virtualParamLookup writes (by
            intro p member
            simp only [List.mem_cons, List.not_mem_nil, or_false] at member
            rcases member with rfl | rfl <;> exact ⟨rfl, rfl⟩) (by simpa using noAlias)]
          change (AList.lookup ((sumPlace.logical.root, wrapped) :: _) sumPlace.logical.root).or _ = _
          change (if sumPlace.logical.root = sumPlace.logical.root then some wrapped else _).or _ = _
          rw [ite_eq_left rfl]
          rfl
        have resultRead : machine.readValue guard (BIR.registerRead base (.value sum)) = some (wrapped, guard) :=
          state.sumAccess.copyRead (by cases t <;> rfl) resultAtGuard
        have falseTransfer : machine.Transfer (lowerEdge base edge) guard endState :=
          by simpa [overflow, fails] using transfer
        have returnedValues := falseTransfer
        obtain ⟨values, after, header, eval, found, _, bound⟩ := returnedValues
        have frame : (atPoint guard edge.target 0).frame = fn :=
          points.guardFrame.trans (points.frame.trans rename.guard.function)
        obtain ⟨_, headerFound⟩ := registerBlock (ssa := ssa) (q := atPoint guard edge.target 0)
          (frame.symm ▸ lookup) nextFound
        have headerEq := Option.some.inj (found.symm.trans headerFound)
        subst header
        have baseEq : graphBase locals graph = base := by
          simp [base, SSA.baseOf, lookup]
        rw [baseEq] at bound
        obtain ⟨args, _, _, distinct⟩ := rename.continuation
        let captures := residualCarries (memory := source) fn afterReads dst
        have expected : edge.arguments =
            ⟨(sliceLoweringLanguage slice).intTy t, .value sum⟩ :: captures.map Prod.snd := by
          exact args
        change machine.readOperands (edge.arguments.map (BIR.operand base)) guard = some (values, after) at eval
        rw [expected] at eval
        let decode := BIR.operand (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) base
        change machine.readOperands
          (decode ⟨(sliceLoweringLanguage slice).intTy t, .value sum⟩ ::
            (captures.map Prod.snd).map decode) guard = some (values, after) at eval
        have decodedTail : (captures.map Prod.snd).map decode =
            captures.map fun c => decode c.2 := List.map_map
        rw [decodedTail] at eval
        change (do
          let (value, afterSum) ← machine.readValue guard (BIR.registerRead base (.value sum))
          let (vs, q) ← machine.readOperands (captures.map fun c => BIR.operand base c.2) afterSum
          some (value :: vs, q)) = some (values, after) at eval
        rw [resultRead] at eval
        change (do
          let (vs, q) ← machine.readOperands (captures.map fun c => BIR.operand base c.2) guard
          some (wrapped :: vs, q)) = some (values, after) at eval
        cases ce : machine.readOperands (captures.map fun c => BIR.operand base c.2) guard with
        | none =>
          rw [ce] at eval
          cases eval
        | some pair =>
          obtain ⟨carriedValues, lastRead⟩ := pair
          rw [ce] at eval
          have eq : (wrapped :: carriedValues, lastRead) = (values, after) := Option.some.inj eval
          obtain ⟨rfl, rfl⟩ := Prod.mk.inj eq
          change (machine.readOperands (captures.map fun c => BIR.operand base c.2) guard).map Prod.fst = _ at carried
          rw [ce] at carried
          change some carriedValues = captures.mapM (fun c => AList.lookup pu.virtualValues c.1) at carried
          let params : List (Sigma (MemoryPlace EarlyTy)) :=
            next.params.map fun p => ⟨p.1, BIR.register (language := sliceLanguage slice) base p.2⟩
          change machine.WriteParams params (wrapped :: carriedValues) _ endState false at bound
          let regRoot := fun p : Sigma (SSAValue EarlyTy) => (⟨base + p.2.id⟩ : PlaceId)
          have decodedRoots : (params.map fun p => p.2.logical.root) = next.params.map regRoot :=
            List.map_map
          have numberedRoots : (next.params.map fun p => p.2.id).map (fun id => (⟨base + id⟩ : PlaceId)) =
              next.params.map regRoot := List.map_map
          have distinctRoots : (params.map fun p => p.2.logical.root).Nodup :=
            (numberedRoots.trans decodedRoots.symm) ▸ nodupRegisterRoots base distinct
          have targetValues := virtualParamValues bound (by
            intro p member
            obtain ⟨reg, _, rfl⟩ := List.mem_map.mp member
            exact ⟨rfl, rfl⟩) distinctRoots
          have actualValues : next.params.mapM (AList.lookup endState.virtualValues ∘ regRoot) =
              some (wrapped :: carriedValues) :=
            List.mapM_map.symm.trans
              ((congrArg (List.mapM (AList.lookup endState.virtualValues)) decodedRoots.symm).trans targetValues)
          have sourceWrite : ∃ ps, source.Writes pu dst wrapped ps ∧
              captures.mapM (fun entry => AList.lookup ps.virtualValues entry.1) = some carriedValues := by
            cases storage : dst.storage with
            | virtual =>
              rw [storage] at ready
              obtain ⟨path, owners, rootReady⟩ := ready
              have placeEq : dst = ⟨⟨dst.logical.root, []⟩, .virtual⟩ := by
                cases dst with
                | mk logical cls =>
                  cases logical with
                  | mk root fields =>
                    cases path
                    cases storage
                    rfl
              have write := rootReady.writes wrapped
              rw [← placeEq] at write
              refine ⟨_, write, ?_⟩
              change captures.mapM (fun entry => AList.lookup
                ((dst.logical.root, wrapped) :: AList.erase pu.virtualValues dst.logical.root) entry.1) = _
              exact (mapVirtualLookup captures Prod.fst pu.virtualValues dst.logical.root wrapped
                (fun entry member => by
                  change entry ∈ carryBindings ((AList.lookup source.storage fn).getD []) afterReads
                    (if dst.storage = .virtual then some dst.logical.root else none) at member
                  rw [storage, ite_eq_left rfl] at member
                  exact skippedCarry member)).trans carried.symm
            | materialized =>
              rw [storage] at ready
              obtain ⟨ps, write⟩ := residual_write_from_safe ready reads
                (by simp [residual_firstTrap supported.2 hasResidual, fails]) fails noAddresses
              refine ⟨ps, write, ?_⟩
              have same := materializedWriteTable (show source.Writes pu ⟨dst.logical, .materialized⟩ wrapped ps from by
                cases dst with
                | mk place cls => cases storage; exact write)
              rw [same]
              exact carried.symm
          obtain ⟨ps, write, sourceValues⟩ := sourceWrite
          have loaded := (loadValue_advance (m := source) ps dst).trans write.2.2.2.1
          have capturesAtSource : ((captures.map Prod.fst).mapM (AList.lookup ps.advance.virtualValues)) =
              some carriedValues := List.mapM_map.trans sourceValues
          exact .inr ⟨ps.advance, residual_step reads rename.checks rename.sourceAt hasResidual fails noAddresses write,
            rename.destination, falseTransfer, ⟨_, _, loaded, capturesAtSource, actualValues⟩⟩

end Execute

end Concrete.Memory.SSARenaming
