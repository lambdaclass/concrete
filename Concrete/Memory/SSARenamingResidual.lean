import Concrete.Memory.SSARenamingSteps
import Concrete.Memory.Lowering
import ConcreteSpec.Proofs.Scalar

-- Step 4 obligations
-- Recover stored guard block-id uniqueness from buildSSA_blockIdsNodup.
-- Fetch and simulate each synthetic operand load in its stored interval.
-- Derive ResidualAddEntry from operand agreement and source safety.
-- Derive materialized OverflowDestinationCapacity from checked source lifetimes and shared placement.
-- Connect these local results at every reached instruction to the producer's program witness.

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

private theorem registerClass {ssa : SSA lang profile} {fn locals graph}
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (reg : Sigma (SSAValue language.operands.Ty)) (defined : reg ∈ graphDefs graph) :
    (ssa.regView (language := language)).metaView.classAt fn
      (BIR.register (graphBase locals graph) reg.2).logical.root = some .virtual := by
  unfold SSA.regView registerView Memory.classAt
  simp only [List.map_map, Function.comp_def]
  let base := graphBase locals graph
  let root := (BIR.register (language := language) base reg.2).logical.root
  let classes := fun (p : LocalTypes language.operands.Ty × SSAGraph lang) =>
    List.map (fun (l : PlaceId × language.operands.Ty) => (l.1, StorageClass.materialized)) p.1 ++
      List.map (fun (r : PlaceId × language.operands.Ty) => (r.1, StorageClass.virtual))
        (registerDecls (graphBase p.1 p.2) p.2)
  change (AList.lookup (AList.map classes ssa.functions) fn).bind
    (fun cs => AList.lookup cs root) = _
  rw [AList.lookup_map, lookup]
  change AList.lookup (classes (locals, graph)) root = _
  unfold classes
  rw [AList.lookup_append_none]
  · obtain ⟨cls, found⟩ := AList.lookup_isSome_of_mem (k := root) (a := StorageClass.virtual)
      (l := List.map (fun (r : PlaceId × language.operands.Ty) => (r.1, StorageClass.virtual)) (registerDecls base graph))
      (List.mem_map.mpr ⟨regDecl base reg, List.mem_map_of_mem defined, rfl⟩)
    have ⟨_, _, eq⟩ := List.mem_map.mp (AList.lookup_mem found)
    exact found.trans (congrArg some (congrArg Prod.snd eq).symm)
  · cases found : AList.lookup (List.map (fun l => (l.1, StorageClass.materialized)) locals) root with
    | none => rfl
    | some cls =>
      obtain ⟨localDecl, member, eq⟩ := List.mem_map.mp (AList.lookup_mem found)
      have ids := congrArg PlaceId.id (congrArg Prod.fst eq)
      have bound := local_lt_graphBase (g := graph) member
      change localDecl.1.id = base + reg.2.id at ids
      change localDecl.1.id + 1 ≤ base at bound
      omega

private theorem registerTransfer_normal {ssa : SSA lang profile} {locals graph next}
    {q endState : MemoryRegisters language profile} {edge : CFGEdge (Sigma (SSARead _ lang.literal))}
    {mode : Bool}
    (lookup : AList.lookup ssa.functions q.frame = some (locals, graph))
    (found : graph.blocks.find? (·.id == edge.target) = some next)
    (transfer : (ssa.regView (language := language)).metaView.Transfer
      (lowerEdge (graphBase locals graph) edge) q endState mode) : mode = false := by
  cases mode with
  | false => rfl
  | true =>
    obtain ⟨values, after, header, reads, actual, _, writes⟩ := transfer
    obtain ⟨_, expected⟩ := registerBlock (ssa := ssa) (q := {q with block := edge.target}) lookup found
    cases Option.some.inj (actual.symm.trans expected)
    apply False.elim
    refine (paramSpace_of_live_or_virtual (fun p member => .inr ?_)).not_exhausted writes
    obtain ⟨reg, mem, rfl⟩ := List.mem_map.mp member
    rw [show after.frame = q.frame from (Memory.readOperands_frame reads).frame]
    exact registerClass lookup reg (List.mem_flatMap.mpr
      ⟨next, by simpa using Array.mem_of_find?_eq_some found, List.mem_append_left _ mem⟩)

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
    {q guard endState : SliceState slice profile} {addMode branchMode : Bool}
    (witness : ResidualGuard (language := sliceLanguage slice) ssa fn origin t sum flag lhs rhs target edge next param)
    (points : GuardPoints q guard target)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome q guard addMode)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard endState branchMode) :
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    addMode = false ∧ machine.InstructionStepWith q guard false true
      (decodeInst base (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)) ∧
    ∃ yes trap graph locals,
      AList.lookup ssa.functions fn = some (locals, graph) ∧
      graph.blocks.find? (·.id == yes.target) = some trap ∧ yes.arguments = [] ∧
      trap.params = [] ∧ trap.body = [] ∧
      trap.ending = .trap .overflow origin ∧
      graph.blocks.find? (·.id == edge.target) = some next ∧ next.id = edge.target ∧
      (∃ i : Nat, edge.arguments[i]? = some ⟨(sliceLoweringLanguage slice).intTy t, .value sum⟩ ∧
        next.params[i]? = some ⟨(sliceLoweringLanguage slice).intTy t, param⟩) ∧
      machine.ControlStep guard endState (lowerSSATerm base (.branch (.value flag) yes edge)) branchMode := by
  obtain ⟨locals, graph, block, idx, lookup, _, found, _, _, slot, last, op, nextFound, unique, paired⟩ := witness.stored
  have idxEq : q.instruction = idx := OccurrenceSlot.instruction.inj (points.slot.symm.trans slot)
  have baseEq := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  have fnEq : q.frame = fn := points.frame.trans witness.function
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q)
    (fnEq.symm ▸ lookup) (points.block.symm ▸ found)
  obtain ⟨bodyGuard, headerGuard⟩ := registerBlock (ssa := ssa) (q := guard)
    ((points.guardFrame.trans fnEq).symm ▸ lookup) ((points.guardBlock.trans points.block).symm ▸ found)
  obtain ⟨_, _, yes, trap, ending, yesArgs, trapMem, trapId, trapParams, trapBody, trapEnd,
    _, nextId, _, _, i, arg, bound⟩ := paired
  have addStep := (viewOutcome body header).mp add
  rw [List.getElem?_map, idxEq, op] at addStep
  have branchStep := (viewOutcome bodyGuard headerGuard).mp branch
  have guardPC : guard.instruction = block.body.length := (points.guardPC.trans (congrArg (· + 1) idxEq)).trans last
  rw [List.getElem?_map, List.getElem?_eq_none_iff.mpr (Nat.le_of_eq guardPC.symm)] at branchStep
  change _ ∧ _ at branchStep
  dsimp only
  rw [baseEq]
  have opMem := List.mem_of_getElem? op
  have defs : ∀ reg ∈ opDefs (.located origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)),
      reg ∈ graphDefs graph := fun reg mem =>
    List.mem_flatMap.mpr ⟨block, by simpa using Array.mem_of_find?_eq_some found,
      List.mem_append_right _ (List.mem_flatMap.mpr ⟨_, opMem, mem⟩)⟩
  have normal : addMode = false := by
    cases addMode with
    | false => rfl
    | true =>
      exact (Memory.addWithOverflow_virtual_cannot_exhaust
        (registerClass (fnEq.symm ▸ lookup) ⟨_, sum⟩ (defs _ (by simp [opDefs, destDefs])))
        (registerClass (fnEq.symm ▸ lookup) ⟨_, flag⟩ (defs _ (by simp [opDefs, destDefs])))
        addStep).elim
  subst addMode
  have trapFound := trapId ▸ Concrete.Memory.findBlock_of_mem unique trapMem
  refine ⟨rfl, addStep, yes, trap, graph, locals, lookup, trapFound, yesArgs, trapParams, trapBody, trapEnd,
    nextFound, nextId, ⟨i, arg, bound⟩, ?_⟩
  have lowered := branchStep.2
  change (ssa.regView (language := sliceLanguage slice)).metaView.ControlStep guard endState (lowerSSATerm (graphBase locals graph) block.ending) branchMode at lowered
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

/-- A safe source at a residual add can read its operands on either arm.
A failed operand read permits neither a step nor an overflow observation. -/
theorem ResidualSourcePoint.readArgs
    {source : Memory (sliceLoweringLanguage slice) profile} {p : SliceState slice profile}
    {inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice))} {t dst l r}
    (point : ResidualSourcePoint source p inst)
    (shape : inst.instruction.ResidualPlainAdd t dst l r) :
    ∃ values read, source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
      some (values, read) := by
  obtain ⟨block, blockAt, pc⟩ := point.fetch
  cases operands : source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p with
  | some pair => exact ⟨pair.1, pair.2, rfl⟩
  | none =>
    cases inst with
    | mk origin inst =>
      cases shape with
      | @mk op checks addresses residual =>
        have absent : source.terminalObservation p = none := by
          unfold Memory.terminalObservation
          rw [point.running]
          simp only [Bool.false_eq_true, ite_false, blockAt, bind, Option.bind, pc, Memory.instructionTrap]
          rw [operands]
        refine (point.safe p ⟨point.reached, ?_, ?_⟩).elim
        · intro next step
          obtain ⟨_, _, outcome⟩ := (Memory.execution_step_iff.mp step).exists_outcome
          have tick := outcome.instructionAt blockAt pc
          obtain ⟨_, _, _, _, _, _, _, read, _⟩ := tick
          have impossible := operands.symm.trans read
          cases impossible
        · intro observation result
          have eq := Memory.execution_result_iff.mp result
          simp [Memory.hostedResult, absent] at eq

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

/-- The continuation consumes captures in order. At each read the source
root and the renamed target operand agree on the value. -/
inductive ResidualCarryAgreement
    (target : Memory (sliceLoweringLanguage slice) profile) (base : Nat)
    (values : AList PlaceId EarlyValue) :
    List (PlaceId × ReferenceSSA.Register.TypedRead slice) → SliceState slice profile → Prop where
  | nil {q} : ResidualCarryAgreement target base values [] q
  | cons {root arg tail q} :
      (∀ value read, target.readValue (language := sliceLanguage slice) q (BIR.operand base arg).2 =
        some (value, read) → AList.lookup values root = some value) →
      (∀ value read, target.readValue (language := sliceLanguage slice) q (BIR.operand base arg).2 =
        some (value, read) → ResidualCarryAgreement target base values tail read) →
      ResidualCarryAgreement target base values ((root, arg) :: tail) q

theorem ResidualCarryAgreement.values
    {target : Memory (sliceLoweringLanguage slice) profile} {base values captures q}
    (agreement : ResidualCarryAgreement target base values captures q)
    {carried read}
    (evaluated : target.readOperands (language := sliceLanguage slice)
      (captures.map fun entry => BIR.operand base entry.2) q = some (carried, read)) :
    captures.mapM (fun entry => AList.lookup values entry.1) = some carried := by
  induction captures generalizing q carried read with
  | nil =>
    cases evaluated
    rfl
  | cons head tail ih =>
    cases agreement with
    | cons agree remaining =>
      simp only [List.map_cons, Memory.readOperands, bind, Option.bind] at evaluated
      split at evaluated
      · cases evaluated
      · rename_i first hfirst
        obtain ⟨value, afterHead⟩ := first
        have loaded := agree value afterHead hfirst
        have rest := remaining value afterHead hfirst
        dsimp only at evaluated
        cases readTail : target.readOperands (language := sliceLanguage slice)
            (tail.map fun entry => BIR.operand base entry.2) afterHead with
        | none => rw [readTail] at evaluated; cases evaluated
        | some final =>
          obtain ⟨vs, afterTail⟩ := final
          rw [readTail] at evaluated
          cases evaluated
          simp only [List.mapM_cons, loaded, ih rest readTail, bind, Option.bind]
          rfl

/-- Operand agreement at the fetched add uses the same ordered loads as
the operand derivations. Only the successful arm requires destination
readiness. A materialized write uses source safety at the fetched instruction. -/
structure ResidualAddEntry
    (source target : Memory (sliceLoweringLanguage slice) profile) (base : Nat)
    (fn : FnId) (block : BlockId) (idx : Nat) (before afterReads : SliceRho slice)
    (p q guard : SliceState slice profile) (inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice)))
    (loads : List (SSAOp (sliceLoweringLanguage slice)))
    (t : IntTy) (dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (lhs rhs : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
    (sum : SSAValue EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (flag : SSAValue EarlyTy (sliceLoweringLanguage slice).bool) : Prop where
  inputs : ∀ l r middle leftLoads rightLoads, loads = leftLoads ++ rightLoads →
    inst.instruction.ResidualPlainAdd t dst l r →
    ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) before l leftLoads lhs middle →
    ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 1) middle r rightLoads rhs afterReads →
    OperandState source target base p q l lhs ∧
    ∀ v pt qt, source.readValue (language := sliceLanguage slice) p l = some (v, pt) →
      target.readValue (language := sliceLanguage slice) q (BIR.registerRead base lhs) = some (v, qt) →
      OperandState source target base pt qt r rhs
  ready : ∀ l r, inst.instruction.ResidualPlainAdd t dst l r → ∀ x y pt,
    source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], pt) →
    checked t .add x y ≠ .error .overflow →
    (Memory.operationStore pt false).addressedValues = [] ∧
    match dst.storage with
    | .virtual => dst.logical.path = [] ∧ ∃ owners, VirtualRootReady (language := sliceLanguage slice)
        source pt (ty := (sliceLoweringLanguage slice).intTy t) dst.logical.root owners
    | .materialized => ResidualSourcePoint source p inst
  carry : ∀ l r, inst.instruction.ResidualPlainAdd t dst l r → ∀ x y pt,
    source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], pt) →
    checked t .add x y ≠ .error .overflow →
    ResidualCarryAgreement target base pt.virtualValues (residualCarries (memory := source) fn afterReads dst) guard

/-- Relate the source reads to the operands at the end of the load prefix.
Readiness is then obtained from source safety, and write readiness is obtained
only when the checked computation can succeed. -/
theorem ResidualAddEntry.ofOperandAgreement
    {source : Memory (sliceLoweringLanguage slice) profile} {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs occurrence edge next param resume}
    {p q guard : SliceState slice profile}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs occurrence edge next param resume)
    (point : ResidualSourcePoint source p inst)
    (agree : ∀ l r, inst.instruction.ResidualPlainAdd t dst l r →
      ∀ lv pt, source.readValue p l = some (lv, pt) →
        operandValue (ssa.regView (language := sliceLanguage slice)).metaView
          (SSA.baseOf (language := sliceLanguage slice) ssa fn) q lhs = some lv ∧
        ∀ rv ps qt, source.readValue pt r = some (rv, ps) →
          (ssa.regView (language := sliceLanguage slice)).metaView.readValue q
            (BIR.registerRead (SSA.baseOf (language := sliceLanguage slice) ssa fn) lhs) = some (lv, qt) →
          operandValue (ssa.regView (language := sliceLanguage slice)).metaView
            (SSA.baseOf (language := sliceLanguage slice) ssa fn) qt rhs = some rv)
    (noAddresses : ∀ l r, inst.instruction.ResidualPlainAdd t dst l r → ∀ values ps,
      source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p = some (values, ps) →
      (Memory.operationStore ps false).addressedValues = [])
    (carry : ∀ l r, inst.instruction.ResidualPlainAdd t dst l r → ∀ x y ps,
      source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
        some ([.scalar (.int t x), .scalar (.int t y)], ps) →
      checked t .add x y ≠ .error .overflow →
      ResidualCarryAgreement (ssa.regView (language := sliceLanguage slice)).metaView
        (SSA.baseOf (language := sliceLanguage slice) ssa fn) ps.virtualValues
        (residualCarries (memory := source) fn afterReads dst) guard) :
    ResidualAddEntry source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) fn block idx before afterReads p q guard inst
      loads t dst lhs rhs sum flag := by
  refine ⟨?_, ?_, carry⟩
  · intro l r _ _ _ _ shape _ _
    obtain ⟨values, after, someReads⟩ := point.readArgs shape
    simp only [Memory.readArgs, bind, Option.bind] at someReads
    split at someReads
    · cases someReads
    · rename_i first firstRead
      obtain ⟨lv, pt⟩ := first
      dsimp only at someReads firstRead
      cases secondRead : source.readValue pt r with
      | none => rw [secondRead] at someReads; cases someReads
      | some second =>
        obtain ⟨rv, ps⟩ := second
        have correspondence := agree l r shape lv pt firstRead
        refine ⟨OperandState.of_readValue firstRead correspondence.1, ?_⟩
        intro value read targetRead eq sameTarget
        obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (firstRead.symm.trans eq))
        exact OperandState.of_readValue secondRead (correspondence.2 _ _ _ secondRead sameTarget)
  · intro l r shape x y ps reads succeeds
    have noAddr := noAddresses l r shape _ _ reads
    refine ⟨noAddr, ?_⟩
    split
    · rename_i virtual
      have destination := rename.destination
      simp only [ResidualDestination, virtual] at destination
      refine ⟨destination.1, ?_⟩
      cases inst with
      | mk origin inst =>
        cases shape with
        | @mk op checks addresses residual =>
          obtain ⟨check, member, disposition, _⟩ := residual
          have active : ∃ check ∈ checks, check.disposition = .residual := ⟨check, member, disposition⟩
          have supported := residualSupportAt rename.checks rename.sourceAt active
          cases supported.1
          have safeCheck := (residual_firstTrap (slice := slice) supported.2 active t x y).trans (ite_eq_right succeeds)
          obtain ⟨_, write⟩ := residual_write_from_safe point reads safeCheck succeeds noAddr
          obtain ⟨⟨root, path⟩, storage⟩ := dst
          cases virtual
          cases destination.1
          exact VirtualRootReady.ofWrites write
    · exact point

/-- The endpoint of the selected overflow edge has no instructions or parameters. -/
structure ResidualTrapAt (rv : RegView (sliceLoweringLanguage slice) profile)
    (q : SliceState slice profile) (origin : Origin) : Prop where
  entry : q.instruction = 0
  body : rv.bodyAt q.frame q.block = some []
  header : ∃ block, rv.metaView.blockAt q = some block ∧
    block.params = [] ∧ block.ending = .trap .overflow origin

theorem ResidualTrapAt.terminalObservation {rv : RegView (sliceLoweringLanguage slice) profile}
    {q : SliceState slice profile} {origin : Origin}
    (trap : ResidualTrapAt rv q origin) (running : q.resourceExhausted = false) :
    rv.terminalObservation q =
      (do
        let .trapped status kind _ ← (sliceLanguage slice).hostedResult (.trapped .overflow origin.operation) | none
        return .trapped status kind origin.lexical
          (trapDiagnostic rv.metaView.project kind origin.operation origin.lexical)) := by
  obtain ⟨pc, body, _, found, _, ending⟩ := trap
  simp [RegView.terminalObservation, running, body, found, pc, ending] <;> rfl

/-- The decoded block fetches the ordered operand loads at the stored
positions before the add. -/
theorem InstRenames.ResidualAdd.fetchLoads
    {source : Memory (sliceLoweringLanguage slice) profile} {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs occurrence edge next param resume}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs occurrence edge next param resume) :
    ∃ body addIdx,
      occurrence.slot = .instruction addIdx ∧ loads.length ≤ addIdx ∧
      (ssa.regView (language := sliceLanguage slice)).bodyAt fn occurrence.block = some body ∧
      ∀ i < loads.length, body[addIdx - loads.length + i]? =
        loads[i]?.map (decodeRegOp (SSA.baseOf (language := sliceLanguage slice) ssa fn)) := by
  obtain ⟨locals, graph, stored, addIdx, lookup, _, found, _, _, slot, _, _, _, _, _⟩ :=
    rename.guard.stored
  have interval := rename.loadInterval locals graph stored addIdx (rename.guard.function.symm ▸ lookup) found slot
  let point : SliceState slice profile :=
    { (ssa.regView (language := sliceLanguage slice)).entryState with frame := fn, block := occurrence.block }
  have body := (registerBlock (ssa := ssa) (q := point) lookup found).1
  refine ⟨_, addIdx, slot, interval.1, body, ?_⟩
  intro i inside
  rw [List.getElem?_map, interval.fetch inside, SSA.baseOf_of_lookup lookup]

/-- Every synthetic operand load in the stored residual interval simulates
the corresponding physical read. Its temporary is virtual by construction
of the stored register definitions. -/
theorem InstRenames.ResidualAdd.simulateLoad
    {source : Memory (sliceLoweringLanguage slice) profile} {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs occurrence edge next param resume}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs occurrence edge next param resume)
    {p q after : SliceState slice profile} {ty : EarlyTy} {place : Place EarlyTy ty}
    {reg : SSAValue EarlyTy ty} {site mode exhausting scope} {addIdx i : Nat}
    (frame : q.frame = fn) (targetBlock : q.block = occurrence.block)
    (addSlot : occurrence.slot = .instruction addIdx)
    (atLoad : q.instruction = addIdx - loads.length + i)
    (load : loads[i]? = some (.synthetic site (.load mode reg place)))
    (metadata : PlacementMetadata (ssa.regView (language := sliceLanguage slice)).metaView source scope)
    (tracked : scope q.frame place.root)
    (backing : MaterializedState q p place.root)
    (tick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q after exhausting) :
    exhausting = false ∧ ∃ value read,
      source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, read) ∧
      (ssa.regView (language := sliceLanguage slice)).metaView.loadValue after
        (BIR.register (SSA.baseOf (language := sliceLanguage slice) ssa fn) reg) = some value := by
  obtain ⟨locals, graph, stored, actual, lookup, _, found, inGraph, _, slot, _, _, _, _, _⟩ :=
    rename.guard.stored
  cases Option.some.inj (congrArg (fun slot => match slot with | .instruction n => some n | _ => none)
    (slot.symm.trans addSlot))
  have interval := rename.loadInterval locals graph stored _ (rename.guard.function.symm ▸ lookup) found slot
  have inside : i < loads.length := (List.getElem?_eq_some_iff.mp load).choose
  have fetched := (interval.fetch inside).trans load
  have defInGraph : ⟨ty, reg⟩ ∈ graphDefs graph :=
    List.mem_flatMap.mpr ⟨stored, inGraph, List.mem_append_right _
      (List.mem_flatMap.mpr ⟨_, List.mem_of_getElem? fetched, .head _⟩)⟩
  have regClass := registerClass_of_def (frame.symm ▸ lookup) defInGraph
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q) (frame.symm ▸ lookup) (targetBlock.symm ▸ found)
  have targetTick := (viewOutcome body header).mp tick
  rw [List.getElem?_map, atLoad, fetched] at targetTick
  rw [SSA.baseOf_of_lookup lookup]
  exact syntheticLoad_simulates metadata tracked backing regClass targetTick

/-- An ordered target load run whose pre-load states have shared backing
with the corresponding source read states. The last target state is at
the fetched checked add. -/
inductive ResidualLoadRun
    (source : Memory (sliceLoweringLanguage slice) profile)
    (ssa : SSA (sliceLoweringLanguage slice) profile)
    (fn : FnId) (occurrence : Occurrence)
    (loads : List (SSAOp (sliceLoweringLanguage slice))) (addIdx : Nat)
    (scope : FnId → PlaceId → Prop) :
    Nat → List (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal)) →
      SliceState slice profile → SliceState slice profile → SliceState slice profile → Prop where
  | nil {p q} (frame : q.frame = fn) (block : q.block = occurrence.block) (pc : q.instruction = addIdx) :
      ResidualLoadRun source ssa fn occurrence loads addIdx scope loads.length [] p q q
  | cons {i p q intermediate endState reads exhausting site mode ty place reg}
      (frame : q.frame = fn) (block : q.block = occurrence.block)
      (pc : q.instruction = addIdx - loads.length + i)
      (load : loads[i]? = some (.synthetic site (.load (ty := ty) mode reg place)))
      (tracked : scope q.frame place.root) (backing : MaterializedState q p place.root)
      (tick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q intermediate exhausting)
      (tail : ∀ value read, source.readValue (language := sliceLanguage slice) p
          (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, read) →
        ResidualLoadRun source ssa fn occurrence loads addIdx scope (i + 1) reads read intermediate endState) :
      ResidualLoadRun source ssa fn occurrence loads addIdx scope i
        (⟨ty, mode.toMemoryRead ⟨place, .materialized⟩⟩ :: reads) p q endState

theorem InstRenames.ResidualAdd.simulateLoadPrefix
    {source : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs occurrence edge next param resume}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs occurrence edge next param resume)
    {addIdx scope i reads p q final}
    (slot : occurrence.slot = .instruction addIdx)
    (metadata : PlacementMetadata (ssa.regView (language := sliceLanguage slice)).metaView source scope)
    (run : ResidualLoadRun source ssa fn occurrence loads addIdx scope i reads p q final) :
    ∃ values read,
      source.readOperands (language := sliceLanguage slice) reads p = some (values, read) ∧
      final.frame = fn ∧ final.block = occurrence.block ∧ final.instruction = addIdx := by
  induction run with
  | nil frame block pc => exact ⟨[], _, rfl, frame, block, pc⟩
  | @cons i p q intermediate endState reads exhausting site mode ty place reg frame block pc load tracked backing tick tail ih =>
    obtain ⟨_, value, pt, evaluated, loaded⟩ :=
      rename.simulateLoad frame block slot pc load metadata tracked backing tick
    obtain ⟨values, finalRead, rest, finalFrame, finalBlock, finalPC⟩ := ih value pt evaluated
    refine ⟨value :: values, finalRead, ?_, finalFrame, finalBlock, finalPC⟩
    change (do
      let (v, after) ← source.readValue (language := sliceLanguage slice) p
        (mode.toMemoryRead ⟨place, .materialized⟩)
      let (vs, lastRead) ← source.readOperands (language := sliceLanguage slice) reads after
      some (v :: vs, lastRead)) = _
    with_unfolding_all rw [evaluated]
    change (do
      let (vs, lastRead) ← source.readOperands (language := sliceLanguage slice) reads pt
      some (value :: vs, lastRead)) = _
    with_unfolding_all rw [rest]
    rfl

/-- Simulate the fetched overflow operation and its stored guard. The true
edge witnesses the matching source trap. The false edge exposes the actual
continuation transfer, including the full argument and parameter batch. -/
theorem InstRenames.ResidualAdd.step
    {source : Memory (sliceLoweringLanguage slice) profile} {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs occurrence edge next param resume}
    {p q guard endState : SliceState slice profile} {addMode branchMode : Bool}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs occurrence edge next param resume)
    (state : ResidualAddEntry source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) fn block idx before afterReads p q guard inst loads t dst lhs rhs sum flag)
    (points : GuardPoints q guard occurrence)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome q guard addMode)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard endState branchMode) :
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    addMode = false ∧ branchMode = false ∧
    ((source.instructionTrap (language := sliceLanguage slice) p inst.instruction = some .overflow ∧
      ∃ yes, machine.Transfer (lowerEdge base yes) guard endState ∧
        ResidualTrapAt (ssa.regView (language := sliceLanguage slice)) endState inst.origin) ∨
    (∃ p', source.InstructionStep p p' false inst.instruction ∧
      ResidualDestination (language := sliceLanguage slice) inst.origin dst next param resume ∧
      machine.Transfer (lowerEdge base edge) guard endState ∧
      ResidualContinuationValues source dst base
        ((residualCarries (memory := source) fn afterReads dst).map Prod.fst) next p' endState)) := by
  dsimp only
  obtain ⟨addNormal, addStep, yes, trap, graph, locals, lookup, trapFound, yesArgs, trapParams, trapBody, trapEnd, nextFound, _, _, branchStep⟩ :=
    rename.guard.fetchSteps points add branch
  obtain ⟨_, _, _, lv, qt, rv, qu, x, y, stored, hl, hr, hx, hy, writes, advance⟩ := addStep
  change lv = .scalar (.int t x) at hx
  change rv = .scalar (.int t y) at hy
  subst lv
  subst rv
  obtain ⟨l, r, middle, leftLoads, rightLoads, shape, left, right, loadList⟩ := rename.operands
  obtain ⟨leftState, rightState⟩ := state.inputs l r middle leftLoads rightLoads loadList shape left right
  obtain ⟨pt, leftRead⟩ := left.eval leftState hl
  obtain ⟨pu, rightRead⟩ := right.eval (rightState _ _ _ leftRead hl) hr
  have reads : source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], pu) := by
    simp [Memory.readArgs, leftRead, rightRead, bind, Option.bind]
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
  obtain ⟨value, readGuard, selected, testRead, test, transfer⟩ := branchStep
  change machine.readValue guard (.copy flagPlace) = some (value, readGuard) at testRead
  obtain ⟨_, _, loaded, sameRead⟩ := (Memory.copyRead_iff ..).mp testRead
  subst readGuard
  cases Option.some.inj (loadAtGuard.symm.trans loaded)
  change some overflow = some selected at test
  cases Option.some.inj test
  have guardFrame := points.guardFrame.trans (points.frame.trans rename.guard.function)
  have baseEq : graphBase locals graph = base :=
    (SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup).symm
  have writeReady := state.ready l r shape x y pu reads
  refine ⟨addNormal, ?_⟩
  cases inst with
  | mk origin inst =>
    cases shape with
    | @mk op checks addresses residual =>
      obtain ⟨check, member, disp, trapKind⟩ := residual
      have hasResidual : ∃ c ∈ checks, c.disposition = .residual := ⟨check, member, disp⟩
      have supported := residualSupportAt rename.checks rename.sourceAt hasResidual
      cases supported.1
      by_cases fails : checked t .add x y = .error .overflow
      · have trueTransfer : machine.Transfer (lowerEdge base yes) guard endState branchMode :=
          by simpa [overflow, fails] using transfer
        have normal := registerTransfer_normal (guardFrame.symm ▸ lookup) trapFound
          (baseEq.symm ▸ trueTransfer)
        subst branchMode
        refine ⟨rfl, .inl ⟨residual_trap reads rename.checks rename.sourceAt hasResidual fails,
          yes, trueTransfer, ?_⟩⟩
        obtain ⟨values, after, header, eval, found, _, bound⟩ := trueTransfer
        have emptyRead : machine.readOperands (lowerEdge base yes).arguments guard = some ([], guard) := by
          simp [lowerEdge, yesArgs, Memory.readOperands]
        obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (emptyRead.symm.trans eval))
        obtain ⟨body, metadata⟩ := registerBlock (ssa := ssa) (q := atPoint guard yes.target 0)
          (guardFrame.symm ▸ lookup) trapFound
        cases Option.some.inj (found.symm.trans metadata)
        change machine.WriteParams (decodedHeader (graphBase locals graph) trap).params [] _ endState false at bound
        have emptyParams : (decodedHeader (graphBase locals graph) trap).params = [] := by
          simp [decodedHeader, trapParams]
        rw [emptyParams] at bound
        cases bound
        exact ⟨rfl, by simpa [trapBody, atPoint, lowerEdge] using body,
          _, metadata, emptyParams, by simp [decodedHeader, trapEnd, lowerSSATerm]⟩
      · obtain ⟨noAddresses, ready⟩ := writeReady fails
        have carried := state.carry l r (.mk ⟨check, member, disp, trapKind⟩)
          x y pu reads fails
        have transferNo : machine.Transfer (lowerEdge base edge) guard endState branchMode :=
          by simpa [overflow, fails] using transfer
        have normal := registerTransfer_normal (guardFrame.symm ▸ lookup) nextFound
          (baseEq.symm ▸ transferNo)
        subst branchMode
        refine ⟨rfl, ?_⟩
        have noAlias : sumPlace.logical.root ≠ flagPlace.logical.root := by
          obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, _, distinct, _⟩ := rename.guard.stored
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
        have returnedValues := transferNo
        obtain ⟨values, after, header, eval, found, _, bound⟩ := returnedValues
        have frame : (atPoint guard edge.target 0).frame = fn :=
          points.guardFrame.trans (points.frame.trans rename.guard.function)
        obtain ⟨_, headerFound⟩ := registerBlock (ssa := ssa) (q := atPoint guard edge.target 0)
          (frame.symm ▸ lookup) nextFound
        have headerEq := Option.some.inj (found.symm.trans headerFound)
        subst header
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
        have resultRead : machine.readValue guard (BIR.registerRead base (.value sum)) = some (wrapped, guard) := by
          cases fetched : machine.readValue guard (BIR.registerRead base (.value sum)) with
          | none => rw [fetched] at eval; cases eval
          | some pair =>
            obtain ⟨value, read⟩ := pair
            have copy : BIR.registerRead (lang := sliceLoweringLanguage slice) base (.value sum) =
                .copy sumPlace := by cases t <;> rfl
            rw [copy] at fetched
            obtain ⟨_, _, loaded, sameRead⟩ := (Memory.copyRead_iff ..).mp fetched
            subst read
            have available := virtualLoad_lookup loaded
            cases Option.some.inj (resultAtGuard.symm.trans available)
            rfl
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
          have carriedEq : some carriedValues = captures.mapM (fun c => AList.lookup pu.virtualValues c.1) :=
            (carried.values ce).symm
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
                  exact skippedCarry member)).trans carriedEq.symm
            | materialized =>
              rw [storage] at ready
              obtain ⟨ps, write⟩ := residual_write_from_safe ready reads
                (by simp [residual_firstTrap supported.2 hasResidual, fails]) fails noAddresses
              refine ⟨ps, write, ?_⟩
              have same := materializedWriteTable (show source.Writes pu ⟨dst.logical, .materialized⟩ wrapped ps from by
                cases dst with
                | mk place cls => cases storage; exact write)
              rw [same]
              exact carriedEq.symm
          obtain ⟨ps, write, sourceValues⟩ := sourceWrite
          have loaded := (loadValue_advance (m := source) ps dst).trans write.2.2.2.1
          have capturesAtSource : ((captures.map Prod.fst).mapM (AList.lookup ps.advance.virtualValues)) =
              some carriedValues := List.mapM_map.trans sourceValues
          exact .inr ⟨ps.advance, residual_step reads rename.checks rename.sourceAt hasResidual fails noAddresses write,
            rename.destination, transferNo, ⟨_, _, loaded, capturesAtSource, actualValues⟩⟩

end Execute

end Concrete.Memory.SSARenaming
