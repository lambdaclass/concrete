import Concrete.Memory.SSARenamingRoots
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

/-- Agreement of the evaluated operands at the entry to one read. Literal
evaluation has no state precondition. Nonliteral operands use either a
renamed value or the register populated by a synthetic load. -/
def OperandState (source target : Memory lang profile)
    (base : Nat) (p q : MemoryRegisters language profile) {ty : language.operands.Ty}
    (read : MemoryRead _ lang.literal ty)
    (operand : SSARead _ lang.literal ty) : Prop :=
  match read with
  | .literal _ => True
  | _ => (source.readValue (language := language) p read).map Prod.fst =
      (target.readValue q (BIR.registerRead base operand)).map Prod.fst

theorem ReadRenames.eval {source target : Memory lang profile}
    {site base p q ty} {before after : Rho language.operands.Ty lang.literal} {prefixOps}
    {read : MemoryRead _ lang.literal ty} {operand}
    (rename : ReadRenames (language := language) site before read prefixOps operand after)
    (state : OperandState source target base p q read operand)
    {v qt} (evaluated : target.readValue (language := language) q
      (BIR.registerRead base operand) = some (v, qt)) :
    ∃ pt, source.readValue (language := language) p read = some (v, pt) := by
  cases rename with
  | literal =>
    rw [BIR.registerRead, Memory.readLiteral_eq] at evaluated
    obtain ⟨value, decoded, eq⟩ := Option.map_eq_some_iff.mp evaluated
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj eq
    exact ⟨p, by rw [Memory.readLiteral_eq, decoded]; rfl⟩
  | virtualCopy _ | virtualMove _ | materializedCopy | materializedMove =>
    unfold OperandState at state
    rw [evaluated] at state
    obtain ⟨⟨_, pt⟩, read, rfl⟩ := Option.map_eq_some_iff.mp state
    exact ⟨pt, read⟩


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
      next ∈ graph.blocks.toList ∧ next.id = edge.target ∧
      (∃ i : Nat, edge.arguments[i]? = some ⟨(sliceLoweringLanguage slice).intTy t, .value sum⟩ ∧
        next.params[i]? = some ⟨(sliceLoweringLanguage slice).intTy t, param⟩) ∧
      machine.ControlStep guard endState (lowerSSATerm base (.branch (.value flag) yes edge)) := by
  obtain ⟨locals, graph, block, idx, lookup, _, found, _, _, slot, last, op, paired⟩ := witness.stored
  have idxEq : q.instruction = idx := OccurrenceSlot.instruction.inj (points.slot.symm.trans slot)
  have baseEq : SSA.baseOf (language := sliceLanguage slice) ssa fn = graphBase locals graph := by
    simp [SSA.baseOf, lookup]
  have fnEq : q.frame = fn := points.frame.trans witness.function
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q)
    (fnEq.symm ▸ lookup) (points.block.symm ▸ found)
  obtain ⟨bodyGuard, headerGuard⟩ := registerBlock (ssa := ssa) (q := guard)
    ((points.guardFrame.trans fnEq).symm ▸ lookup) ((points.guardBlock.trans points.block).symm ▸ found)
  obtain ⟨_, _, yes, trap, ending, _, trapMem, trapId, trapParams, trapBody, trapEnd,
    nextMem, nextId, _, _, i, arg, bound⟩ := paired
  have addStep := (viewOutcome body header).mp add
  rw [List.getElem?_map, idxEq, op] at addStep
  have branchStep := (viewOutcome bodyGuard headerGuard).mp branch
  have guardPC : guard.instruction = block.body.length := (points.guardPC.trans (congrArg (· + 1) idxEq)).trans last
  rw [List.getElem?_map, List.getElem?_eq_none_iff.mpr (Nat.le_of_eq guardPC.symm)] at branchStep
  change _ ∧ _ at branchStep
  dsimp only
  rw [baseEq]
  refine ⟨addStep, yes, trap, graph, locals, lookup, trapMem, trapId, trapParams, trapBody, trapEnd,
    nextMem, nextId, ⟨i, arg, bound⟩, ?_⟩
  have lowered := branchStep.2
  change (ssa.regView (language := sliceLanguage slice)).metaView.ControlStep guard endState (lowerSSATerm (graphBase locals graph) block.ending) at lowered
  rw [ending] at lowered
  exact lowered

/-- State facts at a residual add, after any synthetic operand loads.
The virtual destination is an existing source root. Its authorization is
independent of the value to be written. -/
structure ResidualVirtualState
    (source target : Memory (sliceLoweringLanguage slice) profile) (base : Nat)
    (p q guard : SliceState slice profile) (inst : MemoryInst (sliceLoweringLanguage slice))
    (t : IntTy) (dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (lhs rhs : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
    (flag : SSAValue EarlyTy (sliceLoweringLanguage slice).bool) : Prop where
  root : dst.storage = .virtual ∧ dst.logical.path = []
  inputs : ∀ l r, inst.ResidualPlainAdd t dst l r →
    OperandState source target base p q l lhs ∧
    ∀ v pt qt, source.readValue (language := sliceLanguage slice) p l = some (v, pt) →
      target.readValue (language := sliceLanguage slice) q (BIR.registerRead base lhs) = some (v, qt) →
      OperandState source target base pt qt r rhs
  ready : ∀ l r, inst.ResidualPlainAdd t dst l r → ∀ values pt,
    source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p = some (values, pt) →
    (Memory.operationStore pt false).addressedValues = [] ∧
    ∃ owners, VirtualRootReady (language := sliceLanguage slice) source pt
      (ty := (sliceLoweringLanguage slice).intTy t) dst.logical.root owners
  flagAccess :
    let root := (BIR.register (language := sliceLanguage slice) base flag).logical.root
    let view := target.ownerView (language := sliceLanguage slice) guard root ((sliceLoweringLanguage slice).bool) .owned
    Own.ownerAccess view.1 view.2 .shared = true

/-- Simulate the fetched overflow operation and its stored guard. The true
edge witnesses the matching source trap. The false edge exposes the actual
continuation transfer, including the full argument and parameter batch. -/
theorem InstRenames.ResidualAdd.virtual_step
    {source : Memory (sliceLoweringLanguage slice) profile} {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs occurrence edge next param resume}
    {p q guard endState : SliceState slice profile}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs occurrence edge next param resume)
    (state : ResidualVirtualState source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) p q guard inst.instruction t dst lhs rhs flag)
    (points : GuardPoints q guard occurrence)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome q guard false)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard endState false) :
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    (source.instructionTrap (language := sliceLanguage slice) p inst.instruction = some .overflow ∧
      ∃ yes, machine.Transfer (lowerEdge base yes) guard endState ∧
        ssa.GuardAt (language := sliceLanguage slice) occurrence t inst.origin) ∨
    (∃ p', source.InstructionStep p p' false inst.instruction ∧
      resume dst.logical.root = some ⟨(sliceLoweringLanguage slice).intTy t, .value param⟩ ∧
      machine.Transfer (lowerEdge base edge) guard endState) := by
  dsimp only
  obtain ⟨addStep, yes, trap, graph, locals, _, _, _, _, _, _, _, _, _, branchStep⟩ :=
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
  obtain ⟨noAddresses, owners, ready⟩ := state.ready l r shape _ _ reads
  obtain ⟨storage, path⟩ := state.root
  have destination := rename.destination
  unfold ResidualDestination at destination
  rw [storage] at destination
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  let machine := (ssa.regView (language := sliceLanguage slice)).metaView
  let flagPlace := BIR.register (language := sliceLanguage slice) base flag
  let overflow := decide (checked t .add x y = .error .overflow)
  change machine.WriteParams [⟨_, BIR.register base sum⟩, ⟨_, flagPlace⟩]
    [.scalar (.int t (wrapping t .add x y)), .scalar (.bool overflow)] qu stored false at writes
  have flagStored : machine.loadValue stored flagPlace = some (.scalar (.bool overflow)) := by
    cases writes with
    | cons _ _ tail =>
      cases tail with
      | cons _ write done =>
        cases done
        exact write.2.2.2.1
  have loadAtGuard : machine.loadValue guard flagPlace = some (.scalar (.bool overflow)) := by
    rw [advance]
    exact (PlacementMetadata.loadValue (m := machine) (s := machine)
      ⟨fun _ _ => rfl, rfl, rfl, rfl, rfl⟩ stored stored.block (stored.instruction + 1) flagPlace _).symm.trans flagStored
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
      · have placeEq : dst = ⟨⟨dst.logical.root, []⟩, .virtual⟩ := by
          cases dst with
          | mk logical cls =>
            cases logical with
            | mk root fields =>
              cases path
              cases storage
              rfl
        have write := ready.writes (.scalar (.int t (wrapping t .add x y)))
        rw [← placeEq] at write
        exact .inr ⟨_, residual_step reads rename.checks rename.sourceAt hasResidual fails noAddresses write,
          destination.2, by simpa [overflow, fails] using transfer⟩

end Execute

end Concrete.Memory.SSARenaming
