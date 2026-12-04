import Concrete.Memory.SSARenamingSim.Operands
import Concrete.Memory.SSARenamingSim.Parameters

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open _root_.Concrete.Memory.SSARenamingCheck ReferenceSSA ReferenceSSA.Register

section Transport

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Relocating the two instruction cursors preserves the frame data
that the local relation describes. -/
theorem InstructionPoint.relocate {source target : Memory lang profile}
    {base rho p q} (point : InstructionPoint source target base rho p q)
    (src dst : BlockId) (leftPC rightPC : Nat) :
    InstructionPoint source target base rho (atPoint p src leftPC) (atPoint q dst rightPC) := by
  refine ⟨⟨point.frame, point.metadata, ?_, ?_, ?_, point.sourceUnique, point.targetUnique,
    point.sourceUnaddressed, point.sharedRanges, point.sharedBytes, point.sourceLiveUnique,
    point.targetLiveUnique, point.sourceVirtualUnallocated, point.targetUnaddressed,
    point.targetOwnershipBounded, point.sourceInitializedLive, point.sharedIdentity⟩, ?_⟩
  · intro root tracked
    rcases point.backing root tracked with ⟨frame, live, initialized, moved, ranges,
      zero, bytes, addresses, next, own⟩
    exact ⟨frame, live, initialized, moved, ranges, zero, bytes, addresses, next, own⟩
  · intro root cls
    obtain ⟨zero, addresses, fields⟩ := point.sourceDetached root cls
    exact ⟨zero, addresses, fields⟩
  · intro root cls
    obtain ⟨zero, addresses, fields⟩ := point.targetDetached root cls
    exact ⟨zero, addresses, fields⟩
  · intro root ty operand lookup
    exact point.virtual root ty operand lookup

private def literalOperands (reads : List (Sigma (MemoryRead language.operands.Ty lang.literal))) : Prop :=
  ∀ read ∈ reads, ∃ lit, read.2 = .literal lit

private theorem OperandsRename.replayLiterals {source target : Memory lang profile}
    {p q ps : MemoryRegisters language profile} {base site start before after reads loads args values}
    (rename : OperandsRename (language := language) site start before reads loads args after)
    (literals : literalOperands (language := language) (lang := lang) reads)
    (read : source.readOperands reads p = some (values, ps)) :
    loads = [] ∧ after = before ∧ ps = p ∧
      target.readOperands (args.map (BIR.operand base)) q = some (values, q) := by
  induction rename generalizing p q ps values with
  | nil =>
    cases Option.some.inj read
    exact ⟨rfl, rfl, rfl, rfl⟩
  | @cons pos before middle after loads tail reads args ty operand arg head rest ih =>
    obtain ⟨literal, termEq⟩ := literals _ (.head _)
    change operand = .literal literal at termEq
    have renamed : ReadRenames (language := language) (site pos) before
        (.literal literal) loads arg middle := termEq ▸ head
    have noLoads := renamed.loads_eq_nil (by intro _; constructor <;> intro impossible <;> cases impossible)
    have argEq := renamed.literalOperand
    have middleEq := renamed.literalEnvironment
    obtain ⟨⟨value, afterRead⟩, evaluated, states⟩ := Option.bind_eq_some_iff.mp read
    obtain ⟨⟨tailValues, last⟩, tailRead, eq⟩ := Option.bind_eq_some_iff.mp states
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj eq)
    have sourceRead := (Memory.readLiteral_eq source p literal).symm.trans (termEq ▸ evaluated)
    obtain ⟨actual, decoded, stored⟩ := Option.map_eq_some_iff.mp sourceRead
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj stored
    obtain ⟨rfl, rfl, rfl, evaluatedTail⟩ := ih (fun read mem => literals read (.tail _ mem)) tailRead
    have targetRead := (Memory.readLiteral_eq target q literal).trans
      (congrArg (Option.map (fun v => (v, q))) decoded)
    refine ⟨by simp [noLoads], middleEq, rfl, ?_⟩
    rw [argEq]
    change (do
      let (v, state) ← target.readValue q (.literal literal)
      let (vs, final) ← target.readOperands (args.map (BIR.operand base)) state
      some (v :: vs, final)) = some (actual :: tailValues, q)
    rw [targetRead]
    change (do
      let (vs, final) ← target.readOperands (args.map (BIR.operand base)) q
      some (actual :: vs, final)) = some (actual :: tailValues, q)
    rw [evaluatedTail]
    rfl

private theorem OperandsRename.types {site pos before after reads loads args}
    (rename : OperandsRename (language := language) (lang := lang) site pos before reads loads args after) :
    args.map Sigma.fst = reads.map Sigma.fst := by
  induction rename with
  | nil => rfl
  | cons _ _ ih => rw [List.map_cons, List.map_cons, ih]

end Transport

private theorem literalPhysicalParameters {slice : Slice}
    {env after : ReferenceSSA.Register.Env slice} {params args dests values}
    (rename : ParamsRename env params args after dests values)
    (physical : physicalParameters (language := sliceLanguage slice) params) :
    (dests.map fun d => (⟨d.1, ⟨d.2, .materialized⟩⟩ : Sigma (MemoryPlace EarlyTy))) = params ∧
      values = args ∧ after = env := by
  induction rename with
  | nil => exact ⟨rfl, rfl, rfl⟩
  | virtual _ _ =>
    cases (physical _ (.head _))
  | materialized _ ih =>
    obtain ⟨same, valuesEq, envEq⟩ := ih (fun param member => physical param (.tail _ member))
    exact ⟨by simp only [List.map_cons, same], by rw [valuesEq], envEq⟩

theorem emptySlots {slice : Slice}
    {slots : List (PlaceId × EarlyTy)} {args}
    (reads : SlotsRead (ReferenceSSA.Register.Env.empty (slice := slice)) slots args) :
    slots = [] ∧ args = [] := by
  cases reads with
  | nil => exact ⟨rfl, rfl⟩
  | cons bound _ => cases bound

private theorem slotsReadNil {slice : Slice}
    {env : ReferenceSSA.Register.Env slice} {slots : List (PlaceId × EarlyTy)}
    (reads : SlotsRead env slots []) : slots = [] := by
  cases reads
  rfl

private theorem InstructionPoint.emptyEnvironment {slice : Slice} {profile : Profile}
    {source target : ReferenceSSA.EarlyMem slice profile} {base rho p q}
    (point : InstructionPoint source target base rho p q) :
    InstructionPoint source target base (ReferenceSSA.Register.Env.empty (slice := slice)) p q :=
  ⟨point.toInstructionBacking, fun _ _ _ impossible => nomatch impossible⟩

theorem emptyJump {slice : Slice} {profile : Profile}
    {target : ReferenceSSA.EarlyMem slice profile} {q : MemoryRegisters (sliceLanguage slice) profile}
    {block header} (existsBlock : target.blockAt (atPoint q block 0) = some header) (noParams : header.params = []) :
    target.Transfer ⟨block, []⟩ q (atPoint q block 0) false := by
  refine ⟨[], q, header, rfl, existsBlock, ?_, ?_⟩
  · rw [noParams]
    rfl
  · rw [noParams]
    exact .nil _

/-- Run both stored jumps and the physical parameter transfer of a literal
edge. A refusal is exposed at the synthetic transfer where it occurs. -/
theorem EdgeRenames.literalPhysicalJump {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn locals graph witness site argSite before src dst}
    (rename : EdgeRenames source fn graph witness site argSite before src dst)
    (function : AList.lookup ssa.functions fn = some (locals, graph))
    (emptyIncoming : dst.arguments = [])
    (arguments : ∀ read ∈ src.arguments, ∃ lit, read.2 = .literal lit)
    {p q next : MemoryRegisters (sliceLanguage slice) profile} {atBlock mode}
    (fetched : graph.blocks.find? (·.id == q.block) = some atBlock)
    (ending : atBlock.ending = .jump dst)
    (frame : q.frame = fn)
    (pc : q.instruction = atBlock.body.length)
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (physical : ∀ header, source.blockAt {p with block := src.target} = some header →
      physicalParameters (language := sliceLanguage slice) header.params)
    (nonempty : src.arguments ≠ [])
    (sourceStep : source.Transfer src p next mode) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ glueArrival glueExit,
      view.StepOutcome q glueArrival false ∧ view.StepOutcome glueArrival glueExit mode ∧
      (mode = false → ∃ targetNext, view.StepOutcome glueExit targetNext false ∧
        InstructionPoint source view.metaView base (witness.entryRho src.target) next targetNext) := by
  dsimp only
  obtain ⟨sourceGraph, sourceTarget, glue, head, outgoing, carried, loads, args, afterReads, updated,
    dests, values, glueSlots, headSlots, sourceFunction, sourceFound, glueFound, headFound, _, _,
    glueEnding, glueTypes, headTypes, incoming, carries, _, operands, parameters, glueBody,
    outgoingReads, _, _, entry⟩ := rename.route
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  have baseEq : base = graphBase (language := sliceLanguage slice) locals graph := SSA.baseOf_of_lookup (language := sliceLanguage slice) function
  obtain ⟨runtimeValues, ps, runtimeBlock, evaluated, runtimeFound, types, writes⟩ := sourceStep
  have foundSource : source.blockAt {p with block := src.target} = some sourceTarget := by
    unfold Memory.blockAt
    change (source.graphAt p.frame).bind (fun graph => graph.blocks.find? (·.id == src.target)) = _
    rw [point.frame, frame, sourceFunction]
    exact sourceFound
  cases Option.some.inj (runtimeFound.symm.trans foundSource)
  have checkedParams := physical _ foundSource
  obtain ⟨paramEq, argsEq, updatedEq⟩ := literalPhysicalParameters parameters checkedParams
  have noGlueSlots : glueSlots = [] := slotsReadNil (emptyIncoming ▸ incoming)
  have noGlueParams : glue.params = [] :=
    List.map_eq_nil_iff.mp (glueTypes.symm.trans (congrArg (List.map Prod.snd) noGlueSlots))
  have noGlueEnv : carried = ReferenceSSA.Register.Env.empty :=
    carries.trans (congrArg (fun slots => ReferenceSSA.Register.envFromSlots slots glue.params) noGlueSlots)
  let glueArrival := atPoint q dst.target 0
  have glueFetch := registerBlock (ssa := ssa) (q := glueArrival) (frame.symm ▸ function) glueFound
  have glueHeader : (decodedHeader (language := sliceLanguage slice) (graphBase (language := sliceLanguage slice) locals graph) glue).params = [] := by
    change List.map _ glue.params = []
    rw [noGlueParams]
    rfl
  have lowerIncoming : lowerEdge (language := sliceLanguage slice) base dst =
      (⟨dst.target, []⟩ : CFGEdge (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal))) := by
    change (⟨dst.target, dst.arguments.map (BIR.operand (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) base)⟩ : CFGEdge _) = _
    rw [emptyIncoming]
    rfl
  have targetIncoming : view.metaView.Transfer (lowerEdge base dst) q glueArrival false :=
    lowerIncoming.symm ▸ emptyJump glueFetch.2 glueHeader
  have sourcePoint := registerBlock (ssa := ssa) (q := q) (frame.symm ▸ function) fetched
  have entered : view.StepOutcome q glueArrival false := by
    apply (viewOutcome sourcePoint.1 sourcePoint.2).mpr
    have absent : atBlock.body[atBlock.body.length]? = none :=
      List.getElem?_eq_none_iff.mpr (Nat.le_refl _)
    let decode := decodeRegOp (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
      (graphBase (language := sliceLanguage slice) locals graph)
    have noOp : (atBlock.body.map decode)[q.instruction]? = none :=
      List.getElem?_map.trans (congrArg (Option.map decode)
        ((congrArg (fun pc => atBlock.body[pc]?) pc).trans absent))
    have targetControl : view.metaView.ControlStep q glueArrival
        (lowerSSATerm (graphBase (language := sliceLanguage slice) locals graph) atBlock.ending) false := by
      rw [ending, ← baseEq]
      exact targetIncoming
    exact noOp.symm ▸ (show q.instruction = (atBlock.body.map decode).length ∧
      view.metaView.ControlStep q glueArrival (lowerSSATerm (graphBase
        (language := sliceLanguage slice) locals graph) atBlock.ending) false from
      ⟨pc.trans (List.length_map (as := atBlock.body) decode).symm, targetControl⟩)
  obtain ⟨loadsEq, afterReadsEq, rfl, readGlue⟩ :=
    operands.replayLiterals (target := view.metaView) (base := base) (q := glueArrival) arguments evaluated
  have noDestsEmpty : dests ≠ [] := by
    intro eq
    have noSourceParams : sourceTarget.params = [] := paramEq.symm.trans (congrArg (List.map fun d : Sigma (Place EarlyTy) =>
      (⟨d.1, ⟨d.2, .materialized⟩⟩ : Sigma (MemoryPlace EarlyTy))) eq)
    have empty := List.map_eq_nil_iff.mp (types.trans (congrArg (List.map Sigma.fst) noSourceParams))
    exact nonempty empty
  have noBodyPrefix : glue.body = [.synthetic site (.transfer dests values)] := by
    rw [glueBody, loadsEq]
    have notEmpty : dests.isEmpty = false := by cases dests <;> simp_all
    unfold ReferenceSSA.Register.transferOps
    rw [notEmpty]
    rfl
  have noHeadEnv : updated = ReferenceSSA.Register.Env.empty :=
    updatedEq.trans (afterReadsEq.trans noGlueEnv)
  obtain ⟨noHeadSlots, noOutgoingArgs⟩ := emptySlots (noHeadEnv ▸ outgoingReads)
  have noHeadParams : head.params = [] :=
    List.map_eq_nil_iff.mp (headTypes.symm.trans (congrArg (List.map Prod.snd) noHeadSlots))
  have enteredPoint := (point.relocate src.target dst.target 0 0).emptyEnvironment
  obtain ⟨glueSaved, targetWrites, afterWrites⟩ := enteredPoint.materializedParamOutcome checkedParams writes
  let glueExit := glueSaved.advance
  have glueBodyFetched : view.bodyAt glueArrival.frame glueArrival.block =
      some (glue.body.map (decodeRegOp (language := sliceLanguage slice) (graphBase (language := sliceLanguage slice) locals graph))) := glueFetch.1
  have transfer : view.StepOutcome glueArrival glueExit mode := by
    have bodyFound := glueBodyFetched.trans (congrArg (fun ops =>
      some (ops.map (decodeRegOp (language := sliceLanguage slice)
        (graphBase (language := sliceLanguage slice) locals graph)))) noBodyPrefix)
    apply (viewOutcome bodyFound glueFetch.2).mpr
    change view.opStep glueArrival glueExit
      (decodeRegOp (graphBase (language := sliceLanguage slice) locals graph) (.synthetic site (.transfer dests values))) mode
    rw [← baseEq]
    refine ⟨runtimeValues, glueArrival, glueSaved, ?_, ?_, ?_, rfl⟩
    · exact argsEq.symm ▸ readGlue
    · refine List.map_map.trans ?_
      exact ((congrArg (List.map Sigma.fst) argsEq).trans (operands.types.trans types)).trans
        ((congrArg (List.map Sigma.fst) paramEq.symm).trans List.map_map)
    · exact paramEq.symm ▸ targetWrites
  refine ⟨glueArrival, glueExit, entered, transfer, ?_⟩
  intro _
  have savedPosition := paramOutcomePoint targetWrites
  have exitFrame : glueExit.frame = fn := savedPosition.2.2.1.trans frame
  have exitBlock : glueExit.block = dst.target := savedPosition.1
  let targetNext := atPoint glueExit outgoing.target 0
  have headFetch := registerBlock (ssa := ssa) (q := targetNext) (exitFrame.symm ▸ function) headFound
  have headHeader : (decodedHeader (language := sliceLanguage slice) (graphBase (language := sliceLanguage slice) locals graph) head).params = [] := by
    change List.map _ head.params = []
    rw [noHeadParams]
    rfl
  have glueExitFetch := registerBlock (ssa := ssa) (q := glueExit) (exitFrame.symm ▸ function) (exitBlock.symm ▸ glueFound)
  have lowerOutgoing : lowerEdge (language := sliceLanguage slice) base outgoing =
      (⟨outgoing.target, []⟩ : CFGEdge (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal))) := by
    change (⟨outgoing.target, outgoing.arguments.map (BIR.operand (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) base)⟩ : CFGEdge _) = _
    rw [noOutgoingArgs]
    rfl
  have onward : view.metaView.Transfer (lowerEdge base outgoing) glueExit targetNext false :=
    lowerOutgoing.symm ▸ emptyJump headFetch.2 headHeader
  have forwarded : view.StepOutcome glueExit targetNext false := by
    have bodyFound := glueExitFetch.1.trans (congrArg (fun ops =>
      some (ops.map (decodeRegOp (language := sliceLanguage slice)
        (graphBase (language := sliceLanguage slice) locals graph)))) noBodyPrefix)
    apply (viewOutcome bodyFound glueExitFetch.2).mpr
    have exitPC : glueExit.instruction = 1 := congrArg (· + 1) savedPosition.2.1
    rw [exitPC]
    refine ⟨rfl, ?_⟩
    change view.metaView.ControlStep glueExit targetNext
      (lowerSSATerm (graphBase (language := sliceLanguage slice) locals graph) glue.ending) false
    rw [glueEnding, ← baseEq]
    exact onward
  have finalPoint := (afterWrites.advanceTarget.relocate next.block outgoing.target next.instruction 0)
  rw [atPoint_self] at finalPoint
  have environment : witness.entryRho src.target = ReferenceSSA.Register.Env.empty :=
    entry.trans (congrArg (fun slots => ReferenceSSA.Register.envFromSlots slots head.params) noHeadSlots)
  exact ⟨targetNext, forwarded, environment.symm ▸ finalPoint⟩

private theorem declaredParameters {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {fn graph header}
    (handoff : memory.HandoffWF (language := sliceLanguage slice))
    (found : memory.graphAt fn = some graph)
    (headerMem : header ∈ graph.blocks.toList) :
    ∀ row ∈ header.params, PlaceChecked memory fn row.2 := by
  obtain ⟨⟨locals, actual⟩, lookup, equal⟩ := Option.map_eq_some_iff.mp found
  change actual = graph at equal
  subst actual
  have function := AList.lookup_mem lookup
  intro row member
  have placeMem : row ∈ MemoryBlock.promotionPlaces header := List.mem_append_left _ (List.mem_append_left _ member)
  have whole := handoff.promotion.2.2.2.1.1 _ function header headerMem row placeMem
  have storage := (handoff.promotion.2.2.2.1.2.2 _ function header headerMem row placeMem).1
  have valid := (handoff.promotion.1 _ function header headerMem).1 row member
  simp only [placeValid] at valid
  cases declaration : AList.lookup locals row.2.logical.root with
  | none => simp [declaration] at valid
  | some rootTy =>
    refine ⟨rootTy, ?_, ?_, ?_, whole⟩
    · unfold Memory.rootType
      rw [lookup]
      exact declaration
    · unfold Memory.classAt
      cases storageTable : AList.lookup memory.storage fn with
      | none => simp [storageTable, AList.lookup] at storage
      | some classes => simpa [storageTable] using storage
    · intro flat
      simpa [declaration, flat] using valid

theorem EdgeRenames.declared {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {fn graph witness site argSite before src dst}
    (edge : EdgeRenames memory fn graph witness site argSite before src dst)
    (handoff : memory.HandoffWF (language := sliceLanguage slice))
    (prior : RhoDeclared memory fn before) :
    RhoDeclared memory fn (witness.entryRho src.target) := by
  obtain ⟨srcGraph, header, glue, head, _, carried, _, _, afterReads, _, _, _, glueSlots, headSlots,
    srcFound, headerFound, _, _, _, _, _, glueTypes, headTypes, intoGlue, glueEnv, _, reads, params,
    _, intoHead, _, _, headEnv⟩ := edge.route
  have inGlue : RhoDeclared memory fn carried :=
    glueEnv.symm ▸ SlotsRead.declared intoGlue prior glue.params glueTypes
  have after : RhoDeclared memory fn afterReads := by
    intro root ty operand bound
    exact inGlue root ty operand (reads.lookupBefore bound)
  have headerMem : header ∈ srcGraph.blocks.toList := by
    simpa using Array.mem_of_find?_eq_some headerFound
  rw [headEnv]
  exact SlotsRead.declared intoHead
    (ParamsRename.declared params after (declaredParameters handoff srcFound headerMem))
    head.params headTypes

private theorem ParamsRename.noncopyArgument {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {fn before after params args dests values}
    (rename : ParamsRename (slice := slice) before params args after dests values)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (checked : ∀ row ∈ params, PlaceChecked source fn row.2)
    {arg} (member : arg ∈ args) (linear : (sliceLanguage slice).operands.isCopy arg.1 = false) :
    arg ∈ values := by
  induction rename with
  | nil => cases member
  | virtual tail ih =>
    rcases List.mem_cons.mp member with rfl | later
    · obtain ⟨_, declared, cls, typed, _⟩ := checked _ (.head _)
      have copy := Concrete.Memory.virtualRootType_copy handoff cls declared
      rw [typed rfl] at copy
      cases linear.symm.trans copy
    · exact ih (fun row present => checked row (.tail _ present)) later
  | materialized tail ih =>
    rcases List.mem_cons.mp member with rfl | later
    · exact .head _
    · exact .tail _ (ih (fun row present => checked row (.tail _ present)) later)

/-- A non-Copy parameter register supplies a materialized destination. The
decoded transfer consumes that whole register before writing its destination. -/
theorem ParamsRename.noncopyRegisterVacant {slice : Slice} {profile : Profile}
    {source target : EarlyMem slice profile} {fn before after params args dests values}
    (rename : ParamsRename (slice := slice) before params args after dests values)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (checked : ∀ row ∈ params, PlaceChecked source fn row.2)
    {ty} {reg : SSAValue EarlyTy ty} (member : ⟨ty, .value reg⟩ ∈ args)
    (linear : (sliceLanguage slice).operands.isCopy ty = false)
    {base p next runtimeValues} (unique : p.initialized.Nodup)
    (read : target.readOperands (language := sliceLanguage slice)
      (values.map (BIR.operand (language := sliceLanguage slice) (lang := EarlyLowering slice) base)) p = some (runtimeValues, next)) :
    (BIR.register (language := sliceLanguage slice) base reg).logical.root ∉ next.initialized := by
  have used := ParamsRename.noncopyArgument rename handoff checked member linear
  have decoded := List.mem_map_of_mem (f := BIR.operand (language := sliceLanguage slice) (lang := EarlyLowering slice) base) used
  have decodedMove :
      BIR.operand (language := sliceLanguage slice) (lang := EarlyLowering slice) base ⟨ty, .value reg⟩ =
        ⟨ty, .move (BIR.register (language := sliceLanguage slice) base (ty := ty) reg)⟩ := by
    simp only [BIR.operand, BIR.registerRead, linear, Bool.false_eq_true, ↓reduceIte]
  have moved := Eq.mp (congrArg (fun operand =>
    operand ∈ values.map (BIR.operand (language := sliceLanguage slice) (lang := EarlyLowering slice) base))
    decodedMove) decoded
  exact readOperands_move_vacant rfl unique moved read


variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem InstructionBacking.writeRegisterParams
    {source target : Memory lang profile} {base p q}
    {params : List (Sigma (SSAValue language.operands.Ty))}
    {values : List language.operands.Val}
    (point : InstructionBacking source target p q)
    (types : params.length = values.length)
    (unique : (params.map (·.2.id)).Nodup)
    (declarations : ∀ row ∈ params,
      let root := (BIR.register (language := language) base row.2).logical.root
      target.rootType q.frame root = some row.1 ∧ target.classAt q.frame root = some .virtual ∧
        ((AList.lookup target.mutableLocals q.frame).getD []).contains root = true)
    (available : ∀ row ∈ params,
      q.initialized.contains (BIR.register (language := language) base row.2).logical.root = true →
      language.operands.isCopy row.1 = true) :
    ∃ done, target.WriteParams (params.map fun row => ⟨row.1, BIR.register base row.2⟩)
      values q done false ∧ InstructionBacking source target p done ∧
      ∀ root ∈ done.initialized, root ∈ q.initialized ∨
        ∃ row ∈ params, root = (BIR.register (language := language) base row.2).logical.root := by
  induction params generalizing q values with
  | nil =>
    cases values with
    | nil => exact ⟨q, .nil _, point, fun _ member => .inl member⟩
    | cons _ _ => cases types
  | cons row rest ih =>
    cases values with
    | nil => cases types
    | cons value values =>
      obtain ⟨ty, reg⟩ := row
      obtain ⟨declared, virtual, mutable⟩ := declarations _ (.head _)
      obtain ⟨saved, write⟩ := registerParam_of_available declared virtual mutable
        (point.targetDetached _ virtual) point.targetOwnershipBounded (available _ (.head _))
      have backing := point.afterTargetDefinition virtual write
      have frame := backing.frame.symm.trans point.frame
      have remaining : ∀ row ∈ rest,
          saved.initialized.contains (BIR.register (language := language) base row.2).logical.root = true →
          language.operands.isCopy row.1 = true := by
        intro next member initialized
        rcases registerParam_initialized_subset virtual write _
          (List.contains_iff_mem.mp initialized) with old | new
        · exact available next (.tail _ member) (List.contains_iff_mem.mpr old)
        · have ids := Nat.add_left_cancel (congrArg PlaceId.id new)
          have inTail : next.2.id ∈ rest.map (·.2.id) := List.mem_map_of_mem member
          rw [ids] at inTail
          exact ((List.nodup_cons.mp unique).1 inTail).elim
      obtain ⟨done, tail, related, initializes⟩ := ih backing (Nat.succ.inj types)
        (List.nodup_cons.mp unique).2
        (fun item mem => frame.symm ▸ declarations item (.tail _ mem)) remaining
      have initialized (root) (member : root ∈ done.initialized) :
          root ∈ q.initialized ∨ ∃ row ∈ ⟨ty, reg⟩ :: rest,
            root = (BIR.register (language := language) base row.2).logical.root := by
        rcases initializes root member with old | ⟨item, inRest, eq⟩
        · rcases registerParam_initialized_subset virtual write root old with prior | head
          · exact .inl prior
          · exact .inr ⟨_, .head _, head⟩
        · exact .inr ⟨item, .tail _ inRest, eq⟩
      cases write with
      | cons begin wrote endWrite =>
        cases endWrite
        exact ⟨done, .cons begin wrote tail, related, initialized⟩

/-- A stored header accepts matching values whenever its non-Copy registers are
vacant. Its written registers, classes and types come from SSA formation. -/
theorem registerParams_of_coverage
    {source : Memory lang profile} {ssa : SSA lang profile} {fn locals graph header}
    {p q : MemoryRegisters language profile} {values}
    (formed : ssa.WF (language := language))
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    (headerMem : header ∈ graph.blocks.toList)
    (frame : q.frame = fn)
    (point : InstructionBacking source (ssa.regView (language := language)).metaView p q)
    (coverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView
      (graphBase locals graph) q)
    (size : header.params.length = values.length) :
    ∃ done, (ssa.regView (language := language)).metaView.WriteParams
      (header.params.map (fun row => ⟨row.1, BIR.register (graphBase locals graph) row.2⟩))
      values q done false ∧ InstructionBacking source (ssa.regView (language := language)).metaView p done ∧
      ((∀ row ∈ header.params, language.operands.isCopy row.1 = true) →
        LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) done) := by
  have definitions : ∀ row ∈ header.params, row ∈ graphDefs graph :=
    fun row mem => List.mem_flatMap.mpr ⟨header, headerMem, List.mem_append_left _ mem⟩
  have unique := formed.1.formed.defsNodup _ (AList.lookup_mem found)
  have distinct : (header.params.map (·.2.id)).Nodup := by
    obtain ⟨pre, post, split⟩ := List.append_of_mem headerMem
    simp only [graphDefs, split, List.flatMap_append, List.flatMap_cons, blockDefs,
      List.map_append, List.nodup_append] at unique
    exact unique.2.1.1.1
  have ready : ∀ row ∈ header.params,
      let target := (ssa.regView (language := language)).metaView
      let root := (BIR.register (language := language) (graphBase locals graph) row.2).logical.root
      target.rootType q.frame root = some row.1 ∧ target.classAt q.frame root = some .virtual ∧
        ((AList.lookup target.mutableLocals q.frame).getD []).contains root = true := by
    intro row member
    have defn := definitions row member
    obtain ⟨ty, reg⟩ := row
    exact ⟨frame.symm ▸ registerType_of_def found unique defn,
      frame.symm ▸ registerClass_of_def found defn,
      frame.symm ▸ registerMutable_of_def found defn⟩
  obtain ⟨done, writes, related, initializes⟩ := point.writeRegisterParams size distinct ready
    (fun row member initialized => coverage.available (ready row member).1 initialized)
  refine ⟨done, writes, related, ?_⟩
  intro allCopy ty reg declared linear
  apply Bool.eq_false_iff.mpr
  intro occupied
  have sameFrame := related.frame.symm.trans point.frame
  rcases initializes _ (List.contains_iff_mem.mp occupied) with old | ⟨row, member, rootEq⟩
  · have vacant := coverage ty reg (sameFrame ▸ declared) linear
    have impossible := (List.contains_iff_mem.mpr old).symm.trans vacant
    cases impossible
  · have typed := (ready row member).1
    rw [sameFrame, rootEq] at declared
    cases Option.some.inj (declared.symm.trans typed)
    cases linear.symm.trans (allCopy row member)

private theorem readOperands_resultLength
    {target : Memory lang profile} {q read : MemoryRegisters language profile} {operands values}
    (evaluated : target.readOperands operands q = some (values, read)) :
    operands.length = values.length := by
  induction operands generalizing q values with
  | nil =>
    cases evaluated
    rfl
  | cons arg rest ih =>
    obtain ⟨⟨_, middle⟩, first, pending⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨_, done⟩, tail, equal⟩ := Option.bind_eq_some_iff.mp pending
    cases Option.some.inj equal
    exact congrArg Nat.succ (ih tail)

/-- Execute the receiving half of a stored edge after the decoded operands
have run. Formation supplies its target and argument types, and all
destination writes are to the declared registers of the destination block. -/
theorem registerTransfer_of_reads
    {source : Memory lang profile} {ssa : SSA lang profile} {fn locals graph parent edge}
    {p q read : MemoryRegisters language profile} {values}
    (formed : ssa.WF (language := language))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (frame : q.frame = fn)
    (parentMem : parent ∈ graph.blocks.toList)
    (edgeMem : edge ∈ Terminator.successors parent.ending)
    (evaluated : (ssa.regView (language := language)).metaView.readOperands
      (edge.arguments.map (BIR.operand (graphBase locals graph))) q = some (values, read))
    (point : InstructionBacking source (ssa.regView (language := language)).metaView p read)
    (coverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) read) :
    ∃ done, (ssa.regView (language := language)).metaView.Transfer (lowerEdge (graphBase locals graph) edge) q done false ∧
      InstructionBacking source (ssa.regView (language := language)).metaView p done ∧
      ((∀ operand ∈ edge.arguments, language.operands.isCopy operand.1 = true) →
        LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) done) := by
  let program := (RegisterIR.ssa ssa).normalize
  have function : (fn, locals, normalizeSSAGraph graph) ∈ program.functions := by
    exact List.mem_map_of_mem (AList.lookup_mem lookup)
  obtain ⟨_, _, _, _, _, _, _, _, _, _, graphFormed⟩ := formed.1
  obtain ⟨_, _, nodes, _, _, _, _, _, blockFormed⟩ := graphFormed _ function
  have normalizedParent :
      ⟨parent.id, parent.params, parent.body, RegTerminator.ofSSA parent.ending, parent.boundaryOrigins⟩
        ∈ (normalizeSSAGraph graph).blocks :=
    List.mem_map_of_mem parentMem
  have normalizedEdge : edge ∈ (RegTerminator.ofSSA parent.ending).successors := by
    cases ending : parent.ending <;> simp_all [RegTerminator.ofSSA,
      RegTerminator.successors, Terminator.successors]
  obtain ⟨normalizedNext, nextMem, nextId, nextTypes⟩ :=
    (blockFormed _ normalizedParent).1 edge normalizedEdge
  obtain ⟨next, nextMember, sameNext⟩ := List.mem_map.mp nextMem
  subst normalizedNext
  have unique : (graph.blocks.toList.map Block.id).Nodup := by
    simpa [normalizeSSAGraph, List.map_map, Function.comp_def] using nodes
  have found : graph.blocks.find? (·.id == edge.target) = some next :=
    nextId ▸ Concrete.Memory.findBlock_of_mem unique nextMember
  have received := (registerBlock (ssa := ssa) (q := atPoint q edge.target 0) (frame.symm ▸ lookup) found).2
  let arrived := atPoint read edge.target 0
  have arrivedFrame : arrived.frame = fn := (Memory.readOperands_frame evaluated).frame.trans frame
  have empty : InstructionPoint source (ssa.regView (language := language)).metaView
      (graphBase locals graph) (fun _ => none) p read := ⟨point, nofun⟩
  have arrivedPoint := (empty.relocate p.block edge.target p.instruction 0).toInstructionBacking
  rw [atPoint_self] at arrivedPoint
  have arrivedCoverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView
      (graphBase locals graph) arrived := coverage
  have size : next.params.length = values.length := by
    have argsLength := congrArg List.length nextTypes
    simp only [List.length_map] at argsLength
    have valuesLength := readOperands_resultLength evaluated
    rw [List.length_map] at valuesLength
    exact argsLength.symm.trans valuesLength
  obtain ⟨done, writes, related, vacant⟩ := registerParams_of_coverage formed lookup nextMember arrivedFrame
    arrivedPoint arrivedCoverage size
  refine ⟨done, ⟨values, read, decodedHeader (graphBase locals graph) next,
    evaluated, received, ?_, writes⟩, related, ?_⟩
  · change (edge.arguments.map (BIR.operand (graphBase locals graph))).map Sigma.fst =
    (next.params.map fun row => ⟨row.1, BIR.register (language := language) (graphBase locals graph) row.2⟩).map Sigma.fst
    simpa [List.map_map, Function.comp_def, BIR.operand] using nextTypes
  · intro allCopy
    apply vacant
    intro row member
    have tyMember : row.1 ∈ next.params.map Sigma.fst := List.mem_map_of_mem member
    rw [← nextTypes] at tyMember
    obtain ⟨operand, found, same⟩ := List.mem_map.mp tyMember
    exact same ▸ allCopy operand found

/-- Advance from a fetched SSA jump after evaluating its decoded arguments. -/
theorem registerJump_of_reads
    {source : Memory lang profile} {ssa : SSA lang profile} {fn locals graph parent edge}
    {p q read : MemoryRegisters language profile} {values}
    (formed : ssa.WF (language := language))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (frame : q.frame = fn)
    (fetched : graph.blocks.find? (·.id == q.block) = some parent)
    (pc : q.instruction = parent.body.length)
    (jump : parent.ending = .jump edge)
    (evaluated : (ssa.regView (language := language)).metaView.readOperands
      (edge.arguments.map (BIR.operand (graphBase locals graph))) q = some (values, read))
    (point : InstructionBacking source (ssa.regView (language := language)).metaView p read)
    (coverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) read) :
    ∃ next, (ssa.regView (language := language)).StepOutcome q next false ∧
      (ssa.regView (language := language)).metaView.Transfer (lowerEdge (graphBase locals graph) edge) q next false ∧
      InstructionBacking source (ssa.regView (language := language)).metaView p next ∧
      ((∀ operand ∈ edge.arguments, language.operands.isCopy operand.1 = true) →
        LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) next) := by
  have parentMem : parent ∈ graph.blocks.toList := by
    simpa using Array.mem_of_find?_eq_some fetched
  have taken : edge ∈ Terminator.successors parent.ending := by
    rw [jump]
    exact .head _
  obtain ⟨next, transfer, related, vacant⟩ := registerTransfer_of_reads formed lookup frame
    parentMem taken evaluated point coverage
  obtain ⟨bodyAt, blockAt⟩ := registerBlock (ssa := ssa) (frame.symm ▸ lookup) fetched
  refine ⟨next, (viewOutcome bodyAt blockAt).mpr ?_, transfer, related, vacant⟩
  have absent : (parent.body.map (decodeRegOp (graphBase locals graph)))[q.instruction]? = none := by
    rw [pc]
    apply List.getElem?_eq_none_iff.mpr
    simp
  rw [absent]
  refine ⟨by simpa using pc, ?_⟩
  change (ssa.regView (language := language)).metaView.ControlStep q next
    (lowerSSATerm (graphBase locals graph) parent.ending) false
  rw [jump]
  exact transfer

end Concrete.Memory.SSARenaming
