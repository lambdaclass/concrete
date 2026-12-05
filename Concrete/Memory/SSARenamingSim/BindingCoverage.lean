import Concrete.Memory.SSARenamingSim.Operands
import Concrete.Memory.DefinitelyBound

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface ReferenceSSA SSARenamingCheck

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- The checker only keeps virtual names whose source binding survives
the instruction prefix. -/
def RhoWithin (rho : Rho language.operands.Ty lang.literal)
    (available : PlaceId → language.operands.Ty → Prop) : Prop :=
  ∀ root ty arg, rho root = some ⟨ty, arg⟩ → available root ty

private theorem RhoWithin.forget
    {rho : Rho language.operands.Ty lang.literal} {available root}
    (within : RhoWithin rho available) :
    letI := language.typeDecidableEq
    RhoWithin (updateRho rho root none) (BindingEvent.after available [.forget root]) := by
  letI := language.typeDecidableEq
  intro name ty arg bound
  by_cases same : name = root
  · simp [updateRho, same] at bound
  · simpa [BindingEvent.after, BindingEvent.scanFact, Ne.symm same] using
      within name ty arg (by simpa [updateRho, same] using bound)

private theorem RhoWithin.write
    {rho : Rho language.operands.Ty lang.literal} {available root ty operand}
    (within : RhoWithin rho available) :
    letI := language.typeDecidableEq
    RhoWithin (updateRho rho root (some ⟨ty, operand⟩)) (BindingEvent.after available [.write root ty]) := by
  letI := language.typeDecidableEq
  intro name tp arg bound
  by_cases same : name = root
  · subst name
    have eq : ty = tp := congrArg Sigma.fst (Option.some.inj ((ite_eq_left rfl).symm.trans bound))
    simpa [BindingEvent.after, BindingEvent.scanFact] using eq
  · simpa [BindingEvent.after, BindingEvent.scanFact, Ne.symm same] using
      within name tp arg (by simpa [updateRho, same] using bound)

theorem ReadRenames.within {site before after ty ops operand} {read : MemoryRead _ lang.literal ty}
    {available} (rename : ReadRenames (language := language) site before read ops operand after)
    (within : RhoWithin before available) :
    letI := language.typeDecidableEq
    RhoWithin after (BindingEvent.after available read.bindingEvents) := by
  letI := language.typeDecidableEq
  cases rename with
  | literal | virtualCopy | materializedCopy | materializedMove => exact within
  | virtualMove => exact within.forget

private theorem DestRenames.within {before after ty dest} {dst : MemoryPlace _ ty} {available}
    (rename : DestRenames (language := language) (lang := lang) before dst dest after)
    (within : RhoWithin before available) :
    letI := language.typeDecidableEq
    RhoWithin after (BindingEvent.after available dst.bindingWrites) := by
  letI := language.typeDecidableEq
  cases rename with
  | materialized => exact within
  | virtual => exact within.write

private theorem TransferDestRenames.within {before after ty origin operand ops origins}
    {dst : MemoryPlace _ ty} {available}
    (rename : TransferDestRenames (language := language) (lang := lang) before origin dst operand ops origins after)
    (within : RhoWithin before available) :
    letI := language.typeDecidableEq
    RhoWithin after (BindingEvent.after available dst.bindingWrites) := by
  letI := language.typeDecidableEq
  cases rename with
  | materialized => exact within
  | virtual => exact within.write

private theorem BindingsRename.within {before after fields ops available}
    (rename : BindingsRename (language := language) (lang := lang) before fields ops after)
    (within : RhoWithin before available) :
    letI := language.typeDecidableEq
    RhoWithin after (BindingEvent.after available (fields.flatMap fun field => field.2.2.bindingWrites)) := by
  letI := language.typeDecidableEq
  induction rename generalizing available with
  | nil => exact within
  | cons head _ ih =>
    rw [List.flatMap_cons, BindingEvent.after_append]
    exact ih (head.within within)

private theorem CallDestRenames.within {before after dst dest available}
    (rename : CallDestRenames (language := language) (lang := lang) before dst dest after)
    (within : RhoWithin before available) :
    letI := language.typeDecidableEq
    RhoWithin after (BindingEvent.after available (dst.toList.flatMap fun d => d.2.bindingWrites)) := by
  letI := language.typeDecidableEq
  cases rename with
  | none => exact within
  | some rename => simpa only [Option.toList_some, List.flatMap_cons, List.flatMap_nil, List.append_nil] using rename.within within

private theorem AggregateRenames.within {before after ty aggregate} {src : MemoryPlace _ ty} {available}
    (rename : AggregateRenames (language := language) (lang := lang) before src aggregate after)
    (within : RhoWithin before available) :
    letI := language.typeDecidableEq
    RhoWithin after (BindingEvent.after available
      ((if language.operands.isCopy ty then MemoryRead.copy src
        else (MemoryRead.move src : MemoryRead _ lang.literal ty)).bindingEvents)) := by
  letI := language.typeDecidableEq
  cases rename with
  | materialized =>
    split <;> exact within
  | virtual =>
    split
    · exact within
    · exact within.forget

private theorem OperandsRename.within {site i before after src ops dst available}
    (rename : OperandsRename (language := language) (lang := lang) site i before src ops dst after)
    (within : RhoWithin before available) :
    letI := language.typeDecidableEq
    RhoWithin after (BindingEvent.after available (src.flatMap fun row => row.2.bindingEvents)) := by
  letI := language.typeDecidableEq
  induction rename generalizing available with
  | nil => exact within
  | cons head _ ih =>
    rw [List.flatMap_cons, BindingEvent.after_append]
    exact ih (head.within within)

private def argumentEvents {types} (args : Args (MemoryRead _ lang.literal) types) :
    List (BindingEvent language.operands.Ty) :=
  (MemoryInst.op (lang := {lang with operation := fun _ _ _ => Unit}) (opcode := .read)
    (⟨⟨⟨0⟩, []⟩, .materialized⟩ : MemoryPlace _ lang.bool) () args).bindingEvents language.operands.isCopy

private theorem argumentEvents_cons {ty types} {r : MemoryRead _ lang.literal ty}
    {rs : Args (MemoryRead _ lang.literal) types} :
    argumentEvents (.cons r rs) = r.bindingEvents ++ argumentEvents rs := by
  unfold argumentEvents MemoryInst.bindingEvents
  exact List.append_assoc _ _ _

private theorem ArgsRename.within {site i before after types ops dst available} {args : Args (MemoryRead _ lang.literal) types}
    (rename : ArgsRename (language := language) (lang := lang) site i before args ops dst after)
    (within : RhoWithin before available) :
    letI := language.typeDecidableEq
    RhoWithin after (BindingEvent.after available (argumentEvents args)) := by
  letI := language.typeDecidableEq
  induction rename generalizing available with
  | nil => exact within
  | cons head _ ih =>
    rw [argumentEvents_cons, BindingEvent.after_append]
    exact ih (head.within within)

theorem InstRenames.within {source : Memory lang profile} {fn block pc before after inst ops origins available}
    (rename : InstRenames (language := language) source fn block pc before inst ops origins after)
    (within : RhoWithin before available) :
    letI := language.typeDecidableEq
    RhoWithin after (BindingEvent.after available (inst.instruction.bindingEvents language.operands.isCopy)) := by
  letI := language.typeDecidableEq
  cases rename with
  | bind read dst | assign read dst =>
    simp only [MemoryInst.bindingEvents, BindingEvent.after_append]
    exact dst.within (read.within within)
  | operation _ args dst =>
    have aligned := dst.within (args.within within)
    have empty : (⟨⟨⟨0⟩, []⟩, .materialized⟩ : MemoryPlace _ lang.bool).bindingWrites = [] := rfl
    simpa only [argumentEvents, MemoryInst.bindingEvents, empty, List.append_nil, BindingEvent.after_append] using aligned
  | call args dst =>
    simp only [MemoryInst.bindingEvents, BindingEvent.after_append]
    exact dst.within (args.within within)
  | destructure read dst =>
    simp only [MemoryInst.bindingEvents, BindingEvent.after_append]
    exact dst.within (read.within within)
  | addWithOverflow lhs rhs dst flag _ =>
    simp only [MemoryInst.bindingEvents, BindingEvent.after_append]
    exact flag.within (dst.within (rhs.within (lhs.within within)))
  | beginMaterialized | beginVirtual => exact within
  | endMaterialized | endVirtual => exact within.forget

variable {slice : Slice}

theorem slotsWithin {slots : List (PlaceId × EarlyTy)} {params : List (Sigma (SSAValue EarlyTy))}
    {available : PlaceId → EarlyTy → Prop}
    (types : slots.map Prod.snd = params.map Sigma.fst)
    (covers : ∀ slot ∈ slots, available slot.1 slot.2) :
    RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
      (Register.envFromSlots slots params) available := by
  induction slots generalizing params with
  | nil => intro root ty arg bound; cases bound
  | cons head tail ih =>
    cases params with
    | nil => intro root ty arg bound; cases bound
    | cons param rest =>
      obtain ⟨root, ty⟩ := head
      obtain ⟨actualTy, reg⟩ := param
      have equal := List.cons.inj types
      cases equal.1
      intro name argTy arg bound
      change (if name = root then some ⟨ty, .value reg⟩
        else Register.envFromSlots tail rest name) = some ⟨argTy, arg⟩ at bound
      split at bound
      · rename_i same
        subst name
        have sameTy := congrArg Sigma.fst (Option.some.inj bound)
        exact Eq.mp (congrArg (available root) sameTy) (covers (root, ty) (.head _))
      · exact ih equal.2 (fun slot h => covers slot (.tail _ h)) name argTy arg bound

private theorem ParamsRename.within {before params args after dests values}
    (rename : ParamsRename (slice := slice) before params args after dests values)
    {available : PlaceId → EarlyTy → Prop}
    (prior : RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) before available)
    (parameters : ∀ row ∈ params, row.2.storage = .virtual → available row.2.logical.root row.1) :
    RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) after available := by
  induction rename with
  | nil => exact prior
  | virtual _ ih =>
    rename_i root ty value
    intro key argTy arg member
    unfold updateRho at member
    split at member
    · rename_i same
      subst key
      have sameTy := congrArg Sigma.fst (Option.some.inj member)
      exact Eq.mp (congrArg (available root) sameTy) (parameters _ (.head _) rfl)
    · exact ih (fun row member virtual => parameters row (.tail _ member) virtual) key argTy arg member
  | materialized _ ih =>
    exact ih (fun row member virtual => parameters row (.tail _ member) virtual)

theorem SlotsRead.within {before : Register.Env slice} {slots args}
    {available : PlaceId → EarlyTy → Prop}
    (reads : SlotsRead before slots args)
    (prior : RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) before available) :
    ∀ slot ∈ slots, available slot.1 slot.2 := by
  induction reads with
  | nil => intro slot member; cases member
  | cons bound _ ih =>
    intro slot member
    rcases List.mem_cons.mp member with rfl | rest
    · exact prior _ _ _ bound
    · exact ih slot rest

theorem EntryRenames.headWithin {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {fn witness src entry}
    (entryRenaming : EntryRenames source ssa fn witness)
    (lookup : source.graphAt fn = some src)
    (found : src.blocks.find? (·.id == src.entry) = some entry)
    (unique : VirtualParamDestinations entry.params) :
    RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) (witness.entryRho src.entry)
      (Memory.pointBindings (language := sliceLanguage slice) src entry 0) := by
  obtain ⟨_, graph, _, block, _, head, edge, updated, dests, values, slots, graphAt, _, fetched, _, _, _, _, _, _, _, params,
    _, _, _, types, forwarded, image⟩ := entryRenaming
  cases Option.some.inj (graphAt.symm.trans lookup)
  cases Option.some.inj (fetched.symm.trans found)
  rw [image]
  refine slotsWithin types (SlotsRead.within forwarded (ParamsRename.within params (fun _ _ _ impossible => ?_) ?_))
  · cases impossible
  · intro row member virtual
    exact Memory.pointBindings_param (language := sliceLanguage slice) unique member virtual

/-- The exact source point justifies every named virtual binding in a
checked segment. The route is static and can be saved across calls. -/
def BindingRoute {profile : Profile} (source : EarlyMem slice profile)
    (p : MemoryRegisters (sliceLanguage slice) profile) (block : EarlyMemBlock slice)
    (rho : Register.Env slice) : Prop :=
  ∃ graph, source.graphAt p.frame = some graph ∧
    RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) rho
      (Memory.pointBindings (language := sliceLanguage slice) graph block p.instruction)

theorem BindingRoute.atHead {profile : Profile} {source : EarlyMem slice profile}
    {p : MemoryRegisters (sliceLanguage slice) profile} {block : EarlyMemBlock slice} {rho graph}
    (atGraph : source.graphAt p.frame = some graph) (pc : p.instruction = 0)
    (within : RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) rho
      (Memory.pointBindings (language := sliceLanguage slice) graph block 0)) :
    BindingRoute source p block rho := by
  refine ⟨graph, atGraph, ?_⟩
  rw [pc]
  exact within

theorem BindingRoute.advance {profile : Profile} {source : EarlyMem slice profile}
    {p p' : MemoryRegisters (sliceLanguage slice) profile} {block : EarlyMemBlock slice}
    {inst before after ops origins}
    (route : BindingRoute source p block before)
    (fetch : block.body[p.instruction]? = some inst)
    (frame : p'.frame = p.frame) (pc : p'.instruction = p.instruction + 1)
    (rename : InstRenames (language := sliceLanguage slice) source p.frame block.id p.instruction before inst ops origins after) :
    BindingRoute source p' block after := by
  obtain ⟨graph, atGraph, within⟩ := route
  refine ⟨graph, frame.symm ▸ atGraph, ?_⟩
  have bindings := Memory.pointBindings_succ (language := sliceLanguage slice) (graph := graph) fetch
  exact Eq.mp (congrArg (RhoWithin (language := sliceLanguage slice) after)
    (bindings.symm.trans (congrArg (Memory.pointBindings graph block) pc.symm))) (rename.within within)

theorem BindingRoute.backed {profile : Profile} {source : EarlyMem slice profile}
    {p : MemoryRegisters (sliceLanguage slice) profile} {block : EarlyMemBlock slice} {rho}
    (route : BindingRoute source p block rho)
    (found : source.blockAt p = some block) (pc : p.instruction ≤ block.body.length)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (declared : RhoDeclared source p.frame rho)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    Memory.BindingsBacked source p (fun root ty => ∃ arg, rho root = some ⟨ty, arg⟩) := by
  obtain ⟨graph, atGraph, within⟩ := route
  have atBlock : graph.blocks.find? (·.id == p.block) = some block := by
    unfold Memory.blockAt at found
    rw [atGraph] at found
    exact found
  intro root ty binding
  obtain ⟨arg, member⟩ := binding
  obtain ⟨tyAt, classAt⟩ := declared root ty arg member
  obtain ⟨_, loaded⟩ :=
    Memory.definitelyBound_reached handoff.promotion reached atGraph atBlock pc (within root ty arg member)
  exact ⟨tyAt, classAt, Memory.VirtualBacking.of_load loaded⟩

theorem InstRenames.ResidualAdd.within {profile : Profile} {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs label pc edge next param resume}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs ⟨fn, label, .instruction pc⟩ edge next param resume)
    {available : PlaceId → EarlyTy → Prop}
    (within : RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) before available) :
    letI := (sliceLanguage slice).typeDecidableEq
    RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) resume
      (BindingEvent.after available (inst.instruction.bindingEvents (sliceLanguage slice).operands.isCopy)) := by
  letI := (sliceLanguage slice).typeDecidableEq
  obtain ⟨l, r, middle, leftLoads, rightLoads, shape, left, right, _⟩ := rename.operands
  let carried := residualCarries (memory := source) fn afterReads dst
  let slots := carried.map fun entry => (entry.1, entry.2.1)
  let params := (Register.allocFreshParams (slots.map Prod.snd) (param.id + 1)).1
  let armed := BindingEvent.after (BindingEvent.after available l.bindingEvents) r.bindingEvents
  have sourceReads : RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) afterReads armed :=
    right.within (left.within within)
  have retained : RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
      (Register.envFromSlots slots params) armed := by
    refine slotsWithin (slice := slice) (slots := slots) (params := params)
      (Register.allocFreshParams_types _ _).symm ?_
    intro slot member
    obtain ⟨⟨root, ty, arg⟩, captured, rfl⟩ := List.mem_map.mp member
    exact sourceReads root ty arg (Register.carryBindings_lookup captured)
  obtain ⟨_, _, updated, _⟩ := rename.continuation
  change resume = (if dst.storage = .virtual then
    Register.Env.set (Register.envFromSlots slots params) dst.logical.root ⟨_, .value param⟩
    else Register.envFromSlots slots params) at updated
  have consumed : BindingEvent.after available (inst.instruction.bindingEvents (sliceLanguage slice).operands.isCopy) =
      BindingEvent.after armed dst.bindingWrites := by
    obtain ⟨origin, instruction⟩ := inst
    cases shape
    let leftEvents : List (BindingEvent EarlyTy) := l.bindingEvents
    let rightEvents : List (BindingEvent EarlyTy) := r.bindingEvents
    let destEvents : List (BindingEvent EarlyTy) := dst.bindingWrites
    change BindingEvent.after available ((leftEvents ++ (rightEvents ++ [])) ++ destEvents) = _
    rw [List.append_nil, BindingEvent.after_append available (leftEvents ++ rightEvents), BindingEvent.after_append]
  have final : RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
      (if dst.storage = .virtual then
        Register.Env.set (Register.envFromSlots slots params) dst.logical.root ⟨_, .value param⟩
        else Register.envFromSlots slots params) (BindingEvent.after armed dst.bindingWrites) := by
    cases storage : dst.storage
    · have write : dst.bindingWrites = [.write dst.logical.root ((sliceLoweringLanguage slice).intTy t)] := by
        change (match dst.storage with
          | .virtual => [BindingEvent.write (Ty := EarlyTy) dst.logical.root ((sliceLoweringLanguage slice).intTy t)]
          | .materialized => []) = _
        rw [storage]
        rfl
      exact Eq.mp (congrArg (RhoWithin (language := sliceLanguage slice)
        (Register.Env.set (Register.envFromSlots slots params) dst.logical.root ⟨_, .value param⟩))
        (congrArg (BindingEvent.after armed) write.symm)) retained.write
    · have write : dst.bindingWrites = [] := by
        change (match dst.storage with
          | .virtual => [BindingEvent.write (Ty := EarlyTy) dst.logical.root ((sliceLoweringLanguage slice).intTy t)]
          | .materialized => []) = _
        rw [storage]
        rfl
      exact Eq.mp (congrArg (RhoWithin (language := sliceLanguage slice) (Register.envFromSlots slots params))
        (congrArg (BindingEvent.after armed) write.symm)) retained
  exact Eq.mp (congrArg (RhoWithin (language := sliceLanguage slice) resume) consumed.symm)
    (Eq.mp (congrArg (fun rho => RhoWithin (language := sliceLanguage slice) rho
      (BindingEvent.after armed dst.bindingWrites)) updated.symm) final)

theorem BindingRoute.residualAdvance {profile : Profile} {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {p nextState : MemoryRegisters (sliceLanguage slice) profile} {block : EarlyMemBlock slice}
    {before afterReads inst loads t dst sum flag lhs rhs label pc edge next param resume}
    (binding : BindingRoute source p block before)
    (fetch : block.body[p.instruction]? = some inst)
    (frame : nextState.frame = p.frame) (counter : nextState.instruction = p.instruction + 1)
    (rename : InstRenames.ResidualAdd source ssa p.frame p.block p.instruction before afterReads inst loads
      t dst sum flag lhs rhs ⟨p.frame, label, .instruction pc⟩ edge next param resume) :
    BindingRoute source nextState block resume := by
  obtain ⟨graph, atGraph, within⟩ := binding
  refine ⟨graph, frame.symm ▸ atGraph, ?_⟩
  have bindings := Memory.pointBindings_succ (language := sliceLanguage slice) (graph := graph) fetch
  exact Eq.mp (congrArg (RhoWithin (language := sliceLanguage slice) resume)
    (bindings.symm.trans (congrArg (Memory.pointBindings graph block) counter.symm))) (rename.within within)

end Concrete.Memory.SSARenaming
