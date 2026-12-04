import Concrete.Memory.SSARenamingSteps

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

def physicalParameters (params : List (Sigma (MemoryPlace language.operands.Ty))) : Prop :=
  ∀ parameter ∈ params, parameter.2.storage = .materialized

private def trackedParameters (source : Memory lang profile) (fn : FnId)
    (params : List (Sigma (MemoryPlace language.operands.Ty))) : Prop :=
  ∀ parameter ∈ params, ∃ rootTy, source.rootType fn parameter.2.logical.root = some rootTy ∧
    source.classAt fn parameter.2.logical.root = some .materialized

private theorem parameterOpenFrame {source : Memory lang profile}
    {p opened : MemoryRegisters language profile} {root ceiling}
    (started : if p.live.contains root then opened = p else source.Begins p root opened ceiling) :
    opened.frame = p.frame := by
  split at started
  · exact congrArg (fun (state : MemoryRegisters language profile) => state.frame) started
  · exact (beginsPoint started).2.2.1

private theorem trackedParameters_of_writes {source : Memory lang profile}
    {params values p done ceiling}
    (physical : physicalParameters (language := language) params)
    (writes : source.WriteParams params values p done false ceiling) :
    trackedParameters source p.frame params := by
  generalize normal : false = mode at writes
  induction writes with
  | nil => intro _ member; cases member
  | @cons ty place params value values state opened saved next exhausting ceiling began wrote tail ih =>
    have openedFrame := parameterOpenFrame began
    have savedFrame := (writesPoint wrote).2.2.1.trans openedFrame
    intro param member
    rcases List.mem_cons.mp member with rfl | inRest
    · obtain ⟨rootTy, typed, classified⟩ := write_tracked wrote
      exact ⟨rootTy, openedFrame ▸ typed, openedFrame ▸
        (classified.trans (congrArg some (physical _ (.head _))))⟩
    · have contingent : physicalParameters (language := language) params :=
        fun param member => physical param (.tail _ member)
      exact savedFrame ▸ ih contingent normal param inRest
  | exhausted => cases normal

private theorem freshLayouts_agree {source target : Memory lang profile} {fn live live' roots}
    (metadata : PlacementMetadata target source (fun f root =>
      ∃ ty, source.rootType f root = some ty ∧ source.classAt f root = some .materialized))
    (tracked : ∀ root ∈ roots, ∃ ty, source.rootType fn root = some ty ∧
      source.classAt fn root = some .materialized)
    (liveAgreement : ∀ root ∈ roots, root ∈ live ↔ root ∈ live') :
    source.freshLayoutsFrom fn live roots = target.freshLayoutsFrom fn live' roots := by
  induction roots generalizing live live' with
  | nil => rfl
  | cons root rest ih =>
    have track := tracked root (.head _)
    have targetClass := (metadata.classes _ _ track).trans track.choose_spec.2
    have tailTrack (r) (mem : r ∈ rest) := tracked r (.tail _ mem)
    have tailLive (r) (mem : r ∈ rest) := liveAgreement r (.tail _ mem)
    by_cases h : root ∈ live
    · have h' := (liveAgreement root (.head _)).mp h
      simpa only [Memory.freshLayoutsFrom, h, h', ite_true] using ih tailTrack tailLive
    · have h' : ¬root ∈ live' := fun present => h ((liveAgreement root (.head _)).mpr present)
      have tail' : ∀ r ∈ rest, r ∈ root :: live ↔ r ∈ root :: live' := by
        intro r member
        simp only [List.mem_cons, tailLive r member]
      simp only [Memory.freshLayoutsFrom, h, h', ite_false, track.choose_spec.2,
        targetClass, ite_true, metadata.layoutAt, ih tailTrack tail']

private theorem freshLayouts_params {source target : Memory lang profile}
    {base rho p q params}
    (point : InstructionPoint source target base rho p q)
    (tracked : trackedParameters source p.frame params) :
    source.freshLayouts p (params.map fun param => param.2.logical.root) =
      target.freshLayouts q (params.map fun param => param.2.logical.root) := by
  unfold Memory.freshLayouts
  rw [← point.frame]
  refine freshLayouts_agree point.metadata ?_ ?_
  · intro root member
    obtain ⟨param, inParams, rfl⟩ := List.mem_map.mp member
    exact tracked param inParams
  · intro root member
    obtain ⟨param, inParams, rfl⟩ := List.mem_map.mp member
    have agrees := (point.backing _ (tracked _ inParams)).live
    rw [← List.contains_iff_mem, ← List.contains_iff_mem, agrees]

private theorem replayMaterializedParams {source target : Memory lang profile}
    {base rho p q params values next mode ceiling}
    (point : InstructionPoint source target base rho p q)
    (tracked : trackedParameters source p.frame params)
    (physical : physicalParameters (language := language) params)
    (writes : source.WriteParams params values p next mode ceiling) :
    ∃ targetNext, target.WriteParams params values q targetNext mode ceiling ∧
      InstructionPoint source target base rho next targetNext := by
  induction writes generalizing q with
  | nil => exact ⟨q, .nil q, point⟩
  | @cons ty place rest value values state opened saved next exhausting ceiling started written tail ih =>
    have placeClass := physical _ (.head _)
    obtain ⟨logical, storage⟩ := place
    change storage = .materialized at placeClass
    subst storage
    have trackedRoot := tracked _ (.head _)
    have live := (point.backing logical.root trackedRoot).live
    obtain ⟨targetOpen, begins, atOpen⟩ :
        ∃ targetOpen, (if q.live.contains logical.root then targetOpen = q
          else target.Begins q logical.root targetOpen ceiling) ∧
          InstructionPoint source target base rho opened targetOpen := by
      by_cases h : state.live.contains logical.root = true
      · have eq := (ite_eq_left h) ▸ started
        subst opened
        exact ⟨q, by rw [← live, ite_eq_left h], point⟩
      · have left := (ite_eq_right h) ▸ started
        obtain ⟨targetOpen, right, next⟩ := point.afterMaterializedBegin trackedRoot left
        exact ⟨targetOpen, by rw [← live, ite_eq_right h]; exact right, next⟩
    obtain ⟨targetSaved, wrote, atSaved⟩ := atOpen.afterMaterializedWrite written
    have savedFrame := (writesPoint written).2.2.1.trans (parameterOpenFrame started)
    obtain ⟨targetNext, restWrites, done⟩ := ih atSaved
      (fun param member => savedFrame.symm ▸ tracked param (.tail _ member))
      (fun param member => physical param (.tail _ member))
    exact ⟨targetNext, .cons begins wrote restWrites, done⟩
  | @exhausted ty place params value values state noSpace =>
    have layouts := freshLayouts_params point tracked
    have fit : source.ParamSpaceFits (⟨ty, place⟩ :: params) state ↔
        target.ParamSpaceFits (⟨ty, place⟩ :: params) q := by
      unfold Memory.ParamSpaceFits
      rw [layouts, point.sharedBytes]
    exact ⟨q, .exhausted (fun can => noSpace (fit.mpr can)), point⟩

/-- Replay an entire physical parameter batch, including an infeasible
reservation that leaves the outer step to report resource exhaustion. -/
theorem InstructionPoint.materializedParamOutcome {source target : Memory lang profile}
    {base rho p q params values next mode}
    (point : InstructionPoint source target base rho p q)
    (physical : physicalParameters (language := language) params)
    (outcome : source.ParamOutcome params values p next mode) :
    ∃ targetNext, target.ParamOutcome params values q targetNext mode ∧
      InstructionPoint source target base rho next targetNext := by
  cases mode
  · exact replayMaterializedParams point (trackedParameters_of_writes physical outcome) physical outcome
  · obtain ⟨failed, ⟨checkpoint, validNext, valid⟩, noSpace⟩ := outcome
    have tracked := trackedParameters_of_writes physical valid
    have layouts := freshLayouts_params point tracked
    have ceiling : source.transferCeiling p (params.map fun param => param.2.logical.root) =
        target.transferCeiling q (params.map fun param => param.2.logical.root) := by
      unfold Memory.transferCeiling
      rw [layouts]
    have fit : source.ParamSpaceFits params p ↔ target.ParamSpaceFits params q := by
      unfold Memory.ParamSpaceFits
      rw [layouts, point.sharedBytes]
    obtain ⟨targetNext, failure, related⟩ := replayMaterializedParams point tracked physical failed
    obtain ⟨hypothetical, successful, _⟩ := replayMaterializedParams point tracked physical valid
    have checkpoint' := (point.metadata.symm.sharedCheckpoint point.frame point.sharedRanges point.sharedBytes).mp checkpoint
    exact ⟨targetNext, ⟨failure, ⟨ceiling ▸ checkpoint', hypothetical, ceiling ▸ successful⟩,
      fun can => noSpace (fit.mpr can)⟩, related⟩

open ReferenceSSA ReferenceSSA.Register _root_.Concrete.Memory.SSARenamingCheck

/-- An environment binding names a declared virtual root of the indicated type. -/
def RhoDeclared (memory : Memory lang profile)
    (fn : FnId) (rho : Rho language.operands.Ty lang.literal) : Prop :=
  ∀ root ty operand, rho root = some ⟨ty, operand⟩ →
    memory.rootType fn root = some ty ∧ memory.classAt fn root = some .virtual

theorem RhoDeclared.copy {memory : Memory lang profile} {fn rho}
    (declared : RhoDeclared (language := language) memory fn rho)
    (handoff : memory.HandoffWF (language := language))
    {root ty operand} (bound : rho root = some ⟨ty, operand⟩) :
    language.operands.isCopy ty = true :=
  let facts := declared root ty operand bound
  Concrete.Memory.virtualRootType_copy handoff facts.2 facts.1

private theorem RhoDeclared.insert
    {memory : Memory lang profile} {fn} {rho : Rho language.operands.Ty lang.literal} {root ty operand}
    (prior : RhoDeclared memory fn rho)
    (typed : memory.rootType fn root = some ty ∧ memory.classAt fn root = some .virtual) :
    RhoDeclared memory fn (updateRho rho root (some ⟨ty, operand⟩)) := by
  intro key tp read bound
  unfold updateRho at bound
  split at bound
  · rename_i same
    subst key
    cases Option.some.inj bound
    exact typed
  · exact prior key tp read bound

theorem ParamsRename.declared {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {fn} {before after : Env slice} {places args dests values}
    (rename : ParamsRename before places args after dests values)
    (prior : RhoDeclared memory fn before)
    (checked : ∀ row ∈ places, PlaceChecked memory fn row.2) :
    RhoDeclared memory fn after := by
  revert prior checked
  induction rename with
  | nil => intro prior _; exact prior
  | virtual tail ih =>
    intro prior checked
    obtain ⟨declared, typed, virtual, flat, _⟩ := checked _ (.head _)
    have same := flat rfl
    exact (ih prior (fun row member => checked row (.tail _ member))).insert
      ⟨typed.trans (congrArg some same), virtual⟩
  | materialized _ ih =>
    intro prior checked
    exact ih prior (fun row member => checked row (.tail _ member))

theorem SlotsRead.declared {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {fn} {before : Env slice} {slots args}
    (reads : SlotsRead before slots args) (prior : RhoDeclared memory fn before)
    (params : List (Sigma (SSAValue EarlyTy))) (types : slots.map Prod.snd = params.map Sigma.fst) :
    RhoDeclared memory fn (envFromSlots slots params) := by
  induction reads generalizing params with
  | nil => intro _ _ _ impossible; cases impossible
  | cons bound rest ih =>
    cases params with
    | nil => cases types
    | cons parameter params =>
      obtain ⟨ty, reg⟩ := parameter
      obtain ⟨rfl, tailTypes⟩ := List.cons.inj types
      exact (ih params tailTypes).insert (prior _ _ _ bound)

theorem EntryRenames.declared {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile} {fn witness}
    (entry : EntryRenames memory ssa fn witness)
    {graph} (source : memory.graphAt fn = some graph) :
    RhoDeclared memory fn (witness.entryRho graph.entry) := by
  obtain ⟨_, actual, _, _, _, head, _, _, _, _, _, lookup, _, _, _, _, _, checked, _, _, _, rename, _, _, _,
    types, reads, eq⟩ := entry
  cases Option.some.inj (lookup.symm.trans source)
  rw [eq]
  exact SlotsRead.declared reads (ParamsRename.declared rename (by intro _ _ _ impossible; cases impossible) checked) head.params types



end Concrete.Memory.SSARenaming
