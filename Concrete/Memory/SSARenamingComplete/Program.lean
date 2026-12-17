import Concrete.Memory.SSARenamingComplete.Function
import Concrete.Memory.SSARenamingComplete.Static
import Concrete.Memory.SSARenamingComplete.Adds
import Concrete.Memory.ReferenceSSAResidualCoverage

/-!
# The renaming check is complete on slice 0

`producerCheck_accepts`: on the Memory the registered lowerings compute from a scoped slice-0
program, the check of the register lowering's candidate, given the work it needs, accepts. No budget
appears: a run of the check on such a program can stop only at the profile's work budget.
-/

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming Slice0Shape SSAStaticCheck Terminal
open Concrete.Core.LowerMIR (byteTy)
open Concrete.Frontend.CoreRefusals (Scoped)

variable {slice : Slice} {profile : Profile}

theorem passes_checkSupportedInstruction (site : Occurrence) (inst : MemoryInst (EarlyLowering slice)) :
    Passes (checkSupportedInstruction site inst) := by
  unfold checkSupportedInstruction
  split
  · exact passes_meteredAll site fun _ _ => .pure trivial
  · refine (passes_meteredAll site fun _ _ => .pure trivial).seq fun _ => ?_
    split
    · exact .pure trivial
    · dsimp only
      split <;> split
      all_goals first
        | exact .pure trivial
        | exact (passes_meteredAll site fun _ _ => (passes_meteredBEq site _ _).seq fun _ => .pure trivial).seq
            fun _ => .pure trivial
  all_goals exact .pure trivial

theorem passes_checkSegmentSupport {memory : EarlyMem slice profile} (site : Occurrence)
    (supported : memory.SSAResidualChecksSupported = true) : Passes (checkSegmentSupport memory site) :=
  (passes_meteredAll site fun _ _ => (passes_meteredArrayRows site _).seq fun _ => (passes_meteredAll site fun _ _ =>
    passes_meteredAll _ fun _ _ => passes_checkSupportedInstruction _ _).seq fun _ => .pure trivial).seq
        fun ⟨_, same⟩ =>
  (passes_require site (same.trans supported)).seq fun _ => .pure trivial

theorem passes_checkFunctions {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    (indexes : ProgramTables memory ssa)
    {witness : FnId → CheckWitness slice} (provide : WitnessProvider memory witness) (supported) :
    {fns : List FnId} → (∀ fn ∈ fns, Passes (checkFunction memory ssa indexes witness provide supported fn)) →
    Passes (checkFunctions memory ssa indexes witness provide supported fns)
  | [], _ => .pure trivial
  | _ :: _, each => (each _ (.head _)).seq fun _ =>
      (passes_checkFunctions indexes provide supported fun fn member => each fn (.tail _ member)).seq
          fun _ => .pure trivial

theorem bound_memoryOf (project : SourcePathSpan.Project) (rows : List Row) (ret : Slice0.Atom) (last : Origin) :
    Bound (memoryOf (slice := slice) (profile := profile) project rows ret last) earlyEntry rows := by
  intro x member
  refine ⟨byteTy, ?_, lookup_classes member, fun _ => rfl, fun _ => rfl⟩
  obtain ⟨row, inside, same⟩ := List.mem_map.mp member
  obtain ⟨ty, found⟩ := AList.lookup_isSome_of_mem (List.mem_map_of_mem (f := fun row : Row =>
    ((⟨row.stmt.x.id⟩, byteTy) : PlaceId × EarlyTy)) inside)
  obtain ⟨_, _, eq⟩ := List.mem_map.mp (AList.lookup_mem found)
  obtain rfl : byteTy = ty := congrArg Prod.snd eq
  exact (congrArg (AList.lookup (rowLocals rows)) same.symm).trans found

/-- The producer's witness for the one function. -/
theorem producerWitness_memoryOf (project : SourcePathSpan.Project) {rows : List Row} {ret : Slice0.Atom}
    {last : Origin}
    (definite : (memGraph (slice := slice) rows ret last).DefinitelyBound (sliceLanguage slice).operands.isCopy) :
    producerWitness (memoryOf (slice := slice) (profile := profile) project rows ret last) earlyEntry = entryWitness := by
  change buildWitness (memGraph rows ret last) = _
  rw [buildWitness, computeBlockPlans_memGraph definite]
  rfl

theorem passes_producerCheck (project : SourcePathSpan.Project) {rows : List Row} {ret : Slice0.Atom} (last : Origin)
    {seg : LoweredSegment slice} (lowers : Lowers rows ret rows Env.empty 0 1 seg)
    (ok : SegOk [] 0 1 (rows.map (·.origin)) seg)
    (definite : (memGraph (slice := slice) rows ret last).DefinitelyBound (sliceLanguage slice).operands.isCopy)
    (supported : (memoryOf (slice := slice) (profile := profile) project rows ret last).SSAResidualChecksSupported = true) :
    Passes (producerCheck (memoryOf (profile := profile) project rows ret last)
      (candidate (memoryOf project rows ret last) (ssaFunctions seg last)) rfl) := by
  have one {α : Type} (a : α) : [a].Nodup := List.nodup_cons.mpr ⟨List.not_mem_nil, .nil⟩
  have unique := (functionOk_of_seg last ok).ids
  have at' {b : EarlySSABlock slice} (member : b ∈ ssaBlocks seg last) :
      (ssaBlocks seg last).toArray.find? (·.id == b.id) = some b := findBlock_of_mem unique member
  have live : (memGraph (slice := slice) rows ret last).incomingBindings (sliceLanguage slice).operands.isCopy ⟨0⟩ = [] :=
    MemoryGraph.DefinitelyBound.start_empty definite (show (⟨0⟩ : BlockId) ∈ cfgBindingStarts [⟨0⟩] [] ⟨0⟩ by decide)
  refine (passes_checkSegmentSupport _ supported).seq fun support => (passes_meteredMap _ fun _ _ => .pure trivial).seq
    fun ⟨_, fns⟩ => ?_
  subst fns
  refine (passes_buildUnique _ (rows := (memoryOf project rows ret last).functions) (one _)).seq fun sourceIndex =>
    (passes_buildUnique _ (rows := ssaFunctions seg last) (one _)).seq fun targetIndex =>
    (passes_indexBuild _ _).seq fun storageIndex => (passes_checkFunctions _ _ support fun fn member => ?_).seq fun _ =>
    Passes.seq (.pure trivial) fun _ => (passes_checkHeaderMetered _ _ rfl rfl rfl rfl).seq fun header =>
    (passes_checkOrigins_producer _ project last lowers ok).seq fun _ => (passes_checkDefinedMetered _ _ _
        fun fn => ?_).seq
    fun _ => (passes_indexBuild _ _).seq fun _ => (passes_indexBuild _ _).seq fun _ =>
    (passes_requireEach _ fun row member => ?_).seq fun _ => (passes_checkMutableMetered _ _ rfl rfl).seq fun _ =>
    (passes_checkAdds_producer _ project last lowers unique).seq fun _ => .pure trivial
  · obtain rfl := List.mem_singleton.mp member
    exact passes_checkFunction (all := rows) (ret := ret) (last := last) rfl rfl unique support _
      (bound_memoryOf project rows ret last) rfl lowers live (at' (.head _)) (at' (.tail _ (.head _)))
      (fun b m => at' (.tail _ (.tail _ m))) _ (fun _ _ _ => (passes_meteredArrayRows _ _).seq fun _ =>
        (passes_checkPlanRows _ _ _ _).seq fun _ => .pure trivial) (producerWitness_memoryOf project definite)
  · change (AList.lookup [(earlyEntry, _)] fn).isSome = (AList.lookup [(earlyEntry, _)] fn).isSome
    by_cases same : earlyEntry = fn
    · subst same; rfl
    · simp [AList.lookup, same]
  · cases List.mem_singleton.mp member
    refine (passes_indexFind _ _ _).seq fun hit => (passes_requireSome _ hit rfl).bind fun ⟨_, _⟩ same => ?_
    subst same
    refine passes_checkFrameMetered ⟨earlyEntry, ⟨0⟩, .boundary 0⟩ _ _ _ _ _ _ _ rfl fun row inside => ?_
    obtain ⟨source, member, rfl⟩ := List.mem_map.mp inside
    exact fun materialized => nomatch
      (lookup_classes (List.mem_map_of_mem (f := fun row : Row => (⟨row.stmt.x.id⟩ : PlaceId)) member)).symm.trans materialized

/-- **The renaming check accepts the producer's output on slice 0.** For the Memory the registered
lowerings compute from a scoped slice-0 program, whatever the discharges, the check of the candidate
that register lowering gives succeeds on the work it needs. -/
theorem producerCheck_accepts {core : CoreInput (sliceLanguage slice)} {p : EarlyProgram}
    {ds : Discharges (sliceLanguage slice)} {mir : MIR (sliceLoweringLanguage slice) profile}
    {memory : EarlyMem slice profile} {functions} (decoded : core.decode = .ok (.zero p))
    (wellScoped : Scoped [] (p.bindings.map (·.statement)) p.ret)
    (coreRan : Core.LowerMIR.lowerWith core ds = .ok mir) (memoryRan : Validate.lowerMemory mir = .ok memory)
    (memoryWF : memory.HandoffWF (language := sliceLanguage slice))
    (lowered : lowerFunctions memory.storage memory.functions = .ok functions) :
    Passes (producerCheck memory (candidate memory functions) rfl) := by
  have supported := Core.LowerMIR.lowerMemory_SSAResidualChecksSupported coreRan memoryRan
  obtain ⟨rows, last, seg, rfl, lowers, ok, -, functions', -⟩ :=
    segment_of_memory decoded wellScoped coreRan memoryRan memoryWF
  obtain rfl := Except.ok.inj (functions'.symm.trans lowered)
  exact passes_producerCheck core.project last lowers ok (memoryWF.promotion.2.2.1 _ (.head _)) supported

end Concrete.Memory.SSARenamingCheck
