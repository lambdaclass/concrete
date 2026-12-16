import Concrete.Memory.SSARenamingComplete.Segment
import Concrete.Memory.SSARenamingCheck.Program

/-!
# The one function of a slice-0 program is accepted

The producer's candidate for a scoped slice-0 program has one function: a prologue with no
parameters that jumps to the retained head of the one source block, and the blocks of its segment.
Its entry, its segment and its return pass their checks.
-/

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming Slice0Shape Terminal
open Concrete.Core.LowerMIR (byteTy)

variable {slice : Slice} {profile : Profile}

/-- The witness of the one block: it keeps its identity and enters with nothing bound. -/
def entryWitness : CheckWitness slice := ⟨[(⟨0⟩, (⟨0⟩, CheckEnv.ofSlots [] []))]⟩

section Return

variable {memory : EarlyMem slice profile} {fn : FnId} (tables : FunctionTables memory fn)

theorem passes_checkTerminator {all : List Row} (bound : Bound memory fn all) (source : BlockId)
    (graph : EarlySSAGraph slice) {sourceGraph : EarlyMemGraph slice} (sourceAt : memory.graphAt fn = some sourceGraph)
    (analysis : IncomingAnalysis sourceGraph) (sourceBlocks : BlockIndex sourceGraph.blocks)
    (targetBlocks : BlockIndex graph.blocks) (witness : CheckWitness slice) (witnessIndex : KeyIndex witness.entries)
    (exit : SegmentExit slice) {ret : Slice0.Atom} {read : ByteRead slice} (reads : ReadsAs all exit.env.rho ret read)
    (rest : exit.target.body.drop exit.offset = []) (ending : exit.target.ending = .ret (some ⟨byteTy, read⟩)) :
    Passes (checkTerminator memory fn tables source graph sourceAt analysis sourceBlocks targetBlocks witness
      witnessIndex exit (.ret (some ⟨byteTy, memRead ret⟩))) := by
  obtain ⟨env, defined, ⟨id, params, body, term, boundary⟩, offset, resume⟩ := exit
  obtain rfl : term = _ := ending
  refine (passes_tick _).seq fun _ => (passes_dropRows _ _ _).seq fun ⟨suffix, dropped⟩ => ?_
  obtain rfl := dropped.trans rest
  refine Passes.seq ?_ fun _ => .pure trivial
  refine Passes.seq (.pure trivial) fun _ =>
    (passes_checkRead ⟨fn, id, .instruction offset⟩ tables bound _ reads []).bind fun _ ⟨_, _, _, same⟩ => ?_
  subst same
  exact (passes_requireEmpty _ rfl).seq fun _ => (passes_requireEq _ rfl).seq fun _ =>
    (passes_requireEq _ rfl).seq fun _ => .pure trivial

end Return

theorem passes_checkDistinctBlocks {P I T : Type} (site : Occurrence) {blocks : Array (Block P I T)}
    (distinct : (blocks.toList.map Block.id).Nodup) : Passes (checkDistinctBlocks site blocks) :=
  (passes_meteredArrayRows site blocks).seq fun ⟨_, rfl⟩ => (passes_mapRows site _ _).seq fun ⟨_, rfl⟩ =>
    (passes_checkDistinctIndexed site distinct).seq fun _ => .pure trivial

theorem passes_checkPlanRows {graph : EarlyMemGraph slice} (site : Occurrence) (analysis : IncomingAnalysis graph) :
    (blocks : List (EarlyMemBlock slice)) → (reg : Nat) → Passes (checkPlanRows site analysis blocks reg)
  | [], _ => .pure trivial
  | block :: blocks, _ => (passes_tick site).seq fun _ => (passes_atBlock site analysis block.id).seq fun incoming =>
      (passes_checkIncomingSlots site block.params incoming.val).seq fun _ => (passes_mapRows site _ _).seq fun _ =>
      (passes_meteredParams site _ _).seq fun _ => (CheckEnv.passes_ofSlots site _ _).seq fun _ =>
      (passes_checkPlanRows site analysis blocks _).seq fun _ => .pure trivial

/-! ## Entry -/

theorem passes_entryWitness (site : Occurrence) (index : KeyIndex (entryWitness (slice := slice)).entries) :
    Passes (index.find site ⟨0⟩) (·.val = some (⟨0⟩, CheckEnv.ofSlots [] [])) :=
  (passes_indexFind site index ⟨0⟩).mono fun out _ => out.property

/-- The retained head takes no parameters, so nothing is read to enter it. -/
theorem passes_checkHead (site : Occurrence) (graph : EarlySSAGraph slice) (blocks : BlockIndex graph.blocks)
    (index : KeyIndex (entryWitness (slice := slice)).entries) (env : CheckEnv slice) {head : EarlySSABlock slice}
    (headAt : graph.blocks.find? (·.id == ⟨0⟩) = some head) (params : head.params = []) :
    Passes (checkHead site graph blocks entryWitness index ⟨0⟩ ⟨⟨0⟩, []⟩ [] env) (·.block = head) := by
  obtain ⟨id, ps, body, ending, boundary⟩ := head
  obtain rfl : ps = [] := params
  refine (passes_blockFind site blocks ⟨0⟩).seq fun hit => (passes_requireSome site hit headAt).bind
      fun ⟨_, _⟩ same => ?_
  subst same
  refine (passes_indexFind site index ⟨0⟩).seq fun hit =>
    (passes_requireSome site hit (a := (⟨0⟩, CheckEnv.ofSlots [] [])) rfl).bind fun ⟨_, _⟩ same => ?_
  subst same
  exact (passes_requireEq site rfl).seq fun _ => (passes_mapRows site _ _).seq fun ⟨_, rfl⟩ =>
    (passes_mapRows site _ _).seq fun ⟨_, rfl⟩ => (passes_requireColumnsEqual site _).seq fun _ =>
    Passes.seq (.pure trivial) fun _ => (CheckEnv.passes_ofSlots site _ _).seq fun ⟨_, rfl⟩ =>
    Passes.seq ((passes_meteredMap site fun _ _ => .pure trivial).seq fun ⟨_, rfl⟩ =>
      (passes_meteredMap site fun _ _ => .pure trivial).seq fun ⟨_, rfl⟩ =>
      (passes_meteredAppend site _ _).seq fun ⟨_, rfl⟩ => Passes.seq (.pure trivial) fun _ => .pure trivial)
      fun _ => .pure rfl

section Whole

variable {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile} {fn : FnId}
    (tables : FunctionTables memory fn)
  {all : List Row} {ret : Slice0.Atom} {last : Origin}
  (sourceAt : AList.lookup memory.functions fn = some (rowLocals all, memGraph all ret last))
  {physical : LocalTypes EarlyTy} {target : EarlySSAGraph slice}
  (targetAt : AList.lookup ssa.functions fn = some (physical, target))
  (sourceBlocks : BlockIndex (memGraph (slice := slice) all ret last).blocks) (targetBlocks : BlockIndex target.blocks)
  (index : KeyIndex (entryWitness (slice := slice)).entries)

/-- The block's live-in is empty, so the prologue jumps to the head with no arguments. -/
theorem passes_checkEntry (analysis : IncomingAnalysis (memGraph (slice := slice) all ret last))
    (live : (memGraph (slice := slice) all ret last).incomingBindings (sliceLanguage slice).operands.isCopy ⟨0⟩ = [])
    {head : EarlySSABlock slice}
    (prologueAt : target.blocks.find? (·.id == target.entry) = some ⟨target.entry, [], [], .jump ⟨⟨0⟩, []⟩, []⟩)
    (headAt : target.blocks.find? (·.id == ⟨0⟩) = some head) (params : head.params = []) :
    Passes (checkEntry memory ssa fn tables (congrArg (Option.map Prod.snd) sourceAt) analysis targetAt sourceBlocks
      targetBlocks entryWitness index) := by
  refine (passes_blockFind _ sourceBlocks _).seq fun hit =>
    (passes_requireSome _ hit (a := memBlock all ret last) rfl).bind fun ⟨_, _⟩ same => ?_
  subst same
  refine (passes_blockFind _ targetBlocks _).seq fun hit => (passes_requireSome _ hit prologueAt).bind
      fun ⟨_, _⟩ same => ?_
  subst same
  refine (passes_checkPlaces ⟨fn, target.entry, .boundary 0⟩ tables fun _ m => by cases m).seq fun _ =>
    (passes_mapRows _ _ _).seq fun ⟨_, rfl⟩ => (passes_checkDistinctIndexed _ .nil).seq fun _ =>
    (passes_mapRows _ _ _).seq fun ⟨_, rfl⟩ => (passes_checkDistinctIndexed _ .nil).seq fun _ =>
    (passes_requireEmpty _ rfl).seq fun _ => (passes_mapRows _ _ _).seq fun ⟨_, rfl⟩ =>
    Passes.bind (mid := fun out => out.dests = [] ∧ out.values = []) (.pure ⟨rfl, rfl⟩) fun bound none => ?_
  obtain ⟨after, dests, values, renamed⟩ := bound
  obtain ⟨rfl, rfl⟩ : dests = [] ∧ values = [] := none
  refine Passes.seq ((passes_tick _).seq fun _ => .pure trivial) fun _ => (passes_tick _).seq fun _ =>
    (passes_atBlock _ analysis _).seq fun ⟨_, incoming⟩ => ?_
  obtain rfl := incoming.trans live
  refine (passes_checkIncomingSlots _ _ _).seq fun ⟨_, rfl⟩ =>
    (passes_checkHead _ target targetBlocks index after headAt params).bind fun found same => ?_
  exact (passes_mapRows _ _ _).seq fun ⟨_, rfl⟩ =>
    (passes_checkDistinctIndexed _ (by rw [same, params]; exact .nil)).seq fun _ => .pure trivial

/-! ## The block -/

variable (unique : (target.blocks.toList.map Block.id).Nodup)
    (supported : PLift (memory.SSAResidualChecksSupported = true))

theorem passes_checkStoredSegment (bound : Bound memory fn all)
    (stored : AList.lookup memory.storage fn = some (classes all)) {nr nb : Nat} {seg : LoweredSegment slice}
    (lowers : Lowers all ret all Env.empty nr nb seg)
    (headAt : target.blocks.find? (·.id == ⟨0⟩) = some ⟨⟨0⟩, [], seg.body, seg.ending, last :: seg.boundaryOrigins⟩)
    (placed : ∀ b ∈ seg.extraBlocks, target.blocks.find? (·.id == b.id) = some b) (member) (found) :
    Passes (checkStoredSegment memory ssa fn tables sourceAt targetAt targetBlocks unique (memBlock all ret last)
      member found entryWitness index supported ⟨[], .nil⟩) fun out =>
      ∃ read, ReadsAs all out.exit.env.rho ret read ∧ out.exit.target.body.drop out.exit.offset = [] ∧
        out.exit.target.ending = .ret (some ⟨byteTy, read⟩) := by
  refine (passes_tick _).seq fun _ => (passes_entryWitness _ index).bind fun ⟨_, _⟩ same => ?_
  subst same
  refine (passes_blockAt _ targetBlocks headAt).bind fun ⟨_, _⟩ same => ?_
  subst same
  refine (passes_stripPrefix _ [last] seg.boundaryOrigins).bind fun ⟨_, _⟩ same => ?_
  subst same
  refine (passes_mapRows _ _ _).seq fun ⟨_, rfl⟩ =>
    (passes_walk tables targetAt targetBlocks unique supported.down bound stored sourceAt (memBlock all ret last) member
      lowers 0 _ ⟨CheckEnv.rho_ofSlots [] [], rfl, rfl, rfl, fun _ m => absurd m List.not_mem_nil,
        fun _ m => absurd m List.not_mem_nil, fun _ m => absurd m List.not_mem_nil⟩ placed rfl).bind fun out post =>
    (passes_reverseRows _ _).seq fun _ => .pure ?_
  obtain ⟨read, reads, rest, ending⟩ := post
  refine ⟨read, reads, ?_, ending⟩
  change out.final.block.body.drop out.final.offset = []
  rw [out.final.whole, rest, List.append_nil, out.final.offsetEq, ← List.length_reverse, List.drop_length]

/-! ## The function -/

include sourceAt targetAt unique in
/-- The producer's function for the rows: its prologue, its block and the blocks of its segment. -/
theorem passes_checkFunction (indexes : ProgramTables memory ssa) (bound : Bound memory fn all)
    (stored : AList.lookup memory.storage fn = some (classes all)) {nr nb : Nat} {seg : LoweredSegment slice}
    (lowers : Lowers all ret all Env.empty nr nb seg)
    (live : (memGraph (slice := slice) all ret last).incomingBindings (sliceLanguage slice).operands.isCopy ⟨0⟩ = [])
    (prologueAt : target.blocks.find? (·.id == target.entry) = some ⟨target.entry, [], [], .jump ⟨⟨0⟩, []⟩, []⟩)
    (headAt : target.blocks.find? (·.id == ⟨0⟩) = some ⟨⟨0⟩, [], seg.body, seg.ending, last :: seg.boundaryOrigins⟩)
    (placed : ∀ b ∈ seg.extraBlocks, target.blocks.find? (·.id == b.id) = some b)
    {witness : FnId → CheckWitness slice} (provide : WitnessProvider memory witness)
    (provides : ∀ graph found analysis, Passes (provide fn graph found analysis)) (known : witness fn = entryWitness) :
    Passes (checkFunction memory ssa indexes witness provide supported fn) := by
  refine (passes_tick _).seq fun _ => (passes_indexFind _ indexes.source fn).seq fun ⟨_, hit⟩ => ?_
  obtain rfl := hit.trans sourceAt
  refine (passes_indexFind _ indexes.storage fn).seq fun _ => (passes_indexFind _ indexes.target fn).seq
      fun ⟨_, hit⟩ => ?_
  obtain rfl := hit.trans targetAt
  refine (passes_checkDistinctBlocks _ (blocks := (memGraph all ret last).blocks)
      (List.nodup_cons.mpr ⟨List.not_mem_nil, .nil⟩)).seq fun _ => (passes_checkDistinctBlocks _ unique).seq fun _ =>
    (passes_checkIncoming _ _).seq fun analysis => (provides _ _ _).seq fun ⟨_, same⟩ => ?_
  obtain rfl := same.trans known
  exact (passes_blockIndex _ _).seq fun sourceBlocks => (passes_blockIndex _ _).seq fun targetBlocks =>
    (passes_indexBuild _ _).seq fun index =>
    (passes_checkEntry _ sourceAt targetAt sourceBlocks targetBlocks index analysis live prologueAt headAt rfl).seq fun _ =>
    (passes_meteredArrayRows _ _).seq fun ⟨_, rfl⟩ => Passes.seq
      ((passes_checkStoredSegment _ sourceAt targetAt targetBlocks index unique supported bound stored lowers headAt
        placed _ _).bind fun segment ⟨_, reads, rest, ending⟩ =>
        (passes_checkTerminator _ bound _ target _ analysis sourceBlocks targetBlocks entryWitness index segment.exit reads
          rest ending).seq fun _ => Passes.seq (.pure trivial) fun _ => .pure trivial) fun _ => .pure trivial

end Whole

end Concrete.Memory.SSARenamingCheck
