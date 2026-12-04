import Concrete.Memory.SSARenamingCheck.Interface

namespace Concrete.Memory.SSARenamingCheck.Terminal

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming

variable {slice : Slice} {profile : Profile}

private abbrev Read (slice : Slice) := SSARead EarlyTy (EarlyLowering slice).literal
private abbrev SourceRead (slice : Slice) := MemoryRead EarlyTy (EarlyLowering slice).literal

private def checkPlace (memory : EarlyMem slice profile) (site : Occurrence) {ty : EarlyTy}
    (place : MemoryPlace EarlyTy ty) : CheckM (PLift (PlaceChecked memory site.fn place)) := do
  letI : DecidableEq (sliceLanguage slice).operands.Ty := inferInstanceAs (DecidableEq EarlyTy)
  tick site
  match typed : memory.rootType site.fn place.logical.root with
  | none => reject ⟨``Memory.rootType, 1⟩ site
  | some rootTy =>
    let declared : EarlyTy := rootTy
    tick site
    let classified ← require ⟨``Memory.classAt, 1⟩ site
      (memory.classAt site.fn place.logical.root = some place.storage)
    let whole ← require ⟨``PlaceChecked, 1⟩ site (place.logical.path ≠ [] ∨ declared = ty)
    let virtual ← require ⟨``PlaceChecked, 1⟩ site (place.storage ≠ .virtual ∨ place.logical.path = [])
    return ⟨⟨rootTy, typed, classified.down, fun h => whole.down.resolve_left (fun ne => ne h),
      fun h => virtual.down.resolve_left (fun ne => ne h)⟩⟩

local instance {ty : EarlyTy} : DecidableEq (Place EarlyTy ty) := fun a b =>
  if h : a.root = b.root ∧ a.path = b.path then isTrue (by
    cases a; cases b; obtain ⟨rfl, rfl⟩ := h; rfl)
  else isFalse (fun eq => by cases eq; exact h ⟨rfl, rfl⟩)

private def checkLoad (site : Occurrence) (operandSite : CFGSite) (mode : ReadMode) {ty : EarlyTy}
    (place : Place EarlyTy ty) (body : Body slice) :
    CheckM { result : SSAValue EarlyTy ty × Body slice //
      body = .synthetic operandSite (.load mode result.1 place) :: result.2 } := do
  tick site
  match fetched : body with
  | .synthetic actualSite (.load (ty := actualTy) actualMode reg actualPlace) :: tail =>
    tick site
    if h : actualTy = ty then
      let actualPlace := h ▸ actualPlace
      let reg := h ▸ reg
      let sourced ← require ⟨``ReadRenames, 1⟩ site (actualSite = operandSite)
      let sameMode ← require ⟨``ReadRenames, 1⟩ site (actualMode = mode)
      let samePlace ← require ⟨``ReadRenames, 1⟩ site (actualPlace = place)
      return ⟨(reg, tail), by
        subst actualTy
        have hs := sourced.down
        have hm := sameMode.down
        have hp := samePlace.down
        subst actualSite
        subst actualMode
        exact fetched.trans (congrArg (fun p => .synthetic operandSite (.load mode reg p) :: tail) hp)⟩
    else reject ⟨``ReadRenames, 1⟩ site
  | _ => reject ⟨``ReadRenames, 1⟩ site

private structure CheckedRead (operandSite : CFGSite)
    (env : CheckEnv slice) {ty : EarlyTy} (read : SourceRead slice ty) (body : Body slice) where
  value : Read slice ty
  envAfter : CheckEnv slice
  loads : Body slice
  remaining : Body slice
  consumed : body = loads ++ remaining
  renamed : ReadRenames (language := sliceLanguage slice) operandSite env.rho read loads value envAfter.rho

private def checkPlaceRead (memory : EarlyMem slice profile) (site : Occurrence) (operandSite : CFGSite)
    (env : CheckEnv slice) {ty : EarlyTy} (place : MemoryPlace EarlyTy ty)
    (mode : ReadMode) (body : Body slice) :
    CheckM (CheckedRead operandSite env (mode.toMemoryRead place) body) := do
  let checked ← checkPlace memory site place
  match h : place.storage with
  | .materialized =>
    let load ← checkLoad site operandSite mode place.logical body
    return ⟨.value load.val.1, env, [.synthetic operandSite (.load mode load.val.1 place.logical)],
      load.val.2, load.property, by
        obtain ⟨logical, storage⟩ := place
        cases h
        cases mode
        · exact .materializedCopy
        · exact .materializedMove⟩
  | .virtual =>
    tick site
    match found : env.lookupTyped place.logical.root ty with
    | none => reject ⟨``ReadRenames, 1⟩ site
    | some value =>
      let after := if mode = .copy then env else env.erase place.logical.root
      return ⟨value, after, [], body, rfl, by
        have binding := CheckEnv.lookupTyped_sound found
        obtain ⟨logical, storage⟩ := place
        cases h
        obtain ⟨root, path⟩ := logical
        obtain ⟨_, _, _, _, whole⟩ := checked.down
        have empty := whole rfl
        change path = [] at empty
        cases empty
        cases mode
        · exact .virtualCopy binding
        · change ReadRenames (language := sliceLanguage slice) operandSite env.rho
            (.move ⟨⟨root, []⟩, .virtual⟩) [] value (env.erase root).rho
          rw [CheckEnv.rho_erase]
          exact .virtualMove binding⟩

private def checkRead (memory : EarlyMem slice profile) (site : Occurrence) (operandSite : CFGSite)
    (env : CheckEnv slice) {ty : EarlyTy} (read : SourceRead slice ty) (body : Body slice) :
    CheckM (CheckedRead operandSite env read body) :=
  match read with
  | .literal lit => pure ⟨.literal lit, env, [], body, rfl, .literal⟩
  | .copy place => checkPlaceRead memory site operandSite env place .copy body
  | .move place => checkPlaceRead memory site operandSite env place .move body

private structure CheckedOperands (operandSite : Nat → CFGSite)
    (index : Nat) (env : CheckEnv slice) (args : List (Sigma (SourceRead slice))) (body : Body slice) where
  values : List (TypedRead slice)
  envAfter : CheckEnv slice
  loads : Body slice
  remaining : Body slice
  consumed : body = loads ++ remaining
  renamed : OperandsRename (language := sliceLanguage slice) operandSite index env.rho args loads values envAfter.rho

private def checkOperands (memory : EarlyMem slice profile) (site : Occurrence) (operandSite : Nat → CFGSite)
    (args : List (Sigma (SourceRead slice))) (index : Nat) (env : CheckEnv slice) (body : Body slice) :
    CheckM (CheckedOperands operandSite index env args body) :=
  match args with
  | [] => pure ⟨[], env, [], body, rfl, .nil⟩
  | ⟨ty, read⟩ :: rest => do
    let first ← checkRead memory site (operandSite index) env read body
    let tail ← checkOperands memory site operandSite rest (index + 1) first.envAfter first.remaining
    return ⟨⟨ty, first.value⟩ :: tail.values, tail.envAfter, first.loads ++ tail.loads, tail.remaining,
      by rw [List.append_assoc, ← tail.consumed, ← first.consumed],
      .cons first.renamed tail.renamed⟩


private abbrev Slots := List (PlaceId × EarlyTy)
private abbrev Params := List (Sigma (SSAValue EarlyTy))
private abbrev Destinations := List (Sigma (Place EarlyTy))

private structure CheckedParams (env : CheckEnv slice) (params : List (Sigma (MemoryPlace EarlyTy)))
    (args : List (TypedRead slice)) where
  after : CheckEnv slice
  dests : Destinations
  values : List (TypedRead slice)
  renamed : ParamsRename env.rho params args after.rho dests values

private def checkParams (site : Occurrence) (env : CheckEnv slice) :
    (params : List (Sigma (MemoryPlace EarlyTy))) → (args : List (TypedRead slice)) →
    CheckM (CheckedParams env params args)
  | [], [] => pure ⟨env, [], [], .nil⟩
  | ⟨ty, place, storage⟩ :: params, ⟨actual, read⟩ :: args => do
    let same ← require ⟨``ParamsRename, 1⟩ site (actual = ty)
    let value := same.down ▸ read
    let tail ← checkParams site env params args
    match storageEq : storage with
    | .virtual =>
      let whole ← require ⟨``ParamsRename, 2⟩ site (place.path = [])
      let after := tail.after.insert place.root ⟨ty, value⟩
      return ⟨after, tail.dests, tail.values, by
        have ht := same.down
        subst actual
        cases storageEq
        obtain ⟨root, path⟩ := place
        have hp : path = [] := whole.down
        subst path
        change ParamsRename env.rho _ _ (tail.after.insert root ⟨ty, value⟩).rho _ _
        rw [CheckEnv.rho_insert]
        exact .virtual tail.renamed⟩
    | .materialized =>
      return ⟨tail.after, ⟨ty, place⟩ :: tail.dests, ⟨ty, value⟩ :: tail.values, by
        have ht := same.down
        subst actual
        cases storageEq
        exact .materialized tail.renamed⟩
  | _, _ => reject ⟨``ParamsRename, 1⟩ site

/-- Check the two columns of a transfer one element at a time. -/
private def checkListEqual {α : Type} [DecidableEq α] (rule : RuleId) (site : Occurrence) :
    (expected actual : List α) → CheckM (PLift (expected = actual))
  | [], [] => pure ⟨rfl⟩
  | x :: xs, y :: ys => do
    let head ← require rule site (x = y)
    let tail ← checkListEqual rule site xs ys
    return ⟨by rw [head.down, tail.down]⟩
  | _, _ => reject rule site

private def checkTransfer (site : Occurrence) (edgeSite : CFGSite) (dests : Destinations)
    (values : List (TypedRead slice)) (body : Body slice) :
    CheckM (PLift (body = transferOps edgeSite dests values)) := do
  tick site
  match hd : dests, hb : body with
  | [], [] => pure ⟨by rw [hd, hb]; rfl⟩
  | _ :: _, [.synthetic actualSite (.transfer actualDests actualValues)] => do
    let location ← require ⟨``transferOps, 1⟩ site (actualSite = edgeSite)
    let places ← checkListEqual ⟨``transferOps, 2⟩ site dests actualDests
    let reads ← checkListEqual ⟨``transferOps, 3⟩ site values actualValues
    return ⟨by rw [hb, location.down, ← reads.down, ← places.down, hd]; rfl⟩
  | _, _ => reject ⟨``transferOps, 1⟩ site

private def checkSlots (site : Occurrence) (env : CheckEnv slice) :
    (slots : Slots) → (args : List (TypedRead slice)) → CheckM (PLift (SlotsRead env.rho slots args))
  | [], [] => pure ⟨.nil⟩
  | (root, ty) :: slots, arg :: args => do
    tick site
    let found ← require ⟨``SlotsRead, 1⟩ site (env.lookup root = some arg)
    let typed ← require ⟨``SlotsRead, 2⟩ site (arg.1 = ty)
    let rest ← checkSlots site env slots args
    return ⟨by
      obtain ⟨actual, read⟩ := arg
      have same : actual = ty := typed.down
      subst actual
      exact .cons found.down rest.down⟩
  | _, _ => reject ⟨``SlotsRead, 3⟩ site

private def captureSlots (site : Occurrence) (env : CheckEnv slice) : List PlaceId → CheckM Slots
  | [] => pure []
  | root :: roots => do
    tick site
    let remaining ← captureSlots site env roots
    match env.lookup root with
    | none => pure remaining
    | some value => pure ((root, value.1) :: remaining)

private def graphBlock {α : Type} (site : Occurrence) (find : Option α) :
    CheckM { value : α // find = some value } := do
  tick site
  match h : find with
  | none => reject ⟨``Array.find?, 1⟩ site
  | some value => pure ⟨value, h⟩

private structure CheckedHead (graph : EarlySSAGraph slice) (witness : CheckWitness slice)
    (source : BlockId) (edge : CFGEdge (TypedRead slice)) (slots : Slots) (env : CheckEnv slice) where
  block : EarlySSABlock slice
  found : graph.blocks.find? (·.id == edge.target) = some block
  mapped : witness.toRenamingWitness.blockMap source = some edge.target
  types : slots.map Prod.snd = block.params.map Sigma.fst
  supplied : SlotsRead env.rho slots edge.arguments
  entry : witness.toRenamingWitness.entryRho source = envFromSlots slots block.params

private def checkHead (site : Occurrence) (graph : EarlySSAGraph slice)
    (witness : CheckWitness slice) (source : BlockId) (edge : CFGEdge (TypedRead slice))
    (slots : Slots) (env : CheckEnv slice) : CheckM (CheckedHead graph witness source edge slots env) := do
  let head ← graphBlock site (graph.blocks.find? (·.id == edge.target))
  let row ← graphBlock site (AList.lookup witness.entries source)
  let mapped ← require ⟨``CheckWitness.toRenamingWitness, 1⟩ site (row.val.1 = edge.target)
  let types ← checkListEqual ⟨``SlotsRead, 2⟩ site (slots.map Prod.snd) (head.val.params.map Sigma.fst)
  let supplied ← checkSlots site env slots edge.arguments
  let equal ← row.val.2.checkEqual site (CheckEnv.ofSlots slots head.val.params)
  return ⟨head.val, head.property, by
    simp [CheckWitness.toRenamingWitness, row.property, mapped.down],
    types.down, supplied.down, by
      simpa [CheckWitness.toRenamingWitness, row.property, CheckEnv.rho_ofSlots] using equal.down⟩

private abbrev SourceEdge (slice : Slice) := CFGEdge (Sigma (SourceRead slice))

private def captureRoots (graph : EarlyMemGraph slice) (edge : SourceEdge slice) : List PlaceId :=
  letI : DecidableEq (sliceLanguage slice).operands.Ty := inferInstanceAs (DecidableEq EarlyTy)
  let reads := edge.arguments.flatMap fun a => a.2.bindingEvents
  let readRoots := reads.filterMap fun e => match e with | .read r _ => some r | _ => none
  let live := graph.incomingBindings (sliceLanguage slice).operands.isCopy edge.target
  (readRoots ++ live.map Prod.fst).eraseDups

private def checkDistinct {α : Type} [DecidableEq α] (rule : RuleId) (site : Occurrence) :
    (keys : List α) → CheckM (PLift keys.Nodup)
  | [] => pure ⟨List.nodup_nil⟩
  | key :: keys => do
    let different ← requireAll (p := fun other => key ≠ other) rule site keys
    let distinct ← checkDistinct rule site keys
    return ⟨List.nodup_cons.mpr ⟨fun h => different.down key h rfl, distinct.down⟩⟩

private def checkEdge (memory : EarlyMem slice profile) (site : Occurrence) (graph : EarlySSAGraph slice)
    (witness : CheckWitness slice) (edgeSite : CFGSite) (argSite : Nat → CFGSite) (env : CheckEnv slice)
    (source : SourceEdge slice) (target : CFGEdge (TypedRead slice)) :
    CheckM (PLift (EdgeRenames memory site.fn graph witness.toRenamingWitness
      edgeSite argSite env.rho source target)) := do
  let sourceGraph ← graphBlock site (memory.graphAt site.fn)
  let sourceTarget ← graphBlock site (sourceGraph.val.blocks.find? (·.id == source.target))
  let glue ← graphBlock site (graph.blocks.find? (·.id == target.target))
  let boundary ← require ⟨``EdgeRenames, 1⟩ site (glue.val.boundaryOrigins = [])
  tick site
  match ending : glue.val.ending with
  | .jump outgoing => do
    let headSlots := incomingSlots sourceGraph.val sourceTarget.val
    let roots := captureRoots sourceGraph.val source
    let glueSlots ← captureSlots site env roots
    let types ← checkListEqual ⟨``SlotsRead, 2⟩ site (glueSlots.map Prod.snd) (glue.val.params.map Sigma.fst)
    let incoming ← checkSlots site env glueSlots target.arguments
    let carried := CheckEnv.ofSlots glueSlots glue.val.params
    let args ← checkOperands memory site argSite source.arguments 0 carried glue.val.body
    let bound ← checkParams site args.envAfter sourceTarget.val.params args.values
    let transfer ← checkTransfer site edgeSite bound.dests bound.values args.remaining
    let head ← checkHead site graph witness source.target outgoing headSlots bound.after
    let uniqueGlue ← checkDistinct ⟨``EdgeRenames, 2⟩ site (glue.val.params.map (·.2.id))
    let uniqueHead ← checkDistinct ⟨``EdgeRenames, 3⟩ site (head.block.params.map (·.2.id))
    return ⟨⟨⟨sourceGraph.val, sourceTarget.val, glue.val, head.block, outgoing, carried.rho,
      args.loads, args.values, args.envAfter.rho, bound.after.rho, bound.dests, bound.values,
      glueSlots, headSlots, sourceGraph.property, sourceTarget.property, glue.property,
      head.found, head.mapped, boundary.down, ending, types.down, head.types, incoming.down,
      CheckEnv.rho_ofSlots .., args.renamed, bound.renamed,
      args.consumed.trans (congrArg (List.append args.loads) transfer.down), head.supplied,
      uniqueGlue.down, uniqueHead.down, head.entry⟩⟩⟩
  | _ => reject ⟨``EdgeRenames, 1⟩ site

private def checkEnding (memory : EarlyMem slice profile) (site : Occurrence) (source : BlockId)
    (graph : EarlySSAGraph slice) (witness : CheckWitness slice) (env : CheckEnv slice)
    (suffix : Body slice) :
    (ending : MemoryTerm (EarlyLowering slice)) → (target : EarlySSATerm slice) →
    CheckM (PLift (TermRenames memory site.fn source graph witness.toRenamingWitness
      env.rho suffix ending target))
  | .jump src, .jump dst => do
    let empty ← require ⟨``TermRenames, 1⟩ site (suffix = [])
    let edge ← checkEdge memory site graph witness (.jumpEdge site.fn source src.target)
      (fun i => .jumpArg site.fn source src.target i) env src dst
    return ⟨⟨empty.down, edge.down⟩⟩
  | .branch read yes no, .branch test yes' no' => do
    let cond ← checkRead memory site (.branchCond site.fn source) env read suffix
    let empty ← require ⟨``TermRenames, 1⟩ site (cond.remaining = [])
    let same ← require ⟨``TermRenames, 2⟩ site (cond.value = test)
    let onTrue ← checkEdge memory site graph witness (.branchYes site.fn source yes.target)
      (fun i => .branchYesArg site.fn source yes.target i) cond.envAfter yes yes'
    let onFalse ← checkEdge memory site graph witness (.branchNo site.fn source no.target)
      (fun i => .branchNoArg site.fn source no.target i) cond.envAfter no no'
    return ⟨⟨cond.envAfter.rho, by
      have body := cond.consumed
      rw [empty.down, List.append_nil] at body
      simpa only [← body, same.down] using cond.renamed, onTrue.down, onFalse.down⟩⟩
  | .ret none, .ret none => require ⟨``TermRenames, 1⟩ site (suffix = [])
  | .ret (some ⟨ty, read⟩), .ret (some ⟨actual, value⟩) => do
    let checked ← checkRead memory site (.returnVal site.fn source) env read suffix
    let empty ← require ⟨``TermRenames, 1⟩ site (checked.remaining = [])
    let type ← require ⟨``TermRenames, 2⟩ site (actual = ty)
    let same ← require ⟨``TermRenames, 2⟩ site (checked.value = (type.down ▸ value))
    return ⟨⟨type.down, checked.envAfter.rho, by
      have ht := type.down
      subst actual
      have body := checked.consumed
      rw [empty.down, List.append_nil] at body
      simpa only [← body, same.down] using checked.renamed⟩⟩
  | .trap kind origin, .trap kind' origin' => do
    let empty ← require ⟨``TermRenames, 1⟩ site (suffix = [])
    let sameKind ← require ⟨``TermRenames, 3⟩ site (kind = kind')
    let sameOrigin ← require ⟨``TermRenames, 3⟩ site (origin = origin')
    return ⟨⟨empty.down, sameKind.down, sameOrigin.down⟩⟩
  | _, _ => reject ⟨``TermRenames, 4⟩ site

/-- Consume precisely the body suffix reserved by the segment checker, in the
stored block where the segment ended. A split changes that block and cursor. -/
def checkTerminator (memory : EarlyMem slice profile) (fn : FnId) (source : BlockId)
    (graph : EarlySSAGraph slice) (witness : CheckWitness slice) (exit : SegmentExit slice)
    (ending : MemoryTerm (EarlyLowering slice)) :
    CheckM (PLift (TermRenames memory fn source graph witness.toRenamingWitness
      exit.env.rho (exit.target.body.drop exit.offset) ending exit.target.ending)) := do
  let site : Occurrence := ⟨fn, exit.target.id, .instruction exit.offset⟩
  tick site
  checkEnding memory site source graph witness exit.env (exit.target.body.drop exit.offset)
    ending exit.target.ending

private theorem segmentEndBody
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile} {fn source index}
    {env insts stored prelude suffix origins after target consumed remaining}
    (segment : SegmentRenames memory ssa fn source index env insts stored prelude suffix origins
      after target consumed remaining) (body : stored.body = prelude ++ suffix) :
    target.body = consumed ++ remaining := by
  induction segment with
  | done => exact body
  | ordinary _ _ _ ih => exact ih (body.trans (List.append_assoc ..).symm)
  | residual _ _ whole _ ih => exact ih whole

/-- The segment evidence determines the exact body suffix checked by the
terminator pass, even when the segment ends in a residual continuation. -/
theorem checkedBlock_of_segment_and_term
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile} {fn : FnId}
    {source : EarlyMemBlock slice} {witness : CheckWitness slice}
    {locals graph head consumed suffix} {exit : SegmentExit slice}
    (stored : AList.lookup ssa.functions fn = some (locals, graph) ∧
      graph.blocks.find? (fun b => some b.id == witness.toRenamingWitness.blockMap source.id) = some head)
    (segment : SegmentRenames memory ssa fn source.id 0 (witness.toRenamingWitness.entryRho source.id)
      source.body head [] head.body head.boundaryOrigins exit.env.rho exit.target consumed suffix)
    (offset : consumed.length = exit.offset)
    (ending : TermRenames memory fn source.id graph witness.toRenamingWitness
      exit.env.rho (exit.target.body.drop exit.offset) source.ending exit.target.ending) :
    CheckedBlockRenames memory ssa fn source witness.toRenamingWitness := by
  have body := segmentEndBody segment (by simp)
  simp only [body, ← offset, List.drop_left] at ending
  exact ⟨locals, graph, head, exit.env.rho, exit.target, consumed, suffix, stored, segment, ending⟩

private def checkPlaces (memory : EarlyMem slice profile) (site : Occurrence) :
    (params : List (Sigma (MemoryPlace EarlyTy))) →
    CheckM (PLift (∀ slot ∈ params, PlaceChecked memory site.fn slot.2))
  | [] => pure ⟨fun _ h => nomatch h⟩
  | p :: ps => do
    let here ← checkPlace memory site p.2
    let rest ← checkPlaces memory site ps
    return ⟨fun slot member => by
      rcases List.mem_cons.mp member with rfl | member
      · exact here.down
      · exact rest.down slot member⟩

/-- Check the stored function entry and the simultaneous parameter transfer
before following the prologue's jump to the source entry's retained head. -/
def checkEntry (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (witness : CheckWitness slice) :
    CheckM (PLift (EntryRenames memory ssa fn witness.toRenamingWitness)) := do
  let site : Occurrence := ⟨fn, ⟨0⟩, .boundary 0⟩
  let src ← graphBlock site (memory.graphAt fn)
  let dst ← graphBlock site (AList.lookup ssa.functions fn)
  let site : Occurrence := ⟨fn, dst.val.2.entry, .boundary 0⟩
  let entry ← graphBlock site (src.val.blocks.find? (·.id == src.val.entry))
  let prologue ← graphBlock site (dst.val.2.blocks.find? (·.id == dst.val.2.entry))
  let places ← checkPlaces memory site entry.val.params
  let distinct ← checkDistinct ⟨``EntryRenames, 1⟩ site (entry.val.params.map (·.2.logical.root))
  let unique ← checkDistinct ⟨``EntryRenames, 1⟩ site (prologue.val.params.map (·.2.id))
  let boundary ← require ⟨``EntryRenames, 2⟩ site (prologue.val.boundaryOrigins = [])
  let bound ← checkParams site CheckEnv.empty entry.val.params (paramReads prologue.val.params)
  let transfer ← checkTransfer site (.entryPrologue fn) bound.dests bound.values prologue.val.body
  tick site
  match ending : prologue.val.ending with
  | .jump edge =>
    let slots := incomingSlots src.val entry.val
    let head ← checkHead site dst.val.2 witness src.val.entry edge slots bound.after
    let uniqueHead ← checkDistinct ⟨``EntryRenames, 1⟩ site (head.block.params.map (·.2.id))
    return ⟨⟨dst.val.1, src.val, dst.val.2, entry.val, prologue.val, head.block, edge,
      bound.after.rho, bound.dests, bound.values, slots, src.property, by
        simpa only [Prod.eta] using dst.property,
      entry.property, prologue.property, head.found, head.mapped, places.down, distinct.down,
      unique.down, uniqueHead.down, bound.renamed, transfer.down, boundary.down, ending,
      head.types, head.supplied, head.entry⟩⟩
  | _ => reject ⟨``EntryRenames, 2⟩ site

/-- Entry witness rows are built from the same plans the registered producer
uses to allocate retained block parameters. -/
def buildWitness (graph : EarlyMemGraph slice) : CheckWitness slice :=
  CheckWitness.ofPlans (computeBlockPlans graph).1

end Concrete.Memory.SSARenamingCheck.Terminal
