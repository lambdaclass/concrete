import Concrete.Memory.SSARenamingRoots
import Concrete.Memory.Lowering

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

theorem viewOutcome {rv : RegView lang profile} {q n : (MemoryRegisters language profile)} {mode : Bool}
    {body : List (MemoryViewOp lang)} {block : MemoryBlock lang}
    (fetched : rv.bodyAt q.frame q.block = some body)
    (metadata : rv.metaView.blockAt q = some block) :
    rv.StepOutcome q n mode ↔
      match body[q.instruction]? with
      | some op => rv.opStep q n op mode
      | none => q.instruction = body.length ∧ rv.metaView.ControlStep q n block.ending mode := by
  unfold RegView.StepOutcome
  constructor
  · rintro ⟨bs, blk, hb, hk, step⟩
    cases Option.some.inj (hb.symm.trans fetched)
    cases Option.some.inj (hk.symm.trans metadata)
    cases hi : body[q.instruction]? <;> simpa only [hi] using step
  · intro h
    refine ⟨body, block, fetched, metadata, ?_⟩
    cases hi : body[q.instruction]? <;> simpa only [hi] using h

theorem memoryOutcome {memory : Memory lang profile} {q n : (MemoryRegisters language profile)} {mode : Bool}
    {block : MemoryBlock lang} (found : memory.blockAt q = some block) :
    memory.StepOutcome q n mode ↔
      match block.body[q.instruction]? with
      | some op => memory.InstructionStepWith q n false false op.instruction mode
      | none => q.instruction = block.body.length ∧ memory.ControlStep q n block.ending mode := by
  unfold Memory.StepOutcome
  constructor
  · rintro ⟨blk, other, step⟩
    cases Option.some.inj (other.symm.trans found)
    cases hi : block.body[q.instruction]? <;> simpa only [hi] using step
  · intro step
    refine ⟨block, found, ?_⟩
    cases hi : block.body[q.instruction]? <;> simpa only [hi] using step

theorem memoryEndOutcome {memory : Memory lang profile} {q n : (MemoryRegisters language profile)} {mode : Bool}
    {block : MemoryBlock lang} (found : memory.blockAt q = some block)
    (pc : block.body[q.instruction]? = none) :
    memory.StepOutcome q n mode ↔
      q.instruction = block.body.length ∧ memory.ControlStep q n block.ending mode := by
  apply (memoryOutcome found).trans
  rw [pc]

def operandValue (target : Memory lang profile) (base : Nat) (q : MemoryRegisters language profile)
    {ty : language.operands.Ty} : SSARead _ lang.literal ty → Option language.operands.Val
  | .literal value => language.literal ty value.encoding
  | .value value => target.loadValue q (BIR.register base value)

/-- A placed operand needs permission and initialized backing. Reading it
may then consume the source owner even if the target reads a register. -/
private def PlaceReadReady (m : Memory lang profile) (q : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace _ ty) (mode : ReadMode) : Prop :=
  let view := m.ownerView q place.logical.root ty .owned
  match mode with
  | .copy => language.operands.isCopy ty = true ∧ Own.ownerAccess view.1 view.2 .shared = true
  | .move => (Own.move view.1 view.2).isSome = true

private theorem moveValue {m : Memory lang profile} {p next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace _ ty} {v}
    (read : m.readValue p (.move place) = some (v, next)) :
    m.loadValue p place = some v := by
  simp only [Memory.readValue, bind, Option.bind] at read
  generalize m.ownerView p place.logical.root ty .owned = view at read
  obtain ⟨owners, id⟩ := view
  cases move : Own.move owners id with
  | none => rw [move] at read; cases read
  | some owners =>
    rw [move] at read
    cases found : m.loadValue p place with
    | none => rw [found] at read; cases read
    | some value =>
      rw [found] at read
      dsimp only at read
      split at read <;> exact congrArg some (Prod.mk.inj (Option.some.inj read)).1

private theorem PlaceReadReady.read {m : Memory lang profile} {p : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace _ ty} {mode v}
    (ready : PlaceReadReady m p place mode)
    (loaded : m.loadValue p place = some v) :
    ∃ next, m.readValue p (mode.toMemoryRead place) = some (v, next) := by
  cases mode with
  | copy =>
    exact ⟨p, (Memory.copyRead_iff ..).mpr ⟨ready.1, ready.2, loaded, rfl⟩⟩
  | move =>
    have existsRead := (Memory.moveRead_iff m p place).mpr ⟨ready, by simp [loaded]⟩
    obtain ⟨⟨value, next⟩, read⟩ := Option.isSome_iff_exists.mp existsRead
    have same := Option.some.inj ((moveValue read).symm.trans loaded)
    exact ⟨next, same ▸ read⟩

/-- Reads of one materialized place share backing and owner permission even
when virtual locals differ. -/
theorem MaterializedState.read {source target : Memory lang profile}
    {p q qt : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : Place _ ty} {mode : ReadMode} {value} {scope}
    (backing : MaterializedState q p place.root)
    (metadata : PlacementMetadata target source scope)
    (tracked : scope q.frame place.root)
    (evaluated : target.readValue q (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, qt)) :
    ∃ pt, source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, pt) := by
  let mat : MemoryPlace _ ty := ⟨place, .materialized⟩
  have load := backing.loadValue (place := place) metadata tracked profile.memoryTarget.addressCeiling
  have owner := backing.ownerView metadata tracked ty .owned
  cases mode with
  | copy =>
    obtain ⟨copy, access, loaded, _⟩ := (Memory.copyRead_iff ..).mp evaluated
    exact ⟨p, (Memory.copyRead_iff source p mat value p).mpr
      ⟨copy, owner ▸ access, load.symm.trans loaded, rfl⟩⟩
  | move =>
    change target.readValue q (.move mat) = _ at evaluated
    have available := (Memory.moveRead_iff target q mat).mp (by rw [evaluated]; rfl)
    exact PlaceReadReady.read (m := source) (p := p) (place := mat) (mode := .move)
      (show (Own.move (source.ownerView p place.root ty .owned).1
        (source.ownerView p place.root ty .owned).2).isSome = true from owner ▸ available.1)
      (load.symm.trans (moveValue evaluated))

theorem operandValue_read {m : Memory lang profile} {base q next ty v}
    {arg : SSARead language.operands.Ty lang.literal ty}
    (read : m.readValue q (BIR.registerRead base arg) = some (v, next)) :
    operandValue m base q arg = some v := by
  cases arg with
  | literal lit =>
    change m.readValue q (.literal lit) = _ at read
    rw [Memory.readLiteral_eq] at read
    obtain ⟨_, decoded, eq⟩ := Option.map_eq_some_iff.mp read
    exact (Prod.mk.inj eq).1 ▸ decoded
  | value value =>
    unfold BIR.registerRead at read
    split at read
    · exact ((Memory.copyRead_iff ..).mp read).2.2.1
    · exact moveValue read

/-- State correspondence at a renamed read. The relation compares backing
values and source permissions. The execution proof recovers the read and
its ownership update from those facts. -/
def OperandState (source target : Memory lang profile)
    (base : Nat) (p q : MemoryRegisters language profile) {ty : language.operands.Ty}
    (read : MemoryRead _ lang.literal ty)
    (operand : SSARead _ lang.literal ty) : Prop :=
  match read with
  | .literal _ => True
  | .copy place => PlaceReadReady source p place .copy ∧
      source.loadValue p place = operandValue target base q operand
  | .move place => PlaceReadReady source p place .move ∧
      source.loadValue p place = operandValue target base q operand

/-- A successful source read supplies the owner permission. The renaming
environment only needs to account for the value at the target operand. -/
theorem OperandState.of_readValue {source target : Memory lang profile}
    {p q next : MemoryRegisters language profile} {base ty value}
    {read : MemoryRead _ lang.literal ty} {operand : SSARead _ lang.literal ty}
    (sourceRead : source.readValue p read = some (value, next))
    (agreement : operandValue target base q operand = some value) :
    OperandState source target base p q read operand := by
  cases read with
  | literal => trivial
  | copy place =>
    obtain ⟨copy, ready, loaded, _⟩ := (Memory.copyRead_iff ..).mp sourceRead
    exact ⟨⟨copy, ready⟩, loaded.trans agreement.symm⟩
  | move place =>
    have ready := (Memory.moveRead_iff source p place).mp (by rw [sourceRead]; rfl)
    exact ⟨ready.1, (moveValue sourceRead).trans agreement.symm⟩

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
    have decoded := operandValue_read evaluated
    simp only [operandValue] at decoded
    exact ⟨p, by rw [Memory.readLiteral_eq, decoded]; rfl⟩
  | virtualCopy _ | virtualMove _ | materializedCopy | materializedMove =>
    exact state.1.read (state.2.trans (operandValue_read evaluated))

/-- A field binding may change its destination, but it preserves the field and its type. -/
theorem BindingsRename.fields {before after : Rho language.operands.Ty lang.literal}
    {source target} (rename : BindingsRename before source target after) :
    source.map (fun b => (b.1, b.2.1)) = target.map (fun b => (b.1, b.2.1)) := by
  induction rename with
  | nil => rfl
  | cons _ _ ih => exact congrArg (List.cons _) ih

/-- The two reads have already been aligned by operand simulation. This lemma
aligns field extraction independently of how the destinations are written. -/
theorem BindingsRename.values {before after : Rho language.operands.Ty lang.literal}
    {source target} (rename : BindingsRename before source target after) (value : language.operands.Val) :
    source.mapM (fun b => language.field value [b.1]) =
      target.mapM (fun b => language.field value [b.1]) := by
  induction rename with
  | nil => rfl
  | cons _ _ ih =>
    simp only [List.mapM_cons, ih]

/-- The value used to destructure is read using the aggregate's ownership mode. -/
def aggregateRead {ty : language.operands.Ty} (place : MemoryPlace _ ty) :
    MemoryRead _ lang.literal ty :=
  if language.operands.isCopy ty then .copy place else .move place

def aggregatePlace {ty : language.operands.Ty} (base : Nat) :
    SSAAggregate language.operands.Ty ty → MemoryPlace _ ty
  | .register r => BIR.register base r
  | .materialized place => ⟨place, .materialized⟩

#guard_msgs (drop info) in #print axioms aggregateRead.eq_1
#guard_msgs (drop info) in #print axioms aggregatePlace.eq_1
#guard_msgs (drop info) in #print axioms aggregatePlace.eq_2

/-- Materialized aggregates refer to the same backing place. A register
aggregate uses the value correspondence at its renamed virtual root. -/
def AggregateState (source target : Memory lang profile)
    (base : Nat) (p q : MemoryRegisters language profile)
    (related : MemoryRegisters language profile → MemoryRegisters language profile → Prop)
    {ty : language.operands.Ty} (src : MemoryPlace _ ty) (agg : SSAAggregate _ ty) : Prop :=
  match agg with
  | .materialized _ =>
    PlacementMetadata target source (fun fn root => fn = q.frame ∧ root = src.logical.root) ∧
      MaterializedState q p src.logical.root ∧
      ∀ v ps qs, source.readValue p (aggregateRead src) = some (v, ps) →
        target.readValue q (aggregateRead (aggregatePlace base agg)) = some (v, qs) → related ps qs
  | .register r =>
    OperandState source target base p q (aggregateRead src) (.value r) ∧
    ∀ v ps qs, source.readValue p (aggregateRead src) = some (v, ps) →
      target.readValue q (aggregateRead (aggregatePlace base agg)) = some (v, qs) → related ps qs

private theorem AggregateRenames.eval {source target : Memory lang profile} {base p q related ty src agg}
    {before readEnv : Rho language.operands.Ty lang.literal}
    (rename : AggregateRenames before (ty := ty) src agg readEnv)
    (state : AggregateState source target base p q related src agg)
    {v qt} (read : target.readValue q (aggregateRead (aggregatePlace base agg)) = some (v, qt)) :
    ∃ pt, source.readValue p (aggregateRead src) = some (v, pt) ∧ related pt qt := by
  cases rename with
  | materialized =>
    rename_i place
    simp only [aggregatePlace] at read
    obtain ⟨metaEq, backing, rel⟩ := state
    let mode := if language.operands.isCopy ty then ReadMode.copy else .move
    have same : mode.toMemoryRead (Literal := lang.literal) (⟨place, .materialized⟩ : MemoryPlace _ ty) =
        aggregateRead (lang := lang) ⟨place, .materialized⟩ := by
      by_cases copy : language.operands.isCopy ty = true <;> simp [mode, aggregateRead, copy, ReadMode.toMemoryRead]
    obtain ⟨pt, evaluated⟩ := backing.read metaEq ⟨rfl, rfl⟩ (same.symm ▸ read)
    exact ⟨pt, same ▸ evaluated, rel _ _ _ (same ▸ evaluated) read⟩
  | virtual slot =>
    obtain ⟨ready, rel⟩ := state
    have targetValue := operandValue_read (show target.readValue q (BIR.registerRead base (.value _)) =
      some (v, qt) from read)
    by_cases copy : language.operands.isCopy ty = true
    · simp only [aggregateRead, copy, ite_true] at ready rel read ⊢
      obtain ⟨pt, sourceRead⟩ := ready.1.read (ready.2.trans targetValue)
      exact ⟨pt, sourceRead, rel _ _ _ sourceRead read⟩
    · simp only [aggregateRead, copy, Bool.false_eq_true, ite_false] at ready rel read ⊢
      obtain ⟨pt, sourceRead⟩ := ready.1.read (ready.2.trans targetValue)
      exact ⟨pt, sourceRead, rel _ _ _ sourceRead read⟩

/-- The ordered field list induces an ordered parameter list with the same values. -/
inductive ParameterRenames : Rho language.operands.Ty lang.literal →
    List (Sigma (MemoryPlace language.operands.Ty)) → List (Sigma (SSADest language.operands.Ty)) →
    Rho language.operands.Ty lang.literal → Prop where
  | nil {rho : Rho language.operands.Ty lang.literal} : ParameterRenames rho [] [] rho
  | cons {before middle after : Rho language.operands.Ty lang.literal} {ty}
      {dst : MemoryPlace _ ty} {reg : SSADest _ ty} {source target} :
      DestRenames before dst reg middle → ParameterRenames middle source target after →
      ParameterRenames before (⟨ty, dst⟩ :: source) (⟨ty, reg⟩ :: target) after

theorem BindingsRename.parameters {before after : Rho language.operands.Ty lang.literal}
    {fields bindings} (rename : BindingsRename before fields bindings after) :
    ParameterRenames before (fields.map Prod.snd) (bindings.map Prod.snd) after := by
  induction rename with
  | nil => exact .nil
  | cons head _ ih => exact .cons head ih

private def decodeParameter (base : Nat) (parameter : Sigma (SSADest language.operands.Ty)) :
    Sigma (MemoryPlace language.operands.Ty) :=
  ⟨parameter.1, decodeDest base parameter.2⟩

/-- An existing source destination either shares the target's backing storage
or is a virtual root with permission to accept a value. -/
def ExistingDestinationState (source target : Memory lang profile)
    (p opened : MemoryRegisters language profile) {ty : language.operands.Ty}
    (dst : MemoryPlace _ ty) (reg : SSADest _ ty)
    (ceiling : Nat := profile.memoryTarget.addressCeiling) : Prop :=
  match reg with
  | .place place =>
    PlacementMetadata target source (fun fn root => fn = opened.frame ∧ root = place.root) ∧
      MaterializedState opened p place.root
  | .reg _ => ∃ owners, VirtualRootReady source p (ty := ty) dst.logical.root owners ceiling

def DestinationBacking (p q : MemoryRegisters language profile) {ty : language.operands.Ty}
    (dest : SSADest _ ty) : Prop :=
  match dest with
  | .place place => MaterializedState q p place.root
  | .reg _ => True

/-- A source write supplies readiness for a promoted root. For a shared
place it identifies the materialized declaration to which the producer's
placement theorem applies. -/
theorem DestRenames.existingState_of_sourceWrite {source target : Memory lang profile}
    (metadata : PlacementMetadata target source (fun fn root =>
      ∃ ty, source.rootType fn root = some ty ∧ source.classAt fn root = some .materialized))
    {p q next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {reg : SSADest _ ty}
    {before after : Rho _ lang.literal} {value ceiling}
    (rename : DestRenames (language := language) before dst reg after)
    (write : source.Writes p dst value next ceiling)
    (backing : DestinationBacking p q reg) :
    ExistingDestinationState source target p q dst reg ceiling := by
  cases rename with
  | materialized =>
    rename_i place
    refine ⟨metadata.restrict ?_, backing⟩
    rintro fn root ⟨rfl, rfl⟩
    letI := language.typeDecidableEq
    have valid := write.1.1
    unfold Memory.validPlace at valid
    have ⟨classified, typed⟩ := of_decide_eq_true valid
    change source.classAt p.frame place.root = some .materialized at classified
    have declared : ∃ rootTy, source.rootType p.frame place.root = some rootTy := by
      cases h : source.rootType p.frame place.root with
      | none => rw [h] at typed; cases typed
      | some rootTy => exact ⟨rootTy, rfl⟩
    obtain ⟨rootTy, slot⟩ := declared
    have same := (show MaterializedState q p place.root from backing).frame
    exact ⟨rootTy, same.symm ▸ slot, same.symm ▸ classified⟩
  | virtual => exact VirtualRootReady.ofWrites write

private theorem DestRenames.writeExisting {source target : Memory lang profile}
    {base p opened saved ty dst reg value ceiling} {before after : Rho language.operands.Ty lang.literal}
    (rename : DestRenames before (ty := ty) dst reg after)
    (state : ExistingDestinationState source target p opened dst reg ceiling)
    (write : target.Writes opened (decodeDest base reg) value saved ceiling) :
    ∃ result, source.Writes p dst value result ceiling := by
  cases rename with
  | materialized =>
    obtain ⟨metaEq, backing⟩ := state
    obtain ⟨result, stored, _⟩ := backing.writes metaEq ⟨rfl, rfl⟩ write
    exact ⟨result, stored⟩
  | virtual =>
    obtain ⟨owners, ready⟩ := state
    exact ⟨_, ready.writes value⟩

/-- Placement correspondence at one parameter batch. The slot rule is applied
at each prefix, while the capacity rules also account for rollback. -/
structure ParameterState (source target : Memory lang profile) (base : Nat)
    (related : MemoryRegisters language profile → MemoryRegisters language profile → Prop)
    (src : List (Sigma (MemoryPlace language.operands.Ty)))
    (dst : List (Sigma (SSADest language.operands.Ty))) : Prop where
  slot : ∀ {ty} {a : MemoryPlace _ ty} {b : SSADest _ ty} {before after : Rho _ lang.literal},
    DestRenames before a b after → ⟨ty, a⟩ ∈ src → ⟨ty, b⟩ ∈ dst →
    ∀ p q opened saved v ceiling, related p q →
      (if q.live.contains (decodeDest base b).logical.root then opened = q
        else target.Begins q (decodeDest base b).logical.root opened ceiling) →
      ∃ pOpen, (if p.live.contains a.logical.root then pOpen = p
        else source.Begins p a.logical.root pOpen ceiling) ∧
        ExistingDestinationState source target pOpen opened a b ceiling ∧
        ∀ pSaved, source.Writes pOpen a v pSaved ceiling →
          target.Writes opened (decodeDest base b) v saved ceiling → related pSaved saved
  space : ∀ {before after : Rho _ lang.literal} {as bs},
    ParameterRenames before as bs after → (∀ a ∈ as, a ∈ src) → (∀ b ∈ bs, b ∈ dst) →
    ∀ p q, related p q →
      (source.ParamSpaceFits as p ↔ target.ParamSpaceFits (bs.map (decodeParameter base)) q)
  ceiling : ∀ p q, related p q →
    source.transferCeiling p (src.map fun a => a.2.logical.root) =
      target.transferCeiling q (dst.map fun b => (decodeDest base b.2).logical.root)
  checkpoint : ∀ p q ceiling, related p q → target.TransferCheckpoint q ceiling →
    source.TransferCheckpoint p ceiling

theorem ParameterState.empty {source target : Memory lang profile} {base related}
    (ceiling : ∀ p q, related p q → source.transferCeiling p [] = target.transferCeiling q [])
    (checkpoint : ∀ p q limit, related p q → target.TransferCheckpoint q limit →
      source.TransferCheckpoint p limit) :
    ParameterState source target base related [] [] := by
  refine ⟨?_, ?_, ceiling, checkpoint⟩
  · intro _ _ _ _ _ _ member
    cases member
  · intro _ _ as bs _ subA subB p q _
    have empty : ∀ {α : Type} (xs : List α), (∀ a ∈ xs, a ∈ ([] : List α)) → xs = [] := by
      intro _ xs contained
      cases xs with
      | nil => rfl
      | cons a rest => exact (List.not_mem_nil (contained a (.head _))).elim
    rw [empty as subA, empty bs subB]
    exact Iff.rfl

private theorem ParameterRenames.writeParams {source target : Memory lang profile}
    {base related src dst before after}
    (state : ParameterState source target base related src dst)
    {as bs} (rename : ParameterRenames (language := language) (lang := lang) before as bs after)
    (subA : ∀ a ∈ as, a ∈ src) (subB : ∀ b ∈ bs, b ∈ dst)
    {values p q next mode ceiling} (rel : related p q)
    (writes : target.WriteParams (bs.map (decodeParameter base)) values q next mode ceiling) :
    ∃ stored, source.WriteParams as values p stored mode ceiling ∧ related stored next := by
  induction rename generalizing values p q next mode ceiling with
  | nil =>
    cases writes
    exact ⟨p, .nil _, rel⟩
  | @cons before middle after ty a b as bs head tail ih =>
    cases writes with
    | cons openTarget write rest =>
      obtain ⟨opened, openSource, writeState, preserve⟩ :=
        state.slot head (subA _ (.head _)) (subB _ (.head _)) _ _ _ _ _ _ rel openTarget
      obtain ⟨saved, writeSource⟩ := head.writeExisting writeState write
      have relSaved := preserve _ writeSource write
      obtain ⟨stored, tailWrites, relEnd⟩ :=
        ih (fun a h => subA a (.tail _ h)) (fun b h => subB b (.tail _ h)) relSaved rest
      exact ⟨stored, .cons openSource writeSource tailWrites, relEnd⟩
    | exhausted unavailable =>
      have capacity := state.space (.cons head tail) subA subB _ _ rel
      exact ⟨p, .exhausted (fun fits => unavailable (capacity.mp fits)), rel⟩

private theorem ParameterRenames.outcome {source target : Memory lang profile}
    {base related before after src dst values p q next mode}
    (rename : ParameterRenames (language := language) (lang := lang) before src dst after)
    (state : ParameterState source target base related src dst) (rel : related p q)
    (writes : target.ParamOutcome (dst.map (decodeParameter base)) values q next mode) :
    ∃ stored, source.ParamOutcome src values p stored mode ∧ related stored next := by
  cases mode
  · exact rename.writeParams state (fun _ h => h) (fun _ h => h) rel writes
  · obtain ⟨failed, ⟨checkpoint, validNext, valid⟩, cannotFit⟩ := writes
    obtain ⟨stored, failed', rel'⟩ := rename.writeParams state (fun _ h => h) (fun _ h => h) rel failed
    have equal := state.ceiling p q rel
    have equal' : source.transferCeiling p (src.map fun a => a.2.logical.root) =
        target.transferCeiling q ((dst.map (decodeParameter base)).map fun a => a.2.logical.root) := by
      simpa only [List.map_map, Function.comp_def, decodeParameter] using equal
    obtain ⟨validSource, writesSource, _⟩ := rename.writeParams state (fun _ h => h) (fun _ h => h) rel valid
    refine ⟨stored, ⟨failed', ⟨?_, validSource, ?_⟩, ?_⟩, rel'⟩
    · rw [equal']
      exact state.checkpoint _ _ _ rel checkpoint
    · rw [equal']
      exact writesSource
    · exact fun fit => cannotFit ((state.space rename (fun _ h => h) (fun _ h => h) _ _ rel).mp fit)

/-- Local backward simulation for destructure, with the field values and
the source write sequence derived in binding order. -/
theorem destructure_step {source target : Memory lang profile} {p q q' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {src : MemoryPlace _ ty} {aggregate : SSAAggregate _ ty}
    {fn block idx origin fields bindings} {before after : Rho language.operands.Ty lang.literal}
    {base : Nat} {exhausting : Bool} {related : MemoryRegisters language profile → MemoryRegisters language profile → Prop}
    (rename : InstRenames source fn block idx before ⟨origin, .destructure src fields⟩
      [.located origin (.destructure aggregate bindings)] [] after)
    (declarations : source.declarations = target.declarations)
    (readState : AggregateState source target base p q related src aggregate)
    (writeState : ParameterState source target base related (fields.map Prod.snd) (bindings.map Prod.snd))
    (advance : ∀ p q, related p q → related p.advance q.advance)
    (step : target.InstructionStepWith q q' false true
      (decodeInst base (.destructure aggregate bindings)) exhausting) :
    ∃ p', source.InstructionStep p p' false (.destructure src fields) exhausting ∧ related p' q' := by
  cases rename with
  | destructure rename destinations =>
    obtain ⟨value, qt, values, qs, hread, hfields, hvalues, hwrites, rfl⟩ := step
    have read : target.readValue q (aggregateRead (aggregatePlace base aggregate)) = some (value, qt) := hread
    obtain ⟨pt, hread', hrel⟩ := rename.eval readState read
    obtain ⟨ps, hwrites', hrel'⟩ := destinations.parameters.outcome writeState hrel
      (by simpa only [List.map_map, Function.comp_def, decodeParameter] using hwrites)
    refine ⟨ps.advance, ⟨value, pt, values, ps, hread', ?_, ?_, hwrites', rfl⟩, advance _ _ hrel'⟩
    · rw [declarations, destinations.fields]
      simpa only [List.map_map, Function.comp_def] using hfields
    · rw [destinations.values]
      simpa only [List.mapM_map, Function.comp_def] using hvalues

/-- Slice execution has no field projection, so a nonempty destructure
cannot extract the values required by its instruction step. -/
theorem slice_destructure_no_step {slice : Slice} {profile : Profile}
    {memory : Memory (sliceLoweringLanguage slice) profile}
    {q next : MemoryRegisters (sliceLanguage slice) profile} {ty : EarlyTy}
    {src : MemoryPlace EarlyTy ty} {bindings} {mode : Bool}
    (nonempty : bindings ≠ []) :
    ¬ memory.InstructionStep q next false (.destructure src bindings) mode := by
  rcases bindings with _ | ⟨binding, rest⟩
  · exact (nonempty rfl).elim
  · rintro ⟨value, _, fields, _, _, _, extracted, _, _⟩
    change (none : Option (List EarlyValue)) = some fields at extracted
    cases extracted

/-- A running, reachable state that fetches a nonempty slice destructure is
stuck. It therefore rules out the safe-source premise of behavior refinement. -/
theorem slice_destructure_stuck {slice : Slice} {profile : Profile}
    {memory : Memory (sliceLoweringLanguage slice) profile}
    {q : MemoryRegisters (sliceLanguage slice) profile} {ty : EarlyTy}
    {src : MemoryPlace EarlyTy ty} {bindings : List (FieldId × Sigma (MemoryPlace EarlyTy))}
    {block : MemoryBlock (sliceLoweringLanguage slice)} {origin : Origin}
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite memory q)
    (running : q.resourceExhausted = false) (blockAt : memory.blockAt q = some block)
    (fetched : block.body[q.instruction]? = some ⟨origin, .destructure src bindings⟩)
    (nonempty : bindings ≠ []) :
    (Memory.Execution (language := sliceLanguage slice)).stuck memory q := by
  refine ⟨reached, ?_, ?_⟩
  · intro next step
    obtain ⟨_, _, outcome⟩ := (Memory.execution_step_iff.mp step).exists_outcome
    exact slice_destructure_no_step nonempty (outcome.instructionAt blockAt fetched)
  · intro o observed
    have absent : memory.terminalObservation q = none := by
      unfold Memory.terminalObservation
      rw [running]
      simp only [Bool.false_eq_true, ite_false, blockAt, bind, Option.bind, fetched, Memory.instructionTrap]
    have result := Memory.execution_result_iff.mp observed
    simp [Memory.hostedResult, absent] at result

/-- A safe running source instruction with no trap has an instruction
outcome. Its resource mode is determined by the execution. -/
theorem instructionOutcome_of_safe {memory : Memory lang profile}
    {p : MemoryRegisters language profile} {block : MemoryBlock lang} {op}
    (safe : ProgramSafe (Memory.Execution (language := language)) memory)
    (reached : (Memory.Execution (language := language)).finite memory p)
    (running : p.resourceExhausted = false)
    (found : memory.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some op)
    (noTrap : memory.instructionTrap p op.instruction = none) :
    ∃ next exhausting, memory.InstructionStep p next false op.instruction exhausting := by
  have absent : memory.terminalObservation p = none := by
    unfold Memory.terminalObservation
    rw [running]
    simp only [Bool.false_eq_true, ite_false, found, bind, Option.bind, fetched, noTrap]
  have progresses : ∃ next, (Memory.Execution (language := language)).step memory p next := by
    by_cases existsStep : ∃ next, (Memory.Execution (language := language)).step memory p next
    · exact existsStep
    · refine (safe p ⟨reached, fun next step => existsStep ⟨next, step⟩, ?_⟩).elim
      intro obs result
      have impossible := Memory.execution_result_iff.mp result
      simp [Memory.hostedResult, absent] at impossible
  obtain ⟨next, step⟩ := progresses
  obtain ⟨_, mode, outcome⟩ := (Memory.execution_step_iff.mp step).exists_outcome
  have executed := outcome.instructionAt found fetched
  exact ⟨_, mode, executed⟩

/-- A non-hosted return in a safe execution must satisfy the return
signature of its saved continuation. In particular a discarded destination
admits only an empty operand list. -/
theorem returnDestinationTypes_of_safe {memory : Memory lang profile}
    {p : MemoryRegisters language profile} {block : MemoryBlock lang} {operand caller rest}
    (safe : ProgramSafe (Memory.Execution (language := language)) memory)
    (reached : (Memory.Execution (language := language)).finite memory p)
    (running : p.resourceExhausted = false)
    (found : memory.blockAt p = some block)
    (pc : p.instruction = block.body.length)
    (ending : block.ending = .ret operand)
    (callers : p.callers = caller :: rest) :
    operand.toList.map Sigma.fst = caller.destination.toList.map Sigma.fst := by
  have absent := Memory.terminalObservation_of_nonEntry_ret running found pc ending callers
  have progresses : ∃ next, (Memory.Execution (language := language)).step memory p next := by
    by_cases existsStep : ∃ next, (Memory.Execution (language := language)).step memory p next
    · exact existsStep
    · refine (safe p ⟨reached, fun next step => existsStep ⟨next, step⟩, ?_⟩).elim
      intro obs result
      have impossible := Memory.execution_result_iff.mp result
      simp [Memory.hostedResult, absent] at impossible
  obtain ⟨next, step⟩ := progresses
  obtain ⟨_, _, outcome⟩ := (Memory.execution_step_iff.mp step).exists_outcome
  have returned := outcome.terminatorAt found (List.getElem?_eq_none (Nat.le_of_eq pc.symm))
  rw [ending] at returned
  obtain ⟨saved, tail, _, _, _, savedCallers, _, _, types, _⟩ := returned
  obtain ⟨rfl, rfl⟩ := List.cons.inj (savedCallers.symm.trans callers)
  exact types

/-- At a safe source checked add, both existing destinations have a
successful source write. The checked add itself has no terminal trap or
allocation choice. -/
theorem addWithOverflow_steppable_of_safe {memory : Memory lang profile}
    {p : MemoryRegisters language profile} {block : MemoryBlock lang} {origin}
    {t : IntTy} {dst flag lhs rhs}
    (safe : ProgramSafe (Memory.Execution (language := language)) memory)
    (reached : (Memory.Execution (language := language)).finite memory p)
    (running : p.resourceExhausted = false)
    (found : memory.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .addWithOverflow t dst flag lhs rhs⟩) :
    ∃ next, memory.InstructionStep p next false (.addWithOverflow t dst flag lhs rhs) := by
  obtain ⟨_, mode, executed⟩ :=
    instructionOutcome_of_safe safe reached running found fetched rfl
  cases mode
  · exact ⟨_, executed⟩
  · exact (Memory.addWithOverflow_cannot_exhaust executed).elim

theorem sourceBlockStored {memory : Memory lang profile} {p : MemoryRegisters language profile}
    {block : MemoryBlock lang} (found : memory.blockAt p = some block) :
    ∃ locals graph, AList.lookup memory.functions p.frame = some (locals, graph) ∧
      block ∈ graph.blocks.toList ∧ block.id = p.block := by
  unfold Memory.blockAt Memory.graphAt at found
  cases row : AList.lookup memory.functions p.frame with
  | none => simp [row, bind, Option.bind] at found
  | some entry =>
    obtain ⟨locals, graph⟩ := entry
    simp only [row, Option.map_some, bind, Option.bind] at found
    exact ⟨locals, graph, rfl, by simpa using Array.mem_of_find?_eq_some found,
      eq_of_beq (Array.find?_some (p := fun b : MemoryBlock lang => b.id == p.block) found)⟩

open ReferenceSSA in
theorem buildSSA_checkedAt {slice : Slice}
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    (built : buildSSA source = .ok ssa) {p : MemoryRegisters (sliceLanguage slice) profile}
    {block : EarlyMemBlock slice} {origin t dst flag lhs rhs}
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (running : p.resourceExhausted = false)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .addWithOverflow t dst flag lhs rhs⟩) :
    StoredInstRenaming source ssa p.frame p.block p.instruction ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ ∧
      ∃ next, source.InstructionStep p next false (.addWithOverflow t dst flag lhs rhs) := by
  obtain ⟨_, _, lookup, inGraph, id⟩ := sourceBlockStored found
  obtain ⟨next, ticks⟩ := addWithOverflow_steppable_of_safe safe reached running found fetched
  exact ⟨id ▸ buildSSA_checkedRenaming built lookup inGraph fetched, next, ticks⟩

open ReferenceSSA in
theorem buildSSA_destructureAt {slice : Slice}
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    (built : buildSSA source = .ok ssa) {p : MemoryRegisters (sliceLanguage slice) profile}
    {block : EarlyMemBlock slice} {origin ty} {place : MemoryPlace EarlyTy ty} {fields}
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (running : p.resourceExhausted = false)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .destructure place fields⟩) :
    fields = [] ∧
      StoredInstRenaming source ssa p.frame p.block p.instruction ⟨origin, .destructure place fields⟩ := by
  obtain ⟨_, _, lookup, inGraph, id⟩ := sourceBlockStored found
  refine ⟨?_, id ▸ buildSSA_destructureRenaming built lookup inGraph fetched⟩
  cases fields with
  | nil => rfl
  | cons _ _ => exact (safe p (slice_destructure_stuck reached running found fetched (by simp))).elim

/-- A live destination or a virtual definition requires no fresh byte reservation.
For materialized destinations, source lifetime checking and shared backing provide liveness. -/
structure OverflowDestinationCapacity (target : Memory lang profile)
    (q : MemoryRegisters language profile) {ty : language.operands.Ty}
    (dest : MemoryPlace language.operands.Ty ty) : Prop where
  available : dest.logical.root ∈ q.live ∨ target.classAt q.frame dest.logical.root = some .virtual

/-- Source lifetime checking supplies the live root. The materialized part
of the state relation transfers its liveness to the decoded destination. -/
theorem OverflowDestinationCapacity.ofMaterialized {slice : Slice}
    {source target : Memory (sliceLoweringLanguage slice) profile}
    {p q : MemoryRegisters (sliceLanguage slice) profile}
    {ty : EarlyTy} {place : Place EarlyTy ty} {block op}
    (checked : SSALifetimes.check source = true)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (fetchedBlock : source.blockAt p = some block)
    (fetchedOp : block.body[p.instruction]? = some op)
    (needed : place.root ∈ SSALifetimes.needsLive op.instruction)
    (backing : MaterializedState p q place.root) :
    OverflowDestinationCapacity target q ⟨place, .materialized⟩ := by
  have live := SSALifetimes.check_execution_sound checked reached fetchedBlock fetchedOp needed
  exact ⟨.inl (List.contains_iff_mem.mp (backing.live.symm.trans (List.contains_iff_mem.mpr live)))⟩

theorem OverflowDestinationCapacity.afterRead {target : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty argTy : language.operands.Ty}
    {dest : MemoryPlace _ ty} {operand : MemoryRead _ lang.literal argTy} {value}
    (capacity : OverflowDestinationCapacity target q dest)
    (read : target.readValue q operand = some (value, next)) :
    OverflowDestinationCapacity target next dest := by
  have same := Memory.readValue_frame read
  rcases capacity.available with live | virtual
  · exact ⟨.inl ((Concrete.Memory.readValue_live target q next operand read).symm ▸ live)⟩
  · exact ⟨.inr (same.frame.symm ▸ virtual)⟩

theorem paramSpace_of_live_or_virtual {target : Memory lang profile} {q : MemoryRegisters language profile}
    {params : List (Sigma (MemoryPlace language.operands.Ty))}
    (available : ∀ p ∈ params,
      p.2.logical.root ∈ q.live ∨ target.classAt q.frame p.2.logical.root = some .virtual) :
    target.ParamSpaceFits params q := by
  have empty : ∀ live, (∀ root ∈ q.live, root ∈ live) →
      target.freshLayoutsFrom q.frame live (params.map fun p => p.2.logical.root) = [] := by
    induction params with
    | nil => intros; rfl
    | cons p ps ih =>
      intro live includes
      have tail := ih (fun p mem => available p (.tail _ mem))
      rcases available p (.head _) with member | virtual
      · simp [Memory.freshLayoutsFrom, includes _ member, tail live includes]
      · have extended : ∀ root ∈ q.live, root ∈ p.2.logical.root :: live :=
          fun root member => .tail _ (includes root member)
        simp [Memory.freshLayoutsFrom, virtual, tail live includes, tail _ extended]
  unfold Memory.ParamSpaceFits Memory.freshLayouts
  rw [empty q.live (fun _ member => member)]
  trivial

/-- A read can only invalidate the root it consumes. -/
theorem virtualLoad_afterRead {memory : Memory lang profile} {q after : MemoryRegisters language profile}
    {ty readTy : language.operands.Ty} {root : PlaceId} {operand : MemoryRead _ lang.literal readTy} {v}
    (separate : ∀ place, operand = .move place → place.logical.root ≠ root)
    (read : memory.readValue q operand = some (v, after)) :
    memory.loadValue after (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) =
      memory.loadValue q (ty := ty) ⟨⟨root, []⟩, .virtual⟩ := by
  cases operand with
  | literal lit =>
    rw [Memory.readLiteral_eq] at read
    obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp read
    cases (Prod.mk.inj eq).2
    rfl
  | copy place =>
    obtain rfl := (memory.copyRead_iff q place v after).mp read |>.2.2.2
    rfl
  | move place =>
    have distinct := separate place rfl
    simp only [Memory.readValue] at read
    obtain ⟨owners, moved, rest⟩ := Option.bind_eq_some_iff.mp read
    obtain ⟨value, loaded, finish⟩ := Option.bind_eq_some_iff.mp rest
    split at finish
    · cases Option.some.inj finish
      have different : (place.logical.root == root) = false := beq_eq_false_iff_ne.mpr distinct
      have init : Memory.initializedAt (profile := profile) {q with movedFields := (place.logical.root, place.logical.path) :: q.movedFields}
          root [] = Memory.initializedAt q root [] := by
        unfold Memory.initializedAt
        change (q.initialized.contains root &&
          !((place.logical.root == root && pathsOverlap [] place.logical.path) ||
            q.movedFields.any (fun row => row.1 == root && pathsOverlap [] row.2))) = _
        rw [different]
        rfl
      simp only [Memory.loadValue, init]
      rfl
    · cases Option.some.inj finish
      simp only [Memory.loadValue, Memory.initializedAt, Memory.loadBacking, Memory.validPlace,
        AList.lookup_erase, ite_eq_right (Ne.symm distinct)]
      simp only [List.contains_eq_mem, List.mem_erase_of_ne (Ne.symm distinct)]

/-- A successful later operand read can use only values that were
readable before an earlier register read. A moved register is erased. -/
theorem operandValue_beforeRegisterRead {memory : Memory lang profile}
    {q after : MemoryRegisters language profile} {base ty readTy v value}
    {operand : SSARead _ lang.literal ty} {first : SSARead _ lang.literal readTy}
    (evaluated : memory.readValue q (BIR.registerRead base first) = some (v, after))
    (later : operandValue memory base after operand = some value) :
    operandValue memory base q operand = some value := by
  cases operand with
  | literal => exact later
  | value secondReg =>
    change memory.loadValue after (BIR.register base secondReg) = some value at later
    change memory.loadValue q (BIR.register base secondReg) = some value
    cases first with
    | literal literal =>
      change memory.readValue q (.literal literal) = some (v, after) at evaluated
      rw [Memory.readLiteral_eq] at evaluated
      obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp evaluated
      exact (Prod.mk.inj eq).2.symm ▸ later
    | value firstReg =>
      unfold BIR.registerRead at evaluated
      split at evaluated
      · exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2 ▸ later
      · let firstRoot := (BIR.register (language := language) base firstReg).logical.root
        let secondRoot := (BIR.register (language := language) base secondReg).logical.root
        by_cases eq : firstRoot = secondRoot
        · have got := virtualLoad_lookup later
          simp only [Memory.readValue] at evaluated
          obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp evaluated
          obtain ⟨_, _, finish⟩ := Option.bind_eq_some_iff.mp rest
          cases (Prod.mk.inj (Option.some.inj finish)).2
          change AList.lookup (AList.erase q.virtualValues firstRoot) secondRoot = some value at got
          rw [AList.lookup_erase, eq] at got
          simp at got
        · exact (virtualLoad_afterRead (ty := ty) (root := secondRoot)
            (fun _ same => by cases same; exact eq) evaluated).symm.trans later

/-- Opening and saving a virtual whole-root destination leaves other
virtual roots' backing intact. -/
theorem virtualLoad_afterDefinition {memory : Memory lang profile} {q opened saved : MemoryRegisters language profile}
    {ty writeTy : language.operands.Ty} {root written : PlaceId} {value ceiling}
    (distinct : root ≠ written)
    (virtual : memory.classAt q.frame written = some .virtual)
    (beginning : if q.live.contains written then opened = q else memory.Begins q written opened ceiling)
    (write : memory.Writes opened (⟨⟨written, []⟩, .virtual⟩ : MemoryPlace _ writeTy) value saved ceiling) :
    memory.loadValue saved (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) =
      memory.loadValue q (ty := ty) ⟨⟨root, []⟩, .virtual⟩ := by
  have openedLoad : memory.loadValue opened (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) =
      memory.loadValue q (ty := ty) ⟨⟨root, []⟩, .virtual⟩ := by
    split at beginning
    · rw [beginning]
    · rcases beginning.2 with ⟨_, rfl⟩ | ⟨cls, _⟩
      · simp [Memory.loadValue, Memory.initializedAt, Memory.loadBacking, Memory.validPlace, distinct] <;> rfl
      · cases virtual.symm.trans cls
  rw [← openedLoad]
  have evaluated := write.2.2.1
  simp only [Memory.writeValue] at evaluated
  split at evaluated
  · cases evaluated
  · obtain ⟨owners, _, savedEq⟩ := Option.bind_eq_some_iff.mp evaluated
    change some (storeVirtualRoot opened written writeTy value owners) = some saved at savedEq
    cases Option.some.inj savedEq
    simp only [storeVirtualRoot, Memory.markWritten, Memory.loadValue, Memory.loadBacking, Memory.validPlace,
      Memory.initializedAt]
    have initialized :
        (if opened.initialized.contains written then opened.initialized else written :: opened.initialized).contains root =
          opened.initialized.contains root := by
      split <;> simp [distinct]
    have fields : (opened.movedFields.filter fun (owner, moved) => owner != written || ![].isPrefixOf moved).any
        (fun (owner, moved) => owner == root && pathsOverlap [] moved) =
        opened.movedFields.any (fun (owner, moved) => owner == root && pathsOverlap [] moved) := by
      rw [List.any_filter]
      apply List.any_congr rfl
      intro entry
      obtain ⟨owner, path⟩ := entry
      by_cases eq : owner = root <;> simp [eq, distinct]
    rw [initialized, fields, AList.lookup_cons, ite_eq_right (Ne.symm distinct), AList.lookup_erase, ite_eq_right distinct]
    rfl

/-- A batch of register definitions preserves any whole virtual root
outside its destinations. -/
theorem virtualLoad_afterVirtualParams {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {root : PlaceId} {params values mode ceiling}
    (writes : memory.WriteParams params values q next mode ceiling)
    (virtual : ∀ dst ∈ params, dst.2 = ⟨⟨dst.2.logical.root, []⟩, .virtual⟩ ∧
      memory.classAt q.frame dst.2.logical.root = some .virtual)
    (distinct : ∀ dst ∈ params, root ≠ dst.2.logical.root) :
    memory.loadValue next (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) =
      memory.loadValue q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) := by
  induction writes with
  | nil => rfl
  | @cons writeTy dst params v vs start opened saved final mode ceiling began wrote tail ih =>
    obtain ⟨shape, classified⟩ := virtual ⟨writeTy, dst⟩ (.head _)
    have openFrame : opened.frame = start.frame := by
      split at began
      · rw [began]
      · rcases began.2 with ⟨_, rfl⟩ | ⟨physical, _⟩
        · rfl
        · cases classified.symm.trans physical
    have savedFrame := (writesPoint wrote).2.2.1.trans openFrame
    rw [ih (fun dst member => ⟨(virtual dst (.tail _ member)).1,
      savedFrame.symm ▸ (virtual dst (.tail _ member)).2⟩)
      (fun dst member => distinct dst (.tail _ member))]
    exact virtualLoad_afterDefinition (distinct ⟨writeTy, dst⟩ (.head _)) classified began
      (show memory.Writes opened ⟨⟨dst.logical.root, []⟩, .virtual⟩ v saved ceiling from by
        rw [← shape]
        exact wrote)
  | exhausted => rfl

private theorem loadValue_tracked {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace _ ty} {value}
    (loaded : memory.loadValue q place = some value) :
    ∃ rootTy, memory.rootType q.frame place.logical.root = some rootTy ∧
      memory.classAt q.frame place.logical.root = some place.storage := by
  unfold Memory.loadValue at loaded
  split at loaded
  · unfold Memory.loadBacking at loaded
    split at loaded
    · cases loaded
    · rename_i valid
      have validPlace : memory.validPlace q place = true := by
        cases h : memory.validPlace q place <;> simp_all
      letI := language.typeDecidableEq
      unfold Memory.validPlace at validPlace
      obtain ⟨classified, typed⟩ := of_decide_eq_true validPlace
      cases declared : memory.rootType q.frame place.logical.root with
      | none => rw [declared] at typed; cases typed
      | some rootTy => exact ⟨rootTy, rfl, classified⟩
  · cases loaded

private theorem loadValue_class {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace _ ty} {value}
    (loaded : memory.loadValue q place = some value) :
    memory.classAt q.frame place.logical.root = some place.storage := by
  obtain ⟨_, _, classified⟩ := loadValue_tracked loaded
  exact classified

/-- A stored synthetic load executes its original physical read, leaves a
readable backing value in the fresh register, and uses no byte allocation. -/
theorem syntheticLoad_simulates {rv : RegView lang profile} {source : Memory lang profile}
    {p q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : Place _ ty} {dst : SSAValue _ ty} {base site mode exhausting scope}
    (metadata : PlacementMetadata rv.metaView source scope)
    (tracked : scope q.frame place.root)
    (backing : MaterializedState q p place.root)
    (registerClass : rv.metaView.classAt q.frame (BIR.register base dst).logical.root = some .virtual)
    (step : rv.opStep q next (decodeRegOp base (.synthetic site (.load mode dst place))) exhausting) :
    exhausting = false ∧ ∃ value pt,
      source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, pt) ∧
      rv.metaView.loadValue next (BIR.register base dst) = some value ∧
      ∀ {regTy : language.operands.Ty} (reg : SSAValue _ regTy) {old}, reg.id ≠ dst.id →
        rv.metaView.loadValue q (BIR.register base reg) = some old →
        rv.metaView.loadValue next (BIR.register base reg) = some old := by
  obtain ⟨value, readState, stored, read, write, rfl⟩ := step
  have sameFrame := (Memory.readValue_frame read).frame
  have capacity : rv.metaView.ParamSpaceFits [⟨ty, BIR.register base dst⟩] readState :=
    paramSpace_of_live_or_virtual (fun parameter member => by
      cases List.mem_singleton.mp member
      exact .inr (sameFrame.symm ▸ registerClass))
  cases exhausting with
  | true => exact (capacity.not_exhausted write).elim
  | false =>
    obtain ⟨pt, sourceRead⟩ := backing.read metadata tracked read
    cases write with
    | cons began wrote tail =>
      cases tail
      refine ⟨rfl, value, pt, sourceRead,
        (loadValue_advance (m := rv.metaView) _ _).trans wrote.2.2.2.1, ?_⟩
      intro regTy reg old distinct previous
      have apart : (BIR.register (language := language) base reg).logical.root ≠
          (BIR.register (language := language) base dst).logical.root := by
        intro eq
        apply distinct
        exact Nat.add_left_cancel (congrArg PlaceId.id eq)
      have physical : rv.metaView.classAt q.frame place.root = some .materialized := by
        cases mode with
        | copy => exact loadValue_class ((Memory.copyRead_iff ..).mp read).2.2.1
        | move => exact loadValue_class (moveValue read)
      have preserved := virtualLoad_afterRead (ty := regTy) (fun moved movedEq => by
        cases mode with
        | copy => cases movedEq
        | move =>
          cases movedEq
          intro same
          have temporary := loadValue_class previous
          change rv.metaView.classAt q.frame (BIR.register base reg).logical.root = some .virtual at temporary
          rw [same] at physical
          cases physical.symm.trans temporary) read
      exact (loadValue_advance (m := rv.metaView) _ _).trans
        ((virtualLoad_afterDefinition apart (sameFrame.symm ▸ registerClass) began wrote).trans
          (preserved.trans previous))

/-- A physical read preserves virtual backing, including the absence
of a value at a virtual place. -/
theorem virtualLoad_afterMaterializedRead {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root : PlaceId}
    {ty readTy : language.operands.Ty} {place : Place _ readTy} {mode : ReadMode} {value}
    (physical : memory.classAt q.frame place.root = some .materialized)
    (evaluated : memory.readValue q (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, next)) :
    memory.loadValue next (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) =
      memory.loadValue q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) := by
  by_cases equal : place.root = root
  · subst root
    have unavailable (state : MemoryRegisters language profile) (frame : state.frame = q.frame) :
        memory.loadValue state (⟨⟨place.root, []⟩, .virtual⟩ : MemoryPlace _ ty) = none := by
      cases loaded : memory.loadValue state (⟨⟨place.root, []⟩, .virtual⟩ : MemoryPlace _ ty) with
      | none => rfl
      | some v =>
        have classified := loadValue_class loaded
        change memory.classAt state.frame place.root = some .virtual at classified
        rw [frame, physical] at classified
        cases classified
    rw [unavailable _ (Memory.readValue_frame evaluated).frame, unavailable _ rfl]
  · exact virtualLoad_afterRead (fun moved same => by
      cases mode with
      | copy => cases same
      | move => cases same; exact equal) evaluated

/-- Decoding a synthetic load preserves the backing of every other
register, whether or not that register currently holds a value. -/
theorem syntheticLoad_preserves_register {rv : RegView lang profile}
    {q next : MemoryRegisters language profile} {ty oldTy : language.operands.Ty}
    {place : Place _ ty} {dst : SSAValue _ ty} {old : SSAValue _ oldTy} {base site mode}
    (physical : rv.metaView.classAt q.frame place.root = some .materialized)
    (registerClass : rv.metaView.classAt q.frame (BIR.register base dst).logical.root = some .virtual)
    (distinct : old.id ≠ dst.id)
    (step : rv.opStep q next (decodeRegOp base (.synthetic site (.load mode dst place))) false) :
    rv.metaView.loadValue next (BIR.register base old) =
      rv.metaView.loadValue q (BIR.register base old) := by
  obtain ⟨value, read, stored, evaluated, writes, rfl⟩ := step
  cases writes with
  | cons began wrote tail =>
    cases tail
    have apart : (BIR.register (language := language) base old).logical.root ≠
        (BIR.register (language := language) base dst).logical.root := by
      intro eq
      exact distinct (Nat.add_left_cancel (congrArg PlaceId.id eq))
    exact (loadValue_advance (m := rv.metaView) _ _).trans
      ((virtualLoad_afterDefinition apart ((Memory.readValue_frame evaluated).frame.symm ▸ registerClass)
        began wrote).trans (virtualLoad_afterMaterializedRead physical evaluated))

/-- The byte-backed and addressed tables contain no entries for a virtual
whole root. A virtual root also has no partially moved fields. -/
structure VirtualRootDetached (q : MemoryRegisters language profile) (root : PlaceId) : Prop where
  zero : AList.lookup q.zeroValues root = none
  address : AList.lookup q.addressIds root = none
  fields : ∀ row ∈ q.movedFields, row.1 ≠ root

theorem erase_of_lookup_none {α : Type} (table : AList PlaceId α) (root : PlaceId)
    (absent : AList.lookup table root = none) : AList.erase table root = table := by
  induction table with
  | nil => rfl
  | cons row rows ih =>
    obtain ⟨key, value⟩ := row
    by_cases eq : key = root
    · simp [AList.lookup, eq] at absent
    · simp only [AList.lookup, eq, ite_false] at absent
      simp [AList.erase_cons, eq, ih absent]

private theorem materializedBacking_afterVirtualMove {source : Memory lang profile}
    {p q next : MemoryRegisters language profile} {ty : language.operands.Ty} {root tracked : PlaceId} {value}
    (backing : MaterializedState p q tracked)
    (detached : VirtualRootDetached p root)
    (distinct : tracked ≠ root)
    (read : source.readValue p (.move (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty)) = some (value, next)) :
    MaterializedState next q tracked := by
  simp only [Memory.readValue] at read
  obtain ⟨owners, _, rest⟩ := Option.bind_eq_some_iff.mp read
  obtain ⟨v, _, after⟩ := Option.bind_eq_some_iff.mp rest
  cases (Prod.mk.inj (Option.some.inj after)).2
  refine ⟨backing.frame, backing.live, ?_, backing.moved, backing.materialized, ?_, backing.bytes,
    backing.addressIds, backing.nextAddressId, ?_⟩
  · change (p.initialized.erase root).contains tracked = _
    simp only [List.contains_eq_mem, List.mem_erase_of_ne distinct]
    simpa only [List.contains_eq_mem] using backing.initialized
  · change AList.erase p.zeroValues root = _
    rw [erase_of_lookup_none _ _ detached.zero]
    exact backing.zeroValues
  · change (match AList.lookup p.addressIds root with | none => p.ownership | some id => _) = _
    rw [detached.address]
    exact backing.ownership

private theorem virtualRead_preservesBacking {source : Memory lang profile}
    {p q next : MemoryRegisters language profile} {ty : language.operands.Ty} {rho after site operand v}
    {read : MemoryRead _ lang.literal ty} {root : PlaceId}
    (rename : ReadRenames (language := language) site rho read [] operand after)
    (evaluated : source.readValue p read = some (v, next))
    (detached : ∀ root, source.classAt p.frame root = some .virtual → VirtualRootDetached p root)
    (classified : source.classAt p.frame root = some .materialized)
    (backing : MaterializedState p q root) : MaterializedState next q root := by
  cases rename with
  | literal =>
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj eq).2 ▸ backing
  | virtualCopy _ =>
    exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2 ▸ backing
  | virtualMove slot =>
    have virtual := loadValue_class (moveValue evaluated)
    exact materializedBacking_afterVirtualMove backing (detached _ virtual) (by
      intro same
      rw [same] at classified
      cases virtual.symm.trans classified) evaluated

private theorem MaterializedState.afterVirtualBegin {memory : Memory lang profile}
    {p q opened : MemoryRegisters language profile} {root tracked : PlaceId}
    (backing : MaterializedState p q tracked)
    (distinct : tracked ≠ root)
    (virtual : memory.classAt p.frame root = some .virtual)
    (beginning : if p.live.contains root then opened = p else memory.Begins p root opened) :
    MaterializedState opened q tracked ∧
      (∀ other, VirtualRootDetached p other → VirtualRootDetached opened other) := by
  split at beginning
  · cases beginning
    exact ⟨backing, fun _ h => h⟩
  · rcases beginning.2 with ⟨_, rfl⟩ | ⟨cls, _⟩
    · refine ⟨⟨backing.frame, ?_, backing.initialized, backing.moved, backing.materialized,
        backing.zeroValues, backing.bytes, backing.addressIds, backing.nextAddressId, backing.ownership⟩,
        fun _ h => ⟨h.zero, h.address, h.fields⟩⟩
      simpa [distinct] using backing.live
    · cases virtual.symm.trans cls

private theorem MaterializedState.afterVirtualWrite {memory : Memory lang profile}
    {p q saved : MemoryRegisters language profile} {ty : language.operands.Ty} {root tracked : PlaceId} {value ceiling}
    (backing : MaterializedState p q tracked)
    (distinct : tracked ≠ root)
    (detached : VirtualRootDetached p root)
    (write : memory.Writes p (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) value saved ceiling) :
    MaterializedState saved q tracked := by
  have evaluated := write.2.2.1
  simp only [Memory.writeValue] at evaluated
  split at evaluated
  · cases evaluated
  · obtain ⟨owners, _, savedEq⟩ := Option.bind_eq_some_iff.mp evaluated
    change some (storeVirtualRoot p root ty value owners) = some saved at savedEq
    cases Option.some.inj savedEq
    refine ⟨backing.frame, backing.live, ?_, ?_, backing.materialized, backing.zeroValues, backing.bytes,
      backing.addressIds, backing.nextAddressId, ?_⟩
    · change (if p.initialized.contains root then p.initialized else root :: p.initialized).contains tracked = _
      split <;> simpa [distinct] using backing.initialized
    · change (p.movedFields.filter fun row => row.1 != root || ![].isPrefixOf row.2) = q.movedFields
      rw [← backing.moved]
      apply List.filter_eq_self.mpr
      intro row member
      simp [detached.fields row member]
    · change (match AList.lookup p.addressIds root with | none => p.ownership | some id => _) = _
      rw [detached.address]
      exact backing.ownership

private theorem memoryWrite_live_initialized {memory : Memory lang profile}
    {p next : MemoryRegisters language profile} {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {value ceiling}
    (write : memory.Writes p dst value next ceiling) :
    next.live = p.live ∧
      next.initialized = if p.initialized.contains dst.logical.root then p.initialized
        else dst.logical.root :: p.initialized := by
  have evaluated := write.2.2.1
  unfold Memory.writeValue at evaluated
  dsimp only at evaluated
  split at evaluated
  · cases evaluated
  · obtain ⟨owners, _, finish⟩ := Option.bind_eq_some_iff.mp evaluated
    cases storage : dst.storage
    · try simp only [storage] at finish
      obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp finish
      cases Option.some.inj eq
      exact ⟨rfl, rfl⟩
    · try simp only [storage] at finish
      split at finish
      · obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp finish
        cases Option.some.inj eq
        exact ⟨rfl, rfl⟩
      · obtain ⟨_, _, more⟩ := Option.bind_eq_some_iff.mp finish
        obtain ⟨_, _, pending⟩ := Option.bind_eq_some_iff.mp more
        obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp pending
        cases Option.some.inj eq
        exact ⟨rfl, rfl⟩

theorem write_initialized {memory : Memory lang profile}
    {p next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {dst : MemoryPlace _ ty} {value ceiling}
    (write : memory.Writes p dst value next ceiling) :
    next.initialized = if p.initialized.contains dst.logical.root then p.initialized
      else dst.logical.root :: p.initialized :=
  (memoryWrite_live_initialized write).2

theorem writes_preserve_live {memory : Memory lang profile}
    {p next : MemoryRegisters language profile} {ty dst value ceiling}
    (write : memory.Writes p (ty := ty) dst value next ceiling) : next.live = p.live :=
  (memoryWrite_live_initialized write).1

theorem write_live {memory : Memory lang profile} {p next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {value ceiling}
    (write : memory.Writes p dst value next ceiling) :
    p.live.contains dst.logical.root = true := by
  cases live : p.live.contains dst.logical.root with
  | true => rfl
  | false =>
    have evaluated := write.2.2.1
    simp [Memory.writeValue] at evaluated
    have contradiction := List.contains_iff_mem.mpr evaluated.1.1
    rw [live] at contradiction
    cases contradiction


private theorem initializedLive_afterWrite {memory : Memory lang profile}
    {p saved : MemoryRegisters language profile} {ty : language.operands.Ty}
    {dst : MemoryPlace _ ty} {value ceiling}
    (initializedLive : ∀ root ∈ p.initialized, root ∈ p.live)
    (write : memory.Writes p dst value saved ceiling) :
    ∀ root ∈ saved.initialized, root ∈ saved.live := by
  intro root initialized
  rw [(memoryWrite_live_initialized write).1]
  rw [(memoryWrite_live_initialized write).2] at initialized
  split at initialized
  · exact initializedLive root initialized
  · rcases List.mem_cons.mp initialized with rfl | member
    · exact List.contains_iff_mem.mp (write_live write)
    · exact initializedLive root member

private theorem MaterializedState.afterSharedWrite {source target : Memory lang profile}
    {p q ps qs : MemoryRegisters language profile} {ty : language.operands.Ty} {place : Place _ ty}
    {root : PlaceId} {value scope ceiling}
    (sum : MaterializedState p q place.root) (other : MaterializedState p q root)
    (metadata : PlacementMetadata source target scope)
    (tracked : scope p.frame place.root)
    (left : source.Writes p ⟨place, .materialized⟩ value ps ceiling)
    (right : target.Writes q ⟨place, .materialized⟩ value qs ceiling) :
    MaterializedState ps qs root := by
  obtain ⟨matching, written, after⟩ := sum.writes metadata tracked left
  have equal := Option.some.inj (written.2.2.1.symm.trans right.2.2.1)
  subst matching
  have sf := memoryWrite_live_initialized left
  have tf := memoryWrite_live_initialized right
  refine ⟨after.frame, ?_, ?_, after.moved, after.materialized, after.zeroValues, after.bytes,
    after.addressIds, after.nextAddressId, after.ownership⟩
  · rw [sf.1, tf.1]
    exact other.live
  · rw [sf.2, tf.2, ← sum.initialized]
    split
    · exact other.initialized
    · simp only [List.contains_cons, other.initialized]

private theorem read_preserves_detached {memory : Memory lang profile}
    {q read : MemoryRegisters language profile} {ty : language.operands.Ty} {root value}
    {operand : MemoryRead _ lang.literal ty}
    (detached : VirtualRootDetached q root)
    (separate : ∀ place, operand = .move place → place.logical.path = [] ∨ place.logical.root ≠ root)
    (evaluated : memory.readValue q operand = some (value, read)) :
    VirtualRootDetached read root := by
  cases operand with
  | literal lit =>
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, same⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj same).2 ▸ detached
  | copy place => exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2 ▸ detached
  | move place =>
    simp only [Memory.readValue] at evaluated
    obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨_, _, after⟩ := Option.bind_eq_some_iff.mp rest
    split at after
    · rename_i partialPath
      cases (Prod.mk.inj (Option.some.inj after)).2
      refine ⟨detached.zero, detached.address, ?_⟩
      intro row member
      rcases List.mem_cons.mp member with rfl | member
      · rcases separate place rfl with whole | distinct
        · simp [whole] at partialPath
        · exact distinct
      · exact detached.fields row member
    · cases (Prod.mk.inj (Option.some.inj after)).2
      exact ⟨by simp [AList.lookup_erase, detached.zero], detached.address, detached.fields⟩

theorem read_preserves_initialized_unique {memory : Memory lang profile}
    {q read : MemoryRegisters language profile} {ty : language.operands.Ty} {value}
    {operand : MemoryRead _ lang.literal ty}
    (unique : q.initialized.Nodup)
    (evaluated : memory.readValue q operand = some (value, read)) :
    read.initialized.Nodup := by
  cases operand with
  | literal lit =>
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, same⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj same).2 ▸ unique
  | copy place => exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2 ▸ unique
  | move place =>
    simp only [Memory.readValue] at evaluated
    obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨_, _, after⟩ := Option.bind_eq_some_iff.mp rest
    split at after <;> cases (Prod.mk.inj (Option.some.inj after)).2
    · exact unique
    · exact unique.erase _

private theorem virtualWrite_preserves_detached {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty} {written root value ceiling}
    (detached : VirtualRootDetached q root)
    (write : memory.Writes q (⟨⟨written, []⟩, .virtual⟩ : MemoryPlace _ ty) value next ceiling) :
    VirtualRootDetached next root := by
  have evaluated := write.2.2.1
  simp only [Memory.writeValue] at evaluated
  split at evaluated
  · cases evaluated
  · obtain ⟨owners, _, savedEq⟩ := Option.bind_eq_some_iff.mp evaluated
    change some (storeVirtualRoot q written ty value owners) = some next at savedEq
    cases Option.some.inj savedEq
    exact ⟨detached.zero, detached.address, fun row member => detached.fields row (List.mem_filter.mp member).1⟩

private theorem write_preserves_initialized_unique {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {value ceiling}
    (unique : q.initialized.Nodup) (write : memory.Writes q dst value next ceiling) :
    next.initialized.Nodup := by
  rw [(memoryWrite_live_initialized write).2]
  split
  · exact unique
  · rename_i absent
    exact List.nodup_cons.mpr ⟨fun member => absent (List.contains_iff_mem.mpr member), unique⟩

private theorem read_preserves_nextAddressId {memory : Memory lang profile}
    {q read : MemoryRegisters language profile} {ty : language.operands.Ty} {value}
    {operand : MemoryRead _ lang.literal ty}
    (evaluated : memory.readValue q operand = some (value, read)) :
    read.nextAddressId = q.nextAddressId := by
  cases operand with
  | literal lit =>
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, same⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj same).2 ▸ rfl
  | copy place => rw [((Memory.copyRead_iff ..).mp evaluated).2.2.2]
  | move place =>
    simp only [Memory.readValue] at evaluated
    obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨_, _, after⟩ := Option.bind_eq_some_iff.mp rest
    split at after <;> cases (Prod.mk.inj (Option.some.inj after)).2 <;> rfl

private theorem read_preserves_addressIds {memory : Memory lang profile}
    {q read : MemoryRegisters language profile} {ty : language.operands.Ty} {value}
    {operand : MemoryRead _ lang.literal ty}
    (evaluated : memory.readValue q operand = some (value, read)) :
    read.addressIds = q.addressIds := by
  cases operand with
  | literal lit =>
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, same⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj same).2 ▸ rfl
  | copy place => rw [((Memory.copyRead_iff ..).mp evaluated).2.2.2]
  | move place =>
    simp only [Memory.readValue] at evaluated
    obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨_, _, after⟩ := Option.bind_eq_some_iff.mp rest
    split at after <;> cases (Prod.mk.inj (Option.some.inj after)).2 <;> rfl

private theorem read_preserves_unaddressed {memory : Memory lang profile}
    {q read : MemoryRegisters language profile} {ty : language.operands.Ty} {value}
    {operand : MemoryRead _ lang.literal ty}
    (plain : q.addressIds = [] ∧ ∀ c ∈ q.callers, c.caller.addressIds = [])
    (evaluated : memory.readValue q operand = some (value, read)) :
    read.addressIds = [] ∧ ∀ c ∈ read.callers, c.caller.addressIds = [] := by
  rw [read_preserves_addressIds evaluated, (Memory.readValue_frame evaluated).callers]
  exact plain

private theorem initializedLive_afterRead {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty} {value}
    {operand : MemoryRead _ lang.literal ty}
    (initializedLive : ∀ root ∈ q.initialized, root ∈ q.live)
    (evaluated : memory.readValue q operand = some (value, next)) :
    ∀ root ∈ next.initialized, root ∈ next.live := by
  cases operand with
  | literal lit =>
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj eq).2 ▸ initializedLive
  | copy place => exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2 ▸ initializedLive
  | move place =>
    simp only [Memory.readValue] at evaluated
    obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨_, _, after⟩ := Option.bind_eq_some_iff.mp rest
    split at after <;> cases (Prod.mk.inj (Option.some.inj after)).2
    · exact initializedLive
    · exact fun root member => initializedLive root (List.mem_of_mem_erase member)

private theorem read_preserves_ownership_unaddressed {memory : Memory lang profile}
    {q read : MemoryRegisters language profile} {ty : language.operands.Ty} {value}
    {operand : MemoryRead _ lang.literal ty}
    (plain : q.addressIds = [])
    (evaluated : memory.readValue q operand = some (value, read)) :
    read.ownership = q.ownership := by
  cases operand with
  | literal lit =>
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj eq).2 ▸ rfl
  | copy place => exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2 ▸ rfl
  | move place =>
    simp only [Memory.readValue] at evaluated
    obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨_, _, after⟩ := Option.bind_eq_some_iff.mp rest
    split at after <;> cases (Prod.mk.inj (Option.some.inj after)).2
    · rfl
    · obtain ⟨⟨_, _, _, _, _, _, _, _, _, _⟩, _, _, _, _, _, _⟩ := q
      cases plain
      rfl

/-- Agreement on the materialized part of a point, also used at the
intermediate states of a synthetic operand-load prefix. -/
private theorem read_preserves_bytes {memory : Memory lang profile}
    {q read : MemoryRegisters language profile} {ty value} {op : MemoryRead _ lang.literal ty}
    (evaluated : memory.readValue q op = some (value, read)) : read.bytes = q.bytes := by
  cases op with
  | literal lit =>
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, same⟩ := Option.map_eq_some_iff.mp evaluated
    cases (Prod.mk.inj same).2
    rfl
  | copy place => exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2 ▸ rfl
  | move place =>
    simp only [Memory.readValue] at evaluated
    obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨_, _, same⟩ := Option.bind_eq_some_iff.mp rest
    split at same <;> cases (Prod.mk.inj (Option.some.inj same)).2 <;> rfl

structure InstructionBacking (source target : Memory lang profile)
    (p q : MemoryRegisters language profile) : Prop where
  frame : p.frame = q.frame
  metadata : PlacementMetadata target source (fun fn root =>
    ∃ ty, source.rootType fn root = some ty ∧ source.classAt fn root = some .materialized)
  backing : ∀ root, (∃ ty, source.rootType p.frame root = some ty ∧
    source.classAt p.frame root = some .materialized) → MaterializedState p q root
  sourceDetached : ∀ root, source.classAt p.frame root = some .virtual → VirtualRootDetached p root
  targetDetached : ∀ root, target.classAt q.frame root = some .virtual → VirtualRootDetached q root
  sourceUnique : p.initialized.Nodup
  targetUnique : q.initialized.Nodup
  sourceUnaddressed : p.addressIds = [] ∧ ∀ c ∈ p.callers, c.caller.addressIds = []
  sharedRanges : p.materialized = q.materialized
  sharedBytes : p.bytes = q.bytes
  sourceLiveUnique : p.live.Nodup
  targetLiveUnique : q.live.Nodup
  sourceVirtualUnallocated : ∀ root, source.classAt p.frame root = some .virtual →
    AList.lookup p.materialized root = none
  targetUnaddressed : q.addressIds = [] ∧ ∀ c ∈ q.callers, c.caller.addressIds = []
  targetOwnershipBounded : Own.OwnIdsBounded q.ownership
  sourceInitializedLive : ∀ root ∈ p.initialized, root ∈ p.live
  sharedIdentity : p.ownership = q.ownership ∧ p.nextAddressId = q.nextAddressId
  sharedLiveOrder : p.live.filter (fun root => source.classAt p.frame root == some .materialized) =
    q.live.filter (fun root => target.classAt q.frame root == some .materialized)
  targetLiveDeclared : ∀ root ∈ q.live,
    (∃ ty, target.rootType q.frame root = some ty ∧ target.classAt q.frame root = some .virtual) ∨
    (∃ ty, source.rootType p.frame root = some ty ∧ source.classAt p.frame root = some .materialized)

theorem InstructionBacking.noAddressesAfterArgs {source target : Memory lang profile}
    {p q read : MemoryRegisters language profile} {types : List language.operands.Ty}
    {args : Args (MemoryRead _ lang.literal) types} {values}
    (point : InstructionBacking source target p q)
    (evaluated : source.readArgs args p = some (values, read)) :
    (Memory.operationStore read false).addressedValues = [] := by
  have plain := point.sourceUnaddressed
  clear point
  induction args generalizing p values with
  | nil =>
    cases evaluated
    exact Memory.operationStore_addressed_nil plain.1 plain.2
  | cons operand rest ih =>
    obtain ⟨⟨_, next⟩, first, remaining⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨_, finish⟩, tail, done⟩ := Option.bind_eq_some_iff.mp remaining
    cases (Prod.mk.inj (Option.some.inj done)).2
    exact ih tail (read_preserves_unaddressed plain first)

/-- Values bound to virtual roots at a lowering point. This component is
also used when the target has already executed its synthetic loads. -/
def VirtualEnvironment (source target : Memory lang profile) (base : Nat)
    (rho : Rho language.operands.Ty lang.literal) (p q : MemoryRegisters language profile) : Prop :=
  ∀ root ty operand, rho root = some ⟨ty, operand⟩ →
    source.loadValue p (ty := ty) ⟨⟨root, []⟩, .virtual⟩ = operandValue target base q operand

/-- The source and decoded target states at a lowering point share the
placement of declared materialized roots and the values named by the
renaming environment. The environment refers only to whole virtual roots. -/
structure InstructionPoint (source target : Memory lang profile) (base : Nat)
    (rho : Rho language.operands.Ty lang.literal) (p q : MemoryRegisters language profile) : Prop
    extends InstructionBacking source target p q where
  virtual : VirtualEnvironment source target base rho p q

/-- A virtual source read gets its value from the point environment. A
physical read gets its value from shared backing when its synthetic load runs. -/
theorem VirtualEnvironment.operand {source target : Memory lang profile}
    {base p q site ty read ops operand rho after v next}
    (values : VirtualEnvironment source target base rho p q)
    (rename : ReadRenames (language := language) site rho (ty := ty) read ops operand after)
    (skipped : ops = [])
    (evaluated : source.readValue p read = some (v, next)) :
    operandValue target base q operand = some v := by
  cases rename with
  | literal =>
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, decoded, same⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj same).1 ▸ decoded
  | virtualCopy binding =>
    exact (values _ _ _ binding).symm.trans ((Memory.copyRead_iff ..).mp evaluated).2.2.1
  | virtualMove binding =>
    exact (values _ _ _ binding).symm.trans (moveValue evaluated)
  | materializedCopy | materializedMove => cases skipped

theorem InstructionPoint.virtualOperand {source target : Memory lang profile}
    {base p q site ty read ops operand rho after v next}
    (point : InstructionPoint source target base rho p q)
    (rename : ReadRenames (language := language) site rho (ty := ty) read ops operand after)
    (skipped : ops = [])
    (evaluated : source.readValue p read = some (v, next)) :
    operandValue target base q operand = some v :=
  point.virtual.operand rename skipped evaluated

theorem InstructionPoint.virtualOperandState {source target : Memory lang profile}
    {base p q site ty read ops operand rho after v next}
    (point : InstructionPoint source target base rho p q)
    (rename : ReadRenames (language := language) site rho (ty := ty) read ops operand after)
    (skipped : ops = [])
    (evaluated : source.readValue p read = some (v, next)) :
    OperandState source target base p q read operand :=
  OperandState.of_readValue evaluated (point.virtualOperand rename skipped evaluated)

theorem InstructionBacking.afterVirtualRead {source target : Memory lang profile}
    {p q site ty read operand rho after v next}
    (point : InstructionBacking source target p q)
    (rename : ReadRenames (language := language) site rho (ty := ty) read [] operand after)
    (evaluated : source.readValue p read = some (v, next)) :
    InstructionBacking source target next q := by
  have frame := (Memory.readValue_frame evaluated).frame
  refine ⟨frame.trans point.frame, point.metadata, ?_, ?_, point.targetDetached,
    read_preserves_initialized_unique point.sourceUnique evaluated, point.targetUnique,
    read_preserves_unaddressed point.sourceUnaddressed evaluated,
    (Memory.readValue_frame evaluated).materialized.trans point.sharedRanges,
    (read_preserves_bytes evaluated).trans point.sharedBytes,
    (Concrete.Memory.readValue_live source p next read evaluated).symm ▸ point.sourceLiveUnique,
    point.targetLiveUnique, ?_, point.targetUnaddressed, point.targetOwnershipBounded,
    initializedLive_afterRead point.sourceInitializedLive evaluated,
    ⟨(read_preserves_ownership_unaddressed point.sourceUnaddressed.1 evaluated).trans point.sharedIdentity.1,
      (read_preserves_nextAddressId evaluated).trans point.sharedIdentity.2⟩,
    frame.symm ▸ (Concrete.Memory.readValue_live source p next read evaluated).symm ▸ point.sharedLiveOrder,
    frame.symm ▸ point.targetLiveDeclared⟩
  · intro root tracked
    rw [frame] at tracked
    exact virtualRead_preservesBacking rename evaluated point.sourceDetached tracked.choose_spec.2
      (point.backing root tracked)
  · intro root classified
    rw [frame] at classified
    have original := point.sourceDetached root classified
    cases rename with
    | literal =>
      rw [Memory.readLiteral_eq] at evaluated
      obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp evaluated
      exact (Prod.mk.inj eq).2 ▸ original
    | virtualCopy _ => exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2 ▸ original
    | virtualMove slot =>
      have moved := point.sourceDetached _ (loadValue_class (moveValue evaluated))
      simp only [Memory.readValue] at evaluated
      obtain ⟨owners, _, rest⟩ := Option.bind_eq_some_iff.mp evaluated
      obtain ⟨v, _, after⟩ := Option.bind_eq_some_iff.mp rest
      cases (Prod.mk.inj (Option.some.inj after)).2
      refine ⟨?_, original.address, original.fields⟩
      change AList.lookup (AList.erase p.zeroValues _) root = none
      rw [erase_of_lookup_none _ _ moved.zero]
      exact original.zero

  · intro root cls
    rw [(Memory.readValue_frame evaluated).materialized]
    exact point.sourceVirtualUnallocated root (frame ▸ cls)

/-- Reading a decoded target operand does not change materialized
backing. A whole-register move leaves other roots and shared ownership intact. -/
theorem InstructionBacking.afterTargetOperand {source target : Memory lang profile}
    {p q next : MemoryRegisters language profile} {base ty value}
    {operand : SSARead _ lang.literal ty}
    (point : InstructionBacking source target p q)
    (evaluated : target.readValue q (BIR.registerRead base operand) = some (value, next)) :
    InstructionBacking source target p next := by
  cases operand with
  | literal lit =>
    change target.readValue q (.literal lit) = some (value, next) at evaluated
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj eq).2 ▸ point
  | value reg =>
    unfold BIR.registerRead at evaluated
    split at evaluated
    · exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2 ▸ point
    · have frame := (Memory.readValue_frame evaluated).frame
      have classified := loadValue_class (moveValue evaluated)
      refine ⟨point.frame.trans frame.symm, point.metadata, ?_, point.sourceDetached, ?_,
        point.sourceUnique, read_preserves_initialized_unique point.targetUnique evaluated,
        point.sourceUnaddressed,
        point.sharedRanges.trans (Memory.readValue_frame evaluated).materialized.symm,
        point.sharedBytes.trans (read_preserves_bytes evaluated).symm, point.sourceLiveUnique,
        (Concrete.Memory.readValue_live target q next _ evaluated).symm ▸ point.targetLiveUnique, point.sourceVirtualUnallocated,
        read_preserves_unaddressed point.targetUnaddressed evaluated,
        (read_preserves_ownership_unaddressed point.targetUnaddressed.1 evaluated).symm ▸
          point.targetOwnershipBounded, point.sourceInitializedLive,
        ⟨point.sharedIdentity.1.trans (read_preserves_ownership_unaddressed point.targetUnaddressed.1 evaluated).symm,
          point.sharedIdentity.2.trans (read_preserves_nextAddressId evaluated).symm⟩,
        frame.symm ▸ (Concrete.Memory.readValue_live target q next _ evaluated).symm ▸ point.sharedLiveOrder,
        frame.symm ▸ (Concrete.Memory.readValue_live target q next _ evaluated).symm ▸ point.targetLiveDeclared⟩
      · intro root tracked
        have targetTracked : ∃ rootTy, source.rootType q.frame root = some rootTy ∧
            source.classAt q.frame root = some .materialized := point.frame ▸ tracked
        have physical := (point.metadata.classes _ _ targetTracked).trans targetTracked.choose_spec.2
        exact (materializedBacking_afterVirtualMove (point.backing _ tracked).symm
          (point.targetDetached _ classified) (fun same => by
            rw [same] at physical
            cases classified.symm.trans physical) evaluated).symm
      · intro root virtual
        exact read_preserves_detached (point.targetDetached root (frame ▸ virtual))
          (fun place same => by cases same; exact .inl rfl) evaluated

theorem InstructionBacking.afterTargetOperands {source target : Memory lang profile}
    {p q next : MemoryRegisters language profile} {base values}
    {operands : List (Sigma (SSARead _ lang.literal))}
    (point : InstructionBacking source target p q)
    (evaluated : target.readOperands (operands.map (BIR.operand base)) q = some (values, next)) :
    InstructionBacking source target p next := by
  induction operands generalizing q values with
  | nil =>
    cases evaluated
    exact point
  | cons operand tail ih =>
    obtain ⟨⟨value, after⟩, read, rest⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨values, finish⟩, evaluated, same⟩ := Option.bind_eq_some_iff.mp rest
    cases (Prod.mk.inj (Option.some.inj same)).2
    exact ih (point.afterTargetOperand read) evaluated

/-- Advancing only the logical source read changes virtual bindings
exactly as prescribed by the read renaming. -/
theorem VirtualEnvironment.afterRead {source target : Memory lang profile}
    {base p q site ty read ops operand rho after v next}
    (values : VirtualEnvironment source target base rho p q)
    (rename : ReadRenames (language := language) site rho (ty := ty) read ops operand after)
    (evaluated : source.readValue p read = some (v, next)) :
    VirtualEnvironment source target base after next q := by
  intro root readTy arg slot
  cases rename with
  | literal =>
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj eq).2 ▸ values _ _ _ slot
  | virtualCopy _ | materializedCopy =>
    exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2 ▸ values _ _ _ slot
  | virtualMove bound =>
    rename_i moved
    have distinct : root ≠ moved := by
      intro eq
      simp [updateRho, eq] at slot
    have original : rho root = some ⟨readTy, arg⟩ := by simpa [updateRho, distinct] using slot
    have preserved := virtualLoad_afterRead (ty := readTy) (root := root)
      (fun _ movedEq => by cases movedEq; exact distinct.symm) evaluated
    exact preserved.trans (values _ _ _ original)
  | materializedMove =>
    exact (virtualLoad_afterMaterializedRead (mode := .move)
      (loadValue_class (moveValue evaluated)) evaluated).trans (values _ _ _ slot)

theorem InstructionPoint.afterVirtualRead {source target : Memory lang profile}
    {base p q site ty read operand rho after v next}
    (point : InstructionPoint source target base rho p q)
    (rename : ReadRenames (language := language) site rho (ty := ty) read [] operand after)
    (evaluated : source.readValue p read = some (v, next)) :
    InstructionPoint source target base after next q :=
  ⟨point.toInstructionBacking.afterVirtualRead rename evaluated, point.virtual.afterRead rename evaluated⟩

theorem InstructionPoint.physicalLoad {rv : RegView lang profile} {source : Memory lang profile}
    {p q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : Place _ ty} {dst : SSAValue _ ty} {base rho site mode exhausting}
    (point : InstructionPoint source rv.metaView base rho p q)
    (declared : ∃ ty, source.rootType p.frame place.root = some ty)
    (classified : source.classAt p.frame place.root = some .materialized)
    (registerClass : rv.metaView.classAt q.frame (BIR.register base dst).logical.root = some .virtual)
    (step : rv.opStep q next (decodeRegOp base (.synthetic site (.load mode dst place))) exhausting) :
    exhausting = false ∧ ∃ value pt,
      source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, pt) ∧
      rv.metaView.loadValue next (BIR.register base dst) = some value := by
  obtain ⟨ty, typed⟩ := declared
  have tracked : ∃ ty, source.rootType q.frame place.root = some ty ∧
      source.classAt q.frame place.root = some .materialized :=
    ⟨ty, point.frame ▸ typed, point.frame ▸ classified⟩
  obtain ⟨normal, value, read, evaluated, loaded, _⟩ :=
    syntheticLoad_simulates point.metadata tracked (point.backing _ ⟨ty, typed, classified⟩).symm registerClass step
  exact ⟨normal, value, read, evaluated, loaded⟩

theorem InstructionBacking.advanceTarget {source target : Memory lang profile}
    {p q} (point : InstructionBacking source target p q) :
    InstructionBacking source target p q.advance := by
  refine ⟨point.frame, point.metadata, ?_, point.sourceDetached, ?_,
    point.sourceUnique, point.targetUnique, point.sourceUnaddressed,
    point.sharedRanges, point.sharedBytes, point.sourceLiveUnique, point.targetLiveUnique, point.sourceVirtualUnallocated, point.targetUnaddressed, point.targetOwnershipBounded, point.sourceInitializedLive, point.sharedIdentity, point.sharedLiveOrder, point.targetLiveDeclared⟩
  · intro root tracked
    rcases point.backing root tracked with ⟨frame, live, initialized, moved, ranges,
      values, bytes, addresses, nextId, ownership⟩
    exact ⟨frame, live, initialized, moved, ranges, values, bytes, addresses, nextId, ownership⟩
  · intro root cls
    obtain ⟨zero, address, fields⟩ := point.targetDetached root cls
    exact ⟨zero, address, fields⟩

private theorem InstructionBacking.afterSharedRead {source target : Memory lang profile}
    {p q ps qs : MemoryRegisters language profile} {ty : language.operands.Ty} {place : Place _ ty}
    {value} {mode : ReadMode}
    (point : InstructionBacking source target p q)
    (tracked : ∃ rootTy, source.rootType p.frame place.root = some rootTy ∧
      source.classAt p.frame place.root = some .materialized)
    (read : source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, ps))
    (targetRead : target.readValue q (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, qs)) :
    InstructionBacking source target ps qs := by
  have physical := point.backing _ tracked
  have sourceFrame := Memory.readValue_frame read
  have targetFrame := Memory.readValue_frame targetRead
  have classified := tracked.choose_spec.2
  have targetClassified : target.classAt q.frame place.root = some .materialized := by
    rw [← point.frame, point.metadata.classes _ _ tracked]
    exact classified
  have preserved (root) (old : MaterializedState p q root) :=
    physical.afterSharedRead old point.metadata.symm tracked point.sourceUnique point.targetUnique read targetRead
  have ⟨shared, sourceUnique, targetUnique⟩ := preserved _ physical
  have detached {memory : Memory lang profile} {state next : MemoryRegisters language profile}
      (tick : memory.readValue state (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, next))
      (materialized : memory.classAt state.frame place.root = some .materialized)
      {root} (virtual : memory.classAt state.frame root = some .virtual)
      (old : VirtualRootDetached state root) : VirtualRootDetached next root := by
    apply read_preserves_detached old _ tick
    intro moved eq
    cases mode with
    | copy => cases eq
    | move =>
      cases eq
      right
      intro same
      rw [same] at materialized
      cases virtual.symm.trans materialized
  refine ⟨shared.frame, point.metadata, ?_, ?_, ?_, sourceUnique, targetUnique,
    read_preserves_unaddressed point.sourceUnaddressed read, shared.materialized, shared.bytes,
    (Concrete.Memory.readValue_live source p ps _ read).symm ▸ point.sourceLiveUnique,
    (Concrete.Memory.readValue_live target q qs _ targetRead).symm ▸ point.targetLiveUnique, ?_,
    read_preserves_unaddressed point.targetUnaddressed targetRead,
    (read_preserves_ownership_unaddressed point.targetUnaddressed.1 targetRead).symm ▸
      point.targetOwnershipBounded,
    initializedLive_afterRead point.sourceInitializedLive read,
    ⟨shared.ownership, shared.nextAddressId⟩,
    sourceFrame.frame.symm ▸ targetFrame.frame.symm ▸
      (Concrete.Memory.readValue_live source p ps _ read).symm ▸
      (Concrete.Memory.readValue_live target q qs _ targetRead).symm ▸ point.sharedLiveOrder,
    sourceFrame.frame.symm ▸ targetFrame.frame.symm ▸
      (Concrete.Memory.readValue_live target q qs _ targetRead).symm ▸ point.targetLiveDeclared⟩
  · intro root declared
    rw [sourceFrame.frame] at declared
    exact (preserved root (point.backing root declared)).1
  · intro root cls
    rw [sourceFrame.frame] at cls
    exact detached read classified cls (point.sourceDetached root cls)
  · intro root cls
    rw [targetFrame.frame] at cls
    exact detached targetRead targetClassified cls (point.targetDetached root cls)
  · intro root cls
    rw [sourceFrame.materialized]
    exact point.sourceVirtualUnallocated root (sourceFrame.frame ▸ cls)

private theorem write_declared {memory : Memory lang profile} {p next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {value ceiling}
    (write : memory.Writes p dst value next ceiling) :
    ∃ rootTy, memory.rootType p.frame dst.logical.root = some rootTy := by
  letI := language.typeDecidableEq
  have typed := (of_decide_eq_true write.1.1).2
  cases defined : memory.rootType p.frame dst.logical.root with
  | none => rw [defined] at typed; cases typed
  | some rootTy => exact ⟨rootTy, rfl⟩

private theorem write_class {memory : Memory lang profile} {p next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {value ceiling}
    (write : memory.Writes p dst value next ceiling) :
    memory.classAt p.frame dst.logical.root = some dst.storage := by
  letI := language.typeDecidableEq
  exact (of_decide_eq_true write.1.1).1

theorem write_tracked {memory : Memory lang profile} {p next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {value ceiling}
    (write : memory.Writes p dst value next ceiling) :
    ∃ rootTy, memory.rootType p.frame dst.logical.root = some rootTy ∧
      memory.classAt p.frame dst.logical.root = some dst.storage := by
  obtain ⟨rootTy, declared⟩ := write_declared write
  exact ⟨rootTy, declared, write_class write⟩

/-- A decoded virtual definition only changes the target's private frame. -/
theorem InstructionBacking.afterTargetDefinition {source target : Memory lang profile}
    {p q saved : MemoryRegisters language profile} {base ty value} {reg : SSAValue _ ty}
    (point : InstructionBacking source target p q)
    (virtual : target.classAt q.frame (BIR.register (language := language) base reg).logical.root = some .virtual)
    (writes : target.WriteParams [⟨ty, BIR.register base reg⟩] [value] q saved false) :
    InstructionBacking source target p saved := by
  let root := (BIR.register (language := language) base reg).logical.root
  cases writes with
  | cons began wrote tail =>
    cases tail
    rename_i opened
    have openedPoint : opened.frame = q.frame ∧ opened.initialized = q.initialized ∧
        opened.live.Nodup ∧ opened.addressIds = q.addressIds ∧ opened.callers = q.callers ∧
        opened.ownership = q.ownership ∧ opened.nextAddressId = q.nextAddressId ∧
        opened.bytes = q.bytes ∧ opened.materialized = q.materialized := by
      split at began
      · cases began
        exact ⟨rfl, rfl, point.targetLiveUnique, rfl, rfl, rfl, rfl, rfl, rfl⟩
      · rcases began.2 with ⟨_, rfl⟩ | ⟨physical, _⟩
        · exact ⟨rfl, rfl, List.nodup_cons.mpr ⟨began.1, point.targetLiveUnique⟩, rfl, rfl, rfl, rfl, rfl, rfl⟩
        · cases virtual.symm.trans physical
    have openedDetached (other) (detached : VirtualRootDetached q other) : VirtualRootDetached opened other := by
      split at began
      · rwa [began]
      · rcases began.2 with ⟨_, rfl⟩ | ⟨physical, _⟩
        · exact ⟨detached.zero, detached.address, detached.fields⟩
        · cases virtual.symm.trans physical
    have wroteFrame := (writesPoint wrote).2.2.1.trans openedPoint.1
    have savedDetached (other) (classified : target.classAt saved.frame other = some .virtual) :
        VirtualRootDetached saved other :=
      virtualWrite_preserves_detached (openedDetached _ (point.targetDetached _ (wroteFrame ▸ classified))) wrote
    have savedBacking (tracked) (trackedClass : ∃ rootTy, source.rootType p.frame tracked = some rootTy ∧
        source.classAt p.frame tracked = some .materialized) : MaterializedState p saved tracked := by
      have physical := (point.metadata.classes _ _ (point.frame ▸ trackedClass)).trans trackedClass.choose_spec.2
      have apart : tracked ≠ root := by
        intro same
        rw [same] at physical
        cases virtual.symm.trans (point.frame ▸ physical)
      have openedBacking := ((point.backing _ trackedClass).symm.afterVirtualBegin apart virtual began).1
      exact (openedBacking.afterVirtualWrite apart (openedDetached _ (point.targetDetached _ virtual)) wrote).symm
    have declared : ∀ other ∈ opened.live,
        (∃ ty, target.rootType opened.frame other = some ty ∧ target.classAt opened.frame other = some .virtual) ∨
        (∃ ty, source.rootType p.frame other = some ty ∧ source.classAt p.frame other = some .materialized) := by
      split at began
      · cases began
        exact point.targetLiveDeclared
      · rcases began.2 with ⟨_, rfl⟩ | ⟨physical, _⟩
        · intro other member
          rcases List.mem_cons.mp member with same | old
          · subst other
            obtain ⟨rootTy, typed, _⟩ := write_tracked wrote
            exact .inl ⟨rootTy, typed, virtual⟩
          · exact point.targetLiveDeclared other old
        · cases virtual.symm.trans physical
    have openedOrder : p.live.filter (fun other => source.classAt p.frame other == some .materialized) =
        opened.live.filter (fun other => target.classAt opened.frame other == some .materialized) := by
      split at began
      · cases began
        exact point.sharedLiveOrder
      · rcases began.2 with ⟨_, rfl⟩ | ⟨physical, _⟩
        · simpa [List.filter_cons, virtual] using point.sharedLiveOrder
        · cases virtual.symm.trans physical
    have savedOrder := (writesPoint wrote).2.2.1.symm ▸
      (memoryWrite_live_initialized wrote).1.symm ▸ openedOrder
    have savedDeclared := (writesPoint wrote).2.2.1.symm ▸
      (memoryWrite_live_initialized wrote).1.symm ▸ declared
    have init := write_preserves_initialized_unique (openedPoint.2.1.symm ▸ point.targetUnique) wrote
    have live := (memoryWrite_live_initialized wrote).1.symm ▸ openedPoint.2.2.1
    have plain : opened.addressIds = [] := openedPoint.2.2.2.1.trans point.targetUnaddressed.1
    obtain ⟨_, _, _, _, callers, ownersEq, address, bytes, space⟩ := openedPoint
    have written := wrote.2.2.1
    simp only [Memory.writeValue] at written
    split at written
    · cases written
    · obtain ⟨owners, _, equation⟩ := Option.bind_eq_some_iff.mp written
      change some (storeVirtualRoot opened root ty value owners) = some saved at equation
      cases Option.some.inj equation
      have ownership : (storeVirtualRoot opened root ty value owners).ownership = q.ownership := by
        change (Memory.markWritten opened (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) owners).ownership = _
        exact (Memory.markWritten_ownership_of_unaddressed plain).trans ownersEq
      exact ⟨point.frame.trans wroteFrame.symm, point.metadata, savedBacking, point.sourceDetached, savedDetached,
        point.sourceUnique, init, point.sourceUnaddressed, point.sharedRanges.trans space.symm,
        point.sharedBytes.trans bytes.symm, point.sourceLiveUnique, live, point.sourceVirtualUnallocated,
        ⟨plain, fun c member => point.targetUnaddressed.2 c (callers ▸ member)⟩,
        ownership.symm ▸ point.targetOwnershipBounded, point.sourceInitializedLive,
        ⟨point.sharedIdentity.1.trans ownership.symm, point.sharedIdentity.2.trans address.symm⟩, savedOrder, savedDeclared⟩

/-- Replay one physical read and its temporary definition while maintaining
backing for every declared materialized source root. -/
theorem InstructionBacking.afterSyntheticLoad {rv : RegView lang profile} {source : Memory lang profile}
    {p q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : Place _ ty} {dst : SSAValue _ ty} {base site mode exhausting}
    (point : InstructionBacking source rv.metaView p q)
    (tracked : ∃ rootTy, source.rootType p.frame place.root = some rootTy ∧
      source.classAt p.frame place.root = some .materialized)
    (registerClass : rv.metaView.classAt q.frame (BIR.register base dst).logical.root = some .virtual)
    (step : rv.opStep q next (decodeRegOp base (.synthetic site (.load mode dst place))) exhausting) :
    exhausting = false ∧ ∃ value sourceRead,
      source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, sourceRead) ∧
      InstructionBacking source rv.metaView sourceRead next := by
  have trackedTarget : ∃ rootTy, source.rootType q.frame place.root = some rootTy ∧
      source.classAt q.frame place.root = some .materialized := point.frame ▸ tracked
  have physical := point.backing place.root tracked
  have normal := (syntheticLoad_simulates point.metadata trackedTarget physical.symm registerClass step).1
  subst exhausting
  obtain ⟨value, read, stored, evaluated, writes, rfl⟩ := step
  obtain ⟨sourceRead, sourceValue⟩ := physical.symm.read point.metadata trackedTarget evaluated
  have readBacking := point.afterSharedRead tracked sourceValue evaluated
  have classAfter := (Memory.readValue_frame evaluated).frame.symm ▸ registerClass
  exact ⟨rfl, value, sourceRead, sourceValue, (readBacking.afterTargetDefinition classAfter writes).advanceTarget⟩

/-- The target load and the corresponding physical source read preserve
bindings whose registers are distinct from the load's destination. -/
theorem InstructionPoint.afterSyntheticLoad {rv : RegView lang profile} {source : Memory lang profile}
    {p q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : Place _ ty} {dst : SSAValue _ ty} {base site mode exhausting value read}
    {rho : Rho language.operands.Ty lang.literal}
    (point : InstructionPoint source rv.metaView base rho p q)
    (tracked : ∃ rootTy, source.rootType p.frame place.root = some rootTy ∧
      source.classAt p.frame place.root = some .materialized)
    (registerClass : rv.metaView.classAt q.frame (BIR.register base dst).logical.root = some .virtual)
    (step : rv.opStep q next (decodeRegOp base (.synthetic site (.load mode dst place))) exhausting)
    (evaluated : source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, read))
    (distinct : ∀ root regTy (reg : SSAValue _ regTy), rho root = some ⟨regTy, .value reg⟩ → reg.id ≠ dst.id) :
    InstructionPoint source rv.metaView base rho read next := by
  obtain ⟨rfl, _, _, other, backing⟩ :=
    point.toInstructionBacking.afterSyntheticLoad tracked registerClass step
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (other.symm.trans evaluated))
  have targetTracked : ∃ rootTy, source.rootType q.frame place.root = some rootTy ∧
      source.classAt q.frame place.root = some .materialized := point.frame ▸ tracked
  have physical : rv.metaView.classAt q.frame place.root = some .materialized :=
    (point.metadata.classes _ _ targetTracked).trans targetTracked.choose_spec.2
  refine ⟨backing, ?_⟩
  intro root argTy arg slot
  rw [virtualLoad_afterMaterializedRead tracked.choose_spec.2 evaluated]
  rw [point.virtual _ _ _ slot]
  cases arg with
  | literal => rfl
  | value reg =>
    exact (syntheticLoad_preserves_register physical registerClass (distinct _ _ reg slot) step).symm

theorem read_tracked {memory : Memory lang profile} {p next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace _ ty} {mode : ReadMode} {value}
    (read : memory.readValue p (mode.toMemoryRead place) = some (value, next)) :
    ∃ rootTy, memory.rootType p.frame place.logical.root = some rootTy ∧
      memory.classAt p.frame place.logical.root = some place.storage := by
  cases mode with
  | copy => exact loadValue_tracked ((Memory.copyRead_iff ..).mp read).2.2.1
  | move => exact loadValue_tracked (moveValue read)

/-- Replay a physical operand read, carrying the ownership update and the
shared backing at the two post-read states. -/
theorem InstructionPoint.afterMaterializedRead {source target : Memory lang profile}
    {base rho p q ps} {ty : language.operands.Ty} {place : Place _ ty} {value} {mode : ReadMode}
    (point : InstructionPoint source target base rho p q)
    (read : source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, ps)) :
    ∃ qs, target.readValue q (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, qs) ∧
      InstructionPoint source target base rho ps qs := by
  have tracked := read_tracked read
  have physical := point.backing _ tracked
  obtain ⟨qs, targetRead⟩ := physical.read point.metadata.symm tracked read
  have sourceClass := tracked.choose_spec.2
  have targetClass : target.classAt q.frame place.root = some .materialized := by
    rw [← point.frame, point.metadata.classes _ _ tracked]
    exact sourceClass
  refine ⟨qs, targetRead, ⟨point.toInstructionBacking.afterSharedRead tracked read targetRead, ?_⟩⟩
  intro root ty operand slot
  rw [virtualLoad_afterMaterializedRead sourceClass read, point.virtual root ty operand slot]
  cases operand with
  | literal => rfl
  | value reg => exact (virtualLoad_afterMaterializedRead targetClass targetRead).symm

/-- Physical source binds and assignments both read before writing an existing destination. -/
def transferInstruction {ty : language.operands.Ty} (bind : Bool) (dst : MemoryPlace _ ty)
    (read : MemoryRead _ lang.literal ty) : MemoryInst lang :=
  if bind then .bind dst read else .assign dst read

/-- Physical binds and assignments write an existing destination. Their
source outcomes have no reservation and therefore no exhausting case. -/
theorem transfer_steppable_of_safe {source : Memory lang profile}
    {p : MemoryRegisters language profile} {block : MemoryBlock lang} {origin}
    {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {read : MemoryRead _ lang.literal ty} {bind}
    (safe : ProgramSafe (Memory.Execution (language := language)) source)
    (reached : (Memory.Execution (language := language)).finite source p)
    (running : p.resourceExhausted = false)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, transferInstruction bind dst read⟩) :
    ∃ next, source.InstructionStep p next false (transferInstruction bind dst read) false := by
  have noTrap : source.instructionTrap p (transferInstruction bind dst read) = none := by
    cases bind <;> rfl
  obtain ⟨next, mode, executed⟩ := instructionOutcome_of_safe safe reached running found fetched noTrap
  cases mode with
  | false => exact ⟨next, executed⟩
  | true =>
    exfalso
    cases bind
    · exact executed
    · obtain ⟨_, _, _, _, impossible, _⟩ := executed
      exact impossible

theorem transfer_read_write {source : Memory lang profile}
    {p next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {dst : MemoryPlace _ ty} {read : MemoryRead _ lang.literal ty} {bind : Bool}
    (step : source.InstructionStep p next false (transferInstruction bind dst read) false) :
    ∃ value afterRead stored, source.readValue p read = some (value, afterRead) ∧
      source.Writes afterRead dst value stored ∧ next = stored.advance := by
  cases bind <;> exact step

/-- The physical destination is tracked by its declaration and classification. -/
theorem InstructionBacking.materializedDestination {source target : Memory lang profile}
    {p q : MemoryRegisters language profile} {ty : language.operands.Ty} {place : Place _ ty}
    (point : InstructionBacking source target p q)
    (tracked : ∃ rootTy, source.rootType p.frame place.root = some rootTy ∧
      source.classAt p.frame place.root = some .materialized) :
    ExistingDestinationState source target p q ⟨place, .materialized⟩ (.place place) := by
  refine ⟨point.metadata.restrict ?_, (point.backing _ tracked).symm⟩
  rintro _ _ ⟨rfl, rfl⟩
  exact point.frame ▸ tracked

theorem InstructionPoint.materializedCapacity {slice : Slice}
    {source target : Memory (sliceLoweringLanguage slice) profile}
    {base rho p q ty} {place : Place EarlyTy ty} {block op}
    (point : InstructionPoint source target base rho p q)
    (checked : SSALifetimes.check source = true)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (fetchedBlock : source.blockAt p = some block)
    (fetchedOp : block.body[p.instruction]? = some op)
    (needed : place.root ∈ SSALifetimes.needsLive op.instruction)
    (tracked : ∃ rootTy, source.rootType p.frame place.root = some rootTy ∧
      source.classAt p.frame place.root = some .materialized) :
    OverflowDestinationCapacity target q ⟨place, .materialized⟩ :=
  OverflowDestinationCapacity.ofMaterialized checked reached fetchedBlock fetchedOp needed (point.backing _ tracked)

theorem InstructionPoint.begins {source target : Memory lang profile}
    {base p q pNext root ceiling}
    {rho : Rho language.operands.Ty lang.literal}
    (point : InstructionPoint source target base rho p q)
    (declared : ∃ ty, source.rootType p.frame root = some ty)
    (classified : source.classAt p.frame root = some .materialized)
    (step : source.Begins p root pNext ceiling) :
    ∃ qNext, target.Begins q root qNext ceiling ∧ MaterializedState pNext qNext root := by
  obtain ⟨ty, typed⟩ := declared
  exact (point.backing _ ⟨ty, typed, classified⟩).begins point.metadata.symm ⟨ty, typed, classified⟩ step

/-- Starting a materialized lifetime changes shared backing and leaves
every virtual operand untouched. Replay the same reservation on the target. -/
theorem InstructionPoint.afterMaterializedBegin {source target : Memory lang profile}
    {base p q pNext root ceiling}
    {rho : Rho language.operands.Ty lang.literal}
    (point : InstructionPoint source target base rho p q)
    (tracked : ∃ ty, source.rootType p.frame root = some ty ∧
      source.classAt p.frame root = some .materialized)
    (step : source.Begins p root pNext ceiling) :
    ∃ qNext, target.Begins q root qNext ceiling ∧
      InstructionPoint source target base rho pNext qNext := by
  have sourceClass := tracked.choose_spec.2
  have targetClass : target.classAt q.frame root = some .materialized := by
    rw [← point.frame, point.metadata.classes _ _ tracked]
    exact sourceClass
  have fresh : root ∉ q.live := by
    intro member
    exact step.1 (List.contains_iff_mem.mp ((point.backing root tracked).live.trans
      (List.contains_iff_mem.mpr member)))
  have preserve (leftBytes rightBytes : Mem.Memory) (left right : AList PlaceId Hybrid.Range)
      (ranges : left = right) (heaps : leftBytes = rightBytes)
      (unallocated : ∀ other, source.classAt p.frame other = some .virtual →
        AList.lookup left other = none) :
      InstructionPoint source target base rho
        {p with live := root :: p.live, bytes := leftBytes, materialized := left}
        {q with live := root :: q.live, bytes := rightBytes, materialized := right} := by
    refine ⟨⟨point.frame, point.metadata, ?_, ?_, ?_, point.sourceUnique, point.targetUnique,
      point.sourceUnaddressed, ranges, heaps,
      List.nodup_cons.mpr ⟨step.1, point.sourceLiveUnique⟩,
      List.nodup_cons.mpr ⟨fresh, point.targetLiveUnique⟩, unallocated, point.targetUnaddressed, point.targetOwnershipBounded,
      (fun other member => List.mem_cons_of_mem _ (point.sourceInitializedLive other member)), point.sharedIdentity,
      by simp [tracked.choose_spec.2, targetClass, point.sharedLiveOrder],
      fun other member => (List.mem_cons.mp member).elim
        (fun eq => .inr (eq.symm ▸ tracked)) (point.targetLiveDeclared other)⟩, ?_⟩
    · intro other declared
      have old := point.backing other declared
      exact ⟨old.frame, by simp only [List.contains_cons, old.live], old.initialized, old.moved, ranges,
        old.zeroValues, heaps, old.addressIds, old.nextAddressId, old.ownership⟩
    · intro other cls
      obtain ⟨zero, address, fields⟩ := point.sourceDetached other cls
      exact ⟨zero, address, fields⟩
    · intro other cls
      obtain ⟨zero, address, fields⟩ := point.targetDetached other cls
      exact ⟨zero, address, fields⟩
    · intro other ty operand slot
      have virtualLoad (memory : Memory lang profile) (state : MemoryRegisters language profile)
          (bytes : Mem.Memory) (table : AList PlaceId Hybrid.Range) (place : PlaceId)
          (cls : memory.classAt state.frame root = some .materialized) :
          memory.loadValue (ty := ty)
            {state with live := root :: state.live, bytes := bytes, materialized := table}
            ⟨⟨place, []⟩, .virtual⟩ = memory.loadValue (ty := ty) state ⟨⟨place, []⟩, .virtual⟩ := by
        by_cases same : place = root
        · subst place
          simp [Memory.loadValue, Memory.loadBacking, Memory.validPlace, cls]
        · simp [Memory.loadValue, Memory.initializedAt, Memory.loadBacking, Memory.validPlace, same, ite_not] <;> rfl
      rw [virtualLoad source p leftBytes left other sourceClass, point.virtual _ _ _ slot]
      cases operand with
      | literal => rfl
      | value reg =>
        exact (virtualLoad target q rightBytes right (BIR.register (language := language) base reg).logical.root
          targetClass).symm
  have targetLayout {layout} (found : source.layoutAt p.frame root = some layout) :
      target.layoutAt q.frame root = some layout := by
    rw [← point.frame, point.metadata.layoutAt]
    exact found
  rcases step.2 with ⟨virtual, _⟩ | ⟨_, layout, found, empty | allocated⟩
  · cases sourceClass.symm.trans virtual
  · obtain ⟨size, rfl⟩ := empty
    exact ⟨_, ⟨fresh, .inr ⟨targetClass, layout, targetLayout found, .inl ⟨size, rfl⟩⟩⟩,
      preserve p.bytes q.bytes p.materialized q.materialized point.sharedRanges point.sharedBytes point.sourceVirtualUnallocated⟩
  · obtain ⟨size, space, start, block, bytes, alloc, rfl⟩ := allocated
    exact ⟨_, ⟨fresh, .inr ⟨targetClass, layout, targetLayout found,
      .inr ⟨size, space, start, block, bytes, point.sharedBytes ▸ alloc, rfl⟩⟩⟩,
      preserve bytes bytes _ _ (congrArg (_ :: ·) point.sharedRanges) rfl (by
        intro other cls
        have distinct : root ≠ other := by
          intro eq
          subst other
          cases sourceClass.symm.trans cls
        simpa only [AList.lookup_cons, ite_eq_right distinct] using
          point.sourceVirtualUnallocated other cls)⟩

/-- Replay an infeasible materialized reservation with the same widened
ceiling and rule out an ordinary target reservation by reflecting it. -/
theorem InstructionPoint.materializedBeginExhausted {source target : Memory lang profile}
    {base p q root}
    {rho : Rho language.operands.Ty lang.literal}
    (point : InstructionPoint source target base rho p q)
    (declared : ∃ ty, source.rootType p.frame root = some ty)
    (step : source.BeginExhausted p root) :
    target.BeginExhausted q root := by
  have tracked : ∃ ty, source.rootType p.frame root = some ty ∧
      source.classAt p.frame root = some .materialized := ⟨declared.choose, declared.choose_spec, step.materialized⟩
  have backing := point.backing root tracked
  have targetTracked : ∃ ty, source.rootType q.frame root = some ty ∧
      source.classAt q.frame root = some .materialized := point.frame ▸ tracked
  have targetClass : target.classAt q.frame root = some .materialized :=
    (point.metadata.classes _ _ targetTracked).trans targetTracked.choose_spec.2
  have targetFresh : root ∉ q.live := fun member =>
    step.fresh (List.contains_iff_mem.mp (backing.live.trans (List.contains_iff_mem.mpr member)))
  have layout : target.layoutAt q.frame root = source.layoutAt p.frame root := by
    rw [← point.frame, point.metadata.layoutAt]
  have ceiling : source.transferCeiling p [root] = target.transferCeiling q [root] := by
    unfold Memory.transferCeiling Memory.freshLayouts
    simp [Memory.freshLayoutsFrom, step.fresh, targetFresh, step.materialized, targetClass, layout]
  refine ⟨?_, ?_⟩
  · obtain ⟨opened, widened⟩ := step.valid
    obtain ⟨matched, reservation, _⟩ := backing.begins point.metadata.symm tracked widened
    exact ⟨matched, ceiling ▸ reservation⟩
  · rintro ⟨opened, reservation⟩
    obtain ⟨matched, reflected, _⟩ := backing.symm.begins point.metadata targetTracked reservation
    exact step.unavailable ⟨matched, reflected⟩

theorem InstructionPoint.ends {source target : Memory lang profile}
    {base p q pNext root}
    {rho : Rho language.operands.Ty lang.literal}
    (point : InstructionPoint source target base rho p q)
    (classified : source.classAt p.frame root = some .materialized)
    (step : source.Ends p root pNext) :
    ∃ qNext, target.Ends q root qNext := by
  obtain ⟨_, view, _⟩ := (source.canEnd_iff p root).mp step.1.2
  obtain ⟨ty, typed, _⟩ := Option.map_eq_some_iff.mp view
  exact (point.backing _ ⟨ty, typed, classified⟩).ends point.metadata.symm ⟨ty, typed, classified⟩ classified step

theorem InstructionPoint.aggregateState {source target : Memory lang profile}
    {base p q related ty src agg v sourceRead}
    {rho after : Rho language.operands.Ty lang.literal}
    (point : InstructionPoint source target base rho p q) (site : CFGSite)
    (rename : AggregateRenames rho (ty := ty) src agg after)
    (evaluated : source.readValue p (aggregateRead src) = some (v, sourceRead))
    (keep : ∀ value ps qs, source.readValue p (aggregateRead src) = some (value, ps) →
       target.readValue q (aggregateRead (aggregatePlace base agg)) = some (value, qs) → related ps qs) :
    AggregateState source target base p q related src agg := by
  have tracked : ∃ rootTy, source.rootType p.frame src.logical.root = some rootTy ∧
      source.classAt p.frame src.logical.root = some src.storage := by
    by_cases copy : language.operands.isCopy ty = true
    · apply read_tracked (mode := .copy)
      simpa [aggregateRead, copy, ReadMode.toMemoryRead] using evaluated
    · apply read_tracked (mode := .move)
      simpa [aggregateRead, copy, ReadMode.toMemoryRead] using evaluated
  cases rename with
  | materialized =>
    obtain ⟨rootTy, typed, classified⟩ := tracked
    refine ⟨point.metadata.restrict ?_, (point.backing _ ⟨rootTy, typed, classified⟩).symm, keep⟩
    rintro _ _ ⟨rfl, rfl⟩
    exact ⟨rootTy, point.frame ▸ typed, point.frame ▸ classified⟩
  | virtual slot =>
    refine ⟨?_, keep⟩
    by_cases copy : language.operands.isCopy ty = true
    · simp only [aggregateRead, copy, ite_true] at evaluated ⊢
      exact point.virtualOperandState (site := site) (.virtualCopy slot) rfl evaluated
    · simp only [aggregateRead, copy, Bool.false_eq_true, ite_false] at evaluated ⊢
      exact point.virtualOperandState (site := site) (.virtualMove slot) rfl evaluated

/-- An empty destructure, whether its aggregate is materialized or
virtual, transfers no destinations. The read preserves the shared
allocation and therefore supplies the checkpoint at the empty batch. -/
theorem InstructionPoint.destructureEmpty {source target : Memory lang profile}
    {base p q q' ty origin fn block idx exhausting}
    {src : MemoryPlace language.operands.Ty ty} {aggregate : SSAAggregate _ ty}
    {rho after : Rho language.operands.Ty lang.literal}
    (point : InstructionPoint source target base rho p q)
    (progress : ∃ next, source.InstructionStep p next false (.destructure src []) false)
    (rename : InstRenames source fn block idx rho ⟨origin, .destructure src []⟩
      [.located origin (.destructure aggregate [])] [] after)
    (step : target.InstructionStepWith q q' false true
      (decodeInst base (.destructure aggregate [])) exhausting) :
    ∃ p', source.InstructionStep p p' false (.destructure src []) exhausting ∧
      (p'.frame = q'.frame ∧ p'.materialized = q'.materialized ∧ p'.bytes = q'.bytes) := by
  obtain ⟨_, _, _, _, _, evaluated, _, _, _, _⟩ := progress
  let related := fun (ps qs : MemoryRegisters language profile) =>
    ps.frame = qs.frame ∧ ps.materialized = qs.materialized ∧ ps.bytes = qs.bytes
  have parameters : ParameterState source target base related [] [] :=
    ParameterState.empty (fun _ _ _ => rfl) fun _ _ _ shared checkpoint =>
      (point.metadata.sharedCheckpoint shared.1.symm shared.2.1.symm shared.2.2.symm).mp checkpoint
  cases rename with
  | destructure read fields =>
    have keep : ∀ v ps qs, source.readValue p (aggregateRead src) = some (v, ps) →
        target.readValue q (aggregateRead (aggregatePlace base aggregate)) = some (v, qs) → related ps qs := by
      intro v ps qs left right
      have sourceFrame := Memory.readValue_frame left
      have targetFrame := Memory.readValue_frame right
      exact ⟨sourceFrame.frame.trans (point.frame.trans targetFrame.frame.symm),
        sourceFrame.materialized.trans (point.sharedRanges.trans targetFrame.materialized.symm),
        (read_preserves_bytes left).trans (point.sharedBytes.trans (read_preserves_bytes right).symm)⟩
    have state := point.aggregateState (.instOperand fn block idx 0) read evaluated keep
    exact destructure_step (fn := fn) (block := block) (idx := idx) (origin := origin) (.destructure read fields) point.metadata.declarations.symm state parameters
      (fun _ _ shared => shared) step

/-- A virtual bind or assignment changes the name in the source
environment and uses the already prepared target operand as its value. -/
theorem VirtualEnvironment.afterTransfer {source target : Memory lang profile}
    {base p q saved ty root value ceiling}
    {rho : Rho language.operands.Ty lang.literal} {operand : SSARead _ lang.literal ty}
    (environment : VirtualEnvironment source target base rho p q)
    (agreement : operandValue target base q operand = some value)
    (written : source.Writes p (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) value saved ceiling) :
    VirtualEnvironment source target base (updateRho rho root (some ⟨ty, operand⟩)) saved q := by
  intro other argTy arg bound
  by_cases equal : other = root
  · subst other
    simp only [updateRho, ite_true, Option.some.injEq] at bound
    cases bound
    exact written.2.2.2.1.trans agreement.symm
  · have original : rho other = some ⟨argTy, arg⟩ := by
      simpa [updateRho, equal] using bound
    exact (virtualLoad_afterDefinition equal (write_class written)
      (q := p) (opened := p) (by rw [write_live written]; rfl) written).trans
      (environment _ _ _ original)

theorem InstructionBacking.afterVirtualWrite {source target : Memory lang profile}
    {p q saved ty root value ceiling}
    (point : InstructionBacking source target p q)
    (write : source.Writes p (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) value saved ceiling) :
    InstructionBacking source target saved q := by
  have cls := write_class write
  have evaluated := write.2.2.1
  simp only [Memory.writeValue] at evaluated
  split at evaluated
  · cases evaluated
  · obtain ⟨owners, _, equation⟩ := Option.bind_eq_some_iff.mp evaluated
    change some (storeVirtualRoot p root ty value owners) = some saved at equation
    cases Option.some.inj equation
    refine ⟨point.frame, point.metadata, ?_, ?_, point.targetDetached,
      write_preserves_initialized_unique point.sourceUnique write, point.targetUnique,
      point.sourceUnaddressed, point.sharedRanges, point.sharedBytes, point.sourceLiveUnique, point.targetLiveUnique, point.sourceVirtualUnallocated, point.targetUnaddressed, point.targetOwnershipBounded,
      initializedLive_afterWrite point.sourceInitializedLive write, ?_, point.sharedLiveOrder, point.targetLiveDeclared⟩
    · intro tracked trackedClass
      have apart : tracked ≠ root := by
        intro eq
        subst tracked
        cases trackedClass.choose_spec.2.symm.trans cls
      exact MaterializedState.afterVirtualWrite (point.backing tracked trackedClass)
        apart (point.sourceDetached _ cls) write
    · intro other classified
      exact virtualWrite_preserves_detached (point.sourceDetached other classified) write
    · refine ⟨?_, point.sharedIdentity.2⟩
      change (Memory.markWritten p (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) owners).ownership = q.ownership
      rw [Memory.markWritten_ownership_of_unaddressed point.sourceUnaddressed.1]
      exact point.sharedIdentity.1

/-- Relate a source virtual write to a definition of its renamed register. -/
theorem InstructionPoint.afterVirtualResult {source target : Memory lang profile}
    {base p q saved targetSaved ty root value} {reg : SSAValue _ ty}
    {before : Rho language.operands.Ty lang.literal}
    (point : InstructionPoint source target base before p q)
    (sourceWrite : source.Writes p (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) value saved)
    (virtual : target.classAt q.frame (BIR.register (language := language) base reg).logical.root = some .virtual)
    (targetWrite : target.WriteParams [⟨ty, BIR.register base reg⟩] [value] q targetSaved false)
    (fresh : ∀ {name argTy} {other : SSAValue _ argTy},
      before name = some ⟨argTy, .value other⟩ → other.id ≠ reg.id) :
    InstructionPoint source target base (updateRho before root (some ⟨ty, .value reg⟩)) saved targetSaved := by
  have available : operandValue target base targetSaved (.value reg) = some value := by
    cases targetWrite with
    | cons _ wrote tail => cases tail; exact wrote.2.2.2.1
  have intact : VirtualEnvironment source target base before p targetSaved := by
    intro name argTy operand slot
    rw [point.virtual name argTy operand slot]
    cases operand with
    | literal => rfl
    | value other =>
      exact (virtualLoad_afterVirtualParams (ty := argTy) targetWrite
        (fun _ member => by cases List.mem_singleton.mp member; exact ⟨rfl, virtual⟩)
        (fun _ member same => by
          cases List.mem_singleton.mp member
          exact fresh slot (Nat.add_left_cancel (congrArg PlaceId.id same)))).symm
  exact ⟨(point.toInstructionBacking.afterVirtualWrite sourceWrite).afterTargetDefinition virtual targetWrite,
    intact.afterTransfer available sourceWrite⟩

private theorem materializedWrite_shape {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : Place _ ty} {value ceiling}
    (write : memory.Writes q ⟨place, .materialized⟩ value next ceiling) :
    ∃ owners zero bytes,
      next = {Memory.markWritten q ⟨place, .materialized⟩ owners with
        zeroValues := zero, bytes} ∧
      (∀ root, root ≠ place.root → AList.lookup zero root = AList.lookup q.zeroValues root) := by
  have run := write.2.2.1
  simp only [Memory.writeValue] at run
  split at run
  · cases run
  · obtain ⟨owners, _, run⟩ := Option.bind_eq_some_iff.mp run
    split at run
    · obtain ⟨zero, update, eq⟩ := Option.bind_eq_some_iff.mp run
      cases Option.some.inj eq
      refine ⟨owners, zero, q.bytes, rfl, ?_⟩
      unfold Memory.replaceLocal at update
      have table : ∃ stored, zero = (place.root, stored) :: AList.erase q.zeroValues place.root := by
        split at update
        · exact ⟨value, (Option.some.inj update).symm⟩
        · obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp update
          obtain ⟨stored, _, eq⟩ := Option.bind_eq_some_iff.mp rest
          exact ⟨stored, (Option.some.inj eq).symm⟩
      obtain ⟨stored, rfl⟩ := table
      intro root other
      simp [AList.lookup_cons, AList.lookup_erase, other, Ne.symm other]
    · obtain ⟨_, _, run⟩ := Option.bind_eq_some_iff.mp run
      obtain ⟨_, _, run⟩ := Option.bind_eq_some_iff.mp run
      obtain ⟨bytes, _, eq⟩ := Option.bind_eq_some_iff.mp run
      cases Option.some.inj eq
      exact ⟨owners, q.zeroValues, bytes, rfl, fun _ _ => rfl⟩

/-- The bookkeeping fields that are independent of the backing chosen
for a whole-virtual or materialized parameter write. -/
theorem Writes.parameterBookkeeping {memory : Memory lang profile}
    {p next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {dst : MemoryPlace _ ty} {value ceiling}
    (written : memory.Writes p dst value next ceiling)
    (whole : dst.storage = .virtual → dst.logical.path = [])
    (unaddressed : p.addressIds = []) :
    next.addressIds = [] ∧ next.nextAddressId = p.nextAddressId ∧ next.ownership = p.ownership ∧
      next.movedFields = p.movedFields.filter
        (fun (owner, moved) => owner != dst.logical.root || !dst.logical.path.isPrefixOf moved) := by
  obtain ⟨⟨root, path⟩, storage⟩ := dst
  cases storage with
  | virtual =>
    have empty : path = [] := whole rfl
    subst path
    obtain ⟨owners, ready⟩ := VirtualRootReady.ofWrites written
    have same := Option.some.inj ((ready.writes value).2.2.1.symm.trans written.2.2.1)
    rw [← same]
    exact ⟨unaddressed, rfl, Memory.markWritten_ownership_of_unaddressed (place := (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty)) (owners := owners) unaddressed, rfl⟩
  | materialized =>
    obtain ⟨_, _, _, rfl, _⟩ := materializedWrite_shape written
    exact ⟨unaddressed, rfl, Memory.markWritten_ownership_of_unaddressed unaddressed, rfl⟩

theorem virtualLoad_afterMaterializedWrite {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty readTy : language.operands.Ty}
    {place : Place _ ty} {root : PlaceId} {value ceiling}
    (write : memory.Writes q ⟨place, .materialized⟩ value next ceiling) :
    memory.loadValue (ty := readTy) next ⟨⟨root, []⟩, .virtual⟩ =
      memory.loadValue (ty := readTy) q ⟨⟨root, []⟩, .virtual⟩ := by
  obtain ⟨owners, zero, bytes, rfl, _⟩ := materializedWrite_shape write
  by_cases same : root = place.root
  · subst root
    simp [Memory.loadValue, Memory.loadBacking, Memory.validPlace, Memory.markWritten, write_class write]
  · have moved :
        ((q.movedFields.filter fun row => row.1 != place.root || !place.path.isPrefixOf row.2).any fun row =>
          row.1 == root && pathsOverlap [] row.2) =
        (q.movedFields.any fun row => row.1 == root && pathsOverlap [] row.2) := by
      rw [List.any_filter]
      congr 1
      funext row
      by_cases eq : row.1 = root
      · simp [eq, same]
      · simp [beq_false_of_ne eq]
    simp only [Memory.loadValue, Memory.initializedAt, Memory.loadBacking, Memory.markWritten, moved]
    split
    · rfl
    · rw [List.contains_cons, beq_false_of_ne same, Bool.false_or]
      rfl

/-- Replaying a physical write preserves all bindings, including those
unrelated to the destination, at the actual stored states. -/
theorem InstructionPoint.afterMaterializedWrite {source target : Memory lang profile}
    {base rho p q saved} {ty : language.operands.Ty} {place : Place _ ty} {value ceiling}
    (point : InstructionPoint source target base rho p q)
    (write : source.Writes p ⟨place, .materialized⟩ value saved ceiling) :
    ∃ targetSaved, target.Writes q ⟨place, .materialized⟩ value targetSaved ceiling ∧
      InstructionPoint source target base rho saved targetSaved := by
  have tracked := write_tracked write
  have original := point.backing _ tracked
  obtain ⟨targetSaved, targetWrite, updated⟩ := original.writes point.metadata.symm tracked write
  have leftFrame := (writesPoint write).2.2.1
  have rightFrame := (writesPoint targetWrite).2.2.1
  have preserveDetached {memory : Memory lang profile} {state next : MemoryRegisters language profile}
      (tick : memory.Writes state ⟨place, .materialized⟩ value next ceiling) {root}
      (cls : memory.classAt state.frame root = some .virtual)
      (old : VirtualRootDetached state root) : VirtualRootDetached next root := by
    have apart : root ≠ place.root := by
      intro eq
      subst root
      cases cls.symm.trans (write_class tick)
    obtain ⟨_, _, _, rfl, zero⟩ := materializedWrite_shape tick
    exact ⟨(zero root apart).trans old.zero, old.address, fun row member =>
      old.fields row (List.mem_filter.mp member).1⟩
  refine ⟨targetSaved, targetWrite, ⟨⟨updated.frame, point.metadata, ?_, ?_, ?_,
    write_preserves_initialized_unique point.sourceUnique write,
    write_preserves_initialized_unique point.targetUnique targetWrite, ?_,
    updated.materialized, updated.bytes,
    (memoryWrite_live_initialized write).1.symm ▸ point.sourceLiveUnique,
    (memoryWrite_live_initialized targetWrite).1.symm ▸ point.targetLiveUnique, ?_, ?_, ?_, initializedLive_afterWrite point.sourceInitializedLive write,
    ⟨updated.ownership, updated.nextAddressId⟩,
    leftFrame.symm ▸ rightFrame.symm ▸ (memoryWrite_live_initialized write).1.symm ▸
      (memoryWrite_live_initialized targetWrite).1.symm ▸ point.sharedLiveOrder,
    leftFrame.symm ▸ rightFrame.symm ▸ (memoryWrite_live_initialized targetWrite).1.symm ▸
      point.targetLiveDeclared⟩, ?_⟩⟩
  · intro root declared
    rw [leftFrame] at declared
    exact MaterializedState.afterSharedWrite original (point.backing root declared)
      point.metadata.symm tracked write targetWrite
  · intro root cls
    rw [leftFrame] at cls
    exact preserveDetached write cls (point.sourceDetached root cls)
  · intro root cls
    rw [rightFrame] at cls
    exact preserveDetached targetWrite cls (point.targetDetached root cls)
  · obtain ⟨_, _, _, eq, _⟩ := materializedWrite_shape write
    simpa [eq, Memory.markWritten] using point.sourceUnaddressed
  · intro root cls
    obtain ⟨_, _, _, eq, _⟩ := materializedWrite_shape write
    exact eq ▸ point.sourceVirtualUnallocated root (leftFrame ▸ cls)
  · obtain ⟨_, _, _, eq, _⟩ := materializedWrite_shape targetWrite
    simpa [eq, Memory.markWritten] using point.targetUnaddressed
  · obtain ⟨owners, _, _, eq, _⟩ := materializedWrite_shape targetWrite
    rw [eq]
    change Own.OwnIdsBounded (Memory.markWritten q _ owners).ownership
    rw [Memory.markWritten_ownership_of_unaddressed point.targetUnaddressed.1]
    exact point.targetOwnershipBounded
  · intro root readTy operand slot
    rw [virtualLoad_afterMaterializedWrite write, point.virtual root readTy operand slot]
    cases operand with
    | literal => rfl
    | value register => exact (virtualLoad_afterMaterializedWrite targetWrite).symm

theorem InstructionPoint.advanceSource {source target : Memory lang profile}
    {base p q rho} (point : InstructionPoint source target base rho p q) :
    InstructionPoint source target base rho p.advance q := by
  rcases point with ⟨⟨frame, metadata, backing, sourceDetached, targetDetached,
    sourceUnique, targetUnique, sourceUnaddressed, sharedRanges, sharedBytes, sourceLiveUnique, targetLiveUnique, sourceVirtualUnallocated, targetUnaddressed, targetOwnershipBounded, sourceInitializedLive, sharedIdentity, sharedLiveOrder, targetLiveDeclared⟩, virtual⟩
  refine ⟨⟨frame, metadata, ?_, ?_, targetDetached, sourceUnique, targetUnique,
    sourceUnaddressed, sharedRanges, sharedBytes, sourceLiveUnique, targetLiveUnique, sourceVirtualUnallocated, targetUnaddressed, targetOwnershipBounded, sourceInitializedLive, sharedIdentity, sharedLiveOrder, targetLiveDeclared⟩, ?_⟩
  · intro root tracked
    rcases backing root tracked with ⟨frame, live, initialized, moved, ranges,
      values, bytes, addresses, nextId, ownership⟩
    exact ⟨frame, live, initialized, moved, ranges, values, bytes, addresses, nextId, ownership⟩
  · intro root cls
    obtain ⟨zero, address, fields⟩ := sourceDetached root cls
    exact ⟨zero, address, fields⟩
  · intro root ty operand bound
    exact (loadValue_advance (m := source) p _).trans (virtual root ty operand bound)

theorem InstructionPoint.advanceTarget {source target : Memory lang profile}
    {base p q rho} (point : InstructionPoint source target base rho p q) :
    InstructionPoint source target base rho p q.advance := by
  refine ⟨point.toInstructionBacking.advanceTarget, ?_⟩
  · intro root ty operand slot
    rw [point.virtual _ _ _ slot]
    cases operand with
    | literal => rfl
    | value reg => exact (loadValue_advance (m := target) q (BIR.register base reg)).symm

theorem InstructionBacking.afterFirstWriteBacking {source target : Memory lang profile}
    {base p q opened mid saved flagOpen}
    {ty flagTy : language.operands.Ty} {dst : MemoryPlace _ ty} {flag : MemoryPlace _ flagTy}
    {dst' : SSADest _ ty} {flag' : SSADest _ flagTy} {sum}
    {afterSum afterFlag : Rho _ lang.literal} {rho : Rho language.operands.Ty lang.literal}
    (point : InstructionBacking source target p q)
    (sumRename : DestRenames rho dst dst' afterSum)
    (flagRename : DestRenames afterSum flag flag' afterFlag)
    (virtualSum : ∀ reg, dst' = .reg reg →
      target.classAt q.frame (BIR.register (language := language) base reg).logical.root = some .virtual)
    (sourceSum : source.Writes p dst sum mid)
    (flagPhysical : flag.storage = .materialized →
      (∃ ty, source.rootType p.frame flag.logical.root = some ty) ∧
      source.classAt p.frame flag.logical.root = some .materialized ∧
      p.live.contains flag.logical.root = true)
    (sumBegin : if q.live.contains (decodeDest base dst').logical.root then opened = q
      else target.Begins q (decodeDest base dst').logical.root opened)
    (targetSum : target.Writes opened (decodeDest base dst') sum saved)
    (flagBegin : if saved.live.contains (decodeDest base flag').logical.root then flagOpen = saved
      else target.Begins saved (decodeDest base flag').logical.root flagOpen) :
    DestinationBacking mid flagOpen flag' := by
  cases flagRename with
  | virtual => trivial
  | materialized =>
    rename_i flagPlace
    obtain ⟨⟨flagRootTy, flagType⟩, flagClass, flagLive⟩ := flagPhysical rfl
    have before := point.backing _ ⟨flagRootTy, flagType, flagClass⟩
    have after : MaterializedState mid saved flagPlace.root := by
      cases sumRename with
      | materialized =>
        rename_i sumPlace
        have sumClass := write_class sourceSum
        obtain ⟨rootTy, typed⟩ := write_declared sourceSum
        have sumBacking := point.backing _ ⟨rootTy, typed, sumClass⟩
        have live := sumBacking.live.symm.trans (write_live sourceSum)
        change (if q.live.contains sumPlace.root then opened = q else target.Begins q sumPlace.root opened) at sumBegin
        rw [ite_eq_left live] at sumBegin
        subst opened
        exact MaterializedState.afterSharedWrite sumBacking before point.metadata.symm ⟨rootTy, typed, sumClass⟩ sourceSum targetSum
      | virtual =>
        rename_i sumRoot sumRegister
        have sourceClass := write_class sourceSum
        have targetClass := virtualSum sumRegister rfl
        have sourceApart : flagPlace.root ≠ sumRoot := by
          intro eq
          rw [eq] at flagClass
          cases flagClass.symm.trans sourceClass
        have flagClassTarget : target.classAt q.frame flagPlace.root = some .materialized := by
          rw [← point.frame, point.metadata.classes _ _ ⟨flagRootTy, flagType, flagClass⟩]
          exact flagClass
        have targetApart : flagPlace.root ≠ (BIR.register (language := language) base sumRegister).logical.root := by
          intro eq
          rw [eq] at flagClassTarget
          cases flagClassTarget.symm.trans targetClass
        have first := MaterializedState.afterVirtualWrite before sourceApart (point.sourceDetached _ sourceClass) sourceSum
        obtain ⟨openedBacking, detached⟩ := MaterializedState.afterVirtualBegin first.symm targetApart targetClass sumBegin
        exact (MaterializedState.afterVirtualWrite openedBacking targetApart (detached _ (point.targetDetached _ targetClass))
          targetSum).symm
    have live : saved.live.contains flagPlace.root = true :=
      after.live.symm.trans (by rw [(memoryWrite_live_initialized sourceSum).1]; exact flagLive)
    change (if saved.live.contains flagPlace.root then flagOpen = saved
      else target.Begins saved flagPlace.root flagOpen) at flagBegin
    rw [ite_eq_left live] at flagBegin
    subst flagOpen
    exact after.symm

/-- Facts about the states around an existing two-destination instruction.
The capacity facts concern each target definition after both reads. Authorization
on the source is checked separately for each existing destination. -/
structure OverflowState (source target : Memory lang profile) (base : Nat)
    (p q : MemoryRegisters language profile) (t : IntTy)
    (dst : MemoryPlace _ (lang.intTy t)) (flag : MemoryPlace _ lang.bool)
    (lhs rhs : MemoryRead _ lang.literal (lang.intTy t))
    (dst' : SSADest _ (lang.intTy t)) (flag' : SSADest _ lang.bool)
    (lhs' rhs' : SSARead _ lang.literal (lang.intTy t))
    (related : MemoryRegisters language profile → MemoryRegisters language profile → Prop) : Prop where
  disjoint : placesDisjoint dst.logical flag.logical
  first : OperandState source target base p q lhs lhs'
  second : ∀ v pt qt, source.readValue p lhs = some (v, pt) →
    target.readValue q (BIR.registerRead base lhs') = some (v, qt) →
    OperandState source target base pt qt rhs rhs'
  capacity : ∀ lv pt qt rv ps qs, source.readValue p lhs = some (lv, pt) →
    target.readValue q (BIR.registerRead base lhs') = some (lv, qt) →
    source.readValue pt rhs = some (rv, ps) →
    target.readValue qt (BIR.registerRead base rhs') = some (rv, qs) →
    OverflowDestinationCapacity target qs (decodeDest base dst') ∧
    OverflowDestinationCapacity target qs (decodeDest base flag')
  sumReady : ∀ lv pt qt rv ps qs opened, source.readValue p lhs = some (lv, pt) →
    target.readValue q (BIR.registerRead base lhs') = some (lv, qt) →
    source.readValue pt rhs = some (rv, ps) →
    target.readValue qt (BIR.registerRead base rhs') = some (rv, qs) →
    (if qs.live.contains (decodeDest base dst').logical.root then opened = qs
      else target.Begins qs (decodeDest base dst').logical.root opened) →
    ExistingDestinationState source target ps opened dst dst'
  flagReady : ∀ lv pt qt rv ps qs sum mid opened saved flagOpen, ∀ (x y : Int),
    source.readValue p lhs = some (lv, pt) →
    target.readValue q (BIR.registerRead base lhs') = some (lv, qt) →
    source.readValue pt rhs = some (rv, ps) →
    target.readValue qt (BIR.registerRead base rhs') = some (rv, qs) →
    (language.valueShape ▸ lv) = CoreValue.scalar (.int t x) →
    (language.valueShape ▸ rv) = CoreValue.scalar (.int t y) →
    sum = (language.valueShape.symm ▸ CoreValue.scalar (.int t (wrapping t .add x y))) →
    source.Writes ps dst sum mid →
    (if qs.live.contains (decodeDest base dst').logical.root then opened = qs
      else target.Begins qs (decodeDest base dst').logical.root opened) →
    target.Writes opened (decodeDest base dst') sum saved →
    (if saved.live.contains (decodeDest base flag').logical.root then flagOpen = saved
      else target.Begins saved (decodeDest base flag').logical.root flagOpen) →
    ExistingDestinationState source target mid flagOpen flag flag'
  finish : ∀ ps sum mid overflow stored qs qm qf qn,
    source.Writes ps dst sum mid → source.Writes mid flag overflow stored →
    target.Writes qs (decodeDest base dst') sum qm →
    target.Writes qf (decodeDest base flag') overflow qn → related stored.advance qn.advance

/-- Build the checked-add premises from operand correspondence and the
shared placement relation at each actual destination write. Source write
permission is taken from the safe source step. -/
theorem OverflowState.ofSourceStep {source target : Memory lang profile}
    {p q next : MemoryRegisters language profile} {base t dst flag lhs rhs dst' flag' lhs' rhs' related}
    {before afterSum afterFlag : Rho _ lang.literal}
    (sumRename : DestRenames (language := language) before dst dst' afterSum)
    (flagRename : DestRenames (language := language) afterSum flag flag' afterFlag)
    (metadata : PlacementMetadata target source (fun fn root =>
      ∃ ty, source.rootType fn root = some ty ∧ source.classAt fn root = some .materialized))
    (sourceStep : source.InstructionStep p next false (.addWithOverflow t dst flag lhs rhs))
    (first : ∀ value read, source.readValue p lhs = some (value, read) →
      operandValue target base q lhs' = some value)
    (second : ∀ lv pt qt rv ps, source.readValue p lhs = some (lv, pt) →
      target.readValue q (BIR.registerRead base lhs') = some (lv, qt) →
      source.readValue pt rhs = some (rv, ps) → operandValue target base qt rhs' = some rv)
    (sumCapacity : OverflowDestinationCapacity target q (decodeDest base dst'))
    (flagCapacity : OverflowDestinationCapacity target q (decodeDest base flag'))
    (sumBacking : ∀ lv pt qt rv ps qs opened, source.readValue p lhs = some (lv, pt) →
      target.readValue q (BIR.registerRead base lhs') = some (lv, qt) →
      source.readValue pt rhs = some (rv, ps) →
      target.readValue qt (BIR.registerRead base rhs') = some (rv, qs) →
      (if qs.live.contains (decodeDest base dst').logical.root then opened = qs
        else target.Begins qs (decodeDest base dst').logical.root opened) →
      DestinationBacking ps opened dst')
    (flagBacking : ∀ lv pt qt rv ps qs sum mid opened saved flagOpen,
      source.readValue p lhs = some (lv, pt) →
      target.readValue q (BIR.registerRead base lhs') = some (lv, qt) →
      source.readValue pt rhs = some (rv, ps) →
      target.readValue qt (BIR.registerRead base rhs') = some (rv, qs) →
      source.Writes ps dst sum mid →
      (if qs.live.contains (decodeDest base dst').logical.root then opened = qs
        else target.Begins qs (decodeDest base dst').logical.root opened) →
      target.Writes opened (decodeDest base dst') sum saved →
      (if saved.live.contains (decodeDest base flag').logical.root then flagOpen = saved
        else target.Begins saved (decodeDest base flag').logical.root flagOpen) →
      DestinationBacking mid flagOpen flag')
    (finish : ∀ ps sum mid overflow stored qs qm qf qn,
      source.Writes ps dst sum mid → source.Writes mid flag overflow stored →
      target.Writes qs (decodeDest base dst') sum qm →
      target.Writes qf (decodeDest base flag') overflow qn → related stored.advance qn.advance) :
    OverflowState source target base p q t dst flag lhs rhs dst' flag' lhs' rhs' related := by
  obtain ⟨_, _, disjoint, l, pt, r, ps, x, y, stored, hl, hr, hx, hy, ⟨mid, sumWrite, flagWrite⟩, _⟩ :=
    sourceStep
  refine ⟨disjoint, OperandState.of_readValue hl (first l pt hl), ?_, ?_, ?_, ?_, finish⟩
  · intro value read targetRead left other
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hl.symm.trans left))
    exact OperandState.of_readValue hr (second _ _ _ _ _ hl other hr)
  · intro lv pt qt rv ps qs _ left _ right
    exact ⟨(sumCapacity.afterRead left).afterRead right, (flagCapacity.afterRead left).afterRead right⟩
  · intro lv lp lq rv rp rq opened left leftTarget right rightTarget begin
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hl.symm.trans left))
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hr.symm.trans right))
    exact sumRename.existingState_of_sourceWrite metadata sumWrite
      (sumBacking _ _ _ _ _ _ _ left leftTarget right rightTarget begin)
  · intro lv lp lq rv rp rq sum saved opened targetSaved flagOpen a b left lt right rt leftVal rightVal computed
      sourceWrite begin targetWrite beginFlag
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hl.symm.trans left))
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hr.symm.trans right))
    have aEq := (CVal.int.inj (CoreValue.scalar.inj (hx.symm.trans leftVal))).2
    have bEq := (CVal.int.inj (CoreValue.scalar.inj (hy.symm.trans rightVal))).2
    subst a
    subst b
    subst sum
    have same : saved = mid := Option.some.inj (sourceWrite.2.2.1.symm.trans sumWrite.2.2.1)
    subst saved
    exact flagRename.existingState_of_sourceWrite metadata flagWrite
      (flagBacking _ _ _ _ _ _ _ _ _ _ _ left lt right rt sourceWrite begin targetWrite beginFlag)

private theorem scalarRegisterRead_same {slice : Slice}
    {memory : Memory (sliceLoweringLanguage slice) profile} {q next : MemoryRegisters (sliceLanguage slice) profile}
    {base t} {operand : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)}
    {value} (read : memory.readValue q (BIR.registerRead base operand) = some (value, next)) :
    next = q := by
  cases operand with
  | literal lit =>
    change memory.readValue q (.literal lit) = some (value, next) at read
    rw [Memory.readLiteral_eq] at read
    obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp read
    exact (Prod.mk.inj eq).2.symm
  | value _ => exact ((Memory.copyRead_iff ..).mp read).2.2.2

private theorem capacity_ofPoint {source target : Memory lang profile}
    {base p q ty} {dst : MemoryPlace _ ty} {dest : SSADest _ ty}
    {before after : Rho language.operands.Ty lang.literal}
    (point : InstructionBacking source target p q)
    (rename : DestRenames before dst dest after)
    (live : dst.storage = .materialized →
      (∃ ty, source.rootType p.frame dst.logical.root = some ty ∧
        source.classAt p.frame dst.logical.root = some .materialized) ∧ p.live.contains dst.logical.root = true)
    (virtual : ∀ reg, dest = .reg reg →
      target.classAt q.frame (BIR.register (language := language) base reg).logical.root = some .virtual) :
    OverflowDestinationCapacity target q (decodeDest base dest) := by
  cases rename with
  | virtual => exact ⟨.inr (virtual _ rfl)⟩
  | materialized =>
    obtain ⟨classified, available⟩ := live rfl
    exact ⟨.inl (List.contains_iff_mem.mp ((point.backing _ classified).live.symm.trans available))⟩

/-- Assemble the checked-add premises once the logical reads and the
stored load prefix have been reconciled. Both target reads are scalar
copies, so the aligned backing is unchanged until the first write. -/
theorem OverflowState.ofPreparedOperands {slice : Slice}
    {source target : Memory (sliceLoweringLanguage slice) profile}
    {p q next : MemoryRegisters (sliceLanguage slice) profile}
    {base t dst flag lhs rhs dst' flag' lhs' rhs' related}
    {afterReads afterSum afterFlag : Rho EarlyTy (sliceLoweringLanguage slice).literal}
    (prepared : ∀ lv pt rv ps, source.readValue p lhs = some (lv, pt) →
      source.readValue pt rhs = some (rv, ps) →
      operandValue target base q lhs' = some lv ∧ operandValue target base q rhs' = some rv ∧
        InstructionBacking source target ps q)
    (sumRename : DestRenames (language := sliceLanguage slice) afterReads dst dst' afterSum)
    (flagRename : DestRenames (language := sliceLanguage slice) afterSum flag flag' afterFlag)
    (sumRegister : ∀ reg, dst' = .reg reg →
      target.classAt q.frame (BIR.register (language := sliceLanguage slice) base reg).logical.root = some .virtual)
    (flagRegister : ∀ reg, flag' = .reg reg →
      target.classAt q.frame (BIR.register (language := sliceLanguage slice) base reg).logical.root = some .virtual)
    (sourceStep : source.InstructionStep p next false (.addWithOverflow t dst flag lhs rhs))
    (finish : ∀ ps sum mid overflow stored qs qm qf qn,
      source.Writes ps dst sum mid → source.Writes mid flag overflow stored →
      target.Writes qs (decodeDest base dst') sum qm →
      target.Writes qf (decodeDest base flag') overflow qn → related stored.advance qn.advance) :
    OverflowState source target base p q t dst flag lhs rhs dst' flag' lhs' rhs' related := by
  have ⟨_, _, _, l, pt, r, ps, _, _, _, hl, hr, _, _, ⟨mid, sumWrite, flagWrite⟩, _⟩ := sourceStep
  obtain ⟨firstValue, secondValue, afterBoth⟩ := prepared _ _ _ _ hl hr
  have flagFacts (physical : flag.storage = .materialized) :
      (∃ ty, source.rootType ps.frame flag.logical.root = some ty) ∧
        source.classAt ps.frame flag.logical.root = some .materialized ∧
        ps.live.contains flag.logical.root = true := by
    have frame := (writesPoint sumWrite).2.2.1
    have live := (memoryWrite_live_initialized sumWrite).1
    exact ⟨frame ▸ write_declared flagWrite, frame ▸ (physical ▸ write_class flagWrite), live ▸ write_live flagWrite⟩
  refine OverflowState.ofSourceStep sumRename flagRename afterBoth.metadata sourceStep ?_ ?_
    (capacity_ofPoint afterBoth sumRename (fun mat => by
      obtain ⟨rootTy, typed⟩ := write_declared sumWrite
      exact ⟨⟨rootTy, typed, mat ▸ write_class sumWrite⟩, write_live sumWrite⟩) sumRegister)
    (capacity_ofPoint afterBoth flagRename (fun mat => by
      obtain ⟨⟨rootTy, typed⟩, classified, live⟩ := flagFacts mat
      exact ⟨⟨rootTy, typed, classified⟩, live⟩) flagRegister) ?_ ?_ finish
  · intro value read evaluated
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hl.symm.trans evaluated))
    exact firstValue
  · intro lv lp lq rv rp lread ltarget rread
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hl.symm.trans lread))
    have sameLeft := scalarRegisterRead_same ltarget
    subst lq
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hr.symm.trans rread))
    exact secondValue
  · intro lv lp lq rv rp rq opened lread ltarget rread rtarget began
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hl.symm.trans lread))
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hr.symm.trans rread))
    have sameLeft := scalarRegisterRead_same ltarget
    subst lq
    have sameRight := scalarRegisterRead_same rtarget
    subst rq
    cases sumRename with
    | virtual => trivial
    | @materialized place =>
      obtain ⟨rootTy, typed⟩ := write_declared sumWrite
      have backing := afterBoth.backing _ ⟨rootTy, typed, write_class sumWrite⟩
      have live := backing.live.symm.trans (write_live sumWrite)
      change (if q.live.contains place.root then opened = q else target.Begins q place.root opened) at began
      rw [ite_eq_left live] at began
      subst opened
      exact backing.symm
  · intro lv lp lq rv rp rq sum changed opened saved flagOpen lread ltarget rread rtarget written begin writtenTarget beginFlag
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hl.symm.trans lread))
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hr.symm.trans rread))
    have sameLeft := scalarRegisterRead_same ltarget
    subst lq
    have sameRight := scalarRegisterRead_same rtarget
    subst rq
    exact afterBoth.afterFirstWriteBacking sumRename flagRename sumRegister written flagFacts begin writtenTarget beginFlag

/-- The ordinary checked instruction with no synthetic operand loads uses
one instruction point. The actual source reads preserve its materialized
backing, and the first write determines the backing seen by the flag write. -/
theorem OverflowState.ofVirtualOperands {slice : Slice}
    {source target : Memory (sliceLoweringLanguage slice) profile}
    {p q next : MemoryRegisters (sliceLanguage slice) profile}
    {base fn block idx t dst flag lhs rhs dst' flag' lhs' rhs' related}
    {rho middle afterReads afterSum afterFlag : Rho EarlyTy (sliceLoweringLanguage slice).literal}
    (point : InstructionPoint source target base rho p q)
    (left : ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) rho lhs [] lhs' middle)
    (right : ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 1) middle rhs [] rhs' afterReads)
    (sumRename : DestRenames (language := sliceLanguage slice) afterReads dst dst' afterSum)
    (flagRename : DestRenames (language := sliceLanguage slice) afterSum flag flag' afterFlag)
    (sumRegister : ∀ reg, dst' = .reg reg →
      target.classAt q.frame (BIR.register (language := sliceLanguage slice) base reg).logical.root = some .virtual)
    (flagRegister : ∀ reg, flag' = .reg reg →
      target.classAt q.frame (BIR.register (language := sliceLanguage slice) base reg).logical.root = some .virtual)
    (sourceStep : source.InstructionStep p next false (.addWithOverflow t dst flag lhs rhs))
    (finish : ∀ ps sum mid overflow stored qs qm qf qn,
      source.Writes ps dst sum mid → source.Writes mid flag overflow stored →
      target.Writes qs (decodeDest base dst') sum qm →
      target.Writes qf (decodeDest base flag') overflow qn → related stored.advance qn.advance) :
    OverflowState source target base p q t dst flag lhs rhs dst' flag' lhs' rhs' related := by
  refine OverflowState.ofPreparedOperands ?_ sumRename flagRename sumRegister flagRegister sourceStep finish
  intro lv pt rv ps readLeft readRight
  have afterLeft := point.afterVirtualRead left readLeft
  have afterBoth := afterLeft.afterVirtualRead right readRight
  exact ⟨point.virtualOperand left rfl readLeft, afterLeft.virtualOperand right rfl readRight,
    afterBoth.toInstructionBacking⟩

/-- Both destinations are written in sum-then-flag order, as specified by the
instruction renaming. The source's existing destinations need no allocation. -/
theorem addWithOverflow_step {source target : Memory lang profile} {p q q' : MemoryRegisters language profile}
    {fn block idx origin ops before after} {t : IntTy}
    {dst : MemoryPlace _ (lang.intTy t)} {flag : MemoryPlace _ lang.bool}
    {lhs rhs : MemoryRead _ lang.literal (lang.intTy t)} {dst' : SSADest _ (lang.intTy t)}
    {flag' : SSADest _ lang.bool} {lhs' rhs' : SSARead _ lang.literal (lang.intTy t)}
    {base mode related}
    (rename : InstRenames source fn block idx before ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ ops [] after)
    (fetched : ops.getLast? = some (.located origin (.addWithOverflow t dst' flag' lhs' rhs')))
    (state : OverflowState source target base p q t dst flag lhs rhs dst' flag' lhs' rhs' related)
    (step : target.InstructionStepWith q q' false true
      (decodeInst base (.addWithOverflow t dst' flag' lhs' rhs')) mode) :
    mode = false ∧ ∃ p', source.InstructionStep p p' false (.addWithOverflow t dst flag lhs rhs) ∧ related p' q' := by
  cases rename with
  | addWithOverflow left right sumRenames flagRenames disjoint =>
    simp only [List.getLast?_append, List.getLast?_singleton, Option.some_or, Option.some.injEq] at fetched
    cases fetched
    obtain ⟨intTy, boolTy, _, l, qt, r, qu, x, y, qs, hl, hr, hx, hy, hw, rfl⟩ := step
    obtain ⟨pt, hl'⟩ := left.eval state.first hl
    obtain ⟨pu, hr'⟩ := right.eval (state.second _ _ _ hl' hl) hr
    cases mode with
    | true =>
      obtain ⟨sumCapacity, flagCapacity⟩ := state.capacity _ _ _ _ _ _ hl' hl hr' hr
      have fits : target.ParamSpaceFits [⟨_, decodeDest base dst'⟩, ⟨_, decodeDest base flag'⟩] qu :=
        paramSpace_of_live_or_virtual fun p member => by
          simp only [List.mem_cons, List.not_mem_nil, or_false] at member
          rcases member with rfl | rfl
          · exact sumCapacity.available
          · exact flagCapacity.available
      exact (fits.not_exhausted hw).elim
    | false =>
      change target.WriteParams [⟨_, decodeDest base _⟩, ⟨_, decodeDest base _⟩] [_ , _] qu qs false at hw
      cases hw with
      | cons beginSum writeSum tail =>
        cases tail with
        | cons beginFlag writeFlag done =>
          cases done
          obtain ⟨pm, hsum⟩ := sumRenames.writeExisting (state.sumReady _ _ _ _ _ _ _ hl' hl hr' hr beginSum) writeSum
          obtain ⟨ps, hflag⟩ := flagRenames.writeExisting (state.flagReady _ _ _ _ _ _ _ _ _ _ _ x y hl' hl hr' hr hx hy rfl hsum beginSum writeSum beginFlag) writeFlag
          exact ⟨rfl, ps.advance, ⟨intTy, boolTy, state.disjoint, l, pt, r, pu, x, y, ps,
            hl', hr', hx, hy, ⟨pm, hsum, hflag⟩, rfl⟩, state.finish _ _ _ _ _ _ _ _ _ hsum hflag writeSum writeFlag⟩

/-- An instruction or edge that writes only virtual roots has no allocation
choice. Each node supplies a successful write and its virtual class. -/
inductive VirtualWrites (m : Memory lang profile) :
    List (Sigma (MemoryPlace language.operands.Ty)) → List language.operands.Val → (MemoryRegisters language profile) → (MemoryRegisters language profile) → Prop where
  | nil (q : (MemoryRegisters language profile)) : VirtualWrites m [] [] q q
  | cons {ty} {dst : MemoryPlace language.operands.Ty ty} {dests v vs q opened saved last} :
      m.classAt (language := language) q.frame dst.logical.root = some .virtual →
      (if q.live.contains dst.logical.root then opened = q else
        m.Begins q dst.logical.root opened) →
      m.Writes opened dst v saved →
      VirtualWrites m dests vs saved last →
      VirtualWrites m (⟨ty, dst⟩ :: dests) (v :: vs) q last

private theorem virtualBeginUnique {m : Memory lang profile} {q a b : (MemoryRegisters language profile)} {root : PlaceId}
    (cls : m.classAt (language := language) q.frame root = some .virtual)
    (left : if q.live.contains root then a = q else m.Begins q root a)
    (right : if q.live.contains root then b = q else m.Begins q root b) : a = b := by
  by_cases live : q.live.contains root = true
  · simp only [live, ite_true] at left right
    exact left.trans right.symm
  · simp only [live] at left right
    rcases left.2 with ⟨_, left⟩ | ⟨bad, _⟩
    · rcases right.2 with ⟨_, right⟩ | ⟨bad, _⟩
      · exact left.trans right.symm
      · have impossible := cls.symm.trans bad
        cases impossible
    · have impossible := cls.symm.trans bad
      cases impossible

theorem VirtualWrites.fixed {m : Memory lang profile} {params values} {q last n : (MemoryRegisters language profile)}
    (path : VirtualWrites m params values q last) :
    m.WriteParams params values q n false ↔ n = last := by
  induction path generalizing n with
  | nil q =>
    constructor
    · intro h
      cases h
      rfl
    · rintro rfl
      exact .nil _
  | cons cls start write tail ih =>
    constructor
    · intro h
      cases h with
      | cons start' write' tail' =>
        cases virtualBeginUnique cls start start'
        cases Option.some.inj (write.2.2.1.symm.trans write'.2.2.1)
        exact ih.mp tail'
    · rintro rfl
      exact .cons start write (ih.mpr rfl)

theorem VirtualWrites.outcome {m : Memory lang profile} {params values} {q last n : (MemoryRegisters language profile)}
    {mode : Bool} (path : VirtualWrites m params values q last)
    (fits : m.ParamSpaceFits params q) :
    m.ParamOutcome params values q n mode ↔ mode = false ∧ n = last := by
  cases mode
  · exact path.fixed.trans (and_iff_right rfl).symm
  · exact ⟨fun h => (h.2.2 fits).elim, fun h => nomatch h.1⟩

end Concrete.Memory.SSARenaming
