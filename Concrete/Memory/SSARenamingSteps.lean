import Concrete.Memory.SSARenamingRoots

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
private def aggregateRead {ty : language.operands.Ty} (place : MemoryPlace _ ty) :
    MemoryRead _ lang.literal ty :=
  if language.operands.isCopy ty then .copy place else .move place

private def aggregatePlace {ty : language.operands.Ty} (base : Nat) :
    SSAAggregate language.operands.Ty ty → MemoryPlace _ ty
  | .register r => BIR.register base r
  | .materialized place => ⟨place, .materialized⟩

/-- Materialized aggregates refer to the same backing place. A register
aggregate uses the value correspondence at its renamed virtual root. -/
def AggregateState (source target : Memory lang profile)
    (base : Nat) (p q : MemoryRegisters language profile)
    (related : MemoryRegisters language profile → MemoryRegisters language profile → Prop)
    {ty : language.operands.Ty} (src : MemoryPlace _ ty) (agg : SSAAggregate _ ty) : Prop :=
  match agg with
  | .materialized _ =>
    PlacementMetadata target source ∧ p = atPoint q p.block p.instruction ∧
      ∀ read, related (atPoint read p.block p.instruction) read
  | .register _ =>
    (source.readValue p (aggregateRead src)).map Prod.fst =
      (target.readValue q (aggregateRead (aggregatePlace base agg))).map Prod.fst ∧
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
    simp only [aggregatePlace] at read
    obtain ⟨metaEq, point, rel⟩ := state
    refine ⟨atPoint qt p.block p.instruction, ?_, rel qt⟩
    refine (congrArg (fun state => source.readValue state (aggregateRead _)) point).trans ?_
    refine (metaEq.readValue q p.block p.instruction (aggregateRead _)).symm.trans ?_
    rw [show target.readValue q (aggregateRead _) = some (v, qt) from read]
    rfl
  | virtual slot =>
    obtain ⟨values, rel⟩ := state
    rw [read] at values
    obtain ⟨⟨_, pt⟩, sourceRead, rfl⟩ := Option.map_eq_some_iff.mp values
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
  | .place _ => PlacementMetadata target source ∧
      p = atPoint opened p.block p.instruction
  | .reg _ => ∃ owners, VirtualRootReady source p (ty := ty) dst.logical.root owners ceiling

private theorem DestRenames.writeExisting {source target : Memory lang profile}
    {base p opened saved ty dst reg value ceiling} {before after : Rho language.operands.Ty lang.literal}
    (rename : DestRenames before (ty := ty) dst reg after)
    (state : ExistingDestinationState source target p opened dst reg ceiling)
    (write : target.Writes opened (decodeDest base reg) value saved ceiling) :
    ∃ result, source.Writes p dst value result ceiling := by
  cases rename with
  | materialized =>
    obtain ⟨metaEq, point⟩ := state
    refine ⟨atPoint saved p.block p.instruction, ?_⟩
    exact point ▸ metaEq.writes write p.block p.instruction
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

/-- Facts about the states around an existing two-destination instruction.
The physical allocation check concerns the target definitions. Authorization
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
  space : ∀ lv pt qt rv ps qs, source.readValue p lhs = some (lv, pt) →
    target.readValue q (BIR.registerRead base lhs') = some (lv, qt) →
    source.readValue pt rhs = some (rv, ps) →
    target.readValue qt (BIR.registerRead base rhs') = some (rv, qs) →
    target.ParamSpaceFits [⟨_, decodeDest base dst'⟩, ⟨_, decodeDest base flag'⟩] qs
  sumReady : ∀ lv pt rv ps qt qs, source.readValue p lhs = some (lv, pt) →
    source.readValue pt rhs = some (rv, ps) →
    (if qt.live.contains (decodeDest base dst').logical.root then qs = qt
      else target.Begins qt (decodeDest base dst').logical.root qs) →
    ExistingDestinationState source target ps qs dst dst'
  flagReady : ∀ lv pt rv ps sum mid qt qs, source.readValue p lhs = some (lv, pt) →
    source.readValue pt rhs = some (rv, ps) → source.Writes ps dst sum mid →
    (if qt.live.contains (decodeDest base flag').logical.root then qs = qt
      else target.Begins qt (decodeDest base flag').logical.root qs) →
    ExistingDestinationState source target mid qs flag flag'
  finish : ∀ ps sum mid overflow stored qs qm qf qn,
    source.Writes ps dst sum mid → source.Writes mid flag overflow stored →
    target.Writes qs (decodeDest base dst') sum qm →
    target.Writes qf (decodeDest base flag') overflow qn → related stored.advance qn.advance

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
    | true => exact ((state.space _ _ _ _ _ _ hl' hl hr' hr).not_exhausted hw).elim
    | false =>
      change target.WriteParams [⟨_, decodeDest base _⟩, ⟨_, decodeDest base _⟩] [_ , _] qu qs false at hw
      cases hw with
      | cons beginSum writeSum tail =>
        cases tail with
        | cons beginFlag writeFlag done =>
          cases done
          obtain ⟨pm, hsum⟩ := sumRenames.writeExisting (state.sumReady _ _ _ _ _ _ hl' hr' beginSum) writeSum
          obtain ⟨ps, hflag⟩ := flagRenames.writeExisting (state.flagReady _ _ _ _ _ _ _ _ hl' hr' hsum beginFlag) writeFlag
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
