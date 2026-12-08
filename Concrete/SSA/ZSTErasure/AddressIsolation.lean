import Concrete.SSA.ZSTErasure.Metadata
import Concrete.Memory.RegisterOwnership

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private def FrameAvoids (roots : FnId → PlaceId → Prop) (frame : MemoryFrame language.operands.Val) : Prop :=
  ∀ root, roots frame.frame root → AList.lookup frame.addressIds root = none

private structure Avoids (roots : FnId → PlaceId → Prop) (q : MemoryRegisters language profile) : Prop where
  active : FrameAvoids roots q.toMemoryFrame
  callers : ∀ c ∈ q.callers, FrameAvoids roots c.caller

private theorem avoids_same {roots : FnId → PlaceId → Prop} {q next : MemoryRegisters language profile}
    (prior : Avoids roots q) (fn : next.frame = q.frame) (ids : next.addressIds = q.addressIds)
    (callers : next.callers = q.callers) : Avoids roots next :=
  ⟨fun root included => ids.symm ▸ prior.active root (fn ▸ included),
   fun caller included => prior.callers caller (callers ▸ included)⟩

private theorem read_addresses {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {r : MemoryRead _ lang.literal ty} {value}
    (ran : memory.readValue q r = some (value, next)) : next.addressIds = q.addressIds := by
  cases r with
  | literal =>
    obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp ran
    cases eq
    rfl
  | copy place =>
    obtain rfl := ((memory.copyRead_iff q place value next).mp ran).2.2.2
    rfl
  | move place =>
    simp only [Memory.readValue] at ran
    generalize memory.ownerView q place.logical.root ty .owned = view at ran
    obtain ⟨owners, id⟩ := view
    obtain ⟨_, _, body⟩ := Option.bind_eq_some_iff.mp ran
    obtain ⟨_, _, saved⟩ := Option.bind_eq_some_iff.mp body
    split at saved <;> cases saved <;> rfl

private theorem avoids_read {roots : FnId → PlaceId → Prop} {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty} {r : MemoryRead _ lang.literal ty} {value}
    (prior : Avoids roots q) (ran : memory.readValue q r = some (value, next)) : Avoids roots next :=
  let same := Memory.readValue_frame ran
  avoids_same prior same.frame (read_addresses ran) same.callers

private theorem avoids_readOperands {roots : FnId → PlaceId → Prop} {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {args values}
    (prior : Avoids roots q) (ran : memory.readOperands args q = some (values, next)) : Avoids roots next := by
  induction args generalizing q values with
  | nil =>
    cases ran
    exact prior
  | cons arg rest ih =>
    obtain ⟨ty, operand⟩ := arg
    simp only [Memory.readOperands] at ran
    obtain ⟨⟨value, mid⟩, first, pending⟩ := Option.bind_eq_some_iff.mp ran
    obtain ⟨⟨tail, last⟩, remaining, eq⟩ := Option.bind_eq_some_iff.mp pending
    cases eq
    exact ih (avoids_read prior first) remaining

private theorem avoids_writeValue {roots : FnId → PlaceId → Prop} {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : MemoryPlace _ ty} {value ceiling}
    (prior : Avoids roots q) (ran : memory.writeValue q place value ceiling = some next) :
    Avoids roots next := by
  simp only [Memory.writeValue] at ran
  split at ran
  · cases ran
  · obtain ⟨owners, _, body⟩ := Option.bind_eq_some_iff.mp ran
    have marked : Avoids roots (Memory.markWritten q place owners) := avoids_same prior rfl rfl rfl
    generalize storedEq : Memory.markWritten q place owners = stored at marked body
    cases cls : place.storage
    · simp only [cls] at body
      obtain ⟨_, _, saved⟩ := Option.bind_eq_some_iff.mp body
      cases saved
      exact avoids_same marked rfl rfl rfl
    · simp only [cls] at body
      split at body
      · obtain ⟨_, _, saved⟩ := Option.bind_eq_some_iff.mp body
        cases saved
        exact avoids_same marked rfl rfl rfl
      · obtain ⟨_, _, rangeBody⟩ := Option.bind_eq_some_iff.mp body
        obtain ⟨_, _, runsBody⟩ := Option.bind_eq_some_iff.mp rangeBody
        obtain ⟨_, _, saved⟩ := Option.bind_eq_some_iff.mp runsBody
        cases saved
        exact avoids_same marked rfl rfl rfl

private theorem avoids_begins {roots : FnId → PlaceId → Prop} {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root ceiling}
    (prior : Avoids roots q) (ran : memory.Begins q root next ceiling) : Avoids roots next := by
  rcases ran.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;>
    exact avoids_same prior rfl rfl rfl

private theorem avoids_ends {roots : FnId → PlaceId → Prop} {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root}
    (prior : Avoids roots q) (ran : memory.Ends q root next) : Avoids roots next := by
  have erased : ∀ key, roots q.frame key → AList.lookup (AList.erase q.addressIds root) key = none := by
    intro key present
    rw [AList.lookup_erase, prior.active key present]
    split <;> rfl
  rcases ran.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;>
    exact ⟨erased, prior.callers⟩

private theorem avoids_endLocals {roots : FnId → PlaceId → Prop} {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {places}
    (prior : Avoids roots q) (ran : memory.EndLocals places q next) : Avoids roots next := by
  induction ran with
  | nil => exact prior
  | cons first _ ih => exact ih (avoids_ends prior first)

private theorem avoids_params {roots : FnId → PlaceId → Prop} {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {params values}
    (wrote : memory.ParamOutcome params values q next false) (prior : Avoids roots q) : Avoids roots next := by
  have follow {p n ps vs flag c} (ran : memory.WriteParams ps vs p n flag c) :
      flag = false → Avoids roots p → Avoids roots n := by
    induction ran with
    | nil => exact fun _ ready => ready
    | @cons _ pl _ _ _ state started stored _ _ _ starts saved _ ih =>
      intro flag ready
      have atWrite : Avoids roots started := by
        split at starts
        · cases starts
          exact ready
        · exact avoids_begins ready starts
      exact ih flag (avoids_writeValue atWrite saved.2.2.1)
    | exhausted => intro impossible; cases impossible
  exact follow wrote rfl prior

private theorem avoids_prepareAddresses {roots : FnId → PlaceId → Prop}
    {q : MemoryRegisters language profile} {addresses : List (Sigma (MemoryPlace language.operands.Ty))}
    (prior : Avoids roots q)
    (outside : ∀ a ∈ addresses, ¬ roots q.frame a.2.logical.root) :
    Avoids roots (Memory.prepareAddresses q addresses) := by
  induction addresses generalizing q with
  | nil => exact prior
  | cons next rest ih =>
    unfold Memory.prepareAddresses
    rw [List.foldl_cons]
    by_cases known : (q.addressIds.lookup next.2.logical.root).isSome = true
    · simp only [known]
      exact ih prior (fun a included => outside a (List.mem_cons_of_mem _ included))
    · simp only [known]
      let added : MemoryRegisters language profile := {q with
        addressIds := (next.2.logical.root, ⟨q.nextAddressId⟩) :: q.addressIds
        nextAddressId := q.nextAddressId + 1}
      change Avoids roots (Memory.prepareAddresses added rest)
      apply ih (q := added) _ (fun a included => outside a (List.mem_cons_of_mem _ included))
      refine ⟨?_, prior.callers⟩
      intro root present
      have apart : next.2.logical.root ≠ root :=
        fun same => outside next List.mem_cons_self (same.symm ▸ present)
      simp [added, AList.lookup, apart, prior.active root present]

private theorem avoids_applyOperation {roots : FnId → PlaceId → Prop} {q : MemoryRegisters language profile}
    {opStore : OperationStore language.operands.Val}
    (prior : Avoids roots q) : Avoids roots (Memory.applyOperation q false opStore) := by
  refine ⟨prior.active, ?_⟩
  intro callback member
  obtain ⟨old, present, rfl⟩ := List.mem_map.mp member
  exact prior.callers old present


private theorem avoids_control {roots : FnId → PlaceId → Prop} {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {term : MemoryTerm lang}
    (prior : Avoids roots q) (step : memory.ControlStep q next term false) : Avoids roots next := by
  cases term with
  | jump edge =>
    obtain ⟨_, afterRead, _, reads, _, _, wrote⟩ := step
    have arriving : Avoids roots {afterRead with block := edge.target, instruction := 0} :=
      avoids_same (avoids_readOperands prior reads) rfl rfl rfl
    exact avoids_params wrote arriving
  | branch test yes no =>
    obtain ⟨_, _, flag, readFlag, _, _, afterRead, _, reads, _, _, wrote⟩ := step
    have atRead := avoids_readOperands (avoids_read prior readFlag) reads
    have arriving : Avoids roots {afterRead with block := (if flag then yes else no).target, instruction := 0} :=
      avoids_same atRead rfl rfl rfl
    exact avoids_params wrote arriving
  | ret op =>
    obtain ⟨caller, rest, _, afterRead, ended, stack, reads, cleanup, _, wrote⟩ := step
    have bounded := avoids_endLocals (avoids_readOperands prior reads) cleanup
    have same := cleanup.frame.2.2.2.1.trans ((Memory.readOperands_frame reads).callers.trans stack)
    have resumed : Avoids roots (Memory.ReturnAt.resume caller rest ended) :=
      ⟨bounded.callers caller (same ▸ List.mem_cons_self), fun c hc =>
        bounded.callers c (same ▸ List.mem_cons_of_mem _ hc)⟩
    exact avoids_params wrote resumed
  | trap _ _ | invalid => exact step.elim

private def AddressesOutside (roots : FnId → PlaceId → Prop) (fn : FnId) : MemoryInst lang → Prop
  | .op _ _ _ _ addresses => ∀ a ∈ addresses, ¬ roots fn a.2.logical.root
  | _ => True

private theorem avoids_located {roots : FnId → PlaceId → Prop} {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {instruction : MemoryInst lang}
    (prior : Avoids roots q) (outside : AddressesOutside roots q.frame instruction)
    (step : memory.InstructionStepWith q next false true instruction false) : Avoids roots next := by
  cases instruction with
  | bind dst src =>
    obtain ⟨_, _, stored, read, wrote, rfl⟩ := step
    exact avoids_same (avoids_params (next := stored) wrote (avoids_read prior read)) rfl rfl rfl
  | assign dst src =>
    obtain ⟨_, _, stored, read, wrote, rfl⟩ := step
    exact avoids_same (avoids_writeValue (next := stored) (avoids_read prior read) wrote.2.2.1) rfl rfl rfl
  | op dst opcode args checks addresses =>
    obtain ⟨_, read, _, _, _, _, stored, reads, _, _, _, _, wrote, rfl⟩ := step
    rw [Concrete.Memory.SSARenaming.readArgs_eq_readOperands] at reads
    have ready := avoids_prepareAddresses (avoids_readOperands prior reads)
      (fun a present => (Memory.readOperands_frame reads).frame.symm ▸ outside a present)
    exact avoids_same (avoids_params (next := stored) wrote (avoids_applyOperation ready)) rfl rfl rfl
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, _, _, _, _, _, _, stored, readLeft, readRight, _, _, wrote, rfl⟩ := step
    exact avoids_same (avoids_params (next := stored) wrote (avoids_read (avoids_read prior readLeft) readRight)) rfl rfl rfl
  | beginLifetime root =>
    obtain ⟨started, began, rfl⟩ := step
    exact avoids_same (avoids_begins (next := started) prior began) rfl rfl rfl
  | endLifetime root =>
    obtain ⟨finished, ended, rfl⟩ := step
    exact avoids_same (avoids_ends (next := finished) prior ended) rfl rfl rfl
  | destructure src binds =>
    obtain ⟨_, _, _, stored, read, _, _, wrote, rfl⟩ := step
    exact avoids_same (avoids_params (next := stored) wrote (avoids_read prior read)) rfl rfl rfl
  | call callee dst args checks =>
    obtain ⟨_, _, read, graph, _, reads, _, _, _, wrote⟩ := step
    have bounded := avoids_readOperands prior reads
    have calleeStart : Avoids (profile := profile) roots
        { toMemoryFrame := ⟨callee, graph.entry, 0, [], [], [], [], [], [], []⟩
          bytes := read.bytes
          ownership := read.ownership
          nextAddressId := read.nextAddressId
          effects := read.effects
          callers := ⟨read.advance.toMemoryFrame, dst⟩ :: read.callers } := by
      refine ⟨fun _ _ => rfl, ?_⟩
      intro c contained
      rcases List.mem_cons.mp contained with rfl | tail
      · exact bounded.active
      · exact bounded.callers c tail
    exact avoids_params wrote calleeStart

private theorem avoids_regStep {roots : FnId → PlaceId → Prop} {view : RegView lang profile}
    {q next : MemoryRegisters language profile}
    (prior : Avoids roots q)
    (allowed : ∀ body, view.bodyAt q.frame q.block = some body →
      ∀ origin inst, body[q.instruction]? = some (.located origin inst) →
        ∀ {after}, view.metaView.InstructionStepWith q after false true inst false →
          AddressesOutside roots q.frame inst)
    (step : view.Step q next) : Avoids roots next := by
  unfold RegView.Step at step
  cases running : q.resourceExhausted <;> simp only [running, Bool.false_eq_true, ↓reduceIte] at step
  cases stopped : next.resourceExhausted <;> simp only [stopped, Bool.false_eq_true, ↓reduceIte] at step
  · obtain ⟨body, header, found, _, actual⟩ := step
    cases fetched : body[q.instruction]? with
    | none =>
      rw [fetched] at actual
      exact avoids_control prior actual.2
    | some op =>
      rw [fetched] at actual
      cases op with
      | located origin instruction =>
        exact avoids_located prior (allowed body found origin instruction fetched actual) actual
      | synthetic _ instruction =>
        cases instruction with
        | transfer =>
          obtain ⟨_, _, stored, reads, _, wrote, rfl⟩ := actual
          exact avoids_same (avoids_params (next := stored) wrote (avoids_readOperands prior reads)) rfl rfl rfl
        | load =>
          obtain ⟨_, _, stored, read, wrote, rfl⟩ := actual
          exact avoids_same (avoids_params (next := stored) wrote (avoids_read prior read)) rfl rfl rfl
  · obtain ⟨rfl, _⟩ := step
    exact avoids_same prior rfl rfl rfl


private theorem decode_addresses_outside {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {fn : FnId} {locals graph}
    (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (blockFound : block ∈ graph.blocks.toList)
    {op : SSAOp lang} (opFound : op ∈ block.body)
    {origin : Origin} {instruction : MemoryInst lang}
    (decoded : decodeRegOp (graphBase locals graph) op = .located origin instruction) :
    AddressesOutside (fun fn root => root ∈ erasedRoots certificate fn) fn instruction := by
  cases op with
  | synthetic site raw => cases raw <;> cases decoded
  | located lexical raw =>
    cases decoded
    cases raw with
    | addWithOverflow | destructure | assign | beginLifetime | endLifetime | call => exact trivial
    | op destination operator arguments checks addresses =>
      rename_i opcode types ty
      intro item included
      change item ∈ addresses.map (fun row => ⟨row.1, ⟨row.2, .materialized⟩⟩) at included
      obtain ⟨address, addressMember, sameItem⟩ := List.mem_map.mp included
      subst item
      let raw : SSAOp lang := .located origin (.op destination operator arguments checks addresses)
      have preserved : owner certificate fn raw = none := by
        cases selected : owner certificate fn raw with
        | none => rfl
        | some component =>
          unfold owner at selected
          have member := List.mem_of_find?_eq_some selected
          have accepted := List.find?_some selected
          obtain ⟨fnEq, mentions⟩ := Bool.and_eq_true_iff.mp accepted
          obtain ⟨_, _, nominal, stored, _, validIn⟩ := valid.1 component member
          rw [eq_of_beq fnEq, functionFound] at stored
          obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj stored)
          have action := (validIn.2.2.2.2.1 block blockFound).2.1 raw opFound mentions
          cases addresses with
          | nil => cases addressMember
          | cons first rest =>
            cases destination with
            | reg => simp [raw, zstAction] at action
            | place root =>
              obtain ⟨key, path⟩ := root
              cases path <;> cases arguments <;> cases checks <;> simp [raw, zstAction] at action
      apply keptOperation_root_kept preserved
      change address.2.root ∈ destination.roots ++ addresses.map (·.2.root)
      exact List.mem_append_right _ (List.mem_map_of_mem addressMember)

private theorem registerView_allowedAddresses {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (body : List (MemoryViewOp lang)) (readBody : ssa.regView.bodyAt q.frame q.block = some body)
    (origin : Origin) (instruction : MemoryInst lang)
    (readOp : body[q.instruction]? = some (.located origin instruction)) :
    AddressesOutside (fun fn root => root ∈ erasedRoots certificate fn) q.frame instruction := by
  obtain ⟨locals, graph, block, functionFound, blockFound, actual⟩ := registerView_body_inv readBody
  rw [actual, List.getElem?_map] at readOp
  obtain ⟨op, found, decoded⟩ := Option.map_eq_some_iff.mp readOp
  exact decode_addresses_outside valid functionFound (List.mem_of_find?_eq_some blockFound)
    (List.mem_of_getElem? found) decoded

private theorem reachable_avoids_addresses {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q) :
    Avoids (fun fn root => root ∈ erasedRoots certificate fn) q := by
  apply Concrete.Memory.finite_invariant (SSA.Execution (language := language)) ssa
    (Avoids (fun fn root => root ∈ erasedRoots certificate fn)) _ _ reached
  · intro state initial
    have eq : state = ssa.regView.entryState := initial
    subst state
    exact ⟨fun _ _ => rfl, fun _ impossible => by cases impossible⟩
  · intro previous next holds stepped
    exact avoids_regStep holds (fun body found origin inst fetched => fun {_} _ =>
      registerView_allowedAddresses valid body found origin inst fetched) stepped.2.1

/-- None of a certified component's roots gains an address in reachable SSA execution. -/
theorem component_root_not_addressed {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q) {root : PlaceId}
    (member : root ∈ erasedRoots certificate q.frame) : AList.lookup q.addressIds root = none :=
  (reachable_avoids_addresses valid reached).active root member


/-- The real return-time permission test succeeds for a live component root whose
current typestate is discharged. Ownership and address facts are derived from SSA execution. -/
theorem dischargedRoot_canEnd {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q) {root : PlaceId}
    (removed : root ∈ erasedRoots certificate q.frame) (live : root ∈ q.live)
    (discharged : rootStatus q root ≠ .initialized) :
    ssa.regView.metaView.canEnd q root = true := by
  obtain ⟨component, chosen, belongs⟩ := List.mem_flatMap.mp removed
  obtain ⟨accepted, sameFn⟩ := List.mem_filter.mp chosen
  obtain ⟨ty, _, typed, _, _, _⟩ := componentRoot_metadata (valid.1 component accepted) belongs
  rw [eq_of_beq sameFn] at typed
  have address := component_root_not_addressed valid reached removed
  have covered := Concrete.Memory.register_reachable_ownIdsBounded
    (view := ssa.regView) (show registerExecution.finite ssa.regView q from reached)
  apply Concrete.Memory.canEnd_of_detached typed address covered
  intro initialized
  exact (discharged (by simp [rootStatus, live, List.contains_iff_mem.mp initialized])).elim


private theorem physical_resolution_class {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {operand : Sigma (MemoryPlace language.operands.Ty)} {address}
    (resolved : memory.resolveAddress q false operand = some address) :
    memory.classAt q.frame operand.2.logical.root = some .materialized := by
  have typed : memory.validPlace q operand.2 = true := by
    cases ok : memory.validPlace q operand.2 with
    | false => simp [Memory.resolveAddress, ok] at resolved
    | true => rfl
  unfold Memory.validPlace at typed
  letI := language.typeDecidableEq
  obtain ⟨classOf, _⟩ := of_decide_eq_true typed
  cases storage : operand.2.storage with
  | virtual =>
    simp only [Memory.resolveAddress, Bool.false_eq_true, ↓reduceIte] at resolved
    split at resolved
    · cases resolved
    · obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp resolved
      simp [storage] at rest
  | materialized => exact classOf.trans (congrArg some storage)

private theorem mapMSuccess {A B : Type} (f : A → Option B)
    {xs : List A} {ys : List B} (ran : xs.mapM f = some ys) {x : A} (found : x ∈ xs) :
    ∃ y, f x = some y := by
  induction xs generalizing ys with
  | nil => cases found
  | cons head tail ih =>
    simp only [List.mapM_cons, Option.bind_eq_bind] at ran
    obtain ⟨y, here, pending⟩ := Option.bind_eq_some_iff.mp ran
    obtain ⟨later, rest, _⟩ := Option.bind_eq_some_iff.mp pending
    rcases List.mem_cons.mp found with rfl | inTail
    · exact ⟨y, here⟩
    · exact ih rest inTail

/-- Installing address identities keeps the active function. -/
theorem prepareAddresses_frame (q : MemoryRegisters language profile)
    (operands : List (Sigma (MemoryPlace language.operands.Ty))) :
    (Memory.prepareAddresses q operands).frame = q.frame := by
  induction operands generalizing q with
  | nil => rfl
  | cons address rest ih =>
    unfold Memory.prepareAddresses
    rw [List.foldl_cons]
    by_cases found : (q.addressIds.lookup address.2.logical.root).isSome = true <;>
      simp only [found] <;> exact ih _

private theorem resolved_materialized {view : RegView lang profile} {q next : MemoryRegisters language profile}
    {inst : MemoryInst lang}
    (step : view.metaView.InstructionStepWith q next false true inst false) :
    AddressesOutside (fun fn key => view.metaView.classAt fn key ≠ some .materialized) q.frame inst := by
  cases inst with
  | op dst opcode args checks addresses =>
    obtain ⟨_, afterRead, _, _, _, _, _, reads, _, resolved, _, _, _, _⟩ := step
    have readFrame := Memory.readOperands_frame
      ((Concrete.Memory.SSARenaming.readArgs_eq_readOperands args q).symm ▸ reads)
    intro operand member
    obtain ⟨address, found⟩ := mapMSuccess _ resolved member
    have physical := physical_resolution_class found
    rw [prepareAddresses_frame, readFrame.frame] at physical
    intro nonphysical
    exact nonphysical physical
  | _ => exact trivial

private theorem reachable_address_classes {view : RegView lang profile} {q : MemoryRegisters language profile}
    (reached : registerExecution.finite view q) :
    Avoids (fun fn key => view.metaView.classAt fn key ≠ some .materialized) q :=
  Concrete.Memory.finite_invariant registerExecution view
    (Avoids (fun fn key => view.metaView.classAt fn key ≠ some .materialized))
    (fun start initial => by
      have eq : start = view.entryState := initial
      subst start
      exact ⟨fun _ _ => rfl, fun _ impossible => by cases impossible⟩)
    (fun _ _ prior step => avoids_regStep prior (fun _ _ _ _ _ => fun {_} ran => resolved_materialized ran)
      step.2.1) reached

/-- Every address installed by a reachable register execution names materialized storage. -/
theorem address_materialized {view : RegView lang profile} {q : MemoryRegisters language profile}
    (reached : registerExecution.finite view q) {root : PlaceId} {address : Hybrid.Place}
    (found : AList.lookup q.addressIds root = some address) :
    view.metaView.classAt q.frame root = some .materialized := by
  by_cases materialized : view.metaView.classAt q.frame root = some .materialized
  · exact materialized
  · have none := (reachable_address_classes reached).active root materialized
    rw [found] at none
    contradiction

/-- A reachable register view never installs an address for a virtual register.
Physical resolution of an actual step checks the address operand's storage class. -/
theorem virtual_not_addressed {view : RegView lang profile} {q : MemoryRegisters language profile}
    (reached : registerExecution.finite view q) {root : PlaceId}
    (virtual : view.metaView.classAt q.frame root = some .virtual) :
    AList.lookup q.addressIds root = none :=
  (reachable_address_classes reached).active root fun materialized => by
    cases virtual.symm.trans materialized

/-- Suspended frames retain the same address class invariant as the active one. -/
theorem caller_address_materialized {view : RegView lang profile} {q : MemoryRegisters language profile}
    (reached : registerExecution.finite view q)
    {continuation : MemoryContinuation language.operands.Ty language.operands.Val}
    (member : continuation ∈ q.callers) {root : PlaceId} {address : Hybrid.Place}
    (found : AList.lookup continuation.caller.addressIds root = some address) :
    view.metaView.classAt continuation.caller.frame root = some .materialized := by
  by_cases materialized : view.metaView.classAt continuation.caller.frame root = some .materialized
  · exact materialized
  · have none := (reachable_address_classes reached).callers continuation member root materialized
    rw [found] at none
    contradiction

/-- No projected root of a suspended function has an installed address. -/
theorem caller_root_not_addressed {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    {continuation : MemoryContinuation language.operands.Ty language.operands.Val}
    (member : continuation ∈ q.callers) {root : PlaceId}
    (erased : root ∈ erasedRoots certificate continuation.caller.frame) :
    AList.lookup continuation.caller.addressIds root = none :=
  (reachable_avoids_addresses valid reached).callers continuation member root erased

end Concrete.SSA.ZSTErasure
