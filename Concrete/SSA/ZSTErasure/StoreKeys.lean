import Concrete.Memory.RegisterOwnership

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private def frameIds (frame : MemoryFrame language.operands.Val) : List Hybrid.Place :=
  List.map Prod.snd frame.addressIds

private def stateIds (q : MemoryRegisters language profile) : List Hybrid.Place :=
  frameIds q.toMemoryFrame ++ q.callers.flatMap (fun c => frameIds c.caller)

private def uniqueZero (frame : MemoryFrame language.operands.Val) : Prop :=
  (List.map Prod.fst frame.zeroValues).Nodup

private structure StoreKeys (q : MemoryRegisters language profile) : Prop where
  distinct : (stateIds q).Nodup
  issued : ∀ id ∈ stateIds q, id.id < q.nextAddressId
  active : uniqueZero q.toMemoryFrame
  callers : ∀ c ∈ q.callers, uniqueZero c.caller

private theorem addressedIds_sublist (frame : MemoryFrame language.operands.Val) :
    (List.map Prod.fst (frame.addressIds.filterMap (fun (root, id) =>
      (AList.lookup frame.zeroValues root).map (fun value => (id, value))))).Sublist (frameIds frame) := by
  unfold frameIds
  induction frame.addressIds with
  | nil => exact .slnil
  | cons entry rest ih =>
    obtain ⟨root, id⟩ := entry
    cases found : AList.lookup frame.zeroValues root <;>
      simp only [List.filterMap_cons, found, Option.map_none, Option.map_some, List.map_cons]
    · exact .cons _ ih
    · exact .cons_cons _ ih

private theorem StoreKeys.ownStore {q : MemoryRegisters language profile} (keys : StoreKeys q) :
    Memory.applyOperation q false (Memory.operationStore q false) = q := by
  apply Memory.applyOperation_ownPhysicalStore _ keys.active keys.callers
  have addressedCaller (rows : List (MemoryContinuation language.operands.Ty language.operands.Val)) :
      (List.map Prod.fst (rows.flatMap (fun c => c.caller.addressIds.filterMap (fun (root, id) =>
        (AList.lookup c.caller.zeroValues root).map (fun value => (id, value)))))).Sublist
        (rows.flatMap (fun c => frameIds c.caller)) := by
    induction rows with
    | nil => exact .slnil
    | cons first rest ih =>
      simp only [List.flatMap_cons, List.map_append]
      exact (addressedIds_sublist first.caller).append ih
  change (List.map Prod.fst
    (q.addressIds.filterMap (fun (root, id) =>
      (AList.lookup q.zeroValues root).map (fun value => (id, value))) ++
    q.callers.flatMap (fun c => c.caller.addressIds.filterMap (fun (root, id) =>
      (AList.lookup c.caller.zeroValues root).map (fun value => (id, value)))))).Nodup
  rw [List.map_append]
  exact ((addressedIds_sublist q.toMemoryFrame).append (addressedCaller q.callers)).nodup keys.distinct

private theorem erase_sublist {K V : Type} [DecidableEq K] (key : K) (rows : AList K V) :
    (AList.erase rows key).Sublist rows := by
  induction rows with
  | nil => exact .slnil
  | cons row rest ih =>
    obtain ⟨k, v⟩ := row
    by_cases eq : k = key
    · simp only [AList.erase, eq, ↓reduceIte]
      exact .cons _ ih
    · simp only [AList.erase, eq, ↓reduceIte]
      exact .cons_cons _ ih

private theorem zeroKeys_erase {rows : AList PlaceId language.operands.Val}
    (keys : (List.map Prod.fst rows).Nodup) (root : PlaceId) :
    (List.map Prod.fst (AList.erase rows root)).Nodup :=
  ((erase_sublist root rows).map Prod.fst).nodup keys

private theorem zeroKeys_replace {rows : AList PlaceId language.operands.Val}
    (keys : (List.map Prod.fst rows).Nodup)
    {ty : language.operands.Ty} {place : Place _ ty} {value out}
    (wrote : Memory.replaceLocal (language := language) rows place value = some out) :
    (List.map Prod.fst out).Nodup := by
  have row : ∃ stored, out = (place.root, stored) :: AList.erase rows place.root := by
    unfold Memory.replaceLocal at wrote
    split at wrote
    · exact ⟨value, (Option.some.inj wrote).symm⟩
    · obtain ⟨_, _, pending⟩ := Option.bind_eq_some_iff.mp wrote
      obtain ⟨stored, _, eq⟩ := Option.bind_eq_some_iff.mp pending
      exact ⟨stored, (Option.some.inj eq).symm⟩
  obtain ⟨stored, rfl⟩ := row
  rw [List.map_cons, List.nodup_cons]
  refine ⟨?_, zeroKeys_erase keys _⟩
  rintro mem
  obtain ⟨⟨root, previous⟩, found, rfl⟩ := List.mem_map.mp mem
  obtain ⟨_, lookup⟩ := AList.lookup_isSome_of_mem found
  rw [AList.lookup_erase, ite_eq_left rfl] at lookup
  cases lookup

private theorem StoreKeys.same {q next : MemoryRegisters language profile} (keys : StoreKeys q)
    (ids : next.addressIds = q.addressIds) (supply : next.nextAddressId = q.nextAddressId)
    (active : next.zeroValues = q.zeroValues) (stack : next.callers = q.callers) :
    StoreKeys next := by
  have all : stateIds next = stateIds q := by simp [stateIds, frameIds, ids, stack]
  refine ⟨all.symm ▸ keys.distinct, fun id member => supply.symm ▸ keys.issued id (all ▸ member),
    ?_, fun c member => keys.callers c (stack ▸ member)⟩
  change (List.map Prod.fst next.zeroValues).Nodup
  rw [active]
  exact keys.active

private theorem StoreKeys.prepare {q : MemoryRegisters language profile}
    (addresses : List (Sigma (MemoryPlace language.operands.Ty))) (keys : StoreKeys q) :
    StoreKeys (Memory.prepareAddresses q addresses) := by
  induction addresses generalizing q with
  | nil => exact keys
  | cons address rest ih =>
    unfold Memory.prepareAddresses
    rw [List.foldl_cons]
    by_cases tagged : (q.addressIds.lookup address.2.logical.root).isSome = true
    · simp only [tagged]
      exact ih keys
    · simp only [tagged]
      let updated : MemoryRegisters language profile :=
        {q with
          addressIds := (address.2.logical.root, ⟨q.nextAddressId⟩) :: q.addressIds
          nextAddressId := q.nextAddressId + 1}
      change StoreKeys (Memory.prepareAddresses updated rest)
      apply ih
      have ids : stateIds updated = ⟨q.nextAddressId⟩ :: stateIds q := rfl
      refine ⟨ids.symm ▸ List.nodup_cons.mpr ⟨?_, keys.distinct⟩, ?_, keys.active, keys.callers⟩
      · intro present
        exact (Nat.lt_irrefl _) (keys.issued _ present)
      · intro id present
        rw [ids] at present
        rcases List.mem_cons.mp present with rfl | earlier
        · exact Nat.lt_succ_self _
        · exact Nat.lt_succ_of_lt (keys.issued _ earlier)


private theorem StoreKeys.values {q next : MemoryRegisters language profile} (keys : StoreKeys q)
    (ids : next.addressIds = q.addressIds) (supply : next.nextAddressId = q.nextAddressId)
    (active : uniqueZero next.toMemoryFrame) (stack : next.callers = q.callers) : StoreKeys next := by
  have all : stateIds next = stateIds q := by simp [stateIds, frameIds, ids, stack]
  exact ⟨all.symm ▸ keys.distinct, fun id member => supply.symm ▸ keys.issued id (all ▸ member),
    active, fun c member => keys.callers c (stack ▸ member)⟩

private theorem StoreKeys.read {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {operand : MemoryRead _ lang.literal ty} {value}
    (keys : StoreKeys q) (ran : memory.readValue q operand = some (value, next)) :
    StoreKeys next := by
  cases operand with
  | literal =>
    obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp ran
    cases eq
    exact keys
  | copy place =>
    obtain rfl := ((memory.copyRead_iff q place value next).mp ran).2.2.2
    exact keys
  | move place =>
    simp only [Memory.readValue] at ran
    generalize memory.ownerView q place.logical.root ty .owned = view at ran
    obtain ⟨owners, id⟩ := view
    obtain ⟨_, _, pending⟩ := Option.bind_eq_some_iff.mp ran
    obtain ⟨_, _, saved⟩ := Option.bind_eq_some_iff.mp pending
    split at saved <;> cases saved
    · exact keys.same rfl rfl rfl rfl
    · exact keys.values rfl rfl (zeroKeys_erase keys.active _) rfl

private theorem StoreKeys.readOperands {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {args values}
    (keys : StoreKeys q) (ran : memory.readOperands args q = some (values, next)) : StoreKeys next := by
  induction args generalizing q values with
  | nil =>
    cases ran
    exact keys
  | cons arg rest ih =>
    obtain ⟨ty, operand⟩ := arg
    simp only [Memory.readOperands] at ran
    obtain ⟨⟨value, mid⟩, first, pending⟩ := Option.bind_eq_some_iff.mp ran
    obtain ⟨⟨tail, last⟩, remaining, eq⟩ := Option.bind_eq_some_iff.mp pending
    cases eq
    exact ih (keys.read first) remaining

private theorem StoreKeys.write {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : MemoryPlace _ ty} {value ceiling}
    (keys : StoreKeys q) (ran : memory.writeValue q place value ceiling = some next) :
    StoreKeys next := by
  simp only [Memory.writeValue] at ran
  split at ran
  · cases ran
  · obtain ⟨owners, _, body⟩ := Option.bind_eq_some_iff.mp ran
    have marked : StoreKeys (Memory.markWritten q place owners) := keys.same rfl rfl rfl rfl
    generalize storedEq : Memory.markWritten q place owners = stored at marked body
    cases cls : place.storage
    · simp only [cls] at body
      obtain ⟨_, _, saved⟩ := Option.bind_eq_some_iff.mp body
      cases saved
      exact marked.same rfl rfl rfl rfl
    · simp only [cls] at body
      split at body
      · obtain ⟨_, updated, saved⟩ := Option.bind_eq_some_iff.mp body
        cases saved
        exact marked.values rfl rfl (zeroKeys_replace marked.active updated) rfl
      · obtain ⟨_, _, rangeBody⟩ := Option.bind_eq_some_iff.mp body
        obtain ⟨_, _, runsBody⟩ := Option.bind_eq_some_iff.mp rangeBody
        obtain ⟨_, _, saved⟩ := Option.bind_eq_some_iff.mp runsBody
        cases saved
        exact marked.same rfl rfl rfl rfl

private theorem StoreKeys.begin {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root ceiling}
    (keys : StoreKeys q) (ran : memory.Begins q root next ceiling) : StoreKeys next := by
  rcases ran.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;>
    exact keys.same rfl rfl rfl rfl

private theorem StoreKeys.finish {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root}
    (keys : StoreKeys q) (ran : memory.Ends q root next) : StoreKeys next := by
  have sub : (List.map Prod.snd (AList.erase q.addressIds root) ++
      q.callers.flatMap (fun c => frameIds c.caller)).Sublist (stateIds q) :=
    ((erase_sublist root q.addressIds).map Prod.snd).append (.refl _)
  rcases ran.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;>
    exact ⟨sub.nodup keys.distinct, fun id included => keys.issued id (sub.subset included),
      zeroKeys_erase keys.active _, keys.callers⟩

private theorem StoreKeys.endLocals {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {places}
    (keys : StoreKeys q) (ran : memory.EndLocals places q next) : StoreKeys next := by
  induction ran with
  | nil => exact keys
  | cons first _ ih => exact ih (keys.finish first)

private theorem StoreKeys.params {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {params values}
    (wrote : memory.ParamOutcome params values q next false) (keys : StoreKeys q) : StoreKeys next := by
  have follow {p n ps vs flag c} (ran : memory.WriteParams ps vs p n flag c) :
      flag = false → StoreKeys p → StoreKeys n := by
    induction ran with
    | nil => exact fun _ ready => ready
    | @cons _ pl _ _ _ state started stored _ _ _ starts saved _ ih =>
      intro flag ready
      have atWrite : StoreKeys started := by
        split at starts
        · cases starts
          exact ready
        · exact ready.begin starts
      exact ih flag (atWrite.write saved.2.2.1)
    | exhausted => intro impossible; cases impossible
  exact follow wrote rfl keys

private theorem StoreKeys.applyOperation {q : MemoryRegisters language profile}
    (keys : StoreKeys q) (store : OperationStore language.operands.Val) :
    StoreKeys (Memory.applyOperation q false store) := by
  let update (frame : MemoryFrame language.operands.Val) : MemoryFrame language.operands.Val :=
    let row (entry : PlaceId × language.operands.Val) :=
      (entry.1, ((AList.lookup frame.addressIds entry.1).bind
        (AList.lookup store.addressedValues)).getD entry.2)
    {frame with zeroValues := List.map row frame.zeroValues}
  let after : MemoryRegisters language profile := {q with
    toMemoryFrame := update q.toMemoryFrame
    callers := q.callers.map (fun c => {c with caller := update c.caller})
    bytes := store.bytes
    ownership := store.ownership}
  change StoreKeys after
  have all : stateIds after = stateIds q := by simp [after, stateIds, frameIds, update, List.flatMap_map]
  have preserve (frame : MemoryFrame language.operands.Val) (distinct : uniqueZero frame) :
      uniqueZero (update frame) := by
    unfold uniqueZero at distinct ⊢
    change (List.map Prod.fst (List.map _ frame.zeroValues)).Nodup
    rw [List.map_map]
    exact distinct
  refine ⟨all.symm ▸ keys.distinct, fun id included => keys.issued id (all ▸ included),
    preserve _ keys.active, ?_⟩
  intro caller member
  obtain ⟨old, found, rfl⟩ := List.mem_map.mp member
  exact preserve _ (keys.callers old found)


private theorem StoreKeys.control {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {term : MemoryTerm lang}
    (keys : StoreKeys q) (step : memory.ControlStep q next term false) : StoreKeys next := by
  cases term with
  | jump edge =>
    obtain ⟨_, afterRead, _, reads, _, _, wrote⟩ := step
    have resumed : StoreKeys {afterRead with block := edge.target, instruction := 0} :=
      (keys.readOperands reads).same rfl rfl rfl rfl
    exact StoreKeys.params wrote resumed
  | branch test yes no =>
    obtain ⟨_, _, flag, readFlag, _, _, afterRead, _, reads, _, _, wrote⟩ := step
    have resumed : StoreKeys {afterRead with block := (if flag then yes else no).target, instruction := 0} :=
      ((keys.read readFlag).readOperands reads).same rfl rfl rfl rfl
    exact StoreKeys.params wrote resumed
  | ret op =>
    obtain ⟨caller, rest, _, _, ended, stack, reads, cleanup, _, wrote⟩ := step
    have retained := (keys.readOperands reads).endLocals cleanup
    have same := cleanup.frame.2.2.2.1.trans ((Memory.readOperands_frame reads).callers.trans stack)
    have sub : (stateIds (Memory.ReturnAt.resume caller rest ended)).Sublist (stateIds ended) := by
      unfold stateIds
      rw [same, List.flatMap_cons]
      exact List.sublist_append_right _ _
    have resumed : StoreKeys (Memory.ReturnAt.resume caller rest ended) :=
      ⟨sub.nodup retained.distinct, fun id included => retained.issued id (sub.subset included),
        retained.callers caller (same ▸ List.mem_cons_self),
        fun c hc => retained.callers c (same ▸ List.mem_cons_of_mem _ hc)⟩
    exact StoreKeys.params wrote resumed
  | trap _ _ | invalid => exact step.elim

private theorem StoreKeys.located {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {inst : MemoryInst lang}
    (keys : StoreKeys q) (step : memory.InstructionStepWith q next false true inst false) :
    StoreKeys next := by
  cases inst with
  | bind dst src =>
    obtain ⟨_, _, stored, read, wrote, rfl⟩ := step
    exact (StoreKeys.params (next := stored) wrote (keys.read read)).same rfl rfl rfl rfl
  | assign dst src =>
    obtain ⟨_, _, stored, read, wrote, rfl⟩ := step
    exact ((keys.read read).write (next := stored) wrote.2.2.1).same rfl rfl rfl rfl
  | op dst opcode args checks addresses =>
    obtain ⟨_, _, _, _, _, store, stored, reads, _, _, _, _, wrote, rfl⟩ := step
    rw [Concrete.Memory.SSARenaming.readArgs_eq_readOperands] at reads
    have ready := ((keys.readOperands reads).prepare addresses).applyOperation store
    exact (StoreKeys.params (next := stored) wrote ready).same rfl rfl rfl rfl
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, _, _, _, _, _, _, stored, readLeft, readRight, _, _, wrote, rfl⟩ := step
    exact (StoreKeys.params (next := stored) wrote ((keys.read readLeft).read readRight)).same rfl rfl rfl rfl
  | beginLifetime root =>
    obtain ⟨started, began, rfl⟩ := step
    exact (keys.begin (next := started) began).same rfl rfl rfl rfl
  | endLifetime root =>
    obtain ⟨finished, ended, rfl⟩ := step
    exact (keys.finish (next := finished) ended).same rfl rfl rfl rfl
  | destructure src binds =>
    obtain ⟨_, _, _, stored, read, _, _, wrote, rfl⟩ := step
    exact (StoreKeys.params (next := stored) wrote (keys.read read)).same rfl rfl rfl rfl
  | call callee dst args checks =>
    obtain ⟨_, _, read, graph, _, reads, _, _, _, wrote⟩ := step
    have entered := keys.readOperands reads
    have initial : StoreKeys (profile := profile)
        { toMemoryFrame := ⟨callee, graph.entry, 0, [], [], [], [], [], [], []⟩
          bytes := read.bytes
          ownership := read.ownership
          nextAddressId := read.nextAddressId
          effects := read.effects
          callers := ⟨read.advance.toMemoryFrame, dst⟩ :: read.callers } := by
      refine ⟨entered.distinct, entered.issued, .nil, ?_⟩
      intro c member
      rcases List.mem_cons.mp member with rfl | found
      · exact entered.active
      · exact entered.callers c found
    exact StoreKeys.params wrote initial

private theorem StoreKeys.regStep {view : RegView lang profile}
    {q next : MemoryRegisters language profile} (keys : StoreKeys q)
    (step : view.Step q next) : StoreKeys next := by
  unfold RegView.Step at step
  cases running : q.resourceExhausted <;> simp only [running, Bool.false_eq_true, ↓reduceIte] at step
  cases stopped : next.resourceExhausted <;> simp only [stopped, Bool.false_eq_true, ↓reduceIte] at step
  · obtain ⟨body, header, _, _, actual⟩ := step
    cases fetched : body[q.instruction]? with
    | none =>
      rw [fetched] at actual
      exact keys.control actual.2
    | some op =>
      rw [fetched] at actual
      cases op with
      | located origin instruction => exact keys.located actual
      | synthetic _ instruction =>
        cases instruction with
        | transfer =>
          obtain ⟨_, _, stored, reads, _, wrote, rfl⟩ := actual
          exact (StoreKeys.params (next := stored) wrote (keys.readOperands reads)).same rfl rfl rfl rfl
        | load =>
          obtain ⟨_, _, stored, read, wrote, rfl⟩ := actual
          exact (StoreKeys.params (next := stored) wrote (keys.read read)).same rfl rfl rfl rfl
  · obtain ⟨rfl, _⟩ := step
    exact keys.same rfl rfl rfl rfl

/-- Applying the physical operation store to its own reachable checkpoint restores
the active and suspended frames. Addresses have unique issued identities, and
each zero-sized backing table has unique root keys. -/
theorem reachable_ownPhysicalStore {view : RegView lang profile}
    {q : MemoryRegisters language profile} (reached : registerExecution.finite view q) :
    Memory.applyOperation q false (Memory.operationStore q false) = q := by
  apply StoreKeys.ownStore
  apply Concrete.Memory.finite_invariant registerExecution view StoreKeys _ _ reached
  · intro start initial
    have same : start = view.entryState := initial
    subst start
    refine ⟨.nil, ?_, .nil, ?_⟩
    · intro _ impossible
      cases impossible
    · intro _ impossible
      cases impossible
  · intro previous next keys tick
    exact keys.regStep tick.2.1

end Concrete.SSA.ZSTErasure
