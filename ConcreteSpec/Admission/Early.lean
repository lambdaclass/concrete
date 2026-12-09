import ConcreteSpec.Admission.CheckerWork
import ConcreteSpec.Admission.EmissionTables
import ConcreteSpec.Admission
import ConcreteSpec.StageInterface


namespace ConcreteSpec.StageInterface

def CoreInput.checkStaticWithWork {language} (input : CoreInput language) :
    WorkM (Except AdmissionFailure Unit) :=
  WorkM.bind (WorkM.charge 2) fun _ =>
    match input.decodePacked with
    | .error refusal => pure (.error (.fragment refusal))
    | .ok ⟨view, packed⟩ =>
      WorkM.bind (view.checkPositionsWithWork .runtime packed) fun checked =>
        match checked with
        | .ok _ => pure (.ok ())
        | .error refusal =>
          WorkM.bind (view.renderWithWork refusal) fun rendered =>
            pure (match rendered with
              | some cause => .error (.refused cause)
              | none => .error (.missingLocation refusal))

/-- Run the runtime-policy checker and retain its exact preparation refusal. -/
def CoreInput.checkStatic {language} (input : CoreInput language) : Except AdmissionFailure Unit :=
  input.checkStaticWithWork.finish

theorem CoreInput.checkStatic_eq {language} (input : CoreInput language) :
    input.checkStatic = (do
      let view ← input.decode.mapError AdmissionFailure.fragment
      let _ ← (checkProgramIndexed .runtime view.program).mapError view.failure
      pure ()) := by
  dsimp only [checkStaticWithWork, checkStatic, WorkM.finish, WorkM.bind, WorkM.charge,
    WorkM.pure, Except.mapError, Bind.bind, Except.bind, Pure.pure, Except.pure]
  rw [← input.decodePacked_projection]
  cases input.decodePacked with
  | error => rfl
  | ok carrier =>
    obtain ⟨view, packed⟩ := carrier
    simp only [Except.map]
    simp only [AdmissionView.checkPositionsWithWork_result, checkProgramIndexed_eq]
    cases checked : checkProgramWith .runtime view.program with
    | ok => rfl
    | error refusal =>
      simp only [AdmissionView.failure, AdmissionView.render, Except.map]
      cases (view.renderWithWork refusal).result <;> rfl

end ConcreteSpec.StageInterface

namespace ConcreteSpec.Admission
open StageInterface
open Core (SiteId)

private def packBatch (program : Program) (result : Except Refusal (List Discharge))
    (same : result = checkProgramIndexed .static program) : Except Refusal (Batch program) :=
  match result, same with
  | .error refusal, _ => .error refusal
  | .ok discharges, checked => .ok ⟨discharges,
      (checkProgramIndexed_eq .static program).symm.trans checked.symm⟩

private theorem packBatch_eq (program : Program) (result : Except Refusal (List Discharge))
    (same : result = checkProgramIndexed .static program) :
    packBatch program result same = admitProgram program := by
  subst result
  unfold packBatch admitProgram admitProgramAs
  split <;> rename_i ran _
  all_goals
    split <;> rename_i other checked <;> rw [ran] at checked <;> cases checked <;> rfl

def admitViewWithWork (view : AdmissionView) : Except Refusal (Batch view.program) × Nat :=
  let attempt := view.checkIndexedWithWork .static
  (packBatch view.program attempt.1 (view.checkIndexedWithWork_result .static), attempt.2)

/-- Preserve the represented program in the result type, including the evidence
batch issued by its one checker traversal. -/
def admitView (view : AdmissionView) : Except Refusal (Batch view.program) :=
  (admitViewWithWork view).1

theorem admitView_eq (view : AdmissionView) : admitView view = admitProgram view.program :=
  packBatch_eq _ _ _

theorem admitView_iff (view : AdmissionView) :
    (∃ batch, admitView view = .ok batch) ↔ Checked view.program := by
  rw [admitView_eq]
  exact admitProgram_iff _

structure InputBatch {language : CoreLanguage} (input : CoreInput language) where
  view : AdmissionView
  represents : view.Represents input
  batch : Batch view.program

theorem InputBatch.accepted {language} {i : CoreInput language} (result : InputBatch i) (wf : i.WF) :
    i.Accepted := by
  have checked := (checkProgram_iff _).mp ⟨_, result.batch.issued⟩
  exact ⟨⟨wf, ⟨_, result.represents, result.batch.staticallyTyped⟩,
    _, result.represents, checked.2.runtime⟩, _, result.represents, checked⟩

/-- The shared traversal decides every static obligation on a well-located input. -/
theorem checkStatic_iff {language} {input : CoreInput language} (wf : input.WF) :
    input.checkStatic = .ok () ↔ input.UncheckedWF := by
  cases h : input.decode with
  | error reason =>
    constructor
    · simp [CoreInput.checkStatic_eq, h, Except.mapError, Bind.bind, Except.bind]
    · rintro ⟨_, _, v, hv, _⟩
      rw [(input.decode_iff v).2 hv] at h
      contradiction
  | ok v =>
    have represented := (input.decode_iff v).1 h
    cases ran : checkProgramWith .runtime v.program with
    | ok ds =>
      obtain ⟨decls, body⟩ := (checkProgramWith_iff .runtime _).1 ⟨_, ran⟩
      exact ⟨fun _ => ⟨wf, ⟨v, represented, decls, body_staticallyTyped body⟩, v, represented, body⟩,
        fun _ => by simp [CoreInput.checkStatic_eq, h, ran, Except.mapError, Bind.bind, Except.bind, Pure.pure, Except.pure]⟩
    | error reason =>
      constructor
      · simp [CoreInput.checkStatic_eq, h, ran, Except.mapError, Bind.bind, Except.bind]
      · rintro ⟨_, ⟨t, ht, decls, _⟩, w, hw, body⟩
        cases t.unique ht represented
        cases w.unique hw represented
        obtain ⟨_, good⟩ := (checkProgramWith_iff .runtime _).2 ⟨decls, body⟩
        rw [ran] at good
        contradiction

/-- Every rendered static refusal from `CoreInput.checkStatic` preserves the exact
runtime-policy checker reason, registered rule, primary span, and related spans. -/
theorem checkStatic_refused {language} {input : CoreInput language} {failure}
    (ran : input.checkStatic = .error (.refused failure)) : input.StaticRefuses failure := by
  cases decoded : input.decode with
  | error r =>
    simp [CoreInput.checkStatic_eq, decoded, Except.mapError, Bind.bind, Except.bind] at ran
  | ok view =>
    have exactView := (input.decode_iff view).mp decoded
    cases checked : checkProgramWith .runtime view.program with
    | ok ds =>
      simp [CoreInput.checkStatic_eq, decoded, checked, Except.mapError, Bind.bind, Except.bind, Pure.pure, Except.pure] at ran
    | error reason =>
      simp only [CoreInput.checkStatic_eq, checkProgramIndexed_eq, decoded, checked, AdmissionView.failure, Except.mapError,
        Bind.bind, Except.bind] at ran
      cases rendered : view.render reason with
      | none => simp [rendered] at ran
      | some diagnostic =>
        simp only [rendered, Except.error.injEq, AdmissionFailure.refused.injEq] at ran
        subst ran
        refine ⟨?_, view, reason, exactView, checked, rendered⟩
        rintro ⟨_, ⟨t, ht, decls, _⟩, w, hw, body⟩
        cases t.unique ht exactView
        cases w.unique hw exactView
        obtain ⟨_, good⟩ := (checkProgramWith_iff .runtime _).2 ⟨decls, body⟩
        rw [checked] at good
        contradiction

/-- The bridge can fail structurally before checking. Every language refusal is
rendered from the same traversal and canonical view. -/
def admitInput {language : CoreLanguage} (input : CoreInput language) :
    Except AdmissionFailure (InputBatch input) :=
  match decoded : input.decode with
  | .error r => .error (.fragment r)
  | .ok view =>
    match admitView view with
    | .ok batch => .ok ⟨view, (input.decode_iff _).mp decoded, batch⟩
    | .error reason =>
      match view.render reason with
      | some diagnostic => .error (.refused diagnostic)
      | none => .error (.missingLocation reason)

theorem admitInput_refused {language} {input : CoreInput language} {failure}
    (ran : admitInput input = .error (.refused failure)) : input.CheckerRefuses failure := by
  unfold admitInput at ran
  split at ran
  · cases ran
  · rename_i view decoded
    have exactView := (input.decode_iff view).mp decoded
    split at ran
    · contradiction
    · rename_i reason rejected
      split at ran
      · rename_i diagnostic rendered
        cases ran
        have checked : checkProgram view.program = .error reason := by
          rw [admitView_eq] at rejected
          unfold admitProgram admitProgramAs at rejected
          split at rejected
          · contradiction
          · cases rejected
            simpa [checkProgram] using (checkProgramIndexed_eq .static view.program).symm.trans ‹_›
        refine ⟨?_, view, reason, exactView, checked, rendered⟩
        rintro ⟨_, other, represents, accepted⟩
        cases view.unique exactView represents
        obtain ⟨_, ok⟩ := (checkProgram_iff _).mpr accepted
        rw [checked] at ok
        contradiction
      · cases ran

/-- The approved or independently typed program supplies precisely these validated
nominal declarations to Exec and the lowerings. -/
theorem declarationsOfTyped {language} {i : CoreInput language} (typed : i.StaticallyTyped) :
    DeclsOk (List.map Prod.snd i.machineProgram.declarations) := by
  obtain ⟨v, ⟨_, eq, code⟩, decls, _⟩ := typed
  cases eq
  simp only [CoreInput.machineProgram, code, Payload.execution]
  cases v <;> exact decls

/-- Materialize the ordered origin table once for an evidence batch. Each
selected position then indexes the same table. -/
private def originLookup (view : AdmissionView) : Nat → Option Origin :=
  let located := view.located
  let last := located.bindings.length
  let ending := located.endingOrigin.2
  let origins := located.bindingOrigins.toArray
  fun position => if position = last then some ending else origins[position]?.map Prod.snd

private theorem originLookup_eq (view : AdmissionView) (position : Nat) :
    originLookup view position = view.originAt position := by
  simp [originLookup, AdmissionView.originAt]

private inductive OperationOrder {α : Type} : Nat → List (SiteId × α) → Prop where
  | nil (i : Nat) : OperationOrder i []
  | cons {i : Nat} {op : α} {ops : List (SiteId × α)} :
      OperationOrder (i + 1) ops → OperationOrder i ((⟨i⟩, op) :: ops)

private theorem OperationOrder.map {α β : Type} (f : SiteId × α → SiteId × β)
    (keepsSite : ∀ row, (f row).1 = row.1) {start : Nat} {ops : List (SiteId × α)}
    (ordered : OperationOrder start ops) : OperationOrder start (ops.map f) := by
  induction ordered with
  | nil => exact .nil _
  | @cons i op rest _ ih =>
    simp only [List.map_cons]
    rcases h : f (⟨i⟩, op) with ⟨site, mapped⟩
    have eq := keepsSite (⟨i⟩, op)
    rw [h] at eq
    change site = ⟨i⟩ at eq
    cases eq
    exact .cons ih

private theorem OperationOrder.lookup {α : Type} {start : Nat} {ops : List (SiteId × α)}
    (ordered : OperationOrder start ops) (query : SiteId) (afterStart : start ≤ query.id) :
    Core.AList.lookup ops query = (ops[query.id - start]?).map Prod.snd := by
  induction ordered with
  | nil => rfl
  | @cons i op rest _ ih =>
    by_cases start : query.id = i
    · have eq : query = ⟨i⟩ := by cases query; cases start; rfl
      subst query
      simp [Core.AList.lookup]
    · have neq : (⟨i⟩ : SiteId) ≠ query := fun eq => start (congrArg SiteId.id eq.symm)
      have pos : query.id - i = (query.id - (i + 1)) + 1 := by omega
      simp only [Core.AList.lookup, neq, ↓reduceIte, pos, List.getElem?_cons_succ]
      exact ih (by omega)

private theorem machineBody_operationOrder {slice owners decls fresh} (ending : StraightEnd)
    (rows : List LocatedStraightBinding) (start : Nat) :
    OperationOrder start (stmtOperations (StraightProgram.machineBody (slice := slice)
      (owners := owners) (decls := decls) fresh
      (ending.machine (slice := slice) (owners := owners) (decls := decls) ⟨start + rows.length⟩) rows start)) := by
  induction rows generalizing start with
  | nil => cases ending <;> exact .cons (.nil _)
  | cons row rest ih =>
    simp only [StraightProgram.machineBody, stmtOperations, List.singleton_append]
    apply OperationOrder.cons
    simpa only [List.length_cons, Nat.add_assoc, Nat.add_comm rest.length 1] using ih (start + 1)

private theorem view_operationOrder (view : AdmissionView) :
    OperationOrder 0 view.execution.operations := by
  have order := machineBody_operationOrder (slice := view.slice) (owners := view.execution.ownership)
    (decls := view.execution.declarations) (fresh := view.located.freshBase)
    view.located.ending view.located.bindings 0
  unfold MachineProgram.operations AdmissionView.execution
  simp only [List.flatMap_cons, List.flatMap_nil, List.append_nil]
  apply OperationOrder.map
  · intro row
    rfl
  · have endSite : view.located.endingOrigin.1 = ⟨view.located.bindings.length⟩ := rfl
    unfold AdmissionView.execution at order
    simpa only [Nat.zero_add, endSite] using order

/-- The represented early fragment produces consecutive operation sites in
machine-body order. Evidence encoding can index that table directly. -/
private def operationLookup {language} (input : CoreInput language) :
    SiteId → Option (CoreOperation language.operands) :=
  let operations := input.machineProgram.operations.toArray
  fun site => operations[site.id]?.map Prod.snd

private theorem operationLookup_eq {language} {input : CoreInput language} {view : AdmissionView}
    (represented : view.Represents input) (site : SiteId) :
    operationLookup input site = Core.AList.lookup input.machineProgram.operations site := by
  obtain ⟨_, eq, payload⟩ := represented
  cases eq
  unfold operationLookup CoreInput.machineProgram
  rw [payload]
  simp only [Payload.execution, List.getElem?_toArray]
  exact ((view_operationOrder view).lookup site (Nat.zero_le _)).symm

section
variable {α β : Type}

private theorem workBind_result (first : WorkM α) (next : α → WorkM β) :
    (WorkM.bind first next).result = (next first.result).result := rfl

private theorem workBind_cost (first : WorkM α) (next : α → WorkM β) :
    (first >>= next).cost = first.cost + (next first.result).cost := rfl

private theorem workPure_result (value : α) :
    (pure value : WorkM α).result = value := rfl

private theorem workPure_cost (value : α) :
    (pure value : WorkM α).cost = 0 := rfl

end

/-- Visit an evidence selection once, charge the row callback through bind,
and reverse the emitted rows once on success. -/
private def emitSelectionWork {α β : Type} (emit : α → WorkM (Option β)) :
    List α → List β → WorkM (Option (List β))
  | [], acc => do
    let rows ← WorkM.reverse acc
    return some rows
  | item :: rest, acc => do
    WorkM.charge 1
    match ← emit item with
    | none => return none
    | some value => emitSelectionWork emit rest (value :: acc)

private theorem emitSelectionWork_result {α β : Type} (emit : α → WorkM (Option β))
    (items : List α) (acc : List β) :
    (emitSelectionWork emit items acc).result =
      (items.mapM (fun item => (emit item).result)).map (acc.reverse ++ ·) := by
  induction items generalizing acc with
  | nil =>
    simp only [emitSelectionWork, Bind.bind, workBind_result, workPure_result, WorkM.reverse_result]
    simp [Option.map]
  | cons item rest ih =>
    simp only [emitSelectionWork, workBind_result, List.mapM_cons, Bind.bind, Option.bind]
    cases h : (emit item).result with
    | none => rfl
    | some row =>
      rw [ih]
      cases rest.mapM (fun item => (emit item).result) <;>
        simp [Option.map, List.reverse_cons, List.append_assoc]

private theorem emitSelectionWork_cost {α β : Type} (emit : α → WorkM (Option β))
    (items : List α) (acc : List β) (allowance : Nat)
    (fits : ∀ item ∈ items, (emit item).cost ≤ allowance) :
    (emitSelectionWork emit items acc).cost ≤ acc.length + items.length * (allowance + 2) := by
  induction items generalizing acc with
  | nil =>
    simp [emitSelectionWork, workBind_cost, workPure_cost]
  | cons item rest ih =>
    have budget := fits item List.mem_cons_self
    simp only [emitSelectionWork, workBind_cost, WorkM.charge_cost,
      List.length_cons, Nat.add_mul, Nat.one_mul]
    split
    · simp only [workPure_cost]
      omega
    · rename_i row _
      have bound := ih (row :: acc) (fun candidate included => fits candidate
        (List.mem_cons_of_mem _ included))
      simp only [List.length_cons] at bound
      omega

private def emitSelectionWithWork {α β : Type} (emit : α → Option β × Nat)
    (items : List α) (acc : List β) (work : Nat) : Option (List β) × Nat :=
  let rows := emitSelectionWork (fun item => WorkM.account (emit item)) items acc
  (rows.result, work + rows.cost)

private theorem emitRows_result {α β : Type} (emit : α → Option β × Nat)
    (items : List α) (acc : List β) (work : Nat) :
    (emitSelectionWithWork emit items acc work).1 =
      (items.mapM (fun item => (emit item).1)).map (acc.reverse ++ ·) := by
  simp only [emitSelectionWithWork, emitSelectionWork_result, WorkM.account_result]

private theorem emitRows_work {α β : Type} (emit : α → Option β × Nat)
    (items : List α) (work allowance : Nat)
    (fits : ∀ item ∈ items, (emit item).2 ≤ allowance) :
    (emitSelectionWithWork emit items [] work).2 ≤ work + items.length * (allowance + 2) := by
  have cost := emitSelectionWork_cost (fun item => WorkM.account (emit item)) items [] allowance fits
  simpa [emitSelectionWithWork] using Nat.add_le_add_left cost work

private def rowFromConditions {language : CoreLanguage} (origin : Origin)
    (conditions : List (SafetyCondition language.operands.Ty)) :
    Option (SiteId × List (StageInterface.Discharge language)) := do
  let condition ← conditions.head?
  if !conditions.tail.isEmpty || condition.trap != .overflow then none else
  return (origin.operation, [⟨origin.operation, origin.evidenceKey,
    ⟨origin.operation, .safety, condition.discriminator⟩, condition.trap, condition.operands⟩])

private theorem rowFromConditions_eq {language : CoreLanguage} (origin : Origin)
    (conditions : List (SafetyCondition language.operands.Ty)) :
    rowFromConditions (language := language) origin conditions = (do
      let [condition] := conditions | none
      if condition.trap != .overflow then none else
      return (origin.operation, [⟨origin.operation, origin.evidenceKey,
        ⟨origin.operation, .safety, condition.discriminator⟩, condition.trap, condition.operands⟩])) := by
  cases conditions with
  | nil => rfl
  | cons condition rest => cases rest <;> rfl

private def dischargeRow {language : CoreLanguage}
    (safety : CoreOperation language.operands → List (SafetyCondition language.operands.Ty))
    (findOrigin : Nat → Option Origin)
    (findOperation : SiteId → Option (CoreOperation language.operands)) (d : Discharge) :
    Option (SiteId × List (StageInterface.Discharge language)) := do
  let origin ← findOrigin d.position
  let op ← findOperation origin.operation
  rowFromConditions origin (safety op)

/-- Encode rows from an already authorized selection of the issuer's evidence. -/
def InputBatch.emitRowsWithWork {language} {input : CoreInput language} (checked : InputBatch input)
    (selected : List Discharge) : Option (StageInterface.Discharges language) × Nat :=
  emitSelectionWithWork (fun item =>
    (dischargeRow language.safety (originLookup checked.view) (operationLookup input) item, 0))
    selected [] 0

/-- Bounds visits and output reversal for both outcomes of emission after
constructing the operation and origin tables. -/
theorem InputBatch.emitRows_work_le {language} {input : CoreInput language}
    (checked : InputBatch input) (selected : List Discharge) :
    (checked.emitRowsWithWork selected).2 ≤ 2 * selected.length := by
  unfold InputBatch.emitRowsWithWork
  exact Nat.le_trans (emitRows_work _ selected 0 0 (by simp)) (by simp [Nat.mul_comm])

private def InputBatch.encodeRows {language} {input : CoreInput language} (checked : InputBatch input)
    (selected : List Discharge) : Option (StageInterface.Discharges language) :=
  (checked.emitRowsWithWork selected).1

/-- A caller-supplied selection must be an ordered subset of the issuer's batch. -/
def InputBatch.encode {language} {input : CoreInput language} (checked : InputBatch input)
    (selected : List Discharge) : Option (StageInterface.Discharges language) :=
  if !checked.batch.validates selected then none else checked.encodeRows selected

theorem InputBatch.encode_eq {language} {input : CoreInput language} (checked : InputBatch input)
    (selected : List Discharge) :
    checked.encode selected = (do
      if !checked.batch.validates selected then none else
      let operations := input.machineProgram.operations
      selected.mapM fun d => do
        let origin ← checked.view.originAt d.position
        let op ← Core.AList.lookup operations origin.operation
        let [condition] := language.safety op | none
        if condition.trap != .overflow then none else
        return (origin.operation, [⟨origin.operation, origin.evidenceKey,
          ⟨origin.operation, .safety, condition.discriminator⟩, condition.trap, condition.operands⟩])) := by
  simp only [encode, encodeRows, InputBatch.emitRowsWithWork, emitRows_result, List.reverse_nil,
    List.nil_append, Option.map_id_apply']
  split
  · rfl
  · congr 1
    funext discharge
    simp only [dischargeRow, rowFromConditions_eq, originLookup_eq, operationLookup_eq checked.represents]

/-- The checked entry emits the very batch returned by admission. Its producer
equality already authorizes every row, so it need not compare the batch against
itself, including the context in each discharge. -/
def InputBatch.encodeIssued {language} {input : CoreInput language} (checked : InputBatch input) :
    Option (StageInterface.Discharges language) :=
  checked.encodeRows checked.batch.discharges

theorem InputBatch.encodeIssued_eq_encode {language} {input : CoreInput language}
    (checked : InputBatch input) :
    checked.encodeIssued = checked.encode checked.batch.discharges := by
  have valid := (checked.batch.validates_iff _).2 (List.Sublist.refl _)
  simp [encodeIssued, encode, valid]

private def coreTableAt {α : Type} (table : Array α) (position : Nat) : Option α :=
  table[position]?

private def knownDischargeRowWithWork (view : AdmissionView) (origins : Array (SiteId × Origin))
    (safety : Array (SiteId × List (SafetyCondition earlyOperands.Ty)))
    (position : Nat) : WorkM (Option (SiteId × List (StageInterface.Discharge (sliceLanguage view.slice)))) :=
  (WorkM.charge 4).bind fun _ =>
    pure (do
      let (_, origin) ← coreTableAt origins position
      let (_, conditions) ← coreTableAt safety origin.operation.id
      rowFromConditions origin conditions)

private theorem knownDischargeRowWithWork_result (view : AdmissionView)
    (origins : Array (SiteId × Origin)) (d : Discharge) :
    (knownDischargeRowWithWork view origins view.operationSafetyWithWork.result d.position).result =
      dischargeRow (language := sliceLanguage view.slice) earlySafety
        (fun position => (coreTableAt origins position).map Prod.snd)
        (fun site => (coreTableAt view.execution.operations.toArray site.id).map Prod.snd) d := by
  simp only [knownDischargeRowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure,
    dischargeRow, Bind.bind, Option.bind]
  cases found : coreTableAt origins d.position with
  | none => rfl
  | some pair =>
    obtain ⟨site, origin⟩ := pair
    simp only [Option.map_some]
    have same := view.operationSafetyWithWork_result origin.operation.id
    change (coreTableAt view.operationSafetyWithWork.result origin.operation.id).map Prod.snd =
      (coreTableAt view.execution.operations.toArray origin.operation.id).map
        (fun row => earlySafety row.2) at same
    cases measured : coreTableAt view.operationSafetyWithWork.result origin.operation.id <;>
      cases reference : coreTableAt view.execution.operations.toArray origin.operation.id <;>
      simp_all

private def emitKnownRowsWithWork (view : AdmissionView) (selected : List Nat) :
    WorkM (Option (StageInterface.Discharges (sliceLanguage view.slice))) :=
  WorkM.bind view.originTableWithWork fun origins =>
    WorkM.bind view.operationSafetyWithWork fun safety =>
      WorkM.bind (WorkM.charge 1) fun _ =>
        emitSelectionWork (knownDischargeRowWithWork view origins safety) selected []

private theorem emitKnownRowsWithWork_budget (view : AdmissionView) (selected : List Nat) :
    (emitKnownRowsWithWork view selected).cost ≤
      94 * view.located.bindings.length + 16 * view.workSize + 6 * selected.length + 81 := by
  have origin := view.originTableWithWork_budget
  have operation := view.operationSafetyWithWork_bound
  have rows := emitSelectionWork_cost
    (knownDischargeRowWithWork view view.originTableWithWork.result view.operationSafetyWithWork.result)
    selected [] 4 (fun _ _ => Nat.le_refl 4)
  simp only [List.length_nil, Nat.zero_add] at rows
  simp only [emitKnownRowsWithWork, WorkM.bind, WorkM.charge]
  omega

private def emitInputRowsWithWork {language} (input : CoreInput language) (selected : List Nat) :
    WorkM (Option (StageInterface.Discharges language)) :=
  match input.payload with
  | .integrated _ => WorkM.bind (WorkM.charge 1) fun _ => pure none
  | .straightLine view eq =>
    WorkM.bind (emitKnownRowsWithWork view selected) fun rows => pure (eq.symm ▸ rows)

private theorem emitInputRowsWithWork_result {language} {input : CoreInput language} {view : AdmissionView}
    (represented : view.Represents input) (selected : List Discharge) :
    (emitInputRowsWithWork input (selected.map Discharge.position)).result =
      (emitSelectionWithWork (fun item =>
        (dischargeRow language.safety (originLookup view) (operationLookup input) item, 0))
        selected [] 0).1 := by
  obtain ⟨_, eq, payload⟩ := represented
  cases eq
  have operationEq : operationLookup input =
      (fun site => (view.execution.operations.toArray[site.id]?).map Prod.snd) := by
    funext site
    unfold operationLookup CoreInput.machineProgram
    rw [payload]
    rfl
  have originEq : originLookup view =
      (fun position => (view.originTableWithWork.result[position]?).map Prod.snd) := by
    funext position
    rw [originLookup_eq, view.originTableWithWork_result]
  unfold emitInputRowsWithWork
  rw [payload, operationEq, originEq]
  simp only [emitKnownRowsWithWork, workBind_result, workPure_result, emitSelectionWork_result,
    emitRows_result, List.mapM_map, Function.comp_def, knownDischargeRowWithWork_result]
  rfl

private theorem emitIssuedPositions_result {language} {input : CoreInput language}
    (checked : InputBatch input) :
    (emitInputRowsWithWork input (checked.batch.discharges.map Discharge.position)).result =
      checked.encodeIssued :=
  emitInputRowsWithWork_result checked.represents checked.batch.discharges

private theorem emitInputRowsWithWork_budget {language} {input : CoreInput language} {view : AdmissionView}
    (represented : view.Represents input) (selected : List Nat) :
    (emitInputRowsWithWork input selected).cost ≤
      94 * view.located.bindings.length + 16 * view.workSize + 6 * selected.length + 81 := by
  obtain ⟨_, eq, payload⟩ := represented
  cases eq
  unfold emitInputRowsWithWork
  rw [payload]
  simpa only [WorkM.bind, workPure_cost, Nat.add_zero] using emitKnownRowsWithWork_budget view selected

/-- Executable checked entry for the early fragment. The result distinguishes a
language refusal from missing bridge support or failure to encode issued evidence. -/
private def checkInputReference {language} (input : CoreInput language) :
    Except AdmissionFailure (StageInterface.Discharges language) := do
  let batch ← admitInput input
  let some evidence := batch.encodeIssued | throw .unmappedEvidence
  return evidence

private theorem packBatch_positions (program : Program) (result : Except Refusal (List Discharge))
    (same : result = checkProgramIndexed .static program) :
    (packBatch program result same).map (fun batch => batch.discharges.map Discharge.position) =
      result.map (List.map Discharge.position) := by
  cases result <;> rfl

private theorem admitView_positions (view : AdmissionView) (packed : PackedBody view.located) :
    (view.checkPositionsWithWork .static packed).result =
      (admitView view).map (fun batch => batch.discharges.map Discharge.position) := by
  simp only [admitView, admitViewWithWork, packBatch_positions, AdmissionView.checkIndexedWithWork_result,
    AdmissionView.checkPositionsWithWork_result]

private def admitPositionsWithWork {language} (input : CoreInput language) :
    WorkM (Except AdmissionFailure (List Nat)) :=
  WorkM.bind (WorkM.charge 2) fun _ =>
    match input.decodePacked with
    | .error refusal => pure (.error (.fragment refusal))
    | .ok ⟨view, packed⟩ =>
      WorkM.bind (view.checkPositionsWithWork .static packed) fun admitted =>
        match admitted with
        | .error refusal =>
          WorkM.bind (view.renderWithWork refusal) fun rendered =>
            pure (match rendered with
              | some cause => .error (.refused cause)
              | none => .error (.missingLocation refusal))
        | .ok positions => pure (.ok positions)

private theorem admitPositionsWithWork_result {language} (input : CoreInput language) :
    (admitPositionsWithWork input).result =
      (admitInput input).map (fun issued => issued.batch.discharges.map Discharge.position) := by
  unfold admitInput
  split
  · rename_i refusal decoded
    have projection := input.decodePacked_projection
    cases tagged : input.decodePacked with
    | error actual =>
      rw [tagged, decoded] at projection
      cases projection
      simp [admitPositionsWithWork, tagged, WorkM.bind, WorkM.charge, WorkM.pure, Pure.pure, Except.map]
    | ok carrier =>
      rw [tagged, decoded] at projection
      contradiction
  · rename_i view decoded
    have projection := input.decodePacked_projection
    cases tagged : input.decodePacked with
    | error actual =>
      rw [tagged, decoded] at projection
      contradiction
    | ok carrier =>
      obtain ⟨actual, packed⟩ := carrier
      rw [tagged, decoded] at projection
      have same : actual = view := Except.ok.inj projection
      subst actual
      simp only [admitPositionsWithWork, tagged, WorkM.bind, WorkM.charge, admitView_positions]
      cases admitView view with
      | ok batch => rfl
      | error refusal =>
        simp only [Except.map, AdmissionView.render]
        cases (view.renderWithWork refusal).result <;> rfl

def checkInputWithWork {language} (input : CoreInput language) :
    WorkM (Except AdmissionFailure (StageInterface.Discharges language)) :=
  WorkM.bind (admitPositionsWithWork input) fun admitted =>
    match admitted with
    | .error refusal => pure (.error refusal)
    | .ok positions =>
      WorkM.bind (emitInputRowsWithWork input positions) fun emitted =>
        pure (match emitted with
          | some rows => .ok rows
          | none => .error .unmappedEvidence)

private theorem checkInputWithWork_eq_reference {language} (input : CoreInput language) :
    (checkInputWithWork input).result = checkInputReference input := by
  dsimp only [checkInputWithWork, WorkM.bind, WorkM.account, Pure.pure, WorkM.pure,
    checkInputReference, Bind.bind, Except.bind]
  rw [admitPositionsWithWork_result]
  cases admitInput input with
  | error => rfl
  | ok batch =>
    simp only [Except.map, emitIssuedPositions_result]
    cases batch.encodeIssued <;> rfl

/-- Executable checked entry for the early fragment. -/
def checkInput {language} (input : CoreInput language) :
    Except AdmissionFailure (StageInterface.Discharges language) :=
  (checkInputWithWork input).finish

theorem checkInput_eq {language} (input : CoreInput language) :
    checkInput input = (do
      let batch ← admitInput input
      let some evidence := batch.encodeIssued | throw .unmappedEvidence
      return evidence) :=
  checkInputWithWork_eq_reference input

def _root_.ConcreteSpec.StageInterface.CoreInput.admissionWorkSize {language} (input : CoreInput language) : Nat :=
  match input.payload with
  | .integrated _ => 65
  | .straightLine view _ => view.workSize

end ConcreteSpec.Admission

namespace ConcreteSpec.StageInterface

def staticEntryBudget (size : Nat) : Nat :=
  admissionWorkBudget size + 9 * size + 16

theorem staticEntryBudget_closed (size : Nat) :
    staticEntryBudget size = 106256 * size + 586 := by
  rw [staticEntryBudget, admissionWorkBudget_closed]
  omega

theorem CoreInput.checkStaticWithWork_bound {language} (input : CoreInput language) :
    input.checkStaticWithWork.cost ≤ staticEntryBudget input.admissionWorkSize := by
  dsimp only [checkStaticWithWork, staticEntryBudget, WorkM.bind, WorkM.charge, WorkM.account,
    Pure.pure, WorkM.pure]
  cases tagged : input.decodePacked with
  | error => simp only; omega
  | ok carrier =>
    obtain ⟨view, packed⟩ := carrier
    have decoded : input.decode = .ok view := by simp [← input.decodePacked_projection, tagged, Except.map]
    obtain ⟨_, _, payload⟩ := (input.decode_iff view).mp decoded
    have size : input.admissionWorkSize = view.workSize := by
      simp [CoreInput.admissionWorkSize, payload]
    have check := view.checkPositionsWithWork_bound .runtime packed
    have counts := view.workSize_cardinalities
    rw [size]
    simp only
    split
    · change 2 + ((view.checkPositionsWithWork .runtime packed).cost + 0) ≤ _
      omega
    · rename_i refusal failed
      have render := view.render_work_le refusal
      have width := view.destinationWidths_le_workSize
      change 2 + ((view.checkPositionsWithWork .runtime packed).cost + ((view.renderWithWork refusal).cost + 0)) ≤ _
      omega

end ConcreteSpec.StageInterface

namespace ConcreteSpec.Admission
open StageInterface
open Core (SiteId)

private theorem admissionWorkSize_eq {language} {input : CoreInput language} {view : AdmissionView}
    (represented : view.Represents input) :
    input.admissionWorkSize = view.workSize := by
  obtain ⟨_, _, payload⟩ := represented
  simp [CoreInput.admissionWorkSize, payload]

def checkedEntryBudget (size : Nat) : Nat :=
  admissionWorkBudget size + 116 * size + 83

theorem checkedEntryBudget_closed (size : Nat) :
    checkedEntryBudget size = 106363 * size + 653 := by
  rw [checkedEntryBudget, admissionWorkBudget_closed]
  omega

private theorem admitPositionsWithWork_budget {language} (input : CoreInput language) :
    (admitPositionsWithWork input).cost ≤ admissionWorkBudget input.admissionWorkSize + 9 * input.admissionWorkSize + 16 := by
  dsimp only [admitPositionsWithWork, WorkM.bind, WorkM.charge, WorkM.account,
    Pure.pure, WorkM.pure]
  split
  · change 2 ≤ _
    omega
  · rename_i view packed tagged
    have decoded : input.decode = .ok view := by simp [← input.decodePacked_projection, tagged, Except.map]
    have size := admissionWorkSize_eq ((input.decode_iff view).mp decoded)
    have scan := view.checkPositionsWithWork_bound .static packed
    have cardinalities := view.workSize_cardinalities
    rw [size]
    simp only
    split
    · rename_i refusal refused
      have render := view.render_work_le refusal
      have width := view.destinationWidths_le_workSize
      change 2 + ((view.checkPositionsWithWork .static packed).cost + ((view.renderWithWork refusal).cost + 0)) ≤ _
      omega
    · change 2 + ((view.checkPositionsWithWork .static packed).cost + 0) ≤ _
      omega

private theorem admitPositionsWithWork_success {language} {input : CoreInput language}
    {positions : List Nat} (ran : (admitPositionsWithWork input).result = .ok positions) :
    ∃ view : AdmissionView, view.Represents input ∧ positions.length ≤ view.located.bindings.length ∧
      (admitPositionsWithWork input).cost ≤ admissionWorkBudget input.admissionWorkSize + 2 := by
  dsimp only [admitPositionsWithWork, WorkM.bind, WorkM.charge, WorkM.account,
    Pure.pure, WorkM.pure] at ran
  split at ran
  · contradiction
  · rename_i view packed tagged
    have decoded : input.decode = .ok view := by simp [← input.decodePacked_projection, tagged, Except.map]
    have represented := (input.decode_iff view).mp decoded
    have size := admissionWorkSize_eq represented
    simp only at ran
    split at ran
    · split at ran <;> contradiction
    · rename_i evidence issued
      cases ran
      refine ⟨view, represented, view.checkPositionsWithWork_count .static packed issued, ?_⟩
      dsimp only [admitPositionsWithWork, WorkM.bind, WorkM.charge, WorkM.account,
        Pure.pure, WorkM.pure]
      rw [tagged]
      simp only [issued]
      change 2 + ((view.checkPositionsWithWork .static packed).cost + 0) ≤ _
      have check := view.checkPositionsWithWork_bound .static packed
      rw [size]
      omega

theorem checkInputWithWork_bound {language} (input : CoreInput language) :
    (checkInputWithWork input).cost ≤ checkedEntryBudget input.admissionWorkSize := by
  dsimp only [checkInputWithWork, checkedEntryBudget, WorkM.bind, WorkM.account,
    Pure.pure, WorkM.pure]
  split
  · have bound := admitPositionsWithWork_budget input
    simp only
    omega
  · rename_i positions issued
    obtain ⟨view, represented, count, admitted⟩ := admitPositionsWithWork_success issued
    have encoded := emitInputRowsWithWork_budget represented positions
    have size := admissionWorkSize_eq represented
    have card := view.workSize_cardinalities
    have bindings : view.located.bindings.length ≤ input.admissionWorkSize := by omega
    rw [← size] at encoded
    simp only
    omega

theorem checkInput_of_checkProgram_error {language} {input : CoreInput language}
    {view : AdmissionView} {reason : Refusal} {cause : RefusalCause}
    (hdec : input.decode = .ok view)
    (hchk : checkProgram view.program = .error reason)
    (hren : view.render reason = some cause) :
    checkInput input = .error (.refused cause) := by
  have hadmit : admitInput input = .error (.refused cause) := by
    unfold admitInput
    split
    · rename_i heq; rw [hdec] at heq; cases heq
    · rename_i v heq
      rw [hdec] at heq
      cases heq
      split
      · rename_i _ hok
        rw [admitView_eq] at hok
        unfold admitProgram admitProgramAs at hok
        split at hok
        · rename_i hok'; rw [checkProgramIndexed_eq, ← checkProgram.eq_1, hchk] at hok'; cases hok'
        · cases hok
      · rename_i r herr
        have hr : r = reason := by
          rw [admitView_eq] at herr
          unfold admitProgram admitProgramAs at herr
          split at herr
          · cases herr
          · rename_i herr'; rw [checkProgramIndexed_eq, ← checkProgram.eq_1, hchk] at herr'; cases herr'; cases herr; rfl
        subst hr
        simp [hren]
  simp [checkInput_eq, hadmit, Bind.bind, Except.bind]

/-- Left-to-right source-order refusal theorem across both Core routes: when a
prepared Slice 0 program contains an out-of-range `u8` literal and `(n, span)`
is the earliest such literal in source order (with arbitrary nesting on either
side of `+`), `CoreInput.checkStatic` refuses `Slice0Rules.LiteralTyped@1` at
`span`, and `checkInput` either produces that exact same refusal or stops even
earlier at an overflowing addition (`Slice0Rules.AdditionFits@1`) strictly
preceding `(n, span)`. -/
theorem checkInput_and_checkStatic_first_bad_literal
    (project : Core.SourcePathSpan.Project) (ast : Surface0.Program)
    (purpose : SurfacePreparation.Purpose) {p : EarlyProgram} {n : Nat} {span : Surface0.Span}
    (prepared : SurfacePreparation.prepareSurface0 ast purpose = .ok p)
    (firstBad : (SurfacePreparation.programLiterals ast).find?
      (fun lit => !IntTy.u8.inRange lit.1) = some (n, span)) :
    let input : CoreInput (sliceLanguage slice0) := CoreInput.ofPrepared project (.zero p) rfl
    ∃ causeStatic,
      input.checkStatic = .error (.refused causeStatic) ∧
      causeStatic.rule = ⟨``Core.Slice0Rules.LiteralTyped, 1⟩ ∧
      causeStatic.primary = surfaceFileSpan span ∧
      (checkInput input = .error (.refused causeStatic) ∨
        ∃ j < p.bindings.length, ∃ causeOverflow,
          checkInput input = .error (.refused causeOverflow) ∧
          causeOverflow.rule = ⟨``Core.Slice0Rules.AdditionFits, 1⟩ ∧
          ((p.bindings.take (j + 1)).flatMap LocatedBinding.literals).find?
            (fun lit => !IntTy.u8.inRange lit.1) = none) := by
  intro input
  obtain ⟨reason, hrun, hren, hrule, hstatic⟩ :=
    SurfacePreparation.prepareSurface0_checkProgramWith_first_bad_literal ast purpose prepared firstBad
  let causeStatic : RefusalCause := .core .slice0 (surfaceFileSpan span) [] reason
  have hdec : input.decode = .ok (.zero p) := by
    exact CoreInput.ofPrepared_decode project (.zero p) rfl
  have hcheckStatic : input.checkStatic = .error (.refused causeStatic) := by
    simp [causeStatic, CoreInput.checkStatic_eq, hdec, hrun,
      AdmissionView.failure, hren, Except.mapError, Bind.bind, Except.bind]
  refine ⟨causeStatic, hcheckStatic, hrule, rfl, ?_⟩
  rcases hstatic with hsame | ⟨j, hj, hov, hprefix⟩
  · left
    exact checkInput_of_checkProgram_error hdec hsame hren
  · right
    obtain ⟨b, hb⟩ : ∃ b, p.bindings[j]? = some b := ⟨_, List.getElem?_eq_getElem hj⟩
    let causeOverflow : RefusalCause :=
      .core .slice0 (surfaceFileSpan b.operationSpan) [] (.atPosition j .operation .additionOverflowUnproven)
    have hrenOv : (AdmissionView.zero p).render (.atPosition j .operation .additionOverflowUnproven) =
        some causeOverflow := by
      have hsel : primaryOccurrence (.atPosition j .operation .additionOverflowUnproven) =
          .operation j := rfl
      have hlen : (AdmissionView.zero p).located.bindings.length = p.bindings.length := List.length_map _
      have hget : (AdmissionView.zero p).located.bindings[j]?.map (·.operationSpan) = some b.operationSpan := by
        change ((p.bindings.map fun b => (⟨.slice0 b.statement, b.operationSpan, b.declarationSpan,
          b.readSpans.map Prod.snd, b.name, none⟩ : LocatedStraightBinding))[j]?).map (·.operationSpan) = _
        rw [List.getElem?_map, hb]; rfl
      have hlocate : (AdmissionView.zero p).located.locate (.operation j) = some b.operationSpan := by
        rw [StraightProgram.locate, ite_eq_right (by rw [hlen]; exact Nat.ne_of_lt hj), hget]
      have hrel : relatedOccurrences (.atPosition j .operation .additionOverflowUnproven) = [] := rfl
      simp only [AdmissionView.render_eq, hsel, hlocate, hrel]
      rfl
    exact ⟨j, hj, causeOverflow, checkInput_of_checkProgram_error hdec hov hrenOv, rfl, hprefix⟩

/-- Whenever `checkInput` refuses a prepared Slice 0 program under
`Slice0Rules.LiteralTyped@1`, it cites the earliest out-of-range literal in
source order and agrees verbatim with `CoreInput.checkStatic`. -/
theorem checkInput_literalTyped_agrees_with_checkStatic
    (project : Core.SourcePathSpan.Project) (ast : Surface0.Program)
    (purpose : SurfacePreparation.Purpose) {p : EarlyProgram} {n : Nat} {span : Surface0.Span}
    {cause : RefusalCause}
    (prepared : SurfacePreparation.prepareSurface0 ast purpose = .ok p)
    (firstBad : (SurfacePreparation.programLiterals ast).find?
      (fun lit => !IntTy.u8.inRange lit.1) = some (n, span))
    (checked : checkInput (CoreInput.ofPrepared project (.zero p) rfl :
      CoreInput (sliceLanguage slice0)) = .error (.refused cause))
    (isLit : cause.rule = ⟨``Core.Slice0Rules.LiteralTyped, 1⟩) :
    cause.primary = surfaceFileSpan span ∧
    (CoreInput.ofPrepared project (.zero p) rfl : CoreInput (sliceLanguage slice0)).checkStatic =
      .error (.refused cause) := by
  obtain ⟨causeStatic, hstatic, _, hprim, hcases⟩ :=
    checkInput_and_checkStatic_first_bad_literal project ast purpose prepared firstBad
  rcases hcases with hsame | ⟨_, _, causeOv, hov, hruleOv, _⟩
  · rw [checked] at hsame
    cases hsame
    exact ⟨hprim, hstatic⟩
  · rw [checked] at hov
    cases hov
    rw [isLit] at hruleOv
    exact absurd hruleOv (by decide)

/-- Fix c's remaining simulation obligation transports the issued straight-line
facts to every matching reachable Exec configuration of this same input. -/
def DischargeTransfer : Prop :=
  ∀ {slice} (input : CoreInput (sliceLanguage slice)) (batch : InputBatch input)
    (selected : List Discharge) (out : StageInterface.Discharges (sliceLanguage slice)),
    input.WF → batch.encode selected = some out → ValidDischarges input out

end ConcreteSpec.Admission

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
