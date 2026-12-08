import ConcreteSpec.Admission.CheckerWork
import ConcreteSpec.Admission
import ConcreteSpec.StageInterface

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
    · simp [CoreInput.checkStatic, h, Except.mapError, Bind.bind, Except.bind]
    · rintro ⟨_, _, v, hv, _⟩
      rw [(input.decode_iff v).2 hv] at h
      contradiction
  | ok v =>
    have represented := (input.decode_iff v).1 h
    cases ran : checkProgramWith .runtime v.program with
    | ok ds =>
      obtain ⟨decls, body⟩ := (checkProgramWith_iff .runtime _).1 ⟨_, ran⟩
      exact ⟨fun _ => ⟨wf, ⟨v, represented, decls, body_staticallyTyped body⟩, v, represented, body⟩,
        fun _ => by simp [CoreInput.checkStatic, h, ran, Except.mapError, Bind.bind, Except.bind, Pure.pure, Except.pure]⟩
    | error reason =>
      constructor
      · simp [CoreInput.checkStatic, h, ran, Except.mapError, Bind.bind, Except.bind]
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
    simp [CoreInput.checkStatic, decoded, Except.mapError, Bind.bind, Except.bind] at ran
  | ok view =>
    have exactView := (input.decode_iff view).mp decoded
    cases checked : checkProgramWith .runtime view.program with
    | ok ds =>
      simp [CoreInput.checkStatic, decoded, checked, Except.mapError, Bind.bind, Except.bind, Pure.pure, Except.pure] at ran
    | error reason =>
      simp only [CoreInput.checkStatic, checkProgramIndexed_eq, decoded, checked, AdmissionView.failure, Except.mapError,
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

/-- Visit an evidence selection once. Reserve one tick for the visit and
one for restoring each emitted row to selection order. -/
private def emitSelectionWithWork {α β : Type} (emit : α → Option β) :
    List α → List β → Nat → Option (List β) × Nat
  | [], acc, work => (some acc.reverse, work)
  | item :: rest, acc, work =>
    match emit item with
    | none => (none, work + 1)
    | some row => emitSelectionWithWork emit rest (row :: acc) (work + 2)

private theorem emitRows_result {α β : Type} (emit : α → Option β)
    (items : List α) (acc : List β) (work : Nat) :
    (emitSelectionWithWork emit items acc work).1 = (items.mapM emit).map (acc.reverse ++ ·) := by
  induction items generalizing acc work with
  | nil => simp [emitSelectionWithWork, Option.map]
  | cons item rest ih =>
    simp only [emitSelectionWithWork, List.mapM_cons, Bind.bind, Option.bind]
    cases h : emit item with
    | none => rfl
    | some row =>
      rw [ih]
      cases rest.mapM emit <;> simp [Option.map, List.reverse_cons, List.append_assoc]

private theorem emitRows_work {α β : Type} (emit : α → Option β)
    (items : List α) (acc : List β) (work : Nat) :
    (emitSelectionWithWork emit items acc work).2 ≤ work + 2 * items.length := by
  induction items generalizing acc work with
  | nil => simp [emitSelectionWithWork]
  | cons item rest ih =>
    simp only [emitSelectionWithWork, List.length_cons]
    split
    · omega
    · rename_i row _
      have bound := ih (row :: acc) (work + 2)
      omega

/-- Encode rows from an already authorized selection of the issuer's evidence. -/
def InputBatch.emitRowsWithWork {language} {input : CoreInput language} (checked : InputBatch input)
    (selected : List Discharge) : Option (StageInterface.Discharges language) × Nat :=
  let originAt := originLookup checked.view
  let operationAt := operationLookup input
  emitSelectionWithWork (fun d => do
    let origin ← originAt d.position
    let op ← operationAt origin.operation
    let [condition] := language.safety op | none
    if condition.trap != .overflow then none else
    return (origin.operation, [⟨origin.operation, origin.evidenceKey,
      ⟨origin.operation, .safety, condition.discriminator⟩, condition.trap, condition.operands⟩])) selected [] 0

/-- Bounds visits and output reversal for both outcomes of emission after
constructing the operation and origin tables. -/
theorem InputBatch.emitRows_work_le {language} {input : CoreInput language}
    (checked : InputBatch input) (selected : List Discharge) :
    (checked.emitRowsWithWork selected).2 ≤ 2 * selected.length := by
  unfold InputBatch.emitRowsWithWork
  exact Nat.le_trans (emitRows_work _ selected [] 0) (by simp)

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
    List.nil_append, Option.map_id_apply', originLookup_eq, operationLookup_eq checked.represents]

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

/-- Executable checked entry for the early fragment. The result distinguishes a
language refusal from missing bridge support or failure to encode issued evidence. -/
def checkInput {language} (input : CoreInput language) :
    Except AdmissionFailure (StageInterface.Discharges language) := do
  let batch ← admitInput input
  let some evidence := batch.encodeIssued | throw .unmappedEvidence
  return evidence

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
  simp [checkInput, hadmit, Bind.bind, Except.bind]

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
    let input : CoreInput (sliceLanguage slice0) := ⟨project, slice0, .straightLine (.zero p) rfl⟩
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
    simp [input, CoreInput.decode, AdmissionView.slice]
  have hcheckStatic : input.checkStatic = .error (.refused causeStatic) := by
    simp [causeStatic, CoreInput.checkStatic, hdec, hrun,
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
    (checked : checkInput (⟨project, slice0, .straightLine (.zero p) rfl⟩ :
      CoreInput (sliceLanguage slice0)) = .error (.refused cause))
    (isLit : cause.rule = ⟨``Core.Slice0Rules.LiteralTyped, 1⟩) :
    cause.primary = surfaceFileSpan span ∧
    (⟨project, slice0, .straightLine (.zero p) rfl⟩ : CoreInput (sliceLanguage slice0)).checkStatic =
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
#guard_msgs (drop info) in #print axioms ConcreteSpec.Admission.InputBatch.emitRowsWithWork._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Admission.InputBatch.emitRowsWithWork._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Admission.checkInput._sparseCasesOn_1.else_eq
