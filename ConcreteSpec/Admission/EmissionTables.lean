import ConcreteSpec.Admission.CheckerWork

namespace ConcreteSpec.StageInterface
open Core (SiteId KeyConstruct FunctionRelativeKey)

private def bindingOrigin (binding : LocatedStraightBinding) (position : Nat) (key : FunctionRelativeKey) :
    SiteId × Origin :=
  earlyOrigin ⟨position⟩ binding.operationSpan earlyEntry key

/-- Carry the ordinal used by stable keys and the position used by the table.
Each visit appends its row directly, in written order. -/
private def bindingOriginsFrom : List LocatedStraightBinding → Nat → Nat →
    Array (SiteId × Origin) → Nat → WorkM (Array (SiteId × Origin))
  | [], _, _, rows, spent => WorkM.bind (WorkM.charge spent) fun _ => pure rows
  | binding :: rest, position, ordinal, rows, spent =>
    let root : KeyConstruct := ⟨.binding, binding.name, []⟩
    let next := if root.countsToward .binding then ordinal + 1 else ordinal
    let row := bindingOrigin binding position ⟨[root.segmentAtOrdinal ordinal]⟩
    bindingOriginsFrom rest (position + 1) next (rows.push row) (spent + 12)

private theorem bindingOriginsFrom_result (items : List LocatedStraightBinding) (position : Nat)
    (preceding : List KeyConstruct) (rows : Array (SiteId × Origin)) (spent : Nat) :
    (bindingOriginsFrom items position (preceding.filter (KeyConstruct.countsToward .binding)).length
      rows spent).result.toList =
      rows.toList ++ KeyConstruct.mapSiblingKeys .binding (fun row => row.1.name)
        (fun (binding, site) key => bindingOrigin binding site key) preceding (items.zipIdx position) := by
  induction items generalizing position preceding rows spent with
  | nil => simp [bindingOriginsFrom, WorkM.bind, Pure.pure, WorkM.pure, KeyConstruct.mapSiblingKeys]
  | cons binding rest ih =>
    let root : KeyConstruct := ⟨.binding, binding.name, []⟩
    have ordinal : ((preceding ++ [root]).filter (KeyConstruct.countsToward .binding)).length =
        if root.countsToward .binding then (preceding.filter (KeyConstruct.countsToward .binding)).length + 1
        else (preceding.filter (KeyConstruct.countsToward .binding)).length := by
      cases p : root.countsToward .binding <;> simp [List.filter_append, p]
    simp only [bindingOriginsFrom, List.zipIdx_cons, KeyConstruct.mapSiblingKeys]
    change (bindingOriginsFrom rest (position + 1)
      (if root.countsToward .binding then _ else _)
      (rows.push (bindingOrigin binding position (root.key preceding))) (spent + 12)).result.toList =
      rows.toList ++ (bindingOrigin binding position (root.key preceding) ::
        KeyConstruct.mapSiblingKeys .binding (fun row => row.1.name)
          (fun (binding, site) key => bindingOrigin binding site key) (preceding ++ [root]) (rest.zipIdx (position + 1)))
    rw [← ordinal, ih]
    simp [List.append_assoc]

private theorem bindingOriginsFrom_cost (items : List LocatedStraightBinding) (position ordinal : Nat)
    (rows : Array (SiteId × Origin)) (spent : Nat) :
    (bindingOriginsFrom items position ordinal rows spent).cost = spent + 12 * items.length := by
  induction items generalizing position ordinal rows spent with
  | nil => simp [bindingOriginsFrom, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  | cons item rest ih =>
    simp only [bindingOriginsFrom, ih, List.length_cons]
    omega

private def originAtEnd (p : StraightProgram) (position : Nat) : SiteId × Origin :=
  let construct : KeyConstruct := ⟨(match p.ending with | .ret .. => .return | .abort => .abort), .unnamed none, []⟩
  earlyOrigin ⟨position⟩ p.endSpan earlyEntry ⟨[construct.segmentAtOrdinal 0]⟩

private theorem originAtEnd_eq (p : StraightProgram) :
    originAtEnd p p.bindings.length = p.endingOrigin := by
  cases ending : p.ending <;> simp [originAtEnd, StraightProgram.endingOrigin, ending]
  all_goals rfl

/-- Build the stable origin rows once, then use their sequential positions.
The positional array includes the terminating occurrence. -/
def AdmissionView.originTableWithWork (view : AdmissionView) :
    WorkM (Array (SiteId × Origin)) :=
  WorkM.bind (WorkM.account view.locatedWithWork) fun located =>
    WorkM.bind (bindingOriginsFrom located.bindings 0 0 (Array.mkEmpty 0) 0) fun table =>
      WorkM.bind (WorkM.charge 8) fun _ => pure (table.push (originAtEnd located table.size))

private theorem bindingOrigins_length (p : StraightProgram) : p.bindingOrigins.length = p.bindings.length := by
  have mapped {α β : Type} (kind : Core.ConstructKind) (name : α → Core.ConstructName)
      (emit : α → FunctionRelativeKey → β) (seen : List KeyConstruct) (rows : List α) :
      (KeyConstruct.mapSiblingKeys kind name emit seen rows).length = rows.length := by
    induction rows generalizing seen with
    | nil => rfl
    | cons row rest ih => simp [KeyConstruct.mapSiblingKeys, ih]
  simp [StraightProgram.bindingOrigins, mapped]

private theorem bindingOriginsFrom_array (p : StraightProgram) :
    (bindingOriginsFrom p.bindings 0 0 (Array.mkEmpty 0) 0).result = p.bindingOrigins.toArray := by
  apply Array.toList_inj.mp
  simpa [StraightProgram.bindingOrigins, bindingOrigin] using
    bindingOriginsFrom_result p.bindings 0 [] #[] 0

theorem AdmissionView.originTableWithWork_result (view : AdmissionView) (position : Nat) :
    (view.originTableWithWork.result[position]?).map Prod.snd = view.originAt position := by
  simp only [originTableWithWork, WorkM.bind, WorkM.account_result, locatedWithWork_result, Pure.pure, WorkM.pure,
    bindingOriginsFrom_array]
  rw [List.size_toArray, bindingOrigins_length, originAtEnd_eq]
  simp only [AdmissionView.originAt, Array.getElem?_push, List.size_toArray, bindingOrigins_length,
    List.getElem?_toArray]
  by_cases same : position = view.located.bindings.length
  all_goals simp [same]

theorem AdmissionView.originTableWithWork_budget (view : AdmissionView) :
    view.originTableWithWork.cost ≤ 17 * view.located.bindings.length + 8 := by
  have located := view.locatedWithWork_work_le
  simp only [originTableWithWork, WorkM.bind, WorkM.account_cost, WorkM.account_result,
    locatedWithWork_result, bindingOriginsFrom_cost, Pure.pure, WorkM.pure, WorkM.charge_cost]
  omega

end ConcreteSpec.StageInterface

namespace ConcreteSpec.StageInterface
open Core (SiteId)

private def straightEndOperation (slice : Slice) (ending : StraightEnd) :
    CoreOperation (sliceLanguage slice).operands :=
  match ending with
  | .ret atom _ => .expression (.read (earlyOperand atom))
  | .abort => .abort

/-- The operation projection only needs each binding's expression and site.
Transport, ownership and generated destinations are irrelevant to these rows. -/
private def straightOperationsFrom (slice : Slice) (ending : StraightEnd) :
    List LocatedStraightBinding → Nat → Array (SiteId × CoreOperation (sliceLanguage slice).operands) →
      Nat → WorkM (Array (SiteId × CoreOperation (sliceLanguage slice).operands))
  | [], position, rows, work =>
    WorkM.bind (WorkM.charge (work + 8)) fun _ =>
      pure (rows.push (⟨position⟩, straightEndOperation slice ending))
  | binding :: rest, position, rows, work =>
    straightOperationsFrom slice ending rest (position + 1)
      (rows.push (⟨position⟩, .expression binding.statement.expression)) (work + 8)

private def uninstrumentOperation {language : CoreLanguage} {owners decls} :
    (SiteId × CoreOperation (language.instrumented owners decls)) →
      SiteId × CoreOperation language.operands :=
  fun (site, op) => (site, match op with
    | .expression e => .expression e
    | .call fn args => .call fn args
    | .primitive prim args => .primitive prim args
    | .abort => .abort)

private theorem straightOperationsFrom_result {slice owners decls}
    (ending : StraightEnd) (bindings : List LocatedStraightBinding) (position fresh work : Nat)
    (rows : Array (SiteId × CoreOperation (sliceLanguage slice).operands)) :
    (straightOperationsFrom slice ending bindings position rows work).result.toList =
      rows.toList ++ (stmtOperations (StraightProgram.machineBody (slice := slice)
        (owners := owners) (decls := decls) fresh (ending.machine ⟨position + bindings.length⟩)
        bindings position)).map uninstrumentOperation := by
  induction bindings generalizing position work rows with
  | nil =>
    cases ending <;> simp [straightOperationsFrom, straightEndOperation, StraightProgram.machineBody,
      StraightEnd.machine, stmtOperations, uninstrumentOperation, WorkM.bind, Pure.pure, WorkM.pure]
  | cons row rest ih =>
    simp only [straightOperationsFrom, ih, Array.toList_push, List.append_assoc, List.singleton_append,
      StraightProgram.machineBody, stmtOperations, List.length_cons,
      List.map_cons, uninstrumentOperation]
    rw [show position + (rest.length + 1) = position + 1 + rest.length by omega]

private theorem straightOperationsFrom_cost (slice : Slice) (ending : StraightEnd)
    (bindings : List LocatedStraightBinding) (position work : Nat)
    (rows : Array (SiteId × CoreOperation (sliceLanguage slice).operands)) :
    (straightOperationsFrom slice ending bindings position rows work).cost =
      work + 8 * (bindings.length + 1) := by
  induction bindings generalizing position work rows with
  | nil => rfl
  | cons row rest ih =>
    simp only [straightOperationsFrom, ih, List.length_cons]
    omega

private theorem straightOperationsFrom_count (slice : Slice) (ending : StraightEnd)
    (bindings : List LocatedStraightBinding) (position work : Nat)
    (rows : Array (SiteId × CoreOperation (sliceLanguage slice).operands)) :
    (straightOperationsFrom slice ending bindings position rows work).result.size =
      bindings.length + 1 + rows.size := by
  induction bindings generalizing position work rows with
  | nil => simp [straightOperationsFrom, WorkM.bind, Pure.pure, WorkM.pure, Nat.add_comm]
  | cons row rest ih =>
    simp only [straightOperationsFrom, ih, List.length_cons, Array.size_push]
    omega

def AdmissionView.operationsWithWork (view : AdmissionView) :
    WorkM (Array (SiteId × CoreOperation (sliceLanguage view.slice).operands)) :=
  WorkM.bind (WorkM.account view.locatedWithWork) fun p =>
    straightOperationsFrom view.slice p.ending p.bindings 0 (Array.mkEmpty 0) 0

theorem AdmissionView.operationsWithWork_result (view : AdmissionView) :
    view.operationsWithWork.result = view.execution.operations.toArray := by
  apply Array.toList_inj.mp
  simp only [operationsWithWork, WorkM.bind, WorkM.account_result, locatedWithWork_result,
    MachineProgram.operations, AdmissionView.execution, List.flatMap_cons,
    List.flatMap_nil, List.append_nil]
  have result := straightOperationsFrom_result (slice := view.slice)
    (owners := StraightProgram.owners view.located.freshBase view.located.bindings 0)
    (decls := view.located.decls) view.located.ending view.located.bindings 0
    view.located.freshBase 0 #[]
  have endSite : view.located.endingOrigin.1 = ⟨view.located.bindings.length⟩ := rfl
  rw [endSite]
  simp only [List.nil_append, Nat.zero_add] at result
  refine result.trans ?_
  congr 1
  funext row
  obtain ⟨site, operation⟩ := row
  cases operation <;> rfl

theorem AdmissionView.operationsWithWork_bound (view : AdmissionView) :
    view.operationsWithWork.cost ≤ 13 * view.located.bindings.length + 8 := by
  have located := view.locatedWithWork_work_le
  simp only [operationsWithWork, WorkM.bind, WorkM.account_cost, WorkM.account_result,
    locatedWithWork_result, straightOperationsFrom_cost]
  omega

theorem AdmissionView.operationsWithWork_count (view : AdmissionView) :
    view.operationsWithWork.result.size = view.located.bindings.length + 1 := by
  simp [operationsWithWork, WorkM.bind, WorkM.account_result, locatedWithWork_result,
    straightOperationsFrom_count]

private theorem straightOperationsFrom_width (slice : Slice) (ending : StraightEnd)
    (bindings : List LocatedStraightBinding) (position work size : Nat)
    (rows : Array (SiteId × CoreOperation (sliceLanguage slice).operands))
    (bindingFits : ∀ row ∈ bindings, earlyOperationWorkSize (.expression row.statement.expression) ≤ size)
    (rowsFit : ∀ row ∈ rows, earlyOperationWorkSize row.2 ≤ size) :
    ∀ row ∈ (straightOperationsFrom slice ending bindings position rows work).result,
      earlyOperationWorkSize row.2 ≤ size := by
  induction bindings generalizing position work rows with
  | nil =>
    intro row included
    simp only [straightOperationsFrom, WorkM.bind, Pure.pure, WorkM.pure, Array.mem_push] at included
    rcases included with earlier | rfl
    · exact rowsFit row earlier
    · cases ending <;> exact Nat.zero_le _
  | cons row rest ih =>
    simp only [straightOperationsFrom]
    apply ih
    · exact fun item included => bindingFits item (List.mem_cons_of_mem _ included)
    · intro added included
      simp only [Array.mem_push] at included
      rcases included with earlier | rfl
      · exact rowsFit added earlier
      · exact bindingFits row List.mem_cons_self

theorem AdmissionView.operationsWithWork_width (view : AdmissionView)
    (row : SiteId × CoreOperation (sliceLanguage view.slice).operands)
    (included : row ∈ view.operationsWithWork.result) :
    earlyOperationWorkSize row.2 ≤ view.workSize := by
  simp only [operationsWithWork, WorkM.bind, WorkM.account_result, locatedWithWork_result] at included
  exact straightOperationsFrom_width view.slice view.located.ending view.located.bindings 0 0
    view.workSize #[] view.bindingSafetyWidth_le (by simp) row included

end ConcreteSpec.StageInterface
