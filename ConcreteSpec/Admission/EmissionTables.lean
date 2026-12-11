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
  WorkM.bind view.locatedWithWork fun located =>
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
  simp only [originTableWithWork, WorkM.bind, locatedWithWork_result, Pure.pure, WorkM.pure,
    bindingOriginsFrom_array]
  rw [List.size_toArray, bindingOrigins_length, originAtEnd_eq]
  simp only [AdmissionView.originAt, Array.getElem?_push, List.size_toArray, bindingOrigins_length,
    List.getElem?_toArray]
  by_cases same : position = view.located.bindings.length
  all_goals simp [same]

theorem AdmissionView.originTableWithWork_budget (view : AdmissionView) :
    view.originTableWithWork.cost ≤ 17 * view.located.bindings.length + 8 := by
  have located := view.locatedWithWork_work_le
  simp only [originTableWithWork, WorkM.bind, locatedWithWork_result, bindingOriginsFrom_cost, Pure.pure, WorkM.pure, WorkM.charge_cost]
  omega

end ConcreteSpec.StageInterface

namespace ConcreteSpec.StageInterface
open Core (SiteId)

private def straightEndOperation (ending : StraightEnd) :
    CoreOperation earlyOperands :=
  match ending with
  | .ret atom _ => .expression (.read (earlyOperand atom))
  | .abort => .abort

private def appendOperation {β : Type}
    (project : CoreOperation earlyOperands → WorkM β)
    (rows : WorkM (Array (SiteId × β))) (site : SiteId)
    (operation : CoreOperation earlyOperands) : WorkM (Array (SiteId × β)) :=
  rows.bind fun table =>
    (project operation).bind fun value =>
      (WorkM.charge 8).bind fun _ => pure (table.push (site, value))

/-- Project each operation once while building its positional table. -/
private def straightOperationsFrom (ending : StraightEnd) {β : Type}
    (project : CoreOperation earlyOperands → WorkM β) :
    List LocatedStraightBinding → Nat → WorkM (Array (SiteId × β)) → WorkM (Array (SiteId × β))
  | [], position, rows =>
    appendOperation project rows ⟨position⟩ (straightEndOperation ending)
  | binding :: rest, position, rows =>
    straightOperationsFrom ending project rest (position + 1)
      (appendOperation project rows ⟨position⟩ (.expression binding.statement.expression))

private def uninstrumentOperation {language : CoreLanguage} {owners decls} :
    (SiteId × CoreOperation (language.instrumented owners decls)) →
      SiteId × CoreOperation language.operands :=
  fun (site, op) => (site, match op with
    | .expression e => .expression e
    | .call fn args => .call fn args
    | .primitive prim args => .primitive prim args
    | .abort => .abort)

private theorem straightOperationsFrom_result {slice owners decls} {β : Type}
    (ending : StraightEnd) (project : CoreOperation earlyOperands → WorkM β)
    (bindings : List LocatedStraightBinding) (position fresh : Nat)
    (rows : WorkM (Array (SiteId × β))) :
    (straightOperationsFrom ending project bindings position rows).result.toList =
      rows.result.toList ++ (stmtOperations (StraightProgram.machineBody (slice := slice)
        (owners := owners) (decls := decls) fresh (ending.machine ⟨position + bindings.length⟩)
        bindings position)).map (fun row =>
          let (site, op) := uninstrumentOperation row
          (site, (project op).result)) := by
  induction bindings generalizing position rows with
  | nil =>
    cases ending <;> simp [straightOperationsFrom, appendOperation, straightEndOperation,
      StraightProgram.machineBody, StraightEnd.machine, stmtOperations, uninstrumentOperation,
      WorkM.bind, Pure.pure, WorkM.pure] <;> rfl
  | cons row rest ih =>
    simp only [straightOperationsFrom, ih, appendOperation, WorkM.bind, Pure.pure, WorkM.pure,
      Array.toList_push, List.append_assoc, List.singleton_append, StraightProgram.machineBody,
      stmtOperations, List.length_cons, List.map_cons, uninstrumentOperation]
    rw [show position + (rest.length + 1) = position + 1 + rest.length by omega]
    rfl

private theorem straightOperationsFrom_cost (ending : StraightEnd) {β : Type}
    (project : CoreOperation earlyOperands → WorkM β)
    (bindings : List LocatedStraightBinding) (position : Nat) (rows : WorkM (Array (SiteId × β))) :
    (straightOperationsFrom ending project bindings position rows).cost =
      rows.cost + 8 * (bindings.length + 1) + (project (straightEndOperation ending)).cost +
        (bindings.map fun row => (project (.expression row.statement.expression)).cost).sum := by
  induction bindings generalizing position rows with
  | nil =>
    simp only [straightOperationsFrom, appendOperation, WorkM.bind, WorkM.charge, Pure.pure,
      WorkM.pure, List.length_nil, List.map_nil, List.sum_nil]
    omega
  | cons row rest ih =>
    simp only [straightOperationsFrom, ih, appendOperation, WorkM.bind, WorkM.charge, Pure.pure,
      WorkM.pure, List.length_cons, List.map_cons, List.sum_cons]
    omega

private def AdmissionView.operationProjectionWithWork (view : AdmissionView) {β : Type}
    (project : CoreOperation earlyOperands → WorkM β) :
    WorkM (Array (SiteId × β)) :=
  view.locatedWithWork.bind fun p =>
    straightOperationsFrom p.ending project p.bindings 0 (pure (Array.mkEmpty 0))

private theorem AdmissionView.operationProjectionWithWork_result (view : AdmissionView) {β : Type}
    (project : CoreOperation earlyOperands → WorkM β) :
    (view.operationProjectionWithWork project).result =
      view.execution.operations.toArray.map (fun (site, op) => (site, (project op).result)) := by
  apply Array.toList_inj.mp
  simp only [operationProjectionWithWork, WorkM.bind, locatedWithWork_result,
    MachineProgram.operations, AdmissionView.execution, List.flatMap_cons, List.flatMap_nil,
    List.append_nil, Array.toList_map, List.map_map]
  have result := straightOperationsFrom_result (slice := view.slice)
    (owners := StraightProgram.owners view.located.freshBase view.located.bindings 0)
    (decls := view.located.decls) view.located.ending project view.located.bindings 0
    view.located.freshBase (pure #[])
  have endSite : view.located.endingOrigin.1 = ⟨view.located.bindings.length⟩ := rfl
  rw [endSite]
  simp only [Pure.pure, WorkM.pure, Array.toList_empty, List.nil_append, Nat.zero_add] at result
  refine result.trans ?_
  congr 1
  funext row
  obtain ⟨site, operation⟩ := row
  cases operation <;> rfl

def AdmissionView.operationsWithWork (view : AdmissionView) :
    WorkM (Array (SiteId × CoreOperation earlyOperands)) :=
  view.operationProjectionWithWork pure

theorem AdmissionView.operationsWithWork_result (view : AdmissionView) :
    view.operationsWithWork.result = view.execution.operations.toArray := by
  rw [operationsWithWork, operationProjectionWithWork_result]
  simp [Pure.pure, WorkM.pure]
  change (view.execution.operations.map id).toArray = _
  rw [List.map_id]

theorem AdmissionView.operationsWithWork_bound (view : AdmissionView) :
    view.operationsWithWork.cost ≤ 13 * view.located.bindings.length + 8 := by
  have located := view.locatedWithWork_work_le
  simp only [operationsWithWork, operationProjectionWithWork, WorkM.bind, locatedWithWork_result,
    straightOperationsFrom_cost, Pure.pure, WorkM.pure]
  have zeros (rows : List LocatedStraightBinding) : (rows.map (fun _ => 0)).sum = 0 := by
    induction rows <;> simp [*]
  rw [zeros]
  omega

/-- Compute each operation's safety descriptors while its source row is in
hand. Later evidence selection is a bounded positional lookup. -/
def AdmissionView.operationSafetyWithWork (view : AdmissionView) :
    WorkM (Array (SiteId × List (SafetyCondition earlyOperands.Ty))) :=
  view.operationProjectionWithWork earlySafetyWithWork

theorem AdmissionView.operationSafetyWithWork_result (view : AdmissionView) (position : Nat) :
    (view.operationSafetyWithWork.result[position]?).map Prod.snd =
      (view.execution.operations.toArray[position]?).map (fun row => earlySafety row.2) := by
  simp only [operationSafetyWithWork, operationProjectionWithWork_result, Array.getElem?_map,
    Option.map_map, Function.comp_def, earlySafetyWithWork, WorkM.bind, WorkM.pure, Pure.pure]

theorem AdmissionView.operationSafetyWithWork_bound (view : AdmissionView) :
    view.operationSafetyWithWork.cost ≤ 77 * view.located.bindings.length + 16 * view.workSize + 72 := by
  have located := view.locatedWithWork_work_le
  have widths := view.bindingSafetyWidths_le
  have endingCost : (earlySafetyWithWork (straightEndOperation view.located.ending)).cost = 64 := by
    cases view.located.ending <;> rfl
  have rowsCost (rows : List LocatedStraightBinding) :
      (rows.map (fun row => (earlySafetyWithWork (.expression row.statement.expression)).cost)).sum =
        16 * (rows.map (fun row => earlyOperationWorkSize (.expression row.statement.expression))).sum +
        64 * rows.length := by
    induction rows with
    | nil => rfl
    | cons row rest ih =>
      simp only [List.map_cons, List.sum_cons, List.length_cons, Nat.mul_add]
      rw [ih]
      simp only [earlySafetyWithWork, WorkM.bind, WorkM.charge_cost, Pure.pure, WorkM.pure]
      omega
  simp only [operationSafetyWithWork, operationProjectionWithWork, WorkM.bind, locatedWithWork_result,
    straightOperationsFrom_cost, Pure.pure, WorkM.pure, endingCost]
  rw [rowsCost]
  omega

end ConcreteSpec.StageInterface
