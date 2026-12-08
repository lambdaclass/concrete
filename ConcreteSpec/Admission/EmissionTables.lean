import ConcreteSpec.Admission.CheckerWork

namespace ConcreteSpec.Core.KeyConstruct

private def mapSiblingKeysFromWithWork {α β : Type}
    (kind : ConstructKind) (name : α → ConstructName) (emit : α → FunctionRelativeKey → β) :
    Nat → List α → List β → Nat → List β × Nat
  | _, [], reversed, work => (reversed.reverse, work)
  | ordinal, item :: rest, reversed, work =>
    let root : KeyConstruct := ⟨kind, name item, []⟩
    let next := if root.countsToward kind then ordinal + 1 else ordinal
    mapSiblingKeysFromWithWork kind name emit next rest
      (emit item ⟨[root.segmentAtOrdinal ordinal]⟩ :: reversed) (work + 8)

private theorem mapSiblingKeysFrom_result {α β : Type}
    (kind : ConstructKind) (name : α → ConstructName) (emit : α → FunctionRelativeKey → β)
    (preceding : List KeyConstruct) (items : List α) (reversed : List β) (work : Nat) :
    (mapSiblingKeysFromWithWork kind name emit (preceding.filter (countsToward kind)).length
      items reversed work).1 =
      reversed.reverse ++ mapSiblingKeys kind name emit preceding items := by
  induction items generalizing preceding reversed work with
  | nil => simp [mapSiblingKeysFromWithWork, mapSiblingKeys]
  | cons item rest ih =>
    let root : KeyConstruct := ⟨kind, name item, []⟩
    have ordinal : ((preceding ++ [root]).filter (countsToward kind)).length =
        if root.countsToward kind then (preceding.filter (countsToward kind)).length + 1
        else (preceding.filter (countsToward kind)).length := by
      cases p : root.countsToward kind <;> simp [List.filter_append, p]
    simp only [mapSiblingKeysFromWithWork, mapSiblingKeys]
    change (mapSiblingKeysFromWithWork kind name emit
      (if root.countsToward kind then _ else _) rest
      (emit item (root.key preceding) :: reversed) (work + 8)).1 =
      reversed.reverse ++ (emit item (root.key preceding) ::
        mapSiblingKeys kind name emit (preceding ++ [root]) rest)
    rw [← ordinal, ih]
    simp [List.reverse_cons, List.append_assoc]

private theorem mapSiblingKeysFrom_cost {α β : Type}
    (kind : ConstructKind) (name : α → ConstructName) (emit : α → FunctionRelativeKey → β)
    (ordinal : Nat) (items : List α) (reversed : List β) (work : Nat) :
    (mapSiblingKeysFromWithWork kind name emit ordinal items reversed work).2 =
      work + 8 * items.length := by
  induction items generalizing ordinal reversed work with
  | nil => simp [mapSiblingKeysFromWithWork]
  | cons item rest ih =>
    simp only [mapSiblingKeysFromWithWork, ih, List.length_cons]
    omega

def mapSiblingKeysWithWork {α β : Type} (kind : ConstructKind) (name : α → ConstructName)
    (emit : α → FunctionRelativeKey → β) (items : List α) : List β × Nat :=
  mapSiblingKeysFromWithWork kind name emit 0 items [] 0

theorem mapSiblingKeysWithWork_result {α β : Type} (kind : ConstructKind) (name : α → ConstructName)
    (emit : α → FunctionRelativeKey → β) (items : List α) :
    (mapSiblingKeysWithWork kind name emit items).1 = mapSiblingKeys kind name emit [] items := by
  simpa [mapSiblingKeysWithWork] using mapSiblingKeysFrom_result kind name emit [] items [] 0

theorem mapSiblingKeysWithWork_cost {α β : Type} (kind : ConstructKind) (name : α → ConstructName)
    (emit : α → FunctionRelativeKey → β) (items : List α) :
    (mapSiblingKeysWithWork kind name emit items).2 = 8 * items.length := by
  simpa [mapSiblingKeysWithWork] using mapSiblingKeysFrom_cost kind name emit 0 items [] 0

end ConcreteSpec.Core.KeyConstruct

namespace ConcreteSpec.StageInterface
open Core (SiteId KeyConstruct FunctionRelativeKey)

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
    Array (SiteId × Origin) × Nat :=
  let located := view.locatedWithWork
  let rows := KeyConstruct.mapSiblingKeysWithWork .binding (fun row : LocatedStraightBinding × Nat => row.1.name)
    (fun (binding, position) => earlyOrigin ⟨position⟩ binding.operationSpan earlyEntry)
    located.1.bindings.zipIdx
  let table := rows.1.toArray
  (table.push (originAtEnd located.1 table.size), located.2 + rows.2 + 4 * table.size + 8)

private theorem bindingOrigins_length (p : StraightProgram) : p.bindingOrigins.length = p.bindings.length := by
  have mapped {α β : Type} (kind : Core.ConstructKind) (name : α → Core.ConstructName)
      (emit : α → FunctionRelativeKey → β) (seen : List KeyConstruct) (rows : List α) :
      (KeyConstruct.mapSiblingKeys kind name emit seen rows).length = rows.length := by
    induction rows generalizing seen with
    | nil => rfl
    | cons row rest ih => simp [KeyConstruct.mapSiblingKeys, ih]
  simp [StraightProgram.bindingOrigins, mapped]

theorem AdmissionView.originTableWithWork_result (view : AdmissionView) (position : Nat) :
    (view.originTableWithWork.1[position]?).map Prod.snd = view.originAt position := by
  simp only [originTableWithWork, locatedWithWork_result, KeyConstruct.mapSiblingKeysWithWork_result]
  change (((view.located.bindingOrigins.toArray).push
    (originAtEnd view.located view.located.bindingOrigins.toArray.size))[position]?).map Prod.snd = _
  rw [List.size_toArray, bindingOrigins_length, originAtEnd_eq]
  simp only [AdmissionView.originAt, Array.getElem?_push, List.size_toArray, bindingOrigins_length,
    List.getElem?_toArray]
  by_cases same : position = view.located.bindings.length
  all_goals simp [same]

theorem AdmissionView.originTableWithWork_budget (view : AdmissionView) :
    view.originTableWithWork.2 ≤ 17 * view.located.bindings.length + 8 := by
  have located := view.locatedWithWork_work_le
  simp only [originTableWithWork, locatedWithWork_result, KeyConstruct.mapSiblingKeysWithWork_cost,
    KeyConstruct.mapSiblingKeysWithWork_result, List.length_zipIdx, List.size_toArray]
  change view.locatedWithWork.2 + 8 * view.located.bindings.length +
    4 * view.located.bindingOrigins.length + 8 ≤ _
  rw [bindingOrigins_length]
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
    List LocatedStraightBinding → Nat → List (SiteId × CoreOperation (sliceLanguage slice).operands) →
      Nat → List (SiteId × CoreOperation (sliceLanguage slice).operands) × Nat
  | [], position, reversed, work =>
    (((⟨position⟩, straightEndOperation slice ending) :: reversed).reverse, work + 8)
  | binding :: rest, position, reversed, work =>
    straightOperationsFrom slice ending rest (position + 1)
      ((⟨position⟩, .expression binding.statement.expression) :: reversed) (work + 8)

private def uninstrumentOperation {language : CoreLanguage} {owners decls} :
    (SiteId × CoreOperation (language.instrumented owners decls)) →
      SiteId × CoreOperation language.operands :=
  fun (site, op) => (site, match op with
    | .expression e => .expression e
    | .call fn args => .call fn args
    | .primitive prim args => .primitive prim args
    | .abort => .abort)

private theorem straightOperationsFrom_result {slice owners decls}
    (ending : StraightEnd) (rows : List LocatedStraightBinding) (position fresh work : Nat)
    (reversed : List (SiteId × CoreOperation (sliceLanguage slice).operands)) :
    (straightOperationsFrom slice ending rows position reversed work).1 =
      reversed.reverse ++ (stmtOperations (StraightProgram.machineBody (slice := slice)
        (owners := owners) (decls := decls) fresh (ending.machine ⟨position + rows.length⟩)
        rows position)).map uninstrumentOperation := by
  induction rows generalizing position work reversed with
  | nil =>
    cases ending <;> simp [straightOperationsFrom, straightEndOperation, StraightProgram.machineBody,
      StraightEnd.machine, stmtOperations, List.reverse_cons, uninstrumentOperation]
  | cons row rest ih =>
    simp only [straightOperationsFrom, ih, List.reverse_cons, List.append_assoc, List.singleton_append,
      StraightProgram.machineBody, stmtOperations, List.length_cons,
      List.map_cons, uninstrumentOperation]
    rw [show position + (rest.length + 1) = position + 1 + rest.length by omega]

private theorem straightOperationsFrom_cost (slice : Slice) (ending : StraightEnd)
    (rows : List LocatedStraightBinding) (position work : Nat)
    (reversed : List (SiteId × CoreOperation (sliceLanguage slice).operands)) :
    (straightOperationsFrom slice ending rows position reversed work).2 =
      work + 8 * (rows.length + 1) := by
  induction rows generalizing position work reversed with
  | nil => rfl
  | cons row rest ih =>
    simp only [straightOperationsFrom, ih, List.length_cons]
    omega

private theorem straightOperationsFrom_count (slice : Slice) (ending : StraightEnd)
    (rows : List LocatedStraightBinding) (position work : Nat)
    (reversed : List (SiteId × CoreOperation (sliceLanguage slice).operands)) :
    (straightOperationsFrom slice ending rows position reversed work).1.length =
      rows.length + 1 + reversed.length := by
  induction rows generalizing position work reversed with
  | nil => simp [straightOperationsFrom, Nat.add_comm]
  | cons row rest ih =>
    simp only [straightOperationsFrom, ih, List.length_cons]
    omega

def AdmissionView.operationsWithWork (view : AdmissionView) :
    List (SiteId × CoreOperation (sliceLanguage view.slice).operands) × Nat :=
  let (p, located) := view.locatedWithWork
  let (rows, converted) := straightOperationsFrom view.slice p.ending p.bindings 0 [] 0
  (rows, located + converted)

theorem AdmissionView.operationsWithWork_result (view : AdmissionView) :
    view.operationsWithWork.1 = view.execution.operations := by
  simp only [operationsWithWork, locatedWithWork_result, MachineProgram.operations,
    AdmissionView.execution, List.flatMap_cons, List.flatMap_nil, List.append_nil]
  have result := straightOperationsFrom_result (slice := view.slice)
    (owners := StraightProgram.owners view.located.freshBase view.located.bindings 0)
    (decls := view.located.decls) view.located.ending view.located.bindings 0
    view.located.freshBase 0 []
  have endSite : view.located.endingOrigin.1 = ⟨view.located.bindings.length⟩ := rfl
  rw [endSite]
  simp only [List.reverse_nil, List.nil_append, Nat.zero_add] at result
  refine result.trans ?_
  congr 1
  funext row
  obtain ⟨site, operation⟩ := row
  cases operation <;> rfl

theorem AdmissionView.operationsWithWork_bound (view : AdmissionView) :
    view.operationsWithWork.2 ≤
      13 * view.located.bindings.length + 8 := by
  have located := view.locatedWithWork_work_le
  simp only [operationsWithWork, locatedWithWork_result, straightOperationsFrom_cost]
  omega

theorem AdmissionView.operationsWithWork_count (view : AdmissionView) :
    view.operationsWithWork.1.length = view.located.bindings.length + 1 := by
  simp [operationsWithWork, locatedWithWork_result, straightOperationsFrom_count]

private theorem straightOperationsFrom_width (slice : Slice) (ending : StraightEnd)
    (rows : List LocatedStraightBinding) (position work size : Nat)
    (reversed : List (SiteId × CoreOperation (sliceLanguage slice).operands))
    (bindingFits : ∀ row ∈ rows, earlyOperationWorkSize (.expression row.statement.expression) ≤ size)
    (reversedFits : ∀ row ∈ reversed, earlyOperationWorkSize row.2 ≤ size) :
    ∀ row ∈ (straightOperationsFrom slice ending rows position reversed work).1,
      earlyOperationWorkSize row.2 ≤ size := by
  induction rows generalizing position work reversed with
  | nil =>
    intro row included
    simp only [straightOperationsFrom, List.mem_reverse, List.mem_cons] at included
    rcases included with rfl | earlier
    · cases ending <;> exact Nat.zero_le _
    · exact reversedFits row earlier
  | cons row rest ih =>
    simp only [straightOperationsFrom]
    apply ih
    · exact fun item included => bindingFits item (List.mem_cons_of_mem _ included)
    · intro added included
      simp only [List.mem_cons] at included
      rcases included with rfl | earlier
      · exact bindingFits row List.mem_cons_self
      · exact reversedFits added earlier

theorem AdmissionView.operationsWithWork_width (view : AdmissionView)
    (row : SiteId × CoreOperation (sliceLanguage view.slice).operands)
    (included : row ∈ view.operationsWithWork.1) :
    earlyOperationWorkSize row.2 ≤ view.workSize := by
  simp only [operationsWithWork, locatedWithWork_result] at included
  exact straightOperationsFrom_width view.slice view.located.ending view.located.bindings 0 0
    view.workSize [] view.bindingSafetyWidth_le (by simp) row included

end ConcreteSpec.StageInterface
