import Concrete.Admission
import Concrete.Frontend.Validate
import Concrete.SourceExecution

namespace Concrete

open ConcreteSpec ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Interfaces
open Concrete.Contracts ConcreteSpec.Transition
open Concrete.IntegratedCore.Agreement

abbrev Slice0Core := CoreInput (sliceLanguage slice0)

def PreparedSlice0Refines (project : Project) (ast : Surface0.Program) (core : Slice0Core) : Prop :=
  let src := Slice0Source.Execution
  let dst := CoreInput.Execution (language := sliceLanguage slice0)
  ProgramSafe src (project, ast) ∧
    BehaviorRefinement src dst src.result dst.result (project, ast) core

private def preparedCore (project : Project) (p : EarlyProgram) : Slice0Core :=
  CoreInput.ofPrepared project (.zero p) rfl

private theorem sibling_projection {A B C : Type} (kind : ConstructKind) (name : A → ConstructName)
    (emit : A → FunctionRelativeKey → B) (project : B → C) (value : A → C)
    (projects : ∀ a key, project (emit a key) = value a)
    (preceding : List KeyConstruct) (rows : List A) (i : Nat) :
    ((KeyConstruct.mapSiblingKeys kind name emit preceding rows)[i]?).map project =
      rows[i]?.map value := by
  induction rows generalizing preceding i with
  | nil => rfl
  | cons row rest ih =>
    cases i with
    | zero => exact congrArg some (projects _ _)
    | succ i => exact ih _ i

private theorem binding_origin {p : EarlyProgram} {i : Nat} {b : LocatedBinding}
    (index : p.bindings[i]? = some b) :
    ∃ origin, (⟨i⟩, origin) ∈ (AdmissionView.zero p).execution.origins ∧
      origin.lexical = surfaceFileSpan b.operationSpan := by
  let rows := (AdmissionView.zero p).located.bindings
  let origins := (AdmissionView.zero p).located.bindingOrigins
  have atRow : rows[i]? = some ⟨.slice0 b.statement, b.operationSpan, b.declarationSpan,
      b.readSpans.map Prod.snd, b.name, none⟩ := by
    simp [rows, AdmissionView.located, List.getElem?_map, index]
  have projection :
      (origins[i]?).map (fun entry => (entry.1, entry.2.lexical)) =
        some (⟨i⟩, surfaceFileSpan b.operationSpan) := by
    unfold origins StraightProgram.bindingOrigins
    rw [sibling_projection .binding _ _ _ (fun row : LocatedStraightBinding × Nat =>
      (⟨row.2⟩, surfaceFileSpan row.1.operationSpan)) (by intros; rfl)]
    simp [List.getElem?_zipIdx, ← show rows = (AdmissionView.zero p).located.bindings from rfl, atRow]
  cases h : origins[i]? with
  | none => simp [h] at projection
  | some entry =>
    obtain ⟨key, origin⟩ := entry
    simp only [h, Option.map_some, Option.some.injEq, Prod.mk.injEq] at projection
    obtain ⟨rfl, loc⟩ := projection
    exact ⟨origin, List.mem_append_left _ (List.mem_of_getElem? h), loc⟩

/-- Each prepared Core site resolves as the located source site of its binding: the slot, at the
binding's operator span. -/
private theorem resolver_agrees {project : Project} {p : EarlyProgram} {i : Nat}
    {b : LocatedBinding} (wf : (preparedCore project p).WF)
    (index : p.bindings[i]? = some b) :
    CoreInput.siteResolver (preparedCore project p) ⟨i⟩ =
      Slice0Source.resolveSite project ⟨i, b.operationSpan⟩ := by
  obtain ⟨origin, member, loc⟩ := binding_origin index
  have found := AList.lookup_of_mem wf.1.1 member
  change AList.lookup (preparedCore project p).machineProgram.origins ⟨i⟩ = some origin at found
  obtain ⟨_, projectSpan, binds⟩ := wf.1.2.2.2.2.2 _ _ member
  obtain ⟨file, hf, _⟩ := runtimeSite_of_binds binds
  change project.fileAt origin.lexical.file = some file at hf
  rw [loc] at hf
  change project.fileAt b.operationSpan.fileId = some file at hf
  let site : DiagnosticSite :=
    ⟨⟨i⟩, ⟨file.path.render.text, b.operationSpan.line, b.operationSpan.column⟩⟩
  have resolved : runtimeSite (preparedCore project p).project { origin with operation := ⟨i⟩ } =
      some site := by
    unfold runtimeSite
    rw [loc]
    change (project.fileAt b.operationSpan.fileId >>= fun file =>
      some ⟨⟨i⟩, ⟨file.path.render.text, b.operationSpan.line, b.operationSpan.column⟩⟩) = some site
    rw [hf]
    rfl
  have source : Slice0Source.resolveSite project ⟨i, b.operationSpan⟩ = some site := by
    unfold Slice0Source.resolveSite
    change (project.fileAt b.operationSpan.fileId >>= fun file =>
      some ⟨⟨i⟩, ⟨file.path.render.text, b.operationSpan.line, b.operationSpan.column⟩⟩) = some site
    rw [hf]
    rfl
  rw [source]
  change (AList.lookup (preparedCore project p).machineProgram.origins ⟨i⟩ >>= fun origin =>
    runtimeSite (preparedCore project p).project {origin with operation := ⟨i⟩}) = some site
  rw [found]
  exact resolved

/-- An overflow at a prepared binding's site is observed as the source projection of the trap at
the located source site. -/
private theorem core_terminal_trace {core : Slice0Core} {q : CoreInput.Execution.State}
    {o : ConcreteSpec.Transition.Observation} (observed : CoreInput.Execution.result core q o) :
    CoreInput.Execution.trace core q = o.stderr.data.toList.map .stderr := by
  have empty (events : List Empty) : events = [] := by
    cases events with
    | nil => rfl
    | cons event => exact event.elim
  change (q.2.map ProcessEvent.effect ++ _) = _
  rw [empty q.2]
  change (((_ : Option ConcreteSpec.Transition.Observation)).map fun result => result.stderr.data.toList.map ProcessEvent.stderr).getD [] = _
  change _ = some o at observed
  rw [observed]
  rfl

/-- Exact source/Core terminal agreement before projection. The source terminal of a prepared
program exists; read with Core sites (its slot), it is the outcome the prepared Core observes
through Core's own site resolution; and the source projection of the located terminal is that
same observation. -/
theorem prepareSurface0_terminal_agrees
    {project : Project} {ast : Surface0.Program}
    {purpose : SurfacePreparation.Purpose} {p : EarlyProgram}
    (hp : SurfacePreparation.prepareSurface0 ast purpose = .ok p)
    (typed : (preparedCore project p).UncheckedWF) :
    ∃ outcome o, Slice0Source.terminal (.done (Slice0Source.eval ast)) = some outcome ∧
      projectObservation (CoreInput.siteResolver (preparedCore project p))
        (outcome.mapSite fun site => ⟨site.slot⟩) = some o ∧
      projectObservation (Slice0Source.resolveSite project) outcome = some o ∧
      ProgramSafe CoreInput.Execution (preparedCore project p) ∧
      (¬ ∃ run, CoreInput.Execution.diverges (preparedCore project p) run) ∧
      ∀ result, CoreInput.Execution.observes (preparedCore project p) result ↔ result = o := by
  let view := AdmissionView.zero p
  obtain ⟨safeCore, finiteCore, o, hosted, resultCore⟩ :=
    unchecked_finite_agreement typed view ⟨rfl, rfl, rfl⟩
  have outcome := SurfacePreparation.prepareSurface0_preservesExecution ast purpose hp
  change Slice0Source.outcome (Slice0Source.eval ast) =
    run view.program (view.program.body.length + 1) at outcome
  rw [← outcome] at hosted
  cases hs : Slice0Source.eval ast with
  | ok n =>
    rw [hs] at hosted
    by_cases bounds : 0 ≤ n ∧ n < 256
    · simp only [Slice0Source.outcome, bounds] at hosted
      exact ⟨_, _, Slice0Source.terminal_ok bounds, hosted, hosted, safeCore, finiteCore, resultCore⟩
    · simp [Slice0Source.outcome, bounds, Observable] at hosted
  | error pair =>
    obtain ⟨slot, fault⟩ := pair
    rw [hs] at hosted
    cases fault with
    | stuck => cases hosted
    | trap kind span =>
      cases kind
      obtain ⟨b, index, loc⟩ := SurfacePreparation.prepareSurface0_reportedTrap ast purpose hp hs
      change projectObservation (CoreInput.siteResolver (preparedCore project p))
        (.trapped .overflow ⟨slot⟩) = some o at hosted
      refine ⟨_, o, rfl, hosted, ?_, safeCore, finiteCore, resultCore⟩
      change ((CoreInput.siteResolver (preparedCore project p) ⟨slot⟩).map _) = some o at hosted
      rw [resolver_agrees typed.1 index, loc] at hosted
      exact hosted

theorem prepareSurface0_refines
    {project : Project} {ast : Surface0.Program}
    {purpose : SurfacePreparation.Purpose} {core : Slice0Core}
    (prepared :
      (AdmissionInput.pending project (.zero ast) rfl : AdmissionInput (sliceLanguage slice0)).prepare
        purpose = .ok core)
    (typed : core.UncheckedWF) :
    PreparedSlice0Refines project ast core := by
  rw [AdmissionInput.prepare_pending_zero] at prepared
  cases hp : SurfacePreparation.prepareSurface0 ast purpose with
  | error err => rw [hp] at prepared; cases prepared
  | ok p =>
    rw [hp] at prepared
    have coreEq : preparedCore project p = core := Except.ok.inj prepared
    subst core
    obtain ⟨outcome, o, terminal, _, projected, safeCore, finiteCore, resultCore⟩ :=
      prepareSurface0_terminal_agrees hp typed
    have observed : Slice0Source.observe (project, ast) (.done (Slice0Source.eval ast)) = some o := by
      simp only [Slice0Source.observe, terminal, Option.bind_some]
      exact projected
    obtain ⟨safeSource, sourceResult⟩ := Slice0Source.safe_of_observation observed
    refine ⟨safeSource, fun _ => ⟨?_, ?_, safeCore⟩⟩
    · intro q result reached finished
      have same := (resultCore result).mp ⟨q, reached, finished⟩
      subst result
      obtain ⟨s, path, terminal⟩ := sourceResult
      exact ⟨s, path, terminal,
        (Slice0Source.terminal_trace terminal).trans (core_terminal_trace finished).symm⟩
    · exact fun run diverges => (finiteCore ⟨run, diverges⟩).elim

/-- Preparation keeps the project of the pending source. -/
theorem prepareSurface0_project
    {project : Project} {ast : Surface0.Program}
    {purpose : SurfacePreparation.Purpose} {core : Slice0Core}
    (prepared :
      (AdmissionInput.pending project (.zero ast) rfl : AdmissionInput (sliceLanguage slice0)).prepare
        purpose = .ok core) :
    core.project = project := by
  rw [AdmissionInput.prepare_pending_zero] at prepared
  cases hp : SurfacePreparation.prepareSurface0 ast purpose with
  | error err => rw [hp] at prepared; cases prepared
  | ok p =>
    rw [hp] at prepared
    cases Except.ok.inj prepared
    rfl

/-- The registered eligibility and typing outputs keep the project of the pending source. -/
theorem registeredSlice0Frontend_project
    {profile : Profile} (passes : Passes slice0 profile)
    {project : Project} {ast : Surface0.Program}
    {prepared core : Slice0Core}
    (ready :
      (AdmissionInput.pending project (.zero ast) rfl :
        AdmissionInput (sliceLanguage slice0)).Ready slice0)
    (eligible :
      (registry passes).eligibility.run (.pending project (.zero ast) rfl) = .ok prepared)
    (typed : (registry passes).typing.run prepared = .ok core) :
    core.project = project := by
  obtain ⟨eligibleInvariant, _, exactPreparation⟩ :=
    (eligibilityEntry_validated (sliceLanguage slice0) slice0).1 _ _ ready eligible
  obtain ⟨_, same⟩ :=
    (IntegratedCore.typingEntry_validated (sliceLanguage slice0) slice0).1 _ _ eligibleInvariant typed
  change prepared = core at same
  subst prepared
  exact prepareSurface0_project exactPreparation

theorem registeredSlice0Frontend_refines
    {profile : Profile} (passes : Passes slice0 profile)
    {project : Project} {ast : Surface0.Program}
    {prepared core : Slice0Core}
    (ready :
      (AdmissionInput.pending project (.zero ast) rfl :
        AdmissionInput (sliceLanguage slice0)).Ready slice0)
    (eligible :
      (registry passes).eligibility.run (.pending project (.zero ast) rfl) = .ok prepared)
    (typed : (registry passes).typing.run prepared = .ok core) :
    PreparedSlice0Refines project ast core := by
  obtain ⟨eligibleInvariant, _, exactPreparation⟩ :=
    (eligibilityEntry_validated (sliceLanguage slice0) slice0).1 _ _ ready eligible
  obtain ⟨typedInvariant, same⟩ :=
    (IntegratedCore.typingEntry_validated (sliceLanguage slice0) slice0).1 _ _ eligibleInvariant typed
  change prepared = core at same
  subst prepared
  exact prepareSurface0_refines exactPreparation typedInvariant.2

/-- The Core result refines the source program decoded from the registered
parser's tree, using the exact outputs of elaboration, eligibility and typing. -/
theorem registeredSlice0Parsed_refines
    {profile : Profile} (passes : Passes slice0 profile)
    {ast : Parsed ((StageGrammar.sliceGrammar slice0).value (StageGrammar.sliceGrammar slice0).start)}
    {pending : AdmissionInput (sliceLanguage slice0)} {prepared core : Slice0Core}
    (wiring : passes.elaborate = IntegratedCore.elaborate slice0)
    (domain : Parsed.ElaborationDomain slice0 ast)
    (elaborated : (registry passes).elaborator.run ast = .ok pending)
    (eligible : (registry passes).eligibility.run pending = .ok prepared)
    (typed : (registry passes).typing.run prepared = .ok core) :
    ∃ tree program,
      cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Elab.surfaceProgram tree = some program ∧
      PreparedSlice0Refines ast.source.project program core := by
  obtain ⟨ready, exactElaboration⟩ :=
    (Frontend.Validate.elaborator_sound passes wiring).1.1 _ _ domain elaborated
  change SliceElaboration slice0 ast.source.project
    (cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree) (.ok pending) at exactElaboration
  unfold SliceElaboration at exactElaboration
  cases treeShape : cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree with
  | inr _ =>
    rw [treeShape] at exactElaboration
    exact exactElaboration.elim
  | inl tree =>
    rw [treeShape] at exactElaboration
    obtain ⟨program, decoded, same⟩ := exactElaboration
    cases Except.ok.inj same
    exact ⟨tree, program, rfl, decoded,
      registeredSlice0Frontend_refines passes ready eligible typed⟩

/-- The registered elaboration, eligibility and typing outputs keep the project of the
registered parse tree. -/
theorem registeredSlice0Parsed_project
    {profile : Profile} (passes : Passes slice0 profile)
    {ast : Parsed ((StageGrammar.sliceGrammar slice0).value (StageGrammar.sliceGrammar slice0).start)}
    {pending : AdmissionInput (sliceLanguage slice0)} {prepared core : Slice0Core}
    (wiring : passes.elaborate = IntegratedCore.elaborate slice0)
    (domain : Parsed.ElaborationDomain slice0 ast)
    (elaborated : (registry passes).elaborator.run ast = .ok pending)
    (eligible : (registry passes).eligibility.run pending = .ok prepared)
    (typed : (registry passes).typing.run prepared = .ok core) :
    core.project = ast.source.project := by
  obtain ⟨ready, exactElaboration⟩ :=
    (Frontend.Validate.elaborator_sound passes wiring).1.1 _ _ domain elaborated
  change SliceElaboration slice0 ast.source.project
    (cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree) (.ok pending) at exactElaboration
  unfold SliceElaboration at exactElaboration
  cases treeShape : cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree with
  | inr _ =>
    rw [treeShape] at exactElaboration
    exact exactElaboration.elim
  | inl tree =>
    rw [treeShape] at exactElaboration
    obtain ⟨program, _, same⟩ := exactElaboration
    cases Except.ok.inj same
    exact registeredSlice0Frontend_project passes ready eligible typed

/-- The checked registered route: the Core accepted by registered admission refines the
source program decoded from the registered parse tree, and keeps its project. -/
theorem registeredSlice0ParsedAdmitted_refines
    {profile : Profile} (passes : Passes slice0 profile)
    {ast : Parsed ((StageGrammar.sliceGrammar slice0).value (StageGrammar.sliceGrammar slice0).start)}
    {pending : AdmissionInput (sliceLanguage slice0)} {admitted : Admitted (sliceLanguage slice0)}
    (wiring : passes.elaborate = IntegratedCore.elaborate slice0)
    (checker : passes.checkCore = ConcreteSpec.Admission.checkInput)
    (domain : Parsed.ElaborationDomain slice0 ast)
    (elaborated : (registry passes).elaborator.run ast = .ok pending)
    (accepted : (registry passes).admission.toStage.run pending = .ok admitted) :
    ∃ tree program,
      cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Elab.surfaceProgram tree = some program ∧
      PreparedSlice0Refines ast.source.project program admitted.core ∧
      admitted.core.project = ast.source.project := by
  obtain ⟨ready, exactElaboration⟩ :=
    (Frontend.Validate.elaborator_sound passes wiring).1.1 _ _ domain elaborated
  change SliceElaboration slice0 ast.source.project
    (cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree) (.ok pending) at exactElaboration
  unfold SliceElaboration at exactElaboration
  cases treeShape : cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree with
  | inr _ =>
    rw [treeShape] at exactElaboration
    exact exactElaboration.elim
  | inl tree =>
    rw [treeShape] at exactElaboration
    obtain ⟨program, decoded, same⟩ := exactElaboration
    cases Except.ok.inj same
    obtain ⟨_, _, prepared, exactPreparation, sameCore, valid⟩ :=
      (IntegratedCore.admission_validated passes checker).1 _ _ ready accepted
    rw [sameCore]
    exact ⟨tree, program, rfl, decoded,
      prepareSurface0_refines exactPreparation (sameCore ▸ valid.1.1),
      prepareSurface0_project exactPreparation⟩

/-! ## From the accepted handoffs of a realized chain

The same bridges, taking each stage's accepted contract (`Stage.Accepts`: its output invariant,
success contract and trust) from the realized handoff instead of from the stage's soundness
theorem, so a composition over a realized chain uses no stage evidence outside the chain. -/

/-- Accepted elaboration, eligibility and typing outputs: the Core refines the source program
decoded from the parse tree, and keeps its project. -/
theorem acceptedSlice0Parsed_refines
    {profile : Profile} (passes : Passes slice0 profile)
    {ast : Parsed ((StageGrammar.sliceGrammar slice0).value (StageGrammar.sliceGrammar slice0).start)}
    {pending : AdmissionInput (sliceLanguage slice0)} {prepared core : Slice0Core}
    (elaborated : (registry passes).elaborator.Accepts ast pending)
    (eligible : (registry passes).eligibility.Accepts pending prepared)
    (typed : (registry passes).typing.Accepts prepared core) :
    ∃ tree program,
      cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Elab.surfaceProgram tree = some program ∧
      PreparedSlice0Refines ast.source.project program core ∧
      core.project = ast.source.project := by
  obtain ⟨_, exactElaboration, _⟩ := elaborated
  change SliceElaboration slice0 ast.source.project
    (cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree) (.ok pending) at exactElaboration
  unfold SliceElaboration at exactElaboration
  cases treeShape : cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree with
  | inr _ =>
    rw [treeShape] at exactElaboration
    exact exactElaboration.elim
  | inl tree =>
    rw [treeShape] at exactElaboration
    obtain ⟨program, decoded, same⟩ := exactElaboration
    cases Except.ok.inj same
    obtain ⟨_, ⟨_, exactPreparation⟩, _⟩ := eligible
    obtain ⟨typedInvariant, same, _⟩ := typed
    change prepared = core at same
    subst prepared
    exact ⟨tree, program, rfl, decoded, prepareSurface0_refines exactPreparation typedInvariant.2,
      prepareSurface0_project exactPreparation⟩

/-- Accepted elaboration and admission outputs: the admitted Core refines the source program
decoded from the parse tree, and keeps its project. -/
theorem acceptedSlice0ParsedAdmitted_refines
    {profile : Profile} (passes : Passes slice0 profile)
    {ast : Parsed ((StageGrammar.sliceGrammar slice0).value (StageGrammar.sliceGrammar slice0).start)}
    {pending : AdmissionInput (sliceLanguage slice0)} {admitted : Admitted (sliceLanguage slice0)}
    (elaborated : (registry passes).elaborator.Accepts ast pending)
    (accepted : (registry passes).admission.toStage.Accepts pending admitted) :
    ∃ tree program,
      cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Elab.surfaceProgram tree = some program ∧
      PreparedSlice0Refines ast.source.project program admitted.core ∧
      admitted.core.project = ast.source.project := by
  obtain ⟨_, exactElaboration, _⟩ := elaborated
  change SliceElaboration slice0 ast.source.project
    (cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree) (.ok pending) at exactElaboration
  unfold SliceElaboration at exactElaboration
  cases treeShape : cast (StageGrammar.sliceGrammarStartShape slice0) ast.tree with
  | inr _ =>
    rw [treeShape] at exactElaboration
    exact exactElaboration.elim
  | inl tree =>
    rw [treeShape] at exactElaboration
    obtain ⟨program, decoded, same⟩ := exactElaboration
    cases Except.ok.inj same
    obtain ⟨_, ⟨_, prepared, exactPreparation, sameCore, valid⟩, _⟩ := accepted
    rw [sameCore]
    exact ⟨tree, program, rfl, decoded,
      prepareSurface0_refines exactPreparation (sameCore ▸ valid.1.1),
      prepareSurface0_project exactPreparation⟩

end Concrete
