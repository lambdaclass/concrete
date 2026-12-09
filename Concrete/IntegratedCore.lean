import Concrete.Interfaces.Pipeline
import Concrete.IntegratedCore.Agreement
import Concrete.Core.LowerMIR
import ConcreteSpec.StageInterface
import ConcreteSpec.Proofs.Surface1Preparation
import ConcreteSpec.Proofs.CoreRefusal

/-! The elaboration implementation for the frozen slice-indexed Core handoff. -/

namespace Concrete.IntegratedCore

open Concrete.Interfaces
open ConcreteSpec.StageGrammar
open ConcreteSpec.StageInterface

private def fromTree (slice : Slice) (source : Source)
    (tree : SurfaceAST sliceASTExtra slice) : Except ElabRefusal (AdmissionInput (sliceLanguage slice)) :=
  if h : slice = slice0 then
    match tree with
    | .inl tree =>
      match Elab.surfaceProgram tree with
      | some program => .ok (.pending source.project (.zero program) (congrArg sliceLanguage h))
      | none => .error (.invalidTree source.entryFile)
    | .inr _ =>
      .error (.unexpectedExtension source.entryFile)
  else if h : slice = sliceOne then
    match tree with
    | .inl tree =>
      match decodeSurface1 tree with
      | some program => .ok (.pending source.project (h ▸ .one program) (congrArg sliceLanguage h))
      | none => .error (.invalidTree source.entryFile)
    | .inr _ =>
      .error (.unexpectedExtension source.entryFile)
  else .error (.unsupportedSlice slice)

def elaborate (slice : Slice) (ast : Parsed ((sliceGrammar slice).value (sliceGrammar slice).start)) :
    Except ElabRefusal (AdmissionInput (sliceLanguage slice)) :=
  if ast.source.slice = slice then
    fromTree slice ast.source (cast (sliceGrammarStartShape slice) ast.tree)
  else
    .error (.sliceMismatch slice ast.source.slice)

theorem elaborate_slice0_inl (source : Source) (tree : SyntaxTree) (hslice : source.slice = slice0) :
    elaborate slice0 ⟨source, .inl tree⟩ =
      match Concrete.Elab.surfaceProgram tree with
      | some program => .ok (.pending source.project (.zero program) rfl)
      | none => .error (.invalidTree source.entryFile) := by
  unfold elaborate
  rw [ite_eq_left hslice]
  rfl

theorem elaborate_sliceOne_inl (source : Source) (tree : SyntaxTree) (hslice : source.slice = sliceOne) :
    elaborate sliceOne ⟨source, .inl tree⟩ =
      match decodeSurface1 tree with
      | some program => .ok (.pending source.project (.one program) rfl)
      | none => .error (.invalidTree source.entryFile) := by
  unfold elaborate
  rw [ite_eq_left hslice]
  rfl

theorem elaborate_unsupported {slice : Slice}
    (ast : Parsed ((sliceGrammar slice).value (sliceGrammar slice).start))
    (hslice : ast.source.slice = slice) (h0 : slice ≠ slice0) (h1 : slice ≠ sliceOne) :
    elaborate slice ast = .error (.unsupportedSlice slice) := by
  unfold elaborate fromTree
  rw [ite_eq_left hslice, dite_eq_right h0, dite_eq_right h1]

private theorem fromTree_corresponds (slice : Slice) (source : Source)
    (tree : SurfaceAST sliceASTExtra slice) {result}
    (reference : SliceElaboration slice source.project tree result) :
    fromTree slice source tree = result := by
  unfold SliceElaboration at reference
  unfold fromTree
  split
  · rename_i h
    simp only [dite_eq_left h] at reference
    cases tree with
    | inr _ => exact False.elim reference
    | inl _ =>
      obtain ⟨_, decoded, computed⟩ := reference
      simp only [decoded]
      exact computed
  · rename_i h0
    simp only [dite_eq_right h0] at reference
    split
    · rename_i h1
      simp only [dite_eq_left h1] at reference
      cases tree with
      | inr _ => exact False.elim reference
      | inl _ =>
        obtain ⟨_, decoded, computed⟩ := reference
        simp only [decoded]
        exact computed
    · rename_i h1
      simp only [dite_eq_right h1] at reference
      exact reference.symm

theorem validated {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (implementation : passes.elaborate = elaborate slice) :
    (registry passes).elaborator.Validated := by
  have corresponds (ast) (domain : Parsed.ElaborationDomain slice ast) :
      SliceElaboration slice ast.source.project (cast (sliceGrammarStartShape slice) ast.tree)
        (passes.elaborate ast) := by
    obtain ⟨_, reference⟩ := domain.2.2.2.1
    rw [implementation, elaborate, ite_eq_left domain.2.1, fromTree_corresponds _ _ _ reference]
    exact reference
  constructor
  · intro ast input domain ran
    have h := corresponds ast domain
    change passes.elaborate ast = .ok input at ran
    rw [ran] at h
    exact ⟨domain.2.2.2.2 input h, h⟩
  · intro ast failure domain ran
    have h := corresponds ast domain
    change passes.elaborate ast = .error failure at ran
    rwa [ran] at h

/-- Static typing gate validation on the unchecked route: every on-slice static
refusal renders to the single `.admission (.refused cause)` form backed by
`CoreInput.StaticRefuses`. -/
theorem typingEntry_validated (language : CoreLanguage) (slice : Slice) :
    (typingEntry language slice).Validated :=
  Concrete.Interfaces.typingEntry_validated_of_render language slice
    (fun v _ slots herr =>
      Concrete.IntegratedCore.DischargeTransfer.render_of_checkProgramWith_error .runtime v slots herr)

/-- Constructive stage validation for `passes.admissionEntry slice` when wired to
`ConcreteSpec.Admission.checkInput` (independent of `registry`, zero `Classical.choice`). -/
theorem admissionEntry_validated {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (implementation : passes.checkCore = ConcreteSpec.Admission.checkInput) :
    (passes.admissionEntry slice).Validated := by
  have hsound := Agreement.admissionSound (language := sliceLanguage slice)
  constructor
  · intro input output ready ran
    change (if input.slice = slice then _ else _) = Except.ok output at ran
    rw [ite_eq_left ready.1] at ran
    cases hprep : input.prepare with
    | error cause => simp [hprep, Except.mapError, Bind.bind, Except.bind] at ran
    | ok prepared =>
      simp only [hprep, Except.mapError, Bind.bind, Except.bind] at ran
      rw [implementation] at ran
      cases hchk : ConcreteSpec.Admission.checkInput prepared with
      | error _ => simp [hchk, Except.map] at ran
      | ok discharges =>
        simp only [hchk, Except.map, Except.ok.injEq] at ran
        subst output
        obtain ⟨hwf, hfrag⟩ := ready.prepared hprep
        obtain ⟨hiff, hok, _⟩ := hsound prepared hwf hfrag
        have hvalid : Admitted.Valid ⟨prepared, discharges⟩ :=
          ⟨hiff.mpr ⟨discharges, hchk⟩, (hok discharges hchk).2⟩
        exact ⟨hvalid, ready.1, prepared, hprep, rfl, hvalid⟩
  · intro input failure ready ran
    change (if input.slice = slice then _ else _) = Except.error failure at ran
    rw [ite_eq_left ready.1] at ran
    cases hprep : input.prepare with
    | error cause =>
      simp only [hprep, Except.mapError, Bind.bind, Except.bind, Except.error.injEq] at ran
      subst failure
      exact ⟨ready.1, by simp [AdmissionInput.CheckerRefuses, hprep]⟩
    | ok prepared =>
      simp only [hprep, Except.mapError, Bind.bind, Except.bind] at ran
      rw [implementation] at ran
      cases hchk : ConcreteSpec.Admission.checkInput prepared with
      | ok _ => simp [hchk, Except.map] at ran
      | error err =>
        simp only [hchk, Except.map, Except.error.injEq] at ran
        subst failure
        obtain ⟨hwf, hfrag⟩ := ready.prepared hprep
        obtain ⟨_, _, herr⟩ := hsound prepared hwf hfrag
        obtain ⟨diagnostic, rfl, href⟩ := herr err hchk
        exact ⟨ready.1, by simp [AdmissionInput.CheckerRefuses, hprep, href]⟩

/-- Universal stage validation for the registered `admission` edge when wired to
`ConcreteSpec.Admission.checkInput`. -/
theorem admission_validated {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (implementation : passes.checkCore = ConcreteSpec.Admission.checkInput) :
    (registry passes).admission.Validated :=
  admissionEntry_validated passes implementation

/-- Full stage soundness (`Stage.Sound`) for the registered `admission` edge. -/
theorem admission_sound {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (implementation : passes.checkCore = ConcreteSpec.Admission.checkInput) :
    Stage.Sound passes .admission :=
  ⟨admission_validated passes implementation, fun _ _ _ _ => trivial⟩

/-- **Refusal equivalence of registered Slice 1 admission.** The registered admission run refuses
a Slice 1 source exactly with the refusal it owes (`FirstApplicableRefusal`): the first failing
written preparation check, else the earliest Core refusal of the prepared program at its typed
selectors, including the rule's kind and revision and every labelled span. -/
theorem admissionEntry_one_error_iff {profile : Profile} (passes : Passes sliceOne profile)
    (implementation : passes.checkCore = ConcreteSpec.Admission.checkInput)
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (src : ConcreteSpec.Surface1.SourceProgram)
    (r : RefusalCause) :
    (passes.admissionEntry sliceOne).run (.pending project (.one src) rfl) = .error (.refused r) ↔
      FirstApplicableRefusal src r := by
  unfold FirstApplicableRefusal
  simp only [← AdmissionView.render_eq_some_iff]
  rw [← ConcreteSpec.Proofs.Surface1Preparation.prepareSurface1_error_iff src .admission r]
  have hrun : (passes.admissionEntry sliceOne).run (.pending project (.one src) rfl) =
      (do
        let prepared ← (match SurfacePreparation.prepareSurface1 src .admission with
          | .error issue => Except.error issue
          | .ok body => .ok (CoreInput.ofPrepared project (.one body) rfl :
              CoreInput (sliceLanguage sliceOne))).mapError AdmissionFailure.refused
        (passes.checkCore prepared).map fun discharges => (⟨prepared, discharges⟩ : Admitted _)) := by
    change (do
      let prepared ← ((AdmissionInput.pending project (.one src) rfl :
        AdmissionInput (sliceLanguage sliceOne)).prepare .admission).mapError AdmissionFailure.refused
      (passes.checkCore prepared).map fun discharges => (⟨prepared, discharges⟩ : Admitted _)) = _
    rw [AdmissionInput.prepare_pending_one]
    rfl
  rw [hrun]
  rw [implementation]
  cases hprep : SurfacePreparation.prepareSurface1 src .admission with
  | error cause =>
    simp [Except.mapError, Bind.bind, Except.bind]
  | ok p =>
    simp only [Except.mapError, Bind.bind, Except.bind, reduceCtorEq, false_or, Except.ok.injEq,
      exists_and_left, exists_eq_left']
    let input : CoreInput (sliceLanguage sliceOne) := CoreInput.ofPrepared project (.one p) rfl
    have hdec : input.decode = .ok (.one p) :=
      CoreInput.ofPrepared_decode project (.one p) rfl
    have hrep := (input.decode_iff (.one p)).mp hdec
    change (ConcreteSpec.Admission.checkInput input).map _ = _ ↔ _
    constructor
    · intro ran
      have hchk : ConcreteSpec.Admission.checkInput input = .error (.refused r) := by
        cases h : ConcreteSpec.Admission.checkInput input <;> simp_all [Except.map]
      have hadmit : ConcreteSpec.Admission.admitInput input = .error (.refused r) := by
        cases ha : ConcreteSpec.Admission.admitInput input with
        | error e => simpa [ConcreteSpec.Admission.checkInput_eq, ha, Bind.bind, Except.bind] using hchk
        | ok b =>
          simp only [ConcreteSpec.Admission.checkInput_eq, ha, Bind.bind, Except.bind] at hchk
          split at hchk <;> simp_all [Pure.pure, Except.pure, throw, throwThe, MonadExceptOf.throw]
      obtain ⟨-, v, reason, hv, hrun, hren⟩ := ConcreteSpec.Admission.admitInput_refused hadmit
      cases AdmissionView.unique hv hrep
      exact ⟨reason, (ConcreteSpec.checkProgramWith_error_iff_refused .static _ reason).mp hrun, hren⟩
    · rintro ⟨reason, hcore, hren⟩
      rw [ConcreteSpec.Admission.checkInput_of_checkProgram_error hdec
        ((ConcreteSpec.checkProgramWith_error_iff_refused .static _ reason).mpr hcore) hren]
      rfl

/-- The registered checked entry stops only with a language refusal on an input whose decode
succeeds and whose bindings keep their operand slots: decoding cannot fail, every checker refusal
renders (`render_of_checkProgramWith_error`) and issued evidence always encodes
(`encode_issued_isSome`), so neither `.fragment`, `.missingLocation` nor `.unmappedEvidence`
occurs. -/
theorem checkInput_error_refused {language : CoreLanguage} {input : CoreInput language}
    {v : AdmissionView} (hdec : input.decode = .ok v) (slots : ∀ b ∈ v.located.bindings, b.SlotsWF)
    {e : AdmissionFailure} (h : ConcreteSpec.Admission.checkInput input = .error e) :
    ∃ cause, e = .refused cause := by
  rw [ConcreteSpec.Admission.checkInput_eq] at h
  cases ha : ConcreteSpec.Admission.admitInput input with
  | ok batch =>
    obtain ⟨out, hout⟩ := Concrete.IntegratedCore.DischargeTransfer.encode_issued_isSome batch
    simp [ha, ConcreteSpec.Admission.InputBatch.encodeIssued_eq_encode, hout, Bind.bind, Except.bind, Pure.pure, Except.pure] at h
  | error e' =>
    simp only [ha, Bind.bind, Except.bind, Except.error.injEq] at h
    subst h
    unfold ConcreteSpec.Admission.admitInput at ha
    split at ha
    · rename_i heq; rw [hdec] at heq; cases heq
    · rename_i v' heq
      rw [hdec] at heq; cases heq
      split at ha
      · cases ha
      · rename_i reason rejected
        split at ha
        · cases ha; exact ⟨_, rfl⟩
        · rename_i rendered
          have checked : ConcreteSpec.checkProgramWith .static v.program = .error reason := by
            rw [ConcreteSpec.Admission.admitView_eq] at rejected
            unfold ConcreteSpec.Admission.admitProgram ConcreteSpec.Admission.admitProgramAs at rejected
            split at rejected
            · cases rejected
            · cases rejected
              simpa only [ConcreteSpec.checkProgramIndexed_eq] using
                (show ConcreteSpec.checkProgramIndexed .static v.program = .error reason from by assumption)
          obtain ⟨d, hd⟩ :=
            Concrete.IntegratedCore.DischargeTransfer.render_of_checkProgramWith_error .static v slots checked
          rw [hd] at rendered; cases rendered

/-- **Every error of registered Slice 1 admission is the refusal it owes.** On a ready Slice 1
source the registered admission run fails only with `.refused r`, and `r` is
`FirstApplicableRefusal src r`; it never reports a fragment mismatch, a missing location or
unmapped evidence. -/
theorem admissionEntry_one_error {profile : Profile} (passes : Passes sliceOne profile)
    (implementation : passes.checkCore = ConcreteSpec.Admission.checkInput)
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (src : ConcreteSpec.Surface1.SourceProgram)
    (ready : (AdmissionInput.pending project (.one src) rfl : AdmissionInput (sliceLanguage sliceOne)).Ready
      sliceOne)
    {e : AdmissionFailure}
    (ran : (passes.admissionEntry sliceOne).run (.pending project (.one src) rfl) = .error e) :
    ∃ r, e = .refused r ∧ FirstApplicableRefusal src r := by
  suffices h : ∃ r, e = .refused r by
    obtain ⟨r, rfl⟩ := h
    exact ⟨r, rfl, (admissionEntry_one_error_iff passes implementation project src r).mp ran⟩
  have hrun : (passes.admissionEntry sliceOne).run (.pending project (.one src) rfl) =
      (do
        let prepared ← (match SurfacePreparation.prepareSurface1 src .admission with
          | .error issue => Except.error issue
          | .ok body => .ok (CoreInput.ofPrepared project (.one body) rfl :
              CoreInput (sliceLanguage sliceOne))).mapError AdmissionFailure.refused
        (passes.checkCore prepared).map fun discharges => (⟨prepared, discharges⟩ : Admitted _)) := by
    change (do
      let prepared ← ((AdmissionInput.pending project (.one src) rfl :
        AdmissionInput (sliceLanguage sliceOne)).prepare .admission).mapError AdmissionFailure.refused
      (passes.checkCore prepared).map fun discharges => (⟨prepared, discharges⟩ : Admitted _)) = _
    rw [AdmissionInput.prepare_pending_one]
    rfl
  rw [hrun, implementation] at ran
  cases hprep : SurfacePreparation.prepareSurface1 src .admission with
  | error cause =>
    simp only [hprep, Except.mapError, Bind.bind, Except.bind, Except.error.injEq] at ran
    exact ⟨cause, ran.symm⟩
  | ok p =>
    let input : CoreInput (sliceLanguage sliceOne) := CoreInput.ofPrepared project (.one p) rfl
    have hdec : input.decode = .ok (.one p) :=
      CoreInput.ofPrepared_decode project (.one p) rfl
    have hrep := (input.decode_iff (.one p)).mp hdec
    have hprepared : (AdmissionInput.pending project (.one src) rfl :
        AdmissionInput (sliceLanguage sliceOne)).prepare .admission = .ok input := by
      rw [AdmissionInput.prepare_pending_one, hprep]
    obtain ⟨hwf, -⟩ := ready.prepared hprepared
    simp only [hprep, Except.mapError, Bind.bind, Except.bind] at ran
    change (ConcreteSpec.Admission.checkInput input).map _ = _ at ran
    cases hchk : ConcreteSpec.Admission.checkInput input with
    | ok _ => simp [hchk, Except.map] at ran
    | error e' =>
      simp only [hchk, Except.map, Except.error.injEq] at ran
      subst ran
      exact checkInput_error_refused hdec (hrep.slotsWF hwf.2.2) hchk

/-- Every checked error on a ready Slice 1 source is the rendered static refusal. -/
theorem admissionEntry_one_failure_iff {profile : Profile} (passes : Passes sliceOne profile)
    (implementation : passes.checkCore = ConcreteSpec.Admission.checkInput)
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (src : ConcreteSpec.Surface1.SourceProgram)
    (ready : (AdmissionInput.pending project (.one src) rfl : AdmissionInput (sliceLanguage sliceOne)).Ready
      sliceOne)
    (e : AdmissionFailure) :
    (passes.admissionEntry sliceOne).run (.pending project (.one src) rfl) = .error e ↔
      ∃ r, e = .refused r ∧ FirstApplicableRefusal src r .static := by
  refine ⟨admissionEntry_one_error passes implementation project src ready, ?_⟩
  rintro ⟨r, rfl, owed⟩
  exact (admissionEntry_one_error_iff passes implementation project src r).mpr owed

/-- Every unchecked error on a ready Slice 1 source is the rendered runtime refusal. -/
theorem unchecked_one_failure_iff
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (src : ConcreteSpec.Surface1.SourceProgram)
    (ready : (AdmissionInput.pending project (.one src) rfl : AdmissionInput (sliceLanguage sliceOne)).Ready
      sliceOne)
    (e : StageFailure) :
    ((eligibilityEntry _ sliceOne).run
        (.pending project (.one src) rfl : AdmissionInput (sliceLanguage sliceOne)) >>=
      (typingEntry _ sliceOne).run) = .error e ↔
      ∃ r, e = .admission (.refused r) ∧ FirstApplicableRefusal src r .runtime := by
  unfold FirstApplicableRefusal
  simp only [← AdmissionView.render_eq_some_iff]
  simp only [← ConcreteSpec.Proofs.Surface1Preparation.prepareSurface1_error_iff src .eligibility]
  change ((((AdmissionInput.pending project (.one src) rfl :
        AdmissionInput (sliceLanguage sliceOne)).prepare .eligibility).mapError
        (fun cause => StageFailure.admission (.refused cause))) >>= (typingEntry _ sliceOne).run) = _ ↔ _
  rw [AdmissionInput.prepare_pending_one]
  rw [SurfacePreparation.prepareSurface1_purpose_indep src .admission .eligibility]
  cases hprep : SurfacePreparation.prepareSurface1 src .eligibility with
  | error cause =>
    simp [Except.mapError, Bind.bind, Except.bind, eq_comm]
  | ok p =>
    let core : CoreInput (sliceLanguage sliceOne) := CoreInput.ofPrepared project (.one p) rfl
    let v := AdmissionView.one p
    have hdec : core.decode = .ok v :=
      CoreInput.ofPrepared_decode project (.one p) rfl
    have hprepared : (AdmissionInput.pending project (.one src) rfl :
        AdmissionInput (sliceLanguage sliceOne)).prepare .eligibility = .ok core := by
      rw [AdmissionInput.prepare_pending_one, hprep]
    have slots := ((core.decode_iff v).mp hdec).slotsWF (ready.prepared hprepared).1.2.2
    have htyping : (typingEntry _ sliceOne).run core =
        ((core.checkStatic).map (fun _ => core)).mapError StageFailure.admission := rfl
    simp only [Except.mapError, Bind.bind, Except.bind]
    change (typingEntry _ sliceOne).run core = _ ↔ _
    rw [htyping]
    rw [CoreInput.checkStatic_eq]
    rw [hdec]
    simp only [ConcreteSpec.checkProgramIndexed_eq]
    simp only [Except.mapError, Bind.bind, Except.bind, reduceCtorEq, false_or, Except.ok.injEq,
      exists_and_left, exists_eq_left', ← ConcreteSpec.checkProgramWith_error_iff_refused .runtime]
    cases hc : ConcreteSpec.checkProgramWith .runtime v.program with
    | ok _ =>
      simp [Except.map, Pure.pure, Except.pure]
    | error fault =>
      obtain ⟨cause, rendered⟩ :=
        Concrete.IntegratedCore.DischargeTransfer.render_of_checkProgramWith_error .runtime v slots hc
      simp [Except.map, AdmissionView.failure, v] at rendered ⊢
      simp [rendered, eq_comm]

private theorem runtime_of_static_error {p : ConcreteSpec.Program} {r : ConcreteSpec.Admission.Refusal}
    (hs : ConcreteSpec.checkProgramWith .static p = .error r)
    (hne : ∀ k locus, r ≠ .atPosition k locus .additionOverflowUnproven) :
    ConcreteSpec.checkProgramWith .runtime p = .error r := by
  have split := ConcreteSpec.checkProgramWith_policy_split p
  change (match ConcreteSpec.checkProgramWith .static p with
    | .ok _ => _ | .error (.atPosition k _ .additionOverflowUnproven) => _ | .error r => _) at split
  rw [hs] at split
  cases r with
  | atPosition k locus reason =>
    cases reason <;> first | exact absurd rfl (hne _ _) | exact split
  | _ => exact split

private theorem runtime_after_evidence {p : ConcreteSpec.Program} {k : Nat}
    {locus : ConcreteSpec.Admission.Locus}
    (hs : ConcreteSpec.checkProgramWith .static p = .error (.atPosition k locus .additionOverflowUnproven))
    {r : ConcreteSpec.Admission.Refusal} (hr : ConcreteSpec.checkProgramWith .runtime p = .error r) :
    ∃ k' locus' reason', r = .atPosition k' locus' reason' ∧ k < k' := by
  have split := ConcreteSpec.checkProgramWith_policy_split p
  change (match ConcreteSpec.checkProgramWith .static p with
    | .ok _ => _ | .error (.atPosition k _ .additionOverflowUnproven) => _ | .error r => _) at split
  rw [hs] at split
  exact split r hr

private theorem runtime_of_static_ok {p : ConcreteSpec.Program} {ds}
    (hs : ConcreteSpec.checkProgramWith .static p = .ok ds) :
    ConcreteSpec.checkProgramWith .runtime p = .ok [] := by
  have split := ConcreteSpec.checkProgramWith_policy_split p
  change (match ConcreteSpec.checkProgramWith .static p with
    | .ok _ => _ | .error (.atPosition k _ .additionOverflowUnproven) => _ | .error r => _) at split
  rw [hs] at split
  exact split

/-- **The registered Slice 1 routes agree.** The checked route (`admission`) and the unchecked
route (`eligibility` then `typing`) share preparation, so a preparation refusal is the same payload
on both. After preparation they run the same Core checker under the two arithmetic policies over
the same prepared view: checked success is unchecked success on the same Core input; a checked
refusal owed for any reason other than missing arithmetic evidence is the unchecked refusal,
with exactly the same rendered payload; and after a checked refusal for missing evidence at
position `k`, the unchecked route either succeeds or refuses with the Core refusal the runtime
policy owes, at a position strictly after `k`. -/
theorem routes_one_agree {profile : Profile} (passes : Passes sliceOne profile)
    (implementation : passes.checkCore = ConcreteSpec.Admission.checkInput)
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (src : ConcreteSpec.Surface1.SourceProgram)
    (ready : (AdmissionInput.pending project (.one src) rfl : AdmissionInput (sliceLanguage sliceOne)).Ready
      sliceOne) :
    let input : AdmissionInput (sliceLanguage sliceOne) := .pending project (.one src) rfl
    let checked := (passes.admissionEntry sliceOne).run input
    let unchecked := (eligibilityEntry _ sliceOne).run input >>= (typingEntry _ sliceOne).run
    (∀ cause, SurfacePreparation.prepareSurface1 src = .error cause →
      checked = .error (.refused cause) ∧ unchecked = .error (.admission (.refused cause))) ∧
    ∀ p, SurfacePreparation.prepareSurface1 src = .ok p →
      let core : CoreInput (sliceLanguage sliceOne) := CoreInput.ofPrepared project (.one p) rfl
      let v := AdmissionView.one p
      (∀ out, checked = .ok out → out.core = core ∧ unchecked = .ok core) ∧
      ∀ reason, ConcreteSpec.CoreRefused .static v.program reason →
        ((∀ k locus, reason ≠ .atPosition k locus .additionOverflowUnproven) →
          ∃ cause, v.render reason = some cause ∧ checked = .error (.refused cause) ∧
            unchecked = .error (.admission (.refused cause))) ∧
        (∀ k locus, reason = .atPosition k locus .additionOverflowUnproven →
          (∃ cause, v.render reason = some cause ∧ checked = .error (.refused cause)) ∧
          ∀ e, unchecked = .error e →
            ∃ k' locus' reason' cause', k < k' ∧
              ConcreteSpec.CoreRefused .runtime v.program (.atPosition k' locus' reason') ∧
              v.render (.atPosition k' locus' reason') = some cause' ∧ e = .admission (.refused cause')) := by
  intro input checked unchecked
  have hrun : checked =
      (do
        let prepared ← (match SurfacePreparation.prepareSurface1 src .admission with
          | .error issue => Except.error issue
          | .ok body => .ok (CoreInput.ofPrepared project (.one body) rfl :
              CoreInput (sliceLanguage sliceOne))).mapError AdmissionFailure.refused
        (passes.checkCore prepared).map fun discharges => (⟨prepared, discharges⟩ : Admitted _)) := by
    change (do
      let prepared ← ((AdmissionInput.pending project (.one src) rfl :
        AdmissionInput (sliceLanguage sliceOne)).prepare .admission).mapError AdmissionFailure.refused
      (passes.checkCore prepared).map fun discharges => (⟨prepared, discharges⟩ : Admitted _)) = _
    rw [AdmissionInput.prepare_pending_one]
    rfl
  rw [implementation] at hrun
  have hunchecked : unchecked =
      ((match SurfacePreparation.prepareSurface1 src .eligibility with
          | .error issue => Except.error issue
          | .ok body => .ok (CoreInput.ofPrepared project (.one body) rfl :
              CoreInput (sliceLanguage sliceOne))).mapError fun cause => StageFailure.admission (.refused cause))
        >>= (typingEntry _ sliceOne).run := by
    change ((((AdmissionInput.pending project (.one src) rfl :
        AdmissionInput (sliceLanguage sliceOne)).prepare .eligibility).mapError
        (fun cause => StageFailure.admission (.refused cause))) >>= (typingEntry _ sliceOne).run) = _
    rw [AdmissionInput.prepare_pending_one]
    rfl
  refine ⟨fun cause hprep => ?_, fun p hprep => ?_⟩
  · have hprep' : SurfacePreparation.prepareSurface1 src .eligibility = .error cause := hprep
    rw [hrun, hunchecked]
    simp [hprep, hprep', Except.mapError, Bind.bind, Except.bind]
  · intro core v
    have hprep' : SurfacePreparation.prepareSurface1 src .eligibility = .ok p := hprep
    have hdec : core.decode = .ok v :=
      CoreInput.ofPrepared_decode project (.one p) rfl
    have hrep := (core.decode_iff v).mp hdec
    have hprepared : input.prepare .admission = .ok core := by
      dsimp only [input]
      rw [AdmissionInput.prepare_pending_one, hprep]
    have slots := hrep.slotsWF (ready.prepared hprepared).1.2.2
    have hchecked : checked = (ConcreteSpec.Admission.checkInput core).map
        (fun discharges => (⟨core, discharges⟩ : Admitted _)) := by
      rw [hrun]; simp [hprep, Except.mapError, Bind.bind, Except.bind, core]
    have hstatic : ∀ r, ConcreteSpec.checkProgramWith .runtime v.program = r →
        unchecked = (r.mapError fun reason => StageFailure.admission (v.failure reason)).map
          (fun _ => core) := by
      rintro r rfl
      have htyping : ∀ i : CoreInput (sliceLanguage sliceOne), (typingEntry _ sliceOne).run i =
          if i.slice = sliceOne then (i.checkStatic.map (fun _ => i)).mapError StageFailure.admission
          else .error (.invalidInput ⟨``CoreInput.slice, 1⟩) := fun _ => rfl
      rw [hunchecked]
      cases hr : ConcreteSpec.checkProgramWith .runtime v.program <;>
        simp [hprep', hr, hdec, htyping, CoreInput.checkStatic_eq, core, Except.mapError, Except.map,
          Bind.bind, Except.bind, Pure.pure, Except.pure] <;> rfl
    refine ⟨fun out hout => ?_, fun reason hcore => ?_⟩
    · have hok : ∃ ds, ConcreteSpec.checkProgramWith .static v.program = .ok ds := by
        cases hs : ConcreteSpec.checkProgramWith .static v.program with
        | ok ds => exact ⟨ds, rfl⟩
        | error r =>
          obtain ⟨c, hc⟩ :=
            Concrete.IntegratedCore.DischargeTransfer.render_of_checkProgramWith_error .static v slots hs
          rw [hchecked, ConcreteSpec.Admission.checkInput_of_checkProgram_error hdec hs hc] at hout
          cases hout
      obtain ⟨ds, hds⟩ := hok
      have same : out.core = core := by
        rw [hchecked] at hout
        cases hc : ConcreteSpec.Admission.checkInput core <;> simp [hc, Except.map] at hout
        subst out
        rfl
      rw [hstatic _ (runtime_of_static_ok hds)]
      exact ⟨same, rfl⟩
    · have hs := (ConcreteSpec.checkProgramWith_error_iff_refused .static v.program reason).mpr hcore
      obtain ⟨c, hc⟩ :=
        Concrete.IntegratedCore.DischargeTransfer.render_of_checkProgramWith_error .static v slots hs
      have hck : checked = .error (.refused c) := by
        rw [hchecked, ConcreteSpec.Admission.checkInput_of_checkProgram_error hdec hs hc]; rfl
      refine ⟨fun hne => ⟨c, hc, hck, ?_⟩, fun k locus heq => ⟨⟨c, hc, hck⟩, fun e he => ?_⟩⟩
      · rw [hstatic _ (runtime_of_static_error hs hne)]
        simp [AdmissionView.failure, hc, Except.mapError, Except.map]
      · subst heq
        cases hr : ConcreteSpec.checkProgramWith .runtime v.program with
        | ok ds =>
          rw [hstatic _ hr] at he; simp [Except.mapError, Except.map] at he
        | error r =>
          obtain ⟨k', locus', reason', rfl, hk⟩ := runtime_after_evidence hs hr
          obtain ⟨c', hc'⟩ :=
            Concrete.IntegratedCore.DischargeTransfer.render_of_checkProgramWith_error .runtime v slots hr
          rw [hstatic _ hr] at he
          simp only [Except.mapError, Except.map, AdmissionView.failure, hc', Except.error.injEq] at he
          exact ⟨k', locus', reason', c', hk,
            (ConcreteSpec.checkProgramWith_error_iff_refused .runtime v.program _).mp hr, hc', he.symm⟩

/-- Production checked-route Core-to-MIR lowering (`Admitted` → `MIR`). -/
abbrev lowerCore {slice : Slice} {profile : Profile} :
    Admitted (sliceLanguage slice) → Except StageFailure (MIR (sliceLoweringLanguage slice) profile) :=
  Concrete.Core.LowerMIR.lowerCore

/-- Production unchecked-route Core-to-MIR lowering (`CoreInput` → `MIR`). -/
abbrev lowerUnchecked {slice : Slice} {profile : Profile} :
    CoreInput (sliceLanguage slice) → Except StageFailure (MIR (sliceLoweringLanguage slice) profile) :=
  Concrete.Core.LowerMIR.lowerUnchecked

/-- Universal stage validation for the checked `lowerCore` edge in `Registry`. -/
theorem lowerCore_validated {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (implementation : passes.lowerCore = lowerCore) :
    (registry passes).lowerCore.Validated :=
  Concrete.Core.LowerMIR.lowerCore_validated passes implementation

/-- Constructive stage validation for `passes.lowerUncheckedEntry` (independent of
`registry`, zero `Classical.choice`). -/
theorem lowerUncheckedEntry_validated {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (implementation : passes.lowerUnchecked = lowerUnchecked) :
    passes.lowerUncheckedEntry.Validated :=
  Concrete.Core.LowerMIR.lowerUncheckedEntry_validated passes implementation

/-- Universal stage validation for the unchecked `lowerUnchecked` edge in `Registry`. -/
theorem lowerUnchecked_validated {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (implementation : passes.lowerUnchecked = lowerUnchecked) :
    (registry passes).lowerUnchecked.Validated :=
  Concrete.Core.LowerMIR.lowerUnchecked_validated passes implementation

/-- Full stage soundness (`Stage.Sound`) for the checked `lowerCore` edge. -/
theorem lowerCore_sound {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (implementation : passes.lowerCore = lowerCore) :
    Stage.Sound passes .lowerCore :=
  Concrete.Core.LowerMIR.lowerCore_sound passes implementation

/-- Full stage soundness (`Stage.Sound`) for the unchecked `lowerUnchecked` edge. -/
theorem lowerUnchecked_sound {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (implementation : passes.lowerUnchecked = lowerUnchecked) :
    Stage.Sound passes .lowerUnchecked :=
  Concrete.Core.LowerMIR.lowerUnchecked_sound passes implementation

-- `RoutePipeline.mk` is private to `Concrete.Interfaces.Pipeline` and cannot be forged outside it.
/--
error: Unknown constant `Concrete.Interfaces.RoutePipeline.mk`
-/
#guard_msgs (error, drop info) in
#check fun (p : Pipeline Source (BackendOutput ⟨.lcb, .x86_64Linux, 8, 4096, 1000000⟩)) =>
  (RoutePipeline.mk p : RoutePipeline slice0 ⟨.lcb, .x86_64Linux, 8, 4096, 1000000⟩ .checked)

section LCB

open LeanCompilerBackend.Verified
open ConcreteSpec.Core.SourcePathSpan (Project File)

/-- A word in the exit-status range is observed as a return. -/
theorem lcb_return_word {profile : Profile} {Event : Type} (project : Project) (output : LCBInput profile)
    (state : Source.State) (status : UInt8)
    (step : Source.step output.body state = .ok (.returned (.word (BitVec.ofNat 32 status.toNat)))) :
    (LCBInput.Execution (profile := profile) Event project).result output (some state)
      (.returned status ByteArray.empty) := by
  change Backend.lcbTerminalFor _ _ output (some state) = _
  unfold Backend.lcbTerminalFor
  dsimp only [Bind.bind, Option.bind]
  rw [step]
  change (if (BitVec.ofNat 32 status.toNat).toNat < 256 then
    some (ConcreteSpec.Transition.Observation.returned (UInt8.ofNat (BitVec.ofNat 32 status.toNat).toNat) ByteArray.empty)
    else _) = _
  have bounded : status.toNat < 256 := status.toFin.isLt
  simp only [BitVec.toNat_ofNat, Nat.mod_eq_of_lt (show status.toNat < 2 ^ 32 by omega),
    ite_eq_left bounded, UInt8.ofNat_toNat]

/-- A trap word indexes the exact table. The observation takes its kind,
diagnostic site and stderr bytes from the indexed origin in the issuing project. -/
theorem lcb_trap_word {profile : Profile} {Event : Type} (project : Project) (output : LCBInput profile)
    (state : Source.State) (index : TrapIndex) (entry : TrapEntry) (file : File)
    (inWord : 256 + index.index < 2 ^ 32)
    (entryAt : output.sites[index.index]? = some entry)
    (fileAt : project.files[entry.origin.lexical.file.index]? = some file)
    (step : Source.step output.body state =
      .ok (.returned (.word (BitVec.ofNat 32 (256 + index.index))))) :
    (LCBInput.Execution (profile := profile) Event project).result output (some state)
      (.trapped 134 entry.kind
        ⟨⟨entry.origin.operation.id⟩, ⟨file.path.render.text, entry.origin.lexical.line, entry.origin.lexical.col⟩⟩
        (trapDiagnostic project entry.kind entry.origin.operation entry.origin.lexical)) := by
  change Backend.lcbTerminalFor _ _ output (some state) = _
  unfold Backend.lcbTerminalFor
  dsimp only [Bind.bind, Option.bind]
  rw [step]
  change (if (BitVec.ofNat 32 (256 + index.index)).toNat < 256 then _ else
    (output.sites[(BitVec.ofNat 32 (256 + index.index)).toNat - 256]?).bind _) = _
  have trapRange : ¬ 256 + index.index < 256 := by omega
  have slot : 256 + index.index - 256 = index.index := by omega
  simp only [BitVec.toNat_ofNat, Nat.mod_eq_of_lt inWord, ite_eq_right trapRange, slot,
    entryAt, Option.bind_some]
  have hFileAt : project.fileAt entry.origin.lexical.file = some file := by
    rw [ConcreteSpec.Core.SourcePathSpan.Project.fileAt, ← Array.getElem?_toList]
    exact fileAt
  simp only [runtimeSite, trapDiagnostic, hFileAt, Bind.bind, Option.bind,
    Pure.pure, Option.map_some, Option.getD_some]

end LCB

end Concrete.IntegratedCore
