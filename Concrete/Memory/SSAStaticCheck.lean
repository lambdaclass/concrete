import Concrete.Interfaces.Pipeline
import Concrete.Validation.RegisterFormation

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Register placement preserves declared materialized locals. The source
storage table can also contain unused keys without a local declaration. -/
structure FrameCompat (memory : Memory lang profile) (ssa : SSA lang profile) (fn : FnId) : Prop where
  types : ∀ p ty, memory.rootType fn p = some ty → memory.classAt fn p = some .materialized →
    (ssa.regView (language := language)).metaView.rootType fn p = some ty
  classes : ∀ p ty, memory.rootType fn p = some ty → memory.classAt fn p = some .materialized →
    (ssa.regView (language := language)).metaView.classAt fn p = some .materialized
  layouts : ∀ p, (ssa.regView (language := language)).metaView.layoutAt fn p = memory.layoutAt fn p
  mutable : ∀ p ty, memory.rootType fn p = some ty → memory.classAt fn p = some .materialized →
    ((AList.lookup (ssa.regView (language := language)).metaView.mutableLocals fn).getD []).contains p =
      ((AList.lookup memory.mutableLocals fn).getD []).contains p

end Concrete.Memory.SSARenaming

namespace Concrete.Memory.SSAStaticCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Memory.SSARenaming (FrameCompat)

abbrev Mem (slice : Slice) (profile : Profile) := Memory (sliceLoweringLanguage slice) profile
abbrev Reg (slice : Slice) (profile : Profile) := SSA (sliceLoweringLanguage slice) profile

variable {slice : Slice} {profile : Profile}

def checkOrigins (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  s.origins.all (fun origin => decide (origin ∈ m.origins)) &&
    m.origins.all (fun origin => decide (origin ∈ s.origins))

theorem checkOrigins_iff (m : Mem slice profile) (s : Reg slice profile) :
    checkOrigins m s = true ↔ PreservesOrigins m.origins s.origins := by
  simp [checkOrigins, PreservesOrigins]

private theorem project_entries_injective {a b : Project} (h : a.entries = b.entries) : a = b := by
  cases a
  cases b
  cases h
  simp_all

private def projectEq (a b : Project) : Decidable (a = b) :=
  decidable_of_iff (a.entries = b.entries) ⟨project_entries_injective, congrArg Project.entries⟩

private def signatureEq (a b : FunctionSignature EarlyTy) : Decidable (a = b) :=
  decidable_of_iff (a.parameters = b.parameters ∧ a.result = b.result) (by
    cases a
    cases b
    simp)

def checkHeader (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  letI : DecidableEq Project := projectEq
  letI := (sliceLanguage slice).typeDecidableEq
  letI : DecidableEq (FunctionSignature (sliceLanguage slice).operands.Ty) := signatureEq
  decide (s.project = m.project) && decide (s.entry = m.entry) &&
    decide (s.layouts = m.layouts) && decide (s.signatures = m.signatures) &&
    decide (s.declarations = m.declarations)

theorem checkHeader_iff (m : Mem slice profile) (s : Reg slice profile) :
    checkHeader m s = true ↔
      s.project = m.project ∧ s.entry = m.entry ∧ s.layouts = m.layouts ∧
        s.signatures = m.signatures ∧ s.declarations = m.declarations := by
  simp [checkHeader, and_assoc]

def checkDefined (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  let keys := List.map Prod.fst m.functions ++ List.map Prod.fst s.functions
  keys.all fun fn => (m.graphAt fn).isSome == (AList.lookup s.functions fn).isSome

theorem checkDefined_iff (m : Mem slice profile) (s : Reg slice profile) :
    checkDefined m s = true ↔
      ∀ fn, (m.graphAt fn).isSome = (AList.lookup s.functions fn).isSome := by
  simp only [checkDefined, List.all_eq_true, beq_iff_eq]
  refine ⟨fun h fn => ?_, fun h fn _ => h fn⟩
  by_cases member : fn ∈ List.map Prod.fst m.functions ++ List.map Prod.fst s.functions
  · exact h fn member
  · have absentM : AList.lookup m.functions fn = none := by
      cases found : AList.lookup m.functions fn with
      | none => rfl
      | some row =>
        exact (member (List.mem_append_left _ (List.mem_map_of_mem (AList.lookup_mem found)))).elim
    have absentS : AList.lookup s.functions fn = none := by
      cases found : AList.lookup s.functions fn with
      | none => rfl
      | some row =>
        exact (member (List.mem_append_right _ (List.mem_map_of_mem (AList.lookup_mem found)))).elim
    simp [Memory.graphAt, absentM, absentS]

def checkFrameCompat (m : Mem slice profile) (s : Reg slice profile) (fn : FnId) : Bool :=
  letI := (sliceLanguage slice).typeDecidableEq
  let view := (s.regView (language := sliceLanguage slice)).metaView
  ((AList.lookup m.functions fn).map Prod.fst).getD [] |>.all fun (root, ty) =>
    if m.classAt fn root = some .materialized ∧ m.rootType fn root = some ty then
      decide (view.rootType fn root = some ty) &&
        decide (view.classAt fn root = some .materialized) &&
        (((AList.lookup view.mutableLocals fn).getD []).contains root ==
          ((AList.lookup m.mutableLocals fn).getD []).contains root)
    else true

theorem checkFrameCompat_sound {m : Mem slice profile} {s : Reg slice profile} {fn : FnId}
    (header : checkHeader m s = true) (checked : checkFrameCompat m s fn = true) :
    FrameCompat (language := sliceLanguage slice) m s fn := by
  have facts root ty (declared : m.rootType fn root = some ty)
      (materialized : m.classAt fn root = some .materialized) :
      let view := (s.regView (language := sliceLanguage slice)).metaView
      view.rootType fn root = some ty ∧ view.classAt fn root = some .materialized ∧
        ((AList.lookup view.mutableLocals fn).getD []).contains root =
          ((AList.lookup m.mutableLocals fn).getD []).contains root := by
    have member : (root, ty) ∈ ((AList.lookup m.functions fn).map Prod.fst).getD [] := by
      unfold Memory.rootType at declared
      cases h : AList.lookup m.functions fn with
      | none => simp [h] at declared
      | some row =>
        simp only [h] at declared
        exact AList.lookup_mem declared
    have row := List.all_eq_true.mp checked (root, ty) member
    simpa [materialized, declared, and_assoc] using row
  refine ⟨fun p ty d c => (facts p ty d c).1, fun p ty d c => (facts p ty d c).2.1, ?_,
    fun p ty d c => (facts p ty d c).2.2⟩
  intro p
  unfold Memory.layoutAt
  change (AList.lookup s.layouts fn >>= fun table => AList.lookup table p) = _
  rw [(checkHeader_iff m s).mp header |>.2.2.1]

def checkStatic (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  checkHeader m s && checkOrigins m s && checkDefined m s &&
    m.functions.all (fun row => checkFrameCompat m s row.1) &&
    decide (s.mutableLocals = m.materializedMutableLocals)

structure StaticFacts (m : Mem slice profile) (s : Reg slice profile) : Prop where
  header : s.project = m.project ∧ s.entry = m.entry ∧ s.layouts = m.layouts ∧
    s.signatures = m.signatures ∧ s.declarations = m.declarations
  origins : PreservesOrigins m.origins s.origins
  defined : ∀ fn, (m.graphAt fn).isSome = (AList.lookup s.functions fn).isSome
  compat : ∀ fn, (m.graphAt fn).isSome → FrameCompat (language := sliceLanguage slice) m s fn
  mutable : s.mutableLocals = m.materializedMutableLocals

theorem checkStatic_sound {m : Mem slice profile} {s : Reg slice profile}
    (checked : checkStatic m s = true) : StaticFacts m s := by
  simp only [checkStatic, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true] at checked
  obtain ⟨⟨⟨⟨header, origins⟩, defined⟩, compat⟩, mutable⟩ := checked
  refine ⟨(checkHeader_iff m s).mp header, (checkOrigins_iff m s).mp origins,
    (checkDefined_iff m s).mp defined, ?_, mutable⟩
  intro fn present
  cases found : AList.lookup m.functions fn with
  | none => simp [Memory.graphAt, found] at present
  | some row => exact checkFrameCompat_sound header (compat (fn, row) (AList.lookup_mem found))

#guard_msgs (drop info) in #print axioms checkOrigins.eq_1
#guard_msgs (drop info) in #print axioms projectEq.eq_1
#guard_msgs (drop info) in #print axioms signatureEq.eq_1
#guard_msgs (drop info) in #print axioms checkHeader.eq_1
#guard_msgs (drop info) in #print axioms checkDefined.eq_1
#guard_msgs (drop info) in #print axioms checkFrameCompat.eq_1
#guard_msgs (drop info) in #print axioms checkStatic.eq_1

end Concrete.Memory.SSAStaticCheck
