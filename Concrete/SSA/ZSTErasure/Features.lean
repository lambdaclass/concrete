import Concrete.SSA.ZSTErasure.Projection

/-!
# Zero-sized erasure at the backend feature scan

The projection only filters block bodies and local declarations (`erase_eq_filterBodies`), so the
BIR builder builds it to the input's BIR with the same bodies and locals filtered
(`build_erase`), and the backend scanner finds no unsupported feature in it that it does not
find in the input at a non-instruction position or at an operation the projection keeps
(`Interfaces.featureCandidates_filterBodies`).

The fragment the erasure is for is stated on the input's BIR (`UnsupportedOnlyErased`): every
backend feature the profile does not support lies at an instruction, and every instruction at
which one lies belongs to a component of the certificate. On that fragment a released projection
builds to well-formed BIR with no unsupported feature (`release_supported`). Whether discovery
proposes, and the checks release, a certificate that covers every such instruction is not
stated here; `Driver/Slice1` controls it on fixtures.
-/

namespace Concrete.SSA.ZSTErasure

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

/-- The projection filters function bodies and locals and nothing else in the functions. -/
theorem erase_eq_filterBodies (certificate : List ZSTComponent) (ir : SSA lang profile) :
    erase certificate ir = { ir with
      functions := List.map (filterBodies
          (fun fn locals => locals.filter fun entry => !(erasedRoots certificate fn).contains entry.1)
          (fun fn op => (owner certificate fn op).isNone)) ir.functions
      layouts := (erase certificate ir).layouts
      mutableLocals := (erase certificate ir).mutableLocals } :=
  rfl

/-- **The projection builds to the filtered BIR.** When the input builds, the projection along any
certificate builds to the input's BIR with the same bodies and locals filtered. -/
theorem build_erase {ir : SSA lang profile} {input : BIR lang profile}
    (built : Concrete.BIR.Build.build ir = .ok input) (certificate : List ZSTComponent) :
    Concrete.BIR.Build.build (erase certificate ir) = .ok { input with
      functions := List.map (filterBodies
          (fun fn locals => locals.filter fun entry => !(erasedRoots certificate fn).contains entry.1)
          (fun fn op => (owner certificate fn op).isNone)) input.functions
      layouts := (erase certificate ir).layouts
      mutableLocals := (erase certificate ir).mutableLocals } := by
  have within : ir.frameSlots ≤ profile.maxBIRSlots := by
    apply Nat.le_of_not_lt
    intro over
    rw [Concrete.BIR.Build.build_refusal_of_gt over] at built
    cases built
  rw [erase_eq_filterBodies]
  exact Concrete.BIR.Build.build_filterBodies built _ _ _ _
    (Nat.le_trans (erase_frameSlots_le certificate ir) within)

/-- An unsupported cause is covered by `certificate` when it lies at an instruction and every
operation at that position of a function named by the cause belongs to a component of
`certificate`. -/
def ErasedAt (certificate : List ZSTComponent) (input : BIR lang profile)
    (cause : FeatureCause profile) : Prop :=
  match cause.position with
  | .instruction blockId index =>
    ∀ row ∈ input.functions, row.1 = cause.fn → ∀ block ∈ row.2.2.blocks.toList, block.id = blockId →
      ∀ op ∈ block.body[index]?, (owner certificate row.1 op).isSome = true
  | _ => False

instance (certificate : List ZSTComponent) (input : BIR lang profile)
    (cause : FeatureCause profile) : Decidable (ErasedAt certificate input cause) := by
  unfold ErasedAt
  split <;> infer_instance

/-- **The erasure's fragment at the backend boundary**, stated on the input's BIR: every backend
feature the profile does not support is covered by `certificate` (`ErasedAt`). -/
def UnsupportedOnlyErased (certificate : List ZSTComponent) (input : BIR lang profile) : Prop :=
  ∀ cause ∈ input.featureCandidates (language := language),
    BackendPolicy.supportsFeature profile.policyProfile cause.feature = false →
      ErasedAt certificate input cause

instance (certificate : List ZSTComponent) (input : BIR lang profile) :
    Decidable (UnsupportedOnlyErased (language := language) certificate input) := by
  unfold UnsupportedOnlyErased
  infer_instance

/-- **No unsupported feature after the projection.** On the fragment, the projection of an input
that builds builds to BIR in which the backend scanner finds nothing unsupported. -/
theorem firstUnsupported_erase {ir : SSA lang profile} {input : BIR lang profile}
    {certificate : List ZSTComponent} (built : Concrete.BIR.Build.build ir = .ok input)
    (fragment : UnsupportedOnlyErased (language := language) certificate input) :
    ∃ output, Concrete.BIR.Build.build (erase certificate ir) = .ok output ∧
      firstUnsupported (language := language) output = none := by
  refine ⟨_, build_erase built certificate, ?_⟩
  unfold firstUnsupported
  rw [List.find?_eq_none]
  intro cause member refused
  have unsupported : BackendPolicy.supportsFeature profile.policyProfile cause.feature = false := by
    simpa using refused
  rcases featureCandidates_filterBodies (bir := input) _ _
      (fun _ _ _ kept => (List.mem_filter.mp kept).1) (by rfl) (by rfl) (by rfl) member unsupported with
    ⟨inInput, notInstruction⟩ | ⟨row, rowMember, _, block, blockMember, index, op, found, keeps,
      source, sourceMember, sourceFn, sourcePosition, sourceFeature⟩
  · have covered := fragment cause inInput unsupported
    unfold ErasedAt at covered
    split at covered
    · rename_i block index position
      exact notInstruction block index position
    · exact covered
  · have covered := fragment source sourceMember (sourceFeature ▸ unsupported)
    unfold ErasedAt at covered
    rw [sourcePosition] at covered
    have erased := covered row rowMember sourceFn.symm block blockMember rfl op found
    rw [Option.isSome_iff_ne_none] at erased
    exact erased (Option.isNone_iff_eq_none.mp keeps)

/-- **Release on the fragment.** A projection released along any certificate from an input that
builds and lies in the certificate's fragment builds to well-formed BIR in which the backend
scanner finds nothing unsupported. -/
theorem release_supported {ir output : SSA lang profile} {input : BIR lang profile}
    {certificate : List ZSTComponent} {witness : Account}
    (released : release language ir certificate = some (output, witness))
    (built : Concrete.BIR.Build.build ir = .ok input)
    (fragment : UnsupportedOnlyErased (language := language) certificate input) :
    ∃ bir, Concrete.BIR.Build.build output = .ok bir ∧ bir.WF (language := language) ∧
      firstUnsupported (language := language) bir = none := by
  obtain ⟨_, projected, formed, _⟩ := release_sound released
  obtain ⟨bir, outputBuilt, supported⟩ := firstUnsupported_erase built fragment
  rw [← projected] at outputBuilt
  exact ⟨bir, outputBuilt, (Concrete.BIR.Build.build_success formed outputBuilt).1, supported⟩

end Concrete.SSA.ZSTErasure
