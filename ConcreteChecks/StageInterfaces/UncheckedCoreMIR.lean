import Concrete.Driver.Refines

/-!
A concrete witness on the registered unchecked Core-to-MIR edge, the production bundle's
`lowerUnchecked` stage applied to the unchecked route's typed Core (`Driver.uncheckedCore`).
For `return 255 + 1;` it pins the lowering, the exact residual origins of the resulting MIR
carrier and that carrier's overflow observation under `Interfaces.MIR.Execution`. The kernel
evaluates the lexer and every stage after the parser; the parser run comes from the certified
sparse engine (`Driver.KernelEval.uncheckedCore_of_sparse`). The expected origin and observation
are derived from the source text and the identity scheme, not read from any stage output.
-/

namespace ConcreteChecks.StageInterfaces.UncheckedCoreMIR

open Concrete Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

/-- A single-file project holding `text` as `main.con`, as `Stages.Input.load` builds it. -/
private def sourceOf (text : String) : Source :=
  ⟨Project.singleton mainSourcePath (SourceText.ofBytes text.toUTF8.toList), ⟨0⟩, slice0⟩

private abbrev profile : Profile := Driver.productionProfile .lcb .x86_64Linux Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes

private abbrev overflowSource : Source := sourceOf "fn main() -> u8 { return 255 + 1; }"

/-- The origin of the source's single addition, from the source text and the identity scheme:
operation 0 (the first statement, the temporary binding the addition elaborates to), the `+`
token's span (bytes 29..30, line 1, column 30, of file 0), and the evidence key of the first
unnamed binding construct in the standalone entry function. -/
private def plusOrigin : Origin :=
  ⟨⟨0⟩, ⟨⟨0⟩, 29, 30, 1, 30⟩, ⟨.function earlyEntry, (⟨.binding, .unnamed none, []⟩ : KeyConstruct).key []⟩⟩

/-- The overflow observation the source specifies: exit 134, the overflow trap at
`main.con:1:30` naming site 0, and its diagnostic line. -/
private def overflowAnswer : ConcreteSpec.Transition.Observation :=
  .trapped 134 .overflow ⟨⟨0⟩, ⟨"main.con", 1, 30⟩⟩
    "concrete: trap: overflow at main.con:1:30 (site 0)\n".toUTF8

/-- Every instruction check of a MIR carrier with the origin of its instruction, in function,
block and instruction order. -/
private def instructionChecks {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (mir : MIR lang profile) : List (Origin × OperationCheck) :=
  mir.functions.flatMap fun (_, _, graph) => graph.blocks.toList.flatMap fun block =>
    block.body.flatMap fun op => match op.instruction with
      | .op _ _ _ checks _ | .call _ _ _ checks => checks.map (op.origin, ·)
      | _ => []

/-- The residual-check origins of a MIR carrier: the origins of its residual instruction
checks. -/
private def residualOrigins {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (mir : MIR lang profile) : List Origin :=
  ((instructionChecks mir).filter (·.2.disposition == .residual)).map (·.1)

/-- The observation of a MIR carrier from its entry state, if it has one there. -/
private def entryObservation (mir : MIR (sliceLoweringLanguage slice0) profile) :
    Option ConcreteSpec.Transition.Observation :=
  Memory.hostedResult (language := sliceLanguage slice0) (mir.logicalView (language := sliceLanguage slice0))
    (Memory.entryState (language := sliceLanguage slice0) (mir.logicalView (language := sliceLanguage slice0)))

/-- Whether an observation is `overflowAnswer`, field by field. -/
private def isOverflowAnswer : Option ConcreteSpec.Transition.Observation → Bool
  | some (.trapped status kind site stderr) =>
    status == 134 && kind == .overflow && site == ⟨⟨0⟩, ⟨"main.con", 1, 30⟩⟩ &&
      stderr.data == ("concrete: trap: overflow at main.con:1:30 (site 0)\n".toUTF8).data
  | _ => false

/-- The registered unchecked edge on the source's registered typed Core, then the checks: its
instruction checks are exactly one residual overflow check at the addition's origin, and the
carrier's entry observation is the specified overflow. -/
private def edgeCheck : Bool :=
  match Driver.KernelEval.uncheckedCoreSparse (Driver.production profile) overflowSource with
  | some (.ok core) =>
    match (registry (Driver.production profile)).lowerUnchecked.run core with
    | .ok mir =>
      instructionChecks mir == [(plusOrigin, ⟨0, .overflow, .residual⟩)] &&
        residualOrigins mir == [plusOrigin] && isOverflowAnswer (entryObservation mir)
    | .error _ => false
  | _ => false

private theorem isOverflowAnswer_eq {o : Option ConcreteSpec.Transition.Observation}
    (h : isOverflowAnswer o = true) : o = some overflowAnswer := by
  match o, h with
  | some (.trapped status kind site stderr), h =>
    simp only [isOverflowAnswer, Bool.and_eq_true, beq_iff_eq] at h
    obtain ⟨⟨⟨rfl, rfl⟩, rfl⟩, bytes⟩ := h
    have : stderr = "concrete: trap: overflow at main.con:1:30 (site 0)\n".toUTF8 := by
      cases stderr; cases bytes; rfl
    subst this
    rfl

/-- **Unchecked Core-to-MIR witness on the registered edge.** The source's registered
unchecked typed Core lowers, through the production `lowerUnchecked` stage, to a MIR carrier that
satisfies the stage's success contract (`LowersUnchecked`); its instruction checks are exactly one
residual overflow check whose origin is the addition's (`plusOrigin`); and under
`Interfaces.MIR.Execution` it observes the specified overflow trap. Every successful registered
unchecked run of the source has this MIR as its MIR carrier, and such a run exists. -/
theorem uncheckedOverflowMIR :
    ∃ core mir, Driver.uncheckedCore (Driver.production profile) overflowSource = .ok core ∧
      (registry (Driver.production profile)).lowerUnchecked.run core = .ok mir ∧
      (registry (Driver.production profile)).lowerUnchecked.success core mir ∧
      instructionChecks mir = [(plusOrigin, ⟨0, .overflow, .residual⟩)] ∧
      residualOrigins mir = [plusOrigin] ∧
      (MIR.Execution (language := sliceLanguage slice0)).observes mir overflowAnswer ∧
      (∃ c, Driver.carriers (Driver.production profile) .unchecked overflowSource = .ok c) ∧
      ∀ c, Driver.carriers (Driver.production profile) .unchecked overflowSource = .ok c →
        c.mir = mir := by
  have checked : edgeCheck = true := by decide +kernel
  unfold edgeCheck at checked
  cases sparse : Driver.KernelEval.uncheckedCoreSparse (Driver.production profile) overflowSource with
  | none => rw [sparse] at checked; cases checked
  | some result =>
    rw [sparse] at checked
    cases result with
    | error _ => cases checked
    | ok core =>
      have typed := Driver.KernelEval.uncheckedCore_of_sparse sparse
      cases lowered : (registry (Driver.production profile)).lowerUnchecked.run core with
      | error _ => simp [lowered] at checked
      | ok mir =>
        simp only [lowered, Bool.and_eq_true, beq_iff_eq] at checked
        obtain ⟨⟨checks, residual⟩, observed⟩ := checked
        -- The carriers of the unchecked run, which succeeds.
        have ran : (Driver.run (Driver.production profile) .unchecked overflowSource).isOk = true :=
          Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)
        have carried : ∃ c, Driver.carriers (Driver.production profile) .unchecked overflowSource = .ok c := by
          rw [← Driver.carriers_output] at ran
          cases h : Driver.carriers (Driver.production profile) .unchecked overflowSource with
          | error _ => rw [h] at ran; cases ran
          | ok c => exact ⟨c, rfl⟩
        obtain ⟨c, hc⟩ := carried
        obtain ⟨core', typed', lowered', success⟩ := Driver.carriers_unchecked_mir hc
        rw [typed] at typed'; cases typed'
        rw [lowered] at lowered'; cases lowered'
        refine ⟨core, c.mir, typed, lowered, success, checks, residual, ?_, ⟨c, hc⟩, ?_⟩
        · have entry := isOverflowAnswer_eq observed
          exact ⟨_, ⟨_, rfl, .nil _⟩, entry⟩
        · intro c' hc'
          rw [hc] at hc'; cases hc'; rfl

/-- Control for the residual-origin projection: on the registered checked edge (`lowerCore` on
the registered front end's admitted Core), the admitted addition of `return 20 + 22;` keeps its
one instruction check, discharged, and contributes no residual origin. -/
private def checkedEdgeCheck : Bool :=
  match Driver.KernelEval.frontSparse (Driver.production profile)
      (sourceOf "fn main() -> u8 { return 20 + 22; }") with
  | some (.ok admitted) =>
    match (registry (Driver.production profile)).lowerCore.run admitted with
    | .ok mir =>
      (instructionChecks mir).map (·.2) == [⟨0, .overflow, .discharged⟩] && residualOrigins mir == []
    | .error _ => false
  | _ => false

example : checkedEdgeCheck = true := by decide +kernel

end ConcreteChecks.StageInterfaces.UncheckedCoreMIR
