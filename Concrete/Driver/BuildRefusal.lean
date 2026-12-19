import Concrete.Driver.Bytes
import Concrete.Driver.SourceLimits

/-!
# What `concrete build` refuses before the stack policy

`Driver.build` is the registered chain. `concrete build` (`Driver.selectBuild`) makes three more checks of
the program, and a refusal certificate must respect their order: an earlier check's refusal is the build's
refusal, whatever a later one would say. For one backend, on a loaded input and a manifest that resolves,
the order is:

1. `earlyRefusal`: the `.con` rule of the `SOURCE` argument (`conFile`), which every input
   `BuildBytes.load` gives passes (`earlyRefusal_loaded`), and the token and nesting limits
   (`sourceLimitRefusal`);
2. the source phase (`sourcePhase`), with 1 the source stage (`sourceStage`);
3. the target phase at the production profile;
4. on LCB, the body assembly (`assemblyRefusal`, `EmitLCB.assemble`);
5. the stack policy (`Concrete.Driver.StackPolicy`).

`buildRefusal` is the first refusal of 1 to 4. `KernelEval.phasesSparse` evaluates the same order with the
sparse parse (`KernelEval.phasesSparse_sound`); refusal replay and its producer run it. The kernel does not
reduce the assembly the pinned backend's compatibility emitter makes for a Linux target
(`Concrete.Evidence.Codecs`, header), so there only compiled code evaluates check 4.

Not in this order, because they read the host and not the program: the canonical-path check, the target
and policy selection, and the native jobs. A build with both backends makes check 3 and 4 of LCB, then
check 3 of LLVM.
-/

namespace Concrete.Driver

open Concrete.Interfaces ConcreteSpec.StageInterface

/-- The refusal before the registered chain runs: the `.con` rule, then the source limits. -/
def earlyRefusal (input : Stages.Input) : Option Refusal :=
  if conFile input.file.path then sourceLimitRefusal input.stageSource else some notConFile

/-- **On what `concrete build` loads, the early refusal is the source limits'**: `selectBuild` checks
exactly those, since loading applied the `.con` rule. -/
theorem earlyRefusal_loaded {bytes : BuildBytes} {loaded : Loaded} (ok : bytes.load = .ok loaded) :
    earlyRefusal loaded.input = sourceLimitRefusal loaded.input.stageSource := by
  obtain ⟨path, -, con, -, source⟩ := BuildBytes.load_ok ok
  have project := congrArg Source.project source
  have file := congrArg Source.entryFile source
  have found := loaded.input.loaded
  change loaded.input.project = _ at project
  change loaded.input.fileId = _ at file
  rw [project, file] at found
  have same : loaded.input.file.path = path := by
    have entry : (bytes.project path).fileAt ⟨0⟩ = some loaded.input.file := found
    exact congrArg (·.path) (Option.some.inj entry).symm
  rw [earlyRefusal, same, con]
  rfl

/-- The source stage of `concrete build`: the early refusal, then the source phase. -/
def sourceStage (input : Stages.Input) : Except Refusal (Admitted (sliceLanguage slice0)) :=
  match earlyRefusal input with
  | some refusal => .error refusal
  | none => sourcePhase input.stageSource

/-- The refusal of an output's body assembly: LCB's (`EmitLCB.assemble`); an LLVM output has none. -/
def assemblyRefusal : {profile : Profile} → BackendOutput profile → Option Refusal
  | ⟨.lcb, _, _, _, _⟩, (output : LCBInput _) =>
    match Backend.EmitLCB.assemble output with
    | .ok _ => none
    | .error e => some (Backend.LCB.assembleRefusal e)
  | ⟨.llvm, _, _, _, _⟩, _ => none

/-- What a build of one backend on `route` makes of a loaded input (`buildCarriers`). -/
inductive Built (profile : Profile) where
  /-- The first refusal of checks 1 to 4 (header), with the carriers handed to the emitter
  (`handoff`) where the run reached it. -/
  | refused (refusal : Refusal) (handoff : Option (Handoff slice0 profile))
  /-- The carriers of the run (`carriers`), whose output the assembly accepts. -/
  | built (carriers : Carriers slice0 profile)

/-- The refusal of a build, if it has one. -/
def Built.refusal {profile : Profile} : Built profile → Option Refusal
  | .refused refusal _ => some refusal
  | .built _ => none

/-- The build of one backend on `route`: checks 1 to 4 (header) in their order, with the chain of
`route` in place of the checked one in check 2 and 3. On the checked route its refusal is
`buildRefusal`; its carriers are the run's (`buildCarriers_built`). -/
def buildCarriers (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork imageStack : Nat)
    (route : Route) (input : Stages.Input) : Built (productionProfile backend target ssaWork imageStack) :=
  let passes := production (productionProfile backend target ssaWork imageStack)
  match earlyRefusal input with
  | some refusal => .refused refusal none
  | none =>
    match handoff passes route input.stageSource with
    | .error failure => .refused (failure.toRefusal backend) none
    | .ok h =>
      match (registry passes).emit.run h.bir with
      | .error failure => .refused ((Failure.stage failure).toRefusal backend) (some h)
      | .ok output =>
        match assemblyRefusal output with
        | some refusal => .refused refusal (some h)
        | none => .built ⟨h.mir, h.memory, h.ssa, h.bir, output⟩

/-- **What `concrete build` of one backend refuses before the stack policy** (header, 1 to 4): the
refusal of `buildCarriers` on the checked route, the route `concrete build` runs. Stated with the
registered chain `build`: `buildRefusal_eq_build`. -/
def buildRefusal (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork imageStack : Nat)
    (input : Stages.Input) : Option Refusal :=
  (buildCarriers backend target ssaWork imageStack .checked input).refusal

/-- **`buildRefusal` is the first refusal of checks 1 to 4 with the registered chain `build`.** -/
theorem buildRefusal_eq_build (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork imageStack : Nat)
    (input : Stages.Input) :
    buildRefusal backend target ssaWork imageStack input =
      match earlyRefusal input with
      | some refusal => some refusal
      | none =>
        match build backend target ssaWork imageStack input.stageSource with
        | .error refusal => some refusal
        | .ok output => assemblyRefusal output := by
  unfold buildRefusal buildCarriers
  cases earlyRefusal input with
  | some refusal => rfl
  | none =>
    dsimp only
    rw [build_eq_run, ← carriers_output]
    unfold carriers
    cases handoff (production (productionProfile backend target ssaWork imageStack)) .checked
      input.stageSource with
    | error failure => rfl
    | ok h =>
      simp only [bind, Except.bind]
      cases (registry (production (productionProfile backend target ssaWork imageStack))).emit.run
        h.bir with
      | error failure => rfl
      | ok output =>
        simp only [Except.mapError, Except.map, pure, Except.pure]
        cases assemblyRefusal output <;> rfl

/-- What the target phase and the assembly make of an admitted program: the failing stage and its CLI
refusal, or the assembly's refusal, if it has one. -/
def targetOutcome (profile : Profile) (admitted : Admitted (sliceLanguage slice0)) :
    Except (TargetStage × Refusal) (Option Refusal) :=
  match stagedAfterAdmission (production profile) admitted with
  | .error (stage, failure) => .error (stage, failure.toRefusal profile.backend)
  | .ok output => .ok (assemblyRefusal output)

theorem targetOutcome_error {profile : Profile} {admitted : Admitted (sliceLanguage slice0)}
    {stage : TargetStage} {refusal : Refusal} (h : targetOutcome profile admitted = .error (stage, refusal)) :
    ∃ failure, stagedAfterAdmission (production profile) admitted = .error (stage, failure) ∧
      failure.toRefusal profile.backend = refusal := by
  unfold targetOutcome at h
  split at h
  · next failed => cases h; exact ⟨_, failed, rfl⟩
  · cases h

theorem targetOutcome_ok {profile : Profile} {admitted : Admitted (sliceLanguage slice0)}
    {assembly : Option Refusal} (h : targetOutcome profile admitted = .ok assembly) :
    ∃ output, stagedAfterAdmission (production profile) admitted = .ok output ∧
      assemblyRefusal output = assembly := by
  unfold targetOutcome at h
  split at h
  · cases h
  · next ran => cases h; exact ⟨_, ran, rfl⟩

/-- `buildRefusal` stage by stage: the source stage's refusal, else the target phase's at the production
profile, else the assembly's. -/
theorem buildRefusal_eq_stages (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork imageStack : Nat)
    (input : Stages.Input) :
    buildRefusal backend target ssaWork imageStack input =
      match sourceStage input with
      | .error refusal => some refusal
      | .ok admitted =>
        match targetOutcome (productionProfile backend target ssaWork imageStack) admitted with
        | .error (_, refusal) => some refusal
        | .ok assembly => assembly := by
  rw [buildRefusal_eq_build]
  unfold sourceStage
  cases earlyRefusal input with
  | some refusal => rfl
  | none =>
    dsimp only
    rw [build_eq_phases]
    cases sourcePhase input.stageSource with
    | error refusal => rfl
    | ok admitted =>
      change (match (afterAdmission (production (productionProfile backend target ssaWork imageStack))
        admitted).mapError (Failure.toRefusal backend) with
        | .error refusal => some refusal
        | .ok output => assemblyRefusal output) = _
      rw [← stagedAfterAdmission_mapError]
      dsimp only [targetOutcome]
      cases stagedAfterAdmission (production (productionProfile backend target ssaWork imageStack)) admitted <;> rfl

/-- The carriers of a build are those of the registered run of its route. -/
theorem buildCarriers_built {backend : BackendKind} {target : Backend.LCB.Target}
    {ssaWork imageStack : Nat} {route : Route} {input : Stages.Input}
    {c : Carriers slice0 (productionProfile backend target ssaWork imageStack)}
    (built : buildCarriers backend target ssaWork imageStack route input = .built c) :
    carriers (production (productionProfile backend target ssaWork imageStack)) route
      input.stageSource = .ok c := by
  unfold buildCarriers at built
  unfold carriers
  cases early : earlyRefusal input with
  | some refusal => rw [early] at built; cases built
  | none =>
    rw [early] at built
    dsimp only at built
    cases ran : handoff (production (productionProfile backend target ssaWork imageStack)) route
      input.stageSource with
    | error failure => rw [ran] at built; cases built
    | ok h =>
      rw [ran] at built
      dsimp only at built
      cases emitted : (registry (production (productionProfile backend target ssaWork imageStack))).emit.run
        h.bir with
      | error failure => rw [emitted] at built; cases built
      | ok output =>
        rw [emitted] at built
        dsimp only at built
        cases assembled : assemblyRefusal output with
        | some refusal => rw [assembled] at built; cases built
        | none =>
          rw [assembled] at built
          cases built
          show (Except.mapError Failure.stage _).bind _ = _
          rw [emitted]
          rfl

namespace KernelEval

/-- The source stage and `targetOutcome` at `profile`, with the parser run taken from the sparse engine;
`none` if the engine stops. -/
def phasesSparse (profile : Profile) (input : Stages.Input) :
    Option (Except Refusal (Except (TargetStage × Refusal) (Option Refusal))) :=
  match earlyRefusal input with
  | some refusal => some (.error refusal)
  | none =>
    (frontSparse (production (sourceProfile .lcb).1) input.stageSource).map fun
      | .error failure => .error (failure.toRefusal .lcb)
      | .ok admitted => .ok (targetOutcome profile admitted)

theorem phasesSparse_sound {profile : Profile} {input : Stages.Input}
    {result : Except Refusal (Except (TargetStage × Refusal) (Option Refusal))}
    (h : phasesSparse profile input = some result) :
    (sourceStage input).map (targetOutcome profile) = result := by
  unfold phasesSparse at h
  unfold sourceStage
  cases early : earlyRefusal input with
  | some refusal => rw [early] at h; cases h; rfl
  | none =>
    rw [early] at h
    dsimp only at h ⊢
    cases sparse : frontSparse (production (sourceProfile .lcb).1) input.stageSource with
    | none => rw [sparse] at h; cases h
    | some front =>
      rw [sparse] at h
      unfold sourcePhase sourcePhaseOf
      rw [show (slice0Instance .lcb .checked).passes (sourceProfile .lcb) =
        production (sourceProfile .lcb).1 from rfl, front_of_sparse sparse]
      cases front <;> cases h <;> rfl

theorem source_refusal_of_sparse {profile : Profile} {input : Stages.Input} {refusal : Refusal}
    (h : phasesSparse profile input = some (.error refusal)) : sourceStage input = .error refusal := by
  have same := phasesSparse_sound h
  cases ran : sourceStage input with
  | error r => rw [ran] at same; cases same; rfl
  | ok _ => rw [ran] at same; cases same

theorem admitted_of_sparse {profile : Profile} {input : Stages.Input}
    {outcome : Except (TargetStage × Refusal) (Option Refusal)}
    (h : phasesSparse profile input = some (.ok outcome)) :
    ∃ admitted, sourceStage input = .ok admitted ∧ targetOutcome profile admitted = outcome := by
  have same := phasesSparse_sound h
  cases ran : sourceStage input with
  | error r => rw [ran] at same; cases same
  | ok admitted => rw [ran] at same; cases same; exact ⟨admitted, rfl, rfl⟩

theorem target_refusal_of_sparse {profile : Profile} {input : Stages.Input} {stage : TargetStage}
    {refusal : Refusal} (h : phasesSparse profile input = some (.ok (.error (stage, refusal)))) :
    ∃ admitted failure, sourceStage input = .ok admitted ∧
      stagedAfterAdmission (production profile) admitted = .error (stage, failure) ∧
      failure.toRefusal profile.backend = refusal := by
  obtain ⟨admitted, source, outcome⟩ := admitted_of_sparse h
  obtain ⟨failure, failed, rendered⟩ := targetOutcome_error outcome
  exact ⟨admitted, failure, source, failed, rendered⟩

theorem target_ok_of_sparse {profile : Profile} {input : Stages.Input} {assembly : Option Refusal}
    (h : phasesSparse profile input = some (.ok (.ok assembly))) :
    ∃ admitted output, sourceStage input = .ok admitted ∧
      stagedAfterAdmission (production profile) admitted = .ok output ∧
      assemblyRefusal output = assembly := by
  obtain ⟨admitted, source, outcome⟩ := admitted_of_sparse h
  obtain ⟨output, ran, same⟩ := targetOutcome_ok outcome
  exact ⟨admitted, output, source, ran, same⟩

end KernelEval

end Concrete.Driver

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- `Concrete.Certificate` unfolds `sourceStage`, so its equation lemma is realized here.
#guard_msgs (drop info) in #print axioms Concrete.Driver.sourceStage.eq_1
