import ConcreteChecks.StageInterfaces.Frontend.Literals
import ConcreteChecks.StageInterfaces.Memory.Fixtures
import ConcreteChecks.StageInterfaces.D5Core
import ConcreteChecks.StageInterfaces.Refinement
import Concrete.Core.OwnerCorrespondence

open Concrete
open Concrete.Interfaces
open ConcreteSpec Core Core.SourcePathSpan StageInterface StageGrammar

namespace StageInterfaceControls

private abbrev ownerFixtureLowering := sliceLoweringLanguage slice0
private def ownerFixtureType : earlyFixtureLanguage.operands.Ty := .scalar (.int .u8)

private def ownerFixtureMIR (consuming mutable : Bool) : MIR ownerFixtureLowering testProfile :=
  let place : Place _ ownerFixtureType := ⟨storeRoot, []⟩
  let read : Read _ ownerFixtureLowering.literal ownerFixtureType :=
    if consuming then .move place else .copy place
  let block : Block _ _ _ := ⟨⟨0⟩, [],
    [⟨testOrigin, .bind place (.literal ⟨[42]⟩)⟩], .ret (some ⟨ownerFixtureType, read⟩), []⟩
  ⟨tabProject, earlyEntry, [(earlyEntry, ⟨[], some ownerFixtureType⟩)],
    [(earlyEntry, [(storeRoot, ownerFixtureType)], ⟨⟨0⟩, #[block]⟩)],
    if mutable then [(earlyEntry, [storeRoot])] else [], []⟩

def ownerFixtureStart : MemoryRegisters earlyFixtureLanguage testProfile :=
  {frame := earlyEntry, block := ⟨0⟩, instruction := 0, virtualValues := [],
    materialized := [], live := [], initialized := [], bytes := Mem.Memory.empty}

private def ownerFixtureBound : MemoryRegisters earlyFixtureLanguage testProfile :=
  {ownerFixtureStart with
    instruction := 1
    live := [storeRoot]
    initialized := [storeRoot]
    virtualValues := [(storeRoot, .scalar (.int .u8 42))]}

set_option maxRecDepth 4096 in
example :
    (ownerFixtureMIR true false).Step ownerFixtureStart ownerFixtureBound ∧
    (ownerFixtureMIR false false).Step ownerFixtureStart ownerFixtureBound ∧
    (ownerFixtureMIR true false).terminalObservation ownerFixtureBound = none ∧
    (ownerFixtureMIR false false).terminalObservation ownerFixtureBound = some (.returned 42 ByteArray.empty) := by
  have binds (consuming : Bool) : (ownerFixtureMIR consuming false).Step ownerFixtureStart ownerFixtureBound := by
    with_unfolding_all
      refine ⟨rfl, _, ownerFixtureStart, {ownerFixtureBound with instruction := 0}, rfl, ?_, rfl⟩
      apply Memory.WriteParams.cons (started := {ownerFixtureStart with live := [storeRoot]})
      · exact ⟨nofun, Or.inl ⟨rfl, rfl⟩⟩
      · exact ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, rfl, nofun⟩
      · exact .nil _
  exact ⟨binds true, binds false, by with_unfolding_all rfl, by with_unfolding_all rfl⟩

set_option maxRecDepth 4096 in
example :
    let place : MemoryPlace _ ownerFixtureType := ⟨⟨storeRoot, []⟩, .virtual⟩
    let inst : MemoryInst ownerFixtureLowering := .assign place (.literal ⟨[25]⟩)
    let before := ownerFixtureBound
    let immutable := (ownerFixtureMIR false false).logicalView
    let mutable := (ownerFixtureMIR false true).logicalView
    (∀ next, ¬ immutable.InstructionStep before next false inst) ∧
      ∃ next, mutable.InstructionStep before next false inst ∧
        next.virtualValues = [(storeRoot, .scalar (.int .u8 25))] := by
  dsimp only
  constructor
  · rintro next ⟨value, after, stored, read, write, _⟩
    have result : some (CoreValue.scalar (.int .u8 25), ownerFixtureBound) = some (value, after) := by
      with_unfolding_all exact read
    cases Option.some.inj result
    have impossible : none = some stored := by with_unfolding_all exact write.2.2.1
    cases impossible
  · with_unfolding_all
      exact ⟨_, ⟨_, _, _, rfl, ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, rfl, nofun⟩, rfl⟩, rfl⟩

-- Check the same decisions with an explicitly instrumented owner and no loans.
set_option maxRecDepth 4096 in
example :
    let memory := (ownerFixtureMIR false false).logicalView
    let place : MemoryPlace _ ownerFixtureType := ⟨⟨storeRoot, []⟩, .virtual⟩
    let bound (mutable : Bool) : MemoryRegisters earlyFixtureLanguage testProfile :=
      {ownerFixtureBound with
        addressIds := [(storeRoot, ⟨0⟩)]
        nextAddressId := 1
        ownership :=
          {slots := [⟨⟨0⟩, 0, ⟨.int .u8, true, mutable⟩, .owned⟩]
           frames := [⟨0, [(⟨0⟩, ⟨0⟩)], []⟩]
           nextPlace := 1
           nextActivation := 1}}
    memory.readValue (bound false) (.move place) = none ∧
      (memory.readValue (bound false) (.copy place)).isSome = true ∧
      memory.writeValue (bound false) place (.scalar (.int .u8 25)) = none ∧
      (memory.writeValue (bound true) place (.scalar (.int .u8 25))).isSome = true := by
  with_unfolding_all exact ⟨rfl, rfl, rfl, rfl⟩

private def retainedOwnerCore : CoreInput earlyFixtureLanguage :=
  (CoreInput.packRawWithWork elaborationSource.project early (.zero
    ⟨[⟨⟨⟨storeRoot.id⟩, .atom (.lit 42)⟩, resultSpan, resultSpan, (), .unnamed none⟩], .var ⟨storeRoot.id⟩, resultSpan, resultSpan⟩) rfl).finish

private def retainedOwnerMIR (substituted : Bool) : MIR ownerFixtureLowering testProfile :=
  let dst : Place _ ownerFixtureType := ⟨storeRoot, []⟩
  let origin (site : Nat) := (AList.lookup retainedOwnerCore.machineProgram.origins ⟨site⟩).getD testOrigin
  let binding : LocatedOp (MIRInst ownerFixtureLowering) := ⟨origin 0, .bind dst (.literal ⟨[42]⟩)⟩
  let assignment : LocatedOp (MIRInst ownerFixtureLowering) := ⟨origin 0, .assign dst (.literal ⟨[42]⟩)⟩
  let block : Block _ _ _ := ⟨⟨0⟩, [], binding :: (if substituted then [assignment] else []),
    .ret (some ⟨ownerFixtureType, .copy dst⟩), [origin 1]⟩
  ⟨retainedOwnerCore.project, earlyEntry, [(earlyEntry, ⟨[], some ownerFixtureType⟩)],
    [(earlyEntry, [(storeRoot, ownerFixtureType)], ⟨⟨0⟩, #[block]⟩)],
    if substituted then [(earlyEntry, [storeRoot])] else [], []⟩

private theorem retainedOwnerAccepted :
    PreservesOwnerMutability retainedOwnerCore (retainedOwnerMIR false) :=
  checkOwnerMutability_iff.mp (by decide +kernel)

/-- No binder of `retainedOwnerCore` is mutable, so no MIR root of it may be mutable. -/
private theorem substitutedOwnerRefused :
    ¬ PreservesOwnerMutability retainedOwnerCore (retainedOwnerMIR true) :=
  fun accepted => absurd (checkOwnerMutability_iff.mpr accepted) (by decide +kernel)

/-! ### The owner correspondence follows the binding sites

The controls below start from the registered lowering (`Concrete.Core.LowerMIR.lowerUnchecked`)
on producer fixtures, then apply one mutation each. `Renumber` renames every MIR root, as a
lowering with a different numbering would emit it. -/

namespace Renumber

variable {Ty : Type} {lang : LoweringLanguage Ty}

def place (σ : PlaceId → PlaceId) {ty : Ty} (p : Place Ty ty) : Place Ty ty := ⟨σ p.root, p.path⟩

def read (σ : PlaceId → PlaceId) {ty : Ty} : Read Ty (Literal Ty) ty → Read Ty (Literal Ty) ty
  | .literal value => .literal value
  | .copy p => .copy (place σ p)
  | .move p => .move (place σ p)

def args (σ : PlaceId → PlaceId) :
    {types : List Ty} → Args (Read Ty (Literal Ty)) types → Args (Read Ty (Literal Ty)) types
  | _, .nil => .nil
  | _, .cons arg rest => .cons (read σ arg) (args σ rest)

def inst (σ : PlaceId → PlaceId) : MIRInst lang → MIRInst lang
  | .bind dst src => .bind (place σ dst) (read σ src)
  | .assign dst src => .assign (place σ dst) (read σ src)
  | .op dst op operands checks addresses =>
    .op (place σ dst) op (args σ operands) checks (addresses.map fun a => ⟨a.1, place σ a.2⟩)
  | .endLifetime root => .endLifetime (σ root)
  | .destructure src bindings =>
    .destructure (place σ src) (bindings.map fun b => (b.1, ⟨b.2.1, place σ b.2.2⟩))
  | .call callee dst operands checks =>
    .call callee (dst.map fun d => ⟨d.1, place σ d.2⟩)
      (operands.map fun a => ⟨a.1, read σ a.2⟩) checks

def edge (σ : PlaceId → PlaceId) (e : CFGEdge (Sigma (Read Ty (Literal Ty)))) :
    CFGEdge (Sigma (Read Ty (Literal Ty))) :=
  ⟨e.target, e.arguments.map fun a => ⟨a.1, read σ a.2⟩⟩

def term (σ : PlaceId → PlaceId) :
    Terminator (Sigma (Read Ty (Literal Ty))) (Read Ty (Literal Ty) lang.bool) →
      Terminator (Sigma (Read Ty (Literal Ty))) (Read Ty (Literal Ty) lang.bool)
  | .jump e => .jump (edge σ e)
  | .branch test yes no => .branch (read σ test) (edge σ yes) (edge σ no)
  | .ret value => .ret (value.map fun a => ⟨a.1, read σ a.2⟩)
  | .trap kind origin => .trap kind origin
  | .invalid => .invalid

def graph (σ : PlaceId → PlaceId) (g : MIRGraph lang) : MIRGraph lang :=
  ⟨g.entry, g.blocks.map fun b =>
    ⟨b.id, b.params.map (fun p => ⟨p.1, place σ p.2⟩),
      b.body.map (fun op => ⟨op.origin, inst σ op.instruction⟩), term σ b.ending, b.boundaryOrigins⟩⟩

/-- Rename every root of `m` by `σ`. -/
def mir (σ : PlaceId → PlaceId) {profile : Profile} (m : MIR lang profile) : MIR lang profile :=
  { m with
    functions := List.map (fun (row : FnId × LocalTypes Ty × MIRGraph lang) =>
      (row.1, List.map (fun slot => (σ slot.1, slot.2)) row.2.1, graph σ row.2.2)) m.functions
    mutableLocals := List.map (fun (row : FnId × List PlaceId) => (row.1, row.2.map σ)) m.mutableLocals }

end Renumber

open ConcreteChecks.StageInterfaces.D5Core

/-- The renumbering used below: root `n` becomes root `n + 10`. -/
private def shift (root : PlaceId) : PlaceId := ⟨root.id + 10⟩

private abbrev mirSemantics := MIR.Execution (language := sliceLanguage slice0)
  (lang := sliceLoweringLanguage slice0) (profile := testProfile)

/-- Renumbering the real lowering of `let v0 = 255 + 1; return v0;` keeps every behavior: both
programs are terminal at their entry state, with the same result and trace. -/
private theorem renumbered_refines {mir : MIR (sliceLoweringLanguage slice0) testProfile}
    (lowered : Concrete.Core.LowerMIR.lowerUnchecked overflowCore = .ok mir) :
    BehaviorRefinement mirSemantics mirSemantics mirSemantics.result mirSemantics.result
      mir (Renumber.mir shift mir) := by
  have concrete : Concrete.Core.LowerMIR.lowerUnchecked (profile := testProfile) overflowCore = .ok mir :=
    lowered
  have hmir : mir = _ := Except.ok.inj (concrete.symm.trans rfl)
  intro _
  obtain ⟨entry, initial⟩ := mirSemantics.initialized (Renumber.mir shift mir)
  obtain ⟨original, initialOriginal⟩ := mirSemantics.initialized mir
  have same : original = entry := by
    subst hmir; cases initial; cases initialOriginal; with_unfolding_all rfl
  rw [same] at initialOriginal
  obtain ⟨answer, observed⟩ : ∃ o, mirSemantics.result (Renumber.mir shift mir) entry o := by
    subst hmir; cases initial; exact ⟨_, by with_unfolding_all rfl⟩
  have observedOriginal : mirSemantics.result mir entry answer := by
    subst hmir; cases initial; revert observed; with_unfolding_all exact id
  have traces : mirSemantics.trace mir entry = mirSemantics.trace (Renumber.mir shift mir) entry := by
    subst hmir; cases initial; with_unfolding_all rfl
  have here {q} (h : mirSemantics.finite (Renumber.mir shift mir) q) : q = entry := by
    obtain ⟨start, starts, reach⟩ := h
    have eq : start = entry := starts.trans initial.symm
    rw [eq] at reach
    cases reach with
    | nil => rfl
    | cons step _ => exact (mirSemantics.terminal _ _ _ observed _ step).elim
  refine ⟨?_, ?_, ?_⟩
  · intro q o reached value
    rw [here reached] at value ⊢
    have : some o = some answer := value.symm.trans observed
    cases Option.some.inj this
    exact ⟨entry, ⟨entry, initialOriginal, .nil _⟩, observedOriginal, traces⟩
  · intro run infinite
    exact (mirSemantics.terminal _ _ _ observed _ ((infinite.1.trans initial.symm) ▸ infinite.2 0)).elim
  · intro q stuck
    have reached := here stuck.1
    subst reached
    exact stuck.2.2 _ observed

/-- Positive control: the registered lowering of `let v0 = 255 + 1; return v0;` with every root
renumbered (`v0` lowers to root 10, not root 0) still meets the whole `LowersCore` contract.
Every other conjunct is the producer's own, carried across the renaming. -/
theorem renumbered_lowering_lowersCore :
    ∃ mir : MIR (sliceLoweringLanguage slice0) testProfile,
      Concrete.Core.LowerMIR.lowerUnchecked overflowCore = .ok mir ∧
      List.map (fun row => List.map Prod.fst row.2.1) mir.functions = [[⟨0⟩]] ∧
      List.map (fun row => List.map Prod.fst row.2.1) (Renumber.mir shift mir).functions = [[⟨10⟩]] ∧
      LowersCore (language := sliceLanguage slice0) ⟨overflowCore, []⟩ (Renumber.mir shift mir) := by
  obtain ⟨mir, lowered, _, _, project, entry, origins, consumes, ⟨_, declarations⟩, behavior⟩ :=
    Concrete.Core.LowerMIR.lowerUnchecked_spec (profile := testProfile) overflowCore_uncheckedWF
  have concrete : Concrete.Core.LowerMIR.lowerUnchecked (profile := testProfile) overflowCore = .ok mir :=
    lowered
  have refines := renumbered_refines lowered
  have hmir : mir = _ := Except.ok.inj (concrete.symm.trans rfl)
  have sameOrigins : (Renumber.mir shift mir).origins = mir.origins := by
    subst hmir; with_unfolding_all rfl
  have sameOperations : (Renumber.mir shift mir).operations = mir.operations := by
    subst hmir; with_unfolding_all rfl
  have noMutableRoot : (Renumber.mir shift mir).mutableLocals = [] := by
    subst hmir; with_unfolding_all rfl
  refine ⟨mir, lowered, ?_, ?_, project, entry, sameOrigins ▸ origins, ?_,
    ⟨checkOwnerMutability_iff.mp (by subst hmir; decide +kernel), declarations⟩,
    behaviorTrans behavior refines⟩
  · subst hmir; with_unfolding_all rfl
  · subst hmir; with_unfolding_all rfl
  · unfold ConsumesEvidence at consumes ⊢
    rw [sameOperations]
    exact consumes

/-! ### A mutable binder through the registered lowering

`ownerPairCore` (`let v0 = 255 + 1; let v1 = v0; return v1;`, `D5Core`) is in the registered
unchecked stage's domain (`ownerPairCore_uncheckedWF`): every control below takes its lowering and
`LowersUnchecked` evidence from `lowerUnchecked_spec`. No slice 0 or slice 1 source declares a
mutable binder, so `mutableCore` is the same admission machine with binder `v1` (site 1) declared
mutable; that flag is the one part not produced by admission. Its Core execution is the
producer input's: both run to the same overflow trap at site 0 (`flagRefines`).

Each control mutates the registered output and proves every `LowersCore` conjunct other than the
owner statement (`ExceptOwners`): the project, entry, declarations and operation table are the
producer's, the origin set is kept, and the program traps at its first MIR instruction, so the
mutant observes the producer's result at its entry state. With those in place `LowersCore` is
exactly the owner statement (`lowersCore_iff_owners`), so each negative control fails only
because of it. -/

private abbrev Lowered := MIR (sliceLoweringLanguage slice0) testProfile

/-- The Core input of `v` with binder `owner` declared mutable: the admission machine
(`AdmissionView.execution`) with that one descriptor flag set. -/
private def withMutableOwner (v : AdmissionView) (owner : ConcreteSpec.Var) :
    CoreInput (sliceLanguage v.slice) :=
  let p := v.located
  let ownership : AList ConcreteSpec.Var Own.Descriptor :=
    List.map (fun (entry : ConcreteSpec.Var × Own.Descriptor) =>
      if entry.1 = owner then (entry.1, { entry.2 with mutable := true }) else entry)
      (StraightProgram.owners p.freshBase p.bindings 0)
  let body := StraightProgram.machineBody p.freshBase
    (p.ending.machine (slice := v.slice) (owners := ownership) (decls := p.decls) p.endingOrigin.1)
    p.bindings 0
  ⟨fixtureProject, v.slice, .integrated
    ⟨ownership, p.decls, ⟨[(earlyEntry, ⟨[], .scalar (.int .u8), ⟨0⟩, body⟩)]⟩, earlyEntry,
      p.bindingOrigins ++ [p.endingOrigin]⟩, ()⟩

/-- `v1` (site 1) is mutable; `v0` (site 0) is not. -/
private abbrev mutableCore := withMutableOwner ownerPairView ⟨1⟩

private abbrev coreSem := CoreInput.Execution (language := sliceLanguage slice0)

/-- Compute a silent execution prefix and retain the dispatcher's step equations. -/
private def silentPrefix {O : Exec.Operands} (program : Exec.Program O) (fuel : Nat)
    (start : Exec.Config O) :
    { stop : Exec.Config O //
      ConcreteSpec.Transition.Steps (fun p q => Exec.step program p = some (.next q)) start stop } :=
  match fuel with
  | 0 => ⟨start, .nil _⟩
  | fuel + 1 =>
    match tick : Exec.step program start with
    | some (.next next) =>
      let rest := silentPrefix program fuel next
      ⟨rest.val, .cons tick rest.property⟩
    | _ => ⟨start, .nil _⟩

/-- Two Core inputs that each run silently to a hosted result rendering the same observation. -/
private theorem coreRefines {a b : CoreInput (sliceLanguage slice0)} {o : ConcreteSpec.Transition.Observation}
    {qa : Exec.Config a.machineProgram.machine} {fa ha}
    (pathA : ConcreteSpec.Transition.Steps (fun p q => Exec.step a.machineProgram.body p = some (.next q))
      a.machineProgram.initial qa)
    (finalA : qa.final? = some fa) (hostA : (sliceLanguage slice0).hostedResult fa = some ha)
    (renderA : CoreInput.observeHosted a ha = some o)
    {qb : Exec.Config b.machineProgram.machine} {fb hb}
    (pathB : ConcreteSpec.Transition.Steps (fun p q => Exec.step b.machineProgram.body p = some (.next q))
      b.machineProgram.initial qb)
    (finalB : qb.final? = some fb) (hostB : (sliceLanguage slice0).hostedResult fb = some hb)
    (renderB : CoreInput.observeHosted b hb = some o) :
    BehaviorRefinement coreSem coreSem coreSem.result coreSem.result a b := by
  intro _
  obtain ⟨safeB, observesB⟩ := CoreInput.safe_of_silent_path pathB finalB hostB renderB
  obtain ⟨_, observesA⟩ := CoreInput.safe_of_silent_path pathA finalA hostA renderA
  refine ⟨fun q r reached result => ?_, fun run diverges => ?_, safeB⟩
  · obtain rfl : r = o := (observesB r).mp ⟨q, reached, result⟩
    obtain ⟨p, reachedA, resultA⟩ := (observesA r).mpr rfl
    refine ⟨p, reachedA, resultA, ?_⟩
    change p.2.map _ ++ (Option.map _ _).getD [] = q.2.map _ ++ (Option.map _ _).getD []
    rw [show _ = some r from resultA, show _ = some r from result]
    have silentP : p.2 = [] := by cases p.2 with | nil => rfl | cons e _ => exact nomatch e
    have silentQ : q.2 = [] := by cases q.2 with | nil => rfl | cons e _ => exact nomatch e
    rw [silentP, silentQ]
  · exact (CoreInput.noDivergesOfSilentPath pathB finalB hostB renderB ⟨run, diverges⟩).elim

/-- Declaring `v1` mutable does not change the Core run: both inputs trap at site 0. -/
private theorem flagRefines :
    BehaviorRefinement coreSem coreSem coreSem.result coreSem.result mutableCore ownerPairCore :=
  let a := mutableCore.machineProgram
  let b := ownerPairCore.machineProgram
  coreRefines (silentPrefix a.body 16 a.initial).property (fa := .trapped .overflow ⟨0⟩)
    (ha := .trapped .overflow ⟨0⟩) rfl rfl rfl
    (silentPrefix b.body 16 b.initial).property (fb := .trapped .overflow ⟨0⟩)
    (hb := .trapped .overflow ⟨0⟩) rfl rfl rfl

/-- Two MIR programs that observe the same result, with the same trace, at their entry states. -/
private theorem entryRefines {m m' : Lowered} {o : ConcreteSpec.Transition.Observation}
    (source : mirSemantics.result m (Memory.entryState (m.logicalView (language := sliceLanguage slice0))) o)
    (target : mirSemantics.result m' (Memory.entryState (m'.logicalView (language := sliceLanguage slice0))) o)
    (traces : mirSemantics.trace m (Memory.entryState (m.logicalView (language := sliceLanguage slice0))) =
      mirSemantics.trace m' (Memory.entryState (m'.logicalView (language := sliceLanguage slice0)))) :
    BehaviorRefinement mirSemantics mirSemantics mirSemantics.result mirSemantics.result m m' :=
  stationaryRefines _ _ _ _ _ _ o o (fun _ => Iff.rfl) (fun _ => Iff.rfl) source target source
    (fun _ => ⟨fun h => (Option.some.inj (target.symm.trans h)).symm, fun h => h ▸ target⟩) traces

/-- Every `LowersCore` conjunct except the owner statement. -/
private def ExceptOwners (input : Admitted (sliceLanguage slice0)) (mir : Lowered) : Prop :=
  mir.project = input.core.project ∧ mir.entry = input.core.machineProgram.entry ∧
  PreservesOrigins (List.map Prod.snd input.core.machineProgram.origins) mir.origins ∧
  ConsumesEvidence input.core input.discharges mir ∧
  mir.declarations = input.core.machineProgram.declarations ∧
  BehaviorRefinement coreSem mirSemantics coreSem.result mirSemantics.result input.core mir

/-- With every other conjunct in place, `LowersCore` is exactly the owner statement. -/
private theorem lowersCore_iff_owners {input : Admitted (sliceLanguage slice0)} {mir : Lowered}
    (rest : ExceptOwners input mir) :
    LowersCore (language := sliceLanguage slice0) input mir ↔ PreservesOwnerMutability input.core mir := by
  obtain ⟨project, entry, origins, consumes, declarations, behavior⟩ := rest
  exact ⟨fun lowers => lowers.2.2.2.2.1.1,
    fun owners => ⟨project, entry, origins, consumes, ⟨owners, declarations⟩, behavior⟩⟩

/-- `ConsumesEvidence` reads the Core input only through its operation table. -/
private theorem consumesEvidence_transfer {a b : CoreInput (sliceLanguage slice0)} {m m' : Lowered}
    (operations : a.machineProgram.operations = b.machineProgram.operations)
    (emitted : m'.operations = m.operations) (consumed : ConsumesEvidence b [] m) :
    ConsumesEvidence a [] m' := by
  unfold ConsumesEvidence MachineProgram.ConditionsAt CoreInput.ArgumentsWF at *
  rw [operations, emitted]
  exact consumed

/-- The registered lowering of `ownerPairCore`, with the producer's evidence. -/
private theorem producer :
    ∃ mir : Lowered, Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir ∧
      LowersUnchecked (language := sliceLanguage slice0) ownerPairCore mir := by
  obtain ⟨mir, lowered, _, unchecked⟩ :=
    Concrete.Core.LowerMIR.lowerUnchecked_spec (profile := testProfile) ownerPairCore_uncheckedWF
  exact ⟨mir, lowered, unchecked⟩

/-- A mutation of the registered lowering that keeps the project, entry, declarations and
operation table, keeps the origin set and refines the producer's output meets every conjunct
but the owner statement for `mutableCore`; the conjuncts are the producer's, carried across. -/
private theorem exceptOwners_of (mutant : Lowered → Lowered)
    (facts : ∀ mir : Lowered, Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir →
      (mutant mir).project = mir.project ∧ (mutant mir).entry = mir.entry ∧
      (mutant mir).declarations = mir.declarations ∧ (mutant mir).operations = mir.operations ∧
      PreservesOrigins mir.origins (mutant mir).origins ∧
      BehaviorRefinement mirSemantics mirSemantics mirSemantics.result mirSemantics.result mir (mutant mir)) :
    ∃ mir : Lowered, Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir ∧
      ExceptOwners ⟨mutableCore, []⟩ (mutant mir) := by
  obtain ⟨mir, lowered, _, sameProject, sameEntry, sameOrigins, consumes, ⟨_, sameDecls⟩, refines⟩ :=
    producer
  obtain ⟨project, entry, declarations, operations, origins, behavior⟩ := facts mir lowered
  refine ⟨mir, lowered, project.trans sameProject, entry.trans sameEntry,
    ⟨fun o member => sameOrigins.1 o (origins.1 o member),
      fun o member => origins.2 o (sameOrigins.2 o member)⟩,
    consumesEvidence_transfer rfl operations consumes, declarations.trans sameDecls,
    behaviorTrans flagRefines (behaviorTrans refines behavior)⟩

/-- The registered lowering of `ownerPairCore`, as a closed term. -/
private def pairLowered : Lowered :=
  (Concrete.Core.LowerMIR.lowerUnchecked (profile := testProfile) ownerPairCore).toOption.getD
    ⟨fixtureProject, earlyEntry, [], [], [], []⟩

private theorem pairLowered_eq {mir : Lowered}
    (lowered : Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir) : mir = pairLowered := by
  unfold pairLowered
  rw [lowered]
  rfl

/-- Set the mutable roots of the entry function. -/
private def markMutable (roots : List PlaceId) (m : Lowered) : Lowered :=
  { m with mutableLocals := [(earlyEntry, roots)] }

/-- `v0` lowers to root 10 and `v1` to root 11. -/
private abbrev numbered (roots : List PlaceId) (m : Lowered) : Lowered :=
  markMutable roots (Renumber.mir shift m)

/-- The renumbering that exchanges the two roots: `v0` lowers to root 11 and `v1` to root 10. -/
private def exchange (root : PlaceId) : PlaceId :=
  if root.id = 0 then ⟨11⟩ else if root.id = 1 then ⟨10⟩ else ⟨root.id + 10⟩

private abbrev exchanged (roots : List PlaceId) (m : Lowered) : Lowered :=
  markMutable roots (Renumber.mir exchange m)

/-- `stmt` binds `owner` (the helper of the pre-reseal statement). -/
private def bindsOwner {O : Exec.Operands} (owner : ConcreteSpec.Var) : Exec.Stmt O → Bool
  | .bind var .. => var == owner
  | .call dst .. | .prim dst .. => dst == some owner
  | .seq first second | .cond _ first second _ | .loop _ first _ second _ =>
    bindsOwner owner first || bindsOwner owner second
  | .block _ body => bindsOwner owner body
  | _ => false

/-- The identity-numbered owner statement in force before the 2026-12-06 reseal. -/
private def IdentityOwnerMutability (core : CoreInput (sliceLanguage slice0)) (mir : Lowered) : Prop :=
  let sourceMutable (fn : FnId) (root : PlaceId) : Bool :=
    let owner : ConcreteSpec.Var := ⟨root.id⟩
    coreOwnerMutable core owner &&
      (AList.lookup core.machineProgram.body.fns fn).any (fun function =>
        function.params.any (fun parameter => parameter.1 == owner) || bindsOwner owner function.body)
  (∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
    ∀ root ty, (root, ty) ∈ locals →
      ((AList.lookup mir.mutableLocals fn).getD []).contains root = sourceMutable fn root) ∧
  ∀ fn roots root, (fn, roots) ∈ mir.mutableLocals → root ∈ roots →
    sourceMutable fn root = true ∧
    ∃ locals graph ty, (fn, locals, graph) ∈ mir.functions ∧ (root, ty) ∈ locals

/-- The positional reading of the 2026-12-06 reseal's earlier rounds, on body binders (the only
kind these fixtures have): at each origin, the `k`-th binder bound at a site located there is
paired with the `k`-th root bound there in block order, and `List.zip` drops unmatched binders and
destinations. Kept as a check to show what the controls below refuse that it accepted. -/
private def positionalMutable (core : CoreInput (sliceLanguage slice0)) (fn : FnId)
    (graph : MIRGraph (sliceLoweringLanguage slice0)) (root : PlaceId) : Bool :=
  match AList.lookup core.machineProgram.body.fns fn with
  | none => false
  | some function =>
    let rootsAt (origin : Origin) := graph.blocks.toList.flatMap fun block => block.body.flatMap fun op =>
      if op.origin = origin then op.instruction.boundRoots else []
    let bindersAt (origin : Origin) := (stmtBindingSites function.body).filterMap fun (owner, site) =>
      if AList.lookup core.machineProgram.origins site = some origin then some owner else none
    (stmtBindingSites function.body).any fun (_, site) =>
      match AList.lookup core.machineProgram.origins site with
      | none => false
      | some origin => ((bindersAt origin).zip (rootsAt origin)).any fun (owner, bound) =>
        bound == root && coreOwnerMutable core owner

private def positionalAccepts (core : CoreInput (sliceLanguage slice0)) (mir : Lowered) : Bool :=
  mir.functions.all fun row => row.2.1.all fun slot =>
    ((AList.lookup mir.mutableLocals row.1).getD []).contains slot.1 ==
      positionalMutable core row.1 row.2.2 slot.1

set_option maxRecDepth 8192 in
private theorem numbered_facts (roots : List PlaceId) (mir : Lowered)
    (lowered : Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir) :
    (numbered roots mir).project = mir.project ∧ (numbered roots mir).entry = mir.entry ∧
    (numbered roots mir).declarations = mir.declarations ∧
    (numbered roots mir).operations = mir.operations ∧
    PreservesOrigins mir.origins (numbered roots mir).origins ∧
    BehaviorRefinement mirSemantics mirSemantics mirSemantics.result mirSemantics.result mir
      (numbered roots mir) := by
  obtain rfl := pairLowered_eq lowered
  have origins : (numbered roots pairLowered).origins = pairLowered.origins := by with_unfolding_all rfl
  exact ⟨rfl, rfl, rfl, by with_unfolding_all rfl, ⟨fun _ h => origins ▸ h, fun _ h => origins ▸ h⟩,
    entryRefines (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)⟩


set_option maxRecDepth 8192 in
/-- Positive control: the registered lowering, renumbered (`v0` to root 10, `v1` to root 11), with
`v1`'s root 11 mutable meets the whole `LowersCore` contract for the input whose `v1` is mutable.
The identity-numbered statement refused it: root 11 names no mutable binder `⟨11⟩`. -/
theorem mutable_owner_lowersCore :
    ∃ mir : Lowered, Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir ∧
      LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (numbered [⟨11⟩] mir) ∧
      ¬ IdentityOwnerMutability mutableCore (numbered [⟨11⟩] mir) := by
  obtain ⟨mir, lowered, rest⟩ := exceptOwners_of (numbered [⟨11⟩]) (numbered_facts [⟨11⟩])
  refine ⟨mir, lowered, (lowersCore_iff_owners rest).mpr ?_, fun identity => ?_⟩
  · obtain rfl := pairLowered_eq lowered
    exact checkOwnerMutability_iff.mp (by decide +kernel)
  · have refused := (identity.2 earlyEntry [⟨11⟩] ⟨11⟩ (List.mem_singleton_self _)
      (List.mem_singleton_self _)).1
    revert refused
    obtain rfl := pairLowered_eq lowered
    decide +kernel

set_option maxRecDepth 8192 in
/-- Negative controls: the same lowering with the mutable root moved to `v0`'s root 10, or with no
mutable root, meets every other `LowersCore` conjunct and is refused by the owner statement
alone. -/
theorem mutable_owner_swapped_or_dropped_refused :
    ∃ mir : Lowered, Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir ∧
      (ExceptOwners ⟨mutableCore, []⟩ (numbered [⟨10⟩] mir) ∧
        ¬ LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (numbered [⟨10⟩] mir)) ∧
      (ExceptOwners ⟨mutableCore, []⟩ (numbered [] mir) ∧
        ¬ LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (numbered [] mir)) := by
  obtain ⟨mir, lowered, swapped⟩ := exceptOwners_of (numbered [⟨10⟩]) (numbered_facts [⟨10⟩])
  obtain ⟨mir', lowered', dropped⟩ := exceptOwners_of (numbered []) (numbered_facts [])
  cases Except.ok.inj (lowered.symm.trans lowered')
  refine ⟨mir, lowered, ⟨swapped, fun lowers => ?_⟩, ⟨dropped, fun lowers => ?_⟩⟩
  · have checked := checkOwnerMutability_iff.mpr ((lowersCore_iff_owners swapped).mp lowers)
    revert checked
    obtain rfl := pairLowered_eq lowered
    decide +kernel
  · have checked := checkOwnerMutability_iff.mpr ((lowersCore_iff_owners dropped).mp lowers)
    revert checked
    obtain rfl := pairLowered_eq lowered
    decide +kernel

set_option maxRecDepth 8192 in
private theorem exchanged_facts (roots : List PlaceId) (mir : Lowered)
    (lowered : Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir) :
    (exchanged roots mir).project = mir.project ∧ (exchanged roots mir).entry = mir.entry ∧
    (exchanged roots mir).declarations = mir.declarations ∧
    (exchanged roots mir).operations = mir.operations ∧
    PreservesOrigins mir.origins (exchanged roots mir).origins ∧
    BehaviorRefinement mirSemantics mirSemantics mirSemantics.result mirSemantics.result mir
      (exchanged roots mir) := by
  obtain rfl := pairLowered_eq lowered
  have origins : (exchanged roots pairLowered).origins = pairLowered.origins := by with_unfolding_all rfl
  exact ⟨rfl, rfl, rfl, by with_unfolding_all rfl, ⟨fun _ h => origins ▸ h, fun _ h => origins ▸ h⟩,
    entryRefines (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)⟩

set_option maxRecDepth 8192 in
/-- The marking follows the binding occurrence, not the root's number: exchanging the two roots
(`v0` to root 11, `v1` to root 10) changes the inferred pairing itself. Now root 10 must be the
mutable one (full `LowersCore`), and the marking `[11]` that the plain renumbering needs is
refused by the owner statement alone. -/
theorem exchanged_roots_follow_binding :
    ∃ mir : Lowered, Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir ∧
      LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (exchanged [⟨10⟩] mir) ∧
      LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (numbered [⟨11⟩] mir) ∧
      ExceptOwners ⟨mutableCore, []⟩ (exchanged [⟨11⟩] mir) ∧
      ¬ LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (exchanged [⟨11⟩] mir) := by
  obtain ⟨mir, lowered, accepted⟩ := exceptOwners_of (exchanged [⟨10⟩]) (exchanged_facts [⟨10⟩])
  obtain ⟨mir', lowered', refused⟩ := exceptOwners_of (exchanged [⟨11⟩]) (exchanged_facts [⟨11⟩])
  obtain ⟨mir'', lowered'', plain, _⟩ := mutable_owner_lowersCore
  cases Except.ok.inj (lowered.symm.trans lowered')
  cases Except.ok.inj (lowered.symm.trans lowered'')
  refine ⟨mir, lowered, (lowersCore_iff_owners accepted).mpr ?_, plain, refused, fun lowers => ?_⟩
  · obtain rfl := pairLowered_eq lowered
    exact checkOwnerMutability_iff.mp (by decide +kernel)
  · have checked := checkOwnerMutability_iff.mpr ((lowersCore_iff_owners refused).mp lowers)
    revert checked
    obtain rfl := pairLowered_eq lowered
    decide +kernel

/-! #### Block order

`splitBlocks` moves every instruction after the first of each single-block graph into a block
`⟨1⟩` reached by a jump; `reverseBlocks` reverses each graph's block array, with the same
identifiers, edges and bodies. `preservesOwnerMutability_congr_blocks` proves the owner statement
blind to that order in general; the control applies it to the registered lowering. -/

private def splitGraph (graph : MIRGraph (sliceLoweringLanguage slice0)) : MIRGraph (sliceLoweringLanguage slice0) :=
  match graph.blocks.toList with
  | [block] =>
    match block.body with
    | first :: rest =>
      ⟨graph.entry, #[⟨block.id, block.params, [first], .jump ⟨⟨1⟩, []⟩, []⟩,
        ⟨⟨1⟩, [], rest, block.ending, block.boundaryOrigins⟩]⟩
    | [] => graph
  | _ => graph

private def splitBlocks (m : Lowered) : Lowered :=
  { m with functions := List.map (fun (row : FnId × LocalTypes EarlyTy × MIRGraph (sliceLoweringLanguage slice0)) =>
      (row.1, row.2.1, splitGraph row.2.2)) m.functions }

private def reverseBlocks (m : Lowered) : Lowered :=
  { m with functions := List.map (fun (row : FnId × LocalTypes EarlyTy × MIRGraph (sliceLoweringLanguage slice0)) =>
      (row.1, row.2.1, (⟨row.2.2.entry, row.2.2.blocks.reverse⟩ : MIRGraph (sliceLoweringLanguage slice0)))) m.functions }

private theorem reverseBlocks_same (m : Lowered) :
    SameFunctionBlocks m.functions (reverseBlocks m).functions := by
  unfold reverseBlocks
  induction m.functions with
  | nil => exact .nil
  | cons row rest ih =>
    obtain ⟨fn, locals, graph⟩ := row
    exact .cons ⟨rfl, by simpa [Array.toList_reverse] using (List.reverse_perm _).symm⟩ ih

private abbrev split (roots : List PlaceId) (m : Lowered) : Lowered := splitBlocks (numbered roots m)
private abbrev reversed (roots : List PlaceId) (m : Lowered) : Lowered :=
  reverseBlocks (splitBlocks (numbered roots m))

set_option maxRecDepth 8192 in
private theorem split_facts (reverse : Bool) (roots : List PlaceId) (mir : Lowered)
    (lowered : Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir) :
    let mutant := if reverse then reversed roots mir else split roots mir
    mutant.project = mir.project ∧ mutant.entry = mir.entry ∧
    mutant.declarations = mir.declarations ∧ mutant.operations = mir.operations ∧
    PreservesOrigins mir.origins mutant.origins ∧
    BehaviorRefinement mirSemantics mirSemantics mirSemantics.result mirSemantics.result mir mutant := by
  obtain rfl := pairLowered_eq lowered
  have forward : ∀ o ∈ pairLowered.origins, o ∈ (reverseBlocks (splitBlocks (Renumber.mir shift pairLowered))).origins ∧
      o ∈ (splitBlocks (Renumber.mir shift pairLowered)).origins := by decide +kernel
  have backward : (∀ o ∈ (reverseBlocks (splitBlocks (Renumber.mir shift pairLowered))).origins, o ∈ pairLowered.origins) ∧
      ∀ o ∈ (splitBlocks (Renumber.mir shift pairLowered)).origins, o ∈ pairLowered.origins := by decide +kernel
  cases reverse
  · exact ⟨rfl, rfl, rfl, by with_unfolding_all rfl,
      ⟨backward.2, fun o member => (forward o member).2⟩,
      entryRefines (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)⟩
  all_goals exact ⟨rfl, rfl, rfl, by with_unfolding_all rfl,
    ⟨backward.1, fun o member => (forward o member).1⟩,
    entryRefines (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)⟩

set_option maxRecDepth 8192 in
/-- Block order cannot swap the mutable marking: the registered lowering with its body split into
two blocks meets `LowersCore` with `v1`'s root 11 mutable and is refused with root 10 mutable, and
reversing the block array (same identifiers, edges and bodies) gives the same two decisions. The
reversed decisions follow from the split ones by `preservesOwnerMutability_congr_blocks`. -/
theorem block_order_cannot_swap :
    ∃ mir : Lowered, Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir ∧
      LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (split [⟨11⟩] mir) ∧
      LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (reversed [⟨11⟩] mir) ∧
      ExceptOwners ⟨mutableCore, []⟩ (split [⟨10⟩] mir) ∧
      ¬ LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (split [⟨10⟩] mir) ∧
      ExceptOwners ⟨mutableCore, []⟩ (reversed [⟨10⟩] mir) ∧
      ¬ LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (reversed [⟨10⟩] mir) := by
  obtain ⟨mir, lowered, splitOk⟩ := exceptOwners_of (split [⟨11⟩]) (split_facts false [⟨11⟩])
  obtain ⟨m1, l1, reversedOk⟩ := exceptOwners_of (reversed [⟨11⟩]) (split_facts true [⟨11⟩])
  obtain ⟨m2, l2, splitBad⟩ := exceptOwners_of (split [⟨10⟩]) (split_facts false [⟨10⟩])
  obtain ⟨m3, l3, reversedBad⟩ := exceptOwners_of (reversed [⟨10⟩]) (split_facts true [⟨10⟩])
  cases Except.ok.inj (lowered.symm.trans l1)
  cases Except.ok.inj (lowered.symm.trans l2)
  cases Except.ok.inj (lowered.symm.trans l3)
  have splitOwners : PreservesOwnerMutability mutableCore (split [⟨11⟩] mir) := by
    obtain rfl := pairLowered_eq lowered
    exact checkOwnerMutability_iff.mp (by decide +kernel)
  have splitRefused : ¬ PreservesOwnerMutability mutableCore (split [⟨10⟩] mir) := by
    intro accepted
    have checked := checkOwnerMutability_iff.mpr accepted
    revert checked
    obtain rfl := pairLowered_eq lowered
    decide +kernel
  have order (roots : List PlaceId) :
      PreservesOwnerMutability mutableCore (split roots mir) ↔
        PreservesOwnerMutability mutableCore (reversed roots mir) :=
    preservesOwnerMutability_congr_blocks rfl (reverseBlocks_same _)
  exact ⟨mir, lowered, (lowersCore_iff_owners splitOk).mpr splitOwners,
    (lowersCore_iff_owners reversedOk).mpr ((order _).mp splitOwners),
    splitBad, fun lowers => splitRefused ((lowersCore_iff_owners splitBad).mp lowers),
    reversedBad, fun lowers => splitRefused ((order _).mpr ((lowersCore_iff_owners reversedBad).mp lowers))⟩

/-! #### Unmatched binders and destinations -/

/-- The origin the admitted Core input of `ownerPairView` records for `site`. -/
private def pairOrigin (site : Nat) : Origin :=
  (AList.lookup ownerPairCore.machineProgram.origins ⟨site⟩).getD testOrigin

/-- Locate the instructions at origin `moved` at origin `target` instead, keeping `moved` among
the block's boundary origins. -/
private def relocate (moved target : Origin) (m : Lowered) : Lowered :=
  { m with functions := List.map (fun (row : FnId × LocalTypes EarlyTy × MIRGraph (sliceLoweringLanguage slice0)) =>
      (row.1, row.2.1, (⟨row.2.2.entry, row.2.2.blocks.map fun b =>
        ⟨b.id, b.params, b.body.map (fun op => ⟨if op.origin = moved then target else op.origin, op.instruction⟩),
          b.ending, b.boundaryOrigins ++ [moved]⟩⟩ : MIRGraph (sliceLoweringLanguage slice0)))) m.functions }

/-- Add a declared root `root`, bound by an instruction at origin `origin` after every block body. -/
private def extraDestination (origin : Origin) (root : PlaceId) (m : Lowered) : Lowered :=
  { m with functions := List.map (fun (row : FnId × LocalTypes EarlyTy × MIRGraph (sliceLoweringLanguage slice0)) =>
      (row.1, row.2.1 ++ [(root, (.scalar (.int .u8) : EarlyTy))], (⟨row.2.2.entry, row.2.2.blocks.map fun b =>
        ⟨b.id, b.params, b.body ++ [⟨origin, .bind (ty := (.scalar (.int .u8) : EarlyTy)) ⟨root, []⟩ (.literal ⟨[7]⟩)⟩],
          b.ending, b.boundaryOrigins⟩⟩ : MIRGraph (sliceLoweringLanguage slice0)))) m.functions }

/-- `v1`'s binding instruction located at the return site (site 2) instead of site 1. -/
private abbrev unbound (roots : List PlaceId) (m : Lowered) : Lowered :=
  relocate (pairOrigin 1) (pairOrigin 2) (numbered roots m)

/-- A second destination, root 12, bound at `v1`'s site. -/
private abbrev doubled (roots : List PlaceId) (m : Lowered) : Lowered :=
  extraDestination (pairOrigin 1) ⟨12⟩ (numbered roots m)

set_option maxRecDepth 8192 in
private theorem unmatched_facts (doubling : Bool) (roots : List PlaceId) (mir : Lowered)
    (lowered : Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir) :
    let mutant := if doubling then doubled roots mir else unbound roots mir
    mutant.project = mir.project ∧ mutant.entry = mir.entry ∧
    mutant.declarations = mir.declarations ∧ mutant.operations = mir.operations ∧
    PreservesOrigins mir.origins mutant.origins ∧
    BehaviorRefinement mirSemantics mirSemantics mirSemantics.result mirSemantics.result mir mutant := by
  obtain rfl := pairLowered_eq lowered
  let relocated := relocate (pairOrigin 1) (pairOrigin 2) (Renumber.mir shift pairLowered)
  let extended := extraDestination (pairOrigin 1) ⟨12⟩ (Renumber.mir shift pairLowered)
  have forward : ∀ o ∈ pairLowered.origins, o ∈ extended.origins ∧ o ∈ relocated.origins := by
    decide +kernel
  have backward : (∀ o ∈ extended.origins, o ∈ pairLowered.origins) ∧
      ∀ o ∈ relocated.origins, o ∈ pairLowered.origins := by decide +kernel
  cases doubling
  · exact ⟨rfl, rfl, rfl, by with_unfolding_all rfl,
      ⟨backward.2, fun o member => (forward o member).2⟩,
      entryRefines (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)⟩
  all_goals exact ⟨rfl, rfl, rfl, by with_unfolding_all rfl,
    ⟨backward.1, fun o member => (forward o member).1⟩,
    entryRefines (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)⟩

set_option maxRecDepth 8192 in
/-- An unmatched binder is refused: with `v1`'s binding instruction located at the return site,
the mutable binder `v1` has no binding occurrence, and with no root marked mutable the mutant
meets every other conjunct and is refused by the owner statement alone (`OwnersResolved`: no
declared root retains `v1`). The positional reading, whose `zip` dropped the unmatched binder,
accepted it. -/
theorem unmatched_binder_refused :
    ∃ mir : Lowered, Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir ∧
      ExceptOwners ⟨mutableCore, []⟩ (unbound [] mir) ∧
      ¬ LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (unbound [] mir) ∧
      positionalAccepts mutableCore (unbound [] mir) = true := by
  obtain ⟨mir, lowered, rest⟩ := exceptOwners_of (unbound []) (unmatched_facts false [])
  refine ⟨mir, lowered, rest, fun lowers => ?_, ?_⟩
  · have checked := checkOwnerMutability_iff.mpr ((lowersCore_iff_owners rest).mp lowers)
    revert checked
    obtain rfl := pairLowered_eq lowered
    decide +kernel
  · obtain rfl := pairLowered_eq lowered
    decide +kernel

set_option maxRecDepth 8192 in
/-- An unmatched destination is refused: a second root, 12, bound at `v1`'s site makes the binding
occurrence ambiguous. Marking both roots mutable meets every other conjunct and is refused by the
owner statement alone (`OwnersResolved`: one root per binding site); marking only root 11 is
refused as well. The positional reading paired `v1` with the first root and dropped root 12, so
it accepted `[11]`. -/
theorem unmatched_destination_refused :
    ∃ mir : Lowered, Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir ∧
      ExceptOwners ⟨mutableCore, []⟩ (doubled [⟨11⟩, ⟨12⟩] mir) ∧
      ¬ LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (doubled [⟨11⟩, ⟨12⟩] mir) ∧
      ¬ PreservesOwnerMutability mutableCore (doubled [⟨11⟩] mir) ∧
      positionalAccepts mutableCore (doubled [⟨11⟩] mir) = true := by
  obtain ⟨mir, lowered, rest⟩ := exceptOwners_of (doubled [⟨11⟩, ⟨12⟩]) (unmatched_facts true [⟨11⟩, ⟨12⟩])
  refine ⟨mir, lowered, rest, fun lowers => ?_, fun accepted => ?_, ?_⟩
  · have checked := checkOwnerMutability_iff.mpr ((lowersCore_iff_owners rest).mp lowers)
    revert checked
    obtain rfl := pairLowered_eq lowered
    decide +kernel
  · have checked := checkOwnerMutability_iff.mpr accepted
    revert checked
    obtain rfl := pairLowered_eq lowered
    decide +kernel
  · obtain rfl := pairLowered_eq lowered
    decide +kernel

/-! #### Distinct binders on one root

Two Core binders can be retained at one root only if each site's destination is shared. The
mutant below redirects `v1`'s binding instruction (site 1, never reached: the program traps at
site 0) from root 11 to `v0`'s root 10 and marks only root 10 mutable. Each site still binds one
root, `v1` is still retained by a declared root, and root 10 retains a mutable binder, so the
statement of round 5, which marked a root mutable when *any* binder it retains is mutable,
accepted it. The current statement requires one binder per root and refuses it. -/

/-- Redirect every `bind` to root `source` onto root `target`. -/
private def redirectBind (source target : PlaceId) (m : Lowered) : Lowered :=
  { m with functions := List.map (fun (row : FnId × LocalTypes EarlyTy × MIRGraph (sliceLoweringLanguage slice0)) =>
      (row.1, row.2.1, (⟨row.2.2.entry, row.2.2.blocks.map fun b =>
        ⟨b.id, b.params, b.body.map (fun op => ⟨op.origin, match op.instruction with
            | .bind dst src => if dst.root = source then .bind ⟨target, dst.path⟩ src else .bind dst src
            | other => other⟩),
          b.ending, b.boundaryOrigins⟩⟩ : MIRGraph (sliceLoweringLanguage slice0)))) m.functions }

/-- `v1`'s binding instruction binds `v0`'s root 10 instead of root 11. -/
private abbrev collapsed (roots : List PlaceId) (m : Lowered) : Lowered :=
  markMutable roots (redirectBind ⟨11⟩ ⟨10⟩ (Renumber.mir shift m))

/-- The binding-occurrence statement of round 5: `OwnersResolved` without the one-binder-per-root
clause, with the same slot and listing clauses. Kept as a check to show what the control below
refuses that it accepted. -/
private def round5Accepts (core : CoreInput (sliceLanguage slice0)) (mir : Lowered) : Bool :=
  let resolved (fn : FnId) (locals : LocalTypes EarlyTy) (graph : MIRGraph (sliceLoweringLanguage slice0)) :=
    match AList.lookup core.machineProgram.body.fns fn with
    | none => true
    | some function =>
      graph.entryParamRoots.all (·.length == function.params.length) &&
      (stmtBindingSites function.body).all (fun (_, site) =>
        (graph.rootsBoundAtSite site).all fun bound => (graph.rootsBoundAtSite site).all (bound == ·)) &&
      (function.params.map Prod.fst ++ (stmtBindingSites function.body).map Prod.fst).all fun owner =>
        !coreOwnerMutable core owner ||
          locals.any fun slot => (retainedOwners core fn graph slot.1).contains owner
  (mir.functions.all fun row => resolved row.1 row.2.1 row.2.2 &&
    row.2.1.all fun slot =>
      ((AList.lookup mir.mutableLocals row.1).getD []).contains slot.1 ==
        retainsMutableOwner core row.1 row.2.2 slot.1) &&
  (mir.mutableLocals.all fun entry => entry.2.all fun root =>
    mir.functions.any fun row => row.1 == entry.1 && row.2.1.any (·.1 == root) &&
      retainsMutableOwner core row.1 row.2.2 root)

set_option maxRecDepth 8192 in
private theorem collapsed_facts (roots : List PlaceId) (mir : Lowered)
    (lowered : Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir) :
    (collapsed roots mir).project = mir.project ∧ (collapsed roots mir).entry = mir.entry ∧
    (collapsed roots mir).declarations = mir.declarations ∧
    (collapsed roots mir).operations = mir.operations ∧
    PreservesOrigins mir.origins (collapsed roots mir).origins ∧
    BehaviorRefinement mirSemantics mirSemantics mirSemantics.result mirSemantics.result mir
      (collapsed roots mir) := by
  obtain rfl := pairLowered_eq lowered
  have origins : (collapsed roots pairLowered).origins = pairLowered.origins := by with_unfolding_all rfl
  exact ⟨rfl, rfl, rfl, by with_unfolding_all rfl, ⟨fun _ h => origins ▸ h, fun _ h => origins ▸ h⟩,
    entryRefines (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)⟩

set_option maxRecDepth 8192 in
/-- Distinct binders on one root are refused: with `v1`'s binding redirected to `v0`'s root 10
and only root 10 marked mutable, the mutant meets every other `LowersCore` conjunct and is
refused by the owner statement alone (`OwnersResolved`: root 10 retains both `v0` and `v1`). The
round 5 statement accepted it. The legitimate lowering, `v1`'s own root 11 mutable, is still
accepted (`mutable_owner_lowersCore`). -/
theorem distinct_binders_one_root_refused :
    ∃ mir : Lowered, Concrete.Core.LowerMIR.lowerUnchecked ownerPairCore = .ok mir ∧
      ExceptOwners ⟨mutableCore, []⟩ (collapsed [⟨10⟩] mir) ∧
      ¬ LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (collapsed [⟨10⟩] mir) ∧
      round5Accepts mutableCore (collapsed [⟨10⟩] mir) = true ∧
      LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩ (numbered [⟨11⟩] mir) := by
  obtain ⟨mir, lowered, rest⟩ := exceptOwners_of (collapsed [⟨10⟩]) (collapsed_facts [⟨10⟩])
  obtain ⟨mir', lowered', accepted, _⟩ := mutable_owner_lowersCore
  cases Except.ok.inj (lowered.symm.trans lowered')
  refine ⟨mir, lowered, rest, fun lowers => ?_, ?_, accepted⟩
  · have checked := checkOwnerMutability_iff.mpr ((lowersCore_iff_owners rest).mp lowers)
    revert checked
    obtain rfl := pairLowered_eq lowered
    decide +kernel
  · obtain rfl := pairLowered_eq lowered
    decide +kernel

set_option maxRecDepth 4096 in
private theorem substitutedOriginsPreserved :
    PreservesOrigins (List.map Prod.snd retainedOwnerCore.machineProgram.origins) (retainedOwnerMIR true).origins := by
  let bound := (AList.lookup retainedOwnerCore.machineProgram.origins ⟨0⟩).getD testOrigin
  let returned := (AList.lookup retainedOwnerCore.machineProgram.origins ⟨1⟩).getD testOrigin
  with_unfolding_all
    change PreservesOrigins [bound, returned] [bound, bound, returned]
  constructor
  · intro o member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member ⊢
    exact member.elim Or.inl id
  · intro o member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member ⊢
    exact member.elim Or.inl (fun h => Or.inr (Or.inr h))

set_option maxRecDepth 4096 in
private theorem substitutedOwnerAssigns :
    (retainedOwnerMIR true).Step ownerFixtureBound ownerFixtureBound.advance := by
  with_unfolding_all
    exact ⟨rfl, _, _, _, rfl, ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, rfl, nofun⟩, rfl⟩

set_option maxRecDepth 4096 in
private theorem ownerFixtureObservations (substituted : Bool) :
    let mir := retainedOwnerMIR substituted
    let done := if substituted then ownerFixtureBound.advance else ownerFixtureBound
    mir.terminalObservation done = some (.returned 42 ByteArray.empty) ∧
      (MIR.Execution (language := earlyFixtureLanguage)).trace mir done = [] := by
  cases substituted <;> with_unfolding_all exact ⟨rfl, rfl⟩

example :
    PreservesOwnerMutability retainedOwnerCore (retainedOwnerMIR false) ∧
    PreservesOrigins (List.map Prod.snd retainedOwnerCore.machineProgram.origins) (retainedOwnerMIR true).origins ∧
    (retainedOwnerMIR true).Step ownerFixtureBound ownerFixtureBound.advance ∧
    (retainedOwnerMIR true).terminalObservation ownerFixtureBound.advance =
      (retainedOwnerMIR false).terminalObservation ownerFixtureBound ∧
    (MIR.Execution (language := earlyFixtureLanguage)).trace
        (retainedOwnerMIR true) ownerFixtureBound.advance =
      (MIR.Execution (language := earlyFixtureLanguage)).trace
        (retainedOwnerMIR false) ownerFixtureBound ∧
    ¬ LowersUnchecked retainedOwnerCore (retainedOwnerMIR true) ∧
    ¬ LowersCore ⟨retainedOwnerCore, []⟩ (retainedOwnerMIR true) :=
  ⟨retainedOwnerAccepted, substitutedOriginsPreserved, substitutedOwnerAssigns,
    (ownerFixtureObservations true).1.trans (ownerFixtureObservations false).1.symm,
    (ownerFixtureObservations true).2.trans (ownerFixtureObservations false).2.symm,
    fun ⟨_, lowered⟩ => substitutedOwnerRefused lowered.2.2.2.2.1.1, fun h => substitutedOwnerRefused h.2.2.2.2.1.1⟩

end StageInterfaceControls
