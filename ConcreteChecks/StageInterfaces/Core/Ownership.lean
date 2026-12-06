import ConcreteChecks.StageInterfaces.Frontend.Literals
import ConcreteChecks.StageInterfaces.Memory.Fixtures
import ConcreteChecks.StageInterfaces.D5Core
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
  ⟨elaborationSource.project, early,  .straightLine (.zero
    ⟨[⟨⟨⟨storeRoot.id⟩, .atom (.lit 42)⟩, resultSpan, resultSpan, (), .unnamed none⟩], .var ⟨storeRoot.id⟩, resultSpan, resultSpan⟩) rfl⟩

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
  preservesOwnerMutability_of_immutable (ownership_immutable_of_all (by with_unfolding_all rfl)) rfl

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
    ⟨preservesOwnerMutability_of_immutable
      (ownership_immutable_of_all (by with_unfolding_all rfl)) noMutableRoot, declarations⟩,
    behaviorTrans behavior refines⟩
  · subst hmir; with_unfolding_all rfl
  · subst hmir; with_unfolding_all rfl
  · unfold ConsumesEvidence at consumes ⊢
    rw [sameOperations]
    exact consumes

/-- `let v0 = 255 + 1; let v1 = 7; return v1;`: two binders of one function, at sites 0 and 1. -/
private def twoOwnerView : AdmissionView :=
  .zero {
    bindings := [⟨⟨⟨0⟩, .add (.lit 255) (.lit 1)⟩, spanMain, spanDecl, (spanLeft, spanRight), .unnamed none⟩,
      ⟨⟨⟨1⟩, .atom (.lit 7)⟩, spanRet, spanDecl, (), .unnamed none⟩]
    ret := .var ⟨1⟩
    returnSpan := spanRet
    resultSpan := spanRet
  }

/-- The Core input of `twoOwnerView` with binder `owner` declared mutable: the admission
machine (`AdmissionView.execution`) with that one descriptor flag set. No slice 0 or slice 1
source declares a mutable binder, so this flag is the only part not produced by admission. -/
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
      p.bindingOrigins ++ [p.endingOrigin]⟩⟩

/-- `v0` (site 0) is mutable; `v1` (site 1) is not. -/
private abbrev mutableCore := withMutableOwner twoOwnerView ⟨0⟩

/-- Set the mutable roots of the entry function. -/
private def markMutable (roots : List PlaceId) (m : MIR (sliceLoweringLanguage slice0) testProfile) :
    MIR (sliceLoweringLanguage slice0) testProfile :=
  { m with mutableLocals := [(earlyEntry, roots)] }

/-- `stmt` binds `owner` (the helper of the pre-reseal statement). -/
private def bindsOwner {O : Exec.Operands} (owner : ConcreteSpec.Var) : Exec.Stmt O → Bool
  | .bind var .. => var == owner
  | .call dst .. | .prim dst .. => dst == some owner
  | .seq first second | .cond _ first second _ | .loop _ first _ second _ =>
    bindsOwner owner first || bindsOwner owner second
  | .block _ body => bindsOwner owner body
  | _ => false

/-- The identity-numbered owner statement in force before the 2026-12-06 reseal. -/
private def IdentityOwnerMutability (core : CoreInput (sliceLanguage slice0))
    (mir : MIR (sliceLoweringLanguage slice0) testProfile) : Prop :=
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

set_option maxRecDepth 8192 in
/-- Positive control: renumbered real lowered output whose root 10 (`v0`'s) is mutable meets the
owner contract, and the identity-numbered statement refused it (root 10 names no binder). -/
theorem renumbered_mutable_owner_accepted :
    ∃ mir : MIR (sliceLoweringLanguage slice0) testProfile,
      Concrete.Core.LowerMIR.lowerUnchecked (mkCore twoOwnerView) = .ok mir ∧
      PreservesOwnerMutability mutableCore (markMutable [⟨10⟩] (Renumber.mir shift mir)) ∧
        ¬ IdentityOwnerMutability mutableCore (markMutable [⟨10⟩] (Renumber.mir shift mir)) := by
  obtain ⟨mir, lowered⟩ : ∃ mir : MIR (sliceLoweringLanguage slice0) testProfile,
      Concrete.Core.LowerMIR.lowerUnchecked (mkCore twoOwnerView) = .ok mir := ⟨_, rfl⟩
  have concrete : Concrete.Core.LowerMIR.lowerUnchecked (profile := testProfile)
      (mkCore twoOwnerView) = .ok mir := lowered
  have hmir : mir = _ := Except.ok.inj (concrete.symm.trans rfl)
  refine ⟨mir, lowered, checkOwnerMutability_iff.mp (by subst hmir; decide +kernel), ?_⟩
  intro identity
  have refused := (identity.2 earlyEntry [⟨10⟩] ⟨10⟩ (List.mem_singleton_self _)
    (List.mem_singleton_self _)).1
  revert refused
  subst hmir
  decide +kernel

set_option maxRecDepth 8192 in
/-- Negative control: the same lowering with mutability swapped between the two binders of one
function (`v1`'s root 11 mutable, `v0`'s root 10 not) is refused. -/
theorem swapped_owner_refused :
    ∃ mir : MIR (sliceLoweringLanguage slice0) testProfile,
      Concrete.Core.LowerMIR.lowerUnchecked (mkCore twoOwnerView) = .ok mir ∧
      ¬ PreservesOwnerMutability mutableCore (markMutable [⟨11⟩] (Renumber.mir shift mir)) ∧
        ¬ LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩
          (markMutable [⟨11⟩] (Renumber.mir shift mir)) := by
  obtain ⟨mir, lowered⟩ : ∃ mir : MIR (sliceLoweringLanguage slice0) testProfile,
      Concrete.Core.LowerMIR.lowerUnchecked (mkCore twoOwnerView) = .ok mir := ⟨_, rfl⟩
  have concrete : Concrete.Core.LowerMIR.lowerUnchecked (profile := testProfile)
      (mkCore twoOwnerView) = .ok mir := lowered
  have hmir : mir = _ := Except.ok.inj (concrete.symm.trans rfl)
  have refused : ¬ PreservesOwnerMutability mutableCore (markMutable [⟨11⟩] (Renumber.mir shift mir)) :=
    fun accepted => absurd (checkOwnerMutability_iff.mpr accepted) (by subst hmir; decide +kernel)
  exact ⟨mir, lowered, refused, fun lowers => refused lowers.2.2.2.2.1.1⟩

set_option maxRecDepth 8192 in
/-- Negative control: the same lowering with the mutable binder `v0`'s root 10 left immutable is
refused. Before the reseal an empty owner map made this pass. -/
theorem dropped_mutable_owner_refused :
    ∃ mir : MIR (sliceLoweringLanguage slice0) testProfile,
      Concrete.Core.LowerMIR.lowerUnchecked (mkCore twoOwnerView) = .ok mir ∧
      ¬ PreservesOwnerMutability mutableCore (markMutable [] (Renumber.mir shift mir)) ∧
        ¬ LowersCore (language := sliceLanguage slice0) ⟨mutableCore, []⟩
          (markMutable [] (Renumber.mir shift mir)) := by
  obtain ⟨mir, lowered⟩ : ∃ mir : MIR (sliceLoweringLanguage slice0) testProfile,
      Concrete.Core.LowerMIR.lowerUnchecked (mkCore twoOwnerView) = .ok mir := ⟨_, rfl⟩
  have concrete : Concrete.Core.LowerMIR.lowerUnchecked (profile := testProfile)
      (mkCore twoOwnerView) = .ok mir := lowered
  have hmir : mir = _ := Except.ok.inj (concrete.symm.trans rfl)
  have refused : ¬ PreservesOwnerMutability mutableCore (markMutable [] (Renumber.mir shift mir)) :=
    fun accepted => absurd (checkOwnerMutability_iff.mpr accepted) (by subst hmir; decide +kernel)
  exact ⟨mir, lowered, refused, fun lowers => refused lowers.2.2.2.2.1.1⟩

/-! ### Several binders sharing one origin

The registered lowering locates each binder's root at its own origin, so the fixture below
mutates its output: the Core origin table locates both binding sites of `twoOwnerView` at the
origin of site 0, and the renumbered lowering's instructions are relabeled the same way. At that
origin, `v0` (mutable) is the first binder and `v1` the second; MIR root 10 is the first bound
root and root 11 the second. The binder occurrence and the destination position relate `v0` to
root 10 and `v1` to root 11. -/

/-- Locate every occurrence of origin `moved` at origin `kept`. -/
private def mergeOrigin (moved kept : Origin) (origin : Origin) : Origin :=
  if origin = moved then kept else origin

/-- The origin the admitted Core input of `twoOwnerView` records for `site`. -/
private def twoOwnerOrigin (site : Nat) : Origin :=
  (AList.lookup (mkCore twoOwnerView).machineProgram.origins ⟨site⟩).getD testOrigin

private abbrev sharing : Origin → Origin := mergeOrigin (twoOwnerOrigin 1) (twoOwnerOrigin 0)

/-- `mutableCore` with its origin table relabeled by `relabel`. -/
private def relabelCore (relabel : Origin → Origin) (v : AdmissionView) (owner : ConcreteSpec.Var) :
    CoreInput (sliceLanguage v.slice) :=
  match withMutableOwner v owner with
  | ⟨project, slice, .integrated ⟨ownership, decls, body, entry, origins⟩⟩ =>
    ⟨project, slice, .integrated ⟨ownership, decls, body, entry,
      List.map (fun (row : SiteId × Origin) => (row.1, relabel row.2)) origins⟩⟩
  | core => core

/-- `v0` and `v1` are bound at sites located at one origin; `v0` is mutable. -/
private abbrev sharedCore := relabelCore sharing twoOwnerView ⟨0⟩

/-- Relabel a trap terminator's origin. -/
private def relabelTerm {Ty : Type} {lang : LoweringLanguage Ty} (relabel : Origin → Origin) :
    Terminator (Sigma (Read Ty (Literal Ty))) (Read Ty (Literal Ty) lang.bool) →
      Terminator (Sigma (Read Ty (Literal Ty))) (Read Ty (Literal Ty) lang.bool)
  | .trap kind origin => .trap kind (relabel origin)
  | other => other

/-- Relabel every origin of a MIR program: instructions, control boundaries and traps. -/
private def relabelMIR (relabel : Origin → Origin)
    (m : MIR (sliceLoweringLanguage slice0) testProfile) : MIR (sliceLoweringLanguage slice0) testProfile :=
  { m with
    functions := List.map (fun (row : FnId × LocalTypes EarlyTy × MIRGraph (sliceLoweringLanguage slice0)) =>
      (row.1, row.2.1, ⟨row.2.2.entry, row.2.2.blocks.map fun b =>
        ⟨b.id, b.params, b.body.map (fun op => ⟨relabel op.origin, op.instruction⟩),
          relabelTerm (lang := sliceLoweringLanguage slice0) relabel b.ending,
          b.boundaryOrigins.map relabel⟩⟩)) m.functions }

/-- The pre-positional reading: a binder bound at a site is retained by every root that an
instruction at the site's origin binds. -/
private def originOnlyMutable (core : CoreInput (sliceLanguage slice0)) (fn : FnId)
    (graph : MIRGraph (sliceLoweringLanguage slice0)) (root : PlaceId) : Bool :=
  match AList.lookup core.machineProgram.body.fns fn with
  | none => false
  | some function => (stmtBindingSites function.body).any fun (owner, site) =>
    coreOwnerMutable core owner &&
      match AList.lookup core.machineProgram.origins site with
      | none => false
      | some origin => (graph.rootsBoundAt origin).contains root

/-- The owner statement under the pre-positional reading, at declared roots. -/
private def OriginOnlyOwnerMutability (core : CoreInput (sliceLanguage slice0))
    (mir : MIR (sliceLoweringLanguage slice0) testProfile) : Prop :=
  ∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
    ∀ root ty, (root, ty) ∈ locals →
      ((AList.lookup mir.mutableLocals fn).getD []).contains root = originOnlyMutable core fn graph root

private theorem originOnly_check {core : CoreInput (sliceLanguage slice0)}
    {mir : MIR (sliceLoweringLanguage slice0) testProfile} (h : OriginOnlyOwnerMutability core mir) :
    (mir.functions.all fun row => row.2.1.all fun slot =>
      ((AList.lookup mir.mutableLocals row.1).getD []).contains slot.1 ==
        originOnlyMutable core row.1 row.2.2 slot.1) = true := by
  simp only [List.all_eq_true, beq_iff_eq]
  intro row member slot inSlot
  exact h row.1 row.2.1 row.2.2 member slot.1 slot.2 inSlot

private abbrev sharedMIR (roots : List PlaceId) (m : MIR (sliceLoweringLanguage slice0) testProfile) :=
  markMutable roots (relabelMIR sharing (Renumber.mir shift m))

set_option maxRecDepth 8192 in
/-- Positive control: with `v0` and `v1` at one origin, marking `v0`'s root 10 mutable meets the
owner contract; the origin-only reading refused it, since root 11 also binds at that origin. -/
theorem shared_origin_owner_accepted :
    ∃ mir : MIR (sliceLoweringLanguage slice0) testProfile,
      Concrete.Core.LowerMIR.lowerUnchecked (mkCore twoOwnerView) = .ok mir ∧
      PreservesOwnerMutability sharedCore (sharedMIR [⟨10⟩] mir) ∧
      ¬ OriginOnlyOwnerMutability sharedCore (sharedMIR [⟨10⟩] mir) := by
  obtain ⟨mir, lowered⟩ : ∃ mir : MIR (sliceLoweringLanguage slice0) testProfile,
      Concrete.Core.LowerMIR.lowerUnchecked (mkCore twoOwnerView) = .ok mir := ⟨_, rfl⟩
  have concrete : Concrete.Core.LowerMIR.lowerUnchecked (profile := testProfile)
      (mkCore twoOwnerView) = .ok mir := lowered
  have hmir : mir = _ := Except.ok.inj (concrete.symm.trans rfl)
  refine ⟨mir, lowered, checkOwnerMutability_iff.mp (by subst hmir; decide +kernel), ?_⟩
  exact fun accepted => absurd (originOnly_check accepted) (by subst hmir; decide +kernel)

set_option maxRecDepth 8192 in
/-- Negative control: with `v0` and `v1` at one origin, marking the second bound root (11, `v1`'s)
mutable instead of the first is refused. -/
theorem shared_origin_swap_refused :
    ∃ mir : MIR (sliceLoweringLanguage slice0) testProfile,
      Concrete.Core.LowerMIR.lowerUnchecked (mkCore twoOwnerView) = .ok mir ∧
      ¬ PreservesOwnerMutability sharedCore (sharedMIR [⟨11⟩] mir) ∧
      ¬ LowersCore (language := sliceLanguage slice0) ⟨sharedCore, []⟩ (sharedMIR [⟨11⟩] mir) := by
  obtain ⟨mir, lowered⟩ : ∃ mir : MIR (sliceLoweringLanguage slice0) testProfile,
      Concrete.Core.LowerMIR.lowerUnchecked (mkCore twoOwnerView) = .ok mir := ⟨_, rfl⟩
  have concrete : Concrete.Core.LowerMIR.lowerUnchecked (profile := testProfile)
      (mkCore twoOwnerView) = .ok mir := lowered
  have hmir : mir = _ := Except.ok.inj (concrete.symm.trans rfl)
  have refused : ¬ PreservesOwnerMutability sharedCore (sharedMIR [⟨11⟩] mir) :=
    fun accepted => absurd (checkOwnerMutability_iff.mpr accepted) (by subst hmir; decide +kernel)
  exact ⟨mir, lowered, refused, fun lowers => refused lowers.2.2.2.2.1.1⟩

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
