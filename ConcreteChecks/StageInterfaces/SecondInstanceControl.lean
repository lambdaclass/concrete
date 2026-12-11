import Concrete.Certificate
import ConcreteChecks.StageInterfaces.Slice0EndToEnd

/-!
Reuse of the registered-instance engine without engine edits (R-0743 step 7d.1).

* A second registration (`decliningRegistration`) selects, at the Slice 0 LCB checked key, an
  instance that registers a certified declining SSA pass, with its own chain
  (`decliningChains`: spine, root and fixed statement) and its own claim. The theorem-chain gate
  checks that registration with no edit (`scripts/checks/compiler/theorem_chain.lean`). The
  instance is built and replayed through one value of the shared selection
  (`Driver.selectClaim`, `build_and_replay`): the CLI's phases at that selection
  (`Driver.ClaimSelection.sourcePhase`, `Driver.ClaimSelection.finish`) produce the
  kernel-evaluated run on `20 + 22`, and replay's run binding (`Certificate.InstanceRunAt`) at the
  same selection holds for it; the derived theorem applies to that exact output.
* The registered Slice 0 LLVM instance is selected by its key through the same selection and
  replay-facing run binding; a profile of the other backend is rejected at selection, and one
  run binds one BIR carrier and one output. Under the printer premise its run is realized by
  the route's LLVM witness. The binding of a concrete LLVM run's BIR carrier and ordered module
  bytes to the selected claim and codec is in `ConcreteChecks.Certificate.Selection` (the answer run
  at the production profile, `SelectedLLVMPreLinkChecks`), with the test codec and certificate of
  `ConcreteChecks.Certificate.Receipt`.
* A distinct slice has no registered instance: a registration with a claim for it, whose codec
  encodes that slice's BIR carrier, is refused at selection by the real unsupported-slice
  refusal, and the registered pipeline refuses a source tagged with it.
-/

namespace ConcreteChecks.StageInterfaces.SecondInstanceControl

open Concrete Concrete.Contracts Concrete.Interfaces Concrete.Chain
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open ConcreteChecks.StageInterfaces.Slice0EndToEnd (source stream ast)

/-! ## A second LCB instance with a certified declining SSA pass -/

/-- The production bundle with one SSA pass that declines every input. -/
def declining (profile : Profile) : Passes slice0 profile :=
  { Concrete.Slice0EndToEnd.passes profile with
    passesAt := fun k => match k with
      | .ssa => [fun _ budget => (none, budget)]
      | _ => [] }

/-- The instance registers the declining bundle at every LCB profile. -/
def decliningInstance : Driver.ExecutableInstance ⟨slice0, .lcb, .checked⟩ :=
  ⟨fun p => declining p.val⟩

theorem declining_certified (profile : Profile) (k : IRPoint) :
    PassesCertified (declining profile) k := by
  refine (passesCertified_iff_mem _ _).mpr ?_
  intro pass member
  cases k <;> simp only [declining, Concrete.Slice0EndToEnd.passes] at member <;> cases member
  · exact fun _ budget => ⟨Nat.le_refl budget, fun _ _ _ declined => nomatch declined⟩
  · rename_i tail; cases tail

/-- The instance's chain witness: the same canonical stage theorems, and the declining pass's
certification at its block. -/
theorem decliningSpine {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    SlotChainProof (declining (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))
      (routeSlots .checked) :=
  .cons (slot := .lexer) (Frontend.Validate.lexer_sound _ rfl) <|
  .cons (slot := .parser) (Frontend.Validate.parser_sound _) <|
  .cons (slot := .elaborator) (Frontend.Validate.elaborator_sound _ rfl) <|
  .cons (slot := .admission) (IntegratedCore.admission_sound _ rfl) <|
  .cons (slot := .lowerCore) (Core.LowerMIR.lowerCore_sound _ rfl) <|
  .cons (slot := .mirPasses) (declining_certified _ .mir) <|
  .cons (slot := .lowerMemory) (Memory.Validate.lowerMemory_sound _ rfl) <|
  .cons (slot := .memoryPasses) (declining_certified _ .memory) <|
  .cons (slot := .buildSSA) (Memory.ReferenceSSA.buildSSA_sound _ rfl) <|
  .cons (slot := .ssaPasses) (declining_certified _ .ssa) <|
  .cons (slot := .buildBIR) (BIR.Build.build_registered_sound _ rfl) <|
  .cons (slot := .birPasses) (declining_certified _ .bir) <|
  .cons (slot := .emit) (Backend.ValidateEmit.emit_sound_lcb _ rfl rfl) .nil

/-- The key at which the second registration selects the declining instance. -/
abbrev lcbKey : Driver.InstanceKey := ⟨slice0, .lcb, .checked⟩

/-- The second registration's instance selection: the declining instance at the LCB checked key,
the CLI's selection at every other key. -/
def decliningSelect (key : Driver.InstanceKey) : Except Refusal (Driver.ExecutableInstance key) :=
  if h : key = lcbKey then .ok (cast (congrArg Driver.ExecutableInstance h.symm) decliningInstance)
  else Driver.select key

/-- The second registration's selection domain is the registered keys. -/
theorem decliningSelect_ok_iff (key : Driver.InstanceKey) :
    (∃ inst, decliningSelect key = .ok inst) ↔ key ∈ Driver.registeredKeys := by
  unfold decliningSelect
  split
  · rename_i h
    subst h
    exact ⟨fun _ => by decide, fun _ => ⟨_, rfl⟩⟩
  · exact Driver.select_ok_iff key

/-- The entry invariant of a successful run of the declining bundle: it is wired to the registered
lexer and elaborator. -/
theorem decliningReady {profile : Profile} {route : Route} {input : Source}
    {output : BackendOutput profile} (ran : (Registry.pipeline (declining profile) route).run input = .ok output) :
    (Registry.pipeline (declining profile) route).Ready input :=
  Concrete.Slice0EndToEnd.readyOf rfl rfl ran

/-- The second instance's fixed statement: every successful checked run of the declining bundle on
an LCB profile refines its source program. -/
def DecliningSourceToLCB : Prop :=
  ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} {input : Source}
    {output : LCBInput (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)},
    (Registry.pipeline (declining (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))
      .checked).run input = .ok output →
    SourceToLCB (declining (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)) input output

/-- The second instance's root: the chain composer applied to its witness and the run. -/
theorem declining_refines : DecliningSourceToLCB :=
  fun {target maxSlots maxStack maxWork input output} ran =>
    And.left (Chain.compose (backend := .lcb) (bundle := declining)
      (profile := Concrete.Slice0EndToEnd.runProfile target maxSlots maxStack maxWork) decliningSpine
      ⟨input, output, ran⟩ (decliningReady ran))

/-- The second instance's driver statement: every successful typed run of the selected declining
instance at a full LCB profile refines its source program. -/
def DecliningDriverRefines : Prop :=
  ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} {input : Source}
    {output : LCBInput (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)},
    Driver.runFor decliningInstance
      ⟨Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork, rfl⟩ input = .ok output →
    SourceToLCB (declining (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)) input output

/-- The second instance's driver transfer: its root at the selected instance's typed run. -/
theorem declining_run_refines : DecliningDriverRefines := fun ran =>
  declining_refines ((congrArg (Except.mapError Driver.Failure.erase) ran).symm.trans
    (Driver.run_erase _ _ _)).symm

/-- The binding of the second instance's slots: the Slice 0 LCB stage theorems, and the
declining bundle's certification at every pass block (whose coverage is the block's soundness
from certification, `Driver.passBlockContract`). -/
def decliningBinding : (s : AnySlot) → Driver.SlotBinding s.slot.kind
  | ⟨_, _, .mirPasses⟩ => .passes ``declining_certified
  | ⟨_, _, .memoryPasses⟩ => .passes ``declining_certified
  | ⟨_, _, .ssaPasses⟩ => .passes ``declining_certified
  | ⟨_, _, .birPasses⟩ => .passes ``declining_certified
  | s => Driver.slice0Binding .lcb s

/-- The second instance's chain at its key. -/
def decliningChain : Driver.ChainEntry :=
  { Driver.slice0Chain lcbKey with
    passes := ``declining, binding := decliningBinding, spine := ``decliningSpine, adapters := []
    root := ``declining_refines, rootStatement := ``DecliningSourceToLCB
    driver := (``declining_run_refines, ``DecliningDriverRefines) }

/-- The second registration's chains: the second instance's at its key, the registered ones
elsewhere. -/
def decliningChains : List Driver.ChainEntry :=
  Driver.registeredKeys.map fun key => if key = lcbKey then decliningChain else Driver.slice0Chain key

/-- The second registration's claim at its key. -/
def decliningClaim (format : Nat) : Driver.ClaimId := ⟨lcbKey, ``DecliningSourceToLCB, format, 1⟩

/-- The second registration shared by build and replay: its instance selection, its claim at its
key and the Slice 0 claims elsewhere, over a Slice 0 codec. -/
def decliningRegistration (codec : Certificate.ClaimCodec slice0) : Certificate.ClaimRegistry where
  select := decliningSelect
  claims key :=
    if h : key = lcbKey then
      some ⟨decliningClaim codec.format, cast (by rw [h]) codec⟩
    else (Certificate.slice0Claims codec).claims key
  format := Certificate.ClaimCodec.format

def slice1 : Slice := ⟨⟨1, by decide⟩⟩

/-- The distinct slice has no registered instance. -/
def Slice1Refused : Prop := ∀ backend route, (Driver.select ⟨slice1, backend, route⟩).toBool = false

theorem slice1_refused : Slice1Refused := fun backend route => by cases backend <;> cases route <;> decide

abbrev lcbProfile : Driver.ProfileFor .lcb :=
  ⟨Concrete.Slice0EndToEnd.LCBProfile .aarch64Macos 8 4096 1000000, rfl⟩

universe u v in
private theorem ok_of_isSome {ε : Type u} {α : Type v} {x : Except ε α} (h : x.toOption.isSome = true) :
    x = .ok (x.toOption.get h) := by
  cases x with
  | error _ => cases h
  | ok _ => rfl

private theorem run_next {A R B C : Type} (stage : Stage A R B) (rest : Pipeline B C) (x : A) {y : B}
    (h : stage.run x = .ok y) : (Pipeline.next stage rest).run x = rest.run y := by
  simp only [Pipeline.run, h]

private theorem some_ok_of_isSome {ε α : Type} {x : Option (Except ε α)}
    (h : (x.bind (·.toOption)).isSome = true) :
    x = some (.ok ((x.bind (·.toOption)).get h)) := by
  cases x with
  | none => cases h
  | some result =>
    cases result with
    | error _ => cases h
    | ok _ => rfl

private theorem lexed : (Concrete.Lex.lexStream source).toOption.isSome = true := by
  decide +kernel

private theorem parsedSparse :
    ((Concrete.Parse.KernelEval.runEarlySparse stream.parserView).2.bind (·.toOption)).isSome = true := by
  decide +kernel

private theorem lexRun :
    (registry (declining lcbProfile.val)).lexer.run source = .ok stream := ok_of_isSome lexed

private theorem parseRun :
    (registry (declining lcbProfile.val)).parser.run stream = .ok ast :=
  Concrete.Parse.KernelEval.parserEntry_run_of_sparse (some_ok_of_isSome parsedSparse)

set_option maxRecDepth 8192 in
private theorem compiled :
    ((Registry.pipeline (declining lcbProfile.val) .checked).run source).toOption.isSome = true := by
  change ((Pipeline.next (registry (declining lcbProfile.val)).lexer
    (.next (registry (declining lcbProfile.val)).parser _)).run source).toOption.isSome = true
  rw [run_next _ _ _ lexRun, run_next _ _ _ parseRun]
  decide +kernel

/-- The exact output of the second instance's registered run. -/
def output : LCBInput lcbProfile.val :=
  ((Registry.pipeline (declining lcbProfile.val) .checked).run source).toOption.get compiled

theorem ran : (Registry.pipeline (declining lcbProfile.val) .checked).run source = .ok output :=
  ok_of_isSome compiled

/-- The engine runs the second instance unchanged: its typed run erases to the registered run. -/
theorem runFor_ran :
    (Driver.runFor decliningInstance lcbProfile source).mapError Driver.Failure.erase = .ok output :=
  (Driver.run_erase _ _ _).trans ran

/-- **The chain derives the source theorem for the second instance**: its registered root
applies to the exact output. -/
theorem refines : SourceToLCB (declining lcbProfile.val) source output :=
  declining_refines ran

/-! ## The second registration through build and replay -/

/-- The second registration's instance at the LCB checked key, through its own selection. -/
theorem declining_selected : decliningSelect lcbKey = .ok decliningInstance := rfl

/-- The test codec of the second registration: identity hashing, content-free encoders. The
canonical codec is step 7d.4's (ISS-0160). -/
def codec : Certificate.ClaimCodec slice0 :=
  ⟨⟨1, fun _ bytes => ⟨bytes⟩, fun _ => .empty, fun _ => .empty, fun _ => .empty, fun _ => .empty,
    fun _ => .empty, fun _ => .empty, fun _ _ => True⟩, fun b => ⟨#[b.functions.length.toUInt8]⟩⟩

/-- The selection build and replay share: the second registration's claim at the LCB checked key
and the full profile (`Driver.selectClaim`). -/
abbrev Selected (sel : Certificate.ClaimSelection lcbKey lcbProfile) : Prop :=
  Driver.selectClaim (decliningRegistration codec) lcbKey lcbProfile (decliningClaim codec.format) =
    .ok sel

/-- The shared selection succeeds. -/
theorem selects : ∃ sel, Selected sel := ⟨_, rfl⟩

/-- A selection of the second registration's claim at its key is of the declining instance: the
instance the registration's selection returns there, with the registration's codec. -/
theorem selected_instance {sel : Certificate.ClaimSelection lcbKey lcbProfile} (selected : Selected sel) :
    sel.inst = decliningInstance ∧ sel.codec = codec := by
  have ⟨inst, claims, _⟩ := Driver.selectClaim_ok selected
  have chosen : decliningSelect lcbKey = .ok sel.inst := inst
  rw [declining_selected] at chosen
  have registered : (decliningRegistration codec).claims lcbKey =
      some ⟨decliningClaim codec.format, codec⟩ := rfl
  rw [registered] at claims
  exact ⟨(Except.ok.inj chosen).symm, ((Driver.ClaimEntry.mk.inj (Option.some.inj claims)).2).symm⟩

/-- **Build**: the CLI's two phases at the shared selection (`Driver.ClaimSelection.sourcePhase`,
then `Driver.ClaimSelection.finish` at the full profile) produce the exact output. -/
theorem built {sel : Certificate.ClaimSelection lcbKey lcbProfile} (selected : Selected sel) :
    (sel.sourcePhase source).bind sel.finish = .ok output := by
  rw [Driver.ClaimSelection.phases_eq_run sel sel rfl
    ((selected_instance selected).1 ▸ fun _ _ => rfl) rfl source, (selected_instance selected).1]
  have erased := runFor_ran
  revert erased
  cases Driver.runFor decliningInstance lcbProfile source with
  | error _ => intro h; cases h
  | ok _ => intro h; cases h; rfl

/-- **Replay**: at the same selection, the replay's run binding holds for the built run: every
input whose Slice 0 stage source is the fixture's has the selected instance's carriers, at the
selection's profile, ending in the built output. -/
theorem replay_binds {sel : Certificate.ClaimSelection lcbKey lcbProfile} (selected : Selected sel)
    (input : Stages.Input) (same : input.stageSourceFor slice0 = source) :
    ∃ c : Driver.Carriers slice0 lcbProfile.val,
      Certificate.InstanceRunAt sel.inst sel.profile input c.bir output := by
  rw [(selected_instance selected).1]
  have run : Driver.runFor decliningInstance lcbProfile source = .ok output := by
    have erased := runFor_ran
    revert erased
    cases Driver.runFor decliningInstance lcbProfile source with
    | error _ => intro h; cases h
    | ok _ => intro h; cases h; rfl
  have carried := Driver.carriersFor_output decliningInstance lcbProfile source
  rw [run] at carried
  cases c : Driver.carriersFor decliningInstance lcbProfile source with
  | error _ => rw [c] at carried; cases carried
  | ok carriers =>
    rw [c] at carried
    have ended : carriers.output = output := Except.ok.inj carried
    exact ⟨carriers, carriers, same ▸ c, rfl, ended⟩

/-- **Build and replay through one selection**: the shared selection succeeds, and at the value it
returns the build produces the exact output and the replay's run binding holds for it. -/
theorem build_and_replay :
    ∃ sel, Selected sel ∧ (sel.sourcePhase source).bind sel.finish = .ok output ∧
      ∀ input : Stages.Input, input.stageSourceFor slice0 = source →
        ∃ c : Driver.Carriers slice0 lcbProfile.val,
          Certificate.InstanceRunAt sel.inst sel.profile input c.bir output :=
  let ⟨sel, selected⟩ := selects
  ⟨sel, selected, built selected, replay_binds selected⟩

/-- The production claim of the key is refused by the second registration, and the second
registration's claim by the production one, both by the claim check (each registration selects
its own claim at the same key and profile: `selects`, `llvm_selected`'s Slice 0 registration). -/
example :
    Driver.selectClaim (decliningRegistration codec) lcbKey lcbProfile
      (Driver.slice0Claim codec.format lcbKey) =
      .error (.internal "the claim, format or evidence version is not the key's registered claim") ∧
    Driver.selectClaim (Certificate.slice0Claims codec) lcbKey lcbProfile
      (decliningClaim codec.format) =
      .error (.internal "the claim, format or evidence version is not the key's registered claim") :=
  ⟨rfl, rfl⟩

-- Baseline of the swap: the Slice 0 registration selects its own claim at the same key and profile.
example :
    Driver.selectClaim (Certificate.slice0Claims codec) lcbKey lcbProfile
      (Driver.slice0Claim codec.format lcbKey) =
      .ok ⟨Driver.slice0Instance .lcb .checked, Driver.slice0Claim codec.format lcbKey, codec⟩ := rfl

/-! ## The registered LLVM instance through the same selection and run binding -/

abbrev llvmKey : Driver.InstanceKey := ⟨slice0, .llvm, .checked⟩

/-- The registered LLVM instance is selected by its key through the shared selection, with the
key's Slice 0 claim, at every full LLVM profile. -/
theorem llvm_selected (p : Driver.ProfileFor .llvm) :
    Driver.selectClaim (Certificate.slice0Claims codec) llvmKey p (Driver.slice0Claim codec.format llvmKey) =
      .ok ⟨Driver.slice0Instance .llvm .checked, Driver.slice0Claim codec.format llvmKey, codec⟩ := rfl

-- A profile of the other backend is rejected at selection.
example : Driver.ProfileFor.select? llvmKey.backend lcbProfile.val = none := rfl

/-- One instance run binds one carrier and one output: a recorded output that differs from the
run's is rejected. -/
theorem llvm_rejects_mismatch (input : Stages.Input) (p : Driver.ProfileFor .llvm)
    {bir bir'} {output output' : BackendOutput p.val} (differs : output ≠ output')
    (run : Certificate.InstanceRunAt (Driver.slice0Instance .llvm .checked) p input bir output) :
    ¬ Certificate.InstanceRunAt (Driver.slice0Instance .llvm .checked) p input bir' output' :=
  fun run' => differs (run.unique run').2

/-- Under the printer premise, every successful run of the selected LLVM instance on either
route is realized by that route's LLVM witness. -/
theorem llvm_realized {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (route : Route) {input : Source}
    {output : LLVMInput (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)}
    (print : Premises.P_registered_print
      (Concrete.Slice0EndToEnd.passes (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)))
    (ran : (Driver.runFor (Driver.slice0Instance .llvm route)
      ⟨Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork, rfl⟩ input).mapError
      Driver.Failure.erase = .ok output) :
    (routeSlots route).Realizes
      (registry (Concrete.Slice0EndToEnd.passes (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)))
      input output :=
  Concrete.Slice0EndToEnd.registered_realizes_llvm route print ((Driver.run_erase _ _ _).symm.trans ran)

/-! ## A distinct slice -/

-- Selection refuses a slice without a registered instance.
example : (Driver.select ⟨slice1, .lcb, .checked⟩).toBool = false := by decide

/-- The claim codec of the distinct slice: its BIR encoder reads that slice's BIR carrier. -/
def slice1Codec : Certificate.ClaimCodec slice1 :=
  ⟨codec.codec, fun b => ⟨#[b.functions.length.toUInt8]⟩⟩

/-- A registration with the CLI's instance selection and a claim for the distinct slice. -/
def slice1Registration : Certificate.ClaimRegistry where
  select := Driver.select
  claims key :=
    if h : key.slice = slice1 then
      some ⟨⟨key, ``Slice1Refused, slice1Codec.codec.version, 1⟩,
        cast (congrArg Certificate.ClaimCodec h.symm) slice1Codec⟩
    else none
  format := Certificate.ClaimCodec.format

/-- The distinct slice's claim is registered, and selection refuses it by the real
unsupported-slice refusal. -/
theorem slice1_claim_refused :
    (slice1Registration.claims ⟨slice1, .lcb, .checked⟩).isSome = true ∧
    Driver.selectClaim slice1Registration ⟨slice1, .lcb, .checked⟩ lcbProfile
      ⟨⟨slice1, .lcb, .checked⟩, ``Slice1Refused, 1, 1⟩ =
      .error (.internal s!"no registered instance for slice {slice1.val}") :=
  ⟨rfl, rfl⟩

/-- The registered pipeline refuses every source tagged with another slice, on both routes:
a successful run establishes the entry invariant, whose slice is the registered one. -/
theorem distinct_slice_refused (route : Route) {input : Source} (tagged : input.slice = slice1)
    (output : LCBInput lcbProfile.val) :
    (Registry.pipeline (Concrete.Slice0EndToEnd.passes lcbProfile.val) route).run input ≠
      .ok output := fun ran => by
  have entry := Concrete.Slice0EndToEnd.ready ran
  have sliced : input.slice = slice0 := by cases route <;> exact entry.2
  rw [tagged] at sliced
  exact absurd sliced (by decide)

end ConcreteChecks.StageInterfaces.SecondInstanceControl
