import Concrete.SealedEquations.Interfaces.Contracts
import Concrete.Validation.RegisterFormation
import Concrete.BIR.Build
import ConcreteChecks.StageInterfaces.Backends
import ConcreteChecks.StageInterfaces.LiteralPipeline
import Concrete.Interfaces.Contracts
import Concrete.Interfaces.Formation

open Concrete
open Concrete.Interfaces
open ConcreteSpec Core Core.SourcePathSpan StageInterface StageGrammar

namespace StageInterfaceControls

private def invalidTrapBlock : Block (Sigma (SSAValue Unit)) (SSAOp testLowering)
    (BIRTerm (Sigma (SSARead Unit testLowering.literal)) (SSARead Unit testLowering.literal ())) :=
  ⟨⟨0⟩, [], [], .trap ⟨0⟩, []⟩

private def invalidTrapCallee (project : Project) : BIR testLowering testProfile :=
  let entry := {birReturnBlock false with body := [.located testOrigin (.call callee none [] [])]}
  {(birReturn project false) with
    functions := [(Exec.Demo.mainF, [], ⟨⟨0⟩, #[entry]⟩), (callee, [], ⟨⟨0⟩, #[invalidTrapBlock]⟩)]
    signatures := [(callee, ⟨[], none⟩)]}

-- A call to a void helper with a valid trap slot is refused before emission.
example (m : LoweringModels testLanguage testLowering testProfile) (parser : Parser grammar)
    (hsteps : 2 ≤ parser.stepsPerToken) :
    let bir := {invalidTrapCallee tabProject with sites := #[trapEntry]}
    (r m parser [] hsteps).emit.run bir = .error .lcbLinkingUnavailable := by
  with_unfolding_all rfl

-- The same call block is accepted when disconnected and refused when its
-- predecessor jumps to it. The array order differs from traversal order.
example (parser : Parser grammar) (hsteps : 2 ≤ parser.stepsPerToken) :
    let callBlock := {birReturnBlock false with
      id := ⟨1⟩
      body := [.located testOrigin (.call callee none [] [])]}
    let entry (linked : Bool) :=
      if linked then {birReturnBlock false with ending := .jump ⟨⟨1⟩, []⟩}
      else birReturnBlock false
    let input (linked : Bool) : BIR testLowering testProfile :=
      {bundledBIR tabProject with
        functions := [(Exec.Demo.mainF, [], ⟨⟨0⟩, #[callBlock, entry linked]⟩),
          (callee, [], ⟨⟨0⟩, #[birReturnBlock true]⟩)]}
    let stages := fixtureEntries parser {testPasses (profile := testProfile) [] with emit := fun _ => .ok (bundledJobs 7)} hsteps
    stages.emit.run (input false) = .ok (bundledJobs 7) ∧
      stages.emit.run (input true) = .error .lcbLinkingUnavailable := by
  with_unfolding_all exact ⟨rfl, rfl⟩

-- The verified job edge requires no external behavior hypothesis.
example (m : LoweringModels testLanguage testLowering testProfile) (parser : Parser grammar)
    (hsteps : 2 ≤ parser.stepsPerToken) :
    (r m parser [] hsteps).emit.Trusted := fun _ _ _ _ => trivial

private theorem oversizedLCBRefused (passes : Passes slice0 testProfile)
    (bir : BIR returnLowering testProfile) (over : LCBInput.trapCapacity < bir.sites.size) :
    let edge := (registry passes).emit
    let failure := StageFailure.resource (LCBInput.trapCapacityRefusal bir.sites.size)
    edge.run bir = .error failure ∧ edge.refusal bir failure := by
  refine ⟨?_, Or.inl ⟨over, rfl⟩⟩
  change emitGuarded (language := earlyFixtureLanguage) passes.emit bir = .error _
  unfold emitGuarded
  dsimp only [testProfile]
  simp [over]

private def singletonTrapBIR (sites : TrapTable) (slot : TrapIndex) :
    BIR returnLowering testProfile :=
  ⟨tabProject, earlyEntry, [(earlyEntry, ⟨[], none⟩)],
    [(earlyEntry, [], singleBlockGraph (.trap slot) [])], [], sites, [], []⟩

private theorem singletonTrapWF (sites : TrapTable) (slot : TrapIndex)
    (resolves : ∃ entry, sites[slot.index]? = some entry)
    (locations : ∀ site ∈ sites.toList, ∃ span, site.origin.lexical.Binds tabProject span) :
    BIR.WF (language := earlyFixtureLanguage) (singletonTrapBIR sites slot) := by
  obtain ⟨entry, found⟩ := resolves
  have hlt : slot.index < sites.size := by
    cases Nat.lt_or_ge slot.index sites.size with
    | inl h => exact h
    | inr h => rw [Array.getElem?_eq_none h] at found; cases found
  have hmem : entry ∈ sites.toList := by
    rw [Array.getElem?_eq_some_iff] at found
    obtain ⟨hlt', rfl⟩ := found
    exact Array.getElem_mem_toList hlt'
  have hreg : (singletonTrapBIR sites slot).RegisterFormation (language := earlyFixtureLanguage) := by
    have hnorm : (RegisterIR.bir (singletonTrapBIR sites slot)).normalize =
        { entry := earlyEntry
          signatures := [(earlyEntry, ⟨[], none⟩)]
          functions := [(earlyEntry, [], ⟨⟨0⟩, [⟨⟨0⟩, [], [], .trapOk, []⟩]⟩)]
          layouts := []
          mutableLocals := []
          declarations := [] } := by
      simp [RegisterIR.normalize, singletonTrapBIR, singleBlockGraph, RegTerminator.ofBIR, hlt]
    exact (BIR.checkRegisterFormation_eq_true_iff (language := earlyFixtureLanguage) _).mp (by
      unfold BIR.checkRegisterFormation checkRegisterFormation
      rw [hnorm]
      decide)
  have horig : ∀ origin ∈ (singletonTrapBIR sites slot).origins,
      ∃ span, origin.lexical.Binds tabProject span := by
    intro origin ho
    have origins : (singletonTrapBIR sites slot).origins = [entry.origin] := by
      unfold BIR.origins singletonTrapBIR singleBlockGraph CFG.registerOrigins
      simp [found]
    rw [origins] at ho
    cases List.mem_singleton.mp ho
    exact locations entry hmem
  have hmemOrig : ∀ origin ∈ (((singletonTrapBIR sites slot).regView (language := earlyFixtureLanguage)).metaView).origins,
      ∃ span, origin.lexical.Binds tabProject span := by
    intro origin ho
    have hblocks : (((singletonTrapBIR sites slot).regView (language := earlyFixtureLanguage)).metaView).functions =
        [(earlyEntry, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [],
          match sites[slot.index]? with
          | some site => (Terminator.trap site.kind site.origin : MemoryTerm returnLowering)
          | none => .invalid, []⟩]⟩)] := by
      with_unfolding_all rfl
    simp only [Memory.origins, hblocks, CFG.origins, found, Terminator.origins,
      List.flatMap_cons, List.flatMap_nil, List.map_nil, List.nil_append, List.append_nil,
      List.mem_singleton] at ho
    subst ho
    exact locations entry hmem
  refine ⟨hreg, ?_, Nat.zero_le _, horig, locations,
    ⟨⟨?_, List.mem_singleton_self _, hmemOrig, nofun,
    ⟨.nil, ⟨.nil, nofun⟩, nofun⟩, ⟨.nil, nofun⟩,
      (Concrete.Memory.checkLayoutsMatch_iff _ _).mp (by with_unfolding_all rfl), (Concrete.Memory.checkHandoffTables_iff _).mp (by with_unfolding_all rfl),
      (Concrete.Memory.checkOpSignatures_iff _).mp (by with_unfolding_all rfl)⟩, ?_, by with_unfolding_all rfl⟩⟩
  · intro fn member block inside index trapped
    cases List.mem_singleton.mp member
    cases List.mem_singleton.mp inside
    cases BIRTerm.trap.inj trapped
    exact ⟨entry, found⟩
  · with_unfolding_all
      refine ⟨.cons nofun .nil, .cons nofun .nil, .cons nofun .nil, .nil, ?_, nofun, ?_⟩
      · intro fn classes member
        cases List.mem_singleton.mp member
        exact .nil
      · intro fn locals graph member
        cases List.mem_singleton.mp member
        refine ⟨.nil, ⟨.cons nofun .nil, ⟨_, List.mem_singleton_self _, rfl⟩, ?_⟩,
          ⟨_, rfl, ⟨_, List.mem_singleton_self _, rfl, rfl⟩, ?_⟩⟩
        · intro block inside edge follows
          cases List.mem_singleton.mp inside
          change edge ∈ (match sites[slot.index]? with
            | some site => (.trap site.kind site.origin : MemoryTerm returnLowering)
            | none => .invalid).successors at follows
          rw [found] at follows
          cases follows
        · intro block inside
          let terminator : MemoryTerm returnLowering :=
            match sites[slot.index]? with
            | some site => .trap site.kind site.origin
            | none => .invalid
          let decoded : MemoryBlock returnLowering := ⟨⟨0⟩, [], [], terminator, []⟩
          have blockEq : block = decoded := List.mem_singleton.mp inside
          have endingEq : decoded.ending = .trap entry.kind entry.origin := by
            change terminator = _
            simp only [terminator, found]
          rw [blockEq]
          constructor
          · rw [endingEq]
            trivial
          · exact fun _ h => nomatch h

  · intro fn hf block hb op ho
    with_unfolding_all
      cases List.mem_singleton.mp hf
      cases List.mem_singleton.mp hb
      cases ho

-- Prove the table facts for a symbolic length so the kernel never constructs
-- the oversized array.
private def syntheticTrapSites (n : Nat) : TrapTable :=
  (Array.replicate n ⟨.divisionByZero, testOrigin⟩).push ⟨.abort, testOrigin⟩

private theorem syntheticTrapSize (n : Nat) : (syntheticTrapSites n).size = n + 1 := by
  simp [syntheticTrapSites]

private theorem syntheticTrapWF (n : Nat) :
    BIR.WF (language := earlyFixtureLanguage) (singletonTrapBIR (syntheticTrapSites n) ⟨n⟩) := by
  apply singletonTrapWF
  · change ∃ entry, (syntheticTrapSites n)[n]? = some entry
    exact ⟨⟨.abort, testOrigin⟩, by
      simp only [syntheticTrapSites, Array.getElem?_push, Array.size_replicate, ite_true]⟩
  · intro site member
    have same : site.origin = testOrigin := by
      simp only [syntheticTrapSites, Array.toList_push, Array.toList_replicate, List.mem_append,
        List.mem_singleton] at member
      rcases member with repeated | rfl
      · rw [List.eq_of_mem_replicate repeated]
      · rfl
    rw [same]
    let checkedSpan : ConcreteSpec.Core.Span :=
      ⟨⟨0⟩, 0, 1, by decide, 1, 1, by decide, by decide⟩
    exact ⟨checkedSpan, _, rfl, rfl, by decide, rfl, rfl, rfl, rfl⟩

private def OversizedTrapGate (n : Nat) : Prop :=
  let bir := singletonTrapBIR (syntheticTrapSites n) ⟨n⟩
  let passes := {literalReturnPasses with emit := fun _ => .ok (lcbReturnJob 42)}
  let edge := (registry passes).emit
  let failure := StageFailure.resource (LCBInput.trapCapacityRefusal bir.sites.size)
  bir.sites.size = LCBInput.trapCapacity + 1 ∧ edge.inputInvariant bir ∧
    edge.run bir = .error failure ∧ edge.refusal bir failure

set_option maxRecDepth 4096 in
private theorem oversizedTrapGate (n : Nat) (capacity : LCBInput.trapCapacity = n) :
    OversizedTrapGate n := by
  unfold OversizedTrapGate
  intro bir passes edge failure
  have size : bir.sites.size = LCBInput.trapCapacity + 1 := syntheticTrapSize n |>.trans
    (congrArg (· + 1) capacity.symm)
  exact ⟨size, syntheticTrapWF n, oversizedLCBRefused passes bir (size.symm ▸ Nat.lt_succ_self _)⟩

example : OversizedTrapGate LCBInput.trapCapacity := oversizedTrapGate _ rfl

-- A zero-slot self-loop remains a real graph and needs no result slot.
set_option maxRecDepth 4096 in
example :
    let ssa : SSA returnLowering testProfile :=
      ⟨tabProject, earlyEntry, [(earlyEntry, ⟨[], none⟩)],
        [(earlyEntry, [], singleBlockGraph (.jump ⟨⟨0⟩, []⟩) [])], [], [], []⟩
    let bir : BIR returnLowering testProfile :=
      ⟨tabProject, ssa.entry, ssa.signatures,
        [(earlyEntry, [], singleBlockGraph (.jump ⟨⟨0⟩, []⟩) [])], [], #[], [], []⟩
    let edge := (registry {literalReturnPasses with buildBIR := fun _ => .ok bir}).buildBIR
    ssa.frameSlots = 0 ∧ edge.inputInvariant ssa ∧ edge.outputInvariant bir ∧
      edge.run ssa = .ok bir ∧ edge.success ssa bir := by
  intro ssa bir edge
  have ssaWF : ssa.WF (language := earlyFixtureLanguage) :=
    (Concrete.SSA.checkHandoff_iff _).mp (by decide +kernel)
  have built : Concrete.BIR.Build.build ssa = .ok bir := by with_unfolding_all rfl
  obtain ⟨wf, contract, mutability⟩ := Concrete.BIR.Build.build_success ssaWF built
  exact ⟨rfl, ssaWF, wf, rfl, contract, mutability⟩

-- A signature missing from an otherwise eligible return graph is rejected
-- by the decoded Memory tables at both backend entries.
example :
    ¬ BIR.WF (language := testLanguage) (birReturn tabProject false) := by
  intro wf
  have checked := wf.2.2.2.2.2.1.1
  obtain ⟨_, _, signature⟩ := checked.2.2.2.2.2.2 _ _ _ (List.mem_singleton_self _)
  obtain ⟨_, found, _⟩ := signature
  cases found

-- Missing and duplicate entries cannot enter the backend stage.
example :
    let input := birReturn tabProject false
    (¬ BIR.WF (language := testLanguage) ({input with functions := []} : BIR testLowering testProfile)) ∧
    (¬ BIR.WF (language := testLanguage) ({input with functions := input.functions ++ input.functions} : BIR testLowering testProfile)) := by
  refine ⟨fun h => ?_, fun h => ?_⟩
  · cases h.1.2.2.2.2.2.1
  · have dup : [Exec.Demo.mainF, Exec.Demo.mainF].Nodup := h.1.1
    exact (List.nodup_cons.mp dup).1 (List.mem_cons_self ..)

example :
    let input := birReturn tabProject false
    let unbound := {testOrigin with lexical := {testOrigin.lexical with file := ⟨99⟩}}
    ¬ BIR.WF (language := testLanguage) ({input with sites := #[⟨.abort, unbound⟩]} : BIR testLowering testProfile) := by
  dsimp only
  intro invalid
  obtain ⟨_, _, found, _⟩ := invalid.2.2.2.2.1 _ (List.mem_singleton_self _)
  cases found

-- A spurious typed linking refusal cannot validate on the registered edge.
example (parser : Parser grammar) (hsteps : 2 ≤ parser.stepsPerToken) :
    let stages := fixtureEntries parser
      {testPasses (profile := testProfile) [] with emit := fun _ => .error .lcbLinkingUnavailable} hsteps
    ¬ stages.emit.Validated := by
  intro stages valid
  let input : BIR testLowering testProfile := {birReturn tabProject false with signatures := [(Exec.Demo.mainF, ⟨[], some ()⟩)]}
  have eligible : stages.emit.inputInvariant input := by
    refine ⟨(BIR.checkRegisterFormation_eq_true_iff (language := testLanguage) input).mp
        (by with_unfolding_all rfl), ?_, (by decide : 0 ≤ 3),
      by with_unfolding_all exact nofun, nofun, ?_⟩
    · intro fn member block included slot trap
      cases List.mem_singleton.mp member
      cases List.mem_singleton.mp included
      cases trap
    · refine ⟨?_, ?_, by with_unfolding_all rfl⟩
      · exact ⟨birReturnTables tabProject testProfile, List.mem_singleton_self _,
          by with_unfolding_all exact nofun, nofun,
          ⟨.nil, ⟨.nil, nofun⟩, nofun⟩, ⟨.nil, nofun⟩,
          (Concrete.Memory.checkLayoutsMatch_iff _ _).mp (by with_unfolding_all rfl),
          (Concrete.Memory.checkHandoffTables_iff _).mp (by with_unfolding_all rfl),
          (Concrete.Memory.checkOpSignatures_iff _).mp (by with_unfolding_all rfl)⟩
      · intro fn hf block hb op ho
        with_unfolding_all
          cases List.mem_singleton.mp hf
          cases List.mem_singleton.mp hb
          cases ho
  have href := valid.2 input .lcbLinkingUnavailable eligible rfl
  rcases href with ⟨_, h⟩ | ⟨_, h, _⟩ | ⟨_, _, _, _, h⟩ | ⟨_, _, _, _, _, _, _, _, h⟩
  · cases h
  · have wrong : false = true := by with_unfolding_all exact h
    cases wrong
  · cases h
  · cases h

private def atInvalidTrap (project : Project) : MemoryRegisters testLanguage testProfile :=
  {(RegView.entryState (language := testLanguage) (invalidTrapCallee project).regView) with
    frame := callee
    callers := [⟨((RegView.entryState (language := testLanguage) (invalidTrapCallee project).regView).advance).toMemoryFrame, none⟩]}

-- The void callee reaches the malformed terminator and can neither return to
-- its caller nor manufacture a terminal observation. The job edge refuses it.
set_option maxHeartbeats 1000000 in
example (project : Project) :
    birExecution.step (invalidTrapCallee project) (RegView.entryState (language := testLanguage) (invalidTrapCallee project).regView)
      (atInvalidTrap project) ∧
    (∀ q, ¬ birExecution.step (invalidTrapCallee project) (atInvalidTrap project) q) ∧
    (∀ o, ¬ birExecution.result (invalidTrapCallee project) (atInvalidTrap project) o) ∧
    ¬ EmitsLCB testLanguage (invalidTrapCallee project) (bundledJobs 42) := by
  let physical : MemoryBlock testLowering := ⟨⟨0⟩, [], [], .invalid, []⟩
  refine ⟨?_, ?_, ?_, ?_⟩
  · with_unfolding_all
      exact ⟨rfl, ⟨_, _, rfl, rfl, rfl, [], _, _, _, rfl, rfl, rfl, rfl, .nil _⟩, [], rfl⟩
  · intro q execution
    have raw := BIR.execution_step_iff.mp execution
    have noOutcome {n ex} (out : (invalidTrapCallee project).regView.StepOutcome
        (language := testLanguage) (atInvalidTrap project) n ex) : False := by
      obtain ⟨body, block, bodyFetched, fetched, tick⟩ := out
      have eq : some physical = some block := by with_unfolding_all exact fetched
      have empty : some [] = some body := by with_unfolding_all exact bodyFetched
      cases Option.some.inj eq
      cases Option.some.inj empty
      exact tick.2
    unfold RegView.Step at raw
    simp only [show (atInvalidTrap project).resourceExhausted = false from rfl,
      Bool.false_eq_true, ↓reduceIte] at raw
    split at raw
    · obtain ⟨_, _, out⟩ := raw
      exact noOutcome out
    · exact noOutcome raw
  · intro observed result
    have impossible : none = some observed := by with_unfolding_all exact result
    cases impossible
  · intro emits
    obtain ⟨entry, found⟩ := emits.2.2.2.2.2.2.2.2.2.2.2
      (callee, [], ⟨⟨0⟩, #[invalidTrapBlock]⟩)
      (List.mem_cons_of_mem _ (List.mem_singleton_self _)) invalidTrapBlock
      (List.mem_singleton_self _) ⟨0⟩ rfl
    cases found

end StageInterfaceControls

namespace StageInterfaceControls

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

theorem buildSSA_invalidInput_iff {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (memory : Memory (sliceLoweringLanguage slice) profile)
    (rule : RuleId) :
    (registry passes).buildSSA.refusal memory (.invalidInput rule) ↔
      rule = ⟨``Memory.SSAResidualChecksSupported, 1⟩ ∧ memory.SSAResidualChecksSupported = false := by
  change ((∃ b : ResourceRefusal, StageFailure.invalidInput rule = .resource b ∧
    b.rule = ⟨``Profile.maxSSAWork, 1⟩ ∧ b.limit = profile.maxSSAWork ∧ b.limit < b.measured) ∨
    (∃ rejectedRule site, StageFailure.invalidInput rule = .validationFailed rejectedRule site) ∨
    (StageFailure.invalidInput rule = .invalidInput ⟨``Memory.SSAResidualChecksSupported, 1⟩ ∧
      memory.SSAResidualChecksSupported = false)) ↔ _
  constructor
  · rintro (⟨_, impossible, _⟩ | ⟨_, _, impossible⟩ | ⟨eq, unsupported⟩)
    · cases impossible
    · cases impossible
    · exact ⟨StageFailure.invalidInput.inj eq, unsupported⟩
  · rintro ⟨rfl, unsupported⟩
    exact .inr (.inr ⟨rfl, unsupported⟩)

-- The mocked work refusal used in the lowering-chain precedence control is admitted.
theorem buildSSA_work_refusal {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (memory : Memory (sliceLoweringLanguage slice) profile) :
    let bound : ResourceRefusal :=
      ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩
    let mock := { passes with buildSSA := fun _ => .error (.resource bound) }
    (registry mock).buildSSA.refusal memory (.resource bound) := by
  intro bound mock
  change (∃ b : ResourceRefusal, StageFailure.resource bound = .resource b ∧
    b.rule = ⟨``Profile.maxSSAWork, 1⟩ ∧ b.limit = profile.maxSSAWork ∧ b.limit < b.measured) ∨
    (∃ rule site, StageFailure.resource bound = .validationFailed rule site) ∨
    (StageFailure.resource bound = .invalidInput ⟨``Memory.SSAResidualChecksSupported, 1⟩ ∧
      memory.SSAResidualChecksSupported = false)
  exact Or.inl ⟨_, rfl, rfl, rfl, Nat.lt_succ_self _⟩

end StageInterfaceControls
