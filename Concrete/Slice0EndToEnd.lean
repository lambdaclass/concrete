import Concrete.Chain.Composer
import Concrete.Premises.Print
import Concrete.Driver.Registry

/-!
# Slice 0 source-to-target composition, derived from the chain witness

`passes` is the production bundle `concrete build` runs (`Driver.production`). Each route of
each backend has a named chain witness (a spine): one canonical stage theorem per registry slot
of the descriptor's route sequence (`Chain.routeSlots`), in pipeline order. The LCB spines are
unconditional. The LLVM spines are conditional on the exact printer premise
`Premises.P_registered_print`.

`registered_refines` (LCB) and `registered_refines_llvm` (LLVM) are derived from the spine of their
route alone: each route's arm is the chain composer (`Chain.compose`) applied to that spine, the
run and its entry invariant, projected to the run conclusion. The composer realizes the run slot
by slot (`SlotChainProof.realize`) and composes the realized handoffs into source safety and
refinement by the emitted output: the LCB output in its own semantics, or the exact bytes of the
LLVM module pair under the trusted interpretation `llvmBehaviors`. No other stage evidence enters
the derivation.

`registered_refines_bir` is the part of both compositions that no premise enters: on either route
and at every profile, source safety and refinement by the BIR the emitter ran on. On LLVM profiles
the printer premise is owed only at that BIR and output.

A BIR the backend's feature scan accepts never ends in `.resourceExhausted`
(`Backend.NoExhaustion.result_ne_resourceExhausted`), so the theorems exclude Memory exhaustion in
the execution matched to a terminating BIR execution (`LowersMemory.refines_through`), not for the
intermediate Memory program.

Scope: `concrete build` runs the checked route of `passes` (`Driver.production_eq`,
`Driver.run_refines`, `Driver.run_refines_llvm`).
-/

namespace Concrete.Slice0EndToEnd

open Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces Concrete.Chain
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar

/-- The Slice 0 bundle of the theorem: the production bundle `concrete build` runs. -/
def passes (profile : Profile) : Passes slice0 profile := Driver.production profile

-- Realize the equation lemma here, its owner (second-instance controls unfold `passes`).
#guard_msgs (drop info) in #print axioms passes.eq_1

/-- The production bundle registers no intra-IR passes, so every pass block is certified. -/
theorem passes_certified (profile : Profile) (k : IRPoint) : PassesCertified (passes profile) k :=
  (passesCertified_iff_mem _ _).mpr fun _ member => nomatch member

/-- The shared lowering of every Slice 0 spine, given the witness of the slots after the BIR. -/
theorem loweringSpine {profile : Profile} {b : Point} {rest : SlotSeq .bir b}
    (tail : SlotChainProof (passes profile) rest) :
    SlotChainProof (passes profile) (loweringTo rest) :=
  .cons (slot := .mirPasses) (passes_certified profile .mir) <|
  .cons (slot := .lowerMemory) (Memory.Validate.lowerMemory_sound _ rfl) <|
  .cons (slot := .memoryPasses) (passes_certified profile .memory) <|
  .cons (slot := .buildSSA) (Memory.ReferenceSSA.buildSSA_sound _ rfl) <|
  .cons (slot := .ssaPasses) (passes_certified profile .ssa) <|
  .cons (slot := .buildBIR) (BIR.Build.build_registered_sound _ rfl) <|
  .cons (slot := .birPasses) (passes_certified profile .bir) tail

/-- The checked route's spine, given the witness of the slots after the BIR. -/
theorem checkedSpine {profile : Profile} {b : Point} {rest : SlotSeq .bir b}
    (tail : SlotChainProof (passes profile) rest) :
    SlotChainProof (passes profile) (routeTo .checked rest) :=
  .cons (slot := .lexer) (Frontend.Validate.lexer_sound _ rfl) <|
  .cons (slot := .parser) (Frontend.Validate.parser_sound _) <|
  .cons (slot := .elaborator) (Frontend.Validate.elaborator_sound _ rfl) <|
  .cons (slot := .admission) (IntegratedCore.admission_sound _ rfl) <|
  .cons (slot := .lowerCore) (Core.LowerMIR.lowerCore_sound _ rfl) <|
  loweringSpine tail

/-- The unchecked route's spine, given the witness of the slots after the BIR. -/
theorem uncheckedSpine {profile : Profile} {b : Point} {rest : SlotSeq .bir b}
    (tail : SlotChainProof (passes profile) rest) :
    SlotChainProof (passes profile) (routeTo .unchecked rest) :=
  .cons (slot := .lexer) (Frontend.Validate.lexer_sound _ rfl) <|
  .cons (slot := .parser) (Frontend.Validate.parser_sound _) <|
  .cons (slot := .elaborator) (Frontend.Validate.elaborator_sound _ rfl) <|
  .cons (slot := .eligibility) (Chain.eligibility_sound _) <|
  .cons (slot := .typing) (Chain.typing_sound _) <|
  .cons (slot := .lowerUnchecked) (Core.LowerMIR.lowerUnchecked_sound _ rfl) <|
  loweringSpine tail

/-- The LCB emitter's contract on every LCB profile. -/
theorem lcbEmit {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    Stage.Sound (passes (LCBProfile target maxSlots maxStack maxWork)) .emit :=
  Backend.ValidateEmit.emit_sound_lcb _ rfl rfl

/-- The spine of either route's slots before the emitter, at every profile. -/
theorem birSpine {profile : Profile} : (route : Route) → SlotChainProof (passes profile) (birSlots route)
  | .checked => checkedSpine .nil
  | .unchecked => uncheckedSpine .nil

/-- The checked LCB spine. -/
theorem checkedLCBSpine {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    SlotChainProof (passes (LCBProfile target maxSlots maxStack maxWork)) (routeSlots .checked) :=
  checkedSpine (.cons (slot := .emit) lcbEmit .nil)

/-- The unchecked LCB spine. -/
theorem uncheckedLCBSpine {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    SlotChainProof (passes (LCBProfile target maxSlots maxStack maxWork)) (routeSlots .unchecked) :=
  uncheckedSpine (.cons (slot := .emit) lcbEmit .nil)

/-- The LLVM emitter's contract under the exact printer premise. -/
theorem llvmEmit {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (print : Premises.P_registered_print (passes (LLVMProfile target maxSlots maxStack maxWork))) :
    Stage.Sound (passes (LLVMProfile target maxSlots maxStack maxWork)) .emit :=
  Premises.emit_sound_of_registered_print _ rfl print

/-- The checked LLVM spine, conditional on `P_registered_print`. -/
theorem checkedLLVMSpine {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (print : Premises.P_registered_print (passes (LLVMProfile target maxSlots maxStack maxWork))) :
    SlotChainProof (passes (LLVMProfile target maxSlots maxStack maxWork)) (routeSlots .checked) :=
  checkedSpine (.cons (slot := .emit) (llvmEmit print) .nil)

/-- The unchecked LLVM spine, conditional on `P_registered_print`. -/
theorem uncheckedLLVMSpine {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (print : Premises.P_registered_print (passes (LLVMProfile target maxSlots maxStack maxWork))) :
    SlotChainProof (passes (LLVMProfile target maxSlots maxStack maxWork)) (routeSlots .unchecked) :=
  uncheckedSpine (.cons (slot := .emit) (llvmEmit print) .nil)

private theorem run_next_ok {A R B C : Type} {stage : Stage A R B} {rest : Pipeline B C}
    {input : A} {output : C} (ran : (Pipeline.next stage rest).run input = .ok output) :
    ∃ middle, stage.run input = .ok middle ∧ rest.run middle = .ok output := by
  unfold Pipeline.run at ran
  cases h : stage.run input with
  | error failure => rw [h] at ran; cases ran
  | ok middle => rw [h] at ran; exact ⟨middle, rfl, ran⟩

/-- A successful run of a Slice 0 bundle wired to the registered lexer and elaborator lexes an
existing entry file and elaborates a tree for the selected slice, so the input satisfies the
registered pipeline's entry invariant. -/
theorem readyOf {profile : Profile} {passes : Passes slice0 profile}
    (lex : passes.lex = Concrete.Lex.lexStream)
    (elaborate : passes.elaborate = Concrete.IntegratedCore.elaborate slice0)
    {route : Route} {input : Source} {output : BackendOutput profile}
    (ran : (Registry.pipeline passes route).run input = .ok output) :
    (Registry.pipeline passes route).Ready input := by
  change (Pipeline.next (registry passes).lexer
    (.next (registry passes).parser
      (.next (registry passes).elaborator _))).run input = _ at ran
  obtain ⟨stream, lexed, ran⟩ := run_next_ok ran
  obtain ⟨ast, parsed, ran⟩ := run_next_ok ran
  obtain ⟨_, elaborated, _⟩ := run_next_ok ran
  change passes.lex input = .ok stream at lexed
  rw [lex] at lexed
  have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
  have entry : Source.WF input := by
    unfold Concrete.Lex.lexStream at lexed
    unfold Source.WF
    cases file : input.project.fileAt input.entryFile with
    | none => rw [file] at lexed; cases lexed
    | some _ => rfl
  have parses := (sliceParser_ok_iff slice0 stream.parserView ast).mp
    ((parserEntry_run_eq_ok_iff _ (sliceParser_nonExhausted slice0) stream ast).mp parsed)
  change passes.elaborate ast = _ at elaborated
  rw [elaborate] at elaborated
  unfold Concrete.IntegratedCore.elaborate at elaborated
  refine ⟨entry, ?_⟩
  by_cases sliced : ast.source.slice = slice0
  · have astSource : ast.source = input := parses.1.trans lexes.1
    exact astSource ▸ sliced
  · rw [ite_eq_right sliced] at elaborated
    cases elaborated

/-- A successful run of the production bundle satisfies the entry invariant. -/
theorem ready {profile : Profile} {route : Route} {input : Source} {output : BackendOutput profile}
    (ran : (Registry.pipeline (passes profile) route).run input = .ok output) :
    (Registry.pipeline (passes profile) route).Ready input :=
  readyOf rfl rfl ran

/-- The native image profile a root instantiates the chain composer at: the run's interface
profile, with no tool invocation. The run conclusion does not read the build's invocations; they
enter only the native continuation, which a root does not use. -/
abbrev runProfile (target : Backend.LCB.Target) (maxSlots maxStack maxWork : Nat) :
    ImageTheorem.Profile :=
  ⟨target, maxSlots, maxStack, maxWork, []⟩

/-- **Slice 0 source-to-LCB theorem.** A successful run of either Slice 0 route of the
production bundle `passes` on an LCB profile lexes and parses its input into a surface
program. The exact lexer and parser runs are stated together with their registered lexical
and grammar judgments. That source program is safe, and the emitted LCB output behaviorally
refines it: every terminating LCB execution has a source execution with the same observation
and trace, every divergent LCB execution has a divergent source execution with the same
visible trace, and the LCB output is safe. Observations use the LCB runtime convention in the
input's project, which has no resource-exhaustion observation.

The proof is the chain composer applied to the route's LCB spine and the run.
`Driver.run_refines` instantiates the theorem at the run whose output `concrete build`
writes. -/
theorem registered_refines {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (route : Route) {input : Source}
    {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (ran : (Registry.pipeline (passes (LCBProfile target maxSlots maxStack maxWork)) route).run
      input = .ok output) :
    ∃ stream ast tree program,
      (registry (passes (LCBProfile target maxSlots maxStack maxWork))).lexer.run input = .ok stream ∧
      Lexes input stream ∧
      (registry (passes (LCBProfile target maxSlots maxStack maxWork))).parser.run stream = .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      SourceLCBRefines input.project program output := by
  cases route with
  | checked =>
    exact And.left (Chain.compose (backend := .lcb) (bundle := passes)
      (profile := runProfile target maxSlots maxStack maxWork) checkedLCBSpine
      ⟨input, output, ran⟩ (ready ran))
  | unchecked =>
    exact And.left (Chain.compose (backend := .lcb) (bundle := passes)
      (profile := runProfile target maxSlots maxStack maxWork) uncheckedLCBSpine
      ⟨input, output, ran⟩ (ready ran))

/-! ## Returned words (obligation O-IW at the LCB level)

The runtime's `main` renders the word the body returns: a word below 256 is the exit status, a
word `256 + i` the diagnostic line `i` of the table linked into the image, and any other word
reaches `invalidLine` and `abort`. `registered_returnWords` shows the registered LCB output never
returns another word: at every reachable return of its body the word is a success word or indexes
the diagnostic table its runtime renders, a table with one line per trap-table entry
(`registered_runtimeMatches`, derived from the run, and `RuntimeMatches.length`). It comes from the
target safety of `registered_refines`: a state at which the body returns does not step, so it is
safe only if the runtime convention projects its word. `Arm64Claim.returnWords_of_simulation`
carries it to the native image's `w0` at every return from the image's `concrete_body` into `main`
(`Arm64Claim.ImageReturnWords`, for an image under the registered aarch64-linux policy), given that
the rendered table is the one the image's return handler dispatches (`Arm64Claim.TableLinked`) and
the body simulation relating the image's `concrete_body` to the LCB body
(`Arm64Claim.BodySimulation`), both owed by milestone 3. -/

open LeanCompilerBackend.Verified in
/-- A safe LCB execution returns, at every reachable return of its body, a word below 256 or one
indexing its trap table. -/
theorem returnWord_of_safe {profile : Profile} {E : Type} {project : Project}
    {output : LCBInput profile} (safe : ProgramSafe (LCBInput.Execution E project) output)
    {s : Source.State} (reached : (LCBInput.Execution E project).finite output (some s))
    {value : Source.Value} (returns : Source.step output.body s = .ok (.returned value)) :
    ∃ word, value = .word word ∧ (word.toNat < 256 ∨ word.toNat - 256 < output.sites.size) := by
  have observed : ∃ o, (LCBInput.Execution E project).result output (some s) o := by
    apply Classical.byContradiction
    intro none
    refine safe (some s) ⟨reached, ?_, fun o r => none ⟨o, r⟩⟩
    rintro _ ⟨s', t, same, -, tick⟩
    cases same
    unfold Source.Step at tick
    rw [returns] at tick
    cases tick
  obtain ⟨o, result⟩ := observed
  change Backend.lcbTerminalFor LCBInput.body _ output (some s) = some o at result
  unfold Backend.lcbTerminalFor at result
  dsimp only [Bind.bind, Option.bind] at result
  rw [returns] at result
  dsimp only at result
  cases value with
  | long bits => cases result
  | word bits =>
    refine ⟨bits, rfl, ?_⟩
    change (if bits.toNat < 256 then
        some (ConcreteSpec.Transition.Observation.returned (UInt8.ofNat bits.toNat) ByteArray.empty)
      else
        (output.sites[bits.toNat - 256]?).bind fun entry =>
          (runtimeSite project entry.origin).bind fun site =>
            some (ConcreteSpec.Transition.Observation.trapped 134 entry.kind site
              (ConcreteSpec.Transition.renderTrapLine entry.kind site).toUTF8)) = some o at result
    split at result
    · exact .inl ‹_›
    · right
      cases h : output.sites[bits.toNat - 256]? with
      | none => rw [h] at result; cases result
      | some _ => exact (Array.getElem?_eq_some_iff.mp h).1

/-- **The registered runtime renders the output's trap table in the input's project**
(`LCBInput.RuntimeMatches`), on either route: the realized chain's emit handoff links it
(`Chain.route_runtimeMatches`). -/
theorem registered_runtimeMatches {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (route : Route) {input : Source}
    {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (ran : (Registry.pipeline (passes (LCBProfile target maxSlots maxStack maxWork)) route).run
      input = .ok output) :
    output.RuntimeMatches input.project := by
  cases route with
  | checked => exact Chain.route_runtimeMatches (checkedLCBSpine.realize (ready ran) ran)
  | unchecked => exact Chain.route_runtimeMatches (uncheckedLCBSpine.realize (ready ran) ran)

private theorem mapM_length {α β : Type} {f : α → Option β} :
    ∀ {l : List α} {r : List β}, l.mapM f = some r → r.length = l.length
  | [], r, h => by simp at h; subst h; rfl
  | a :: l, r, h => by
    simp only [List.mapM_cons, bind, Option.bind] at h
    cases fa : f a with
    | none => simp [fa] at h
    | some b =>
      cases fl : l.mapM f with
      | none => simp [fa, fl] at h
      | some rest =>
        simp [fa, fl] at h
        subst h
        simp [mapM_length fl]

/-- The diagnostic table the runtime input renders has one line per trap-table entry, so a word
whose offset from 256 indexes the trap table selects a rendered line. -/
theorem RuntimeMatches.length {profile : Profile} {output : LCBInput profile} {project : Project}
    (h : output.RuntimeMatches project) :
    ∃ diagnostics, output.runtimeInput = (Backend.Runtime.qbeDiagnostics diagnostics).toUTF8 ∧
      diagnostics.length = output.sites.size :=
  have ⟨diagnostics, lines, rendered⟩ := h
  ⟨diagnostics, rendered, (mapM_length lines).trans (Array.length_toList)⟩

open LeanCompilerBackend.Verified in
/-- **O-IW at the LCB level.** For every successful run of the production bundle on an LCB
profile, the output's runtime input renders a diagnostic table in the input's project
(`registered_runtimeMatches`), and at every reachable return of the output's body the returned
value is a word below 256 or one whose offset from 256 indexes that table (`returnWord_of_safe`,
`RuntimeMatches.length`). -/
theorem registered_returnWords {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (route : Route) {input : Source}
    {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (ran : (Registry.pipeline (passes (LCBProfile target maxSlots maxStack maxWork)) route).run
      input = .ok output) :
    ∃ diagnostics, output.runtimeInput = (Backend.Runtime.qbeDiagnostics diagnostics).toUTF8 ∧
      ∀ {s : Source.State},
        (LCBInput.Execution (sliceLanguage slice0).operands.Event input.project).finite
          output (some s) →
        ∀ {value : Source.Value}, Source.step output.body s = .ok (.returned value) →
          ∃ word, value = .word word ∧ (word.toNat < 256 ∨ word.toNat - 256 < diagnostics.length) :=
  have ⟨_, _, _, _, _, _, _, _, _, _, refines⟩ := registered_refines route ran
  have ⟨diagnostics, rendered, length⟩ := RuntimeMatches.length (registered_runtimeMatches route ran)
  ⟨diagnostics, rendered, fun reached _ returns => by
    obtain ⟨word, hv, bound⟩ := returnWord_of_safe (refines.2 refines.1).2.2 reached returns
    exact ⟨word, hv, length ▸ bound⟩⟩

/-- **Registered LCB output to image.** On every route and native profile, every build whose
pinned handoff consumes the exact output of a successful run of the production bundle
(`Premises.RegistryLCBHandoffs`) and satisfies the named LCB-path premises at it
(`Premises.RegistryLCBPremises`) yields an image that refines the output's LCB semantics:
`Chain.lcb_outputImage` at the run. The premise catalog records it as the step after
`registered_refines`. -/
theorem registered_lcb_image (route : Route) (profile : ImageTheorem.Profile)
    (run : Premises.NativeRun .lcb passes route profile) :
    Premises.LCBOutputImage passes route profile run :=
  Chain.lcb_outputImage run

/-- **Slice 0 source-to-BIR theorem.** A successful run of either Slice 0 route of the production
bundle `passes`, at any profile of either backend, ran its emitter on a well-formed BIR of the
input's project, and the source program the run lexes and parses is safe and behaviorally refined
by that BIR. No premise enters, so on an LLVM profile what `registered_refines_llvm` still owes
its printer premise is one instance of the printer contract, at this BIR and the run's output
(`SourceBIRRefines.llvm`). -/
theorem registered_refines_bir {profile : Profile} (route : Route) {input : Source}
    {output : BackendOutput profile}
    (ran : (Registry.pipeline (passes profile) route).run input = .ok output) :
    ∃ bir, (registry (passes profile)).emit.run bir = .ok output ∧
      bir.WF (language := sliceLanguage slice0) ∧ bir.project = input.project ∧
      SourceToBIR (passes profile) input bir := by
  obtain ⟨bir, realized, emitted⟩ := (birSpine route).realize_bir (ready ran) ran
  obtain ⟨project, wf, refines⟩ := route_refines_bir realized
  refine ⟨bir, emitted, wf, project, refines ?_⟩
  have success := ((Backend.ValidateEmit.emit_validated (passes profile) rfl).1 bir output
    (((passes profile).emitEntry_inputInvariant bir).mpr wf) emitted).2
  obtain ⟨backend, _, _, _, _⟩ := profile
  cases backend <;> exact success.1

/-- The registered printer contract at the trusted interpretation is the catalog's printer
premise. -/
theorem registeredPrintsUnder_llvmBehaviors {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (bundle : Passes slice0 (LLVMProfile target maxSlots maxStack maxWork)) :
    RegisteredPrintsUnder llvmBehaviors bundle = Premises.P_registered_print bundle :=
  propext <| forall_congr' fun bir => forall_congr' fun output => forall_congr' fun _ =>
    forall_congr' fun _ => printsUnder_llvmBehaviors bir output

/-- **Slice 0 source-to-LLVM theorem, for every interpretation of the emitted bytes.** At any
interpretation for which the production bundle's printer contract holds at every well-formed BIR it
emits, the source program of a successful run is safe and refined by the exact module pair. It is
`Chain.route_refines_llvm`, from which the composer takes `registered_refines_llvm`, on the
production bundle; at `llvmBehaviors` its hypothesis is `Premises.P_registered_print`
(`registeredPrintsUnder_llvmBehaviors`). -/
theorem registered_refines_llvm_under {interpreted : LLVMInterpretation} {target : Backend.LCB.Target}
    {maxSlots maxStack maxWork : Nat} (route : Route) {input : Source}
    {output : LLVMInput (LLVMProfile target maxSlots maxStack maxWork)}
    (print : RegisteredPrintsUnder interpreted (passes (LLVMProfile target maxSlots maxStack maxWork)))
    (ran : (Registry.pipeline (passes (LLVMProfile target maxSlots maxStack maxWork)) route).run
      input = .ok output) :
    SourceToLLVMUnder interpreted (passes (LLVMProfile target maxSlots maxStack maxWork)) input output :=
  Chain.route_refines_llvm (birSpine route) (Backend.ValidateEmit.emit_validated _ rfl) print (ready ran) ran

/-- **Slice 0 source-to-LLVM theorem, the module endpoint.** Under the exact printer premise of
the production bundle, a successful run of either Slice 0 route of `passes` on an LLVM profile
lexes and parses its input into a surface program, with the exact lexer and parser runs and their
registered judgments. That source program is safe, and the emitted module pair refines it: every
behavior the trusted interpretation `llvmBehaviors` gives the exact component and launcher bytes
`concrete build` writes (`LLVMInput.packageBytes`, the two `LLVMInput.bytesAt` arrays) is a source
behavior, a termination with the same observation and trace or a divergence with the same visible
trace, and none goes wrong (`SourceLLVMRefines`).

The proof is the chain composer applied to the route's LLVM spine and the run; the composer's LLVM
step is `Chain.route_refines_llvm` at `llvmBehaviors`.
`Driver.run_refines_llvm` instantiates the theorem at the run whose modules `concrete build`
writes. The step from the module pair to a native image is `registered_llvm_image`. -/
theorem registered_refines_llvm {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (route : Route) {input : Source}
    {output : LLVMInput (LLVMProfile target maxSlots maxStack maxWork)}
    (print : Premises.P_registered_print (passes (LLVMProfile target maxSlots maxStack maxWork)))
    (ran : (Registry.pipeline (passes (LLVMProfile target maxSlots maxStack maxWork)) route).run
      input = .ok output) :
    ∃ stream ast tree program,
      (registry (passes (LLVMProfile target maxSlots maxStack maxWork))).lexer.run input = .ok stream ∧
      Lexes input stream ∧
      (registry (passes (LLVMProfile target maxSlots maxStack maxWork))).parser.run stream = .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      SourceLLVMRefines input.project program output := by
  cases route with
  | checked =>
    exact And.left (Chain.compose (backend := .llvm) (bundle := passes)
      (profile := runProfile target maxSlots maxStack maxWork) (checkedLLVMSpine print)
      ⟨input, output, ran⟩ (ready ran))
  | unchecked =>
    exact And.left (Chain.compose (backend := .llvm) (bundle := passes)
      (profile := runProfile target maxSlots maxStack maxWork) (uncheckedLLVMSpine print)
      ⟨input, output, ran⟩ (ready ran))

/-- **Registered LLVM source to image, the native endpoint.** Under the exact printer premise, on
every route and native profile, every build whose pinned handoff consumes the exact module pair of
a successful run of the production bundle (`Premises.RegistryLLVMHandoffs`) and satisfies the named
LLVM-path premises at it (`Premises.RegistryLLVMPremises`: the modules' well-formedness and
semantics, the object compilation, the link inputs and the image premises) yields an image the
source program corresponds with (`Chain.SourceImage`): the chain composer's image conclusion. The
claim is conditional on those named premises: slice 0 does not independently check the LLVM image a
build produces (docs/decisions.md, 2026-12-16). -/
theorem registered_llvm_image (route : Route) (profile : ImageTheorem.Profile)
    (run : Premises.NativeRun .llvm passes route profile)
    (print : Premises.P_registered_print (passes (Premises.nativeProfile .llvm profile)))
    {Env : Type} {platform : ImageTheorem.TargetReference Env profile.target}
    (n : ImageTheorem.NativeModels Env profile platform) (tools : ImageTheorem.NativeTools)
    (resolve : ImageTheorem.ToolResolver) (build : Premises.RegistryLLVMBuild)
    (handoff : Premises.RegistryLLVMHandoffs profile tools resolve run.llvm build)
    (premises : Premises.RegistryLLVMPremises n run.llvm build) :
    SourceImage n (passes (Premises.nativeProfile .llvm profile)) run.input build.image := by
  cases route with
  | checked =>
    exact (Chain.compose (checkedLLVMSpine print) run (ready run.ran)).2 trivial n tools resolve build
      handoff premises
  | unchecked =>
    exact (Chain.compose (uncheckedLLVMSpine print) run (ready run.ran)).2 trivial n tools resolve build
      handoff premises

end Concrete.Slice0EndToEnd
