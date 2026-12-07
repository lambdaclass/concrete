import Concrete.Chain.Compose
import Concrete.Premises.Print
import Concrete.Driver.Registry

/-!
# Slice 0 source-to-LCB composition, derived from the chain witness

`passes` is the production bundle `concrete build` runs (`Driver.production`). Each route of
each backend has a named chain witness (a spine): one canonical stage theorem per registry slot
of the descriptor's route sequence (`Chain.routeSlots`), in pipeline order. The LCB spines are
unconditional. The LLVM spines are conditional on the exact printer premise
`Premises.P_registered_print`.

`registered_refines` is derived from the LCB spine of its route alone: the spine realizes the
run slot by slot (`SlotChainProof.realize`), and the shared composition
(`Chain.checked_refines`, `Chain.unchecked_refines`) turns the realized handoffs into source
safety and behavioral refinement by the emitted LCB output. No other stage evidence enters the
derivation. On LLVM profiles the spines realize the run (`registered_realizes_llvm`); refinement
of the source by the LLVM modules stays pending under ISS-0156.

The LCB observation model has no exhaustion observation, so the theorem excludes Memory
exhaustion only in the execution matched to a terminating LCB execution
(`LowersMemory.refines_through`), not for the intermediate Memory program.

Scope: `concrete build` runs the checked route of `passes` (`Driver.production_eq`,
`Driver.run_refines`).
-/

namespace Concrete.Slice0EndToEnd

open Concrete.Contracts Concrete.Interfaces Concrete.Chain
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar

/-- The Slice 0 bundle of the theorem: the production bundle `concrete build` runs. -/
def passes (profile : Profile) : Passes slice0 profile := Driver.production profile

-- Realize the equation lemma here, its owner (second-instance controls unfold `passes`).
#guard_msgs (drop info) in #print axioms passes.eq_1

/-- The production bundle registers no intra-IR passes, so every pass block is certified. -/
theorem passes_certified (profile : Profile) (k : IRPoint) : PassesCertified (passes profile) k :=
  (passesCertified_iff_mem _ _).mpr fun _ member => nomatch member

/-- The shared lowering suffix of every Slice 0 spine, given the emitter's contract. -/
theorem loweringSpine {profile : Profile} (emit : Stage.Sound (passes profile) .emit) :
    SlotChainProof (passes profile) loweringSlots :=
  .cons (slot := .mirPasses) (passes_certified profile .mir) <|
  .cons (slot := .lowerMemory) (Memory.Validate.lowerMemory_sound _ rfl) <|
  .cons (slot := .memoryPasses) (passes_certified profile .memory) <|
  .cons (slot := .buildSSA) (Memory.ReferenceSSA.buildSSA_sound _ rfl) <|
  .cons (slot := .ssaPasses) (passes_certified profile .ssa) <|
  .cons (slot := .buildBIR) (BIR.Build.build_registered_sound _ rfl) <|
  .cons (slot := .birPasses) (passes_certified profile .bir) <|
  .cons (slot := .emit) emit .nil

/-- The checked route's spine, given the emitter's contract. -/
theorem checkedSpine {profile : Profile} (emit : Stage.Sound (passes profile) .emit) :
    SlotChainProof (passes profile) (routeSlots .checked) :=
  .cons (slot := .lexer) (Frontend.Validate.lexer_sound _ rfl) <|
  .cons (slot := .parser) (Frontend.Validate.parser_sound _) <|
  .cons (slot := .elaborator) (Frontend.Validate.elaborator_sound _ rfl) <|
  .cons (slot := .admission) (IntegratedCore.admission_sound _ rfl) <|
  .cons (slot := .lowerCore) (Core.LowerMIR.lowerCore_sound _ rfl) <|
  loweringSpine emit

/-- The unchecked route's spine, given the emitter's contract. -/
theorem uncheckedSpine {profile : Profile} (emit : Stage.Sound (passes profile) .emit) :
    SlotChainProof (passes profile) (routeSlots .unchecked) :=
  .cons (slot := .lexer) (Frontend.Validate.lexer_sound _ rfl) <|
  .cons (slot := .parser) (Frontend.Validate.parser_sound _) <|
  .cons (slot := .elaborator) (Frontend.Validate.elaborator_sound _ rfl) <|
  .cons (slot := .eligibility) (Chain.eligibility_sound _) <|
  .cons (slot := .typing) (Chain.typing_sound _) <|
  .cons (slot := .lowerUnchecked) (Core.LowerMIR.lowerUnchecked_sound _ rfl) <|
  loweringSpine emit

/-- The LCB emitter's contract on every LCB profile. -/
theorem lcbEmit {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    Stage.Sound (passes (LCBProfile target maxSlots maxStack maxWork)) .emit :=
  Backend.ValidateEmit.emit_sound_lcb _ rfl rfl

/-- The checked LCB spine. -/
theorem checkedLCBSpine {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    SlotChainProof (passes (LCBProfile target maxSlots maxStack maxWork)) (routeSlots .checked) :=
  checkedSpine lcbEmit

/-- The unchecked LCB spine. -/
theorem uncheckedLCBSpine {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    SlotChainProof (passes (LCBProfile target maxSlots maxStack maxWork)) (routeSlots .unchecked) :=
  uncheckedSpine lcbEmit

/-- An LLVM profile for slice 0. -/
abbrev LLVMProfile (target : Backend.LCB.Target) (maxSlots maxStack maxWork : Nat) : Profile :=
  ⟨.llvm, target, maxSlots, maxStack, maxWork⟩

/-- The LLVM emitter's contract under the exact printer premise. -/
theorem llvmEmit {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (print : Premises.P_registered_print (passes (LLVMProfile target maxSlots maxStack maxWork))) :
    Stage.Sound (passes (LLVMProfile target maxSlots maxStack maxWork)) .emit :=
  Backend.ValidateEmit.emit_sound_llvm_of_print _ rfl
    ((Premises.registered_print_iff_emit _ rfl).mp print)

/-- The checked LLVM spine, conditional on `P_registered_print`. -/
theorem checkedLLVMSpine {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (print : Premises.P_registered_print (passes (LLVMProfile target maxSlots maxStack maxWork))) :
    SlotChainProof (passes (LLVMProfile target maxSlots maxStack maxWork)) (routeSlots .checked) :=
  checkedSpine (llvmEmit print)

/-- The unchecked LLVM spine, conditional on `P_registered_print`. -/
theorem uncheckedLLVMSpine {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (print : Premises.P_registered_print (passes (LLVMProfile target maxSlots maxStack maxWork))) :
    SlotChainProof (passes (LLVMProfile target maxSlots maxStack maxWork)) (routeSlots .unchecked) :=
  uncheckedSpine (llvmEmit print)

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

/-- **Slice 0 source-to-LCB theorem.** A successful run of either Slice 0 route of the
production bundle `passes` on an LCB profile lexes and parses its input into a surface
program. The exact lexer and parser runs are stated together with their registered lexical
and grammar judgments. That source program is safe, and the emitted LCB output behaviorally
refines it: every terminating LCB execution has a source execution with the same observation
and trace, every divergent LCB execution has a divergent source execution with the same
visible trace, and the LCB output is safe. Observations use the LCB runtime convention in the
input's project, which has no resource-exhaustion observation.

The proof realizes the run through the route's LCB spine and composes the realized handoffs.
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
  | checked => exact Chain.checked_refines (checkedLCBSpine.realize (ready ran) ran)
  | unchecked => exact Chain.unchecked_refines (uncheckedLCBSpine.realize (ready ran) ran)

/-- **Registered LLVM run correspondence.** Under the exact printer premise, a successful run
of either Slice 0 route on an LLVM profile is realized slot by slot by that route's LLVM spine,
retaining each stage's run and accepted contract up to the exact LLVM output. Refinement of the
source by the output's modules is ISS-0156's open composition. -/
theorem registered_realizes_llvm {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (route : Route) {input : Source}
    {output : LLVMInput (LLVMProfile target maxSlots maxStack maxWork)}
    (print : Premises.P_registered_print (passes (LLVMProfile target maxSlots maxStack maxWork)))
    (ran : (Registry.pipeline (passes (LLVMProfile target maxSlots maxStack maxWork)) route).run
      input = .ok output) :
    (routeSlots route).Realizes (registry (passes (LLVMProfile target maxSlots maxStack maxWork)))
      input output := by
  cases route with
  | checked => exact (checkedLLVMSpine print).realize (ready ran) ran
  | unchecked => exact (uncheckedLLVMSpine print).realize (ready ran) ran

end Concrete.Slice0EndToEnd
