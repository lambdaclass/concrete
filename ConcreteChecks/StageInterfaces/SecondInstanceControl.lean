import Concrete.Certificate
import ConcreteChecks.StageInterfaces.Slice0EndToEnd

/-!
Reuse of the registered-instance engine without engine edits (R-0743 step 7d.1).

* A second LCB instance at the Slice 0 checked key registers a certified declining SSA pass.
  It runs through the same driver (`Driver.runFor`) and the same chain: a witness of the route's
  slot sequence for its bundle, realized and composed by the shared composition. The kernel
  evaluates its run on `20 + 22` (the parser through the certified sparse engine), and the
  derived theorem applies to that exact output.
* The registered Slice 0 LLVM instance is selected by its key through the same selection and
  replay-facing run binding (`Certificate.InstanceRunAt`); a profile of the other backend is
  rejected at selection, and one run binds one BIR carrier and one output. Under the printer
  premise its run is realized by the route's LLVM witness.
* A distinct slice has no registered instance: selection refuses it, and the registered
  pipeline refuses a source tagged with it.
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
      | .ssa => [fun _ => none]
      | _ => [] }

/-- The instance registers the declining bundle at every LCB profile. -/
def decliningInstance : Driver.ExecutableInstance ⟨slice0, .lcb, .checked⟩ :=
  ⟨fun p => declining p.val⟩

theorem declining_certified (profile : Profile) (k : IRPoint) :
    PassesCertified (declining profile) k := by
  refine (passesCertified_iff_mem _ _).mpr ?_
  intro pass member _ _ _ _ accepted
  cases k <;> simp only [declining, Concrete.Slice0EndToEnd.passes] at member <;> cases member
  · simp at accepted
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

/-- **The chain derives the source theorem for the second instance**: its witness realizes the
exact run and the shared composition applies. -/
theorem refines : SourceToLCB (declining lcbProfile.val) source output :=
  checked_refines (decliningSpine.realize ((ready_iff _ _ _).mpr ((ready_iff _ _ _).mp
    (Concrete.Slice0EndToEnd.ready (ConcreteChecks.StageInterfaces.Slice0EndToEnd.ran .checked)))) ran)

/-! ## The registered LLVM instance through the same selection and run binding -/

abbrev llvmKey : Driver.InstanceKey := ⟨slice0, .llvm, .checked⟩

theorem llvm_selected : Driver.select llvmKey = .ok (Driver.slice0Instance .llvm .checked) := rfl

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

def slice1 : Slice := ⟨⟨1, by decide⟩⟩

-- Selection refuses a slice without a registered instance.
example : (Driver.select ⟨slice1, .lcb, .checked⟩).toBool = false := by decide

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
