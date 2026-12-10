import Concrete.Backend.StackBound.Slice0
import ConcreteChecks.StageInterfaces.Slice0EndToEnd
import ConcreteChecks.KernelRefl

/-!
# Registered Slice 0 internal body-frame controls

Controls 1 of `ConcreteChecks.StageInterfaces.Backend.StackBound`: `analyzeSlice0BodyFrame`,
`Slice0BodyFrameSoundness` and one-step MIR/assembly tightness witnesses on the registered Slice 0
pipeline's exact output and LCB's real `compileFunction (lcbFunctionJob output.body)`. These are
strictly internal body-frame bytes (no return address, saved frame pointer, `main`,
`concrete_rt_write_all`, startup or libc) and are never compared against
`[policy] max-stack-bytes`:
- `fn main() -> u8 { return 20 + 22; }`: 32 B `.checked`, 64 B `.unchecked`;
- `fn main() -> u8 { return 42; }`: 0 B on both routes;
- `let a..c` multi-let: 64 B `.checked`, 192 B `.unchecked` with 4 phi-staging slots.

Each fixture and route is evaluated by the kernel once (`addRun`, `constRun`, `letRun`): the
registered sparse pipeline (`Driver.KernelEval.runSparse`), then `compileFunction` and `planFrame`
on its body. `ConcreteChecks.isSome_of_map_eq_some` and `ConcreteChecks.map_get_of_map_eq_some`
take every fact the controls use from that one evaluation.
-/

namespace ConcreteChecks.StageInterfaces.Backend.StackBound

open Concrete Concrete.Interfaces
open Concrete.Backend.LCBJob (lcbFunctionJob)
open Concrete.Backend.StackBound
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan
open ConcreteSpec.StageInterface
open LeanCompilerBackend.Verified

/-- Extract the registered `Registry.pipeline` success directly from `Driver.KernelEval.runSparse`
via `Driver.KernelEval.run_of_sparse` and `Driver.run_erase` (no duplicate `afterParse` chain). -/
private theorem pipeline_ok_of_sparse {profile : Profile} (passes : Passes slice0 profile)
    (route : Route) (src : Source)
    (h : ((Driver.KernelEval.runSparse passes route src).bind Except.toOption).isSome = true) :
    (Registry.pipeline passes route).run src =
      .ok (((Driver.KernelEval.runSparse passes route src).bind Except.toOption).get h) := by
  revert h
  cases hSp : Driver.KernelEval.runSparse passes route src with
  | none => intro h; cases h
  | some res =>
    cases res with
    | error _ => intro h; cases h
    | ok out =>
      intro _
      have hRun : Driver.run passes route src = .ok out :=
        Driver.KernelEval.run_of_sparse hSp
      have hErase := Driver.run_erase passes route src
      rw [hRun] at hErase
      exact hErase.symm

/-- Whether LCB compiles a registered output's body, and `planFrame`'s frame bytes for it. -/
private def compiledFrame {profile : Profile} (out : LCBInput profile) : Bool × Nat :=
  ((compileFunction (lcbFunctionJob out.body)).toOption.isSome, (planFrame out.body).frameBytes)

/-! ## `fn main() -> u8 { return 20 + 22; }` (32 B / 64 B) -/

section Add20_22

/-- The registered sparse run of `Slice0EndToEnd.source`, compiled and planned. -/
private def addRun (route : Route) : Option (Bool × Nat) :=
  ((Driver.KernelEval.runSparse Slice0EndToEnd.passes route Slice0EndToEnd.source).bind
    Except.toOption).map compiledFrame

set_option maxRecDepth 8192 in
private theorem addRun_checked : addRun .checked = some (true, 32) := by
  decide +kernel

set_option maxRecDepth 8192 in
private theorem addRun_unchecked : addRun .unchecked = some (true, 64) := by
  decide +kernel

private theorem addSparse_ok (route : Route) :
    ((Driver.KernelEval.runSparse Slice0EndToEnd.passes route Slice0EndToEnd.source).bind
      Except.toOption).isSome = true := by
  cases route
  · exact ConcreteChecks.isSome_of_map_eq_some addRun_checked
  · exact ConcreteChecks.isSome_of_map_eq_some addRun_unchecked

private def addFast (route : Route) : LCBInput Slice0EndToEnd.profile :=
  ((Driver.KernelEval.runSparse Slice0EndToEnd.passes route Slice0EndToEnd.source).bind
    Except.toOption).get (addSparse_ok route)

private theorem addFast_eq_output (route : Route) :
    addFast route = Slice0EndToEnd.output route := by
  have h1 := pipeline_ok_of_sparse Slice0EndToEnd.passes route Slice0EndToEnd.source (addSparse_ok route)
  exact Except.ok.inj (h1.symm.trans (Slice0EndToEnd.ran route))

private theorem addFast_facts {route : Route} {facts : Bool × Nat}
    (h : addRun route = some facts) : compiledFrame (addFast route) = facts :=
  ConcreteChecks.map_get_of_map_eq_some h

private theorem addCompiledFast_ok (route : Route) :
    (compileFunction (lcbFunctionJob (addFast route).body)).toOption.isSome = true := by
  cases route
  · exact congrArg Prod.fst (addFast_facts addRun_checked)
  · exact congrArg Prod.fst (addFast_facts addRun_unchecked)

/-- Real LCB compiled artifact for `Slice0EndToEnd.output route` (`fn main() -> u8 { return 20 + 22; }`). -/
def addArtifact (route : Route) : FunctionArtifact :=
  (compileFunction (lcbFunctionJob (addFast route).body)).toOption.get (addCompiledFast_ok route)

theorem addCompiled (route : Route) :
    compileFunction (lcbFunctionJob (Slice0EndToEnd.output route).body) = .ok (addArtifact route) := by
  rw [← addFast_eq_output route]
  exact ConcreteChecks.except_ok_of_isSome (addCompiledFast_ok route)

theorem add_checked_frameBytes :
    (planFrame (Slice0EndToEnd.output .checked).body).frameBytes = 32 := by
  rw [← addFast_eq_output .checked]
  exact congrArg Prod.snd (addFast_facts addRun_checked)

theorem add_unchecked_frameBytes :
    (planFrame (Slice0EndToEnd.output .unchecked).body).frameBytes = 64 := by
  rw [← addFast_eq_output .unchecked]
  exact congrArg Prod.snd (addFast_facts addRun_unchecked)


theorem add_checked_body_frame_bound :
    analyzeSlice0BodyFrame slice0EntryId (Slice0EndToEnd.output .checked).body =
      .ok ⟨slice0EntryId, 32, []⟩ := by
  rw [analyzeSlice0BodyFrame_eq, add_checked_frameBytes]

theorem add_unchecked_body_frame_bound :
    analyzeSlice0BodyFrame slice0EntryId (Slice0EndToEnd.output .unchecked).body =
      .ok ⟨slice0EntryId, 64, []⟩ := by
  rw [analyzeSlice0BodyFrame_eq, add_unchecked_frameBytes]

/-- Internal body-frame machine soundness instantiated on the exact registered `.checked` output
and LCB artifact (body frame bytes only; not a `[policy] max-stack-bytes` acceptance). -/
theorem add_checked_body_frame_sound :
    Slice0BodyFrameSoundness slice0EntryId (Slice0EndToEnd.output .checked).body
      (addArtifact .checked) ⟨slice0EntryId, 32, []⟩ :=
  lcbInput_body_frame_sound_lcb_machine (addCompiled .checked) add_checked_body_frame_bound

/-- Body-frame tightness witness (1 byte below 32 B, `.checked`): both MIR and assembly exceed
31 bytes of body frame depth in 1 step from every valid entry state. -/
theorem add_checked_body_frame_tight_witness :
    (∀ args s, Machine.EntryState (addArtifact .checked).code.stackMIR.parameters args
        (addArtifact .checked).code.stackMIR.layout.frameBytes false s →
      ∃ t, Machine.Step (Machine.stepMIR (addArtifact .checked).code.stackMIR) s t ∧
        31 < stackDepth t.data) ∧
    (∀ args s, Machine.EntryState (addArtifact .checked).code.assembly.parameters args
        (addArtifact .checked).code.assembly.frameBytes true s →
      ∃ t, Machine.Step (Machine.stepAssembly (addArtifact .checked).code.assembly) s t ∧
        31 < stackDepth t.data) :=
  slice0_body_frame_exceeds_witness (addCompiled .checked)
    (by rw [add_checked_frameBytes]; omega)

/-- Internal body-frame machine soundness instantiated on the exact registered `.unchecked` output. -/
theorem add_unchecked_body_frame_sound :
    Slice0BodyFrameSoundness slice0EntryId (Slice0EndToEnd.output .unchecked).body
      (addArtifact .unchecked) ⟨slice0EntryId, 64, []⟩ :=
  lcbInput_body_frame_sound_lcb_machine (addCompiled .unchecked) add_unchecked_body_frame_bound

/-- Body-frame tightness witness (1 byte below 64 B, `.unchecked`): both MIR and assembly exceed
63 bytes (and 32 bytes) of body frame depth in 1 step. -/
theorem add_unchecked_body_frame_tight_witness :
    (∀ args s, Machine.EntryState (addArtifact .unchecked).code.stackMIR.parameters args
        (addArtifact .unchecked).code.stackMIR.layout.frameBytes false s →
      ∃ t, Machine.Step (Machine.stepMIR (addArtifact .unchecked).code.stackMIR) s t ∧
        63 < stackDepth t.data) ∧
    (∀ args s, Machine.EntryState (addArtifact .unchecked).code.assembly.parameters args
        (addArtifact .unchecked).code.assembly.frameBytes true s →
      ∃ t, Machine.Step (Machine.stepAssembly (addArtifact .unchecked).code.assembly) s t ∧
        63 < stackDepth t.data) :=
  slice0_body_frame_exceeds_witness (addCompiled .unchecked)
    (by rw [add_unchecked_frameBytes]; omega)

end Add20_22

/-! ## `fn main() -> u8 { return 42; }` (0 B) -/

section ZeroFrame

def constSource : Source :=
  ⟨Project.singleton mainSourcePath
    (SourceText.ofBytes "fn main() -> u8 { return 42; }".toUTF8.toList), ⟨0⟩, slice0⟩

/-- The registered sparse run of `constSource`, compiled and planned. -/
private def constRun (route : Route) : Option (Bool × Nat) :=
  ((Driver.KernelEval.runSparse Slice0EndToEnd.passes route constSource).bind
    Except.toOption).map compiledFrame

set_option maxRecDepth 8192 in
private theorem constRun_eq (route : Route) : constRun route = some (true, 0) := by
  cases route <;> decide +kernel

private theorem constSparse_ok (route : Route) :
    ((Driver.KernelEval.runSparse Slice0EndToEnd.passes route constSource).bind
      Except.toOption).isSome = true :=
  ConcreteChecks.isSome_of_map_eq_some (constRun_eq route)

def constOutput (route : Route) : LCBInput Slice0EndToEnd.profile :=
  ((Driver.KernelEval.runSparse Slice0EndToEnd.passes route constSource).bind
    Except.toOption).get (constSparse_ok route)

theorem constRan (route : Route) :
    (Registry.pipeline Slice0EndToEnd.passes route).run constSource = .ok (constOutput route) :=
  pipeline_ok_of_sparse Slice0EndToEnd.passes route constSource (constSparse_ok route)

private theorem constOutput_facts (route : Route) : compiledFrame (constOutput route) = (true, 0) :=
  ConcreteChecks.map_get_of_map_eq_some (constRun_eq route)

private theorem constCompiled_ok (route : Route) :
    (compileFunction (lcbFunctionJob (constOutput route).body)).toOption.isSome = true :=
  congrArg Prod.fst (constOutput_facts route)

def constArtifact (route : Route) : FunctionArtifact :=
  (compileFunction (lcbFunctionJob (constOutput route).body)).toOption.get (constCompiled_ok route)

theorem constCompiled (route : Route) :
    compileFunction (lcbFunctionJob (constOutput route).body) = .ok (constArtifact route) :=
  ConcreteChecks.except_ok_of_isSome (constCompiled_ok route)

theorem const_frameBytes (route : Route) :
    (planFrame (constOutput route).body).frameBytes = 0 :=
  congrArg Prod.snd (constOutput_facts route)

theorem const_zero_body_frame_bound (route : Route) :
    analyzeSlice0BodyFrame slice0EntryId (constOutput route).body = .ok ⟨slice0EntryId, 0, []⟩ := by
  rw [analyzeSlice0BodyFrame_eq, const_frameBytes route]

/-- Zero-frame exactness control: `return 42;` compiles to a 0-byte body frame on both routes
and satisfies `Slice0BodyFrameSoundness`. -/
theorem const_zero_body_frame_sound (route : Route) :
    Slice0BodyFrameSoundness slice0EntryId (constOutput route).body (constArtifact route)
      ⟨slice0EntryId, 0, []⟩ :=
  lcbInput_body_frame_sound_lcb_machine (constCompiled route) (const_zero_body_frame_bound route)

end ZeroFrame

/-! ## Multi-let / phi-staging (64 B / 192 B) -/

section MultiLetPhi

def letSource : Source :=
  ⟨Project.singleton mainSourcePath
    (SourceText.ofBytes
      "fn main() -> u8 { let a: u8 = 10; let b: u8 = 20; let c: u8 = a + b; return c + 12; }".toUTF8.toList),
    ⟨0⟩, slice0⟩

abbrev letProfile : Profile := Concrete.Slice0EndToEnd.LCBProfile .aarch64Macos 16 4096 1000000

abbrev letPasses : Passes slice0 letProfile := Concrete.Slice0EndToEnd.passes letProfile

/-- The registered sparse run of `letSource`, observed through `facts`. -/
private def letRun {β : Type} (route : Route) (facts : LCBInput letProfile → β) : Option β :=
  ((Driver.KernelEval.runSparse letPasses route letSource).bind Except.toOption).map facts

/-- The `.unchecked` observation: `compiledFrame` and the number of phi-staging slots. -/
private def stagedFrame (out : LCBInput letProfile) : (Bool × Nat) × Nat :=
  (compiledFrame out, (planFrame out.body).stageOffsets.size)

set_option maxRecDepth 16384 in
private theorem letRun_checked : letRun .checked compiledFrame = some (true, 64) := by
  decide +kernel

set_option maxRecDepth 16384 in
private theorem letRun_unchecked : letRun .unchecked stagedFrame = some ((true, 192), 4) := by
  decide +kernel

private theorem letSparse_ok (route : Route) :
    ((Driver.KernelEval.runSparse letPasses route letSource).bind Except.toOption).isSome = true := by
  cases route
  · exact ConcreteChecks.isSome_of_map_eq_some letRun_checked
  · exact ConcreteChecks.isSome_of_map_eq_some letRun_unchecked

def letOutput (route : Route) : LCBInput letProfile :=
  ((Driver.KernelEval.runSparse letPasses route letSource).bind Except.toOption).get (letSparse_ok route)

theorem letRan (route : Route) :
    (Registry.pipeline letPasses route).run letSource = .ok (letOutput route) :=
  pipeline_ok_of_sparse letPasses route letSource (letSparse_ok route)

private theorem letOutput_checked : compiledFrame (letOutput .checked) = (true, 64) :=
  ConcreteChecks.map_get_of_map_eq_some letRun_checked

private theorem letOutput_unchecked : stagedFrame (letOutput .unchecked) = ((true, 192), 4) :=
  ConcreteChecks.map_get_of_map_eq_some letRun_unchecked

private theorem letCompiled_ok (route : Route) :
    (compileFunction (lcbFunctionJob (letOutput route).body)).toOption.isSome = true := by
  cases route
  · exact congrArg Prod.fst letOutput_checked
  · exact congrArg (·.1.1) letOutput_unchecked

def letArtifact (route : Route) : FunctionArtifact :=
  (compileFunction (lcbFunctionJob (letOutput route).body)).toOption.get (letCompiled_ok route)

theorem letCompiled (route : Route) :
    compileFunction (lcbFunctionJob (letOutput route).body) = .ok (letArtifact route) :=
  ConcreteChecks.except_ok_of_isSome (letCompiled_ok route)

/-- Unchecked lowering of `let3` allocates 19 value slots and 4 phi-staging slots in `planFrame`,
yielding `((8 * (19 + 4) + 15) / 16) * 16 = 192` bytes (vs 64 bytes on `.checked`). -/
theorem let_unchecked_has_phi_staging :
    (planFrame (letOutput .unchecked).body).stageOffsets.size = 4 ∧
    (planFrame (letOutput .unchecked).body).frameBytes = 192 :=
  ⟨congrArg Prod.snd letOutput_unchecked, congrArg (·.1.2) letOutput_unchecked⟩

theorem let_checked_frameBytes :
    (planFrame (letOutput .checked).body).frameBytes = 64 :=
  congrArg Prod.snd letOutput_checked

theorem let_unchecked_body_frame_bound :
    analyzeSlice0BodyFrame slice0EntryId (letOutput .unchecked).body =
      .ok ⟨slice0EntryId, 192, []⟩ := by
  rw [analyzeSlice0BodyFrame_eq, let_unchecked_has_phi_staging.2]

theorem let_unchecked_body_frame_sound :
    Slice0BodyFrameSoundness slice0EntryId (letOutput .unchecked).body (letArtifact .unchecked)
      ⟨slice0EntryId, 192, []⟩ :=
  lcbInput_body_frame_sound_lcb_machine (letCompiled .unchecked) let_unchecked_body_frame_bound

theorem let_unchecked_body_frame_tight_witness :
    ∀ args s, Machine.EntryState (letArtifact .unchecked).code.assembly.parameters args
        (letArtifact .unchecked).code.assembly.frameBytes true s →
      ∃ t, Machine.Step (Machine.stepAssembly (letArtifact .unchecked).code.assembly) s t ∧
        191 < stackDepth t.data :=
  (slice0_body_frame_exceeds_witness (letCompiled .unchecked)
    (by rw [let_unchecked_has_phi_staging.2]; omega)).2

theorem let_checked_body_frame_bound :
    analyzeSlice0BodyFrame slice0EntryId (letOutput .checked).body =
      .ok ⟨slice0EntryId, 64, []⟩ := by
  rw [analyzeSlice0BodyFrame_eq, let_checked_frameBytes]

theorem let_checked_body_frame_sound :
    Slice0BodyFrameSoundness slice0EntryId (letOutput .checked).body (letArtifact .checked)
      ⟨slice0EntryId, 64, []⟩ :=
  lcbInput_body_frame_sound_lcb_machine (letCompiled .checked) let_checked_body_frame_bound

/-- Body-frame tightness witness (1 byte below 64 B on `let .checked`): both MIR and assembly
exceed 63 bytes of body frame depth in 1 step. -/
theorem let_checked_body_frame_tight_witness :
    (∀ args s, Machine.EntryState (letArtifact .checked).code.stackMIR.parameters args
        (letArtifact .checked).code.stackMIR.layout.frameBytes false s →
      ∃ t, Machine.Step (Machine.stepMIR (letArtifact .checked).code.stackMIR) s t ∧
        63 < stackDepth t.data) ∧
    (∀ args s, Machine.EntryState (letArtifact .checked).code.assembly.parameters args
        (letArtifact .checked).code.assembly.frameBytes true s →
      ∃ t, Machine.Step (Machine.stepAssembly (letArtifact .checked).code.assembly) s t ∧
        63 < stackDepth t.data) :=
  slice0_body_frame_exceeds_witness (letCompiled .checked)
    (by rw [let_checked_frameBytes]; omega)

end MultiLetPhi

end ConcreteChecks.StageInterfaces.Backend.StackBound
