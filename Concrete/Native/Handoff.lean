import Concrete.Native.Trace
import Concrete.Chain.Composer

/-!
# What an accepted trace establishes (R-0743 step 7d.2, ISS-0157)

The image conclusion of a registered chain (`Concrete.Chain.ImagePost`) holds for every build
whose pinned handoff consumes the run's exact output (`Premises.RegistryLLVMHandoffs`,
`Premises.RegistryLCBHandoffs`), at every attestation of tool runs (`ImageTheorem.NativeTools`)
and executable resolution (`ImageTheorem.ToolResolver`). This module ties that handoff to the
recorded tool runs of the build: a trace attests exactly the runs it records (`Trace.tools`), it
resolves each pin to the bytes of the executable its record ran (`Trace.resolve`), and the build
records read from it (`Trace.llvmBuild`, `Trace.lcbBuild`) are the bytes the jobs wrote.

* `llvm_handoffs`, `lcb_handoffs`: an accepted trace of the plan of a registered output
  establishes that output's handoff at the plan's profile (each role pinned exactly once), with
  the two objects linked in order, into the recorded image.
* `check_orderedJobs`: the records match the plan in order, including the executable and launcher
  identities, the full ordered input list with every pinned digest, and the exact stage bytes from
  the roots and preceding jobs.
* `lcb_runtimeLowered`: the runtime assembly is the pinned backend's in-process lowering of the
  output's runtime input.
* `lcb_tracedImage`, `llvm_tracedImage`: composed with the chain composer, the image the traced
  build linked corresponds with the source program under the backend's named premises (on LLVM,
  under ISS-0156's gap and `P_print`).

That a trace records what the operating system actually ran is `P_build_orchestration`.
-/

open System

namespace Concrete.Native

open NativePolicy ImageTheorem Premises Interfaces

/-- A record of the trace ran the handoff `pin` with the executable bytes `binary` on the stage
objects `objects` among its ordered inputs `inputs`, wrote `outputs`, and exited 0. -/
def Trace.Ran (t : Trace) (pin : ToolInvocation) (binary : ByteArray)
    (objects inputs outputs : List ByteArray) : Prop :=
  ∃ r ∈ t.records, r.step.pin? = some pin ∧ r.binary = binary ∧ r.localInputs = objects ∧
    r.inputs = inputs ∧ r.outputs = outputs ∧ r.exitCode = 0

/-- The tool runs a trace attests: exactly the runs it records. -/
def Trace.tools (t : Trace) : NativeTools where
  llvmObject pin binary input output := t.Ran pin binary [input] [input] [output]
  runtimeLowering pin binary input output := t.Ran pin binary [input] [input] [output]
  assemble pin binary input output := t.Ran pin binary [input] [input] [output]
  link pin binary objects inputs image := t.Ran pin binary objects inputs [image]

/-- A pin resolves to the executable bytes of the first record that ran it. -/
def Trace.resolve (t : Trace) : ToolResolver :=
  fun pin => (t.records.find? (·.step.pin? == some pin)).map (·.binary)

/-- The bytes a trace's jobs wrote at a stage path. -/
def Trace.produced (t : Trace) (path : FilePath) : ByteArray :=
  (lookupPath path (t.records.flatMap fun r => r.step.outputs.zip r.outputs)).getD .empty

/-- The ordered input bytes of the trace's job in a handoff role. -/
def Trace.inputsOf (t : Trace) (role : ToolRole) : List ByteArray :=
  ((t.records.find? (·.step.role == .handoff role)).map (·.inputs)).getD []

/-- The LLVM build a trace records. -/
def Trace.llvmBuild (t : Trace) : RegistryLLVMBuild :=
  ⟨t.produced "component.o", t.produced "launcher.o", t.inputsOf .linker, t.produced "llvm.exe"⟩

/-- The pinned build identity is present only when the runtime lowering records its exact bytes. -/
def Trace.lcbBuildIdentity (t : Trace) : String :=
  let runtime := t.records.find? (·.step.role == .handoff .runtimeLowering)
  if runtime.map (·.binary) = some lcbIdentity.toUTF8 then lcbIdentity else ""

/-- The LCB build a trace records, with the in-process backend's pinned revision. -/
def Trace.lcbBuild (t : Trace) : RegistryLCBBuild :=
  ⟨lcbRevision, t.lcbBuildIdentity, (t.inputsOf .bodyAssembler).headD .empty, t.produced "lcb_rt.s",
    t.produced "lcb_body.o", t.produced "lcb_rt.o", t.inputsOf .linker, t.produced "lcb.exe"⟩

private theorem invocation_of {profile : ImageTheorem.Profile} {role : ToolRole}
    {pin : ToolInvocation} (h : profile.tools.filter (·.role == role) = [pin]) :
    profile.invocation role pin := h

private theorem map_some_inj {xs ys : List ByteArray} (h : xs.map some = ys.map some) : xs = ys := by
  have := congrArg (List.filterMap id) h
  simpa [List.filterMap_map] using this

/-- **The LLVM handoff from an accepted trace** (ISS-0157 on LLVM). An accepted trace of the plan of
a registered LLVM output establishes that output's handoff (`Premises.RegistryLLVMHandoffs`) at the
plan's profile, for the runs the trace records and the executables it ran: each module's bytes
compiled to its object, and the two objects linked in order into the image. -/
theorem llvm_handoffs {p : Policy} {cwd : FilePath} {profile : ImageTheorem.Profile}
    {output : LLVMInput (RegistryLLVMProfile profile)} {plan : Plan} {trace : Trace}
    (planned : llvmPlan p cwd output = .ok plan) (accepted : check plan trace = .ok ()) :
    RegistryLLVMHandoffs (plan.profile profile) trace.tools trace.resolve output trace.llvmBuild := by
  have shape := llvmPlan_ok planned
  subst shape
  obtain ⟨records⟩ := trace
  have acc := checkFrom_sound accepted
  obtain ⟨⟨s0, b0, i0, o0, _, _, e0, _⟩, rest, rfl, a0, acc⟩ := acc.cons_inv
  obtain ⟨⟨s1, b1, i1, o1, _, _, e1, _⟩, rest, rfl, a1, acc⟩ := acc.cons_inv
  obtain ⟨⟨s2, b2, i2, o2, _, _, e2, _⟩, rest, rfl, a2, acc⟩ := acc.cons_inv
  cases acc.nil_inv
  cases a0.step; cases a1.step; cases a2.step
  -- The two compiles read the roots and write one object each.
  have h0 := a0.inputs
  rw [Step.inputs_process, Policy.compile_eq, Policy.codeJob_orderedInputs] at h0
  obtain ⟨c, rfl, lc⟩ := InputsOk.single h0
  obtain ⟨c0, rfl, hp0⟩ := a0.output (by
    rw [Step.outputs_process, Policy.compile_eq, Policy.codeJob_outputs])
  rw [hp0] at a1 a2
  have h1 := a1.inputs
  rw [Step.inputs_process, Policy.compile_eq, Policy.codeJob_orderedInputs] at h1
  obtain ⟨l, rfl, ll⟩ := InputsOk.single h1
  obtain ⟨c1, rfl, hp1⟩ := a1.output (by
    rw [Step.outputs_process, Policy.compile_eq, Policy.codeJob_outputs])
  rw [hp1] at a2
  -- The link reads exactly those two objects, in order.
  obtain ⟨img, rfl, -⟩ := a2.output (by rw [Step.outputs_process, Policy.link_outputs])
  simp at lc ll
  subst lc ll
  have h2 : localBytes _ i2 = [c0, c1] := map_some_inj (by
    rw [InputsOk.localBytes a2.inputs, Step.inputs_process, Policy.link_orderedInputs_locals]
    simp)
  refine ⟨⟨_, b0, ?_, ?_, ⟨_, List.mem_cons_self .., Step.pin?_handoff _ _, rfl, rfl, rfl, ?_, a0.exit⟩⟩,
    ⟨_, b1, ?_, ?_, ⟨_, List.mem_cons_of_mem _ (List.mem_cons_self ..), Step.pin?_handoff _ _, rfl,
      rfl, rfl, ?_, a1.exit⟩⟩,
    ⟨_, b2, ?_, ?_, ⟨_, List.mem_cons_of_mem _ (List.mem_cons_of_mem _ (List.mem_cons_self ..)),
      Step.pin?_handoff _ _, rfl, ?_, ?_, ?_, a2.exit⟩⟩⟩
  all_goals first
    | exact invocation_of (by rw [Plan.profile_tools, Plan.pins_eq]; simp [Step.pin?_handoff])
    | (simp [Trace.resolve, Step.pin?_handoff]; done)
    | simp [Trace.llvmBuild, Trace.produced, Trace.inputsOf, Record.localInputs_eq, h2,
        Step.outputs_process, Policy.compile_eq, Policy.codeJob_outputs, Policy.link_outputs]

/-- An accepted trace of an LCB plan establishes the handoff, and its runtime assembly is the pinned
backend's in-process lowering of the output's runtime input. -/
private theorem lcb_accepted {p : Policy} {cwd : FilePath} {profile : ImageTheorem.Profile}
    {output : LCBInput (RegistryLCBProfile profile)} {plan : Plan} {trace : Trace}
    (planned : lcbPlan p cwd output = .ok plan) (accepted : check plan trace = .ok ()) :
    RegistryLCBHandoffs (plan.profile profile) trace.tools trace.resolve output trace.lcbBuild ∧
      lowerRuntime profile.target output.runtimeInput = .ok trace.lcbBuild.runtimeAssembly := by
  obtain ⟨body, assembled, shape⟩ := lcbPlan_ok planned
  subst shape
  obtain ⟨records⟩ := trace
  have acc := checkFrom_sound accepted
  obtain ⟨⟨s0, b0, i0, o0, _, _, e0, _⟩, rest, rfl, a0, acc⟩ := acc.cons_inv
  obtain ⟨⟨s1, b1, i1, o1, _, _, e1, _⟩, rest, rfl, a1, acc⟩ := acc.cons_inv
  obtain ⟨⟨s2, b2, i2, o2, _, _, e2, _⟩, rest, rfl, a2, acc⟩ := acc.cons_inv
  obtain ⟨⟨s3, b3, i3, o3, _, _, e3, _⟩, rest, rfl, a3, acc⟩ := acc.cons_inv
  cases acc.nil_inv
  cases a0.step; cases a1.step; cases a2.step; cases a3.step
  -- The body assembler reads the body root and writes the body object.
  have h0 := a0.inputs
  rw [Step.inputs_process, Policy.assemble_eq, Policy.codeJob_orderedInputs] at h0
  obtain ⟨bb, rfl, lb⟩ := InputsOk.single h0
  obtain ⟨ob, rfl, hp0⟩ := a0.output (by
    rw [Step.outputs_process, Policy.assemble_eq, Policy.codeJob_outputs])
  rw [hp0] at a1 a2 a3
  -- The in-process lowering reads the runtime root and writes the runtime assembly.
  have h1 := a1.inputs
  rw [Step.inputs_lower] at h1
  obtain ⟨rb, rfl, lr⟩ := InputsOk.single h1
  obtain ⟨ra, rfl, hp1⟩ := a1.output (Step.outputs_lower _ _ _ _)
  have lowered := a1.lowered rfl rfl
  have runtimeIdentity : b1 = lcbIdentity.toUTF8 := by simpa [Step.binaryOk] using a1.binary
  rw [hp1] at a2 a3
  -- The runtime assembler reads that assembly and writes the runtime object.
  have h2 := a2.inputs
  rw [Step.inputs_process, Policy.assemble_eq, Policy.codeJob_orderedInputs] at h2
  obtain ⟨rs, rfl, ls⟩ := InputsOk.single h2
  obtain ⟨orr, rfl, hp2⟩ := a2.output (by
    rw [Step.outputs_process, Policy.assemble_eq, Policy.codeJob_outputs])
  rw [hp2] at a3
  obtain ⟨img, rfl, -⟩ := a3.output (by rw [Step.outputs_process, Policy.link_outputs])
  simp at lb lr ls
  subst lb lr ls
  -- The link reads exactly the two objects, in order.
  have h3 : localBytes _ i3 = [ob, orr] := map_some_inj (by
    rw [InputsOk.localBytes a3.inputs, Step.inputs_process, Policy.link_orderedInputs_locals]
    simp)
  refine ⟨⟨pinnedLCBRevision_eq, ?_, ⟨body, assembled, ?_⟩,
    ⟨_, b1, ?_, ?_, ⟨_, List.mem_cons_of_mem _ (List.mem_cons_self ..), Step.pin?_handoff _ _, rfl,
      rfl, rfl, ?_, a1.exit⟩⟩,
    ⟨_, b0, ?_, ?_, ⟨_, List.mem_cons_self .., Step.pin?_handoff _ _, rfl, rfl, ?_, ?_, a0.exit⟩⟩,
    ⟨_, b2, ?_, ?_, ⟨_, List.mem_cons_of_mem _ (List.mem_cons_of_mem _ (List.mem_cons_self ..)),
      Step.pin?_handoff _ _, rfl, rfl, ?_, ?_, a2.exit⟩⟩,
    ⟨_, b3, ?_, ?_, ⟨_, List.mem_cons_of_mem _ (List.mem_cons_of_mem _ (List.mem_cons_of_mem _
      (List.mem_cons_self ..))), Step.pin?_handoff _ _, rfl, ?_, ?_, ?_, a3.exit⟩⟩⟩, ?_⟩
  all_goals first
    | exact invocation_of (by rw [Plan.profile_tools, Plan.pins_eq]; simp [Step.pin?_handoff])
    | (simp [Trace.resolve, Step.pin?_handoff]; done)
    | simp [Trace.lcbBuild, Trace.lcbBuildIdentity, runtimeIdentity, lcbIdentity_eq, Trace.produced,
        Trace.inputsOf, Record.localInputs_eq, h3, lowered,
        Step.outputs_process, Step.outputs_lower, Policy.assemble_eq, Policy.codeJob_outputs,
        Policy.link_outputs]

/-- **The LCB handoff from an accepted trace** (ISS-0157 on LCB). An accepted trace of the plan of
a registered LCB output establishes that output's handoff (`Premises.RegistryLCBHandoffs`) at the
plan's profile, for the runs the trace records and the executables it ran. -/
theorem lcb_handoffs {p : Policy} {cwd : FilePath} {profile : ImageTheorem.Profile}
    {output : LCBInput (RegistryLCBProfile profile)} {plan : Plan} {trace : Trace}
    (planned : lcbPlan p cwd output = .ok plan) (accepted : check plan trace = .ok ()) :
    RegistryLCBHandoffs (plan.profile profile) trace.tools trace.resolve output trace.lcbBuild :=
  (lcb_accepted planned accepted).1

/-- The runtime assembly of an accepted LCB trace is the pinned backend's in-process lowering of
the output's runtime input. -/
theorem lcb_runtimeLowered {p : Policy} {cwd : FilePath} {profile : ImageTheorem.Profile}
    {output : LCBInput (RegistryLCBProfile profile)} {plan : Plan} {trace : Trace}
    (planned : lcbPlan p cwd output = .ok plan) (accepted : check plan trace = .ok ()) :
    lowerRuntime profile.target output.runtimeInput = .ok trace.lcbBuild.runtimeAssembly :=
  (lcb_accepted planned accepted).2

/-! ## The traced image of a registered run -/

/-- The same run at the plan's profile: a run does not read its profile's tool pins. -/
def retool {backend : BackendKind} {bundle : Bundle} {route : Route}
    {profile : ImageTheorem.Profile} (plan : Plan) (run : NativeRun backend bundle route profile) :
    NativeRun backend bundle route (plan.profile profile) :=
  ⟨run.input, run.output, run.ran⟩

/-- **The traced LCB image.** For a run of a registered LCB chain from a ready input, the image an
accepted trace of the run's plan linked corresponds with the source program
(`Chain.SourceImage`) under the named LCB-path premises at the traced build
(`Premises.RegistryLCBPremises`): the chain composer's image conclusion, at the handoff
(`Premises.RegistryLCBHandoffs`) that `lcb_handoffs` derives from the plan's construction
(`planned`) and the trace's acceptance (`accepted`). -/
theorem lcb_tracedImage {bundle : Bundle} {route : Route} {profile : ImageTheorem.Profile}
    (spine : Chain.SlotChainProof (bundle (nativeProfile .lcb profile)) (Chain.routeSlots route))
    (run : NativeRun .lcb bundle route profile)
    (ready : (Registry.pipeline (bundle (nativeProfile .lcb profile)) route).Ready run.input)
    {p : Policy} {cwd : FilePath} {plan : Plan} {trace : Trace}
    (planned : lcbPlan p cwd run.lcb = .ok plan) (accepted : check plan trace = .ok ())
    {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env (plan.profile profile) platform)
    (premises : RegistryLCBPremises n run.input.project run.lcb trace.lcbBuild) :
    Chain.SourceImage n (bundle (nativeProfile .lcb profile)) run.input trace.lcbBuild.image :=
  (Chain.compose (profile := plan.profile profile) spine (retool plan run) ready).2 trivial n
    trace.tools trace.resolve trace.lcbBuild (lcb_handoffs planned accepted) premises

/-- **The traced LLVM image.** For a run of a registered LLVM chain from a ready input, under
ISS-0156's source composition at the run and the bundle's printer premise, the image an accepted
trace of the run's plan linked corresponds with the source program under the named LLVM-path
premises at the traced build: the chain composer's image conclusion, at the handoff the trace
establishes (`llvm_handoffs`). -/
theorem llvm_tracedImage {bundle : Bundle} {route : Route} {profile : ImageTheorem.Profile}
    (spine : Chain.SlotChainProof (bundle (nativeProfile .llvm profile)) (Chain.routeSlots route))
    (run : NativeRun .llvm bundle route profile)
    (ready : (Registry.pipeline (bundle (nativeProfile .llvm profile)) route).Ready run.input)
    (gap : LLVMSourceToModules bundle route profile run)
    (print : P_registered_print (bundle (nativeProfile .llvm profile)))
    {p : Policy} {cwd : FilePath} {plan : Plan} {trace : Trace}
    (planned : llvmPlan p cwd run.llvm = .ok plan) (accepted : check plan trace = .ok ())
    {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env (plan.profile profile) platform)
    (premises : RegistryLLVMPremises n run.llvm trace.llvmBuild) :
    Chain.SourceImage n (bundle (nativeProfile .llvm profile)) run.input trace.llvmBuild.image :=
  (Chain.compose (profile := plan.profile profile) spine (retool plan run) ready).2 gap print n
    trace.tools trace.resolve trace.llvmBuild (llvm_handoffs planned accepted) premises

/-- The traced links of each backend's continuation (ISS-0157), for the theorem-chain gate: the
ordered job and input binding, the handoff and its composition into the traced image, and on
LCB the runtime lowering. -/
def tracedLinks : BackendKind → List Lean.Name
  | .lcb => [``check_orderedJobs, ``lcb_runtimeLowered, ``lcb_handoffs, ``lcb_tracedImage]
  | .llvm => [``check_orderedJobs, ``llvm_handoffs, ``llvm_tracedImage]

end Concrete.Native
