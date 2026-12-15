import Concrete.Native.Policy
import Concrete.Theorem
import Concrete.Backend.EmitLCB
import Concrete.Backend.LCBRefusal
import LeanCompilerBackend.Parser
import LeanCompilerBackend.SSA

/-!
# The typed native build plan (R-0743 step 7d.2)

A plan is the exact native continuation of one registered backend output: the stage files the
compiler writes from that output (`Plan.roots`, with their bytes) and the ordered jobs that turn
them into an image (`Plan.steps`). Every job has its role, its exact executable identity (a tool of
the authenticated native policy, or the pinned LCB library linked into this compiler for the
in-process runtime lowering), its literal argv, its complete environment, its working directory and
its ordered inputs and outputs. `llvmPlan` and `lcbPlan` build the plan of each backend from the
output the shared claim selection returns (`Driver.selectClaim`) and the policy, for every policy
target. Inputs and outputs are stage-relative names; pinned link inputs are policy identities.

`Concrete.Native.Trace` checks a recorded run against a plan, `Concrete.Native.Handoff` proves
what an accepted trace establishes, and `Concrete.Native.Runner` executes a plan and records its
trace.
-/

open System

namespace Concrete.NativePolicy

/-- The LCB target a policy target builds for. -/
def Target.lcb : Target → Backend.LCB.Target
  | .x86Linux => .x86_64Linux
  | .armLinux => .aarch64Linux
  | .armDarwin => .aarch64Macos

end Concrete.NativePolicy

namespace Concrete.Native

open NativePolicy ImageTheorem

/-- The role of a job: a native handoff of the image theorem's tool slots, or an analysis of a
built image whose product is the job's standard output (the stack analyzer's disassembly). -/
inductive Role where
  | handoff (role : ToolRole)
  | analysis
  deriving DecidableEq, Repr

/-- The pinned LCB revision (`ImageTheorem.pinnedLCBRevision`) that the in-process lowering runs. -/
def lcbRevision : String := pinnedLCBRevision.getD ""

/-- The identity of the in-process lowering: the build identity of the pinned LCB library linked
into this compiler. The trace records its UTF-8 bytes as the step's executable bytes. -/
def lcbIdentity : String := LeanCompilerBackend.Verified.compilerBuildIdentity
theorem lcbIdentity_eq : lcbIdentity = LeanCompilerBackend.Verified.compilerBuildIdentity := rfl

/-- The LCB runtime lowering, in process: the pinned backend parses the runtime shim's SSA text,
constructs SSA and emits validated assembly for the target, exactly as the pinned `lcb` executable
does for `lcb -t TARGET INPUT -o OUTPUT` without `--allocate`. -/
def lowerRuntime (target : Backend.LCB.Target) (input : ByteArray) : Except String ByteArray := do
  let some source := String.fromUTF8? input | throw "LCB runtime input is not UTF-8"
  let m ← LeanCompilerBackend.Parser.parseModule source >>= LeanCompilerBackend.SSA.constructModule
  let assembly ← match target with
    | .x86_64Linux => LeanCompilerBackend.AMD64.emitModuleValidated m false false
    | .aarch64Linux => LeanCompilerBackend.AArch64.emitModuleValidated m false false
    | .aarch64Macos => LeanCompilerBackend.AArch64.emitModuleValidated m true false
  return assembly.toUTF8

/-- What a job runs: a process of the policy, or the in-process runtime lowering. -/
inductive Action where
  | process (job : Job)
  | lowerRuntime (target : Backend.LCB.Target) (input output : FilePath)
  deriving DecidableEq, Repr

/-- One planned job. -/
structure Step where
  role : Role
  action : Action
  deriving DecidableEq, Repr

def Step.inputs (s : Step) : List Input :=
  match s.action with
  | .process job => job.orderedInputs.toList
  | .lowerRuntime _ input _ => [.local input]

def Step.outputs (s : Step) : List FilePath :=
  match s.action with
  | .process job => job.outputs.toList
  | .lowerRuntime _ _ output => [output]

/-- The executable identity a step names: the declared path and revision of a policy tool, or the
in-process backend at the pinned revision. -/
def Step.tool (s : Step) : String × String :=
  match s.action with
  | .process job => (job.executable.identity.path.toString, job.executable.revision)
  | .lowerRuntime _ _ _ => ("lean-compiler-backend", lcbRevision)

def Step.arguments (s : Step) : List String :=
  match s.action with
  | .process job => job.argv.toList
  | .lowerRuntime target input output =>
    let name := match target with
      | .x86_64Linux => "x86_64-linux" | .aarch64Linux => "aarch64-linux"
      | .aarch64Macos => "aarch64-macos"
    ["-t", name, input.toString, "-o", output.toString]

/-- The image theorem's tool pin of a handoff step (`ImageTheorem.ToolInvocation`). -/
def Step.pin? (s : Step) : Option ToolInvocation :=
  match s.role with
  | .handoff role => some ⟨role, s.tool.1, s.tool.2, s.arguments⟩
  | .analysis => none

/-- A plan: the stage files written from the registered output, with their bytes, and the jobs. -/
structure Plan where
  roots : List (FilePath × ByteArray)
  steps : List Step

/-- The tool pins of a plan's handoffs, in order. -/
def Plan.pins (plan : Plan) : List ToolInvocation := plan.steps.filterMap Step.pin?

/-- The image theorem's profile of a build by `plan`: the selected profile with the plan's pins. -/
def Plan.profile (plan : Plan) (profile : ImageTheorem.Profile) : ImageTheorem.Profile :=
  { profile with tools := plan.pins }

/-- The policy builds for the selected profile's target. -/
def sameTarget (p : Policy) (profile : Interfaces.Profile) : Except Refusal Unit :=
  unless p.target.lcb == profile.backendTarget do
    throw (.internal "the native tool policy's target differs from the selected target")

/-- The jobs of every LLVM plan: compile each of the two modules and link the two objects in order
with the platform's pinned inputs. -/
def llvmSteps (p : Policy) (cwd : FilePath) : List Step := [
  ⟨.handoff .llvmComponentObject, .process (p.compile cwd "component.ll" "component.o")⟩,
  ⟨.handoff .llvmLauncherObject, .process (p.compile cwd "launcher.ll" "launcher.o")⟩,
  ⟨.handoff .linker, .process (p.link cwd #["component.o", "launcher.o"] "llvm.exe")⟩]

/-- The LLVM plan of a registered LLVM output: the two modules `concrete build` writes
(`LLVMInput.bytesAt`) and `llvmSteps`. -/
def llvmPlan (p : Policy) (cwd : FilePath) {profile : Interfaces.Profile}
    (output : Interfaces.LLVMInput profile) : Except Refusal Plan := do
  sameTarget p profile
  return {
    roots := [("component.ll", output.bytesAt .component), ("launcher.ll", output.bytesAt .launcher)]
    steps := llvmSteps p cwd }

/-- The jobs of every LCB plan at `target`: assemble the body, lower the runtime input in process,
assemble the runtime, and link the two objects in order with the platform's pinned inputs. -/
def lcbSteps (p : Policy) (cwd : FilePath) (target : Backend.LCB.Target) : List Step := [
  ⟨.handoff .bodyAssembler, .process (p.assemble cwd "lcb_body.s" "lcb_body.o")⟩,
  ⟨.handoff .runtimeLowering, .lowerRuntime target "lcb_rt.ssa" "lcb_rt.s"⟩,
  ⟨.handoff .runtimeAssembler, .process (p.assemble cwd "lcb_rt.s" "lcb_rt.o")⟩,
  ⟨.handoff .linker, .process (p.link cwd #["lcb_body.o", "lcb_rt.o"] "lcb.exe")⟩]

private def lcbJobs (p : Policy) (cwd : FilePath) {profile : Interfaces.Profile}
    (output : Interfaces.LCBInput profile) (body : String) : Plan :=
  {
    roots := [("lcb_body.s", body.toUTF8), ("lcb_rt.ssa", output.runtimeInput)]
    steps := lcbSteps p cwd profile.backendTarget }

/-- Plan the native continuation using assembly already produced by the selected backend. -/
def lcbPlanSelected (p : Policy) (cwd : FilePath) {profile : Interfaces.Profile}
    (output : Interfaces.LCBInput profile)
    (body : {body : String // Backend.EmitLCB.assemble output = .ok body}) : Except Refusal Plan := do
  sameTarget p profile
  return lcbJobs p cwd output body.val

/-- Plan the LCB build of a registered output, including the in-process runtime lowering. -/
def lcbPlan (p : Policy) (cwd : FilePath) {profile : Interfaces.Profile}
    (output : Interfaces.LCBInput profile) : Except Refusal Plan := do
  sameTarget p profile
  let body ← (Backend.EmitLCB.assemble output).mapError Backend.LCB.assembleRefusal
  return lcbJobs p cwd output body

theorem lcbPlanSelected_eq (p : Policy) (cwd : FilePath) {profile : Interfaces.Profile}
    (output : Interfaces.LCBInput profile)
    (body : {body : String // Backend.EmitLCB.assemble output = .ok body}) :
    lcbPlanSelected p cwd output body = lcbPlan p cwd output := by
  simp [lcbPlanSelected, lcbPlan, body.property, Except.mapError, bind, Except.bind]

/-! ## Shape lemmas (owned here, used by `Concrete.Native.Handoff`) -/

theorem Step.inputs_process (role : Role) (job : Job) :
    (⟨role, .process job⟩ : Step).inputs = job.orderedInputs.toList := rfl

theorem Step.inputs_lower (role : Role) (target : Backend.LCB.Target) (input output : FilePath) :
    (⟨role, .lowerRuntime target input output⟩ : Step).inputs = [.local input] := rfl

theorem Step.outputs_process (role : Role) (job : Job) :
    (⟨role, .process job⟩ : Step).outputs = job.outputs.toList := rfl

theorem Step.outputs_lower (role : Role) (target : Backend.LCB.Target) (input output : FilePath) :
    (⟨role, .lowerRuntime target input output⟩ : Step).outputs = [output] := rfl

theorem Step.pin?_handoff (role : ToolRole) (action : Action) :
    (⟨.handoff role, action⟩ : Step).pin? =
      some ⟨role, (⟨.handoff role, action⟩ : Step).tool.1, (⟨.handoff role, action⟩ : Step).tool.2,
        (⟨.handoff role, action⟩ : Step).arguments⟩ := rfl

theorem Step.tool_lower (role : Role) (target : Backend.LCB.Target) (input output : FilePath) :
    (⟨role, .lowerRuntime target input output⟩ : Step).tool = ("lean-compiler-backend", lcbRevision) :=
  rfl

theorem Plan.pins_eq (plan : Plan) : plan.pins = plan.steps.filterMap Step.pin? := rfl

theorem Plan.profile_tools (plan : Plan) (profile : ImageTheorem.Profile) :
    (plan.profile profile).tools = plan.pins := rfl

theorem pinnedLCBRevision_eq : pinnedLCBRevision = some lcbRevision := rfl

/-- The plan of an LLVM output is the fixed three-job plan over the output's module bytes. -/
theorem llvmPlan_ok {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LLVMInput profile} {plan : Plan} (planned : llvmPlan p cwd output = .ok plan) :
    plan = {
      roots := [("component.ll", output.bytesAt .component), ("launcher.ll", output.bytesAt .launcher)]
      steps := [
        ⟨.handoff .llvmComponentObject, .process (p.compile cwd "component.ll" "component.o")⟩,
        ⟨.handoff .llvmLauncherObject, .process (p.compile cwd "launcher.ll" "launcher.o")⟩,
        ⟨.handoff .linker, .process (p.link cwd #["component.o", "launcher.o"] "llvm.exe")⟩] } := by
  simp only [llvmPlan, bind, Except.bind] at planned
  split at planned
  · cases planned
  · cases planned; rfl

/-- The plan of an LCB output is the fixed four-job plan over the body `EmitLCB.assemble` produces
from the output and the output's runtime input. -/
theorem lcbPlan_ok {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile} {plan : Plan} (planned : lcbPlan p cwd output = .ok plan) :
    ∃ body, Backend.EmitLCB.assemble output = .ok body ∧ plan = {
      roots := [("lcb_body.s", body.toUTF8), ("lcb_rt.ssa", output.runtimeInput)]
      steps := [
        ⟨.handoff .bodyAssembler, .process (p.assemble cwd "lcb_body.s" "lcb_body.o")⟩,
        ⟨.handoff .runtimeLowering, .lowerRuntime profile.backendTarget "lcb_rt.ssa" "lcb_rt.s"⟩,
        ⟨.handoff .runtimeAssembler, .process (p.assemble cwd "lcb_rt.s" "lcb_rt.o")⟩,
        ⟨.handoff .linker, .process (p.link cwd #["lcb_body.o", "lcb_rt.o"] "lcb.exe")⟩] } := by
  simp only [lcbPlan, bind, Except.bind, Except.mapError] at planned
  split at planned
  · cases planned
  · split at planned
    · cases planned
    · next body assembled =>
      split at assembled
      · cases assembled
      · next h => cases assembled; cases planned; exact ⟨_, h, rfl⟩

/-- **The LCB plan pins the LCB handoff roles, in order**: the body assembler, the runtime
lowering, the runtime assembler and the linker (the list `Certificate.lcbRoles` names). -/
theorem lcbPlan_roles {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile} {plan : Plan} (planned : lcbPlan p cwd output = .ok plan) :
    plan.pins.map (·.role) = [.bodyAssembler, .runtimeLowering, .runtimeAssembler, .linker] := by
  obtain ⟨_, _, rfl⟩ := lcbPlan_ok planned
  rfl

/-- A produced LLVM plan ends with the link of the full platform input sequence. -/
theorem llvmPlan_linkInputs {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LLVMInput profile} {plan : Plan} (planned : llvmPlan p cwd output = .ok plan) :
    plan.steps.getLast?.map Step.inputs =
      some (p.platform.orderedLinkInputs #["component.o", "launcher.o"]).toList := by
  rw [llvmPlan_ok planned]
  change some (p.link cwd #["component.o", "launcher.o"] "llvm.exe").orderedInputs.toList = _
  rw [p.link_orderedInputs]

/-- A produced LCB plan ends with the link of the full platform input sequence. -/
theorem lcbPlan_linkInputs {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile} {plan : Plan}
    (planned : lcbPlan p cwd output = .ok plan) :
    plan.steps.getLast?.map Step.inputs =
      some (p.platform.orderedLinkInputs #["lcb_body.o", "lcb_rt.o"]).toList := by
  obtain ⟨_, _, shape⟩ := lcbPlan_ok planned
  rw [shape]
  change some (p.link cwd #["lcb_body.o", "lcb_rt.o"] "lcb.exe").orderedInputs.toList = _
  rw [p.link_orderedInputs]

/-- Reusing the selected assembly preserves the final link's full platform input sequence. -/
theorem lcbPlanSelected_linkInputs {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile} {plan : Plan}
    {body : {body : String // Backend.EmitLCB.assemble output = .ok body}}
    (planned : lcbPlanSelected p cwd output body = .ok plan) :
    plan.steps.getLast?.map Step.inputs =
      some (p.platform.orderedLinkInputs #["lcb_body.o", "lcb_rt.o"]).toList := by
  rw [lcbPlanSelected_eq] at planned
  exact lcbPlan_linkInputs planned

end Concrete.Native
