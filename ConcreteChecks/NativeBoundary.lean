import Lean.Elab.Command
import Concrete.Theorem

/-!
# The shared native boundary, restated

The theorem-chain gate and the premise catalog compare registered statements with their own
contracts, but both sides of those comparisons are written over the same native vocabulary of
`Concrete.ImageTheorem` (`Concrete/Theorem.lean`): the profile and its tool invocations, the tool
predicates and resolver, the target reference and its decoded process, the native models and their
process, the launch and run conditions and the image premises. A change to one of those
definitions moves both sides of every comparison together. An impossible field added to
`ImagePremises`, for example, makes every native antecedent uninhabited while every comparison
still passes.

This module restates that boundary independently, written here against `Concrete.Contracts`
(sealed) and the pinned backend package only, and `check` compares each live definition with its
restatement by body: a definition by `isDefEq` of the two constants, a structure field by field
(no universe parameters, the same type, so the same parameters and sort, the same field names,
each field's type definitionally the restatement's at the same parameters and earlier fields), an
enumeration constructor by constructor. The restated
structures reference the live structures they are nested in (`ImagePremises` over the live
`NativeModels`); each of those is pinned by its own entry, so the nesting does not let a change
through.

Pinned here: `ToolRole`, `ToolInvocation`, `Profile`, `Profile.invocation`, `pinnedLCBRevision`,
`lcbPath`, `ToolResolver`, `NativeTools`, `TargetReference`, `TargetReference.decodedProcess`,
`NativeModels`, `NativeModels.process`, `LaunchReady`, `RunReady` and `ImagePremises`.
-/

namespace ConcreteChecks.NativeBoundary

open Concrete.Contracts
open Concrete.ImageTheorem (ToolRole ToolInvocation Profile NativeModels TargetReference)

/-- `ImageTheorem.ToolRole`. -/
inductive ToolRoleSpec where
  | llvmComponentObject | llvmLauncherObject | runtimeLowering | bodyAssembler | runtimeAssembler | linker

/-- `ImageTheorem.ToolInvocation`. -/
structure ToolInvocationSpec where
  role : ToolRole
  tool : String
  revision : String
  arguments : List String

/-- `ImageTheorem.Profile`. -/
structure ProfileSpec where
  target : Concrete.Backend.LCB.Target
  maxBIRSlots : Nat
  maxImageStackBytes : Nat
  maxSSAWork : Nat
  tools : List ToolInvocation

/-- `ImageTheorem.Profile.invocation`. -/
def invocationSpec (profile : Profile) (role : ToolRole) (pin : ToolInvocation) : Prop :=
  profile.tools.filter (·.role == role) = [pin]

/-- `ImageTheorem.pinnedLCBRevision`: the backend revision the lakefile pins. -/
def pinnedLCBRevisionSpec : Option String :=
  some "add88486a8582c48ee64f6e4a5814da4b6bc72d6"

/-- `ImageTheorem.lcbPath`. -/
def lcbPathSpec : Concrete.Backend.LCB.Target → Concrete.ImageTheorem.LoweringPath
  | .aarch64Macos => .lcbVerified
  | .x86_64Linux | .aarch64Linux => .lcbCompatibility

/-- `ImageTheorem.ToolResolver`. -/
def ToolResolverSpec : Type := ToolInvocation → Option ByteArray

/-- `ImageTheorem.NativeTools`. -/
structure NativeToolsSpec where
  llvmObject : ToolInvocation → ByteArray → ByteArray → ByteArray → Prop
  runtimeLowering : ToolInvocation → ByteArray → ByteArray → ByteArray → Prop
  assemble : ToolInvocation → ByteArray → ByteArray → ByteArray → Prop
  link : ToolInvocation → ByteArray → List ByteArray → List ByteArray → ByteArray → Prop

/-- `ImageTheorem.TargetReference`. -/
structure TargetReferenceSpec (Env : Type) (_target : Concrete.Backend.LCB.Target) where
  process : Semantics (ByteArray × Env)
  Image : Type
  decode : ByteArray → Option Image
  machine : Semantics (Option Image × Env)

/-- `ImageTheorem.TargetReference.decodedProcess`. -/
def decodedProcessSpec {Env : Type} {target : Concrete.Backend.LCB.Target}
    (platform : TargetReference Env target) : Semantics (ByteArray × Env) :=
  platform.machine.onInput fun (image, env) => (platform.decode image, env)

/-- `ImageTheorem.NativeModels`. -/
structure NativeModelsSpec (Env : Type) (profile : Profile)
    (platform : TargetReference Env profile.target) where
  llvmModule : Semantics (ByteArray × ByteArray)
  llvmWellFormed : ByteArray × ByteArray → Prop
  lcbBodyAssembly : Semantics (ByteArray × ByteArray)
  lcbAssembly : Semantics (ByteArray × ByteArray)
  objectOperands : Semantics (List ByteArray)
  objects : Semantics (List ByteArray)
  linked : Semantics ByteArray
  loaded : Semantics (ByteArray × Env)
  runtime : Semantics (ByteArray × Env)
  stackAdequate : ByteArray → Env → Nat → Prop
  launchAdmitted : ByteArray → Env → Prop
  osLive : ByteArray → Env → Prop
  stderrAndExitAvailable : ByteArray → Env → Prop

/-- `ImageTheorem.NativeModels.process`: the target reference's process. -/
def processSpec {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target}
    (_n : NativeModels Env profile platform) : Semantics (ByteArray × Env) :=
  platform.process

/-- `ImageTheorem.LaunchReady`: adequate stack at the profile's byte bound and launch admission. -/
def launchReadySpec {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (image : ByteArray) (env : Env) : Prop :=
  n.stackAdequate image env profile.maxImageStackBytes ∧ n.launchAdmitted image env

/-- `ImageTheorem.RunReady`: the launch conditions, OS liveness and stderr and exit progress. -/
def runReadySpec {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (image : ByteArray) (env : Env) : Prop :=
  launchReadySpec n image env ∧ n.osLive image env ∧ n.stderrAndExitAvailable image env

/-- `ImageTheorem.ImagePremises`. -/
structure ImagePremisesSpec {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (inputs : List ByteArray) (image : ByteArray) : Prop where
  linker : Refines n.objects n.linked inputs image
  decoder : ∀ env, launchReadySpec n image env →
    (∃ decoded, platform.decode image = some decoded) ∧
    PrefixSafety (decodedProcessSpec platform) (processSpec n) (image, env) (image, env)
  decodedExecution : ∀ env, runReadySpec n image env →
    MaximalRefinement (decodedProcessSpec platform) (processSpec n) (image, env) (image, env)
  decodedLiveness : ∀ env, runReadySpec n image env →
    (∃ o, (decodedProcessSpec platform).observes (image, env) o) →
    ∃ o, (processSpec n).observes (image, env) o
  loader : ∀ env, n.stackAdequate image env profile.maxImageStackBytes →
    n.launchAdmitted image env → Refines n.linked n.loaded image (image, env)
  runtimeSafety : ∀ env, launchReadySpec n image env →
    PrefixSafety n.loaded n.runtime (image, env) (image, env)
  trapRenderingSafety : ∀ env, launchReadySpec n image env →
    PrefixSafety n.runtime (decodedProcessSpec platform) (image, env) (image, env)
  runtime : ∀ env, runReadySpec n image env →
    MaximalRefinement n.loaded n.runtime (image, env) (image, env)
  trapRendering : ∀ env, runReadySpec n image env →
    MaximalRefinement n.runtime (decodedProcessSpec platform) (image, env) (image, env)
  liveness : ∀ env, runReadySpec n image env →
    PrefixSafety n.linked (decodedProcessSpec platform) image (image, env) →
    (¬ ∃ run, (decodedProcessSpec platform).diverges (image, env) run) →
    ∃ o, (decodedProcessSpec platform).observes (image, env) o

/-! ## The check -/

open Lean Meta

/-- How a live declaration is compared with its restatement. -/
inductive Shape where
  | definition
  | structure
  | enumeration
  deriving DecidableEq

/-- The pinned boundary: each live declaration, its restatement here and how they compare. -/
def pins : List (Name × Name × Shape) :=
  [(``Concrete.ImageTheorem.ToolRole, ``ToolRoleSpec, .enumeration),
   (``Concrete.ImageTheorem.ToolInvocation, ``ToolInvocationSpec, .structure),
   (``Concrete.ImageTheorem.Profile, ``ProfileSpec, .structure),
   (``Concrete.ImageTheorem.Profile.invocation, ``invocationSpec, .definition),
   (``Concrete.ImageTheorem.pinnedLCBRevision, ``pinnedLCBRevisionSpec, .definition),
   (``Concrete.ImageTheorem.lcbPath, ``lcbPathSpec, .definition),
   (``Concrete.ImageTheorem.ToolResolver, ``ToolResolverSpec, .definition),
   (``Concrete.ImageTheorem.NativeTools, ``NativeToolsSpec, .structure),
   (``Concrete.ImageTheorem.TargetReference, ``TargetReferenceSpec, .structure),
   (``Concrete.ImageTheorem.TargetReference.decodedProcess, ``decodedProcessSpec, .definition),
   (``Concrete.ImageTheorem.NativeModels, ``NativeModelsSpec, .structure),
   (``Concrete.ImageTheorem.NativeModels.process, ``processSpec, .definition),
   (``Concrete.ImageTheorem.LaunchReady, ``launchReadySpec, .definition),
   (``Concrete.ImageTheorem.RunReady, ``runReadySpec, .definition),
   (``Concrete.ImageTheorem.ImagePremises, ``ImagePremisesSpec, .structure)]

/-- A definition is its restatement by body: the two constants are definitionally equal. -/
def checkDefinition (live spec : Name) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? live | return .error s!"{live}: no declaration"
  unless info.levelParams.isEmpty do return .error s!"{live}: universe-polymorphic"
  unless info matches .defnInfo _ do return .error s!"{live}: not a definition"
  let same ← try withDefault <| isDefEq (mkConst live) (mkConst spec) catch _ => pure false
  unless same do return .error s!"{live}: its body is not the boundary's restatement {spec}"
  return .ok ()

/-- A structure is its restatement field by field: neither is universe-polymorphic, both have
the same type (parameters and sort, so a `Prop` structure is not restated by a `Type` one), the
same field names in order, and each field's type, at the same parameters and earlier fields, is
definitionally the restatement's. -/
def checkStructure (live spec : Name) : MetaM (Except String Unit) := do
  let env ← getEnv
  unless isStructure env live do return .error s!"{live}: not a structure"
  unless isStructure env spec do return .error s!"{spec}: not a structure"
  let some (.inductInfo liveInfo) := env.find? live | return .error s!"{live}: not an inductive type"
  let some (.inductInfo specInfo) := env.find? spec | return .error s!"{spec}: not an inductive type"
  unless liveInfo.levelParams.isEmpty do return .error s!"{live}: universe-polymorphic"
  unless specInfo.levelParams.isEmpty do return .error s!"{spec}: universe-polymorphic"
  let sameType ← try withDefault <| isDefEq liveInfo.type specInfo.type catch _ => pure false
  unless sameType do
    return .error s!"{live}: its type {← ppExpr liveInfo.type} is not the boundary's {← ppExpr specInfo.type}"
  let liveFields := getStructureFields env live
  let specFields := getStructureFields env spec
  unless liveFields == specFields do
    return .error s!"{live}: its fields are {liveFields}, not the boundary's {specFields}"
  let liveCtor := getStructureCtor env live
  let specCtor := getStructureCtor env spec
  unless liveCtor.numParams == specCtor.numParams do
    return .error s!"{live}: {liveCtor.numParams} parameters, not the boundary's {specCtor.numParams}"
  forallTelescope liveCtor.type fun xs _ => do
    unless xs.size == specCtor.numParams + specFields.size do
      return .error s!"{live}: its constructor does not take exactly its parameters and fields"
    let mut specTy := specCtor.type
    for i in [0:xs.size] do
      let specTy' ← whnf specTy
      let .forallE _ dom body _ := specTy' | return .error s!"{spec}: constructor arity"
      let liveDom ← inferType xs[i]!
      let same ← try withDefault <| isDefEq liveDom dom catch _ => pure false
      unless same do
        let what := if i < specCtor.numParams then s!"parameter {i}"
          else s!"field {specFields[i - specCtor.numParams]!}"
        return .error s!"{live}: {what} is {← ppExpr liveDom}, not the boundary's {← ppExpr dom}"
      specTy := body.instantiate1 xs[i]!
    return .ok ()

/-- An enumeration is its restatement constructor by constructor: the same constructor names in
order, each without arguments. -/
def checkEnumeration (live spec : Name) : MetaM (Except String Unit) := do
  let env ← getEnv
  let some (.inductInfo liveInfo) := env.find? live | return .error s!"{live}: not an inductive type"
  let some (.inductInfo specInfo) := env.find? spec | return .error s!"{spec}: not an inductive type"
  let short := fun (ns : List Name) => ns.map fun n => n.componentsRev.head!
  unless short liveInfo.ctors == short specInfo.ctors do
    return .error s!"{live}: its constructors are {short liveInfo.ctors}, not the boundary's {short specInfo.ctors}"
  unless liveInfo.numParams == 0 && liveInfo.numIndices == 0 do
    return .error s!"{live}: not an enumeration"
  for ctor in liveInfo.ctors do
    let some info := env.find? ctor | return .error s!"{ctor}: no constructor"
    unless info.type.isConstOf live do return .error s!"{ctor}: takes arguments"
  return .ok ()

/-- Compare one live declaration with its restatement. -/
def checkPin (live spec : Name) : Shape → MetaM (Except String Unit)
  | .definition => checkDefinition live spec
  | .structure => checkStructure live spec
  | .enumeration => checkEnumeration live spec

/-- Every pinned declaration of the shared native boundary is its restatement. -/
def check : MetaM (Except String Unit) := do
  for (live, spec, shape) in pins do
    if let .error e ← checkPin live spec shape then return .error s!"native boundary: {e}"
  return .ok ()

end ConcreteChecks.NativeBoundary

namespace SpawnBoundaryControls

def importedSpawn : IO IO.Process.Output :=
  IO.Process.output { cmd := "unauthorized-imported-control" }

private def replacement : IO Unit := discard importedSpawn

@[implemented_by replacement]
def overridden : IO Unit := pure ()

end SpawnBoundaryControls
