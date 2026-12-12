import Concrete.Evidence.Schema

/-!
# The fixture digest and tool pins of the evidence controls (R-0743 step 7d.4)

The digest the evidence controls record where a value is the replay environment's or a format
fixture's rather than one the kernel computes: 32 copies of one byte. One definition, shared by every
control module that records one.

The tool pins they record: one pin for each handoff role of the backend's plan, in the plan's order
(`Certificate.lcbRoles`, `Certificate.llvmRoles`), each a fixture invocation with a fixture binary
digest. The production profile requires exactly these roles (`Certificate.ProductionProfile`).
-/

namespace ConcreteChecks.Evidence

open Concrete.Evidence (Digest DigestDomain)
open Concrete.Certificate (PinnedInvocation)

/-- A fixture digest: 32 copies of `b`. -/
def fixture (d : DigestDomain) (b : UInt8) : Digest d := ⟨⟨(List.replicate 32 b).toArray⟩, rfl⟩

/-- A fixture pin of `role`: the invocation of tool `tool` at revision `fixture` with no arguments,
pinned to the fixture binary digest `b`. -/
def pinOf (role : Concrete.ImageTheorem.ToolRole) (tool : String) (b : UInt8) : PinnedInvocation :=
  ⟨⟨role, tool, "fixture", []⟩, fixture .tool b⟩

/-- The LCB plan's pins: body assembly, runtime lowering, runtime assembly and link. -/
def lcbPins : List PinnedInvocation :=
  [pinOf .bodyAssembler "as" 8, pinOf .runtimeLowering "lcb" 9, pinOf .runtimeAssembler "as" 8,
   pinOf .linker "ld" 10]

/-- The LLVM plan's pins: component object, launcher object and link. -/
def llvmPins : List PinnedInvocation :=
  [pinOf .llvmComponentObject "clang" 11, pinOf .llvmLauncherObject "clang" 11, pinOf .linker "ld" 10]

end ConcreteChecks.Evidence
