import Concrete.Evidence.Schema
import Concrete.Evidence.Tree
import Concrete.Native.Plan

/-!
# The fixture digest and tool pins of the evidence controls (R-0743 step 7d.4)

The digest the evidence controls record where a value is the replay environment's or a format
fixture's rather than one the kernel computes: 32 copies of one byte. One definition, shared by every
control module that records one.

The tool pins they record are the plan producer's: the invocations of each handoff job of the
backend's plan (`Native.lcbSteps`, `Native.llvmSteps`, the jobs `concrete build` plans, through
`Native.Plan.pins`), for a fixture native tool policy of the target (`policyFor`), each with a
fixture binary digest (the tools themselves are not in the controls). Their roles are the plan's
handoff roles in order, which the production profile requires (`Certificate.ProductionProfile`).

`swap` rewrites a subtree of a record's tree: how a control writes a record in an earlier format's shape.
`kernelTagged` changes only the evidence tag of a refusal certificate.
-/

namespace ConcreteChecks.Evidence

open Concrete.Evidence (Digest DigestDomain Wire.Tree)
open Concrete.Certificate (PinnedInvocation RefusalCertificate)
open Concrete.NativePolicy

/-- A fixture digest: 32 copies of `b`. -/
def fixture (d : DigestDomain) (b : UInt8) : Digest d := ⟨⟨(List.replicate 32 b).toArray⟩, rfl⟩

/-- A fixture policy file at `path` under the fixture store root. -/
def fixtureFile (path : String) : Identity :=
  ⟨s!"/nix/store/fixture/{path}", s!"/nix/store/fixture/{path}", String.ofList (List.replicate 64 '0')⟩

/-- A fixture policy tool at `path`. -/
def fixtureTool (path : String) : Tool := ⟨fixtureFile path, "fixture"⟩

/-- The fixture native tool policy of `target`: the platform `concrete build` links for it (musl on
`x86_64-linux`, the freestanding profile on `aarch64-linux`, the SDK on `aarch64-macos`), with
fixture tools and files. -/
def policyFor : Concrete.Backend.LCB.Target → Policy
  | .x86_64Linux => ⟨fixtureTool "bin/clang", fixtureTool "bin/ld.lld", fixtureTool "bin/llvm-objdump",
      "/nix/store/fixture", .x86Linux ⟨fixtureTool "bin/llvm-readelf", fixtureFile "lib/crt1.o",
        fixtureFile "lib/crti.o", fixtureFile "lib/crtn.o", fixtureFile "lib/libc.a"⟩, #[], {}⟩
  | .aarch64Linux => ⟨fixtureTool "bin/clang", fixtureTool "bin/ld.lld", fixtureTool "bin/llvm-objdump",
      "/nix/store/fixture", .armLinuxFreestanding ⟨fixtureTool "bin/llvm-readelf",
        fixtureFile "lib/entry.o"⟩, #[], {}⟩
  | .aarch64Macos => ⟨fixtureTool "bin/clang", fixtureTool "bin/ld64.lld", fixtureTool "bin/llvm-objdump",
      "/nix/store/fixture", .armDarwin ⟨fixtureFile "bin/env", fixtureFile "usr/lib/libSystem.tbd", #[]⟩,
      #[], {}⟩

/-- The pins of a plan's handoff jobs (`Plan.pins`), each with the fixture binary digest of its tool:
`9` for the in-process runtime lowering, `8` for every policy tool. -/
def pinsOf (steps : List Concrete.Native.Step) : List PinnedInvocation :=
  (Concrete.Native.Plan.mk [] steps).pins.map fun invocation =>
    ⟨invocation, fixture .tool (if invocation.role = .runtimeLowering then 9 else 8)⟩

/-- The LCB plan's pins at `target` (`Native.lcbSteps`): body assembly, runtime lowering, runtime
assembly and link. -/
def lcbPins (target : Concrete.Backend.LCB.Target) : List PinnedInvocation :=
  pinsOf (Concrete.Native.lcbSteps (policyFor target) "." target)

/-- The LLVM plan's pins at `target` (`Native.llvmSteps`): component object, launcher object and
link. -/
def llvmPins (target : Concrete.Backend.LCB.Target) : List PinnedInvocation :=
  pinsOf (Concrete.Native.llvmSteps (policyFor target) ".")

/-- The refusal certificate `c` with its compiler-checked evidence marked `kernelChecked`, with the same
digest, and nothing else changed. -/
def kernelTagged (c : RefusalCertificate) : RefusalCertificate :=
  { c with evidenceGraph := c.evidenceGraph.map fun n =>
      { n with evidence := match n.evidence with | .compilerChecked d => .kernelChecked d | e => e } }

mutual
/-- `t` with every subtree written as `old` replaced by `new`. -/
def swap (old new : Wire.Tree) : Wire.Tree → Wire.Tree
  | .node tag children =>
    if (Wire.Tree.node tag children).encode == old.encode then new else .node tag (swapAll old new children)
  | t => if t.encode == old.encode then new else t
def swapAll (old new : Wire.Tree) : List Wire.Tree → List Wire.Tree
  | [] => []
  | t :: ts => swap old new t :: swapAll old new ts
end

end ConcreteChecks.Evidence
