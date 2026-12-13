import Concrete.Artifact.Sha256
import Concrete.NativeImage.Census.X86_64

/-!
# The committed slice-0 corpus images

The inventory of the committed native images (`tests/golden/native_image/<target>/<name>.exe`) and
the SHA-256 rendering their goldens use, shared by the census check
(`scripts/checks/compiler/native_image_census.lean`) and the ISA-conformance check
(`scripts/checks/compiler/isa_conformance.lean`), which requires each image it runs to have the
digest the census golden records.
-/

namespace ConcreteChecks.NativeImage.Corpus

def imageRoot : System.FilePath := "tests/golden/native_image"

/-- The committed images of each target, in census column order: program, backend. -/
def images : List (String × String) :=
  [("answer", "lcb"), ("answer", "llvm"), ("trap", "lcb"), ("trap", "llvm")]

def imageName (program backend : String) : String := s!"{program}-{backend}"

/-- The image names, in census column order. -/
def imageNames : List String := images.map fun (p, b) => imageName p b

/-- Bytes as lowercase hexadecimal, two digits each. -/
def hexBytes (bs : List UInt8) : String :=
  String.join (bs.map fun b => Concrete.NativeImage.Census.X86_64.hex2 b.toNat)

/-- The SHA-256 of `b` in lowercase hexadecimal, as the census golden and the recordings write it
(`too-large` for an input `Sha256.hash` refuses). -/
def sha256 (b : ByteArray) : String :=
  match Concrete.Artifact.Sha256.hash b with
  | some d => hexBytes d.toList
  | none => "too-large"

end ConcreteChecks.NativeImage.Corpus
