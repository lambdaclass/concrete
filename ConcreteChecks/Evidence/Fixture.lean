import Concrete.Evidence.Digest

/-!
# The fixture digest of the evidence controls (R-0743 step 7d.4)

The digest the evidence controls record where a value is the replay environment's or a format
fixture's rather than one the kernel computes: 32 copies of one byte. One definition, shared by every
control module that records one.
-/

namespace ConcreteChecks.Evidence

open Concrete.Evidence (Digest DigestDomain)

/-- A fixture digest: 32 copies of `b`. -/
def fixture (d : DigestDomain) (b : UInt8) : Digest d := ⟨⟨(List.replicate 32 b).toArray⟩, rfl⟩

end ConcreteChecks.Evidence
