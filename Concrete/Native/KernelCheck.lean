import Lean.Environment
import Concrete.Native.Verify

/-!
# Having the kernel check a declaration built by a command (R-0743, R-0754)

`concrete verify` states each check as a closed Boolean term over literals and has the Lean kernel add
the theorem `term = true`, proved by `rfl`, to the imported environment (`kernelCheck`). `kernelAdd`
adds a theorem with a given proof. Both report the cost, and tell a refusal from a declaration the
kernel did not decide within `kernelBudget` and `kernelRecDepth`.
-/

open Lean

namespace Concrete.Native.KernelCheck

open Concrete.Native.Verify

/-- The kernel budget of one declaration, in heartbeats (the kernel's deterministic
resource count, `maxHeartbeats` of `Environment.addDeclCore`). Measured on `tests/slice0/answer.con`
with its pin-only manifest on `x86_64-linux` (2026-12-14, round 5): the LLVM declaration took
219,275,229 heartbeats (28 s), the LCB declaration 271,677,386 (36 s), and the process peaked at
9.1 GB. The budget is about four times the larger. A declaration the kernel does not decide within
it leaves verification incomplete. -/
def kernelBudget : Nat := 1200000000

/-- The kernel's recursion limit for the declaration (the evidence controls check the same terms
at `maxRecDepth 100000`). -/
def kernelRecDepth : Nat := 100000

/-! ## Literals -/

def chunkExpr (c : Chunk) : Expr :=
  mkApp2 (mkConst ``Chunk.mk) (.lit (.natVal c.length)) (.lit (.natVal c.value))

def listExpr (type : Expr) : List Expr → Expr
  | [] => mkApp (mkConst ``List.nil [Level.zero]) type
  | e :: rest => mkApp3 (mkConst ``List.cons [Level.zero]) type e (listExpr type rest)

def blobExpr (b : Blob) : Expr :=
  mkApp (mkConst ``Blob.mk) (listExpr (mkConst ``Chunk) (b.chunks.map chunkExpr))

def optionExpr (type : Expr) : Option Expr → Expr
  | none => mkApp (mkConst ``Option.none [Level.zero]) type
  | some e => mkApp2 (mkConst ``Option.some [Level.zero]) type e

def targetExpr : Backend.LCB.Target → Expr
  | .x86_64Linux => mkConst ``Backend.LCB.Target.x86_64Linux
  | .aarch64Linux => mkConst ``Backend.LCB.Target.aarch64Linux
  | .aarch64Macos => mkConst ``Backend.LCB.Target.aarch64Macos

/-! ## The kernel check -/

/-- What a kernel check cost. -/
structure Cost where
  milliseconds : Nat
  heartbeats : Nat

def Cost.add (a b : Cost) : Cost := ⟨a.milliseconds + b.milliseconds, a.heartbeats + b.heartbeats⟩

/-- What the kernel did with a declaration: checked it, at a cost, giving the environment that holds
it; refused it; or did not decide it within its limits. -/
inductive KernelResult where
  | checked (cost : Cost) (env : Environment)
  | refused
  | undecided (reason : String)

/-- The proposition `term = true`. -/
def isTrue (term : Expr) : Expr :=
  mkApp3 (mkConst ``Eq [Level.one]) (mkConst ``Bool) term (mkConst ``Bool.true)

/-- Have the kernel add the theorem `name : type := proof`, within `kernelBudget`. -/
def kernelAdd (env : Environment) (name : Name) (type proof : Expr) : IO KernelResult := do
  let decl := Declaration.thmDecl { name, levelParams := [], type, value := proof }
  let start ← IO.monoMsNow
  let beats ← IO.getNumHeartbeats
  let result := env.addDeclCore kernelBudget.toUSize kernelRecDepth.toUSize decl none
  match result with
  | .ok next =>
    return .checked ⟨(← IO.monoMsNow) - start, (← IO.getNumHeartbeats) - beats⟩ next
  | .error .deterministicTimeout =>
    return .undecided s!"the kernel did not decide it within the budget of {kernelBudget} heartbeats"
  | .error .deepRecursion => return .undecided "the kernel exceeded its recursion limit"
  | .error .excessiveMemory => return .undecided "the kernel exceeded its memory limit"
  | .error .interrupted => return .undecided "the kernel was interrupted"
  | .error (.declTypeMismatch ..) => return .refused
  | .error _ => return .undecided "the kernel could not check the declaration in the imported environment"

/-- Have the kernel check `term = true` as a theorem: its proof `Eq.refl true` has that type only if
the term reduces to `true`, so a type mismatch is a refusal. -/
def kernelCheck (env : Environment) (name : Name) (term : Expr) : IO KernelResult :=
  kernelAdd env name (isTrue term) (mkApp2 (mkConst ``Eq.refl [Level.one]) (mkConst ``Bool) (mkConst ``Bool.true))

end Concrete.Native.KernelCheck
