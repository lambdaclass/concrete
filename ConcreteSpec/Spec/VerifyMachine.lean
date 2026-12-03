import ConcreteSpec.Spec.ConstructiveUInt64

/-! Closed word machine for checking LL(1) table certificates.
Indexed word reads/writes, comparisons, branches, and arithmetic are
instructions; program and proposal are data. -/

namespace ConcreteSpec.StageGrammar

/-- The verifier is a closed word machine. Indexed word reads/writes, comparisons,
branches and arithmetic are instructions. Program and proposal are data. -/
inductive VerifyInstruction where
  | constant (dst : Nat) (value : UInt64)
  | read (dst address : Nat)
  | write (address src : Nat)
  | add (dst left right : Nat)
  | mul (dst left right : Nat)
  | sub (dst left right : Nat)
  | ifEqual (left right yes no : Nat)
  | ifLess (left right yes no : Nat)
  | halt (accept : Bool)

structure VerifyState where
  pc : Nat
  memory : Array UInt64

def VerifyState.advance (s : VerifyState) : VerifyState := {s with pc := s.pc + 1}

def VerifyState.step (s : VerifyState) (instruction : VerifyInstruction) :
    Option (Except Bool VerifyState) := do
  let read := fun i => s.memory[i]?
  let write := fun dst word => do
    if dst < s.memory.size then
      some (.ok {s.advance with memory := s.memory.set! dst word})
    else none
  match instruction with
  | .constant dst word => write dst word
  | .read dst addr => write dst (← read (← read addr).toNat)
  | .write addr src => write (← read addr).toNat (← read src)
  | .add dst a b => write dst ((← read a) + (← read b))
  | .mul dst a b => write dst ((← read a) * (← read b))
  | .sub dst a b => write dst ((← read a) - (← read b))
  | .ifEqual a b yes no => return .ok {s with pc := if (← read a) == (← read b) then yes else no}
  | .ifLess a b yes no => return .ok {s with pc := if (← read a) < (← read b) then yes else no}
  | .halt accept => return .error accept

def verifyRun (program : Array VerifyInstruction) (s : VerifyState) : Nat → Nat × Option Bool
  | 0 => (0, none)
  | fuel + 1 =>
    match program[s.pc]?.bind s.step with
    | none => (1, none)
    | some (.error accept) => (1, some accept)
    | some (.ok next) =>
      let (steps, result) := verifyRun program next fuel
      (steps + 1, result)

end ConcreteSpec.StageGrammar

-- Realize equation lemmas here so importers share the definer’s realization.
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.VerifyState.advance.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.VerifyState.step.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.verifyRun.eq_1
