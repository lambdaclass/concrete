import Concrete.Interfaces.Contracts

/-! # Memory representation checkpoints

The internal proof technique behind `lowerGraph`'s `LowersMemory` proof: a checkpoint
simulation whose related states are represented (`Memory.RepresentsCheckpoint`) and carry
equal effects. Until the 2026-12-06 reseal this was the last conjunct of the sealed
`LowersMemory` contract; the contract now states the static facts and the behavior
refinement only. The producers still prove `Memory.CheckpointRefinement`
(`Concrete.Memory.lowerGraph_checkpointRefinement`,
`Concrete.Memory.Validate.lowerMemory_checkpointRefinement`), and the reachable-state
corollaries (`Concrete.Memory.CheckpointRefinement.reachable_represents_resident`) consume it. -/

namespace Concrete.Interfaces

open ConcreteSpec.Core ConcreteSpec.StageInterface
open ConcreteSpec.Transition (Semantics Steps)

/-- Match representation checkpoints along target executions. The source
can choose a path that follows the target's allocation and control decisions.
A target step that takes no source steps strictly decreases the rank. -/
structure CheckpointSimulation {A B E O : Type} (s : Semantics A E) (t : Semantics B E)
    (sourceResult : A → s.State → O → Prop) (targetResult : B → t.State → O → Prop)
    (a : A) (b : B) where
  related : s.State → t.State → Prop
  rank : s.State → t.State → Nat
  targetInitial : ∀ q, t.initial b q → ∃ p, s.initial a p ∧ related p q
  targetAdvance : ∀ p q q', s.finite a p → t.finite b q → related p q → t.step b q q' →
    let atOld := fun x y => s.step a x y ∧ related y q
    (∃ before after, Steps atOld p before ∧ s.step a before after ∧ related after q') ∨
    (related p q' ∧ rank p q' < rank p q)
  targetFinish : ∀ p q o, s.finite a p → t.finite b q → related p q → targetResult b q o →
    ∃ p', Steps (fun x y => s.step a x y ∧ related y q) p p' ∧
      sourceResult a p' o ∧ s.trace a p' = t.trace b q

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

def Memory.RepresentsActivation (memory : Memory lang profile)
    (logical physical : MemoryFrame language.operands.Val) (bytes : Mem.Memory)
    (ranges : AList Hybrid.Place (Option Hybrid.Range) := []) : Prop :=
  memory.Represents ⟨logical.frame, logical.live, logical.virtualValues, logical.movedFields⟩
    ⟨physical, bytes, [], [], {}, 0, false⟩ ranges

def MemoryFrame.backingRanges (frame : MemoryFrame language.operands.Val) :
    AList Hybrid.Place (Option Hybrid.Range) :=
  List.map (fun (place, provenance) => (provenance, AList.lookup frame.materialized place)) frame.addressIds

private def addressIdsMatch (memory : Memory lang profile)
    (source target : MemoryFrame language.operands.Val) : Prop :=
  source.addressIds = target.addressIds ∧
  ∀ place id, (place, id) ∈ source.addressIds →
    place ∈ source.live ∧
    (memory.zeroRoot target.frame place = true ∨ (AList.lookup target.materialized place).isSome)

def Memory.RepresentsCheckpoint (memory : Memory lang profile)
    (source target : MemoryRegisters language profile) : Prop :=
  let ranges := target.toMemoryFrame.backingRanges ++
    target.callers.flatMap (·.caller.backingRanges)
  memory.RepresentsActivation source.toMemoryFrame target.toMemoryFrame target.bytes ranges ∧
  source.callers.length = target.callers.length ∧
  (∀ pair ∈ source.callers.zip target.callers,
    memory.RepresentsActivation pair.1.caller pair.2.caller target.bytes ranges ∧
      addressIdsMatch memory pair.1.caller pair.2.caller) ∧
  addressIdsMatch memory source.toMemoryFrame target.toMemoryFrame ∧
  (List.map Prod.fst ranges).Nodup ∧ source.nextAddressId = target.nextAddressId ∧
  source.ownership = target.ownership

/-- Every safe MIR run has a checkpoint simulation by the lowered Memory program whose
related finite states are represented and carry equal effects. -/
def Memory.CheckpointRefinement (mir : MIR lang profile) (memory : Memory lang profile) : Prop :=
  let source := MIR.Execution (language := language)
  let target := Memory.Execution (language := language)
  ProgramSafe source mir →
    ∃ sim : CheckpointSimulation source target source.result
        (Memory.MatchingResult (language := language)) mir memory,
      ∀ p q, source.finite mir p → target.finite memory q → sim.related p q →
        memory.RepresentsCheckpoint p q ∧ p.effects = q.effects

end Concrete.Interfaces

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh).
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryFrame.backingRanges.eq_1
