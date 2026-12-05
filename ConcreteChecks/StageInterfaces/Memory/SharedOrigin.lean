import ConcreteChecks.KernelRefl
import Concrete.Memory.Lowering
import Concrete.Memory.ReferenceSSA
import Concrete.Validation.RegisterFormation
import Concrete.Interfaces.Contracts

/-! A plain add and a residual add sharing an origin each have their own SSA image. -/
namespace ConcreteChecks.SharedOrigin
open Concrete Concrete.Memory Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private abbrev language := sliceLanguage slice0
private abbrev low := sliceLoweringLanguage slice0
private abbrev profile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩
private abbrev u8 : EarlyTy := .scalar (.int .u8)
private abbrev base : MIR low profile := bindReturnControl slice0
private abbrev mainFn := base.entry
private abbrev p0 : Place EarlyTy u8 := ⟨⟨0⟩, []⟩
private abbrev p1 : Place EarlyTy u8 := ⟨⟨1⟩, []⟩
private def origin : Origin := base.functions[0].2.2.blocks[0].body[0].origin
private abbrev residual : OperationCheck := ⟨0, .overflow, .residual⟩

private abbrev vp0 : MemoryPlace EarlyTy u8 := ⟨p0, .virtual⟩
private abbrev vp1 : MemoryPlace EarlyTy u8 := ⟨p1, .virtual⟩

private def add1 (checks : List OperationCheck := []) : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) vp1 ()
    (.cons (.literal ⟨[1]⟩) (.cons (.literal ⟨[2]⟩) .nil)) checks []

private def add2 : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) vp0 ()
    (.cons (.copy vp1) (.cons (.copy vp1) .nil)) [residual] []

private def body (firstChecks : List OperationCheck) : List (LocatedOp (MemoryInst low)) :=
  [⟨origin, .beginLifetime p1.root⟩, ⟨origin, add1 firstChecks⟩,
   ⟨origin, .beginLifetime p0.root⟩, ⟨origin, add2⟩]

private def mBlock : MemoryBlock low :=
  ⟨⟨0⟩, [], body [], .ret (some ⟨u8, .copy vp0⟩), []⟩

private def mLocals : LocalTypes EarlyTy := [(⟨0⟩, u8), (⟨1⟩, u8)]

private def memory : Interfaces.Memory low profile :=
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, mLocals, ⟨⟨0⟩, #[mBlock]⟩)]
    storage := [(mainFn, [(⟨0⟩, .virtual), (⟨1⟩, .virtual)])], layouts := [(mainFn, [])] }


private def graph : SSAGraph low :=
  ⟨⟨3⟩, #[
    ⟨⟨3⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩,
    ⟨⟨0⟩, [], [
      .located origin (.op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) (ty := u8)
        (.reg ⟨0⟩) () (.cons (.literal ⟨[1]⟩) (.cons (.literal ⟨[2]⟩) .nil)) [] []),
      .located origin (.addWithOverflow .u8 (.reg ⟨1⟩) (.reg ⟨2⟩) (.value ⟨0⟩) (.value ⟨0⟩))],
      .branch (.value ⟨2⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨u8, .value ⟨1⟩⟩, ⟨u8, .value ⟨0⟩⟩]⟩, [origin, origin]⟩,
    ⟨⟨1⟩, [], [], .trap .overflow origin, []⟩,
    ⟨⟨2⟩, [⟨u8, ⟨3⟩⟩, ⟨u8, ⟨4⟩⟩], [], .ret (some ⟨u8, .value ⟨3⟩⟩), []⟩]⟩

private def ssa : Interfaces.SSA low profile :=
  ReferenceSSA.Register.candidate memory [(mainFn, [], graph)]

/-- The residual guard and the plain add occupy distinct positions even when their
source origins are identical. -/
theorem shared_origin_has_structural_output :
    ReferenceSSA.buildSSA memory = .ok ssa ∧ ssa.WF (language := language) ∧
    SSAStaticCheck.checkAdds memory ssa = true ∧
    (⟨mainFn, ⟨0⟩, .instruction 0⟩, origin) ∈ ssa.occurrences ∧
    (⟨mainFn, ⟨0⟩, .instruction 1⟩, origin) ∈ ssa.occurrences := by
  exact ⟨by kernel_rfl, (Concrete.SSA.checkHandoff_iff _).mp (by decide +kernel),
    by with_unfolding_all rfl, by decide +kernel, by decide +kernel⟩

/-- The residual guard is reserved before the earlier plain add at the same origin. -/
theorem shared_origin_certificate :
    (match ReferenceSSA.buildSSA memory with
    | .ok output => SSAStaticCheck.addPairs memory output
    | .error _ => none) =
      some [(⟨mainFn, ⟨0⟩, .instruction 3⟩, ⟨mainFn, ⟨0⟩, .instruction 1⟩),
        (⟨mainFn, ⟨0⟩, .instruction 1⟩, ⟨mainFn, ⟨0⟩, .instruction 0⟩)] := by
  decide +kernel

private def twoResidual : Interfaces.Memory low profile :=
  { memory with functions := [(mainFn, mLocals, ⟨⟨0⟩, #[{mBlock with
    body := body [residual]}]⟩)] }

private def bypassFirstGuard (output : Interfaces.SSA low profile) : Interfaces.SSA low profile :=
  { output with functions := List.map (fun (fn, locals, cfg) =>
      let blocks := cfg.blocks.map fun block =>
        if block.id == ⟨0⟩ then
          match block.ending with
          | .branch _ _ no => {block with ending := .jump no}
          | _ => block
        else block
      (fn, locals, {cfg with blocks})) output.functions }

/-- Two checked instructions remain in the output, but only one still guards its
residual source. The one guard cannot satisfy both same-origin occurrences. -/
theorem one_guard_cannot_cover_two_adds :
    (match ReferenceSSA.buildSSA twoResidual with
    | .ok output => SSAStaticCheck.checkAdds twoResidual output &&
        !SSAStaticCheck.checkAdds twoResidual (bypassFirstGuard output)
    | .error _ => false) = true := by
  decide +kernel

/-- Two distinct residual source positions with the same sole candidate cannot
satisfy the injective correspondence. -/
theorem residual_adds_match_requires_distinct_guards
    {core : CoreLanguage} {lang : LoweringLanguage core.operands.Ty} {p : Profile}
    {memory : Concrete.Interfaces.Memory lang p} {ssa : Concrete.Interfaces.SSA lang p}
    {first second guard : Occurrence} {op₁ op₂ : LocatedOp (MemoryInst lang)}
    (distinct : first ≠ second)
    (at₁ : memory.InstructionAt first op₁) (at₂ : memory.InstructionAt second op₂)
    (residual₁ : op₁.instruction.HasResidualAdd) (residual₂ : op₂.instruction.HasResidualAdd)
    (only₁ : ∀ dst, CheckedAddPair memory ssa first dst → dst = guard)
    (only₂ : ∀ dst, CheckedAddPair memory ssa second dst → dst = guard) :
    ¬ ResidualAddsMatch (language := core) memory ssa := by
  rintro ⟨pairs, sourceUnique, targetUnique, sound, covered, checked, plain⟩
  obtain ⟨dest₁, member₁, pair₁⟩ := covered first op₁ at₁ residual₁
  obtain ⟨dest₂, member₂, pair₂⟩ := covered second op₂ at₂ residual₂
  rw [only₁ _ pair₁] at member₁
  rw [only₂ _ pair₂] at member₂
  clear pair₁ pair₂
  have unique : (pairs.map Prod.snd).Nodup := targetUnique
  clear sourceUnique targetUnique sound covered checked plain
  induction pairs with
  | nil => cases member₁
  | cons head tail ih =>
    obtain ⟨absent, rest⟩ := List.nodup_cons.mp unique
    rcases List.mem_cons.mp member₁ with rfl | inTail₁
    · rcases List.mem_cons.mp member₂ with same | inTail₂
      · exact distinct (congrArg Prod.fst same.symm)
      · exact absent (List.mem_map.mpr ⟨_, inTail₂, rfl⟩)
    · rcases List.mem_cons.mp member₂ with rfl | inTail₂
      · exact absent (List.mem_map.mpr ⟨_, inTail₁, rfl⟩)
      · exact ih inTail₁ inTail₂ rest

private def soleGuardBlock : SSABlock low :=
  { (graph.blocks[1]'(by decide)) with body := (graph.blocks[1]'(by decide)).body.drop 1 }

private def soleGuardGraph : SSAGraph low :=
  { graph with blocks := #[soleGuardBlock, (graph.blocks[2]'(by decide)), (graph.blocks[3]'(by decide))] }

private def soleGuardSSA : Interfaces.SSA low profile :=
  ReferenceSSA.Register.candidate twoResidual [(mainFn, [], soleGuardGraph)]

private def residualBlock : MemoryBlock low := { mBlock with body := body [residual] }

private def sourceAt (index : Nat) : Occurrence := ⟨mainFn, ⟨0⟩, .instruction index⟩

private theorem soleGuardTarget {src dst : Occurrence}
    (paired : CheckedAddPair twoResidual soleGuardSSA src dst) :
    dst = sourceAt 0 := by
  obtain ⟨_, _, _, guard | existing⟩ := paired
  · obtain ⟨_, _, _, guarded⟩ := guard
    obtain ⟨locals, g, block, idx, _, _, _, _, _, _, _, stored, inGraph, id, slot, _, fetched, _⟩ := guarded
    have fn : dst.fn = mainFn := by
      have eq := List.mem_singleton.mp stored
      exact congrArg Prod.fst eq
    have graphEq : g = soleGuardGraph := congrArg (fun row => row.2.2) (List.mem_singleton.mp stored)
    subst g
    change block ∈ [soleGuardBlock, (graph.blocks[2]'(by decide)), (graph.blocks[3]'(by decide))] at inGraph
    rcases List.mem_cons.mp inGraph with rfl | other
    · have index : idx = 0 := by cases idx <;> first | rfl | cases fetched
      cases dst
      simp_all [sourceAt, soleGuardBlock, graph]
    · rcases List.mem_cons.mp other with rfl | last
      · cases idx <;> cases fetched
      · cases List.mem_singleton.mp last
        cases idx <;> cases fetched
  · obtain ⟨_, _, _, _, _, _, _, _, atOp, _, _⟩ := existing
    obtain ⟨_, g, block, idx, stored, inGraph, _, _, fetched⟩ := atOp
    have graphEq : g = (⟨⟨0⟩, #[residualBlock]⟩ : MemoryGraph low) :=
      congrArg (fun row => row.2.2) (List.mem_singleton.mp stored)
    subst g
    cases List.mem_singleton.mp inGraph
    have bound : idx < 4 := (List.getElem?_eq_some_iff.mp fetched).1
    have which : idx = 0 ∨ idx = 1 ∨ idx = 2 ∨ idx = 3 := by omega
    rcases which with rfl | rfl | rfl | rfl <;> cases fetched

private theorem soleGuardExists : soleGuardSSA.GuardAt (sourceAt 0) .u8 origin := by
  let trap := graph.blocks[2]'(by decide)
  let cont := graph.blocks[3]'(by decide)
  refine ⟨[], soleGuardGraph, soleGuardBlock, 0, ⟨1⟩, ⟨2⟩, .value ⟨0⟩, .value ⟨0⟩,
    ⟨⟨2⟩, [⟨u8, .value ⟨1⟩⟩, ⟨u8, .value ⟨0⟩⟩]⟩, cont, ⟨3⟩,
    List.mem_cons_self, List.mem_cons_self, rfl, rfl, rfl, rfl,
    by decide, rfl, ⟨⟨1⟩, []⟩, trap, rfl, rfl,
    List.mem_cons_of_mem _ List.mem_cons_self, rfl, rfl, rfl, rfl,
    List.mem_cons_of_mem _ (List.mem_cons_of_mem _ List.mem_cons_self),
    rfl, by decide, rfl, 0, rfl, rfl⟩

theorem one_guard_rejected_by_residual_adds_match :
    CheckedAddPair twoResidual soleGuardSSA (sourceAt 1) (sourceAt 0) ∧
    CheckedAddPair twoResidual soleGuardSSA (sourceAt 3) (sourceAt 0) ∧
    ¬ ResidualAddsMatch twoResidual soleGuardSSA := by
  have first : twoResidual.InstructionAt (sourceAt 1) ⟨origin, add1 [residual]⟩ :=
    ⟨_, _, residualBlock, 1, List.mem_cons_self, List.mem_cons_self, rfl, rfl, rfl⟩
  have second : twoResidual.InstructionAt (sourceAt 3) ⟨origin, add2⟩ :=
    ⟨_, _, residualBlock, 3, List.mem_cons_self, List.mem_cons_self, rfl, rfl, rfl⟩
  have check : ∃ c ∈ [residual], c.disposition = .residual ∧ c.trap = .overflow :=
    ⟨residual, List.mem_cons_self, rfl, rfl⟩
  refine ⟨⟨rfl, origin, .u8, .inl ⟨add1 [residual], first, ⟨vp1, _, _, .mk check⟩, soleGuardExists⟩⟩,
    ⟨rfl, origin, .u8, .inl ⟨add2, second, ⟨vp0, _, _, .mk check⟩, soleGuardExists⟩⟩, ?_⟩
  exact residual_adds_match_requires_distinct_guards (core := language) (by decide) first second
    ⟨residual, List.mem_cons_self, rfl, rfl⟩ ⟨residual, List.mem_cons_self, rfl, rfl⟩
    (fun _ => soleGuardTarget) (fun _ => soleGuardTarget)

end ConcreteChecks.SharedOrigin
