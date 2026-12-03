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
    ReferenceSSA.Register.checkAdds memory ssa = true ∧
    (⟨mainFn, ⟨0⟩, .instruction 0⟩, origin) ∈ ssa.occurrences ∧
    (⟨mainFn, ⟨0⟩, .instruction 1⟩, origin) ∈ ssa.occurrences := by
  exact ⟨by with_unfolding_all rfl, (Concrete.SSA.checkHandoff_iff _).mp (by decide +kernel),
    by with_unfolding_all rfl, by decide +kernel, by decide +kernel⟩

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
    | .ok output => ReferenceSSA.Register.checkAdds twoResidual output &&
        !ReferenceSSA.Register.checkAdds twoResidual (bypassFirstGuard output)
    | .error _ => false) = true := by
  with_unfolding_all rfl

end ConcreteChecks.SharedOrigin
