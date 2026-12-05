import ConcreteChecks.KernelRefl
import ConcreteChecks.StageInterfaces.Memory.EntryReentry
import Concrete.Memory.ReferenceSSAValidation

namespace StageInterfaceControls.ConsumedCarryStop

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA
open StageInterfaceControls.EntryReentry (base origin)

private abbrev L := sliceLanguage slice0
private abbrev low := EarlyLowering slice0
private abbrev P : Profile := ⟨.llvm, .x86_64Linux, 32, 4096, 1000000⟩
private abbrev u8 := EarlyTy.scalar (.int .u8)
private def decl : DeclId := ⟨base.entry.module, ⟨"Token"⟩⟩
private abbrev token := EarlyTy.nominal decl
private def holder (storage : StorageClass) : MemoryPlace EarlyTy token := ⟨⟨⟨0⟩, []⟩, storage⟩
private def sum : MemoryPlace EarlyTy u8 := ⟨⟨⟨1⟩, []⟩, .virtual⟩
private def unit : MemoryPlace EarlyTy (.scalar .unit) := ⟨⟨⟨2⟩, []⟩, .virtual⟩

private def makeToken (storage : StorageClass) : MemoryInst low :=
  .op (opcode := .named ⟨"constructEmpty"⟩) (types := []) (holder storage) () .nil [] []

private def takeToken (storage : StorageClass) : MemoryInst low :=
  .op (opcode := .named ⟨"destructureEmpty"⟩) unit ()
    (.cons (.move (holder storage)) .nil) [] []

private def checkedSum : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) sum ()
    (.cons (.literal ⟨[20]⟩) (.cons (.literal ⟨[22]⟩) .nil)) [⟨0, .overflow, .residual⟩] []

private def inputWith (storage : StorageClass) (retain : Bool) : EarlyMem slice0 P :=
  let consume := [⟨origin, .beginLifetime ⟨2⟩⟩, ⟨origin, takeToken storage⟩, ⟨origin, .endLifetime ⟨2⟩⟩]
  let checked := [⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, checkedSum⟩]
  let body : EarlyMemBlock slice0 :=
    ⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, makeToken storage⟩] ++
      (if retain then checked ++ consume else consume ++ checked), .trap .abort origin, []⟩
  {project := base.project, entry := base.entry, signatures := [(base.entry, ⟨[], some u8⟩)],
   functions := [(base.entry, [(⟨0⟩, token), (⟨1⟩, u8), (⟨2⟩, .scalar .unit)], ⟨⟨0⟩, #[body]⟩)],
   storage := [(base.entry, [(⟨0⟩, storage), (⟨1⟩, .virtual), (⟨2⟩, .virtual)])],
   layouts := [(base.entry, if storage == .materialized then [(⟨0⟩, .scalar 0 1)] else [])],
   declarations := [(decl, ⟨decl.name, false, []⟩)]}

private abbrev input := inputWith .materialized false
private abbrev retainedInput := inputWith .virtual true

private def passes : Passes slice0 P :=
  {ConcreteChecks.StageInterfaces.D5Core.corePasses slice0 P with
    buildSSA := buildSSA, buildBIR := Concrete.BIR.Build.build}

private abbrev route := registry passes

private def lowered := Register.lowerFunctions input.storage input.functions

private theorem loweredOk : lowered.toOption.isSome = true := by decide +kernel

private def ssa := Register.candidate input (lowered.toOption.get loweredOk)

private def guardArguments (out : Register.EarlySSA slice0 P) : List (List EarlyTy) :=
  out.functions.flatMap fun (_, _, graph) =>
    graph.blocks.toList.filterMap fun block =>
      match block.ending with
      | .branch _ _ cont => some (cont.arguments.map Sigma.fst)
      | _ => none

private def moveLoadRegisters (out : Register.EarlySSA slice0 P) : List Nat :=
  out.functions.flatMap fun (_, _, graph) =>
    graph.blocks.toList.flatMap fun block =>
      block.body.filterMap fun op =>
        match op with
        | .synthetic _ (.load .move reg _) => some reg.id
        | _ => none

set_option maxRecDepth 8000 in
set_option maxHeartbeats 4000000 in
/-- The stored token is moved through a temporary before checked addition.
The guard passes only the Copy result onward. -/
theorem consumedBeforeGuard :
    route.buildSSA.inputInvariant input ∧
    route.buildSSA.run input = .ok ssa ∧
    moveLoadRegisters ssa = [0] ∧ guardArguments ssa = [[u8]] ∧
    (route.buildBIR.run ssa).isOk = true := by
  letI := L.typeDecidableEq
  have built : route.buildSSA.run input = .ok ssa := by
    change buildSSA input = .ok ssa
    exact buildSSA_eq_candidate (except_eq_ok_get lowered loweredOk) (by kernel_rfl)
  exact ⟨(Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel),
    built, by kernel_rfl, by kernel_rfl, by kernel_rfl⟩

set_option maxRecDepth 8000 in
set_option maxHeartbeats 4000000 in
/-- The former promotion domain carried the virtual token through the guard.
The registered admission now rejects this same input before lowering. -/
theorem retainedTokenRefused :
    route.buildSSA.run retainedInput = .error promotionRefusal ∧
    (buildSSAImage retainedInput).toOption.map guardArguments = some [[u8, token]] := by
  exact ⟨by kernel_rfl, by kernel_rfl⟩

end StageInterfaceControls.ConsumedCarryStop
