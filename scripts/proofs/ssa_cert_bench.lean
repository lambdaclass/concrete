import Lean
import Concrete.Memory.ReferenceSSA
import Concrete.Profile
import Concrete.Memory.Lowering
import ConcreteChecks.SSARenaming.Fixtures
import ConcreteChecks.StageInterfaces.Memory.EntryReentrySource
import ConcreteChecks.StageInterfaces.D5Core

namespace Concrete.Validation.SSACertBench

open Lean ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Memory.SSARenamingCheck

private abbrev L := EarlyLowering slice0
private abbrev ty := EarlyTy.scalar (.int .u8)
private abbrev benchProfile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, Profile.defaultMaxSSAWork⟩

private def fixture (functions diamonds width : Nat) : Option (EarlyMem slice0 benchProfile) := do
  let base := Concrete.Memory.bindReturnControl slice0
  let (_, _, graph) ← base.functions[0]?
  let block ← graph.blocks[0]?
  let op ← block.body[0]?
  let origin := op.origin
  let second := {origin with operation := ⟨origin.operation.id + 1⟩}
  let entries := (List.range functions).map fun i =>
    let fn := if i == 0 then base.entry else {base.entry with name := ⟨s!"bench{i}"⟩}
    -- Distinct roots and blocks prevent conversion-cache reuse of identical function terms.
    let root := fun (slot : Nat) => (⟨i * (width + 2) + slot⟩ : PlaceId)
    let physical : MemoryPlace EarlyTy ty := ⟨⟨root width, []⟩, .materialized⟩
    let virtual := fun (slot : Nat) => (⟨⟨root slot, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
    let flag : MemoryPlace EarlyTy (.scalar .bool) := ⟨⟨root (width + 1), []⟩, .virtual⟩
    let branchAdd : MemoryInst L :=
      .addWithOverflow .u8 (virtual 0) flag (.copy (virtual 0)) (.literal ⟨[0]⟩)
    let init : List (LocatedOp (MemoryInst L)) := (List.range width).flatMap fun slot =>
      [⟨origin, .beginLifetime (root slot)⟩, ⟨origin, .bind (virtual slot) (.literal ⟨[0]⟩)⟩]
    let add : MemoryInst L := .op (opcode := .arithmetic (.plain .add)) (types := [ty, ty])
      (virtual 0) () (.cons (.copy physical) (.cons (.copy (virtual 0)) .nil))
      [⟨0, .overflow, .residual⟩] []
    let arm : List (LocatedOp (MemoryInst L)) :=
      (List.range width).map (fun root => ⟨second, .assign physical (.copy (virtual root))⟩) ++
        [⟨origin, add⟩]
    let blockId := fun (slot : Nat) => (⟨i * (3 * diamonds + 2) + slot⟩ : BlockId)
    let entry : EarlyMemBlock slice0 :=
      ⟨blockId 0, [], init ++ [⟨origin, .beginLifetime (root width)⟩, ⟨origin, .beginLifetime (root (width + 1))⟩], .jump ⟨blockId 1, []⟩, []⟩
    let cells : List (EarlyMemBlock slice0) := (List.range diamonds).flatMap fun i =>
      let head := i * 3 + 1
      [⟨blockId head, [], [⟨second, branchAdd⟩], .branch (.copy flag) ⟨blockId (head + 1), []⟩ ⟨blockId (head + 2), []⟩, []⟩,
       ⟨blockId (head + 1), [], arm, .jump ⟨blockId (head + 3), []⟩, []⟩,
       ⟨blockId (head + 2), [], arm, .jump ⟨blockId (head + 3), []⟩, []⟩]
    let last : EarlyMemBlock slice0 :=
      ⟨blockId (diamonds * 3 + 1), [], [], .ret (some ⟨ty, .copy (virtual 0)⟩), []⟩
    let graph : EarlyMemGraph slice0 := ⟨blockId 0, (entry :: cells ++ [last]).toArray⟩
    let locals : LocalTypes EarlyTy := (List.range (width + 1)).map (fun slot => (root slot, ty)) ++
      [(root (width + 1), .scalar .bool)]
    let classes := (List.range width).map (fun slot => (root slot, StorageClass.virtual)) ++
      [(root width, .materialized), (root (width + 1), .virtual)]
    (fn, locals, graph, classes, root)
  let memory : EarlyMem slice0 benchProfile := {base.logicalView with
    functions := entries.map fun (fn, locals, graph, _, _) => (fn, locals, graph)
    signatures := entries.map fun (fn, _, _, _, _) => (fn, ⟨[], some ty⟩)
    storage := entries.map fun (fn, _, _, classes, _) => (fn, classes)
    layouts := entries.map fun (fn, _, _, _, root) => (fn, [(root width, .scalar 1 1)])
    mutableLocals := entries.map fun (fn, _, _, _, root) => (fn, [root 0, root width, root (width + 1)]) }
  return memory


private def chainFixture (length : Nat) : Option (EarlyMem slice0 benchProfile) := do
  let memory ← fixture 1 0 1
  let (fn, locals, graph) ← memory.functions.head?
  let entry ← graph.blocks[0]?
  let last ← graph.blocks[1]?
  let middle : List (EarlyMemBlock slice0) := (List.range (length - 2)).map fun i =>
    ⟨⟨i + 1⟩, [], [], .jump ⟨⟨i + 2⟩, []⟩, []⟩
  return { memory with functions := [(fn, locals, { graph with
    blocks := (entry :: middle ++ [{ last with id := ⟨max 1 (length - 1)⟩ }]).toArray })] }

private def benchInput (family : String) (functions diamonds width : Nat) : Option (EarlyMem slice0 benchProfile) :=
  if family == "cfg" then chainFixture diamonds else fixture functions diamonds width

private def runBenchSSA :=
  let passes := { ConcreteChecks.StageInterfaces.D5Core.corePasses slice0 benchProfile with
    buildSSA := buildSSAWithWork }
  (registry passes).buildSSA.run

def accepted (family : String) (functions diamonds width : Nat) : Bool :=
  ((benchInput family functions diamonds width).map fun memory => (runBenchSSA memory).isOk).getD false

private def measure {profile : Profile} (label : String) (memory : EarlyMem slice0 profile)
    (produce : EarlyMem slice0 profile → Except StageFailure (EarlySSA slice0 profile × Nat))
    (verdict : Expr) (kernel : Bool) (maxTicks : Option Nat := none) : Elab.Command.CommandElabM Unit := do
  let start ← IO.monoNanosNow
  let .ok (ssa, _) := produce memory
    | throwError "registered SSA producer refused {label}"
  let compiled ← IO.monoNanosNow
  -- The registered edge hands on what this run left (`buildSSAWithWork_renaming`); it is rerun
  -- here only to time the checker separately from construction.
  let .ok (_, remaining) := checkProducerRenaming memory ssa
    | throwError "renaming checker refused {label}"
  let checked ← IO.monoNanosNow
  let spent := profile.maxSSAWork - remaining
  if let some limit := maxTicks then
    if spent > limit then
      throwError "{label}: checker used {spent} ticks (maximum {limit})"
  if !kernel then
    IO.println s!"{label},{spent},{compiled - start},{checked - compiled},"
    return
  let type := mkApp3 (mkConst ``Eq [.succ .zero]) (mkConst ``Bool) verdict (toExpr true)
  let value := mkApp2 (mkConst ``Eq.refl [.succ .zero]) (mkConst ``Bool) (toExpr true)
  let decl := Declaration.thmDecl {name := `benchCertificate, levelParams := [], type, value}
  let env ← getEnv
  let kernelStart ← IO.monoNanosNow
  match env.addDeclCore 0 100000 decl none with
  | .error _ => throwError "Lean kernel refused benchmark certificate for {label}"
  | .ok _ =>
    let finished ← IO.monoNanosNow
    IO.println s!"{label},{spent},{compiled - start},{checked - compiled},{finished - kernelStart}"

def bench (family : String) (functions diamonds width : Nat) (kernel : Bool)
    (maxTicks : Option Nat := none) : Elab.Command.CommandElabM Unit := do
  let some memory := benchInput family functions diamonds width
    | throwError "could not construct {family} benchmark memory"
  let verdict := mkApp4 (mkConst ``accepted) (toExpr family) (toExpr functions) (toExpr diamonds) (toExpr width)
  let size := if family == "cfg" then max 2 diamonds else diamonds
  measure s!"{family},{functions},{size},{width}" memory runBenchSSA verdict kernel maxTicks

open ConcreteChecks.SSARenaming StageInterfaceControls.EntryReentry in
private def registeredInput (fixture : String) : Option (EarlyMem slice0 profile) :=
  match fixture with
  | "destructure" => some destructureInput
  | "residual" => some residualInput
  | "edge" => some edgeInput
  | "entry-reentry" => some (workFixture profile.maxSSAWork)
  | _ => none

def registeredAccepted (fixture : String) : Bool :=
  ((registeredInput fixture).map fun memory =>
    (ConcreteChecks.SSARenaming.edge.run memory).isOk).getD false

def benchRegistered (fixture : String) (kernel : Bool) : Elab.Command.CommandElabM Unit := do
  let some memory := registeredInput fixture
    | throwError "unknown registered fixture {fixture}"
  measure s!"{fixture},,," memory ConcreteChecks.SSARenaming.edge.run
    (mkApp (mkConst ``registeredAccepted) (toExpr fixture)) kernel

end Concrete.Validation.SSACertBench
