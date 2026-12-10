import Lean
import Concrete.Core.LowerMIR
import ConcreteChecks.StageInterfaces.D5Core

/-! # Core → MIR A/B spike: the validator arm's checker and its kernel replay

Step 9, part 1 of the reseal (docs/compiler/STAGE_INTERFACES.md, "Before the seal"). The protocol
and replay budget were fixed before this file was run.

`checkLowering` is the validator arm's checker. It reads a lowered module against the straight-line
program it came from: the module has the single-block shape `lowerProgram` produces, no mutable
locals, every instruction matches the Core row its origin names (`InstMatchesRow`, the relation
the current proof's simulation consumes), the instruction sites are distinct, and no Core binder is
mutable, so no MIR root retains a mutable binder through `retainedOwners` (the corrected owner
correspondence).
`walk_sound` proves that acceptance gives `InstMatchesRow` for every instruction, at distinct sites,
and `retainsMutableOwner_false` that the owner check gives no MIR root a mutable owner.

This is a measurement, not a validator arm on the registered route: no stage theorem is proved
from the checker, and nothing imports this file. It measures the two things the arm would add to
the current proof under the sealed contract, whose refusal predicate is `False`: the checker with
its soundness (the closure report at the end), and the kernel work each program's replay repeats.

The last `#eval` times the kernel's acceptance of `Eq.refl true` against the checker on the
producer's output (`validated`), at 8 and 64 generated rows in three pairs, then at 128. Each
kernel declaration evaluates the generator and `lowerProgram` as well. `producerOnly` times those
alone, so the checker's share is the difference. `walkOnly`, `ownerOnly` and `originsOnly` time
the instruction walk, the owner check and the origin list alone. Run from the repository root
inside `nix develop`:

    LEAN_NUM_THREADS=4 lake env lean scripts/proofs/core_mir_ab.lean
-/

-- The relation the current proof's row simulation consumes is private to its module; the spike
-- names it here so the checker's soundness concludes exactly that relation.
open Lean Elab Command in
#eval show CommandElabM Unit from do
  let hidden := Name.num `_private.Concrete.Core.LowerMIR 0 ++ `Concrete.Core.LowerMIR.InstMatchesRow
  let info ← getConstInfo hidden
  liftCoreM <| addDecl <| .defnDecl {
    name := `Concrete.Validation.CoreMIRSpike.InstMatchesRow, levelParams := info.levelParams,
    type := info.type, value := mkConst hidden (info.levelParams.map Level.param),
    hints := .abbrev, safety := .safe }

namespace Concrete.Validation.CoreMIRSpike

open ConcreteSpec ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Interfaces Concrete.Core.LowerMIR Lean

/-- The Slice 0 atom an early operand reads, when it is one. -/
def atomOf : EarlyOperand → Option Slice0.Atom
  | .literal (.int .u8 (.ofNat n)) => some (.lit n)
  | .copy x => some (.var x)
  | _ => none

theorem earlyOperand_of_atomOf {a : EarlyOperand} {l : Slice0.Atom} (h : atomOf a = some l) :
    a = earlyOperand l := by
  unfold atomOf at h
  split at h <;> cases h <;> rfl

/-- Operand identities compared at the early type. -/
def sameReads (a b : List (EarlyTy × OperandRead)) : Bool := decide (a = b)

/-- The instruction shape `InstMatchesRow` asks of the row at site `pos + k`. -/
def shapeOk {slice : Slice} (discharges : Discharges (sliceLanguage slice)) (pos k : Nat)
    (row : LocatedStraightBinding) : MIRInst (sliceLoweringLanguage slice) → Bool
  | @MIRInst.op _ _ opcode _ _ _ _ args checks addrs =>
    addrs.isEmpty &&
      ((match row.statement.expression with
        | .add .u8 a b =>
          match atomOf a, atomOf b with
          | some l, some r =>
            decide (opcode = .arithmetic (.plain .add)) &&
              sameReads args.identities (Args.cons (lowerAtom l) (Args.cons (lowerAtom r) .nil)).identities &&
              decide (checks = [addCheck discharges ⟨pos + k⟩])
          | _, _ => false
        | _ => false) ||
       (match row.statement.expression with
        | .constructEmpty d =>
          decide (d.module = earlyEntry.module) && decide (opcode = .named ⟨"constructEmpty"⟩) &&
            args.identities.isEmpty && checks.isEmpty
        | _ => false))
  | .call .. => false
  | _ => true

/-- One instruction against the row its origin names. -/
def instOk {slice : Slice} (discharges : Discharges (sliceLanguage slice)) (pos : Nat)
    (rows : List LocatedStraightBinding) (origins : List (SiteId × Origin))
    (inst : LocatedOp (MIRInst (sliceLoweringLanguage slice))) : Bool :=
  let k := inst.origin.operation.id - pos
  decide (pos ≤ inst.origin.operation.id) &&
    match rows[k]?, origins[k]? with
    | some row, some (site, orig) =>
      decide (site = ⟨pos + k⟩) && decide (inst.origin = orig) && decide (orig.operation = ⟨pos + k⟩) &&
        shapeOk discharges pos k row inst.instruction
    | _, _ => false

theorem instOk_sound {slice : Slice} {p : StraightProgram} {discharges : Discharges (sliceLanguage slice)}
    {pos : Nat} {rows : List LocatedStraightBinding} {origins : List (SiteId × Origin)}
    {inst : LocatedOp (MIRInst (sliceLoweringLanguage slice))}
    (ok : instOk discharges pos rows origins inst = true) :
    InstMatchesRow p discharges pos rows origins inst := by
  unfold instOk at ok
  simp only [Bool.and_eq_true, decide_eq_true_eq] at ok
  obtain ⟨le, rest⟩ := ok
  split at rest
  · rename_i row site orig hrow horig
    simp only [Bool.and_eq_true, decide_eq_true_eq] at rest
    obtain ⟨⟨⟨hsite, horigin⟩, hop⟩, hshape⟩ := rest
    have hk : rows[inst.origin.operation.id - pos]? = some row := hrow
    refine ⟨inst.origin.operation.id - pos, ?_, row, orig, hk, ?_, horigin, hop, ?_⟩
    · exact (List.getElem?_eq_some_iff.mp hk).1
    · rw [horig, hsite]
    · revert hshape
      generalize inst.instruction = instruction
      cases instruction with
      | @op opcode types ty dst op args checks addrs =>
        simp only [shapeOk, Bool.and_eq_true, Bool.or_eq_true, List.isEmpty_iff]
        rintro ⟨haddrs, hadd | hcons⟩
        · refine ⟨haddrs, .inl ?_⟩
          split at hadd
          · rename_i a b hexpr
            split at hadd
            · rename_i l r hl hr
              simp only [Bool.and_eq_true, decide_eq_true_eq, sameReads] at hadd
              obtain ⟨⟨hopc, hargs⟩, hchecks⟩ := hadd
              exact ⟨l, r, by rw [hexpr, earlyOperand_of_atomOf hl, earlyOperand_of_atomOf hr],
                hopc, hargs, hchecks⟩
            · cases hadd
          · cases hadd
        · refine ⟨haddrs, .inr ?_⟩
          split at hcons
          · rename_i d hexpr
            simp only [Bool.and_eq_true, decide_eq_true_eq, List.isEmpty_iff] at hcons
            obtain ⟨⟨⟨hmod, hopc⟩, hargs⟩, hchecks⟩ := hcons
            exact ⟨d.name, by rw [hexpr]; cases d; cases hmod; rfl, hopc, hargs, hchecks⟩
          · cases hcons
      | call => intro h; cases h
      | bind | assign | endLifetime | destructure => intro _; exact trivial
  · cases rest

/-- Walk the rows and the block's instructions in lockstep. An instruction located at the current
row's site is checked against that row; a row may lower to no instruction. Each step inspects one
row, so the walk is linear in the rows and instructions. -/
def walk {slice : Slice} (discharges : Discharges (sliceLanguage slice)) :
    List LocatedStraightBinding → List (SiteId × Origin) → Nat →
      List (LocatedOp (MIRInst (sliceLoweringLanguage slice))) → Bool
  | [], [], _, insts => insts.isEmpty
  | row :: rows, origin :: origins, pos, inst :: insts =>
    if inst.origin.operation.id = pos then
      instOk discharges pos (row :: rows) (origin :: origins) inst &&
        walk discharges rows origins (pos + 1) insts
    else walk discharges rows origins (pos + 1) (inst :: insts)
  | _ :: rows, _ :: origins, pos, [] => walk discharges rows origins (pos + 1) []
  | _, _, _, _ => false

private theorem instMatchesRow_cons {slice : Slice} {p : StraightProgram}
    {discharges : Discharges (sliceLanguage slice)} {pos : Nat}
    {row : LocatedStraightBinding} {rows : List LocatedStraightBinding}
    {origin : SiteId × Origin} {origins : List (SiteId × Origin)}
    {inst : LocatedOp (MIRInst (sliceLoweringLanguage slice))}
    (h : InstMatchesRow p discharges (pos + 1) rows origins inst) :
    InstMatchesRow p discharges pos (row :: rows) (origin :: origins) inst := by
  obtain ⟨k, hk, row', orig, hrow, horig, heq, hop, hinst⟩ := h
  refine ⟨k + 1, Nat.succ_lt_succ hk, row', orig, hrow, ?_, heq, ?_, ?_⟩
  · simpa [Nat.add_assoc, Nat.add_comm 1 k] using horig
  · simpa [Nat.add_assoc, Nat.add_comm 1 k] using hop
  · simpa [Nat.add_assoc, Nat.add_comm 1 k] using hinst

/-- An accepted walk matches every instruction to its row, at sites from `pos` on, all distinct. -/
theorem walk_sound {slice : Slice} {p : StraightProgram} {discharges : Discharges (sliceLanguage slice)} :
    ∀ {rows : List LocatedStraightBinding} {origins : List (SiteId × Origin)} {pos : Nat}
      {insts : List (LocatedOp (MIRInst (sliceLoweringLanguage slice)))},
      walk discharges rows origins pos insts = true →
      (∀ inst ∈ insts, InstMatchesRow p discharges pos rows origins inst ∧
        pos ≤ inst.origin.operation.id) ∧
      (insts.map fun inst => inst.origin.operation).Nodup
  | [], [], _, insts, ok => by
    simp only [walk, List.isEmpty_iff] at ok
    subst ok
    exact ⟨(fun _ h => nomatch h), List.nodup_nil⟩
  | row :: rows, origin :: origins, pos, inst :: insts, ok => by
    unfold walk at ok
    split at ok
    · rename_i here
      simp only [Bool.and_eq_true] at ok
      obtain ⟨tailMatch, tailNodup⟩ := walk_sound (p := p) ok.2
      refine ⟨?_, ?_⟩
      · intro i member
        rcases List.mem_cons.mp member with rfl | inTail
        · exact ⟨instOk_sound ok.1, Nat.le_of_eq here.symm⟩
        · obtain ⟨m, le⟩ := tailMatch i inTail
          exact ⟨instMatchesRow_cons m, Nat.le_of_succ_le le⟩
      · rw [List.map_cons, List.nodup_cons]
        refine ⟨?_, tailNodup⟩
        intro inMap
        obtain ⟨i, inTail, same⟩ := List.mem_map.mp inMap
        have le := (tailMatch i inTail).2
        rw [same, here] at le
        exact Nat.lt_irrefl _ le
    · obtain ⟨tailMatch, tailNodup⟩ := walk_sound (p := p) ok
      exact ⟨fun i member => let ⟨m, le⟩ := tailMatch i member;
        ⟨instMatchesRow_cons m, Nat.le_of_succ_le le⟩, tailNodup⟩
  | _ :: rows, _ :: origins, pos, [], _ => by
    exact ⟨(fun _ h => nomatch h), List.nodup_nil⟩
  | [], _ :: _, _, _, ok => by simp [walk] at ok
  | _ :: _, [], _, _, ok => by simp [walk] at ok

/-- When no Core binder is mutable, no MIR root retains a mutable owner, whatever the graph. The
checker reads the ownership table once instead of resolving each root's owners. -/
theorem retainsMutableOwner_false {slice : Slice} {core : CoreInput (sliceLanguage slice)}
    (immutable : core.machineProgram.ownership.all (fun (_, descriptor) => !descriptor.mutable) = true)
    (fn : FnId) (graph : MIRGraph (sliceLoweringLanguage slice)) (root : PlaceId) :
    retainsMutableOwner core fn graph root = false := by
  unfold retainsMutableOwner
  rw [List.any_eq_false]
  intro owner _
  unfold coreOwnerMutable
  cases found : AList.lookup core.machineProgram.ownership owner with
  | none => simp
  | some descriptor =>
    have member := ConcreteSpec.Core.AList.lookup_mem found
    have := List.all_eq_true.mp immutable _ member
    simpa using this

/-- The validator arm's checker on a lowered module. -/
def checkLowering {slice : Slice} {profile : Profile} (core : CoreInput (sliceLanguage slice))
    (p : StraightProgram) (discharges : Discharges (sliceLanguage slice))
    (mir : MIR (sliceLoweringLanguage slice) profile) : Bool :=
  decide (mir.entry = earlyEntry) && mir.mutableLocals.isEmpty &&
    match mir.functions with
    | [(fn, _locals, graph)] =>
      decide (fn = earlyEntry) && decide (graph.entry = ⟨0⟩) &&
        match graph.blocks.toList with
        | [block] =>
          decide (block.id = ⟨0⟩) && block.params.isEmpty &&
            walk discharges p.bindings p.bindingOrigins 0 block.body &&
            core.machineProgram.ownership.all (fun (_, descriptor) => !descriptor.mutable)
        | _ => false
    | _ => false

/-! ### Generated corpus and kernel replay -/

def benchSpan : Surface0.Span := ⟨0, 1, 1, 1, ⟨0⟩⟩

/-- Row `i` binds `x(i)`: the literal 1 at row 0, then `x(i-1) + 1`. Returns the last binder. -/
def benchRow (i : Nat) : LocatedStraightBinding :=
  let rhs : Slice0.Expr := if i = 0 then .atom (.lit 1) else .add (.var ⟨i - 1⟩) (.lit 1)
  { statement := .bind (.name ⟨i⟩) .u8 (.scalar rhs), operationSpan := benchSpan,
    declarationSpan := benchSpan, operandSpans := [benchSpan, benchSpan] }

def benchProgram (n : Nat) : StraightProgram :=
  ⟨[], (List.range n).map benchRow, .ret (.var ⟨n - 1⟩) benchSpan, benchSpan⟩

abbrev benchProfile : Profile := ⟨.lcb, .x86_64Linux, 8, 4096, 1000000⟩

def benchCore (n : Nat) : CoreInput (sliceLanguage sliceOne) :=
  CoreInput.ofPrepared ConcreteChecks.StageInterfaces.D5Core.fixtureProject (.one (benchProgram n)) rfl

def lowered (n : Nat) : Except StageFailure (MIR (sliceLoweringLanguage sliceOne) benchProfile) :=
  lowerProgram ConcreteChecks.StageInterfaces.D5Core.fixtureProject (benchProgram n) []

/-- The producer runs and the checker accepts its output. -/
def validated (n : Nat) : Bool :=
  match lowered n with
  | .ok mir => checkLowering (benchCore n) (benchProgram n) [] mir
  | .error _ => false

def walkOnly (n : Nat) : Bool :=
  match lowered n with
  | .ok mir => match mir.functions with
    | [(_, _, graph)] => match graph.blocks.toList with
      | [block] => walk [] (benchProgram n).bindings (benchProgram n).bindingOrigins 0 block.body
      | _ => false
    | _ => false
  | .error _ => false

def ownerOnly (n : Nat) : Bool :=
  (benchCore n).machineProgram.ownership.all (fun (_, descriptor) => !descriptor.mutable)

def originsOnly (n : Nat) : Bool :=
  (benchProgram n).bindingOrigins.length == n

/-- The producer alone (the generator and `lowerProgram`). -/
def producerOnly (n : Nat) : Bool :=
  match lowered n with
  | .ok mir => mir.functions.length == 1
  | .error _ => false

def kernelNanos (verdict : Lean.Expr) : Elab.Command.CommandElabM Nat := do
  let type := mkApp3 (mkConst ``Eq [.succ .zero]) (mkConst ``Bool) verdict (toExpr true)
  let value := mkApp2 (mkConst ``Eq.refl [.succ .zero]) (mkConst ``Bool) (toExpr true)
  let decl := Declaration.thmDecl {name := `coreMirBench, levelParams := [], type, value}
  let env ← getEnv
  let start ← IO.monoNanosNow
  match env.addDeclCore 0 100000 decl none with
  | .error _ => throwError "the kernel refused the replay declaration"
  | .ok _ => return (← IO.monoNanosNow) - start

def bench (n : Nat) : Elab.Command.CommandElabM Unit := do
  unless validated n do throwError "the checker refused the producer's output at {n} rows"
  let both ← kernelNanos (mkApp (mkConst ``validated) (toExpr n))
  let producer ← kernelNanos (mkApp (mkConst ``producerOnly) (toExpr n))
  let walkNs ← kernelNanos (mkApp (mkConst ``walkOnly) (toExpr n))
  let ownerNs ← kernelNanos (mkApp (mkConst ``ownerOnly) (toExpr n))
  let originNs ← kernelNanos (mkApp (mkConst ``originsOnly) (toExpr n))
  IO.println s!"rows={n} validated_ns={both} producer_ns={producer} checker_ns={both - producer} walk={walkNs} owner={ownerNs} origins={originNs}"

end Concrete.Validation.CoreMIRSpike

/-! ### Dependency-closure Lean lines -/

namespace Concrete.Validation.CoreMIRSpike

open Lean Elab Command

private def references (env : Environment) (name : Name) : Array Name :=
  match env.find? name with
  | none => #[]
  | some info =>
    let used := info.type.getUsedConstants ++ ((info.value? (allowOpaque := true)).map (·.getUsedConstants)).getD #[]
    match info with
    | .inductInfo inductive_ => used ++ inductive_.ctors.toArray
    | _ => used

private def moduleOf (env : Environment) (name : Name) : Name :=
  match env.getModuleIdxFor? name with
  | some index => env.header.moduleNames[index.toNat]!
  | none => `_spike

private def inRepository (module : Name) : Bool :=
  (`Concrete).isPrefixOf module || (`ConcreteSpec).isPrefixOf module || module == `_spike

/-- The constants reachable from `roots` through types, values and constructors. -/
def closure (env : Environment) (roots : List Name) : Std.HashSet Name := Id.run do
  let mut seen : Std.HashSet Name := Std.HashSet.ofList roots
  let mut queue := roots.toArray
  let mut index := 0
  while index < queue.size do
    let name := queue[index]!
    index := index + 1
    for next in references env name do
      unless seen.contains next do
        seen := seen.insert next
        queue := queue.push next
  return seen

/-- Source lines of the repository declarations in `names`, by module. A declaration range is
counted once, so auxiliary constants that share their parent's range add nothing. -/
def linesByModule (names : Std.HashSet Name) : CommandElabM (Std.HashMap Name Nat) := do
  let env ← getEnv
  let mut ranges : Std.HashSet (Name × Nat × Nat) := {}
  let mut lines : Std.HashMap Name Nat := {}
  for name in names do
    let module := moduleOf env name
    unless inRepository module do continue
    let some range ← liftCoreM (findDeclarationRanges? name) | continue
    let key := (module, range.range.pos.line, range.range.endPos.line)
    if ranges.contains key then continue
    ranges := ranges.insert key
    lines := lines.insert module (lines.getD module 0 + (range.range.endPos.line - range.range.pos.line + 1))
  return lines

def reportClosure (label : String) (names : Std.HashSet Name) : CommandElabM Unit := do
  let lines ← linesByModule names
  let total := lines.fold (fun sum _ count => sum + count) 0
  IO.println s!"{label}: {total} lines in {lines.size} repository modules"
  let sorted := lines.toArray.qsort (fun a b => a.2 > b.2)
  for (module, count) in sorted.toList.take 12 do
    IO.println s!"  {count} {module}"

end Concrete.Validation.CoreMIRSpike

open Concrete.Validation.CoreMIRSpike in
#eval show Lean.Elab.Command.CommandElabM Unit from do
  let env ← Lean.getEnv
  let current := closure env [``Concrete.Core.LowerMIR.lowerCore_sound, ``Concrete.Core.LowerMIR.lowerUnchecked_sound]
  reportClosure "current arm (lowerCore_sound, lowerUnchecked_sound)" current
  let checker := closure env [``checkLowering, ``walk_sound, ``retainsMutableOwner_false]
  let added := checker.fold (fun acc name => if current.contains name then acc else acc.insert name) ({} : Std.HashSet Lean.Name)
  reportClosure "validator checker and soundness, outside the current arm's closure" added

open Concrete.Validation.CoreMIRSpike in
#eval show Lean.Elab.Command.CommandElabM Unit from do
  for n in [8, 64, 8, 64, 8, 64, 128] do
    bench n
    (← IO.getStdout).flush
