import Concrete.Backend.LLVMMachine
import Concrete.Backend.LLVMText
import Concrete.Backend.ValidateEmit
import Concrete.Backend.NoExhaustion
import Concrete.NativeImage.Arm64Process

/-!
# The emitted LLVM bytes determine a BIR's behaviors

`behaviors_of_bytes`: two safe, well-formed BIRs, the first within the trap capacity, whose emitted
module pairs are the same bytes have the same behaviors (`Behaves`): the same results with the same
traces, the same divergences, and neither goes wrong. The emitter forgets a BIR's signedness, block ids and
origins, so equal bytes do not give equal BIRs; the theorem says that nothing observable is lost.

The proof has three parts. The bytes determine the two item lists (`packageBytes_items`, from
`LLVMText.render_injective`). A safe BIR's execution is the run of `LLVMMachine` on its component's
items, step for steps (`Rel.step`), and a result is read off the returned word and the launcher's
diagnostic lines (`Shows`). The machine is deterministic, so equal items halt on equal words or on
none. Safety is needed: plain and wrapping addition are emitted as the same `add`, and the slice-0 BIR
semantics gives only the plain one a meaning, so a BIR that wraps is stuck where one that adds
plainly returns (`same_bytes_one_stuck` in `ConcreteChecks/StageInterfaces/LLVMNonvacuity.lean`).

Nothing here is about LLVM: the machine is a proof device over the emitted items. The theorem is
what makes the reference interpretation of the bytes that the LLVM theorems are exercised at
(`referenceBehaviors` in `ConcreteChecks/StageInterfaces/LLVMNonvacuity.lean`) hold of the
registered emitter's output.
-/

namespace Concrete.Backend.LLVMDetermines

open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Contracts ConcreteSpec.Transition
open Concrete.Interfaces
open Concrete.Backend.LLVM Concrete.Backend.LLVMMachine Concrete.Backend.EmitLLVM
open Concrete.Backend.Runtime (indexed)
open Concrete.Backend.ValidateEmit (ValInRange sliceLiteral_inRange mapM_except_getElem?
  mem_indexed_getElem? getElem?_indexed_mem indexed_length)
open Concrete.Backend.ValidateEmit.FinalLCB
open Concrete.Memory.Evaluate (execEarlyOp execEarlyOp_of_sliceOperation)

variable {slice : Slice}

/-- An operand of a BIR over `slice`, with its type. -/
private abbrev Operand (slice : Slice) :=
  Sigma (SSARead (sliceLanguage slice).operands.Ty (sliceLoweringLanguage slice).literal)

/-! ## Values as bit patterns -/

/-- The bit pattern of a value in the emitted module. -/
def bits : EarlyValue → Nat
  | .scalar (.int t n) => toBits t n
  | .scalar (.bool b) => if b then 1 else 0
  | .scalar (.char c) => c.val.toNat
  | .scalar .unit | .other _ => 0

private theorem width_ofCore (t : IntTy) : (Width.ofCore t).bits = t.bits := by cases t <;> rfl

private theorem decodeLiteral_bits {ty : (sliceLanguage slice).operands.Ty}
    {lit : Literal (sliceLanguage slice).operands.Ty ty} {v : (sliceLanguage slice).operands.Val} {arg : Argument}
    (decoded : decodeLiteralArg (sliceLanguage slice) lit = some arg)
    (denotes : (sliceLanguage slice).literal ty lit.encoding = some v) : ∀ env, value env arg = bits v := by
  unfold decodeLiteralArg at decoded
  rw [denotes] at decoded
  intro env
  cases v with
  | other => cases Option.some.inj decoded; rfl
  | scalar v =>
    cases v with
    | int t n =>
      cases Option.some.inj decoded
      change toBitsAtWidth (Width.ofCore t).bits n = toBits t n
      rw [width_ofCore]; rfl
    | _ => cases Option.some.inj decoded; rfl

/-- An emitted operand has the bits of the value the BIR read. -/
private theorem emitRead_bits {profile : Profile} {base : Nat} {ty : (sliceLanguage slice).operands.Ty}
    {read : SSARead (sliceLanguage slice).operands.Ty (sliceLoweringLanguage slice).literal ty} {arg : Argument}
    {p : MemoryRegisters (sliceLanguage slice) profile} {v : (sliceLanguage slice).operands.Val} {env : Env}
    (emitted : emitRead (sliceLanguage slice) read = .ok arg)
    (agree : ∀ r u, AList.lookup p.virtualValues ⟨base + r⟩ = some u → ValInRange u ∧ env (.register r) = bits u)
    (reads : readMatchesVirtual base p v read) : ValInRange v ∧ value env arg = bits v := by
  cases read with
  | literal lit =>
    simp only [emitRead] at emitted
    cases decoded : decodeLiteralArg (sliceLanguage slice) lit with
    | none => simp [decoded] at emitted
    | some a =>
      simp only [decoded, Except.ok.injEq] at emitted
      subst emitted
      exact ⟨sliceLiteral_inRange reads, decodeLiteral_bits decoded reads env⟩
  | value reg =>
    cases Except.ok.inj emitted
    exact agree reg.id v reads

/-! ## The shape of the emitted items -/

/-- The item a read is emitted as. -/
private def readItem (tc : TypeCode) (dst : Nat) (arg : Argument) : Item :=
  match tc with
  | .flag => .instruction (.compare (.register dst) .eq .flag arg (.immediate (.natural 1)))
  | tc => .instruction (.bin (.register dst) .add tc arg (.immediate (.natural 0)))

private theorem emitInst_shape {op : SSAOp (sliceLoweringLanguage slice)} {items : List Item}
    (emitted : emitInst (sliceLanguage slice) op = .ok items) :
    (∃ origin t0 ty, ∃ dst : SSAValue (sliceLanguage slice).operands.Ty ty,
      ∃ (fop : (sliceLoweringLanguage slice).operation .read [t0] ty) (arg : SSARead _ _ t0) (checks : List OperationCheck) (arg' : Argument),
      checks.all (·.disposition != .residual) = true ∧
      op = .located origin (.op (.reg dst) fop (.cons arg .nil) checks []) ∧
      emitRead (sliceLanguage slice) arg = .ok arg' ∧
      items = [readItem (llvmType (sliceLanguage slice) ty) dst.id arg']) ∨
    (∃ origin m a t1 t2 ty t, ∃ dst : SSAValue (sliceLanguage slice).operands.Ty ty,
      ∃ (fop : (sliceLoweringLanguage slice).operation (.arithmetic m) [t1, t2] ty)
        (lhs : SSARead _ _ t1) (rhs : SSARead _ _ t2) (checks : List OperationCheck) (lhs' rhs' : Argument),
      checks.all (·.disposition != .residual) = true ∧
      op = .located origin (.op (.reg dst) fop (.cons lhs (.cons rhs .nil)) checks []) ∧
      arithmeticOfMachineOp m = some a ∧ (sliceLanguage slice).scalarType ty = some (.int t) ∧
      emitRead (sliceLanguage slice) lhs = .ok lhs' ∧ emitRead (sliceLanguage slice) rhs = .ok rhs' ∧
      items = [.instruction (.bin (.register dst.id) a (.integer (Width.ofCore t)) lhs' rhs')]) ∨
    (∃ origin t, ∃ (dst : SSAValue _ ((sliceLoweringLanguage slice).intTy t)) (flag : SSAValue _ (sliceLoweringLanguage slice).bool)
        (lhs rhs : SSARead _ _ _) (lhs' rhs' : Argument),
      op = .located origin (.addWithOverflow t (.reg dst) (.reg flag) lhs rhs) ∧
      emitRead (sliceLanguage slice) lhs = .ok lhs' ∧ emitRead (sliceLanguage slice) rhs = .ok rhs' ∧
      items = [.instruction (.call (some (.overflow dst.id)) (.overflowPair (Width.ofCore t)) (.overflow .add t)
          [(.integer (Width.ofCore t), lhs'), (.integer (Width.ofCore t), rhs')]),
        .instruction (.extract (.register dst.id) (.overflowPair (Width.ofCore t)) (.overflow dst.id) 0),
        .instruction (.extract (.register flag.id) (.overflowPair (Width.ofCore t)) (.overflow dst.id) 1)]) := by
  cases op with
  | synthetic => cases emitted
  | located origin inst =>
    cases inst with
    | op dst fop args checks addresses =>
      rename_i opcode types ty
      cases dst with
      | place => cases emitted
      | reg dst =>
        unfold emitInst at emitted
        dsimp only at emitted
        split at emitted
        · cases emitted
        · rename_i clear
          simp only [Bool.or_eq_true, Bool.not_eq_true', not_or, Bool.not_eq_false, List.isEmpty_iff] at clear
          obtain ⟨rfl, clear⟩ := clear
          cases opcode with
          | read =>
            cases args with
            | nil => cases emitted
            | cons arg rest =>
              cases rest with
              | cons => cases emitted
              | nil =>
                cases hr : emitRead (sliceLanguage slice) arg with
                | error => simp only [hr, bind, Except.bind] at emitted; cases emitted
                | ok arg' =>
                  refine .inl ⟨_, _, _, dst, fop, arg, checks, arg', clear, rfl, hr, ?_⟩
                  simp only [hr, bind, Except.bind, pure, Except.pure] at emitted
                  cases hTy : llvmType (sliceLanguage slice) ty <;>
                    (rw [hTy] at emitted; exact (Except.ok.inj emitted).symm)
          | arithmetic m =>
            cases ha : arithmeticOfMachineOp m with
            | none => simp only [ha] at emitted; cases emitted
            | some arith =>
              simp only [ha] at emitted
              cases hsc : (sliceLanguage slice).scalarType ty with
              | none => simp only [hsc] at emitted; cases emitted
              | some ct =>
                simp only [hsc] at emitted
                cases ct with
                | int t =>
                  cases args with
                  | nil => cases emitted
                  | cons lhs r1 =>
                    cases r1 with
                    | nil => cases emitted
                    | cons rhs r2 =>
                      cases r2 with
                      | cons => cases emitted
                      | nil =>
                        cases hl : emitRead (sliceLanguage slice) lhs with
                        | error => simp only [hl, bind, Except.bind] at emitted; cases emitted
                        | ok lhs' =>
                          cases hr : emitRead (sliceLanguage slice) rhs with
                          | error => simp only [hl, hr, bind, Except.bind] at emitted; cases emitted
                          | ok rhs' =>
                            simp only [hl, hr, bind, Except.bind, pure, Except.pure] at emitted
                            exact .inr (.inl ⟨_, m, arith, _, _, _, t, dst, fop, lhs, rhs, checks, lhs', rhs',
                              clear, rfl, ha, hsc, hl, hr, (Except.ok.inj emitted).symm⟩)
                | _ => cases emitted
          | named => cases emitted
    | addWithOverflow t dst flag lhs rhs =>
      cases dst with
      | place => cases emitted
      | reg dst =>
        cases flag with
        | place => cases emitted
        | reg flag =>
          cases hl : emitRead (sliceLanguage slice) lhs with
          | error => simp only [emitInst, hl, bind, Except.bind] at emitted; cases emitted
          | ok lhs' =>
            cases hr : emitRead (sliceLanguage slice) rhs with
            | error => simp only [emitInst, hl, hr, bind, Except.bind] at emitted; cases emitted
            | ok rhs' =>
              simp only [emitInst, hl, hr, bind, Except.bind, pure, Except.pure] at emitted
              exact .inr (.inr ⟨_, t, dst, flag, lhs, rhs, lhs', rhs', rfl, hl, hr, (Except.ok.inj emitted).symm⟩)
    | _ => cases emitted

private theorem readItem_plain (tc : TypeCode) (dst : Nat) (arg : Argument) : Plain (readItem tc dst arg) := by
  cases tc <;> trivial

private theorem emitInst_plain {op : SSAOp (sliceLoweringLanguage slice)} {items : List Item}
    (emitted : emitInst (sliceLanguage slice) op = .ok items) : ∀ item ∈ items, Plain item := by
  rcases emitInst_shape emitted with ⟨_, _, _, _, _, _, _, _, _, _, _, rfl⟩ |
    ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, rfl⟩ | ⟨_, _, _, _, _, _, _, _, _, _, _, rfl⟩
  · intro item member
    rw [List.mem_singleton.mp member]
    exact readItem_plain ..
  · intro item member
    rw [List.mem_singleton.mp member]
    trivial
  · intro item member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl | rfl <;> trivial

private theorem insts_plain {body : List (SSAOp (sliceLoweringLanguage slice))} {insts : List (List Item)}
    (emitted : body.mapM (fun op => emitInst (sliceLanguage slice) op) = .ok insts) : ∀ i ∈ insts.flatten, Plain i := by
  intro i member
  obtain ⟨some', inside, member⟩ := List.mem_flatten.mp member
  obtain ⟨k, at'⟩ := List.mem_iff_getElem?.mp inside
  have below := (List.getElem?_eq_some_iff.mp at').1
  rw [(mapM_except_getElem? emitted).1] at below
  obtain ⟨_, at'', made⟩ := (mapM_except_getElem? emitted).2 (List.getElem?_eq_getElem below)
  cases Option.some.inj (at'.symm.trans at'')
  exact emitInst_plain made i member

private theorem emitTerm_plain {indices : AList BlockId Nat} {splits : List (EmitLLVM.SplitEdge (sliceLoweringLanguage slice))}
    {j : Nat} {ending : BIRTerm _ _} {items : List Item}
    (emitted : emitTerm (sliceLanguage slice) indices splits j ending = .ok items) :
    (∀ item ∈ items, Plain item) ∧ items ≠ [] := by
  have two {a b : Item} (ha : Plain a) (hb : Plain b) : (∀ item ∈ [a, b], Plain item) ∧ [a, b] ≠ [] := by
    refine ⟨fun item member => ?_, by simp⟩
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl <;> assumption
  have one {a : Item} (ha : Plain a) : (∀ item ∈ [a], Plain item) ∧ [a] ≠ [] :=
    ⟨fun item member => List.mem_singleton.mp member ▸ ha, by simp⟩
  cases ending with
  | trap => cases Except.ok.inj emitted; exact one trivial
  | jump edge =>
    unfold emitTerm at emitted
    dsimp only at emitted
    split at emitted
    · cases Except.ok.inj emitted; exact one trivial
    · cases emitted
  | ret value =>
    cases value with
    | none => cases Except.ok.inj emitted; exact one trivial
    | some pair =>
      obtain ⟨ty, read⟩ := pair
      simp only [emitTerm, bind, Except.bind, pure, Except.pure] at emitted
      split at emitted
      · cases emitted
      · split at emitted <;> cases Except.ok.inj emitted <;> first | exact one trivial | exact two trivial trivial
  | branch test yes no =>
    unfold emitTerm at emitted
    dsimp only at emitted
    split at emitted
    · split at emitted
      · cases Except.ok.inj emitted; exact one trivial
      · split at emitted
        · cases Except.ok.inj emitted; exact two trivial trivial
        · cases emitted
    · cases emitted

/-- What one phi at the start of a block assigns on entry from `pred`. -/
private def phiOf (pred : Label) (env : Env) : Item → Local × Nat
  | .instruction (.phi dst _ arms) => (dst, ((arms.find? (·.2 = pred)).map fun arm => value env arm.1).getD 0)
  | _ => (.p, 0)

private theorem phis_append {pred : Label} {env : Env} {first : Item} {rest : List Item} (plain : Plain first) :
    ∀ {items : List Item}, (∀ i ∈ items, ∃ dst ty arms, i = .instruction (.phi dst ty arms)) →
      phis pred env (items ++ first :: rest) = (items.map (phiOf pred env), first :: rest)
  | [], _ => phis_plain plain
  | item :: items, h => by
    obtain ⟨dst, ty, arms, rfl⟩ := h _ List.mem_cons_self
    simp only [List.cons_append, phis, phis_append plain fun i m => h i (List.mem_cons_of_mem _ m), List.map_cons, phiOf]

/-- The phis of a block read, on entry from a predecessor with one incoming edge, that edge's
arguments. -/
private theorem emitPhis_enter {edges : List (BlockId × Label × List (Operand slice))} {isEntry preds : Bool}
    {blk : EmitLLVM.BIRBlock (sliceLoweringLanguage slice)} {items : List Item}
    (emitted : emitPhis (sliceLanguage slice) edges isEntry preds blk = .ok items)
    (entry : isEntry = true → blk.params = []) (pred : Label)
    {args : List (Operand slice)} (incoming : blk.params ≠ [] → (blk.id, pred, args) ∈ edges)
    (only : blk.params ≠ [] → ∀ other, (blk.id, pred, other) ∈ edges → other = args)
    (env : Env) {first : Item} {rest : List Item} (plain : Plain first) :
    ∃ values : List (Local × Nat), phis pred env (items ++ first :: rest) = (values, first :: rest) ∧
      values.length = blk.params.length ∧
      ∀ (k : Nat) param, blk.params[k]? = some param → ∃ (read : Operand slice) (arg : Argument), args[k]? = some read ∧
        emitRead (sliceLanguage slice) read.2 = .ok arg ∧ values[k]? = some (.register param.2.id, value env arg) := by
  unfold emitPhis at emitted
  by_cases empty : blk.params = []
  · simp only [empty, List.isEmpty_nil, ↓reduceIte, pure, Except.pure, Except.ok.injEq] at emitted
    subst emitted
    exact ⟨[], phis_plain plain, by simp [empty], by simp [empty]⟩
  · have notEntry : isEntry = false := by
      cases isEntry with
      | false => rfl
      | true => exact (empty (entry rfl)).elim
    have nonempty : blk.params.isEmpty = false := by
      cases h : blk.params with
      | nil => exact (empty h).elim
      | cons => rfl
    simp only [nonempty, notEntry, Bool.false_and, Bool.false_eq_true, ↓reduceIte] at emitted
    obtain ⟨count, each⟩ := mapM_except_getElem? emitted
    have shape : ∀ (k : Nat) param, blk.params[k]? = some param →
        ∃ (ty : TypeCode) (arms : List (Argument × Label)) (read : Operand slice) (arg : Argument),
        items[k]? = some (.instruction (.phi (.register param.2.id) ty arms)) ∧
        args[k]? = some read ∧ emitRead (sliceLanguage slice) read.2 = .ok arg ∧
        (arms.find? (·.2 = pred)).map Prod.fst = some arg := by
      intro k param found
      obtain ⟨item, at', made⟩ := each (i := k) (x := (k, param)) (by
        rw [Backend.Runtime.getElem?_indexed, found]; rfl)
      simp only [bind, Except.bind] at made
      split at made
      · cases made
      · rename_i arms armsOk
        cases Except.ok.inj made
        obtain ⟨armCount, armEach⟩ := mapM_except_getElem? armsOk
        have origin : ∀ arm ∈ arms, arm.2 = pred → ∃ read, args[k]? = some read ∧
            emitRead (sliceLanguage slice) read.2 = .ok arm.1 := by
          intro arm member same
          obtain ⟨i, atArm⟩ := List.mem_iff_getElem?.mp member
          have below : i < (edges.filter fun e => e.1 == blk.id).length := by
            rw [← armCount]; exact (List.getElem?_eq_some_iff.mp atArm).1
          obtain ⟨arm', atArm', madeArm⟩ := armEach (List.getElem?_eq_getElem below)
          cases Option.some.inj (atArm'.symm.trans atArm)
          have source := List.mem_filter.mp (List.getElem_mem below)
          generalize (edges.filter fun e => e.1 == blk.id)[i] = e at madeArm source
          obtain ⟨target, label, other⟩ := e
          dsimp only at madeArm source
          split at madeArm
          · rename_i read atRead
            split at madeArm
            · cases madeArm
            · rename_i a readOk
              cases Except.ok.inj madeArm
              dsimp only at same
              subst same
              rw [eq_of_beq source.2] at source
              cases only empty other source.1
              exact ⟨_, atRead, readOk⟩
          · cases madeArm
        have present : ∃ arm ∈ arms, arm.2 = pred := by
          have member : (blk.id, pred, args) ∈ edges.filter fun e => e.1 == blk.id :=
            List.mem_filter.mpr ⟨incoming empty, beq_self_eq_true _⟩
          obtain ⟨i, at''⟩ := List.mem_iff_getElem?.mp member
          obtain ⟨arm, atArm, madeArm⟩ := armEach at''
          refine ⟨arm, List.mem_of_getElem? atArm, ?_⟩
          dsimp only at madeArm
          split at madeArm
          · split at madeArm
            · cases madeArm
            · cases Except.ok.inj madeArm; rfl
          · cases madeArm
        cases chosen : arms.find? (·.2 = pred) with
        | none =>
          obtain ⟨arm, member, same⟩ := present
          exact (List.find?_eq_none.mp chosen arm member (by simpa using same)).elim
        | some arm =>
          obtain ⟨read, atRead, readOk⟩ := origin arm (List.mem_of_find?_eq_some chosen)
            (by simpa using List.find?_some chosen)
          exact ⟨llvmType (sliceLanguage slice) param.1, arms, read, arm.1, at', atRead, readOk, by simp [chosen]⟩
    have allPhis : ∀ i ∈ items, ∃ dst ty arms, i = .instruction (.phi dst ty arms) := by
      intro i member
      obtain ⟨k, at'⟩ := List.mem_iff_getElem?.mp member
      have below : k < blk.params.length := by
        rw [← indexed_length blk.params, ← count]; exact (List.getElem?_eq_some_iff.mp at').1
      obtain ⟨ty, arms, _, _, at'', _⟩ := shape k _ (List.getElem?_eq_getElem below)
      exact ⟨_, ty, arms, Option.some.inj (at'.symm.trans at'')⟩
    refine ⟨_, phis_append plain allPhis, by rw [List.length_map, count, indexed_length], fun k param found => ?_⟩
    obtain ⟨ty, arms, read, arg, at', atRead, readOk, chosen⟩ := shape k param found
    refine ⟨read, arg, atRead, readOk, ?_⟩
    rw [List.getElem?_map, at']
    cases picked : arms.find? (·.2 = pred) with
    | none => simp [picked] at chosen
    | some arm =>
      simp only [picked, Option.map_some, Option.some.injEq] at chosen
      simp [phiOf, picked, chosen]

/-! ## The layout of the emitted component -/

private abbrev LowBlock (slice : Slice) := EmitLLVM.BIRBlock (sliceLoweringLanguage slice)

private abbrev splitsOf (blocks : List (LowBlock slice)) := EmitLLVM.collectSplitEdges blocks (EmitLLVM.blockIndexTable blocks)

/-- The items of one block, as `emitComponentGraph` writes them. -/
private def emitRow (graph : BIRGraph (sliceLoweringLanguage slice)) (blocks : List (LowBlock slice))
    (p : Nat × LowBlock slice) : Except StageFailure (List Item) := do
  let phis ← emitPhis (sliceLanguage slice) (EmitLLVM.incomingEdges blocks (splitsOf blocks)) (p.1 == 0)
    (EmitLLVM.hasIncomingEdge blocks graph.entry) p.2
  let insts ← p.2.body.mapM fun op => emitInst (sliceLanguage slice) op
  let term ← emitTerm (sliceLanguage slice) (EmitLLVM.blockIndexTable blocks) (splitsOf blocks) p.1 p.2.ending
  return [Item.label (.block p.1)] ++ phis ++ insts.flatten ++ term

private def splitRow (split : EmitLLVM.SplitEdge (sliceLoweringLanguage slice)) : List Item :=
  [.label (.block split.splitIndex), .terminator (.branch (.block split.targetIndex))]

private theorem body_declarations {items : List Item} : ∀ {front : List Item}, (∀ i ∈ front, ∃ r f a, i = .declare r f a) →
    LLVMMachine.body (front ++ .blank :: llvmBodyDefinition :: items) = items
  | [], _ => rfl
  | item :: front, h => by
    have rest := body_declarations (items := items) (front := front) fun i m => h i (List.mem_cons_of_mem _ m)
    obtain ⟨_, _, _, rfl⟩ := h _ List.mem_cons_self
    exact rest

/-- The component's body is the entry branch if any, the blocks' rows and the split rows. -/
private theorem component_layout {graph : BIRGraph (sliceLoweringLanguage slice)} {component : LLVMModule}
    (emitted : emitComponentGraph (sliceLanguage slice) graph = .ok component) :
    ∃ blocks rows, EmitLLVM.orderedReachableBlocks graph = some blocks ∧
      (indexed blocks).mapM (emitRow graph blocks) = .ok rows ∧
      LLVMMachine.body component.items =
        (if EmitLLVM.hasIncomingEdge blocks graph.entry then
          [Item.label .entry, .terminator (.branch (.block 0))] else []) ++
        (rows.flatten ++ (((splitsOf blocks).map splitRow).flatten ++ [.endFunction])) := by
  unfold emitComponentGraph at emitted
  cases order : EmitLLVM.orderedReachableBlocks graph with
  | none => simp [order, throw, throwThe, MonadExceptOf.throw] at emitted
  | some blocks =>
    simp only [order] at emitted
    cases made : (indexed blocks).mapM (emitRow graph blocks) with
    | error =>
      have made' := made
      unfold emitRow at made'
      simp only [bind, Except.bind] at made' emitted
      rw [made'] at emitted
      cases emitted
    | ok rows =>
      have made' := made
      unfold emitRow at made'
      simp only [bind, Except.bind] at made' emitted
      rw [made'] at emitted
      cases Except.ok.inj emitted
      refine ⟨blocks, rows, rfl, made, ?_⟩
      dsimp only
      simp only [List.append_assoc, List.cons_append, List.nil_append]
      rw [body_declarations fun i member => by
        obtain ⟨t, _, rfl⟩ := List.mem_map.mp member
        exact ⟨_, _, _, rfl⟩]
      rfl

private theorem emitRow_inv {graph : BIRGraph (sliceLoweringLanguage slice)} {blocks : List (LowBlock slice)}
    {j : Nat} {blk : LowBlock slice} {row : List Item} (emitted : emitRow graph blocks (j, blk) = .ok row) :
    ∃ phis insts term,
      emitPhis (sliceLanguage slice) (EmitLLVM.incomingEdges blocks (splitsOf blocks)) (j == 0)
        (EmitLLVM.hasIncomingEdge blocks graph.entry) blk = .ok phis ∧
      blk.body.mapM (fun op => emitInst (sliceLanguage slice) op) = .ok insts ∧
      emitTerm (sliceLanguage slice) (EmitLLVM.blockIndexTable blocks) (splitsOf blocks) j blk.ending = .ok term ∧
      row = .label (.block j) :: (phis ++ insts.flatten ++ term) := by
  simp only [emitRow, bind, Except.bind] at emitted
  split at emitted
  · cases emitted
  · rename_i phis phisOk
    split at emitted
    · cases emitted
    · rename_i insts instsOk
      split at emitted
      · cases emitted
      · rename_i term termOk
        exact ⟨phis, insts, term, phisOk, instsOk, termOk, by simpa using (Except.ok.inj emitted).symm⟩

/-! ### Split edges and incoming edges -/

/-- The two emitters plan the same edge splits. -/
private theorem splits_eq (blocks : List (LowBlock slice)) (indices : AList BlockId Nat) :
    EmitLLVM.collectSplitEdges blocks indices = (EmitLCB.collectSplitEdges 0 blocks indices).map fun s =>
      ⟨s.predIndex, s.splitIndex, s.targetId, s.targetIndex, s.arguments⟩ := by
  have go : ∀ xs n acc, EmitLLVM.collectSplitEdges.go blocks indices xs n (acc.map fun s =>
        ⟨s.predIndex, s.splitIndex, s.targetId, s.targetIndex, s.arguments⟩) =
      (EmitLCB.collectSplitEdges.go 0 blocks indices xs n acc).map fun s =>
        ⟨s.predIndex, s.splitIndex, s.targetId, s.targetIndex, s.arguments⟩ := by
    intro xs
    induction xs with
    | nil => intro n acc; simp [EmitLLVM.collectSplitEdges.go, EmitLCB.collectSplitEdges.go]
    | cons x xs ih =>
      intro n acc
      obtain ⟨j, blk⟩ := x
      unfold EmitLLVM.collectSplitEdges.go EmitLCB.collectSplitEdges.go
      cases blk.ending with
      | branch test yes no =>
        dsimp only
        change (if (yes.target == no.target && EmitLLVM.targetHasParams blocks yes.target) = true then _ else _) =
          List.map _ (if (yes.target == no.target && EmitLLVM.targetHasParams blocks yes.target) = true then _ else _)
        split
        · cases AList.lookup indices yes.target with
          | none => exact ih n acc
          | some t =>
            have := ih (n + 1) (⟨0 + j, n, yes.target, t, no.arguments⟩ :: acc)
            simpa using this
        · exact ih n acc
      | _ => exact ih n acc
  have := go (indexed blocks) (0 + blocks.length) []
  simpa [EmitLLVM.collectSplitEdges, EmitLCB.collectSplitEdges] using this

/-- A branch whose two edges enter one block with parameters. -/
private def Splits (blocks : List (LowBlock slice)) (yes no : CFGEdge (Operand slice)) : Prop :=
  yes.target = no.target ∧ EmitLLVM.targetHasParams blocks yes.target = true

private theorem splits_spec (blocks : List (LowBlock slice)) :
    (∀ (k : Nat) sp, (splitsOf blocks)[k]? = some sp → sp.splitIndex = blocks.length + k ∧
      ∃ (blk : LowBlock slice) (test : _) (yes no : CFGEdge (Operand slice)), blocks[sp.predIndex]? = some blk ∧ blk.ending = .branch test yes no ∧
        Splits blocks yes no ∧ AList.lookup (EmitLLVM.blockIndexTable blocks) yes.target = some sp.targetIndex ∧
        sp.targetId = yes.target ∧ sp.arguments = no.arguments) ∧
    ((splitsOf blocks).map (·.predIndex)).Nodup ∧
    (∀ (j : Nat) (blk : LowBlock slice) test (yes no : CFGEdge (Operand slice)) (t : Nat), blocks[j]? = some blk → blk.ending = .branch test yes no →
      Splits blocks yes no → AList.lookup (EmitLLVM.blockIndexTable blocks) yes.target = some t →
      ∃ sp ∈ splitsOf blocks, sp.predIndex = j) := by
  obtain ⟨each, distinct, covered⟩ := collectSplitEdges_spec 0 blocks (EmitLLVM.blockIndexTable blocks)
  unfold splitsOf
  rw [splits_eq]
  refine ⟨fun k sp found => ?_, by simpa [List.map_map, Function.comp_def] using distinct, fun j blk test yes no t at' ending splits index => ?_⟩
  · rw [List.getElem?_map] at found
    obtain ⟨sp', found', rfl⟩ := Option.map_eq_some_iff.mp found
    obtain ⟨index, j, blk, test, yes, no, at', pred, ending, same, params, look, target, args⟩ := each k sp' found'
    refine ⟨by simpa using index, blk, test, yes, no, ?_, ending, ⟨same, params⟩, look, target, args⟩
    rw [pred, Nat.zero_add]; exact at'
  · obtain ⟨sp, member, pred, _⟩ := covered j blk test yes no t at' ending splits.1 splits.2 index
    exact ⟨_, List.mem_map.mpr ⟨sp, member, rfl⟩, by simpa using pred⟩

/-- The split block of block `j`'s branch, if it has one. -/
private theorem splits_find {blocks : List (LowBlock slice)} {j : Nat} {blk : LowBlock slice} {test : _}
    {yes no : CFGEdge (Operand slice)} {t : Nat}
    (at' : blocks[j]? = some blk) (ending : blk.ending = .branch test yes no)
    (index : AList.lookup (EmitLLVM.blockIndexTable blocks) yes.target = some t) :
    (Splits blocks yes no ∧ ∃ k sp, (splitsOf blocks)[k]? = some sp ∧ (splitsOf blocks).find? (·.predIndex == j) = some sp ∧
      sp.splitIndex = blocks.length + k ∧ sp.targetIndex = t ∧ sp.targetId = yes.target ∧ sp.arguments = no.arguments) ∨
    (¬ Splits blocks yes no ∧ (splitsOf blocks).find? (·.predIndex == j) = none) := by
  obtain ⟨each, _, covered⟩ := splits_spec blocks
  have facts : ∀ (k : Nat) sp, (splitsOf blocks)[k]? = some sp → sp.predIndex = j → Splits blocks yes no ∧
      sp.splitIndex = blocks.length + k ∧ sp.targetIndex = t ∧ sp.targetId = yes.target ∧ sp.arguments = no.arguments := by
    intro k sp found pred
    obtain ⟨split, blk', test', yes', no', atPred, ending', splits, look, target, args⟩ := each k sp found
    rw [pred, at'] at atPred
    cases Option.some.inj atPred
    rw [ending] at ending'
    cases ending'
    rw [index] at look
    exact ⟨splits, split, (Option.some.inj look).symm, target, args⟩
  cases found : (splitsOf blocks).find? (·.predIndex == j) with
  | none =>
    refine .inr ⟨fun splits => ?_, rfl⟩
    obtain ⟨sp, member, pred⟩ := covered j blk test yes no t at' ending splits index
    exact List.find?_eq_none.mp found sp member (by simpa using pred)
  | some sp =>
    obtain ⟨k, atK⟩ := List.mem_iff_getElem?.mp (List.mem_of_find?_eq_some found)
    obtain ⟨splits, rest⟩ := facts k sp atK (by simpa using List.find?_some found)
    exact .inl ⟨splits, k, sp, atK, rfl, rest⟩

/-- The edge a block's own label stands for in a phi. -/
private def Direct (blocks : List (LowBlock slice)) (blk : LowBlock slice) (edge : CFGEdge (Operand slice)) : Prop :=
  match blk.ending with
  | .jump e => edge = e
  | .branch _ yes no => edge = yes ∨ (¬ Splits blocks yes no ∧ edge = no)
  | _ => False

private theorem mem_incoming {blocks : List (LowBlock slice)} {target : BlockId} {label : Label} {args : List (Operand slice)} :
    (target, label, args) ∈ EmitLLVM.incomingEdges blocks (splitsOf blocks) ↔
      (∃ (j : Nat) (blk : LowBlock slice), blocks[j]? = some blk ∧ label = .block j ∧ Direct blocks blk ⟨target, args⟩) ∨
      (∃ sp ∈ splitsOf blocks, target = sp.targetId ∧ label = .block sp.splitIndex ∧ args = sp.arguments) := by
  unfold EmitLLVM.incomingEdges
  simp only [List.mem_append, List.mem_flatMap, List.mem_map, Prod.mk.injEq]
  refine or_congr ⟨?_, ?_⟩ ⟨?_, ?_⟩
  · rintro ⟨⟨j, blk⟩, member, inside⟩
    refine ⟨j, blk, (mem_indexed_getElem? member).2, ?_⟩
    dsimp only at inside
    unfold Direct
    cases ending : blk.ending with
    | jump e => simp_all
    | branch test yes no =>
      simp only [ending] at inside
      split at inside
      · simp only [List.mem_singleton, Prod.mk.injEq] at inside
        obtain ⟨rfl, rfl, rfl⟩ := inside
        exact ⟨rfl, .inl rfl⟩
      · rename_i split
        have whole : ¬ Splits blocks yes no := fun s => split (by simp [s.1, ← s.2])
        simp only [List.mem_cons, Prod.mk.injEq, List.not_mem_nil, or_false] at inside
        rcases inside with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩
        · exact ⟨rfl, .inl rfl⟩
        · exact ⟨rfl, .inr ⟨whole, rfl⟩⟩
    | _ => simp [ending] at inside
  · rintro ⟨j, blk, at', rfl, direct⟩
    refine ⟨(j, blk), getElem?_indexed_mem at', ?_⟩
    unfold Direct at direct
    dsimp only
    cases ending : blk.ending with
    | jump e => simp only [ending] at direct; subst direct; simp
    | branch test yes no =>
      simp only [ending] at direct
      dsimp only
      split
      · rename_i split
        have both : Splits blocks yes no := by simpa [Splits] using split
        rcases direct with rfl | ⟨whole, _⟩
        · simp
        · exact (whole both).elim
      · rcases direct with rfl | ⟨_, rfl⟩ <;> simp
    | _ => simp [ending] at direct
  · rintro ⟨sp, member, rfl, rfl, rfl⟩; exact ⟨sp, member, rfl, rfl, rfl⟩
  · rintro ⟨sp, member, rfl, rfl, rfl⟩; exact ⟨sp, member, rfl, rfl, rfl⟩

private theorem emitPhis_unlabeled {edges : List (BlockId × Label × List (Operand slice))} {isEntry preds : Bool}
    {blk : LowBlock slice} {items : List Item}
    (emitted : emitPhis (sliceLanguage slice) edges isEntry preds blk = .ok items) : ∀ i ∈ items, Unlabeled i := by
  unfold emitPhis at emitted
  intro i member
  split at emitted
  · cases Except.ok.inj emitted; cases member
  · split at emitted
    · cases Except.ok.inj emitted
      obtain ⟨⟨ty, reg⟩, _, rfl⟩ := List.mem_map.mp member
      dsimp only
      split <;> trivial
    · obtain ⟨count, each⟩ := mapM_except_getElem? emitted
      obtain ⟨k, at'⟩ := List.mem_iff_getElem?.mp member
      have below := (List.getElem?_eq_some_iff.mp at').1
      rw [count] at below
      obtain ⟨item, at'', made⟩ := each (List.getElem?_eq_getElem below)
      cases Option.some.inj (at'.symm.trans at'')
      simp only [bind, Except.bind] at made
      split at made
      · cases made
      · cases Except.ok.inj made; trivial

/-- A safe, well-formed BIR, its blocks in emission order, and where the component has them. -/
private structure Layout {profile : Profile} (bir : BIR (sliceLoweringLanguage slice) profile) (items : List Item) where
  wf : bir.WF (language := sliceLanguage slice)
  supported : firstUnsupported (language := sliceLanguage slice) bir = none
  locals : LocalTypes (sliceLanguage slice).operands.Ty
  graph : BIRGraph (sliceLoweringLanguage slice)
  blocks : List (LowBlock slice)
  rows : List (List Item)
  head : LowBlock slice
  others : List (LowBlock slice)
  entry : AList.lookup bir.functions bir.entry = some (locals, graph)
  distinct : (blocks.map Block.id).Nodup
  stored : ∀ blk ∈ blocks, blk ∈ graph.blocks.toList ∧ blk.id ∈ BIR.reachableBlocks graph
  reached : ∀ blk ∈ graph.blocks.toList, blk.id ∈ BIR.reachableBlocks graph → blk ∈ blocks
  first : blocks = head :: others
  headId : head.id = graph.entry
  headParams : head.params = []
  made : (indexed blocks).mapM (emitRow graph blocks) = .ok rows
  code : LLVMMachine.body items =
    (if EmitLLVM.hasIncomingEdge blocks graph.entry then [Item.label .entry, .terminator (.branch (.block 0))] else []) ++
      (rows.flatten ++ (((splitsOf blocks).map splitRow).flatten ++ [.endFunction]))

private theorem layout {profile : Profile} {bir : BIR (sliceLoweringLanguage slice) profile} {output : LLVMInput profile}
    (wf : bir.WF (language := sliceLanguage slice))
    (emitted : emitBIR (language := sliceLanguage slice) bir = .ok output)
    (safe : ProgramSafe (BIR.Execution (language := sliceLanguage slice)) bir) :
    Nonempty (Layout bir output.component.items) := by
  have supported := emitBIR_firstUnsupported_none emitted
  obtain ⟨locals, graph, entry, component⟩ : ∃ locals graph, AList.lookup bir.functions bir.entry = some (locals, graph) ∧
      emitComponentGraph (sliceLanguage slice) graph = .ok output.component := by
    have backend : (profile.backend != .llvm) = false := by rw [(emitBIR_metadataMatches emitted).1]; rfl
    simp only [emitBIR, backend, supported, Bool.false_eq_true, ↓reduceIte, bind, Except.bind, pure, Except.pure] at emitted
    cases lines : bir.sites.toList.mapM (·.diagnosticLine bir.project) with
    | none => simp [lines, throw, throwThe, MonadExceptOf.throw] at emitted
    | some =>
      simp only [lines] at emitted
      cases entry : AList.lookup bir.functions bir.entry with
      | none => simp [entry, throw, throwThe, MonadExceptOf.throw] at emitted
      | some pair =>
        obtain ⟨locals, graph⟩ := pair
        simp only [entry] at emitted
        cases component : emitComponentGraph (sliceLanguage slice) graph with
        | error => simp [component] at emitted
        | ok =>
          simp only [component, Except.ok.injEq] at emitted
          subst emitted
          exact ⟨locals, graph, rfl, component⟩
  obtain ⟨blocks, rows, order, made, code⟩ := component_layout component
  have formation := formation_of_wf wf
  obtain ⟨distinct, stored, reached, head, others, first, headId⟩ :=
    orderedReachable_nodup (show EmitLCB.orderedReachableBlocks graph = some blocks from order)
      (formation.nodes _ _ _ (ValidateEmit.alist_lookup_mem entry))
  have found : graph.blocks.toList.find? (·.id == graph.entry) = some head := by
    unfold EmitLLVM.orderedReachableBlocks at order
    cases found : graph.blocks.toList.find? (·.id == graph.entry) with
    | none => simp [found] at order
    | some block =>
      rw [found, first] at order
      exact congrArg some (List.cons.inj (Option.some.inj order)).1
  exact ⟨⟨wf, supported, locals, graph, blocks, rows, head, others, entry, distinct, stored, reached, first, headId,
    entry_params_empty wf supported entry found safe, made, code⟩⟩

private theorem lookup_index {blocks : List (LowBlock slice)} {id : BlockId} {t : Nat}
    (look : AList.lookup (EmitLLVM.blockIndexTable blocks) id = some t) : ∃ blk : LowBlock slice, blocks[t]? = some blk ∧ blk.id = id := by
  obtain ⟨⟨j, blk⟩, member, same⟩ := List.mem_map.mp (ValidateEmit.alist_lookup_mem look)
  cases same
  exact ⟨blk, (mem_indexed_getElem? member).2, rfl⟩

namespace Layout

variable {profile : Profile} {bir : BIR (sliceLoweringLanguage slice) profile} {items : List Item}

private abbrev base (l : Layout bir items) : Nat := graphBase l.locals l.graph

private abbrev edges (l : Layout bir items) := EmitLLVM.incomingEdges l.blocks (splitsOf l.blocks)

/-- `rest` is what the component has after the first `pc` instructions of block `j`. -/
private def At (l : Layout bir items) (j : Nat) (blk : LowBlock slice) (pc : Nat) (rest : List Item) : Prop :=
  ∃ insts term tail, blk.body.mapM (fun op => emitInst (sliceLanguage slice) op) = .ok insts ∧
    emitTerm (sliceLanguage slice) (EmitLLVM.blockIndexTable l.blocks) (splitsOf l.blocks) j blk.ending = .ok term ∧
    rest = (insts.drop pc).flatten ++ (term ++ tail)

private theorem rowAt (l : Layout bir items) {j : Nat} {blk : LowBlock slice} (at' : l.blocks[j]? = some blk) :
    ∃ row, l.rows[j]? = some row ∧ emitRow l.graph l.blocks (j, blk) = .ok row :=
  (mapM_except_getElem? l.made).2 (by rw [Backend.Runtime.getElem?_indexed, at']; rfl)

private theorem rows_shaped (l : Layout bir items) : Rows 0 l.rows := by
  intro i row found
  have below : i < l.blocks.length := by
    rw [← indexed_length l.blocks, ← (mapM_except_getElem? l.made).1]
    exact (List.getElem?_eq_some_iff.mp found).1
  obtain ⟨row', found', made⟩ := l.rowAt (List.getElem?_eq_getElem below)
  cases Option.some.inj (found.symm.trans found')
  obtain ⟨phis, insts, term, phisOk, instsOk, termOk, shape⟩ := emitRow_inv made
  refine ⟨_, by rw [shape, Nat.zero_add], fun item member => ?_⟩
  rcases List.mem_append.mp member with member | member
  · rcases List.mem_append.mp member with member | member
    · exact emitPhis_unlabeled phisOk item member
    · exact (insts_plain instsOk item member).unlabeled
  · exact ((emitTerm_plain termOk).1 item member).unlabeled

private theorem rows_count (l : Layout bir items) : l.rows.length = l.blocks.length := by
  rw [(mapM_except_getElem? l.made).1, indexed_length]

private theorem after_entry (l : Layout bir items) (n : Nat) :
    after (.block n) (LLVMMachine.body items) =
      after (.block n) (l.rows.flatten ++ (((splitsOf l.blocks).map splitRow).flatten ++ [.endFunction])) := by
  rw [l.code]
  split <;> simp [after]

/-- Entering a real block: its phis take the arguments of the edge taken. -/
private theorem enter (l : Layout bir items) {s : State} {t : Nat} {blk : LowBlock slice} {args : List (Operand slice)}
    (at' : l.blocks[t]? = some blk) (incoming : blk.params ≠ [] → (blk.id, s.block, args) ∈ l.edges)
    (only : blk.params ≠ [] → ∀ other, (blk.id, s.block, other) ∈ l.edges → other = args) :
    ∃ values rest, LLVMMachine.enter (LLVMMachine.body items) s (.block t) = some ⟨.block t, rest, s.env.assign values⟩ ∧
      l.At t blk 0 rest ∧ values.length = blk.params.length ∧
      ∀ (k : Nat) param, blk.params[k]? = some param → ∃ (read : Operand slice) (arg : Argument), args[k]? = some read ∧
        emitRead (sliceLanguage slice) read.2 = .ok arg ∧ values[k]? = some (.register param.2.id, value s.env arg) := by
  obtain ⟨row, found, made⟩ := l.rowAt at'
  obtain ⟨phis, insts, term, phisOk, instsOk, termOk, rfl⟩ := emitRow_inv made
  obtain ⟨tail, reached⟩ := after_rows (items := ((splitsOf l.blocks).map splitRow).flatten ++ [.endFunction]) l.rows_shaped found
  rw [Nat.zero_add, ← l.after_entry] at reached
  have entry : (t == 0) = true → blk.params = [] := by
    intro zero
    cases eq_of_beq zero
    rw [l.first] at at'
    cases Option.some.inj at'
    exact l.headParams
  obtain ⟨head, rest, shape, plain⟩ : ∃ head rest, insts.flatten ++ (term ++ tail) = head :: rest ∧ Plain head := by
    have all : ∀ i ∈ insts.flatten ++ term, Plain i := by
      intro i member
      rcases List.mem_append.mp member with member | member
      · exact insts_plain instsOk i member
      · exact (emitTerm_plain termOk).1 i member
    cases whole : insts.flatten ++ term with
    | nil => exact ((emitTerm_plain termOk).2 (List.append_eq_nil_iff.mp whole).2).elim
    | cons head rest => exact ⟨head, rest ++ tail, by rw [← List.append_assoc, whole]; rfl, all _ (whole ▸ List.mem_cons_self)⟩
  obtain ⟨values, taken, count, each⟩ := emitPhis_enter phisOk entry s.block incoming only s.env (rest := rest) plain
  refine ⟨values, head :: rest, ?_, ⟨insts, term, tail, instsOk, termOk, by rw [← shape]; rfl⟩, count, each⟩
  unfold LLVMMachine.enter
  rw [reached, List.append_assoc, List.append_assoc, shape, Option.map_some, taken]

/-- Entering a split block and leaving it. -/
private theorem enter_split (l : Layout bir items) {s : State} {k : Nat} {sp : EmitLLVM.SplitEdge (sliceLoweringLanguage slice)}
    (at' : (splitsOf l.blocks)[k]? = some sp) :
    ∃ rest, LLVMMachine.enter (LLVMMachine.body items) s (.block (l.blocks.length + k)) =
      some ⟨.block (l.blocks.length + k), .terminator (.branch (.block sp.targetIndex)) :: rest, s.env⟩ := by
  have shaped : Rows l.blocks.length ((splitsOf l.blocks).map splitRow) := by
    intro i row found
    rw [List.getElem?_map] at found
    obtain ⟨sp', found', rfl⟩ := Option.map_eq_some_iff.mp found
    refine ⟨[.terminator (.branch (.block sp'.targetIndex))], ?_, fun item member => ?_⟩
    · rw [← ((splits_spec l.blocks).1 i sp' found').1]; rfl
    · rw [List.mem_singleton.mp member]; trivial
  obtain ⟨tail, reached⟩ := after_rows (items := [Item.endFunction]) shaped
    (show ((splitsOf l.blocks).map splitRow)[k]? = some (.label (.block sp.splitIndex) :: [.terminator (.branch (.block sp.targetIndex))]) by
      rw [List.getElem?_map, at']; rfl)
  refine ⟨tail, ?_⟩
  unfold LLVMMachine.enter
  rw [l.after_entry, after_past_rows l.rows_shaped (fun i below same => by
    rw [l.rows_count] at below
    have := Label.block.inj same
    omega), reached]
  rfl

private theorem blockAt (l : Layout bir items) {p : MemoryRegisters (sliceLanguage slice) profile} (frame : p.frame = bir.entry)
    {j : Nat} {blk : LowBlock slice} (at' : l.blocks[j]? = some blk) (same : p.block = blk.id) :
    (collapsed (language := sliceLanguage slice) bir).blockAt p = some (Collapse.birBlock bir l.base blk) := by
  have nodes := (formation_of_wf l.wf).nodes _ _ _ (ValidateEmit.alist_lookup_mem l.entry)
  have member := (l.stored blk (List.mem_of_getElem? at')).1
  refine collapsed_blockAt (by rw [frame]; exact l.entry) nodes ?_
  cases found : l.graph.blocks.toList.find? (·.id == p.block) with
  | none => exact (List.find?_eq_none.mp found blk member (by simp [same])).elim
  | some other =>
    exact congrArg some (block_eq_of_id_eq nodes (List.mem_of_find?_eq_some found) member
      ((show other.id = p.block by simpa using List.find?_some found).trans same))

private theorem At.inst {l : Layout bir items} {j pc : Nat} {blk : LowBlock slice} {rest : List Item}
    {op : SSAOp (sliceLoweringLanguage slice)} (at' : l.At j blk pc rest) (found : blk.body[pc]? = some op) :
    ∃ its rest', emitInst (sliceLanguage slice) op = .ok its ∧ rest = its ++ rest' ∧ l.At j blk (pc + 1) rest' := by
  obtain ⟨insts, term, tail, made, termOk, rfl⟩ := at'
  obtain ⟨its, atPc, emitted⟩ := (mapM_except_getElem? made).2 found
  obtain ⟨below, value⟩ := List.getElem?_eq_some_iff.mp atPc
  exact ⟨its, _, emitted, by rw [List.drop_eq_getElem_cons below, value, List.flatten_cons, List.append_assoc],
    insts, term, tail, made, termOk, rfl⟩

private theorem At.ending {l : Layout bir items} {j : Nat} {blk : LowBlock slice} {rest : List Item}
    (at' : l.At j blk blk.body.length rest) : ∃ term tail,
      emitTerm (sliceLanguage slice) (EmitLLVM.blockIndexTable l.blocks) (splitsOf l.blocks) j blk.ending = .ok term ∧
      rest = term ++ tail := by
  obtain ⟨insts, term, tail, made, termOk, rfl⟩ := at'
  exact ⟨term, tail, termOk, by rw [← (mapM_except_getElem? made).1, List.drop_length]; rfl⟩

end Layout

/-! ## Simulation -/

/-- Every register the BIR holds has its value's bits in the machine. -/
private def Agree {profile : Profile} (base : Nat) (p : MemoryRegisters (sliceLanguage slice) profile) (env : Env) : Prop :=
  ∀ r u, AList.lookup p.virtualValues ⟨base + r⟩ = some u → ValInRange u ∧ env (.register r) = bits u

private theorem Agree.mono {profile : Profile} {base : Nat} {p q : MemoryRegisters (sliceLanguage slice) profile} {env : Env}
    (agree : Agree base p env)
    (kept : ∀ r u, AList.lookup q.virtualValues ⟨base + r⟩ = some u → AList.lookup p.virtualValues ⟨base + r⟩ = some u) :
    Agree base q env := fun r u h => agree r u (kept r u h)

private structure Rel {profile : Profile} {bir : BIR (sliceLoweringLanguage slice) profile} {items : List Item}
    (l : Layout bir items) (p : MemoryRegisters (sliceLanguage slice) profile) (s : State) : Prop where
  pure : FramePure bir p
  place : ∃ (j : Nat) (blk : LowBlock slice), l.blocks[j]? = some blk ∧ p.block = blk.id ∧ s.block = .block j ∧
    p.instruction ≤ blk.body.length ∧ l.At j blk p.instruction s.rest
  agree : Agree l.base p s.env

section Scalars

private theorem bits_add (t : IntTy) (x y : Int) : (toBits t x + toBits t y) % 2 ^ t.bits = toBits t (x + y) := by
  unfold toBits toBitsAtWidth
  cases t <;> simp only [IntTy.bits] <;> omega

private theorem overflowAdd_eq {t : IntTy} {x y : Int} (hx : t.InRange x) (hy : t.InRange y) :
    overflowAdd t (toBits t x) (toBits t y) = toBits t (wrapping t .add x y) +
      2 ^ t.bits * (if checked t .add x y = .error .overflow then 1 else 0) := by
  unfold overflowAdd
  rw [ofBits_toBits t x hx, ofBits_toBits t y hy]

/-- A read's item leaves the read value in the destination. -/
private theorem readItem_step {code : List Item} {block : Label} {rest : List Item} {env : Env} {dst : Nat} {arg : Argument}
    {t0 ty : EarlyTy} {v result : EarlyValue} {env' : Declarations}
    (executed : execEarlyOp env' .read [t0] ty [v] = some result) (argument : value env arg = bits v) :
    result = v ∧ step code ⟨block, readItem (llvmType (sliceLanguage slice) ty) dst arg :: rest, env⟩ =
      some (.inl ⟨block, rest, env.set (.register dst) (bits v)⟩) := by
  have integer (w : Width) (small : bits v < 2 ^ w.bits) :
      step code ⟨block, readItem (.integer w) dst arg :: rest, env⟩ =
        some (.inl ⟨block, rest, env.set (.register dst) (bits v)⟩) := by
    simp only [readItem, step, compute, LLVMMachine.arithmetic, width, argument, Option.map_some]
    rw [show value env (.immediate (.natural 0)) = 0 from rfl, Nat.add_zero, Nat.mod_eq_of_lt small]
  unfold execEarlyOp at executed
  cases t0 <;> cases ty <;> cases v <;> first | (cases executed; done) | dsimp only at executed
  · rename_i value'
    split at executed
    · rename_i same
      cases Option.some.inj executed
      refine ⟨rfl, ?_⟩
      obtain ⟨_, rfl⟩ := same
      cases value' with
      | int t n =>
        refine integer (Width.ofCore t) ?_
        rw [width_ofCore]; exact toBits_lt t n
      | bool b =>
        change step code ⟨block, readItem .flag dst arg :: rest, env⟩ = _
        simp only [readItem, step, compute, argument, Option.map_some]
        cases b <;> rfl
      | char c =>
        refine integer .u32 ?_
        exact Nat.lt_of_lt_of_le (UInt32.toNat_lt c.val) (by decide)
      | unit => exact integer .u8 (show 0 < 256 by decide)
    · cases executed
  · split at executed
    · cases Option.some.inj executed
      exact ⟨rfl, integer .u8 (show 0 < 256 by decide)⟩
    · cases executed

/-- The only arithmetic a BIR executes is a plain addition that fits. -/
private theorem arithmetic_executed {m : MachineOp} {a : Arithmetic} {t : IntTy} {t1 t2 ty : EarlyTy} {vl vr result : EarlyValue}
    {env' : Declarations} (executed : execEarlyOp env' (.arithmetic m) [t1, t2] ty [vl, vr] = some result)
    (arith : arithmeticOfMachineOp m = some a) (scalar : (sliceLanguage slice).scalarType ty = some (.int t)) :
    a = .add ∧ ∃ x y : Int, vl = .scalar (.int t x) ∧ vr = .scalar (.int t y) ∧ t.InRange (x + y) ∧
      result = .scalar (.int t (x + y)) := by
  unfold execEarlyOp at executed
  split at executed
  any_goals (cases executed; done)
  · rename_i opEq _ _; cases opEq
  · rename_i opEq _ _; cases opEq
  · rename_i left right ty' lt x rt y opEq typesEq valuesEq
    cases opEq
    cases valuesEq
    cases Option.some.inj arith
    have tyEq : ty' = t := CTy.int.inj (Option.some.inj scalar)
    split at executed
    · rename_i same
      obtain ⟨_, _, rfl, rfl⟩ : left = ty' ∧ right = ty' ∧ t = lt ∧ t = rt :=
        ⟨same.1, same.2.1, tyEq.symm.trans same.2.2.1.symm, tyEq.symm.trans same.2.2.2.symm⟩
      subst tyEq
      simp only [plain, checked, inRangeOr] at executed
      by_cases range : ty'.InRange (x + y)
      · simp only [range, ↓reduceIte] at executed
        exact ⟨rfl, x, y, rfl, rfl, range, (Option.some.inj executed).symm⟩
      · simp [range] at executed
    · cases executed

end Scalars

section Steps

variable {profile : Profile} {bir : BIR (sliceLoweringLanguage slice) profile} {items : List Item}

/-- What one BIR instruction gives: the machine runs its items and the registers still agree. -/
private def Follows (l : Layout bir items) (p' : MemoryRegisters (sliceLanguage slice) profile) (s : State)
    (its rest' : List Item) (pc : Nat) (block : BlockId) : Prop :=
  FramePure bir p' ∧ p'.block = block ∧ p'.instruction = pc + 1 ∧
    ∃ env' k, 0 < k ∧ Moves (LLVMMachine.body items) k ⟨s.block, its ++ rest', s.env⟩ ⟨s.block, rest', env'⟩ ∧ Agree l.base p' env'

private theorem Agree.set {base : Nat} {p q : MemoryRegisters (sliceLanguage slice) profile} {env : Env} {dst : Nat}
    {v : (sliceLanguage slice).operands.Val} (agree : Agree base p env) (range : ValInRange v)
    (defined : AList.lookup q.virtualValues ⟨base + dst⟩ = some v)
    (kept : ∀ r, r ≠ dst → ∀ u, AList.lookup q.virtualValues ⟨base + r⟩ = some u → AList.lookup p.virtualValues ⟨base + r⟩ = some u) :
    Agree base q (env.set (.register dst) (bits v)) := by
  intro r u h
  by_cases same : r = dst
  · subst same
    rw [defined] at h
    cases Option.some.inj h
    exact ⟨range, by simp [Env.set]⟩
  · have old := agree r u (kept r same u h)
    exact ⟨old.1, by rw [← old.2]; simp [Env.set, same]⟩

private theorem follow_read (l : Layout bir items) {p p' : MemoryRegisters (sliceLanguage slice) profile} {s : State} {rest' : List Item}
    {t0 ty : (sliceLanguage slice).operands.Ty} {dst : SSAValue (sliceLanguage slice).operands.Ty ty}
    {fop : (sliceLoweringLanguage slice).operation .read [t0] ty} {arg : SSARead (sliceLanguage slice).operands.Ty (sliceLoweringLanguage slice).literal t0}
    {checks : List OperationCheck} {arg' : Argument} (pure : FramePure bir p) (agree : Agree l.base p s.env)
    (emitted : emitRead (sliceLanguage slice) arg = .ok arg')
    (outcome : (collapsed (language := sliceLanguage slice) bir).InstructionStepWith p p' false true
      (decodeInst l.base (.op (.reg dst) fop (.cons arg .nil) checks [])) false) :
    Follows l p' s [readItem (llvmType (sliceLanguage slice) ty) dst.id arg'] rest' p.instruction p.block := by
  obtain ⟨values, afterReads, _, result, effects, changed, stored, reads, _, _, operation, _, writes, rfl⟩ := outcome
  obtain ⟨_, rfl, unchanged, executed⟩ := execEarlyOp_of_sliceOperation operation
  simp only [decodeArgs, Memory.readArgs, bind, Option.bind] at reads
  cases read : (collapsed bir).readValue p (BIR.registerRead l.base arg) with
  | none => simp [read] at reads
  | some pair =>
    obtain ⟨v, after⟩ := pair
    simp only [read, Pure.pure, Option.some.injEq, Prod.mk.injEq] at reads
    obtain ⟨rfl, rfl⟩ := reads
    obtain ⟨pureAfter, blockAfter, pcAfter, kept, matched⟩ := readValue_virtual_inv pure read
    obtain ⟨range, argument⟩ := emitRead_bits emitted agree matched
    obtain ⟨rfl, machine⟩ := readItem_step (slice := slice) (code := LLVMMachine.body items) (block := s.block) (rest := rest')
      (dst := dst.id) executed argument
    simp only [decodeDest, List.map_nil, Bool.false_or, ↓reduceIte] at unchanged writes
    rw [← unchanged, applyOperation_pure_eq pureAfter] at writes
    obtain ⟨pureStored, blockStored, pcStored, defined, others⟩ := writeParams_one_reg_inv l.entry pureAfter writes
    refine ⟨⟨pureStored.frame, pureStored.callers, pureStored.exhausted, by simp [pureStored.effects], pureStored.materialized,
      pureStored.zeroValues, pureStored.addressIds, pureStored.movedFields, pureStored.bytes⟩,
      blockStored.trans blockAfter, congrArg (· + 1) (pcStored.trans pcAfter), _, 1, Nat.zero_lt_one, .one machine, ?_⟩
    exact agree.set range defined fun r other u h => kept r u ((others r other).symm.trans h)

private theorem follow_arith (l : Layout bir items) {p p' : MemoryRegisters (sliceLanguage slice) profile} {s : State} {rest' : List Item}
    {m : MachineOp} {a : Arithmetic} {t : IntTy} {t1 t2 ty : (sliceLanguage slice).operands.Ty}
    {dst : SSAValue (sliceLanguage slice).operands.Ty ty}
    {fop : (sliceLoweringLanguage slice).operation (.arithmetic m) [t1, t2] ty}
    {lhs : SSARead (sliceLanguage slice).operands.Ty (sliceLoweringLanguage slice).literal t1}
    {rhs : SSARead (sliceLanguage slice).operands.Ty (sliceLoweringLanguage slice).literal t2}
    {checks : List OperationCheck} {lhs' rhs' : Argument} (pure : FramePure bir p) (agree : Agree l.base p s.env)
    (arith : arithmeticOfMachineOp m = some a) (scalar : (sliceLanguage slice).scalarType ty = some (.int t))
    (emittedL : emitRead (sliceLanguage slice) lhs = .ok lhs') (emittedR : emitRead (sliceLanguage slice) rhs = .ok rhs')
    (outcome : (collapsed (language := sliceLanguage slice) bir).InstructionStepWith p p' false true
      (decodeInst l.base (.op (.reg dst) fop (.cons lhs (.cons rhs .nil)) checks [])) false) :
    Follows l p' s [.instruction (.bin (.register dst.id) a (.integer (Width.ofCore t)) lhs' rhs')] rest' p.instruction p.block := by
  obtain ⟨values, afterReads, _, result, effects, changed, stored, reads, _, _, operation, _, writes, rfl⟩ := outcome
  obtain ⟨_, rfl, unchanged, executed⟩ := execEarlyOp_of_sliceOperation operation
  simp only [decodeArgs, Memory.readArgs, bind, Option.bind] at reads
  cases readL : (collapsed bir).readValue p (BIR.registerRead l.base lhs) with
  | none => simp [readL] at reads
  | some pairL =>
    obtain ⟨vl, afterL⟩ := pairL
    simp only [readL] at reads
    cases readR : (collapsed bir).readValue afterL (BIR.registerRead l.base rhs) with
    | none => simp [readR] at reads
    | some pairR =>
      obtain ⟨vr, afterR⟩ := pairR
      simp only [readR, Pure.pure, Option.some.injEq, Prod.mk.injEq] at reads
      obtain ⟨rfl, rfl⟩ := reads
      obtain ⟨pureL, blockL, pcL, keptL, matchedL⟩ := readValue_virtual_inv pure readL
      obtain ⟨pureR, blockR, pcR, keptR, matchedR⟩ := readValue_virtual_inv pureL readR
      obtain ⟨-, argL⟩ := emitRead_bits emittedL agree matchedL
      obtain ⟨-, argR⟩ := emitRead_bits emittedR (agree.mono keptL) matchedR
      obtain ⟨rfl, x, y, rfl, rfl, range, rfl⟩ : a = .add ∧ ∃ x y : Int, vl = .scalar (.int t x) ∧ vr = .scalar (.int t y) ∧
          t.InRange (x + y) ∧ result = .scalar (.int t (x + y)) :=
        arithmetic_executed executed arith scalar
      simp only [decodeDest, List.map_nil, Bool.false_or, ↓reduceIte] at unchanged writes
      rw [← unchanged, applyOperation_pure_eq pureR] at writes
      obtain ⟨pureStored, blockStored, pcStored, defined, others⟩ := writeParams_one_reg_inv l.entry pureR writes
      have machine : step (LLVMMachine.body items) ⟨s.block, .instruction (.bin (.register dst.id) .add (.integer (Width.ofCore t)) lhs' rhs') :: rest', s.env⟩ =
          some (.inl ⟨s.block, rest', s.env.set (.register dst.id) (bits (.scalar (.int t (x + y))))⟩) := by
        simp only [step, compute, LLVMMachine.arithmetic, width, argL, argR, Option.map_some, width_ofCore, bits, bits_add]
      refine ⟨⟨pureStored.frame, pureStored.callers, pureStored.exhausted, by simp [pureStored.effects], pureStored.materialized,
        pureStored.zeroValues, pureStored.addressIds, pureStored.movedFields, pureStored.bytes⟩,
        blockStored.trans (blockR.trans blockL), congrArg (· + 1) (pcStored.trans (pcR.trans pcL)), _, 1, Nat.zero_lt_one, .one machine, ?_⟩
      exact agree.set range defined fun r other u h => keptL r u (keptR r u ((others r other).symm.trans h))

private theorem follow_overflow (l : Layout bir items) {p p' : MemoryRegisters (sliceLanguage slice) profile} {s : State} {rest' : List Item}
    {t : IntTy} {dst : SSAValue (sliceLanguage slice).operands.Ty ((sliceLoweringLanguage slice).intTy t)}
    {flag : SSAValue (sliceLanguage slice).operands.Ty (sliceLoweringLanguage slice).bool}
    {lhs rhs : SSARead (sliceLanguage slice).operands.Ty (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)}
    {lhs' rhs' : Argument} (different : dst.id ≠ flag.id) (pure : FramePure bir p) (agree : Agree l.base p s.env)
    (emittedL : emitRead (sliceLanguage slice) lhs = .ok lhs') (emittedR : emitRead (sliceLanguage slice) rhs = .ok rhs')
    (outcome : (collapsed (language := sliceLanguage slice) bir).InstructionStepWith p p' false true
      (decodeInst l.base (.addWithOverflow t (.reg dst) (.reg flag) lhs rhs)) false) :
    Follows l p' s [.instruction (.call (some (.overflow dst.id)) (.overflowPair (Width.ofCore t)) (.overflow .add t)
          [(.integer (Width.ofCore t), lhs'), (.integer (Width.ofCore t), rhs')]),
        .instruction (.extract (.register dst.id) (.overflowPair (Width.ofCore t)) (.overflow dst.id) 0),
        .instruction (.extract (.register flag.id) (.overflowPair (Width.ofCore t)) (.overflow dst.id) 1)]
      rest' p.instruction p.block := by
  obtain ⟨_, _, _, vl, afterL, vr, afterR, x, y, stored, readL, readR, shapeL, shapeR, writes, rfl⟩ := outcome
  change vl = .scalar (.int t x) at shapeL
  change vr = .scalar (.int t y) at shapeR
  subst shapeL shapeR
  obtain ⟨pureL, blockL, pcL, keptL, matchedL⟩ := readValue_virtual_inv pure readL
  obtain ⟨pureR, blockR, pcR, keptR, matchedR⟩ := readValue_virtual_inv pureL readR
  obtain ⟨rangeL, argL⟩ := emitRead_bits emittedL agree matchedL
  obtain ⟨rangeR, argR⟩ := emitRead_bits emittedR (agree.mono keptL) matchedR
  obtain ⟨pureStored, blockStored, pcStored, sum, overflowed, others⟩ := writeParams_two_regs_inv l.entry pureR different writes
  have small := toBits_lt t (wrapping t .add x y)
  have paired := overflowAdd_eq rangeL rangeR
  rw [show toBits t x = value s.env lhs' from argL.symm, show toBits t y = value s.env rhs' from argR.symm] at paired
  have positive : 0 < 2 ^ t.bits := Nat.two_pow_pos _
  let env1 := s.env.set (.overflow dst.id) (overflowAdd t (value s.env lhs') (value s.env rhs'))
  have agree1 : Agree l.base p env1 := fun r u h => by
    have old := agree r u h
    exact ⟨old.1, by rw [← old.2]; simp [env1, Env.set]⟩
  have low : env1 (.overflow dst.id) % 2 ^ (Width.ofCore t).bits = toBits t (wrapping t .add x y) := by
    simp only [env1, Env.set, ↓reduceIte, paired, width_ofCore, Nat.add_mul_mod_self_left, Nat.mod_eq_of_lt small]
  have high : env1 (.overflow dst.id) / 2 ^ (Width.ofCore t).bits = if checked t .add x y = .error .overflow then 1 else 0 := by
    simp only [env1, Env.set, ↓reduceIte, paired, width_ofCore, Nat.add_mul_div_left _ _ positive, Nat.div_eq_of_lt small, Nat.zero_add]
  let env2 := env1.set (.register dst.id) (toBits t (wrapping t .add x y))
  let env3 := env2.set (.register flag.id) (if checked t .add x y = .error .overflow then 1 else 0)
  refine ⟨⟨pureStored.frame, pureStored.callers, pureStored.exhausted, pureStored.effects, pureStored.materialized,
    pureStored.zeroValues, pureStored.addressIds, pureStored.movedFields, pureStored.bytes⟩,
    blockStored.trans (blockR.trans blockL), congrArg (· + 1) (pcStored.trans (pcR.trans pcL)), env3, 3, by decide, ?_, ?_⟩
  · let first : Item := .instruction (.extract (.register dst.id) (.overflowPair (Width.ofCore t)) (.overflow dst.id) 0)
    let second : Item := .instruction (.extract (.register flag.id) (.overflowPair (Width.ofCore t)) (.overflow dst.id) 1)
    refine Moves.trans (Moves.trans (Moves.one (next := ⟨s.block, first :: second :: rest', env1⟩) ?_)
      (Moves.one (next := ⟨s.block, second :: rest', env2⟩) ?_)) (Moves.one ?_)
    · rfl
    · exact congrArg (fun v => some (Sum.inl (State.mk s.block (second :: rest') (env1.set (.register dst.id) v)))) low
    · have kept : env2 (.overflow dst.id) = env1 (.overflow dst.id) := by simp [env2, Env.set]
      exact congrArg (fun v => some (Sum.inl (State.mk s.block rest' (env2.set (.register flag.id) v))))
        ((congrArg (· / 2 ^ (Width.ofCore t).bits) kept).trans high)
  · intro r u h
    change AList.lookup stored.virtualValues ⟨l.base + r⟩ = some u at h
    by_cases isFlag : r = flag.id
    · subst isFlag
      rw [overflowed] at h
      cases Option.some.inj h
      refine ⟨trivial, ?_⟩
      change env3 (.register flag.id) = if decide _ = true then 1 else 0
      simp [env3, Env.set]
    · by_cases isDst : r = dst.id
      · subst isDst
        rw [sum] at h
        cases Option.some.inj h
        refine ⟨Concrete.Interfaces.wrapping_add_inRange t x y, ?_⟩
        change env3 (.register dst.id) = toBits t _
        simp [env3, env2, Env.set, different]
      · rw [others r isDst isFlag] at h
        have old := agree1 r u (keptL r u (keptR r u h))
        exact ⟨old.1, by rw [← old.2]; simp [env3, env2, Env.set, isDst, isFlag]⟩

/-- The registers a block's phis assign. -/
private theorem assign_spec {params : List (Sigma (SSAValue (sliceLanguage slice).operands.Ty))} {values : List (Local × Nat)} {env : Env}
    (distinct : (params.map fun q => q.2.id).Nodup) (count : values.length = params.length)
    (names : ∀ (k : Nat) param, params[k]? = some param → ∃ w, values[k]? = some (.register param.2.id, w)) :
    (∀ (k : Nat) param w, params[k]? = some param → values[k]? = some (.register param.2.id, w) →
      env.assign values (.register param.2.id) = w) ∧
    (∀ r, (∀ q ∈ params, q.2.id ≠ r) → env.assign values (.register r) = env (.register r)) := by
  have named : ∀ e ∈ values, ∃ (k : Nat) (param : _), params[k]? = some param ∧ values[k]? = some e ∧ e.1 = .register param.2.id := by
    intro e member
    obtain ⟨k, at'⟩ := List.mem_iff_getElem?.mp member
    have below : k < params.length := count ▸ (List.getElem?_eq_some_iff.mp at').1
    obtain ⟨w, at''⟩ := names k _ (List.getElem?_eq_getElem below)
    exact ⟨k, _, List.getElem?_eq_getElem below, at', by rw [Option.some.inj (at'.symm.trans at'')]⟩
  refine ⟨fun k param w atK valueK => ?_, fun r absent => ?_⟩
  · unfold Env.assign
    cases found : values.find? (·.1 = .register param.2.id) with
    | none => exact (List.find?_eq_none.mp found _ (List.mem_of_getElem? valueK) (by simp)).elim
    | some e =>
      obtain ⟨k', param', atK', valueK', name⟩ := named e (List.mem_of_find?_eq_some found)
      have same : param'.2.id = param.2.id := Local.register.inj (name.symm.trans (by simpa using List.find?_some found))
      have : k' = k := by
        refine (List.Nodup.getElem?_inj (xs := params.map fun q => q.2.id) ?_ distinct).mp ?_
        · rw [List.length_map]; exact (List.getElem?_eq_some_iff.mp atK').1
        · rw [List.getElem?_map, List.getElem?_map, atK, atK']; exact congrArg some same
      subst this
      rw [valueK] at valueK'
      cases Option.some.inj valueK'
      rfl
  · unfold Env.assign
    cases found : values.find? (·.1 = .register r) with
    | none => rfl
    | some e =>
      obtain ⟨k', param', atK', _, name⟩ := named e (List.mem_of_find?_eq_some found)
      exact (absent param' (List.mem_of_getElem? atK')
        (Local.register.inj (name.symm.trans (by simpa using List.find?_some found)))).elim

/-- Taking an edge, the machine enters the target block and its registers agree. -/
private theorem follow_edge (l : Layout bir items) {st p' : MemoryRegisters (sliceLanguage slice) profile} {s : State} {t : Nat}
    {edge : CFGEdge (Operand slice)} (pure : FramePure bir st) (agree : Agree l.base st s.env)
    (look : AList.lookup (EmitLLVM.blockIndexTable l.blocks) edge.target = some t)
    (taken : ∀ blk, l.blocks[t]? = some blk → blk.params ≠ [] →
      (blk.id, s.block, edge.arguments) ∈ l.edges ∧ ∀ other, (blk.id, s.block, other) ∈ l.edges → other = edge.arguments)
    (transfer : (collapsed (language := sliceLanguage slice) bir).Transfer
      ⟨edge.target, edge.arguments.map (BIR.operand l.base)⟩ st p' false) :
    ∃ next, LLVMMachine.enter (LLVMMachine.body items) s (.block t) = some next ∧ Rel l p' next := by
  obtain ⟨blk, at', id⟩ := lookup_index look
  obtain ⟨vals, afterRead, target, reads, fetched, _, writes⟩ := transfer
  rw [l.blockAt (p := {st with block := edge.target}) pure.frame at' id.symm] at fetched
  cases Option.some.inj fetched
  obtain ⟨pureRead, _, _, readCount, keptRead, readValues⟩ := readOperands_virtual_inv pure reads
  have pureStart : FramePure bir {afterRead with block := edge.target, instruction := 0} :=
    ⟨pureRead.frame, pureRead.callers, pureRead.exhausted, pureRead.effects, pureRead.materialized, pureRead.zeroValues,
      pureRead.addressIds, pureRead.movedFields, pureRead.bytes⟩
  have distinct := (formation_of_wf l.wf).params_nodup (ValidateEmit.alist_lookup_mem l.entry) blk
    (l.stored blk (List.mem_of_getElem? at')).1
  obtain ⟨pureEnd, blockEnd, pcEnd, valueCount, assigned, others⟩ := writeParams_regs_inv l.entry pureStart distinct writes
  obtain ⟨phis, rest, entered, place, phiCount, each⟩ := l.enter (s := s) (args := edge.arguments) at'
    (fun some' => (taken blk at' some').1) (fun some' => (taken blk at' some').2)
  obtain ⟨set, kept⟩ := assign_spec (env := s.env) distinct phiCount fun k param found => by
    obtain ⟨_, _, _, _, value⟩ := each k param found
    exact ⟨_, value⟩
  refine ⟨_, entered, pureEnd, ⟨t, blk, at', blockEnd.trans id.symm, rfl, by rw [pcEnd]; exact Nat.zero_le _, by rw [pcEnd]; exact place⟩, ?_⟩
  intro r u h
  by_cases isParam : ∃ q ∈ blk.params, q.2.id = r
  · obtain ⟨param, member, rfl⟩ := isParam
    obtain ⟨k, atK⟩ := List.mem_iff_getElem?.mp member
    obtain ⟨read, arg, atRead, emitted, value⟩ := each k param atK
    have below : k < vals.length := valueCount ▸ (List.getElem?_eq_some_iff.mp atK).1
    have atVal := List.getElem?_eq_getElem below
    rw [assigned k param _ atK atVal] at h
    cases Option.some.inj h
    have matched := readValues k read _ atRead atVal
    obtain ⟨range, bitsEq⟩ := emitRead_bits emitted agree (by obtain ⟨_, read⟩ := read; cases read <;> exact matched)
    exact ⟨range, (set k param _ atK value).trans bitsEq⟩
  · have absent : ∀ q ∈ blk.params, q.2.id ≠ r := fun q member same => isParam ⟨q, member, same⟩
    rw [others r absent] at h
    have old := agree r u (keptRead r u h)
    exact ⟨old.1, (kept r absent).trans old.2⟩

private theorem split_label {blocks : List (LowBlock slice)} {k : Nat} {sp : EmitLLVM.SplitEdge (sliceLoweringLanguage slice)}
    (at' : (splitsOf blocks)[k]? = some sp) : sp.splitIndex = blocks.length + k := ((splits_spec blocks).1 k sp at').1

/-- A real block's label stands only for that block's own edges. -/
private theorem direct_edge (l : Layout bir items) {j : Nat} {blk : LowBlock slice} (at' : l.blocks[j]? = some blk)
    {target : BlockId} {args : List (Operand slice)} :
    (target, Label.block j, args) ∈ l.edges ↔ Direct l.blocks blk ⟨target, args⟩ := by
  rw [mem_incoming]
  refine ⟨?_, fun direct => .inl ⟨j, blk, at', rfl, direct⟩⟩
  rintro (⟨i, other, atI, same, direct⟩ | ⟨sp, member, _, same, _⟩)
  · cases Label.block.inj same
    cases Option.some.inj (at'.symm.trans atI)
    exact direct
  · obtain ⟨k, atK⟩ := List.mem_iff_getElem?.mp member
    have := Label.block.inj same
    have below := (List.getElem?_eq_some_iff.mp at').1
    rw [split_label atK] at this
    omega

/-- A split block's label stands only for the edge it splits. -/
private theorem split_edge (l : Layout bir items) {k : Nat} {sp : EmitLLVM.SplitEdge (sliceLoweringLanguage slice)}
    (at' : (splitsOf l.blocks)[k]? = some sp) {target : BlockId} {args : List (Operand slice)} :
    (target, Label.block (l.blocks.length + k), args) ∈ l.edges ↔ target = sp.targetId ∧ args = sp.arguments := by
  rw [mem_incoming]
  constructor
  · rintro (⟨i, other, atI, same, _⟩ | ⟨sp', member, target, same, args⟩)
    · have := Label.block.inj same
      have below := (List.getElem?_eq_some_iff.mp atI).1
      omega
    · obtain ⟨k', atK⟩ := List.mem_iff_getElem?.mp member
      have := Label.block.inj same
      rw [split_label atK] at this
      cases Nat.add_left_cancel this
      cases Option.some.inj (at'.symm.trans atK)
      exact ⟨target, args⟩
  · rintro ⟨rfl, rfl⟩
    exact .inr ⟨sp, List.mem_of_getElem? at', rfl, by rw [split_label at'], rfl⟩

private theorem has_params (l : Layout bir items) {t : Nat} {blk : LowBlock slice} (at' : l.blocks[t]? = some blk)
    (some' : blk.params ≠ []) : EmitLLVM.targetHasParams l.blocks blk.id = true := by
  unfold EmitLLVM.targetHasParams
  cases found : l.blocks.find? (·.id == blk.id) with
  | none => exact (List.find?_eq_none.mp found blk (List.mem_of_getElem? at') (by simp)).elim
  | some other =>
    have same := block_eq_of_id_eq l.distinct (List.mem_of_find?_eq_some found) (List.mem_of_getElem? at')
      (by simpa using List.find?_some found)
    subst same
    cases h : other.params with
    | nil => exact (some' h).elim
    | cons => simp [h]

private theorem follow_jump (l : Layout bir items) {p p' : MemoryRegisters (sliceLanguage slice) profile} {s : State} {j : Nat}
    {blk : LowBlock slice} {edge : CFGEdge (Operand slice)} {term tail : List Item} (pure : FramePure bir p) (agree : Agree l.base p s.env)
    (at' : l.blocks[j]? = some blk) (here : s.block = .block j) (ending : blk.ending = .jump edge)
    (emitted : emitTerm (sliceLanguage slice) (EmitLLVM.blockIndexTable l.blocks) (splitsOf l.blocks) j blk.ending = .ok term)
    (rest : s.rest = term ++ tail)
    (transfer : (collapsed (language := sliceLanguage slice) bir).Transfer
      ⟨edge.target, edge.arguments.map (BIR.operand l.base)⟩ p p' false) :
    ∃ k next, 0 < k ∧ Moves (LLVMMachine.body items) k s next ∧ Rel l p' next := by
  rw [ending] at emitted
  unfold emitTerm at emitted
  dsimp only at emitted
  cases look : AList.lookup (EmitLLVM.blockIndexTable l.blocks) edge.target with
  | none => simp [look] at emitted
  | some t =>
    simp only [look, Except.ok.injEq] at emitted
    subst emitted
    obtain ⟨next, entered, rel⟩ := follow_edge l pure agree look (fun target atT _ => by
      obtain ⟨_, atT', id⟩ := lookup_index look
      cases Option.some.inj (atT.symm.trans atT')
      rw [id, here]
      refine ⟨(direct_edge l at').mpr (by unfold Direct; rw [ending]), fun other member => ?_⟩
      have := (direct_edge l at').mp member
      unfold Direct at this
      rw [ending] at this
      exact congrArg CFGEdge.arguments this) transfer
    refine ⟨1, next, Nat.zero_lt_one, .one ?_, rel⟩
    unfold step
    rw [rest]
    simp only [List.cons_append, entered, Option.map_some]

private theorem follow_branch (l : Layout bir items) {p p' : MemoryRegisters (sliceLanguage slice) profile} {s : State} {j : Nat}
    {blk : LowBlock slice} {test : SSARead (sliceLanguage slice).operands.Ty (sliceLoweringLanguage slice).literal (sliceLoweringLanguage slice).bool}
    {yes no : CFGEdge (Operand slice)} {term tail : List Item} (pure : FramePure bir p) (agree : Agree l.base p s.env)
    (at' : l.blocks[j]? = some blk) (here : s.block = .block j) (ending : blk.ending = .branch test yes no)
    (emitted : emitTerm (sliceLanguage slice) (EmitLLVM.blockIndexTable l.blocks) (splitsOf l.blocks) j blk.ending = .ok term)
    (rest : s.rest = term ++ tail)
    (control : (collapsed (language := sliceLanguage slice) bir).ControlStep p p' (Collapse.birTerm bir l.base (.branch test yes no)) false) :
    ∃ k next, 0 < k ∧ Moves (LLVMMachine.body items) k s next ∧ Rel l p' next := by
  obtain ⟨v, after, flag, read, tested, transfer⟩ := control
  obtain ⟨pureAfter, _, _, kept, matched⟩ := readValue_virtual_inv pure read
  have agreeAfter := agree.mono kept
  rw [ending] at emitted
  cases test with
  | literal lit =>
    cases (show (none : Option (sliceLanguage slice).operands.Val) = some v from matched)
  | value reg =>
    have flagBits : s.env (.register reg.id) = if flag then 1 else 0 := by
      have := (agree reg.id v matched).2
      rw [this]
      change EarlyValue at v
      cases v with
      | other => cases tested
      | scalar v =>
        cases v <;> first | (cases tested; done) | (cases Option.some.inj tested; rfl)
    unfold emitTerm at emitted
    dsimp only at emitted
    cases lookYes : AList.lookup (EmitLLVM.blockIndexTable l.blocks) yes.target with
    | none => simp [lookYes] at emitted
    | some t =>
      cases lookNo : AList.lookup (EmitLLVM.blockIndexTable l.blocks) no.target with
      | none => simp [lookYes, lookNo] at emitted
      | some t' =>
        simp only [lookYes, lookNo, Pure.pure, Except.pure, Except.ok.injEq] at emitted
        subst emitted
        -- A taken edge of this branch that no split block stands for.
        have whole (edge : CFGEdge (Operand slice)) (t : Nat) (look : AList.lookup (EmitLLVM.blockIndexTable l.blocks) edge.target = some t)
            (direct : Direct l.blocks blk edge)
            (moved : (collapsed (language := sliceLanguage slice) bir).Transfer
              ⟨edge.target, edge.arguments.map (BIR.operand l.base)⟩ after p' false) :
            ∃ next, LLVMMachine.enter (LLVMMachine.body items) s (.block t) = some next ∧ Rel l p' next := by
          refine follow_edge l pureAfter agreeAfter look (fun target atT some' => ?_) moved
          obtain ⟨_, atT', id⟩ := lookup_index look
          cases Option.some.inj (atT.symm.trans atT')
          have params := has_params l atT some'
          rw [id] at params
          rw [id, here]
          refine ⟨(direct_edge l at').mpr direct, fun other member => ?_⟩
          have found := (direct_edge l at').mp member
          unfold Direct at found direct
          rw [ending] at found direct
          rcases direct with rfl | ⟨alone, rfl⟩
          · rcases found with same | ⟨alone, same⟩
            · exact congrArg CFGEdge.arguments same
            · have target := congrArg CFGEdge.target same
              exact (alone ⟨target, params⟩).elim
          · rcases found with same | ⟨_, same⟩
            · have target : yes.target = edge.target := (congrArg CFGEdge.target same).symm
              exact (alone ⟨target, by rw [target]; exact params⟩).elim
            · exact congrArg CFGEdge.arguments same
        cases flag with
        | true =>
          obtain ⟨next, entered, rel⟩ := whole yes t lookYes (by unfold Direct; rw [ending]; exact .inl rfl) transfer
          refine ⟨1, next, Nat.zero_lt_one, .one ?_, rel⟩
          unfold step
          rw [rest]
          simp [flagBits, entered]
        | false =>
          rcases splits_find at' ending lookYes with ⟨splits, k, sp, atK, found, index, targetIndex, targetId, args⟩ | ⟨alone, found⟩
          · obtain ⟨rest', split⟩ := l.enter_split (s := s) atK
            have first : step (LLVMMachine.body items) s = some (.inl ⟨.block (l.blocks.length + k),
                .terminator (.branch (.block sp.targetIndex)) :: rest', s.env⟩) := by
              unfold step
              rw [rest, found]
              simp [flagBits, index, split]
            obtain ⟨next, entered, rel⟩ := follow_edge l (s := ⟨.block (l.blocks.length + k),
                .terminator (.branch (.block sp.targetIndex)) :: rest', s.env⟩) pureAfter agreeAfter
              (edge := no) (t := t) (splits.1 ▸ lookYes) (fun target atT _ => by
                obtain ⟨_, atT', id⟩ := lookup_index (splits.1 ▸ lookYes)
                cases Option.some.inj (atT.symm.trans atT')
                refine ⟨(split_edge l atK).mpr ⟨id.trans (splits.1.symm.trans targetId.symm), args.symm⟩, fun other member => ?_⟩
                exact ((split_edge l atK).mp member).2.trans args) transfer
            refine ⟨2, next, by decide, Moves.trans (.one first) (.one ?_), rel⟩
            unfold step
            dsimp only
            rw [targetIndex] at entered ⊢
            rw [entered, Option.map_some]
          · obtain ⟨next, entered, rel⟩ := whole no t' lookNo (by unfold Direct; rw [ending]; exact .inr ⟨alone, rfl⟩) transfer
            refine ⟨1, next, Nat.zero_lt_one, .one ?_, rel⟩
            unfold step
            rw [rest, found]
            simp [flagBits, entered]

private theorem llvmType_form (ty : (sliceLanguage slice).operands.Ty) :
    (∃ w, llvmType (sliceLanguage slice) ty = .integer w) ∨ llvmType (sliceLanguage slice) ty = .flag := by
  unfold llvmType
  split <;> first | exact .inl ⟨_, rfl⟩ | exact .inr rfl

/-- What the returned word shows, with the launcher's diagnostic lines. -/
private def Shows (lines : List String) (word : Nat) (o : ConcreteSpec.Transition.Observation) : Prop :=
  (word < 256 ∧ o = .returned (UInt8.ofNat word) ByteArray.empty) ∨
    (256 ≤ word ∧ ∃ kind site, lines[word - 256]? = some (renderTrapLine kind site) ∧
      o = .trapped 134 kind site (renderTrapLine kind site).toUTF8)

private theorem Shows.unique {lines : List String} {word : Nat} {o o' : ConcreteSpec.Transition.Observation} (h : Shows lines word o)
    (h' : Shows lines word o') : o = o' := by
  rcases h with ⟨low, rfl⟩ | ⟨high, kind, site, line, rfl⟩ <;> rcases h' with ⟨low', rfl⟩ | ⟨high', kind', site', line', rfl⟩
  · rfl
  · omega
  · omega
  · obtain ⟨rfl, rfl⟩ := Concrete.NativeImage.Arm64Process.renderTrapLine_inj (Option.some.inj (line.symm.trans line'))
    rfl

private theorem mapM_line {α β : Type} {f : α → Option β} : ∀ {xs : List α} {ys : List β} {i : Nat} {x : α} {y : β},
    xs.mapM f = some ys → xs[i]? = some x → f x = some y → ys[i]? = some y
  | a :: xs, ys, i, x, y, h, at', made => by
    simp only [List.mapM_cons, bind, Option.bind] at h
    cases first : f a with
    | none => simp [first] at h
    | some b =>
      cases rest : xs.mapM f with
      | none => simp [first, rest] at h
      | some bs =>
        simp only [first, rest, pure, Option.some.injEq] at h
        subst h
        cases i with
        | zero =>
          cases Option.some.inj at'
          exact first.symm.trans made
        | succ i => exact mapM_line (xs := xs) (ys := bs) (i := i) rest at' made

private theorem follow_result (l : Layout bir items) {p : MemoryRegisters (sliceLanguage slice) profile} {s : State} {o : ConcreteSpec.Transition.Observation}
    {lines : List String} (within : bir.sites.size ≤ LCBInput.trapCapacity)
    (diagnostics : bir.sites.toList.mapM (·.diagnosticLine bir.project) = some lines)
    (rel : Rel l p s) (result : (collapsed (language := sliceLanguage slice) bir).hostedResult p = some o) :
    ∃ fuel word, run (LLVMMachine.body items) fuel s = some word ∧ Shows lines word o := by
  obtain ⟨pure, ⟨j, blk, at', sameBlock, here, le, place⟩, agree⟩ := rel
  have stored := (l.stored blk (List.mem_of_getElem? at')).1
  have fetched := l.blockAt pure.frame at' sameBlock
  have ready := firstUnsupported_collapseStorageReady l.supported _ (ValidateEmit.alist_lookup_mem l.entry) _ stored
  have length := Collapse.birBody_length (language := sliceLanguage slice) l.base blk.body ready
  unfold Memory.hostedResult at result
  cases terminal : (collapsed (language := sliceLanguage slice) bir).terminalObservation p with
  | none => rw [terminal] at result; cases result
  | some shown =>
    rw [terminal] at result
    unfold Memory.terminalObservation at terminal
    rw [pure.exhausted, fetched] at terminal
    simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind, Collapse.birBlock] at terminal
    have atEnd : p.instruction = blk.body.length := by
      rcases Nat.lt_or_eq_of_le le with below | same
      · exfalso
        have found := List.getElem?_eq_getElem below
        obtain ⟨its, _, emitted, _⟩ := place.inst found
        generalize blk.body[p.instruction] = op at found emitted
        rcases emitInst_shape emitted with ⟨_, _, _, _, _, _, _, _, clear, rfl, _⟩ |
          ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, _, clear, rfl, _⟩ | ⟨_, _, _, _, _, _, _, _, rfl, _⟩
        all_goals rw [Collapse.birBody_getElem_located _ _ ready found] at terminal
        all_goals dsimp only [decodeInst, decodeDest, Memory.instructionTrap, bind, Option.bind] at terminal
        case inr.inr => cases terminal
        all_goals
          split at terminal
          · cases terminal
          · rename_i _ trapped
            split at trapped
            · cases trapped
            · dsimp only at trapped
              rw [ValidateEmit.firstTrap_none_of_nonResidual clear] at trapped
              cases trapped
      · exact same
    have past : (Collapse.birBody (language := sliceLanguage slice) l.base blk.body)[p.instruction]? = none :=
      List.getElem?_eq_none (by rw [length, atEnd]; exact Nat.le_refl _)
    rw [past] at terminal
    simp only [atEnd, length, bne_self_eq_false, Bool.false_eq_true, ↓reduceIte] at terminal
    rw [atEnd] at place
    obtain ⟨term, tail, emitted, rest⟩ := place.ending
    cases ending : blk.ending with
    | jump => rw [ending] at terminal; cases terminal
    | branch => rw [ending] at terminal; cases terminal
    | ret returned =>
      rw [ending] at terminal emitted
      cases returned with
      | none => cases terminal
      | some pair =>
        obtain ⟨ty, arg⟩ := pair
        dsimp only [Collapse.birTerm, Option.map, BIR.operand, bind, Option.bind] at terminal
        split at terminal
        · cases terminal
        · cases read : (collapsed (language := sliceLanguage slice) bir).readValue p (BIR.registerRead l.base arg) with
          | none => rw [read] at terminal; cases terminal
          | some read' =>
            obtain ⟨v, after⟩ := read'
            rw [read] at terminal
            dsimp only at terminal
            split at terminal
            · cases terminal
            · cases hosted : (sliceLanguage slice).hostedResult (.returned v) with
              | none => rw [hosted] at terminal; cases terminal
              | some outcome =>
                rw [hosted] at terminal
                dsimp only at terminal
                cases outcome with
                | trapped => cases terminal
                | returned code =>
                  cases Option.some.inj terminal
                  cases Option.some.inj result
                  obtain ⟨n, rfl, low, high, same⟩ : ∃ n : Int, v = .scalar (.int .u8 n) ∧ 0 ≤ n ∧ n < 256 ∧ code.val = n.toNat := by
                    unfold CoreLanguage.hostedResult at hosted
                    cases v with
                    | other => cases hosted
                    | scalar v =>
                      cases v with
                      | int t n =>
                        cases t with
                        | u8 =>
                          dsimp only at hosted
                          split at hosted
                          · rename_i range
                            cases Option.some.inj hosted
                            exact ⟨n, rfl, range.1, range.2, rfl⟩
                          · cases hosted
                        | _ => cases hosted
                      | _ => cases hosted
                  cases argument : emitRead (sliceLanguage slice) arg with
                  | error => simp [emitTerm, argument, bind, Except.bind] at emitted
                  | ok arg' =>
                    have shown := (emitRead_bits argument agree (readValue_virtual_inv pure read).2.2.2.2).2
                    have word : value s.env arg' = n.toNat := by
                      rw [shown]
                      change (n % 2 ^ 8).toNat = n.toNat
                      rw [Int.emod_eq_of_lt low (by simpa using high)]
                    have small : n.toNat < 256 := by omega
                    have small' : n.toNat % 2 ^ width (.integer .u32) = n.toNat := Nat.mod_eq_of_lt (Nat.lt_of_lt_of_le small (by decide))
                    have shows : Shows lines n.toNat (.returned (UInt8.ofNat code.val) ByteArray.empty) := .inl ⟨small, by rw [same]⟩
                    refine ⟨2, n.toNat, ?_, shows⟩
                    simp only [emitTerm, argument, bind, Except.bind, Pure.pure, Except.pure] at emitted
                    have stored (env : Env) (name : Local) : value env (.local name) = env name := rfl
                    have form := llvmType_form (slice := slice) ty
                    split at emitted <;> cases Except.ok.inj emitted
                    case h_5 notWord notLong notInteger notFlag =>
                      rcases form with ⟨w, integer⟩ | flag
                      · exact (notInteger w integer).elim
                      · exact (notFlag flag).elim
                    all_goals simp [run, step, rest, compute, stored, Env.set, word, small']
    | trap slot =>
      rw [ending] at terminal emitted
      dsimp only [Collapse.birTerm] at terminal
      cases site : bir.sites[slot.index]? with
      | none => rw [site] at terminal; cases terminal
      | some entry =>
        rw [site] at terminal
        dsimp only at terminal
        rw [show (sliceLanguage slice).hostedResult (.trapped entry.kind entry.origin.operation) =
          some (.trapped entry.kind entry.origin.operation) from rfl] at terminal
        dsimp only at terminal
        cases Option.some.inj terminal
        dsimp only [bind, Option.bind] at result
        rw [fetched] at result
        dsimp only [Collapse.birBlock] at result
        rw [past] at result
        dsimp only at result
        rw [ending] at result
        dsimp only [Collapse.birTerm] at result
        rw [site] at result
        dsimp only at result
        rw [show (collapsed (language := sliceLanguage slice) bir).project = bir.project from rfl] at result
        cases resolved : runtimeSite bir.project entry.origin with
        | none => rw [resolved] at result; cases result
        | some found =>
          rw [resolved] at result
          dsimp only [Pure.pure] at result
          cases Option.some.inj result
          have below := (Array.getElem?_eq_some_iff.mp site).1
          have line : lines[slot.index]? = some (renderTrapLine entry.kind found) :=
            mapM_line diagnostics (by rw [Array.getElem?_toList]; exact site) (by rw [TrapEntry.diagnosticLine, resolved]; rfl)
          cases Except.ok.inj emitted
          refine ⟨1, 256 + slot.index, ?_, .inr ⟨by omega, entry.kind, found, by rw [Nat.add_sub_cancel_left]; exact line, ?_⟩⟩
          · simp only [run, step, rest, List.cons_append, value]
            exact congrArg some (trapWord_eq (Nat.lt_of_lt_of_le below within))
          · rw [trapDiagnostic_origin, resolved]; rfl

/-- One BIR step is one or more machine steps. -/
private theorem Rel.step {l : Layout bir items} {p p' : MemoryRegisters (sliceLanguage slice) profile} {s : State}
    (rel : Rel l p s) (tick : (BIR.Execution (language := sliceLanguage slice)).step bir p p') (running : p'.resourceExhausted = false) :
    ∃ k next, 0 < k ∧ Moves (LLVMMachine.body items) k s next ∧ Rel l p' next := by
  obtain ⟨pure, ⟨j, blk, at', sameBlock, here, le, place⟩, agree⟩ := rel
  have stored := (l.stored blk (List.mem_of_getElem? at')).1
  have fetched := l.blockAt pure.frame at' sameBlock
  have ready := firstUnsupported_collapseStorageReady l.supported _ (ValidateEmit.alist_lookup_mem l.entry) _ stored
  have length := Collapse.birBody_length (language := sliceLanguage slice) l.base blk.body ready
  have tick := (ValidateEmit.execution_step_iff_collapsed l.wf l.supported p p').mp tick
  change (collapsed (language := sliceLanguage slice) bir).Step p p' true at tick
  unfold Memory.Step at tick
  rw [pure.exhausted, running] at tick
  simp only [Bool.false_eq_true, ↓reduceIte] at tick
  obtain ⟨block, fetched', outcome⟩ := tick
  rw [fetched] at fetched'
  cases Option.some.inj fetched'
  simp only [Collapse.birBlock] at outcome
  cases found : blk.body[p.instruction]? with
  | some op =>
    obtain ⟨its, rest', emitted, rest, place'⟩ := place.inst found
    have below := (List.getElem?_eq_some_iff.mp found).1
    have close (follows : Follows l p' s its rest' p.instruction p.block) :
        ∃ k next, 0 < k ∧ Moves (LLVMMachine.body items) k s next ∧ Rel l p' next := by
      obtain ⟨pure', block', pc', env', k, positive, moves, agree'⟩ := follows
      refine ⟨k, ⟨s.block, rest', env'⟩, positive, ?_, pure', ⟨j, blk, at', block'.trans sameBlock, here, by omega, by rw [pc']; exact place'⟩, agree'⟩
      rw [← rest] at moves
      exact moves
    rcases emitInst_shape emitted with ⟨_, _, _, _, _, _, _, _, _, rfl, reads, rfl⟩ |
      ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, rfl, arith, scalar, readsL, readsR, rfl⟩ |
      ⟨_, _, _, _, _, _, _, _, rfl, readsL, readsR, rfl⟩
    all_goals rw [Collapse.birBody_getElem_located _ _ ready found] at outcome
    · exact close (follow_read l pure agree reads outcome)
    · exact close (follow_arith l pure agree arith scalar readsL readsR outcome)
    · exact close (follow_overflow l (pair_distinct (formation_of_wf l.wf) (ValidateEmit.alist_lookup_mem l.entry) stored
        (List.mem_of_getElem? found)) pure agree readsL readsR outcome)
  | none =>
    have past : (Collapse.birBody (language := sliceLanguage slice) l.base blk.body)[p.instruction]? = none := by
      rw [Collapse.birBody_getElem _ _ ready, found]; rfl
    rw [past] at outcome
    rw [outcome.1.trans length] at place
    obtain ⟨term, tail, emitted, rest⟩ := place.ending
    have control := outcome.2
    cases ending : blk.ending with
    | ret =>
      rw [ending] at control
      obtain ⟨_, _, _, _, _, callers, _⟩ := control
      rw [pure.callers] at callers
      cases callers
    | trap slot =>
      rw [ending] at control
      dsimp only [Collapse.birTerm, Memory.ControlStep] at control
      cases site : bir.sites[slot.index]? <;> rw [site] at control <;> exact control.elim
    | jump edge =>
      rw [ending] at control
      exact follow_jump l pure agree at' here ending emitted rest control
    | branch test yes no =>
      rw [ending] at control
      exact follow_branch l pure agree at' here ending emitted rest control

/-- The machine reaches the entry block with no register to agree on. -/
private theorem start_rel (l : Layout bir items) : ∃ k s, Moves (LLVMMachine.body items) k (start (LLVMMachine.body items)) s ∧
    Rel l (collapsed (language := sliceLanguage slice) bir).entryState s := by
  have atHead : l.blocks[0]? = some l.head := by rw [l.first]; rfl
  have nodes := (formation_of_wf l.wf).nodes _ _ _ (ValidateEmit.alist_lookup_mem l.entry)
  have graphAt := Collapse.graphAt_bir (language := sliceLanguage slice) l.entry nodes
  let p := (collapsed (language := sliceLanguage slice) bir).entryState
  have pure : FramePure bir p := ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
  have sameBlock : p.block = l.head.id := by
    change (((collapsed (language := sliceLanguage slice) bir).graphAt bir.entry).map CFG.entry).getD ⟨0⟩ = l.head.id
    rw [graphAt, l.headId]; rfl
  have pc : p.instruction = 0 := by
    change (((collapsed (language := sliceLanguage slice) bir).blockAt p).map fun b =>
      if b.params.length = 0 then 0 else b.body.length + 1).getD 0 = 0
    rw [l.blockAt pure.frame atHead sameBlock]
    simp [Collapse.birBlock, l.headParams]
  have close {s : State} (here : s.block = .block 0) (place : l.At 0 l.head 0 s.rest) : Rel l p s :=
    ⟨pure, ⟨0, l.head, atHead, sameBlock, here, by rw [pc]; exact Nat.zero_le _, by rw [pc]; exact place⟩, fun _ _ h => by cases h⟩
  by_cases preds : EmitLLVM.hasIncomingEdge l.blocks l.graph.entry = true
  · let branch : State := ⟨.entry, .terminator (.branch (.block 0)) ::
      (l.rows.flatten ++ (((splitsOf l.blocks).map splitRow).flatten ++ [.endFunction])), fun _ => 0⟩
    obtain ⟨values, rest, entered, place, _⟩ := l.enter (args := []) (s := branch)
      atHead (fun some' => (some' l.headParams).elim) (fun some' => (some' l.headParams).elim)
    have first : LLVMMachine.step (LLVMMachine.body items) (start (LLVMMachine.body items)) = some (.inl branch) := by
      unfold start LLVMMachine.step
      rw [l.code]
      simp [preds, branch]
    have second : LLVMMachine.step (LLVMMachine.body items) branch = some (.inl ⟨.block 0, rest, branch.env.assign values⟩) := by
      change (LLVMMachine.enter _ branch (.block 0)).map _ = _
      rw [entered]; rfl
    exact ⟨_, _, Moves.trans (.one first) (.one second), close rfl place⟩
  · obtain ⟨row, found, made⟩ := l.rowAt atHead
    obtain ⟨phis, insts, term, phisOk, instsOk, termOk, rfl⟩ := emitRow_inv made
    have noPhis : phis = [] := by
      unfold emitPhis at phisOk
      simpa [l.headParams, Pure.pure, Except.pure] using phisOk.symm
    obtain ⟨others, shape⟩ : ∃ others, l.rows = (.label (.block 0) :: (phis ++ insts.flatten ++ term)) :: others := by
      cases rows : l.rows with
      | nil => rw [rows] at found; cases found
      | cons _ others => rw [rows] at found; exact ⟨others, by rw [Option.some.inj found]⟩
    let rest := insts.flatten ++ (term ++ (others.flatten ++ (((splitsOf l.blocks).map splitRow).flatten ++ [.endFunction])))
    have first : LLVMMachine.step (LLVMMachine.body items) (start (LLVMMachine.body items)) =
        some (.inl ⟨.block 0, rest, fun _ => 0⟩) := by
      unfold start LLVMMachine.step
      rw [l.code]
      simp [preds, shape, noPhis, rest]
    exact ⟨1, _, .one first, close rfl ⟨insts, term, _, instsOk, termOk, rfl⟩⟩

end Steps

/-! ## A BIR's behaviors from its emitted module pair -/

/-- The behaviors of a BIR: each termination with its result and trace, each divergence up to the
same visible trace, and going wrong when a reachable state is stuck. -/
def Behaves {profile : Profile} (bir : BIR (sliceLoweringLanguage slice) profile) :
    Behavior (sliceLanguage slice).operands.Event → Prop
  | .terminates result trace => ∃ q, (BIR.Execution (language := sliceLanguage slice)).finite bir q ∧
      (BIR.Execution (language := sliceLanguage slice)).result bir q result ∧
      (BIR.Execution (language := sliceLanguage slice)).trace bir q = trace
  | .diverges trace => ∃ run, (BIR.Execution (language := sliceLanguage slice)).diverges bir run ∧
      SameInfiniteTrace (fun i => (BIR.Execution (language := sliceLanguage slice)).trace bir (run i)) trace
  | .wrong => ∃ q, (BIR.Execution (language := sliceLanguage slice)).stuck bir q

section Runs

variable {profile : Profile} {bir : BIR (sliceLoweringLanguage slice) profile} {items : List Item}

private theorem finite_rel (l : Layout bir items) {q : MemoryRegisters (sliceLanguage slice) profile}
    (finite : (BIR.Execution (language := sliceLanguage slice)).finite bir q) :
    ∃ k s, Moves (LLVMMachine.body items) k (start (LLVMMachine.body items)) s ∧ Rel l q s := by
  obtain ⟨a, initial, path⟩ := finite
  have reached : (BIR.Execution (language := sliceLanguage slice)).finite bir a := ⟨a, initial, .nil _⟩
  have related : ∃ k s, Moves (LLVMMachine.body items) k (start (LLVMMachine.body items)) s ∧ Rel l a s := by
    rw [(ValidateEmit.execution_initial_iff_collapsed l.wf l.supported a).mp initial]
    exact start_rel l
  clear initial
  induction path with
  | nil => exact related
  | cons tick _ ih =>
    obtain ⟨start', initial', path'⟩ := reached
    have reached' : (BIR.Execution (language := sliceLanguage slice)).finite bir _ := ⟨start', initial', path'.snoc tick⟩
    obtain ⟨k, s, moves, rel⟩ := related
    obtain ⟨k', s', _, moves', rel'⟩ := rel.step tick (NoExhaustion.finite_running l.wf l.supported reached')
    exact ih reached' ⟨_, _, moves.trans moves', rel'⟩

/-- A terminating run halts the machine on a word that shows its result; its trace is the result's
diagnostic. -/
private theorem halts (l : Layout bir items) {q : MemoryRegisters (sliceLanguage slice) profile} {o : ConcreteSpec.Transition.Observation}
    {lines : List String} (within : bir.sites.size ≤ LCBInput.trapCapacity)
    (diagnostics : bir.sites.toList.mapM (·.diagnosticLine bir.project) = some lines)
    (finite : (BIR.Execution (language := sliceLanguage slice)).finite bir q)
    (result : (BIR.Execution (language := sliceLanguage slice)).result bir q o) :
    ∃ word, Halts items word ∧ Shows lines word o ∧
      (BIR.Execution (language := sliceLanguage slice)).trace bir q = o.stderr.data.toList.map .stderr := by
  obtain ⟨k, s, moves, rel⟩ := finite_rel l finite
  have hosted := (ValidateEmit.execution_result_iff_collapsed l.wf l.supported q o).mp result
  obtain ⟨fuel, word, halts, shows⟩ := follow_result l within diagnostics rel hosted
  refine ⟨word, ⟨fuel + k, by rw [moves]; exact halts⟩, shows, ?_⟩
  rw [ValidateEmit.execution_trace_eq_collapsed l.wf l.supported, Memory.execution_trace_eq, hosted, rel.pure.effects]
  rfl

/-- A diverging run never halts the machine, and has no trace. -/
private theorem never_halts (l : Layout bir items) {run' : Nat → MemoryRegisters (sliceLanguage slice) profile}
    (diverges : (BIR.Execution (language := sliceLanguage slice)).diverges bir run') :
    (∀ word, ¬ Halts items word) ∧ ∀ i, (BIR.Execution (language := sliceLanguage slice)).trace bir (run' i) = [] := by
  have path : ∀ i, Steps ((BIR.Execution (language := sliceLanguage slice)).step bir) (run' 0) (run' i) := by
    intro i
    have from' : ∀ n j, Steps ((BIR.Execution (language := sliceLanguage slice)).step bir) (run' j) (run' (j + n)) := by
      intro n
      induction n with
      | zero => exact fun j => .nil _
      | succ n ih =>
        intro j
        have := ih (j + 1)
        rw [Nat.add_right_comm] at this
        exact .cons (diverges.2 j) this
    simpa using from' i 0
  have finite (i : Nat) : (BIR.Execution (language := sliceLanguage slice)).finite bir (run' i) := ⟨run' 0, diverges.1, path i⟩
  constructor
  · rintro word ⟨fuel, halts⟩
    have never : ∀ fuel i s, Rel l (run' i) s → run (LLVMMachine.body items) fuel s ≠ some word := by
      intro fuel
      induction fuel using Nat.strongRecOn with
      | ind fuel ih =>
        intro i s rel halts
        obtain ⟨k, s', positive, moves, rel'⟩ := rel.step (diverges.2 i) (NoExhaustion.finite_running l.wf l.supported (finite (i + 1)))
        obtain ⟨less, below, halts'⟩ := moves.shorter positive halts
        exact ih less below (i + 1) s' rel' halts'
    obtain ⟨k, s, moves, rel⟩ := finite_rel l (finite 0)
    refine never fuel 0 s rel ?_
    rw [← moves]
    exact run_mono halts k
  · intro i
    obtain ⟨_, _, _, rel⟩ := finite_rel l (finite i)
    have silent := (Collapse.hostedResult_eq l.wf l.supported (run' i)).symm.trans
      (RegView.hostedResult_none_of_step (BIR.execution_step_iff.mp (diverges.2 i)))
    rw [ValidateEmit.execution_trace_eq_collapsed l.wf l.supported, Memory.execution_trace_eq, silent, rel.pure.effects]
    rfl

/-- A safe program terminates or diverges. -/
private theorem terminates_or_diverges (safe : ProgramSafe (BIR.Execution (language := sliceLanguage slice)) bir) :
    (∃ q o, (BIR.Execution (language := sliceLanguage slice)).finite bir q ∧
      (BIR.Execution (language := sliceLanguage slice)).result bir q o) ∨
    ∃ run, (BIR.Execution (language := sliceLanguage slice)).diverges bir run := by
  let source := BIR.Execution (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) (profile := profile)
  by_cases ends : ∃ q o, source.finite bir q ∧ source.result bir q o
  · exact .inl ends
  · right
    have onward : ∀ q : {q // source.finite bir q}, ∃ q' : {q // source.finite bir q}, source.step bir q.1 q'.1 := by
      rintro ⟨q, finite⟩
      apply Classical.byContradiction
      intro blocked
      refine safe q ⟨finite, fun next tick => blocked ⟨⟨next, ?_⟩, tick⟩, fun o result => ends ⟨q, o, finite, result⟩⟩
      obtain ⟨a, initial, path⟩ := finite
      exact ⟨a, initial, path.snoc tick⟩
    obtain ⟨first, initial⟩ := source.initialized bir
    let walk : Nat → {q // source.finite bir q} := fun n =>
      Nat.rec ⟨first, first, initial, .nil _⟩ (fun _ q => Classical.choose (onward q)) n
    exact ⟨fun n => (walk n).1, initial, fun i => Classical.choose_spec (onward (walk i))⟩

end Runs

/-! ## The bytes determine the behaviors -/

/-- The bytes of a diagnostic line's constant. -/
private def siteBytes : Item → Option ByteArray
  | .constant (.site _) bytes => some bytes
  | _ => none

private theorem siteBytes_constants : ∀ (n : Nat) (lines : List String),
    ((Backend.Runtime.indexedFrom n lines).map fun p => Item.constant (.site p.1) p.2.toUTF8).filterMap siteBytes =
      lines.map String.toUTF8
  | _, [] => rfl
  | n, line :: lines => congrArg (line.toUTF8 :: ·) (siteBytes_constants (n + 1) lines)

private theorem siteBytes_none {α : Type} {f : α → List Item} (none : ∀ x, (f x).filterMap siteBytes = []) :
    ∀ xs : List α, (xs.flatMap f).filterMap siteBytes = []
  | [] => rfl
  | x :: xs => by rw [List.flatMap_cons, List.filterMap_append, none, siteBytes_none none xs]; rfl

private theorem launcher_lines {lines lines' : List String} (same : launcherItems lines = launcherItems lines') : lines = lines' := by
  have all (lines : List String) : (launcherItems lines).filterMap siteBytes = lines.map String.toUTF8 := by
    have constants := siteBytes_constants 0 lines
    unfold launcherItems Backend.Runtime.llvmDiagnostics
    simp only [List.filterMap_cons, llvmBodyDeclaration, siteBytes, List.filterMap_append]
    rw [siteBytes_none (fun _ => rfl)]
    simp only [List.filterMap, List.append_nil]
    exact constants
  have bytes := (all lines).symm.trans ((congrArg (List.filterMap siteBytes) same).trans (all lines'))
  exact (List.map_inj_right fun a b h => String.toByteArray_inj.mp h).mp bytes

/-- The emitted bytes determine both modules' items. -/
theorem packageBytes_items {profile : Profile} {a b : LLVMInput profile} (same : a.packageBytes = b.packageBytes) :
    a.component.items = b.component.items ∧ a.launcher.items = b.launcher.items := by
  have text (role : LLVMRole) (h : a.bytesAt role = b.bytesAt role) : (a.moduleAt role).items = (b.moduleAt role).items := by
    unfold LLVMInput.bytesAt at h
    generalize s!"target datalayout = \"{profile.llvmDataLayout}\"\ntarget triple = \"{profile.llvmTriple}\"\n" = header at h
    exact LLVMText.render_injective ((String.append_right_inj header).mp (String.toByteArray_inj.mp h))
  exact ⟨text .component (congrArg LLVMPackageBytes.component same), text .launcher (congrArg LLVMPackageBytes.launcher same)⟩

/-- **The emitted bytes determine the behaviors.** Two safe, well-formed BIRs whose emitted module
pairs are the same bytes have the same behaviors when the first is within the trap capacity; the
second then is too, since the launcher has one diagnostic line per trap site. -/
theorem behaviors_of_bytes {profile : Profile} {a b : BIR (sliceLoweringLanguage slice) profile} {outA outB : LLVMInput profile}
    (wfA : a.WF (language := sliceLanguage slice)) (wfB : b.WF (language := sliceLanguage slice))
    (safeA : ProgramSafe (BIR.Execution (language := sliceLanguage slice)) a)
    (safeB : ProgramSafe (BIR.Execution (language := sliceLanguage slice)) b)
    (within : ¬ LCBInput.trapCapacity < a.sites.size)
    (emittedA : emitBIR (language := sliceLanguage slice) a = .ok outA)
    (emittedB : emitBIR (language := sliceLanguage slice) b = .ok outB)
    (same : outA.packageBytes = outB.packageBytes) {behavior : Behavior (sliceLanguage slice).operands.Event}
    (occurs : Behaves a behavior) : Behaves b behavior := by
  obtain ⟨component, launcher⟩ := packageBytes_items same
  obtain ⟨la⟩ := layout wfA emittedA safeA
  obtain ⟨lb⟩ := layout wfB emittedB safeB
  rw [← component] at lb
  obtain ⟨_, _, lines, diagnosticsA, _, launcherA, _⟩ := emitBIR_metadataMatches emittedA
  obtain ⟨_, _, lines', diagnosticsB, _, launcherB, _⟩ := emitBIR_metadataMatches emittedB
  cases launcher_lines (launcherA.symm.trans (launcher.trans launcherB))
  have withinA := Nat.le_of_not_lt within
  have sites : a.sites.size = b.sites.size := by
    obtain ⟨_, itemsA, sizeA⟩ := emitBIR_launcher_sites emittedA
    obtain ⟨_, itemsB, sizeB⟩ := emitBIR_launcher_sites emittedB
    rw [← sizeA, ← sizeB, launcher_lines (itemsA.symm.trans (launcher.trans itemsB))]
  have withinB := sites ▸ withinA
  cases behavior with
  | terminates o trace =>
    obtain ⟨q, finite, result, rfl⟩ := occurs
    obtain ⟨word, haltsA, shows, traceA⟩ := halts la withinA diagnosticsA finite result
    rcases terminates_or_diverges safeB with ⟨q', o', finite', result'⟩ | ⟨run, diverges⟩
    · obtain ⟨word', haltsB, shows', traceB⟩ := halts lb withinB diagnosticsB finite' result'
      cases haltsA.unique haltsB
      cases shows.unique shows'
      exact ⟨q', finite', result', traceB.trans traceA.symm⟩
    · exact ((never_halts lb diverges).1 word haltsA).elim
  | diverges trace =>
    obtain ⟨run, diverges, visible⟩ := occurs
    obtain ⟨never, silent⟩ := never_halts la diverges
    rcases terminates_or_diverges safeB with ⟨q', o', finite', result'⟩ | ⟨run', diverges'⟩
    · obtain ⟨word', haltsB, _⟩ := halts lb withinB diagnosticsB finite' result'
      exact (never word' haltsB).elim
    · refine ⟨run', diverges', ?_⟩
      have silent' := (never_halts lb diverges').2
      simp only [silent] at visible
      simpa only [silent'] using visible
  | wrong =>
    obtain ⟨q, stuck⟩ := occurs
    exact (safeA q stuck).elim

end Concrete.Backend.LLVMDetermines
