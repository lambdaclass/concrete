import Concrete.Memory.Slice0Shape
import Concrete.Memory.ReferenceSSA
import Concrete.Memory.ReferenceSSAResidualCoverage

/-!
# Slice-0 Memory reaches the SSA formation check

`buildSSAImage` refuses before its formation check in three places: the residual-check preflight,
the lifetime preflight, and the register lowering. On the Memory a scoped slice-0 program lowers to
(`Slice0Shape.memoryOf`) the lifetime preflight accepts (`lifetimes_memoryOf`) and the register
lowering succeeds (`lowerFunctions_memoryOf`). The residual preflight is
`LowerMIR.lowerMemory_SSAResidualChecksSupported`.
-/

namespace Concrete.Memory.Slice0Shape

open ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Frontend.CoreRefusals (Scoped)
open Concrete.Core.LowerMIR (byteTy encodeU8Literal)

variable {slice : Slice} {profile : Profile}

/-! ## Register environments -/

/-- Every root the environment binds holds a `u8` read. -/
def Bytes (env : Env slice) : Prop := ∀ p read, env p = some read → read.1 = byteTy

def Covers (scope : List PlaceId) (env : Env slice) : Prop := ∀ p ∈ scope, (env p).isSome

theorem lookupTyped_of_covers {env : Env slice} {scope : List PlaceId} {p : PlaceId}
    (bytes : Bytes env) (covers : Covers scope env) (h : p ∈ scope) :
    ∃ read, lookupTyped env p byteTy = some read := by
  obtain ⟨⟨ty, read⟩, found⟩ := Option.isSome_iff_exists.mp (covers p h)
  obtain rfl : ty = byteTy := bytes p _ found
  exact ⟨read, by simp only [lookupTyped, found, dite_true]⟩

theorem Bytes.set {env : Env slice} (bytes : Bytes env) (root : PlaceId)
    (read : SSARead EarlyTy (EarlyLowering slice).literal byteTy) :
    Bytes (env.set root ⟨byteTy, read⟩) := by
  intro p other found
  unfold Env.set at found
  split at found
  · cases found; rfl
  · exact bytes p other found

theorem Covers.set {env : Env slice} {scope : List PlaceId} {root : PlaceId}
    (covers : ∀ p ∈ scope, p ≠ root → (env p).isSome) (read) :
    Covers (root :: scope) (env.set root read) := by
  intro p member
  unfold Env.set
  split
  · rfl
  · rename_i ne
    exact covers p ((List.mem_cons.mp member).resolve_left ne) ne

private theorem envFromSlots_bytes {slots : List (PlaceId × EarlyTy)}
    {params : List (Sigma (SSAValue EarlyTy))} (all : ∀ p ∈ params, p.1 = byteTy) :
    Bytes (envFromSlots (slice := slice) slots params) := by
  induction slots generalizing params with
  | nil => exact fun _ _ found => nomatch found
  | cons slot rest ih =>
    cases params with
    | nil => exact fun _ _ found => nomatch found
    | cons param params =>
      obtain ⟨ty, v⟩ := param
      obtain rfl : ty = byteTy := all _ (.head _)
      exact (ih fun p m => all p (.tail _ m)).set slot.1 (.value v)

private theorem envFromSlots_covers {slots : List (PlaceId × EarlyTy)}
    {params : List (Sigma (SSAValue EarlyTy))} (length : params.length = slots.length) :
    Covers (slots.map Prod.fst) (envFromSlots (slice := slice) slots params) := by
  induction slots generalizing params with
  | nil => exact nofun
  | cons slot rest ih =>
    cases params with
    | nil => cases length
    | cons param params =>
      exact Covers.set (fun p m _ => ih (Nat.succ.inj length) p m) _

/-- The environment after a residual addition binds the destination and every root live before. -/
theorem continuation_env {rows : List Row} {env : Env slice} {scope : List PlaceId} {x : Var}
    (bytes : Bytes env) (covers : Covers scope env) (within : ∀ p ∈ scope, p ∈ names rows)
    (wrapped : SSAValue EarlyTy byteTy) (first : Nat) :
    Bytes (continuationPlan (classes rows) env (place x) wrapped first).env ∧
      Covers (⟨x.id⟩ :: scope) (continuationPlan (classes rows) env (place x) wrapped first).env := by
  let carried := carryBindings (classes rows) env (some ⟨x.id⟩)
  let slots := carried.map fun (r, v) => (r, v.1)
  let extra := allocFreshParams (slots.map Prod.snd) (first + 1)
  have types : extra.1.map Sigma.fst = slots.map Prod.snd := allocFreshParams_types _ _
  have byte : ∀ p ∈ extra.1, p.1 = byteTy := by
    intro p m
    have inTypes := types ▸ List.mem_map_of_mem (f := Sigma.fst) m
    obtain ⟨_, inSlots, same⟩ := List.mem_map.mp inTypes
    obtain ⟨⟨root, read⟩, inCarried, rfl⟩ := List.mem_map.mp inSlots
    exact same ▸ bytes root read (carryBindings_lookup inCarried)
  have length : extra.1.length = slots.length := by
    simpa only [List.length_map] using congrArg List.length types
  refine ⟨(envFromSlots_bytes byte).set _ _, Covers.set (fun p m ne => ?_) _⟩
  obtain ⟨read, found⟩ := Option.isSome_iff_exists.mp (covers p m)
  obtain ⟨row, inRows, named⟩ := List.mem_map.mp (within p m)
  refine envFromSlots_covers length p (List.mem_map.mpr ⟨(p, read.1), List.mem_map.mpr
    ⟨(p, read), List.mem_filterMap.mpr ⟨(p, .virtual), ?_, ?_⟩, rfl⟩, rfl⟩)
  · exact List.mem_map.mpr ⟨row, inRows, by rw [← named]⟩
  · have other : (some (⟨x.id⟩ : PlaceId) == some p) = false := by
      simpa using fun h => ne h.symm
    simp only [other, Bool.false_eq_true, ite_false, found, Option.map_some]

/-! ## The register lowering -/

private theorem afterRead_memRead (env : Env slice) (a : Slice0.Atom) :
    env.afterRead (memRead (slice := slice) a) = env := by
  cases a <;> rfl

section Steps

variable {all : List Row} {x : Var} (here : (⟨x.id⟩ : PlaceId) ∈ names all)
  {graph : EarlyMemGraph slice} {plans : List (BlockPlan slice)} {fn : FnId} {source : BlockId}
  {env : Env slice} {o : Origin} {d : CheckDisposition} {rest : List Row}
  {ending : MemoryTerm (EarlyLowering slice)} {index nr nb : Nat} {seg : LoweredSegment slice}

include here

/-- A virtual root's lifetime start emits nothing and keeps its origin. -/
private theorem lowerInsts_begin {post : List (LocatedOp (MemoryInst (EarlyLowering slice)))}
    (lowered : lowerInsts (classes all) graph plans fn source (index + 1) env post ending nr nb =
      .ok seg) :
    lowerInsts (classes all) graph plans fn source index env
      (⟨o, .beginLifetime ⟨x.id⟩⟩ :: post) ending nr nb =
      .ok ⟨seg.body, seg.ending, o :: seg.boundaryOrigins, seg.extraBlocks, seg.nextReg,
        seg.nextBlock⟩ := by
  simp only [lowerInsts, classifyResidualAdd, lookup_classes here, bind, Except.bind, pure,
    Except.pure, lowered]

/-- A binding of an atom renames: it emits nothing. -/
theorem lowerInsts_atom {a : Slice0.Atom} {read : SSARead EarlyTy (EarlyLowering slice).literal byteTy}
    (done : lowerRead (.instOperand fn source (index + 1) 0) env (memRead (slice := slice) a) nr =
      .ok ([], read, nr))
    (lowered : lowerInsts (classes all) graph plans fn source (index + 2)
      (env.set ⟨x.id⟩ ⟨byteTy, read⟩) (memBody rest) ending nr nb = .ok seg) :
    lowerInsts (classes all) graph plans fn source index env
      (memBody (⟨o, ⟨x, .atom a⟩, d⟩ :: rest)) ending nr nb =
      .ok ⟨seg.body, seg.ending, o :: o :: seg.boundaryOrigins, seg.extraBlocks, seg.nextReg,
        seg.nextBlock⟩ := by
  refine lowerInsts_begin (seg := ⟨seg.body, seg.ending, o :: seg.boundaryOrigins, seg.extraBlocks,
    seg.nextReg, seg.nextBlock⟩) here ?_
  change lowerInsts _ _ _ _ _ _ _ (⟨o, Row.memInst ⟨o, ⟨x, .atom a⟩, d⟩⟩ :: memBody rest) _ _ _ = _
  simp only [lowerInsts, classifyResidualAdd, Row.memInst, done, place, bind, Except.bind, pure,
    Except.pure, afterRead_memRead, List.isEmpty_nil, ite_true, lowered]
  rfl

/-- A discharged addition emits one operation into a fresh register. -/
theorem lowerInsts_discharged {l r : Slice0.Atom}
    {left right : SSARead EarlyTy (EarlyLowering slice).literal byteTy}
    (doneL : lowerRead (.instOperand fn source (index + 1) 0) env (memRead (slice := slice) l) nr =
      .ok ([], left, nr))
    (doneR : lowerRead (.instOperand fn source (index + 1) 1) env (memRead (slice := slice) r) nr =
      .ok ([], right, nr))
    (lowered : lowerInsts (classes all) graph plans fn source (index + 2)
      (env.set ⟨x.id⟩ ⟨byteTy, .value ⟨nr⟩⟩) (memBody rest) ending (nr + 1) nb = .ok seg) :
    lowerInsts (classes all) graph plans fn source index env
      (memBody (⟨o, ⟨x, .add l r⟩, .discharged⟩ :: rest)) ending nr nb =
      .ok ⟨.located o (.op (opcode := .arithmetic (.plain .add)) (ty := byteTy) (.reg ⟨nr⟩) ()
          (.cons left (.cons right .nil)) [⟨0, .overflow, .discharged⟩] []) :: seg.body,
        seg.ending, o :: seg.boundaryOrigins, seg.extraBlocks, seg.nextReg, seg.nextBlock⟩ := by
  refine lowerInsts_begin (seg := ⟨_ :: seg.body, seg.ending, seg.boundaryOrigins, seg.extraBlocks,
    seg.nextReg, seg.nextBlock⟩) here ?_
  change lowerInsts _ _ _ _ _ _ _
    (⟨o, Row.memInst ⟨o, ⟨x, .add l r⟩, .discharged⟩⟩ :: memBody rest) _ _ _ = _
  obtain ⟨h, other⟩ : ∃ h, classifyResidualAdd (slice := slice)
      (Row.memInst ⟨o, ⟨x, .add l r⟩, .discharged⟩) = .other h := ⟨_, rfl⟩
  rw [lowerInsts.eq_def]
  simp only [other]
  simp only [Row.memInst, lowerArgs, doneL, doneR, place, lowerDest, bind, Except.bind, pure,
    Except.pure, afterRead_memRead, List.isEmpty_nil, ite_true, lowered]
  rfl

/-- The blocks a residual addition adds: the trap block, then the continuation holding the rest. -/
def residualBlocks (all : List Row) (env : Env slice) (x : Var) (o : Origin) (nr nb : Nat)
    (seg : LoweredSegment slice) : List (EarlySSABlock slice) :=
  ⟨⟨nb⟩, [], [], .trap .overflow o, []⟩ ::
    ⟨⟨nb + 1⟩, (continuationPlan (classes all) env (place x) ⟨nr⟩ (nr + 2)).params, seg.body,
      seg.ending, seg.boundaryOrigins⟩ :: seg.extraBlocks

omit here in
private theorem lowerInsts_residual_step {cls : AList PlaceId StorageClass} {t : Core.IntTy}
    {dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t)}
    {lhs rhs : MemoryRead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t)}
    {op checks addresses h} {inst : MemoryInst (EarlyLowering slice)}
    {post : List (LocatedOp (MemoryInst (EarlyLowering slice)))}
    {left right : SSARead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t)}
    (instEq : inst = .op (opcode := .arithmetic (.plain .add)) dst op (.cons lhs (.cons rhs .nil))
      checks addresses)
    (classified : classifyResidualAdd inst = instEq ▸ .residual t dst lhs rhs op checks addresses h)
    (virtual : dst.storage = .virtual) (whole : dst.logical.path = [])
    (doneL : lowerRead (.instOperand fn source index 0) env lhs nr = .ok ([], left, nr))
    (doneR : lowerRead (.instOperand fn source index 1) env rhs nr = .ok ([], right, nr))
    (keepL : env.afterRead lhs = env) (keepR : env.afterRead rhs = env)
    (lowered : lowerInsts cls graph plans fn source (index + 1)
      (continuationPlan cls env dst ⟨nr⟩ (nr + 2)).env post ending
      (continuationPlan cls env dst ⟨nr⟩ (nr + 2)).nextReg (nb + 2) = .ok seg) :
    lowerInsts cls graph plans fn source index env (⟨o, inst⟩ :: post) ending nr nb =
      .ok ⟨[.located o (.addWithOverflow t (.reg ⟨nr⟩) (.reg ⟨nr + 1⟩) left right)],
        .branch (.value ⟨nr + 1⟩) ⟨⟨nb⟩, []⟩
          ⟨⟨nb + 1⟩, (continuationPlan cls env dst ⟨nr⟩ (nr + 2)).arguments⟩, [],
        ⟨⟨nb⟩, [], [], .trap .overflow o, []⟩ ::
          ⟨⟨nb + 1⟩, (continuationPlan cls env dst ⟨nr⟩ (nr + 2)).params, seg.body, seg.ending,
            seg.boundaryOrigins⟩ :: seg.extraBlocks, seg.nextReg, seg.nextBlock⟩ := by
  subst instEq
  rw [lowerInsts.eq_def]
  simp only [classified, doneL, doneR, keepL, keepR, bind, Except.bind, pure, Except.pure,
    virtual, whole, List.isEmpty_nil, Bool.not_true, Bool.false_eq_true, ite_false]
  split
  · rename_i failed
    cases failed.symm.trans lowered
  · rename_i done
    cases Except.ok.inj (done.symm.trans lowered)
    rfl

/-- A residual addition ends the segment at its overflow branch. -/
theorem lowerInsts_residual {l r : Slice0.Atom}
    {left right : SSARead EarlyTy (EarlyLowering slice).literal byteTy}
    (doneL : lowerRead (.instOperand fn source (index + 1) 0) env (memRead (slice := slice) l) nr =
      .ok ([], left, nr))
    (doneR : lowerRead (.instOperand fn source (index + 1) 1) env (memRead (slice := slice) r) nr =
      .ok ([], right, nr))
    (lowered : lowerInsts (classes all) graph plans fn source (index + 2)
      (continuationPlan (classes all) env (place x) ⟨nr⟩ (nr + 2)).env (memBody rest) ending
      (continuationPlan (classes all) env (place x) ⟨nr⟩ (nr + 2)).nextReg (nb + 2) = .ok seg) :
    lowerInsts (classes all) graph plans fn source index env
      (memBody (⟨o, ⟨x, .add l r⟩, .residual⟩ :: rest)) ending nr nb =
      .ok ⟨[.located o (.addWithOverflow .u8 (.reg ⟨nr⟩) (.reg ⟨nr + 1⟩) left right)],
        .branch (.value ⟨nr + 1⟩) ⟨⟨nb⟩, []⟩
          ⟨⟨nb + 1⟩, (continuationPlan (classes all) env (place x) ⟨nr⟩ (nr + 2)).arguments⟩,
        [o], residualBlocks all env x o nr nb seg, seg.nextReg, seg.nextBlock⟩ := by
  refine lowerInsts_begin (seg := ⟨_, _, [], _, seg.nextReg, seg.nextBlock⟩) here ?_
  change lowerInsts _ _ _ _ _ _ _
    (⟨o, Row.memInst ⟨o, ⟨x, .add l r⟩, .residual⟩⟩ :: memBody rest) _ _ _ = _
  exact lowerInsts_residual_step (t := .u8) (op := ()) (addresses := []) (dst := place x)
    (h := ⟨_, .head _, rfl, rfl⟩) rfl rfl rfl rfl doneL doneR (afterRead_memRead env l)
    (afterRead_memRead env r) lowered

end Steps

/-! ## What the producer emits for each row

`Lowers` is the graph of `lowerInsts` on a slice-0 body, one constructor per kind of row: what each
statement adds to the segment, the environment the next statement is lowered in, and the next free
register and block. `lowerInsts_lowers` proves that the producer's own run on scoped rows is such a
derivation, so an induction over `Lowers` is an induction over the producer's output. -/

abbrev ByteRead (slice : Slice) := SSARead EarlyTy (EarlyLowering slice).literal byteTy

/-- In `env` the atom, whose name if any is one of `all`, is lowered to `read`. -/
def ReadsAs (all : List Row) (env : Env slice) (a : Slice0.Atom) (read : ByteRead slice) : Prop :=
  Reads (names all) a ∧ match a with
    | .lit n => read = .literal ⟨encodeU8Literal n⟩
    | .var x => env ⟨x.id⟩ = some ⟨byteTy, read⟩

/-- The operation emitted for a discharged addition. -/
abbrev plainAdd (o : Origin) (nr : Nat) (left right : ByteRead slice) : SSAOp (EarlyLowering slice) :=
  .located o (.op (opcode := .arithmetic (.plain .add)) (ty := byteTy) (.reg ⟨nr⟩) ()
    (.cons left (.cons right .nil)) [⟨0, .overflow, .discharged⟩] [])

/-- The operation emitted for a residual addition. -/
abbrev checkedAdd (o : Origin) (nr : Nat) (left right : ByteRead slice) : SSAOp (EarlyLowering slice) :=
  .located o (.addWithOverflow .u8 (.reg ⟨nr⟩) (.reg ⟨nr + 1⟩) left right)

/-- The continuation of a residual addition into `x` whose sum is register `nr`. -/
abbrev contPlan (all : List Row) (env : Env slice) (x : Var) (nr : Nat) : ContinuationPlan slice :=
  continuationPlan (classes all) env (place x) ⟨nr⟩ (nr + 2)

/-- `Lowers all ret rows env nr nb seg`: from `env`, with `nr` and `nb` the next free register and
block, the rows and the final return of `ret` lower to `seg`. -/
inductive Lowers (all : List Row) (ret : Slice0.Atom) :
    List Row → Env slice → Nat → Nat → LoweredSegment slice → Prop
  | ret {env nr nb read} : ReadsAs all env ret read →
      Lowers all ret [] env nr nb ⟨[], .ret (some ⟨byteTy, read⟩), [], [], nr, nb⟩
  | atom {o x a d rest env nr nb read seg} : (⟨x.id⟩ : PlaceId) ∈ names all → ReadsAs all env a read →
      Lowers all ret rest (env.set ⟨x.id⟩ ⟨byteTy, read⟩) nr nb seg →
      Lowers all ret (⟨o, ⟨x, .atom a⟩, d⟩ :: rest) env nr nb
        ⟨seg.body, seg.ending, o :: o :: seg.boundaryOrigins, seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
  | discharged {o x l r rest env nr nb left right seg} : (⟨x.id⟩ : PlaceId) ∈ names all →
      ReadsAs all env l left → ReadsAs all env r right →
      Lowers all ret rest (env.set ⟨x.id⟩ ⟨byteTy, .value ⟨nr⟩⟩) (nr + 1) nb seg →
      Lowers all ret (⟨o, ⟨x, .add l r⟩, .discharged⟩ :: rest) env nr nb
        ⟨plainAdd o nr left right :: seg.body, seg.ending, o :: seg.boundaryOrigins, seg.extraBlocks,
          seg.nextReg, seg.nextBlock⟩
  | residual {o x l r rest env nr nb left right seg} : (⟨x.id⟩ : PlaceId) ∈ names all →
      ReadsAs all env l left → ReadsAs all env r right →
      Lowers all ret rest (contPlan all env x nr).env (contPlan all env x nr).nextReg (nb + 2) seg →
      Lowers all ret (⟨o, ⟨x, .add l r⟩, .residual⟩ :: rest) env nr nb
        ⟨[checkedAdd o nr left right],
          .branch (.value ⟨nr + 1⟩) ⟨⟨nb⟩, []⟩ ⟨⟨nb + 1⟩, (contPlan all env x nr).arguments⟩,
          [o], residualBlocks all env x o nr nb seg, seg.nextReg, seg.nextBlock⟩

private theorem readsAs_of_covers {all : List Row} {env : Env slice} {scope : List PlaceId} {a : Slice0.Atom}
    (bytes : Bytes env) (covers : Covers scope env) (within : ∀ p ∈ scope, p ∈ names all) (reads : Reads scope a) :
    ∃ read, ReadsAs all env a read := by
  cases a with
  | lit => exact ⟨_, trivial, rfl⟩
  | var x =>
    obtain ⟨⟨ty, read⟩, found⟩ := Option.isSome_iff_exists.mp (covers _ reads)
    obtain rfl : ty = byteTy := bytes _ _ found
    exact ⟨read, within _ reads, found⟩

private theorem ReadsAs.lowerRead {all : List Row} {env : Env slice} {a : Slice0.Atom} {read : ByteRead slice}
    (reads : ReadsAs all env a read) (site : CFGSite) (nr : Nat) :
    lowerRead site env (memRead (slice := slice) a) nr = .ok ([], read, nr) := by
  cases a with
  | lit => obtain ⟨-, rfl⟩ := reads; rfl
  | var x =>
    have typed : lookupTyped env ⟨x.id⟩ byteTy = some read := by
      simp only [lookupTyped, reads.2, dite_true]
    simp only [memRead, Register.lowerRead, place, List.isEmpty_nil, ite_true]
    rw [typed]

/-- **The producer's run on scoped rows is a `Lowers` derivation.** -/
theorem lowerInsts_lowers {all rows : List Row} {bound : List Var} {scope : List PlaceId}
    {ret : Slice0.Atom} (wellScoped : Scoped bound (rows.map (·.stmt)) ret)
    (known : ∀ x ∈ bound, (⟨x.id⟩ : PlaceId) ∈ scope)
    (within : ∀ p ∈ scope, p ∈ names all) (sub : ∀ row ∈ rows, row ∈ all)
    (graph : EarlyMemGraph slice) (plans : List (BlockPlan slice)) (fn : FnId) (source : BlockId)
    {env : Env slice} (bytes : Bytes env) (covers : Covers scope env) (index nr nb : Nat) :
    ∃ seg, lowerInsts (classes all) graph plans fn source index env (memBody rows)
        (.ret (some ⟨byteTy, memRead ret⟩)) nr nb = .ok seg ∧ Lowers all ret rows env nr nb seg := by
  induction rows generalizing bound scope env index nr nb with
  | nil =>
    obtain ⟨read, reads⟩ := readsAs_of_covers bytes covers within (reads_of_bound known wellScoped)
    refine ⟨_, ?_, .ret reads⟩
    change lowerTerm graph plans fn source env _ nr nb = _
    simp only [lowerTerm, reads.lowerRead, bind, Except.bind, pure, Except.pure]
  | cons row rest ih =>
    obtain ⟨o, ⟨x, e⟩, d⟩ := row
    obtain ⟨-, reads, tail⟩ := wellScoped
    have here : (⟨x.id⟩ : PlaceId) ∈ names all :=
      List.mem_map_of_mem (f := fun row : Row => (⟨row.stmt.x.id⟩ : PlaceId)) (sub _ (.head _))
    have next := @ih _ (⟨x.id⟩ :: scope) tail
      (fun y m => (List.mem_cons.mp m).elim (fun same => same ▸ .head _) fun m => .tail _ (known y m))
      (fun p m => (List.mem_cons.mp m).elim (fun same => same ▸ here) (within p))
      (fun row m => sub row (.tail _ m))
    have read (a : Slice0.Atom) (h : Reads scope a) := readsAs_of_covers (slice := slice) bytes covers within h
    cases e with
    | atom a =>
      obtain ⟨value, as⟩ := read a (reads_of_bound known reads)
      obtain ⟨seg, lowered, trace⟩ := next (bytes.set ⟨x.id⟩ value)
        (Covers.set (fun p m _ => covers p m) _) (index + 2) nr nb
      exact ⟨_, lowerInsts_atom here (as.lowerRead _ _) lowered, .atom here as trace⟩
    | add l r =>
      obtain ⟨left, asL⟩ := read l (reads_of_bound known reads.1)
      obtain ⟨right, asR⟩ := read r (reads_of_bound known reads.2)
      cases d with
      | discharged =>
        obtain ⟨seg, lowered, trace⟩ := next (bytes.set ⟨x.id⟩ (.value ⟨nr⟩))
          (Covers.set (fun p m _ => covers p m) _) (index + 2) (nr + 1) nb
        exact ⟨_, lowerInsts_discharged here (asL.lowerRead _ _) (asR.lowerRead _ _) lowered,
          .discharged here asL asR trace⟩
      | residual =>
        obtain ⟨contBytes, contCovers⟩ := continuation_env bytes covers within (x := x) ⟨nr⟩ (nr + 2)
        obtain ⟨seg, lowered, trace⟩ := next contBytes contCovers (index + 2) _ (nb + 2)
        exact ⟨_, lowerInsts_residual here (asL.lowerRead _ _) (asR.lowerRead _ _) lowered,
          .residual here asL asR trace⟩

abbrev memGraph (rows : List Row) (ret : Slice0.Atom) (last : Origin) : EarlyMemGraph slice :=
  ⟨⟨0⟩, #[memBlock rows ret last]⟩

/-- The one block is an activation start, so its allocation plan carries nothing in. -/
theorem computeBlockPlans_memGraph {rows : List Row} {ret : Slice0.Atom} {last : Origin}
    (bound : (memGraph (slice := slice) rows ret last).DefinitelyBound
      (sliceLanguage slice).operands.isCopy) :
    computeBlockPlans (memGraph (slice := slice) rows ret last) =
      ([⟨⟨0⟩, [], [], Env.empty, []⟩], 0) := by
  have incoming : (memGraph (slice := slice) rows ret last).incomingBindings
      (sliceLanguage slice).operands.isCopy ⟨0⟩ = [] :=
    MemoryGraph.DefinitelyBound.start_empty bound
      (show (⟨0⟩ : BlockId) ∈ cfgBindingStarts [⟨0⟩] [] ⟨0⟩ by decide)
  rw [computeBlockPlans_eq]
  change buildBlockPlansWith _ [memBlock rows ret last] 0 = _
  simp only [buildBlockPlansWith, makePlan, memBlock]
  rw [incoming]
  rfl

/-- The register functions of a slice-0 program, from its one lowered segment. -/
def ssaFunctions (seg : LoweredSegment slice) (last : Origin) :
    AList FnId (LocalTypes EarlyTy × EarlySSAGraph slice) :=
  [(earlyEntry, ([], ⟨⟨seg.nextBlock⟩,
    (⟨⟨seg.nextBlock⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩ ::
      ⟨⟨0⟩, [], seg.body, seg.ending, last :: seg.boundaryOrigins⟩ :: seg.extraBlocks).toArray⟩))]

/-- **The register lowering of a slice-0 program succeeds**, and its functions are the prologue
and the one lowered segment, which starts from the empty environment. -/
theorem lowerFunctions_memoryOf (project : SourcePathSpan.Project) {rows : List Row}
    {ret : Slice0.Atom} (last : Origin) (wellScoped : Scoped [] (rows.map (·.stmt)) ret)
    (bound : (memGraph (slice := slice) rows ret last).DefinitelyBound
      (sliceLanguage slice).operands.isCopy) :
    ∃ seg, lowerInsts (classes rows) (memGraph (slice := slice) rows ret last)
        [⟨⟨0⟩, [], [], Env.empty, []⟩] earlyEntry ⟨0⟩ 0 Env.empty (memBody rows)
        (.ret (some ⟨byteTy, memRead ret⟩)) 0 1 = .ok seg ∧
      Lowers rows ret rows Env.empty 0 1 seg ∧
      lowerFunctions (memoryOf (slice := slice) (profile := profile) project rows ret last).storage
        (memoryOf (slice := slice) (profile := profile) project rows ret last).functions =
        .ok (ssaFunctions seg last) := by
  obtain ⟨seg, lowered, trace⟩ := lowerInsts_lowers (slice := slice) (all := rows) (scope := []) wellScoped nofun nofun
    (fun _ m => m) (memGraph rows ret last) [⟨⟨0⟩, [], [], Env.empty, []⟩] earlyEntry ⟨0⟩
    (env := Env.empty) nofun nofun 0 0 1
  refine ⟨seg, lowered, trace, ?_⟩
  have plans := computeBlockPlans_memGraph bound
  have entry : (memGraph (slice := slice) rows ret last).blocks.find? (·.id == ⟨0⟩) =
      some (memBlock rows ret last) := rfl
  have locals : physicalLocals [(earlyEntry, classes rows)] earlyEntry (rowLocals rows) = [] := by
    refine List.filter_eq_nil_iff.mpr fun l m => ?_
    obtain ⟨row, member, rfl⟩ := List.mem_map.mp m
    have found := lookup_classes (List.mem_map_of_mem
      (f := fun row : Row => (⟨row.stmt.x.id⟩ : PlaceId)) member)
    change ¬ (AList.lookup (classes rows) (⟨row.stmt.x.id⟩ : PlaceId) == some .materialized) = true
    rw [found]
    decide
  have fresh : (freshEdgeId (memGraph (slice := slice) rows ret last) 0).id = 1 := rfl
  change (do
    let lowered ← lowerFunction [(earlyEntry, classes rows)]
      (earlyEntry, rowLocals rows, memGraph rows ret last)
    let tail ← lowerFunctions (slice := slice) [(earlyEntry, classes rows)] []
    return lowered :: tail) = _
  have one : lowerFunction (slice := slice) [(earlyEntry, classes rows)]
      (earlyEntry, rowLocals rows, memGraph rows ret last) = .ok
      (earlyEntry, [], ⟨⟨seg.nextBlock⟩,
        (⟨⟨seg.nextBlock⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩ ::
          ⟨⟨0⟩, [], seg.body, seg.ending, last :: seg.boundaryOrigins⟩ :: seg.extraBlocks).toArray⟩) := by
    unfold lowerFunction
    have blocks : lowerBlocks (classes rows) (memGraph rows ret last)
        [⟨⟨0⟩, [], [], Env.empty, []⟩] earlyEntry [memBlock rows ret last] 0 1 =
        .ok (⟨⟨0⟩, [], seg.body, seg.ending, last :: seg.boundaryOrigins⟩ :: (seg.extraBlocks ++ []),
          seg.nextReg, seg.nextBlock) := by
      have plan : lookupPlan (slice := slice) [⟨⟨0⟩, [], [], Env.empty, []⟩] ⟨0⟩ =
        some ⟨⟨0⟩, [], [], Env.empty, []⟩ := rfl
      simp only [lowerBlocks, memBlock, plan, bind, Except.bind, pure, Except.pure]
      split
      · rename_i failed
        exact nomatch failed.symm.trans lowered
      · rename_i done
        cases Except.ok.inj (done.symm.trans lowered)
        rfl
    rw [List.append_nil] at blocks
    simp only [entry, locals, plans, fresh, bind, Except.bind, pure, Except.pure]
    split
    · rename_i failed
      exact nomatch failed.symm.trans blocks
    · rename_i done
      cases Except.ok.inj (done.symm.trans blocks)
      rfl
  rw [one]
  rfl

/-- **The lifetime preflight accepts a slice-0 program.** -/
theorem lifetimes_memoryOf (project : SourcePathSpan.Project) (rows : List Row) (ret : Slice0.Atom)
    (last : Origin) :
    SSALifetimes.check (memoryOf (slice := slice) (profile := profile) project rows ret last) =
      true :=
  SSALifetimes.check_opened (block := memBlock rows ret last) rfl rfl (xs := rows) Row.origin
    (fun row => ⟨row.stmt.x.id⟩) Row.memInst
    (fun ⟨_, ⟨_, e⟩, _⟩ => by cases e <;> rfl) rfl

/-! ## The registered producer -/

/-- Past the preflights and the register lowering, `buildSSAImage` refuses at its formation check or
at the renaming check. -/
theorem buildSSAImage_refusal {memory : EarlyMem slice profile} {functions}
    {failure : StageFailure} (residual : memory.SSAResidualChecksSupported = true)
    (lifetimes : SSALifetimes.check memory = true)
    (lowered : lowerFunctions memory.storage memory.functions = .ok functions)
    (refused : buildSSAImage memory = .error failure) :
    (¬ (candidate memory functions).WF (language := sliceLanguage slice) ∧
      failure = .validationFailed ⟨``SSA.WF, 1⟩ .program) ∨
    ∃ reason, SSARenamingCheck.checkProducerRenaming memory (candidate memory functions) rfl =
      .error reason ∧ failure = reason.toStageFailure profile := by
  unfold buildSSAImage preflightResidualChecks preflightLifetimes at refused
  simp only [residual, lifetimes, lowered, ite_true, Except.mapError, bind, Except.bind] at refused
  split at refused
  · cases checked : SSARenamingCheck.checkProducerRenaming memory (candidate memory functions) rfl with
    | ok result => simp [checked, pure, Except.pure] at refused
    | error reason =>
      simp only [checked] at refused
      exact .inr ⟨reason, rfl, (Except.error.inj refused).symm⟩
  · rename_i failed
    exact .inl ⟨fun wf => failed ((Concrete.SSA.checkHandoff_iff _).mpr wf),
      (Except.error.inj (show Except.error (.validationFailed ⟨``SSA.WF, 1⟩ .program) =
        Except.error failure from refused)).symm⟩

end Concrete.Memory.Slice0Shape

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh).
#guard_msgs (drop info) in #print axioms Concrete.Memory.Slice0Shape.residualBlocks.eq_1
