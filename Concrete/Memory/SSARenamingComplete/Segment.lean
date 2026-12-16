import Concrete.Memory.SSARenamingComplete.Operands

/-!
# The segment walk accepts the producer's rows

By induction over `Slice0Shape.Lowers`, the walk over a slice-0 body passes on the segment the
producer lowered it to. The invariant ties the checker's cursor to the producer's state: the same
environment, the rest of the same body, every register seen below the producer's next register and
every trap block below its next block.
-/

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming Slice0Shape
open Concrete.Core.LowerMIR (byteTy encodeU8Literal)

variable {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile} (site : Occurrence)

/-! ## Registers of an environment -/

theorem registerIds_insert {env : CheckEnv slice} {root : PlaceId} {value : TypedRead slice} {id : Nat}
    (member : id ∈ registerIds (env.insert root value)) :
    readRegister value = some id ∨ id ∈ registerIds env := by
  obtain ⟨entry, inEnv, reads⟩ := List.mem_filterMap.mp member
  rcases List.mem_cons.mp inEnv with rfl | old
  · exact .inl reads
  · exact .inr (List.mem_filterMap.mpr ⟨entry, AList.mem_of_mem_erase root old, reads⟩)

theorem registerIds_ofSlots {slots : List (PlaceId × EarlyTy)} {params : List (Sigma (SSAValue EarlyTy))} {id : Nat}
    (member : id ∈ registerIds (CheckEnv.ofSlots (slice := slice) slots params)) : id ∈ params.map (·.2.id) := by
  induction slots generalizing params with
  | nil => cases member
  | cons slot slots ih =>
    cases params with
    | nil => cases member
    | cons param params =>
      rcases registerIds_insert member with here | later
      · cases here; exact .head _
      · exact .tail _ (ih later)

/-- New registers are fresh when they are distinct, unread by the environment and undefined before. -/
theorem passes_checkFresh {env : CheckEnv slice} {defined : List Nat} {ops : Body slice}
    (distinct : (bodyIds ops).Nodup)
    (fresh : ∀ id ∈ bodyIds ops, id ∉ registerIds env ∧ id ∉ defined) : Passes (checkFresh site env defined ops) :=
  (passes_meteredFlatMap site fun op _ => (passes_meteredOpDefs site op).seq fun _ =>
    (passes_mapRows site _ _).seq fun _ => .pure trivial).seq fun ⟨_, rfl⟩ =>
  (passes_meteredFilterMap site _ _).seq fun ⟨_, rfl⟩ =>
  (passes_checkDistinctIndexed site distinct).seq fun _ =>
  (passes_requireEach site fun id member =>
    (passes_requireAbsent site (fresh id member).1).seq fun _ =>
    (passes_requireAbsent site (fresh id member).2).seq fun _ => .pure trivial).seq fun _ =>
  (passes_meteredAppend site _ _).seq fun _ => .pure trivial

/-! ## A residual addition -/

theorem passes_carry (classes : AList PlaceId StorageClass) (env : CheckEnv slice) (skip : Option PlaceId) :
    Passes (carryMetered site classes env skip) :=
  passes_meteredFilterMapWith site fun row _ => (passes_meteredBEq site skip (some row.1)).seq fun _ => by
    split
    · exact .pure trivial
    · exact (passes_meteredLookup site row.1 env.bindings).seq fun _ => .pure trivial

theorem contParams_ids (classes : AList PlaceId StorageClass) (env : Env slice) {ty : EarlyTy}
    (dst : MemoryPlace EarlyTy ty) (sum : SSAValue EarlyTy ty) (first : Nat) :
    let plan := continuationPlan classes env dst sum first
    first < plan.nextReg ∧ plan.params.map (·.2.id) = List.range' first (plan.nextReg - first) := by
  dsimp only [continuationPlan]
  generalize List.map Prod.snd _ = types
  obtain ⟨ids, last⟩ := allocFresh_ids types (first + 1)
  rw [List.map_cons, ids, last]
  exact ⟨by omega, by rw [show first + 1 + types.length - first = types.length + 1 by omega, List.range'_succ]⟩

/-- The continuation the producer plans is accepted. Its environment binds only its parameters. -/
theorem passes_checkContinuation {classes : AList PlaceId StorageClass} {o : Origin} {t : Core.IntTy}
    {dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t)} (checked : PlaceChecked memory site.fn dst)
    (virtual : dst.storage = .virtual) (stored : AList.lookup memory.storage site.fn = some classes)
    (sum : SSAValue EarlyTy ((EarlyLowering slice).intTy t)) (after : CheckEnv slice) (first : Nat)
    {edge : CFGEdge (TypedRead slice)} {next : EarlySSABlock slice}
    (args : edge.arguments = (continuationPlan classes after.rho dst sum first).arguments)
    (params : next.params = (continuationPlan classes after.rho dst sum first).params) :
    Passes (checkContinuation memory site o dst checked sum after edge next) fun out =>
      out.param = ⟨first⟩ ∧ out.leading = [] ∧ ∀ id ∈ registerIds out.env, id ∈ next.params.map (·.2.id) := by
  have unique : (next.params.map (·.2.id)).Nodup := by
    rw [params, (contParams_ids ..).2]; exact List.nodup_range'
  obtain ⟨logical, storage⟩ := dst
  obtain rfl : storage = .virtual := virtual
  obtain ⟨target, arguments⟩ := edge
  obtain ⟨id, params', body, ending, boundary⟩ := next
  let slots := (carryBindings classes after.rho (some logical.root)).map fun (r, v) => (r, v.1)
  obtain rfl : params' = ⟨_, ⟨first⟩⟩ :: (allocFreshParams (slots.map Prod.snd) (first + 1)).1 := params
  refine (passes_tick site).seq fun _ => (passes_requireEq site rfl).seq fun _ => (passes_tick site).seq fun _ =>
    (passes_meteredLookup site site.fn memory.storage).seq fun ⟨_, table⟩ => ?_
  obtain rfl := table.trans stored
  refine (passes_carry site classes after _).seq fun ⟨_, rfl⟩ =>
    (passes_meteredMap site fun _ _ => .pure trivial).seq fun ⟨_, rfl⟩ =>
    (passes_meteredMap site fun _ _ => .pure trivial).seq fun ⟨_, rfl⟩ =>
    (passes_meteredSucc site _).seq fun ⟨_, rfl⟩ => (passes_meteredParams site _ _).seq fun ⟨_, fresh⟩ =>
    (passes_meteredMap site fun _ _ => .pure trivial).seq fun ⟨_, rfl⟩ =>
    (passes_requireListEqual site args fun _ _ => passes_requireEq site rfl).seq fun _ =>
    (passes_requireListEqual site (congrArg (List.cons _)
        (congrArg Prod.fst (fresh.trans (allocatedParams_eq ..)).symm)) fun _ _ =>
      (passes_requireEq site rfl).seq fun _ => .pure trivial).seq fun _ =>
    (passes_meteredMap site fun _ _ => .pure trivial).seq fun ⟨_, rfl⟩ =>
    (passes_checkDistinctIndexed site unique).seq fun _ =>
    (CheckEnv.passes_ofSlots site _ _).seq fun ⟨_, rfl⟩ =>
    (CheckEnv.passes_insert site _ _ _).seq fun ⟨_, rfl⟩ => .pure ⟨rfl, rfl, fun id member => ?_⟩
  rcases registerIds_insert member with here | later
  · cases here; exact .head _
  · exact .tail _ (registerIds_ofSlots later)

theorem passes_blockAt {graph : EarlySSAGraph slice} (blocks : BlockIndex graph.blocks) {id : BlockId}
    {block : EarlySSABlock slice} (found : graph.blocks.find? (·.id == id) = some block) :
    Passes (blockAt site blocks id) (·.val = block) :=
  (passes_blockFind site blocks id).seq fun hit => passes_requireSome site hit found

abbrev trapBlock (o : Origin) (nb : Nat) : EarlySSABlock slice := ⟨⟨nb⟩, [], [], .trap .overflow o, []⟩

theorem passes_checkOverflowTrap {graph : EarlySSAGraph slice} (blocks : BlockIndex graph.blocks) (o : Origin)
    {nb : Nat}
    {seen : List BlockId} (found : graph.blocks.find? (·.id == ⟨nb⟩) = some (trapBlock o nb)) (fresh : ⟨nb⟩ ∉ seen) :
    Passes (checkOverflowTrap site graph blocks o ⟨⟨nb⟩, []⟩ seen) := by
  refine (passes_requireAbsent _ fresh).seq fun _ => (passes_blockAt _ blocks found).bind fun ⟨_, _⟩ same => ?_
  subst same
  exact (passes_require _ rfl).seq fun _ => (passes_require _ rfl).seq fun _ => (passes_require _ rfl).seq fun _ =>
    (passes_tick _).seq fun _ => (passes_require _ rfl).seq fun _ => (passes_requireEq _ rfl).seq fun _ => .pure trivial

/-- The guard of a residual addition: its trap block and its continuation are the two blocks the
producer put next. -/
theorem passes_checkGuard {classes : AList PlaceId StorageClass} {graph : EarlySSAGraph slice}
    (blocks : BlockIndex graph.blocks) {current : EarlySSABlock slice} {o : Origin} {t : Core.IntTy}
    {dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t)} (checked : PlaceChecked memory site.fn dst)
    (virtual : dst.storage = .virtual) (stored : AList.lookup memory.storage site.fn = some classes)
    {sum : SSAValue EarlyTy ((EarlyLowering slice).intTy t)} {flag : SSAValue EarlyTy (EarlyLowering slice).bool}
    {lhs rhs} (distinct) (last) (after : CheckEnv slice) {seen : List BlockId} {first nb : Nat}
    {next : EarlySSABlock slice}
    (params : next.params = (continuationPlan classes after.rho dst sum first).params)
    (ending : current.ending = .branch (.value flag) ⟨⟨nb⟩, []⟩
      ⟨⟨nb + 1⟩, (continuationPlan classes after.rho dst sum first).arguments⟩)
    (trapAt : graph.blocks.find? (·.id == ⟨nb⟩) = some (trapBlock o nb))
    (nextAt : graph.blocks.find? (·.id == ⟨nb + 1⟩) = some next) (fresh : ⟨nb⟩ ∉ seen) :
    Passes (checkGuard memory site graph blocks current o dst checked sum flag lhs rhs distinct last after seen)
      fun out => out.trap = ⟨nb⟩ ∧ out.next = next ∧ out.cont.param = ⟨first⟩ ∧ out.cont.leading = [] ∧
        ∀ id ∈ registerIds out.cont.env, id ∈ next.params.map (·.2.id) := by
  obtain ⟨id, ps, body, term, boundary⟩ := current
  obtain rfl := ending
  refine (passes_tick site).seq fun _ => (passes_requireEq site rfl).seq fun _ =>
    (passes_checkOverflowTrap site blocks o trapAt fresh).seq fun _ =>
    (passes_blockAt site blocks nextAt).bind fun ⟨_, _⟩ same => ?_
  subst same
  refine (passes_meteredEq site _ _).seq fun
    | .isTrue same => absurd (congrArg BlockId.id same) (Nat.succ_ne_self nb)
    | .isFalse _ => Passes.seq (.pure trivial) fun _ =>
      (passes_checkContinuation site checked virtual stored sum after first rfl params).bind fun _ post =>
        .pure ⟨rfl, rfl, post⟩

/-! ## The cursor and the producer's state -/

variable {ssa : EarlySSA slice profile} {fn : FnId} {graph : EarlySSAGraph slice}

/-- The cursor is where the producer is: in `env`, about to emit the body and boundary origins of
`seg`, with `nr` and `nb` unused. -/
structure Follows (cursor : Cursor ssa fn graph) (env : Env slice) (nr nb : Nat) (seg : LoweredSegment slice)
    : Prop where
  env : cursor.env.rho = env
  rest : cursor.rest = seg.body
  origins : cursor.origins = seg.boundaryOrigins
  ending : cursor.block.ending = seg.ending
  reads : ∀ id ∈ registerIds cursor.env, id < nr
  defined : ∀ id ∈ cursor.defined, id < nr
  traps : ∀ b ∈ cursor.traps, b.id < nb

theorem readsAs_below {all : List Row} {env : CheckEnv slice} {a : Slice0.Atom} {read : ByteRead slice} {nr : Nat}
    (reads : ReadsAs all env.rho a read) (below : ∀ id ∈ registerIds env, id < nr) {id : Nat}
    (reg : readRegister ⟨byteTy, read⟩ = some id) : id < nr := by
  cases a with
  | lit => obtain ⟨-, rfl⟩ := reads; cases reg
  | var x =>
    cases read with
    | literal => cases reg
    | value v => cases reg; exact below _ (lookup_registerIds reads.2)

theorem runs_classify (inst : MemoryInst (EarlyLowering slice)) :
    (SSAStaticCheck.classifyResidualAddPlan site inst).Runs := by
  unfold SSAStaticCheck.classifyResidualAddPlan
  split
  · exact .bind (WorkPlan.runs_any site _ _) fun _ => .pure _
  all_goals exact .pure _

variable (tables : FunctionTables memory fn) (source : BlockId) (idx : Nat) {locals : LocalTypes EarlyTy}
  (functionAt : AList.lookup ssa.functions fn = some (locals, graph)) (blocks : BlockIndex graph.blocks)
  (unique : (graph.blocks.toList.map Block.id).Nodup) (supported : memory.SSAResidualChecksSupported = true)

/-- An instruction that is no residual addition advances the cursor by what its check leaves. -/
theorem passes_ordinaryStep (cursor : Cursor ssa fn graph) {o : Origin} {inst : MemoryInst (EarlyLowering slice)}
    (sourceAt) {absent} (classified : (SSAStaticCheck.classifyResidualAddPlan ⟨fn, source, .instruction idx⟩ inst).spec () = .other absent)
    {after : CheckEnv slice} {ops remaining : Body slice} {rest : List Origin}
    (checked : Passes (checkOrdinary memory ⟨fn, source, .instruction idx⟩ tables idx cursor.env o inst absent
      cursor.rest cursor.origins) (Leaves ⟨fn, source, .instruction idx⟩ after ops remaining rest))
    (distinct : (bodyIds ops).Nodup)
    (fresh : ∀ id ∈ bodyIds ops, id ∉ registerIds cursor.env ∧ id ∉ cursor.defined) :
    Passes (checkStep memory ssa fn tables source idx functionAt blocks unique supported cursor o inst sourceAt) fun out =>
      out.next.env = after ∧ out.next.rest = remaining ∧ out.next.origins = rest ∧ out.next.block = cursor.block ∧
        out.next.defined = bodyIds ops ++ cursor.defined ∧ out.next.traps = cursor.traps := by
  refine (runs_classify _ inst).seq fun ⟨_, same⟩ => ?_
  obtain rfl := same.trans classified
  refine checked.bind fun _ ⟨_, _, _, _, _, same⟩ => ?_
  subst same
  exact (passes_checkFresh _ distinct fresh).seq fun ids => (passes_prependReversed _ _ _).seq fun _ =>
    (passes_meteredLength _ _).seq fun _ => .pure ⟨rfl, rfl, rfl, rfl, ids.property.1, rfl⟩

/-- The producer's checked addition is accepted, and is the whole of the body. -/
theorem passes_checkAdd (o : Origin) (nr : Nat) (left right : ByteRead slice) :
    Passes (checkAdd site o .u8 left right [checkedAdd o nr left right]) fun out =>
      ∃ consumed disjoint, out = ⟨.reg ⟨nr⟩, .reg ⟨nr + 1⟩, [], consumed, disjoint⟩ :=
  (passes_tick site).seq fun _ => (passes_requireEq site rfl).seq fun _ => (passes_requireEq site rfl).seq fun _ =>
    (passes_requireEq site rfl).seq fun _ => (passes_meteredDisjoint site _ _).seq fun
      | .isFalse meet => (meet (Nat.succ_ne_self nr).symm).elim
      | .isTrue _ => .pure ⟨_, _, rfl⟩

/-- A residual addition ends its block, and the cursor resumes in the continuation the producer put
next. -/
theorem passes_checkResidual {all : List Row} (bound : Bound memory fn all)
    (stored : AList.lookup memory.storage fn = some (classes all)) (cursor : Cursor ssa fn graph) {o : Origin} {x : Var}
    (named : (⟨x.id⟩ : PlaceId) ∈ names all) {l r : Slice0.Atom} {left right : ByteRead slice}
    (readsL : ReadsAs all cursor.env.rho l left) (readsR : ReadsAs all cursor.env.rho r right) {nr nb : Nat}
    {seg : LoweredSegment slice} (rest : cursor.rest = [checkedAdd o nr left right]) (origins : cursor.origins = [])
    (ending : cursor.block.ending =
      .branch (.value ⟨nr + 1⟩) ⟨⟨nb⟩, []⟩ ⟨⟨nb + 1⟩, (contPlan all cursor.env.rho x nr).arguments⟩)
    (reads : ∀ id ∈ registerIds cursor.env, id < nr) (defined : ∀ id ∈ cursor.defined, id < nr)
    (traps : ∀ b ∈ cursor.traps, b.id < nb)
    (trapAt : graph.blocks.find? (·.id == ⟨nb⟩) = some (trapBlock o nb))
    (nextAt : graph.blocks.find? (·.id == ⟨nb + 1⟩) = some ⟨⟨nb + 1⟩, (contPlan all cursor.env.rho x nr).params,
      seg.body, seg.ending, seg.boundaryOrigins⟩) (active) (sourceAt) :
    Passes (checkResidual memory ssa fn tables source idx functionAt blocks unique supported cursor o .u8
      (place x) (memRead l) (memRead r) () [⟨0, .overflow, .residual⟩] [] active sourceAt) fun out =>
      Follows out.next (contPlan all cursor.env.rho x nr).env (contPlan all cursor.env.rho x nr).nextReg (nb + 2) seg := by
  have ids := contParams_ids (classes all) cursor.env.rho (place x) (⟨nr⟩ : SSAValue EarlyTy byteTy) (nr + 2)
  obtain ⟨block, found, reversed, offset, offsetEq, body, boundary, whole, env, known, resume, seen, nodup⟩ := cursor
  obtain rfl : body = [checkedAdd o nr left right] := rest
  obtain rfl : boundary = [] := origins
  refine (passes_checkRead ⟨fn, source, .instruction idx⟩ tables bound _ readsL _).bind fun _ ⟨_, _, _, same⟩ => ?_
  subst same
  refine (passes_checkRead ⟨fn, source, .instruction idx⟩ tables bound _ readsR _).bind fun _ ⟨_, _, _, same⟩ => ?_
  subst same
  refine (passes_checkPlace ⟨fn, source, .instruction idx⟩ tables (bound x named)).seq fun _ =>
    (passes_checkPlaces ⟨fn, source, .instruction idx⟩ tables fun _ member => by cases member).seq fun _ =>
    (passes_checkAdd _ o nr left right).bind fun _ ⟨_, _, same⟩ => ?_
  subst same
  refine (passes_require _ rfl).seq fun _ => (passes_require _ rfl).seq fun _ =>
    (passes_meteredAppend _ _ _).seq fun ⟨_, rfl⟩ => (passes_meteredAppend _ _ _).seq fun ⟨_, rfl⟩ => ?_
  refine (passes_checkGuard ⟨fn, source, .instruction idx⟩ blocks (bound x named) rfl stored _ _ env rfl ending
    trapAt nextAt fun inside => absurd (traps _ inside) (Nat.lt_irrefl nb)).bind fun guard post => ?_
  obtain ⟨trap, next, param, leading, binds⟩ := post
  let plan := contPlan all env.rho x nr
  have within (id : Nat) (member : id ∈ registerIds guard.cont.env) : id ∈ guard.next.params.map (·.2.id) :=
    (congrArg (fun b : EarlySSABlock slice => id ∈ b.params.map (·.2.id)) next).mpr (binds id member)
  have params : guard.next.params.map (·.2.id) = List.range' (nr + 2) (plan.nextReg - (nr + 2)) := by
    rw [next]; exact ids.2
  have bounds {id : Nat} (member : id ∈ guard.next.params.map (·.2.id)) : nr + 2 ≤ id ∧ id < plan.nextReg := by
    rw [params, List.mem_range'_1] at member
    have : nr + 2 < plan.nextReg := ids.1
    omega
  have new {id : Nat} (member : id ∈ [nr, nr + 1]) : nr ≤ id ∧ id < nr + 2 := by
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    omega
  refine (passes_checkFresh _ (ops := [checkedAdd o nr left right]) (show [nr, nr + 1].Nodup by simp) fun id member =>
      ⟨fun m => absurd (reads id m) (Nat.not_lt.mpr (new member).1),
        fun m => absurd (defined id m) (Nat.not_lt.mpr (new member).1)⟩).seq fun ⟨fresh, isNew, _⟩ => ?_
  have before {id : Nat} (member : id ∈ fresh) : id < nr + 2 := by
    rw [isNew] at member
    rcases List.mem_append.mp member with here | old
    · exact (new here).2
    · exact Nat.lt_succ_of_lt (Nat.lt_succ_of_lt (defined id old))
  refine (passes_mapRows _ _ _).seq fun ⟨_, rfl⟩ => (passes_eachRow _ fun id member =>
      (passes_requireAbsent _ fun m => absurd (before m) (Nat.not_lt.mpr (bounds member).1)).seq fun _ =>
        .pure trivial).seq fun _ => (passes_reverseRows _ _).seq fun _ =>
    (passes_meteredLength _ _).seq fun _ => (passes_meteredAppend _ _ _).seq fun ⟨_, rfl⟩ => .pure ?_
  have tail : guard.cont.tail = guard.next.body := by rw [guard.cont.whole, leading]; rfl
  refine ⟨?_, tail.trans (congrArg Block.body next), congrArg Block.boundaryOrigins next,
    congrArg Block.ending next, fun id m => (bounds (within id m)).2,
    fun id m => ?_, fun b m => ?_⟩
  · have resumes := guard.cont.rename.2.2.1
    rw [stored, param] at resumes
    exact resumes
  · rcases List.mem_append.mp m with param | old
    · exact (bounds param).2
    · have := before old
      have : nr + 2 < plan.nextReg := ids.1
      change id < plan.nextReg
      omega
  · rcases List.mem_cons.mp m with same | old
    · rw [same.trans trap]; exact Nat.lt_succ_of_lt (Nat.lt_succ_self nb)
    · exact Nat.lt_succ_of_lt (Nat.lt_succ_of_lt (traps b old))

/-- The step form of `passes_checkResidual`. -/
theorem passes_residualStep {all : List Row} (bound : Bound memory fn all)
    (stored : AList.lookup memory.storage fn = some (classes all)) (cursor : Cursor ssa fn graph) {o : Origin} {x : Var}
    (named : (⟨x.id⟩ : PlaceId) ∈ names all) {l r : Slice0.Atom} {left right : ByteRead slice}
    (readsL : ReadsAs all cursor.env.rho l left) (readsR : ReadsAs all cursor.env.rho r right) {nr nb : Nat}
    {seg : LoweredSegment slice} {extra nextReg nextBlock}
    (follows : Follows cursor cursor.env.rho nr nb ⟨[checkedAdd o nr left right],
      .branch (.value ⟨nr + 1⟩) ⟨⟨nb⟩, []⟩ ⟨⟨nb + 1⟩, (contPlan all cursor.env.rho x nr).arguments⟩, [], extra,
      nextReg, nextBlock⟩)
    (trapAt : graph.blocks.find? (·.id == ⟨nb⟩) = some (trapBlock o nb))
    (nextAt : graph.blocks.find? (·.id == ⟨nb + 1⟩) = some ⟨⟨nb + 1⟩, (contPlan all cursor.env.rho x nr).params,
      seg.body, seg.ending, seg.boundaryOrigins⟩) (sourceAt) :
    Passes (checkStep memory ssa fn tables source idx functionAt blocks unique supported cursor o
      (Row.memInst ⟨o, ⟨x, .add l r⟩, .residual⟩) sourceAt) fun out =>
      Follows out.next (contPlan all cursor.env.rho x nr).env (contPlan all cursor.env.rho x nr).nextReg (nb + 2) seg := by
  obtain ⟨-, rest, origins, ending, reads, defined, traps⟩ := follows
  refine (runs_classify ⟨fn, source, .instruction idx⟩ _).seq fun ⟨_, same⟩ => ?_
  obtain rfl := same.trans (show _ = ResidualPlainAddView.residual .u8 (place x) (memRead l) (memRead r) ()
    [⟨0, .overflow, .residual⟩] [] ⟨_, .head _, rfl, rfl⟩ from rfl)
  exact (passes_checkResidual tables source idx functionAt blocks unique supported bound stored cursor named readsL
    readsR rest origins ending reads defined traps trapAt nextAt _ _).bind fun _ post => .pure post

section Rows

variable {all : List Row} (bound : Bound memory fn all) (cursor : Cursor ssa fn graph) {o : Origin} {x : Var}
  (named : (⟨x.id⟩ : PlaceId) ∈ names all) {env : Env slice} {nr nb : Nat} {body : Body slice} {ending}
  {origins : List Origin} {extra nextReg nextBlock}

include bound named

theorem passes_beginStep (follows : Follows cursor env nr nb ⟨body, ending, o :: origins, extra, nextReg, nextBlock⟩)
    (sourceAt) :
    Passes (checkStep memory ssa fn tables source idx functionAt blocks unique supported cursor o
      (.beginLifetime ⟨x.id⟩) sourceAt) fun out =>
      Follows out.next env nr nb ⟨body, ending, origins, extra, nextReg, nextBlock⟩ := by
  refine (passes_ordinaryStep tables source idx functionAt blocks unique supported cursor sourceAt (absent := id) rfl
    (ops := []) (by rw [follows.origins]; exact passes_checkBegin ⟨fn, source, .instruction idx⟩ tables bound idx _ _ _ o named)
    .nil nofun).mono fun out post => ?_
  obtain ⟨env', rest, tail, block, defined, traps⟩ := post
  exact ⟨by rw [env']; exact follows.env, rest.trans follows.rest, tail, by rw [block]; exact follows.ending,
    by rw [env']; exact follows.reads, by rw [defined]; exact follows.defined, by rw [traps]; exact follows.traps⟩

theorem passes_bindStep (follows : Follows cursor env nr nb ⟨body, ending, o :: origins, extra, nextReg, nextBlock⟩)
    {a : Slice0.Atom} {read : ByteRead slice} (reads : ReadsAs all env a read) (d sourceAt) :
    Passes (checkStep memory ssa fn tables source idx functionAt blocks unique supported cursor o
      (Row.memInst ⟨o, ⟨x, .atom a⟩, d⟩) sourceAt) fun out =>
      Follows out.next (env.set ⟨x.id⟩ ⟨byteTy, read⟩) nr nb ⟨body, ending, origins, extra, nextReg, nextBlock⟩ := by
  obtain rfl := follows.env
  refine (passes_ordinaryStep tables source idx functionAt blocks unique supported cursor sourceAt (absent := id) rfl
    (ops := []) (by rw [follows.origins]; exact passes_checkBind ⟨fn, source, .instruction idx⟩ tables bound idx _ _ _ o named reads)
    .nil nofun).mono fun out post => ?_
  obtain ⟨env', rest, tail, block, defined, traps⟩ := post
  exact ⟨by rw [env', CheckEnv.rho_insert]; rfl, rest.trans follows.rest, tail, by rw [block]; exact follows.ending,
    fun id m => (registerIds_insert (env' ▸ m)).elim (readsAs_below reads follows.reads) (follows.reads id),
    by rw [defined]; exact follows.defined, by rw [traps]; exact follows.traps⟩

theorem passes_plainStep {l r : Slice0.Atom} {left right : ByteRead slice}
    (follows : Follows cursor env nr nb ⟨plainAdd o nr left right :: body, ending, origins, extra, nextReg, nextBlock⟩)
    (readsL : ReadsAs all env l left) (readsR : ReadsAs all env r right) (sourceAt) :
    Passes (checkStep memory ssa fn tables source idx functionAt blocks unique supported cursor o
      (Row.memInst ⟨o, ⟨x, .add l r⟩, .discharged⟩) sourceAt) fun out =>
      Follows out.next (env.set ⟨x.id⟩ ⟨byteTy, .value ⟨nr⟩⟩) (nr + 1) nb
        ⟨body, ending, origins, extra, nextReg, nextBlock⟩ := by
  obtain rfl := follows.env
  have later {id : Nat} (m : id < nr) : id < nr + 1 := Nat.lt_succ_of_lt m
  have absent : ¬ (Row.memInst ⟨o, ⟨x, .add l r⟩, .discharged⟩ : MemoryInst (EarlyLowering slice)).HasResidualAdd := by
    rintro ⟨_, member, residual, _⟩
    cases List.mem_singleton.mp member
    cases residual
  refine (passes_ordinaryStep tables source idx functionAt blocks unique supported cursor sourceAt
    (absent := absent) rfl
    (ops := [plainAdd o nr left right])
    (by rw [follows.rest]; exact passes_checkPlainAdd ⟨fn, source, .instruction idx⟩ tables bound idx _ _ _ o named nr readsL readsR absent)
    (show [nr].Nodup by simp) fun id member => ?_).mono fun out post => ?_
  · obtain rfl : id = nr := List.mem_singleton.mp member
    exact ⟨fun m => Nat.lt_irrefl _ (follows.reads _ m), fun m => Nat.lt_irrefl _ (follows.defined _ m)⟩
  · obtain ⟨env', rest, tail, block, defined, traps⟩ := post
    refine ⟨by rw [env', CheckEnv.rho_insert]; rfl, rest, tail.trans follows.origins, by rw [block]; exact follows.ending,
      fun id m => ?_, fun id m => ?_, by rw [traps]; exact follows.traps⟩
    · rcases registerIds_insert (env' ▸ m) with here | old
      · cases here; exact Nat.lt_succ_self nr
      · exact later (follows.reads id old)
    · rw [defined] at m
      rcases List.mem_cons.mp m with rfl | old
      · exact Nat.lt_succ_self _
      · exact later (follows.defined id old)

end Rows

/-- **The walk accepts the rows the producer lowered**, and ends where the producer returned. -/
theorem passes_walk {all : List Row} (bound : Bound memory fn all)
    (stored : AList.lookup memory.storage fn = some (classes all)) {sourceLocals sourceGraph}
    (sourceAt : AList.lookup memory.functions fn = some (sourceLocals, sourceGraph)) (block : EarlyMemBlock slice)
    (member : block ∈ sourceGraph.blocks.toList) {ret : Slice0.Atom} {rows : List Row} {env : Env slice} {nr nb : Nat}
    {seg : LoweredSegment slice} (lowers : Lowers all ret rows env nr nb seg) :
    ∀ (idx : Nat) (cursor : Cursor ssa fn graph), Follows cursor env nr nb seg →
      (∀ b ∈ seg.extraBlocks, graph.blocks.find? (·.id == b.id) = some b) →
      ∀ suffix : block.body.drop idx = memBody rows,
      Passes (walk memory ssa fn tables sourceAt functionAt blocks unique supported block member idx cursor
        (memBody rows) suffix) fun out =>
        ∃ read, ReadsAs all out.final.env.rho ret read ∧ out.final.rest = [] ∧
          out.final.block.ending = .ret (some ⟨byteTy, read⟩) := by
  induction lowers with
  | ret reads =>
    intro idx cursor follows _ suffix
    exact (passes_require _ (by rw [follows.origins]; rfl)).seq fun _ =>
      .pure ⟨_, follows.env ▸ reads, follows.rest, follows.ending⟩
  | atom named reads _ ih =>
    intro idx cursor follows placed suffix
    refine (passes_tick _).seq fun _ => (passes_beginStep tables block.id idx functionAt blocks unique supported bound
      cursor named follows _).bind fun begun follows => ?_
    refine Passes.bind (mid := fun out => ∃ read, ReadsAs all out.final.env.rho ret read ∧ out.final.rest = [] ∧
      out.final.block.ending = .ret (some ⟨byteTy, read⟩)) ?_ fun _ post => .pure post
    refine (passes_tick _).seq fun _ => (passes_bindStep tables block.id (idx + 1) functionAt blocks unique supported
      bound _ named follows reads _ _).bind fun stepped follows => ?_
    exact (ih (idx + 2) stepped.next follows placed _).bind fun _ post => .pure post
  | discharged named readsL readsR _ ih =>
    intro idx cursor follows placed suffix
    refine (passes_tick _).seq fun _ => (passes_beginStep tables block.id idx functionAt blocks unique supported bound
      cursor named follows _).bind fun begun follows => ?_
    refine Passes.bind (mid := fun out => ∃ read, ReadsAs all out.final.env.rho ret read ∧ out.final.rest = [] ∧
      out.final.block.ending = .ret (some ⟨byteTy, read⟩)) ?_ fun _ post => .pure post
    refine (passes_tick _).seq fun _ => (passes_plainStep tables block.id (idx + 1) functionAt blocks unique supported
      bound _ named follows readsL readsR _).bind fun stepped follows => ?_
    exact (ih (idx + 2) stepped.next follows placed _).bind fun _ post => .pure post
  | residual named readsL readsR _ ih =>
    intro idx cursor follows placed suffix
    refine (passes_tick _).seq fun _ => (passes_beginStep tables block.id idx functionAt blocks unique supported bound
      cursor named follows _).bind fun begun follows => ?_
    refine Passes.bind (mid := fun out => ∃ read, ReadsAs all out.final.env.rho ret read ∧ out.final.rest = [] ∧
      out.final.block.ending = .ret (some ⟨byteTy, read⟩)) ?_ fun _ post => .pure post
    obtain rfl := follows.env
    refine (passes_tick _).seq fun _ => (passes_residualStep tables block.id (idx + 1) functionAt blocks unique supported
      bound stored _ named readsL readsR follows (placed _ (.head _)) (placed _ (.tail _ (.head _))) _).bind
      fun stepped follows => ?_
    exact (ih (idx + 2) stepped.next follows (fun b m => placed b (.tail _ (.tail _ m))) _).bind
        fun _ post => .pure post

end Concrete.Memory.SSARenamingCheck
