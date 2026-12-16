import Concrete.Memory.SSARenamingComplete.Segment
import Concrete.Memory.SSAStaticCheck
import Concrete.Memory.Slice0Form

/-!
# The additions of the producer's output match the source's

`checkAddsMetered` pairs the additions of the two programs, each with one of the same function,
origin and kind, the residual ones with guarded operations. The producer emits the additions in the
source's order with the source's origins and kinds, and guards every residual one, so the greedy
matching is full, also when several additions share an origin.
-/

namespace Concrete.Memory.SSAStaticCheck

open Concrete.Interfaces ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.SSARenamingCheck Concrete.Memory.Slice0Shape
open ReferenceSSA ReferenceSSA.Register
open Concrete.Core.LowerMIR (byteTy)

variable {slice : Slice} {profile : Profile} (site : Occurrence)

/-! ## The rows -/

section Rows

variable {I P T : Type}

theorem passes_instructionRowsMetered (functions : AList FnId (LocalTypes EarlyTy × CFG P I T)) :
    Passes (instructionRowsMetered site functions) :=
  (passes_meteredFlatMap site fun _ _ => (passes_meteredArrayRows site _).seq fun _ =>
    (passes_meteredFlatMap site fun _ _ => (passes_meteredZipIdx site _ 0).seq fun _ =>
      (passes_meteredMap site fun _ _ => .pure trivial).seq fun _ => .pure trivial).seq fun _ => .pure trivial).total

theorem instructionRows_distinct {fn : FnId} {locals : LocalTypes EarlyTy} {graph : CFG P I T}
    (ids : (graph.blocks.toList.map Block.id).Nodup) :
    ((instructionRows [(fn, locals, graph)]).map (·.occ)).Nodup := by
  simp only [instructionRows, List.flatMap_cons, List.flatMap_nil, List.append_nil, List.map_flatMap, List.map_map]
  refine List.pairwise_flatMap.mpr ⟨fun block _ => ?_, (List.pairwise_map.mp ids).imp
      fun different a ha b hb same => ?_⟩
  · have positions : (block.body.zipIdx.map Prod.snd).Nodup := by
      rw [List.zipIdx_map_snd]; exact List.nodup_range'
    exact List.pairwise_map.mpr ((List.pairwise_map.mp positions).imp fun different same =>
      different (OccurrenceSlot.instruction.inj (congrArg Occurrence.slot same)))
  · obtain ⟨_, _, rfl⟩ := List.mem_map.mp ha
    obtain ⟨_, _, rfl⟩ := List.mem_map.mp hb
    exact different (congrArg Occurrence.block same)

theorem filterMap_instructionRows {K : Type} (kind : I → Option K) (fn : FnId) (locals : LocalTypes EarlyTy)
    (graph : CFG P I T) :
    (instructionRows [(fn, locals, graph)]).filterMap (fun row => (kind row.op).map (row.fn, ·)) =
      (graph.blocks.toList.flatMap fun block => block.body.filterMap kind).map (fn, ·) := by
  simp only [instructionRows, List.flatMap_cons, List.flatMap_nil, List.append_nil, List.filterMap_flatMap,
    List.map_flatMap, List.filterMap_map, List.map_filterMap]
  congr 1
  funext block
  have ops : block.body.zipIdx.map Prod.fst = block.body := List.zipIdx_map_fst ..
  conv => rhs; rw [← ops, List.filterMap_map]
  rfl

end Rows

/-- The entries of the rows, when each row passes: their keys in order, each with its own occurrence. -/
theorem passes_entries {A B K : Type} {f : A → Option (Option B)}
    {visit : (a : A) → CheckM { result : Option (Option B) // result = f a }} (key : B → K) (good : B → Prop)
    (keyOf : A → Option K) : {rows : List A} →
    (∀ a ∈ rows, Passes (visit a) fun out => ∃ entry, out.val = some entry ∧ entry.map key = keyOf a ∧ ∀ b ∈ entry, good b) →
    Passes (meteredFilterMapOption site f visit rows) fun out =>
      ∃ entries, out.val = some entries ∧ entries.map key = rows.filterMap keyOf ∧ ∀ b ∈ entries, good b
  | [], _ => .pure ⟨[], rfl, rfl, nofun⟩
  | a :: rows, each => (passes_tick site).seq fun _ => (each a (.head _)).bind fun out ⟨entry, found, keyed, fine⟩ => by
      obtain ⟨_, spec⟩ := out
      subst found
      refine (passes_entries key good keyOf fun b member => each b (.tail _ member)).bind
        fun ⟨_, whole⟩ ⟨entries, found, keys, rest⟩ => .pure ?_
      subst found
      rw [List.filterMap_cons, ← keyed, ← keys]
      cases entry with
      | none => exact ⟨entries, rfl, rfl, rest⟩
      | some b => exact ⟨b :: entries, rfl, rfl, fun c member =>
          (List.mem_cons.mp member).elim (fun same => same ▸ fine b rfl) (rest c)⟩

/-! ## Keys and matching -/

variable {m : Mem slice profile} {s : Reg slice profile}

instance : ChargesOnly AddKind where
  passes site
    | .plain ty => ChargesOnly.passes site ty
    | .checked _ => .pure trivial

abbrev AddKey := FnId × Origin × AddKind

def SourceEntry.key (entry : SourceEntry m) : AddKey := (entry.occ.fn, entry.op.origin, entry.kind)
def TargetEntry.key (entry : TargetEntry s) : AddKey := (entry.occ.fn, entry.origin, entry.kind)

/-- A checked addition of the target guards its continuation. -/
def TargetEntry.Guarded (entry : TargetEntry s) : Prop := ∀ t, entry.kind = .checked t → entry.isGuard = true

theorem eligible_iff {src : SourceEntry m} {dst : TargetEntry s} (guarded : dst.Guarded) :
    eligible src dst = true ↔ src.key = dst.key := by
  simp only [eligible, SourceEntry.key, TargetEntry.key, Bool.and_eq_true, decide_eq_true_eq, Prod.mk.injEq]
  refine ⟨And.left, fun same => ⟨same, ?_⟩⟩
  obtain ⟨occ, op, atOp, add⟩ := src
  cases add with
  | plain | checked => rfl
  | residual t => rw [guarded t same.2.2.symm, Bool.or_true]

theorem passes_eligibleMetered (src : SourceEntry m) (dst : TargetEntry s) : Passes (eligibleMetered site src dst) :=
  (passes_meteredEq site _ _).seq fun
    | .isTrue _ => .pure trivial
    | .isFalse _ => .pure trivial

theorem reserveResidualFirst_perm (sources : List (SourceEntry m)) : (reserveResidualFirst sources).Perm sources := by
  induction sources with
  | nil => exact .nil
  | cons entry rest ih =>
    have priority : entry.priority = 0 ∨ entry.priority = 1 ∨ entry.priority = 2 := by
      obtain ⟨_, _, _, add⟩ := entry
      cases add <;> simp [SourceEntry.priority]
    unfold reserveResidualFirst at ih ⊢
    rcases priority with first | second | third
    · simpa [first] using ih
    · rw [List.append_assoc] at ih ⊢
      simpa [second] using List.perm_middle.trans (ih.cons entry)
    · simpa [third] using List.perm_middle.trans (ih.cons entry)

theorem passes_orderSources (sources : List (SourceEntry m)) : Passes (orderSources site sources) :=
  (passes_meteredFilter site fun _ _ => .pure trivial).seq fun _ => (passes_meteredFilter site
      fun _ _ => .pure trivial).seq fun _ =>
  (passes_meteredFilter site fun _ _ => .pure trivial).seq fun _ => (passes_meteredAppend site _ _).seq fun _ =>
  (passes_meteredAppend site _ _).seq fun _ => .pure trivial

/-- The matching is full when each function's sources have its targets' keys: it pairs the entries of each
listed function's buckets, as often as `fns` lists the function. Each entry is used once when `fns` has no
repetition, which the caller shows. -/
theorem passes_matchFunctionAdds {sources : List (FnId × SourceEntry m)} {targets : List (FnId × TargetEntry s)}
    (sourceIndex : KeyBuckets sources) (targetIndex : KeyBuckets targets) : {fns : List FnId} →
    (∀ fn ∈ fns, (∀ dst ∈ bucketValues targets fn, dst.Guarded) ∧
      ((bucketValues sources fn).map (·.key)).Perm ((bucketValues targets fn).map (·.key))) →
    Passes (matchFunctionAdds site sourceIndex targetIndex fns) fun out =>
      (out.val.map Prod.fst).Perm (fns.flatMap (bucketValues sources)) ∧
        (out.val.map Prod.snd).Perm (fns.flatMap (bucketValues targets))
  | [], _ => .pure ⟨.nil, .nil⟩
  | fn :: fns, each => by
    obtain ⟨guarded, keys⟩ := each fn (.head _)
    refine (passes_tick site).seq fun _ => (passes_bucketFind site sourceIndex fn).seq fun ⟨_, source⟩ =>
      (passes_bucketFind site targetIndex fn).seq fun ⟨_, target⟩ => (passes_orderSources site _).seq
          fun ⟨_, ordered⟩ => ?_
    subst source target ordered
    have order := reserveResidualFirst_perm (bucketValues sources fn)
    refine (passes_matchAllWith (passes_tick site) (passes_eligibleMetered site) (·.key) (·.key) _ _
      (fun _ _ dst member => eligible_iff (guarded dst member)) ((order.map _).trans keys)).bind fun found full => ?_
    obtain ⟨⟨here, first, second, _⟩, rfl⟩ := Option.isSome_iff_exists.mp full
    refine (passes_matchFunctionAdds sourceIndex targetIndex fun fn member => each fn (.tail _ member)).bind
      fun tail ⟨left, right⟩ => (passes_meteredAppend site _ _).seq fun ⟨_, joined⟩ => .pure ?_
    subst joined
    rw [List.map_append, List.map_append, List.flatMap_cons, List.flatMap_cons]
    exact ⟨(first ▸ order : (here.map Prod.fst).Perm _).append left, second.symm.append right⟩

/-! ## Buckets -/

theorem bucket_keys {B : Type} (key : B → AddKey) (rows : List B) (fn : FnId) :
    (bucketValues (rows.map fun b => ((key b).1, b)) fn).map key = (rows.map key).filter (·.1 == fn) := by
  induction rows with
  | nil => rfl
  | cons b rows ih =>
    simp only [bucketValues, List.map_cons, List.filter_cons] at ih ⊢
    split <;> simp [ih]

theorem buckets_distinct {B : Type} (occ : B → Occurrence) {rows : List B} (distinct : (rows.map occ).Nodup)
    {fns : List FnId} (unique : fns.Nodup) :
    ((fns.flatMap (bucketValues (rows.map fun b => ((occ b).fn, b)))).map occ).Nodup := by
  have inside {fn : FnId} {b : B} (member : b ∈ bucketValues (rows.map fun b => ((occ b).fn, b)) fn)
      : (occ b).fn = fn := by
    obtain ⟨⟨_, _⟩, kept, rfl⟩ := List.mem_map.mp member
    obtain ⟨member, same⟩ := List.mem_filter.mp kept
    obtain ⟨_, _, eq⟩ := List.mem_map.mp member
    cases eq
    exact eq_of_beq same
  rw [List.map_flatMap]
  refine List.pairwise_flatMap.mpr ⟨fun fn _ => ?_, unique.imp fun different a ha b hb same => ?_⟩
  · refine distinct.sublist (List.Sublist.map occ ?_)
    have whole := (List.filter_sublist (p := fun row => row.1 == fn)
      (l := rows.map fun b => ((occ b).fn, b))).map Prod.snd
    rwa [List.map_map, show (Prod.snd ∘ fun b => ((occ b).fn, b)) = id from rfl, List.map_id] at whole
  · obtain ⟨_, inA, rfl⟩ := List.mem_map.mp ha
    obtain ⟨_, inB, rfl⟩ := List.mem_map.mp hb
    exact different ((inside inA).symm.trans ((congrArg Occurrence.fn same).trans (inside inB)))

/-! ## The source's additions -/

def SourceAdd.kind {inst : MemoryInst (EarlyLowering slice)} : SourceAdd inst → AddKind
  | .residual t _ | .checked t _ => .checked t
  | .plain ty _ => .plain ty

/-- The addition a source row contributes: its origin and kind. -/
def rowKey (row : Row) : Option (Origin × AddKind) :=
  match row.stmt.e, row.disposition with
  | .atom _, _ => none
  | .add .., .residual => some (row.origin, .checked .u8)
  | .add .., .discharged => some (row.origin, .plain byteTy)

/-- The addition a Memory operation contributes. -/
def sourceKey (op : LocatedOp (MemoryInst (EarlyLowering slice))) : Option (Origin × AddKind) :=
  match op.instruction with
  | .op (opcode := .arithmetic (.plain .add)) (ty := ty) _ _ _ checks _ =>
    some (op.origin, if checks.any (·.disposition == .residual) then .checked .u8 else .plain ty)
  | _ => none

theorem memBody_keys (rows : List Row) : (memBody (slice := slice) rows).filterMap sourceKey = rows.filterMap rowKey := by
  induction rows with
  | nil => rfl
  | cons row rows ih =>
    obtain ⟨o, ⟨x, e⟩, d⟩ := row
    change List.filterMap sourceKey (⟨o, .beginLifetime ⟨x.id⟩⟩ :: ⟨o, _⟩ :: memBody rows) = _
    cases e with
    | atom => exact ih
    | add => cases d <;> exact congrArg (List.cons _) ih

theorem runs_sourceAddPlan (inst : MemoryInst (EarlyLowering slice)) : (sourceAddPlan site inst).Runs := by
  refine (runs_classify site inst).bind fun view => ?_
  cases view with
  | residual | malformed => exact .pure _
  | other =>
    change (sourceOrdinaryPlan site inst).Runs
    unfold sourceOrdinaryPlan
    split
    · refine .bind (WorkPlan.runs_all site _ _) fun _ => ?_
      split <;> exact .pure _
    all_goals exact .pure _

theorem passes_sourceAddPlan {rows : List Row} {op : LocatedOp (MemoryInst (EarlyLowering slice))}
    (member : op ∈ memBody rows) :
    Passes (sourceAddPlan site op.instruction).run fun out =>
      ∃ add, out.val = some add ∧ add.map (fun add => (op.origin, add.kind)) = sourceKey op := by
  obtain ⟨⟨o, ⟨x, e⟩, d⟩, _, member⟩ := List.mem_flatMap.mp member
  rcases List.mem_cons.mp member with rfl | member
  · exact .pure ⟨none, rfl, rfl⟩
  obtain rfl := List.mem_singleton.mp member
  cases e with
  | atom => exact .pure ⟨none, rfl, rfl⟩
  | add l r =>
    cases d <;> exact (runs_sourceAddPlan site _).mono fun out _ => ⟨_, out.property, rfl⟩

theorem passes_sourceEntryMetered {rows : List Row} (row : {r : SourceRow slice // r ∈ instructionRows m.functions})
    (member : row.val.op ∈ memBody rows) :
    Passes (sourceEntryMetered row) fun out => ∃ entry, out.val = some entry ∧
      entry.map (fun entry => (entry.occ, entry.key)) =
        ((sourceKey row.val.op).map (row.val.fn, ·)).map (row.val.occ, ·) := by
  refine (passes_sourceAddPlan _ member).bind fun ⟨_, _⟩ ⟨add, found, key⟩ => .pure ?_
  subst found
  refine ⟨_, rfl, ?_⟩
  rw [← key]
  cases add with
  | none => rfl
  | some add => cases add <;> rfl

/-! ## The target's additions -/

def targetKey : SSAOp (EarlyLowering slice) → Option (Origin × AddKind)
  | .located o (.op (opcode := .arithmetic (.plain .add)) (ty := ty) ..) => some (o, .plain ty)
  | .located o (.addWithOverflow t ..) => some (o, .checked t)
  | _ => none

/-- **The producer emits the rows' additions, in order**, across the blocks of their segment. -/
theorem lowers_keys {all rows : List Row} {ret : Slice0.Atom} {env : Env slice} {nr nb : Nat}
    {seg : LoweredSegment slice}
    (lowers : Lowers all ret rows env nr nb seg) :
    seg.body.filterMap targetKey ++ seg.extraBlocks.flatMap (·.body.filterMap targetKey) = rows.filterMap rowKey := by
  induction lowers with
  | ret => rfl
  | atom _ _ _ ih => exact ih
  | discharged _ _ _ _ ih => exact congrArg (List.cons _) ih
  | residual _ _ _ _ ih => exact congrArg (List.cons _) ih

/-- What the producer emits at a position with `after` operations behind it in its block: a discharged
addition, or a residual one, which ends its block and is followed by its trap block and its
continuation. -/
inductive Emitted (blocks : List (EarlySSABlock slice)) (after : Nat) (ending : EarlySSATerm slice) :
    SSAOp (EarlyLowering slice) → Prop
  | plain (o nr left right) : Emitted blocks after ending (plainAdd o nr left right)
  | checked {o nr nb left right} {args : List (TypedRead slice)} {next : EarlySSABlock slice} : after = 0 →
      ending = .branch (.value ⟨nr + 1⟩) ⟨⟨nb⟩, []⟩ ⟨⟨nb + 1⟩, args⟩ → trapBlock o nb ∈ blocks → next ∈ blocks →
      next.id = ⟨nb + 1⟩ → args.map Sigma.fst = next.params.map Sigma.fst → ⟨byteTy, .value ⟨nr⟩⟩ ∈ args →
      Emitted blocks after ending (checkedAdd o nr left right)

theorem Emitted.mono {blocks more : List (EarlySSABlock slice)} {after ending op} (sub : ∀ b ∈ blocks, b ∈ more)
    (emitted : Emitted blocks after ending op) : Emitted more after ending op := by
  cases emitted with
  | plain => exact .plain ..
  | checked last term trapIn nextIn id types arg => exact .checked last term (sub _ trapIn) (sub _ nextIn) id types arg

theorem contPlan_types (all : List Row) (env : Env slice) (x : Var) (nr : Nat) :
    (contPlan all env x nr).arguments.map Sigma.fst = (contPlan all env x nr).params.map Sigma.fst := by
  dsimp only [contPlan, continuationPlan]
  rw [List.map_cons, List.map_cons, allocFreshParams_types, List.map_map, List.map_map]
  rfl

theorem lowers_emitted {all rows : List Row} {ret : Slice0.Atom} {env : Env slice} {nr nb : Nat}
    {seg : LoweredSegment slice}
    (lowers : Lowers all ret rows env nr nb seg) :
    (∀ idx op, seg.body[idx]? = some op → Emitted seg.extraBlocks (seg.body.length - (idx + 1)) seg.ending op) ∧
      ∀ b ∈ seg.extraBlocks, ∀ idx op, b.body[idx]? = some op →
        Emitted seg.extraBlocks (b.body.length - (idx + 1)) b.ending op := by
  induction lowers with
  | ret => exact ⟨nofun, nofun⟩
  | atom _ _ _ ih => exact ih
  | discharged _ _ _ _ ih =>
    refine ⟨fun idx op found => ?_, ih.2⟩
    cases idx with
    | zero => cases found; exact .plain ..
    | succ idx =>
      have := ih.1 idx op found
      rwa [← Nat.add_sub_add_right _ 1] at this
  | residual _ _ _ _ ih =>
    refine ⟨fun idx op found => ?_, fun b member idx op found => ?_⟩
    · cases idx with
      | zero =>
        cases found
        exact .checked rfl rfl (.head _) (.tail _ (.head _)) rfl (contPlan_types ..) (.head _)
      | succ => cases found
    · rcases List.mem_cons.mp member with rfl | member
      · cases found
      rcases List.mem_cons.mp member with rfl | member
      · exact (ih.1 idx op found).mono fun _ m => .tail _ (.tail _ m)
      · exact (ih.2 b member idx op found).mono fun _ m => .tail _ (.tail _ m)

/-! ## Guards -/

/-- The plan runs to a value satisfying `post`. -/
def Finds {α : Type} (plan : OptionT WorkPlan α) (post : α → Prop := fun _ => True) : Prop :=
  Passes plan.run.run fun out => ∃ a, out.val = some a ∧ post a

theorem passes_map {α β : Type} {plan : WorkPlan α} (f : α → β) {mid : α → Prop} {post : β → Prop}
    (head : Passes plan.run fun out => mid out.val) (imp : ∀ a, mid a → post (f a)) :
    Passes (f <$> plan).run fun out => post out.val :=
  Passes.bind head fun a holds => Passes.seq (.pure trivial) fun ⟨_, same⟩ => .pure (by subst same; exact imp _ holds)

theorem Finds.pure {α : Type} (a : α) : Finds (Pure.pure a : OptionT WorkPlan α) := Passes.pure ⟨a, rfl, trivial⟩

theorem Finds.bind {α β : Type} {first : OptionT WorkPlan α} {next : α → OptionT WorkPlan β} {mid : α → Prop}
    {post : β → Prop}
    (head : Finds first mid) (tail : ∀ a, mid a → Finds (next a) post) : Finds (first >>= next) post := by
  refine Passes.bind head fun ⟨_, _⟩ ⟨a, found, holds⟩ => ?_
  subst found
  exact Passes.bind (tail a holds) fun _ post => .pure post

theorem Finds.lift {α β : Type} {first : WorkPlan α} {next : α → OptionT WorkPlan β} {post : β → Prop}
    (head : first.Runs) (tail : ∀ a, Finds (next a) post) : Finds (OptionT.lift first >>= next) post :=
  Finds.bind (mid := fun _ => True) (Passes.seq head fun _ => Passes.seq (.pure trivial)
      fun out => .pure ⟨_, out.property, trivial⟩)
    fun a _ => tail a

theorem Finds.observe {α β : Type} {expected : Option α} {plan : WorkPlan { result : Option α // result = expected }}
    {next : { a : α // expected = some a } → OptionT WorkPlan β} {post : β → Prop} (head : plan.Runs)
    (found : expected.isSome = true) (tail : ∀ a, (same : expected = some a) → Finds (next ⟨a, same⟩) post) :
    Finds (WorkPlan.observe plan >>= next) post := by
  obtain ⟨a, rfl⟩ := Option.isSome_iff_exists.mp found
  refine Finds.bind (mid := fun _ => True) ?_ fun a _ => tail a.val a.property
  exact Passes.seq head fun ⟨⟨_, rfl⟩, _⟩ => Passes.seq (.pure trivial) fun out => .pure ⟨_, out.property, trivial⟩

theorem passes_argReadsValueMetered {ty : EarlyTy} (val : SSAValue EarlyTy ty) (arg : TypedRead slice) :
    Passes (argReadsValueMetered site val arg) :=
  (passes_meteredEq site _ _).seq fun
    | .isFalse _ => .pure trivial
    | .isTrue _ => (ChargesOnly.passes site _).seq fun _ => (ChargesOnly.passes site _).seq fun _ => .pure trivial

theorem finds_guardShapePlan {graph : EarlySSAGraph slice} {block : EarlySSABlock slice} {idx : Nat} {o : Origin}
    {nr nb : Nat} {left right : ByteRead slice} {args : List (TypedRead slice)} {next : EarlySSABlock slice}
    (last : idx + 1 = block.body.length)
    (ending : block.ending = .branch (.value ⟨nr + 1⟩) ⟨⟨nb⟩, []⟩ ⟨⟨nb + 1⟩, args⟩)
    (trapAt : graph.blocks.find? (·.id == ⟨nb⟩) = some (trapBlock o nb))
    (nextAt : graph.blocks.find? (·.id == ⟨nb + 1⟩) = some next)
    (types : args.map Sigma.fst = next.params.map Sigma.fst) (passed : ⟨byteTy, .value ⟨nr⟩⟩ ∈ args)
    (fetched : block.body[idx]? = some (checkedAdd o nr left right)) :
    Finds (guardShapePlan site graph block idx o .u8 ⟨nr⟩ ⟨nr + 1⟩ left right fetched) := by
  have nextId : next.id = ⟨nb + 1⟩ := by simpa using Array.find?_some nextAt
  obtain ⟨id, params, body, term, boundary⟩ := block
  obtain rfl := ending
  refine .lift (WorkPlan.runs_length site _) fun ⟨_, length⟩ => .lift (WorkPlan.runs_reserve (ChargesOnly.passes site _)) fun _ => ?_
  subst length
  rw [dite_eq_left ⟨last, Nat.ne_of_lt (Nat.lt_succ_self nr)⟩]
  refine .observe (WorkPlan.runs_arrayFind site (fun _ => (ChargesOnly.passes site _).seq fun _ => .pure trivial) _)
    (by rw [trapAt]; rfl) fun trap isTrap => ?_
  obtain rfl := Option.some.inj (trapAt.symm.trans isTrap)
  refine .observe (WorkPlan.runs_arrayFind site (fun _ => (ChargesOnly.passes site _).seq fun _ => .pure trivial) _)
    (by rw [nextAt]; rfl) fun cont isNext => ?_
  obtain rfl := Option.some.inj (nextAt.symm.trans isNext)
  refine .lift (WorkPlan.runs_map site _ _) fun ⟨_, argTypes⟩ => .lift (WorkPlan.runs_map site _ _)
      fun ⟨_, paramTypes⟩ =>
    .lift (WorkPlan.runs_listEq site _ _) fun ⟨_, typeMatch⟩ => .lift (WorkPlan.runs_equal site _ _) fun _ =>
    .lift (WorkPlan.runs_reserve (ChargesOnly.passes site _)) fun _ => ?_
  subst argTypes paramTypes typeMatch
  rw [dite_eq_left ⟨rfl, rfl, rfl, rfl, rfl,
    fun same => Nat.succ_ne_self nb (congrArg BlockId.id (nextId.symm.trans same)), decide_eq_true types⟩]
  refine .lift (WorkPlan.runs_zipIdx site _) fun ⟨_, indexed⟩ => ?_
  subst indexed
  obtain ⟨at', found⟩ := List.getElem?_of_mem passed
  refine .observe (WorkPlan.runs_findWith site (fun _ => passes_argReadsValueMetered site _ _) _)
    (List.find?_isSome.mpr ⟨_, List.mk_mem_zipIdx_iff_getElem?.mpr found, @decide_eq_true _ (argReadsValue _ _) rfl⟩) fun hit isHit => ?_
  refine .observe (WorkPlan.runs_get site _ _) ?_ fun _ _ => .pure _
  have inArgs := List.mem_zipIdx_iff_getElem?.mp (List.mem_of_find?_eq_some isHit)
  have typed := congrArg (·[hit.2]?) types
  simp only [List.getElem?_map, inArgs, Option.map_some] at typed
  exact (Option.isSome_map (f := Sigma.fst)).symm.trans (congrArg Option.isSome typed.symm)

theorem passes_targetEntryPlan {row : TargetRow slice} (inFunction : (row.fn, row.locals, row.graph) ∈ s.functions)
    (inGraph : row.block ∈ row.graph.blocks.toList) (unique : (row.graph.blocks.toList.map Block.id).Nodup)
    {op : SSAOp (EarlyLowering slice)} (fetched : row.block.body[row.index]? = some op)
    (emitted : Emitted row.graph.blocks.toList (row.block.body.length - (row.index + 1)) row.block.ending op) :
    Passes (targetEntryPlan site row inFunction inGraph op fetched).run fun out => ∃ entry : Option (TargetEntry s),
      out.val = some entry ∧ entry.map (fun entry => (entry.occ, entry.key)) =
        ((targetKey op).map (row.fn, ·)).map (row.occ, ·) ∧ ∀ e ∈ entry, e.Guarded := by
  cases emitted with
  | plain =>
    refine .pure ⟨_, rfl, rfl, fun e member => ?_⟩
    cases member
    exact nofun
  | @checked o nr nb left right args next last ending trapIn nextIn nextId types passed =>
    have inside := (List.getElem?_eq_some_iff.mp fetched).1
    have guard := finds_guardShapePlan site (graph := row.graph) (idx := row.index)
        (by omega) ending (findBlock_of_mem unique trapIn)
      (nextId ▸ findBlock_of_mem unique nextIn) types passed fetched
    refine Passes.seq (WorkPlan.runs_disjoint site _ _) fun ⟨decision, _⟩ => ?_
    cases decision with
    | isFalse overlap => exact (overlap (Nat.ne_of_lt (Nat.lt_succ_self nr))).elim
    | isTrue =>
      refine Passes.bind (mid := fun out => ∃ entry : Option (TargetEntry s), out.val = some entry ∧
        entry.map (fun entry => (entry.occ, entry.key)) = some (row.occ, row.fn, o, .checked .u8) ∧
        ∀ e ∈ entry, e.Guarded) ?_ fun _ post => .pure post
      refine Passes.bind (mid := fun out => out.val.isSome) ?_ fun ⟨_, _⟩ guarded =>
        Passes.seq (.pure trivial) fun ⟨_, same⟩ => .pure (by
          subst same
          refine ⟨_, rfl, rfl, fun e member => ?_⟩
          cases member; exact fun _ _ => guarded)
      exact passes_map (mid := fun found => ∃ a, found = some a ∧ True) (post :=
          fun found => Option.isSome found) _ guard
        fun _ ⟨_, found, _⟩ => by rw [found]; rfl

/-! ## The whole check -/

theorem filterMap_attach {A B : Type} (rows : List A) (f : A → Option B) :
    rows.attach.filterMap (fun row => f row.val) = rows.filterMap f := by
  conv => rhs; rw [← List.attach_map_subtype_val rows, List.filterMap_map]
  rfl

theorem occ_sublist {A K : Type} (occ : A → Occurrence) (key : A → Option K) (rows : List A) :
    ((rows.filterMap fun a => (key a).map (occ a, ·)).map Prod.fst).Sublist (rows.map occ) := by
  induction rows with
  | nil => exact .slnil
  | cons a rows ih =>
    rw [List.filterMap_cons]
    cases key a with
    | none => exact ih.cons _
    | some => exact ih.cons_cons _

/-- The columns of the entries of a one-function program: distinct occurrences, and the keys in order. -/
theorem entries_columns {I P T E K : Type} {fn : FnId} {locals : LocalTypes EarlyTy} {graph : CFG P I T}
    (ids : (graph.blocks.toList.map Block.id).Nodup) {entries : List E} (occ : E → Occurrence) (key : E → FnId × K)
    (kind : I → Option K)
    (keyed : entries.map (fun e => (occ e, key e)) = (instructionRows [(fn, locals, graph)]).attach.filterMap
      fun row => ((kind row.val.op).map (row.val.fn, ·)).map (row.val.occ, ·)) :
    (entries.map occ).Nodup ∧
      entries.map key = (graph.blocks.toList.flatMap fun block => block.body.filterMap kind).map (fn, ·) := by
  rw [filterMap_attach (instructionRows [(fn, locals, graph)])
      fun row => ((kind row.op).map (row.fn, ·)).map (row.occ, ·)] at keyed
  constructor
  · rw [show entries.map occ = (entries.map fun e => (occ e, key e)).map Prod.fst by rw [List.map_map]; rfl, keyed]
    exact (instructionRows_distinct ids).sublist (occ_sublist ..)
  · rw [show entries.map key = (entries.map fun e => (occ e, key e)).map Prod.snd by rw [List.map_map]; rfl, keyed,
      ← filterMap_instructionRows kind fn locals graph, List.map_filterMap]
    congr 1
    funext row
    cases kind row.op <;> rfl

/-- **The additions of the producer's output match the source's**, also when several share an origin. -/
theorem passes_checkAdds_producer (project : SourcePathSpan.Project) {rows : List Row} {ret : Slice0.Atom}
    (last : Origin)
    {seg : LoweredSegment slice} (lowers : Lowers rows ret rows Env.empty 0 1 seg)
    (unique : ((ssaBlocks seg last).map Block.id).Nodup) :
    Passes (checkAddsMetered (memoryOf (profile := profile) project rows ret last)
      (candidate (memoryOf project rows ret last) (ssaFunctions seg last)) site) := by
  refine (passes_instructionRowsMetered site _).seq fun ⟨_, sourceRows⟩ =>
    (passes_instructionRowsMetered site _).seq fun ⟨_, targetRows⟩ => ?_
  subst sourceRows targetRows
  refine (passes_attachRows site _).seq fun ⟨_, sourceAttached⟩ => (passes_attachRows site _).seq
      fun ⟨_, targetAttached⟩ => ?_
  subst sourceAttached targetAttached
  refine (passes_entries site (fun e => (e.occ, e.key)) (fun _ => True)
    (fun row => ((sourceKey row.val.op).map (row.val.fn, ·)).map (row.val.occ, ·)) fun row _ =>
      (passes_sourceEntryMetered (rows := rows) row ?_).mono fun _ ⟨entry, found, key⟩ =>
        ⟨entry, found, key, fun _ _ => trivial⟩).bind fun ⟨_, sources⟩ ⟨src, found, srcKeys, _⟩ => ?_
  · obtain ⟨⟨fn, locals, graph, block, idx, op⟩, inside⟩ := row
    obtain ⟨inFunctions, inGraph, fetched⟩ := mem_instructionRows.mp inside
    cases List.mem_singleton.mp inFunctions
    cases List.mem_singleton.mp inGraph
    exact List.mem_of_getElem? fetched
  subst found
  refine (passes_entries site (fun e => (e.occ, e.key)) TargetEntry.Guarded
    (fun row => ((targetKey row.val.op).map (row.val.fn, ·)).map (row.val.occ, ·)) fun row _ =>
      passes_targetEntryPlan _ _ _ ?_ _ ?_).bind fun ⟨_, targets⟩ ⟨dst, found, dstKeys, guarded⟩ => ?_
  · obtain ⟨⟨fn, locals, graph, block, idx, op⟩, inside⟩ := row
    cases List.mem_singleton.mp (mem_instructionRows.mp inside).1
    exact unique
  · obtain ⟨⟨fn, locals, graph, block, idx, op⟩, inside⟩ := row
    obtain ⟨inFunctions, inGraph, fetched⟩ := mem_instructionRows.mp inside
    cases List.mem_singleton.mp inFunctions
    have more : ∀ b ∈ seg.extraBlocks, b ∈ ssaBlocks seg last := fun _ member => .tail _ (.tail _ member)
    rcases List.mem_cons.mp inGraph with rfl | inGraph
    · cases fetched
    rcases List.mem_cons.mp inGraph with rfl | inGraph
    · exact ((lowers_emitted lowers).1 idx op fetched).mono more
    · exact ((lowers_emitted lowers).2 block inGraph idx op fetched).mono more
  subst found
  obtain ⟨srcDistinct, srcKeys⟩ := entries_columns (graph := memGraph rows ret last)
      (List.nodup_cons.mpr ⟨List.not_mem_nil, .nil⟩)
    SourceEntry.occ SourceEntry.key sourceKey srcKeys
  obtain ⟨dstDistinct, dstKeys⟩ := entries_columns (graph := ⟨_, (ssaBlocks seg last).toArray⟩) unique
    TargetEntry.occ TargetEntry.key targetKey dstKeys
  have keys : src.map (·.key) = dst.map (·.key) := srcKeys.trans (.trans (congrArg _ (by
    change (memBody rows).filterMap sourceKey ++ [] = seg.body.filterMap targetKey ++ _
    rw [List.append_nil, memBody_keys]; exact (lowers_keys lowers).symm)) dstKeys.symm)
  refine (passes_mapRows site _ _).seq fun ⟨_, sourceKeyed⟩ => (passes_mapRows site _ _).seq fun ⟨_, targetKeyed⟩ => ?_
  subst sourceKeyed targetKeyed
  refine (passes_buckets site _).seq fun sourceIndex => (passes_buckets site _).seq fun targetIndex =>
    (passes_mapRows site _ _).seq fun _ => (passes_mapRows site _ _).seq fun _ =>
        (passes_meteredAppend site _ _).seq fun _ =>
    (passes_setBuild site _).seq fun fns => (passes_matchFunctionAdds site sourceIndex targetIndex
        fun fn _ => ⟨?_, ?_⟩).bind
    fun ⟨pairs, _⟩ ⟨left, right⟩ => ?_
  · intro entry member
    obtain ⟨⟨_, _⟩, kept, rfl⟩ := List.mem_map.mp member
    obtain ⟨_, inside, same⟩ := List.mem_map.mp (List.mem_filter.mp kept).1
    cases same
    exact guarded _ inside
  · exact .of_eq ((bucket_keys SourceEntry.key src fn).trans (.trans (congrArg _ keys)
      (bucket_keys TargetEntry.key dst fn).symm))
  · refine (passes_meteredMap site fun _ _ => .pure trivial).seq fun ⟨_, located⟩ => ?_
    subst located
    refine (passes_mapRows site _ _).seq fun ⟨_, sourceOccs⟩ => (passes_mapRows site _ _).seq fun ⟨_, targetOccs⟩ => ?_
    subst sourceOccs targetOccs
    have firsts := (left.map SourceEntry.occ).nodup_iff.mpr (buckets_distinct SourceEntry.occ srcDistinct fns.unique)
    have seconds := (right.map TargetEntry.occ).nodup_iff.mpr (buckets_distinct TargetEntry.occ dstDistinct fns.unique)
    rw [List.map_map] at firsts seconds
    exact (passes_checkDistinctIndexed site (by rw [List.map_map]; exact firsts)).seq fun _ =>
      (passes_checkDistinctIndexed site (by rw [List.map_map]; exact seconds)).seq fun _ => .pure trivial

end Concrete.Memory.SSAStaticCheck
