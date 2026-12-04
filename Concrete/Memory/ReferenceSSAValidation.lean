import Concrete.Memory.ReferenceSSARegisterTotal
import Concrete.Memory.ReferenceSSAResidualCoverage

namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

/-- The reference producer reports residual-check and validation failures. -/
theorem buildSSA_ne_resource {slice : Slice} {profile : Profile} (memory : EarlyMem slice profile)
    (bound : ResourceRefusal) : buildSSA memory ≠ .error (.resource bound) := by
  unfold buildSSA
  by_cases supported : memory.SSAResidualChecksSupported
  · by_cases lifetimes : SSALifetimes.check memory
    · simp only [bind, Except.bind, preflightResidualChecks, supported, preflightLifetimes, lifetimes,
        ↓reduceIte]
      cases lowered : Register.lowerFunctions memory.storage memory.functions with
      | error => simp [Except.mapError]
      | ok functions =>
        cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice)
            (Register.candidate memory functions) <;>
          cases adds : SSAStaticCheck.checkAdds memory (Register.candidate memory functions) <;>
          cases static : SSAStaticCheck.checkStatic memory (Register.candidate memory functions) <;>
          simp [formed, adds, static, staticRefusal, Except.mapError, throw, throwThe, MonadExceptOf.throw, pure, Except.pure]
    · simp [preflightResidualChecks, supported, preflightLifetimes, lifetimes,
        lifetimeRefusal, bind, Except.bind]
  · simp [preflightResidualChecks, supported, residualCheckRefusal, bind, Except.bind]

/-- Every result of the reference producer has passed final-carrier handoff validation. -/
private theorem buildSSA_result {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ∃ functions, Register.lowerFunctions memory.storage memory.functions = .ok functions ∧
      ssa = Register.candidate memory functions ∧ ssa.WF (language := EarlyLang slice) ∧
      SSAStaticCheck.StaticFacts memory ssa := by
  unfold buildSSA at built
  cases pre : preflightResidualChecks memory with
  | error => simp [pre, bind, Except.bind] at built
  | ok ready =>
    cases lifetimes : preflightLifetimes memory with
    | error => simp [pre, lifetimes, bind, Except.bind] at built
    | ok =>
      cases lowered : Register.lowerFunctions memory.storage memory.functions with
      | error => simp [pre, lifetimes, lowered, Except.mapError, bind, Except.bind] at built
      | ok functions =>
        cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice)
            (Register.candidate memory functions) with
        | false =>
          simp [pre, lifetimes, lowered, formed, Except.mapError, bind, Except.bind, throw] at built
        | true =>
          cases adds : SSAStaticCheck.checkAdds memory (Register.candidate memory functions) with
          | false =>
            simp [pre, lifetimes, lowered, formed, adds, Except.mapError, bind, Except.bind, throw] at built
          | true =>
            cases static : SSAStaticCheck.checkStatic memory (Register.candidate memory functions) with
            | false =>
              simp [pre, lifetimes, lowered, formed, adds, static, Except.mapError, bind, Except.bind, throw] at built
            | true =>
              simp [pre, lifetimes, lowered, formed, adds, static, Except.mapError, bind, Except.bind, pure, Except.pure] at built
              subst ssa
              exact ⟨functions, rfl, rfl, (Concrete.SSA.checkHandoff_iff _).mp formed,
                SSAStaticCheck.checkStatic_sound static adds⟩

theorem buildSSA_static {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    SSAStaticCheck.StaticFacts memory ssa :=
  (buildSSA_result built).choose_spec.2.2.2

theorem buildSSA_wf {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ssa.WF (language := EarlyLang slice) :=
  (buildSSA_result built).choose_spec.2.2.1

/-- Invert successful production to recover the function table actually
passed to the handoff checker. -/
theorem buildSSA_lowered {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ∃ functions, Register.lowerFunctions memory.storage memory.functions = .ok functions ∧
      ssa = Register.candidate memory functions := by
  obtain ⟨functions, lowered, stored, _⟩ := buildSSA_result built
  exact ⟨functions, lowered, stored⟩

private theorem lowerFunctions_pair {slice : Slice} {storage source target}
    (lowered : Register.lowerFunctions (slice := slice) storage source = .ok target) :
    source.length = target.length ∧
      ∀ pair ∈ source.zip target, Register.lowerFunction storage pair.1 = .ok pair.2 := by
  induction source generalizing target with
  | nil =>
    cases lowered
    exact ⟨rfl, nofun⟩
  | cons entry rest ih =>
    cases head : Register.lowerFunction storage entry with
    | error rule => simp [Register.lowerFunctions, head, bind, Except.bind] at lowered
    | ok first =>
      cases tail : Register.lowerFunctions storage rest with
      | error rule => simp [Register.lowerFunctions, head, tail, bind, Except.bind] at lowered
      | ok more =>
        simp [Register.lowerFunctions, head, tail, bind, Except.bind, pure, Except.pure] at lowered
        subst target
        obtain ⟨length, pairs⟩ := ih tail
        refine ⟨congrArg Nat.succ length, ?_⟩
        intro pair member
        rcases List.mem_cons.mp member with rfl | member
        · exact head
        · exact pairs pair member

theorem buildSSA_functions {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    memory.functions.length = ssa.functions.length ∧
      ∀ pair ∈ memory.functions.zip ssa.functions, Register.lowerFunction memory.storage pair.1 = .ok pair.2 := by
  obtain ⟨functions, lowered, rfl⟩ := buildSSA_lowered built
  exact lowerFunctions_pair lowered

namespace Register

/-- The next lowering segment either stays in the same target block or
starts an emitted continuation. Its auxiliary blocks remain in the graph. -/
def LoweredSegment.ContainsSegment {slice : Slice} (outer inner : LoweredSegment slice) : Prop :=
  ((∃ before, outer.body = before ++ inner.body ∧ outer.ending = inner.ending) ∨
    ∃ stored ∈ outer.extraBlocks, ∃ before,
      stored.body = before ++ inner.body ∧ stored.ending = inner.ending) ∧
  ∀ block ∈ inner.extraBlocks, block ∈ outer.extraBlocks

theorem LoweredSegment.ContainsSegment.trans {slice : Slice}
    {outer middle inner : LoweredSegment slice}
    (first : outer.ContainsSegment middle) (second : middle.ContainsSegment inner) :
    outer.ContainsSegment inner := by
  refine ⟨?_, fun block member => first.2 block (second.2 block member)⟩
  rcases second.1 with ⟨pre, body, ending⟩ | ⟨block, member, pre, body, ending⟩
  · rcases first.1 with ⟨earlier, defined, term⟩ | ⟨block, member, earlier, defined, term⟩
    · exact .inl ⟨earlier ++ pre, by rw [defined, body, List.append_assoc], term.trans ending⟩
    · exact .inr ⟨block, member, earlier ++ pre, by rw [defined, body, List.append_assoc], term.trans ending⟩
  · exact .inr ⟨block, first.2 block member, pre, body, ending⟩

private theorem suffix_self {α : Type} (body : List α) :
    ∃ before, body = before ++ body :=
  ⟨[], rfl⟩

private theorem suffix_cons {α : Type} {inner outer : List α} {op : α}
    (suffix : ∃ before, outer = before ++ inner) :
    ∃ before, op :: outer = before ++ inner := by
  obtain ⟨before, rfl⟩ := suffix
  exact ⟨op :: before, rfl⟩

private theorem suffix_append {α : Type} {inner outer prelude : List α}
    (suffix : ∃ before, outer = before ++ inner) :
    ∃ before, prelude ++ outer = before ++ inner := by
  obtain ⟨before, rfl⟩ := suffix
  exact ⟨prelude ++ before, (List.append_assoc ..).symm⟩

private theorem suffix_with {α : Type} {inner outer : List α} {P : Prop}
    (suffix : ∃ before, outer = before ++ inner) (other : P) :
    ∃ before, outer = before ++ inner ∧ P := by
  obtain ⟨before, eq⟩ := suffix
  exact ⟨before, eq, other⟩

/-- All registers named by the environment have already been allocated. -/
def Env.Below {slice : Slice} (env : Env slice) (next : Nat) : Prop :=
  ∀ root ty (reg : SSAValue EarlyTy ty), env root = some ⟨ty, .value reg⟩ → reg.id < next

theorem Env.Below.mono {slice : Slice} {env : Env slice} {n m}
    (h : env.Below n) (le : n ≤ m) : env.Below m :=
  fun root ty reg found => Nat.lt_of_lt_of_le (h root ty reg found) le

private theorem Env.Below.erase {slice : Slice} {env : Env slice} {n}
    (h : env.Below n) (root : PlaceId) : (env.erase root).Below n := by
  intro key ty reg found
  unfold Env.erase at found
  split at found
  · cases found
  · exact h key ty reg found

private theorem Env.Below.afterRead {slice : Slice} {env : Env slice} {n ty}
    (h : env.Below n) (read : MemoryRead EarlyTy (EarlyLowering slice).literal ty) :
    (env.afterRead read).Below n := by
  cases read with
  | literal | copy => exact h
  | move place =>
    by_cases virtual : place.storage = .virtual
    · simpa [Env.afterRead, virtual] using h.erase place.logical.root
    · simpa [Env.afterRead, virtual] using h

private def OperandBelow {slice : Slice} {ty : EarlyTy}
    (value : SSARead EarlyTy (EarlyLowering slice).literal ty) (n : Nat) : Prop :=
  ∀ reg, value = .value reg → reg.id < n

private theorem Env.Below.set {slice : Slice} {env : Env slice} {n ty}
    (h : env.Below n) (root : PlaceId) {value : SSARead EarlyTy (EarlyLowering slice).literal ty}
    (below : OperandBelow value n) : (env.set root ⟨ty, value⟩).Below n := by
  intro key argTy reg found
  unfold Env.set at found
  split at found
  · cases found
    exact below reg rfl
  · exact h key argTy reg found

private theorem lookupTyped_below {slice : Slice} {env : Env slice} {n root ty value}
    (h : env.Below n) (found : lookupTyped env root ty = some value) : OperandBelow value n := by
  intro reg eq
  subst value
  unfold lookupTyped at found
  cases entry : env root with
  | none => simp [entry] at found
  | some binding =>
    obtain ⟨actual, value⟩ := binding
    simp only [entry] at found
    split at found
    · rename_i same
      subst actual
      cases found
      exact h root ty reg entry
    · cases found

private theorem lowerRead_bounds {slice : Slice} {env : Env slice} {site fresh ty loads value next}
    {read : MemoryRead EarlyTy (EarlyLowering slice).literal ty}
    (lowered : lowerRead site env read fresh = .ok (loads, value, next)) :
    fresh ≤ next ∧ (env.Below fresh → OperandBelow value next) ∧
      ∀ loadTy (temp : SSAValue EarlyTy loadTy) loadSite mode place,
        (.synthetic loadSite (.load mode temp place) : SSAOp (EarlyLowering slice)) ∈ loads → fresh ≤ temp.id := by
  cases read with
  | literal =>
    cases lowered
    refine ⟨Nat.le_refl _, ?_, fun _ _ _ _ _ mem => nomatch mem⟩
    intro _ _ eq
    cases eq
  | copy place | move place =>
    obtain ⟨⟨root, path⟩, storage⟩ := place
    cases storage with
    | materialized =>
      cases lowered
      refine ⟨Nat.le_succ _, ?_, ?_⟩
      · intro _ _ eq
        cases eq
        exact Nat.lt_succ_self _
      · intro loadTy temp site mode place member
        have eq := List.mem_singleton.mp member
        cases eq
        exact Nat.le_refl _
    | virtual =>
      cases path with
      | cons => simp [lowerRead] at lowered
      | nil =>
        cases found : lookupTyped env root ty with
        | none => simp [lowerRead, found] at lowered
        | some operand =>
          simp [lowerRead, found] at lowered
          obtain ⟨rfl, rfl, rfl⟩ := lowered
          exact ⟨Nat.le_refl _, fun h => lookupTyped_below h found, fun _ _ _ _ _ mem => nomatch mem⟩

/-- Register definitions in an emitted interval do not overwrite
registers already named by the input environment. -/
def Env.AvoidsDefs {slice : Slice} (env : Env slice) (ops : Body slice) : Prop :=
  ∀ root ty (reg : SSAValue EarlyTy ty), env root = some ⟨ty, .value reg⟩ →
    ∀ op ∈ ops, ∀ dst ∈ opDefs op, reg.id ≠ dst.2.id

theorem Env.AvoidsDefs.append {slice : Slice} {env : Env slice} {left right : Body slice}
    (h₁ : env.AvoidsDefs left) (h₂ : env.AvoidsDefs right) : env.AvoidsDefs (left ++ right) := by
  intro root ty reg binding op member dst defined
  rcases List.mem_append.mp member with leftMem | rightMem
  · exact h₁ root ty reg binding op leftMem dst defined
  · exact h₂ root ty reg binding op rightMem dst defined

theorem lowerRead_avoidsDefs {slice : Slice} {env reference : Env slice}
    {site fresh ty loads value next}
    {read : MemoryRead EarlyTy (EarlyLowering slice).literal ty}
    (lowered : lowerRead site env read fresh = .ok (loads, value, next))
    (bounded : reference.Below fresh) : reference.AvoidsDefs loads := by
  intro root bindingTy reg binding op member dst defined
  cases read with
  | literal => cases lowered; cases member
  | copy place | move place =>
    obtain ⟨⟨src, path⟩, storage⟩ := place
    cases storage with
    | materialized =>
      cases lowered
      cases List.mem_singleton.mp member
      cases List.mem_singleton.mp defined
      exact Nat.ne_of_lt (bounded root bindingTy reg binding)
    | virtual =>
      cases path with
      | cons => simp [lowerRead] at lowered
      | nil =>
        cases found : lookupTyped env src ty with
        | none => simp [lowerRead, found] at lowered
        | some operand =>
          simp [lowerRead, found] at lowered
          obtain ⟨rfl, rfl, rfl⟩ := lowered
          cases member

private theorem lowerRead_afterRead_below {slice : Slice} {env : Env slice} {site fresh ty loads value next}
    {read : MemoryRead EarlyTy (EarlyLowering slice).literal ty}
    (lowered : lowerRead site env read fresh = .ok (loads, value, next))
    (h : env.Below fresh) : (env.afterRead read).Below next :=
  (h.afterRead read).mono (lowerRead_bounds lowered).1

private theorem lowerDest_below {slice : Slice} {env : Env slice} {fresh ty dest after next}
    {place : MemoryPlace EarlyTy ty}
    (lowered : lowerDest env place fresh = .ok (dest, after, next)) :
    fresh ≤ next ∧ (env.Below fresh → after.Below next) := by
  obtain ⟨⟨root, path⟩, storage⟩ := place
  cases storage with
  | materialized => cases lowered; exact ⟨Nat.le_refl _, id⟩
  | virtual =>
    cases path with
    | cons => simp [lowerDest] at lowered
    | nil =>
      cases lowered
      exact ⟨Nat.le_succ _, fun h => (h.mono (Nat.le_succ _)).set _ fun _ eq => by
        cases eq
        exact Nat.lt_succ_self _⟩

private theorem lowerArgs_bounds {slice : Slice} {site index} {env : Env slice}
    {types : List EarlyTy} {reads : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types}
    {fresh loads operands after final}
    (lowered : lowerArgs site env reads fresh index = .ok (loads, operands, after, final))
    : fresh ≤ final ∧ (env.Below fresh → after.Below final) ∧
      (∀ reference : Env slice, reference.Below fresh → reference.AvoidsDefs loads) := by
  induction reads generalizing index env fresh loads after final with
  | nil => cases lowered; exact ⟨Nat.le_refl _, id, fun _ _ _ _ _ _ _ member => nomatch member⟩
  | cons read reads ih =>
    simp only [lowerArgs, bind, Except.bind, pure, Except.pure] at lowered
    split at lowered
    · cases lowered
    · rename_i firstResult first
      obtain ⟨prefixLoads, operand, next⟩ := firstResult
      dsimp only at lowered
      split at lowered
      · cases lowered
      · rename_i restResult rest
        obtain ⟨tail, renamed, finish, counter⟩ := restResult
        cases lowered
        obtain ⟨ordered, preserve, avoids⟩ := ih rest
        exact ⟨Nat.le_trans (lowerRead_bounds first).1 ordered,
          fun h => preserve (lowerRead_afterRead_below first h),
          fun reference bounded => (lowerRead_avoidsDefs first bounded).append
            (avoids reference (bounded.mono (lowerRead_bounds first).1))⟩

private theorem lowerArgs_below {slice : Slice} {site index} {env : Env slice}
    {types : List EarlyTy} {reads : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types}
    {fresh loads operands after final}
    (lowered : lowerArgs site env reads fresh index = .ok (loads, operands, after, final))
    (bounded : env.Below fresh) : after.Below final :=
  (lowerArgs_bounds lowered).2.1 bounded

theorem lowerArgs_mono {slice : Slice} {site index} {env : Env slice}
    {types : List EarlyTy} {reads : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types}
    {fresh loads operands after final}
    (lowered : lowerArgs site env reads fresh index = .ok (loads, operands, after, final))
    : fresh ≤ final := (lowerArgs_bounds lowered).1

theorem lowerArgs_avoidsDefs {slice : Slice} {site index} {env : Env slice}
    {types : List EarlyTy} {reads : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types}
    {fresh loads operands after final}
    (lowered : lowerArgs site env reads fresh index = .ok (loads, operands, after, final))
    {reference : Env slice} (bounded : reference.Below fresh) : reference.AvoidsDefs loads :=
  (lowerArgs_bounds lowered).2.2 reference bounded

private theorem lowerOperands_bounds {slice : Slice} {site index} {env : Env slice}
    {reads : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))}
    {fresh loads operands after final}
    (lowered : lowerOperands site env reads fresh index = .ok (loads, operands, after, final))
    : fresh ≤ final ∧ (env.Below fresh → after.Below final) ∧
      (∀ reference : Env slice, reference.Below fresh → reference.AvoidsDefs loads) := by
  induction reads generalizing index env fresh loads after final operands with
  | nil => cases lowered; exact ⟨Nat.le_refl _, id, fun _ _ _ _ _ _ _ member => nomatch member⟩
  | cons read reads ih =>
    obtain ⟨ty, read⟩ := read
    simp only [lowerOperands, bind, Except.bind, pure, Except.pure] at lowered
    split at lowered
    · cases lowered
    · rename_i firstResult first
      obtain ⟨prefixLoads, operand, next⟩ := firstResult
      dsimp only at lowered
      split at lowered
      · cases lowered
      · rename_i restResult rest
        obtain ⟨tail, renamed, finish, counter⟩ := restResult
        cases lowered
        obtain ⟨ordered, preserve, avoids⟩ := ih rest
        exact ⟨Nat.le_trans (lowerRead_bounds first).1 ordered,
          fun h => preserve (lowerRead_afterRead_below first h),
          fun reference bounded => (lowerRead_avoidsDefs first bounded).append
            (avoids reference (bounded.mono (lowerRead_bounds first).1))⟩

private theorem lowerOperands_below {slice : Slice} {site index} {env : Env slice}
    {reads : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))}
    {fresh loads operands after final}
    (lowered : lowerOperands site env reads fresh index = .ok (loads, operands, after, final))
    (bounded : env.Below fresh) : after.Below final :=
  (lowerOperands_bounds lowered).2.1 bounded

theorem lowerOperands_mono {slice : Slice} {site index} {env : Env slice}
    {reads : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))}
    {fresh loads operands after final}
    (lowered : lowerOperands site env reads fresh index = .ok (loads, operands, after, final))
    : fresh ≤ final := (lowerOperands_bounds lowered).1

theorem lowerOperands_avoidsDefs {slice : Slice} {site index} {env : Env slice}
    {reads : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))}
    {fresh loads operands after final}
    (lowered : lowerOperands site env reads fresh index = .ok (loads, operands, after, final))
    {reference : Env slice} (bounded : reference.Below fresh) : reference.AvoidsDefs loads :=
  (lowerOperands_bounds lowered).2.2 reference bounded

private theorem lowerDestructureBindings_bounds {slice : Slice} {env : Env slice}
    {fields fresh bindings after next}
    (lowered : lowerDestructureBindings env fields fresh = .ok (bindings, after, next))
    : fresh ≤ next ∧ (env.Below fresh → after.Below next) := by
  induction fields generalizing env fresh bindings after next with
  | nil => cases lowered; exact ⟨Nat.le_refl _, id⟩
  | cons field fields ih =>
    obtain ⟨name, ty, dst⟩ := field
    cases head : lowerDest env dst fresh with
    | error rule => simp [lowerDestructureBindings, head, bind, Except.bind] at lowered
    | ok dest =>
      obtain ⟨value, middle, headNext⟩ := dest
      cases tail : lowerDestructureBindings middle fields headNext with
      | error rule => simp [lowerDestructureBindings, head, tail, bind, Except.bind] at lowered
      | ok result =>
        obtain ⟨renamed, final, tailNext⟩ := result
        simp [lowerDestructureBindings, head, tail, bind, Except.bind, pure, Except.pure] at lowered
        obtain ⟨rfl, rfl, rfl⟩ := lowered
        obtain ⟨ordered, preserve⟩ := ih tail
        exact ⟨Nat.le_trans (lowerDest_below head).1 ordered,
          fun h => preserve ((lowerDest_below head).2 h)⟩

private theorem lowerDestructureBindings_below {slice : Slice} {env : Env slice}
    {fields fresh bindings after next}
    (lowered : lowerDestructureBindings env fields fresh = .ok (bindings, after, next))
    (bounded : env.Below fresh) : after.Below next :=
  (lowerDestructureBindings_bounds lowered).2 bounded

private theorem lowerDestructureBindings_mono {slice : Slice} {env : Env slice}
    {fields fresh bindings after next}
    (lowered : lowerDestructureBindings env fields fresh = .ok (bindings, after, next))
    : fresh ≤ next := (lowerDestructureBindings_bounds lowered).1

private theorem allocatedParams_bounds (types : List EarlyTy) (start : Nat) :
    start ≤ (allocFreshParams types start).2 ∧
    ∀ entry ∈ (allocFreshParams types start).1, entry.2.id < (allocFreshParams types start).2 := by
  induction types generalizing start with
  | nil => exact ⟨Nat.le_refl _, fun _ h => nomatch h⟩
  | cons ty types ih =>
    obtain ⟨monotone, tail⟩ := ih (start + 1)
    refine ⟨by simp only [allocFreshParams]; omega, ?_⟩
    intro entry member
    rcases List.mem_cons.mp member with rfl | later
    · exact Nat.lt_of_lt_of_le (Nat.lt_succ_self _) monotone
    · exact tail _ later

private theorem envFromSlots_below {slice : Slice} (slots : List (PlaceId × EarlyTy))
    (params : List (Sigma (SSAValue EarlyTy))) {next : Nat}
    (bound : ∀ entry ∈ params, entry.2.id < next) :
    (envFromSlots (slice := slice) slots params).Below next := by
  induction slots generalizing params with
  | nil => intro _ _ _ found; cases found
  | cons slot slots ih =>
    cases params with
    | nil => intro _ _ _ found; cases found
    | cons entry params =>
      obtain ⟨ty, reg⟩ := entry
      exact (ih params (fun entry mem => bound entry (.tail _ mem))).set _ fun other eq => by
        cases eq
        exact bound _ (.head _)

private theorem continuationPlan_bounds {slice : Slice} {classes} {env : Env slice}
    {ty : EarlyTy} (dst : MemoryPlace _ ty) (sum : SSAValue _ ty) (first : Nat) :
    first < (continuationPlan classes env dst sum first).nextReg ∧
    (continuationPlan classes env dst sum first).env.Below
      (continuationPlan classes env dst sum first).nextReg := by
  by_cases virtual : dst.storage = .virtual
  · simp only [continuationPlan, virtual, ite_true]
    let slots := (carryBindings classes env (some dst.logical.root)).map fun r => (r.1, r.2.1)
    have facts := allocatedParams_bounds (slots.map Prod.snd) (first + 1)
    have lt := Nat.lt_of_lt_of_le (Nat.lt_succ_self first) facts.1
    refine ⟨lt, (envFromSlots_below slots _ facts.2).set _ ?_⟩
    intro other eq
    cases eq
    exact lt
  · simp only [continuationPlan, virtual, ite_false]
    let slots := (carryBindings classes env none).map fun r => (r.1, r.2.1)
    have facts := allocatedParams_bounds (slots.map Prod.snd) (first + 1)
    exact ⟨Nat.lt_of_lt_of_le (Nat.lt_succ_self first) facts.1, envFromSlots_below slots _ facts.2⟩

theorem lowerRead_mono {slice : Slice} {env : Env slice} {site fresh ty loads value next}
    {read : MemoryRead EarlyTy (EarlyLowering slice).literal ty}
    (lowered : lowerRead site env read fresh = .ok (loads, value, next)) : fresh ≤ next :=
  (lowerRead_bounds lowered).1

private theorem lowerRead_operand_below {slice : Slice} {env : Env slice} {site fresh ty loads value next}
    {read : MemoryRead EarlyTy (EarlyLowering slice).literal ty}
    (lowered : lowerRead site env read fresh = .ok (loads, value, next))
    (bounded : env.Below fresh) : OperandBelow value next :=
  (lowerRead_bounds lowered).2.1 bounded

private theorem lowerDest_env_below {slice : Slice} {env : Env slice} {fresh ty dest after next}
    {place : MemoryPlace EarlyTy ty}
    (lowered : lowerDest env place fresh = .ok (dest, after, next))
    (bounded : env.Below fresh) : after.Below next :=
  (lowerDest_below lowered).2 bounded

private theorem continuationPlan_env_below {slice : Slice} {classes} {env : Env slice}
    {ty : EarlyTy} (dst : MemoryPlace _ ty) (sum : SSAValue _ ty) (first : Nat) :
    (continuationPlan classes env dst sum first).env.Below
      (continuationPlan classes env dst sum first).nextReg :=
  (continuationPlan_bounds dst sum first).2

private theorem aggregateRead_below {slice : Slice} {env : Env slice} {n ty}
    (h : env.Below n) (place : MemoryPlace EarlyTy ty) :
    (if (sliceLanguage slice).operands.isCopy ty then env else env.afterRead (.move place)).Below n := by
  split
  · exact h
  · exact h.afterRead (.move place)

private theorem lowerDest_mono {slice : Slice} {env : Env slice} {fresh ty dest after next}
    {place : MemoryPlace EarlyTy ty}
    (lowered : lowerDest env place fresh = .ok (dest, after, next)) :
    fresh ≤ next := (lowerDest_below lowered).1

private theorem continuationPlan_mono {slice : Slice} {classes} {env : Env slice}
    {ty : EarlyTy} (dst : MemoryPlace _ ty) (sum : SSAValue _ ty) (first : Nat) :
    first ≤ (continuationPlan classes env dst sum first).nextReg :=
  Nat.le_of_lt (continuationPlan_bounds dst sum first).1

private theorem lowerRead_ordered {slice : Slice} {env : Env slice} {site fresh ty} {read : MemoryRead EarlyTy (EarlyLowering slice).literal ty}
    {result : Body slice × SSARead EarlyTy (EarlyLowering slice).literal ty × Nat}
    (lowered : lowerRead site env read fresh = .ok result) : fresh ≤ result.2.2 := by
  rcases result with ⟨_, _, next⟩
  exact lowerRead_mono lowered

private theorem lowerRead_afterRead_projection {slice : Slice} {env : Env slice} {site fresh ty} {read : MemoryRead EarlyTy (EarlyLowering slice).literal ty}
    {result : Body slice × SSARead EarlyTy (EarlyLowering slice).literal ty × Nat}
    (lowered : lowerRead site env read fresh = .ok result) (bounded : env.Below fresh) :
    (env.afterRead read).Below result.2.2 := by
  rcases result with ⟨_, _, _⟩
  exact lowerRead_afterRead_below lowered bounded

private theorem lowerRead_operand_projection {slice : Slice} {env : Env slice} {site fresh ty} {read : MemoryRead EarlyTy (EarlyLowering slice).literal ty}
    {result : Body slice × SSARead EarlyTy (EarlyLowering slice).literal ty × Nat}
    (lowered : lowerRead site env read fresh = .ok result) (bounded : env.Below fresh) :
    OperandBelow result.2.1 result.2.2 := by
  rcases result with ⟨_, _, _⟩
  exact lowerRead_operand_below lowered bounded

private theorem lowerDest_ordered {slice : Slice} {env : Env slice} {fresh ty} {place : MemoryPlace EarlyTy ty}
    {result : SSADest EarlyTy ty × Env slice × Nat}
    (lowered : lowerDest env place fresh = .ok result) : fresh ≤ result.2.2 := by
  rcases result with ⟨_, _, next⟩
  exact lowerDest_mono lowered

private theorem lowerDest_env_projection {slice : Slice} {env : Env slice} {fresh ty} {place : MemoryPlace EarlyTy ty}
    {result : SSADest EarlyTy ty × Env slice × Nat}
    (lowered : lowerDest env place fresh = .ok result) (bounded : env.Below fresh) :
    (result.2.1).Below result.2.2 := by
  rcases result with ⟨_, _, _⟩
  exact lowerDest_env_below lowered bounded

private theorem lowerArgs_ordered {slice : Slice} {env : Env slice} {site index fresh types} {reads : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types}
    {result : Body slice × Args (SSARead EarlyTy (EarlyLowering slice).literal) types × Env slice × Nat}
    (lowered : lowerArgs site env reads fresh index = .ok result) : fresh ≤ result.2.2.2 := by
  rcases result with ⟨_, _, _, next⟩
  exact lowerArgs_mono lowered

private theorem lowerArgs_env_projection {slice : Slice} {env : Env slice} {site index fresh types} {reads : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types}
    {result : Body slice × Args (SSARead EarlyTy (EarlyLowering slice).literal) types × Env slice × Nat}
    (lowered : lowerArgs site env reads fresh index = .ok result) (bounded : env.Below fresh) :
    (result.2.2.1).Below result.2.2.2 := by
  rcases result with ⟨_, _, _, _⟩
  exact lowerArgs_below lowered bounded

private theorem lowerOperands_ordered {slice : Slice} {env : Env slice} {site index fresh} {reads : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))}
    {result : Body slice × List (TypedRead slice) × Env slice × Nat}
    (lowered : lowerOperands site env reads fresh index = .ok result) : fresh ≤ result.2.2.2 := by
  rcases result with ⟨_, _, _, next⟩
  exact lowerOperands_mono lowered

private theorem lowerOperands_env_projection {slice : Slice} {env : Env slice} {site index fresh} {reads : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))}
    {result : Body slice × List (TypedRead slice) × Env slice × Nat}
    (lowered : lowerOperands site env reads fresh index = .ok result) (bounded : env.Below fresh) :
    (result.2.2.1).Below result.2.2.2 := by
  rcases result with ⟨_, _, _, _⟩
  exact lowerOperands_below lowered bounded

private theorem lowerDestructureBindings_ordered {slice : Slice} {env : Env slice} {fresh} {fields : List (FieldId × Sigma (MemoryPlace EarlyTy))}
    {result : List (FieldId × Sigma (SSADest EarlyTy)) × Env slice × Nat}
    (lowered : lowerDestructureBindings env fields fresh = .ok result) : fresh ≤ result.2.2 := by
  rcases result with ⟨_, _, next⟩
  exact lowerDestructureBindings_mono lowered

private theorem lowerDestructureBindings_env_projection {slice : Slice} {env : Env slice} {fresh} {fields : List (FieldId × Sigma (MemoryPlace EarlyTy))}
    {result : List (FieldId × Sigma (SSADest EarlyTy)) × Env slice × Nat}
    (lowered : lowerDestructureBindings env fields fresh = .ok result) (bounded : env.Below fresh) :
    (result.2.1).Below result.2.2 := by
  rcases result with ⟨_, _, _⟩
  exact lowerDestructureBindings_below lowered bounded

private theorem lowerEdge_mono {slice : Slice} {g plans site argSite} {env : Env slice}
    {edge fresh loads outgoing next}
    (lowered : lowerEdge g plans site argSite env edge fresh = .ok (loads, outgoing, next)) :
    fresh ≤ next := by
  unfold lowerEdge at lowered
  simp only [bind, Except.bind, pure, Except.pure] at lowered
  (repeat' split at lowered) <;> cases lowered
  all_goals exact lowerOperands_ordered (by assumption)

private theorem lowerEdgeBlock_mono {slice : Slice} {g plans site argSite} {env : Env slice}
    {edge fresh nextBlock result}
    (lowered : lowerEdgeBlock g plans site argSite env edge fresh nextBlock = .ok result) :
    fresh ≤ result.nextReg := by
  unfold lowerEdgeBlock at lowered
  simp only [bind, Except.bind, pure, Except.pure] at lowered
  split at lowered
  · cases lowered
  · rename_i result' eq
    obtain ⟨loads, outgoing, next⟩ := result'
    cases lowered
    exact Nat.le_trans (allocatedParams_bounds _ _).1 (lowerEdge_mono eq)

private theorem lowerEdgeBlock_ordered {slice : Slice} {g plans site argSite} {env : Env slice}
    {edge fresh nextBlock result}
    (lowered : lowerEdgeBlock g plans site argSite env edge fresh nextBlock = .ok result) : fresh ≤ result.nextReg :=
  lowerEdgeBlock_mono lowered

private theorem lowerTerm_mono {slice : Slice} {g plans fn block} {env : Env slice}
    {ending fresh nextBlock result}
    (lowered : lowerTerm g plans fn block env ending fresh nextBlock = .ok result) :
    fresh ≤ result.nextReg := by
  rw [lowerTerm.eq_def] at lowered
  simp only [bind, Except.bind, pure, Except.pure] at lowered
  (repeat' split at lowered) <;> cases lowered
  all_goals
    grind only [→ lowerRead_ordered, → lowerEdgeBlock_ordered]

theorem lowerInsts_tail {slice : Slice} {classes graph plans fn block idx} {env : Env slice}
    {op rest ending fresh blockFresh segment}
    (lowered : lowerInsts classes graph plans fn block idx env (op :: rest) ending fresh blockFresh = .ok segment) :
    ∃ after nr nb tail,
      lowerInsts classes graph plans fn block (idx + 1) after rest ending nr nb = .ok tail ∧
      segment.ContainsSegment tail ∧ (env.Below fresh → after.Below nr) ∧
      fresh ≤ nr ∧ segment.nextReg = tail.nextReg := by
  obtain ⟨origin, inst⟩ := op
  rw [lowerInsts.eq_def] at lowered
  simp only [bind, Except.bind, pure, Except.pure] at lowered
  (repeat' split at lowered) <;> cases lowered
  all_goals
    refine ⟨_, _, _, _, by assumption, ?_, ?_, ?_, ?_⟩
    · refine ⟨?_, ?_⟩
      · first
        | exact .inl (suffix_with (by solve_by_elim only [suffix_self, suffix_cons, suffix_append]) rfl)
        | exact .inr ⟨_, .tail _ (.head _),
            suffix_with (by solve_by_elim only [suffix_self, suffix_cons, suffix_append]) rfl⟩
      · intro block member
        first | exact member | exact .tail _ (.tail _ member)
    · intro bounded
      try contradiction
      all_goals grind only [→ lowerRead_afterRead_projection, Env.Below.erase, Env.Below.set,
        → lowerRead_operand_projection, continuationPlan_env_below, → lowerDest_env_projection,
        → lowerArgs_env_projection, → lowerOperands_env_projection, → lowerDestructureBindings_env_projection,
        aggregateRead_below]
    · grind only [→ lowerRead_ordered, → lowerDest_ordered, → lowerArgs_ordered, → lowerOperands_ordered,
        → lowerDestructureBindings_ordered, continuationPlan_mono]
    · rfl

theorem lowerInsts_mono {slice : Slice} {classes graph plans fn block idx} {env : Env slice}
    {body ending fresh blockFresh segment}
    (lowered : lowerInsts classes graph plans fn block idx env body ending fresh blockFresh = .ok segment) :
    fresh ≤ segment.nextReg := by
  induction body generalizing idx env fresh blockFresh segment with
  | nil => exact lowerTerm_mono lowered
  | cons op rest ih =>
    obtain ⟨_, nr, _, tail, recursive, _, _, monotone, counter⟩ := lowerInsts_tail lowered
    rw [counter]
    exact Nat.le_trans monotone (ih recursive)

theorem lowerInsts_drop {slice : Slice} {classes graph plans fn block idx} {env : Env slice}
    {body ending fresh blockFresh segment} {offset : Nat} (inside : offset ≤ body.length)
    (lowered : lowerInsts classes graph plans fn block idx env body ending fresh blockFresh = .ok segment) :
    ∃ after nr nb tail,
      lowerInsts classes graph plans fn block (idx + offset) after (body.drop offset) ending nr nb = .ok tail ∧
      segment.ContainsSegment tail ∧ (env.Below fresh → after.Below nr) := by
  induction offset generalizing idx env body fresh blockFresh segment with
  | zero => exact ⟨env, fresh, blockFresh, segment, lowered, ⟨.inl ⟨[], rfl, rfl⟩, fun _ member => member⟩, id⟩
  | succ offset ih =>
    cases body with
    | nil => simp at inside
    | cons op rest =>
      obtain ⟨env', nr', nb', first, lowerTail, includes, firstBound, _, _⟩ := lowerInsts_tail lowered
      obtain ⟨after, nr, nb, tail, lowered, retained, finalBound⟩ := ih (by simpa using inside) lowerTail
      refine ⟨after, nr, nb, tail, ?_, includes.trans retained, fun h => finalBound (firstBound h)⟩
      simpa only [List.drop_succ_cons, show idx + (offset + 1) = idx + 1 + offset by omega] using lowered

private theorem blockPlans_bounds {slice : Slice} (graph : EarlyMemGraph slice)
    (blocks : List (EarlyMemBlock slice)) (start : Nat) :
    start ≤ (buildBlockPlansAux graph blocks start).2 ∧
    ∀ plan ∈ (buildBlockPlansAux graph blocks start).1,
      plan.env.Below (buildBlockPlansAux graph blocks start).2 := by
  induction blocks generalizing start with
  | nil => exact ⟨Nat.le_refl _, fun _ member => nomatch member⟩
  | cons block blocks ih =>
    let slots := incomingSlots graph block
    have params := allocatedParams_bounds (slots.map Prod.snd) start
    obtain ⟨ordered, bounded⟩ := ih (makePlan graph block start).2
    refine ⟨Nat.le_trans params.1 ordered, ?_⟩
    intro plan member
    rcases List.mem_cons.mp member with rfl | later
    · exact (envFromSlots_below slots _ params.2).mono ordered
    · exact bounded _ later

end Register

open Register in
/-- A source block has a body head in the emitted function. Recover the
exact input to segment lowering, including its entry environment and counters. -/
theorem lowerBlocks_head {slice : Slice} {classes graph plans fn}
    {blocks : List (EarlyMemBlock slice)} {fresh blockFresh stored finalReg finalBlock}
    (lowered : lowerBlocks classes graph plans fn blocks fresh blockFresh = .ok (stored, finalReg, finalBlock))
    {block : EarlyMemBlock slice} (member : block ∈ blocks)
    (plansBound : ∀ plan ∈ plans, plan.env.Below fresh) :
    ∃ plan nr nb segment,
      lookupPlan plans block.id = some plan ∧ plan.env.Below nr ∧
      lowerInsts classes graph plans fn block.id 0 plan.env block.body block.ending nr nb = .ok segment ∧
      (⟨block.id, plan.params, segment.body, segment.ending, block.boundaryOrigins ++ segment.boundaryOrigins⟩ :
        EarlySSABlock slice) ∈ stored ∧ ∀ extra ∈ segment.extraBlocks, extra ∈ stored := by
  induction blocks generalizing fresh blockFresh stored finalReg finalBlock with
  | nil => cases member
  | cons head rest ih =>
    rw [lowerBlocks.eq_2] at lowered
    cases planFound : lookupPlan plans head.id with
    | none => simp [planFound, throw] at lowered
    | some plan =>
      simp only [planFound, bind, Except.bind] at lowered
      cases body : lowerInsts classes graph plans fn head.id 0 plan.env head.body head.ending fresh blockFresh with
      | error rule => simp [body] at lowered
      | ok segment =>
        rw [body] at lowered
        dsimp only at lowered
        cases tail : lowerBlocks classes graph plans fn rest segment.nextReg segment.nextBlock with
        | error rule => rw [tail] at lowered; cases lowered
        | ok result =>
          obtain ⟨restBlocks, nr, nb⟩ := result
          rw [tail] at lowered
          cases lowered
          rcases List.mem_cons.mp member with rfl | inRest
          · exact ⟨plan, fresh, blockFresh, segment, planFound, plansBound _ (List.mem_of_find?_eq_some planFound),
              body, .head _,
              fun extra member => .tail _ (List.mem_append_left _ member)⟩
          · obtain ⟨otherPlan, otherReg, otherBlock, otherSegment, found, bounded, lowered, inTail, extras⟩ :=
              ih tail inRest (fun plan member => (plansBound plan member).mono (lowerInsts_mono body))
            exact ⟨otherPlan, otherReg, otherBlock, otherSegment, found, bounded, lowered,
              .tail _ (List.mem_append_right _ inTail),
              fun extra member => .tail _ (List.mem_append_right _ (extras extra member))⟩

open Register in
theorem lowerFunction_head {slice : Slice} {storage fn locals graph}
    {stored : FnId × LocalTypes EarlyTy × EarlySSAGraph slice}
    (lowered : lowerFunction storage (fn, locals, graph) = .ok stored)
    {block : EarlyMemBlock slice} (member : block ∈ graph.blocks.toList) :
    let plans := (computeBlockPlans graph).1
    let classes := (AList.lookup storage fn).getD []
    ∃ plan nr nb segment,
      lookupPlan plans block.id = some plan ∧ plan.env.Below nr ∧
      lowerInsts classes graph plans fn block.id 0 plan.env block.body block.ending nr nb = .ok segment ∧
      (⟨block.id, plan.params, segment.body, segment.ending, block.boundaryOrigins ++ segment.boundaryOrigins⟩ :
        EarlySSABlock slice) ∈ stored.2.2.blocks.toList ∧
      ∀ extra ∈ segment.extraBlocks, extra ∈ stored.2.2.blocks.toList := by
  dsimp only
  unfold lowerFunction at lowered
  dsimp only at lowered
  cases entry : graph.blocks.find? (·.id == graph.entry) with
  | none => simp [entry, throw] at lowered
  | some entryBlock =>
    simp only [entry, bind, Except.bind] at lowered
    cases body : lowerBlocks ((AList.lookup storage fn).getD []) graph (computeBlockPlans graph).1 fn
        graph.blocks.toList (computeBlockPlans graph).2 (freshEdgeId graph 0).id with
    | error rule => simp [body] at lowered
    | ok result =>
      obtain ⟨blocks, nr, nb⟩ := result
      rw [body] at lowered
      dsimp only at lowered
      split at lowered
      · cases lowered
      · cases lowered
        obtain ⟨plan, reg, next, segment, found, bounded, lowered, inBlocks, extras⟩ :=
          lowerBlocks_head body member (blockPlans_bounds graph graph.blocks.toList 0).2
        exact ⟨plan, reg, next, segment, found, bounded, lowered, .tail _ inBlocks,
          fun extra member => .tail _ (extras extra member)⟩

theorem buildSSA_blockIdsNodup {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa)
    {fn locals graph} (member : (fn, locals, graph) ∈ ssa.functions) :
    (graph.blocks.toList.map (fun block => block.id)).Nodup := by
  have formed : (RegisterIR.ssa ssa).normalize.Formed (EarlyLang slice) := (buildSSA_wf built).1
  have row := formed.2.2.2.2.2.2.2.2.2.2 (fn, locals, normalizeSSAGraph graph)
    (List.mem_map_of_mem member)
  have same : (normalizeSSAGraph graph).blocks.map Block.id = graph.blocks.toList.map Block.id := by
    simp only [normalizeSSAGraph, List.map_map]
    apply List.map_congr_left
    intro block _
    rfl
  exact same ▸ row.2.2.1

/-- Promotion keeps exactly the source function keys, in table order. -/
theorem buildSSA_functionKeys {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    List.map Prod.fst ssa.functions = List.map Prod.fst memory.functions := by
  obtain ⟨length, paired⟩ := buildSSA_functions built
  generalize sourceEq : memory.functions = source at length paired ⊢
  generalize targetEq : ssa.functions = target at length paired ⊢
  clear sourceEq targetEq built
  induction source generalizing target with
  | nil =>
    cases target with
    | nil => rfl
    | cons _ _ => simp at length
  | cons head rest ih =>
    cases target with
    | nil => simp at length
    | cons first more =>
      have firstKey : first.1 = head.1 := (Register.lowerFunction_metadata (paired _ (.head _))).1
      simp only [List.map_cons, firstKey,
        ih more (Nat.succ.inj length) (fun p member => paired p (.tail _ member))]

open Register in
private theorem loweredFunction_lookup {slice : Slice} {storage}
    {source : AList FnId (LocalTypes EarlyTy × EarlyMemGraph slice)}
    {target : AList FnId (LocalTypes EarlyTy × EarlySSAGraph slice)}
    (sameLength : source.length = target.length)
    (paired : ∀ p ∈ source.zip target, lowerFunction storage p.1 = .ok p.2)
    {fn locals graph} (found : AList.lookup source fn = some (locals, graph)) :
    ∃ physical stored, AList.lookup target fn = some (physical, stored) ∧
      lowerFunction storage (fn, locals, graph) = .ok (fn, physical, stored) := by
  induction source generalizing target with
  | nil => cases found
  | cons head rest ih =>
    cases target with
    | nil => simp at sameLength
    | cons first more =>
      obtain ⟨srcFn, srcLocals, srcGraph⟩ := head
      obtain ⟨dstFn, dstLocals, dstGraph⟩ := first
      have lowerHead := paired _ (.head _)
      have same := (lowerFunction_metadata lowerHead).1
      change dstFn = srcFn at same
      subst dstFn
      by_cases key : srcFn = fn
      · subst srcFn
        have pairEq : (srcLocals, srcGraph) = (locals, graph) :=
          Option.some.inj (by simpa [AList.lookup_cons] using found)
        cases pairEq
        exact ⟨dstLocals, dstGraph, (by simp [AList.lookup_cons]), lowerHead⟩
      · obtain ⟨physical, stored, found, lowered⟩ := ih (by simpa using sameLength)
          (fun p member => paired p (.tail _ member))
          (by simpa only [AList.lookup_cons, ite_eq_right key] using found)
        exact ⟨physical, stored, by simpa only [AList.lookup_cons, ite_eq_right key] using found, lowered⟩

open Register in
theorem buildSSA_function_lookup {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : EarlySSA slice profile} (built : buildSSA memory = .ok ssa)
    {fn locals graph} (source : AList.lookup memory.functions fn = some (locals, graph)) :
    ∃ physical stored, AList.lookup ssa.functions fn = some (physical, stored) ∧
      lowerFunction memory.storage (fn, locals, graph) = .ok (fn, physical, stored) := by
  obtain ⟨length, paired⟩ := buildSSA_functions built
  exact loweredFunction_lookup length paired source

open Register in
theorem buildSSA_stored_head {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : EarlySSA slice profile} (built : buildSSA memory = .ok ssa)
    {fn locals graph} (source : AList.lookup memory.functions fn = some (locals, graph))
    {block : EarlyMemBlock slice} (member : block ∈ graph.blocks.toList) :
    let classes := (AList.lookup memory.storage fn).getD []
    let plans := (computeBlockPlans graph).1
    ∃ physical stored plan nr nb segment,
      AList.lookup ssa.functions fn = some (physical, stored) ∧
      lookupPlan plans block.id = some plan ∧
      lowerInsts classes graph plans fn block.id 0 plan.env block.body block.ending nr nb = .ok segment ∧
      stored.blocks.find? (·.id == block.id) = some
        ⟨block.id, plan.params, segment.body, segment.ending, block.boundaryOrigins ++ segment.boundaryOrigins⟩ ∧
      (∀ extra ∈ segment.extraBlocks, extra ∈ stored.blocks.toList) ∧ plan.env.Below nr := by
  obtain ⟨physical, stored, found, lowered⟩ := buildSSA_function_lookup built source
  obtain ⟨plan, nr, nb, segment, selected, bounded, emitted, inGraph, extras⟩ := lowerFunction_head lowered member
  have unique := buildSSA_blockIdsNodup built (AList.lookup_mem found)
  exact ⟨physical, stored, plan, nr, nb, segment, found, selected, emitted, findBlock_of_mem unique inGraph, extras, bounded⟩

open Register in
/-- Find the lowering for any instruction suffix, including a suffix resumed
in a residual continuation. The suffix occupies the end of a stored block
and has that block's terminator. -/
theorem buildSSA_stored_suffix {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : EarlySSA slice profile} (built : buildSSA memory = .ok ssa)
    {fn locals graph} (source : AList.lookup memory.functions fn = some (locals, graph))
    {block : EarlyMemBlock slice} (member : block ∈ graph.blocks.toList)
    {offset : Nat} (inside : offset ≤ block.body.length) :
    ∃ (physical : LocalTypes EarlyTy) (stored : EarlySSAGraph slice)
        (block' : EarlySSABlock slice) (env : Env slice) (nr nb : Nat)
        (segment : LoweredSegment slice) (prelude : Body slice),
      AList.lookup ssa.functions fn = some (physical, stored) ∧
      stored.blocks.find? (·.id == block'.id) = some block' ∧
      lowerInsts ((AList.lookup memory.storage fn).getD []) graph (computeBlockPlans graph).1
        fn block.id offset env (block.body.drop offset) block.ending nr nb = .ok segment ∧
      block'.body = prelude ++ segment.body ∧ block'.ending = segment.ending ∧
      (∀ extra ∈ segment.extraBlocks, extra ∈ stored.blocks.toList) ∧ env.Below nr := by
  obtain ⟨physical, stored, plan, nr, nb, headSegment, found, _, lowered, head, extras, bounded⟩ :=
    buildSSA_stored_head built source member
  obtain ⟨env, nr, nb, segment, tail, included, suffixBound⟩ := lowerInsts_drop inside lowered
  simp only [Nat.zero_add] at tail
  have valid := buildSSA_blockIdsNodup built (AList.lookup_mem found)
  have aux := fun extra member => extras extra (included.2 extra member)
  rcases included.1 with ⟨prelude, body, ending⟩ | ⟨continuation, inExtras, prelude, body, ending⟩
  · exact ⟨_, _, ⟨block.id, plan.params, headSegment.body, headSegment.ending,
      block.boundaryOrigins ++ headSegment.boundaryOrigins⟩, env, nr, nb, segment, prelude, found, head, tail,
      body, ending, aux, suffixBound bounded⟩
  · exact ⟨_, _, continuation, env, nr, nb, segment, prelude, found,
      findBlock_of_mem valid (extras continuation inExtras), tail, body, ending, aux, suffixBound bounded⟩

theorem buildSSA_checkedResidual {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    memory.SSAResidualChecksSupported = true := by
  cases verdict : memory.SSAResidualChecksSupported
  · have refused := (preflightResidualChecks_refuses_iff memory).mpr verdict
    simp [buildSSA, refused, bind, Except.bind] at built
  · rfl

/-- A successful build has checked the original Memory body before promotion. -/
theorem buildSSA_checkedLifetime {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    SSALifetimes.check memory = true := by
  cases checked : SSALifetimes.check memory with
  | true => rfl
  | false =>
    have refused := (preflightLifetimes_refuses_iff memory).mpr checked
    cases residual : preflightResidualChecks memory with
    | error => simp [buildSSA, residual, bind, Except.bind] at built
    | ok => simp [buildSSA, residual, refused, bind, Except.bind] at built

end Concrete.Memory.ReferenceSSA
