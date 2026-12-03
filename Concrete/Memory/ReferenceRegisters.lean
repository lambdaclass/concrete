import Concrete.Memory.ReferenceSSAContinuations
import Concrete.Interfaces.Formation

/-! # Register allocation and use in the reference SSA construction -/

namespace Concrete.Memory.ReferenceSSA
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface Concrete.Interfaces

/-- The next free register advances once for each emitted definition. -/
inductive Allocated : Nat → List Nat → Nat → Prop where
  | nil (n) : Allocated n [] n
  | cons {lo rest hi} : Allocated (lo + 1) rest hi → Allocated lo (lo :: rest) hi

theorem Allocated.append {lo mid hi a b} (left : Allocated lo a mid) (right : Allocated mid b hi) :
    Allocated lo (a ++ b) hi := by
  induction left with
  | nil => exact right
  | cons _ ih => exact .cons (ih right)

theorem Allocated.bounds {lo ids hi} (a : Allocated lo ids hi) :
    lo ≤ hi ∧ (∀ id ∈ ids, lo ≤ id ∧ id < hi) ∧ ids.Nodup := by
  induction a with
  | nil => simp
  | @cons lo rest hi _ ih =>
    obtain ⟨bound, inside, unique⟩ := ih
    refine ⟨by omega, ?_, List.nodup_cons.mpr ⟨?_, unique⟩⟩
    · intro i h
      rcases List.mem_cons.mp h with rfl | hm
      · exact ⟨Nat.le_refl _, bound⟩
      · obtain ⟨l, u⟩ := inside _ hm
        exact ⟨by omega, u⟩
    · intro h
      have := (inside _ h).1
      omega

private abbrev Fact := Nat × EarlyTy
private abbrev Instr (slice : Slice) := LocatedOp (LegacySSAInst (EarlyLowering slice))
private abbrev SRead (ty : EarlyTy) := LegacySSARead EarlyTy (Literal EarlyTy) ty

def bodyDefs {slice : Slice} (body : List (Instr slice)) : List Fact :=
  body.flatMap fun op => op.instruction.defs

/-- Reads see parameters and the definitions of strictly earlier instructions. -/
inductive ScopedBody {slice : Slice} : List Fact → List (Instr slice) → Prop where
  | nil (available) : ScopedBody available []
  | cons {available op rest} :
    (∀ use ∈ op.instruction.regUses, use ∈ available) →
    ScopedBody (available ++ op.instruction.defs) rest →
    ScopedBody available (op :: rest)

theorem ScopedBody.weaken {slice : Slice} {a b : List Fact} {ops : List (Instr slice)}
    (h : ScopedBody a ops) (more : ∀ f ∈ a, f ∈ b) : ScopedBody b ops := by
  induction h generalizing b with
  | nil => exact .nil _
  | cons uses _ ih =>
    refine .cons (fun f m => more f (uses f m)) (ih ?_)
    intro f m
    rcases List.mem_append.mp m with h | h
    · exact List.mem_append_left _ (more _ h)
    · exact List.mem_append_right _ h

theorem ScopedBody.append {slice : Slice} {a : List Fact} {xs ys : List (Instr slice)}
    (left : ScopedBody a xs) (right : ScopedBody (a ++ bodyDefs xs) ys) : ScopedBody a (xs ++ ys) := by
  induction left with
  | nil => simpa [bodyDefs] using right
  | cons uses _ ih =>
    apply ScopedBody.cons uses (ih ?_)
    simpa [bodyDefs, List.append_assoc] using right

def ReadIn (available : List Fact) {ty : EarlyTy} : SRead ty → Prop
  | .literal _ => True
  | .value v => (v.id, ty) ∈ available

def EnvIn {slice : Slice} (env : EarlySSAEnv slice) (available : List Fact) : Prop :=
  ∀ root ty r, env root = some ⟨ty, r⟩ → ReadIn available r

theorem ReadIn.weaken {a b : List Fact} {ty} {r : SRead ty} (h : ReadIn a r)
    (more : ∀ f ∈ a, f ∈ b) : ReadIn b r := by
  cases r with | literal => trivial | value v => exact more _ h

theorem EnvIn.weaken {slice : Slice} {env : EarlySSAEnv slice} {a b}
    (h : EnvIn env a) (more : ∀ f ∈ a, f ∈ b) : EnvIn env b :=
  fun root ty r m => (h root ty r m).weaken more

theorem EnvIn.set {slice : Slice} {env : EarlySSAEnv slice} {a root ty} {r : SRead ty}
    (h : EnvIn env a) (rd : ReadIn a r) : EnvIn (env.set root ⟨ty, r⟩) a := by
  intro x t q member
  unfold LegacySSAEnv.set at member
  split at member
  · cases Option.some.inj member; exact rd
  · exact h _ _ _ member

def paramDefs (ps : List (Sigma (LegacySSAValue EarlyTy))) : List Fact :=
  ps.map fun v => (v.2.id, v.1)

theorem allocFreshParams_allocated (types : List EarlyTy) (next : Nat) :
    Allocated next ((paramDefs (allocFreshParams types next).1).map Prod.fst)
      (allocFreshParams types next).2 := by
  induction types generalizing next with
  | nil => exact .nil _
  | cons ty ts ih => exact .cons (ih (next + 1))

theorem envFromSlots_in {slice : Slice} (slots : List (PlaceId × EarlyTy))
    (params : List (Sigma (LegacySSAValue EarlyTy))) :
    EnvIn (envFromSlots (slice := slice) slots params) (paramDefs params) := by
  induction slots generalizing params with
  | nil => intro _ _ _ h; cases h
  | cons hd tl ih =>
    cases params with
    | nil => intro _ _ _ h; cases h
    | cons p ps =>
      exact ((ih ps).weaken (fun _ h => .tail _ h)).set (List.mem_cons_self)

private theorem LegacySSAEnv.bindParams_in {slice : Slice} {env : EarlySSAEnv slice} {a}
    (h : EnvIn env a) (params : List (Sigma (MemoryPlace EarlyTy)))
    (reads : List (Sigma (SRead))) (rs : ∀ p ∈ reads, ReadIn a p.2) :
    EnvIn (LegacySSAEnv.bindParams env params reads) a := by
  induction params generalizing reads with
  | nil => exact h
  | cons p ps ih =>
    cases reads with
    | nil => exact h
    | cons r rest =>
      change EnvIn (match p.2.storage with
        | .virtual => (LegacySSAEnv.bindParams env ps rest).set p.2.logical.root r
        | .materialized => LegacySSAEnv.bindParams env ps rest) a
      have tail := ih rest (fun _ hm => rs _ (.tail _ hm))
      cases p.2.storage with
      | virtual => exact tail.set (rs _ List.mem_cons_self)
      | materialized => exact tail

theorem makePlan_allocated {slice : Slice} (g : EarlyMemGraph slice) (b : EarlyMemBlock slice) (next : Nat) :
    Allocated next ((paramDefs (makePlan g b next).1.params).map Prod.fst) (makePlan g b next).2 := by
  exact allocFreshParams_allocated _ _

private theorem makePlan_envIn {slice : Slice} (g : EarlyMemGraph slice) (b : EarlyMemBlock slice) (next : Nat) :
    EnvIn (makePlan g b next).1.env (paramDefs (makePlan g b next).1.params) := by
  exact envFromSlots_in _ _

theorem computeBlockPlans_allocated {slice : Slice} (g : EarlyMemGraph slice) :
    Allocated 0 ((computeBlockPlans g).1.flatMap fun p => (paramDefs p.params).map Prod.fst)
      (computeBlockPlans g).2 := by
  have aux (blocks : List (EarlyMemBlock slice)) (next : Nat) :
      Allocated next ((buildBlockPlansAux g blocks next).1.flatMap fun p => (paramDefs p.params).map Prod.fst)
        (buildBlockPlansAux g blocks next).2 := by
    induction blocks generalizing next with
    | nil => exact .nil _
    | cons b bs ih => exact (makePlan_allocated g b next).append (ih (makePlan g b next).2)
  exact aux _ 0

/-- Instruction sequences preserve lexical availability and consume the next range of
register IDs. Parameters are allocated in the separate planning pass. -/
private structure Emission {slice : Slice} (available : List Fact) (ops : List (Instr slice))
    (lo hi : Nat) : Prop where
  availableUses : ScopedBody available ops
  allocated : Allocated lo ((bodyDefs ops).map Prod.fst) hi

private theorem Emission.empty {slice : Slice} (a : List Fact) (n : Nat) :
    Emission (slice := slice) a [] n n := ⟨.nil _, .nil _⟩

private theorem Emission.append {slice : Slice} {a} {xs ys : List (Instr slice)} {lo mid hi}
    (left : Emission a xs lo mid) (right : Emission (a ++ bodyDefs xs) ys mid hi) :
    Emission a (xs ++ ys) lo hi := by
  refine ⟨left.availableUses.append right.availableUses, ?_⟩
  simpa only [bodyDefs, List.flatMap_append, List.map_append] using left.allocated.append right.allocated

private theorem lowerRead_emission {slice : Slice} {fallback} {env : EarlySSAEnv slice} {a}
    {ty : EarlyTy} {mRead : MemoryRead EarlyTy (EarlyLowering slice).literal ty}
    {lo hi ops r} (inside : EnvIn env a) (ok : lowerRead fallback env mRead lo = .ok (ops, r, hi)) :
    Emission a ops lo hi ∧ ReadIn (a ++ bodyDefs ops) r := by
  unfold lowerRead at ok
  cases mRead with
  | literal lit => cases Except.ok.inj ok; exact ⟨.empty _ _, trivial⟩
  | copy p | move p =>
    cases hc : p.storage with
    | virtual =>
      simp only [hc] at ok
      split at ok
      · cases ok
      · cases h : lookupTyped env p.logical.root ty with
        | none => simp [h] at ok
        | some res =>
          simp only [h, Except.ok.injEq] at ok
          cases ok
          exact ⟨.empty _ _, by simpa [bodyDefs] using inside _ _ _ (lookupTyped_eq_some_iff.mp h)⟩
    | materialized =>
      cases fallback with
      | none => simp [hc] at ok
      | some o =>
        simp only [hc, Except.ok.injEq] at ok; cases ok
        refine ⟨⟨.cons (fun _ m => nomatch m) (.nil _), .cons (.nil _)⟩, ?_⟩
        exact List.mem_append_right _ List.mem_cons_self

private theorem lowerOperands_emission {slice : Slice} {fallback} {env : EarlySSAEnv slice} {a}
    {ms lo hi ops reads} (inside : EnvIn env a) (ok : lowerOperands fallback env ms lo = .ok (ops, reads, hi)) :
    Emission a ops lo hi ∧ ∀ p ∈ reads, ReadIn (a ++ bodyDefs ops) p.2 := by
  induction ms generalizing a lo hi ops reads with
  | nil => cases Except.ok.inj ok; exact ⟨.empty _ _, (fun _ m => nomatch m)⟩
  | cons x xs ih =>
    unfold lowerOperands at ok
    cases h : lowerRead fallback env x.2 lo with
    | error => simp [h, bind, Except.bind] at ok
    | ok v =>
      obtain ⟨front, r, mid⟩ := v
      cases t : lowerOperands fallback env xs mid with
      | error => simp [h, t, bind, Except.bind] at ok
      | ok v =>
        obtain ⟨tail, rs, last⟩ := v
        simp only [h, t, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
        cases ok
        obtain ⟨l, saved⟩ := lowerRead_emission inside h
        obtain ⟨q, later⟩ := ih (inside.weaken (fun _ h => List.mem_append_left (bodyDefs front) h)) t
        refine ⟨l.append q, ?_⟩
        intro p m
        rcases List.mem_cons.mp m with rfl | m
        · apply saved.weaken
          intro f h
          simpa only [bodyDefs, List.flatMap_append, List.append_assoc] using
            List.mem_append_left (bodyDefs tail) h
        · apply (later _ m).weaken
          intro f h
          simpa only [bodyDefs, List.flatMap_append, List.append_assoc] using h

private theorem lowerArgs_emission {slice : Slice} {o} {env : EarlySSAEnv slice} {a}
    {types} {ms : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types} {lo hi ops args}
    (inside : EnvIn env a) (ok : lowerArgs o env ms lo = .ok (ops, args, hi)) :
    Emission a ops lo hi ∧ ∀ p ∈ args.toReads, ReadIn (a ++ bodyDefs ops) p.2 := by
  induction ms generalizing a lo hi ops with
  | nil => cases Except.ok.inj ok; exact ⟨.empty _ _, (fun _ m => nomatch m)⟩
  | cons x xs ih =>
    unfold lowerArgs at ok
    cases h : lowerRead (some o) env x lo with
    | error => simp [h, bind, Except.bind] at ok
    | ok v =>
      obtain ⟨front, r, mid⟩ := v
      cases t : lowerArgs o env xs mid with
      | error => simp [h, t, bind, Except.bind] at ok
      | ok v =>
        obtain ⟨tail, rs, last⟩ := v
        simp only [h, t, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
        cases ok
        obtain ⟨l, saved⟩ := lowerRead_emission inside h
        obtain ⟨q, later⟩ := ih (inside.weaken (fun _ h => List.mem_append_left (bodyDefs front) h)) t
        refine ⟨l.append q, ?_⟩
        intro p m
        rcases List.mem_cons.mp m with rfl | m
        · apply saved.weaken
          intro f h
          simpa only [bodyDefs, List.flatMap_append, List.append_assoc] using
            List.mem_append_left (bodyDefs tail) h
        · apply (later _ m).weaken
          intro f h
          simpa only [bodyDefs, List.flatMap_append, List.append_assoc] using h

theorem ScopedBody.source_of_use {slice : Slice} {available : List Fact} {body : List (Instr slice)}
    (h : ScopedBody available body) {i : Nat} {op : Instr slice} (atOp : body[i]? = some op) {use}
    (used : use ∈ op.instruction.regUses) :
    use ∈ available ∨ ∃ j < i, ∃ earlier, body[j]? = some earlier ∧ use ∈ earlier.instruction.defs := by
  induction h generalizing i with
  | nil => simp at atOp
  | @cons available op' rest valid _ tail =>
    cases i with
    | zero => cases Option.some.inj atOp; exact .inl (valid _ used)
    | succ i =>
      rcases tail atOp with found | ⟨j, lt, e, get, member⟩
      · rcases List.mem_append.mp found with old | new
        · exact .inl old
        · exact .inr ⟨0, Nat.zero_lt_succ _, op', rfl, new⟩
      · exact .inr ⟨j+1, Nat.succ_lt_succ lt, e, get, member⟩

private abbrev NormalBlock (slice : Slice) :=
  Block (Sigma (LegacySSAValue EarlyTy)) (Instr slice) (LegacyRegTerminator (EarlyLowering slice))

private def blockDefs {slice : Slice} (b : NormalBlock slice) : List (Nat × (EarlyTy × DefSite)) :=
  (b.params.map fun p => (p.2.id, (p.1, ⟨b.id, .param⟩))) ++
  b.body.zipIdx.flatMap fun (op, idx) =>
    op.instruction.defs.map fun (r, t) => (r, (t, ⟨b.id, .inst idx⟩))

private theorem paramDef_mem {slice : Slice} (b : NormalBlock slice) {r ty}
    (h : (r, ty) ∈ paramDefs b.params) : (r, ty, ⟨b.id, .param⟩) ∈ blockDefs b := by
  obtain ⟨p, hp, e⟩ := List.mem_map.mp h
  cases e
  exact List.mem_append_left _ (List.mem_map_of_mem hp)

private theorem instDef_mem {slice : Slice} (b : NormalBlock slice) {i op r ty}
    (h : b.body[i]? = some op) (d : (r, ty) ∈ op.instruction.defs) :
    (r, ty, ⟨b.id, .inst i⟩) ∈ blockDefs b := by
  apply List.mem_append_right
  apply List.mem_flatMap.mpr
  exact ⟨(op, i), List.mem_zipIdx_iff_getElem?.mpr h, List.mem_map_of_mem d⟩

/-- A lexical prefix certificate gives the exact definition site used by register formation,
including strict order in an unreachable block. -/
theorem instruction_dominance {slice : Slice} (g : LegacyNormalizedCFG (EarlyLowering slice))
    (unique : (List.map Prod.fst (functionDefTable g)).Nodup) (b : NormalBlock slice) (hb : b ∈ g.blocks)
    (locals : ScopedBody (paramDefs b.params) b.body) {i op}
    (get : b.body[i]? = some op) {use} (used : use ∈ op.instruction.regUses) :
    ∃ site, AList.lookup (functionDefTable g) use.1 = some (use.2, site) ∧
      site.DominatesUse (g.blocks.map Block.id)
        (g.blocks.flatMap fun b => b.ending.successors.map fun e => (b.id, e.target))
        g.entry ⟨b.id, .inst i⟩ := by
  have lookup (point : DefPoint) (m : (use.1, use.2, ⟨b.id, point⟩) ∈ blockDefs b) :
      AList.lookup (functionDefTable g) use.1 = some (use.2, ⟨b.id, point⟩) :=
    AList.lookup_of_mem unique (List.mem_flatMap.mpr ⟨b, hb, m⟩)
  rcases locals.source_of_use get used with param | ⟨j, lt, earlier, where_, defn⟩
  · exact ⟨_, lookup .param (paramDef_mem b param), by simp [DefSite.DominatesUse, DefPoint.strictlyBefore]⟩
  · exact ⟨_, lookup (.inst j) (instDef_mem b where_ defn), by simp [DefSite.DominatesUse, DefPoint.strictlyBefore, lt]⟩

theorem term_dominance {slice : Slice} (g : LegacyNormalizedCFG (EarlyLowering slice))
    (unique : (List.map Prod.fst (functionDefTable g)).Nodup) (b : NormalBlock slice) (hb : b ∈ g.blocks)
    {use : Fact} (known : use ∈ paramDefs b.params ++ bodyDefs b.body) :
    ∃ site, AList.lookup (functionDefTable g) use.1 = some (use.2, site) ∧
      site.DominatesUse (g.blocks.map Block.id)
        (g.blocks.flatMap fun b => b.ending.successors.map fun e => (b.id, e.target))
        g.entry ⟨b.id, .term⟩ := by
  have lookup (point : DefPoint) (m : (use.1, use.2, ⟨b.id, point⟩) ∈ blockDefs b) :
      AList.lookup (functionDefTable g) use.1 = some (use.2, ⟨b.id, point⟩) :=
    AList.lookup_of_mem unique (List.mem_flatMap.mpr ⟨b, hb, m⟩)
  rcases List.mem_append.mp known with p | ins
  · exact ⟨_, lookup .param (paramDef_mem b p), by simp [DefSite.DominatesUse, DefPoint.strictlyBefore]⟩
  · obtain ⟨op, hm, hd⟩ := List.mem_flatMap.mp ins
    obtain ⟨i, get⟩ := List.mem_iff_getElem?.mp hm
    exact ⟨_, lookup (.inst i) (instDef_mem b get hd), by simp [DefSite.DominatesUse, DefPoint.strictlyBefore]⟩


def ReadListIn (a : List Fact) (reads : List (Sigma SRead)) : Prop :=
  ∀ p ∈ reads, ReadIn a p.2

private theorem readUses_in {slice : Slice} {a : List Fact} (inst : LegacySSAInst (EarlyLowering slice))
    (reads : ReadListIn a inst.reads)
    (aggregate : ∀ {ty} {v : LegacySSAValue EarlyTy ty} {fields},
      inst = .destructure (.register v) fields → (v.id, ty) ∈ a) :
    ∀ f ∈ inst.regUses, f ∈ a := by
  intro f m
  cases inst with
  | destructure src fields =>
    cases src with
    | register v => cases List.mem_singleton.mp m; exact aggregate rfl
    | materialized => cases m
  | op | load | store | beginLifetime | endLifetime | call | addWithOverflow =>
    obtain ⟨⟨ty, r⟩, member, eq⟩ := List.mem_filterMap.mp m
    cases r with
    | literal => cases eq
    | value v => cases eq; exact reads _ member

theorem termUses_in {slice : Slice} {a : List Fact} (term : LegacyRegTerminator (EarlyLowering slice))
    (reads : ReadListIn a term.reads) : ∀ f ∈ term.regUses, f ∈ a := by
  intro f m
  obtain ⟨⟨ty, r⟩, member, eq⟩ := List.mem_filterMap.mp m
  cases r with
  | literal => cases eq
  | value v => cases eq; exact reads _ member

/-- Stores and lifetime markers introduce no registers. -/
private structure StoresIn {slice : Slice} (a : List Fact) (ops : List (Instr slice)) : Prop where
  uses : ScopedBody a ops
  noDefs : bodyDefs ops = []

private theorem StoresIn.empty {slice : Slice} (a : List Fact) : StoresIn (slice := slice) a [] :=
  ⟨.nil _, rfl⟩

private theorem StoresIn.append {slice : Slice} {a} {xs ys : List (Instr slice)}
    (x : StoresIn a xs) (y : StoresIn a ys) : StoresIn a (xs ++ ys) := by
  refine ⟨x.uses.append (by simpa only [x.noDefs, List.append_nil] using y.uses), ?_⟩
  rw [show bodyDefs (xs ++ ys) = bodyDefs xs ++ bodyDefs ys from List.flatMap_append]
  rw [x.noDefs, y.noDefs]; rfl

private theorem StoresIn.weaken {slice : Slice} {a b} {ops : List (Instr slice)}
    (x : StoresIn a ops) (more : ∀ f ∈ a, f ∈ b) : StoresIn b ops :=
  ⟨x.uses.weaken more, x.noDefs⟩

private theorem StoresIn.single {slice : Slice} {a o} {i : LegacySSAInst (EarlyLowering slice)}
    (uses : ∀ f ∈ i.regUses, f ∈ a) (defs : i.defs = []) : StoresIn a [⟨o, i⟩] :=
  ⟨.cons uses (.nil _), by simpa [bodyDefs] using defs⟩

private theorem StoresIn.store {slice : Slice} {a o ty} {r : SRead ty} (known : ReadIn a r) (p : Place EarlyTy ty) :
    StoresIn (slice := slice) a [⟨o, .store p r⟩] := by
  apply StoresIn.single _ rfl
  cases r with
  | literal => intro _ m; cases m
  | value v => intro _ m; cases List.mem_singleton.mp m; exact known

private theorem lowerWrite_scoped {slice : Slice} {o env a ty} {dst : MemoryPlace EarlyTy ty}
    {r : SRead ty} {stores after} (before : EnvIn (slice := slice) env a) (known : ReadIn a r)
    (ok : lowerWrite o env dst r = .ok (stores, after)) : StoresIn a stores ∧ EnvIn after a := by
  unfold lowerWrite at ok
  cases h : dst.storage with
  | virtual =>
    simp only [h] at ok
    split at ok
    · cases ok
    · cases Except.ok.inj ok; exact ⟨.empty _, before.set known⟩
  | materialized =>
    rw [h] at ok; cases Except.ok.inj ok
    exact ⟨.store known _, before⟩

private theorem paramStores_scoped {slice : Slice} {a : List Fact} {ps rs ops fallback life}
    (stores : lowerParamStores (slice := slice) fallback life ps rs = .ok ops)
    (reads : ReadListIn a rs) : StoresIn a ops := by
  have trace := (lowerParamStores_sound stores).1
  clear stores
  induction trace with
  | nil => exact .empty _
  | consVirtual _ _ ih => exact ih (fun p h => reads p (.tail _ h))
  | @consMaterialized ty dst r mRest sRest o prefixOps tail _ shape _ ih =>
    have store := StoresIn.store (slice := slice) (o := o) (reads _ List.mem_cons_self) dst.logical
    have finish := ih (fun p h => reads p (.tail _ h))
    rcases shape with rfl | rfl
    · exact store.append finish
    · have life : StoresIn (slice := slice) a [⟨o, .beginLifetime dst.logical.root⟩] :=
        .single (fun _ h => nomatch h) rfl
      exact (life.append store).append finish

private theorem gatherSlotArgs_in {slice : Slice} {env : EarlySSAEnv slice} {a slots args}
    (inside : EnvIn env a) (ok : gatherSlotArgs env slots = .ok args) : ReadListIn a args := by
  induction slots generalizing args with
  | nil => cases Except.ok.inj ok; intro _ m; cases m
  | cons slot rest ih =>
    unfold gatherSlotArgs at ok
    cases h : lookupTyped env slot.1 slot.2 with
    | none => simp [h] at ok
    | some r =>
      cases t : gatherSlotArgs env rest with
      | error => simp [h, t, bind, Except.bind] at ok
      | ok rs =>
        simp only [h, t, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
        subst args
        intro v m
        rcases List.mem_cons.mp m with rfl | m
        · exact inside _ _ _ (lookupTyped_eq_some_iff.mp h)
        · exact ih t _ m

private theorem lowerEdge_emission {slice : Slice} {env : EarlySSAEnv slice} {a g plans o edge lo ops e hi}
    (inside : EnvIn env a) (ok : lowerEdge g plans o env edge lo = .ok (ops, e, hi)) :
    Emission a ops lo hi ∧ ReadListIn (a ++ bodyDefs ops) e.arguments := by
  unfold lowerEdge at ok
  cases target : g.blocks.find? (·.id == edge.target) with
  | none => simp [target, throw] at ok
  | some m =>
    cases lookup : lookupPlan plans edge.target with
    | none => simp [target, lookup, throw] at ok
    | some plan =>
      cases load : lowerOperands o env edge.arguments lo with
      | error => simp [target, lookup, load, bind, Except.bind] at ok
      | ok result =>
        obtain ⟨loads, args, mid⟩ := result
        obtain ⟨emitted, vals⟩ := lowerOperands_emission inside load
        cases store : lowerParamStores (slice := slice) o false m.params args with
        | error => simp [target, lookup, load, store, bind, Except.bind] at ok
        | ok stores =>
          have ss := paramStores_scoped store vals
          have eq : bodyDefs (loads ++ stores) = bodyDefs loads := by
            rw [show bodyDefs (loads ++ stores) = bodyDefs loads ++ bodyDefs stores from List.flatMap_append,
              ss.noDefs, List.append_nil]
          have whole : Emission a (loads ++ stores) lo mid :=
            ⟨emitted.availableUses.append ss.uses, eq ▸ emitted.allocated⟩
          simp only [target, lookup, load, store, bind, Except.bind] at ok
          cases gather : gatherSlotArgs (LegacySSAEnv.bindParams env m.params args) plan.virtSlots with
          | error => simp [gather] at ok
          | ok rs =>
              simp only [gather, pure, Except.pure, Except.ok.injEq] at ok; cases ok
              exact ⟨whole, eq ▸ gatherSlotArgs_in (LegacySSAEnv.bindParams_in
                (inside.weaken (fun _ h => List.mem_append_left _ h)) _ _ vals) gather⟩


private theorem continuation_allocated {slice : Slice} (classes : AList PlaceId StorageClass)
    (env : EarlySSAEnv slice) {ty} (dst : MemoryPlace EarlyTy ty) (v : LegacySSAValue EarlyTy ty) (next : Nat) :
    let c := continuationPlan classes env dst v next
    Allocated next ((paramDefs c.params).map Prod.fst) c.nextReg :=
  .cons (allocFreshParams_allocated _ _)

private theorem continuation_envIn {slice : Slice} (classes : AList PlaceId StorageClass)
    (env : EarlySSAEnv slice) {ty} (dst : MemoryPlace EarlyTy ty) (v : LegacySSAValue EarlyTy ty) (next : Nat) :
    let c := continuationPlan classes env dst v next
    EnvIn c.env (paramDefs c.params) := by
  cases h : dst.storage <;> simp only [continuationPlan, h, ↓reduceIte, reduceCtorEq]
  · exact EnvIn.set (EnvIn.weaken (envFromSlots_in _ _) (fun _ m => .tail _ m)) List.mem_cons_self
  · exact EnvIn.weaken (envFromSlots_in _ _) (fun _ m => .tail _ m)

private theorem continuation_argsIn {slice : Slice} (classes : AList PlaceId StorageClass)
    (env : EarlySSAEnv slice) {a ty} (dst : MemoryPlace EarlyTy ty) (v : LegacySSAValue EarlyTy ty) (next : Nat)
    (inside : EnvIn env a) (value : (v.id, ty) ∈ a) :
    ReadListIn a (continuationPlan classes env dst v next).arguments := by
  intro p m
  rcases List.mem_cons.mp m with rfl | tail
  · exact value
  · obtain ⟨⟨r, q⟩, h, rfl⟩ := List.mem_map.mp tail
    have source {skip r v} (h : (r,v) ∈ carryBindings classes env skip) : env r = some v := by
      obtain ⟨⟨root, _⟩, _, eq⟩ := List.mem_filterMap.mp h
      dsimp only at eq
      split at eq <;> try contradiction
      cases found : env root with
      | none => simp [found] at eq
      | some read =>
        simp only [found, Option.map_some, Option.some.injEq, Prod.mk.injEq] at eq
        rcases eq with ⟨rfl,rfl⟩
        exact found
    exact inside _ _ _ (source h)


def allBlockDefs {slice : Slice} (b : EarlySSABlock slice) : List Fact :=
  paramDefs b.params ++ bodyDefs b.body

def blockScoped {slice : Slice} (b : EarlySSABlock slice) : Prop :=
  ScopedBody (paramDefs b.params) b.body ∧
    ReadListIn (allBlockDefs b) (LegacyRegTerminator.ofSSA b.ending).reads

/-- Fresh block IDs increase. A caller that seeds the counter below a source
head may skip the reserved IDs when allocating an edge block. -/
private inductive BlockAllocation : Nat → List Nat → Nat → Prop where
  | nil (n) : BlockAllocation n [] n
  | cons {lo id rest hi} : lo ≤ id → BlockAllocation (id + 1) rest hi →
      BlockAllocation lo (id :: rest) hi

private theorem BlockAllocation.append {lo mid hi xs ys} (x : BlockAllocation lo xs mid)
    (y : BlockAllocation mid ys hi) : BlockAllocation lo (xs ++ ys) hi := by
  induction x with
  | nil => exact y
  | cons bound _ ih => exact .cons bound (ih y)

private theorem BlockAllocation.bounds {lo ids hi} (x : BlockAllocation lo ids hi) :
    lo ≤ hi ∧ (∀ id ∈ ids, lo ≤ id ∧ id < hi) ∧ ids.Nodup := by
  induction x with
  | nil => simp
  | @cons lo id rest hi bound _ ih =>
    obtain ⟨last,inside,nd⟩ := ih
    refine ⟨by omega, ?_, List.nodup_cons.mpr ⟨fun m => ?_,nd⟩⟩
    · intro k h
      rcases List.mem_cons.mp h with rfl | h
      · exact ⟨bound,last⟩
      · have := inside k h; omega
    · have := (inside id m).1; omega

private structure SegmentScope {slice : Slice} (a : List Fact) (lo blockLo : Nat)
    (s : LoweredSegment slice) : Prop where
  headUses : ScopedBody a s.body
  endingUses : ReadListIn (a ++ bodyDefs s.body) (LegacyRegTerminator.ofSSA s.ending).reads
  extraUses : ∀ b ∈ s.extraBlocks, blockScoped b
  registers : Allocated lo ((bodyDefs s.body ++ s.extraBlocks.flatMap allBlockDefs).map Prod.fst) s.nextReg
  blocks : BlockAllocation blockLo (s.extraBlocks.map fun b => b.id.id) s.nextBlock

private theorem SegmentScope.prepend {slice : Slice} {a} {front : List (Instr slice)} {lo mid blockLo s origins}
    (emit : Emission a front lo mid) (tail : SegmentScope (a ++ bodyDefs front) mid blockLo s) :
    SegmentScope a lo blockLo {s with body := front ++ s.body, boundaryOrigins := origins} := by
  refine ⟨emit.availableUses.append tail.headUses, ?_, tail.extraUses, ?_, tail.blocks⟩
  · simpa only [bodyDefs, List.flatMap_append, List.append_assoc] using tail.endingUses
  · simpa only [bodyDefs, List.flatMap_append, List.map_append, List.append_assoc] using
      emit.allocated.append tail.registers

private theorem StoresIn.emission {slice : Slice} {a} {ops : List (Instr slice)}
    (h : StoresIn a ops) (next : Nat) : Emission a ops next next :=
  ⟨h.uses, by rw [h.noDefs]; exact .nil _⟩

private theorem Emission.stores {slice : Slice} {a xs ys lo mid} (x : Emission (slice := slice) a xs lo mid)
    (y : StoresIn (a ++ bodyDefs xs) ys) : Emission a (xs ++ ys) lo mid := x.append (y.emission mid)

private theorem Emission.single {slice : Slice} {a : List Fact} {o} {inst : LegacySSAInst (EarlyLowering slice)} {lo hi}
    (uses : ∀ f ∈ inst.regUses, f ∈ a) (defs : Allocated lo (inst.defs.map Prod.fst) hi) :
    Emission a [⟨o, inst⟩] lo hi :=
  ⟨.cons uses (.nil _), by simpa only [bodyDefs, List.flatMap_cons, List.flatMap_nil, List.append_nil] using defs⟩

private theorem StoresIn.afterEnv {slice : Slice} {a} {ops : List (Instr slice)} {env}
    (h : StoresIn a ops) (inside : EnvIn (slice := slice) env a) : EnvIn env (a ++ bodyDefs ops) := by
  rw [h.noDefs, List.append_nil]; exact inside

private theorem Emission.readsEnv {slice : Slice} {a ops lo hi env} (_ : Emission (slice := slice) a ops lo hi)
    (inside : EnvIn (slice := slice) env a) : EnvIn env (a ++ bodyDefs ops) :=
  inside.weaken fun _ m => List.mem_append_left _ m

private def fieldDefs (fields : List (FieldId × Sigma (LegacySSAValue EarlyTy))) : List Fact :=
  fields.map fun f => (f.2.2.id, f.2.1)

private theorem edgeBlock_scope {slice : Slice} {g plans fb} {env : EarlySSAEnv slice}
    {edge nr nb e a} (inside : EnvIn env a) (run : lowerEdgeBlock g plans fb env edge nr nb = .ok e) :
    blockScoped e.block ∧ ReadListIn a e.incoming.arguments ∧
    Allocated nr ((allBlockDefs e.block).map Prod.fst) e.nextReg ∧ nb ≤ e.block.id.id := by
  obtain ⟨ops,outgoing,next,body,rfl⟩ := lowerEdgeBlock_result run
  let p := edgePlan (edgeInputs plans edge) env nr
  have insidePlan : EnvIn p.env (paramDefs p.params) := envFromSlots_in _ _
  obtain ⟨opsOk,argsOk⟩ := lowerEdge_emission insidePlan body
  have params : Allocated nr ((paramDefs p.params).map Prod.fst) p.nextReg := allocFreshParams_allocated _ _
  refine ⟨⟨opsOk.availableUses,argsOk⟩,?_,?_,(inputBlock_bound _ nb).1⟩
  · intro arg hm
    obtain ⟨pair,member,rfl⟩ := List.mem_map.mp hm
    exact inside _ _ _ (captureBindings_mem.mp member).2
  · simpa only [LoweredEdge.mkBlock,allBlockDefs,List.map_append,p] using params.append opsOk.allocated

private theorem lowerTerm_scope {slice : Slice} {g plans fb} {env : EarlySSAEnv slice}
    {a nr nb term seg} (inside : EnvIn env a) (run : lowerTerm g plans fb env term nr nb = .ok seg) :
    SegmentScope a nr nb seg := by
  cases lowerTerm_emits run with
  | void | trap => exact ⟨.nil _,nofun,nofun,.nil _,.nil _⟩
  | ret h =>
    obtain ⟨em,rd⟩ := lowerRead_emission inside h
    exact ⟨em.availableUses,(by intro _ m; cases List.mem_singleton.mp m; exact rd),nofun,
      by simpa only [List.flatMap_nil,List.append_nil] using em.allocated,.nil _⟩
  | jump h =>
    obtain ⟨scope,args,regs,bound⟩ := edgeBlock_scope inside h
    refine ⟨.nil _,by simpa [bodyDefs,LegacyRegTerminator.ofSSA,LegacyRegTerminator.reads] using args,?_,?_,.cons bound (.nil _)⟩
    · intro b m; cases List.mem_singleton.mp m; exact scope
    · simpa [bodyDefs] using regs
  | branch ht hy hn =>
    obtain ⟨em,test⟩ := lowerRead_emission inside ht
    obtain ⟨ys,ya,yr,yb⟩ := edgeBlock_scope (em.readsEnv inside) hy
    obtain ⟨ns,na,nr,nb⟩ := edgeBlock_scope (em.readsEnv inside) hn
    refine ⟨em.availableUses,?_,?_,?_,.cons yb (.cons nb (.nil _))⟩
    · intro p m
      rcases List.mem_cons.mp m with rfl | tail
      · exact test
      · exact (List.mem_append.mp tail).elim (ya p) (na p)
    · intro b m
      rcases List.mem_cons.mp m with rfl | m
      · exact ys
      · cases List.mem_singleton.mp m; exact ns
    · simpa only [List.flatMap_cons,List.flatMap_nil,List.append_nil,List.map_append,List.append_assoc]
        using em.allocated.append (yr.append nr)

private theorem destructure_scoped {slice : Slice} {o : Origin} {env : EarlySSAEnv slice} {a}
    {ms lo fs ops after hi} (inside : EnvIn env a)
    (ok : lowerDestructureBindings o env ms lo = .ok (fs, ops, after, hi)) :
    Allocated lo ((fieldDefs fs).map Prod.fst) hi ∧
    StoresIn (a ++ fieldDefs fs) ops ∧ EnvIn after (a ++ fieldDefs fs) := by
  induction ms generalizing env a lo fs ops after hi with
  | nil =>
    cases Except.ok.inj ok
    exact ⟨.nil _, .empty _, by simpa [fieldDefs] using inside⟩
  | cons b rest ih =>
    obtain ⟨f, ty, dest⟩ := b
    unfold lowerDestructureBindings at ok
    cases w : lowerWrite o env dest (.value ⟨lo⟩) with
    | error => simp [w, bind, Except.bind] at ok
    | ok q =>
      obtain ⟨pre, en⟩ := q
      cases t : lowerDestructureBindings o en rest (lo + 1) with
      | error => simp [w, t, bind, Except.bind] at ok
      | ok q =>
        obtain ⟨fields, tail, finalEnv, next⟩ := q
        simp only [w, t, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
        cases ok
        let a' : List Fact := a ++ [(lo, ty)]
        have inA : EnvIn env a' := inside.weaken fun _ m => List.mem_append_left _ m
        have known : ReadIn a' (.value (⟨lo⟩ : LegacySSAValue EarlyTy ty)) := List.mem_append_right _ List.mem_cons_self
        have ⟨front, new⟩ := lowerWrite_scoped inA known w
        have ⟨fresh, later, nextEnv⟩ := ih new t
        refine ⟨.cons fresh, ?_, ?_⟩
        · have allStores := (front.weaken fun _ m => List.mem_append_left (fieldDefs fields) m).append later
          simpa only [fieldDefs, List.map_cons, a', List.append_assoc, List.cons_append, List.nil_append] using allStores
        · simpa only [fieldDefs, List.map_cons, a', List.append_assoc, List.cons_append, List.nil_append] using nextEnv

private theorem readPair_emission {slice : Slice} {env : EarlySSAEnv slice} {a ty fallback}
    {left right : MemoryRead EarlyTy (EarlyLowering slice).literal ty} {ls rs l r n0 n1 n2}
    (inside : EnvIn env a) (hl : lowerRead fallback env left n0 = .ok (ls, l, n1))
    (hr : lowerRead fallback env right n1 = .ok (rs, r, n2)) :
    Emission a (ls ++ rs) n0 n2 ∧
      ReadIn (a ++ bodyDefs (ls ++ rs)) l ∧ ReadIn (a ++ bodyDefs (ls ++ rs)) r := by
  obtain ⟨el, useL⟩ := lowerRead_emission inside hl
  obtain ⟨er, useR⟩ := lowerRead_emission (el.readsEnv inside) hr
  refine ⟨el.append er, useL.weaken ?_, useR.weaken ?_⟩
  · intro f hf
    simpa only [bodyDefs, List.flatMap_append, List.append_assoc] using List.mem_append_left (bodyDefs rs) hf
  · intro f hf; simpa only [bodyDefs, List.flatMap_append, List.append_assoc] using hf

private theorem overflow_emission {slice : Slice} (a : List Fact) (o : Origin) (t : IntTy)
    {l r : SRead (.scalar (.int t))} (lhs : ReadIn a l) (rhs : ReadIn a r) (next : Nat) :
    Emission (slice := slice) a [⟨o, .addWithOverflow t ⟨next⟩ ⟨next + 1⟩ l r⟩] next (next + 2) := by
  apply Emission.single _ (.cons (.cons (.nil _)))
  apply readUses_in
  · intro _ m
    rcases List.mem_cons.mp m with rfl | m
    · exact lhs
    · cases List.mem_singleton.mp m; exact rhs
  · intro _ _ _ m; cases m

private theorem bind_ok {E α β : Type} (m : Except E α) (f : α → Except E β) (b : β) :
    (m >>= f) = .ok b ↔ ∃ a, m = .ok a ∧ f a = .ok b := by
  cases m <;> simp [bind, Except.bind]

private theorem Emission.stores_env {slice : Slice} {a xs ys lo mid} {env : EarlySSAEnv slice}
    (_ : Emission (slice := slice) a xs lo mid) (stores : StoresIn (a ++ bodyDefs xs) ys)
    (inside : EnvIn env (a ++ bodyDefs xs)) : EnvIn env (a ++ bodyDefs (xs ++ ys)) := by
  rw [show bodyDefs (xs ++ ys) = bodyDefs xs ++ bodyDefs ys from List.flatMap_append,
    stores.noDefs, List.append_nil]; exact inside

private theorem EnvIn.forget {slice : Slice} {env : EarlySSAEnv slice} {a} (h : EnvIn env a) (root : PlaceId) :
    EnvIn (fun r => if r = root then none else env r) a := by
  intro x ty r m
  dsimp only at m
  split at m
  · cases m
  · exact h _ _ _ m

private theorem SegmentScope.boundary {slice : Slice} {a lo blockLo} {s : LoweredSegment slice}
    (h : SegmentScope a lo blockLo s) (origins) : SegmentScope a lo blockLo {s with boundaryOrigins := origins} :=
  ⟨h.headUses, h.endingUses, h.extraUses, h.registers, h.blocks⟩

private theorem SegmentScope.mark {slice : Slice} {a lo blockLo} {s : LoweredSegment slice}
    (h : SegmentScope a lo blockLo s) {op : Instr slice} (writes : StoresIn a [op]) :
    SegmentScope a lo blockLo {s with body := op :: s.body} := by
  have h' : SegmentScope (a ++ bodyDefs [op]) lo blockLo s := by rw [writes.noDefs, List.append_nil]; exact h
  exact SegmentScope.prepend (writes.emission lo) h'

private theorem lowerInsts_scope {slice : Slice}
    {classes : AList PlaceId StorageClass} {mGraph : EarlyMemGraph slice} {plans : List (BlockPlan slice)}
    {fallbackOrigin : Option Origin} {env : EarlySSAEnv slice} {a : List Fact}
    {mBody : List (LocatedOp (MemoryInst (EarlyLowering slice)))} {mEnding : MemoryTerm (EarlyLowering slice)}
    {nextReg nextBlock : Nat} {seg : LoweredSegment slice}
    (inside : EnvIn env a)
    (ok : lowerInsts classes mGraph plans fallbackOrigin env mBody mEnding nextReg nextBlock = .ok seg) :
    SegmentScope a nextReg nextBlock seg := by
  induction mBody generalizing env a nextReg nextBlock seg with
  | nil => exact lowerTerm_scope inside ok
  | cons head mPost ih =>
    obtain ⟨mOrigin, mInst⟩ := head
    simp only [lowerInsts] at ok
    cases cls : classifyResidualAdd mInst with
    | malformed => rw [cls] at ok; cases ok
    | residual t dst lhs rhs _ _ _ _ =>
      rw [cls] at ok
      dsimp only at ok
      rw [bind_ok] at ok
      obtain ⟨⟨ls, l, n1⟩, hl, ok⟩ := ok
      rw [bind_ok] at ok
      obtain ⟨⟨rs, r, n2⟩, hr, ok⟩ := ok
      let cont := continuationPlan classes env dst ⟨n2⟩ (n2 + 2)
      have hContRes : ∃ (contStores : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))),
          StoresIn (paramDefs cont.params) contStores ∧
          (do
            let contSeg ← lowerInsts classes mGraph plans fallbackOrigin cont.env mPost mEnding
              cont.nextReg (nextBlock + 2)
            let trapBlock : EarlySSABlock slice :=
              ⟨⟨nextBlock⟩, [], [], .trap .overflow mOrigin, []⟩
            let contBlock : EarlySSABlock slice :=
              ⟨⟨nextBlock + 1⟩, cont.params,
                contStores ++ contSeg.body, contSeg.ending, contSeg.boundaryOrigins⟩
            let addOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) :=
              ⟨mOrigin, .addWithOverflow t ⟨n2⟩ ⟨n2 + 1⟩ l r⟩
            let guardTerm : EarlySSATerm slice :=
              .branch (.value ⟨n2 + 1⟩) ⟨⟨nextBlock⟩, []⟩ ⟨⟨nextBlock + 1⟩, cont.arguments⟩
            return (⟨ls ++ rs ++ [addOp], guardTerm, [],
              trapBlock :: contBlock :: contSeg.extraBlocks, contSeg.nextReg, contSeg.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
        cases hst : dst.storage with
        | virtual =>
          simp only [hst] at ok
          split at ok
          · cases ok
          · exact ⟨[],
              StoresIn.empty _, ok⟩
        | materialized =>
          simp only [hst] at ok
          exact ⟨[⟨mOrigin, .store dst.logical (.value ⟨n2 + 2⟩)⟩],
            .store List.mem_cons_self _, ok⟩
      obtain ⟨stores, sStore, ok⟩ := hContRes
      rw [bind_ok] at ok
      obtain ⟨tail, ht, eq⟩ := ok
      cases Except.ok.inj eq
      let loads := ls ++ rs
      let add : Instr slice := ⟨mOrigin, .addWithOverflow t ⟨n2⟩ ⟨n2+1⟩ l r⟩
      have ⟨eload, rl, rr⟩ := readPair_emission inside hl hr
      have eadd := overflow_emission (slice := slice) (a ++ bodyDefs loads) mOrigin t rl rr n2
      have emitted : Emission a (loads ++ [add]) nextReg (n2+2) := eload.append eadd
      have params := continuation_allocated classes env dst ⟨n2⟩ (n2+2)
      have inCont := continuation_envIn classes env dst ⟨n2⟩ (n2+2)
      have scope := ih inCont ht
      refine ⟨emitted.availableUses, ?_, ?_, ?_, ?_⟩
      · let scopeFacts := a ++ bodyDefs (loads ++ [add])
        have wrapped : (n2, .scalar (.int t)) ∈ scopeFacts := by
          exact List.mem_append_right _ (List.mem_flatMap.mpr
            ⟨add, List.mem_append_right _ List.mem_cons_self, List.mem_cons_self⟩)
        have flag : (n2+1, .scalar .bool) ∈ scopeFacts := by
          exact List.mem_append_right _ (List.mem_flatMap.mpr
            ⟨add, List.mem_append_right _ List.mem_cons_self, .tail _ List.mem_cons_self⟩)
        have forwarded := continuation_argsIn classes env dst (⟨n2⟩ : LegacySSAValue EarlyTy (.scalar (.int t)))
          (n2+2) (emitted.readsEnv inside) wrapped
        intro p h
        rcases List.mem_cons.mp h with rfl | rest
        · exact flag
        · exact forwarded _ rest
      · intro b m
        rcases List.mem_cons.mp m with rfl | m
        · exact ⟨.nil _, (fun _ member => nomatch member)⟩
        rcases List.mem_cons.mp m with rfl | m
        · constructor
          · exact sStore.uses.append (by rw [sStore.noDefs, List.append_nil]; exact scope.headUses)
          · change ReadListIn (paramDefs cont.params ++ bodyDefs (stores ++ tail.body)) _
            rw [show bodyDefs (stores ++ tail.body) = bodyDefs stores ++ bodyDefs tail.body from List.flatMap_append,
              sStore.noDefs, List.nil_append]
            exact scope.endingUses
        · exact scope.extraUses _ m
      · have eq : bodyDefs (stores ++ tail.body) = bodyDefs tail.body := by
          rw [show bodyDefs (stores ++ tail.body) = bodyDefs stores ++ bodyDefs tail.body from List.flatMap_append,
            sStore.noDefs, List.nil_append]
        change Allocated nextReg ((bodyDefs (loads ++ [add]) ++
          (([] ++ []) ++ ((paramDefs cont.params ++ bodyDefs (stores ++ tail.body)) ++
            tail.extraBlocks.flatMap allBlockDefs))).map Prod.fst) _
        simpa only [eq, List.nil_append, List.map_append, List.append_assoc] using
          emitted.allocated.append (params.append scope.registers)
      · exact .cons (Nat.le_refl _) (.cons (Nat.le_refl _) scope.blocks)
    | other hNot =>
      rw [cls] at ok; dsimp only at ok
      cases mInst with
      | bind dst src | assign dst src =>
        rw [bind_ok] at ok
        obtain ⟨⟨loads, r, mid⟩, hr, ok⟩ := ok
        rw [bind_ok] at ok
        obtain ⟨⟨stores, after⟩, hw, ok⟩ := ok
        rw [bind_ok] at ok
        obtain ⟨tail, ht, eq⟩ := ok
        cases Except.ok.inj eq
        have ⟨e, read⟩ := lowerRead_emission inside hr
        have ⟨s, afterIn⟩ := lowerWrite_scoped (e.readsEnv inside) read hw
        exact SegmentScope.prepend (e.stores s) (ih (e.stores_env s afterIn) ht)
      | op dst opcode args checks addresses =>
        rw [bind_ok] at ok
        obtain ⟨⟨loads, rs, mid⟩, ha, ok⟩ := ok
        rw [bind_ok] at ok
        obtain ⟨⟨stores, after⟩, hw, ok⟩ := ok
        rw [bind_ok] at ok
        obtain ⟨tail, ht, eq⟩ := ok
        cases Except.ok.inj eq
        have ⟨e, reads⟩ := lowerArgs_emission inside ha
        let sOp : Instr slice := ⟨mOrigin, .op ⟨mid⟩ opcode rs (addresses.map fun p => ⟨p.1, p.2.logical⟩)⟩
        have added : Emission (a ++ bodyDefs loads) [sOp] mid (mid + 1) :=
          Emission.single (readUses_in _ reads (by intros; contradiction)) (.cons (.nil _))
        have front := e.append added
        have dstIn : ReadIn (a ++ bodyDefs (loads ++ [sOp])) (.value (⟨mid⟩ : LegacySSAValue EarlyTy _)) :=
          List.mem_append_right _ (List.mem_flatMap.mpr ⟨sOp, List.mem_append_right _ List.mem_cons_self, List.mem_cons_self⟩)
        have ⟨s, afterIn⟩ := lowerWrite_scoped (front.readsEnv inside) dstIn hw
        exact SegmentScope.prepend (front.stores s) (ih (front.stores_env s afterIn) ht)
      | beginLifetime place =>
        cases hcls : AList.lookup classes place with
        | none => simp [hcls] at ok
        | some c =>
          simp only [hcls] at ok
          rw [bind_ok] at ok; obtain ⟨tail, ht, eq⟩ := ok
          cases c <;> cases Except.ok.inj eq
          · exact (ih inside ht).boundary _
          · exact (ih inside ht).mark (.single (fun _ m => nomatch m) rfl)
      | endLifetime place =>
        cases hcls : AList.lookup classes place with
        | none => simp [hcls] at ok
        | some c =>
          simp only [hcls] at ok
          rw [bind_ok] at ok; obtain ⟨tail, ht, eq⟩ := ok
          cases c <;> cases Except.ok.inj eq
          · exact (ih (inside.forget place) ht).boundary _
          · exact (ih (inside.forget place) ht).mark (.single (fun _ m => nomatch m) rfl)

      | addWithOverflow t dst flag lhs rhs =>
        rw [bind_ok] at ok; obtain ⟨⟨ls, l, n1⟩, hl, ok⟩ := ok
        rw [bind_ok] at ok; obtain ⟨⟨rs, r, n2⟩, hr, ok⟩ := ok
        rw [bind_ok] at ok; obtain ⟨⟨ws, e1⟩, hw, ok⟩ := ok
        rw [bind_ok] at ok; obtain ⟨⟨fs, e2⟩, hf, ok⟩ := ok
        rw [bind_ok] at ok; obtain ⟨tail, ht, eq⟩ := ok
        cases Except.ok.inj eq
        let add : Instr slice := ⟨mOrigin, .addWithOverflow t ⟨n2⟩ ⟨n2+1⟩ l r⟩
        obtain ⟨loads, rl, rr⟩ := readPair_emission inside hl hr
        have e := loads.append (overflow_emission (slice := slice) _ mOrigin t rl rr n2)
        let a' := a ++ bodyDefs (ls ++ rs ++ [add])
        have useDst : ReadIn a' (.value (⟨n2⟩ : LegacySSAValue EarlyTy (.scalar (.int t)))) :=
          List.mem_append_right _ (List.mem_flatMap.mpr
            ⟨add, List.mem_append_right _ List.mem_cons_self, List.mem_cons_self⟩)
        have useFlag : ReadIn a' (.value (⟨n2+1⟩ : LegacySSAValue EarlyTy (.scalar .bool))) :=
          List.mem_append_right _ (List.mem_flatMap.mpr
            ⟨add, List.mem_append_right _ List.mem_cons_self, .tail _ List.mem_cons_self⟩)
        obtain ⟨writes, in1⟩ := lowerWrite_scoped (e.readsEnv inside) useDst hw
        obtain ⟨flags, in2⟩ := lowerWrite_scoped in1 useFlag hf
        have stores := writes.append flags
        have ready := ih (e.stores_env stores in2) ht
        have eqBody : ls ++ rs ++ [add] ++ ws ++ fs ++ tail.body =
            ((ls ++ rs ++ [add]) ++ (ws ++ fs)) ++ tail.body := by simp only [List.append_assoc]
        change SegmentScope a nextReg nextBlock {tail with body := ls ++ rs ++ [add] ++ ws ++ fs ++ tail.body}
        rw [eqBody]
        exact SegmentScope.prepend (e.stores stores) ready
      | @destructure ty src bindings =>
        have finish (agg : LegacySSAAggregate EarlyTy ty) (known : ∀ v, agg = .register v → (v.id, ty) ∈ a)
            (h : (do
              let (fields, stores, en, nr) ← lowerDestructureBindings mOrigin env bindings nextReg
              let tail ← lowerInsts classes mGraph plans fallbackOrigin en mPost mEnding nr nextBlock
              return (⟨⟨mOrigin, .destructure agg fields⟩ :: (stores ++ tail.body),
                tail.ending, tail.boundaryOrigins, tail.extraBlocks, tail.nextReg, tail.nextBlock⟩ : LoweredSegment slice)) = .ok seg) :
            SegmentScope a nextReg nextBlock seg := by
          rw [bind_ok] at h; obtain ⟨⟨fields, stores, en, nr⟩, hd, h⟩ := h
          rw [bind_ok] at h; obtain ⟨tail, ht, eq⟩ := h; cases Except.ok.inj eq
          obtain ⟨fresh, writes, afterIn⟩ := destructure_scoped inside hd
          let inst : Instr slice := ⟨mOrigin, .destructure agg fields⟩
          have em : Emission a [inst] nextReg nr := by
            apply Emission.single _ fresh
            cases agg with
            | materialized p => intro _ m; cases m
            | register v => intro _ m; cases List.mem_singleton.mp m; exact known _ rfl
          have eq : bodyDefs [inst] = fieldDefs fields := List.append_nil _
          rw [← eq] at writes afterIn
          exact SegmentScope.prepend (em.stores writes) (ih (em.stores_env writes afterIn) ht)
        cases hs : src.storage with
        | virtual =>
          simp only [hs] at ok
          split at ok
          · cases ok
          · cases lu : lookupTyped env src.logical.root ty with
            | none => simp only [lu] at ok; cases ok
            | some r =>
              cases r with
              | literal lit => simp only [lu] at ok; cases ok
              | value v =>
                simp only [lu] at ok
                exact finish (.register v) (fun _ e => by cases e; exact inside _ _ _ (lookupTyped_eq_some_iff.mp lu)) ok
        | materialized =>
          simp only [hs] at ok
          exact finish (.materialized _) (fun _ e => nomatch e) ok
      | call callee dst args checks =>
        rw [bind_ok] at ok
        obtain ⟨⟨loads, rs, mid⟩, hr, ok⟩ := ok
        obtain ⟨e, reads⟩ := lowerOperands_emission inside hr
        cases dst with
        | none =>
          dsimp only [bind, Except.bind, pure, Except.pure] at ok
          split at ok
          · cases ok
          · rename_i tail ht
            cases Except.ok.inj ok
            let call : Instr slice := ⟨mOrigin, .call callee none rs⟩
            have emitted : Emission (a ++ bodyDefs loads) [call] mid mid :=
              Emission.single (readUses_in _ reads (by intros; contradiction)) (.nil _)
            have front := e.append emitted
            have tailProof := ih (front.readsEnv inside) ht
            simpa only [List.append_nil] using SegmentScope.prepend front tailProof (origins := tail.boundaryOrigins)
        | some dst =>
          obtain ⟨ty, dest⟩ := dst
          cases w : lowerWrite mOrigin env dest (.value ⟨mid⟩) with
          | error => simp [w, bind, Except.bind] at ok
          | ok q =>
            obtain ⟨stores, after⟩ := q
            simp only [w, bind, Except.bind, pure, Except.pure] at ok
            split at ok
            · cases ok
            · rename_i tail ht
              cases Except.ok.inj ok
              let call : Instr slice := ⟨mOrigin, .call callee (some ⟨ty, ⟨mid⟩⟩) rs⟩
              have emitted : Emission (a ++ bodyDefs loads) [call] mid (mid + 1) :=
                Emission.single (readUses_in _ reads (by intros; contradiction)) (.cons (.nil _))
              have front := e.append emitted
              have result : ReadIn (a ++ bodyDefs (loads ++ [call])) (.value (⟨mid⟩ : LegacySSAValue EarlyTy ty)) :=
                List.mem_append_right _ (List.mem_flatMap.mpr
                  ⟨call, List.mem_append_right _ List.mem_cons_self, List.mem_cons_self⟩)
              have ⟨writes, new⟩ := lowerWrite_scoped (front.readsEnv inside) result w
              exact SegmentScope.prepend (front.stores writes) (ih (front.stores_env writes new) ht)

/-- The block view used by the declarative register formation judgment. -/
def normalizedBlocks {slice : Slice} (entry : BlockId) (blocks : List (EarlySSABlock slice)) :
    LegacyNormalizedCFG (EarlyLowering slice) :=
  ⟨entry, blocks.map fun b => ⟨b.id, b.params, b.body, LegacyRegTerminator.ofSSA b.ending, b.boundaryOrigins⟩⟩

/-- The uniqueness and register-use obligations for a single normalized SSA graph. -/
structure GraphRegisterScope {slice : Slice} (g : LegacyNormalizedCFG (EarlyLowering slice)) : Prop where
  nodes : (g.blocks.map Block.id).Nodup
  definitions : (List.map Prod.fst (functionDefTable g)).Nodup
  endingUses : ∀ b ∈ g.blocks, ∀ use ∈ b.ending.regUses,
    ∃ site, AList.lookup (functionDefTable g) use.1 = some (use.2, site) ∧
      site.DominatesUse (g.blocks.map Block.id)
        (g.blocks.flatMap fun b => b.ending.successors.map fun e => (b.id, e.target)) g.entry ⟨b.id, .term⟩
  bodyUses : ∀ b ∈ g.blocks, ∀ p ∈ b.body.zipIdx, ∀ use ∈ p.1.instruction.regUses,
    ∃ site, AList.lookup (functionDefTable g) use.1 = some (use.2, site) ∧
      site.DominatesUse (g.blocks.map Block.id)
        (g.blocks.flatMap fun b => b.ending.successors.map fun e => (b.id, e.target)) g.entry ⟨b.id, .inst p.2⟩

theorem normalizedBlocks_registerIds {slice : Slice} (entry : BlockId) (blocks : List (EarlySSABlock slice)) :
    List.map Prod.fst (functionDefTable (normalizedBlocks entry blocks)) =
      (blocks.flatMap allBlockDefs).map Prod.fst := by
  have zip (body : List (Instr slice)) (i : Nat) :
      (body.zipIdx i).flatMap (fun p => p.1.instruction.defs.map Prod.fst) = (bodyDefs body).map Prod.fst := by
    induction body generalizing i with
    | nil => rfl
    | cons op ops ih =>
      simp only [List.zipIdx_cons, List.flatMap_cons, bodyDefs, List.map_append]
      rw [ih]
      rfl
  simp only [functionDefTable, normalizedBlocks, List.map_flatMap, List.flatMap_map, List.map_append]
  congr 1
  funext b
  simp only [allBlockDefs, paramDefs, List.map_append, List.map_map, Function.comp_def]
  exact congrArg (_ ++ ·) (zip b.body 0)

theorem registerScope_of_blocks {slice : Slice} (entry : BlockId) (blocks : List (EarlySSABlock slice))
    (nodes : (blocks.map Block.id).Nodup) (ids : ((blocks.flatMap allBlockDefs).map Prod.fst).Nodup)
    (uses : ∀ b ∈ blocks, blockScoped b) : GraphRegisterScope (normalizedBlocks entry blocks) := by
  refine ⟨by simpa [normalizedBlocks, List.map_map, Function.comp_def] using nodes, ?_, ?_, ?_⟩
  · rwa [normalizedBlocks_registerIds]
  · intro b hb use used
    obtain ⟨blk, mem, rfl⟩ := List.mem_map.mp hb
    exact term_dominance _ (by rwa [normalizedBlocks_registerIds]) _ hb (termUses_in _ (uses _ mem).2 _ used)
  · intro b hb p get use used
    obtain ⟨blk, mem, rfl⟩ := List.mem_map.mp hb
    exact instruction_dominance _ (by rwa [normalizedBlocks_registerIds]) _ hb (uses _ mem).1
      (List.mem_zipIdx_iff_getElem?.mp get) used


private def plannedIds {slice : Slice} (plans : List (BlockPlan slice)) (b : EarlyMemBlock slice) : List Nat :=
  ((lookupPlan plans b.id).map fun plan => (paramDefs plan.params).map Prod.fst).getD []

private theorem allocatedPlans {slice : Slice} (g : EarlyMemGraph slice) (nd : (g.blocks.toList.map Block.id).Nodup) :
    Allocated 0 (g.blocks.toList.flatMap (plannedIds (computeBlockPlans g).1)) (computeBlockPlans g).2 := by
  have loop (bs : List (EarlyMemBlock slice)) (n : Nat) (unique : (bs.map Block.id).Nodup)
      (same : ∀ b ∈ bs, lookupPlan (computeBlockPlans g).1 b.id =
        lookupPlan (buildBlockPlansAux g bs n).1 b.id) :
      Allocated n (bs.flatMap (plannedIds (computeBlockPlans g).1)) (buildBlockPlansAux g bs n).2 := by
    induction bs generalizing n with
    | nil => exact .nil _
    | cons b bs ih =>
      have hp : lookupPlan (computeBlockPlans g).1 b.id = some (makePlan g b n).1 := by
        rw [same b List.mem_cons_self]
        simp [lookupPlan, buildBlockPlansAux, makePlan_id]
      have tail := ih (makePlan g b n).2 (List.nodup_cons.mp unique).2 (by
        intro blk m
        have ne : b.id ≠ blk.id := fun e => (List.nodup_cons.mp unique).1 (e ▸ List.mem_map_of_mem m)
        simpa [buildBlockPlansAux, lookupPlan, makePlan_id, ne] using same blk (.tail _ m))
      simpa only [List.flatMap_cons, plannedIds, hp, Option.map_some, Option.getD_some, buildBlockPlansAux] using
        (makePlan_allocated g b n).append tail
  exact loop _ 0 nd (fun _ _ => rfl)

private theorem permCollect {α} (a b c d : List α) :
    (a ++ b ++ (c ++ d)).Perm ((a ++ c) ++ (b ++ d)) := by
  simpa only [List.append_assoc] using ((List.perm_append_comm (l₁ := b) (l₂ := c)).append_right d).append_left a

private structure GraphAllocation {slice : Slice} (plans : List (BlockPlan slice)) (src : List (EarlyMemBlock slice))
    (dst : List (EarlySSABlock slice)) (r0 b0 r1 b1 : Nat) : Prop where
  reads : ∀ b ∈ dst, blockScoped b
  registers : ∃ ids, Allocated r0 ids r1 ∧
    ((dst.flatMap allBlockDefs).map Prod.fst).Perm (src.flatMap (plannedIds plans) ++ ids)
  blocks : ∃ ids, BlockAllocation b0 ids b1 ∧
    (dst.map (fun b => b.id.id)).Perm (src.map (fun b => b.id.id) ++ ids)

private theorem lowerBlocks_allocation {slice : Slice} {classes : AList PlaceId StorageClass} {g : EarlyMemGraph slice}
    {plans : List (BlockPlan slice)} {fallback} {src : List (EarlyMemBlock slice)}
    {dst : List (EarlySSABlock slice)} {r0 b0 r1 b1}
    (known : ∀ b ∈ src, ∀ plan, lookupPlan plans b.id = some plan → EnvIn plan.env (paramDefs plan.params))
    (ok : lowerBlocks classes g plans fallback src r0 b0 = .ok (dst, r1, b1)) :
    GraphAllocation plans src dst r0 b0 r1 b1 := by
  induction src generalizing r0 b0 dst with
  | nil =>
    cases Except.ok.inj ok
    exact ⟨(fun _ m => nomatch m), ⟨[], .nil _, .nil⟩, ⟨[], .nil _, .nil⟩⟩
  | cons b rest ih =>
    simp only [lowerBlocks] at ok
    cases hp : lookupPlan plans b.id with
    | none => simp only [hp] at ok; cases ok
    | some plan =>
      simp only [hp] at ok
      rw [bind_ok] at ok
      obtain ⟨seg,hs,ok⟩ := ok
      rw [bind_ok] at ok
      obtain ⟨⟨others, endReg, endBlock⟩, tail, eq⟩ := ok
      cases Except.ok.inj eq
      have sc := lowerInsts_scope (known b List.mem_cons_self plan hp) hs
      have restScope := ih (fun blk mem => known blk (.tail _ mem)) tail
      obtain ⟨rs, ar, pr⟩ := restScope.registers
      obtain ⟨bs, ab, pb⟩ := restScope.blocks
      refine ⟨?_, ?_, ?_⟩
      · intro blk m
        rcases List.mem_cons.mp m with rfl | m
        · exact ⟨sc.headUses,sc.endingUses⟩
        · rcases List.mem_append.mp m with first | later
          · exact sc.extraUses _ first
          · exact restScope.reads _ later
      · let emitted := (bodyDefs seg.body ++ seg.extraBlocks.flatMap allBlockDefs).map Prod.fst
        refine ⟨emitted ++ rs, sc.registers.append ar, ?_⟩
        have h := ((pr.append_left emitted).append_left ((paramDefs plan.params).map Prod.fst)).trans
          (by simpa only [List.append_assoc] using (permCollect ((paramDefs plan.params).map Prod.fst) emitted (rest.flatMap (plannedIds plans)) rs))
        simpa only [List.flatMap_cons, List.flatMap_append, List.map_append, List.append_assoc, plannedIds, hp,
          Option.getD_some, Option.map_some, allBlockDefs, emitted] using h
      · let more := seg.extraBlocks.map fun b => b.id.id
        refine ⟨more ++ bs, sc.blocks.append ab, ?_⟩
        have h := (pb.append_left more).trans (by simpa only [List.nil_append, List.append_assoc] using (permCollect [] more (rest.map (fun b => b.id.id)) bs))
        simpa only [List.map_cons, List.map_append, List.cons_append, more] using h.cons b.id.id


private theorem blockId_nodup {α} (bs : List α) (f : α → BlockId) :
    (bs.map (fun b => (f b).id)).Nodup ↔ (bs.map f).Nodup := by
  induction bs with
  | nil => simp
  | cons b bs ih =>
    simp only [List.map_cons, List.nodup_cons, ih]
    constructor <;> intro ⟨fresh, rest⟩ <;> refine ⟨?_, rest⟩
    · intro m
      obtain ⟨b', hb, eq⟩ := List.mem_map.mp m
      exact fresh (List.mem_map.mpr ⟨b', hb, congrArg BlockId.id eq⟩)
    · intro m
      obtain ⟨b', hb, eq⟩ := List.mem_map.mp m
      exact fresh (List.mem_map.mpr ⟨b', hb, (by cases h : f b'; cases h' : f b; exact congrArg BlockId.mk (by simpa only [h, h'] using eq))⟩)

/-- The two allocation passes reserve disjoint ranges for planned parameters and
generated definitions. Each overflow expansion also reserves block IDs beyond the
largest source block ID. -/
private theorem graphAllocation_of_lowerBlocks {slice : Slice} {classes : AList PlaceId StorageClass}
    {g : EarlyMemGraph slice} {fallback} {dst : List (EarlySSABlock slice)} {r1 b1}
    (nd : (g.blocks.toList.map Block.id).Nodup)
    (ok : lowerBlocks classes g (computeBlockPlans g).1 fallback g.blocks.toList (computeBlockPlans g).2
      (g.blocks.toList.foldl (fun n b => max n (b.id.id + 1)) 0) = .ok (dst, r1, b1)) :
    GraphAllocation (computeBlockPlans g).1 g.blocks.toList dst (computeBlockPlans g).2
      (g.blocks.toList.foldl (fun n b => max n (b.id.id + 1)) 0) r1 b1 := by
  exact lowerBlocks_allocation (by
    intro b m plan found
    obtain ⟨first, hp⟩ := lookupPlan_buildBlockPlansAux (g := g) nd m 0
    change lookupPlan (buildBlockPlansAux g g.blocks.toList 0).1 b.id = some plan at found
    rw [hp] at found
    cases Option.some.inj found
    exact makePlan_envIn g b first) ok

theorem registerScope_of_lowerBlocks {slice : Slice} {classes : AList PlaceId StorageClass}
    {g : EarlyMemGraph slice} {fallback} {dst : List (EarlySSABlock slice)} {r1 b1}
    (nd : (g.blocks.toList.map Block.id).Nodup)
    (ok : lowerBlocks classes g (computeBlockPlans g).1 fallback g.blocks.toList (computeBlockPlans g).2
      (g.blocks.toList.foldl (fun n b => max n (b.id.id + 1)) 0) = .ok (dst, r1, b1)) :
    GraphRegisterScope (normalizedBlocks g.entry dst) := by
  have all := graphAllocation_of_lowerBlocks nd ok
  obtain ⟨rs, allocated, perm⟩ := all.registers
  obtain ⟨bs, generated, blockPerm⟩ := all.blocks
  apply registerScope_of_blocks _ _ _ (perm.nodup_iff.mpr (((allocatedPlans g nd).append allocated).bounds.2.2)) all.reads
  apply (blockId_nodup dst Block.id).mp
  apply blockPerm.nodup_iff.mpr
  refine List.nodup_append.mpr ⟨(blockId_nodup _ _).mpr nd, generated.bounds.2.2, ?_⟩
  intro n mem k member
  obtain ⟨b, inside, rfl⟩ := List.mem_map.mp mem
  have lt := (inputBlock_bound g.blocks.toList 0).2 b inside
  have le := (generated.bounds.2.1 k member).1
  exact Nat.ne_of_lt (Nat.lt_of_lt_of_le lt le)


theorem prologueScope {slice : Slice} {classes : AList PlaceId StorageClass} {g : EarlyMemGraph slice}
    {fb dst nr nb entry pro} (nd : (g.blocks.toList.map Block.id).Nodup)
    (run : lowerBlocks classes g (computeBlockPlans g).1 fb g.blocks.toList (computeBlockPlans g).2
      (g.blocks.toList.foldl (fun n b => max n (b.id.id + 1)) 0) = .ok (dst,nr,nb))
    (pr : lowerPrologue entry fb nr nb = .ok pro) :
    GraphRegisterScope (normalizedBlocks pro.id (pro :: dst)) ∧
      ∀ m ∈ g.blocks.toList, pro.id ≠ m.id := by
  obtain ⟨pid,pars,stores,jump,_⟩ := lowerPrologue_result pr
  have all := graphAllocation_of_lowerBlocks nd run
  obtain ⟨rs,allocated,perm⟩ := all.registers
  obtain ⟨bs,generated,bperm⟩ := all.blocks
  have fresh (m) (h : m ∈ g.blocks.toList) : m.id.id < nb :=
    Nat.lt_of_lt_of_le ((inputBlock_bound _ 0).2 m h) generated.bounds.1
  have bFresh : pro.id ∉ dst.map Block.id := by
    rintro h
    obtain ⟨b,hb,eq⟩ := List.mem_map.mp h
    have hit := bperm.mem_iff.mp (List.mem_map_of_mem (f := fun b => b.id.id) hb)
    rw [eq,pid] at hit
    rcases List.mem_append.mp hit with old | new
    · obtain ⟨m,hm,num⟩ := List.mem_map.mp old
      exact (Nat.ne_of_lt (fresh m hm)) num
    · exact (Nat.lt_irrefl _) (generated.bounds.2.1 _ new).2
  have oldScope := registerScope_of_lowerBlocks nd run
  have nodes : (dst.map Block.id).Nodup := by
    simpa [normalizedBlocks,List.map_map,Function.comp_def] using oldScope.nodes
  have readArgs : ReadListIn (paramDefs pro.params) (paramReads (slice := slice) pro.params) := by
    intro a hit
    obtain ⟨v,h,rfl⟩ := List.mem_map.mp hit
    exact List.mem_map_of_mem (f := fun p => (p.2.id,p.1)) h
  have st := paramStores_scoped stores readArgs
  have pd : allBlockDefs pro = paramDefs pro.params := by simp only [allBlockDefs, st.noDefs,List.append_nil]
  have alloc := allocFreshParams_allocated (entry.params.map Sigma.fst) nr
  rw [← pars] at alloc
  have regs := ((allocatedPlans g nd).append allocated).bounds
  refine ⟨registerScope_of_blocks _ _ (List.nodup_cons.mpr ⟨bFresh,nodes⟩) ?_ ?_,?_⟩
  · simp only [List.flatMap_cons,List.map_append,pd]
    apply List.nodup_append.mpr
    refine ⟨alloc.bounds.2.2,perm.nodup_iff.mpr regs.2.2,?_⟩
    intro i hi j hj
    have lo := (alloc.bounds.2.1 i hi).1
    have lt := (regs.2.1 j (perm.mem_iff.mp hj)).2
    omega
  · intro b hb
    rcases List.mem_cons.mp hb with rfl | h
    · refine ⟨st.uses,?_⟩
      rw [pd,jump]
      intro a ha
      obtain ⟨⟨param,arg⟩,hpair,found⟩ := List.mem_filterMap.mp ha
      change (if param.2.storage == .virtual then some arg else none) = some a at found
      split at found <;> try contradiction
      cases Option.some.inj found
      exact readArgs _ (List.of_mem_zip hpair).2
    · exact all.reads b h
  · intro m hm eq
    exact (Nat.ne_of_lt (fresh m hm)) (congrArg BlockId.id (eq.symm.trans pid))

end Concrete.Memory.ReferenceSSA
