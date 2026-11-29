import Concrete.Memory.ReferenceSSAContinuations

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
private abbrev Instr (slice : Slice) := LocatedOp (SSAInst (EarlyLowering slice))
private abbrev SRead (ty : EarlyTy) := SSARead EarlyTy (Literal EarlyTy) ty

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

private def ReadIn (available : List Fact) {ty : EarlyTy} : SRead ty → Prop
  | .literal _ => True
  | .value v => (v.id, ty) ∈ available

private def EnvIn {slice : Slice} (env : EarlySSAEnv slice) (available : List Fact) : Prop :=
  ∀ root ty r, env root = some ⟨ty, r⟩ → ReadIn available r

private theorem ReadIn.weaken {a b : List Fact} {ty} {r : SRead ty} (h : ReadIn a r)
    (more : ∀ f ∈ a, f ∈ b) : ReadIn b r := by
  cases r with | literal => trivial | value v => exact more _ h

private theorem EnvIn.weaken {slice : Slice} {env : EarlySSAEnv slice} {a b}
    (h : EnvIn env a) (more : ∀ f ∈ a, f ∈ b) : EnvIn env b :=
  fun root ty r m => (h root ty r m).weaken more

private theorem EnvIn.set {slice : Slice} {env : EarlySSAEnv slice} {a root ty} {r : SRead ty}
    (h : EnvIn env a) (rd : ReadIn a r) : EnvIn (env.set root ⟨ty, r⟩) a := by
  intro x t q member
  unfold SSAEnv.set at member
  split at member
  · cases Option.some.inj member; exact rd
  · exact h _ _ _ member

private def paramDefs (ps : List (Sigma (SSAValue EarlyTy))) : List Fact :=
  ps.map fun v => (v.2.id, v.1)

theorem allocFreshParams_allocated (types : List EarlyTy) (next : Nat) :
    Allocated next ((paramDefs (allocFreshParams types next).1).map Prod.fst)
      (allocFreshParams types next).2 := by
  induction types generalizing next with
  | nil => exact .nil _
  | cons ty ts ih => exact .cons (ih (next + 1))

private theorem envFromSlots_in {slice : Slice} (slots : List (PlaceId × EarlyTy))
    (params : List (Sigma (SSAValue EarlyTy))) :
    EnvIn (envFromSlots (slice := slice) slots params) (paramDefs params) := by
  induction slots generalizing params with
  | nil => intro _ _ _ h; cases h
  | cons hd tl ih =>
    cases params with
    | nil => intro _ _ _ h; cases h
    | cons p ps =>
      exact ((ih ps).weaken (fun _ h => .tail _ h)).set (List.mem_cons_self)

private theorem SSAEnv.bindParams_in {slice : Slice} {env : EarlySSAEnv slice} {a}
    (h : EnvIn env a) (params : List (Sigma (MemoryPlace EarlyTy)))
    (reads : List (Sigma (SRead))) (rs : ∀ p ∈ reads, ReadIn a p.2) :
    EnvIn (SSAEnv.bindParams env params reads) a := by
  induction params generalizing reads with
  | nil => exact h
  | cons p ps ih =>
    cases reads with
    | nil => exact h
    | cons r rest =>
      change EnvIn (match p.2.storage with
        | .virtual => (SSAEnv.bindParams env ps rest).set p.2.logical.root r
        | .materialized => SSAEnv.bindParams env ps rest) a
      have tail := ih rest (fun _ hm => rs _ (.tail _ hm))
      cases p.2.storage with
      | virtual => exact tail.set (rs _ List.mem_cons_self)
      | materialized => exact tail

theorem makePlan_allocated {slice : Slice} (g : EarlyMemGraph slice) (b : EarlyMemBlock slice) (next : Nat) :
    Allocated next ((paramDefs (makePlan g b next).1.params).map Prod.fst) (makePlan g b next).2 := by
  unfold makePlan
  split <;> exact allocFreshParams_allocated _ _

private theorem makePlan_envIn {slice : Slice} (g : EarlyMemGraph slice) (b : EarlyMemBlock slice) (next : Nat) :
    EnvIn (makePlan g b next).1.env (paramDefs (makePlan g b next).1.params) := by
  unfold makePlan
  split
  · apply SSAEnv.bindParams_in (env := SSAEnv.empty) (fun _ _ _ m => by cases m)
    intro _ m
    obtain ⟨_, h, rfl⟩ := List.mem_map.mp m
    exact List.mem_map_of_mem h
  · exact envFromSlots_in _ _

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
  Block (Sigma (SSAValue EarlyTy)) (Instr slice) (RegTerminator (EarlyLowering slice))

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
theorem instruction_dominance {slice : Slice} (g : NormalizedCFG (EarlyLowering slice))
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

theorem term_dominance {slice : Slice} (g : NormalizedCFG (EarlyLowering slice))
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


private def ReadListIn (a : List Fact) (reads : List (Sigma SRead)) : Prop :=
  ∀ p ∈ reads, ReadIn a p.2

private theorem readUses_in {slice : Slice} {a : List Fact} (inst : SSAInst (EarlyLowering slice))
    (reads : ReadListIn a inst.reads)
    (aggregate : ∀ {ty} {v : SSAValue EarlyTy ty} {fields},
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

private theorem termUses_in {slice : Slice} {a : List Fact} (term : RegTerminator (EarlyLowering slice))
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

private theorem StoresIn.single {slice : Slice} {a o} {i : SSAInst (EarlyLowering slice)}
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
          split at ok
          · split at ok
            · cases Except.ok.inj ok; exact ⟨whole, eq ▸ vals⟩
            · cases ok
          · cases gather : gatherSlotArgs (SSAEnv.bindParams env m.params args) plan.virtSlots with
            | error => simp [gather] at ok
            | ok rs =>
              simp only [gather, pure, Except.pure, Except.ok.injEq] at ok; cases ok
              exact ⟨whole, eq ▸ gatherSlotArgs_in (SSAEnv.bindParams_in
                (inside.weaken (fun _ h => List.mem_append_left _ h)) _ _ vals) gather⟩


private theorem lowerTerm_emission {slice : Slice} {env : EarlySSAEnv slice} {a g plans o term lo ops se hi}
    (inside : EnvIn env a) (ok : lowerTerm g plans o env term lo = .ok (ops, se, hi)) :
    Emission a ops lo hi ∧ ReadListIn (a ++ bodyDefs ops) (RegTerminator.ofSSA se).reads := by
  unfold lowerTerm at ok
  cases term with
  | invalid => cases ok
  | trap => cases Except.ok.inj ok; exact ⟨.empty _ _, (fun _ m => nomatch m)⟩
  | ret value =>
    cases value with
    | none => cases Except.ok.inj ok; exact ⟨.empty _ _, (fun _ m => nomatch m)⟩
    | some p =>
      cases h : lowerRead o env p.2 lo with
      | error => simp [h, bind, Except.bind] at ok
      | ok v =>
        obtain ⟨front, r, mid⟩ := v
        simp only [h, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok; cases ok
        obtain ⟨em, rd⟩ := lowerRead_emission inside h
        exact ⟨em, fun _ m => List.mem_singleton.mp m ▸ rd⟩
  | jump edge =>
    cases h : lowerEdge g plans o env edge lo with
    | error => simp [h, bind, Except.bind] at ok
    | ok v =>
      obtain ⟨front, edge', mid⟩ := v
      simp only [h, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok; cases ok
      exact lowerEdge_emission inside h
  | branch test yes no =>
    cases h : lowerRead o env test lo with
    | error => simp [h, bind, Except.bind] at ok
    | ok v =>
      obtain ⟨ls, r, nr⟩ := v
      cases y : lowerEdge g plans o env yes nr with
      | error => simp [h, y, bind, Except.bind] at ok
      | ok q =>
        obtain ⟨ys, ye, ny⟩ := q
        cases n : lowerEdge g plans o env no ny with
        | error => simp [h, y, n, bind, Except.bind] at ok
        | ok q =>
          obtain ⟨ns, ne, nn⟩ := q
          simp only [h, y, n, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok; cases ok
          obtain ⟨l, lr⟩ := lowerRead_emission inside h
          obtain ⟨ey, yr⟩ := lowerEdge_emission (inside.weaken (fun _ m => List.mem_append_left (bodyDefs ls) m)) y
          obtain ⟨en, zr⟩ := lowerEdge_emission (inside.weaken (fun _ m => List.mem_append_left (bodyDefs (ls ++ ys)) m)) n
          refine ⟨(l.append ey).append en, ?_⟩
          intro p m
          rcases List.mem_cons.mp m with rfl | m
          · apply lr.weaken
            intro f hf
            simpa only [bodyDefs, List.flatMap_append, List.append_assoc] using
              List.mem_append_left (bodyDefs ys ++ bodyDefs ns) hf
          · rcases List.mem_append.mp m with m | m
            · apply (yr _ m).weaken
              intro f hf
              simpa only [bodyDefs, List.flatMap_append, List.append_assoc] using
                List.mem_append_left (bodyDefs ns) hf
            · apply (zr _ m).weaken
              intro f hf
              simpa only [bodyDefs, List.flatMap_append, List.append_assoc] using hf

private theorem continuation_allocated {slice : Slice} (classes : AList PlaceId StorageClass)
    (env : EarlySSAEnv slice) {ty} (dst : MemoryPlace EarlyTy ty) (v : SSAValue EarlyTy ty) (next : Nat) :
    let c := continuationPlan classes env dst v next
    Allocated next ((paramDefs c.params).map Prod.fst) c.nextReg :=
  .cons (allocFreshParams_allocated _ _)

private theorem continuation_envIn {slice : Slice} (classes : AList PlaceId StorageClass)
    (env : EarlySSAEnv slice) {ty} (dst : MemoryPlace EarlyTy ty) (v : SSAValue EarlyTy ty) (next : Nat) :
    let c := continuationPlan classes env dst v next
    EnvIn c.env (paramDefs c.params) := by
  cases h : dst.storage <;> simp only [continuationPlan, h, ↓reduceIte, reduceCtorEq]
  · exact EnvIn.set (EnvIn.weaken (envFromSlots_in _ _) (fun _ m => .tail _ m)) List.mem_cons_self
  · exact EnvIn.weaken (envFromSlots_in _ _) (fun _ m => .tail _ m)

private theorem continuation_argsIn {slice : Slice} (classes : AList PlaceId StorageClass)
    (env : EarlySSAEnv slice) {a ty} (dst : MemoryPlace EarlyTy ty) (v : SSAValue EarlyTy ty) (next : Nat)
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

end Concrete.Memory.ReferenceSSA
