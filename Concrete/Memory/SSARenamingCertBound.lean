import Concrete.Memory.SSARenamingSpike

/-!
# Runtime soundness of the definite-binding certificate (IR1 spike, unsealed)

`MemoryGraph.DefinitelyBound` is a static certificate: for each block it names the typed roots
bound on arrival (`incomingBindings`), and each block's binding scan (`BindingEvent.after`)
says which roots are bound after a prefix of the block. This file proves that the certificate
is sound for `Memory` runs:

- `CertBound mem q`: every virtual root that the scan says is bound at `q`'s point is live,
  initialized, has a value, and its type reaches the scanned type by a field path
  (`VBound`). This holds in the running frame, and in each saved caller frame, for the scan up
  to the call's argument reads (the destination is written on return).
- `CertBound.initial`: it holds at `Memory.Initial` (the entry block's incoming set is empty,
  `DefinitelyBound.start_empty`).
- `CertBound.step`: every `Memory.Step` preserves it. Instructions follow their
  `bindingEvents`, transfers use `DefinitelyBound.route`, a call starts the callee at its
  entry (a binding start), and a return writes the caller's destination.
- `CertBound.carried`: at a jump, every root of the target's incoming set is bound after the
  argument reads. This discharges the carried-root hypothesis of the edge clause.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section CertBound

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

local instance instTyDecEqCert : DecidableEq language.operands.Ty := language.typeDecidableEq

/-! ## The runtime meaning of "bound" -/

/-- Static: `t` is the type of `r`, or of a field path inside it. A field write records the
field's type in the binding scan. -/
def TypeReach (mem : Memory lang profile) (fn : FnId) (r : PlaceId) (t : language.operands.Ty) : Prop :=
  ∃ path : List FieldId,
    (do let rt ← mem.rootType fn r; path.foldlM language.fieldType rt) = some t

/-- A root is bound at type `t` in a frame: live, initialized, with a value, of a type that
reaches `t`. -/
def VBound (mem : Memory lang profile) (f : MemoryFrame language.operands.Val)
    (r : PlaceId) (t : language.operands.Ty) : Prop :=
  r ∈ f.live ∧ r ∈ f.initialized ∧ (AList.lookup f.virtualValues r).isSome ∧ TypeReach mem f.frame r t

/-- Every virtual root an abstract environment `A` calls bound is bound in the frame. -/
def Holds (mem : Memory lang profile) (f : MemoryFrame language.operands.Val)
    (A : PlaceId → language.operands.Ty → Prop) : Prop :=
  ∀ r t, A r t → mem.classAt f.frame r = some .virtual → VBound mem f r t

/-- The certificate's incoming set at block `b` of `fn`. -/
def certIncoming (mem : Memory lang profile) (fn : FnId) (b : BlockId) :
    PlaceId → language.operands.Ty → Prop :=
  fun r t => ∃ g, mem.graphAt fn = some g ∧ (r, t) ∈ g.incomingBindings language.operands.isCopy b

/-- The binding events of block `b` before instruction `i`: the parameter writes (in the
scan's order), then the first `i` instructions. -/
def prefixEvents (b : MemoryBlock lang) (i : Nat) : List (BindingEvent language.operands.Ty) :=
  b.params.reverse.flatMap (fun p => MemoryPlace.bindingWrites p.2) ++
    (b.body.take i).flatMap (fun op => op.instruction.bindingEvents language.operands.isCopy)

/-- The block a frame is in. -/
def frameBlock (mem : Memory lang profile) (f : MemoryFrame language.operands.Val) :
    Option (MemoryBlock lang) := do
  let g ← mem.graphAt f.frame
  g.blocks.find? (·.id == f.block)

/-- The running frame: the scan up to its instruction holds. -/
def FrameCert (mem : Memory lang profile) (f : MemoryFrame language.operands.Val) : Prop :=
  ∀ b, frameBlock mem f = some b →
    Holds mem f (BindingEvent.after (certIncoming mem f.frame f.block) (prefixEvents b f.instruction))

/-- The binding events of a call's (or return's, or edge's) operand reads. -/
def operandEvents (args : List (Sigma (MemoryRead language.operands.Ty lang.literal))) :
    List (BindingEvent language.operands.Ty) :=
  args.flatMap fun p => p.2.bindingEvents

/-- A saved caller frame: it is just past a call with this continuation's destination, and the
scan up to the call's argument reads holds. The destination is written on return. -/
def CallerCert (mem : Memory lang profile)
    (c : MemoryContinuation language.operands.Ty language.operands.Val) : Prop :=
  ∃ b op callee args checks, frameBlock mem c.caller = some b ∧ 0 < c.caller.instruction ∧
    b.body[c.caller.instruction - 1]? = some op ∧
    op.instruction = .call callee c.destination args checks ∧
    Holds mem c.caller (BindingEvent.after (certIncoming mem c.caller.frame c.caller.block)
      (prefixEvents b (c.caller.instruction - 1) ++ operandEvents args))

/-- **The reachable-state invariant of the certificate**, for the running frame and every saved
caller frame. -/
structure CertBound (mem : Memory lang profile) (q : MemoryRegisters language profile) : Prop where
  current : FrameCert mem q.toMemoryFrame
  callers : ∀ c ∈ q.callers, CallerCert mem c

/-! ## The scan's single events -/

theorem after_nil (A : PlaceId → language.operands.Ty → Prop) : BindingEvent.after A [] = A := rfl

theorem after_cons (A : PlaceId → language.operands.Ty → Prop) (e : BindingEvent language.operands.Ty)
    (es : List (BindingEvent language.operands.Ty)) :
    BindingEvent.after A (e :: es) = BindingEvent.after (BindingEvent.after A [e]) es := by
  rw [← BindingEvent.after_append]; rfl

theorem after_read (A : PlaceId → language.operands.Ty → Prop) (x : PlaceId) (tx : language.operands.Ty) :
    BindingEvent.after A [.read x tx] = A := rfl

theorem after_write {A : PlaceId → language.operands.Ty → Prop} {x : PlaceId} {tx : language.operands.Ty}
    {r : PlaceId} {t : language.operands.Ty} (h : BindingEvent.after A [.write x tx] r t) :
    (x = r ∧ tx = t) ∨ (x ≠ r ∧ A r t) := by
  change (if x = r then tx = t else A r t) at h
  by_cases hx : x = r
  · simp only [hx, ↓reduceIte] at h; exact Or.inl ⟨hx, h⟩
  · simp only [hx, ↓reduceIte] at h; exact Or.inr ⟨hx, h⟩

theorem after_forget {A : PlaceId → language.operands.Ty → Prop} {x : PlaceId}
    {r : PlaceId} {t : language.operands.Ty} (h : BindingEvent.after A [.forget x] r t) :
    x ≠ r ∧ A r t := by
  change (if x = r then False else A r t) at h
  by_cases hx : x = r
  · simp only [hx, ↓reduceIte] at h
  · simp only [hx, ↓reduceIte] at h; exact ⟨hx, h⟩

theorem bindingWrites_virtual {ty : language.operands.Ty} (l : Place language.operands.Ty ty) :
    MemoryPlace.bindingWrites (⟨l, .virtual⟩ : MemoryPlace language.operands.Ty ty) = [.write l.root ty] := rfl

theorem bindingWrites_materialized {ty : language.operands.Ty} (l : Place language.operands.Ty ty) :
    MemoryPlace.bindingWrites (⟨l, .materialized⟩ : MemoryPlace language.operands.Ty ty) = [] := rfl

/-- After a list of writes, a root the scan calls bound was written at that type, or was bound
before. This holds in any write order. -/
theorem after_writes_cases :
    ∀ (ws : List (Sigma (MemoryPlace language.operands.Ty))) (A : PlaceId → language.operands.Ty → Prop)
      (r : PlaceId) (t : language.operands.Ty),
      BindingEvent.after A (ws.flatMap fun p => MemoryPlace.bindingWrites p.2) r t →
      (∃ p ∈ ws, p.2.storage = .virtual ∧ p.2.logical.root = r ∧ p.1 = t) ∨ A r t
  | [], _, _, _, h => Or.inr h
  | ⟨ty, ⟨l, cls⟩⟩ :: ws, A, r, t, h => by
    rw [List.flatMap_cons, BindingEvent.after_append] at h
    rcases after_writes_cases ws _ r t h with ⟨p, hp, hv⟩ | h
    · exact Or.inl ⟨p, List.mem_cons_of_mem _ hp, hv⟩
    · cases cls with
      | virtual =>
        rcases after_write h with ⟨rfl, rfl⟩ | ⟨_, h⟩
        · exact Or.inl ⟨_, List.mem_cons_self, rfl, rfl, rfl⟩
        · exact Or.inr h
      | materialized => exact Or.inr h

/-- The operand events of an instruction's argument list. -/
def argsEvents : {tys : List language.operands.Ty} →
    Args (MemoryRead language.operands.Ty lang.literal) tys → List (BindingEvent language.operands.Ty)
  | _, .nil => []
  | _, .cons r rs => r.bindingEvents ++ argsEvents rs

theorem op_bindingEvents {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    (dst : MemoryPlace language.operands.Ty ty) (f : lang.operation opcode types ty)
    (args : Args (MemoryRead language.operands.Ty lang.literal) types) (checks : List OperationCheck)
    (addrs : List (Sigma (MemoryPlace language.operands.Ty))) (isCopy : language.operands.Ty → Bool) :
    (MemoryInst.op dst f args checks addrs).bindingEvents isCopy =
      argsEvents args ++ MemoryPlace.bindingWrites dst := by
  simp only [MemoryInst.bindingEvents]
  congr 1
  clear f
  induction args with
  | nil => rfl
  | cons r rs ih => exact congrArg (r.bindingEvents ++ ·) ih

/-! ## Frames that only grow -/

/-- Same frame, and every root outside `P` that was live, initialized or valued stays so. -/
def GrowsBut (f f' : MemoryFrame language.operands.Val) (P : PlaceId → Prop) : Prop :=
  f'.frame = f.frame ∧ ∀ r, ¬ P r →
    (r ∈ f.live → r ∈ f'.live) ∧ (r ∈ f.initialized → r ∈ f'.initialized) ∧
    ((AList.lookup f.virtualValues r).isSome → (AList.lookup f'.virtualValues r).isSome)

abbrev Grows (f f' : MemoryFrame language.operands.Val) : Prop := GrowsBut f f' fun _ => False

theorem GrowsBut.refl (f : MemoryFrame language.operands.Val) (P : PlaceId → Prop) : GrowsBut f f P :=
  ⟨rfl, fun _ _ => ⟨id, id, id⟩⟩

theorem GrowsBut.trans {f g h : MemoryFrame language.operands.Val} {P : PlaceId → Prop}
    (h1 : GrowsBut f g P) (h2 : GrowsBut g h P) : GrowsBut f h P :=
  ⟨h2.1.trans h1.1, fun r hr =>
    ⟨fun x => (h2.2 r hr).1 ((h1.2 r hr).1 x), fun x => (h2.2 r hr).2.1 ((h1.2 r hr).2.1 x),
      fun x => (h2.2 r hr).2.2 ((h1.2 r hr).2.2 x)⟩⟩

theorem GrowsBut.weaken {f g : MemoryFrame language.operands.Val} {P Q : PlaceId → Prop}
    (h : GrowsBut f g P) (hPQ : ∀ r, P r → Q r) : GrowsBut f g Q :=
  ⟨h.1, fun r hr => h.2 r (fun hp => hr (hPQ r hp))⟩

theorem VBound.grow {mem : Memory lang profile} {f f' : MemoryFrame language.operands.Val}
    {P : PlaceId → Prop} (hG : GrowsBut f f' P) {r : PlaceId} {t : language.operands.Ty}
    (hr : ¬ P r) (h : VBound mem f r t) : VBound mem f' r t := by
  obtain ⟨hl, hi, hv, hT⟩ := h
  obtain ⟨hF, hR⟩ := hG
  exact ⟨(hR r hr).1 hl, (hR r hr).2.1 hi, (hR r hr).2.2 hv, hF ▸ hT⟩

theorem Holds.grow {mem : Memory lang profile} {f f' : MemoryFrame language.operands.Val}
    {A : PlaceId → language.operands.Ty → Prop} (hG : Grows f f') (h : Holds mem f A) :
    Holds mem f' A := fun r t hA hC =>
  (h r t hA (hG.1 ▸ hC)).grow hG (fun x => x)

theorem Holds.mono {mem : Memory lang profile} {f : MemoryFrame language.operands.Val}
    {A B : PlaceId → language.operands.Ty → Prop} (h : Holds mem f A) (hAB : ∀ r t, B r t → A r t) :
    Holds mem f B := fun r t hB hC => h r t (hAB r t hB) hC

/-- `Holds` reads only the frame's function, live and initialized sets and values. -/
theorem Holds.congr {mem : Memory lang profile} {f f' : MemoryFrame language.operands.Val}
    {A : PlaceId → language.operands.Ty → Prop} (h : Holds mem f A) (hF : f'.frame = f.frame)
    (hL : f'.live = f.live) (hI : f'.initialized = f.initialized) (hV : f'.virtualValues = f.virtualValues) :
    Holds mem f' A :=
  h.grow ⟨hF, fun _ _ => ⟨fun x => hL ▸ x, fun x => hI ▸ x, fun x => hV ▸ x⟩⟩

/-! ## Saved caller frames that only change in addressed values -/

/-- A saved caller frame changed only in what `CallerCert` does not read. -/
def ContSame (c c' : MemoryContinuation language.operands.Ty language.operands.Val) : Prop :=
  c'.destination = c.destination ∧ c'.caller.frame = c.caller.frame ∧ c'.caller.block = c.caller.block ∧
    c'.caller.instruction = c.caller.instruction ∧ c'.caller.live = c.caller.live ∧
    c'.caller.initialized = c.caller.initialized ∧ c'.caller.virtualValues = c.caller.virtualValues

def CallersSub (cs cs' : List (MemoryContinuation language.operands.Ty language.operands.Val)) : Prop :=
  ∀ c' ∈ cs', ∃ c ∈ cs, ContSame c c'

theorem CallersSub.refl (cs : List (MemoryContinuation language.operands.Ty language.operands.Val)) :
    CallersSub cs cs := fun c hc => ⟨c, hc, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩

theorem CallersSub.trans {a b c : List (MemoryContinuation language.operands.Ty language.operands.Val)}
    (h1 : CallersSub a b) (h2 : CallersSub b c) : CallersSub a c := by
  intro z hz
  obtain ⟨y, hy, h⟩ := h2 z hz
  obtain ⟨x, hx, h'⟩ := h1 y hy
  exact ⟨x, hx, h.1.trans h'.1, h.2.1.trans h'.2.1, h.2.2.1.trans h'.2.2.1, h.2.2.2.1.trans h'.2.2.2.1,
    h.2.2.2.2.1.trans h'.2.2.2.2.1, h.2.2.2.2.2.1.trans h'.2.2.2.2.2.1,
    h.2.2.2.2.2.2.trans h'.2.2.2.2.2.2⟩

theorem frameBlock_congr {mem : Memory lang profile} {f f' : MemoryFrame language.operands.Val}
    (hF : f'.frame = f.frame) (hB : f'.block = f.block) : frameBlock mem f' = frameBlock mem f := by
  unfold frameBlock; rw [hF, hB]

theorem CallerCert.same {mem : Memory lang profile}
    {c c' : MemoryContinuation language.operands.Ty language.operands.Val}
    (h : CallerCert mem c) (hS : ContSame c c') : CallerCert mem c' := by
  obtain ⟨hD, hF, hB, hI, hL, hIn, hV⟩ := hS
  obtain ⟨b, op, callee, args, checks, hb, hpos, hop, hcall, hH⟩ := h
  refine ⟨b, op, callee, args, checks, (frameBlock_congr hF hB).trans hb, hI ▸ hpos, hI ▸ hop,
    hD ▸ hcall, ?_⟩
  rw [hF, hB, hI]
  exact hH.congr hF hL hIn hV

theorem callers_sub_cert {mem : Memory lang profile}
    {cs cs' : List (MemoryContinuation language.operands.Ty language.operands.Val)}
    (hS : CallersSub cs cs') (h : ∀ c ∈ cs, CallerCert mem c) : ∀ c ∈ cs', CallerCert mem c := by
  intro c' hc'
  obtain ⟨c, hc, hs⟩ := hS c' hc'
  exact (h c hc).same hs

/-! ## Sub-operations of a step -/

/-- The context a frame-local sub-operation keeps: the running function, block and instruction,
and the saved caller frames up to addressed values. -/
def Ctx (s s' : MemoryRegisters language profile) : Prop :=
  s'.frame = s.frame ∧ s'.block = s.block ∧ s'.instruction = s.instruction ∧
    s'.resourceExhausted = s.resourceExhausted ∧ CallersSub s.callers s'.callers

theorem Ctx.refl (s : MemoryRegisters language profile) : Ctx s s :=
  ⟨rfl, rfl, rfl, rfl, CallersSub.refl _⟩

theorem Ctx.trans {a b c : MemoryRegisters language profile} (h1 : Ctx a b) (h2 : Ctx b c) : Ctx a c :=
  ⟨h2.1.trans h1.1, h2.2.1.trans h1.2.1, h2.2.2.1.trans h1.2.2.1, h2.2.2.2.1.trans h1.2.2.2.1,
    h1.2.2.2.2.trans h2.2.2.2.2⟩

theorem Ctx.of_eq {s s' : MemoryRegisters language profile} (hF : s'.frame = s.frame)
    (hB : s'.block = s.block) (hI : s'.instruction = s.instruction) (hC : s'.callers = s.callers)
    (hE : s'.resourceExhausted = s.resourceExhausted := by rfl) :
    Ctx s s' := ⟨hF, hB, hI, hE, hC ▸ CallersSub.refl _⟩

/-- A sub-operation with binding events `es`: it keeps the context, and moves the scan by `es`. -/
def EvStep (mem : Memory lang profile) (es : List (BindingEvent language.operands.Ty))
    (s s' : MemoryRegisters language profile) : Prop :=
  Ctx s s' ∧ ∀ A, Holds mem s.toMemoryFrame A → Holds mem s'.toMemoryFrame (BindingEvent.after A es)

theorem EvStep.trans {mem : Memory lang profile} {es1 es2 : List (BindingEvent language.operands.Ty)}
    {a b c : MemoryRegisters language profile} (h1 : EvStep mem es1 a b) (h2 : EvStep mem es2 b c) :
    EvStep mem (es1 ++ es2) a c :=
  ⟨h1.1.trans h2.1, fun A hA => by rw [BindingEvent.after_append]; exact h2.2 _ (h1.2 A hA)⟩

theorem EvStep.nil_of_grows {mem : Memory lang profile} {s s' : MemoryRegisters language profile}
    (hC : Ctx s s') (hG : Grows s.toMemoryFrame s'.toMemoryFrame) : EvStep mem [] s s' :=
  ⟨hC, fun _ hA => hA.grow hG⟩

theorem loadValue_valid {mem : Memory lang profile} {s : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    (h : mem.loadValue s p = some v) : mem.classAt s.frame p.logical.root = some p.storage := by
  unfold Memory.loadValue at h
  split at h
  · unfold Memory.loadBacking at h
    by_cases hv : mem.validPlace s p = true
    · unfold Memory.validPlace at hv
      exact (of_decide_eq_true hv).1
    · simp [hv] at h
  · cases h

theorem readValue_evStep {mem : Memory lang profile} {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (h : mem.readValue s rd = some (v, s')) :
    EvStep mem rd.bindingEvents s s' := by
  cases rd with
  | literal lit =>
    rw [Memory.readLiteral_eq] at h
    obtain ⟨_, _, h⟩ := Option.map_eq_some_iff.mp h
    cases (Prod.mk.inj h).2
    exact ⟨Ctx.refl _, fun _ hA => hA⟩
  | copy p =>
    obtain rfl := ((Memory.copyRead_iff mem s p v s').mp h).2.2.2
    obtain ⟨l, cls⟩ := p
    cases cls <;> exact ⟨Ctx.refl _, fun _ hA => hA⟩
  | move p =>
    simp only [Memory.readValue, bind, Option.bind] at h
    cases ho : Own.move (mem.ownerView s p.logical.root ty .owned).1
        (mem.ownerView s p.logical.root ty .owned).2 <;>
      cases hv : mem.loadValue s p <;> simp only [ho, hv] at h <;> try contradiction
    have hCls := loadValue_valid hv
    obtain ⟨l, cls⟩ := p
    split at h
    · obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj h)
      refine ⟨Ctx.refl _, fun A hA => ?_⟩
      cases cls with
      | virtual =>
        change Holds mem _ (BindingEvent.after A [.read l.root ty, .forget l.root])
        rw [after_cons, after_read]
        exact fun r t hr hc => hA r t (after_forget hr).2 hc
      | materialized => exact hA
    · obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj h)
      refine ⟨Ctx.refl _, fun A hA => ?_⟩
      cases cls with
      | virtual =>
        change Holds mem _ (BindingEvent.after A [.read l.root ty, .forget l.root])
        rw [after_cons, after_read]
        intro r t hr hc
        obtain ⟨hne, hr⟩ := after_forget hr
        obtain ⟨hl, hi, hv, hT⟩ := hA r t hr hc
        exact ⟨hl, (List.mem_erase_of_ne (Ne.symm hne)).mpr hi,
          by rw [alist_lookup_erase_ne hne]; exact hv, hT⟩
      | materialized =>
        intro r t hr hc
        have hne : l.root ≠ r := fun e => by subst e; rw [hCls] at hc; cases hc
        obtain ⟨hl, hi, hv, hT⟩ := hA r t hr hc
        exact ⟨hl, (List.mem_erase_of_ne (Ne.symm hne)).mpr hi,
          by rw [alist_lookup_erase_ne hne]; exact hv, hT⟩

theorem readOperands_evStep {mem : Memory lang profile} :
    ∀ {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {s s' : MemoryRegisters language profile} {vs : List language.operands.Val},
      mem.readOperands args s = some (vs, s') → EvStep mem (operandEvents args) s s'
  | [], s, s', vs, h => by
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨_, rfl⟩ := h
    exact ⟨Ctx.refl _, fun _ hA => hA⟩
  | ⟨_, rd⟩ :: rest, s, s', vs, h => by
    simp only [Memory.readOperands, bind, Option.bind] at h
    cases h1 : mem.readValue s rd with
    | none => simp [h1] at h
    | some p1 =>
      obtain ⟨v, s1⟩ := p1
      simp only [h1] at h
      cases h2 : mem.readOperands rest s1 with
      | none => simp [h2] at h
      | some p2 =>
        obtain ⟨vs', s2⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨_, rfl⟩ := h
        exact (readValue_evStep h1).trans (readOperands_evStep h2)

theorem readArgs_evStep {mem : Memory lang profile} :
    ∀ {tys : List language.operands.Ty} {args : Args (MemoryRead language.operands.Ty lang.literal) tys}
      {s s' : MemoryRegisters language profile} {vs : List language.operands.Val},
      mem.readArgs args s = some (vs, s') → EvStep mem (argsEvents args) s s'
  | _, .nil, s, s', vs, h => by
    simp only [Memory.readArgs, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨_, rfl⟩ := h
    exact ⟨Ctx.refl _, fun _ hA => hA⟩
  | _, .cons rd rest, s, s', vs, h => by
    simp only [Memory.readArgs, bind, Option.bind] at h
    cases h1 : mem.readValue s rd with
    | none => simp [h1] at h
    | some p1 =>
      obtain ⟨v, s1⟩ := p1
      simp only [h1] at h
      cases h2 : mem.readArgs rest s1 with
      | none => simp [h2] at h
      | some p2 =>
        obtain ⟨vs', s2⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨_, rfl⟩ := h
        exact (readValue_evStep h1).trans (readArgs_evStep h2)

theorem writeValue_grows {mem : Memory lang profile} {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {c : Nat} (h : mem.writeValue s p v c = some s') :
    Ctx s s' ∧ Grows s.toMemoryFrame s'.toMemoryFrame ∧ p.logical.root ∈ s'.live ∧
      p.logical.root ∈ s'.initialized ∧
      (p.storage = .virtual → (AList.lookup s'.virtualValues p.logical.root).isSome) := by
  unfold Memory.writeValue at h
  dsimp only at h
  by_cases hG : (!s.live.contains p.logical.root || !mem.mayInitialize s p c) = true
  · simp only [hG, ↓reduceIte] at h; cases h
  have hG' := Bool.eq_false_iff.mpr hG
  simp only [hG', Bool.false_eq_true, ↓reduceIte] at h
  have hLive : p.logical.root ∈ s.live := by
    simp only [Bool.or_eq_false_iff, Bool.not_eq_eq_eq_not] at hG'
    exact List.contains_iff_mem.mp (by simpa using hG'.1)
  cases hA : mem.authorizeWrite s p c with
  | none => rw [hA] at h; cases h
  | some owners =>
    rw [hA] at h
    simp only [bind, Option.bind] at h
    have hMW : Grows s.toMemoryFrame (Memory.markWritten s p owners).toMemoryFrame ∧
        p.logical.root ∈ (Memory.markWritten s p owners).initialized := by
      refine ⟨⟨rfl, fun r _ => ⟨id, fun hi => ?_, id⟩⟩, ?_⟩
      · simp only [Memory.markWritten]
        split
        · exact hi
        · exact List.mem_cons_of_mem _ hi
      · simp only [Memory.markWritten]
        split
        · rename_i hc; exact List.contains_iff_mem.mp hc
        · exact List.mem_cons_self
    obtain ⟨l, cls⟩ := p
    cases cls with
    | virtual =>
      dsimp only at h
      cases hR : Memory.replaceLocal (language := language)
          (Memory.markWritten s ⟨l, .virtual⟩ owners).virtualValues l v with
      | none => rw [hR] at h; cases h
      | some t =>
        rw [hR] at h
        simp only [pure, Option.some.injEq] at h
        subst h
        have hT : ∃ st, t = (l.root, st) :: AList.erase (Memory.markWritten s ⟨l, .virtual⟩ owners).virtualValues l.root := by
          unfold Memory.replaceLocal at hR
          simp only [bind, Option.bind, pure] at hR
          split at hR
          · exact ⟨_, (Option.some.inj hR).symm⟩
          · cases hb : AList.lookup (Memory.markWritten s ⟨l, .virtual⟩ owners).virtualValues l.root with
            | none => rw [hb] at hR; cases hR
            | some b =>
              rw [hb] at hR
              dsimp only at hR
              cases hf : language.replaceField b l.path v with
              | none => rw [hf] at hR; cases hR
              | some st =>
                rw [hf] at hR
                dsimp only at hR
                exact ⟨st, (Option.some.inj hR).symm⟩
        obtain ⟨st, rfl⟩ := hT
        refine ⟨Ctx.of_eq rfl rfl rfl rfl, ⟨rfl, fun r _ => ⟨id, (hMW.1.2 r id).2.1, fun hv => ?_⟩⟩,
          hLive, hMW.2, fun _ => by simp [AList.lookup]⟩
        by_cases hr : l.root = r
        · subst hr; simp [AList.lookup]
        · rw [alist_lookup_cons_ne hr, alist_lookup_erase_ne hr]; exact hv
    | materialized =>
      dsimp only at h
      split at h
      · cases hR : Memory.replaceLocal (language := language)
            (Memory.markWritten s ⟨l, .materialized⟩ owners).zeroValues l v with
        | none => rw [hR] at h; cases h
        | some t =>
          rw [hR] at h
          simp only [pure, Option.some.injEq] at h
          subst h
          exact ⟨Ctx.of_eq rfl rfl rfl rfl, hMW.1, hLive, hMW.2, fun h => nomatch h⟩
      · cases hrg : mem.rangeAt (Memory.markWritten s ⟨l, .materialized⟩ owners) l with
        | none => rw [hrg] at h; cases h
        | some rg =>
          rw [hrg] at h
          simp only at h
          cases hbr : Memory.byteRuns profile.memoryTarget ty v with
          | none => rw [hbr] at h; cases h
          | some runs =>
            rw [hbr] at h
            simp only at h
            cases hsr : Memory.storeRuns profile.memoryTarget c rg runs
                (Memory.markWritten s ⟨l, .materialized⟩ owners).bytes with
            | none => rw [hsr] at h; cases h
            | some bs =>
              rw [hsr] at h
              simp only [pure, Option.some.injEq] at h
              subst h
              exact ⟨Ctx.of_eq rfl rfl rfl rfl, hMW.1, hLive, hMW.2, fun h => nomatch h⟩

/-- A write binds its root at its type, and keeps every other binding. -/
theorem writes_evStep {mem : Memory lang profile} {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {c : Nat} (h : mem.Writes s p v s' c) :
    EvStep mem (MemoryPlace.bindingWrites p) s s' ∧ Grows s.toMemoryFrame s'.toMemoryFrame ∧
      (p.storage = .virtual → VBound mem s'.toMemoryFrame p.logical.root ty) := by
  obtain ⟨⟨hValid, _⟩, _, hW, _⟩ := h
  obtain ⟨hC, hG, hL, hI, hV⟩ := writeValue_grows hW
  have hReach : TypeReach mem s.frame p.logical.root ty := by
    unfold Memory.validPlace at hValid
    exact ⟨_, (of_decide_eq_true hValid).2⟩
  have hBound : p.storage = .virtual → VBound mem s'.toMemoryFrame p.logical.root ty :=
    fun hs => ⟨hL, hI, hV hs, hC.1 ▸ hReach⟩
  refine ⟨⟨hC, fun A hA => ?_⟩, hG, hBound⟩
  obtain ⟨l, cls⟩ := p
  cases cls with
  | virtual =>
    rw [bindingWrites_virtual]
    intro r t hr hc
    rcases after_write hr with ⟨rfl, rfl⟩ | ⟨_, hr⟩
    · exact hBound rfl
    · exact (hA r t hr (hG.1 ▸ hc)).grow hG (fun x => x)
  | materialized =>
    rw [bindingWrites_materialized]
    exact hA.grow hG

theorem begins_grows {mem : Memory lang profile} {s s' : MemoryRegisters language profile}
    {root : PlaceId} {c : Nat} (h : mem.Begins s root s' c) :
    Ctx s s' ∧ Grows s.toMemoryFrame s'.toMemoryFrame := by
  rcases h.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;>
    exact ⟨Ctx.of_eq rfl rfl rfl rfl, rfl, fun _ _ => ⟨List.mem_cons_of_mem _, id, id⟩⟩

theorem ends_core {mem : Memory lang profile} {s st : MemoryRegisters language profile} {root : PlaceId}
    (hF : st.frame = s.frame) (hB : st.block = s.block) (hI : st.instruction = s.instruction)
    (hC : st.callers = s.callers) (hL : st.live = s.live.erase root)
    (hIn : st.initialized = s.initialized.erase root)
    (hV : st.virtualValues = AList.erase s.virtualValues root)
    (hE : st.resourceExhausted = s.resourceExhausted) : EvStep mem [.forget root] s st := by
  refine ⟨Ctx.of_eq hF hB hI hC hE, fun A hA r t hr hc => ?_⟩
  obtain ⟨hne, hr⟩ := after_forget hr
  exact (hA r t hr (hF ▸ hc)).grow (P := (· = root))
    ⟨hF, fun r hr => ⟨fun hl => hL ▸ (List.mem_erase_of_ne hr).mpr hl,
      fun hi => hIn ▸ (List.mem_erase_of_ne hr).mpr hi,
      fun hv => by rw [hV, alist_lookup_erase_ne (Ne.symm hr)]; exact hv⟩⟩
    (fun e => hne e.symm)

theorem ends_evStep {mem : Memory lang profile} {s s' : MemoryRegisters language profile}
    {root : PlaceId} (h : mem.Ends s root s') : EvStep mem [.forget root] s s' := by
  rcases h.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;>
    exact ends_core rfl rfl rfl rfl rfl rfl rfl rfl

theorem endLocals_ctx {mem : Memory lang profile} {rs : List PlaceId}
    {s s' : MemoryRegisters language profile} (h : mem.EndLocals rs s s') : Ctx s s' := by
  induction h with
  | nil _ => exact Ctx.refl _
  | cons h1 _ ih => exact (ends_evStep h1).1.trans ih

/-- Writing parameters: the context is kept, nothing is unbound, and each virtual parameter is
bound at its type. -/
theorem writeParams_grows {mem : Memory lang profile} {c : Nat} :
    ∀ {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
      {s s' : MemoryRegisters language profile} {ex : Bool},
      mem.WriteParams ps vs s s' ex c → ex = false →
      Ctx s s' ∧ Grows s.toMemoryFrame s'.toMemoryFrame ∧
        ∀ p ∈ ps, p.2.storage = .virtual → VBound mem s'.toMemoryFrame p.2.logical.root p.1 := by
  intro ps vs s s' ex h hex
  induction h with
  | nil _ => exact ⟨Ctx.refl _, GrowsBut.refl _ _, fun _ h => nomatch h⟩
  | @cons ty place _ _ _ st started stored _ _ _ hStart hW _ ih =>
    obtain ⟨hC2, hG2, hB2⟩ := ih hex
    have hS : Ctx st started ∧ Grows st.toMemoryFrame started.toMemoryFrame := by
      split at hStart
      · subst hStart; exact ⟨Ctx.refl _, GrowsBut.refl _ _⟩
      · exact begins_grows hStart
    obtain ⟨⟨hC1, _⟩, hG1, hB1⟩ := writes_evStep hW
    refine ⟨hS.1.trans (hC1.trans hC2), hS.2.trans (hG1.trans hG2), fun p hp hv => ?_⟩
    rcases List.mem_cons.mp hp with rfl | hp
    · exact (hB1 hv).grow hG2 (fun x => x)
    · exact hB2 p hp hv
  | exhausted _ => cases hex

/-- Parameter writes in any scan order: a root the scan calls bound after them was written or
was bound before. -/
theorem writeParams_holds {mem : Memory lang profile} {c : Nat}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s s' : MemoryRegisters language profile} (h : mem.WriteParams ps vs s s' false c)
    {A : PlaceId → language.operands.Ty → Prop} (hA : Holds mem s.toMemoryFrame A)
    {ws : List (Sigma (MemoryPlace language.operands.Ty))} (hws : ∀ p ∈ ws, p ∈ ps) :
    Holds mem s'.toMemoryFrame
      (BindingEvent.after A (ws.flatMap fun p => MemoryPlace.bindingWrites p.2)) := by
  obtain ⟨hC, hG, hB⟩ := writeParams_grows h rfl
  intro r t hr hc
  rcases after_writes_cases ws A r t hr with ⟨p, hp, hv, rfl, rfl⟩ | hr
  · exact hB p (hws p hp) hv
  · exact (hA r t hr (hC.1 ▸ hc)).grow hG (fun x => x)

theorem writeParams_evStep {mem : Memory lang profile} {c : Nat}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s s' : MemoryRegisters language profile} (h : mem.WriteParams ps vs s s' false c) :
    EvStep mem (ps.flatMap fun p => MemoryPlace.bindingWrites p.2) s s' :=
  ⟨(writeParams_grows h rfl).1, fun _ hA => writeParams_holds h hA (fun _ hp => hp)⟩

theorem prepareAddresses_ctx (s : MemoryRegisters language profile)
    (addrs : List (Sigma (MemoryPlace language.operands.Ty))) :
    let p := Memory.prepareAddresses s addrs
    p.frame = s.frame ∧ p.block = s.block ∧ p.instruction = s.instruction ∧ p.callers = s.callers ∧
      p.live = s.live ∧ p.initialized = s.initialized ∧ p.virtualValues = s.virtualValues ∧
      p.resourceExhausted = s.resourceExhausted := by
  unfold Memory.prepareAddresses
  induction addrs generalizing s with
  | nil => exact ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
  | cons a rest ih =>
    simp only [List.foldl_cons]
    split
    · exact ih s
    · exact ih { s with
        addressIds := (a.2.logical.root, ⟨s.nextAddressId⟩) :: s.addressIds,
        nextAddressId := s.nextAddressId + 1 }

theorem prepareAddresses_evStep {mem : Memory lang profile} (s : MemoryRegisters language profile)
    (addrs : List (Sigma (MemoryPlace language.operands.Ty))) :
    EvStep mem [] s (Memory.prepareAddresses s addrs) := by
  obtain ⟨hF, hB, hI, hC, hL, hIn, hV, hE⟩ := prepareAddresses_ctx s addrs
  exact ⟨Ctx.of_eq hF hB hI hC hE, fun _ hA => hA.congr hF hL hIn hV⟩

/-- A physical operation (`logical = false`) changes only zero-size addressed values. -/
theorem applyOperation_evStep {mem : Memory lang profile} (s : MemoryRegisters language profile)
    (st : OperationStore language.operands.Val) :
    EvStep mem [] s (Memory.applyOperation s false st) := by
  refine EvStep.nil_of_grows ⟨rfl, rfl, rfl, rfl, fun c' hc' => ?_⟩ ⟨rfl, fun _ _ => ⟨id, id, id⟩⟩
  simp only [Memory.applyOperation, List.mem_map] at hc'
  obtain ⟨c, hc, rfl⟩ := hc'
  exact ⟨c, hc, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩

theorem paramOutcome_false {mem : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s s' : MemoryRegisters language profile} (h : mem.ParamOutcome ps vs s s' false) :
    mem.WriteParams ps vs s s' false := by
  simpa only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte] using h

/-! ## Instruction steps -/

theorem EvStep.cast {mem : Memory lang profile} {es es' : List (BindingEvent language.operands.Ty)}
    {s s' : MemoryRegisters language profile} (h : EvStep mem es s s') (he : es = es') :
    EvStep mem es' s s' := he ▸ h

/-- An instruction step: the same function and block, the next instruction, and the scan moved by
the instruction's events. -/
def AdvStep (mem : Memory lang profile) (es : List (BindingEvent language.operands.Ty))
    (s n : MemoryRegisters language profile) : Prop :=
  n.frame = s.frame ∧ n.block = s.block ∧ n.instruction = s.instruction + 1 ∧
    CallersSub s.callers n.callers ∧
    ∀ A, Holds mem s.toMemoryFrame A → Holds mem n.toMemoryFrame (BindingEvent.after A es)

theorem EvStep.adv {mem : Memory lang profile} {es : List (BindingEvent language.operands.Ty)}
    {s m n : MemoryRegisters language profile} (h : EvStep mem es s m)
    (hF : n.frame = m.frame) (hB : n.block = m.block) (hI : n.instruction = m.instruction + 1)
    (hC : n.callers = m.callers) (hL : n.live = m.live) (hIn : n.initialized = m.initialized)
    (hV : n.virtualValues = m.virtualValues) : AdvStep mem es s n :=
  ⟨hF.trans h.1.1, hB.trans h.1.2.1, hI.trans (congrArg (· + 1) h.1.2.2.1), hC ▸ h.1.2.2.2.2,
    fun A hA => (h.2 A hA).congr hF hL hIn hV⟩

theorem writeParams_one {mem : Memory lang profile} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {s s' : MemoryRegisters language profile} (h : mem.WriteParams [⟨ty, dst⟩] [v] s s' false) :
    EvStep mem (MemoryPlace.bindingWrites dst) s s' :=
  (writeParams_evStep h).cast (by simp only [List.flatMap_cons, List.flatMap_nil, List.append_nil])

theorem dst_evStep {mem : Memory lang profile} {sd : Bool} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {s s' : MemoryRegisters language profile}
    (h : if (false || sd) = true then mem.ParamOutcome [⟨ty, dst⟩] [v] s s' false
      else if false = true then False else mem.Writes s dst v s') :
    EvStep mem (MemoryPlace.bindingWrites dst) s s' := by
  cases sd with
  | true => exact writeParams_one (paramOutcome_false h)
  | false => exact (writes_evStep h).1

theorem instStep_adv {mem : Memory lang profile} {s n : MemoryRegisters language profile} {sd : Bool}
    {inst : MemoryInst lang} (h : mem.InstructionStepWith s n false sd inst false)
    (hNotCall : ∀ callee dst args checks, inst ≠ .call callee dst args checks) :
    AdvStep mem (inst.bindingEvents language.operands.isCopy) s n := by
  cases inst with
  | bind dst src =>
    obtain ⟨value, afterRead, stored, hR, hW, rfl⟩ := h
    exact ((readValue_evStep hR).trans (dst_evStep hW)).adv rfl rfl rfl rfl rfl rfl rfl
  | assign dst src =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at h
    obtain ⟨value, afterRead, stored, hR, hW, rfl⟩ := h
    exact ((readValue_evStep hR).trans (writes_evStep hW).1).adv rfl rfl rfl rfl rfl rfl rfl
  | op dst f args checks addrs =>
    obtain ⟨values, afterReads, operands, result, effects, changed, stored, hA, _, _, _, _, hW, rfl⟩ := h
    rw [op_bindingEvents]
    exact ((((readArgs_evStep hA).trans (prepareAddresses_evStep _ addrs)).trans
      (applyOperation_evStep _ changed)).trans (dst_evStep hW)).cast
      (by simp only [List.append_nil]) |>.adv rfl rfl rfl rfl rfl rfl rfl
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, lv, afterLhs, rv, afterReads, x, y, stored, hL, hR, _, _, hW, rfl⟩ := h
    have hE := (readValue_evStep hL).trans (readValue_evStep hR)
    have hWs : EvStep mem (MemoryPlace.bindingWrites dst ++ MemoryPlace.bindingWrites flag)
        afterReads stored := by
      cases sd with
      | true =>
        exact (writeParams_evStep (paramOutcome_false hW)).cast
          (by simp only [List.flatMap_cons, List.flatMap_nil, List.append_nil])
      | false =>
        simp only [Bool.false_or, Bool.false_eq_true, ↓reduceIte] at hW
        obtain ⟨mid, h1, h2⟩ := hW
        exact (writes_evStep h1).1.trans (writes_evStep h2).1
    exact (hE.trans hWs).cast (by simp only [MemoryInst.bindingEvents, List.append_assoc])
      |>.adv rfl rfl rfl rfl rfl rfl rfl
  | beginLifetime place =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at h
    obtain ⟨started, hB, rfl⟩ := h
    exact (EvStep.nil_of_grows (begins_grows hB).1 (begins_grows hB).2).adv rfl rfl rfl rfl rfl rfl rfl
  | endLifetime place =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at h
    obtain ⟨ended, hE, rfl⟩ := h
    exact (ends_evStep hE).adv rfl rfl rfl rfl rfl rfl rfl
  | destructure src bindings =>
    obtain ⟨value, afterRead, fields, stored, hR, _, _, hP, rfl⟩ := h
    exact ((readValue_evStep hR).trans (writeParams_evStep (paramOutcome_false hP))).cast
      (by simp only [MemoryInst.bindingEvents, List.flatMap_map]) |>.adv rfl rfl rfl rfl rfl rfl rfl
  | call callee dst args checks => exact (hNotCall callee dst args checks rfl).elim

/-! ## Blocks, routes and the certificate's starts -/

theorem frameBlock_eq_blockAt (mem : Memory lang profile) (q : MemoryRegisters language profile) :
    frameBlock mem q.toMemoryFrame = mem.blockAt q := rfl

theorem blockAt_spec {mem : Memory lang profile} {q : MemoryRegisters language profile}
    {blk : MemoryBlock lang} (h : mem.blockAt q = some blk) :
    ∃ g, mem.graphAt q.frame = some g ∧ blk ∈ g.blocks.toList ∧ blk.id = q.block := by
  unfold Memory.blockAt at h
  cases hg : mem.graphAt q.frame with
  | none => simp [hg] at h
  | some g =>
    simp only [hg, bind, Option.bind] at h
    exact ⟨g, rfl, Array.mem_toList_iff.mpr (Array.mem_of_find?_eq_some h),
      by simpa using Array.find?_some h⟩

theorem prefixEvents_succ (b : MemoryBlock lang) {i : Nat} {op : LocatedOp (MemoryInst lang)}
    (h : b.body[i]? = some op) :
    prefixEvents b (i + 1) = prefixEvents b i ++ op.instruction.bindingEvents language.operands.isCopy := by
  simp only [prefixEvents, List.take_add_one, h, Option.toList_some, List.flatMap_append,
    List.flatMap_cons, List.flatMap_nil, List.append_nil, List.append_assoc]

theorem prefixEvents_zero (b : MemoryBlock lang) :
    prefixEvents b 0 = b.params.reverse.flatMap (fun p => MemoryPlace.bindingWrites p.2) := by
  simp only [prefixEvents, List.take_zero, List.flatMap_nil, List.append_nil]

theorem alist_lookup_mem {κ α : Type} [DecidableEq κ] :
    ∀ {l : AList κ α} {k : κ} {v : α}, AList.lookup l k = some v → (k, v) ∈ l
  | [], _, _, h => nomatch h
  | (k', a) :: l, k, v, h => by
    unfold AList.lookup at h
    split at h
    · rename_i he; subst he; cases h; exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (alist_lookup_mem h)

theorem graph_definitelyBound {mem : Memory lang profile} (hDB : mem.DefinitelyBound) {fn : FnId}
    {g : MemoryGraph lang} (hg : mem.graphAt fn = some g) :
    g.DefinitelyBound language.operands.isCopy := by
  unfold Memory.graphAt at hg
  obtain ⟨⟨locals, g'⟩, hl, he⟩ := Option.map_eq_some_iff.mp hg
  cases he
  exact hDB _ (alist_lookup_mem hl)

theorem certIncoming_eq {mem : Memory lang profile} {fn : FnId} {g : MemoryGraph lang}
    (hg : mem.graphAt fn = some g) (b : BlockId) :
    certIncoming mem fn b = fun r t => (r, t) ∈ g.incomingBindings language.operands.isCopy b := by
  funext r t
  apply propext
  constructor
  · rintro ⟨g', hg', h⟩; cases hg.symm.trans hg'; exact h
  · exact fun h => ⟨g, hg, h⟩

theorem entry_mem_bindingStarts {g : MemoryGraph lang} {blk : MemoryBlock lang}
    (hb : blk ∈ g.blocks.toList) (hid : blk.id = g.entry) : g.entry ∈ g.bindingStarts := by
  unfold MemoryGraph.bindingStarts cfgBindingStarts
  dsimp only
  split
  · exact List.mem_singleton_self _
  · exact List.mem_filter.mpr ⟨List.mem_map.mpr ⟨blk, hb, hid⟩, by simp⟩

/-- The incoming set of a function's entry block is empty. -/
theorem certIncoming_entry_false {mem : Memory lang profile} (hDB : mem.DefinitelyBound) {fn : FnId}
    {g : MemoryGraph lang} (hg : mem.graphAt fn = some g) {blk : MemoryBlock lang}
    (hb : blk ∈ g.blocks.toList) (hid : blk.id = g.entry) (r : PlaceId) (t : language.operands.Ty) :
    ¬ certIncoming mem fn g.entry r t := by
  rw [certIncoming_eq hg]
  intro h
  rw [(graph_definitelyBound hDB hg).start_empty (entry_mem_bindingStarts hb hid)] at h
  cases h

/-! ## Control steps -/

/-- **A transfer keeps the certificate.** The target's parameters are bound by their writes;
every other root of the target's incoming set is bound after the source's route
(`DefinitelyBound.route`). -/
theorem transfer_cert {mem : Memory lang profile} (hDB : mem.DefinitelyBound)
    {s n : MemoryRegisters language profile} {blk : MemoryBlock lang} {g : MemoryGraph lang}
    (hg : mem.graphAt s.frame = some g) (hb : blk ∈ g.blocks.toList) (hid : blk.id = s.block)
    {pre : List (BindingEvent language.operands.Ty)}
    {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hRoute : (pre ++ operandEvents e.arguments, some e.target) ∈ blk.bindingRoutes language.operands.isCopy)
    (hH : Holds mem s.toMemoryFrame (BindingEvent.after (certIncoming mem s.frame s.block) pre))
    (hCallers : ∀ c ∈ s.callers, CallerCert mem c) (hT : mem.Transfer e s n false) :
    CertBound mem n := by
  obtain ⟨values, afterRead, block', hR, hB', _, hP⟩ := hT
  obtain ⟨hCtx, hEv⟩ := readOperands_evStep hR
  have hW := paramOutcome_false hP
  obtain ⟨hC2, _, _⟩ := writeParams_grows hW rfl
  have hRt := ((graph_definitelyBound hDB hg).route hb hRoute).2 e.target rfl
  have hInc : certIncoming mem s.frame s.block = fun r t => (r, t) ∈ g.incomingBindings language.operands.isCopy blk.id := by
    rw [← hid]; exact certIncoming_eq hg _
  have hAfter : Holds mem afterRead.toMemoryFrame
      (BindingEvent.after (certIncoming mem s.frame s.block) (pre ++ operandEvents e.arguments)) := by
    rw [BindingEvent.after_append]; exact hEv _ hH
  refine ⟨fun b hb' => ?_, ?_⟩
  · have hF : n.frame = s.frame := hC2.1.trans hCtx.1
    have hBl : n.block = e.target := hC2.2.1
    have hI : n.instruction = 0 := hC2.2.2.1
    rw [frameBlock_eq_blockAt] at hb'
    have hbb : mem.blockAt n = mem.blockAt { s with block := e.target } := by
      unfold Memory.blockAt; rw [hF, hBl]
    rw [hbb, hB'] at hb'
    cases hb'
    rw [hI, prefixEvents_zero, hBl]
    refine writeParams_holds hW (fun r t hr hc => ?_) (fun p hp => List.mem_reverse.mp hp)
    have hc' : mem.classAt s.frame r = some .virtual := hCtx.1 ▸ hc
    rw [hF, certIncoming_eq hg] at hr
    have h1 := hRt r t hr
    rw [← hInc] at h1
    obtain ⟨hl, hi, hv, hT⟩ := hAfter r t h1 (hCtx.1 ▸ hc')
    exact ⟨hl, hi, hv, hT⟩
  · exact callers_sub_cert (hCtx.2.2.2.2.trans hC2.2.2.2.2) hCallers

theorem bindingRoutes_jump {blk : MemoryBlock lang}
    {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))} (h : blk.ending = .jump e) :
    (prefixEvents blk blk.body.length ++ operandEvents e.arguments, some e.target) ∈
      blk.bindingRoutes language.operands.isCopy := by
  simp only [MemoryBlock.bindingRoutes, h, prefixEvents, List.take_length, operandEvents, List.mem_cons,
    List.not_mem_nil, or_false]

theorem bindingRoutes_branch {blk : MemoryBlock lang}
    {test : MemoryRead language.operands.Ty lang.literal lang.bool}
    {yes no : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (h : blk.ending = .branch test yes no) (flag : Bool) :
    ((prefixEvents blk blk.body.length ++ test.bindingEvents) ++
        operandEvents (if flag then yes else no).arguments, some (if flag then yes else no).target) ∈
      blk.bindingRoutes language.operands.isCopy := by
  cases flag <;>
    simp only [MemoryBlock.bindingRoutes, h, prefixEvents, List.take_length, operandEvents, List.mem_cons,
      List.not_mem_nil, or_false, Bool.false_eq_true, ↓reduceIte, true_or, or_true]

theorem call_bindingEvents (callee : FnId) (dst : Option (Sigma (MemoryPlace language.operands.Ty)))
    (args : List (Sigma (MemoryRead language.operands.Ty lang.literal))) (checks : List OperationCheck)
    (isCopy : language.operands.Ty → Bool) :
    (MemoryInst.call (lang := lang) callee dst args checks).bindingEvents isCopy =
      operandEvents args ++ dst.toList.flatMap (fun d => MemoryPlace.bindingWrites d.2) := rfl

/-! ## The invariant -/

/-- **The certificate holds initially**: the entry block has no parameters and an empty incoming
set. -/
theorem CertBound.initial {mem : Memory lang profile} (hDB : mem.DefinitelyBound)
    {q : MemoryRegisters language profile} (h : mem.Initial q) : CertBound mem q := by
  obtain ⟨_, hcs, ⟨g, hg, hent⟩, ⟨blk, hblk, hparams⟩, hi, _⟩ := h
  refine ⟨fun b hb r t hr hc => ?_, by rw [hcs]; exact fun _ h => nomatch h⟩
  rw [frameBlock_eq_blockAt, hblk] at hb
  cases hb
  obtain ⟨g', hg', hmem, hid⟩ := blockAt_spec hblk
  cases hg.symm.trans hg'
  change BindingEvent.after (certIncoming mem q.frame q.block) (prefixEvents blk q.instruction) r t at hr
  rw [hi, prefixEvents_zero, hparams] at hr
  rw [← hent] at hr
  exact (certIncoming_entry_false hDB hg hmem (hid.trans hent.symm) r t hr).elim

/-- **Every `Memory` step keeps the certificate.** -/
theorem CertBound.step {mem : Memory lang profile} (hDB : mem.DefinitelyBound)
    {q n : MemoryRegisters language profile} (hC : CertBound mem q) (h : mem.Step q n) :
    CertBound mem n := by
  unfold Memory.Step at h
  split at h
  · exact h.elim
  split at h
  · obtain ⟨rfl, _⟩ := h
    exact ⟨hC.current, hC.callers⟩
  obtain ⟨blk, hblk, hm⟩ := h
  obtain ⟨g, hg, hmem, hid⟩ := blockAt_spec hblk
  have hCur := hC.current blk hblk
  split at hm
  · rename_i op hop
    by_cases hc : ∃ callee dst args checks, op.instruction = .call callee dst args checks
    · obtain ⟨callee, dst, args, checks, hI⟩ := hc
      rw [hI] at hm
      obtain ⟨_, values, afterRead, graph, entry, hR, hgc, hfind, _, hP⟩ := hm
      obtain ⟨hCtx, hEv⟩ := readOperands_evStep hR
      have hW := paramOutcome_false hP
      obtain ⟨hC2, _, _⟩ := writeParams_grows hW rfl
      refine ⟨fun b hb r t hr hcl => ?_, ?_⟩
      · have hF : n.frame = callee := hC2.1
        have hBl : n.block = graph.entry := hC2.2.1
        have hIn : n.instruction = 0 := hC2.2.2.1
        rw [frameBlock_eq_blockAt] at hb
        have hbb : mem.blockAt n = some entry := by
          unfold Memory.blockAt; rw [hF, hBl, hgc]; exact hfind
        rw [hbb] at hb
        cases hb
        change BindingEvent.after (certIncoming mem n.frame n.block) (prefixEvents entry n.instruction) r t at hr
        rw [hIn, prefixEvents_zero, hF, hBl] at hr
        refine writeParams_holds hW (fun r t hr _ => ?_) (fun p hp => List.mem_reverse.mp hp) r t hr hcl
        exact (certIncoming_entry_false hDB hgc (Array.mem_toList_iff.mpr (Array.mem_of_find?_eq_some hfind))
          (by simpa using Array.find?_some hfind) r t hr).elim
      · intro c hc
        obtain ⟨c0, hc0, hs⟩ := hC2.2.2.2.2 c hc
        refine (CallerCert.same ?_ hs)
        rcases List.mem_cons.mp hc0 with rfl | hc0
        · refine ⟨blk, op, callee, args, checks, ?_, Nat.succ_pos _, ?_, hI, ?_⟩
          · show frameBlock mem afterRead.toMemoryFrame = some blk
            rw [frameBlock_congr hCtx.1 hCtx.2.1]; exact hblk
          · show blk.body[afterRead.instruction + 1 - 1]? = some op
            rw [Nat.add_sub_cancel, hCtx.2.2.1]; exact hop
          · show Holds mem afterRead.toMemoryFrame (BindingEvent.after
              (certIncoming mem afterRead.frame afterRead.block)
              (prefixEvents blk (afterRead.instruction + 1 - 1) ++ operandEvents args))
            rw [Nat.add_sub_cancel, hCtx.1, hCtx.2.1, hCtx.2.2.1, BindingEvent.after_append]
            exact hEv _ hCur
        · exact callers_sub_cert hCtx.2.2.2.2 hC.callers c0 hc0
    · have hAdv := instStep_adv hm (fun callee dst args checks hE => hc ⟨callee, dst, args, checks, hE⟩)
      obtain ⟨hF, hBl, hI, hCs, hH⟩ := hAdv
      refine ⟨fun b hb => ?_, callers_sub_cert hCs hC.callers⟩
      rw [frameBlock_eq_blockAt] at hb
      have hbb : mem.blockAt n = mem.blockAt q := by unfold Memory.blockAt; rw [hF, hBl]
      rw [hbb, hblk] at hb
      cases hb
      show Holds mem n.toMemoryFrame (BindingEvent.after (certIncoming mem n.frame n.block)
        (prefixEvents blk n.instruction))
      rw [hI, prefixEvents_succ blk hop, BindingEvent.after_append, hF, hBl]
      exact hH _ hCur
  · obtain ⟨hlen, hctl⟩ := hm
    have hCur' : Holds mem q.toMemoryFrame
        (BindingEvent.after (certIncoming mem q.frame q.block) (prefixEvents blk blk.body.length)) := by
      rw [← hlen]; exact hCur
    revert hctl
    cases hEnd : blk.ending with
    | jump e =>
      intro hctl
      exact transfer_cert hDB hg hmem hid (bindingRoutes_jump hEnd) hCur' hC.callers hctl
    | branch test yes no =>
      intro hctl
      obtain ⟨value, afterRead, flag, hR, _, hT⟩ := hctl
      obtain ⟨hCtx, hEv⟩ := readValue_evStep hR
      refine transfer_cert hDB (hCtx.1 ▸ hg) hmem (hid.trans hCtx.2.1.symm) (bindingRoutes_branch hEnd flag)
        ?_ (callers_sub_cert hCtx.2.2.2.2 hC.callers) hT
      rw [hCtx.1, hCtx.2.1, BindingEvent.after_append]
      exact hEv _ hCur'
    | ret operand =>
      intro hctl
      obtain ⟨caller, rest, values, afterRead, ended, hcs, hR, hEnd', _, hP⟩ := hctl
      have hW := paramOutcome_false hP
      obtain ⟨hC2, _, _⟩ := writeParams_grows hW rfl
      have hCC := hC.callers caller (hcs ▸ List.mem_cons_self)
      obtain ⟨b, op, callee, args, checks, hb, hpos, hop, hcall, hH⟩ := hCC
      refine ⟨fun b' hb' r t hr hcl => ?_, ?_⟩
      · have hF : n.frame = caller.caller.frame := hC2.1
        have hBl : n.block = caller.caller.block := hC2.2.1
        have hIn : n.instruction = caller.caller.instruction := hC2.2.2.1
        rw [frameBlock_congr hF hBl] at hb'
        have hbb : b = b' := Option.some.inj (hb.symm.trans hb')
        subst hbb
        change BindingEvent.after (certIncoming mem n.frame n.block) (prefixEvents b n.instruction) r t at hr
        have hsucc : caller.caller.instruction = (caller.caller.instruction - 1) + 1 := by omega
        rw [hIn, hsucc, prefixEvents_succ b hop, hcall, call_bindingEvents, ← List.append_assoc,
          BindingEvent.after_append, hF, hBl] at hr
        exact writeParams_holds hW hH (fun p hp => hp) r t hr hcl
      · have hsub : CallersSub q.callers rest := fun c hc => ⟨c, hcs ▸ List.mem_cons_of_mem _ hc,
          rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
        exact callers_sub_cert (hsub.trans hC2.2.2.2.2) hC.callers
    | trap _ _ => intro hctl; exact hctl.elim
    | invalid => intro hctl; exact hctl.elim

/-- **At an edge out of a block, the target's incoming roots are bound after the edge's
reads.** `pre` are the terminator's events before the edge arguments (a branch test's), read
from `q` to `s`. -/
theorem CertBound.carried_after {mem : Memory lang profile} (hDB : mem.DefinitelyBound)
    {q s qMid : MemoryRegisters language profile} {srcM : MemoryBlock lang} {T : BlockId}
    {pre : List (BindingEvent language.operands.Ty)}
    {reads : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {vals : List language.operands.Val}
    (hC : CertBound mem q) (hBlk : mem.blockAt q = some srcM)
    (hRoute : ((prefixEvents srcM srcM.body.length ++ pre) ++ operandEvents reads, some T) ∈
      srcM.bindingRoutes language.operands.isCopy)
    (hPC : q.instruction = srcM.body.length) (hPre : EvStep mem pre q s)
    (hRead : mem.readOperands reads s = some (vals, qMid))
    {x : PlaceId} {t : language.operands.Ty}
    (hInc : ∃ g, mem.graphAt q.frame = some g ∧ (x, t) ∈ g.incomingBindings language.operands.isCopy T)
    (hCls : mem.classAt q.frame x = some .virtual) : VBound mem qMid.toMemoryFrame x t := by
  obtain ⟨g, hg, hmem, hid⟩ := blockAt_spec hBlk
  obtain ⟨g', hg', hx⟩ := hInc
  cases hg.symm.trans hg'
  have hRt := ((graph_definitelyBound hDB hg).route hmem hRoute).2 T rfl x t hx
  have hInc : certIncoming mem q.frame q.block = fun r t => (r, t) ∈ g.incomingBindings language.operands.isCopy srcM.id := by
    rw [← hid]; exact certIncoming_eq hg _
  rw [← hInc, BindingEvent.after_append, BindingEvent.after_append] at hRt
  obtain ⟨hCtx, hEv⟩ := readOperands_evStep hRead
  have hCur := hC.current srcM hBlk
  rw [hPC] at hCur
  exact hEv _ (hPre.2 _ hCur) x t hRt (hCtx.1 ▸ hPre.1.1 ▸ hCls)

/-- **At a jump, the target's incoming roots are bound after the argument reads.** -/
theorem CertBound.carried {mem : Memory lang profile} (hDB : mem.DefinitelyBound)
    {q qMid : MemoryRegisters language profile} {srcM : MemoryBlock lang} {T : BlockId}
    {reads : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {vals : List language.operands.Val}
    (hC : CertBound mem q) (hBlk : mem.blockAt q = some srcM) (hEnd : srcM.ending = .jump ⟨T, reads⟩)
    (hPC : q.instruction = srcM.body.length) (hRead : mem.readOperands reads q = some (vals, qMid))
    {x : PlaceId} {t : language.operands.Ty}
    (hInc : ∃ g, mem.graphAt q.frame = some g ∧ (x, t) ∈ g.incomingBindings language.operands.isCopy T)
    (hCls : mem.classAt q.frame x = some .virtual) : VBound mem qMid.toMemoryFrame x t :=
  CertBound.carried_after (pre := []) hDB hC hBlk (by rw [List.append_nil]; exact bindingRoutes_jump hEnd)
    hPC ⟨Ctx.refl _, fun _ h => h⟩ hRead hInc hCls

/-- **At a branch, the taken arm's incoming roots are bound after the test and argument
reads.** -/
theorem CertBound.carried_branch {mem : Memory lang profile} (hDB : mem.DefinitelyBound)
    {q s qMid : MemoryRegisters language profile} {srcM : MemoryBlock lang}
    {test : MemoryRead language.operands.Ty lang.literal lang.bool}
    {yes no : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))} {flag : Bool}
    {v : language.operands.Val} {vals : List language.operands.Val}
    (hC : CertBound mem q) (hBlk : mem.blockAt q = some srcM) (hEnd : srcM.ending = .branch test yes no)
    (hPC : q.instruction = srcM.body.length) (hTest : mem.readValue q test = some (v, s))
    (hRead : mem.readOperands (if flag then yes else no).arguments s = some (vals, qMid))
    {x : PlaceId} {t : language.operands.Ty}
    (hInc : ∃ g, mem.graphAt q.frame = some g ∧
      (x, t) ∈ g.incomingBindings language.operands.isCopy (if flag then yes else no).target)
    (hCls : mem.classAt q.frame x = some .virtual) : VBound mem qMid.toMemoryFrame x t :=
  CertBound.carried_after hDB hC hBlk (bindingRoutes_branch hEnd flag) hPC (readValue_evStep hTest)
    hRead hInc hCls

end CertBound

end Concrete.Memory.SSARenamingSpike
