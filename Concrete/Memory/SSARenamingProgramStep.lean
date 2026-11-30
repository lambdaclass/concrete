import Concrete.Memory.SSARenamingCertBound

/-!
# Program-level `RegView` semantics (IR1 spike, unsealed)

`SpikeRegView` pairs the decoded `Memory` metadata with lowered block bodies (`bodies`).
Until now only the metadata's own `Memory` semantics ran, and `bodies` was never read. This
file gives the register view its program semantics:

- `SpikeRegView.Step`: fetch the op at the state's point from `rv.bodies`, dispatch it with
  `opStep`; at the end of the body run the block's terminator with `ControlStep`. Exhaustion
  commits nothing, exactly as in `Memory.Step`.
- `SpikeRegView.Steps`: its reflexive-transitive closure.
- `decodeRegOp`: the decoding of a lowered SSA op into the register view (`BIR.register` for
  registers), which `SpikeSSA.regView` uses to build `bodies` from the lowered blocks.
- step lemmas for the shapes the edge clause uses: a synthetic load prefix
  (`ExecSyntheticLoads.steps`), a terminator, and a synthetic transfer.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Program

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## Decoding lowered ops -/

def decodeDest (base : Nat) {ty : language.operands.Ty} :
    SSADest language.operands.Ty ty → MemoryPlace language.operands.Ty ty
  | .reg v => BIR.register base v
  | .place p => ⟨p, .materialized⟩

def decodeInst (base : Nat) : SpikeSSAInst lang → MemoryInst lang
  | .op dst f args checks addrs =>
    .op (decodeDest base dst) f (decodeArgs base args) checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)
  | .destructure src bindings =>
    .destructure (match src with
      | .register v => BIR.register base v
      | .materialized p => ⟨p, .materialized⟩)
      (bindings.map fun b => (b.1, ⟨b.2.1, decodeDest base b.2.2⟩))
  | .assign dst src => .assign ⟨dst, .materialized⟩ (BIR.registerRead base src)
  | .beginLifetime p => .beginLifetime p
  | .endLifetime p => .endLifetime p
  | .call callee dst args checks =>
    .call callee (dst.map fun d => ⟨d.1, decodeDest base d.2⟩) (args.map (BIR.operand base)) checks

/-- Decode one lowered op into the register view at `base`. -/
def decodeRegOp (base : Nat) : RegOp (SpikeSSAInst lang) (SyntheticInst lang) → MemoryViewOp lang
  | .located o i => .located o (decodeInst base i)
  | .synthetic site (.transfer dests args) =>
    .synthetic site (.transfer dests (args.map (BIR.operand base)))
  | .synthetic site (.load mode dst src) =>
    .synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)

/-! ## The step relation -/

/-- The lowered body of block `b` of function `fn`. -/
def SpikeRegView.bodyAt (rv : SpikeRegView lang profile) (fn : FnId) (b : BlockId) :
    Option (List (MemoryViewOp lang)) :=
  (AList.lookup rv.bodies fn).bind fun bs => AList.lookup bs b

/-- Instruction fetch from `bodies`, terminators from the metadata's block. -/
def SpikeRegView.StepOutcome (rv : SpikeRegView lang profile)
    (s n : MemoryRegisters language profile) (exhausting : Bool) : Prop :=
  ∃ body blk, rv.bodyAt s.frame s.block = some body ∧ rv.metaView.blockAt s = some blk ∧
    match body[s.instruction]? with
    | some op => rv.opStep s n op exhausting
    | none => s.instruction = body.length ∧ rv.metaView.ControlStep s n blk.ending exhausting

/-- **The program-level register-view step**, with `Memory.Step`'s exhaustion rule. -/
def SpikeRegView.Step (rv : SpikeRegView lang profile) (s n : MemoryRegisters language profile) : Prop :=
  if s.resourceExhausted then False else if n.resourceExhausted then
    n = {s with resourceExhausted := true} ∧ ∃ p, rv.StepOutcome s p true
  else rv.StepOutcome s n false

inductive SpikeRegView.Steps (rv : SpikeRegView lang profile) :
    MemoryRegisters language profile → MemoryRegisters language profile → Prop where
  | refl (s : MemoryRegisters language profile) : SpikeRegView.Steps rv s s
  | step {s m n : MemoryRegisters language profile} :
      rv.Step s m → SpikeRegView.Steps rv m n → SpikeRegView.Steps rv s n

theorem SpikeRegView.Steps.trans {rv : SpikeRegView lang profile} {a b c : MemoryRegisters language profile}
    (h1 : rv.Steps a b) (h2 : rv.Steps b c) : rv.Steps a c := by
  induction h1 with
  | refl => exact h2
  | step h _ ih => exact .step h (ih h2)

theorem SpikeRegView.Steps.single {rv : SpikeRegView lang profile} {a b : MemoryRegisters language profile}
    (h : rv.Step a b) : rv.Steps a b := .step h (.refl b)

/-! ## The initial state, read against `bodies`

The metadata's blocks carry no body (`SpikeSSA.regView`): instructions are fetched only from
`bodies`. So the register view's initial states and its hosted entry state are read against the
lowered body, never against a metadata body length. -/

/-- **The register view's initial states**: the metadata's `Memory.Initial` facts (entry function
and entry block, no entry parameters, PC 0, an empty state) and the entry block's lowered body is
present in `bodies`, so the first fetch reads it. -/
def SpikeRegView.Initial (rv : SpikeRegView lang profile) (q : MemoryRegisters language profile) : Prop :=
  rv.metaView.Initial q ∧ ∃ body, rv.bodyAt q.frame q.block = some body

/-- **The register view's hosted entry state**: Contracts' `entryStateFor` shape, with the PC of a
parameterized entry block read from `bodies`: PC 0 when the entry block has no parameters,
otherwise one past the end of its lowered body, a stuck state
(`SpikeRegView.entryState_initial_or_stuck`). -/
def SpikeRegView.entryState (rv : SpikeRegView lang profile) : MemoryRegisters language profile :=
  let graph := rv.metaView.graphAt rv.metaView.entry
  let id := (graph.map CFG.entry).getD ⟨0⟩
  let block := graph.bind (·.blocks.find? (·.id == id))
  let pc := (block.map fun block =>
    if block.params.length = 0 then 0
    else ((rv.bodyAt rv.metaView.entry id).map List.length).getD 0 + 1).getD 0
  ⟨⟨rv.metaView.entry, id, pc, [], [], [], [], [], [], []⟩, Mem.Memory.empty, [], [], {}, 0, false⟩

/-- No register-view step from a PC past the end of the lowered body (or with no body or no
metadata block). -/
theorem SpikeRegView.step_none_of_past {rv : SpikeRegView lang profile} {q n : MemoryRegisters language profile}
    (h : ∀ body blk, rv.bodyAt q.frame q.block = some body → rv.metaView.blockAt q = some blk →
      body.length < q.instruction) : ¬ rv.Step q n := by
  have hO : ∀ p ex, ¬ rv.StepOutcome q p ex := by
    rintro p ex ⟨body, blk, hB, hBlk, hM⟩
    have hl := h body blk hB hBlk
    rw [List.getElem?_eq_none (by omega)] at hM
    exact absurd hM.1 (by omega)
  intro hS
  unfold SpikeRegView.Step at hS
  split at hS
  · exact hS
  split at hS
  · exact hO _ _ hS.2.choose_spec
  · exact hO _ _ hS

theorem SpikeRegView.step_op {rv : SpikeRegView lang profile} {s n : MemoryRegisters language profile}
    {body : List (MemoryViewOp lang)} {blk : MemoryBlock lang} {op : MemoryViewOp lang}
    (hBody : rv.bodyAt s.frame s.block = some body) (hBlk : rv.metaView.blockAt s = some blk)
    (hOp : body[s.instruction]? = some op) (hEx : s.resourceExhausted = false)
    (hEx' : n.resourceExhausted = false) (h : rv.opStep s n op false) : rv.Step s n := by
  unfold SpikeRegView.Step
  rw [hEx, hEx']
  simp only [Bool.false_eq_true, ↓reduceIte]
  refine ⟨body, blk, hBody, hBlk, ?_⟩
  rw [hOp]; exact h

theorem SpikeRegView.step_ctrl {rv : SpikeRegView lang profile} {s n : MemoryRegisters language profile}
    {body : List (MemoryViewOp lang)} {blk : MemoryBlock lang}
    (hBody : rv.bodyAt s.frame s.block = some body) (hBlk : rv.metaView.blockAt s = some blk)
    (hLen : s.instruction = body.length) (hEx : s.resourceExhausted = false)
    (hEx' : n.resourceExhausted = false) (h : rv.metaView.ControlStep s n blk.ending false) :
    rv.Step s n := by
  unfold SpikeRegView.Step
  rw [hEx, hEx']
  simp only [Bool.false_eq_true, ↓reduceIte]
  refine ⟨body, blk, hBody, hBlk, ?_⟩
  rw [hLen, List.getElem?_eq_none (Nat.le_refl _)]
  exact ⟨rfl, h⟩

/-- An exhausting terminator at the end of a lowered body is an exhausted register-view step. -/
theorem SpikeRegView.step_ctrl_exhausted {rv : SpikeRegView lang profile} {s p : MemoryRegisters language profile}
    {body : List (MemoryViewOp lang)} {blk : MemoryBlock lang}
    (hBody : rv.bodyAt s.frame s.block = some body) (hBlk : rv.metaView.blockAt s = some blk)
    (hLen : s.instruction = body.length) (hEx : s.resourceExhausted = false)
    (h : rv.metaView.ControlStep s p blk.ending true) : rv.Step s {s with resourceExhausted := true} := by
  unfold SpikeRegView.Step
  rw [hEx]
  simp only [Bool.false_eq_true, ↓reduceIte, true_and]
  refine ⟨p, body, blk, hBody, hBlk, ?_⟩
  rw [hLen, List.getElem?_eq_none (Nat.le_refl _)]
  exact ⟨rfl, h⟩

/-! ## Context of register-view sub-steps -/

theorem transfer_ctx {mem : Memory lang profile} {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} (h : mem.Transfer e s n false) :
    n.frame = s.frame ∧ n.block = e.target ∧ n.instruction = 0 ∧ n.resourceExhausted = s.resourceExhausted := by
  obtain ⟨_, afterRead, _, hR, _, _, hP⟩ := h
  have hC1 := (readOperands_evStep (mem := mem) hR).1
  have hC2 := (writeParams_grows (paramOutcome_false hP) rfl).1
  exact ⟨hC2.1.trans hC1.1, hC2.2.1, hC2.2.2.1, hC2.2.2.2.1.trans hC1.2.2.2.1⟩

theorem opStep_load_ctx {rv : SpikeRegView lang profile} {s n : MemoryRegisters language profile}
    {site : CFGSite} {mode : ReadMode} {ty : language.operands.Ty}
    {dst src : MemoryPlace language.operands.Ty ty}
    (h : rv.opStep s n (.synthetic site (.load mode dst src)) false) :
    n.frame = s.frame ∧ n.block = s.block ∧ n.instruction = s.instruction + 1 ∧
      n.resourceExhausted = s.resourceExhausted := by
  obtain ⟨_, afterRead, stored, hR, hP, rfl⟩ := h
  have hC1 := (readValue_evStep (mem := rv.metaView) hR).1
  have hC2 := (writeParams_grows (paramOutcome_false hP) rfl).1
  exact ⟨hC2.1.trans hC1.1, hC2.2.1.trans hC1.2.1,
    congrArg (· + 1) (hC2.2.2.1.trans hC1.2.2.1), hC2.2.2.2.1.trans hC1.2.2.2.1⟩

theorem opStep_transfer_ctx {rv : SpikeRegView lang profile} {s n : MemoryRegisters language profile}
    {site : CFGSite} {dests : List (Sigma (Place language.operands.Ty))}
    {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (h : rv.opStep s n (.synthetic site (.transfer dests args)) false) :
    ∃ stored : MemoryRegisters language profile, n = stored.advance ∧ stored.frame = s.frame ∧ stored.block = s.block ∧
      stored.instruction = s.instruction ∧ stored.resourceExhausted = s.resourceExhausted := by
  obtain ⟨_, afterRead, stored, hR, _, hP, rfl⟩ := h
  have hC1 := (readOperands_evStep (mem := rv.metaView) hR).1
  have hC2 := (writeParams_grows (paramOutcome_false hP) rfl).1
  exact ⟨stored, rfl, hC2.1.trans hC1.1, hC2.2.1.trans hC1.2.1, hC2.2.2.1.trans hC1.2.2.1,
    hC2.2.2.2.1.trans hC1.2.2.2.1⟩

theorem readParams_ctx {mem : Memory lang profile} {s a t : MemoryRegisters language profile}
    {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {dests : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    (hR : mem.readOperands args s = some (vs, a)) (hP : mem.ParamOutcome dests vs a t false) :
    t.frame = s.frame ∧ t.block = s.block ∧ t.instruction = s.instruction ∧
      t.resourceExhausted = s.resourceExhausted := by
  have hC1 := (readOperands_evStep (mem := mem) hR).1
  have hC2 := (writeParams_grows (paramOutcome_false hP) rfl).1
  exact ⟨hC2.1.trans hC1.1, hC2.2.1.trans hC1.2.1, hC2.2.2.1.trans hC1.2.2.1, hC2.2.2.2.1.trans hC1.2.2.2.1⟩

/-- **A synthetic load prefix is a run of register-view steps** through the body that holds it. -/
theorem ExecSyntheticLoads.steps {rv : SpikeRegView lang profile} {base : Nat} :
    ∀ {L : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {q0 q2 : MemoryRegisters language profile}
      {body : List (MemoryViewOp lang)} {blk : MemoryBlock lang},
      ExecSyntheticLoads rv base L q0 q2 →
      (∀ s : MemoryRegisters language profile, s.frame = q0.frame → s.block = q0.block →
        rv.bodyAt s.frame s.block = some body ∧ rv.metaView.blockAt s = some blk) →
      body.drop q0.instruction = L.map (decodeRegOp base) ++ body.drop (q0.instruction + L.length) →
      q0.resourceExhausted = false →
      rv.Steps q0 q2 ∧ q2.frame = q0.frame ∧ q2.block = q0.block ∧
        q2.instruction = q0.instruction + L.length ∧ q2.resourceExhausted = false := by
  intro L q0 q2 body blk h hAt hDrop hEx
  induction h generalizing body blk with
  | nil => exact ⟨.refl _, rfl, rfl, rfl, hEx⟩
  | @load site mode ty dst src rest q0 q1 q2 hStep _ ih =>
    obtain ⟨hF, hB, hI, hE⟩ := opStep_load_ctx hStep
    obtain ⟨hBody, hBlk⟩ := hAt q0 rfl rfl
    have hOp : body[q0.instruction]? =
        some (.synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)) := by
      have h1 := congrArg List.head? hDrop
      rw [List.head?_drop] at h1
      simpa [decodeRegOp] using h1
    have hDrop' : body.drop q1.instruction =
        rest.map (decodeRegOp base) ++ body.drop (q1.instruction + rest.length) := by
      rw [hI]
      have h1 := congrArg List.tail hDrop
      rw [List.tail_drop] at h1
      simpa [Nat.add_assoc, Nat.add_comm 1] using h1
    obtain ⟨hS, hF2, hB2, hI2, hE2⟩ := ih (fun s hs hb => hAt s (hs.trans hF) (hb.trans hB)) hDrop'
      (hE.trans hEx)
    refine ⟨.step (rv.step_op hBody hBlk hOp hEx (hE.trans hEx) hStep) hS, hF2.trans hF, hB2.trans hB,
      ?_, hE2⟩
    simp only [hI2, hI, List.length_cons]; omega

/-! ## Transfers ignore the program counter -/

theorem readValue_setPC {mem : Memory lang profile} {s a : MemoryRegisters language profile}
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (i : Nat) (h : mem.readValue s rd = some (v, a)) :
    mem.readValue {s with instruction := i} rd = some (v, {a with instruction := i}) := by
  cases rd with
  | literal lit =>
    rw [Memory.readLiteral_eq] at h ⊢
    obtain ⟨_, h1, h2⟩ := Option.map_eq_some_iff.mp h
    cases h2
    rw [h1]; rfl
  | copy p =>
    obtain ⟨h1, h2, h3, rfl⟩ := (Memory.copyRead_iff mem s p v a).mp h
    exact (Memory.copyRead_iff mem _ p v _).mpr ⟨h1, h2, h3, rfl⟩
  | move p =>
    simp only [Memory.readValue, bind, Option.bind] at h ⊢
    have eO : mem.ownerView {s with instruction := i} p.logical.root ty .owned =
        mem.ownerView s p.logical.root ty .owned := rfl
    have eL : mem.loadValue {s with instruction := i} p = mem.loadValue s p := rfl
    rw [eO, eL]
    cases ho : Own.move (mem.ownerView s p.logical.root ty .owned).1
        (mem.ownerView s p.logical.root ty .owned).2 <;>
      cases hv : mem.loadValue s p <;> simp only [ho, hv] at h ⊢ <;> try contradiction
    split at h <;> split <;> rename_i h1 h2 <;> first
      | exact absurd h1 h2 | exact absurd h2 h1
      | (obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj h); rfl)

theorem readOperands_setPC {mem : Memory lang profile} (i : Nat) :
    ∀ {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {s a : MemoryRegisters language profile} {vs : List language.operands.Val},
      mem.readOperands args s = some (vs, a) →
      mem.readOperands args {s with instruction := i} = some (vs, {a with instruction := i})
  | [], s, a, vs, h => by
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at h ⊢
    obtain ⟨rfl, rfl⟩ := h; exact ⟨rfl, rfl⟩
  | ⟨_, rd⟩ :: rest, s, a, vs, h => by
    simp only [Memory.readOperands, bind, Option.bind] at h ⊢
    cases h1 : mem.readValue s rd with
    | none => simp [h1] at h
    | some p1 =>
      obtain ⟨v, s1⟩ := p1
      rw [h1] at h
      rw [readValue_setPC i h1]
      dsimp only at h ⊢
      cases h2 : mem.readOperands rest s1 with
      | none => simp [h2] at h
      | some p2 =>
        obtain ⟨vs', s2⟩ := p2
        rw [h2] at h
        rw [readOperands_setPC i h2]
        simp only [pure, Option.some.injEq, Prod.mk.injEq] at h ⊢
        obtain ⟨rfl, rfl⟩ := h
        exact ⟨rfl, rfl⟩

/-- A transfer resets the program counter, so it does not depend on it. -/
theorem Transfer.setPC {mem : Memory lang profile}
    {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} (i : Nat) (h : mem.Transfer e s n false) :
    mem.Transfer e {s with instruction := i} n false := by
  obtain ⟨vs, afterRead, blk, hR, hB, hT, hP⟩ := h
  exact ⟨vs, {afterRead with instruction := i}, blk, readOperands_setPC i hR, hB, hT, hP⟩

end Program

end Concrete.Memory.SSARenamingSpike
