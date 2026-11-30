import Concrete.Memory.SSARenamingChoiceSwap

/-!
# The allocation request of a step and the step-level choice swap (IR1 spike, unsealed; rd17 task 2)

The backward proof takes the target's choice (`SSARenamingChoice`). The source steps at the
target's placements when the target's placements fit the source's **request**: the fresh layouts
the step reserves, in order, on the heap it reserves them on.

- `Request`, `Request.Fits`, `writeRequest`, `destRequest` (`SSARenamingStepChoice`): a request
  and "a placement list fits it" (`ReservationsAt` at the physical ceiling).
- `InstructionRequest`, `ControlRequest`, `StepRequest`: the request of a step from the state and
  the operation answer. It reads only the guard prefix that decides where the allocation happens
  (operand reads, block and callee lookup, the callee's ends); an `.op` requests on the heap after
  the operation, so its request depends on the answer. It is a relation only because `EndLocals`
  is; `StepRequest.det` makes it a function of the state and the answer.
- `StepWith.request`: a normal step at a choice makes its request fit the choice's placements.
- `StepWith.swap`: a normal step at `c0` runs at every placement list its request fits, with the
  same answer.

The source checkpoint hypothesis is the reachable invariant `ResidentHandles`
(`reachable_residentHandles`); every allocating sub-step starts at a checkpoint derived from it.
-/

namespace Concrete.Interfaces.Memory

open Concrete.Memory.SSARenamingSpike
open Concrete.Memory (ResidentHandles)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **The request of an instruction** at the operation answer `answer`. -/
def InstructionRequest (memory : Memory lang profile)
    (answer : Option (language.operands.Val × List language.operands.Event × OperationStore language.operands.Val))
    (state : MemoryRegisters language profile) (logical startDefinitions : Bool) (r : Request) :
    MemoryInst lang → Prop
  | .bind dst src => ∃ value afterRead, memory.readValue state src = some (value, afterRead) ∧
      r = memory.destRequest afterRead dst (logical || startDefinitions)
  | .assign .. => r = ⟨state.bytes, []⟩
  | @MemoryInst.op _ _ _ _ _ dst _ args _ addresses =>
    ∃ values afterReads result effects changed, answer = some (result, effects, changed) ∧
      memory.readArgs args state = some (values, afterReads) ∧
      r = memory.destRequest (applyOperation (prepareAddresses afterReads addresses) logical changed) dst
        (logical || startDefinitions)
  | .addWithOverflow _ dst flag lhs rhs => ∃ lv afterLhs rv afterReads,
      memory.readValue state lhs = some (lv, afterLhs) ∧ memory.readValue afterLhs rhs = some (rv, afterReads) ∧
      r = if logical || startDefinitions then memory.writeRequest afterReads [⟨_, dst⟩, ⟨_, flag⟩]
        else ⟨afterReads.bytes, []⟩
  | .beginLifetime place => r = ⟨state.bytes, memory.freshLayouts state [place]⟩
  | .endLifetime _ => r = ⟨state.bytes, []⟩
  | @MemoryInst.destructure _ _ ty src bindings => ∃ value afterRead,
      memory.readValue state (if language.operands.isCopy ty then .copy src else .move src) =
        some (value, afterRead) ∧
      r = memory.writeRequest afterRead (bindings.map Prod.snd)
  | .call callee dst args _ => ∃ values afterRead graph entry,
      memory.readOperands args state = some (values, afterRead) ∧
      memory.graphAt callee = some graph ∧ graph.blocks.find? (·.id == graph.entry) = some entry ∧
      r = memory.writeRequest (calleeStart callee graph.entry afterRead dst) entry.params

/-- The request of an edge transfer: the target block's parameters after the argument reads. -/
def TransferRequest (memory : Memory lang profile) (edge : CFGEdge (Sigma (MemoryRead _ lang.literal)))
    (state : MemoryRegisters language profile) (r : Request) : Prop :=
  ∃ values afterRead block, memory.readOperands edge.arguments state = some (values, afterRead) ∧
    memory.blockAt {state with block := edge.target} = some block ∧
    r = memory.writeRequest {afterRead with block := edge.target, instruction := 0} block.params

/-- **The request of a block ending.** A return requests the caller's destination on the heap
after the callee's locals end. -/
def ControlRequest (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (r : Request) : MemoryTerm lang → Prop
  | .jump edge => memory.TransferRequest edge state r
  | .branch test yes no => ∃ value afterRead flag, memory.readValue state test = some (value, afterRead) ∧
      language.operands.test value = some flag ∧ memory.TransferRequest (if flag then yes else no) afterRead r
  | .ret operand => ∃ caller rest values afterRead ended, state.callers = caller :: rest ∧
      memory.readOperands operand.toList state = some (values, afterRead) ∧
      memory.EndLocals afterRead.live afterRead ended ∧
      r = memory.writeRequest (ReturnAt.resume caller rest ended) caller.destination.toList
  | .trap .. | .invalid => False

/-- **The request of a step** from `state` at the operation answer `answer`. -/
def StepRequest (memory : Memory lang profile)
    (answer : Option (language.operands.Val × List language.operands.Event × OperationStore language.operands.Val))
    (state : MemoryRegisters language profile) (r : Request) (startDefinitions : Bool := false) : Prop :=
  ∃ block, memory.blockAt state = some block ∧
    match block.body[state.instruction]? with
    | some op => memory.InstructionRequest answer state false startDefinitions r op.instruction
    | none => state.instruction = block.body.length ∧ memory.ControlRequest state r block.ending

/-! ## The request is a function of the state and the answer -/

theorem InstructionRequest.det {memory : Memory lang profile} {answer} {s : MemoryRegisters language profile}
    {logical sd : Bool} {inst : MemoryInst lang} {r₁ r₂ : Request}
    (h₁ : memory.InstructionRequest answer s logical sd r₁ inst)
    (h₂ : memory.InstructionRequest answer s logical sd r₂ inst) : r₁ = r₂ := by
  cases inst with
  | bind =>
    obtain ⟨v, a, hr, rfl⟩ := h₁
    obtain ⟨v', a', hr', rfl⟩ := h₂
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    rfl
  | assign => exact h₁.trans h₂.symm
  | op =>
    obtain ⟨vs, a, res, e, ch, hc, hr, rfl⟩ := h₁
    obtain ⟨vs', a', res', e', ch', hc', hr', rfl⟩ := h₂
    rw [hc] at hc'; cases hc'
    rw [hr] at hr'; cases hr'
    rfl
  | addWithOverflow =>
    obtain ⟨lv, al, rv, ar, hl, hr, rfl⟩ := h₁
    obtain ⟨lv', al', rv', ar', hl', hr', rfl⟩ := h₂
    obtain ⟨rfl, rfl⟩ := readValue_det hl hl'
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    rfl
  | beginLifetime => exact h₁.trans h₂.symm
  | endLifetime => exact h₁.trans h₂.symm
  | destructure =>
    obtain ⟨v, a, hr, rfl⟩ := h₁
    obtain ⟨v', a', hr', rfl⟩ := h₂
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    rfl
  | call =>
    obtain ⟨vs, a, g, e, hr, hg, he, rfl⟩ := h₁
    obtain ⟨vs', a', g', e', hr', hg', he', rfl⟩ := h₂
    obtain ⟨rfl, rfl⟩ := readOperands_det hr hr'
    rw [hg] at hg'; cases hg'
    rw [he] at he'; cases he'
    rfl

theorem TransferRequest.det {memory : Memory lang profile} {edge : CFGEdge (Sigma (MemoryRead _ lang.literal))}
    {s : MemoryRegisters language profile} {r₁ r₂ : Request}
    (h₁ : memory.TransferRequest edge s r₁) (h₂ : memory.TransferRequest edge s r₂) : r₁ = r₂ := by
  obtain ⟨vs, a, b, hr, hb, rfl⟩ := h₁
  obtain ⟨vs', a', b', hr', hb', rfl⟩ := h₂
  obtain ⟨rfl, rfl⟩ := readOperands_det hr hr'
  rw [hb] at hb'; cases hb'
  rfl

/-- The ends of a return are deterministic on a `MatSized` state (`EndLocals.det`). -/
theorem ControlRequest.det {memory : Memory lang profile} {s : MemoryRegisters language profile}
    {ending : MemoryTerm lang} {r₁ r₂ : Request} (hM : memory.MatSized s)
    (h₁ : memory.ControlRequest s r₁ ending) (h₂ : memory.ControlRequest s r₂ ending) : r₁ = r₂ := by
  cases ending with
  | jump => exact TransferRequest.det h₁ h₂
  | branch =>
    obtain ⟨v, a, f, hr, ht, h₁⟩ := h₁
    obtain ⟨v', a', f', hr', ht', h₂⟩ := h₂
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    rw [ht] at ht'; cases ht'
    exact TransferRequest.det h₁ h₂
  | ret =>
    obtain ⟨c, rest, vs, a, e, hc, hr, he, rfl⟩ := h₁
    obtain ⟨c', rest', vs', a', e', hc', hr', he', rfl⟩ := h₂
    rw [hc] at hc'; cases hc'
    obtain ⟨rfl, rfl⟩ := readOperands_det hr hr'
    cases he.det (hM.readOperands hr) he'
    rfl
  | trap => exact h₁.elim
  | invalid => exact h₁.elim

/-- **The request is a function of the state and the answer.** -/
theorem StepRequest.det {memory : Memory lang profile} {answer} {s : MemoryRegisters language profile}
    {sd : Bool} {r₁ r₂ : Request} (hM : memory.MatSized s)
    (h₁ : memory.StepRequest answer s r₁ sd) (h₂ : memory.StepRequest answer s r₂ sd) : r₁ = r₂ := by
  obtain ⟨b, hb, h₁⟩ := h₁
  obtain ⟨b', hb', h₂⟩ := h₂
  rw [hb] at hb'; cases hb'
  cases hop : b.body[s.instruction]? with
  | some op =>
    rw [hop] at h₁ h₂
    exact InstructionRequest.det h₁ h₂
  | none =>
    rw [hop] at h₁ h₂
    exact ControlRequest.det hM h₁.2 h₂.2

/-! ## Primitive requests and swaps at a checkpoint -/

/-! ## Normal sub-steps keep the running flag -/

theorem Writes.flag {memory : Memory lang profile} {ty : language.operands.Ty}
    {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val} {s n : MemoryRegisters language profile}
    {c : Nat} (h : memory.Writes s p v n c) : n.resourceExhausted = s.resourceExhausted :=
  (writes_evStep h).1.1.2.2.2.1

theorem WriteParamsWith.flag {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls : List Placement} {s n : MemoryRegisters language profile}
    (h : memory.WriteParamsWith ps vs pls s n) : n.resourceExhausted = s.resourceExhausted :=
  (writeParams_grows h.writeParams rfl).1.2.2.2.1

theorem DestOutcomeWith.flag {memory : Memory lang profile}
    {ty : language.operands.Ty} {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {pls : List Placement} {s n : MemoryRegisters language profile} {start : Bool}
    (h : memory.DestOutcomeWith dst v pls s n start false) : n.resourceExhausted = s.resourceExhausted := by
  unfold DestOutcomeWith at h
  cases start with
  | false => exact Writes.flag h.2
  | true => exact WriteParamsWith.flag h

theorem BeginsAt.flag {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {p : PlaceId} {pl : Option Placement} (h : memory.BeginsAt s p pl n) :
    n.resourceExhausted = s.resourceExhausted := by
  obtain ⟨-, ⟨-, -, rfl⟩ | ⟨-, l, -, ⟨-, -, rfl⟩ | ⟨-, sp, base, block, bytes, -, -, rfl⟩⟩⟩ := h <;> rfl

theorem DestOutcomeWith.request {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {ty : language.operands.Ty} {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {pls : List Placement} {s n : MemoryRegisters language profile} {start : Bool}
    (ck : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling)
    (h : memory.DestOutcomeWith dst v pls s n start false) : (memory.destRequest s dst start).Fits profile pls := by
  unfold DestOutcomeWith at h
  unfold destRequest
  cases start with
  | false => exact h.1
  | true => exact WriteParamsWith.request wf ck h

theorem DestOutcomeWith.swap {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {ty : language.operands.Ty} {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {pls₀ pls : List Placement} {s n₀ : MemoryRegisters language profile} {start : Bool}
    (ck : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling)
    (h : memory.DestOutcomeWith dst v pls₀ s n₀ start false)
    (fits : (memory.destRequest s dst start).Fits profile pls) :
    ∃ n, memory.DestOutcomeWith dst v pls s n start false := by
  unfold DestOutcomeWith at h ⊢
  unfold destRequest at fits
  cases start with
  | false =>
    simp only [Bool.false_eq_true, ↓reduceIte] at h fits ⊢
    exact ⟨n₀, fits, h.2⟩
  | true => exact WriteParamsWith.swap wf ck h fits

/-! ## Instructions -/

/-- The checkpoint of a `ResidentHandles` state at the physical ceiling. -/
theorem _root_.Concrete.Memory.ResidentHandles.ck {memory : Memory lang profile} {s : MemoryRegisters language profile}
    (h : ResidentHandles memory s) : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling :=
  h.transferCheckpoint (Nat.le_refl _)

/-- **The request of an instruction** fits the placements it consumes. -/
theorem InstructionStepChoice.request {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {c : StepChoice language} {s n : MemoryRegisters language profile} {logical sd : Bool}
    {inst : MemoryInst lang} (rh : ResidentHandles memory s)
    (h : memory.InstructionStepChoice c s n logical sd inst false) :
    ∃ r, memory.InstructionRequest c.answer s logical sd r inst ∧ r.Fits profile c.placements := by
  cases inst with
  | bind dst src =>
    obtain ⟨-, v, a, st, hr, hd, -⟩ := h
    exact ⟨_, ⟨v, a, hr, rfl⟩,
      DestOutcomeWith.request wf (ResidentHandles.ck (Concrete.Memory.residentHandles_of_readValue rh hr)) hd⟩
  | assign =>
    simp only [InstructionStepChoice, Bool.false_eq_true, ↓reduceIte] at h
    exact ⟨_, rfl, h.1⟩
  | op =>
    obtain ⟨vs, ar, ops, res, e, ch, st, hc, hra, -, -, hop, -, hd, -⟩ := h
    have rh' := Concrete.Memory.ResidentHandles.of_operation
      (Concrete.Memory.residentHandles_of_prepareAddresses (Concrete.Memory.residentHandles_of_readArgs rh hra)) hop
    exact ⟨_, ⟨vs, ar, res, e, ch, hc, hra, rfl⟩, DestOutcomeWith.request wf (ResidentHandles.ck rh') hd⟩
  | addWithOverflow =>
    obtain ⟨-, -, -, -, lv, al, rv, ar, x, y, st, hl, hr, -, -, hd, -⟩ := h
    have ck := ResidentHandles.ck (Concrete.Memory.residentHandles_of_readValue
      (Concrete.Memory.residentHandles_of_readValue rh hl) hr)
    refine ⟨_, ⟨lv, al, rv, ar, hl, hr, rfl⟩, ?_⟩
    cases hs : (logical || sd) <;> simp only [hs, Bool.false_eq_true, ↓reduceIte] at hd ⊢
    · exact hd.1
    · exact WriteParamsWith.request wf ck hd
  | beginLifetime place =>
    obtain ⟨-, h⟩ := h
    simp only [Bool.false_eq_true, ↓reduceIte] at h
    obtain ⟨pl, st, hp, hb, -⟩ := h
    exact ⟨_, rfl, hp ▸ BeginsAt.request hb⟩
  | endLifetime =>
    simp only [InstructionStepChoice, Bool.false_eq_true, ↓reduceIte] at h
    exact ⟨_, rfl, h.1⟩
  | destructure =>
    obtain ⟨-, v, a, fs, st, hr, -, -, hp, -⟩ := h
    exact ⟨_, ⟨v, a, hr, rfl⟩,
      WriteParamsWith.request wf (ResidentHandles.ck (Concrete.Memory.residentHandles_of_readValue rh hr)) hp⟩
  | call callee dst args checks =>
    obtain ⟨-, -, vs, a, g, e, hr, hg, he, -, hw⟩ := h
    exact ⟨_, ⟨vs, a, g, e, hr, hg, he, rfl⟩,
      WriteParamsWith.request wf (TransferCheckpoint.entry rh.ck hr callee g.entry dst) hw⟩

/-- **Choice swap for an instruction**: a normal instruction step at `c` runs at every placement
list its request fits, with the same answer. -/
theorem InstructionStepChoice.swap {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {c : StepChoice language} {pls : List Placement} {s n₀ : MemoryRegisters language profile}
    {logical sd : Bool} {inst : MemoryInst lang} (rh : ResidentHandles memory s)
    (h : memory.InstructionStepChoice c s n₀ logical sd inst false)
    (fits : ∀ r, memory.InstructionRequest c.answer s logical sd r inst → r.Fits profile pls) :
    ∃ n, memory.InstructionStepChoice {c with placements := pls} s n logical sd inst false ∧
      n.resourceExhausted = n₀.resourceExhausted := by
  cases inst with
  | bind dst src =>
    obtain ⟨ha, v, a, st, hr, hd, rfl⟩ := h
    obtain ⟨st', hd'⟩ := DestOutcomeWith.swap wf
      (ResidentHandles.ck (Concrete.Memory.residentHandles_of_readValue rh hr)) hd (fits _ ⟨v, a, hr, rfl⟩)
    exact ⟨st'.advance, ⟨ha, v, a, st', hr, hd', rfl⟩, (DestOutcomeWith.flag hd').trans (DestOutcomeWith.flag hd).symm⟩
  | assign =>
    simp only [InstructionStepChoice, Bool.false_eq_true, ↓reduceIte] at h ⊢
    obtain ⟨-, rest⟩ := h
    exact ⟨n₀, ⟨fits _ rfl, rest⟩, rfl⟩
  | op =>
    obtain ⟨vs, ar, ops, res, e, ch, st, hc, hra, htr, hres, hop, hk, hd, rfl⟩ := h
    have rh' := Concrete.Memory.ResidentHandles.of_operation
      (Concrete.Memory.residentHandles_of_prepareAddresses (Concrete.Memory.residentHandles_of_readArgs rh hra)) hop
    obtain ⟨st', hd'⟩ := DestOutcomeWith.swap wf (ResidentHandles.ck rh') hd (fits _ ⟨vs, ar, res, e, ch, hc, hra, rfl⟩)
    exact ⟨{st'.advance with effects := st'.effects ++ e},
      ⟨vs, ar, ops, res, e, ch, st', hc, hra, htr, hres, hop, hk, hd', rfl⟩,
      (DestOutcomeWith.flag hd').trans (DestOutcomeWith.flag hd).symm⟩
  | addWithOverflow =>
    obtain ⟨ha, h1, h2, h3, lv, al, rv, ar, x, y, st, hl, hr, hx, hy, hd, rfl⟩ := h
    have ck := ResidentHandles.ck (Concrete.Memory.residentHandles_of_readValue
      (Concrete.Memory.residentHandles_of_readValue rh hl) hr)
    have f := fits _ ⟨lv, al, rv, ar, hl, hr, rfl⟩
    cases hs : (logical || sd) <;> simp only [hs, Bool.false_eq_true, ↓reduceIte] at hd f
    · exact ⟨st.advance, ⟨ha, h1, h2, h3, lv, al, rv, ar, x, y, st, hl, hr, hx, hy,
        by simp only [hs, Bool.false_eq_true, ↓reduceIte]; exact ⟨f, hd.2⟩, rfl⟩, rfl⟩
    · obtain ⟨st', hd'⟩ := WriteParamsWith.swap wf ck hd f
      exact ⟨st'.advance, ⟨ha, h1, h2, h3, lv, al, rv, ar, x, y, st', hl, hr, hx, hy,
        by simp only [hs, ↓reduceIte]; exact hd', rfl⟩,
        (WriteParamsWith.flag hd').trans (WriteParamsWith.flag hd).symm⟩
  | beginLifetime place =>
    obtain ⟨ha, h⟩ := h
    simp only [Bool.false_eq_true, ↓reduceIte] at h
    obtain ⟨pl₀, st, hp, hb, rfl⟩ := h
    have f : Fits s (memory.freshLayouts s [place]) pls := fits _ rfl
    -- the request has at most one layout, so `pls` is an optional placement
    obtain ⟨pl, rfl⟩ : ∃ pl : Option Placement, pls = pl.toList := by
      obtain ⟨absent, ⟨cls, -, -⟩ | ⟨cls, l, shape, ⟨z, -, -⟩ | ⟨pos, -⟩⟩⟩ := hb
      · have hl : memory.freshLayouts s [place] = [] := by
          simp [freshLayouts, freshLayoutsFrom, absent, cls]
        rw [hl] at f; exact ⟨none, f⟩
      · have hl : memory.freshLayouts s [place] = [] := by
          simp [freshLayouts, freshLayoutsFrom, absent, cls, shape, z]
        rw [hl] at f; exact ⟨none, f⟩
      · have hl : memory.freshLayouts s [place] = [l] := by
          simp [freshLayouts, freshLayoutsFrom, absent, cls, shape, Nat.ne_of_gt pos]
        rw [hl] at f
        obtain ⟨sp, base, rest, block, bytes, hpl, alloc, hrest⟩ := f
        cases (hrest : rest = [])
        exact ⟨some (sp, base), hpl⟩
    obtain ⟨st', hb'⟩ := BeginsAt.swap hb f
    exact ⟨st'.advance, ⟨ha, by simp only [Bool.false_eq_true, ↓reduceIte]; exact ⟨pl, st', rfl, hb', rfl⟩⟩,
      (BeginsAt.flag hb').trans (BeginsAt.flag hb).symm⟩
  | endLifetime =>
    simp only [InstructionStepChoice, Bool.false_eq_true, ↓reduceIte] at h ⊢
    obtain ⟨-, rest⟩ := h
    exact ⟨n₀, ⟨fits _ rfl, rest⟩, rfl⟩
  | destructure =>
    obtain ⟨ha, v, a, fs, st, hr, hDF, hf, hp, rfl⟩ := h
    obtain ⟨st', hp'⟩ := WriteParamsWith.swap wf
      (ResidentHandles.ck (Concrete.Memory.residentHandles_of_readValue rh hr)) hp (fits _ ⟨v, a, hr, rfl⟩)
    exact ⟨st'.advance, ⟨ha, v, a, fs, st', hr, hDF, hf, hp', rfl⟩,
      (WriteParamsWith.flag hp').trans (WriteParamsWith.flag hp).symm⟩
  | call callee dst args checks =>
    obtain ⟨ha, htr, hcall⟩ := h
    obtain ⟨vs, a, g, e, hr, hg, he, hm, hw⟩ := hcall
    obtain ⟨n, hw'⟩ := WriteParamsWith.swap wf (TransferCheckpoint.entry rh.ck hr callee g.entry dst) hw
      (fits _ ⟨vs, a, g, e, hr, hg, he, rfl⟩)
    exact ⟨n, ⟨ha, htr, vs, a, g, e, hr, hg, he, hm, hw'⟩,
      (WriteParamsWith.flag hw').trans (WriteParamsWith.flag hw).symm⟩

/-! ## Block endings -/

theorem TransferWith.request' {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {edge : CFGEdge (Sigma (MemoryRead _ lang.literal))} {pls : List Placement}
    {s n : MemoryRegisters language profile} (rh : ResidentHandles memory s)
    (h : memory.TransferWith edge pls s n false) :
    ∃ r, memory.TransferRequest edge s r ∧ r.Fits profile pls := by
  obtain ⟨vs, a, blk, hr, hb, -, hw⟩ := h
  exact ⟨_, ⟨vs, a, blk, hr, hb, rfl⟩, ParamOutcomeWith.request wf (rh.ck.of_read hr edge.target) hw⟩

theorem TransferWith.swap' {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {edge : CFGEdge (Sigma (MemoryRead _ lang.literal))} {pls₀ pls : List Placement}
    {s n₀ : MemoryRegisters language profile} (rh : ResidentHandles memory s)
    (h : memory.TransferWith edge pls₀ s n₀ false)
    (fits : ∀ r, memory.TransferRequest edge s r → r.Fits profile pls) :
    ∃ n, memory.TransferWith edge pls s n false ∧ n.resourceExhausted = n₀.resourceExhausted := by
  obtain ⟨vs, a, blk, hr, hb, hm, hw⟩ := h
  obtain ⟨n, hw'⟩ := ParamOutcomeWith.swap wf (rh.ck.of_read hr edge.target) hw (fits _ ⟨vs, a, blk, hr, hb, rfl⟩)
  exact ⟨n, ⟨vs, a, blk, hr, hb, hm, hw'⟩, (WriteParamsWith.flag hw').trans (WriteParamsWith.flag hw).symm⟩

/-- **The request of a block ending** fits the placements it consumes. -/
theorem ControlStepChoice.request {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {c : StepChoice language} {s n : MemoryRegisters language profile} {blk : MemoryBlock lang}
    (rh : ResidentHandles memory s) (hRun : s.resourceExhausted = false)
    (hB : memory.blockAt s = some blk) (hPC : s.instruction = blk.body.length)
    (h : memory.ControlStepChoice c s n blk.ending false) :
    ∃ r, memory.ControlRequest s r blk.ending ∧ r.Fits profile c.placements := by
  obtain ⟨-, h⟩ := h
  generalize hE : blk.ending = ending at h
  cases ending with
  | jump edge => exact TransferWith.request' wf rh h
  | branch test yes no =>
    obtain ⟨v, a, f, hr, ht, hT⟩ := h
    obtain ⟨r, hr', fits⟩ := TransferWith.request' wf (Concrete.Memory.residentHandles_of_readValue rh hr) hT
    exact ⟨r, ⟨v, a, f, hr, ht, hr'⟩, fits⟩
  | ret operand =>
    obtain ⟨caller, rest, vs, a, ended, hc, hr, he, hm, hw⟩ := h
    have ret : memory.ReturnAt s a ended operand caller rest vs := ⟨hRun, ⟨blk, hB, hPC, hE⟩, hc, hr, he, hm⟩
    have ck := (Concrete.Memory.ResidentHandles.return_resume_transferCheckpoint rh ret (Nat.le_refl _)).2
    exact ⟨_, ⟨caller, rest, vs, a, ended, hc, hr, he, rfl⟩, ParamOutcomeWith.request wf ck hw⟩
  | trap => exact h.elim
  | invalid => exact h.elim

/-- **Choice swap for a block ending.** -/
theorem ControlStepChoice.swap {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {c : StepChoice language} {pls : List Placement} {s n₀ : MemoryRegisters language profile}
    {blk : MemoryBlock lang} (rh : ResidentHandles memory s) (hRun : s.resourceExhausted = false)
    (hB : memory.blockAt s = some blk) (hPC : s.instruction = blk.body.length)
    (h : memory.ControlStepChoice c s n₀ blk.ending false)
    (fits : ∀ r, memory.ControlRequest s r blk.ending → r.Fits profile pls) :
    ∃ n, memory.ControlStepChoice {c with placements := pls} s n blk.ending false ∧
      n.resourceExhausted = n₀.resourceExhausted := by
  obtain ⟨ha, h⟩ := h
  generalize hE : blk.ending = ending at h fits
  cases ending with
  | jump edge =>
    obtain ⟨n, h', hf⟩ := TransferWith.swap' wf rh h fits
    exact ⟨n, ⟨ha, h'⟩, hf⟩
  | branch test yes no =>
    obtain ⟨v, a, f, hr, ht, hT⟩ := h
    obtain ⟨n, h', hf⟩ := TransferWith.swap' wf (Concrete.Memory.residentHandles_of_readValue rh hr) hT
      (fun r hr' => fits r ⟨v, a, f, hr, ht, hr'⟩)
    exact ⟨n, ⟨ha, v, a, f, hr, ht, h'⟩, hf⟩
  | ret operand =>
    obtain ⟨caller, rest, vs, a, ended, hc, hr, he, hm, hw⟩ := h
    have ret : memory.ReturnAt s a ended operand caller rest vs := ⟨hRun, ⟨blk, hB, hPC, hE⟩, hc, hr, he, hm⟩
    have ck := (Concrete.Memory.ResidentHandles.return_resume_transferCheckpoint rh ret (Nat.le_refl _)).2
    obtain ⟨n, hw'⟩ := ParamOutcomeWith.swap wf ck hw (fits _ ⟨caller, rest, vs, a, ended, hc, hr, he, rfl⟩)
    exact ⟨n, ⟨ha, caller, rest, vs, a, ended, hc, hr, he, hm, hw'⟩,
      (WriteParamsWith.flag hw').trans (WriteParamsWith.flag hw).symm⟩
  | trap => exact h.elim
  | invalid => exact h.elim

/-! ## Steps -/

theorem StepWith.normal {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool} (h : memory.StepWith c s n sd)
    (hn : n.resourceExhausted = false) :
    s.resourceExhausted = false ∧ memory.StepOutcomeChoice c s n false sd := by
  unfold StepWith at h
  cases hs : s.resourceExhausted
  · rw [hs, hn] at h; simp only [Bool.false_eq_true, ↓reduceIte] at h; exact ⟨rfl, h⟩
  · rw [hs] at h; simp at h

theorem StepWith.of_normal {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool} (hs : s.resourceExhausted = false)
    (hn : n.resourceExhausted = false) (h : memory.StepOutcomeChoice c s n false sd) :
    memory.StepWith c s n sd := by
  unfold StepWith
  rw [hs, hn]; simp only [Bool.false_eq_true, ↓reduceIte]; exact h

/-- **The request of a step** fits the placements a normal step consumes. -/
theorem StepWith.request {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {c : StepChoice language} {s n : MemoryRegisters language profile} {sd : Bool}
    (rh : ResidentHandles memory s) (h : memory.StepWith c s n sd) (hn : n.resourceExhausted = false) :
    ∃ r, memory.StepRequest c.answer s r sd ∧ r.Fits profile c.placements := by
  obtain ⟨hRun, b, hb, h⟩ := h.normal hn
  cases hop : b.body[s.instruction]? with
  | some op =>
    rw [hop] at h
    obtain ⟨r, hr, fits⟩ := InstructionStepChoice.request wf rh h
    exact ⟨r, ⟨b, hb, by rw [hop]; exact hr⟩, fits⟩
  | none =>
    rw [hop] at h
    obtain ⟨r, hr, fits⟩ := ControlStepChoice.request wf rh hRun hb h.1 h.2
    exact ⟨r, ⟨b, hb, by rw [hop]; exact ⟨h.1, hr⟩⟩, fits⟩

/-- **Choice swap for a step**: a normal step at `c` runs normally at every placement list its
request fits, with the same answer. -/
theorem StepWith.swap {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {c : StepChoice language} {pls : List Placement} {s n₀ : MemoryRegisters language profile} {sd : Bool}
    (rh : ResidentHandles memory s) (h : memory.StepWith c s n₀ sd) (hn : n₀.resourceExhausted = false)
    (fits : ∀ r, memory.StepRequest c.answer s r sd → r.Fits profile pls) :
    ∃ n, memory.StepWith {c with placements := pls} s n sd ∧ n.resourceExhausted = false := by
  obtain ⟨hRun, b, hb, h⟩ := h.normal hn
  cases hop : b.body[s.instruction]? with
  | some op =>
    rw [hop] at h
    obtain ⟨n, h', hf⟩ := InstructionStepChoice.swap wf rh h
      (fun r hr => fits r ⟨b, hb, by rw [hop]; exact hr⟩)
    have hn' : n.resourceExhausted = false := hf.trans hn
    exact ⟨n, StepWith.of_normal hRun hn' ⟨b, hb, by rw [hop]; exact h'⟩, hn'⟩
  | none =>
    rw [hop] at h
    obtain ⟨n, h', hf⟩ := ControlStepChoice.swap wf rh hRun hb h.1 h.2
      (fun r hr => fits r ⟨b, hb, by rw [hop]; exact ⟨h.1, hr⟩⟩)
    have hn' : n.resourceExhausted = false := hf.trans hn
    exact ⟨n, StepWith.of_normal hRun hn' ⟨b, hb, by rw [hop]; exact ⟨h.1, h'⟩⟩, hn'⟩

/-- **Choice swap at a request**: with the request `r` of the step (unique by `StepRequest.det`),
a normal step runs normally at every `pls` fitting `r`. -/
theorem StepWith.swap_at {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {c : StepChoice language} {pls : List Placement} {s n₀ : MemoryRegisters language profile} {sd : Bool}
    {r : Request} (rh : ResidentHandles memory s) (hM : memory.MatSized s)
    (h : memory.StepWith c s n₀ sd) (hn : n₀.resourceExhausted = false)
    (hr : memory.StepRequest c.answer s r sd) (fits : r.Fits profile pls) :
    ∃ n, memory.StepWith {c with placements := pls} s n sd ∧ n.resourceExhausted = false :=
  StepWith.swap wf rh h hn fun _ hr' => StepRequest.det hM hr hr' ▸ fits

end Concrete.Interfaces.Memory

/-! ## Request agreement of located steps

The register view runs located instructions with `startDefinitions = true`; the source with
`false`. A located destination is a register (virtual) or a materialized root already live (on
both sides, `StateRel.matLiveAgree`), so both requests are empty on the same heap. A located
`beginLifetime` of a materialized root requests the same layout on both sides. The edge, entry and
return agreements are `edge_request_agree`, `entry_request_agree` and `dest_request_agree`. -/

namespace Concrete.Interfaces.Memory

open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- A live or virtual root requests no layout. -/
theorem freshLayouts_single_nil (memory : Memory lang profile) (s : MemoryRegisters language profile)
    {p : PlaceId} (hd : p ∈ s.live ∨ memory.classAt s.frame p = some .virtual) :
    memory.freshLayouts s [p] = [] := by
  unfold freshLayouts freshLayoutsFrom
  by_cases hl : p ∈ s.live
  · simp [hl, freshLayoutsFrom]
  · rcases hd with h | h
    · exact absurd h hl
    · simp [hl, h, freshLayoutsFrom]

end Concrete.Interfaces.Memory

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **Request agreement, located destination.** The source's located write (no start) and the
register view's (start, a live or virtual destination) both request nothing, on the same heap. -/
theorem located_request_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {q q' : MemoryRegisters language profile} {ty ty' : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {dst' : MemoryPlace language.operands.Ty ty'}
    (hB : q'.bytes = q.bytes)
    (hd : dst'.logical.root ∈ q'.live ∨ rv.metaView.classAt q'.frame dst'.logical.root = some .virtual) :
    mem.destRequest q dst false = rv.metaView.destRequest q' dst' true := by
  simp only [Memory.destRequest, Bool.false_eq_true, ↓reduceIte, Memory.writeRequest, List.map_cons,
    List.map_nil, Memory.freshLayouts_single_nil _ _ hd, hB]

/-- **Request agreement, `beginLifetime`.** A materialized root requests the same layout on the
same heap on both sides. -/
theorem begin_request_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile} {p : PlaceId}
    (hCompat : FrameCompat mem rv q.frame base) (hRel : StateRel mem rv base rho pending q q')
    (hp : mem.classAt q.frame p = some .materialized) :
    (⟨q.bytes, mem.freshLayouts q [p]⟩ : Memory.Request) = ⟨q'.bytes, rv.metaView.freshLayouts q' [p]⟩ := by
  unfold Memory.freshLayouts Memory.freshLayoutsFrom
  rw [hRel.bytesEq, hRel.frameEq]
  by_cases hl : p ∈ q.live
  · have hl' : p ∈ q'.live := (hRel.matLiveAgree p hp).mpr hl
    simp [hl, hl', Memory.freshLayoutsFrom]
  · have hl' : p ∉ q'.live := fun h => hl ((hRel.matLiveAgree p hp).mp h)
    simp [hl, hl', hp, hCompat.matClass p hp, hCompat.matLayout p hp, Memory.freshLayoutsFrom]

end Concrete.Memory.SSARenamingSpike
