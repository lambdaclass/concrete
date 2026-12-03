import Concrete.Interfaces.Contracts
import Concrete.Memory.Placement

/-! Choice-threaded physical steps for Memory and the SSA/BIR register view. -/

namespace Concrete.Interfaces

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

/-- One allocator decision: the address space and base address of one fresh block. -/
abbrev Placement := AddrSpace × Nat

/-- **The choice of one step**: the allocator placements, consumed exactly in reservation order,
and the operation answer `(result, effects, after)` of an `.op` step (`none` otherwise). -/
structure StepChoice (language : CoreLanguage) where
  placements : List Placement
  answer : Option (language.operands.Val × List language.operands.Event ×
    OperationStore language.operands.Val)

/-- The fresh callee state that `Memory.Call` writes the entry parameters into, from the state
after the operand reads `a`. -/
def calleeStart {language : CoreLanguage} {profile : Profile} (callee : FnId) (entry : BlockId) (a : MemoryRegisters language profile)
    (dst : Option (Sigma (MemoryPlace language.operands.Ty))) : MemoryRegisters language profile :=
  { toMemoryFrame := ⟨callee, entry, 0, [], [], [], [], [], [], []⟩
    bytes := a.bytes
    ownership := a.ownership
    nextAddressId := a.nextAddressId
    effects := a.effects
    callers := ⟨a.advance.toMemoryFrame, dst⟩ :: a.callers }

end Concrete.Interfaces

namespace Concrete.Interfaces.Memory

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## Choice-threaded primitives -/

/-- `Begins` at the placement `pl`: `none` exactly when nothing is allocated (a virtual or
zero-size root). -/
def BeginsAt (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (place : PlaceId) (pl : Option Placement) (next : MemoryRegisters language profile) : Prop :=
  place ∉ state.live ∧
  let live := {state with live := place :: state.live}
  (memory.classAt state.frame place = some .virtual ∧ pl = none ∧ next = live) ∨
  (memory.classAt state.frame place = some .materialized ∧
    ∃ layout, memory.layoutAt state.frame place = some layout ∧
    ((layout.size = 0 ∧ pl = none ∧ next = live) ∨
    (0 < layout.size ∧ ∃ space base block bytes, pl = some (space, base) ∧
      state.bytes.alloc profile.memoryTarget space base layout.size layout.align
        profile.memoryTarget.addressCeiling = .ok (block, bytes) ∧
      next = {live with bytes := bytes, materialized :=
        (place, ⟨⟨space, base, some block⟩, layout.size, layout.align⟩) :: state.materialized})))

/-- `WriteParams` (normal outcome, physical ceiling) consuming exactly the placements `pls`. -/
inductive WriteParamsWith (memory : Memory lang profile) :
    List (Sigma (MemoryPlace language.operands.Ty)) → List language.operands.Val → List Placement →
      MemoryRegisters language profile → MemoryRegisters language profile → Prop
  | nil (state) : WriteParamsWith memory [] [] [] state state
  | cons {ty} {place : MemoryPlace _ ty} {params value values pl pls state started stored next} :
      (if state.live.contains place.logical.root then pl = none ∧ started = state
        else memory.BeginsAt state place.logical.root pl started) →
      memory.Writes started place value stored →
      WriteParamsWith memory params values pls stored next →
      WriteParamsWith memory (⟨ty, place⟩ :: params) (value :: values) (pl.toList ++ pls) state next

/-- `ParamOutcome` at the placements `pls`. The exhausted outcome is the sealed one and consumes
no placement. -/
def ParamOutcomeWith (memory : Memory lang profile)
    (params : List (Sigma (MemoryPlace language.operands.Ty))) (values : List language.operands.Val)
    (pls : List Placement) (state next : MemoryRegisters language profile) (exhausting : Bool) : Prop :=
  if exhausting then pls = [] ∧ memory.ParamOutcome params values state next true
  else memory.WriteParamsWith params values pls state next

/-- The single-destination write of `bind`/`op` at the placements `pls`. -/
def DestOutcomeWith (memory : Memory lang profile) {ty : language.operands.Ty}
    (dst : MemoryPlace language.operands.Ty ty) (value : language.operands.Val) (pls : List Placement)
    (state next : MemoryRegisters language profile) (start exhausting : Bool) : Prop :=
  if start then memory.ParamOutcomeWith [⟨_, dst⟩] [value] pls state next exhausting
  else if exhausting then False else pls = [] ∧ memory.Writes state dst value next

def CallWith (memory : Memory lang profile) (callee : FnId)
    (dst : Option (Sigma (MemoryPlace language.operands.Ty)))
    (args : List (Sigma (MemoryRead _ lang.literal))) (pls : List Placement)
    (state next : MemoryRegisters language profile) (exhausting : Bool) : Prop :=
  ∃ values afterRead graph entry,
    memory.readOperands args state = some (values, afterRead) ∧
    memory.graphAt callee = some graph ∧ graph.blocks.find? (·.id == graph.entry) = some entry ∧
    args.map Sigma.fst = entry.params.map Sigma.fst ∧
    memory.ParamOutcomeWith entry.params values pls (calleeStart callee graph.entry afterRead dst) next exhausting

def ReturnWith (memory : Memory lang profile) (operand : Option (Sigma (MemoryRead _ lang.literal)))
    (pls : List Placement) (state next : MemoryRegisters language profile) (exhausting : Bool) : Prop :=
  ∃ caller rest values afterRead ended,
    state.callers = caller :: rest ∧
    memory.readOperands operand.toList state = some (values, afterRead) ∧
    memory.EndLocals afterRead.live afterRead ended ∧
    operand.toList.map Sigma.fst = caller.destination.toList.map Sigma.fst ∧
    memory.ParamOutcomeWith caller.destination.toList values pls
      { toMemoryFrame := caller.caller, bytes := ended.bytes, callers := rest, effects := ended.effects,
        ownership := ended.ownership, nextAddressId := ended.nextAddressId } next exhausting

def TransferWith (memory : Memory lang profile) (edge : CFGEdge (Sigma (MemoryRead _ lang.literal)))
    (pls : List Placement) (state next : MemoryRegisters language profile) (exhausting : Bool) : Prop :=
  ∃ values afterRead block,
    memory.readOperands edge.arguments state = some (values, afterRead) ∧
    memory.blockAt {state with block := edge.target} = some block ∧
    edge.arguments.map Sigma.fst = block.params.map Sigma.fst ∧
    memory.ParamOutcomeWith block.params values pls {afterRead with block := edge.target, instruction := 0}
      next exhausting

/-- **`InstructionStepWith` at the choice `c`**: the same rules, with every allocation at the next
placement of `c` and the operation answer read from `c`. -/
def InstructionStepChoice (memory : Memory lang profile) (c : StepChoice language)
    (state next : MemoryRegisters language profile) (logical startDefinitions : Bool) (instruction : MemoryInst lang)
    (exhausting : Bool) : Prop := match instruction with
  | .bind dst src => c.answer = none ∧
    ∃ value afterRead stored, memory.readValue state src = some (value, afterRead) ∧
      memory.DestOutcomeWith dst value c.placements afterRead stored (logical || startDefinitions) exhausting ∧
      next = stored.advance
  | .assign dst src => if exhausting then False else c.placements = [] ∧ c.answer = none ∧
    ∃ value afterRead stored, memory.readValue state src = some (value, afterRead) ∧
      memory.Writes afterRead dst value stored ∧ next = stored.advance
  | @MemoryInst.op _ _ opcode types ty dst _ args checks addresses =>
    ∃ values afterReads operands result effects changed stored, c.answer = some (result, effects, changed) ∧
      memory.readArgs args state = some (values, afterReads) ∧
      firstTrap (.operator opcode) values checks = none ∧
      addresses.mapM (memory.resolveAddress (prepareAddresses afterReads addresses) logical) = some operands ∧
      let ready := prepareAddresses afterReads addresses
      let before := operationStore ready logical
      language.operation memory.declarations opcode types ty values profile.memoryTarget operands before result effects changed ∧
      List.map Prod.fst changed.addressedValues = List.map Prod.fst before.addressedValues ∧
      let afterOperation := applyOperation ready logical changed
      memory.DestOutcomeWith dst result c.placements afterOperation stored (logical || startDefinitions) exhausting ∧
      next = {stored.advance with effects := stored.effects ++ effects}
  | @MemoryInst.addWithOverflow _ _ t dst flag lhs rhs => c.answer = none ∧
    language.scalarType (lang.intTy t) = some (.int t) ∧
    language.scalarType lang.bool = some .bool ∧
    placesDisjoint dst.logical flag.logical ∧
    ∃ lv afterLhs rv afterReads x y stored,
      memory.readValue state lhs = some (lv, afterLhs) ∧
      memory.readValue afterLhs rhs = some (rv, afterReads) ∧
      language.valueShape ▸ lv = CoreValue.scalar (.int t x) ∧
      language.valueShape ▸ rv = CoreValue.scalar (.int t y) ∧
      let sum : language.operands.Val :=
        language.valueShape.symm ▸ CoreValue.scalar (.int t (wrapping t .add x y))
      let overflowed : language.operands.Val :=
        language.valueShape.symm ▸ CoreValue.scalar (.bool (decide (checked t .add x y = .error .overflow)))
      (if logical || startDefinitions then
        memory.ParamOutcomeWith [⟨_, dst⟩, ⟨_, flag⟩] [sum, overflowed] c.placements afterReads stored exhausting
      else if exhausting then False
      else c.placements = [] ∧ ∃ mid, memory.Writes afterReads dst sum mid ∧ memory.Writes mid flag overflowed stored) ∧
      next = stored.advance
  | .beginLifetime place => c.answer = none ∧
    if exhausting then c.placements = [] ∧ memory.BeginExhausted state place else
    ∃ pl started, c.placements = pl.toList ∧ memory.BeginsAt state place pl started ∧ next = started.advance
  | .endLifetime place => if exhausting then False else c.placements = [] ∧ c.answer = none ∧
    ∃ ended, memory.Ends state place ended ∧ next = ended.advance
  | @MemoryInst.destructure _ _ ty src bindings => c.answer = none ∧
    ∃ value afterRead fields stored,
      memory.readValue state (if language.operands.isCopy ty then .copy src else .move src) =
        some (value, afterRead) ∧
      DestructureFields language memory.declarations ty value (bindings.map fun (field, dst) => (field, dst.1)) ∧
      bindings.mapM (fun binding => language.field value [binding.1]) = some fields ∧
      memory.ParamOutcomeWith (bindings.map Prod.snd) fields c.placements afterRead stored exhausting ∧
      next = stored.advance
  | .call callee dst args checks => c.answer = none ∧
    memory.instructionTrap state (.call callee dst args checks) = none ∧
      memory.CallWith callee dst args c.placements state next exhausting

def ControlStepChoice (memory : Memory lang profile) (c : StepChoice language)
    (state next : MemoryRegisters language profile)
    (ending : MemoryTerm lang) (exhausting : Bool) : Prop := c.answer = none ∧ match ending with
  | .jump edge => memory.TransferWith edge c.placements state next exhausting
  | .branch test yes no =>
    ∃ value afterRead flag, memory.readValue state test = some (value, afterRead) ∧
      language.operands.test value = some flag ∧
      memory.TransferWith (if flag then yes else no) c.placements afterRead next exhausting
  | .ret value => memory.ReturnWith value c.placements state next exhausting
  | .trap .. | .invalid => False

def StepOutcomeChoice (memory : Memory lang profile) (c : StepChoice language)
    (state next : MemoryRegisters language profile) (exhausting : Bool) (startDefinitions : Bool := false) : Prop :=
  ∃ block, memory.blockAt state = some block ∧
    match block.body[state.instruction]? with
    | some op => memory.InstructionStepChoice c state next false startDefinitions op.instruction exhausting
    | none => state.instruction = block.body.length ∧ memory.ControlStepChoice c state next block.ending exhausting

/-- **`Memory.Step` at the choice `c`.** -/
def StepWith (memory : Memory lang profile) (c : StepChoice language)
    (state next : MemoryRegisters language profile) (startDefinitions : Bool := false) : Prop :=
  if state.resourceExhausted then False else if next.resourceExhausted then
    next = {state with resourceExhausted := true} ∧
      ∃ partialState, memory.StepOutcomeChoice c state partialState true startDefinitions
  else memory.StepOutcomeChoice c state next false startDefinitions

/-! ## Allocation requests -/

/-- **An allocation request**: fresh layouts, reserved in order, on a heap. The request of a step
is in `SSARenamingRequest`; the agreement of matched requests under `StateRel` is stated per step
kind next to the step's simulation (`edge_request_agree`, `entry_request_agree`,
`dest_request_agree`, `located_request_agree`). -/
structure Request where
  heap : Mem.Memory
  layouts : List Layout

/-- `pls` fits the request at the physical ceiling: each layout is placed, in order, at the next
placement of `pls`, and `pls` is used up exactly. -/
def Request.Fits (r : Request) (profile : Profile) (pls : List Placement) : Prop :=
  ReservationsAt profile.memoryTarget profile.memoryTarget.addressCeiling r.layouts r.heap pls

/-- A request with no layout is fitted only by the empty placement list. -/
theorem Request.fits_nil {heap : Mem.Memory} {pls : List Placement} :
    Request.Fits ⟨heap, []⟩ profile pls ↔ pls = [] := Iff.rfl

/-- The request of a parameter write from `s`: its fresh layouts on the heap of `s`. -/
def writeRequest (memory : Memory lang profile) (s : MemoryRegisters language profile)
    (ps : List (Sigma (MemoryPlace language.operands.Ty))) : Request :=
  ⟨s.bytes, memory.freshLayouts s (ps.map fun p => p.2.logical.root)⟩

/-- The request of the single-destination write of `bind`/`op`: a parameter write when it starts
the destination, nothing otherwise. -/
def destRequest (memory : Memory lang profile) (s : MemoryRegisters language profile)
    {ty : language.operands.Ty} (dst : MemoryPlace language.operands.Ty ty) (start : Bool) : Request :=
  if start then memory.writeRequest s [⟨_, dst⟩] else ⟨s.bytes, []⟩

/-! ## Anti-vacuity: every sealed step is a step at some choice, and conversely -/

theorem begins_iff_beginsAt {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {p : PlaceId} : memory.Begins s p n ↔ ∃ pl, memory.BeginsAt s p pl n := by
  constructor
  · rintro ⟨hl, ⟨hv, rfl⟩ | ⟨hm, l, hl', ⟨hz, rfl⟩ | ⟨hp, sp, b, blk, by', ha, rfl⟩⟩⟩
    · exact ⟨none, hl, .inl ⟨hv, rfl, rfl⟩⟩
    · exact ⟨none, hl, .inr ⟨hm, l, hl', .inl ⟨hz, rfl, rfl⟩⟩⟩
    · exact ⟨some (sp, b), hl, .inr ⟨hm, l, hl', .inr ⟨hp, sp, b, blk, by', rfl, ha, rfl⟩⟩⟩
  · rintro ⟨pl, hl, ⟨hv, -, rfl⟩ | ⟨hm, l, hl', ⟨hz, -, rfl⟩ | ⟨hp, sp, b, blk, by', -, ha, rfl⟩⟩⟩
    · exact ⟨hl, .inl ⟨hv, rfl⟩⟩
    · exact ⟨hl, .inr ⟨hm, l, hl', .inl ⟨hz, rfl⟩⟩⟩
    · exact ⟨hl, .inr ⟨hm, l, hl', .inr ⟨hp, sp, b, blk, by', ha, rfl⟩⟩⟩

theorem BeginsAt.begins {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {p : PlaceId} {pl : Option Placement} (h : memory.BeginsAt s p pl n) : memory.Begins s p n :=
  begins_iff_beginsAt.mpr ⟨pl, h⟩

theorem WriteParamsWith.writeParams {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls : List Placement} {s n : MemoryRegisters language profile}
    (h : memory.WriteParamsWith ps vs pls s n) : memory.WriteParams ps vs s n false := by
  induction h with
  | nil => exact .nil _
  | cons hs hw _ ih =>
    refine .cons ?_ hw ih
    split
    · rename_i hc; rw [ite_eq_left hc] at hs; exact hs.2
    · rename_i hc; rw [ite_eq_right hc] at hs; exact hs.begins

theorem WriteParams.toWith {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s n : MemoryRegisters language profile} {ex : Bool} {c : Nat}
    (h : memory.WriteParams ps vs s n ex c) (hex : ex = false)
    (hc : c = profile.memoryTarget.addressCeiling) : ∃ pls, memory.WriteParamsWith ps vs pls s n := by
  induction h with
  | nil => exact ⟨[], .nil _⟩
  | cons hs hw _ ih =>
    subst hc
    obtain ⟨pls, hp⟩ := ih hex rfl
    split at hs
    · rename_i hcon
      exact ⟨none.toList ++ pls, .cons (by rw [ite_eq_left hcon]; exact ⟨rfl, hs⟩) hw hp⟩
    · rename_i hcon
      obtain ⟨pl, hb⟩ := begins_iff_beginsAt.mp hs
      exact ⟨pl.toList ++ pls, .cons (by rw [ite_eq_right hcon]; exact hb) hw hp⟩
  | exhausted => cases hex

theorem writeParams_iff {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s n : MemoryRegisters language profile} :
    memory.WriteParams ps vs s n false ↔ ∃ pls, memory.WriteParamsWith ps vs pls s n :=
  ⟨fun h => h.toWith rfl rfl, fun ⟨_, h⟩ => h.writeParams⟩

theorem paramOutcome_iff {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s n : MemoryRegisters language profile} {ex : Bool} :
    memory.ParamOutcome ps vs s n ex ↔ ∃ pls, memory.ParamOutcomeWith ps vs pls s n ex := by
  cases ex with
  | true => exact ⟨fun h => ⟨[], rfl, h⟩, fun ⟨_, _, h⟩ => h⟩
  | false => exact writeParams_iff

theorem destOutcome_iff {memory : Memory lang profile} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {s n : MemoryRegisters language profile} {b ex : Bool} :
    (if b then memory.ParamOutcome [⟨_, dst⟩] [v] s n ex
      else if ex then False else memory.Writes s dst v n) ↔
    ∃ pls, memory.DestOutcomeWith dst v pls s n b ex := by
  unfold DestOutcomeWith
  cases b with
  | true => exact paramOutcome_iff
  | false =>
    cases ex with
    | true => simp
    | false => exact ⟨fun h => ⟨[], rfl, h⟩, fun ⟨_, _, h⟩ => h⟩

theorem call_iff {memory : Memory lang profile} {callee : FnId}
    {dst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {args : List (Sigma (MemoryRead _ lang.literal))} {s n : MemoryRegisters language profile} {ex : Bool} :
    memory.Call callee dst args s n ex ↔ ∃ pls, memory.CallWith callee dst args pls s n ex := by
  constructor
  · rintro ⟨v, a, g, e, h1, h2, h3, h4, h5⟩
    obtain ⟨pls, h⟩ := paramOutcome_iff.mp h5
    exact ⟨pls, v, a, g, e, h1, h2, h3, h4, h⟩
  · rintro ⟨pls, v, a, g, e, h1, h2, h3, h4, h5⟩
    exact ⟨v, a, g, e, h1, h2, h3, h4, paramOutcome_iff.mpr ⟨pls, h5⟩⟩

theorem return_iff {memory : Memory lang profile} {operand : Option (Sigma (MemoryRead _ lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool} :
    memory.Return operand s n ex ↔ ∃ pls, memory.ReturnWith operand pls s n ex := by
  constructor
  · rintro ⟨c, r, v, a, e, h1, h2, h3, h4, h5⟩
    obtain ⟨pls, h⟩ := paramOutcome_iff.mp h5
    exact ⟨pls, c, r, v, a, e, h1, h2, h3, h4, h⟩
  · rintro ⟨pls, c, r, v, a, e, h1, h2, h3, h4, h5⟩
    exact ⟨c, r, v, a, e, h1, h2, h3, h4, paramOutcome_iff.mpr ⟨pls, h5⟩⟩

theorem transfer_iff {memory : Memory lang profile} {edge : CFGEdge (Sigma (MemoryRead _ lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool} :
    memory.Transfer edge s n ex ↔ ∃ pls, memory.TransferWith edge pls s n ex := by
  constructor
  · rintro ⟨v, a, b, h1, h2, h3, h4⟩
    obtain ⟨pls, h⟩ := paramOutcome_iff.mp h4
    exact ⟨pls, v, a, b, h1, h2, h3, h⟩
  · rintro ⟨pls, v, a, b, h1, h2, h3, h4⟩
    exact ⟨v, a, b, h1, h2, h3, paramOutcome_iff.mpr ⟨pls, h4⟩⟩

theorem outcome_iff {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s n : MemoryRegisters language profile} {b ex : Bool} {P : Prop} :
    (if b then memory.ParamOutcome ps vs s n ex else if ex then False else P) ↔
    ∃ pls, (if b then memory.ParamOutcomeWith ps vs pls s n ex else if ex then False else pls = [] ∧ P) := by
  cases b with
  | true => exact paramOutcome_iff
  | false =>
    cases ex with
    | true => simp
    | false => exact ⟨fun h => ⟨[], rfl, h⟩, fun ⟨_, _, h⟩ => h⟩

theorem instructionStepWith_iff {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {logical sd ex : Bool} {inst : MemoryInst lang} :
    memory.InstructionStepWith s n logical sd inst ex ↔
      ∃ c : StepChoice language, memory.InstructionStepChoice c s n logical sd inst ex := by
  cases inst with
  | bind dst src =>
    simp only [InstructionStepWith, InstructionStepChoice, DestOutcomeWith]
    constructor
    · rintro ⟨v, a, st, h1, h2, h3⟩
      obtain ⟨pls, h⟩ := outcome_iff.mp h2
      exact ⟨⟨pls, none⟩, rfl, v, a, st, h1, h, h3⟩
    · rintro ⟨c, -, v, a, st, h1, h2, h3⟩
      exact ⟨v, a, st, h1, outcome_iff.mpr ⟨_, h2⟩, h3⟩
  | assign dst src =>
    simp only [InstructionStepWith, InstructionStepChoice]
    cases ex
    · simp only [Bool.false_eq_true, ↓reduceIte]
      constructor
      · rintro ⟨v, a, st, h⟩; exact ⟨⟨[], none⟩, rfl, rfl, v, a, st, h⟩
      · rintro ⟨c, -, -, h⟩; exact h
    · simp
  | op =>
    simp only [InstructionStepWith, InstructionStepChoice, DestOutcomeWith]
    constructor
    · rintro ⟨vs, ar, ops, r, e, ch, st, h1, h2, h3, h4, h5, h6, h7⟩
      obtain ⟨pls, h⟩ := outcome_iff.mp h6
      exact ⟨⟨pls, some (r, e, ch)⟩, vs, ar, ops, r, e, ch, st, rfl, h1, h2, h3, h4, h5, h, h7⟩
    · rintro ⟨c, vs, ar, ops, r, e, ch, st, -, h1, h2, h3, h4, h5, h6, h7⟩
      exact ⟨vs, ar, ops, r, e, ch, st, h1, h2, h3, h4, h5, outcome_iff.mpr ⟨_, h6⟩, h7⟩
  | addWithOverflow =>
    simp only [InstructionStepWith, InstructionStepChoice]
    constructor
    · rintro ⟨h1, h2, h3, lv, al, rv, ar, x, y, st, h4, h5, h6, h7, h8, h9⟩
      obtain ⟨pls, h⟩ := outcome_iff.mp h8
      exact ⟨⟨pls, none⟩, rfl, h1, h2, h3, lv, al, rv, ar, x, y, st, h4, h5, h6, h7, h, h9⟩
    · rintro ⟨c, -, h1, h2, h3, lv, al, rv, ar, x, y, st, h4, h5, h6, h7, h8, h9⟩
      exact ⟨h1, h2, h3, lv, al, rv, ar, x, y, st, h4, h5, h6, h7, outcome_iff.mpr ⟨_, h8⟩, h9⟩
  | beginLifetime place =>
    simp only [InstructionStepWith, InstructionStepChoice]
    cases ex
    · simp only [Bool.false_eq_true, ↓reduceIte]
      constructor
      · rintro ⟨st, h1, h2⟩
        obtain ⟨pl, h⟩ := begins_iff_beginsAt.mp h1
        exact ⟨⟨pl.toList, none⟩, rfl, pl, st, rfl, h, h2⟩
      · rintro ⟨c, -, pl, st, -, h1, h2⟩
        exact ⟨st, h1.begins, h2⟩
    · simp only [↓reduceIte]
      exact ⟨fun h => ⟨⟨[], none⟩, rfl, rfl, h⟩, fun ⟨_, _, _, h⟩ => h⟩
  | endLifetime place =>
    simp only [InstructionStepWith, InstructionStepChoice]
    cases ex
    · simp only [Bool.false_eq_true, ↓reduceIte]
      exact ⟨fun h => ⟨⟨[], none⟩, rfl, rfl, h⟩, fun ⟨_, _, _, h⟩ => h⟩
    · simp
  | destructure =>
    simp only [InstructionStepWith, InstructionStepChoice]
    constructor
    · rintro ⟨v, a, fs, st, h1, h2, h3, h4, h5⟩
      obtain ⟨pls, h⟩ := paramOutcome_iff.mp h4
      exact ⟨⟨pls, none⟩, rfl, v, a, fs, st, h1, h2, h3, h, h5⟩
    · rintro ⟨c, -, v, a, fs, st, h1, h2, h3, h4, h5⟩
      exact ⟨v, a, fs, st, h1, h2, h3, paramOutcome_iff.mpr ⟨_, h4⟩, h5⟩
  | call =>
    simp only [InstructionStepWith, InstructionStepChoice]
    constructor
    · rintro ⟨h1, h2⟩
      obtain ⟨pls, h⟩ := call_iff.mp h2
      exact ⟨⟨pls, none⟩, rfl, h1, h⟩
    · rintro ⟨c, -, h1, h2⟩
      exact ⟨h1, call_iff.mpr ⟨_, h2⟩⟩

theorem controlStep_iff {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {ending : MemoryTerm lang} {ex : Bool} :
    memory.ControlStep s n ending ex ↔ ∃ c : StepChoice language, memory.ControlStepChoice c s n ending ex := by
  cases ending with
  | jump edge =>
    simp only [ControlStep, ControlStepChoice]
    exact ⟨fun h => let ⟨pls, h⟩ := transfer_iff.mp h; ⟨⟨pls, none⟩, rfl, h⟩,
      fun ⟨_, _, h⟩ => transfer_iff.mpr ⟨_, h⟩⟩
  | branch test yes no =>
    simp only [ControlStep, ControlStepChoice]
    constructor
    · rintro ⟨v, a, f, h1, h2, h3⟩
      obtain ⟨pls, h⟩ := transfer_iff.mp h3
      exact ⟨⟨pls, none⟩, rfl, v, a, f, h1, h2, h⟩
    · rintro ⟨c, -, v, a, f, h1, h2, h3⟩
      exact ⟨v, a, f, h1, h2, transfer_iff.mpr ⟨_, h3⟩⟩
  | ret value =>
    simp only [ControlStep, ControlStepChoice]
    exact ⟨fun h => let ⟨pls, h⟩ := return_iff.mp h; ⟨⟨pls, none⟩, rfl, h⟩,
      fun ⟨_, _, h⟩ => return_iff.mpr ⟨_, h⟩⟩
  | trap => simp [ControlStep, ControlStepChoice]
  | invalid => simp [ControlStep, ControlStepChoice]

theorem stepOutcome_iff {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {ex sd : Bool} :
    memory.StepOutcome s n ex sd ↔ ∃ c : StepChoice language, memory.StepOutcomeChoice c s n ex sd := by
  constructor
  · rintro ⟨b, hb, h⟩
    cases hop : b.body[s.instruction]? with
    | some op =>
      rw [hop] at h
      obtain ⟨c, h⟩ := instructionStepWith_iff.mp h
      exact ⟨c, b, hb, by rw [hop]; exact h⟩
    | none =>
      rw [hop] at h
      obtain ⟨c, h'⟩ := controlStep_iff.mp h.2
      exact ⟨c, b, hb, by rw [hop]; exact ⟨h.1, h'⟩⟩
  · rintro ⟨c, b, hb, h⟩
    refine ⟨b, hb, ?_⟩
    cases hop : b.body[s.instruction]? with
    | some op => rw [hop] at h; exact instructionStepWith_iff.mpr ⟨c, h⟩
    | none => rw [hop] at h; exact ⟨h.1, controlStep_iff.mpr ⟨c, h.2⟩⟩

/-- **Anti-vacuity, `Memory`**: a step is a step at some choice, and conversely. -/
theorem step_iff_stepWith {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {sd : Bool} :
    memory.Step s n sd ↔ ∃ c : StepChoice language, memory.StepWith c s n sd := by
  unfold Step StepWith
  by_cases h1 : s.resourceExhausted = true
  · simp [h1]
  · by_cases h2 : n.resourceExhausted = true
    · simp only [h1, h2, Bool.false_eq_true, ↓reduceIte]
      constructor
      · rintro ⟨rfl, p, hp⟩
        obtain ⟨c, h⟩ := stepOutcome_iff.mp hp
        exact ⟨c, rfl, p, h⟩
      · rintro ⟨c, rfl, p, hp⟩
        exact ⟨rfl, p, stepOutcome_iff.mpr ⟨c, hp⟩⟩
    · simp only [h1, h2, Bool.false_eq_true, ↓reduceIte]
      exact stepOutcome_iff

end Concrete.Interfaces.Memory

namespace Concrete.Interfaces

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## The register view at a choice -/

/-- `RegView.opStep` at the choice `c`: `.located` is `InstructionStepChoice` with
`startDefinitions`, and the synthetic transfer and load use `ParamOutcomeWith`. -/
def RegView.opStepChoice (rv : RegView lang profile) (c : StepChoice language)
    (state next : MemoryRegisters language profile) (op : MemoryViewOp lang) (exhausting : Bool) : Prop :=
  match op with
  | .located _ inst => rv.metaView.InstructionStepChoice c state next false true inst exhausting
  | .synthetic _ (.transfer dests args) =>
    let mDests : List (Sigma (MemoryPlace language.operands.Ty)) :=
      dests.map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩
    c.answer = none ∧ ∃ values afterRead stored,
      rv.metaView.readOperands args state = some (values, afterRead) ∧
      args.map Sigma.fst = dests.map Sigma.fst ∧
      rv.metaView.ParamOutcomeWith mDests values c.placements afterRead stored exhausting ∧
      next = stored.advance
  | .synthetic _ (.load mode dst src) =>
    c.answer = none ∧ ∃ value afterRead stored,
      rv.metaView.readValue state (mode.toMemoryRead src) = some (value, afterRead) ∧
      rv.metaView.ParamOutcomeWith [⟨_, dst⟩] [value] c.placements afterRead stored exhausting ∧
      next = stored.advance

def RegView.StepOutcomeChoice (rv : RegView lang profile) (c : StepChoice language)
    (s n : MemoryRegisters language profile) (exhausting : Bool) : Prop :=
  ∃ body blk, rv.bodyAt s.frame s.block = some body ∧ rv.metaView.blockAt s = some blk ∧
    match body[s.instruction]? with
    | some op => rv.opStepChoice c s n op exhausting
    | none => s.instruction = body.length ∧ rv.metaView.ControlStepChoice c s n blk.ending exhausting

/-- **`RegView.Step` at the choice `c`.** -/
def RegView.StepWith (rv : RegView lang profile) (c : StepChoice language)
    (s n : MemoryRegisters language profile) : Prop :=
  if s.resourceExhausted then False else if n.resourceExhausted then
    n = {s with resourceExhausted := true} ∧ ∃ p, rv.StepOutcomeChoice c s p true
  else rv.StepOutcomeChoice c s n false

theorem RegView.opStep_iff {rv : RegView lang profile} {s n : MemoryRegisters language profile}
    {op : MemoryViewOp lang} {ex : Bool} :
    rv.opStep s n op ex ↔ ∃ c : StepChoice language, rv.opStepChoice c s n op ex := by
  match op with
  | .located _ inst => exact Memory.instructionStepWith_iff
  | .synthetic _ (.transfer dests args) =>
    simp only [RegView.opStep, RegView.opStepChoice]
    constructor
    · rintro ⟨v, a, st, h1, h2, h3, h4⟩
      obtain ⟨pls, h⟩ := Memory.paramOutcome_iff.mp h3
      exact ⟨⟨pls, none⟩, rfl, v, a, st, h1, h2, h, h4⟩
    · rintro ⟨c, -, v, a, st, h1, h2, h3, h4⟩
      exact ⟨v, a, st, h1, h2, Memory.paramOutcome_iff.mpr ⟨_, h3⟩, h4⟩
  | .synthetic _ (.load mode dst src) =>
    simp only [RegView.opStep, RegView.opStepChoice]
    constructor
    · rintro ⟨v, a, st, h1, h2, h3⟩
      obtain ⟨pls, h⟩ := Memory.paramOutcome_iff.mp h2
      exact ⟨⟨pls, none⟩, rfl, v, a, st, h1, h, h3⟩
    · rintro ⟨c, -, v, a, st, h1, h2, h3⟩
      exact ⟨v, a, st, h1, Memory.paramOutcome_iff.mpr ⟨_, h2⟩, h3⟩

theorem RegView.stepOutcome_iff {rv : RegView lang profile} {s n : MemoryRegisters language profile}
    {ex : Bool} :
    rv.StepOutcome s n ex ↔ ∃ c : StepChoice language, rv.StepOutcomeChoice c s n ex := by
  constructor
  · rintro ⟨body, b, hbd, hb, h⟩
    cases hop : body[s.instruction]? with
    | some op =>
      rw [hop] at h
      obtain ⟨c, h⟩ := RegView.opStep_iff.mp h
      exact ⟨c, body, b, hbd, hb, by rw [hop]; exact h⟩
    | none =>
      rw [hop] at h
      obtain ⟨c, h'⟩ := Memory.controlStep_iff.mp h.2
      exact ⟨c, body, b, hbd, hb, by rw [hop]; exact ⟨h.1, h'⟩⟩
  · rintro ⟨c, body, b, hbd, hb, h⟩
    refine ⟨body, b, hbd, hb, ?_⟩
    cases hop : body[s.instruction]? with
    | some op => rw [hop] at h; exact RegView.opStep_iff.mpr ⟨c, h⟩
    | none => rw [hop] at h; exact ⟨h.1, Memory.controlStep_iff.mpr ⟨c, h.2⟩⟩

/-- **Anti-vacuity, register view**: a step is a step at some choice, and conversely. -/
theorem RegView.step_iff_stepWith {rv : RegView lang profile} {s n : MemoryRegisters language profile} :
    rv.Step s n ↔ ∃ c : StepChoice language, rv.StepWith c s n := by
  unfold RegView.Step RegView.StepWith
  by_cases h1 : s.resourceExhausted = true
  · simp [h1]
  · by_cases h2 : n.resourceExhausted = true
    · simp only [h1, h2, Bool.false_eq_true, ↓reduceIte]
      constructor
      · rintro ⟨rfl, p, hp⟩
        obtain ⟨c, h⟩ := RegView.stepOutcome_iff.mp hp
        exact ⟨c, rfl, p, h⟩
      · rintro ⟨c, rfl, p, hp⟩
        exact ⟨rfl, p, RegView.stepOutcome_iff.mpr ⟨c, hp⟩⟩
    · simp only [h1, h2, Bool.false_eq_true, ↓reduceIte]
      exact RegView.stepOutcome_iff

end Concrete.Interfaces

namespace Concrete.Interfaces

open ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

example {memory : Memory lang profile} {s n : MemoryRegisters language profile} :
    memory.Step s n ↔ ∃ c : StepChoice language, memory.StepWith c s n := by
  fail_if_success exact Iff.rfl
  exact Memory.step_iff_stepWith

example {view : RegView lang profile} {s n : MemoryRegisters language profile} :
    view.Step s n ↔ ∃ c : StepChoice language, view.StepWith c s n := by
  fail_if_success exact Iff.rfl
  exact RegView.step_iff_stepWith

end Concrete.Interfaces
