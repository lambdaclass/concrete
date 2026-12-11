import Concrete.Memory.Refinement
import Concrete.Memory.SSARenamingResidual

namespace Concrete.Memory

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem ownBounded_readOperands {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {args values}
    (before : Own.OwnIdsBounded q.ownership)
    (read : memory.readOperands args q = some (values, next)) : Own.OwnIdsBounded next.ownership := by
  induction args generalizing q values with
  | nil =>
    cases read
    exact before
  | cons arg rest ih =>
    obtain ⟨ty, operand⟩ := arg
    simp only [Memory.readOperands] at read
    obtain ⟨⟨value, mid⟩, first, read⟩ := Option.bind_eq_some_iff.mp read
    obtain ⟨⟨tail, last⟩, remaining, eq⟩ := Option.bind_eq_some_iff.mp read
    cases eq
    exact ih (Memory.readValue_preserves_ownIdsBounded before first) remaining

private theorem ownBounded_prepareAddresses {q : MemoryRegisters language profile}
    (addresses : List (Sigma (MemoryPlace language.operands.Ty)))
    (before : Own.OwnIdsBounded q.ownership) :
    Own.OwnIdsBounded (Memory.prepareAddresses q addresses).ownership := by
  induction addresses generalizing q with
  | nil => exact before
  | cons addr rest ih =>
    unfold Memory.prepareAddresses
    rw [List.foldl_cons]
    by_cases known : (q.addressIds.lookup addr.2.logical.root).isSome = true
    · simp only [known]
      exact ih before
    · simp only [known]
      exact ih before

private theorem ownBounded_begin {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root ceiling}
    (before : Own.OwnIdsBounded q.ownership) (began : memory.Begins q root next ceiling) :
    Own.OwnIdsBounded next.ownership := by
  rcases began.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> exact before

private theorem ownBounded_end {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root}
    (before : Own.OwnIdsBounded q.ownership) (ended : memory.Ends q root next) :
    Own.OwnIdsBounded next.ownership := by
  have bounded : Own.OwnIdsBounded (match AList.lookup q.addressIds root with
      | none => q.ownership
      | some id => Own.erasePlaces q.ownership [id]) := by
    split
    · exact before
    · refine ⟨?_, before.2⟩
      intro slot member
      exact before.1 slot (List.mem_filter.mp member).1
  rcases ended.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;>
    exact bounded

private theorem ownBounded_endLocals {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {places}
    (before : Own.OwnIdsBounded q.ownership) (ended : memory.EndLocals places q next) :
    Own.OwnIdsBounded next.ownership := by
  induction ended with
  | nil => exact before
  | cons step _ ih => exact ih (ownBounded_end before step)

private theorem ownBounded_writeParams {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {params values ceiling}
    (before : Own.OwnIdsBounded q.ownership) (wrote : memory.WriteParams params values q next false ceiling) :
    Own.OwnIdsBounded next.ownership := by
  have follow {p n ps vs flag c} (wrote : memory.WriteParams ps vs p n flag c) :
      flag = false → Own.OwnIdsBounded p.ownership → Own.OwnIdsBounded n.ownership := by
    induction wrote with
    | nil => exact fun _ ready => ready
    | @cons _ pl _ _ _ state started stored _ _ _ starts saved _ ih =>
      intro flag ready
      have atWrite : Own.OwnIdsBounded started.ownership := by
        split at starts
        · cases starts
          exact ready
        · exact ownBounded_begin ready starts
      exact ih flag (Memory.writeValue_preserves_ownIdsBounded atWrite saved.2.2.1)
    | exhausted => intro impossible; cases impossible
  exact follow wrote rfl before

private theorem ownBounded_params {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {params values}
    (wrote : memory.ParamOutcome params values q next false)
    (before : Own.OwnIdsBounded q.ownership) : Own.OwnIdsBounded next.ownership :=
  ownBounded_writeParams before wrote

private theorem ownBounded_control {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {term : MemoryTerm lang}
    (before : Own.OwnIdsBounded q.ownership) (step : memory.ControlStep q next term false) :
    Own.OwnIdsBounded next.ownership := by
  cases term with
  | jump edge =>
    obtain ⟨_, _, _, reads, _, _, wrote⟩ := step
    have bounded := ownBounded_readOperands before reads
    exact ownBounded_params wrote bounded
  | branch test yes no =>
    obtain ⟨_, _, _, readFlag, _, _, _, _, reads, _, _, wrote⟩ := step
    have bounded := ownBounded_readOperands (Memory.readValue_preserves_ownIdsBounded before readFlag) reads
    exact ownBounded_params wrote bounded
  | ret op =>
    obtain ⟨_, _, _, _, _, _, reads, ended, _, wrote⟩ := step
    have bounded := ownBounded_endLocals (ownBounded_readOperands before reads) ended
    exact ownBounded_params wrote bounded
  | trap _ _ | invalid => exact step.elim

private theorem ownBounded_located {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {instruction : MemoryInst lang}
    (before : Own.OwnIdsBounded q.ownership)
    (step : memory.InstructionStepWith q next false true instruction false) :
    Own.OwnIdsBounded next.ownership := by
  cases instruction with
  | bind dst src =>
    obtain ⟨_, _, stored, read, wrote, rfl⟩ := step
    exact ownBounded_params (next := stored) wrote (Memory.readValue_preserves_ownIdsBounded before read)
  | assign dst src =>
    obtain ⟨_, _, stored, read, wrote, rfl⟩ := step
    exact Memory.writeValue_preserves_ownIdsBounded (next := stored)
      (Memory.readValue_preserves_ownIdsBounded before read) wrote.2.2.1
  | op dst opcode args checks addresses =>
    obtain ⟨_, read, _, _, _, _, stored, reads, _, _, operated, _, wrote, rfl⟩ := step
    rw [Concrete.Memory.SSARenaming.readArgs_eq_readOperands] at reads
    have afterRead := ownBounded_readOperands before reads
    have ready := ownBounded_prepareAddresses addresses afterRead
    exact ownBounded_params (next := stored) wrote
      (language.preservesOwnIdsBounded _ _ _ _ _ _ _ _ _ _ _ operated ready)
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, _, _, _, _, _, _, stored, readLeft, readRight, _, _, wrote, rfl⟩ := step
    have afterLeft := Memory.readValue_preserves_ownIdsBounded before readLeft
    exact ownBounded_params (next := stored) wrote (Memory.readValue_preserves_ownIdsBounded afterLeft readRight)
  | beginLifetime root =>
    obtain ⟨started, began, rfl⟩ := step
    exact ownBounded_begin (next := started) before began
  | endLifetime root =>
    obtain ⟨finished, ended, rfl⟩ := step
    exact ownBounded_end (next := finished) before ended
  | destructure src binds =>
    obtain ⟨_, _, _, stored, read, _, _, wrote, rfl⟩ := step
    exact ownBounded_params (next := stored) wrote (Memory.readValue_preserves_ownIdsBounded before read)
  | call callee dst args checks =>
    obtain ⟨_, _, _, _, _, reads, _, _, _, wrote⟩ := step
    have bounded := ownBounded_readOperands before reads
    exact ownBounded_params wrote bounded

private theorem ownBounded_outcome {view : RegView lang profile}
    {q next : MemoryRegisters language profile}
    (before : Own.OwnIdsBounded q.ownership) (step : view.StepOutcome q next false) :
    Own.OwnIdsBounded next.ownership := by
  obtain ⟨body, block, _, _, tick⟩ := step
  cases fetched : body[q.instruction]? with
  | none =>
    rw [fetched] at tick
    exact ownBounded_control before tick.2
  | some op =>
    rw [fetched] at tick
    cases op with
    | located _ instruction => exact ownBounded_located before tick
    | synthetic _ instruction =>
      cases instruction with
      | transfer =>
        obtain ⟨_, _, stored, reads, _, wrote, rfl⟩ := tick
        exact ownBounded_params (next := stored) wrote (ownBounded_readOperands before reads)
      | load =>
        obtain ⟨_, _, stored, read, wrote, rfl⟩ := tick
        exact ownBounded_params (next := stored) wrote (Memory.readValue_preserves_ownIdsBounded before read)

/-- A decoded execution issues no out-of-range ownership identity. -/
theorem register_reachable_ownIdsBounded {view : RegView lang profile}
    {q : MemoryRegisters language profile} (reached : registerExecution.finite view q) :
    Own.OwnIdsBounded q.ownership := by
  apply finite_invariant registerExecution view (fun q => Own.OwnIdsBounded q.ownership) _ _ reached
  · intro q initial
    have eq : q = view.entryState := initial
    rw [eq]
    exact Own.OwnIdsBounded.empty
  · intro q next before tick
    have ran := tick.2.1
    unfold RegView.Step at ran
    cases old : q.resourceExhausted <;> simp only [old, Bool.false_eq_true, ↓reduceIte] at ran
    · cases new : next.resourceExhausted <;> simp only [new, Bool.false_eq_true, ↓reduceIte] at ran
      · exact ownBounded_outcome before ran
      · obtain ⟨rfl, _⟩ := ran
        exact before

/-- An unaddressed lifetime uses a fresh implicit owner. It can be retired
when its value is Copy or the root is already uninitialized. -/
theorem canEnd_of_detached {target : Memory lang profile}
    {q : MemoryRegisters language profile} {root ty}
    (typed : target.rootType q.frame root = some ty) (plain : AList.lookup q.addressIds root = none)
    (bounded : Own.OwnIdsBounded q.ownership)
    (available : q.initialized.contains root = true → language.operands.isCopy ty = true) :
    target.canEnd q root = true := by
  let id : Hybrid.Place := ⟨max q.nextAddressId q.ownership.nextPlace⟩
  have slotApart (slot : Own.Slot) (member : slot ∈ q.ownership.slots) : slot.place ≠ id := by
    intro eq
    have small := bounded.1 slot member
    rw [eq] at small
    exact (Nat.not_lt_of_ge (Nat.le_max_right _ _)) small
  have loanApart (loan) (member : loan ∈ q.ownership.loans) : loan.root ≠ id := by
    intro eq
    have small := bounded.2 loan member
    rw [eq] at small
    exact (Nat.not_lt_of_ge (Nat.le_max_right _ _)) small
  have fresh : Own.slot q.ownership id = none :=
    List.find?_eq_none.mpr fun slot member eq => slotApart slot member (eq_of_beq eq)
  have drops (status : Own.Status)
      (ready : language.operands.isCopy ty = true ∨ status = .moved) :
      Own.canDropPlaces (target.ownerView q root ty status).1
        [(target.ownerView q root ty status).2] = true := by
    unfold Memory.ownerView
    rw [plain]
    dsimp only [Option.getD_none]
    rw [show Own.slot q.ownership ⟨max q.nextAddressId q.ownership.nextPlace⟩ = none from fresh]
    rcases ready with copy | rfl <;> simp [Own.canDropPlaces, ← show id = ⟨max q.nextAddressId q.ownership.nextPlace⟩ from rfl,
      *]
    all_goals
      exact ⟨fun slot member => .inr (.inl (.inl (slotApart slot member))), loanApart⟩
  unfold Memory.canEnd Memory.endOwnerView
  rw [typed]
  simp only [Option.map_some, Option.any_some]
  cases h : q.initialized.contains root
  · simp only [Bool.not_false, Bool.true_or, ite_true]
    exact drops .moved (.inr rfl)
  · split
    · exact drops .moved (.inr rfl)
    · exact drops .owned (.inl (available h))

end Concrete.Memory
