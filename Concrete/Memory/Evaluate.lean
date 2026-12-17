import Concrete.Memory.Execution

/-!
# An executable evaluator for the Slice 0 Memory subset

`Interfaces.Memory.Execution` is relational. `evaluate` runs a registered Memory program from its
entry state for at most `fuel` steps. At each state it first asks the semantics' own hosted result
(`Memory.hostedResult`); otherwise it takes one step of the subset the Slice 0 fixtures produce:
`beginLifetime` of a virtual root, `bind` and the checked operation `op` writing a whole virtual
root, with no operand addresses. Anything else, and running out of fuel, is an explicit
`Refusal`, never a guessed outcome.

`evaluate_sound`: a successful evaluation is an execution of `Interfaces.Memory.Execution` with
that observation. Each step is the semantics' own `Memory.Step` with `startDefinitions = false`,
built from `Begins`, `Writes` and the Slice 0 operation relation (`execEarlyOp_sound`).

`execEarlyOp` decides the Slice 0 operation relation. It and the virtual-write lemmas were private
to `Concrete.Backend.ValidateEmit`, which now imports them from here.
-/

namespace Concrete.Memory.Evaluate

open ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Interfaces
open ConcreteSpec.Transition (Steps)

/-! ## Writes to a whole virtual root -/

theorem validPlace_of_frame_eq {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Memory lang profile} {ty : language.operands.Ty}
    {place : MemoryPlace language.operands.Ty ty}
    {s₁ s₂ : MemoryRegisters language profile} (h : s₁.frame = s₂.frame) :
    memory.validPlace s₁ place = memory.validPlace s₂ place := by
  unfold Memory.validPlace; rw [h]

theorem loadValue_of_writeValue_virtual {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Memory lang profile} {ty : language.operands.Ty}
    {place : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {state stored : MemoryRegisters language profile}
    (hStor : place.storage = .virtual) (hPath : place.logical.path = [])
    (hMoved : state.movedFields = [])
    (hValid : memory.validPlace state place = true)
    (hW : memory.writeValue state place v = some stored) :
    memory.loadValue stored place = some v ∧
    stored.movedFields = [] ∧
    stored.resourceExhausted = state.resourceExhausted := by
  unfold Memory.writeValue at hW
  by_cases hCond : (!state.live.contains place.logical.root || !memory.mayInitialize state place) = true
  · simp only [hCond, ↓reduceIte] at hW; cases hW
  · simp only [hCond] at hW
    dsimp only [↓reduceIte, bind, Option.bind] at hW
    have hLive : state.live.contains place.logical.root = true := by
      cases hl : state.live.contains place.logical.root with
      | true => rfl
      | false => exfalso; apply hCond; rw [hl]; rfl
    cases ha : memory.authorizeWrite state place with
    | none => rw [ha] at hW; cases hW
    | some owners =>
      rw [ha, hStor] at hW
      dsimp only [Memory.replaceLocal] at hW
      rw [hPath] at hW
      simp only [List.isEmpty_nil, ↓reduceIte, bind, Option.bind, pure] at hW
      cases Option.some.inj hW
      have hM : (Memory.markWritten state place owners).movedFields = [] := by
        simp [Memory.markWritten, hMoved]
      have hInit : (Memory.markWritten state place owners).initialized.contains place.logical.root = true := by
        unfold Memory.markWritten
        dsimp only
        cases hi : state.initialized.contains place.logical.root with
        | true => simp only [↓reduceIte]; exact hi
        | false => simp
      refine ⟨?_, hM, rfl⟩
      generalize hS : ({ Memory.markWritten state place owners with
          virtualValues := (place.logical.root, v) ::
            AList.erase (Memory.markWritten state place owners).virtualValues place.logical.root } :
          MemoryRegisters language profile) = s'
      have hSFrame : s'.frame = state.frame := by rw [← hS]; rfl
      have hSLive : s'.live.contains place.logical.root = true := by rw [← hS]; exact hLive
      have hSInit : s'.initialized.contains place.logical.root = true := by rw [← hS]; exact hInit
      have hSMoved : s'.movedFields = [] := by rw [← hS]; exact hM
      have hSVirt : AList.lookup s'.virtualValues place.logical.root = some v := by
        rw [← hS]; simp [AList.lookup]
      unfold Memory.loadValue Memory.loadBacking Memory.initializedAt
      rw [hSInit, hSMoved]
      simp only [List.any_nil, Bool.not_false, Bool.and_true, ↓reduceIte]
      rw [validPlace_of_frame_eq hSFrame, hValid, hSLive]
      simp only [Bool.not_true, Bool.false_eq_true, ↓reduceIte, hStor, hSVirt, hPath, List.isEmpty_nil,
        bind, Option.bind]

/-! ## The Slice 0 operation relation, decided -/

def execEarlyOp (env : Declarations) (op : Operator) (types : List EarlyTy)
    (ty : EarlyTy) (values : List EarlyValue) : Option EarlyValue :=
  match op, types, ty, values with
  | .read, [.nominal src], .nominal dst, [.other value] =>
    if src = dst && value = dst && env.emptyLinear dst then some (.other value) else none
  | .read, [.scalar input], .scalar result, [.scalar value] =>
    if input = result ∧ value.ty = result then some (.scalar value) else none
  | .arithmetic (.plain .add), [.scalar (.int left), .scalar (.int right)],
      .scalar (.int result), [.scalar (.int lt l), .scalar (.int rt r)] =>
    if left = result ∧ right = result ∧ lt = result ∧ rt = result then
      match plain result .add l r with
      | .ok v => some (.scalar (.int result v))
      | _ => none
    else none
  | _, _, _, _ => none

def opNotNamed : Operator → Prop
  | .named _ => False
  | _ => True

theorem execEarlyOp_of_sliceOperation {slice : Slice} {env : Declarations}
    {op : Operator} {types : List (sliceLanguage slice).operands.Ty}
    {ty : (sliceLanguage slice).operands.Ty} {values : List (sliceLanguage slice).operands.Val}
    {target : Target} {addrs : List (OperationAddress (sliceLanguage slice).operands.Ty)}
    {before after : OperationStore (sliceLanguage slice).operands.Val}
    {result : (sliceLanguage slice).operands.Val} {effects : List (sliceLanguage slice).operands.Event}
    (h : (sliceLanguage slice).operation env op types ty values target addrs before result effects after)
    (hNotNamed : opNotNamed op := by trivial) :
    addrs = [] ∧ effects = [] ∧ before = after ∧ execEarlyOp env op types ty values = some result := by
  obtain ⟨hA, hOp, hE, hB⟩ := h
  refine ⟨hA, hE, hB, ?_⟩
  have aux : ∀ (op : Operator) (types : List EarlyTy) (ty : EarlyTy) (values : List EarlyValue)
      (result : EarlyValue),
      opNotNamed op →
      (sliceLanguage slice).operation env op types ty values target [] before result [] before →
      execEarlyOp env op types ty values = some result := by
    intro op types ty values result hNN h'
    have hOp := h'.2.1
    cases op with
    | named _ => exact False.elim hNN
    | read =>
      cases types with
      | nil => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
      | cons t0 r0 =>
        cases t0 with
        | nominal src =>
          cases r0 with
          | cons _ _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
          | nil =>
            cases ty with
            | scalar _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
            | nominal dst =>
              cases values with
              | nil => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
              | cons v0 vr =>
                cases v0 with
                | scalar _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                | other val =>
                  cases vr with
                  | cons _ _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                  | nil =>
                    unfold execEarlyOp
                    have hb : (if (decide (src = dst) && decide (val = dst) && env.emptyLinear dst) = true then
                        Res.ok (CoreValue.other val) else .stuck) = .ok result := hOp
                    by_cases hc : (decide (src = dst) && decide (val = dst) && env.emptyLinear dst) = true
                    · simp only [hc, ↓reduceIte] at hb ⊢; cases hb; rfl
                    · simp only [hc] at hb; cases hb
        | scalar input =>
          cases r0 with
          | cons _ _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
          | nil =>
            cases ty with
            | nominal _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
            | scalar resTy =>
              cases values with
              | nil => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
              | cons v0 vr =>
                cases v0 with
                | other _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                | scalar val =>
                  cases vr with
                  | cons _ _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                  | nil =>
                    unfold execEarlyOp
                    have hb : (if input = resTy ∧ val.ty = resTy then
                        Res.ok (CoreValue.scalar val) else .stuck) = .ok result := hOp
                    by_cases hc : input = resTy ∧ val.ty = resTy
                    · simp only [hc] at hb ⊢; cases hb; rfl
                    · simp only [hc] at hb; cases hb
    | arithmetic mOp =>
      cases mOp with
      | wrapping _ | saturating _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
      | plain ao =>
        cases ao with
        | sub | mul | div | rem | shl | shr => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
        | add =>
          cases types with
          | nil => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
          | cons t0 r0 =>
            cases t0 with
            | nominal _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
            | scalar s0 =>
              cases s0 with
              | bool | char | unit => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
              | int left =>
                cases r0 with
                | nil => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                | cons t1 r1 =>
                  cases t1 with
                  | nominal _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                  | scalar s1 =>
                    cases s1 with
                    | bool | char | unit => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                    | int right =>
                      cases r1 with
                      | cons _ _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                      | nil =>
                        cases ty with
                        | nominal _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                        | scalar s2 =>
                          cases s2 with
                          | bool | char | unit => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                          | int resInt =>
                            cases values with
                            | nil => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                            | cons v0 vr0 =>
                              cases v0 with
                              | other _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                              | scalar cv0 =>
                                cases cv0 with
                                | bool _ | char _ | unit => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                                | int lt l =>
                                  cases vr0 with
                                  | nil => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                                  | cons v1 vr1 =>
                                    cases v1 with
                                    | other _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                                    | scalar cv1 =>
                                      cases cv1 with
                                      | bool _ | char _ | unit => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                                      | int rt r =>
                                        cases vr1 with
                                        | cons _ _ => exact absurd (hOp : Res.stuck = .ok result) (by intro x; cases x)
                                        | nil =>
                                          unfold execEarlyOp
                                          have hb : (if left = resInt ∧ right = resInt ∧ lt = resInt ∧ rt = resInt then
                                              (plain resInt .add l r).map (CoreValue.scalar ∘ CVal.int resInt)
                                              else .stuck) = .ok result := hOp
                                          by_cases hc : left = resInt ∧ right = resInt ∧ lt = resInt ∧ rt = resInt
                                          · simp only [hc] at hb ⊢
                                            cases hp : plain resInt .add l r with
                                            | ok v => simp only [hp, Res.map] at hb; cases hb; rfl
                                            | trap _ => simp only [hp, Res.map] at hb; cases hb
                                            | stuck => simp only [hp, Res.map] at hb; cases hb
                                          · simp only [hc] at hb; cases hb
  exact aux op types ty values result hNotNamed ⟨rfl, hOp, rfl, rfl⟩

theorem execEarlyOp_sound {slice : Slice} {env : Declarations}
    {op : Operator} {types : List (sliceLanguage slice).operands.Ty}
    {ty : (sliceLanguage slice).operands.Ty} {values : List (sliceLanguage slice).operands.Val}
    {target : Target} {before : OperationStore (sliceLanguage slice).operands.Val}
    {result : (sliceLanguage slice).operands.Val}
    (h : execEarlyOp env op types ty values = some result) :
    (sliceLanguage slice).operation env op types ty values target [] before result [] before := by
  have aux : ∀ (op : Operator) (types : List EarlyTy) (ty : EarlyTy) (values : List EarlyValue)
      (result : EarlyValue),
      execEarlyOp env op types ty values = some result →
      (sliceLanguage slice).operation env op types ty values target [] before result [] before := by
    intro op types ty values result h'
    cases op with
    | named _ => cases h'
    | read =>
      cases types with
      | nil => cases h'
      | cons t0 r0 =>
        cases t0 with
        | nominal src =>
          cases r0 with
          | cons _ _ => cases h'
          | nil =>
            cases ty with
            | scalar _ => cases h'
            | nominal dst =>
              cases values with
              | nil => cases h'
              | cons v0 vr =>
                cases v0 with
                | scalar _ => cases h'
                | other val =>
                  cases vr with
                  | cons _ _ => cases h'
                  | nil =>
                    unfold execEarlyOp at h'
                    by_cases hc : (decide (src = dst) && decide (val = dst) && env.emptyLinear dst) = true
                    · simp only [hc, ↓reduceIte, Option.some.injEq] at h'
                      subst h'
                      refine ⟨rfl, ?_, rfl, rfl⟩
                      change (if (decide (src = dst) && decide (val = dst) && env.emptyLinear dst) = true then
                        Res.ok (CoreValue.other val) else .stuck) = .ok (.other val)
                      simp [hc]
                    · simp only [hc, Bool.false_eq_true, ↓reduceIte] at h'; cases h'
        | scalar input =>
          cases r0 with
          | cons _ _ => cases h'
          | nil =>
            cases ty with
            | nominal _ => cases h'
            | scalar resTy =>
              cases values with
              | nil => cases h'
              | cons v0 vr =>
                cases v0 with
                | other _ => cases h'
                | scalar val =>
                  cases vr with
                  | cons _ _ => cases h'
                  | nil =>
                    unfold execEarlyOp at h'
                    by_cases hc : input = resTy ∧ val.ty = resTy
                    · simp only [hc.1, hc.2, and_self, ↓reduceIte, Option.some.injEq] at h'
                      subst h'
                      refine ⟨rfl, ?_, rfl, rfl⟩
                      change (if input = resTy ∧ val.ty = resTy then
                        Res.ok (CoreValue.scalar val) else .stuck) = .ok (.scalar val)
                      simp [hc]
                    · simp only [hc, ↓reduceIte] at h'; cases h'
    | arithmetic mOp =>
      cases mOp with
      | wrapping _ | saturating _ => cases h'
      | plain ao =>
        cases ao with
        | sub | mul | div | rem | shl | shr => cases h'
        | add =>
          cases types with
          | nil => cases h'
          | cons t0 r0 =>
            cases t0 with
            | nominal _ => cases h'
            | scalar s0 =>
              cases s0 with
              | bool | char | unit => cases h'
              | int left =>
                cases r0 with
                | nil => cases h'
                | cons t1 r1 =>
                  cases t1 with
                  | nominal _ => cases h'
                  | scalar s1 =>
                    cases s1 with
                    | bool | char | unit => cases h'
                    | int right =>
                      cases r1 with
                      | cons _ _ => cases h'
                      | nil =>
                        cases ty with
                        | nominal _ => cases h'
                        | scalar s2 =>
                          cases s2 with
                          | bool | char | unit => cases h'
                          | int resInt =>
                            cases values with
                            | nil => cases h'
                            | cons v0 vr0 =>
                              cases v0 with
                              | other _ => cases h'
                              | scalar cv0 =>
                                cases cv0 with
                                | bool _ | char _ | unit => cases h'
                                | int lt l =>
                                  cases vr0 with
                                  | nil => cases h'
                                  | cons v1 vr1 =>
                                    cases v1 with
                                    | other _ => cases h'
                                    | scalar cv1 =>
                                      cases cv1 with
                                      | bool _ | char _ | unit => cases h'
                                      | int rt r =>
                                        cases vr1 with
                                        | cons _ _ => cases h'
                                        | nil =>
                                          unfold execEarlyOp at h'
                                          by_cases hc : left = resInt ∧ right = resInt ∧ lt = resInt ∧ rt = resInt
                                          · simp only [hc.1, hc.2.1, hc.2.2.1, hc.2.2.2, and_self, ↓reduceIte] at h'
                                            cases hp : plain resInt .add l r with
                                            | ok v =>
                                              simp only [hp, Option.some.injEq] at h'
                                              subst h'
                                              refine ⟨rfl, ?_, rfl, rfl⟩
                                              change (if left = resInt ∧ right = resInt ∧ lt = resInt ∧ rt = resInt then
                                                (plain resInt .add l r).map (CoreValue.scalar ∘ CVal.int resInt)
                                                else .stuck) = .ok (.scalar (.int resInt v))
                                              simp only [hc.1, hc.2.1, hc.2.2.1, hc.2.2.2, and_self, ↓reduceIte, hp]; rfl
                                            | trap _ => simp [hp] at h'
                                            | stuck => simp [hp] at h'
                                          · simp only [hc, ↓reduceIte] at h'; cases h'
  exact aux op types ty values result h

/-! ## One step of the evaluated subset -/

section Generic

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- An ordinary write (`Memory.Writes`) of `value` to a whole virtual root with no moved fields. -/
def writeVirtual (memory : Interfaces.Memory lang profile) (state : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace language.operands.Ty ty)
    (value : language.operands.Val) : Option (MemoryRegisters language profile) :=
  if place.storage != .virtual || !place.logical.path.isEmpty || !state.movedFields.isEmpty then none
  else if !(memory.validPlace state place) then none
  else if Interfaces.Memory.initializedAt state place.logical.root place.logical.path &&
      !language.operands.isCopy ty then none
  else memory.writeValue state place value

theorem writeVirtual_sound {memory : Interfaces.Memory lang profile}
    {state next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : MemoryPlace language.operands.Ty ty} {value : language.operands.Val}
    (h : writeVirtual memory state place value = some next) :
    memory.Writes state place value next ∧ next.resourceExhausted = state.resourceExhausted := by
  unfold writeVirtual at h
  cases hShape : (place.storage != .virtual || !place.logical.path.isEmpty ||
      !state.movedFields.isEmpty) with
  | true => rw [hShape] at h; cases h
  | false =>
    rw [hShape] at h
    simp only [Bool.false_eq_true, ↓reduceIte] at h
    have hStor : place.storage = .virtual := by
      cases hs : place.storage
      · rfl
      · simp [hs] at hShape
    have hPath : place.logical.path = [] := by
      cases hp : place.logical.path
      · rfl
      · simp [hp] at hShape
    have hMoved : state.movedFields = [] := by
      cases hm : state.movedFields
      · rfl
      · simp [hm] at hShape
    cases hValid : memory.validPlace state place with
    | false => simp [hValid] at h
    | true =>
      simp only [hValid, Bool.not_true, Bool.false_eq_true, ↓reduceIte] at h
      cases hCopyG : (Interfaces.Memory.initializedAt state place.logical.root place.logical.path &&
          !language.operands.isCopy ty) with
      | true => simp [hCopyG] at h
      | false =>
        simp only [hCopyG, Bool.false_eq_true, ↓reduceIte] at h
        obtain ⟨hLoad, _, hExh⟩ := loadValue_of_writeValue_virtual hStor hPath hMoved hValid h
        have hCopyImp : Interfaces.Memory.initializedAt state place.logical.root place.logical.path = true →
            language.operands.isCopy ty = true := by
          intro hi
          rw [hi, Bool.true_and] at hCopyG
          cases hc : language.operands.isCopy ty with
          | true => rfl
          | false => rw [hc] at hCopyG; cases hCopyG
        exact ⟨⟨⟨hValid, hCopyImp⟩, (fun hm => by rw [hStor] at hm; cases hm), h,
          ⟨hLoad, fun hm => by rw [hStor] at hm; cases hm⟩⟩, hExh⟩

/-- `Memory.Begins` of a virtual root that is not yet live. -/
def beginVirtual (memory : Interfaces.Memory lang profile) (state : MemoryRegisters language profile)
    (place : PlaceId) : Option (MemoryRegisters language profile) :=
  if state.live.contains place then none
  else if memory.classAt state.frame place == some .virtual then
    some {state with live := place :: state.live}
  else none

theorem beginVirtual_sound {memory : Interfaces.Memory lang profile}
    {state next : MemoryRegisters language profile} {place : PlaceId}
    (h : beginVirtual memory state place = some next) :
    memory.Begins state place next ∧ next.resourceExhausted = state.resourceExhausted := by
  unfold beginVirtual at h
  cases hLive : state.live.contains place with
  | true => simp only [hLive, ↓reduceIte] at h; cases h
  | false =>
    simp only [hLive, Bool.false_eq_true, ↓reduceIte] at h
    cases hCls : (memory.classAt state.frame place == some .virtual) with
    | false => simp [hCls] at h
    | true =>
      simp only [hCls, ↓reduceIte, Option.some.injEq] at h
      subst h
      have hNotMem : place ∉ state.live := by
        intro hm
        have : state.live.contains place = true := by simpa [List.contains_eq_mem] using hm
        rw [hLive] at this; cases this
      exact ⟨⟨hNotMem, Or.inl ⟨eq_of_beq hCls, rfl⟩⟩, rfl⟩

theorem readArgs_exhausted {memory : Interfaces.Memory lang profile} :
    {types : List language.operands.Ty} → {args : Args (MemoryRead _ lang.literal) types} →
    {state read : MemoryRegisters language profile} → {values : List language.operands.Val} →
    memory.readArgs args state = some (values, read) → read.resourceExhausted = state.resourceExhausted
  | _, .nil, _, _, _, h => by cases h; rfl
  | _, .cons _ rest, _, _, _, h => by
    obtain ⟨⟨_, after⟩, head, tail⟩ := Option.bind_eq_some_iff.mp h
    obtain ⟨⟨_, final⟩, more, eq⟩ := Option.bind_eq_some_iff.mp tail
    cases eq
    exact (readArgs_exhausted (args := rest) more).trans (Interfaces.Memory.readValue_frame head).resourceExhausted

end Generic

variable {slice : Slice} {profile : Profile}

/-- The Memory programs of a slice's registered carrier. -/
abbrev Program (slice : Slice) (profile : Profile) :=
  Interfaces.Memory (sliceLoweringLanguage slice) profile

/-- The registers of `Interfaces.Memory.Execution` on that carrier. -/
abbrev State (slice : Slice) (profile : Profile) := MemoryRegisters (sliceLanguage slice) profile

/-- One instruction of the evaluated subset, with `Memory.InstructionStepWith`'s ordinary
(not start-definition, not exhausting) outcome. -/
def instruction (memory : Program slice profile) (state : State slice profile) :
    MemoryInst (sliceLoweringLanguage slice) → Option (State slice profile)
  | .beginLifetime place => (beginVirtual memory state place).map (·.advance)
  | .bind dst src => do
    let (value, afterRead) ← memory.readValue state src
    let stored ← writeVirtual memory afterRead dst value
    return stored.advance
  | @MemoryInst.op _ _ opcode types ty dst _ args checks addresses => do
    let (values, afterReads) ← memory.readArgs args state
    if (Interfaces.Memory.firstTrap (language := sliceLanguage slice) (.operator opcode) values
        checks).isSome then none
    else if !addresses.isEmpty then none
    else
      let result ← execEarlyOp memory.declarations opcode types ty values
      let ready := Interfaces.Memory.prepareAddresses afterReads addresses
      let afterOperation :=
        Interfaces.Memory.applyOperation ready false (Interfaces.Memory.operationStore ready false)
      let stored ← writeVirtual memory afterOperation dst result
      return {stored.advance with effects := stored.effects ++ []}
  | _ => none

/-- One step of the evaluated subset from a running state: the instruction at the PC. -/
def step (memory : Program slice profile) (state : State slice profile) :
    Option (State slice profile) :=
  if state.resourceExhausted then none
  else match memory.blockAt state with
    | none => none
    | some block =>
      match block.body[state.instruction]? with
      | some op => instruction memory state op.instruction
      | none => none

theorem instruction_sound {memory : Program slice profile} {state next : State slice profile}
    {inst : MemoryInst (sliceLoweringLanguage slice)} (h : instruction memory state inst = some next) :
    memory.InstructionStepWith state next false false inst false ∧
      next.resourceExhausted = state.resourceExhausted := by
  cases inst with
  | beginLifetime place =>
    obtain ⟨started, hBegin, rfl⟩ := Option.map_eq_some_iff.mp h
    obtain ⟨begins, hExh⟩ := beginVirtual_sound hBegin
    exact ⟨⟨started, begins, rfl⟩, hExh⟩
  | bind dst src =>
    obtain ⟨⟨value, afterRead⟩, hRead, rest⟩ := Option.bind_eq_some_iff.mp h
    obtain ⟨stored, hWrite, hEq⟩ := Option.bind_eq_some_iff.mp rest
    cases Option.some.inj hEq
    obtain ⟨writes, hExh⟩ := writeVirtual_sound hWrite
    refine ⟨⟨value, afterRead, stored, hRead, ?_, rfl⟩, ?_⟩
    · simp only [Bool.or_self, Bool.false_eq_true, ↓reduceIte]
      exact writes
    · exact hExh.trans (Interfaces.Memory.readValue_frame hRead).resourceExhausted
  | @op opcode types ty dst operation args checks addresses =>
    obtain ⟨⟨values, afterReads⟩, hRead, rest⟩ := Option.bind_eq_some_iff.mp h
    dsimp only at rest
    cases hTrap : (Interfaces.Memory.firstTrap (language := sliceLanguage slice) (.operator opcode)
        values checks) with
    | some _ => simp [hTrap] at rest
    | none =>
      simp only [hTrap, Option.isSome_none, Bool.false_eq_true, ↓reduceIte] at rest
      cases addresses with
      | cons _ _ => simp at rest
      | nil =>
        simp only [List.isEmpty_nil, Bool.not_true, Bool.false_eq_true, ↓reduceIte] at rest
        obtain ⟨result, hOp, rest⟩ := Option.bind_eq_some_iff.mp rest
        obtain ⟨stored, hWrite, hEq⟩ := Option.bind_eq_some_iff.mp rest
        cases Option.some.inj hEq
        obtain ⟨writes, hExh⟩ := writeVirtual_sound hWrite
        refine ⟨⟨values, afterReads, [], result, [],
          Interfaces.Memory.operationStore (Interfaces.Memory.prepareAddresses afterReads []) false,
          stored, hRead, hTrap, rfl, execEarlyOp_sound hOp, rfl, ?_, rfl⟩, ?_⟩
        · simp only [Bool.or_self, Bool.false_eq_true, ↓reduceIte]
          exact writes
        · have read := readArgs_exhausted hRead
          exact hExh.trans read
  | assign | addWithOverflow | endLifetime | destructure | call => cases h

/-- **Each evaluated step is a step of `Interfaces.Memory.Execution`.** -/
theorem step_sound {memory : Program slice profile} {state next : State slice profile}
    (h : step memory state = some next) :
    (Interfaces.Memory.Execution (language := sliceLanguage slice)).step memory state next := by
  rw [Interfaces.Memory.execution_step_iff]
  unfold step at h
  cases hExh : state.resourceExhausted with
  | true => simp [hExh] at h
  | false =>
    simp only [hExh, Bool.false_eq_true, ↓reduceIte] at h
    cases hBlk : memory.blockAt state with
    | none => simp [hBlk] at h
    | some block =>
      simp only [hBlk] at h
      cases hBody : block.body[state.instruction]? with
      | none => simp [hBody] at h
      | some op =>
        simp only [hBody] at h
        obtain ⟨tick, hNext⟩ := instruction_sound h
        unfold Interfaces.Memory.Step
        simp only [hExh, hNext, Bool.false_eq_true, ↓reduceIte]
        exact ⟨block, hBlk, by rw [hBody]; exact tick⟩

/-! ## The evaluator -/

/-- Why an evaluation produced no observation. -/
inductive Refusal where
  /-- The step bound ran out before a hosted result. -/
  | fuel
  /-- No hosted result, and the next step is outside the evaluated subset (or stuck). -/
  | unsupported
  deriving DecidableEq, Repr

/-- Run from `state` for at most `fuel` steps: the semantics' hosted result if there is one,
otherwise one evaluated step. -/
def run (memory : Program slice profile) :
    Nat → State slice profile → Except Refusal ConcreteSpec.Transition.Observation
  | 0, _ => .error .fuel
  | fuel + 1, state =>
    match memory.hostedResult state with
    | some observation => .ok observation
    | none =>
      match step memory state with
      | some next => run memory fuel next
      | none => .error .unsupported

/-- Evaluate a Memory program from its entry state. -/
def evaluate (memory : Program slice profile) (fuel : Nat) :
    Except Refusal ConcreteSpec.Transition.Observation :=
  run memory fuel memory.entryState

theorem run_sound {memory : Program slice profile} :
    ∀ {fuel : Nat} {state : State slice profile} {o : ConcreteSpec.Transition.Observation},
      run memory fuel state = .ok o →
      ∃ q, Steps ((Interfaces.Memory.Execution (language := sliceLanguage slice)).step memory) state q ∧
        (Interfaces.Memory.Execution (language := sliceLanguage slice)).result memory q o
  | 0, _, _, h => by cases h
  | fuel + 1, state, o, h => by
    unfold run at h
    cases hRes : memory.hostedResult state with
    | some observation =>
      rw [hRes] at h
      cases h
      exact ⟨state, .nil _, hRes⟩
    | none =>
      rw [hRes] at h
      dsimp only at h
      cases hStep : step memory state with
      | none => rw [hStep] at h; cases h
      | some next =>
        rw [hStep] at h
        obtain ⟨q, path, result⟩ := run_sound h
        exact ⟨q, .cons (step_sound hStep) path, result⟩

/-- **Soundness**: a successful evaluation is an execution of the registered Memory semantics
with that observation. -/
theorem evaluate_sound {memory : Program slice profile} {fuel : Nat}
    {o : ConcreteSpec.Transition.Observation}
    (h : evaluate memory fuel = .ok o) :
    (Interfaces.Memory.Execution (language := sliceLanguage slice)).observes memory o := by
  obtain ⟨q, path, result⟩ := run_sound h
  exact ⟨q, ⟨memory.entryState, rfl, path⟩, result⟩

end Concrete.Memory.Evaluate

-- Equation lemmas `Concrete.Backend.LLVMDetermines` uses, realized here, their owner.
#guard_msgs (drop info) in #print axioms Concrete.Memory.Evaluate.execEarlyOp._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Memory.Evaluate.execEarlyOp._sparseCasesOn_5.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Memory.Evaluate.execEarlyOp._sparseCasesOn_6.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Memory.Evaluate.execEarlyOp._sparseCasesOn_7.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Memory.Evaluate.execEarlyOp._sparseCasesOn_8.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Memory.Evaluate.execEarlyOp._sparseCasesOn_9.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Memory.Evaluate.execEarlyOp._sparseCasesOn_10.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Memory.Evaluate.execEarlyOp._sparseCasesOn_11.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Memory.Evaluate.execEarlyOp._sparseCasesOn_12.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Memory.Evaluate.execEarlyOp._sparseCasesOn_13.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Memory.Evaluate.execEarlyOp._sparseCasesOn_14.else_eq
