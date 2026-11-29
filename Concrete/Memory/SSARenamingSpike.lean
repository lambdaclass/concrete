import Concrete.Interfaces.Contracts
import Concrete.Interfaces.Formation

/-!
# Phase 4 Proof Spike: `Memory → SSA` Simulation Invariant, `RenamingOf`, and Step Proofs

Unsealed spike module for IR1 redesign round 1. Proves the core building blocks of the
planned `RenamingOf.refines` simulation theorem directly against the frozen `Memory`
semantics (`Concrete.Interfaces.Contracts` and `ConcreteSpec.Core.Own`), without editing
any sealed file:

1. **Local IR1 carriers & `RegView` semantics** (`ReadMode`, `SSADest`, `CFGSite`,
   `SyntheticInst`, `RegOp`, `SpikeSSAInst`, `DecodedSynthetic`, `SpikeRegView`,
   `SpikeRegView.opStep`, `SpikeRegView.opTrap`) mirroring the approved combined design.
2. **Ownership & address-ID lemmas** (proved directly against `Concrete.Interfaces.Memory`
   and `ConcreteSpec.Core.Own`):
   - `NoVirtualAddressIds`: virtual roots never enter `addressIds` (`initial`,
     `prepareAddresses`, `resolveAddress_physical_materialized`).
   - `Own.canDropPlaces` / `Memory.canEnd` linear-root lemmas:
     `canEnd_initialized_linear_virtual_false` (dropping an initialized linear virtual root
     is impossible) and `canEnd_uninitialized_or_copy_virtual_true` (lingering dead or `Copy`
     SSA registers always pass `canEnd`).
   - **Lean witnesses of real subtleties discovered during the spike**:
     - `canEnd_linear_virtual_true_without_ownIdsBounded`: without `OwnIdsBounded`, an
       unconstrained `CoreLanguage.operation` can plant an out-of-bounds `.moved` slot at
       `max nextAddressId nextPlace` and falsify `canEnd = false` on an initialized linear
       virtual root.
     - `move_copy_readValue_none`: `Memory.readValue (.move p)` returns `none` on any `Copy`
       place (because `Own.move` rejects `x.desc.copy = true`), witnessing why
       `SyntheticInst.load` must carry explicit `ReadMode` and why virtual `SSARead.value`
       operands rely on mode consistency / `ProgramSafe`.
3. **Exact simulation invariant `R`** (relating `Memory` state `q` to `RegView` state `q'`
   via a pre-read prefix witness `(preOps, pending)` and `StateRel`, including `ownerOf`
   linear-root bijection (`linearOwned` + `linearRhoOwner`), `NoVirtualAddressIds`,
   `OwnIdsBounded`, `noVirtZero`, and `initialized.Nodup`).
4. **Shape of readable inductive `RenamingOf`** (with `DefNonInterfering` enforcing
   loop-safe non-interference at register definitions and left-to-right pre-load order).
5. **Fully proved step cases (zero `sorry`, standard Lean axioms only)**:
   - `synthetic_load_stutter_simulates`: full `.synthetic site (.load mode dst src)` stutter
     step for both `mode = .copy` and `mode = .move` (whole-root and projected-field moves),
     plus `synthetic_load_cannot_exhaust`.
   - `bind_virtual_step_simulates`: full `.bind` step to a virtual register (covering both
     `Copy` and linear destinations, fresh and loop re-entry definitions, literal and
     virtual `.copy`/`.move` sources).
   - `op_virtual_step_simulates`: full `.op` step with arbitrary `Args` and arbitrary
     `addresses` (`prepareAddresses`, `resolveAddress`, `operationStore`, `applyOperation`,
     `firstTrap`, `effects`).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

/-! ## 1. Local IR1 Carriers & `RegView` Semantics -/

/-- Explicit operand read mode carried by synthetic `load` instructions so that
`MemoryViewOp` reproduces `Memory.readValue` on both `Copy` and non-`Copy` places. -/
inductive ReadMode where
  | copy
  | move
  deriving DecidableEq, Repr

def ReadMode.toMemoryRead {Ty : Type} {Literal : Ty → Type} {ty : Ty}
    (mode : ReadMode) (place : MemoryPlace Ty ty) : MemoryRead Ty Literal ty :=
  match mode with
  | .copy => .copy place
  | .move => .move place

/-- Unified SSA instruction destination: virtual scalar register or materialized place. -/
inductive SSADest (Ty : Type) : Ty → Type where
  | reg {ty : Ty} (value : SSAValue Ty ty) : SSADest Ty ty
  | place {ty : Ty} (place : Place Ty ty) : SSADest Ty ty

/-- Structural provenance for compiler-synthesized register operations. -/
inductive CFGSite where
  | entryPrologue (fn : FnId)
  | jumpEdge (fn : FnId) (source : BlockId) (target : BlockId)
  | jumpArg (fn : FnId) (source : BlockId) (target : BlockId) (index : Nat)
  | branchCond (fn : FnId) (source : BlockId)
  | branchYes (fn : FnId) (source : BlockId) (target : BlockId)
  | branchYesArg (fn : FnId) (source : BlockId) (target : BlockId) (index : Nat)
  | branchNo (fn : FnId) (source : BlockId) (target : BlockId)
  | branchNoArg (fn : FnId) (source : BlockId) (target : BlockId) (index : Nat)
  | returnVal (fn : FnId) (source : BlockId)
  | instOperand (fn : FnId) (source : BlockId) (instIndex : Nat) (operandIndex : Nat)
  deriving DecidableEq, Repr

/-- Compiler-synthesized register operations, excluded from `MemoryInst` by type. -/
inductive SyntheticInst {Ty : Type} (lang : LoweringLanguage Ty) where
  | transfer (dests : List (Sigma (SSADest Ty)))
      (args : List (Sigma (SSARead Ty lang.literal)))
  | load (mode : ReadMode) {ty : Ty} (dst : SSAValue Ty ty) (src : Place Ty ty)

/-- Split-provenance register operation: lexical instructions carry `Origin`, while
synthesized glue carries `CFGSite` and cannot forge an `Origin` or trap. -/
inductive RegOp (Inst Synth : Type) where
  | located (origin : Origin) (instruction : Inst)
  | synthetic (site : CFGSite) (instruction : Synth)

/-- IR1 SSA instruction carrier (local to this spike): retains `checks` on `op`/`call`,
uses `SSADest`, omits `load` (in `SyntheticInst`) and `addWithOverflow` (BIR-only). -/
inductive SpikeSSAInst {Ty : Type} (lang : LoweringLanguage Ty) where
  | op {opcode : Operator} {types : List Ty} {ty : Ty} (dst : SSADest Ty ty)
      (op : lang.operation opcode types ty) (args : Args (SSARead Ty lang.literal) types)
      (checks : List OperationCheck := []) (addresses : List (Sigma (Place Ty)) := [])
  | destructure {ty : Ty} (src : SSAAggregate Ty ty)
      (bindings : List (FieldId × Sigma (SSADest Ty)))
  | assign {ty : Ty} (dst : Place Ty ty) (src : SSARead Ty lang.literal ty)
  | beginLifetime (place : PlaceId)
  | endLifetime (place : PlaceId)
  | call (callee : FnId) (dst : Option (Sigma (SSADest Ty)))
      (args : List (Sigma (SSARead Ty lang.literal))) (checks : List OperationCheck := [])

/-- Decoded synthetic operations in `SSA.memoryView` / `BIR.memoryView`. -/
inductive DecodedSynthetic {Ty : Type} (lang : LoweringLanguage Ty) where
  | transfer (dests : List (Sigma (MemoryPlace Ty)))
      (args : List (Sigma (MemoryRead Ty lang.literal)))
  | load (mode : ReadMode) {ty : Ty} (dst : MemoryPlace Ty ty) (src : MemoryPlace Ty ty)

abbrev MemoryViewOp {Ty : Type} (lang : LoweringLanguage Ty) :=
  RegOp (MemoryInst lang) (DecodedSynthetic lang)

/-- Local wrapper pairing the decoded `Memory` metadata (locals, storage, layouts,
mutableLocals, signatures, declarations — reusing the exact sealed `Memory` operations)
with `MemoryViewOp` block bodies. -/
structure SpikeRegView {Ty : Type} (lang : LoweringLanguage Ty) (profile : Profile) where
  metaView : Memory lang profile
  bodies : AList FnId (AList BlockId (List (MemoryViewOp lang)))

section Semantics

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Dedicated step rule for `MemoryViewOp`: `.located` delegates directly to
`Memory.InstructionStepWith` with `startDefinitions = true`, while `.synthetic` steps
`.transfer` and explicit-mode `.load` directly via `readOperands`/`readValue` + `ParamOutcome`. -/
def SpikeRegView.opStep (rv : SpikeRegView lang profile)
    (state next : MemoryRegisters language profile)
    (op : MemoryViewOp lang) (exhausting : Bool := false) : Prop :=
  match op with
  | .located _ inst =>
    rv.metaView.InstructionStepWith state next false true inst exhausting
  | .synthetic _ (.transfer dests args) =>
    ∃ values afterRead stored,
      rv.metaView.readOperands args state = some (values, afterRead) ∧
      args.map Sigma.fst = dests.map Sigma.fst ∧
      rv.metaView.ParamOutcome dests values afterRead stored exhausting ∧
      next = stored.advance
  | .synthetic _ (.load mode dst src) =>
    ∃ value afterRead stored,
      rv.metaView.readValue state (mode.toMemoryRead src) = some (value, afterRead) ∧
      rv.metaView.ParamOutcome [⟨_, dst⟩] [value] afterRead stored exhausting ∧
      next = stored.advance

/-- Synthetic operations never trap (`opTrap = none` by construction). -/
def SpikeRegView.opTrap (rv : SpikeRegView lang profile)
    (state : MemoryRegisters language profile) : MemoryViewOp lang → Option TrapKind
  | .located _ inst => rv.metaView.instructionTrap state inst
  | .synthetic _ _ => none

theorem SpikeRegView.opTrap_synthetic (rv : SpikeRegView lang profile)
    (state : MemoryRegisters language profile) (site : CFGSite) (synth : DecodedSynthetic lang) :
    rv.opTrap state (.synthetic site synth) = none :=
  rfl

/-! ## 2. Ownership & Address-ID Lemmas (Proved Against Real `Memory` and `Own`) -/

/-- No virtual root in the active frame ever receives an address identity. -/
def NoVirtualAddressIds (memory : Memory lang profile)
    (state : MemoryRegisters language profile) : Prop :=
  ∀ root, memory.classAt state.frame root = some .virtual →
    AList.lookup state.addressIds root = none

/-- Every slot and active loan in `Own.State` has a place identity strictly below
`own.nextPlace` (implied by `Own.WellFormed`). -/
def OwnIdsBounded (own : Own.State) : Prop :=
  (∀ s ∈ own.slots, s.place.id < own.nextPlace) ∧
  (∀ l ∈ own.loans, l.root.id < own.nextPlace)

/-- Obligation needed on `CoreLanguage.operation` (analogous to `preservesResidentHandles`)
so that `Memory.ownerView`'s unaddressed fresh place id cannot collide with stale slots
or loans after an `.op` step. -/
def PreservesOwnIdsBounded (langCore : CoreLanguage) : Prop :=
  ∀ env op inputs output values target addresses before result effects after,
    langCore.operation env op inputs output values target addresses before result effects after →
    OwnIdsBounded before.ownership →
    OwnIdsBounded after.ownership

theorem sliceLanguage_preservesOwnIdsBounded (slice : Slice) :
    PreservesOwnIdsBounded (sliceLanguage slice) := by
  intro _ _ _ _ _ _ _ before _ _ after hstep hbound
  obtain ⟨_, _, _, rfl⟩ := hstep
  exact hbound

theorem NoVirtualAddressIds.initial {memory : Memory lang profile}
    {state : MemoryRegisters language profile} (hInit : memory.Initial state) :
    NoVirtualAddressIds memory state := by
  intro root _
  have hAddr : state.addressIds = [] := hInit.2.2.2.2.2.2.2.2.2.2.2.2.2.1
  rw [hAddr]
  rfl

/-- Physical `resolveAddress` (`logical = false`) accepts only materialized places whose
root has storage class `.materialized`. -/
theorem resolveAddress_physical_materialized {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {operand : Sigma (MemoryPlace language.operands.Ty)} {addr : OperationAddress language.operands.Ty}
    (hRes : memory.resolveAddress state false operand = some addr) :
    operand.2.storage = .materialized ∧
      memory.classAt state.frame operand.2.logical.root = some .materialized := by
  letI := language.typeDecidableEq
  unfold Memory.resolveAddress at hRes
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind] at hRes
  cases hCond : (!memory.validPlace state operand.2 || !state.live.contains operand.2.logical.root ||
      !Memory.initializedAt state operand.2.logical.root operand.2.logical.path) with
  | true =>
    rw [hCond] at hRes
    simp at hRes
  | false =>
    rw [hCond] at hRes
    simp only [Bool.false_eq_true, ↓reduceIte] at hRes
    cases hAddr : AList.lookup state.addressIds operand.2.logical.root with
    | none => simp [hAddr] at hRes
    | some prov =>
      simp only [hAddr] at hRes
      cases hStor : operand.2.storage with
      | virtual => simp [hStor] at hRes
      | materialized =>
        have hValid : memory.validPlace state operand.2 = true := by
          cases hv : memory.validPlace state operand.2
          · simp [hv] at hCond
          · rfl
        unfold Memory.validPlace at hValid
        have hDec := of_decide_eq_true hValid
        rw [hStor] at hDec
        exact ⟨rfl, hDec.1⟩

private def prepareAddressOne (state : MemoryRegisters language profile)
    (operand : Sigma (MemoryPlace language.operands.Ty)) :
    MemoryRegisters language profile :=
  if (AList.lookup state.addressIds operand.2.logical.root).isSome then state
  else { state with
    addressIds := (operand.2.logical.root, ⟨state.nextAddressId⟩) :: state.addressIds
    nextAddressId := state.nextAddressId + 1 }

private theorem prepareAddresses_eq_foldl (state : MemoryRegisters language profile)
    (operands : List (Sigma (MemoryPlace language.operands.Ty))) :
    Memory.prepareAddresses state operands =
      operands.foldl prepareAddressOne state :=
  rfl

private theorem prepareAddresses_frame (state : MemoryRegisters language profile)
    (operands : List (Sigma (MemoryPlace language.operands.Ty))) :
    (Memory.prepareAddresses state operands).frame = state.frame := by
  rw [prepareAddresses_eq_foldl]
  induction operands generalizing state with
  | nil => rfl
  | cons op rest ih =>
    rw [List.foldl_cons, ih]
    unfold prepareAddressOne
    split <;> rfl

private theorem prepareAddresses_lookup_unchanged (state : MemoryRegisters language profile)
    (operands : List (Sigma (MemoryPlace language.operands.Ty))) (root : PlaceId)
    (hFresh : ∀ op ∈ operands, op.2.logical.root ≠ root) :
    AList.lookup (Memory.prepareAddresses state operands).addressIds root =
      AList.lookup state.addressIds root := by
  rw [prepareAddresses_eq_foldl]
  induction operands generalizing state with
  | nil => rfl
  | cons op rest ih =>
    have hNe : op.2.logical.root ≠ root := hFresh op List.mem_cons_self
    have hRest : ∀ x ∈ rest, x.2.logical.root ≠ root :=
      fun x hx => hFresh x (List.mem_cons_of_mem _ hx)
    rw [List.foldl_cons, ih _ hRest]
    unfold prepareAddressOne
    split
    · rfl
    · simp [AList.lookup, hNe]

/-- `prepareAddresses` never assigns an address id to any virtual root when every
addressed operand has a non-virtual root. -/
theorem NoVirtualAddressIds.prepareAddresses {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    (hNoVirt : NoVirtualAddressIds memory state)
    {operands : List (Sigma (MemoryPlace language.operands.Ty))}
    (hMat : ∀ op ∈ operands, memory.classAt state.frame op.2.logical.root ≠ some .virtual) :
    NoVirtualAddressIds memory (Memory.prepareAddresses state operands) := by
  intro root hVirt
  rw [prepareAddresses_frame] at hVirt
  have hFresh : ∀ op ∈ operands, op.2.logical.root ≠ root := by
    intro op hop hEq
    exact hMat op hop (hEq.symm ▸ hVirt)
  rw [prepareAddresses_lookup_unchanged state operands root hFresh]
  exact hNoVirt root hVirt

private theorem alist_lookup_cons_ne {κ α : Type} [DecidableEq κ]
    {k₁ k₂ : κ} {v : α} {l : AList κ α} (hNe : k₁ ≠ k₂) :
    AList.lookup ((k₁, v) :: l) k₂ = AList.lookup l k₂ := by
  simp [AList.lookup, hNe]

private theorem alist_lookup_cons_eq {κ α : Type} [DecidableEq κ]
    {k : κ} {v : α} {l : AList κ α} :
    AList.lookup ((k, v) :: l) k = some v := by
  simp [AList.lookup]

private theorem alist_lookup_erase_ne {κ α : Type} [DecidableEq κ]
    {k₁ k₂ : κ} {l : AList κ α} (hNe : k₁ ≠ k₂) :
    AList.lookup (AList.erase l k₁) k₂ = AList.lookup l k₂ := by
  induction l with
  | nil => rfl
  | cons hd tl ih =>
    obtain ⟨k, v⟩ := hd
    simp only [AList.erase]
    by_cases hHd : k = k₁
    · subst hHd
      simp only [↓reduceIte, alist_lookup_cons_ne hNe]
      exact ih
    · simp only [hHd, ↓reduceIte]
      by_cases hEq2 : k = k₂
      · subst hEq2; simp [AList.lookup]
      · rw [alist_lookup_cons_ne hEq2, alist_lookup_cons_ne hEq2]
        exact ih

private theorem alist_mem_erase_of_mem {κ α : Type} [DecidableEq κ]
    {l : AList κ α} {k k' : κ} {v : α} (h : (k', v) ∈ AList.erase l k) :
    (k', v) ∈ l := by
  induction l with
  | nil => cases h
  | cons hd tl ih =>
    obtain ⟨kh, vh⟩ := hd
    simp only [AList.erase] at h
    split at h
    · exact List.mem_cons_of_mem _ (ih h)
    · rcases List.mem_cons.mp h with hEq | hTail
      · rw [hEq]; exact List.mem_cons_self
      · exact List.mem_cons_of_mem _ (ih hTail)

private theorem alist_erase_eq_self {κ α : Type} [DecidableEq κ]
    {l : AList κ α} {k : κ} (hAbsent : ∀ v, (k, v) ∉ l) :
    AList.erase l k = l := by
  induction l with
  | nil => rfl
  | cons hd tl ih =>
    obtain ⟨k', v'⟩ := hd
    simp only [AList.erase]
    have hNe : k' ≠ k := by
      intro hEq; subst hEq
      exact hAbsent v' List.mem_cons_self
    simp only [hNe, ↓reduceIte]
    rw [ih (fun v hm => hAbsent v (List.mem_cons_of_mem _ hm))]

private theorem own_slot_none_of_lt {own : Own.State} {id : Hybrid.Place}
    (hBound : ∀ s ∈ own.slots, s.place.id < id.id) :
    Own.slot own id = none := by
  unfold Own.slot
  apply List.find?_eq_none.mpr
  intro s hs hBeq
  have hEq : s.place = id := beq_iff_eq.mp hBeq
  have hLt := hBound s hs
  rw [hEq] at hLt
  exact Nat.lt_irrefl _ hLt

/-- On any unaddressed root under `OwnIdsBounded`, `Memory.ownerView` creates a strictly
fresh slot with no pre-existing slot and no active loans, so `Own.canDropPlaces` reduces
directly to `isCopy ty || (status == .moved)`. -/
theorem ownerView_unaddressed_fresh {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {root : PlaceId} {ty : language.operands.Ty} {status : Own.Status}
    (hNoAddr : AList.lookup state.addressIds root = none)
    (hBound : OwnIdsBounded state.ownership) :
    let view := memory.ownerView state root ty status
    Own.slot state.ownership view.2 = none ∧
    (∀ l ∈ view.1.loans, l.root ≠ view.2) ∧
    Own.canDropPlaces view.1 [view.2] = (language.operands.isCopy ty || (status == .moved)) := by
  dsimp only [Memory.ownerView]
  rw [hNoAddr]
  dsimp only [Option.getD]
  have hGe : state.ownership.nextPlace ≤ (⟨max state.nextAddressId state.ownership.nextPlace⟩ : Hybrid.Place).id :=
    Nat.le_max_right _ _
  have hSlotNone : Own.slot state.ownership ⟨max state.nextAddressId state.ownership.nextPlace⟩ = none :=
    own_slot_none_of_lt (fun s hs => Nat.lt_of_lt_of_le (hBound.1 s hs) hGe)
  have hNoLoans : ∀ l ∈ state.ownership.loans, l.root ≠ ⟨max state.nextAddressId state.ownership.nextPlace⟩ := by
    intro l hl hEq
    have hLt := Nat.lt_of_lt_of_le (hBound.2 l hl) hGe
    rw [hEq] at hLt
    exact Nat.lt_irrefl _ hLt
  refine ⟨hSlotNone, hNoLoans, ?_⟩
  have hF' : (state.ownership.slots.filter (·.place != ⟨max state.nextAddressId state.ownership.nextPlace⟩)).all
      (fun x => decide (¬x.place = ⟨max state.nextAddressId state.ownership.nextPlace⟩) ||
        x.desc.copy || (x.status == .moved)) = true := by
    apply List.all_eq_true.mpr
    intro x hx
    have hNe : x.place ≠ ⟨max state.nextAddressId state.ownership.nextPlace⟩ := by
      have hB := (List.mem_filter.mp hx).2
      simpa [bne_iff_ne] using hB
    simp [hNe]
  have hL' : state.ownership.loans.all
      (fun l => decide (¬l.root = ⟨max state.nextAddressId state.ownership.nextPlace⟩)) = true := by
    apply List.all_eq_true.mpr
    intro l hl
    simp [hNoLoans l hl]
  unfold Own.canDropPlaces
  simp only [hSlotNone, Option.map, List.all_cons, List.mem_singleton,
    not_true_eq_false, decide_false, Bool.false_or, hF', hL', Bool.and_true]
  rfl

/-- **Linear-root drop impossibility lemma**: An initialized, non-`Copy`, unaddressed root
with no moved fields can NEVER pass `Memory.canEnd` (and therefore cannot be dropped by
`Memory.Ends` / `endLifetime` / `EndLocals`). -/
theorem canEnd_initialized_linear_virtual_false {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {place : PlaceId} {ty : language.operands.Ty}
    (hTy : memory.rootType state.frame place = some ty)
    (hLin : language.operands.isCopy ty = false)
    (hInit : place ∈ state.initialized)
    (hNoMoved : ∀ path, (place, path) ∉ state.movedFields)
    (hNoAddr : AList.lookup state.addressIds place = none)
    (hBound : OwnIdsBounded state.ownership) :
    memory.canEnd state place = false := by
  unfold Memory.canEnd Memory.endOwnerView
  rw [hTy]
  simp only [Option.map, Option.any]
  have hCont : state.initialized.contains place = true := List.contains_iff_mem.mpr hInit
  have hMovedNil : (state.movedFields.filterMap fun (owner, path) =>
      if owner == place then some path else none) = [] := by
    apply List.filterMap_eq_nil_iff.mpr
    intro entry hMem
    obtain ⟨owner, path⟩ := entry
    by_cases hEq : owner = place
    · subst hEq; exact absurd hMem (hNoMoved path)
    · simp [hEq]
  rw [hCont, hMovedNil]
  simp only [Bool.not_true, List.isEmpty_nil, Bool.false_and, Bool.or_self,
    Bool.false_eq_true, ↓reduceIte]
  have hFresh := (ownerView_unaddressed_fresh (memory := memory) (state := state)
    (root := place) (ty := ty) (status := .owned) hNoAddr hBound).2.2
  rw [hLin] at hFresh
  exact hFresh

theorem ends_initialized_linear_virtual_impossible {memory : Memory lang profile}
    {state next : MemoryRegisters language profile}
    {place : PlaceId} {ty : language.operands.Ty}
    (hTy : memory.rootType state.frame place = some ty)
    (hLin : language.operands.isCopy ty = false)
    (hInit : place ∈ state.initialized)
    (hNoMoved : ∀ path, (place, path) ∉ state.movedFields)
    (hNoAddr : AList.lookup state.addressIds place = none)
    (hBound : OwnIdsBounded state.ownership) :
    ¬ memory.Ends state place next := by
  intro hEnds
  have hCan := hEnds.1.2
  rw [canEnd_initialized_linear_virtual_false hTy hLin hInit hNoMoved hNoAddr hBound] at hCan
  cases hCan

/-- **Lingering-SSA-register cleanup lemma**: Every unaddressed virtual root that is either
uninitialized (consumed linear register) or `Copy` always passes `Memory.canEnd = true`,
so lingering dead SSA registers in `q'.live` never block `Return` / `EndLocals` /
`terminalObservation`. -/
theorem canEnd_uninitialized_or_copy_virtual_true {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {place : PlaceId} {ty : language.operands.Ty}
    (hTy : memory.rootType state.frame place = some ty)
    (hNoAddr : AList.lookup state.addressIds place = none)
    (hBound : OwnIdsBounded state.ownership)
    (hOk : place ∉ state.initialized ∨ language.operands.isCopy ty = true) :
    memory.canEnd state place = true := by
  unfold Memory.canEnd Memory.endOwnerView
  rw [hTy]
  simp only [Option.map, Option.any]
  rcases hOk with hNotInit | hCopy
  · have hCont : state.initialized.contains place = false := by
      cases hc : state.initialized.contains place
      · rfl
      · exact absurd (List.contains_iff_mem.mp hc) hNotInit
    rw [hCont]
    simp only [Bool.not_false, Bool.true_or, ↓reduceIte]
    have hFresh := (ownerView_unaddressed_fresh (memory := memory) (state := state)
      (root := place) (ty := ty) (status := .moved) hNoAddr hBound).2.2
    simpa using hFresh
  · generalize (if !state.initialized.contains place || _ then Own.Status.moved else Own.Status.owned) = st
    have hFresh := (ownerView_unaddressed_fresh (memory := memory) (state := state)
      (root := place) (ty := ty) (status := st) hNoAddr hBound).2.2
    rw [hCopy] at hFresh
    simpa using hFresh

/-- **Lean witness #1 (real obstruction if `OwnIdsBounded` is omitted)**:
Without `OwnIdsBounded`, an unconstrained `Own.State` with an out-of-bounds `.moved` slot
at `place = ⟨0⟩` while `nextPlace = 0` makes `Own.canDropPlaces` return `true` for a
non-`Copy`, `.owned` descriptor — showing why `CoreLanguage.operation` needs a
`preservesOwnIdsBounded` invariant alongside `preservesResidentHandles`. -/
theorem canEnd_linear_virtual_true_without_ownIdsBounded :
    let bogusOwn : Own.State := {
      slots := [⟨⟨0⟩, 0, ⟨.unit, false, false⟩, .moved⟩]
      loans := []
      frames := []
      nextPlace := 0
      nextLoan := 0
      nextActivation := 0 }
    let id : Hybrid.Place := ⟨max 0 bogusOwn.nextPlace⟩
    let slot := Own.slot bogusOwn id
    let desc : Own.Descriptor := ⟨.unit, false, false⟩
    let status := if (slot.map (·.status)).getD .owned == .moved then .moved else .owned
    let view : Own.State :=
      { bogusOwn with slots := ⟨id, 0, desc, status⟩ :: bogusOwn.slots.filter (·.place != id) }
    Own.canDropPlaces view [id] = true ∧ ¬ OwnIdsBounded bogusOwn := by
  refine ⟨by decide, ?_⟩
  intro hBound
  have hLt := hBound.1 ⟨⟨0⟩, 0, ⟨.unit, false, false⟩, .moved⟩ List.mem_cons_self
  exact Nat.not_lt_zero _ hLt

/-- Read-mode exactness for `.copy` in `Memory.readValue`. -/
theorem readValue_copy_isCopy {memory : Memory lang profile}
    {state next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace _ ty} {val : language.operands.Val}
    (h : memory.readValue state (.copy place) = some (val, next)) :
    language.operands.isCopy ty = true :=
  ((Memory.copyRead_iff memory state place val next).mp h).1

/-- Read-mode exactness for `.move` in `Memory.readValue`: `Own.move` rejects `Copy` types. -/
theorem readValue_move_not_isCopy {memory : Memory lang profile}
    {state next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace _ ty} {val : language.operands.Val}
    (h : memory.readValue state (.move place) = some (val, next)) :
    language.operands.isCopy ty = false := by
  have hSome : (memory.readValue state (.move place)).isSome = true := by rw [h]; rfl
  have hMove := ((Memory.moveRead_iff memory state place).mp hSome).1
  unfold Own.move at hMove
  simp only [Memory.ownerView, Own.slot, List.find?_cons, beq_self_eq_true,
    bind, Option.bind] at hMove
  cases hCopy : language.operands.isCopy ty
  · rfl
  · simp [hCopy] at hMove

/-- **Lean witness #2 (read-mode divergence on `Copy` `.move`)**:
On any `Copy` place, `Memory.readValue state (.move place)` is unconditionally `none`,
whereas `BIR.registerRead` decodes `SSARead.value` as `.copy` (ignoring whether the
original `MemoryRead` was `.move`). This witnesses both why `SyntheticInst.load` must
carry explicit `ReadMode` and why virtual `SSARead.value` reads rely on mode consistency
(guaranteed on reachable states by `ProgramSafe`). -/
theorem move_copy_readValue_none {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace _ ty}
    (hCopy : language.operands.isCopy ty = true) :
    memory.readValue state (.move place) = none := by
  cases h : memory.readValue state (.move place) with
  | none => rfl
  | some pair =>
    have hFalse := readValue_move_not_isCopy h
    rw [hCopy] at hFalse
    cases hFalse

private theorem readValue_frame_effects_inst {memory : Memory lang profile}
    {state next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {read : MemoryRead _ lang.literal ty}
    {val : language.operands.Val}
    (h : memory.readValue state read = some (val, next)) :
    next.frame = state.frame ∧ next.effects = state.effects ∧ next.instruction = state.instruction := by
  cases read with
  | literal lit =>
    simp only [Memory.readValue] at h
    obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp h
    cases eq
    exact ⟨rfl, rfl, rfl⟩
  | copy place =>
    obtain rfl := ((Memory.copyRead_iff ..).mp h).2.2.2
    exact ⟨rfl, rfl, rfl⟩
  | move place =>
    simp only [Memory.readValue, bind, Option.bind] at h
    cases ho : Own.move (memory.ownerView state place.logical.root ty .owned).1
        (memory.ownerView state place.logical.root ty .owned).2 <;>
      cases hv : memory.loadValue state place <;>
      simp only [ho, hv] at h <;> try contradiction
    split at h <;> obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj h) <;> exact ⟨rfl, rfl, rfl⟩

/-- A synthetic `load` targeting a virtual register can never exhaust physical allocation
space (`freshLayouts = []` so `ParamSpaceFits` is trivially satisfied). -/
theorem synthetic_load_cannot_exhaust {rv : SpikeRegView lang profile}
    {state next : MemoryRegisters language profile}
    {site : CFGSite} {mode : ReadMode} {ty : language.operands.Ty}
    {dst src : MemoryPlace _ ty}
    (hDst : rv.metaView.classAt state.frame dst.logical.root = some .virtual) :
    ¬ rv.opStep state next (.synthetic site (.load mode dst src)) true := by
  rintro ⟨val, afterRead, stored, hRead, hParam, _⟩
  have hFrame := (readValue_frame_effects_inst hRead).1
  have hEmpty : rv.metaView.freshLayouts afterRead [dst.logical.root] = [] := by
    unfold Memory.freshLayouts Memory.freshLayoutsFrom
    rw [hFrame]
    split
    · rfl
    · simp [Memory.freshLayoutsFrom, hDst]
  have hFits : rv.metaView.ParamSpaceFits [⟨ty, dst⟩] afterRead := by
    unfold Memory.ParamSpaceFits Memory.ReservationsFit
    simp only [List.map_cons, List.map_nil, hEmpty, List.foldr_nil]
  exact hParam.2.2 hFits

/-! ## 3. Exact Simulation Invariant `R` -/

/-- Per-point virtual renaming map (matching `ReferenceSSA`'s `SSAEnv`): maps each
initialized `Memory` virtual root to either a literal or a live SSA register. -/
abbrev Rho (Ty : Type) (Literal : Ty → Type) :=
  PlaceId → Option (Sigma (SSARead Ty Literal))

/-- Per-point linear register owner map: tracks which `Memory` virtual root currently
owns a non-`Copy` SSA register id. -/
abbrev OwnerMap := Nat → Option PlaceId

/-- Pending pre-loaded values produced by a synthetic `load` prefix before the matched
instruction consumes them. -/
abbrev Pending (Ty Val : Type) :=
  List (Sigma fun ty : Ty => SSAValue Ty ty × Val)

/-- Static per-frame compatibility between `mem` and `rv.metaView` at function `fn`
with register namespace offset `base` (matching `BIR.registerView`). -/
structure FrameCompat (mem : Memory lang profile) (rv : SpikeRegView lang profile)
    (fn : FnId) (base : Nat) : Prop where
  declsEq : rv.metaView.declarations = mem.declarations
  memRootsBelowBase : ∀ p ty, mem.rootType fn p = some ty → p.id < base
  memClassBelowBase : ∀ p cls, mem.classAt fn p = some cls → p.id < base
  matRootType : ∀ p, mem.classAt fn p = some .materialized →
    rv.metaView.rootType fn p = mem.rootType fn p
  matClass : ∀ p, mem.classAt fn p = some .materialized →
    rv.metaView.classAt fn p = some .materialized
  matLayout : ∀ p, mem.classAt fn p = some .materialized →
    rv.metaView.layoutAt fn p = mem.layoutAt fn p
  matMutable : ∀ p, mem.classAt fn p = some .materialized →
    (((AList.lookup rv.metaView.mutableLocals fn).getD []).contains p =
      ((AList.lookup mem.mutableLocals fn).getD []).contains p)
  regVirtual : ∀ v ty, rv.metaView.rootType fn ⟨base + v⟩ = some ty →
    rv.metaView.classAt fn ⟨base + v⟩ = some .virtual ∧
    mem.rootType fn ⟨base + v⟩ = none ∧
    mem.classAt fn ⟨base + v⟩ = none ∧
    ((AList.lookup rv.metaView.mutableLocals fn).getD []).contains ⟨base + v⟩ = true
  regClassAboveBase : ∀ p, rv.metaView.classAt fn p = some .virtual → base ≤ p.id

/-- Pointwise state relation between a (post-pre-read) `Memory` state `q` and a `RegView`
state `q'` under renaming `rho`, linear owner map `ownerOf`, and pending synthetic-load
registers `pending`. -/
structure StateRel (mem : Memory lang profile) (rv : SpikeRegView lang profile)
    (base : Nat) (rho : Rho language.operands.Ty lang.literal)
    (ownerOf : OwnerMap) (pending : Pending language.operands.Ty language.operands.Val)
    (q q' : MemoryRegisters language profile) : Prop where
  frameEq : q'.frame = q.frame
  bytesEq : q'.bytes = q.bytes
  zeroValuesEq : q'.zeroValues = q.zeroValues
  materializedEq : q'.materialized = q.materialized
  addressIdsEq : q'.addressIds = q.addressIds
  nextAddressIdEq : q'.nextAddressId = q.nextAddressId
  ownershipEq : q'.ownership = q.ownership
  movedFieldsEq : q'.movedFields = q.movedFields
  effectsEq : q'.effects = q.effects
  exhaustedEq : q'.resourceExhausted = q.resourceExhausted
  callersAddressedEq :
    q'.callers.map (fun c => (c.caller.addressIds, c.caller.zeroValues)) =
      q.callers.map (fun c => (c.caller.addressIds, c.caller.zeroValues))
  initNodupMem : q.initialized.Nodup
  initNodupReg : q'.initialized.Nodup
  ownBounded : OwnIdsBounded q.ownership
  noVirtAddrMem : NoVirtualAddressIds mem q
  noVirtAddrReg : NoVirtualAddressIds rv.metaView q'
  noVirtMovedMem : ∀ root path, mem.classAt q.frame root = some .virtual →
    (root, path) ∉ q.movedFields
  noVirtMovedReg : ∀ root path, rv.metaView.classAt q'.frame root = some .virtual →
    (root, path) ∉ q'.movedFields
  noVirtZeroMem : ∀ root val, (root, val) ∈ q.zeroValues →
    mem.classAt q.frame root ≠ some .virtual
  noVirtZeroReg : ∀ root val, (root, val) ∈ q'.zeroValues →
    rv.metaView.classAt q'.frame root ≠ some .virtual
  matLiveAgree : ∀ p, mem.classAt q.frame p = some .materialized →
    (p ∈ q'.live ↔ p ∈ q.live)
  matInitAgree : ∀ p, mem.classAt q.frame p = some .materialized →
    (p ∈ q'.initialized ↔ p ∈ q.initialized)
  regLiveValid : ∀ p, p ∈ q'.live →
    (mem.classAt q.frame p = some .materialized ∧ p ∈ q.live) ∨
    (base ≤ p.id ∧ rv.metaView.classAt q'.frame p = some .virtual)
  virtAgree : ∀ x ty, mem.classAt q.frame x = some .virtual →
    mem.rootType q.frame x = some ty → x ∈ q.initialized →
    ∃ sr : SSARead language.operands.Ty lang.literal ty,
      rho x = some ⟨ty, sr⟩ ∧
      match sr with
      | .literal lit =>
        AList.lookup q.virtualValues x = language.literal ty lit.encoding
      | .value v =>
        let r : PlaceId := ⟨base + v.id⟩
        rv.metaView.rootType q'.frame r = some ty ∧
        r ∈ q'.live ∧ r ∈ q'.initialized ∧
        AList.lookup q'.virtualValues r = AList.lookup q.virtualValues x
  pendingAgree : ∀ e ∈ pending,
    let r : PlaceId := ⟨base + e.2.1.id⟩
    rv.metaView.rootType q'.frame r = some e.1 ∧
    r ∈ q'.live ∧ r ∈ q'.initialized ∧
    AList.lookup q'.virtualValues r = some e.2.2
  pendingNodup : (pending.map fun e => e.2.1.id).Nodup
  pendingDisjointRho : ∀ e ∈ pending, ∀ x sr, rho x = some sr →
    match sr.2 with
    | .value v => v.id ≠ e.2.1.id
    | .literal _ => True
  linearOwned : ∀ v ty,
    rv.metaView.rootType q'.frame ⟨base + v⟩ = some ty →
    language.operands.isCopy ty = false →
    ⟨base + v⟩ ∈ q'.initialized →
    (∃ val, ⟨ty, ⟨v⟩, val⟩ ∈ pending) ∨
    (∃ x, ownerOf v = some x ∧
      mem.classAt q.frame x = some .virtual ∧
      mem.rootType q.frame x = some ty ∧
      x ∈ q.initialized ∧
      rho x = some ⟨ty, .value ⟨v⟩⟩)
  linearRhoOwner : ∀ x ty v,
    mem.classAt q.frame x = some .virtual →
    mem.rootType q.frame x = some ty →
    language.operands.isCopy ty = false →
    x ∈ q.initialized →
    rho x = some ⟨ty, .value v⟩ →
    ownerOf v.id = some x

/-- Full simulation invariant `R`: relates `Memory` state `q` (which has not yet stepped
through the current instruction's synthetic-load prefix `preOps`) to `RegView` state `q'`
(which has already executed the `pending` loads) via the intermediate post-prefix `Memory`
read state `qMid`. At every instruction checkpoint (`preOps = []`, `pending = []`),
`qMid = q` and `R` reduces directly to `StateRel`. -/
def R (mem : Memory lang profile) (rv : SpikeRegView lang profile)
    (base : Nat) (rho : Rho language.operands.Ty lang.literal)
    (ownerOf : OwnerMap)
    (preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal)))
    (pending : Pending language.operands.Ty language.operands.Val)
    (q q' : MemoryRegisters language profile) : Prop :=
  ∃ qMid preVals,
    mem.readOperands preOps q = some (preVals, qMid) ∧
    pending.map (fun e => e.2.2) = preVals ∧
    StateRel mem rv base rho ownerOf pending qMid q'

theorem R.of_checkpoint {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho ownerOf [] q q') :
    R mem rv base rho ownerOf [] [] q q' :=
  ⟨q, [], rfl, rfl, hRel⟩

theorem R.to_checkpoint {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {q q' : MemoryRegisters language profile}
    (hR : R mem rv base rho ownerOf [] [] q q') :
    StateRel mem rv base rho ownerOf [] q q' := by
  obtain ⟨qMid, preVals, hPre, _, hRel⟩ := hR
  simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hPre
  obtain ⟨_, rfl⟩ := hPre
  exact hRel

/-! ## 4. Shape of Readable Inductive `RenamingOf` (Local to Spike) -/

/-- Non-interference condition at a register definition `v` for virtual root `dst`:
no other root `z ≠ dst` in `rho` may alias `v`, and for linear registers no other root
`z ≠ dst` may own `v` in `ownerOf`. Prevents both loop lost-copy clobbering and linear
loop re-entry stalls. -/
def DefNonInterfering (rho : Rho language.operands.Ty lang.literal) (ownerOf : OwnerMap)
    (dst : PlaceId) (v : Nat) : Prop :=
  (∀ z sr, z ≠ dst → rho z = some sr →
    match sr.2 with
    | .value reg => reg.id ≠ v
    | .literal _ => True) ∧
  (∀ z, ownerOf v = some z → z = dst)

def updateRho {Ty : Type} {Literal : Ty → Type}
    (rho : Rho Ty Literal) (x : PlaceId) (val : Option (Sigma (SSARead Ty Literal))) :
    Rho Ty Literal :=
  fun y => if y = x then val else rho y

def updateOwner (ownerOf : OwnerMap) (v : Nat) (x : Option PlaceId) : OwnerMap :=
  fun w => if w = v then x else ownerOf w

/-- Readable inductive relation matching a single `MemoryRead` to an optional synthetic
`load` plus an `SSARead`. Materialized reads emit `.synthetic (.instOperand ...) (.load mode v p)`
with exact `ReadMode` and fresh `v`. -/
inductive ReadRenames (fn : FnId) (blk : BlockId) (instIdx opIdx : Nat)
    (rho : Rho language.operands.Ty lang.literal) (ownerOf : OwnerMap) :
    {ty : language.operands.Ty} →
    MemoryRead language.operands.Ty lang.literal ty →
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    SSARead language.operands.Ty lang.literal ty →
    Rho language.operands.Ty lang.literal →
    OwnerMap → Prop where
  | literal {ty : language.operands.Ty} (lit : lang.literal ty) :
      ReadRenames fn blk instIdx opIdx rho ownerOf (.literal lit) [] (.literal lit) rho ownerOf
  | virtualCopy {ty : language.operands.Ty} (x : PlaceId)
      (sr : SSARead language.operands.Ty lang.literal ty) :
      rho x = some ⟨ty, sr⟩ →
      ReadRenames fn blk instIdx opIdx rho ownerOf
        (.copy ⟨⟨x, []⟩, .virtual⟩) [] sr rho ownerOf
  | virtualMove {ty : language.operands.Ty} (x : PlaceId)
      (sr : SSARead language.operands.Ty lang.literal ty) :
      rho x = some ⟨ty, sr⟩ →
      ReadRenames fn blk instIdx opIdx rho ownerOf
        (.move ⟨⟨x, []⟩, .virtual⟩) [] sr
        (updateRho rho x none)
        (match sr with
         | .value v => updateOwner ownerOf v.id none
         | .literal _ => ownerOf)
  | materializedLoad {ty : language.operands.Ty} (mode : ReadMode)
      (p : Place language.operands.Ty ty) (v : SSAValue language.operands.Ty ty) :
      (∀ z sr, rho z = some sr → match sr.2 with | .value r => r.id ≠ v.id | .literal _ => True) →
      ownerOf v.id = none →
      ReadRenames fn blk instIdx opIdx rho ownerOf
        (mode.toMemoryRead ⟨p, .materialized⟩)
        [.synthetic (.instOperand fn blk instIdx opIdx) (.load mode v p)]
        (.value v) rho ownerOf

/-- Left-to-right operand list renaming: enforces that synthetic pre-loads occur in the
exact operand evaluation order of `Memory.readArgs`. -/
inductive ArgsRename (fn : FnId) (blk : BlockId) (instIdx : Nat) :
    Nat →
    Rho language.operands.Ty lang.literal → OwnerMap →
    {tys : List language.operands.Ty} →
    Args (MemoryRead language.operands.Ty lang.literal) tys →
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    Args (SSARead language.operands.Ty lang.literal) tys →
    Rho language.operands.Ty lang.literal → OwnerMap → Prop where
  | nil {opIdx : Nat} {rho : Rho language.operands.Ty lang.literal} {own : OwnerMap} :
      ArgsRename fn blk instIdx opIdx rho own .nil [] .nil rho own
  | cons {opIdx : Nat} {ty : language.operands.Ty} {tys : List language.operands.Ty}
      {rho0 rho1 rho2 : Rho language.operands.Ty lang.literal} {own0 own1 own2 : OwnerMap}
      {mArg : MemoryRead language.operands.Ty lang.literal ty}
      {mRest : Args (MemoryRead language.operands.Ty lang.literal) tys}
      {lHead lTail : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sArg : SSARead language.operands.Ty lang.literal ty}
      {sRest : Args (SSARead language.operands.Ty lang.literal) tys} :
      ReadRenames fn blk instIdx opIdx rho0 own0 mArg lHead sArg rho1 own1 →
      ArgsRename fn blk instIdx (opIdx + 1) rho1 own1 mRest lTail sRest rho2 own2 →
      ArgsRename fn blk instIdx opIdx rho0 own0 (.cons mArg mRest) (lHead ++ lTail) (.cons sArg sRest) rho2 own2

/-- Destination renaming: virtual root → fresh/non-interfering `.reg v`;
materialized place → `.place p`. -/
inductive DestRenames (rho : Rho language.operands.Ty lang.literal) (ownerOf : OwnerMap) :
    {ty : language.operands.Ty} →
    MemoryPlace language.operands.Ty ty →
    SSADest language.operands.Ty ty →
    Rho language.operands.Ty lang.literal → OwnerMap → Prop where
  | virtual {ty : language.operands.Ty} (x : PlaceId) (v : SSAValue language.operands.Ty ty) :
      DefNonInterfering rho ownerOf x v.id →
      DestRenames rho ownerOf ⟨⟨x, []⟩, .virtual⟩ (.reg v)
        (updateRho rho x (some ⟨ty, .value v⟩))
        (updateOwner ownerOf v.id (some x))
  | materialized {ty : language.operands.Ty} (p : Place language.operands.Ty ty) :
      DestRenames rho ownerOf ⟨p, .materialized⟩ (.place p) rho ownerOf

/-- Readable inductive relation for a single `MemoryInst` lowering to `RegOp`s plus
boundary origins (for 0-instruction virtual renames / virtual lifetime erasures). -/
inductive InstRenames (fn : FnId) (blk : BlockId) (instIdx : Nat) :
    Rho language.operands.Ty lang.literal → OwnerMap →
    LocatedOp (MemoryInst lang) →
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    List Origin →
    Rho language.operands.Ty lang.literal → OwnerMap → Prop where
  | bindVirtual {ty : language.operands.Ty}
      {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
      {orig : Origin} {x : PlaceId}
      {mSrc : MemoryRead language.operands.Ty lang.literal ty}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sSrc : SSARead language.operands.Ty lang.literal ty} :
      ReadRenames fn blk instIdx 0 rho0 own0 mSrc loads sSrc rho1 own1 →
      InstRenames fn blk instIdx rho0 own0
        ⟨orig, .bind ⟨⟨x, []⟩, .virtual⟩ mSrc⟩ loads [orig]
        (updateRho rho1 x (some ⟨ty, sSrc⟩))
        (match sSrc with
         | .value v => updateOwner own1 v.id (some x)
         | .literal _ => own1)
  | bindMaterialized {ty : language.operands.Ty}
      {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
      {orig : Origin} {p : Place language.operands.Ty ty}
      {mSrc : MemoryRead language.operands.Ty lang.literal ty}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sSrc : SSARead language.operands.Ty lang.literal ty} :
      ReadRenames fn blk instIdx 0 rho0 own0 mSrc loads sSrc rho1 own1 →
      InstRenames fn blk instIdx rho0 own0
        ⟨orig, .bind ⟨p, .materialized⟩ mSrc⟩
        (loads ++ [.located orig (.assign p sSrc)]) [] rho1 own1
  | assignVirtual {ty : language.operands.Ty}
      {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
      {orig : Origin} {x : PlaceId}
      {mSrc : MemoryRead language.operands.Ty lang.literal ty}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sSrc : SSARead language.operands.Ty lang.literal ty} :
      ReadRenames fn blk instIdx 0 rho0 own0 mSrc loads sSrc rho1 own1 →
      InstRenames fn blk instIdx rho0 own0
        ⟨orig, .assign ⟨⟨x, []⟩, .virtual⟩ mSrc⟩ loads [orig]
        (updateRho rho1 x (some ⟨ty, sSrc⟩))
        (match sSrc with
         | .value v => updateOwner own1 v.id (some x)
         | .literal _ => own1)
  | assignMaterialized {ty : language.operands.Ty}
      {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
      {orig : Origin} {p : Place language.operands.Ty ty}
      {mSrc : MemoryRead language.operands.Ty lang.literal ty}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sSrc : SSARead language.operands.Ty lang.literal ty} :
      ReadRenames fn blk instIdx 0 rho0 own0 mSrc loads sSrc rho1 own1 →
      InstRenames fn blk instIdx rho0 own0
        ⟨orig, .assign ⟨p, .materialized⟩ mSrc⟩
        (loads ++ [.located orig (.assign p sSrc)]) [] rho1 own1
  | op {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
      {rho0 rho1 rho2 : Rho language.operands.Ty lang.literal} {own0 own1 own2 : OwnerMap}
      {orig : Origin} {mDst : MemoryPlace language.operands.Ty ty}
      {fop : lang.operation opcode types ty}
      {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
      {checks : List OperationCheck}
      {mAddrs : List (Sigma (Place language.operands.Ty))}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
      {sDst : SSADest language.operands.Ty ty} :
      ArgsRename fn blk instIdx 0 rho0 own0 mArgs loads sArgs rho1 own1 →
      DestRenames rho1 own1 mDst sDst rho2 own2 →
      InstRenames fn blk instIdx rho0 own0
        ⟨orig, .op mDst fop mArgs checks (mAddrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)⟩
        (loads ++ [.located orig (.op sDst fop sArgs checks mAddrs)]) [] rho2 own2
  | beginVirtual {rho : Rho language.operands.Ty lang.literal} {own : OwnerMap}
      {orig : Origin} {x : PlaceId} :
      InstRenames fn blk instIdx rho own ⟨orig, .beginLifetime x⟩ [] [orig] rho own
  | beginMaterialized {rho : Rho language.operands.Ty lang.literal} {own : OwnerMap}
      {orig : Origin} {x : PlaceId} :
      InstRenames fn blk instIdx rho own ⟨orig, .beginLifetime x⟩
        [.located orig (.beginLifetime x)] [] rho own
  | endVirtual {rho : Rho language.operands.Ty lang.literal} {own : OwnerMap}
      {orig : Origin} {x : PlaceId} :
      InstRenames fn blk instIdx rho own ⟨orig, .endLifetime x⟩ [] [orig]
        (updateRho rho x none) own
  | endMaterialized {rho : Rho language.operands.Ty lang.literal} {own : OwnerMap}
      {orig : Origin} {x : PlaceId} :
      InstRenames fn blk instIdx rho own ⟨orig, .endLifetime x⟩
        [.located orig (.endLifetime x)] [] rho own

/-- Sequence of instruction renamings along a basic block. -/
inductive InstsRename (fn : FnId) (blk : BlockId) :
    Nat → Rho language.operands.Ty lang.literal → OwnerMap →
    List (LocatedOp (MemoryInst lang)) →
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    List Origin →
    Rho language.operands.Ty lang.literal → OwnerMap → Prop where
  | nil {idx : Nat} {rho : Rho language.operands.Ty lang.literal} {own : OwnerMap} :
      InstsRename fn blk idx rho own [] [] [] rho own
  | cons {idx : Nat} {rho0 rho1 rho2 : Rho language.operands.Ty lang.literal}
      {own0 own1 own2 : OwnerMap}
      {op : LocatedOp (MemoryInst lang)} {rest : List (LocatedOp (MemoryInst lang))}
      {ops1 ops2 : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {b1 b2 : List Origin} :
      InstRenames fn blk idx rho0 own0 op ops1 b1 rho1 own1 →
      InstsRename fn blk (idx + 1) rho1 own1 rest ops2 b2 rho2 own2 →
      InstsRename fn blk idx rho0 own0 (op :: rest) (ops1 ++ ops2) (b1 ++ b2) rho2 own2

/-- Finite per-function renaming witness audited by `RenamingOf` (and checked by
`checkRenaming` in Phase 3). -/
structure RenamingWitness (Ty : Type) (Literal : Ty → Type) where
  blockMap : BlockId → Option BlockId
  entryRho : BlockId → Rho Ty Literal
  entryOwner : BlockId → OwnerMap

/-- Shape of the function-level declarative `RenamingOf` relation: each source block maps
to a target block whose body satisfies `InstsRename` from the witness's entry `(rho, ownerOf)`
(split-edge transfer blocks and terminator matching extend this directly in Phase 3). -/
structure RenamingOf (fn : FnId) (mGraph : MemoryGraph lang)
    (sBlocks : AList BlockId (List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) × List Origin))
    (w : RenamingWitness language.operands.Ty lang.literal) : Prop where
  entryMapped : w.blockMap mGraph.entry ≠ none
  blocksRename : ∀ mBlk ∈ mGraph.blocks.toList,
    ∃ sBlkId sBody sBoundary rhoEnd ownEnd,
      w.blockMap mBlk.id = some sBlkId ∧
      AList.lookup sBlocks sBlkId = some (sBody, sBoundary) ∧
      InstsRename fn mBlk.id 0 (w.entryRho mBlk.id) (w.entryOwner mBlk.id)
        mBlk.body sBody sBoundary rhoEnd ownEnd

/-! ## 5. Shared Step-Preservation Helpers & Fully Proved Step Cases -/

private theorem readOperands_append {memory : Memory lang profile}
    {xs ys : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s0 s1 s2 : MemoryRegisters language profile} {vs1 vs2 : List language.operands.Val}
    (h1 : memory.readOperands xs s0 = some (vs1, s1))
    (h2 : memory.readOperands ys s1 = some (vs2, s2)) :
    memory.readOperands (xs ++ ys) s0 = some (vs1 ++ vs2, s2) := by
  induction xs generalizing s0 vs1 with
  | nil =>
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at h1
    obtain ⟨rfl, rfl⟩ := h1
    simpa using h2
  | cons a rest ih =>
    simp only [List.cons_append, Memory.readOperands, bind, Option.bind] at h1 ⊢
    cases hr : memory.readValue s0 a.2 with
    | none => simp [hr] at h1
    | some p =>
      obtain ⟨v, s'⟩ := p
      simp only [hr] at h1 ⊢
      cases ht : memory.readOperands rest s' with
      | none => simp [ht] at h1
      | some p2 =>
        obtain ⟨vt, sEnd⟩ := p2
        simp only [ht, pure, Option.some.injEq, Prod.mk.injEq] at h1
        obtain ⟨rfl, rfl⟩ := h1
        rw [ih ht]
        rfl

private theorem readOperands_frame {memory : Memory lang profile}
    {xs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s0 s1 : MemoryRegisters language profile} {vs : List language.operands.Val}
    (h : memory.readOperands xs s0 = some (vs, s1)) :
    s1.frame = s0.frame := by
  induction xs generalizing s0 vs with
  | nil =>
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at h
    exact congrArg (fun s => s.frame) h.2.symm
  | cons a rest ih =>
    simp only [Memory.readOperands, bind, Option.bind] at h
    cases hr : memory.readValue s0 a.2 with
    | none => simp [hr] at h
    | some p =>
      obtain ⟨_, s'⟩ := p
      simp only [hr] at h
      cases ht : memory.readOperands rest s' with
      | none => simp [ht] at h
      | some p2 =>
        obtain ⟨vt, sEnd⟩ := p2
        simp only [ht, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨_, rfl⟩ := h
        exact (ih ht).trans (readValue_frame_effects_inst hr).1

private theorem commitOwner_idsBounded {state : MemoryRegisters language profile}
    {root : PlaceId} {owners : Own.State}
    (hBound : OwnIdsBounded state.ownership) :
    OwnIdsBounded (match AList.lookup state.addressIds root with
      | none => state.ownership
      | some id =>
        { state.ownership with slots := state.ownership.slots.map fun slot =>
          if slot.place == id then
            { slot with status := ((Own.slot owners id).map (·.status)).getD slot.status }
          else slot }) := by
  cases AList.lookup state.addressIds root with
  | none => exact hBound
  | some id =>
    refine ⟨?_, hBound.2⟩
    intro s hMem
    obtain ⟨s0, hs0, rfl⟩ := List.mem_map.mp hMem
    split
    · exact hBound.1 s0 hs0
    · exact hBound.1 s0 hs0

private theorem initializedAt_of_no_moved {state : MemoryRegisters language profile}
    {root : PlaceId}
    (hInit : root ∈ state.initialized)
    (hNoMoved : ∀ path, (root, path) ∉ state.movedFields) :
    Memory.initializedAt state root [] = true := by
  unfold Memory.initializedAt
  rw [List.contains_iff_mem.mpr hInit, Bool.true_and, Bool.not_eq_true']
  apply List.any_eq_false.mpr
  intro e he
  obtain ⟨owner, moved⟩ := e
  by_cases hEq : owner = root
  · subst hEq; exact absurd he (hNoMoved moved)
  · simp [hEq]

private theorem initializedAt_false_of_not_mem {state : MemoryRegisters language profile}
    {root : PlaceId} {path : List FieldId} (hNot : root ∉ state.initialized) :
    Memory.initializedAt state root path = false := by
  unfold Memory.initializedAt
  have hCont : state.initialized.contains root = false := by
    cases hc : state.initialized.contains root
    · rfl
    · exact absurd (List.contains_iff_mem.mp hc) hNot
  rw [hCont]
  rfl

private theorem validPlace_mat_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho ownerOf pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) :
    rv.metaView.validPlace q' ⟨p, .materialized⟩ = mem.validPlace q ⟨p, .materialized⟩ := by
  letI := language.typeDecidableEq
  unfold Memory.validPlace
  dsimp only
  rw [hRel.frameEq, hCompat.matClass p.root hMat, hCompat.matRootType p.root hMat, hMat]

private theorem loadValue_mat_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho ownerOf pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) :
    rv.metaView.loadValue q' ⟨p, .materialized⟩ = mem.loadValue q ⟨p, .materialized⟩ := by
  unfold Memory.loadValue Memory.initializedAt Memory.loadBacking Memory.zeroRoot
    Memory.loadMaterialized Memory.rangeAt
  have hInit : q'.initialized.contains p.root = q.initialized.contains p.root := by
    cases h1 : q'.initialized.contains p.root <;> cases h2 : q.initialized.contains p.root
    · rfl
    · exact absurd ((hRel.matInitAgree p.root hMat).mpr (List.contains_iff_mem.mp h2))
        (fun hm => by rw [List.contains_iff_mem.mpr hm] at h1; cases h1)
    · exact absurd ((hRel.matInitAgree p.root hMat).mp (List.contains_iff_mem.mp h1))
        (fun hm => by rw [List.contains_iff_mem.mpr hm] at h2; cases h2)
    · rfl
  have hLive : q'.live.contains p.root = q.live.contains p.root := by
    cases h1 : q'.live.contains p.root <;> cases h2 : q.live.contains p.root
    · rfl
    · exact absurd ((hRel.matLiveAgree p.root hMat).mpr (List.contains_iff_mem.mp h2))
        (fun hm => by rw [List.contains_iff_mem.mpr hm] at h1; cases h1)
    · exact absurd ((hRel.matLiveAgree p.root hMat).mp (List.contains_iff_mem.mp h1))
        (fun hm => by rw [List.contains_iff_mem.mpr hm] at h2; cases h2)
    · rfl
  rw [hInit, hRel.movedFieldsEq, validPlace_mat_agree hCompat hRel p hMat, hLive,
    hRel.frameEq, hCompat.matLayout p.root hMat, hRel.zeroValuesEq, hRel.materializedEq,
    hRel.bytesEq]

private theorem ownerView_mat_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho ownerOf pending q q')
    (root : PlaceId) (ty : language.operands.Ty) (status : Own.Status)
    (hMat : mem.classAt q.frame root = some .materialized) :
    rv.metaView.ownerView q' root ty status = mem.ownerView q root ty status := by
  unfold Memory.ownerView
  rw [hRel.addressIdsEq, hRel.nextAddressIdEq, hRel.ownershipEq, hRel.frameEq,
    hCompat.matMutable root hMat]

/-- Materialized `readValue` simulation (both `.copy` and `.move`, whole-root and field
projections): if `rv` reads a materialized place from `q'`, then `mem` performs the exact
same read from `q` and preserves `StateRel`. -/
theorem readValue_materialized_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' afterRead' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho ownerOf pending q q')
    {ty : language.operands.Ty} (mode : ReadMode) (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized)
    {val : language.operands.Val}
    (hRead' : rv.metaView.readValue q' (mode.toMemoryRead ⟨p, .materialized⟩) = some (val, afterRead')) :
    ∃ afterRead,
      mem.readValue q (mode.toMemoryRead ⟨p, .materialized⟩) = some (val, afterRead) ∧
      StateRel mem rv base rho ownerOf pending afterRead afterRead' := by
  cases mode with
  | copy =>
    simp only [ReadMode.toMemoryRead, Memory.readValue] at hRead' ⊢
    rw [ownerView_mat_agree hCompat hRel p.root ty .owned hMat,
      loadValue_mat_agree hCompat hRel p hMat] at hRead'
    split at hRead'
    · cases hRead'
    · simp only [bind, Option.bind, pure] at hRead' ⊢
      cases hLoad : mem.loadValue q ⟨p, .materialized⟩ with
      | none => simp [hLoad] at hRead'
      | some v =>
        simp only [hLoad, Option.some.injEq, Prod.mk.injEq] at hRead'
        obtain ⟨rfl, rfl⟩ := hRead'
        rename_i hNotFail
        refine ⟨q, ?_, hRel⟩
        simp [hNotFail]
  | move =>
    simp only [ReadMode.toMemoryRead, Memory.readValue] at hRead' ⊢
    rw [ownerView_mat_agree hCompat hRel p.root ty .owned hMat,
      loadValue_mat_agree hCompat hRel p hMat] at hRead'
    simp only [bind, Option.bind] at hRead' ⊢
    cases hOwn : Own.move (mem.ownerView q p.root ty .owned).1 (mem.ownerView q p.root ty .owned).2 with
    | none => simp [hOwn] at hRead'
    | some owners =>
      simp only [hOwn] at hRead' ⊢
      cases hLoad : mem.loadValue q ⟨p, .materialized⟩ with
      | none => simp [hLoad] at hRead'
      | some v =>
        simp only [hLoad] at hRead' ⊢
        by_cases hPath : p.path.isEmpty
        · simp only [hPath, Bool.not_true, Bool.false_eq_true, ↓reduceIte, pure,
            Option.some.injEq, Prod.mk.injEq] at hRead' ⊢
          obtain ⟨rfl, rfl⟩ := hRead'
          refine ⟨_, ⟨rfl, rfl⟩, ?_⟩
          have hPNeVirt : ∀ x, mem.classAt q.frame x = some .virtual → x ≠ p.root := by
            intro x hx hEq; rw [hEq, hMat] at hx; cases hx
          have hPNeReg : ∀ r, rv.metaView.classAt q'.frame r = some .virtual → r ≠ p.root := by
            intro r hr hEq
            have hGe := hCompat.regClassAboveBase r (hRel.frameEq ▸ hr)
            have hLt := hCompat.memClassBelowBase p.root .materialized hMat
            rw [hEq] at hGe
            omega
          refine {
            frameEq := hRel.frameEq
            bytesEq := hRel.bytesEq
            zeroValuesEq := by rw [hRel.zeroValuesEq]
            materializedEq := hRel.materializedEq
            addressIdsEq := hRel.addressIdsEq
            nextAddressIdEq := hRel.nextAddressIdEq
            ownershipEq := by
              change (match AList.lookup q'.addressIds p.root with | none => q'.ownership | some id => _) =
                (match AList.lookup q.addressIds p.root with | none => q.ownership | some id => _)
              rw [hRel.addressIdsEq, hRel.ownershipEq]
            movedFieldsEq := hRel.movedFieldsEq
            effectsEq := hRel.effectsEq
            exhaustedEq := hRel.exhaustedEq
            callersAddressedEq := hRel.callersAddressedEq
            initNodupMem := hRel.initNodupMem.erase p.root
            initNodupReg := hRel.initNodupReg.erase p.root
            ownBounded := commitOwner_idsBounded hRel.ownBounded
            noVirtAddrMem := hRel.noVirtAddrMem
            noVirtAddrReg := hRel.noVirtAddrReg
            noVirtMovedMem := hRel.noVirtMovedMem
            noVirtMovedReg := hRel.noVirtMovedReg
            noVirtZeroMem := fun root val hMem =>
              hRel.noVirtZeroMem root val (alist_mem_erase_of_mem hMem)
            noVirtZeroReg := fun root val hMem =>
              hRel.noVirtZeroReg root val (alist_mem_erase_of_mem hMem)
            matLiveAgree := hRel.matLiveAgree
            matInitAgree := fun r hr => by
              by_cases hEq : r = p.root
              · subst hEq
                simp [List.Nodup.not_mem_erase hRel.initNodupReg,
                  List.Nodup.not_mem_erase hRel.initNodupMem]
              · simp [List.mem_erase_of_ne hEq, hRel.matInitAgree r hr]
            regLiveValid := hRel.regLiveValid
            virtAgree := fun x xTy hx hTy hxInit => by
              have hNe : x ≠ p.root := hPNeVirt x hx
              have hxInit0 : x ∈ q.initialized := (List.mem_erase_of_ne hNe).mp hxInit
              obtain ⟨sr, hRho, hMatch⟩ := hRel.virtAgree x xTy hx hTy hxInit0
              refine ⟨sr, hRho, ?_⟩
              cases sr with
              | literal lit =>
                simpa [alist_lookup_erase_ne hNe.symm] using hMatch
              | value reg =>
                obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hMatch
                have hRegNe : (⟨base + reg.id⟩ : PlaceId) ≠ p.root :=
                  hPNeReg ⟨base + reg.id⟩ (hRel.frameEq ▸ (hCompat.regVirtual reg.id xTy (hRel.frameEq ▸ hRTy)).1)
                refine ⟨hRTy, hRLive, (List.mem_erase_of_ne hRegNe).mpr hRInit, ?_⟩
                rw [alist_lookup_erase_ne hRegNe.symm, alist_lookup_erase_ne hNe.symm]
                exact hRVal
            pendingAgree := fun e he => by
              obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hRel.pendingAgree e he
              have hRegNe : (⟨base + e.2.1.id⟩ : PlaceId) ≠ p.root :=
                hPNeReg ⟨base + e.2.1.id⟩ (hRel.frameEq ▸ (hCompat.regVirtual e.2.1.id e.1 (hRel.frameEq ▸ hRTy)).1)
              refine ⟨hRTy, hRLive, (List.mem_erase_of_ne hRegNe).mpr hRInit, ?_⟩
              rw [alist_lookup_erase_ne hRegNe.symm]
              exact hRVal
            pendingNodup := hRel.pendingNodup
            pendingDisjointRho := hRel.pendingDisjointRho
            linearOwned := fun w wTy hwTy hwLin hwInit => by
              have hRegNe : (⟨base + w⟩ : PlaceId) ≠ p.root :=
                hPNeReg ⟨base + w⟩ (hRel.frameEq ▸ (hCompat.regVirtual w wTy (hRel.frameEq ▸ hwTy)).1)
              have hwInit0 := (List.mem_erase_of_ne hRegNe).mp hwInit
              rcases hRel.linearOwned w wTy hwTy hwLin hwInit0 with hPend | ⟨x, hOwnX, hXCls, hXTy, hXInit, hXRho⟩
              · exact Or.inl hPend
              · exact Or.inr ⟨x, hOwnX, hXCls, hXTy, (List.mem_erase_of_ne (hPNeVirt x hXCls)).mpr hXInit, hXRho⟩
            linearRhoOwner := fun x xTy reg hXCls hXTy hXLin hXInit hXRho =>
              hRel.linearRhoOwner x xTy reg hXCls hXTy hXLin
                ((List.mem_erase_of_ne (hPNeVirt x hXCls)).mp hXInit) hXRho }
        · simp only [hPath, Bool.not_false, ↓reduceIte, pure, Option.some.injEq, Prod.mk.injEq] at hRead' ⊢
          obtain ⟨rfl, rfl⟩ := hRead'
          refine ⟨_, ⟨rfl, rfl⟩, ?_⟩
          refine {
            frameEq := hRel.frameEq
            bytesEq := hRel.bytesEq
            zeroValuesEq := hRel.zeroValuesEq
            materializedEq := hRel.materializedEq
            addressIdsEq := hRel.addressIdsEq
            nextAddressIdEq := hRel.nextAddressIdEq
            ownershipEq := hRel.ownershipEq
            movedFieldsEq := by rw [hRel.movedFieldsEq]
            effectsEq := hRel.effectsEq
            exhaustedEq := hRel.exhaustedEq
            callersAddressedEq := hRel.callersAddressedEq
            initNodupMem := hRel.initNodupMem
            initNodupReg := hRel.initNodupReg
            ownBounded := hRel.ownBounded
            noVirtAddrMem := hRel.noVirtAddrMem
            noVirtAddrReg := hRel.noVirtAddrReg
            noVirtMovedMem := fun root path hVirt hMem => by
              rcases List.mem_cons.mp hMem with hEq | hTail
              · have hRootEq : root = p.root := (Prod.mk.inj hEq).1
                rw [hRootEq, hMat] at hVirt; cases hVirt
              · exact hRel.noVirtMovedMem root path hVirt hTail
            noVirtMovedReg := fun root path hVirt hMem => by
              rcases List.mem_cons.mp hMem with hEq | hTail
              · have hRootEq : root = p.root := (Prod.mk.inj hEq).1
                have hGe := hCompat.regClassAboveBase root (hRel.frameEq ▸ hVirt)
                have hLt := hCompat.memClassBelowBase p.root .materialized hMat
                rw [hRootEq] at hGe; omega
              · exact hRel.noVirtMovedReg root path hVirt hTail
            noVirtZeroMem := hRel.noVirtZeroMem
            noVirtZeroReg := hRel.noVirtZeroReg
            matLiveAgree := hRel.matLiveAgree
            matInitAgree := hRel.matInitAgree
            regLiveValid := hRel.regLiveValid
            virtAgree := hRel.virtAgree
            pendingAgree := hRel.pendingAgree
            pendingNodup := hRel.pendingNodup
            pendingDisjointRho := hRel.pendingDisjointRho
            linearOwned := hRel.linearOwned
            linearRhoOwner := hRel.linearRhoOwner }

private theorem begins_virtual_reg {memory : Memory lang profile}
    {state started : MemoryRegisters language profile}
    {r : PlaceId} {ceiling : Nat}
    (hVirt : memory.classAt state.frame r = some .virtual)
    (hBeg : memory.Begins state r started ceiling) :
    r ∉ state.live ∧ started = { state with live := r :: state.live } := by
  obtain ⟨hFresh, ⟨_, rfl⟩ | ⟨hMat, _⟩⟩ := hBeg
  · exact ⟨hFresh, rfl⟩
  · rw [hVirt] at hMat; cases hMat

private theorem writeValue_virtual_reg_step {memory : Memory lang profile}
    {state stored : MemoryRegisters language profile}
    {ty : language.operands.Ty} {r : PlaceId} {val : language.operands.Val} {ceiling : Nat}
    (hNoAddr : AList.lookup state.addressIds r = none)
    (hNoMoved : ∀ path, (r, path) ∉ state.movedFields)
    (hWrite : memory.writeValue state (ty := ty) ⟨⟨r, []⟩, .virtual⟩ val ceiling = some stored) :
    stored = { state with
      initialized := if state.initialized.contains r then state.initialized else r :: state.initialized
      virtualValues := (r, val) :: AList.erase state.virtualValues r } := by
  unfold Memory.writeValue at hWrite
  simp only [bind, Option.bind] at hWrite
  split at hWrite
  · cases hWrite
  · cases hAuth : memory.authorizeWrite state (ty := ty) ⟨⟨r, []⟩, .virtual⟩ ceiling with
    | none => simp [hAuth] at hWrite
    | some owners =>
      simp only [hAuth, Memory.markWritten, Memory.replaceLocal, List.isEmpty_nil,
        pure] at hWrite
      have hFilter : (state.movedFields.filter fun (owner, moved) =>
          owner != r || ![].isPrefixOf moved) = state.movedFields := by
        apply List.filter_eq_self.mpr
        intro e he
        obtain ⟨owner, moved⟩ := e
        by_cases hEq : owner = r
        · subst hEq; exact absurd he (hNoMoved moved)
        · simp [hEq]
      cases hWrite
      cases state with
      | mk frame bytes callers effects ownership nextAddr exh =>
        cases frame with
        | mk fr blk pc vv mat lv init zv aIds mf =>
          simp only [MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and, and_true]
          refine ⟨hFilter, ?_⟩
          change (match AList.lookup aIds r with | none => ownership | some _ => _) = ownership
          rw [hNoAddr]

/-- Writing a virtual register `r = ⟨base + v.id⟩` via `ParamOutcome` (covering BOTH
first-time `r ∉ q'.live` and loop re-entry `r ∈ q'.live`) extracts the exact register
state update and never alters materialized storage/bytes/ownership/addressIds/movedFields. -/
private theorem paramOutcome_single_virtual_reg {rv : SpikeRegView lang profile}
    {q' stored : MemoryRegisters language profile}
    {ty : language.operands.Ty} {base : Nat} {v : SSAValue language.operands.Ty ty}
    {val : language.operands.Val}
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual)
    (hNoAddr : NoVirtualAddressIds rv.metaView q')
    (hNoMoved : ∀ path, (⟨base + v.id⟩, path) ∉ q'.movedFields)
    (hParam : rv.metaView.ParamOutcome [⟨ty, BIR.register base v⟩] [val] q' stored false) :
    rv.metaView.rootType q'.frame ⟨base + v.id⟩ = some ty ∧
    stored = { q' with
      live := if q'.live.contains ⟨base + v.id⟩ then q'.live else ⟨base + v.id⟩ :: q'.live
      initialized := if q'.initialized.contains ⟨base + v.id⟩ then q'.initialized else ⟨base + v.id⟩ :: q'.initialized
      virtualValues := (⟨base + v.id⟩, val) :: AList.erase q'.virtualValues ⟨base + v.id⟩ } := by
  letI := language.typeDecidableEq
  cases hParam with
  | @cons _ _ _ _ _ _ started' _ _ _ _ hStart hWrites hRest =>
    cases hRest
    cases hLive : q'.live.contains ⟨base + v.id⟩ with
    | true =>
      have hStartEq : started' = q' := by
        simpa only [BIR.register, hLive, ↓reduceIte] using hStart
      subst started'
      have hValid := hWrites.1.1
      unfold Memory.validPlace at hValid
      have hRTy : rv.metaView.rootType q'.frame ⟨base + v.id⟩ = some ty := by
        have hDec := (of_decide_eq_true hValid).2
        cases hR : rv.metaView.rootType q'.frame ⟨base + v.id⟩ with
        | none => simp [BIR.register, hR, bind, Option.bind] at hDec
        | some t =>
          simp only [BIR.register, hR, bind, Option.bind] at hDec
          exact hDec
      have hEq := writeValue_virtual_reg_step (memory := rv.metaView)
        (hNoAddr ⟨base + v.id⟩ hRegVirt) hNoMoved hWrites.2.2.1
      refine ⟨hRTy, ?_⟩
      rw [hEq]
      simp only [↓reduceIte]
    | false =>
      have hBeg : rv.metaView.Begins q' ⟨base + v.id⟩ started' profile.memoryTarget.addressCeiling := by
        simpa only [BIR.register, hLive, Bool.false_eq_true, ↓reduceIte] using hStart
      obtain ⟨_, hStartEq⟩ := begins_virtual_reg hRegVirt hBeg
      subst hStartEq
      have hValid := hWrites.1.1
      unfold Memory.validPlace at hValid
      have hRTy : rv.metaView.rootType q'.frame ⟨base + v.id⟩ = some ty := by
        have hDec := (of_decide_eq_true hValid).2
        cases hR : rv.metaView.rootType q'.frame ⟨base + v.id⟩ with
        | none => simp [BIR.register, hR, bind, Option.bind] at hDec
        | some t =>
          simp only [BIR.register, hR, bind, Option.bind] at hDec
          exact hDec
      have hEq := writeValue_virtual_reg_step (memory := rv.metaView)
        (state := { q' with live := ⟨base + v.id⟩ :: q'.live })
        (hNoAddr ⟨base + v.id⟩ hRegVirt) hNoMoved hWrites.2.2.1
      refine ⟨hRTy, ?_⟩
      rw [hEq]
      simp only [Bool.false_eq_true, ↓reduceIte]

/-- **Theorem 1 (Synthetic `load` stutter case — BOTH `.copy` and `.move`, whole-root AND
projected fields, fresh AND loop re-entry)**:
Executing `.synthetic site (.load mode dst src)` in `RegView` stutters `Memory` at `q`,
advances the pre-read witness `(preOps, pending)` by `src`, preserves the full `R`
invariant (`StateRel`, `NoVirtualAddressIds`, `OwnIdsBounded`, `linearOwned`/`ownerOf`),
emits zero effects, advances `q'.instruction` by 1 (strictly reducing stutter rank), and
cannot trap. -/
theorem synthetic_load_stutter_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' q'' : MemoryRegisters language profile}
    {site : CFGSite} {mode : ReadMode} {ty : language.operands.Ty}
    {dst : SSAValue language.operands.Ty ty} {src : Place language.operands.Ty ty}
    (hCompat : FrameCompat mem rv q.frame base)
    (hR : R mem rv base rho ownerOf preOps pending q q')
    (hMat : mem.classAt q.frame src.root = some .materialized)
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + dst.id⟩ = some .virtual)
    (hDstFreshRho : ∀ x sr, rho x = some sr →
      match sr.2 with | .value v => v.id ≠ dst.id | .literal _ => True)
    (hDstFreshPend : ∀ e ∈ pending, e.2.1.id ≠ dst.id)
    (hStep : rv.opStep q' q'' (.synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)) false) :
    ∃ val,
      R mem rv base rho ownerOf
        (preOps ++ [⟨ty, mode.toMemoryRead ⟨src, .materialized⟩⟩])
        (pending ++ [⟨ty, dst, val⟩])
        q q'' ∧
      q''.effects = q'.effects ∧
      q''.instruction = q'.instruction + 1 ∧
      rv.opTrap q' (.synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)) = none := by
  obtain ⟨qMid, preVals, hPre, hVals, hRel⟩ := hR
  obtain ⟨val, afterRead', stored, hRead', hParam, rfl⟩ := hStep
  have hFrameMid : qMid.frame = q.frame := readOperands_frame hPre
  have hCompatMid : FrameCompat mem rv qMid.frame base := hFrameMid ▸ hCompat
  have hMatMid : mem.classAt qMid.frame src.root = some .materialized := hFrameMid ▸ hMat
  obtain ⟨qMid', hReadMid, hRelAfter⟩ :=
    readValue_materialized_simulates hCompatMid hRel mode src hMatMid hRead'
  obtain ⟨hFrameAfter', hEffAfter', hInstAfter'⟩ := readValue_frame_effects_inst hRead'
  have hRegVirtAfter : rv.metaView.classAt afterRead'.frame ⟨base + dst.id⟩ = some .virtual :=
    hFrameAfter' ▸ hRegVirt
  have hNoMovedAfter : ∀ path, (⟨base + dst.id⟩, path) ∉ afterRead'.movedFields :=
    fun path => hRelAfter.noVirtMovedReg ⟨base + dst.id⟩ path hRegVirtAfter
  obtain ⟨hDstTy, hStoredEq⟩ :=
    paramOutcome_single_virtual_reg hRegVirtAfter hRelAfter.noVirtAddrReg hNoMovedAfter hParam
  let r : PlaceId := ⟨base + dst.id⟩
  have hFrameMid' : qMid'.frame = qMid.frame := (readValue_frame_effects_inst hReadMid).1
  have hCompatMid' : FrameCompat mem rv qMid'.frame base := hFrameMid' ▸ hCompatMid
  have hRNotMat : ∀ p, mem.classAt qMid'.frame p = some .materialized → p ≠ r := by
    intro p hp hEq
    have hLt := hCompatMid'.memClassBelowBase p .materialized hp
    rw [hEq] at hLt
    dsimp only [r] at hLt
    omega
  refine ⟨val, ?_, ?_, ?_, rfl⟩
  · refine ⟨qMid', preVals ++ [val], ?_, ?_, ?_⟩
    · exact readOperands_append hPre (by simp [Memory.readOperands, hReadMid])
    · simp [hVals]
    · subst hStoredEq
      refine {
        frameEq := hRelAfter.frameEq
        bytesEq := hRelAfter.bytesEq
        zeroValuesEq := hRelAfter.zeroValuesEq
        materializedEq := hRelAfter.materializedEq
        addressIdsEq := hRelAfter.addressIdsEq
        nextAddressIdEq := hRelAfter.nextAddressIdEq
        ownershipEq := hRelAfter.ownershipEq
        movedFieldsEq := hRelAfter.movedFieldsEq
        effectsEq := hRelAfter.effectsEq
        exhaustedEq := hRelAfter.exhaustedEq
        callersAddressedEq := hRelAfter.callersAddressedEq
        initNodupMem := hRelAfter.initNodupMem
        initNodupReg := by
          dsimp only [MemoryRegisters.advance]
          split
          · exact hRelAfter.initNodupReg
          · rename_i hNotCont
            have hNotMem : r ∉ afterRead'.initialized :=
              fun hm => hNotCont (List.contains_iff_mem.mpr hm)
            exact List.nodup_cons.mpr ⟨hNotMem, hRelAfter.initNodupReg⟩
        ownBounded := hRelAfter.ownBounded
        noVirtAddrMem := hRelAfter.noVirtAddrMem
        noVirtAddrReg := hRelAfter.noVirtAddrReg
        noVirtMovedMem := hRelAfter.noVirtMovedMem
        noVirtMovedReg := hRelAfter.noVirtMovedReg
        noVirtZeroMem := hRelAfter.noVirtZeroMem
        noVirtZeroReg := hRelAfter.noVirtZeroReg
        matLiveAgree := fun p hp => by
          have hNe : p ≠ ⟨base + dst.id⟩ := hRNotMat p hp
          dsimp only [MemoryRegisters.advance]
          split
          · exact hRelAfter.matLiveAgree p hp
          · simp only [List.mem_cons, hNe, false_or, hRelAfter.matLiveAgree p hp]
        matInitAgree := fun p hp => by
          have hNe : p ≠ ⟨base + dst.id⟩ := hRNotMat p hp
          dsimp only [MemoryRegisters.advance]
          split
          · exact hRelAfter.matInitAgree p hp
          · simp only [List.mem_cons, hNe, false_or, hRelAfter.matInitAgree p hp]
        regLiveValid := fun p hp => by
          dsimp only [MemoryRegisters.advance] at hp
          split at hp
          · exact hRelAfter.regLiveValid p hp
          · rcases List.mem_cons.mp hp with rfl | hTail
            · exact Or.inr ⟨Nat.le_add_right base dst.id, hRegVirtAfter⟩
            · exact hRelAfter.regLiveValid p hTail
        virtAgree := fun x xTy hx hTy hxInit => by
          obtain ⟨sr, hRho, hMatch⟩ := hRelAfter.virtAgree x xTy hx hTy hxInit
          refine ⟨sr, hRho, ?_⟩
          cases sr with
          | literal lit => exact hMatch
          | value reg =>
            obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hMatch
            have hIdNe : reg.id ≠ dst.id := hDstFreshRho x ⟨xTy, .value reg⟩ hRho
            have hPlaceNe : (⟨base + reg.id⟩ : PlaceId) ≠ r := by
              intro hEq; exact hIdNe (Nat.add_left_cancel (PlaceId.mk.inj hEq))
            refine ⟨hRTy, ?_, ?_, ?_⟩
            · dsimp only [MemoryRegisters.advance]
              split
              · exact hRLive
              · exact List.mem_cons_of_mem _ hRLive
            · dsimp only [MemoryRegisters.advance]
              split
              · exact hRInit
              · exact List.mem_cons_of_mem _ hRInit
            · dsimp only [MemoryRegisters.advance]
              rw [alist_lookup_cons_ne hPlaceNe.symm, alist_lookup_erase_ne hPlaceNe.symm]
              exact hRVal
        pendingAgree := fun e he => by
          rcases List.mem_append.mp he with hOld | hNew
          · obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hRelAfter.pendingAgree e hOld
            have hIdNe : e.2.1.id ≠ dst.id := hDstFreshPend e hOld
            have hPlaceNe : (⟨base + e.2.1.id⟩ : PlaceId) ≠ r := by
              intro hEq; exact hIdNe (Nat.add_left_cancel (PlaceId.mk.inj hEq))
            refine ⟨hRTy, ?_, ?_, ?_⟩
            · dsimp only [MemoryRegisters.advance]
              split
              · exact hRLive
              · exact List.mem_cons_of_mem _ hRLive
            · dsimp only [MemoryRegisters.advance]
              split
              · exact hRInit
              · exact List.mem_cons_of_mem _ hRInit
            · dsimp only [MemoryRegisters.advance]
              rw [alist_lookup_cons_ne hPlaceNe.symm, alist_lookup_erase_ne hPlaceNe.symm]
              exact hRVal
          · have hEq := List.mem_singleton.mp hNew
            subst hEq
            refine ⟨hDstTy, ?_, ?_, ?_⟩
            · dsimp only [MemoryRegisters.advance]
              split
              · rename_i hc; exact List.contains_iff_mem.mp hc
              · exact List.mem_cons_self
            · dsimp only [MemoryRegisters.advance]
              split
              · rename_i hc; exact List.contains_iff_mem.mp hc
              · exact List.mem_cons_self
            · dsimp only [MemoryRegisters.advance]
              exact alist_lookup_cons_eq
        pendingNodup := by
          rw [List.map_append, List.map_singleton, List.nodup_append]
          refine ⟨hRelAfter.pendingNodup, List.nodup_cons.mpr ⟨List.not_mem_nil, List.nodup_nil⟩, ?_⟩
          intro a ha b hb
          have hbEq := List.mem_singleton.mp hb
          subst hbEq
          obtain ⟨e, he, rfl⟩ := List.mem_map.mp ha
          exact hDstFreshPend e he
        pendingDisjointRho := fun e he x sr hRho => by
          rcases List.mem_append.mp he with hOld | hNew
          · exact hRelAfter.pendingDisjointRho e hOld x sr hRho
          · have hEq := List.mem_singleton.mp hNew
            subst hEq
            exact hDstFreshRho x sr hRho
        linearOwned := fun w wTy hwTy hwLin hwInit => by
          by_cases hW : w = dst.id
          · subst hW
            have hTyEq : ty = wTy := Option.some.inj (hDstTy.symm.trans hwTy)
            subst hTyEq
            exact Or.inl ⟨val, List.mem_append_right _ List.mem_cons_self⟩
          · have hPlaceNe : (⟨base + w⟩ : PlaceId) ≠ r := by
              intro hEq; exact hW (Nat.add_left_cancel (PlaceId.mk.inj hEq))
            have hwInit0 : ⟨base + w⟩ ∈ afterRead'.initialized := by
              dsimp only [MemoryRegisters.advance] at hwInit
              split at hwInit
              · exact hwInit
              · rcases List.mem_cons.mp hwInit with hEq | hTail
                · exact absurd hEq hPlaceNe
                · exact hTail
            rcases hRelAfter.linearOwned w wTy hwTy hwLin hwInit0 with ⟨v0, hv0⟩ | hOwn
            · exact Or.inl ⟨v0, List.mem_append_left _ hv0⟩
            · exact Or.inr hOwn
        linearRhoOwner := hRelAfter.linearRhoOwner }
  · subst hStoredEq; exact hEffAfter'
  · subst hStoredEq; simp [MemoryRegisters.advance, hInstAfter']

/-! ### Virtual-Read, `readArgs`, Address-Op, and Virtual-Write Helpers -/

/-- Exact read-readiness predicate for a virtual/literal `MemoryRead` (guaranteed on every
reachable state of a safe `Memory` program by `ProgramSafe`). -/
def VirtualReadReady (mem : Memory lang profile) (q : MemoryRegisters language profile)
    {ty : language.operands.Ty} : MemoryRead language.operands.Ty lang.literal ty → Prop
  | .literal _ => True
  | .copy pl =>
    mem.classAt q.frame pl.logical.root = some .virtual ∧
    mem.rootType q.frame pl.logical.root = some ty ∧
    pl.logical.root ∈ q.live ∧ pl.logical.root ∈ q.initialized ∧
    language.operands.isCopy ty = true
  | .move pl =>
    mem.classAt q.frame pl.logical.root = some .virtual ∧
    mem.rootType q.frame pl.logical.root = some ty ∧
    pl.logical.root ∈ q.live ∧ pl.logical.root ∈ q.initialized ∧
    language.operands.isCopy ty = false

private theorem virtual_loadValue_eq {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {ty : language.operands.Ty} {r : PlaceId}
    (hCls : memory.classAt state.frame r = some .virtual)
    (hTy : memory.rootType state.frame r = some ty)
    (hLive : r ∈ state.live) (hInit : r ∈ state.initialized)
    (hNoMoved : ∀ path, (r, path) ∉ state.movedFields) :
    memory.loadValue state (ty := ty) ⟨⟨r, []⟩, .virtual⟩ =
      AList.lookup state.virtualValues r := by
  letI := language.typeDecidableEq
  have hValid : memory.validPlace state (ty := ty) ⟨⟨r, []⟩, .virtual⟩ = true := by
    unfold Memory.validPlace
    exact decide_eq_true ⟨hCls, by simp [hTy, bind, Option.bind]⟩
  unfold Memory.loadValue Memory.loadBacking
  rw [initializedAt_of_no_moved hInit hNoMoved, hValid, List.contains_iff_mem.mpr hLive]
  simp

private theorem unaddressed_ownerAccess_shared {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {root : PlaceId} {ty : language.operands.Ty}
    (hNoAddr : AList.lookup state.addressIds root = none)
    (hBound : OwnIdsBounded state.ownership) :
    Own.ownerAccess (memory.ownerView state root ty .owned).1
      (memory.ownerView state root ty .owned).2 .shared = true := by
  have hFresh := ownerView_unaddressed_fresh (memory := memory) (state := state)
    (root := root) (ty := ty) (status := .owned) hNoAddr hBound
  have hSlotNone : Own.slot state.ownership ⟨max state.nextAddressId state.ownership.nextPlace⟩ = none := by
    simpa [Memory.ownerView, hNoAddr] using hFresh.1
  have hNoLoans : ∀ l ∈ state.ownership.loans, l.root ≠ ⟨max state.nextAddressId state.ownership.nextPlace⟩ := by
    simpa [Memory.ownerView, hNoAddr] using hFresh.2.1
  have hAllLoans : state.ownership.loans.all
      (fun l => l.root != ⟨max state.nextAddressId state.ownership.nextPlace⟩ ||
        l.mode == .shared) = true := by
    apply List.all_eq_true.mpr
    intro l hl
    simp [hNoLoans l hl]
  unfold Own.ownerAccess Memory.ownerView
  simp only [hNoAddr, Option.getD, hSlotNone, Option.map]
  simp only [Own.slot, List.find?_cons, beq_self_eq_true, Option.any, Bool.true_or,
    Bool.true_and, hAllLoans]
  rfl

private theorem unaddressed_own_move_some {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {root : PlaceId} {ty : language.operands.Ty}
    (hLin : language.operands.isCopy ty = false)
    (hNoAddr : AList.lookup state.addressIds root = none)
    (hBound : OwnIdsBounded state.ownership) :
    ∃ owners, Own.move (memory.ownerView state root ty .owned).1
      (memory.ownerView state root ty .owned).2 = some owners := by
  have hFresh := ownerView_unaddressed_fresh (memory := memory) (state := state)
    (root := root) (ty := ty) (status := .owned) hNoAddr hBound
  have hSlotNone : Own.slot state.ownership ⟨max state.nextAddressId state.ownership.nextPlace⟩ = none := by
    simpa [Memory.ownerView, hNoAddr] using hFresh.1
  have hNoLoans : ∀ l ∈ state.ownership.loans, l.root ≠ ⟨max state.nextAddressId state.ownership.nextPlace⟩ := by
    simpa [Memory.ownerView, hNoAddr] using hFresh.2.1
  have hNoLoan : state.ownership.loans.any
      (·.root == ⟨max state.nextAddressId state.ownership.nextPlace⟩) = false := by
    apply List.any_eq_false.mpr
    intro l hl
    simp [hNoLoans l hl]
  unfold Own.move Memory.ownerView
  simp only [hNoAddr, Option.getD, hSlotNone, Option.map]
  simp only [Own.slot, List.find?_cons, beq_self_eq_true, hLin, hNoLoan, bind, Option.bind]
  exact ⟨_, rfl⟩

private theorem unaddressed_own_reinitialize_some {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {root : PlaceId} {ty : language.operands.Ty} {status : Own.Status}
    (hNoAddr : AList.lookup state.addressIds root = none)
    (hBound : OwnIdsBounded state.ownership)
    (hAllow : status = .moved ∨
      (language.operands.isCopy ty = true ∧
        ((AList.lookup memory.mutableLocals state.frame).getD []).contains root = true)) :
    ∃ owners, Own.reinitialize (memory.ownerView state root ty status).1
      (memory.ownerView state root ty status).2 = some owners := by
  have hFresh := ownerView_unaddressed_fresh (memory := memory) (state := state)
    (root := root) (ty := ty) (status := status) hNoAddr hBound
  have hSlotNone : Own.slot state.ownership ⟨max state.nextAddressId state.ownership.nextPlace⟩ = none := by
    simpa [Memory.ownerView, hNoAddr] using hFresh.1
  have hNoLoans : ∀ l ∈ state.ownership.loans, l.root ≠ ⟨max state.nextAddressId state.ownership.nextPlace⟩ := by
    simpa [Memory.ownerView, hNoAddr] using hFresh.2.1
  have hAllLoans : state.ownership.loans.all
      (·.root != ⟨max state.nextAddressId state.ownership.nextPlace⟩) = true := by
    apply List.all_eq_true.mpr
    intro l hl
    simp [hNoLoans l hl]
  unfold Own.reinitialize Memory.ownerView
  simp only [hNoAddr, Option.getD, hSlotNone, Option.map]
  simp only [Own.slot, List.find?_cons, beq_self_eq_true, hAllLoans, Bool.and_true,
    bind, Option.bind]
  rcases hAllow with rfl | ⟨hCopy, hMut⟩
  · simp
  · simp only [Option.getD] at hMut
    simp only [hCopy, hMut, Bool.and_true, Bool.or_true, ↓reduceIte]
    exact ⟨_, rfl⟩

/-- Virtual/literal `readValue` simulation (for checkpoint states `pending = []`, covering
literal, virtual `.copy`, and virtual `.move` reads). -/
private theorem readValue_virtual_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {q q' afterRead' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho ownerOf [] q q')
    {ty : language.operands.Ty}
    {mRead : MemoryRead language.operands.Ty lang.literal ty}
    {sRead : SSARead language.operands.Ty lang.literal ty}
    {rho1 : Rho language.operands.Ty lang.literal} {own1 : OwnerMap}
    {fn : FnId} {blk : BlockId} {instIdx opIdx : Nat}
    (hRen : ReadRenames fn blk instIdx opIdx rho ownerOf mRead [] sRead rho1 own1)
    (hReady : VirtualReadReady mem q mRead)
    {val : language.operands.Val}
    (hRead' : rv.metaView.readValue q' (BIR.registerRead base sRead) = some (val, afterRead')) :
    ∃ afterRead,
      mem.readValue q mRead = some (val, afterRead) ∧
      StateRel mem rv base rho1 own1 [] afterRead afterRead' ∧
      afterRead.frame = q.frame ∧ afterRead.effects = q.effects ∧
      afterRead'.frame = q'.frame ∧ afterRead'.effects = q'.effects ∧
      afterRead'.instruction = q'.instruction ∧
      (∀ r, r ∈ afterRead.live ↔ r ∈ q.live) := by
  cases hRen with
  | literal lit =>
    simp only [BIR.registerRead, Memory.readValue, bind, Option.bind, pure] at hRead' ⊢
    cases hLit : language.literal ty lit.encoding with
    | none => simp [hLit] at hRead'
    | some v =>
      simp only [hLit, Option.some.injEq, Prod.mk.injEq] at hRead'
      obtain ⟨rfl, rfl⟩ := hRead'
      exact ⟨q, by simp, hRel, rfl, rfl, rfl, rfl, rfl, fun _ => Iff.rfl⟩
  | virtualCopy x _ hRho =>
    obtain ⟨hXCls, hXTy, hXLive, hXInit, hCopy⟩ := hReady
    obtain ⟨sr', hRho', hMatch⟩ := hRel.virtAgree x ty hXCls hXTy hXInit
    have hSrEq : sRead = sr' := eq_of_heq (Sigma.mk.inj (Option.some.inj (hRho.symm.trans hRho'))).2
    subst hSrEq
    have hOwnerAccessX := unaddressed_ownerAccess_shared (memory := mem) (ty := ty)
      (hRel.noVirtAddrMem x hXCls) hRel.ownBounded
    have hLoadX := virtual_loadValue_eq hXCls hXTy hXLive hXInit (hRel.noVirtMovedMem x · hXCls)
    cases sRead with
    | literal lit =>
      simp only [BIR.registerRead, Memory.readValue, bind, Option.bind, pure] at hRead'
      cases hLit : language.literal ty lit.encoding with
      | none => simp [hLit] at hRead'
      | some v =>
        simp only [hLit, Option.some.injEq, Prod.mk.injEq] at hRead'
        obtain ⟨rfl, rfl⟩ := hRead'
        refine ⟨q, ?_, hRel, rfl, rfl, rfl, rfl, rfl, fun _ => Iff.rfl⟩
        unfold Memory.readValue
        simp [hCopy, hOwnerAccessX, hLoadX, hMatch, hLit]
    | value v =>
      obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hMatch
      simp only [BIR.registerRead, hCopy, ↓reduceIte] at hRead'
      obtain ⟨_, _, hLoad', hAfterEq⟩ := (Memory.copyRead_iff ..).mp hRead'
      subst hAfterEq
      have hRVirt : rv.metaView.classAt afterRead'.frame ⟨base + v.id⟩ = some .virtual :=
        hRel.frameEq ▸ (hCompat.regVirtual v.id ty (hRel.frameEq ▸ hRTy)).1
      have hLoadR := virtual_loadValue_eq (memory := rv.metaView) hRVirt hRTy hRLive hRInit
        (hRel.noVirtMovedReg ⟨base + v.id⟩ · hRVirt)
      rw [BIR.register] at hLoad'
      rw [hLoadR, hRVal] at hLoad'
      refine ⟨q, ?_, hRel, rfl, rfl, rfl, rfl, rfl, fun _ => Iff.rfl⟩
      unfold Memory.readValue
      simp [hCopy, hOwnerAccessX, hLoadX, hLoad']
  | virtualMove x _ hRho =>
    obtain ⟨hXCls, hXTy, hXLive, hXInit, hLin⟩ := hReady
    obtain ⟨sr', hRho', hMatch⟩ := hRel.virtAgree x ty hXCls hXTy hXInit
    have hSrEq : sRead = sr' := eq_of_heq (Sigma.mk.inj (Option.some.inj (hRho.symm.trans hRho'))).2
    subst hSrEq
    have hNoAddrX : AList.lookup q.addressIds x = none := hRel.noVirtAddrMem x hXCls
    obtain ⟨oX, hOwnMoveX⟩ := unaddressed_own_move_some (memory := mem) hLin hNoAddrX hRel.ownBounded
    have hLoadX := virtual_loadValue_eq hXCls hXTy hXLive hXInit (hRel.noVirtMovedMem x · hXCls)
    have hZeroX : AList.erase q.zeroValues x = q.zeroValues :=
      alist_erase_eq_self (fun val hm => hRel.noVirtZeroMem x val hm hXCls)
    have hXNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ x := by
      intro p hp hEq; rw [hEq, hXCls] at hp; cases hp
    cases sRead with
    | literal lit =>
      simp only [BIR.registerRead, Memory.readValue, bind, Option.bind, pure] at hRead'
      cases hLit : language.literal ty lit.encoding with
      | none => simp [hLit] at hRead'
      | some v =>
        simp only [hLit, Option.some.injEq, Prod.mk.injEq] at hRead'
        obtain ⟨rfl, rfl⟩ := hRead'
        have hReadMem : mem.readValue q (ty := ty) (.move ⟨⟨x, []⟩, .virtual⟩) =
            some (v, { q with
              initialized := q.initialized.erase x
              virtualValues := AList.erase q.virtualValues x }) := by
          unfold Memory.readValue
          simp only [hOwnMoveX, hLoadX, hMatch, hLit, List.isEmpty_nil, Bool.not_true,
            Bool.false_eq_true, ↓reduceIte, bind, Option.bind, pure, Option.some.injEq, Prod.mk.injEq,
            true_and]
          cases q with
          | mk frame bytes callers effects ownership nextAddr exh =>
            cases frame with
            | mk fr blk pc vv mat lv init zv aIds mf =>
              simp only [MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and, and_true]
              refine ⟨by simpa using hZeroX, ?_⟩
              change (match AList.lookup aIds x with | none => ownership | some _ => _) = ownership
              rw [hNoAddrX]
        refine ⟨_, hReadMem, ?_, rfl, rfl, rfl, rfl, rfl, fun _ => Iff.rfl⟩
        refine {
          frameEq := hRel.frameEq
          bytesEq := hRel.bytesEq
          zeroValuesEq := hRel.zeroValuesEq
          materializedEq := hRel.materializedEq
          addressIdsEq := hRel.addressIdsEq
          nextAddressIdEq := hRel.nextAddressIdEq
          ownershipEq := hRel.ownershipEq
          movedFieldsEq := hRel.movedFieldsEq
          effectsEq := hRel.effectsEq
          exhaustedEq := hRel.exhaustedEq
          callersAddressedEq := hRel.callersAddressedEq
          initNodupMem := hRel.initNodupMem.erase x
          initNodupReg := hRel.initNodupReg
          ownBounded := hRel.ownBounded
          noVirtAddrMem := hRel.noVirtAddrMem
          noVirtAddrReg := hRel.noVirtAddrReg
          noVirtMovedMem := hRel.noVirtMovedMem
          noVirtMovedReg := hRel.noVirtMovedReg
          noVirtZeroMem := hRel.noVirtZeroMem
          noVirtZeroReg := hRel.noVirtZeroReg
          matLiveAgree := hRel.matLiveAgree
          matInitAgree := fun p hp => by
            rw [List.mem_erase_of_ne (hXNotMat p hp)]
            exact hRel.matInitAgree p hp
          regLiveValid := hRel.regLiveValid
          virtAgree := fun y yTy hy hTy hyInit => by
            have hNe : y ≠ x := fun hEq => List.Nodup.not_mem_erase hRel.initNodupMem (hEq ▸ hyInit)
            have hyInit0 := (List.mem_erase_of_ne hNe).mp hyInit
            obtain ⟨srY, hRhoY, hMatchY⟩ := hRel.virtAgree y yTy hy hTy hyInit0
            refine ⟨srY, by simp [updateRho, hNe, hRhoY], ?_⟩
            cases srY with
            | literal l => simpa [alist_lookup_erase_ne hNe.symm] using hMatchY
            | value reg =>
              obtain ⟨h1, h2, h3, h4⟩ := hMatchY
              exact ⟨h1, h2, h3, by rw [alist_lookup_erase_ne hNe.symm]; exact h4⟩
          pendingAgree := fun _ h => nomatch h
          pendingNodup := List.nodup_nil
          pendingDisjointRho := fun _ h => nomatch h
          linearOwned := fun w wTy hwTy hwLin hwInit => by
            rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨_, hPend⟩ | ⟨y, hOwnY, hYCls, hYTy, hYInit, hYRho⟩
            · cases hPend
            · have hNe : y ≠ x := by
                intro hEq; subst hEq
                have hInj := Option.some.inj (hRho.symm.trans hYRho)
                cases Sigma.mk.inj hInj |>.1
                cases eq_of_heq (Sigma.mk.inj hInj).2
              exact Or.inr ⟨y, hOwnY, hYCls, hYTy, (List.mem_erase_of_ne hNe).mpr hYInit,
                by simp [updateRho, hNe, hYRho]⟩
          linearRhoOwner := fun y yTy reg hYCls hYTy hYLin hYInit hYRho => by
            have hNe : y ≠ x := fun hEq => List.Nodup.not_mem_erase hRel.initNodupMem (hEq ▸ hYInit)
            simp only [updateRho, hNe, ↓reduceIte] at hYRho
            exact hRel.linearRhoOwner y yTy reg hYCls hYTy hYLin
              ((List.mem_erase_of_ne hNe).mp hYInit) hYRho }
    | value v =>
      obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hMatch
      let r : PlaceId := ⟨base + v.id⟩
      have hRVirt : rv.metaView.classAt q'.frame r = some .virtual :=
        hRel.frameEq ▸ (hCompat.regVirtual v.id ty (hRel.frameEq ▸ hRTy)).1
      have hNoAddrR : AList.lookup q'.addressIds r = none := hRel.noVirtAddrReg r hRVirt
      have hLoadR := virtual_loadValue_eq (memory := rv.metaView) hRVirt hRTy hRLive hRInit
        (hRel.noVirtMovedReg r · hRVirt)
      have hZeroR : AList.erase q'.zeroValues r = q'.zeroValues :=
        alist_erase_eq_self (fun val hm => hRel.noVirtZeroReg r val hm hRVirt)
      simp only [BIR.registerRead, hLin, Bool.false_eq_true, ↓reduceIte, BIR.register] at hRead'
      unfold Memory.readValue at hRead'
      simp only [bind, Option.bind] at hRead'
      cases hOwnR : Own.move (rv.metaView.ownerView q' r ty .owned).1
          (rv.metaView.ownerView q' r ty .owned).2 with
      | none =>
        rw [hOwnR] at hRead'
        simp at hRead'
      | some oR =>
        rw [hOwnR, hLoadR] at hRead'
        cases hValR : AList.lookup q'.virtualValues r with
        | none =>
          rw [hValR] at hRead'
          simp at hRead'
        | some vVal =>
          rw [hValR] at hRead'
          simp only [List.isEmpty_nil, Bool.not_true, Bool.false_eq_true, ↓reduceIte,
            pure, Option.some.injEq, Prod.mk.injEq] at hRead'
          obtain ⟨rfl, hAfter'Eq⟩ := hRead'
          have hAfter' : afterRead' = { q' with
              initialized := q'.initialized.erase r
              virtualValues := AList.erase q'.virtualValues r } := by
            rw [← hAfter'Eq]
            cases q' with
            | mk frame bytes callers effects ownership nextAddr exh =>
              cases frame with
              | mk fr blk pc vv mat lv init zv aIds mf =>
                dsimp only [r] at hZeroR hNoAddrR ⊢
                simp only [MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and, and_true]
                refine ⟨by simpa using hZeroR, ?_⟩
                change (match AList.lookup aIds ⟨base + v.id⟩ with | none => ownership | some _ => _) = ownership
                rw [hNoAddrR]
          have hValX : AList.lookup q.virtualValues x = some vVal := hRVal.symm.trans hValR
          have hReadMem : mem.readValue q (ty := ty) (.move ⟨⟨x, []⟩, .virtual⟩) =
              some (vVal, { q with
                initialized := q.initialized.erase x
                virtualValues := AList.erase q.virtualValues x }) := by
            unfold Memory.readValue
            simp only [hOwnMoveX, hLoadX, hValX, List.isEmpty_nil, Bool.not_true,
              Bool.false_eq_true, ↓reduceIte, bind, Option.bind, pure, Option.some.injEq,
              Prod.mk.injEq, true_and]
            cases q with
            | mk frame bytes callers effects ownership nextAddr exh =>
              cases frame with
              | mk fr blk pc vv mat lv init zv aIds mf =>
                simp only [MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and, and_true]
                refine ⟨by simpa using hZeroX, ?_⟩
                change (match AList.lookup aIds x with | none => ownership | some _ => _) = ownership
                rw [hNoAddrX]
          have hRNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ r := by
            intro p hp hEq
            have hLt := hCompat.memClassBelowBase p .materialized hp
            rw [hEq] at hLt
            dsimp only [r] at hLt
            omega
          have hOwnVIsX : ownerOf v.id = some x :=
            hRel.linearRhoOwner x ty v hXCls hXTy hLin hXInit hRho
          subst hAfter'
          refine ⟨_, hReadMem, ?_, rfl, rfl, rfl, rfl, rfl, fun _ => Iff.rfl⟩
          refine {
            frameEq := hRel.frameEq
            bytesEq := hRel.bytesEq
            zeroValuesEq := hRel.zeroValuesEq
            materializedEq := hRel.materializedEq
            addressIdsEq := hRel.addressIdsEq
            nextAddressIdEq := hRel.nextAddressIdEq
            ownershipEq := hRel.ownershipEq
            movedFieldsEq := hRel.movedFieldsEq
            effectsEq := hRel.effectsEq
            exhaustedEq := hRel.exhaustedEq
            callersAddressedEq := hRel.callersAddressedEq
            initNodupMem := hRel.initNodupMem.erase x
            initNodupReg := hRel.initNodupReg.erase r
            ownBounded := hRel.ownBounded
            noVirtAddrMem := hRel.noVirtAddrMem
            noVirtAddrReg := hRel.noVirtAddrReg
            noVirtMovedMem := hRel.noVirtMovedMem
            noVirtMovedReg := hRel.noVirtMovedReg
            noVirtZeroMem := hRel.noVirtZeroMem
            noVirtZeroReg := hRel.noVirtZeroReg
            matLiveAgree := hRel.matLiveAgree
            matInitAgree := fun p hp => by
              rw [List.mem_erase_of_ne (hRNotMat p hp), List.mem_erase_of_ne (hXNotMat p hp)]
              exact hRel.matInitAgree p hp
            regLiveValid := hRel.regLiveValid
            virtAgree := fun y yTy hy hTy hyInit => by
              have hYNeX : y ≠ x := fun hEq => List.Nodup.not_mem_erase hRel.initNodupMem (hEq ▸ hyInit)
              have hyInit0 := (List.mem_erase_of_ne hYNeX).mp hyInit
              obtain ⟨srY, hRhoY, hMatchY⟩ := hRel.virtAgree y yTy hy hTy hyInit0
              refine ⟨srY, by simp [updateRho, hYNeX, hRhoY], ?_⟩
              cases srY with
              | literal l => simpa [alist_lookup_erase_ne hYNeX.symm] using hMatchY
              | value reg =>
                obtain ⟨h1, h2, h3, h4⟩ := hMatchY
                have hRegNe : reg.id ≠ v.id := by
                  intro hEq
                  have hTyEq : yTy = ty := Option.some.inj ((hEq ▸ h1).symm.trans hRTy)
                  subst hTyEq
                  have hOwnY : ownerOf v.id = some y :=
                    hEq ▸ hRel.linearRhoOwner y yTy reg hy hTy hLin hyInit0 hRhoY
                  exact hYNeX (Option.some.inj (hOwnY.symm.trans hOwnVIsX))
                have hPlaceNe : (⟨base + reg.id⟩ : PlaceId) ≠ r := by
                  intro hEq; exact hRegNe (Nat.add_left_cancel (PlaceId.mk.inj hEq))
                refine ⟨h1, h2, (List.mem_erase_of_ne hPlaceNe).mpr h3, ?_⟩
                rw [alist_lookup_erase_ne hPlaceNe.symm, alist_lookup_erase_ne hYNeX.symm]
                exact h4
            pendingAgree := fun _ h => nomatch h
            pendingNodup := List.nodup_nil
            pendingDisjointRho := fun _ h => nomatch h
            linearOwned := fun w wTy hwTy hwLin hwInit => by
              have hWNeV : w ≠ v.id := by
                intro hEq; subst hEq
                exact List.Nodup.not_mem_erase hRel.initNodupReg hwInit
              have hPlaceNe : (⟨base + w⟩ : PlaceId) ≠ r := by
                intro hEq; exact hWNeV (Nat.add_left_cancel (PlaceId.mk.inj hEq))
              have hwInit0 := (List.mem_erase_of_ne hPlaceNe).mp hwInit
              rcases hRel.linearOwned w wTy hwTy hwLin hwInit0 with ⟨_, hp⟩ | ⟨y, hOwnY, hYCls, hYTy, hYInit, hYRho⟩
              · cases hp
              · have hYNeX : y ≠ x := by
                  intro hEq; subst hEq
                  have hInj := Option.some.inj (hRho.symm.trans hYRho)
                  cases Sigma.mk.inj hInj |>.1
                  have hVeq := SSAValue.mk.inj (SSARead.value.inj (eq_of_heq (Sigma.mk.inj hInj).2))
                  exact hWNeV hVeq.symm
                exact Or.inr ⟨y, by simp [updateOwner, hWNeV, hOwnY], hYCls, hYTy,
                  (List.mem_erase_of_ne hYNeX).mpr hYInit, by simp [updateRho, hYNeX, hYRho]⟩
            linearRhoOwner := fun y yTy reg hYCls hYTy hYLin hYInit hYRho => by
              have hYNeX : y ≠ x := fun hEq => List.Nodup.not_mem_erase hRel.initNodupMem (hEq ▸ hYInit)
              simp only [updateRho, hYNeX, ↓reduceIte] at hYRho
              have hOwnY := hRel.linearRhoOwner y yTy reg hYCls hYTy hYLin
                ((List.mem_erase_of_ne hYNeX).mp hYInit) hYRho
              have hRegNe : reg.id ≠ v.id := by
                intro hEq
                exact hYNeX (Option.some.inj (hOwnY.symm.trans (hEq ▸ hOwnVIsX)))
              simp [updateOwner, hRegNe, hOwnY] }

/-- Shared virtual-destination write simulation for both `.bind` and `.op` steps (handles
both `Copy` and linear destinations, and both fresh `r ∉ q'.live` and loop re-entry
`r ∈ q'.live`). -/
private theorem write_virtual_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {q q' stored' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho ownerOf [] q q')
    {ty : language.operands.Ty} {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {val : language.operands.Val}
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual)
    (hNonInt : DefNonInterfering rho ownerOf x v.id)
    (hParam : rv.metaView.ParamOutcome [⟨ty, BIR.register base v⟩] [val] q' stored' false) :
    ∃ stored,
      mem.Writes q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val stored ∧
      StateRel mem rv base
        (updateRho rho x (some ⟨ty, .value v⟩))
        (updateOwner ownerOf v.id (some x))
        [] stored stored' ∧
      stored.effects = q.effects ∧ stored'.effects = q'.effects := by
  letI := language.typeDecidableEq
  obtain ⟨hRTy, hStored'Eq⟩ := paramOutcome_single_virtual_reg hRegVirt hRel.noVirtAddrReg
    (fun path => hRel.noVirtMovedReg ⟨base + v.id⟩ path hRegVirt) hParam
  let r : PlaceId := ⟨base + v.id⟩
  let stored : MemoryRegisters language profile := { q with
    initialized := if q.initialized.contains x then q.initialized else x :: q.initialized
    virtualValues := (x, val) :: AList.erase q.virtualValues x }
  have hNoAddrX : AList.lookup q.addressIds x = none := hRel.noVirtAddrMem x hXCls
  have hNoMovedX : ∀ path, (x, path) ∉ q.movedFields := fun path => hRel.noVirtMovedMem x path hXCls
  have hValidX : mem.validPlace q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ = true := by
    unfold Memory.validPlace
    exact decide_eq_true ⟨hXCls, by simp [hXTy, bind, Option.bind]⟩
  have hMayInit : mem.mayInitialize q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ = true := by
    unfold Memory.mayInitialize
    dsimp only
    cases hInit : q.initialized.contains x with
    | true =>
      simp only [Bool.not_true, Bool.false_eq_true, ↓reduceIte,
        initializedAt_of_no_moved (List.contains_iff_mem.mp hInit) hNoMovedX]
    | false =>
      rfl
  have hDiscFalse : ∀ allowCopy, mem.discardRemainder q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ allowCopy = false := by
    intro allowCopy
    unfold Memory.discardRemainder
    have hEmpty : (q.movedFields.filterMap fun (owner, moved) =>
        if owner == x && [].isPrefixOf moved then some (moved.drop 0) else none) = [] := by
      apply List.filterMap_eq_nil_iff.mpr
      intro e he
      obtain ⟨o, mp⟩ := e
      by_cases ho : o = x
      · subst ho; exact absurd he (hNoMovedX mp)
      · simp [ho]
    change (!((q.movedFields.filterMap fun (owner, moved) =>
        if owner == x && [].isPrefixOf moved then some (moved.drop 0) else none).isEmpty) && _) = false
    rw [hEmpty]
    rfl
  have hAuth : ∃ owners, mem.authorizeWrite q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ = some owners := by
    unfold Memory.authorizeWrite Memory.writeOwnerView
    rw [hDiscFalse true, hDiscFalse false]
    simp only [Bool.false_and, Bool.false_eq_true, ↓reduceIte, Bool.or_false]
    have hAnyFalse : (q.movedFields.any fun (owner, moved) => owner == x && moved.isPrefixOf []) = false := by
      apply List.any_eq_false.mpr
      intro e he
      obtain ⟨o, mp⟩ := e
      by_cases ho : o = x
      · subst ho; exact absurd he (hNoMovedX mp)
      · simp [ho]
    rw [hAnyFalse, Bool.or_false]
    by_cases hInit : x ∈ q.initialized
    · rw [List.contains_iff_mem.mpr hInit]
      simp only [Bool.not_true, Bool.false_eq_true, ↓reduceIte]
      exact unaddressed_own_reinitialize_some hNoAddrX hRel.ownBounded (Or.inr (hXWritePerm hInit))
    · have hNotC : q.initialized.contains x = false := by
        cases hc : q.initialized.contains x
        · rfl
        · exact absurd (List.contains_iff_mem.mp hc) hInit
      rw [hNotC]
      simp only [Bool.not_false, ↓reduceIte]
      exact unaddressed_own_reinitialize_some hNoAddrX hRel.ownBounded (Or.inl rfl)
  obtain ⟨owners, hAuthEq⟩ := hAuth
  have hWriteVal : mem.writeValue q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val = some stored := by
    unfold Memory.writeValue
    dsimp only
    rw [List.contains_iff_mem.mpr hXLive, hMayInit]
    simp only [Bool.not_true, Bool.or_self, Bool.false_eq_true, ↓reduceIte, bind, Option.bind,
      hAuthEq, Memory.markWritten, Memory.replaceLocal, List.isEmpty_nil, pure, Option.some.injEq]
    have hFilter : (q.movedFields.filter fun (owner, moved) =>
        owner != x || ![].isPrefixOf moved) = q.movedFields := by
      apply List.filter_eq_self.mpr
      intro e he
      obtain ⟨o, mp⟩ := e
      by_cases ho : o = x
      · subst ho; exact absurd he (hNoMovedX mp)
      · simp [ho]
    cases q with
    | mk frame bytes callers effects ownership nextAddr exh =>
      cases frame with
      | mk fr blk pc vv mat lv init zv aIds mf =>
        simp only [stored, MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and, and_true]
        refine ⟨by simpa using hFilter, ?_⟩
        change (match AList.lookup aIds x with | none => ownership | some _ => _) = ownership
        rw [hNoAddrX]
  have hStoredInitX : x ∈ stored.initialized := by
    dsimp only [stored]
    split
    · rename_i hc; exact List.contains_iff_mem.mp hc
    · exact List.mem_cons_self
  have hStores : mem.StoresValue stored (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val := by
    refine ⟨?_, fun h => by cases h⟩
    rw [virtual_loadValue_eq (state := stored) hXCls hXTy hXLive hStoredInitX hNoMovedX]
    exact alist_lookup_cons_eq
  have hWrites : mem.Writes q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val stored := by
    refine ⟨⟨hValidX, ?_⟩, (fun h => by cases h), hWriteVal, hStores⟩
    intro hInitAt
    have hXIn : x ∈ q.initialized := by
      unfold Memory.initializedAt at hInitAt
      exact List.contains_iff_mem.mp (Bool.and_eq_true_iff.mp hInitAt).1
    exact (hXWritePerm hXIn).1
  have hXNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ x := by
    intro p hp hEq; rw [hEq, hXCls] at hp; cases hp
  have hRNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ r := by
    intro p hp hEq
    have hLt := hCompat.memClassBelowBase p .materialized hp
    rw [hEq] at hLt
    dsimp only [r] at hLt
    omega
  refine ⟨stored, hWrites, ?_, rfl, by rw [hStored'Eq]⟩
  subst hStored'Eq
  refine {
    frameEq := hRel.frameEq
    bytesEq := hRel.bytesEq
    zeroValuesEq := hRel.zeroValuesEq
    materializedEq := hRel.materializedEq
    addressIdsEq := hRel.addressIdsEq
    nextAddressIdEq := hRel.nextAddressIdEq
    ownershipEq := hRel.ownershipEq
    movedFieldsEq := hRel.movedFieldsEq
    effectsEq := hRel.effectsEq
    exhaustedEq := hRel.exhaustedEq
    callersAddressedEq := hRel.callersAddressedEq
    initNodupMem := by
      dsimp only [stored]
      split
      · exact hRel.initNodupMem
      · rename_i hnc
        exact List.nodup_cons.mpr ⟨fun hm => hnc (List.contains_iff_mem.mpr hm), hRel.initNodupMem⟩
    initNodupReg := by
      dsimp only
      split
      · exact hRel.initNodupReg
      · rename_i hnc
        exact List.nodup_cons.mpr ⟨fun hm => hnc (List.contains_iff_mem.mpr hm), hRel.initNodupReg⟩
    ownBounded := hRel.ownBounded
    noVirtAddrMem := hRel.noVirtAddrMem
    noVirtAddrReg := hRel.noVirtAddrReg
    noVirtMovedMem := hRel.noVirtMovedMem
    noVirtMovedReg := hRel.noVirtMovedReg
    noVirtZeroMem := hRel.noVirtZeroMem
    noVirtZeroReg := hRel.noVirtZeroReg
    matLiveAgree := fun p hp => by
      have hNe : p ≠ ⟨base + v.id⟩ := hRNotMat p hp
      dsimp only [stored]
      split
      · exact hRel.matLiveAgree p hp
      · simp only [List.mem_cons, hNe, false_or, hRel.matLiveAgree p hp]
    matInitAgree := fun p hp => by
      have hNeR : p ≠ ⟨base + v.id⟩ := hRNotMat p hp
      have hNeX : p ≠ x := hXNotMat p hp
      dsimp only [stored]
      split <;> split <;> simp only [List.mem_cons, hNeR, hNeX, false_or, hRel.matInitAgree p hp]
    regLiveValid := fun p hp => by
      dsimp only at hp
      split at hp
      · exact hRel.regLiveValid p hp
      · rcases List.mem_cons.mp hp with rfl | hTail
        · exact Or.inr ⟨Nat.le_add_right base v.id, hRegVirt⟩
        · exact hRel.regLiveValid p hTail
    virtAgree := fun y yTy hy hTy hyInit => by
      by_cases hYX : y = x
      · subst hYX
        have hTyEq : ty = yTy := Option.some.inj (hXTy.symm.trans hTy)
        subst hTyEq
        refine ⟨.value v, by simp [updateRho], hRTy, ?_, ?_, ?_⟩
        · dsimp only
          split
          · rename_i hc; exact List.contains_iff_mem.mp hc
          · exact List.mem_cons_self
        · dsimp only
          split
          · rename_i hc; exact List.contains_iff_mem.mp hc
          · exact List.mem_cons_self
        · dsimp only [stored]
          rw [alist_lookup_cons_eq, alist_lookup_cons_eq]
      · have hyInit0 : y ∈ q.initialized := by
          dsimp only [stored] at hyInit
          split at hyInit
          · exact hyInit
          · rcases List.mem_cons.mp hyInit with hEq | hTail
            · exact absurd hEq hYX
            · exact hTail
        obtain ⟨srY, hRhoY, hMatchY⟩ := hRel.virtAgree y yTy hy hTy hyInit0
        refine ⟨srY, by simp [updateRho, hYX, hRhoY], ?_⟩
        cases srY with
        | literal lit =>
          dsimp only [stored]
          rw [alist_lookup_cons_ne (Ne.symm hYX), alist_lookup_erase_ne (Ne.symm hYX)]
          exact hMatchY
        | value reg =>
          obtain ⟨h1, h2, h3, h4⟩ := hMatchY
          have hRegNe : reg.id ≠ v.id := hNonInt.1 y ⟨yTy, .value reg⟩ hYX hRhoY
          have hPlaceNe : (⟨base + reg.id⟩ : PlaceId) ≠ r := by
            intro hEq; exact hRegNe (Nat.add_left_cancel (PlaceId.mk.inj hEq))
          refine ⟨h1, ?_, ?_, ?_⟩
          · dsimp only
            split
            · exact h2
            · exact List.mem_cons_of_mem _ h2
          · dsimp only
            split
            · exact h3
            · exact List.mem_cons_of_mem _ h3
          · dsimp only [stored]
            rw [alist_lookup_cons_ne hPlaceNe.symm, alist_lookup_erase_ne hPlaceNe.symm,
              alist_lookup_cons_ne (Ne.symm hYX), alist_lookup_erase_ne (Ne.symm hYX)]
            exact h4
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := fun w wTy hwTy hwLin hwInit => by
      by_cases hWV : w = v.id
      · subst hWV
        have hTyEq : ty = wTy := Option.some.inj (hRTy.symm.trans hwTy)
        subst hTyEq
        exact Or.inr ⟨x, by simp [updateOwner], hXCls, hXTy, hStoredInitX, by simp [updateRho]⟩
      · have hPlaceNe : (⟨base + w⟩ : PlaceId) ≠ r := by
          intro hEq; exact hWV (Nat.add_left_cancel (PlaceId.mk.inj hEq))
        have hwInit0 : ⟨base + w⟩ ∈ q'.initialized := by
          dsimp only at hwInit
          split at hwInit
          · exact hwInit
          · rcases List.mem_cons.mp hwInit with hEq | hTail
            · exact absurd hEq hPlaceNe
            · exact hTail
        rcases hRel.linearOwned w wTy hwTy hwLin hwInit0 with ⟨_, hp⟩ | ⟨y, hOwnY, hYCls, hYTy, hYInit, hYRho⟩
        · cases hp
        · have hYNeX : y ≠ x := by
            intro hEq; subst hEq
            have hTyEq : ty = wTy := Option.some.inj (hXTy.symm.trans hYTy)
            subst hTyEq
            have hCopy := (hXWritePerm hYInit).1
            rw [hCopy] at hwLin; cases hwLin
          have hYStoredInit : y ∈ stored.initialized := by
            dsimp only [stored]
            split
            · exact hYInit
            · exact List.mem_cons_of_mem _ hYInit
          exact Or.inr ⟨y, by simp [updateOwner, hWV, hOwnY], hYCls, hYTy, hYStoredInit,
            by simp [updateRho, hYNeX, hYRho]⟩
    linearRhoOwner := fun y yTy reg hYCls hYTy hYLin hYInit hYRho => by
      by_cases hYX : y = x
      · subst hYX
        simp only [updateRho, ↓reduceIte, Option.some.injEq] at hYRho
        have hTyEq : ty = yTy := (Sigma.mk.inj hYRho).1
        subst hTyEq
        have hRegEq : reg = v := (SSARead.value.inj (eq_of_heq (Sigma.mk.inj hYRho).2)).symm
        subst hRegEq
        simp [updateOwner]
      · simp only [updateRho, hYX, ↓reduceIte] at hYRho
        have hyInit0 : y ∈ q.initialized := by
          dsimp only [stored] at hYInit
          split at hYInit
          · exact hYInit
          · rcases List.mem_cons.mp hYInit with hEq | hTail
            · exact absurd hEq hYX
            · exact hTail
        have hRegNe : reg.id ≠ v.id := hNonInt.1 y ⟨yTy, .value reg⟩ hYX hYRho
        simp [updateOwner, hRegNe, hRel.linearRhoOwner y yTy reg hYCls hYTy hYLin hyInit0 hYRho] }

/-- **Theorem 2 (Bind step case — virtual destination, BOTH `Copy` and linear, fresh and
loop re-entry, literal and virtual `.copy`/`.move` sources)**:
A matched `RegView` `.located orig (.bind (register base v) (registerRead base sSrc))` step
simulates 1-to-1 to a `Memory` `.bind ⟨⟨x, []⟩, .virtual⟩ mSrc` step and preserves the full
simulation invariant `R` (with updated `(rho', ownerOf')`). -/
theorem bind_virtual_step_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
    {q q' q'' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat} {orig : Origin}
    {ty : language.operands.Ty} {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    (hCompat : FrameCompat mem rv q.frame base)
    (hR : R mem rv base rho0 own0 [] [] q q')
    (hReadRen : ReadRenames fn blk instIdx 0 rho0 own0 mSrc [] sSrc rho1 own1)
    (hReadReady : VirtualReadReady mem q mSrc)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ (qAfterRead : MemoryRegisters language profile), qAfterRead.frame = q.frame →
      (x ∈ qAfterRead.initialized →
        language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true))
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual)
    (hNonInt : DefNonInterfering rho1 own1 x v.id)
    (hStep : rv.opStep q' q''
      (.located orig (.bind (BIR.register base v) (BIR.registerRead base sSrc))) false) :
    ∃ q₁,
      mem.InstructionStepWith q q₁ false false (.bind ⟨⟨x, []⟩, .virtual⟩ mSrc) false ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, .value v⟩))
        (updateOwner own1 v.id (some x))
        [] [] q₁ q'' ∧
      q₁.effects = q''.effects := by
  have hRel := R.to_checkpoint hR
  obtain ⟨val, afterRead', stored', hRead', hParam, rfl⟩ := hStep
  simp only [Bool.false_or, ↓reduceIte] at hParam
  obtain ⟨afterRead, hReadMem, hRelAfter, hFMem, _, hFReg, _, _, hLiveIff⟩ :=
    readValue_virtual_simulates hCompat hRel hReadRen hReadReady hRead'
  have hCompatAfter : FrameCompat mem rv afterRead.frame base := hFMem ▸ hCompat
  obtain ⟨stored, hWrites, hRelStored, _, _⟩ :=
    write_virtual_simulates hCompatAfter hRelAfter
      (hFMem ▸ hXCls) (hFMem ▸ hXTy) ((hLiveIff x).mpr hXLive)
      (by intro hIn; rw [hFMem]; exact hXWritePerm afterRead hFMem hIn)
      (hFReg ▸ hRegVirt) hNonInt hParam
  refine ⟨stored.advance, ?_, R.of_checkpoint ?_, hRelStored.effectsEq.symm⟩
  · exact ⟨val, afterRead, stored, hReadMem, hWrites, rfl⟩
  · exact {
      frameEq := hRelStored.frameEq
      bytesEq := hRelStored.bytesEq
      zeroValuesEq := hRelStored.zeroValuesEq
      materializedEq := hRelStored.materializedEq
      addressIdsEq := hRelStored.addressIdsEq
      nextAddressIdEq := hRelStored.nextAddressIdEq
      ownershipEq := hRelStored.ownershipEq
      movedFieldsEq := hRelStored.movedFieldsEq
      effectsEq := hRelStored.effectsEq
      exhaustedEq := hRelStored.exhaustedEq
      callersAddressedEq := hRelStored.callersAddressedEq
      initNodupMem := hRelStored.initNodupMem
      initNodupReg := hRelStored.initNodupReg
      ownBounded := hRelStored.ownBounded
      noVirtAddrMem := hRelStored.noVirtAddrMem
      noVirtAddrReg := hRelStored.noVirtAddrReg
      noVirtMovedMem := hRelStored.noVirtMovedMem
      noVirtMovedReg := hRelStored.noVirtMovedReg
      noVirtZeroMem := hRelStored.noVirtZeroMem
      noVirtZeroReg := hRelStored.noVirtZeroReg
      matLiveAgree := hRelStored.matLiveAgree
      matInitAgree := hRelStored.matInitAgree
      regLiveValid := hRelStored.regLiveValid
      virtAgree := hRelStored.virtAgree
      pendingAgree := hRelStored.pendingAgree
      pendingNodup := hRelStored.pendingNodup
      pendingDisjointRho := hRelStored.pendingDisjointRho
      linearOwned := hRelStored.linearOwned
      linearRhoOwner := hRelStored.linearRhoOwner }

/-! ### Full `.op` Step Case (Arbitrary `Args` + Arbitrary `addresses`) -/

private def decodeArgs (base : Nat) :
    {types : List language.operands.Ty} →
    Args (SSARead language.operands.Ty lang.literal) types →
    Args (MemoryRead language.operands.Ty lang.literal) types
  | _, .nil => .nil
  | _, .cons r rest => .cons (BIR.registerRead base r) (decodeArgs base rest)

/-- Predicate stating that every operand read in `mArgs` is virtual/literal-ready at the
step where it is evaluated along the left-to-right `readArgs` walk. -/
def ArgsReady (mem : Memory lang profile) :
    {types : List language.operands.Ty} →
    MemoryRegisters language profile →
    Args (MemoryRead language.operands.Ty lang.literal) types → Prop
  | _, _, .nil => True
  | _, q, .cons r rest =>
    VirtualReadReady mem q r ∧
    ∀ v q1, mem.readValue q r = some (v, q1) → ArgsReady mem q1 rest

private theorem readArgs_virtual_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {fn : FnId} {blk : BlockId} {instIdx opIdx : Nat}
    {tys : List language.operands.Ty}
    {rho0 rhoEnd : Rho language.operands.Ty lang.literal} {own0 ownEnd : OwnerMap}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {q q' afterReads' : MemoryRegisters language profile}
    {values : List language.operands.Val}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho0 own0 [] q q')
    (hRen : ArgsRename fn blk instIdx opIdx rho0 own0 mArgs [] sArgs rhoEnd ownEnd)
    (hReady : ArgsReady mem q mArgs)
    (hRead' : rv.metaView.readArgs (decodeArgs base sArgs) q' = some (values, afterReads')) :
    ∃ afterReads,
      mem.readArgs mArgs q = some (values, afterReads) ∧
      StateRel mem rv base rhoEnd ownEnd [] afterReads afterReads' ∧
      afterReads.frame = q.frame ∧ afterReads'.frame = q'.frame ∧
      (∀ r, r ∈ afterReads.live ↔ r ∈ q.live) := by
  generalize hLoads : ([] : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))) = loads at hRen
  induction hRen generalizing q q' values with
  | nil =>
    simp only [decodeArgs, Memory.readArgs, Option.some.injEq, Prod.mk.injEq] at hRead' ⊢
    obtain ⟨rfl, rfl⟩ := hRead'
    exact ⟨q, ⟨rfl, rfl⟩, hRel, rfl, rfl, fun _ => Iff.rfl⟩
  | cons hHead hTail ih =>
    obtain ⟨hLHead, hLTail⟩ := List.append_eq_nil_iff.mp hLoads.symm
    subst hLHead hLTail
    simp only [decodeArgs, Memory.readArgs, bind, Option.bind] at hRead' ⊢
    rename_i _ _ _ _ _ _ _ _ _ mArg mRest sArg sRest
    cases hr : rv.metaView.readValue q' (BIR.registerRead base sArg) with
    | none =>
      simp only [hr] at hRead'
      cases hRead'
    | some p =>
      obtain ⟨v, s1'⟩ := p
      simp only [hr] at hRead'
      cases ht : rv.metaView.readArgs (decodeArgs base sRest) s1' with
      | none =>
        simp only [ht] at hRead'
        cases hRead'
      | some p2 =>
        obtain ⟨vs, sEnd'⟩ := p2
        simp only [ht, pure, Option.some.injEq, Prod.mk.injEq] at hRead'
        obtain ⟨rfl, rfl⟩ := hRead'
        obtain ⟨s1, hRead1, hRel1, hF1, _, hF1', _, _, hLive1⟩ :=
          readValue_virtual_simulates hCompat hRel hHead hReady.1 hr
        obtain ⟨sEnd, hReadRest, hRelEnd, hFEnd, hFEnd', hLiveEnd⟩ :=
          ih (hF1 ▸ hCompat) hRel1 (hReady.2 v s1 hRead1) ht rfl
        refine ⟨sEnd, ?_, hRelEnd, hFEnd.trans hF1, hFEnd'.trans hF1',
          fun r => (hLiveEnd r).trans (hLive1 r)⟩
        simp [hRead1, hReadRest]

private theorem prepareAddresses_preserves_stateRel {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho ownerOf [] q q')
    (addrs : List (Sigma (Place language.operands.Ty)))
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized) :
    let mAddrs := addrs.map fun p => (⟨p.1, ⟨p.2, .materialized⟩⟩ : Sigma (MemoryPlace _))
    StateRel mem rv base rho ownerOf []
      (Memory.prepareAddresses q mAddrs) (Memory.prepareAddresses q' mAddrs) ∧
    (Memory.prepareAddresses q mAddrs).frame = q.frame ∧
    (Memory.prepareAddresses q' mAddrs).frame = q'.frame ∧
    (∀ r, r ∈ (Memory.prepareAddresses q mAddrs).live ↔ r ∈ q.live) := by
  let mAddrs := addrs.map fun p => (⟨p.1, ⟨p.2, .materialized⟩⟩ : Sigma (MemoryPlace _))
  have hPair :
      (Memory.prepareAddresses q' mAddrs).addressIds = (Memory.prepareAddresses q mAddrs).addressIds ∧
      (Memory.prepareAddresses q' mAddrs).nextAddressId = (Memory.prepareAddresses q mAddrs).nextAddressId ∧
      (Memory.prepareAddresses q mAddrs).frame = q.frame ∧
      (Memory.prepareAddresses q' mAddrs).frame = q'.frame ∧
      (Memory.prepareAddresses q mAddrs).live = q.live ∧
      (Memory.prepareAddresses q' mAddrs).live = q'.live ∧
      (Memory.prepareAddresses q mAddrs).initialized = q.initialized ∧
      (Memory.prepareAddresses q' mAddrs).initialized = q'.initialized ∧
      (Memory.prepareAddresses q mAddrs).virtualValues = q.virtualValues ∧
      (Memory.prepareAddresses q' mAddrs).virtualValues = q'.virtualValues ∧
      (Memory.prepareAddresses q mAddrs).zeroValues = q.zeroValues ∧
      (Memory.prepareAddresses q' mAddrs).zeroValues = q'.zeroValues ∧
      (Memory.prepareAddresses q mAddrs).materialized = q.materialized ∧
      (Memory.prepareAddresses q' mAddrs).materialized = q'.materialized ∧
      (Memory.prepareAddresses q mAddrs).bytes = q.bytes ∧
      (Memory.prepareAddresses q' mAddrs).bytes = q'.bytes ∧
      (Memory.prepareAddresses q mAddrs).ownership = q.ownership ∧
      (Memory.prepareAddresses q' mAddrs).ownership = q'.ownership ∧
      (Memory.prepareAddresses q mAddrs).movedFields = q.movedFields ∧
      (Memory.prepareAddresses q' mAddrs).movedFields = q'.movedFields ∧
      (Memory.prepareAddresses q mAddrs).effects = q.effects ∧
      (Memory.prepareAddresses q' mAddrs).effects = q'.effects ∧
      (Memory.prepareAddresses q mAddrs).resourceExhausted = q.resourceExhausted ∧
      (Memory.prepareAddresses q' mAddrs).resourceExhausted = q'.resourceExhausted ∧
      (Memory.prepareAddresses q mAddrs).callers = q.callers ∧
      (Memory.prepareAddresses q' mAddrs).callers = q'.callers := by
    have hAux : ∀ (ops : List (Sigma (MemoryPlace language.operands.Ty)))
        (a b : MemoryRegisters language profile),
        b.addressIds = a.addressIds → b.nextAddressId = a.nextAddressId →
        (ops.foldl prepareAddressOne b).addressIds = (ops.foldl prepareAddressOne a).addressIds ∧
        (ops.foldl prepareAddressOne b).nextAddressId = (ops.foldl prepareAddressOne a).nextAddressId ∧
        (ops.foldl prepareAddressOne a).frame = a.frame ∧
        (ops.foldl prepareAddressOne b).frame = b.frame ∧
        (ops.foldl prepareAddressOne a).live = a.live ∧
        (ops.foldl prepareAddressOne b).live = b.live ∧
        (ops.foldl prepareAddressOne a).initialized = a.initialized ∧
        (ops.foldl prepareAddressOne b).initialized = b.initialized ∧
        (ops.foldl prepareAddressOne a).virtualValues = a.virtualValues ∧
        (ops.foldl prepareAddressOne b).virtualValues = b.virtualValues ∧
        (ops.foldl prepareAddressOne a).zeroValues = a.zeroValues ∧
        (ops.foldl prepareAddressOne b).zeroValues = b.zeroValues ∧
        (ops.foldl prepareAddressOne a).materialized = a.materialized ∧
        (ops.foldl prepareAddressOne b).materialized = b.materialized ∧
        (ops.foldl prepareAddressOne a).bytes = a.bytes ∧
        (ops.foldl prepareAddressOne b).bytes = b.bytes ∧
        (ops.foldl prepareAddressOne a).ownership = a.ownership ∧
        (ops.foldl prepareAddressOne b).ownership = b.ownership ∧
        (ops.foldl prepareAddressOne a).movedFields = a.movedFields ∧
        (ops.foldl prepareAddressOne b).movedFields = b.movedFields ∧
        (ops.foldl prepareAddressOne a).effects = a.effects ∧
        (ops.foldl prepareAddressOne b).effects = b.effects ∧
        (ops.foldl prepareAddressOne a).resourceExhausted = a.resourceExhausted ∧
        (ops.foldl prepareAddressOne b).resourceExhausted = b.resourceExhausted ∧
        (ops.foldl prepareAddressOne a).callers = a.callers ∧
        (ops.foldl prepareAddressOne b).callers = b.callers := by
      intro ops
      induction ops with
      | nil =>
        intro a b hA hN
        exact ⟨hA, hN, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl,
          rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
      | cons op rest ih =>
        intro a b hA hN
        simp only [List.foldl_cons]
        have hStepA : (prepareAddressOne b op).addressIds = (prepareAddressOne a op).addressIds := by
          unfold prepareAddressOne; rw [hA, hN]; split <;> simp [hA]
        have hStepN : (prepareAddressOne b op).nextAddressId = (prepareAddressOne a op).nextAddressId := by
          unfold prepareAddressOne; rw [hA, hN]; split <;> simp [hN]
        have hRest := ih (prepareAddressOne a op) (prepareAddressOne b op) hStepA hStepN
        have hKeep : ∀ s : MemoryRegisters language profile,
            (prepareAddressOne s op).frame = s.frame ∧
            (prepareAddressOne s op).live = s.live ∧
            (prepareAddressOne s op).initialized = s.initialized ∧
            (prepareAddressOne s op).virtualValues = s.virtualValues ∧
            (prepareAddressOne s op).zeroValues = s.zeroValues ∧
            (prepareAddressOne s op).materialized = s.materialized ∧
            (prepareAddressOne s op).bytes = s.bytes ∧
            (prepareAddressOne s op).ownership = s.ownership ∧
            (prepareAddressOne s op).movedFields = s.movedFields ∧
            (prepareAddressOne s op).effects = s.effects ∧
            (prepareAddressOne s op).resourceExhausted = s.resourceExhausted ∧
            (prepareAddressOne s op).callers = s.callers := by
          intro s; unfold prepareAddressOne; split <;> exact ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
        obtain ⟨ha1, ha2, ha3, ha4, ha5, ha6, ha7, ha8, ha9, ha10, ha11, ha12⟩ := hKeep a
        obtain ⟨hb1, hb2, hb3, hb4, hb5, hb6, hb7, hb8, hb9, hb10, hb11, hb12⟩ := hKeep b
        exact ⟨hRest.1, hRest.2.1,
          hRest.2.2.1.trans ha1, hRest.2.2.2.1.trans hb1,
          hRest.2.2.2.2.1.trans ha2, hRest.2.2.2.2.2.1.trans hb2,
          hRest.2.2.2.2.2.2.1.trans ha3, hRest.2.2.2.2.2.2.2.1.trans hb3,
          hRest.2.2.2.2.2.2.2.2.1.trans ha4, hRest.2.2.2.2.2.2.2.2.2.1.trans hb4,
          hRest.2.2.2.2.2.2.2.2.2.2.1.trans ha5, hRest.2.2.2.2.2.2.2.2.2.2.2.1.trans hb5,
          hRest.2.2.2.2.2.2.2.2.2.2.2.2.1.trans ha6, hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans hb6,
          hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans ha7, hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans hb7,
          hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans ha8, hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans hb8,
          hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans ha9, hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans hb9,
          hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans ha10, hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans hb10,
          hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans ha11, hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans hb11,
          hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.1.trans ha12, hRest.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.2.trans hb12⟩
    exact hAux mAddrs q q' hRel.addressIdsEq hRel.nextAddressIdEq
  obtain ⟨hAddrEq, hNextEq, hFq, hFq', hLq, hLq', hIq, hIq', hVq, hVq', hZq, hZq',
    hMq, hMq', hBq, hBq', hOq, hOq', hMvq, hMvq', hEq, hEq', hExq, hExq', hCq, hCq'⟩ := hPair
  have hNonVirtMem : ∀ op ∈ mAddrs, mem.classAt q.frame op.2.logical.root ≠ some .virtual := by
    intro op hop hV
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hop
    rw [hMatAddrs p hp] at hV; cases hV
  have hNonVirtReg : ∀ op ∈ mAddrs, rv.metaView.classAt q'.frame op.2.logical.root ≠ some .virtual := by
    intro op hop hV
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hop
    rw [hRel.frameEq, hCompat.matClass p.2.root (hMatAddrs p hp)] at hV; cases hV
  refine ⟨{
    frameEq := by rw [hFq', hFq, hRel.frameEq]
    bytesEq := by rw [hBq', hBq, hRel.bytesEq]
    zeroValuesEq := by rw [hZq', hZq, hRel.zeroValuesEq]
    materializedEq := by rw [hMq', hMq, hRel.materializedEq]
    addressIdsEq := hAddrEq
    nextAddressIdEq := hNextEq
    ownershipEq := by rw [hOq', hOq, hRel.ownershipEq]
    movedFieldsEq := by rw [hMvq', hMvq, hRel.movedFieldsEq]
    effectsEq := by rw [hEq', hEq, hRel.effectsEq]
    exhaustedEq := by rw [hExq', hExq, hRel.exhaustedEq]
    callersAddressedEq := by rw [hCq', hCq]; exact hRel.callersAddressedEq
    initNodupMem := hIq ▸ hRel.initNodupMem
    initNodupReg := hIq' ▸ hRel.initNodupReg
    ownBounded := hOq ▸ hRel.ownBounded
    noVirtAddrMem := hRel.noVirtAddrMem.prepareAddresses hNonVirtMem
    noVirtAddrReg := hRel.noVirtAddrReg.prepareAddresses hNonVirtReg
    noVirtMovedMem := by rw [hFq, hMvq]; exact hRel.noVirtMovedMem
    noVirtMovedReg := by rw [hFq', hMvq']; exact hRel.noVirtMovedReg
    noVirtZeroMem := by rw [hFq, hZq]; exact hRel.noVirtZeroMem
    noVirtZeroReg := by rw [hFq', hZq']; exact hRel.noVirtZeroReg
    matLiveAgree := by rw [hFq, hLq, hLq']; exact hRel.matLiveAgree
    matInitAgree := by rw [hFq, hIq, hIq']; exact hRel.matInitAgree
    regLiveValid := by rw [hFq, hFq', hLq, hLq']; exact hRel.regLiveValid
    virtAgree := by rw [hFq, hFq', hIq, hIq', hLq', hVq, hVq']; exact hRel.virtAgree
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := by rw [hFq, hFq', hIq, hIq']; exact hRel.linearOwned
    linearRhoOwner := by rw [hFq, hIq]; exact hRel.linearRhoOwner },
    hFq, hFq', fun r => by rw [hLq]⟩

private theorem resolveAddress_mat_agree {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho ownerOf [] q q')
    (p : Sigma (Place language.operands.Ty))
    (hMat : mem.classAt q.frame p.2.root = some .materialized) :
    rv.metaView.resolveAddress q' false ⟨p.1, ⟨p.2, .materialized⟩⟩ =
      mem.resolveAddress q false ⟨p.1, ⟨p.2, .materialized⟩⟩ := by
  have hInit : q'.initialized.contains p.2.root = q.initialized.contains p.2.root := by
    cases h1 : q'.initialized.contains p.2.root <;> cases h2 : q.initialized.contains p.2.root
    · rfl
    · exact absurd ((hRel.matInitAgree p.2.root hMat).mpr (List.contains_iff_mem.mp h2))
        (fun hm => by rw [List.contains_iff_mem.mpr hm] at h1; cases h1)
    · exact absurd ((hRel.matInitAgree p.2.root hMat).mp (List.contains_iff_mem.mp h1))
        (fun hm => by rw [List.contains_iff_mem.mpr hm] at h2; cases h2)
    · rfl
  have hLive : q'.live.contains p.2.root = q.live.contains p.2.root := by
    cases h1 : q'.live.contains p.2.root <;> cases h2 : q.live.contains p.2.root
    · rfl
    · exact absurd ((hRel.matLiveAgree p.2.root hMat).mpr (List.contains_iff_mem.mp h2))
        (fun hm => by rw [List.contains_iff_mem.mpr hm] at h1; cases h1)
    · exact absurd ((hRel.matLiveAgree p.2.root hMat).mp (List.contains_iff_mem.mp h1))
        (fun hm => by rw [List.contains_iff_mem.mpr hm] at h2; cases h2)
    · rfl
  unfold Memory.resolveAddress Memory.initializedAt Memory.zeroRoot Memory.rangeAt
  dsimp only
  rw [validPlace_mat_agree hCompat hRel p.2 hMat, hLive, hInit, hRel.movedFieldsEq,
    hRel.addressIdsEq, hRel.frameEq, hCompat.matLayout p.2.root hMat,
    hRel.materializedEq, hRel.bytesEq]

private theorem mapM_resolveAddress_agree {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho ownerOf [] q q')
    (addrs : List (Sigma (Place language.operands.Ty)))
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized) :
    (addrs.map fun p => (⟨p.1, ⟨p.2, .materialized⟩⟩ : Sigma (MemoryPlace _))).mapM
        (rv.metaView.resolveAddress q' false) =
      (addrs.map fun p => (⟨p.1, ⟨p.2, .materialized⟩⟩ : Sigma (MemoryPlace _))).mapM
        (mem.resolveAddress q false) := by
  induction addrs with
  | nil => rfl
  | cons p rest ih =>
    simp only [List.map_cons, List.mapM_cons]
    rw [resolveAddress_mat_agree hCompat hRel p (hMatAddrs p List.mem_cons_self),
      ih (fun x hx => hMatAddrs x (List.mem_cons_of_mem _ hx))]

private theorem operationStore_eq_of_stateRel {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho ownerOf [] q q') :
    Memory.operationStore q' false = Memory.operationStore q false := by
  unfold Memory.operationStore
  have hCallers :
      (q'.callers.flatMap fun c =>
        c.caller.addressIds.filterMap fun (root, id) =>
          (AList.lookup c.caller.zeroValues root).map fun v => (id, v)) =
      (q.callers.flatMap fun c =>
        c.caller.addressIds.filterMap fun (root, id) =>
          (AList.lookup c.caller.zeroValues root).map fun v => (id, v)) := by
    have hEq := hRel.callersAddressedEq
    have hAux : ∀ (cs1 cs2 : List (MemoryContinuation language.operands.Ty language.operands.Val)),
        cs1.map (fun c => (c.caller.addressIds, c.caller.zeroValues)) =
          cs2.map (fun c => (c.caller.addressIds, c.caller.zeroValues)) →
        (cs1.flatMap fun c =>
          c.caller.addressIds.filterMap fun (root, id) =>
            (AList.lookup c.caller.zeroValues root).map fun v => (id, v)) =
        (cs2.flatMap fun c =>
          c.caller.addressIds.filterMap fun (root, id) =>
            (AList.lookup c.caller.zeroValues root).map fun v => (id, v)) := by
      intro cs1
      induction cs1 with
      | nil =>
        intro cs2 h; cases cs2 with | nil => rfl | cons _ _ => cases h
      | cons c1 r1 ih =>
        intro cs2 h
        cases cs2 with
        | nil => cases h
        | cons c2 r2 =>
          simp only [List.map_cons, List.cons.injEq, Prod.mk.injEq] at h
          obtain ⟨⟨hA, hZ⟩, hRest⟩ := h
          simp only [List.flatMap_cons, hA, hZ, ih r2 hRest]
    exact hAux q'.callers q.callers hEq
  congr 1
  · exact hRel.bytesEq
  · exact hRel.ownershipEq
  · change (q'.addressIds.filterMap fun (root, id) =>
        (AList.lookup q'.zeroValues root).map fun v => (id, v)) ++
        (q'.callers.flatMap fun c =>
          c.caller.addressIds.filterMap fun (root, id) =>
            (AList.lookup c.caller.zeroValues root).map fun v => (id, v)) =
      (q.addressIds.filterMap fun (root, id) =>
        (AList.lookup q.zeroValues root).map fun v => (id, v)) ++
        (q.callers.flatMap fun c =>
          c.caller.addressIds.filterMap fun (root, id) =>
            (AList.lookup c.caller.zeroValues root).map fun v => (id, v))
    rw [hRel.addressIdsEq, hRel.zeroValuesEq, hCallers]

private theorem applyOperation_preserves_stateRel {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho ownerOf [] q q')
    (changed : OperationStore language.operands.Val)
    (hOwnChanged : OwnIdsBounded changed.ownership) :
    StateRel mem rv base rho ownerOf []
      (Memory.applyOperation q false changed) (Memory.applyOperation q' false changed) := by
  have hZeroUpd : (Memory.applyOperation q' false changed).zeroValues =
      (Memory.applyOperation q false changed).zeroValues := by
    unfold Memory.applyOperation
    change List.map (fun (root, value) =>
        (root, ((AList.lookup q'.addressIds root).bind (AList.lookup changed.addressedValues)).getD value))
        q'.zeroValues =
      List.map (fun (root, value) =>
        (root, ((AList.lookup q.addressIds root).bind (AList.lookup changed.addressedValues)).getD value))
        q.zeroValues
    rw [hRel.zeroValuesEq, hRel.addressIdsEq]
  have hCallersUpd :
      (Memory.applyOperation q' false changed).callers.map
        (fun c => (c.caller.addressIds, c.caller.zeroValues)) =
      (Memory.applyOperation q false changed).callers.map
        (fun c => (c.caller.addressIds, c.caller.zeroValues)) := by
    have hEq := hRel.callersAddressedEq
    have hAux : ∀ (cs1 cs2 : List (MemoryContinuation language.operands.Ty language.operands.Val)),
        cs1.map (fun c => (c.caller.addressIds, c.caller.zeroValues)) =
          cs2.map (fun c => (c.caller.addressIds, c.caller.zeroValues)) →
        (cs1.map fun c =>
          (c.caller.addressIds,
           List.map (fun (root, value) =>
             (root, ((AList.lookup c.caller.addressIds root).bind
               (AList.lookup changed.addressedValues)).getD value))
             c.caller.zeroValues)) =
        (cs2.map fun c =>
          (c.caller.addressIds,
           List.map (fun (root, value) =>
             (root, ((AList.lookup c.caller.addressIds root).bind
               (AList.lookup changed.addressedValues)).getD value))
             c.caller.zeroValues)) := by
      intro cs1
      induction cs1 with
      | nil =>
        intro cs2 h; cases cs2 with | nil => rfl | cons _ _ => cases h
      | cons c1 r1 ih =>
        intro cs2 h
        cases cs2 with
        | nil => cases h
        | cons c2 r2 =>
          simp only [List.map_cons, List.cons.injEq, Prod.mk.injEq] at h
          obtain ⟨⟨hA, hZ⟩, hRest⟩ := h
          simp only [List.map_cons, hA, hZ, ih r2 hRest]
    unfold Memory.applyOperation
    simp only [List.map_map, Function.comp_def]
    exact hAux q'.callers q.callers hEq
  refine {
    frameEq := hRel.frameEq
    bytesEq := rfl
    zeroValuesEq := hZeroUpd
    materializedEq := hRel.materializedEq
    addressIdsEq := hRel.addressIdsEq
    nextAddressIdEq := hRel.nextAddressIdEq
    ownershipEq := rfl
    movedFieldsEq := hRel.movedFieldsEq
    effectsEq := hRel.effectsEq
    exhaustedEq := hRel.exhaustedEq
    callersAddressedEq := hCallersUpd
    initNodupMem := hRel.initNodupMem
    initNodupReg := hRel.initNodupReg
    ownBounded := hOwnChanged
    noVirtAddrMem := hRel.noVirtAddrMem
    noVirtAddrReg := hRel.noVirtAddrReg
    noVirtMovedMem := hRel.noVirtMovedMem
    noVirtMovedReg := hRel.noVirtMovedReg
    noVirtZeroMem := fun root val hMem => by
      obtain ⟨⟨r0, v0⟩, hIn, hEq⟩ := List.mem_map.mp hMem
      have hR : r0 = root := (Prod.mk.inj hEq).1
      subst hR
      exact hRel.noVirtZeroMem r0 v0 hIn
    noVirtZeroReg := fun root val hMem => by
      obtain ⟨⟨r0, v0⟩, hIn, hEq⟩ := List.mem_map.mp hMem
      have hR : r0 = root := (Prod.mk.inj hEq).1
      subst hR
      exact hRel.noVirtZeroReg r0 v0 hIn
    matLiveAgree := hRel.matLiveAgree
    matInitAgree := hRel.matInitAgree
    regLiveValid := hRel.regLiveValid
    virtAgree := hRel.virtAgree
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := hRel.linearOwned
    linearRhoOwner := hRel.linearRhoOwner }

/-- **Theorem 3 (Full `.op` step case with arbitrary `Args` and arbitrary `addresses`)**:
A matched `RegView` `.located orig (.op (register base v) fop (decodeArgs base sArgs) checks mAddrs)`
step simulates 1-to-1 to a `Memory` `.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks mAddrs` step —
preserving `prepareAddresses`, `resolveAddress`, `operationStore`, `applyOperation`,
`firstTrap`, `effects`, `NoVirtualAddressIds`, `OwnIdsBounded` (via `PreservesOwnIdsBounded`),
and `linearOwned`/`ownerOf`. -/
theorem op_virtual_step_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
    {q q' q'' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat} {orig : Origin}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck}
    {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem rv q.frame base)
    (hR : R mem rv base rho0 own0 [] [] q q')
    (hArgsRen : ArgsRename fn blk instIdx 0 rho0 own0 mArgs [] sArgs rho1 own1)
    (hArgsReady : ArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ (qAfter : MemoryRegisters language profile), qAfter.frame = q.frame →
      (x ∈ qAfter.initialized →
        language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true))
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual)
    (hNonInt : DefNonInterfering rho1 own1 x v.id)
    (hStep : rv.opStep q' q''
      (.located orig (.op (BIR.register base v) fop (decodeArgs base sArgs) checks
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩))) false) :
    ∃ q₁,
      mem.InstructionStepWith q q₁ false false
        (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, .value v⟩))
        (updateOwner own1 v.id (some x))
        [] [] q₁ q'' ∧
      q₁.effects = q''.effects := by
  have hRel := R.to_checkpoint hR
  obtain ⟨values, afterReads', operands, result, effects, changed, stored',
    hRead', hNoTrap, hResolve', hOp', hAddrKeys', hParam, rfl⟩ := hStep
  simp only [Bool.false_or, ↓reduceIte] at hParam
  obtain ⟨afterReads, hReadMem, hRelReads, hFReads, hFReads', hLiveReads⟩ :=
    readArgs_virtual_simulates hCompat hRel hArgsRen hArgsReady hRead'
  have hCompatReads : FrameCompat mem rv afterReads.frame base := hFReads ▸ hCompat
  have hMatReads : ∀ p ∈ addrs, mem.classAt afterReads.frame p.2.root = some .materialized :=
    fun p hp => hFReads ▸ hMatAddrs p hp
  obtain ⟨hRelPrep, hFPrep, hFPrep', hLivePrep⟩ :=
    prepareAddresses_preserves_stateRel hCompatReads hRelReads addrs hMatReads
  have hCompatPrep : FrameCompat mem rv (Memory.prepareAddresses afterReads
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)).frame base :=
    hFPrep ▸ hCompatReads
  have hResolveMem :
      (addrs.map fun p => (⟨p.1, ⟨p.2, .materialized⟩⟩ : Sigma (MemoryPlace _))).mapM
        (mem.resolveAddress (Memory.prepareAddresses afterReads
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) = some operands := by
    rw [← mapM_resolveAddress_agree hCompatPrep hRelPrep addrs (fun p hp => hFPrep ▸ hMatReads p hp)]
    exact hResolve'
  have hStoreEq := operationStore_eq_of_stateRel hRelPrep
  rw [hCompat.declsEq, hStoreEq] at hOp'
  rw [hStoreEq] at hAddrKeys'
  have hOwnChanged : OwnIdsBounded changed.ownership :=
    hPresOwn _ _ _ _ _ _ _ _ _ _ _ hOp' hRelPrep.ownBounded
  have hRelApply := applyOperation_preserves_stateRel hRelPrep changed hOwnChanged
  have hFApply : (Memory.applyOperation (Memory.prepareAddresses afterReads
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).frame = q.frame :=
    hFPrep.trans hFReads
  have hFApply' : (Memory.applyOperation (Memory.prepareAddresses afterReads'
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).frame = q'.frame :=
    hFPrep'.trans hFReads'
  have hCompatApply : FrameCompat mem rv _ base := hFApply ▸ hCompat
  obtain ⟨stored, hWrites, hRelStored, _, _⟩ :=
    write_virtual_simulates hCompatApply hRelApply
      (hFApply ▸ hXCls) (hFApply ▸ hXTy) ((hLivePrep x).mpr ((hLiveReads x).mpr hXLive))
      (by intro hIn; rw [hFApply]; exact hXWritePerm _ hFApply hIn)
      (hFApply' ▸ hRegVirt) hNonInt hParam
  refine ⟨{ stored.advance with effects := stored.effects ++ effects }, ?_, R.of_checkpoint ?_, ?_⟩
  · exact ⟨values, afterReads, operands, result, effects, changed, stored,
      hReadMem, hNoTrap, hResolveMem, hOp', hAddrKeys', hWrites, rfl⟩
  · exact {
      frameEq := hRelStored.frameEq
      bytesEq := hRelStored.bytesEq
      zeroValuesEq := hRelStored.zeroValuesEq
      materializedEq := hRelStored.materializedEq
      addressIdsEq := hRelStored.addressIdsEq
      nextAddressIdEq := hRelStored.nextAddressIdEq
      ownershipEq := hRelStored.ownershipEq
      movedFieldsEq := hRelStored.movedFieldsEq
      effectsEq := by simp [hRelStored.effectsEq]
      exhaustedEq := hRelStored.exhaustedEq
      callersAddressedEq := hRelStored.callersAddressedEq
      initNodupMem := hRelStored.initNodupMem
      initNodupReg := hRelStored.initNodupReg
      ownBounded := hRelStored.ownBounded
      noVirtAddrMem := hRelStored.noVirtAddrMem
      noVirtAddrReg := hRelStored.noVirtAddrReg
      noVirtMovedMem := hRelStored.noVirtMovedMem
      noVirtMovedReg := hRelStored.noVirtMovedReg
      noVirtZeroMem := hRelStored.noVirtZeroMem
      noVirtZeroReg := hRelStored.noVirtZeroReg
      matLiveAgree := hRelStored.matLiveAgree
      matInitAgree := hRelStored.matInitAgree
      regLiveValid := hRelStored.regLiveValid
      virtAgree := hRelStored.virtAgree
      pendingAgree := hRelStored.pendingAgree
      pendingNodup := hRelStored.pendingNodup
      pendingDisjointRho := hRelStored.pendingDisjointRho
      linearOwned := hRelStored.linearOwned
      linearRhoOwner := hRelStored.linearRhoOwner }
  · simp [hRelStored.effectsEq]

end Semantics
end Concrete.Memory.SSARenamingSpike
