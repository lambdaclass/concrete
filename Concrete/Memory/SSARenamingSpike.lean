import Concrete.Interfaces.Contracts
import Concrete.Interfaces.Formation
import Concrete.Memory.Placement

/-!
# IR1 proof spike: `Memory → SSA` simulation invariant, `RenamingOf`, step proofs

Unsealed spike module for the IR1 redesign. It states local copies of the proposed IR1
carriers and proves step cases of the planned `RenamingOf.refines` directly against the
sealed `Memory` semantics (`Concrete.Interfaces.Contracts`, `ConcreteSpec.Core.Own`).
No sealed file is edited.

1. Local carriers and `RegView` semantics: `ReadMode`, `SSADest`, `CFGSite`, `SyntheticInst`
   (`transfer` destinations are materialized `Place`s by type), `RegOp`, `SpikeSSAInst`
   (with an explicit register `bind`), `DecodedSynthetic`, `SpikeRegView`, `opStep`, `opTrap`.
2. Ownership and address-id lemmas against the real `Memory` and `Own`:
   `NoVirtualAddressIds`, `canEnd_initialized_linear_virtual_false`,
   `ends_initialized_linear_virtual_impossible`, `canEnd_uninitialized_or_copy_virtual_true`,
   all under `ConcreteSpec.Core.Own.OwnIdsBounded` (defined once in `Own.lean`, implied by
   `Own.WellFormed`). Two witnesses go through `Memory.InstructionStepWith`, `Memory.canEnd`
   and `Memory.Ends` with a concrete `CoreLanguage` whose `operation` breaks the bound:
   `rogueMoved_breaks_linear_canEnd_and_ends` (an initialized linear root can be ended) and
   `rogueLoan_blocks_dead_copy_canEnd_and_ends` (a dead Copy register cannot be ended).
3. The simulation invariant `R`, with `FrameCompat` bounds restricted to materialized roots.
4. Step cases that `InstRenames` produces. The write-permission hypothesis is stated on the
   actual state (`x ∈ q.initialized → isCopy ty ∧ x mutable`), so immutable and linear
   destinations are covered whenever the destination is uninitialized:
   - `synthetic_load_stutter_simulates`, `synthetic_loads_prefix_simulates` (target stutters);
   - `bind_virtual_zero_simulates`, `assign_virtual_zero_simulates` (source-only stutters for
     the zero-instruction `bindVirtual`/`assignVirtual`, all four `ReadRenames` cases);
   - `bind_virtual_explicit_step_simulates`, `assign_virtual_explicit_step_simulates`
     (one-to-one steps for `bindVirtualExplicit`/`assignVirtualExplicit`);
   - `op_virtual_step_simulates`, `op_with_loads_simulates` (an `op` with a virtual
     destination consuming pending loads; operands may mix virtual, materialized and literal
     reads; addresses are materialized; `operation` is any one that preserves
     `OwnIdsBounded`, taken as the explicit hypothesis `PreservesOwnIdsBounded`).
5. Concrete instantiations (section 6) and the item-8 loop witnesses.

Not covered here: materialized destinations of `op`/`bind`/`assign`, `call`, `destructure`,
terminators and block-parameter edges, and exhaustion except where stated.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

/-! ## 1. Local IR1 Carriers & `RegView` Semantics -/

/-- Explicit operand read mode carried by synthetic `load` instructions for exact 1-to-1
mirroring of `MemoryRead` on materialized operands. -/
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

/-- Compiler-synthesized register operations, excluded from `MemoryInst` by type.
`transfer` destinations are restricted to materialized `Place`s by type (virtual parameters
remain SSA block parameters). -/
inductive SyntheticInst {Ty : Type} (lang : LoweringLanguage Ty) where
  | transfer (dests : List (Sigma (Place Ty)))
      (args : List (Sigma (SSARead Ty lang.literal)))
  | load (mode : ReadMode) {ty : Ty} (dst : SSAValue Ty ty) (src : Place Ty ty)

/-- Split-provenance register operation: lexical instructions carry `Origin`, while
synthesized glue carries `CFGSite` and cannot forge an `Origin` or trap. -/
inductive RegOp (Inst Synth : Type) where
  | located (origin : Origin) (instruction : Inst)
  | synthetic (site : CFGSite) (instruction : Synth)

/-- IR1 SSA instruction carrier (local to this spike): retains `checks` on `op`/`call`,
uses `SSADest`, includes explicit register `bind` (for non-Copy moves / loop saves),
and omits `load` (in `SyntheticInst`) and `addWithOverflow` (BIR-only). -/
inductive SpikeSSAInst {Ty : Type} (lang : LoweringLanguage Ty) where
  | bind {ty : Ty} (dst : SSAValue Ty ty) (src : SSARead Ty lang.literal ty)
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

/-- Decoded synthetic operations in `SSA.memoryView` / `BIR.memoryView`.
`transfer` targets only materialized `Place`s by type. -/
inductive DecodedSynthetic {Ty : Type} (lang : LoweringLanguage Ty) where
  | transfer (dests : List (Sigma (Place Ty)))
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
materialized-only `.transfer` and explicit-mode `.load` directly via `readOperands`/`readValue`
+ `ParamOutcome`. -/
def SpikeRegView.opStep (rv : SpikeRegView lang profile)
    (state next : MemoryRegisters language profile)
    (op : MemoryViewOp lang) (exhausting : Bool := false) : Prop :=
  match op with
  | .located _ inst =>
    rv.metaView.InstructionStepWith state next false true inst exhausting
  | .synthetic _ (.transfer dests args) =>
    let mDests : List (Sigma (MemoryPlace language.operands.Ty)) :=
      dests.map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩
    ∃ values afterRead stored,
      rv.metaView.readOperands args state = some (values, afterRead) ∧
      args.map Sigma.fst = dests.map Sigma.fst ∧
      rv.metaView.ParamOutcome mDests values afterRead stored exhausting ∧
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

/-- Obligation needed on `CoreLanguage.operation` (analogous to `preservesResidentHandles`),
stated directly against `ConcreteSpec.Core.Own.OwnIdsBounded` (derived from `Own.WellFormed`
in `ConcreteSpec/Spec/Own.lean`). -/
def PreservesOwnIdsBounded (langCore : CoreLanguage) : Prop :=
  ∀ env op inputs output values target addresses before result effects after,
    langCore.operation env op inputs output values target addresses before result effects after →
    Own.OwnIdsBounded before.ownership →
    Own.OwnIdsBounded after.ownership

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

theorem alist_lookup_cons_ne {κ α : Type} [DecidableEq κ]
    {k₁ k₂ : κ} {v : α} {l : AList κ α} (hNe : k₁ ≠ k₂) :
    AList.lookup ((k₁, v) :: l) k₂ = AList.lookup l k₂ := by
  simp [AList.lookup, hNe]

theorem alist_lookup_cons_eq {κ α : Type} [DecidableEq κ]
    {k : κ} {v : α} {l : AList κ α} :
    AList.lookup ((k, v) :: l) k = some v := by
  simp [AList.lookup]

theorem alist_lookup_erase_ne {κ α : Type} [DecidableEq κ]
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

theorem alist_mem_erase_of_mem {κ α : Type} [DecidableEq κ]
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

theorem alist_erase_eq_self {κ α : Type} [DecidableEq κ]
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

theorem list_erase_comm {α : Type} [DecidableEq α] (l : List α) {a b : α} (hNe : a ≠ b) :
    (l.erase a).erase b = (l.erase b).erase a := by
  induction l with
  | nil => rfl
  | cons hd tl ih =>
    by_cases hA : hd = a
    · subst hA
      simp [hNe]
    · by_cases hB : hd = b
      · subst hB
        simp [hA]
      · simp [hA, hB, ih]

theorem alist_erase_comm {κ α : Type} [DecidableEq κ] (l : AList κ α) {a b : κ} :
    AList.erase (AList.erase l a) b = AList.erase (AList.erase l b) a := by
  induction l with
  | nil => rfl
  | cons hd tl ih =>
    obtain ⟨k, v⟩ := hd
    by_cases hA : k = a <;> by_cases hB : k = b
    · subst hA; simp [AList.erase, hB]
    · subst hA; simp [AList.erase, hB, ih]
    · subst hB; simp [AList.erase, hA, ih]
    · simp [AList.erase, hA, hB, ih]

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
    (hBound : Own.OwnIdsBounded state.ownership) :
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
    (hBound : Own.OwnIdsBounded state.ownership) :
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
    (hBound : Own.OwnIdsBounded state.ownership) :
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
    (hBound : Own.OwnIdsBounded state.ownership)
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

/-! ### Real `Own.OwnIdsBounded` witnesses via concrete `CoreLanguage` + `Memory.InstructionStepWith` + `Memory.canEnd` + `Memory.Ends`

Both witnesses construct genuine `CoreLanguage` instances (satisfying `preservesResidentHandles`)
whose `operation` breaks `Own.OwnIdsBounded` and step directly through `Memory.InstructionStepWith`
into a state where `Memory.canEnd` and `Memory.Ends` misbehave:
1. `rogueMoved_breaks_linear_canEnd_and_ends`: an initialized linear virtual root passes
   `Memory.canEnd = true` and `Memory.Ends`, silently dropping a linear value.
2. `rogueLoan_blocks_dead_copy_canEnd_and_ends`: dual witness where a stale loan at
   `root.id ≥ nextPlace` makes `Memory.canEnd = false` and blocks `Memory.Ends` on a dead
   (uninitialized) `Copy` virtual register. -/
section OwnIdsBoundedWitnesses

def witnessProject : SourcePathSpan.Project :=
  SourcePathSpan.Project.load #[] (by simp [SourcePath.Project.Reference.Admitted])

def witnessProfile : Profile := ⟨.lcb, .x86_64Linux, 4, 4096⟩
def witnessFn : FnId := ⟨⟨⟨⟨"spike"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by decide⟩, ⟨"main"⟩⟩
def witnessLinDecl : DeclId := ⟨witnessFn.module, ⟨"Token"⟩⟩
abbrev witnessLinTy : EarlyTy := .nominal witnessLinDecl
abbrev witnessU8Ty : EarlyTy := .scalar (.int .u8)
abbrev witnessLowering : LoweringLanguage EarlyTy := sliceLoweringLanguage slice0

private def bogusMovedOwn : Own.State := {
  slots := [⟨⟨0⟩, 0, ⟨.unit, false, false⟩, .moved⟩]
  loans := []
  frames := []
  nextPlace := 0
  nextLoan := 0
  nextActivation := 0 }

private def bogusLoanOwn : Own.State := {
  slots := []
  loans := [⟨⟨0⟩, ⟨1⟩, [], .shared, none, [], 0, false, false⟩]
  frames := []
  nextPlace := 1
  nextLoan := 1
  nextActivation := 0 }

private abbrev rogueMovedLanguage : CoreLanguage :=
  { sliceLanguage slice0 with
    operation := fun _ op inputs output values _ addresses before result effects after =>
      op = .named ⟨"corruptMoved"⟩ ∧ inputs = [] ∧ output = witnessU8Ty ∧
      values = [] ∧ addresses = [] ∧ result = .scalar (.int .u8 0) ∧
      effects = [] ∧ after = { before with ownership := bogusMovedOwn }
    preservesResidentHandles := by
      intro _ _ _ _ _ _ _ before _ _ after h hwf
      obtain ⟨_, _, _, _, _, _, _, rfl⟩ := h
      exact ⟨hwf, Nat.le_refl _, fun _ _ hb hl => ⟨_, hb, hl, rfl, rfl, rfl, rfl⟩⟩ }

private abbrev rogueLoanLanguage : CoreLanguage :=
  { sliceLanguage slice0 with
    operation := fun _ op inputs output values _ addresses before result effects after =>
      op = .named ⟨"corruptLoan"⟩ ∧ inputs = [] ∧ output = witnessU8Ty ∧
      values = [] ∧ addresses = [] ∧ result = .scalar (.int .u8 0) ∧
      effects = [] ∧ after = { before with ownership := bogusLoanOwn }
    preservesResidentHandles := by
      intro _ _ _ _ _ _ _ before _ _ after h hwf
      obtain ⟨_, _, _, _, _, _, _, rfl⟩ := h
      exact ⟨hwf, Nat.le_refl _, fun _ _ hb hl => ⟨_, hb, hl, rfl, rfl, rfl, rfl⟩⟩ }

private def rogueWitnessMemory : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some witnessU8Ty⟩)]
  functions := [(witnessFn, [(⟨0⟩, witnessLinTy), (⟨1⟩, witnessU8Ty), (⟨2⟩, witnessU8Ty)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨witnessU8Ty, .literal ⟨[0]⟩⟩), []⟩]⟩)]
  layouts := [(witnessFn, [])]
  storage := [(witnessFn, [(⟨0⟩, .virtual), (⟨1⟩, .virtual), (⟨2⟩, .virtual)])]
  mutableLocals := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

/-- **Real Witness #1 (linear drop soundness breach through `Memory.InstructionStepWith` → `Memory.canEnd` → `Memory.Ends`)**:
On `rogueMovedLanguage` (a valid `CoreLanguage` satisfying `preservesResidentHandles`),
starting from a state `q0` satisfying `Own.OwnIdsBounded q0.ownership` with initialized
linear virtual root `x = ⟨0⟩`:
1. Before the operation, `canEnd q0 x = false` and `¬ ∃ qNext, Ends q0 x qNext`.
2. Executing `.op` via `Memory.InstructionStepWith` transitions `q0 → q1` where `x` is still
   initialized, linear (`isCopy = false`), unaddressed, and `¬ Own.OwnIdsBounded q1.ownership`.
3. At `q1`, **`Memory.canEnd q1 x = true`** AND **`∃ q2, Memory.Ends q1 x q2`** — silently
   dropping an initialized linear root! -/
theorem rogueMoved_breaks_linear_canEnd_and_ends :
    let mem := rogueWitnessMemory
    let q0 : MemoryRegisters rogueMovedLanguage witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨0⟩, .other witnessLinDecl)], [], [⟨0⟩, ⟨1⟩], [⟨0⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let corruptOp : MemoryInst witnessLowering :=
      .op (opcode := .named ⟨"corruptMoved"⟩) (types := []) (ty := witnessU8Ty)
        ⟨⟨⟨1⟩, []⟩, .virtual⟩ () .nil [] []
    Own.OwnIdsBounded q0.ownership ∧
    mem.canEnd (language := rogueMovedLanguage) q0 ⟨0⟩ = false ∧
    (∀ qEnd, ¬ mem.Ends (language := rogueMovedLanguage) q0 ⟨0⟩ qEnd) ∧
    ∃ q1,
      mem.InstructionStepWith (language := rogueMovedLanguage) q0 q1 false false corruptOp false ∧
      ⟨0⟩ ∈ q1.initialized ∧
      rogueMovedLanguage.operands.isCopy witnessLinTy = false ∧
      AList.lookup q1.addressIds ⟨0⟩ = none ∧
      ¬ Own.OwnIdsBounded q1.ownership ∧
      mem.canEnd (language := rogueMovedLanguage) q1 ⟨0⟩ = true ∧
      ∃ q2, mem.Ends (language := rogueMovedLanguage) q1 ⟨0⟩ q2 := by
  let mem := rogueWitnessMemory
  let q0 : MemoryRegisters rogueMovedLanguage witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨0⟩, .other witnessLinDecl)], [], [⟨0⟩, ⟨1⟩], [⟨0⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let corruptOp : MemoryInst witnessLowering :=
    .op (opcode := .named ⟨"corruptMoved"⟩) (types := []) (ty := witnessU8Ty)
      ⟨⟨⟨1⟩, []⟩, .virtual⟩ () .nil [] []
  let changed : OperationStore rogueMovedLanguage.operands.Val :=
    { Memory.operationStore q0 false with ownership := bogusMovedOwn }
  let afterOp : MemoryRegisters rogueMovedLanguage witnessProfile :=
    { q0 with ownership := bogusMovedOwn }
  let stored : MemoryRegisters rogueMovedLanguage witnessProfile :=
    { afterOp with
      initialized := [⟨1⟩, ⟨0⟩]
      virtualValues := [(⟨1⟩, .scalar (.int .u8 0)), (⟨0⟩, .other witnessLinDecl)] }
  let q1 : MemoryRegisters rogueMovedLanguage witnessProfile := stored.advance
  let q2 : MemoryRegisters rogueMovedLanguage witnessProfile :=
    { q1 with
      live := [⟨1⟩]
      initialized := [⟨1⟩]
      virtualValues := [(⟨1⟩, .scalar (.int .u8 0))] }
  have hApplyEq : Memory.applyOperation q0 false changed = afterOp := by
    with_unfolding_all rfl
  have hCanBefore : mem.canEnd (language := rogueMovedLanguage) q0 ⟨0⟩ = false := by
    with_unfolding_all decide
  have hCanAfter : mem.canEnd (language := rogueMovedLanguage) q1 ⟨0⟩ = true := by
    with_unfolding_all decide
  refine ⟨Own.OwnIdsBounded.empty, hCanBefore, fun _ hEnds => ?_, q1, ?_, ?_, rfl, rfl, ?_, hCanAfter, q2, ?_⟩
  · have hc := hEnds.1.2
    rw [hCanBefore] at hc
    cases hc
  · refine ⟨[], q0, [], .scalar (.int .u8 0), [], changed, stored,
      rfl, rfl, rfl, ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, ?_⟩
    · simp only [Bool.false_or, Bool.false_eq_true, ↓reduceIte]
      change mem.Writes (language := rogueMovedLanguage) (Memory.applyOperation q0 false changed)
        ⟨⟨⟨1⟩, []⟩, .virtual⟩ (.scalar (.int .u8 0)) stored
      rw [hApplyEq]
      refine ⟨⟨by with_unfolding_all decide, fun _ => rfl⟩,
        (fun h => by cases h), ?_, ?_⟩
      · with_unfolding_all rfl
      · refine ⟨?_, fun h => by cases h⟩
        with_unfolding_all rfl
    · with_unfolding_all rfl
  · exact List.mem_cons_of_mem _ List.mem_cons_self
  · intro hBound
    exact Nat.not_lt_zero _ (hBound.1 ⟨⟨0⟩, 0, ⟨.unit, false, false⟩, .moved⟩ List.mem_cons_self)
  · refine ⟨⟨List.mem_cons_self, hCanAfter⟩, Or.inl ⟨by with_unfolding_all rfl, ?_⟩⟩
    with_unfolding_all rfl

private def rogueLoanMemory : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some witnessU8Ty⟩)]
  functions := [(witnessFn, [(⟨0⟩, witnessLinTy), (⟨1⟩, witnessU8Ty), (⟨2⟩, witnessU8Ty)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨witnessU8Ty, .literal ⟨[0]⟩⟩), []⟩]⟩)]
  layouts := [(witnessFn, [(⟨1⟩, ⟨0, 1, .nil⟩)])]
  storage := [(witnessFn, [(⟨0⟩, .virtual), (⟨1⟩, .materialized), (⟨2⟩, .virtual)])]
  mutableLocals := [(witnessFn, [⟨1⟩])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

/-- **Real Witness #2 (dual case: stale loan blocks ending a dead `Copy` register through `Memory.InstructionStepWith` → `Memory.canEnd` → `Memory.Ends`)**:
On `rogueLoanLanguage` (a valid `CoreLanguage` satisfying `preservesResidentHandles`),
starting from `q0` with a dead (uninitialized) `Copy` virtual root `r = ⟨2⟩` (`u8`) and an
addressed materialized destination `⟨1⟩` at provenance `⟨0⟩` (`nextAddressId = 1`):
1. Before the operation, `canEnd q0 r = true` and `∃ qEnd, Ends q0 r qEnd`.
2. Executing `.op` via `Memory.InstructionStepWith` succeeds (writing addressed `⟨1⟩` at `⟨0⟩`)
   and plants an out-of-bounds loan at `root = ⟨1⟩` with `nextPlace = 1`
   (`¬ Own.OwnIdsBounded q1.ownership`).
3. At `q1`, `Memory.ownerView` for unaddressed `r = ⟨2⟩` synthesizes `max 1 1 = 1`, hitting
   the stale loan, so **`Memory.canEnd q1 r = false`** AND **`∀ q2, ¬ Memory.Ends q1 r q2`** —
   blocking cleanup of a dead `Copy` register (and stalling `Return` / `EndLocals`)! -/
theorem rogueLoan_blocks_dead_copy_canEnd_and_ends :
    let mem := rogueLoanMemory
    let q0 : MemoryRegisters rogueLoanLanguage witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0, [], [], [⟨2⟩, ⟨1⟩], [], [], [(⟨1⟩, ⟨0⟩)], []⟩,
        Mem.Memory.empty, [], [], {}, 1, false⟩
    let corruptOp : MemoryInst witnessLowering :=
      .op (opcode := .named ⟨"corruptLoan"⟩) (types := []) (ty := witnessU8Ty)
        ⟨⟨⟨1⟩, []⟩, .materialized⟩ () .nil [] []
    Own.OwnIdsBounded q0.ownership ∧
    mem.canEnd (language := rogueLoanLanguage) q0 ⟨2⟩ = true ∧
    (∃ qEnd, mem.Ends (language := rogueLoanLanguage) q0 ⟨2⟩ qEnd) ∧
    ∃ q1,
      mem.InstructionStepWith (language := rogueLoanLanguage) q0 q1 false false corruptOp false ∧
      ⟨2⟩ ∈ q1.live ∧
      ⟨2⟩ ∉ q1.initialized ∧
      rogueLoanLanguage.operands.isCopy witnessU8Ty = true ∧
      AList.lookup q1.addressIds ⟨2⟩ = none ∧
      ¬ Own.OwnIdsBounded q1.ownership ∧
      mem.canEnd (language := rogueLoanLanguage) q1 ⟨2⟩ = false ∧
      (∀ q2, ¬ mem.Ends (language := rogueLoanLanguage) q1 ⟨2⟩ q2) := by
  let mem := rogueLoanMemory
  let q0 : MemoryRegisters rogueLoanLanguage witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0, [], [], [⟨2⟩, ⟨1⟩], [], [], [(⟨1⟩, ⟨0⟩)], []⟩,
      Mem.Memory.empty, [], [], {}, 1, false⟩
  let corruptOp : MemoryInst witnessLowering :=
    .op (opcode := .named ⟨"corruptLoan"⟩) (types := []) (ty := witnessU8Ty)
      ⟨⟨⟨1⟩, []⟩, .materialized⟩ () .nil [] []
  let changed : OperationStore rogueLoanLanguage.operands.Val :=
    { Memory.operationStore q0 false with ownership := bogusLoanOwn }
  let afterOp : MemoryRegisters rogueLoanLanguage witnessProfile :=
    { q0 with ownership := bogusLoanOwn }
  let stored : MemoryRegisters rogueLoanLanguage witnessProfile :=
    { afterOp with
      initialized := [⟨1⟩]
      zeroValues := [(⟨1⟩, .scalar (.int .u8 0))] }
  let q1 : MemoryRegisters rogueLoanLanguage witnessProfile := stored.advance
  let q0End : MemoryRegisters rogueLoanLanguage witnessProfile :=
    { q0 with live := [⟨1⟩] }
  have hApplyEq : Memory.applyOperation q0 false changed = afterOp := by
    with_unfolding_all rfl
  have hCanBefore : mem.canEnd (language := rogueLoanLanguage) q0 ⟨2⟩ = true := by
    with_unfolding_all decide
  have hCanAfter : mem.canEnd (language := rogueLoanLanguage) q1 ⟨2⟩ = false := by
    with_unfolding_all decide
  refine ⟨Own.OwnIdsBounded.empty, hCanBefore, ⟨q0End, ?_⟩, q1, ?_, List.mem_cons_self, ?_, rfl, rfl, ?_, hCanAfter, ?_⟩
  · refine ⟨⟨List.mem_cons_self, hCanBefore⟩, Or.inl ⟨by with_unfolding_all rfl, ?_⟩⟩
    with_unfolding_all rfl
  · refine ⟨[], q0, [], .scalar (.int .u8 0), [], changed, stored,
      rfl, rfl, rfl, ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, ?_⟩
    · simp only [Bool.false_or, Bool.false_eq_true, ↓reduceIte]
      change mem.Writes (language := rogueLoanLanguage) (Memory.applyOperation q0 false changed)
        ⟨⟨⟨1⟩, []⟩, .materialized⟩ (.scalar (.int .u8 0)) stored
      rw [hApplyEq]
      refine ⟨⟨by with_unfolding_all decide, fun _ => rfl⟩,
        (fun _ => ⟨⟨0, 1, .nil⟩, by with_unfolding_all rfl, by decide⟩), ?_, ?_⟩
      · with_unfolding_all rfl
      · refine ⟨?_, fun _ => Or.inl ?_⟩
        · with_unfolding_all rfl
        · with_unfolding_all rfl
    · with_unfolding_all rfl
  · exact by decide
  · intro hBound
    exact Nat.lt_irrefl 1 (hBound.2 ⟨⟨0⟩, ⟨1⟩, [], .shared, none, [], 0, false, false⟩ List.mem_cons_self)
  · intro _ hEnds
    have hc := hEnds.1.2
    rw [hCanAfter] at hc
    cases hc

end OwnIdsBoundedWitnesses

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

theorem readValue_frame_effects_inst {memory : Memory lang profile}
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

/-- `Memory.readValue` never adds roots to `initialized` and never modifies `live`,
`bytes`, `materialized`, `addressIds`, `nextAddressId`, or `callers`. -/
theorem readValue_initialized_subset {memory : Memory lang profile}
    {state next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {read : MemoryRead _ lang.literal ty}
    {val : language.operands.Val}
    (h : memory.readValue state read = some (val, next)) :
    (∀ x, x ∈ next.initialized → x ∈ state.initialized) ∧
    next.live = state.live ∧ next.bytes = state.bytes ∧
    next.materialized = state.materialized ∧ next.addressIds = state.addressIds ∧
    next.nextAddressId = state.nextAddressId ∧ next.callers = state.callers := by
  cases read with
  | literal lit =>
    simp only [Memory.readValue] at h
    obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp h
    cases eq
    exact ⟨fun _ hx => hx, rfl, rfl, rfl, rfl, rfl, rfl⟩
  | copy place =>
    obtain rfl := ((Memory.copyRead_iff ..).mp h).2.2.2
    exact ⟨fun _ hx => hx, rfl, rfl, rfl, rfl, rfl, rfl⟩
  | move place =>
    simp only [Memory.readValue, bind, Option.bind] at h
    cases ho : Own.move (memory.ownerView state place.logical.root ty .owned).1
        (memory.ownerView state place.logical.root ty .owned).2 <;>
      cases hv : memory.loadValue state place <;>
      simp only [ho, hv] at h <;> try contradiction
    split at h <;> obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj h)
    · exact ⟨fun _ hx => hx, rfl, rfl, rfl, rfl, rfl, rfl⟩
    · exact ⟨fun _ hx => List.mem_of_mem_erase hx, rfl, rfl, rfl, rfl, rfl, rfl⟩

theorem readOperands_initialized_subset {memory : Memory lang profile}
    {xs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s0 s1 : MemoryRegisters language profile} {vs : List language.operands.Val}
    (h : memory.readOperands xs s0 = some (vs, s1)) :
    (∀ x, x ∈ s1.initialized → x ∈ s0.initialized) ∧ s1.live = s0.live := by
  induction xs generalizing s0 vs with
  | nil =>
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨_, rfl⟩ := h
    exact ⟨fun _ hx => hx, rfl⟩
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
        obtain ⟨_, sEnd⟩ := p2
        simp only [ht, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨_, rfl⟩ := h
        have h1 := readValue_initialized_subset hr
        have h2 := ih ht
        exact ⟨fun x hx => h1.1 x (h2.1 x hx), h2.2.trans h1.2.1⟩

theorem readArgs_initialized_subset {memory : Memory lang profile}
    {tys : List language.operands.Ty}
    {args : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {s0 s1 : MemoryRegisters language profile} {vs : List language.operands.Val}
    (h : memory.readArgs args s0 = some (vs, s1)) :
    (∀ x, x ∈ s1.initialized → x ∈ s0.initialized) ∧ s1.live = s0.live := by
  induction args generalizing s0 vs with
  | nil =>
    simp only [Memory.readArgs, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨_, rfl⟩ := h
    exact ⟨fun _ hx => hx, rfl⟩
  | cons a rest ih =>
    simp only [Memory.readArgs, bind, Option.bind] at h
    cases hr : memory.readValue s0 a with
    | none => simp [hr] at h
    | some p =>
      obtain ⟨_, s'⟩ := p
      simp only [hr] at h
      cases ht : memory.readArgs rest s' with
      | none => simp [ht] at h
      | some p2 =>
        obtain ⟨_, sEnd⟩ := p2
        simp only [ht, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨_, rfl⟩ := h
        have h1 := readValue_initialized_subset hr
        have h2 := ih ht
        exact ⟨fun x hx => h1.1 x (h2.1 x hx), h2.2.trans h1.2.1⟩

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
with register namespace offset `base` (matching `BIR.registerView`).
Note: `memMatRootsBelowBase` and `memMatClassBelowBase` are restricted to materialized roots
(matching `BIR.registerView`, where `base` bounds materialized locals and `Memory` virtual
roots may have arbitrary ids). -/
structure FrameCompat (mem : Memory lang profile) (rv : SpikeRegView lang profile)
    (fn : FnId) (base : Nat) : Prop where
  declsEq : rv.metaView.declarations = mem.declarations
  memMatRootsBelowBase : ∀ p ty, mem.classAt fn p = some .materialized →
    mem.rootType fn p = some ty → p.id < base
  memMatClassBelowBase : ∀ p, mem.classAt fn p = some .materialized → p.id < base
  matRootType : ∀ p, mem.classAt fn p = some .materialized →
    rv.metaView.rootType fn p = mem.rootType fn p
  matClass : ∀ p, mem.classAt fn p = some .materialized →
    rv.metaView.classAt fn p = some .materialized
  matLayout : ∀ p, mem.classAt fn p = some .materialized →
    rv.metaView.layoutAt fn p = mem.layoutAt fn p
  matMutable : ∀ p, mem.classAt fn p = some .materialized →
    (((AList.lookup rv.metaView.mutableLocals fn).getD []).contains p =
      ((AList.lookup mem.mutableLocals fn).getD []).contains p)
  virtNoLayout : ∀ p, mem.classAt fn p = some .virtual → mem.layoutAt fn p = none
  regVirtual : ∀ v ty, rv.metaView.rootType fn ⟨base + v⟩ = some ty →
    rv.metaView.classAt fn ⟨base + v⟩ = some .virtual ∧
    rv.metaView.layoutAt fn ⟨base + v⟩ = none ∧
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
  /-- Every backing handle names a materialized root (needed to transfer the allocation
  checkpoint, which reads layouts of the handle keys, between the two frames). -/
  matKeysMat : ∀ e ∈ q.materialized, mem.classAt q.frame e.1 = some .materialized
  initNodupMem : q.initialized.Nodup
  initNodupReg : q'.initialized.Nodup
  ownBounded : Own.OwnIdsBounded q.ownership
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

/-! ### Item 8: the owner map is determined by `rho`

`StateRel` forces `ownerOf` to be the inverse of `rho` on initialized linear virtual roots.
So `rho` is injective there, and any two owner maps that satisfy `StateRel` with the same
`rho` agree on every initialized linear register that is not a pending load. Ownership
transfer on a zero-instruction linear move is therefore the `rho` update itself; the
`OwnerMap` component adds no information. -/

theorem StateRel.rho_linear_injective {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho ownerOf pending q q')
    {x z : PlaceId} {tx tz : language.operands.Ty}
    {vx : SSAValue language.operands.Ty tx} {vz : SSAValue language.operands.Ty tz}
    (hxCls : mem.classAt q.frame x = some .virtual) (hzCls : mem.classAt q.frame z = some .virtual)
    (hxTy : mem.rootType q.frame x = some tx) (hzTy : mem.rootType q.frame z = some tz)
    (hxLin : language.operands.isCopy tx = false) (hzLin : language.operands.isCopy tz = false)
    (hxInit : x ∈ q.initialized) (hzInit : z ∈ q.initialized)
    (hxRho : rho x = some ⟨tx, .value vx⟩) (hzRho : rho z = some ⟨tz, .value vz⟩)
    (hSame : vx.id = vz.id) : x = z := by
  have h1 := hRel.linearRhoOwner x tx vx hxCls hxTy hxLin hxInit hxRho
  have h2 := hRel.linearRhoOwner z tz vz hzCls hzTy hzLin hzInit hzRho
  rw [hSame, h2] at h1
  exact (Option.some.inj h1).symm

theorem StateRel.ownerOf_determined {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {own1 own2 : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (h1 : StateRel mem rv base rho own1 pending q q')
    (h2 : StateRel mem rv base rho own2 pending q q')
    {v : Nat} {ty : language.operands.Ty}
    (hTy : rv.metaView.rootType q'.frame ⟨base + v⟩ = some ty)
    (hLin : language.operands.isCopy ty = false)
    (hInit : (⟨base + v⟩ : PlaceId) ∈ q'.initialized)
    (hNotPending : ∀ val, (⟨ty, ⟨v⟩, val⟩ : Sigma fun ty => SSAValue _ ty × _) ∉ pending) :
    own1 v = own2 v := by
  rcases h1.linearOwned v ty hTy hLin hInit with ⟨val, hPend⟩ | ⟨x, hOwn, hCls, hXTy, hXInit, hRho⟩
  · exact absurd hPend (hNotPending val)
  · rw [hOwn, h2.linearRhoOwner x ty ⟨v⟩ hCls hXTy hLin hXInit hRho]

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
boundary origins (for 0-instruction virtual renames / virtual lifetime erasures).
Includes BOTH zero-instruction `bindVirtual`/`assignVirtual` (source-only stutter) AND
explicit `bindVirtualExplicit`/`assignVirtualExplicit` (emitting `.located orig (.bind v sSrc)`,
required for linear moves escaping loop headers under Item 8). -/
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
  | bindVirtualExplicit {ty : language.operands.Ty}
      {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
      {orig : Origin} {x : PlaceId} {v : SSAValue language.operands.Ty ty}
      {mSrc : MemoryRead language.operands.Ty lang.literal ty}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sSrc : SSARead language.operands.Ty lang.literal ty} :
      ReadRenames fn blk instIdx 0 rho0 own0 mSrc loads sSrc rho1 own1 →
      DefNonInterfering rho1 own1 x v.id →
      InstRenames fn blk instIdx rho0 own0
        ⟨orig, .bind ⟨⟨x, []⟩, .virtual⟩ mSrc⟩
        (loads ++ [.located orig (.bind v sSrc)]) []
        (updateRho rho1 x (some ⟨ty, .value v⟩))
        (updateOwner own1 v.id (some x))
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
  | assignVirtualExplicit {ty : language.operands.Ty}
      {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
      {orig : Origin} {x : PlaceId} {v : SSAValue language.operands.Ty ty}
      {mSrc : MemoryRead language.operands.Ty lang.literal ty}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sSrc : SSARead language.operands.Ty lang.literal ty} :
      ReadRenames fn blk instIdx 0 rho0 own0 mSrc loads sSrc rho1 own1 →
      DefNonInterfering rho1 own1 x v.id →
      InstRenames fn blk instIdx rho0 own0
        ⟨orig, .assign ⟨⟨x, []⟩, .virtual⟩ mSrc⟩
        (loads ++ [.located orig (.bind v sSrc)]) []
        (updateRho rho1 x (some ⟨ty, .value v⟩))
        (updateOwner own1 v.id (some x))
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

/-- Convenience helper: `StateRel` is invariant under changing `block`/`instruction` (which
are tracked externally by the CFG correspondence, not inside `StateRel`). -/
theorem StateRel.with_pc {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho ownerOf pending q q')
    (b₁ : BlockId) (pc₁ : Nat) (b₂ : BlockId) (pc₂ : Nat) :
    StateRel mem rv base rho ownerOf pending
      { q with block := b₁, instruction := pc₁ }
      { q' with block := b₂, instruction := pc₂ } :=
  { frameEq := hRel.frameEq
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
    matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
    initNodupMem := hRel.initNodupMem
    initNodupReg := hRel.initNodupReg
    ownBounded := hRel.ownBounded
    noVirtAddrMem := hRel.noVirtAddrMem
    noVirtAddrReg := hRel.noVirtAddrReg
    noVirtMovedMem := hRel.noVirtMovedMem
    noVirtMovedReg := hRel.noVirtMovedReg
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

theorem StateRel.advance_both {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho ownerOf pending q q') :
    StateRel mem rv base rho ownerOf pending q.advance q'.advance :=
  hRel.with_pc q.block (q.instruction + 1) q'.block (q'.instruction + 1)

theorem StateRel.advance_mem {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho ownerOf pending q q') :
    StateRel mem rv base rho ownerOf pending q.advance q' :=
  hRel.with_pc q.block (q.instruction + 1) q'.block q'.instruction

theorem StateRel.append_effects {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho ownerOf pending q q')
    (eff : List language.operands.Event) :
    StateRel mem rv base rho ownerOf pending
      { q with effects := q.effects ++ eff }
      { q' with effects := q'.effects ++ eff } :=
  { frameEq := hRel.frameEq
    bytesEq := hRel.bytesEq
    zeroValuesEq := hRel.zeroValuesEq
    materializedEq := hRel.materializedEq
    addressIdsEq := hRel.addressIdsEq
    nextAddressIdEq := hRel.nextAddressIdEq
    ownershipEq := hRel.ownershipEq
    movedFieldsEq := hRel.movedFieldsEq
    effectsEq := by simp [hRel.effectsEq]
    exhaustedEq := hRel.exhaustedEq
    callersAddressedEq := hRel.callersAddressedEq
    matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
    initNodupMem := hRel.initNodupMem
    initNodupReg := hRel.initNodupReg
    ownBounded := hRel.ownBounded
    noVirtAddrMem := hRel.noVirtAddrMem
    noVirtAddrReg := hRel.noVirtAddrReg
    noVirtMovedMem := hRel.noVirtMovedMem
    noVirtMovedReg := hRel.noVirtMovedReg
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

/-- Extract the materialized `MemoryRead` sequence corresponding to a synthetic `.load`
prefix emitted by `ReadRenames` / `ArgsRename`. -/
def extractLoadPreOps :
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    List (Sigma (MemoryRead language.operands.Ty lang.literal))
  | [] => []
  | .synthetic _ (.load mode _ p) :: rest =>
      ⟨_, mode.toMemoryRead ⟨p, .materialized⟩⟩ :: extractLoadPreOps rest
  | _ :: rest => extractLoadPreOps rest

theorem extractLoadPreOps_append
    (xs ys : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))) :
    extractLoadPreOps (language := language) (lang := lang) (xs ++ ys) =
      extractLoadPreOps xs ++ extractLoadPreOps ys := by
  induction xs with
  | nil => rfl
  | cons a rest ih =>
    cases a with
    | located _ _ => exact ih
    | synthetic _ s =>
      cases s with
      | transfer _ _ => exact ih
      | load mode v p =>
        simp only [List.cons_append, extractLoadPreOps, ih]

/-- Structural correspondence between a synthetic `.load` prefix and the `pending` list
populated in `R` after executing that prefix. -/
def PendingMatchesLoads :
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    Pending language.operands.Ty language.operands.Val → Prop
  | [], [] => True
  | .synthetic _ (.load (ty := ty) _ v _) :: lRest, ⟨ty', v', _⟩ :: pRest =>
      ∃ h : ty' = ty, h ▸ v' = v ∧ PendingMatchesLoads lRest pRest
  | _, _ => False

theorem PendingMatchesLoads.append
    {l₁ l₂ : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {p₁ p₂ : Pending language.operands.Ty language.operands.Val}
    (h₁ : PendingMatchesLoads l₁ p₁) (h₂ : PendingMatchesLoads l₂ p₂) :
    PendingMatchesLoads (l₁ ++ l₂) (p₁ ++ p₂) := by
  induction l₁ generalizing p₁ with
  | nil =>
    cases p₁ with
    | nil => exact h₂
    | cons _ _ => cases h₁
  | cons a rest ih =>
    cases a with
    | located _ _ => cases p₁ <;> cases h₁
    | synthetic _ s =>
      cases s with
      | transfer _ _ => cases p₁ <;> cases h₁
      | load mode v p =>
        cases p₁ with
        | nil => cases h₁
        | cons e pRest =>
          obtain ⟨rfl, rfl, hRest⟩ := h₁
          exact ⟨rfl, rfl, ih hRest⟩

theorem PendingMatchesLoads.split_append
    {l₁ l₂ : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {p : Pending language.operands.Ty language.operands.Val}
    (h : PendingMatchesLoads (l₁ ++ l₂) p) :
    ∃ p₁ p₂, p = p₁ ++ p₂ ∧ PendingMatchesLoads l₁ p₁ ∧ PendingMatchesLoads l₂ p₂ := by
  induction l₁ generalizing p with
  | nil => exact ⟨[], p, rfl, trivial, h⟩
  | cons a rest ih =>
    cases a with
    | located _ _ => cases p <;> cases h
    | synthetic _ s =>
      cases s with
      | transfer _ _ => cases p <;> cases h
      | load mode v pSrc =>
        cases p with
        | nil => cases h
        | cons e pRest =>
          obtain ⟨rfl, rfl, hRest⟩ := h
          obtain ⟨p₁, p₂, rfl, hp₁, hp₂⟩ := ih hRest
          exact ⟨e :: p₁, p₂, rfl, ⟨rfl, rfl, hp₁⟩, hp₂⟩

/-- Inversion of a non-exhausting `WriteParams` on a nonempty parameter list. -/
theorem WriteParams.cons_inv {memory : Memory lang profile}
    {ty : language.operands.Ty} {place : MemoryPlace language.operands.Ty ty}
    {params : List (Sigma (MemoryPlace language.operands.Ty))}
    {value : language.operands.Val} {values : List language.operands.Val}
    {state next : MemoryRegisters language profile} {ceiling : Nat}
    (h : memory.WriteParams (⟨ty, place⟩ :: params) (value :: values) state next false ceiling) :
    ∃ started stored,
      (if state.live.contains place.logical.root then started = state
        else memory.Begins state place.logical.root started ceiling) ∧
      memory.Writes started place value stored ceiling ∧
      memory.WriteParams params values stored next false ceiling := by
  cases h with
  | cons hBeg hWr hRest => exact ⟨_, _, hBeg, hWr, hRest⟩

theorem readOperands_append {memory : Memory lang profile}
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

theorem readOperands_frame {memory : Memory lang profile}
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

theorem commitOwner_idsBounded {state : MemoryRegisters language profile}
    {root : PlaceId} {owners : Own.State}
    (hBound : Own.OwnIdsBounded state.ownership) :
    Own.OwnIdsBounded (match AList.lookup state.addressIds root with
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

theorem initializedAt_of_no_moved {state : MemoryRegisters language profile}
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

theorem initializedAt_false_of_not_mem {state : MemoryRegisters language profile}
    {root : PlaceId} {path : List FieldId} (hNot : root ∉ state.initialized) :
    Memory.initializedAt state root path = false := by
  unfold Memory.initializedAt
  have hCont : state.initialized.contains root = false := by
    cases hc : state.initialized.contains root
    · rfl
    · exact absurd (List.contains_iff_mem.mp hc) hNot
  rw [hCont]
  rfl

theorem validPlace_mat_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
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

theorem loadValue_mat_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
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

theorem ownerView_mat_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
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
            have hLt := hCompat.memMatClassBelowBase p.root hMat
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
            matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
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
            matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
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
                have hLt := hCompat.memMatClassBelowBase p.root hMat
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

theorem begins_virtual_reg {memory : Memory lang profile}
    {state started : MemoryRegisters language profile}
    {r : PlaceId} {ceiling : Nat}
    (hVirt : memory.classAt state.frame r = some .virtual)
    (hBeg : memory.Begins state r started ceiling) :
    r ∉ state.live ∧ started = { state with live := r :: state.live } := by
  obtain ⟨hFresh, ⟨_, rfl⟩ | ⟨hMat, _⟩⟩ := hBeg
  · exact ⟨hFresh, rfl⟩
  · rw [hVirt] at hMat; cases hMat

theorem writeValue_virtual_reg_step {memory : Memory lang profile}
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
theorem paramOutcome_single_virtual_reg {rv : SpikeRegView lang profile}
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
    have hLt := hCompatMid'.memMatClassBelowBase p hp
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
        matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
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

theorem virtual_loadValue_eq {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {ty : language.operands.Ty} {r : PlaceId}
    (hCls : memory.classAt state.frame r = some .virtual)
    (hTy : memory.rootType state.frame r = some ty)
    (hLive : r ∈ state.live) (hInit : r ∈ state.initialized)
    (hNoMoved : ∀ path, (r, path) ∉ state.movedFields)
    (ceiling : Nat := profile.memoryTarget.addressCeiling) :
    memory.loadValue state (ty := ty) ⟨⟨r, []⟩, .virtual⟩ ceiling =
      AList.lookup state.virtualValues r := by
  letI := language.typeDecidableEq
  have hValid : memory.validPlace state (ty := ty) ⟨⟨r, []⟩, .virtual⟩ = true := by
    unfold Memory.validPlace
    exact decide_eq_true ⟨hCls, by simp [hTy, bind, Option.bind]⟩
  unfold Memory.loadValue Memory.loadBacking
  rw [initializedAt_of_no_moved hInit hNoMoved, hValid, List.contains_iff_mem.mpr hLive]
  simp

theorem unaddressed_ownerAccess_shared {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {root : PlaceId} {ty : language.operands.Ty}
    (hNoAddr : AList.lookup state.addressIds root = none)
    (hBound : Own.OwnIdsBounded state.ownership) :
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

theorem unaddressed_own_move_some {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {root : PlaceId} {ty : language.operands.Ty}
    (hLin : language.operands.isCopy ty = false)
    (hNoAddr : AList.lookup state.addressIds root = none)
    (hBound : Own.OwnIdsBounded state.ownership) :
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

theorem unaddressed_own_reinitialize_some {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {root : PlaceId} {ty : language.operands.Ty} {status : Own.Status}
    (hNoAddr : AList.lookup state.addressIds root = none)
    (hBound : Own.OwnIdsBounded state.ownership)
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

/-- Virtual/literal `readValue` simulation for **arbitrary** `pending` (covering literal,
virtual `.copy`, and virtual `.move` reads, even while synthetic pre-loads sit in `pending`). -/
theorem readValue_virtual_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' afterRead' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho ownerOf pending q q')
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
      StateRel mem rv base rho1 own1 pending afterRead afterRead' ∧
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
          matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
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
          pendingAgree := hRel.pendingAgree
          pendingNodup := hRel.pendingNodup
          pendingDisjointRho := fun e he z sr hZ => by
            by_cases hEq : z = x
            · subst hEq; simp [updateRho] at hZ
            · simp only [updateRho, hEq, ↓reduceIte] at hZ
              exact hRel.pendingDisjointRho e he z sr hZ
          linearOwned := fun w wTy hwTy hwLin hwInit => by
            rcases hRel.linearOwned w wTy hwTy hwLin hwInit with hPend | ⟨y, hOwnY, hYCls, hYTy, hYInit, hYRho⟩
            · exact Or.inl hPend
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
            have hLt := hCompat.memMatClassBelowBase p hp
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
            matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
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
            pendingAgree := fun e he => by
              obtain ⟨h1, h2, h3, h4⟩ := hRel.pendingAgree e he
              have hIdNe : v.id ≠ e.2.1.id := hRel.pendingDisjointRho e he x ⟨ty, .value v⟩ hRho
              have hPlaceNe : (⟨base + e.2.1.id⟩ : PlaceId) ≠ r := by
                intro hEq; exact hIdNe (Nat.add_left_cancel (PlaceId.mk.inj hEq)).symm
              refine ⟨h1, h2, (List.mem_erase_of_ne hPlaceNe).mpr h3, ?_⟩
              rw [alist_lookup_erase_ne hPlaceNe.symm]
              exact h4
            pendingNodup := hRel.pendingNodup
            pendingDisjointRho := fun e he z sr hZ => by
              by_cases hEq : z = x
              · subst hEq; simp [updateRho] at hZ
              · simp only [updateRho, hEq, ↓reduceIte] at hZ
                exact hRel.pendingDisjointRho e he z sr hZ
            linearOwned := fun w wTy hwTy hwLin hwInit => by
              have hWNeV : w ≠ v.id := by
                intro hEq; subst hEq
                exact List.Nodup.not_mem_erase hRel.initNodupReg hwInit
              have hPlaceNe : (⟨base + w⟩ : PlaceId) ≠ r := by
                intro hEq; exact hWNeV (Nat.add_left_cancel (PlaceId.mk.inj hEq))
              have hwInit0 := (List.mem_erase_of_ne hPlaceNe).mp hwInit
              rcases hRel.linearOwned w wTy hwTy hwLin hwInit0 with hPend | ⟨y, hOwnY, hYCls, hYTy, hYInit, hYRho⟩
              · exact Or.inl hPend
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

/-- Consume a pending pre-loaded register `⟨ty, v, val⟩` from anywhere in
`pending = pendL ++ ⟨ty, v, val⟩ :: pendR`, preserving `StateRel` with `pendL ++ pendR`
and returning the exact pre-loaded value `val`. Covers both `Copy` (`.copy`) and linear
(`.move`, erasing `⟨base + v.id⟩` from `q'.initialized`) registers. -/
theorem readValue_pending_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pendL pendR : Pending language.operands.Ty language.operands.Val}
    {q q' afterRead' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {v : SSAValue language.operands.Ty ty}
    {val val' : language.operands.Val}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho ownerOf (pendL ++ ⟨ty, v, val⟩ :: pendR) q q')
    (hRead' : rv.metaView.readValue q' (BIR.registerRead base (.value v)) = some (val', afterRead')) :
    val' = val ∧
    StateRel mem rv base rho ownerOf (pendL ++ pendR) q afterRead' ∧
    afterRead'.frame = q'.frame ∧ afterRead'.effects = q'.effects ∧
    afterRead'.instruction = q'.instruction := by
  have hInPend : (⟨ty, v, val⟩ : Sigma fun t => SSAValue _ t × _) ∈ pendL ++ ⟨ty, v, val⟩ :: pendR :=
    List.mem_append_right pendL List.mem_cons_self
  obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hRel.pendingAgree _ hInPend
  let r : PlaceId := ⟨base + v.id⟩
  have hRVirt : rv.metaView.classAt q'.frame r = some .virtual :=
    hRel.frameEq ▸ (hCompat.regVirtual v.id ty (hRel.frameEq ▸ hRTy)).1
  have hNodupSplit :
      ((pendL ++ pendR).map fun e => e.2.1.id).Nodup ∧
      ∀ e ∈ pendL ++ pendR, e.2.1.id ≠ v.id := by
    have hnd := hRel.pendingNodup
    rw [List.map_append, List.map_cons, List.nodup_append] at hnd
    obtain ⟨hndL, hndCons, hDisj⟩ := hnd
    rw [List.nodup_cons] at hndCons
    obtain ⟨hNotInR, hndR⟩ := hndCons
    refine ⟨?_, ?_⟩
    · rw [List.map_append, List.nodup_append]
      exact ⟨hndL, hndR, fun a ha b hb => hDisj a ha b (List.mem_cons_of_mem _ hb)⟩
    · intro e he hEq
      rcases List.mem_append.mp he with hL | hR
      · exact hDisj e.2.1.id (List.mem_map.mpr ⟨e, hL, rfl⟩) v.id List.mem_cons_self hEq
      · exact hNotInR (hEq ▸ List.mem_map.mpr ⟨e, hR, rfl⟩)
  cases hCopy : language.operands.isCopy ty with
  | true =>
    simp only [BIR.registerRead, hCopy, ↓reduceIte] at hRead'
    obtain ⟨_, _, hLoad', hAfterEq⟩ := (Memory.copyRead_iff ..).mp hRead'
    subst hAfterEq
    have hLoadR := virtual_loadValue_eq (memory := rv.metaView) hRVirt hRTy hRLive hRInit
      (hRel.noVirtMovedReg r · hRVirt)
    rw [BIR.register, hLoadR, hRVal] at hLoad'
    obtain rfl := Option.some.inj hLoad'.symm
    refine ⟨rfl, ?_, rfl, rfl, rfl⟩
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
      matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
      initNodupMem := hRel.initNodupMem
      initNodupReg := hRel.initNodupReg
      ownBounded := hRel.ownBounded
      noVirtAddrMem := hRel.noVirtAddrMem
      noVirtAddrReg := hRel.noVirtAddrReg
      noVirtMovedMem := hRel.noVirtMovedMem
      noVirtMovedReg := hRel.noVirtMovedReg
      noVirtZeroMem := hRel.noVirtZeroMem
      noVirtZeroReg := hRel.noVirtZeroReg
      matLiveAgree := hRel.matLiveAgree
      matInitAgree := hRel.matInitAgree
      regLiveValid := hRel.regLiveValid
      virtAgree := hRel.virtAgree
      pendingAgree := fun e he =>
        hRel.pendingAgree e (by
          rcases List.mem_append.mp he with hL | hR
          · exact List.mem_append_left _ hL
          · exact List.mem_append_right _ (List.mem_cons_of_mem _ hR))
      pendingNodup := hNodupSplit.1
      pendingDisjointRho := fun e he =>
        hRel.pendingDisjointRho e (by
          rcases List.mem_append.mp he with hL | hR
          · exact List.mem_append_left _ hL
          · exact List.mem_append_right _ (List.mem_cons_of_mem _ hR))
      linearOwned := fun w wTy hwTy hwLin hwInit => by
        rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨v0, hp⟩ | hOwn
        · rcases List.mem_append.mp hp with hL | hR
          · exact Or.inl ⟨v0, List.mem_append_left _ hL⟩
          · rcases List.mem_cons.mp hR with hEq | hTail
            · have hTyEq : wTy = ty := (Sigma.mk.inj hEq).1
              subst hTyEq
              rw [hCopy] at hwLin; cases hwLin
            · exact Or.inl ⟨v0, List.mem_append_right _ hTail⟩
        · exact Or.inr hOwn
      linearRhoOwner := hRel.linearRhoOwner }
  | false =>
    have hNoAddrR : AList.lookup q'.addressIds r = none := hRel.noVirtAddrReg r hRVirt
    have hLoadR := virtual_loadValue_eq (memory := rv.metaView) hRVirt hRTy hRLive hRInit
      (hRel.noVirtMovedReg r · hRVirt)
    have hZeroR : AList.erase q'.zeroValues r = q'.zeroValues :=
      alist_erase_eq_self (fun val0 hm => hRel.noVirtZeroReg r val0 hm hRVirt)
    simp only [BIR.registerRead, hCopy, Bool.false_eq_true, ↓reduceIte, BIR.register] at hRead'
    unfold Memory.readValue at hRead'
    simp only [bind, Option.bind] at hRead'
    cases hOwnR : Own.move (rv.metaView.ownerView q' r ty .owned).1
        (rv.metaView.ownerView q' r ty .owned).2 with
    | none => rw [hOwnR] at hRead'; simp at hRead'
    | some oR =>
      rw [hOwnR, hLoadR, hRVal] at hRead'
      simp only [List.isEmpty_nil, Bool.not_true, Bool.false_eq_true, ↓reduceIte,
        pure, Option.some.injEq, Prod.mk.injEq] at hRead'
      obtain ⟨hValEq, hAfter'Eq⟩ := hRead'
      subst hValEq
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
      have hRNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ r := by
        intro p hp hEq
        have hLt := hCompat.memMatClassBelowBase p hp
        rw [hEq] at hLt
        dsimp only [r] at hLt
        omega
      subst hAfter'
      refine ⟨rfl, ?_, rfl, rfl, rfl⟩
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
        matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
        initNodupMem := hRel.initNodupMem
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
          rw [List.mem_erase_of_ne (hRNotMat p hp)]
          exact hRel.matInitAgree p hp
        regLiveValid := hRel.regLiveValid
        virtAgree := fun y yTy hy hTy hyInit => by
          obtain ⟨srY, hRhoY, hMatchY⟩ := hRel.virtAgree y yTy hy hTy hyInit
          refine ⟨srY, hRhoY, ?_⟩
          cases srY with
          | literal l => exact hMatchY
          | value reg =>
            obtain ⟨h1, h2, h3, h4⟩ := hMatchY
            have hRegNe : reg.id ≠ v.id := hRel.pendingDisjointRho _ hInPend y ⟨yTy, .value reg⟩ hRhoY
            have hPlaceNe : (⟨base + reg.id⟩ : PlaceId) ≠ r := by
              intro hEq; exact hRegNe (Nat.add_left_cancel (PlaceId.mk.inj hEq))
            refine ⟨h1, h2, (List.mem_erase_of_ne hPlaceNe).mpr h3, ?_⟩
            rw [alist_lookup_erase_ne hPlaceNe.symm]
            exact h4
        pendingAgree := fun e he => by
          have hInFull : e ∈ pendL ++ ⟨ty, v, val⟩ :: pendR := by
            rcases List.mem_append.mp he with hL | hR
            · exact List.mem_append_left _ hL
            · exact List.mem_append_right _ (List.mem_cons_of_mem _ hR)
          obtain ⟨h1, h2, h3, h4⟩ := hRel.pendingAgree e hInFull
          have hIdNe : e.2.1.id ≠ v.id := hNodupSplit.2 e he
          have hPlaceNe : (⟨base + e.2.1.id⟩ : PlaceId) ≠ r := by
            intro hEq; exact hIdNe (Nat.add_left_cancel (PlaceId.mk.inj hEq))
          refine ⟨h1, h2, (List.mem_erase_of_ne hPlaceNe).mpr h3, ?_⟩
          rw [alist_lookup_erase_ne hPlaceNe.symm]
          exact h4
        pendingNodup := hNodupSplit.1
        pendingDisjointRho := fun e he =>
          hRel.pendingDisjointRho e (by
            rcases List.mem_append.mp he with hL | hR
            · exact List.mem_append_left _ hL
            · exact List.mem_append_right _ (List.mem_cons_of_mem _ hR))
        linearOwned := fun w wTy hwTy hwLin hwInit => by
          have hWNeV : w ≠ v.id := by
            intro hEq; subst hEq
            exact List.Nodup.not_mem_erase hRel.initNodupReg hwInit
          have hPlaceNe : (⟨base + w⟩ : PlaceId) ≠ r := by
            intro hEq; exact hWNeV (Nat.add_left_cancel (PlaceId.mk.inj hEq))
          have hwInit0 := (List.mem_erase_of_ne hPlaceNe).mp hwInit
          rcases hRel.linearOwned w wTy hwTy hwLin hwInit0 with ⟨v0, hp⟩ | hOwn
          · rcases List.mem_append.mp hp with hL | hR
            · exact Or.inl ⟨v0, List.mem_append_left _ hL⟩
            · rcases List.mem_cons.mp hR with hEq | hTail
              · have hTyEq : wTy = ty := (Sigma.mk.inj hEq).1
                subst hTyEq
                have hPairEq := eq_of_heq (Sigma.mk.inj hEq).2
                have hIdEq : w = v.id := congrArg SSAValue.id (Prod.mk.inj hPairEq).1
                exact absurd hIdEq hWNeV
              · exact Or.inl ⟨v0, List.mem_append_right _ hTail⟩
          · exact Or.inr hOwn
        linearRhoOwner := hRel.linearRhoOwner }

/-! ### Exact Commutation of Materialized and Virtual `Memory.readValue` -/

/-- The five `Memory`-side micro-invariants needed for exact commutation between
materialized reads and virtual reads (all directly projected from `StateRel`). -/
structure MemMicroInv (mem : Memory lang profile) (q : MemoryRegisters language profile) : Prop where
  initNodup : q.initialized.Nodup
  ownBounded : Own.OwnIdsBounded q.ownership
  noVirtAddr : NoVirtualAddressIds mem q
  noVirtMoved : ∀ root path, mem.classAt q.frame root = some .virtual → (root, path) ∉ q.movedFields
  noVirtZero : ∀ root val, (root, val) ∈ q.zeroValues → mem.classAt q.frame root ≠ some .virtual

theorem StateRel.memMicroInv {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho ownerOf pending q q') :
    MemMicroInv mem q :=
  ⟨hRel.initNodupMem, hRel.ownBounded, hRel.noVirtAddrMem, hRel.noVirtMovedMem, hRel.noVirtZeroMem⟩

/-- Predicate identifying a materialized `MemoryRead` whose root is materialized in `fn`. -/
def IsMatRead (mem : Memory lang profile) (fn : FnId) :
    Sigma (MemoryRead language.operands.Ty lang.literal) → Prop
  | ⟨_, .copy p⟩ => p.storage = .materialized ∧ mem.classAt fn p.logical.root = some .materialized
  | ⟨_, .move p⟩ => p.storage = .materialized ∧ mem.classAt fn p.logical.root = some .materialized
  | ⟨_, .literal _⟩ => False

/-- Predicate identifying a virtual or literal `MemoryRead` whose root (if any) is virtual in `fn`. -/
def IsVirtOrLitRead (mem : Memory lang profile) (fn : FnId) {ty : language.operands.Ty} :
    MemoryRead language.operands.Ty lang.literal ty → Prop
  | .literal _ => True
  | .copy p => p.storage = .virtual ∧ p.logical.path = [] ∧ mem.classAt fn p.logical.root = some .virtual
  | .move p => p.storage = .virtual ∧ p.logical.path = [] ∧ mem.classAt fn p.logical.root = some .virtual

theorem MemMicroInv.of_mat_read {mem : Memory lang profile} {s0 s1 : MemoryRegisters language profile}
    {op : Sigma (MemoryRead language.operands.Ty lang.literal)} {v : language.operands.Val}
    (hInv : MemMicroInv mem s0) (hMat : IsMatRead mem s0.frame op)
    (hRead : mem.readValue s0 op.2 = some (v, s1)) :
    MemMicroInv mem s1 ∧ s1.frame = s0.frame ∧ s1.live = s0.live ∧
    (∀ x, mem.classAt s0.frame x = some .virtual →
      (x ∈ s1.initialized ↔ x ∈ s0.initialized) ∧
      AList.lookup s1.virtualValues x = AList.lookup s0.virtualValues x) := by
  obtain ⟨ty, r⟩ := op
  cases r with
  | literal _ => cases hMat
  | copy p =>
    obtain rfl := ((Memory.copyRead_iff ..).mp hRead).2.2.2
    exact ⟨hInv, rfl, rfl, fun _ _ => ⟨Iff.rfl, rfl⟩⟩
  | move p =>
    obtain ⟨_, hCls⟩ := hMat
    simp only [Memory.readValue, bind, Option.bind] at hRead
    cases ho : Own.move (mem.ownerView s0 p.logical.root ty .owned).1
        (mem.ownerView s0 p.logical.root ty .owned).2 with
    | none => simp [ho] at hRead
    | some o =>
      cases hv : mem.loadValue s0 p with
      | none => simp [ho, hv] at hRead
      | some val =>
        simp only [ho, hv] at hRead
        by_cases hEmpty : p.logical.path.isEmpty
        · simp only [hEmpty, Bool.not_true, Bool.false_eq_true, ↓reduceIte, pure,
            Option.some.injEq, Prod.mk.injEq] at hRead
          obtain ⟨_, rfl⟩ := hRead
          have hNeVirt : ∀ x, mem.classAt s0.frame x = some .virtual → x ≠ p.logical.root := by
            intro x hx hEq; rw [hEq, hCls] at hx; cases hx
          exact ⟨⟨hInv.initNodup.erase _, commitOwner_idsBounded hInv.ownBounded, hInv.noVirtAddr,
              hInv.noVirtMoved, fun root val0 hm => hInv.noVirtZero root val0 (alist_mem_erase_of_mem hm)⟩,
            rfl, rfl, fun x hx =>
              ⟨List.mem_erase_of_ne (hNeVirt x hx), alist_lookup_erase_ne (hNeVirt x hx).symm⟩⟩
        · simp only [hEmpty, Bool.not_false, ↓reduceIte, pure,
            Option.some.injEq, Prod.mk.injEq] at hRead
          obtain ⟨_, rfl⟩ := hRead
          refine ⟨⟨hInv.initNodup, hInv.ownBounded, hInv.noVirtAddr, ?_, hInv.noVirtZero⟩,
            rfl, rfl, fun _ _ => ⟨Iff.rfl, rfl⟩⟩
          intro root path hx hMem
          rcases List.mem_cons.mp hMem with hEq | hTail
          · have hR : root = p.logical.root := (Prod.mk.inj hEq).1
            rw [hR, hCls] at hx; cases hx
          · exact hInv.noVirtMoved root path hx hTail

/-- **Exact commutation of a materialized read followed by a virtual/literal read**:
producing the **exact** same final state `s2` with the reads reversed! -/
theorem readValue_commute_mat_virt {mem : Memory lang profile}
    {s0 s1 s2 : MemoryRegisters language profile}
    {mOp : Sigma (MemoryRead language.operands.Ty lang.literal)}
    {vTy : language.operands.Ty} {vRead : MemoryRead language.operands.Ty lang.literal vTy}
    {vMat vVirt : language.operands.Val}
    (hInv0 : MemMicroInv mem s0)
    (hMat : IsMatRead mem s0.frame mOp)
    (hVirt : IsVirtOrLitRead mem s0.frame vRead)
    (hReadM : mem.readValue s0 mOp.2 = some (vMat, s1))
    (hReadV : mem.readValue s1 vRead = some (vVirt, s2)) :
    ∃ s1',
      mem.readValue s0 vRead = some (vVirt, s1') ∧
      mem.readValue s1' mOp.2 = some (vMat, s2) ∧
      MemMicroInv mem s1' ∧ s1'.frame = s0.frame := by
  obtain ⟨hInv1, hF1, hL1, hVirtAgree1⟩ := hInv0.of_mat_read hMat hReadM
  cases vRead with
  | literal lit =>
    simp only [Memory.readValue, bind, Option.bind, pure] at hReadV ⊢
    cases hLit : language.literal vTy lit.encoding with
    | none => simp [hLit] at hReadV
    | some v =>
      simp only [hLit, Option.some.injEq, Prod.mk.injEq] at hReadV
      obtain ⟨rfl, rfl⟩ := hReadV
      exact ⟨s0, by simp, hReadM, hInv0, rfl⟩
  | copy vp =>
    obtain ⟨hStor, hPath, hXCls⟩ := hVirt
    cases vp with
    | mk pl st =>
      cases pl with
      | mk x path =>
        dsimp only at hStor hPath hXCls
        subst hStor hPath
        obtain ⟨hCopy, _, hLoad1, hEqS2⟩ := (Memory.copyRead_iff ..).mp hReadV
        have hXCls1 : mem.classAt s1.frame x = some .virtual := hF1 ▸ hXCls
        have hInit1 : x ∈ s1.initialized := by
          unfold Memory.loadValue Memory.initializedAt at hLoad1
          cases hc : s1.initialized.contains x with
          | false => rw [hc] at hLoad1; simp at hLoad1
          | true => exact List.contains_iff_mem.mp hc
        have hLive1 : x ∈ s1.live := by
          unfold Memory.loadValue Memory.loadBacking at hLoad1
          cases hi : Memory.initializedAt s1 x [] with
          | false => rw [hi] at hLoad1; simp at hLoad1
          | true =>
            rw [hi] at hLoad1; simp only [↓reduceIte] at hLoad1
            cases hv : mem.validPlace s1 (ty := vTy) ⟨⟨x, []⟩, .virtual⟩ with
            | false => rw [hv] at hLoad1; simp at hLoad1
            | true =>
              rw [hv] at hLoad1; simp only [Bool.not_true, Bool.false_eq_true, ↓reduceIte] at hLoad1
              cases hl : s1.live.contains x with
              | false => rw [hl] at hLoad1; simp at hLoad1
              | true => exact List.contains_iff_mem.mp hl
        have hValid1 : mem.validPlace s1 (ty := vTy) ⟨⟨x, []⟩, .virtual⟩ = true := by
          unfold Memory.loadValue Memory.loadBacking at hLoad1
          cases hi : Memory.initializedAt s1 x [] with
          | false => rw [hi] at hLoad1; simp at hLoad1
          | true =>
            rw [hi] at hLoad1; simp only [↓reduceIte] at hLoad1
            cases hv : mem.validPlace s1 (ty := vTy) ⟨⟨x, []⟩, .virtual⟩ with
            | false => rw [hv] at hLoad1; simp at hLoad1
            | true => rfl
        have hTy : mem.rootType s0.frame x = some vTy := by
          letI := language.typeDecidableEq
          unfold Memory.validPlace at hValid1
          have hDec := (of_decide_eq_true hValid1).2
          rw [hF1] at hDec
          cases hr : mem.rootType s0.frame x <;> simp [hr, bind, Option.bind] at hDec
          exact congrArg some hDec
        have hInit0 : x ∈ s0.initialized := (hVirtAgree1 x hXCls).1.mp hInit1
        have hLive0 : x ∈ s0.live := hL1 ▸ hLive1
        have hLoadEq1 := virtual_loadValue_eq (memory := mem) hXCls1 (hF1 ▸ hTy) hLive1 hInit1
          (hInv1.noVirtMoved x · hXCls1)
        have hLoadEq0 := virtual_loadValue_eq (memory := mem) hXCls hTy hLive0 hInit0
          (hInv0.noVirtMoved x · hXCls)
        have hVal0 : mem.loadValue s0 (ty := vTy) ⟨⟨x, []⟩, .virtual⟩ = some vVirt := by
          rw [hLoadEq0, ← (hVirtAgree1 x hXCls).2, ← hLoadEq1]
          exact hLoad1
        have hOA0 := unaddressed_ownerAccess_shared (memory := mem) (ty := vTy)
          (hInv0.noVirtAddr x hXCls) hInv0.ownBounded
        refine ⟨s0, ?_, hEqS2 ▸ hReadM, hInv0, rfl⟩
        unfold Memory.readValue
        simp [hCopy, hOA0, hVal0]
  | move vp =>
    obtain ⟨hStor, hPath, hXCls⟩ := hVirt
    cases vp with
    | mk pl st =>
      cases pl with
      | mk x path =>
        dsimp only at hStor hPath hXCls
        subst hStor hPath
        have hXCls1 : mem.classAt s1.frame x = some .virtual := hF1 ▸ hXCls
        have hLin : language.operands.isCopy vTy = false := readValue_move_not_isCopy hReadV
        simp only [Memory.readValue, bind, Option.bind] at hReadV
        cases hOwn1 : Own.move (mem.ownerView s1 x vTy .owned).1
            (mem.ownerView s1 x vTy .owned).2 with
        | none => simp [hOwn1] at hReadV
        | some o1 =>
          cases hLoad1 : mem.loadValue s1 (ty := vTy) ⟨⟨x, []⟩, .virtual⟩ with
          | none => simp [hOwn1, hLoad1] at hReadV
          | some valV =>
            simp only [hOwn1, hLoad1, List.isEmpty_nil, Bool.not_true, Bool.false_eq_true,
              ↓reduceIte, pure, Option.some.injEq, Prod.mk.injEq] at hReadV
            obtain ⟨hValEq, hS2Eq⟩ := hReadV
            subst hValEq
            have hInit1 : x ∈ s1.initialized := by
              unfold Memory.loadValue Memory.initializedAt at hLoad1
              cases hc : s1.initialized.contains x with
              | false => rw [hc] at hLoad1; simp at hLoad1
              | true => exact List.contains_iff_mem.mp hc
            have hLive1 : x ∈ s1.live := by
              unfold Memory.loadValue Memory.loadBacking at hLoad1
              cases hi : Memory.initializedAt s1 x [] with
              | false => rw [hi] at hLoad1; simp at hLoad1
              | true =>
                rw [hi] at hLoad1; simp only [↓reduceIte] at hLoad1
                cases hv : mem.validPlace s1 (ty := vTy) ⟨⟨x, []⟩, .virtual⟩ with
                | false => rw [hv] at hLoad1; simp at hLoad1
                | true =>
                  rw [hv] at hLoad1; simp only [Bool.not_true, Bool.false_eq_true, ↓reduceIte] at hLoad1
                  cases hl : s1.live.contains x with
                  | false => rw [hl] at hLoad1; simp at hLoad1
                  | true => exact List.contains_iff_mem.mp hl
            have hValid1 : mem.validPlace s1 (ty := vTy) ⟨⟨x, []⟩, .virtual⟩ = true := by
              unfold Memory.loadValue Memory.loadBacking at hLoad1
              cases hi : Memory.initializedAt s1 x [] with
              | false => rw [hi] at hLoad1; simp at hLoad1
              | true =>
                rw [hi] at hLoad1; simp only [↓reduceIte] at hLoad1
                cases hv : mem.validPlace s1 (ty := vTy) ⟨⟨x, []⟩, .virtual⟩ with
                | false => rw [hv] at hLoad1; simp at hLoad1
                | true => rfl
            have hTy : mem.rootType s0.frame x = some vTy := by
              letI := language.typeDecidableEq
              unfold Memory.validPlace at hValid1
              have hDec := (of_decide_eq_true hValid1).2
              rw [hF1] at hDec
              cases hr : mem.rootType s0.frame x <;> simp [hr, bind, Option.bind] at hDec
              exact congrArg some hDec
            have hInit0 : x ∈ s0.initialized := (hVirtAgree1 x hXCls).1.mp hInit1
            have hLive0 : x ∈ s0.live := hL1 ▸ hLive1
            have hLoadEq1 := virtual_loadValue_eq (memory := mem) hXCls1 (hF1 ▸ hTy) hLive1 hInit1
              (hInv1.noVirtMoved x · hXCls1)
            have hLoadEq0 := virtual_loadValue_eq (memory := mem) hXCls hTy hLive0 hInit0
              (hInv0.noVirtMoved x · hXCls)
            have hVal0 : mem.loadValue s0 (ty := vTy) ⟨⟨x, []⟩, .virtual⟩ = some valV := by
              rw [hLoadEq0, ← (hVirtAgree1 x hXCls).2, ← hLoadEq1]
              exact hLoad1
            have hNoAddr0 : AList.lookup s0.addressIds x = none := hInv0.noVirtAddr x hXCls
            have hNoAddr1 : AList.lookup s1.addressIds x = none := hInv1.noVirtAddr x hXCls1
            have hZero0 : AList.erase s0.zeroValues x = s0.zeroValues :=
              alist_erase_eq_self (fun v0 hm => hInv0.noVirtZero x v0 hm hXCls)
            have hZero1 : AList.erase s1.zeroValues x = s1.zeroValues :=
              alist_erase_eq_self (fun v0 hm => hInv1.noVirtZero x v0 hm hXCls1)
            obtain ⟨o0, hOwn0⟩ := unaddressed_own_move_some (memory := mem) hLin hNoAddr0 hInv0.ownBounded
            let s1' : MemoryRegisters language profile := { s0 with
              initialized := s0.initialized.erase x
              virtualValues := AList.erase s0.virtualValues x }
            have hReadV0 : mem.readValue s0 (ty := vTy) (.move ⟨⟨x, []⟩, .virtual⟩) = some (valV, s1') := by
              unfold Memory.readValue
              simp only [hOwn0, hVal0, List.isEmpty_nil, Bool.not_true, Bool.false_eq_true,
                ↓reduceIte, bind, Option.bind, pure, Option.some.injEq, Prod.mk.injEq, true_and]
              cases s0 with
              | mk frame bytes callers effects ownership nextAddr exh =>
                cases frame with
                | mk fr blk pc vv mat lv init zv aIds mf =>
                  simp only [s1', MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and, and_true]
                  refine ⟨by simpa using hZero0, ?_⟩
                  change (match AList.lookup aIds x with | none => ownership | some _ => _) = ownership
                  rw [hNoAddr0]
            have hS2Clean : s2 = { s1 with
                initialized := s1.initialized.erase x
                virtualValues := AList.erase s1.virtualValues x } := by
              rw [← hS2Eq]
              cases s1 with
              | mk frame bytes callers effects ownership nextAddr exh =>
                cases frame with
                | mk fr blk pc vv mat lv init zv aIds mf =>
                  simp only [MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and, and_true]
                  refine ⟨by simpa using hZero1, ?_⟩
                  change (match AList.lookup aIds x with | none => ownership | some _ => _) = ownership
                  rw [hNoAddr1]
            have hInv1' : MemMicroInv mem s1' :=
              ⟨hInv0.initNodup.erase x, hInv0.ownBounded, hInv0.noVirtAddr, hInv0.noVirtMoved, hInv0.noVirtZero⟩
            refine ⟨s1', hReadV0, ?_, hInv1', rfl⟩
            obtain ⟨mTy, mR⟩ := mOp
            cases mR with
            | literal _ => cases hMat
            | copy mp =>
              obtain ⟨hMStor, hMCls⟩ := hMat
              have hNeMP : mp.logical.root ≠ x := by
                intro hEq; rw [hEq, hXCls] at hMCls; cases hMCls
              have hInitEq : s1'.initialized.contains mp.logical.root = s0.initialized.contains mp.logical.root := by
                cases h1 : s1'.initialized.contains mp.logical.root <;>
                cases h2 : s0.initialized.contains mp.logical.root
                · rfl
                · have hm : mp.logical.root ∈ s1'.initialized :=
                    (List.mem_erase_of_ne hNeMP).mpr (List.contains_iff_mem.mp h2)
                  rw [List.contains_iff_mem.mpr hm] at h1; cases h1
                · have hm : mp.logical.root ∈ s0.initialized :=
                    (List.mem_erase_of_ne hNeMP).mp (List.contains_iff_mem.mp h1)
                  rw [List.contains_iff_mem.mpr hm] at h2; cases h2
                · rfl
              obtain ⟨hMCopy, hMOA, hMLoad, hS1Eq⟩ := (Memory.copyRead_iff ..).mp hReadM
              have hMLoad' : mem.loadValue s1' mp = some vMat := by
                cases mp with
                | mk pl st =>
                  dsimp only at hMStor hNeMP hInitEq hMLoad ⊢
                  subst hMStor
                  unfold Memory.loadValue Memory.initializedAt Memory.loadBacking Memory.validPlace
                    Memory.zeroRoot Memory.loadMaterialized Memory.rangeAt at hMLoad ⊢
                  simpa only [s1', hInitEq] using hMLoad
              have hMOA' : Own.ownerAccess (mem.ownerView s1' mp.logical.root mTy .owned).1
                  (mem.ownerView s1' mp.logical.root mTy .owned).2 .shared = true := hMOA
              rw [hS2Clean, hS1Eq]
              unfold Memory.readValue
              simp [s1', hMCopy, hMOA', hMLoad']
            | move mp =>
              obtain ⟨hMStor, hMCls⟩ := hMat
              have hNeMP : mp.logical.root ≠ x := by
                intro hEq; rw [hEq, hXCls] at hMCls; cases hMCls
              have hInitEq : s1'.initialized.contains mp.logical.root = s0.initialized.contains mp.logical.root := by
                cases h1 : s1'.initialized.contains mp.logical.root <;>
                cases h2 : s0.initialized.contains mp.logical.root
                · rfl
                · have hm : mp.logical.root ∈ s1'.initialized :=
                    (List.mem_erase_of_ne hNeMP).mpr (List.contains_iff_mem.mp h2)
                  rw [List.contains_iff_mem.mpr hm] at h1; cases h1
                · have hm : mp.logical.root ∈ s0.initialized :=
                    (List.mem_erase_of_ne hNeMP).mp (List.contains_iff_mem.mp h1)
                  rw [List.contains_iff_mem.mpr hm] at h2; cases h2
                · rfl
              have hMLoadEq : mem.loadValue s1' mp = mem.loadValue s0 mp := by
                cases mp with
                | mk pl st =>
                  dsimp only at hMStor hNeMP hInitEq ⊢
                  subst hMStor
                  unfold Memory.loadValue Memory.initializedAt Memory.loadBacking Memory.validPlace
                    Memory.zeroRoot Memory.loadMaterialized Memory.rangeAt
                  simp only [s1', hInitEq]
              have hMOwnEq : mem.ownerView s1' mp.logical.root mTy .owned =
                  mem.ownerView s0 mp.logical.root mTy .owned := rfl
              simp only [Memory.readValue, bind, Option.bind] at hReadM ⊢
              rw [hMOwnEq, hMLoadEq]
              cases hMO : Own.move (mem.ownerView s0 mp.logical.root mTy .owned).1
                  (mem.ownerView s0 mp.logical.root mTy .owned).2 with
              | none => simp [hMO] at hReadM
              | some om =>
                cases hML : mem.loadValue s0 mp with
                | none => simp [hMO, hML] at hReadM
                | some vm =>
                  simp only [hMO, hML] at hReadM ⊢
                  by_cases hPEmpty : mp.logical.path.isEmpty
                  · simp only [hPEmpty, Bool.not_true, Bool.false_eq_true, ↓reduceIte, pure,
                      Option.some.injEq, Prod.mk.injEq] at hReadM ⊢
                    obtain ⟨rfl, rfl⟩ := hReadM
                    refine ⟨rfl, ?_⟩
                    rw [hS2Clean]
                    cases s0 with
                    | mk frame bytes callers effects ownership nextAddr exh =>
                      cases frame with
                      | mk fr blk pc vv mat lv init zv aIds mf =>
                        simp only [s1', MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and, and_true]
                        exact ⟨⟨alist_erase_comm vv, list_erase_comm init hNeMP.symm⟩, rfl⟩
                  · simp only [hPEmpty, Bool.not_false, ↓reduceIte, pure,
                      Option.some.injEq, Prod.mk.injEq] at hReadM ⊢
                    obtain ⟨rfl, rfl⟩ := hReadM
                    refine ⟨rfl, ?_⟩
                    rw [hS2Clean]

/-- Commute a virtual/literal read backwards across an entire prefix `preOps` of
materialized reads, yielding the exact same post-read state `sMid'`. -/
theorem readOperands_commute_virt {mem : Memory lang profile}
    {preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s0 sMid sMid' : MemoryRegisters language profile}
    {vsMat : List language.operands.Val}
    {vTy : language.operands.Ty} {vRead : MemoryRead language.operands.Ty lang.literal vTy}
    {vVirt : language.operands.Val}
    (hInv0 : MemMicroInv mem s0)
    (hMatAll : ∀ op ∈ preOps, IsMatRead mem s0.frame op)
    (hVirt : IsVirtOrLitRead mem s0.frame vRead)
    (hPre : mem.readOperands preOps s0 = some (vsMat, sMid))
    (hReadV : mem.readValue sMid vRead = some (vVirt, sMid')) :
    ∃ s0',
      mem.readValue s0 vRead = some (vVirt, s0') ∧
      mem.readOperands preOps s0' = some (vsMat, sMid') ∧
      MemMicroInv mem s0' ∧ s0'.frame = s0.frame := by
  induction preOps generalizing s0 vsMat with
  | nil =>
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hPre
    obtain ⟨rfl, rfl⟩ := hPre
    have hInvMid' : MemMicroInv mem sMid' := by
      cases vRead with
      | literal _ =>
        simp only [Memory.readValue] at hReadV
        obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp hReadV
        cases eq; exact hInv0
      | copy _ =>
        obtain rfl := ((Memory.copyRead_iff ..).mp hReadV).2.2.2
        exact hInv0
      | move vp =>
        obtain ⟨hStor, hPath, hXCls⟩ := hVirt
        cases vp with
        | mk pl st =>
          cases pl with
          | mk x path =>
            dsimp only at hStor hPath hXCls
            subst hStor hPath
            have hNoAddr : AList.lookup s0.addressIds x = none := hInv0.noVirtAddr x hXCls
            have hZero : AList.erase s0.zeroValues x = s0.zeroValues :=
              alist_erase_eq_self (fun v0 hm => hInv0.noVirtZero x v0 hm hXCls)
            simp only [Memory.readValue, bind, Option.bind] at hReadV
            cases ho : Own.move (mem.ownerView s0 x vTy .owned).1 (mem.ownerView s0 x vTy .owned).2 with
            | none => simp [ho] at hReadV
            | some _ =>
              cases hl : mem.loadValue s0 (ty := vTy) ⟨⟨x, []⟩, .virtual⟩ with
              | none => simp [ho, hl] at hReadV
              | some _ =>
                simp only [ho, hl, List.isEmpty_nil, Bool.not_true, Bool.false_eq_true,
                  ↓reduceIte, pure, Option.some.injEq, Prod.mk.injEq] at hReadV
                obtain ⟨_, rfl⟩ := hReadV
                refine ⟨hInv0.initNodup.erase x, commitOwner_idsBounded hInv0.ownBounded,
                  hInv0.noVirtAddr, hInv0.noVirtMoved,
                  fun root val0 hm => hInv0.noVirtZero root val0 (alist_mem_erase_of_mem hm)⟩
    exact ⟨sMid', hReadV, rfl, hInvMid', (readValue_frame_effects_inst hReadV).1⟩
  | cons mHead mTail ih =>
    simp only [Memory.readOperands, bind, Option.bind] at hPre
    cases h1 : mem.readValue s0 mHead.2 with
    | none => simp [h1] at hPre
    | some p1 =>
      obtain ⟨v1, s1⟩ := p1
      simp only [h1] at hPre
      cases h2 : mem.readOperands mTail s1 with
      | none => simp [h2] at hPre
      | some p2 =>
        obtain ⟨vt, sEnd⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at hPre
        obtain ⟨rfl, rfl⟩ := hPre
        have hMatHead : IsMatRead mem s0.frame mHead := hMatAll mHead List.mem_cons_self
        obtain ⟨hInv1, hF1, _, _⟩ := hInv0.of_mat_read hMatHead h1
        have hMatTail : ∀ op ∈ mTail, IsMatRead mem s1.frame op :=
          fun op hop => hF1 ▸ hMatAll op (List.mem_cons_of_mem _ hop)
        obtain ⟨s1', hReadV1, hPreTail', _, _⟩ := ih hInv1 hMatTail (hF1 ▸ hVirt) h2
        obtain ⟨s0', hReadV0, hReadM1', hInv0', hF0'⟩ :=
          readValue_commute_mat_virt hInv0 hMatHead hVirt h1 hReadV1
        refine ⟨s0', hReadV0, ?_, hInv0', hF0'⟩
        simp [Memory.readOperands, hReadM1', hPreTail']

/-- Shared virtual-destination write simulation for both `.bind` and `.op` steps (handles
both `Copy` and linear destinations, and both fresh `r ∉ q'.live` and loop re-entry
`r ∈ q'.live`). -/
theorem write_virtual_simulates {mem : Memory lang profile}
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
    have hLt := hCompat.memMatClassBelowBase p hp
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
    matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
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

/-! ### Memory-Only Virtual Write Helper and Zero-Instruction `bindVirtual`/`assignVirtual` Stutters -/

/-- Pure `Memory`-side virtual root write (without modifying `RegView` state `q'`), used by
zero-instruction `InstRenames.bindVirtual` and `InstRenames.assignVirtual` source-only stutters. -/
theorem mem_write_virtual_only {mem : Memory lang profile}
    {q : MemoryRegisters language profile}
    {ty : language.operands.Ty} {x : PlaceId} {val : language.operands.Val}
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hNoAddrX : AList.lookup q.addressIds x = none)
    (hNoMovedX : ∀ path, (x, path) ∉ q.movedFields)
    (hOwnB : Own.OwnIdsBounded q.ownership)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (ceiling : Nat := profile.memoryTarget.addressCeiling) :
    let stored : MemoryRegisters language profile := { q with
      initialized := if q.initialized.contains x then q.initialized else x :: q.initialized
      virtualValues := (x, val) :: AList.erase q.virtualValues x }
    mem.Writes q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val stored ceiling := by
  letI := language.typeDecidableEq
  dsimp only
  let stored : MemoryRegisters language profile := { q with
    initialized := if q.initialized.contains x then q.initialized else x :: q.initialized
    virtualValues := (x, val) :: AList.erase q.virtualValues x }
  have hValidX : mem.validPlace q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ = true := by
    unfold Memory.validPlace
    exact decide_eq_true ⟨hXCls, by simp [hXTy, bind, Option.bind]⟩
  have hMayInit : mem.mayInitialize q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ ceiling = true := by
    unfold Memory.mayInitialize
    dsimp only
    cases hInit : q.initialized.contains x with
    | true =>
      simp only [Bool.not_true, Bool.false_eq_true, ↓reduceIte,
        initializedAt_of_no_moved (List.contains_iff_mem.mp hInit) hNoMovedX]
    | false => rfl
  have hDiscFalse : ∀ allowCopy, mem.discardRemainder q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ allowCopy ceiling = false := by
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
    rw [hEmpty]; rfl
  have hAuth : ∃ owners, mem.authorizeWrite q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ ceiling = some owners := by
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
      exact unaddressed_own_reinitialize_some hNoAddrX hOwnB (Or.inr (hXWritePerm hInit))
    · have hNotC : q.initialized.contains x = false := by
        cases hc : q.initialized.contains x
        · rfl
        · exact absurd (List.contains_iff_mem.mp hc) hInit
      rw [hNotC]
      simp only [Bool.not_false, ↓reduceIte]
      exact unaddressed_own_reinitialize_some hNoAddrX hOwnB (Or.inl rfl)
  obtain ⟨owners, hAuthEq⟩ := hAuth
  have hWriteVal : mem.writeValue q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val ceiling = some stored := by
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
  have hStores : mem.StoresValue stored (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val ceiling := by
    refine ⟨?_, fun h => by cases h⟩
    rw [virtual_loadValue_eq (state := stored) hXCls hXTy hXLive hStoredInitX hNoMovedX ceiling]
    exact alist_lookup_cons_eq
  refine ⟨⟨hValidX, ?_⟩, (fun h => by cases h), hWriteVal, hStores⟩
  intro hInitAt
  have hXIn : x ∈ q.initialized := by
    unfold Memory.initializedAt at hInitAt
    exact List.contains_iff_mem.mp (Bool.and_eq_true_iff.mp hInitAt).1
  exact (hXWritePerm hXIn).1

/-- Readiness predicate for a source-only `MemoryRead` (when `RegView` does not execute a
matching read step): literal encodings evaluate and initialized virtual roots carry values. -/
def SourceReadDefined (mem : Memory lang profile) (q : MemoryRegisters language profile)
    {ty : language.operands.Ty} : MemoryRead language.operands.Ty lang.literal ty → Prop
  | .literal lit => ∃ v, language.literal ty lit.encoding = some v
  | .copy pl =>
      match pl.storage with
      | .virtual =>
          VirtualReadReady mem q (.copy pl) ∧
          ∃ v, AList.lookup q.virtualValues pl.logical.root = some v
      | .materialized => mem.classAt q.frame pl.logical.root = some .materialized
  | .move pl =>
      match pl.storage with
      | .virtual =>
          VirtualReadReady mem q (.move pl) ∧
          ∃ v, AList.lookup q.virtualValues pl.logical.root = some v
      | .materialized => mem.classAt q.frame pl.logical.root = some .materialized

/-- Shared core for zero-instruction `InstRenames.bindVirtual` and `InstRenames.assignVirtual`
source-only stutters: `Memory` reads `mSrc` and writes virtual root `x` while `RegView` takes
**zero additional steps** (leaving `q'` unchanged!). Covers ALL 4 `ReadRenames` cases:
- `literal` (`loads = []`, pure source stutter),
- `virtualCopy` (`loads = []`, pure source stutter),
- `virtualMove` (`loads = []`, pure source stutter with per-point `ownerOf` transfer — Item 8),
- `materializedLoad` (`loads = [synthetic load]`, drains the single pending load to checkpoint `[]`).
Takes actual-state `hXWritePerm : x ∈ q.initialized → Copy ∧ mutable` (Item 1). -/
theorem virtual_zero_write_core {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
    {q q' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {ty : language.operands.Ty} {x : PlaceId}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {pending : Pending language.operands.Ty language.operands.Val}
    (hR : R mem rv base rho0 own0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hReadRen : ReadRenames fn blk instIdx 0 rho0 own0 mSrc loads sSrc rho1 own1)
    (hDef : SourceReadDefined mem q mSrc)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) :
    ∃ val afterRead stored,
      mem.readValue q mSrc = some (val, afterRead) ∧
      mem.Writes afterRead (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val stored ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, sSrc⟩))
        (match sSrc with
         | .value v => updateOwner own1 v.id (some x)
         | .literal _ => own1)
        [] [] stored.advance q' ∧
      stored.advance.effects = q'.effects := by
  have hXNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ x := by
    intro p hp hEq; rw [hEq, hXCls] at hp; cases hp
  cases hReadRen with
  | literal lit =>
    cases pending with
    | cons _ _ => cases hPendMatch
    | nil =>
      have hRel := R.to_checkpoint hR
      obtain ⟨val, hLit⟩ := hDef
      have hReadMem : mem.readValue q (.literal lit) = some (val, q) := by
        unfold Memory.readValue; simp [hLit]
      let stored : MemoryRegisters language profile := { q with
        initialized := if q.initialized.contains x then q.initialized else x :: q.initialized
        virtualValues := (x, val) :: AList.erase q.virtualValues x }
      have hWrites := mem_write_virtual_only (mem := mem) (val := val) hXCls hXTy hXLive
        (hRel.noVirtAddrMem x hXCls) (hRel.noVirtMovedMem x · hXCls) hRel.ownBounded hXWritePerm
      have hStoredInitX : x ∈ stored.initialized := by
        dsimp only [stored]; split
        · rename_i hc; exact List.contains_iff_mem.mp hc
        · exact List.mem_cons_self
      refine ⟨val, q, stored, hReadMem, hWrites, R.of_checkpoint ?_, hRel.effectsEq.symm⟩
      exact {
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
        matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
        initNodupMem := by
          dsimp only [stored, MemoryRegisters.advance]
          split
          · exact hRel.initNodupMem
          · rename_i hnc
            exact List.nodup_cons.mpr ⟨fun hm => hnc (List.contains_iff_mem.mpr hm), hRel.initNodupMem⟩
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
          have hNeX := hXNotMat p hp
          dsimp only [stored, MemoryRegisters.advance]
          split
          · exact hRel.matInitAgree p hp
          · simp only [List.mem_cons, hNeX, false_or, hRel.matInitAgree p hp]
        regLiveValid := hRel.regLiveValid
        virtAgree := fun z zTy hz hTy hzInit => by
          by_cases hZX : z = x
          · subst hZX
            have hTyEq : ty = zTy := Option.some.inj (hXTy.symm.trans hTy)
            subst hTyEq
            refine ⟨.literal lit, by simp [updateRho], ?_⟩
            dsimp only [stored, MemoryRegisters.advance]
            rw [alist_lookup_cons_eq, hLit]
          · have hzInit0 : z ∈ q.initialized := by
              dsimp only [stored, MemoryRegisters.advance] at hzInit
              split at hzInit
              · exact hzInit
              · rcases List.mem_cons.mp hzInit with hEq | hTail
                · exact absurd hEq hZX
                · exact hTail
            obtain ⟨srZ, hRhoZ, hMatchZ⟩ := hRel.virtAgree z zTy hz hTy hzInit0
            refine ⟨srZ, by simp [updateRho, hZX, hRhoZ], ?_⟩
            cases srZ with
            | literal l =>
              dsimp only [stored, MemoryRegisters.advance]
              rw [alist_lookup_cons_ne (Ne.symm hZX), alist_lookup_erase_ne (Ne.symm hZX)]
              exact hMatchZ
            | value reg =>
              obtain ⟨h1, h2, h3, h4⟩ := hMatchZ
              refine ⟨h1, h2, h3, ?_⟩
              dsimp only [stored, MemoryRegisters.advance]
              rw [alist_lookup_cons_ne (Ne.symm hZX), alist_lookup_erase_ne (Ne.symm hZX)]
              exact h4
        pendingAgree := fun _ h => nomatch h
        pendingNodup := List.nodup_nil
        pendingDisjointRho := fun _ h => nomatch h
        linearOwned := fun w wTy hwTy hwLin hwInit => by
          rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨_, hp⟩ | ⟨z, hOwnZ, hZCls, hZTy, hZInit, hZRho⟩
          · cases hp
          · have hZNeX : z ≠ x := by
              intro hEq; subst hEq
              have hTyEq : ty = wTy := Option.some.inj (hXTy.symm.trans hZTy)
              subst hTyEq
              have hCopy := (hXWritePerm hZInit).1
              rw [hCopy] at hwLin; cases hwLin
            have hZStoredInit : z ∈ stored.advance.initialized := by
              dsimp only [stored, MemoryRegisters.advance]
              split
              · exact hZInit
              · exact List.mem_cons_of_mem _ hZInit
            exact Or.inr ⟨z, hOwnZ, hZCls, hZTy, hZStoredInit, by simp [updateRho, hZNeX, hZRho]⟩
        linearRhoOwner := fun z zTy reg hZCls hZTy hZLin hZInit hZRho => by
          by_cases hZX : z = x
          · subst hZX
            simp only [updateRho, ↓reduceIte, Option.some.injEq] at hZRho
            cases (Sigma.mk.inj hZRho).1
            cases eq_of_heq (Sigma.mk.inj hZRho).2
          · simp only [updateRho, hZX, ↓reduceIte] at hZRho
            have hzInit0 : z ∈ q.initialized := by
              dsimp only [stored, MemoryRegisters.advance] at hZInit
              split at hZInit
              · exact hZInit
              · rcases List.mem_cons.mp hZInit with hEq | hTail
                · exact absurd hEq hZX
                · exact hTail
            exact hRel.linearRhoOwner z zTy reg hZCls hZTy hZLin hzInit0 hZRho }
  | virtualCopy y _ hRhoY =>
    cases pending with
    | cons _ _ => cases hPendMatch
    | nil =>
      have hRel := R.to_checkpoint hR
      obtain ⟨⟨hYCls, hYTy, hYLive, hYInit, hCopy⟩, val, hValY⟩ := hDef
      obtain ⟨sr', hRhoY', hMatchY⟩ := hRel.virtAgree y ty hYCls hYTy hYInit
      have hSrEq : sSrc = sr' := eq_of_heq (Sigma.mk.inj (Option.some.inj (hRhoY.symm.trans hRhoY'))).2
      subst hSrEq
      have hOA := unaddressed_ownerAccess_shared (memory := mem) (ty := ty)
        (hRel.noVirtAddrMem y hYCls) hRel.ownBounded
      have hLoadY := virtual_loadValue_eq hYCls hYTy hYLive hYInit (hRel.noVirtMovedMem y · hYCls)
      have hReadMem : mem.readValue q (ty := ty) (.copy ⟨⟨y, []⟩, .virtual⟩) = some (val, q) := by
        unfold Memory.readValue; simp [hCopy, hOA, hLoadY, hValY]
      let stored : MemoryRegisters language profile := { q with
        initialized := if q.initialized.contains x then q.initialized else x :: q.initialized
        virtualValues := (x, val) :: AList.erase q.virtualValues x }
      have hWrites := mem_write_virtual_only (mem := mem) (val := val) hXCls hXTy hXLive
        (hRel.noVirtAddrMem x hXCls) (hRel.noVirtMovedMem x · hXCls) hRel.ownBounded hXWritePerm
      have hStoredInitX : x ∈ stored.initialized := by
        dsimp only [stored]; split
        · rename_i hc; exact List.contains_iff_mem.mp hc
        · exact List.mem_cons_self
      refine ⟨val, q, stored, hReadMem, hWrites, R.of_checkpoint ?_, hRel.effectsEq.symm⟩
      exact {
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
        matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
        initNodupMem := by
          dsimp only [stored, MemoryRegisters.advance]
          split
          · exact hRel.initNodupMem
          · rename_i hnc
            exact List.nodup_cons.mpr ⟨fun hm => hnc (List.contains_iff_mem.mpr hm), hRel.initNodupMem⟩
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
          have hNeX := hXNotMat p hp
          dsimp only [stored, MemoryRegisters.advance]
          split
          · exact hRel.matInitAgree p hp
          · simp only [List.mem_cons, hNeX, false_or, hRel.matInitAgree p hp]
        regLiveValid := hRel.regLiveValid
        virtAgree := fun z zTy hz hTy hzInit => by
          by_cases hZX : z = x
          · subst hZX
            have hTyEq : ty = zTy := Option.some.inj (hXTy.symm.trans hTy)
            subst hTyEq
            refine ⟨sSrc, by simp [updateRho], ?_⟩
            cases sSrc with
            | literal l =>
              dsimp only [stored, MemoryRegisters.advance]
              rw [alist_lookup_cons_eq, ← hValY]; exact hMatchY
            | value reg =>
              obtain ⟨h1, h2, h3, h4⟩ := hMatchY
              refine ⟨h1, h2, h3, ?_⟩
              dsimp only [stored, MemoryRegisters.advance]
              rw [alist_lookup_cons_eq, ← hValY]; exact h4
          · have hzInit0 : z ∈ q.initialized := by
              dsimp only [stored, MemoryRegisters.advance] at hzInit
              split at hzInit
              · exact hzInit
              · rcases List.mem_cons.mp hzInit with hEq | hTail
                · exact absurd hEq hZX
                · exact hTail
            obtain ⟨srZ, hRhoZ, hMatchZ⟩ := hRel.virtAgree z zTy hz hTy hzInit0
            refine ⟨srZ, by simp [updateRho, hZX, hRhoZ], ?_⟩
            cases srZ with
            | literal l =>
              dsimp only [stored, MemoryRegisters.advance]
              rw [alist_lookup_cons_ne (Ne.symm hZX), alist_lookup_erase_ne (Ne.symm hZX)]
              exact hMatchZ
            | value reg =>
              obtain ⟨h1, h2, h3, h4⟩ := hMatchZ
              refine ⟨h1, h2, h3, ?_⟩
              dsimp only [stored, MemoryRegisters.advance]
              rw [alist_lookup_cons_ne (Ne.symm hZX), alist_lookup_erase_ne (Ne.symm hZX)]
              exact h4
        pendingAgree := fun _ h => nomatch h
        pendingNodup := List.nodup_nil
        pendingDisjointRho := fun _ h => nomatch h
        linearOwned := fun w wTy hwTy hwLin hwInit => by
          rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨_, hp⟩ | ⟨z, hOwnZ, hZCls, hZTy, hZInit, hZRho⟩
          · cases hp
          · have hZNeX : z ≠ x := by
              intro hEq; subst hEq
              have hTyEq : ty = wTy := Option.some.inj (hXTy.symm.trans hZTy)
              subst hTyEq
              rw [hCopy] at hwLin; cases hwLin
            have hZStoredInit : z ∈ stored.advance.initialized := by
              dsimp only [stored, MemoryRegisters.advance]
              split
              · exact hZInit
              · exact List.mem_cons_of_mem _ hZInit
            refine Or.inr ⟨z, ?_, hZCls, hZTy, hZStoredInit, by simp [updateRho, hZNeX, hZRho]⟩
            cases sSrc with
            | literal _ => exact hOwnZ
            | value v =>
              have hWNeV : w ≠ v.id := by
                intro hEq; subst hEq
                have hTyEq : ty = wTy := Option.some.inj (hMatchY.1.symm.trans hwTy)
                subst hTyEq
                rw [hCopy] at hwLin; cases hwLin
              simp [updateOwner, hWNeV, hOwnZ]
        linearRhoOwner := fun z zTy reg hZCls hZTy hZLin hZInit hZRho => by
          have hZNeX : z ≠ x := by
            intro hEq; subst hEq
            have hTyEq : ty = zTy := Option.some.inj (hXTy.symm.trans hZTy)
            subst hTyEq
            rw [hCopy] at hZLin; cases hZLin
          simp only [updateRho, hZNeX, ↓reduceIte] at hZRho
          have hzInit0 : z ∈ q.initialized := by
            dsimp only [stored, MemoryRegisters.advance] at hZInit
            split at hZInit
            · exact hZInit
            · rcases List.mem_cons.mp hZInit with hEq | hTail
              · exact absurd hEq hZNeX
              · exact hTail
          have hOwnZ := hRel.linearRhoOwner z zTy reg hZCls hZTy hZLin hzInit0 hZRho
          cases sSrc with
          | literal _ => exact hOwnZ
          | value v =>
            obtain ⟨srZ, hRhoZ', hMatchZ⟩ := hRel.virtAgree z zTy hZCls hZTy hzInit0
            have hEqSr : SSARead.value reg = srZ :=
              eq_of_heq (Sigma.mk.inj (Option.some.inj (hZRho.symm.trans hRhoZ'))).2
            subst hEqSr
            have hRegNeV : reg.id ≠ v.id := by
              intro hEq
              have hTyEq : zTy = ty := Option.some.inj ((hEq ▸ hMatchZ.1).symm.trans hMatchY.1)
              subst hTyEq
              rw [hCopy] at hZLin; cases hZLin
            simp [updateOwner, hRegNeV, hOwnZ] }
  | virtualMove y _ hRhoY =>
    cases pending with
    | cons _ _ => cases hPendMatch
    | nil =>
      have hRel := R.to_checkpoint hR
      obtain ⟨⟨hYCls, hYTy, hYLive, hYInit, hLin⟩, val, hValY⟩ := hDef
      obtain ⟨sr', hRhoY', hMatchY⟩ := hRel.virtAgree y ty hYCls hYTy hYInit
      have hSrEq : sSrc = sr' := eq_of_heq (Sigma.mk.inj (Option.some.inj (hRhoY.symm.trans hRhoY'))).2
      subst hSrEq
      have hXNotInit : x ∉ q.initialized := fun hxIn => by
        have hCopy := (hXWritePerm hxIn).1; rw [hCopy] at hLin; cases hLin
      have hYNeX : y ≠ x := fun hEq => hXNotInit (hEq ▸ hYInit)
      have hYNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ y := by
        intro p hp hEq; rw [hEq, hYCls] at hp; cases hp
      have hNoAddrY : AList.lookup q.addressIds y = none := hRel.noVirtAddrMem y hYCls
      have hZeroY : AList.erase q.zeroValues y = q.zeroValues :=
        alist_erase_eq_self (fun v0 hm => hRel.noVirtZeroMem y v0 hm hYCls)
      obtain ⟨oY, hOwnMoveY⟩ := unaddressed_own_move_some (memory := mem) hLin hNoAddrY hRel.ownBounded
      have hLoadY := virtual_loadValue_eq hYCls hYTy hYLive hYInit (hRel.noVirtMovedMem y · hYCls)
      let afterRead : MemoryRegisters language profile := { q with
        initialized := q.initialized.erase y
        virtualValues := AList.erase q.virtualValues y }
      have hReadMem : mem.readValue q (ty := ty) (.move ⟨⟨y, []⟩, .virtual⟩) = some (val, afterRead) := by
        unfold Memory.readValue
        simp only [hOwnMoveY, hLoadY, hValY, List.isEmpty_nil, Bool.not_true,
          Bool.false_eq_true, ↓reduceIte, bind, Option.bind, pure, Option.some.injEq,
          Prod.mk.injEq, true_and]
        cases q with
        | mk frame bytes callers effects ownership nextAddr exh =>
          cases frame with
          | mk fr blk pc vv mat lv init zv aIds mf =>
            simp only [afterRead, MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and, and_true]
            refine ⟨by simpa using hZeroY, ?_⟩
            change (match AList.lookup aIds y with | none => ownership | some _ => _) = ownership
            rw [hNoAddrY]
      have hXNotInitAfter : x ∉ afterRead.initialized :=
        fun hIn => hXNotInit ((readValue_initialized_subset hReadMem).1 x hIn)
      let stored : MemoryRegisters language profile := { afterRead with
        initialized := if afterRead.initialized.contains x then afterRead.initialized else x :: afterRead.initialized
        virtualValues := (x, val) :: AList.erase afterRead.virtualValues x }
      have hWrites := mem_write_virtual_only (mem := mem) (q := afterRead) (val := val)
        hXCls hXTy hXLive (hRel.noVirtAddrMem x hXCls) (hRel.noVirtMovedMem x · hXCls)
        hRel.ownBounded (fun hIn => absurd hIn hXNotInitAfter)
      have hStoredInitX : x ∈ stored.initialized := by
        dsimp only [stored]; split
        · rename_i hc; exact List.contains_iff_mem.mp hc
        · exact List.mem_cons_self
      have hStoredInitEq : stored.initialized = x :: q.initialized.erase y := by
        dsimp only [stored, afterRead]
        have hnc : (q.initialized.erase y).contains x = false := by
          cases hc : (q.initialized.erase y).contains x
          · rfl
          · exact absurd (List.contains_iff_mem.mp hc) hXNotInitAfter
        rw [hnc]; rfl
      refine ⟨val, afterRead, stored, hReadMem, hWrites, R.of_checkpoint ?_, hRel.effectsEq.symm⟩
      exact {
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
        matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
        initNodupMem := by
          change stored.initialized.Nodup
          rw [hStoredInitEq]
          exact List.nodup_cons.mpr ⟨hXNotInitAfter, hRel.initNodupMem.erase y⟩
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
          change p ∈ q'.initialized ↔ p ∈ stored.initialized
          rw [hStoredInitEq, List.mem_cons, List.mem_erase_of_ne (hYNotMat p hp)]
          simp only [hXNotMat p hp, false_or, hRel.matInitAgree p hp]
        regLiveValid := hRel.regLiveValid
        virtAgree := fun z zTy hz hTy hzInit => by
          change z ∈ stored.initialized at hzInit
          rw [hStoredInitEq] at hzInit
          by_cases hZX : z = x
          · subst hZX
            have hTyEq : ty = zTy := Option.some.inj (hXTy.symm.trans hTy)
            subst hTyEq
            refine ⟨sSrc, by simp [updateRho], ?_⟩
            cases sSrc with
            | literal l =>
              dsimp only [stored, MemoryRegisters.advance]
              rw [alist_lookup_cons_eq, ← hValY]; exact hMatchY
            | value reg =>
              obtain ⟨h1, h2, h3, h4⟩ := hMatchY
              refine ⟨h1, h2, h3, ?_⟩
              dsimp only [stored, MemoryRegisters.advance]
              rw [alist_lookup_cons_eq, ← hValY]; exact h4
          · rcases List.mem_cons.mp hzInit with hEq | hTail
            · exact absurd hEq hZX
            · have hZNeY : z ≠ y := fun hEq => List.Nodup.not_mem_erase hRel.initNodupMem (hEq ▸ hTail)
              have hzInit0 := (List.mem_erase_of_ne hZNeY).mp hTail
              obtain ⟨srZ, hRhoZ, hMatchZ⟩ := hRel.virtAgree z zTy hz hTy hzInit0
              refine ⟨srZ, by simp [updateRho, hZX, hZNeY, hRhoZ], ?_⟩
              cases srZ with
              | literal l =>
                dsimp only [stored, afterRead, MemoryRegisters.advance]
                rw [alist_lookup_cons_ne (Ne.symm hZX), alist_lookup_erase_ne (Ne.symm hZX),
                  alist_lookup_erase_ne hZNeY.symm]
                exact hMatchZ
              | value reg =>
                obtain ⟨h1, h2, h3, h4⟩ := hMatchZ
                refine ⟨h1, h2, h3, ?_⟩
                dsimp only [stored, afterRead, MemoryRegisters.advance]
                rw [alist_lookup_cons_ne (Ne.symm hZX), alist_lookup_erase_ne (Ne.symm hZX),
                  alist_lookup_erase_ne hZNeY.symm]
                exact h4
        pendingAgree := fun _ h => nomatch h
        pendingNodup := List.nodup_nil
        pendingDisjointRho := fun _ h => nomatch h
        linearOwned := fun w wTy hwTy hwLin hwInit => by
          rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨_, hp⟩ | ⟨z, hOwnZ, hZCls, hZTy, hZInit, hZRho⟩
          · cases hp
          · cases sSrc with
            | literal l =>
              have hZNeY : z ≠ y := by
                intro hEq; subst hEq
                have hInj := Option.some.inj (hRhoY.symm.trans hZRho)
                cases (Sigma.mk.inj hInj).1
                cases eq_of_heq (Sigma.mk.inj hInj).2
              have hZNeX : z ≠ x := fun hEq => hXNotInit (hEq ▸ hZInit)
              have hZStored : z ∈ stored.advance.initialized := by
                change z ∈ stored.initialized
                rw [hStoredInitEq]
                exact List.mem_cons_of_mem _ ((List.mem_erase_of_ne hZNeY).mpr hZInit)
              exact Or.inr ⟨z, hOwnZ, hZCls, hZTy, hZStored, by simp [updateRho, hZNeX, hZNeY, hZRho]⟩
            | value v =>
              by_cases hWV : w = v.id
              · subst hWV
                have hTyEq : ty = wTy := Option.some.inj (hMatchY.1.symm.trans hwTy)
                subst hTyEq
                exact Or.inr ⟨x, by simp [updateOwner], hXCls, hXTy, hStoredInitX, by simp [updateRho]⟩
              · have hZNeY : z ≠ y := by
                  intro hEq; subst hEq
                  have hInj := Option.some.inj (hRhoY.symm.trans hZRho)
                  cases (Sigma.mk.inj hInj).1
                  have hVeq := SSAValue.mk.inj (SSARead.value.inj (eq_of_heq (Sigma.mk.inj hInj).2))
                  exact hWV hVeq.symm
                have hZNeX : z ≠ x := fun hEq => hXNotInit (hEq ▸ hZInit)
                have hZStored : z ∈ stored.advance.initialized := by
                  change z ∈ stored.initialized
                  rw [hStoredInitEq]
                  exact List.mem_cons_of_mem _ ((List.mem_erase_of_ne hZNeY).mpr hZInit)
                exact Or.inr ⟨z, by simp [updateOwner, hWV, hOwnZ], hZCls, hZTy, hZStored,
                  by simp [updateRho, hZNeX, hZNeY, hZRho]⟩
        linearRhoOwner := fun z zTy reg hZCls hZTy hZLin hZInit hZRho => by
          change z ∈ stored.initialized at hZInit
          rw [hStoredInitEq] at hZInit
          cases sSrc with
          | literal l =>
            by_cases hZX : z = x
            · subst hZX
              simp only [updateRho, ↓reduceIte, Option.some.injEq] at hZRho
              cases (Sigma.mk.inj hZRho).1
              cases eq_of_heq (Sigma.mk.inj hZRho).2
            · rcases List.mem_cons.mp hZInit with hEq | hTail
              · exact absurd hEq hZX
              · have hZNeY : z ≠ y := fun hEq => List.Nodup.not_mem_erase hRel.initNodupMem (hEq ▸ hTail)
                simp only [updateRho, hZX, hZNeY, ↓reduceIte] at hZRho
                exact hRel.linearRhoOwner z zTy reg hZCls hZTy hZLin
                  ((List.mem_erase_of_ne hZNeY).mp hTail) hZRho
          | value v =>
            by_cases hZX : z = x
            · subst hZX
              simp only [updateRho, ↓reduceIte, Option.some.injEq] at hZRho
              have hTyEq : ty = zTy := (Sigma.mk.inj hZRho).1
              subst hTyEq
              have hRegEq : reg = v := (SSARead.value.inj (eq_of_heq (Sigma.mk.inj hZRho).2)).symm
              subst hRegEq
              simp [updateOwner]
            · rcases List.mem_cons.mp hZInit with hEq | hTail
              · exact absurd hEq hZX
              · have hZNeY : z ≠ y := fun hEq => List.Nodup.not_mem_erase hRel.initNodupMem (hEq ▸ hTail)
                simp only [updateRho, hZX, hZNeY, ↓reduceIte] at hZRho
                have hOwnZ := hRel.linearRhoOwner z zTy reg hZCls hZTy hZLin
                  ((List.mem_erase_of_ne hZNeY).mp hTail) hZRho
                have hOwnV := hRel.linearRhoOwner y ty v hYCls hYTy hLin hYInit hRhoY
                have hRegNeV : reg.id ≠ v.id := fun hEq =>
                  hZNeY (Option.some.inj (hOwnZ.symm.trans (hEq ▸ hOwnV)))
                simp [updateOwner, hRegNeV, hOwnZ] }
  | materializedLoad mode p v hFreshRho hFreshOwn =>
    cases pending with
    | nil => cases hPendMatch
    | cons e pRest =>
      cases pRest with
      | cons _ _ => cases hPendMatch.2.2
      | nil =>
        cases e with
        | mk eTy ePair =>
          obtain ⟨eV, eVal⟩ := ePair
          obtain ⟨hTyE, hVE, _⟩ := hPendMatch
          subst hTyE hVE
          obtain ⟨qMid, preVals, hPre, hVals, hRel⟩ := hR
          simp only [extractLoadPreOps, Memory.readOperands, bind, Option.bind, pure] at hPre
          cases hRead1 : mem.readValue q (mode.toMemoryRead ⟨p, .materialized⟩) with
          | none => simp [hRead1] at hPre
          | some pair =>
            obtain ⟨val, afterRead⟩ := pair
            simp only [hRead1, Option.some.injEq, Prod.mk.injEq] at hPre
            obtain ⟨rfl, rfl⟩ := hPre
            simp only [List.map_cons, List.map_nil, List.cons.injEq, and_true] at hVals
            subst hVals
            have hFrameAfter : afterRead.frame = q.frame := (readValue_frame_effects_inst hRead1).1
            have hLiveAfter : x ∈ afterRead.live := (readValue_initialized_subset hRead1).2.1 ▸ hXLive
            have hXClsAfter : mem.classAt afterRead.frame x = some .virtual := hFrameAfter ▸ hXCls
            have hXTyAfter : mem.rootType afterRead.frame x = some eTy := hFrameAfter ▸ hXTy
            have hXWritePermAfter : x ∈ afterRead.initialized →
                language.operands.isCopy eTy = true ∧
                ((AList.lookup mem.mutableLocals afterRead.frame).getD []).contains x = true := by
              intro hIn
              rw [hFrameAfter]
              exact hXWritePerm ((readValue_initialized_subset hRead1).1 x hIn)
            let stored : MemoryRegisters language profile := { afterRead with
              initialized := if afterRead.initialized.contains x then afterRead.initialized else x :: afterRead.initialized
              virtualValues := (x, eVal) :: AList.erase afterRead.virtualValues x }
            have hWrites := mem_write_virtual_only (mem := mem) (q := afterRead) (val := eVal)
              hXClsAfter hXTyAfter hLiveAfter
              (hRel.noVirtAddrMem x hXClsAfter) (hRel.noVirtMovedMem x · hXClsAfter)
              hRel.ownBounded hXWritePermAfter
            have hStoredInitX : x ∈ stored.initialized := by
              dsimp only [stored]; split
              · rename_i hc; exact List.contains_iff_mem.mp hc
              · exact List.mem_cons_self
            obtain ⟨hVTy, hVLive, hVInit, hVVal⟩ := hRel.pendingAgree ⟨eTy, eV, eVal⟩ List.mem_cons_self
            have hXNotMatAfter : ∀ p0, mem.classAt afterRead.frame p0 = some .materialized → p0 ≠ x := by
              intro p0 hp0 hEq; rw [hEq, hXClsAfter] at hp0; cases hp0
            refine ⟨eVal, afterRead, stored, rfl, hWrites, R.of_checkpoint ?_, hRel.effectsEq.symm⟩
            exact {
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
              matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
              initNodupMem := by
                dsimp only [stored, MemoryRegisters.advance]
                split
                · exact hRel.initNodupMem
                · rename_i hnc
                  exact List.nodup_cons.mpr ⟨fun hm => hnc (List.contains_iff_mem.mpr hm), hRel.initNodupMem⟩
              initNodupReg := hRel.initNodupReg
              ownBounded := hRel.ownBounded
              noVirtAddrMem := hRel.noVirtAddrMem
              noVirtAddrReg := hRel.noVirtAddrReg
              noVirtMovedMem := hRel.noVirtMovedMem
              noVirtMovedReg := hRel.noVirtMovedReg
              noVirtZeroMem := hRel.noVirtZeroMem
              noVirtZeroReg := hRel.noVirtZeroReg
              matLiveAgree := hRel.matLiveAgree
              matInitAgree := fun p0 hp0 => by
                have hNeX := hXNotMatAfter p0 hp0
                dsimp only [stored, MemoryRegisters.advance]
                split
                · exact hRel.matInitAgree p0 hp0
                · simp only [List.mem_cons, hNeX, false_or, hRel.matInitAgree p0 hp0]
              regLiveValid := hRel.regLiveValid
              virtAgree := fun z zTy hz hTy hzInit => by
                by_cases hZX : z = x
                · subst hZX
                  have hTyEq : eTy = zTy := Option.some.inj (hXTyAfter.symm.trans hTy)
                  subst hTyEq
                  refine ⟨.value eV, by simp [updateRho], hVTy, hVLive, hVInit, ?_⟩
                  dsimp only [stored, MemoryRegisters.advance]
                  rw [alist_lookup_cons_eq, hVVal]
                · have hzInit0 : z ∈ afterRead.initialized := by
                    dsimp only [stored, MemoryRegisters.advance] at hzInit
                    split at hzInit
                    · exact hzInit
                    · rcases List.mem_cons.mp hzInit with hEq | hTail
                      · exact absurd hEq hZX
                      · exact hTail
                  obtain ⟨srZ, hRhoZ, hMatchZ⟩ := hRel.virtAgree z zTy hz hTy hzInit0
                  refine ⟨srZ, by simp [updateRho, hZX, hRhoZ], ?_⟩
                  cases srZ with
                  | literal l =>
                    dsimp only [stored, MemoryRegisters.advance]
                    rw [alist_lookup_cons_ne (Ne.symm hZX), alist_lookup_erase_ne (Ne.symm hZX)]
                    exact hMatchZ
                  | value reg =>
                    obtain ⟨h1, h2, h3, h4⟩ := hMatchZ
                    refine ⟨h1, h2, h3, ?_⟩
                    dsimp only [stored, MemoryRegisters.advance]
                    rw [alist_lookup_cons_ne (Ne.symm hZX), alist_lookup_erase_ne (Ne.symm hZX)]
                    exact h4
              pendingAgree := fun _ h => nomatch h
              pendingNodup := List.nodup_nil
              pendingDisjointRho := fun _ h => nomatch h
              linearOwned := fun w wTy hwTy hwLin hwInit => by
                by_cases hWV : w = eV.id
                · subst hWV
                  have hTyEq : eTy = wTy := Option.some.inj (hVTy.symm.trans hwTy)
                  subst hTyEq
                  exact Or.inr ⟨x, by simp [updateOwner], hXClsAfter, hXTyAfter, hStoredInitX,
                    by simp [updateRho]⟩
                · rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨v0, hp⟩ | ⟨z, hOwnZ, hZCls, hZTy, hZInit, hZRho⟩
                  · have hEq := List.mem_singleton.mp hp
                    have hTyEq : wTy = eTy := (Sigma.mk.inj hEq).1
                    subst hTyEq
                    have hIdEq := congrArg SSAValue.id (Prod.mk.inj (eq_of_heq (Sigma.mk.inj hEq).2)).1
                    exact absurd hIdEq hWV
                  · have hZNeX : z ≠ x := by
                      intro hEq; subst hEq
                      have hTyEq : eTy = wTy := Option.some.inj (hXTyAfter.symm.trans hZTy)
                      subst hTyEq
                      have hCopy := (hXWritePermAfter hZInit).1
                      rw [hCopy] at hwLin; cases hwLin
                    have hZStoredInit : z ∈ stored.advance.initialized := by
                      dsimp only [stored, MemoryRegisters.advance]
                      split
                      · exact hZInit
                      · exact List.mem_cons_of_mem _ hZInit
                    exact Or.inr ⟨z, by simp [updateOwner, hWV, hOwnZ], hZCls, hZTy, hZStoredInit,
                      by simp [updateRho, hZNeX, hZRho]⟩
              linearRhoOwner := fun z zTy reg hZCls hZTy hZLin hZInit hZRho => by
                by_cases hZX : z = x
                · subst hZX
                  simp only [updateRho, ↓reduceIte, Option.some.injEq] at hZRho
                  have hTyEq : eTy = zTy := (Sigma.mk.inj hZRho).1
                  subst hTyEq
                  have hRegEq : reg = eV := (SSARead.value.inj (eq_of_heq (Sigma.mk.inj hZRho).2)).symm
                  subst hRegEq
                  simp [updateOwner]
                · simp only [updateRho, hZX, ↓reduceIte] at hZRho
                  have hzInit0 : z ∈ afterRead.initialized := by
                    dsimp only [stored, MemoryRegisters.advance] at hZInit
                    split at hZInit
                    · exact hZInit
                    · rcases List.mem_cons.mp hZInit with hEq | hTail
                      · exact absurd hEq hZX
                      · exact hTail
                  have hRegNe : reg.id ≠ eV.id :=
                    hRel.pendingDisjointRho ⟨eTy, eV, eVal⟩ List.mem_cons_self z ⟨zTy, .value reg⟩ hZRho
                  simp [updateOwner, hRegNe, hRel.linearRhoOwner z zTy reg hZCls hZTy hZLin hzInit0 hZRho] }

/-- **Theorem 2a (Zero-instruction `InstRenames.bindVirtual` source-only stutter)**:
`Memory` executes `.bind ⟨⟨x, []⟩, .virtual⟩ mSrc` while `RegView` takes **zero additional
instructions** (pure source stutter for `literal`/`virtualCopy`/`virtualMove`, or completing
a single pending synthetic `.load` stutter for `materializedLoad`). -/
theorem bind_virtual_zero_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
    {q q' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {ty : language.operands.Ty} {x : PlaceId}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {pending : Pending language.operands.Ty language.operands.Val}
    (hR : R mem rv base rho0 own0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hReadRen : ReadRenames fn blk instIdx 0 rho0 own0 mSrc loads sSrc rho1 own1)
    (hDef : SourceReadDefined mem q mSrc)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) :
    ∃ q₁,
      mem.InstructionStepWith q q₁ false false (.bind ⟨⟨x, []⟩, .virtual⟩ mSrc) false ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, sSrc⟩))
        (match sSrc with
         | .value v => updateOwner own1 v.id (some x)
         | .literal _ => own1)
        [] [] q₁ q' ∧
      q₁.effects = q'.effects := by
  obtain ⟨val, afterRead, stored, hReadMem, hWrites, hR', hEff⟩ :=
    virtual_zero_write_core hR hPendMatch hReadRen hDef hXCls hXTy hXLive hXWritePerm
  exact ⟨stored.advance, ⟨val, afterRead, stored, hReadMem, hWrites, rfl⟩, hR', hEff⟩

/-- **Theorem 2b (Zero-instruction `InstRenames.assignVirtual` source-only stutter)**:
same as `bind_virtual_zero_simulates` for `.assign ⟨⟨x, []⟩, .virtual⟩ mSrc`. -/
theorem assign_virtual_zero_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
    {q q' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {ty : language.operands.Ty} {x : PlaceId}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {pending : Pending language.operands.Ty language.operands.Val}
    (hR : R mem rv base rho0 own0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hReadRen : ReadRenames fn blk instIdx 0 rho0 own0 mSrc loads sSrc rho1 own1)
    (hDef : SourceReadDefined mem q mSrc)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) :
    ∃ q₁,
      mem.InstructionStepWith q q₁ false false (.assign ⟨⟨x, []⟩, .virtual⟩ mSrc) false ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, sSrc⟩))
        (match sSrc with
         | .value v => updateOwner own1 v.id (some x)
         | .literal _ => own1)
        [] [] q₁ q' ∧
      q₁.effects = q'.effects := by
  obtain ⟨val, afterRead, stored, hReadMem, hWrites, hR', hEff⟩ :=
    virtual_zero_write_core hR hPendMatch hReadRen hDef hXCls hXTy hXLive hXWritePerm
  exact ⟨stored.advance, ⟨val, afterRead, stored, hReadMem, hWrites, rfl⟩, hR', hEff⟩

/-- Operand readiness predicate for mixed virtual/materialized/literal operands along a
left-to-right `Memory.readArgs` walk. -/
def OperandReady (mem : Memory lang profile) (q : MemoryRegisters language profile)
    {ty : language.operands.Ty} : MemoryRead language.operands.Ty lang.literal ty → Prop
  | .literal _ => True
  | .copy pl =>
      match pl.storage with
      | .virtual => VirtualReadReady mem q (.copy pl)
      | .materialized => mem.classAt q.frame pl.logical.root = some .materialized
  | .move pl =>
      match pl.storage with
      | .virtual => VirtualReadReady mem q (.move pl)
      | .materialized => mem.classAt q.frame pl.logical.root = some .materialized

/-- **Theorem 2c (Explicit `InstRenames.bindVirtualExplicit` step — connected to `SpikeSSAInst.bind`)**:
Simulates `.located orig (.bind (register base v) (registerRead base sSrc))` — supporting
ALL 4 `ReadRenames` cases (including consuming a pending synthetic `.load`!), actual-state
`hXWritePerm : x ∈ q.initialized → Copy ∧ mutable` (Item 1), immutable linear destinations,
and explicit linear register-to-register moves (Item 8). -/
theorem bind_virtual_explicit_step_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
    {q q' q'' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat} {orig : Origin}
    {ty : language.operands.Ty} {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {pending : Pending language.operands.Ty language.operands.Val}
    (hCompat : FrameCompat mem rv q.frame base)
    (hR : R mem rv base rho0 own0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hReadRen : ReadRenames fn blk instIdx 0 rho0 own0 mSrc loads sSrc rho1 own1)
    (hReady : OperandReady mem q mSrc)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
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
  obtain ⟨val, afterRead', stored', hRead', hParam, rfl⟩ := hStep
  simp only [Bool.false_or, ↓reduceIte] at hParam
  have hFinish : ∀ afterRead,
      mem.readValue q mSrc = some (val, afterRead) →
      StateRel mem rv base rho1 own1 [] afterRead afterRead' →
      afterRead.frame = q.frame →
      afterRead'.frame = q'.frame →
      (∀ r, r ∈ afterRead.live ↔ r ∈ q.live) →
      ∃ q₁,
        mem.InstructionStepWith q q₁ false false (.bind ⟨⟨x, []⟩, .virtual⟩ mSrc) false ∧
        R mem rv base
          (updateRho rho1 x (some ⟨ty, .value v⟩))
          (updateOwner own1 v.id (some x))
          [] [] q₁ stored'.advance ∧
        q₁.effects = stored'.advance.effects := by
    intro afterRead hReadMem hRelAfter hFMem hFReg hLiveIff
    have hCompatAfter : FrameCompat mem rv afterRead.frame base := hFMem ▸ hCompat
    obtain ⟨stored, hWrites, hRelStored, _, _⟩ :=
      write_virtual_simulates hCompatAfter hRelAfter
        (hFMem ▸ hXCls) (hFMem ▸ hXTy) ((hLiveIff x).mpr hXLive)
        (by intro hIn; rw [hFMem]; exact hXWritePerm ((readValue_initialized_subset hReadMem).1 x hIn))
        (hFReg ▸ hRegVirt) hNonInt hParam
    exact ⟨stored.advance, ⟨val, afterRead, stored, hReadMem, hWrites, rfl⟩,
      R.of_checkpoint hRelStored.advance_both, hRelStored.effectsEq.symm⟩
  cases hReadRen with
  | literal lit =>
    cases pending with
    | cons _ _ => cases hPendMatch
    | nil =>
      have hRel := R.to_checkpoint hR
      obtain ⟨afterRead, hReadMem, hRelAfter, hFMem, _, hFReg, _, _, hLiveIff⟩ :=
        readValue_virtual_simulates (fn := fn) (blk := blk) (instIdx := instIdx) (opIdx := 0)
          hCompat hRel (.literal lit) trivial hRead'
      exact hFinish afterRead hReadMem hRelAfter hFMem hFReg hLiveIff
  | virtualCopy y _ hRho =>
    cases pending with
    | cons _ _ => cases hPendMatch
    | nil =>
      have hRel := R.to_checkpoint hR
      obtain ⟨afterRead, hReadMem, hRelAfter, hFMem, _, hFReg, _, _, hLiveIff⟩ :=
        readValue_virtual_simulates (fn := fn) (blk := blk) (instIdx := instIdx) (opIdx := 0)
          hCompat hRel (.virtualCopy y sSrc hRho) hReady hRead'
      exact hFinish afterRead hReadMem hRelAfter hFMem hFReg hLiveIff
  | virtualMove y _ hRho =>
    cases pending with
    | cons _ _ => cases hPendMatch
    | nil =>
      have hRel := R.to_checkpoint hR
      obtain ⟨afterRead, hReadMem, hRelAfter, hFMem, _, hFReg, _, _, hLiveIff⟩ :=
        readValue_virtual_simulates (fn := fn) (blk := blk) (instIdx := instIdx) (opIdx := 0)
          hCompat hRel (.virtualMove y sSrc hRho) hReady hRead'
      exact hFinish afterRead hReadMem hRelAfter hFMem hFReg hLiveIff
  | materializedLoad mode p vTmp hFreshRho hFreshOwn =>
    cases pending with
    | nil => cases hPendMatch
    | cons e pRest =>
      cases pRest with
      | cons _ _ => cases hPendMatch.2.2
      | nil =>
        cases e with
        | mk eTy ePair =>
          obtain ⟨eV, eVal⟩ := ePair
          obtain ⟨hTyE, hVE, _⟩ := hPendMatch
          subst hTyE hVE
          obtain ⟨qMid, preVals, hPre, hVals, hRel⟩ := hR
          simp only [extractLoadPreOps, Memory.readOperands, bind, Option.bind, pure] at hPre
          cases hRead1 : mem.readValue q (mode.toMemoryRead ⟨p, .materialized⟩) with
          | none => simp [hRead1] at hPre
          | some pair =>
            obtain ⟨vPre, afterRead⟩ := pair
            simp only [hRead1, Option.some.injEq, Prod.mk.injEq] at hPre
            obtain ⟨rfl, rfl⟩ := hPre
            simp only [List.map_cons, List.map_nil, List.cons.injEq, and_true] at hVals
            subst hVals
            have hFMem : afterRead.frame = q.frame := (readValue_frame_effects_inst hRead1).1
            obtain ⟨hValEq, hRelAfter, hFReg, _, _⟩ :=
              readValue_pending_simulates (pendL := []) (pendR := [])
                (hFMem ▸ hCompat) hRel hRead'
            subst hValEq
            have hLiveIff : ∀ r, r ∈ afterRead.live ↔ r ∈ q.live := fun r => by
              rw [(readValue_initialized_subset hRead1).2.1]
            exact hFinish afterRead hRead1 hRelAfter hFMem hFReg hLiveIff

/-- Same as `bind_virtual_explicit_step_simulates` for `InstRenames.assignVirtualExplicit`. -/
theorem assign_virtual_explicit_step_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
    {q q' q'' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat} {orig : Origin}
    {ty : language.operands.Ty} {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {pending : Pending language.operands.Ty language.operands.Val}
    (hCompat : FrameCompat mem rv q.frame base)
    (hR : R mem rv base rho0 own0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hReadRen : ReadRenames fn blk instIdx 0 rho0 own0 mSrc loads sSrc rho1 own1)
    (hReady : OperandReady mem q mSrc)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual)
    (hNonInt : DefNonInterfering rho1 own1 x v.id)
    (hStep : rv.opStep q' q''
      (.located orig (.bind (BIR.register base v) (BIR.registerRead base sSrc))) false) :
    ∃ q₁,
      mem.InstructionStepWith q q₁ false false (.assign ⟨⟨x, []⟩, .virtual⟩ mSrc) false ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, .value v⟩))
        (updateOwner own1 v.id (some x))
        [] [] q₁ q'' ∧
      q₁.effects = q''.effects := by
  obtain ⟨q₁, hBind, hR', hEff⟩ :=
    bind_virtual_explicit_step_simulates hCompat hR hPendMatch hReadRen hReady
      hXCls hXTy hXLive hXWritePerm hRegVirt hNonInt hStep
  exact ⟨q₁, hBind, hR', hEff⟩

/-! ### Multi-Step Synthetic Load Prefix + Full Mixed-Operand `.op` Step Case -/

/-- Multi-step execution of a prefix of synthetic `.load` ops in `SpikeRegView`. -/
inductive ExecSyntheticLoads (rv : SpikeRegView lang profile) (base : Nat) :
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    MemoryRegisters language profile → MemoryRegisters language profile → Prop where
  | nil {q : MemoryRegisters language profile} : ExecSyntheticLoads rv base [] q q
  | load {site : CFGSite} {mode : ReadMode} {ty : language.operands.Ty}
      {dst : SSAValue language.operands.Ty ty} {src : Place language.operands.Ty ty}
      {rest : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {q0 q1 q2 : MemoryRegisters language profile} :
      rv.opStep q0 q1 (.synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)) false →
      ExecSyntheticLoads rv base rest q1 q2 →
      ExecSyntheticLoads rv base (.synthetic site (.load mode dst src) :: rest) q0 q2

/-- Static well-formedness of a synthetic `.load` prefix emitted by `ReadRenames` / `ArgsRename`:
every op is a materialized `.load` into a virtual register fresh from `rho` and pairwise distinct
from earlier loads in the prefix. -/
def LoadsWellFormed (mem : Memory lang profile) (rv : SpikeRegView lang profile)
    (fn : FnId) (base : Nat) (rho : Rho language.operands.Ty lang.literal) :
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) → List Nat → Prop
  | [], _ => True
  | .synthetic _ (.load _ dst src) :: rest, seen =>
      mem.classAt fn src.root = some .materialized ∧
      rv.metaView.classAt fn ⟨base + dst.id⟩ = some .virtual ∧
      (∀ x sr, rho x = some sr →
        match sr.2 with | .value v => v.id ≠ dst.id | .literal _ => True) ∧
      dst.id ∉ seen ∧
      LoadsWellFormed mem rv fn base rho rest (dst.id :: seen)
  | _ :: _, _ => False

theorem loadsWellFormed_isMatRead {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {fn : FnId} {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {seen : List Nat}
    (hWF : LoadsWellFormed mem rv fn base rho loads seen) :
    ∀ op ∈ extractLoadPreOps loads, IsMatRead mem fn op := by
  induction loads generalizing seen with
  | nil => intro _ h; cases h
  | cons a rest ih =>
    cases a with
    | located _ _ => cases hWF
    | synthetic _ s =>
      cases s with
      | transfer _ _ => cases hWF
      | load mode dst src =>
        obtain ⟨hMat, _, _, _, hRest⟩ := hWF
        intro op hop
        rcases List.mem_cons.mp hop with rfl | hTail
        · cases mode <;> exact ⟨rfl, hMat⟩
        · exact ih hRest op hTail

/-- Multi-step synthetic `.load` prefix simulation: executes `loads` on `RegView` while `Memory`
stutters at `q`, accumulating `extractLoadPreOps loads` and `pendNew` into `R`. -/
theorem synthetic_loads_prefix_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {ownerOf : OwnerMap}
    {preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {pending : Pending language.operands.Ty language.operands.Val}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {q q' q'' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hR : R mem rv base rho ownerOf preOps pending q q')
    (hWF : LoadsWellFormed mem rv q.frame base rho loads (pending.map fun e => e.2.1.id))
    (hExec : ExecSyntheticLoads rv base loads q' q'') :
    ∃ pendNew,
      R mem rv base rho ownerOf
        (preOps ++ extractLoadPreOps loads)
        (pending ++ pendNew)
        q q'' ∧
      PendingMatchesLoads loads pendNew ∧
      q''.effects = q'.effects ∧ q''.frame = q'.frame := by
  induction hExec generalizing preOps pending with
  | nil =>
    exact ⟨[], by simpa [extractLoadPreOps] using hR, trivial, rfl, rfl⟩
  | @load site mode ty dst src rest q0 q1 q2 hStep hRest ih =>
    obtain ⟨hMat, hRegVirt, hFreshRho, hFreshSeen, hWFRest⟩ := hWF
    have hFrame0 : q0.frame = q.frame := by
      obtain ⟨qMid, _, hPre, _, hRel⟩ := hR
      exact hRel.frameEq.trans (readOperands_frame hPre)
    have hFreshPend : ∀ e ∈ pending, e.2.1.id ≠ dst.id := fun e he hEq =>
      hFreshSeen (hEq ▸ List.mem_map.mpr ⟨e, he, rfl⟩)
    obtain ⟨val, hR1, hEff1, _, _⟩ :=
      synthetic_load_stutter_simulates hCompat hR hMat (hFrame0.symm ▸ hRegVirt)
        hFreshRho hFreshPend hStep
    have hFrame1 : q1.frame = q0.frame := by
      obtain ⟨qMid1, _, hPre1, _, hRel1⟩ := hR1
      exact (hRel1.frameEq.trans (readOperands_frame hPre1)).trans hFrame0.symm
    let pend1 : Pending language.operands.Ty language.operands.Val := pending ++ [⟨ty, dst, val⟩]
    have hSeenEq : ∀ w, (w ∈ (pend1.map fun e => e.2.1.id)) ↔
        (w ∈ dst.id :: (pending.map fun e => e.2.1.id)) := by
      intro w; simp [pend1, or_comm]
    have hWFRest' : LoadsWellFormed mem rv q.frame base rho rest
        (pend1.map fun e => e.2.1.id) := by
      have hMono : ∀ (ls : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))) (s1 s2 : List Nat),
          (∀ w, w ∈ s2 → w ∈ s1) →
          LoadsWellFormed mem rv q.frame base rho ls s1 →
          LoadsWellFormed mem rv q.frame base rho ls s2 := by
        intro ls
        induction ls with
        | nil => intro _ _ _ h; exact h
        | cons a tl ihM =>
          intro s1 s2 hSub hL
          cases a with
          | located _ _ => cases hL
          | synthetic _ s =>
            cases s with
            | transfer _ _ => cases hL
            | load _ d _ =>
              obtain ⟨h1, h2, h3, h4, h5⟩ := hL
              refine ⟨h1, h2, h3, fun hm => h4 (hSub _ hm), ihM _ _ ?_ h5⟩
              intro w hw
              rcases List.mem_cons.mp hw with rfl | hTail
              · exact List.mem_cons_self
              · exact List.mem_cons_of_mem _ (hSub _ hTail)
      exact hMono rest _ _ (fun w hw => (hSeenEq w).mp hw) hWFRest
    obtain ⟨pendTail, hR2, hPMTail, hEff2, hFrame2⟩ := ih hR1 hWFRest'
    refine ⟨⟨ty, dst, val⟩ :: pendTail, ?_, ⟨rfl, rfl, hPMTail⟩, hEff2.trans hEff1, hFrame2.trans hFrame1⟩
    simpa [extractLoadPreOps, List.append_assoc] using hR2

def decodeArgs (base : Nat) :
    {types : List language.operands.Ty} →
    Args (SSARead language.operands.Ty lang.literal) types →
    Args (MemoryRead language.operands.Ty lang.literal) types
  | _, .nil => .nil
  | _, .cons r rest => .cons (BIR.registerRead base r) (decodeArgs base rest)

/-- Mixed-operand readiness predicate along a left-to-right `Memory.readArgs` walk:
supports arbitrary interleavings of virtual `.copy`/`.move`, materialized `.copy`/`.move`,
and literal operands. -/
def MixedArgsReady (mem : Memory lang profile) :
    {types : List language.operands.Ty} →
    MemoryRegisters language profile →
    Args (MemoryRead language.operands.Ty lang.literal) types → Prop
  | _, _, .nil => True
  | _, q, .cons r rest =>
    OperandReady mem q r ∧
    ∀ v q1, mem.readValue q r = some (v, q1) → MixedArgsReady mem q1 rest

private theorem readOperands_mat_preserves_virtReady {mem : Memory lang profile}
    {preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s0 sMid : MemoryRegisters language profile} {vs : List language.operands.Val}
    {ty : language.operands.Ty} {r : MemoryRead language.operands.Ty lang.literal ty}
    (hInv0 : MemMicroInv mem s0)
    (hMatAll : ∀ op ∈ preOps, IsMatRead mem s0.frame op)
    (hPre : mem.readOperands preOps s0 = some (vs, sMid))
    (hReady : VirtualReadReady mem s0 r) :
    VirtualReadReady mem sMid r := by
  induction preOps generalizing s0 vs with
  | nil =>
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hPre
    obtain ⟨_, rfl⟩ := hPre
    exact hReady
  | cons hd tl ih =>
    simp only [Memory.readOperands, bind, Option.bind] at hPre
    cases h1 : mem.readValue s0 hd.2 with
    | none => simp [h1] at hPre
    | some p1 =>
      obtain ⟨v1, s1⟩ := p1
      simp only [h1] at hPre
      cases h2 : mem.readOperands tl s1 with
      | none => simp [h2] at hPre
      | some p2 =>
        obtain ⟨vt, sEnd⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at hPre
        obtain ⟨_, rfl⟩ := hPre
        have hMatHd := hMatAll hd List.mem_cons_self
        obtain ⟨hInv1, hF1, hL1, hVirt1⟩ := hInv0.of_mat_read hMatHd h1
        have hReady1 : VirtualReadReady mem s1 r := by
          cases r with
          | literal _ => trivial
          | copy pl =>
            obtain ⟨h1', h2', h3', h4', h5'⟩ := hReady
            exact ⟨hF1.symm ▸ h1', hF1.symm ▸ h2', hL1.symm ▸ h3', (hVirt1 _ h1').1.mpr h4', h5'⟩
          | move pl =>
            obtain ⟨h1', h2', h3', h4', h5'⟩ := hReady
            exact ⟨hF1.symm ▸ h1', hF1.symm ▸ h2', hL1.symm ▸ h3', (hVirt1 _ h1').1.mpr h4', h5'⟩
        exact ih hInv1 (fun op hop => hF1 ▸ hMatAll op (List.mem_cons_of_mem _ hop)) h2 hReady1

private theorem readOperands_mat_live_eq {mem : Memory lang profile}
    {preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s0 sMid : MemoryRegisters language profile} {vs : List language.operands.Val}
    (hInv0 : MemMicroInv mem s0)
    (hMatAll : ∀ op ∈ preOps, IsMatRead mem s0.frame op)
    (hPre : mem.readOperands preOps s0 = some (vs, sMid)) :
    sMid.live = s0.live := by
  induction preOps generalizing s0 vs with
  | nil =>
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hPre
    obtain ⟨_, rfl⟩ := hPre; rfl
  | cons hd tl ih =>
    simp only [Memory.readOperands, bind, Option.bind] at hPre
    cases h1 : mem.readValue s0 hd.2 with
    | none => simp [h1] at hPre
    | some p1 =>
      obtain ⟨v1, s1⟩ := p1
      simp only [h1] at hPre
      cases h2 : mem.readOperands tl s1 with
      | none => simp [h2] at hPre
      | some p2 =>
        obtain ⟨vt, sEnd⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at hPre
        obtain ⟨_, rfl⟩ := hPre
        obtain ⟨hInv1, hF1, hL1, _⟩ := hInv0.of_mat_read (hMatAll hd List.mem_cons_self) h1
        exact (ih hInv1 (fun op hop => hF1 ▸ hMatAll op (List.mem_cons_of_mem _ hop)) h2).trans hL1

/-- Full mixed-operand `readArgs` simulation: consumes ALL pending materialized loads and
interleaved virtual/literal reads (in ANY order!), draining `pending` to `[]` via
`readValue_pending_simulates` + `readValue_virtual_simulates` + `readOperands_commute_virt`. -/
theorem readArgs_mixed_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {fn : FnId} {blk : BlockId} {instIdx opIdx : Nat}
    {tys : List language.operands.Ty}
    {rho0 rhoEnd : Rho language.operands.Ty lang.literal} {own0 ownEnd : OwnerMap}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' afterReads' : MemoryRegisters language profile}
    {values : List language.operands.Val}
    (hCompat : FrameCompat mem rv q.frame base)
    (hInv0 : MemMicroInv mem q)
    (hMatLoads : ∀ op ∈ extractLoadPreOps loads, IsMatRead mem q.frame op)
    (hR : R mem rv base rho0 own0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hRen : ArgsRename fn blk instIdx opIdx rho0 own0 mArgs loads sArgs rhoEnd ownEnd)
    (hReady : MixedArgsReady mem q mArgs)
    (hRead' : rv.metaView.readArgs (decodeArgs base sArgs) q' = some (values, afterReads')) :
    ∃ afterReads,
      mem.readArgs mArgs q = some (values, afterReads) ∧
      StateRel mem rv base rhoEnd ownEnd [] afterReads afterReads' ∧
      afterReads.frame = q.frame ∧ afterReads'.frame = q'.frame ∧
      (∀ r, r ∈ afterReads.live ↔ r ∈ q.live) := by
  induction hRen generalizing q q' pending values with
  | nil =>
    cases pending with
    | cons _ _ => cases hPendMatch
    | nil =>
      have hRel := R.to_checkpoint hR
      simp only [decodeArgs, Memory.readArgs, Option.some.injEq, Prod.mk.injEq] at hRead' ⊢
      obtain ⟨rfl, rfl⟩ := hRead'
      exact ⟨q, ⟨rfl, rfl⟩, hRel, rfl, rfl, fun _ => Iff.rfl⟩
  | @cons opIdx ty tys rho0 rho1 rho2 own0 own1 own2 mArg mRest lHead lTail sArg sRest hHead hTail ih =>
    obtain ⟨pHead, pTail, rfl, hPMHead, hPMTail⟩ := PendingMatchesLoads.split_append hPendMatch
    rw [extractLoadPreOps_append] at hMatLoads hR
    have hMatTail : ∀ op ∈ extractLoadPreOps lTail, IsMatRead mem q.frame op :=
      fun op hop => hMatLoads op (List.mem_append_right _ hop)
    simp only [decodeArgs, Memory.readArgs, bind, Option.bind] at hRead' ⊢
    cases hr : rv.metaView.readValue q' (BIR.registerRead base sArg) with
    | none => simp [hr] at hRead'
    | some p =>
      obtain ⟨v, s1'⟩ := p
      simp only [hr] at hRead'
      cases ht : rv.metaView.readArgs (decodeArgs base sRest) s1' with
      | none => simp [ht] at hRead'
      | some p2 =>
        obtain ⟨vs, sEnd'⟩ := p2
        simp only [ht, pure, Option.some.injEq, Prod.mk.injEq] at hRead'
        obtain ⟨rfl, rfl⟩ := hRead'
        cases hHead with
        | literal lit =>
          cases pHead with
          | cons _ _ => cases hPMHead
          | nil =>
            obtain ⟨qMid, preVals, hPre, hVals, hRel⟩ := hR
            simp only [extractLoadPreOps, List.nil_append] at hPre hRel ⊢
            have hFMid : qMid.frame = q.frame := readOperands_frame hPre
            obtain ⟨qMid', hReadMid, hRel1, _, _, hF1', _, _, _⟩ :=
              readValue_virtual_simulates (fn := fn) (blk := blk) (instIdx := instIdx) (opIdx := opIdx)
                (hFMid ▸ hCompat) hRel (.literal lit) trivial hr
            obtain ⟨q1, hRead1, hPre1, hInv1, hF1⟩ :=
              readOperands_commute_virt (vRead := .literal lit) hInv0 hMatTail trivial hPre hReadMid
            have hR1 : R mem rv base rho0 own0 (extractLoadPreOps lTail) pTail q1 s1' :=
              ⟨qMid', preVals, hPre1, hVals, hRel1⟩
            have hLive1 : ∀ r, r ∈ q1.live ↔ r ∈ q.live := by
              simp only [Memory.readValue] at hRead1
              obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp hRead1
              cases eq; exact fun _ => Iff.rfl
            obtain ⟨sEnd, hReadRest, hRelEnd, hFEnd, hFEnd', hLiveEnd⟩ :=
              ih (hF1 ▸ hCompat) hInv1 (fun op hop => hF1 ▸ hMatTail op hop)
                hR1 hPMTail (hReady.2 v q1 hRead1) ht
            refine ⟨sEnd, by simp [hRead1, hReadRest], hRelEnd,
              hFEnd.trans hF1, hFEnd'.trans hF1', fun r => (hLiveEnd r).trans (hLive1 r)⟩
        | virtualCopy x _ hRho =>
          cases pHead with
          | cons _ _ => cases hPMHead
          | nil =>
            obtain ⟨qMid, preVals, hPre, hVals, hRel⟩ := hR
            simp only [extractLoadPreOps, List.nil_append] at hPre hRel ⊢
            have hFMid : qMid.frame = q.frame := readOperands_frame hPre
            have hReadyHead : VirtualReadReady mem q (ty := ty) (.copy ⟨⟨x, []⟩, .virtual⟩) := hReady.1
            have hVReadyMid := readOperands_mat_preserves_virtReady hInv0 hMatTail hPre hReadyHead
            obtain ⟨qMid', hReadMid, hRel1, _, _, hF1', _, _, _⟩ :=
              readValue_virtual_simulates (fn := fn) (blk := blk) (instIdx := instIdx) (opIdx := opIdx)
                (hFMid ▸ hCompat) hRel (.virtualCopy x sArg hRho) hVReadyMid hr
            have hVirtOp : IsVirtOrLitRead mem q.frame (ty := ty) (.copy ⟨⟨x, []⟩, .virtual⟩) :=
              ⟨rfl, rfl, hReadyHead.1⟩
            obtain ⟨q1, hRead1, hPre1, hInv1, hF1⟩ :=
              readOperands_commute_virt hInv0 hMatTail hVirtOp hPre hReadMid
            have hR1 : R mem rv base rho0 own0 (extractLoadPreOps lTail) pTail q1 s1' :=
              ⟨qMid', preVals, hPre1, hVals, hRel1⟩
            have hLive1 : ∀ r, r ∈ q1.live ↔ r ∈ q.live := by
              obtain rfl := ((Memory.copyRead_iff ..).mp hRead1).2.2.2; exact fun _ => Iff.rfl
            obtain ⟨sEnd, hReadRest, hRelEnd, hFEnd, hFEnd', hLiveEnd⟩ :=
              ih (hF1 ▸ hCompat) hInv1 (fun op hop => hF1 ▸ hMatTail op hop)
                hR1 hPMTail (hReady.2 v q1 hRead1) ht
            refine ⟨sEnd, by simp [hRead1, hReadRest], hRelEnd,
              hFEnd.trans hF1, hFEnd'.trans hF1', fun r => (hLiveEnd r).trans (hLive1 r)⟩
        | virtualMove x _ hRho =>
          cases pHead with
          | cons _ _ => cases hPMHead
          | nil =>
            obtain ⟨qMid, preVals, hPre, hVals, hRel⟩ := hR
            simp only [extractLoadPreOps, List.nil_append] at hPre hRel ⊢
            have hFMid : qMid.frame = q.frame := readOperands_frame hPre
            have hReadyHead : VirtualReadReady mem q (ty := ty) (.move ⟨⟨x, []⟩, .virtual⟩) := hReady.1
            have hVReadyMid := readOperands_mat_preserves_virtReady hInv0 hMatTail hPre hReadyHead
            obtain ⟨qMid', hReadMid, hRel1, _, _, hF1', _, _, _⟩ :=
              readValue_virtual_simulates (fn := fn) (blk := blk) (instIdx := instIdx) (opIdx := opIdx)
                (hFMid ▸ hCompat) hRel (.virtualMove x sArg hRho) hVReadyMid hr
            have hVirtOp : IsVirtOrLitRead mem q.frame (ty := ty) (.move ⟨⟨x, []⟩, .virtual⟩) :=
              ⟨rfl, rfl, hReadyHead.1⟩
            obtain ⟨q1, hRead1, hPre1, hInv1, hF1⟩ :=
              readOperands_commute_virt hInv0 hMatTail hVirtOp hPre hReadMid
            have hR1 : R mem rv base _ _ (extractLoadPreOps lTail) pTail q1 s1' :=
              ⟨qMid', preVals, hPre1, hVals, hRel1⟩
            have hLive1 : ∀ r, r ∈ q1.live ↔ r ∈ q.live := fun r => by
              rw [(readValue_initialized_subset hRead1).2.1]
            obtain ⟨sEnd, hReadRest, hRelEnd, hFEnd, hFEnd', hLiveEnd⟩ :=
              ih (hF1 ▸ hCompat) hInv1 (fun op hop => hF1 ▸ hMatTail op hop)
                hR1 hPMTail (hReady.2 v q1 hRead1) ht
            refine ⟨sEnd, by simp [hRead1, hReadRest], hRelEnd,
              hFEnd.trans hF1, hFEnd'.trans hF1', fun r => (hLiveEnd r).trans (hLive1 r)⟩
        | materializedLoad mode pSrc vTmp hFreshRho hFreshOwn =>
          cases pHead with
          | nil => cases hPMHead
          | cons e pHeadRest =>
            cases pHeadRest with
            | cons _ _ => cases hPMHead.2.2
            | nil =>
              obtain ⟨rfl, rfl, _⟩ := hPMHead
              obtain ⟨qMid, preVals, hPre, hVals, hRel⟩ := hR
              simp only [extractLoadPreOps, List.cons_append, List.nil_append,
                Memory.readOperands, bind, Option.bind] at hPre hVals hRel
              cases hRead1 : mem.readValue q (mode.toMemoryRead ⟨pSrc, .materialized⟩) with
              | none => simp [hRead1] at hPre
              | some pair1 =>
                obtain ⟨vHead, q1⟩ := pair1
                simp only [hRead1] at hPre
                cases hPreTail : mem.readOperands (extractLoadPreOps lTail) q1 with
                | none => simp [hPreTail] at hPre
                | some pair2 =>
                  obtain ⟨vsTail, qEnd⟩ := pair2
                  simp only [hPreTail, pure, Option.some.injEq, Prod.mk.injEq] at hPre
                  obtain ⟨rfl, rfl⟩ := hPre
                  simp only [List.map_cons, List.cons.injEq] at hVals
                  obtain ⟨hVHeadEq, hVsTailEq⟩ := hVals
                  have hFMid : qEnd.frame = q.frame :=
                    (readOperands_frame hPreTail).trans (readValue_frame_effects_inst hRead1).1
                  obtain ⟨hValEq, hRel1, hF1', _, _⟩ :=
                    readValue_pending_simulates (pendL := []) (pendR := pTail)
                      (hFMid ▸ hCompat) hRel hr
                  have hVEq : v = vHead := hValEq.trans hVHeadEq
                  subst hVEq
                  have hMatHead : IsMatRead mem q.frame ⟨e.1, mode.toMemoryRead ⟨pSrc, .materialized⟩⟩ :=
                    hMatLoads _ (List.mem_append_left _ List.mem_cons_self)
                  obtain ⟨hInv1, hF1, hL1, _⟩ := hInv0.of_mat_read hMatHead hRead1
                  have hR1 : R mem rv base rho0 own0 (extractLoadPreOps lTail) pTail q1 s1' :=
                    ⟨qEnd, vsTail, hPreTail, hVsTailEq, hRel1⟩
                  obtain ⟨sEnd, hReadRest, hRelEnd, hFEnd, hFEnd', hLiveEnd⟩ :=
                    ih (hF1 ▸ hCompat) hInv1 (fun op hop => hF1 ▸ hMatTail op hop)
                      hR1 hPMTail (hReady.2 v q1 hRead1) ht
                  refine ⟨sEnd, by simp [hReadRest], hRelEnd,
                    hFEnd.trans hF1, hFEnd'.trans hF1', fun r => by rw [hLiveEnd r, hL1]⟩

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
    (∀ r, r ∈ (Memory.prepareAddresses q mAddrs).live ↔ r ∈ q.live) ∧
    (Memory.prepareAddresses q mAddrs).initialized = q.initialized := by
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
    matKeysMat := fun e he => by rw [hFq]; exact hRel.matKeysMat e (hMq ▸ he)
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
    hFq, hFq', (fun r => by rw [hLq]), hIq⟩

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
    (hOwnChanged : Own.OwnIdsBounded changed.ownership) :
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
    matKeysMat := by first | exact hRel.matKeysMat | exact hRelAfter.matKeysMat | (intro e he; cases he) | (intro e he; simp_all)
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

/-- **Theorem 3a (Full `.op` consume step with mixed virtual/materialized/literal operands
and pending synthetic loads)**:
Consumes arbitrary pending loads `pending` (matching `loads` from `ArgsRename`) interleaved
with virtual `.copy`/`.move` and literal operands in any order, takes actual-state
`hXWritePerm : x ∈ q.initialized → Copy ∧ mutable` (Item 1 — supporting immutable and linear
destinations!), arbitrary materialized `addrs`, and `PreservesOwnIdsBounded`, returning to
checkpoint `R ... [] [] q₁ q''`. -/
theorem op_virtual_step_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
    {q q' q'' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat} {orig : Origin}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {pending : Pending language.operands.Ty language.operands.Val}
    {checks : List OperationCheck}
    {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem rv q.frame base)
    (hInv0 : MemMicroInv mem q)
    (hMatLoads : ∀ op ∈ extractLoadPreOps loads, IsMatRead mem q.frame op)
    (hR : R mem rv base rho0 own0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hArgsRen : ArgsRename fn blk instIdx 0 rho0 own0 mArgs loads sArgs rho1 own1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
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
  obtain ⟨values, afterReads', operands, result, effects, changed, stored',
    hRead', hNoTrap, hResolve', hOp', hAddrKeys', hParam, rfl⟩ := hStep
  simp only [Bool.false_or, ↓reduceIte] at hParam
  obtain ⟨afterReads, hReadMem, hRelReads, hFReads, hFReads', hLiveReads⟩ :=
    readArgs_mixed_simulates hCompat hInv0 hMatLoads hR hPendMatch hArgsRen hArgsReady hRead'
  have hCompatReads : FrameCompat mem rv afterReads.frame base := hFReads ▸ hCompat
  have hMatReads : ∀ p ∈ addrs, mem.classAt afterReads.frame p.2.root = some .materialized :=
    fun p hp => hFReads ▸ hMatAddrs p hp
  obtain ⟨hRelPrep, hFPrep, hFPrep', hLivePrep, hInitPrep⟩ :=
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
  have hOwnChanged : Own.OwnIdsBounded changed.ownership :=
    hPresOwn _ _ _ _ _ _ _ _ _ _ _ hOp' hRelPrep.ownBounded
  have hRelApply := applyOperation_preserves_stateRel hRelPrep changed hOwnChanged
  have hFApply : (Memory.applyOperation (Memory.prepareAddresses afterReads
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).frame = q.frame :=
    hFPrep.trans hFReads
  have hFApply' : (Memory.applyOperation (Memory.prepareAddresses afterReads'
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).frame = q'.frame :=
    hFPrep'.trans hFReads'
  have hCompatApply : FrameCompat mem rv _ base := hFApply ▸ hCompat
  have hXWritePermApply :
      x ∈ (Memory.applyOperation (Memory.prepareAddresses afterReads
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).initialized →
        language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals
          (Memory.applyOperation (Memory.prepareAddresses afterReads
            (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).frame).getD []).contains x = true := by
    intro hIn
    rw [hFApply]
    have hInPrep : x ∈ (Memory.prepareAddresses afterReads
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)).initialized := hIn
    rw [hInitPrep] at hInPrep
    exact hXWritePerm ((readArgs_initialized_subset hReadMem).1 x hInPrep)
  obtain ⟨stored, hWrites, hRelStored, _, _⟩ :=
    write_virtual_simulates hCompatApply hRelApply
      (hFApply ▸ hXCls) (hFApply ▸ hXTy) ((hLivePrep x).mpr ((hLiveReads x).mpr hXLive))
      hXWritePermApply (hFApply' ▸ hRegVirt) hNonInt hParam
  refine ⟨{ stored.advance with effects := stored.effects ++ effects }, ?_,
    R.of_checkpoint (hRelStored.advance_both.append_effects effects), ?_⟩
  · exact ⟨values, afterReads, operands, result, effects, changed, stored,
      hReadMem, hNoTrap, hResolveMem, hOp', hAddrKeys', hWrites, rfl⟩
  · simp [hRelStored.effectsEq]

/-- **Theorem 3b (End-to-end synthetic loads prefix + `.op` consume simulation — Item 2b)**:
From a checkpoint `R ... [] [] q q'`, executes an arbitrary synthetic `.load` prefix
(`ExecSyntheticLoads rv base loads q' q'_loaded`) as target-only stutters followed by
the consuming `.located orig (.op ...)` step (`q'_loaded → q''`), simulating to a single
`Memory` `.op` step (`q → q₁`) with mixed virtual, materialized, and literal operands! -/
theorem op_with_loads_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {own0 own1 : OwnerMap}
    {q q' q'_loaded q'' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat} {orig : Origin}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck}
    {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem rv q.frame base)
    (hR0 : R mem rv base rho0 own0 [] [] q q')
    (hLoadsWF : LoadsWellFormed mem rv q.frame base rho0 loads [])
    (hArgsRen : ArgsRename fn blk instIdx 0 rho0 own0 mArgs loads sArgs rho1 own1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual)
    (hNonInt : DefNonInterfering rho1 own1 x v.id)
    (hLoadsExec : ExecSyntheticLoads rv base loads q' q'_loaded)
    (hOpStep : rv.opStep q'_loaded q''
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
  have hInv0 : MemMicroInv mem q := (R.to_checkpoint hR0).memMicroInv
  obtain ⟨pendNew, hRLoaded, hPM, _, hFLoaded⟩ :=
    synthetic_loads_prefix_simulates (preOps := []) (pending := []) hCompat hR0 hLoadsWF hLoadsExec
  simp only [List.nil_append] at hRLoaded
  exact op_virtual_step_simulates hPresOwn hCompat hInv0
    (loadsWellFormed_isMatRead hLoadsWF) hRLoaded hPM hArgsRen hArgsReady hMatAddrs
    hXCls hXTy hXLive hXWritePerm (hFLoaded.symm ▸ hRegVirt) hNonInt hOpStep

end Semantics

/-! ## 6. Concrete Round-2 Positive Instantiations and Linear-Moves Witnesses (Items 1, 2, 8)

1. `concrete_op_with_loads_immutable_linear_dest`: non-vacuously instantiates
   `op_with_loads_simulates` on an **immutable linear destination** (`isCopy = false`,
   `mutableLocals = []`, `x ∉ q.initialized` — Item 1) with **4 mixed operands**
   `[virtual .copy, materialized .copy, literal, materialized .move]` preceded by 2 synthetic
   `.load` stutters executed via `ExecSyntheticLoads` (Item 2b).
2. `concrete_zero_linear_move_step`: non-vacuously instantiates `bind_virtual_zero_simulates`
   on an immutable linear move `bind x (.move y)` (Item 2a + Item 8 soundness of per-point
   `ownerOf` transfer).
3. `linear_loop_zero_move_stuck` and `linear_loop_explicit_bind_succeeds`: step-local facts
   on a loop back-edge. If `bind x (.move y)` aliases `x` to `y`'s header-parameter register
   `v_y` and `x` stays initialized across the back-edge, the parameter write interferes:
   `DefNonInterfering` rejects it and the `RegView` `Transfer` is stuck. An explicit
   `SpikeSSAInst.bind` into a separate register avoids the interference. This shows that
   `DefNonInterfering` must be checked at block parameters; it does not by itself show that
   linear aliasing must be banned (see the report, item 8). -/
section Round2Witnesses

private abbrev r2Language : CoreLanguage :=
  { sliceLanguage slice0 with
    operation := fun _ op inputs output values _ addresses before result effects after =>
      ((op = .named ⟨"mixToToken"⟩ ∧
        inputs = [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] ∧
        output = witnessLinTy ∧
        values = [.scalar (.int .u8 10), .scalar (.int .u8 20),
          .scalar (.int .u8 30), .other witnessLinDecl] ∧
        addresses = [] ∧ result = .other witnessLinDecl ∧ effects = [] ∧ after = before) ∨
       (op = .named ⟨"makeTok"⟩ ∧ inputs = [] ∧ output = witnessLinTy ∧
        values = [] ∧ addresses = [] ∧ result = .other witnessLinDecl ∧
        effects = [] ∧ after = before))
    preservesResidentHandles := by
      intro _ _ _ _ _ _ _ before _ _ after h hwf
      rcases h with ⟨_, _, _, _, _, _, _, rfl⟩ | ⟨_, _, _, _, _, _, _, rfl⟩ <;>
        exact ⟨hwf, Nat.le_refl _, fun _ _ hb hl => ⟨_, hb, hl, rfl, rfl, rfl, rfl⟩⟩ }

private theorem r2Language_preservesOwnIdsBounded : PreservesOwnIdsBounded r2Language := by
  intro _ _ _ _ _ _ _ before _ _ after h hB
  rcases h with ⟨_, _, _, _, _, _, _, rfl⟩ | ⟨_, _, _, _, _, _, _, rfl⟩ <;> exact hB

private def r2Base : Nat := 10

private def r2MixMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some witnessU8Ty⟩)]
  functions := [(witnessFn,
    [(⟨0⟩, witnessLinTy), (⟨1⟩, witnessU8Ty), (⟨2⟩, witnessU8Ty), (⟨3⟩, witnessLinTy)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨witnessU8Ty, .literal ⟨[0]⟩⟩), []⟩]⟩)]
  layouts := [(witnessFn, [(⟨2⟩, ⟨0, 1, .nil⟩), (⟨3⟩, ⟨0, 1, .nil⟩)])]
  storage := [(witnessFn,
    [(⟨0⟩, .virtual), (⟨1⟩, .virtual), (⟨2⟩, .materialized), (⟨3⟩, .materialized)])]
  mutableLocals := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

private def r2MixRV : SpikeRegView witnessLowering witnessProfile where
  metaView := {
    project := witnessProject
    entry := witnessFn
    signatures := [(witnessFn, ⟨[], some witnessU8Ty⟩)]
    functions := [(witnessFn,
      [(⟨2⟩, witnessU8Ty), (⟨3⟩, witnessLinTy),
       (⟨10⟩, witnessU8Ty), (⟨11⟩, witnessU8Ty), (⟨12⟩, witnessLinTy), (⟨13⟩, witnessLinTy)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨witnessU8Ty, .literal ⟨[0]⟩⟩), []⟩]⟩)]
    layouts := [(witnessFn, [(⟨2⟩, ⟨0, 1, .nil⟩), (⟨3⟩, ⟨0, 1, .nil⟩)])]
    storage := [(witnessFn,
      [(⟨2⟩, .materialized), (⟨3⟩, .materialized),
       (⟨10⟩, .virtual), (⟨11⟩, .virtual), (⟨12⟩, .virtual), (⟨13⟩, .virtual)])]
    mutableLocals := [(witnessFn, [⟨10⟩, ⟨11⟩, ⟨12⟩, ⟨13⟩])]
    declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)] }
  bodies := []

private theorem r2MixCompat : FrameCompat (language := r2Language) r2MixMem r2MixRV witnessFn r2Base where
  declsEq := rfl
  matClass := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    unfold Memory.classAt r2MixRV
    simp only [AList.lookup] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 1 => cases hp
    | 2 | 3 => rfl
    | n + 4 => cases hp
  matRootType := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    unfold Memory.rootType r2MixMem r2MixRV
    simp only [AList.lookup] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 1 => cases hp
    | 2 | 3 => rfl
    | n + 4 => cases hp
  matLayout := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    unfold Memory.layoutAt r2MixMem r2MixRV
    simp only [AList.lookup] at hp ⊢
  matMutable := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    simp only [AList.lookup, r2MixMem, r2MixRV] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 1 => cases hp
    | 2 | 3 => rfl
    | n + 4 => cases hp
  virtNoLayout := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    unfold Memory.layoutAt r2MixMem
    simp only [AList.lookup] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 1 => rfl
    | 2 | 3 => cases hp
    | n + 4 => cases hp
  memMatRootsBelowBase := fun p ty hp _ => by
    unfold Memory.classAt r2MixMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 => cases hp
    | 2 | 3 => decide
    | n + 4 => cases hp
  memMatClassBelowBase := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 => cases hp
    | 2 | 3 => decide
    | n + 4 => cases hp
  regVirtual := fun v ty hTy => by
    unfold Memory.rootType r2MixRV at hTy
    unfold Memory.classAt Memory.layoutAt r2MixRV
    simp only [AList.lookup, r2Base] at hTy ⊢
    match v with
    | 0 | 1 | 2 | 3 => exact ⟨rfl, rfl, rfl⟩
    | v + 4 =>
      have hne : ∀ k, k < 14 → (({ id := k } : PlaceId) ≠ { id := 10 + (v + 4) }) := by
        intro k hk h; cases h; omega
      simp [Option.bind, AList.lookup, hne 2 (by omega), hne 3 (by omega), hne 10 (by omega),
        hne 11 (by omega), hne 12 (by omega), hne 13 (by omega)] at hTy
  regClassAboveBase := fun p hp => by
    unfold Memory.classAt r2MixRV at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 => cases hp
    | n + 10 => dsimp [r2Base]; omega

/-- **Concrete Positive Witness #1 (Items 1 & 2b)**:
Non-vacuously executes `op_with_loads_simulates` on an **immutable linear virtual destination**
`x = ⟨0⟩ : Token` (`isCopy = false`, `mutableLocals = []`, `x ∉ q0.initialized`) with **4 mixed
operands** `[virtual .copy u, materialized .copy m1, literal 30, materialized .move m2]`,
preceded by 2 synthetic `.load` steps (`ExecSyntheticLoads`), proving:
- `hXWritePerm` succeeds for an immutable linear destination (Item 1);
- both synthetic `.load` stutters execute and are consumed by `.op` via `readOperands_commute_virt`
  and `readValue_pending_simulates`, returning to checkpoint `R ... [] [] q1 q''` (Item 2b). -/
theorem concrete_op_with_loads_immutable_linear_dest (orig : Origin) :
    let v0 : SSAValue EarlyTy witnessU8Ty := ⟨0⟩
    let v1 : SSAValue EarlyTy witnessU8Ty := ⟨1⟩
    let v2 : SSAValue EarlyTy witnessLinTy := ⟨2⟩
    let v3 : SSAValue EarlyTy witnessLinTy := ⟨3⟩
    let rho0 : Rho EarlyTy witnessLowering.literal :=
      fun p => if p = ⟨1⟩ then some ⟨witnessU8Ty, .value v0⟩ else none
    let own0 : OwnerMap := fun _ => none
    let q0 : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0,
        [(⟨1⟩, .scalar (.int .u8 10))], [],
        [⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩], [⟨1⟩, ⟨2⟩, ⟨3⟩],
        [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let q0' : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0,
        [(⟨10⟩, .scalar (.int .u8 10))], [],
        [⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨10⟩, ⟨2⟩, ⟨3⟩],
        [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let mArgs : Args (MemoryRead EarlyTy witnessLowering.literal)
        [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] :=
      .cons (.copy ⟨⟨⟨1⟩, []⟩, .virtual⟩)
        (.cons (.copy ⟨⟨⟨2⟩, []⟩, .materialized⟩)
          (.cons (.literal ⟨[30]⟩)
            (.cons (.move ⟨⟨⟨3⟩, []⟩, .materialized⟩) .nil)))
    let sArgs : Args (SSARead EarlyTy witnessLowering.literal)
        [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] :=
      .cons (.value v0) (.cons (.value v1) (.cons (.literal ⟨[30]⟩) (.cons (.value v2) .nil)))
    let loads : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
      [.synthetic (.instOperand witnessFn ⟨0⟩ 0 1) (.load .copy v1 ⟨⟨2⟩, []⟩),
       .synthetic (.instOperand witnessFn ⟨0⟩ 0 3) (.load .move v2 ⟨⟨3⟩, []⟩)]
    r2Language.operands.isCopy witnessLinTy = false ∧
    ((AList.lookup r2MixMem.mutableLocals witnessFn).getD []).contains ⟨0⟩ = false ∧
    ⟨0⟩ ∉ q0.initialized ∧
    ∃ qLoaded' q'' q1,
      ExecSyntheticLoads (language := r2Language) r2MixRV r2Base loads q0' qLoaded' ∧
      r2MixRV.opStep (language := r2Language) qLoaded' q''
        (.located orig (.op (BIR.register r2Base v3)
          (opcode := .named ⟨"mixToToken"⟩) () (decodeArgs r2Base sArgs) [] [])) false ∧
      r2MixMem.InstructionStepWith (language := r2Language) q0 q1 false false
        (.op (ty := witnessLinTy) ⟨⟨⟨0⟩, []⟩, .virtual⟩ (opcode := .named ⟨"mixToToken"⟩) () mArgs [] []) false ∧
      R (language := r2Language) r2MixMem r2MixRV r2Base
        (updateRho rho0 ⟨0⟩ (some ⟨witnessLinTy, .value v3⟩))
        (updateOwner own0 v3.id (some ⟨0⟩))
        [] [] q1 q'' := by
  let v0 : SSAValue EarlyTy witnessU8Ty := ⟨0⟩
  let v1 : SSAValue EarlyTy witnessU8Ty := ⟨1⟩
  let v2 : SSAValue EarlyTy witnessLinTy := ⟨2⟩
  let v3 : SSAValue EarlyTy witnessLinTy := ⟨3⟩
  let rho0 : Rho EarlyTy witnessLowering.literal :=
    fun p => if p = ⟨1⟩ then some ⟨witnessU8Ty, .value v0⟩ else none
  let own0 : OwnerMap := fun _ => none
  let q0 : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0,
      [(⟨1⟩, .scalar (.int .u8 10))], [],
      [⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩], [⟨1⟩, ⟨2⟩, ⟨3⟩],
      [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let q0' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0,
      [(⟨10⟩, .scalar (.int .u8 10))], [],
      [⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨10⟩, ⟨2⟩, ⟨3⟩],
      [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let q1' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 1,
      [(⟨11⟩, .scalar (.int .u8 20)), (⟨10⟩, .scalar (.int .u8 10))], [],
      [⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩],
      [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let qLoaded' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 2,
      [(⟨12⟩, .other witnessLinDecl), (⟨11⟩, .scalar (.int .u8 20)), (⟨10⟩, .scalar (.int .u8 10))], [],
      [⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩],
      [(⟨2⟩, .scalar (.int .u8 20))], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let qAfterReads' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 2,
      [(⟨11⟩, .scalar (.int .u8 20)), (⟨10⟩, .scalar (.int .u8 10))], [],
      [⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨11⟩, ⟨10⟩, ⟨2⟩],
      [(⟨2⟩, .scalar (.int .u8 20))], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let qStored' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 2,
      [(⟨13⟩, .other witnessLinDecl), (⟨11⟩, .scalar (.int .u8 20)), (⟨10⟩, .scalar (.int .u8 10))], [],
      [⟨13⟩, ⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨13⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩],
      [(⟨2⟩, .scalar (.int .u8 20))], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let q'' : MemoryRegisters r2Language witnessProfile := qStored'.advance
  let mArgs : Args (MemoryRead EarlyTy witnessLowering.literal)
      [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] :=
    .cons (.copy ⟨⟨⟨1⟩, []⟩, .virtual⟩)
      (.cons (.copy ⟨⟨⟨2⟩, []⟩, .materialized⟩)
        (.cons (.literal ⟨[30]⟩)
          (.cons (.move ⟨⟨⟨3⟩, []⟩, .materialized⟩) .nil)))
  let sArgs : Args (SSARead EarlyTy witnessLowering.literal)
      [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] :=
    .cons (.value v0) (.cons (.value v1) (.cons (.literal ⟨[30]⟩) (.cons (.value v2) .nil)))
  let loads : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
    [.synthetic (.instOperand witnessFn ⟨0⟩ 0 1) (.load .copy v1 ⟨⟨2⟩, []⟩),
     .synthetic (.instOperand witnessFn ⟨0⟩ 0 3) (.load .move v2 ⟨⟨3⟩, []⟩)]
  have hR0 : R (language := r2Language) r2MixMem r2MixRV r2Base rho0 own0 [] [] q0 q0' :=
    R.of_checkpoint {
      frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
      addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
      effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
      matKeysMat := (fun _ he => by cases he),
      initNodupMem := by decide, initNodupReg := by decide,
      ownBounded := Own.OwnIdsBounded.empty,
      noVirtAddrMem := fun _ _ => rfl, noVirtAddrReg := fun _ _ => rfl,
      noVirtMovedMem := (fun _ _ _ h => nomatch h),
      noVirtMovedReg := (fun _ _ _ h => nomatch h),
      noVirtZeroMem := fun root val hm => by
        simp only [q0, List.mem_cons, List.not_mem_nil, or_false] at hm
        rcases hm with hEq | hEq <;> (have hR := (Prod.mk.inj hEq).1; subst hR; decide)
      noVirtZeroReg := fun root val hm => by
        simp only [q0', List.mem_cons, List.not_mem_nil, or_false] at hm
        rcases hm with hEq | hEq <;> (have hR := (Prod.mk.inj hEq).1; subst hR; decide)
      matLiveAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 1 => cases hp | 2 | 3 => decide | n + 4 => cases hp
      matInitAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 1 => cases hp | 2 | 3 => decide | n + 4 => cases hp
      regLiveValid := fun p hp => by
        simp only [q0', List.mem_cons, List.not_mem_nil, or_false] at hp
        rcases hp with rfl | rfl | rfl
        · exact Or.inr ⟨by decide, rfl⟩
        · exact Or.inl ⟨rfl, by decide⟩
        · exact Or.inl ⟨rfl, by decide⟩
      virtAgree := fun x xTy hx hTy hxInit => by
        simp only [q0, List.mem_cons, List.not_mem_nil, or_false] at hxInit
        rcases hxInit with rfl | rfl | rfl
        · have hEq : witnessU8Ty = xTy := Option.some.inj hTy
          subst hEq
          exact ⟨.value v0, rfl, rfl, by decide, by decide, rfl⟩
        · cases hx
        · cases hx
      pendingAgree := fun _ h => nomatch h
      pendingNodup := List.nodup_nil
      pendingDisjointRho := fun _ h => nomatch h
      linearOwned := fun w wTy hwTy hwLin hwInit => by
        simp only [q0', List.mem_cons, List.not_mem_nil, or_false] at hwInit
        rcases hwInit with hEq | hEq | hEq
        · have hw0 : w = 0 := by
            have := PlaceId.mk.inj hEq; dsimp [r2Base] at this; omega
          subst hw0
          have hEqTy : witnessU8Ty = wTy := Option.some.inj hwTy
          subst hEqTy; cases hwLin
        · have := PlaceId.mk.inj hEq; dsimp [r2Base] at this; omega
        · have := PlaceId.mk.inj hEq; dsimp [r2Base] at this; omega
      linearRhoOwner := fun x xTy reg _ hTy hLin hxInit hRho => by
        by_cases h1 : x = ⟨1⟩
        · subst h1
          have hEqTy : witnessU8Ty = xTy := Option.some.inj hTy
          subst hEqTy; cases hLin
        · simp [rho0, h1] at hRho }
  have hStepLoad1 : r2MixRV.opStep (language := r2Language) q0' q1'
      (.synthetic (.instOperand witnessFn ⟨0⟩ 0 1)
        (.load .copy (BIR.register r2Base v1) ⟨⟨⟨2⟩, []⟩, .materialized⟩)) false := by
    refine ⟨.scalar (.int .u8 20), q0', { q1' with instruction := 0 }, ?_, ?_, rfl⟩
    · with_unfolding_all rfl
    · refine .cons (started := { q0' with live := [⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩] })
        ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
        ⟨⟨by with_unfolding_all decide, fun _ => rfl⟩, (fun h => by cases h),
          by with_unfolding_all rfl, ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
        (.nil _)
  have hStepLoad2 : r2MixRV.opStep (language := r2Language) q1' qLoaded'
      (.synthetic (.instOperand witnessFn ⟨0⟩ 0 3)
        (.load .move (BIR.register r2Base v2) ⟨⟨⟨3⟩, []⟩, .materialized⟩)) false := by
    let afterR : MemoryRegisters r2Language witnessProfile :=
      { q1' with initialized := [⟨11⟩, ⟨10⟩, ⟨2⟩], zeroValues := [(⟨2⟩, .scalar (.int .u8 20))] }
    refine ⟨.other witnessLinDecl, afterR, { qLoaded' with instruction := 1 }, ?_, ?_, rfl⟩
    · with_unfolding_all rfl
    · refine .cons (started := { afterR with live := [⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩] })
        ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
        ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
          (fun h => by cases h), by with_unfolding_all rfl,
          ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
        (.nil _)
  have hExecLoads : ExecSyntheticLoads (language := r2Language) r2MixRV r2Base loads q0' qLoaded' :=
    .load hStepLoad1 (.load hStepLoad2 .nil)
  have hOpStep : r2MixRV.opStep (language := r2Language) qLoaded' q''
      (.located orig (.op (BIR.register r2Base v3)
        (opcode := .named ⟨"mixToToken"⟩) () (decodeArgs r2Base sArgs) [] [])) false := by
    refine ⟨[.scalar (.int .u8 10), .scalar (.int .u8 20), .scalar (.int .u8 30), .other witnessLinDecl],
      qAfterReads', [], .other witnessLinDecl, [],
      Memory.operationStore qAfterReads' false, qStored',
      ?_, rfl, rfl, Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    · with_unfolding_all rfl
    · simp only [Bool.false_or, ↓reduceIte]
      have hApp : Memory.applyOperation (Memory.prepareAddresses qAfterReads' []) false
          (Memory.operationStore qAfterReads' false) =
          qAfterReads' := by with_unfolding_all rfl
      rw [hApp]
      refine .cons (started := { qAfterReads' with live := [⟨13⟩, ⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩] })
        ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
        ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
          (fun h => by cases h), by with_unfolding_all rfl,
          ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
        (.nil _)
  have hArgsRen : ArgsRename (language := r2Language) (lang := witnessLowering)
      witnessFn ⟨0⟩ 0 0 rho0 own0 mArgs loads sArgs rho0 own0 := by
    dsimp only [mArgs, loads, sArgs]
    have hR1 : ReadRenames (language := r2Language) (lang := witnessLowering)
        witnessFn ⟨0⟩ 0 0 rho0 own0 (.copy ⟨⟨⟨1⟩, []⟩, .virtual⟩) [] (.value v0) rho0 own0 :=
      ReadRenames.virtualCopy (language := r2Language) (lang := witnessLowering) (rho := rho0)
        (ownerOf := own0) (fn := witnessFn) (blk := ⟨0⟩) (instIdx := 0) (opIdx := 0) ⟨1⟩ (.value v0) rfl
    have hR2 : ReadRenames (language := r2Language) (lang := witnessLowering)
        witnessFn ⟨0⟩ 0 1 rho0 own0 (ReadMode.copy.toMemoryRead ⟨⟨⟨2⟩, []⟩, .materialized⟩)
        [.synthetic (.instOperand witnessFn ⟨0⟩ 0 1) (.load .copy v1 ⟨⟨2⟩, []⟩)] (.value v1) rho0 own0 := by
      refine ReadRenames.materializedLoad (language := r2Language) (lang := witnessLowering)
        (rho := rho0) (ownerOf := own0) .copy ⟨⟨2⟩, []⟩ v1 ?_ rfl
      intro z sr hz
      by_cases h1 : z = ⟨1⟩
      · subst h1; simp only [rho0, ↓reduceIte] at hz
        obtain rfl := Option.some.inj hz.symm; decide
      · simp [rho0, h1] at hz
    have hR3 : ReadRenames (language := r2Language) (lang := witnessLowering)
        witnessFn ⟨0⟩ 0 2 rho0 own0 (.literal (ty := witnessU8Ty) ⟨[30]⟩) [] (.literal ⟨[30]⟩) rho0 own0 :=
      .literal ⟨[30]⟩
    have hR4 : ReadRenames (language := r2Language) (lang := witnessLowering)
        witnessFn ⟨0⟩ 0 3 rho0 own0 (ReadMode.move.toMemoryRead ⟨⟨⟨3⟩, []⟩, .materialized⟩)
        [.synthetic (.instOperand witnessFn ⟨0⟩ 0 3) (.load .move v2 ⟨⟨3⟩, []⟩)] (.value v2) rho0 own0 := by
      refine ReadRenames.materializedLoad (language := r2Language) (lang := witnessLowering)
        (rho := rho0) (ownerOf := own0) .move ⟨⟨3⟩, []⟩ v2 ?_ rfl
      intro z sr hz
      by_cases h1 : z = ⟨1⟩
      · subst h1; simp only [rho0, ↓reduceIte] at hz
        obtain rfl := Option.some.inj hz.symm; decide
      · simp [rho0, h1] at hz
    exact .cons hR1 (.cons hR2 (.cons hR3 (.cons hR4 .nil)))
  have hLoadsWF : LoadsWellFormed (language := r2Language) r2MixMem r2MixRV witnessFn r2Base rho0 loads [] := by
    refine ⟨rfl, rfl, ?_, by decide, rfl, rfl, ?_, by decide, trivial⟩
    · intro z sr hz
      by_cases h1 : z = ⟨1⟩
      · subst h1; simp only [rho0, ↓reduceIte] at hz; obtain rfl := Option.some.inj hz.symm; decide
      · simp [rho0, h1] at hz
    · intro z sr hz
      by_cases h1 : z = ⟨1⟩
      · subst h1; simp only [rho0, ↓reduceIte] at hz; obtain rfl := Option.some.inj hz.symm; decide
      · simp [rho0, h1] at hz
  have hArgsReady : MixedArgsReady (language := r2Language) r2MixMem q0 mArgs := by
    refine ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, fun _ qA h1 => ?_⟩
    have hF1 : qA.frame = witnessFn := (readValue_frame_effects_inst h1).1
    refine ⟨by change r2MixMem.classAt qA.frame ⟨2⟩ = some .materialized; rw [hF1]; rfl, fun _ qB h2 => ?_⟩
    have hF2 : qB.frame = witnessFn := (readValue_frame_effects_inst h2).1.trans hF1
    refine ⟨trivial, fun _ qC h3 => ?_⟩
    have hF3 : qC.frame = witnessFn := (readValue_frame_effects_inst h3).1.trans hF2
    exact ⟨by change r2MixMem.classAt qC.frame ⟨3⟩ = some .materialized; rw [hF3]; rfl, fun _ _ _ => trivial⟩
  have hNonInt : DefNonInterfering (language := r2Language) (lang := witnessLowering) rho0 own0 ⟨0⟩ v3.id := by
    refine ⟨fun z sr _ hz => ?_, fun _ h => by cases h⟩
    by_cases h1 : z = ⟨1⟩
    · subst h1; simp only [rho0, ↓reduceIte] at hz; obtain rfl := Option.some.inj hz.symm; decide
    · simp [rho0, h1] at hz
  obtain ⟨q1, hMemStep, hR1, _⟩ :=
    op_with_loads_simulates (language := r2Language) (lang := witnessLowering)
      (addrs := []) r2Language_preservesOwnIdsBounded r2MixCompat hR0 hLoadsWF hArgsRen hArgsReady
      (fun _ h => nomatch h) rfl rfl (by decide) (fun h => absurd h (by decide)) rfl hNonInt hExecLoads hOpStep
  exact ⟨rfl, rfl, by decide, qLoaded', q'', q1, hExecLoads, hOpStep, hMemStep, hR1⟩

/-- **Concrete Positive Witness #2 (Item 2a & Item 8 soundness)**:
Non-vacuously executes `bind_virtual_zero_simulates` on an immutable linear virtual move
`bind x (.move y)` (`isCopy = false`, `mutableLocals = []`): `RegView` takes **zero steps**
(`q'` unchanged!), `Memory` moves `y` to `x`, and `ownerOf` transfers ownership of `v_y` from
`y` to `x` inside `R`. -/
theorem concrete_zero_linear_move_step :
    let vY : SSAValue EarlyTy witnessLinTy := ⟨2⟩
    let rho0 : Rho EarlyTy witnessLowering.literal :=
      fun p => if p = ⟨3⟩ then some ⟨witnessLinTy, .value vY⟩ else none
    let own0 : OwnerMap := fun w => if w = 2 then some ⟨3⟩ else none
    let mem : Memory witnessLowering witnessProfile := {
      r2MixMem with
      layouts := [(witnessFn, [])]
      storage := [(witnessFn, [(⟨0⟩, .virtual), (⟨3⟩, .virtual)])] }
    let rv : SpikeRegView witnessLowering witnessProfile := r2MixRV
    let q0 : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨3⟩, .other witnessLinDecl)], [], [⟨0⟩, ⟨3⟩], [⟨3⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let q0' : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨12⟩, .other witnessLinDecl)], [], [⟨12⟩], [⟨12⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    ∃ q1,
      mem.InstructionStepWith (language := r2Language) q0 q1 false false
        (.bind (ty := witnessLinTy) ⟨⟨⟨0⟩, []⟩, .virtual⟩ (.move ⟨⟨⟨3⟩, []⟩, .virtual⟩)) false ∧
      R (language := r2Language) mem rv r2Base
        (updateRho (updateRho rho0 ⟨3⟩ none) ⟨0⟩ (some ⟨witnessLinTy, .value vY⟩))
        (updateOwner (updateOwner own0 vY.id none) vY.id (some ⟨0⟩))
        [] [] q1 q0' := by
  let vY : SSAValue EarlyTy witnessLinTy := ⟨2⟩
  let rho0 : Rho EarlyTy witnessLowering.literal :=
    fun p => if p = ⟨3⟩ then some ⟨witnessLinTy, .value vY⟩ else none
  let own0 : OwnerMap := fun w => if w = 2 then some ⟨3⟩ else none
  let mem : Memory witnessLowering witnessProfile := {
    r2MixMem with
    layouts := [(witnessFn, [])]
    storage := [(witnessFn, [(⟨0⟩, .virtual), (⟨3⟩, .virtual)])] }
  let q0 : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨3⟩, .other witnessLinDecl)], [], [⟨0⟩, ⟨3⟩], [⟨3⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let q0' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨12⟩, .other witnessLinDecl)], [], [⟨12⟩], [⟨12⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  have hR0 : R (language := r2Language) mem r2MixRV r2Base rho0 own0 [] [] q0 q0' :=
    R.of_checkpoint {
      frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
      addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
      effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
      matKeysMat := (fun _ he => by cases he),
      initNodupMem := by decide, initNodupReg := by decide,
      ownBounded := Own.OwnIdsBounded.empty,
      noVirtAddrMem := fun _ _ => rfl, noVirtAddrReg := fun _ _ => rfl,
      noVirtMovedMem := (fun _ _ _ h => nomatch h),
      noVirtMovedReg := (fun _ _ _ h => nomatch h),
      noVirtZeroMem := (fun _ _ h => nomatch h),
      noVirtZeroReg := (fun _ _ h => nomatch h),
      matLiveAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 3 => cases hp | 1 | 2 => cases hp | n + 4 => cases hp
      matInitAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 3 => cases hp | 1 | 2 => cases hp | n + 4 => cases hp
      regLiveValid := fun p hp => by
        have hEq := List.mem_singleton.mp hp; subst hEq; exact Or.inr ⟨by decide, rfl⟩
      virtAgree := fun x xTy hx hTy hxInit => by
        have hEq := List.mem_singleton.mp hxInit; subst hEq
        have hEqTy : witnessLinTy = xTy := Option.some.inj hTy; subst hEqTy
        exact ⟨.value vY, rfl, rfl, List.mem_cons_self, List.mem_cons_self, rfl⟩
      pendingAgree := fun _ h => nomatch h
      pendingNodup := List.nodup_nil
      pendingDisjointRho := fun _ h => nomatch h
      linearOwned := fun w wTy hwTy hwLin hwInit => by
        have hEq := List.mem_singleton.mp hwInit
        have hw2 : w = 2 := by have := PlaceId.mk.inj hEq; dsimp [r2Base] at this; omega
        subst hw2
        have hEqTy : witnessLinTy = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨3⟩, rfl, rfl, rfl, List.mem_cons_self, rfl⟩
      linearRhoOwner := fun x xTy reg _ hTy _ _ hRho => by
        by_cases h3 : x = ⟨3⟩
        · subst h3
          simp only [rho0, ↓reduceIte] at hRho
          have hInj := Option.some.inj hRho
          have hTyEq : witnessLinTy = xTy := (Sigma.mk.inj hInj).1; subst hTyEq
          have hRegEq : reg = vY := (SSARead.value.inj (eq_of_heq (Sigma.mk.inj hInj).2)).symm
          subst hRegEq; rfl
        · simp [rho0, h3] at hRho }
  obtain ⟨q1, hStep, hR1, _⟩ :=
    bind_virtual_zero_simulates (language := r2Language) (lang := witnessLowering)
      (fn := witnessFn) (blk := ⟨0⟩) (instIdx := 0) (x := ⟨0⟩) (loads := []) (pending := [])
      hR0 trivial (.virtualMove ⟨3⟩ (.value vY) rfl)
      ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, .other witnessLinDecl, rfl⟩
      rfl rfl (by decide) (fun h => absurd h (by decide))
  exact ⟨q1, hStep, hR1⟩

/-! ### Item 8: interference at a loop back-edge

The prose program below is safe (it runs `B_store` once, then exits). The Lean model
`linLoopMem` keeps only the blocks the local steps use: its `B1` jumps straight to `B_store`,
and `B0`/`B_exit` are stubs. Every fact below is a single-step or three-step fact, so it does
not depend on the elided exit path.

The prose program has immutable virtual locals
`x : Token` (`⟨0⟩`), `y : Token` (`⟨1⟩`, header block param), `first : u8` (`⟨2⟩`, header
block param), `w : Token` (`⟨3⟩`):
- `B0`: `x` is live & UNINITIALIZED (`Token` is linear, so `x` cannot be a block param of `B1`);
  `w = makeTok()`; `jump B1(first := 1, y := move w)`
- `B1(first : u8, y : Token)`: `branch first ? B_store : B_exit`
- `B_store`: `bind x (.move y)`; `w = makeTok()`; `jump B1(first := 0, y := move w)`
- `B_exit`: uses both `x` and `y` and exits cleanly.

Below we prove all three mathematical facts:
1. `linear_loop_memory_backedge_succeeds`: in `Memory`, `B_store`'s `bind x (.move y)`,
   `makeTok()`, and back-edge `Transfer` to `B1(first := 0, y := move w)` all succeed cleanly!
2. `linear_loop_zero_move_stuck`: under zero-instruction copy-propagation of non-Copy
   `bind x (.move y)` (`rho x = v_y`, `ownerOf v_y = some x`), `v_y` remains initialized at the
   back-edge `B_store → B1`, causing BOTH `¬ DefNonInterfering` AND `¬ ∃ qNext, Transfer ...`
   in `RegView` (strict incompleteness!).
3. `linear_loop_explicit_bind_succeeds`: enforcing the agreed ban on copy-propagating non-Copy
   virtual moves by emitting `.located orig (.bind v_x (.value v_y))` clears `v_y`, simulates
   via `bind_virtual_explicit_step_simulates`, satisfies `DefNonInterfering`, AND passes the
   back-edge `Transfer` in `RegView` preserving `R`! -/

private def linLoopMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some witnessU8Ty⟩)]
  functions := [(witnessFn,
    [(⟨0⟩, witnessLinTy), (⟨1⟩, witnessLinTy), (⟨2⟩, witnessU8Ty), (⟨3⟩, witnessLinTy)],
    ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], [], .jump ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[1]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨3⟩, []⟩, .virtual⟩⟩]⟩, []⟩,
      ⟨⟨1⟩, [⟨witnessU8Ty, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩, ⟨witnessLinTy, ⟨⟨⟨1⟩, []⟩, .virtual⟩⟩],
        [], .jump ⟨⟨2⟩, []⟩, []⟩,
      ⟨⟨2⟩, [], [], .jump ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨3⟩, []⟩, .virtual⟩⟩]⟩, []⟩,
      ⟨⟨3⟩, [], [], .ret (some ⟨witnessU8Ty, .literal ⟨[0]⟩⟩), []⟩
    ]⟩)]
  layouts := [(witnessFn, [])]
  storage := [(witnessFn,
    [(⟨0⟩, .virtual), (⟨1⟩, .virtual), (⟨2⟩, .virtual), (⟨3⟩, .virtual)])]
  mutableLocals := [(witnessFn, [⟨2⟩])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

private def linLoopRV : SpikeRegView witnessLowering witnessProfile where
  metaView := {
    project := witnessProject
    entry := witnessFn
    signatures := [(witnessFn, ⟨[], some witnessU8Ty⟩)]
    functions := [(witnessFn,
      [(⟨10⟩, witnessU8Ty), (⟨11⟩, witnessLinTy), (⟨12⟩, witnessLinTy), (⟨13⟩, witnessLinTy)],
      ⟨⟨0⟩, #[
        ⟨⟨0⟩, [], [], .jump ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[1]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨12⟩, []⟩, .virtual⟩⟩]⟩, []⟩,
        ⟨⟨1⟩, [⟨witnessU8Ty, ⟨⟨⟨10⟩, []⟩, .virtual⟩⟩, ⟨witnessLinTy, ⟨⟨⟨11⟩, []⟩, .virtual⟩⟩],
          [], .jump ⟨⟨2⟩, []⟩, []⟩,
        ⟨⟨2⟩, [], [], .jump ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨12⟩, []⟩, .virtual⟩⟩]⟩, []⟩,
        ⟨⟨3⟩, [], [], .ret (some ⟨witnessU8Ty, .literal ⟨[0]⟩⟩), []⟩
      ]⟩)]
    layouts := [(witnessFn, [])]
    storage := [(witnessFn,
      [(⟨10⟩, .virtual), (⟨11⟩, .virtual), (⟨12⟩, .virtual), (⟨13⟩, .virtual)])]
    mutableLocals := [(witnessFn, [⟨10⟩, ⟨11⟩, ⟨12⟩, ⟨13⟩])]
    declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)] }
  bodies := []

private theorem linLoopCompat : FrameCompat (language := r2Language) linLoopMem linLoopRV witnessFn r2Base where
  declsEq := rfl
  matClass := fun p hp => by
    unfold Memory.classAt linLoopMem at hp; simp only [AList.lookup] at hp
    cases p with | mk n => match n with | 0 | 1 | 2 | 3 => cases hp | n + 4 => cases hp
  matRootType := fun p hp => by
    unfold Memory.classAt linLoopMem at hp; simp only [AList.lookup] at hp
    cases p with | mk n => match n with | 0 | 1 | 2 | 3 => cases hp | n + 4 => cases hp
  matLayout := fun p hp => by
    unfold Memory.classAt linLoopMem at hp; simp only [AList.lookup] at hp
    cases p with | mk n => match n with | 0 | 1 | 2 | 3 => cases hp | n + 4 => cases hp
  matMutable := fun p hp => by
    unfold Memory.classAt linLoopMem at hp; simp only [AList.lookup] at hp
    cases p with | mk n => match n with | 0 | 1 | 2 | 3 => cases hp | n + 4 => cases hp
  virtNoLayout := fun p _ => rfl
  memMatRootsBelowBase := fun p _ hp _ => by
    unfold Memory.classAt linLoopMem at hp; simp only [AList.lookup] at hp
    cases p with | mk n => match n with | 0 | 1 | 2 | 3 => cases hp | n + 4 => cases hp
  memMatClassBelowBase := fun p hp => by
    unfold Memory.classAt linLoopMem at hp; simp only [AList.lookup] at hp
    cases p with | mk n => match n with | 0 | 1 | 2 | 3 => cases hp | n + 4 => cases hp
  regVirtual := fun v ty hTy => by
    unfold Memory.rootType linLoopRV at hTy
    unfold Memory.classAt Memory.layoutAt linLoopRV
    simp only [AList.lookup, r2Base] at hTy ⊢
    match v with
    | 0 | 1 | 2 | 3 => exact ⟨rfl, rfl, rfl⟩
    | v + 4 =>
      have hne : ∀ k, k < 14 → (({ id := k } : PlaceId) ≠ { id := 10 + (v + 4) }) := by
        intro k hk h; cases h; omega
      simp [Option.bind, AList.lookup, hne 10 (by omega), hne 11 (by omega),
        hne 12 (by omega), hne 13 (by omega)] at hTy
  regClassAboveBase := fun p hp => by
    unfold Memory.classAt linLoopRV at hp; simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 => cases hp
    | n + 10 => dsimp [r2Base]; omega

/-- **Item 8 Witness A (`Memory` side of the back-edge)**:
In `linLoopMem`, starting at `B_store` (`⟨2⟩`) with `first = 1`, `y = Token`, `x` uninitialized,
`Memory` executes `bind x (.move y)`, then `w = makeTok()`, then the back-edge
`Transfer` to `B1(first := 0, y := move w)` reaching iteration 2 with BOTH `x` and `y` initialized! -/
theorem linear_loop_memory_backedge_succeeds :
    let qStore : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨2⟩, 0,
        [(⟨2⟩, .scalar (.int .u8 1)), (⟨1⟩, .other witnessLinDecl)], [],
        [⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩], [⟨2⟩, ⟨1⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let backEdge : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
      ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨3⟩, []⟩, .virtual⟩⟩]⟩
    ∃ q1 q2 qIter2,
      linLoopMem.InstructionStepWith (language := r2Language) qStore q1 false false
        (.bind (ty := witnessLinTy) ⟨⟨⟨0⟩, []⟩, .virtual⟩ (.move ⟨⟨⟨1⟩, []⟩, .virtual⟩)) false ∧
      linLoopMem.InstructionStepWith (language := r2Language) q1 q2 false false
        (.op (ty := witnessLinTy) ⟨⟨⟨3⟩, []⟩, .virtual⟩ (opcode := .named ⟨"makeTok"⟩) () .nil [] []) false ∧
      linLoopMem.Transfer (language := r2Language) backEdge q2 qIter2 false ∧
      ⟨0⟩ ∈ qIter2.initialized ∧ ⟨1⟩ ∈ qIter2.initialized := by
  let qStore : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨2⟩, 0,
      [(⟨2⟩, .scalar (.int .u8 1)), (⟨1⟩, .other witnessLinDecl)], [],
      [⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩], [⟨2⟩, ⟨1⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let qAfterMove : MemoryRegisters r2Language witnessProfile :=
    { qStore with initialized := [⟨2⟩], virtualValues := [(⟨2⟩, .scalar (.int .u8 1))] }
  let q1Stored : MemoryRegisters r2Language witnessProfile :=
    { qAfterMove with
      initialized := [⟨0⟩, ⟨2⟩]
      virtualValues := [(⟨0⟩, .other witnessLinDecl), (⟨2⟩, .scalar (.int .u8 1))] }
  let q1 : MemoryRegisters r2Language witnessProfile := q1Stored.advance
  let q2Stored : MemoryRegisters r2Language witnessProfile :=
    { q1 with
      initialized := [⟨3⟩, ⟨0⟩, ⟨2⟩]
      virtualValues := [(⟨3⟩, .other witnessLinDecl), (⟨0⟩, .other witnessLinDecl), (⟨2⟩, .scalar (.int .u8 1))] }
  let q2 : MemoryRegisters r2Language witnessProfile := q2Stored.advance
  let qAfterEdgeRead : MemoryRegisters r2Language witnessProfile :=
    { q2 with
      initialized := [⟨0⟩, ⟨2⟩]
      virtualValues := [(⟨0⟩, .other witnessLinDecl), (⟨2⟩, .scalar (.int .u8 1))] }
  let qEntry : MemoryRegisters r2Language witnessProfile :=
    { qAfterEdgeRead with block := ⟨1⟩, instruction := 0 }
  let qAfterP1 : MemoryRegisters r2Language witnessProfile :=
    { qEntry with
      virtualValues := [(⟨2⟩, .scalar (.int .u8 0)), (⟨0⟩, .other witnessLinDecl)] }
  let qIter2 : MemoryRegisters r2Language witnessProfile :=
    { qAfterP1 with
      initialized := [⟨1⟩, ⟨0⟩, ⟨2⟩]
      virtualValues := [(⟨1⟩, .other witnessLinDecl), (⟨2⟩, .scalar (.int .u8 0)), (⟨0⟩, .other witnessLinDecl)] }
  let backEdge : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
    ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨3⟩, []⟩, .virtual⟩⟩]⟩
  refine ⟨q1, q2, qIter2, ?_, ?_, ?_, by decide, by decide⟩
  · refine ⟨.other witnessLinDecl, qAfterMove, q1Stored, by with_unfolding_all rfl, ?_, rfl⟩
    refine ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
      (fun h => by cases h), by with_unfolding_all rfl,
      ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
  · refine ⟨[], q1, [], .other witnessLinDecl, [], Memory.operationStore q1 false, q2Stored,
      rfl, rfl, rfl, Or.inr ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    have hApp : Memory.applyOperation (Memory.prepareAddresses q1 []) false
        (Memory.operationStore q1 false) = q1 := by
      with_unfolding_all rfl
    simp only [Bool.false_or]
    rw [hApp]
    refine ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
      (fun h => by cases h), by with_unfolding_all rfl,
      ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
  · refine ⟨[.scalar (.int .u8 0), .other witnessLinDecl], qAfterEdgeRead,
      ⟨⟨1⟩, [⟨witnessU8Ty, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩, ⟨witnessLinTy, ⟨⟨⟨1⟩, []⟩, .virtual⟩⟩],
        [], .jump ⟨⟨2⟩, []⟩, []⟩,
      by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    refine .cons (started := qEntry) rfl
      ⟨⟨by with_unfolding_all decide, fun _ => rfl⟩, (fun h => by cases h),
        by with_unfolding_all rfl, ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩ ?_
    refine .cons (started := qAfterP1) rfl
      ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
        (fun h => by cases h), by with_unfolding_all rfl,
        ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
      (.nil qIter2)

/-- **Item 8 Witness B (Zero-instruction non-Copy move is STUCK at loop back-edge)**:
Under zero-instruction copy-propagation of `bind x (.move y)`:
- `rho_back` maps `x ↦ v_y` (`⟨1⟩`), `ownerOf_back` maps `1 ↦ some x`, and in `RegView`'s
  state `qBack'` right after `w = makeTok()`, register `v_y` (`⟨11⟩`) is STILL initialized!
- Consequently:
  1. `¬ DefNonInterfering rho_back own_back y v_y.id` (the renaming witness rejects `B1`'s
     param `y ← v_y` because `x ≠ y` still owns `v_y`); AND
  2. **`¬ ∃ qNext, linLoopRV.metaView.Transfer backEdgeRV qBack' qNext false`** — `RegView`
     gets unconditionally stuck because `ParamOutcome` refuses to overwrite initialized linear
     register `⟨11⟩` (`isCopy witnessLinTy = false`)! -/
theorem linear_loop_zero_move_stuck :
    let vFirst : SSAValue EarlyTy witnessU8Ty := ⟨0⟩
    let vY : SSAValue EarlyTy witnessLinTy := ⟨1⟩
    let vW : SSAValue EarlyTy witnessLinTy := ⟨2⟩
    let rhoBack : Rho EarlyTy witnessLowering.literal :=
      fun p =>
        if p = ⟨0⟩ then some ⟨witnessLinTy, .value vY⟩
        else if p = ⟨2⟩ then some ⟨witnessU8Ty, .value vFirst⟩
        else if p = ⟨3⟩ then some ⟨witnessLinTy, .value vW⟩
        else none
    let ownBack : OwnerMap :=
      fun w => if w = 1 then some ⟨0⟩ else if w = 2 then some ⟨3⟩ else none
    let qBack' : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨2⟩, 1,
        [(⟨12⟩, .other witnessLinDecl), (⟨10⟩, .scalar (.int .u8 1)), (⟨11⟩, .other witnessLinDecl)], [],
        [⟨12⟩, ⟨10⟩, ⟨11⟩], [⟨12⟩, ⟨10⟩, ⟨11⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let backEdgeRV : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
      ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨12⟩, []⟩, .virtual⟩⟩]⟩
    ¬ DefNonInterfering (language := r2Language) (lang := witnessLowering) rhoBack ownBack ⟨1⟩ vY.id ∧
    ¬ ∃ qNext, linLoopRV.metaView.Transfer (language := r2Language) backEdgeRV qBack' qNext false := by
  let vFirst : SSAValue EarlyTy witnessU8Ty := ⟨0⟩
  let vY : SSAValue EarlyTy witnessLinTy := ⟨1⟩
  let vW : SSAValue EarlyTy witnessLinTy := ⟨2⟩
  let rhoBack : Rho EarlyTy witnessLowering.literal :=
    fun p =>
      if p = ⟨0⟩ then some ⟨witnessLinTy, .value vY⟩
      else if p = ⟨2⟩ then some ⟨witnessU8Ty, .value vFirst⟩
      else if p = ⟨3⟩ then some ⟨witnessLinTy, .value vW⟩
      else none
  let ownBack : OwnerMap :=
    fun w => if w = 1 then some ⟨0⟩ else if w = 2 then some ⟨3⟩ else none
  let qBack' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨2⟩, 1,
      [(⟨12⟩, .other witnessLinDecl), (⟨10⟩, .scalar (.int .u8 1)), (⟨11⟩, .other witnessLinDecl)], [],
      [⟨12⟩, ⟨10⟩, ⟨11⟩], [⟨12⟩, ⟨10⟩, ⟨11⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let backEdgeRV : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
    ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨12⟩, []⟩, .virtual⟩⟩]⟩
  refine ⟨?_, ?_⟩
  · intro hNI
    have hEq : (⟨0⟩ : PlaceId) = ⟨1⟩ := hNI.2 ⟨0⟩ rfl
    cases hEq
  · rintro ⟨qNext, values, afterRead, blk, hRead, hBlk, _, hPO⟩
    let qAfterR : MemoryRegisters r2Language witnessProfile :=
      { qBack' with
        initialized := [⟨10⟩, ⟨11⟩]
        virtualValues := [(⟨10⟩, .scalar (.int .u8 1)), (⟨11⟩, .other witnessLinDecl)] }
    have hReadEq : linLoopRV.metaView.readOperands (language := r2Language) backEdgeRV.arguments qBack' =
        some ([.scalar (.int .u8 0), .other witnessLinDecl], qAfterR) := by
      with_unfolding_all rfl
    rw [hReadEq] at hRead
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hRead)
    have hBlkEq : linLoopRV.metaView.blockAt (language := r2Language) { qBack' with block := ⟨1⟩ } =
        some ⟨⟨1⟩, [⟨witnessU8Ty, ⟨⟨⟨10⟩, []⟩, .virtual⟩⟩, ⟨witnessLinTy, ⟨⟨⟨11⟩, []⟩, .virtual⟩⟩],
          [], .jump ⟨⟨2⟩, []⟩, []⟩ := by
      with_unfolding_all rfl
    dsimp only [backEdgeRV] at hBlk
    rw [hBlkEq] at hBlk
    obtain rfl := Option.some.inj hBlk
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte] at hPO
    obtain ⟨started, _, hBeg1, hWr1, hRest⟩ := WriteParams.cons_inv hPO
    obtain ⟨started₁, _, hBeg2, hWr2, _⟩ := WriteParams.cons_inv hRest
    have hSt1 : started = { qAfterR with block := ⟨1⟩, instruction := 0 } := by
      have h := hBeg1
      split at h
      · simpa using h
      · rename_i hn; exact absurd (by with_unfolding_all decide) hn
    subst hSt1
    have hW1 := hWr1.2.2.1
    have hW1Eq : linLoopRV.metaView.writeValue (language := r2Language)
        { qAfterR with block := ⟨1⟩, instruction := 0 }
        (ty := witnessU8Ty) ⟨⟨⟨10⟩, []⟩, .virtual⟩ (.scalar (.int .u8 0)) =
        some { qAfterR with
          block := ⟨1⟩, instruction := 0
          virtualValues := [(⟨10⟩, .scalar (.int .u8 0)), (⟨11⟩, .other witnessLinDecl)] } := by
      with_unfolding_all rfl
    rw [hW1Eq] at hW1
    obtain rfl := Option.some.inj hW1
    have hSt2 : started₁ = { qAfterR with
        block := ⟨1⟩, instruction := 0
        virtualValues := [(⟨10⟩, .scalar (.int .u8 0)), (⟨11⟩, .other witnessLinDecl)] } := by
      have h := hBeg2
      split at h
      · simpa using h
      · rename_i hn; exact absurd (by with_unfolding_all decide) hn
    subst hSt2
    have hCopy11 := hWr2.1.2 (by with_unfolding_all rfl)
    cases hCopy11

/-- **Item 8 Witness C (Explicit `.bind v_x (.value v_y)` fixes the loop and simulates)**:
Enforcing the agreed ban on copy-propagating non-Copy virtual moves:
1. Emitting `.located 0 (.bind (register base v_x) (registerRead base (.value v_y)))` simulates
   `Memory`'s `bind x (.move y)` via `bind_virtual_explicit_step_simulates`, moving `Token` into
   distinct register `v_x` (`⟨13⟩`) and **erasing `v_y` (`⟨11⟩`) from `initialized`**!
2. After `w = makeTok()`, `DefNonInterfering rho_back own_back y v_y.id` holds AND
   `linLoopRV.metaView.Transfer backEdgeRV qBack' qIter2' false` **SUCCEEDS**, reaching
   the loop header. (The statement gives `R` after the explicit bind, not at the header.) -/
theorem linear_loop_explicit_bind_succeeds (orig1 orig2 : Origin) :
    let vFirst : SSAValue EarlyTy witnessU8Ty := ⟨0⟩
    let vY : SSAValue EarlyTy witnessLinTy := ⟨1⟩
    let vW : SSAValue EarlyTy witnessLinTy := ⟨2⟩
    let vX : SSAValue EarlyTy witnessLinTy := ⟨3⟩
    let rhoStore : Rho EarlyTy witnessLowering.literal :=
      fun p =>
        if p = ⟨1⟩ then some ⟨witnessLinTy, .value vY⟩
        else if p = ⟨2⟩ then some ⟨witnessU8Ty, .value vFirst⟩
        else none
    let ownStore : OwnerMap := fun w => if w = 1 then some ⟨1⟩ else none
    let qStore : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨2⟩, 0,
        [(⟨2⟩, .scalar (.int .u8 1)), (⟨1⟩, .other witnessLinDecl)], [],
        [⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩], [⟨2⟩, ⟨1⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let qStore' : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨2⟩, 0,
        [(⟨10⟩, .scalar (.int .u8 1)), (⟨11⟩, .other witnessLinDecl)], [],
        [⟨10⟩, ⟨11⟩], [⟨10⟩, ⟨11⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let backEdgeRV : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
      ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨12⟩, []⟩, .virtual⟩⟩]⟩
    ∃ q1 q1' q2' qIter2',
      linLoopRV.opStep (language := r2Language) qStore' q1'
        (.located orig1 (.bind (BIR.register r2Base vX) (BIR.registerRead r2Base (.value vY)))) false ∧
      linLoopMem.InstructionStepWith (language := r2Language) qStore q1 false false
        (.bind (ty := witnessLinTy) ⟨⟨⟨0⟩, []⟩, .virtual⟩ (.move ⟨⟨⟨1⟩, []⟩, .virtual⟩)) false ∧
      ⟨11⟩ ∉ q1'.initialized ∧
      R (language := r2Language) linLoopMem linLoopRV r2Base
        (updateRho (updateRho rhoStore ⟨1⟩ none) ⟨0⟩ (some ⟨witnessLinTy, .value vX⟩))
        (updateOwner (updateOwner ownStore vY.id none) vX.id (some ⟨0⟩))
        [] [] q1 q1' ∧
      linLoopRV.opStep (language := r2Language) q1' q2'
        (.located orig2 (.op (BIR.register r2Base vW) (opcode := .named ⟨"makeTok"⟩) () .nil [] [])) false ∧
      DefNonInterfering (language := r2Language) (lang := witnessLowering)
        (updateRho (updateRho (updateRho rhoStore ⟨1⟩ none) ⟨0⟩ (some ⟨witnessLinTy, .value vX⟩))
          ⟨3⟩ (some ⟨witnessLinTy, .value vW⟩))
        (updateOwner (updateOwner (updateOwner ownStore vY.id none) vX.id (some ⟨0⟩)) vW.id (some ⟨3⟩))
        ⟨1⟩ vY.id ∧
      linLoopRV.metaView.Transfer (language := r2Language) backEdgeRV q2' qIter2' false := by
  let vFirst : SSAValue EarlyTy witnessU8Ty := ⟨0⟩
  let vY : SSAValue EarlyTy witnessLinTy := ⟨1⟩
  let vW : SSAValue EarlyTy witnessLinTy := ⟨2⟩
  let vX : SSAValue EarlyTy witnessLinTy := ⟨3⟩
  let rhoStore : Rho EarlyTy witnessLowering.literal :=
    fun p =>
      if p = ⟨1⟩ then some ⟨witnessLinTy, .value vY⟩
      else if p = ⟨2⟩ then some ⟨witnessU8Ty, .value vFirst⟩
      else none
  let ownStore : OwnerMap := fun w => if w = 1 then some ⟨1⟩ else none
  let qStore : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨2⟩, 0,
      [(⟨2⟩, .scalar (.int .u8 1)), (⟨1⟩, .other witnessLinDecl)], [],
      [⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩], [⟨2⟩, ⟨1⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let qStore' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨2⟩, 0,
      [(⟨10⟩, .scalar (.int .u8 1)), (⟨11⟩, .other witnessLinDecl)], [],
      [⟨10⟩, ⟨11⟩], [⟨10⟩, ⟨11⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let qAfterBindRead' : MemoryRegisters r2Language witnessProfile :=
    { qStore' with initialized := [⟨10⟩], virtualValues := [(⟨10⟩, .scalar (.int .u8 1))] }
  let q1Stored' : MemoryRegisters r2Language witnessProfile :=
    { qAfterBindRead' with
      live := [⟨13⟩, ⟨10⟩, ⟨11⟩]
      initialized := [⟨13⟩, ⟨10⟩]
      virtualValues := [(⟨13⟩, .other witnessLinDecl), (⟨10⟩, .scalar (.int .u8 1))] }
  let q1' : MemoryRegisters r2Language witnessProfile := q1Stored'.advance
  let q2Stored' : MemoryRegisters r2Language witnessProfile :=
    { q1' with
      live := [⟨12⟩, ⟨13⟩, ⟨10⟩, ⟨11⟩]
      initialized := [⟨12⟩, ⟨13⟩, ⟨10⟩]
      virtualValues := [(⟨12⟩, .other witnessLinDecl), (⟨13⟩, .other witnessLinDecl),
        (⟨10⟩, .scalar (.int .u8 1))] }
  let q2' : MemoryRegisters r2Language witnessProfile := q2Stored'.advance
  let qAfterEdgeRead' : MemoryRegisters r2Language witnessProfile :=
    { q2' with
      initialized := [⟨13⟩, ⟨10⟩]
      virtualValues := [(⟨13⟩, .other witnessLinDecl), (⟨10⟩, .scalar (.int .u8 1))] }
  let qEntry' : MemoryRegisters r2Language witnessProfile :=
    { qAfterEdgeRead' with block := ⟨1⟩, instruction := 0 }
  let qAfterP1' : MemoryRegisters r2Language witnessProfile :=
    { qEntry' with
      virtualValues := [(⟨10⟩, .scalar (.int .u8 0)), (⟨13⟩, .other witnessLinDecl)] }
  let qIter2' : MemoryRegisters r2Language witnessProfile :=
    { qAfterP1' with
      initialized := [⟨11⟩, ⟨13⟩, ⟨10⟩]
      virtualValues := [(⟨11⟩, .other witnessLinDecl), (⟨10⟩, .scalar (.int .u8 0)),
        (⟨13⟩, .other witnessLinDecl)] }
  let backEdgeRV : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
    ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨12⟩, []⟩, .virtual⟩⟩]⟩
  have hRStore : R (language := r2Language) linLoopMem linLoopRV r2Base rhoStore ownStore [] [] qStore qStore' :=
    R.of_checkpoint {
      frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
      addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
      effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
      matKeysMat := (fun _ he => by cases he),
      initNodupMem := by decide, initNodupReg := by decide,
      ownBounded := Own.OwnIdsBounded.empty,
      noVirtAddrMem := fun _ _ => rfl, noVirtAddrReg := fun _ _ => rfl,
      noVirtMovedMem := (fun _ _ _ h => nomatch h),
      noVirtMovedReg := (fun _ _ _ h => nomatch h),
      noVirtZeroMem := (fun _ _ h => nomatch h),
      noVirtZeroReg := (fun _ _ h => nomatch h),
      matLiveAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 1 | 2 | 3 => cases hp | n + 4 => cases hp
      matInitAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 1 | 2 | 3 => cases hp | n + 4 => cases hp
      regLiveValid := fun p hp => by
        simp only [qStore', List.mem_cons, List.not_mem_nil, or_false] at hp
        rcases hp with rfl | rfl <;> exact Or.inr ⟨by decide, rfl⟩
      virtAgree := fun x xTy _ hTy hxInit => by
        simp only [qStore, List.mem_cons, List.not_mem_nil, or_false] at hxInit
        rcases hxInit with rfl | rfl
        · have hEq : witnessU8Ty = xTy := Option.some.inj hTy; subst hEq
          exact ⟨.value vFirst, rfl, rfl, by decide, by decide, rfl⟩
        · have hEq : witnessLinTy = xTy := Option.some.inj hTy; subst hEq
          exact ⟨.value vY, rfl, rfl, by decide, by decide, rfl⟩
      pendingAgree := fun _ h => nomatch h
      pendingNodup := List.nodup_nil
      pendingDisjointRho := fun _ h => nomatch h
      linearOwned := fun w wTy hwTy hwLin hwInit => by
        simp only [qStore', List.mem_cons, List.not_mem_nil, or_false] at hwInit
        rcases hwInit with hEq | hEq
        · have hw0 : w = 0 := by have := PlaceId.mk.inj hEq; dsimp [r2Base] at this; omega
          subst hw0; have hEqTy : witnessU8Ty = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
        · have hw1 : w = 1 := by have := PlaceId.mk.inj hEq; dsimp [r2Base] at this; omega
          subst hw1; have hEqTy : witnessLinTy = wTy := Option.some.inj hwTy; subst hEqTy
          exact Or.inr ⟨⟨1⟩, rfl, rfl, rfl, by decide, rfl⟩
      linearRhoOwner := fun x xTy reg _ hTy hLin _ hRho => by
        by_cases h1 : x = ⟨1⟩
        · subst h1
          simp only [rhoStore, ↓reduceIte] at hRho
          have hInj := Option.some.inj hRho
          have hTyEq : witnessLinTy = xTy := (Sigma.mk.inj hInj).1; subst hTyEq
          have hRegEq : reg = vY := (SSARead.value.inj (eq_of_heq (Sigma.mk.inj hInj).2)).symm
          subst hRegEq; rfl
        · by_cases h2 : x = ⟨2⟩
          · subst h2; have hEqTy : witnessU8Ty = xTy := Option.some.inj hTy; subst hEqTy; cases hLin
          · simp [rhoStore, h1, h2] at hRho }
  have hBindStepRV : linLoopRV.opStep (language := r2Language) qStore' q1'
      (.located orig1 (.bind (BIR.register r2Base vX) (BIR.registerRead r2Base (.value vY)))) false := by
    refine ⟨.other witnessLinDecl, qAfterBindRead', q1Stored', by with_unfolding_all rfl, ?_, rfl⟩
    simp only [Bool.false_or, ↓reduceIte]
    refine .cons (started := { qAfterBindRead' with live := [⟨13⟩, ⟨10⟩, ⟨11⟩] })
      ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
      ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
        (fun h => by cases h), by with_unfolding_all rfl,
        ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
      (.nil q1Stored')
  have hNonIntBind : DefNonInterfering (language := r2Language) (lang := witnessLowering)
      (updateRho rhoStore ⟨1⟩ none) (updateOwner ownStore vY.id none) ⟨0⟩ vX.id := by
    refine ⟨fun z sr _ hz => ?_, fun z hz => ?_⟩
    · by_cases h1 : z = ⟨1⟩
      · subst h1; simp [updateRho] at hz
      · by_cases h2 : z = ⟨2⟩
        · subst h2; simp only [updateRho, h1, ↓reduceIte, rhoStore] at hz
          obtain rfl := Option.some.inj hz.symm; decide
        · simp [updateRho, rhoStore, h1, h2] at hz
    · simp [updateOwner, ownStore, vX, vY] at hz
  obtain ⟨q1, hBindMem, hR1, _⟩ :=
    bind_virtual_explicit_step_simulates (language := r2Language) (lang := witnessLowering)
      (fn := witnessFn) (blk := ⟨2⟩) (instIdx := 0) (loads := []) (pending := [])
      linLoopCompat hRStore trivial (.virtualMove ⟨1⟩ (.value vY) rfl)
      ⟨rfl, rfl, by decide, by decide, rfl⟩
      rfl rfl (by decide) (fun h => absurd h (by decide)) rfl hNonIntBind hBindStepRV
  have hMakeTokRV : linLoopRV.opStep (language := r2Language) q1' q2'
      (.located orig2 (.op (BIR.register r2Base vW) (opcode := .named ⟨"makeTok"⟩) () .nil [] [])) false := by
    refine ⟨[], q1', [], .other witnessLinDecl, [], Memory.operationStore q1' false, q2Stored',
      rfl, rfl, rfl, Or.inr ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    simp only [Bool.false_or, ↓reduceIte]
    have hApp : Memory.applyOperation (Memory.prepareAddresses q1' []) false
        (Memory.operationStore q1' false) = q1' := by
      with_unfolding_all rfl
    rw [hApp]
    refine .cons (started := { q1' with live := [⟨12⟩, ⟨13⟩, ⟨10⟩, ⟨11⟩] })
      ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
      ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
        (fun h => by cases h), by with_unfolding_all rfl,
        ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
      (.nil q2Stored')
  have hNonIntBack : DefNonInterfering (language := r2Language) (lang := witnessLowering)
      (updateRho (updateRho (updateRho rhoStore ⟨1⟩ none) ⟨0⟩ (some ⟨witnessLinTy, .value vX⟩))
        ⟨3⟩ (some ⟨witnessLinTy, .value vW⟩))
      (updateOwner (updateOwner (updateOwner ownStore vY.id none) vX.id (some ⟨0⟩)) vW.id (some ⟨3⟩))
      ⟨1⟩ vY.id := by
    refine ⟨fun z sr hNe1 hz => ?_, fun z hz => ?_⟩
    · by_cases h3 : z = ⟨3⟩
      · subst h3; simp only [updateRho, ↓reduceIte] at hz; obtain rfl := Option.some.inj hz.symm; decide
      · by_cases h0 : z = ⟨0⟩
        · subst h0; simp only [updateRho, h3, ↓reduceIte] at hz; obtain rfl := Option.some.inj hz.symm; decide
        · by_cases h2 : z = ⟨2⟩
          · subst h2; simp only [updateRho, h3, h0, hNe1, ↓reduceIte, rhoStore] at hz
            obtain rfl := Option.some.inj hz.symm; decide
          · simp [updateRho, rhoStore, h3, h0, hNe1, h2] at hz
    · simp [updateOwner, ownStore, vY, vW, vX] at hz
  have hTransferRV : linLoopRV.metaView.Transfer (language := r2Language) backEdgeRV q2' qIter2' false := by
    refine ⟨[.scalar (.int .u8 0), .other witnessLinDecl], qAfterEdgeRead',
      ⟨⟨1⟩, [⟨witnessU8Ty, ⟨⟨⟨10⟩, []⟩, .virtual⟩⟩, ⟨witnessLinTy, ⟨⟨⟨11⟩, []⟩, .virtual⟩⟩],
        [], .jump ⟨⟨2⟩, []⟩, []⟩,
      by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    refine .cons (started := qEntry') rfl
      ⟨⟨by with_unfolding_all decide, fun _ => rfl⟩, (fun h => by cases h),
        by with_unfolding_all rfl, ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩ ?_
    refine .cons (started := qAfterP1') rfl
      ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
        (fun h => by cases h), by with_unfolding_all rfl,
        ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
      (.nil qIter2')
  exact ⟨q1, q1', q2', qIter2', hBindStepRV, hBindMem, by decide, hR1, hMakeTokRV, hNonIntBack, hTransferRV⟩

end Round2Witnesses

end Concrete.Memory.SSARenamingSpike
