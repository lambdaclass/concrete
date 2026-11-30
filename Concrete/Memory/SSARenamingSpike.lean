import Concrete.Interfaces.Contracts
import Concrete.Memory.SSARenamingStateWF
import Concrete.Memory.SSARenamingStepChoice
import Concrete.Interfaces.Formation
import Concrete.Memory.Placement
import Concrete.Memory.Refinement

/-!
# IR1 proof spike: `Memory → SSA` simulation invariant, `RenamingOf`, step proofs

Unsealed spike module for the IR1 redesign. It states local copies of the proposed IR1
carriers and proves step cases of the planned `RenamingOf.refines` directly against the
sealed `Memory` semantics (`Concrete.Interfaces.Contracts`, `ConcreteSpec.Core.Own`).
No sealed file is edited.

1. Local carriers and `RegView` semantics: `ReadMode`, `SSADest`, `CFGSite`, `SyntheticInst`
   (`transfer` destinations are materialized `Place`s by type), `RegOp`, `SpikeSSAInst`
   (no register-to-register `bind`: virtual moves are renamings), `DecodedSynthetic`, `SpikeRegView`, `opStep`, `opTrap`.
2. Ownership and address-id lemmas against the real `Memory` and `Own`:
   `NoVirtualAddressIds`, `canEnd_initialized_linear_virtual_false`,
   `ends_initialized_linear_virtual_impossible`, `canEnd_uninitialized_or_copy_virtual_true`,
   all under `ConcreteSpec.Core.Own.OwnIdsBounded` (defined once in `Own.lean`, implied by
   `Own.WellFormed`). Two witnesses go through `Memory.InstructionStepWith`, `Memory.canEnd`
   and `Memory.Ends` with a concrete `CoreLanguage` whose `operation` breaks the bound:
   `rogueMoved_breaks_linear_canEnd_and_ends` (an initialized linear root can be ended) and
   `rogueLoan_blocks_dead_copy_canEnd_and_ends` (a dead Copy register cannot be ended).
3. The simulation invariant `R`, with `FrameCompat` bounds restricted to materialized roots.
   `R` and its `StateRel` are purely relational: the unary facts of each side (the old
   `FrameRel` copies of duplicate-freedom, materialized keys, unaddressed/unmoved/non-zero
   virtual roots and bounded ownership) are read from `Memory.StateWF` of that side
   (`hWF : mem.StateWF q`, `hWF' : rv.metaView.StateWF q'`). Intermediate states get their
   `StateWF` from the primitive preservation lemmas below (`StateWF.readValue`, `.writes`,
   `.begins`, `.transfer`, ...), which take the static `Memory.VirtualRootsFieldless`.
4. Step cases that `InstRenames` produces. The write-permission hypothesis is stated on the
   actual state (`x ∈ q.initialized → isCopy ty ∧ x mutable`), so immutable and linear
   destinations are covered whenever the destination is uninitialized:
   - `synthetic_load_stutter_simulates`, `synthetic_loads_prefix_simulates` (target stutters);
   - `bind_virtual_zero_simulates`, `assign_virtual_zero_simulates` (source-only stutters for
     the zero-instruction `bindVirtual`/`assignVirtual`, all four `ReadRenames` cases);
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
uses `SSADest`, has no register-to-register `bind` (a virtual move, Copy or linear, is a
renaming; interference-breaking copies happen only at block-parameter edges, through the
capture jump of `Concrete.Memory.SSARenamingEdgeSpike`), and omits `load` (in `SyntheticInst`) and `addWithOverflow` (BIR-only). -/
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

/-- `prepareAddresses` only assigns address identities: the frame, the live and initialized roots
and the running flag stay. -/
theorem prepareAddresses_fields (state : MemoryRegisters language profile)
    (operands : List (Sigma (MemoryPlace language.operands.Ty))) :
    (Memory.prepareAddresses state operands).frame = state.frame ∧
      (Memory.prepareAddresses state operands).live = state.live ∧
      (Memory.prepareAddresses state operands).initialized = state.initialized ∧
      (Memory.prepareAddresses state operands).resourceExhausted = state.resourceExhausted := by
  rw [prepareAddresses_eq_foldl]
  induction operands generalizing state with
  | nil => exact ⟨rfl, rfl, rfl, rfl⟩
  | cons op rest ih =>
    rw [List.foldl_cons]
    obtain ⟨h1, h2, h3, h4⟩ := ih (prepareAddressOne state op)
    rw [h1, h2, h3, h4]
    unfold prepareAddressOne
    split <;> exact ⟨rfl, rfl, rfl, rfl⟩

private theorem prepareAddresses_frame (state : MemoryRegisters language profile)
    (operands : List (Sigma (MemoryPlace language.operands.Ty))) :
    (Memory.prepareAddresses state operands).frame = state.frame :=
  (prepareAddresses_fields state operands).1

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

/-- Choice-free `List.mem_erase_of_ne` (the core lemma depends on `Classical.choice`,
which the slice-0 trusted base forbids). -/
theorem cf_mem_erase_of_ne {α : Type} [BEq α] [LawfulBEq α] {a b : α} {l : List α}
    (h : a ≠ b) : a ∈ l.erase b ↔ a ∈ l := by
  induction l with
  | nil => exact Iff.rfl
  | cons x xs ih =>
    rw [List.erase_cons]
    cases hx : (x == b) with
    | true =>
      have hxb : x = b := eq_of_beq hx
      subst hxb
      refine ⟨List.Mem.tail _, fun hm => ?_⟩
      cases hm with
      | head => exact absurd rfl h
      | tail _ hm => exact hm
    | false =>
      refine ⟨fun hm => ?_, fun hm => ?_⟩
      · cases hm with
        | head => exact List.Mem.head _
        | tail _ hm => exact List.Mem.tail _ (ih.mp hm)
      · cases hm with
        | head => exact List.Mem.head _
        | tail _ hm => exact List.Mem.tail _ (ih.mpr hm)

/-- Choice-free `List.Nodup.not_mem_erase`. -/
theorem cf_nodup_not_mem_erase {α : Type} [BEq α] [LawfulBEq α] {a : α} {l : List α}
    (h : l.Nodup) : a ∉ l.erase a := by
  induction l with
  | nil => exact fun hm => nomatch hm
  | cons x xs ih =>
    rw [List.erase_cons]
    cases h with
    | cons hx hxs =>
      cases hb : (x == a) with
      | true =>
        have hxa : x = a := eq_of_beq hb
        subst hxa
        exact fun hm => hx x hm rfl
      | false =>
        intro hm
        cases hm with
        | head => rw [beq_self_eq_true] at hb; cases hb
        | tail _ hm => exact ih hxs hm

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

/-- A destination's write permission stated before the argument reads holds after them: the reads
only remove initialized roots. The `.op` steps take the weaker form, at the state after the reads,
which is what the `Memory` write checks (an argument read can move the destination out). -/
theorem readArgs_writePerm {memory : Memory lang profile} {tys : List language.operands.Ty}
    {args : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {q : MemoryRegisters language profile} {x : PlaceId} {ty : language.operands.Ty}
    (h : x ∈ q.initialized → language.operands.isCopy ty = true ∧
      ((AList.lookup memory.mutableLocals q.frame).getD []).contains x = true) :
    ∀ vs a, memory.readArgs args q = some (vs, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup memory.mutableLocals q.frame).getD []).contains x = true :=
  fun _ _ hr hIn => h ((readArgs_initialized_subset hr).1 x hIn)

/-- The single-read form of `readArgs_writePerm`, for `.bind`/`.assign`: a permission stated before
the source read holds after it. `virtual_zero_write_core` takes the after-read form, which is what
the `Memory` write checks; it is strictly weaker, and is the only form under which the self-move
`x := move x` of a linear `x` is admitted (the read un-initializes `x`, so the write is fresh). -/
theorem readValue_writePerm {memory : Memory lang profile} {ty : language.operands.Ty}
    {src : MemoryRead language.operands.Ty lang.literal ty}
    {q : MemoryRegisters language profile} {x : PlaceId}
    (h : x ∈ q.initialized → language.operands.isCopy ty = true ∧
      ((AList.lookup memory.mutableLocals q.frame).getD []).contains x = true) :
    ∀ v a, memory.readValue q src = some (v, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup memory.mutableLocals q.frame).getD []).contains x = true :=
  fun _ _ hr hIn => h ((readValue_initialized_subset hr).1 x hIn)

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
  /-- Every register-view virtual root is typed (the converse direction of `regVirtual`). -/
  regVirtTyped : ∀ p, rv.metaView.classAt fn p = some .virtual →
    ∃ ty, rv.metaView.rootType fn p = some ty
  regClassAboveBase : ∀ p, rv.metaView.classAt fn p = some .virtual → base ≤ p.id

/-- At most one initialized linear virtual root renames to a given register. -/
def LinearRhoUnique (mem : Memory lang profile) (fn : FnId) (init : List PlaceId)
    (rho : Rho language.operands.Ty lang.literal) : Prop :=
  ∀ x z tx tz (vx : SSAValue language.operands.Ty tx) (vz : SSAValue language.operands.Ty tz),
    mem.classAt fn x = some .virtual → mem.classAt fn z = some .virtual →
    mem.rootType fn x = some tx → mem.rootType fn z = some tz →
    language.operands.isCopy tx = false → language.operands.isCopy tz = false →
    x ∈ init → z ∈ init →
    rho x = some ⟨tx, .value vx⟩ → rho z = some ⟨tz, .value vz⟩ →
    vx.id = vz.id → x = z

/-- `virtAgree`'s literal arm, as an equation of lookups: the root's value is the decoded literal. -/
theorem virtAgree_literal_eq {V : Type} {o d : Option V} (h : ∃ v, d = some v ∧ o = some v) : o = d := by
  obtain ⟨_, h1, h2⟩ := h; rw [h1, h2]

/-- `virtAgree`'s literal arm from a lookup equation and a defined decoding. -/
theorem virtAgree_literal_of_eq {V : Type} {o d : Option V} (h : o = d) (hd : d.isSome) :
    ∃ v, d = some v ∧ o = some v := by
  cases d with
  | none => cases hd
  | some v => exact ⟨v, rfl, h⟩

theorem LinearRhoUnique.mono {mem : Memory lang profile} {fn : FnId} {init init' : List PlaceId}
    {rho : Rho language.operands.Ty lang.literal} (h : LinearRhoUnique mem fn init rho)
    (hI : ∀ y, mem.classAt fn y = some .virtual → y ∈ init' → y ∈ init) :
    LinearRhoUnique mem fn init' rho :=
  fun x z tx tz vx vz hxC hzC hxT hzT hxL hzL hxI hzI =>
    h x z tx tz vx vz hxC hzC hxT hzT hxL hzL (hI x hxC hxI) (hI z hzC hzI)

/-- **The shared part** of the state relation: the fields a callee's steps also change (bytes,
ownership, effects, address counter, exhaustion), so they are equal on both sides across every
frame. -/
structure Shared (q q' : MemoryRegisters language profile) : Prop where
  bytesEq : q'.bytes = q.bytes
  nextAddressIdEq : q'.nextAddressId = q.nextAddressId
  ownershipEq : q'.ownership = q.ownership
  effectsEq : q'.effects = q.effects
  exhaustedEq : q'.resourceExhausted = q.resourceExhausted

/-- **The frame part** of the state relation: the frame-local fields of one activation, stated
over a pair of `MemoryFrame`s, so that it applies to the active frame and to every saved caller
frame alike. Every field relates the two frames; facts about one frame alone come from
`Memory.FrameWF` (through `Memory.StateWF`) of its side. -/
structure FrameRel (mem : Memory lang profile) (rv : SpikeRegView lang profile)
    (base : Nat) (rho : Rho language.operands.Ty lang.literal) (pending : Pending language.operands.Ty language.operands.Val)
    (f f' : MemoryFrame language.operands.Val) : Prop where
  frameEq : f'.frame = f.frame
  zeroValuesEq : f'.zeroValues = f.zeroValues
  materializedEq : f'.materialized = f.materialized
  addressIdsEq : f'.addressIds = f.addressIds
  movedFieldsEq : f'.movedFields = f.movedFields
  matLiveAgree : ∀ p, mem.classAt f.frame p = some .materialized →
    (p ∈ f'.live ↔ p ∈ f.live)
  matInitAgree : ∀ p, mem.classAt f.frame p = some .materialized →
    (p ∈ f'.initialized ↔ p ∈ f.initialized)
  regLiveValid : ∀ p, p ∈ f'.live →
    (mem.classAt f.frame p = some .materialized ∧ p ∈ f.live) ∨
    (base ≤ p.id ∧ rv.metaView.classAt f'.frame p = some .virtual)
  /-- Each initialized virtual root `rho` tracks has its value in the lowering. A linear root is
  always tracked (`linearOwned` also needs it). A Copy root may be pruned: `rho` drops it, and
  the lowering need not keep its value (gap 5). -/
  virtAgree : ∀ x ty, mem.classAt f.frame x = some .virtual →
    mem.rootType f.frame x = some ty → x ∈ f.initialized →
    (language.operands.isCopy ty = true → rho x ≠ none) →
    ∃ sr : SSARead language.operands.Ty lang.literal ty,
      rho x = some ⟨ty, sr⟩ ∧
      match sr with
      -- A literal image decodes to the root's value. Under `LiteralCopy` it is never the image
      -- of a linear root (`FrameRel.linear_reg`).
      | .literal lit =>
        ∃ v, language.literal ty lit.encoding = some v ∧ AList.lookup f.virtualValues x = some v
      | .value v =>
        let r : PlaceId := ⟨base + v.id⟩
        rv.metaView.rootType f'.frame r = some ty ∧
        r ∈ f'.live ∧ r ∈ f'.initialized ∧
        AList.lookup f'.virtualValues r = AList.lookup f.virtualValues x
  pendingAgree : ∀ e ∈ pending,
    let r : PlaceId := ⟨base + e.2.1.id⟩
    rv.metaView.rootType f'.frame r = some e.1 ∧
    r ∈ f'.live ∧ r ∈ f'.initialized ∧
    AList.lookup f'.virtualValues r = some e.2.2
  pendingNodup : (pending.map fun e => e.2.1.id).Nodup
  pendingDisjointRho : ∀ e ∈ pending, ∀ x sr, rho x = some sr →
    match sr.2 with
    | .value v => v.id ≠ e.2.1.id
    | .literal _ => True
  linearOwned : ∀ v ty,
    rv.metaView.rootType f'.frame ⟨base + v⟩ = some ty →
    language.operands.isCopy ty = false →
    ⟨base + v⟩ ∈ f'.initialized →
    (∃ val, ⟨ty, ⟨v⟩, val⟩ ∈ pending) ∨
    (∃ x, mem.classAt f.frame x = some .virtual ∧
      mem.rootType f.frame x = some ty ∧
      x ∈ f.initialized ∧
      rho x = some ⟨ty, .value ⟨v⟩⟩)
  /-- Linear ownership is unique: at most one initialized linear virtual root renames to a
  given register. This replaces a separate owner map, which `rho` determines. -/
  linearRhoUnique : LinearRhoUnique mem f.frame f.initialized rho

/-- Pointwise state relation between a (post-pre-read) `Memory` state `q` and a `RegView`
state `q'` under renaming `rho` and pending synthetic-load
registers `pending`. It is purely relational: the unary facts of `q` and `q'` are their
`Memory.StateWF` (`mem.StateWF q`, `rv.metaView.StateWF q'`), taken alongside it. -/
structure StateRel (mem : Memory lang profile) (rv : SpikeRegView lang profile)
    (base : Nat) (rho : Rho language.operands.Ty lang.literal) (pending : Pending language.operands.Ty language.operands.Val)
    (q q' : MemoryRegisters language profile) : Prop
    extends Shared q q', FrameRel mem rv base rho pending q.toMemoryFrame q'.toMemoryFrame where
  callersAddressedEq :
    q'.callers.map (fun c => (c.caller.addressIds, c.caller.zeroValues)) =
      q.callers.map (fun c => (c.caller.addressIds, c.caller.zeroValues))

/-- Full simulation invariant `R`: relates `Memory` state `q` (which has not yet stepped
through the current instruction's synthetic-load prefix `preOps`) to `RegView` state `q'`
(which has already executed the `pending` loads) via the intermediate post-prefix `Memory`
read state `qMid`. At every instruction checkpoint (`preOps = []`, `pending = []`),
`qMid = q` and `R` reduces directly to `StateRel`. -/
def R (mem : Memory lang profile) (rv : SpikeRegView lang profile)
    (base : Nat) (rho : Rho language.operands.Ty lang.literal)
    (preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal)))
    (pending : Pending language.operands.Ty language.operands.Val)
    (q q' : MemoryRegisters language profile) : Prop :=
  ∃ qMid preVals,
    mem.readOperands preOps q = some (preVals, qMid) ∧
    pending.map (fun e => e.2.2) = preVals ∧
    StateRel mem rv base rho pending qMid q'

theorem R.of_checkpoint {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho [] q q') :
    R mem rv base rho [] [] q q' :=
  ⟨q, [], rfl, rfl, hRel⟩

theorem R.to_checkpoint {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hR : R mem rv base rho [] [] q q') :
    StateRel mem rv base rho [] q q' := by
  obtain ⟨qMid, preVals, hPre, _, hRel⟩ := hR
  simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hPre
  obtain ⟨_, rfl⟩ := hPre
  exact hRel

/-- **The exhausted pair.** Both states are exhausted and have the same effects, so both observe
`.resourceExhausted` (`ExhaustedRel.observation_agree`) after the same trace of effects. An
exhausting step lands here: the call and return exhaustion progress lemmas conclude it. -/
structure ExhaustedRel (q q' : MemoryRegisters language profile) : Prop where
  exhausted : q.resourceExhausted = true
  exhausted' : q'.resourceExhausted = true
  effectsEq : q'.effects = q.effects

/-! ### Literals are Copy

`LiteralCopy` is the `literal_copy` law that the landing reseal adds to `CoreLanguage`
(`literal ty bytes = some v → isCopy ty`). In Core it holds by construction: literal atoms are
`int`/`bool` (Slice1Syntax), typed scalar, and every scalar is Copy; `sliceLanguage.literal`
decodes only `.scalar (.int _)`. Until the reseal it is a hypothesis on the language. At the
reseal, `ExhaustionControl`'s linear cell literal must be reworked (build the cell with an op, or
make `cellTy` Copy). -/

/-- The `literal_copy` law, taken as a hypothesis on the language until the reseal. -/
def LiteralCopy (language : CoreLanguage) : Prop :=
  ∀ ty bytes v, language.literal ty bytes = some v → language.operands.isCopy ty = true

/-- **A linear root maps to a register.** Under `LiteralCopy`, `virtAgree`'s literal arm is
impossible for a linear root (it decodes a value, so its type is Copy), so the root is renamed to a
live, initialized register of its type holding its value. -/
theorem FrameRel.linear_reg {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {f f' : MemoryFrame language.operands.Val} (hLC : LiteralCopy language)
    (hRel : FrameRel mem rv base rho pending f f') {x : PlaceId} {ty : language.operands.Ty}
    (hCls : mem.classAt f.frame x = some .virtual) (hTy : mem.rootType f.frame x = some ty)
    (hInit : x ∈ f.initialized) (hLin : language.operands.isCopy ty = false) :
    ∃ v : SSAValue language.operands.Ty ty, rho x = some ⟨ty, .value v⟩ ∧
      rv.metaView.rootType f'.frame ⟨base + v.id⟩ = some ty ∧
      (⟨base + v.id⟩ : PlaceId) ∈ f'.live ∧ (⟨base + v.id⟩ : PlaceId) ∈ f'.initialized ∧
      AList.lookup f'.virtualValues ⟨base + v.id⟩ = AList.lookup f.virtualValues x := by
  obtain ⟨sr, hRho, hM⟩ := hRel.virtAgree x ty hCls hTy hInit (fun h => by rw [hLin] at h; cases h)
  cases sr with
  | literal lit =>
    obtain ⟨_, hL, -⟩ := hM
    rw [hLC _ _ _ hL] at hLin; cases hLin
  | value v => exact ⟨v, hRho, hM⟩

/-! ### Item 8: ownership is the `rho` alias

There is no separate owner map: a linear register is owned by the unique initialized linear
virtual root that `rho` renames to it (`linearOwned` + `linearRhoUnique`). Ownership transfer
on a zero-instruction linear move is the `rho` update itself. -/

theorem StateRel.rho_linear_injective {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q')
    {x z : PlaceId} {tx tz : language.operands.Ty}
    {vx : SSAValue language.operands.Ty tx} {vz : SSAValue language.operands.Ty tz}
    (hxCls : mem.classAt q.frame x = some .virtual) (hzCls : mem.classAt q.frame z = some .virtual)
    (hxTy : mem.rootType q.frame x = some tx) (hzTy : mem.rootType q.frame z = some tz)
    (hxLin : language.operands.isCopy tx = false) (hzLin : language.operands.isCopy tz = false)
    (hxInit : x ∈ q.initialized) (hzInit : z ∈ q.initialized)
    (hxRho : rho x = some ⟨tx, .value vx⟩) (hzRho : rho z = some ⟨tz, .value vz⟩)
    (hSame : vx.id = vz.id) : x = z :=
  hRel.linearRhoUnique x z tx tz vx vz hxCls hzCls hxTy hzTy hxLin hzLin hxInit hzInit
    hxRho hzRho hSame

def updateRho {Ty : Type} {Literal : Ty → Type}
    (rho : Rho Ty Literal) (x : PlaceId) (val : Option (Sigma (SSARead Ty Literal))) :
    Rho Ty Literal :=
  fun y => if y = x then val else rho y

/-- Updating `rho` at `x` keeps uniqueness when the new value is non-interfering (no other
root aliases a new register) and initialization outside `x` only shrinks. -/
theorem LinearRhoUnique.update {mem : Memory lang profile} {fn : FnId} {init init' : List PlaceId}
    {rho : Rho language.operands.Ty lang.literal} (h : LinearRhoUnique mem fn init rho)
    {x : PlaceId} {val : Option (Sigma (SSARead language.operands.Ty lang.literal))}
    (hI : ∀ y, mem.classAt fn y = some .virtual → y ∈ init' → y ≠ x → y ∈ init)
    (hFresh : ∀ ty (v : SSAValue language.operands.Ty ty), val = some ⟨ty, .value v⟩ →
      ∀ z tz (r : SSAValue language.operands.Ty tz), z ≠ x →
        mem.classAt fn z = some .virtual → mem.rootType fn z = some tz →
        language.operands.isCopy tz = false → z ∈ init' →
        rho z = some ⟨tz, .value r⟩ → r.id ≠ v.id) :
    LinearRhoUnique mem fn init' (updateRho rho x val) := by
  intro y z ty tz vy vz hyC hzC hyT hzT hyL hzL hyI hzI hyR hzR hS
  by_cases hy : y = x <;> by_cases hz : z = x
  · exact hy.trans hz.symm
  · simp only [updateRho, hy, hz, ↓reduceIte] at hyR hzR
    exact absurd hS (Ne.symm (hFresh ty vy hyR z tz vz hz hzC hzT hzL hzI hzR))
  · simp only [updateRho, hy, hz, ↓reduceIte] at hyR hzR
    exact absurd hS (hFresh tz vz hzR y ty vy hy hyC hyT hyL hyI hyR)
  · simp only [updateRho, hy, hz, ↓reduceIte] at hyR hzR
    exact h y z ty tz vy vz hyC hzC hyT hzT hyL hzL (hI y hyC hyI hy) (hI z hzC hzI hz) hyR hzR hS

/-! ## 4. Shape of Readable Inductive `RenamingOf` (Local to Spike) -/

/-- **Set-valued non-interference.** No root outside the re-pointed set `X` is aliased in
`rho` to a register in `P`. At a register definition `X = [dst]`, `P = [v]`
(`DefNonInterfering`). At an edge, `X` is the target's re-pointed roots (its virtual
parameters and carried roots) and `P` their header registers (`entryRho T '' X`). This
rules out loop lost-copy clobbering and linear loop re-entry stalls: a linear register's
owner is its unique `rho` alias. -/
def RootsNonInterfering (rho : Rho language.operands.Ty lang.literal)
    (X : List PlaceId) (P : List Nat) : Prop :=
  ∀ z sr, z ∉ X → rho z = some sr →
    match sr.2 with
    | .value reg => reg.id ∉ P
    | .literal _ => True

/-- Non-interference at a register definition `v` for virtual root `dst`: the case
`X = [dst]`, `P = [v]` of `RootsNonInterfering`. -/
def DefNonInterfering (rho : Rho language.operands.Ty lang.literal)
    (dst : PlaceId) (v : Nat) : Prop :=
  RootsNonInterfering rho [dst] [v]

theorem DefNonInterfering.apply {rho : Rho language.operands.Ty lang.literal} {dst : PlaceId}
    {v : Nat} (h : DefNonInterfering rho dst v) (z : PlaceId)
    (sr : Sigma (SSARead language.operands.Ty lang.literal)) (hz : z ≠ dst) (hr : rho z = some sr) :
    match sr.2 with
    | .value reg => reg.id ≠ v
    | .literal _ => True := by
  have h' := h z sr (by simpa using hz) hr
  obtain ⟨_, sr2⟩ := sr
  cases sr2 with
  | literal => trivial
  | value reg => simpa using h'

theorem LinearRhoUnique.update_literal {mem : Memory lang profile} {fn : FnId}
    {init init' : List PlaceId} {rho : Rho language.operands.Ty lang.literal}
    (h : LinearRhoUnique mem fn init rho) {x : PlaceId} {ty : language.operands.Ty}
    (lit : lang.literal ty)
    (hI : ∀ y, mem.classAt fn y = some .virtual → y ∈ init' → y ≠ x → y ∈ init) :
    LinearRhoUnique mem fn init' (updateRho rho x (some ⟨ty, .literal lit⟩)) :=
  h.update hI fun _ _ hEq => by
    cases (Sigma.mk.inj (Option.some.inj hEq)).1
    cases eq_of_heq (Sigma.mk.inj (Option.some.inj hEq)).2

theorem LinearRhoUnique.update_none {mem : Memory lang profile} {fn : FnId}
    {init init' : List PlaceId} {rho : Rho language.operands.Ty lang.literal}
    (h : LinearRhoUnique mem fn init rho) {x : PlaceId}
    (hI : ∀ y, mem.classAt fn y = some .virtual → y ∈ init' → y ≠ x → y ∈ init) :
    LinearRhoUnique mem fn init' (updateRho rho x none) :=
  h.update hI fun _ _ hEq => nomatch hEq

/-- A `Copy` root never owns a register, so any update at it keeps uniqueness. -/
theorem LinearRhoUnique.update_copy {mem : Memory lang profile} {fn : FnId}
    {init init' : List PlaceId} {rho : Rho language.operands.Ty lang.literal}
    (h : LinearRhoUnique mem fn init rho) {x : PlaceId} {ty : language.operands.Ty}
    {val : Option (Sigma (SSARead language.operands.Ty lang.literal))}
    (hTy : mem.rootType fn x = some ty) (hCopy : language.operands.isCopy ty = true)
    (hI : ∀ y, mem.classAt fn y = some .virtual → y ∈ init' → y ≠ x → y ∈ init) :
    LinearRhoUnique mem fn init' (updateRho rho x val) := by
  intro y z ty' tz vy vz hyC hzC hyT hzT hyL hzL hyI hzI hyR hzR hS
  have notX : ∀ {w tw}, mem.rootType fn w = some tw → language.operands.isCopy tw = false →
      w ≠ x := fun hw hl hEq => by
    subst hEq
    cases Option.some.inj (hTy.symm.trans hw)
    rw [hCopy] at hl; cases hl
  have hy := notX hyT hyL
  have hz := notX hzT hzL
  simp only [updateRho, hy, hz, ↓reduceIte] at hyR hzR
  exact h y z ty' tz vy vz hyC hzC hyT hzT hyL hzL (hI y hyC hyI hy) (hI z hzC hzI hz) hyR hzR hS

/-- A non-interfering definition of `x` as register `v` keeps linear ownership unique. -/
theorem DefNonInterfering.linearRhoUnique {mem : Memory lang profile} {fn : FnId}
    {init init' : List PlaceId} {rho : Rho language.operands.Ty lang.literal}
    {x : PlaceId} {ty : language.operands.Ty} {v : SSAValue language.operands.Ty ty}
    (hNonInt : DefNonInterfering rho x v.id) (h : LinearRhoUnique mem fn init rho)
    (hI : ∀ y, mem.classAt fn y = some .virtual → y ∈ init' → y ≠ x → y ∈ init) :
    LinearRhoUnique mem fn init' (updateRho rho x (some ⟨ty, .value v⟩)) :=
  h.update hI fun _ _ hEq z _ _ hz _ _ _ _ hr => by
    obtain ⟨rfl, hV⟩ := Sigma.mk.inj (Option.some.inj hEq)
    cases SSARead.value.inj (eq_of_heq hV)
    exact hNonInt.apply z _ hz hr

/-- Readable inductive relation matching a single `MemoryRead` to an optional synthetic
`load` plus an `SSARead`. Materialized reads emit `.synthetic (.instOperand ...) (.load mode v p)`
with exact `ReadMode` and fresh `v`. -/
inductive ReadRenames (site : CFGSite)
    (rho : Rho language.operands.Ty lang.literal) :
    {ty : language.operands.Ty} →
    MemoryRead language.operands.Ty lang.literal ty →
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    SSARead language.operands.Ty lang.literal ty →
    Rho language.operands.Ty lang.literal →
    Prop where
  | literal {ty : language.operands.Ty} (lit : lang.literal ty) :
      ReadRenames site rho (.literal lit) [] (.literal lit) rho
  | virtualCopy {ty : language.operands.Ty} (x : PlaceId)
      (sr : SSARead language.operands.Ty lang.literal ty) :
      rho x = some ⟨ty, sr⟩ →
      ReadRenames site rho
        (.copy ⟨⟨x, []⟩, .virtual⟩) [] sr rho
  | virtualMove {ty : language.operands.Ty} (x : PlaceId)
      (sr : SSARead language.operands.Ty lang.literal ty) :
      rho x = some ⟨ty, sr⟩ →
      ReadRenames site rho
        (.move ⟨⟨x, []⟩, .virtual⟩) [] sr
        (updateRho rho x none)
  | materializedLoad {ty : language.operands.Ty} (mode : ReadMode)
      (p : Place language.operands.Ty ty) (v : SSAValue language.operands.Ty ty) :
      (∀ z sr, rho z = some sr → match sr.2 with | .value r => r.id ≠ v.id | .literal _ => True) →
      ReadRenames site rho
        (mode.toMemoryRead ⟨p, .materialized⟩)
        [.synthetic site (.load mode v p)]
        (.value v) rho

/-- Left-to-right operand list renaming: enforces that synthetic pre-loads occur in the
exact operand evaluation order of `Memory.readArgs`. -/
inductive ArgsRename (siteOf : Nat → CFGSite) :
    Nat →
    Rho language.operands.Ty lang.literal →
    {tys : List language.operands.Ty} →
    Args (MemoryRead language.operands.Ty lang.literal) tys →
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    Args (SSARead language.operands.Ty lang.literal) tys →
    Rho language.operands.Ty lang.literal → Prop where
  | nil {opIdx : Nat} {rho : Rho language.operands.Ty lang.literal} :
      ArgsRename siteOf opIdx rho .nil [] .nil rho
  | cons {opIdx : Nat} {ty : language.operands.Ty} {tys : List language.operands.Ty}
      {rho0 rho1 rho2 : Rho language.operands.Ty lang.literal}
      {mArg : MemoryRead language.operands.Ty lang.literal ty}
      {mRest : Args (MemoryRead language.operands.Ty lang.literal) tys}
      {lHead lTail : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sArg : SSARead language.operands.Ty lang.literal ty}
      {sRest : Args (SSARead language.operands.Ty lang.literal) tys} :
      ReadRenames (siteOf opIdx) rho0 mArg lHead sArg rho1 →
      ArgsRename siteOf (opIdx + 1) rho1 mRest lTail sRest rho2 →
      ArgsRename siteOf opIdx rho0 (.cons mArg mRest) (lHead ++ lTail) (.cons sArg sRest) rho2

/-- Destination renaming: virtual root → fresh/non-interfering `.reg v`;
materialized place → `.place p`. -/
inductive DestRenames (rho : Rho language.operands.Ty lang.literal) :
    {ty : language.operands.Ty} →
    MemoryPlace language.operands.Ty ty →
    SSADest language.operands.Ty ty →
    Rho language.operands.Ty lang.literal → Prop where
  | virtual {ty : language.operands.Ty} (x : PlaceId) (v : SSAValue language.operands.Ty ty) :
      DefNonInterfering rho x v.id →
      DestRenames rho ⟨⟨x, []⟩, .virtual⟩ (.reg v)
        (updateRho rho x (some ⟨ty, .value v⟩))
  | materialized {ty : language.operands.Ty} (p : Place language.operands.Ty ty) :
      DestRenames rho ⟨p, .materialized⟩ (.place p) rho

/-- Left-to-right renaming of a call's operand list (`Memory.readOperands` order): the list
counterpart of `ArgsRename`. -/
inductive OperandsRename (siteOf : Nat → CFGSite) :
    Nat →
    Rho language.operands.Ty lang.literal →
    List (Sigma (MemoryRead language.operands.Ty lang.literal)) →
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    List (Sigma (SSARead language.operands.Ty lang.literal)) →
    Rho language.operands.Ty lang.literal → Prop where
  | nil {opIdx : Nat} {rho : Rho language.operands.Ty lang.literal} :
      OperandsRename siteOf opIdx rho [] [] [] rho
  | cons {opIdx : Nat} {ty : language.operands.Ty}
      {rho0 rho1 rho2 : Rho language.operands.Ty lang.literal}
      {mArg : MemoryRead language.operands.Ty lang.literal ty}
      {mRest : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {lHead lTail : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sArg : SSARead language.operands.Ty lang.literal ty}
      {sRest : List (Sigma (SSARead language.operands.Ty lang.literal))} :
      ReadRenames (siteOf opIdx) rho0 mArg lHead sArg rho1 →
      OperandsRename siteOf (opIdx + 1) rho1 mRest lTail sRest rho2 →
      OperandsRename siteOf opIdx rho0 (⟨ty, mArg⟩ :: mRest) (lHead ++ lTail) (⟨ty, sArg⟩ :: sRest) rho2

/-- An optional destination renames as `DestRenames`, or is absent on both sides. -/
inductive OptDestRenames (rho : Rho language.operands.Ty lang.literal) :
    Option (Sigma (MemoryPlace language.operands.Ty)) →
    Option (Sigma (SSADest language.operands.Ty)) →
    Rho language.operands.Ty lang.literal → Prop where
  | none : OptDestRenames rho none none rho
  | some {ty : language.operands.Ty} {mDst : MemoryPlace language.operands.Ty ty}
      {sDst : SSADest language.operands.Ty ty} {rho' : Rho language.operands.Ty lang.literal} :
      DestRenames rho mDst sDst rho' → OptDestRenames rho (some ⟨ty, mDst⟩) (some ⟨ty, sDst⟩) rho'

/-- Readable inductive relation for a single `MemoryInst` lowering to `RegOp`s plus
boundary origins (for 0-instruction virtual renames / virtual lifetime erasures).
Virtual `bind`/`assign` are zero-instruction renamings (`bindVirtual`/`assignVirtual`, a
source-only stutter); this is the only form (Item 8, decided: ownership transfer by alias). -/
inductive InstRenames (fn : FnId) (blk : BlockId) (instIdx : Nat) :
    Rho language.operands.Ty lang.literal →
    LocatedOp (MemoryInst lang) →
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    List Origin →
    Rho language.operands.Ty lang.literal → Prop where
  | bindVirtual {ty : language.operands.Ty}
      {rho0 rho1 : Rho language.operands.Ty lang.literal}
      {orig : Origin} {x : PlaceId}
      {mSrc : MemoryRead language.operands.Ty lang.literal ty}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sSrc : SSARead language.operands.Ty lang.literal ty} :
      ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1 →
      InstRenames fn blk instIdx rho0
        ⟨orig, .bind ⟨⟨x, []⟩, .virtual⟩ mSrc⟩ loads [orig]
        (updateRho rho1 x (some ⟨ty, sSrc⟩))
  | bindMaterialized {ty : language.operands.Ty}
      {rho0 rho1 : Rho language.operands.Ty lang.literal}
      {orig : Origin} {p : Place language.operands.Ty ty}
      {mSrc : MemoryRead language.operands.Ty lang.literal ty}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sSrc : SSARead language.operands.Ty lang.literal ty} :
      ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1 →
      InstRenames fn blk instIdx rho0
        ⟨orig, .bind ⟨p, .materialized⟩ mSrc⟩
        (loads ++ [.located orig (.assign p sSrc)]) [] rho1
  | assignVirtual {ty : language.operands.Ty}
      {rho0 rho1 : Rho language.operands.Ty lang.literal}
      {orig : Origin} {x : PlaceId}
      {mSrc : MemoryRead language.operands.Ty lang.literal ty}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sSrc : SSARead language.operands.Ty lang.literal ty} :
      ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1 →
      InstRenames fn blk instIdx rho0
        ⟨orig, .assign ⟨⟨x, []⟩, .virtual⟩ mSrc⟩ loads [orig]
        (updateRho rho1 x (some ⟨ty, sSrc⟩))
  | assignMaterialized {ty : language.operands.Ty}
      {rho0 rho1 : Rho language.operands.Ty lang.literal}
      {orig : Origin} {p : Place language.operands.Ty ty}
      {mSrc : MemoryRead language.operands.Ty lang.literal ty}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sSrc : SSARead language.operands.Ty lang.literal ty} :
      ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1 →
      InstRenames fn blk instIdx rho0
        ⟨orig, .assign ⟨p, .materialized⟩ mSrc⟩
        (loads ++ [.located orig (.assign p sSrc)]) [] rho1
  | op {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
      {rho0 rho1 rho2 : Rho language.operands.Ty lang.literal}
      {orig : Origin} {mDst : MemoryPlace language.operands.Ty ty}
      {fop : lang.operation opcode types ty}
      {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
      {checks : List OperationCheck}
      {mAddrs : List (Sigma (Place language.operands.Ty))}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
      {sDst : SSADest language.operands.Ty ty} :
      ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1 →
      DestRenames rho1 mDst sDst rho2 →
      InstRenames fn blk instIdx rho0
        ⟨orig, .op mDst fop mArgs checks (mAddrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)⟩
        (loads ++ [.located orig (.op sDst fop sArgs checks mAddrs)]) [] rho2
  | beginVirtual {rho : Rho language.operands.Ty lang.literal}
      {orig : Origin} {x : PlaceId} :
      InstRenames fn blk instIdx rho ⟨orig, .beginLifetime x⟩ [] [orig] rho
  | beginMaterialized {rho : Rho language.operands.Ty lang.literal}
      {orig : Origin} {x : PlaceId} :
      InstRenames fn blk instIdx rho ⟨orig, .beginLifetime x⟩
        [.located orig (.beginLifetime x)] [] rho
  | endVirtual {rho : Rho language.operands.Ty lang.literal}
      {orig : Origin} {x : PlaceId} :
      InstRenames fn blk instIdx rho ⟨orig, .endLifetime x⟩ [] [orig]
        (updateRho rho x none)
  | endMaterialized {rho : Rho language.operands.Ty lang.literal}
      {orig : Origin} {x : PlaceId} :
      InstRenames fn blk instIdx rho ⟨orig, .endLifetime x⟩
        [.located orig (.endLifetime x)] [] rho
  /-- A call: the operands rename left to right with their synthetic loads (`OperandsRename`,
  rho0 to rho1), the optional destination renames from rho1 (`OptDestRenames`, to rho2), and the
  lowered call keeps the callee and the checks. The callee's entry is renamed once per function
  (`EntryRenames`), not per call site. -/
  | call {callee : FnId} {rho0 rho1 rho2 : Rho language.operands.Ty lang.literal}
      {orig : Origin} {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
      {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {checks : List OperationCheck}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sArgs : List (Sigma (SSARead language.operands.Ty lang.literal))}
      {sDst : Option (Sigma (SSADest language.operands.Ty))} :
      OperandsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1 →
      OptDestRenames rho1 mDst sDst rho2 →
      InstRenames fn blk instIdx rho0 ⟨orig, .call callee mDst mArgs checks⟩
        (loads ++ [.located orig (.call callee sDst sArgs checks)]) [] rho2

/-- Sequence of instruction renamings along a basic block. -/
inductive InstsRename (fn : FnId) (blk : BlockId) :
    Nat → Rho language.operands.Ty lang.literal →
    List (LocatedOp (MemoryInst lang)) →
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) →
    List Origin →
    Rho language.operands.Ty lang.literal → Prop where
  | nil {idx : Nat} {rho : Rho language.operands.Ty lang.literal} :
      InstsRename fn blk idx rho [] [] [] rho
  | cons {idx : Nat} {rho0 rho1 rho2 : Rho language.operands.Ty lang.literal}
      {op : LocatedOp (MemoryInst lang)} {rest : List (LocatedOp (MemoryInst lang))}
      {ops1 ops2 : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {b1 b2 : List Origin} :
      InstRenames fn blk idx rho0 op ops1 b1 rho1 →
      InstsRename fn blk (idx + 1) rho1 rest ops2 b2 rho2 →
      InstsRename fn blk idx rho0 (op :: rest) (ops1 ++ ops2) (b1 ++ b2) rho2

/-- Finite per-function renaming witness audited by `RenamingOf` (and checked by
`checkRenaming` in Phase 3). -/
structure RenamingWitness (Ty : Type) (Literal : Ty → Type) where
  blockMap : BlockId → Option BlockId
  entryRho : BlockId → Rho Ty Literal

/- `RenamingOf` itself, with its edge clause, is in `SSARenamingEdgeClause`. -/

/-! ## 5. Shared Step-Preservation Helpers & Fully Proved Step Cases -/

/-- Convenience helper: `StateRel` is invariant under changing `block`/`instruction` (which
are tracked externally by the CFG correspondence, not inside `StateRel`). -/
theorem StateRel.with_pc {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q')
    (b₁ : BlockId) (pc₁ : Nat) (b₂ : BlockId) (pc₂ : Nat) :
    StateRel mem rv base rho pending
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
    matLiveAgree := hRel.matLiveAgree
    matInitAgree := hRel.matInitAgree
    regLiveValid := hRel.regLiveValid
    virtAgree := hRel.virtAgree
    pendingAgree := hRel.pendingAgree
    pendingNodup := hRel.pendingNodup
    pendingDisjointRho := hRel.pendingDisjointRho
    linearOwned := hRel.linearOwned
    linearRhoUnique := hRel.linearRhoUnique }

theorem StateRel.advance_both {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q') :
    StateRel mem rv base rho pending q.advance q'.advance :=
  hRel.with_pc q.block (q.instruction + 1) q'.block (q'.instruction + 1)

theorem StateRel.advance_mem {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q') :
    StateRel mem rv base rho pending q.advance q' :=
  hRel.with_pc q.block (q.instruction + 1) q'.block q'.instruction

theorem StateRel.append_effects {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q')
    (eff : List language.operands.Event) :
    StateRel mem rv base rho pending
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
    matLiveAgree := hRel.matLiveAgree
    matInitAgree := hRel.matInitAgree
    regLiveValid := hRel.regLiveValid
    virtAgree := hRel.virtAgree
    pendingAgree := hRel.pendingAgree
    pendingNodup := hRel.pendingNodup
    pendingDisjointRho := hRel.pendingDisjointRho
    linearOwned := hRel.linearOwned
    linearRhoUnique := hRel.linearRhoUnique }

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

/-- The frame part of `Memory.readOperands_frame`. -/
theorem readOperands_frame {memory : Memory lang profile}
    {xs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s0 s1 : MemoryRegisters language profile} {vs : List language.operands.Val}
    (h : memory.readOperands xs s0 = some (vs, s1)) :
    s1.frame = s0.frame :=
  (Memory.readOperands_frame h).frame

/-- Operand reads keep the effects. -/
theorem readOperands_effects {memory : Memory lang profile}
    {xs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s0 s1 : MemoryRegisters language profile} {vs : List language.operands.Val}
    (h : memory.readOperands xs s0 = some (vs, s1)) :
    s1.effects = s0.effects := by
  induction xs generalizing s0 vs with
  | nil =>
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at h
    exact congrArg (fun s => s.effects) h.2.symm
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
        exact (ih ht).trans (readValue_frame_effects_inst hr).2.1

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

/-! ### `Memory.StateWF` under reads

The read primitives keep the reachable-state invariant (`SSARenamingStateWF`). They sit here,
before the read simulations, which take the invariant of the states they read from. -/

theorem loadValue_validPlace {memory : Memory lang profile} {s : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    (h : memory.loadValue s p = some v) : memory.validPlace s p = true := by
  unfold Memory.loadValue at h
  split at h
  · unfold Memory.loadBacking at h
    cases hv : memory.validPlace s p
    · simp [hv] at h
    · rfl
  · cases h

/-- A valid place with a field path is not rooted at a virtual root. -/
theorem validPlace_path_not_virtual {memory : Memory lang profile} (hVF : memory.VirtualRootsFieldless)
    {s : MemoryRegisters language profile} {ty : language.operands.Ty}
    {p : MemoryPlace language.operands.Ty ty} (hV : memory.validPlace s p = true)
    (hP : p.logical.path ≠ []) : memory.classAt s.frame p.logical.root ≠ some .virtual := by
  letI := language.typeDecidableEq
  intro hvirt
  unfold Memory.validPlace at hV
  have hd := (of_decide_eq_true hV).2
  cases hrt : memory.rootType s.frame p.logical.root with
  | none => rw [hrt] at hd; cases hd
  | some rt =>
    rw [hrt] at hd
    obtain ⟨⟨root, path⟩, cls⟩ := p
    cases path with
    | nil => exact hP rfl
    | cons fld rest =>
      have hn := hVF _ _ _ hvirt hrt fld
      simp only [Option.bind_eq_bind, Option.bind_some, List.foldlM_cons, hn] at hd
      cases hd

theorem _root_.Concrete.Interfaces.Memory.StateWF.readValue {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (h : memory.StateWF s) (hR : memory.readValue s rd = some (v, s')) :
    memory.StateWF s' := by
  cases rd with
  | literal lit =>
    rw [Memory.readLiteral_eq] at hR
    obtain ⟨_, _, hR⟩ := Option.map_eq_some_iff.mp hR
    cases (Prod.mk.inj hR).2
    exact h
  | copy p =>
    obtain rfl := ((Memory.copyRead_iff memory s p v s').mp hR).2.2.2
    exact h
  | move p =>
    simp only [Memory.readValue, bind, Option.bind] at hR
    cases ho : Own.move (memory.ownerView s p.logical.root ty .owned).1
        (memory.ownerView s p.logical.root ty .owned).2 <;>
      cases hv : memory.loadValue s p <;> simp only [ho, hv] at hR <;> try contradiction
    split at hR
    · next hP =>
      obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj hR)
      have hNV : memory.classAt s.frame p.logical.root ≠ some .virtual :=
        validPlace_path_not_virtual hVF (loadValue_validPlace hv)
          (fun e => by rw [e] at hP; cases hP)
      refine h.of_frame (h.current.transport rfl h.current.toFrameCore.congr h.current.initNodup
        h.current.initLive (fun e he => .inl he) (fun _ _ hx => hx) (fun e he => ?_)
        (fun r v hm => .inl ⟨v, hm⟩) (Nat.le_refl _)) h.ownBounded
      rcases List.mem_cons.mp he with rfl | he
      · exact .inr hNV
      · exact .inl he
    · obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj hR)
      refine h.of_frame (h.current.transport rfl h.current.toFrameCore.congr (h.current.initNodup.erase _)
        (fun p hp => h.current.initLive p (List.mem_of_mem_erase hp)) (fun e he => .inl he)
        (fun _ _ hx => hx) (fun e he => .inl he)
        (fun r v hm => .inl ⟨v, alist_mem_erase_of_mem hm⟩) (Nat.le_refl _))
        (commitOwner_idsBounded h.ownBounded)

theorem readValue_next {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (hR : memory.readValue s rd = some (v, s')) :
    s'.nextAddressId = s.nextAddressId :=
  (readValue_initialized_subset hR).2.2.2.2.2.1

theorem _root_.Concrete.Interfaces.Memory.StateWF.readOperands {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) :
    ∀ {xs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {s s' : MemoryRegisters language profile} {vs : List language.operands.Val},
      memory.StateWF s → memory.readOperands xs s = some (vs, s') →
      memory.StateWF s' ∧ s'.nextAddressId = s.nextAddressId
  | [], s, s', vs, h, hR => by
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hR
    obtain ⟨_, rfl⟩ := hR
    exact ⟨h, rfl⟩
  | ⟨_, rd⟩ :: rest, s, s', vs, h, hR => by
    simp only [Memory.readOperands, bind, Option.bind] at hR
    cases h1 : memory.readValue s rd with
    | none => simp [h1] at hR
    | some p1 =>
      obtain ⟨v, s1⟩ := p1
      simp only [h1] at hR
      cases h2 : memory.readOperands rest s1 with
      | none => simp [h2] at hR
      | some p2 =>
        obtain ⟨vs', s2⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at hR
        obtain ⟨_, rfl⟩ := hR
        obtain ⟨hw, hn⟩ := Concrete.Interfaces.Memory.StateWF.readOperands hVF (h.readValue hVF h1) h2
        exact ⟨hw, hn.trans (readValue_next h1)⟩

theorem _root_.Concrete.Interfaces.Memory.StateWF.readArgs {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) :
    ∀ {tys : List language.operands.Ty} {args : Args (MemoryRead language.operands.Ty lang.literal) tys}
      {s s' : MemoryRegisters language profile} {vs : List language.operands.Val},
      memory.StateWF s → memory.readArgs args s = some (vs, s') → memory.StateWF s'
  | _, .nil, s, s', vs, h, hR => by
    simp only [Memory.readArgs, Option.some.injEq, Prod.mk.injEq] at hR
    obtain ⟨_, rfl⟩ := hR
    exact h
  | _, .cons rd rest, s, s', vs, h, hR => by
    simp only [Memory.readArgs, bind, Option.bind] at hR
    cases h1 : memory.readValue s rd with
    | none => simp [h1] at hR
    | some p1 =>
      obtain ⟨v, s1⟩ := p1
      simp only [h1] at hR
      cases h2 : memory.readArgs rest s1 with
      | none => simp [h2] at hR
      | some p2 =>
        obtain ⟨vs', s2⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at hR
        obtain ⟨_, rfl⟩ := hR
        exact Concrete.Interfaces.Memory.StateWF.readArgs hVF (h.readValue hVF h1) h2

/-! ### `Memory.StateWF` under writes, `Begins` and parameter writes -/

theorem replaceLocal_shape {tbl : AList PlaceId language.operands.Val} {ty : language.operands.Ty}
    {l : Place language.operands.Ty ty} {v : language.operands.Val}
    {t : AList PlaceId language.operands.Val}
    (hR : Memory.replaceLocal (language := language) tbl l v = some t) :
    ∃ st, t = (l.root, st) :: AList.erase tbl l.root := by
  unfold Memory.replaceLocal at hR
  simp only [bind, Option.bind, pure] at hR
  split at hR
  · exact ⟨_, (Option.some.inj hR).symm⟩
  · cases hb : AList.lookup tbl l.root with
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

/-- A write to a valid place. Validity ties the storage annotation to the root's class, so a
zero-size value is recorded only for a materialized root. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.writeValue {memory : Memory lang profile}
    {s s' : MemoryRegisters language profile} {ty : language.operands.Ty}
    {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val} {c : Nat}
    (h : memory.StateWF s) (hValid : memory.validPlace s p = true)
    (hW : memory.writeValue s p v c = some s') : memory.StateWF s' := by
  letI := language.typeDecidableEq
  have hCls : memory.classAt s.frame p.logical.root = some p.storage := by
    unfold Memory.validPlace at hValid
    exact (of_decide_eq_true hValid).1
  unfold Memory.writeValue at hW
  dsimp only at hW
  by_cases hG : (!s.live.contains p.logical.root || !memory.mayInitialize s p c) = true
  · simp only [hG, ↓reduceIte] at hW; cases hW
  have hG' := Bool.eq_false_iff.mpr hG
  simp only [hG', Bool.false_eq_true, ↓reduceIte] at hW
  have hLive : p.logical.root ∈ s.live := by
    simp only [Bool.or_eq_false_iff, Bool.not_eq_eq_eq_not] at hG'
    exact List.contains_iff_mem.mp (by simpa using hG'.1)
  cases hA : memory.authorizeWrite s p c with
  | none => rw [hA] at hW; cases hW
  | some owners =>
    rw [hA] at hW
    simp only [bind, Option.bind] at hW
    have hMW : memory.StateWF (Memory.markWritten s p owners) := by
      refine h.of_frame (h.current.transport rfl h.current.toFrameCore.congr ?_ ?_ (fun e he => .inl he)
        (fun _ _ hx => hx) (fun e he => .inl ((List.mem_filter.mp he).1))
        (fun r v hm => .inl ⟨v, hm⟩) (Nat.le_refl _)) ?_
      · show (if s.initialized.contains p.logical.root then s.initialized
          else p.logical.root :: s.initialized).Nodup
        split
        · exact h.current.initNodup
        · next hc =>
          exact List.nodup_cons.mpr ⟨fun hm => hc (List.contains_iff_mem.mpr hm), h.current.initNodup⟩
      · show ∀ x ∈ (if s.initialized.contains p.logical.root then s.initialized
          else p.logical.root :: s.initialized), x ∈ s.live
        split
        · exact h.current.initLive
        · intro x hx
          rcases List.mem_cons.mp hx with rfl | hx
          · exact hLive
          · exact h.current.initLive x hx
      · show Own.OwnIdsBounded (if p.logical.path.isEmpty then _ else s.ownership)
        split
        · exact commitOwner_idsBounded h.ownBounded
        · exact h.ownBounded
    obtain ⟨l, cls⟩ := p
    cases cls with
    | virtual =>
      dsimp only at hW
      cases hR : Memory.replaceLocal (language := language)
          (Memory.markWritten s ⟨l, .virtual⟩ owners).virtualValues l v with
      | none => rw [hR] at hW; cases hW
      | some t =>
        rw [hR] at hW
        simp only [pure, Option.some.injEq] at hW
        subst hW
        exact hMW.congr
    | materialized =>
      dsimp only at hW
      split at hW
      · cases hR : Memory.replaceLocal (language := language)
            (Memory.markWritten s ⟨l, .materialized⟩ owners).zeroValues l v with
        | none => rw [hR] at hW; cases hW
        | some t =>
          rw [hR] at hW
          simp only [pure, Option.some.injEq] at hW
          subst hW
          obtain ⟨st, rfl⟩ := replaceLocal_shape hR
          refine hMW.of_frame (hMW.current.transport rfl hMW.current.toFrameCore.congr hMW.current.initNodup
            hMW.current.initLive (fun e he => .inl he) (fun _ _ hx => hx) (fun e he => .inl he)
            (fun r v hm => ?_) (Nat.le_refl _)) hMW.ownBounded
          rcases List.mem_cons.mp hm with he | hm
          · cases he
            right
            show memory.classAt s.frame l.root ≠ some .virtual
            rw [hCls]; exact fun e => by cases e
          · exact .inl ⟨v, alist_mem_erase_of_mem hm⟩
      · cases hrg : memory.rangeAt (Memory.markWritten s ⟨l, .materialized⟩ owners) l with
        | none => rw [hrg] at hW; cases hW
        | some rg =>
          rw [hrg] at hW
          simp only at hW
          cases hbr : Memory.byteRuns profile.memoryTarget ty v with
          | none => rw [hbr] at hW; cases hW
          | some runs =>
            rw [hbr] at hW
            simp only at hW
            cases hsr : Memory.storeRuns profile.memoryTarget c rg runs
                (Memory.markWritten s ⟨l, .materialized⟩ owners).bytes with
            | none => rw [hsr] at hW; cases hW
            | some bs =>
              rw [hsr] at hW
              simp only [pure, Option.some.injEq] at hW
              subst hW
              exact hMW.congr

theorem _root_.Concrete.Interfaces.Memory.StateWF.writes {memory : Memory lang profile}
    {s s' : MemoryRegisters language profile} {ty : language.operands.Ty}
    {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val} {c : Nat}
    (h : memory.StateWF s) (hW : memory.Writes s p v s' c) : memory.StateWF s' :=
  h.writeValue hW.1.1 hW.2.2.1

theorem _root_.Concrete.Interfaces.Memory.StateWF.begins {memory : Memory lang profile}
    {s s' : MemoryRegisters language profile} {root : PlaceId} {c : Nat}
    (h : memory.StateWF s) (hB : memory.Begins s root s' c) : memory.StateWF s' := by
  have hLN := (h.core.begins hB).current
  have hIL : ∀ x ∈ s.initialized, x ∈ root :: s.live :=
    fun x hx => List.mem_cons_of_mem _ (h.current.initLive x hx)
  rcases hB.2 with ⟨_, rfl⟩ | ⟨hm, l, hl, ⟨_, rfl⟩ | ⟨hpos, _, _, _, _, _, rfl⟩⟩
  · exact h.of_frame (h.current.transport rfl hLN h.current.initNodup hIL (fun e he => .inl he)
      (fun _ _ hx => hx) (fun e he => .inl he) (fun r v hm => .inl ⟨v, hm⟩) (Nat.le_refl _)) h.ownBounded
  · exact h.of_frame (h.current.transport rfl hLN h.current.initNodup hIL (fun e he => .inl he)
      (fun _ _ hx => hx) (fun e he => .inl he) (fun r v hm => .inl ⟨v, hm⟩) (Nat.le_refl _)) h.ownBounded
  · refine h.of_frame (h.current.transport rfl hLN h.current.initNodup hIL (fun e he => ?_)
      (fun _ _ hx => hx) (fun e he => .inl he) (fun r v hm => .inl ⟨v, hm⟩) (Nat.le_refl _)) h.ownBounded
    rcases List.mem_cons.mp he with rfl | he
    · exact .inr ⟨hm, l, hl, hpos⟩
    · exact .inl he

/-- The start of a parameter write (`WriteParams.cons`: the root is live already, or it begins)
keeps `StateWF`. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.start {memory : Memory lang profile}
    {s s' : MemoryRegisters language profile} {root : PlaceId} {c : Nat} (h : memory.StateWF s)
    (hS : if s.live.contains root then s' = s else memory.Begins s root s' c) : memory.StateWF s' := by
  split at hS
  · subst hS; exact h
  · exact h.begins hS

theorem _root_.Concrete.Interfaces.Memory.StateWF.writeParams {memory : Memory lang profile} {c : Nat}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s s' : MemoryRegisters language profile} {ex : Bool}
    (h : memory.StateWF s) (hP : memory.WriteParams ps vs s s' ex c) : memory.StateWF s' := by
  induction hP with
  | nil _ => exact h
  | cons hStart hW _ ih => exact ih ((h.start hStart).writes hW)
  | exhausted _ => exact h

theorem _root_.Concrete.Interfaces.Memory.StateWF.paramOutcome {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s s' : MemoryRegisters language profile} {ex : Bool}
    (h : memory.StateWF s) (hP : memory.ParamOutcome ps vs s s' ex) : memory.StateWF s' := by
  unfold Memory.ParamOutcome at hP
  split at hP
  · exact h.writeParams hP.1
  · exact h.writeParams hP

/-- A block transfer (argument reads, then the parameter writes) keeps `StateWF`. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.transfer {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) {edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (h : memory.StateWF s) (hT : memory.Transfer edge s n ex) : memory.StateWF n := by
  obtain ⟨values, afterRead, block, hR, _, _, hP⟩ := hT
  exact Memory.StateWF.paramOutcome (h.readOperands hVF hR).1.congr hP

/-- A register-view synthetic load (a read, then a single-register parameter write) keeps the
metadata's `StateWF`. -/
theorem SpikeRegView.stateWF_load {rv : SpikeRegView lang profile}
    (hVF : rv.metaView.VirtualRootsFieldless) {site : CFGSite} {mode : ReadMode}
    {ty : language.operands.Ty} {dst : MemoryPlace language.operands.Ty ty}
    {src : MemoryPlace language.operands.Ty ty} {s n : MemoryRegisters language profile}
    (h : rv.metaView.StateWF s) (hS : rv.opStep s n (.synthetic site (.load mode dst src)) false) :
    rv.metaView.StateWF n := by
  obtain ⟨value, afterRead, stored, hR, hP, rfl⟩ := hS
  exact ((h.readValue hVF hR).paramOutcome hP).congr

/-- A register-view synthetic load keeps the heap facts of the metadata. -/
theorem SpikeRegView.residentHandles_load {rv : SpikeRegView lang profile} {site : CFGSite}
    {mode : ReadMode} {ty : language.operands.Ty} {dst : MemoryPlace language.operands.Ty ty}
    {src : MemoryPlace language.operands.Ty ty} {s n : MemoryRegisters language profile}
    (h : ResidentHandles rv.metaView s) (hS : rv.opStep s n (.synthetic site (.load mode dst src)) false) :
    ResidentHandles rv.metaView n := by
  obtain ⟨value, afterRead, stored, hR, hP, rfl⟩ := hS
  exact residentHandles_of_same_layout (residentHandles_of_paramOutcome (residentHandles_of_readValue h hR) hP)

/-- A register-view synthetic transfer (capture reads, then the materialized parameter writes)
keeps the heap facts of the metadata. -/
theorem SpikeRegView.residentHandles_transfer {rv : SpikeRegView lang profile} {site : CFGSite}
    {dests : List (Sigma (Place language.operands.Ty))}
    {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile}
    (h : ResidentHandles rv.metaView s) (hS : rv.opStep s n (.synthetic site (.transfer dests args)) false) :
    ResidentHandles rv.metaView n := by
  obtain ⟨values, afterRead, stored, hR, _, hP, rfl⟩ := hS
  exact residentHandles_of_same_layout (residentHandles_of_paramOutcome (residentHandles_of_readOperands h hR) hP)

/-- The ceiling-free core under a register-view operation: a located instruction, a synthetic
transfer or a synthetic load. -/
theorem SpikeRegView.stateCore_opStep {rv : SpikeRegView lang profile}
    {op : MemoryViewOp lang} {s n : MemoryRegisters language profile}
    (h : Memory.StateCore s) (hS : rv.opStep s n op false) : Memory.StateCore n := by
  cases op with
  | located o inst => exact h.instStep hS
  | synthetic site synth =>
    cases synth with
    | transfer dests args =>
      obtain ⟨values, afterRead, stored, hR, _, hP, rfl⟩ := hS
      exact ((h.readOperands hR).paramOutcome hP).congr
    | load mode dst src =>
      obtain ⟨value, afterRead, stored, hR, hP, rfl⟩ := hS
      exact ((h.readValue hR).paramOutcome hP).congr

/-- **The heap facts under a register-view operation**, given the core: a located instruction
(the same lemma as `Memory`), a synthetic transfer or a synthetic load. -/
theorem SpikeRegView.residentHandles_opStep {rv : SpikeRegView lang profile}
    {op : MemoryViewOp lang} {s n : MemoryRegisters language profile}
    (hc : Memory.StateCore s) (h : ResidentHandles rv.metaView s) (hS : rv.opStep s n op false) :
    ResidentHandles rv.metaView n := by
  cases op with
  | located o inst => exact ResidentHandles.instStep hc h hS
  | synthetic site synth =>
    cases synth with
    | transfer dests args => exact SpikeRegView.residentHandles_transfer h hS
    | load mode dst src => exact SpikeRegView.residentHandles_load h hS

theorem map_fst_map {V : Type} (g : PlaceId × V → PlaceId × V) (l : List (PlaceId × V))
    (hg : ∀ x, (g x).1 = x.1) : (l.map g).map Prod.fst = l.map Prod.fst := by
  induction l with
  | nil => rfl
  | cons x xs ih => simp only [List.map_cons, hg x, ih]

/-! ### `Memory.StateWF` under operations -/

/-- Address identities are drawn fresh, and only for non-virtual roots. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.prepareAddresses {memory : Memory lang profile} :
    ∀ {ops : List (Sigma (MemoryPlace language.operands.Ty))} {s : MemoryRegisters language profile},
      memory.StateWF s → (∀ op ∈ ops, memory.classAt s.frame op.2.logical.root ≠ some .virtual) →
      memory.StateWF (Memory.prepareAddresses s ops)
  | [], _, h, _ => h
  | op :: rest, s, h, hMat => by
    unfold Memory.prepareAddresses
    simp only [List.foldl_cons]
    have hRest : ∀ o ∈ rest, memory.classAt s.frame o.2.logical.root ≠ some .virtual :=
      fun o ho => hMat o (List.mem_cons_of_mem _ ho)
    split
    · exact Concrete.Interfaces.Memory.StateWF.prepareAddresses h hRest
    · next hNone =>
      apply Concrete.Interfaces.Memory.StateWF.prepareAddresses (s := { s with
        addressIds := (op.2.logical.root, ⟨s.nextAddressId⟩) :: s.addressIds,
        nextAddressId := s.nextAddressId + 1 }) ?_ hRest
      have hNV := hMat op List.mem_cons_self
      have hLk : AList.lookup s.addressIds op.2.logical.root = none := by
        cases hl : AList.lookup s.addressIds op.2.logical.root with
        | none => rfl
        | some _ => rw [hl] at hNone; exact absurd rfl hNone
      have hFresh : ∀ y, AList.lookup s.addressIds y ≠ some ⟨s.nextAddressId⟩ := fun y hy =>
        Nat.lt_irrefl _ (h.current.addrFresh y _ hy)
      refine ⟨⟨h.current.toFrameCore.congr, h.current.initNodup, h.current.initLive, h.current.matKeysMat,
        h.current.matNonempty, fun r hv => ?_, h.current.noVirtMoved, h.current.noVirtZero, fun x y i hx hy => ?_,
        fun x i hx => ?_⟩, fun c hc => (h.callers c hc).mono (Nat.le_succ _), h.ownBounded⟩
      · have hne : op.2.logical.root ≠ r := fun e => hNV (e ▸ hv)
        show AList.lookup ((op.2.logical.root, _) :: s.addressIds) r = none
        rw [alist_lookup_cons_ne hne]
        exact h.current.noVirtAddr r hv
      · change AList.lookup ((op.2.logical.root, _) :: s.addressIds) x = some i at hx
        change AList.lookup ((op.2.logical.root, _) :: s.addressIds) y = some i at hy
        by_cases hxr : op.2.logical.root = x <;> by_cases hyr : op.2.logical.root = y
        · exact hxr.symm.trans hyr
        · subst hxr
          rw [alist_lookup_cons_eq] at hx
          rw [alist_lookup_cons_ne hyr, ← hx] at hy
          exact absurd hy (hFresh y)
        · subst hyr
          rw [alist_lookup_cons_eq] at hy
          rw [alist_lookup_cons_ne hxr, ← hy] at hx
          exact absurd hx (hFresh x)
        · rw [alist_lookup_cons_ne hxr] at hx
          rw [alist_lookup_cons_ne hyr] at hy
          exact h.current.addrDistinct x y i hx hy
      · change AList.lookup ((op.2.logical.root, _) :: s.addressIds) x = some i at hx
        show i.id < s.nextAddressId + 1
        by_cases hxr : op.2.logical.root = x
        · subst hxr
          rw [alist_lookup_cons_eq] at hx
          cases hx
          exact Nat.lt_succ_self _
        · rw [alist_lookup_cons_ne hxr] at hx
          exact Nat.lt_succ_of_lt (h.current.addrFresh x i hx)

/-- Installing an operation's store changes addressed values (not their keys), bytes and
ownership. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.applyOperation {memory : Memory lang profile}
    {s : MemoryRegisters language profile} {logical : Bool}
    {st : OperationStore language.operands.Val} (h : memory.StateWF s)
    (hO : Own.OwnIdsBounded st.ownership) : memory.StateWF (Memory.applyOperation s logical st) := by
  refine ⟨?_, fun c hc => ?_, hO⟩
  · cases logical
    · exact h.current.congr (hZ := map_fst_map _ _ (fun x => by cases x; rfl))
    · exact h.current.congr
  · simp only [Memory.applyOperation, List.mem_map] at hc
    obtain ⟨c0, hc0, rfl⟩ := hc
    cases logical
    · exact (h.callers c0 hc0).congr (hZ := map_fst_map _ _ (fun x => by cases x; rfl))
    · exact (h.callers c0 hc0).congr

/-- `prepareAddresses` over materialized operands keeps `StateWF`. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.prepareAddresses_mat {memory : Memory lang profile}
    {s : MemoryRegisters language profile} (h : memory.StateWF s)
    {addrs : List (Sigma (Place language.operands.Ty))}
    (hMat : ∀ p ∈ addrs, memory.classAt s.frame p.2.root = some .materialized) :
    memory.StateWF (Memory.prepareAddresses s
      (addrs.map fun p => (⟨p.1, ⟨p.2, .materialized⟩⟩ : Sigma (MemoryPlace _)))) :=
  h.prepareAddresses fun op hop hV => by
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hop
    rw [hMat p hp] at hV; cases hV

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
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) :
    rv.metaView.validPlace q' ⟨p, .materialized⟩ = mem.validPlace q ⟨p, .materialized⟩ := by
  letI := language.typeDecidableEq
  unfold Memory.validPlace
  dsimp only
  rw [hRel.frameEq, hCompat.matClass p.root hMat, hCompat.matRootType p.root hMat, hMat]

theorem loadValue_mat_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho pending q q')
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
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho pending q q')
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
    {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' afterRead' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho pending q q')
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    {ty : language.operands.Ty} (mode : ReadMode) (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized)
    {val : language.operands.Val}
    (hRead' : rv.metaView.readValue q' (mode.toMemoryRead ⟨p, .materialized⟩) = some (val, afterRead')) :
    ∃ afterRead,
      mem.readValue q (mode.toMemoryRead ⟨p, .materialized⟩) = some (val, afterRead) ∧
      StateRel mem rv base rho pending afterRead afterRead' := by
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
            matLiveAgree := hRel.matLiveAgree
            matInitAgree := fun r hr => by
              by_cases hEq : r = p.root
              · subst hEq
                simp [cf_nodup_not_mem_erase hWF'.current.initNodup,
                  cf_nodup_not_mem_erase hWF.current.initNodup]
              · simp [cf_mem_erase_of_ne hEq, hRel.matInitAgree r hr]
            regLiveValid := hRel.regLiveValid
            virtAgree := fun x xTy hx hTy hxInit hTrk => by
              have hNe : x ≠ p.root := hPNeVirt x hx
              have hxInit0 : x ∈ q.initialized := (cf_mem_erase_of_ne hNe).mp hxInit
              obtain ⟨sr, hRho, hMatch⟩ := hRel.virtAgree x xTy hx hTy hxInit0 hTrk
              refine ⟨sr, hRho, ?_⟩
              cases sr with
              | literal lit =>
                simpa [alist_lookup_erase_ne hNe.symm] using hMatch
              | value reg =>
                obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hMatch
                have hRegNe : (⟨base + reg.id⟩ : PlaceId) ≠ p.root :=
                  hPNeReg ⟨base + reg.id⟩ (hRel.frameEq ▸ (hCompat.regVirtual reg.id xTy (hRel.frameEq ▸ hRTy)).1)
                refine ⟨hRTy, hRLive, (cf_mem_erase_of_ne hRegNe).mpr hRInit, ?_⟩
                rw [alist_lookup_erase_ne hRegNe.symm, alist_lookup_erase_ne hNe.symm]
                exact hRVal
            pendingAgree := fun e he => by
              obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hRel.pendingAgree e he
              have hRegNe : (⟨base + e.2.1.id⟩ : PlaceId) ≠ p.root :=
                hPNeReg ⟨base + e.2.1.id⟩ (hRel.frameEq ▸ (hCompat.regVirtual e.2.1.id e.1 (hRel.frameEq ▸ hRTy)).1)
              refine ⟨hRTy, hRLive, (cf_mem_erase_of_ne hRegNe).mpr hRInit, ?_⟩
              rw [alist_lookup_erase_ne hRegNe.symm]
              exact hRVal
            pendingNodup := hRel.pendingNodup
            pendingDisjointRho := hRel.pendingDisjointRho
            linearOwned := fun w wTy hwTy hwLin hwInit => by
              have hRegNe : (⟨base + w⟩ : PlaceId) ≠ p.root :=
                hPNeReg ⟨base + w⟩ (hRel.frameEq ▸ (hCompat.regVirtual w wTy (hRel.frameEq ▸ hwTy)).1)
              have hwInit0 := (cf_mem_erase_of_ne hRegNe).mp hwInit
              rcases hRel.linearOwned w wTy hwTy hwLin hwInit0 with hPend | ⟨x, hXCls, hXTy, hXInit, hXRho⟩
              · exact Or.inl hPend
              · exact Or.inr ⟨x, hXCls, hXTy, (cf_mem_erase_of_ne (hPNeVirt x hXCls)).mpr hXInit, hXRho⟩
            linearRhoUnique := hRel.linearRhoUnique.mono fun y hyC hyI =>
              (cf_mem_erase_of_ne (hPNeVirt y hyC)).mp hyI }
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
            matLiveAgree := hRel.matLiveAgree
            matInitAgree := hRel.matInitAgree
            regLiveValid := hRel.regLiveValid
            virtAgree := hRel.virtAgree
            pendingAgree := hRel.pendingAgree
            pendingNodup := hRel.pendingNodup
            pendingDisjointRho := hRel.pendingDisjointRho
            linearOwned := hRel.linearOwned
            linearRhoUnique := hRel.linearRhoUnique }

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

/-- **Pending register write (target-only).** Writing a register that is fresh from `rho`
and from `pending` (one single-register `ParamOutcome`, begun if not live) leaves `Memory`
unchanged and adds the register to `pending`. Shared by the synthetic load and by the edge
capture and register-jump writes. -/
theorem StateRel.write_pending_register {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q0' stored : MemoryRegisters language profile}
    {ty : language.operands.Ty} {dst : SSAValue language.operands.Ty ty}
    {val : language.operands.Val}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho pending q q0')
    (hWF' : rv.metaView.StateWF q0')
    (hRegVirt : rv.metaView.classAt q0'.frame ⟨base + dst.id⟩ = some .virtual)
    (hDstFreshRho : ∀ x sr, rho x = some sr →
      match sr.2 with | .value v => v.id ≠ dst.id | .literal _ => True)
    (hDstFreshPend : ∀ e ∈ pending, e.2.1.id ≠ dst.id)
    (hParam : rv.metaView.ParamOutcome [⟨ty, BIR.register base dst⟩] [val] q0' stored false) :
    StateRel mem rv base rho (pending ++ [⟨ty, dst, val⟩]) q stored := by
  have hNoMoved : ∀ path, (⟨base + dst.id⟩, path) ∉ q0'.movedFields :=
    fun path => hWF'.current.noVirtMoved ⟨base + dst.id⟩ path hRegVirt
  obtain ⟨hDstTy, hStoredEq⟩ :=
    paramOutcome_single_virtual_reg hRegVirt hWF'.current.noVirtAddr hNoMoved hParam
  let r : PlaceId := ⟨base + dst.id⟩
  have hRNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ r := by
    intro p hp hEq
    have hLt := hCompat.memMatClassBelowBase p hp
    rw [hEq] at hLt
    dsimp only [r] at hLt
    omega
  subst hStoredEq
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
    matLiveAgree := fun p hp => by
      have hNe : p ≠ ⟨base + dst.id⟩ := hRNotMat p hp
      dsimp only
      split
      · exact hRel.matLiveAgree p hp
      · simp only [List.mem_cons, hNe, false_or, hRel.matLiveAgree p hp]
    matInitAgree := fun p hp => by
      have hNe : p ≠ ⟨base + dst.id⟩ := hRNotMat p hp
      dsimp only
      split
      · exact hRel.matInitAgree p hp
      · simp only [List.mem_cons, hNe, false_or, hRel.matInitAgree p hp]
    regLiveValid := fun p hp => by
      dsimp only at hp
      split at hp
      · exact hRel.regLiveValid p hp
      · rcases List.mem_cons.mp hp with rfl | hTail
        · exact Or.inr ⟨Nat.le_add_right base dst.id, hRegVirt⟩
        · exact hRel.regLiveValid p hTail
    virtAgree := fun x xTy hx hTy hxInit hTrk => by
      obtain ⟨sr, hRho, hMatch⟩ := hRel.virtAgree x xTy hx hTy hxInit hTrk
      refine ⟨sr, hRho, ?_⟩
      cases sr with
      | literal lit => exact hMatch
      | value reg =>
        obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hMatch
        have hIdNe : reg.id ≠ dst.id := hDstFreshRho x ⟨xTy, .value reg⟩ hRho
        have hPlaceNe : (⟨base + reg.id⟩ : PlaceId) ≠ r := by
          intro hEq; exact hIdNe (Nat.add_left_cancel (PlaceId.mk.inj hEq))
        refine ⟨hRTy, ?_, ?_, ?_⟩
        · dsimp only
          split
          · exact hRLive
          · exact List.mem_cons_of_mem _ hRLive
        · dsimp only
          split
          · exact hRInit
          · exact List.mem_cons_of_mem _ hRInit
        · dsimp only
          rw [alist_lookup_cons_ne hPlaceNe.symm, alist_lookup_erase_ne hPlaceNe.symm]
          exact hRVal
    pendingAgree := fun e he => by
      rcases List.mem_append.mp he with hOld | hNew
      · obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hRel.pendingAgree e hOld
        have hIdNe : e.2.1.id ≠ dst.id := hDstFreshPend e hOld
        have hPlaceNe : (⟨base + e.2.1.id⟩ : PlaceId) ≠ r := by
          intro hEq; exact hIdNe (Nat.add_left_cancel (PlaceId.mk.inj hEq))
        refine ⟨hRTy, ?_, ?_, ?_⟩
        · dsimp only
          split
          · exact hRLive
          · exact List.mem_cons_of_mem _ hRLive
        · dsimp only
          split
          · exact hRInit
          · exact List.mem_cons_of_mem _ hRInit
        · dsimp only
          rw [alist_lookup_cons_ne hPlaceNe.symm, alist_lookup_erase_ne hPlaceNe.symm]
          exact hRVal
      · have hEq := List.mem_singleton.mp hNew
        subst hEq
        refine ⟨hDstTy, ?_, ?_, ?_⟩
        · dsimp only
          split
          · rename_i hc; exact List.contains_iff_mem.mp hc
          · exact List.mem_cons_self
        · dsimp only
          split
          · rename_i hc; exact List.contains_iff_mem.mp hc
          · exact List.mem_cons_self
        · dsimp only
          exact alist_lookup_cons_eq
    pendingNodup := by
      rw [List.map_append, List.map_singleton, List.nodup_append]
      refine ⟨hRel.pendingNodup, List.nodup_cons.mpr ⟨List.not_mem_nil, List.nodup_nil⟩, ?_⟩
      intro a ha b hb
      have hbEq := List.mem_singleton.mp hb
      subst hbEq
      obtain ⟨e, he, rfl⟩ := List.mem_map.mp ha
      exact hDstFreshPend e he
    pendingDisjointRho := fun e he x sr hRho => by
      rcases List.mem_append.mp he with hOld | hNew
      · exact hRel.pendingDisjointRho e hOld x sr hRho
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
        have hwInit0 : ⟨base + w⟩ ∈ q0'.initialized := by
          dsimp only at hwInit
          split at hwInit
          · exact hwInit
          · rcases List.mem_cons.mp hwInit with hEq | hTail
            · exact absurd hEq hPlaceNe
            · exact hTail
        rcases hRel.linearOwned w wTy hwTy hwLin hwInit0 with ⟨v0, hv0⟩ | hOwn
        · exact Or.inl ⟨v0, List.mem_append_left _ hv0⟩
        · exact Or.inr hOwn
    linearRhoUnique := hRel.linearRhoUnique }

/-- **Theorem 1 (Synthetic `load` stutter case — BOTH `.copy` and `.move`, whole-root AND
projected fields, fresh AND loop re-entry)**:
Executing `.synthetic site (.load mode dst src)` in `RegView` stutters `Memory` at `q`,
advances the pre-read witness `(preOps, pending)` by `src`, preserves the full `R`
invariant (`StateRel` with `linearOwned`/`linearRhoUnique`; the unary facts come from
`StateWF` of both sides, the register side's after the load from `SpikeRegView.stateWF_load`),
emits zero effects, advances `q'.instruction` by 1 (strictly reducing stutter rank), and
cannot trap. -/
theorem synthetic_load_stutter_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' q'' : MemoryRegisters language profile}
    {site : CFGSite} {mode : ReadMode} {ty : language.operands.Ty}
    {dst : SSAValue language.operands.Ty ty} {src : Place language.operands.Ty ty}
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hCompat : FrameCompat mem rv q.frame base)
    (hR : R mem rv base rho preOps pending q q')
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (hMat : mem.classAt q.frame src.root = some .materialized)
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + dst.id⟩ = some .virtual)
    (hDstFreshRho : ∀ x sr, rho x = some sr →
      match sr.2 with | .value v => v.id ≠ dst.id | .literal _ => True)
    (hDstFreshPend : ∀ e ∈ pending, e.2.1.id ≠ dst.id)
    (hStep : rv.opStep q' q'' (.synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)) false) :
    ∃ val,
      R mem rv base rho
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
  have hWFMid : mem.StateWF qMid := (hWF.readOperands hVF hPre).1
  obtain ⟨qMid', hReadMid, hRelAfter⟩ :=
    readValue_materialized_simulates hCompatMid hRel hWFMid hWF' mode src hMatMid hRead'
  have hWFAfter' : rv.metaView.StateWF afterRead' := hWF'.readValue hVF' hRead'
  obtain ⟨hFrameAfter', hEffAfter', hInstAfter'⟩ := readValue_frame_effects_inst hRead'
  have hRegVirtAfter : rv.metaView.classAt afterRead'.frame ⟨base + dst.id⟩ = some .virtual :=
    hFrameAfter' ▸ hRegVirt
  obtain ⟨hDstTy, hStoredEq⟩ :=
    paramOutcome_single_virtual_reg hRegVirtAfter hWFAfter'.current.noVirtAddr
      (hWFAfter'.current.noVirtMoved _ · hRegVirtAfter) hParam
  have hFrameMid' : qMid'.frame = qMid.frame := (readValue_frame_effects_inst hReadMid).1
  have hCompatMid' : FrameCompat mem rv qMid'.frame base := hFrameMid' ▸ hCompatMid
  have hRelW := StateRel.write_pending_register hCompatMid' hRelAfter hWFAfter' hRegVirtAfter
    hDstFreshRho hDstFreshPend hParam
  refine ⟨val, ⟨qMid', preVals ++ [val],
    readOperands_append hPre (by simp [Memory.readOperands, hReadMid]), by simp [hVals],
    hRelW.with_pc qMid'.block qMid'.instruction stored.block (stored.instruction + 1)⟩, ?_, ?_, rfl⟩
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
    {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' afterRead' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho pending q q')
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    {ty : language.operands.Ty}
    {mRead : MemoryRead language.operands.Ty lang.literal ty}
    {sRead : SSARead language.operands.Ty lang.literal ty}
    {rho1 : Rho language.operands.Ty lang.literal}
    {site : CFGSite}
    (hRen : ReadRenames site rho mRead [] sRead rho1)
    (hReady : VirtualReadReady mem q mRead)
    {val : language.operands.Val}
    (hRead' : rv.metaView.readValue q' (BIR.registerRead base sRead) = some (val, afterRead')) :
    ∃ afterRead,
      mem.readValue q mRead = some (val, afterRead) ∧
      StateRel mem rv base rho1 pending afterRead afterRead' ∧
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
    obtain ⟨sr', hRho', hMatch⟩ := hRel.virtAgree x ty hXCls hXTy hXInit (fun _ h => by rw [hRho] at h; cases h)
    have hSrEq : sRead = sr' := eq_of_heq (Sigma.mk.inj (Option.some.inj (hRho.symm.trans hRho'))).2
    subst hSrEq
    have hOwnerAccessX := unaddressed_ownerAccess_shared (memory := mem) (ty := ty)
      (hWF.current.noVirtAddr x hXCls) hWF.ownBounded
    have hLoadX := virtual_loadValue_eq hXCls hXTy hXLive hXInit (hWF.current.noVirtMoved x · hXCls)
    cases sRead with
    | literal lit =>
      replace hMatch := virtAgree_literal_eq hMatch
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
        (hWF'.current.noVirtMoved ⟨base + v.id⟩ · hRVirt)
      rw [BIR.register] at hLoad'
      rw [hLoadR, hRVal] at hLoad'
      refine ⟨q, ?_, hRel, rfl, rfl, rfl, rfl, rfl, fun _ => Iff.rfl⟩
      unfold Memory.readValue
      simp [hCopy, hOwnerAccessX, hLoadX, hLoad']
  | virtualMove x _ hRho =>
    obtain ⟨hXCls, hXTy, hXLive, hXInit, hLin⟩ := hReady
    obtain ⟨sr', hRho', hMatch⟩ := hRel.virtAgree x ty hXCls hXTy hXInit (fun _ h => by rw [hRho] at h; cases h)
    have hSrEq : sRead = sr' := eq_of_heq (Sigma.mk.inj (Option.some.inj (hRho.symm.trans hRho'))).2
    subst hSrEq
    have hNoAddrX : AList.lookup q.addressIds x = none := hWF.current.noVirtAddr x hXCls
    obtain ⟨oX, hOwnMoveX⟩ := unaddressed_own_move_some (memory := mem) hLin hNoAddrX hWF.ownBounded
    have hLoadX := virtual_loadValue_eq hXCls hXTy hXLive hXInit (hWF.current.noVirtMoved x · hXCls)
    have hZeroX : AList.erase q.zeroValues x = q.zeroValues :=
      alist_erase_eq_self (fun val hm => hWF.current.noVirtZero x val hm hXCls)
    have hXNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ x := by
      intro p hp hEq; rw [hEq, hXCls] at hp; cases hp
    cases sRead with
    | literal lit =>
      replace hMatch := virtAgree_literal_eq hMatch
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
          matLiveAgree := hRel.matLiveAgree
          matInitAgree := fun p hp => by
            rw [cf_mem_erase_of_ne (hXNotMat p hp)]
            exact hRel.matInitAgree p hp
          regLiveValid := hRel.regLiveValid
          virtAgree := fun y yTy hy hTy hyInit hTrk => by
            have hNe : y ≠ x := fun hEq => cf_nodup_not_mem_erase hWF.current.initNodup (hEq ▸ hyInit)
            have hyInit0 := (cf_mem_erase_of_ne hNe).mp hyInit
            obtain ⟨srY, hRhoY, hMatchY⟩ := hRel.virtAgree y yTy hy hTy hyInit0 (fun hc hn => hTrk hc (by simp [updateRho, hNe, hn]))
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
            rcases hRel.linearOwned w wTy hwTy hwLin hwInit with hPend | ⟨y, hYCls, hYTy, hYInit, hYRho⟩
            · exact Or.inl hPend
            · have hNe : y ≠ x := by
                intro hEq; subst hEq
                have hInj := Option.some.inj (hRho.symm.trans hYRho)
                cases Sigma.mk.inj hInj |>.1
                cases eq_of_heq (Sigma.mk.inj hInj).2
              exact Or.inr ⟨y, hYCls, hYTy, (cf_mem_erase_of_ne hNe).mpr hYInit,
                by simp [updateRho, hNe, hYRho]⟩
          linearRhoUnique := hRel.linearRhoUnique.update_none
            fun _ _ hyI hNe => (cf_mem_erase_of_ne hNe).mp hyI }
    | value v =>
      obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hMatch
      let r : PlaceId := ⟨base + v.id⟩
      have hRVirt : rv.metaView.classAt q'.frame r = some .virtual :=
        hRel.frameEq ▸ (hCompat.regVirtual v.id ty (hRel.frameEq ▸ hRTy)).1
      have hNoAddrR : AList.lookup q'.addressIds r = none := hWF'.current.noVirtAddr r hRVirt
      have hLoadR := virtual_loadValue_eq (memory := rv.metaView) hRVirt hRTy hRLive hRInit
        (hWF'.current.noVirtMoved r · hRVirt)
      have hZeroR : AList.erase q'.zeroValues r = q'.zeroValues :=
        alist_erase_eq_self (fun val hm => hWF'.current.noVirtZero r val hm hRVirt)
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
            matLiveAgree := hRel.matLiveAgree
            matInitAgree := fun p hp => by
              rw [cf_mem_erase_of_ne (hRNotMat p hp), cf_mem_erase_of_ne (hXNotMat p hp)]
              exact hRel.matInitAgree p hp
            regLiveValid := hRel.regLiveValid
            virtAgree := fun y yTy hy hTy hyInit hTrk => by
              have hYNeX : y ≠ x := fun hEq => cf_nodup_not_mem_erase hWF.current.initNodup (hEq ▸ hyInit)
              have hyInit0 := (cf_mem_erase_of_ne hYNeX).mp hyInit
              obtain ⟨srY, hRhoY, hMatchY⟩ := hRel.virtAgree y yTy hy hTy hyInit0 (fun hc hn => hTrk hc (by simp [updateRho, hYNeX, hn]))
              refine ⟨srY, by simp [updateRho, hYNeX, hRhoY], ?_⟩
              cases srY with
              | literal l => simpa [alist_lookup_erase_ne hYNeX.symm] using hMatchY
              | value reg =>
                obtain ⟨h1, h2, h3, h4⟩ := hMatchY
                have hRegNe : reg.id ≠ v.id := by
                  intro hEq
                  have hTyEq : yTy = ty := Option.some.inj ((hEq ▸ h1).symm.trans hRTy)
                  subst hTyEq
                  exact hYNeX (hRel.rho_linear_injective hy hXCls hTy hXTy hLin hLin hyInit0 hXInit
                    hRhoY hRho hEq)
                have hPlaceNe : (⟨base + reg.id⟩ : PlaceId) ≠ r := by
                  intro hEq; exact hRegNe (Nat.add_left_cancel (PlaceId.mk.inj hEq))
                refine ⟨h1, h2, (cf_mem_erase_of_ne hPlaceNe).mpr h3, ?_⟩
                rw [alist_lookup_erase_ne hPlaceNe.symm, alist_lookup_erase_ne hYNeX.symm]
                exact h4
            pendingAgree := fun e he => by
              obtain ⟨h1, h2, h3, h4⟩ := hRel.pendingAgree e he
              have hIdNe : v.id ≠ e.2.1.id := hRel.pendingDisjointRho e he x ⟨ty, .value v⟩ hRho
              have hPlaceNe : (⟨base + e.2.1.id⟩ : PlaceId) ≠ r := by
                intro hEq; exact hIdNe (Nat.add_left_cancel (PlaceId.mk.inj hEq)).symm
              refine ⟨h1, h2, (cf_mem_erase_of_ne hPlaceNe).mpr h3, ?_⟩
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
                exact cf_nodup_not_mem_erase hWF'.current.initNodup hwInit
              have hPlaceNe : (⟨base + w⟩ : PlaceId) ≠ r := by
                intro hEq; exact hWNeV (Nat.add_left_cancel (PlaceId.mk.inj hEq))
              have hwInit0 := (cf_mem_erase_of_ne hPlaceNe).mp hwInit
              rcases hRel.linearOwned w wTy hwTy hwLin hwInit0 with hPend | ⟨y, hYCls, hYTy, hYInit, hYRho⟩
              · exact Or.inl hPend
              · have hYNeX : y ≠ x := by
                  intro hEq; subst hEq
                  have hInj := Option.some.inj (hRho.symm.trans hYRho)
                  cases Sigma.mk.inj hInj |>.1
                  have hVeq := SSAValue.mk.inj (SSARead.value.inj (eq_of_heq (Sigma.mk.inj hInj).2))
                  exact hWNeV hVeq.symm
                exact Or.inr ⟨y, hYCls, hYTy,
                  (cf_mem_erase_of_ne hYNeX).mpr hYInit, by simp [updateRho, hYNeX, hYRho]⟩
            linearRhoUnique := hRel.linearRhoUnique.update_none
              fun _ _ hyI hNe => (cf_mem_erase_of_ne hNe).mp hyI }

/-- Consume a pending pre-loaded register `⟨ty, v, val⟩` from anywhere in
`pending = pendL ++ ⟨ty, v, val⟩ :: pendR`, preserving `StateRel` with `pendL ++ pendR`
and returning the exact pre-loaded value `val`. Covers both `Copy` (`.copy`) and linear
(`.move`, erasing `⟨base + v.id⟩` from `q'.initialized`) registers. -/
theorem readValue_pending_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {pendL pendR : Pending language.operands.Ty language.operands.Val}
    {q q' afterRead' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {v : SSAValue language.operands.Ty ty}
    {val val' : language.operands.Val}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho (pendL ++ ⟨ty, v, val⟩ :: pendR) q q')
    (hWF' : rv.metaView.StateWF q')
    (hRead' : rv.metaView.readValue q' (BIR.registerRead base (.value v)) = some (val', afterRead')) :
    val' = val ∧
    StateRel mem rv base rho (pendL ++ pendR) q afterRead' ∧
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
      (hWF'.current.noVirtMoved r · hRVirt)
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
      linearRhoUnique := hRel.linearRhoUnique }
  | false =>
    have hNoAddrR : AList.lookup q'.addressIds r = none := hWF'.current.noVirtAddr r hRVirt
    have hLoadR := virtual_loadValue_eq (memory := rv.metaView) hRVirt hRTy hRLive hRInit
      (hWF'.current.noVirtMoved r · hRVirt)
    have hZeroR : AList.erase q'.zeroValues r = q'.zeroValues :=
      alist_erase_eq_self (fun val0 hm => hWF'.current.noVirtZero r val0 hm hRVirt)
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
        matLiveAgree := hRel.matLiveAgree
        matInitAgree := fun p hp => by
          rw [cf_mem_erase_of_ne (hRNotMat p hp)]
          exact hRel.matInitAgree p hp
        regLiveValid := hRel.regLiveValid
        virtAgree := fun y yTy hy hTy hyInit hTrk => by
          obtain ⟨srY, hRhoY, hMatchY⟩ := hRel.virtAgree y yTy hy hTy hyInit hTrk
          refine ⟨srY, hRhoY, ?_⟩
          cases srY with
          | literal l => exact hMatchY
          | value reg =>
            obtain ⟨h1, h2, h3, h4⟩ := hMatchY
            have hRegNe : reg.id ≠ v.id := hRel.pendingDisjointRho _ hInPend y ⟨yTy, .value reg⟩ hRhoY
            have hPlaceNe : (⟨base + reg.id⟩ : PlaceId) ≠ r := by
              intro hEq; exact hRegNe (Nat.add_left_cancel (PlaceId.mk.inj hEq))
            refine ⟨h1, h2, (cf_mem_erase_of_ne hPlaceNe).mpr h3, ?_⟩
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
          refine ⟨h1, h2, (cf_mem_erase_of_ne hPlaceNe).mpr h3, ?_⟩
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
            exact cf_nodup_not_mem_erase hWF'.current.initNodup hwInit
          have hPlaceNe : (⟨base + w⟩ : PlaceId) ≠ r := by
            intro hEq; exact hWNeV (Nat.add_left_cancel (PlaceId.mk.inj hEq))
          have hwInit0 := (cf_mem_erase_of_ne hPlaceNe).mp hwInit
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
        linearRhoUnique := hRel.linearRhoUnique }

/-! ### Exact Commutation of Materialized and Virtual `Memory.readValue` -/

/-- The five `Memory`-side micro-invariants needed for exact commutation between
materialized reads and virtual reads (projected from `Memory.StateWF`, `StateWF.memMicroInv`). -/
structure MemMicroInv (mem : Memory lang profile) (q : MemoryRegisters language profile) : Prop where
  initNodup : q.initialized.Nodup
  ownBounded : Own.OwnIdsBounded q.ownership
  noVirtAddr : NoVirtualAddressIds mem q
  noVirtMoved : ∀ root path, mem.classAt q.frame root = some .virtual → (root, path) ∉ q.movedFields
  noVirtZero : ∀ root val, (root, val) ∈ q.zeroValues → mem.classAt q.frame root ≠ some .virtual

/-- The micro-invariants are a projection of the reachable-state invariant `Memory.StateWF`. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.memMicroInv {mem : Memory lang profile}
    {q : MemoryRegisters language profile} (h : mem.StateWF q) : MemMicroInv mem q :=
  ⟨h.current.initNodup, h.ownBounded, h.current.noVirtAddr, h.current.noVirtMoved, h.current.noVirtZero⟩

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
              ⟨cf_mem_erase_of_ne (hNeVirt x hx), alist_lookup_erase_ne (hNeVirt x hx).symm⟩⟩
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
                    (cf_mem_erase_of_ne hNeMP).mpr (List.contains_iff_mem.mp h2)
                  rw [List.contains_iff_mem.mpr hm] at h1; cases h1
                · have hm : mp.logical.root ∈ s0.initialized :=
                    (cf_mem_erase_of_ne hNeMP).mp (List.contains_iff_mem.mp h1)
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
                    (cf_mem_erase_of_ne hNeMP).mpr (List.contains_iff_mem.mp h2)
                  rw [List.contains_iff_mem.mpr hm] at h1; cases h1
                · have hm : mp.logical.root ∈ s0.initialized :=
                    (cf_mem_erase_of_ne hNeMP).mp (List.contains_iff_mem.mp h1)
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
    {rho : Rho language.operands.Ty lang.literal}
    {q q' stored' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho [] q q')
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    {ty : language.operands.Ty} {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {val : language.operands.Val}
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual)
    (hNonInt : DefNonInterfering rho x v.id)
    (hParam : rv.metaView.ParamOutcome [⟨ty, BIR.register base v⟩] [val] q' stored' false) :
    ∃ stored,
      mem.Writes q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val stored ∧
      StateRel mem rv base
        (updateRho rho x (some ⟨ty, .value v⟩))
        [] stored stored' ∧
      stored.effects = q.effects ∧ stored'.effects = q'.effects := by
  letI := language.typeDecidableEq
  obtain ⟨hRTy, hStored'Eq⟩ := paramOutcome_single_virtual_reg hRegVirt hWF'.current.noVirtAddr
    (fun path => hWF'.current.noVirtMoved ⟨base + v.id⟩ path hRegVirt) hParam
  let r : PlaceId := ⟨base + v.id⟩
  let stored : MemoryRegisters language profile := { q with
    initialized := if q.initialized.contains x then q.initialized else x :: q.initialized
    virtualValues := (x, val) :: AList.erase q.virtualValues x }
  have hNoAddrX : AList.lookup q.addressIds x = none := hWF.current.noVirtAddr x hXCls
  have hNoMovedX : ∀ path, (x, path) ∉ q.movedFields := fun path => hWF.current.noVirtMoved x path hXCls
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
      exact unaddressed_own_reinitialize_some hNoAddrX hWF.ownBounded (Or.inr (hXWritePerm hInit))
    · have hNotC : q.initialized.contains x = false := by
        cases hc : q.initialized.contains x
        · rfl
        · exact absurd (List.contains_iff_mem.mp hc) hInit
      rw [hNotC]
      simp only [Bool.not_false, ↓reduceIte]
      exact unaddressed_own_reinitialize_some hNoAddrX hWF.ownBounded (Or.inl rfl)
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
    virtAgree := fun y yTy hy hTy hyInit hTrk => by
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
        obtain ⟨srY, hRhoY, hMatchY⟩ := hRel.virtAgree y yTy hy hTy hyInit0 (fun hc hn => hTrk hc (by simp [updateRho, hYX, hn]))
        refine ⟨srY, by simp [updateRho, hYX, hRhoY], ?_⟩
        cases srY with
        | literal lit =>
          dsimp only [stored]
          rw [alist_lookup_cons_ne (Ne.symm hYX), alist_lookup_erase_ne (Ne.symm hYX)]
          exact hMatchY
        | value reg =>
          obtain ⟨h1, h2, h3, h4⟩ := hMatchY
          have hRegNe : reg.id ≠ v.id := hNonInt.apply y ⟨yTy, .value reg⟩ hYX hRhoY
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
        exact Or.inr ⟨x, hXCls, hXTy, hStoredInitX, by simp [updateRho]⟩
      · have hPlaceNe : (⟨base + w⟩ : PlaceId) ≠ r := by
          intro hEq; exact hWV (Nat.add_left_cancel (PlaceId.mk.inj hEq))
        have hwInit0 : ⟨base + w⟩ ∈ q'.initialized := by
          dsimp only at hwInit
          split at hwInit
          · exact hwInit
          · rcases List.mem_cons.mp hwInit with hEq | hTail
            · exact absurd hEq hPlaceNe
            · exact hTail
        rcases hRel.linearOwned w wTy hwTy hwLin hwInit0 with ⟨_, hp⟩ | ⟨y, hYCls, hYTy, hYInit, hYRho⟩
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
          exact Or.inr ⟨y, hYCls, hYTy, hYStoredInit,
            by simp [updateRho, hYNeX, hYRho]⟩
    linearRhoUnique := hNonInt.linearRhoUnique hRel.linearRhoUnique fun y _ hYInit hYX => by
      dsimp only [stored] at hYInit
      split at hYInit
      · exact hYInit
      · rcases List.mem_cons.mp hYInit with hEq | hTail
        · exact absurd hEq hYX
        · exact hTail }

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

/-- **A whole virtual move read** of a linear root `y` returns its value and un-initializes it:
the read erases `y` from the initialized roots and from the virtual values, and changes nothing
else (an unaddressed root has no zero value and its ownership is untouched). -/
theorem virtual_move_readValue {mem : Memory lang profile} {q : MemoryRegisters language profile}
    {ty : language.operands.Ty} {y : PlaceId} {val : language.operands.Val}
    (hWF : mem.StateWF q) (hYCls : mem.classAt q.frame y = some .virtual)
    (hYTy : mem.rootType q.frame y = some ty) (hYLive : y ∈ q.live) (hYInit : y ∈ q.initialized)
    (hLin : language.operands.isCopy ty = false)
    (hValY : AList.lookup q.virtualValues y = some val) :
    mem.readValue q (ty := ty) (.move ⟨⟨y, []⟩, .virtual⟩) = some (val, { q with
      initialized := q.initialized.erase y
      virtualValues := AList.erase q.virtualValues y }) := by
  have hNoAddrY : AList.lookup q.addressIds y = none := hWF.current.noVirtAddr y hYCls
  have hZeroY : AList.erase q.zeroValues y = q.zeroValues :=
    alist_erase_eq_self (fun v0 hm => hWF.current.noVirtZero y v0 hm hYCls)
  obtain ⟨oY, hOwnMoveY⟩ := unaddressed_own_move_some (memory := mem) hLin hNoAddrY hWF.ownBounded
  have hLoadY := virtual_loadValue_eq hYCls hYTy hYLive hYInit (hWF.current.noVirtMoved y · hYCls)
  unfold Memory.readValue
  simp only [hOwnMoveY, hLoadY, hValY, List.isEmpty_nil, Bool.not_true,
    Bool.false_eq_true, ↓reduceIte, bind, Option.bind, pure, Option.some.injEq,
    Prod.mk.injEq, true_and]
  cases q with
  | mk frame bytes callers effects ownership nextAddr exh =>
    cases frame with
    | mk fr blk pc vv mat lv init zv aIds mf =>
      simp only [MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and, and_true]
      refine ⟨by simpa using hZeroY, ?_⟩
      change (match AList.lookup aIds y with | none => ownership | some _ => _) = ownership
      rw [hNoAddrY]

/-- Shared core for zero-instruction `InstRenames.bindVirtual` and `InstRenames.assignVirtual`
source-only stutters: `Memory` reads `mSrc` and writes virtual root `x` while `RegView` takes
**zero additional steps** (leaving `q'` unchanged!). Covers ALL 4 `ReadRenames` cases:
- `literal` (`loads = []`, pure source stutter),
- `virtualCopy` (`loads = []`, pure source stutter),
- `virtualMove` (`loads = []`, pure source stutter; ownership moves with the `rho` alias — Item 8),
- `materializedLoad` (`loads = [synthetic load]`, drains the single pending load to checkpoint `[]`).
Takes the write permission after the source read (`hXWritePerm`), where the `Memory` write checks
it; this admits the self-move `x := move x` of a linear `x` (`virtualMove` with `y = x`). -/
theorem virtual_zero_write_core {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {ty : language.operands.Ty} {x : PlaceId}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {pending : Pending language.operands.Ty language.operands.Val}
    (hVF : mem.VirtualRootsFieldless) (hWF : mem.StateWF q)
    (hR : R mem rv base rho0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hReadRen : ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1)
    (hDef : SourceReadDefined mem q mSrc)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ val a, mem.readValue q mSrc = some (val, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) :
    ∃ val afterRead stored,
      mem.readValue q mSrc = some (val, afterRead) ∧
      mem.Writes afterRead (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val stored ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, sSrc⟩))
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
        (hWF.current.noVirtAddr x hXCls) (hWF.current.noVirtMoved x · hXCls) hWF.ownBounded (hXWritePerm _ _ hReadMem)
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
        matLiveAgree := hRel.matLiveAgree
        matInitAgree := fun p hp => by
          have hNeX := hXNotMat p hp
          dsimp only [stored, MemoryRegisters.advance]
          split
          · exact hRel.matInitAgree p hp
          · simp only [List.mem_cons, hNeX, false_or, hRel.matInitAgree p hp]
        regLiveValid := hRel.regLiveValid
        virtAgree := fun z zTy hz hTy hzInit hTrk => by
          by_cases hZX : z = x
          · subst hZX
            have hTyEq : ty = zTy := Option.some.inj (hXTy.symm.trans hTy)
            subst hTyEq
            refine ⟨.literal lit, by simp [updateRho], val, hLit, ?_⟩
            dsimp only [stored, MemoryRegisters.advance]
            rw [alist_lookup_cons_eq]
          · have hzInit0 : z ∈ q.initialized := by
              dsimp only [stored, MemoryRegisters.advance] at hzInit
              split at hzInit
              · exact hzInit
              · rcases List.mem_cons.mp hzInit with hEq | hTail
                · exact absurd hEq hZX
                · exact hTail
            obtain ⟨srZ, hRhoZ, hMatchZ⟩ := hRel.virtAgree z zTy hz hTy hzInit0 (fun hc hn => hTrk hc (by simp [updateRho, hZX, hn]))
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
          rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨_, hp⟩ | ⟨z, hZCls, hZTy, hZInit, hZRho⟩
          · cases hp
          · have hZNeX : z ≠ x := by
              intro hEq; subst hEq
              have hTyEq : ty = wTy := Option.some.inj (hXTy.symm.trans hZTy)
              subst hTyEq
              have hCopy := (hXWritePerm _ _ hReadMem hZInit).1
              rw [hCopy] at hwLin; cases hwLin
            have hZStoredInit : z ∈ stored.advance.initialized := by
              dsimp only [stored, MemoryRegisters.advance]
              split
              · exact hZInit
              · exact List.mem_cons_of_mem _ hZInit
            exact Or.inr ⟨z, hZCls, hZTy, hZStoredInit, by simp [updateRho, hZNeX, hZRho]⟩
        linearRhoUnique := hRel.linearRhoUnique.update_literal _ fun z _ hZInit hZX => by
          dsimp only [stored, MemoryRegisters.advance] at hZInit
          split at hZInit
          · exact hZInit
          · rcases List.mem_cons.mp hZInit with hEq | hTail
            · exact absurd hEq hZX
            · exact hTail }
  | virtualCopy y _ hRhoY =>
    cases pending with
    | cons _ _ => cases hPendMatch
    | nil =>
      have hRel := R.to_checkpoint hR
      obtain ⟨⟨hYCls, hYTy, hYLive, hYInit, hCopy⟩, val, hValY⟩ := hDef
      obtain ⟨sr', hRhoY', hMatchY⟩ := hRel.virtAgree y ty hYCls hYTy hYInit (fun _ h => by rw [hRhoY] at h; cases h)
      have hSrEq : sSrc = sr' := eq_of_heq (Sigma.mk.inj (Option.some.inj (hRhoY.symm.trans hRhoY'))).2
      subst hSrEq
      have hOA := unaddressed_ownerAccess_shared (memory := mem) (ty := ty)
        (hWF.current.noVirtAddr y hYCls) hWF.ownBounded
      have hLoadY := virtual_loadValue_eq hYCls hYTy hYLive hYInit (hWF.current.noVirtMoved y · hYCls)
      have hReadMem : mem.readValue q (ty := ty) (.copy ⟨⟨y, []⟩, .virtual⟩) = some (val, q) := by
        unfold Memory.readValue; simp [hCopy, hOA, hLoadY, hValY]
      let stored : MemoryRegisters language profile := { q with
        initialized := if q.initialized.contains x then q.initialized else x :: q.initialized
        virtualValues := (x, val) :: AList.erase q.virtualValues x }
      have hWrites := mem_write_virtual_only (mem := mem) (val := val) hXCls hXTy hXLive
        (hWF.current.noVirtAddr x hXCls) (hWF.current.noVirtMoved x · hXCls) hWF.ownBounded (hXWritePerm _ _ hReadMem)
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
        matLiveAgree := hRel.matLiveAgree
        matInitAgree := fun p hp => by
          have hNeX := hXNotMat p hp
          dsimp only [stored, MemoryRegisters.advance]
          split
          · exact hRel.matInitAgree p hp
          · simp only [List.mem_cons, hNeX, false_or, hRel.matInitAgree p hp]
        regLiveValid := hRel.regLiveValid
        virtAgree := fun z zTy hz hTy hzInit hTrk => by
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
            obtain ⟨srZ, hRhoZ, hMatchZ⟩ := hRel.virtAgree z zTy hz hTy hzInit0 (fun hc hn => hTrk hc (by simp [updateRho, hZX, hn]))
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
          rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨_, hp⟩ | ⟨z, hZCls, hZTy, hZInit, hZRho⟩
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
            exact Or.inr ⟨z, hZCls, hZTy, hZStoredInit, by simp [updateRho, hZNeX, hZRho]⟩
        linearRhoUnique := hRel.linearRhoUnique.update_copy hXTy hCopy fun z _ hZInit hZX => by
          dsimp only [stored, MemoryRegisters.advance] at hZInit
          split at hZInit
          · exact hZInit
          · rcases List.mem_cons.mp hZInit with hEq | hTail
            · exact absurd hEq hZX
            · exact hTail }
  | virtualMove y _ hRhoY =>
    cases pending with
    | cons _ _ => cases hPendMatch
    | nil =>
      have hRel := R.to_checkpoint hR
      obtain ⟨⟨hYCls, hYTy, hYLive, hYInit, hLin⟩, val, hValY⟩ := hDef
      obtain ⟨sr', hRhoY', hMatchY⟩ := hRel.virtAgree y ty hYCls hYTy hYInit (fun _ h => by rw [hRhoY] at h; cases h)
      have hSrEq : sSrc = sr' := eq_of_heq (Sigma.mk.inj (Option.some.inj (hRhoY.symm.trans hRhoY'))).2
      subst hSrEq
      have hYNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ y := by
        intro p hp hEq; rw [hEq, hYCls] at hp; cases hp
      let afterRead : MemoryRegisters language profile := { q with
        initialized := q.initialized.erase y
        virtualValues := AList.erase q.virtualValues y }
      have hReadMem : mem.readValue q (ty := ty) (.move ⟨⟨y, []⟩, .virtual⟩) = some (val, afterRead) :=
        virtual_move_readValue hWF hYCls hYTy hYLive hYInit hLin hValY
      have hXNotInitAfter : x ∉ afterRead.initialized := fun hIn => by
        have hCopy := (hXWritePerm _ _ hReadMem hIn).1; rw [hCopy] at hLin; cases hLin
      let stored : MemoryRegisters language profile := { afterRead with
        initialized := if afterRead.initialized.contains x then afterRead.initialized else x :: afterRead.initialized
        virtualValues := (x, val) :: AList.erase afterRead.virtualValues x }
      have hWrites := mem_write_virtual_only (mem := mem) (q := afterRead) (val := val)
        hXCls hXTy hXLive (hWF.current.noVirtAddr x hXCls) (hWF.current.noVirtMoved x · hXCls)
        hWF.ownBounded (fun hIn => absurd hIn hXNotInitAfter)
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
        matLiveAgree := hRel.matLiveAgree
        matInitAgree := fun p hp => by
          change p ∈ q'.initialized ↔ p ∈ stored.initialized
          rw [hStoredInitEq, List.mem_cons, cf_mem_erase_of_ne (hYNotMat p hp)]
          simp only [hXNotMat p hp, false_or, hRel.matInitAgree p hp]
        regLiveValid := hRel.regLiveValid
        virtAgree := fun z zTy hz hTy hzInit hTrk => by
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
            · have hZNeY : z ≠ y := fun hEq => cf_nodup_not_mem_erase hWF.current.initNodup (hEq ▸ hTail)
              have hzInit0 := (cf_mem_erase_of_ne hZNeY).mp hTail
              obtain ⟨srZ, hRhoZ, hMatchZ⟩ := hRel.virtAgree z zTy hz hTy hzInit0 (fun hc hn => hTrk hc (by simp [updateRho, hZX, hZNeY, hn]))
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
          rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨_, hp⟩ | ⟨z, hZCls, hZTy, hZInit, hZRho⟩
          · cases hp
          · cases sSrc with
            | literal l =>
              have hZNeY : z ≠ y := by
                intro hEq; subst hEq
                have hInj := Option.some.inj (hRhoY.symm.trans hZRho)
                cases (Sigma.mk.inj hInj).1
                cases eq_of_heq (Sigma.mk.inj hInj).2
              have hZNeX : z ≠ x := fun hEq => hXNotInitAfter (hEq ▸ (cf_mem_erase_of_ne hZNeY).mpr hZInit)
              have hZStored : z ∈ stored.advance.initialized := by
                change z ∈ stored.initialized
                rw [hStoredInitEq]
                exact List.mem_cons_of_mem _ ((cf_mem_erase_of_ne hZNeY).mpr hZInit)
              exact Or.inr ⟨z, hZCls, hZTy, hZStored, by simp [updateRho, hZNeX, hZNeY, hZRho]⟩
            | value v =>
              by_cases hWV : w = v.id
              · subst hWV
                have hTyEq : ty = wTy := Option.some.inj (hMatchY.1.symm.trans hwTy)
                subst hTyEq
                exact Or.inr ⟨x, hXCls, hXTy, hStoredInitX, by simp [updateRho]⟩
              · have hZNeY : z ≠ y := by
                  intro hEq; subst hEq
                  have hInj := Option.some.inj (hRhoY.symm.trans hZRho)
                  cases (Sigma.mk.inj hInj).1
                  have hVeq := SSAValue.mk.inj (SSARead.value.inj (eq_of_heq (Sigma.mk.inj hInj).2))
                  exact hWV hVeq.symm
                have hZNeX : z ≠ x := fun hEq => hXNotInitAfter (hEq ▸ (cf_mem_erase_of_ne hZNeY).mpr hZInit)
                have hZStored : z ∈ stored.advance.initialized := by
                  change z ∈ stored.initialized
                  rw [hStoredInitEq]
                  exact List.mem_cons_of_mem _ ((cf_mem_erase_of_ne hZNeY).mpr hZInit)
                exact Or.inr ⟨z, hZCls, hZTy, hZStored,
                  by simp [updateRho, hZNeX, hZNeY, hZRho]⟩
        linearRhoUnique := by
          have h1 := hRel.linearRhoUnique.update_none (x := y) (init' := q.initialized.erase y)
            fun _ _ hI hNe => (cf_mem_erase_of_ne hNe).mp hI
          have hI : ∀ z, mem.classAt q.frame z = some .virtual → z ∈ stored.advance.initialized →
              z ≠ x → z ∈ q.initialized.erase y := fun z _ hZInit hZX => by
            change z ∈ stored.initialized at hZInit
            rw [hStoredInitEq] at hZInit
            rcases List.mem_cons.mp hZInit with hEq | hTail
            · exact absurd hEq hZX
            · exact hTail
          cases sSrc with
          | literal l => exact h1.update_literal l hI
          | value v =>
            refine h1.update hI fun _ _ hEq z tz r hZX hZC hZT hZL hZInit hZRho hRV => ?_
            obtain ⟨rfl, hV⟩ := Sigma.mk.inj (Option.some.inj hEq)
            cases SSARead.value.inj (eq_of_heq hV)
            have hZ0 := hI z hZC hZInit hZX
            have hZNeY : z ≠ y := fun hEq => cf_nodup_not_mem_erase hWF.current.initNodup (hEq ▸ hZ0)
            simp only [updateRho, hZNeY, ↓reduceIte] at hZRho
            exact hZNeY (hRel.rho_linear_injective hZC hYCls hZT hYTy hZL hLin
              ((cf_mem_erase_of_ne hZNeY).mp hZ0) hYInit hZRho hRhoY hRV) }
  | materializedLoad mode p v hFreshRho =>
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
            have hWFA : mem.StateWF afterRead := hWF.readValue hVF hRead1
            have hFrameAfter : afterRead.frame = q.frame := (readValue_frame_effects_inst hRead1).1
            have hLiveAfter : x ∈ afterRead.live := (readValue_initialized_subset hRead1).2.1 ▸ hXLive
            have hXClsAfter : mem.classAt afterRead.frame x = some .virtual := hFrameAfter ▸ hXCls
            have hXTyAfter : mem.rootType afterRead.frame x = some eTy := hFrameAfter ▸ hXTy
            have hXWritePermAfter : x ∈ afterRead.initialized →
                language.operands.isCopy eTy = true ∧
                ((AList.lookup mem.mutableLocals afterRead.frame).getD []).contains x = true := by
              intro hIn
              rw [hFrameAfter]
              exact hXWritePerm _ _ hRead1 hIn
            let stored : MemoryRegisters language profile := { afterRead with
              initialized := if afterRead.initialized.contains x then afterRead.initialized else x :: afterRead.initialized
              virtualValues := (x, eVal) :: AList.erase afterRead.virtualValues x }
            have hWrites := mem_write_virtual_only (mem := mem) (q := afterRead) (val := eVal)
              hXClsAfter hXTyAfter hLiveAfter
              (hWFA.current.noVirtAddr x hXClsAfter) (hWFA.current.noVirtMoved x · hXClsAfter)
              hWFA.ownBounded hXWritePermAfter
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
              matLiveAgree := hRel.matLiveAgree
              matInitAgree := fun p0 hp0 => by
                have hNeX := hXNotMatAfter p0 hp0
                dsimp only [stored, MemoryRegisters.advance]
                split
                · exact hRel.matInitAgree p0 hp0
                · simp only [List.mem_cons, hNeX, false_or, hRel.matInitAgree p0 hp0]
              regLiveValid := hRel.regLiveValid
              virtAgree := fun z zTy hz hTy hzInit hTrk => by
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
                  obtain ⟨srZ, hRhoZ, hMatchZ⟩ := hRel.virtAgree z zTy hz hTy hzInit0 (fun hc hn => hTrk hc (by simp [updateRho, hZX, hn]))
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
                  exact Or.inr ⟨x, hXClsAfter, hXTyAfter, hStoredInitX,
                    by simp [updateRho]⟩
                · rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨v0, hp⟩ | ⟨z, hZCls, hZTy, hZInit, hZRho⟩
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
                    exact Or.inr ⟨z, hZCls, hZTy, hZStoredInit,
                      by simp [updateRho, hZNeX, hZRho]⟩
              linearRhoUnique := hRel.linearRhoUnique.update
                (fun z _ hZInit hZX => by
                  dsimp only [stored, MemoryRegisters.advance] at hZInit
                  split at hZInit
                  · exact hZInit
                  · rcases List.mem_cons.mp hZInit with hEq | hTail
                    · exact absurd hEq hZX
                    · exact hTail)
                (fun _ _ hEq z tz reg _ _ _ _ _ hZRho => by
                  obtain ⟨rfl, hV⟩ := Sigma.mk.inj (Option.some.inj hEq)
                  cases SSARead.value.inj (eq_of_heq hV)
                  exact hRel.pendingDisjointRho ⟨_, _, eVal⟩ List.mem_cons_self z ⟨tz, .value reg⟩ hZRho) }

/-- **Theorem 2a (Zero-instruction `InstRenames.bindVirtual` source-only stutter)**:
`Memory` executes `.bind ⟨⟨x, []⟩, .virtual⟩ mSrc` while `RegView` takes **zero additional
instructions** (pure source stutter for `literal`/`virtualCopy`/`virtualMove`, or completing
a single pending synthetic `.load` stutter for `materializedLoad`). -/
theorem bind_virtual_zero_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {ty : language.operands.Ty} {x : PlaceId}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {pending : Pending language.operands.Ty language.operands.Val}
    (hVF : mem.VirtualRootsFieldless) (hWF : mem.StateWF q)
    (hR : R mem rv base rho0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hReadRen : ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1)
    (hDef : SourceReadDefined mem q mSrc)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ val a, mem.readValue q mSrc = some (val, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) :
    ∃ q₁,
      mem.InstructionStepWith q q₁ false false (.bind ⟨⟨x, []⟩, .virtual⟩ mSrc) false ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, sSrc⟩))
        [] [] q₁ q' ∧
      q₁.effects = q'.effects := by
  obtain ⟨val, afterRead, stored, hReadMem, hWrites, hR', hEff⟩ :=
    virtual_zero_write_core hVF hWF hR hPendMatch hReadRen hDef hXCls hXTy hXLive hXWritePerm
  exact ⟨stored.advance, ⟨val, afterRead, stored, hReadMem, hWrites, rfl⟩, hR', hEff⟩

/-- **Theorem 2b (Zero-instruction `InstRenames.assignVirtual` source-only stutter)**:
same as `bind_virtual_zero_simulates` for `.assign ⟨⟨x, []⟩, .virtual⟩ mSrc`. -/
theorem assign_virtual_zero_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {ty : language.operands.Ty} {x : PlaceId}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {pending : Pending language.operands.Ty language.operands.Val}
    (hVF : mem.VirtualRootsFieldless) (hWF : mem.StateWF q)
    (hR : R mem rv base rho0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hReadRen : ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1)
    (hDef : SourceReadDefined mem q mSrc)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ val a, mem.readValue q mSrc = some (val, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) :
    ∃ q₁,
      mem.InstructionStepWith q q₁ false false (.assign ⟨⟨x, []⟩, .virtual⟩ mSrc) false ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, sSrc⟩))
        [] [] q₁ q' ∧
      q₁.effects = q'.effects := by
  obtain ⟨val, afterRead, stored, hReadMem, hWrites, hR', hEff⟩ :=
    virtual_zero_write_core hVF hWF hR hPendMatch hReadRen hDef hXCls hXTy hXLive hXWritePerm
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

/-- A synthetic `.load` prefix keeps the register view's `StateWF` (`SpikeRegView.stateWF_load`). -/
theorem ExecSyntheticLoads.stateWF {rv : SpikeRegView lang profile} {base : Nat}
    (hVF : rv.metaView.VirtualRootsFieldless)
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {q q' : MemoryRegisters language profile} (hExec : ExecSyntheticLoads rv base loads q q')
    (h : rv.metaView.StateWF q) : rv.metaView.StateWF q' := by
  induction hExec with
  | nil => exact h
  | load hStep _ ih => exact ih (SpikeRegView.stateWF_load hVF h hStep)

theorem ExecSyntheticLoads.resident {rv : SpikeRegView lang profile} {base : Nat}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {q q' : MemoryRegisters language profile} (hExec : ExecSyntheticLoads rv base loads q q')
    (h : ResidentHandles rv.metaView q) : ResidentHandles rv.metaView q' := by
  induction hExec with
  | nil => exact h
  | load hStep _ ih => exact ih (SpikeRegView.residentHandles_load h hStep)

/-- Static well-formedness of a synthetic `.load` prefix emitted by `ReadRenames` / `ArgsRename`:
every op is a materialized `.load` into a virtual register of the load's type, fresh from `rho`
and pairwise distinct from earlier loads in the prefix. -/
def LoadsWellFormed (mem : Memory lang profile) (rv : SpikeRegView lang profile)
    (fn : FnId) (base : Nat) (rho : Rho language.operands.Ty lang.literal) :
    List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) → List Nat → Prop
  | [], _ => True
  | .synthetic _ (.load (ty := ty) _ dst src) :: rest, seen =>
      mem.classAt fn src.root = some .materialized ∧
      rv.metaView.classAt fn ⟨base + dst.id⟩ = some .virtual ∧
      rv.metaView.rootType fn ⟨base + dst.id⟩ = some ty ∧
      (∀ x sr, rho x = some sr →
        match sr.2 with | .value v => v.id ≠ dst.id | .literal _ => True) ∧
      dst.id ∉ seen ∧
      LoadsWellFormed mem rv fn base rho rest (dst.id :: seen)
  | _ :: _, _ => False

/-- `LoadsWellFormed` is antitone in the `seen` list. -/
theorem LoadsWellFormed.mono {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {fn : FnId} {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {ls : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {s1 s2 : List Nat}
    (hSub : ∀ w, w ∈ s2 → w ∈ s1)
    (hL : LoadsWellFormed mem rv fn base rho ls s1) :
    LoadsWellFormed mem rv fn base rho ls s2 := by
  induction ls generalizing s1 s2 with
  | nil => exact hL
  | cons a tl ihM =>
    cases a with
    | located _ _ => cases hL
    | synthetic _ s =>
      cases s with
      | transfer _ _ => cases hL
      | load _ d _ =>
        obtain ⟨h1, h2, h3, h4, h5, h6⟩ := hL
        refine ⟨h1, h2, h3, h4, fun hm => h5 (hSub _ hm), ihM ?_ h6⟩
        intro w hw
        rcases List.mem_cons.mp hw with rfl | hTail
        · exact List.mem_cons_self
        · exact List.mem_cons_of_mem _ (hSub _ hTail)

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
        obtain ⟨hMat, _, _, _, _, hRest⟩ := hWF
        intro op hop
        rcases List.mem_cons.mp hop with rfl | hTail
        · cases mode <;> exact ⟨rfl, hMat⟩
        · exact ih hRest op hTail

/-- Multi-step synthetic `.load` prefix simulation: executes `loads` on `RegView` while `Memory`
stutters at `q`, accumulating `extractLoadPreOps loads` and `pendNew` into `R`. -/
theorem synthetic_loads_prefix_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {pending : Pending language.operands.Ty language.operands.Val}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {q q' q'' : MemoryRegisters language profile}
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hCompat : FrameCompat mem rv q.frame base)
    (hR : R mem rv base rho preOps pending q q')
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem rv q.frame base rho loads (pending.map fun e => e.2.1.id))
    (hExec : ExecSyntheticLoads rv base loads q' q'') :
    ∃ pendNew,
      R mem rv base rho
        (preOps ++ extractLoadPreOps loads)
        (pending ++ pendNew)
        q q'' ∧
      PendingMatchesLoads loads pendNew ∧
      q''.effects = q'.effects ∧ q''.frame = q'.frame := by
  induction hExec generalizing preOps pending with
  | nil =>
    exact ⟨[], by simpa [extractLoadPreOps] using hR, trivial, rfl, rfl⟩
  | @load site mode ty dst src rest q0 q1 q2 hStep hRest ih =>
    obtain ⟨hMat, hRegVirt, _, hFreshRho, hFreshSeen, hWFRest⟩ := hLoadsWF
    have hFrame0 : q0.frame = q.frame := by
      obtain ⟨qMid, _, hPre, _, hRel⟩ := hR
      exact hRel.frameEq.trans (readOperands_frame hPre)
    have hFreshPend : ∀ e ∈ pending, e.2.1.id ≠ dst.id := fun e he hEq =>
      hFreshSeen (hEq ▸ List.mem_map.mpr ⟨e, he, rfl⟩)
    obtain ⟨val, hR1, hEff1, _, _⟩ :=
      synthetic_load_stutter_simulates hVF hVF' hCompat hR hWF hWF' hMat (hFrame0.symm ▸ hRegVirt)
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
      exact LoadsWellFormed.mono (fun w hw => (hSeenEq w).mp hw) hWFRest
    obtain ⟨pendTail, hR2, hPMTail, hEff2, hFrame2⟩ := ih hR1 (SpikeRegView.stateWF_load hVF' hWF' hStep) hWFRest'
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

theorem readOperands_mat_preserves_virtReady {mem : Memory lang profile}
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

theorem readOperands_mat_live_eq {mem : Memory lang profile}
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

/-- **One operand of the mixed `readArgs` walk.** If the `RegView` reads the renamed head
operand, `Memory` reads the source head operand (from the pre-read state `q`) to the same
value, and `R` holds for the tail of the load prefix and of `pending`. This is the single
per-operand step shared by `readArgs_mixed_simulates` and the reverse (progress) walk. -/
theorem readArgs_head_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {site : CFGSite}
    {ty : language.operands.Ty}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {mArg : MemoryRead language.operands.Ty lang.literal ty}
    {lHead lTail : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArg : SSARead language.operands.Ty lang.literal ty}
    {pHead pTail : Pending language.operands.Ty language.operands.Val}
    {q q' s1' : MemoryRegisters language profile}
    {v : language.operands.Val}
    (hVF : mem.VirtualRootsFieldless)
    (hCompat : FrameCompat mem rv q.frame base)
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (hMatLoads : ∀ op ∈ extractLoadPreOps lHead ++ extractLoadPreOps lTail,
      IsMatRead mem q.frame op)
    (hR : R mem rv base rho0 (extractLoadPreOps lHead ++ extractLoadPreOps lTail)
      (pHead ++ pTail) q q')
    (hPMHead : PendingMatchesLoads lHead pHead)
    (hHead : ReadRenames site rho0 mArg lHead sArg rho1)
    (hReady : OperandReady mem q mArg)
    (hr : rv.metaView.readValue q' (BIR.registerRead base sArg) = some (v, s1')) :
    ∃ q1,
      mem.readValue q mArg = some (v, q1) ∧
      R mem rv base rho1 (extractLoadPreOps lTail) pTail q1 s1' ∧
      q1.frame = q.frame ∧ s1'.frame = q'.frame ∧
      (∀ r, r ∈ q1.live ↔ r ∈ q.live) := by
  have hMatTail : ∀ op ∈ extractLoadPreOps lTail, IsMatRead mem q.frame op :=
    fun op hop => hMatLoads op (List.mem_append_right _ hop)
  have hInv0 : MemMicroInv mem q := hWF.memMicroInv
  cases hHead with
  | literal lit =>
    cases pHead with
    | cons _ _ => cases hPMHead
    | nil =>
      obtain ⟨qMid, preVals, hPre, hVals, hRel⟩ := hR
      simp only [extractLoadPreOps, List.nil_append] at hPre hRel
      have hFMid : qMid.frame = q.frame := readOperands_frame hPre
      obtain ⟨qMid', hReadMid, hRel1, _, _, hF1', _, _, _⟩ :=
        readValue_virtual_simulates (site := site)
          (hFMid ▸ hCompat) hRel (hWF.readOperands hVF hPre).1 hWF' (.literal lit) trivial hr
      obtain ⟨q1, hRead1, hPre1, -, hF1⟩ :=
        readOperands_commute_virt (vRead := .literal lit) hInv0 hMatTail trivial hPre hReadMid
      have hLive1 : ∀ r, r ∈ q1.live ↔ r ∈ q.live := by
        simp only [Memory.readValue] at hRead1
        obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp hRead1
        cases eq; exact fun _ => Iff.rfl
      exact ⟨q1, hRead1, ⟨qMid', preVals, hPre1, hVals, hRel1⟩, hF1, hF1', hLive1⟩
  | virtualCopy x _ hRho =>
    cases pHead with
    | cons _ _ => cases hPMHead
    | nil =>
      obtain ⟨qMid, preVals, hPre, hVals, hRel⟩ := hR
      simp only [extractLoadPreOps, List.nil_append] at hPre hRel
      have hFMid : qMid.frame = q.frame := readOperands_frame hPre
      have hReadyHead : VirtualReadReady mem q (ty := ty) (.copy ⟨⟨x, []⟩, .virtual⟩) := hReady
      have hVReadyMid := readOperands_mat_preserves_virtReady hInv0 hMatTail hPre hReadyHead
      obtain ⟨qMid', hReadMid, hRel1, _, _, hF1', _, _, _⟩ :=
        readValue_virtual_simulates (site := site)
          (hFMid ▸ hCompat) hRel (hWF.readOperands hVF hPre).1 hWF' (.virtualCopy x sArg hRho) hVReadyMid hr
      have hVirtOp : IsVirtOrLitRead mem q.frame (ty := ty) (.copy ⟨⟨x, []⟩, .virtual⟩) :=
        ⟨rfl, rfl, hReadyHead.1⟩
      obtain ⟨q1, hRead1, hPre1, -, hF1⟩ :=
        readOperands_commute_virt hInv0 hMatTail hVirtOp hPre hReadMid
      have hLive1 : ∀ r, r ∈ q1.live ↔ r ∈ q.live := by
        obtain rfl := ((Memory.copyRead_iff ..).mp hRead1).2.2.2; exact fun _ => Iff.rfl
      exact ⟨q1, hRead1, ⟨qMid', preVals, hPre1, hVals, hRel1⟩, hF1, hF1', hLive1⟩
  | virtualMove x _ hRho =>
    cases pHead with
    | cons _ _ => cases hPMHead
    | nil =>
      obtain ⟨qMid, preVals, hPre, hVals, hRel⟩ := hR
      simp only [extractLoadPreOps, List.nil_append] at hPre hRel
      have hFMid : qMid.frame = q.frame := readOperands_frame hPre
      have hReadyHead : VirtualReadReady mem q (ty := ty) (.move ⟨⟨x, []⟩, .virtual⟩) := hReady
      have hVReadyMid := readOperands_mat_preserves_virtReady hInv0 hMatTail hPre hReadyHead
      obtain ⟨qMid', hReadMid, hRel1, _, _, hF1', _, _, _⟩ :=
        readValue_virtual_simulates (site := site)
          (hFMid ▸ hCompat) hRel (hWF.readOperands hVF hPre).1 hWF' (.virtualMove x sArg hRho) hVReadyMid hr
      have hVirtOp : IsVirtOrLitRead mem q.frame (ty := ty) (.move ⟨⟨x, []⟩, .virtual⟩) :=
        ⟨rfl, rfl, hReadyHead.1⟩
      obtain ⟨q1, hRead1, hPre1, -, hF1⟩ :=
        readOperands_commute_virt hInv0 hMatTail hVirtOp hPre hReadMid
      have hLive1 : ∀ r, r ∈ q1.live ↔ r ∈ q.live := fun r => by
        rw [(readValue_initialized_subset hRead1).2.1]
      exact ⟨q1, hRead1, ⟨qMid', preVals, hPre1, hVals, hRel1⟩, hF1, hF1', hLive1⟩
  | materializedLoad mode pSrc vTmp hFreshRho =>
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
                (hFMid ▸ hCompat) hRel hWF' hr
            have hVEq : v = vHead := hValEq.trans hVHeadEq
            subst hVEq
            have hMatHead : IsMatRead mem q.frame ⟨e.1, mode.toMemoryRead ⟨pSrc, .materialized⟩⟩ :=
              hMatLoads _ (List.mem_append_left _ List.mem_cons_self)
            obtain ⟨-, hF1, hL1, _⟩ := hInv0.of_mat_read hMatHead hRead1
            exact ⟨q1, by first | rfl | exact hRead1, ⟨qEnd, vsTail, hPreTail, hVsTailEq, hRel1⟩, hF1, hF1',
              fun r => by rw [hL1]⟩

/-- Full mixed-operand `readArgs` simulation: consumes ALL pending materialized loads and
interleaved virtual/literal reads (in ANY order!), draining `pending` to `[]` via
`readArgs_head_simulates` (one operand at a time). -/
theorem readArgs_mixed_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {siteOf : Nat → CFGSite} {opIdx : Nat}
    {tys : List language.operands.Ty}
    {rho0 rhoEnd : Rho language.operands.Ty lang.literal}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' afterReads' : MemoryRegisters language profile}
    {values : List language.operands.Val}
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hCompat : FrameCompat mem rv q.frame base)
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (hMatLoads : ∀ op ∈ extractLoadPreOps loads, IsMatRead mem q.frame op)
    (hR : R mem rv base rho0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hRen : ArgsRename siteOf opIdx rho0 mArgs loads sArgs rhoEnd)
    (hReady : MixedArgsReady mem q mArgs)
    (hRead' : rv.metaView.readArgs (decodeArgs base sArgs) q' = some (values, afterReads')) :
    ∃ afterReads,
      mem.readArgs mArgs q = some (values, afterReads) ∧
      StateRel mem rv base rhoEnd [] afterReads afterReads' ∧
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
  | @cons opIdx ty tys rho0 rho1 rho2 mArg mRest lHead lTail sArg sRest hHead hTail ih =>
    obtain ⟨pHead, pTail, rfl, hPMHead, hPMTail⟩ := PendingMatchesLoads.split_append hPendMatch
    rw [extractLoadPreOps_append] at hMatLoads hR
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
        obtain ⟨q1, hRead1, hR1, hF1, hF1', hLive1⟩ :=
          readArgs_head_simulates hVF hCompat hWF hWF' hMatLoads hR hPMHead hHead hReady.1 hr
        obtain ⟨sEnd, hReadRest, hRelEnd, hFEnd, hFEnd', hLiveEnd⟩ :=
          ih (hF1 ▸ hCompat) (hWF.readValue hVF hRead1) (hWF'.readValue hVF' hr)
            (fun op hop => hF1 ▸ hMatLoads op (List.mem_append_right _ hop))
            hR1 hPMTail (hReady.2 v q1 hRead1) ht
        exact ⟨sEnd, by simp [hRead1, hReadRest], hRelEnd,
          hFEnd.trans hF1, hFEnd'.trans hF1', fun r => (hLiveEnd r).trans (hLive1 r)⟩

theorem prepareAddresses_preserves_stateRel {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho [] q q')
    (addrs : List (Sigma (Place language.operands.Ty))) :
    let mAddrs := addrs.map fun p => (⟨p.1, ⟨p.2, .materialized⟩⟩ : Sigma (MemoryPlace _))
    StateRel mem rv base rho []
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
    matLiveAgree := by rw [hFq, hLq, hLq']; exact hRel.matLiveAgree
    matInitAgree := by rw [hFq, hIq, hIq']; exact hRel.matInitAgree
    regLiveValid := by rw [hFq, hFq', hLq, hLq']; exact hRel.regLiveValid
    virtAgree := by rw [hFq, hFq', hIq, hIq', hLq', hVq, hVq']; exact hRel.virtAgree
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := by rw [hFq, hFq', hIq, hIq']; exact hRel.linearOwned
    linearRhoUnique := by rw [hFq, hIq]; exact hRel.linearRhoUnique },
    hFq, hFq', (fun r => by rw [hLq]), hIq⟩

theorem resolveAddress_mat_agree {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho [] q q')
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

theorem mapM_resolveAddress_agree {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho [] q q')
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

theorem operationStore_eq_of_stateRel {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho [] q q') :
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

theorem applyOperation_preserves_stateRel {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho [] q q')
    (changed : OperationStore language.operands.Val) :
    StateRel mem rv base rho []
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
    matLiveAgree := hRel.matLiveAgree
    matInitAgree := hRel.matInitAgree
    regLiveValid := hRel.regLiveValid
    virtAgree := hRel.virtAgree
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := hRel.linearOwned
    linearRhoUnique := hRel.linearRhoUnique }

/-- **Theorem 3a (Full `.op` consume step with mixed virtual/materialized/literal operands
and pending synthetic loads)**:
Consumes arbitrary pending loads `pending` (matching `loads` from `ArgsRename`) interleaved
with virtual `.copy`/`.move` and literal operands in any order, takes actual-state
`hXWritePerm` (Item 1 — supporting immutable and linear destinations!), stated at the state after
the argument reads (`readArgs_writePerm` turns the before-reads form into it), arbitrary materialized `addrs`, and `PreservesOwnIdsBounded`, returning to
checkpoint `R ... [] [] q₁ q''`.

Stated at the register view's choice `c`: the `Memory` step takes the same operation answer
`c.answer` (equal arguments, equal operation store) and no placement (both destinations are
virtual). -/
theorem op_virtual_step_simulates_at {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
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
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hCompat : FrameCompat mem rv q.frame base)
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (hMatLoads : ∀ op ∈ extractLoadPreOps loads, IsMatRead mem q.frame op)
    (hR : R mem rv base rho0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ vs a, mem.readArgs mArgs q = some (vs, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual)
    (hNonInt : DefNonInterfering rho1 x v.id)
    (c : StepChoice language)
    (hStep : rv.metaView.InstructionStepChoice c q' q'' false true
      (.op (BIR.register base v) fop (decodeArgs base sArgs) checks
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) :
    ∃ q₁,
      mem.InstructionStepChoice c q q₁ false false
        (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, .value v⟩))
        [] [] q₁ q'' ∧
      q₁.effects = q''.effects := by
  obtain ⟨values, afterReads', operands, result, effects, changed, stored', hAns,
    hRead', hNoTrap, hResolve', hOp', hAddrKeys', hDest, rfl⟩ := hStep
  have hParam := Memory.destOutcome_iff.mpr ⟨_, hDest⟩
  simp only [Bool.false_or, ↓reduceIte] at hParam
  obtain ⟨afterReads, hReadMem, hRelReads, hFReads, hFReads', hLiveReads⟩ :=
    readArgs_mixed_simulates hVF hVF' hCompat hWF hWF' hMatLoads hR hPendMatch hArgsRen hArgsReady hRead'
  have hCompatReads : FrameCompat mem rv afterReads.frame base := hFReads ▸ hCompat
  have hMatReads : ∀ p ∈ addrs, mem.classAt afterReads.frame p.2.root = some .materialized :=
    fun p hp => hFReads ▸ hMatAddrs p hp
  obtain ⟨hRelPrep, hFPrep, hFPrep', hLivePrep, hInitPrep⟩ :=
    prepareAddresses_preserves_stateRel hRelReads addrs
  have hWFPrep := (hWF.readArgs hVF hReadMem).prepareAddresses_mat hMatReads
  have hWFPrep' := (hWF'.readArgs hVF' hRead').prepareAddresses_mat (addrs := addrs) fun p hp => by
    rw [hRelReads.frameEq]; exact hCompatReads.matClass _ (hMatReads p hp)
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
    hPresOwn _ _ _ _ _ _ _ _ _ _ _ hOp' hWFPrep.ownBounded
  have hRelApply := applyOperation_preserves_stateRel hRelPrep changed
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
    exact hXWritePerm _ _ hReadMem hInPrep
  obtain ⟨stored, hWrites, hRelStored, _, _⟩ :=
    write_virtual_simulates hCompatApply hRelApply (hWFPrep.applyOperation hOwnChanged)
      (hWFPrep'.applyOperation hOwnChanged)
      (hFApply ▸ hXCls) (hFApply ▸ hXTy) ((hLivePrep x).mpr ((hLiveReads x).mpr hXLive))
      hXWritePermApply (hFApply' ▸ hRegVirt) hNonInt hParam
  refine ⟨{ stored.advance with effects := stored.effects ++ effects }, ?_,
    R.of_checkpoint (hRelStored.advance_both.append_effects effects), ?_⟩
  · have hPl : c.placements = [] :=
      Memory.DestOutcomeWith.nil_of_live_or_virtual hDest (.inr (hFApply' ▸ hRegVirt))
    exact ⟨values, afterReads, operands, result, effects, changed, stored, hAns,
      hReadMem, hNoTrap, hResolveMem, hOp', hAddrKeys', ⟨hPl, hWrites⟩, rfl⟩
  · simp [hRelStored.effectsEq]

/-- `op_virtual_step_simulates_at` at some choice (the unindexed step). -/
theorem op_virtual_step_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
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
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hCompat : FrameCompat mem rv q.frame base)
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (hMatLoads : ∀ op ∈ extractLoadPreOps loads, IsMatRead mem q.frame op)
    (hR : R mem rv base rho0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ vs a, mem.readArgs mArgs q = some (vs, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual)
    (hNonInt : DefNonInterfering rho1 x v.id)
    (hStep : rv.opStep q' q''
      (.located orig (.op (BIR.register base v) fop (decodeArgs base sArgs) checks
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩))) false) :
    ∃ q₁,
      mem.InstructionStepWith q q₁ false false
        (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, .value v⟩))
        [] [] q₁ q'' ∧
      q₁.effects = q''.effects := by
  have h0 : rv.metaView.InstructionStepWith q' q'' false true
      (.op (BIR.register base v) fop (decodeArgs base sArgs) checks
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false := hStep
  obtain ⟨c, hc⟩ := Memory.instructionStepWith_iff.mp h0
  obtain ⟨q₁, hM, rest⟩ := op_virtual_step_simulates_at hPresOwn hVF hVF' hCompat hWF hWF' hMatLoads hR
    hPendMatch hArgsRen hArgsReady hMatAddrs hXCls hXTy hXLive hXWritePerm hRegVirt hNonInt c hc
  exact ⟨q₁, Memory.instructionStepWith_iff.mpr ⟨c, hM⟩, rest⟩

/-- **Theorem 3b (End-to-end synthetic loads prefix + `.op` consume simulation — Item 2b)**:
From a checkpoint `R ... [] [] q q'`, executes an arbitrary synthetic `.load` prefix
(`ExecSyntheticLoads rv base loads q' q'_loaded`) as target-only stutters followed by
the consuming `.located orig (.op ...)` step (`q'_loaded → q''`), simulating to a single
`Memory` `.op` step (`q → q₁`) with mixed virtual, materialized, and literal operands!

Stated at the register view's choice `c`: the source `.op` takes the same answer and no
placement. -/
theorem op_with_loads_simulates_at {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded q'' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck}
    {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hCompat : FrameCompat mem rv q.frame base)
    (hR0 : R mem rv base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem rv q.frame base rho0 loads [])
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ vs a, mem.readArgs mArgs q = some (vs, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual)
    (hNonInt : DefNonInterfering rho1 x v.id)
    (hLoadsExec : ExecSyntheticLoads rv base loads q' q'_loaded)
    (c : StepChoice language)
    (hOpStep : rv.metaView.InstructionStepChoice c q'_loaded q'' false true
      (.op (BIR.register base v) fop (decodeArgs base sArgs) checks
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) :
    ∃ q₁,
      mem.InstructionStepChoice c q q₁ false false
        (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
      R mem rv base
        (updateRho rho1 x (some ⟨ty, .value v⟩))
        [] [] q₁ q'' ∧
      q₁.effects = q''.effects := by
  obtain ⟨pendNew, hRLoaded, hPM, _, hFLoaded⟩ :=
    synthetic_loads_prefix_simulates (preOps := []) (pending := []) hVF hVF' hCompat hR0 hWF hWF'
      hLoadsWF hLoadsExec
  simp only [List.nil_append] at hRLoaded
  exact op_virtual_step_simulates_at hPresOwn hVF hVF' hCompat hWF (hLoadsExec.stateWF hVF' hWF')
    (loadsWellFormed_isMatRead hLoadsWF) hRLoaded hPM hArgsRen hArgsReady hMatAddrs
    hXCls hXTy hXLive hXWritePerm (hFLoaded.symm ▸ hRegVirt) hNonInt c hOpStep

/-- `op_with_loads_simulates_at` at some choice (the unindexed step). -/
theorem op_with_loads_simulates {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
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
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hCompat : FrameCompat mem rv q.frame base)
    (hR0 : R mem rv base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem rv q.frame base rho0 loads [])
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ vs a, mem.readArgs mArgs q = some (vs, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegVirt : rv.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual)
    (hNonInt : DefNonInterfering rho1 x v.id)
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
        [] [] q₁ q'' ∧
      q₁.effects = q''.effects := by
  have h0 : rv.metaView.InstructionStepWith q'_loaded q'' false true
      (.op (BIR.register base v) fop (decodeArgs base sArgs) checks
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false := hOpStep
  obtain ⟨c, hc⟩ := Memory.instructionStepWith_iff.mp h0
  obtain ⟨q₁, hM, rest⟩ := op_with_loads_simulates_at hPresOwn hVF hVF' hCompat hR0 hWF hWF' hLoadsWF
    hArgsRen hArgsReady hMatAddrs hXCls hXTy hXLive hXWritePerm hRegVirt hNonInt hLoadsExec c hc
  exact ⟨q₁, Memory.instructionStepWith_iff.mpr ⟨c, hM⟩, rest⟩

end Semantics

/-! ## 6. Concrete Round-2 Positive Instantiations and Linear-Moves Witnesses (Items 1, 2, 8)

1. `concrete_op_with_loads_immutable_linear_dest`: non-vacuously instantiates
   `op_with_loads_simulates` on an **immutable linear destination** (`isCopy = false`,
   `mutableLocals = []`, `x ∉ q.initialized` — Item 1) with **4 mixed operands**
   `[virtual .copy, materialized .copy, literal, materialized .move]` preceded by 2 synthetic
   `.load` stutters executed via `ExecSyntheticLoads` (Item 2b).
2. `concrete_zero_linear_move_step`: non-vacuously instantiates `bind_virtual_zero_simulates`
   on an immutable linear move `bind x (.move y)` (Item 2a + Item 8 soundness of ownership
   transfer by `rho` alias).
3. `linear_loop_zero_move_stuck`: a step-local fact
   on a loop back-edge. If `bind x (.move y)` aliases `x` to `y`'s header-parameter register
   `v_y` and `x` stays initialized across the back-edge, the parameter write interferes:
   `DefNonInterfering` rejects it and the `RegView` `Transfer` is stuck. This shows that
   `DefNonInterfering` must be checked at block parameters. The model elides the loop exit,
   so its source is not a safe program; under a safe source `x` is consumed before the
   back-edge. -/
section Round2Witnesses

abbrev r2Language : CoreLanguage :=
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

theorem r2Language_preservesOwnIdsBounded : PreservesOwnIdsBounded r2Language := by
  intro _ _ _ _ _ _ _ before _ _ after h hB
  rcases h with ⟨_, _, _, _, _, _, _, rfl⟩ | ⟨_, _, _, _, _, _, _, rfl⟩ <;> exact hB

def r2Base : Nat := 10

def r2MixMem : Memory witnessLowering witnessProfile where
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

def r2MixRV : SpikeRegView witnessLowering witnessProfile where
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

theorem r2MixCompat : FrameCompat (language := r2Language) r2MixMem r2MixRV witnessFn r2Base where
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
  regVirtTyped := fun p hp => by
    unfold Memory.classAt r2MixRV at hp
    unfold Memory.rootType r2MixRV
    simp only [AList.lookup] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 => cases hp
    | 10 | 11 | 12 | 13 => exact ⟨_, rfl⟩
    | n + 14 => cases hp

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
        [] [] q1 q'' ∧
      R (language := r2Language) r2MixMem r2MixRV r2Base rho0 [] [] q0 q0' ∧
      LoadsWellFormed (language := r2Language) r2MixMem r2MixRV witnessFn r2Base rho0 loads [] ∧
      ArgsRename (language := r2Language) (lang := witnessLowering)
        (.instOperand witnessFn ⟨0⟩ 0) 0 rho0 mArgs loads sArgs rho0 ∧
      MixedArgsReady (language := r2Language) r2MixMem q0 mArgs ∧
      DefNonInterfering (language := r2Language) (lang := witnessLowering) rho0 ⟨0⟩ v3.id := by
  let v0 : SSAValue EarlyTy witnessU8Ty := ⟨0⟩
  let v1 : SSAValue EarlyTy witnessU8Ty := ⟨1⟩
  let v2 : SSAValue EarlyTy witnessLinTy := ⟨2⟩
  let v3 : SSAValue EarlyTy witnessLinTy := ⟨3⟩
  let rho0 : Rho EarlyTy witnessLowering.literal :=
    fun p => if p = ⟨1⟩ then some ⟨witnessU8Ty, .value v0⟩ else none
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
  have hR0 : R (language := r2Language) r2MixMem r2MixRV r2Base rho0 [] [] q0 q0' :=
    R.of_checkpoint {
      frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
      addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
      effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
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
      virtAgree := fun x xTy hx hTy hxInit hTrk => by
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
      linearRhoUnique := fun x _ xTy _ _ _ _ _ hTy _ hLin _ _ _ hRho _ _ => by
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
      (.instOperand witnessFn ⟨0⟩ 0) 0 rho0 mArgs loads sArgs rho0 := by
    dsimp only [mArgs, loads, sArgs]
    have hR1 : ReadRenames (language := r2Language) (lang := witnessLowering)
        (.instOperand witnessFn ⟨0⟩ 0 0) rho0 (.copy ⟨⟨⟨1⟩, []⟩, .virtual⟩) [] (.value v0) rho0 :=
      ReadRenames.virtualCopy (language := r2Language) (lang := witnessLowering) (rho := rho0)
        (site := .instOperand witnessFn ⟨0⟩ 0 0) ⟨1⟩ (.value v0) rfl
    have hR2 : ReadRenames (language := r2Language) (lang := witnessLowering)
        (.instOperand witnessFn ⟨0⟩ 0 1) rho0 (ReadMode.copy.toMemoryRead ⟨⟨⟨2⟩, []⟩, .materialized⟩)
        [.synthetic (.instOperand witnessFn ⟨0⟩ 0 1) (.load .copy v1 ⟨⟨2⟩, []⟩)] (.value v1) rho0 := by
      refine ReadRenames.materializedLoad (language := r2Language) (lang := witnessLowering)
        (rho := rho0) .copy ⟨⟨2⟩, []⟩ v1 ?_
      intro z sr hz
      by_cases h1 : z = ⟨1⟩
      · subst h1; simp only [rho0, ↓reduceIte] at hz
        obtain rfl := Option.some.inj hz.symm; decide
      · simp [rho0, h1] at hz
    have hR3 : ReadRenames (language := r2Language) (lang := witnessLowering)
        (.instOperand witnessFn ⟨0⟩ 0 2) rho0 (.literal (ty := witnessU8Ty) ⟨[30]⟩) [] (.literal ⟨[30]⟩) rho0 :=
      .literal ⟨[30]⟩
    have hR4 : ReadRenames (language := r2Language) (lang := witnessLowering)
        (.instOperand witnessFn ⟨0⟩ 0 3) rho0 (ReadMode.move.toMemoryRead ⟨⟨⟨3⟩, []⟩, .materialized⟩)
        [.synthetic (.instOperand witnessFn ⟨0⟩ 0 3) (.load .move v2 ⟨⟨3⟩, []⟩)] (.value v2) rho0 := by
      refine ReadRenames.materializedLoad (language := r2Language) (lang := witnessLowering)
        (rho := rho0) .move ⟨⟨3⟩, []⟩ v2 ?_
      intro z sr hz
      by_cases h1 : z = ⟨1⟩
      · subst h1; simp only [rho0, ↓reduceIte] at hz
        obtain rfl := Option.some.inj hz.symm; decide
      · simp [rho0, h1] at hz
    exact .cons hR1 (.cons hR2 (.cons hR3 (.cons hR4 .nil)))
  have hLoadsWF : LoadsWellFormed (language := r2Language) r2MixMem r2MixRV witnessFn r2Base rho0 loads [] := by
    refine ⟨rfl, rfl, rfl, ?_, by decide, rfl, rfl, rfl, ?_, by decide, trivial⟩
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
  have hNonInt : DefNonInterfering (language := r2Language) (lang := witnessLowering) rho0 ⟨0⟩ v3.id := by
    intro z sr _ hz
    by_cases h1 : z = ⟨1⟩
    · subst h1; simp only [rho0, ↓reduceIte] at hz; obtain rfl := Option.some.inj hz.symm; decide
    · simp [rho0, h1] at hz
  have hZeroNV : ∀ (mem' : Memory witnessLowering witnessProfile) (q : MemoryRegisters r2Language witnessProfile),
      mem'.classAt witnessFn ⟨2⟩ = some .materialized → mem'.classAt witnessFn ⟨3⟩ = some .materialized →
      q.frame = witnessFn →
      q.zeroValues = [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)] →
      ∀ root val, (root, val) ∈ q.zeroValues → mem'.classAt q.frame root ≠ some .virtual := by
    intro mem' q h2 h3 hF hZ root val hm
    rw [hZ] at hm
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hm
    rw [hF]
    rcases hm with hEq | hEq <;> (have hR := (Prod.mk.inj hEq).1; subst hR) <;> simp [h2, h3]
  have hWF0 : Memory.StateWF (language := r2Language) r2MixMem q0 := Memory.StateWF.of_unaddressed (language := r2Language) (by decide) (by decide) (by decide)
    (fun _ h => nomatch h) (fun _ h => nomatch h) (hZeroNV _ _ rfl rfl rfl rfl) rfl rfl rfl .empty
  have hWF0' : Memory.StateWF (language := r2Language) r2MixRV.metaView q0' := Memory.StateWF.of_unaddressed (language := r2Language) (by decide) (by decide) (by decide)
    (fun _ h => nomatch h) (fun _ h => nomatch h) (hZeroNV _ _ rfl rfl rfl rfl) rfl rfl rfl .empty
  obtain ⟨q1, hMemStep, hR1, _⟩ :=
    op_with_loads_simulates (language := r2Language) (lang := witnessLowering)
      (addrs := []) r2Language_preservesOwnIdsBounded (fun _ _ _ _ _ _ => rfl) (fun _ _ _ _ _ _ => rfl)
      r2MixCompat hR0 hWF0 hWF0' hLoadsWF hArgsRen hArgsReady
      (fun _ h => nomatch h) rfl rfl (by decide)
      (readArgs_writePerm fun h => absurd h (by decide)) rfl hNonInt hExecLoads hOpStep
  exact ⟨rfl, rfl, by decide, qLoaded', q'', q1, hExecLoads, hOpStep, hMemStep, hR1,
    hR0, hLoadsWF, hArgsRen, hArgsReady, hNonInt⟩

/-- **Concrete Positive Witness #2 (Item 2a & Item 8 soundness)**:
Non-vacuously executes `bind_virtual_zero_simulates` on an immutable linear virtual move
`bind x (.move y)` (`isCopy = false`, `mutableLocals = []`): `RegView` takes **zero steps**
(`q'` unchanged!), `Memory` moves `y` to `x`, and ownership of `v_y` transfers from `y` to `x`
as the `rho` alias inside `R`. -/
theorem concrete_zero_linear_move_step :
    let vY : SSAValue EarlyTy witnessLinTy := ⟨2⟩
    let rho0 : Rho EarlyTy witnessLowering.literal :=
      fun p => if p = ⟨3⟩ then some ⟨witnessLinTy, .value vY⟩ else none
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
        [] [] q1 q0' := by
  let vY : SSAValue EarlyTy witnessLinTy := ⟨2⟩
  let rho0 : Rho EarlyTy witnessLowering.literal :=
    fun p => if p = ⟨3⟩ then some ⟨witnessLinTy, .value vY⟩ else none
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
  have hR0 : R (language := r2Language) mem r2MixRV r2Base rho0 [] [] q0 q0' :=
    R.of_checkpoint {
      frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
      addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
      effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
      matLiveAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 3 => cases hp | 1 | 2 => cases hp | n + 4 => cases hp
      matInitAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 3 => cases hp | 1 | 2 => cases hp | n + 4 => cases hp
      regLiveValid := fun p hp => by
        have hEq := List.mem_singleton.mp hp; subst hEq; exact Or.inr ⟨by decide, rfl⟩
      virtAgree := fun x xTy hx hTy hxInit hTrk => by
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
        exact Or.inr ⟨⟨3⟩, rfl, rfl, List.mem_cons_self, rfl⟩
      linearRhoUnique := fun x z _ _ _ _ _ _ _ _ _ _ _ _ hxR hzR _ => by
        by_cases h3 : x = ⟨3⟩ <;> by_cases h3' : z = ⟨3⟩
        · exact h3.trans h3'.symm
        · simp [rho0, h3'] at hzR
        · simp [rho0, h3] at hxR
        · simp [rho0, h3] at hxR }
  obtain ⟨q1, hStep, hR1, _⟩ :=
    bind_virtual_zero_simulates (language := r2Language) (lang := witnessLowering)
      (fn := witnessFn) (blk := ⟨0⟩) (instIdx := 0) (x := ⟨0⟩) (loads := []) (pending := [])
      (mem := mem) (q := q0) (q' := q0')
      (fun _ _ _ _ _ _ => rfl)
      (Memory.StateWF.of_unaddressed (language := r2Language) (by decide) (by decide) (by decide) (fun _ h => nomatch h) (fun _ h => nomatch h)
        (fun _ _ h => nomatch h) rfl rfl rfl .empty)
      hR0 trivial (.virtualMove ⟨3⟩ (.value vY) rfl)
      ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, .other witnessLinDecl, rfl⟩
      rfl rfl (by decide) (readValue_writePerm fun h => absurd h (by decide))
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
   `bind x (.move y)` (`rho x = v_y`, so `x` owns `v_y`), `v_y` remains initialized at the
   back-edge `B_store → B1`, causing BOTH `¬ DefNonInterfering` AND `¬ ∃ qNext, Transfer ...`
   in `RegView`. The model elides the loop exit, so its source is not a safe program. -/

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
  regVirtTyped := fun p hp => by
    unfold Memory.classAt linLoopRV at hp
    unfold Memory.rootType linLoopRV
    simp only [AList.lookup] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 => cases hp
    | 10 | 11 | 12 | 13 => exact ⟨_, rfl⟩
    | n + 14 => cases hp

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
- `rho_back` maps `x ↦ v_y` (`⟨1⟩`), so `x` owns `v_y`, and in `RegView`'s
  state `qBack'` right after `w = makeTok()`, register `v_y` (`⟨11⟩`) is STILL initialized!
- Consequently:
  1. `¬ DefNonInterfering rho_back y v_y.id` (the renaming witness rejects `B1`'s
     param `y ← v_y` because `x ≠ y` still aliases `v_y`); AND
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
    let qBack' : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨2⟩, 1,
        [(⟨12⟩, .other witnessLinDecl), (⟨10⟩, .scalar (.int .u8 1)), (⟨11⟩, .other witnessLinDecl)], [],
        [⟨12⟩, ⟨10⟩, ⟨11⟩], [⟨12⟩, ⟨10⟩, ⟨11⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let backEdgeRV : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
      ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨12⟩, []⟩, .virtual⟩⟩]⟩
    ¬ DefNonInterfering (language := r2Language) (lang := witnessLowering) rhoBack ⟨1⟩ vY.id ∧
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
  let qBack' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨2⟩, 1,
      [(⟨12⟩, .other witnessLinDecl), (⟨10⟩, .scalar (.int .u8 1)), (⟨11⟩, .other witnessLinDecl)], [],
      [⟨12⟩, ⟨10⟩, ⟨11⟩], [⟨12⟩, ⟨10⟩, ⟨11⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let backEdgeRV : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
    ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨12⟩, []⟩, .virtual⟩⟩]⟩
  refine ⟨?_, ?_⟩
  · intro hNI
    exact hNI.apply ⟨0⟩ _ (by decide) rfl rfl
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

end Round2Witnesses

end Concrete.Memory.SSARenamingSpike
