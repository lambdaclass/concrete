import Concrete.Memory.SSARenamingPointRel

/-!
# Saved frames: the ghost caller stack (IR1 spike, unsealed)

`StateRel` is now `Shared` (bytes, ownership, effects, address counter, exhaustion: equal on both
sides across frames) plus `FrameRel` (the frame-local fields, over a pair of `MemoryFrame`s). This
file relates the saved caller frames:

- `SavedFrame`: ghost data, one entry per caller frame. It records the call site `(blk, idx)`
  and the static data the call's renaming produced there: the `rho` after the operand reads
  (`rho1`), the destination on both sides (`mDst`, `sDst`) and the `rho` after the destination
  write (`rho2`).
- `CallerRel`: a saved `Memory` frame and a saved register-view frame are related under a
  `SavedFrame` when
  - `FrameRel` holds under `rho1` with no pending loads (a call reads its pending loads before it
    pushes the frame);
  - the witness is consistent: the `Memory` frame resumes at `(blk, idx + 1)`, the instruction at
    `(blk, idx)` is a call to `mDst` whose destination renames from `rho1` to `rho2`
    (`OptDestRenames`) as recorded, and the register view resumes at the
    lowered point of `(blk, idx + 1)` (`PointRel` under `rho2`, the `rho` the frame has once the
    return has written the destination);
  - the destinations are the recorded ones, the register view's decoded at the caller's base.
- `CallersRel`: `CallerRel` position by position along the two caller lists.
- `ProgRel`: the active frame's `ActiveRel` plus `CallersRel` for the stack.

The **framing lemma** (`CallersRel.applyOperation`): a step of the active frame touches the saved
frames only through `Memory.applyOperation`'s `updateAddressed`. With `logical = false` (every
`Memory` and register-view step) it rewrites the `zeroValues` of addressed roots and keeps their
keys. The two sides' saved frames have equal `addressIds` and `zeroValues` (`FrameRel`), so they are
rewritten identically, and `CallerRel` is preserved. Every other step keeps the caller lists.
`StateRel.callersAddressedEq` follows from `CallersRel` (`CallersRel.addressedEq`).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Frames

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **A saved frame's ghost record**: the call site and the static data its renaming produced. -/
structure SavedFrame {Ty : Type} (lang : LoweringLanguage Ty) where
  blk : BlockId
  idx : Nat
  rho1 : Rho Ty lang.literal
  mDst : Option (Sigma (MemoryPlace Ty))
  sDst : Option (Sigma (SSADest Ty))
  rho2 : Rho Ty lang.literal

/-- The register view's destination of a lowered call, decoded at the caller's base. -/
def decodeOptDest (base : Nat) (d : Option (Sigma (SSADest language.operands.Ty))) :
    Option (Sigma (MemoryPlace language.operands.Ty)) :=
  d.map fun d => ⟨d.1, decodeDest base d.2⟩

/-- **The call site of a saved frame is consistent with the witness**: the instruction at
`(s.blk, s.idx)` of `fn` is a call with destination `s.mDst`, and that destination renames from
`s.rho1` to `s.rho2` as recorded (`OptDestRenames`), the clause the return replays.

The operand clause (`OperandsRename` into `s.rho1`) is deliberately not recorded. The return reads
no operand of the call, and the record is anchored to the witness without it: `CallerRel.point`
pins `s.rho2` (the point relation at the resume point `(s.blk, s.idx + 1)` fixes the `rho` there
from the witness), and `s.rho1` is tied to `s.rho2` by the destination clause. The `rho1` the saved
frame is related under (`CallerRel.frame`) is the one `call_progress` produced at the site. -/
def SiteRenames (mem : Memory lang profile) (fn : FnId) (s : SavedFrame lang) : Prop :=
  ∃ (mBlk : MemoryBlock lang) (orig : Origin) (callee : FnId)
    (mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))) (checks : List OperationCheck),
    blockOf mem fn s.blk = some mBlk ∧
    mBlk.body[s.idx]? = some ⟨orig, .call callee s.mDst mArgs checks⟩ ∧
    OptDestRenames s.rho1 s.mDst s.sDst s.rho2

/-- **A saved `Memory` frame and a saved register-view frame, related under their record.** -/
structure CallerRel (mem : Memory lang profile) (ssa : SpikeSSA lang profile) (P : ProgramRenaming mem ssa)
    (s : SavedFrame lang) (c c' : MemoryContinuation language.operands.Ty language.operands.Val) : Prop where
  /-- The frame-local fields, under the `rho` after the call's operand reads, with no pending
  loads. -/
  frame : FrameRel mem ssa.regView (ssa.baseOf c.caller.frame) s.rho1 [] c.caller c'.caller
  /-- `Memory` resumes after the call. -/
  blockEq : c.caller.block = s.blk
  pcEq : c.caller.instruction = s.idx + 1
  /-- The call at the site renamed to exactly the recorded data. -/
  site : SiteRenames mem c.caller.frame s
  /-- The lowered program holds the call: a lowered block of the caller's function has a located
  call writing `s.sDst` (the register view's side of the site; it types a register destination,
  `CallLowered.regType`). -/
  lowered : CallLowered ssa c.caller.frame s.sDst
  /-- The register view resumes at the lowered point of `(blk, idx + 1)`, under the `rho` after
  the destination write. -/
  point : PointRel mem ssa P s.rho2 0 c.caller c'.caller
  destM : c.destination = s.mDst
  destR : c'.destination = decodeOptDest (ssa.baseOf c.caller.frame) s.sDst

/-- `CallerRel` position by position along the caller lists. -/
inductive CallersRel (mem : Memory lang profile) (ssa : SpikeSSA lang profile) (P : ProgramRenaming mem ssa) :
    List (SavedFrame lang) →
    List (MemoryContinuation language.operands.Ty language.operands.Val) →
    List (MemoryContinuation language.operands.Ty language.operands.Val) → Prop where
  | nil : CallersRel mem ssa P [] [] []
  | cons {s : SavedFrame lang} {stk : List (SavedFrame lang)}
      {c c' : MemoryContinuation language.operands.Ty language.operands.Val}
      {cs cs' : List (MemoryContinuation language.operands.Ty language.operands.Val)} :
      CallerRel mem ssa P s c c' → CallersRel mem ssa P stk cs cs' →
      CallersRel mem ssa P (s :: stk) (c :: cs) (c' :: cs')

/-- **The program relation**: the active frame's `ActiveRel` and the saved frames' `CallersRel`
under the ghost stack `stk`. -/
def ProgRel (mem : Memory lang profile) (ssa : SpikeSSA lang profile) (P : ProgramRenaming mem ssa)
    (rho : Rho language.operands.Ty lang.literal)
    (preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal)))
    (pending : Pending language.operands.Ty language.operands.Val)
    (stk : List (SavedFrame lang)) (q q' : MemoryRegisters language profile) : Prop :=
  ActiveRel mem ssa P rho preOps pending q q' ∧ CallersRel mem ssa P stk q.callers q'.callers

theorem CallersRel.length {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {stk : List (SavedFrame lang)}
    {cs cs' : List (MemoryContinuation language.operands.Ty language.operands.Val)}
    (h : CallersRel mem ssa P stk cs cs') : cs'.length = cs.length ∧ stk.length = cs.length := by
  induction h with
  | nil => exact ⟨rfl, rfl⟩
  | cons _ _ ih => exact ⟨by simp [ih.1], by simp [ih.2]⟩

/-- **`StateRel.callersAddressedEq` is a consequence of `CallersRel`.** -/
theorem CallersRel.addressedEq {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {stk : List (SavedFrame lang)}
    {cs cs' : List (MemoryContinuation language.operands.Ty language.operands.Val)}
    (h : CallersRel mem ssa P stk cs cs') :
    cs'.map (fun c => (c.caller.addressIds, c.caller.zeroValues)) =
      cs.map (fun c => (c.caller.addressIds, c.caller.zeroValues)) := by
  induction h with
  | nil => rfl
  | cons hc _ ih => simp only [List.map_cons, hc.frame.addressIdsEq, hc.frame.zeroValuesEq, ih]

/-! ## The framing lemma -/

/-- The physical (`logical = false`) rewrite of a frame's addressed values: `zeroValues` entries
of addressed roots take the operation's new value; the keys stay. -/
def zeroUpdate (values : AList Hybrid.Place language.operands.Val) (f : MemoryFrame language.operands.Val) :
    MemoryFrame language.operands.Val :=
  {f with zeroValues := List.map (fun (root, value) =>
    (root, ((AList.lookup f.addressIds root).bind (AList.lookup values)).getD value)) f.zeroValues}

theorem applyOperation_callers_false (q : MemoryRegisters language profile)
    (changed : OperationStore language.operands.Val) :
    (Memory.applyOperation q false changed).callers =
      q.callers.map fun c => {c with caller := zeroUpdate changed.addressedValues c.caller} := by
  unfold Memory.applyOperation
  rfl

/-- **The physical rewrite of addressed values keeps `FrameRel`**: both frames have the same
`addressIds` and `zeroValues`, so they are rewritten identically, and no other field changes. -/
theorem FrameRel.zeroUpdate {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {pending : Pending language.operands.Ty language.operands.Val}
    {f f' : MemoryFrame language.operands.Val} (h : FrameRel mem rv base rho pending f f')
    (values : AList Hybrid.Place language.operands.Val) :
    FrameRel mem rv base rho pending (SSARenamingSpike.zeroUpdate values f) (SSARenamingSpike.zeroUpdate values f') :=
  { h with
    zeroValuesEq := by
      show List.map _ f'.zeroValues = List.map _ f.zeroValues
      rw [h.zeroValuesEq, h.addressIdsEq] }

theorem CallerRel.zeroUpdate {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {s : SavedFrame lang}
    {c c' : MemoryContinuation language.operands.Ty language.operands.Val} (h : CallerRel mem ssa P s c c')
    (values : AList Hybrid.Place language.operands.Val) :
    CallerRel mem ssa P s {c with caller := SSARenamingSpike.zeroUpdate values c.caller}
      {c' with caller := SSARenamingSpike.zeroUpdate values c'.caller} where
  frame := h.frame.zeroUpdate values
  blockEq := h.blockEq
  pcEq := h.pcEq
  site := h.site
  lowered := h.lowered
  point := h.point
  destM := h.destM
  destR := h.destR

/-- **The framing lemma.** An operation of the active frame rewrites the saved frames only through
`applyOperation` (with `logical = false`, as in every `Memory` and register-view step). When both
sides install the same addressed values, every `CallerRel` is preserved. -/
theorem CallersRel.applyOperation {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (h : CallersRel mem ssa P stk q.callers q'.callers) (changed changed' : OperationStore language.operands.Val)
    (hEq : changed'.addressedValues = changed.addressedValues) :
    CallersRel mem ssa P stk (Memory.applyOperation q false changed).callers
      (Memory.applyOperation q' false changed').callers := by
  rw [applyOperation_callers_false, applyOperation_callers_false, hEq]
  generalize q.callers = cs at h
  generalize q'.callers = cs' at h
  induction h with
  | nil => exact .nil
  | cons hc _ ih => exact .cons (hc.zeroUpdate _) ih

/-- Every other step keeps both caller lists, and so `CallersRel`. -/
theorem CallersRel.of_callers_eq {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {stk : List (SavedFrame lang)} {q q' n n' : MemoryRegisters language profile}
    (h : CallersRel mem ssa P stk q.callers q'.callers) (hC : n.callers = q.callers) (hC' : n'.callers = q'.callers) :
    CallersRel mem ssa P stk n.callers n'.callers := by
  rw [hC, hC']; exact h

end Frames

end Concrete.Memory.SSARenamingSpike
