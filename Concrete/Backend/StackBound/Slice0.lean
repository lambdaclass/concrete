import Concrete.Backend.StackBound.Slice0Check
import Concrete.Backend.LCBJob
import LeanCompilerBackend.Verified.Job
import LeanCompilerBackend.Verified.Machine
import LeanCompilerBackend.Verified.FrameProofs
import LeanCompilerBackend.Verified.EntryProofs

/-!
# Slice 0 Stack-Bound Instantiation and LCB Machine-Semantics Soundness

Instantiates `Concrete.Backend.StackBound` for Slice 0 (single LCB function `concrete_body`, no
calls) via the backend-parametric `lcbPlanFrameSource : FrameSizeSource Source.Function` backed by
LCB's verified frame planner (`LeanCompilerBackend.Verified.planFrame`).

## Scope and remaining premises

* **What this module proves (`slice0_sound_lcb_machine`, `lcbInput_sound_lcb_machine`,
  `slice0_refusal_sound`, `enforceLCBInputBudget_refusal`)**:
  - `artifact.code.stackMIR.layout = planFrame f` and `artifact.code.assembly.frameBytes =
    cert.boundBytes ≤ maxStackBytes`, 16-byte aligned and capped at `4080` bytes;
  - `MaxStackBytesAccepted@1` (`ConcreteSpec.Project.MaxStackBytesAccepted`) holds on acceptance
    and fails with `Refusal.stackBudget` (`POLICY`, exit `1`) on refusal;
  - `entrySP_nonwrap`: pure arithmetic non-wraparound of `Machine.initial` whenever an aligned
    `entrySP` satisfies `maxStackBytes ≤ entrySP < 2 ^ 64` (this is **not** OS stack provisioning);
  - every non-stuck `Machine.Steps` execution of `Machine.stepMIR` and `Machine.stepAssembly`
    preserves `stackDepth ≤ cert.boundBytes ≤ maxStackBytes`, keeps every `Machine.address` window
    inside `[entrySP - cert.boundBytes, entrySP)`, restores `sp = entrySP` on return, and reaches
    `stackDepth = cert.boundBytes` in `1` MIR / `≤ 1` assembly step (and strictly exceeds
    `maxStackBytes` in `1` step whenever refused).
* **What stays open beyond this module** (explicitly tracked in `Concrete.PremiseCatalog` and
  ROADMAP):
  1. **LCB no-stuck obligation** (open LCB C01 obligation: `Machine.enter`/`leave`/`address`
     already guard `sp` and frame accesses along non-stuck `Machine.Steps`);
  2. **Assembly-to-bytes and linking refinement** (`P_lcb_native` / `P_lcb_compatibility`,
     `P_assembler`, `P_linker`, `P_image_decode`, `P_loader`, `P_isa`);
  3. **Final linked binary bound on LLVM and LCB** (Amendment 2026-12-06 item 3, R-0754):
     `lcbPlanFrameSource` covers only LCB `concrete_body` at the pre-emission boundary, not `main`,
     `concrete_rt_write_all`, or LLVM objects. Whole-image stack adequacy and OS stack provisioning
     stay covered by `P_image_stack`, `P_rt`, and `P_launch` until R-0754 connects the final-image
     binary decoder (ELF parsing on `wip/image-checker-m1`).
-/

namespace Concrete.Backend.StackBound

open ConcreteSpec.Core (FnId PremiseId RuleId RegisteredRule validateRule)
open ConcreteSpec.Project (Clause ClauseAccepted MaxStackBytesAccepted maxStackBytesPolicyRule)
open Concrete.Interfaces (Profile LCBInput)
open Concrete.Backend.LCBJob (lcbFunctionJob)
open LeanCompilerBackend (Width)
open LeanCompilerBackend.Verified

/-! ## 4. LCB Machine Semantics Stack Invariants (MIR and Typed AArch64) -/

/-- Live stack depth below the caller's entry stack pointer in an LCB machine state. -/
def stackDepth (d : Machine.Data) : Nat := d.entrySP - d.sp

/-- Every byte in the access window `[d.sp + offset, d.sp + offset + width.bytes)` lies inside
the caller-provisioned `[entrySP - bound, entrySP)` frame region. -/
def AccessWithinBound (entrySP bound : Nat) (d : Machine.Data) (width : Width) (offset : Nat) : Prop :=
  entrySP - bound ≤ d.sp + offset ∧ d.sp + offset + width.bytes ≤ entrySP

/-- Core frame-stack invariant preserved across every step of `Machine.stepMIR` and
`Machine.stepAssembly`: the entry stack pointer, allocated frame size, frame-space bound,
and byte-memory size remain fixed, and `sp` equals `entrySP - frameBytes` while active and
`entrySP` while inactive (coinciding at `frameBytes = 0`). -/
def StackInvariant (entrySP frameBytes : Nat) (d : Machine.Data) : Prop :=
  d.entrySP = entrySP ∧
  d.frameBytes = frameBytes ∧
  frameBytes ≤ entrySP ∧
  d.entrySP < 2 ^ 64 ∧
  d.memory.size = frameBytes ∧
  (if d.active then d.sp = entrySP - frameBytes else d.sp = entrySP)

theorem StackInvariant.depth_le {entrySP frameBytes : Nat} {d : Machine.Data}
    (inv : StackInvariant entrySP frameBytes d) :
    stackDepth d ≤ frameBytes ∧ entrySP - frameBytes ≤ d.sp ∧ d.sp ≤ entrySP := by
  obtain ⟨hEntry, _, hSpace, _, _, hSp⟩ := inv
  unfold stackDepth
  cases ha : d.active <;> simp only [ha, Bool.false_eq_true, ↓reduceIte] at hSp <;> omega

theorem StackInvariant.address_within {entrySP frameBytes bound : Nat} {d : Machine.Data}
    (inv : StackInvariant entrySP frameBytes d) (hBound : frameBytes ≤ bound)
    {width : Width} {offset idx : Nat} (hAddr : Machine.address d width offset = .ok idx) :
    AccessWithinBound entrySP bound d width offset := by
  obtain ⟨hEntry, hFrame, hSpace, _, _, _⟩ := inv
  unfold Machine.address at hAddr
  simp only [hEntry, hFrame, bind, Except.bind, pure, Except.pure, throw, throwThe,
    MonadExceptOf.throw] at hAddr
  split at hAddr
  · cases hAddr
  · split at hAddr
    · cases hAddr
    · rename_i hCond
      simp only [Bool.or_eq_true, bne_iff_ne, decide_eq_true_eq, not_or] at hCond
      exact ⟨by omega, by omega⟩

theorem entryState_stackInvariant {parameters : Array Width} {arguments : Array Source.Value}
    {frameBytes : Nat} {assembly : Bool} {s : Machine.State}
    (entry : Machine.EntryState parameters arguments frameBytes assembly s) :
    StackInvariant s.data.entrySP frameBytes s.data ∧ stackDepth s.data = 0 := by
  rcases entry with ⟨_, _, hSp, _, hSpace, hNowrap, _, _, hFrame, hMem, _, _, hAct, _, _, _⟩
  refine ⟨⟨rfl, hFrame, hSpace, hNowrap, hMem, ?_⟩, ?_⟩
  · cases assembly with
    | false => simp [hAct, hSp]
    | true =>
      by_cases hZero : frameBytes = 0
      · subst hZero; simp [hAct, hSp]
      · simp [hAct, hZero, hSp]
  · unfold stackDepth; omega

private theorem enter_preserves_stackInvariant {entrySP frameBytes bytes : Nat} {d d' : Machine.Data}
    (inv : StackInvariant entrySP frameBytes d) (h : Machine.enter d bytes = .ok d') :
    StackInvariant entrySP frameBytes d' := by
  obtain ⟨hEntry, hFrame, hSpace, hNowrap, hMem, _⟩ := inv
  unfold Machine.enter at h
  simp only [pure, Except.pure, throw, throwThe, MonadExceptOf.throw] at h
  split at h
  · cases h
  · rename_i hNot
    cases Except.ok.inj h
    simp only [Bool.or_eq_true, bne_iff_ne, decide_eq_true_eq, not_or] at hNot
    have hSpEq : d.sp = d.entrySP := by omega
    have hBytesEq : bytes = d.frameBytes := by omega
    exact ⟨hEntry, hFrame, hSpace, hNowrap, hMem, by simp [hSpEq, hBytesEq, hEntry, hFrame]⟩

private theorem leave_preserves_stackInvariant {entrySP frameBytes bytes : Nat} {d d' : Machine.Data}
    (inv : StackInvariant entrySP frameBytes d) (h : Machine.leave d bytes = .ok d') :
    StackInvariant entrySP frameBytes d' := by
  obtain ⟨hEntry, hFrame, hSpace, hNowrap, hMem, _⟩ := inv
  unfold Machine.leave at h
  simp only [pure, Except.pure, throw, throwThe, MonadExceptOf.throw] at h
  split at h
  · cases h
  · rename_i hNot
    cases Except.ok.inj h
    simp only [Bool.or_eq_true, bne_iff_ne, not_or] at hNot
    have hSum : d.sp + bytes = d.entrySP := by omega
    exact ⟨hEntry, hFrame, hSpace, hNowrap, hMem, by simp [hSum, hEntry]⟩

private theorem writeReg_preserves_stackInvariant {entrySP frameBytes reg : Nat} {w : Width}
    {val : UInt64} {d d' : Machine.Data}
    (inv : StackInvariant entrySP frameBytes d) (h : Machine.writeReg d w reg val = .ok d') :
    StackInvariant entrySP frameBytes d' := by
  unfold Machine.writeReg at h
  simp only [pure, Except.pure, throw, throwThe, MonadExceptOf.throw] at h
  split at h
  · cases h
  · cases Except.ok.inj h
    exact inv

private theorem store_preserves_stackInvariant {entrySP frameBytes offset : Nat} {w : Width}
    {val : UInt64} {d d' : Machine.Data}
    (inv : StackInvariant entrySP frameBytes d) (h : Machine.store d w offset val = .ok d') :
    StackInvariant entrySP frameBytes d' := by
  unfold Machine.store at h
  cases hA : Machine.address d w offset with
  | error _ => simp [hA, bind, Except.bind] at h
  | ok start =>
    simp only [hA, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at h
    subst h
    obtain ⟨hEntry, hFrame, hSpace, hNowrap, hMem, hSp⟩ := inv
    exact ⟨hEntry, hFrame, hSpace, hNowrap, by rw [Machine.writeBytes_size, hMem], hSp⟩

private theorem executeMIR_preserves_stackInvariant {f : StackMIR.Function}
    {entrySP frameBytes : Nat} {d d' : Machine.Data} {inst : StackMIR.Instruction}
    (inv : StackInvariant entrySP frameBytes d) (h : Machine.executeMIR f d inst = .ok d') :
    StackInvariant entrySP frameBytes d' := by
  cases inst with
  | enterFrame bytes => exact enter_preserves_stackInvariant inv h
  | leaveFrame bytes => exact leave_preserves_stackInvariant inv h
  | readArg width reg slot =>
    unfold Machine.executeMIR at h
    cases ho : StackMIR.offset f slot with
    | error _ => simp [ho, bind, Except.bind] at h
    | ok off =>
      cases hr : Machine.readReg d width reg with
      | error _ => simp [ho, hr, bind, Except.bind] at h
      | ok val =>
        simp only [ho, hr, bind, Except.bind] at h
        exact store_preserves_stackInvariant inv h
  | constant reg value => exact writeReg_preserves_stackInvariant inv h
  | load width reg slot =>
    unfold Machine.executeMIR at h
    cases ho : StackMIR.offset f slot with
    | error _ => simp [ho, bind, Except.bind] at h
    | ok off =>
      cases hl : Machine.load d width off with
      | error _ => simp [ho, hl, bind, Except.bind] at h
      | ok val =>
        simp only [ho, hl, bind, Except.bind] at h
        exact writeReg_preserves_stackInvariant inv h
  | store width slot reg =>
    unfold Machine.executeMIR at h
    cases ho : StackMIR.offset f slot with
    | error _ => simp [ho, bind, Except.bind] at h
    | ok off =>
      cases hr : Machine.readReg d width reg.index with
      | error _ => simp [ho, hr, bind, Except.bind] at h
      | ok val =>
        simp only [ho, hr, bind, Except.bind] at h
        exact store_preserves_stackInvariant inv h
  | alu width op dst lhs rhs =>
    unfold Machine.executeMIR at h
    cases hl : Machine.readReg d width lhs.index with
    | error _ => simp [hl, bind, Except.bind] at h
    | ok a =>
      cases hr : Machine.readReg d width rhs.index with
      | error _ => simp [hl, hr, bind, Except.bind] at h
      | ok b =>
        simp only [hl, hr, bind, Except.bind] at h
        exact writeReg_preserves_stackInvariant inv h
  | compare width op dst lhs rhs =>
    unfold Machine.executeMIR at h
    cases hl : Machine.readReg d width lhs.index with
    | error _ => simp [hl, bind, Except.bind] at h
    | ok a =>
      cases hr : Machine.readReg d width rhs.index with
      | error _ => simp [hl, hr, bind, Except.bind] at h
      | ok b =>
        simp only [hl, hr, bind, Except.bind] at h
        exact writeReg_preserves_stackInvariant inv h
  | divide width op dst lhs rhs =>
    unfold Machine.executeMIR at h
    cases hl : Machine.readReg d width lhs.index with
    | error _ => simp [hl, bind, Except.bind] at h
    | ok a =>
      cases hr : Machine.readReg d width rhs.index with
      | error _ => simp [hl, hr, bind, Except.bind] at h
      | ok b =>
        simp only [hl, hr, bind, Except.bind] at h
        exact writeReg_preserves_stackInvariant inv h

private theorem finish_return_props {d d' : Machine.Data} {w : Width} {v : Source.Value}
    {loop : Except String PUnit}
    (h : (do
            if d.sp != d.entrySP then throw "return stack mismatch"
            loop
            let value ← Machine.readReg d w 0
            pure (Machine.Transition.returned (Source.Value.constant w value.toNat) d)) =
          .ok (.returned v d')) :
    d' = d ∧ d.sp = d.entrySP := by
  by_cases hSp : d.sp = d.entrySP
  · simp only [hSp, bne_self_eq_false, Bool.false_eq_true, ↓reduceIte] at h
    cases loop with
    | error _ => cases h
    | ok _ =>
      cases hReg : Machine.readReg d w 0 with
      | error _ => simp [hReg, bind, Except.bind] at h
      | ok val =>
        simp only [hReg, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
          Machine.Transition.returned.injEq] at h
        exact ⟨h.2.symm, hSp⟩
  · have hb : (d.sp != d.entrySP) = true := bne_iff_ne.mpr hSp
    simp [hb, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h

private theorem finish_not_next {d : Machine.Data} {w : Width} {t : Machine.State}
    {loop : Except String PUnit}
    (h : (do
            if d.sp != d.entrySP then throw "return stack mismatch"
            loop
            let value ← Machine.readReg d w 0
            pure (Machine.Transition.returned (Source.Value.constant w value.toNat) d)) =
          .ok (.next t)) : False := by
  by_cases hSp : d.sp = d.entrySP
  · simp only [hSp, bne_self_eq_false, Bool.false_eq_true, ↓reduceIte] at h
    cases loop with
    | error _ => cases h
    | ok _ =>
      cases hReg : Machine.readReg d w 0 with
      | error _ => simp [hReg, bind, Except.bind] at h
      | ok val => simp [hReg, bind, Except.bind, pure, Except.pure] at h
  · have hb : (d.sp != d.entrySP) = true := bne_iff_ne.mpr hSp
    simp [hb, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h

/-- Every single step of `Machine.stepMIR` preserves `StackInvariant`. -/
theorem stepMIR_preserves_stackInvariant {f : StackMIR.Function} {entrySP frameBytes : Nat}
    {s t : Machine.State} (inv : StackInvariant entrySP frameBytes s.data)
    (hStep : Machine.Step (Machine.stepMIR f) s t) :
    StackInvariant entrySP frameBytes t.data := by
  unfold Machine.Step Machine.stepMIR at hStep
  cases hBlk : f.blocks.find? (·.label == s.label) with
  | none => simp [hBlk] at hStep
  | some blk =>
    simp only [hBlk] at hStep
    split at hStep
    · cases hInst : blk.instructions[s.position]? with
      | none => simp [hInst] at hStep
      | some inst =>
        simp only [hInst] at hStep
        cases hEx : Machine.executeMIR f s.data inst with
        | error _ => simp [hEx, bind, Except.bind] at hStep
        | ok d' =>
          simp only [hEx, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
            Machine.Transition.next.injEq] at hStep
          subst hStep
          exact executeMIR_preserves_stackInvariant inv hEx
    · split at hStep
      · cases hTerm : blk.terminator with
        | jump label =>
          simp only [hTerm, pure, Except.pure, Except.ok.injEq,
            Machine.Transition.next.injEq] at hStep
          subst hStep; exact inv
        | branch cond yes no =>
          simp only [hTerm] at hStep
          cases hr : Machine.readReg s.data .word cond.index with
          | error _ => simp [hr, bind, Except.bind] at hStep
          | ok val =>
            simp only [hr, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
              Machine.Transition.next.injEq] at hStep
            subst hStep; exact inv
        | ret w =>
          simp only [hTerm] at hStep
          split at hStep
          · cases hStep
          · exact (finish_not_next hStep).elim
      · cases hStep

/-- Every returning transition of `Machine.stepMIR` preserves `StackInvariant` and restores
`sp = entrySP` (`stackDepth = 0`). -/
theorem stepMIR_returned_stack {f : StackMIR.Function} {entrySP frameBytes : Nat}
    {s : Machine.State} {v : Source.Value} {d : Machine.Data}
    (inv : StackInvariant entrySP frameBytes s.data)
    (hRet : Machine.stepMIR f s = .ok (.returned v d)) :
    StackInvariant entrySP frameBytes d ∧ d.sp = entrySP ∧ stackDepth d = 0 := by
  unfold Machine.stepMIR at hRet
  cases hBlk : f.blocks.find? (·.label == s.label) with
  | none => simp [hBlk] at hRet
  | some blk =>
    simp only [hBlk] at hRet
    split at hRet
    · cases hInst : blk.instructions[s.position]? with
      | none => simp [hInst] at hRet
      | some inst =>
        simp only [hInst] at hRet
        cases hEx : Machine.executeMIR f s.data inst <;>
          simp [hEx, bind, Except.bind, pure, Except.pure] at hRet
    · split at hRet
      · cases hTerm : blk.terminator with
        | jump _ => simp [hTerm, pure, Except.pure] at hRet
        | branch cond _ _ =>
          simp only [hTerm] at hRet
          cases hr : Machine.readReg s.data .word cond.index <;>
            simp [hr, bind, Except.bind, pure, Except.pure] at hRet
        | ret w =>
          simp only [hTerm] at hRet
          split at hRet
          · cases hRet
          · obtain ⟨rfl, hSp⟩ := finish_return_props hRet
            have hEntry := inv.1
            refine ⟨inv, hSp.trans hEntry, ?_⟩
            unfold stackDepth; omega
      · cases hRet

/-- Every single step of `Machine.stepAssembly` preserves `StackInvariant`. -/
theorem stepAssembly_preserves_stackInvariant {f : TypedA64.Function} {entrySP frameBytes : Nat}
    {s t : Machine.State} (inv : StackInvariant entrySP frameBytes s.data)
    (hStep : Machine.Step (Machine.stepAssembly f) s t) :
    StackInvariant entrySP frameBytes t.data := by
  unfold Machine.Step Machine.stepAssembly at hStep
  cases hBlk : f.blocks.find? (·.label == s.label) with
  | none => simp [hBlk] at hStep
  | some blk =>
    simp only [hBlk] at hStep
    cases hInst : blk.instructions[s.position]? with
    | none => simp [hInst] at hStep
    | some inst =>
      simp only [hInst] at hStep
      cases inst with
      | subSP bytes =>
        dsimp only at hStep
        cases hEn : Machine.enter s.data bytes with
        | error _ => simp [hEn, bind, Except.bind] at hStep
        | ok d' =>
          simp only [hEn, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
            Machine.Transition.next.injEq] at hStep
          subst hStep; exact enter_preserves_stackInvariant inv hEn
      | addSP bytes =>
        dsimp only at hStep
        cases hLv : Machine.leave s.data bytes with
        | error _ => simp [hLv, bind, Except.bind] at hStep
        | ok d' =>
          simp only [hLv, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
            Machine.Transition.next.injEq] at hStep
          subst hStep; exact leave_preserves_stackInvariant inv hLv
      | load width reg off =>
        dsimp only at hStep
        cases hLd : Machine.load s.data width off with
        | error _ => simp [hLd, bind, Except.bind] at hStep
        | ok val =>
          cases hWr : Machine.writeReg s.data width reg val with
          | error _ => simp [hLd, hWr, bind, Except.bind] at hStep
          | ok d' =>
            simp only [hLd, hWr, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
              Machine.Transition.next.injEq] at hStep
            subst hStep; exact writeReg_preserves_stackInvariant inv hWr
      | store width reg off =>
        dsimp only at hStep
        cases hRd : Machine.readReg s.data width reg with
        | error _ => simp [hRd, bind, Except.bind] at hStep
        | ok val =>
          cases hSt : Machine.store s.data width off val with
          | error _ => simp [hRd, hSt, bind, Except.bind] at hStep
          | ok d' =>
            simp only [hRd, hSt, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
              Machine.Transition.next.injEq] at hStep
            subst hStep; exact store_preserves_stackInvariant inv hSt
      | movz width reg chunk shift =>
        dsimp only at hStep
        cases hWr : Machine.writeReg s.data width reg (chunk.toUInt64 <<< shift.toUInt64) with
        | error _ => simp [hWr, bind, Except.bind] at hStep
        | ok d' =>
          simp only [hWr, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
            Machine.Transition.next.injEq] at hStep
          subst hStep; exact writeReg_preserves_stackInvariant inv hWr
      | movk width reg chunk shift =>
        dsimp only at hStep
        cases hRd : Machine.readReg s.data width reg with
        | error _ => simp [hRd, bind, Except.bind] at hStep
        | ok old =>
          simp only [hRd, bind, Except.bind] at hStep
          cases hWr : Machine.writeReg s.data width reg
              ((old &&& ~~~((65535 : UInt64) <<< shift.toUInt64)) |||
                (chunk.toUInt64 <<< shift.toUInt64)) with
          | error _ => simp [hWr] at hStep
          | ok d' =>
            simp only [hWr, pure, Except.pure, Except.ok.injEq,
              Machine.Transition.next.injEq] at hStep
            subst hStep; exact writeReg_preserves_stackInvariant inv hWr
      | alu width op dst lhs rhs _ =>
        dsimp only at hStep
        cases hL : Machine.readReg s.data width lhs with
        | error _ => simp [hL, bind, Except.bind] at hStep
        | ok a =>
          cases hR : Machine.readReg s.data width rhs with
          | error _ => simp [hL, hR, bind, Except.bind] at hStep
          | ok b =>
            cases hWr : Machine.writeReg s.data width dst (Machine.alu width op a b) with
            | error _ => simp [hL, hR, hWr, bind, Except.bind] at hStep
            | ok d' =>
              simp only [hL, hR, hWr, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
                Machine.Transition.next.injEq] at hStep
              subst hStep; exact writeReg_preserves_stackInvariant inv hWr
      | divide width signed dst lhs rhs =>
        dsimp only at hStep
        cases hL : Machine.readReg s.data width lhs with
        | error _ => simp [hL, bind, Except.bind] at hStep
        | ok a =>
          cases hR : Machine.readReg s.data width rhs with
          | error _ => simp [hL, hR, bind, Except.bind] at hStep
          | ok b =>
            cases hWr : Machine.writeReg s.data width dst (Machine.quotient width signed a b) with
            | error _ => simp [hL, hR, hWr, bind, Except.bind] at hStep
            | ok d' =>
              simp only [hL, hR, hWr, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
                Machine.Transition.next.injEq] at hStep
              subst hStep; exact writeReg_preserves_stackInvariant inv hWr
      | msub width dst lhs rhs addend =>
        dsimp only at hStep
        cases hL : Machine.readReg s.data width lhs with
        | error _ => simp [hL, bind, Except.bind] at hStep
        | ok a =>
          cases hR : Machine.readReg s.data width rhs with
          | error _ => simp [hL, hR, bind, Except.bind] at hStep
          | ok b =>
            cases hA : Machine.readReg s.data width addend with
            | error _ => simp [hL, hR, hA, bind, Except.bind] at hStep
            | ok c =>
              cases hWr : Machine.writeReg s.data width dst
                  (Machine.multiplySubtract width a b c) with
              | error _ => simp [hL, hR, hA, hWr, bind, Except.bind] at hStep
              | ok d' =>
                simp only [hL, hR, hA, hWr, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
                  Machine.Transition.next.injEq] at hStep
                subst hStep; exact writeReg_preserves_stackInvariant inv hWr
      | cmp width lhs rhs =>
        dsimp only at hStep
        cases hL : Machine.readReg s.data width lhs with
        | error _ => simp [hL, bind, Except.bind] at hStep
        | ok a =>
          cases hR : Machine.readReg s.data width rhs with
          | error _ => simp [hL, hR, bind, Except.bind] at hStep
          | ok b =>
            simp only [hL, hR, bind, Except.bind, pure, Except.pure, Except.ok.injEq,
              Machine.Transition.next.injEq] at hStep
            subst hStep; exact inv
      | cset reg cond =>
        dsimp only at hStep
        simp only [bind, Except.bind, pure, Except.pure] at hStep
        split at hStep
        · cases hStep
        · rename_i d' hWr
          simp only [Except.ok.injEq, Machine.Transition.next.injEq] at hStep
          subst hStep; exact writeReg_preserves_stackInvariant inv hWr
      | cbnz reg target =>
        dsimp only at hStep
        cases hRd : Machine.readReg s.data .word reg with
        | error _ => simp [hRd, bind, Except.bind] at hStep
        | ok val =>
          simp only [hRd, bind, Except.bind] at hStep
          cases hNz : (val != 0) with
          | true =>
            simp only [hNz, ↓reduceIte, pure, Except.pure, Except.ok.injEq,
              Machine.Transition.next.injEq] at hStep
            subst hStep; exact inv
          | false =>
            simp only [hNz, Bool.false_eq_true, ↓reduceIte, pure, Except.pure, Except.ok.injEq,
              Machine.Transition.next.injEq] at hStep
            subst hStep; exact inv
      | jump target =>
        dsimp only at hStep
        simp only [pure, Except.pure, Except.ok.injEq, Machine.Transition.next.injEq] at hStep
        subst hStep; exact inv
      | ret =>
        dsimp only at hStep
        cases hGuard : (f.frameBytes != 0 && s.data.active) with
        | true =>
          simp [hGuard, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at hStep
        | false =>
          simp only [hGuard, Bool.false_eq_true, ↓reduceIte] at hStep
          exact (finish_not_next hStep).elim

/-- Every returning transition of `Machine.stepAssembly` preserves `StackInvariant` and restores
`sp = entrySP` (`stackDepth = 0`). -/
theorem stepAssembly_returned_stack {f : TypedA64.Function} {entrySP frameBytes : Nat}
    {s : Machine.State} {v : Source.Value} {d : Machine.Data}
    (inv : StackInvariant entrySP frameBytes s.data)
    (hRet : Machine.stepAssembly f s = .ok (.returned v d)) :
    StackInvariant entrySP frameBytes d ∧ d.sp = entrySP ∧ stackDepth d = 0 := by
  unfold Machine.stepAssembly at hRet
  cases hBlk : f.blocks.find? (·.label == s.label) with
  | none => simp [hBlk] at hRet
  | some blk =>
    simp only [hBlk] at hRet
    cases hInst : blk.instructions[s.position]? with
    | none => simp [hInst] at hRet
    | some inst =>
      simp only [hInst] at hRet
      cases inst with
      | subSP bytes =>
        dsimp only at hRet
        cases hEn : Machine.enter s.data bytes <;> simp [hEn, bind, Except.bind, pure, Except.pure] at hRet
      | addSP bytes =>
        dsimp only at hRet
        cases hLv : Machine.leave s.data bytes <;> simp [hLv, bind, Except.bind, pure, Except.pure] at hRet
      | load width reg off =>
        dsimp only at hRet
        cases hLd : Machine.load s.data width off with
        | error _ => simp [hLd, bind, Except.bind] at hRet
        | ok val =>
          cases hWr : Machine.writeReg s.data width reg val <;>
            simp [hLd, hWr, bind, Except.bind, pure, Except.pure] at hRet
      | store width reg off =>
        dsimp only at hRet
        cases hRd : Machine.readReg s.data width reg with
        | error _ => simp [hRd, bind, Except.bind] at hRet
        | ok val =>
          cases hSt : Machine.store s.data width off val <;>
            simp [hRd, hSt, bind, Except.bind, pure, Except.pure] at hRet
      | movz width reg chunk shift =>
        dsimp only at hRet
        cases hWr : Machine.writeReg s.data width reg (chunk.toUInt64 <<< shift.toUInt64) <;>
          simp [hWr, bind, Except.bind, pure, Except.pure] at hRet
      | movk width reg chunk shift =>
        dsimp only at hRet
        cases hRd : Machine.readReg s.data width reg with
        | error _ => simp [hRd, bind, Except.bind] at hRet
        | ok old =>
          simp only [hRd, bind, Except.bind] at hRet
          cases hWr : Machine.writeReg s.data width reg
              ((old &&& ~~~((65535 : UInt64) <<< shift.toUInt64)) |||
                (chunk.toUInt64 <<< shift.toUInt64)) <;>
            simp [hWr, pure, Except.pure] at hRet
      | alu width op dst lhs rhs _ =>
        dsimp only at hRet
        cases hL : Machine.readReg s.data width lhs with
        | error _ => simp [hL, bind, Except.bind] at hRet
        | ok a =>
          cases hR : Machine.readReg s.data width rhs with
          | error _ => simp [hL, hR, bind, Except.bind] at hRet
          | ok b =>
            cases hWr : Machine.writeReg s.data width dst (Machine.alu width op a b) <;>
              simp [hL, hR, hWr, bind, Except.bind, pure, Except.pure] at hRet
      | divide width signed dst lhs rhs =>
        dsimp only at hRet
        cases hL : Machine.readReg s.data width lhs with
        | error _ => simp [hL, bind, Except.bind] at hRet
        | ok a =>
          cases hR : Machine.readReg s.data width rhs with
          | error _ => simp [hL, hR, bind, Except.bind] at hRet
          | ok b =>
            cases hWr : Machine.writeReg s.data width dst (Machine.quotient width signed a b) <;>
              simp [hL, hR, hWr, bind, Except.bind, pure, Except.pure] at hRet
      | msub width dst lhs rhs addend =>
        dsimp only at hRet
        cases hL : Machine.readReg s.data width lhs with
        | error _ => simp [hL, bind, Except.bind] at hRet
        | ok a =>
          cases hR : Machine.readReg s.data width rhs with
          | error _ => simp [hL, hR, bind, Except.bind] at hRet
          | ok b =>
            cases hA : Machine.readReg s.data width addend with
            | error _ => simp [hL, hR, hA, bind, Except.bind] at hRet
            | ok c =>
              cases hWr : Machine.writeReg s.data width dst
                  (Machine.multiplySubtract width a b c) <;>
                simp [hL, hR, hA, hWr, bind, Except.bind, pure, Except.pure] at hRet
      | cmp width lhs rhs =>
        dsimp only at hRet
        cases hL : Machine.readReg s.data width lhs with
        | error _ => simp [hL, bind, Except.bind] at hRet
        | ok a =>
          cases hR : Machine.readReg s.data width rhs <;>
            simp [hL, hR, bind, Except.bind, pure, Except.pure] at hRet
      | cset reg cond =>
        dsimp only at hRet
        simp only [bind, Except.bind, pure, Except.pure] at hRet
        split at hRet <;> cases hRet
      | cbnz reg target =>
        dsimp only at hRet
        cases hRd : Machine.readReg s.data .word reg with
        | error _ => simp [hRd, bind, Except.bind] at hRet
        | ok val =>
          simp only [hRd, bind, Except.bind] at hRet
          cases hNz : (val != 0) <;> simp [hNz, pure, Except.pure] at hRet
      | jump _ =>
        dsimp only at hRet
        simp [pure, Except.pure] at hRet
      | ret =>
        dsimp only at hRet
        cases hGuard : (f.frameBytes != 0 && s.data.active) with
        | true =>
          simp [hGuard, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at hRet
        | false =>
          simp only [hGuard, Bool.false_eq_true, ↓reduceIte] at hRet
          obtain ⟨rfl, hSp⟩ := finish_return_props hRet
          have hEntry := inv.1
          refine ⟨inv, hSp.trans hEntry, ?_⟩
          unfold stackDepth; omega

theorem stepsMIR_preserves_stackInvariant {f : StackMIR.Function} {entrySP frameBytes n : Nat}
    {s t : Machine.State} (inv : StackInvariant entrySP frameBytes s.data)
    (hSteps : Machine.Steps (Machine.stepMIR f) n s t) :
    StackInvariant entrySP frameBytes t.data := by
  induction hSteps with
  | zero _ => exact inv
  | succ hStep _ ih => exact ih (stepMIR_preserves_stackInvariant inv hStep)

theorem stepsAssembly_preserves_stackInvariant {f : TypedA64.Function} {entrySP frameBytes n : Nat}
    {s t : Machine.State} (inv : StackInvariant entrySP frameBytes s.data)
    (hSteps : Machine.Steps (Machine.stepAssembly f) n s t) :
    StackInvariant entrySP frameBytes t.data := by
  induction hSteps with
  | zero _ => exact inv
  | succ hStep _ ih => exact ih (stepAssembly_preserves_stackInvariant inv hStep)

/-! ## 5. Extracting Layout, Bounds, and Prologue Shape from `compileFunction` -/

private theorem compileFunction_stages {job : FunctionJob} {artifact : FunctionArtifact}
    (compiled : compileFunction job = .ok artifact) :
    artifact.code.input = job.code ∧
    StackMIR.lower job.code.body job.code.layout = .ok artifact.code.stackMIR ∧
    StackMIR.validate artifact.code.stackMIR = .ok () ∧
    TypedA64.select artifact.code.stackMIR = .ok artifact.code.assembly ∧
    TypedA64.validate artifact.code.assembly = .ok () := by
  unfold compileFunction compileFunctionWithWork at compiled
  cases hVal : validateJobWithWork job with
  | error _ => simp [hVal, bind, Except.bind, Except.map] at compiled
  | ok work =>
    simp only [hVal, bind, Except.bind] at compiled
    by_cases hReq : job.requested = .none
    · simp only [hReq, bne_self_eq_false, Bool.false_eq_true, ↓reduceIte] at compiled
      cases hLow : StackMIR.lower job.code.body job.code.layout with
      | error _ => simp [hLow, Except.mapError, Except.map] at compiled
      | ok mir =>
        cases hMirV : StackMIR.validate mir with
        | error _ => simp [hLow, hMirV, Except.mapError, Except.map] at compiled
        | ok _ =>
          cases hSel : TypedA64.select mir with
          | error _ => simp [hLow, hMirV, hSel, Except.mapError, Except.map] at compiled
          | ok asm =>
            cases hAsmV : TypedA64.validate asm with
            | error _ => simp [hLow, hMirV, hSel, hAsmV, Except.mapError, Except.map] at compiled
            | ok _ =>
              cases hRen : TypedA64.renderWithWork asm job.code.symbol with
              | error _ => simp [hLow, hMirV, hSel, hAsmV, hRen, Except.mapError, Except.map] at compiled
              | ok out =>
                rcases out with ⟨frag, lines⟩
                simp only [hLow, hMirV, hSel, hAsmV, hRen, Except.mapError, Except.map,
                  pure, Except.pure, Except.ok.injEq] at compiled
                cases compiled
                exact ⟨rfl, rfl, hMirV, hSel, hAsmV⟩
    · simp [hReq, throw, throwThe, MonadExceptOf.throw, Except.map] at compiled

private theorem stackMIR_lower_metadata_aux {f : Source.Function} {layout : FrameLayout}
    {mir : StackMIR.Function}
    {entryLoop : Except StackMIR.LoweringError (Array StackMIR.Instruction)}
    {blockLoop : Array StackMIR.Instruction → Except StackMIR.LoweringError (Array StackMIR.Block)}
    (h : ((do
            (validateSource f).mapError StackMIR.LoweringError.admission
            if layout != planFrame f then throw (StackMIR.LoweringError.invalid "frame layout mismatch")
            let entry ← entryLoop
            let blocks ← blockLoop entry
            pure { parameters := f.parameters, resultWidth := f.resultWidth,
                   valueWidths := f.valueWidths, layout, blocks : StackMIR.Function }) :
          Except StackMIR.LoweringError StackMIR.Function) = .ok mir) :
    layout = planFrame f ∧ mir.parameters = f.parameters ∧ mir.resultWidth = f.resultWidth ∧
    mir.valueWidths = f.valueWidths ∧ mir.layout = planFrame f := by
  cases hSrc : (validateSource f).mapError StackMIR.LoweringError.admission with
  | error _ => simp [hSrc, bind, Except.bind] at h
  | ok _ =>
    simp only [hSrc, bind, Except.bind] at h
    by_cases hLay : layout = planFrame f
    · simp only [hLay, bne_self_eq_false, Bool.false_eq_true, ↓reduceIte] at h
      cases hEnt : entryLoop with
      | error _ => rw [hEnt] at h; cases h
      | ok entry =>
        rw [hEnt] at h
        dsimp only at h
        cases hBlk : blockLoop entry with
        | error _ => rw [hBlk] at h; cases h
        | ok blocks =>
          rw [hBlk] at h
          simp only [pure, Except.pure, Except.ok.injEq] at h
          cases h
          exact ⟨hLay, rfl, rfl, rfl, rfl⟩
    · have hb : (layout != planFrame f) = true := bne_iff_ne.mpr hLay
      simp [hb, throw, throwThe, MonadExceptOf.throw] at h

private theorem stackMIR_lower_metadata {f : Source.Function} {layout : FrameLayout}
    {mir : StackMIR.Function} (h : StackMIR.lower f layout = .ok mir) :
    layout = planFrame f ∧ mir.parameters = f.parameters ∧ mir.resultWidth = f.resultWidth ∧
    mir.valueWidths = f.valueWidths ∧ mir.layout = planFrame f :=
  stackMIR_lower_metadata_aux h

private theorem typedA64_select_metadata_aux {mir : StackMIR.Function} {asm : TypedA64.Function}
    {blocksM : Except TypedA64.Error (List TypedA64.Block)}
    (h : ((do
            (StackMIR.validate mir).mapError TypedA64.Error.invalid
            let blocks ← blocksM
            pure { parameters := mir.parameters, resultWidth := mir.resultWidth,
                   frameBytes := mir.layout.frameBytes, blocks := blocks.toArray : TypedA64.Function }) :
          Except TypedA64.Error TypedA64.Function) = .ok asm) :
    asm.parameters = mir.parameters ∧ asm.resultWidth = mir.resultWidth ∧
    asm.frameBytes = mir.layout.frameBytes := by
  cases hV : (StackMIR.validate mir).mapError TypedA64.Error.invalid with
  | error _ => simp [hV, bind, Except.bind] at h
  | ok _ =>
    simp only [hV, bind, Except.bind] at h
    cases hBlk : blocksM with
    | error _ => rw [hBlk] at h; cases h
    | ok blocks =>
      rw [hBlk] at h
      simp only [pure, Except.pure, Except.ok.injEq] at h
      cases h
      exact ⟨rfl, rfl, rfl⟩

private theorem typedA64_select_metadata {mir : StackMIR.Function} {asm : TypedA64.Function}
    (h : TypedA64.select mir = .ok asm) :
    asm.parameters = mir.parameters ∧ asm.resultWidth = mir.resultWidth ∧
    asm.frameBytes = mir.layout.frameBytes :=
  typedA64_select_metadata_aux h

private theorem typedA64_validate_header_aux {asm : TypedA64.Function}
    {rest : Except TypedA64.Error Unit}
    (h : ((do
            if asm.frameBytes > 4080 || asm.frameBytes % 16 != 0 || asm.parameters.size > 8 then
              throw (TypedA64.Error.invalid "invalid assembly frame/signature")
            if (asm.blocks[0]?).map (fun b : TypedA64.Block => b.label) != some StackMIR.Label.entry then
              throw (TypedA64.Error.invalid "missing assembly entry")
            rest) : Except TypedA64.Error Unit) = .ok ()) :
    asm.frameBytes ≤ 4080 ∧ asm.frameBytes % 16 = 0 ∧ asm.parameters.size ≤ 8 ∧
    (asm.blocks[0]?).map (·.label) = some .entry := by
  cases hHdr : (asm.frameBytes > 4080 || asm.frameBytes % 16 != 0 || asm.parameters.size > 8) with
  | true => simp [hHdr, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h
  | false =>
    simp only [hHdr, Bool.false_eq_true, ↓reduceIte] at h
    cases hEnt : ((asm.blocks[0]?).map (fun b : TypedA64.Block => b.label) != some StackMIR.Label.entry) with
    | true => simp [hEnt, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h
    | false =>
      have hHdrF : ¬ (asm.frameBytes > 4080 ∨ asm.frameBytes % 16 ≠ 0 ∨ asm.parameters.size > 8) := by
        intro hOr
        have hTrue : (asm.frameBytes > 4080 || asm.frameBytes % 16 != 0 || asm.parameters.size > 8) = true := by
          rcases hOr with h1 | h2 | h3
          · simp [decide_eq_true h1]
          · simp [bne_iff_ne.mpr h2]
          · simp [decide_eq_true h3]
        rw [hTrue] at hHdr; cases hHdr
      have hEntEq : (asm.blocks[0]?).map (·.label) = some .entry := by
        cases hB : ((asm.blocks[0]?).map (·.label) == some .entry)
        · simp [bne, hB] at hEnt
        · exact eq_of_beq hB
      exact ⟨by omega, by omega, by omega, hEntEq⟩

private theorem typedA64_validate_header {asm : TypedA64.Function}
    (h : TypedA64.validate asm = .ok ()) :
    asm.frameBytes ≤ 4080 ∧ asm.frameBytes % 16 = 0 ∧ asm.parameters.size ≤ 8 ∧
    (asm.blocks[0]?).map (·.label) = some .entry :=
  typedA64_validate_header_aux h

private theorem array_find?_zero {α : Type} {xs : Array α} {p : α → Bool} {x : α}
    (h0 : xs[0]? = some x) (hp : p x = true) : xs.find? p = some x := by
  have hList : xs.toList = x :: xs.toList.tail := by
    cases hL : xs.toList with
    | nil =>
      have : xs[0]? = none := by rw [← Array.getElem?_toList, hL]; rfl
      rw [this] at h0; cases h0
    | cons a rest =>
      have : xs[0]? = some a := by rw [← Array.getElem?_toList, hL]; rfl
      rw [this] at h0; cases Option.some.inj h0; rfl
  rw [← Array.find?_toList, hList, List.find?_cons, hp]

private theorem stackMIR_validate_entry_enterFrame_aux {mir : StackMIR.Function}
    {readsFn : Array StackMIR.Instruction → Array Bool}
    {checkAccessFn : Width → StackMIR.Slot → Except String Unit}
    (h : ((do
            if mir.parameters.size > 8 || mir.blocks.isEmpty || mir.layout.frameBytes > 4080 ||
                mir.layout.frameBytes % 16 != 0 then throw "invalid MIR signature/frame"
            let n := mir.valueWidths.size
            if mir.layout.version != 1 || mir.layout.valueOffsets != (Array.range n).map (8 * ·) ||
                mir.layout.stageOffsets != (Array.range mir.layout.stageOffsets.size).map (fun i => 8 * (n + i)) ||
                mir.layout.frameBytes != ((8 * (n + mir.layout.stageOffsets.size) + 15) / 16) * 16 then
              throw "MIR frame regions overlap or differ from canonical layout"
            if (mir.blocks[0]?).map (fun b : StackMIR.Block => b.label) != some StackMIR.Label.entry then throw "entry must be first"
            let labels ← StackMIR.labelSet (mir.blocks.map (·.label)) "duplicate MIR label"
            for block in mir.blocks do
              let mut active := block.label != .entry
              let mut entered := false
              let mut left := false
              let reads := readsFn block.instructions
              let mut arguments : Array Nat := #[]
              for index in [:block.instructions.size] do
                let some inst := block.instructions[index]? | throw "missing MIR instruction"
                if left then throw "instruction after frame leave"
                match inst with
                | .enterFrame bytes =>
                  if block.label != .entry || index != 0 || entered || bytes != mir.layout.frameBytes then
                    throw "invalid frame entry"
                  active := true
                  entered := true
                | .leaveFrame bytes =>
                  if !active || block.label == .entry || bytes != mir.layout.frameBytes then throw "invalid frame leave"
                  active := false
                  left := true
                | .readArg width arg slot =>
                  if !active || block.label != .entry || mir.parameters[arg]? != some width || slot != .value arg then
                    throw "invalid incoming argument store"
                  if arguments.contains arg then throw "duplicate incoming argument"
                  arguments := arguments.push arg
                  checkAccessFn width slot
                | .load width _ slot =>
                  if !active then throw "load outside frame lifetime"
                  checkAccessFn width slot
                  if !reads[index]! then throw "stage read before same-width write"
                | .store width slot _ =>
                  if !active then throw "store outside frame lifetime"
                  checkAccessFn width slot
                  if let .stage _ := slot then
                    if !(match block.label with | .edge .. => true | _ => false) then throw "stage write outside edge"
                | _ => if !active then throw "operation outside frame lifetime"
              if block.label == .entry && (!entered || arguments.size != mir.parameters.size) then
                throw "incomplete MIR prologue"
              let targets := match block.terminator with
                | .jump target => #[target]
                | .branch _ yes no => #[yes, no]
                | .ret _ => #[]
              for target in targets do
                if target == .entry || !labels.contains target then throw "invalid MIR branch target"
              match block.terminator with
              | .ret width => if !left || active || width != mir.resultWidth then throw "invalid MIR return/frame state"
              | _ => if !active || left then throw "branch after frame teardown") : Except String Unit) = .ok ()) :
    ∃ blk, mir.blocks.find? (·.label == .entry) = some blk ∧
      blk.instructions[0]? = some (.enterFrame mir.layout.frameBytes) := by
  cases h1 : (mir.parameters.size > 8 || mir.blocks.isEmpty || mir.layout.frameBytes > 4080 ||
      mir.layout.frameBytes % 16 != 0) with
  | true => simp [h1, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h
  | false =>
    simp only [h1, Bool.false_eq_true, ↓reduceIte] at h
    cases h2 : (mir.layout.version != 1 || mir.layout.valueOffsets != (Array.range mir.valueWidths.size).map (8 * ·) ||
        mir.layout.stageOffsets != (Array.range mir.layout.stageOffsets.size).map (fun i => 8 * (mir.valueWidths.size + i)) ||
        mir.layout.frameBytes != ((8 * (mir.valueWidths.size + mir.layout.stageOffsets.size) + 15) / 16) * 16) with
    | true => simp [h2, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h
    | false =>
      simp only [h2, Bool.false_eq_true, ↓reduceIte] at h
      cases h3 : ((mir.blocks[0]?).map (fun b : StackMIR.Block => b.label) != some StackMIR.Label.entry) with
      | true => simp [h3, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h
      | false =>
        simp only [h3, Bool.false_eq_true, ↓reduceIte] at h
        have hEntry : (mir.blocks[0]?).map (·.label) = some .entry := by
          cases hB : ((mir.blocks[0]?).map (·.label) == some .entry)
          · simp [bne, hB] at h3
          · exact eq_of_beq hB
        cases hB0 : mir.blocks[0]? with
        | none => rw [hB0] at hEntry; cases hEntry
        | some blk =>
          rw [hB0] at hEntry
          simp only [Option.map_some, Option.some.injEq] at hEntry
          have hFind : mir.blocks.find? (·.label == .entry) = some blk :=
            array_find?_zero hB0 (by simp [hEntry])
          have hBlocksHead : ∃ rest, mir.blocks.toList = blk :: rest := by
            cases hL : mir.blocks.toList with
            | nil =>
              have : mir.blocks[0]? = none := by rw [← Array.getElem?_toList, hL]; rfl
              rw [this] at hB0; cases hB0
            | cons a tl =>
              have : mir.blocks[0]? = some a := by rw [← Array.getElem?_toList, hL]; rfl
              rw [this] at hB0; cases Option.some.inj hB0; exact ⟨tl, rfl⟩
          obtain ⟨restBlks, hBlksEq⟩ := hBlocksHead
          cases hLab : StackMIR.labelSet (mir.blocks.map (·.label)) "duplicate MIR label" with
          | error _ => simp [hLab, bind, Except.bind] at h
          | ok labels =>
            simp only [hLab, bind, Except.bind] at h
            rw [← Array.forIn_toList, hBlksEq, List.forIn_cons] at h
            simp only [hEntry, bne_self_eq_false, beq_self_eq_true] at h
            cases hSize : blk.instructions.size with
            | zero =>
              rw [hSize] at h
              simp [Std.Legacy.Range.forIn_eq_forIn_range', Std.Legacy.Range.size,
                List.range'_zero, List.forIn_nil, throw, throwThe, MonadExceptOf.throw,
                pure, Except.pure, bind, Except.bind] at h
            | succ m =>
              have hLt0 : 0 < blk.instructions.size := by omega
              cases hI0 : blk.instructions[0]? with
              | none =>
                have : blk.instructions[0]? = some blk.instructions[0] := Array.getElem?_eq_getElem hLt0
                rw [hI0] at this; cases this
              | some inst0 =>
                rw [hSize] at h
                simp only [Std.Legacy.Range.forIn_eq_forIn_range', Std.Legacy.Range.size,
                  Nat.sub_zero, Nat.add_one_sub_one, Nat.div_one, List.range'_succ, Nat.zero_add,
                  List.forIn_cons, hI0] at h
                cases inst0 with
                | enterFrame bytes =>
                  by_cases hEq : bytes = mir.layout.frameBytes
                  · subst hEq; exact ⟨blk, hFind, hI0⟩
                  · have hb : (bytes != mir.layout.frameBytes) = true := bne_iff_ne.mpr hEq
                    simp [hb, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h
                | leaveFrame _ | readArg _ _ _ | constant _ _ | load _ _ _ | store _ _ _
                | alu _ _ _ _ _ | compare _ _ _ _ _ | divide _ _ _ _ _ =>
                  simp [throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h

/-- From `StackMIR.validate mir = .ok ()`, block `0` is `.entry` and starts with
`.enterFrame mir.layout.frameBytes`. -/
private theorem stackMIR_validate_entry_enterFrame {mir : StackMIR.Function}
    (h : StackMIR.validate mir = .ok ()) :
    ∃ blk, mir.blocks.find? (·.label == .entry) = some blk ∧
      blk.instructions[0]? = some (.enterFrame mir.layout.frameBytes) :=
  stackMIR_validate_entry_enterFrame_aux h

private theorem typedA64_validate_entry_subSP_aux {asm : TypedA64.Function}
    {writableFn readableFn : Nat → Bool}
    {checkAccessFn : Width → Nat → Except TypedA64.Error Unit}
    (h : ((do
            if asm.frameBytes > 4080 || asm.frameBytes % 16 != 0 || asm.parameters.size > 8 then
              throw (TypedA64.Error.invalid "invalid assembly frame/signature")
            if (asm.blocks[0]?).map (fun b : TypedA64.Block => b.label) != some StackMIR.Label.entry then throw (TypedA64.Error.invalid "missing assembly entry")
            let labels ← (StackMIR.labelSet (asm.blocks.map (·.label)) "duplicate assembly label").mapError
              TypedA64.Error.invalid
            for block in asm.blocks do
              if block.instructions.isEmpty then throw (.invalid "empty assembly block")
              let mut active := block.label != .entry || asm.frameBytes == 0
              let mut left := false
              let mut flagsReady := false
              for index in [:block.instructions.size] do
                let some inst := block.instructions[index]? | throw (.invalid "missing assembly instruction")
                let last := index + 1 == block.instructions.size
                match inst with
                | .subSP bytes =>
                  if block.label != .entry || index != 0 || active || bytes == 0 || bytes != asm.frameBytes then
                    throw (.invalid "invalid assembly prologue")
                  active := true
                | .addSP bytes =>
                  if !active || block.label == .entry || left || bytes == 0 || bytes != asm.frameBytes ||
                      index + 2 != block.instructions.size then throw (.invalid "invalid assembly epilogue")
                  active := false
                  left := true
                | .load width reg offset =>
                  if !active || left || !writableFn reg then throw (.invalid "illegal load destination/frame phase")
                  checkAccessFn width offset
                | .store width reg offset =>
                  if !active || left || !readableFn reg then throw (.invalid "illegal store source/frame phase")
                  checkAccessFn width offset
                | .movz width reg chunk shift | .movk width reg chunk shift =>
                  if !active || left || !writableFn reg || chunk >= 65536 || shift % 16 != 0 || shift >= width.bits then
                    throw (.invalid "illegal constant materialization")
                | .alu _ _ dst lhs rhs _ =>
                  if !active || left || !writableFn dst || !readableFn lhs || !readableFn rhs then
                    throw (.invalid "illegal ALU operands")
                | .divide _ _ dst lhs rhs =>
                  if !active || left || !writableFn dst || !readableFn lhs || !readableFn rhs then
                    throw (.invalid "illegal division operands")
                | .msub _ dst lhs rhs addend =>
                  if !active || left || !writableFn dst || !readableFn lhs || !readableFn rhs || !readableFn addend then
                    throw (.invalid "illegal multiply-subtract operands")
                | .cmp _ lhs rhs =>
                  if !active || left || !readableFn lhs || !readableFn rhs then
                    throw (.invalid "illegal comparison operands")
                  flagsReady := true
                | .cset reg _ =>
                  if !active || left || !writableFn reg || !flagsReady then
                    throw (.invalid "cset without local flags or illegal destination")
                | .cbnz reg target =>
                  if !active || left || !readableFn reg || index + 2 != block.instructions.size ||
                      target == .entry || !labels.contains target then
                    throw (.invalid "illegal conditional branch")
                  let some (.jump _) := block.instructions[index + 1]?
                    | throw (.invalid "conditional branch must precede a jump")
                | .jump target =>
                  if !last || !active || left || target == .entry || !labels.contains target then
                    throw (.invalid "illegal jump")
                | .ret =>
                  if !last || block.label == .entry || (asm.frameBytes != 0 && (!left || active)) then
                    throw (.invalid "return without frame restoration")
                if last then
                  match inst with
                  | .jump _ | .ret => pure ()
                  | _ => throw (.invalid "assembly block has no terminal branch/return")) : Except TypedA64.Error Unit) = .ok ())
    (hNonzero : asm.frameBytes ≠ 0) :
    ∃ blk, asm.blocks.find? (·.label == .entry) = some blk ∧
      blk.instructions[0]? = some (.subSP asm.frameBytes) := by
  cases h1 : (asm.frameBytes > 4080 || asm.frameBytes % 16 != 0 || asm.parameters.size > 8) with
  | true => simp [h1, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h
  | false =>
    simp only [h1, Bool.false_eq_true, ↓reduceIte] at h
    cases h2 : ((asm.blocks[0]?).map (fun b : TypedA64.Block => b.label) != some StackMIR.Label.entry) with
    | true => simp [h2, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h
    | false =>
      simp only [h2, Bool.false_eq_true, ↓reduceIte] at h
      have hEntry : (asm.blocks[0]?).map (·.label) = some .entry := by
        cases hB : ((asm.blocks[0]?).map (·.label) == some .entry)
        · simp [bne, hB] at h2
        · exact eq_of_beq hB
      cases hB0 : asm.blocks[0]? with
      | none => rw [hB0] at hEntry; cases hEntry
      | some blk =>
        rw [hB0] at hEntry
        simp only [Option.map_some, Option.some.injEq] at hEntry
        have hFind : asm.blocks.find? (·.label == .entry) = some blk :=
          array_find?_zero hB0 (by simp [hEntry])
        have hBlocksHead : ∃ rest, asm.blocks.toList = blk :: rest := by
          cases hL : asm.blocks.toList with
          | nil =>
            have : asm.blocks[0]? = none := by rw [← Array.getElem?_toList, hL]; rfl
            rw [this] at hB0; cases hB0
          | cons a tl =>
            have : asm.blocks[0]? = some a := by rw [← Array.getElem?_toList, hL]; rfl
            rw [this] at hB0; cases Option.some.inj hB0; exact ⟨tl, rfl⟩
        obtain ⟨restBlks, hBlksEq⟩ := hBlocksHead
        cases hLab : (StackMIR.labelSet (asm.blocks.map (·.label)) "duplicate assembly label").mapError
            TypedA64.Error.invalid with
        | error _ => simp [hLab, bind, Except.bind] at h
        | ok labels =>
          simp only [hLab, bind, Except.bind] at h
          rw [← Array.forIn_toList, hBlksEq, List.forIn_cons] at h
          have hZeroFalse : (asm.frameBytes == 0) = false := beq_eq_false_iff_ne.mpr hNonzero
          simp only [hEntry, hZeroFalse, bne_self_eq_false, beq_self_eq_true, Bool.or_false] at h
          cases hEmpty : blk.instructions.isEmpty with
          | true => simp [hEmpty, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h
          | false =>
            simp only [hEmpty, Bool.false_eq_true, ↓reduceIte] at h
            cases hSize : blk.instructions.size with
            | zero => simp [Array.isEmpty, hSize] at hEmpty
            | succ m =>
              have hLt0 : 0 < blk.instructions.size := by omega
              cases hI0 : blk.instructions[0]? with
              | none =>
                have : blk.instructions[0]? = some blk.instructions[0] := Array.getElem?_eq_getElem hLt0
                rw [hI0] at this; cases this
              | some inst0 =>
                rw [hSize] at h
                simp only [Std.Legacy.Range.forIn_eq_forIn_range', Std.Legacy.Range.size,
                  Nat.sub_zero, Nat.add_one_sub_one, Nat.div_one, List.range'_succ, Nat.zero_add,
                  List.forIn_cons, hI0] at h
                cases inst0 with
                | subSP bytes =>
                  by_cases hEq : bytes = asm.frameBytes
                  · subst hEq; exact ⟨blk, hFind, hI0⟩
                  · have hb : (bytes != asm.frameBytes) = true := bne_iff_ne.mpr hEq
                    simp [hb, throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h
                | addSP _ | load _ _ _ | store _ _ _ | movz _ _ _ _ | movk _ _ _ _
                | alu _ _ _ _ _ _ | divide _ _ _ _ _ | msub _ _ _ _ _ | cmp _ _ _
                | cset _ _ | cbnz _ _ | jump _ | ret =>
                  simp [throw, throwThe, MonadExceptOf.throw, bind, Except.bind] at h

/-- From `TypedA64.validate asm = .ok ()` with `asm.frameBytes ≠ 0`, block `0` is `.entry`
and starts with `.subSP asm.frameBytes`. -/
private theorem typedA64_validate_entry_subSP {asm : TypedA64.Function}
    (h : TypedA64.validate asm = .ok ()) (hNonzero : asm.frameBytes ≠ 0) :
    ∃ blk, asm.blocks.find? (·.label == .entry) = some blk ∧
      blk.instructions[0]? = some (.subSP asm.frameBytes) :=
  typedA64_validate_entry_subSP_aux h hNonzero

/-! ## 6. Slice 0 LCB Machine-Semantics Soundness Theorems -/

/-- Exact 1-step attainment of `frameBytes` on `Machine.stepMIR` from any valid `EntryState`. -/
private theorem stepMIR_entry_attains_bound {mir : StackMIR.Function}
    {args : Array Source.Value} {s : Machine.State}
    (hVal : StackMIR.validate mir = .ok ())
    (hEntry : Machine.EntryState mir.parameters args mir.layout.frameBytes false s) :
    ∃ t, Machine.Step (Machine.stepMIR mir) s t ∧ stackDepth t.data = mir.layout.frameBytes := by
  obtain ⟨blk, hFind, hI0⟩ := stackMIR_validate_entry_enterFrame hVal
  rcases hEntry with ⟨hLbl, hPos, hSp, _, hSpace, _, _, _, hFrame, _, _, _, hAct, _, _, _⟩
  have hLenPos : 0 < blk.instructions.size := (Array.getElem?_eq_some_iff.mp hI0).1
  have hNotLt : ¬ (s.data.entrySP < mir.layout.frameBytes) := by omega
  have hEnter : Machine.enter s.data mir.layout.frameBytes =
      .ok { s.data with sp := s.data.sp - mir.layout.frameBytes, active := true } := by
    simp [Machine.enter, hAct, hSp, hFrame, hNotLt, pure, Except.pure]
  refine ⟨{ s with position := 1, data := { s.data with sp := s.data.sp - mir.layout.frameBytes, active := true } },
    ?_, ?_⟩
  · unfold Machine.Step Machine.stepMIR
    rw [hLbl, hPos, hFind]
    simp only [hLenPos, ↓reduceIte, hI0, Machine.executeMIR, hEnter, bind, Except.bind,
      pure, Except.pure]
  · unfold stackDepth
    dsimp only
    omega

/-- Exact attainment of `frameBytes` on `Machine.stepAssembly` in `≤ 1` step from any valid
`EntryState` (`0` steps when `frameBytes = 0`, `1` step when `frameBytes > 0`). -/
private theorem stepAssembly_entry_attains_bound {asm : TypedA64.Function}
    {args : Array Source.Value} {s : Machine.State}
    (hVal : TypedA64.validate asm = .ok ())
    (hEntry : Machine.EntryState asm.parameters args asm.frameBytes true s) :
    ∃ k t, Machine.Steps (Machine.stepAssembly asm) k s t ∧ k ≤ 1 ∧ stackDepth t.data = asm.frameBytes := by
  by_cases hZero : asm.frameBytes = 0
  · refine ⟨0, s, .zero s, by omega, ?_⟩
    have hSp := hEntry.2.2.1
    unfold stackDepth; omega
  · obtain ⟨blk, hFind, hI0⟩ := typedA64_validate_entry_subSP hVal hZero
    rcases hEntry with ⟨hLbl, hPos, hSp, _, hSpace, _, _, _, hFrame, _, _, _, hAct, _, _, _⟩
    have hActFalse : s.data.active = false := by
      simpa [beq_eq_false_iff_ne.mpr hZero] using hAct
    have hNotLt : ¬ (s.data.entrySP < asm.frameBytes) := by omega
    have hEnter : Machine.enter s.data asm.frameBytes =
        .ok { s.data with sp := s.data.sp - asm.frameBytes, active := true } := by
      simp [Machine.enter, hActFalse, hSp, hFrame, hNotLt, pure, Except.pure]
    let t : Machine.State :=
      { s with position := 1, data := { s.data with sp := s.data.sp - asm.frameBytes, active := true } }
    have hStep : Machine.Step (Machine.stepAssembly asm) s t := by
      unfold Machine.Step Machine.stepAssembly
      rw [hLbl, hPos, hFind]
      dsimp only
      rw [hI0]
      dsimp only
      simp only [hEnter, bind, Except.bind, pure, Except.pure, t, hLbl]
    refine ⟨1, t, .succ hStep (.zero t), Nat.le_refl 1, ?_⟩
    unfold stackDepth
    dsimp only [t]
    omega

/-- Complete soundness guarantee met by an accepted Slice 0 stack-bound certificate against
LCB's real machine semantics (`LeanCompilerBackend.Verified.Machine.stepMIR` and
`LeanCompilerBackend.Verified.Machine.stepAssembly`).

See module header for the open premises beyond LCB's abstract machine (LCB no-stuck C01
obligation, assembly-to-bytes/linking refinement, final-image decoder R-0754, and OS stack
provisioning `P_image_stack` / `P_launch`). -/
structure Slice0MachineSoundness (entry : FnId) (f : Source.Function)
    (artifact : FunctionArtifact) (maxStackBytes : Nat) (cert : StackBudgetCertificate) : Prop where
  /-- The bound equals LCB's allocated frame size, fits within `maxStackBytes`, and uses zero premises. -/
  bound_eq : cert.boundBytes = (planFrame f).frameBytes
  within_budget : cert.boundBytes ≤ maxStackBytes
  no_premises : cert.premises = []
  /-- Specification policy judgment `MaxStackBytesAccepted@1` holds for `max-stack-bytes`. -/
  policy_accepted : MaxStackBytesAccepted (maxStackBytes, [],
    stackOnlyFacts entry (analyzeSlice0 entry f))
  /-- Compiled MIR and typed AArch64 artifacts carry the exact planned frame layout,
  16-byte aligned and within LCB's frame cap. -/
  mir_layout : artifact.code.stackMIR.layout = planFrame f
  asm_frameBytes : artifact.code.assembly.frameBytes = cert.boundBytes
  frame_aligned : cert.boundBytes % 16 = 0
  frame_cap : cert.boundBytes ≤ 4080
  /-- Entry-SP non-wraparound arithmetic: any 16-byte-aligned `entrySP` satisfying
  `maxStackBytes ≤ entrySP < 2 ^ 64` passes `Machine.initial` for both `stackMIR` and `assembly`
  without unsigned underflow. This is purely arithmetic on LCB's abstract machine, not OS stack
  provisioning (which remains covered by `P_image_stack` and `P_launch`). -/
  entrySP_nonwrap :
    ∀ (args : Array Source.Value) (entrySP : Nat),
      f.parameters = args.map Source.Value.width →
      entrySP % 16 = 0 → maxStackBytes ≤ entrySP → entrySP < 2 ^ 64 →
      Machine.initial artifact.code.stackMIR.parameters args
          artifact.code.stackMIR.layout.frameBytes entrySP =
        .ok (Machine.initialState args cert.boundBytes entrySP) ∧
      Machine.initial artifact.code.assembly.parameters args
          artifact.code.assembly.frameBytes entrySP =
        .ok (Machine.initialState args cert.boundBytes entrySP) ∧
      Machine.EntryState artifact.code.stackMIR.parameters args
          artifact.code.stackMIR.layout.frameBytes false
          (Machine.initialState args cert.boundBytes entrySP) ∧
      Machine.EntryState artifact.code.assembly.parameters args
          artifact.code.assembly.frameBytes true
          (Machine.assemblyEntry (Machine.initialState args cert.boundBytes entrySP))
  /-- Dynamic MIR soundness along non-stuck `Machine.Steps`: every reachable MIR state stays within
  `cert.boundBytes` and `maxStackBytes`, every memory access stays in
  `[entrySP - cert.boundBytes, entrySP)`, and every return restores `sp = entrySP`. -/
  mir_sound :
    ∀ (args : Array Source.Value) (s t : Machine.State) (n : Nat),
      Machine.EntryState artifact.code.stackMIR.parameters args
        artifact.code.stackMIR.layout.frameBytes false s →
      Machine.Steps (Machine.stepMIR artifact.code.stackMIR) n s t →
      stackDepth t.data ≤ cert.boundBytes ∧
      stackDepth t.data ≤ maxStackBytes ∧
      t.data.entrySP = s.data.entrySP ∧
      s.data.entrySP - cert.boundBytes ≤ t.data.sp ∧ t.data.sp ≤ s.data.entrySP ∧
      (∀ width offset idx, Machine.address t.data width offset = .ok idx →
        AccessWithinBound s.data.entrySP cert.boundBytes t.data width offset) ∧
      (∀ v d, Machine.stepMIR artifact.code.stackMIR t = .ok (.returned v d) →
        d.sp = s.data.entrySP ∧ stackDepth d = 0)
  /-- Dynamic typed-AArch64 assembly soundness: identical guarantee on `Machine.stepAssembly`. -/
  asm_sound :
    ∀ (args : Array Source.Value) (s t : Machine.State) (n : Nat),
      Machine.EntryState artifact.code.assembly.parameters args
        artifact.code.assembly.frameBytes true s →
      Machine.Steps (Machine.stepAssembly artifact.code.assembly) n s t →
      stackDepth t.data ≤ cert.boundBytes ∧
      stackDepth t.data ≤ maxStackBytes ∧
      t.data.entrySP = s.data.entrySP ∧
      s.data.entrySP - cert.boundBytes ≤ t.data.sp ∧ t.data.sp ≤ s.data.entrySP ∧
      (∀ width offset idx, Machine.address t.data width offset = .ok idx →
        AccessWithinBound s.data.entrySP cert.boundBytes t.data width offset) ∧
      (∀ v d, Machine.stepAssembly artifact.code.assembly t = .ok (.returned v d) →
        d.sp = s.data.entrySP ∧ stackDepth d = 0)
  /-- Exactness (tightness): `cert.boundBytes` is actually reached in 1 MIR step and `≤ 1`
  assembly step from every valid entry state. -/
  mir_exact :
    ∀ (args : Array Source.Value) (s : Machine.State),
      Machine.EntryState artifact.code.stackMIR.parameters args
        artifact.code.stackMIR.layout.frameBytes false s →
      ∃ t, Machine.Step (Machine.stepMIR artifact.code.stackMIR) s t ∧
        stackDepth t.data = cert.boundBytes
  asm_exact :
    ∀ (args : Array Source.Value) (s : Machine.State),
      Machine.EntryState artifact.code.assembly.parameters args
        artifact.code.assembly.frameBytes true s →
      ∃ k t, Machine.Steps (Machine.stepAssembly artifact.code.assembly) k s t ∧
        k ≤ 1 ∧ stackDepth t.data = cert.boundBytes

/-- **Slice 0 Stack-Bound Soundness Theorem against LCB Machine Semantics.**
Whenever LCB compiles `lcbFunctionJob f` to `artifact` and `checkSlice0Budget` accepts
at `maxStackBytes`, `artifact.code.stackMIR` and `artifact.code.assembly` meet every dynamic,
arithmetic non-wraparound, containment, restoration, policy (`MaxStackBytesAccepted@1`), and
exactness guarantee in `Slice0MachineSoundness`. -/
theorem slice0_sound_lcb_machine {entry : FnId} {f : Source.Function}
    {artifact : FunctionArtifact} {maxStackBytes : Nat} {cert : StackBudgetCertificate}
    (compiled : compileFunction (lcbFunctionJob f) = .ok artifact)
    (accepted : checkSlice0Budget entry f maxStackBytes = .ok cert) :
    Slice0MachineSoundness entry f artifact maxStackBytes cert := by
  obtain ⟨report, hAn, hCertEq, hLe, _, hPolicy⟩ := checkAnalysisBudget_ok accepted
  rw [show analyzeWithSource lcbPlanFrameSource (slice0Skeleton entry f) entry =
    .ok ⟨entry, (planFrame f).frameBytes, []⟩ from analyzeSlice0_eq entry f] at hAn
  cases Except.ok.inj hAn
  subst hCertEq
  obtain ⟨_, hLow, hMirV, hSel, hAsmV⟩ := compileFunction_stages compiled
  obtain ⟨_, hMirParams, _, _, hMirLayout⟩ := stackMIR_lower_metadata hLow
  dsimp only [lcbFunctionJob] at hMirParams hMirLayout
  obtain ⟨hAsmParams, _, hAsmFrame⟩ := typedA64_select_metadata hSel
  obtain ⟨hCap, hAlign, hArity, _⟩ := typedA64_validate_header hAsmV
  have hAsmFrameEq : artifact.code.assembly.frameBytes = (planFrame f).frameBytes := by
    rw [hAsmFrame, hMirLayout]
  have hParamsEq : artifact.code.assembly.parameters = f.parameters := hAsmParams.trans hMirParams
  have hFArity : f.parameters.size ≤ 8 := hParamsEq ▸ hArity
  have hFCap : (planFrame f).frameBytes ≤ 4080 := hAsmFrameEq ▸ hCap
  have hFAlign : (planFrame f).frameBytes % 16 = 0 := hAsmFrameEq ▸ hAlign
  refine
    { bound_eq := rfl
      within_budget := hLe
      no_premises := rfl
      policy_accepted := hPolicy
      mir_layout := hMirLayout
      asm_frameBytes := hAsmFrameEq
      frame_aligned := hFAlign
      frame_cap := hFCap
      entrySP_nonwrap := ?_
      mir_sound := ?_
      asm_sound := ?_
      mir_exact := ?_
      asm_exact := ?_ }
  · intro args entrySP hSig hSpAlign hSpace hNowrap
    have hInit := Machine.initial_complete f.parameters args (planFrame f).frameBytes entrySP
      hSig hFArity hSpAlign (Nat.le_trans hLe hSpace) hNowrap hFCap hFAlign
    have hEnt := Machine.initialState_entry f.parameters args (planFrame f).frameBytes entrySP
      hSig hFArity hSpAlign (Nat.le_trans hLe hSpace) hNowrap hFCap hFAlign
    have hAsmEnt := Machine.assemblyEntry_sound f.parameters args (planFrame f).frameBytes _ hEnt
    rw [hMirParams, hMirLayout, hParamsEq, hAsmFrameEq]
    exact ⟨hInit, hInit, hEnt, hAsmEnt⟩
  · intro args s t n hEnt hSteps
    have hInv0 := (entryState_stackInvariant hEnt).1
    have hInv := stepsMIR_preserves_stackInvariant hInv0 hSteps
    have hInv' : StackInvariant s.data.entrySP (planFrame f).frameBytes t.data := by
      simpa [hMirLayout] using hInv
    obtain ⟨hDepthLe, hSpLo, hSpHi⟩ := hInv'.depth_le
    exact ⟨hDepthLe, Nat.le_trans hDepthLe hLe, hInv'.1, hSpLo, hSpHi,
      fun w off idx hA => hInv'.address_within (Nat.le_refl _) hA,
      fun v d hRet =>
        let ⟨_, hSpR, hDR⟩ := stepMIR_returned_stack hInv' hRet
        ⟨hSpR, hDR⟩⟩
  · intro args s t n hEnt hSteps
    have hInv0 := (entryState_stackInvariant hEnt).1
    have hInv := stepsAssembly_preserves_stackInvariant hInv0 hSteps
    have hInv' : StackInvariant s.data.entrySP (planFrame f).frameBytes t.data := by
      simpa [hAsmFrameEq] using hInv
    obtain ⟨hDepthLe, hSpLo, hSpHi⟩ := hInv'.depth_le
    exact ⟨hDepthLe, Nat.le_trans hDepthLe hLe, hInv'.1, hSpLo, hSpHi,
      fun w off idx hA => hInv'.address_within (Nat.le_refl _) hA,
      fun v d hRet =>
        let ⟨_, hSpR, hDR⟩ := stepAssembly_returned_stack hInv' hRet
        ⟨hSpR, hDR⟩⟩
  · intro args s hEnt
    simpa [hMirLayout] using stepMIR_entry_attains_bound hMirV hEnt
  · intro args s hEnt
    simpa [hAsmFrameEq] using stepAssembly_entry_attains_bound hAsmV hEnt

/-- Registered `LCBInput` corollary of `slice0_sound_lcb_machine`. -/
theorem lcbInput_sound_lcb_machine {profile : Profile} {entry : FnId}
    {output : LCBInput profile} {artifact : FunctionArtifact}
    {maxStackBytes : Nat} {cert : StackBudgetCertificate}
    (compiled : compileFunction (lcbFunctionJob output.body) = .ok artifact)
    (accepted : checkLCBInputBudget entry output maxStackBytes = .ok cert) :
    Slice0MachineSoundness entry output.body artifact maxStackBytes cert :=
  slice0_sound_lcb_machine compiled accepted

/-- **Slice 0 Refusal Soundness and Machine-Level Violation Witness.**
Every Slice 0 budget refusal cites `MaxStackBytesAccepted@1`, reports the exact `planFrame` bound
exceeding `maxStackBytes`, refutes `MaxStackBytesAccepted`, and (for any compiled artifact)
witnesses a 1-step `stepMIR` and `stepAssembly` transition whose live stack depth strictly exceeds
`maxStackBytes`. -/
theorem slice0_refusal_sound {entry : FnId} {f : Source.Function} {maxStackBytes : Nat}
    {refusal : StackBudgetRefusal}
    (refused : checkSlice0Budget entry f maxStackBytes = .error refusal) :
    maxStackBytes < (planFrame f).frameBytes ∧
    refusal.boundBytes = some (planFrame f).frameBytes ∧
    refusal.analysisError = none ∧
    refusal.ruleId = maxStackBytesPolicyRule ∧
    validateRule refusal.ruleId = some registeredStackPolicyRule ∧
    ¬ MaxStackBytesAccepted (maxStackBytes, [],
      stackOnlyFacts entry (analyzeSlice0 entry f)) ∧
    (∀ artifact, compileFunction (lcbFunctionJob f) = .ok artifact →
      (∀ args s, Machine.EntryState artifact.code.stackMIR.parameters args
          artifact.code.stackMIR.layout.frameBytes false s →
        ∃ t, Machine.Step (Machine.stepMIR artifact.code.stackMIR) s t ∧
          maxStackBytes < stackDepth t.data) ∧
      (∀ args s, Machine.EntryState artifact.code.assembly.parameters args
          artifact.code.assembly.frameBytes true s →
        ∃ t, Machine.Step (Machine.stepAssembly artifact.code.assembly) s t ∧
          maxStackBytes < stackDepth t.data)) := by
  have hNotAcc : ¬ MaxStackBytesAccepted (maxStackBytes, [],
      stackOnlyFacts entry (analyzeSlice0 entry f)) := by
    intro hAcc
    have hOk := (checkAnalysisBudget_isOk_iff entry maxStackBytes [] (analyzeSlice0 entry f)).mpr hAcc
    change (checkSlice0Budget entry f maxStackBytes).isOk = true at hOk
    simp [refused, Except.isOk, Except.toBool] at hOk
  have hGt : maxStackBytes < (planFrame f).frameBytes := by
    by_cases hLe : (planFrame f).frameBytes ≤ maxStackBytes
    · exfalso
      apply hNotAcc
      rw [analyzeSlice0_eq]
      change (decide ((planFrame f).frameBytes ≤ maxStackBytes) && true) = true
      simp [hLe]
    · omega
  have hRaw := refused
  unfold checkSlice0Budget checkBudgetWithSource checkAnalysisBudget at hRaw
  rw [show analyzeWithSource lcbPlanFrameSource (slice0Skeleton entry f) entry =
    .ok ⟨entry, (planFrame f).frameBytes, []⟩ from analyzeSlice0_eq entry f] at hRaw
  cases hChk : ConcreteSpec.Project.checkClause ⟨.maxStackBytes maxStackBytes, []⟩
      (stackOnlyFacts entry (.ok ⟨entry, (planFrame f).frameBytes, []⟩)) with
  | ok u =>
    cases u
    have hAcc := (ConcreteSpec.Project.checkClause_maxStackBytes_correct maxStackBytes []
        (stackOnlyFacts entry (.ok ⟨entry, (planFrame f).frameBytes, []⟩))).mp
      (by simp [hChk, Except.isOk, Except.toBool])
    exact (hNotAcc (by simpa [analyzeSlice0_eq] using hAcc)).elim
  | error polRef =>
    simp only [hChk, Except.error.injEq] at hRaw
    subst hRaw
    refine ⟨hGt, rfl, rfl, rfl, validateRule_stackPolicyRule, hNotAcc, ?_⟩
    intro artifact compiled
    obtain ⟨_, hLow, hMirV, hSel, hAsmV⟩ := compileFunction_stages compiled
    obtain ⟨_, _, _, _, hMirLayout⟩ := stackMIR_lower_metadata hLow
    dsimp only [lcbFunctionJob] at hMirLayout
    obtain ⟨_, _, hAsmFrame⟩ := typedA64_select_metadata hSel
    have hAsmFrameEq : artifact.code.assembly.frameBytes = (planFrame f).frameBytes := by
      rw [hAsmFrame, hMirLayout]
    have hNonzero : artifact.code.assembly.frameBytes ≠ 0 := by omega
    refine ⟨?_, ?_⟩
    · intro args s hEnt
      obtain ⟨t, hStep, hDepth⟩ := stepMIR_entry_attains_bound hMirV hEnt
      exact ⟨t, hStep, by rw [hDepth, hMirLayout]; exact hGt⟩
    · intro args s hEnt
      obtain ⟨blk, hFind, hI0⟩ := typedA64_validate_entry_subSP hAsmV hNonzero
      rcases hEnt with ⟨hLbl, hPos, hSp, _, hSpace, _, _, _, hFrame, _, _, _, hAct, _, _, _⟩
      have hActFalse : s.data.active = false := by
        simpa [beq_eq_false_iff_ne.mpr hNonzero] using hAct
      have hNotLt : ¬ (s.data.entrySP < artifact.code.assembly.frameBytes) := by omega
      have hEnter : Machine.enter s.data artifact.code.assembly.frameBytes =
          .ok { s.data with sp := s.data.sp - artifact.code.assembly.frameBytes, active := true } := by
        simp [Machine.enter, hActFalse, hSp, hFrame, hNotLt, pure, Except.pure]
      let t : Machine.State :=
        { s with position := 1,
                 data := { s.data with sp := s.data.sp - artifact.code.assembly.frameBytes, active := true } }
      have hStep : Machine.Step (Machine.stepAssembly artifact.code.assembly) s t := by
        unfold Machine.Step Machine.stepAssembly
        rw [hLbl, hPos, hFind]
        dsimp only
        rw [hI0]
        dsimp only
        simp only [hEnter, bind, Except.bind, pure, Except.pure, t, hLbl]
      refine ⟨t, hStep, ?_⟩
      unfold stackDepth
      dsimp only [t]
      omega

/-- Driver enforcement soundness: accepting `enforceLCBInputBudget` yields the full
`Slice0MachineSoundness` guarantee on any compiled LCB artifact. -/
theorem enforceLCBInputBudget_ok {profile : Profile} {output : LCBInput profile}
    {maxStackBytes : Nat} {cert : StackBudgetCertificate}
    (h : enforceLCBInputBudget output maxStackBytes = .ok cert) :
    checkLCBInputBudget slice0EntryId output maxStackBytes = .ok cert := by
  unfold enforceLCBInputBudget at h
  cases hChk : checkLCBInputBudget slice0EntryId output maxStackBytes with
  | error e => rw [hChk] at h; cases h
  | ok c =>
    rw [hChk] at h
    cases Except.ok.inj h
    rfl

/-- Driver enforcement refusal soundness: every `enforceLCBInputBudget` refusal has exit code `1`,
code `"POLICY"`, cites `ConcreteSpec.Project.MaxStackBytesAccepted@1`, and witnesses
`maxStackBytes < (planFrame output.body).frameBytes`. -/
theorem enforceLCBInputBudget_refusal {profile : Profile} {output : LCBInput profile}
    {maxStackBytes : Nat} {r : Concrete.Refusal}
    (h : enforceLCBInputBudget output maxStackBytes = .error r) :
    r.exitCode = 1 ∧
    r.code = "POLICY" ∧
    (r.diagnosticAt maxStackBytesPolicyRule).isSome = true ∧
    maxStackBytes < (planFrame output.body).frameBytes ∧
    ¬ MaxStackBytesAccepted (maxStackBytes, [],
      stackOnlyFacts slice0EntryId (analyzeSlice0 slice0EntryId output.body)) := by
  unfold enforceLCBInputBudget at h
  cases hChk : checkLCBInputBudget slice0EntryId output maxStackBytes with
  | ok c => rw [hChk] at h; cases h
  | error ref =>
    rw [hChk] at h
    cases Except.error.inj h
    obtain ⟨hLt, _, _, _, _, hNotAcc, _⟩ := slice0_refusal_sound hChk
    refine ⟨rfl, rfl, ?_, hLt, hNotAcc⟩
    exact (Concrete.Refusal.stackBudget_diagnosticAt_iff ..).mpr rfl

end Concrete.Backend.StackBound

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realize equation lemmas of exported definitions here so all importers share one realization.
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.stackDepth.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.AccessWithinBound.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.StackInvariant.eq_1
