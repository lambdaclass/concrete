import Concrete.NativeImage.Arm64Check
import ConcreteChecks.NativeImage.RunControls

/-!
# The final-image checker on the compiler's aarch64-linux images (R-0754, milestone 2)

For each committed aarch64-linux image (`tests/golden/native_image/aarch64-linux/`, whole, as
`LEBytes`; the census checks them equal to the compiler's fresh output), the kernel evaluates:

- `certify` on the image's bytes, its expected observation and its ending gives exactly the pinned
  certificate (`*_certified`): the certificate is the producer's output, not written by hand. The
  pinned literal is what `check` reads; passing `certify`'s unevaluated result instead makes the
  kernel recompute its fields at every lookup;
- `check` accepts the image with that certificate (`*_checked`), under all three arm64 profiles.

`Arm64Check.check_sound` then gives, for each image, profile, admissible launch meeting the
provisioning premise (`LinuxEntry.StackProvision`) and choice of vDSO bytes,
`Arm64Refine.RunsRefine` with the expected
observation (`*_runs`): `answer` (LCB and LLVM; the checked-success image) exits 42 with both
streams empty; `trap` (LCB and LLVM; the unchecked-trap image) writes `RunControls.trapLine` to
stderr and exits 134. The observations are those `RunControls` and the Nix package check require.
The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.

**Non-vacuity** (`*_inhabited`): under each of the three profiles the fixture launch (`launchFor`:
`LaunchWitness.armLaunch` with the default 8 MiB stack rlimit) is admissible for the parsed headers
and meets the provisioning premise, and an execution under the launch premise from its entry state
stops in the expected observation.

**The provisioning premise is needed** (`starved_launch`, `starved_faults`): an admissible launch
of the `answer` LCB image with a 4 KiB stack rlimit, whose stack mapping starts at the stack
pointer, fails the premise, and an execution from it faults at the first store below the stack
pointer.

**Negative controls**, each changing one thing in an accepted pair, so that restoring it gives a
pair the kernel shows accepted:
- `altered_instruction_refused`: the `trap` LLVM image with the `b #4` at `0x2102ac` replaced by a
  `nop`, with the original certificate; with `certify`'s certificate for it, it is accepted
  (`nop_checked`);
- `planted_svc_refused`, `planted_svc_listed_refused`: `svc #0` there instead, with `certify`'s
  certificate for that image (ending `.stop`, the ending its run reaches) and with the `nop`
  certificate listing `svc`;
- `runtime_udf_altered_refused`, `runtime_altered_refused`: `_exit`'s `udf #0` or its
  `movz x8, #94` changed (`RunControls.trapPatched`), with the original certificate;
- the same on the `answer` LCB image, whose `b #4` is at `0x21015c`: `lcb_planted_svc_refused` beside
  the accepted `nop` there (`lcbNop_checked`); `lcb_runtime_altered_refused`: `_exit`'s `udf #0` or its
  `movz x8, #94` changed. The run ends at `_start`'s own exit and never reaches `_exit`, so the changed
  images determine the original certificate (`lcb_runtime_altered_derived`) and only the check of the
  entry object's words refuses them;
- `other_program_refused`: the `answer` LLVM certificate with the `trap` program's observation;
- `wrong_ending_refused`, `unused_row_refused`, `conflicting_row_refused`, `missing_row_refused`,
  `window_refused`, `short_bound_refused`: the certificate's ending, rows, window or bound changed.

**The launch premise is needed** (`readiness_needed`): without it, an execution of the `trap` LLVM
image from the fixture launch is killed by `SIGPIPE` before its line reaches stderr
(`RunControls.trap_sigpipe_possible`), a stopped state that is not `Arm64Refine.ReadyEnd`; so the
ready half of `RunsRefine` holds only of executions under the premise, and a model that drops the
premise cannot prove it.
-/

namespace ConcreteChecks.NativeImage.CheckWitnesses

open Arm64
open Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.LinuxEntry
open Concrete.NativeImage.Arm64Svc Concrete.NativeImage.Arm64Run Concrete.NativeImage.Arm64Refine
open Concrete.NativeImage.Arm64Launch Concrete.NativeImage.Arm64Check
open ConcreteChecks.NativeImage.Fixtures ConcreteChecks.NativeImage.EntryControls
open ConcreteChecks.NativeImage.RunControls (trapLine trapPatched exitMovzOffset)
open Concrete.NativeImage.LaunchWitness (armLaunch launchFor provisioned vdso0)

/-- The expected observations. -/
def answerObs : Expected := ⟨42, []⟩
def trapObs : Expected := ⟨134, trapLine⟩

/-- The window and fuel `certify` follows the reference run with. -/
def probe : Nat := 4096
def certFuel : Nat := 2000

/-! ## The pinned certificates (the output of `certify`) -/

def answerLcbCode : List (Nat × Form) := [
    (2163472, Form.bl 0xffffffffffffff80#64),
    (2163344, Form.spSub 0x020#12 false),
    (2163348, Form.str (MemWidth.X64) (GReg.gpr 0x1e#5) (Base.sp) 0x0000000000000018#64),
    (2163352, Form.bl 0xfffffffffffffec0#64),
    (2163032, Form.spSub 0x020#12 false),
    (2163036, Form.b 0x0000000000000004#64),
    (2163040, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x09#5) 0x0014#16 0),
    (2163044, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0016#16 0),
    (2163048, Form.addSubShift (RegWidth.W32) (AddSubOp.ADD) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163052, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000000#64),
    (2163056, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000000#64),
    (2163060, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0000#16 0),
    (2163064, Form.addSubShift (RegWidth.W32) (AddSubOp.SUB) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163068, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000008#64),
    (2163072, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000008#64),
    (2163076, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x00ff#16 0),
    (2163080, Form.logicalShift (RegWidth.W32) (LogicalOp.AND) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163084, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000010#64),
    (2163088, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000010#64),
    (2163092, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0000#16 0),
    (2163096, Form.addSubShift (RegWidth.W32) (AddSubOp.ADD) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163100, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000018#64),
    (2163104, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x00#5) (Base.sp) 0x0000000000000018#64),
    (2163108, Form.spAdd 0x020#12 false),
    (2163112, Form.ret (GReg.gpr 0x1e#5)),
    (2163356, Form.logicalShift (RegWidth.W32) (LogicalOp.ORR) (GReg.gpr 0x09#5) (GReg.xzr) (GReg.gpr 0x00#5) (ShiftType.LSL) 0),
    (2163360, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000000#64),
    (2163364, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000000#64),
    (2163368, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0100#16 0),
    (2163372, Form.addSubShift (RegWidth.W32) (AddSubOp.SUBS) (GReg.xzr) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163376, Form.condSelect (RegWidth.W32) (CondSelectOp.CSINC) (GReg.gpr 0x09#5) (GReg.xzr) (GReg.xzr) (CondCode.CS)),
    (2163380, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000008#64),
    (2163384, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000008#64),
    (2163388, Form.cbz (RegWidth.W32) false (GReg.gpr 0x09#5) 0x0000000000000008#64),
    (2163392, Form.b 0x0000000000000008#64),
    (2163400, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x00#5) (Base.sp) 0x0000000000000000#64),
    (2163404, Form.ldr (RegWidth.W64) (MemWidth.X64) false (GReg.gpr 0x1e#5) (Base.sp) 0x0000000000000018#64),
    (2163408, Form.spAdd 0x020#12 false),
    (2163412, Form.ret (GReg.gpr 0x1e#5)),
    (2163476, Form.moveWide (RegWidth.W64) (MoveWideOp.MOVZ) (GReg.gpr 0x08#5) 0x005e#16 0),
    (2163480, Form.svc)]

def answerLlvmCode : List (Nat × Form) := [
    (2163312, Form.bl 0xffffffffffffffbc#64),
    (2163244, Form.spSub 0x020#12 false),
    (2163248, Form.str (MemWidth.X64) (GReg.gpr 0x1e#5) (Base.sp) 0x0000000000000010#64),
    (2163252, Form.bl 0xffffffffffffff74#64),
    (2163112, Form.b 0x0000000000000004#64),
    (2163116, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x00#5) 0x002a#16 0),
    (2163120, Form.ret (GReg.gpr 0x1e#5)),
    (2163256, Form.str (MemWidth.W32) (GReg.gpr 0x00#5) (Base.sp) 0x000000000000000c#64),
    (2163260, Form.addSubImm (RegWidth.W32) (AddSubOp.SUBS) (GReg.gpr 0x08#5) (GReg.gpr 0x00#5) 0x100#12 false),
    (2163264, Form.bCond (CondCode.CS) 0x0000000000000018#64),
    (2163268, Form.b 0x0000000000000004#64),
    (2163272, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x00#5) (Base.sp) 0x000000000000000c#64),
    (2163276, Form.ldr (RegWidth.W64) (MemWidth.X64) false (GReg.gpr 0x1e#5) (Base.sp) 0x0000000000000010#64),
    (2163280, Form.spAdd 0x020#12 false),
    (2163284, Form.ret (GReg.gpr 0x1e#5)),
    (2163316, Form.moveWide (RegWidth.W64) (MoveWideOp.MOVZ) (GReg.gpr 0x08#5) 0x005e#16 0),
    (2163320, Form.svc)]

def trapLcbCode : List (Nat × Form) := [
    (2164448, Form.bl 0xfffffffffffffe50#64),
    (2164016, Form.spSub 0x040#12 false),
    (2164020, Form.str (MemWidth.X64) (GReg.gpr 0x1e#5) (Base.sp) 0x0000000000000038#64),
    (2164024, Form.bl 0xfffffffffffffc20#64),
    (2163032, Form.spSub 0x150#12 false),
    (2163036, Form.b 0x0000000000000004#64),
    (2163040, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x09#5) 0x0064#16 0),
    (2163044, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0032#16 0),
    (2163048, Form.addSubShift (RegWidth.W32) (AddSubOp.ADD) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163052, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000000#64),
    (2163056, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000000#64),
    (2163060, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0000#16 0),
    (2163064, Form.addSubShift (RegWidth.W32) (AddSubOp.SUB) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163068, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000008#64),
    (2163072, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000008#64),
    (2163076, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x00ff#16 0),
    (2163080, Form.logicalShift (RegWidth.W32) (LogicalOp.AND) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163084, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000010#64),
    (2163088, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000010#64),
    (2163092, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0000#16 0),
    (2163096, Form.addSubShift (RegWidth.W32) (AddSubOp.ADD) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163100, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000018#64),
    (2163104, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000008#64),
    (2163108, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0100#16 0),
    (2163112, Form.addSubShift (RegWidth.W32) (AddSubOp.SUBS) (GReg.xzr) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163116, Form.condSelect (RegWidth.W32) (CondSelectOp.CSINC) (GReg.gpr 0x09#5) (GReg.xzr) (GReg.xzr) (CondCode.CS)),
    (2163120, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000020#64),
    (2163124, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000020#64),
    (2163128, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0000#16 0),
    (2163132, Form.addSubShift (RegWidth.W32) (AddSubOp.SUBS) (GReg.xzr) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163136, Form.condSelect (RegWidth.W32) (CondSelectOp.CSINC) (GReg.gpr 0x09#5) (GReg.xzr) (GReg.xzr) (CondCode.NE)),
    (2163140, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000028#64),
    (2163144, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000028#64),
    (2163148, Form.cbz (RegWidth.W32) false (GReg.gpr 0x09#5) 0x0000000000000008#64),
    (2163156, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000018#64),
    (2163160, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000128#64),
    (2163164, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000128#64),
    (2163168, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000030#64),
    (2163172, Form.b 0x0000000000000010#64),
    (2163188, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000030#64),
    (2163192, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x006a#16 0),
    (2163196, Form.addSubShift (RegWidth.W32) (AddSubOp.ADD) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163200, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000038#64),
    (2163204, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000038#64),
    (2163208, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0000#16 0),
    (2163212, Form.addSubShift (RegWidth.W32) (AddSubOp.SUB) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163216, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000040#64),
    (2163220, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000040#64),
    (2163224, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x00ff#16 0),
    (2163228, Form.logicalShift (RegWidth.W32) (LogicalOp.AND) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163232, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000048#64),
    (2163236, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000048#64),
    (2163240, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0000#16 0),
    (2163244, Form.addSubShift (RegWidth.W32) (AddSubOp.ADD) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163248, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000050#64),
    (2163252, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000040#64),
    (2163256, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0100#16 0),
    (2163260, Form.addSubShift (RegWidth.W32) (AddSubOp.SUBS) (GReg.xzr) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163264, Form.condSelect (RegWidth.W32) (CondSelectOp.CSINC) (GReg.gpr 0x09#5) (GReg.xzr) (GReg.xzr) (CondCode.CS)),
    (2163268, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000058#64),
    (2163272, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000058#64),
    (2163276, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0000#16 0),
    (2163280, Form.addSubShift (RegWidth.W32) (AddSubOp.SUBS) (GReg.xzr) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2163284, Form.condSelect (RegWidth.W32) (CondSelectOp.CSINC) (GReg.gpr 0x09#5) (GReg.xzr) (GReg.xzr) (CondCode.NE)),
    (2163288, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000060#64),
    (2163292, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000060#64),
    (2163296, Form.cbz (RegWidth.W32) false (GReg.gpr 0x09#5) 0x0000000000000008#64),
    (2163300, Form.b 0x0000000000000038#64),
    (2163356, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x00#5) 0x0101#16 0),
    (2163360, Form.spAdd 0x150#12 false),
    (2163364, Form.ret (GReg.gpr 0x1e#5)),
    (2164028, Form.logicalShift (RegWidth.W32) (LogicalOp.ORR) (GReg.gpr 0x09#5) (GReg.xzr) (GReg.gpr 0x00#5) (ShiftType.LSL) 0),
    (2164032, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000000#64),
    (2164036, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000000#64),
    (2164040, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0100#16 0),
    (2164044, Form.addSubShift (RegWidth.W32) (AddSubOp.SUBS) (GReg.xzr) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2164048, Form.condSelect (RegWidth.W32) (CondSelectOp.CSINC) (GReg.gpr 0x09#5) (GReg.xzr) (GReg.xzr) (CondCode.CS)),
    (2164052, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000008#64),
    (2164056, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000008#64),
    (2164060, Form.cbz (RegWidth.W32) false (GReg.gpr 0x09#5) 0x0000000000000008#64),
    (2164068, Form.b 0x0000000000000014#64),
    (2164088, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000000#64),
    (2164092, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0100#16 0),
    (2164096, Form.addSubShift (RegWidth.W32) (AddSubOp.SUB) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2164100, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000010#64),
    (2164104, Form.b 0x0000000000000004#64),
    (2164108, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000010#64),
    (2164112, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0000#16 0),
    (2164116, Form.addSubShift (RegWidth.W32) (AddSubOp.SUBS) (GReg.xzr) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2164120, Form.condSelect (RegWidth.W32) (CondSelectOp.CSINC) (GReg.gpr 0x09#5) (GReg.xzr) (GReg.xzr) (CondCode.NE)),
    (2164124, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000018#64),
    (2164128, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000018#64),
    (2164132, Form.cbz (RegWidth.W32) false (GReg.gpr 0x09#5) 0x0000000000000008#64),
    (2164140, Form.b 0x000000000000002c#64),
    (2164184, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000010#64),
    (2164188, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x0a#5) 0x0001#16 0),
    (2164192, Form.addSubShift (RegWidth.W32) (AddSubOp.SUBS) (GReg.xzr) (GReg.gpr 0x09#5) (GReg.gpr 0x0a#5) (ShiftType.LSL) 0),
    (2164196, Form.condSelect (RegWidth.W32) (CondSelectOp.CSINC) (GReg.gpr 0x09#5) (GReg.xzr) (GReg.xzr) (CondCode.NE)),
    (2164200, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000020#64),
    (2164204, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000020#64),
    (2164208, Form.cbz (RegWidth.W32) false (GReg.gpr 0x09#5) 0x0000000000000008#64),
    (2164212, Form.b 0x0000000000000008#64),
    (2164220, Form.adr true (GReg.gpr 0x00#5) 0x0000000000010000#64),
    (2164224, Form.addSubImm (RegWidth.W64) (AddSubOp.ADD) (GReg.gpr 0x00#5) (GReg.gpr 0x00#5) 0x750#12 false),
    (2164228, Form.moveWide (RegWidth.W64) (MoveWideOp.MOVZ) (GReg.gpr 0x01#5) 0x0040#16 0),
    (2164232, Form.bl 0xfffffffffffffe44#64)]

def trapLlvmCode : List (Nat × Form) := [
    (2163960, Form.bl 0xffffffffffffff08#64),
    (2163712, Form.spSub 0x020#12 false),
    (2163716, Form.str (MemWidth.X64) (GReg.gpr 0x1e#5) (Base.sp) 0x0000000000000010#64),
    (2163720, Form.bl 0xfffffffffffffea0#64),
    (2163368, Form.spSub 0x020#12 false),
    (2163372, Form.b 0x0000000000000004#64),
    (2163376, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x08#5) 0x0032#16 0),
    (2163380, Form.addSubImm (RegWidth.W32) (AddSubOp.ADD) (GReg.gpr 0x09#5) (GReg.gpr 0x08#5) 0x064#12 false),
    (2163384, Form.addSubExt (RegWidth.W32) (AddSubOp.SUBS) (GReg.gpr 0x08#5) (GReg.gpr 0x09#5) (GReg.gpr 0x09#5) (ExtendType.UXTB) 0),
    (2163388, Form.condSelect (RegWidth.W32) (CondSelectOp.CSINC) (GReg.gpr 0x08#5) (GReg.xzr) (GReg.xzr) (CondCode.EQ)),
    (2163392, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x000000000000001c#64),
    (2163396, Form.tbz (RegWidth.W32) false (GReg.gpr 0x08#5) 0 0x0000000000000014#64),
    (2163416, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x0a#5) (Base.sp) 0x000000000000001c#64),
    (2163420, Form.logicalImm (RegWidth.W32) (LogicalOp.AND) (GReg.gpr 0x08#5) (GReg.gpr 0x0a#5) 0x000000ff000000ff#64),
    (2163424, Form.addSubImm (RegWidth.W32) (AddSubOp.ADD) (GReg.gpr 0x0b#5) (GReg.gpr 0x08#5) 0x06a#12 false),
    (2163428, Form.addSubExt (RegWidth.W32) (AddSubOp.SUBS) (GReg.gpr 0x08#5) (GReg.gpr 0x0b#5) (GReg.gpr 0x0b#5) (ExtendType.UXTB) 0),
    (2163432, Form.condSelect (RegWidth.W32) (CondSelectOp.CSINC) (GReg.gpr 0x08#5) (GReg.xzr) (GReg.xzr) (CondCode.EQ)),
    (2163436, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x09#5) 0x006a#16 0),
    (2163440, Form.str (MemWidth.W32) (GReg.gpr 0x0b#5) (Base.sp) 0x0000000000000010#64),
    (2163444, Form.str (MemWidth.W32) (GReg.gpr 0x0a#5) (Base.sp) 0x0000000000000014#64),
    (2163448, Form.str (MemWidth.W32) (GReg.gpr 0x09#5) (Base.sp) 0x0000000000000018#64),
    (2163452, Form.tbz (RegWidth.W32) false (GReg.gpr 0x08#5) 0 0x0000000000000014#64),
    (2163456, Form.b 0x0000000000000004#64),
    (2163460, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x00#5) 0x0101#16 0),
    (2163464, Form.spAdd 0x020#12 false),
    (2163468, Form.ret (GReg.gpr 0x1e#5)),
    (2163724, Form.str (MemWidth.W32) (GReg.gpr 0x00#5) (Base.sp) 0x000000000000000c#64),
    (2163728, Form.addSubImm (RegWidth.W32) (AddSubOp.SUBS) (GReg.gpr 0x08#5) (GReg.gpr 0x00#5) 0x100#12 false),
    (2163732, Form.bCond (CondCode.CS) 0x0000000000000018#64),
    (2163756, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x08#5) (Base.sp) 0x000000000000000c#64),
    (2163760, Form.addSubImm (RegWidth.W32) (AddSubOp.SUBS) (GReg.gpr 0x08#5) (GReg.gpr 0x08#5) 0x100#12 false),
    (2163764, Form.str (MemWidth.W32) (GReg.gpr 0x08#5) (Base.sp) 0x0000000000000008#64),
    (2163768, Form.cbz (RegWidth.W32) false (GReg.gpr 0x08#5) 0x0000000000000038#64),
    (2163772, Form.b 0x0000000000000004#64),
    (2163776, Form.ldr (RegWidth.W32) (MemWidth.W32) false (GReg.gpr 0x08#5) (Base.sp) 0x0000000000000008#64),
    (2163780, Form.addSubImm (RegWidth.W32) (AddSubOp.SUBS) (GReg.gpr 0x08#5) (GReg.gpr 0x08#5) 0x001#12 false),
    (2163784, Form.bCond (CondCode.EQ) 0x0000000000000044#64),
    (2163852, Form.adr true (GReg.gpr 0x00#5) 0xffffffffffff0000#64),
    (2163856, Form.addSubImm (RegWidth.W64) (AddSubOp.ADD) (GReg.gpr 0x00#5) (GReg.gpr 0x00#5) 0x160#12 false),
    (2163860, Form.moveWide (RegWidth.W32) (MoveWideOp.MOVZ) (GReg.gpr 0x08#5) 0x0040#16 0),
    (2163864, Form.logicalShift (RegWidth.W32) (LogicalOp.ORR) (GReg.gpr 0x01#5) (GReg.xzr) (GReg.gpr 0x08#5) (ShiftType.LSL) 0),
    (2163868, Form.bl 0xfffffffffffffeec#64)]

def answerLcbCert : Certificate := ⟨answerObs, 64, 41, answerLcbCode, .stop⟩
def answerLlvmCert : Certificate := ⟨answerObs, 32, 17, answerLlvmCode, .stop⟩
def trapLcbCert : Certificate := ⟨trapObs, 400, 2822, trapLcbCode, .writeAll .lcb 134#16⟩
def trapLlvmCert : Certificate := ⟨trapObs, 96, 1659, trapLlvmCode, .writeAll .llvm 134#16⟩

theorem answerLcb_certified :
    certify aarch64Linux_answer_lcb answerObs .stop probe certFuel = some answerLcbCert := by
  decide +kernel
theorem answerLlvm_certified :
    certify aarch64Linux_answer_llvm answerObs .stop probe certFuel = some answerLlvmCert := by
  decide +kernel
theorem trapLcb_certified :
    certify aarch64Linux_trap_lcb trapObs (.writeAll .lcb 134#16) probe certFuel = some trapLcbCert := by
  decide +kernel
theorem trapLlvm_certified :
    certify aarch64Linux_trap_llvm trapObs (.writeAll .llvm 134#16) probe certFuel =
      some trapLlvmCert := by
  decide +kernel

/-! ## Accepted -/

theorem answerLcb_checked : check aarch64Linux_answer_lcb answerLcbCert = true := by decide +kernel
theorem answerLlvm_checked : check aarch64Linux_answer_llvm answerLlvmCert = true := by decide +kernel
theorem trapLcb_checked : check aarch64Linux_trap_lcb trapLcbCert = true := by decide +kernel
theorem trapLlvm_checked : check aarch64Linux_trap_llvm trapLlvmCert = true := by decide +kernel

/-! ## The certificates and demands the bytes determine

`certificateOf` computes each image's certificate from its bytes alone (one walk of its reference
run to the first ending it reaches, `Arm64Check.follow`): the kernel shows it is the pinned one
(`*_derived`), so each image's stack demand (`demand`, the window of that certificate when `check`
accepts it) is the pinned window (`*_demand`, through `demand_spec` and `*_checked`). As for
`certify`, the kernel checks the pinned literal rather than `certificateOf`'s unevaluated result,
whose fields it would recompute at every lookup. -/

theorem answerLcb_derived : certificateOf aarch64Linux_answer_lcb = some answerLcbCert := by
  decide +kernel
theorem answerLlvm_derived : certificateOf aarch64Linux_answer_llvm = some answerLlvmCert := by
  decide +kernel
theorem trapLcb_derived : certificateOf aarch64Linux_trap_lcb = some trapLcbCert := by
  decide +kernel
theorem trapLlvm_derived : certificateOf aarch64Linux_trap_llvm = some trapLlvmCert := by
  decide +kernel

theorem answerLcb_demand : demand aarch64Linux_answer_lcb = some 64 :=
  demand_spec.mpr ⟨_, answerLcb_derived, answerLcb_checked, rfl⟩
theorem answerLlvm_demand : demand aarch64Linux_answer_llvm = some 32 :=
  demand_spec.mpr ⟨_, answerLlvm_derived, answerLlvm_checked, rfl⟩
theorem trapLcb_demand : demand aarch64Linux_trap_lcb = some 400 :=
  demand_spec.mpr ⟨_, trapLcb_derived, trapLcb_checked, rfl⟩
theorem trapLlvm_demand : demand aarch64Linux_trap_llvm = some 96 :=
  demand_spec.mpr ⟨_, trapLlvm_derived, trapLlvm_checked, rfl⟩

/-- What `check_sound` gives for an accepted image. -/
def Runs (bytes : LEBytes) (cert : Certificate) : Prop :=
  ∀ p ∈ arm64Profiles, ∃ h, parseWith p bytes.length (readLEFrom bytes.get) = .ok h ∧
    ∀ l vdso, Admissible .aarch64 p h l → StackProvision .aarch64 p h l cert.window →
      RunsRefine p.pageSize cert.bound (ofEntry (entryState .aarch64 p h bytes.get l) vdso)
        cert.observation

theorem answerLcb_runs : Runs aarch64Linux_answer_lcb answerLcbCert := check_sound _ _ answerLcb_checked
theorem answerLlvm_runs : Runs aarch64Linux_answer_llvm answerLlvmCert :=
  check_sound _ _ answerLlvm_checked
theorem trapLcb_runs : Runs aarch64Linux_trap_lcb trapLcbCert := check_sound _ _ trapLcb_checked
theorem trapLlvm_runs : Runs aarch64Linux_trap_llvm trapLlvmCert := check_sound _ _ trapLlvm_checked

/-! ## Non-vacuity -/

/-- **An inhabited launch, and an execution under the premise that ends as expected.** -/
def Inhabited (p : Profile) (bytes : LEBytes) (cert : Certificate) (l : Launch) : Prop :=
  ∃ h, parseWith p bytes.length (readLEFrom bytes.get) = .ok h ∧
    Admissible .aarch64 p h l ∧ StackProvision .aarch64 p h l cert.window ∧
    ∃ n u, ReadyRun p.pageSize n (ofEntry (entryState .aarch64 p h bytes.get l) vdso0) u ∧
      ReadyEnd cert.observation u

theorem inhabited_of {p : Profile} (hp : p ∈ arm64Profiles) {bytes : LEBytes} {cert : Certificate}
    {l : Launch} (hr : Runs bytes cert) (hl : provisioned p bytes cert l = true) :
    Inhabited p bytes cert l := by
  unfold provisioned at hl
  split at hl
  · next h hparse =>
    simp only [Bool.and_eq_true, decide_eq_true_eq] at hl
    obtain ⟨h', hp', hall⟩ := hr p hp
    rw [hparse] at hp'; cases hp'
    have hrr := hall l vdso0 hl.1 hl.2
    obtain ⟨n, u, hu, hs⟩ := hrr.stops
    exact ⟨h, hparse, hl.1, hl.2, n, u, hu, hrr.readyEnds n u hu hs⟩
  · cases hl

/-- Every image, under every profile, with its fixture launch. -/
def InhabitedAll (bytes : LEBytes) (cert : Certificate) (name : List UInt8) : Prop :=
  ∀ p ∈ arm64Profiles, Inhabited p bytes cert (launchFor p name)

theorem inhabitedAll_of {bytes : LEBytes} {cert : Certificate} {name : List UInt8} (hr : Runs bytes cert)
    (hl : arm64Profiles.all (fun p => provisioned p bytes cert (launchFor p name)) = true) :
    InhabitedAll bytes cert name :=
  fun p hp => inhabited_of hp hr (List.all_eq_true.mp hl p hp)

theorem answerLcb_inhabited : InhabitedAll aarch64Linux_answer_lcb answerLcbCert answerName :=
  inhabitedAll_of answerLcb_runs (by decide +kernel)
theorem answerLlvm_inhabited : InhabitedAll aarch64Linux_answer_llvm answerLlvmCert answerName :=
  inhabitedAll_of answerLlvm_runs (by decide +kernel)
theorem trapLcb_inhabited : InhabitedAll aarch64Linux_trap_lcb trapLcbCert trapName :=
  inhabitedAll_of trapLcb_runs (by decide +kernel)
theorem trapLlvm_inhabited : InhabitedAll aarch64Linux_trap_llvm trapLlvmCert trapName :=
  inhabitedAll_of trapLlvm_runs (by decide +kernel)

/-! ## The provisioning premise is needed

`starvedLaunch`: the 4 KiB fixture launch of `answer` with a 4 KiB stack rlimit and the alignment
offset that puts the stack pointer on a page boundary: `setup_arg_pages` adds nothing, the mapping
starts at the stack pointer, the launch is admissible and the premise fails; an execution under the
launch premise from its entry state stops in an exception (the first store below the stack
pointer faults), not the expected exit. -/

def starvedLaunch : Launch :=
  { armLaunch answerName with
    rlimitStack := 4096
    alignShift := 3632
    stackLow := 2 ^ 48 - 4096 }

/-- A stopped state with an exception status. -/
def faulted (u : State) : Bool :=
  match u.status with
  | .Exception _ => true
  | _ => false

theorem starved_launch :
    (match parseWith aarch64Linux aarch64Linux_answer_lcb.length (readLEFrom aarch64Linux_answer_lcb.get) with
      | .ok h => decide (Admissible .aarch64 aarch64Linux h starvedLaunch) &&
          decide (starvedLaunch.stackLow = stackPointer .aarch64 aarch64Linux h starvedLaunch) &&
          !decide (StackProvision .aarch64 aarch64Linux h starvedLaunch answerLcbCert.window)
      | .error _ => false) = true := by
  decide +kernel

theorem starved_faults :
    RunControls.ReadyPossible aarch64Linux_answer_lcb starvedLaunch
      fun u => (∃ msg, u.status = .Exception msg) ∧ ¬ ReadyEnd answerObs u :=
  RunControls.readyPossible_sound (goal := faulted) (fun u h => by
    unfold faulted at h
    split at h
    · next msg e => exact ⟨⟨msg, e⟩, fun ⟨c, hc, _⟩ => by rw [e] at hc; cases hc⟩
    · cases h) (by decide +kernel)

/-! ## Negative controls

Each control changes one thing in an accepted pair (image, certificate), and the pair with that
thing restored is accepted (`*_checked` above, or `nop_checked`), so each refusal is caused by the
change alone. -/

/-- The `b #4` at `0x2102ac` on the `trap` LLVM image's executed path: address and file offset. -/
def plantAddr : Nat := 0x2102ac
def plantOffset : Nat := 0x2ac

/-- `nop`. -/
def nopWord : Nat := 0xd503201f

theorem plant_word :
    readLEFrom aarch64Linux_trap_llvm.get plantOffset 4 = 0x14000001 ∧
      trapLlvmCert.code.lookup plantAddr = some (.b 4#64) := by
  decide +kernel

/-- The `trap` LLVM image with that `b #4` replaced by `nop`, which does the same, and its
certificate, `certify`'s output: the same as `trapLlvmCert` but for the row at `plantAddr`. -/
def nopImage : LEBytes := trapPatched plantOffset nopWord
def nopCert : Certificate :=
  { trapLlvmCert with code := trapLlvmCert.code.map fun e => if e.1 = plantAddr then (e.1, .nop) else e }

theorem nop_certified :
    certify nopImage trapObs (.writeAll .llvm 134#16) probe certFuel = some nopCert := by
  decide +kernel

theorem nop_checked : check nopImage nopCert = true := by decide +kernel

/-- **A certificate's rows are the image's**: the `nop` image with the original rows (which list
`b #4` at `plantAddr`) is refused; with its own rows (`nop_checked`) it is accepted. -/
theorem altered_instruction_refused : check nopImage trapLlvmCert = false := by decide +kernel

/-- **A planted system call**: the image with `svc #0` in place of that `b #4` is refused with
`certify`'s certificate for it, while the image with `nop` there is accepted (`nop_checked`). -/
def svcImage : LEBytes := trapPatched plantOffset Concrete.NativeEntry.svc0

/-- `certify`'s certificate for `svcImage` with the ending its reference run reaches: the run stops
at the planted call (an unmodeled-syscall exception), so the ending is `.stop`. -/
def svcCert : Certificate := ⟨trapObs, 64, 6, [
    (2163960, Form.bl 0xffffffffffffff08#64),
    (2163712, Form.spSub 0x020#12 false),
    (2163716, Form.str (MemWidth.X64) (GReg.gpr 0x1e#5) (Base.sp) 0x0000000000000010#64),
    (2163720, Form.bl 0xfffffffffffffea0#64),
    (2163368, Form.spSub 0x020#12 false),
    (2163372, Form.svc)], .stop⟩

theorem svc_certified :
    certify svcImage trapObs .stop probe certFuel = some svcCert := by
  decide +kernel

/-- The certificate's rows, window, bound and ending are those of the reference run `certify`
follows (`svc_certified`), so they are not what is refused: the run stops in the unmodeled-syscall
exception at the planted call, which no expected observation has. -/
theorem planted_svc_refused : check svcImage svcCert = false := by decide +kernel

/-- **The planted-`svc` image has no stack demand**: its reference run stops in an exception, not
an exit, so the bytes determine no certificate (`certificateOf`). -/
theorem svc_no_demand : demand svcImage = none := by decide +kernel

/-- The same image, with the original certificate's rows but `svc` listed at `plantAddr`. -/
theorem planted_svc_listed_refused :
    check svcImage { nopCert with code := nopCert.code.map fun e =>
      if e.1 = plantAddr then (e.1, .svc) else e } = false := by
  decide +kernel

/-- **Altered runtime bytes**: `_exit`'s `udf #0` replaced by `udf #1` (off every path the run
takes, so only the entry-object check sees it), and `_exit`'s `movz x8, #94` replaced by
`movz x8, #93`, each with the original certificate. -/
theorem runtime_udf_altered_refused : check (trapPatched (exitMovzOffset + 8) 1) trapLlvmCert = false := by
  decide +kernel

theorem runtime_altered_refused :
    check (trapPatched exitMovzOffset (Concrete.NativeEntry.movzX8 93)) trapLlvmCert = false := by
  decide +kernel

/-! The same changes on the `answer` LCB image. -/

/-- The `answer` LCB image with the 32-bit word at file offset `off` replaced. -/
def answerPatched (off w : Nat) : LEBytes := ElfControls.patch aarch64Linux_answer_lcb off 4 w

/-- The `b #4` at `0x21015c` on the `answer` LCB image's executed path: address and file offset. -/
def lcbPlantAddr : Nat := 0x21015c
def lcbPlantOffset : Nat := 0x15c

theorem lcbPlant_word :
    readLEFrom aarch64Linux_answer_lcb.get lcbPlantOffset 4 = 0x14000001 ∧
      answerLcbCert.code.lookup lcbPlantAddr = some (.b 4#64) := by
  decide +kernel

/-- The `answer` LCB image with that `b #4` replaced by `nop`, and the certificate its bytes determine:
`answerLcbCert` but for the row at `lcbPlantAddr`. -/
def lcbNopImage : LEBytes := answerPatched lcbPlantOffset nopWord
def lcbNopCert : Certificate :=
  { answerLcbCert with code := answerLcbCert.code.map fun e => if e.1 = lcbPlantAddr then (e.1, .nop) else e }

theorem lcbNop_derived : certificateOf lcbNopImage = some lcbNopCert := by decide +kernel
theorem lcbNop_checked : check lcbNopImage lcbNopCert = true := by decide +kernel

/-- **A planted system call in an LCB image**: `svc #0` in place of that `b #4`. -/
def lcbSvcImage : LEBytes := answerPatched lcbPlantOffset Concrete.NativeEntry.svc0

/-- `certify`'s certificate for `lcbSvcImage`: its run stops at the planted call. -/
def lcbSvcCert : Certificate := ⟨answerObs, 64, 6, answerLcbCode.take 5 ++ [(lcbPlantAddr, .svc)], .stop⟩

theorem lcbSvc_certified : certify lcbSvcImage answerObs .stop probe certFuel = some lcbSvcCert := by
  decide +kernel

theorem lcb_planted_svc_refused : check lcbSvcImage lcbSvcCert = false := by decide +kernel

/-- The planted-`svc` LCB image's bytes determine no certificate, so it has no stack demand. -/
theorem lcbSvc_underived : certificateOf lcbSvcImage = none := by decide +kernel
theorem lcbSvc_no_demand : demand lcbSvcImage = none := by
  unfold demand; rw [lcbSvc_underived]

/-- The file offset of the `movz x8, #94` of the `answer` LCB image's `_exit` (`0x21032c`). -/
def lcbExitMovzOffset : Nat := 0x32c

theorem lcbExit_words :
    readLEFrom aarch64Linux_answer_lcb.get lcbExitMovzOffset 4 = Concrete.NativeEntry.movzX8 94 ∧
      readLEFrom aarch64Linux_answer_lcb.get (lcbExitMovzOffset + 8) 4 = Concrete.NativeEntry.udf0 := by
  decide +kernel

/-- `_exit`'s `udf #0` replaced by `udf #1`, and its `movz x8, #94` by `movz x8, #93`. -/
def lcbUdfAltered : LEBytes := answerPatched (lcbExitMovzOffset + 8) 1
def lcbExitAltered : LEBytes := answerPatched lcbExitMovzOffset (Concrete.NativeEntry.movzX8 93)

/-- The altered images determine the original certificate: the run does not reach `_exit`. -/
theorem lcb_runtime_altered_derived :
    certificateOf lcbUdfAltered = some answerLcbCert ∧ certificateOf lcbExitAltered = some answerLcbCert := by
  decide +kernel

/-- **Altered runtime bytes in an LCB image** are refused with that certificate, which `check` accepts
for the unaltered image (`answerLcb_checked`). -/
theorem lcb_runtime_altered_refused :
    check lcbUdfAltered answerLcbCert = false ∧ check lcbExitAltered answerLcbCert = false := by
  decide +kernel

/-- **A larger bound, a larger window**: `check` accepts the `answer` LCB image with its certificate's
bound 41 raised to 42, and with its window 64 raised to 80. Only the comparison with the certificate
the bytes determine (`certificateOf`) refuses them (`ImageReceipt.widerCertificate_refused`). -/
theorem wider_checked :
    check aarch64Linux_answer_lcb { answerLcbCert with bound := 42 } = true ∧
      check aarch64Linux_answer_lcb { answerLcbCert with window := 80 } = true := by
  decide +kernel

/-- **Another program's observation**: the `answer` LLVM image with its certificate but the `trap`
program's expected observation. -/
theorem other_program_refused :
    check aarch64Linux_answer_llvm { answerLlvmCert with observation := trapObs } = false := by
  decide +kernel

/-- **The ending is checked against the run**: the `answer` LCB image stops, so an ending at
`write_all` is refused. -/
theorem wrong_ending_refused :
    check aarch64Linux_answer_lcb { answerLcbCert with ending := .writeAll .llvm 999#16 } = false := by
  decide +kernel

/-- **Every row is checked**: an unused row, a second row for a visited address with another form,
and a missing row are each refused. -/
theorem unused_row_refused :
    check aarch64Linux_answer_lcb { answerLcbCert with code := answerLcbCode ++ [(0xdeadbeef, .svc)] } =
      false := by
  decide +kernel

theorem conflicting_row_refused :
    check aarch64Linux_answer_lcb { answerLcbCert with code := answerLcbCode ++ [(2163472, .nop)] } =
      false := by
  decide +kernel

theorem missing_row_refused :
    check aarch64Linux_answer_lcb { answerLcbCert with code := answerLcbCode.dropLast } = false := by
  decide +kernel

/-- **A window Linux never provisions is refused**: one beyond `stack_expand`, and one reaching the
segments. -/
theorem window_refused :
    check aarch64Linux_answer_lcb { answerLcbCert with window := LinuxEntry.stackExpand + 16 } = false ∧
      check aarch64Linux_answer_lcb { answerLcbCert with window := 2 ^ 48 - 0x230000 } = false := by
  decide +kernel

theorem short_bound_refused :
    check aarch64Linux_trap_llvm { trapLlvmCert with bound := trapLlvmCert.bound - 1 } = false := by
  decide +kernel

/-- **The launch premise is needed**: an execution of the `trap` LLVM image without it stops in a
state that is not the expected end. -/
theorem readiness_needed :
    RunControls.Possible aarch64Linux_trap_llvm (armLaunch trapName) fun u => ¬ ReadyEnd trapObs u := by
  intro bytes hb
  obtain ⟨img, hp, hbytes, adm, agr, u, hs, hstop, hu⟩ := RunControls.trap_sigpipe_possible bytes hb
  refine ⟨img, hp, hbytes, adm, agr, u, hs, hstop, fun ⟨c, hc, _⟩ => ?_⟩
  rw [hu.1] at hc
  cases hc

/-! ## The demand walk reads no buffer its steps do not cover

`certificateOf` follows the reference run (`demandWalk`), and the image chooses what that run
writes. Two images patched from the `trap` LCB image on its executed path (arm 1 of `main`'s trap
dispatch, whose `write_all` call is at `0x210608`) show that it reads no buffer but that of a
`write_all` call whose steps fit in the steps left:

- `overFuelImage`: the call's length, `mov x1, #0x40` at file offset `0x604`, becomes
  `mov x1, #0x700`, so the call's steps (the write loop's and the tail's, 75292) exceed
  `demandFuel`. The walk stops at the call and refuses (`overFuel_refusedAtCall`: it ends at
  `.stopped none`), before reading the buffer; before round 7 it stepped into `write_all` and read
  all 1792 bytes through the `write` system call;
- `directWriteImage`: the call itself, at `0x608`, becomes `bl write`, the entry object's `write`
  stub, so the run makes a `write` system call outside `write_all`. The walk refuses it before
  stepping (`detAt`), so the bytes determine no certificate (`directWrite_no_certificate`); before
  round 7 it read the buffer and stepped on to the exit. -/

/-- `mov x1, #0x700`. -/
def movX1Long : Nat := 0xd280e001

/-- `bl write` at `0x210608`: the `write` stub is at `0x2106f0`, 58 words on. -/
def blWrite : Nat := 0x9400003a

theorem dispatch_words :
    readLEFrom aarch64Linux_trap_lcb.get 0x604 4 = 0xd2800801 ∧
      readLEFrom aarch64Linux_trap_lcb.get 0x608 4 = 0x97ffff91 := by
  decide +kernel

def overFuelImage : LEBytes := ElfControls.patch aarch64Linux_trap_lcb 0x604 4 movX1Long
def directWriteImage : LEBytes := ElfControls.patch aarch64Linux_trap_lcb 0x608 4 blWrite

/-- Whether the demand walk on `bytes` stops at a `write_all` call it refuses. -/
def refusedAtCall (bytes : LEBytes) : Bool :=
  match parseWith aarch64Linux bytes.length (readLEFrom bytes.get) with
  | .ok h =>
    match demandWalk h bytes.get with
    | some (.stopped none, _) => true
    | _ => false
  | .error _ => false

theorem overFuel_refusedAtCall : refusedAtCall overFuelImage = true := by decide +kernel

theorem overFuel_no_certificate : certificateOf overFuelImage = none := by decide +kernel

theorem directWrite_no_certificate : certificateOf directWriteImage = none := by decide +kernel

end ConcreteChecks.NativeImage.CheckWitnesses
