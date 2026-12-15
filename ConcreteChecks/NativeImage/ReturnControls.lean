import ConcreteChecks.NativeImage.ImageClaims

/-!
# Controls of the environments O-IW quantifies over (R-0754, milestone 2)

`Arm64Claim.ReturnWords` and `Arm64Claim.ReturnsSimulate` (the second conjunct of
`Arm64Claim.BodySimulation`), the obligations milestone 3 owes, are stated over the environments whose launch Linux admits for the file (`Arm64Process.Admitted`: an
arm64 profile, and a launch `LinuxEntry.Admissible` for the file's headers). Over every environment
they were false of checked images (agy, round 7, finding 2): the process's initial memory gives the
stack mapping and the vDSO precedence over the loads (`Arm64Process.cell`), and reads the loads
through the environment's page size (`Arm64Process.loadByte`), so an environment Linux never
produces can change the bytes the image executes and reads.

`rodata` is the committed `answer` LCB image with `concrete_body`'s last two instructions before its
epilogue, at file offsets `0x19c` and `0x1a0`, replaced by `adrp x0, #-0x10000` and
`ldr w0, [x0, #8]`: the body returns the word at `0x200008`, in the image's first load (the ELF
identification's padding, zero in the file). The checker computes its certificate and accepts it (`rodata_derived`, `rodata_checked`), and its
call site is the committed image's (`rodata_callSite`).

- `overlay_returns`: in the environment `overlay`, the fixture launch with its vDSO moved over that
  load's first page and the vDSO's bytes `0xff`, an execution returns `0xffffffff` from the body into
  the site, so the invariant over every environment fails for every table of at most
  `0xffffffff - 256` lines (`unrestricted_refuted`). The launch model refuses that launch: the vDSO overlaps a load
  (`LinuxEntry.vdsoOk`), so `overlay` is not admitted (`overlay_refused`) and `ReturnWords`
  does not quantify over it.
- `badPage_refused`: an environment whose page size is not an arm64 kernel's, `0x20fffc`, which
  maps the executable load from another file offset (its instruction at `e_entry` is not the
  file's), is not admitted either.
-/

namespace ConcreteChecks.NativeImage.ReturnControls

open Concrete.NativeImage Concrete.NativeImage.Arm64Claim
open Concrete.NativeImage.Elf64 (LEBytes Profile aarch64Linux arm64Profiles)
open Concrete.NativeImage.Arm64Process (Env Admitted initialState cell entry)
open Concrete.NativeImage.LaunchWitness (launchFor)
open ConcreteChecks.NativeImage.Fixtures (aarch64Linux_answer_lcb)
open ConcreteChecks.NativeImage.ElfControls (patch)
open ConcreteChecks.NativeImage.EntryControls (answerName)
open ConcreteChecks.NativeImage.ImageClaims (answerLcbBody returnsAt)

/-- `adrp x0, #-0x10000` and `ldr w0, [x0, #8]`. -/
def adrpBack : Nat := 0x90ffff80
def ldrW0 : Nat := 0xb9400800

/-- The `answer` LCB image whose body returns the word at `0x200008`. -/
def rodataBytes : LEBytes := patch (patch aarch64Linux_answer_lcb 0x19c 4 adrpBack) 0x1a0 4 ldrW0

def rodata : ByteArray := bytesOf rodataBytes

/-- The instructions the patch replaces: `str w9, [sp, #0x18]` and `ldr w0, [sp, #0x18]`. -/
theorem answer_fields :
    Elf64.readLEFrom aarch64Linux_answer_lcb.get 0x19c 4 = 0xb9001be9 ∧
    Elf64.readLEFrom aarch64Linux_answer_lcb.get 0x1a0 4 = 0xb9401be0 := by
  decide +kernel

/-- The certificate the checker computes for `rodata`: the `answer` LCB image's, with the two
replaced instructions and the exit status `0` (the word the file holds at `0x200008`). -/
def rodataCert : Arm64Check.Certificate :=
  ⟨⟨0, []⟩, 64, 41,
    (CheckWitnesses.answerLcbCode.set 21 (2163100, .adr true (.gpr 0#5) 0xffffffffffff0000#64)).set 22
      (2163104, .ldr .W32 .W32 false (.gpr 0#5) (.reg (.gpr 0#5)) 8#64),
    .stop⟩

/-- The checker computes `rodataCert` from the bytes and accepts it. -/
theorem rodata_derived : Arm64Check.certificateOf rodataBytes = some rodataCert := by decide +kernel
theorem rodata_checked : Arm64Check.check rodataBytes rodataCert = true := by decide +kernel

/-- Its call site is the committed image's. -/
theorem rodata_callSite : callSite rodata = some (answerLcbBody, 2163356#64) :=
  (callSite_of_agree (bytesOf_agree _)).trans (by decide +kernel)

/-- The fixture launch with its vDSO over the first load's page, whose bytes are `0xff`. -/
def overlay : Env :=
  ⟨aarch64Linux, { launchFor aarch64Linux answerName with vdso := some ⟨0x200000, 0x201000, 0x200000⟩ },
    fun _ => 0xff#8, true⟩

/-- **In `overlay`, an execution of `rodata` returns `0xffffffff` from the body into the site.** -/
theorem overlay_returns :
    ∃ p q, Arm64Run.Steps overlay.profile.pageSize (initialState rodata overlay) p ∧
      BodyReturn overlay.profile.pageSize answerLcbBody 2163356#64 p q ∧ returnWord q = 0xffffffff := by
  have ran : (Arm64Run.runTo RunControls.page .full
      (returnsAt answerLcbBody 2163356#64 fun q => returnWord q == 0xffffffff) RunControls.bound
      (initialState rodata overlay)).isSome = true := by
    decide +kernel
  obtain ⟨p, hp⟩ := Option.isSome_iff_exists.mp ran
  obtain ⟨steps, stop⟩ := Arm64Run.runTo_steps hp
  unfold returnsAt at stop
  split at stop
  · next q hq => exact ⟨p, q, steps, bodyReturn_of hq, beq_iff_eq.mp stop⟩
  · cases stop

/-- **The launch model refuses `overlay`**: its vDSO overlaps a load. -/
theorem overlay_refused : ¬ Admitted rodata overlay := by
  rintro ⟨-, admissible⟩
  revert admissible
  decide +kernel

/-- **Without the admission premise the invariant is false** for the checked `rodata` image, at its
call site, for every table of at most `0xffffffff - 256` lines (the image's handler dispatches the
empty one). -/
theorem unrestricted_refuted {lines : Nat} (short : lines ≤ 0xffffffff - 256) :
    ¬ ∀ (env : Env) (p q : Arm64.State), Arm64Run.Steps env.profile.pageSize (initialState rodata env) p →
      BodyReturn env.profile.pageSize answerLcbBody 2163356#64 p q →
        returnWord q < 256 ∨ returnWord q - 256 < lines := by
  intro words
  obtain ⟨p, q, steps, returns, w⟩ := overlay_returns
  have := words overlay p q steps returns
  omega

/-- An environment whose page size is not an arm64 kernel's. -/
def badPage : Env :=
  ⟨⟨183, 0x20fffc, 65536, 2 ^ 48⟩, launchFor aarch64Linux answerName, fun _ => 0xff#8, true⟩

/-- **An environment of another page size is not admitted**, and in it the instruction at `e_entry`
is not the one the admitted fixture launch holds there. -/
theorem badPage_refused :
    ¬ Admitted rodata badPage ∧
      (cell rodata badPage (BitVec.ofNat 64 (entry rodata))).map (·.2) ≠
        (cell rodata { badPage with profile := aarch64Linux } (BitVec.ofNat 64 (entry rodata))).map (·.2) := by
  refine ⟨fun ⟨member, _⟩ => absurd member (by decide), by decide +kernel⟩

end ConcreteChecks.NativeImage.ReturnControls
