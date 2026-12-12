import Concrete.NativeImage.Arm64Check

/-!
# The fixed arm64 launch witnesses (R-0754, milestone 2)

A conditional-stack image claim asks that some launch be run-ready at the image's stack demand
(`ImageTheorem.RunReady`). These are the launches the replay check (`ImageReplay.replayCheck`) and
the kernel controls offer for it: fixed values modeled on `setarch -R ./<name>` on arm64 Linux, and
the decision `provisioned` that one is admissible for an image's headers and provisions a window.
They are model witnesses, not records of an operating-system invocation: they show the run-ready
condition is inhabited, which is all the claim asks of them.
-/

namespace Concrete.NativeImage.LaunchWitness

open Concrete.NativeImage.Elf64 (LEBytes Profile parseWith readLEFrom)
open Concrete.NativeImage.LinuxEntry (Launch Admissible StackProvision stkLim stackExpand)
open Concrete.NativeImage.Arm64Check (Certificate)

/-- `LANG=C`. -/
def langC : List UInt8 := [0x4c, 0x41, 0x4e, 0x47, 0x3d, 0x43]

/-- The fixed arm64 launch witness, modeled on `setarch -R ./<name>` with 48-bit addresses: stack
top at `STACK_TOP = 2^48`, the default 8 MiB stack rlimit (so the mapping starts `stack_expand`
below the argument page), a vDSO below the stack, fixed values and random bytes. -/
def armLaunch (name : List UInt8) : Launch where
  argv := [name]
  envp := [langC]
  execfn := [0x2e, 0x2f] ++ name
  stackTop := 2 ^ 48
  stackLow := 2 ^ 48 - 0x21000
  rlimitStack := stkLim
  alignShift := 0
  random := List.replicate 16 0x5a
  hwcap := 0xefffffff
  hwcap2 := 0x3ffff
  uid := 1000
  euid := 1000
  gid := 100
  egid := 100
  secure := false
  minSigStackSize := 4224
  vdso := some ⟨0xfffff7ffb000, 0xfffff7ffe000, 0xfffff7ffd000⟩
  rseq := true

/-- The fixture launch for a profile: `armLaunch`, with the stack mapping where the default 8 MiB
rlimit provisions it (`stack_expand` below the argument page) and, for the 16 and 64 KiB profiles,
a vDSO aligned to their pages. -/
def launchFor (p : Profile) (name : List UInt8) : Launch :=
  if p.pageSize = 4096 then armLaunch name else
    { armLaunch name with
      stackLow := 2 ^ 48 - (p.pageSize + stackExpand)
      vdso := some ⟨2 ^ 48 - 2 ^ 24, 2 ^ 48 - 2 ^ 24 + 0x30000, 2 ^ 48 - 2 ^ 24 + 0x10000⟩ }

/-- The vDSO's bytes in the run's start state: zero at every address, a fixed model choice. -/
def vdso0 : BitVec 64 → BitVec 8 := fun _ => 0#8

/-- The launch is admissible for the profile's headers and meets the provisioning premise. -/
def provisioned (p : Profile) (bytes : LEBytes) (cert : Certificate) (l : Launch) : Bool :=
  match parseWith p bytes.length (readLEFrom bytes.get) with
  | .ok h => decide (Admissible .aarch64 p h l) && decide (StackProvision .aarch64 p h l cert.window)
  | .error _ => false

end Concrete.NativeImage.LaunchWitness
