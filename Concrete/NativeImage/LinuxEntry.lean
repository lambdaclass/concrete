import Concrete.NativeImage.Elf64

/-!
# The Linux initial process state of a static, non-PIE image (R-0754)

What the process sees at its first instruction, as Linux v6.12 builds it for an image the ELF
reader accepts (`Elf64.parse`): the program counter, the stack pointer and the memory map with the
initial stack's bytes. Registers other than the program counter and the stack pointer belong to
the ISA model and are not modelled here. Line numbers are those of tag `v6.12`.

## What the kernel does, in order

1. `do_execveat_common` (fs/exec.c:1926-1949) copies strings onto a temporary stack whose top word
   is left zero (`__bprm_mm_init`, :284-295): the file name (`bprm->exec`), then the environment
   strings, then the argument strings, each below the previous one, each with its terminating NUL
   (`copy_strings` walks the vector from its last element, so element 0 ends up lowest). An empty
   argument vector gets one empty string (:1945-1949).
2. `setup_arg_pages` (:716-841, called from `load_elf_binary`, fs/binfmt_elf.c:1014) moves that
   stack to a page-aligned, randomized top below `STACK_TOP`, sets `mm->arg_start` to the lowest
   string and grows the stack mapping down (`stack_expand`, :818-834). It is not executable: the
   reader requires `PT_GNU_STACK` read-write (`EXSTACK_DISABLE_X`, :782-783).
3. The `PT_LOAD` segments are mapped (fs/binfmt_elf.c:1167), after the stack, then the vDSO
   (`ARCH_SETUP_ADDITIONAL_PAGES`, :1270-1273) where no mapping is.
4. `create_elf_tables` (fs/binfmt_elf.c:156-347) aligns the string top down (`arch_align_stack`:
   x86 subtracts a random number below 8192, arm64 one below the page size, then both clear the low
   four bits; arch/x86/kernel/process.c:1001-1006, arch/arm64/kernel/process.c:644-649), copies
   the platform string (`ELF_PLATFORM`: `x86_64`, arch/x86/include/asm/elf.h:224; `aarch64`,
   arch/arm64/include/asm/elf.h:91) and 16 random bytes below it, then places `argc`, the
   argument pointers, a null word, the environment pointers, a null word and the auxiliary vector
   (ending in `AT_NULL`) at the highest 16-byte-aligned address below them (`STACK_ROUND`).
5. `START_THREAD` (:1340) starts the thread at `e_entry` with that address as its stack pointer.

## What the model fixes and what it leaves to the launch

`Launch` represents the launch inputs this model uses: the argument and environment strings, the
file name, the stack's top and bottom, `RLIMIT_STACK`'s soft limit, `arch_align_stack`'s random
offset, the random bytes, the kernel's capability words, credentials, signal stack size, whether a
vDSO is mapped (and where) and whether `CONFIG_RSEQ` is set. `Admissible` checks layout and value
conditions on them, including the stack's provisioning below. It omits the stack's randomization
range, and it restricts launches to the modeled layout: **the stack lies above every segment**
(`aboveSegments`), whereas the kernel maps the stack first and lets a later `PT_LOAD` replace stack
pages (`MAP_FIXED`). No theorem here states that a real launch is admissible: that a launch the
kernel produces satisfies `Admissible` is a modeling premise, not proved.

## The stack's provisioning

The stack mapping's bottom is not a free input: `Admissible.provisioned` fixes it from the stack's
top, the strings, the stack pointer and the stack rlimit, as Linux v6.12 computes it.

1. `bprm_stack_limits` (fs/exec.c) bounds the strings: the limit is `min(_STK_LIM / 4 * 3,
   rlim_cur / 4)`, at least `ARG_MAX`, less 8 bytes per argument pointer (at least one) and
   environment pointer; `copy_strings` and `copy_string_kernel` refuse a string below
   `bprm->p - limit` (`Admissible.argsLimit`).
2. `get_arg_page` grows the mapping down to the page of the lowest string, charging the growth
   below the first page to `RLIMIT_STACK` (`acct_stack_growth`; `Admissible.argPagesFit`):
   `Launch.argPagesLow`.
3. `setup_arg_pages` grows it by `min(rlim_cur & PAGE_MASK, stack_size + stack_expand)` below the
   mapping's end, `stack_expand` being 128 KiB (`stackExpand`); `expand_stack_locked` only grows
   the mapping, so it starts at `Launch.provisionedLow`.
4. `create_elf_tables`' `find_extend_vma_locked` grows it to the page of the final stack pointer if
   that lies lower, charging that growth to `RLIMIT_STACK` too (`Admissible.growthFits`).

The mapping at the first instruction, after both, starts at `mappingLow`. How far it reaches below
the entry stack pointer depends on the rlimit and on the sizes of the strings and the frame, which
the image does not determine: the residual environment premise `StackProvision` (catalog id
`P_stack_provision`) states that it reaches a given number of bytes below.
`stackRoom_of_provision` derives the stack room an execution needs from it, and
`provision_of_limits` gives it when the rlimit does not clamp `stack_expand` and the frame below the
argument pages plus the window fit in `stack_expand`. Linux grows the mapping further on a
fault below it; the model does not (an access below the mapping faults), so the premise asks for
the room before the first instruction.

The vDSO's contents are not modelled: its addresses are `Cell.opaque`. The program break (`brk`)
starts empty after the last segment and maps nothing at entry, so it is not part of the entry map;
it belongs to the system-call model.

## Linking to the reader

The auxiliary vector's `AT_PHDR`, `AT_PHNUM`, `AT_ENTRY` and `AT_PAGESZ` are the reader's
`phdrAddress` (the kernel's selection, `parse_phdrAddress`), `phnum`, `entry` and the profile's page
size (`auxv_lookup`); every address the image maps holds the reader's loaded byte with its
segment's permissions (`cell_of_byteAt`), so the memory at `AT_PHDR` is the parsed table
(`cell_phdr`) and the program counter is the reader's executable entry (`cell_entry`); and the
stack holds exactly `frameWords` from the stack pointer up (`word_frame`), with each pointer
leading to its string (`read_arg`, `read_env`, `read_execfn`, `read_platform`, `read_random`).
-/

namespace Concrete.NativeImage.LinuxEntry

open Concrete.NativeImage.Elf64

/-! ## Auxiliary vector tags (include/uapi/linux/auxvec.h, arch/*/include/uapi/asm/auxvec.h) -/

def AT_NULL : Nat := 0
def AT_IGNORE : Nat := 1
def AT_PHDR : Nat := 3
def AT_PHENT : Nat := 4
def AT_PHNUM : Nat := 5
def AT_PAGESZ : Nat := 6
def AT_BASE : Nat := 7
def AT_FLAGS : Nat := 8
def AT_ENTRY : Nat := 9
def AT_UID : Nat := 11
def AT_EUID : Nat := 12
def AT_GID : Nat := 13
def AT_EGID : Nat := 14
def AT_PLATFORM : Nat := 15
def AT_HWCAP : Nat := 16
def AT_CLKTCK : Nat := 17
def AT_SECURE : Nat := 23
def AT_RANDOM : Nat := 25
def AT_HWCAP2 : Nat := 26
def AT_RSEQ_FEATURE_SIZE : Nat := 27
def AT_RSEQ_ALIGN : Nat := 28
def AT_EXECFN : Nat := 31
def AT_SYSINFO_EHDR : Nat := 33
def AT_MINSIGSTKSZ : Nat := 51

/-! ## Architectures -/

/-- The Linux architectures the reader has profiles for. -/
inductive Arch where
  | x86_64
  | aarch64
  deriving DecidableEq, Repr

/-- `elf_check_arch`: `EM_X86_64` and `EM_AARCH64`. -/
def Arch.ofMachine : Nat → Option Arch
  | 62 => some .x86_64
  | 183 => some .aarch64
  | _ => none

/-- `ELF_PLATFORM`, without its NUL: `x86_64` and `aarch64` (little-endian arm64). -/
def Arch.platform : Arch → List UInt8
  | .x86_64 => [0x78, 0x38, 0x36, 0x5f, 0x36, 0x34]
  | .aarch64 => [0x61, 0x61, 0x72, 0x63, 0x68, 0x36, 0x34]

/-- `arch_align_stack` subtracts a random number below this bound (0 without randomization). -/
def Arch.alignRange (a : Arch) (page : Nat) : Nat :=
  match a with
  | .x86_64 => 8192
  | .aarch64 => page

/-! ## The launch -/

/-- A mapped vDSO (its data pages included): `[low, high)`, with its ELF header at `ehdr`. -/
structure Vdso where
  low : Nat
  high : Nat
  ehdr : Nat
  deriving DecidableEq, Repr

/-- The launch inputs the model uses (see the module comment). -/
structure Launch where
  argv : List (List UInt8)
  envp : List (List UInt8)
  execfn : List UInt8
  /-- The stack mapping's end (`vm_end`), page-aligned. -/
  stackTop : Nat
  /-- The stack mapping's start (`vm_start`) at the first instruction, page-aligned; fixed by
  `Admissible.provisioned`. -/
  stackLow : Nat
  /-- `RLIMIT_STACK`'s soft limit (`rlim_cur`) at `execve`. -/
  rlimitStack : Nat
  /-- `arch_align_stack`'s random offset in `create_elf_tables`. -/
  alignShift : Nat
  random : List UInt8
  hwcap : Nat
  hwcap2 : Nat
  uid : Nat
  euid : Nat
  gid : Nat
  egid : Nat
  secure : Bool
  minSigStackSize : Nat
  vdso : Option Vdso
  rseq : Bool
  deriving DecidableEq, Repr

namespace Launch

variable (l : Launch)

/-- The argument strings on the stack: an empty vector gets one empty string. -/
def args : List (List UInt8) := if l.argv = [] then [[]] else l.argv

def cstr (s : List UInt8) : List UInt8 := s ++ [0]

/-- The string area from `mm->arg_start` up: arguments, environment, file name. -/
def strings : List UInt8 := l.args.flatMap cstr ++ l.envp.flatMap cstr ++ cstr l.execfn

def argStart : Nat := l.stackTop - 8 - l.strings.length
def execfnAddr : Nat := l.stackTop - 8 - (l.execfn.length + 1)

/-- `p = arch_align_stack(p)` at the start of `create_elf_tables`. -/
def alignedTop : Nat := (l.argStart - l.alignShift) / 16 * 16

def platformAddr (a : Arch) : Nat := l.alignedTop - (a.platform.length + 1)
def randomAddr (a : Arch) : Nat := l.platformAddr a - 16

/-- The addresses of consecutive C strings starting at `start`. -/
def starts : Nat → List (List UInt8) → List Nat
  | _, [] => []
  | start, s :: rest => start :: starts (start + s.length + 1) rest

def argPtrs : List Nat := starts l.argStart l.args
def envPtrs : List Nat := starts (l.argStart + (l.args.flatMap cstr).length) l.envp

end Launch

/-! ## The stack's provisioning (see the module comment) -/

/-- `_STK_LIM`: 8 MiB. -/
def stkLim : Nat := 8 * 1024 * 1024

/-- `ARG_MAX` (include/uapi/linux/limits.h): 131072. -/
def argMax : Nat := 131072

/-- `stack_expand` in `setup_arg_pages` (fs/exec.c): the 128 KiB by which Linux grows the stack
mapping below the argument pages, unless `RLIMIT_STACK` clamps it. -/
def stackExpand : Nat := 131072

namespace Launch

variable (l : Launch)

/-- `bprm_stack_limits`' limit before the pointers: `min(_STK_LIM / 4 * 3, rlim_cur / 4)`, at least
`ARG_MAX`. -/
def argLimit : Nat := max (min (stkLim / 4 * 3) (l.rlimitStack / 4)) argMax

/-- The argument and environment pointers `bprm_stack_limits` reserves: at least one argument. -/
def ptrBytes : Nat := (max l.argv.length 1 + l.envp.length) * 8

/-- The stack mapping's start after the strings are copied: the page of the lowest string. -/
def argPagesLow (p : Profile) : Nat := l.argStart / p.pageSize * p.pageSize

/-- `setup_arg_pages`' growth below the mapping's end: `min(rlim_cur & PAGE_MASK, stack_size +
stack_expand)`. -/
def stackExpansion (p : Profile) : Nat :=
  min (l.rlimitStack / p.pageSize * p.pageSize) (l.stackTop - l.argPagesLow p + stackExpand)

/-- The stack mapping's start after `setup_arg_pages`: `expand_stack_locked` only grows it. -/
def provisionedLow (p : Profile) : Nat := min (l.argPagesLow p) (l.stackTop - l.stackExpansion p)

end Launch

/-! ## The auxiliary vector and the stack -/

/-- `ARCH_DLINFO`: x86-64 (arch/x86/include/asm/elf.h:334-340) and arm64
(arch/arm64/include/asm/elf.h:168-182). -/
def dlinfo (a : Arch) (l : Launch) : List (Nat × Nat) :=
  match a with
  | .x86_64 => (match l.vdso with | some v => [(AT_SYSINFO_EHDR, v.ehdr)] | none => []) ++
      [(AT_MINSIGSTKSZ, l.minSigStackSize)]
  | .aarch64 => [(AT_SYSINFO_EHDR, (l.vdso.map (·.ehdr)).getD 0)] ++
      (if l.minSigStackSize ≠ 0 then [(AT_MINSIGSTKSZ, l.minSigStackSize)] else [(AT_IGNORE, 0)])

/-- The auxiliary vector before `AT_NULL`, in `create_elf_tables`'s order (fs/binfmt_elf.c:239-276):
no interpreter (`AT_BASE` 0), no `BINPRM_FLAGS_PRESERVE_ARGV0` (`AT_FLAGS` 0) and no `AT_EXECFD`
(those come only from `binfmt_misc`), `CLOCKS_PER_SEC = USER_HZ = 100`, `sizeof(struct elf_phdr) =
56`, and with `CONFIG_RSEQ` the end offset (28) and alignment (32) of `struct rseq`. -/
def auxv (a : Arch) (p : Profile) (h : Headers) (l : Launch) : List (Nat × Nat) :=
  dlinfo a l ++
  [(AT_HWCAP, l.hwcap), (AT_PAGESZ, p.pageSize), (AT_CLKTCK, 100), (AT_PHDR, h.phdrAddress),
    (AT_PHENT, 56), (AT_PHNUM, h.phnum), (AT_BASE, 0), (AT_FLAGS, 0), (AT_ENTRY, h.entry),
    (AT_UID, l.uid), (AT_EUID, l.euid), (AT_GID, l.gid), (AT_EGID, l.egid),
    (AT_SECURE, if l.secure then 1 else 0), (AT_RANDOM, l.randomAddr a), (AT_HWCAP2, l.hwcap2),
    (AT_EXECFN, l.execfnAddr), (AT_PLATFORM, l.platformAddr a)] ++
  (if l.rseq then [(AT_RSEQ_FEATURE_SIZE, 28), (AT_RSEQ_ALIGN, 32)] else [])

/-- The words from the stack pointer up: `argc`, the argument pointers, a null word, the
environment pointers, a null word, the auxiliary vector and `AT_NULL`. -/
def frameWords (a : Arch) (p : Profile) (h : Headers) (l : Launch) : List Nat :=
  l.args.length :: (l.argPtrs ++ 0 :: (l.envPtrs ++ 0 ::
    ((auxv a p h l).flatMap (fun e => [e.1, e.2]) ++ [AT_NULL, 0])))

/-- `STACK_ROUND(sp, items)` after `STACK_ADD(p, ei_index)`. -/
def stackPointer (a : Arch) (p : Profile) (h : Headers) (l : Launch) : Nat :=
  (l.randomAddr a - 8 * (frameWords a p h l).length) / 16 * 16

/-- **The stack mapping's start at the first instruction**: `setup_arg_pages`' provisioning
(`Launch.provisionedLow`), grown by `create_elf_tables`' `find_extend_vma_locked` to the page of the
final stack pointer when that lies lower. -/
def mappingLow (a : Arch) (p : Profile) (h : Headers) (l : Launch) : Nat :=
  min (l.provisionedLow p) (stackPointer a p h l / p.pageSize * p.pageSize)

/-- The `n` little-endian bytes of `v` (modulo `256^n`). -/
def bytesLE : Nat → Nat → List UInt8
  | 0, _ => []
  | n + 1, v => UInt8.ofNat v :: bytesLE n (v / 256)

/-- The eight little-endian bytes of a 64-bit word. -/
def wordBytes (v : Nat) : List UInt8 := bytesLE 8 v

/-- The stack's bytes from the stack pointer to the top of the stack mapping. -/
def stackBytes (a : Arch) (p : Profile) (h : Headers) (l : Launch) : List UInt8 :=
  let sp := stackPointer a p h l
  let frame := (frameWords a p h l).flatMap wordBytes
  frame ++ List.replicate (l.randomAddr a - (sp + frame.length)) 0 ++ l.random ++
    Launch.cstr a.platform ++ List.replicate (l.argStart - l.alignedTop) 0 ++ l.strings ++
    List.replicate 8 0

/-! ## The memory map -/

/-- One byte of the address space at entry. Every mapped byte is readable (the reader refuses
unreadable segments; the stack is read-write). -/
inductive Cell where
  | unmapped
  | data (value : UInt8) (writable executable : Bool)
  /-- A vDSO byte: mapped, contents not modelled. -/
  | opaque
  deriving DecidableEq, Repr

/-- The state at the first instruction, apart from the ISA's registers. -/
structure EntryState where
  pc : Nat
  sp : Nat
  cell : Nat → Cell

def Vdso.contains (v : Vdso) (addr : Nat) : Bool := decide (v.low ≤ addr ∧ addr < v.high)

/-- The address space at entry: the stack where the launch maps it, else the vDSO, else the
segments as the reader loads them. For an accepted image under `Admissible`, every mapped segment
byte is its address's cell (`cell_of_byteAt`). -/
def cellAt (a : Arch) (p : Profile) (h : Headers) (get : Nat → Option UInt8) (l : Launch)
    (addr : Nat) : Cell :=
  if l.stackLow ≤ addr ∧ addr < l.stackTop then
    let sp := stackPointer a p h l
    .data (if addr < sp then 0 else (stackBytes a p h l).getD (addr - sp) 0) true false
  else if l.vdso.any (·.contains addr) then .opaque
  else match h.segmentAt p.pageSize addr with
    | some s => .data (s.loadedByte get p.pageSize addr) s.writable s.executable
    | none => .unmapped

def entryState (a : Arch) (p : Profile) (h : Headers) (get : Nat → Option UInt8) (l : Launch) :
    EntryState :=
  ⟨h.entry, stackPointer a p h l, cellAt a p h get l⟩

/-- The entry state of an accepted image under a launch. -/
def launch (img : Image) (a : Arch) (l : Launch) : EntryState :=
  entryState a img.profile img.headers img.get l

/-! ## Admissible launches -/

def maxArgStrlen (p : Profile) : Nat := 32 * p.pageSize

/-- A C string Linux copies: no NUL inside, at most `MAX_ARG_STRLEN` bytes with its NUL. -/
def stringOk (p : Profile) (s : List UInt8) : Bool := !s.contains 0 && decide (s.length + 1 ≤ maxArgStrlen p)

/-- The vDSO is page-aligned, nonempty, has its header address `ehdr` inside it, lies in the user
address range and overlaps neither the stack nor a segment's pages. -/
def vdsoOk (p : Profile) (h : Headers) (l : Launch) (v : Vdso) : Bool :=
  decide (v.low < v.high ∧ v.low % p.pageSize = 0 ∧ v.high % p.pageSize = 0 ∧ v.low ≤ v.ehdr ∧
    v.ehdr < v.high ∧ p.minAddress ≤ v.low ∧ v.high ≤ p.userLimit ∧
    (v.high ≤ l.stackLow ∨ l.stackTop ≤ v.low)) &&
  h.segments.all fun s => decide (s.pageEnd p.pageSize ≤ v.low ∨ v.high ≤ s.pageStart p.pageSize)

/-- The model requires a vDSO on arm64 and admits its absence on x86-64 (where Linux omits it
under `vdso=0`); a present vDSO must satisfy `vdsoOk`. -/
def vdsoAdmissible (a : Arch) (p : Profile) (h : Headers) (l : Launch) : Bool :=
  match l.vdso, a with
  | some v, _ => vdsoOk p h l v
  | none, .aarch64 => false
  | none, .x86_64 => true

/-- The layout and value conditions the model requires of a launch (see the module comment:
they omit some kernel limits and add `aboveSegments`). -/
structure Admissible (a : Arch) (p : Profile) (h : Headers) (l : Launch) : Prop where
  arch : Arch.ofMachine p.machine = some a
  /-- x86-64's `ELF_EXEC_PAGESIZE` is 4096 (arch/x86/include/asm/elf.h:231); arm64's is its
  `PAGE_SIZE`, the profile's. -/
  x86Page : a = .x86_64 → p.pageSize = 4096
  argv : l.argv.all (stringOk p) = true ∧ l.argv.length ≤ 0x7fffffff
  envp : l.envp.all (stringOk p) = true ∧ l.envp.length ≤ 0x7fffffff
  execfn : stringOk p l.execfn = true
  random : l.random.length = 16
  alignShift : l.alignShift < a.alignRange p.pageSize
  topAligned : l.stackTop % p.pageSize = 0
  topBelowLimit : l.stackTop ≤ p.userLimit
  lowAligned : l.stackLow % p.pageSize = 0
  /-- The strings and the alignment offset fit below the top. -/
  stringsFit : 8 + l.strings.length + l.alignShift ≤ l.stackTop
  /-- The words, the random bytes and the platform string fit above the stack's bottom
  (`find_extend_vma_locked` grows the mapping to cover the stack pointer). -/
  frameFits : l.stackLow + 8 * (frameWords a p h l).length + 16 + (a.platform.length + 1) ≤
    l.alignedTop
  /-- **The obligation: the stack lies above every segment's pages.** -/
  aboveSegments : h.segments.all (fun s => decide (s.pageEnd p.pageSize ≤ l.stackLow)) = true
  /-- `bprm_stack_limits` and `copy_strings`: the pointers fit in the limit, the strings in the rest.
  The file name counts: `bprm_stack_limits` sets `bprm->argmin` (fs/exec.c:494, :1922) before
  `copy_string_kernel` copies it (:1926), which refuses a string below `argmin` (:672). -/
  argsLimit : l.ptrBytes < l.argLimit ∧ l.strings.length ≤ l.argLimit - l.ptrBytes
  /-- `get_arg_page`'s growth below the first page is charged to `RLIMIT_STACK`. -/
  argPagesFit : l.stackTop - l.argPagesLow p ≤ max l.rlimitStack p.pageSize
  /-- **The stack mapping's start**: `setup_arg_pages` provisions it down to `provisionedLow`, and
  `create_elf_tables`' `find_extend_vma_locked` grows it to the stack pointer's page if lower. -/
  provisioned : l.stackLow = mappingLow a p h l
  /-- That last growth is charged to `RLIMIT_STACK`. -/
  growthFits : l.stackLow < l.provisionedLow p → l.stackTop - l.stackLow ≤ l.rlimitStack
  vdso : vdsoAdmissible a p h l = true
  values : l.hwcap < 2 ^ 64 ∧ l.hwcap2 < 2 ^ 64 ∧ l.minSigStackSize < 2 ^ 64 ∧ l.uid < 2 ^ 32 ∧
    l.euid < 2 ^ 32 ∧ l.gid < 2 ^ 32 ∧ l.egid < 2 ^ 32

instance (a : Arch) (p : Profile) (h : Headers) (l : Launch) : Decidable (Admissible a p h l) :=
  if hc : Arch.ofMachine p.machine = some a ∧ (a = .x86_64 → p.pageSize = 4096) ∧
      (l.argv.all (stringOk p) = true ∧ l.argv.length ≤ 0x7fffffff) ∧
      (l.envp.all (stringOk p) = true ∧ l.envp.length ≤ 0x7fffffff) ∧
      stringOk p l.execfn = true ∧ l.random.length = 16 ∧ l.alignShift < a.alignRange p.pageSize ∧
      l.stackTop % p.pageSize = 0 ∧ l.stackTop ≤ p.userLimit ∧ l.stackLow % p.pageSize = 0 ∧
      8 + l.strings.length + l.alignShift ≤ l.stackTop ∧
      l.stackLow + 8 * (frameWords a p h l).length + 16 + (a.platform.length + 1) ≤ l.alignedTop ∧
      h.segments.all (fun s => decide (s.pageEnd p.pageSize ≤ l.stackLow)) = true ∧
      (l.ptrBytes < l.argLimit ∧ l.strings.length ≤ l.argLimit - l.ptrBytes) ∧
      l.stackTop - l.argPagesLow p ≤ max l.rlimitStack p.pageSize ∧
      l.stackLow = mappingLow a p h l ∧
      (l.stackLow < l.provisionedLow p → l.stackTop - l.stackLow ≤ l.rlimitStack) ∧
      vdsoAdmissible a p h l = true ∧
      (l.hwcap < 2 ^ 64 ∧ l.hwcap2 < 2 ^ 64 ∧ l.minSigStackSize < 2 ^ 64 ∧ l.uid < 2 ^ 32 ∧
        l.euid < 2 ^ 32 ∧ l.gid < 2 ^ 32 ∧ l.egid < 2 ^ 32) then
    have ⟨h1, h0, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, p1, p2, p3, p4, h13, h14⟩ := hc
    isTrue ⟨h1, h0, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, p1, p2, p3, p4, h13, h14⟩
  else
    isFalse fun w => hc ⟨w.arch, w.x86Page, w.argv, w.envp, w.execfn, w.random, w.alignShift, w.topAligned,
      w.topBelowLimit, w.lowAligned, w.stringsFit, w.frameFits, w.aboveSegments, w.argsLimit,
      w.argPagesFit, w.provisioned, w.growthFits, w.vdso, w.values⟩


/-! ## Reading the entry memory -/

namespace EntryState

/-- The byte at `addr`, where it is a modelled byte (not unmapped, not the vDSO). -/
def byte (st : EntryState) (addr : Nat) : Option UInt8 :=
  match st.cell addr with
  | .data b _ _ => some b
  | .unmapped => none
  | .opaque => none

/-- The `n` bytes from `addr`, if all are modelled. -/
def read (st : EntryState) (addr : Nat) : Nat → Option (List UInt8)
  | 0 => some []
  | n + 1 => do
    let b ← st.byte addr
    let rest ← st.read (addr + 1) n
    pure (b :: rest)

/-- The little-endian 64-bit word at `addr`. -/
def word (st : EntryState) (addr : Nat) : Option Nat := (st.read addr 8).map leValue

end EntryState

/-! ## Words and strings as bytes -/

theorem bytesLE_length : ∀ n v, (bytesLE n v).length = n
  | 0, _ => rfl
  | n + 1, v => by simp [bytesLE, bytesLE_length n]

theorem leValue_bytesLE : ∀ n v, leValue (bytesLE n v) = v % 256 ^ n
  | 0, v => by simp [bytesLE, leValue, Nat.mod_one]
  | n + 1, v => by
    simp only [bytesLE, leValue, leValue_bytesLE n]
    rw [Nat.pow_succ, Nat.mul_comm (256 ^ n) 256, Nat.mod_mul]
    rfl

theorem leValue_wordBytes {v : Nat} (h : v < 2 ^ 64) : leValue (wordBytes v) = v := by
  unfold wordBytes
  rw [leValue_bytesLE, show (256 : Nat) ^ 8 = 2 ^ 64 by decide]
  exact Nat.mod_eq_of_lt h

theorem flatMap_wordBytes_length : ∀ ws : List Nat, (ws.flatMap wordBytes).length = 8 * ws.length
  | [] => rfl
  | w :: ws => by
    simp only [List.flatMap_cons, List.length_append, flatMap_wordBytes_length ws, wordBytes,
      bytesLE_length, List.length_cons]
    omega

/-- Word `j` of a word list, in its bytes. -/
theorem flatMap_wordBytes_at : ∀ (ws : List Nat) (t : List UInt8) (j : Nat) (hj : j < ws.length),
    ((ws.flatMap wordBytes ++ t).drop (8 * j)).take 8 = wordBytes ws[j]
  | [], _, _, hj => absurd hj (Nat.not_lt_zero _)
  | w :: ws, t, 0, _ => by
    simp only [List.flatMap_cons, Nat.mul_zero, List.drop_zero, List.append_assoc,
      List.getElem_cons_zero]
    exact List.take_left' (by simp [wordBytes, bytesLE_length])
  | w :: ws, t, j + 1, hj => by
    simp only [List.flatMap_cons, List.append_assoc, List.getElem_cons_succ]
    rw [show 8 * (j + 1) = (wordBytes w).length + 8 * j by simp [wordBytes, bytesLE_length]; omega,
      ← List.drop_drop, List.drop_left]
    exact flatMap_wordBytes_at ws t j (Nat.lt_of_succ_lt_succ hj)

theorem starts_length : ∀ (start : Nat) (ss : List (List UInt8)), (Launch.starts start ss).length = ss.length
  | _, [] => rfl
  | start, _ :: ss => by simp [Launch.starts, starts_length _ ss]

/-- The `i`-th start is `start` plus the bytes of the strings before it. -/
theorem starts_getElem : ∀ (start : Nat) (ss : List (List UInt8)) (i : Nat)
    (hi : i < (Launch.starts start ss).length),
    (Launch.starts start ss)[i] = start + ((ss.take i).flatMap Launch.cstr).length
  | _, [], _, hi => absurd hi (by simp [Launch.starts])
  | start, s :: ss, 0, _ => by simp [Launch.starts]
  | start, s :: ss, i + 1, hi => by
    simp only [Launch.starts, List.getElem_cons_succ, List.take_succ_cons, List.flatMap_cons,
      List.length_append, Launch.cstr, List.length_cons, List.length_nil]
    rw [starts_getElem _ ss i (by simp [Launch.starts] at hi; omega)]
    omega

/-- String `i` of a string list, with its NUL, in the concatenation. -/
theorem flatMap_cstr_at : ∀ (ss : List (List UInt8)) (t : List UInt8) (i : Nat) (hi : i < ss.length),
    ((ss.flatMap Launch.cstr ++ t).drop ((ss.take i).flatMap Launch.cstr).length).take
      (ss[i].length + 1) = ss[i] ++ [0]
  | [], _, _, hi => absurd hi (Nat.not_lt_zero _)
  | s :: ss, t, 0, _ => by
    simp only [List.take_zero, List.flatMap_nil, List.length_nil, List.drop_zero, List.flatMap_cons,
      List.getElem_cons_zero]
    rw [List.append_assoc]
    exact List.take_left' (by simp [Launch.cstr])
  | s :: ss, t, i + 1, hi => by
    have ih := flatMap_cstr_at ss t i (Nat.lt_of_succ_lt_succ hi)
    rw [List.take_succ_cons, List.flatMap_cons, List.flatMap_cons, List.length_append, List.append_assoc,
      ← List.drop_drop, List.drop_left]
    simpa using ih

/-! ## The stack layout -/

section Layout

variable {a : Arch} {p : Profile} {h : Headers} {l : Launch}

theorem strings_length (l : Launch) :
    l.strings.length = (l.args.flatMap Launch.cstr).length + (l.envp.flatMap Launch.cstr).length +
      (l.execfn.length + 1) := by
  simp [Launch.strings, Launch.cstr]
  omega

/-- The layout's addresses, bottom up: the stack pointer, the end of the words, the random bytes,
the platform string, the aligned top, the strings and the zero word at the top. -/
structure Layout (a : Arch) (p : Profile) (h : Headers) (l : Launch) : Prop where
  random : l.random.length = 16
  low_le_sp : l.stackLow ≤ stackPointer a p h l
  sp_aligned : stackPointer a p h l % 16 = 0
  frame_le : stackPointer a p h l + 8 * (frameWords a p h l).length ≤ l.randomAddr a
  random_platform : l.randomAddr a + 16 = l.platformAddr a
  platform_top : l.platformAddr a + (a.platform.length + 1) = l.alignedTop
  top_le_args : l.alignedTop ≤ l.argStart
  args_top : l.argStart + l.strings.length + 8 = l.stackTop

theorem layout (adm : Admissible a p h l) (wf : p.WellFormed) : Layout a p h l := by
  have fits := adm.frameFits
  have sfit := adm.stringsFit
  have page16 : p.pageSize % 16 = 0 := by
    rcases wf.pageSize with hp | hp | hp <;> rw [hp]
  have low16 : l.stackLow % 16 = 0 := by
    obtain ⟨k, hk⟩ := Nat.dvd_of_mod_eq_zero page16
    obtain ⟨m, hm⟩ := Nat.dvd_of_mod_eq_zero adm.lowAligned
    rw [hm, hk, Nat.mul_assoc]; simp
  have eArg : l.argStart = l.stackTop - 8 - l.strings.length := rfl
  have eTop : l.alignedTop = (l.argStart - l.alignShift) / 16 * 16 := rfl
  have ePlat : l.platformAddr a = l.alignedTop - (a.platform.length + 1) := rfl
  have eRand : l.randomAddr a = l.platformAddr a - 16 := rfl
  have eSp : stackPointer a p h l = (l.randomAddr a - 8 * (frameWords a p h l).length) / 16 * 16 := rfl
  have dTop := Nat.div_mul_le_self (l.argStart - l.alignShift) 16
  have dSp := Nat.div_mul_le_self (l.randomAddr a - 8 * (frameWords a p h l).length) 16
  refine ⟨adm.random, ?_, ?_, by omega, by omega, by omega, by omega, by omega⟩
  · rw [eSp]
    have hd : l.stackLow / 16 * 16 = l.stackLow := by omega
    calc l.stackLow = l.stackLow / 16 * 16 := hd.symm
      _ ≤ _ := Nat.mul_le_mul_right 16 (Nat.div_le_div_right (by omega))
  · rw [eSp]; exact Nat.mul_mod_left _ _

theorem stackBytes_length (lay : Layout a p h l) :
    stackPointer a p h l + (stackBytes a p h l).length = l.stackTop := by
  have := lay.frame_le; have := lay.random_platform; have := lay.platform_top
  have := lay.top_le_args; have := lay.args_top
  simp only [stackBytes, List.length_append, List.length_replicate, flatMap_wordBytes_length,
    Launch.cstr, List.length_cons, List.length_nil]
  have := lay.random
  omega

end Layout

/-! ## The provisioning premise -/

section Provision

variable {a : Arch} {p : Profile} {h : Headers} {l : Launch} {w : Nat}

/-- **Stack provisioning** (catalog id `P_stack_provision`): the stack mapping at the first
instruction (`mappingLow`: `setup_arg_pages`' provisioning grown to the stack pointer's page by
`create_elf_tables`) reaches `w` bytes below the entry stack pointer. Whether it does depends on the
stack rlimit and the sizes of the strings and the frame, which the image does not determine. -/
def StackProvision (a : Arch) (p : Profile) (h : Headers) (l : Launch) (w : Nat) : Prop :=
  mappingLow a p h l + w ≤ stackPointer a p h l

instance : Decidable (StackProvision a p h l w) := inferInstanceAs (Decidable (_ ≤ _))

/-- **The stack room an admissible launch provides**: under the provisioning premise the stack
mapping at the first instruction holds `w` bytes below the stack pointer. -/
theorem stackRoom_of_provision (adm : Admissible a p h l) (hp : StackProvision a p h l w) :
    l.stackLow + w ≤ stackPointer a p h l := by
  unfold StackProvision at hp
  rw [adm.provisioned]
  exact hp

/-- **When the provisioning premise holds**: the rlimit does not clamp `stack_expand`, the argument
pages lie `stack_expand` or more above address zero, and the frame below the argument pages and `w`
bytes fit in `stack_expand`. -/
theorem provision_of_limits
    (hr : l.stackTop - l.argPagesLow p + stackExpand ≤ l.rlimitStack / p.pageSize * p.pageSize)
    (hA : stackExpand ≤ l.argPagesLow p) (hw : l.argPagesLow p + w ≤ stackPointer a p h l + stackExpand) :
    StackProvision a p h l w := by
  have hA2 : l.argPagesLow p ≤ l.stackTop := by
    have := Nat.div_mul_le_self l.argStart p.pageSize
    have : l.argStart ≤ l.stackTop := by unfold Launch.argStart; omega
    unfold Launch.argPagesLow; omega
  have : mappingLow a p h l ≤ l.provisionedLow p := Nat.min_le_left _ _
  unfold Launch.provisionedLow Launch.stackExpansion at this
  rw [Nat.min_eq_right hr] at this
  unfold StackProvision
  omega

end Provision


/-! ## The stack's contents -/

section Stack

variable {a : Arch} {p : Profile} {h : Headers} {get : Nat → Option UInt8} {l : Launch}

/-- The stack's bytes, grouped from the right at each region the theorems read. -/
theorem stackBytes_eq (a : Arch) (p : Profile) (h : Headers) (l : Launch) :
    stackBytes a p h l = (frameWords a p h l).flatMap wordBytes ++
      (List.replicate (l.randomAddr a - (stackPointer a p h l + ((frameWords a p h l).flatMap wordBytes).length)) 0 ++
      (l.random ++ (Launch.cstr a.platform ++ (List.replicate (l.argStart - l.alignedTop) 0 ++
      (l.args.flatMap Launch.cstr ++ (l.envp.flatMap Launch.cstr ++ (Launch.cstr l.execfn ++
      List.replicate 8 0))))))) := by
  simp [stackBytes, Launch.strings, List.append_assoc]

theorem cellAt_stack {addr : Nat} (lo : l.stackLow ≤ addr) (hi : addr < l.stackTop) :
    cellAt a p h get l addr = .data (if addr < stackPointer a p h l then 0
      else (stackBytes a p h l).getD (addr - stackPointer a p h l) 0) true false := by
  simp [cellAt, lo, hi]

/-- **Below the stack pointer, the stack mapping reads zero.** -/
theorem cell_below_sp (lay : Layout a p h l) {addr : Nat} (lo : l.stackLow ≤ addr)
    (hi : addr < stackPointer a p h l) :
    (entryState a p h get l).cell addr = .data 0 true false := by
  have := stackBytes_length lay
  simp only [entryState]
  rw [cellAt_stack lo (by omega)]
  simp [hi]

theorem cell_stack (lay : Layout a p h l) {k : Nat} (hk : k < (stackBytes a p h l).length) :
    (entryState a p h get l).cell (stackPointer a p h l + k) = .data (stackBytes a p h l)[k] true false := by
  have := stackBytes_length lay; have := lay.low_le_sp
  simp only [entryState]
  rw [cellAt_stack (by omega) (by omega)]
  simp [show ¬(stackPointer a p h l + k < stackPointer a p h l) by omega, List.getD_eq_getElem?_getD,
    List.getElem?_eq_getElem hk]

theorem read_stack (lay : Layout a p h l) : ∀ (n o : Nat),
    (((stackBytes a p h l).drop o).take n).length = n →
    (entryState a p h get l).read (stackPointer a p h l + o) n =
      some (((stackBytes a p h l).drop o).take n)
  | 0, _, _ => by simp [EntryState.read]
  | n + 1, o, hlen => by
    have ho : o < (stackBytes a p h l).length := by
      simp only [List.length_take, List.length_drop] at hlen; omega
    have hrest := read_stack lay n (o + 1) (by
      simp only [List.length_take, List.length_drop] at hlen ⊢; omega)
    rw [List.drop_eq_getElem_cons ho, List.take_succ_cons]
    simp only [EntryState.read, EntryState.byte, cell_stack lay ho, Nat.add_assoc, hrest]
    rfl

/-- **The words from the stack pointer up are `frameWords`** (each modulo `2^64`; see
`word_frame` for the words themselves). -/
theorem word_frame_mod (lay : Layout a p h l) {j : Nat} (hj : j < (frameWords a p h l).length) :
    (entryState a p h get l).word (stackPointer a p h l + 8 * j) =
      some ((frameWords a p h l)[j] % 2 ^ 64) := by
  obtain ⟨rest, hrest⟩ : ∃ rest, stackBytes a p h l = (frameWords a p h l).flatMap wordBytes ++ rest :=
    ⟨_, stackBytes_eq a p h l⟩
  have hat := flatMap_wordBytes_at (frameWords a p h l) rest j hj
  rw [← hrest] at hat
  unfold EntryState.word
  rw [read_stack lay 8 (8 * j) (by rw [hat]; simp [wordBytes, bytesLE_length]), hat]
  simp only [Option.map_some, wordBytes, leValue_bytesLE]

/-- Where the strings start in the stack's bytes. -/
theorem stackBytes_drop_args (lay : Layout a p h l) :
    (stackBytes a p h l).drop (l.argStart - stackPointer a p h l) =
      l.args.flatMap Launch.cstr ++ (l.envp.flatMap Launch.cstr ++ (Launch.cstr l.execfn ++
        List.replicate 8 0)) := by
  have := lay.frame_le; have := lay.random_platform; have := lay.platform_top
  have := lay.top_le_args; have := lay.random
  have e : stackBytes a p h l = ((frameWords a p h l).flatMap wordBytes ++
      List.replicate (l.randomAddr a - (stackPointer a p h l + ((frameWords a p h l).flatMap wordBytes).length)) 0 ++
      l.random ++ Launch.cstr a.platform ++ List.replicate (l.argStart - l.alignedTop) 0) ++
      (l.strings ++ List.replicate 8 0) := by
    simp only [stackBytes, List.append_assoc]
  rw [e, List.drop_left' (by
    simp only [List.length_append, List.length_replicate, flatMap_wordBytes_length, Launch.cstr,
      List.length_cons, List.length_nil]
    omega)]
  simp [Launch.strings, List.append_assoc]


theorem sp_le_argStart (lay : Layout a p h l) : stackPointer a p h l ≤ l.argStart := by
  have := lay.frame_le; have := lay.random_platform; have := lay.platform_top; have := lay.top_le_args
  omega

theorem stackBytes_drop_random (lay : Layout a p h l) :
    (stackBytes a p h l).drop (l.randomAddr a - stackPointer a p h l) =
      l.random ++ (Launch.cstr a.platform ++ (List.replicate (l.argStart - l.alignedTop) 0 ++
        (l.args.flatMap Launch.cstr ++ (l.envp.flatMap Launch.cstr ++ (Launch.cstr l.execfn ++
        List.replicate 8 0))))) := by
  have := lay.frame_le
  rw [stackBytes_eq, ← List.append_assoc, List.drop_left' (by
    simp only [List.length_append, List.length_replicate, flatMap_wordBytes_length]; omega)]

/-- **`AT_RANDOM` points at the launch's 16 random bytes.** -/
theorem read_random (lay : Layout a p h l) :
    (entryState a p h get l).read (l.randomAddr a) 16 = some l.random := by
  have hat : ((stackBytes a p h l).drop (l.randomAddr a - stackPointer a p h l)).take 16 = l.random := by
    rw [stackBytes_drop_random lay]; exact List.take_left' lay.random
  have := lay.frame_le
  have e : l.randomAddr a = stackPointer a p h l + (l.randomAddr a - stackPointer a p h l) := by omega
  rw [e, read_stack lay _ _ (by rw [hat]; exact lay.random), hat]

/-- **`AT_PLATFORM` points at `ELF_PLATFORM` and its NUL.** -/
theorem read_platform (lay : Layout a p h l) :
    (entryState a p h get l).read (l.platformAddr a) (a.platform.length + 1) =
      some (a.platform ++ [0]) := by
  have hat : ((stackBytes a p h l).drop (l.randomAddr a - stackPointer a p h l + 16)).take
      (a.platform.length + 1) = a.platform ++ [0] := by
    rw [← List.drop_drop, stackBytes_drop_random lay, List.drop_left' lay.random]
    exact List.take_left' (by simp [Launch.cstr])
  have := lay.frame_le; have := lay.random_platform
  have e : l.platformAddr a = stackPointer a p h l + (l.randomAddr a - stackPointer a p h l + 16) := by
    omega
  rw [e, read_stack lay _ _ (by rw [hat]; simp), hat]

theorem argPtrs_length (l : Launch) : l.argPtrs.length = l.args.length := starts_length _ _
theorem envPtrs_length (l : Launch) : l.envPtrs.length = l.envp.length := starts_length _ _

/-- **Argument pointer `i` points at argument `i` and its NUL.** -/
theorem read_arg (lay : Layout a p h l) {i : Nat} (hi : i < l.args.length) :
    (entryState a p h get l).read (l.argPtrs[i]'(by rw [argPtrs_length]; exact hi))
      (l.args[i].length + 1) = some (l.args[i] ++ [0]) := by
  have hat := flatMap_cstr_at l.args (l.envp.flatMap Launch.cstr ++ (Launch.cstr l.execfn ++
    List.replicate 8 0)) i hi
  rw [← stackBytes_drop_args lay, List.drop_drop] at hat
  have hptr := starts_getElem l.argStart l.args i (by rw [starts_length]; exact hi)
  have := sp_le_argStart lay
  have e : l.argPtrs[i]'(by rw [argPtrs_length]; exact hi) = stackPointer a p h l +
      (l.argStart - stackPointer a p h l + ((l.args.take i).flatMap Launch.cstr).length) := by
    unfold Launch.argPtrs; rw [hptr]; omega
  rw [e, read_stack lay _ _ (by rw [hat]; simp), hat]

/-- **Environment pointer `i` points at environment string `i` and its NUL.** -/
theorem read_env (lay : Layout a p h l) {i : Nat} (hi : i < l.envp.length) :
    (entryState a p h get l).read (l.envPtrs[i]'(by rw [envPtrs_length]; exact hi))
      (l.envp[i].length + 1) = some (l.envp[i] ++ [0]) := by
  have hd : (stackBytes a p h l).drop (l.argStart - stackPointer a p h l +
      (l.args.flatMap Launch.cstr).length) =
      l.envp.flatMap Launch.cstr ++ (Launch.cstr l.execfn ++ List.replicate 8 0) := by
    rw [← List.drop_drop, stackBytes_drop_args lay, List.drop_left]
  have hat := flatMap_cstr_at l.envp (Launch.cstr l.execfn ++ List.replicate 8 0) i hi
  rw [← hd, List.drop_drop] at hat
  have hptr := starts_getElem (l.argStart + (l.args.flatMap Launch.cstr).length) l.envp i
    (by rw [starts_length]; exact hi)
  have := sp_le_argStart lay
  have e : l.envPtrs[i]'(by rw [envPtrs_length]; exact hi) = stackPointer a p h l +
      (l.argStart - stackPointer a p h l + (l.args.flatMap Launch.cstr).length +
        ((l.envp.take i).flatMap Launch.cstr).length) := by
    unfold Launch.envPtrs; rw [hptr]; omega
  rw [e, read_stack lay _ _ (by rw [hat]; simp), hat]

/-- **`AT_EXECFN` points at the file name and its NUL.** -/
theorem read_execfn (lay : Layout a p h l) :
    (entryState a p h get l).read l.execfnAddr (l.execfn.length + 1) = some (l.execfn ++ [0]) := by
  have hat : ((stackBytes a p h l).drop (l.argStart - stackPointer a p h l +
      (l.args.flatMap Launch.cstr).length + (l.envp.flatMap Launch.cstr).length)).take
      (l.execfn.length + 1) = l.execfn ++ [0] := by
    rw [← List.drop_drop, ← List.drop_drop, stackBytes_drop_args lay, List.drop_left, List.drop_left]
    exact List.take_left' (by simp [Launch.cstr])
  have := sp_le_argStart lay; have := lay.args_top; have := strings_length l
  have e : l.execfnAddr = stackPointer a p h l + (l.argStart - stackPointer a p h l +
      (l.args.flatMap Launch.cstr).length + (l.envp.flatMap Launch.cstr).length) := by
    unfold Launch.execfnAddr; omega
  rw [e, read_stack lay _ _ (by rw [hat]; simp), hat]

end Stack

/-! ## The auxiliary vector -/

/-- **The auxiliary vector carries the reader's headers**: a lookup by tag (what a C library's
start-up code does with it) finds `AT_PHDR` at the reader's `phdrAddress`, `AT_PHENT` 56,
`AT_PHNUM` the header count, `AT_PAGESZ` the profile's page size, `AT_ENTRY` the entry point,
`AT_BASE` 0 (no interpreter), and `AT_RANDOM`, `AT_EXECFN` and `AT_PLATFORM` at their strings. -/
theorem auxv_lookup (a : Arch) (p : Profile) (h : Headers) (l : Launch) :
    (auxv a p h l).lookup AT_PHDR = some h.phdrAddress ∧ (auxv a p h l).lookup AT_PHENT = some 56 ∧
    (auxv a p h l).lookup AT_PHNUM = some h.phnum ∧ (auxv a p h l).lookup AT_PAGESZ = some p.pageSize ∧
    (auxv a p h l).lookup AT_ENTRY = some h.entry ∧ (auxv a p h l).lookup AT_BASE = some 0 ∧
    (auxv a p h l).lookup AT_RANDOM = some (l.randomAddr a) ∧
    (auxv a p h l).lookup AT_EXECFN = some l.execfnAddr ∧
    (auxv a p h l).lookup AT_PLATFORM = some (l.platformAddr a) := by
  cases a <;> cases hv : l.vdso <;> by_cases hm : l.minSigStackSize = 0 <;>
    simp [auxv, dlinfo, hv, hm, List.lookup_cons, AT_PHDR, AT_PHENT, AT_PHNUM, AT_PAGESZ, AT_ENTRY, AT_BASE,
      AT_RANDOM, AT_EXECFN, AT_PLATFORM, AT_SYSINFO_EHDR, AT_MINSIGSTKSZ, AT_IGNORE, AT_HWCAP,
      AT_CLKTCK, AT_FLAGS, AT_UID, AT_EUID, AT_GID, AT_EGID, AT_SECURE, AT_HWCAP2]

/-- Each tag present in `auxv` occurs once and none is `AT_NULL`, so a lookup is unambiguous;
`frameWords` appends the terminating `AT_NULL` pair. -/
theorem auxv_tags (a : Arch) (p : Profile) (h : Headers) (l : Launch) :
    ((auxv a p h l).map Prod.fst).Nodup ∧ AT_NULL ∉ (auxv a p h l).map Prod.fst := by
  cases a <;> cases hv : l.vdso <;> by_cases hm : l.minSigStackSize = 0 <;> cases hr : l.rseq <;>
    simp [auxv, dlinfo, hv, hm, hr, AT_NULL, AT_IGNORE, AT_PHDR, AT_PHENT, AT_PHNUM, AT_PAGESZ,
      AT_BASE, AT_FLAGS, AT_ENTRY, AT_UID, AT_EUID, AT_GID, AT_EGID, AT_PLATFORM, AT_HWCAP,
      AT_CLKTCK, AT_SECURE, AT_RANDOM, AT_HWCAP2, AT_RSEQ_FEATURE_SIZE, AT_RSEQ_ALIGN, AT_EXECFN,
      AT_SYSINFO_EHDR, AT_MINSIGSTKSZ]

/-! ## The entry state of an accepted image -/

section ImageEntry

variable {p : Profile} {bytes : ByteArray} {img : Image} {a : Arch} {l : Launch}

theorem launch_eq (ok : parse p bytes = .ok img) :
    launch img a l = entryState a p img.headers img.get l := by
  rw [launch, (parse_headers ok).2.2]

theorem vdsoOk_of_some {h : Headers} (adm : Admissible a p h l) {v : Vdso} (hv : l.vdso = some v) :
    vdsoOk p h l v = true := by
  have := adm.vdso
  cases a <;> simpa [vdsoAdmissible, hv] using this

/-- **Inside a segment's pages the entry memory is the reader's loaded segment**: the stack lies
above every segment (`Admissible.aboveSegments`) and the vDSO overlaps none (`vdsoOk`). -/
theorem cell_segment (ok : parse p bytes = .ok img) (adm : Admissible a p img.headers l)
    {s : Segment} (hs : s ∈ img.segments) {addr : Nat} (hc : s.pagesContain p.pageSize addr = true) :
    (launch img a l).cell addr = .data (s.loadedByte img.get p.pageSize addr) s.writable s.executable := by
  have hp := (parse_headers ok).2.2
  have hpage : img.page = p.pageSize := by simp [Image.page, hp]
  have hrange : s.pageStart p.pageSize ≤ addr ∧ addr < s.pageEnd p.pageSize := by
    simpa [Segment.pagesContain] using hc
  have habove : s.pageEnd p.pageSize ≤ l.stackLow := by
    have := adm.aboveSegments
    simp only [List.all_eq_true, decide_eq_true_eq] at this
    exact this s hs
  have hvdso : l.vdso.any (·.contains addr) = false := by
    cases hv : l.vdso with
    | none => rfl
    | some v =>
      have hok := vdsoOk_of_some adm hv
      simp only [vdsoOk, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq] at hok
      have := hok.2 s hs
      simp only [Option.any_some, Vdso.contains, decide_eq_false_iff_not]
      omega
  have hat : img.headers.segmentAt p.pageSize addr = some s := by
    have := (segmentAt_eq_some_iff ok).mpr ⟨hs, hpage ▸ hc⟩
    change img.headers.segmentAt img.page addr = some s at this
    rwa [hpage] at this
  rw [launch_eq ok]
  simp only [entryState, cellAt, hvdso, hat]
  split
  · exfalso; omega
  · rfl

/-- **Every byte the image maps is at its address at entry**, with the permissions of the segment
the reader finds there. -/
theorem cell_of_byteAt (ok : parse p bytes = .ok img) (adm : Admissible a p img.headers l)
    {addr : Nat} {b : UInt8} (hb : img.byteAt addr = some b) :
    ∃ s, img.segmentAt addr = some s ∧ (launch img a l).cell addr = .data b s.writable s.executable := by
  have hp := (parse_headers ok).2.2
  rw [Image.byteAt_def] at hb
  cases hat : img.segmentAt addr with
  | none => simp [hat] at hb
  | some s =>
    simp only [hat, Option.map_some, Option.some.injEq] at hb
    have ⟨hs, hc⟩ := (segmentAt_eq_some_iff ok).mp hat
    have hpage : img.page = p.pageSize := by simp [Image.page, hp]
    refine ⟨s, rfl, ?_⟩
    rw [cell_segment ok adm hs (hpage ▸ hc), ← hb, hpage]

/-- **The program counter is the reader's entry point**, mapped executable, holding the file's
byte there. -/
theorem cell_entry (ok : parse p bytes = .ok img) (adm : Admissible a p img.headers l) :
    (launch img a l).pc = img.entry ∧
      ∃ s ∈ img.segments, ∃ hb : s.fileOffset + (img.entry - s.address) < bytes.size,
        ∃ w, (launch img a l).cell img.entry = .data bytes[s.fileOffset + (img.entry - s.address)] w true := by
  refine ⟨rfl, ?_⟩
  obtain ⟨s, hs, hb, hcode⟩ := entry_fetch ok
  have ⟨hx, hbyte⟩ := codeByte_some hcode
  obtain ⟨s', hat, hcell⟩ := cell_of_byteAt ok adm hbyte
  have hx' : s'.executable = true := by
    rw [Image.executableAt_def, hat] at hx; simpa using hx
  exact ⟨s, hs, hb, s'.writable, hx' ▸ hcell⟩

/-- **The memory at `AT_PHDR` holds the program-header table the reader parsed**, and `AT_PHDR`
is the kernel's choice (`parse_phdrAddress`). -/
theorem cell_phdr (ok : parse p bytes = .ok img) (adm : Admissible a p img.headers l)
    {k : Nat} (hk : k < img.headers.phnum * 56) :
    ∃ hb : img.headers.phoff + k < bytes.size, ∃ w x,
      (launch img a l).cell (img.headers.phdrAddress + k) = .data bytes[img.headers.phoff + k] w x := by
  obtain ⟨hb, hbyte, -⟩ := parse_phdr_bytes ok hk
  obtain ⟨s, -, hcell⟩ := cell_of_byteAt ok adm hbyte
  exact ⟨hb, s.writable, s.executable, hcell⟩

/-- Outside the stack, the vDSO and the image's pages, nothing is mapped. -/
theorem cell_unmapped (ok : parse p bytes = .ok img) {addr : Nat}
    (hstack : ¬(l.stackLow ≤ addr ∧ addr < l.stackTop)) (hvdso : l.vdso.any (·.contains addr) = false)
    (hnone : img.byteAt addr = none) :
    (launch img a l).cell addr = .unmapped := by
  have hp := (parse_headers ok).2.2
  have hseg : img.headers.segmentAt p.pageSize addr = none := by
    rw [Image.byteAt_def, Option.map_eq_none_iff] at hnone
    change img.headers.segmentAt img.page addr = none at hnone
    simpa [Image.page, hp] using hnone
  rw [launch_eq ok]
  simp only [entryState, cellAt, hvdso, hseg]
  split
  · exact absurd ‹_› hstack
  · rfl

/-- An address in a segment's pages is below the profile's user limit. -/
theorem lt_userLimit_of_segmentAt (ok : parse p bytes = .ok img) {addr : Nat} {s : Segment}
    (hat : img.segmentAt addr = some s) : addr < p.userLimit := by
  have ⟨hs, hc⟩ := (segmentAt_eq_some_iff ok).mp hat
  have v := parse_segment_valid ok s hs
  have hp := (parse_headers ok).2.2
  simp only [Segment.pagesContain, Image.page, hp, decide_eq_true_eq] at hc
  exact Nat.lt_of_lt_of_le hc.2 v.belowLimit

theorem starts_bounds : ∀ (start : Nat) (ss : List (List UInt8)), ∀ x ∈ Launch.starts start ss,
    start ≤ x ∧ x < start + (ss.flatMap Launch.cstr).length
  | _, [], _, hx => absurd hx (by simp [Launch.starts])
  | start, s :: ss, x, hx => by
    simp only [Launch.starts, List.mem_cons] at hx
    simp only [List.flatMap_cons, List.length_append, Launch.cstr, List.length_cons, List.length_nil]
    rcases hx with rfl | hx
    · omega
    · have := starts_bounds (start + s.length + 1) ss x hx
      omega

/-- Every word of the frame fits 64 bits: counts are below `2^31`, addresses below the user limit,
and the kernel's values below their C types' bounds. -/
theorem frameWords_lt (ok : parse p bytes = .ok img) (adm : Admissible a p img.headers l) :
    ∀ w ∈ frameWords a p img.headers l, w < 2 ^ 64 := by
  have wf := parse_profile ok
  have lay := layout adm wf
  have below := wf.below64
  have top := adm.topBelowLimit
  have hargs := lay.args_top
  have hstr := strings_length l
  have hsp := sp_le_argStart lay
  have := lay.frame_le; have := lay.random_platform; have := lay.platform_top; have := lay.top_le_args
  have ⟨hw1, hw2, hw3, hu1, hu2, hu3, hu4⟩ := adm.values
  have hpage : p.pageSize < 2 ^ 64 := by rcases wf.pageSize with h | h | h <;> rw [h] <;> decide
  have hphnum : img.headers.phnum < 2 ^ 64 := by have := (parse_phnum ok).2.1; omega
  have hphdr : img.headers.phdrAddress < 2 ^ 64 := by
    obtain ⟨_, hbyte, -⟩ := parse_phdr_bytes ok (k := 0) (by have := (parse_phnum ok).1; omega)
    rw [Nat.add_zero, Image.byteAt_def] at hbyte
    cases hat : img.segmentAt img.headers.phdrAddress with
    | none => simp [hat] at hbyte
    | some s => have := lt_userLimit_of_segmentAt ok hat; omega
  have hentry : img.headers.entry < 2 ^ 64 := by
    have hx := entry_executable ok
    rw [Image.executableAt_def] at hx
    cases hat : img.segmentAt img.entry with
    | none => simp [hat] at hx
    | some s => have := (lt_userLimit_of_segmentAt ok hat : img.headers.entry < p.userLimit); omega
  have hargc : l.args.length < 2 ^ 64 := by
    have := adm.argv.2
    unfold Launch.args; split <;> simp <;> omega
  have hvdso : ∀ v, l.vdso = some v → v.ehdr < 2 ^ 64 := by
    intro v hv
    have hok := vdsoOk_of_some adm hv
    simp only [vdsoOk, Bool.and_eq_true, decide_eq_true_eq] at hok
    omega
  have hargp : ∀ x ∈ l.argPtrs, x < 2 ^ 64 := fun x hx => by
    have := starts_bounds _ _ x hx; omega
  have henvp : ∀ x ∈ l.envPtrs, x < 2 ^ 64 := fun x hx => by
    have := starts_bounds _ _ x hx; omega
  have hrand : l.randomAddr a < 2 ^ 64 := by omega
  have hplat : l.platformAddr a < 2 ^ 64 := by omega
  have hexec : l.execfnAddr < 2 ^ 64 := by unfold Launch.execfnAddr; omega
  have hsec : (if l.secure = true then 1 else 0 : Nat) < 2 ^ 64 := by split <;> decide
  have haux : ∀ e ∈ auxv a p img.headers l, e.1 < 2 ^ 64 ∧ e.2 < 2 ^ 64 := by
    cases a <;> cases hv : l.vdso <;> by_cases hm : l.minSigStackSize = 0 <;> cases hr : l.rseq <;>
      simp [auxv, dlinfo, hv, hm, hr, hw1, hw2, hw3, hpage, hphnum, hphdr, hentry, hrand, hplat,
        hexec, hsec, hvdso, AT_IGNORE, AT_PHDR, AT_PHENT, AT_PHNUM, AT_PAGESZ, AT_BASE, AT_FLAGS, AT_ENTRY,
        AT_UID, AT_EUID, AT_GID, AT_EGID, AT_PLATFORM, AT_HWCAP, AT_CLKTCK, AT_SECURE, AT_RANDOM,
        AT_HWCAP2, AT_RSEQ_FEATURE_SIZE, AT_RSEQ_ALIGN, AT_EXECFN, AT_SYSINFO_EHDR, AT_MINSIGSTKSZ] <;>
      omega
  intro w hw
  simp only [frameWords, List.mem_cons, List.mem_append, List.mem_flatMap, List.mem_nil_iff, or_false,
    AT_NULL] at hw
  rcases hw with rfl | hw | rfl | hw | rfl | ⟨e, he, hw⟩ | rfl | rfl
  · exact hargc
  · exact hargp _ hw
  · decide
  · exact henvp _ hw
  · decide
  · have := haux e he; rcases hw with rfl | rfl | hw <;> simp_all
  · decide
  · decide


/-- **The stack holds `frameWords` from the stack pointer up**: `argc`, the argument pointers, a
null word, the environment pointers, a null word, the auxiliary vector and `AT_NULL`, each as a
little-endian 64-bit word. -/
theorem word_frame (ok : parse p bytes = .ok img) (adm : Admissible a p img.headers l) {j : Nat}
    (hj : j < (frameWords a p img.headers l).length) :
    (launch img a l).word ((launch img a l).sp + 8 * j) = some (frameWords a p img.headers l)[j] := by
  have lay := layout adm (parse_profile ok)
  rw [launch_eq ok, show (entryState a p img.headers img.get l).sp = stackPointer a p img.headers l from rfl,
    word_frame_mod lay hj, Nat.mod_eq_of_lt (frameWords_lt ok adm _ (List.getElem_mem hj))]

/-- **`argc` is at the stack pointer**: the number of arguments on the stack (one for an empty
argument vector). -/
theorem word_argc (ok : parse p bytes = .ok img) (adm : Admissible a p img.headers l) :
    (launch img a l).word (launch img a l).sp = some l.args.length := by
  have := word_frame ok adm (j := 0) (by simp [frameWords])
  simpa [frameWords] using this

/-- **The stack pointer**: 16-byte aligned, inside the stack mapping, above every segment. -/
theorem launch_sp (ok : parse p bytes = .ok img) (adm : Admissible a p img.headers l) :
    (launch img a l).sp % 16 = 0 ∧ l.stackLow ≤ (launch img a l).sp ∧
      (launch img a l).sp < l.stackTop ∧
      ∀ s ∈ img.segments, s.pageEnd p.pageSize ≤ (launch img a l).sp := by
  have lay := layout adm (parse_profile ok)
  have := stackBytes_length lay; have := lay.low_le_sp; have := lay.frame_le
  have := lay.random_platform; have := lay.platform_top; have := lay.top_le_args
  have := lay.args_top
  have habove := adm.aboveSegments
  simp only [List.all_eq_true, decide_eq_true_eq] at habove
  rw [launch_eq ok]
  refine ⟨lay.sp_aligned, lay.low_le_sp, by simp only [entryState]; omega, fun s hs => ?_⟩
  exact Nat.le_trans (habove s hs) lay.low_le_sp

end ImageEntry

end Concrete.NativeImage.LinuxEntry
