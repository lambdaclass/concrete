import Concrete.NativeImage.Arm64Run
import Concrete.NativeImage.Arm64Fidelity
import Concrete.NativeImage.Census
import ConcreteChecks.NativeImage.EntryControls
import ConcreteChecks.NativeImage.Corpus
import ConcreteChecks.Exhaustive.Harness

/-!
# Differential conformance of the vendored AArch64 model against a processor (R-0746)

Test tooling for premise `P_isa_aarch64` (`Concrete.NativeImage.Arm64Fidelity`): nothing here is
trusted by a theorem, and agreement is test evidence, never a proof.

**The subset is the census's, decided by encoding fields.** `subsetOf` reads the reachable
encoding forms of the slice-0 corpus images through the census (`Census.census`, the classifier
`Census.AArch64.classify`, which is census tooling, not the vendored decoder), refuses a corpus word
that is not an image word of those forms (`imageWord`: in `Arm64Fidelity.inSubset`, or the
process-model `svc #0` or UDF), and takes one corpus word of each form as its template. A form's
free bits are the bits whose single flip keeps the census form (`freeMask`); a random word of the
form randomizes them and is kept only if the generator's rule (`admission`) admits it: it is still
an image word of that form, decided by encoding fields. The rule is handed the model under test
and ignores it: nothing in the generator asks a decoder, so a word the model's decoder refuses is
generated all the same, and its vector is a mismatch. The decoder-bug control checks exactly this
(`Mutation.refuseRotatedLogicalImm`, planted in the model's decoder): the generator's vectors for
the bugged model are the recorded ones and the bug is reported on them, while a generator that
admits candidates through the model's decoder (`admitByDecoder`, round 1's rule) never generates a
refused word and misses the bug. Every word of a generated image, harness included, must be an image
word (`Vector.check`), so a form the census does not list never runs, and a corpus form with no
unit rule (`Kind.ofForm`) fails generation.

**A vector** is one static, no-libc aarch64-linux ELF (`Vector.elf`): a text segment holding the
prologue, the block and the epilogue, and a data segment holding a 512-byte memory window, the
dump area and the initial-value table. The prologue points `SP` into the window (`adrp`, `add`),
sets `NZCV` with one random flag-setting word of the subset applied to two table values, and loads
`X0`–`X30` from the table. The block is a sequence of units (`Piece`): plain data-processing words;
loads and stores based on `SP` or on a register an `adr` points into the window; forward branches
(`b`, `b.cond`, `cbz`, `tbz`) to a later unit or the epilogue; a call (`bl` over a `b`, a body,
`ret x30`); a frame (`sub sp, sp, #16k`, a body, `add sp, sp, #16k`); and a `write(1, window, n)`.
The epilogue stores `X0`–`X30`, `SP` and the four flags (`csinc`) next to the window and writes
window and dump with one `write(1, …)`, then calls `exit_group(status)` or executes a `udf` (a
vector whose process ends with `SIGILL`).

Only forward control flow, balanced frames and window-relative addresses are generated, so every
vector terminates and makes no data-access or fetch fault: faults are outside the premise.
Registers are never reserved; only `SP` (frames only) and, in a call body, `X30` are kept from
being written, by the destination field and its class's reading of register 31 (`writesSp`).

**The model side** runs the checker's own route on the vector's bytes: the ELF reader
(`Elf64.parse`), the launch (`LinuxEntry.launch` under `EntryControls.armLaunch`, which must be
admissible), `Arm64Svc.ofEntry`, then `Arm64Run.next` under `.full` (`modelRun`; `nextWith`, the
same step with its decoder a parameter, is `next` for the vendored decoder by definition), recording
the covered state (`Arm64Fidelity.observe`) and the window bytes when the program counter first
reaches the epilogue, the block words executed before it (coverage is counted on executed block
words), and the process's stdout, stderr and end. The processor's observation is the process's
stdout (the bytes the block wrote, then the window and the dump) and end. `PC` is not compared as
a value: the model's run must reach the epilogue's address (an epilogue-reachability check), and the
state there is compared with the processor's dump, written by the epilogue (a final-state
comparison). A wrong branch inside the block that reconverges before the epilogue with the same
final state is not detected. `compareVector` (and `compareImage` for a corpus image) reports each
difference by component (registers, flags, `SP`, window bytes, bytes written before the dump,
stderr, termination). The planted mutations (`Mutation`) run the same comparison with the model
altered: each must report a mismatch.

**Recordings** (`Recording`) have one canonical layout, which `Recording.parse` enforces.
-/

namespace ConcreteChecks.NativeImage.IsaConformance

open Arm64
open Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.Arm64Svc
open Concrete.NativeImage.Arm64Run Concrete.NativeImage.Arm64Fidelity
open ConcreteChecks.NativeImage.Corpus (hexBytes)

/-! ## A seeded generator -/

/-- SplitMix64. -/
structure Rng where
  state : UInt64

def Rng.next (g : Rng) : UInt64 × Rng :=
  let s := g.state + 0x9e3779b97f4a7c15
  let z := (s ^^^ (s >>> 30)) * 0xbf58476d1ce4e5b9
  let z := (z ^^^ (z >>> 27)) * 0x94d049bb133111eb
  (z ^^^ (z >>> 31), ⟨s⟩)

/-- The generator of vector `index` of seed `seed`: each vector regenerates on its own. -/
def Rng.ofVector (seed index : Nat) : Rng :=
  (Rng.next ⟨(Rng.next ⟨UInt64.ofNat seed⟩).1 + UInt64.ofNat index⟩).2

/-- A number below `n` (`0` when `n = 0`). -/
def Rng.below (g : Rng) (n : Nat) : Nat × Rng :=
  let (x, g) := g.next
  (if n = 0 then 0 else x.toNat % n, g)

abbrev Gen := StateM Rng

def below (n : Nat) : Gen Nat := modifyGet fun g => g.below n
def word64 : Gen Nat := modifyGet fun g => let (x, g) := g.next; (x.toNat, g)

/-- A 64-bit value, edge values (`0`, `1`, all ones, the sign bits, the 32-bit edges) with
probability 1/4. -/
def value64 : Gen Nat := do
  if (← below 4) = 0 then
    let edges := [0, 1, 2 ^ 64 - 1, 2 ^ 63, 2 ^ 63 - 1, 2 ^ 32 - 1, 2 ^ 31, 2 ^ 31 - 1, 2 ^ 32]
    return edges.getD (← below edges.length) 0
  else word64

/-! ## Encoding fields -/

/-- `w` with bits `lo .. lo + width - 1` replaced by `v`. -/
def setField (w lo width v : Nat) : Nat :=
  let m := 2 ^ width
  w - (w / 2 ^ lo % m) * 2 ^ lo + (v % m) * 2 ^ lo

def bit (w i : Nat) : Bool := w / 2 ^ i % 2 = 1

/-! ## The subset, from the census -/

/-- One census form of the subset: a corpus word of it and its free bits. -/
structure Form where
  name : String
  template : Nat
  free : Nat

/-- The bits whose single flip keeps `w`'s census form. -/
def freeMask (form : String) (w : Nat) : Nat :=
  (List.range 32).foldl (fun m i =>
    let flipped := if bit w i then w - 2 ^ i else w + 2 ^ i
    if Census.AArch64.classify flipped == some form then m + 2 ^ i else m) 0

/-- A word of the process model a vector may hold, outside the premise's subset: `svc #0`
(`write`, `exit_group`) or a UDF word, of a census form in `forms`. Decided by the census
classifier, not by the vendored decoder. -/
def processWord (forms : List String) (w : Nat) : Bool :=
  match Census.AArch64.classify w with
  | some form => forms.contains form && (form == "udf" || w == 0xd4000001)
  | none => false

/-- A word a vector image may hold: in the premise's subset (`Arm64Fidelity.inSubset`) or a
process-model word (`processWord`). -/
def imageWord (forms : List String) (w : Nat) : Bool :=
  inSubset forms (BitVec.ofNat 32 w) || processWord forms w

/-- The reachable words of an accepted image, with their census forms. -/
def reachableWords (bytes : ByteArray) : Except String (List (String × Nat)) := do
  let img ← (parse aarch64Linux bytes).mapError (s!"the reader refuses a corpus image: {repr ·}")
  let c ← (Census.census .aarch64Linux bytes).mapError (s!"the census refuses a corpus image: {repr ·}")
  return c.code.flatMap fun code => code.insns.filterMap fun i =>
    if c.reach.reachable.contains i.address then
      (Census.AArch64.word (Census.codeGet img code.segment) i.address).map (i.form, ·)
    else none

/-- **The subset**: the reachable census forms of the corpus images, in order of first
occurrence, each with its first reachable word as template. Every reachable corpus word must be
an image word of these forms (`imageWord`): a corpus word the premise's encoding rules do not
vet is refused, never dropped. -/
def subsetOf (images : List ByteArray) : Except String (List Form) := do
  let words := (← images.mapM reachableWords).flatten
  let names := words.foldl (fun acc (name, _) => if acc.contains name then acc else acc ++ [name]) []
  for (name, w) in words do
    unless imageWord names w do
      throw s!"the corpus word {Census.AArch64.hex8 w} of form `{name}` is neither in the premise's subset nor a process-model word"
  return names.filterMap fun name =>
    (words.find? (·.1 == name)).map fun (_, w) => ⟨name, w, freeMask name w⟩

def formNames (forms : List Form) : List String := forms.map (·.name)

/-! ## Planted changes of the model -/

/-- A planted change of the model, for the controls. -/
inductive Mutation where
  | none
  /-- After a flag-setting subtraction (`subs`, `cmp`), `C` is inverted. -/
  | subsCarry
  /-- A decoder bug, planted in the model's decoder (`Mutation.decode`): it refuses every
  logical-immediate word with a nonzero rotation (`immr ≠ 0`), a legal encoding of the subset. -/
  | refuseRotatedLogicalImm
  deriving DecidableEq, Repr

def isSubs : Instr → Bool
  | .addSubImm _ .SUBS .. | .addSubShift _ .SUBS .. | .addSubExt _ .SUBS .. => true
  | _ => false

/-- The words the planted decoder bug refuses (`refuseRotatedLogicalImm`). -/
def refusedByBug (w : Nat) : Bool :=
  ((Census.AArch64.classify w).map formClass) == some "logical.imm" && Census.AArch64.bits w 21 16 != 0

/-- The model's decoder under a mutation: the vendored `Arm64.decode`, except that the planted
decoder bug refuses the words `refusedByBug` names. -/
def Mutation.decode : Mutation → BitVec 32 → Option Instr
  | .refuseRotatedLogicalImm, w => if refusedByBug w.toNat then Option.none else Arm64.decode w
  | _, w => Arm64.decode w

/-! ## Admission of generated words -/

/-- How the generator admits a candidate word of a census form. -/
abbrev Admit := String → Nat → Bool

/-- **The generator's rule**: a candidate is admitted when it is an image word of its form
(`imageWord`), decided by encoding fields, whatever the model under test (`_m`) decodes. -/
def admission (_m : Mutation) : Admit := fun form w => imageWord [form] w

/-- Round 1's rule, kept for the control that shows what it hides: a candidate is admitted when it
is an image word of its form and the decoder of the model under test decodes it. A generator with
this rule never generates a word that decoder refuses, so a decoder bug that refuses a legal word
goes unreported. -/
def admitByDecoder (m : Mutation) : Admit := fun form w =>
  imageWord [form] w && (m.decode (BitVec.ofNat 32 w)).isSome

/-- A random word of `f`: its template with the free bits randomized, kept if `admit` admits it for
`f`; the template otherwise, after 16 tries. -/
def Form.random (admit : Admit) (f : Form) : Gen Nat := do
  let mut w := f.template
  for _ in [0:16] do
    let r := (← word64) % 2 ^ 32
    let c := (List.range 32).foldl (fun acc i =>
      if bit f.free i then setField acc i 1 (if bit r i then 1 else 0) else acc) f.template
    if admit f.name c then
      w := c
      break
  return w

/-! ## Pieces of a block -/

/-- How a census form enters a block. -/
inductive Kind where
  | plain | memory | condBranch | jump | call | ret | svc | udf | nop
  deriving DecidableEq, Repr

/-- The unit rule of a census form, by its class; `none` for a class with no rule (a census form
of such a class fails `requireForms`). The classes are those of the slice-0 corpus census. -/
def Kind.ofForm (name : String) : Option Kind :=
  match (name.splitOn " ").headD "" with
  | "addsub.imm" | "addsub.shift" | "addsub.ext" | "logical.imm" | "logical.shift"
  | "movewide" | "csel" | "adr" => some .plain
  -- General-register `str` and zero-extending `ldr` (`V = 0`, `opc` 00 or 01) only: signed loads
  -- and prefetches have no unit rule.
  | "ldst.uimm" =>
    if (name.splitOn " ").contains "V=0" && ((name.splitOn " ").contains "opc=00" ||
        (name.splitOn " ").contains "opc=01") then some .memory else none
  | "b.cond" | "cbz" | "tbz" => some .condBranch
  | "branch.imm" => some (if name == "branch.imm op=1" then .call else .jump)
  | "branch.reg" => if name == "branch.reg opc=0010 op2=11111 op3=000000 op4=00000" then some .ret else none
  | "exception" => if name == "exception opc=000 op2=000 LL=01 imm16=0" then some .svc else none
  | "udf" => some .udf
  | "hint" => if name == "hint CRm=0 op2=0" then some .nop else none
  | _ => none

/-- A data-processing word of census class `c` whose destination field (`Rd`, bits 4..0) names
`SP`: `Rd = 31` in the classes where 31 is `SP` rather than `XZR` (Arm DDI 0487: `add`/`sub`
immediate and extended register without `S`, logical immediate other than `ands`). -/
def writesSp (c : String) (w : Nat) : Bool :=
  Census.AArch64.bits w 4 0 == 31 && match c with
  | "addsub.imm" | "addsub.ext" => Census.AArch64.bits w 29 29 == 0
  | "logical.imm" => Census.AArch64.bits w 30 29 != 3
  | _ => false

/-- A data-processing word a block may hold, by its encoding fields: a `NOP`, or a word of a plain
form whose destination is not `SP` and, in a call body (`keepLink`), not `X30`. -/
def plainOk (keepLink : Bool) (w : Nat) : Bool :=
  match Census.AArch64.classify w with
  | some form => match Kind.ofForm form with
    | some .nop => true
    | some .plain =>
      !writesSp (formClass form) w && !(keepLink && Census.AArch64.bits w 4 0 == 30)
    | _ => false
  | none => false

/-! ## The image layout -/

def textBase : Nat := 0x400000
/-- The first instruction (the entry): after the ELF header and three program headers. -/
def codeBase : Nat := textBase + 0x100
def dataBase : Nat := 0x411000
def dataOffset : Nat := 0x1000
/-- The memory window: `[dataBase, dataBase + windowSize)`. -/
def windowSize : Nat := 0x200
/-- `SP` at the start and end of the block. -/
def spStart : Nat := dataBase + 0x100
/-- The dump area: 31 registers, `SP`, `N`, `Z`, `C`, `V`, eight bytes each. -/
def dumpBase : Nat := dataBase + windowSize
def dumpWords : Nat := 36
/-- The bytes the epilogue writes: the window, then the dump area. -/
def dumpSize : Nat := windowSize + 8 * dumpWords
/-- The initial-value table: `X0`–`X30`, then the two flag-seed operands. -/
def tableBase : Nat := dataBase + 0x400
def dataSize : Nat := 0x600

/-! ## Words the harness writes -/

/-- The forms the harness needs, by name. -/
def need (forms : List Form) (name : String) : Except String Form :=
  match forms.find? (·.name == name) with
  | some f => pure f
  | none => throw s!"the corpus census has no form `{name}`, which the harness needs"

/-- `ldr`/`str` (unsigned offset) of a form, with base `rn`, register `rt` and byte offset `off`
(a multiple of the access size). -/
def ldst (f : Form) (rt rn off : Nat) : Nat :=
  let size := 2 ^ (f.template / 2 ^ 30)
  setField (setField (setField f.template 0 5 rt) 5 5 rn) 10 12 (off / size)

/-- `add`/`sub` (immediate, unshifted) of a form. -/
def addSubImm (f : Form) (rd rn imm : Nat) : Nat :=
  setField (setField (setField (setField f.template 0 5 rd) 5 5 rn) 10 12 imm) 22 1 0

/-- `movz` of a form, `hw = 0`. -/
def movz (f : Form) (rd imm : Nat) : Nat :=
  setField (setField (setField f.template 0 5 rd) 5 16 imm) 21 2 0

/-- `adr`/`adrp` of a form: `rd` gets `pc + delta` (`adr`) or the page of `pc + delta * 4096`. -/
def adr (f : Form) (rd delta : Nat) : Nat :=
  let d := delta % 2 ^ 21
  setField (setField (setField f.template 0 5 rd) 29 2 (d % 4)) 5 19 (d / 4)

/-- `csinc wd, wzr, wzr, cond` (`cset wd, invert cond`) of a form. -/
def csinc (f : Form) (rd cond : Nat) : Nat :=
  setField (setField (setField (setField f.template 0 5 rd) 5 5 31) 16 5 31) 12 4 cond

/-- A branch word with its offset field (words from the branch) set. -/
def withOffset (kind : Kind) (w words : Nat) : Nat :=
  match kind with
  | .jump | .call => setField w 0 26 words
  | .condBranch =>
    if (w / 2 ^ 25) % 2 = 1 ∧ (w / 2 ^ 29) % 4 = 1 then setField w 5 14 words  -- tbz
    else setField w 5 19 words                                                   -- b.cond, cbz
  | _ => w

/-! ## Generating a block -/

/-- A piece of the block (a unit): its words and, for a forward branch, the branch word's position
in the unit and the index of the unit it targets (`n`, the block's unit count, is the epilogue). -/
structure Piece where
  words : List Nat
  /-- `(position in the unit, target unit index)` of a forward branch. -/
  branch : Option (Nat × Nat) := none

/-- The forms of the subset of each kind. -/
def ofKind (forms : List Form) (k : Kind) : List Form := forms.filter (Kind.ofForm ·.name == some k)

def pick {α : Type} [Inhabited α] (xs : List α) : Gen α := do return xs.getD (← below xs.length) default

instance : Inhabited Form := ⟨⟨"", 0, 0⟩⟩

/-- The form named `name` (`requireForms` checks first that every name used here is a form). -/
def named (forms : List Form) (name : String) : Form := (forms.find? (·.name == name)).getD default

/-- A data-processing word (`keepLink`: in a call body). -/
def plainWord (admit : Admit) (forms : List Form) (keepLink : Bool) : Gen (Option Nat) := do
  let fs := ofKind forms .plain ++ ofKind forms .nop
  for _ in [0:64] do
    let w ← (← pick fs).random admit
    if plainOk keepLink w then return some w
  return none

/-- A load or store into the window, at `pc`, with `SP` at `sp` (`keepLink`: in a call body). -/
def memoryWords (admit : Admit) (forms : List Form) (keepLink : Bool) (sp pc : Nat) : Gen (List Nat) := do
  let f ← pick (ofKind forms .memory)
  let size := 2 ^ (f.template / 2 ^ 30)
  -- `opc` (bits 23..22) other than 00 loads into `rt`.
  let load := (f.template / 2 ^ 22) % 4 != 0
  let rt ← do
    let r ← below 32
    pure (if keepLink && load && r = 30 then 29 else r)
  let w ← f.random admit
  if (← below 2) = 0 then
    -- `SP`-based, aligned, inside the window.
    let slots := (dataBase + windowSize - sp) / size
    let off := size * (← below slots)
    return [setField (setField (setField w 0 5 rt) 5 5 31) 10 12 (off / size)]
  else
    -- `adr xB, target` (any byte alignment), then the access at `[xB, #imm]`.
    let adrF := named forms "adr op=0"
    let b ← do
      let r ← below 31
      pure (if keepLink && r = 30 then 29 else r)
    let imm := size * (← below 4)
    let target := dataBase + (← below (windowSize - size - imm + 1))
    return [adr adrF b (target - pc), setField (setField (setField w 0 5 rt) 5 5 b) 10 12 (imm / size)]

/-- A body of a call or a frame: one to three data-processing or memory units, no branch. -/
def bodyWords (admit : Admit) (forms : List Form) (keepLink : Bool) (sp pc : Nat) : Gen (List Nat) := do
  let n := 1 + (← below 3)
  let mut ws : List Nat := []
  for _ in [0:n] do
    if (← below 3) = 0 then
      ws := ws ++ (← memoryWords admit forms keepLink sp (pc + 4 * ws.length))
    else if let some w ← plainWord admit forms keepLink then ws := ws ++ [w]
  return ws

/-- One unit at `pc` (the unit's index is `i`, the block has `n` units). -/
def unitAt (admit : Admit) (forms : List Form) (i n pc : Nat) : Gen Piece := do
  let choice ← below 16
  if choice < 6 then
    return { words := (← plainWord admit forms false).toList }
  else if choice < 9 then
    return { words := ← memoryWords admit forms false spStart pc }
  else if choice < 11 then
    let f ← pick (ofKind forms .condBranch ++ ofKind forms .jump)
    let target := i + 1 + (← below (n - i))
    return { words := [← f.random admit], branch := some (0, target) }
  else if choice < 13 then
    -- `bl body; b after; body; ret x30`
    let body ← bodyWords admit forms true spStart (pc + 8)
    let bl ← (← pick (ofKind forms .call)).random admit
    let b ← (← pick (ofKind forms .jump)).random admit
    let ret := setField (← (← pick (ofKind forms .ret)).random admit) 5 5 30
    return { words := [withOffset .call bl 2, withOffset .jump b (body.length + 2)] ++ body ++ [ret] }
  else if choice < 15 then
    -- `sub sp, sp, #16k; body; add sp, sp, #16k`
    let k := 16 * (1 + (← below 4))
    let body ← bodyWords admit forms false (spStart - k) (pc + 4)
    return { words := [addSubImm (named forms "addsub.imm sf=1 op=1 S=0 sh=0") 31 31 k] ++ body ++
      [addSubImm (named forms "addsub.imm sf=1 op=0 S=0 sh=0") 31 31 k] }
  else
    -- `write(1, window + off, len)`
    let mz := named forms "movewide sf=1 opc=10"
    let adrF := named forms "adr op=0"
    let svc := (← pick (ofKind forms .svc)).template
    let len ← below 65
    let off ← below (windowSize - len + 1)
    return { words := [movz mz 8 64, movz mz 0 1, adr adrF 1 (dataBase + off - (pc + 8)),
      movz mz 2 len, svc] }

/-- The prologue's length in words: `adrp`, `add sp`, two operand loads, the flag seed, 31 loads
(`Vector.check` requires it). -/
def prologueLength : Nat := 36

/-- The block's first address. -/
def blockStart : Nat := codeBase + 4 * prologueLength

/-- The block's words: `n` units, with each branch's offset set to its target unit's start (the
epilogue for index `n`). -/
def blockWords (admit : Admit) (forms : List Form) : Gen (List Nat) := do
  let n := 4 + (← below 9)
  let mut units : Array Piece := #[]
  let mut pc := blockStart
  for i in [0:n] do
    let u ← unitAt admit forms i n pc
    units := units.push u
    pc := pc + 4 * u.words.length
  -- Each unit's start, in words from the block's start; index `n` is the epilogue.
  let starts := units.toList.foldl (fun acc u => acc ++ [acc.getLastD 0 + u.words.length]) [0]
  return units.toList.zipIdx.flatMap fun (u, i) =>
    match u.branch with
    | some (pos, target) =>
      u.words.zipIdx.map fun (w, k) =>
        if k = pos then
          let kind := ((Census.AArch64.classify w).bind Kind.ofForm).getD .plain
          withOffset kind w (starts.getD target 0 - (starts.getD i 0 + k))
        else w
    | none => u.words

/-! ## A vector -/

/-- One generated vector. -/
structure Vector where
  /-- The block's words. -/
  block : List Nat
  /-- `X0`–`X30`, then the two flag-seed operands. -/
  table : List Nat
  /-- The window's initial bytes. -/
  window : List UInt8
  /-- The flag-seed word (a random flag-setting word, `Rd = 31`, `Rn = 0`, `Rm = 1`). -/
  seed : Nat
  /-- `exit_group`'s status, or `none` for a final `udf` (`SIGILL`). -/
  status : Option Nat
  /-- The final `udf` word, when `status = none`. -/
  udf : Nat

/-- The flag-setting forms of the subset: data-processing forms with `S = 1`. -/
def flagForms (forms : List Form) : List Form :=
  (ofKind forms .plain).filter fun f => ((f.name.splitOn " ").contains "S=1")

def prologue (forms : List Form) (v : Vector) : Except String (List Nat) := do
  let adrp ← need forms "adr op=1"
  let add ← need forms "addsub.imm sf=1 op=0 S=0 sh=0"
  let ldrX ← need forms "ldst.uimm size=11 V=0 opc=01"
  let tab := tableBase - spStart
  return [adr adrp 0 ((dataBase / 4096) - (codeBase / 4096)), addSubImm add 31 0 (spStart - dataBase),
    ldst ldrX 0 31 (tab + 8 * 31), ldst ldrX 1 31 (tab + 8 * 32), v.seed] ++
    (List.range 31).map fun r => ldst ldrX r 31 (tab + 8 * r)

def epilogue (forms : List Form) (v : Vector) : Except String (List Nat) := do
  let strX ← need forms "ldst.uimm size=11 V=0 opc=00"
  let add ← need forms "addsub.imm sf=1 op=0 S=0 sh=0"
  let sub ← need forms "addsub.imm sf=1 op=1 S=0 sh=0"
  let cs ← need forms "csel sf=0 op=0 S=0 op2=01"
  let mz ← need forms "movewide sf=1 opc=10"
  let svc ← need forms "exception opc=000 op2=000 LL=01 imm16=0"
  let d := dumpBase - spStart
  -- `cset w0, c` is `csinc w0, wzr, wzr, invert c`: MI, EQ, CS, VS from PL, NE, CC, VC.
  let flags := [5, 1, 3, 7].zipIdx.flatMap fun (inv, k) =>
    [csinc cs 0 inv, ldst strX 0 31 (d + 8 * (32 + k))]
  let exit := match v.status with
    | some code => [movz mz 8 94, movz mz 0 code, svc.template]
    | none => [v.udf]
  return (List.range 31).map (fun r => ldst strX r 31 (d + 8 * r)) ++
    [addSubImm add 0 31 0, ldst strX 0 31 (d + 8 * 31)] ++ flags ++
    [movz mz 8 64, movz mz 0 1, addSubImm sub 1 31 (spStart - dataBase), movz mz 2 dumpSize,
      svc.template] ++ exit

/-- The vector's code: prologue, block, epilogue. -/
def Vector.code (forms : List Form) (v : Vector) : Except String (List Nat) := do
  return (← prologue forms v) ++ v.block ++ (← epilogue forms v)

/-- The epilogue's address. -/
def Vector.epilogueAt (forms : List Form) (v : Vector) : Except String Nat := do
  return codeBase + 4 * ((← prologue forms v).length + v.block.length)

/-- Every code word is an image word (`imageWord`: in the premise's subset, or `svc #0` or UDF), and the
code fits the text page. -/
def Vector.check (forms : List Form) (v : Vector) : Except String Unit := do
  unless (← prologue forms v).length = prologueLength do
    throw "the prologue's length is not prologueLength"
  let code ← v.code forms
  for (w, k) in code.zipIdx do
    unless imageWord (formNames forms) w do
      throw s!"generated word {k} ({Census.AArch64.hex8 w}) is outside the subset"
  unless codeBase + 4 * code.length ≤ textBase + dataOffset do
    throw "the code does not fit its page"

/-- The generator's preconditions on the subset: every census form has a unit rule, every form
the units name is in it, and every kind they draw from is inhabited. -/
def requireForms (forms : List Form) : Except String Unit := do
  for f in forms do
    if (Kind.ofForm f.name).isNone then throw s!"the census form `{f.name}` has no unit rule"
  for name in ["adr op=0", "adr op=1", "movewide sf=1 opc=10", "addsub.imm sf=1 op=1 S=0 sh=0",
      "addsub.imm sf=1 op=0 S=0 sh=0", "ldst.uimm size=11 V=0 opc=00",
      "ldst.uimm size=11 V=0 opc=01", "csel sf=0 op=0 S=0 op2=01"] do
    discard <| need forms name
  for k in [Kind.plain, .memory, .jump, .call, .ret, .svc, .udf] do
    if (ofKind forms k).isEmpty then throw s!"the subset has no form of kind {repr k}"
  if (flagForms forms).isEmpty then throw "the subset has no flag-setting form"

/-- Vector `index` of `seed`. -/
def generate (admit : Admit) (forms : List Form) (seed index : Nat) : Except String Vector := do
  requireForms forms
  let gen : Gen Vector := do
    let block ← blockWords admit forms
    let mut table : List Nat := []
    for _ in [0:31] do table := table ++ [← value64]
    -- Flag-seed operands: random, or a pair that sets `Z` or `V`.
    let (a, b) ← match ← below 4 with
      | 0 => do let x ← value64; pure (x, x)
      | 1 => pure (0, 2 ^ 63)
      | 2 => pure (2 ^ 63, 1)
      | _ => do pure ((← value64), (← value64))
    let ff ← pick (flagForms forms)
    let fw ← ff.random admit
    -- `Rd = 31` (flags only), `Rn = x0`, `Rm = x1` for the register forms.
    let fw := setField (setField fw 0 5 31) 5 5 0
    let fw := if (fw / 2 ^ 27) % 2 = 1 then setField fw 16 5 1 else fw  -- register forms
    let mut window : List UInt8 := []
    for _ in [0:windowSize] do window := window ++ [UInt8.ofNat (← below 256)]
    let udfF ← pick (ofKind forms .udf)
    let udf ← udfF.random admit
    let status ← do
      if (← below 8) = 0 then pure none else pure (some (← below 128))
    return { block, table := table ++ [a, b], window, seed := fw, status, udf }
  let v := (gen.run (Rng.ofVector seed index)).1
  v.check forms
  return v

/-! ## The ELF image -/

def le (n v : Nat) : List UInt8 := (List.range n).map fun i => UInt8.ofNat (v / 256 ^ i % 256)

/-- The vector's image: ELF header, `PT_LOAD` R-X (headers and code), `PT_LOAD` RW- (window,
dump area, table) and `PT_GNU_STACK`. -/
def Vector.elf (forms : List Form) (v : Vector) : Except String ByteArray := do
  let code ← v.code forms
  let textSize := codeBase - textBase + 4 * code.length
  let ident := [0x7f, 0x45, 0x4c, 0x46, 2, 1, 1, 0] ++ List.replicate 8 0
  let ehdr := ident ++ le 2 2 ++ le 2 183 ++ le 4 1 ++ le 8 codeBase ++ le 8 64 ++ le 8 0 ++
    le 4 0 ++ le 2 64 ++ le 2 56 ++ le 2 3 ++ le 2 64 ++ le 2 0 ++ le 2 0
  let phdr (type flags off vaddr size align : Nat) : List UInt8 :=
    le 4 type ++ le 4 flags ++ le 8 off ++ le 8 vaddr ++ le 8 vaddr ++ le 8 size ++ le 8 size ++
      le 8 align
  let headers := ehdr ++ phdr 1 5 0 textBase textSize 0x10000 ++
    phdr 1 6 dataOffset dataBase dataSize 0x10000 ++ phdr 0x6474e551 6 0 0 0 16
  let text := headers ++ List.replicate (codeBase - textBase - headers.length) 0 ++
    code.flatMap (le 4)
  let data := v.window ++ List.replicate (tableBase - dumpBase) 0 ++ v.table.flatMap (le 8) ++
    List.replicate (dataBase + dataSize - tableBase - 8 * v.table.length) 0
  let bytes := text ++ List.replicate (dataOffset - text.length) 0 ++ data
  return ⟨bytes.toArray⟩

/-! ## The model side -/

/-- How a process ended: the exhaustive harness's ending (`Exhaustive.Harness.Ending`, read from
the zombie's raw wait status, so an exit with status 134 and death by `SIGABRT` differ). -/
abbrev Ending := Exhaustive.Harness.Ending

/-- `Arm64Run.next` with its decoder a parameter: `nextWith Arm64.decode` is `next`
(`nextWith_vendored`, by definition), so a decoder mutation changes the model at the decoder and
nowhere else. -/
def nextWith (decode : BitVec 32 → Option Instr) (page : Nat) (pol : WritePolicy) (s : State) :
    Option State :=
  if s.status = .Running then
    match fetch s with
    | none => none
    | some w =>
      if udfWord w then some (s.setStatus sigillStatus)
      else
        match decode w with
        | none => none
        | some i =>
          if i = svc0 then svcNext page pol s
          else if inDomain i then some (execInstWithSvc noSyscalls i s)
          else none
  else none

theorem nextWith_vendored (page : Nat) (pol : WritePolicy) (s : State) :
    nextWith Arm64.decode page pol s = next page pol s := rfl

/-- The model's step: `Arm64Run.next` under `.full` with the mutation's decoder
(`Mutation.decode`), and, under `subsCarry`, `C` inverted after a `subs`. -/
def step (m : Mutation) (s : State) : Option State :=
  match nextWith m.decode aarch64Linux.pageSize .full s, m with
  | some t, .subsCarry =>
    match fetch s with
    | some w => match Arm64.decode w with
      | some i => if isSubs i then some { t with pstate := { t.pstate with c := !t.pstate.c } } else some t
      | none => some t
    | none => some t
  | r, _ => r

/-- From `s`, steps of `step m` until `stop` holds, at most `fuel`: the state reached, the words
executed at a program counter `track` selects (in reverse order), and why the run stopped before
`stop` held, if it did. -/
def runUntil (m : Mutation) (stop : State → Bool) (track : Nat → Bool) :
    Nat → State → List Nat → State × List Nat × Option String
  | 0, s, ws => (s, ws, if stop s then none else some "out of fuel")
  | fuel + 1, s, ws =>
    if stop s then (s, ws, none)
    else match step m s with
      | some t =>
        let ws := if track s.pc.toNat then ((fetch s).map (·.toNat)).toList ++ ws else ws
        runUntil m stop track fuel t ws
      | none => (s, ws, some s!"no step at pc {Census.hex s.pc.toNat}, status {reprStr s.status}")

/-- What the model observes of one run. -/
structure ModelRun where
  /-- The covered state and window bytes when the program counter first reaches the epilogue
  (`none` for a corpus image, or when the run never reaches it). -/
  atEpilogue : Option (Observed × List UInt8)
  /-- The block words the model executed before the epilogue, in order (empty for a corpus
  image). -/
  executed : List Nat
  stdout : List UInt8
  stderr : List UInt8
  /-- How the run ended, or why the model stopped otherwise (an exception status, no step, no
  fuel). -/
  ending : Except String Ending

def bytesOf (l : List (BitVec 8)) : List UInt8 := l.map UInt8.ofBitVec

def endingOf (s : State) : Except String Ending :=
  match s.status with
  | .Exited code => pure (.exited (Syscall.exitStatus code.toNat))
  | .Signaled sig => pure (.signaled sig.toNat)
  | st => throw (reprStr st)

def vdso0 : BitVec 64 → BitVec 8 := fun _ => 0#8

/-- The model's run of an image from its launch under `EntryControls.armLaunch`, through the
checker's route: the reader, the launch (required admissible), `ofEntry`, then `step m` to a
stopped state, observing where the program counter first reaches `epilogue`, if given, and the
block words executed before it. -/
def modelRun (m : Mutation) (bytes : ByteArray) (epilogue : Option Nat) (fuel : Nat := 100000) :
    Except String ModelRun := do
  let img ← (parse aarch64Linux bytes).mapError (s!"the reader refuses the image: {repr ·}")
  let l := ConcreteChecks.NativeImage.EntryControls.armLaunch [0x76]
  unless decide (LinuxEntry.Admissible .aarch64 aarch64Linux img.headers l) do
    throw "the launch is not admissible for the image"
  let s0 := ofEntry (LinuxEntry.launch img .aarch64 l) vdso0
  let (s1, atEpilogue, executed) := match epilogue with
    | some e =>
      let (s, ws, why) := runUntil m (fun s => s.pc.toNat == e || stopped s)
        (fun pc => blockStart ≤ pc && pc < e) fuel s0 []
      if why.isNone && !stopped s then
        (s, some (observe s, (readBytes s.mem dataBase windowSize).getD []), ws.reverse)
      else (s, none, ws.reverse)
    | none => (s0, none, [])
  let (t, _, why) := runUntil m stopped (fun _ => false) fuel s1 []
  let ending := match why with
    | some w => throw w
    | none => endingOf t
  return ⟨atEpilogue, executed, bytesOf t.stdoutBytes, bytesOf t.stderrBytes, ending⟩

/-! ## Comparison -/

/-- The dump bytes the epilogue writes for an observation and window. -/
def dumpOf (o : Observed) (window : List UInt8) : List UInt8 :=
  let flag (b : Bool) := if b then 1 else 0
  let (n, z, c, v) := o.nzcv
  window ++ (o.x.map (·.toNat) ++ [o.sp.toNat, flag n, flag z, flag c, flag v]).flatMap (le 8)

def leNat (bs : List UInt8) : Nat := bs.foldr (fun b acc => b.toNat + 256 * acc) 0

/-- The components in which a dump (window, then 36 words) differs from the model's. -/
def dumpDiff (model hw : List UInt8) : List String := Id.run do
  let names := (List.range 31).map (s!"x{·}") ++ ["sp", "N", "Z", "C", "V"]
  let mut out : List String := []
  for i in [0:windowSize] do
    if model[i]? != hw[i]? then
      out := out ++ [s!"mem[{Census.hex (dataBase + i)}]: model={(model[i]?.map (hexBytes [·])).getD "-"} hw={(hw[i]?.map (hexBytes [·])).getD "-"}"]
  for (name, k) in names.zipIdx do
    let off := windowSize + 8 * k
    let mv := model.extract off (off + 8)
    let hv := hw.extract off (off + 8)
    if mv != hv then
      out := out ++ [s!"{name}: model={Census.hex (leNat mv)} hw={if hv.length = 8 then Census.hex (leNat hv) else "missing"}"]
  return out

/-- What a processor observed of one process: its stdout, stderr and ending. -/
structure HwRun where
  stdout : List UInt8
  stderr : List UInt8
  ending : Ending

/-- A model run as a process observation, the shape a processor gives (`none` when the model is
stuck). -/
def ModelRun.observation (mr : ModelRun) : Option HwRun :=
  match mr.ending with
  | .ok e => some ⟨mr.stdout, mr.stderr, e⟩
  | .error _ => none

/-- The difference between the model's ending and a processor's, if any. -/
def endingDiff (model : Except String Ending) (hw : Ending) : List String :=
  match model with
  | .ok e => if e == hw then [] else [s!"ending: model={e.render} hw={hw.render}"]
  | .error why => [s!"ending: model stuck ({why}) hw={hw.render}"]

/-- The differences between the model's run of a vector and a processor's: empty iff they agree.
The model's own stdout must end with the dump of its observation at the epilogue (a harness
check). -/
def compareVector (mr : ModelRun) (hw : HwRun) : List String := Id.run do
  let mut out : List String := []
  match mr.atEpilogue with
  | none => out := out ++ ["model: the epilogue is not reached"]
  | some (o, window) =>
    let d := dumpOf o window
    unless mr.stdout.drop (mr.stdout.length - d.length) == d do
      out := out ++ ["harness: the model's dump is not its observation at the epilogue"]
    let pre := mr.stdout.take (mr.stdout.length - d.length)
    let hwPre := hw.stdout.take (hw.stdout.length - d.length)
    if hw.stdout.length < d.length then
      out := out ++ [s!"hw: stdout has {hw.stdout.length} bytes, fewer than the {d.length}-byte dump"]
    else
      if pre != hwPre then
        out := out ++ [s!"block writes: model={hexBytes pre} hw={hexBytes hwPre}"]
      out := out ++ dumpDiff d (hw.stdout.drop (hw.stdout.length - d.length))
  if mr.stderr != hw.stderr then
    out := out ++ [s!"stderr: model={hexBytes mr.stderr} hw={hexBytes hw.stderr}"]
  return out ++ endingDiff mr.ending hw.ending

/-- The differences between the model's run of a corpus image and a processor's. -/
def compareImage (mr : ModelRun) (hw : HwRun) : List String :=
  (if mr.stdout != hw.stdout then [s!"stdout: model={hexBytes mr.stdout} hw={hexBytes hw.stdout}"] else []) ++
  (if mr.stderr != hw.stderr then [s!"stderr: model={hexBytes mr.stderr} hw={hexBytes hw.stderr}"] else []) ++
  endingDiff mr.ending hw.ending

/-! ## Recordings -/

/-- One recorded processor run: `run <name> <ending> <stdout hex> <stderr hex>` (`-` for no bytes),
the ending as `Exhaustive.Harness.Ending.render` writes it (`N` for an exit status, `signalN`). -/
def HwRun.render (name : String) (r : HwRun) : String :=
  s!"run {name} {r.ending.render} {if r.stdout.isEmpty then "-" else hexBytes r.stdout} {if r.stderr.isEmpty then "-" else hexBytes r.stderr}"

/-- A number field in canonical decimal (no sign, separator or leading zero). -/
def natField (what s : String) : Except String Nat :=
  match s.toNat? with
  | some n => if toString n == s then pure n else throw s!"{what} `{s}` is not a canonical decimal number"
  | none => throw s!"{what} `{s}` is not a canonical decimal number"

def hexDigit? (c : Char) : Option Nat :=
  if '0' ≤ c ∧ c ≤ '9' then some (c.toNat - '0'.toNat)
  else if 'a' ≤ c ∧ c ≤ 'f' then some (c.toNat - 'a'.toNat + 10) else none

/-- A byte field: `-` for no bytes, else nonempty lowercase hexadecimal of even length. -/
def unhex (s : String) : Except String (List UInt8) :=
  if s == "-" then pure [] else
  let rec go : List Char → Option (List UInt8)
    | [] => some []
    | a :: b :: rest => do
      let hi ← hexDigit? a
      let lo ← hexDigit? b
      return UInt8.ofNat (16 * hi + lo) :: (← go rest)
    | [_] => none
  match (if s.isEmpty then none else go s.toList) with
  | some bs => pure bs
  | none => throw s!"byte field `{s}` is neither `-` nor nonempty lowercase hexadecimal of even length"

/-- Parse a `run` row: its name and the recorded run. Only an exit status below 256 or a signal
1..64 is an observation (a timed-out or missing run is refused); the row must be the rendering of
what it parses to. -/
def HwRun.parse (line : String) : Except String (String × HwRun) := do
  let [tag, name, e, out, err] := line.splitOn " " | throw s!"malformed run row: {line}"
  unless tag == "run" do throw s!"malformed run row: {line}"
  let ending ← if e.startsWith "signal" then do
      let n ← natField "signal" (e.drop 6).toString
      unless 1 ≤ n ∧ n ≤ 64 do throw s!"signal {n} is out of range: {line}"
      pure (Exhaustive.Harness.Ending.signaled n)
    else do
      let n ← natField "exit status" e
      unless n < 256 do throw s!"exit status {n} is out of range: {line}"
      pure (Exhaustive.Harness.Ending.exited n)
  let r : HwRun := ⟨← unhex out, ← unhex err, ending⟩
  unless r.render name == line do throw s!"run row not in canonical form: {line}"
  return (name, r)

def vectorName (seed index : Nat) : String := s!"vec-{seed}-{index}"

/-- One recorded image: its name, the SHA-256 of the bytes run, and the processor's run. -/
structure Recorded where
  name : String
  digest : String
  run : HwRun

def Recorded.render (r : Recorded) : List String := [s!"elf {r.name} {r.digest}", r.run.render r.name]

/-- A recording, in its only accepted layout: header rows (`# ` comments and `host ` rows, at
least one `host`), then each seed's row `seed S count N` followed by vectors `vec-S-0` ..
`vec-S-(N-1)` in order, then the corpus images in their fixed order; each image an `elf NAME
SHA256` row then its `run NAME ...` row. -/
structure Recording where
  header : List String
  seeds : List (Nat × List Recorded)
  images : List Recorded

def Recording.render (r : Recording) : String :=
  "\n".intercalate (r.header ++ r.seeds.flatMap (fun (s, vs) =>
    s!"seed {s} count {vs.length}" :: vs.flatMap Recorded.render) ++
    r.images.flatMap Recorded.render) ++ "\n"

/-- The largest vector count a `seed` row may declare. -/
def maxCount : Nat := 1000000

/-- The `elf` and `run` rows of `name` at the head of `rows`. -/
def recordedOf (name : String) : List String → Except String (Recorded × List String)
  | e :: r :: rest => do
    let digest ← match e.splitOn " " with
      | ["elf", n, d] =>
        unless n == name do throw s!"expected the `elf` row of {name}, found: {e}"
        unless d.length == 64 && d.all (fun c => (hexDigit? c).isSome) do
          throw s!"digest of {name} is not 64 lowercase hexadecimal digits: {e}"
        pure d
      | _ => throw s!"expected the `elf` row of {name}, found: {e}"
    let (n, run) ← HwRun.parse r
    unless n == name do throw s!"expected the `run` row of {name}, found: {r}"
    return (⟨name, digest, run⟩, rest)
  | _ => throw s!"the recording ends before the rows of {name}"

/-- Parse a recording whose corpus images are `images`, in order. Refuses any other layout: an
unknown, stray, duplicated or misplaced row, a seed declared twice or not below `2 ^ 64` (the
generator reads seeds modulo `2 ^ 64`), a count of 0 or above `maxCount`, a number not in canonical
decimal, two rows recording the same image bytes, and any text that is not the rendering of what
it parses to. -/
def Recording.parse (images : List String) (text : String) : Except String Recording := do
  unless text.endsWith "\n" do throw "the recording does not end with a newline"
  let lines := (text.splitOn "\n").dropLast
  let header := lines.takeWhile fun l => l.startsWith "# " || l.startsWith "host "
  unless header.any (·.startsWith "host ") do throw "the recording has no `host` row"
  let mut rest := lines.drop header.length
  let mut seeds : List (Nat × List Recorded) := []
  while rest.head?.any (·.startsWith "seed ") do
    let row := rest.headD ""
    let ["seed", s, "count", c] := row.splitOn " " | throw s!"malformed seed row: {row}"
    let seed ← natField "seed" s
    let count ← natField "count" c
    unless seed < 2 ^ 64 do throw s!"seed {seed} is not below 2^64: {row}"
    if seeds.any (·.1 == seed) then throw s!"seed {seed} is declared twice: {row}"
    unless 0 < count ∧ count ≤ maxCount do throw s!"count {count} is not in 1..{maxCount}: {row}"
    rest := rest.tail
    let mut vs : List Recorded := []
    for i in [0:count] do
      let (r, more) ← recordedOf (vectorName seed i) rest
      vs := vs ++ [r]
      rest := more
    seeds := seeds ++ [(seed, vs)]
  if seeds.isEmpty then throw s!"the recording declares no seed (first row after the header: {rest.headD "end of file"})"
  let mut recorded : List Recorded := []
  for name in images do
    let (r, more) ← recordedOf name rest
    recorded := recorded ++ [r]
    rest := more
  if let some row := rest.head? then throw s!"unexpected row after the corpus images: {row}"
  let r : Recording := ⟨header, seeds, recorded⟩
  let all := r.seeds.flatMap (·.2) ++ r.images
  for (x, k) in all.zipIdx do
    if let some y := (all.drop (k + 1)).find? (·.digest == x.digest) then
      throw s!"{x.name} and {y.name} record the same image bytes ({x.digest})"
  unless r.render == text do throw "the recording is not in canonical form"
  return r

end ConcreteChecks.NativeImage.IsaConformance
