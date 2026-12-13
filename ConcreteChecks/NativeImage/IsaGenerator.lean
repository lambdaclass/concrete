import Concrete.NativeImage.Arm64Fidelity.Subset
import Concrete.NativeImage.Census

/-!
# The differential generator of R-0746, without the vendored model

The vector generator of the ISA conformance check (`ConcreteChecks.NativeImage.IsaConformance`,
`scripts/checks/compiler/isa_conformance.lean`): the subset read from the corpus census
(`subsetOf`), its encoding forms and their free bits (`Form`, `freeMask`), the admission rule
(`admission`, the only one), random words (`Form.random`), blocks, vectors (`Vector`, `generate`) and their ELF
images (`Vector.elf`, `generated`).

**Generation cannot reach the model under test.** This module's import closure holds no module of
the vendored DeepMind model (`vendor/deepmind-arm64`, the `Arm64` library), so no definition here
can name `Arm64.decode`, `Arm64Run.next` or any other part of it: a call to one does not elaborate.
The import fidelity gate (`scripts/checks/compiler/import_fidelity.sh`, mode `isolated`) checks
the closure from the `.olean` files against the rows of
`scripts/checks/compiler/import_fidelity_isolated.tsv`, so restoring such a call together with
the import it needs fails the gate. Words are admitted by encoding fields alone
(`admission`: an image word of the form, `Arm64Fidelity.inSubset` or a process-model word), so a
legal word the model's decoder refuses is generated all the same and its vector is a mismatch.

The admission rule is not a parameter: no function here takes a decoder or another rule. The
vectors the check records and replays are `generated`'s (replay requires each recorded digest to be
the image `generated` gives for its seed and index); the check's control for a decoder-filtering
generator (`IsaConformance.decoderFiltered`) is written outside this module, on purpose, and
filters these vectors after the fact.
-/

namespace ConcreteChecks.NativeImage.IsaGenerator

open Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.Arm64Fidelity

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

/-! ## Admission of generated words -/

/-- **The generator's rule**: a candidate word of census form `form` is admitted when it is an
image word of that form (`imageWord`), decided by encoding fields. It is the only rule: nothing
here takes another. -/
def admission (form : String) (w : Nat) : Bool := imageWord [form] w

/-- A random word of `f`: its template with the free bits randomized, kept if `admission` admits
it for `f`; after 16 refused tries, the template (a reachable corpus word of `f`, an image word of
it by `subsetOf`). -/
def Form.random (f : Form) : Gen Nat := do
  let mut w := f.template
  for _ in [0:16] do
    let r := (← word64) % 2 ^ 32
    let c := (List.range 32).foldl (fun acc i =>
      if bit f.free i then setField acc i 1 (if bit r i then 1 else 0) else acc) f.template
    if admission f.name c then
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
def plainWord (forms : List Form) (keepLink : Bool) : Gen (Option Nat) := do
  let fs := ofKind forms .plain ++ ofKind forms .nop
  for _ in [0:64] do
    let w ← (← pick fs).random
    if plainOk keepLink w then return some w
  return none

/-- A load or store into the window, at `pc`, with `SP` at `sp` (`keepLink`: in a call body). -/
def memoryWords (forms : List Form) (keepLink : Bool) (sp pc : Nat) : Gen (List Nat) := do
  let f ← pick (ofKind forms .memory)
  let size := 2 ^ (f.template / 2 ^ 30)
  -- `opc` (bits 23..22) other than 00 loads into `rt`.
  let load := (f.template / 2 ^ 22) % 4 != 0
  let rt ← do
    let r ← below 32
    pure (if keepLink && load && r = 30 then 29 else r)
  let w ← f.random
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
def bodyWords (forms : List Form) (keepLink : Bool) (sp pc : Nat) : Gen (List Nat) := do
  let n := 1 + (← below 3)
  let mut ws : List Nat := []
  for _ in [0:n] do
    if (← below 3) = 0 then
      ws := ws ++ (← memoryWords forms keepLink sp (pc + 4 * ws.length))
    else if let some w ← plainWord forms keepLink then ws := ws ++ [w]
  return ws

/-- One unit at `pc` (the unit's index is `i`, the block has `n` units). -/
def unitAt (forms : List Form) (i n pc : Nat) : Gen Piece := do
  let choice ← below 16
  if choice < 6 then
    return { words := (← plainWord forms false).toList }
  else if choice < 9 then
    return { words := ← memoryWords forms false spStart pc }
  else if choice < 11 then
    let f ← pick (ofKind forms .condBranch ++ ofKind forms .jump)
    let target := i + 1 + (← below (n - i))
    return { words := [← f.random], branch := some (0, target) }
  else if choice < 13 then
    -- `bl body; b after; body; ret x30`
    let body ← bodyWords forms true spStart (pc + 8)
    let bl ← (← pick (ofKind forms .call)).random
    let b ← (← pick (ofKind forms .jump)).random
    let ret := setField (← (← pick (ofKind forms .ret)).random) 5 5 30
    return { words := [withOffset .call bl 2, withOffset .jump b (body.length + 2)] ++ body ++ [ret] }
  else if choice < 15 then
    -- `sub sp, sp, #16k; body; add sp, sp, #16k`
    let k := 16 * (1 + (← below 4))
    let body ← bodyWords forms false (spStart - k) (pc + 4)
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
def blockWords (forms : List Form) : Gen (List Nat) := do
  let n := 4 + (← below 9)
  let mut units : Array Piece := #[]
  let mut pc := blockStart
  for i in [0:n] do
    let u ← unitAt forms i n pc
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
def generate (forms : List Form) (seed index : Nat) : Except String Vector := do
  requireForms forms
  let gen : Gen Vector := do
    let block ← blockWords forms
    let mut table : List Nat := []
    for _ in [0:31] do table := table ++ [← value64]
    -- Flag-seed operands: random, or a pair that sets `Z` or `V`.
    let (a, b) ← match ← below 4 with
      | 0 => do let x ← value64; pure (x, x)
      | 1 => pure (0, 2 ^ 63)
      | 2 => pure (2 ^ 63, 1)
      | _ => do pure ((← value64), (← value64))
    let ff ← pick (flagForms forms)
    let fw ← ff.random
    -- `Rd = 31` (flags only), `Rn = x0`, `Rm = x1` for the register forms.
    let fw := setField (setField fw 0 5 31) 5 5 0
    let fw := if (fw / 2 ^ 27) % 2 = 1 then setField fw 16 5 1 else fw  -- register forms
    let mut window : List UInt8 := []
    for _ in [0:windowSize] do window := window ++ [UInt8.ofNat (← below 256)]
    let udfF ← pick (ofKind forms .udf)
    let udf ← udfF.random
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

/-! ## Generated vectors -/

/-- A generated vector with its image and epilogue address. -/
structure Generated where
  v : Vector
  bytes : ByteArray
  epilogue : Nat

/-- Vector `index` of `seed` with its image: the vectors the conformance check records and replays. -/
def generated (forms : List Form) (seed index : Nat) : Except String Generated := do
  let v ← generate forms seed index
  return ⟨v, ← v.elf forms, ← v.epilogueAt forms⟩

end ConcreteChecks.NativeImage.IsaGenerator
