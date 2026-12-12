import Concrete.NativeImage.Census.Insn

/-!
# AArch64 encoding classes for the opcode census (R-0754)

Every A64 instruction is one little-endian 32-bit word. The classifier follows the top-level
encoding index of the Arm Architecture Reference Manual (DDI 0487, section C4.1) down to each
instruction class and names the form by selected encoding fields of it (`sf`, `opc`, `op`,
`S`, `size`, `V`, `L`, the addressing mode, shift and extend types, the system-register or hint
encoding, the exception-generating immediate). Register numbers and immediate operands are dropped.
SIMD and floating-point data-processing words are named by the word with bits 9..0 (the `Rd` and
`Rn` positions) cleared. That over-splits most of them, but it merges the instructions whose
selecting bits lie in those positions, such as `fcmp`, `fcmpe` and their compare-with-zero forms,
or `fccmp` and `fccmpe`. The census check refuses a form whose words in an image `llvm-objdump`
prints with mnemonics of two instructions (`scripts/checks/compiler/native_image_census.lean`,
`formsFunctional`), which catches `fcmp` with `fcmpe`, but not `fcmp` with a register and with
zero, which print alike.

This is census tooling, not the checker's decoder, and nothing here is trusted by a theorem. A
class function returns `none` for the unallocated encodings it checks for: the unallocated and SVE
top-level groups, `udf` with a nonzero upper half, `opc = 01` and 32-bit `hw ≥ 2` move-wide words,
system words outside the hint, barrier, PSTATE, `sys` and system-register forms, and the load/store
and register data-processing combinations no class covers. Such words are reported as
`unknown <word>` and counted as undecoded. The classes do not check every field, so some
unallocated words still get a class name, among them exception-generation words with unallocated
`opc`/`op2`/`LL`, unconditional-branch-register words with unallocated `opc`/`op2`/`op3`/`op4`,
load/store words with unallocated `size`/`opc` combinations, and every `simd.fp` word. Inside the
executable sections the census check refuses an image where the census and `llvm-objdump` disagree
on whether a word is unknown (`<unknown>`), which catches such a word there; outside those sections
it refuses a census-reachable word and accepts an unreached one, whatever its class (`scripts/checks/compiler/native_image_census.lean`, `crossCheck`). Each
word also reports its control flow, the addresses it computes (`adr`, `adrp` with a following
`add`), and its effect on `x8` (the system-call number register).
-/

namespace Concrete.NativeImage.Census.AArch64

/-- Bits `hi..lo` of `w`. -/
def bits (w hi lo : Nat) : Nat := (w / 2 ^ lo) % 2 ^ (hi + 1 - lo)

def hex8 (n : Nat) : String :=
  let d := Nat.toDigits 16 n
  String.ofList (List.replicate (8 - d.length) '0' ++ d)

def bin (w hi lo : Nat) : String :=
  let n := hi + 1 - lo
  let d := Nat.toDigits 2 (bits w hi lo)
  String.ofList (List.replicate (n - d.length) '0' ++ d)

/-- Data processing, immediate (`op0 = 100x`). -/
def dpImm (w : Nat) : Option String :=
  match bits w 25 23 with
  | 0 | 1 => some s!"adr op={bits w 31 31}"
  | 2 => some s!"addsub.imm sf={bits w 31 31} op={bits w 30 30} S={bits w 29 29} sh={bits w 22 22}"
  | 3 => some s!"addsub.imm-tags sf={bits w 31 31} op={bits w 30 30} S={bits w 29 29}"
  | 4 => some s!"logical.imm sf={bits w 31 31} opc={bin w 30 29} N={bits w 22 22}"
  | 5 =>
    -- `opc = 01` is unallocated, and so is a 32-bit move with `hw` 2 or 3 (a shift past bit 31).
    if bits w 30 29 = 1 ∨ (bits w 31 31 = 0 ∧ 2 ≤ bits w 22 21) then none
    else some s!"movewide sf={bits w 31 31} opc={bin w 30 29}"
  | 6 => some s!"bitfield sf={bits w 31 31} opc={bin w 30 29} N={bits w 22 22}"
  | _ => some s!"extract sf={bits w 31 31} op21={bin w 30 29} N={bits w 22 22} o0={bits w 21 21}"

/-- Branches, exception generation and system instructions (`op0 = 101x`). -/
def branch (w : Nat) : Option String :=
  let op0 := bits w 31 29
  if op0 = 2 ∧ bits w 25 25 = 0 then some s!"b.cond o1={bits w 24 24} o0={bits w 4 4}"
  else if op0 = 6 ∧ bits w 25 24 = 0 then
    some s!"exception opc={bin w 23 21} op2={bin w 4 2} LL={bin w 1 0} imm16={bits w 20 5}"
  else if op0 = 6 ∧ bits w 25 22 = 4 then
    let l := bits w 21 21
    let sop0 := bits w 20 19
    let op1 := bits w 18 16
    let crn := bits w 15 12
    let crm := bits w 11 8
    let op2 := bits w 7 5
    let rt := bits w 4 0
    -- C4.1.95 (system instructions): hints and barriers have op1 = 3 and Rt = 31; PSTATE
    -- accesses have Rt = 31.
    if sop0 = 0 ∧ crn = 2 ∧ l = 0 ∧ op1 = 3 ∧ rt = 31 then some s!"hint CRm={crm} op2={op2}"
    else if sop0 = 0 ∧ crn = 3 ∧ l = 0 ∧ op1 = 3 ∧ rt = 31 then
      some s!"barrier CRm={crm} op2={op2}"
    else if sop0 = 0 ∧ crn = 4 ∧ l = 0 ∧ rt = 31 then some s!"pstate op1={op1} op2={op2}"
    else if sop0 = 1 then some s!"sys L={l} op1={op1} CRn={crn} CRm={crm} op2={op2}"
    else if 2 ≤ sop0 then
      some s!"{if l = 1 then "mrs" else "msr"} S{sop0}_{op1}_C{crn}_C{crm}_{op2}"
    else none
  else if op0 = 6 ∧ bits w 25 25 = 1 then
    some s!"branch.reg opc={bin w 24 21} op2={bin w 20 16} op3={bin w 15 10} op4={bin w 4 0}"
  else if bits w 30 29 = 0 then some s!"branch.imm op={bits w 31 31}"
  else if bits w 30 29 = 1 ∧ bits w 25 25 = 0 then some s!"cbz sf={bits w 31 31} op={bits w 24 24}"
  else if bits w 30 29 = 1 then some s!"tbz op={bits w 24 24}"
  else none

/-- Loads and stores (`op0 = x1x0`). -/
def loadStore (w : Nat) : Option String :=
  let op0 := bits w 31 28
  let v := bits w 26 26
  let op2 := bits w 24 23
  let size := bin w 31 30
  let opc := bin w 23 22
  if op0 % 4 = 0 ∧ v = 0 ∧ op2 < 2 then
    some s!"ldst.exclusive size={size} o2={bits w 23 23} L={bits w 22 22} o1={bits w 21 21} o0={bits w 15 15}"
  else if op0 % 4 = 1 ∧ op2 < 2 then some s!"ldr.literal opc={size} V={v}"
  else if op0 % 4 = 2 then
    let mode := match op2 with | 0 => "noalloc" | 1 => "post" | 2 => "offset" | _ => "pre"
    some s!"ldst.pair.{mode} opc={size} V={v} L={bits w 22 22}"
  else if op0 % 4 = 3 ∧ op2 < 2 then
    if bits w 21 21 = 0 then
      let mode := match bits w 11 10 with
        | 0 => "unscaled" | 1 => "post" | 2 => "unprivileged" | _ => "pre"
      some s!"ldst.{mode} size={size} V={v} opc={opc}"
    else match bits w 11 10 with
      | 0 => some s!"atomic size={size} V={v} A={bits w 23 23} R={bits w 22 22} o3={bits w 15 15} opc={bin w 14 12}"
      | 2 => some s!"ldst.regoff size={size} V={v} opc={opc} option={bin w 15 13} S={bits w 12 12}"
      | _ => some s!"ldst.pac size={size} V={v} M={bits w 23 23} W={bits w 11 11}"
  else if op0 % 4 = 3 then some s!"ldst.uimm size={size} V={v} opc={opc}"
  else none

/-- Data processing, register (`op0 = x101`). -/
def dpReg (w : Nat) : Option String :=
  let sf := bits w 31 31
  let op1 := bits w 28 28
  let op2 := bits w 24 21
  if op1 = 0 then
    if op2 < 8 then some s!"logical.shift sf={sf} opc={bin w 30 29} N={bits w 21 21} shift={bin w 23 22}"
    else if op2 % 2 = 0 then
      some s!"addsub.shift sf={sf} op={bits w 30 30} S={bits w 29 29} shift={bin w 23 22}"
    else some s!"addsub.ext sf={sf} op={bits w 30 30} S={bits w 29 29} opt={bin w 23 22} option={bin w 15 13}"
  else if op2 = 0 ∧ bits w 15 10 = 0 then some s!"adc sf={sf} op={bits w 30 30} S={bits w 29 29}"
  else if op2 = 2 then
    some s!"ccmp sf={sf} op={bits w 30 30} S={bits w 29 29} imm={bits w 11 11} o2={bits w 10 10} o3={bits w 4 4}"
  else if op2 = 4 then some s!"csel sf={sf} op={bits w 30 30} S={bits w 29 29} op2={bin w 11 10}"
  else if op2 = 6 ∧ bits w 30 30 = 1 then
    some s!"dp1 sf={sf} S={bits w 29 29} opcode2={bin w 20 16} opcode={bin w 15 10}"
  else if op2 = 6 then some s!"dp2 sf={sf} S={bits w 29 29} opcode={bin w 15 10}"
  else if 8 ≤ op2 then
    some s!"dp3 sf={sf} op54={bin w 30 29} op31={bin w 23 21} o0={bits w 15 15}"
  else none

/-- The encoding class of one A64 word, `none` for a word no class allocates. -/
def classify (w : Nat) : Option String :=
  let op0 := bits w 28 25
  if op0 = 0 then (if bits w 31 16 = 0 then some "udf" else none)
  else if op0 = 1 ∨ op0 = 3 ∨ op0 = 2 then none -- unallocated, and SVE (not in the census tables)
  else if op0 = 8 ∨ op0 = 9 then dpImm w
  else if op0 = 10 ∨ op0 = 11 then branch w
  else if op0 % 2 = 0 then loadStore w -- x1x0
  else if op0 % 8 = 5 then dpReg w -- x101
  else some s!"simd.fp {hex8 (w - w % 1024)}" -- x111: Rd (4..0) and Rn (9..5) cleared

/-- `v`, a `n`-bit two's-complement field, as an integer. -/
def signedBits (v n : Nat) : Int :=
  if v < 2 ^ (n - 1) then v else (v : Int) - 2 ^ n

/-- The control flow of the word `w` at `addr`. -/
def flowOf (w addr : Nat) : Flow :=
  let op0 := bits w 28 25
  if op0 = 0 then .stop
  else if op0 = 10 ∨ op0 = 11 then
    let top := bits w 31 29
    if top = 2 ∧ bits w 25 25 = 0 then .branch (addSigned addr (signedBits (bits w 23 5) 19 * 4))
    else if top = 6 ∧ bits w 25 24 = 0 then
      if bits w 23 21 = 0 ∧ bits w 1 0 = 1 then .syscall else .stop
    else if top = 6 ∧ bits w 25 22 = 4 then .next
    else if top = 6 ∧ bits w 25 25 = 1 then
      match bits w 24 21 with
      | 0 | 8 => .indirectJump
      | 1 | 9 => .indirectCall
      | 2 => .ret
      | _ => .stop
    else if bits w 30 29 = 0 then
      let target := addSigned addr (signedBits (bits w 25 0) 26 * 4)
      if bits w 31 31 = 1 then .call target else .jump target
    else if bits w 30 29 = 1 ∧ bits w 25 25 = 0 then
      .branch (addSigned addr (signedBits (bits w 23 5) 19 * 4))
    else if bits w 30 29 = 1 then .branch (addSigned addr (signedBits (bits w 18 5) 14 * 4))
    else .stop
  else .next

/-- The page or address an `adr`/`adrp` at `addr` computes, with its destination register. -/
def adrTarget (w addr : Nat) : Option (Nat × Nat × Bool) :=
  if bits w 28 24 = 16 then
    let imm := signedBits (bits w 23 5 * 4 + bits w 30 29) 21
    if bits w 31 31 = 1 then some (bits w 4 0, addSigned (addr - addr % 4096) (imm * 4096), true)
    else some (bits w 4 0, addSigned addr imm, false)
  else none

/-- The effect on `x8`, by a bit-field heuristic: a move-wide word with `opc = 10` (`movz`) and
`Rd = 8` sets it; a call or indirect call clobbers it (`x8` is the indirect result register); a
word whose flow is `next` clobbers it when its bits 4..0 are 8, or, in the load/store classes, bits 14..10,
9..5 or 20..16 are 8; any other word, `svc` included, keeps it. -/
def numberOf (w : Nat) (flow : Flow) : NumberEffect :=
  let op0 := bits w 28 25
  let rd := bits w 4 0
  if (op0 = 8 ∨ op0 = 9) ∧ bits w 25 23 = 5 ∧ bits w 30 29 = 2 ∧ rd = 8 then
    .sets (bits w 20 5 * 2 ^ (16 * bits w 22 21))
  else match flow with
    | .call _ | .indirectCall => .clobbers
    | .next =>
      let ldst := op0 % 2 = 0 ∧ op0 ≠ 0 ∧ op0 ≠ 2 ∧ op0 ≠ 8 ∧ op0 ≠ 10
      let names := rd = 8 ∨ ldst ∧ (bits w 14 10 = 8 ∨ bits w 9 5 = 8 ∨ bits w 20 16 = 8)
      if names then .clobbers else .keeps
    | _ => .keeps

/-- Little-endian word at `i` through `get`. -/
def word (get : Nat → Option Nat) (i : Nat) : Option Nat := do
  let b0 ← get i
  let b1 ← get (i + 1)
  let b2 ← get (i + 2)
  let b3 ← get (i + 3)
  pure (b0 + 256 * (b1 + 256 * (b2 + 256 * b3)))

/-- The word at `addr`, given for each register the page of the last `adrp` the sweep met that
targets it (`sweep`), not the register's value in any execution. -/
def decode (w addr : Nat) (pages : List (Nat × Nat)) : Insn :=
  let flow := flowOf w addr
  let adr := adrTarget w addr
  -- `add Xd, Xn, #imm12` (64-bit, no flags) after `adrp Xn` completes an address.
  let paired :=
    if bits w 31 22 = 0x244 then
      (pages.lookup (bits w 9 5)).map fun page => page + bits w 21 10
    else none
  let constants := (match adr with | some (_, a, _) => [a] | none => []) ++ paired.toList
  match classify w with
  | some form => { address := addr, length := 4, form, known := true, flow, constants,
                   number := numberOf w flow }
  | none => { address := addr, length := 4, form := s!"unknown {hex8 w}", known := false,
              flow := .stop, constants := [], number := .clobbers }

/-- The words in `[i, hi)`, in address order, recording for each register the page of the last
swept `adrp` into it (other writes to the register do not clear it; the result is only a candidate
for `add` pairing). Where fewer than four bytes remain or a four-byte read fails, one terminal
unknown `partial-word` record covers the rest of the range. Structural on the word count. -/
def sweep (get : Nat → Option Nat) (hi : Nat) :
    Nat → Nat → List (Nat × Nat) → List Insn → List Insn
  | 0, _, _, acc => acc.reverse
  | n + 1, i, pages, acc =>
    if hi ≤ i then acc.reverse
    else match (if hi < i + 4 then none else word get i) with
      | none =>
        ({ address := i, length := hi - i, form := s!"partial-word {hi - i}", known := false,
           flow := .stop, constants := [], number := .clobbers } :: acc).reverse
      | some w =>
        let insn := decode w i pages
        -- A page stays associated with its register until another `adrp` replaces it: a stale
        -- pairing only adds a candidate root, which the census filters to instruction addresses.
        let pages := match adrTarget w i with
          | some (rd, page, true) => (rd, page) :: pages.filter (·.1 != rd)
          | _ => pages
        sweep get hi n (i + 4) pages (insn :: acc)

/-- The instructions at `[lo, hi)` read through `get`, in address order. -/
def insns (get : Nat → Option Nat) (lo hi : Nat) : List Insn :=
  sweep get hi ((hi - lo) / 4 + 1) lo [] []

end Concrete.NativeImage.Census.AArch64
