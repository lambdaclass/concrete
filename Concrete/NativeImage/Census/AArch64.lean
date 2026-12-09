/-!
# AArch64 encoding classes for the opcode census (R-0754 M1)

Every A64 instruction is one little-endian 32-bit word. The classifier follows the top-level
encoding index of the Arm Architecture Reference Manual (DDI 0487, section C4.1) down to each
instruction class and keeps the fields that select the instruction within it (`sf`, `opc`, `op`,
`S`, `size`, `V`, `L`, the addressing mode, shift and extend types, the system-register or hint
encoding, the exception-generating immediate). Register numbers and immediate operands are dropped.
SIMD and floating-point data-processing words are named by the word with `Rd` and `Rn` cleared,
which over-splits them but never merges two instructions.

This is census tooling, not the checker's decoder, and nothing here is trusted by a theorem.
Words outside the classes listed are reported with their exact value.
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
def dpImm (w : Nat) : String :=
  match bits w 25 23 with
  | 0 | 1 => s!"adr op={bits w 31 31}"
  | 2 => s!"addsub.imm sf={bits w 31 31} op={bits w 30 30} S={bits w 29 29} sh={bits w 22 22}"
  | 3 => s!"addsub.imm-tags sf={bits w 31 31} op={bits w 30 30} S={bits w 29 29}"
  | 4 => s!"logical.imm sf={bits w 31 31} opc={bin w 30 29} N={bits w 22 22}"
  | 5 => s!"movewide sf={bits w 31 31} opc={bin w 30 29}"
  | 6 => s!"bitfield sf={bits w 31 31} opc={bin w 30 29} N={bits w 22 22}"
  | _ => s!"extract sf={bits w 31 31} op21={bin w 30 29} N={bits w 22 22} o0={bits w 21 21}"

/-- Branches, exception generation and system instructions (`op0 = 101x`). -/
def branch (w : Nat) : String :=
  let op0 := bits w 31 29
  if op0 = 2 ∧ bits w 25 25 = 0 then s!"b.cond o1={bits w 24 24} o0={bits w 4 4}"
  else if op0 = 6 ∧ bits w 25 24 = 0 then
    s!"exception opc={bin w 23 21} op2={bin w 4 2} LL={bin w 1 0} imm16={bits w 20 5}"
  else if op0 = 6 ∧ bits w 25 22 = 4 then
    let l := bits w 21 21
    let sop0 := bits w 20 19
    let op1 := bits w 18 16
    let crn := bits w 15 12
    let crm := bits w 11 8
    let op2 := bits w 7 5
    if sop0 = 0 ∧ crn = 2 ∧ l = 0 then s!"hint CRm={crm} op2={op2}"
    else if sop0 = 0 ∧ crn = 3 ∧ l = 0 then s!"barrier op1={op1} CRm={crm} op2={op2}"
    else if sop0 = 0 ∧ crn = 4 ∧ l = 0 then s!"pstate op1={op1} op2={op2}"
    else if sop0 = 1 then s!"sys L={l} op1={op1} CRn={crn} CRm={crm} op2={op2}"
    else if 2 ≤ sop0 then
      s!"{if l = 1 then "mrs" else "msr"} S{sop0}_{op1}_C{crn}_C{crm}_{op2}"
    else s!"system {hex8 w}"
  else if op0 = 6 ∧ bits w 25 25 = 1 then
    s!"branch.reg opc={bin w 24 21} op2={bin w 20 16} op3={bin w 15 10} op4={bin w 4 0}"
  else if bits w 30 29 = 0 then s!"branch.imm op={bits w 31 31}"
  else if bits w 30 29 = 1 ∧ bits w 25 25 = 0 then s!"cbz sf={bits w 31 31} op={bits w 24 24}"
  else if bits w 30 29 = 1 then s!"tbz op={bits w 24 24}"
  else s!"unallocated.branch {hex8 w}"

/-- Loads and stores (`op0 = x1x0`). -/
def loadStore (w : Nat) : String :=
  let op0 := bits w 31 28
  let v := bits w 26 26
  let op2 := bits w 24 23
  let size := bin w 31 30
  let opc := bin w 23 22
  if op0 % 4 = 0 ∧ v = 0 ∧ op2 < 2 then
    s!"ldst.exclusive size={size} o2={bits w 23 23} L={bits w 22 22} o1={bits w 21 21} o0={bits w 15 15}"
  else if op0 % 4 = 1 ∧ op2 < 2 then s!"ldr.literal opc={size} V={v}"
  else if op0 % 4 = 2 then
    let mode := match op2 with | 0 => "noalloc" | 1 => "post" | 2 => "offset" | _ => "pre"
    s!"ldst.pair.{mode} opc={size} V={v} L={bits w 22 22}"
  else if op0 % 4 = 3 ∧ op2 < 2 then
    if bits w 21 21 = 0 then
      let mode := match bits w 11 10 with
        | 0 => "unscaled" | 1 => "post" | 2 => "unprivileged" | _ => "pre"
      s!"ldst.{mode} size={size} V={v} opc={opc}"
    else match bits w 11 10 with
      | 0 => s!"atomic size={size} V={v} A={bits w 23 23} R={bits w 22 22} o3={bits w 15 15} opc={bin w 14 12}"
      | 2 => s!"ldst.regoff size={size} V={v} opc={opc} option={bin w 15 13} S={bits w 12 12}"
      | _ => s!"ldst.pac size={size} V={v} M={bits w 23 23} W={bits w 11 11}"
  else if op0 % 4 = 3 then s!"ldst.uimm size={size} V={v} opc={opc}"
  else s!"ldst.other {hex8 w}"

/-- Data processing, register (`op0 = x101`). -/
def dpReg (w : Nat) : String :=
  let sf := bits w 31 31
  let op1 := bits w 28 28
  let op2 := bits w 24 21
  if op1 = 0 then
    if op2 < 8 then s!"logical.shift sf={sf} opc={bin w 30 29} N={bits w 21 21} shift={bin w 23 22}"
    else if op2 % 2 = 0 then
      s!"addsub.shift sf={sf} op={bits w 30 30} S={bits w 29 29} shift={bin w 23 22}"
    else s!"addsub.ext sf={sf} op={bits w 30 30} S={bits w 29 29} opt={bin w 23 22} option={bin w 15 13}"
  else if op2 = 0 ∧ bits w 15 10 = 0 then s!"adc sf={sf} op={bits w 30 30} S={bits w 29 29}"
  else if op2 = 2 then
    s!"ccmp sf={sf} op={bits w 30 30} S={bits w 29 29} imm={bits w 11 11} o2={bits w 10 10} o3={bits w 4 4}"
  else if op2 = 4 then s!"csel sf={sf} op={bits w 30 30} S={bits w 29 29} op2={bin w 11 10}"
  else if op2 = 6 ∧ bits w 30 30 = 1 then
    s!"dp1 sf={sf} S={bits w 29 29} opcode2={bin w 20 16} opcode={bin w 15 10}"
  else if op2 = 6 then s!"dp2 sf={sf} S={bits w 29 29} opcode={bin w 15 10}"
  else if 8 ≤ op2 then
    s!"dp3 sf={sf} op54={bin w 30 29} op31={bin w 23 21} o0={bits w 15 15}"
  else s!"dpreg.other {hex8 w}"

/-- The encoding class of one A64 word. -/
def classify (w : Nat) : String :=
  let op0 := bits w 28 25
  if op0 = 0 then (if bits w 31 16 = 0 then s!"udf" else s!"reserved {hex8 w}")
  else if op0 = 1 ∨ op0 = 3 then s!"unallocated {hex8 w}"
  else if op0 = 2 then s!"sve {hex8 w}"
  else if op0 = 8 ∨ op0 = 9 then dpImm w
  else if op0 = 10 ∨ op0 = 11 then branch w
  else if op0 % 2 = 0 then loadStore w -- x1x0
  else if op0 % 8 = 5 then dpReg w -- x101
  else s!"simd.fp {hex8 (w - w % 1024)}" -- x111: Rd (4..0) and Rn (9..5) cleared

/-- Little-endian word at `i`. -/
def word (bytes : ByteArray) (i : Nat) : Nat :=
  (bytes.data[i]?.getD 0).toNat + 256 * ((bytes.data[i + 1]?.getD 0).toNat +
    256 * ((bytes.data[i + 2]?.getD 0).toNat + 256 * (bytes.data[i + 3]?.getD 0).toNat))

/-- The classes of the words in `bytes[lo, hi)` from `lo`, in address order; a trailing partial
word is reported as such. Structural on the word count. -/
def sweep (bytes : ByteArray) (hi : Nat) : Nat → Nat → List String → List String
  | 0, _, acc => acc.reverse
  | n + 1, i, acc =>
    if hi ≤ i then acc.reverse
    else if hi < i + 4 then (s!"partial-word {hi - i}" :: acc).reverse
    else sweep bytes hi n (i + 4) (classify (word bytes i) :: acc)

def forms (bytes : ByteArray) (lo hi : Nat) : List String :=
  sweep bytes hi ((hi - lo) / 4 + 1) lo []

end Concrete.NativeImage.Census.AArch64
