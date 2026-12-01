import ConcreteSpec.Spec.Outcome

/-!
# Scalars, failure and arithmetic

PROPOSED: not normative until the owner freezes Core (ROADMAP A2c). Part of `ConcreteSpec.Spec`;
see `ConcreteSpec/README.md`. Foundation contract C2. The authority map below records
current decisions; historical approval annotations are not authority.

An integer value *is* a mathematical integer within its type's range; its bits are a separate,
derived thing (`toBits`, `ofBits`). The widths are the ones the type names say, `i8` … `i64` and
`u8` … `u64` (TYPE-19); there is no target-sized integer here (question 7 keeps `u64` lengths, Q3.5).
Signed values are two's complement.

**Operations** (no hidden traps, 2026-11-06; OD10, OD99, OD114, ARITH-4):

- *Checked* operations (`checked`) return `Except ArithmeticError`: the decided
  `Result<T, ArithmeticError>`, with `ArithmeticError { Overflow, DivisionByZero, InvalidShift }`.
  A handled error is an ordinary value, never a trap.
- *Plain* operations (`plain`) mean the same, but a failure is a trap of the matching kind. Safe code
  is admitted only with closed evidence that a plain operation does not fail; trusted code may reach
  the trap.
- *Wrapping* and *saturating* add, subtract and multiply (`wrapping`, `saturating`) never fail: they
  compute modulo `2^bits`, or clamp to the range.
- Division truncates toward zero and a nonzero remainder takes the dividend's sign (OD114). A zero
  divisor is `DivisionByZero`; signed `MIN / -1` and `MIN % -1` are `Overflow`.
- A shift count `c` is valid when `0 ≤ c < bits`; otherwise `InvalidShift`. A valid left shift
  discards the bits shifted out; a right shift sign-fills a signed value and zero-fills an unsigned
  one.
- Bitwise and, or, xor and not act on the bit patterns.

**Conversions.** The lossless conversion `widen(type: T, x)` preserves the value. OD11's
value-domain rule (ARITH-5) permits it exactly when every source value belongs to the target
type. For integers, the source range must lie inside the target's (`Lossless`). The checked
conversion `try_convert` returns `Except OutOfRange` (OD106), a different error type from
`ArithmeticError`. A lossy integer conversion keeps the low bits of the target's
width (`wrap`); the names of the lossy conversions are OD99's.

**Errors are not trap kinds.** `ArithmeticError` and `OutOfRange` are values a program handles;
`TrapKind` (in `Outcome`) names why a run stopped. `ArithmeticError.trapKind` is the one map from
the first to the second, used by the plain operations (docs/decisions.md#recovered-59-4).

**Contracts: machine and exact arithmetic** (OD12, OD145; docs/decisions.md#recovered-59-10). A
contract term says which arithmetic it means: a *machine* operation at a width (`CTerm.machine`),
which means exactly the runtime operation and is undefined where that one fails, or *exact*
arithmetic on mathematical integers (`CTerm.exact`), which never overflows. The reserved keyword
in `exact { expr }` opens the exact arithmetic boundary in a proof expression (docs/decisions.md#decided-2026-11-27-token-ballot).

Authority (all links refer to docs/decisions.md on the reconstruction base):

- Integer widths: #od126 (widths follow the type names) and
  #decided-2026-11-08-language-literals (the eight integer types).
- Checked/plain failures, named wrapping and saturating arithmetic, shift counts:
  #od10 as revised by #decided-project-no-hidden-traps; its checked-operation
  follow-up explicitly specifies signed MIN division/remainder overflow and
  shift-count-only failure. Division's rounding and remainder sign: #od114.
- Conversion value domains: #od11; named lossy conversions: #od99;
  checked conversion's separate Result error: #od106. Removal of `as`:
  #recovered-59-11. The surface spellings follow #decided-2026-11-27-token-ballot.
- Machine/exact contracts: #od12, #od145 and #recovered-59-10.
- Arithmetic error to trap mapping: #decided-project-no-hidden-traps and
  trap spellings #recovered-59-4. The trap vocabulary itself is imported.
- Character construction and projection: #decided-2026-11-12-char.

Held, with dependent examples and proofs omitted: new Boolean bit-encoding and
Boolean-to-integer definitions, pending owner authority (ISS-0069). #od126 fixes
size, not encoding; #od11 does not choose a numeric mapping. For Boolean storage
bytes this module defers to the existing definition in Spec/Rep.lean (false = 0,
true = 1; other or uninitialized bytes invalid), without extending or reversing it.
That existing behavior remains an authority conflict tracked by ISS-0069; it is
not authority for a Boolean-to-integer conversion.
SPARK-style character conversion preconditions, floats and constant-expression
restrictions are also held. The five items in #decided-2026-11-08-recovery-queue, U+FEFF scope,
bare CR in comments and path-character policy supply no scalar rule here.

Floats come at slice 26; nothing here decides their rules.
-/

namespace ConcreteSpec.Core

/-- The integer types (TYPE-19). -/
inductive IntTy where
  | i8 | i16 | i32 | i64
  | u8 | u16 | u32 | u64
  deriving DecidableEq, Repr

namespace IntTy

/-- The width in bits, as the name says. -/
def bits : IntTy → Nat
  | .i8 | .u8 => 8
  | .i16 | .u16 => 16
  | .i32 | .u32 => 32
  | .i64 | .u64 => 64

/-- The stored width of an integer type, in bytes. -/
def byteSize (t : IntTy) : Nat := t.bits / 8

/-- Whether the type is signed. -/
def signed : IntTy → Bool
  | .i8 | .i16 | .i32 | .i64 => true
  | _ => false

/-- The smallest value: `-2^(bits-1)` for a signed type, `0` for an unsigned one. -/
def min (t : IntTy) : Int := if t.signed then -((2 : Int) ^ (t.bits - 1)) else 0

/-- The largest value: `2^(bits-1) - 1` for a signed type, `2^bits - 1` for an unsigned one. -/
def max (t : IntTy) : Int :=
  if t.signed then (2 : Int) ^ (t.bits - 1) - 1 else (2 : Int) ^ t.bits - 1

/-- `n` is a value of type `t`. -/
def InRange (t : IntTy) (n : Int) : Prop := t.min ≤ n ∧ n ≤ t.max

instance (t : IntTy) (n : Int) : Decidable (t.InRange n) := by unfold InRange; infer_instance

/-- Every integer type, once each. -/
def all : List IntTy := [.i8, .i16, .i32, .i64, .u8, .u16, .u32, .u64]

end IntTy

/-! ## Bits -/

/-- The bit pattern of the integer payload `n` at `width` bits, given by
`n` modulo `2^width` (two's complement for a negative `n`). -/
def toBitsAtWidth (width : Nat) (n : Int) : Nat := (n % (2 : Int) ^ width).toNat

/-- The bit pattern of `n` at the width of its integer type `t`. -/
def toBits (t : IntTy) (n : Int) : Nat := toBitsAtWidth t.bits n

/-- The value a bit pattern `m` denotes in `t`: `m`, or `m - 2^bits` for a signed type whose top
bit is set. -/
def ofBits (t : IntTy) (m : Nat) : Int :=
  if t.signed = true ∧ m ≥ 2 ^ (t.bits - 1) then (m : Int) - (2 : Int) ^ t.bits else (m : Int)

/-- `n` reduced into `t`'s range modulo `2^bits`: what a wrapping operation and a lossy integer
conversion give. -/
def wrap (t : IntTy) (n : Int) : Int := ofBits t (toBits t n)

/-- `n` clamped to `t`'s range: what a saturating operation gives. -/
def saturate (t : IntTy) (n : Int) : Int :=
  if n < t.min then t.min else if t.max < n then t.max else n



/-! ## Errors -/

/-- The error a checked arithmetic operation returns (the no-hidden-traps decision's spellings,
2026-11-06). -/
inductive ArithmeticError where
  | overflow
  | divisionByZero
  | invalidShift
  deriving DecidableEq, Repr

/-- The error `try_convert` returns (OD106): the value is not a value of the target type. -/
inductive OutOfRange where
  | outOfRange
  deriving DecidableEq, Repr

/-- The trap kind of a plain operation that fails with this error. -/
def ArithmeticError.trapKind : ArithmeticError → TrapKind
  | .overflow => .overflow
  | .divisionByZero => .divisionByZero
  | .invalidShift => .invalidShift

/-! ## Operations -/

/-- The binary arithmetic operations. -/
inductive ArithOp where
  | add | sub | mul | div | rem | shl | shr
  deriving DecidableEq, Repr

/-- The operations that have wrapping and saturating forms (ARITH-4). -/
inductive WrapOp where
  | add | sub | mul
  deriving DecidableEq, Repr

/-- The bitwise operations. -/
inductive BitOp where
  | and | or | xor
  deriving DecidableEq, Repr

/-- The comparison operators. -/
inductive CmpOp where
  | eq | ne | lt | le | gt | ge
  deriving DecidableEq, Repr

/-- A comparison of two integers. -/
def CmpOp.eval : CmpOp → Int → Int → Bool
  | .eq, a, b => a == b
  | .ne, a, b => a != b
  | .lt, a, b => decide (a < b)
  | .le, a, b => decide (a ≤ b)
  | .gt, a, b => decide (b < a)
  | .ge, a, b => decide (b ≤ a)

/-- The exact result of a wrapping-capable operation. -/
def WrapOp.exact : WrapOp → Int → Int → Int
  | .add, a, b => a + b
  | .sub, a, b => a - b
  | .mul, a, b => a * b

/-- A result, if it is a value of `t`; `Overflow` otherwise. -/
def inRangeOr (t : IntTy) (r : Int) : Except ArithmeticError Int :=
  if t.InRange r then .ok r else .error .overflow

/-- A shift count is valid when `0 ≤ c < bits`. -/
def validShift (t : IntTy) (c : Int) : Bool := decide (0 ≤ c ∧ c < t.bits)

/-- The checked operations: the result, or the reason there is none. Division truncates toward
zero (`Int.tdiv`) and the remainder takes the dividend's sign (`Int.tmod`); signed `MIN % -1` is
`Overflow`, as decided, although its mathematical remainder is `0`. A left shift keeps the low
`bits` bits; a right shift rounds toward negative infinity, which sign-fills a negative signed value
and zero-fills a non-negative one. -/
def checked (t : IntTy) : ArithOp → Int → Int → Except ArithmeticError Int
  | .add, a, b => inRangeOr t (a + b)
  | .sub, a, b => inRangeOr t (a - b)
  | .mul, a, b => inRangeOr t (a * b)
  | .div, a, b => if b = 0 then .error .divisionByZero else inRangeOr t (a.tdiv b)
  | .rem, a, b =>
    if b = 0 then .error .divisionByZero
    else if t.signed = true ∧ a = t.min ∧ b = -1 then .error .overflow
    else .ok (a.tmod b)
  | .shl, a, c => if validShift t c then .ok (wrap t (a * (2 : Int) ^ c.toNat)) else .error .invalidShift
  | .shr, a, c => if validShift t c then .ok (a / (2 : Int) ^ c.toNat) else .error .invalidShift

/-- Checked negation: `Overflow` for signed `MIN`, and for any nonzero unsigned value. -/
def checkedNeg (t : IntTy) (a : Int) : Except ArithmeticError Int := inRangeOr t (-a)

/-- Plain negation: checked negation, with `Overflow` a trap. -/
def plainNeg (t : IntTy) (a : Int) : Res Int :=
  match checkedNeg t a with
  | .ok r => .ok r
  | .error e => .trap e.trapKind

/-- A plain operation: the checked one, with a failure turned into a trap of its kind. -/
def plain (t : IntTy) (op : ArithOp) (a b : Int) : Res Int :=
  match checked t op a b with
  | .ok r => .ok r
  | .error e => .trap e.trapKind

/-- Wrapping add, subtract and multiply: modulo `2^bits`, never failing. -/
def wrapping (t : IntTy) (op : WrapOp) (a b : Int) : Int := wrap t (op.exact a b)

/-- Saturating add, subtract and multiply: clamped to the range, never failing. -/
def saturating (t : IntTy) (op : WrapOp) (a b : Int) : Int := saturate t (op.exact a b)

/-- A bitwise operation on the bit patterns. -/
def bitwise (t : IntTy) : BitOp → Int → Int → Int
  | .and, a, b => ofBits t (toBits t a &&& toBits t b)
  | .or, a, b => ofBits t (toBits t a ||| toBits t b)
  | .xor, a, b => ofBits t (toBits t a ^^^ toBits t b)

/-- Bitwise not: every bit flipped. -/
def bitNot (t : IntTy) (a : Int) : Int := ofBits t (2 ^ t.bits - 1 - toBits t a)

/-! ## Conversions -/

/-- The lossless conversion from `s` to `t` is allowed: every value of `s` is a value of `t`. -/
def Lossless (s t : IntTy) : Prop := t.min ≤ s.min ∧ s.max ≤ t.max

instance (s t : IntTy) : Decidable (Lossless s t) := by unfold Lossless; infer_instance


/-- The checked conversion: the same value if it is a value of `t` (OD106). -/
def tryConvert (t : IntTy) (n : Int) : Except OutOfRange Int :=
  if t.InRange n then .ok n else .error .outOfRange

/-- A lossy integer conversion to `t`: the low `bits` bits of the value, read in `t` (`wrap`). The
surface names of the lossy conversions are OD99's; this is their meaning only. -/
def lossyConvert (t : IntTy) (n : Int) : Int := wrap t n

/-! ## Contracts: machine and exact arithmetic -/

/-- A machine operation in a contract: plain (undefined where it would fail), or one of the named
wrapping or saturating operations (OD145). -/
inductive MachineOp where
  | plain (op : ArithOp)
  | wrapping (op : WrapOp)
  | saturating (op : WrapOp)
  deriving DecidableEq, Repr

/-- Whether the second operand is a shift count, which follows its own rule (`validShift`) and is
not required to be a value of the operation's type. -/
def MachineOp.countOperand : MachineOp → Bool
  | .plain .shl | .plain .shr => true
  | _ => false

/-- The operands a machine operation at width `t` is defined on: values of `t`; a shift count is
judged by the operation itself. -/
def MachineOp.operandsOk (t : IntTy) (op : MachineOp) (x y : Int) : Bool :=
  decide (t.InRange x) && (op.countOperand || decide (t.InRange y))

/-- An arithmetic term of a contract. `machine` means the runtime operation at width `t`; `exact`
means mathematical integers inside the surface boundary `exact { expr }`
(docs/decisions.md#recovered-59-10 and docs/decisions.md#decided-2026-11-27-token-ballot). -/
inductive CTerm where
  | lit (n : Int)
  | var (x : Var)
  | machine (t : IntTy) (op : MachineOp) (a b : CTerm)
  | exact (op : WrapOp) (a b : CTerm)
  deriving DecidableEq

/-- What a contract term denotes, given the values of its variables. `none` where a machine
operation is not defined: an operand that is not a value of its width (the runtime never sees one),
or a plain operation that would fail. A contract that uses such a term carries the obligation that
it is defined. -/
def CTerm.eval (ρ : Var → Option Int) : CTerm → Option Int
  | .lit n => some n
  | .var x => ρ x
  | .machine t op a b => (a.eval ρ).bind fun x => (b.eval ρ).bind fun y =>
    if op.operandsOk t x y = false then none else
    match op with
    | .plain o => match checked t o x y with
      | .ok r => some r
      | .error _ => none
    | .wrapping o => some (wrapping t o x y)
    | .saturating o => some (saturating t o x y)
  | .exact op a b => (a.eval ρ).bind fun x => (b.eval ρ).map fun y => op.exact x y

/-- The exact operation a plain machine add, subtract or multiply means where it is defined. -/
def MachineOp.exactOf? : MachineOp → Option WrapOp
  | .plain .add => some .add
  | .plain .sub => some .sub
  | .plain .mul => some .mul
  | _ => none

/-- A contract term with every plain machine add, subtract and multiply read as exact arithmetic.
Where the original is defined, this one is too, with the same value (`eval_toExact`): a proof may
reason in exact arithmetic once it has the obligations that the machine operations do not fail. -/
def CTerm.toExact : CTerm → CTerm
  | .lit n => .lit n
  | .var x => .var x
  | .machine t op a b => match op.exactOf? with
    | some w => .exact w a.toExact b.toExact
    | none => .machine t op a.toExact b.toExact
  | .exact op a b => .exact op a.toExact b.toExact

/-! ### Examples -/

theorem example_IntTy_all_map_IntTy_bits : IntTy.all.map IntTy.bits = [8, 16, 32, 64, 8, 16, 32, 64] := rfl

theorem example_IntTy_i8_min_IntTy_i8 : IntTy.i8.min = -128 ∧ IntTy.i8.max = 127 ∧ IntTy.u8.max = 255 := by decide

/-- `-2 : i16` is the bit pattern `0xfffe`, and back. -/
theorem example_i16_is_bit_pattern_xfffe_and : toBits .i16 (-2) = 65534 ∧ ofBits .i16 65534 = -2 := by decide

/-- Overflow is an error value of a checked operation; the plain operation traps with kind
`overflow`. -/
theorem example_Overflow_is_error_value_checked_operation : checked .u8 .add 200 56 = .error .overflow := by decide

theorem example_plain_u8_add_trap_overflow : plain .u8 .add 200 56 = .trap .overflow := by decide

theorem example_checked_u8_add_ok : checked .u8 .add 200 55 = .ok 255 := by decide

/-- Division truncates toward zero; the remainder takes the dividend's sign (OD114). -/
theorem example_Division_truncates_toward_zero_remainder_takes : checked .i32 .div (-7) 2 = .ok (-3) ∧ checked .i32 .rem (-7) 2 = .ok (-1) ∧
    checked .i32 .rem 7 (-2) = .ok 1 := by decide

/-- A zero divisor, and signed `MIN / -1` and `MIN % -1`. -/
theorem example_zero_divisor_and_signed_MIN_and : checked .i8 .div 5 0 = .error .divisionByZero := by decide

theorem example_checked_i8_div_error_overflow : checked .i8 .div (-128) (-1) = .error .overflow ∧
    checked .i8 .rem (-128) (-1) = .error .overflow := by decide

/-- Shifts: the count must be below the width; a valid left shift discards outgoing bits; a right
shift sign-fills a signed value and zero-fills an unsigned one. -/
theorem example_Shifts_count_must_be_below_width : checked .u8 .shl 1 8 = .error .invalidShift ∧ checked .u8 .shl 1 (-1) = .error .invalidShift
    := by decide

theorem example_checked_u8_shl_x81_ok : checked .u8 .shl 0x81 1 = .ok 2 ∧ checked .i8 .shl 64 1 = .ok (-128) := by decide

theorem example_checked_i8_shr_ok_checked : checked .i8 .shr (-128) 7 = .ok (-1) ∧ checked .u8 .shr 128 7 = .ok 1 := by decide

/-- Wrapping and saturating forms never fail. -/
theorem example_Wrapping_and_saturating_forms_never_fail : wrapping .u8 .add 200 56 = 0 ∧ saturating .u8 .add 200 56 = 255 ∧
    wrapping .i8 .mul 16 8 = -128 ∧ saturating .i8 .sub (-100) 100 = -128 := by decide

/-- Bitwise operations act on bit patterns. -/
theorem example_Bitwise_operations_act_on_bit_patterns : bitwise .i8 .and (-1) 0x0f = 15 ∧ bitNot .u8 0 = 255 ∧ bitNot .i8 0 = -1 := by decide

/-- The lossless conversion is allowed only when the whole source range fits: `u8` to `i16` yes,
`i8` to `u8` no (`-1` has no `u8` value), `u32` to `i32` no. -/
theorem example_lossless_conversion_is_allowed_only_when : Lossless .u8 .i16 ∧ ¬ Lossless .i8 .u8 ∧ ¬ Lossless .u32 .i32 := by decide

/-- `try_convert` reports `OutOfRange`, a value, not a trap. -/
theorem example_try_convert_reports_OutOfRange_value_not_trap : tryConvert .u8 300 = .error .outOfRange ∧ tryConvert .u8 255 = .ok 255 := by decide

/-- In a contract, machine `u8` addition of 255 and 1 is undefined; exact addition is 256. -/
theorem example_In_contract_machine_u8_addition_and : (CTerm.machine .u8 (.plain .add) (.lit 255) (.lit 1)).eval (fun _ => none) = none ∧
    (CTerm.exact .add (.lit 255) (.lit 1)).eval (fun _ => none) = some 256 ∧
    (CTerm.machine .u8 (.wrapping .add) (.lit 255) (.lit 1)).eval (fun _ => none) = some 0 := by
  decide

/-- A machine term is not defined on an operand outside its width: `300` is no `u8`, so even the
wrapping sum is undefined. A shift count need not be a value of the type, only a valid count. -/
theorem example_machine_term_is_not_defined_on : (CTerm.machine .u8 (.wrapping .add) (.lit 300) (.lit 1)).eval (fun _ => none) = none ∧
    (CTerm.machine .u8 (.plain .shl) (.lit 1) (.lit 7)).eval (fun _ => none) = some 128 := by
  decide


/-- Negation: `-(-128)` overflows `i8` (there is no wrapping negation: ARITH-4 has wrapping add,
subtract and multiply only). A lossy conversion keeps the low bits: `300` to `u8` is `44`, `255`
to `i8` is `-1`. -/
theorem example_Negation_overflows_i8_there_is_no : plainNeg .i8 (-128) = .trap .overflow ∧ plainNeg .i8 5 = .ok (-5) ∧
    lossyConvert .u8 300 = 44 ∧ lossyConvert .i8 255 = -1 := by decide

/-! ## Characters

Authority: docs/decisions.md#decided-2026-11-12-char. A character is a Unicode
scalar value, represented here by Lean's proof-carrying `Char`. These functions
model `char::code_point`, `char::from_code_point` and `char::from_ascii`.
`UInt32` and `UInt8` express the decided input widths, without extra preconditions.
There is no character-literal constructor. ASCII byte literals belong to the lexer.
No alternative with SPARK-style preconditions is specified here.
-/

/-- A semantic Unicode scalar, distinct in interfaces from diagnostic spelling characters.
This alias retains Lean's checked `Char` representation and changes no construction rule
(docs/decisions.md#decided-2026-11-12-char). Like Basics.Numbers, the explicit annotation
lets the structural identity gate distinguish numeric program data from local spellings. -/
abbrev ScalarChar := Char

/-- A character's code point; this operation always succeeds. -/
def charCodePoint (c : ScalarChar) : UInt32 := c.val

/-- Explicit checked construction. Surrogates and values above U+10FFFF return `none`. -/
def charFromCodePoint (n : UInt32) : Option ScalarChar :=
  if h : n.isValidChar then some ⟨n, h⟩ else none

/-- Explicit ASCII construction. Bytes above 127 return `none`, including valid UTF-8 bytes. -/
def charFromAscii (b : UInt8) : Option ScalarChar :=
  if b.toNat ≤ 127 then charFromCodePoint b.toUInt32 else none

/-- The largest scalar is accepted. -/
theorem example_largest_scalar_is_accepted : (charFromCodePoint 0x10ffff).map charCodePoint = some 0x10ffff := by decide

/-- Surrogates are refused independently of the upper-bound check. -/
theorem example_Surrogates_are_refused_independently_upper_bound : charFromCodePoint 0xd800 = none := by decide

/-- A non-surrogate above Unicode's range is refused. -/
theorem example_non_surrogate_above_Unicode_s_range : charFromCodePoint 0x110000 = none := by decide

/-- ASCII's upper endpoint is accepted; the immediately following byte is refused. -/
theorem example_ASCII_s_upper_endpoint_is_accepted : (charFromAscii 127).map charCodePoint = some 127 := by decide
theorem example_charFromAscii : charFromAscii 128 = none := by decide

/-- Shared scalar types, used by constants and typed storage. This is a value/type vocabulary, not a decision about which constant expressions are admitted. -/
inductive CTy where
  | int (t : IntTy)
  | bool
  | char
  | unit
  deriving DecidableEq, Repr

/-- Shared scalar values. An integer value carries its type. -/
inductive CVal where
  | int (t : IntTy) (n : Int)
  | bool (b : Bool)
  | char (c : ScalarChar)
  | unit
  deriving DecidableEq, Repr

/-- A value's type. -/
def CVal.ty : CVal → CTy
  | .int t _ => .int t
  | .bool _ => .bool
  | .char _ => .char
  | .unit => .unit

/-- A value is valid: an integer is in its type's range. -/
def CVal.Valid : CVal → Prop
  | .int t n => t.InRange n
  | _ => True

end ConcreteSpec.Core

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.ArithmeticError.trapKind.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.CTerm.eval.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.CTerm.eval.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.CTerm.toExact.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.CTerm.toExact.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.CVal.ty.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.IntTy.InRange.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.IntTy.bits.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.IntTy.byteSize.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.IntTy.max.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.IntTy.min.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.IntTy.signed.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.IntTy.signed.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.MachineOp.operandsOk.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.charCodePoint.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.charFromCodePoint.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.checked.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.inRangeOr.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.ofBits.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.plain.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.saturate.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.toBits.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.toBitsAtWidth.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.wrap.eq_1
