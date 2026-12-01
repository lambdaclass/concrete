import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Target
import ConcreteSpec.Spec.Scalar

/-!
# Byte memory: blocks, provenance, access validity and scalar representation

PROPOSED: not normative until the owner freezes Core (ROADMAP A2c). Part of `ConcreteSpec.Spec`;
see `ConcreteSpec/README.md`. Foundation contract C4, first part: the raw store (rows Q3.7–Q3.10)
and the byte representation of integers (Q3.11's `Rep`). The hybrid state
(structured places with a partial projection to these blocks, materialization, padding, and typed
writes to materialized storage) is the second part and is not here.

**Blocks** (Q3.7). Memory is a set of blocks. A block has a fresh identity that is never reused,
even when its addresses are (Q3.9: a stale pointer keeps its old block, and every access through
it fails liveness), an address space, a base address, a size, an alignment, whether it is live,
whether it has been exposed, and its bytes. Every block satisfies `base + size ≤ 2^addrBits − 1`, so
its one-past address is an address (Q3.10, generalized to the profile's address width by the
owner's question 3 of 2026-11-08). Live blocks never overlap in occupied bytes (Q3.10: a collision
means overlapping occupied bytes; a zero-sized block occupies none, Q3.8).

**Bytes.** A byte is uninitialized, or an initialized octet; an initialized byte may in addition
be a fragment of a stored pointer, carrying that pointer and the byte's index in it (Q3.7 and #recovered-29-20:
whole-pointer storage records provenance separately from numeric octets; recovered item 20). There is no poison value.

**Pointers** (Q3.7). A pointer is an address space, an address and a provenance: the block it was
derived from, or none. Integers carry no provenance. `expose` records a block as exposed;
`fromExposed` gives an integer the provenance of the live, exposed, nonempty block containing it,
else of the one it is one past, else none (Q3.9). Live blocks do not overlap, so at most one block
qualifies at each priority (`Proofs/Memory.lean`), and no tie-break is added. Pointer equality
compares addresses only and grants nothing (Q3.10).

**Access validity** (Q3.7). A nonzero access needs provenance, a live block, bounds, alignment;
a read also needs initialized bytes (checked when the bytes are decoded), and a write needs write
permission, which is authority (C5) and is a premise here, not a check. All accesses require a
target-valid pointer. A zero-byte access additionally needs only alignment and a non-null address. A violated premise is a failed proof obligation of the
`Unsafe` code that made the access: here, the operation has no result (unsafe stuckness), never a
fabricated value.

**Allocation** (Q1.8–Q1.11, Q3.10). `alloc` takes the address the allocator chose (an environment
choice, C8) and either creates a fresh block there, uninitialized, or fails with an ordinary
failure that leaves memory unchanged; an address that would overlap a live block, misalign, or not
fit in a target space is a failure, not a trap. The allocator's own availability laws are its contract (slices
19–23), not this module's.

**Scalar representation** (OD126, TYPE-19). An integer of type `t` occupies `bits / 8` bytes in the
profile's byte order, holding its two's-complement pattern (`toBits`). Decoding is partial: an uninitialized byte has no value. An integer decoded from bytes that are pointer fragments is the integer the octets spell,
without provenance (integers carry none, Q3.7). Bytes other than exactly one whole stored
pointer have no pointer value: decoding fails (owner decision 2026-11-08, item 20).

Authority (anchors in `docs/decisions.md` on main):

- #decided-2026-11-05-core, Q3.7: blocks, provenance, explicit access premises,
  initialization and the aligned non-null zero-byte exception; Q3.8: zero-sized occupied ranges;
  Q3.9: exposure and in-bounds-before-one-past reconstruction; Q3.10: occupied-byte collisions
  and the checked one-past bound. The full row recommendations are linked there.
- Q1.8–Q1.11: ordinary allocation failure, surviving state conserved, allocator availability
  separate from memory geometry. This module receives the chosen address; it does not choose
  an allocator strategy or implement its availability contract.
- #foundation-q2: byte/provenance blocks; #foundation-q3 and #od126: target widths, spaces,
  byte order and the unchanged existing profile; integer bits reuse Spec/Scalar.
- #recovered-29-20: only one whole stored pointer has pointer meaning. Fragment annotations
  are semantic bookkeeping for stored-pointer identity, not a physical target-layout extension.
  No bytes-to-address conversion, struct layout, pointer compression or ABI rule is added.

Held: Boolean encoding and its dependent laws/controls (ISS-0069); main's Spec/Rep behavior
is preserved without a second Boolean definition. Struct layout and further pointer-representation
and pointer-byte mapping belong to F12/F33 and remain held (ISS-0070). U+FEFF scope
and bare CR (ISS-0064), the five queued partial items (ISS-0065), path policy (ISS-0068),
and constant restrictions (ISS-0065, D4 queue) supply no rule here.
No historical approval annotation is evidence. Block identities reuse Ident.BlockId; association
lookup reuses Basics.AList. There are no local-variable fixtures in this module.

-/

namespace ConcreteSpec.Core.Mem
open ConcreteSpec.Core

/-- A pointer (Q3.7): an address in a space, and its provenance. -/
structure Ptr where
  space : AddrSpace
  addr : Nat
  prov : Option BlockId
  deriving DecidableEq, Repr

/-- The address is below the memory's exclusive ceiling and in a target space.
Physical execution defaults to the target's address width. -/
def Ptr.Valid (tgt : Target) (p : Ptr) (ceiling : Nat := tgt.addressCeiling) : Prop :=
  p.addr < ceiling ∧ p.space ∈ tgt.spaces

instance (tgt : Target) (p : Ptr) (ceiling : Nat) : Decidable (p.Valid tgt ceiling) := by
  unfold Ptr.Valid; infer_instance

/-- A byte of memory. An initialized byte is an octet, and may also be byte `index` of a stored
pointer `ptr`. -/
inductive MByte where
  | uninit
  | init (v : Fin 256) (frag : Option (Ptr × Nat))
  deriving DecidableEq, Repr

/-- A block. `bytes` has `size` entries, the byte at address `base + i` being entry `i`. -/
structure Block where
  space : AddrSpace
  base : Nat
  size : Nat
  align : Nat
  live : Bool
  exposed : Bool
  bytes : List MByte
  deriving DecidableEq, Repr

/-- The memory: its blocks by identity, and the next fresh identity. -/
structure Memory where
  blocks : AList BlockId Block
  next : Nat
  deriving Repr

/-- The empty memory. -/
def Memory.empty : Memory := ⟨[], 0⟩

/-- The block of an identity. -/
def Memory.block (m : Memory) (b : BlockId) : Option Block := AList.lookup m.blocks b

/-- Change the block of an identity. -/
def Memory.modify (m : Memory) (b : BlockId) (f : Block → Block) : Memory :=
  { m with blocks := AList.update m.blocks b f }

/-- Two blocks' occupied bytes overlap: both nonempty, in one space, with intersecting ranges. -/
def Block.Overlaps (x y : Block) : Prop :=
  x.space = y.space ∧ 0 < x.size ∧ 0 < y.size ∧ x.base < y.base + y.size ∧ y.base < x.base + x.size

instance (x y : Block) : Decidable (x.Overlaps y) := by unfold Block.Overlaps; infer_instance

/-- What every memory satisfies: identities below `next` (so `next` is fresh), each block's
bytes as many as its size, its space among the target spaces, its one-past address an address
of the target, its base aligned, and no
two live blocks overlapping. -/
structure Memory.WellFormed (tgt : Target) (m : Memory) (ceiling : Nat := tgt.addressCeiling) : Prop where
  /-- Every stored entry agrees with lookup; shadowed contradictory blocks are forbidden. -/
  canonical : ∀ e ∈ m.blocks, m.block e.1 = some e.2
  /-- A block identity has exactly one entry, so first-entry updates preserve canonicality. -/
  unique : (List.map Prod.fst m.blocks).Nodup
  fresh : ∀ b x, m.block b = some x → b.id < m.next
  sized : ∀ b x, m.block b = some x → x.bytes.length = x.size
  fits : ∀ b x, m.block b = some x → x.base + x.size < ceiling
  spaces : ∀ b x, m.block b = some x → x.space ∈ tgt.spaces
  aligned : ∀ b x, m.block b = some x → IsPow2 x.align ∧ x.base % x.align = 0
  disjoint : ∀ b x c y, m.block b = some x → m.block c = some y → b ≠ c → x.live = true →
    y.live = true → ¬ x.Overlaps y

/-! ## Allocation and release -/

/-- Why an allocation failed: an ordinary result (Q1.9), never a trap. The allocator's typed
failure returns the rejected request; this is the memory's side of it. -/
inductive AllocError where
  /-- The chosen address does not hold the block: misaligned, overlapping a live block, or not
  fitting in the address space. -/
  | unavailable
  deriving DecidableEq, Repr

/-- The block `alloc` would create at `base`, if it fits there. -/
def candidate (space : AddrSpace) (base size align : Nat) : Block :=
  ⟨space, base, size, align, true, false, List.replicate size .uninit⟩

/-- The chosen address can hold a new block: aligned, its one-past address an address, not null
when nonempty, and overlapping no live block. -/
def Memory.Fits (tgt : Target) (m : Memory) (x : Block) (ceiling : Nat := tgt.addressCeiling) : Prop :=
  IsPow2 x.align ∧ x.base % x.align = 0 ∧ x.base + x.size < ceiling ∧
    x.size ≤ tgt.maxObject ∧ (0 < x.size → x.base ≠ tgt.null) ∧
    (∀ e ∈ m.blocks, e.2.live = true → ¬ e.2.Overlaps x) ∧ x.space ∈ tgt.spaces

instance (tgt : Target) (m : Memory) (x : Block) (ceiling : Nat) : Decidable (m.Fits tgt x ceiling) := by
  unfold Memory.Fits; infer_instance

/-- Allocate `size` bytes aligned to `align` in `space`, at the address `base` the allocator chose:
a fresh, live, unexposed block of uninitialized bytes, or a failure that leaves memory as it was. -/
def Memory.alloc (tgt : Target) (m : Memory) (space : AddrSpace) (base size align : Nat)
    (ceiling : Nat := tgt.addressCeiling) :
    Except AllocError (BlockId × Memory) :=
  let x := candidate space base size align
  if m.Fits tgt x ceiling then .ok (⟨m.next⟩, ⟨(⟨m.next⟩, x) :: m.blocks, m.next + 1⟩)
  else .error .unavailable

/-- Release a live block: it is no longer live, nor exposed (Q3.9), and its identity is kept, so it
is never reused. `none`: the block is not live (a double release); the caller's contract excludes
it. -/
def Memory.free (m : Memory) (b : BlockId) : Option Memory :=
  match m.block b with
  | some x => if x.live then some (m.modify b fun x => { x with live := false, exposed := false }) else none
  | none => none

/-! ## Access validity, reads and writes -/

/-- A target-valid pointer `p` may access `n` bytes aligned to `a`: for `n = 0`, an aligned non-null address
(Q3.7's exception); otherwise a live block of `p`'s provenance, in `p`'s space, holding all `n`
bytes, with `p` aligned. The block and the offset of the first byte, or `none`. -/
def Memory.access (tgt : Target) (m : Memory) (p : Ptr) (n a : Nat)
    (ceiling : Nat := tgt.addressCeiling) : Option (Option (BlockId × Nat)) :=
  if n = 0 then
    if p.addr % a = 0 ∧ p.addr ≠ tgt.null ∧ p.Valid tgt ceiling then some none else none
  else
    match p.prov with
    | none => none
    | some b => match m.block b with
      | none => none
      | some x =>
        if x.live = true ∧ x.space = p.space ∧ x.base ≤ p.addr ∧ p.addr + n ≤ x.base + x.size ∧
            p.addr % a = 0
        then some (some (b, p.addr - x.base)) else none

/-- Read `n` bytes through `p` (aligned to `a`): the bytes, which may be uninitialized (decoding
decides whether they hold a value), or `none` when the access is not valid. -/
def Memory.load (tgt : Target) (m : Memory) (p : Ptr) (n a : Nat)
    (ceiling : Nat := tgt.addressCeiling) : Option (List MByte) :=
  match m.access tgt p n a ceiling with
  | some none => some []
  | some (some (b, off)) => (m.block b).map fun x => (x.bytes.drop off).take n
  | none => none

/-- Write bytes `bs` through `p` (aligned to `a`): the memory with those bytes replaced, or `none`
when the access is not valid. Write permission is a premise (authority, C5), not checked here. -/
def Memory.store (tgt : Target) (m : Memory) (p : Ptr) (bs : List MByte) (a : Nat)
    (ceiling : Nat := tgt.addressCeiling) :
    Option Memory :=
  match m.access tgt p bs.length a ceiling with
  | some none => some m
  | some (some (b, off)) => some (m.modify b fun x =>
      { x with bytes := x.bytes.take off ++ bs ++ x.bytes.drop (off + bs.length) })
  | none => none

/-! ## Exposure and integer round trips (Q3.9) -/

/-- Expose the block of `p`: it becomes a candidate for `fromExposed`. `none` when `p` has no
live block. (Refusing a borrow-derived pointer, OD64, is the authority check of C5.) -/
def Memory.expose (m : Memory) (p : Ptr) : Option Memory :=
  match p.prov with
  | none => none
  | some b => match m.block b with
    | some x => if x.live then some (m.modify b fun x => { x with exposed := true }) else none
    | none => none

/-- A block `from_exposed` may give an address to: live, exposed, nonempty, in the space. -/
def Block.Candidate (space : AddrSpace) (x : Block) : Bool :=
  x.live && x.exposed && decide (0 < x.size) && decide (x.space = space)

/-- `from_exposed` (Q3.9): the provenance for address `addr` in `space`. First the candidate
block containing `addr`; else the candidate block `addr` is one past; else none. -/
def Memory.fromExposed (m : Memory) (space : AddrSpace) (addr : Nat) : Ptr :=
  let cands := m.blocks.filter fun e => e.2.Candidate space
  match cands.find? (fun e => decide (e.2.base ≤ addr ∧ addr < e.2.base + e.2.size)) with
  | some e => ⟨space, addr, some e.1⟩
  | none => match cands.find? (fun e => decide (addr = e.2.base + e.2.size)) with
    | some e => ⟨space, addr, some e.1⟩
    | none => ⟨space, addr, none⟩

/-- Pointer equality compares addresses (and spaces) only (Q3.10). -/
def Ptr.eqAddr (p q : Ptr) : Bool := decide (p.space = q.space ∧ p.addr = q.addr)

/-! ## Scalar representation -/

/-- The `k` low octets of `n`, least significant first. -/
def leBytes : Nat → Nat → List (Fin 256)
  | 0, _ => []
  | k + 1, n => ⟨n % 256, Nat.mod_lt _ (by decide)⟩ :: leBytes k (n / 256)

/-- The number little-endian octets spell. -/
def leValue : List (Fin 256) → Nat
  | [] => 0
  | b :: bs => b.val + 256 * leValue bs

/-- Octets in the profile's byte order. -/
def ordered (o : ByteOrder) (bs : List (Fin 256)) : List (Fin 256) :=
  match o with
  | .little => bs
  | .big => bs.reverse

/-- The number of bytes an integer type occupies. -/
def intBytes (t : IntTy) : Nat := t.byteSize

/-- The bytes of integer `n` of type `t`: its two's-complement pattern, in the profile's order, as
plain initialized bytes. -/
def encodeInt (tgt : Target) (t : IntTy) (n : Int) : List MByte :=
  (ordered tgt.byteOrder (leBytes (intBytes t) (toBits t n))).map (.init · none)

/-- The octets of initialized bytes; `none` if one is uninitialized. Fragments give their octet:
an integer has no provenance. -/
def octets : List MByte → Option (List (Fin 256))
  | [] => some []
  | .uninit :: _ => none
  | .init v _ :: bs => (octets bs).map (v :: ·)

/-- The integer of type `t` the bytes hold: exactly `intBytes t` initialized bytes, read in the
profile's order. -/
def decodeInt (tgt : Target) (t : IntTy) (bs : List MByte) : Option Int :=
  if bs.length = intBytes t then
    (octets bs).map fun os => ofBits t (leValue (ordered tgt.byteOrder os))
  else none

/-! Pointer encoding and decoding are omitted pending source-backed owner authority
(ISS-0070). Recovered item 20 constrains whole-pointer meaning, but does not select
any octet mapping. Fragment annotations describe provenance bookkeeping only; neither
an address-to-octets rule nor its converse follows from them. -/

/-! ### Examples -/

/-- The target of the examples. -/
abbrev tgt : Target := linuxX8664

/-- A well-formed small profile used to check the address boundary. -/
private def tinyTarget : Target :=
  { tgt with addrBits := 8, ptrSize := 1, ptrAlign := 1, maxObject := 255 }

theorem example_tinyTarget_WellFormed : tinyTarget.WellFormed := by decide

/-- Refused: a zero-byte access still needs a representable address. -/
theorem example_Refused_zero_byte_access_still_needs : Memory.empty.access tinyTarget ⟨⟨0⟩, 256, none⟩ 0 1 = none := by decide

/-- Refused: an aligned, representable address in an unknown space. -/
theorem example_Refused_aligned_representable_address_in_unknown : Memory.empty.access tgt ⟨⟨99⟩, 8, none⟩ 0 1 = none := by decide

/-- Refused: allocation in an unknown space, with otherwise valid geometry. -/
theorem example_Refused_allocation_in_unknown_space_otherwise : (Memory.empty.alloc tgt ⟨99⟩ 4096 1 1).toOption = none := by decide

/-- A `u16` `0x1234` is stored little-endian on the x86-64 profile, and reads back. -/
theorem example_u16_x1234_is_stored_little_endian : encodeInt tgt .u16 0x1234 = [.init 0x34 none, .init 0x12 none] := by decide

theorem example_decodeInt_tgt_i16_encodeInt_tgt : decodeInt tgt .i16 (encodeInt tgt .i16 (-2)) = some (-2) := by decide

/-- On a big-endian profile the same value is stored the other way round. -/
theorem example_On_big_endian_profile_same_value : encodeInt { tgt with byteOrder := .big } .u16 0x1234 = [.init 0x12 none, .init 0x34 none] :=
  by decide

/-- An uninitialized byte has no integer value (Q3.7). -/
theorem example_uninitialized_byte_has_no_integer_value : decodeInt tgt .u8 [.uninit] = none := by decide

/-- A fresh block is uninitialized: reading it gives bytes, but no integer. -/
theorem example_fresh_block_is_uninitialized_reading_it : (do
    let (b, m) ← (Memory.empty.alloc tgt ⟨0⟩ 4096 4 4).toOption
    let bs ← m.load tgt ⟨⟨0⟩, 4096, some b⟩ 4 4
    pure (decodeInt tgt .u32 bs)) = some none := by decide

/-- A write then a read through the same pointer gives the value back; a read past the block, or
through a pointer without provenance, is not a valid access. -/
theorem example_write_then_read_through_same_pointer : (do
    let (b, m) ← (Memory.empty.alloc tgt ⟨0⟩ 4096 4 4).toOption
    let p : Ptr := ⟨⟨0⟩, 4096, some b⟩
    let m ← m.store tgt p (encodeInt tgt .u32 7) 4
    let bs ← m.load tgt p 4 4
    pure (decodeInt tgt .u32 bs, m.load tgt ⟨⟨0⟩, 4098, some b⟩ 4 2,
      m.load tgt ⟨⟨0⟩, 4096, none⟩ 4 4)) = some (some 7, none, none) := by decide

/-- After release, the old pointer reaches nothing, and the next block has a new identity even at
the same address. A zero-byte access needs a target-valid, aligned non-null address. -/
theorem example_After_release_old_pointer_reaches_nothing : (do
    let (b, m) ← (Memory.empty.alloc tgt ⟨0⟩ 4096 4 4).toOption
    let m ← m.free b
    let (c, m) ← (m.alloc tgt ⟨0⟩ 4096 4 4).toOption
    pure (decide (b = c), m.load tgt ⟨⟨0⟩, 4096, some b⟩ 4 4, m.load tgt ⟨⟨0⟩, 8, none⟩ 0 4))
    = some (false, none, some []) := by decide

/-- Allocation that would overlap a live block fails, as an ordinary result. -/
theorem example_Allocation_would_overlap_live_block_fails : (do
    let (_, m) ← (Memory.empty.alloc tgt ⟨0⟩ 4096 16 8).toOption
    pure (m.alloc tgt ⟨0⟩ 4100 4 4 |>.toOption.isNone)) = some true := by decide

/-- `from_exposed`: an address inside an exposed block gets its provenance; one past it, too, when
no exposed block contains it; an address of an unexposed block gets none. -/
theorem example_from_exposed_address_inside_exposed_block_gets : (do
    let (b, m) ← (Memory.empty.alloc tgt ⟨0⟩ 4096 16 8).toOption
    let (_, m) ← (m.alloc tgt ⟨0⟩ 8192 16 8).toOption
    let m ← m.expose ⟨⟨0⟩, 4096, some b⟩
    pure ((m.fromExposed ⟨0⟩ 4100).prov, (m.fromExposed ⟨0⟩ 4112).prov,
      (m.fromExposed ⟨0⟩ 8192).prov)) = some (some ⟨0⟩, some ⟨0⟩, none) := by decide

end ConcreteSpec.Core.Mem

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Block.Candidate.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Block.Overlaps.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Memory.Fits.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Memory.access.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Memory.alloc.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Memory.block.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Memory.empty.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Memory.expose.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Memory.free.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Memory.load.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Memory.modify.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Memory.store.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Ptr.Valid.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.Ptr.eqAddr.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.candidate.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.decodeInt.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.encodeInt.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.intBytes.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.leBytes.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.leBytes.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.leValue.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.leValue.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.octets.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.octets.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Mem.ordered.eq_1
