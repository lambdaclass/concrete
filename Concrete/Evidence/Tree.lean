import Concrete.Evidence.Wire

/-!
# Canonical trees: the one structured wire form (R-0743 step 7d.4, ISS-0160)

Every structured value evidence records or hashes is written as a `Tree`: the records of
`Concrete.Evidence.Records`, their components (`Concrete.Evidence.Codecs`: digests, identities,
profiles, claims) and the carriers whose digests a certificate records
(`Concrete.Evidence.Carriers`: the BIR, the LCB source function and job, the trap table, the LCB
input, the LLVM modules). Its leaves are the two primitives of `Concrete.Evidence.Wire`:

* `nat n` is the tag byte `0`, then `n` (`Codec.nat`);
* `bytes bs` is the tag byte `1`, then `bs` as a byte string (`Codec.bytes`);
* `node tag children` is the tag byte `2`, then `tag`, then the number of children, then each
  child in order.

A type is written as a tree by `Canonical.toTree` and read back by `Canonical.ofTree`, with one
proof obligation, the round trip `ofTree (toTree a) = some a`. A pair is `node 0 [first, second]`,
so a tuple is right-nested pairs, and a structure is written through a bijection onto the tuple of
its fields in declaration order (`ofEquiv`); an inductive type is a `node` whose tag is the
constructor's index, with the constructor's arguments, implicit indices included, in order, or a
bijection onto a sum; a finite enumeration is `nat` of its constructor index; a byte string and
text are `bytes` (text as its UTF-8), and a digest is `bytes` of exactly its 32 bytes. Every index a
constructor of an indexed family fixes (a value's type, an operation's signature) is written, so
two values that differ only in a type, a name or a layout have different trees. Each type has one
instance: in particular there is no `Canonical UInt8`, so a `List UInt8` is always a byte string,
never a list of numbers.

`Canonical.codec` is a `Wire.Codec`, so it has the codec's exact law (`Codec.exact`) and everything
that follows from it: round trip, injectivity, canonicity and prefix freedom. Its decoder reads a
tree, reads the value from the tree, and accepts only if re-encoding the value gives exactly the
bytes read (`Codec.ofRoundTrip`). Canonicity therefore needs no per-type proof: a byte string some
lenient reader would accept but that is not the encoding of what it reads is refused by the
comparison. The tree reader is structural recursion (fuel bounded by the input length) whose
siblings and list elements are read by loops with accumulators (`readChildren`, `readAll`), so the
kernel evaluates it and only the nesting of nodes nests calls.

## Limits

An untrusted tree is decoded only within explicit `Limits` (`within`, used through
`Codec.readBounded`): its length, the width of every number in it (tags, counts and lengths
included), the number of children of every node, and the nesting of nodes. `within` is a single
tail-recursive scan with an explicit stack of the children still to read; it only refuses, so a
bound adds no proof obligation and a decoder's acceptance stays exactly canonicity. Below the
limits every number a decoder reads is below `128 ^ width` and every node has at most `count`
children. The recursion sites a bounded decode runs, and what bounds their nesting (informal
accounting, not a theorem; the controls are `ConcreteChecks/Evidence/Tree.lean` and
`ConcreteChecks/Evidence/Codecs.lean`):

* `within` and `scan`, `dropExact`, the LEB128 reader `natRead`, `stripPrefix`, `utf8Valid`,
  `readChildren` and `readAll`: loops (tail calls), no nesting;
* `readFuel`: one call per level of node nesting, so at most `depth + 1`;
* each instance's `ofTree`: structural over the tree, one call per level, at most `depth + 1`
  (the elements of a list are read by `readAll`);
* the re-encoding `ofRoundTrip` compares against (`encodeTR`, which runs `encodeRev` and
  `encodeAllRev`, and each instance's `toTree`): the siblings of a node are a loop, so the calls
  nest once per level, at most `depth + 1`; the LEB128 encoder `natBytesAux` nests once per byte,
  at most `width`; `Lean.Name`'s components are listed by the loop `rootParts`.

The kernel evaluates these terms without a native stack, so the nesting bounds matter to
compiled callers only; no compiled caller decodes untrusted records yet (the CLI's `concrete
verify` is the next round's).
-/

namespace Concrete.Evidence.Wire


/-- The self-delimiting form of structured carriers. -/
inductive Tree where
  | nat (n : Nat)
  | bytes (bs : List UInt8)
  | node (tag : Nat) (children : List Tree)

namespace Tree

open Codec

mutual
/-- A tree's bytes. -/
def encode : Tree → List UInt8
  | .nat n => 0 :: Codec.nat.encode n
  | .bytes bs => 1 :: Codec.bytes.encode bs
  | .node tag children => 2 :: (Codec.nat.encode tag ++ (Codec.nat.encode children.length ++ encodeAll children))

/-- A list of trees' bytes, concatenated. -/
def encodeAll : List Tree → List UInt8
  | [] => []
  | t :: ts => encode t ++ encodeAll ts
end

/-- Read `count` trees in order with the reader `read`, after the trees `acc` (reversed) already
read: a loop over the siblings, with the trees accumulated. -/
def readChildren (read : List UInt8 → Option (Tree × List UInt8)) :
    Nat → List UInt8 → List Tree → Option (List Tree × List UInt8)
  | 0, input, acc => some (acc.reverse, input)
  | count + 1, input, acc => match read input with
    | some (t, rest) => readChildren read count rest (t :: acc)
    | none => none

/-- Read one tree with at most `fuel` levels of nesting. -/
def readFuel : Nat → List UInt8 → Option (Tree × List UInt8)
  | 0, _ => none
  | _ + 1, 0 :: rest => match Codec.nat.decode rest with
    | some (n, r) => some (.nat n, r)
    | none => none
  | _ + 1, 1 :: rest => match Codec.bytes.decode rest with
    | some (bs, r) => some (.bytes bs, r)
    | none => none
  | fuel + 1, 2 :: rest => match Codec.nat.decode rest with
    | some (tag, r) => match Codec.nat.decode r with
      | some (count, r') => match readChildren (readFuel fuel) count r' [] with
        | some (children, r'') => some (.node tag children, r'')
        | none => none
      | none => none
    | none => none
  | _ + 1, _ => none

/-- Read one tree. Every level of nesting consumes at least one byte, so the input's length is
enough fuel. -/
def read (bytes : List UInt8) : Option (Tree × List UInt8) := readFuel bytes.length bytes

theorem encode_ne_nil (t : Tree) : t.encode ≠ [] := by
  cases t <;> simp [encode]

mutual
theorem readFuel_encode : ∀ (t : Tree) (fuel : Nat) (rest : List UInt8),
    t.encode.length ≤ fuel → readFuel fuel (t.encode ++ rest) = some (t, rest)
  | .nat n, 0, _, h => absurd h (by simp [encode])
  | .nat n, _ + 1, rest, _ => by simp [encode, readFuel, Codec.decode_encode]
  | .bytes bs, 0, _, h => absurd h (by simp [encode])
  | .bytes bs, _ + 1, rest, _ => by simp [encode, readFuel, Codec.decode_encode]
  | .node tag cs, 0, _, h => absurd h (by simp [encode])
  | .node tag cs, fuel + 1, rest, h => by
    have bound : (encodeAll cs).length ≤ fuel := by
      simp only [encode, List.length_cons, List.length_append] at h
      omega
    simp only [encode, List.cons_append, List.append_assoc, readFuel, Codec.decode_encode]
    rw [readChildren_encodeAll cs fuel rest [] bound]
    rfl

theorem readChildren_encodeAll : ∀ (cs : List Tree) (fuel : Nat) (rest : List UInt8) (acc : List Tree),
    (encodeAll cs).length ≤ fuel →
      readChildren (readFuel fuel) cs.length (encodeAll cs ++ rest) acc = some (acc.reverse ++ cs, rest)
  | [], _, _, _, _ => by simp [encodeAll, readChildren]
  | t :: ts, fuel, rest, acc, h => by
    have bounds : t.encode.length ≤ fuel ∧ (encodeAll ts).length ≤ fuel := by
      simp only [encodeAll, List.length_append] at h
      omega
    simp only [encodeAll, List.append_assoc, List.length_cons, readChildren]
    rw [readFuel_encode t fuel _ bounds.1]
    simp only [readChildren_encodeAll ts fuel rest (t :: acc) bounds.2, List.reverse_cons,
      List.append_assoc, List.singleton_append]
end

theorem read_encode (t : Tree) (rest : List UInt8) : read (t.encode ++ rest) = some (t, rest) :=
  readFuel_encode t _ rest (by simp)

mutual
/-- A tree's bytes reversed, in front of `acc`: the encoder the codecs run (`encodeTR`). A node's
children are a loop (the call on the remaining siblings is a tail call), so the calls nest once per
level of node nesting. -/
def encodeRev : Tree → List UInt8 → List UInt8
  | .nat n, acc => (0 :: Codec.nat.encode n).reverseAux acc
  | .bytes bs, acc => (1 :: Codec.bytes.encode bs).reverseAux acc
  | .node tag children, acc =>
    encodeAllRev children ((2 :: (Codec.nat.encode tag ++ Codec.nat.encode children.length)).reverseAux acc)

/-- Trees' bytes reversed, in order, in front of `acc`: a loop over the siblings. -/
def encodeAllRev : List Tree → List UInt8 → List UInt8
  | [], acc => acc
  | t :: ts, acc => encodeAllRev ts (encodeRev t acc)
end

mutual
theorem encodeRev_eq : ∀ (t : Tree) (acc : List UInt8), encodeRev t acc = t.encode.reverse ++ acc
  | .nat n, acc => by simp [encodeRev, encode, List.reverseAux_eq]
  | .bytes bs, acc => by simp [encodeRev, encode, List.reverseAux_eq]
  | .node tag cs, acc => by
    simp [encodeRev, encode, encodeAllRev_eq cs, List.reverseAux_eq, List.reverse_append, List.append_assoc]

theorem encodeAllRev_eq : ∀ (ts : List Tree) (acc : List UInt8),
    encodeAllRev ts acc = (encodeAll ts).reverse ++ acc
  | [], acc => by simp [encodeAllRev, encodeAll]
  | t :: ts, acc => by
    simp [encodeAllRev, encodeAll, encodeRev_eq t, encodeAllRev_eq ts, List.reverse_append, List.append_assoc]
end

/-- A tree's bytes, by the loop `encodeRev`: `encode` (`encodeTR_eq`), which states the format. -/
def encodeTR (t : Tree) : List UInt8 := (encodeRev t []).reverse

@[simp] theorem encodeTR_eq (t : Tree) : t.encodeTR = t.encode := by
  simp [encodeTR, encodeRev_eq]

/-- The tree codec. -/
def codec : Codec Tree :=
  ofRoundTrip encodeTR read (fun t rest => by simpa using read_encode t rest)
    (fun t => by simpa using encode_ne_nil t)

/-- Bounds on an untrusted tree's encoding, checked before it is decoded (`within`). -/
structure Limits where
  /-- The encoding's length, in bytes. -/
  bytes : Nat
  /-- The LEB128 width of every number in it (tags, counts and byte-string lengths included), in
  bytes: every number is below `128 ^ width`. -/
  width : Nat
  /-- The number of children of every node. -/
  count : Nat
  /-- The nesting of nodes: a node enclosed by `n` nodes is accepted only when `n < depth`. -/
  depth : Nat

/-- `bytes` without its first `n` bytes, if it has that many: a loop. -/
def dropExact : Nat → List UInt8 → Option (List UInt8)
  | 0, input => some input
  | _ + 1, [] => none
  | n + 1, _ :: input => dropExact n input

/-- Scan trees within `L`: `pending` holds, innermost first, the number of trees still to scan in
each enclosing node (the root's entry is `1`). A loop: every step consumes a byte or closes a node,
so `fuel` steps suffice for twice the input's length. It refuses a number wider than `L.width`, a
node with more than `L.count` children or enclosed by `L.depth` nodes, an unknown tree tag, an input
that ends early (a byte string included), and anything after the root. -/
def scan (L : Limits) : Nat → List Nat → List UInt8 → Bool
  | 0, _, _ => false
  | _ + 1, [], rest => rest.isEmpty
  | fuel + 1, 0 :: pending, rest => scan L fuel pending rest
  | fuel + 1, (k + 1) :: pending, 0 :: rest => match Codec.natRead 0 1 L.width rest with
    | some (_, r) => scan L fuel (k :: pending) r
    | none => false
  | fuel + 1, (k + 1) :: pending, 1 :: rest => match Codec.natRead 0 1 L.width rest with
    | some (n, r) => match dropExact n r with
      | some r' => scan L fuel (k :: pending) r'
      | none => false
    | none => false
  | fuel + 1, (k + 1) :: pending, 2 :: rest => match Codec.natRead 0 1 L.width rest with
    | some (_, r) => match Codec.natRead 0 1 L.width r with
      | some (count, r') => count ≤ L.count && pending.length < L.depth && scan L fuel (count :: k :: pending) r'
      | none => false
    | none => false
  | _ + 1, _ :: _, _ => false

/-- **The bound.** `bytes` is at most `L.bytes` long and is one tree within `L`'s width, count and
depth. -/
def within (L : Limits) (bytes : List UInt8) : Bool :=
  bytes.length ≤ L.bytes && scan L (2 * bytes.length + 2) [1] bytes

/-- Bytes longer than `L.bytes` are refused. -/
theorem within_of_long {L : Limits} {bytes : List UInt8} (long : L.bytes < bytes.length) :
    within L bytes = false := by
  simp [within, Nat.not_le.mpr long]

theorem dropExact_append (l r : List UInt8) : dropExact l.length (l ++ r) = some r := by
  induction l with
  | nil => rfl
  | cons _ l ih => exact ih

/-! ### What the scan decides of an encoded tree

On the encoding of a tree, `within` is a structural property of the tree (`within_encode`): its
length, and `fits`, which checks each number's width, each node's count and each node's nesting
exactly as the scan does. A control at a bound then needs no evaluation of the scan over the bytes:
what it reads of a large tree is a few lengths. -/

mutual
/-- The nesting of nodes in a tree: `0` for a leaf, one more than its deepest child for a node. -/
def depth : Tree → Nat
  | .nat _ => 0
  | .bytes _ => 0
  | .node _ children => depthAll children + 1

/-- The deepest of `ts`, `0` if none. -/
def depthAll : List Tree → Nat
  | [] => 0
  | t :: ts => max t.depth (depthAll ts)
end

mutual
/-- `t` is within `L`'s width, count and depth when `enclosing` nodes enclose it: every number in
it (tags, counts and byte-string lengths included) is at most `L.width` LEB128 bytes wide, and
every node in it has at most `L.count` children and is enclosed by fewer than `L.depth` nodes. -/
def fits (L : Limits) (enclosing : Nat) : Tree → Bool
  | .nat n => decide ((natBytes n).length ≤ L.width)
  | .bytes bs => decide ((natBytes bs.length).length ≤ L.width)
  | .node tag children =>
    decide ((natBytes tag).length ≤ L.width) && decide ((natBytes children.length).length ≤ L.width) &&
      decide (children.length ≤ L.count) && decide (enclosing < L.depth) &&
      fitsAll L (enclosing + 1) children

/-- Each of `ts` fits `L` when `enclosing` nodes enclose it. -/
def fitsAll (L : Limits) (enclosing : Nat) : List Tree → Bool
  | [] => true
  | t :: ts => fits L enclosing t && fitsAll L enclosing ts
end

mutual
/-- The scan's steps over a tree: one per leaf, and per node one to open it and one to close it. -/
private def steps : Tree → Nat
  | .nat _ => 1
  | .bytes _ => 1
  | .node _ children => stepsAll children + 2

private def stepsAll : List Tree → Nat
  | [] => 0
  | t :: ts => steps t + stepsAll ts
end

mutual
private theorem steps_le : ∀ t : Tree, steps t + 2 ≤ 2 * t.encode.length
  | .nat n => by
    have := natBytes_length_pos n
    simp only [steps, encode, Codec.nat, Codec.ofRoundTrip, List.length_cons]; omega
  | .bytes bs => by
    have := natBytes_length_pos bs.length
    simp only [steps, encode, Codec.bytes_encode, List.length_cons, List.length_append]; omega
  | .node tag cs => by
    have := natBytes_length_pos tag
    have := natBytes_length_pos cs.length
    have := stepsAll_le cs
    simp only [steps, encode, Codec.nat, Codec.ofRoundTrip, List.length_cons, List.length_append]; omega

private theorem stepsAll_le : ∀ ts : List Tree, stepsAll ts ≤ 2 * (encodeAll ts).length
  | [] => by simp [stepsAll, encodeAll]
  | t :: ts => by
    have := steps_le t
    have := stepsAll_le ts
    simp only [stepsAll, encodeAll, List.length_append]; omega
end

mutual
/-- The scan over a tree's encoding: it consumes the tree in `steps` steps and accepts exactly
when the tree fits, at the nesting the stack gives it. -/
private theorem scan_encode (L : Limits) : ∀ (t : Tree) (fuel k : Nat) (pending : List Nat) (rest : List UInt8),
    steps t ≤ fuel → scan L fuel ((k + 1) :: pending) (t.encode ++ rest) =
      (fits L pending.length t && scan L (fuel - steps t) (k :: pending) rest)
  | .nat n, fuel + 1, k, pending, rest, _ => by
    by_cases w : (natBytes n).length ≤ L.width <;>
      simp [encode, Codec.nat, Codec.ofRoundTrip, scan, natRead_width, fits, steps, w]
  | .bytes bs, fuel + 1, k, pending, rest, _ => by
    by_cases w : (natBytes bs.length).length ≤ L.width <;>
      simp [encode, Codec.bytes_encode, scan, natRead_width, fits, steps, w, dropExact_append]
  | .node tag cs, fuel + 1, k, pending, rest, h => by
    have enough : stepsAll cs ≤ fuel := by simp only [steps] at h; omega
    obtain ⟨m, hm⟩ : ∃ m, fuel - stepsAll cs = m + 1 := ⟨fuel - stepsAll cs - 1, by
      simp only [steps] at h; omega⟩
    have after : fuel + 1 - (stepsAll cs + 2) = m := by omega
    have inner := scanAll_encodeAll L cs fuel (k :: pending) rest enough
    rw [hm] at inner
    by_cases wt : (natBytes tag).length ≤ L.width <;> by_cases wc : (natBytes cs.length).length ≤ L.width <;>
      simp [encode, Codec.nat, Codec.ofRoundTrip, scan, natRead_width, fits, steps, wt, wc, inner, after,
        Bool.and_assoc]
  | .nat _, 0, _, _, _, h | .bytes _, 0, _, _, _, h | .node _ _, 0, _, _, _, h => by
    simp [steps] at h

private theorem scanAll_encodeAll (L : Limits) : ∀ (ts : List Tree) (fuel : Nat) (pending : List Nat)
    (rest : List UInt8), stepsAll ts ≤ fuel → scan L fuel (ts.length :: pending) (encodeAll ts ++ rest) =
      (fitsAll L pending.length ts && scan L (fuel - stepsAll ts) (0 :: pending) rest)
  | [], fuel, pending, rest, _ => by simp [encodeAll, fitsAll, stepsAll]
  | t :: ts, fuel, pending, rest, h => by
    have bounds : steps t ≤ fuel ∧ stepsAll ts ≤ fuel - steps t := by
      simp only [stepsAll] at h; omega
    simp only [encodeAll, List.append_assoc, List.length_cons, fitsAll, stepsAll]
    rw [scan_encode L t fuel ts.length pending _ bounds.1,
      scanAll_encodeAll L ts (fuel - steps t) pending rest bounds.2, Nat.sub_sub, Bool.and_assoc]
end

/-- **The bound on an encoded tree**: its encoding is at most `L.bytes` long and the tree fits `L`
at the root. -/
theorem within_encode (L : Limits) (t : Tree) :
    within L t.encode = (decide (t.encode.length ≤ L.bytes) && fits L 0 t) := by
  unfold within
  have bound := steps_le t
  have scanned := scan_encode L t (2 * t.encode.length + 2) 0 [] [] (by omega)
  rw [List.append_nil] at scanned
  rw [scanned]
  obtain ⟨m, hm⟩ : ∃ m, 2 * t.encode.length + 2 - steps t = m + 2 := ⟨_, (Nat.sub_add_cancel
    (show 2 ≤ 2 * t.encode.length + 2 - steps t by omega)).symm⟩
  rw [hm]
  simp [scan]

mutual
/-- Limits that agree in width and count decide alike every tree that both let nest. -/
theorem fits_limits {L L' : Limits} (width : L.width = L'.width) (count : L.count = L'.count) :
    ∀ (t : Tree) (enclosing : Nat), enclosing + t.depth ≤ L.depth → enclosing + t.depth ≤ L'.depth →
      fits L enclosing t = fits L' enclosing t
  | .nat _, _, _, _ => by simp [fits, width]
  | .bytes _, _, _, _ => by simp [fits, width]
  | .node tag cs, e, deep, deep' => by
    simp only [depth] at deep deep'
    simp only [fits, width, count, show e < L.depth by omega, show e < L'.depth by omega,
      fitsAll_limits width count cs (e + 1) (by omega) (by omega)]

theorem fitsAll_limits {L L' : Limits} (width : L.width = L'.width) (count : L.count = L'.count) :
    ∀ (ts : List Tree) (enclosing : Nat), enclosing + depthAll ts ≤ L.depth →
      enclosing + depthAll ts ≤ L'.depth → fitsAll L enclosing ts = fitsAll L' enclosing ts
  | [], _, _, _ => rfl
  | t :: ts, e, deep, deep' => by
    simp only [depthAll] at deep deep'
    simp only [fitsAll, fits_limits width count t e (by omega) (by omega),
      fitsAll_limits width count ts e (by omega) (by omega)]
end

/-- **The depth bound refuses no shallow tree**: limits that agree in length, width and count
decide alike the encoding of every tree that nests at most as deep as both allow. -/
theorem within_depth {L L' : Limits} (bytes : L.bytes = L'.bytes) (width : L.width = L'.width)
    (count : L.count = L'.count) {t : Tree} (deep : t.depth ≤ L.depth) (deep' : t.depth ≤ L'.depth) :
    within L t.encode = within L' t.encode := by
  rw [within_encode, within_encode, bytes, fits_limits width count t 0 (by omega) (by omega)]

/-- A pair's node fits when it is enclosed by fewer than `L.depth` nodes and both components fit
one level down. -/
theorem fits_pair {L : Limits} (wide : 1 ≤ L.width) (many : 2 ≤ L.count) (enclosing : Nat) (a b : Tree) :
    fits L enclosing (.node 0 [a, b]) =
      (decide (enclosing < L.depth) && fits L (enclosing + 1) a && fits L (enclosing + 1) b) := by
  have zero : (natBytes 0).length = 1 := rfl
  have two : (natBytes 2).length = 1 := rfl
  simp [fits, fitsAll, zero, two, wide, many, Bool.and_assoc]

/-- Copies of one tree fit when the tree does. -/
theorem fitsAll_replicate {L : Limits} {enclosing : Nat} {t : Tree} (fit : fits L enclosing t = true) :
    ∀ n, fitsAll L enclosing (List.replicate n t) = true
  | 0 => rfl
  | n + 1 => by simp [List.replicate_succ, fitsAll, fit, fitsAll_replicate fit n]

/-- Copies of one tree are encoded in copies of its bytes. -/
theorem encodeAll_replicate_length (t : Tree) :
    ∀ n, (encodeAll (List.replicate n t)).length = n * t.encode.length
  | 0 => by simp [encodeAll]
  | n + 1 => by
    simp [List.replicate_succ, encodeAll, encodeAll_replicate_length t n, Nat.succ_mul, Nat.add_comm]

end Tree

/-- A type written as a tree, with the round-trip law. Instances are not specialized by the code
generator: a carrier's instance is a deep composite, and specializing every caller to it would
compile the whole composite into each. -/
@[nospecialize]
class Canonical (α : Type) where
  toTree : α → Tree
  ofTree : Tree → Option α
  ofTree_toTree : ∀ a, ofTree (toTree a) = some a

namespace Canonical

attribute [simp] ofTree_toTree

variable {α β : Type}

/-- The canonical codec of a type written as a tree. -/
def codec (α : Type) [Canonical α] : Codec α :=
  Codec.ofRoundTrip (fun a => (toTree a).encodeTR)
    (fun bytes => match Tree.read bytes with
      | some (t, rest) => (ofTree t).map fun a => (a, rest)
      | none => none)
    (fun a rest => by simp [Tree.read_encode])
    (fun a => by simpa using Tree.encode_ne_nil _)

/-- The bytes of a value. -/
abbrev encode [Canonical α] (a : α) : List UInt8 := (codec α).encode a

/-- A value's bytes are its tree's (`Tree.encode`, which states the format). -/
theorem encode_eq [Canonical α] (a : α) : encode a = (toTree a).encode := Tree.encodeTR_eq _

theorem toTree_injective [Canonical α] {a b : α} (h : toTree a = toTree b) : a = b :=
  Option.some.inj ((ofTree_toTree a).symm.trans (h ▸ ofTree_toTree b))

theorem encode_injective [Canonical α] {a b : α} (h : encode a = encode b) : a = b :=
  (codec α).encode_injective h

theorem read_encode [Canonical α] (a : α) : (codec α).read (encode a) = some a :=
  (codec α).read_encode a

theorem read_eq_some_iff [Canonical α] {bytes : List UInt8} {a : α} :
    (codec α).read bytes = some a ↔ bytes = encode a :=
  (codec α).read_eq_some_iff

/-- The bytes a digest of a value hashes: its canonical encoding. -/
def payload [Canonical α] (a : α) : ByteArray := ⟨(encode a).toArray⟩

theorem payload_injective [Canonical α] {a b : α} (h : payload a = payload b) : a = b :=
  encode_injective (by simpa [payload] using congrArg (fun p : ByteArray => p.data.toList) h)

/-- Values whose projections by `f` have different payloads have different payloads. -/
theorem payload_ne_of [Canonical α] [Canonical β] (f : α → β) {a b : α}
    (differ : payload (f a) ≠ payload (f b)) : payload a ≠ payload b :=
  fun same => differ (congrArg (fun x => payload (f x)) (payload_injective same))

/-- A finite enumeration, as `nat` of an index whose lookup in `values` gives the value back. -/
@[reducible] def ofEnum (index : α → Nat) (values : List α) (lookup : ∀ a, values[index a]? = some a) :
    Canonical α where
  toTree a := .nat (index a)
  ofTree
    | .nat i => values[i]?
    | _ => none
  ofTree_toTree := lookup

/-- Through a bijection onto a type already written as a tree. -/
@[reducible] def ofEquiv [Canonical β] (into : β → α) (outOf : α → β) (outOf_into : ∀ a, into (outOf a) = a) :
    Canonical α where
  toTree a := toTree (outOf a)
  ofTree t := (ofTree t).map into
  ofTree_toTree a := by simp [outOf_into]

/-- Through an embedding into a type already written as a tree: `into` reads back exactly the
values `outOf` writes (a value with a decidable invariant). -/
@[reducible] def ofEmbedding [Canonical β] (into : β → Option α) (outOf : α → β)
    (into_outOf : ∀ a, into (outOf a) = some a) : Canonical α where
  toTree a := toTree (outOf a)
  ofTree t := (ofTree t).bind into
  ofTree_toTree a := by simp [into_outOf]

/-! ## Base instances -/

instance : Canonical Nat where
  toTree := .nat
  ofTree
    | .nat n => some n
    | _ => none
  ofTree_toTree _ := rfl

instance : Canonical Bool := ofEnum (fun b => if b then 1 else 0) [false, true] (by decide)

/-- A byte string, as `bytes`: the only instance for `List UInt8` (there is no `Canonical UInt8`). -/
instance : Canonical (List UInt8) where
  toTree := .bytes
  ofTree
    | .bytes bs => some bs
    | _ => none
  ofTree_toTree _ := rfl

instance : Canonical ByteArray := ofEquiv (β := List UInt8) (fun bs => ⟨bs.toArray⟩)
  (fun b => b.data.toList) (fun _ => rfl)

/-- Text, as `bytes` of its UTF-8; reading refuses invalid UTF-8 (`Codec.utf8Decode`). -/
instance : Canonical String :=
  ofEmbedding (β := List UInt8) Codec.utf8Decode (fun s => s.toUTF8.data.toList) Codec.utf8Decode_toUTF8

/-- A bit vector, as its value below `2 ^ width`. -/
instance (width : Nat) : Canonical (BitVec width) :=
  ofEmbedding (β := Nat) (fun n => if n < 2 ^ width then some (BitVec.ofNat width n) else none)
    BitVec.toNat (fun v => by simp [v.isLt])

instance : Canonical Unit where
  toTree _ := .node 0 []
  ofTree
    | .node 0 [] => some ()
    | _ => none
  ofTree_toTree _ := rfl

/-- The elements of a list, read with `g` after the elements `acc` (reversed) already read: a loop,
with the elements accumulated. -/
def readAll (g : Tree → Option α) : List Tree → List α → Option (List α)
  | [], acc => some acc.reverse
  | t :: ts, acc => match g t with
    | some a => readAll g ts (a :: acc)
    | none => none

theorem readAll_map {f : α → Tree} {g : Tree → Option α} (h : ∀ a, g (f a) = some a) :
    ∀ (as acc : List α), readAll g (as.map f) acc = some (acc.reverse ++ as)
  | [], acc => by simp [readAll]
  | a :: as, acc => by simp [readAll, h, readAll_map h as]

/-- A list, as a `node 0` of its elements. -/
instance [Canonical α] : Canonical (List α) where
  toTree as := .node 0 (as.map toTree)
  ofTree
    | .node 0 ts => readAll ofTree ts []
    | _ => none
  ofTree_toTree as := by simpa using readAll_map ofTree_toTree as []

instance [Canonical α] : Canonical (Array α) :=
  ofEquiv (β := List α) List.toArray Array.toList (fun _ => rfl)

/-- `none` is `node 0 []`; `some a` is `node 1 [a]`. -/
instance [Canonical α] : Canonical (Option α) where
  toTree
    | none => .node 0 []
    | some a => .node 1 [toTree a]
  ofTree
    | .node 0 [] => some none
    | .node 1 [t] => (ofTree t).map some
    | _ => none
  ofTree_toTree o := by cases o <;> simp

instance [Canonical α] [Canonical β] : Canonical (α × β) where
  toTree p := .node 0 [toTree p.1, toTree p.2]
  ofTree
    | .node 0 [a, b] => match ofTree a, ofTree b with
      | some a, some b => some (a, b)
      | _, _ => none
    | _ => none
  ofTree_toTree p := by simp

instance [Canonical α] [Canonical β] : Canonical (α ⊕ β) where
  toTree
    | .inl a => .node 0 [toTree a]
    | .inr b => .node 1 [toTree b]
  ofTree
    | .node 0 [t] => (ofTree t).map .inl
    | .node 1 [t] => (ofTree t).map .inr
    | _ => none
  ofTree_toTree s := by cases s <;> simp

/-- An integer: a natural number on the left, `-(n + 1)` as `n` on the right. -/
instance : Canonical Int :=
  ofEquiv (β := Nat ⊕ Nat) (fun | .inl n => .ofNat n | .inr n => .negSucc n)
    (fun | .ofNat n => .inl n | .negSucc n => .inr n) (fun i => by cases i <;> rfl)

/-- A dependent pair: the index, then the value at that index. -/
instance {β : α → Type} [Canonical α] [∀ a, Canonical (β a)] : Canonical (Sigma β) where
  toTree p := .node 0 [toTree p.1, toTree p.2]
  ofTree
    | .node 0 [a, b] => match ofTree a with
      | some a => (ofTree b).map fun b => ⟨a, b⟩
      | none => none
    | _ => none
  ofTree_toTree p := by simp

/-- A Lean name's components from the root's child outward: a string or a number each. -/
def nameParts : Lean.Name → List (String ⊕ Nat)
  | .anonymous => []
  | .str p s => .inl s :: nameParts p
  | .num p n => .inr n :: nameParts p

/-- A Lean name's components from the root, in front of `acc`: a loop, equal to the reversed
`nameParts` (`rootParts_eq`); the encoding runs it. -/
def rootParts : Lean.Name → List (String ⊕ Nat) → List (String ⊕ Nat)
  | .anonymous, acc => acc
  | .str p s, acc => rootParts p (.inl s :: acc)
  | .num p n, acc => rootParts p (.inr n :: acc)

theorem rootParts_eq (n : Lean.Name) (acc : List (String ⊕ Nat)) :
    rootParts n acc = (nameParts n).reverse ++ acc := by
  induction n generalizing acc with
  | anonymous => rfl
  | str p s ih => simp [rootParts, nameParts, ih]
  | num p k ih => simp [rootParts, nameParts, ih]

def nameOfParts : List (String ⊕ Nat) → Lean.Name
  | [] => .anonymous
  | .inl s :: parts => .str (nameOfParts parts) s
  | .inr n :: parts => .num (nameOfParts parts) n

theorem nameOfParts_nameParts (n : Lean.Name) : nameOfParts (nameParts n) = n := by
  induction n with
  | anonymous => rfl
  | str p s ih => simp only [nameParts, nameOfParts, ih]
  | num p k ih => simp only [nameParts, nameOfParts, ih]

theorem nameParts_nameOfParts (parts : List (String ⊕ Nat)) : nameParts (nameOfParts parts) = parts := by
  induction parts with
  | nil => rfl
  | cons part parts ih => cases part <;> simp only [nameOfParts, nameParts, ih]

/-- One component appended to a name. -/
def nameExtend (n : Lean.Name) : String ⊕ Nat → Lean.Name
  | .inl s => .str n s
  | .inr k => .num n k

/-- A name from its components from the root, extended left to right: a loop, equal to
`nameOfParts` of the reversed components (`nameOfRootParts_eq`). -/
def nameOfRootParts (parts : List (String ⊕ Nat)) : Lean.Name :=
  parts.foldl nameExtend .anonymous

theorem nameOfRootParts_eq (parts : List (String ⊕ Nat)) :
    nameOfRootParts parts = nameOfParts parts.reverse := by
  have foldr : ∀ ps : List (String ⊕ Nat),
      nameOfParts ps = ps.foldr (fun p n => nameExtend n p) .anonymous := by
    intro ps
    induction ps with
    | nil => rfl
    | cons p ps ih => cases p <;> simp [nameOfParts, nameExtend, ih]
  rw [nameOfRootParts, foldr, List.foldr_reverse]

/-- A Lean name (a claim's root statement), as the list of its components from the root: a string
component on the left of a sum, a numeric one on the right. The one encoding of names. -/
instance : Canonical Lean.Name :=
  ofEquiv (β := List (String ⊕ Nat)) nameOfRootParts
    (fun n => rootParts n []) (fun n => by simp [rootParts_eq, nameOfRootParts_eq, nameOfParts_nameParts])

/-! ## Nesting bounds

How deep a type's trees nest follows from how its instance is built: a leaf instance (`Nat`, a byte
string, an enumeration) nests no node; a list, an option, a pair, a sum and a dependent pair nest
one level more than their components; a type written through `ofEquiv` or `ofEmbedding` nests as
the type it is written through (`depth_le_written`). The tactic `canonical_depth` proves a bound
`∀ a, (toTree a).depth ≤ d` by following the instances, so a record's bound is read off its
instances rather than restated (`Records.receipt_depth`, `Records.refusalCertificate_depth`). -/

theorem depthAll_le {ts : List Tree} {d : Nat} (each : ∀ t ∈ ts, t.depth ≤ d) : Tree.depthAll ts ≤ d := by
  induction ts with
  | nil => exact Nat.zero_le _
  | cons t ts ih =>
    simp only [Tree.depthAll]
    exact Nat.max_le.mpr ⟨each t (List.mem_cons_self ..), ih fun u m => each u (List.mem_cons_of_mem _ m)⟩

theorem depth_le_nat {d : Nat} : ∀ n : Nat, (toTree n).depth ≤ d := fun _ => Nat.zero_le _

theorem depth_le_bytes {d : Nat} : ∀ bs : List UInt8, (toTree bs).depth ≤ d := fun _ => Nat.zero_le _

theorem depth_le_ofEnum {index : α → Nat} {values : List α} {lookup : ∀ a, values[index a]? = some a}
    {d : Nat} : ∀ a : α, (@toTree α (ofEnum index values lookup) a).depth ≤ d := fun _ => Nat.zero_le _

/-- A type written through a map `outOf` into `β` (`ofEquiv`, `ofEmbedding`: an instance whose
tree of `a` is the tree of `outOf a`) nests as `β` does. -/
theorem depth_le_written [Canonical β] {outOf : α → β} {read : Tree → Option α}
    {law : ∀ a, read (toTree (outOf a)) = some a} {d : Nat} (written : ∀ b : β, (toTree b).depth ≤ d) :
    ∀ a : α, (@toTree α ⟨fun a => toTree (outOf a), read, law⟩ a).depth ≤ d := fun a => written (outOf a)

theorem depth_le_unit {d : Nat} : ∀ u : Unit, (toTree u).depth ≤ d + 1 := fun _ => by
  simp [toTree, Tree.depth, Tree.depthAll]

theorem depth_le_list [Canonical α] {d : Nat} (each : ∀ a : α, (toTree a).depth ≤ d) :
    ∀ as : List α, (toTree as).depth ≤ d + 1 := fun as => by
  show Tree.depthAll (as.map toTree) + 1 ≤ d + 1
  exact Nat.succ_le_succ (depthAll_le fun t m => by
    obtain ⟨a, _, rfl⟩ := List.mem_map.mp m
    exact each a)

theorem depth_le_option [Canonical α] {d : Nat} (some : ∀ a : α, (toTree a).depth ≤ d) :
    ∀ o : Option α, (toTree o).depth ≤ d + 1
  | none => by simp [toTree, Tree.depth, Tree.depthAll]
  | .some a => by simpa [toTree, Tree.depth, Tree.depthAll] using some a

theorem depth_le_prod [Canonical α] [Canonical β] {d : Nat} (first : ∀ a : α, (toTree a).depth ≤ d)
    (second : ∀ b : β, (toTree b).depth ≤ d) : ∀ p : α × β, (toTree p).depth ≤ d + 1 := fun p => by
  simpa [toTree, Tree.depth, Tree.depthAll] using Nat.max_le.mpr ⟨first p.1, second p.2⟩

theorem depth_le_sum [Canonical α] [Canonical β] {d : Nat} (left : ∀ a : α, (toTree a).depth ≤ d)
    (right : ∀ b : β, (toTree b).depth ≤ d) : ∀ s : α ⊕ β, (toTree s).depth ≤ d + 1
  | .inl a => by simpa [toTree, Tree.depth, Tree.depthAll] using left a
  | .inr b => by simpa [toTree, Tree.depth, Tree.depthAll] using right b

theorem depth_le_sigma {β : α → Type} [Canonical α] [∀ a, Canonical (β a)] {d : Nat}
    (index : ∀ a : α, (toTree a).depth ≤ d) (value : ∀ a, ∀ b : β a, (toTree b).depth ≤ d) :
    ∀ p : Sigma β, (toTree p).depth ≤ d + 1 := fun p => by
  simpa [toTree, Tree.depth, Tree.depthAll] using Nat.max_le.mpr ⟨index p.1, value p.1 p.2⟩

/-- Prove `∀ a, (toTree a).depth ≤ d` by following the instances (the lemmas above); fails if `d`
is below what the instances give. -/
macro "canonical_depth" : tactic => `(tactic| repeat' first
  | exact depth_le_nat | exact depth_le_bytes | exact depth_le_ofEnum
  | apply depth_le_list | apply depth_le_option | apply depth_le_prod | apply depth_le_sum
  | apply depth_le_sigma | exact depth_le_unit | apply depth_le_written | intro _)

end Canonical

end Concrete.Evidence.Wire
