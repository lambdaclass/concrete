import Concrete.Evidence.Wire

/-!
# Canonical trees: the wire form of structured carriers (R-0743 step 7d.4, ISS-0160)

The carriers whose digests a certificate records (the BIR, the LCB source function and job, the
trap table, the LCB input, the LLVM modules) are recursive, indexed families with many
constructors. Each is written through one self-delimiting form, a `Tree`:

* `nat n` is the tag byte `0`, then `n` (`Codec.nat`);
* `bytes bs` is the tag byte `1`, then `bs` as a byte string (`Codec.bytes`);
* `node tag children` is the tag byte `2`, then `tag`, then the number of children, then each
  child in order.

A type is written as a tree by `Canonical.toTree` and read back by `Canonical.ofTree`, with one
proof obligation, the round trip `ofTree (toTree a) = some a`. A structure is a `node 0` of its
fields in declaration order; an inductive type is a `node` whose tag is the constructor's index,
with the constructor's arguments, implicit indices included, in order; a finite enumeration is
`nat` of its constructor index; text is `bytes` of its UTF-8. Every index a constructor of an
indexed family fixes (a value's type, an operation's signature) is written, so two values that
differ only in a type, a name or a layout have different trees.

`Canonical.codec` is a `Wire.Codec`, so it has the codec's exact law (`Codec.exact`) and everything
that follows from it: round trip, injectivity, canonicity and prefix freedom. Its decoder reads a
tree, reads the value from the tree, and accepts only if re-encoding the value gives exactly the
bytes read (`Codec.ofRoundTrip`). Canonicity therefore needs no per-type proof: a byte string some
lenient reader would accept but that is not the encoding of what it reads is refused by the
comparison. The decoder is structural (fuel bounded by the input length), so the kernel evaluates
it; replay never decodes a carrier, only encodes the recomputed one and hashes it.
-/

namespace Concrete.Evidence.Wire

namespace Codec

variable {α : Type}

/-- A codec from an encoder and a prefix reader that is its left inverse. The decoder accepts what
the reader returns only if re-encoding it gives exactly the bytes consumed, so it is exact with no
proof that the reader itself is canonical. -/
def ofRoundTrip (enc : α → List UInt8) (dec : List UInt8 → Option (α × List UInt8))
    (roundTrip : ∀ a rest, dec (enc a ++ rest) = some (a, rest)) (nonempty : ∀ a, enc a ≠ []) :
    Codec α where
  encode := enc
  decode bytes := match dec bytes with
    | some (a, rest) => if enc a ++ rest = bytes then some (a, rest) else none
    | none => none
  exact bytes a rest := by
    constructor
    · intro h
      split at h
      · rename_i a' rest' _
        split at h
        · rename_i same
          cases h
          exact same.symm
        · cases h
      · cases h
    · rintro rfl
      rw [roundTrip]
      simp
  nonempty := nonempty

end Codec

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

/-- Read `count` trees in order with the reader `read`. -/
def readChildren (read : List UInt8 → Option (Tree × List UInt8)) :
    Nat → List UInt8 → Option (List Tree × List UInt8)
  | 0, input => some ([], input)
  | count + 1, input => match read input with
    | some (t, rest) => match readChildren read count rest with
      | some (ts, rest') => some (t :: ts, rest')
      | none => none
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
      | some (count, r') => match readChildren (readFuel fuel) count r' with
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
    rw [readChildren_encodeAll cs fuel rest bound]

theorem readChildren_encodeAll : ∀ (cs : List Tree) (fuel : Nat) (rest : List UInt8),
    (encodeAll cs).length ≤ fuel →
      readChildren (readFuel fuel) cs.length (encodeAll cs ++ rest) = some (cs, rest)
  | [], _, _, _ => by simp [encodeAll, readChildren]
  | t :: ts, fuel, rest, h => by
    have bounds : t.encode.length ≤ fuel ∧ (encodeAll ts).length ≤ fuel := by
      simp only [encodeAll, List.length_append] at h
      omega
    simp only [encodeAll, List.append_assoc, List.length_cons, readChildren]
    rw [readFuel_encode t fuel _ bounds.1]
    simp only [readChildren_encodeAll ts fuel rest bounds.2]
end

theorem read_encode (t : Tree) (rest : List UInt8) : read (t.encode ++ rest) = some (t, rest) :=
  readFuel_encode t _ rest (by simp)

/-- The tree codec. -/
def codec : Codec Tree := ofRoundTrip encode read read_encode encode_ne_nil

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
  Codec.ofRoundTrip (fun a => (toTree a).encode)
    (fun bytes => match Tree.read bytes with
      | some (t, rest) => (ofTree t).map fun a => (a, rest)
      | none => none)
    (fun a rest => by simp [Tree.read_encode])
    (fun a => Tree.encode_ne_nil _)

/-- The bytes of a value. -/
abbrev encode [Canonical α] (a : α) : List UInt8 := (codec α).encode a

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

instance : Canonical (List UInt8) where
  toTree := .bytes
  ofTree
    | .bytes bs => some bs
    | _ => none
  ofTree_toTree _ := rfl

/-- A type that has its own `Wire.Codec`, written as `bytes` of that codec's encoding: the same
encoding framed as a byte string, so the type keeps exactly one encoding (the schema's component
types, `Concrete.Evidence.Codecs`). -/
@[reducible] def ofCodec (c : Codec α) : Canonical α :=
  ofEmbedding (β := List UInt8) c.read c.encode c.read_encode

instance : Canonical ByteArray := ofEquiv (β := List UInt8) (fun bs => ⟨bs.toArray⟩)
  (fun b => b.data.toList) (fun _ => rfl)

/-- Text, as `bytes` of its UTF-8; reading refuses invalid UTF-8 (`Codec.utf8Decode`). -/
instance : Canonical String :=
  ofEmbedding (β := List UInt8) Codec.utf8Decode (fun s => s.toUTF8.data.toList) Codec.utf8Decode_toUTF8

instance : Canonical UInt8 :=
  ofEmbedding (β := Nat) (fun n => if n < 256 then some (UInt8.ofNat n) else none) UInt8.toNat
    (fun b => by simp [b.toNat_lt])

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

/-- The elements of a list, written with `f`, read with `g`. -/
def readAll (g : Tree → Option α) : List Tree → Option (List α)
  | [] => some []
  | t :: ts => match g t, readAll g ts with
    | some a, some as => some (a :: as)
    | _, _ => none

theorem readAll_map {f : α → Tree} {g : Tree → Option α} (h : ∀ a, g (f a) = some a) :
    ∀ as : List α, readAll g (as.map f) = some as
  | [] => rfl
  | a :: as => by simp [readAll, h, readAll_map h as]

/-- A list, as a `node 0` of its elements. -/
instance [Canonical α] : Canonical (List α) where
  toTree as := .node 0 (as.map toTree)
  ofTree
    | .node 0 ts => readAll ofTree ts
    | _ => none
  ofTree_toTree as := readAll_map ofTree_toTree as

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

/-- A Lean name, as the list of its components from the root. -/
instance : Canonical Lean.Name :=
  ofEquiv (β := List (String ⊕ Nat)) (fun parts => nameOfParts parts.reverse)
    (fun n => (nameParts n).reverse) (fun n => by simp [nameOfParts_nameParts])

end Canonical

end Concrete.Evidence.Wire
