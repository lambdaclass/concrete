/-!
# SHA-256 for artifact byte identities

This total Lean implementation ports the UInt32 compression loop from the frozen compiler.
Its normal driver execution relies on the Lean compiler and runtime. Reference vectors provide
regression evidence for the implementation. SHA-256 identities carry no semantic correspondence.
-/

namespace Concrete.Artifact.Sha256

private def k : Array UInt32 := #[
  0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
  0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
  0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
  0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
  0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
  0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
  0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
  0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2]

@[inline] private def rotr (x : UInt32) (n : UInt32) : UInt32 := (x >>> n) ||| (x <<< (32 - n))

/-- FIPS 180-4 § 5.1.1 padding, as bytes. -/
private def padWithLength (msg : ByteArray) (len : Nat) : ByteArray := Id.run do
  let paddedLen := ((len + 9 + 63) / 64) * 64
  let mut out := msg.push 0x80
  for _ in [0:paddedLen - len - 9] do
    out := out.push 0
  let bits := len * 8
  for i in [0:8] do
    out := out.push ((bits >>> (8 * (7 - i))) % 256).toUInt8
  return out

private def pad (msg : ByteArray) : ByteArray := padWithLength msg msg.size

private def loadWords (p : ByteArray) (off : Nat) : Array UInt32 := Id.run do
  let mut w : Array UInt32 := Array.replicate 64 0
  for j in [0:16] do
    let b i := (p.get! (off + 4 * j + i)).toUInt32
    w := w.set! j ((b 0 <<< 24) ||| (b 1 <<< 16) ||| (b 2 <<< 8) ||| b 3)
  return w

/-- Compress the 64-byte block at `off` into `h`. -/
private def compress (h : Array UInt32) (p : ByteArray) (off : Nat) : Array UInt32 := Id.run do
  let mut w := loadWords p off
  for i in [16:64] do
    let x := w[i - 15]!
    let y := w[i - 2]!
    let s0 := rotr x 7 ^^^ rotr x 18 ^^^ (x >>> 3)
    let s1 := rotr y 17 ^^^ rotr y 19 ^^^ (y >>> 10)
    w := w.set! i (s1 + w[i - 7]! + s0 + w[i - 16]!)
  let mut a := h[0]!
  let mut b := h[1]!
  let mut c := h[2]!
  let mut d := h[3]!
  let mut e := h[4]!
  let mut f := h[5]!
  let mut g := h[6]!
  let mut hh := h[7]!
  for i in [0:64] do
    let t1 := hh + (rotr e 6 ^^^ rotr e 11 ^^^ rotr e 25) + ((e &&& f) ^^^ ((~~~e) &&& g))
              + k[i]! + w[i]!
    let t2 := (rotr a 2 ^^^ rotr a 13 ^^^ rotr a 22) + ((a &&& b) ^^^ (a &&& c) ^^^ (b &&& c))
    hh := g
    g := f
    f := e
    e := d + t1
    d := c
    c := b
    b := a
    a := t1 + t2
  return #[h[0]! + a, h[1]! + b, h[2]! + c, h[3]! + d,
           h[4]! + e, h[5]! + f, h[6]! + g, h[7]! + hh]

private def initial : Array UInt32 := #[0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
                                0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19]

private def blocks (initialState : Array UInt32) (p : ByteArray) (count : Nat) : Array UInt32 := Id.run do
  let mut h := initialState
  for blk in [0:count] do
    h := compress h p (64 * blk)
  return h

private def serialize (h : Array UInt32) : ByteArray := Id.run do
  let mut out := ByteArray.emptyWithCapacity 32
  for x in h do
    out := out.push (x >>> 24).toUInt8 |>.push (x >>> 16).toUInt8
             |>.push (x >>> 8).toUInt8 |>.push x.toUInt8
  return out

private def hashBytes (msg : ByteArray) : ByteArray :=
  let p := pad msg
  serialize (blocks initial p (p.size / 64))

/-- SHA-256 of a byte message. Refuse lengths outside the FIPS 180-4 64-bit bit length. -/
def hash (msg : ByteArray) : Option ByteArray :=
  if msg.size ≥ 2^61 then none else some (hashBytes msg)

theorem hash_eq_none_iff {msg : ByteArray} : hash msg = none ↔ msg.size ≥ 2^61 := by
  unfold hash
  split <;> simp_all


private theorem foldl_congr_on {α β : Type} (xs : List β) (f g : α → β → α)
    (agree : ∀ x ∈ xs, ∀ a, f a x = g a x) (init : α) :
    xs.foldl f init = xs.foldl g init := by
  induction xs generalizing init with
  | nil => rfl
  | cons x xs ih =>
    simp only [List.foldl_cons, agree x (by simp)]
    exact ih (fun y hy => agree y (by simp [hy])) _

private theorem compress_congr (h : Array UInt32) (a b : ByteArray) (i j : Nat)
    (same : ∀ k < 64, a.get! (i + k) = b.get! (j + k)) :
    compress h a i = compress h b j := by
  suffices loadWords a i = loadWords b j by simp only [compress, this]
  simp [loadWords, Std.Legacy.Range.size, ← List.range_eq_range']
  apply foldl_congr_on
  intro x hx w
  have hx' : x < 16 := by
    simp at hx
    exact hx
  simp only [Nat.add_assoc]
  rw [same (4*x) (by omega), same (4*x+1) (by omega), same (4*x+2) (by omega),
    same (4*x+3) (by omega)]


private theorem push_append (a b : ByteArray) (x : UInt8) :
    (a ++ b).push x = a ++ b.push x := by
  simp [ByteArray.ext_iff, ByteArray.data_push, ByteArray.data_append]

private theorem foldPush_append (a b : ByteArray) (xs : List Nat) (f : Nat → UInt8) :
    xs.foldl (fun s i => s.push (f i)) (a ++ b) =
      a ++ xs.foldl (fun s i => s.push (f i)) b := by
  induction xs generalizing b with
  | nil => rfl
  | cons i xs ih => simp [push_append, ih]

private theorem padWithLength_append (a b : ByteArray) (len : Nat) :
    padWithLength (a ++ b) len = a ++ padWithLength b len := by
  simp [padWithLength, Std.Legacy.Range.size, push_append, foldPush_append]

private theorem blocks_fold (h : Array UInt32) (p : ByteArray) (count : Nat) :
    blocks h p count = (List.range count).foldl (fun s blk => compress s p (64 * blk)) h := by
  simp [blocks, Std.Legacy.Range.size, List.range_eq_range']


private theorem getBang (a : ByteArray) (i : Nat) (hi : i < a.size) :
    a.get! i = a[i] := by
  cases a
  exact getElem!_pos _ i hi

private theorem blocks_append (h : Array UInt32) (a b : ByteArray) (m n : Nat)
    (ha : a.size = 64 * m) (hb : 64 * n ≤ b.size) :
    blocks h (a ++ b) (m + n) = blocks (blocks h a m) b n := by
  simp only [blocks_fold, List.range_add (n := m) (m := n), List.foldl_append, List.foldl_map]
  have left : (List.range m).foldl (fun s blk => compress s (a ++ b) (64 * blk)) h =
      (List.range m).foldl (fun s blk => compress s a (64 * blk)) h := by
    apply foldl_congr_on
    intro blk hblk s
    have : blk < m := List.mem_range.mp hblk
    apply compress_congr
    intro k hk
    have bound : 64 * blk + k < a.size := by omega
    have bound' : 64 * blk + k < (a ++ b).size := by simp [ByteArray.size_append]; omega
    rw [getBang _ _ bound, getBang _ _ bound', ByteArray.getElem_append_left bound]
  rw [left]
  apply foldl_congr_on
  intro blk hblk s
  have : blk < n := List.mem_range.mp hblk
  apply compress_congr
  intro k hk
  have bound : 64 * blk + k < b.size := by omega
  have bound' : 64 * (m + blk) + k < (a ++ b).size := by simp [ByteArray.size_append]; omega
  have offset : 64 * (m + blk) + k - a.size = 64 * blk + k := by omega
  rw [getBang _ _ bound', ByteArray.getElem_append_right (by omega), getBang _ _ bound]
  simp only [offset]

private theorem blocks_extract (h : Array UInt32) (msg : ByteArray) (m : Nat)
    (hm : 64 * m ≤ msg.size) :
    blocks h (msg.extract 0 (64 * m)) m = blocks h msg m := by
  simp only [blocks_fold]
  apply foldl_congr_on
  intro blk hblk s
  have : blk < m := List.mem_range.mp hblk
  apply compress_congr
  intro k hk
  have bound : 64 * blk + k < msg.size := by omega
  have bound' : 64 * blk + k < (msg.extract 0 (64 * m)).size := by
    simp [ByteArray.size_extract, Nat.min_eq_left hm]
    omega
  rw [getBang _ _ bound', getBang _ _ bound, ByteArray.getElem_extract]
  simp only [Nat.zero_add]

/-- The state after a sequence of byte chunks, with only the last partial block buffered. -/
structure Stream where
  private mk ::
  state : Array UInt32
  tail : ByteArray
  length : Nat

def Stream.empty : Stream := ⟨initial, ByteArray.empty, 0⟩

def Stream.update (s : Stream) (chunk : ByteArray) : Stream :=
  let available := if s.tail.size = 0 then chunk else s.tail ++ chunk
  let count := available.size / 64
  ⟨blocks s.state available count, available.extract (64 * count) available.size,
    s.length + chunk.size⟩

def Stream.finish (s : Stream) : Option ByteArray :=
  if s.length ≥ 2^61 then none else
    let padding := padWithLength s.tail s.length
    some (serialize (blocks s.state padding (padding.size / 64)))

/-- Hash an in-memory message through the same streaming interface as a file. -/
def hashStreaming (msg : ByteArray) : Option ByteArray :=
  (Stream.empty.update msg).finish


private theorem splitMessage (msg : ByteArray) (m : Nat) (hm : 64 * m ≤ msg.size) :
    msg.extract 0 (64 * m) ++ msg.extract (64 * m) msg.size = msg := by
  rw [← ByteArray.extract_eq_extract_append_extract (64 * m) (by omega) hm,
    ByteArray.extract_zero_size]

private theorem finishFrom (msg tail : ByteArray) (m : Nat)
    (hm : m = msg.size / 64) (ht : tail = msg.extract (64 * m) msg.size) :
    serialize (blocks (blocks initial msg m) (padWithLength tail msg.size)
      ((padWithLength tail msg.size).size / 64)) = hashBytes msg := by
  let full := msg.extract 0 (64 * m)
  have bound : 64 * m ≤ msg.size := by omega
  have split : full ++ tail = msg := by rw [ht]; exact splitMessage msg m bound
  have size : full.size = 64 * m := by simp [full, ByteArray.size_extract, Nat.min_eq_left bound]
  have padded : pad msg = full ++ padWithLength tail msg.size := by
    unfold pad
    conv => lhs; arg 1; rw [← split]
    exact padWithLength_append full tail msg.size
  simp only [hashBytes, padded, ByteArray.size_append, size]
  rw [show (64 * m + (padWithLength tail msg.size).size) / 64 =
      m + (padWithLength tail msg.size).size / 64 by omega]
  rw [blocks_append _ _ _ _ _ size (by omega), blocks_extract _ _ _ bound]

/-- The in-memory streaming hash agrees with the executable specification for every byte array. -/
theorem hashStreaming_eq_hash (msg : ByteArray) : hashStreaming msg = hash msg := by
  simp only [hashStreaming, Stream.empty, Stream.update, Stream.finish, ByteArray.size_empty,
    ite_eq_left, Nat.zero_add]
  unfold hash
  split
  · rfl
  · rw [finishFrom msg _ _ rfl rfl]


private theorem update_bytes (msg chunk : ByteArray) :
    (Stream.empty.update msg).update chunk = Stream.empty.update (msg ++ chunk) := by
  let m := msg.size / 64
  let full := msg.extract 0 (64 * m)
  let rest := msg.extract (64 * m) msg.size
  have bound : 64 * m ≤ msg.size := by dsimp [m]; omega
  have size : full.size = 64 * m := by simp [full, ByteArray.size_extract, Nat.min_eq_left bound]
  have split := splitMessage msg m bound
  change full ++ rest = msg at split
  have joined : msg ++ chunk = full ++ (rest ++ chunk) := by
    rw [← ByteArray.append_assoc, split]
  have available : (if rest.size = 0 then chunk else rest ++ chunk) = rest ++ chunk := by
    split
    · rename_i zero
      simp [ByteArray.size_eq_zero_iff.mp zero]
    · rfl
  have total : (msg ++ chunk).size = 64 * m + (rest ++ chunk).size := by
    rw [joined, ByteArray.size_append, size]
  let n := (rest ++ chunk).size / 64
  have count : (msg ++ chunk).size / 64 = m + n := by dsimp [n]; omega
  simp only [Stream.update, Stream.empty, ByteArray.size_empty, ite_eq_left, Nat.zero_add]
  change
    (show Stream from
    ⟨blocks (blocks initial msg m) (if rest.size = 0 then chunk else rest ++ chunk) _,
      (if rest.size = 0 then chunk else rest ++ chunk).extract _ _, msg.size + chunk.size⟩) =
    (show Stream from
    ⟨blocks initial (msg ++ chunk) ((msg ++ chunk).size / 64),
      (msg ++ chunk).extract (64 * ((msg ++ chunk).size / 64)) (msg ++ chunk).size,
      (msg ++ chunk).size⟩)
  rw [available, count, total]
  have state : blocks initial (msg ++ chunk) (m + n) =
      blocks (blocks initial msg m) (rest ++ chunk) n := by
    rw [joined, blocks_append _ _ _ _ _ size (by dsimp [n]; omega),
      blocks_extract _ _ _ bound]
  rw [state]
  have tail : (msg ++ chunk).extract (64 * (m + n)) (64 * m + (rest ++ chunk).size) =
      (rest ++ chunk).extract (64 * n) (rest ++ chunk).size := by
    rw [joined, Nat.mul_add, ByteArray.extract_append_size_add' size.symm]
  rw [tail, ← total]
  simp [n, ByteArray.size_append]

/-- Arbitrary chunk boundaries yield the same state as feeding the concatenated bytes at once. -/
theorem updateChunks_eq (chunks : List ByteArray) :
    chunks.foldl Stream.update Stream.empty =
      Stream.empty.update (chunks.foldl (· ++ ·) ByteArray.empty) := by
  have invariant (msg : ByteArray) :
      chunks.foldl Stream.update (Stream.empty.update msg) =
        Stream.empty.update (chunks.foldl (· ++ ·) msg) := by
    induction chunks generalizing msg with
    | nil => rfl
    | cons chunk chunks ih =>
      simp only [List.foldl_cons, update_bytes, ih]
  have empty : Stream.empty.update ByteArray.empty = Stream.empty := by
    simp [Stream.update, Stream.empty, blocks_fold, ByteArray.size_empty]
  simpa only [empty] using invariant ByteArray.empty

/-- Finalization agrees with the specification for any sequence of chunks. -/
theorem hashChunks_eq_hash (chunks : List ByteArray) :
    (chunks.foldl Stream.update Stream.empty).finish =
      hash (chunks.foldl (· ++ ·) ByteArray.empty) := by
  rw [updateChunks_eq]
  exact hashStreaming_eq_hash _

end Concrete.Artifact.Sha256
