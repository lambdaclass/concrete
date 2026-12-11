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

@[inline] private def inputWord (p : ByteArray) (off j : Nat) : UInt32 :=
  let b i := (p.get! (off + 4 * j + i)).toUInt32
  (b 0 <<< 24) ||| (b 1 <<< 16) ||| (b 2 <<< 8) ||| b 3

private def fillWords (scratch : Array UInt32) (p : ByteArray) (off : Nat) : Array UInt32 := Id.run do
  let mut w := scratch
  for j in [0:16] do
    w := w.set! j (inputWord p off j)
  return w

private def loadWords (p : ByteArray) (off : Nat) : Array UInt32 :=
  fillWords (Array.replicate 64 0) p off

@[inline] private def scheduleWord (w : Array UInt32) (i : Nat) : UInt32 :=
  let x := w[i - 15]!
  let y := w[i - 2]!
  let s0 := rotr x 7 ^^^ rotr x 18 ^^^ (x >>> 3)
  let s1 := rotr y 17 ^^^ rotr y 19 ^^^ (y >>> 10)
  s1 + w[i - 7]! + s0 + w[i - 16]!

private def extendSchedule (loaded : Array UInt32) : Array UInt32 := Id.run do
  let mut w := loaded
  for i in [16:64] do
    w := w.set! i (scheduleWord w i)
  return w

/-- Apply the reference rounds and feed the result forward into the chaining state. -/
private def rounds (h w : Array UInt32) : Array UInt32 := Id.run do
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

/-- Compress the 64-byte block at `off` into `h`. -/
private def compress (h : Array UInt32) (p : ByteArray) (off : Nat) : Array UInt32 :=
  rounds h (extendSchedule (loadWords p off))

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
  simp [loadWords, fillWords, Std.Legacy.Range.size, ← List.range_eq_range']
  apply foldl_congr_on
  intro x hx w
  have hx' : x < 16 := by
    simp at hx
    exact hx
  simp only [inputWord, Nat.add_assoc]
  rw [same (4*x+0) (by omega), same (4*x+1) (by omega), same (4*x+2) (by omega),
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

-- Scalar fields stay unboxed across blocks. The executable specification still uses arrays.
private structure ChainingState where
  a : UInt32
  b : UInt32
  c : UInt32
  d : UInt32
  e : UInt32
  f : UInt32
  g : UInt32
  hh : UInt32

private def ChainingState.toArray (h : ChainingState) : Array UInt32 :=
  #[h.a, h.b, h.c, h.d, h.e, h.f, h.g, h.hh]

private def ChainingState.ofArray (h : Array UInt32) : ChainingState :=
  ⟨h[0]!, h[1]!, h[2]!, h[3]!, h[4]!, h[5]!, h[6]!, h[7]!⟩

@[simp] private theorem ChainingState.size_toArray (h : ChainingState) : h.toArray.size = 8 := rfl

@[simp] private theorem ChainingState.of_to (h : ChainingState) : ofArray h.toArray = h := by
  cases h
  rfl

@[simp] private theorem ChainingState.to_of (h : Array UInt32) (size : h.size = 8) :
    (ofArray h).toArray = h := by
  apply Array.ext (by simp [size])
  intro i hi _
  have indices : i = 0 ∨ i = 1 ∨ i = 2 ∨ i = 3 ∨ i = 4 ∨ i = 5 ∨ i = 6 ∨ i = 7 := by
    simp [ofArray, toArray] at hi
    omega
  rcases indices with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl <;>
    simp [ofArray, toArray, getElem!_pos, size]

@[simp] private theorem compress_size (h : Array UInt32) (p : ByteArray) (off : Nat) :
    (compress h p off).size = 8 := by
  simp [compress, rounds, Std.Legacy.Range.size]

@[simp] private theorem blocks_size (h : Array UInt32) (p : ByteArray) (count : Nat)
    (size : h.size = 8) : (blocks h p count).size = 8 := by
  rw [blocks_fold]
  generalize List.range count = indices
  induction indices generalizing h with
  | nil => exact size
  | cons i indices ih => exact ih _ (compress_size _ _ _)

private def scalarRounds (h : ChainingState) (w : @& Array UInt32) (i : Nat) (fuel : Nat)
    (a b c d e f g hh : UInt32) : ChainingState :=
  match fuel with
  | 0 => ⟨h.a + a, h.b + b, h.c + c, h.d + d, h.e + e, h.f + f, h.g + g, h.hh + hh⟩
  | fuel + 1 =>
    let t1 := hh + (rotr e 6 ^^^ rotr e 11 ^^^ rotr e 25) + ((e &&& f) ^^^ ((~~~e) &&& g))
              + k[i]! + w[i]!
    let t2 := (rotr a 2 ^^^ rotr a 13 ^^^ rotr a 22) + ((a &&& b) ^^^ (a &&& c) ^^^ (b &&& c))
    scalarRounds h w (i + 1) fuel (t1 + t2) a b c (d + t1) e f g

private abbrev Registers := UInt32 × UInt32 × UInt32 × UInt32 × UInt32 × UInt32 × UInt32 × UInt32

private def roundStep (w : Array UInt32) (r : Registers) (i : Nat) : Registers :=
  let a := r.1
  let b := r.2.1
  let c := r.2.2.1
  let d := r.2.2.2.1
  let e := r.2.2.2.2.1
  let f := r.2.2.2.2.2.1
  let g := r.2.2.2.2.2.2.1
  let hh := r.2.2.2.2.2.2.2
  let t1 := hh + (rotr e 6 ^^^ rotr e 11 ^^^ rotr e 25) + ((e &&& f) ^^^ ((~~~e) &&& g))
            + k[i]! + w[i]!
  let t2 := (rotr a 2 ^^^ rotr a 13 ^^^ rotr a 22) + ((a &&& b) ^^^ (a &&& c) ^^^ (b &&& c))
  (t1 + t2, a, b, c, d + t1, e, f, g)

private def feedForward (h : Array UInt32) (r : Registers) : Array UInt32 :=
  let a := r.1
  let b := r.2.1
  let c := r.2.2.1
  let d := r.2.2.2.1
  let e := r.2.2.2.2.1
  let f := r.2.2.2.2.2.1
  let g := r.2.2.2.2.2.2.1
  let hh := r.2.2.2.2.2.2.2
  #[h[0]! + a, h[1]! + b, h[2]! + c, h[3]! + d,
    h[4]! + e, h[5]! + f, h[6]! + g, h[7]! + hh]

private theorem scalarRounds_fold (h : ChainingState) (w : Array UInt32) (i n : Nat)
    (a b c d e f g hh : UInt32) :
    (scalarRounds h w i n a b c d e f g hh).toArray =
      feedForward h.toArray ((List.range' i n).foldl (roundStep w) (a, b, c, d, e, f, g, hh)) := by
  induction n generalizing i a b c d e f g hh with
  | zero => simp [scalarRounds, feedForward, ChainingState.toArray]
  | succ n ih =>
    rw [scalarRounds, List.range'_succ, List.foldl_cons]
    simp only [roundStep]
    apply ih

private theorem rounds_eq_scalar (h : ChainingState) (w : Array UInt32) :
    rounds h.toArray w = (scalarRounds h w 0 64 h.a h.b h.c h.d h.e h.f h.g h.hh).toArray := by
  rw [scalarRounds_fold]
  simp [rounds, Std.Legacy.Range.size]
  generalize List.range' 0 64 = indices
  cases h
  rfl


private def overwrite (word : Array UInt32 → Nat → UInt32) (w : Array UInt32) (i : Nat) :
    Array UInt32 := w.set! i (word w i)

private theorem overwriteFold_size (word : Array UInt32 → Nat → UInt32)
    (xs : List Nat) (w : Array UInt32) :
    (xs.foldl (overwrite word) w).size = w.size := by
  induction xs generalizing w with
  | nil => rfl
  | cons i xs ih => simp [overwrite, ih]

/-- A schedule step reads only the words already overwritten for the current block. -/
private theorem overwriteFold_agree {startMin : Nat} (word : Array UInt32 → Nat → UInt32)
    (readsEarlier : ∀ (i : Nat), startMin ≤ i → ∀ (x y : Array UInt32),
      (∀ j < i, x[j]! = y[j]!) → word x i = word y i)
    (start count : Nat) (startBound : startMin ≤ start) (x y : Array UInt32)
    (hx : start + count ≤ x.size) (hy : start + count ≤ y.size)
    (agree : ∀ j < start, x[j]! = y[j]!) :
    ∀ j < start + count,
      ((List.range' start count).foldl (overwrite word) x)[j]! =
        ((List.range' start count).foldl (overwrite word) y)[j]! := by
  induction count generalizing start x y with
  | zero => simpa using agree
  | succ count ih =>
    rw [List.range'_succ, List.foldl_cons, List.foldl_cons]
    have bound : start + (count + 1) = start + 1 + count := by omega
    rw [bound]
    apply ih
    · omega
    · simp [overwrite]; omega
    · simp [overwrite]; omega
    · intro j hj
      by_cases same : start = j
      · subst j
        simp [overwrite, show start < x.size by omega,
          show start < y.size by omega, readsEarlier start startBound x y agree]
      · simpa only [overwrite, Array.getElem!_set!_ne _ _ _ _ same] using agree j (by omega)

private theorem fillWords_fold (w : Array UInt32) (p : ByteArray) (off : Nat) :
    fillWords w p off = (List.range' 0 16).foldl (overwrite fun _ => inputWord p off) w := by
  simp [fillWords, Std.Legacy.Range.size]
  rfl

private theorem extendSchedule_fold (w : Array UInt32) :
    extendSchedule w = (List.range' 16 48).foldl (overwrite scheduleWord) w := by
  simp [extendSchedule, Std.Legacy.Range.size]
  rfl

private theorem filledSize (w : Array UInt32) (p : ByteArray) (off : Nat) :
    (extendSchedule (fillWords w p off)).size = w.size := by
  simp only [extendSchedule_fold, fillWords_fold, overwriteFold_size]

private theorem scratch_eq (w : Array UInt32) (p : ByteArray) (off : Nat) (size : w.size = 64) :
    extendSchedule (fillWords w p off) = extendSchedule (loadWords p off) := by
  let zeroes := Array.replicate 64 (0 : UInt32)
  change extendSchedule (fillWords w p off) = extendSchedule (fillWords zeroes p off)
  have zeroSize : zeroes.size = 64 := by simp [zeroes]
  have initialWords : ∀ j < 16, (fillWords w p off)[j]! = (fillWords zeroes p off)[j]! := by
    rw [fillWords_fold, fillWords_fold]
    exact overwriteFold_agree (startMin := 0) (fun _ => inputWord p off)
      (fun _ _ _ _ _ => rfl) 0 16 (by decide) w zeroes (by omega) (by omega) (by simp)
  have recurrence (i : Nat) (hi : 16 ≤ i) (x y : Array UInt32)
      (agree : ∀ j < i, x[j]! = y[j]!) : scheduleWord x i = scheduleWord y i := by
    simp [scheduleWord, agree (i - 15) (by omega), agree (i - 2) (by omega),
      agree (i - 7) (by omega), agree (i - 16) (by omega)]
  apply Array.ext (by simp [filledSize, size, zeroSize])
  intro j hj hj'
  have hj'' : j < 16 + 48 := by simpa [filledSize, size] using hj
  rw [← getElem!_pos (extendSchedule (fillWords w p off)) j hj,
    ← getElem!_pos (extendSchedule (fillWords zeroes p off)) j hj']
  rw [extendSchedule_fold, extendSchedule_fold]
  exact overwriteFold_agree (startMin := 16) scheduleWord recurrence 16 48 (by decide)
    (fillWords w p off) (fillWords zeroes p off)
    (by simp [fillWords_fold, overwriteFold_size, size])
    (by simp [fillWords_fold, overwriteFold_size, zeroSize])
    initialWords j hj''


private def fastBlocks (initialState : ChainingState) (p : ByteArray) (count : Nat) (offset : Nat := 0) :
    ChainingState := Id.run do
  let mut w : Array UInt32 := Array.replicate 64 0
  let mut h := initialState
  for blk in [0:count] do
    w := extendSchedule (fillWords w p (offset + 64 * blk))
    h := scalarRounds h w 0 64 h.a h.b h.c h.d h.e h.f h.g h.hh
  return h

private def blockStep (p : ByteArray) (offset : Nat) (acc : Array UInt32 × ChainingState) (blk : Nat) :
    Array UInt32 × ChainingState :=
  let w := extendSchedule (fillWords acc.1 p (offset + 64 * blk))
  let h := acc.2
  (w, scalarRounds h w 0 64 h.a h.b h.c h.d h.e h.f h.g h.hh)

private theorem blockFold_eq (p : ByteArray) (offset : Nat) (indices : List Nat)
    (w : Array UInt32) (h : ChainingState)
    (size : w.size = 64) :
    (indices.foldl (blockStep p offset) (w, h)).2.toArray =
      indices.foldl (fun state blk => compress state p (offset + 64 * blk)) h.toArray := by
  induction indices generalizing w h with
  | nil => rfl
  | cons blk indices ih =>
    simp only [List.foldl_cons, blockStep]
    rw [ih _ _ (by rw [filledSize, size]), scratch_eq w p (offset + 64 * blk) size]
    rw [compress, rounds_eq_scalar]

private theorem fastBlocks_fold (h : ChainingState) (p : ByteArray) (count offset : Nat) :
    (fastBlocks h p count offset).toArray =
      (List.range count).foldl (fun s blk => compress s p (offset + 64 * blk)) h.toArray := by
  simp [fastBlocks, Std.Legacy.Range.size, ← List.range_eq_range']
  exact blockFold_eq p offset _ _ _ (by simp)

private theorem fastBlocks_eq (h : ChainingState) (p : ByteArray) (count : Nat) :
    fastBlocks h p count = .ofArray (blocks h.toArray p count) := by
  rw [← ChainingState.of_to (fastBlocks h p count), fastBlocks_fold, blocks_fold]
  simp

private theorem fastBlocks_at_eq (h : ChainingState) (p : ByteArray) (offset count : Nat)
    (fits : offset + 64 * count ≤ p.size) :
    fastBlocks h p count offset = .ofArray (blocks h.toArray (p.extract offset p.size) count) := by
  rw [← ChainingState.of_to (fastBlocks h p count offset), fastBlocks_fold, blocks_fold]
  apply congrArg ChainingState.ofArray
  apply foldl_congr_on
  intro blk member state
  have i := List.mem_range.mp member
  apply compress_congr
  intro k hk
  have size : (p.extract offset p.size).size = p.size - offset := by simp
  rw [getBang _ _ (by omega), getBang _ _ (by omega), ByteArray.getElem_extract]
  simp only [Nat.add_assoc]

/-- The state after a sequence of byte chunks, with only the last partial block buffered. -/
structure Stream where
  private mk ::
  state : ChainingState
  tail : ByteArray
  length : Nat

/-- The initial chaining state, written field by field so the compiled code reads no array
(`ChainingState.ofArray` reads with `h[i]!`, a panicking accessor the front-end fallback ban
refuses). It is `.ofArray initial` (`initialState_eq`). -/
private def initialState : ChainingState :=
  ⟨0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19⟩

private theorem initialState_eq : initialState = .ofArray initial := rfl

def Stream.empty : Stream := ⟨initialState, ByteArray.empty, 0⟩

def Stream.update (s : Stream) (chunk : ByteArray) : Stream :=
  let length := s.length + chunk.size
  if s.tail.size = 0 then
    let count := chunk.size / 64
    ⟨fastBlocks s.state chunk count, chunk.extract (64 * count) chunk.size, length⟩
  else
    let needed := 64 - s.tail.size
    if chunk.size < needed then
      ⟨s.state, s.tail ++ chunk, length⟩
    else
      let boundary := chunk.copySlice 0 s.tail s.tail.size needed
      let count := (chunk.size - needed) / 64
      ⟨fastBlocks (fastBlocks s.state boundary 1) chunk count needed,
        chunk.extract (needed + 64 * count) chunk.size, length⟩

private theorem update_spec (s : Stream) (chunk : ByteArray) (tailBound : s.tail.size < 64) :
    s.update chunk =
      let bytes := s.tail ++ chunk
      let count := bytes.size / 64
      ⟨.ofArray (blocks s.state.toArray bytes count), bytes.extract (64 * count) bytes.size,
        s.length + chunk.size⟩ := by
  unfold Stream.update
  split
  · rename_i empty
    simp [ByteArray.size_eq_zero_iff.mp empty, fastBlocks_eq]
  · rename_i nonempty
    dsimp only
    split
    · rename_i short
      have count : (s.tail ++ chunk).size / 64 = 0 := by
        rw [ByteArray.size_append]
        omega
      rw [count]
      simp [blocks_fold, -ByteArray.size_append, ByteArray.extract_zero_size]
    · rename_i enough
      let needed := 64 - s.tail.size
      let n := (chunk.size - needed) / 64
      let first := s.tail ++ chunk.extract 0 needed
      let rest := chunk.extract needed chunk.size
      have fit : needed ≤ chunk.size := by omega
      have size : first.size = 64 := by
        simp [first, ByteArray.size_extract, Nat.min_eq_left fit, needed]
        omega
      have restSize : rest.size = chunk.size - needed := by simp [rest]
      have splitBytes : s.tail ++ chunk = first ++ rest := by
        simp [first, rest, ByteArray.append_assoc, Nat.max_eq_right fit]
      have count : (s.tail ++ chunk).size / 64 = 1 + n := by
        rw [ByteArray.size_append]
        dsimp [n, needed]
        omega
      have copied : chunk.copySlice 0 s.tail s.tail.size needed = first := by
        simp [ByteArray.copySlice_eq_append, first]
      change Stream.mk (fastBlocks (fastBlocks s.state _ 1) chunk n needed) _ _ = _
      rw [copied, fastBlocks_at_eq _ _ _ _ (by dsimp [n]; omega), fastBlocks_eq, count,
        ChainingState.to_of _ (blocks_size _ _ _ (ChainingState.size_toArray _)),
        splitBytes, blocks_append _ _ _ _ _ (by simpa using size) (by rw [restSize]; dsimp [n]; omega)]
      have tail : (first ++ rest).extract (64 * (1 + n)) (first ++ rest).size =
          chunk.extract (needed + 64 * n) chunk.size := by
        rw [ByteArray.size_append, size, show 64 * (1 + n) = 64 + 64 * n by omega,
          ByteArray.extract_append_size_add' size.symm]
        dsimp only [rest]
        rw [ByteArray.extract_extract]
        rw [← show rest = chunk.extract needed chunk.size from rfl, restSize]
        congr 1
        omega
      rw [tail]

def Stream.finish (s : Stream) : Option ByteArray :=
  if s.length ≥ 2^61 then none else
    let padding := padWithLength s.tail s.length
    some (serialize (fastBlocks s.state padding (padding.size / 64)).toArray)

/-- Hash an in-memory message through the same streaming interface as a file. -/
def hashStreaming (msg : ByteArray) : Option ByteArray :=
  if msg.size ≥ 2^61 then none else (Stream.empty.update msg).finish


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
  by_cases bound : msg.size ≥ 2^61
  · simp [hashStreaming, hash, bound]
  · rw [hashStreaming, ite_eq_right bound, update_spec _ _ (by decide)]
    simp only [hash, bound, ite_false, Stream.empty, initialState_eq,
      Stream.finish, fastBlocks_eq, ByteArray.empty_append, Nat.zero_add]
    simp (disch := simp [initial]) only [ChainingState.to_of]
    rw [finishFrom msg _ _ rfl rfl]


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
  have total : (msg ++ chunk).size = 64 * m + (rest ++ chunk).size := by
    rw [joined, ByteArray.size_append, size]
  let n := (rest ++ chunk).size / 64
  have count : (msg ++ chunk).size / 64 = m + n := by dsimp [n]; omega
  have firstUpdate : Stream.empty.update msg =
      ⟨.ofArray (blocks initial msg m), rest, msg.size⟩ := by
    rw [update_spec _ _ (by decide)]
    simp [Stream.empty, initialState_eq, initial, m, rest]
  have tailBound : rest.size < 64 := by
    simp [rest, ByteArray.size_extract]
    omega
  rw [firstUpdate, update_spec _ _ tailBound, update_spec Stream.empty _ (by decide)]
  simp only [Stream.empty, initialState_eq, ByteArray.empty_append, Nat.zero_add]
  simp (disch := simp [initial]) only [ChainingState.to_of]
  rw [count, total]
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
    rw [update_spec _ _ (by decide)]
    simp [Stream.empty, initialState_eq, initial, blocks_fold, ByteArray.size_empty]
  simpa only [empty] using invariant ByteArray.empty

/-- Finalization agrees with the specification for any sequence of chunks. -/
theorem hashChunks_eq_hash (chunks : List ByteArray) :
    (chunks.foldl Stream.update Stream.empty).finish =
      hash (chunks.foldl (· ++ ·) ByteArray.empty) := by
  rw [updateChunks_eq]
  generalize chunks.foldl (· ++ ·) ByteArray.empty = msg
  by_cases bound : msg.size ≥ 2^61
  · rw [update_spec _ _ (by decide)]
    simp [hash, Stream.empty, Stream.finish, bound]
  · simpa only [hashStreaming, bound, ite_false] using hashStreaming_eq_hash msg


private theorem serialize_fold (h : Array UInt32) :
    serialize h = h.foldl (fun out x => out.push (x >>> 24).toUInt8 |>.push (x >>> 16).toUInt8
      |>.push (x >>> 8).toUInt8 |>.push x.toUInt8) (ByteArray.emptyWithCapacity 32) := by
  simp [serialize]

private theorem serialize_size (h : Array UInt32) : (serialize h).size = 4 * h.size := by
  rw [serialize_fold, ← Array.foldl_toList, ← Array.length_toList]
  suffices ∀ (out : ByteArray) (xs : List UInt32),
      (xs.foldl (fun out x => out.push (x >>> 24).toUInt8 |>.push (x >>> 16).toUInt8
        |>.push (x >>> 8).toUInt8 |>.push x.toUInt8) out).size = out.size + 4 * xs.length by
    have empty : (ByteArray.emptyWithCapacity 32).size = 0 := rfl
    simpa [empty] using this (ByteArray.emptyWithCapacity 32) h.toList
  intro out xs
  induction xs generalizing out with
  | nil => simp
  | cons x xs ih => simp [ih, ByteArray.size_push]; omega

/-- A SHA-256 value is 32 bytes. -/
theorem hash_size {msg value : ByteArray} (h : hash msg = some value) : value.size = 32 := by
  unfold hash at h
  split at h
  · cases h
  · cases h
    simp [hashBytes, serialize_size, blocks_size _ _ _ (by rfl : initial.size = 8)]

/-- SHA-256 accepts exactly the messages below `2^61` bytes. -/
theorem hash_isSome_iff {msg : ByteArray} : (hash msg).isSome ↔ msg.size < 2^61 := by
  unfold hash
  split <;> simp_all

/-! ## The list form

`hashList` is SHA-256 over a message given as a list of bytes, written with lists and structural
recursion only, so the Lean kernel evaluates it in time linear in the message: the message is read
once, front to back, four bytes to a word, and each block's schedule and rounds are lists of
words. It is `hash` of the same bytes (`hashList_eq`). -/

private def kList : List UInt32 := k.toList

private def sigma0 (x : UInt32) : UInt32 := rotr x 7 ^^^ rotr x 18 ^^^ (x >>> 3)
private def sigma1 (y : UInt32) : UInt32 := rotr y 17 ^^^ rotr y 19 ^^^ (y >>> 10)

/-- One round on the working registers. -/
private def listStep (r : ChainingState) (kw w : UInt32) : ChainingState :=
  let t1 := r.hh + (rotr r.e 6 ^^^ rotr r.e 11 ^^^ rotr r.e 25) + ((r.e &&& r.f) ^^^ ((~~~r.e) &&& r.g))
            + kw + w
  let t2 := (rotr r.a 2 ^^^ rotr r.a 13 ^^^ rotr r.a 22) + ((r.a &&& r.b) ^^^ (r.a &&& r.c) ^^^ (r.b &&& r.c))
  ⟨t1 + t2, r.a, r.b, r.c, r.d + t1, r.e, r.f, r.g⟩

/-- The rounds, one per constant and schedule word, in order. -/
private def listRounds : ChainingState → List UInt32 → List UInt32 → ChainingState
  | r, kw :: ks, w :: ws => listRounds (listStep r kw w) ks ws
  | r, _, _ => r

/-- The next schedule word from the words so far, latest first. -/
private def listNext (rev : List UInt32) : UInt32 :=
  sigma1 (rev.getD 1 0) + rev.getD 6 0 + sigma0 (rev.getD 14 0) + rev.getD 15 0

/-- Extend the schedule by `n` words; `rev` holds the words so far, latest first. -/
private def listSchedule : Nat → List UInt32 → List UInt32
  | 0, rev => rev
  | n + 1, rev => listSchedule n (listNext rev :: rev)

private def wordOf (a b c d : UInt8) : UInt32 :=
  (a.toUInt32 <<< 24) ||| (b.toUInt32 <<< 16) ||| (c.toUInt32 <<< 8) ||| d.toUInt32

/-- Read `n` big-endian words, the latest first onto `rev`, and the bytes after them. -/
private def listWords : Nat → List UInt8 → List UInt32 → Option (List UInt32 × List UInt8)
  | 0, rest, rev => some (rev, rest)
  | n + 1, a :: b :: c :: d :: rest, rev => listWords n rest (wordOf a b c d :: rev)
  | _ + 1, _, _ => none

/-- Compress one block, given its 16 words latest first. -/
private def listCompress (h : ChainingState) (rev : List UInt32) : ChainingState :=
  let r := listRounds h kList (listSchedule 48 rev).reverse
  ⟨h.a + r.a, h.b + r.b, h.c + r.c, h.d + r.d, h.e + r.e, h.f + r.f, h.g + r.g, h.hh + r.hh⟩

/-- Compress the blocks of a padded message in order, at most `fuel` of them. -/
private def listBlocks : Nat → ChainingState → List UInt8 → ChainingState
  | 0, h, _ => h
  | fuel + 1, h, bytes =>
    match listWords 16 bytes [] with
    | some (rev, rest) => listBlocks fuel (listCompress h rev) rest
    | none => h

/-- The eight bytes of a message's length in bits, most significant first. -/
private def lengthBytes (len : Nat) : List UInt8 :=
  (List.range 8).map fun i => (((len * 8) >>> (8 * (7 - i))) % 256).toUInt8

/-- FIPS 180-4 § 5.1.1 padding, as a list. -/
private def listPad (msg : List UInt8) (len : Nat) : List UInt8 :=
  msg ++ 0x80 :: (List.replicate (((len + 9 + 63) / 64) * 64 - len - 9) 0 ++ lengthBytes len)

private def wordBytes (x : UInt32) : List UInt8 :=
  [(x >>> 24).toUInt8, (x >>> 16).toUInt8, (x >>> 8).toUInt8, x.toUInt8]

private def listSerialize (h : ChainingState) : List UInt8 :=
  wordBytes h.a ++ wordBytes h.b ++ wordBytes h.c ++ wordBytes h.d ++ wordBytes h.e ++
    wordBytes h.f ++ wordBytes h.g ++ wordBytes h.hh

/-- **SHA-256 over a list of bytes**, refusing lengths outside the FIPS 180-4 64-bit bit length. -/
def hashList (msg : List UInt8) : Option (List UInt8) :=
  let len := msg.length
  if len ≥ 2^61 then none else
    some (listSerialize (listBlocks (len / 64 + 2) initialState (listPad msg len)))


/-! ### `hashList` is `hash` -/

private theorem kList_length : kList.length = 64 := rfl

private theorem scalarRounds_list (h : ChainingState) (w : Array UInt32) (size : w.size = 64) :
    ∀ n i, i + n = 64 → ∀ a b c d e f g hh : UInt32,
      scalarRounds h w i n a b c d e f g hh =
        let r := listRounds ⟨a, b, c, d, e, f, g, hh⟩ (kList.drop i) (w.toList.drop i)
        ⟨h.a + r.a, h.b + r.b, h.c + r.c, h.d + r.d, h.e + r.e, h.f + r.f, h.g + r.g, h.hh + r.hh⟩ := by
  intro n
  induction n with
  | zero =>
    intro i hi a b c d e f g hh
    subst hi
    have : List.drop 64 kList = [] := rfl
    rw [this, scalarRounds]
    rfl
  | succ n ih =>
    intro i hi a b c d e f g hh
    have ik : i < kList.length := by rw [kList_length]; omega
    have iw : i < w.toList.length := by simp [size]; omega
    rw [List.drop_eq_getElem_cons ik, List.drop_eq_getElem_cons iw, scalarRounds, ih (i + 1) (by omega)]
    have kk : k[i]! = kList[i] := by
      rw [getElem!_pos k i (by simpa [kList] using ik)]
      simp only [kList, Array.getElem_toList]
      rfl
    have ww : w[i]! = w.toList[i] := by
      rw [getElem!_pos w i (by simpa using iw)]
      simp
    simp only [listRounds, listStep, kk, ww]


private theorem overwrite_take (word : Array UInt32 → Nat → UInt32) (x : Array UInt32) (s : Nat)
    (hs : s < x.size) :
    (overwrite word x s).toList.take (s + 1) = x.toList.take s ++ [word x s] := by
  apply List.ext_getElem
  · simp [overwrite]; omega
  · intro j h1 h2
    simp only [overwrite, Array.set!_eq_setIfInBounds, Array.toList_setIfInBounds, List.getElem_take]
    by_cases js : j < s
    · rw [List.getElem_append_left (by simp; omega), List.getElem_take, List.getElem_set_ne (by omega)]
    · have : j = s := by simp at h1; omega
      subst this
      rw [List.getElem_append_right (by simp; omega)]
      simp

private theorem fill_take (f : Nat → UInt32) : ∀ (n s : Nat) (x : Array UInt32), s + n ≤ x.size →
    ((List.range' s n).foldl (overwrite fun _ => f) x).toList.take (s + n) =
      x.toList.take s ++ (List.range' s n).map f := by
  intro n
  induction n with
  | zero => intro s x _; simp
  | succ n ih =>
    intro s x hx
    rw [List.range'_succ, List.foldl_cons, show s + (n + 1) = s + 1 + n by omega,
      ih (s + 1) _ (by simp [overwrite]; omega), overwrite_take _ _ _ (by omega)]
    simp

/-- An entry of `x` below `s`, read from the words so far latest first. -/
private theorem getBang_rev (x : Array UInt32) (rev : List UInt32) (s j : Nat) (hs : s ≤ x.size)
    (prefix_ : x.toList.take s = rev.reverse) (hj : j < s) : x[j]! = rev.getD (s - 1 - j) 0 := by
  have len : rev.length = s := by
    have := congrArg List.length prefix_
    simp at this; omega
  rw [getElem!_pos x j (by omega), ← List.getElem_eq_getD (h := by omega) 0]
  have h1 : x[j] = (x.toList.take s)[j]'(by simp; omega) := by simp
  rw [h1]
  simp only [prefix_, List.getElem_reverse, len]

private theorem schedule_take : ∀ (n s : Nat) (x : Array UInt32) (rev : List UInt32), 16 ≤ s →
    s + n ≤ x.size → x.toList.take s = rev.reverse →
    ((List.range' s n).foldl (overwrite scheduleWord) x).toList.take (s + n) = (listSchedule n rev).reverse := by
  intro n
  induction n with
  | zero => intro s x rev _ _ pre; simpa [listSchedule] using pre
  | succ n ih =>
    intro s x rev hs hx pre
    have next : scheduleWord x s = listNext rev := by
      simp only [scheduleWord, listNext, sigma0, sigma1]
      rw [getBang_rev x rev s (s - 15) (by omega) pre (by omega),
        getBang_rev x rev s (s - 2) (by omega) pre (by omega),
        getBang_rev x rev s (s - 7) (by omega) pre (by omega),
        getBang_rev x rev s (s - 16) (by omega) pre (by omega)]
      rw [show s - 1 - (s - 15) = 14 by omega, show s - 1 - (s - 2) = 1 by omega,
        show s - 1 - (s - 7) = 6 by omega, show s - 1 - (s - 16) = 15 by omega]
    rw [List.range'_succ, List.foldl_cons, show s + (n + 1) = s + 1 + n by omega, listSchedule]
    apply ih (s + 1) _ _ (by omega) (by simp [overwrite]; omega)
    rw [overwrite_take _ _ _ (by omega), pre, next]
    simp


/-- The `j`-th big-endian word of a block. -/
private def blockWord (blk : List UInt8) (j : Nat) : UInt32 :=
  wordOf blk[4 * j]! blk[4 * j + 1]! blk[4 * j + 2]! blk[4 * j + 3]!

private theorem listWords_append : ∀ (n : Nat) (blk rest : List UInt8) (rev : List UInt32),
    blk.length = 4 * n →
    listWords n (blk ++ rest) rev = some (((List.range n).map (blockWord blk)).reverse ++ rev, rest) := by
  intro n
  induction n with
  | zero => intro blk rest rev len; cases blk with
    | nil => simp [listWords]
    | cons _ _ => simp at len
  | succ n ih =>
    intro blk rest rev len
    match blk, len with
    | a :: b :: c :: d :: blk', len =>
      simp only [List.length_cons] at len
      simp only [List.cons_append, listWords]
      rw [ih blk' rest _ (by omega), List.range_succ_eq_map]
      simp only [List.map_cons, List.map_map, List.reverse_cons, List.append_assoc, List.singleton_append]
      congr 3

private theorem inputWord_block (blk : List UInt8) (j : Nat) :
    inputWord ⟨blk.toArray⟩ 0 j = blockWord blk j := by
  simp [inputWord, blockWord, wordOf, ByteArray.get!]


/-- One block: the list compression of its words is `compress`. -/
private theorem listCompress_eq (h : ChainingState) (blk : List UInt8) :
    listCompress h ((List.range 16).map (blockWord blk)).reverse =
      .ofArray (compress h.toArray ⟨blk.toArray⟩ 0) := by
  have loadedSize : (loadWords ⟨blk.toArray⟩ 0).size = 64 := by
    rw [loadWords, fillWords_fold, overwriteFold_size, Array.size_replicate]
  have loadedPrefix : (loadWords ⟨blk.toArray⟩ 0).toList.take 16 =
      ((List.range 16).map (blockWord blk)).reverse.reverse := by
    rw [List.reverse_reverse, loadWords, fillWords_fold]
    have := fill_take (inputWord ⟨blk.toArray⟩ 0) 16 0 (Array.replicate 64 0) (by simp)
    rw [Nat.zero_add] at this
    rw [this, List.take_zero, List.nil_append, ← List.range_eq_range']
    exact List.map_congr_left fun j _ => inputWord_block blk j
  have scheduled : (extendSchedule (loadWords ⟨blk.toArray⟩ 0)).toList =
      (listSchedule 48 ((List.range 16).map (blockWord blk)).reverse).reverse := by
    have := schedule_take 48 16 _ _ (by omega) (by omega) loadedPrefix
    rw [← extendSchedule_fold] at this
    rw [← this, List.take_of_length_le]
    rw [Array.length_toList, loadWords, filledSize, Array.size_replicate]
    omega
  have scheduledSize : (extendSchedule (loadWords ⟨blk.toArray⟩ 0)).size = 64 := by
    rw [loadWords, filledSize, Array.size_replicate]
  rw [compress, rounds_eq_scalar, ChainingState.of_to,
    scalarRounds_list h _ scheduledSize 64 0 rfl, List.drop_zero, List.drop_zero, scheduled]
  rfl


private theorem size_ofList (l : List UInt8) : (⟨l.toArray⟩ : ByteArray).size = l.length := by
  simp [ByteArray.size]

private theorem foldPush_data (f : Nat → UInt8) : ∀ (xs : List Nat) (b : ByteArray),
    (xs.foldl (fun b a => b.push (f a)) b).data.toList = b.data.toList ++ xs.map f := by
  intro xs
  induction xs with
  | nil => simp
  | cons x xs ih => intro b; simp [ih, ByteArray.data_push]

private theorem listBlocks_eq : ∀ (m fuel : Nat) (h : ChainingState) (p : List UInt8),
    p.length = 64 * m → m ≤ fuel → listBlocks fuel h p = .ofArray (blocks h.toArray ⟨p.toArray⟩ m) := by
  intro m
  induction m with
  | zero =>
    intro fuel h p len _
    have empty : p = [] := List.eq_nil_of_length_eq_zero (by omega)
    subst empty
    rw [blocks_fold, List.range_zero, List.foldl_nil, ChainingState.of_to]
    cases fuel <;> rfl
  | succ m ih =>
    intro fuel h p len enough
    obtain ⟨fuel, rfl⟩ : ∃ f, fuel = f + 1 := ⟨fuel - 1, by omega⟩
    have blkLen : (p.take 64).length = 4 * 16 := by simp; omega
    have split : (⟨p.toArray⟩ : ByteArray) = ⟨(p.take 64).toArray⟩ ++ ⟨(p.drop 64).toArray⟩ := by
      simp [ByteArray.ext_iff, ByteArray.data_append]
    have words := listWords_append 16 (p.take 64) (p.drop 64) [] blkLen
    rw [List.take_append_drop, List.append_nil] at words
    rw [listBlocks, words]
    dsimp only
    rw [ih fuel _ (p.drop 64) (by simp; omega) (by omega), listCompress_eq,
      ChainingState.to_of _ (compress_size _ _ _), split, Nat.add_comm m 1,
      blocks_append _ _ _ 1 m (by rw [size_ofList]; simp; omega) (by rw [size_ofList]; simp; omega)]
    congr 2
    rw [blocks_fold]
    rfl

private theorem pad_list (msg : List UInt8) :
    (pad ⟨msg.toArray⟩).data.toList = listPad msg msg.length := by
  simp only [pad, padWithLength, size_ofList]
  simp [foldPush_data, ByteArray.data_push, listPad, lengthBytes, List.range_eq_range', List.map_const']


private theorem serialize_list (h : ChainingState) : (serialize h.toArray).data.toList = listSerialize h := by
  simp [serialize_fold, ChainingState.toArray, ByteArray.data_push, listSerialize, wordBytes]
  rfl

/-- **The list form is SHA-256**: `hashList` of a list of bytes is `hash` of the same bytes. -/
theorem hashList_eq (msg : List UInt8) : hashList msg = (hash ⟨msg.toArray⟩).map (·.data.toList) := by
  unfold hashList hash
  simp only [size_ofList]
  split
  · rfl
  · rename_i small
    simp only [Option.map_some, Option.some.injEq]
    let m := (msg.length + 9 + 63) / 64
    have padLen : (listPad msg msg.length).length = 64 * m := by
      simp only [listPad, lengthBytes, List.length_append, List.length_cons, List.length_replicate,
        List.length_map, List.length_range, m]
      omega
    have padded : pad ⟨msg.toArray⟩ = ⟨(listPad msg msg.length).toArray⟩ := by
      rw [ByteArray.ext_iff, ← pad_list]
    have initialSize : initial.size = 8 := rfl
    rw [hashBytes, padded, size_ofList, padLen, Nat.mul_div_cancel_left _ (by decide),
      initialState_eq, listBlocks_eq m _ _ _ padLen (by omega), ChainingState.to_of _ initialSize,
      ← serialize_list, ChainingState.to_of _ (blocks_size _ _ _ initialSize)]

/-! ## Digest records

A digest record lists files by SHA-256 in `sha256sum`'s format: per file, the 64 lowercase hex
digits of its digest, two spaces, its path and a line feed. The spawn audit writes the record of
the executable it audited (`ConcreteAudit.writeAuditRecord`), and package qualification reads it
back (`nix/QualifyPolicy.lean`); both use the definitions below, so the format has one source. -/

/-- Whether `s` is a digest as a record spells it: 64 lowercase hex digits. -/
def isRecordDigest (s : String) : Bool :=
  s.length == 64 && s.toList.all fun c => "0123456789abcdef".contains c

/-- The record line of `path` with hex digest `digest`. -/
def recordLine (digest path : String) : String :=
  s!"{digest}  {path}\n"

/-- The `(digest, path)` entries of a record. Every line must be terminated by a line feed and
consist of a record digest, two spaces and a nonempty path; anything else is rejected. -/
def parseRecord (record : String) : Except String (List (String × String)) := do
  let lines := record.splitOn "\n"
  unless lines.getLast? == some "" do throw "digest record does not end with a line feed"
  lines.dropLast.mapM fun line => do
    let digest := String.ofList (line.toList.take 64)
    let rest := String.ofList (line.toList.drop 64)
    unless isRecordDigest digest && rest.startsWith "  " && rest.length > 2 do
      throw s!"malformed digest record line: {line}"
    return (digest, String.ofList (rest.toList.drop 2))

end Concrete.Artifact.Sha256
