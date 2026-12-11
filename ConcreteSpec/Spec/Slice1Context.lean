import ConcreteSpec.Spec.NameTrie
import ConcreteSpec.Spec.Slice1Ownership

namespace ConcreteSpec
open Core (AList)

namespace IndexedContext

/-- Reference order: low bits first, omitting the leading one. -/
private def bits : Nat → Nat → List Bool
  | 0, _ => []
  | fuel + 1, n => (n % 2 == 1) :: bits fuel (n / 2)

private theorem bits_length (width n : Nat) : (bits width n).length = width := by
  induction width generalizing n with
  | zero => rfl
  | succ width ih => simp [bits, ih]

private theorem bits_at (width n i : Nat) :
    (bits width n)[i]? = if i < width then some (n.testBit i) else none := by
  induction width generalizing n i with
  | zero => simp [bits]
  | succ width ih =>
    cases i with
    | zero =>
      simp only [bits, List.getElem?_cons_zero, Nat.zero_lt_succ, ite_eq_left, Nat.testBit_zero]
      congr 1
    | succ i =>
      simp only [bits, List.getElem?_cons_succ, ih, Nat.testBit_div_two, Nat.succ_lt_succ_iff]

/-- The low `low` bits of `2 ^ low - 1` are set. Proved by induction, not with
`Nat.testBit_two_pow_sub_one`, whose proof uses `Classical.choice`. -/
private theorem testBit_two_pow_sub_one_of_lt : ∀ (low i : Nat), i < low → (2 ^ low - 1).testBit i = true
  | 0, _, inside => absurd inside (Nat.not_lt_zero _)
  | low + 1, i, inside => by
    have positive := Nat.two_pow_pos low
    have odd : 2 ^ (low + 1) - 1 = 2 * (2 ^ low - 1) + 1 := by rw [Nat.pow_succ]; omega
    rw [odd]
    cases i with
    | zero => rw [Nat.testBit_zero]; exact decide_eq_true (by omega)
    | succ i =>
      rw [Nat.testBit_succ, show (2 * (2 ^ low - 1) + 1) / 2 = 2 ^ low - 1 by omega]
      exact testBit_two_pow_sub_one_of_lt low i (Nat.lt_of_succ_lt_succ inside)

private theorem bits_split (low high n : Nat) :
    bits (low + high) n = bits low (n &&& ((1 <<< low) - 1)) ++ bits high (n >>> low) := by
  apply List.ext_getElem?
  intro i
  by_cases inside : i < low
  · rw [List.getElem?_append_left (by rwa [bits_length])]
    rw [bits_at, bits_at, ite_eq_left inside, ite_eq_left (by omega : i < low + high)]
    rw [Nat.testBit_and, Nat.one_shiftLeft, testBit_two_pow_sub_one_of_lt low i inside, Bool.and_true]
  · rw [List.getElem?_append_right (by simpa [bits_length] using Nat.le_of_not_gt inside)]
    rw [bits_length, bits_at, bits_at, Nat.shiftRight_eq_div_pow, Nat.testBit_div_two_pow]
    rw [show i - low + low = i by omega]
    by_cases full : i < low + high
    · rw [ite_eq_left full, ite_eq_left (by omega : i - low < high)]
    · rw [ite_eq_right full, ite_eq_right (by omega : ¬ i - low < high)]

private def zeroBitsWork : Nat → WorkM (List Bool) → WorkM (List Bool)
  | 0, acc => acc
  | width + 1, acc =>
    let next := WorkM.bind acc fun rows =>
      WorkM.bind (WorkM.charge 1) fun _ => pure (false :: rows)
    zeroBitsWork width next

private theorem zeroBitsWork_result (width : Nat) (acc : WorkM (List Bool)) :
    (zeroBitsWork width acc).result = bits width 0 ++ acc.result := by
  induction width generalizing acc with
  | zero => rfl
  | succ width ih =>
    have split : bits (width + 1) 0 = bits width 0 ++ [false] := by
      simpa [bits] using bits_split width 1 0
    simp only [zeroBitsWork, ih, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, split,
      List.append_assoc, List.singleton_append]

private theorem zeroBitsWork_cost (width : Nat) (acc : WorkM (List Bool)) :
    (zeroBitsWork width acc).cost = acc.cost + width := by
  induction width generalizing acc with
  | zero => simp [zeroBitsWork]
  | succ width ih =>
    simp only [zeroBitsWork, ih, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
    omega

/-- Each split uses a mask and a shift on a number at most one bit wider
than its part. Charge their limb work, rather than a constant per shift. -/
private def bitsWork : Nat → Nat → Nat → WorkM (List Bool) → WorkM (List Bool)
  | _, 0, _, acc => acc
  | _, 1, value, acc =>
    WorkM.bind acc fun rows =>
      WorkM.bind (WorkM.charge 32) fun _ => pure (value.testBit 0 :: rows)
  | 0, _ + 2, _, acc => acc
  | depth + 1, width + 2, value, acc =>
    if value == 0 then zeroBitsWork (width + 2) acc
    else
      let low := (width + 2) / 2
      let high := width + 2 - low
      let paid := WorkM.bind acc fun rows =>
        WorkM.bind (WorkM.charge (32 * (width + 3))) fun _ => pure rows
      let rows := bitsWork depth high (value >>> low) paid
      bitsWork depth low (Nat.land value ((1 <<< low) - 1)) rows

private theorem split_fits (width depth : Nat) (fits : width + 2 ≤ 2 ^ (depth + 1)) :
    (width + 2) / 2 ≤ 2 ^ depth ∧ width + 2 - (width + 2) / 2 ≤ 2 ^ depth := by
  rw [Nat.pow_succ] at fits
  -- One `omega` per conjunct: on the conjunction its proof uses `Classical.choice`.
  exact ⟨by omega, by omega⟩

private theorem bitsWork_result (depth width value : Nat) (acc : WorkM (List Bool))
    (fits : width ≤ 2 ^ depth) :
    (bitsWork depth width value acc).result = bits width value ++ acc.result := by
  induction depth generalizing width value acc with
  | zero =>
    cases width with
    | zero => rfl
    | succ width =>
      have zero : width = 0 := by simp at fits; omega
      subst width
      simp [bitsWork, bits, Nat.testBit_zero, WorkM.bind, Pure.pure, WorkM.pure]; congr 1
  | succ depth ih =>
    cases width with
    | zero => rfl
    | succ width =>
      cases width with
      | zero =>
        simp [bitsWork, bits, Nat.testBit_zero, WorkM.bind, Pure.pure, WorkM.pure]
        congr 1
      | succ width =>
        have ⟨lowFit, highFit⟩ := split_fits width depth fits
        let low := (width + 2) / 2
        let high := width + 2 - low
        have total : low + high = width + 2 := by dsimp [low, high]; omega
        simp only [bitsWork]
        split
        · rename_i zero
          simp only [beq_iff_eq] at zero
          subst value
          rw [zeroBitsWork_result]
        · simp only [ih _ _ _ lowFit, ih _ _ _ highFit, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
          change bits low (value &&& ((1 <<< low) - 1)) ++ (bits high (value >>> low) ++ acc.result) = _
          rw [← List.append_assoc, ← bits_split, total]

private theorem split_value_bound (low high value : Nat) (fits : value < 2 ^ (low + high + 1)) :
    value &&& ((1 <<< low) - 1) < 2 ^ low ∧ value >>> low < 2 ^ (high + 1) := by
  constructor
  · rw [Nat.one_shiftLeft, Nat.and_two_pow_sub_one_eq_mod]
    exact Nat.mod_lt _ (Nat.two_pow_pos _)
  · rw [Nat.shiftRight_eq_div_pow]
    apply Nat.div_lt_of_lt_mul
    simpa only [← Nat.pow_add, Nat.add_assoc] using fits

private theorem bitsWork_cost (depth width value : Nat) (acc : WorkM (List Bool))
    (fits : width ≤ 2 ^ depth) (valueFit : value < 2 ^ (width + 1)) :
    (bitsWork depth width value acc).cost ≤ acc.cost + 64 * width * (depth + 1) := by
  induction depth generalizing width value acc with
  | zero =>
    cases width with
    | zero => exact Nat.le_refl _
    | succ width =>
      have zero : width = 0 := by simp at fits; omega
      subst width
      simp [bitsWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  | succ depth ih =>
    cases width with
    | zero => simp [bitsWork]
    | succ width =>
      cases width with
      | zero =>
        simp [bitsWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
        omega
      | succ width =>
        simp only [bitsWork]
        split
        · rw [zeroBitsWork_cost, Nat.mul_succ]
          omega
        · have ⟨lowFit, highFit⟩ := split_fits width depth fits
          let low := (width + 2) / 2
          let high := width + 2 - low
          let paid := WorkM.bind acc fun rows =>
            WorkM.bind (WorkM.charge (32 * (width + 3))) fun _ => pure rows
          let rows := bitsWork depth high (value >>> low) paid
          have total : low + high = width + 2 := by dsimp [low, high]; omega
          have ⟨lowValue, highValue⟩ := split_value_bound low high value (total.symm ▸ valueFit)
          have highCost := ih high (value >>> low) paid highFit highValue
          have lowCost := ih low (value &&& ((1 <<< low) - 1)) rows lowFit
            (Nat.lt_trans lowValue (by simp [Nat.pow_succ]; have := Nat.two_pow_pos low; omega))
          have combined : 64 * low * (depth + 1) + 64 * high * (depth + 1) =
              64 * (width + 2) * (depth + 1) := by
            rw [← Nat.add_mul, ← Nat.mul_add, total]
          change (bitsWork depth low (value &&& ((1 <<< low) - 1)) rows).cost ≤ _
          change rows.cost ≤ acc.cost + 32 * (width + 3) + 64 * high * (depth + 1) at highCost
          change _ ≤ acc.cost + 64 * (width + 2) * ((depth + 1) + 1)
          rw [Nat.mul_succ]
          omega

private theorem bitsWork_zero_cost (depth width : Nat) (acc : WorkM (List Bool)) :
    (bitsWork depth width 0 acc).cost ≤ acc.cost + 32 * width := by
  cases depth <;> cases width with
  | zero => exact Nat.le_refl _
  | succ width =>
    cases width <;>
      simp [bitsWork, zeroBitsWork_cost, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] <;> omega

private theorem bitsWork_power_cost (depth width : Nat) (acc : WorkM (List Bool))
    (fits : width ≤ 2 ^ depth) :
    (bitsWork depth width (2 ^ width) acc).cost ≤ acc.cost + 256 * width := by
  induction depth generalizing width acc with
  | zero =>
    cases width with
    | zero => exact Nat.le_refl _
    | succ width =>
      have zero : width = 0 := by simp at fits; omega
      subst width
      simp [bitsWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  | succ depth ih =>
    cases width with
    | zero => exact Nat.le_refl _
    | succ width =>
      cases width with
      | zero =>
        simp [bitsWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
      | succ width =>
        have ⟨_, highFit⟩ := split_fits width depth fits
        let low := (width + 2) / 2
        let high := width + 2 - low
        have total : low + high = width + 2 := by dsimp [low, high]; omega
        have shifted : (2 ^ (width + 2)) >>> low = 2 ^ high := by
          rw [Nat.shiftRight_eq_div_pow, ← total, Nat.pow_add, Nat.mul_div_cancel_left _ (Nat.two_pow_pos _)]
        have masked : (2 ^ (width + 2)) &&& ((1 <<< low) - 1) = 0 := by
          rw [Nat.one_shiftLeft, Nat.and_two_pow_sub_one_eq_mod, ← total, Nat.pow_add, Nat.mul_mod_right]
        have nonzero : ((2 ^ (width + 2)) == 0) = false := by
          simp
        let paid := WorkM.bind acc fun rows =>
          WorkM.bind (WorkM.charge (32 * (width + 3))) fun _ => pure rows
        let rows := bitsWork depth high (2 ^ high) paid
        simp only [bitsWork, nonzero, Bool.false_eq_true, ↓reduceIte]
        change (bitsWork depth low ((2 ^ (width + 2)) &&& ((1 <<< low) - 1))
          (bitsWork depth high ((2 ^ (width + 2)) >>> low) paid)).cost ≤ _
        rw [shifted, masked]
        have lowCost := bitsWork_zero_cost depth low rows
        have highCost := ih high paid highFit
        change rows.cost ≤ acc.cost + 32 * (width + 3) + 256 * high at highCost
        exact Nat.le_trans lowCost (by dsimp [low, high] at *; omega)

private theorem keyDepth_fits (width : Nat) : width ≤ 2 ^ (width.log2 + 1) :=
  Nat.le_of_lt Nat.lt_log2_self

private def keySetup (width : Nat) : WorkM (List Bool) :=
  WorkM.bind (WorkM.charge (4 + width + width + width + width + 1)) fun _ => pure []

private def keyWork (x : Var) : WorkM (List Bool) :=
  let positive := x.id + 1
  let width := positive.log2
  bitsWork (width.log2 + 1) width positive (keySetup width)

def key (x : Var) : List Bool := (keyWork x).result

def keyBudget (x : Var) : Nat := (keyWork x).cost

theorem key_eq_bits (x : Var) : key x = bits (x.id + 1).log2 (x.id + 1) := by
  simp [key, keyWork, bitsWork_result _ _ _ _ (keyDepth_fits _), keySetup, WorkM.bind, Pure.pure, WorkM.pure]

theorem key_length (x : Var) : (key x).length = (x.id + 1).log2 := by
  rw [key_eq_bits, bits_length]

theorem keyBudget_work_le (x : Var) :
    keyBudget x ≤ 64 * (x.id + 1).log2 * ((x.id + 1).log2.log2 + 2) + 4 * ((x.id + 1).log2 + 1) + 1 := by
  let width := (x.id + 1).log2
  have cost := bitsWork_cost (width.log2 + 1) width (x.id + 1) (keySetup width)
    (keyDepth_fits width) Nat.lt_log2_self
  change (bitsWork (width.log2 + 1) width (x.id + 1) (keySetup width)).cost ≤ _
  change _ ≤ (4 + width + width + width + width + 1) + 64 * width * (width.log2 + 2) at cost
  change _ ≤ 64 * width * (width.log2 + 2) + 4 * (width + 1) + 1
  omega

private theorem keyBudget_power_le (width : Nat) :
    keyBudget ⟨2 ^ width - 1⟩ ≤ 260 * width + 5 := by
  have positive : 1 ≤ 2 ^ width := Nat.two_pow_pos width
  have id : 2 ^ width - 1 + 1 = 2 ^ width := by omega
  unfold keyBudget keyWork
  change (bitsWork (((2 ^ width - 1 + 1).log2).log2 + 1)
    (2 ^ width - 1 + 1).log2 (2 ^ width - 1 + 1) (keySetup (2 ^ width - 1 + 1).log2)).cost ≤ _
  rw [id, Nat.log2_two_pow]
  have cost := bitsWork_power_cost (width.log2 + 1) width (keySetup width) (keyDepth_fits width)
  change _ ≤ (4 + width + width + width + width + 1) + 256 * width at cost
  omega

private def decode : List Bool → Nat
  | [] => 1
  | bit :: rest => 2 * decode rest + if bit then 1 else 0

private theorem decode_bits (fuel n : Nat) (lo : 2 ^ fuel ≤ n) (hi : n < 2 ^ (fuel + 1)) :
    decode (bits fuel n) = n := by
  induction fuel generalizing n with
  | zero =>
    change 1 ≤ n at lo
    change n < 2 at hi
    change 1 = n
    omega
  | succ fuel ih =>
    rw [Nat.pow_succ] at lo hi
    have smaller := ih (n / 2) (by omega) (by omega)
    change 2 * decode (bits fuel (n / 2)) + (if n % 2 == 1 then 1 else 0) = n
    rw [smaller]
    simp only [beq_iff_eq]
    split <;> omega

private theorem decode_key (x : Var) : decode (key x) = x.id + 1 :=
  key_eq_bits x ▸ decode_bits _ _ (Nat.log2_self_le (by omega)) Nat.lt_log2_self

theorem key_inj {x y : Var} : key x = key y ↔ x = y := by
  constructor
  · intro same
    have ids := congrArg decode same
    rw [decode_key, decode_key] at ids
    cases x; cases y
    exact congrArg Var.mk (Nat.succ.inj ids)
  · rintro rfl
    rfl

end IndexedContext

/-- A numeric identity and its canonical trie path. The producer's equation
is erased at runtime. -/
structure PackedVar where
  private mk ::
  identity : Var
  encoded : List Bool
  canonical : encoded = IndexedContext.key identity

def IndexedContext.packVar (identity : Var) : WorkM PackedVar :=
  (keyWork identity).attach.bind fun ⟨encoded, same⟩ => pure ⟨identity, encoded, same.symm⟩

theorem PackedVar.eq_of_identity {left right : PackedVar} (same : left.identity = right.identity) :
    left = right := by
  obtain ⟨left, leftKey, rfl⟩ := left
  obtain ⟨right, rightKey, rfl⟩ := right
  cases same
  rfl

@[simp] theorem IndexedContext.packVar_identity (identity : Var) :
    (packVar identity).result.identity = identity := rfl

namespace IndexedContext

private theorem decode_pos (key : List Bool) : 0 < decode key := by
  induction key with
  | nil => decide
  | cons bit rest ih => cases bit <;> simp [decode] <;> omega

private theorem decode_injective {left right : List Bool}
    (eq : decode left = decode right) : left = right := by
  induction left generalizing right with
  | nil =>
    cases right with
    | nil => rfl
    | cons bit rest =>
      have positive := decode_pos rest
      cases bit <;> simp [decode] at eq <;> omega
  | cons bit rest ih =>
    cases right with
    | nil =>
      have positive := decode_pos rest
      cases bit <;> simp [decode] at eq <;> omega
    | cons other tail =>
      cases bit <;> cases other <;> simp only [decode, Bool.false_eq_true,
        ↓reduceIte, Nat.add_zero] at eq
      · exact congrArg (false :: ·) (ih (by omega))
      · omega
      · omega
      · exact congrArg (true :: ·) (ih (by omega))

private def incrementPath : List Bool → WorkM (List Bool)
  | [] => (WorkM.charge 1).bind fun _ => pure [false]
  | false :: rest => (WorkM.charge 1).bind fun _ => pure (true :: rest)
  | true :: rest =>
    (incrementPath rest).bind fun carried =>
      (WorkM.charge 1).bind fun _ => pure (false :: carried)

private theorem incrementPath_decodes (key : List Bool) :
    decode (incrementPath key).result = decode key + 1 := by
  induction key with
  | nil => rfl
  | cons bit rest ih =>
    cases bit <;> simp [incrementPath, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, decode, ih]
    omega

private def setBits : List Bool → Nat
  | [] => 0
  | false :: rest => setBits rest
  | true :: rest => setBits rest + 1

private theorem incrementPath_amortized (key : List Bool) :
    (incrementPath key).cost + setBits (incrementPath key).result ≤ setBits key + 2 := by
  induction key with
  | nil => decide
  | cons bit rest ih =>
    cases bit <;> simp only [incrementPath, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, setBits] <;> omega

private def nextPacked (key : PackedVar) :
    WorkM { next : PackedVar // next.identity.id = key.identity.id + 1 } :=
  (incrementPath key.encoded).attach.bind fun ⟨encoded, produced⟩ =>
    let next : Var := ⟨key.identity.id + 1⟩
    have canonical : encoded = IndexedContext.key next := by
      apply decode_injective
      rw [← produced, incrementPath_decodes, key.canonical, decode_key, decode_key]
    pure ⟨⟨next, encoded, canonical⟩, rfl⟩

private theorem nextPacked_amortized (key : PackedVar) :
    (nextPacked key).cost + setBits (nextPacked key).result.val.encoded ≤ setBits key.encoded + 2 := by
  simpa [nextPacked, WorkM.bind, WorkM.attach, Pure.pure, WorkM.pure] using
    incrementPath_amortized key.encoded

end IndexedContext

/-- Packed keys assigned in numeric order by the source producer. -/
structure PackedVars where
  private mk ::
  keys : Array PackedVar
  ordered : ∀ i (h : i < keys.size), (keys[i]'h).identity.id = i

namespace PackedVars
open IndexedContext

def empty : PackedVars := ⟨Array.emptyWithCapacity 0, fun _ h => by simp at h⟩

private def append (vars : PackedVars) (key : PackedVar)
    (next : key.identity.id = vars.keys.size) : PackedVars :=
  ⟨vars.keys.push key, fun i h => by
    rw [Array.getElem_push]
    split
    · exact vars.ordered _ _
    · have limit : i ≤ vars.keys.size := by simpa only [Array.size_push, Nat.lt_succ_iff] using h
      omega⟩

private structure BuildState where
  vars : PackedVars
  next : PackedVar
  ordered : next.identity.id = vars.keys.size

private def initial : BuildState := ⟨empty, ⟨⟨0⟩, [], rfl⟩, rfl⟩

private def buildStep {α : Type} (state : BuildState) (_row : α) (_rest : List α) :
    WorkM (Sum PackedVars BuildState) :=
  (nextPacked state.next).bind fun next =>
    (WorkM.charge 1).bind fun _ =>
      pure (.inr ⟨state.vars.append state.next state.ordered, next.val, by
        rw [next.property, state.ordered]
        simp [append]⟩)

/-- Assign one key for each emitted binding row. Carry propagation shares the
unchanged high bits of successive keys. -/
def build {α : Type} (rows : List α) : WorkM PackedVars :=
  WorkM.loop buildStep (fun state => pure state.vars) initial rows

private theorem buildFrom_budget {α : Type} (state : BuildState) (rows : List α) :
    (WorkM.loop buildStep (fun final => pure final.vars) state rows).cost ≤
      setBits state.next.encoded + 3 * rows.length := by
  induction rows generalizing state with
  | nil => simp [Pure.pure, WorkM.pure]
  | cons row rest ih =>
    have head := nextPacked_amortized state.next
    rw [WorkM.loop_cons]
    simp only [buildStep, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, List.length_cons]
    have tail := ih ⟨state.vars.append state.next state.ordered, (nextPacked state.next).result.val, by
      rw [(nextPacked state.next).result.property, state.ordered]
      simp [append]⟩
    simp only [Pure.pure, WorkM.pure] at tail
    omega

theorem build_budget {α : Type} (rows : List α) : (build rows).cost ≤ 3 * rows.length := by
  simpa [build, initial, setBits] using buildFrom_budget initial rows

private theorem buildFrom_size {α : Type} (state : BuildState) (rows : List α) :
    (WorkM.loop buildStep (fun final => pure final.vars) state rows).result.keys.size =
      state.vars.keys.size + rows.length := by
  induction rows generalizing state with
  | nil => simp [Pure.pure, WorkM.pure]
  | cons row rest ih =>
    simp only [WorkM.loop_cons, buildStep, WorkM.bind, Pure.pure, WorkM.pure]
    have tail := ih ⟨state.vars.append state.next state.ordered, (nextPacked state.next).result.val, by
      rw [(nextPacked state.next).result.property, state.ordered]
      simp [append]⟩
    simp only [Pure.pure, WorkM.pure, append, Array.size_push] at tail
    exact tail.trans (by simp [Nat.add_comm, Nat.add_left_comm])

theorem build_size {α : Type} (rows : List α) : (build rows).result.keys.size = rows.length := by
  simpa [build, initial, empty] using buildFrom_size initial rows

private def keyAt (vars : PackedVars) (id : Nat) (inside : id < vars.keys.size) : PackedVar :=
  vars.keys[id]'inside

/-- Fetch a key proved present in the producer's dense allocation prefix. -/
def get (vars : PackedVars) (x : Var) (inside : x.id < vars.keys.size) :
    WorkM { key : PackedVar // key.identity = x } :=
  (WorkM.charge 1).bind fun _ =>
    pure ⟨keyAt vars x.id inside, by cases x; exact congrArg Var.mk (vars.ordered _ inside)⟩

@[simp] theorem get_cost (vars : PackedVars) (x : Var) (inside : x.id < vars.keys.size) :
    (vars.get x inside).cost = 1 := rfl

end PackedVars

/-- The Core checker indexes numeric binding identities and retains their insertion order
separately. Updating an entry leaves that order intact. -/
structure IndexedContext where
  private mk ::
  entries : NameTrie Entry
  private bindings : List PackedVar

namespace IndexedContext

def order (ctx : IndexedContext) : List Var := ctx.bindings.map (·.identity)

def lookupPackedWithWork (ctx : IndexedContext) (key : PackedVar) : WorkM (Option Entry) :=
  NameTrie.lookupWithWork key.encoded ctx.entries

theorem lookupPackedWithWork_bound (ctx : IndexedContext) (key : PackedVar) :
    (ctx.lookupPackedWithWork key).cost ≤ key.encoded.length + 1 :=
  NameTrie.lookup_work_le key.encoded ctx.entries

def empty : IndexedContext := ⟨.empty, []⟩

def lookupWithWork (ctx : IndexedContext) (x : Var) : WorkM (Option Entry) :=
  WorkM.bind (packVar x) (lookupPackedWithWork ctx)

/-- Insert a fresh identity. The caller establishes
`(ctx.lookupPackedWithWork key).result = none` to preserve the correspondence
between the trie and the binding order. Insertion always records a binder. -/
def bindPackedWithWork (ctx : IndexedContext) (key : PackedVar) (entry : Entry) : WorkM IndexedContext :=
  WorkM.bind (NameTrie.insertWithWork entry key.encoded ctx.entries) fun entries =>
    WorkM.bind (WorkM.charge 1) fun _ => pure ⟨entries, key :: ctx.bindings⟩

def bindWithWork (ctx : IndexedContext) (x : Var) (entry : Entry) : WorkM IndexedContext :=
  WorkM.bind (packVar x) fun key => ctx.bindPackedWithWork key entry

def markPackedWithWork (ctx : IndexedContext) (key : PackedVar) (moved : Bool) (entry : Entry) :
    WorkM IndexedContext :=
  WorkM.bind (NameTrie.insertWithWork (entry.read moved) key.encoded ctx.entries) fun entries =>
    WorkM.bind (WorkM.charge 1) fun _ => pure ⟨entries, ctx.bindings⟩

def markWithWork (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) :
    WorkM IndexedContext :=
  WorkM.bind (packVar x) fun key => ctx.markPackedWithWork key moved entry

def lookup (ctx : IndexedContext) (x : Var) : Option Entry :=
  (ctx.lookupWithWork x).result

/-- Insert a fresh identity. The caller establishes `ctx.lookup x = none`
to preserve the correspondence between the trie and the binding order. -/
def bind (ctx : IndexedContext) (x : Var) (entry : Entry) : IndexedContext :=
  (ctx.bindWithWork x entry).result

def mark (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) : IndexedContext :=
  (ctx.markWithWork x moved entry).result

theorem bind_order (ctx : IndexedContext) (x : Var) (entry : Entry) :
    (ctx.bind x entry).order = x :: ctx.order := rfl

theorem mark_order (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) :
    (ctx.mark x moved entry).order = ctx.order := rfl

theorem lookup_empty (x : Var) : empty.lookup x = none := by
  change (NameTrie.lookup (key x) .empty).1 = none
  cases key x <;> rfl

theorem lookup_bind (ctx : IndexedContext) (x q : Var) (entry : Entry) :
    (ctx.bind x entry).lookup q = if q = x then some entry else ctx.lookup q := by
  change (NameTrie.lookup (key q) (NameTrie.insert entry (key x) ctx.entries).1).1 = _
  simp only [NameTrie.lookup_insert, key_inj]
  rfl

theorem lookup_mark (ctx : IndexedContext) (x q : Var) (moved : Bool) (entry : Entry) :
    (ctx.mark x moved entry).lookup q =
      if q = x then some (entry.read moved) else ctx.lookup q := by
  change (NameTrie.lookup (key q) (NameTrie.insert (entry.read moved) (key x) ctx.entries).1).1 = _
  simp only [NameTrie.lookup_insert, key_inj]
  rfl

theorem lookupWithWork_result (ctx : IndexedContext) (x : Var) :
    (ctx.lookupWithWork x).result = ctx.lookup x := rfl

theorem bindWithWork_result (ctx : IndexedContext) (x : Var) (entry : Entry) :
    (ctx.bindWithWork x entry).result = ctx.bind x entry := rfl

theorem markWithWork_result (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) :
    (ctx.markWithWork x moved entry).result = ctx.mark x moved entry := rfl

theorem lookupWithWork_bound (ctx : IndexedContext) (x : Var) :
    (ctx.lookupWithWork x).cost ≤ keyBudget x + (key x).length + 1 := by
  have probes := NameTrie.lookup_work_le (key x) ctx.entries
  change keyBudget x + (NameTrie.lookup (key x) ctx.entries).2 ≤ _
  omega

/-- Before the first binding, a novelty check charges the encoder and one empty
trie probe, even at the upper end of each identity width. -/
theorem lookup_empty_power_bound (width : Nat) :
    (empty.lookupWithWork ⟨2 ^ width - 1⟩).cost ≤ 260 * width + 6 := by
  have probe (encoded : List Bool) : (NameTrie.lookup (α := Entry) encoded .empty).2 = 1 := by
    cases encoded <;> rfl
  change keyBudget ⟨2 ^ width - 1⟩ + (NameTrie.lookup (key ⟨2 ^ width - 1⟩) .empty).2 ≤ _
  rw [probe]
  have bound := keyBudget_power_le width
  omega

theorem bindWithWork_cost (ctx : IndexedContext) (x : Var) (entry : Entry) :
    (ctx.bindWithWork x entry).cost = keyBudget x + 2 * ((key x).length + 1) + 1 := by
  change keyBudget x + ((NameTrie.insert entry (key x) ctx.entries).2 + (1 + 0)) = _
  rw [NameTrie.insert_work_eq]
  omega

theorem markWithWork_cost (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry) :
    (ctx.markWithWork x moved entry).cost = keyBudget x + 2 * ((key x).length + 1) + 1 := by
  change keyBudget x + ((NameTrie.insert (entry.read moved) (key x) ctx.entries).2 + (1 + 0)) = _
  rw [NameTrie.insert_work_eq]
  omega


/-- Charge each cached lookup and visit. The terminal reversal charges the emitted rows. -/
private def snapshotRowWork (ctx : IndexedContext) (binding : PackedVar) (acc : WorkM Ctx) : WorkM Ctx :=
  WorkM.bind acc fun reversed =>
    WorkM.bind (ctx.lookupPackedWithWork binding) fun found =>
      WorkM.bind (WorkM.charge 1) fun _ =>
        pure (match found with
          | some entry => (binding.identity, entry) :: reversed
          | none => reversed)

private def snapshotRowsWithWork (ctx : IndexedContext) :
    List PackedVar → WorkM Ctx → WorkM Ctx
  | [], acc => WorkM.bind acc WorkM.reverse
  | binding :: rest, acc => snapshotRowsWithWork ctx rest (snapshotRowWork ctx binding acc)

def snapshotWithWork (ctx : IndexedContext) : WorkM Ctx :=
  snapshotRowsWithWork ctx ctx.bindings (pure [])

/-- Recover the reference context in newest-first order for finishing checks
and discharge issuance. -/
def snapshot (ctx : IndexedContext) : Ctx := ctx.snapshotWithWork.result

theorem lookupPackedWithWork_result (ctx : IndexedContext) (binding : PackedVar) :
    (ctx.lookupPackedWithWork binding).result = ctx.lookup binding.identity := by
  change (NameTrie.lookupWithWork binding.encoded ctx.entries).result =
    (NameTrie.lookupWithWork (key binding.identity) ctx.entries).result
  rw [binding.canonical]

theorem bindPackedWithWork_result (ctx : IndexedContext) (binding : PackedVar) (entry : Entry) :
    (ctx.bindPackedWithWork binding entry).result = ctx.bind binding.identity entry := by
  have same : (packVar binding.identity).result = binding := by
    obtain ⟨identity, encoded, canonical⟩ := binding
    subst encoded
    rfl
  change _ = (ctx.bindPackedWithWork (packVar binding.identity).result entry).result
  rw [same]

theorem bindPackedWithWork_cost (ctx : IndexedContext) (key : PackedVar) (entry : Entry) :
    (ctx.bindPackedWithWork key entry).cost = 2 * (key.encoded.length + 1) + 1 := by
  change (NameTrie.insert entry key.encoded ctx.entries).2 + 1 = _
  rw [NameTrie.insert_work_eq]

theorem markPackedWithWork_result (ctx : IndexedContext) (key : PackedVar) (moved : Bool) (entry : Entry) :
    (ctx.markPackedWithWork key moved entry).result = ctx.mark key.identity moved entry := by
  unfold markPackedWithWork
  rw [key.canonical]
  rfl

theorem markPackedWithWork_cost (ctx : IndexedContext) (key : PackedVar) (moved : Bool) (entry : Entry) :
    (ctx.markPackedWithWork key moved entry).cost = 2 * (key.encoded.length + 1) + 1 := by
  change (NameTrie.insert (entry.read moved) key.encoded ctx.entries).2 + 1 = _
  rw [NameTrie.insert_work_eq]

private theorem snapshotRows_result (ctx : IndexedContext) (rows : List PackedVar) (acc : WorkM Ctx) :
    (snapshotRowsWithWork ctx rows acc).result =
      acc.result.reverse ++
        (rows.map (·.identity)).filterMap (fun x => (ctx.lookup x).map (x, ·)) := by
  induction rows generalizing acc with
  | nil => simp [snapshotRowsWithWork, WorkM.bind]
  | cons binding rest ih =>
    simp only [snapshotRowsWithWork, ih, snapshotRowWork, WorkM.bind, WorkM.charge,
      Pure.pure, WorkM.pure, lookupPackedWithWork_result, List.map_cons, List.filterMap_cons]
    cases ctx.lookup binding.identity <;> simp [List.reverse_cons, List.append_assoc]

theorem snapshot_eq (ctx : IndexedContext) :
    ctx.snapshot = ctx.order.filterMap (fun x => (ctx.lookup x).map (x, ·)) := by
  simp [snapshot, order, snapshotWithWork, snapshotRows_result, Pure.pure, WorkM.pure]

/-- Snapshot work accounts only for trie probes, visits and the reversal.
The binding producer has already paid for the encoding. -/
def snapshotBudget : List Var → Nat
  | [] => 0
  | x :: rest => (x.id + 1).log2 + 3 + snapshotBudget rest

private theorem snapshotRows_bound (ctx : IndexedContext) (rows : List PackedVar) (acc : WorkM Ctx) :
    (snapshotRowsWithWork ctx rows acc).cost ≤
      acc.cost + acc.result.length + snapshotBudget (rows.map (·.identity)) := by
  induction rows generalizing acc with
  | nil => simp [snapshotRowsWithWork, snapshotBudget, WorkM.bind]
  | cons binding rest ih =>
    have head := lookupPackedWithWork_bound ctx binding
    have width := congrArg List.length binding.canonical
    rw [key_length] at width
    simp only [snapshotRowsWithWork, List.map_cons, snapshotBudget]
    apply Nat.le_trans (ih _)
    simp only [snapshotRowWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
    cases (ctx.lookupPackedWithWork binding).result <;> simp only [List.length_cons] <;> omega

theorem snapshotWithWork_bound (ctx : IndexedContext) :
    ctx.snapshotWithWork.cost ≤ snapshotBudget ctx.order := by
  simpa [snapshotWithWork, order, Pure.pure, WorkM.pure] using snapshotRows_bound ctx ctx.bindings (pure [])

end IndexedContext
end ConcreteSpec

-- Realize the executable equations in their defining module.
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.bind.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.empty.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.lookup.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.mark.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.snapshot.eq_1
