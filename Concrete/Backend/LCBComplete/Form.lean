import LeanCompilerBackend.Verified.Canonical
import Concrete.Backend.LCBComplete.Names

/-!
# The numbered bodies the emitter produces for slice 0

`Body f` states what `LeanCompilerBackend.Verified.validateSource` needs of a numbered function:

* words only, no parameter, one definition for each value, numbered in block order: block `j` defines
  `start f j, start f j + 1, …`, its phis first;
* an instruction, and a terminator, reads literals and earlier values of its own block;
* the concatenated successor lists of the blocks are `1, 2, …`: each block but the entry has one
  incoming edge, and every edge goes forward. A phi has that one edge's value, read at the end of the
  block the edge leaves.

`reify_body`: the package's named copy of such a function is `named f`.
-/

namespace Concrete.Backend.LCBComplete

open LeanCompilerBackend LeanCompilerBackend.Verified

/-- A word literal, or a value numbered from `lo` to before `hi`. -/
def Reads (lo hi : Nat) : Source.Operand → Prop
  | .local id => lo ≤ id ∧ id < hi
  | .literal value => value.width = .word

/-- The operations of a checked or plain addition. -/
def OperationOk (lo hi : Nat) : Source.Operation → Prop
  | .binary op lhs rhs => op.isHighMultiply = false ∧ Reads lo hi lhs ∧ Reads lo hi rhs
  | .compare _ width lhs rhs => width = .word ∧ Reads lo hi lhs ∧ Reads lo hi rhs
  | _ => False

def successors : Source.Terminator → List Nat
  | .ret _ => []
  | .jump target => [target]
  | .branch _ yes no => [yes, no]

def TerminatorOk (lo hi : Nat) : Source.Terminator → Prop
  | .ret value => Reads lo hi value
  | .jump _ => True
  | .branch condition _ _ => Reads lo hi condition

/-- The number of values a block defines. -/
def size (block : Source.Block) : Nat := block.phis.size + block.instructions.size

/-- The first value of block `j`. -/
def start (blocks : List Source.Block) (j : Nat) : Nat := ((blocks.take j).map size).sum

structure BlockOk (base : Nat) (block : Source.Block) : Prop where
  phis : ∀ (k : Nat) phi, block.phis[k]? = some phi → phi.destination = base + k ∧ phi.width = .word
  instructions : ∀ (i : Nat) inst, block.instructions[i]? = some inst →
    inst.destination = base + block.phis.size + i ∧ inst.width = .word ∧
      OperationOk base (base + block.phis.size + i) inst.operation
  terminator : TerminatorOk base (base + size block) block.terminator

structure Body (f : Source.Function) : Prop where
  result : f.resultWidth = .word
  parameters : f.parameters = #[]
  widths : f.valueWidths = Array.replicate (f.blocks.toList.map size).sum .word
  nonempty : 0 < f.blocks.size
  blocks : ∀ (j : Nat) block, f.blocks[j]? = some block → BlockOk (start f.blocks.toList j) block
  incoming : ∀ (j : Nat) block, f.blocks[j]? = some block → ∀ phi ∈ block.phis, ∃ p pred value,
    f.blocks[p]? = some pred ∧ j ∈ successors pred.terminator ∧ phi.incoming = #[(p, value)] ∧
      Reads (start f.blocks.toList p) (start f.blocks.toList p + size pred) value
  forward : ∀ (j : Nat) block, f.blocks[j]? = some block → ∀ target ∈ successors block.terminator, j < target
  edges : f.blocks.toList.flatMap (successors ·.terminator) = List.range' 1 (f.blocks.size - 1)

/-! ## Numbering -/

/-- The values a block defines, in order. -/
def destinations (block : Source.Block) : List Nat :=
  block.phis.toList.map (·.destination) ++ block.instructions.toList.map (·.destination)

theorem BlockOk.destinations {base : Nat} {block : Source.Block} (ok : BlockOk base block) :
    destinations block = List.range' base (size block) := by
  apply List.ext_getElem?
  intro i
  by_cases inPhis : i < block.phis.size
  · rw [LCBComplete.destinations, List.getElem?_append_left (by simpa using inPhis),
      List.getElem?_range' (by simp only [size]; omega)]
    simp [(ok.phis i _ (Array.getElem?_eq_getElem inPhis)).1, inPhis]
  · rw [LCBComplete.destinations, List.getElem?_append_right (by simpa using inPhis)]
    simp only [List.length_map, Array.length_toList]
    by_cases inside : i - block.phis.size < block.instructions.size
    · rw [List.getElem?_range' (by simp only [size]; omega)]
      have := (ok.instructions _ _ (Array.getElem?_eq_getElem inside)).1
      simp only [List.getElem?_map, Array.getElem?_toList, Array.getElem?_eq_getElem inside,
        Option.map_some, this]
      congr 1; omega
    · rw [List.getElem?_eq_none (by simp; omega), List.getElem?_eq_none (by simp [size]; omega)]

private theorem destinations_flat : ∀ (blocks : List Source.Block) (base : Nat),
    (∀ (j : Nat) block, blocks[j]? = some block → BlockOk (base + start blocks j) block) →
      blocks.flatMap destinations = List.range' base (blocks.map size).sum
  | [], _, _ => rfl
  | block :: rest, base, ok => by
    have head := (ok 0 block rfl).destinations
    have tail := destinations_flat rest (base + size block) fun j b at' => by
      have := ok (j + 1) b at'
      simpa only [start, List.take_succ_cons, List.map_cons, List.sum_cons, Nat.add_assoc] using this
    rw [List.flatMap_cons, head, tail, List.map_cons, List.sum_cons]
    simp [start, List.range'_append_1]

/-- The blocks define every value once, in order. -/
theorem Body.destinations {f : Source.Function} (ok : Body f) :
    f.blocks.toList.flatMap destinations = List.range (f.blocks.toList.map size).sum := by
  rw [List.range_eq_range']
  exact destinations_flat _ 0 fun j block at' => by
    rw [Nat.zero_add]; exact ok.blocks j block (by simpa using at')

/-! ## The named copy -/

abbrev valueName (i : Nat) : String := numbered 'v' i
abbrev blockName (i : Nat) : String := numbered 'b' i

theorem valueName_valid (i : Nat) : validIdentifier (valueName i) = true := numbered_valid rfl (by decide) i
theorem blockName_valid (i : Nat) : validIdentifier (blockName i) = true := numbered_valid rfl (by decide) i

def nameOperand : Source.Operand → Operand
  | .local id => .temporary (valueName id)
  | .literal value => .constant value.toNat

/-- The spelling of an operation. Those outside `OperationOk` have none here. -/
def nameOperation : Source.Operation → Operation
  | .binary op lhs rhs => .binary (match op with
      | .add => .add | .sub => .sub | .mul => .mul | .andBits => .andBits | .orBits => .orBits
      | .xorBits => .xorBits | .shiftLeft => .shiftLeft | .logicalRight => .logicalRight
      | _ => .arithmeticRight) (nameOperand lhs) (nameOperand rhs)
  | .compare op width lhs rhs => .compare (match op with
      | .eq => .eq | .unsignedLT => .unsignedLT | .unsignedLE => .unsignedLE
      | .signedLT => .signedLT | .signedLE => .signedLE) width (nameOperand lhs) (nameOperand rhs)
  | .copy value | .divide _ value _ => .copy (nameOperand value)

def nameInstruction (inst : Source.Instruction) : Instruction :=
  { destination := valueName inst.destination, width := inst.width, operation := nameOperation inst.operation }

def namePhi (phi : Source.Phi) : Phi :=
  { destination := valueName phi.destination, width := phi.width
    incoming := phi.incoming.map fun (pred, value) => (blockName pred, nameOperand value) }

def nameTerminator : Source.Terminator → Terminator
  | .ret value => .ret (some (nameOperand value))
  | .jump target => .jump (blockName target)
  | .branch value yes no => .branch (nameOperand value) (blockName yes) (blockName no)

def nameBlock (i : Nat) (block : Source.Block) : Block :=
  { label := blockName i, phis := block.phis.map namePhi
    instructions := block.instructions.map fun inst => .assign (nameInstruction inst)
    terminator := nameTerminator block.terminator }

def named (f : Source.Function) : Function :=
  { name := "canonical", exported := false, resultWidth := some f.resultWidth, parameters := #[]
    blocks := f.blocks.mapIdx nameBlock }

/-! ## `shape` and `reify` -/

private theorem mapM_pure {ε α β : Type} {g : α → Except ε β} {h : α → β} {xs : Array α}
    (each : ∀ x ∈ xs, g x = .ok (h x)) : xs.mapM g = .ok (xs.map h) := by
  have list : ∀ l : List α, (∀ x ∈ l, g x = .ok (h x)) → l.mapM g = .ok (l.map h) := by
    intro l
    induction l with
    | nil => exact fun _ => rfl
    | cons x l ih =>
      intro each
      rw [List.mapM_cons, each x (.head _), ih fun y m => each y (.tail _ m)]
      rfl
  have := list xs.toList fun x m => each x (by simpa using m)
  rw [← Array.toList_mapM] at this
  cases ran : xs.mapM g with
  | error => rw [ran] at this; cases this
  | ok out =>
    rw [ran] at this
    exact congrArg _ (Array.toList_inj.mp (by simpa using Except.ok.inj this))

private theorem mapIdxM_pure {ε α β : Type} {g : Nat → α → Except ε β} {h : Nat → α → β} {xs : Array α}
    (each : ∀ i x, xs[i]? = some x → g i x = .ok (h i x)) : xs.mapIdxM g = .ok (xs.mapIdx h) := by
  have list : ∀ (l : List α) (acc : Array β), (∀ i x, l[i]? = some x → g (acc.size + i) x = .ok (h (acc.size + i) x)) →
      List.mapIdxM.go g l acc = .ok (acc.toList ++ l.mapIdx fun i => h (acc.size + i)) := by
    intro l
    induction l with
    | nil => intro acc _; simp [List.mapIdxM.go]; rfl
    | cons x l ih =>
      intro acc each
      unfold List.mapIdxM.go
      have head := each 0 x rfl
      rw [Nat.add_zero] at head
      rw [head]
      refine (ih (acc.push (h acc.size x)) fun i y at' => ?_).trans ?_
      · simpa [Nat.add_assoc, Nat.add_comm 1] using each (i + 1) y at'
      · simp [List.mapIdx_cons, Nat.add_assoc, Nat.add_comm 1]
  have := list xs.toList #[] fun i x at' => by simpa using each i x (by simpa using at')
  simp only [List.nil_append, List.size_toArray, List.length_nil, Nat.zero_add] at this
  have whole : xs.toList.mapIdxM g = _ := this
  rw [← Array.toList_mapIdxM] at whole
  cases ran : xs.mapIdxM g with
  | error => rw [ran] at whole; cases whole
  | ok out =>
    rw [ran] at whole
    exact congrArg _ (Array.toList_inj.mp (by simpa using Except.ok.inj whole))

private theorem Body.operation {f : Source.Function} (ok : Body f) {block : Source.Block}
    (inBlocks : block ∈ f.blocks) {inst : Source.Instruction} (inBlock : inst ∈ block.instructions) :
    ∃ lo hi, OperationOk lo hi inst.operation := by
  obtain ⟨j, at'⟩ := Array.mem_iff_getElem?.mp inBlocks
  obtain ⟨i, here⟩ := Array.mem_iff_getElem?.mp inBlock
  exact ⟨_, _, ((ok.blocks j block at').instructions i inst here).2.2⟩

/-- Admission's projection, which hides high multiplies, leaves the body as it is. -/
theorem shape_body {f : Source.Function} (ok : Body f) {shape : Source.Function → Except AdmissionError Source.Function}
    (same : shape = fun f => do
      let blocks ← f.blocks.mapM fun block => do
        let instructions ← block.instructions.mapM fun inst =>
          match inst.operation with
          | .binary op lhs rhs =>
            if op.isHighMultiply then
              if inst.width == .long then pure { inst with operation := .binary .andBits lhs rhs }
              else throw (.unsupportedHighMultiplyWidth op inst.width)
            else pure inst
          | .copy .. | .compare .. | .divide .. => pure inst
        pure { block with instructions }
      pure { f with blocks }) : shape f = .ok f := by
  subst same
  dsimp only
  rw [mapM_pure (h := id) fun block inBlocks => ?_]
  · simp only [Array.map_id]; rfl
  rw [mapM_pure (h := id) fun inst inBlock => ?_]
  · simp only [Array.map_id]; rfl
  obtain ⟨lo, hi, good⟩ := ok.operation inBlocks inBlock
  split
  · rename_i op lhs rhs is
    rw [is] at good
    rw [good.1]; rfl
  all_goals rfl

/-- The package's named copy of a body. -/
theorem reify_body {f : Source.Function} (ok : Body f) : reify f "canonical" false = .ok (named f) := by
  unfold reify
  rw [mapIdxM_pure (h := nameBlock) fun i block at' => ?_]
  · rw [ok.parameters]; rfl
  rw [mapM_pure (h := fun inst => .assign (nameInstruction inst)) fun inst inBlock => ?_]
  · obtain ⟨phis, instructions, terminator⟩ := block
    cases terminator <;> rfl
  obtain ⟨lo, hi, good⟩ := ok.operation (Array.mem_iff_getElem?.mpr ⟨i, at'⟩) inBlock
  obtain ⟨destination, width, operation⟩ := inst
  cases operation with
  | binary op => cases op <;> first | rfl | exact absurd good.1 (by decide)
  | compare op => cases op <;> rfl
  | copy | divide => exact good.elim

-- Equation lemmas realized here, for the modules that use them (ISS-0085).
#guard_msgs (drop info) in #print axioms Concrete.Backend.LCBComplete.nameBlock.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LCBComplete.namePhi.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LCBComplete.named.eq_1

end Concrete.Backend.LCBComplete
