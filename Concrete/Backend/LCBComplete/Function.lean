import Concrete.Backend.LCBComplete.Dominance
import Concrete.Backend.LCBComplete.Graph
import Concrete.Backend.LCBComplete.Steps

/-!
# The package's function checks accept a named body

`function_accepts`: `LeanCompilerBackend.validateFunctionWithWork` succeeds on the named copy of a
`Body` within the first profile's size limits. Every operand is defined in the block that reads it,
so the checks never consult the dominance relation; the solver that computes it has to succeed.

The package's checkers and its definition record are private. The lemmas here take them as
parameters with the equations they need, and each use checks those by `rfl`.
-/

namespace Concrete.Backend.LCBComplete

open LeanCompilerBackend LeanCompilerBackend.Verified
open scoped LeanCompilerBackend.NameIndex

/-! ## The definition table -/

private theorem collect_ok {D : Type} {nameOf : D → String} {add : Std.TreeMap String D → D → Except String (Std.TreeMap String D)}
    (step : ∀ table entry, ¬ (!validIdentifier (nameOf entry)) = true → ¬ (table[nameOf entry]?).isSome = true →
      add table entry = Except.ok (table.insert (nameOf entry) entry)) :
    ∀ (entries : List D) (table : Std.TreeMap String D), (∀ e ∈ entries, validIdentifier (nameOf e) = true) →
      (entries.map nameOf).Nodup → (∀ e ∈ entries, table[nameOf e]? = none) →
      ∃ out : Std.TreeMap String D, entries.foldlM add table = Except.ok out ∧ (∀ e ∈ entries, out[nameOf e]? = some e) ∧
        ∀ name, name ∉ entries.map nameOf → out[name]? = table[name]?
  | [], table, _, _, _ => ⟨table, rfl, nofun, fun _ _ => rfl⟩
  | e :: entries, table, valid, distinct, fresh => by
    obtain ⟨new, rest⟩ := List.nodup_cons.mp distinct
    have other : ∀ name ∈ entries.map nameOf, (table.insert (nameOf e) e)[name]? = table[name]? := fun name m => by
      rw [Std.TreeMap.getElem?_insert]
      simp [show nameOf e ≠ name from fun same => new (same ▸ m)]
    obtain ⟨out, ran, all, keep⟩ := collect_ok step entries (table.insert (nameOf e) e)
      (fun d m => valid d (.tail _ m)) rest
      fun d m => (other _ (List.mem_map_of_mem m)).trans (fresh d (.tail _ m))
    refine ⟨out, ?_, fun d m => ?_, fun name absent => ?_⟩
    · rw [List.foldlM_cons, step table e (by simp [valid e (.head _)]) (by simp [fresh e (.head _)])]
      exact ran
    · rcases List.mem_cons.mp m with rfl | m
      · rw [keep _ new, Std.TreeMap.getElem?_insert]; simp
      · exact all d m
    · simp only [List.map_cons, List.mem_cons, not_or] at absent
      rw [keep name absent.2, Std.TreeMap.getElem?_insert]
      simp [Ne.symm absent.1]

/-- A block's definitions: its phis, then its instructions. `make` builds the package's record from a
name, a width, a block, a position and whether the value is floating. -/
private def blockRecords {D : Type} (make : String → Width → Option String → Nat → Bool → D) (j : Nat)
    (block : Source.Block) : List D :=
  block.phis.toList.map (fun phi => make (valueName phi.destination) phi.width (some (blockName j)) 0 false) ++
    block.instructions.toList.zipIdx.map fun (inst, i) =>
      make (valueName inst.destination) inst.width (some (blockName j)) (i + 1) false

private theorem blockRecords_names {D : Type} {make : String → Width → Option String → Nat → Bool → D}
    {nameOf : D → String} (nameMake : ∀ n w b p fl, nameOf (make n w b p fl) = n) (j : Nat) (block : Source.Block) :
    (blockRecords make j block).map nameOf = (destinations block).map valueName := by
  simp only [blockRecords, destinations, List.map_append, List.map_map, Function.comp_def, nameMake]
  congr 1
  have : block.instructions.toList.zipIdx.map Prod.fst = block.instructions.toList := by simp
  conv => rhs; rw [← this, List.map_map]
  rfl

/-- What the table says of every value a block defines before position `position`. -/
private def Declared {D : Type} (make : String → Width → Option String → Nat → Bool → D) (f : Source.Function)
    (get : String → Option D) : Prop :=
  ∀ (j : Nat) block, f.blocks[j]? = some block → ∀ i ≤ block.instructions.size, ∀ id,
    start f.blocks.toList j ≤ id → id < start f.blocks.toList j + block.phis.size + i →
    ∃ position, position < i + 1 ∧ get (valueName id) =
      some (make (valueName id) .word (some (blockName j)) position false)

private theorem table_ok {D : Type} {make : String → Width → Option String → Nat → Bool → D} {nameOf : D → String}
    (nameMake : ∀ n w b p fl, nameOf (make n w b p fl) = n) {f : Source.Function} (ok : Body f)
    {add : Std.TreeMap String D → D → Except String (Std.TreeMap String D)}
    (step : ∀ table entry, ¬ (!validIdentifier (nameOf entry)) = true → ¬ (table[nameOf entry]?).isSome = true →
      add table entry = Except.ok (table.insert (nameOf entry) entry)) :
    ∃ out : Std.TreeMap String D, (f.blocks.toList.mapIdx (blockRecords make)).flatten.foldlM add {} = Except.ok out ∧
      Declared make f (out[·]?) := by
  have names : ((f.blocks.toList.mapIdx (blockRecords make)).flatten).map nameOf =
      (List.range (f.blocks.toList.map size).sum).map valueName := by
    rw [← ok.destinations, List.map_flatten, List.map_flatMap, List.flatMap_def]
    congr 1
    apply List.ext_getElem?
    intro i
    simp only [List.getElem?_map, List.getElem?_mapIdx, Option.map_map]
    congr 1
    funext block
    exact blockRecords_names nameMake i block
  obtain ⟨out, ran, all, -⟩ := collect_ok step ((f.blocks.toList.mapIdx (blockRecords make)).flatten) {}
    (fun e m => by
      have := List.mem_map_of_mem (f := nameOf) m
      rw [names] at this
      obtain ⟨id, -, same⟩ := List.mem_map.mp this
      exact same ▸ valueName_valid id)
    (names ▸ List.pairwise_map.mpr (List.nodup_range.imp fun ne same => ne (numbered_injective same)))
    fun _ _ => by simp
  refine ⟨out, ran, fun j block at' i within id low high => ?_⟩
  have good := ok.blocks j block at'
  have mem : ∀ d ∈ blockRecords make j block, d ∈ (f.blocks.toList.mapIdx (blockRecords make)).flatten := fun d m =>
    List.mem_flatten.mpr ⟨_, List.mem_iff_getElem?.mpr ⟨j, by simp [List.getElem?_mapIdx, at']⟩, m⟩
  have found : ∀ position, make (valueName id) .word (some (blockName j)) position false ∈ blockRecords make j block →
      out[valueName id]? = some (make (valueName id) .word (some (blockName j)) position false) :=
    fun position m => by simpa only [nameMake] using all _ (mem _ m)
  by_cases inPhis : id - start f.blocks.toList j < block.phis.size
  · have here := Array.getElem?_eq_getElem inPhis
    obtain ⟨dest, width⟩ := good.phis _ _ here
    refine ⟨0, Nat.succ_pos _, found 0 (List.mem_append_left _ (List.mem_map.mpr ⟨_, Array.mem_toList_iff.mpr (Array.mem_of_getElem? here), ?_⟩))⟩
    rw [dest, width, Nat.add_sub_cancel' low]
  · have inside : id - start f.blocks.toList j - block.phis.size < block.instructions.size := by omega
    have here := Array.getElem?_eq_getElem inside
    obtain ⟨dest, width, -⟩ := good.instructions _ _ here
    refine ⟨id - start f.blocks.toList j - block.phis.size + 1, by omega, found _ (List.mem_append_right _
      (List.mem_map.mpr ⟨(_, _), List.mk_mem_zipIdx_iff_getElem?.mpr (Array.getElem?_toList.trans here), ?_⟩))⟩
    dsimp only
    rw [dest, width]
    congr 2; omega

/-- The package's collection loop, whose record constructors are `phiOf` and `statementOf`. -/
private theorem declarations_ok {D : Type} {make : String → Width → Option String → Nat → Bool → D} {nameOf : D → String}
    {parameterOf : Parameter → D} {phiOf : Block → Phi → D} {statementOf : Block → Statement × Nat → Option D}
    {add : Std.TreeMap String D → D → Except String (Std.TreeMap String D)}
    (step : ∀ table entry, ¬ (!validIdentifier (nameOf entry)) = true → ¬ (table[nameOf entry]?).isSome = true →
      add table entry = Except.ok (table.insert (nameOf entry) entry))
    (phiEq : ∀ block phi, phiOf block phi = make phi.destination phi.width (some block.label) 0 phi.floating)
    (statementEq : ∀ block inst i, statementOf block (.assign inst, i) =
      some (make inst.destination inst.width (some block.label) (i + 1) inst.floating))
    (nameMake : ∀ n w b p fl, nameOf (make n w b p fl) = n)
    {look : Std.TreeMap String D → String → Option D} (lookEq : ∀ table name, look table name = table[name]?)
    {f : Source.Function} (ok : Body f) :
    ∃ out, Except.map (fun table => (⟨look table⟩ : NameIndex.Lookup String D)) (((named f).parameters.map parameterOf ++ (named f).blocks.flatMap fun block =>
        block.phis.map (phiOf block) ++ block.instructions.zipIdx.filterMap (statementOf block)).foldlM add {}) = Except.ok out ∧
      Declared make f out.get := by
  have same : ((named f).parameters.map parameterOf ++ (named f).blocks.flatMap fun block =>
        block.phis.map (phiOf block) ++ block.instructions.zipIdx.filterMap (statementOf block)).toList =
      (f.blocks.toList.mapIdx (blockRecords make)).flatten := by
    simp only [named, Array.toList_append, Array.toList_map, Array.toList_flatMap, List.map_nil, List.nil_append,
      Array.toList_mapIdx, List.flatMap_def]
    congr 1
    apply List.ext_getElem?
    intro i
    simp only [List.getElem?_map, List.getElem?_mapIdx, Option.map_map]
    congr 1
    funext block
    simp only [Function.comp_def, nameBlock, Array.toList_filterMap, Array.toList_map, List.map_map, blockRecords,
      Array.toList_zipIdx, List.zipIdx_map, List.filterMap_map]
    congr 1
    · exact List.map_congr_left fun phi _ => phiEq _ _
    · rw [← List.filterMap_eq_map]
      congr 1; funext (inst, k); exact statementEq _ _ _
  rw [← Array.foldlM_toList, same]
  obtain ⟨table, ran, declared⟩ := table_ok nameMake ok step
  rw [ran]
  exact ⟨_, rfl, by simpa only [Declared, lookEq] using declared⟩

/-! ## The checks -/

/-- A guard that does not fire, then a rest that succeeds. -/
private theorem pass {α : Type} {c : Prop} [Decidable c] {e : String} {k : Unit → Except String α} {a : α}
    (passes : ¬ c) (rest : k () = .ok a) : (if c then (throw e : Except String Unit) >>= k else k ()) = .ok a :=
  (ite_eq_right passes).trans rest

/-- An operand in range passes the package's operand check at position `i + 1` of block `j`: the value
it reads is a word defined earlier in that block. `check` is that check of `nameOperand operand`. -/
private theorem read_ok {D : Type} {make : String → Width → Option String → Nat → Bool → D} {f : Source.Function}
    {definitions : NameIndex.Lookup String D} (declared : Declared make f definitions.get)
    {j i : Nat} {block : Source.Block} (at' : f.blocks[j]? = some block) (inside : i ≤ block.instructions.size)
    {check : Except String Unit} {operand : Source.Operand}
    (reads : Reads (start f.blocks.toList j) (start f.blocks.toList j + block.phis.size + i) operand)
    (constant : ∀ value, operand = .literal value → check = .ok () := by intro _ is; subst is; exact rfl)
    (temporary : ∀ id position, operand = .local id → position < i + 1 → definitions.get (valueName id) =
        some (make (valueName id) .word (some (blockName j)) position false) → check = .ok () := by
      intro id position is before found
      subst is
      conv => lhs; whnf
      rw [found]
      exact pass Bool.false_ne_true <| pass Bool.false_ne_true <|
        pass Bool.false_ne_true <| (ite_eq_left (beq_self_eq_true _)).trans <|
        ite_eq_right (Nat.not_le.mpr before)) :
    Ok check := by
  cases operand with
  | «local» id =>
    obtain ⟨position, before, found⟩ := declared j block at' i inside id reads.1 reads.2
    exact ⟨_, temporary id position rfl before found⟩
  | literal value => exact ⟨_, constant value rfl⟩

/-- A phi finds its predecessor's block by label. -/
private theorem block_lookup {f : Source.Function} {p : Nat} {pred : Source.Block} (at' : f.blocks[p]? = some pred) :
    (NameIndex.first Block.label (named f).blocks).get (blockName p) = some (nameBlock p pred) := by
  rw [NameIndex.first_get, ← Array.find?_toList]
  have here : (named f).blocks.toList[p]? = some (nameBlock p pred) := by
    simpa using named_block.mpr ⟨pred, at', rfl⟩
  obtain ⟨inside, same⟩ := List.getElem?_eq_some_iff.mp here
  refine List.find?_eq_some_iff_getElem.mpr ⟨beq_self_eq_true _, p, inside, same, fun k before => ?_⟩
  obtain ⟨source, -, eq⟩ := (named_block (f := f)).mp
    (Array.getElem?_toList.symm.trans (List.getElem?_eq_getElem (Nat.lt_trans before inside)))
  rw [eq]
  exact (congrArg (! ·) (beq_eq_false_iff_ne.mpr fun same => Nat.ne_of_lt before (numbered_injective same))).trans rfl

theorem function_accepts {f : Source.Function} (ok : Body f) (fewBlocks : ¬ f.blocks.size > 64)
    (fewDefinitions : ¬ (named f).blocks.foldl (fun n b => n + b.phis.size + b.instructions.size) 0 > 480) :
    Ok (validateFunctionWithWork (named f)) := by
  have sizeEq : (named f).blocks.size = f.blocks.size := by simp [named]
  unfold validateFunctionWithWork
  refine .map ?_
  change Ok (_ >>= _)
  refine .bind ⟨(), rfl⟩ fun _ => ?_
  refine .guard (by exact Bool.false_ne_true) ?_
  refine .bind (.array (fun block inBlocks _ => ?_) _) fun _ => ?_
  · obtain ⟨j, source, -, rfl⟩ := mem_named inBlocks
    exact ⟨_, rfl⟩
  refine .guard (by exact Bool.false_ne_true) ?_
  refine .bind ⟨(), rfl⟩ fun _ => ?_
  refine .guard (by exact Bool.false_ne_true) ?_
  refine .bind ⟨(), rfl⟩ fun _ => ?_
  refine .guard (by exact Bool.false_ne_true) ?_
  refine .guard (by change ¬ (!validGlobalName "canonical") = true; decide) ?_
  refine .guard (by exact Nat.not_lt_zero _) ?_
  refine .bind (.range (fun _ h => absurd h (Nat.not_lt_zero _)) _) fun _ => ?_
  refine .guard (by
    rw [Array.isEmpty_iff_size_eq_zero, sizeEq]; exact Nat.ne_of_gt ok.nonempty) ?_
  refine .guard (by rw [sizeEq]; exact fewBlocks) ?_
  refine .guard (by
    intro over
    refine fewDefinitions (Nat.lt_of_lt_of_eq over (congrArg (fun step => Array.foldl step 0 (named f).blocks) ?_))
    funext n b; omega) ?_
  refine .guard (by
    simp only [named_labels, List.any_eq_true, not_exists, not_and]
    intro name m
    obtain ⟨i, -, rfl⟩ := List.mem_map.mp m
    exact (congrArg (! ·) (blockName_valid i)).trans rfl ▸ Bool.false_ne_true) ?_
  refine .known (a := none) rfl ?_
  refine .yes rfl ?_
  refine .guard (by
    rw [named_labels, NameIndex.dedup_eq_eraseDups, eraseDups_of_nodup (labels_nodup f)]; simp) ?_
  have entryLabel : (named f).blocks[0]!.label = blockName 0 := by
    rw [getElem!_pos _ _ (sizeEq ▸ ok.nonempty)]; simp [named, nameBlock]
  refine .bind (.array (fun block inBlocks _ => ?_) _) fun _ => ?_
  · obtain ⟨j, source, at', rfl⟩ := mem_named inBlocks
    refine Goes.bind (.list (fun target edge _ => ?_) _) fun _ => .go _
    rw [show (nameBlock j source).terminator = nameTerminator source.terminator from rfl,
      nameTerminator_successors] at edge
    obtain ⟨t, here, rfl⟩ := List.mem_map.mp edge
    obtain ⟨positive, inside⟩ := ok.target at' here
    refine Goes.guard (by
      rw [NameIndex.members_contains, named_labels, List.contains_iff_mem.mpr (mem_labels.mpr inside)]
      exact Bool.false_ne_true) ?_
    refine Goes.guard (by
      rw [entryLabel, beq_iff_eq]
      exact fun same => Nat.ne_of_gt positive (numbered_injective same)) (.go _)
  refine .no Bool.false_ne_true ?_
  refine .bindWith (declarations_ok (fun _ _ valid fresh => (ite_eq_right valid).trans (ite_eq_right fresh))
    (fun _ _ => rfl) (fun _ _ _ => rfl) (fun _ _ _ _ _ => rfl) (fun _ _ => rfl) ok) fun definitions declared => ?_
  refine .bind (by
    rw [named_labels, sizeEq]
    have solved := oracle_succeeds (labels f) ((named f).blocks[0]!.label) (predecessorLookup (named f)).get
    rwa [show (labels f).length = f.blocks.size by simp [labels]] at solved) fun solved => ?_
  obtain ⟨members, visits⟩ := solved
  refine .bind (.pure _) fun oracle => ?_
  obtain ⟨dominates, visits⟩ := oracle
  refine .bind (.array (fun block inBlocks _ => ?_) _) fun _ => .pure _
  obtain ⟨j, source, at', rfl⟩ := mem_named inBlocks
  have good := ok.blocks j source at'
  refine Goes.optional (fun _ => .array (fun phi inPhis _ => ?phi) _) fun _ => ?_
  case phi =>
    obtain ⟨original, inBlock, rfl⟩ := Array.mem_map.mp inPhis
    obtain ⟨p, pred, value, atPred, edge, incoming, reads⟩ := ok.incoming j source at' original inBlock
    obtain ⟨k, atK⟩ := Array.mem_iff_getElem?.mp inBlock
    have incoming' : (namePhi original).incoming = #[(blockName p, nameOperand value)] := by
      simp [namePhi, incoming]
    have preds := ok.predecessors atPred edge
    rw [incoming']
    refine Goes.guard (by
      change ¬ (_ || !(List.all _ (NameIndex.members ((predecessorLookup (named f)).get (blockName j))).contains)) = true
      rw [NameIndex.dedup_eq_eraseDups]
      change ¬ (_ || (_ != ((predecessorLookup (named f)).get (blockName j)).length) || _) = true
      rw [preds]
      simp [NameIndex.members_contains, eraseDups_of_nodup]) ?_
    refine Goes.bind (.array (fun entry one _ => ?_) _) fun _ => .go _
    obtain rfl := List.mem_singleton.mp (Array.mem_toList_iff.mpr one)
    have some' : ¬ ((named f).blocks.all fun b => b.phis.isEmpty) = true := fun all => by
      have := Array.all_eq_true_iff_forall_mem.mp all _ (Array.mem_of_getElem? (named_block.mpr ⟨source, at', rfl⟩))
      have empty : source.phis = #[] := by exact Array.map_eq_empty_iff.mp (Array.isEmpty_iff.mp this)
      rw [empty] at inBlock; exact absurd inBlock (by simp)
    have lookup : ∀ {others : NameIndex.Lookup String Block}, (if ((named f).blocks.all fun b => b.phis.isEmpty) = true
        then others else NameIndex.first Block.label (named f).blocks).get (blockName p) = some (nameBlock p pred) := by
      intro others; rw [ite_eq_right some']; exact block_lookup atPred
    dsimp only
    split
    case h_2 missing => exact (missing _ lookup).elim
    rename_i found
    cases found.symm.trans lookup
    refine Goes.bind ?_ fun _ => .go _
    rw [show (namePhi original).width = .word from (good.phis k original atK).2,
      show (nameBlock p pred).instructions.size = pred.instructions.size by simp [nameBlock]]
    exact read_ok declared atPred (Nat.le_refl _) (by rw [Nat.add_assoc]; exact reads)
  have count : (nameBlock j source).instructions.size = source.instructions.size := by simp [nameBlock]
  refine Goes.bind (.range (fun i inside _ => ?inst) _) fun _ => ?_
  case inst =>
    rw [count] at inside
    obtain ⟨dest, width, operation⟩ := good.instructions i _ (Array.getElem?_eq_getElem inside)
    have here : (nameBlock j source).instructions[i]! = .assign (nameInstruction source.instructions[i]) := by
      rw [getElem!_pos _ _ (count ▸ inside)]; simp [nameBlock]
    rw [here]
    generalize source.instructions[i] = inst at width operation
    obtain ⟨_, _, operation'⟩ := inst
    dsimp only at width operation
    subst width
    refine Goes.bind ⟨_, rfl⟩ fun _ => ?_
    refine Goes.no (by exact Bool.false_ne_true) ?_
    refine Goes.bind ⟨_, rfl⟩ fun _ => ?_
    refine Goes.no (by exact Bool.false_ne_true) ?_
    refine Goes.guard (by exact Bool.false_ne_true) ?_
    cases operation' with
    | binary op lhs rhs =>
      refine Goes.bind (by exact read_ok declared at' (Nat.le_of_lt inside) operation.2.1) fun _ => ?_
      refine Goes.bind ?_ fun _ => .go _
      cases op <;> exact read_ok declared at' (Nat.le_of_lt inside) operation.2.2
    | compare op width lhs rhs =>
      obtain ⟨rfl, left, right⟩ := operation
      refine Goes.bind (by exact read_ok declared at' (Nat.le_of_lt inside) left) fun _ => ?_
      refine Goes.bind (by exact read_ok declared at' (Nat.le_of_lt inside) right) fun _ => .go _
    | copy | divide => exact operation.elim
  have ending := good.terminator
  obtain ⟨phis, instructions, terminator⟩ := source
  rw [count]
  cases terminator with
  | ret value =>
    rw [show (named f).resultWidth = some .word from congrArg some ok.result]
    change Goes (_ >>= _)
    exact Goes.bind (by exact read_ok declared at' (Nat.le_refl _) (by rw [Nat.add_assoc]; exact ending)) fun _ => .go _
  | jump => exact .go _
  | branch condition yes no =>
    change Goes (_ >>= _)
    exact Goes.bind (by exact read_ok declared at' (Nat.le_refl _) (by rw [Nat.add_assoc]; exact ending)) fun _ => .go _

end Concrete.Backend.LCBComplete
