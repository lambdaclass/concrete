import Concrete.Backend.LCBComplete.Function
import Concrete.Backend.LCBComplete.Reachable

/-!
# Admission returns the body it was given

`validateSource_body`: the package refuses a `Body` only for a job limit. It names the body
(`reify_body`), checks the named function (`function_accepts`, `count_named`), numbers it again and
compares: `admit_named` shows the second numbering is the first.
-/

namespace Concrete.Backend.LCBComplete

open LeanCompilerBackend LeanCompilerBackend.Verified
open scoped LeanCompilerBackend.NameIndex

/-- The run gives `a`, or stops at a job limit. -/
def Within {α : Type} (P : α → Prop) (x : Except AdmissionError α) : Prop :=
  (∃ a, x = .ok a ∧ P a) ∨ ∃ resource measured limit, x = .error (.resourceLimit resource measured limit)

namespace Within

variable {α β : Type} {P : α → Prop} {Q : β → Prop}

theorem bind {x : Except AdmissionError α} {k : α → Except AdmissionError β} (first : Within P x)
    (next : ∀ a, P a → Within Q (k a)) : Within Q (x >>= k) := by
  rcases first with ⟨a, rfl, has⟩ | ⟨r, m, l, rfl⟩
  · exact next a has
  · exact .inr ⟨r, m, l, rfl⟩

theorem known {x : Except AdmissionError α} {k : α → Except AdmissionError β} {a : α} (same : x = .ok a)
    (next : Within Q (k a)) : Within Q (x >>= k) := by
  rw [same]; exact next

theorem guard {c : Prop} [Decidable c] {e : AdmissionError} {k : Unit → Except AdmissionError β} (passes : ¬ c)
    (next : Within Q (k ())) : Within Q (if c then (throw e : Except AdmissionError Unit) >>= k else k ()) := by
  rw [ite_eq_right passes]; exact next

/-- A limit, then the rest, which knows the limit holds. -/
theorem limited {c : Prop} [Decidable c] {r m l} {k : Unit → Except AdmissionError β} (next : ¬ c → Within Q (k ())) :
    Within Q (if c then (throw (.resourceLimit r m l) : Except AdmissionError Unit) >>= k else k ()) := by
  split
  · exact .inr ⟨r, m, l, rfl⟩
  · exact next ‹_›

theorem limit {c : Prop} [Decidable c] {r m l} :
    Within (fun _ => ¬ c) (if c then .error (.resourceLimit r m l) else .ok () : Except AdmissionError Unit) := by
  split
  · exact .inr ⟨r, m, l, rfl⟩
  · exact .inl ⟨(), rfl, ‹_›⟩

end Within

/-! ## Loops -/

/-- A loop that appends one row of `out` for each row. -/
private theorem loop_push {ε α β : Type} {rows : Array α} {out : Array β} {step : α → Array β → Except ε (ForInStep (Array β))}
    (length : rows.size = out.size)
    (each : ∀ (i : Nat) x y, rows[i]? = some x → out[i]? = some y → ∀ acc, step x acc = .ok (.yield (acc.push y))) :
    forIn rows #[] step = .ok out := by
  have list : ∀ (xs : List α) (ys : List β) (acc : Array β), xs.length = ys.length →
      (∀ (i : Nat) x y, xs[i]? = some x → ys[i]? = some y → ∀ acc, step x acc = .ok (.yield (acc.push y))) →
      forIn xs acc step = .ok (acc ++ ys.toArray) := by
    intro xs
    induction xs with
    | nil => intro ys acc same _; rw [List.length_eq_zero_iff.mp same.symm]; simp; rfl
    | cons x xs ih =>
      intro ys acc same each
      cases ys with
      | nil => cases same
      | cons y ys =>
        rw [List.forIn_cons, each 0 x y rfl rfl acc]
        refine (ih ys (acc.push y) (Nat.succ.inj same) fun i a b ha hb => each (i + 1) a b ha hb).trans ?_
        congr 1
        apply Array.toList_inj.mp; simp
  rw [← Array.forIn_toList]
  simpa using list rows.toList out.toList #[] (by simpa using length) fun i x y hx hy =>
    each i x y (by simpa using hx) (by simpa using hy)

/-- A fold that only the row at `p` changes. -/
private theorem fold_one {ε α β : Type} {step : β → α → Except ε β} {new : β → β} : ∀ {rows : List α} {p : Nat} {x : α}
    {acc : β}, rows[p]? = some x → (∀ acc, step acc x = .ok (new acc)) →
      (∀ (i : Nat) z, rows[i]? = some z → i ≠ p → ∀ acc, step acc z = .ok acc) → rows.foldlM step acc = .ok (new acc)
  | x :: rows, 0, _, acc, at', here, other => by
    cases at'
    rw [List.foldlM_cons, here]
    have rest : ∀ (rows : List α) (acc : β), (∀ z ∈ rows, ∀ acc, step acc z = .ok acc) → rows.foldlM step acc = .ok acc := by
      intro rows
      induction rows with
      | nil => exact fun _ _ => rfl
      | cons z rows ih =>
        intro acc all
        rw [List.foldlM_cons, all z (.head _)]
        exact ih acc fun y m => all y (.tail _ m)
    exact rest rows _ fun z m => by
      obtain ⟨i, at'⟩ := List.mem_iff_getElem?.mp m
      exact other (i + 1) z at' (Nat.succ_ne_zero i)
  | x :: rows, p + 1, _, acc, at', here, other => by
    rw [List.foldlM_cons, other 0 x rfl (Nat.succ_ne_zero p).symm]
    exact fold_one (p := p) at' here fun i z h ne => other (i + 1) z h (by omega)

private theorem step_ok {ε α β : Type} {x : Except ε α} {k : α → Except ε β} {a : α} {out : Except ε β} (same : x = .ok a)
    (next : k a = out) : (x >>= k) = out := by
  rw [same]; exact next

private theorem map_ok {ε α β : Type} {x : Except ε α} {g : α → β} {a : α} (same : x = .ok a) : g <$> x = .ok (g a) := by
  rw [same]; rfl

/-- An optional part that gives `a`, which is also the value without it. -/
private theorem optional_ok {ε α β : Type} {c : Prop} [Decidable c] {x : Except ε α} {k : α → Except ε β} {state a : α}
    {out : Except ε β} (ran : c → x = .ok a) (skipped : ¬ c → state = a) (next : k a = out) :
    (if c then x >>= k else k state) = out := by
  split
  · rw [ran ‹_›]; exact next
  · rw [skipped ‹_›]; exact next

/-! ## Numbering the names -/

private theorem filterMap_some {α β : Type} {g : α → Option β} {h : α → β} :
    ∀ {xs : List α}, (∀ x ∈ xs, g x = some (h x)) → xs.filterMap g = xs.map h
  | [], _ => rfl
  | x :: xs, each => by
    rw [List.filterMap_cons, each x (.head _), List.map_cons, filterMap_some fun y m => each y (.tail _ m)]

/-- The number of values. -/
abbrev total (f : Source.Function) : Nat := (f.blocks.toList.map size).sum

theorem named_locals {f : Source.Function} (ok : Body f) :
    (named f).locals = ((List.range (total f)).map fun i => (valueName i, Width.word)).toArray := by
  have fold : ∀ (blocks : List Block) (acc : Array (String × Width)),
      (blocks.foldl (fun result block => result ++ block.phis.map (fun phi => (phi.destination, phi.width)) ++
        block.instructions.filterMap Statement.definition) acc).toList = acc.toList ++ blocks.flatMap fun block =>
          (block.phis.map fun phi => (phi.destination, phi.width)).toList ++
            (block.instructions.filterMap Statement.definition).toList := by
    intro blocks
    induction blocks with
    | nil => intro acc; simp
    | cons block blocks ih => intro acc; rw [List.foldl_cons, ih]; simp [List.append_assoc]
  apply Array.toList_inj.mp
  rw [Function.locals, ← Array.foldl_toList, fold, show (named f).parameters = #[] from rfl, total, ← ok.destinations,
    List.map_flatMap, List.flatMap_def, List.flatMap_def]
  simp only [Array.map_empty, List.nil_append]
  congr 1
  apply List.ext_getElem?
  intro j
  simp only [named, Array.toList_mapIdx, List.getElem?_map, List.getElem?_mapIdx, Option.map_map]
  cases at' : f.blocks.toList[j]? with
  | none => rfl
  | some block =>
    have good := ok.blocks j block (by simpa using at')
    simp only [Option.map_some, Function.comp_apply, destinations, List.map_append, List.map_map, nameBlock,
      Array.toList_map, Array.toList_filterMap, List.filterMap_map]
    congr 2
    · refine List.map_congr_left fun phi m => ?_
      obtain ⟨k, atK⟩ := Array.mem_iff_getElem?.mp (Array.mem_toList_iff.mp m)
      exact congrArg (Prod.mk _) (good.phis k phi atK).2
    · refine filterMap_some fun inst m => ?_
      obtain ⟨k, atK⟩ := Array.mem_iff_getElem?.mp (Array.mem_toList_iff.mp m)
      exact congrArg (fun w => some (valueName inst.destination, w)) (good.instructions k inst atK).2.1

private theorem value_position {f : Source.Function} (ok : Body f) {id : Nat} (inside : id < total f) :
    (NameIndex.position Prod.fst (named f).locals).get (valueName id) = some id := by
  rw [NameIndex.position_get, named_locals ok, List.findIdx?_toArray]
  refine List.findIdx?_eq_some_iff_getElem.mpr ⟨by simpa using inside, by simp, fun j before => ?_⟩
  simpa using fun same => Nat.ne_of_lt before (numbered_injective same)

private theorem block_position {f : Source.Function} {j : Nat} (inside : j < f.blocks.size) :
    (NameIndex.position Block.label (named f).blocks).get (blockName j) = some j := by
  have known : j < (named f).blocks.size := by simpa [named] using inside
  rw [NameIndex.position_get]
  refine Array.findIdx?_eq_some_iff_getElem.mpr ⟨known, by simp [named, nameBlock], fun k before => ?_⟩
  simpa [named, nameBlock] using fun same => Nat.ne_of_lt before (numbered_injective same)

theorem total_bound {f : Source.Function} {j : Nat} {block : Source.Block} (at' : f.blocks[j]? = some block) :
    start f.blocks.toList j + size block ≤ total f := by
  have list : ∀ (blocks : List Source.Block) (j : Nat), blocks[j]? = some block →
      start blocks j + size block ≤ (blocks.map size).sum := by
    intro blocks
    induction blocks with
    | nil => exact fun _ => nofun
    | cons head rest ih =>
      intro j at'
      cases j with
      | zero => cases at'; simp [start]
      | succ j =>
        have := ih j at'
        simp only [start, List.take_succ_cons, List.map_cons, List.sum_cons] at this ⊢
        omega
  exact list _ j (by simpa using at')

/-- A name lookup of the package, whose two private copies `step` is checked against by `rfl`. -/
private theorem lookup_ok {step : NameIndex.Lookup String Nat → String → Except AdmissionError Nat}
    {ids : NameIndex.Lookup String Nat} {name : String} {i : Nat} (found : ids.get name = some i)
    (message : String → String)
    (same : step = (fun ids name => do
      let some i := ids.get name | throw (.invalidInput (message name))
      pure i) := by rfl) : step ids name = .ok i := by
  subst same; dsimp only; rw [found]; rfl

/-- Admission numbers an operand as it was. `admitted` is the package's admission of `nameOperand operand`. -/
private theorem number_ok {f : Source.Function} (ok : Body f) {admitted : Except AdmissionError Source.Operand}
    {operand : Source.Operand} {lo hi : Nat} (reads : Reads lo hi operand) (inside : hi ≤ total f)
    (constant : ∀ value, operand = .literal value → admitted =
      .ok (.literal (Source.Value.constant .word value.toNat)) := by intro _ is; subst is; exact rfl)
    (temporary : ∀ id, operand = .local id → (NameIndex.position Prod.fst (named f).locals).get (valueName id) = some id →
        (named f).locals[id]? = some (valueName id, .word) → admitted = .ok operand := by
      intro id is found width
      subst is
      refine (congrArg (· >>= _) (lookup_ok found (fun name => s!"unknown temporary %{name}"))).trans ?_
      conv => lhs; whnf
      rw [width]
      rfl) :
    admitted = .ok operand := by
  cases operand with
  | «local» id =>
    have inside : id < total f := Nat.lt_of_lt_of_le reads.2 inside
    exact temporary id rfl (value_position ok inside) (by simp [named_locals ok, inside])
  | literal value =>
    rw [constant value rfl]
    cases value with
    | word bits => simp [Source.Value.constant, Source.Value.toNat]
    | long => cases reads

theorem admit_named {f : Source.Function} (ok : Body f) :
    Within (fun result => result.1 = f) (admitWithWork (named f)) := by
  rw [admitWithWork_eq_indexed, ← admitWithWork_eq_indexed_spec]
  have sizeEq : (named f).blocks.size = f.blocks.size := by simp [named]
  change Within _ (ite _ _ _)
  refine .guard (by change ¬ (!validIdentifier "canonical") = true; decide) ?_
  iterate 6 refine .guard (by first | exact Bool.false_ne_true | simp [named]) ?_
  refine .bind .limit fun _ _ => ?_
  refine .bind .limit fun _ fewBlocks => ?_
  refine .bind .limit fun _ fewDefinitions => ?_
  have inside {j block} (at' : f.blocks[j]? = some block) : j < f.blocks.size :=
    (Array.getElem?_eq_some_iff.mp at').1
  obtain ⟨work, checked⟩ := function_accepts ok (sizeEq ▸ fewBlocks) fewDefinitions
  refine .known (a := work) (by rw [checked]; rfl) ?_
  refine .guard (by
    rw [getElem!_pos _ _ (sizeEq ▸ ok.nonempty)]
    have entry : (f.blocks[0]'ok.nonempty).phis = #[] := Array.eq_empty_iff_forall_not_mem.mpr fun phi m => by
      obtain ⟨p, pred, _, atP, edge, -⟩ := ok.incoming 0 _ (Array.getElem?_eq_getElem ok.nonempty) phi m
      exact absurd (ok.target atP edge).1 (Nat.lt_irrefl 0)
    simp [named, nameBlock, entry]) ?_
  refine .guard (by
    have entry : (named f).blocks[0]!.label = blockName 0 := by
      rw [getElem!_pos _ _ (sizeEq ▸ ok.nonempty)]; simp [named, nameBlock]
    have counted := count_named ok
    rw [← entry] at counted
    simp only [← sizeEq] at counted
    exact fun differs => bne_iff_ne.mp differs counted) ?_
  refine .bind .limit fun _ _ => ?_
  refine .known (a := f.blocks) (loop_push sizeEq fun j named' block at' atJ acc => ?_) ?_
  · obtain ⟨_, same, rfl⟩ := named_block.mp at'
    cases same.symm.trans atJ
    have good := ok.blocks j block atJ
    refine optional_ok (a := block.phis) (fun _ => ?phis) (fun none => ?_) ?_
    case phis =>
      refine loop_push (by simp [nameBlock]) fun k namedPhi phi atN atK acc => ?_
      obtain rfl : namePhi phi = namedPhi := by simpa [nameBlock, atK] using atN
      obtain ⟨dest, width⟩ := good.phis k phi atK
      obtain ⟨p, pred, value, atP, -, incoming, reads⟩ := ok.incoming j block atJ phi (Array.mem_of_getElem? atK)
      refine (ite_eq_right (by exact Bool.false_ne_true)).trans ?_
      refine step_ok (a := phi.incoming) ?_ ?_
      · have entries : (namePhi phi).incoming = #[(blockName p, nameOperand value)] := by simp [namePhi, incoming]
        rw [entries, incoming]
        refine Eq.trans (Array.foldlM_toList ..).symm ?_
        refine fold_one (new := fun acc : Array (Nat × Source.Operand) => acc.push (p, value)) (p := p) (rows := (named f).blocks.toList)
          (x := nameBlock p pred) (by simpa using named_block.mpr ⟨pred, atP, rfl⟩) (fun acc => ?_)
          (fun i other at' ne acc => ?_)
        · have hit : #[(blockName p, nameOperand value)].find? (fun e => e.1 == blockName p) =
              some (blockName p, nameOperand value) := by simp
          rw [show (nameBlock p pred).label = blockName p from rfl, hit]
          refine step_ok (lookup_ok (block_position (inside atP)) fun name => s!"unknown block @{name}") ?_
          refine step_ok (a := value) ?_ rfl
          rw [show (namePhi phi).width = .word from width]
          exact number_ok ok reads (total_bound atP)
        · obtain ⟨source, -, rfl⟩ := (named_block (f := f)).mp (by simpa using at')
          have absent : #[(blockName p, nameOperand value)].find? (fun e => e.1 == blockName i) = none := by
            simpa using fun same => ne (numbered_injective same).symm
          rw [show (nameBlock i source).label = blockName i from rfl, absent]
          rfl
      · have bound : start f.blocks.toList j + k < total f := by
          have := total_bound atJ
          have := (Array.getElem?_eq_some_iff.mp atK).1
          simp only [size] at *
          omega
        exact step_ok (lookup_ok (value_position ok (dest ▸ bound)) fun name => s!"unknown temporary %{name}") rfl
    · have : (nameBlock j block).phis.isEmpty = true := by simpa using none
      exact (Array.map_eq_empty_iff.mp (Array.isEmpty_iff.mp this)).symm
    refine step_ok (a := block.instructions) ?_ ?_
    · refine loop_push (by simp [nameBlock]) fun i namedInst inst atN atI acc => ?_
      obtain rfl : .assign (nameInstruction inst) = namedInst := by simpa [nameBlock, atI] using atN
      obtain ⟨dest, width, operation⟩ := good.instructions i inst atI
      have bound : start f.blocks.toList j + block.phis.size + i < total f := by
        have := total_bound atJ
        have := (Array.getElem?_eq_some_iff.mp atI).1
        simp only [size] at *
        omega
      refine step_ok (a := inst) ?_ rfl
      refine (ite_eq_right (by exact Bool.false_ne_true)).trans ?_
      refine step_ok (lookup_ok (value_position ok (dest ▸ bound)) fun name => s!"unknown temporary %{name}") ?_
      obtain ⟨_, _, operation'⟩ := inst
      dsimp only at width operation
      subst width
      cases operation' with
      | binary op lhs rhs =>
        refine step_ok (a := op) (by cases op <;> first | rfl | exact absurd operation.1 (by decide)) ?_
        refine step_ok (a := lhs) (by exact number_ok ok operation.2.1 (Nat.le_of_lt bound)) ?_
        exact step_ok (a := rhs) (by exact number_ok ok operation.2.2 (Nat.le_of_lt bound)) rfl
      | compare op width lhs rhs =>
        obtain ⟨rfl, left, right⟩ := operation
        refine (ite_eq_right (by exact Bool.false_ne_true)).trans ?_
        refine step_ok (a := op) (by cases op <;> rfl) ?_
        refine step_ok (a := lhs) (by exact number_ok ok left (Nat.le_of_lt bound)) ?_
        exact step_ok (a := rhs) (by exact number_ok ok right (Nat.le_of_lt bound)) rfl
      | copy | divide => exact operation.elim
    have ending := good.terminator
    have edges := fun target edge => (ok.target (target := target) atJ edge).2
    obtain ⟨phis, instructions, terminator⟩ := block
    rw [ok.result]
    cases terminator with
    | ret value =>
      refine step_ok (a := .ret value) ?_ rfl
      exact map_ok (by exact number_ok ok ending (total_bound atJ))
    | jump target =>
      refine step_ok (a := .jump target) ?_ rfl
      exact map_ok (lookup_ok (block_position (edges _ (.head _))) fun name => s!"unknown block @{name}")
    | branch condition yes no =>
      refine step_ok (a := condition) (by exact number_ok ok ending (total_bound atJ)) ?_
      refine step_ok (lookup_ok (block_position (edges _ (.head _))) fun name => s!"unknown block @{name}") ?_
      exact step_ok (lookup_ok (block_position (edges _ (.tail _ (.head _)))) fun name => s!"unknown block @{name}") rfl
  · refine .inl ⟨_, rfl, ?_⟩
    have widths : (named f).locals.map (·.2) = f.valueWidths := by
      rw [named_locals ok, ok.widths]
      apply Array.toList_inj.mp
      simp [Function.comp_def, total, List.map_const']
    change ({ resultWidth := f.resultWidth, parameters := _, valueWidths := (named f).locals.map (·.2), blocks := f.blocks } : Source.Function) = f
    rw [widths]
    rw [show (named f).parameters.map (·.width) = f.parameters from (Array.map_empty ..).trans ok.parameters.symm]

/-- **The package refuses a `Body` only for a job limit.** -/
theorem validateSource_body {f : Source.Function} (ok : Body f) {error : AdmissionError}
    (refused : validateSource f = .error error) :
    ∃ resource measured limit, error = .resourceLimit resource measured limit := by
  suffices within : Within (fun _ => True) (validateSourceWithWork f) by
    unfold validateSource at refused
    rcases within with ⟨_, ran, -⟩ | ⟨r, m, l, ran⟩ <;> rw [ran] at refused <;> cases refused
    exact ⟨r, m, l, rfl⟩
  unfold validateSourceWithWork
  iterate 4 refine .limited fun _ => ?_
  have predecessors {check : Except AdmissionError PUnit} (passes : Ok check) : check = .ok PUnit.unit := passes.elim fun _ => id
  refine .known (predecessors (.array (fun block inBlocks _ => .bind (.array (fun phi inPhis _ => ?_) _) fun _ => .go _) _)) ?_
  · obtain ⟨j, at'⟩ := Array.mem_iff_getElem?.mp inBlocks
    obtain ⟨p, _, value, -, -, incoming, -⟩ := ok.incoming j block at' phi inPhis
    exact .guard (by simp [incoming]) (.go _)
  refine .known (shape_body ok rfl) ?_
  refine .known (a := named f) (by rw [reify_body ok]; rfl) ?_
  refine .bind (admit_named ok) fun result same => ?_
  exact .guard (by simp [same]) (.inl ⟨_, rfl, trivial⟩)

end Concrete.Backend.LCBComplete
