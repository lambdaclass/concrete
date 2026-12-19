import Concrete.ExceptLemmas
import Concrete.Backend.LCBJob
import LeanCompilerBackend.Verified.Job

/-!
# What an LCB job refusal says

The job validator of the pinned package refuses a job whose function body is too large for its first
profile with `AdmissionError.resourceLimit resource measured limit`. `validateJob_limit`: such a
refusal states a size of that job's own body (`BodySize`), and the size is above the stated limit.
So a validator that refused below its limit, or reported a size the body does not have, would not
satisfy it. `validateJob_first`: the size is the first of the body's `sizes` above its limit
(`firstAbove`), the order in which the validator checks them, so a validator that reported a later size
above its limit would not satisfy it either.

`bodyJob_refusal`: of the body job the compiler builds (`LCBJob.lcbFunctionJob`), the validator accepts
the header, the plans and the debug record, so it refuses one only where body admission
(`validateSource`) refuses the body.
-/

namespace Concrete.Backend.LCBLimits

open LeanCompilerBackend.Verified Concrete.ExceptLemmas

/-- The phi and instruction counts of each block. -/
private def counts (f : Source.Function) : List (Nat × Nat) :=
  f.blocks.toList.map fun block => (block.phis.size, block.instructions.size)

/-- The definitions of a function's blocks: their phis and instructions. -/
def definitions (f : Source.Function) : Nat :=
  f.blocks.foldl (fun n block => n + block.phis.size + block.instructions.size) 0

/-- The largest phi count of one block. -/
def maxPhis (f : Source.Function) : Nat :=
  f.blocks.foldl (fun n block => max n block.phis.size) 0

/-- The stack frame: eight bytes for each parameter and definition and for each staged phi, rounded up
to the stack alignment. -/
def frameBytes (f : Source.Function) : Nat :=
  ((8 * (f.parameters.size + definitions f + maxPhis f) + 15) / 16) * 16

/-- The sizes of a function body that the job validator limits: the resource's name, the body's
size and the limit. -/
inductive BodySize (f : Source.Function) : String → Nat → Nat → Prop
  | parameters : BodySize f "parameters" f.parameters.size 8
  | blocks : BodySize f "blocks" f.blocks.size 64
  | values : BodySize f "values" f.valueWidths.size 488
  | definitions : BodySize f "definitions" (definitions f) 480
  | phiPredecessors {block : Source.Block} {phi : Source.Phi} : block ∈ f.blocks → phi ∈ block.phis →
      BodySize f "phi predecessors" phi.incoming.size 64
  | frameBytes : BodySize f "frame bytes" (frameBytes f) 4080

/-- Every size of `BodySize`, as a list: the resource's name, the body's size and the limit
(`mem_sizes`), in the order the job validator checks them (`validateJob_first`). -/
def sizes (f : Source.Function) : List (String × Nat × Nat) :=
  [("parameters", f.parameters.size, 8), ("blocks", f.blocks.size, 64),
    ("values", f.valueWidths.size, 488), ("definitions", definitions f, 480)] ++
  (f.blocks.toList.flatMap fun block => block.phis.toList.map fun phi =>
    ("phi predecessors", phi.incoming.size, 64)) ++
  [("frame bytes", frameBytes f, 4080)]

/-- `sizes` lists exactly the sizes `BodySize` relates. -/
theorem mem_sizes {f : Source.Function} {resource : String} {measured limit : Nat} :
    (resource, measured, limit) ∈ sizes f ↔ BodySize f resource measured limit := by
  constructor
  · intro member
    simp only [sizes, List.mem_append, List.mem_cons, List.mem_flatMap, List.mem_map,
      Array.mem_toList_iff, Prod.mk.injEq, List.not_mem_nil, or_false] at member
    rcases member with ((⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩) |
      ⟨block, inBlocks, phi, inPhis, rfl, rfl, rfl⟩) | ⟨rfl, rfl, rfl⟩
    · exact .parameters
    · exact .blocks
    · exact .values
    · exact .definitions
    · exact .phiPredecessors inBlocks inPhis
    · exact .frameBytes
  · intro size
    cases size with
    | parameters | blocks | values | definitions | frameBytes => simp [sizes]
    | phiPredecessors inBlocks inPhis =>
      simp only [sizes, List.mem_append, List.mem_flatMap, List.mem_map, Array.mem_toList_iff]
      exact .inl (.inr ⟨_, inBlocks, _, inPhis, rfl⟩)

/-- The first of `sizes` above its limit. The job validator checks the sizes of a body in the order of
`sizes` (`LCBLimits.sizes`), so this is the size it refuses a body for (`validateJob_first`). -/
def firstAbove (sizes : List (String × Nat × Nat)) : Option (String × Nat × Nat) :=
  sizes.find? fun (_, measured, limit) => limit < measured

/-- The error that reports a size limit, in admission and in the job validator around it. -/
private class LimitError (ε : Type) where
  limitError : String → Nat → Nat → ε

private instance : LimitError AdmissionError := ⟨.resourceLimit⟩
private instance : LimitError CompileError := ⟨fun r m l => .admission (.resourceLimit r m l)⟩

/-- Every job-limit refusal of `x` satisfies `P`. -/
private def Measures {ε α : Type} [LimitError ε] (P : String → Nat → Nat → Prop) (x : Except ε α) : Prop :=
  ∀ resource measured limit, x = .error (LimitError.limitError resource measured limit) → P resource measured limit

/-- A size of `f`'s body above its limit. -/
private def Above (f : Source.Function) (resource : String) (measured limit : Nat) : Prop :=
  BodySize f resource measured limit ∧ limit < measured

private theorem Measures.ok {P : String → Nat → Nat → Prop} {ε α : Type} [LimitError ε] {a : α} : Measures P (.ok a : Except ε α) := fun _ _ _ => nofun

private theorem Measures.other {P : String → Nat → Nat → Prop} {ε α : Type} [LimitError ε] {e : ε}
    (other : ∀ r m l, e ≠ LimitError.limitError r m l) : Measures P (.error e : Except ε α) :=
  fun _ _ _ same => absurd (Except.error.inj same) (other _ _ _)

private theorem Measures.bind {P : String → Nat → Nat → Prop} {ε α β : Type} [LimitError ε] {x : Except ε α}
    {k : α → Except ε β} (first : Measures P x) (next : ∀ a, x = .ok a → Measures P (k a)) :
    Measures P (x >>= k) := by
  cases x with
  | error e => exact fun _ _ _ same => first _ _ _ (by cases same; rfl)
  | ok a => exact next a rfl

private theorem Measures.map {P : String → Nat → Nat → Prop} {ε α β : Type} [LimitError ε] {x : Except ε α} {g : α → β}
    (first : Measures P x) : Measures P (g <$> x) := by
  cases x with
  | error e => exact fun _ _ _ same => first _ _ _ (by cases same; rfl)
  | ok a => exact fun _ _ _ => nofun

private theorem Measures.relabeled {P : String → Nat → Nat → Prop} {α ε ε' : Type} [LimitError ε'] {x : Except ε α} {g : ε → ε'}
    (other : ∀ e r m l, g e ≠ LimitError.limitError r m l) : Measures P (x.mapError g) := by
  cases x with
  | error e => exact .other (other e)
  | ok a => exact .ok

/-- A guard that refuses, then the rest. -/
private theorem Measures.guard {P : String → Nat → Nat → Prop} {ε β : Type} [LimitError ε] {c : Prop} [Decidable c] {e : ε}
    {k : Unit → Except ε β} (refuses : c → Measures P (.error e : Except ε β))
    (next : ¬ c → Measures P (k ())) :
    Measures P (if c then (throw e : Except ε Unit) >>= k else k ()) := by
  split
  · rename_i h; exact refuses h
  · rename_i h; exact next h

private theorem Measures.limited {f : Source.Function} {r : String} {m l : Nat} (size : BodySize f r m l) :
    m > l → ∀ {β : Type}, Measures (Above f) (.error (.resourceLimit r m l) : Except AdmissionError β) :=
  fun over _ _ _ _ same => by cases same; exact ⟨size, over⟩

private theorem Measures.loop {P : String → Nat → Nat → Prop} {ε α β : Type} [LimitError ε] {step : α → β → Except ε (ForInStep β)} :
    ∀ {rows : List α} {start : β}, (∀ a ∈ rows, ∀ b, Measures P (step a b)) → Measures P (forIn rows start step)
  | [], _, _ => .ok
  | a :: rows, start, body => by
    rw [List.forIn_cons]
    refine .bind (body a (by simp) _) fun next _ => ?_
    cases next with
    | done _ => exact .ok
    | yield _ => exact .loop fun a member => body a (by simp [member])

private theorem Measures.arrayLoop {P : String → Nat → Nat → Prop} {ε α β : Type} [LimitError ε] {rows : Array α} {start : β}
    {step : α → β → Except ε (ForInStep β)}
    (body : ∀ a ∈ rows, ∀ b, Measures P (step a b)) : Measures P (forIn rows start step) := by
  rw [← Array.forIn_toList]
  exact .loop fun a member => body a (by simpa using member)

private theorem Measures.fold {P : String → Nat → Nat → Prop} {ε α β : Type} [LimitError ε] {step : β → α → Except ε β}
    (body : ∀ b a, Measures P (step b a)) : ∀ {rows : List α} {start : β}, Measures P (rows.foldlM step start)
  | [], _ => .ok
  | a :: rows, start => by
    rw [List.foldlM_cons]
    exact .bind (body _ _) fun _ _ => .fold body

private theorem Measures.mapM {P : String → Nat → Nat → Prop} {ε α β : Type} [LimitError ε] {step : α → Except ε β}
    (body : ∀ a, Measures P (step a)) {rows : Array α} : Measures P (rows.mapM step) := by
  have list : ∀ rows : List α, Measures P (rows.mapM step) := by
    intro rows
    induction rows with
    | nil => exact .ok
    | cons a rows ih =>
      rw [List.mapM_cons]
      exact .bind (body a) fun _ _ => .bind ih fun _ _ => .ok
  intro r m l ran
  exact list rows.toList r m l (by rw [← Array.toList_mapM, ran]; rfl)

/-- A name lookup refuses an unknown name, not a size. The package's two lookups are private, so each
use infers `step` and checks by `rfl` that it is the lookup written here. -/
private theorem Measures.lookup {P : String → Nat → Nat → Prop}
    {step : LeanCompilerBackend.NameIndex.Lookup String Nat → String → Except AdmissionError Nat}
    {ids : LeanCompilerBackend.NameIndex.Lookup String Nat} {name : String} (message : String → String)
    (same : step = fun ids name => do
      let some i := ids.get name | throw (.invalidInput (message name))
      pure i) :
    Measures P (step ids name) := by
  subst same
  dsimp only
  cases ids.get name with
  | none => exact .other (by nofun)
  | some => exact .ok

/-- Admission of one operand: it is refused by kind, or for an unknown name or a wrong width. The
package's admission function `step` is private, so each use infers it and checks these four cases. -/
private theorem Measures.operand {P : String → Nat → Nat → Prop} {α : Type}
    {step : LeanCompilerBackend.Operand → Except AdmissionError α} (value : LeanCompilerBackend.Operand)
    (constant : ∀ v, Measures P (step (.constant v)) := by exact fun _ => .ok)
    (symbol : ∀ v, Measures P (step (.symbol v)) := by exact fun _ => .other (by nofun))
    (threadSymbol : ∀ v, Measures P (step (.threadSymbol v)) := by exact fun _ => .other (by nofun))
    (temporary : ∀ v, Measures P (step (.temporary v)) := by
      refine fun _ => .bind ?_ fun _ _ => ?_
      · exact .lookup (fun name => s!"unknown temporary %{name}") rfl
      · generalize (_ : Array (String × LeanCompilerBackend.Width))[(_ : Nat)]? = found
        cases found with
        | none => exact .other (by nofun)
        | some => exact .guard (fun _ => .other (by nofun)) fun _ => .ok) :
    Measures P (step value) := by
  cases value with
  | constant v => exact constant v
  | symbol v => exact symbol v
  | threadSymbol v => exact threadSymbol v
  | temporary v => exact temporary v

-- The package's private helpers are named here only by unification.
/-- The admission step on a named function whose sizes are `f`'s. -/
private theorem admit_measures {f : Source.Function} {named : LeanCompilerBackend.Function}
    (parameters : named.parameters.size = f.parameters.size) (blocks : named.blocks.size = f.blocks.size)
    (defined : named.blocks.foldl (fun n b => n + b.phis.size + b.instructions.size) 0 = definitions f)
    (frame : ((8 * (named.locals.size + named.blocks.foldl (fun n b => max n b.phis.size) 0) + 15) / 16) * 16 =
      frameBytes f) : Measures (Above f) (admitWithWork named) := by
  have size (r m m' l) (same : m = m') (body : BodySize f r m' l) :
      Measures (Above f) (if m > l then .error (.resourceLimit r m l) else .ok () : Except AdmissionError Unit) := by
    subst same
    split
    · exact .limited body ‹_›
    · exact .ok
  unfold admitWithWork
  change Measures (Above f) (ite _ _ _)
  iterate 7
    refine .guard (fun _ => .other (by nofun)) fun _ => ?_
    try dsimp only
  refine .bind (size _ _ _ _ parameters .parameters) fun _ _ => ?_
  refine .bind (size _ _ _ _ blocks .blocks) fun _ _ => ?_
  refine .bind (size _ _ _ _ defined .definitions) fun _ _ => ?_
  split
  case h_2 => exact .other (by nofun)
  refine .bind (.relabeled (by nofun)) fun _ _ => ?_
  refine .guard (fun _ => .other (by nofun)) fun _ => ?_
  refine .guard (fun _ => .other (by nofun)) fun _ => ?_
  refine .bind (size _ _ _ _ frame .frameBytes) fun _ _ => ?_
  refine .bind (.arrayLoop fun block _ _ => ?_) fun _ _ => .ok
  split
  refine .bind (.arrayLoop fun phi _ _ => ?phi) fun _ _ => ?_
  case phi =>
    refine .guard (fun _ => .other (by nofun)) fun _ => ?_
    refine .bind (.fold fun _ entry => ?_) fun _ _ => ?_
    · refine .bind ?_ fun _ _ => ?_
      · exact .lookup (fun name => s!"unknown block @{name}") rfl
      obtain ⟨_, value⟩ := entry
      refine .bind ?_ fun _ _ => .ok
      exact .operand value
    refine .bind ?_ fun _ _ => .ok
    · exact .lookup (fun name => s!"unknown temporary %{name}") rfl
  all_goals
    refine .bind (.arrayLoop fun statement _ _ => ?_) fun _ _ => ?_
    · cases statement with
      | assign inst =>
        refine .bind ?_ fun _ _ => .ok
        obtain ⟨_, _, operation, _, _⟩ := inst
        refine .guard (fun _ => .other (by nofun)) fun _ => ?_
        refine .bind ?_ fun _ _ => ?_
        · exact .lookup (fun name => s!"unknown temporary %{name}") rfl
        cases operation with
        | copy value => exact .bind (.map (.operand value)) fun _ _ => .ok
        | binary op lhs rhs =>
          refine .bind (by cases op <;> exact .ok) fun _ _ => ?_
          refine .bind (.operand lhs) fun _ _ => ?_
          exact .bind (.operand rhs) fun _ _ => .bind .ok fun _ _ => .ok
        | compare op _ lhs rhs =>
          refine .guard (fun _ => .other (by nofun)) fun _ => ?_
          refine .bind (by cases op <;> first | exact .ok | exact .other (by nofun)) fun _ _ => ?_
          refine .bind (.operand lhs) fun _ _ => ?_
          exact .bind (.operand rhs) fun _ _ => .bind .ok fun _ _ => .ok
        | divide op lhs rhs =>
          refine .bind (.operand lhs) fun _ _ => ?_
          exact .bind (.operand rhs) fun _ _ => .bind .ok fun _ _ => .ok
        | _ => exact .other (by nofun)
      | _ => exact .other (by nofun)
    · split
      · rename_i value _
        exact .bind (.map (.operand value)) fun _ _ => .ok
      · exact .other (by nofun)
      · refine .bind (.map ?_) fun _ _ => .ok
        · exact .lookup (fun name => s!"unknown block @{name}") rfl
      · rename_i condition _ _ _
        refine .bind (.operand condition) fun _ _ => ?_
        refine .bind ?_ fun _ _ => .bind ?_ fun _ _ => .ok
        · exact .lookup (fun name => s!"unknown block @{name}") rfl
        · exact .lookup (fun name => s!"unknown block @{name}") rfl
      · exact .other (by nofun)

/-! ## The named copy the package admits has the body's sizes -/

private theorem mapM_map {ε α β γ : Type} {step : α → Except ε β} {g : β → γ} {h : α → γ}
    (same : ∀ {a b}, step a = .ok b → g b = h a) :
    ∀ {rows : List α} {out : List β}, rows.mapM step = .ok out → out.map g = rows.map h
  | [], _, ran => by cases ran; rfl
  | a :: rows, out, ran => by
    rw [List.mapM_cons] at ran
    cases first : step a with
    | error => rw [first] at ran; cases ran
    | ok b =>
      rw [first] at ran
      cases rest : rows.mapM step with
      | error => rw [rest] at ran; cases ran
      | ok bs =>
        rw [rest] at ran
        cases ran
        simp [same first, mapM_map same rest]

private theorem arrayMapM_map {ε α β γ : Type} {step : α → Except ε β} {g : β → γ} {h : α → γ}
    (same : ∀ {a b}, step a = .ok b → g b = h a) {rows : Array α} {out : Array β}
    (ran : rows.mapM step = .ok out) : out.toList.map g = rows.toList.map h :=
  mapM_map same (by rw [← Array.toList_mapM, ran]; rfl)

private theorem arrayMapM_size {ε α β : Type} {step : α → Except ε β} {rows : Array α} {out : Array β}
    (ran : rows.mapM step = .ok out) : out.size = rows.size := by
  simpa using congrArg List.length (arrayMapM_map (g := fun _ => ()) (h := fun _ => ()) (fun _ => rfl) ran)

private theorem mapIdxM_go_map {ε α β γ : Type} {step : Nat → α → Except ε β} {g : β → γ} {h : α → γ}
    (same : ∀ i a {b}, step i a = .ok b → g b = h a) :
    ∀ {rows : List α} {acc : Array β} {out : List β}, List.mapIdxM.go step rows acc = .ok out →
      out.map g = acc.toList.map g ++ rows.map h
  | [], acc, _, ran => by cases ran; simp
  | a :: rows, acc, out, ran => by
    unfold List.mapIdxM.go at ran
    cases first : step acc.size a with
    | error => rw [first] at ran; cases ran
    | ok b =>
      rw [first] at ran
      rw [mapIdxM_go_map (step := step) same (show List.mapIdxM.go step rows (acc.push b) = .ok out from ran)]
      simp [same _ _ first]

private theorem arrayMapIdxM_map {ε α β γ : Type} {step : Nat → α → Except ε β} {g : β → γ} {h : α → γ}
    (same : ∀ i a {b}, step i a = .ok b → g b = h a) {rows : Array α} {out : Array β}
    (ran : rows.mapIdxM step = .ok out) : out.toList.map g = rows.toList.map h := by
  have list : rows.toList.mapIdxM step = .ok out.toList := by rw [← Array.toList_mapIdxM, ran]; rfl
  simpa using mapIdxM_go_map (step := step) (acc := #[]) same list

/-- What admission measures of one named block: its phis, its instructions and the values these define. -/
private def blockSizes (block : LeanCompilerBackend.Block) : Nat × Nat × Nat :=
  (block.phis.size, block.instructions.size, (block.instructions.filterMap (·.definition)).size)

/-- A named copy of `f` has the sizes admission measures of `f`. -/
private theorem reify_sizes {f : Source.Function} {name : String} {exported : Bool}
    {named : LeanCompilerBackend.Function} (ran : reify f name exported = .ok named) :
    named.parameters.size = f.parameters.size ∧
      named.blocks.toList.map blockSizes = (counts f).map fun size => (size.1, size.2, size.2) := by
  unfold reify at ran
  obtain ⟨blocks, named', done⟩ := bind_eq_ok.mp ran
  cases done
  refine ⟨by simp, ?_⟩
  rw [counts, List.map_map]
  refine arrayMapIdxM_map (fun i block out ran => ?_) named'
  obtain ⟨instructions, renamed, done⟩ := bind_eq_ok.mp ran
  cases done
  have assigned := arrayMapM_map (g := fun statement => statement.definition.isSome) (h := fun _ => true)
    (fun {inst _} ran => by
      obtain ⟨_, _, done⟩ := bind_eq_ok.mp ran
      cases done; rfl) renamed
  have every : ∀ statement ∈ instructions.toList, statement.definition.isSome = true := by
    intro statement member
    have := List.mem_map_of_mem (f := fun statement => statement.definition.isSome) member
    rw [assigned] at this
    obtain ⟨_, _, same⟩ := List.mem_map.mp this
    exact same.symm
  have size := arrayMapM_size renamed
  have defined : (instructions.filterMap (·.definition)).size = instructions.size := by
    rw [← Array.length_toList, Array.toList_filterMap, ← Array.length_toList]
    generalize instructions.toList = statements at every
    induction statements with
    | nil => rfl
    | cons statement statements ih =>
      obtain ⟨_, same⟩ := Option.isSome_iff_exists.mp (every statement (by simp))
      simp [same, ih fun s m => every s (by simp [m])]
  dsimp only [blockSizes, Function.comp]
  rw [defined, size, Array.size_map]

/-- Admission's measurements of a named function follow from its block sizes. -/
private theorem measured_of_sizes {f : Source.Function} {named : LeanCompilerBackend.Function}
    (parameters : named.parameters.size = f.parameters.size)
    (sizes : named.blocks.toList.map blockSizes = (counts f).map fun size => (size.1, size.2, size.2)) :
    named.blocks.size = f.blocks.size ∧
      named.blocks.foldl (fun n b => n + b.phis.size + b.instructions.size) 0 = definitions f ∧
      ((8 * (named.locals.size + named.blocks.foldl (fun n b => max n b.phis.size) 0) + 15) / 16) * 16 =
        frameBytes f := by
  have total : ∀ (rows : List LeanCompilerBackend.Block) (start : Nat),
      rows.foldl (fun n b => n + b.phis.size + b.instructions.size) start =
        (rows.map blockSizes).foldl (fun n s => n + s.1 + s.2.1) start := by
    intro rows start; rw [List.foldl_map]; rfl
  have most : ∀ (rows : List LeanCompilerBackend.Block) (start : Nat),
      rows.foldl (fun n b => max n b.phis.size) start =
        (rows.map blockSizes).foldl (fun n s => max n s.1) start := by
    intro rows start; rw [List.foldl_map]; rfl
  have values : ∀ (rows : List LeanCompilerBackend.Block) (start : Array (String × LeanCompilerBackend.Width)),
      (rows.foldl (fun result block => result ++ block.phis.map (fun phi => (phi.destination, phi.width)) ++
        block.instructions.filterMap LeanCompilerBackend.Statement.definition) start).size =
        (rows.map blockSizes).foldl (fun n s => n + s.1 + s.2.2) start.size := by
    intro rows
    induction rows with
    | nil => intro _; rfl
    | cons block rows ih => intro start; rw [List.foldl_cons, ih]; simp only [Array.size_append, Array.size_map, List.map_cons, List.foldl_cons]; rfl
  have shifted : ∀ (rows : List (Nat × Nat)) (start : Nat),
      rows.foldl (fun n s => n + s.1 + s.2) start = start + rows.foldl (fun n s => n + s.1 + s.2) 0 := by
    intro rows
    induction rows with
    | nil => intro _; rfl
    | cons s rows ih => intro start; rw [List.foldl_cons, List.foldl_cons, ih, ih (0 + _ + _)]; omega
  have defined : (counts f).foldl (fun n s => n + s.1 + s.2) 0 = definitions f := by
    rw [counts, List.foldl_map, definitions, ← Array.foldl_toList]
  have phis : (counts f).foldl (fun n s => max n s.1) 0 = maxPhis f := by
    rw [counts, List.foldl_map, maxPhis, ← Array.foldl_toList]
  refine ⟨by simpa [counts] using congrArg List.length sizes, ?_, ?_⟩
  · rw [← Array.foldl_toList, total, sizes, List.foldl_map, defined]
  · rw [LeanCompilerBackend.Function.locals, ← Array.foldl_toList, ← Array.foldl_toList, values, most, sizes,
      List.foldl_map, List.foldl_map, phis, shifted, defined, Array.size_map, parameters]
    rfl

/-- A job-limit refusal of a function body states one of its sizes, above the limit. -/
private theorem validateSource_limit (f : Source.Function) : Measures (Above f) (validateSourceWithWork f) := by
  unfold validateSourceWithWork
  refine .guard (fun over => .limited .parameters over) fun _ => ?_
  refine .guard (fun over => .limited .blocks over) fun _ => ?_
  refine .guard (fun over => .limited .values over) fun _ => ?_
  refine .guard (fun over => .limited .definitions over) fun _ => ?_
  refine .bind (.arrayLoop fun block inBlocks _ => .bind (.arrayLoop fun phi inPhis _ =>
    .guard (fun over => .limited (.phiPredecessors inBlocks inPhis) over) fun _ => .ok) fun _ _ => .ok) fun _ _ => ?_
  refine .bind ?_ fun projected shaped => ?_
  · change Measures (Above f) (f.blocks.mapM _ >>= _)
    refine .bind (.mapM fun block => .bind (.mapM fun inst => ?_) fun _ _ => .ok) fun _ _ => .ok
    split
    · split
      · split
        · exact .ok
        · exact .other (by nofun)
      · exact .ok
    all_goals exact .ok
  have shaped' : (f.blocks.mapM _ >>= _) = Except.ok projected := shaped
  obtain ⟨blocks, mapped, done⟩ := bind_eq_ok.mp shaped'
  have same : counts projected = counts f := by
    cases done
    refine arrayMapM_map (fun {block out} ran => ?_) mapped
    obtain ⟨_, instructions, done⟩ := bind_eq_ok.mp ran
    cases done
    rw [arrayMapM_size instructions]
  have parameters : projected.parameters = f.parameters := by cases done; rfl
  refine .bind (.relabeled (by rintro ⟨⟩; nofun)) fun named named' => ?_
  obtain ⟨inputs, sizes⟩ := reify_sizes (mapError_eq_ok.mp named')
  rw [parameters] at inputs
  rw [same] at sizes
  obtain ⟨blocks, defined, frame⟩ := measured_of_sizes inputs sizes
  refine .bind (admit_measures inputs blocks defined frame) fun _ _ => ?_
  exact .guard (fun _ => .other (by nofun)) fun _ => .ok

/-- The refusal a size gives, if it is above its limit. -/
private def refusalOf : Option (String × Nat × Nat) → Except AdmissionError Unit
  | some (resource, measured, limit) => .error (.resourceLimit resource measured limit)
  | none => .ok ()

/-- `firstAbove` of an append. -/
private theorem firstAbove_append (a b : List (String × Nat × Nat)) :
    firstAbove (a ++ b) = (firstAbove a).or (firstAbove b) := List.find?_append

/-- A loop that refuses at the first of its rows' sizes above its limit. -/
private theorem forIn_first {α : Type} (g : α → List (String × Nat × Nat))
    {step : α → Unit → Except AdmissionError (ForInStep Unit)}
    (each : ∀ a b, step a b = (refusalOf (firstAbove (g a))).map fun _ => .yield ()) :
    ∀ (rows : List α), forIn rows () step = refusalOf (firstAbove (rows.flatMap g))
  | [] => rfl
  | a :: rows => by
    rw [List.forIn_cons, each, List.flatMap_cons, firstAbove_append]
    cases firstAbove (g a) with
    | some x => rfl
    | none => exact forIn_first g each rows

/-- The phi predecessor counts of `sizes`. -/
private def phiSizes (f : Source.Function) : List (String × Nat × Nat) :=
  f.blocks.toList.flatMap fun block => block.phis.toList.map fun phi =>
    ("phi predecessors", phi.incoming.size, 64)

/-- A job-limit refusal of body admission states the first size above its limit. -/
private theorem validateSource_first (f : Source.Function) {r : String} {m l : Nat}
    (refused : validateSourceWithWork f = .error (.resourceLimit r m l)) :
    firstAbove (sizes f) = some (r, m, l) := by
  obtain ⟨size, over⟩ := validateSource_limit f r m l refused
  have order : sizes f = [("parameters", f.parameters.size, 8), ("blocks", f.blocks.size, 64),
      ("values", f.valueWidths.size, 488), ("definitions", definitions f, 480)] ++ phiSizes f ++
      [("frame bytes", frameBytes f, 4080)] := rfl
  unfold validateSourceWithWork at refused
  dsimp only at refused
  split at refused
  · cases refused; simp [firstAbove, *]
  split at refused
  · cases refused; simp [firstAbove, *]
  split at refused
  · cases refused; simp [firstAbove, *]
  split at refused
  · cases refused; simp [firstAbove, definitions, *]
  rw [← Array.forIn_toList, forIn_first (fun block => block.phis.toList.map fun phi =>
    ("phi predecessors", phi.incoming.size, 64)) ?each] at refused
  case each =>
    intro block _
    rw [← Array.forIn_toList, forIn_first (fun phi => [("phi predecessors", phi.incoming.size, 64)]) ?inner]
    · have singles : ∀ rows : List Source.Phi, rows.flatMap (fun phi => [("phi predecessors", phi.incoming.size, 64)]) =
          rows.map fun phi => ("phi predecessors", phi.incoming.size, 64) := by
        intro rows; induction rows <;> simp_all
      rw [singles]
      cases firstAbove _ <;> rfl
    case inner =>
      intro phi _
      simp only [firstAbove, List.find?_cons, List.find?_nil]
      by_cases above : phi.incoming.size > 64
      · rw [ite_eq_left above, decide_eq_true above]; rfl
      · rw [ite_eq_right above, decide_eq_false above]; rfl
  have four : firstAbove [("parameters", f.parameters.size, 8), ("blocks", f.blocks.size, 64),
      ("values", f.valueWidths.size, 488), ("definitions", definitions f, 480)] = none := by
    simp [firstAbove, definitions, *]
  rw [order, firstAbove_append, firstAbove_append, four]
  change refusalOf (firstAbove (phiSizes f)) >>= _ = _ at refused
  cases phis : firstAbove (phiSizes f) with
  | some x =>
    rw [phis] at refused
    cases refused
    rfl
  | none =>
    have mem := mem_sizes.mpr size
    rw [order] at mem
    simp only [List.mem_append, List.mem_cons, Prod.mk.injEq, List.not_mem_nil,
      or_false] at mem
    rcases mem with (((⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩)) | inPhis) |
      ⟨rfl, rfl, rfl⟩
    · omega
    · omega
    · omega
    · simp only [definitions] at over; omega
    · exact absurd over (by simpa using List.find?_eq_none.mp phis _ inPhis)
    · simp [firstAbove, over]

/-- The job validator refuses for a resource limit only where body admission does, so a job-limit refusal
of the job satisfies what every such refusal of body admission does. -/
private theorem job_measures (job : FunctionJob) {P : String → Nat → Nat → Prop}
    (body : Measures P (validateSourceWithWork job.code.body)) : Measures P (validateJobWithWork job) := by
  unfold validateJobWithWork
  refine .guard (fun _ => .other (by nofun)) fun _ => ?_
  refine .guard (fun _ => .other (by nofun)) fun _ => ?_
  refine .guard (fun _ => .other (by nofun)) fun _ => ?_
  refine .guard (fun _ => .other (by nofun)) fun _ => ?_
  refine .bind (fun r m l refused => ?_) fun _ _ => ?_
  · obtain ⟨error, refused, same⟩ := mapError_eq_error.mp refused
    cases same
    exact body r m l refused
  refine .guard (fun _ => .other (by nofun)) fun _ => ?_
  refine .guard (fun _ => .other (by nofun)) fun _ => ?_
  refine .bind ?_ fun _ _ => .ok
  refine .guard (fun _ => .other (by nofun)) fun _ => ?_
  refine .bind (.arrayLoop fun source _ last => ?_) fun _ _ => .bind (.arrayLoop fun origin _ last => ?_) fun _ _ => .ok
  · refine .guard (fun _ => .other (by nofun)) fun _ => ?_
    cases last with
    | none => exact .ok
    | some last => exact .guard (fun _ => .other (by nofun)) fun _ => .ok
  · cases job.code.body.blocks[origin.block]? with
    | none => exact .other (by nofun)
    | some =>
      refine .guard (fun _ => .other (by nofun)) fun _ => ?_
      cases last with
      | none => exact .ok
      | some last => exact .guard (fun _ => .other (by nofun)) fun _ => .ok

/-- `validateJob` is `validateJobWithWork` without the work. -/
private theorem validateJob_withWork {job : FunctionJob} {e : CompileError} (refused : validateJob job = .error e) :
    validateJobWithWork job = .error e := by
  unfold validateJob at refused
  cases ran : validateJobWithWork job with
  | error => rw [ran] at refused; cases refused; rfl
  | ok => rw [ran] at refused; cases refused

/-- **A job-limit refusal measures the job**: the job validator refuses a job for a resource limit
only with a size of that job's body, and the size is above the stated limit. -/
theorem validateJob_limit {job : FunctionJob} {resource : String} {measured limit : Nat}
    (refused : validateJob job = .error (.admission (.resourceLimit resource measured limit))) :
    BodySize job.code.body resource measured limit ∧ limit < measured :=
  job_measures job (validateSource_limit _) resource measured limit (validateJob_withWork refused)

/-- **A job-limit refusal states the first size above its limit**, in the validator's order: of the
job's body's `sizes`, the first above its limit (`firstAbove`). -/
theorem validateJob_first {job : FunctionJob} {resource : String} {measured limit : Nat}
    (refused : validateJob job = .error (.admission (.resourceLimit resource measured limit))) :
    firstAbove (sizes job.code.body) = some (resource, measured, limit) :=
  validateSource_first _ (job_measures job
    (P := fun r m l => validateSourceWithWork job.code.body = .error (.resourceLimit r m l))
    (fun _ _ _ same => same) resource measured limit (validateJob_withWork refused))

/-- A guard that does not fire leaves the rest. -/
private theorem guard_passed {ε α : Type} {c : Prop} [Decidable c] {e : ε} {k : Unit → Except ε α}
    (passes : ¬ c) : (if c then (throw e : Except ε Unit) >>= k else k ()) = k () := ite_eq_right passes

/-- The job validator accepts everything in a body job but its body, so it refuses one only where body
admission refuses the body. -/
theorem bodyJob_refusal {f : Source.Function} {reason : CompileError}
    (refused : validateJob (LCBJob.lcbFunctionJob f) = .error reason) :
    ∃ error, validateSource f = .error error ∧ reason = .admission error := by
  have rest : validateJobWithWork (LCBJob.lcbFunctionJob f) =
      (validateSourceWithWork f).mapError CompileError.admission := by
    unfold validateJobWithWork
    refine (guard_passed Bool.false_ne_true).trans ?_
    refine (guard_passed Bool.false_ne_true).trans ?_
    refine (guard_passed (by dsimp only [LCBJob.lcbFunctionJob]; decide +kernel)).trans ?_
    refine (guard_passed Bool.false_ne_true).trans ?_
    change (validateSourceWithWork f).mapError CompileError.admission >>= _ = _
    cases validateSourceWithWork f with
    | error => rfl
    | ok work =>
      change ite _ _ _ = _
      refine (guard_passed (Bool.ne_true_of_eq_false (bne_self_eq_false (planAbi f)))).trans ?_
      exact guard_passed (Bool.ne_true_of_eq_false (bne_self_eq_false (planFrame f)))
  rw [validateJob, rest] at refused
  change ∃ error, (validateSourceWithWork f).map (fun _ => ()) = .error error ∧ _
  cases admitted : validateSourceWithWork f with
  | error e => rw [admitted] at refused; exact ⟨e, rfl, (Except.error.inj refused).symm⟩
  | ok => rw [admitted] at refused; cases refused

end Concrete.Backend.LCBLimits
