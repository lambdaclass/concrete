import Concrete.Memory.Execution

namespace Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.StageInterface

section ReadSuffix

variable {Ty : Type} [DecidableEq Ty]

private theorem BindingEvent.after_readOnly (events : List (BindingEvent Ty))
    (noWrite : ∀ r t, .write r t ∉ events)
    (incoming : PlaceId → Ty → Prop) (r : PlaceId) (t : Ty) :
    BindingEvent.after incoming events r t → incoming r t := by
  induction events generalizing incoming with
  | nil => exact id
  | cons event rest ih =>
    have noTail : ∀ r t, .write r t ∉ rest :=
      fun r t member => noWrite r t (.tail _ member)
    cases event with
    | read => exact ih noTail incoming
    | write => exact (noWrite _ _ (.head _)).elim
    | forget root =>
      intro available
      let erased := fun k ty => if root = k then False else incoming k ty
      have pulled := ih noTail erased available
      by_cases same : r = root
      · simp [erased, eq_comm (a := root), same] at pulled
      · simpa [erased, eq_comm (a := root), same] using pulled

private theorem BindingEvent.ready_readOnly (events : List (BindingEvent Ty))
    (noWrite : ∀ r t, .write r t ∉ events)
    (incoming : PlaceId → Ty → Prop) {r : PlaceId} {t : Ty}
    (ready : (BindingEvent.scanFact r t events (incoming r t)).2)
    (member : .read r t ∈ events) : incoming r t := by
  induction events generalizing incoming with
  | nil => cases member
  | cons event rest ih =>
    have noTail : ∀ r t, .write r t ∉ rest :=
      fun r t member => noWrite r t (.tail _ member)
    cases event with
    | read root ty =>
      rcases List.mem_cons.mp member with eq | later
      · cases eq
        exact ready.1 ⟨rfl, rfl⟩
      · exact ih noTail incoming ready.2 later
    | write => exact (noWrite _ _ (.head _)).elim
    | forget root =>
      have later : .read r t ∈ rest := by simpa using member
      let erased := fun k ty => if root = k then False else incoming k ty
      have pulled := ih noTail erased ready later
      by_cases same : r = root
      · simp [erased, eq_comm (a := root), same] at pulled
      · simpa [erased, eq_comm (a := root), same] using pulled

omit [DecidableEq Ty] in
private theorem MemoryRead.bindingEvents_noWrite {Lit : Ty → Type} {ty}
    (operand : MemoryRead Ty Lit ty) (r : PlaceId) (t : Ty) :
    .write r t ∉ operand.bindingEvents := by
  cases operand with
  | literal => simp [MemoryRead.bindingEvents]
  | copy p =>
    cases p with
    | mk logical storage =>
      cases storage
      · change _ ∉ [BindingEvent.read logical.root ty]
        simp
      · change _ ∉ ([] : List (BindingEvent Ty))
        simp
  | move p =>
    cases p with
    | mk logical storage =>
      cases storage
      · change _ ∉ [BindingEvent.read logical.root ty, BindingEvent.forget logical.root]
        simp
      · change _ ∉ ([] : List (BindingEvent Ty))
        simp

/-- Edge argument evaluation only reads or forgets roots. Both its own reads and
the successor's incoming demands must therefore be available before the arguments. -/
theorem MemoryGraph.DefinitelyBound.beforeEdge {lang : LoweringLanguage Ty}
    {graph : MemoryGraph lang} {isCopy : Ty → Bool} (checked : graph.DefinitelyBound isCopy)
    {block : MemoryBlock lang} (member : block ∈ graph.blocks.toList)
    {priorEvents : List (BindingEvent Ty)} {edge : CFGEdge (Sigma (MemoryRead Ty lang.literal))}
    (route : (priorEvents ++ edge.arguments.flatMap (fun a => a.2.bindingEvents), some edge.target)
      ∈ block.bindingRoutes isCopy)
    {root ty}
    (needed : (root, ty) ∈ graph.incomingBindings isCopy edge.target ∨
      .read root ty ∈ edge.arguments.flatMap (fun a => a.2.bindingEvents)) :
    BindingEvent.after (fun r t => (r, t) ∈ graph.incomingBindings isCopy block.id) priorEvents root ty := by
  obtain ⟨ready, carries⟩ := checked.route member route
  have noWrite (r : PlaceId) (t : Ty) :
      .write r t ∉ edge.arguments.flatMap (fun a => a.2.bindingEvents) := by
    intro found
    obtain ⟨arg, _, event⟩ := List.mem_flatMap.mp found
    exact arg.2.bindingEvents_noWrite r t event
  rw [BindingEvent.ready_append] at ready
  rcases needed with demand | read
  · have after := carries edge.target rfl root ty demand
    rw [BindingEvent.after_append] at after
    exact BindingEvent.after_readOnly _ noWrite _ _ _ after
  · exact BindingEvent.ready_readOnly _ noWrite _ (ready.2 root ty) read

end ReadSuffix

namespace Memory


variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

/-- A logical root's backing is initialized and has no moved subtrees.
The load separately checks the declaration and storage class. -/
def VirtualBacking (q : MemoryRegisters language profile) (root : PlaceId) : Prop :=
  root ∈ q.live ∧ initializedAt q root [] = true ∧
    ∃ value, AList.lookup q.virtualValues root = some value

theorem VirtualBacking.load {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {root ty}
    (backing : VirtualBacking q root)
    (declared : memory.rootType q.frame root = some ty)
    (storage : memory.classAt q.frame root = some .virtual) :
    ∃ value, memory.loadValue q (ty := ty) ⟨⟨root, []⟩, .virtual⟩ = some value := by
  letI := language.typeDecidableEq
  obtain ⟨live, init, value, found⟩ := backing
  exact ⟨value, by simp [loadValue, loadBacking, validPlace, declared, storage, live, init, found]⟩

theorem VirtualBacking.of_load {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {root ty value ceiling}
    (loaded : memory.loadValue q (ty := ty) ⟨⟨root, []⟩, .virtual⟩ ceiling = some value) :
    VirtualBacking q root := by
  unfold loadValue at loaded
  split at loaded
  · rename_i init
    unfold loadBacking at loaded
    split at loaded
    · contradiction
    split at loaded
    · contradiction
    · rename_i live
      exact ⟨by simpa using live, init, value, by simpa using loaded⟩
  · contradiction

theorem VirtualBacking.advance {q : MemoryRegisters language profile} {root} :
    VirtualBacking q.advance root ↔ VirtualBacking q root := Iff.rfl

theorem VirtualBacking.begins {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {place root ceiling}
    (begins : memory.Begins q place next ceiling) :
    VirtualBacking q root → VirtualBacking next root := by
  obtain ⟨_, ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩⟩ := begins
  all_goals
    intro old
    exact ⟨List.mem_cons_of_mem _ old.1, old.2⟩

private theorem VirtualBacking.erase_other {q : MemoryRegisters language profile}
    {root erased : PlaceId} (different : root ≠ erased) (old : VirtualBacking q root) :
    VirtualBacking (profile := profile) {q with
      initialized := q.initialized.erase erased
      virtualValues := AList.erase q.virtualValues erased} root := by
  simpa [VirtualBacking, initializedAt, List.contains_eq_mem, List.mem_erase_of_ne different,
    AList.lookup_erase, different] using old

theorem VirtualBacking.ends_other {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {place root}
    (ends : memory.Ends q place next) (different : root ≠ place) (old : VirtualBacking q root) :
    VirtualBacking next root := by
  have moved :
      ((q.movedFields.filter fun row => row.1 != place).any fun row =>
        row.1 == root && pathsOverlap [] row.2) =
      (q.movedFields.any fun row => row.1 == root && pathsOverlap [] row.2) := by
    rw [List.any_filter]
    congr 1
    funext row
    by_cases eq : row.1 = root
    · simp [eq, different]
    · simp [beq_false_of_ne eq]
  obtain ⟨_, ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩⟩ := ends
  all_goals
    refine ⟨(List.mem_erase_of_ne different).mpr old.1, ?_⟩
    simpa only [VirtualBacking, initializedAt, moved] using (old.erase_other different).2

/-- A successful load uses a place of the classified storage kind. -/
private theorem load_class {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {ty} {place : MemoryPlace _ ty} {value}
    (loaded : memory.loadValue q place = some value) :
    memory.classAt q.frame place.logical.root = some place.storage := by
  simp only [loadValue] at loaded
  split at loaded
  · simp only [loadBacking] at loaded
    split at loaded
    · contradiction
    · rename_i valid
      letI := language.typeDecidableEq
      have yes : memory.validPlace q place = true := by simpa using valid
      exact (of_decide_eq_true yes).1
  · contradiction

private theorem VirtualBacking.read_other {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty value root}
    {operand : MemoryRead _ lang.literal ty}
    (read : memory.readValue q operand = some (value, next))
    (apart : ∀ p, operand = .move p → root ≠ p.logical.root)
    (old : VirtualBacking q root) : VirtualBacking next root := by
  cases operand with
  | literal lit =>
    rw [readLiteral_eq] at read
    obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp read
    cases (Prod.mk.inj eq).2
    exact old
  | copy place =>
    obtain rfl := ((memory.copyRead_iff q place value next).mp read).2.2.2
    exact old
  | move place =>
    have different := apart place rfl
    simp only [readValue] at read
    obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp read
    obtain ⟨_, _, finish⟩ := Option.bind_eq_some_iff.mp rest
    split at finish
    · cases Option.some.inj finish
      simpa [VirtualBacking, initializedAt, beq_false_of_ne (Ne.symm different)] using old
    · cases Option.some.inj finish
      exact old.erase_other different

/-- Every fact surviving a successful operand read is still backed at the
same declared virtual root. -/
theorem readValue_bindingBacking {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty value root factTy}
    {operand : MemoryRead _ lang.literal ty} {available : Prop}
    (read : memory.readValue q operand = some (value, next))
    (virtual : memory.classAt q.frame root = some .virtual)
    (backed : available → VirtualBacking q root) :
    letI := language.typeDecidableEq
    (BindingEvent.scanFact root factTy operand.bindingEvents available).1 → VirtualBacking next root := by
  letI := language.typeDecidableEq
  intro after
  apply VirtualBacking.read_other read
  · intro place eq
    subst operand
    cases place with
    | mk logical storage =>
      cases storage with
      | virtual =>
        change (if logical.root = root then False else available) at after
        intro eq
        have same : logical.root = root := eq.symm
        simp [same] at after
      | materialized =>
        have loaded := read
        simp only [readValue] at loaded
        obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp loaded
        obtain ⟨_, load, _⟩ := Option.bind_eq_some_iff.mp rest
        have cls := load_class load
        intro eq
        rw [eq] at virtual
        cases virtual.symm.trans cls
  · apply backed
    cases operand with
    | literal => exact after
    | copy place =>
      cases place with
      | mk logical storage => cases storage <;> exact after
    | move place =>
      cases place with
      | mk logical storage =>
        cases storage with
        | materialized => exact after
        | virtual =>
          change (if logical.root = root then False else available) at after
          split at after
          · contradiction
          · exact after

private theorem VirtualBacking.markWritten_other {q : MemoryRegisters language profile}
    {ty} {place : MemoryPlace _ ty} {owners root}
    (apart : root ≠ place.logical.root) (old : VirtualBacking q root) :
    VirtualBacking (markWritten q place owners) root := by
  have moved :
      ((q.movedFields.filter fun row =>
        row.1 != place.logical.root || !place.logical.path.isPrefixOf row.2).any fun row =>
          row.1 == root && pathsOverlap [] row.2) =
      (q.movedFields.any fun row => row.1 == root && pathsOverlap [] row.2) := by
    rw [List.any_filter]
    apply List.any_congr rfl
    intro row
    by_cases same : row.1 = root
    · simp [same, apart]
    · simp [beq_false_of_ne same]
  have initialized :
      (if q.initialized.contains place.logical.root then q.initialized
        else place.logical.root :: q.initialized).contains root = q.initialized.contains root := by
    split <;> simp [apart]
  simpa only [VirtualBacking, initializedAt, markWritten, moved, initialized] using old

private theorem VirtualBacking.writes_other {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty} {place : MemoryPlace _ ty}
    {value root ceiling} (write : memory.Writes q place value next ceiling)
    (apart : root ≠ place.logical.root) (old : VirtualBacking q root) :
    VirtualBacking next root := by
  have run := write.2.2.1
  simp only [writeValue] at run
  split at run
  · contradiction
  obtain ⟨owners, _, saved⟩ := Option.bind_eq_some_iff.mp run
  have marked := old.markWritten_other (owners := owners) apart
  cases place with
  | mk logical storage =>
    cases storage <;> dsimp only at saved
    case virtual =>
      obtain ⟨table, update, eq⟩ := Option.bind_eq_some_iff.mp saved
      cases Option.some.inj eq
      obtain ⟨stored, tableEq⟩ : ∃ stored, table = (logical.root, stored) :: AList.erase q.virtualValues logical.root := by
        unfold replaceLocal at update
        split at update
        · exact ⟨value, (Option.some.inj update).symm⟩
        · obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp update
          obtain ⟨stored, _, eq⟩ := Option.bind_eq_some_iff.mp rest
          exact ⟨stored, (Option.some.inj eq).symm⟩
      subst table
      simpa [VirtualBacking, initializedAt, AList.lookup_cons, AList.lookup_erase,
        apart, Ne.symm apart, markWritten] using marked
    case materialized =>
      split at saved
      · obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp saved
        cases Option.some.inj eq
        exact marked
      · obtain ⟨_, _, runs⟩ := Option.bind_eq_some_iff.mp saved
        obtain ⟨_, _, stores⟩ := Option.bind_eq_some_iff.mp runs
        obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp stores
        cases Option.some.inj eq
        exact marked

/-- The event scan installs the backing of a successful virtual definition
and retains the backing for every surviving root. -/
theorem writes_bindingBacking {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty} {place : MemoryPlace _ ty}
    {value root factTy ceiling} {available : Prop}
    (write : memory.Writes q place value next ceiling)
    (virtual : memory.classAt q.frame root = some .virtual)
    (whole : place.storage = .virtual → place.logical.path = [])
    (backed : available → VirtualBacking q root) :
    letI := language.typeDecidableEq
    (BindingEvent.scanFact root factTy place.bindingWrites available).1 → VirtualBacking next root := by
  letI := language.typeDecidableEq
  intro after
  cases place with
  | mk logical storage =>
    cases storage with
    | materialized =>
      apply VirtualBacking.writes_other write _ (backed after)
      intro eq
      have valid := write.1.1
      change decide (_ ∧ _) = true at valid
      have physical : memory.classAt q.frame logical.root = some .materialized :=
        (of_decide_eq_true valid).1
      rw [eq] at virtual
      cases virtual.symm.trans physical
    | virtual =>
      obtain ⟨written, path⟩ := logical
      have flat : path = [] := whole rfl
      subst path
      change (if written = root then ty = factTy else available) at after
      by_cases eq : written = root
      · subst written
        simp only [ite_true] at after
        subst factTy
        exact VirtualBacking.of_load (ceiling := ceiling) write.2.2.2.1
      · exact VirtualBacking.writes_other write (Ne.symm eq) (backed (by simpa [eq] using after))

/-- Facts in the abstract environment have live backing in the current frame. -/
def BindingsBacked (memory : Memory lang profile) (q : MemoryRegisters language profile)
    (available : PlaceId → language.operands.Ty → Prop) : Prop :=
  ∀ root ty, memory.classAt q.frame root = some .virtual → available root ty → VirtualBacking q root

theorem BindingsBacked.readValue {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty value available}
    {operand : MemoryRead _ lang.literal ty}
    (old : BindingsBacked memory q available)
    (eval : memory.readValue q operand = some (value, next)) :
    letI := language.typeDecidableEq
    BindingsBacked memory next (BindingEvent.after available operand.bindingEvents) := by
  letI := language.typeDecidableEq
  intro root factTy cls post
  rw [(Memory.readValue_frame eval).frame] at cls
  exact readValue_bindingBacking eval cls (old root factTy cls) post

theorem BindingsBacked.readOperands {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ops values available}
    (old : BindingsBacked memory q available)
    (eval : memory.readOperands ops q = some (values, next)) :
    letI := language.typeDecidableEq
    BindingsBacked memory next (BindingEvent.after available (ops.flatMap fun op => op.2.bindingEvents)) := by
  letI := language.typeDecidableEq
  induction ops generalizing q values available with
  | nil => cases eval; exact old
  | cons op rest ih =>
    obtain ⟨ty, operand⟩ := op
    obtain ⟨⟨_, read⟩, head, tail⟩ := Option.bind_eq_some_iff.mp eval
    obtain ⟨⟨_, last⟩, more, eq⟩ := Option.bind_eq_some_iff.mp tail
    cases eq
    rw [List.flatMap_cons, BindingEvent.after_append]
    exact ih (old.readValue head) more

private def operandBindingEvents {types}
    (operands : Args (MemoryRead language.operands.Ty lang.literal) types) :
    List (BindingEvent language.operands.Ty) :=
  let erased : LoweringLanguage language.operands.Ty := {lang with operation := fun _ _ _ => Unit}
  (MemoryInst.op (lang := erased) (opcode := .read)
    (⟨⟨⟨0⟩, []⟩, .materialized⟩ : MemoryPlace _ lang.bool) () operands).bindingEvents
    language.operands.isCopy

private theorem readArgs_backed {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {types values available}
    (operands : Args (MemoryRead _ lang.literal) types)
    (old : BindingsBacked memory q available)
    (eval : memory.readArgs operands q = some (values, next)) :
    letI := language.typeDecidableEq
    BindingsBacked memory next
      (BindingEvent.after available (operandBindingEvents (lang := lang) operands)) := by
  letI := language.typeDecidableEq
  induction operands generalizing q values available with
  | nil => cases eval; exact old
  | cons operand rest ih =>
    obtain ⟨⟨_, read⟩, head, tail⟩ := Option.bind_eq_some_iff.mp eval
    obtain ⟨⟨_, last⟩, more, eq⟩ := Option.bind_eq_some_iff.mp tail
    cases eq
    have result := ih (old.readValue head) more
    simp only [operandBindingEvents, MemoryInst.bindingEvents] at result ⊢
    rw [← BindingEvent.after_append] at result
    rw [← List.append_assoc] at result
    exact result

/-- A local memory update retains the active cursor and the suspended frames. -/
private def SameCursor (q next : MemoryRegisters language profile) : Prop :=
  next.frame = q.frame ∧ next.block = q.block ∧ next.instruction = q.instruction ∧
    next.callers = q.callers

private theorem SameCursor.refl (q : MemoryRegisters language profile) : SameCursor q q :=
  ⟨rfl, rfl, rfl, rfl⟩

private theorem SameCursor.trans {q mid next : MemoryRegisters language profile}
    (a : SameCursor q mid) (b : SameCursor mid next) : SameCursor q next :=
  ⟨b.1.trans a.1, b.2.1.trans a.2.1, b.2.2.1.trans a.2.2.1, b.2.2.2.trans a.2.2.2⟩

private theorem begins_cursor {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root ceiling}
    (h : memory.Begins q root next ceiling) : SameCursor q next := by
  rcases h.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩
  all_goals exact ⟨rfl, rfl, rfl, rfl⟩

private theorem ends_cursor {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root} (h : memory.Ends q root next) :
    SameCursor q next := by
  rcases h.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩
  all_goals exact ⟨rfl, rfl, rfl, rfl⟩

private theorem writes_cursor {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty} {place : MemoryPlace _ ty} {value ceiling}
    (write : memory.Writes q place value next ceiling) : SameCursor q next := by
  have run := write.2.2.1
  simp only [writeValue] at run
  split at run
  · contradiction
  obtain ⟨_, _, saved⟩ := Option.bind_eq_some_iff.mp run
  cases storage : place.storage <;> simp only [storage] at saved
  · obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp saved
    cases Option.some.inj eq
    exact ⟨rfl, rfl, rfl, rfl⟩
  · split at saved
    · obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp saved
      cases Option.some.inj eq
      exact ⟨rfl, rfl, rfl, rfl⟩
    · obtain ⟨_, _, runs⟩ := Option.bind_eq_some_iff.mp saved
      obtain ⟨_, _, stores⟩ := Option.bind_eq_some_iff.mp runs
      obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp stores
      cases Option.some.inj eq
      exact ⟨rfl, rfl, rfl, rfl⟩

private theorem BindingsBacked.begins {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root ceiling available}
    (old : BindingsBacked memory q available) (h : memory.Begins q root next ceiling) :
    BindingsBacked memory next available := by
  intro r t cls bound
  rw [(begins_cursor h).1] at cls
  exact VirtualBacking.begins h (old r t cls bound)

private theorem BindingsBacked.writes {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty} {place : MemoryPlace _ ty}
    {value ceiling available} (old : BindingsBacked memory q available)
    (write : memory.Writes q place value next ceiling)
    (whole : place.storage = .virtual → place.logical.path = []) :
    letI := language.typeDecidableEq
    BindingsBacked memory next (BindingEvent.after available place.bindingWrites) := by
  letI := language.typeDecidableEq
  intro root factTy cls post
  rw [(writes_cursor write).1] at cls
  exact writes_bindingBacking write cls whole (old root factTy cls) post

private theorem BindingsBacked.ends {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root available}
    (old : BindingsBacked memory q available) (ends : memory.Ends q root next) :
    letI := language.typeDecidableEq
    BindingsBacked memory next (BindingEvent.after available [.forget root]) := by
  letI := language.typeDecidableEq
  intro r t cls bound
  rw [(ends_cursor ends).1] at cls
  change (if root = r then False else available r t) at bound
  by_cases same : root = r
  · simp [same] at bound
  · exact VirtualBacking.ends_other ends (Ne.symm same) (old r t cls (by simpa [same] using bound))

private theorem writeParams_backed {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {params values ceiling available}
    (writes : memory.WriteParams params values q next false ceiling)
    (whole : ∀ p ∈ params, p.2.storage = .virtual → p.2.logical.path = [])
    (old : BindingsBacked memory q available) :
    letI := language.typeDecidableEq
    SameCursor q next ∧ BindingsBacked memory next
      (BindingEvent.after available (params.flatMap fun p => p.2.bindingWrites)) := by
  letI := language.typeDecidableEq
  generalize flagEq : false = flag at writes
  induction writes generalizing available with
  | nil => exact ⟨.refl _, old⟩
  | @cons ty place params value values state started stored next exhausting ceiling begins write tail ih =>
    have ⟨cursor, opened⟩ : SameCursor state started ∧ BindingsBacked memory started available := by
      split at begins
      · cases begins
        exact ⟨.refl _, old⟩
      · exact ⟨begins_cursor begins, old.begins begins⟩
    obtain ⟨final, backed⟩ := ih
      (fun p member => whole p (.tail _ member))
      (opened.writes write (whole _ (.head _))) flagEq
    refine ⟨cursor.trans ((writes_cursor write).trans final), ?_⟩
    rw [List.flatMap_cons, BindingEvent.after_append]
    exact backed
  | exhausted => cases flagEq

end Memory
end Concrete.Interfaces
