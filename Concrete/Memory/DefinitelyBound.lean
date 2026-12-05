import Concrete.Memory.Execution
import Concrete.Interfaces.Pipeline
import Concrete.Memory.RunLemmas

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

/-- Facts in the abstract environment have live backing in the current frame. -/
def BindingsBacked (memory : Memory lang profile) (q : MemoryRegisters language profile)
    (available : PlaceId → language.operands.Ty → Prop) : Prop :=
  ∀ root ty, available root ty →
    memory.rootType q.frame root = some ty ∧
    memory.classAt q.frame root = some .virtual ∧ VirtualBacking q root

theorem BindingsBacked.readValue {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty value available}
    {operand : MemoryRead _ lang.literal ty}
    (old : BindingsBacked memory q available)
    (eval : memory.readValue q operand = some (value, next)) :
    letI := language.typeDecidableEq
    BindingsBacked memory next (BindingEvent.after available operand.bindingEvents) := by
  letI := language.typeDecidableEq
  intro root factTy post
  have was := BindingEvent.after_readOnly operand.bindingEvents
    (fun r t => operand.bindingEvents_noWrite r t) available root factTy post
  obtain ⟨declared, cls, backed⟩ := old root factTy was
  have frame := (Memory.readValue_frame eval).frame
  exact ⟨frame.symm ▸ declared, frame.symm ▸ cls, readValue_bindingBacking eval cls (fun _ => backed) post⟩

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
  intro r t bound
  obtain ⟨declared, cls, backed⟩ := old r t bound
  have frame := (begins_cursor h).1
  exact ⟨frame.symm ▸ declared, frame.symm ▸ cls, VirtualBacking.begins h backed⟩

private theorem BindingsBacked.writes {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty} {place : MemoryPlace _ ty}
    {value ceiling available} (old : BindingsBacked memory q available)
    (write : memory.Writes q place value next ceiling)
    (whole : place.storage = .virtual → place.logical.path = []) :
    letI := language.typeDecidableEq
    BindingsBacked memory next (BindingEvent.after available place.bindingWrites) := by
  letI := language.typeDecidableEq
  intro root factTy post
  have frame := (writes_cursor write).1
  have intact (prior : available root factTy) (apart : root ≠ place.logical.root) :
      memory.rootType next.frame root = some factTy ∧
      memory.classAt next.frame root = some .virtual ∧ VirtualBacking next root := by
    obtain ⟨declared, cls, backed⟩ := old root factTy prior
    exact ⟨frame.symm ▸ declared, frame.symm ▸ cls, backed.writes_other write apart⟩
  have valid := write.1.1
  unfold validPlace at valid
  obtain ⟨classified, typed⟩ := of_decide_eq_true valid
  cases place with
  | mk logical storage =>
    cases storage with
    | materialized =>
      have prior := old root factTy post
      apply intact post
      intro same
      rw [same] at prior
      cases prior.2.1.symm.trans classified
    | virtual =>
      obtain ⟨written, path⟩ := logical
      have flat : path = [] := whole rfl
      subst path
      change (if written = root then ty = factTy else available root factTy) at post
      by_cases same : written = root
      · subst written
        simp only [ite_true] at post
        subst factTy
        have declared : memory.rootType q.frame root = some ty := by
          simpa using typed
        exact ⟨frame.symm ▸ declared, frame.symm ▸ classified, VirtualBacking.of_load write.2.2.2.1⟩
      · exact intact (by simpa [same] using post) (Ne.symm same)

private theorem BindingsBacked.ends {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {root available}
    (old : BindingsBacked memory q available) (ends : memory.Ends q root next) :
    letI := language.typeDecidableEq
    BindingsBacked memory next (BindingEvent.after available [.forget root]) := by
  letI := language.typeDecidableEq
  intro r t bound
  have frame := (ends_cursor ends).1
  change (if root = r then False else available r t) at bound
  by_cases same : root = r
  · simp [same] at bound
  · obtain ⟨declared, cls, backed⟩ := old r t (by simpa [same] using bound)
    exact ⟨frame.symm ▸ declared, frame.symm ▸ cls, VirtualBacking.ends_other ends (Ne.symm same) backed⟩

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

private theorem prepareAddresses_backed {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {available}
    (old : BindingsBacked memory q available)
    (addresses : List (Sigma (MemoryPlace language.operands.Ty))) :
    SameCursor q (prepareAddresses q addresses) ∧
    BindingsBacked memory (prepareAddresses q addresses) available := by
  induction addresses generalizing q with
  | nil => exact ⟨.refl _, old⟩
  | cons address rest ih =>
    unfold prepareAddresses
    rw [List.foldl_cons]
    dsimp only
    by_cases present : (q.addressIds.lookup address.2.logical.root).isSome = true
    · rw [ite_eq_left present]
      exact ih old
    · rw [ite_eq_right present]
      exact ih old

private def bindingCallers (q : MemoryRegisters language profile) :=
  q.callers.map fun c => {c with caller := {c.caller with zeroValues := []}}

private theorem applyOperation_backed {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {available}
    (old : BindingsBacked memory q available) (store : OperationStore language.operands.Val) :
    BindingsBacked memory (applyOperation q false store) available := old

private theorem applyOperation_bindingCallers
    (q : MemoryRegisters language profile) (store : OperationStore language.operands.Val) :
    bindingCallers (applyOperation q false store) = bindingCallers q := by
  exact List.map_map

private theorem SameCursor.bindings {q next : MemoryRegisters language profile}
    (cursor : SameCursor q next) : bindingCallers next = bindingCallers q :=
  congrArg (List.map _) cursor.2.2.2

private theorem readValue_cursor {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty value}
    {operand : MemoryRead _ lang.literal ty}
    (read : memory.readValue q operand = some (value, next)) : SameCursor q next :=
  let frame := readValue_frame read
  ⟨frame.frame, frame.block, frame.instruction, frame.callers⟩

private theorem readArgs_cursor {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {types values}
    {operands : Args (MemoryRead _ lang.literal) types}
    (read : memory.readArgs operands q = some (values, next)) : SameCursor q next := by
  induction operands generalizing q values with
  | nil => cases read; exact .refl _
  | cons operand rest ih =>
    obtain ⟨⟨_, read⟩, head, tail⟩ := Option.bind_eq_some_iff.mp read
    obtain ⟨⟨_, last⟩, more, eq⟩ := Option.bind_eq_some_iff.mp tail
    cases eq
    exact (readValue_cursor head).trans (ih more)

private theorem BindingsBacked.advance {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {available}
    (old : BindingsBacked memory q available) : BindingsBacked memory q.advance available := old

private theorem step_bindings {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {available} {inst : MemoryInst lang}
    (old : BindingsBacked memory q available) (whole : WholeVirtual inst.promotionPlaces)
    (noncall : ∀ callee dst args checks, inst ≠ .call callee dst args checks)
    (tick : memory.InstructionStep q next false inst false) :
    letI := language.typeDecidableEq
    next.frame = q.frame ∧ next.block = q.block ∧ next.instruction = q.instruction + 1 ∧
    bindingCallers next = bindingCallers q ∧
    BindingsBacked memory next (BindingEvent.after available (inst.bindingEvents language.operands.isCopy)) := by
  letI := language.typeDecidableEq
  have finish {stored : MemoryRegisters language profile} {events}
      (cursor : SameCursor q stored)
      (backed : BindingsBacked memory stored (BindingEvent.after available events)) :
      stored.advance.frame = q.frame ∧ stored.advance.block = q.block ∧
      stored.advance.instruction = q.instruction + 1 ∧
      bindingCallers stored.advance = bindingCallers q ∧
      BindingsBacked memory stored.advance (BindingEvent.after available events) :=
    ⟨cursor.1, cursor.2.1, congrArg (· + 1) cursor.2.2.1, cursor.bindings, backed.advance⟩
  cases inst with
  | bind dst src | assign dst src =>
    obtain ⟨value, read, stored, eval, write, rfl⟩ := tick
    have backed := (old.readValue eval).writes write (whole _ (.head _))
    rw [← BindingEvent.after_append] at backed
    exact finish ((readValue_cursor eval).trans (writes_cursor write)) backed
  | op dst op args checks addresses =>
    obtain ⟨values, read, operands, result, effects, changed, stored, eval, _, resolved, ran, keys, write, rfl⟩ := tick
    have ⟨cursor, ready⟩ := prepareAddresses_backed (readArgs_backed args old eval) addresses
    have backed := (applyOperation_backed ready changed).writes write (whole _ (.head _))
    rw [← BindingEvent.after_append] at backed
    simp only [operandBindingEvents, MemoryInst.bindingEvents] at backed
    have noWrites : (⟨⟨⟨0⟩, []⟩, .materialized⟩ : MemoryPlace _ lang.bool).bindingWrites = [] := rfl
    rw [noWrites, List.append_nil] at backed
    have start := (readArgs_cursor eval).trans cursor
    have saved := writes_cursor write
    exact ⟨saved.1.trans start.1, saved.2.1.trans start.2.1,
      congrArg (· + 1) (saved.2.2.1.trans start.2.2.1),
      saved.bindings.trans ((applyOperation_bindingCallers _ _).trans start.bindings), backed⟩
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, lv, afterLhs, rv, afterReads, x, y, stored, left, right, _, _, ⟨mid, sum, overflow⟩, rfl⟩ := tick
    have backed := (((old.readValue left).readValue right).writes sum
      (whole _ (.head _))).writes overflow (whole _ (.tail _ (.head _)))
    simp only [← BindingEvent.after_append] at backed
    exact finish (((readValue_cursor left).trans (readValue_cursor right)).trans
      ((writes_cursor sum).trans (writes_cursor overflow))) backed
  | beginLifetime root =>
    obtain ⟨started, begin, rfl⟩ := tick
    exact finish (begins_cursor begin) (old.begins begin)
  | endLifetime root =>
    obtain ⟨ended, ending, rfl⟩ := tick
    exact finish (ends_cursor ending) (old.ends ending)
  | destructure src bindings =>
    obtain ⟨value, read, fields, stored, eval, _, _, writes, rfl⟩ := tick
    have wholeDest : WholeVirtual (bindings.map Prod.snd) :=
      fun p member => whole p (.tail _ member)
    obtain ⟨cursor, backed⟩ := writeParams_backed writes wholeDest (old.readValue eval)
    rw [← BindingEvent.after_append, List.flatMap_map] at backed
    exact finish ((readValue_cursor eval).trans cursor) backed
  | call callee dst args checks => exact (noncall callee dst args checks rfl).elim

private theorem paramWrites_other {params : List (Sigma (MemoryPlace language.operands.Ty))}
    (available : PlaceId → language.operands.Ty → Prop) (root : PlaceId) (ty : language.operands.Ty)
    (other : ∀ p ∈ params, p.2.storage = .virtual → p.2.logical.root ≠ root) :
    letI := language.typeDecidableEq
    BindingEvent.after available (params.flatMap fun p => p.2.bindingWrites) root ty = available root ty := by
  letI := language.typeDecidableEq
  induction params generalizing available with
  | nil => rfl
  | cons p rest ih =>
    rw [List.flatMap_cons, BindingEvent.after_append, ih _ (fun p hm => other p (.tail _ hm))]
    obtain ⟨t, ⟨logical, storage⟩⟩ := p
    cases storage
    · change (if logical.root = root then t = ty else available root ty) = _
      exact ite_eq_right (other _ (.head _) rfl)
    · rfl

private theorem paramWrites_reverse {params : List (Sigma (MemoryPlace language.operands.Ty))}
    (unique : VirtualParamDestinations params) (available : PlaceId → language.operands.Ty → Prop) :
    letI := language.typeDecidableEq
    BindingEvent.after available (params.reverse.flatMap fun p => p.2.bindingWrites) =
      BindingEvent.after available (params.flatMap fun p => p.2.bindingWrites) := by
  letI := language.typeDecidableEq
  induction params generalizing available with
  | nil => rfl
  | cons p rest ih =>
    simp only [List.reverse_cons, List.flatMap_append, List.flatMap_cons, List.flatMap_nil, List.append_nil,
      BindingEvent.after_append]
    obtain ⟨t, ⟨logical, storage⟩⟩ := p
    cases storage
    · have distinct := List.nodup_cons.mp (show
          (logical.root :: ((rest.filter fun p => p.2.storage == .virtual).map
            fun p => p.2.logical.root)).Nodup from unique)
      rw [ih distinct.2]
      funext root ty
      by_cases same : logical.root = root
      · subst root
        have other : ∀ p ∈ rest, p.2.storage = .virtual → p.2.logical.root ≠ logical.root := by
          intro p hp virt eq
          exact distinct.1 (List.mem_map.mpr ⟨p, List.mem_filter.mpr ⟨hp, by simp [virt]⟩, eq⟩)
        rw [paramWrites_other _ _ _ other]
        change (if logical.root = logical.root then t = ty else _) =
          (if logical.root = logical.root then t = ty else _)
        simp
      · change (if logical.root = root then t = ty else _) = _
        rw [ite_eq_right same]
        have sameInput :
            (BindingEvent.after available (⟨logical, .virtual⟩ : MemoryPlace _ t).bindingWrites) root ty =
              available root ty := by
          change (if logical.root = root then t = ty else available root ty) = _
          rw [ite_eq_right same]
        unfold BindingEvent.after at *
        rw [sameInput]
    · exact ih (show VirtualParamDestinations rest from unique) available

private def blockBindingPrefix (block : MemoryBlock lang) (index : Nat) :
    List (BindingEvent language.operands.Ty) :=
  block.params.reverse.flatMap (fun p => p.2.bindingWrites) ++
    (block.body.take index).flatMap (fun op => op.instruction.bindingEvents language.operands.isCopy)

def pointBindings (graph : MemoryGraph lang) (block : MemoryBlock lang) (index : Nat) :
    PlaceId → language.operands.Ty → Prop :=
  letI := language.typeDecidableEq
  BindingEvent.after (fun r t => (r, t) ∈ graph.incomingBindings language.operands.isCopy block.id)
    (blockBindingPrefix block index)

/-- Incoming facts survive block parameter installation when the parameter
list does not define their virtual root. -/
theorem pointBindings_incoming {graph : MemoryGraph lang} {block : MemoryBlock lang} {root ty}
    (incoming : letI := language.typeDecidableEq
      (root, ty) ∈ graph.incomingBindings language.operands.isCopy block.id)
    (other : ∀ p ∈ block.params, p.2.storage = .virtual → p.2.logical.root ≠ root) :
    pointBindings graph block 0 root ty := by
  letI := language.typeDecidableEq
  unfold pointBindings blockBindingPrefix
  simp only [List.take_zero, List.flatMap_nil, List.append_nil]
  rw [paramWrites_other _ _ _ (fun p mem => other p (List.mem_reverse.mp mem))]
  exact incoming

private theorem paramWrites_defines {params : List (Sigma (MemoryPlace language.operands.Ty))}
    (unique : VirtualParamDestinations params) {param} (member : param ∈ params)
    (virtual : param.2.storage = .virtual) (incoming : PlaceId → language.operands.Ty → Prop) :
    letI := language.typeDecidableEq
    BindingEvent.after incoming (params.flatMap fun p => p.2.bindingWrites)
      param.2.logical.root param.1 := by
  letI := language.typeDecidableEq
  induction params generalizing incoming with
  | nil => cases member
  | cons first rest ih =>
    rw [List.flatMap_cons, BindingEvent.after_append]
    have tailUnique : VirtualParamDestinations rest := by
      unfold VirtualParamDestinations at unique ⊢
      rw [List.filter_cons] at unique
      split at unique
      · exact (List.nodup_cons.mp unique).2
      · exact unique
    rcases List.mem_cons.mp member with rfl | later
    · obtain ⟨ty, ⟨logical, cls⟩⟩ := param
      cases virtual
      have distinct := List.nodup_cons.mp (show (logical.root ::
        ((rest.filter fun p => p.2.storage == .virtual).map (·.2.logical.root))).Nodup from unique)
      have other : ∀ p ∈ rest, p.2.storage = .virtual → p.2.logical.root ≠ logical.root := by
        intro p mem cls eq
        exact distinct.1 (List.mem_map.mpr ⟨p, List.mem_filter.mpr ⟨mem, by simp [cls]⟩, eq⟩)
      rw [paramWrites_other _ _ _ other]
      change if logical.root = logical.root then ty = ty else _
      simp
    · exact ih tailUnique later _

/-- A virtual parameter is bound at the first instruction of its block. -/
theorem pointBindings_param {graph : MemoryGraph lang} {block : MemoryBlock lang}
    (unique : VirtualParamDestinations block.params)
    {param} (member : param ∈ block.params) (virtual : param.2.storage = .virtual) :
    pointBindings graph block 0 param.2.logical.root param.1 := by
  letI := language.typeDecidableEq
  unfold pointBindings blockBindingPrefix
  simp only [List.take_zero, List.flatMap_nil, List.append_nil, paramWrites_reverse unique]
  exact paramWrites_defines unique member virtual _

/-- A successful parameter batch provides a load for each virtual destination.
The checked uniqueness prevents a later parameter from replacing its value. -/
theorem loadVirtualParam {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {params values ceiling}
    (writes : memory.WriteParams params values q next false ceiling)
    (whole : WholeVirtual params) (unique : VirtualParamDestinations params)
    {param} (member : param ∈ params) (virtual : param.2.storage = .virtual) :
    ∃ value, memory.loadValue next (ty := param.1) ⟨⟨param.2.logical.root, []⟩, .virtual⟩ = some value := by
  letI := language.typeDecidableEq
  have empty : BindingsBacked memory q (fun _ _ => False) := fun _ _ h => h.elim
  obtain ⟨_, post⟩ := writeParams_backed writes whole empty
  obtain ⟨declared, classified, backing⟩ := post param.2.logical.root param.1
    (paramWrites_defines unique member virtual _)
  exact backing.load declared classified

private theorem pointBindings_succ {graph : MemoryGraph lang} {block : MemoryBlock lang}
    {pc op} (fetch : block.body[pc]? = some op) :
    letI := language.typeDecidableEq
    pointBindings graph block (pc + 1) =
      BindingEvent.after (pointBindings graph block pc) (op.instruction.bindingEvents language.operands.isCopy) := by
  letI := language.typeDecidableEq
  simp only [pointBindings, blockBindingPrefix, List.take_add_one, fetch, Option.toList_some,
    List.flatMap_append, List.flatMap_cons, List.flatMap_nil, List.append_nil, ← List.append_assoc,
    BindingEvent.after_append]

private theorem function_at {memory : Memory lang profile} {fn graph}
    (found : memory.graphAt fn = some graph) :
    ∃ locals, (fn, locals, graph) ∈ memory.functions := by
  obtain ⟨⟨locals, g⟩, lookup, eq⟩ := Option.map_eq_some_iff.mp found
  cases eq
  exact ⟨locals, AList.lookup_mem lookup⟩

private theorem foundBlock_mem {graph : MemoryGraph lang} {id block}
    (found : graph.blocks.find? (·.id == id) = some block) :
    block ∈ graph.blocks.toList ∧ block.id = id := by
  exact ⟨by simpa using Array.mem_of_find?_eq_some found, beq_iff_eq.mp (Array.find?_some (p := fun b : MemoryBlock lang => b.id == id) found)⟩

private theorem block_bindingStart {graph : MemoryGraph lang} {entry : MemoryBlock lang}
    (fetch : graph.blocks.find? (·.id == graph.entry) = some entry) :
    entry.id ∈ graph.bindingStarts := by
  obtain ⟨member, id⟩ := foundBlock_mem fetch
  unfold MemoryGraph.bindingStarts cfgBindingStarts
  dsimp only
  split
  · simp [id]
  · exact List.mem_filter.mpr ⟨List.mem_map.mpr ⟨entry, member, rfl⟩, by simp [id]⟩

private theorem block_whole {memory : Memory lang profile} {fn graph id} {block : MemoryBlock lang}
    (wf : memory.VirtualPlacesWhole) (function : memory.graphAt fn = some graph)
    (found : graph.blocks.find? (·.id == id) = some block) :
    WholeVirtual block.promotionPlaces := by
  obtain ⟨_, member⟩ := function_at function
  exact wf _ member _ (foundBlock_mem found).1

private theorem block_params_whole {block : MemoryBlock lang}
    (whole : WholeVirtual block.promotionPlaces) : WholeVirtual block.params :=
  fun p member => whole p (List.mem_append_left _ (List.mem_append_left _ member))

private theorem block_inst_whole {block : MemoryBlock lang} {op}
    (whole : WholeVirtual block.promotionPlaces) (member : op ∈ block.body) :
    WholeVirtual op.instruction.promotionPlaces :=
  fun p place => whole p (List.mem_append_left _ (List.mem_append_right _
    (List.mem_flatMap.mpr ⟨op, member, place⟩)))

private theorem written_blockEntry {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {graph : MemoryGraph lang} {block : MemoryBlock lang}
    {vals} (promoted : memory.VirtualParamsWF) (whole : memory.VirtualPlacesWhole)
    (function : memory.graphAt q.frame = some graph)
    (found : graph.blocks.find? (·.id == q.block) = some block)
    (writes : memory.ParamOutcome block.params vals q next false)
    (incoming : BindingsBacked memory q
      (letI := language.typeDecidableEq
       fun r t => (r,t) ∈ graph.incomingBindings language.operands.isCopy block.id)) :
    SameCursor q next ∧ BindingsBacked memory next (pointBindings graph block 0) := by
  letI := language.typeDecidableEq
  obtain ⟨_, inFunctions⟩ := function_at function
  have unique := promoted _ inFunctions _ (foundBlock_mem found).1
  obtain ⟨cursor, post⟩ := writeParams_backed (show memory.WriteParams _ _ _ _ false from writes)
    (block_params_whole (block_whole whole function found)) incoming
  refine ⟨cursor, ?_⟩
  unfold pointBindings blockBindingPrefix
  simpa only [List.take_zero, List.flatMap_nil, List.append_nil, paramWrites_reverse unique] using post

private def AtBindingPoint (memory : Memory lang profile) (q : MemoryRegisters language profile) : Prop :=
  ∃ graph block, memory.graphAt q.frame = some graph ∧
    graph.blocks.find? (·.id == q.block) = some block ∧
    q.instruction ≤ block.body.length ∧ BindingsBacked memory q (pointBindings graph block q.instruction)

private theorem graph_binding {memory : Memory lang profile} {fn graph}
    (checked : memory.DefinitelyBound (language := language))
    (found : memory.graphAt fn = some graph) :
    letI := language.typeDecidableEq
    graph.DefinitelyBound language.operands.isCopy := by
  obtain ⟨_, member⟩ := function_at found
  exact checked _ member

private theorem blockAt_of_find {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {graph} {block : MemoryBlock lang}
    (fn : memory.graphAt q.frame = some graph)
    (found : graph.blocks.find? (·.id == q.block) = some block) :
    memory.blockAt q = some block := by
  simp [blockAt, fn, found]

private theorem transfer_binding {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {graph} {block : MemoryBlock lang}
    {edge : CFGEdge (Sigma (MemoryRead _ lang.literal))} {priorEvents}
    (wf : memory.PromotionWF (language := language))
    (function : memory.graphAt q.frame = some graph)
    (member : block ∈ graph.blocks.toList)
    (route : (priorEvents ++ edge.arguments.flatMap (fun p => p.2.bindingEvents), some edge.target) ∈
      block.bindingRoutes language.operands.isCopy)
    (old : letI := language.typeDecidableEq
      BindingsBacked memory q (BindingEvent.after
        (fun r t => (r,t) ∈ graph.incomingBindings language.operands.isCopy block.id) priorEvents))
    (step : memory.Transfer edge q next false) :
    AtBindingPoint memory next ∧ bindingCallers next = bindingCallers q := by
  letI := language.typeDecidableEq
  obtain ⟨values, read, target, eval, found, _, writes⟩ := step
  have atTarget : graph.blocks.find? (·.id == edge.target) = some target := by
    simpa [blockAt, function] using found
  let arrived : MemoryRegisters language profile := {read with block := edge.target, instruction := 0}
  have readFrame := readOperands_frame eval
  have arrivedFunction : memory.graphAt arrived.frame = some graph := by
    simpa only [arrived, readFrame.frame] using function
  have ⟨_, carries⟩ := (graph_binding wf.2.2.1 function).route member route
  have afterReads := old.readOperands eval
  rw [← BindingEvent.after_append] at afterReads
  have arrivedBacked : BindingsBacked memory arrived
      (fun r t => (r,t) ∈ graph.incomingBindings language.operands.isCopy target.id) := by
    intro root ty need
    have id := (foundBlock_mem atTarget).2
    exact afterReads root ty (carries _ rfl root ty (id ▸ need))
  obtain ⟨cursor, backed⟩ := written_blockEntry wf.2.1 wf.2.2.2.1.1
    arrivedFunction atTarget writes arrivedBacked
  have atZero : next.instruction = 0 := cursor.2.2.1
  refine ⟨⟨graph, target, cursor.1.symm ▸ arrivedFunction, cursor.2.1.symm ▸ atTarget,
    atZero.symm ▸ Nat.zero_le _, atZero.symm ▸ backed⟩, ?_⟩
  exact cursor.bindings.trans (congrArg (List.map _) readFrame.callers)

private theorem control_transfer_binding {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {graph} {block : MemoryBlock lang}
    (wf : memory.PromotionWF (language := language))
    (function : memory.graphAt q.frame = some graph)
    (member : block ∈ graph.blocks.toList)
    (pc : q.instruction = block.body.length)
    (old : BindingsBacked memory q (pointBindings graph block q.instruction))
    (nonreturn : ∀ value, block.ending ≠ .ret value)
    (step : memory.ControlStep q next block.ending false) :
    AtBindingPoint memory next ∧ bindingCallers next = bindingCallers q := by
  letI := language.typeDecidableEq
  rw [pc] at old
  let events := blockBindingPrefix (language := language) block block.body.length
  cases ending : block.ending with
  | jump edge =>
    refine transfer_binding wf function member (edge := edge) (priorEvents := events) ?_ old ?_
    · simp [events, blockBindingPrefix, MemoryBlock.bindingRoutes, ending]
    · simpa only [ending, ControlStep] using step
  | branch test yes no =>
    rw [ending] at step
    obtain ⟨value, read, flag, eval, tested, transfer⟩ := step
    let edge := if flag then yes else no
    have frame := readValue_frame eval
    have backed := old.readValue eval
    change BindingsBacked memory read (BindingEvent.after
      (BindingEvent.after (fun r t => (r,t) ∈ graph.incomingBindings language.operands.isCopy block.id)
        events) test.bindingEvents) at backed
    rw [← BindingEvent.after_append] at backed
    obtain ⟨point, callers⟩ := transfer_binding wf (frame.frame.symm ▸ function) member
      (priorEvents := events ++ test.bindingEvents) (edge := edge) (q := read) (by
        cases flag <;> simp [events, blockBindingPrefix, MemoryBlock.bindingRoutes, ending, edge])
      backed transfer
    exact ⟨point, callers.trans (congrArg (List.map _) frame.callers)⟩
  | ret value => exact (nonreturn value ending).elim
  | trap | invalid => simp_all [ControlStep]

private def frameState (frame : MemoryFrame language.operands.Val) : MemoryRegisters language profile :=
  {toMemoryFrame := frame, bytes := Mem.Memory.empty}

private def SuspendedBinding (memory : Memory lang profile)
    (continuation : MemoryContinuation language.operands.Ty language.operands.Val) : Prop :=
  letI := language.typeDecidableEq
  let saved := continuation.caller
  ∃ graph block index callee args checks, memory.graphAt saved.frame = some graph ∧
    graph.blocks.find? (·.id == saved.block) = some block ∧
    saved.instruction = index + 1 ∧
    (∃ located, block.body[index]? = some located ∧
      located.instruction = .call callee continuation.destination args checks) ∧
    BindingsBacked memory (frameState saved) (BindingEvent.after
      (pointBindings graph block index) (args.flatMap fun op => op.2.bindingEvents))

private def CallersBacked (memory : Memory lang profile) (q : MemoryRegisters language profile) : Prop :=
  ∀ caller ∈ bindingCallers q, SuspendedBinding memory caller

private theorem call_binding {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {graph} {block : MemoryBlock lang}
    {op callee dst args checks}
    (wf : memory.PromotionWF (language := language))
    (function : memory.graphAt q.frame = some graph)
    (found : graph.blocks.find? (·.id == q.block) = some block)
    (pc : block.body[q.instruction]? = some op)
    (inst : op.instruction = .call callee dst args checks)
    (old : BindingsBacked memory q (pointBindings graph block q.instruction))
    (stack : CallersBacked memory q)
    (step : memory.Call callee dst args q next false) :
    AtBindingPoint memory next ∧ CallersBacked memory next := by
  letI := language.typeDecidableEq
  obtain ⟨values, read, calleeGraph, entry, eval, fn, entryFound, _, write⟩ := step
  let caller : MemoryContinuation language.operands.Ty language.operands.Val :=
    ⟨{read.advance.toMemoryFrame with zeroValues := []}, dst⟩
  let calleeStart : MemoryRegisters language profile :=
    { toMemoryFrame := ⟨callee, calleeGraph.entry, 0, [], [], [], [], [], [], []⟩
      bytes := read.bytes
      ownership := read.ownership
      nextAddressId := read.nextAddressId
      effects := read.effects
      callers := ⟨read.advance.toMemoryFrame, dst⟩ :: read.callers }
  have empty := (graph_binding wf.2.2.1 fn).start_empty (block_bindingStart entryFound)
  have noIncoming : BindingsBacked memory calleeStart
      (fun r t => (r,t) ∈ calleeGraph.incomingBindings language.operands.isCopy entry.id) := by
    simp [BindingsBacked, empty]
  obtain ⟨cursor, backed⟩ := written_blockEntry wf.2.1 wf.2.2.2.1.1
    (q := calleeStart) fn entryFound write noIncoming
  have atZero : next.instruction = 0 := cursor.2.2.1
  refine ⟨⟨calleeGraph, entry, cursor.1.symm ▸ fn, cursor.2.1.symm ▸ entryFound,
    atZero.symm ▸ Nat.zero_le _, atZero.symm ▸ backed⟩, ?_⟩
  have frame := readOperands_frame eval
  intro saved member
  rw [cursor.bindings] at member
  change saved ∈ caller :: bindingCallers read at member
  rcases List.mem_cons.mp member with rfl | rest
  · have backed := old.readOperands eval
    exact ⟨graph, block, q.instruction, callee, args, checks,
      frame.frame.symm ▸ function, frame.block.symm ▸ found,
      congrArg (· + 1) frame.instruction, ⟨op, pc, inst⟩, backed⟩
  · apply stack saved
    have same : bindingCallers read = bindingCallers q := congrArg (List.map _) frame.callers
    exact same ▸ rest

private theorem return_binding {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {operand}
    (whole : memory.VirtualPlacesWhole)
    (stack : CallersBacked memory q)
    (step : memory.Return operand q next false) :
    AtBindingPoint memory next ∧ CallersBacked memory next := by
  letI := language.typeDecidableEq
  obtain ⟨caller, rest, values, read, ended, callers, eval, cleanup, types, writes⟩ := step
  let saved : MemoryContinuation language.operands.Ty language.operands.Val :=
    {caller with caller := {caller.caller with zeroValues := []}}
  have hstack : bindingCallers q = saved :: rest.map
      (fun c => {c with caller := {c.caller with zeroValues := []}}) := by
    simp [bindingCallers, callers, saved]
  obtain ⟨graph, block, index, callee, args, checks, function, found, pc,
    ⟨located, fetch, instruction⟩, backed⟩ := stack saved (hstack.symm ▸ .head _)
  let restored : MemoryRegisters language profile :=
    { toMemoryFrame := caller.caller
      bytes := ended.bytes
      callers := rest
      effects := ended.effects
      ownership := ended.ownership
      nextAddressId := ended.nextAddressId }
  have wholeInst := block_inst_whole (block_whole whole function found)
    (List.mem_of_getElem? fetch)
  have wholeDest : WholeVirtual caller.destination.toList := by
    rw [instruction] at wholeInst
    exact fun p member => wholeInst p (List.mem_append_left _ member)
  obtain ⟨cursor, post⟩ := writeParams_backed
    (show memory.WriteParams _ _ restored next false from writes) wholeDest backed
  have successor : pointBindings graph block next.instruction =
      BindingEvent.after (BindingEvent.after (pointBindings graph block index)
        (args.flatMap fun op => op.2.bindingEvents))
        (caller.destination.toList.flatMap fun p => p.2.bindingWrites) := by
    rw [cursor.2.2.1]
    change pointBindings graph block saved.caller.instruction = _
    rw [pc, pointBindings_succ fetch, instruction, MemoryInst.bindingEvents, BindingEvent.after_append]
  refine ⟨⟨graph, block, cursor.1.symm ▸ function, cursor.2.1.symm ▸ found, ?_, successor.symm ▸ post⟩, ?_⟩
  · exact ((cursor.2.2.1.trans pc).symm ▸ Nat.succ_le_of_lt
      (List.getElem?_eq_some_iff.mp fetch).choose)
  · intro c hc
    apply stack c
    rw [hstack]
    have tail : c ∈ bindingCallers restored := cursor.bindings ▸ hc
    exact .tail _ tail

private def BindingInvariant (memory : Memory lang profile) (q : MemoryRegisters language profile) : Prop :=
  (∀ graph block, memory.graphAt q.frame = some graph →
    graph.blocks.find? (·.id == q.block) = some block → q.instruction ≤ block.body.length →
    BindingsBacked memory q (pointBindings graph block q.instruction)) ∧ CallersBacked memory q

private theorem AtBindingPoint.backed {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (point : AtBindingPoint memory q) {graph block}
    (function : memory.graphAt q.frame = some graph)
    (found : graph.blocks.find? (·.id == q.block) = some block) :
    BindingsBacked memory q (pointBindings graph block q.instruction) := by
  obtain ⟨_, _, fn, fetch, _, backed⟩ := point
  cases Option.some.inj (fn.symm.trans function)
  cases Option.some.inj (fetch.symm.trans found)
  exact backed

private theorem binding_initial {memory : Memory lang profile}
    (wf : memory.PromotionWF (language := language)) :
    BindingInvariant memory (memory.entryState (language := language)) := by
  letI := language.typeDecidableEq
  constructor
  · intro graph block fn found within
    change memory.graphAt memory.entry = some graph at fn
    have label : (memory.entryState (language := language)).block = graph.entry := by
      simp [Memory.entryState, fn]
    rw [label] at found
    have pc : (memory.entryState (language := language)).instruction =
        if block.params = [] then 0 else block.body.length + 1 := by
      simp [Memory.entryState, fn, found]
    have empty : block.params = [] := by
      by_cases yes : block.params = []
      · exact yes
      · rw [pc, ite_eq_right yes] at within
        omega
    have incoming := (graph_binding wf.2.2.1 fn).start_empty (block_bindingStart found)
    rw [pc, ite_eq_left empty]
    intro root ty bound
    simp [pointBindings, blockBindingPrefix, empty, incoming, BindingEvent.after, BindingEvent.scanFact] at bound
  · intro caller h
    cases h

private theorem binding_step {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    (wf : memory.PromotionWF (language := language))
    (old : BindingInvariant memory q) (step : memory.Step q next) :
    BindingInvariant memory next := by
  unfold Step at step
  split at step
  · contradiction
  split at step
  · obtain ⟨rfl, _, _⟩ := step
    exact old
  obtain ⟨block, atBlock, body⟩ := step
  cases fn : memory.graphAt q.frame with
  | none => simp [blockAt, fn] at atBlock
  | some graph =>
    have found : graph.blocks.find? (·.id == q.block) = some block := by
      simpa [blockAt, fn] using atBlock
    have nextPoint : AtBindingPoint memory next ∧ CallersBacked memory next := by
      cases pc : block.body[q.instruction]? with
      | some op =>
        rw [pc] at body
        change memory.InstructionStep q next false op.instruction false at body
        have inside := (List.getElem?_eq_some_iff.mp pc).choose
        have backed := old.1 graph block fn found (Nat.le_of_lt inside)
        cases inst : op.instruction with
        | call callee dst args checks =>
          rw [inst] at body
          exact call_binding wf fn found pc inst backed old.2 (show _ ∧ _ from body).2
        | _ =>
          all_goals
            have whole := block_inst_whole (block_whole wf.2.2.2.1.1 fn found) (List.mem_of_getElem? pc)
            have noncall : ∀ callee dst args checks, op.instruction ≠ .call callee dst args checks := by
              intro callee dst args checks h
              rw [inst] at h
              cases h
            obtain ⟨frame, label, nextPC, stack, post⟩ := step_bindings backed whole noncall body
            refine ⟨⟨graph, block, frame.symm ▸ fn, label.symm ▸ found, ?_, ?_⟩, ?_⟩
            · rw [nextPC]
              exact inside
            · rw [nextPC, pointBindings_succ pc]
              exact post
            · intro caller member
              exact old.2 caller (stack ▸ member)
      | none =>
        rw [pc] at body
        obtain ⟨index, control⟩ := body
        cases ending : block.ending with
        | ret operand =>
          rw [ending] at control
          exact return_binding wf.2.2.2.1.1 old.2 control
        | _ =>
          all_goals
            have nonreturn : ∀ value, block.ending ≠ .ret value := by
              intro value h
              rw [ending] at h
              cases h
            obtain ⟨point, stack⟩ := control_transfer_binding wf fn (foundBlock_mem found).1 index
              (old.1 graph block fn found (Nat.le_of_eq index)) nonreturn control
            exact ⟨point, fun saved member => old.2 saved (stack ▸ member)⟩
    exact ⟨fun _ _ fn found _ => nextPoint.1.backed fn found, nextPoint.2⟩

private theorem binding_reached {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (wf : memory.PromotionWF (language := language))
    (reached : (Memory.Execution (language := language)).finite memory q) :
    BindingInvariant memory q := by
  apply Concrete.Memory.finite_invariant (Memory.Execution (language := language)) memory
    (BindingInvariant memory) _ _ reached
  · intro q initial
    exact (Memory.execution_initial_iff.mp initial).symm ▸ binding_initial wf
  · intro q next old tick
    exact binding_step wf old (Memory.execution_step_iff.mp tick)

/-- The checked incoming facts, followed by block parameters and the executed
instruction prefix, describe initialized virtual roots at every reached instruction point. -/
theorem definitelyBound_reached {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (wf : memory.PromotionWF (language := language))
    (reached : (Memory.Execution (language := language)).finite memory q)
    {graph block} (function : memory.graphAt q.frame = some graph)
    (found : graph.blocks.find? (·.id == q.block) = some block)
    (within : q.instruction ≤ block.body.length)
    {root ty} (bound : pointBindings graph block q.instruction root ty) :
    ∃ value, memory.loadValue q (ty := ty) ⟨⟨root, []⟩, .virtual⟩ = some value :=
  let facts := (binding_reached wf reached).1 graph block function found within root ty bound
  facts.2.2.load facts.1 facts.2.1

/-- At the end of a reached jump block, every typed capture demanded by the
destination or the edge argument reads has a value in the original state. -/
theorem definitelyBound_jump {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (wf : memory.PromotionWF (language := language))
    (reached : (Memory.Execution (language := language)).finite memory q)
    {graph block edge} (function : memory.graphAt q.frame = some graph)
    (found : graph.blocks.find? (·.id == q.block) = some block)
    (pc : q.instruction = block.body.length)
    (jump : block.ending = .jump edge) {root ty}
    (needed : letI := language.typeDecidableEq
      (root, ty) ∈ graph.incomingBindings language.operands.isCopy edge.target ∨
      .read root ty ∈ edge.arguments.flatMap (fun a => a.2.bindingEvents)) :
    memory.rootType q.frame root = some ty ∧ memory.classAt q.frame root = some .virtual ∧
    ∃ value, memory.loadValue q (ty := ty) ⟨⟨root, []⟩, .virtual⟩ = some value := by
  letI := language.typeDecidableEq
  have bound : pointBindings graph block q.instruction root ty := by
    apply (graph_binding wf.2.2.1 function).beforeEdge (foundBlock_mem found).1
      (edge := edge) (priorEvents := blockBindingPrefix block q.instruction) _ needed
    simp [pc, blockBindingPrefix, MemoryBlock.bindingRoutes, jump]
  obtain ⟨declared, storage, backing⟩ := (binding_reached wf reached).1 graph block function found
    (Nat.le_of_eq pc) root ty bound
  exact ⟨declared, storage, backing.load declared storage⟩

/-- The selected branch's captures are available after the actual test
read, including when the test consumes a distinct virtual binding. -/
theorem definitelyBound_branch {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {mode}
    (wf : memory.PromotionWF (language := language))
    (reached : (Memory.Execution (language := language)).finite memory q)
    {graph test yes no} {block : MemoryBlock lang} (function : memory.graphAt q.frame = some graph)
    (found : graph.blocks.find? (·.id == q.block) = some block)
    (pc : q.instruction = block.body.length)
    (branch : block.ending = .branch test yes no)
    (step : memory.ControlStep q next block.ending mode) :
    ∃ value read flag, memory.readValue q test = some (value, read) ∧
      language.operands.test value = some flag ∧ memory.Transfer (if flag then yes else no) read next mode ∧
      letI := language.typeDecidableEq
      let edge := if flag then yes else no
      ∀ root ty, ((root, ty) ∈ graph.incomingBindings language.operands.isCopy edge.target ∨
        .read root ty ∈ edge.arguments.flatMap (fun a => a.2.bindingEvents)) →
        memory.rootType read.frame root = some ty ∧ memory.classAt read.frame root = some .virtual ∧
        ∃ actual, memory.loadValue read (ty := ty) ⟨⟨root, []⟩, .virtual⟩ = some actual := by
  letI := language.typeDecidableEq
  rw [branch] at step
  obtain ⟨value, read, flag, eval, tested, transfer⟩ := step
  refine ⟨value, read, flag, eval, tested, transfer, ?_⟩
  dsimp only
  intro root ty need
  let prior := blockBindingPrefix (language := language) block q.instruction
  have declared := graph_binding wf.2.2.1 function
  have route : ((prior ++ test.bindingEvents) ++
      (if flag then yes else no).arguments.flatMap (fun a => a.2.bindingEvents),
      some (if flag then yes else no).target) ∈ block.bindingRoutes language.operands.isCopy := by
    cases flag <;> simp [prior, pc, blockBindingPrefix, MemoryBlock.bindingRoutes, branch]
  have available := declared.beforeEdge (foundBlock_mem found).1 route need
  rw [BindingEvent.after_append] at available
  have old := (binding_reached wf reached).1 graph block function found (Nat.le_of_eq pc)
  obtain ⟨tyAt, classAt, initialized⟩ := (old.readValue eval) root ty available
  exact ⟨tyAt, classAt, initialized.load tyAt classAt⟩

end Memory
end Concrete.Interfaces
