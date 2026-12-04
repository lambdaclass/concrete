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
Declaration, storage class and liveness are checked by the load separately. -/
def VirtualBacking (q : MemoryRegisters language profile) (root : PlaceId) : Prop :=
  initializedAt q root [] = true ∧ ∃ value, AList.lookup q.virtualValues root = some value

theorem VirtualBacking.load {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {root ty}
    (backing : VirtualBacking q root)
    (declared : memory.rootType q.frame root = some ty)
    (storage : memory.classAt q.frame root = some .virtual)
    (live : root ∈ q.live) :
    ∃ value, memory.loadValue q (ty := ty) ⟨⟨root, []⟩, .virtual⟩ = some value := by
  letI := language.typeDecidableEq
  obtain ⟨init, value, found⟩ := backing
  exact ⟨value, by simp [loadValue, loadBacking, validPlace, declared, storage, live, init, found]⟩

theorem VirtualBacking.of_load {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {root ty value}
    (loaded : memory.loadValue q (ty := ty) ⟨⟨root, []⟩, .virtual⟩ = some value) :
    VirtualBacking q root ∧ root ∈ q.live := by
  unfold loadValue at loaded
  split at loaded
  · rename_i init
    unfold loadBacking at loaded
    split at loaded
    · contradiction
    split at loaded
    · contradiction
    · rename_i live
      exact ⟨⟨init, value, by simpa using loaded⟩, by simpa using live⟩
  · contradiction

theorem VirtualBacking.advance {q : MemoryRegisters language profile} {root} :
    VirtualBacking q.advance root ↔ VirtualBacking q root := Iff.rfl

theorem VirtualBacking.begins {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {place root ceiling}
    (begins : memory.Begins q place next ceiling) :
    VirtualBacking next root ↔ VirtualBacking q root := by
  obtain ⟨_, ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩⟩ := begins
  all_goals rfl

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
    simpa only [VirtualBacking, initializedAt, moved] using old.erase_other different

end Memory
end Concrete.Interfaces
