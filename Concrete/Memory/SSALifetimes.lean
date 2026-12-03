import Concrete.Memory.Lifetimes

/-! The Memory-to-SSA preflight follows the lifetime of each written root
through the stored CFG. Facts describe liveness, independently of whether
a live slot currently contains an owned value. -/

namespace Concrete.Memory.SSALifetimes

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {Ty : Type} {lang : LoweringLanguage Ty}

/-- An ordinary Memory write needs a live destination. The two results of
checked addition are both ordinary writes in source Memory. -/
def needsLive : MemoryInst lang → List PlaceId
  | .bind dst _ | .assign dst _ | .op dst .. => [dst.logical.root]
  | .addWithOverflow _ dst flag .. => [dst.logical.root, flag.logical.root]
  | _ => []

private def writesRoot (root : PlaceId) (params : List (Sigma (MemoryPlace Ty))) : Bool :=
  params.any (fun p => p.2.logical.root == root)

/-- Facts immediately after a normal instruction or a completed call. -/
private def afterInstruction (root : PlaceId) (live : Bool) : MemoryInst lang → Bool
  | .beginLifetime dst => live || dst == root
  | .endLifetime dst => live && dst != root
  | .destructure _ bindings => live || writesRoot root (bindings.map Prod.snd)
  | .call _ dst .. => live || writesRoot root dst.toList
  | _ => live

private def bodyLive (root : PlaceId) (body : List (LocatedOp (MemoryInst lang))) (live : Bool) : Bool :=
  body.foldl (fun fact op => afterInstruction root fact op.instruction) live

private def bodyChecks (root : PlaceId) : List (LocatedOp (MemoryInst lang)) → Bool → Bool
  | [], _ => true
  | op :: rest, live =>
    (!((needsLive op.instruction).contains root) || live) &&
      bodyChecks root rest (afterInstruction root live op.instruction)

private abbrev Arrival := BlockId × Bool

private def arrivals (graph : MemoryGraph lang) : List Arrival :=
  graph.blocks.toList.flatMap fun block => [(block.id, false), (block.id, true)]

private def nextArrivals (graph : MemoryGraph lang) (root : PlaceId) (key : Arrival) : List Arrival :=
  match graph.blocks.find? (·.id == key.1) with
  | none => []
  | some block =>
    let entryLive := key.2 || writesRoot root block.params
    let outgoing := bodyLive root block.body entryLive
    block.ending.successors.map (fun edge => (edge.target, outgoing))

/-- Skip already expanded facts and spend one unit of fuel per new fact. -/
private def visit (next : Arrival → List Arrival) : Nat → List Arrival → List Arrival → List Arrival
  | 0, _, _ => []
  | fuel + 1, remaining, pending =>
    match pending.dropWhile (· ∉ remaining) with
    | [] => []
    | key :: rest => key :: visit next fuel (remaining.erase key) (next key ++ rest)

private theorem visit_eq (next : Arrival → List Arrival) (remaining pending : List Arrival)
    (fuel : Nat) (enough : remaining.length ≤ fuel) :
    visit next fuel remaining pending = walkEntries next remaining pending := by
  fun_induction walkEntries generalizing fuel with
  | case1 => cases fuel <;> rfl
  | case2 remaining key rest member ih =>
    cases fuel with
    | zero => have := List.length_pos_of_mem member; omega
    | succ fuel =>
      rw [visit]
      have erased : (remaining.erase key).length < remaining.length := by
        rw [List.length_erase_of_mem member]
        have := List.length_pos_of_mem member
        omega
      simp only [List.dropWhile_cons, member, not_true, decide_false, Bool.false_eq_true, ↓reduceIte]
      rw [ih fuel (by omega)]
  | case3 remaining key rest absent ih =>
    cases fuel with
    | zero =>
      exact ih 0 enough
    | succ fuel =>
      simpa only [visit, List.dropWhile_cons, absent, not_false_eq_true, decide_true, ↓reduceIte] using
        ih (fuel + 1) enough

private def reached (graph : MemoryGraph lang) (root : PlaceId) : List Arrival :=
  let domain := arrivals graph
  visit (nextArrivals graph root) domain.length domain [(graph.entry, false)]

private def checkRoot (graph : MemoryGraph lang) (root : PlaceId) : Bool :=
  (reached graph root).all fun (id, incoming) =>
    match graph.blocks.find? (·.id == id) with
    | none => false
    | some block => bodyChecks root block.body (incoming || writesRoot root block.params)

/-- Check the stored Memory bodies before virtual lifetime markers are erased. -/
def check {profile : Profile} (memory : Memory lang profile) : Bool :=
  memory.functions.all fun (_, _, graph) =>
    let roots := graph.blocks.toList.flatMap fun block =>
      block.body.flatMap fun op => needsLive op.instruction
    roots.eraseDups.all (checkRoot graph)

private theorem checkedAt (root : PlaceId) {body : List (LocatedOp (MemoryInst lang))}
    {live idx op} (safe : bodyChecks root body live = true)
    (atOp : body[idx]? = some op) (needed : root ∈ needsLive op.instruction) :
    bodyLive root (body.take idx) live = true := by
  induction body generalizing live idx with
  | nil => cases idx <;> cases atOp
  | cons first rest ih =>
    have both := Bool.and_eq_true_iff.mp safe
    cases idx with
    | zero =>
      cases Option.some.inj atOp
      have member := List.contains_iff_mem.mpr needed
      change live = true
      simpa [member, needed] using both.1
    | succ n =>
      exact ih both.2 atOp

/-- The analysis only assumes empty activation and the writes of the destination
parameter list on each arrival. Its worklist includes all such CFG paths. -/
private inductive Path (graph : MemoryGraph lang) (root : PlaceId) : Arrival → Prop
  | entry : (graph.entry, false) ∈ arrivals graph → Path graph root (graph.entry, false)
  | next {source target} : Path graph root source → target ∈ nextArrivals graph root source →
      target ∈ arrivals graph → Path graph root target

private theorem pathReached {graph : MemoryGraph lang} {root : PlaceId} {key : Arrival}
    (path : Path graph root key) : key ∈ reached graph root := by
  have closed := walkEntries_closed (nextArrivals graph root) (arrivals graph) [(graph.entry, false)]
  unfold reached
  rw [visit_eq _ _ _ _ (Nat.le_refl _)]
  induction path with
  | entry member => exact closed.1 _ (List.mem_cons_self) member
  | next _ step member ih => exact closed.2 _ ih _ step member

private theorem check_path {profile : Profile} {memory : Memory lang profile} (safe : check memory = true)
    {fn locals graph} (inFunction : (fn, locals, graph) ∈ memory.functions)
    {block : MemoryBlock lang} {root incoming idx op}
    (found : graph.blocks.find? (·.id == block.id) = some block)
    (path : Path graph root (block.id, incoming))
    (atOp : block.body[idx]? = some op) (needed : root ∈ needsLive op.instruction) :
    bodyLive root (block.body.take idx) (incoming || writesRoot root block.params) = true := by
  have inBlock := Array.mem_of_find?_eq_some found
  have inBody := List.mem_of_getElem? atOp
  have inRoots : root ∈ graph.blocks.toList.flatMap (fun block =>
      block.body.flatMap (fun op => needsLive op.instruction)) :=
    List.mem_flatMap.mpr ⟨block, by simpa using inBlock, List.mem_flatMap.mpr ⟨op, inBody, needed⟩⟩
  have checked := List.all_eq_true.mp safe (fn, locals, graph) inFunction
  have rootChecked : checkRoot graph root = true :=
    List.all_eq_true.mp checked root (List.mem_eraseDups.mpr inRoots)
  unfold checkRoot at rootChecked
  have bodyChecked := List.all_eq_true.mp rootChecked (block.id, incoming) (pathReached path)
  simp only [found] at bodyChecked
  exact checkedAt root bodyChecked atOp needed

section Execution

variable {language : CoreLanguage} {low : LoweringLanguage language.operands.Ty}
  {profile : Profile} {memory : Memory low profile}
  {q n : MemoryRegisters language profile}

private abbrev Position := FnId × BlockId × Nat

private abbrev FrameShape (Ty : Type) :=
  FnId × BlockId × Nat × List PlaceId × Option (Sigma (MemoryPlace Ty))

private def position (state : MemoryRegisters language profile) : Position :=
  (state.frame, state.block, state.instruction)

private def savedShape (c : MemoryContinuation language.operands.Ty language.operands.Val) :
    FrameShape language.operands.Ty :=
  (c.caller.frame, c.caller.block, c.caller.instruction, c.caller.live, c.destination)

private def stack (state : MemoryRegisters language profile) :=
  state.callers.map savedShape

private structure StateShape (Ty : Type) where
  position : Position
  live : List PlaceId
  suspended : List (FrameShape Ty)

/-- The coordinates and live roots that matter to lifetime analysis. -/
private def shape (state : MemoryRegisters language profile) : StateShape language.operands.Ty :=
  ⟨position state, state.live, stack state⟩

private theorem readShape {ty : language.operands.Ty} {operand : MemoryRead _ low.literal ty} {value}
    (read : memory.readValue q operand = some (value, n)) : shape n = shape q := by
  cases operand with
  | literal lit =>
    rw [Memory.readLiteral_eq] at read
    obtain ⟨_, _, pair⟩ := Option.map_eq_some_iff.mp read
    cases pair
    rfl
  | copy place => rw [((Memory.copyRead_iff ..).mp read).2.2.2]
  | move place =>
    simp only [Memory.readValue, bind, Option.bind] at read
    cases moved : Own.move (memory.ownerView q place.logical.root ty .owned).1
        (memory.ownerView q place.logical.root ty .owned).2 <;>
      cases valueRead : memory.loadValue q place <;> simp only [moved, valueRead] at read <;> try contradiction
    split at read <;> obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj read) <;> rfl

private theorem argsShape {types} {args : Args (MemoryRead _ low.literal) types} {values}
    (read : memory.readArgs args q = some (values, n)) : shape n = shape q := by
  induction args generalizing q n values with
  | nil => cases read; rfl
  | cons operand rest ih =>
    simp only [Memory.readArgs, bind, Option.bind] at read
    split at read
    · contradiction
    · rename_i first f
      obtain ⟨_, _⟩ := first
      dsimp only at read
      split at read
      · contradiction
      · rename_i tail t
        obtain ⟨_, _⟩ := tail
        cases read
        exact (ih t).trans (readShape f)

private theorem operandsShape {args : List (Sigma (MemoryRead _ low.literal))} {values}
    (read : memory.readOperands args q = some (values, n)) : shape n = shape q := by
  induction args generalizing q n values with
  | nil => cases read; rfl
  | cons operand rest ih =>
    obtain ⟨_, operand⟩ := operand
    simp only [Memory.readOperands, bind, Option.bind] at read
    split at read
    · contradiction
    · rename_i first f
      obtain ⟨_, _⟩ := first
      dsimp only at read
      split at read
      · contradiction
      · rename_i tail t
        obtain ⟨_, _⟩ := tail
        cases read
        exact (ih t).trans (readShape f)

private theorem markedShape {ty : language.operands.Ty} (place : MemoryPlace _ ty) (owners : Own.State) :
    shape (Memory.markWritten q place owners) = shape q := by
  unfold Memory.markWritten
  split <;> rfl

private theorem writesShape {ty : language.operands.Ty} {place : MemoryPlace _ ty} {v ceiling}
    (write : memory.Writes q place v n ceiling) :
    shape n = shape q ∧ place.logical.root ∈ q.live := by
  have put := write.2.2.1
  unfold Memory.writeValue at put
  dsimp only at put
  split at put
  · contradiction
  · rename_i live
    simp only [Bool.or_eq_true, Bool.not_eq_true, not_or] at live
    have started : q.live.contains place.logical.root = true := by
      cases h : q.live.contains place.logical.root
      · exact Bool.noConfusion (h ▸ live.1)
      · rfl
    have member := List.contains_iff_mem.mp started
    refine ⟨?_, member⟩
    simp only [bind, Option.bind] at put
    split at put
    · contradiction
    · rename_i owners authorized
      dsimp only at put
      split at put
      · split at put
        · contradiction
        · cases put
          exact markedShape place owners
      · split at put
        · split at put
          · contradiction
          · cases put
            exact markedShape place owners
        · split at put
          · contradiction
          · dsimp only at put
            split at put
            · contradiction
            · dsimp only at put
              split at put
              · contradiction
              · cases put
                exact markedShape place owners

private theorem beginsShape {root ceiling} (begins : memory.Begins q root n ceiling) :
    shape n = ⟨position q, root :: q.live, stack q⟩ := by
  rcases begins.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> rfl

private theorem endsShape {root} (ends : memory.Ends q root n) :
    shape n = ⟨position q, q.live.erase root, stack q⟩ := by
  rcases ends.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> rfl

private theorem paramsLive {params values ceiling} (out : memory.WriteParams params values q n false ceiling)
    (root : PlaceId) :
    n.live.contains root = (q.live.contains root || writesRoot root params) := by
  generalize hex : false = ex at out
  induction out with
  | nil => simp [writesRoot]
  | @cons ty place params value values state started stored next exhausting bound beginWrite write remaining ih =>
    have hStored := congrArg StateShape.live (writesShape write).1
    change stored.live = started.live at hStored
    rw [ih hex, hStored]
    cases live : state.live.contains place.logical.root with
    | false =>
      simp only [live, Bool.false_eq_true, ↓reduceIte] at beginWrite
      have hStarted := congrArg StateShape.live (beginsShape beginWrite)
      change started.live = place.logical.root :: state.live at hStarted
      by_cases eq : root = place.logical.root
      · subst root
        simp [hStarted, writesRoot]
      · have reverse := Ne.symm eq
        simp [hStarted, writesRoot, eq, beq_false_of_ne reverse]
    | true =>
      simp only [live, ↓reduceIte] at beginWrite
      subst started
      by_cases eq : place.logical.root = root
      · subst root
        simp only [writesRoot, List.any_cons, live, Bool.true_or]
      · simp only [writesRoot, List.any_cons, beq_false_of_ne eq, Bool.false_or]
  | exhausted => cases hex

private theorem positionOfShape {a b : MemoryRegisters language profile} (eq : shape a = shape b) :
    position a = position b :=
  congrArg StateShape.position eq

private theorem paramsControl {params values ceiling}
    (out : memory.WriteParams params values q n false ceiling) :
    (position n = position q) ∧ (stack n = stack q) := by
  generalize hex : false = ex at out
  induction out with
  | nil => exact ⟨rfl, rfl⟩
  | @cons ty place params value values state started stored next exhausting bound beginWrite write remaining ih =>
    have writeShape := (writesShape write).1
    have beginControl : (position started = position state) ∧ (stack started = stack state) := by
      cases live : state.live.contains place.logical.root
      · simp only [live, Bool.false_eq_true, ↓reduceIte] at beginWrite
        have beginShape := beginsShape beginWrite
        exact ⟨congrArg StateShape.position beginShape,
          congrArg StateShape.suspended beginShape⟩
      · simp only [live, ↓reduceIte] at beginWrite
        subst started
        exact ⟨rfl, rfl⟩
    exact ⟨(ih hex).1.trans ((positionOfShape writeShape).trans beginControl.1),
      (ih hex).2.trans ((congrArg StateShape.suspended writeShape).trans beginControl.2)⟩
  | exhausted => cases hex

private theorem readLive {ty : language.operands.Ty} {operand : MemoryRead _ low.literal ty} {value}
    (read : memory.readValue q operand = some (value, n)) : n.live = q.live :=
  congrArg StateShape.live (readShape read)

private theorem positionAdvance {a b : MemoryRegisters language profile}
    (eq : position a = position b) : position a.advance = position b.advance :=
  congrArg (fun p => (p.1, p.2.1, p.2.2 + 1)) eq

private theorem addressPositionLive (operands : List (Sigma (MemoryPlace language.operands.Ty))) :
    shape (Memory.prepareAddresses q operands) = shape q := by
  induction operands generalizing q with
  | nil => rfl
  | cons operand rest ih =>
    unfold Memory.prepareAddresses
    rw [List.foldl_cons]
    dsimp only
    split
    · exact ih
    · exact ih

private theorem operationShape (logical : Bool) (store : OperationStore language.operands.Val) :
    shape (Memory.applyOperation q logical store) = shape q := by
  cases logical <;>
    simp only [shape, stack, Memory.applyOperation, List.map_map] <;>
    with_unfolding_all rfl

/-- A non-call step advances the instruction pointer and establishes exactly the
advertised live-root facts, except that ending a root conservatively forgets it. -/
private theorem localStep {inst : MemoryInst low}
    (nonCall : match inst with | .call .. => False | _ => True)
    (step : memory.InstructionStepWith q n false false inst false)
    (root : PlaceId) (known : Bool) (sound : known = true → root ∈ q.live) :
    position n = position q.advance ∧ stack n = stack q ∧
      (afterInstruction root known inst = true → root ∈ n.live) := by
  cases inst with
  | bind dst operand | assign dst operand =>
    obtain ⟨value, afterRead, stored, read, write, rfl⟩ := step
    have same := (writesShape write).1.trans (readShape read)
    exact ⟨positionAdvance (positionOfShape same), congrArg StateShape.suspended same, fun fact =>
      (show stored.live = q.live from congrArg StateShape.live same) ▸ sound fact⟩
  | op dst _ args _ operands =>
    obtain ⟨values, afterRead, _, result, _, changed, stored, read, _, _, _, _, write, rfl⟩ := step
    have same := (writesShape write).1.trans ((operationShape false changed).trans
      ((addressPositionLive operands).trans (argsShape read)))
    exact ⟨positionAdvance (positionOfShape same), congrArg StateShape.suspended same, fun fact =>
      (show stored.live = q.live from congrArg StateShape.live same) ▸ sound fact⟩
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, _, afterLhs, _, afterReads, _, _, stored, l, r, _, _, ⟨mid, first, second⟩, rfl⟩ := step
    have same := (writesShape second).1.trans ((writesShape first).1.trans ((readShape r).trans (readShape l)))
    exact ⟨positionAdvance (positionOfShape same), congrArg StateShape.suspended same, fun fact =>
      (show stored.live = q.live from congrArg StateShape.live same) ▸ sound fact⟩
  | beginLifetime dst =>
    obtain ⟨begun, begins, rfl⟩ := step
    have begunShape := beginsShape begins
    refine ⟨positionAdvance (by
      exact congrArg StateShape.position begunShape), congrArg StateShape.suspended begunShape, ?_⟩
    intro fact
    change root ∈ begun.live
    rw [show begun.live = dst :: q.live from congrArg StateShape.live begunShape]
    rcases Bool.or_eq_true_iff.mp fact with yes | eq
    · exact List.mem_cons_of_mem _ (sound yes)
    · exact List.mem_cons.mpr (.inl (eq_of_beq eq).symm)
  | endLifetime dst =>
    obtain ⟨ended, ends, rfl⟩ := step
    have endedShape := endsShape ends
    refine ⟨positionAdvance (by
      exact congrArg StateShape.position endedShape), congrArg StateShape.suspended endedShape, ?_⟩
    intro fact
    change root ∈ ended.live
    rw [show ended.live = q.live.erase dst from congrArg StateShape.live endedShape]
    have state := Bool.and_eq_true_iff.mp fact
    exact (List.mem_erase_of_ne (Ne.symm (by simpa using state.2))).mpr (sound state.1)
  | destructure src bindings =>
    obtain ⟨_, afterRead, fields, stored, read, _, _, write, rfl⟩ := step
    have readShape := readShape read
    have control := paramsControl write
    refine ⟨positionAdvance (control.1.trans (positionOfShape readShape)),
      control.2.trans (congrArg StateShape.suspended readShape), ?_⟩
    intro fact
    apply List.contains_iff_mem.mp
    change stored.live.contains root = true
    rw [paramsLive write, readLive read]
    rcases Bool.or_eq_true_iff.mp fact with known | needed
    · simp [sound known]
    · simp [needed]
  | call => exact nonCall.elim

private theorem transferLive {edge} (transfer : memory.Transfer edge q n false) (root : PlaceId) :
    ∃ block, memory.blockAt {q with block := edge.target} = some block ∧
      position n = (q.frame, edge.target, 0) ∧ stack n = stack q ∧
      n.live.contains root = (q.live.contains root || writesRoot root block.params) := by
  obtain ⟨values, afterRead, block, reads, found, _, writes⟩ := transfer
  have same := operandsShape reads
  have control := paramsControl writes
  exact ⟨block, found,
    control.1.trans (congrArg (fun fields => (fields.position.1, edge.target, 0)) same),
    control.2.trans (congrArg StateShape.suspended same),
    (paramsLive writes root).trans (by rw [show afterRead.live = q.live from congrArg StateShape.live same])⟩

private theorem callEntryLive {callee dst args}
    (call : memory.Call callee dst args q n false) (root : PlaceId) :
    ∃ graph entry, memory.graphAt callee = some graph ∧
      graph.blocks.find? (·.id == graph.entry) = some entry ∧
      position n = (callee, graph.entry, 0) ∧ n.live.contains root = writesRoot root entry.params ∧
      stack n = (q.frame, q.block, q.instruction + 1, q.live, dst) :: stack q := by
  obtain ⟨values, afterRead, graph, entry, reads, found, entryFound, _, params⟩ := call
  have control := paramsControl params
  exact ⟨graph, entry, found, entryFound, control.1, paramsLive params root,
    control.2.trans (congrArg (fun (s : StateShape language.operands.Ty) =>
      (s.position.1, s.position.2.1, s.position.2.2 + 1, s.live, dst) :: s.suspended)
      (operandsShape reads))⟩

private theorem returnLive {operand} (returned : memory.Return operand q n false) (root : PlaceId) :
    ∃ caller rest, stack q = savedShape caller :: rest ∧ stack n = rest ∧
      position n = (caller.caller.frame, caller.caller.block, caller.caller.instruction) ∧
      n.live.contains root = (caller.caller.live.contains root || writesRoot root caller.destination.toList) := by
  obtain ⟨caller, rest, values, afterRead, ended, callers, _, _, _, params⟩ := returned
  have control := paramsControl params
  exact ⟨caller, rest.map savedShape, congrArg (List.map savedShape) callers, control.2, control.1,
    paramsLive params root⟩

private theorem bodyLive_succ (root : PlaceId) {body : List (LocatedOp (MemoryInst low))}
    {idx op} (found : body[idx]? = some op) (known : Bool) :
    bodyLive root (body.take (idx + 1)) known =
      afterInstruction root (bodyLive root (body.take idx) known) op.instruction := by
  simp [List.take_add_one, found, bodyLive]

private theorem Path.enter {graph : MemoryGraph low} {root : PlaceId} {block}
    (found : graph.blocks.find? (·.id == graph.entry) = some block) :
    Path graph root (block.id, false) := by
  have id : block.id = graph.entry := eq_of_beq (show block.id == graph.entry from Array.find?_some (p := fun (b : MemoryBlock low) => b.id == graph.entry) found)
  rw [id]
  exact .entry (List.mem_flatMap.mpr
    ⟨block, by simpa using Array.mem_of_find?_eq_some found, by rw [id]; exact .head _⟩)

private theorem Path.transfer {graph : MemoryGraph low} {root : PlaceId} {src dst incoming edge}
    (path : Path graph root (src.id, incoming))
    (found : graph.blocks.find? (·.id == src.id) = some src)
    (edgeFrom : edge ∈ src.ending.successors)
    (target : graph.blocks.find? (·.id == edge.target) = some dst) :
    Path graph root (dst.id, bodyLive root src.body (incoming || writesRoot root src.params)) := by
  apply Path.next path
  · simp only [nextArrivals, found]
    have id : dst.id = edge.target := eq_of_beq (show dst.id == edge.target from Array.find?_some (p := fun (b : MemoryBlock low) => b.id == edge.target) target)
    exact List.mem_map.mpr ⟨edge, edgeFrom, Prod.ext id.symm rfl⟩
  · refine List.mem_flatMap.mpr ⟨dst, by simpa using Array.mem_of_find?_eq_some target, ?_⟩
    cases bodyLive root src.body (incoming || writesRoot root src.params)
    · exact .head _
    · exact .tail _ (.head _)

/-- A suspended caller is already at its resume PC. Its pending return
destination contributes a live fact only when the call returns and the
parameter transfer succeeds. -/
private def frameFact (memory : Memory low profile) (root : PlaceId)
    (frame : FrameShape language.operands.Ty) : Prop :=
  let (fn, id, pc, live, pending) := frame
  ∃ graph block incoming,
    memory.graphAt fn = some graph ∧ graph.blocks.find? (·.id == id) = some block ∧
    Path graph root (block.id, incoming) ∧ pc ≤ block.body.length ∧
    (bodyLive root (block.body.take pc) (incoming || writesRoot root block.params) = true →
      root ∈ live ∨ writesRoot root pending.toList = true)

private def activeShape (q : MemoryRegisters language profile) :
    FrameShape language.operands.Ty :=
  (q.frame, q.block, q.instruction, q.live, none)

private def fact (memory : Memory low profile) (root : PlaceId) (q : MemoryRegisters language profile) : Prop :=
  frameFact memory root (activeShape q) ∧ ∀ caller ∈ stack q, frameFact memory root caller


private theorem lookupBlock {graph : MemoryGraph low}
    (lookup : memory.graphAt q.frame = some graph)
    {block : MemoryBlock low} (fetched : memory.blockAt q = some block) :
    graph.blocks.find? (·.id == q.block) = some block := by
  simpa only [Memory.blockAt, lookup, bind, Option.bind] using fetched

private theorem activate (root : PlaceId) {graph block}
    (lookup : memory.graphAt q.frame = some graph)
    (entry : graph.blocks.find? (·.id == graph.entry) = some block)
    (blockId : q.block = graph.entry) (pc : q.instruction = 0)
    (live : writesRoot root block.params = true → root ∈ q.live) :
    frameFact memory root (activeShape q) := by
  refine ⟨graph, block, false, lookup, ?_, Path.enter entry, ?_, ?_⟩
  · simpa only [blockId] using entry
  · simp [pc]
  · simpa [pc, bodyLive] using (fun h => Or.inl (live h) :
      writesRoot root block.params = true → root ∈ q.live ∨ writesRoot root none.toList = true)

private theorem initialFact (root : PlaceId) (initial : memory.Initial q) : fact memory root q := by
  obtain ⟨_, callers, ⟨graph, lookup, blockId⟩, ⟨block, fetched, params⟩, pc, _, _, _, _⟩ := initial
  have entry := lookupBlock lookup fetched
  rw [← blockId] at entry
  refine ⟨activate root lookup entry blockId.symm pc ?_, ?_⟩
  · simp [params, writesRoot]
  · simp [stack, callers]

private theorem activeAt {root : PlaceId} (active : frameFact memory root (activeShape q))
    {block : MemoryBlock low} (fetched : memory.blockAt q = some block) :
    ∃ graph incoming, memory.graphAt q.frame = some graph ∧
      graph.blocks.find? (·.id == q.block) = some block ∧ Path graph root (block.id, incoming) ∧
      (bodyLive root (block.body.take q.instruction) (incoming || writesRoot root block.params) = true →
        root ∈ q.live) := by
  obtain ⟨graph, other, incoming, lookup, found, path, _, sound⟩ := active
  change graph.blocks.find? (·.id == q.block) = some other at found
  cases Option.some.inj (found.symm.trans (lookupBlock lookup fetched))
  exact ⟨graph, incoming, lookup, found, path, fun live =>
    (sound live).resolve_right (by simp [writesRoot])⟩

private theorem localFact {root : PlaceId} (realizes : fact memory root q)
    {block : MemoryBlock low} (fetched : memory.blockAt q = some block)
    {op} (pc : block.body[q.instruction]? = some op)
    (nonCall : match op.instruction with | .call .. => False | _ => True)
    (step : memory.InstructionStepWith q n false false op.instruction false) :
    fact memory root n := by
  obtain ⟨graph, incoming, lookup, found, path, sound⟩ := activeAt realizes.1 fetched
  obtain ⟨coords, callers, live⟩ := localStep nonCall step root _ sound
  obtain ⟨frame, rest⟩ := Prod.mk.inj coords
  obtain ⟨id, idx⟩ := Prod.mk.inj rest
  refine ⟨⟨graph, block, incoming, ?_, ?_, path, ?_, ?_⟩, ?_⟩
  · simpa only [show n.frame = q.frame from frame] using lookup
  · simpa only [show n.block = q.block from id] using found
  · change n.instruction ≤ _
    rw [show n.instruction = q.instruction + 1 from idx]
    exact List.getElem?_eq_some_iff.mp pc |>.1
  · change (bodyLive root (block.body.take n.instruction) _ = true → _)
    rw [show n.instruction = q.instruction + 1 from idx, bodyLive_succ root pc]
    exact fun known => .inl (live known)
  · rw [callers]
    exact realizes.2

private theorem callFact {root : PlaceId} (realizes : fact memory root q)
    {block : MemoryBlock low} (fetched : memory.blockAt q = some block)
    {op} (pc : block.body[q.instruction]? = some op)
    {callee dst args checks} (instruction : op.instruction = .call callee dst args checks)
    (step : memory.Call callee dst args q n false) : fact memory root n := by
  obtain ⟨graph, incoming, lookup, found, path, sound⟩ := activeAt realizes.1 fetched
  obtain ⟨entered, entry, atGraph, entryFound, coords, live, callers⟩ := callEntryLive step root
  obtain ⟨frame, rest⟩ := Prod.mk.inj coords
  obtain ⟨id, idx⟩ := Prod.mk.inj rest
  refine ⟨activate root (by simpa only [show n.frame = callee from frame] using atGraph)
    entryFound id idx (fun known => List.contains_iff_mem.mp (live.trans known)), ?_⟩
  rw [callers]
  intro caller member
  rcases List.mem_cons.mp member with rfl | saved
  · refine ⟨graph, block, incoming, lookup, found, path, (List.getElem?_eq_some_iff.mp pc).1, ?_⟩
    change bodyLive root (block.body.take (q.instruction + 1)) _ = true → _
    rw [bodyLive_succ root pc, instruction]
    exact fun known => (Bool.or_eq_true_iff.mp known).imp sound (fun yes => yes)
  · exact realizes.2 caller saved

private theorem returnFact {root : PlaceId} (realizes : fact memory root q)
    {operand} (step : memory.Return operand q n false) : fact memory root n := by
  obtain ⟨caller, rest, oldStack, newStack, coords, live⟩ := returnLive step root
  have saved := realizes.2 (savedShape caller) (oldStack.symm ▸ List.mem_cons_self)
  obtain ⟨graph, block, incoming, lookup, found, path, pc, sound⟩ := saved
  obtain ⟨frame, restCoords⟩ := Prod.mk.inj coords
  obtain ⟨id, idx⟩ := Prod.mk.inj restCoords
  refine ⟨⟨graph, block, incoming, ?_, ?_, path, ?_, ?_⟩, ?_⟩
  · simpa only [show n.frame = caller.caller.frame from frame] using lookup
  · simpa only [show n.block = caller.caller.block from id] using found
  · change n.instruction ≤ _
    simpa only [show n.instruction = caller.caller.instruction from idx] using pc
  · change bodyLive root (block.body.take n.instruction) _ = true → _
    rw [show n.instruction = caller.caller.instruction from idx]
    intro known
    apply Or.inl
    apply List.contains_iff_mem.mp
    rw [live, Bool.or_eq_true_iff]
    exact (sound known).imp List.contains_iff_mem.mpr (fun yes => yes)
  · intro saved member
    exact realizes.2 saved (oldStack.symm ▸ List.mem_cons_of_mem _ (newStack ▸ member))

private theorem transferFact {root : PlaceId} (realizes : fact memory root q)
    {block : MemoryBlock low} (fetched : memory.blockAt q = some block)
    (pc : q.instruction = block.body.length)
    {edge} (edgeFrom : edge ∈ block.ending.successors) (step : memory.Transfer edge q n false) :
    fact memory root n := by
  obtain ⟨graph, incoming, lookup, found, path, sound⟩ := activeAt realizes.1 fetched
  obtain ⟨target, fetchedTarget, coords, callers, live⟩ := transferLive step root
  obtain ⟨frame, rest⟩ := Prod.mk.inj coords
  obtain ⟨id, idx⟩ := Prod.mk.inj rest
  have targetFound : graph.blocks.find? (·.id == edge.target) = some target := lookupBlock (q := {q with block := edge.target}) lookup fetchedTarget
  have sourceId : block.id = q.block := eq_of_beq
    (Array.find?_some (p := fun (b : MemoryBlock low) => b.id == q.block) found)
  rw [← sourceId] at found
  refine ⟨⟨graph, target, bodyLive root block.body (incoming || writesRoot root block.params),
    ?_, ?_, path.transfer found edgeFrom targetFound, ?_, ?_⟩, ?_⟩
  · simpa only [show n.frame = q.frame from frame] using lookup
  · simpa only [show n.block = edge.target from id] using targetFound
  · change n.instruction ≤ _
    simp [show n.instruction = 0 from idx]
  · change bodyLive root (target.body.take n.instruction) _ = true → _
    simp only [show n.instruction = 0 from idx, List.take_zero, bodyLive, List.foldl_nil]
    intro yes
    apply Or.inl
    apply List.contains_iff_mem.mp
    rw [live, Bool.or_eq_true_iff]
    apply (Bool.or_eq_true_iff.mp yes).imp _ (fun known => known)
    intro known
    apply List.contains_iff_mem.mpr
    apply sound
    simpa only [pc, List.take_length, bodyLive] using known
  · rw [callers]
    exact realizes.2

private theorem stateFact_eq {a b : MemoryRegisters language profile} {root : PlaceId}
    (same : shape a = shape b) : fact memory root a ↔ fact memory root b := by
  have active := congrArg (fun (s : StateShape language.operands.Ty) =>
    ((s.position.1, s.position.2.1, s.position.2.2, s.live, none) : FrameShape language.operands.Ty)) same
  have saved := congrArg StateShape.suspended same
  unfold fact
  rw [show activeShape a = activeShape b from active, show stack a = stack b from saved]

/-- Exhausting steps roll back all tracked facts. Normal steps either advance
the current body, transfer to a block, or update the call stack. -/
private theorem stepFact {root : PlaceId} (before : fact memory root q)
    (step : memory.Step q n) : fact memory root n := by
  unfold Memory.Step at step
  split at step
  · contradiction
  · split at step
    · obtain ⟨rfl, _⟩ := step
      exact (stateFact_eq rfl).mp before
    · obtain ⟨block, fetched, normal⟩ := step
      cases pc : block.body[q.instruction]? with
      | some op =>
        rw [pc] at normal
        dsimp only at normal
        cases instruction : op.instruction with
        | call callee dst args checks =>
          rw [instruction] at normal
          exact callFact before fetched pc instruction normal.2
        | _ => exact localFact before fetched pc (by simp [instruction]) normal
      | none =>
        rw [pc] at normal
        dsimp only at normal
        obtain ⟨atEnd, control⟩ := normal
        cases ending : block.ending with
        | jump edge =>
          rw [ending] at control
          exact transferFact before fetched atEnd (by simp [ending, Terminator.successors]) control
        | branch test yes no =>
          rw [ending] at control
          obtain ⟨value, afterRead, flag, read, _, transfer⟩ := control
          have same := readShape read
          have pos := positionOfShape same
          have found : memory.blockAt afterRead = some block := by
            have frame := (Prod.mk.inj pos).1
            have id := (Prod.mk.inj (Prod.mk.inj pos).2).1
            simpa only [Memory.blockAt, show afterRead.frame = q.frame from frame,
              show afterRead.block = q.block from id] using fetched
          have atEnd' : afterRead.instruction = block.body.length :=
            ((Prod.mk.inj (Prod.mk.inj pos).2).2).trans atEnd
          refine transferFact ((stateFact_eq same).mpr before) found atEnd' ?_ transfer
          cases flag <;> simp [ending, Terminator.successors]
        | ret operand =>
          rw [ending] at control
          exact returnFact before control
        | trap | invalid => simp [ending, Memory.ControlStep] at control

/-- At an instruction reached along an analyzed path, an accepted destination
root is live in a frame that realizes the analysis facts. -/
private theorem checkedDestinationLive (root : PlaceId)
    (admitted : check memory = true) (realizes : fact memory root q)
    {block op} (fetched : memory.blockAt q = some block)
    (pc : block.body[q.instruction]? = some op) (needed : root ∈ needsLive op.instruction) :
    root ∈ q.live := by
  obtain ⟨graph, foundBlock, incoming, atGraph, found, path, _, sound⟩ := realizes.1
  change memory.graphAt q.frame = some graph at atGraph
  change graph.blocks.find? (·.id == q.block) = some foundBlock at found
  have eq : some foundBlock = some block := by
    rw [← fetched, Memory.blockAt, atGraph]
    exact found.symm
  cases Option.some.inj eq
  have inFunction : ∃ locals, (q.frame, locals, graph) ∈ memory.functions := by
    obtain ⟨⟨locals, other⟩, lookedUp, same⟩ := Option.map_eq_some_iff.mp atGraph
    cases same
    exact ⟨locals, AList.lookup_mem lookedUp⟩
  obtain ⟨locals, inFunction⟩ := inFunction
  have id : block.id = q.block := eq_of_beq (show block.id == q.block from Array.find?_some (p := fun (b : MemoryBlock low) => b.id == q.block) found)
  rw [← id] at found
  exact (sound (check_path admitted inFunction found path pc needed)).resolve_right (by simp [writesRoot])

/-- On every finite source execution from an initial activation, all accepted
ordinary destination writes have live roots at their instruction's entry. -/
private theorem check_sound (passes : check memory = true) {start}
    (initial : memory.Initial start) (run : Concrete.Contracts.Steps (fun a b => memory.Step a b) start q)
    {block op} (fetched : memory.blockAt q = some block)
    (pc : block.body[q.instruction]? = some op) {root : PlaceId} (needed : root ∈ needsLive op.instruction) :
    root ∈ q.live := by
  have invariant : fact memory root start := initialFact root initial
  have reached : fact memory root q := by
    clear initial passes fetched pc needed
    induction run with
    | nil => exact invariant
    | cons step _ ih => exact ih (stepFact invariant step)
  exact checkedDestinationLive root passes reached fetched pc needed

private theorem fetchedEntryInitial {block : MemoryBlock low}
    (fetched : memory.blockAt memory.entryState = some block)
    (inBody : (memory.entryState (language := language)).instruction ≤ block.body.length) :
    memory.Initial (memory.entryState (language := language)) := by
  have frame : (memory.entryState (language := language)).frame = memory.entry := rfl
  rcases found : memory.graphAt memory.entry with _ | graph
  · simp [Memory.blockAt, frame, found] at fetched
  · have id : (memory.entryState (language := language)).block = graph.entry := by
      simp [Memory.entryState, found]
    have foundBlock := lookupBlock (show memory.graphAt _ = some graph by rw [frame, found]) fetched
    rw [id] at foundBlock
    have pos : (memory.entryState (language := language)).instruction =
        if block.params.length = 0 then 0 else block.body.length + 1 := by
      simp [Memory.entryState, found, foundBlock]
    have noParams : block.params = [] := by
      rw [pos] at inBody
      split at inBody
      · rename_i length
        exact List.length_eq_zero_iff.mp length
      · omega
    refine ⟨frame, rfl, ⟨graph, frame.symm ▸ found, id.symm⟩, ⟨block, fetched, noParams⟩,
      by simp [pos, noParams], ?_⟩
    repeat constructor

private theorem stepFetched {b : MemoryRegisters language profile} (step : memory.Step q b) :
    ∃ block, memory.blockAt q = some block ∧ q.instruction ≤ block.body.length := by
  have existsOutcome : ∃ next exhausting, memory.StepOutcome q next exhausting := by
    unfold Memory.Step at step
    split at step
    · contradiction
    · split at step
      · obtain ⟨_, next, outcome⟩ := step
        exact ⟨next, true, outcome⟩
      · exact ⟨b, false, step⟩
  obtain ⟨next, exhausting, block, fetched, pc⟩ := existsOutcome
  refine ⟨block, fetched, ?_⟩
  split at pc
  · rename_i _ found
    exact Nat.le_of_lt (List.getElem?_eq_some_iff.mp found).1
  · exact Nat.le_of_eq pc.1

/-- Soundness for the hosted Memory execution, including the initial state and
the suspended callers of a running function. -/
theorem check_execution_sound (passes : check memory = true)
    (reachable : (Memory.Execution (language := language)).finite memory q)
    {block op} (fetched : memory.blockAt q = some block)
    (pc : block.body[q.instruction]? = some op) {root : PlaceId} (needed : root ∈ needsLive op.instruction) :
    root ∈ q.live := by
  obtain ⟨start, initial, steps⟩ := reachable
  have run : Concrete.Contracts.Steps (fun a b => memory.Step a b) start q := by
    clear initial passes fetched pc needed
    induction steps with
    | nil => exact .nil _
    | cons first _ ih => exact .cons (Memory.execution_step_iff.mp first) ih
  obtain rfl := Memory.execution_initial_iff.mp initial
  have initialized : memory.Initial (memory.entryState (language := language)) := by
    generalize startEq : (memory.entryState (language := language)) = start at run
    cases run with
    | nil =>
      subst q
      exact fetchedEntryInitial fetched (Nat.le_of_lt (List.getElem?_eq_some_iff.mp pc).1)
    | cons first _ =>
      subst start
      obtain ⟨_, initialBlock, bound⟩ := stepFetched first
      exact fetchedEntryInitial initialBlock bound
  exact check_sound passes initialized run fetched pc needed

end Execution
end Concrete.Memory.SSALifetimes
