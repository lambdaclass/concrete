import Concrete.Memory.SSARenamingCheck.Work

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private def argumentEventsSpec {Ty : Type} {Lit : Ty → Type} :
    {types : List Ty} → Args (MemoryRead Ty Lit) types → List (BindingEvent Ty)
  | _, .nil => []
  | _, .cons read rest => read.bindingEvents ++ argumentEventsSpec rest

private def argumentEvents {Ty : Type} {Lit : Ty → Type}
    (site : Occurrence) : {types : List Ty} → (args : Args (MemoryRead Ty Lit) types) →
    CheckM { events : List (BindingEvent Ty) // events = argumentEventsSpec args }
  | _, .nil => pure ⟨[], rfl⟩
  | _, .cons read rest => do
    tick site
    let tail ← argumentEvents site rest
    return ⟨read.bindingEvents ++ tail.val, by rw [tail.property]; rfl⟩

def instructionEvents {Ty : Type} {lang : LoweringLanguage Ty}
    (site : Occurrence) (isCopy : Ty → Bool) : (inst : MemoryInst lang) →
    CheckM { events : List (BindingEvent Ty) // events = inst.bindingEvents isCopy }
  | .op dst _ args _ _ => do
    let reads ← argumentEvents site args
    let events ← meteredAppend site (MemoryPlace.bindingWrites dst) reads.val
    return ⟨events.val, by
      rw [events.property, reads.property]
      simp only [MemoryInst.bindingEvents]
      congr 1
      rename_i opcode types ty operation checks addresses
      clear events reads operation checks addresses dst
      induction args with
      | nil => rfl
      | cons read rest ih =>
        change read.bindingEvents ++ argumentEventsSpec rest = _
        rw [ih]
        rfl⟩
  | .call _ dst args _ => do
    let reads ← meteredFlatMap site (fun p => p.2.bindingEvents) (fun _ => pure ⟨_, rfl⟩) args
    let events ← meteredAppend site (dst.toList.flatMap fun d => MemoryPlace.bindingWrites d.2) reads.val
    return ⟨events.val, by rw [events.property, reads.property]; rfl⟩
  | .destructure (ty := ty) src bindings => do
    let writes ← meteredFlatMap site (fun binding => MemoryPlace.bindingWrites binding.2.2)
      (fun _ => pure ⟨_, rfl⟩) bindings
    let read : MemoryRead Ty lang.literal ty := if isCopy ty then .copy src else .move src
    return ⟨read.bindingEvents ++ writes.val, by rw [writes.property]; rfl⟩
  | .bind dst src => pure ⟨src.bindingEvents ++ MemoryPlace.bindingWrites dst, rfl⟩
  | .assign dst src => pure ⟨src.bindingEvents ++ MemoryPlace.bindingWrites dst, rfl⟩
  | .addWithOverflow _ dst flag lhs rhs =>
    pure ⟨lhs.bindingEvents ++ rhs.bindingEvents ++
      MemoryPlace.bindingWrites dst ++ MemoryPlace.bindingWrites flag, rfl⟩
  | .beginLifetime _ => pure ⟨[], rfl⟩
  | .endLifetime root => pure ⟨[.forget root], rfl⟩

def terminatorEvents {Ty : Type} {lang : LoweringLanguage Ty} :
    MemoryTerm lang → List (BindingEvent Ty)
  | .ret arg => arg.toList.flatMap (fun p => p.2.bindingEvents)
  | .branch test _ _ => test.bindingEvents
  | _ => []

-- Recover the components of the sealed specification by definitional equality.
-- The equations pin the decomposition without depending on generated private names.
structure BindingSpec (Ty : Type) (lang : LoweringLanguage Ty) where
  Node : Type
  nodeEq : DecidableEq Node
  block : BlockId → Node
  closure : List BindingRequirement → List Node
  reqs : MemoryGraph lang → (Ty → Bool) → List BlockId → PlaceId → Ty → List BindingRequirement
  facts : MemoryGraph lang → (Ty → Bool) → List (PlaceId × Ty)

def bindingSpec {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :
    { spec : BindingSpec Ty lang // ∀ graph isCopy id,
      graph.incomingBindings isCopy id = (spec.facts graph isCopy).filter fun fact =>
        @List.contains spec.Node (@instBEqOfDecidableEq _ spec.nodeEq)
          (spec.closure (spec.reqs graph isCopy graph.bindingStarts fact.1 fact.2)) (spec.block id) } := by
  refine' ⟨⟨_, _, _, _, _, _⟩, _⟩
  rotate_left 6
  intro graph isCopy id
  dsimp [MemoryGraph.incomingBindings]
  rfl

/-! ## Binding event rows, computed once per block

The sealed `MemoryGraph.bindingRequirements` evaluates, for every queried fact, the requirements
of every block, and each block's evaluation rebuilds the block's event lists: the parameter
writes and instruction events of its prefix, its terminator's reads and each edge's argument
reads. `BlockRows` holds those lists; `blockRows` computes them once per block, independently of
the fact. `ScanParts.requirements` evaluates a block's requirements from its rows with the
sealed specification's own fact scan, source states and edge transfer, which `scanParts`
recovers by definitional equality (they are private to the sealed module), so
`bindingRequirements_eq_rows` holds by unfolding: every graph's requirements are its rows'. -/

/-- The argument reads of one CFG edge, and its target. -/
structure EdgeRows (Ty : Type) where
  target : BlockId
  events : List (BindingEvent Ty)

/-- The reads of a block's terminator that the requirement scan follows, by terminator shape. -/
inductive EndingRows (Ty : Type) where
  | ret (events : List (BindingEvent Ty))
  | jump (edge : EdgeRows Ty)
  | branch (test : List (BindingEvent Ty)) (yes no : EdgeRows Ty)
  | stop

/-- A block's binding events: its prefix (parameter writes in reverse, then instruction events)
and its ending's reads. -/
structure BlockRows (Ty : Type) where
  id : BlockId
  body : List (BindingEvent Ty)
  ending : EndingRows Ty

def edgeRows {Ty : Type} {Lit : Ty → Type} (edge : CFGEdge (Sigma (MemoryRead Ty Lit))) : EdgeRows Ty :=
  ⟨edge.target, edge.arguments.flatMap fun p => p.2.bindingEvents⟩

/-- The event lists the sealed `MemoryBlock.requirements` builds for `block`. -/
def blockRows {Ty : Type} {lang : LoweringLanguage Ty} (isCopy : Ty → Bool) (block : MemoryBlock lang) :
    BlockRows Ty :=
  ⟨block.id, block.params.reverse.flatMap (fun p => MemoryPlace.bindingWrites p.2) ++
      block.body.flatMap (fun op => op.instruction.bindingEvents isCopy),
    match block.ending with
    | .ret arg => .ret (arg.toList.flatMap fun p => p.2.bindingEvents)
    | .jump edge => .jump (edgeRows edge)
    | .branch test yes no => .branch test.bindingEvents (edgeRows yes) (edgeRows no)
    | .trap .. | .invalid => .stop⟩

/-- The sealed requirement scan's parts: its per-fact source states, the scan of an event list,
and the case split of the edge transfer on a source (inherited, present, absent). -/
structure ScanParts (Ty : Type) where
  Source : Type
  inherited : Source
  scan : BlockId → PlaceId → Ty → List (BindingEvent Ty) → Source → Source × List BindingRequirement
  transferCases : Source → (Unit → List BindingRequirement) → (Unit → List BindingRequirement) →
    (Unit → List BindingRequirement) → List BindingRequirement

/-- A block's requirements for one fact, from the block's rows. The shape is the sealed
`MemoryBlock.requirements`, with each event list read from `rows`. -/
def ScanParts.requirements {Ty : Type} (parts : ScanParts Ty) (rows : BlockRows Ty) (root : PlaceId)
    (ty : Ty) : List BindingRequirement :=
  let scan := parts.scan rows.id root ty
  let (bodyOut, bodyNeeds) := scan rows.body parts.inherited
  let edgeNeeds := fun (out : parts.Source) (edge : EdgeRows Ty) =>
    let (argOut, needs) := scan edge.events out
    needs ++ parts.transferCases argOut (fun _ => [.implies edge.target rows.id]) (fun _ => [])
      (fun _ => [.forbid edge.target])
  bodyNeeds ++ match rows.ending with
    | .ret events => (scan events bodyOut).2
    | .jump edge => edgeNeeds bodyOut edge
    | .branch test yes no =>
      let (out, testNeeds) := scan test bodyOut
      testNeeds ++ edgeNeeds out yes ++ edgeNeeds out no
    | .stop => []

/-- The sealed per-block requirements, which `bindingSpec`'s `reqs` concatenates. -/
private def blockRequirementsPart {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :
    { block : (Ty → Bool) → MemoryBlock lang → PlaceId → Ty → List BindingRequirement //
      ∀ graph isCopy starts root ty,
        (bindingSpec (lang := lang)).val.reqs graph isCopy starts root ty =
          starts.map BindingRequirement.forbid ++
            graph.blocks.toList.flatMap fun b => block isCopy b root ty } := by
  refine' ⟨_, _⟩
  rotate_left
  intro graph isCopy starts root ty
  with_unfolding_all rfl

/-- The sealed scan's parts, pinned by the requirements of a block of each terminator shape.
The transfer is recovered as its case split, since first-order unification meets the sealed
transfer already unfolded. -/
def scanParts {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :
    { parts : ScanParts Ty // ∀ isCopy id params body origins root ty,
      let reqs := fun ending => (blockRequirementsPart (lang := lang)).val isCopy
        ⟨id, params, body, ending, origins⟩ root ty
      let rows := fun ending => parts.requirements
        (blockRows isCopy (⟨id, params, body, ending, origins⟩ : MemoryBlock lang)) root ty
      (∀ arg, reqs (.ret arg) = rows (.ret arg)) ∧
      (∀ edge, reqs (.jump edge) = rows (.jump edge)) ∧
      (∀ test yes no, reqs (.branch test yes no) = rows (.branch test yes no)) ∧
      (∀ kind origin, reqs (.trap kind origin) = rows (.trap kind origin)) ∧
      reqs .invalid = rows .invalid } := by
  refine' ⟨⟨_, _, _, _⟩, _⟩
  rotate_left 4
  intro isCopy id params body origins root ty
  refine ⟨fun _ => ?_, fun _ => ?_, fun _ _ _ => ?_, fun _ _ => ?_, ?_⟩
  · with_unfolding_all exact rfl
  all_goals exact rfl

/-- Every graph's binding requirements for a fact are its blocks' rows' requirements. -/
theorem bindingRequirements_eq_rows {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (graph : MemoryGraph lang) (isCopy : Ty → Bool) (starts : List BlockId) (root : PlaceId) (ty : Ty) :
    (bindingSpec (lang := lang)).val.reqs graph isCopy starts root ty =
      starts.map BindingRequirement.forbid ++
        (graph.blocks.toList.map (blockRows isCopy)).flatMap fun rows =>
          (scanParts (lang := lang)).val.requirements rows root ty := by
  rw [blockRequirementsPart.property, List.flatMap_map]
  congr 1
  congr 1
  funext block
  obtain ⟨id, params, body, ending, origins⟩ := block
  have parts := (scanParts (lang := lang)).property isCopy id params body origins root ty
  cases ending with
  | ret arg => exact parts.1 arg
  | jump edge => exact parts.2.1 edge
  | branch test yes no => exact parts.2.2.1 test yes no
  | trap kind origin => exact parts.2.2.2.1 kind origin
  | invalid => exact parts.2.2.2.2

abbrev BindingNode :=
  (bindingSpec (Ty := EarlyTy) (lang := sliceLoweringLanguage slice0)).val.Node

instance : DecidableEq BindingNode :=
  (bindingSpec (Ty := EarlyTy) (lang := sliceLoweringLanguage slice0)).val.nodeEq

instance : EqualityWork BindingNode where
  charge site node := by
    change CheckM Unit
    cases node with
    | block id => exact EqualityWork.charge site id
    | start | failure => exact pure ()

def bindingBlock (id : BlockId) : BindingNode :=
  (bindingSpec (Ty := EarlyTy) (lang := sliceLoweringLanguage slice0)).val.block id

private def chargeBindingEvent (site : Occurrence) (checkedRoot : PlaceId) (target : EarlyTy) :
    BindingEvent EarlyTy → CheckM Unit
  | .read root ty | .write root ty => do
    EqualityWork.charge site checkedRoot
    EqualityWork.charge site root
    EqualityWork.charge site ty
    EqualityWork.charge site target
  | .forget root => EqualityWork.charge site (checkedRoot, root)

private def chargeBlock {lang : LoweringLanguage EarlyTy} (site : Occurrence) (isCopy : EarlyTy → Bool)
    (root : PlaceId) (target : EarlyTy) (block : MemoryBlock lang) : CheckM Unit := do
  eachRow site (fun (p : Sigma (MemoryPlace EarlyTy)) =>
    eachRow site (chargeBindingEvent site root target) (MemoryPlace.bindingWrites p.2)) block.params
  eachRow site (fun op => do
    let events ← instructionEvents site isCopy op.instruction
    eachRow site (chargeBindingEvent site root target) events.val) block.body
  eachRow site (chargeBindingEvent site root target) (terminatorEvents block.ending)
  eachRow site (fun edge => eachRow site (fun (arg : Sigma (MemoryRead EarlyTy lang.literal)) =>
    eachRow site (chargeBindingEvent site root target) arg.2.bindingEvents) edge.arguments) block.ending.successors

-- The sealed requirement specification is evaluated after the event reservation.
-- Keep this dependency distinct from the code which computes that reservation.
private def evaluateBindingRequirements {lang : LoweringLanguage EarlyTy}
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) : List BindingRequirement :=
  (bindingSpec (lang := lang)).val.reqs graph isCopy roots root ty

/-- Each scanned parameter or operand emits a bounded number of events.
Charge the fact and event types at the sites where binding scans compare them. -/
def bindingRequirementsMetered {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) :
    CheckM { result : List BindingRequirement //
      result = (bindingSpec (lang := lang)).val.reqs graph isCopy roots root ty } := do
  chargeRows site roots
  let blocks ← meteredArrayRows site graph.blocks
  eachRow site (fun block => chargeBlock site isCopy root ty block) blocks.val
  return ⟨evaluateBindingRequirements graph isCopy roots root ty, rfl⟩

/-! ## One reservation per binding query, from one pass per graph

`bindingRequirementsMetered` reserves, for every queried fact, one unit per root and per block,
and walks every block's events (`chargeBlock`) to compare each with the fact. All of it is charged
at one site, so it spends the same as one `chargeCount` (`Spends.eq`) of an amount linear in two
per-fact quantities: the units of comparing the fact's root and of comparing its type. `bindingTally`
collects the rest of that amount from one pass over the graph. `bindingRequirementsCharged`
reserves the same total with `chargeRows` and two `chargeCount`s and reads the requirements from the cached block
rows (`BindingCache`); `bindingRequirementsMetered_eq_charged` proves the two checks equal (same
result, same units, same out-of-budget failure) for every cache of the graph. -/

/-- Units of the equality reservation of a place root. -/
def placeUnits (root : PlaceId) : Nat := root.id.log2 + 1

/-- Units of the equality reservation of a name. -/
def nameUnits (name : ConcreteSpec.Name) : Nat := name.text.utf8ByteSize

/-- Units of the equality reservation of a type: a nominal type compares its declaration. -/
def tyUnits : EarlyTy → Nat
  | .scalar _ => 0
  | .nominal d =>
    nameUnits d.module.package.name + nameUnits d.module.package.version.token +
      (d.module.path.map fun name => 1 + nameUnits name).sum + nameUnits d.name

private theorem spends_charge_place (site : Occurrence) (root : PlaceId) :
    Spends site (EqualityWork.charge site root) (placeUnits root) () :=
  spends_chargeCount site _

private theorem spends_charge_ty (site : Occurrence) (ty : EarlyTy) :
    Spends site (EqualityWork.charge site ty) (tyUnits ty) () := by
  cases ty with
  | scalar _ => exact spends_pure site rfl
  | nominal d =>
    change Spends site (do
      (do
        chargeCount site (nameUnits d.module.package.name)
        chargeCount site (nameUnits d.module.package.version.token)
        eachRow site (fun name => chargeCount site (nameUnits name)) d.module.path)
      chargeCount site (nameUnits d.name)) _ ()
    exact spends_bind (spends_bind (spends_chargeCount site _) (spends_bind
      (spends_chargeCount site _) (spends_eachRow _ _ fun _ _ => spends_chargeCount site _) rfl) rfl)
      (spends_chargeCount site _) (by simp [tyUnits, Nat.add_assoc])

/-- Units an event's reservation spends independently of the fact, the events it compares with
the fact's root, and those that also compare the fact's type. Each field is a total over a list of
event rows, including the row's own unit. -/
structure BindingTally where
  fixed : Nat
  events : Nat
  typed : Nat

instance : Add BindingTally := ⟨fun a b => ⟨a.fixed + b.fixed, a.events + b.events, a.typed + b.typed⟩⟩

/-- Units the tally spends for a fact with root `root` and type `ty`. -/
def BindingTally.units (tally : BindingTally) (root : PlaceId) (ty : EarlyTy) : Nat :=
  tally.fixed + tally.events * placeUnits root + tally.typed * tyUnits ty

private theorem BindingTally.units_add (a b : BindingTally) (root : PlaceId) (ty : EarlyTy) :
    (a + b).units root ty = a.units root ty + b.units root ty := by
  change (a.fixed + b.fixed) + (a.events + b.events) * _ + (a.typed + b.typed) * _ = _
  simp only [BindingTally.units, Nat.add_mul]
  omega

private def eventTally : BindingEvent EarlyTy → BindingTally
  | .read root ty | .write root ty => ⟨placeUnits root + tyUnits ty, 1, 1⟩
  | .forget root => ⟨placeUnits root, 1, 0⟩

/-- `rows` visited by `eachRow`: one unit per row and each row's tally. -/
private def rowsTally {α : Type} (tally : α → BindingTally) : List α → BindingTally
  | [] => ⟨0, 0, 0⟩
  | row :: rest => ⟨1, 0, 0⟩ + tally row + rowsTally tally rest

private theorem spends_eachRow_tally {α : Type} {site : Occurrence} {visit : α → CheckM Unit}
    (tally : α → BindingTally) (root : PlaceId) (ty : EarlyTy) (rows : List α)
    (each : ∀ row ∈ rows, Spends site (visit row) ((tally row).units root ty) ()) :
    Spends site (eachRow site visit rows) ((rowsTally tally rows).units root ty) () := by
  refine (spends_eachRow _ rows each).of_units ?_
  induction rows with
  | nil => simp [rowsTally, BindingTally.units]
  | cons row rest ih =>
    rw [List.map_cons, List.sum_cons, ih fun r member => each r (List.mem_cons_of_mem _ member),
      rowsTally, BindingTally.units_add, BindingTally.units_add]
    simp [BindingTally.units]

private theorem spends_chargeBindingEvent (site : Occurrence) (root : PlaceId) (ty : EarlyTy)
    (event : BindingEvent EarlyTy) :
    Spends site (chargeBindingEvent site root ty event) ((eventTally event).units root ty) () := by
  cases event with
  | read r t | write r t =>
    exact spends_bind (spends_charge_place site root) (spends_bind (spends_charge_place site r)
      (spends_bind (spends_charge_ty site t) (spends_charge_ty site ty) rfl) rfl) rfl
      |>.of_units (by simp [eventTally, BindingTally.units]; omega)
  | forget r =>
    exact spends_bind (spends_charge_place site root) (spends_charge_place site r) rfl
      |>.of_units (by simp [eventTally, BindingTally.units]; omega)

private def argumentCount {Ty : Type} {Lit : Ty → Type} :
    {types : List Ty} → Args (MemoryRead Ty Lit) types → Nat
  | _, .nil => 0
  | _, .cons _ rest => 1 + argumentCount rest

private theorem spends_argumentEvents {Ty : Type} {Lit : Ty → Type} (site : Occurrence) :
    {types : List Ty} → (args : Args (MemoryRead Ty Lit) types) →
    Spends site (argumentEvents site args) (argumentCount args) ⟨argumentEventsSpec args, rfl⟩
  | _, .nil => spends_pure site rfl
  | _, .cons read rest => by
    unfold argumentEvents
    exact spends_bind (spends_tick site) (spends_bind (spends_argumentEvents site rest)
      (spends_pure site rfl) rfl) (by simp [argumentCount])

/-- Units `instructionEvents` spends on an instruction (independent of the queried fact). -/
private def instructionUnits {Ty : Type} {lang : LoweringLanguage Ty} : MemoryInst lang → Nat
  | .op _ _ args _ _ => argumentCount args + (argumentEventsSpec args).length
  | .call _ _ args _ => (args.map fun p => 1 + p.2.bindingEvents.length).sum +
      (args.flatMap fun p => p.2.bindingEvents).length
  | .destructure _ bindings =>
    (bindings.map fun binding => 1 + (MemoryPlace.bindingWrites binding.2.2).length).sum
  | _ => 0

private theorem spends_instructionEvents {Ty : Type} {lang : LoweringLanguage Ty}
    (site : Occurrence) (isCopy : Ty → Bool) (inst : MemoryInst lang) :
    Spends site (instructionEvents site isCopy inst) (instructionUnits inst)
      ⟨inst.bindingEvents isCopy, rfl⟩ := by
  cases inst <;> unfold instructionEvents
  case op =>
    exact spends_bind (spends_argumentEvents site _) (spends_bind (spends_meteredAppend site _ _)
      (spends_pure_eq site _ _) rfl) (by simp [instructionUnits])
  case call =>
    exact spends_bind (spends_meteredFlatMap site _ _) (spends_bind (spends_meteredAppend site _ _)
      (spends_pure_eq site _ _) rfl) (by simp [instructionUnits])
  case destructure =>
    exact spends_bind (spends_meteredFlatMap site _ _) (spends_pure_eq site _ _)
      (by simp [instructionUnits])
  all_goals exact spends_pure_eq site _ _

/-- The tally of `chargeBlock` on `block`: its parameters' writes, its instructions' events and
their construction, its terminator's reads and its edge arguments' reads. -/
private def blockTally {lang : LoweringLanguage EarlyTy} (isCopy : EarlyTy → Bool)
    (block : MemoryBlock lang) : BindingTally :=
  rowsTally (fun (p : Sigma (MemoryPlace EarlyTy)) =>
      rowsTally eventTally (MemoryPlace.bindingWrites p.2)) block.params +
    rowsTally (fun op => ⟨instructionUnits op.instruction, 0, 0⟩ +
      rowsTally eventTally (op.instruction.bindingEvents isCopy)) block.body +
    rowsTally eventTally (terminatorEvents block.ending) +
    rowsTally (fun edge => rowsTally (fun (arg : Sigma (MemoryRead EarlyTy lang.literal)) =>
      rowsTally eventTally arg.2.bindingEvents) edge.arguments) block.ending.successors

private theorem spends_chargeBlock {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (isCopy : EarlyTy → Bool) (root : PlaceId) (ty : EarlyTy) (block : MemoryBlock lang) :
    Spends site (chargeBlock site isCopy root ty block) ((blockTally isCopy block).units root ty) () := by
  have events := fun (rows : List (BindingEvent EarlyTy)) =>
    spends_eachRow_tally eventTally root ty rows fun e _ => spends_chargeBindingEvent site root ty e
  unfold chargeBlock
  refine spends_bind (spends_eachRow_tally (fun (p : Sigma (MemoryPlace EarlyTy)) =>
      rowsTally eventTally (MemoryPlace.bindingWrites p.2)) root ty _ fun p _ => events _)
    (spends_bind (spends_eachRow_tally (fun (op : LocatedOp (MemoryInst lang)) =>
        ⟨instructionUnits op.instruction, 0, 0⟩ + rowsTally eventTally (op.instruction.bindingEvents isCopy))
        root ty _ fun op _ => spends_bind (spends_instructionEvents site isCopy op.instruction) (events _)
          (by rw [BindingTally.units_add]; simp [BindingTally.units]))
    (spends_bind (events _) (spends_eachRow_tally (fun edge => rowsTally
        (fun (arg : Sigma (MemoryRead EarlyTy lang.literal)) => rowsTally eventTally arg.2.bindingEvents)
        edge.arguments) root ty _ fun edge _ =>
      spends_eachRow_tally _ root ty _ fun arg _ => events _) rfl) rfl) ?_
  simp only [blockTally, BindingTally.units_add]
  omega

/-- The fact-independent part of every binding reservation in `graph`, from one pass. -/
def bindingTally {lang : LoweringLanguage EarlyTy} (graph : MemoryGraph lang)
    (isCopy : EarlyTy → Bool) : BindingTally :=
  rowsTally (blockTally isCopy) graph.blocks.toList

/-- A graph's fact-independent binding data: the tally of every reservation and every block's
event rows, each pinned to its definition. -/
structure BindingCache {lang : LoweringLanguage EarlyTy} (graph : MemoryGraph lang)
    (isCopy : EarlyTy → Bool) where
  tally : BindingTally
  rows : List (BlockRows EarlyTy)
  tallyEq : tally = bindingTally graph isCopy
  rowsEq : rows = graph.blocks.toList.map (blockRows isCopy)

/-- One pass over `graph` for its `BindingCache`. -/
def bindingCache {lang : LoweringLanguage EarlyTy} (graph : MemoryGraph lang)
    (isCopy : EarlyTy → Bool) : BindingCache graph isCopy :=
  ⟨bindingTally graph isCopy, graph.blocks.toList.map (blockRows isCopy), rfl, rfl⟩

-- The requirements from the cached rows are evaluated after the cached reservation.
-- Keep this dependency distinct from the code which computes that reservation.
private def evaluateCachedRequirements {lang : LoweringLanguage EarlyTy} {graph : MemoryGraph lang}
    {isCopy : EarlyTy → Bool} (cache : BindingCache graph isCopy) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) : List BindingRequirement :=
  roots.map BindingRequirement.forbid ++ cache.rows.flatMap fun rows =>
    (scanParts (lang := lang)).val.requirements rows root ty

/-- `bindingRequirementsMetered` from `cache`: the reservation charges the roots, then the blocks
and the cached tally each in one `chargeCount`, and the requirements are the cached rows'. -/
def bindingRequirementsCharged {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (cache : BindingCache graph isCopy)
    (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) :
    CheckM { result : List BindingRequirement //
      result = (bindingSpec (lang := lang)).val.reqs graph isCopy roots root ty } := do
  chargeRows site roots
  chargeCount site graph.blocks.size
  chargeCount site (cache.tally.units root ty)
  return ⟨evaluateCachedRequirements cache roots root ty, by
    rw [evaluateCachedRequirements, cache.rowsEq, bindingRequirements_eq_rows]⟩

/-- Reserving from any cache of `graph` spends exactly what the per-block reservation spends,
with the same result and the same out-of-budget failure. -/
theorem bindingRequirementsMetered_eq_charged {lang : LoweringLanguage EarlyTy}
    (site : Occurrence) (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool)
    (cache : BindingCache graph isCopy) (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) :
    bindingRequirementsMetered site graph isCopy roots root ty =
      bindingRequirementsCharged site graph isCopy cache roots root ty := by
  have metered : Spends site (bindingRequirementsMetered site graph isCopy roots root ty)
      (roots.length + graph.blocks.size + (bindingTally graph isCopy).units root ty)
      ⟨evaluateBindingRequirements graph isCopy roots root ty, rfl⟩ := by
    unfold bindingRequirementsMetered
    exact spends_bind (spends_chargeRows site roots) (spends_bind (spends_meteredArrayRows site _)
      (spends_bind (spends_eachRow_tally _ root ty _ fun block _ =>
        spends_chargeBlock site isCopy root ty block) (spends_pure_eq site _ _) rfl) rfl)
      (by simp [bindingTally, Nat.add_assoc])
  refine metered.eq ?_
  unfold bindingRequirementsCharged
  exact spends_bind (spends_chargeRows site roots) (spends_bind (spends_chargeCount site _)
    (spends_bind (spends_chargeCount site _) (spends_pure_eq site _ _) rfl) rfl)
    (by rw [cache.tallyEq, Nat.add_zero, Nat.add_assoc])

end Concrete.Memory.SSARenamingCheck
