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

/-- The reads of `ending` that the sealed `MemoryBlock.requirements` scans. -/
def endingRows {Ty : Type} {lang : LoweringLanguage Ty} : MemoryTerm lang → EndingRows Ty
  | .ret arg => .ret (arg.toList.flatMap fun p => p.2.bindingEvents)
  | .jump edge => .jump (edgeRows edge)
  | .branch test yes no => .branch test.bindingEvents (edgeRows yes) (edgeRows no)
  | .trap .. | .invalid => .stop

/-- The event lists the sealed `MemoryBlock.requirements` builds for `block`. -/
def blockRows {Ty : Type} {lang : LoweringLanguage Ty} (isCopy : Ty → Bool) (block : MemoryBlock lang) :
    BlockRows Ty :=
  ⟨block.id, block.params.reverse.flatMap (fun p => MemoryPlace.bindingWrites p.2) ++
      block.body.flatMap (fun op => op.instruction.bindingEvents isCopy), endingRows block.ending⟩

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

/-- A binding query on `graph` under `isCopy`: the roots and the fact whose requirements are
evaluated. Each reservation below returns the query it charged, indexed by the graph and `isCopy`
it charged for, and each requirement evaluator takes a query with the same indices as the graph,
or the cache, it evaluates on. A query reserved on one graph therefore does not type-check as a
query of another; every cache of one graph and `isCopy` is equal (`BindingCache` is a
`Subsingleton`). The constructor is public: that an evaluator's query is the value a reservation
returned to the enclosing `bind`, not one built in place, is checked by the metering audit
(`scripts/checks/compiler/ssa_metering.lean`). -/
structure BindingQuery {lang : LoweringLanguage EarlyTy} (graph : MemoryGraph lang)
    (isCopy : EarlyTy → Bool) where
  roots : List BlockId
  root : PlaceId
  ty : EarlyTy

/-- The sealed requirement specification, evaluated for a reserved query. -/
private def evaluateBindingRequirements {lang : LoweringLanguage EarlyTy}
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (query : BindingQuery graph isCopy) :
    List BindingRequirement :=
  (bindingSpec (lang := lang)).val.reqs graph isCopy query.roots query.root query.ty

/-- The reference reservation of a query: one unit per root and per block, and every block's
events compared with the fact. Returns the query it charged. -/
def reserveBlocks {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) :
    CheckM { query : BindingQuery graph isCopy // query = ⟨roots, root, ty⟩ } := do
  chargeRows site roots
  let blocks ← meteredArrayRows site graph.blocks
  eachRow site (fun block => chargeBlock site isCopy root ty block) blocks.val
  return ⟨⟨roots, root, ty⟩, rfl⟩

/-- Each scanned parameter or operand emits a bounded number of events.
Charge the fact and event types at the sites where binding scans compare them. -/
def bindingRequirementsMetered {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) :
    CheckM { result : List BindingRequirement //
      result = (bindingSpec (lang := lang)).val.reqs graph isCopy roots root ty } := do
  let query ← reserveBlocks site graph isCopy roots root ty
  return ⟨evaluateBindingRequirements graph isCopy query.val, by rw [query.property]; rfl⟩

/-! ## One reservation per binding query, from one pass per graph

`bindingRequirementsMetered` reserves, for every queried fact, one unit per root and per block,
and walks every block's events (`chargeBlock`) to compare each with the fact. All of it is charged
at one site, so it spends the same as one `chargeCount` (`Spends.eq`) of an amount linear in two
per-fact quantities: the units of comparing the fact's root and of comparing its type. `bindingTally`
is the rest of that amount. `bindingRequirementsFirst` reserves it for the first fact in one pass
that builds every block's event rows and the tally (`BindingCache`);
`bindingRequirementsCharged` reserves the same total for a later fact with `chargeRows` and two
`chargeCount`s and reads the requirements from the cached block rows.
`bindingRequirementsMetered_eq_first` and `bindingRequirementsMetered_eq_charged` (for every cache
of the graph) prove each equal to `bindingRequirementsMetered`: same result, same units, same
out-of-budget failure. -/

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

private theorem rowsTally_units {α : Type} (tally : α → BindingTally) (root : PlaceId) (ty : EarlyTy)
    (rows : List α) :
    (rows.map fun row => 1 + (tally row).units root ty).sum = (rowsTally tally rows).units root ty := by
  induction rows with
  | nil => simp [rowsTally, BindingTally.units]
  | cons row rest ih =>
    rw [List.map_cons, List.sum_cons, ih, rowsTally, BindingTally.units_add, BindingTally.units_add]
    simp [BindingTally.units]

private theorem spends_eachRow_tally {α : Type} {site : Occurrence} {visit : α → CheckM Unit}
    (tally : α → BindingTally) (root : PlaceId) (ty : EarlyTy) (rows : List α)
    (each : ∀ row ∈ rows, Spends site (visit row) ((tally row).units root ty) ()) :
    Spends site (eachRow site visit rows) ((rowsTally tally rows).units root ty) () := by
  exact (spends_eachRow _ rows each).of_units (rowsTally_units tally root ty rows)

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

/-- The tally of an edge's argument reads, as `chargeBlock` visits them. -/
private def edgeTally {Lit : EarlyTy → Type} (edge : CFGEdge (Sigma (MemoryRead EarlyTy Lit))) :
    BindingTally :=
  rowsTally (fun (arg : Sigma (MemoryRead EarlyTy Lit)) => rowsTally eventTally arg.2.bindingEvents)
    edge.arguments

/-- The tally of a terminator's reads and its edges' argument reads. -/
private def endingTally {lang : LoweringLanguage EarlyTy} (ending : MemoryTerm lang) : BindingTally :=
  rowsTally eventTally (terminatorEvents ending) + rowsTally edgeTally ending.successors

/-- The tally of an instruction: the units of building its events, and its events. -/
private def instructionTally {lang : LoweringLanguage EarlyTy} (isCopy : EarlyTy → Bool)
    (op : LocatedOp (MemoryInst lang)) : BindingTally :=
  ⟨instructionUnits op.instruction, 0, 0⟩ + rowsTally eventTally (op.instruction.bindingEvents isCopy)

/-- The tally of `chargeBlock` on `block`: its parameters' writes, its instructions' events and
their construction, its terminator's reads and its edge arguments' reads. -/
private def blockTally {lang : LoweringLanguage EarlyTy} (isCopy : EarlyTy → Bool)
    (block : MemoryBlock lang) : BindingTally :=
  rowsTally (fun (p : Sigma (MemoryPlace EarlyTy)) =>
      rowsTally eventTally (MemoryPlace.bindingWrites p.2)) block.params +
    rowsTally (instructionTally isCopy) block.body + endingTally block.ending

private theorem spends_chargeBlock {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (isCopy : EarlyTy → Bool) (root : PlaceId) (ty : EarlyTy) (block : MemoryBlock lang) :
    Spends site (chargeBlock site isCopy root ty block) ((blockTally isCopy block).units root ty) () := by
  have events := fun (rows : List (BindingEvent EarlyTy)) =>
    spends_eachRow_tally eventTally root ty rows fun e _ => spends_chargeBindingEvent site root ty e
  unfold chargeBlock
  refine spends_bind (spends_eachRow_tally (fun (p : Sigma (MemoryPlace EarlyTy)) =>
      rowsTally eventTally (MemoryPlace.bindingWrites p.2)) root ty _ fun p _ => events _)
    (spends_bind (spends_eachRow_tally (instructionTally isCopy)
        root ty _ fun op _ => spends_bind (spends_instructionEvents site isCopy op.instruction) (events _)
          (by rw [instructionTally, BindingTally.units_add]; simp [BindingTally.units]))
    (spends_bind (events _) (spends_eachRow_tally edgeTally root ty _ fun edge _ =>
      spends_eachRow_tally _ root ty _ fun arg _ => events _) rfl) rfl) ?_
  simp only [blockTally, endingTally, BindingTally.units_add]
  omega

/-- The fact-independent part of every binding reservation in `graph`. -/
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

instance {lang : LoweringLanguage EarlyTy} (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) :
    Subsingleton (BindingCache graph isCopy) :=
  ⟨fun ⟨_, _, tally, rows⟩ ⟨_, _, tally', rows'⟩ => by subst tally rows tally' rows'; rfl⟩

/-- The graph's `BindingCache` by definition: the specification of the cache that
`bindingRequirementsFirst` builds while it reserves. -/
def bindingCache {lang : LoweringLanguage EarlyTy} (graph : MemoryGraph lang)
    (isCopy : EarlyTy → Bool) : BindingCache graph isCopy :=
  ⟨bindingTally graph isCopy, graph.blocks.toList.map (blockRows isCopy), rfl, rfl⟩

/-! ## The first reservation builds the cache

`bindingRequirementsFirst` reserves exactly what `bindingRequirementsMetered` reserves, in one pass
over the graph that builds every event list once and charges each event as it is placed in its
block's rows. The pass returns the rows and the tally together: each event's own units and each
instruction's construction units are the units its charge spent (`measured`), so no amount is
recomputed. The requirements are then evaluated from the rows, the same way later facts evaluate
them from the cache. -/

@[simp] private theorem BindingTally.add_fixed (a b : BindingTally) : (a + b).fixed = a.fixed + b.fixed := rfl
@[simp] private theorem BindingTally.add_events (a b : BindingTally) : (a + b).events = a.events + b.events := rfl
@[simp] private theorem BindingTally.add_typed (a b : BindingTally) : (a + b).typed = a.typed + b.typed := rfl

private theorem BindingTally.eq {a b : BindingTally} (fixed : a.fixed = b.fixed)
    (events : a.events = b.events) (typed : a.typed = b.typed) : a = b := by
  cases a; cases b; simp_all

/-- A row of a pass: its events prepended to the rows built so far, its tally (with the row's
own unit) added to theirs. -/
private def passStep {α : Type} (part : α → List (BindingEvent EarlyTy)) (tally : α → BindingTally)
    (row : α) (acc : List (BindingEvent EarlyTy) × BindingTally) : List (BindingEvent EarlyTy) × BindingTally :=
  (part row ++ acc.1, ⟨1, 0, 0⟩ + tally row + acc.2)

private theorem foldr_passStep {α : Type} (part : α → List (BindingEvent EarlyTy))
    (tally : α → BindingTally) (init : List (BindingEvent EarlyTy)) (rows : List α) :
    rows.foldr (passStep part tally) (init, ⟨0, 0, 0⟩) = (rows.flatMap part ++ init, rowsTally tally rows) := by
  induction rows with
  | nil => rfl
  | cons row rest ih => rw [List.foldr_cons, ih, passStep, List.flatMap_cons, List.append_assoc]; rfl

/-- A row of a pass in reverse: its events prepended, its tally added after the others'. -/
private def passStepLeft {α : Type} (part : α → List (BindingEvent EarlyTy)) (tally : α → BindingTally)
    (acc : List (BindingEvent EarlyTy) × BindingTally) (row : α) : List (BindingEvent EarlyTy) × BindingTally :=
  (part row ++ acc.1, acc.2 + (⟨1, 0, 0⟩ + tally row))

private theorem foldl_passStepLeft {α : Type} (part : α → List (BindingEvent EarlyTy))
    (tally : α → BindingTally) (init : List (BindingEvent EarlyTy)) (start : BindingTally) (rows : List α) :
    rows.foldl (passStepLeft part tally) (init, start) =
      (rows.reverse.flatMap part ++ init, start + rowsTally tally rows) := by
  induction rows generalizing init start with
  | nil => exact Prod.ext rfl (BindingTally.eq (by simp [rowsTally]) (by simp [rowsTally]) (by simp [rowsTally]))
  | cons row rest ih =>
    rw [List.foldl_cons, passStepLeft, ih, List.reverse_cons, List.flatMap_append, List.append_assoc]
    refine Prod.ext (by simp) (BindingTally.eq ?_ ?_ ?_) <;> simp [rowsTally] <;> omega

private theorem spends_charge_own (site : Occurrence) (root : PlaceId) (ty : EarlyTy) :
    Spends site (do EqualityWork.charge site root; EqualityWork.charge site ty)
      (placeUnits root + tyUnits ty) () :=
  spends_bind (spends_charge_place site root) (spends_charge_ty site ty) rfl

/-- `chargeBindingEvent`, also returning the event's tally. The units of the event's own root and
type are the units their charge spent. -/
private def chargeEvent (site : Occurrence) (checkedRoot : PlaceId) (target : EarlyTy) :
    (event : BindingEvent EarlyTy) → CheckM { tally : BindingTally // tally = eventTally event }
  | .read root ty => do
    EqualityWork.charge site checkedRoot
    let own ← measured site (spends_charge_own site root ty)
    EqualityWork.charge site target
    return ⟨⟨own.val.2, 1, 1⟩, by rw [own.property]; rfl⟩
  | .write root ty => do
    EqualityWork.charge site checkedRoot
    let own ← measured site (spends_charge_own site root ty)
    EqualityWork.charge site target
    return ⟨⟨own.val.2, 1, 1⟩, by rw [own.property]; rfl⟩
  | .forget root => do
    EqualityWork.charge site checkedRoot
    let own ← measured site (spends_charge_place site root)
    return ⟨⟨own.val.2, 1, 0⟩, by rw [own.property]; rfl⟩

private theorem spends_chargeEvent (site : Occurrence) (root : PlaceId) (ty : EarlyTy)
    (event : BindingEvent EarlyTy) :
    Spends site (chargeEvent site root ty event) ((eventTally event).units root ty) ⟨eventTally event, rfl⟩ := by
  cases event <;> unfold chargeEvent
  case read r t | write r t =>
    exact spends_bind (spends_charge_place site root) (spends_bind (spends_measured site _)
      (spends_bind (spends_charge_ty site ty) (spends_pure_eq site _ _) rfl) rfl)
      (by simp [eventTally, BindingTally.units]; omega)
  case forget r =>
    exact spends_bind (spends_charge_place site root) (spends_bind (spends_measured site _)
      (spends_pure_eq site _ _) rfl) (by simp [eventTally, BindingTally.units]; omega)

/-- `events ++ acc`, charging each event once as it is placed, and the tally of `events`. -/
private def chargeEvents (site : Occurrence) (checkedRoot : PlaceId) (target : EarlyTy)
    (acc : List (BindingEvent EarlyTy)) (events : List (BindingEvent EarlyTy)) :
    CheckM { pass : List (BindingEvent EarlyTy) × BindingTally //
      pass = (events ++ acc, rowsTally eventTally events) } := do
  let pass ← meteredFoldr site (passStep (fun event => [event]) eventTally) (acc, ⟨0, 0, 0⟩)
    (fun event rest => do
      let tally ← chargeEvent site checkedRoot target event
      return ⟨(event :: rest.1, ⟨1, 0, 0⟩ + tally.val + rest.2), by rw [tally.property]; rfl⟩) events
  return ⟨pass.val, by rw [pass.property, foldr_passStep, List.flatMap_singleton']⟩

private theorem spends_chargeEvents (site : Occurrence) (root : PlaceId) (ty : EarlyTy)
    (acc events : List (BindingEvent EarlyTy)) :
    Spends site (chargeEvents site root ty acc events) ((rowsTally eventTally events).units root ty)
      ⟨(events ++ acc, rowsTally eventTally events), rfl⟩ := by
  unfold chargeEvents
  exact spends_bind (spends_meteredFoldr site _ _ (fun event => (eventTally event).units root ty) events
    fun event _ rest => spends_bind (spends_chargeEvent site root ty event) (spends_pure_eq site _ _) rfl)
    (spends_pure_eq site _ _) (by rw [rowsTally_units, Nat.add_zero])

/-- An edge's rows and tally: its argument reads, each charged once as it is placed. -/
private def edgePass {Lit : EarlyTy → Type} (site : Occurrence) (root : PlaceId) (target : EarlyTy)
    (edge : CFGEdge (Sigma (MemoryRead EarlyTy Lit))) :
    CheckM { pass : EdgeRows EarlyTy × BindingTally // pass = (edgeRows edge, edgeTally edge) } := do
  let args ← meteredFoldr site (passStep (fun (arg : Sigma (MemoryRead EarlyTy Lit)) => arg.2.bindingEvents)
      (fun arg => rowsTally eventTally arg.2.bindingEvents)) ([], ⟨0, 0, 0⟩)
    (fun arg rest => do
      let events ← chargeEvents site root target rest.1 arg.2.bindingEvents
      return ⟨(events.val.1, ⟨1, 0, 0⟩ + events.val.2 + rest.2), by rw [events.property]; rfl⟩)
    edge.arguments
  return ⟨(⟨edge.target, args.val.1⟩, args.val.2), by
    rw [args.property, foldr_passStep, List.append_nil]; rfl⟩

private theorem spends_edgePass {Lit : EarlyTy → Type} (site : Occurrence) (root : PlaceId)
    (ty : EarlyTy) (edge : CFGEdge (Sigma (MemoryRead EarlyTy Lit))) :
    Spends site (edgePass site root ty edge) ((edgeTally edge).units root ty) ⟨(edgeRows edge, edgeTally edge), rfl⟩ := by
  unfold edgePass
  exact spends_bind (spends_meteredFoldr site _ _
    (fun (arg : Sigma (MemoryRead EarlyTy Lit)) => (rowsTally eventTally arg.2.bindingEvents).units root ty)
    edge.arguments fun arg _ rest =>
    spends_bind (spends_chargeEvents site root ty _ _) (spends_pure_eq site _ _) rfl)
    (spends_pure_eq site _ _) (by rw [rowsTally_units, Nat.add_zero]; rfl)

/-- A terminator's rows and tally: its reads, then each edge's argument reads. -/
private def endingPass {lang : LoweringLanguage EarlyTy} (site : Occurrence) (root : PlaceId)
    (target : EarlyTy) : (ending : MemoryTerm lang) →
    CheckM { pass : EndingRows EarlyTy × BindingTally // pass = (endingRows ending, endingTally ending) }
  | .ret arg => do
    let events ← chargeEvents site root target [] (terminatorEvents (.ret arg : MemoryTerm lang))
    return ⟨(.ret events.val.1, events.val.2 + ⟨0, 0, 0⟩), by
      rw [events.property, List.append_nil]; rfl⟩
  | .jump edge => do
    tick site
    let rows ← edgePass site root target edge
    return ⟨(.jump rows.val.1, ⟨0, 0, 0⟩ + (⟨1, 0, 0⟩ + rows.val.2 + ⟨0, 0, 0⟩)), by
      rw [rows.property]; rfl⟩
  | .branch test yes no => do
    let reads ← chargeEvents site root target [] test.bindingEvents
    tick site
    let first ← edgePass site root target yes
    tick site
    let second ← edgePass site root target no
    return ⟨(.branch reads.val.1 first.val.1 second.val.1,
        reads.val.2 + (⟨1, 0, 0⟩ + first.val.2 + (⟨1, 0, 0⟩ + second.val.2 + ⟨0, 0, 0⟩))), by
      rw [reads.property, first.property, second.property, List.append_nil]; rfl⟩
  | .trap .. | .invalid => pure ⟨(.stop, ⟨0, 0, 0⟩ + ⟨0, 0, 0⟩), rfl⟩

private theorem spends_endingPass {lang : LoweringLanguage EarlyTy} (site : Occurrence) (root : PlaceId)
    (ty : EarlyTy) (ending : MemoryTerm lang) :
    Spends site (endingPass site root ty ending) ((endingTally ending).units root ty)
      ⟨(endingRows ending, endingTally ending), rfl⟩ := by
  cases ending <;> unfold endingPass
  case ret arg =>
    exact spends_bind (spends_chargeEvents site root ty _ _) (spends_pure_eq site _ _)
      (by simp only [endingTally, terminatorEvents, Terminator.successors, rowsTally,
        BindingTally.units_add]; simp only [BindingTally.units]; omega)
  case jump edge =>
    exact spends_bind (spends_tick site) (spends_bind (spends_edgePass site root ty edge)
      (spends_pure_eq site _ _) rfl)
      (by simp only [endingTally, terminatorEvents, Terminator.successors, rowsTally,
        BindingTally.units_add]; simp only [BindingTally.units]; omega)
  case branch test yes no =>
    exact spends_bind (spends_chargeEvents site root ty _ _) (spends_bind (spends_tick site)
      (spends_bind (spends_edgePass site root ty yes) (spends_bind (spends_tick site)
        (spends_bind (spends_edgePass site root ty no) (spends_pure_eq site _ _) rfl) rfl) rfl) rfl)
      (by simp only [endingTally, terminatorEvents, Terminator.successors, rowsTally,
        BindingTally.units_add]; simp only [BindingTally.units]; omega)
  all_goals exact (spends_pure site rfl).of_units
                  (by simp only [endingTally, terminatorEvents, Terminator.successors, rowsTally,
                    BindingTally.units_add]; simp only [BindingTally.units]; omega)

/-- A block's rows and tally, building each event list once: the instructions' events (their
construction units measured), the parameters' writes in reverse ahead of them, and the
terminator's. Every event is charged as it is placed. -/
private def blockPass {lang : LoweringLanguage EarlyTy} (site : Occurrence) (isCopy : EarlyTy → Bool)
    (root : PlaceId) (target : EarlyTy) (block : MemoryBlock lang) :
    CheckM { pass : BlockRows EarlyTy × BindingTally // pass = (blockRows isCopy block, blockTally isCopy block) } := do
  let ops ← meteredFoldr site (passStep (fun op : LocatedOp (MemoryInst lang) => op.instruction.bindingEvents isCopy)
      (instructionTally isCopy)) ([], ⟨0, 0, 0⟩)
    (fun op rest => do
      let built ← measured site (spends_instructionEvents site isCopy op.instruction)
      let events ← chargeEvents site root target rest.1 built.val.1.val
      return ⟨(events.val.1, ⟨1, 0, 0⟩ + (⟨built.val.2, 0, 0⟩ + events.val.2) + rest.2), by
        rw [events.property, built.property]; rfl⟩)
    block.body
  let body ← meteredFoldl site (passStepLeft (fun (p : Sigma (MemoryPlace EarlyTy)) => MemoryPlace.bindingWrites p.2)
      (fun p => rowsTally eventTally (MemoryPlace.bindingWrites p.2)))
    (fun rest p => do
      let events ← chargeEvents site root target rest.1 (MemoryPlace.bindingWrites p.2)
      return ⟨(events.val.1, rest.2 + (⟨1, 0, 0⟩ + events.val.2)), by rw [events.property]; rfl⟩)
    (ops.val.1, ⟨0, 0, 0⟩) block.params
  let ending ← endingPass site root target block.ending
  return ⟨(⟨block.id, body.val.1, ending.val.1⟩, body.val.2 + ops.val.2 + ending.val.2), by
    rw [ending.property, body.property, ops.property, foldl_passStepLeft, foldr_passStep, List.append_nil]
    refine Prod.ext rfl (BindingTally.eq ?_ ?_ ?_) <;> simp [blockTally]⟩

private theorem spends_blockPass {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (isCopy : EarlyTy → Bool) (root : PlaceId) (ty : EarlyTy) (block : MemoryBlock lang) :
    Spends site (blockPass site isCopy root ty block) ((blockTally isCopy block).units root ty)
      ⟨(blockRows isCopy block, blockTally isCopy block), rfl⟩ := by
  unfold blockPass
  refine spends_bind (spends_meteredFoldr site _ _ (fun op => (instructionTally isCopy op).units root ty) _
      fun op _ rest => spends_bind (spends_measured site _) (spends_bind (spends_chargeEvents site root ty _ _)
        (spends_pure_eq site _ _) rfl)
        (by rw [instructionTally, BindingTally.units_add]; simp only [BindingTally.units]; omega))
    (spends_bind (spends_meteredFoldl site _
        (fun (p : Sigma (MemoryPlace EarlyTy)) => (rowsTally eventTally (MemoryPlace.bindingWrites p.2)).units root ty)
        _ _ fun p _ rest => spends_bind (spends_chargeEvents site root ty _ _) (spends_pure_eq site _ _) rfl)
      (spends_bind (spends_endingPass site root ty block.ending) (spends_pure_eq site _ _) rfl) rfl) ?_
  rw [rowsTally_units, rowsTally_units]
  simp only [blockTally, BindingTally.units_add]
  omega

private def graphStep {lang : LoweringLanguage EarlyTy} (isCopy : EarlyTy → Bool) (block : MemoryBlock lang)
    (rest : List (BlockRows EarlyTy) × BindingTally) : List (BlockRows EarlyTy) × BindingTally :=
  (blockRows isCopy block :: rest.1, ⟨1, 0, 0⟩ + blockTally isCopy block + rest.2)

/-- Every block's rows and the graph's tally, one block at a time. -/
private def graphPass {lang : LoweringLanguage EarlyTy} (site : Occurrence) (isCopy : EarlyTy → Bool)
    (root : PlaceId) (target : EarlyTy) (blocks : List (MemoryBlock lang)) :
    CheckM { pass : List (BlockRows EarlyTy) × BindingTally //
      pass = (blocks.map (blockRows isCopy), rowsTally (blockTally isCopy) blocks) } := do
  let pass ← meteredFoldr site (graphStep isCopy) ([], ⟨0, 0, 0⟩)
    (fun block rest => do
      let rows ← blockPass site isCopy root target block
      return ⟨(rows.val.1 :: rest.1, ⟨1, 0, 0⟩ + rows.val.2 + rest.2), by rw [rows.property]; rfl⟩) blocks
  return ⟨pass.val, by
    rw [pass.property]
    clear pass
    induction blocks with
    | nil => rfl
    | cons block rest ih => rw [List.foldr_cons, ih]; rfl⟩

private theorem spends_graphPass {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (isCopy : EarlyTy → Bool) (root : PlaceId) (ty : EarlyTy) (blocks : List (MemoryBlock lang)) :
    Spends site (graphPass site isCopy root ty blocks) ((rowsTally (blockTally isCopy) blocks).units root ty)
      ⟨(blocks.map (blockRows isCopy), rowsTally (blockTally isCopy) blocks), rfl⟩ := by
  unfold graphPass
  exact spends_bind (spends_meteredFoldr site _ _ (fun block => (blockTally isCopy block).units root ty) blocks
    fun block _ rest => spends_bind (spends_blockPass site isCopy root ty block) (spends_pure_eq site _ _) rfl)
    (spends_pure_eq site _ _) (by rw [rowsTally_units, Nat.add_zero])

/-- The requirements of a reserved query, read from the cached block rows. -/
def evaluateCachedRequirements {lang : LoweringLanguage EarlyTy} {graph : MemoryGraph lang}
    {isCopy : EarlyTy → Bool} (cache : BindingCache graph isCopy) (query : BindingQuery graph isCopy) :
    List BindingRequirement :=
  query.roots.map BindingRequirement.forbid ++ cache.rows.flatMap fun rows =>
    (scanParts (lang := lang)).val.requirements rows query.root query.ty

theorem evaluateCachedRequirements_eq {lang : LoweringLanguage EarlyTy} {graph : MemoryGraph lang}
    {isCopy : EarlyTy → Bool} (cache : BindingCache graph isCopy) (query : BindingQuery graph isCopy) :
    evaluateCachedRequirements cache query =
      (bindingSpec (lang := lang)).val.reqs graph isCopy query.roots query.root query.ty := by
  rw [evaluateCachedRequirements, cache.rowsEq, bindingRequirements_eq_rows]

/-- The first fact's reservation: `reserveBlocks`'s units in one pass that builds every block's
event lists once and the reservation tally (`graphPass`). Returns the query it charged and the
graph's `BindingCache`, built from that pass. -/
def reserveFirst {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) :
    CheckM { first : BindingQuery graph isCopy × BindingCache graph isCopy // first.1 = ⟨roots, root, ty⟩ } := do
  chargeRows site roots
  let blocks ← meteredArrayRows site graph.blocks
  let pass ← graphPass site isCopy root ty blocks.val
  return ⟨(⟨roots, root, ty⟩, ⟨pass.val.2, pass.val.1,
    by rw [pass.property, blocks.property]; rfl, by rw [pass.property, blocks.property]⟩), rfl⟩

private theorem spends_reserveFirst {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) :
    Spends site (reserveFirst site graph isCopy roots root ty)
      (roots.length + graph.blocks.size + (bindingTally graph isCopy).units root ty)
      ⟨(⟨roots, root, ty⟩, bindingCache graph isCopy), rfl⟩ := by
  unfold reserveFirst
  exact spends_bind (spends_chargeRows site roots) (spends_bind (spends_meteredArrayRows site _)
    (spends_bind (spends_graphPass site isCopy root ty _)
      (spends_pure site (Subtype.ext (Prod.ext rfl (Subsingleton.elim _ _)))) rfl) rfl)
    (by rw [bindingTally, Nat.add_zero, Nat.add_assoc])

/-- The first fact's requirements, read from the rows its reservation (`reserveFirst`) built, and
the graph's `BindingCache`: the units of `bindingRequirementsMetered`
(`bindingRequirementsMetered_eq_first`). -/
def bindingRequirementsFirst {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) :
    CheckM { first : List BindingRequirement × BindingCache graph isCopy //
      first.1 = (bindingSpec (lang := lang)).val.reqs graph isCopy roots root ty } := do
  let first ← reserveFirst site graph isCopy roots root ty
  return ⟨(evaluateCachedRequirements first.val.2 first.val.1, first.val.2), by
    rw [evaluateCachedRequirements_eq, first.property]⟩

private theorem spends_bindingRequirementsFirst {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) :
    Spends site (bindingRequirementsFirst site graph isCopy roots root ty)
      (roots.length + graph.blocks.size + (bindingTally graph isCopy).units root ty)
      ⟨(evaluateCachedRequirements (bindingCache graph isCopy) ⟨roots, root, ty⟩, bindingCache graph isCopy),
        evaluateCachedRequirements_eq _ _⟩ := by
  unfold bindingRequirementsFirst
  exact spends_bind (spends_reserveFirst site graph isCopy roots root ty) (spends_pure site rfl) (Nat.add_zero _)

private theorem spends_bindingRequirementsMetered {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) :
    Spends site (bindingRequirementsMetered site graph isCopy roots root ty)
      (roots.length + graph.blocks.size + (bindingTally graph isCopy).units root ty)
      ⟨evaluateBindingRequirements graph isCopy ⟨roots, root, ty⟩, rfl⟩ := by
  unfold bindingRequirementsMetered reserveBlocks
  exact spends_bind (value := ⟨⟨roots, root, ty⟩, rfl⟩) (spends_bind (spends_chargeRows site roots) (spends_bind (spends_meteredArrayRows site _)
    (spends_bind (spends_eachRow_tally _ root ty _ fun block _ =>
      spends_chargeBlock site isCopy root ty block) (spends_pure_eq site _ _) rfl) rfl) rfl)
    (spends_pure site rfl) (by simp [bindingTally, Nat.add_assoc])

/-- The first reservation, building the cache, spends exactly what the per-block reservation
spends, with the same requirements and the same out-of-budget failure. -/
theorem bindingRequirementsMetered_eq_first {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) :
    bindingRequirementsMetered site graph isCopy roots root ty =
      (fun first => ⟨first.val.1, first.property⟩) <$> bindingRequirementsFirst site graph isCopy roots root ty := by
  refine (spends_bindingRequirementsMetered site graph isCopy roots root ty).eq ?_
  rw [← bind_pure_comp]
  exact spends_bind (spends_bindingRequirementsFirst site graph isCopy roots root ty) (spends_pure_eq site _ _)
    (Nat.add_zero _)

/-- A later fact's reservation from `cache`: the roots, then the blocks and the cached tally each
in one `chargeCount`. Returns the query it charged. -/
def reserveCached {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (cache : BindingCache graph isCopy)
    (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) :
    CheckM { query : BindingQuery graph isCopy // query = ⟨roots, root, ty⟩ } := do
  chargeRows site roots
  chargeCount site graph.blocks.size
  chargeCount site (cache.tally.units root ty)
  return ⟨⟨roots, root, ty⟩, rfl⟩

/-- `bindingRequirementsMetered` from `cache`: the reservation `reserveCached`, then the
requirements of the query it returned, read from the cached rows. -/
def bindingRequirementsCharged {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (cache : BindingCache graph isCopy)
    (roots : List BlockId) (root : PlaceId) (ty : EarlyTy) :
    CheckM { result : List BindingRequirement //
      result = (bindingSpec (lang := lang)).val.reqs graph isCopy roots root ty } := do
  let query ← reserveCached site graph isCopy cache roots root ty
  return ⟨evaluateCachedRequirements cache query.val, by rw [evaluateCachedRequirements_eq, query.property]⟩

/-- Reserving from any cache of `graph` spends exactly what the per-block reservation spends,
with the same result and the same out-of-budget failure. -/
theorem bindingRequirementsMetered_eq_charged {lang : LoweringLanguage EarlyTy}
    (site : Occurrence) (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool)
    (cache : BindingCache graph isCopy) (roots : List BlockId) :
    bindingRequirementsMetered site graph isCopy roots =
      bindingRequirementsCharged site graph isCopy cache roots := by
  funext root ty
  refine (spends_bindingRequirementsMetered site graph isCopy roots root ty).eq ?_
  unfold bindingRequirementsCharged reserveCached
  exact spends_bind (value := ⟨⟨roots, root, ty⟩, rfl⟩) (spends_bind (spends_chargeRows site roots) (spends_bind (spends_chargeCount site _)
    (spends_bind (spends_chargeCount site _) (spends_pure_eq site _ _) rfl) rfl) rfl)
    (spends_pure_eq site _ _) (by rw [cache.tallyEq, Nat.add_zero, Nat.add_assoc, Nat.add_zero])

end Concrete.Memory.SSARenamingCheck
