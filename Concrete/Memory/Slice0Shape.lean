import Concrete.Core.LowerMIR
import Concrete.SealedEquations.Interfaces.Contracts
import Concrete.Memory.Validate
import Concrete.Frontend.CoreRefusals

/-!
# The MIR and Memory a slice-0 program lowers to

Both registered routes lower Core with `LowerMIR.lowerWith`. For a slice-0 view this module states
the result exactly, as a function of the program's rows: one function, one block, one instruction
per statement, every local a `u8`.
-/

namespace Concrete.Memory.Slice0Shape

open ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Core.LowerMIR

variable {slice : Slice} {profile : Profile}

/-- One lowered statement: its origin, the statement, and the disposition of its overflow check
(read only when the statement adds). -/
structure Row where
  origin : Origin
  stmt : Slice0.Stmt
  disposition : CheckDisposition

/-- The MIR instruction of one statement. -/
def Row.mirInst (row : Row) : MIRInst (sliceLoweringLanguage slice) :=
  match row.stmt.e with
  | .atom a => .bind ⟨⟨row.stmt.x.id⟩, []⟩ (lowerAtom a)
  | .add l r => .op (opcode := .arithmetic (.plain .add)) (ty := byteTy) ⟨⟨row.stmt.x.id⟩, []⟩ ()
      (.cons (lowerAtom l) (.cons (lowerAtom r) .nil)) [⟨0, .overflow, row.disposition⟩] []

def rowLocals (rows : List Row) : LocalTypes EarlyTy := rows.map fun row => (⟨row.stmt.x.id⟩, byteTy)

private theorem addCheck_eq (ds : Discharges (sliceLanguage slice)) (site : SiteId) :
    ∃ d, addCheck ds site = ⟨0, .overflow, d⟩ := by
  unfold addCheck
  split <;> exact ⟨_, rfl⟩

private theorem lowerBinding_row (ds : Discharges (sliceLanguage slice)) (base pos : Nat)
    (origin : Origin) (stmt : Slice0.Stmt) :
    ∃ d, lowerBinding ds base pos origin (.slice0 stmt) =
      .ok ⟨[(⟨stmt.x.id⟩, byteTy)], [⟨origin, Row.mirInst ⟨origin, stmt, d⟩⟩], []⟩ := by
  obtain ⟨x, e⟩ := stmt
  cases e with
  | atom a => exact ⟨.residual, rfl⟩
  | add l r =>
    obtain ⟨d, check⟩ := addCheck_eq ds ⟨pos⟩
    exact ⟨d, by simp only [lowerBinding, check]; rfl⟩

/-- Lowering a list of slice-0 bindings yields one row per statement. -/
theorem lowerBindings_rows (ds : Discharges (sliceLanguage slice)) (base : Nat)
    {bindings : List LocatedStraightBinding} {stmts : List Slice0.Stmt}
    (zero : bindings.map (·.statement) = stmts.map .slice0) {origins : List (SiteId × Origin)}
    {pos : Nat} {out : LowerRow slice} (ran : lowerBindings ds base bindings origins pos = .ok out) :
    ∃ rows : List Row, rows.map (·.stmt) = stmts ∧
      out = ⟨rowLocals rows, rows.map fun row => ⟨row.origin, row.mirInst⟩, []⟩ := by
  induction bindings generalizing stmts origins pos out with
  | nil =>
    cases stmts with
    | cons => cases zero
    | nil =>
      cases origins with
      | nil => cases ran; exact ⟨[], rfl, rfl⟩
      | cons => cases ran
  | cons b rest ih =>
    cases stmts with
    | nil => cases zero
    | cons stmt stmts =>
      obtain ⟨head, tail⟩ := List.cons.inj zero
      cases origins with
      | nil => cases ran
      | cons o origins =>
        obtain ⟨d, row⟩ := lowerBinding_row ds base pos o.2 stmt
        simp only [lowerBindings, head, row, bind, Except.bind] at ran
        split at ran
        · cases ran
        · rename_i more lowered
          obtain ⟨rows, same, rfl⟩ := ih tail lowered
          cases ran
          exact ⟨⟨o.2, stmt, d⟩ :: rows, by simp [same], rfl⟩

/-- The MIR of a slice-0 program, from its rows. -/
def mirOf (project : SourcePathSpan.Project) (rows : List Row) (ret : Slice0.Atom) (last : Origin) :
    MIR (sliceLoweringLanguage slice) profile where
  declarations := []
  project := project
  entry := earlyEntry
  signatures := [(earlyEntry, ⟨[], some byteTy⟩)]
  functions := [(earlyEntry, (rowLocals rows, ⟨⟨0⟩, #[{
    id := ⟨0⟩
    params := []
    body := rows.map fun row => ⟨row.origin, row.mirInst⟩
    ending := .ret (some ⟨byteTy, lowerAtom ret⟩)
    boundaryOrigins := [last] }]⟩))]
  mutableLocals := []

/-- **The MIR of a slice-0 view**, on either route: `lowerWith` with any discharges. -/
theorem lowerWith_zero {core : CoreInput (sliceLanguage slice)} {p : EarlyProgram}
    {ds : Discharges (sliceLanguage slice)} {mir : MIR (sliceLoweringLanguage slice) profile}
    (decoded : core.decode = .ok (.zero p)) (ran : lowerWith core ds = .ok mir) :
    ∃ rows last, rows.map (·.stmt) = p.bindings.map (·.statement) ∧
      mir = mirOf core.project rows p.ret last := by
  unfold lowerWith at ran
  rw [decoded] at ran
  simp only [lowerProgram, bind, Except.bind] at ran
  split at ran
  · cases ran
  · rename_i body lowered
    obtain ⟨rows, same, rfl⟩ := lowerBindings_rows ds _ (stmts := p.bindings.map (·.statement))
      (by simp [AdmissionView.located]) lowered
    cases ran
    exact ⟨rows, _, same, rfl⟩

/-! ## The Memory -/

/-- The virtual place of a local. -/
def place (x : Var) : MemoryPlace EarlyTy byteTy := ⟨⟨⟨x.id⟩, []⟩, .virtual⟩

def memRead : Slice0.Atom → MemoryRead EarlyTy (sliceLoweringLanguage slice).literal byteTy
  | .lit n => .literal ⟨encodeU8Literal n⟩
  | .var x => .copy (place x)

/-- The Memory instruction of one statement. -/
def Row.memInst (row : Row) : MemoryInst (sliceLoweringLanguage slice) :=
  match row.stmt.e with
  | .atom a => .bind (place row.stmt.x) (memRead a)
  | .add l r => .op (opcode := .arithmetic (.plain .add)) (ty := byteTy) (place row.stmt.x) ()
      (.cons (memRead l) (.cons (memRead r) .nil)) [⟨0, .overflow, row.disposition⟩] []

/-- Every local is virtual. -/
def classes (rows : List Row) : AList PlaceId StorageClass :=
  rows.map fun row => (⟨row.stmt.x.id⟩, .virtual)

/-- The Memory body: each statement's lifetime start, then its instruction. -/
def memBody (rows : List Row) : List (LocatedOp (MemoryInst (sliceLoweringLanguage slice))) :=
  rows.flatMap fun row => [⟨row.origin, .beginLifetime ⟨row.stmt.x.id⟩⟩, ⟨row.origin, row.memInst⟩]

def memBlock (rows : List Row) (ret : Slice0.Atom) (last : Origin) :
    MemoryBlock (sliceLoweringLanguage slice) where
  id := ⟨0⟩
  params := []
  body := memBody rows
  ending := .ret (some ⟨byteTy, memRead ret⟩)
  boundaryOrigins := [last]

def memoryOf (project : SourcePathSpan.Project) (rows : List Row) (ret : Slice0.Atom) (last : Origin) :
    Interfaces.Memory (sliceLoweringLanguage slice) profile where
  declarations := []
  project := project
  entry := earlyEntry
  signatures := [(earlyEntry, ⟨[], some byteTy⟩)]
  functions := [(earlyEntry, (rowLocals rows, ⟨⟨0⟩, #[memBlock rows ret last]⟩))]
  storage := [(earlyEntry, classes rows)]
  layouts := [(earlyEntry, [])]
  mutableLocals := []

private theorem lowerAtom_notAddress (a : Slice0.Atom) (root : PlaceId) (path : List FieldId) :
    (show Read EarlyTy (sliceLoweringLanguage slice).literal byteTy from lowerAtom a).identity ≠
      .address root path := by
  cases a <;> exact nofun

/-- Every local of a slice-0 program is virtual: it is a scalar and no operation takes an address. -/
theorem storageClass_mirOf (project : SourcePathSpan.Project) (rows : List Row) (ret : Slice0.Atom)
    (last : Origin) (fn : FnId) (root : PlaceId) :
    storageClass (language := sliceLanguage slice)
      (mirOf (slice := slice) (profile := profile) project rows ret last) fn root byteTy = .virtual := by
  refine (storageClass_virtual_iff (language := sliceLanguage slice) _ _ _ _).mpr ⟨rfl, ?_⟩
  rintro ⟨op, mem, _, ty, path, operand⟩
  simp only [MIR.operations, mirOf, List.flatMap_cons, List.flatMap_nil, List.append_nil,
    List.mem_filterMap] at mem
  obtain ⟨⟨inst, i⟩, located, found⟩ := mem
  obtain ⟨row, _, rfl⟩ := List.mem_map.mp (List.fst_mem_of_mem_zipIdx located)
  obtain ⟨o, ⟨x, e⟩, d⟩ := row
  cases e with
  | atom => cases found
  | add l r =>
    cases found
    simp only [Args.identities, List.map_nil, List.append_nil, List.mem_cons, List.not_mem_nil,
      or_false] at operand
    rcases operand with h | h <;> exact lowerAtom_notAddress (slice := slice) _ _ _ (congrArg Prod.snd h).symm

/-- The names a list of rows binds. -/
def names (rows : List Row) : List PlaceId := rows.map fun row => ⟨row.stmt.x.id⟩

/-- The Memory instructions before lifetime placement. -/
def memInsts (rows : List Row) : List (LocatedOp (MemoryInst (sliceLoweringLanguage slice))) :=
  rows.map fun row => ⟨row.origin, row.memInst⟩

/-! ## Scoping

`CoreRefusals.Scoped` holds of every program surface preparation produces
(`CoreRefusals.scoped_of_prepared`). -/

open Concrete.Frontend.CoreRefusals (Scoped)

/-- An atom reads a name of the list, or none. -/
def Reads (scope : List PlaceId) : Slice0.Atom → Prop
  | .lit _ => True
  | .var x => ⟨x.id⟩ ∈ scope

def Row.Reads (scope : List PlaceId) (row : Row) : Prop :=
  match row.stmt.e with
  | .atom a => Slice0Shape.Reads scope a
  | .add l r => Slice0Shape.Reads scope l ∧ Slice0Shape.Reads scope r

theorem reads_of_bound {bound : List Var} {scope : List PlaceId} {a : Slice0.Atom}
    (within : ∀ x ∈ bound, (⟨x.id⟩ : PlaceId) ∈ scope)
    (h : SurfacePreparation.atomBoundIn bound a) : Reads scope a := by
  cases a with
  | lit => trivial
  | var x => exact within x h

/-- A scoped program binds distinct names and reads only names it binds. -/
theorem scoped_facts {bound : List Var} {rows : List Row} {ret : Slice0.Atom}
    (wellScoped : Scoped bound (rows.map (·.stmt)) ret) {scope : List PlaceId}
    (within : ∀ x ∈ bound, (⟨x.id⟩ : PlaceId) ∈ scope) (bound' : ∀ p ∈ names rows, p ∈ scope) :
    (names rows).Nodup ∧ (∀ x ∈ bound, (⟨x.id⟩ : PlaceId) ∉ names rows) ∧
      (∀ row ∈ rows, row.Reads scope) ∧ Reads scope ret := by
  induction rows generalizing bound with
  | nil => exact ⟨.nil, fun _ _ => nofun, nofun, reads_of_bound within wellScoped⟩
  | cons row rest ih =>
    obtain ⟨fresh, reads, tail⟩ := wellScoped
    have here : (⟨row.stmt.x.id⟩ : PlaceId) ∈ scope := bound' _ (.head _)
    obtain ⟨distinct, apart, others, last⟩ := ih tail
      (fun x m => (List.mem_cons.mp m).elim (fun e => e ▸ here) (within x))
      (fun p m => bound' p (.tail _ m))
    refine ⟨List.nodup_cons.mpr ⟨apart _ (.head _), distinct⟩, fun x m h => ?_, ?_, last⟩
    · rcases List.mem_cons.mp h with e | h
      · have same : x = row.stmt.x := congrArg (fun p : PlaceId => (⟨p.id⟩ : Var)) e
        exact fresh (same ▸ m)
      · exact apart x (.tail _ m) h
    · intro r m
      rcases List.mem_cons.mp m with rfl | m
      · unfold Row.Reads
        generalize r.stmt.e = e at reads
        cases e with
        | atom => exact reads_of_bound within reads
        | add => exact ⟨reads_of_bound within reads.1, reads_of_bound within reads.2⟩
      · exact others r m

/-! ## The lowering -/

theorem lookup_classes {rows : List Row} {p : PlaceId} (h : p ∈ names rows) :
    AList.lookup (classes rows) p = some .virtual := by
  obtain ⟨row, member, rfl⟩ := List.mem_map.mp h
  obtain ⟨entry, found⟩ := AList.lookup_isSome_of_mem (List.mem_map_of_mem (f := fun row : Row =>
    ((⟨row.stmt.x.id⟩, .virtual) : PlaceId × StorageClass)) member)
  obtain ⟨_, _, same⟩ := List.mem_map.mp (AList.lookup_mem found)
  exact found.trans (congrArg some (congrArg Prod.snd same).symm)

private theorem lookup_locals {rows : List Row} {p : PlaceId} (h : p ∈ names rows) :
    (AList.lookup (rowLocals rows) p).isSome := by
  obtain ⟨row, member, rfl⟩ := List.mem_map.mp h
  obtain ⟨entry, found⟩ := AList.lookup_isSome_of_mem (List.mem_map_of_mem (f := fun row : Row =>
    ((⟨row.stmt.x.id⟩, byteTy) : PlaceId × EarlyTy)) member)
  exact Option.isSome_iff_exists.mpr ⟨entry, found⟩

private abbrev classify (rows : List Row) : PlaceId → StorageClass :=
  fun root => (AList.lookup (classes rows) root).getD .materialized

private theorem classify_place {rows : List Row} {x : Var} (h : (⟨x.id⟩ : PlaceId) ∈ names rows) :
    classifyPlace (language := sliceLanguage slice) (classify rows) (place x) = place x := by
  simp only [classifyPlace, place, classify, lookup_classes h, Option.getD_some]
  rfl

private theorem classify_read {rows : List Row} {a : Slice0.Atom} (h : Reads (names rows) a) :
    classifyRead (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
      (classify rows) (memRead a) = memRead a := by
  cases a with
  | lit => rfl
  | var x => exact congrArg MemoryRead.copy (classify_place (slice := slice) h)

/-- A row's instruction in the logical view, under the program's storage classes. -/
private theorem classify_inst {rows : List Row} {row : Row} (bound : ⟨row.stmt.x.id⟩ ∈ names rows)
    (reads : row.Reads (names rows)) :
    classifyInst (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
      (classify rows) (MIR.logicalInstruction (language := sliceLanguage slice) row.mirInst) =
      row.memInst := by
  obtain ⟨o, ⟨x, e⟩, d⟩ := row
  cases e with
  | atom a =>
    have read := classify_read (slice := slice) reads
    have dst := classify_place (slice := slice) bound
    cases a <;> exact congr (congrArg MemoryInst.bind dst) read
  | add l r =>
    have left := classify_read (slice := slice) reads.1
    have right := classify_read (slice := slice) reads.2
    have dst := classify_place (slice := slice) bound
    cases l <;> cases r <;>
      exact congr (congrArg (fun d args => MemoryInst.op d () args _ []) dst)
        (congr (congrArg (fun a b => Args.cons a (Args.cons b Args.nil)) left) right)

/-- The program's one block before lifetime placement. -/
private def unplaced (rows : List Row) (ret : Slice0.Atom) (last : Origin) :
    MemoryBlock (sliceLoweringLanguage slice) :=
  {memBlock rows ret last with body := memInsts rows}

private theorem prepare_mirOf (project : SourcePathSpan.Project) {rows : List Row} {ret : Slice0.Atom}
    (last : Origin) (reads : ∀ row ∈ rows, row.Reads (names rows)) (retReads : Reads (names rows) ret) :
    prepareGraph (language := sliceLanguage slice)
      (mirOf (slice := slice) (profile := profile) project rows ret last) =
      .ok ⟨[(earlyEntry, rowLocals rows, ⟨⟨0⟩, #[unplaced rows ret last]⟩)],
        [(earlyEntry, classes rows)], [(earlyEntry, [])]⟩ := by
  have virtual := storageClass_mirOf (slice := slice) (profile := profile) project rows ret last
  have table : classifyLocals (language := sliceLanguage slice)
      (mirOf (slice := slice) (profile := profile) project rows ret last) earlyEntry
      (rowLocals rows) = classes rows := by
    unfold classifyLocals rowLocals classes
    refine (List.map_map (l := rows)).trans (List.map_congr_left fun row _ => ?_)
    exact congrArg (Prod.mk (⟨row.stmt.x.id⟩ : PlaceId)) (virtual earlyEntry ⟨row.stmt.x.id⟩)
  refine (prepareGraph_of_virtual (language := sliceLanguage slice) ?_).trans ?_
  · intro f mem l declared
    obtain rfl := List.mem_singleton.mp mem
    obtain ⟨row, _, rfl⟩ := List.mem_map.mp declared
    exact virtual _ _
  · have body : List.map (fun op : LocatedOp (MemoryInst (sliceLoweringLanguage slice)) =>
          (⟨op.origin, classifyInst (language := sliceLanguage slice) (classify rows)
            op.instruction⟩ : LocatedOp (MemoryInst (sliceLoweringLanguage slice))))
        (List.map (fun inst : LocatedOp (MIRInst (sliceLoweringLanguage slice)) =>
          ⟨inst.origin, MIR.logicalInstruction (language := sliceLanguage slice) inst.instruction⟩)
          (List.map (fun row : Row => ⟨row.origin, row.mirInst⟩) rows)) = memInsts rows := by
      rw [List.map_map, List.map_map]
      exact List.map_congr_left fun row mem => congrArg (LocatedOp.mk row.origin)
        (classify_inst (List.mem_map_of_mem (f := fun row : Row => (⟨row.stmt.x.id⟩ : PlaceId)) mem)
          (reads row mem))
    have value := classify_read (slice := slice) retReads
    have ending : classifyTerm (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
        (classify rows) (.ret (some ⟨byteTy, memRead ret⟩)) = .ret (some ⟨byteTy, memRead ret⟩) :=
      congrArg (fun read => (Terminator.ret (some ⟨byteTy, read⟩) :
        MemoryTerm (sliceLoweringLanguage slice))) value
    have block : classifyGraph (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
        (classes rows) ⟨⟨0⟩, #[{
          id := ⟨0⟩
          params := []
          body := List.map (fun inst : LocatedOp (MIRInst (sliceLoweringLanguage slice)) =>
            ⟨inst.origin, MIR.logicalInstruction (language := sliceLanguage slice) inst.instruction⟩)
            (List.map (fun row : Row => ⟨row.origin, row.mirInst⟩) rows)
          ending := .ret (some ⟨byteTy, memRead ret⟩)
          boundaryOrigins := [last] }]⟩ = ⟨⟨0⟩, #[unplaced rows ret last]⟩ := by
      have both := congr (congrArg (fun body ending =>
        (⟨⟨0⟩, #[⟨⟨0⟩, [], body, ending, [last]⟩]⟩ : MemoryGraph (sliceLoweringLanguage slice))) body)
        ending
      exact (congrArg (fun blocks => (⟨⟨0⟩, blocks⟩ : MemoryGraph (sliceLoweringLanguage slice)))
        List.map_toArray).trans both
    have atoms : MIR.logicalView (language := sliceLanguage slice)
        (mirOf (slice := slice) (profile := profile) project rows ret last) =
        {memoryOf (slice := slice) (profile := profile) project rows ret last with
          functions := [(earlyEntry, (rowLocals rows, ⟨⟨0⟩, #[{
            id := ⟨0⟩
            params := []
            body := List.map (fun inst : LocatedOp (MIRInst (sliceLoweringLanguage slice)) =>
              ⟨inst.origin, MIR.logicalInstruction (language := sliceLanguage slice) inst.instruction⟩)
              (List.map (fun row : Row => ⟨row.origin, row.mirInst⟩) rows)
            ending := .ret (some ⟨byteTy, memRead ret⟩)
            boundaryOrigins := [last] }]⟩))]
          storage := [(earlyEntry, (rowLocals rows).map fun _ => .virtual)]
          layouts := [] } := by
      unfold MIR.logicalView mirOf
      simp only [AList.map, List.map_cons, List.map_nil, List.map_toArray]
      cases ret <;> rfl
    unfold MIR.promotionView
    rw [atoms]
    simp only [List.map_cons, List.map_nil, table]
    rw [block]

/-- The root an instruction defines, read from its destination. -/
private def rootOf (op : LocatedOp (MemoryInst (sliceLoweringLanguage slice))) : PlaceId :=
  match op.instruction with
  | .bind dst _ | .op dst .. => dst.logical.root
  | _ => ⟨0⟩

private theorem rootOf_row (row : Row) :
    rootOf (slice := slice) ⟨row.origin, row.memInst⟩ = ⟨row.stmt.x.id⟩ := by
  obtain ⟨o, ⟨x, e⟩, d⟩ := row
  cases e <;> rfl

private theorem definitionRoot_row {rows : List Row} {row : Row} (bound : ⟨row.stmt.x.id⟩ ∈ names rows) :
    definitionRoot (lang := sliceLoweringLanguage slice) (rowLocals rows) row.memInst =
      some ⟨row.stmt.x.id⟩ := by
  obtain ⟨o, ⟨x, e⟩, d⟩ := row
  cases e <;>
    exact (Option.filter_eq_some_iff (p := fun root => (AList.lookup (rowLocals rows) root).isSome)).mpr
      ⟨rfl, lookup_locals bound⟩

/-- **The Memory of a slice-0 program**: `lowerMemory` on the MIR of scoped rows. -/
theorem lowerMemory_mirOf (project : SourcePathSpan.Project) {rows : List Row} {ret : Slice0.Atom}
    (last : Origin) (wellScoped : Scoped [] (rows.map (·.stmt)) ret) :
    Validate.lowerMemory (mirOf (slice := slice) (profile := profile) project rows ret last) =
      .ok (memoryOf project rows ret last) := by
  obtain ⟨distinct, -, reads, retReads⟩ :=
    scoped_facts wellScoped (scope := names rows) nofun fun _ m => m
  have roots : List.map (rootOf (slice := slice)) (memInsts rows) = names rows := by
    unfold memInsts names
    rw [List.map_map]
    exact List.map_congr_left fun row _ => rootOf_row row
  apply Validate.lowerMemory_eq_lowerGraph_of_ok
  refine (lowerGraph_straightLine (language := sliceLanguage slice)
    (prepare_mirOf (slice := slice) (profile := profile) project last reads retReads) rfl rfl rfl
    (root := rootOf) ?_ (roots ▸ distinct)).trans ?_
  · intro op mem
    obtain ⟨row, member, rfl⟩ := List.mem_map.mp mem
    rw [rootOf_row]
    exact definitionRoot_row (List.mem_map_of_mem
      (f := fun row : Row => (⟨row.stmt.x.id⟩ : PlaceId)) member)
  · have body : List.flatMap (fun op => [⟨op.origin, .beginLifetime (rootOf op)⟩, op])
        (memInsts (slice := slice) rows) = memBody rows := by
      unfold memInsts memBody
      rw [List.flatMap_map]
      simp only [rootOf_row]
    simp only [unplaced, body]
    rfl

end Concrete.Memory.Slice0Shape

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh).
#guard_msgs (drop info) in #print axioms Concrete.Memory.Slice0Shape.Row.memInst.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.Slice0Shape.memBlock.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.Slice0Shape.memBody.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.Slice0Shape.memoryOf.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.Slice0Shape.memRead.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.Slice0Shape.memRead.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Memory.Slice0Shape.classes.eq_1
