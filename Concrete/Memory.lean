import Concrete.MIR
import Concrete.CFG
import Concrete.Interfaces.Pipeline
import ConcreteSpec.Proofs.Basics
import Concrete.Interfaces.Contracts

namespace Concrete.Memory

private def u8LayoutQuery : Option ConcreteSpec.StageInterface.Layout :=
  (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0).layout []
    ConcreteSpec.Core.linuxX8664 (.scalar (.int .u8))

private theorem u8LayoutQuery_succeeds : u8LayoutQuery.isSome := by decide

def u8Layout : ConcreteSpec.StageInterface.Layout :=
  u8LayoutQuery.get u8LayoutQuery_succeeds

example :
    (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0).layout []
      ConcreteSpec.Core.linuxX8664 (.scalar (.int .u8)) = some u8Layout := by
  with_unfolding_all rfl

structure Slot where
  id : ConcreteSpec.Var
  layout : ConcreteSpec.StageInterface.Layout

/-- Store to a complete slot. The local operands of the RHS read their complete slots.
The addition retains its normal and exceptional outcomes. -/
structure Store where
  dest : Slot
  value : MIR.Op

structure Program where
  stores : List Store
  result : Core.Atom

def lower (p : MIR.Program) : Program :=
  ⟨p.body.map (fun stmt => ⟨⟨stmt.dest, u8Layout⟩, stmt.op⟩), p.result⟩

/-- Execute the stores in order from body position `position`. The slot table holds the latest
value of each binding. Reads use the same scalar rules as MIR; a failing store stops at its
position. -/
def runFrom (position : Nat) (stores : List Store) (result : Core.Atom)
    (slots : List (ConcreteSpec.Var × Int)) : ConcreteSpec.Outcome :=
  match stores with
  | [] => match MIR.value slots result with
    | .ok n => MIR.exitOutcome n
    | .error e => e.outcome position
  | stmt :: rest => match MIR.evalOp slots stmt.value with
    | .ok n => runFrom (position + 1) rest result ((stmt.dest.id, n) :: slots)
    | .error e => e.outcome position

def run (p : Program) : ConcreteSpec.Outcome := runFrom 0 p.stores p.result []

private theorem runFrom_lower (position : Nat) (body : List MIR.Assignment) (result : Core.Atom)
    (slots : List (ConcreteSpec.Var × Int)) :
    runFrom position (body.map fun stmt => ⟨⟨stmt.dest, u8Layout⟩, stmt.op⟩) result slots =
      MIR.runFrom position slots body result := by
  induction body generalizing position slots with
  | nil => rfl
  | cons stmt rest ih =>
    simp only [List.map_cons, runFrom, MIR.runFrom]
    cases MIR.evalOp slots stmt.op with
    | ok n => exact ih (position + 1) _
    | error => rfl

theorem lower_correct (p : MIR.Program) : run (lower p) = MIR.run p :=
  runFrom_lower 0 p.body p.result []

/-- The admitted lowering stages preserve the Core outcome through Memory. -/
theorem lower_admitted_correct {source admitted mir} (ha : Admission.check source = .ok admitted)
    (hl : MIR.lower admitted = .ok mir) :
    let p := Core.toCore source.program
    run (lower mir) = Core.run p (p.body.length + 1) :=
  (lower_correct mir).trans (MIR.lower_correct ha hl)

/-- The unchecked lowering stages preserve the Core outcome through Memory. -/
theorem lower_unchecked_correct {source mir} (hl : MIR.lowerUnchecked source = .ok mir) :
    let p := Core.toCore source.program
    run (lower mir) = Core.run p (p.body.length + 1) :=
  (lower_correct mir).trans (MIR.lowerUnchecked_correct hl)

end Concrete.Memory

namespace Concrete.Memory

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private def checkSignature {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    {profile : Profile} (memory : Interfaces.Memory lang profile) (fn : FnId)
    (graph : MemoryGraph lang) : Bool :=
  match AList.lookup memory.signatures fn with
  | none => false
  | some signature =>
    graph.blocks.toList.any (fun entry =>
      decide (entry.id = graph.entry ∧ entry.params.map Sigma.fst = signature.parameters)) &&
    graph.blocks.toList.all fun block =>
      (match block.ending with
        | .ret result => decide (result.map Sigma.fst = signature.result)
        | .invalid => false
        | _ => true) &&
      block.body.all fun op =>
        match op.instruction with
        | .call callee destination args _ =>
          match AList.lookup memory.signatures callee with
          | none => false
          | some target =>
            decide (args.map Sigma.fst = target.parameters ∧
              destination.map Sigma.fst = target.result)
        | _ => true

private theorem checkSignature_iff {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    {profile : Profile} (memory : Interfaces.Memory lang profile) (fn : FnId)
    (graph : MemoryGraph lang) :
    checkSignature memory fn graph = true ↔ memory.SignatureMatches fn graph := by
  have ending (term : MemoryTerm lang) (result : Option Ty) :
      ((match term with
        | .ret value => decide (value.map Sigma.fst = result)
        | .invalid => false
        | _ => true) : Bool) = true ↔
      (match term with
        | .ret value => value.map Sigma.fst = result
        | .invalid => False
        | _ => True) := by
    cases term <;> simp
  have call (inst : MemoryInst lang) :
      ((match inst with
        | .call callee destination args _ =>
          match AList.lookup memory.signatures callee with
          | none => false
          | some target => decide (args.map Sigma.fst = target.parameters ∧
              destination.map Sigma.fst = target.result)
        | _ => true) : Bool) = true ↔
      (match inst with
        | .call callee destination args _ =>
          ∃ target, AList.lookup memory.signatures callee = some target ∧
            args.map Sigma.fst = target.parameters ∧ destination.map Sigma.fst = target.result
        | _ => True) := by
    cases inst <;> try simp
    case call callee dst args checks => cases AList.lookup memory.signatures callee <;> simp
  unfold checkSignature Interfaces.Memory.SignatureMatches
  cases AList.lookup memory.signatures fn with
  | none => simp
  | some signature =>
    simp only [Option.some.injEq, exists_eq_left', Bool.and_eq_true, List.any_eq_true,
      decide_eq_true_eq, List.all_eq_true, ending, call]
    rfl

private def checkDeclarations (declarations : Declarations) : Bool :=
  decide ((List.map Prod.fst declarations).Nodup) &&
  decide (((List.map Prod.snd declarations).map ConcreteSpec.StructDecl.name).Nodup) &&
  declarations.all fun entry =>
    decide (entry.2.name ≠ ⟨"main"⟩ ∧ (entry.2.fields.map Prod.fst).Nodup ∧ entry.2.name = entry.1.name)

private theorem checkDeclarations_iff (declarations : Declarations) :
    checkDeclarations declarations = true ↔ DeclarationsWF declarations := by
  simp only [checkDeclarations, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true,
    DeclarationsWF, ConcreteSpec.DeclsOk, List.mem_map, Prod.forall]
  constructor
  · rintro ⟨⟨hkeys, hnames⟩, hall⟩
    refine ⟨hkeys, ⟨hnames, ?_⟩, fun id decl hmem => (hall id decl hmem).2.2⟩
    rintro d ⟨⟨id, decl⟩, hmem, rfl⟩
    exact ⟨(hall id decl hmem).1, (hall id decl hmem).2.1⟩
  · rintro ⟨hkeys, ⟨hnames, hdecls⟩, hmatch⟩
    refine ⟨⟨hkeys, hnames⟩, fun id decl hmem => ?_⟩
    obtain ⟨hne, hfields⟩ := hdecls decl ⟨(id, decl), hmem, rfl⟩
    exact ⟨hne, hfields, hmatch id decl hmem⟩

private def checkMutableLocals {Ty G : Type} (functions : AList FnId (LocalTypes Ty × G))
    (mutableLocals : AList FnId (List PlaceId)) : Bool :=
  decide ((List.map Prod.fst mutableLocals).Nodup) &&
  mutableLocals.all fun entry =>
    functions.any fun fnEntry =>
      decide (fnEntry.1 = entry.1) &&
      entry.2.all fun root => fnEntry.2.1.any fun loc => decide (loc.1 = root)

private theorem checkMutableLocals_iff {Ty G : Type} (functions : AList FnId (LocalTypes Ty × G))
    (mutableLocals : AList FnId (List PlaceId)) :
    checkMutableLocals functions mutableLocals = true ↔
      MutableLocalsWF functions mutableLocals := by
  simp only [checkMutableLocals, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true,
    List.any_eq_true, MutableLocalsWF, Prod.forall]
  constructor
  · rintro ⟨hkeys, hall⟩
    refine ⟨hkeys, fun fn roots hmem => ?_⟩
    obtain ⟨⟨fn', locals, graph⟩, hfnMem, rfl, hroots⟩ := hall fn roots hmem
    refine ⟨locals, graph, hfnMem, fun root hroot => ?_⟩
    obtain ⟨⟨p, ty⟩, hpMem, rfl⟩ := hroots root hroot
    exact ⟨ty, hpMem⟩
  · rintro ⟨hkeys, hall⟩
    refine ⟨hkeys, fun fn roots hmem => ?_⟩
    obtain ⟨locals, graph, hfnMem, hroots⟩ := hall fn roots hmem
    refine ⟨(fn, locals, graph), hfnMem, rfl, fun root hroot => ?_⟩
    obtain ⟨ty, hlocMem⟩ := hroots root hroot
    exact ⟨(root, ty), hlocMem, rfl⟩

/-- Check both directions of the physical inventory. Reverse membership searches
all matching function and local rows, as required by `LayoutsMatch`. -/
def checkLayoutsMatch {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (layout : LayoutOf Ty) (memory : Interfaces.Memory lang profile) : Bool :=
  let rootOk := fun fn (root : PlaceId) ty =>
    (AList.lookup memory.storage fn).any fun classes =>
      AList.lookup classes root == some .virtual ||
      (AList.lookup classes root == some .materialized &&
        (AList.lookup memory.layouts fn).any fun slots =>
          (AList.lookup slots root).any fun d => layout memory.declarations profile.memoryTarget ty == some d)
  let slotOk := fun fn (root : PlaceId) d =>
    memory.functions.any fun (key, locals, _) =>
      key == fn && locals.any fun (place, ty) =>
        place == root && (AList.lookup memory.storage fn).any fun classes =>
          AList.lookup classes root == some .materialized && layout memory.declarations profile.memoryTarget ty == some d
  memory.functions.all (fun (fn, locals, _) => locals.all fun (root, ty) => rootOk fn root ty) &&
    memory.layouts.all (fun (fn, slots) => slots.all fun (root, d) => slotOk fn root d)

theorem checkLayoutsMatch_iff {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (layout : LayoutOf Ty) (memory : Interfaces.Memory lang profile) :
    checkLayoutsMatch layout memory = true ↔ LayoutsMatch layout memory := by
  simp only [checkLayoutsMatch, LayoutsMatch, Bool.and_eq_true, Bool.or_eq_true, beq_iff_eq,
    List.all_eq_true, Prod.forall, Option.any_eq_true, List.any_eq_true, Prod.exists]
  constructor
  · rintro ⟨roots, slots⟩
    refine ⟨?_, ?_⟩
    · intro fn ls g hf p ty hp
      obtain ⟨cs, hc, hv | ⟨hm, ss, hs, d, hd, hl⟩⟩ := roots fn ls g hf p ty hp
      · exact ⟨cs, hc, Or.inl hv⟩
      · exact ⟨cs, hc, Or.inr ⟨hm, ss, d, hs, hd, hl⟩⟩
    · intro fn ss p d hf hp
      obtain ⟨_, ls, g, hg, rfl, _, ty, ht, rfl, cs, hc, hm, hl⟩ := slots fn ss hf p d hp
      exact ⟨ls, g, ty, cs, hg, ht, hc, hm, hl⟩
  · rintro ⟨roots, slots⟩
    refine ⟨?_, ?_⟩
    · intro fn ls g hf p ty hp
      obtain ⟨cs, hc, hv | ⟨hm, ss, d, hs, hd, hl⟩⟩ := roots fn ls g hf p ty hp
      · exact ⟨cs, hc, Or.inl hv⟩
      · exact ⟨cs, hc, Or.inr ⟨hm, ss, hs, d, hd, hl⟩⟩
    · intro fn ss hf p d hp
      obtain ⟨ls, g, ty, cs, hg, ht, hc, hm, hl⟩ := slots fn ss p d hf hp
      exact ⟨fn, ls, g, hg, rfl, p, ty, ht, rfl, cs, hc, hm, hl⟩

theorem checkHandoffTables_iff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Interfaces.Memory lang profile) :
    checkTablesFormed language memory.declarations profile.memoryTarget memory.signatures
        (List.map Prod.fst memory.functions) (List.map Prod.fst memory.layouts) = true ↔
      memory.TablesFormed (language := language) :=
  checkTablesFormed_iff ..

def checkOpSignatures {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Interfaces.Memory lang profile) : Bool :=
  memory.functions.all fun fn => fn.2.2.blocks.toList.all fun block =>
    block.body.all fun op => op.instruction.opSignatureOk (language := language) memory.declarations profile.memoryTarget

theorem checkOpSignatures_iff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Interfaces.Memory lang profile) :
    checkOpSignatures (language := language) memory = true ↔ memory.OpSignaturesWF (language := language) := by
  simp only [checkOpSignatures, Interfaces.Memory.OpSignaturesWF, List.all_eq_true]

/-- Check shared execution-view formation, including decoded SSA and BIR views. -/
def checkView {language : CoreLanguage} [DecidableEq language.operands.Ty]
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Interfaces.Memory lang profile) : Bool :=
  decide ((List.map Prod.fst memory.functions).Nodup ∧ (List.map Prod.fst memory.signatures).Nodup ∧
    (List.map Prod.fst memory.storage).Nodup ∧ (List.map Prod.fst memory.layouts).Nodup) &&
  memory.storage.all (fun (_, classes) => decide (List.map Prod.fst classes).Nodup) &&
  memory.layouts.all (fun (_, layouts) => decide (List.map Prod.fst layouts).Nodup) &&
  memory.functions.all (fun (fn, locals, graph) =>
    decide (List.map Prod.fst locals).Nodup &&
    Concrete.CFG.check graph Sigma.fst Sigma.fst && checkSignature memory fn graph) &&
  decide (memory.entry ∈ List.map Prod.fst memory.functions) &&
  memory.origins.all (fun origin => Concrete.CFG.checkSpan memory.project origin.lexical) &&
  memory.layouts.all (fun table => table.2.all (fun slot => slot.2.WellFormed profile.memoryTarget)) &&
  checkDeclarations memory.declarations &&
  (checkMutableLocals memory.functions memory.mutableLocals &&
    (checkLayoutsMatch language.layout memory &&
      (checkTablesFormed language memory.declarations profile.memoryTarget memory.signatures
        (List.map Prod.fst memory.functions) (List.map Prod.fst memory.layouts) &&
        checkOpSignatures (language := language) memory)))

theorem checkView_iff {language : CoreLanguage} [DecidableEq language.operands.Ty]
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Interfaces.Memory lang profile) :
    checkView (language := language) memory = true ↔ memory.ViewWF (language := language) := by
  have valid {fn : FnId} {graph : MemoryGraph lang} (h : memory.SignatureMatches fn graph) :
      ∀ block ∈ graph.blocks.toList, block.ending ≠ .invalid := by
    obtain ⟨_, _, _, hs⟩ := h
    intro block member invalid
    have hb := (hs block member).1
    simp [invalid] at hb
  simp only [checkView, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true,
    Concrete.CFG.check_iff, checkSignature_iff, Concrete.CFG.checkSpan_iff,
    checkDeclarations_iff, checkMutableLocals_iff, checkLayoutsMatch_iff, checkOpSignatures_iff,
    checkTablesFormed_iff, Prod.forall]
  constructor
  · rintro ⟨⟨⟨⟨⟨⟨⟨⟨keys, storage⟩, layouts⟩, graphs⟩, entry⟩, origins⟩, geometry⟩, decls⟩, muts, layoutMatch, tablesFormed, opSignatures⟩
    exact ⟨⟨keys.1, keys.2.1, keys.2.2.1, keys.2.2.2, storage, layouts, fun fn locals graph h =>
      let ⟨⟨unique, cfg, _⟩, sig⟩ := graphs fn locals graph h
      ⟨unique, cfg, sig⟩⟩, entry, origins,
      fun ⟨_, _⟩ member ⟨_, _⟩ slot => geometry _ _ member _ _ slot,
      decls, muts, layoutMatch, tablesFormed, opSignatures⟩
  · rintro ⟨⟨fns, sigs, classes, slots, storage, layouts, graphs⟩, entry, origins, geometry, decls, muts, layoutMatch, tablesFormed, opSignatures⟩
    exact ⟨⟨⟨⟨⟨⟨⟨⟨⟨fns, sigs, classes, slots⟩, storage⟩, layouts⟩, fun fn locals graph h =>
      let ⟨unique, cfg, sig⟩ := graphs fn locals graph h
      ⟨⟨unique, cfg, valid sig⟩, sig⟩⟩, entry⟩, origins⟩,
      fun fn table member root layout slot => geometry (fn, table) member (root, layout) slot⟩,
      decls⟩, muts, layoutMatch, tablesFormed, opSignatures⟩

/-- Check the declared type of each virtual root in the storage inventory. Each stored
`(fn, root)` pair is checked through the authoritative lookups `classAt` and `rootType`. -/
def checkVirtualRootsCopy {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Interfaces.Memory lang profile) : Bool :=
  memory.storage.all fun (fn, classes) =>
    classes.all fun (root, _) =>
      match memory.classAt fn root with
      | some .virtual => (memory.rootType fn root).any language.operands.isCopy
      | _ => true

theorem checkVirtualRootsCopy_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (memory : Interfaces.Memory lang profile) :
    checkVirtualRootsCopy (language := language) memory = true ↔
      memory.VirtualRootsCopy (language := language) := by
  unfold checkVirtualRootsCopy Interfaces.Memory.VirtualRootsCopy
  constructor
  · intro checked fn root virtual
    obtain ⟨classes, table, member⟩ := Option.bind_eq_some_iff.mp virtual
    have row := List.all_eq_true.mp (List.all_eq_true.mp checked _ (AList.lookup_mem table)) _
      (AList.lookup_mem member)
    dsimp only at row
    rw [virtual] at row
    obtain ⟨ty, declared, copy⟩ := (Option.any_eq_true _ _).mp row
    exact ⟨ty, declared, copy⟩
  · intro copy
    apply List.all_eq_true.mpr
    rintro ⟨fn, classes⟩ _
    apply List.all_eq_true.mpr
    rintro ⟨root, _⟩ _
    dsimp only
    split
    · next virtual =>
      obtain ⟨ty, declared, copied⟩ := copy fn root virtual
      rw [declared]
      exact copied
    · rfl

/-- Under `TablesWF` (unique function, storage and local keys) the lookup statement of
`VirtualRootsCopy` is equivalent to its membership reading over the stored rows. -/
theorem virtualRootsCopy_iff_mem {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Interfaces.Memory lang profile} (tables : memory.TablesWF) :
    memory.VirtualRootsCopy (language := language) ↔
      ∀ fn classes root, (fn, classes) ∈ memory.storage → (root, .virtual) ∈ classes →
        ∃ locals graph ty, (fn, locals, graph) ∈ memory.functions ∧ (root, ty) ∈ locals ∧
          language.operands.isCopy ty = true := by
  constructor
  · intro copy fn classes root table virtual
    have classified : memory.classAt fn root = some .virtual := by
      unfold Interfaces.Memory.classAt
      rw [AList.lookup_of_mem tables.2.2.1 table]
      exact AList.lookup_of_mem (tables.2.2.2.2.1 fn classes table) virtual
    obtain ⟨ty, declared, copied⟩ := copy fn root classified
    unfold Interfaces.Memory.rootType at declared
    obtain ⟨⟨locals, graph⟩, row, localRow⟩ := Option.bind_eq_some_iff.mp declared
    exact ⟨locals, graph, ty, AList.lookup_mem row, AList.lookup_mem localRow, copied⟩
  · intro copy fn root virtual
    obtain ⟨classes, table, member⟩ := Option.bind_eq_some_iff.mp virtual
    obtain ⟨locals, graph, ty, row, declared, copied⟩ :=
      copy fn classes root (AList.lookup_mem table) (AList.lookup_mem member)
    refine ⟨ty, ?_, copied⟩
    unfold Interfaces.Memory.rootType
    rw [AList.lookup_of_mem tables.1 row]
    exact AList.lookup_of_mem (tables.2.2.2.2.2.2 fn locals graph row).1 declared

/-- A checked virtual root's looked-up declaration has a Copy type. -/
theorem virtualRootType_copy {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {memory : Interfaces.Memory lang profile}
    (handoff : memory.HandoffWF (language := language)) {fn root ty}
    (virtual : memory.classAt fn root = some .virtual)
    (declared : memory.rootType fn root = some ty) :
    language.operands.isCopy ty = true := by
  obtain ⟨copyTy, copyDeclared, copy⟩ := handoff.promotion.2.2.2.2 fn root virtual
  cases declared.symm.trans copyDeclared
  exact copy

/-- Check the obligations specific to the input to SSA promotion. -/
def checkPromotion {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Interfaces.Memory lang profile) : Bool :=
  memory.checkInstructionsFormed language && (memory.checkVirtualParams &&
    (memory.checkDefinitelyBound (language := language) &&
      (memory.checkPromotionPlaces language && checkVirtualRootsCopy (language := language) memory)))

theorem checkPromotion_iff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Interfaces.Memory lang profile) :
    checkPromotion (language := language) memory = true ↔ memory.PromotionWF (language := language) := by
  simp only [checkPromotion, Interfaces.Memory.PromotionWF, Bool.and_eq_true,
    Interfaces.Memory.checkInstructionsFormed_iff, Interfaces.Memory.checkVirtualParams_iff,
    Interfaces.Memory.checkDefinitelyBound_iff, Interfaces.Memory.checkPromotionPlaces_iff,
    checkVirtualRootsCopy_iff]

def checkHandoff {language : CoreLanguage} [DecidableEq language.operands.Ty]
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (memory : Interfaces.Memory lang profile) : Bool :=
  checkView (language := language) memory && checkPromotion (language := language) memory

theorem checkHandoff_iff {language : CoreLanguage} [DecidableEq language.operands.Ty]
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (memory : Interfaces.Memory lang profile) :
    checkHandoff (language := language) memory = true ↔ memory.HandoffWF (language := language) := by
  simp only [checkHandoff, Bool.and_eq_true, checkView_iff, checkPromotion_iff]
  exact ⟨fun h => ⟨h.1, h.2⟩, fun h => ⟨h.toViewWF, h.promotion⟩⟩

private theorem ownerAccess_without_conflict (owners : Own.State) (id : Hybrid.Place)
    (mode : Own.Mode) (loan : Own.Loan) (active : loan ∈ owners.loans)
    (atRoot : loan.root = id) (conflict : mode = .mutable ∨ loan.mode = .mutable) :
    Own.ownerAccess owners id mode = false := by
  have denied : (owners.loans.all fun l =>
      l.root != id || (mode == .shared && l.mode == .shared)) = false := by
    apply Bool.eq_false_iff.mpr
    intro all
    have permit := List.all_eq_true.mp all loan active
    rcases conflict with write | unique <;> simp_all
  unfold Own.ownerAccess
  cases Own.slot owners id <;> simp [denied]

private theorem reinitialize_without_loan (owners : Own.State) (id : Hybrid.Place)
    (loan : Own.Loan) (active : loan ∈ owners.loans) (atRoot : loan.root = id) :
    Own.reinitialize owners id = none := by
  have denied : (owners.loans.all fun l => l.root != id) = false := by
    apply Bool.eq_false_iff.mpr
    intro all
    have permit := List.all_eq_true.mp all loan active
    simp_all
  unfold Own.reinitialize
  cases Own.slot owners id <;> simp [denied, bind, Option.bind]

/-- The permission check for a projected owner copy still excludes a mutable
loan on the root. -/
theorem copy_refused_under_mutable_loan {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (memory : Interfaces.Memory lang profile) (state : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace _ ty) (loan : Own.Loan)
    (active : loan ∈ state.ownership.loans)
    (atRoot : AList.lookup state.addressIds place.logical.root = some loan.root)
    (unique : loan.mode = .mutable) :
    memory.readValue state (.copy place) = none := by
  cases h : memory.readValue state (.copy place) with
  | none => rfl
  | some result =>
    have access := ((Interfaces.Memory.copyRead_iff memory state place result.1 result.2).mp h).2.1
    have denied := ownerAccess_without_conflict
      (memory.ownerView state place.logical.root ty .owned).1
      (memory.ownerView state place.logical.root ty .owned).2
      .shared loan (show loan ∈ state.ownership.loans from active)
      (by simp [Interfaces.Memory.ownerView, atRoot]) (.inr unique)
    rw [denied] at access
    contradiction

/-- Both reinitialization and replacement consult the loan table at the
original root, including when the destination is a projected field. -/
theorem write_refused_under_loan {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (memory : Interfaces.Memory lang profile) (state : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace _ ty) (loan : Own.Loan)
    (active : loan ∈ state.ownership.loans)
    (atRoot : AList.lookup state.addressIds place.logical.root = some loan.root)
    (value : language.operands.Val) :
    memory.writeValue state place value = none := by
  cases h : memory.writeValue state place value with
  | none => rfl
  | some next =>
    have access := Interfaces.Memory.write_authorized memory state place value h
    have root : loan.root = (memory.writeOwnerView state place).2 := by
      simp [Interfaces.Memory.writeOwnerView, Interfaces.Memory.ownerView, atRoot]
    have present : loan ∈ (memory.writeOwnerView state place).1.loans := active
    have deniedInit := reinitialize_without_loan _ _ loan present root
    have deniedReplace := ownerAccess_without_conflict _ _ .mutable loan present root (.inl rfl)
    simp [deniedInit, deniedReplace] at access

/-- Moving an entire root removes initialization and its zero-byte value.
Byte memory is unchanged even when there is a nonempty backing range. -/
theorem move_root_consumes {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (memory : Interfaces.Memory lang profile) (state next : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace _ ty) (value : language.operands.Val)
    (whole : place.logical.path = []) (initialized : state.initialized.Nodup)
    (step : memory.readValue state (.move place) = some (value, next)) :
    place.logical.root ∉ next.initialized ∧
      AList.lookup next.zeroValues place.logical.root = none ∧ next.bytes = state.bytes := by
  simp only [Interfaces.Memory.readValue, whole, List.isEmpty_nil, Bool.not_true,
    Bool.false_eq_true, ite_false] at step
  cases hm : Own.move (memory.ownerView state place.logical.root ty .owned).1
      (memory.ownerView state place.logical.root ty .owned).2 with
  | none => simp [hm, bind, Option.bind] at step
  | some owners =>
    cases hv : memory.loadValue state place with
    | none => simp [hm, hv, bind, Option.bind] at step
    | some loaded =>
      simp [hm, hv, bind, Option.bind] at step
      obtain ⟨_, rfl⟩ := step
      exact ⟨initialized.not_mem_erase, by simp [AList.lookup_erase], rfl⟩

end Concrete.Memory
