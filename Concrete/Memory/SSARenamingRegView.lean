import Concrete.Memory.SSARenamingCarrier
import Concrete.SealedEquations.Interfaces.Contracts

/-!
# The register view of a lowered program (IR1 spike, unsealed)

`SpikeSSA` is the one-carrier lowered SSA program: every block holds its parameters, its
lowered ops (`RegOp (SpikeSSAInst lang) (SyntheticInst lang)`, located or synthetic), its
SSA-level terminator and its boundary origins. `SpikeSSA.regView` builds the register view from
that one program, as `BIR.registerView` (Contracts.lean) builds it from an `SSAInst` program:

- `bodies` is the ONLY body carrier: the decoded ops (`decodeRegOp`) of each block;
- the metadata `metaView` supplies parameters, terminators (`lowerTerm`), boundary origins,
  tables and layouts. Its blocks have EMPTY bodies;
- the register base of a function (`graphBase`) is computed from the declared locals and the
  roots of the located `beginLifetime`/`endLifetime` ops, so a register never aliases a
  byte-backed root;
- the registers are declared once, from one shared list (`graphDefs`): the block parameters of
  every lowered block and each op's register destinations (`opDefs`). Formation (`Formed`) checks
  uniqueness on the same list;
- layouts pass through unchanged.

The static facts the renaming proof needs of the register view are theorems of this
construction (register types at `base + v`, classes, mutability, layouts, whole virtual places),
not hypotheses. At the landing reseal `SpikeSSA.regView` replaces `BIR.registerView`
(Contracts.lean) for the new carrier (reseal decision 7).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

/-! ## The lowered program -/

/-- A lowered op: a located source instruction or a synthetic register op. -/
abbrev SpikeOp {Ty : Type} (lang : LoweringLanguage Ty) := RegOp (SpikeSSAInst lang) (SyntheticInst lang)

/-- An SSA-level terminator: edge arguments and tests are SSA reads. -/
abbrev SpikeTerm {Ty : Type} (lang : LoweringLanguage Ty) :=
  Terminator (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)

abbrev SpikeBlock {Ty : Type} (lang : LoweringLanguage Ty) :=
  Block (Sigma (SSAValue Ty)) (SpikeOp lang) (SpikeTerm lang)

abbrev SpikeGraph {Ty : Type} (lang : LoweringLanguage Ty) :=
  CFG (Sigma (SSAValue Ty)) (SpikeOp lang) (SpikeTerm lang)

/-- **The one-carrier lowered SSA program** (spike carrier; it replaces `SSA` at landing). -/
structure SpikeSSA {Ty : Type} (lang : LoweringLanguage Ty) (profile : Profile) where
  project : SourcePathSpan.Project
  entry : FnId
  signatures : AList FnId (FunctionSignature Ty)
  functions : AList FnId (LocalTypes Ty × SpikeGraph lang)
  layouts : AList FnId (AList PlaceId Layout)
  mutableLocals : AList FnId (List PlaceId) := []
  declarations : Declarations := []

section RegView

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## Register definitions (one shared list) -/

/-- The register a destination defines, if any. -/
def destDefs : {ty : language.operands.Ty} → SSADest language.operands.Ty ty →
    List (Sigma (SSAValue language.operands.Ty))
  | ty, .reg v => [⟨ty, v⟩]
  | _, .place _ => []

/-- The registers an op defines: the `.reg` destinations of a located `op`, `destructure` or
`call`, and the destination of a synthetic `load` (typed by the load). A synthetic `transfer`
writes materialized places only and defines none. -/
def opDefs : SpikeOp lang → List (Sigma (SSAValue language.operands.Ty))
  | .located _ (.op dst ..) => destDefs dst
  | .located _ (.destructure _ bindings) => bindings.flatMap fun b => destDefs b.2.2
  | .located _ (.call _ (some d) ..) => destDefs d.2
  | .located _ _ => []
  | .synthetic _ (.load _ dst _) => [⟨_, dst⟩]
  | .synthetic _ (.transfer ..) => []

/-- The registers a block defines: its parameters, then its ops' destinations. -/
def blockDefs (b : SpikeBlock lang) : List (Sigma (SSAValue language.operands.Ty)) :=
  b.params ++ b.body.flatMap opDefs

/-- **The registers a function defines** (every lowered block, in block order). The register
view declares exactly these (`registerDecls`), and formation checks their uniqueness on this same
list (`SpikeSSA.Formed.defsNodup`). -/
def graphDefs (g : SpikeGraph lang) : List (Sigma (SSAValue language.operands.Ty)) :=
  g.blocks.toList.flatMap blockDefs

/-- The declaration of a register at `base`: its root in the register namespace and its type. -/
def regDecl (base : Nat) (d : Sigma (SSAValue language.operands.Ty)) : PlaceId × language.operands.Ty :=
  ((BIR.register base d.2).logical.root, d.1)

/-- The register declarations of a function at `base`. -/
def registerDecls (base : Nat) (g : SpikeGraph lang) : LocalTypes language.operands.Ty :=
  (graphDefs g).map (regDecl base)

/-- One declaration per defined register (the length tie between the view's declarations and
formation's definition list). -/
theorem registerDecls_length (base : Nat) (g : SpikeGraph lang) :
    (registerDecls base g).length = (graphDefs g).length := List.length_map _

/-! ## The register base -/

/-- The largest element of a list of naturals (`0` when empty). -/
def maxOf (l : List Nat) : Nat := l.foldr max 0

theorem le_maxOf {l : List Nat} {x : Nat} (h : x ∈ l) : x ≤ maxOf l := by
  induction l with
  | nil => cases h
  | cons a rest ih =>
    rcases List.mem_cons.mp h with rfl | hr
    · exact Nat.le_max_left _ _
    · exact Nat.le_trans (ih hr) (Nat.le_max_right _ _)

/-- The root a located `beginLifetime`/`endLifetime` names. -/
def opLifetimeRoots : SpikeOp lang → List PlaceId
  | .located _ (.beginLifetime r) => [r]
  | .located _ (.endLifetime r) => [r]
  | _ => []

/-- **The register base of a function**: above every declared local and every root a located
lifetime op names (even an undeclared one), so registers and byte-backed roots occupy disjoint
namespaces. -/
def graphBase (locals : LocalTypes language.operands.Ty) (g : SpikeGraph lang) : Nat :=
  maxOf (List.map (fun e => e.1.id + 1) locals ++
    (g.blocks.toList.flatMap fun b => b.body.flatMap opLifetimeRoots).map (·.id + 1))

theorem local_lt_graphBase {locals : LocalTypes language.operands.Ty} {g : SpikeGraph lang}
    {e : PlaceId × language.operands.Ty} (h : e ∈ locals) : e.1.id < graphBase locals g :=
  le_maxOf (List.mem_append_left _ (List.mem_map_of_mem h))

/-! ## The construction -/

/-- Lower an edge: arguments read registers at `base`. -/
def lowerEdge (base : Nat) (e : CFGEdge (Sigma (SSARead language.operands.Ty lang.literal))) :
    CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal)) :=
  ⟨e.target, e.arguments.map (BIR.operand (lang := lang) base)⟩

/-- Lower a terminator: every SSA read reads its register at `base`. -/
def lowerTerm (base : Nat) : SpikeTerm lang → MemoryTerm lang
  | .jump e => .jump (lowerEdge base e)
  | .branch test yes no =>
    .branch (BIR.registerRead (lang := lang) base test) (lowerEdge base yes) (lowerEdge base no)
  | .ret value => .ret (value.map (BIR.operand (lang := lang) base))
  | .trap kind origin => .trap kind origin
  | .invalid => .invalid

/-- The metadata block: parameters as registers, an EMPTY body, the lowered terminator and the
boundary origins. The ops live only in `bodies`. -/
def metaBlock (base : Nat) (b : SpikeBlock lang) : MemoryBlock lang :=
  ⟨b.id, b.params.map (fun p => ⟨p.1, BIR.register base p.2⟩), [], lowerTerm base b.ending,
    b.boundaryOrigins⟩

def metaGraph (base : Nat) (g : SpikeGraph lang) : MemoryGraph lang :=
  ⟨g.entry, g.blocks.map (metaBlock base)⟩

/-- The decoded bodies of a function's blocks. -/
def loweredBodies (base : Nat) (g : SpikeGraph lang) : AList BlockId (List (MemoryViewOp lang)) :=
  g.blocks.toList.map fun b => (b.id, b.body.map (decodeRegOp base))

/-- The register base of one function entry. -/
abbrev entryBase (e : LocalTypes language.operands.Ty × SpikeGraph lang) : Nat := graphBase e.1 e.2

/-- The register declarations of one function entry. -/
abbrev entryRegs (e : LocalTypes language.operands.Ty × SpikeGraph lang) : LocalTypes language.operands.Ty :=
  registerDecls (entryBase e) e.2

/-- The register base of a function (`0` for an undefined function). -/
def SpikeSSA.baseOf (ssa : SpikeSSA lang profile) (fn : FnId) : Nat :=
  ((AList.lookup ssa.functions fn).map entryBase).getD 0

/-- **The register view's mutable locals**, in the sealed `registerView`'s shape (Contracts.lean,
`registerView`): each function with registers prepends them to its entry, erasing the old one.
Register definitions recur on loop iterations, so their slots are mutable. -/
def regMutableLocals (functions : AList FnId (LocalTypes language.operands.Ty × SpikeGraph lang))
    (table : AList FnId (List PlaceId)) : AList FnId (List PlaceId) :=
  functions.foldl (fun table e =>
    let registers := List.map Prod.fst (entryRegs e.2)
    if registers.isEmpty then table
    else (e.1, registers ++ (AList.lookup table e.1).getD []) :: AList.erase table e.1) table

/-- **The register view of a lowered program.** Locals are materialized; registers are virtual
and mutable (a register definition recurs on loop iterations); layouts pass through. -/
def SpikeSSA.regView (ssa : SpikeSSA lang profile) : SpikeRegView lang profile where
  metaView :=
    { project := ssa.project
      entry := ssa.entry
      signatures := ssa.signatures
      functions := List.map (fun e => (e.1, (e.2.1 ++ entryRegs e.2, metaGraph (entryBase e.2) e.2.2))) ssa.functions
      layouts := ssa.layouts
      storage := List.map (fun e =>
        (e.1, List.map (fun l => (l.1, StorageClass.materialized)) e.2.1 ++
          List.map (fun r => (r.1, StorageClass.virtual)) (entryRegs e.2))) ssa.functions
      mutableLocals := regMutableLocals ssa.functions ssa.mutableLocals
      declarations := ssa.declarations }
  bodies := List.map (fun e => (e.1, loweredBodies (entryBase e.2) e.2.2)) ssa.functions

/-! ## Formation (the ported `RegisterFormation` clauses) -/

/-- Clause 2 (layout owners) for one layout table: its function is defined and every slot of the
table is a declared local of that function. Stated on the lookup, so formation is decidable. -/
def LayoutOwnersLocal (functions : AList FnId (LocalTypes language.operands.Ty × SpikeGraph lang))
    (layEntry : FnId × AList PlaceId Layout) : Prop :=
  match AList.lookup functions layEntry.1 with
  | some (locals, _) => ∀ slot ∈ layEntry.2, (AList.lookup locals slot.1).isSome = true
  | none => False

instance (functions : AList FnId (LocalTypes language.operands.Ty × SpikeGraph lang))
    (layEntry : FnId × AList PlaceId Layout) : Decidable (LayoutOwnersLocal functions layEntry) := by
  unfold LayoutOwnersLocal; split <;> infer_instance

/-- **Formation of the lowered program**: only the `RegisterFormation` clauses
(Formation.lean, `NormalizedRegProgram.Formed`) the renaming proof uses, each stated on the same
lists the construction reads. It is decidable, so a concrete program is formed `by decide`. -/
structure SpikeSSA.Formed (ssa : SpikeSSA lang profile) : Prop where
  /-- Clause 6 (function-wide unique register definitions), on the shared list `graphDefs`. -/
  defsNodup : ∀ e ∈ ssa.functions, ((graphDefs e.2.2).map (·.2.id)).Nodup
  /-- Clause 2 (layout owners): every slot of a function's layout table is a declared local of
  that function. -/
  layoutSlotsLocal : ∀ layEntry ∈ ssa.layouts, LayoutOwnersLocal ssa.functions layEntry
  /-- Clause 1 (distinct function ids): one entry per function, so the register view's lookups
  (here `regMutableLocals`, built by the sealed fold) agree with the program's. -/
  fnNodup : (List.map Prod.fst ssa.functions).Nodup

instance SpikeSSA.decFormed (ssa : SpikeSSA lang profile) : Decidable ssa.Formed :=
  decidable_of_iff ((∀ e ∈ ssa.functions, ((graphDefs e.2.2).map (·.2.id)).Nodup) ∧
      (∀ layEntry ∈ ssa.layouts, LayoutOwnersLocal ssa.functions layEntry) ∧
      (List.map Prod.fst ssa.functions).Nodup)
    ⟨fun h => ⟨h.1, h.2.1, h.2.2⟩, fun h => ⟨h.1, h.2, h.3⟩⟩

/-- Formation of a concrete program, by evaluation (`SpikeSSA.Formed.of_decide ssa rfl`). -/
theorem SpikeSSA.Formed.of_decide (ssa : SpikeSSA lang profile)
    (h : @decide ssa.Formed (SpikeSSA.decFormed ssa) = true) : ssa.Formed :=
  @of_decide_eq_true _ (SpikeSSA.decFormed ssa) h

/-! ## Lookups through the construction -/

section Lookup

variable {κ α β : Type} [DecidableEq κ]

theorem lookup_map_entry (f : κ × α → β) : ∀ (l : AList κ α) (k : κ),
    AList.lookup (List.map (fun e => (e.1, f e)) l) k = (AList.lookup l k).map fun v => f (k, v)
  | [], _ => rfl
  | (k', a) :: l, k => by
    simp only [List.map_cons, AList.lookup]
    by_cases h : k' = k
    · subst h; simp
    · simp [h, lookup_map_entry f l k]

theorem lookup_none_of_not_mem {l : AList κ α} {k : κ} (h : ∀ e ∈ l, e.1 ≠ k) :
    AList.lookup l k = none := by
  induction l with
  | nil => rfl
  | cons e rest ih =>
    obtain ⟨k', a'⟩ := e
    have hk : k' ≠ k := h _ List.mem_cons_self
    simp only [AList.lookup, hk, ↓reduceIte]
    exact ih fun e he => h e (List.mem_cons_of_mem _ he)

theorem lookup_map_find {γ : Type} (f : γ → κ) (g : γ → α) (l : List γ) (k : κ) :
    AList.lookup (List.map (fun b => (f b, g b)) l) k = (l.find? (fun b => decide (f b = k))).map g := by
  induction l with
  | nil => rfl
  | cons b rest ih =>
    simp only [List.map_cons, AList.lookup, List.find?_cons]
    by_cases h : f b = k
    · simp [h]
    · simp [h, ih]

end Lookup

variable {ssa : SpikeSSA lang profile} {fn : FnId} {locals : LocalTypes language.operands.Ty}
  {g : SpikeGraph lang}

theorem SpikeSSA.baseOf_eq (h : AList.lookup ssa.functions fn = some (locals, g)) :
    ssa.baseOf fn = graphBase locals g := by
  simp [SpikeSSA.baseOf, h]

theorem SpikeSSA.regView_graphAt (h : AList.lookup ssa.functions fn = some (locals, g)) :
    ssa.regView.metaView.graphAt fn = some (metaGraph (graphBase locals g) g) := by
  simp [SpikeSSA.regView, Memory.graphAt, lookup_map_entry, h]

theorem SpikeSSA.regView_graphAt_none (h : AList.lookup ssa.functions fn = none) :
    ssa.regView.metaView.graphAt fn = none := by
  simp [SpikeSSA.regView, Memory.graphAt, lookup_map_entry, h]

/-- The two programs define the same functions. -/
theorem SpikeSSA.regView_graphAt_isSome (fn : FnId) :
    (ssa.regView.metaView.graphAt fn).isSome = (AList.lookup ssa.functions fn).isSome := by
  cases h : AList.lookup ssa.functions fn with
  | none => rw [SpikeSSA.regView_graphAt_none h]; rfl
  | some e => obtain ⟨locals, g⟩ := e; rw [SpikeSSA.regView_graphAt h]; rfl

/-- The metadata block at `b` is the lowered block's `metaBlock`. -/
theorem SpikeSSA.regView_blockAt (h : AList.lookup ssa.functions fn = some (locals, g))
    (s : MemoryRegisters language profile) (hs : s.frame = fn) :
    ssa.regView.metaView.blockAt s =
      (g.blocks.toList.find? (·.id == s.block)).map (metaBlock (graphBase locals g)) := by
  simp only [Memory.blockAt, hs, SpikeSSA.regView_graphAt h]
  show (Array.map (metaBlock (graphBase locals g)) g.blocks).find? (·.id == s.block) = _
  rw [← Array.find?_toList, Array.toList_map, List.find?_map]; rfl

/-- **The body at `b` is the lowered block's decoded body** (the one body carrier). -/
theorem SpikeSSA.regView_bodyAt (h : AList.lookup ssa.functions fn = some (locals, g)) (b : BlockId) :
    ssa.regView.bodyAt fn b =
      (g.blocks.toList.find? (·.id == b)).map fun blk => blk.body.map (decodeRegOp (graphBase locals g)) := by
  unfold SpikeRegView.bodyAt
  rw [show ssa.regView.bodies = List.map (fun e => (e.1, loweredBodies (entryBase e.2) e.2.2)) ssa.functions
    from rfl, lookup_map_entry, h]
  show AList.lookup (loweredBodies (graphBase locals g) g) b = _
  rw [loweredBodies, lookup_map_find]
  congr 1

/-- A metadata block has an empty body: `bodies` is the only body carrier. -/
theorem SpikeSSA.regView_blockAt_body (s : MemoryRegisters language profile) {blk : MemoryBlock lang}
    (hb : ssa.regView.metaView.blockAt s = some blk) : blk.body = [] := by
  cases h : AList.lookup ssa.functions s.frame with
  | none =>
    simp [Memory.blockAt, SpikeSSA.regView_graphAt_none h] at hb
  | some e =>
    obtain ⟨locals, g⟩ := e
    rw [SpikeSSA.regView_blockAt h s rfl] at hb
    obtain ⟨b, -, rfl⟩ := Option.map_eq_some_iff.mp hb
    rfl

/-- A body at the running block means a metadata block there: the two are built from the same
lowered block. -/
theorem SpikeSSA.regView_blockAt_of_bodyAt {s : MemoryRegisters language profile}
    {body : List (MemoryViewOp lang)} (hb : ssa.regView.bodyAt s.frame s.block = some body) :
    ∃ blk, ssa.regView.metaView.blockAt s = some blk := by
  cases h : AList.lookup ssa.functions s.frame with
  | none =>
    unfold SpikeRegView.bodyAt at hb
    rw [show ssa.regView.bodies = List.map (fun e => (e.1, loweredBodies (entryBase e.2) e.2.2)) ssa.functions
      from rfl, lookup_map_entry, h] at hb
    cases hb
  | some e =>
    obtain ⟨locals, g⟩ := e
    rw [SpikeSSA.regView_bodyAt h] at hb
    obtain ⟨b, hf, -⟩ := Option.map_eq_some_iff.mp hb
    exact ⟨_, by rw [SpikeSSA.regView_blockAt h s rfl, hf]; rfl⟩

theorem SpikeSSA.regView_rootType (h : AList.lookup ssa.functions fn = some (locals, g)) (p : PlaceId) :
    ssa.regView.metaView.rootType fn p = AList.lookup (locals ++ registerDecls (graphBase locals g) g) p := by
  simp [SpikeSSA.regView, Memory.rootType, lookup_map_entry, h]

theorem SpikeSSA.regView_classAt (h : AList.lookup ssa.functions fn = some (locals, g)) (p : PlaceId) :
    ssa.regView.metaView.classAt fn p =
      AList.lookup (List.map (fun l => (l.1, StorageClass.materialized)) locals ++
        List.map (fun r => (r.1, StorageClass.virtual)) (registerDecls (graphBase locals g) g)) p := by
  simp [SpikeSSA.regView, Memory.classAt, lookup_map_entry, h]

theorem SpikeSSA.regView_classAt_none (h : AList.lookup ssa.functions fn = none) (p : PlaceId) :
    ssa.regView.metaView.classAt fn p = none := by
  simp [SpikeSSA.regView, Memory.classAt, lookup_map_entry, h]

theorem SpikeSSA.regView_rootType_none (h : AList.lookup ssa.functions fn = none) (p : PlaceId) :
    ssa.regView.metaView.rootType fn p = none := by
  simp [SpikeSSA.regView, Memory.rootType, lookup_map_entry, h]

/-- With distinct function ids, a function's mutable locals are its registers followed by the
program's own entry. -/
theorem regMutableLocals_getD :
    ∀ (functions : AList FnId (LocalTypes language.operands.Ty × SpikeGraph lang))
      (table : AList FnId (List PlaceId)) (fn : FnId), (List.map Prod.fst functions).Nodup →
      (AList.lookup (regMutableLocals functions table) fn).getD [] =
        ((AList.lookup functions fn).map fun v => List.map Prod.fst (entryRegs v)).getD [] ++
          (AList.lookup table fn).getD []
  | [], _, _, _ => rfl
  | e :: fs, table, fn, hN => by
    rw [List.map_cons, List.nodup_cons] at hN
    unfold regMutableLocals
    rw [List.foldl_cons]
    have ih := regMutableLocals_getD fs (let registers := List.map Prod.fst (entryRegs e.2)
      if registers.isEmpty then table
      else (e.1, registers ++ (AList.lookup table e.1).getD []) :: AList.erase table e.1) fn hN.2
    unfold regMutableLocals at ih
    rw [ih]
    by_cases hk : e.1 = fn
    · subst hk
      have hNone : AList.lookup fs e.1 = none :=
        lookup_none_of_not_mem fun x hx hEq => hN.1 (hEq ▸ List.mem_map_of_mem hx)
      rw [hNone]
      simp only [Option.map_none, Option.getD_none, List.nil_append, AList.lookup, ↓reduceIte,
        Option.map_some, Option.getD_some]
      split
      · rename_i hE; rw [List.isEmpty_iff.mp hE, List.nil_append]
      · simp [AList.lookup]
    · simp only [AList.lookup, hk, ↓reduceIte]
      split
      · rfl
      · simp only [AList.lookup, hk, ↓reduceIte, ConcreteSpec.Core.AList.lookup_erase]
        simp [Ne.symm hk]

theorem SpikeSSA.regView_mutable (hF : ssa.Formed) (h : AList.lookup ssa.functions fn = some (locals, g)) :
    (AList.lookup ssa.regView.metaView.mutableLocals fn).getD [] =
      List.map Prod.fst (registerDecls (graphBase locals g) g) ++ (AList.lookup ssa.mutableLocals fn).getD [] := by
  show (AList.lookup (regMutableLocals ssa.functions ssa.mutableLocals) fn).getD [] = _
  rw [regMutableLocals_getD _ _ _ hF.fnNodup, h]; rfl

/-- The layouts pass through. -/
theorem SpikeSSA.regView_layouts : ssa.regView.metaView.layouts = ssa.layouts := rfl

/-- The lowered blocks of a function: each block id holds its lowered ops and boundary origins. -/
abbrev LoweredBlocks {Ty : Type} (lang : LoweringLanguage Ty) :=
  AList BlockId (List (SpikeOp lang) × List Origin)

/-- The lowered blocks of a function of the program (empty for an undefined function). -/
def SpikeSSA.blocksOf (ssa : SpikeSSA lang profile) (fn : FnId) : LoweredBlocks lang :=
  match AList.lookup ssa.functions fn with
  | some (_, g) => g.blocks.toList.map fun b => (b.id, (b.body, b.boundaryOrigins))
  | none => []

/-- **The register view runs exactly the lowered blocks**: the body of a lowered block is its
decoded ops at the function's base. (This was the `bodiesEq` hypothesis.) -/
theorem SpikeSSA.bodyAt_of_blocksOf {b : BlockId} {body : List (SpikeOp lang)} {bnd : List Origin}
    (h : AList.lookup (ssa.blocksOf fn) b = some (body, bnd)) :
    ssa.regView.bodyAt fn b = some (body.map (decodeRegOp (ssa.baseOf fn))) := by
  unfold SpikeSSA.blocksOf at h
  cases hf : AList.lookup ssa.functions fn with
  | none => rw [hf] at h; cases h
  | some e =>
    obtain ⟨locals, g⟩ := e
    rw [hf] at h
    simp only at h
    rw [lookup_map_find] at h
    obtain ⟨blk, hFind, hEq⟩ := Option.map_eq_some_iff.mp h
    cases hEq
    rw [SpikeSSA.regView_bodyAt hf, SpikeSSA.baseOf_eq hf]
    have : g.blocks.toList.find? (·.id == b) = some blk := by
      rw [← hFind]; congr 1
    rw [this]; rfl

/-! ## The static facts -/

/-- A root at or above the base is not a declared local. -/
theorem lookup_locals_above_base {p : PlaceId} (hp : graphBase locals g ≤ p.id) :
    AList.lookup locals p = none :=
  lookup_none_of_not_mem fun e he hEq => by
    have := local_lt_graphBase (g := g) he
    rw [hEq] at this; omega

theorem lookup_locals_class_above_base {p : PlaceId} (hp : graphBase locals g ≤ p.id) :
    AList.lookup (List.map (fun l => (l.1, StorageClass.materialized)) locals) p = none :=
  lookup_none_of_not_mem fun e he hEq => by
    obtain ⟨l, hl, rfl⟩ := List.mem_map.mp he
    have := local_lt_graphBase (g := g) hl
    simp only at hEq; rw [hEq] at this; omega

/-- A register root is at or above the base. -/
theorem registerDecls_root_ge {base : Nat} {r : PlaceId × language.operands.Ty}
    (h : r ∈ registerDecls (lang := lang) base g) : base ≤ r.1.id := by
  obtain ⟨d, -, rfl⟩ := List.mem_map.mp h
  simp [regDecl, BIR.register]

/-- The register declarations have distinct roots (formation clause 6). -/
theorem registerDecls_nodup {base : Nat} (hn : ((graphDefs g).map (·.2.id)).Nodup) :
    (List.map Prod.fst (registerDecls (lang := lang) base g)).Nodup := by
  rw [registerDecls, List.map_map]
  rw [show (Prod.fst ∘ regDecl base) = (fun i : Nat => (⟨base + i⟩ : PlaceId)) ∘
      (fun x : Sigma (SSAValue language.operands.Ty) => x.2.id) from rfl, ← List.map_map]
  unfold List.Nodup; rw [List.pairwise_map]
  exact hn.imp fun hab heq => hab (by have := congrArg PlaceId.id heq; simp only at this; omega)

theorem SpikeSSA.Formed.defsNodup_of (hF : ssa.Formed) (h : AList.lookup ssa.functions fn = some (locals, g)) :
    ((graphDefs g).map (·.2.id)).Nodup :=
  hF.defsNodup _ (ConcreteSpec.Core.AList.lookup_mem h)

/-- **The register type at `base + v`** for every register the function defines. -/
theorem SpikeSSA.regView_rootType_def (hF : ssa.Formed) (h : AList.lookup ssa.functions fn = some (locals, g))
    {d : Sigma (SSAValue language.operands.Ty)} (hd : d ∈ graphDefs g) :
    ssa.regView.metaView.rootType fn ⟨ssa.baseOf fn + d.2.id⟩ = some d.1 := by
  rw [SpikeSSA.regView_rootType h, SpikeSSA.baseOf_eq h,
    AList.lookup_append_none (lookup_locals_above_base (Nat.le_add_right _ _))]
  exact AList.lookup_of_mem (registerDecls_nodup (hF.defsNodup_of h)) (List.mem_map_of_mem hd)

/-- A block parameter is a defined register. -/
theorem param_mem_graphDefs {b : SpikeBlock lang} (hb : b ∈ g.blocks.toList)
    {p : Sigma (SSAValue language.operands.Ty)} (hp : p ∈ b.params) : p ∈ graphDefs g :=
  List.mem_flatMap.mpr ⟨b, hb, List.mem_append_left _ hp⟩

/-- An op's register destination is a defined register. -/
theorem opDef_mem_graphDefs {b : SpikeBlock lang} (hb : b ∈ g.blocks.toList) {op : SpikeOp lang}
    (hop : op ∈ b.body) {d : Sigma (SSAValue language.operands.Ty)} (hd : d ∈ opDefs op) : d ∈ graphDefs g :=
  List.mem_flatMap.mpr ⟨b, hb, List.mem_append_right _ (List.mem_flatMap.mpr ⟨op, hop, hd⟩)⟩

/-- A lowered block of a function is a block of its graph. -/
theorem SpikeSSA.mem_of_blocksOf {b : BlockId} {body : List (SpikeOp lang)} {bnd : List Origin}
    (h : AList.lookup (ssa.blocksOf fn) b = some (body, bnd)) :
    ∃ (locals : LocalTypes language.operands.Ty) (g : SpikeGraph lang) (blk : SpikeBlock lang),
      AList.lookup ssa.functions fn = some (locals, g) ∧ blk ∈ g.blocks.toList ∧ blk.body = body := by
  unfold SpikeSSA.blocksOf at h
  cases hf : AList.lookup ssa.functions fn with
  | none => rw [hf] at h; cases h
  | some e =>
    obtain ⟨locals, g⟩ := e
    rw [hf] at h
    simp only at h
    rw [lookup_map_find] at h
    obtain ⟨blk, hFind, hEq⟩ := Option.map_eq_some_iff.mp h
    cases hEq
    exact ⟨locals, g, blk, rfl, List.mem_of_find?_eq_some hFind, rfl⟩

/-- **A body of the register view is a lowered block's decoded body** (the converse of
`SpikeSSA.bodyAt_of_blocksOf`): the view has no other body carrier. -/
theorem SpikeSSA.lowered_of_bodyAt {b : BlockId} {ops : List (MemoryViewOp lang)}
    (h : ssa.regView.bodyAt fn b = some ops) :
    ∃ (locals : LocalTypes language.operands.Ty) (g : SpikeGraph lang) (blk : SpikeBlock lang),
      AList.lookup ssa.functions fn = some (locals, g) ∧ blk ∈ g.blocks.toList ∧
      ops = blk.body.map (decodeRegOp (ssa.baseOf fn)) := by
  cases hf : AList.lookup ssa.functions fn with
  | none =>
    unfold SpikeRegView.bodyAt at h
    rw [show ssa.regView.bodies = List.map (fun e => (e.1, loweredBodies (entryBase e.2) e.2.2)) ssa.functions
      from rfl, lookup_map_entry, hf] at h
    cases h
  | some e =>
    obtain ⟨locals, g⟩ := e
    rw [SpikeSSA.regView_bodyAt hf] at h
    obtain ⟨blk, hFind, hEq⟩ := Option.map_eq_some_iff.mp h
    exact ⟨locals, g, blk, rfl, List.mem_of_find?_eq_some hFind, by rw [← hEq, SpikeSSA.baseOf_eq hf]⟩

/-- **A lowered call with destination `sDst`** in function `fn`: some lowered block of `fn` holds
a located call writing `sDst`. The caller side of a call records it (`CallerRel.lowered`), so the
return's register destination is typed by the program (`CallLowered.regType`). -/
def CallLowered (ssa : SpikeSSA lang profile) (fn : FnId) (sDst : Option (Sigma (SSADest language.operands.Ty))) :
    Prop :=
  ∃ (b : BlockId) (sBody : List (SpikeOp lang)) (sBnd : List Origin) (orig : Origin) (callee : FnId)
    (sArgs : List (Sigma (SSARead language.operands.Ty lang.literal))) (checks : List OperationCheck),
    AList.lookup (ssa.blocksOf fn) b = some (sBody, sBnd) ∧
    (RegOp.located orig (.call callee sDst sArgs checks) : SpikeOp lang) ∈ sBody

/-- **The register destination of a lowered call is typed** at the function's base: it is a
defined register (`opDefs`, `graphDefs`), so formation types it. -/
theorem CallLowered.regType (hF : ssa.Formed) {ty : language.operands.Ty} {v : SSAValue language.operands.Ty ty}
    (h : CallLowered ssa fn (some ⟨ty, .reg v⟩)) :
    ssa.regView.metaView.rootType fn ⟨ssa.baseOf fn + v.id⟩ = some ty := by
  obtain ⟨b, sBody, sBnd, orig, callee, sArgs, checks, hLook, hMem⟩ := h
  obtain ⟨locals, g, blk, hf, hb, rfl⟩ := SpikeSSA.mem_of_blocksOf hLook
  exact SpikeSSA.regView_rootType_def (d := ⟨ty, v⟩) hF hf
    (opDef_mem_graphDefs hb hMem (by simp [opDefs, destDefs]))

/-- **The register type of a block parameter.** -/
theorem SpikeSSA.regView_paramType (hF : ssa.Formed) (h : AList.lookup ssa.functions fn = some (locals, g))
    {b : SpikeBlock lang} (hb : b ∈ g.blocks.toList) {p : Sigma (SSAValue language.operands.Ty)}
    (hp : p ∈ b.params) :
    ssa.regView.metaView.rootType fn ⟨ssa.baseOf fn + p.2.id⟩ = some p.1 :=
  SpikeSSA.regView_rootType_def hF h (param_mem_graphDefs hb hp)

/-- **The register type of a metadata block parameter**: a parameter `BIR.register base v` at
type `ty` of a block of the register view's graph is a register of type `ty` (the capture and
header registers of an edge, the entry registers). Stated on the graph lookup, for any block
predicate. -/
theorem SpikeSSA.regView_graphParamType (hF : ssa.Formed) {fn : FnId} {g' : MemoryGraph lang}
    (hg' : ssa.regView.metaView.graphAt fn = some g') {pr : MemoryBlock lang → Bool}
    {blk : MemoryBlock lang} (hb : g'.blocks.find? pr = some blk) {ty : language.operands.Ty}
    {v : SSAValue language.operands.Ty ty}
    (hp : (⟨ty, BIR.register (ssa.baseOf fn) v⟩ : Sigma (MemoryPlace language.operands.Ty)) ∈ blk.params) :
    ssa.regView.metaView.rootType fn ⟨ssa.baseOf fn + v.id⟩ = some ty := by
  cases h : AList.lookup ssa.functions fn with
  | none => rw [SpikeSSA.regView_graphAt_none h] at hg'; cases hg'
  | some e =>
    obtain ⟨locals, g⟩ := e
    rw [SpikeSSA.regView_graphAt h] at hg'
    cases (Option.some.inj hg')
    change (Array.map (metaBlock (graphBase locals g)) g.blocks).find? pr = some blk at hb
    rw [← Array.find?_toList, Array.toList_map, List.find?_map] at hb
    obtain ⟨sb, hbf, rfl⟩ := Option.map_eq_some_iff.mp hb
    obtain ⟨⟨pt, pv⟩, hpm, hEq⟩ := List.mem_map.mp hp
    rw [SpikeSSA.baseOf_eq h] at hEq ⊢
    obtain ⟨rfl, hh⟩ := Sigma.mk.inj hEq
    have hid : pv.id = v.id := by
      have := eq_of_heq hh
      simp only [BIR.register, MemoryPlace.mk.injEq, Place.mk.injEq, PlaceId.mk.injEq] at this
      omega
    have hT := SpikeSSA.regView_paramType hF h (List.mem_of_find?_eq_some hbf) hpm
    rw [SpikeSSA.baseOf_eq h] at hT
    rw [← hid]; exact hT

/-- `regView_graphParamType` on the block lookup of a state. -/
theorem SpikeSSA.regView_blockParamType (hF : ssa.Formed) (s : MemoryRegisters language profile)
    {blk : MemoryBlock lang} (hb : ssa.regView.metaView.blockAt s = some blk) {ty : language.operands.Ty}
    {v : SSAValue language.operands.Ty ty}
    (hp : (⟨ty, BIR.register (ssa.baseOf s.frame) v⟩ : Sigma (MemoryPlace language.operands.Ty)) ∈ blk.params) :
    ssa.regView.metaView.rootType s.frame ⟨ssa.baseOf s.frame + v.id⟩ = some ty := by
  unfold Memory.blockAt at hb
  cases hg : ssa.regView.metaView.graphAt s.frame with
  | none => rw [hg] at hb; cases hb
  | some g' => rw [hg] at hb; exact SpikeSSA.regView_graphParamType hF hg hb hp

/-- A root at or above the base is virtual iff it is a register root, and then it is typed. -/
theorem SpikeSSA.regView_classAt_virtual (h : AList.lookup ssa.functions fn = some (locals, g)) {p : PlaceId}
    (hc : ssa.regView.metaView.classAt fn p = some .virtual) :
    ∃ ty, (p, ty) ∈ registerDecls (graphBase locals g) g := by
  rw [SpikeSSA.regView_classAt h] at hc
  cases hl : AList.lookup (List.map (fun l => (l.1, StorageClass.materialized)) locals) p with
  | some c =>
    rw [AList.lookup_append_some hl] at hc
    obtain ⟨l, -, hEq⟩ := List.mem_map.mp (ConcreteSpec.Core.AList.lookup_mem hl)
    simp only [Prod.mk.injEq] at hEq; rw [← hEq.2] at hc; cases hc
  | none =>
    rw [AList.lookup_append_none hl] at hc
    obtain ⟨r, hr, hEq⟩ := List.mem_map.mp (ConcreteSpec.Core.AList.lookup_mem hc)
    simp only [Prod.mk.injEq] at hEq
    exact ⟨r.2, by rw [← hEq.1]; exact hr⟩

/-- A materialized root of the register view is a declared local of the lowered program. -/
theorem SpikeSSA.regView_classAt_materialized (h : AList.lookup ssa.functions fn = some (locals, g))
    {p : PlaceId} (hc : ssa.regView.metaView.classAt fn p = some .materialized) :
    ∃ ty, (p, ty) ∈ locals := by
  rw [SpikeSSA.regView_classAt h] at hc
  cases hl : AList.lookup (List.map (fun l => (l.1, StorageClass.materialized)) locals) p with
  | some c =>
    obtain ⟨l, hlm, hEq⟩ := List.mem_map.mp (ConcreteSpec.Core.AList.lookup_mem hl)
    simp only [Prod.mk.injEq] at hEq
    exact ⟨l.2, by rw [← hEq.1]; exact hlm⟩
  | none =>
    rw [AList.lookup_append_none hl] at hc
    obtain ⟨r, -, hEq⟩ := List.mem_map.mp (ConcreteSpec.Core.AList.lookup_mem hc)
    simp only [Prod.mk.injEq] at hEq; cases hEq.2

/-- A materialized root of the register view lies below the function's register base. -/
theorem SpikeSSA.regView_matBelowBase {fn : FnId} {p : PlaceId}
    (hc : ssa.regView.metaView.classAt fn p = some .materialized) : p.id < ssa.baseOf fn := by
  cases h : AList.lookup ssa.functions fn with
  | none => rw [SpikeSSA.regView_classAt_none h] at hc; cases hc
  | some e =>
    obtain ⟨locals, g⟩ := e
    obtain ⟨ty, hm⟩ := SpikeSSA.regView_classAt_materialized h hc
    rw [SpikeSSA.baseOf_eq h]; exact local_lt_graphBase (e := (p, ty)) hm

/-- Every virtual root of the register view is typed. -/
theorem SpikeSSA.regView_virtTyped (fn : FnId) (p : PlaceId)
    (hc : ssa.regView.metaView.classAt fn p = some .virtual) :
    ∃ ty, ssa.regView.metaView.rootType fn p = some ty := by
  cases h : AList.lookup ssa.functions fn with
  | none => rw [SpikeSSA.regView_classAt_none h] at hc; cases hc
  | some e =>
    obtain ⟨locals, g⟩ := e
    obtain ⟨ty, hr⟩ := SpikeSSA.regView_classAt_virtual h hc
    rw [SpikeSSA.regView_rootType h, AList.lookup_append_none (lookup_locals_above_base (registerDecls_root_ge hr))]
    exact ConcreteSpec.Core.AList.lookup_isSome_of_mem hr

/-- **`regClassAboveBase`**: every virtual root of the register view is at or above the base. -/
theorem SpikeSSA.regView_classAboveBase (fn : FnId) (p : PlaceId)
    (hc : ssa.regView.metaView.classAt fn p = some .virtual) : ssa.baseOf fn ≤ p.id := by
  cases h : AList.lookup ssa.functions fn with
  | none => rw [SpikeSSA.regView_classAt_none h] at hc; cases hc
  | some e =>
    obtain ⟨locals, g⟩ := e
    obtain ⟨ty, hr⟩ := SpikeSSA.regView_classAt_virtual h hc
    rw [SpikeSSA.baseOf_eq h]; exact registerDecls_root_ge hr

/-- **`regVirtual`**: a typed root at `base + v` is virtual, has no layout and is mutable. -/
theorem SpikeSSA.regView_regVirtual (hF : ssa.Formed) (fn : FnId) (v : Nat) (ty : language.operands.Ty)
    (ht : ssa.regView.metaView.rootType fn ⟨ssa.baseOf fn + v⟩ = some ty) :
    ssa.regView.metaView.classAt fn ⟨ssa.baseOf fn + v⟩ = some .virtual ∧
    ssa.regView.metaView.layoutAt fn ⟨ssa.baseOf fn + v⟩ = none ∧
    ((AList.lookup ssa.regView.metaView.mutableLocals fn).getD []).contains ⟨ssa.baseOf fn + v⟩ = true := by
  cases h : AList.lookup ssa.functions fn with
  | none => rw [SpikeSSA.regView_rootType_none h] at ht; cases ht
  | some e =>
    obtain ⟨locals, g⟩ := e
    have hb := SpikeSSA.baseOf_eq h
    have hAbove : graphBase locals g ≤ (⟨ssa.baseOf fn + v⟩ : PlaceId).id := by
      rw [hb]; exact Nat.le_add_right _ _
    rw [SpikeSSA.regView_rootType h, AList.lookup_append_none (lookup_locals_above_base hAbove)] at ht
    have hMem := ConcreteSpec.Core.AList.lookup_mem ht
    refine ⟨?_, ?_, ?_⟩
    · rw [SpikeSSA.regView_classAt h, AList.lookup_append_none (lookup_locals_class_above_base hAbove)]
      have hm : (⟨ssa.baseOf fn + v⟩, StorageClass.virtual) ∈
          List.map (fun r => (r.1, StorageClass.virtual)) (registerDecls (graphBase locals g) g) :=
        List.mem_map.mpr ⟨_, hMem, rfl⟩
      obtain ⟨c, hc⟩ := ConcreteSpec.Core.AList.lookup_isSome_of_mem hm
      obtain ⟨r, -, hEq⟩ := List.mem_map.mp (ConcreteSpec.Core.AList.lookup_mem hc)
      simp only [Prod.mk.injEq] at hEq; rw [hc, ← hEq.2]
    · simp only [Memory.layoutAt, SpikeSSA.regView_layouts]
      cases hT : AList.lookup ssa.layouts fn with
      | none => rfl
      | some tbl =>
        cases hS : AList.lookup tbl ⟨ssa.baseOf fn + v⟩ with
        | none => exact hS
        | some l =>
          exfalso
          have hSlots := hF.layoutSlotsLocal _ (ConcreteSpec.Core.AList.lookup_mem hT)
          simp only [LayoutOwnersLocal, h] at hSlots
          have := hSlots _ (ConcreteSpec.Core.AList.lookup_mem hS)
          rw [lookup_locals_above_base hAbove] at this; cases this
    · rw [SpikeSSA.regView_mutable hF h]
      simp only [List.contains_iff_mem, List.mem_append]
      exact Or.inl (List.mem_map.mpr ⟨_, hMem, rfl⟩)

/-- **Every metadata block parameter is a virtual register** (storage tag and class), for a formed
program: a parameter is `BIR.register base` of a lowered block parameter, which formation
declares. Stated on the block lookup (`Memory.blockAt` unfolds to it) so that it applies to states
of any language over the same types. -/
theorem SpikeSSA.regView_params_virtual (hF : ssa.Formed) (fn : FnId) (b : BlockId)
    {blk : MemoryBlock lang}
    (hb' : (ssa.regView.metaView.graphAt fn).bind (fun g => g.blocks.find? (·.id == b)) = some blk) :
    ∀ p ∈ blk.params, p.2.storage = .virtual ∧
      ssa.regView.metaView.classAt fn p.2.logical.root = some .virtual := by
  cases h : AList.lookup ssa.functions fn with
  | none => rw [SpikeSSA.regView_graphAt_none h] at hb'; cases hb'
  | some e =>
    obtain ⟨locals, g⟩ := e
    rw [SpikeSSA.regView_graphAt h, Option.bind_some] at hb'
    change (Array.map (metaBlock (graphBase locals g)) g.blocks).find? (·.id == b) = some blk at hb'
    rw [← Array.find?_toList, Array.toList_map, List.find?_map] at hb'
    obtain ⟨sb, hbf, rfl⟩ := Option.map_eq_some_iff.mp hb'
    have hbm := List.mem_of_find?_eq_some hbf
    intro p hp
    obtain ⟨q, hq, rfl⟩ := List.mem_map.mp hp
    refine ⟨rfl, ?_⟩
    have hT := SpikeSSA.regView_paramType hF h hbm hq
    have hV := (SpikeSSA.regView_regVirtual hF fn q.2.id q.1 hT).1
    rw [SpikeSSA.baseOf_eq h] at hV
    exact hV

/-- **A lowered block's parameters are distinct registers** of a formed program (clause 6: they
are defined registers, `blockDefs`, and every register is defined once). -/
theorem SpikeSSA.regView_params_nodup (hF : ssa.Formed) (fn : FnId) (b : BlockId)
    {blk : MemoryBlock lang}
    (hb' : (ssa.regView.metaView.graphAt fn).bind (fun g => g.blocks.find? (·.id == b)) = some blk) :
    (blk.params.map fun p => p.2.logical.root).Nodup := by
  cases h : AList.lookup ssa.functions fn with
  | none => rw [SpikeSSA.regView_graphAt_none h] at hb'; cases hb'
  | some e =>
    obtain ⟨locals, g⟩ := e
    rw [SpikeSSA.regView_graphAt h, Option.bind_some] at hb'
    change (Array.map (metaBlock (graphBase locals g)) g.blocks).find? (·.id == b) = some blk at hb'
    rw [← Array.find?_toList, Array.toList_map, List.find?_map] at hb'
    obtain ⟨sb, hbf, rfl⟩ := Option.map_eq_some_iff.mp hb'
    have hbm := List.mem_of_find?_eq_some hbf
    have hD := hF.defsNodup_of h
    obtain ⟨l1, l2, hl⟩ := List.append_of_mem hbm
    rw [graphDefs, hl, List.flatMap_append, List.flatMap_cons, List.map_append, List.map_append] at hD
    have hB := (List.nodup_append.mp (List.nodup_append.mp hD).2.1).1
    rw [blockDefs, List.map_append] at hB
    have hP : (sb.params.map (·.2.id)).Nodup := (List.nodup_append.mp hB).1
    rw [show (metaBlock (graphBase locals g) sb).params.map (fun p => p.2.logical.root) =
        (sb.params.map (·.2.id)).map (fun n => (⟨graphBase locals g + n⟩ : PlaceId)) by
      simp only [metaBlock, List.map_map]; rfl]
    refine List.Pairwise.map _ (fun a b hne hab => hne ?_) hP
    have := congrArg PlaceId.id hab; simp only at this; omega

/-- **The register view's layouts are well formed** when the program's layouts are those of a
well-formed `Memory` program (the header agreement). -/
theorem SpikeSSA.regView_layoutsWF {mem : Memory lang profile} (hL : ssa.layouts = mem.layouts)
    (wf : mem.LayoutsWF) : ssa.regView.metaView.LayoutsWF := by
  unfold Memory.LayoutsWF; rw [SpikeSSA.regView_layouts, hL]; exact wf

/-! ## Whole virtual places, by construction -/

/-- Every place a register-view op names is whole. A synthetic `transfer` writes materialized
places (by type), so only its reads count. -/
def ViewOpWhole : MemoryViewOp lang → Prop
  | .located _ inst => InstWhole inst
  | .synthetic _ (.transfer _ args) => ∀ a ∈ args, ReadWhole a.2
  | .synthetic _ (.load _ dst src) => PlaceWhole dst ∧ PlaceWhole src

/-- **Static: every `.virtual`-tagged place the register view names is whole**, in the metadata
blocks (parameters and terminators) and in the bodies. -/
def SpikeRegView.VirtualPlacesWhole (rv : SpikeRegView lang profile) : Prop :=
  rv.metaView.VirtualPlacesWhole ∧ ∀ e ∈ rv.bodies, ∀ b ∈ e.2, ∀ op ∈ b.2, ViewOpWhole op

theorem register_whole (base : Nat) {ty : language.operands.Ty} (v : SSAValue language.operands.Ty ty) :
    PlaceWhole (BIR.register base v) := fun _ => rfl

theorem materialized_whole {ty : language.operands.Ty} (p : Place language.operands.Ty ty) :
    PlaceWhole (⟨p, .materialized⟩ : MemoryPlace language.operands.Ty ty) := fun h => by cases h

theorem registerRead_whole (base : Nat) {ty : language.operands.Ty}
    (r : SSARead language.operands.Ty lang.literal ty) : ReadWhole (BIR.registerRead (lang := lang) base r) := by
  cases r with
  | literal _ => exact trivial
  | value v =>
    show ReadWhole (if language.operands.isCopy ty then MemoryRead.copy (BIR.register base v)
      else MemoryRead.move (BIR.register base v))
    split
    · exact register_whole base v
    · exact register_whole base v

theorem operand_whole (base : Nat) (a : Sigma (SSARead language.operands.Ty lang.literal)) :
    ReadWhole (BIR.operand (lang := lang) base a).2 := registerRead_whole base a.2

theorem decodeArgs_whole (base : Nat) : {types : List language.operands.Ty} →
    (args : Args (SSARead language.operands.Ty lang.literal) types) → ArgsWhole (decodeArgs base args)
  | _, .nil => trivial
  | _, .cons r rest => ⟨registerRead_whole base r, decodeArgs_whole base rest⟩

theorem decodeDest_whole (base : Nat) {ty : language.operands.Ty} (d : SSADest language.operands.Ty ty) :
    PlaceWhole (decodeDest base d) := by
  cases d with
  | reg v => exact register_whole base v
  | place p => exact materialized_whole p

theorem decodeRegOp_whole (base : Nat) (op : SpikeOp lang) : ViewOpWhole (decodeRegOp base op) := by
  rcases op with ⟨o, i⟩ | ⟨site, s⟩
  · cases i with
    | op dst f args checks addrs =>
      exact ⟨decodeDest_whole base dst, decodeArgs_whole base args, by
        intro a ha; obtain ⟨p, -, rfl⟩ := List.mem_map.mp ha; exact materialized_whole _⟩
    | destructure src bindings =>
      refine ⟨?_, ?_⟩
      · cases src with
        | register v => exact register_whole base v
        | materialized p => exact materialized_whole p
      · intro b hb; obtain ⟨b', -, rfl⟩ := List.mem_map.mp hb; exact decodeDest_whole base _
    | assign dst src => exact ⟨materialized_whole dst, registerRead_whole base src⟩
    | beginLifetime _ => exact trivial
    | endLifetime _ => exact trivial
    | call callee dst args checks =>
      refine ⟨?_, ?_⟩
      · intro d hd
        cases dst with
        | none => cases hd
        | some d' => cases hd; exact decodeDest_whole base _
      · intro a ha; obtain ⟨a', -, rfl⟩ := List.mem_map.mp ha; exact operand_whole base a'
  · cases s with
    | transfer dests args =>
      intro a ha; obtain ⟨a', -, rfl⟩ := List.mem_map.mp ha; exact operand_whole base a'
    | load mode dst src => exact ⟨register_whole base dst, materialized_whole src⟩

theorem lowerEdge_whole (base : Nat) (e : CFGEdge (Sigma (SSARead language.operands.Ty lang.literal))) :
    EdgeWhole (lowerEdge (lang := lang) base e) := by
  intro a ha; obtain ⟨a', -, rfl⟩ := List.mem_map.mp ha; exact operand_whole base a'

theorem metaBlock_whole (base : Nat) (b : SpikeBlock lang) : BlockWhole (metaBlock base b) := by
  refine ⟨?_, ?_, ?_⟩
  · intro p hp; obtain ⟨p', -, rfl⟩ := List.mem_map.mp hp; exact register_whole base p'.2
  · intro _ h; simp [metaBlock] at h
  · show TermWhole (lowerTerm base b.ending)
    cases b.ending with
    | jump e => exact lowerEdge_whole base e
    | branch t y n => exact ⟨registerRead_whole base t, lowerEdge_whole base y, lowerEdge_whole base n⟩
    | ret v =>
      intro a ha
      cases v with
      | none => cases ha
      | some v' => cases ha; exact operand_whole base v'
    | trap _ _ => exact trivial
    | invalid => exact trivial

/-- **`registerView_virtualPlacesWhole`**: the register view names whole virtual places only,
by construction (a register is `⟨base + id, []⟩`; every other place is materialized). -/
theorem SpikeSSA.regView_virtualPlacesWhole (ssa : SpikeSSA lang profile) :
    ssa.regView.VirtualPlacesWhole := by
  refine ⟨?_, ?_⟩
  · intro e he b hb
    obtain ⟨e', -, rfl⟩ := List.mem_map.mp he
    simp only [metaGraph, Array.toList_map] at hb
    obtain ⟨b', -, rfl⟩ := List.mem_map.mp hb
    exact metaBlock_whole _ b'
  · intro e he b hb op hop
    obtain ⟨e', -, rfl⟩ := List.mem_map.mp he
    obtain ⟨b', -, rfl⟩ := List.mem_map.mp hb
    obtain ⟨op', -, rfl⟩ := List.mem_map.mp hop
    exact decodeRegOp_whole _ op'

end RegView

end Concrete.Memory.SSARenamingSpike
