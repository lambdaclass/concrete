import Concrete.Memory.SSARenamingTermClause
import Concrete.Memory.SSARenamingRegView

/-!
# The point relation and the program renaming (IR1 spike, unsealed)

Until now `R` related the two states' frame-local data only. The program points were tracked
outside it, so `EdgeRenaming.simulates` and `branch_simulates_at` took the lowered block, its
body and the lowered PC as hypotheses (`hBodyB`, `hBlkB`, `hPCB`), and `R` at the source block's
end under that block's end `rho`. This file puts the program point inside the relation:

- `ProgramRenaming mem ssa`: the whole-program record, indexed by the lowered program `ssa`.
  The target is `ssa.regView`; the register base (`ssa.baseOf`) and the lowered blocks
  (`ssa.blocksOf`) are computed from `ssa`, not chosen. It holds the renaming witness of every
  function, the header agreement, `ProgCompat`, every function's `RenamingOf`, and the
  equality of the function inventories. Formation of `ssa` (`SpikeSSA.Formed`) is not a field:
  it is the lowering's formation output, a separate premise of the theorems that use it, so the
  renaming check does not re-check formation.
- `PointRel`: the point relation of one frame. The `Memory` point `(blk, i)` maps to the
  lowered block `blockMap blk` at the offset of instruction `i` in the lowered body. The
  offset is carried by the *residual* renaming derivation: the source instructions from `i`
  on rename from the current `rho` to some `rhoEnd` with lowered ops `opsSuf`, the lowered body
  is `opsPre ++ opsSuf`, and the lowered PC is `opsPre.length` plus the number of synthetic
  loads already run. `rhoEnd` meets the block's terminator clause.
- `ActiveRel`: `R` plus the point relation of the active frame.

The point relation holds only at images of `Memory` points. Inside a split edge the register
view is at the split blocks `S` and `C`, which no `Memory` point maps to. Those states are covered
by the macro-step: one `Memory` transfer is matched by the whole split run
(`EdgeRenaming.simulates`), and the exhaustion variant gives the atomic outcome inside it.

Consequences:
- `PointRel.at_end`: at the end of a source block the residual derivation is empty, so `rho` is
  the block's end `rho`, the lowered PC is the lowered body's length, and the terminator clause
  holds. These were `hBodyB`, `hBlkB`, `hPCB` and the end-`rho` hypothesis.
- `PointRel.entry`: at the entry of a block that the witness maps to itself, the point relation
  holds under the block's entry `rho`, from `RenamingOf.blocksRename`.
- `jump_simulates`, `branch_simulates`: the program-level edge theorems, from `ActiveRel` at
  the source block's end to `ActiveRel` at the target's entry.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open Concrete.Contracts (Steps)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Point

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- One entry parameter of a function. -/
inductive EntrySlot (Ty : Type) where
  | virt (ty : Ty) (x : PlaceId) (p : SSAValue Ty ty)
  | mat (ty : Ty) (pl : Place Ty ty)

namespace EntrySlot

variable {Ty : Type}

def root : EntrySlot Ty → PlaceId
  | .virt _ x _ => x
  | .mat _ pl => pl.root

/-- The `Memory` side of the parameter. -/
def memParam : EntrySlot Ty → Sigma (MemoryPlace Ty)
  | .virt ty x _ => ⟨ty, ⟨⟨x, []⟩, .virtual⟩⟩
  | .mat ty pl => ⟨ty, ⟨pl, .materialized⟩⟩

/-- The header register ids of the virtual parameters. -/
def regIds : List (EntrySlot Ty) → List Nat
  | [] => []
  | .virt _ _ p :: rest => p.id :: regIds rest
  | .mat .. :: rest => regIds rest

end EntrySlot

/-! ## Entry slots (used by `EntryRenames`) -/

/-- The register-view side of the parameter at register base `base`. -/
def EntrySlot.regParam (base : Nat) : EntrySlot language.operands.Ty → Sigma (MemoryPlace language.operands.Ty)
  | .virt ty _ p => ⟨ty, BIR.register base p⟩
  | .mat ty pl => ⟨ty, ⟨pl, .materialized⟩⟩

/-- `rho` re-pointed at each virtual parameter's header register, in parameter order. -/
def rhoAfterEntry : Rho language.operands.Ty lang.literal → List (EntrySlot language.operands.Ty) →
    Rho language.operands.Ty lang.literal
  | rho, [] => rho
  | rho, .virt ty x p :: rest => rhoAfterEntry (updateRho rho x (some ⟨ty, .value p⟩)) rest
  | rho, .mat .. :: rest => rhoAfterEntry rho rest

/-- **The entry clause of a function**, stated once per function (not per call site): the
register view's entry block keeps the `Memory` entry's id; its parameters are the `Memory` entry
parameters in the same order, with each virtual parameter `x` replaced by its header register
`p` at the function's base and each materialized parameter unchanged; the roots and the header
registers are pairwise distinct; each root has its class (a virtual one its type and a typed
header register); and the witness maps the entry to itself with the entry `rho` mapping exactly
the virtual parameters to their header registers. The same order gives both sides the same
layouts for `ParamSpaceFits`, since registers contribute none. -/
def EntryRenames (mem : Memory lang profile) (rv : SpikeRegView lang profile) (base : Nat) (fn : FnId)
    (w : RenamingWitness language.operands.Ty lang.literal) : Prop :=
  ∃ (g g' : MemoryGraph lang) (entryM entryR : MemoryBlock lang) (slots : List (EntrySlot language.operands.Ty)),
    mem.graphAt fn = some g ∧ rv.metaView.graphAt fn = some g' ∧ g'.entry = g.entry ∧
    g.blocks.find? (·.id == g.entry) = some entryM ∧ g'.blocks.find? (·.id == g.entry) = some entryR ∧
    entryM.params = slots.map EntrySlot.memParam ∧ entryR.params = slots.map (EntrySlot.regParam base) ∧
    (slots.map EntrySlot.root).Nodup ∧ (EntrySlot.regIds slots).Nodup ∧
    (∀ s ∈ slots, match s with
      | .virt ty x _ => mem.classAt fn x = some .virtual ∧ mem.rootType fn x = some ty
      | .mat _ pl => mem.classAt fn pl.root = some .materialized) ∧
    w.blockMap g.entry = some g.entry ∧
    w.entryRho g.entry = rhoAfterEntry (fun _ => none) slots

/-- **The entry slots with their register types**: `EntryRenames`'s slot facts, plus each virtual
slot's header register typed by the construction (`SpikeSSA.regView_graphParamType`) when the
lowered program is formed. -/
theorem entrySlots_typed {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hF : ssa.Formed)
    {fn : FnId} {g' : MemoryGraph lang} {b : BlockId} {entryR : MemoryBlock lang}
    {slots : List (EntrySlot language.operands.Ty)}
    (hg' : ssa.regView.metaView.graphAt fn = some g') (hfR : g'.blocks.find? (·.id == b) = some entryR)
    (hpR : entryR.params = slots.map (EntrySlot.regParam (ssa.baseOf fn)))
    (hCls : ∀ s ∈ slots, match s with
      | .virt ty x _ => mem.classAt fn x = some .virtual ∧ mem.rootType fn x = some ty
      | .mat _ pl => mem.classAt fn pl.root = some .materialized) :
    ∀ s ∈ slots, match s with
      | .virt ty x p => mem.classAt fn x = some .virtual ∧ mem.rootType fn x = some ty ∧
          ssa.regView.metaView.rootType fn ⟨ssa.baseOf fn + p.id⟩ = some ty
      | .mat _ pl => mem.classAt fn pl.root = some .materialized := by
  intro s hs
  have hc := hCls s hs
  cases s with
  | virt ty x p =>
    exact ⟨hc.1, hc.2, SpikeSSA.regView_graphParamType hF hg' hfR
      (hpR ▸ List.mem_map_of_mem (f := EntrySlot.regParam (ssa.baseOf fn)) hs)⟩
  | mat _ _ => exact hc

/-! ## The program renaming -/

/-- **Every function's frame is compatible** at its own register base. -/
def ProgCompat (mem : Memory lang profile) (ssa : SpikeSSA lang profile) : Prop :=
  ∀ fn, (mem.graphAt fn).isSome → FrameCompat mem ssa fn (ssa.baseOf fn)

/-- **The whole-program renaming**: the static data that relates a `Memory` program to the
lowered program `ssa`, whose register view `ssa.regView` (with its computed bases
`ssa.baseOf` and lowered blocks `ssa.blocksOf`) is the target. It is ghost data: no executable
checker or lowering reads it. -/
structure ProgramRenaming (mem : Memory lang profile) (ssa : SpikeSSA lang profile) where
  /-- The renaming witness of each function. -/
  witnessOf : FnId → RenamingWitness language.operands.Ty lang.literal
  header : HeaderAgree mem ssa
  compat : ProgCompat mem ssa
  renamingOf : ∀ fn g, mem.graphAt fn = some g →
    RenamingOf mem ssa.regView (ssa.baseOf fn) fn g (ssa.blocksOf fn) (witnessOf fn)
  /-- The two programs define the same functions. -/
  defined : ∀ fn, (mem.graphAt fn).isSome = (AList.lookup ssa.functions fn).isSome
  /-- Every function's entry is renamed (`EntryRenames`), for the callee side of every call. -/
  entries : ∀ fn g, mem.graphAt fn = some g → EntryRenames mem ssa.regView (ssa.baseOf fn) fn (witnessOf fn)

/-- **The compatibility of a defined function's frame**, at its own register base
`ssa.baseOf fn` (the program level always fixes `FrameCompat`'s base this way, by `rfl`). -/
theorem ProgramRenaming.frameCompat {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) {fn : FnId} {g : MemoryGraph lang} (hg : mem.graphAt fn = some g) :
    FrameCompat mem ssa fn (ssa.baseOf fn) :=
  P.compat fn (by rw [hg]; rfl)

/-- The register view defines the same functions as the `Memory` program. -/
theorem ProgramRenaming.inventory {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (fn : FnId) :
    (mem.graphAt fn).isSome = (ssa.regView.metaView.graphAt fn).isSome := by
  rw [SpikeSSA.regView_graphAt_isSome, P.defined]

theorem ProgramRenaming.entryEq {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) : ssa.regView.metaView.entry = mem.entry := P.header.entryEq

theorem ProgramRenaming.projectEq {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) : ssa.regView.metaView.project = mem.project := P.header.projectEq

/-! ## The point relation -/

/-- **The point relation of one frame.** The `Memory` point `(f.block, f.instruction)` of
`f.frame` maps to the register-view point `(f'.block, f'.instruction)`:
- `f'.block` is the witness's image of `f.block`;
- the source instructions from `f.instruction` on rename from `rho` to some `rhoEnd`
  (`InstsRename`) with lowered ops `opsSuf`, and `rhoEnd` meets the block's terminator clause
  (`JumpRenames`);
- the lowered block is `opsPre ++ opsSuf`, and the lowered PC is `opsPre.length + k`, where `k`
  counts the current instruction's synthetic loads that the register view has already run. -/
def PointRel (mem : Memory lang profile) (ssa : SpikeSSA lang profile) (P : ProgramRenaming mem ssa)
    (rho : Rho language.operands.Ty lang.literal) (k : Nat)
    (f f' : MemoryFrame language.operands.Val) : Prop :=
  f'.frame = f.frame ∧
  ∃ (mBlk : MemoryBlock lang) (sBody opsPre opsSuf : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)))
    (sBnd bSuf : List Origin) (rhoEnd : Rho language.operands.Ty lang.literal),
    blockOf mem f.frame f.block = some mBlk ∧
    (P.witnessOf f.frame).blockMap f.block = some f'.block ∧
    AList.lookup (ssa.blocksOf f.frame) f'.block = some (sBody, sBnd) ∧
    sBody = opsPre ++ opsSuf ∧ f'.instruction = opsPre.length + k ∧
    f.instruction ≤ mBlk.body.length ∧
    InstsRename mem f.frame f.block f.instruction rho (mBlk.body.drop f.instruction) opsSuf bSuf rhoEnd ∧
    JumpRenames mem ssa.regView (ssa.baseOf f.frame) f.frame (P.witnessOf f.frame) f.block rhoEnd mBlk.ending

/-- **The relation of the active frame**: `R` (frame-local data, with the pending loads) and the
point relation, where `k` is the number of loads already run. -/
def ActiveRel (mem : Memory lang profile) (ssa : SpikeSSA lang profile) (P : ProgramRenaming mem ssa)
    (rho : Rho language.operands.Ty lang.literal)
    (preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal)))
    (pending : Pending language.operands.Ty language.operands.Val)
    (q q' : MemoryRegisters language profile) : Prop :=
  R mem ssa.regView (ssa.baseOf q.frame) rho preOps pending q q' ∧
  PointRel mem ssa P rho pending.length q.toMemoryFrame q'.toMemoryFrame

/-! ## Consequences of the point relation -/

/-- An empty instruction list renames only by `nil`. -/
theorem InstsRename.nil_inv {mem : Memory lang profile} {fn : FnId} {blk : BlockId} {idx : Nat}
    {rho rho' : Rho language.operands.Ty lang.literal}
    {ops : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {bnd : List Origin}
    (h : InstsRename mem fn blk idx rho [] ops bnd rho') : ops = [] ∧ bnd = [] ∧ rho' = rho := by
  cases h; exact ⟨rfl, rfl, rfl⟩

/-- **At the end of a source block** (`hSrc`, `hPC`) the point relation gives what the edge
theorems took as hypotheses: the lowered body `bodyB` at the register view's point, the lowered
PC at its end, the lowered block `blkB` in every frame of the function, and the terminator clause
of the source block's terminator under the current `rho`. -/
theorem PointRel.at_end {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {f f' : MemoryFrame language.operands.Val}
    (h : PointRel mem ssa P rho 0 f f') {srcM : MemoryBlock lang}
    (hSrc : blockOf mem f.frame f.block = some srcM) (hPC : f.instruction = srcM.body.length) :
    ∃ (bodyB : List (MemoryViewOp lang)) (blkB : MemoryBlock lang),
      ssa.regView.bodyAt f'.frame f'.block = some bodyB ∧ f'.instruction = bodyB.length ∧
      (∀ s : MemoryRegisters language profile, s.frame = f.frame →
        ssa.regView.metaView.blockAt { s with block := f'.block } = some blkB) ∧
      TermRenames mem ssa.regView (ssa.baseOf f.frame) f.frame (P.witnessOf f.frame) f.block rho blkB srcM.ending := by
  obtain ⟨hF, mBlk, sBody, opsPre, opsSuf, sBnd, bSuf, rhoEnd, hBlk, hMap, hLook, hBody, hI, -, hRen,
    srcBlk, blkB, hMap', hBlkB, hTerm⟩ := h
  cases hSrc.symm.trans hBlk
  rw [hPC, List.drop_length] at hRen
  obtain ⟨rfl, -, rfl⟩ := InstsRename.nil_inv hRen
  cases (Option.some.inj (hMap.symm.trans hMap'))
  obtain ⟨g, hg, -, -⟩ := blockOf_mem hSrc
  have hBodies := SpikeSSA.bodyAt_of_blocksOf hLook
  refine ⟨sBody.map (decodeRegOp (ssa.baseOf f.frame)), blkB, by rw [hF]; exact hBodies, ?_, hBlkB, hTerm⟩
  rw [hI, List.length_map, hBody, List.append_nil, Nat.add_zero]

/-- **At the entry of a block the witness maps to itself**, the point relation holds under the
block's entry `rho`: `RenamingOf.blocksRename` gives the block's whole renaming derivation. -/
theorem PointRel.entry {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) {fn : FnId} {b : BlockId} {f f' : MemoryFrame language.operands.Val}
    {mBlk : MemoryBlock lang} (hFr : f.frame = fn) (hFb : f.block = b)
    (hF : f'.frame = fn) (hBlk : blockOf mem fn b = some mBlk)
    (hMap : (P.witnessOf fn).blockMap b = some b)
    (hB : f'.block = b) (hI : f.instruction = 0) (hI' : f'.instruction = 0) :
    PointRel mem ssa P ((P.witnessOf fn).entryRho b) 0 f f' := by
  obtain ⟨g, hg, hMem, hId⟩ := blockOf_mem hBlk
  obtain ⟨sBlkId, sBody, sBnd, rhoEnd, hMap', hLook, hRen, hTerm⟩ :=
    (P.renamingOf fn g hg).blocksRename mBlk hMem
  rw [hId] at hMap' hRen hTerm
  cases (Option.some.inj (hMap.symm.trans hMap'))
  subst hFr hFb
  refine ⟨hF, mBlk, sBody, [], sBody, sBnd, sBnd, rhoEnd, hBlk, hB ▸ hMap, hB ▸ hLook, rfl,
    by rw [hI']; rfl, by rw [hI]; exact Nat.zero_le _, ?_, hTerm⟩
  rw [hI, List.drop_zero]; exact hRen

/-- `drop` at a valid index starts with that element. -/
theorem list_drop_of_getElem? {α : Type} {l : List α} {i : Nat} {a : α} (h : l[i]? = some a) :
    l.drop i = a :: l.drop (i + 1) := by
  obtain ⟨hlt, hEq⟩ := List.getElem?_eq_some_iff.mp h
  rw [List.drop_eq_getElem_cons hlt, hEq]

/-- **The point relation across one instruction.** At an instruction `op` of the source block,
the point relation gives `op`'s renaming (ops `ops1`, `rho` after it `rho1`), the lowered body from
the register view's PC on starts with the decoded `ops1`, and once `Memory` has advanced past `op`
and the register view past `ops1` (in the same frame and blocks), the point relation holds again
under `rho1`. -/
theorem PointRel.next_inst_lowered {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {f f' : MemoryFrame language.operands.Val}
    (h : PointRel mem ssa P rho 0 f f') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem f.frame f.block = some mBlk) {op : LocatedOp (MemoryInst lang)}
    (hOp : mBlk.body[f.instruction]? = some op) :
    ∃ (ops1 : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))) (b1 : List Origin)
      (rho1 : Rho language.operands.Ty lang.literal) (body : List (MemoryViewOp lang)),
      InstRenames mem f.frame f.block f.instruction rho op ops1 b1 rho1 ∧ LoadsFresh rho ops1 ∧
      ssa.regView.bodyAt f'.frame f'.block = some body ∧
      (∃ rest, body.drop f'.instruction = ops1.map (decodeRegOp (ssa.baseOf f.frame)) ++ rest) ∧
      (∃ (sBody : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))) (sBnd : List Origin),
        AList.lookup (ssa.blocksOf f.frame) f'.block = some (sBody, sBnd) ∧ List.Sublist ops1 sBody) ∧
      ∀ g g' : MemoryFrame language.operands.Val, g.frame = f.frame → g.block = f.block →
        g.instruction = f.instruction + 1 → g'.frame = f'.frame → g'.block = f'.block →
        g'.instruction = f'.instruction + ops1.length →
        PointRel mem ssa P rho1 0 g g' := by
  obtain ⟨hF, mBlk', sBody, opsPre, opsSuf, sBnd, bSuf, rhoEnd, hBlk', hMap, hLook, hBody, hI, hLe, hRen,
    hTerm⟩ := h
  cases hBlk.symm.trans hBlk'
  rw [list_drop_of_getElem? hOp] at hRen
  cases hRen with
  | @cons _ _ rho1 _ _ _ ops1 ops2 b1 b2 hHead hFresh hTail =>
    obtain ⟨g, hg, -, -⟩ := blockOf_mem hBlk
    have hBodies := SpikeSSA.bodyAt_of_blocksOf hLook
    refine ⟨ops1, b1, rho1, sBody.map (decodeRegOp (ssa.baseOf f.frame)), hHead, hFresh,
      by rw [hF]; exact hBodies, ⟨ops2.map (decodeRegOp (ssa.baseOf f.frame)), ?_⟩,
      ⟨sBody, sBnd, hLook, by
        rw [hBody]; exact ((List.sublist_append_left ops1 ops2).trans
          (List.sublist_append_right opsPre _))⟩, ?_⟩
    · rw [hI, hBody, Nat.add_zero, List.map_append, List.map_append, ← List.length_map (f := decodeRegOp _),
        List.drop_left]
    · intro g0 g0' hgF hgB hgI hgF' hgB' hgI'
      have hlt : f.instruction < mBlk.body.length := (List.getElem?_eq_some_iff.mp hOp).1
      refine ⟨hgF'.trans (hF.trans hgF.symm), mBlk, sBody, opsPre ++ ops1, ops2, sBnd, b2, rhoEnd,
        by rw [hgF, hgB]; exact hBlk, by rw [hgF, hgB, hgB']; exact hMap, by rw [hgF, hgB']; exact hLook,
        by rw [hBody, List.append_assoc], by rw [hgI', hI, List.length_append]; omega, by rw [hgI]; omega,
        by rw [hgF, hgB, hgI]; exact hTail, by rw [hgF, hgB]; exact hTerm⟩

/-- `PointRel.next_inst_lowered` without the lowered block's ops. -/
theorem PointRel.next_inst {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {f f' : MemoryFrame language.operands.Val}
    (h : PointRel mem ssa P rho 0 f f') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem f.frame f.block = some mBlk) {op : LocatedOp (MemoryInst lang)}
    (hOp : mBlk.body[f.instruction]? = some op) :
    ∃ (ops1 : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))) (b1 : List Origin)
      (rho1 : Rho language.operands.Ty lang.literal) (body : List (MemoryViewOp lang)),
      InstRenames mem f.frame f.block f.instruction rho op ops1 b1 rho1 ∧
      ssa.regView.bodyAt f'.frame f'.block = some body ∧
      (∃ rest, body.drop f'.instruction = ops1.map (decodeRegOp (ssa.baseOf f.frame)) ++ rest) ∧
      ∀ g g' : MemoryFrame language.operands.Val, g.frame = f.frame → g.block = f.block →
        g.instruction = f.instruction + 1 → g'.frame = f'.frame → g'.block = f'.block →
        g'.instruction = f'.instruction + ops1.length →
        PointRel mem ssa P rho1 0 g g' := by
  obtain ⟨ops1, b1, rho1, body, h1, -, h2, h3, -, h5⟩ := h.next_inst_lowered hBlk hOp
  exact ⟨ops1, b1, rho1, body, h1, h2, h3, h5⟩

/-- **The handoff classifies every place of a source block**: under `PromotionPlacesWF`, each
place a block of `fn` names has the storage class its tag says. -/
theorem blockPlaces_classAt {mem : Memory lang profile} (hPP : mem.PromotionPlacesWF language)
    {fn : FnId} {b : BlockId} {mBlk : MemoryBlock lang} (hBlk : blockOf mem fn b = some mBlk) :
    ∀ p ∈ mBlk.promotionPlaces, mem.classAt fn p.2.logical.root = some p.2.storage := by
  intro p hp
  obtain ⟨g, hg, hmb, -⟩ := blockOf_mem hBlk
  cases hl : AList.lookup mem.functions fn with
  | none => simp [Memory.graphAt, hl] at hg
  | some e =>
    have hgE : e.2 = g := by simpa [Memory.graphAt, hl] using hg
    have hmem := ConcreteSpec.Core.AList.lookup_mem hl
    have h := (hPP _ hmem mBlk (hgE ▸ hmb) p hp).1
    unfold Memory.classAt
    cases hs : AList.lookup mem.storage fn with
    | none => rw [hs] at h; cases h
    | some cls => rw [hs] at h; exact h

/-- **The handoff classifies every place of a source instruction** (`blockPlaces_classAt`). -/
theorem promotionPlaces_classAt {mem : Memory lang profile} (hPP : mem.PromotionPlacesWF language)
    {fn : FnId} {b : BlockId} {mBlk : MemoryBlock lang} (hBlk : blockOf mem fn b = some mBlk)
    {op : LocatedOp (MemoryInst lang)} (hop : op ∈ mBlk.body) :
    ∀ p ∈ op.instruction.promotionPlaces, mem.classAt fn p.2.logical.root = some p.2.storage :=
  fun p hp => blockPlaces_classAt hPP hBlk p (List.mem_append_left _ (List.mem_append_right _
    (List.mem_flatMap.mpr ⟨op, hop, hp⟩)))

theorem Args.promotionPlaces_memoryReads {tys : List language.operands.Ty} :
    ∀ (mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys),
      (mArgs.memoryReads.flatMap fun a => a.2.promotionPlaces) = mArgs.promotionPlaces
  | .nil => rfl
  | .cons _ rest => by
    rw [Args.memoryReads, List.flatMap_cons, Args.promotionPlaces, Args.promotionPlaces_memoryReads rest]

/-- **The handoff classifies the arguments of a source edge** (`blockPlaces_classAt`): the edge
`e` of the block's jump or of either side of its branch, whose arguments are `mArgs`. -/
theorem edgeArgs_classAt {mem : Memory lang profile} (hPP : mem.PromotionPlacesWF language)
    {fn : FnId} {b : BlockId} {mBlk : MemoryBlock lang} (hBlk : blockOf mem fn b = some mBlk)
    {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hEnd : mBlk.ending = .jump e ∨ ∃ test other, mBlk.ending = .branch test e other ∨
      mBlk.ending = .branch test other e)
    {tys : List language.operands.Ty} {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    (hArgs : e.arguments = mArgs.memoryReads) :
    ∀ p ∈ mArgs.promotionPlaces, mem.classAt fn p.2.logical.root = some p.2.storage := by
  intro p hp
  refine blockPlaces_classAt hPP hBlk p (List.mem_append_right _ ?_)
  rw [← Args.promotionPlaces_memoryReads, ← hArgs] at hp
  rcases hEnd with h | ⟨test, other, h | h⟩ <;> rw [h] <;> simp only [MemoryTerm.promotionPlaces]
  · exact hp
  · obtain ⟨a, ha, hpa⟩ := List.mem_flatMap.mp hp
    exact List.mem_append_right _ (List.mem_flatMap.mpr ⟨a, List.mem_append_left _ ha, hpa⟩)
  · obtain ⟨a, ha, hpa⟩ := List.mem_flatMap.mp hp
    exact List.mem_append_right _ (List.mem_flatMap.mpr ⟨a, List.mem_append_right _ ha, hpa⟩)

/-- **The handoff classifies the arguments of a branch's taken arm** (`edgeArgs_classAt`). -/
theorem branchArm_classAt {mem : Memory lang profile} (hPP : mem.PromotionPlacesWF language)
    {fn : FnId} {b : BlockId} {mBlk : MemoryBlock lang} (hBlk : blockOf mem fn b = some mBlk)
    {test : MemoryRead language.operands.Ty lang.literal lang.bool}
    {yes no : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hEnd : mBlk.ending = .branch test yes no) {flag : Bool} {T : BlockId}
    {tys : List language.operands.Ty} {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    (hArm : (if flag then yes else no) = ⟨T, mArgs.memoryReads⟩) :
    ∀ p ∈ mArgs.promotionPlaces, mem.classAt fn p.2.logical.root = some p.2.storage :=
  edgeArgs_classAt hPP hBlk (e := if flag then yes else no)
    (.inr ⟨test, by cases flag <;> simp only [Bool.false_eq_true, ite_false, ite_true] <;>
      first | exact ⟨_, .inl hEnd⟩ | exact ⟨_, .inr hEnd⟩⟩) (by rw [hArm])

/-- **The lowered ops of one source instruction** at `fn`, as the point relation gives them
(`PointRel.next_inst_lowered`): a sublist of one lowered block, with synthetic loads fresh against
the map `rho` at the instruction's start (`LoadsFresh`). -/
structure InstLoweredAt (ssa : SpikeSSA lang profile) (fn : FnId) (rho : Rho language.operands.Ty lang.literal)
    (ops : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))) : Prop where
  block : ∃ (b' : BlockId) (sBody : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))) (sBnd : List Origin),
    AList.lookup (ssa.blocksOf fn) b' = some (sBody, sBnd) ∧ List.Sublist ops sBody
  fresh : LoadsFresh rho ops

/-- **A register an instruction's lowered ops define is typed** at the function's base: it is a
defined register of the lowered block they lie in (`opDefs`, `graphDefs`), so formation types it. -/
theorem InstLoweredAt.defType {ssa : SpikeSSA lang profile} {fn : FnId} {rho : Rho language.operands.Ty lang.literal}
    {ops : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} (hLow : InstLoweredAt ssa fn rho ops)
    (hForm : ssa.Formed) {op : RegOp (SpikeSSAInst lang) (SyntheticInst lang)} (hop : op ∈ ops)
    {d : Sigma (SSAValue language.operands.Ty)} (hd : d ∈ opDefs op) :
    ssa.regView.metaView.rootType fn ⟨ssa.baseOf fn + d.2.id⟩ = some d.1 := by
  obtain ⟨⟨b', sBody, sBnd, hLook, hSub⟩, -⟩ := hLow
  obtain ⟨locals, g, blk, hL, hb, hBody⟩ := SpikeSSA.mem_of_blocksOf hLook
  exact SpikeSSA.regView_rootType_def hForm hL (opDef_mem_graphDefs hb (hBody ▸ hSub.subset hop) hd)

/-- **A register an instruction's lowered ops define is virtual** (`InstLoweredAt.defType`,
`SpikeSSA.regView_regVirtual`). -/
theorem InstLoweredAt.defVirtual {ssa : SpikeSSA lang profile} {fn : FnId} {rho : Rho language.operands.Ty lang.literal}
    {ops : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} (hLow : InstLoweredAt ssa fn rho ops)
    (hForm : ssa.Formed) {op : RegOp (SpikeSSAInst lang) (SyntheticInst lang)} (hop : op ∈ ops)
    {d : Sigma (SSAValue language.operands.Ty)} (hd : d ∈ opDefs op) :
    ssa.regView.metaView.classAt fn ⟨ssa.baseOf fn + d.2.id⟩ = some .virtual :=
  (SpikeSSA.regView_regVirtual hForm fn d.2.id d.1 (hLow.defType hForm hop hd)).1

/-- **The loads of a source instruction are well formed** (`LoadsWellFormed`, derived): the
renaming gives their freshness, formation their distinctness, type and class (they lie in one
lowered block), and the handoff (`PromotionPlacesWF`) the class of the places they read. `loads` is
any prefix of the instruction's lowered ops whose ops load places of the instruction. -/
theorem InstLoweredAt.loadsWellFormed {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {fn : FnId} {rho : Rho language.operands.Ty lang.literal}
    {loads tail : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    (hLow : InstLoweredAt ssa fn rho (loads ++ tail)) (hForm : ssa.Formed) (hPP : mem.PromotionPlacesWF language)
    {b : BlockId} {mBlk : MemoryBlock lang} (hBlk : blockOf mem fn b = some mBlk)
    {op : LocatedOp (MemoryInst lang)} (hop : op ∈ mBlk.body)
    (hShape : ∀ o ∈ loads, MatLoadIn op.instruction.promotionPlaces o) :
    LoadsWellFormed mem ssa.regView fn (ssa.baseOf fn) rho loads [] := by
  obtain ⟨⟨b', sBody, sBnd, hLook, hSub⟩, hFresh⟩ := hLow
  obtain ⟨locals, g, blk, hL, hb, hBody⟩ := SpikeSSA.mem_of_blocksOf hLook
  exact loadsWellFormed_of_lowered hForm hL hb (promotionPlaces_classAt hPP hBlk hop)
    ((List.sublist_append_left loads tail).trans (hBody ▸ hSub)) hFresh.of_append_left hShape

/-- The loads of an `.op`, `.bind` or `.assign` read places of the instruction. -/
theorem ArgsRename.matLoads_op {siteOf : Nat → CFGSite} {opIdx : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    (h : ArgsRename siteOf opIdx rho0 mArgs loads sArgs rho1) {ty : language.operands.Ty}
    {d : MemoryPlace language.operands.Ty ty} {opcode : Operator} {fop : lang.operation opcode tys ty}
    {checks : List OperationCheck} {addrs : List (Sigma (MemoryPlace language.operands.Ty))} :
    ∀ o ∈ loads, MatLoadIn (MemoryInst.op d fop mArgs checks addrs).promotionPlaces o :=
  fun o ho => MatLoadIn.mono (fun _ hp => List.mem_cons_of_mem _ (List.mem_append_left _ hp)) (h.matLoads o ho)

theorem ReadRenames.matLoads_bindAssign {site : CFGSite} {rho rho' : Rho language.operands.Ty lang.literal}
    {ty : language.operands.Ty} {m : MemoryRead language.operands.Ty lang.literal ty}
    {ls : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sr : SSARead language.operands.Ty lang.literal ty}
    (h : ReadRenames site rho m ls sr rho') {d : MemoryPlace language.operands.Ty ty} {inst : MemoryInst lang}
    (hInst : inst = .bind d m ∨ inst = .assign d m) :
    ∀ o ∈ ls, MatLoadIn inst.promotionPlaces o := by
  intro o ho
  refine MatLoadIn.mono (fun _ hp => ?_) (h.matLoads o ho)
  rcases hInst with rfl | rfl <;> exact List.mem_cons_of_mem _ hp

/-! ## The program-level edge theorems -/

/-- The point relation at the target of an edge clause: the target keeps its id, and both sides
are at its first instruction. -/
theorem PointRel.of_edge {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) {fn : FnId} {T : BlockId} {blkM : MemoryBlock lang}
    (hBlockM : ∀ s : MemoryRegisters language profile, s.frame = fn → mem.blockAt { s with block := T } = some blkM)
    (hMap : (P.witnessOf fn).blockMap T = some T)
    {n n'' : MemoryRegisters language profile} (hFn : n.frame = fn) (hBn : n.block = T) (hIn : n.instruction = 0)
    (hFn'' : n''.frame = fn) (hBn'' : n''.block = T) (hIn'' : n''.instruction = 0) :
    PointRel mem ssa P ((P.witnessOf fn).entryRho T) 0 n.toMemoryFrame n''.toMemoryFrame := by
  have hBlk : blockOf mem fn T = some blkM := by
    have := hBlockM n hFn
    rwa [regs_with_block hBn, blockAt_eq_blockOf, hFn, hBn] at this
  exact PointRel.entry P hFn hBn hFn'' hBlk hMap hBn'' hIn hIn''

/-- **Jump simulation at the program level.** At the end of a source block whose terminator is a
jump to `T`, `ActiveRel` gives the jump's edge clause (`EdgeRenaming` from the current `rho` into
`T`'s entry `rho`). For every runtime filling of the clause's slots (the argument readiness, the
argument reads and the slot values), the register view runs the whole split edge
(`Steps rv.Step`) into a state related to the `Memory` successor by `ActiveRel` under `T`'s
entry `rho`. -/
theorem jump_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {q q' n : MemoryRegisters language profile}
    (hA : ActiveRel mem ssa P rho [] [] q q') {srcM : MemoryBlock lang} (hSrc : mem.blockAt q = some srcM)
    {T : BlockId} {mReads : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hEnd : srcM.ending = .jump ⟨T, mReads⟩) (hPC : q.instruction = srcM.body.length)
    (hEx : q.resourceExhausted = false) (hDB : mem.DefinitelyBound) (hCert : CertBound mem q)
    (hPP : mem.PromotionPlacesWF language)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hT : mem.Transfer ⟨T, mReads⟩ q n false) :
    ∃ (S C : BlockId) (tys : List language.operands.Ty)
      (mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys)
      (loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)))
      (sArgs : Args (SSARead language.operands.Ty lang.literal) tys)
      (rho1 : Rho language.operands.Ty lang.literal)
      (slots0 : List (EdgeSlot language.operands.Ty Unit)) (ps : List Nat)
      (ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)) (blkS blkC blkT blkM : MemoryBlock lang),
      mArgs.memoryReads = mReads ∧
      EdgeRenaming mem ssa.regView (ssa.baseOf q.frame) q.frame (fun i => .jumpArg q.frame q.block T i)
        ((P.witnessOf q.frame).entryRho T) T S C mArgs loads sArgs rho rho1 slots0 ps ks0 blkS blkC blkT blkM ∧
      ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
        (vals : List language.operands.Val) (qMid : MemoryRegisters language profile),
        slots.map EdgeSlot.shape = slots0 → MixedArgsReady mem q mArgs →
        mem.readOperands mArgs.memoryReads q = some (vals, qMid) →
        (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals → SlotsOK mem qMid slots →
        ∃ n'', Steps ssa.regView.Step q' n'' ∧ ActiveRel mem ssa P ((P.witnessOf q.frame).entryRho T) [] [] n n'' := by
  obtain ⟨hR0, hPt⟩ := hA
  obtain ⟨bodyB, blkB, hBodyB, hPCB, hBlkB, hTerm⟩ := hPt.at_end hSrc hPC
  rw [hEnd] at hTerm
  obtain ⟨S, hEndB, C, tys, mArgs, loads, sArgs, rho1, slots0, ps, ks0, blkS, blkC, blkT, blkM, hMap, hReads,
    hEdge⟩ := hTerm
  refine ⟨S, C, tys, mArgs, loads, sArgs, rho1, slots0, ps, ks0, blkS, blkC, blkT, blkM, hReads, hEdge, ?_⟩
  intro slots vals qMid hShape hReady hRead hVals hOK
  have hRel := StateRel.of_R_nil hR0
  have hF' : q'.frame = q.frame := hRel.frameEq
  have hBlkB' : ssa.regView.metaView.blockAt q' = some blkB := by
    have := hBlkB q' hF'
    rwa [regs_with_block rfl] at this
  obtain ⟨g, hg, -, -⟩ := blockOf_mem (show blockOf mem q.frame q.block = some srcM from hSrc)
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.frameCompat hg
  rw [← hReads] at hT hEnd
  have hCls := edgeArgs_classAt hPP (show blockOf mem q.frame q.block = some srcM from hSrc) (.inl hEnd) rfl
  obtain ⟨n'', ⟨hSt, hFn'', hBn'', hIn''⟩, hR⟩ := hEdge.simulates hForm P.header rfl hCompat hCls hR0 hWF hWF' hReady slots hShape hRead
    hVals hOK hT hDB hCert hSrc hEnd hPC hEx hBodyB hBlkB' hEndB hPCB
  obtain ⟨hFn, hBn, hIn, -⟩ := transfer_ctx hT
  refine ⟨n'', hSt, ?_, ?_⟩
  · rw [hFn]; exact hR
  · exact PointRel.of_edge P (blockAt_with hEdge.blockOfM) hMap hFn hBn hIn hFn'' hBn'' hIn'' 

/-- The argument sites of a branch arm. -/
def armSite (fn : FnId) (src : BlockId)
    (yes no : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))) (flag : Bool) : Nat → CFGSite :=
  if flag then fun i => .branchYesArg fn src yes.target i else fun i => .branchNoArg fn src no.target i

/-- **Branch simulation at the program level.** At the end of a source block whose terminator is a
branch, `ActiveRel` gives the renamed test and the taken arm's edge clause (`EdgeRenaming` from the
`rho` after the test into the arm target's entry `rho`). For every runtime filling of the arm's
slots, the register view branches on the renamed test and runs the arm's split edge into a state
related to the `Memory` successor by `ActiveRel` under the arm target's entry `rho`. -/
theorem branch_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {q q' afterRead n : MemoryRegisters language profile}
    (hA : ActiveRel mem ssa P rho [] [] q q') {srcM : MemoryBlock lang} (hSrc : mem.blockAt q = some srcM)
    {test : MemoryRead language.operands.Ty lang.literal lang.bool}
    {yes no : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hEnd : srcM.ending = .branch test yes no) (hPC : q.instruction = srcM.body.length)
    (hEx : q.resourceExhausted = false) (hDB : mem.DefinitelyBound) (hCert : CertBound mem q)
    (hPP : mem.PromotionPlacesWF language)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    {v : language.operands.Val} {flag : Bool}
    (hTestReady : VirtualReadReady mem q test) (hTest : mem.readValue q test = some (v, afterRead))
    (hFlag : language.operands.test v = some flag)
    (hT : mem.Transfer (if flag then yes else no) afterRead n false) :
    ∃ (S C : BlockId) (tys : List language.operands.Ty)
      (mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys)
      (loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)))
      (sArgs : Args (SSARead language.operands.Ty lang.literal) tys)
      (rhoT rho1 : Rho language.operands.Ty lang.literal)
      (slots0 : List (EdgeSlot language.operands.Ty Unit)) (ps : List Nat)
      (ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)) (blkS blkC blkT blkM : MemoryBlock lang),
      mArgs.memoryReads = (if flag then yes else no).arguments ∧
      EdgeRenaming mem ssa.regView (ssa.baseOf q.frame) q.frame (armSite q.frame q.block yes no flag)
        ((P.witnessOf q.frame).entryRho (if flag then yes else no).target) (if flag then yes else no).target
        S C mArgs loads sArgs rhoT rho1 slots0 ps ks0 blkS blkC blkT blkM ∧
      ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
        (vals : List language.operands.Val) (qMid : MemoryRegisters language profile),
        slots.map EdgeSlot.shape = slots0 → MixedArgsReady mem afterRead mArgs →
        mem.readOperands mArgs.memoryReads afterRead = some (vals, qMid) →
        (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals → SlotsOK mem qMid slots →
        ∃ n'', Steps ssa.regView.Step q' n'' ∧
          ActiveRel mem ssa P ((P.witnessOf q.frame).entryRho (if flag then yes else no).target) [] [] n n'' := by
  obtain ⟨hR0, hPt⟩ := hA
  obtain ⟨bodyB, blkB, hBodyB, hPCB, hBlkB, hTerm⟩ := hPt.at_end hSrc hPC
  rw [hEnd] at hTerm
  obtain ⟨Ty, rYes⟩ := yes
  obtain ⟨Tn, rNo⟩ := no
  obtain ⟨sTest, rhoT, Sy, Sn, hTestRen, hEndB, hYes, hNo⟩ := hTerm
  have hRel := StateRel.of_R_nil hR0
  have hF' : q'.frame = q.frame := hRel.frameEq
  have hBlkB' : ssa.regView.metaView.blockAt q' = some blkB := by
    have := hBlkB q' hF'
    rwa [regs_with_block rfl] at this
  obtain ⟨g, hg, -, -⟩ := blockOf_mem (show blockOf mem q.frame q.block = some srcM from hSrc)
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.frameCompat hg
  have hCtx := (readValue_evStep (mem := mem) hTest).1
  -- one arm, given its clause
  have arm : ∀ (T S : BlockId) (mReads : List (Sigma (MemoryRead language.operands.Ty lang.literal))),
      EdgeClause mem ssa.regView (ssa.baseOf q.frame) q.frame (P.witnessOf q.frame)
        (armSite q.frame q.block ⟨Ty, rYes⟩ ⟨Tn, rNo⟩ flag) rhoT T mReads S →
      (if flag then (⟨Ty, rYes⟩ : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))) else ⟨Tn, rNo⟩) =
        ⟨T, mReads⟩ →
      (if flag then (⟨Sy, []⟩ : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))) else ⟨Sn, []⟩) =
        ⟨S, []⟩ →
      ∃ (S C : BlockId) (tys : List language.operands.Ty)
        (mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys)
        (loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)))
        (sArgs : Args (SSARead language.operands.Ty lang.literal) tys)
        (rhoT rho1 : Rho language.operands.Ty lang.literal)
        (slots0 : List (EdgeSlot language.operands.Ty Unit)) (ps : List Nat)
        (ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)) (blkS blkC blkT blkM : MemoryBlock lang),
        mArgs.memoryReads = mReads ∧
        EdgeRenaming mem ssa.regView (ssa.baseOf q.frame) q.frame (armSite q.frame q.block ⟨Ty, rYes⟩ ⟨Tn, rNo⟩ flag)
          ((P.witnessOf q.frame).entryRho T) T
          S C mArgs loads sArgs rhoT rho1 slots0 ps ks0 blkS blkC blkT blkM ∧
        ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
          (vals : List language.operands.Val) (qMid : MemoryRegisters language profile),
          slots.map EdgeSlot.shape = slots0 → MixedArgsReady mem afterRead mArgs →
          mem.readOperands mArgs.memoryReads afterRead = some (vals, qMid) →
          (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals → SlotsOK mem qMid slots →
          ∃ n'', Steps ssa.regView.Step q' n'' ∧ ActiveRel mem ssa P ((P.witnessOf q.frame).entryRho T) [] [] n n'' := by
    intro T S mReads hClause hArm hArmS
    obtain ⟨C, tys, mArgs, loads, sArgs, rho1, slots0, ps, ks0, blkS, blkC, blkT, blkM, hMap, hReads, hEdge⟩ :=
      hClause
    refine ⟨S, C, tys, mArgs, loads, sArgs, rhoT, rho1, slots0, ps, ks0, blkS, blkC, blkT, blkM, hReads, hEdge, ?_⟩
    intro slots vals qMid hShape hReady hRead hVals hOK
    rw [← hReads] at hArm
    have hCls := branchArm_classAt hPP (show blockOf mem q.frame q.block = some srcM from hSrc) hEnd hArm
    rw [hArm] at hT
    obtain ⟨n'', ⟨hSt, hFn'', hBn'', hIn''⟩, hR⟩ := branch_simulates_at hForm P.header hTestRen hEdge hArm hArmS rfl hCompat hCls hR0 hWF hWF'
      hTestReady hTest hFlag hReady slots hShape hRead hVals hOK hT hDB hCert hSrc hEnd hPC hEx hBodyB hBlkB'
      hEndB hPCB
    obtain ⟨hFn, hBn, hIn, -⟩ := transfer_ctx hT
    have hFn0 : n.frame = q.frame := hFn.trans hCtx.1
    refine ⟨n'', hSt, ?_, ?_⟩
    · rw [hFn0]; exact hR
    · exact PointRel.of_edge P (blockAt_with hEdge.blockOfM) hMap hFn0 hBn hIn hFn'' hBn'' hIn''
  cases flag
  · exact arm Tn Sn rNo hNo rfl rfl
  · exact arm Ty Sy rYes hYes rfl rfl

end Point

end Concrete.Memory.SSARenamingSpike

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingSpike.EntrySlot.memParam.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingSpike.EntrySlot.regParam.eq_1
