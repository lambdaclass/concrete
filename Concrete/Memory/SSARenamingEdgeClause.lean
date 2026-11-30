import Concrete.Memory.SSARenamingCarriedEdge
import Concrete.Memory.SSARenamingRegViewChoice

/-!
# The `RenamingOf` edge clause (IR1 spike, unsealed)

`RenamingOf` checks a block body against the renaming witness. `EdgeRenaming` is its edge
clause: the static conditions the witness must meet at a `Memory` jump `src → T`, for the
split lowering `src → S → C → T` with carried header parameters. The clause has these parts:

- **split shape**:
  - the split block `S` has no parameters, and its jump to `C` reads the renamed arguments
    and each carried root's source read (a register or a literal, gap 4);
  - the capture block `C` has one parameter per capture register;
  - `C`'s jump writes every header register of `T`, and `T`'s parameters are those header
    registers.
- **argument renaming**: `ArgsRename` and `LoadsWellFormed` for the source arguments, from
  the source block's end `rho`.
- **carried roots**: every carried root is in the certificate's incoming set at `T`
  (`MemoryGraph.incomingBindings`), is not a `Memory` parameter of `T`, and is held in a
  register after the argument reads.
- **non-interference**: `RootsNonInterfering` on the source block's end `rho`, for the
  re-pointed set `X` (parameters and carried roots) and their header registers `P`. The
  header registers are pairwise distinct (injectivity on `X`).
- **agreement**: `T`'s entry `rho` maps each root of `X` to its header register, and agrees
  with the post-argument `rho` on every root outside `X`.

The clause names static data only. The slot lists carry placeholder values, and the
simulation lemma re-fills them with the runtime values (`EdgeSlot.withVals`,
`CarriedSlot.withVals`). Every projection the clause uses ignores values.

- **lowered bodies**: `S`'s body (in `rv.bodies`) is the decoded argument loads, and `C`'s body
  is one synthetic `transfer` of the materialized captures into their `Memory` places.
- `EdgeRenaming.simulates`: the clause plus the runtime facts of the `Memory` edge give the
  whole `RegView` split run as program steps (`SpikeRegView.Steps`, from the source block's
  terminator to `T`'s entry), and `R` under `T`'s entry `rho` after it.
- `Transfer.unique_of_virtual`: a `Transfer` into a block whose parameters are all virtual
  has one successor. This identifies the run's states with a concrete run.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Clause

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## Determinism of transfers into virtual parameters -/

theorem writeValue_frame_virtual {memory : Memory lang profile}
    {s n : MemoryRegisters language profile} {ty : language.operands.Ty}
    (pl : Place language.operands.Ty ty) {val : language.operands.Val} {ceiling : Nat}
    (h : memory.writeValue s ⟨pl, .virtual⟩ val ceiling = some n) : n.frame = s.frame := by
  unfold Memory.writeValue at h
  dsimp only at h
  by_cases hG : (!s.live.contains pl.root || !memory.mayInitialize s ⟨pl, .virtual⟩ ceiling) = true
  · simp only [hG, ↓reduceIte] at h; cases h
  have hG' := Bool.eq_false_iff.mpr hG
  simp only [hG', Bool.false_eq_true, ↓reduceIte] at h
  cases hA : memory.authorizeWrite s ⟨pl, .virtual⟩ ceiling with
  | none => rw [hA] at h; cases h
  | some owners =>
    rw [hA] at h
    simp only [bind, Option.bind] at h
    cases hR : Memory.replaceLocal (language := language)
        (Memory.markWritten s ⟨pl, .virtual⟩ owners).virtualValues pl val with
    | none => rw [hR] at h; cases h
    | some t =>
      rw [hR] at h
      simp only [pure, Option.some.injEq] at h
      subst h
      rfl

/-- Writing virtual parameters has one result. Only materialized parameters choose
addresses. -/
theorem WriteParams.unique_of_virtual {memory : Memory lang profile} {ceiling : Nat} :
    ∀ (ps : List (Sigma (MemoryPlace language.operands.Ty))) (vs : List language.operands.Val)
      {s n n' : MemoryRegisters language profile},
      (∀ p ∈ ps, p.2.storage = .virtual ∧ memory.classAt s.frame p.2.logical.root = some .virtual) →
      memory.WriteParams ps vs s n false ceiling → memory.WriteParams ps vs s n' false ceiling →
      n = n' ∧ n.frame = s.frame
  | [], _, _, _, _, _, h1, h2 => by cases h1; cases h2; exact ⟨rfl, rfl⟩
  | ⟨_, _⟩ :: _, [], _, _, _, _, h1, _ => by cases h1
  | ⟨ty, ⟨pl, st⟩⟩ :: rest, v :: vs, s, n, n', hV, h1, h2 => by
    obtain ⟨st1, sd1, hB1, hW1, hR1⟩ := WriteParams.cons_inv h1
    obtain ⟨st2, sd2, hB2, hW2, hR2⟩ := WriteParams.cons_inv h2
    obtain ⟨hSt, hCls⟩ := hV _ List.mem_cons_self
    dsimp only at hSt hCls
    subst hSt
    have hStart : ∀ {t}, (if s.live.contains pl.root then t = s
        else memory.Begins s pl.root t ceiling) → t = s ∨ t = {s with live := pl.root :: s.live} := by
      intro t h
      split at h
      · exact Or.inl h
      · rcases h.2 with ⟨_, rfl⟩ | ⟨hM, _⟩
        · exact Or.inr rfl
        · rw [hCls] at hM; cases hM
    have hEqSt : st1 = st2 := by
      split at hB1
      · rename_i hc; rw [ite_eq_left hc] at hB2; exact hB1.trans hB2.symm
      · rename_i hc; rw [ite_eq_right hc] at hB2
        rcases hB1.2 with ⟨_, rfl⟩ | ⟨hM, _⟩
        · rcases hB2.2 with ⟨_, rfl⟩ | ⟨hM, _⟩
          · rfl
          · rw [hCls] at hM; cases hM
        · rw [hCls] at hM; cases hM
    subst hEqSt
    have hEqSd : sd1 = sd2 := Option.some.inj (hW1.2.2.1.symm.trans hW2.2.2.1)
    subst hEqSd
    have hF1 : st1.frame = s.frame := by rcases hStart hB1 with rfl | rfl <;> rfl
    have hF2 : sd1.frame = s.frame := (writeValue_frame_virtual pl hW1.2.2.1).trans hF1
    obtain ⟨hEq, hF⟩ := WriteParams.unique_of_virtual rest vs
      (fun p hp => by rw [hF2]; exact hV p (List.mem_cons_of_mem _ hp)) hR1 hR2
    exact ⟨hEq, hF.trans hF2⟩

/-- **A transfer into virtual parameters has one successor.** -/
theorem Transfer.unique_of_virtual {memory : Memory lang profile}
    {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {q n n' : MemoryRegisters language profile}
    (hV : ∀ blk, memory.blockAt {q with block := e.target} = some blk →
      ∀ p ∈ blk.params, p.2.storage = .virtual ∧ memory.classAt q.frame p.2.logical.root = some .virtual)
    (h1 : memory.Transfer e q n false) (h2 : memory.Transfer e q n' false) : n = n' := by
  obtain ⟨vs1, a1, b1, hr1, hb1, _, hp1⟩ := h1
  obtain ⟨vs2, a2, b2, hr2, hb2, _, hp2⟩ := h2
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hr1.symm.trans hr2))
  cases Option.some.inj (hb1.symm.trans hb2)
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte] at hp1 hp2
  have hFa : a1.frame = q.frame := readOperands_frame hr1
  exact (WriteParams.unique_of_virtual _ _ (fun p hp => by
    obtain ⟨h1, h2⟩ := hV b1 hb1 p hp
    exact ⟨h1, by show memory.classAt a1.frame _ = _; rw [hFa]; exact h2⟩) hp1 hp2).1

theorem ExecSyntheticLoads.nil_eq {rv : SpikeRegView lang profile} {base : Nat}
    {q q' : MemoryRegisters language profile} (h : ExecSyntheticLoads rv base [] q q') : q' = q := by
  cases h; rfl

theorem WriteParams.nil_eq {memory : Memory lang profile} {ceiling : Nat}
    {q q' : MemoryRegisters language profile} (h : memory.WriteParams [] [] q q' false ceiling) : q' = q := by
  cases h; rfl

/-! ## Value-free shapes

The witness names slots without runtime values. A shape is a slot with its value erased. -/

namespace EdgeSlot
variable {Ty Val : Type}

/-- The slot without its runtime value. -/
def shape : EdgeSlot Ty Val → EdgeSlot Ty Unit
  | .mat ty p c _ => .mat ty p c ()
  | .virt ty x c _ => .virt ty x c ()

@[simp] theorem root_shape (sl : EdgeSlot Ty Val) : sl.shape.root = sl.root := by cases sl <;> rfl
@[simp] theorem memParam_shape (sl : EdgeSlot Ty Val) : sl.shape.memParam = sl.memParam := by
  cases sl <;> rfl

theorem rhoAfter_shape {Literal : Ty → Type} :
    ∀ (rho : Rho Ty Literal) (slots : List (EdgeSlot Ty Val)),
      rhoAfter rho (slots.map shape) = rhoAfter rho slots
  | _, [] => rfl
  | _, .mat .. :: rest => rhoAfter_shape _ rest
  | _, .virt .. :: rest => rhoAfter_shape _ rest

theorem allCaps_shape : ∀ (slots : List (EdgeSlot Ty Val)),
    (allCaps (slots.map shape)).map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue Ty))) =
      (allCaps slots).map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue Ty)))
  | [] => rfl
  | .mat .. :: rest => by simp [shape, allCaps, allCaps_shape rest]
  | .virt .. :: rest => by simp [shape, allCaps, allCaps_shape rest]

theorem captures_length_shape : ∀ (slots : List (EdgeSlot Ty Val)),
    (captures (slots.map shape)).length = (captures slots).length
  | [] => rfl
  | .mat .. :: rest => by simp [shape, captures, captures_length_shape rest]
  | .virt .. :: rest => by simp [shape, captures, captures_length_shape rest]

/-- The register jump's slots: one per virtual parameter, in parameter order, with header
register `p` taken from `ps` in order. -/
def jumps : List (EdgeSlot Ty Val) → List Nat → List (JumpSlot Ty Val)
  | [], _ => []
  | .mat .. :: rest, ps => jumps rest ps
  | .virt ty x c v :: rest, p :: ps => ⟨ty, x, c, ⟨p⟩, v⟩ :: jumps rest ps
  | .virt .. :: _, [] => []

theorem jumps_mem : ∀ (slots : List (EdgeSlot Ty Val)) (ps : List Nat) (j : JumpSlot Ty Val),
    j ∈ jumps slots ps → EdgeSlot.virt j.ty j.x j.c j.v ∈ slots
  | [], _, _, h => nomatch h
  | .mat .. :: rest, ps, j, h => List.mem_cons_of_mem _ (jumps_mem rest ps j h)
  | .virt .. :: _, [], _, h => nomatch h
  | .virt ty x c v :: rest, p :: ps, j, h => by
    rcases List.mem_cons.mp h with rfl | h
    · exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (jumps_mem rest ps j h)

theorem jumps_covers : ∀ (slots : List (EdgeSlot Ty Val)) (ps : List Nat),
    (captures slots).length ≤ ps.length →
    ∀ ty x (c : SSAValue Ty ty) v, EdgeSlot.virt ty x c v ∈ slots → x ∈ (jumps slots ps).map (·.x)
  | [], _, _, _, _, _, _, h => nomatch h
  | .mat .. :: rest, ps, hL, ty, x, c, v, h => by
    rcases List.mem_cons.mp h with h | h
    · cases h
    · exact jumps_covers rest ps hL ty x c v h
  | .virt .. :: rest, [], hL, _, _, _, _, _ => by simp [captures] at hL
  | .virt ty' x' c' v' :: rest, p :: ps, hL, ty, x, c, v, h => by
    simp only [captures, List.length_cons, Nat.add_le_add_iff_right] at hL
    rcases List.mem_cons.mp h with h | h
    · cases h; exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (jumps_covers rest ps hL ty x c v h)

end EdgeSlot

namespace JumpSlot
variable {Ty Val : Type}
/-- The jump slot without its runtime value. -/
def shape (j : JumpSlot Ty Val) : JumpSlot Ty Unit := ⟨j.ty, j.x, j.c, j.p, ()⟩
end JumpSlot

namespace CarriedSlot
variable {Ty Val : Type} {Literal : Ty → Type}
/-- The carried slot without its runtime value. Its source read `cur` (a register or a
literal) is static data. -/
def shape (k : CarriedSlot Ty Literal Val) : CarriedSlot Ty Literal Unit :=
  ⟨k.ty, k.x, k.cur, k.cap, k.param, ()⟩
@[simp] theorem header_shape (k : CarriedSlot Ty Literal Val) : k.header.shape = k.shape.header := rfl
end CarriedSlot

theorem EdgeSlot.jumps_shape {Ty Val : Type} : ∀ (slots : List (EdgeSlot Ty Val)) (ps : List Nat),
    (EdgeSlot.jumps slots ps).map JumpSlot.shape = EdgeSlot.jumps (slots.map EdgeSlot.shape) ps
  | [], _ => rfl
  | .mat .. :: rest, ps => EdgeSlot.jumps_shape rest ps
  | .virt .. :: _, [] => rfl
  | .virt .. :: rest, _ :: ps => by
    simp only [EdgeSlot.jumps, List.map_cons, EdgeSlot.shape, EdgeSlot.jumps_shape rest ps]; rfl

theorem jumpXs_shape (js : List (JumpSlot language.operands.Ty language.operands.Val)) :
    jumpXs js = (js.map JumpSlot.shape).map (·.x) := by
  induction js with
  | nil => rfl
  | cons j rest ih => simp [jumpXs, ih, JumpSlot.shape]

theorem jumpParams_shape (base : Nat) (js : List (JumpSlot language.operands.Ty language.operands.Val)) :
    jumpParams base js =
      (js.map JumpSlot.shape).map fun j => (⟨j.ty, BIR.register base j.p⟩ : Sigma (MemoryPlace _)) := by
  induction js with
  | nil => rfl
  | cons j rest ih => simp [jumpParams, ih, JumpSlot.shape]

theorem jumpReads_shape (base : Nat) (js : List (JumpSlot language.operands.Ty language.operands.Val)) :
    jumpReads (lang := lang) base js =
      (js.map JumpSlot.shape).map fun j =>
        (⟨j.ty, BIR.registerRead (lang := lang) base (.value j.c)⟩ : Sigma (MemoryRead _ lang.literal)) := by
  induction js with
  | nil => rfl
  | cons j rest ih => simp [jumpReads, ih, JumpSlot.shape]

/-- The capture reads depend only on the slots' shape. -/
theorem EdgeSlot.capReads_eq (base : Nat) {Val : Type} :
    ∀ slots : List (EdgeSlot language.operands.Ty Val),
      EdgeSlot.capReads (lang := lang) base slots = EdgeSlot.capReads (lang := lang) base (slots.map shape)
  | [] => rfl
  | .mat .. :: rest => by simp [EdgeSlot.capReads, shape, capReads_eq base rest]
  | .virt .. :: rest => by simp [EdgeSlot.capReads, shape, capReads_eq base rest]

theorem EdgeSlot.matDests_shape {Ty Val : Type} :
    ∀ slots : List (EdgeSlot Ty Val), EdgeSlot.matDests (slots.map shape) = EdgeSlot.matDests slots
  | [] => rfl
  | .mat .. :: rest => by simp [EdgeSlot.matDests, shape, matDests_shape rest]
  | .virt .. :: rest => by simp [EdgeSlot.matDests, shape, matDests_shape rest]

theorem EdgeSlot.capReads_tys (base : Nat) {Val : Type} :
    ∀ slots : List (EdgeSlot language.operands.Ty Val),
      (EdgeSlot.capReads (lang := lang) base slots).map Sigma.fst = (EdgeSlot.matDests slots).map Sigma.fst
  | [] => rfl
  | .mat .. :: rest => by simp [EdgeSlot.capReads, EdgeSlot.matDests, capReads_tys base rest]
  | .virt .. :: rest => by simp [EdgeSlot.capReads, EdgeSlot.matDests, capReads_tys base rest]

/-- The capture block's body: one synthetic `transfer` of the materialized captures. -/
def captureBody (base : Nat) (site : CFGSite) (slots0 : List (EdgeSlot language.operands.Ty Unit)) :
    List (MemoryViewOp lang) :=
  [.synthetic site (.transfer (EdgeSlot.matDests slots0) (EdgeSlot.capReads (lang := lang) base slots0))]

/-! ## The edge clause -/

/-- The register jump's slots of the static data: one per virtual parameter, then one per
carried root. -/
def edgeJumps {Ty : Type} {Literal : Ty → Type} (slots0 : List (EdgeSlot Ty Unit)) (ps : List Nat)
    (ks0 : List (CarriedSlot Ty Literal Unit)) : List (JumpSlot Ty Unit) :=
  EdgeSlot.jumps slots0 ps ++ ks0.map CarriedSlot.header

/-- The capture registers of the static data: one per parameter, then one per carried root. -/
def edgeCaps {Ty : Type} {Literal : Ty → Type} (slots0 : List (EdgeSlot Ty Unit))
    (ks0 : List (CarriedSlot Ty Literal Unit)) :
    List (Sigma (SSAValue Ty)) :=
  (EdgeSlot.allCaps slots0).map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue Ty))) ++
    ks0.map fun k => ⟨k.ty, k.cap⟩

/-- **The capture jump's arguments** in the clause's lowered code (`S`'s ending): the renamed
source arguments, then each carried root's current register or literal. -/
def edgeCapArgs (base : Nat) {tys : List language.operands.Ty}
    (sArgs : Args (SSARead language.operands.Ty lang.literal) tys) {Val : Type}
    (ks0 : List (CarriedSlot language.operands.Ty lang.literal Val)) :
    List (Sigma (MemoryRead language.operands.Ty lang.literal)) :=
  (decodeArgs base sArgs).memoryReads ++ ks0.map fun k => ⟨k.ty, BIR.registerRead (lang := lang) base k.cur⟩

theorem edgeCapArgs_whole (base : Nat) {tys : List language.operands.Ty}
    (sArgs : Args (SSARead language.operands.Ty lang.literal) tys) {Val : Type}
    (ks0 : List (CarriedSlot language.operands.Ty lang.literal Val)) :
    ReadsWhole (lang := lang) (edgeCapArgs base sArgs ks0) := by
  intro r hr
  rcases List.mem_append.mp hr with hr | hr
  · exact (decodeArgs_whole base sArgs).memoryReads r hr
  · obtain ⟨k, -, rfl⟩ := List.mem_map.mp hr
    exact registerRead_whole (lang := lang) base k.cur

macro_rules | `(tactic| whole) => `(tactic| exact edgeCapArgs_whole _ _ _)

/-- **The `RenamingOf` edge clause** for a `Memory` jump to `T` reading `mArgs`, lowered
through the split block `S` and the capture block `C`. `rhoEnd` is the source block's end
`rho`, `rho1` the `rho` after the argument reads, and `entry` the entry `rho` of `T`. The
virtual parameters' header registers are `ps` (in parameter order). The carried roots are
`ks0`. -/
structure EdgeRenaming (mem : Memory lang profile) (rv : SpikeRegView lang profile) (base : Nat)
    (fn : FnId) (siteOf : Nat → CFGSite) (entry : Rho language.operands.Ty lang.literal)
    (T S C : BlockId) {tys : List language.operands.Ty}
    (mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys)
    (loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)))
    (sArgs : Args (SSARead language.operands.Ty lang.literal) tys)
    (rhoEnd rho1 : Rho language.operands.Ty lang.literal)
    (slots0 : List (EdgeSlot language.operands.Ty Unit)) (ps : List Nat)
    (ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit))
    (blkS blkC blkT blkM : MemoryBlock lang) : Prop where
  -- the source arguments
  argsRename : ArgsRename siteOf 0 rhoEnd mArgs loads sArgs rho1
  /-- The argument loads are fresh against the source block's end map (`LoadsFresh`, as on
  `InstsRename.cons`). The rest of `LoadsWellFormed` is derived (`EdgeRenaming.loadsWellFormed`). -/
  loadsFresh : LoadsFresh rhoEnd loads
  tysEq : tys = (EdgeSlot.allCaps slots0).map Sigma.fst
  -- the `Memory` target
  blockOfM : blockOf mem fn T = some blkM
  paramsM : blkM.params = slots0.map EdgeSlot.memParam
  -- the split shape
  blockOfS : blockOf rv.metaView fn S = some blkS
  paramsS : blkS.params = []
  /-- `S`'s lowered body is the argument loads. -/
  bodyS : rv.bodyAt fn S = some (loads.map (decodeRegOp base))
  endS : blkS.ending = .jump ⟨C, edgeCapArgs (lang := lang) base sArgs ks0⟩
  blockOfC : blockOf rv.metaView fn C = some blkC
  paramsC : blkC.params = (edgeCaps slots0 ks0).map fun c => ⟨c.1, BIR.register base c.2⟩
  /-- `C`'s lowered body moves the materialized captures into their places. -/
  bodyC : ∃ site, rv.bodyAt fn C = some (captureBody (lang := lang) base site slots0)
  endC : blkC.ending = .jump ⟨T, (edgeJumps slots0 ps ks0).map fun j =>
    ⟨j.ty, BIR.registerRead (lang := lang) base (.value j.c)⟩⟩
  blockOfT : blockOf rv.metaView fn T = some blkT
  paramsT : blkT.params = (edgeJumps slots0 ps ks0).map fun j => ⟨j.ty, BIR.register base j.p⟩
  psLen : (EdgeSlot.captures slots0).length ≤ ps.length
  -- the capture registers
  capFresh : ∀ c ∈ edgeCaps slots0 ks0, ∀ x sr, rho1 x = some sr →
    match sr.2 with | .value v => v.id ≠ c.2.id | .literal _ => True
  -- the carried roots
  carriedIncoming : ∀ k ∈ ks0, ∃ g, mem.graphAt fn = some g ∧
    (k.x, k.ty) ∈ (letI := language.typeDecidableEq; g.incomingBindings language.operands.isCopy T)
  carriedVirtual : ∀ k ∈ ks0, mem.classAt fn k.x = some .virtual ∧ mem.rootType fn k.x = some k.ty
  carriedNotParam : ∀ k ∈ ks0, ∀ sl ∈ slots0, sl.root ≠ k.x
  /-- Each carried root is read from its `rho1` entry: a register, or a literal (gap 4). -/
  carriedRho : ∀ k ∈ ks0, rho1 k.x = some ⟨k.ty, k.cur⟩
  /-- A literal-carried root has a `Copy` type, since literals exist only for `Copy` types. The
  capture register then never needs a `linearOwned` owner. -/
  carriedLitCopy : ∀ k ∈ ks0, ∀ lit, k.cur = .literal lit → language.operands.isCopy k.ty = true
  -- the header registers
  xNodup : ((edgeJumps slots0 ps ks0).map (·.x)).Nodup
  pc : ∀ j ∈ edgeJumps slots0 ps ks0, ∀ j' ∈ edgeJumps slots0 ps ks0, j'.c.id ≠ j.p.id
  -- non-interference and agreement
  nonInterfering : RootsNonInterfering rhoEnd ((edgeJumps slots0 ps ks0).map (·.x))
    ((edgeJumps slots0 ps ks0).map fun j => j.p.id)
  entryAt : ∀ j ∈ edgeJumps slots0 ps ks0, entry j.x = some ⟨j.ty, .value j.p⟩
  /-- Outside the re-pointed roots `entry` keeps every linear root `rho1` maps. -/
  keepLinear : ∀ z e, z ∉ (edgeJumps slots0 ps ks0).map (·.x) → rho1 z = some e →
    language.operands.isCopy e.1 = false → entry z = some e
  /-- Outside the re-pointed roots `entry` maps only what `rho1` maps; it may prune Copy roots. -/
  agree : ∀ z e, z ∉ (edgeJumps slots0 ps ks0).map (·.x) → entry z = some e → rho1 z = some e

/-- The `Memory` target block at any state of the edge's function (`blockOfM`). -/
theorem EdgeRenaming.blockM {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem rv base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (s : MemoryRegisters language profile) (hs : s.frame = fn) :
    mem.blockAt { s with block := T } = some blkM := by
  subst hs; exact h.blockOfM

/-- The split block `S` at any state of the edge's function (`blockOfS`). -/
theorem EdgeRenaming.blockS {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem rv base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (s : MemoryRegisters language profile) (hs : s.frame = fn) :
    rv.metaView.blockAt { s with block := S } = some blkS := by
  subst hs; exact h.blockOfS

/-- The capture block `C` at any state of the edge's function (`blockOfC`). -/
theorem EdgeRenaming.blockC {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem rv base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (s : MemoryRegisters language profile) (hs : s.frame = fn) :
    rv.metaView.blockAt { s with block := C } = some blkC := by
  subst hs; exact h.blockOfC

/-- The register-view target block `T` at any state of the edge's function (`blockOfT`). -/
theorem EdgeRenaming.blockT {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem rv base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (s : MemoryRegisters language profile) (hs : s.frame = fn) :
    rv.metaView.blockAt { s with block := T } = some blkT := by
  subst hs; exact h.blockOfT

/-- **The edge's argument loads are well formed** (`LoadsWellFormed`, derived as for an
instruction, `InstLoweredAt.loadsWellFormed`): the clause gives their freshness (`loadsFresh`), `S`'s
lowered body is exactly the loads (`bodyS`, `MatLoadIn.map_decode_inj`), so formation gives their
distinctness, type and class, and `hCls` (the source jump's places, `PromotionPlacesWF`) the class of
the places they read. -/
theorem EdgeRenaming.loadsWellFormed {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (hFm : ssa.Formed) (hBase : ssa.baseOf fn = base)
    (hCls : ∀ p ∈ mArgs.promotionPlaces, mem.classAt fn p.2.logical.root = some p.2.storage) :
    LoadsWellFormed mem ssa.regView fn base rhoEnd loads [] := by
  subst hBase
  have hShape := h.argsRename.matLoads
  obtain ⟨locals, g, blk, hL, hb, hEq⟩ := SpikeSSA.lowered_of_bodyAt h.bodyS
  have hBody : blk.body = loads := MatLoadIn.map_decode_inj hShape hEq
  exact loadsWellFormed_of_lowered hFm hL hb hCls (hBody ▸ List.Sublist.refl _) h.loadsFresh hShape

/-- **The capture registers are distinct**: they are `C`'s parameters, distinct registers of the
formed lowered program (`SpikeSSA.regView_params_nodup`). -/
theorem EdgeRenaming.capNodup {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (hFm : ssa.Formed) :
    ((edgeCaps slots0 ks0).map fun c => c.2.id).Nodup := by
  have hN := ssa.regView_params_nodup hFm _ _ h.blockOfC
  rw [h.paramsC, List.map_map] at hN
  have hN' : (((edgeCaps slots0 ks0).map fun c => c.2.id).map fun n => (⟨base + n⟩ : PlaceId)).Nodup := by
    rw [List.map_map]; exact hN
  exact List.Pairwise.of_map _ (fun a b h hab => h (by rw [hab])) hN'

/-- **The header registers are distinct**: they are `T`'s parameters (`SpikeSSA.regView_params_nodup`). -/
theorem EdgeRenaming.pNodup {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (hFm : ssa.Formed) :
    ((edgeJumps slots0 ps ks0).map fun j => j.p.id).Nodup := by
  have hN := ssa.regView_params_nodup hFm _ _ h.blockOfT
  rw [h.paramsT, List.map_map] at hN
  have hN' : (((edgeJumps slots0 ps ks0).map fun j => j.p.id).map fun n => (⟨base + n⟩ : PlaceId)).Nodup := by
    rw [List.map_map]; exact hN
  exact List.Pairwise.of_map _ (fun a b h hab => h (by rw [hab])) hN'

/-! ## The clause gives the simulation of the edge -/

/-- The carried roots' runtime values: each carried root of the clause is bound after the
argument reads (`CertBound.carried`), so the slots can be filled with its value. -/
theorem carried_slots_of_bound {qMid : MemoryRegisters language profile}
    (ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit))
    (hK : ∀ k ∈ ks0, k.x ∈ qMid.live ∧ k.x ∈ qMid.initialized ∧
      (AList.lookup qMid.virtualValues k.x).isSome) :
    ∃ ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val),
      ks.map CarriedSlot.shape = ks0 ∧ ∀ k ∈ ks, k.x ∈ qMid.live ∧ k.x ∈ qMid.initialized ∧
        AList.lookup qMid.virtualValues k.x = some k.v := by
  induction ks0 with
  | nil => exact ⟨[], rfl, fun _ h => nomatch h⟩
  | cons k0 rest ih =>
    obtain ⟨ks, hks, hB⟩ := ih fun k hk => hK k (List.mem_cons_of_mem _ hk)
    obtain ⟨hl, hi, hv⟩ := hK k0 List.mem_cons_self
    obtain ⟨v, hv⟩ := Option.isSome_iff_exists.mp hv
    refine ⟨⟨k0.ty, k0.x, k0.cur, k0.cap, k0.param, v⟩ :: ks, ?_, fun k hk => ?_⟩
    · simp only [List.map_cons, hks]; rfl
    · rcases List.mem_cons.mp hk with rfl | hk
      · exact ⟨hl, hi, hv⟩
      · exact hB k hk

section Halves

/-- **The edge prefix (rd23 Q1).** The register view's run from `S`'s entry `qS` to `C`'s entry
`qC`, read off the clause's lowered code: `S`'s body is the synthetic `loads` (`EdgeRenaming.bodyS`),
run as `ExecSyntheticLoads`, and `S`'s ending jumps to `C` with the capture arguments `capArgs`
(`EdgeRenaming.endS`). The run chooses nothing: its loads and its jump write registers only
(`ChoiceFree`, `SSARenamingEdgeChoice`). It describes the target's own run, not the run a
source step induces. -/
def EdgePrefix (rv : SpikeRegView lang profile) (base : Nat)
    (loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))) (C : BlockId)
    (capArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal)))
    (qS qC : MemoryRegisters language profile) : Prop :=
  ∃ qL, ExecSyntheticLoads rv base loads qS qL ∧ rv.metaView.Transfer ⟨C, capArgs⟩ qL qC false

theorem edgeCapArgs_shape (base : Nat) {tys : List language.operands.Ty}
    (sArgs : Args (SSARead language.operands.Ty lang.literal) tys)
    (ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val)) :
    edgeCapArgs (lang := lang) base sArgs (ks.map CarriedSlot.shape) =
      (decodeArgs base sArgs).memoryReads ++ ks.map fun k => ⟨k.ty, BIR.registerRead (lang := lang) base k.cur⟩ := by
  rw [edgeCapArgs, List.map_map]; rfl

/-- **The prefix half of the edge (rd23 Q1).** From `R` at the end of the source block and the
source's argument reads, the register view enters `S`, runs the clause's `EdgePrefix` to `C`'s
entry, and is related there by `StateRel` with every capture pending (the premise of the
transfer sub-step, `edge_transfer_progress` forward and `edge_transfer_simulates_at` at a
choice). `hBound` is the certificate's fact at the edge (`CertBound.carried`); it fills the
carried roots' slots `ks`. -/
theorem EdgeRenaming.prefix_half {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    {q q' qMid : MemoryRegisters language profile} {vals : List language.operands.Val}
    (hFrame : q.frame = fn)
    (hCompat : FrameCompat mem ssa fn base)
    (hCls : ∀ p ∈ mArgs.promotionPlaces, mem.classAt fn p.2.logical.root = some p.2.storage)
    (hR0 : R mem ssa.regView base rhoEnd [] [] q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hArgsReady : MixedArgsReady mem q mArgs)
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (hShape : slots.map EdgeSlot.shape = slots0)
    (hRead : mem.readOperands mArgs.memoryReads q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hBound : ∀ x t, (∃ g, mem.graphAt q.frame = some g ∧
        (x, t) ∈ (letI := language.typeDecidableEq; g.incomingBindings language.operands.isCopy T)) →
      mem.classAt q.frame x = some .virtual → VBound mem qMid.toMemoryFrame x t) :
    ∃ ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val),
    ks.map CarriedSlot.shape = ks0 ∧
    (∀ k ∈ ks, k.x ∈ qMid.live ∧ k.x ∈ qMid.initialized ∧ AList.lookup qMid.virtualValues k.x = some k.v) ∧
    ∃ qS qC, ssa.regView.metaView.Transfer ⟨S, []⟩ q' qS false ∧
      EdgePrefix ssa.regView base loads C (edgeCapArgs (lang := lang) base sArgs ks0) qS qC ∧
      StateRel mem ssa.regView base (rhoJump rho1 (ks.map CarriedSlot.capture)) (EdgeSlot.allCaps slots) qMid qC ∧
      ssa.regView.metaView.StateWF qC := by
  obtain ⟨ks, hKShape, hKBound⟩ := carried_slots_of_bound (qMid := qMid) ks0 fun k hk => by
    obtain ⟨g, hg, hm⟩ := h.carriedIncoming k hk
    obtain ⟨hl, hi, hv, _⟩ := hBound k.x k.ty ⟨g, hFrame ▸ hg, hm⟩ (hFrame ▸ (h.carriedVirtual k hk).1)
    exact ⟨hl, hi, hv⟩
  refine ⟨ks, hKShape, hKBound, ?_⟩
  have hLWF := h.loadsWellFormed hForm hCompat.baseEq hCls
  subst hFrame
  let jsC := ks.map CarriedSlot.capture
  have hMemK : ∀ k ∈ ks, k.shape ∈ ks0 := fun k hk => hKShape ▸ List.mem_map_of_mem hk
  have hCaps : (EdgeSlot.allCaps slots).map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue _))) ++
      jumpTargets jsC = edgeCaps slots0 ks0 := by
    rw [edgeCaps, ← hShape, EdgeSlot.allCaps_shape, ← hKShape]
    simp [jsC, jumpTargets, CarriedSlot.capture, CarriedSlot.shape, Function.comp_def]
  have hTys : tys = ((EdgeSlot.allCaps slots).map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue _)))).map
      Sigma.fst := by
    rw [h.tysEq, ← hShape]
    have := congrArg (List.map Sigma.fst) (EdgeSlot.allCaps_shape slots)
    simpa [List.map_map, Function.comp_def] using this
  have hKXNodup : (jumpXs jsC).Nodup := by
    have hX := h.xNodup
    rw [edgeJumps, List.map_append, ← hKShape, List.map_map] at hX
    rw [jumpXs_capture]
    have := (List.nodup_append.mp hX).2.1
    rwa [List.map_map] at this
  obtain ⟨qS', qL', qC', hEnter, hLoads, hCap, caps, hRegs, hR1⟩ :=
    capture_carried_split hForm (.jumpEdge q.frame S C) _ jsC hCompat hR0 hWF hWF' hLWF h.argsRename
      hArgsReady (by rw [hCaps]; exact hCompat.blockParamsTyped hForm (s := { q with block := C }) rfl (h.blockC q rfl) h.paramsC) (by rw [hCaps]; exact h.capFresh)
      (by rw [hCaps]; exact h.capNodup hForm) h.blockS h.paramsS h.blockC (by rw [hCaps]; exact h.paramsC) hTys
      (by rw [readArgs_eq_readOperands]; exact hRead)
      (fun j hj => by
        obtain ⟨k, hk, rfl⟩ := List.mem_map.mp hj; exact h.carriedRho k.shape (hMemK k hk))
      (fun j hj => by
        obtain ⟨k, hk, rfl⟩ := List.mem_map.mp hj; exact h.carriedLitCopy k.shape (hMemK k hk))
      (fun j hj => by
        obtain ⟨k, hk, rfl⟩ := List.mem_map.mp hj
        exact ⟨(h.carriedVirtual k.shape (hMemK k hk)).1, (h.carriedVirtual k.shape (hMemK k hk)).2,
          hKBound k hk⟩)
      hKXNodup
  rw [captureReads_carried, ← edgeCapArgs_shape, hKShape] at hCap
  obtain ⟨qMid1, preVals, hRead1, hPV, hRel1⟩ := hR1
  rw [hRead] at hRead1
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hRead1)
  have hCapsEq : caps = EdgeSlot.allCaps slots := pending_ext _ _ hRegs (hPV.trans hVals.symm)
  subst hCapsEq
  exact ⟨qS', qC', hEnter, ⟨qL', hLoads, hCap⟩, hRel1,
    (hLoads.stateWF (hWF'.transfer (by whole) hEnter)).transfer (by whole) hCap⟩

/-- **The jump half of the edge (rd23 Q1).** After the `Memory` edge `q → n` (normal) and the
register view's synthetic transfer ending in `qt`, related by `StateRel` under `rhoAfter`, the
register jump of `C` to `T` lands in `R` under `T`'s entry `rho` (`mixed_edge_carried_jump`,
then `edge_join`). The jump chooses nothing (`ChoiceFree`). -/
theorem EdgeRenaming.jump_half {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    {q qMid n qt : MemoryRegisters language profile} {vals : List language.operands.Val}
    (hFrame : q.frame = fn)
    (hCompat : FrameCompat mem ssa fn base) (hWF : mem.StateWF q)
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (hShape : slots.map EdgeSlot.shape = slots0)
    (hRead : mem.readOperands mArgs.memoryReads q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hOK : SlotsOK mem qMid slots)
    (hT : mem.Transfer ⟨T, mArgs.memoryReads⟩ q n false) (hFN : n.frame = q.frame)
    (ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val))
    (hKShape : ks.map CarriedSlot.shape = ks0)
    (hKBound : ∀ k ∈ ks, k.x ∈ qMid.live ∧ k.x ∈ qMid.initialized ∧
      AList.lookup qMid.virtualValues k.x = some k.v)
    (hRel2 : StateRel mem ssa.regView base (EdgeSlot.rhoAfter (rhoJump rho1 (ks.map CarriedSlot.capture)) slots) [] n qt)
    (hWFT' : ssa.regView.metaView.StateWF qt) :
    ∃ n'', ssa.regView.metaView.Transfer ⟨T, jumpReads (lang := lang) base
        (EdgeSlot.jumps slots ps ++ ks.map CarriedSlot.header)⟩ qt n'' false ∧
      R mem ssa.regView base entry [] [] n n'' := by
  subst hFrame
  let js := EdgeSlot.jumps slots ps
  let jsAll := js ++ ks.map CarriedSlot.header
  have hJsShape : jsAll.map JumpSlot.shape = edgeJumps slots0 ps ks0 := by
    simp only [jsAll, js, List.map_append, EdgeSlot.jumps_shape, hShape, edgeJumps, List.map_map,
      ← hKShape]
    rfl
  have hMemJ : ∀ j ∈ jsAll, j.shape ∈ edgeJumps slots0 ps ks0 :=
    fun j hj => hJsShape ▸ List.mem_map_of_mem hj
  have hMemK : ∀ k ∈ ks, k.shape ∈ ks0 := fun k hk => hKShape ▸ List.mem_map_of_mem hk
  have hMemS : ∀ sl ∈ slots, sl.shape ∈ slots0 := fun sl hs => hShape ▸ List.mem_map_of_mem hs
  have hXs : jumpXs jsAll = (edgeJumps slots0 ps ks0).map (·.x) := by
    rw [jumpXs_shape, hJsShape]
  have hPs : jsAll.map (fun j => j.p.id) = (edgeJumps slots0 ps ks0).map fun j => j.p.id := by
    rw [← hJsShape, List.map_map]; rfl
  have hJsX : jumpXs js = js.map (·.x) := by rw [jumpXs_shape, List.map_map]; rfl
  have hSlotsJs : ∀ ty x (c : SSAValue language.operands.Ty ty) v,
      EdgeSlot.virt ty x c v ∈ slots → x ∈ jumpXs js := by
    intro ty x c v hm
    rw [hJsX]
    refine EdgeSlot.jumps_covers slots ps ?_ ty x c v hm
    rw [← EdgeSlot.captures_length_shape, hShape]; exact h.psLen
  have hSub := ArgsRename.sub h.argsRename
  have hStatic : RootsNonInterfering rhoEnd (jumpXs jsAll) (jsAll.map fun j => j.p.id) := by
    rw [hXs, hPs]; exact h.nonInterfering
  obtain ⟨n'', hJ, rho', hR, hAt, hOther⟩ :=
    mixed_edge_carried_jump hForm (.jumpEdge q.frame C T) slots js ks hCompat hWF hRead h.argsRename.readsWhole hVals (h.blockM q rfl)
      (by rw [h.paramsM, ← hShape, List.map_map]; exact List.map_congr_left fun sl _ => EdgeSlot.memParam_shape sl)
      hOK hT hFN hRel2 hWFT'
      (fun k hk => ⟨(h.carriedVirtual k.shape (hMemK k hk)).1, (h.carriedVirtual k.shape (hMemK k hk)).2,
        hKBound k hk⟩)
      (fun k hk sl hs => by
        have := h.carriedNotParam k.shape (hMemK k hk) sl.shape (hMemS sl hs)
        rwa [EdgeSlot.root_shape] at this)
      (fun j hj => EdgeSlot.jumps_mem slots ps j hj)
      (by rw [hXs]; exact h.xNodup)
      (fun j hj => hCompat.blockParamsTyped hForm (s := { q with block := T }) rfl (h.blockT q rfl) h.paramsT j.shape (hMemJ j hj))
      (by rw [hPs]; exact h.pNodup hForm)
      (fun j hj j' hj' => h.pc j.shape (hMemJ j hj) j'.shape (hMemJ j' hj'))
      (pfresh_of_static slots js ks hStatic hSub hSlotsJs)
      h.blockT
      (by rw [jumpParams_shape, hJsShape]; exact h.paramsT)
  refine ⟨n'', hJ, ?_⟩
  refine edge_join slots jsAll hR hAt hOther (fun ty x c v hm => ?_)
    (fun j hj => h.entryAt j.shape (hMemJ j hj)) (fun z e hz he hc => h.keepLinear z e (hXs ▸ hz) he hc)
    (fun z e hz he => h.agree z e (hXs ▸ hz) he)
  rw [jumpXs_append]; exact List.mem_append_left _ (hSlotsJs ty x c v hm)

end Halves

/-- The split run's parts, as sub-relations of `Memory` (`EdgeRenaming.simulates_split`
assembles them into program steps): the prefix half, the forward transfer sub-step
(`edge_transfer_progress`) and the jump half. `hBound` is the certificate's fact at the edge:
every incoming virtual root of `T` is bound after the argument reads (`CertBound.carried` at a
jump, `CertBound.carried_branch` at a branch arm). -/
theorem EdgeRenaming.simulates_parts {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    {q q' qMid n : MemoryRegisters language profile} {vals : List language.operands.Val}
    (hFrame : q.frame = fn)
    (hCompat : FrameCompat mem ssa fn base)
    (hCls : ∀ p ∈ mArgs.promotionPlaces, mem.classAt fn p.2.logical.root = some p.2.storage)
    (hR0 : R mem ssa.regView base rhoEnd [] [] q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hArgsReady : MixedArgsReady mem q mArgs)
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (hShape : slots.map EdgeSlot.shape = slots0)
    (hRead : mem.readOperands mArgs.memoryReads q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hOK : SlotsOK mem qMid slots)
    (hT : mem.Transfer ⟨T, mArgs.memoryReads⟩ q n false)
    (hBound : ∀ x t, (∃ g, mem.graphAt q.frame = some g ∧
        (x, t) ∈ (letI := language.typeDecidableEq; g.incomingBindings language.operands.isCopy T)) →
      mem.classAt q.frame x = some .virtual → VBound mem qMid.toMemoryFrame x t) :
    ∃ ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val),
    ks.map CarriedSlot.shape = ks0 ∧
    ∃ qS' qL' qC' qa qt n'' vs,
      ssa.regView.metaView.Transfer ⟨S, []⟩ q' qS' false ∧
      ExecSyntheticLoads ssa.regView base loads qS' qL' ∧
      ssa.regView.metaView.Transfer ⟨C, (decodeArgs base sArgs).memoryReads ++
        ks.map fun k => ⟨k.ty, BIR.registerRead (lang := lang) base k.cur⟩⟩ qL' qC' false ∧
      ssa.regView.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) qC' = some (vs, qa) ∧
      ssa.regView.metaView.ParamOutcome
        ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs qa qt false ∧
      ssa.regView.metaView.Transfer ⟨T, jumpReads (lang := lang) base
        (EdgeSlot.jumps slots ps ++ ks.map CarriedSlot.header)⟩ qt n'' false ∧
      R mem ssa.regView base entry [] [] n n'' := by
  obtain ⟨ks, hKShape, hKBound, qS', qC', h1, ⟨qL', h2, h3⟩, hRel1, hWFC'⟩ :=
    h.prefix_half hForm hFrame hCompat hCls hR0 hWF hWF' hArgsReady slots hShape hRead hVals hBound
  have hCompatQ : FrameCompat mem ssa q.frame base := hFrame ▸ hCompat
  obtain ⟨vs, qa, qt, hReadT, hPOT, hRel2, hFN, -, -⟩ :=
    edge_transfer_progress hForm hHdr (rho := rhoJump rho1 (ks.map CarriedSlot.capture)) slots ⟨T, mArgs.memoryReads⟩
      hCompatQ h.argsRename.readsWhole hRead hVals hRel1 hWF hWFC' (h.blockM q hFrame)
      (by rw [h.paramsM, ← hShape, List.map_map]; exact List.map_congr_left fun sl _ => EdgeSlot.memParam_shape sl)
      hOK hT
  have hWFT' : ssa.regView.metaView.StateWF qt := (hWFC'.readOperands (by whole) hReadT).1.paramOutcome hPOT
  obtain ⟨n'', hJ, hR⟩ :=
    h.jump_half hForm hFrame hCompat hWF slots hShape hRead hVals hOK hT hFN ks hKShape hKBound hRel2 hWFT'
  rw [← hKShape, edgeCapArgs_shape] at h3
  exact ⟨ks, hKShape, qS', qL', qC', qa, qt, n'', vs, h1, h2, h3, hReadT, hPOT, hJ, hR⟩

theorem regs_with_block {s : MemoryRegisters language profile} {b : BlockId} (h : s.block = b) :
    { s with block := b } = s := by
  cases s; cases h; rfl

/-- **The edge clause gives the split run from `S` as program steps.** The `RegView`'s entry
transfer into `S` (from a jump or a branch arm) is returned, the rest of the run is
`SpikeRegView.Steps`.

The `RegView` starts at the end of the lowered source block, whose terminator jumps to `S` with
no arguments. It runs `S`'s loads, `S`'s jump to `C`, `C`'s synthetic `transfer` and `C`'s jump to
`T`: each is one `SpikeRegView.Step`, fetched from `ssa.regView.bodies`.

The runtime facts are those of the `Memory` edge:
- `R` at the source;
- the argument reads;
- the parameter writes;
- the runtime slot values;
- the definite-binding certificate (`CertBound`, a reachable-state invariant of `Memory`) at the
  jump, with the source block's jump terminator.

The carried roots are bound after the argument reads by the certificate (`CertBound.carried`),
so their slots are filled from the state; no hypothesis about them remains. -/
theorem EdgeRenaming.simulates_split {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    {q q' qMid n : MemoryRegisters language profile} {vals : List language.operands.Val}
    (hFrame : q.frame = fn)
    (hCompat : FrameCompat mem ssa fn base)
    (hCls : ∀ p ∈ mArgs.promotionPlaces, mem.classAt fn p.2.logical.root = some p.2.storage)
    (hR0 : R mem ssa.regView base rhoEnd [] [] q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hArgsReady : MixedArgsReady mem q mArgs)
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (hShape : slots.map EdgeSlot.shape = slots0)
    (hRead : mem.readOperands mArgs.memoryReads q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hOK : SlotsOK mem qMid slots)
    (hT : mem.Transfer ⟨T, mArgs.memoryReads⟩ q n false)
    (hBound : ∀ x t, (∃ g, mem.graphAt q.frame = some g ∧
        (x, t) ∈ (letI := language.typeDecidableEq; g.incomingBindings language.operands.isCopy T)) →
      mem.classAt q.frame x = some .virtual → VBound mem qMid.toMemoryFrame x t)
    (hEx : q.resourceExhausted = false) :
    ∃ qS' n'', ssa.regView.metaView.Transfer ⟨S, []⟩ q' qS' false ∧ qS'.resourceExhausted = false ∧
      (ssa.regView.Steps qS' n'' ∧ n''.frame = fn ∧ n''.block = T ∧ n''.instruction = 0) ∧
      R mem ssa.regView base entry [] [] n n'' := by
  obtain ⟨ks, hKShape, qS', qL', qC', qa, qt, n'', vs, h1, h2, h3, h4, h5, h6, hR⟩ :=
    h.simulates_parts hForm hHdr hFrame hCompat hCls hR0 hWF hWF' hArgsReady slots hShape hRead hVals hOK hT hBound
  refine ⟨qS', n'', h1, ?_, ?_, hR⟩
  · have hRel : StateRel mem ssa.regView base rhoEnd [] q q' := by
      obtain ⟨qm, pv, hrd, _, hRel⟩ := hR0
      simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hrd
      obtain ⟨-, rfl⟩ := hrd
      exact hRel
    exact (transfer_ctx h1).2.2.2.trans (hRel.exhaustedEq.trans hEx)
  have hRel : StateRel mem ssa.regView base rhoEnd [] q q' := by
    obtain ⟨qm, pv, hrd, _, hRel⟩ := hR0
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hrd
    obtain ⟨-, rfl⟩ := hrd
    exact hRel
  have hF' : q'.frame = fn := hRel.frameEq.trans hFrame
  have hEx' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hEx
  obtain ⟨hFS, hBS, hIS, hES⟩ := transfer_ctx h1
  -- `S`'s loads
  have hAtS : ∀ s : MemoryRegisters language profile, s.frame = qS'.frame → s.block = qS'.block →
      ssa.regView.bodyAt s.frame s.block = some (loads.map (decodeRegOp base)) ∧ ssa.regView.metaView.blockAt s = some blkS := by
    intro s hs hb
    have hsf : s.frame = fn := hs.trans (hFS.trans hF')
    have hsb : s.block = S := hb.trans hBS
    refine ⟨by rw [hsf, hsb]; exact h.bodyS, ?_⟩
    have := h.blockS s hsf
    rwa [regs_with_block hsb] at this
  obtain ⟨stL, hFL, hBL, hIL, hEL⟩ := ExecSyntheticLoads.steps h2 hAtS
    (by rw [hIS, List.drop_zero, Nat.zero_add, ← List.length_map (f := decodeRegOp base),
      List.drop_length, List.append_nil]) (hES.trans hEx')
  -- `S`'s jump to `C`
  have hBodyL := (hAtS qL' hFL hBL).1
  have hBlkL := (hAtS qL' hFL hBL).2
  obtain ⟨hFC, hBC, hIC, hEC⟩ := transfer_ctx h3
  have st2 : ssa.regView.Step qL' qC' :=
    ssa.regView.step_ctrl hBodyL hBlkL (by rw [hIL, hIS, Nat.zero_add, List.length_map]) hEL (hEC.trans hEL)
      (by rw [h.endS, ← hKShape, edgeCapArgs_shape]; exact h3)
  -- `C`'s synthetic transfer
  obtain ⟨site, hBodyC⟩ := h.bodyC
  have hCf : qC'.frame = fn := hFC.trans (hFL.trans (hFS.trans hF'))
  have hBlkC : ssa.regView.metaView.blockAt qC' = some blkC := by
    have := h.blockC qC' hCf
    rwa [regs_with_block hBC] at this
  have hBodyC' : ssa.regView.bodyAt qC'.frame qC'.block = some (captureBody (lang := lang) base site slots0) := by
    rw [hCf, hBC]; exact hBodyC
  have hOp : ssa.regView.opStep qC' qt.advance
      (.synthetic site (.transfer (EdgeSlot.matDests slots0) (EdgeSlot.capReads (lang := lang) base slots0)))
      false := by
    refine ⟨vs, qa, qt, ?_, EdgeSlot.capReads_tys base slots0, ?_, rfl⟩
    · rw [← hShape, ← EdgeSlot.capReads_eq]; exact h4
    · rw [← hShape, EdgeSlot.matDests_shape]; exact h5
  obtain ⟨hFt, hBt, hIt, hEt⟩ := readParams_ctx h4 h5
  have st3 : ssa.regView.Step qC' qt.advance :=
    ssa.regView.step_op hBodyC' hBlkC (by rw [hIC]; rfl) (hEC.trans hEL) (hEt.trans (hEC.trans hEL)) hOp
  -- `C`'s jump to `T`
  have hBlkt : ssa.regView.metaView.blockAt qt.advance = some blkC := by
    have := h.blockC qt.advance (hFt.trans hCf)
    rwa [regs_with_block (show qt.advance.block = C from hBt.trans hBC)] at this
  have hBodyt : ssa.regView.bodyAt qt.advance.frame qt.advance.block =
      some (captureBody (lang := lang) base site slots0) := by
    show ssa.regView.bodyAt qt.frame qt.block = _
    rw [hFt, hBt]; exact hBodyC'
  obtain ⟨_, _, _, hEn⟩ := transfer_ctx h6
  have st4 : ssa.regView.Step qt.advance n'' :=
    ssa.regView.step_ctrl hBodyt hBlkt (by show qt.instruction + 1 = 1; rw [hIt, hIC])
      (hEt.trans (hEC.trans hEL)) (hEn.trans (hEt.trans (hEC.trans hEL)))
      (by
        rw [h.endC]
        have hJ := Transfer.setPC (qt.instruction + 1) h6
        rwa [jumpReads_shape, List.map_append, EdgeSlot.jumps_shape, hShape, List.map_map,
          show (JumpSlot.shape ∘ CarriedSlot.header) = CarriedSlot.header ∘ CarriedSlot.shape from rfl,
          ← List.map_map, hKShape] at hJ)
  obtain ⟨hFn, hBn, hIn, -⟩ := transfer_ctx h6
  exact ⟨stL.trans (.step st2 (.step st3 (.single st4))), hFn.trans (hFt.trans hCf), hBn, hIn⟩

/-- **The edge clause gives the split run as program steps, and `R` under the target's entry
`rho`.**

The `RegView` starts at the end of the lowered source block, whose terminator jumps to `S` with
no arguments. It runs that jump, `S`'s loads, `S`'s jump to `C`, `C`'s synthetic `transfer` and
`C`'s jump to `T`: each is one `SpikeRegView.Step`, fetched from `ssa.regView.bodies`.

The runtime facts are those of the `Memory` edge: `R` at the source, the argument reads, the
parameter writes, the runtime slot values, and the definite-binding certificate (`CertBound`, a
reachable-state invariant of `Memory`) at the jump. The carried roots are bound after the
argument reads by the certificate (`CertBound.carried`); no hypothesis about them remains. -/
theorem EdgeRenaming.simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    {q q' qMid n : MemoryRegisters language profile} {vals : List language.operands.Val}
    (hFrame : q.frame = fn)
    (hCompat : FrameCompat mem ssa fn base)
    (hCls : ∀ p ∈ mArgs.promotionPlaces, mem.classAt fn p.2.logical.root = some p.2.storage)
    (hR0 : R mem ssa.regView base rhoEnd [] [] q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hArgsReady : MixedArgsReady mem q mArgs)
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (hShape : slots.map EdgeSlot.shape = slots0)
    (hRead : mem.readOperands mArgs.memoryReads q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hOK : SlotsOK mem qMid slots)
    (hT : mem.Transfer ⟨T, mArgs.memoryReads⟩ q n false)
    {srcM : MemoryBlock lang} (hDB : mem.DefinitelyBound) (hCert : CertBound mem q)
    (hSrc : mem.blockAt q = some srcM) (hEnd : srcM.ending = .jump ⟨T, mArgs.memoryReads⟩)
    (hPC : q.instruction = srcM.body.length) (hEx : q.resourceExhausted = false)
    {bodyB : List (MemoryViewOp lang)} {blkB : MemoryBlock lang}
    (hBodyB : ssa.regView.bodyAt q'.frame q'.block = some bodyB) (hBlkB : ssa.regView.metaView.blockAt q' = some blkB)
    (hEndB : blkB.ending = .jump ⟨S, []⟩) (hPCB : q'.instruction = bodyB.length) :
    ∃ n'', (ssa.regView.Steps q' n'' ∧ n''.frame = fn ∧ n''.block = T ∧ n''.instruction = 0) ∧
      R mem ssa.regView base entry [] [] n n'' := by
  obtain ⟨qS', n'', h1, hES, ⟨hSt, hPt⟩, hR⟩ := h.simulates_split hForm hHdr hFrame hCompat hCls hR0 hWF hWF' hArgsReady slots hShape hRead
    hVals hOK hT (fun x t hI hC => CertBound.carried hDB hCert hSrc hEnd hPC hRead hI hC) hEx
  have hRel : StateRel mem ssa.regView base rhoEnd [] q q' := by
    obtain ⟨qm, pv, hrd, _, hRel⟩ := hR0
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hrd
    obtain ⟨-, rfl⟩ := hrd
    exact hRel
  have hEx' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hEx
  exact ⟨n'', ⟨.step (ssa.regView.step_ctrl hBodyB hBlkB hPCB hEx' hES (by rw [hEndB]; exact h1)) hSt, hPt⟩, hR⟩

/-! ## `RenamingOf` with the edge clause -/

/-- **An edge's clause**: the `Memory` edge to `T` reading `mReads` is lowered through the split
block `S`, `T` keeps its block id, and `EdgeRenaming` holds from `rhoEnd` into `T`'s entry
`rho`. -/
def EdgeClause (mem : Memory lang profile) (rv : SpikeRegView lang profile) (base : Nat) (fn : FnId)
    (w : RenamingWitness language.operands.Ty lang.literal) (siteOf : Nat → CFGSite)
    (rhoEnd : Rho language.operands.Ty lang.literal) (T : BlockId)
    (mReads : List (Sigma (MemoryRead language.operands.Ty lang.literal))) (S : BlockId) : Prop :=
  ∃ (C : BlockId) (tys : List language.operands.Ty)
    (mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys)
    (loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)))
    (sArgs : Args (SSARead language.operands.Ty lang.literal) tys)
    (rho1 : Rho language.operands.Ty lang.literal)
    (slots0 : List (EdgeSlot language.operands.Ty Unit)) (ps : List Nat)
    (ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)) (blkS blkC blkT blkM : MemoryBlock lang),
    w.blockMap T = some T ∧ mArgs.memoryReads = mReads ∧
    EdgeRenaming mem rv base fn siteOf (w.entryRho T) T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM

/-- **The terminator clause.** The lowered block `blkB` of the source block `src` ends in:
- for a jump to `T`: a jump to the split block `S` with no arguments, and the edge meets
  `EdgeClause` from the body's end `rho`;
- for a branch: a branch on the renamed test (`ReadRenames` with no loads, so the test is a
  literal or a virtual root) to one split block per arm, and each arm's edge meets `EdgeClause`
  from the `rho` after the test read;
- for a return: a return of the renamed operand (`ReadRenames` with no loads). Linear roots
  need no static condition: `Memory`'s `EndLocals` cannot end an initialized linear root, so a
  returning `Memory` state has none, and `linearOwned` then leaves no initialized linear
  register;
- for a trap: the same trap;
- `invalid` has no lowering. -/
def TermRenames (mem : Memory lang profile) (rv : SpikeRegView lang profile) (base : Nat) (fn : FnId)
    (w : RenamingWitness language.operands.Ty lang.literal) (src : BlockId)
    (rhoEnd : Rho language.operands.Ty lang.literal) (blkB : MemoryBlock lang) (ending : MemoryTerm lang) :
    Prop :=
    match ending with
    | .jump ⟨T, mReads⟩ =>
      ∃ S, blkB.ending = .jump ⟨S, []⟩ ∧ EdgeClause mem rv base fn w (fun i => .jumpArg fn src T i) rhoEnd T mReads S
    | .branch test ⟨Ty, rYes⟩ ⟨Tn, rNo⟩ =>
      ∃ (sTest : SSARead language.operands.Ty lang.literal lang.bool) (rhoT : Rho language.operands.Ty lang.literal)
        (Sy Sn : BlockId),
        ReadRenames (.branchCond fn src) rhoEnd test [] sTest rhoT ∧
        blkB.ending = .branch (BIR.registerRead (lang := lang) base sTest) ⟨Sy, []⟩ ⟨Sn, []⟩ ∧
        EdgeClause mem rv base fn w (fun i => .branchYesArg fn src Ty i) rhoT Ty rYes Sy ∧
        EdgeClause mem rv base fn w (fun i => .branchNoArg fn src Tn i) rhoT Tn rNo Sn
    | .ret none => blkB.ending = .ret none
    | .ret (some ⟨ty, op⟩) =>
      ∃ (sOp : SSARead language.operands.Ty lang.literal ty) (rho1 : Rho language.operands.Ty lang.literal),
        ReadRenames (.returnVal fn src) rhoEnd op [] sOp rho1 ∧
        blkB.ending = .ret (some ⟨ty, BIR.registerRead (lang := lang) base sOp⟩)
    | .trap kind origin => blkB.ending = .trap kind origin
    | .invalid => False

/-- **The terminator clause of a source block**: `src` maps to a lowered block `srcBlk`, whose
metadata block `blkB` (in every frame of `fn`) meets `TermRenames` for `src`'s terminator. -/
def JumpRenames (mem : Memory lang profile) (rv : SpikeRegView lang profile) (base : Nat) (fn : FnId)
    (w : RenamingWitness language.operands.Ty lang.literal) (src : BlockId)
    (rhoEnd : Rho language.operands.Ty lang.literal) (ending : MemoryTerm lang) : Prop :=
  ∃ (srcBlk : BlockId) (blkB : MemoryBlock lang),
    w.blockMap src = some srcBlk ∧
    (∀ s : MemoryRegisters language profile, s.frame = fn →
      rv.metaView.blockAt { s with block := srcBlk } = some blkB) ∧
    TermRenames mem rv base fn w src rhoEnd blkB ending

/-- **The function-level `RenamingOf` relation.** Each source block maps to a lowered block
whose body satisfies `InstsRename` from the witness's entry `rho`. Its terminator satisfies
`JumpRenames` from the `rho` at the end of the body. The register view's `bodies` hold the
decoded lowered blocks by construction (`SpikeSSA.bodyAt_of_blocksOf`), so `SpikeRegView.Step`
runs exactly the lowered code. -/
structure RenamingOf (mem : Memory lang profile) (rv : SpikeRegView lang profile) (base : Nat)
    (fn : FnId) (mGraph : MemoryGraph lang)
    (sBlocks : AList BlockId (List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)) × List Origin))
    (w : RenamingWitness language.operands.Ty lang.literal) : Prop where
  entryMapped : w.blockMap mGraph.entry ≠ none
  blocksRename : ∀ mBlk ∈ mGraph.blocks.toList,
    ∃ sBlkId sBody sBoundary rhoEnd,
      w.blockMap mBlk.id = some sBlkId ∧
      AList.lookup sBlocks sBlkId = some (sBody, sBoundary) ∧
      InstsRename mem fn mBlk.id 0 (w.entryRho mBlk.id) mBlk.body sBody sBoundary rhoEnd ∧
      JumpRenames mem rv base fn w mBlk.id rhoEnd mBlk.ending

/-! ## Pruning a Copy root (gap 5)

`virtAgree` covers the linear roots and the Copy roots `rho` maps. So `rho` may drop an
initialized Copy root: the lowering then need not keep its value. A linear root cannot be dropped,
because `linearOwned` names it as the owner of its register. -/

/-- **Dropping a Copy root from `rho` keeps `StateRel`.** -/
theorem StateRel.prune {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q') {x : PlaceId} {ty : language.operands.Ty}
    (hTy : mem.rootType q.frame x = some ty) (hCopy : language.operands.isCopy ty = true) :
    StateRel mem rv base (updateRho rho x none) pending q q' :=
  have notX : ∀ {w tw}, mem.rootType q.frame w = some tw → language.operands.isCopy tw = false →
      w ≠ x := fun hw hl hEq => by
    subst hEq
    cases Option.some.inj (hTy.symm.trans hw)
    rw [hCopy] at hl; cases hl
  { hRel with
    virtAgree := fun z zTy hz hzT hzI hTrk => by
      by_cases hZX : z = x
      · subst hZX
        cases Option.some.inj (hTy.symm.trans hzT)
        exact absurd (by simp [updateRho]) (hTrk hCopy)
      · have hEq : updateRho rho x none z = rho z := by simp [updateRho, hZX]
        rw [hEq]
        exact hRel.virtAgree z zTy hz hzT hzI (hEq ▸ hTrk)
    pendingDisjointRho := fun e he z sr hz => by
      by_cases hZX : z = x
      · simp [updateRho, hZX] at hz
      · exact hRel.pendingDisjointRho e he z sr (by simpa [updateRho, hZX] using hz)
    linearOwned := fun w wTy h1 h2 h3 => by
      rcases hRel.linearOwned w wTy h1 h2 h3 with h | ⟨y, hy, hyT, hyI, hyR⟩
      · exact Or.inl h
      · exact Or.inr ⟨y, hy, hyT, hyI, by simp [updateRho, notX hyT h2, hyR]⟩
    linearRhoUnique := hRel.linearRhoUnique.update_copy hTy hCopy (fun _ _ h _ => h) }

end Clause

end Concrete.Memory.SSARenamingSpike
