import Concrete.Memory.SSARenamingOpProg
import Concrete.Memory.SSARenamingLifetimeProg
import Concrete.Memory.SSARenamingBindAssignProg
import Concrete.Memory.SSARenamingEdgeWitness

/-!
# An inhabited `ProgramRenaming` (IR1 spike, unsealed; task 4b, reusable for C6)

One function, one block, no parameters:

```
B0: begin m; m := seven(); end m; ret
```

`m` (root `0`) is a one-byte materialized `u8` local, and `seven` is a nullary operation of the
witness language `pLanguage` answering `7`. The lowered program keeps the three instructions as
located ops (a materialized root's lifetime and its `.place` destination are kept).

- `pP`: the `ProgramRenaming` (header, compatibility, `RenamingOf`, inventory, entry clause), all
  by computation;
- `pInitial`: the register view's entry state is initial, so `initial_progRel` relates it to
  itself (`pProgRel0`);
- `pBegin`: `begin_prog_target_step_safe` applied at that concrete `ProgRel` state, with every
  premise discharged (`StateWF`/`ResidentHandles` from the initial state, safety from a concrete
  `Begins` at address `16`).

Not yet here (next steps): a concrete target step from the entry, the `ProgRel` state after the
begin that the lift returns, and the `.op` (`op_prog_target_step_safe`, `op_trap_agree`) and
`endLifetime` lifts applied there; a virtual `.bind`/`.assign` for the stutter branch.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace ProgWitness
open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface
open EdgeWitness (u8)

/-- The witness language: Slice 0 with one nullary operation `seven : u8` answering `7`. -/
abbrev pLanguage : CoreLanguage :=
  { sliceLanguage slice0 with
    operation := fun _ op inputs output values _ addresses before result effects after =>
      op = .named ⟨"seven"⟩ ∧ inputs = [] ∧ output = witnessU8Ty ∧ values = [] ∧
        addresses = [] ∧ result = .scalar (.int .u8 7) ∧ effects = [] ∧ after = before
    preservesResidentHandles := by
      intro _ _ _ _ _ _ _ before _ _ after h hwf
      obtain ⟨_, _, _, _, _, _, _, rfl⟩ := h
      exact ⟨hwf, Nat.le_refl _, fun _ _ hb hl => ⟨_, hb, hl, rfl, rfl, rfl, rfl⟩⟩ }

theorem pLanguage_preservesOwnIdsBounded : PreservesOwnIdsBounded pLanguage := by
  intro _ _ _ _ _ _ _ before _ _ after h hB
  obtain ⟨_, _, _, _, _, _, _, rfl⟩ := h
  exact hB

variable (o : Origin)

/-- The source body: `begin m; m := seven(); end m`. -/
def pBody : List (LocatedOp (MemoryInst witnessLowering)) :=
  [⟨o, .beginLifetime ⟨0⟩⟩,
   ⟨o, .op (ty := u8) ⟨⟨⟨0⟩, []⟩, .materialized⟩ (opcode := .named ⟨"seven"⟩) () .nil [] []⟩,
   ⟨o, .endLifetime ⟨0⟩⟩]

/-- The source program. -/
def pMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], none⟩)]
  functions := [(witnessFn, [(⟨0⟩, u8)], ⟨⟨0⟩, #[⟨⟨0⟩, [], pBody o, .ret none, []⟩]⟩)]
  layouts := [(witnessFn, [(⟨0⟩, ⟨1, 1, .nil⟩)])]
  storage := [(witnessFn, [(⟨0⟩, .materialized)])]
  mutableLocals := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

/-- The lowered body: the same three instructions, located. -/
def pSBody : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
  [.located o (.beginLifetime ⟨0⟩),
   .located o (.op (ty := u8) (.place ⟨⟨0⟩, []⟩) (opcode := .named ⟨"seven"⟩) () .nil),
   .located o (.endLifetime ⟨0⟩)]

/-- The lowered program (base `1`: one materialized local). -/
def pSSA : SpikeSSA witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], none⟩)]
  functions := [(witnessFn, [(⟨0⟩, u8)], ⟨⟨0⟩, #[⟨⟨0⟩, [], pSBody o, .ret none, []⟩]⟩)]
  layouts := [(witnessFn, [(⟨0⟩, ⟨1, 1, .nil⟩)])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

theorem pFormed : SpikeSSA.Formed (language := pLanguage) (pSSA o) :=
  SpikeSSA.Formed.of_decide (language := pLanguage) (pSSA o) rfl

abbrev pRV : SpikeRegView witnessLowering witnessProfile := (pSSA o).regView (language := pLanguage)

theorem pBase : (pSSA o).baseOf (language := pLanguage) witnessFn = 1 := rfl

/-- `m` (root `0`) is the only materialized root. -/
theorem pClass {p : PlaceId} (h : (pMem o).classAt (language := pLanguage) witnessFn p = some .materialized) :
    p = ⟨0⟩ := by
  refine Classical.byContradiction fun hp => ?_
  simp [Memory.classAt, pMem, AList.lookup] at h
  exact hp h.symm

theorem pGraphAt {fn : FnId} (h : ((pMem o).graphAt (language := pLanguage) fn).isSome) : fn = witnessFn := by
  refine Classical.byContradiction fun hf => ?_
  simp [Memory.graphAt, pMem, AList.lookup, Ne.symm hf] at h

/-- The renaming witness: every block maps to itself, under the empty map. -/
def pW : RenamingWitness EarlyTy witnessLowering.literal := ⟨some, fun _ _ => none⟩

theorem pCompat : FrameCompat (language := pLanguage) (pMem o) (pSSA o) witnessFn 1 where
  baseEq := rfl
  matRootType := fun p hp => by cases pClass o hp; rfl
  matClass := fun p hp => by cases pClass o hp; rfl
  matLayout := fun p hp => by cases pClass o hp; rfl
  matMutable := fun p hp => by cases pClass o hp; rfl

theorem pGraph : (pMem o).graphAt (language := pLanguage) witnessFn =
    some ⟨⟨0⟩, #[⟨⟨0⟩, [], pBody o, .ret none, []⟩]⟩ := rfl

/-- The source block's body renames to the lowered body under the empty map. -/
theorem pInsts :
    InstsRename (language := pLanguage) (pMem o) witnessFn ⟨0⟩ 0 (fun _ => none) (pBody o) (pSBody o) []
      (fun _ => none) :=
  .cons (.beginMaterialized rfl) (fun _ _ _ h => nomatch h)
    (.cons (.op (mAddrs := []) .nil (.materialized _)) (fun _ _ _ h => nomatch h)
      (.cons (.endMaterialized rfl) (fun _ _ _ h => nomatch h) .nil))

/-- The lowered block's metadata (empty body: `bodies` is the only body carrier). -/
def pBlkB : MemoryBlock witnessLowering :=
  ((pRV o).metaView.functions.head?.map fun f => f.2.2.blocks[0]?).join.getD ⟨⟨0⟩, [], [], .invalid, []⟩

theorem pJump :
    JumpRenames (language := pLanguage) (pMem o) (pRV o) 1 witnessFn pW ⟨0⟩ (fun _ => none) (.ret none) :=
  ⟨⟨0⟩, pBlkB o, rfl, fun s hs => by
    rw [blockAt_eq_blockOf]; simp only [hs]; with_unfolding_all rfl, by with_unfolding_all rfl⟩

theorem pRenamingOf {g : MemoryGraph witnessLowering}
    (hg : (pMem o).graphAt (language := pLanguage) witnessFn = some g) :
    RenamingOf (language := pLanguage) (pMem o) (pRV o) 1 witnessFn g ((pSSA o).blocksOf witnessFn) pW := by
  rw [pGraph] at hg; cases hg
  refine ⟨by simp [pW], ?_⟩
  intro mBlk hm
  simp only [List.mem_cons, List.not_mem_nil, or_false] at hm
  subst hm
  exact ⟨⟨0⟩, pSBody o, [], fun _ => none, rfl, by with_unfolding_all rfl, pInsts o, pJump o⟩

theorem pEntries {g : MemoryGraph witnessLowering}
    (hg : (pMem o).graphAt (language := pLanguage) witnessFn = some g) :
    EntryRenames (language := pLanguage) (pMem o) (pRV o) 1 witnessFn pW := by
  rw [pGraph] at hg; cases hg
  unfold EntryRenames
  exact ⟨⟨⟨0⟩, #[⟨⟨0⟩, [], pBody o, .ret none, []⟩]⟩,
    ((pRV o).metaView.graphAt witnessFn).getD ⟨⟨0⟩, #[]⟩, ⟨⟨0⟩, [], pBody o, .ret none, []⟩,
    pBlkB o, [], rfl, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl,
    by with_unfolding_all rfl, rfl, by with_unfolding_all rfl, List.nodup_nil, List.nodup_nil,
    by simp, rfl, rfl⟩

/-- **The `ProgramRenaming` of the witness.** -/
def pP : ProgramRenaming (language := pLanguage) (pMem o) (pSSA o) where
  witnessOf := fun _ => pW
  header := ⟨rfl, rfl, rfl, rfl⟩
  compat := fun fn h => by cases pGraphAt o h; exact pCompat o
  renamingOf := fun fn g hg => by
    cases pGraphAt o (by rw [hg]; rfl); exact pRenamingOf o hg
  defined := fun fn => by
    by_cases hf : fn = witnessFn
    · subst hf; rfl
    · simp [Memory.graphAt, pMem, pSSA, AList.lookup, Ne.symm hf]
  entries := fun fn g hg => by
    cases pGraphAt o (by rw [hg]; rfl); exact pEntries o hg

/-! ## The entry state, related by `ProgRel` -/

/-- The register view's hosted entry state (frame `witnessFn`, block `0`, PC `0`, empty heap). -/
abbrev pQ0 : MemoryRegisters pLanguage witnessProfile := (pRV o).entryState

theorem pInitial : (pRV o).Initial (pQ0 o) :=
  ⟨⟨rfl, rfl, ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩,
    ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩, by with_unfolding_all rfl,
    rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, _, by with_unfolding_all rfl⟩

/-- **`ProgRel` is inhabited**: the entry state relates to itself (`initial_progRel`). -/
theorem pProgRel0 :
    (pMem o).Initial (language := pLanguage) (pQ0 o) ∧
      ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) (fun _ => none) [] [] [] (pQ0 o) (pQ0 o) := by
  obtain ⟨g, -, hI, hPR⟩ := initial_progRel (pP o) (pInitial o)
  exact ⟨hI, hPR⟩

theorem pLayoutsWF : (pMem o).LayoutsWF := by
  intro t ht sl hs
  simp only [pMem, List.mem_cons, List.mem_nil_iff, or_false] at ht
  subst ht
  simp only [List.mem_cons, List.mem_nil_iff, or_false] at hs
  subst hs; with_unfolding_all decide

/-- The entry state with `m` placed at address `16`. -/
def pStarted : MemoryRegisters pLanguage witnessProfile :=
  { pQ0 o with
    live := [⟨0⟩]
    bytes := ⟨[(⟨0⟩, Mem.candidate ⟨0⟩ 16 1 1)], 1⟩
    materialized := [(⟨0⟩, ⟨⟨⟨0⟩, 16, some ⟨0⟩⟩, 1, 1⟩)] }

theorem pBegins : (pMem o).Begins (language := pLanguage) (pQ0 o) ⟨0⟩ (pStarted o) := by
  refine ⟨List.not_mem_nil, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩,
    by with_unfolding_all rfl, Or.inr ⟨by decide, ⟨0⟩, 16, ⟨0⟩, _,
      by with_unfolding_all rfl, rfl⟩⟩⟩

/-- The source is safe at the entry: the begin steps. -/
theorem pSafe0 : ∃ n, (pMem o).Step (language := pLanguage) (pQ0 o) n := by
  refine ⟨(pStarted o).advance, ?_⟩
  unfold Memory.Step
  simp only [show (pQ0 o).resourceExhausted = false from rfl,
    show (pStarted o).advance.resourceExhausted = false from rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨⟨⟨0⟩, [], pBody o, .ret none, []⟩, by with_unfolding_all rfl, ?_⟩
  rw [show (pQ0 o).instruction = 0 by with_unfolding_all rfl]
  exact ⟨_, pBegins o, rfl⟩

/-- **The `beginLifetime` lift at a concrete `ProgRel` state**: every premise of
`begin_prog_target_step_safe` is discharged at the entry. -/
theorem pBegin :
    ∃ (k : Nat) (q'L : MemoryRegisters pLanguage witnessProfile),
      SpikeRegView.ForcedRun (language := pLanguage) (pRV o) (fun s => s.frame = (pQ0 o).frame ∧ s.block = (pQ0 o).block) k (pQ0 o) q'L ∧
      ((∃ n rho', Memory.StepWith (language := pLanguage) (pMem o) ⟨[], none⟩ (pQ0 o) n ∧
          remainingInstructions (pMem o) n < remainingInstructions (pMem o) (pQ0 o) ∧
          ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho' [] [] [] n q'L) ∨
        ∀ (ch : StepChoice pLanguage) qT, SpikeRegView.StepWith (language := pLanguage) (pRV o) ch q'L qT →
          ∃ n rho', Memory.StepWith (language := pLanguage) (pMem o) ch (pQ0 o) n ∧
            ((qT.resourceExhausted = false ∧ ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho' [] [] [] n qT) ∨
              ExhaustedRel n qT)) :=
  have hI := (pProgRel0 o).1
  have hI' := (pInitial o).1
  begin_prog_target_step_safe (pP o) (pFormed o) (pProgRel0 o).2 (mBlk := ⟨⟨0⟩, [], pBody o, .ret none, []⟩)
    (by with_unfolding_all rfl) (orig := o) (x := ⟨0⟩) (by with_unfolding_all rfl)
    (Memory.StateWF.initial hI) (Memory.StateWF.initial hI') (pLayoutsWF o)
    (ResidentHandles.initial ⟨rfl, rfl, rfl⟩) (ResidentHandles.initial ⟨rfl, rfl, rfl⟩) (pSafe0 o)


end ProgWitness
end Concrete.Memory.SSARenamingSpike
