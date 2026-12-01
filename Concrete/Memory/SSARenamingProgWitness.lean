import Concrete.Memory.SSARenamingOpProg
import Concrete.Memory.SSARenamingLifetimeProg
import Concrete.Memory.SSARenamingBindAssignProg
import Concrete.Memory.SSARenamingEdgeWitness

/-!
# An inhabited `ProgramRenaming` (IR1 spike, unsealed; task 4b, reusable for C6)

One function, one block, no parameters:

```
B0: begin m; m := seven(); begin x; bind x := copy m; end x; end m; ret
```

`m` (root `0`) is a one-byte materialized `u8` local, `x` (root `1`) a virtual one, and `seven` is
a nullary operation of the witness language `pLanguage` answering `7`. The lowered program keeps
`m`'s lifetime and the op as located ops, erases `x`'s lifetime, and lowers the bind to one
synthetic load of `m` into register `0` (`x` renames to it).

- `pP`: the `ProgramRenaming` (header, compatibility, `RenamingOf`, inventory, entry clause), all
  by computation;
- `pInitial`, `pProgRel0`: the register view's entry state is initial and related to itself;
- the chain (`pRelF`, `pChain`): the target fixes every step's choice and the source's successor
  is pinned by per-choice determinism (`LiftStep.matched_land`, `LiftStep.stutter_land`), with the
  invariants from the step lemmas. Matched: begin m (`pBegin`, at the placement `pC0`), the op
  (`pOp`, at the answer `pC1`; its trap agrees, `pTrap`), end m (`pEndM`). Stutters: begin x
  (`pBeginX`), the bind after the target's one forced load (`pBind`, `pLoadRun`), end x (`pEndX`).
  The states at the block's `.ret none` are related by `ProgRel`.

At the block's top-level `.ret none` neither side steps nor observes (`pRet`, the sealed
semantics observes a top-level return only with a value), and the explicit related state holds
there (`pSimF`). The observed `ret (some _)` variant is `SSARenamingRetWitness`. Not yet here: a
call (C6).
-/

namespace Concrete.Memory.SSARenamingSpike
namespace ProgWitness
open Concrete.Interfaces
open Concrete.Contracts (Steps)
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

/-- The source body: `begin m; m := seven(); begin x; bind x := copy m; end x; end m`. -/
def pBody : List (LocatedOp (MemoryInst witnessLowering)) :=
  [⟨o, .beginLifetime ⟨0⟩⟩,
   ⟨o, .op (ty := u8) ⟨⟨⟨0⟩, []⟩, .materialized⟩ (opcode := .named ⟨"seven"⟩) () .nil [] []⟩,
   ⟨o, .beginLifetime ⟨1⟩⟩,
   ⟨o, .bind (ty := u8) ⟨⟨⟨1⟩, []⟩, .virtual⟩ (.copy ⟨⟨⟨0⟩, []⟩, .materialized⟩)⟩,
   ⟨o, .endLifetime ⟨1⟩⟩,
   ⟨o, .endLifetime ⟨0⟩⟩]

/-- The source program. -/
def pMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], none⟩)]
  functions := [(witnessFn, [(⟨0⟩, u8), (⟨1⟩, u8)], ⟨⟨0⟩, #[⟨⟨0⟩, [], pBody o, .ret none, []⟩]⟩)]
  layouts := [(witnessFn, [(⟨0⟩, ⟨1, 1, .nil⟩)])]
  storage := [(witnessFn, [(⟨0⟩, .materialized), (⟨1⟩, .virtual)])]
  mutableLocals := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

/-- The lowered body: `m`'s lifetime and the op stay located; `x`'s lifetime is erased; the bind
is the synthetic load of `m` into register `0` (`x` renames to it). -/
def pSBody : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
  [.located o (.beginLifetime ⟨0⟩),
   .located o (.op (ty := u8) (.place ⟨⟨0⟩, []⟩) (opcode := .named ⟨"seven"⟩) () .nil),
   .synthetic (.instOperand witnessFn ⟨0⟩ 3 0) (.load (ty := u8) .copy ⟨0⟩ ⟨⟨0⟩, []⟩),
   .located o (.endLifetime ⟨0⟩)]

/-- The lowered program (base `1`: one materialized local). -/
def pSSA : SpikeSSA witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], none⟩)]
  functions := [(witnessFn, [(⟨0⟩, u8)], ⟨⟨0⟩, #[⟨⟨0⟩, [], pSBody o, .ret none, [o, o, o]⟩]⟩)]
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

/-- The map after the body: `x` was renamed to register `0` by the bind, then dropped by its end. -/
def pRhoEnd : Rho EarlyTy witnessLowering.literal :=
  updateRho (updateRho (fun _ => none) ⟨1⟩ (some ⟨u8, .value ⟨0⟩⟩)) ⟨1⟩ none

/-- The source block's body renames to the lowered body, from the empty map: the bind's load of
`m` is fresh against the map at its start (`LoadsFresh`). -/
theorem pInsts :
    InstsRename (language := pLanguage) (pMem o) witnessFn ⟨0⟩ 0 (fun _ => none) (pBody o) (pSBody o)
      [o, o, o] pRhoEnd :=
  .cons (.beginMaterialized rfl) (.of_loadDests_nil rfl)
    (.cons (.op (mAddrs := []) .nil (.materialized _)) (.of_loadDests_nil rfl)
      (.cons (.beginVirtual rfl) (.of_loadDests_nil rfl)
        (.cons (.bindVirtual (.materializedLoad .copy ⟨⟨0⟩, []⟩ ⟨0⟩)) (fun _ _ _ h => nomatch h)
          (.cons (.endVirtual rfl) (.of_loadDests_nil rfl)
            (.cons (.endMaterialized rfl) (.of_loadDests_nil rfl) .nil)))))

/-- The lowered block's metadata (empty body: `bodies` is the only body carrier). -/
def pBlkB : MemoryBlock witnessLowering :=
  ((pRV o).metaView.functions.head?.map fun f => f.2.2.blocks[0]?).join.getD ⟨⟨0⟩, [], [], .invalid, []⟩

theorem pJump (rho : Rho EarlyTy witnessLowering.literal) :
    JumpRenames (language := pLanguage) (pMem o) (pRV o) 1 witnessFn pW ⟨0⟩ rho (.ret none) :=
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
  exact ⟨⟨0⟩, pSBody o, [o, o, o], pRhoEnd, rfl, by with_unfolding_all rfl, pInsts o, pJump o _⟩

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

/-- **The source plan at the entry**: a matched begin with no forced steps (`m` is materialized). -/
theorem pPlan0 : (pMem o).liftPlan (language := pLanguage) (pQ0 o) = some ⟨.matched, 0, 0⟩ := by
  with_unfolding_all rfl

/-- **The `beginLifetime` lift at a concrete `ProgRel` state**: every premise of
`begin_prog_target_step_safe` is discharged at the entry, and the plan is computed (`pPlan0`). -/
theorem pBegin : LiftStep (language := pLanguage) (pP o) [] (pQ0 o) (pQ0 o) ⟨.matched, 0, 0⟩ :=
  have hI := (pProgRel0 o).1
  have hI' := (pInitial o).1
  begin_prog_target_step_safe (pP o) (pFormed o) (pProgRel0 o).2 (mBlk := ⟨⟨0⟩, [], pBody o, .ret none, []⟩)
    (by with_unfolding_all rfl) (orig := o) (x := ⟨0⟩) (by with_unfolding_all rfl)
    (Memory.StateWF.initial hI) (Memory.StateWF.initial hI') (pLayoutsWF o)
    (ResidentHandles.initial ⟨rfl, rfl, rfl⟩) (ResidentHandles.initial ⟨rfl, rfl, rfl⟩) (pSafe0 o) (pPlan0 o)


/-! ## The chain: begin, op, end, up to the return

The target fixes each step's choice (the begin's placement, the op's answer, the empty choice of
the end), the source's successor at that choice is pinned by per-choice determinism
(`LiftStep.matched_land`), and the invariants at each state come from the step lemmas
(`Memory.StateWF.step`, `SpikeRegView.reachable`). -/

def pC0 : StepChoice pLanguage := ⟨[(⟨0⟩, 16)], none⟩

abbrev pN1 : MemoryRegisters pLanguage witnessProfile := (pStarted o).advance

theorem pBeginsAt : (pMem o).BeginsAt (language := pLanguage) (pQ0 o) ⟨0⟩ (some (⟨0⟩, 16)) (pStarted o) :=
  ⟨List.not_mem_nil, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩, by with_unfolding_all rfl,
    Or.inr ⟨by decide, ⟨0⟩, 16, ⟨0⟩, _, rfl, by with_unfolding_all rfl, rfl⟩⟩⟩

theorem pM1 : (pMem o).StepWith (language := pLanguage) pC0 (pQ0 o) (pN1 o) := by
  unfold Memory.StepWith
  simp only [show (pQ0 o).resourceExhausted = false from rfl,
    show (pN1 o).resourceExhausted = false from rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨⟨⟨0⟩, [], pBody o, .ret none, []⟩, by with_unfolding_all rfl, ?_⟩
  rw [show (pQ0 o).instruction = 0 by with_unfolding_all rfl]
  refine ⟨rfl, ?_⟩
  simp only [Bool.false_eq_true, ↓reduceIte]
  exact ⟨some (⟨0⟩, 16), _, rfl, pBeginsAt o, rfl⟩

theorem pT1 : (pRV o).StepWith (language := pLanguage) pC0 (pQ0 o) (pN1 o) := by
  unfold SpikeRegView.StepWith
  simp only [show (pQ0 o).resourceExhausted = false from rfl,
    show (pN1 o).resourceExhausted = false from rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨(pSBody o).map (decodeRegOp 1), pBlkB o, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show (pQ0 o).instruction = 0 by with_unfolding_all rfl]
  refine ⟨rfl, ?_⟩
  simp only [Bool.false_eq_true, ↓reduceIte]
  exact ⟨some (⟨0⟩, 16), _, rfl, ⟨List.not_mem_nil, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩,
    by with_unfolding_all rfl, Or.inr ⟨by decide, ⟨0⟩, 16, ⟨0⟩, _, rfl, by with_unfolding_all rfl, rfl⟩⟩⟩, rfl⟩

theorem pMatSized0 : (pMem o).MatSized (language := pLanguage) (pQ0 o) := fun _ h => nomatch h

theorem pRel1 : ∃ rho stk, ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho [] [] stk (pN1 o) (pN1 o) :=
  (pBegin o).matched_land (Q := (pSSA o).Forced) (Q' := (pSSA o).Forced) (pLayoutsWF o) (pMatSized0 o) (.refl _) (pT1 o) rfl (.refl _) (pM1 o)

/-- `seven`'s answer: the value `7`, no effects, the store unchanged. -/
def p7 : pLanguage.operands.Val := .scalar (.int .u8 7)

def pAfterOp : MemoryRegisters pLanguage witnessProfile :=
  Memory.applyOperation (Memory.prepareAddresses (pN1 o) []) false (Memory.operationStore (Memory.prepareAddresses (pN1 o) []) false)

def pC1 : StepChoice pLanguage :=
  ⟨[], some (p7, [], Memory.operationStore (Memory.prepareAddresses (pN1 o) []) false)⟩

def pStored : MemoryRegisters pLanguage witnessProfile :=
  ((pMem o).writeValue (language := pLanguage) (pAfterOp o) (⟨⟨⟨0⟩, []⟩, .materialized⟩ : MemoryPlace _ u8) p7).getD (pN1 o)

abbrev pN2 : MemoryRegisters pLanguage witnessProfile := { (pStored o).advance with effects := (pStored o).effects ++ [] }

/-- **The write of `7` into `m`'s byte** on a memory that agrees with the source on `m`: valid,
one byte of layout, the write lands in `pStored o`, and `m` loads `7` back there. The other
conjuncts of `Writes` read only the state and the target, so both sides share them. -/
theorem pWrites_of {memory : Memory witnessLowering witnessProfile}
    (valid : memory.validPlace (language := pLanguage) (pAfterOp o)
      (⟨⟨⟨0⟩, []⟩, .materialized⟩ : MemoryPlace _ u8) = true)
    (lay : memory.layoutAt (language := pLanguage) (pAfterOp o).frame ⟨0⟩ = some ⟨1, 1, .nil⟩)
    (write : memory.writeValue (language := pLanguage) (pAfterOp o)
      (⟨⟨⟨0⟩, []⟩, .materialized⟩ : MemoryPlace _ u8) p7 = some (pStored o))
    (load : memory.loadValue (language := pLanguage) (pStored o)
      (⟨⟨⟨0⟩, []⟩, .materialized⟩ : MemoryPlace _ u8) = some p7) :
    memory.Writes (language := pLanguage) (pAfterOp o) (⟨⟨⟨0⟩, []⟩, .materialized⟩ : MemoryPlace _ u8) p7
      (pStored o) := by
  refine ⟨⟨valid, fun _ => rfl⟩,
    fun _ => ⟨⟨1, 1, .nil⟩, lay, ⟨fun h => absurd h (by decide), fun h => nomatch (show false = true from h)⟩⟩,
    write, load, fun _ => Or.inr ?_⟩
  refine ⟨_, _, by with_unfolding_all rfl, by with_unfolding_all rfl,
    fun _ => ⟨_, _, List.mem_singleton_self _, by with_unfolding_all decide⟩, ?_⟩
  intro off bs hm
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (List.mem_singleton.mp hm)
  exact ⟨by with_unfolding_all decide, by with_unfolding_all decide, by with_unfolding_all rfl⟩

theorem pWrites2 : (pMem o).Writes (language := pLanguage) (pAfterOp o) (⟨⟨⟨0⟩, []⟩, .materialized⟩ : MemoryPlace _ u8) p7 (pStored o) :=
  pWrites_of o (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl)

theorem pWrites2' : (pRV o).metaView.Writes (language := pLanguage) (pAfterOp o) (⟨⟨⟨0⟩, []⟩, .materialized⟩ : MemoryPlace _ u8) p7 (pStored o) :=
  pWrites_of o (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl)

theorem pM2 : (pMem o).StepWith (language := pLanguage) (pC1 o) (pN1 o) (pN2 o) := by
  unfold Memory.StepWith
  simp only [show (pN1 o).resourceExhausted = false from rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨⟨⟨0⟩, [], pBody o, .ret none, []⟩, by with_unfolding_all rfl, ?_⟩
  rw [show (pN1 o).instruction = 1 by with_unfolding_all rfl]
  exact ⟨[], pN1 o, [], p7, [], _, pStored o, rfl, rfl, rfl, rfl,
    ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ⟨rfl, pWrites2 o⟩, rfl⟩

theorem pT2 : (pRV o).StepWith (language := pLanguage) (pC1 o) (pN1 o) (pN2 o) := by
  unfold SpikeRegView.StepWith
  simp only [show (pN1 o).resourceExhausted = false from rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨(pSBody o).map (decodeRegOp 1), pBlkB o, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show (pN1 o).instruction = 1 by with_unfolding_all rfl]
  exact ⟨[], pN1 o, [], p7, [], _, pStored o, rfl, rfl, rfl, rfl,
    ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl,
    .cons (pl := none) (by with_unfolding_all exact ⟨rfl, rfl⟩) (pWrites2' o) (.nil _), rfl⟩

theorem pPP : (pMem o).PromotionPlacesWF pLanguage :=
  (Memory.checkPromotionPlaces_iff pLanguage (pMem o)).mp (by with_unfolding_all rfl)

/-- The source's invariant at a state its runs reach (`Memory.StateWF.step`). -/
theorem pWF_step {q n : MemoryRegisters pLanguage witnessProfile} {ch : StepChoice pLanguage}
    (h : (pMem o).StateWF (language := pLanguage) q) (hM : (pMem o).StepWith (language := pLanguage) ch q n) : (pMem o).StateWF (language := pLanguage) n :=
  h.step pLanguage_preservesOwnIdsBounded (Memory.VirtualPlacesWhole.of_promotionPlacesWF (pPP o))
    (Memory.step_iff_stepWith.mpr ⟨ch, hM⟩)

/-- The target's invariants at a state its runs reach from the entry (`SpikeRegView.reachable`). -/
theorem pReach {n : MemoryRegisters pLanguage witnessProfile} (hS : Steps ((pRV o).Step (language := pLanguage)) (pQ0 o) n) :
    (pRV o).metaView.StateWF (language := pLanguage) n ∧ Memory.StateCore n ∧ ResidentHandles (language := pLanguage) (pRV o).metaView n :=
  SpikeRegView.reachable pLanguage_preservesOwnIdsBounded ((pSSA o).regView_virtualPlacesWhole (language := pLanguage)) (pInitial o) hS

theorem pWF1 : (pMem o).StateWF (language := pLanguage) (pN1 o) := pWF_step o (Memory.StateWF.initial (pProgRel0 o).1) (pM1 o)

theorem pSteps1 : Steps ((pRV o).Step (language := pLanguage)) (pQ0 o) (pN1 o) := .cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, pT1 o⟩) (.nil _)

/-- **The `.op` lift at the state after the begin** (plan by computation). -/
theorem pOp {rho stk} (hPR : ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho [] [] stk (pN1 o) (pN1 o)) :
    LiftStep (language := pLanguage) (pP o) stk (pN1 o) (pN1 o) ⟨.matched, 0, 0⟩ :=
  op_prog_target_step_safe (pP o) (pFormed o) pLanguage_preservesOwnIdsBounded hPR
    (mBlk := ⟨⟨0⟩, [], pBody o, .ret none, []⟩) (by with_unfolding_all rfl) (orig := o) (by with_unfolding_all rfl)
    (pPP o) (pWF1 o) (pReach o (pSteps1 o)).1 (pLayoutsWF o) (pReach o (pSteps1 o)).2.2
    (Memory.acts_of_step (Memory.step_iff_stepWith.mpr ⟨_, pM2 o⟩)) (by with_unfolding_all rfl)

/-- **The `.op`'s trap agrees** (`op_trap_agree`, no loads): the lowered op traps exactly when the
source op does, and neither does. -/
theorem pTrap {rho stk} (hPR : ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho [] [] stk (pN1 o) (pN1 o)) :
    (pRV o).metaView.instructionTrap (language := pLanguage) (pN1 o)
        (.op (ty := u8) (decodeDest 1 (.place ⟨⟨0⟩, []⟩)) (opcode := .named ⟨"seven"⟩) () .nil [] []) =
      (pMem o).instructionTrap (language := pLanguage) (pN1 o)
        (.op (ty := u8) ⟨⟨⟨0⟩, []⟩, .materialized⟩ (opcode := .named ⟨"seven"⟩) () .nil [] []) ∧
    (pMem o).instructionTrap (language := pLanguage) (pN1 o)
        (.op (ty := u8) ⟨⟨⟨0⟩, []⟩, .materialized⟩ (opcode := .named ⟨"seven"⟩) () .nil [] []) = none :=
  ⟨op_trap_agree (pFormed o) ((pP o).frameCompat (pGraph o)) hPR.1.1 (pWF1 o) (pReach o (pSteps1 o)).1
    (rho1 := rho) (loads := []) trivial (.nil (siteOf := .instOperand witnessFn ⟨0⟩ 1)) rfl .nil _ _ () [] [] [],
   by with_unfolding_all rfl⟩

theorem pRel2 : ∃ rho stk, ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho [] [] stk (pN2 o) (pN2 o) := by
  obtain ⟨rho, stk, hPR⟩ := pRel1 o
  exact (pOp o hPR).matched_land (Q := (pSSA o).Forced) (Q' := (pSSA o).Forced) (pLayoutsWF o)
    (pWF1 o).matSized (.refl _) (pT2 o) rfl (.refl _) (pM2 o)

/-- The `Ends` rule's dead state: `x` leaves every frame table (spelled out from the rule). -/
def pDead (s : MemoryRegisters pLanguage witnessProfile) (x : PlaceId) : MemoryRegisters pLanguage witnessProfile :=
  { s with
    ownership := match AList.lookup s.addressIds x with
      | none => s.ownership
      | some id => Own.erasePlaces s.ownership [id]
    live := s.live.erase x
    initialized := s.initialized.erase x
    zeroValues := AList.erase s.zeroValues x
    virtualValues := AList.erase s.virtualValues x
    materialized := AList.erase s.materialized x
    addressIds := AList.erase s.addressIds x
    movedFields := s.movedFields.filter (fun (owner, _) => owner != x) }

/-- The end of `m`: dead, and its block (id `0`) freed. -/
def pFreed (s : MemoryRegisters pLanguage witnessProfile) : MemoryRegisters pLanguage witnessProfile :=
  { pDead s ⟨0⟩ with bytes := (s.bytes.free ⟨0⟩).getD s.bytes }

/-- `x`'s register-free source write target and the register `0` it renames to (place `1 + 0`). -/
abbrev pX0 : MemoryPlace EarlyTy u8 := ⟨⟨⟨1⟩, []⟩, .virtual⟩

/-- Source, after `begin x` (virtual: only `live` changes). -/
abbrev pB : MemoryRegisters pLanguage witnessProfile :=
  MemoryRegisters.advance { pN2 o with live := ⟨1⟩ :: (pN2 o).live }

/-- Source, after `bind x := copy m`: `x` is initialized with virtual value `7`. Stated as a
record, not as the `writeValue` result, so the later steps never re-evaluate the write
(`pWritesX` ties the two). -/
def pXs : MemoryRegisters pLanguage witnessProfile :=
  { pB o with initialized := ⟨1⟩ :: (pB o).initialized, virtualValues := [(⟨1⟩, p7)] }

/-- **`x`'s source write is `pXs`.** -/
theorem pWritesX : (pMem o).writeValue (language := pLanguage) (pB o) pX0 p7 = some (pXs o) := by
  with_unfolding_all rfl

abbrev pX : MemoryRegisters pLanguage witnessProfile := (pXs o).advance

/-- Source, after `end x`. -/
abbrev pE : MemoryRegisters pLanguage witnessProfile := (pDead (pX o) ⟨1⟩).advance

/-- Source, at the return: after `end m`. -/
abbrev pF : MemoryRegisters pLanguage witnessProfile := (pFreed (pE o)).advance

/-- Target, after the bind's synthetic load of `m` into register `0` (place `1`). -/
def pLs : MemoryRegisters pLanguage witnessProfile :=
  { pN2 o with
    live := ⟨1⟩ :: (pN2 o).live
    initialized := ⟨1⟩ :: (pN2 o).initialized
    virtualValues := [(⟨1⟩, p7)] }

/-- **The register write of the load is `pLs`** (as `pWritesX`). -/
theorem pWritesL :
    (pRV o).metaView.writeValue (language := pLanguage) { pN2 o with live := ⟨1⟩ :: (pN2 o).live } pX0 p7 =
      some (pLs o) := by
  with_unfolding_all rfl

abbrev pL : MemoryRegisters pLanguage witnessProfile := (pLs o).advance

/-- Target, at the return: after `end m`. -/
abbrev pF' : MemoryRegisters pLanguage witnessProfile := (pFreed (pL o)).advance

abbrev pC2 : StepChoice pLanguage := ⟨[], none⟩

theorem pMB : (pMem o).StepWith (language := pLanguage) pC2 (pN2 o) (pB o) := by
  unfold Memory.StepWith
  simp only [show (pB o).resourceExhausted = false by with_unfolding_all rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨⟨⟨0⟩, [], pBody o, .ret none, []⟩, by with_unfolding_all rfl, ?_⟩
  rw [show (pN2 o).instruction = 2 by with_unfolding_all rfl]
  refine ⟨rfl, ?_⟩
  simp only [Bool.false_eq_true, ↓reduceIte]
  exact ⟨none, _, rfl, ⟨show (⟨1⟩ : PlaceId) ∉ [⟨0⟩] by decide, Or.inl ⟨by with_unfolding_all rfl, rfl, rfl⟩⟩, rfl⟩

theorem pMX : (pMem o).StepWith (language := pLanguage) pC2 (pB o) (pX o) := by
  unfold Memory.StepWith
  simp only [show (pX o).resourceExhausted = false by with_unfolding_all rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨⟨⟨0⟩, [], pBody o, .ret none, []⟩, by with_unfolding_all rfl, ?_⟩
  rw [show (pB o).instruction = 3 by with_unfolding_all rfl]
  exact ⟨rfl, p7, pB o, pXs o, by with_unfolding_all rfl,
    ⟨rfl, ⟨⟨by with_unfolding_all rfl, fun _ => by with_unfolding_all rfl⟩, ⟨(fun h => nomatch h),
      by with_unfolding_all rfl, ⟨by with_unfolding_all rfl, fun h => nomatch h⟩⟩⟩⟩, rfl⟩

theorem pME : (pMem o).StepWith (language := pLanguage) pC2 (pX o) (pE o) := by
  unfold Memory.StepWith
  simp only [show (pE o).resourceExhausted = false by with_unfolding_all rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨⟨⟨0⟩, [], pBody o, .ret none, []⟩, by with_unfolding_all rfl, ?_⟩
  rw [show (pX o).instruction = 4 by with_unfolding_all rfl]
  exact ⟨rfl, rfl, _, ⟨⟨show (⟨1⟩ : PlaceId) ∈ [⟨1⟩, ⟨0⟩] by decide, by with_unfolding_all rfl⟩,
    Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩, rfl⟩

theorem pMF : (pMem o).StepWith (language := pLanguage) pC2 (pE o) (pF o) := by
  unfold Memory.StepWith
  simp only [show (pF o).resourceExhausted = false by with_unfolding_all rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨⟨⟨0⟩, [], pBody o, .ret none, []⟩, by with_unfolding_all rfl, ?_⟩
  rw [show (pE o).instruction = 5 by with_unfolding_all rfl]
  exact ⟨rfl, rfl, _, Memory.ends_freed (show (⟨0⟩ : PlaceId) ∈ [⟨0⟩] by decide) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl) rfl, rfl⟩

theorem pTL : (pRV o).StepWith (language := pLanguage) pC2 (pN2 o) (pL o) := by
  unfold SpikeRegView.StepWith
  simp only [show (pL o).resourceExhausted = false by with_unfolding_all rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨(pSBody o).map (decodeRegOp 1), pBlkB o, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show (pN2 o).instruction = 2 by with_unfolding_all rfl]
  exact ⟨rfl, p7, pN2 o, pLs o, by with_unfolding_all rfl,
    .cons (pl := none) ⟨show (⟨1⟩ : PlaceId) ∉ [⟨0⟩] by decide, Or.inl ⟨by with_unfolding_all rfl, rfl, rfl⟩⟩
      ⟨⟨by with_unfolding_all rfl, fun _ => by with_unfolding_all rfl⟩, ⟨(fun h => nomatch h),
        by with_unfolding_all rfl, ⟨by with_unfolding_all rfl, fun h => nomatch h⟩⟩⟩ (.nil _), rfl⟩

theorem pTF : (pRV o).StepWith (language := pLanguage) pC2 (pL o) (pF' o) := by
  unfold SpikeRegView.StepWith
  simp only [show (pF' o).resourceExhausted = false by with_unfolding_all rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨(pSBody o).map (decodeRegOp 1), pBlkB o, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show (pL o).instruction = 3 by with_unfolding_all rfl]
  exact ⟨rfl, rfl, _, Memory.ends_freed (show (⟨0⟩ : PlaceId) ∈ [⟨1⟩, ⟨0⟩] by decide)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl) rfl,
    rfl⟩

/-! ### The invariants along the run, from the step lemmas -/

theorem pWF2 : (pMem o).StateWF (language := pLanguage) (pN2 o) := pWF_step o (pWF1 o) (pM2 o)

theorem pSteps2 : Steps ((pRV o).Step (language := pLanguage)) (pQ0 o) (pN2 o) :=
  .cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, pT1 o⟩) (.cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, pT2 o⟩) (.nil _))

theorem pWFB : (pMem o).StateWF (language := pLanguage) (pB o) := pWF_step o (pWF2 o) (pMB o)
theorem pWFX : (pMem o).StateWF (language := pLanguage) (pX o) := pWF_step o (pWFB o) (pMX o)
theorem pWFE : (pMem o).StateWF (language := pLanguage) (pE o) := pWF_step o (pWFX o) (pME o)

/-- The source's heap layer at `pN2`, from the initial state through its two steps
(`ResidentHandles.reachableStep`). -/
theorem pRC2 : Memory.StateCore (pN2 o) ∧ ResidentHandles (language := pLanguage) (pMem o) (pN2 o) :=
  have h0 : Memory.StateCore (pQ0 o) ∧ ResidentHandles (language := pLanguage) (pMem o) (pQ0 o) :=
    ⟨(Memory.StateWF.initial (pProgRel0 o).1).core, ResidentHandles.initial ⟨rfl, rfl, rfl⟩⟩
  ResidentHandles.reachableStep (ResidentHandles.reachableStep h0
    (Memory.step_iff_stepWith.mpr ⟨_, pM1 o⟩)) (Memory.step_iff_stepWith.mpr ⟨_, pM2 o⟩)

theorem pRes2 : ResidentHandles (language := pLanguage) (pMem o) (pN2 o) := (pRC2 o).2

theorem pStepsL : Steps ((pRV o).Step (language := pLanguage)) (pQ0 o) (pL o) :=
  .cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, pT1 o⟩) (.cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, pT2 o⟩)
    (.cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, pTL o⟩) (.nil _)))

/-! ### The lifts and their landings -/

/-- **`begin x` stutters**: `x` is virtual, the source begins it alone. -/
theorem pBeginX {rho stk} (hPR : ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho [] [] stk (pN2 o) (pN2 o)) :
    LiftStep (language := pLanguage) (pP o) stk (pN2 o) (pN2 o) ⟨.stutter, 0, 0⟩ :=
  begin_prog_target_step_safe (pP o) (pFormed o) hPR (mBlk := ⟨⟨0⟩, [], pBody o, .ret none, []⟩)
    (by with_unfolding_all rfl) (orig := o) (x := ⟨1⟩) (by with_unfolding_all rfl)
    (pWF2 o) (pReach o (pSteps2 o)).1 (pLayoutsWF o) (pRes2 o) (pReach o (pSteps2 o)).2.2
    ⟨_, Memory.step_iff_stepWith.mpr ⟨_, pMB o⟩⟩ (by with_unfolding_all rfl)

/-- **`bind x := copy m` stutters after one forced load**: the target loads `m` into register `0`
(the plan's `pre = 1`), the source binds `x` alone. -/
theorem pBind {rho stk} (hPR : ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho [] [] stk (pB o) (pN2 o)) :
    LiftStep (language := pLanguage) (pP o) stk (pB o) (pN2 o) ⟨.stutter, 1, 0⟩ :=
  bindAssign_prog_target_step_safe (pP o) (pFormed o) hPR (mBlk := ⟨⟨0⟩, [], pBody o, .ret none, []⟩)
    (by with_unfolding_all rfl) (Or.inl rfl) (orig := o) (by with_unfolding_all rfl) (pPP o)
    (pWFB o) (pReach o (pSteps2 o)).1 (pLayoutsWF o) (pReach o (pSteps2 o)).2.2
    ⟨_, Memory.step_iff_stepWith.mpr ⟨_, pMX o⟩⟩ (by with_unfolding_all rfl)

/-- **The bind's load is a one-step forced run** (`choiceFree_load`, `forcedAt_load`): the target's
only successor at `pN2` is `pL`. -/
theorem pLoadRun : (pRV o).ForcedRun (language := pLanguage) ((pSSA o).Forced (language := pLanguage)) 1 (pN2 o) (pL o) :=
  have hB : (pRV o).bodyAt (pN2 o).frame (pN2 o).block = some ((pSBody o).map (decodeRegOp 1)) := by
    with_unfolding_all rfl
  have hOp : ((pSBody o).map (decodeRegOp 1))[(pN2 o).instruction]? =
      some (.synthetic (.instOperand witnessFn ⟨0⟩ 3 0) (.load (ty := u8) .copy (BIR.register 1 ⟨0⟩)
        ⟨⟨⟨0⟩, []⟩, .materialized⟩)) := by with_unfolding_all rfl
  SpikeRegView.ChoiceFree.forcedRun (language := pLanguage)
    ((pSSA o).regView_layoutsWF (language := pLanguage) (pP o).header.layoutsEq (pLayoutsWF o))
    (SpikeRegView.choiceFree_load (language := pLanguage) hB hOp (by with_unfolding_all rfl))
    (SpikeRegView.forcedAt_load (language := pLanguage) hB hOp)
    (pReach o (pSteps2 o)).1 (pReach o (pSteps2 o)).2.2 (SpikeRegView.step_iff_stepWith.mpr ⟨_, pTL o⟩)

/-- **`end x` stutters** (virtual). -/
theorem pEndX {rho stk} (hPR : ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho [] [] stk (pX o) (pL o)) :
    LiftStep (language := pLanguage) (pP o) stk (pX o) (pL o) ⟨.stutter, 0, 0⟩ :=
  end_prog_target_step_safe (pP o) hPR (mBlk := ⟨⟨0⟩, [], pBody o, .ret none, []⟩) (by with_unfolding_all rfl)
    (orig := o) (x := ⟨1⟩) (by with_unfolding_all rfl) (pWFX o) (pReach o (pStepsL o)).1
    ⟨_, Memory.step_iff_stepWith.mpr ⟨_, pME o⟩⟩ (by with_unfolding_all rfl)

/-- **`end m` is matched** (materialized), from the target state after the load. -/
theorem pEndM {rho stk} (hPR : ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho [] [] stk (pE o) (pL o)) :
    LiftStep (language := pLanguage) (pP o) stk (pE o) (pL o) ⟨.matched, 0, 0⟩ :=
  end_prog_target_step_safe (pP o) hPR (mBlk := ⟨⟨0⟩, [], pBody o, .ret none, []⟩) (by with_unfolding_all rfl)
    (orig := o) (x := ⟨0⟩) (by with_unfolding_all rfl) (pWFE o) (pReach o (pStepsL o)).1
    ⟨_, Memory.step_iff_stepWith.mpr ⟨_, pMF o⟩⟩ (by with_unfolding_all rfl)

/-- **The chain lands at the return.** From the related entry, the lifts thread through the whole
body: two matched steps (begin, op), three source stutters (begin x, bind x after the target's one
forced load, end x), one matched step (end m). The source and target states at the block's
`.ret none` are related by `ProgRel`. -/
theorem pRelF : ∃ rho stk, ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho [] [] stk (pF o) (pF' o) := by
  obtain ⟨rho, stk, h2⟩ := pRel2 o
  obtain ⟨rhoB, hB⟩ := (pBeginX o h2).stutter_land (language := pLanguage) (Q := (pSSA o).Forced) (pLayoutsWF o) (pWF2 o).matSized
    (.refl _) (pMB o)
  obtain ⟨rhoX, hX⟩ := (pBind o hB).stutter_land (language := pLanguage) (pLayoutsWF o) (pWFB o).matSized (pLoadRun o) (pMX o)
  obtain ⟨rhoE, hE⟩ := (pEndX o hX).stutter_land (language := pLanguage) (Q := (pSSA o).Forced) (pLayoutsWF o) (pWFX o).matSized
    (.refl _) (pME o)
  exact (pEndM o hE).matched_land (Q := (pSSA o).Forced) (Q' := (pSSA o).Forced) (pLayoutsWF o)
    (pWFE o).matSized (.refl _) (pTF o) rfl (.refl _) (pMF o)

/-- **The witness chain, end to end.** The source starts initial, the register view runs from the
same entry state to `pF'` (seven steps: begin, op, the bind's load, end m; the source's three
stutters have no target step), and the two states at the block's `.ret none` are related. -/
theorem pChain :
    (pMem o).Initial (language := pLanguage) (pQ0 o) ∧
      Steps ((pRV o).Step (language := pLanguage)) (pQ0 o) (pF' o) ∧
      ∃ rho stk, ProgRel (language := pLanguage) (pMem o) (pSSA o) (pP o) rho [] [] stk (pF o) (pF' o) :=
  ⟨(pProgRel0 o).1, steps_append (pStepsL o) (.cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, pTF o⟩) (.nil _)), pRelF o⟩

/-! ### The return, and the explicit related state there -/

/-- **The top-level `.ret none` converse at the witness's return** (`ProgRel.ret_none_top`): neither
side steps and neither observes an outcome. -/
theorem pRet :
    (∀ n, ¬ (pMem o).Step (language := pLanguage) (pF o) n) ∧
      (pMem o).terminalObservation (language := pLanguage) (pF o) = none ∧
      (∀ n, ¬ (pRV o).Step (language := pLanguage) (pF' o) n) ∧
      (pRV o).terminalObservation (language := pLanguage) (pF' o) = none := by
  obtain ⟨rho, stk, h⟩ := pRelF o
  exact h.ret_none_top (srcM := ⟨⟨0⟩, [], pBody o, .ret none, []⟩) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl) (by with_unfolding_all rfl)

theorem pDB : (pMem o).DefinitelyBound (language := pLanguage) :=
  (Memory.checkDefinitelyBound_iff (language := pLanguage) (pMem o)).mp (by with_unfolding_all rfl)

/-- **The explicit related state at the return** (`SimState`): related by `ProgRel`, every
invariant on both sides from its own step lemma, and the source's certificate bound from
`CertBound.initial` and `CertBound.step` along the source's six steps. -/
theorem pSimF : SimState (language := pLanguage) (pP o) (pF o) (pF' o) :=
  have step := fun {q n : MemoryRegisters pLanguage witnessProfile} {ch : StepChoice pLanguage}
    (h : (pMem o).StepWith (language := pLanguage) ch q n) => Memory.step_iff_stepWith.mpr ⟨ch, h⟩
  have hRC := ResidentHandles.reachableStep (ResidentHandles.reachableStep (ResidentHandles.reachableStep
    (ResidentHandles.reachableStep (pRC2 o) (step (pMB o))) (step (pMX o))) (step (pME o))) (step (pMF o))
  have hCert := CertBound.step (pDB o) (CertBound.step (pDB o) (CertBound.step (pDB o) (CertBound.step (pDB o)
    (CertBound.step (pDB o) (CertBound.step (pDB o) (CertBound.initial (pDB o) (pProgRel0 o).1)
      (step (pM1 o))) (step (pM2 o))) (step (pMB o))) (step (pMX o))) (step (pME o))) (step (pMF o))
  have hT := pReach o (pChain o).2.1
  have ⟨_, _, hR⟩ := pRelF o
  ⟨.rel hR, pWF_step o (pWFE o) (pMF o), hRC.1, hRC.2, hT.1, hT.2.1, hT.2.2, hCert⟩

end ProgWitness
end Concrete.Memory.SSARenamingSpike
