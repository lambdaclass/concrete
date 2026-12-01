import Concrete.Memory.SSARenamingRetWitness
import Concrete.Memory.SSARenamingLiftAll
import Concrete.Memory.SSARenamingEdgeClause
import Concrete.Interfaces.Operation
import Concrete.SealedEquations.Interfaces.Contracts

/-!
# A two-function program renaming (IR1 spike, unsealed; C6)

`main` calls `f` and returns what `f` returns; `f` crosses an edge with a real load before it
returns a register value.

```
main:  B0: begin x; x := call f(); ret x                (x virtual)
f:     B0: begin m; m := seven(); begin y; y := seven(); jump B1(copy m)
       B1(z): ret z                                     (m materialized; y, z virtual)
```

The lowered program (`main`'s base `0`, `f`'s base `1`):

```
main:  B0: v0 := call f(); ret v0
f:     B0: begin m; m := seven(); v0 := seven(); jump S
       S = B2: v1 <- load copy m; jump C(v1)
       C = B3(v2): transfer [] []; jump T(v2)
       T = B1(v3): ret v3
```

- `y := seven()` renames the virtual root `y` to the register `v0` (`DestRenames.virtual`), so the
  map at the end of `f`'s `B0` is not empty, and the edge's load into `v1` is fresh against it
  (`LoadsFresh` on a nonempty map: `cLoadsFresh`). `y` is a Copy root the entry map of `B1`
  prunes.
- The call's destination `x` renames to `main`'s register `v0` (`OptDestRenames.some`).
- `cP`: the `ProgramRenaming` of the two functions.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace CallWitness
open Concrete.Interfaces
open Concrete.Contracts (Steps)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface
open EdgeWitness (u8)
open ProgWitness (pLanguage pLanguage_preservesOwnIdsBounded)

/-- A concrete origin (the kernel evaluates the source checkers on the program). -/
def co : Origin := ⟨⟨0⟩, ⟨⟨0⟩, 0, 2, 1, 1⟩, ⟨.function witnessFn, ⟨[]⟩⟩⟩

/-- The callee. -/
def fnF : FnId := ⟨⟨⟨⟨"spike"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"f"⟩], by decide⟩, ⟨"f"⟩⟩

theorem fnF_ne : fnF ≠ witnessFn := by decide

/-- `main`'s `x` (root `0`, virtual). -/
abbrev xP : MemoryPlace EarlyTy u8 := ⟨⟨⟨0⟩, []⟩, .virtual⟩
/-- `f`'s `m` (root `0`, materialized). -/
abbrev mP : MemoryPlace EarlyTy u8 := ⟨⟨⟨0⟩, []⟩, .materialized⟩
/-- `f`'s `y` (root `1`, virtual). -/
abbrev yP : MemoryPlace EarlyTy u8 := ⟨⟨⟨1⟩, []⟩, .virtual⟩
/-- `f`'s `z` (root `2`, virtual), `B1`'s parameter. -/
abbrev zP : MemoryPlace EarlyTy u8 := ⟨⟨⟨2⟩, []⟩, .virtual⟩

/-- `main`'s body: `begin x; x := call f()`. -/
def mBody : List (LocatedOp (MemoryInst witnessLowering)) :=
  [⟨co, .beginLifetime ⟨0⟩⟩, ⟨co, .call fnF (some ⟨u8, xP⟩) [] []⟩]

def mBlk : MemoryBlock witnessLowering := ⟨⟨0⟩, [], mBody, .ret (some ⟨u8, .copy xP⟩), []⟩

/-- `f`'s `B0` body: `begin m; m := seven(); begin y; y := seven()`. -/
def fBody : List (LocatedOp (MemoryInst witnessLowering)) :=
  [⟨co, .beginLifetime ⟨0⟩⟩,
   ⟨co, .op (ty := u8) mP (opcode := .named ⟨"seven"⟩) () .nil [] []⟩,
   ⟨co, .beginLifetime ⟨1⟩⟩,
   ⟨co, .op (ty := u8) yP (opcode := .named ⟨"seven"⟩) () .nil [] []⟩]

/-- The edge's source arguments: `copy m`. -/
def fArgs : Args (MemoryRead EarlyTy witnessLowering.literal) [u8] := .cons (.copy mP) .nil

def fB0 : MemoryBlock witnessLowering := ⟨⟨0⟩, [], fBody, .jump ⟨⟨1⟩, fArgs.memoryReads⟩, []⟩
def fB1 : MemoryBlock witnessLowering := ⟨⟨1⟩, [⟨u8, zP⟩], [], .ret (some ⟨u8, .copy zP⟩), []⟩

/-- The source program. -/
def cMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩), (fnF, ⟨[], some u8⟩)]
  functions := [(witnessFn, [(⟨0⟩, u8)], ⟨⟨0⟩, #[mBlk]⟩),
    (fnF, [(⟨0⟩, u8), (⟨1⟩, u8), (⟨2⟩, u8)], ⟨⟨0⟩, #[fB0, fB1]⟩)]
  layouts := [(witnessFn, []), (fnF, [(⟨0⟩, ⟨1, 1, .nil⟩)])]
  storage := [(witnessFn, [(⟨0⟩, .virtual)]),
    (fnF, [(⟨0⟩, .materialized), (⟨1⟩, .virtual), (⟨2⟩, .virtual)])]
  mutableLocals := [(witnessFn, []), (fnF, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

/-- The edge's load site and its one load `v1 <- load copy m`. -/
def fSite : Nat → CFGSite := fun i => .jumpArg fnF ⟨0⟩ ⟨1⟩ i
def fLoads : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
  [.synthetic (fSite 0) (.load .copy (⟨1⟩ : SSAValue EarlyTy u8) ⟨⟨0⟩, []⟩)]
def fSArgs : Args (SSARead EarlyTy witnessLowering.literal) [u8] := .cons (.value ⟨1⟩) .nil
def cSite : CFGSite := .jumpEdge fnF ⟨2⟩ ⟨3⟩

/-- `main`'s lowered body: the call into `v0`. -/
def mSBody : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
  [.located co (.call fnF (some ⟨u8, .reg ⟨0⟩⟩) [] [])]

/-- `f`'s lowered `B0` body: `begin m; m := seven(); v0 := seven()`. -/
def fSBody : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
  [.located co (.beginLifetime ⟨0⟩),
   .located co (.op (ty := u8) (.place ⟨⟨0⟩, []⟩) (opcode := .named ⟨"seven"⟩) () .nil),
   .located co (.op (ty := u8) (.reg ⟨0⟩) (opcode := .named ⟨"seven"⟩) () .nil)]

/-- The lowered program. -/
def cSSA : SpikeSSA witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩), (fnF, ⟨[], some u8⟩)]
  functions := [(witnessFn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], mSBody, .ret (some ⟨u8, .value ⟨0⟩⟩), [co]⟩]⟩),
    (fnF, [(⟨0⟩, u8)], ⟨⟨0⟩, #[⟨⟨0⟩, [], fSBody, .jump ⟨⟨2⟩, []⟩, [co]⟩,
      ⟨⟨1⟩, [⟨u8, ⟨3⟩⟩], [], .ret (some ⟨u8, .value ⟨3⟩⟩), []⟩,
      ⟨⟨2⟩, [], fLoads, .jump ⟨⟨3⟩, [⟨u8, .value ⟨1⟩⟩]⟩, []⟩,
      ⟨⟨3⟩, [⟨u8, ⟨2⟩⟩], [.synthetic cSite (.transfer [] [])], .jump ⟨⟨1⟩, [⟨u8, .value ⟨2⟩⟩]⟩, []⟩]⟩)]
  layouts := [(witnessFn, []), (fnF, [(⟨0⟩, ⟨1, 1, .nil⟩)])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

theorem cFormed : SpikeSSA.Formed (language := pLanguage) cSSA :=
  SpikeSSA.Formed.of_decide (language := pLanguage) cSSA (by decide)

abbrev cRV : SpikeRegView witnessLowering witnessProfile := cSSA.regView (language := pLanguage)

theorem cBaseM : cSSA.baseOf (language := pLanguage) witnessFn = 0 := by decide
theorem cBaseF : cSSA.baseOf (language := pLanguage) fnF = 1 := by decide

theorem cGraphAt {fn : FnId} (h : (cMem.graphAt (language := pLanguage) fn).isSome) :
    fn = witnessFn ∨ fn = fnF := by
  refine Classical.byContradiction fun hf => ?_
  simp only [not_or] at hf
  simp [Memory.graphAt, cMem, AList.lookup, Ne.symm hf.1, Ne.symm hf.2] at h

/-! ## The renaming witnesses -/

/-- `B1`'s entry map: `z` is its header register `v3`. -/
def fEntry1 : Rho EarlyTy witnessLowering.literal := fun p =>
  if p = ⟨2⟩ then some ⟨u8, .value ⟨3⟩⟩ else none

def mW : RenamingWitness EarlyTy witnessLowering.literal := ⟨some, fun _ _ => none⟩
def fW : RenamingWitness EarlyTy witnessLowering.literal :=
  ⟨some, fun b => if b = ⟨1⟩ then fEntry1 else fun _ => none⟩

def cW (fn : FnId) : RenamingWitness EarlyTy witnessLowering.literal := if fn = fnF then fW else mW

theorem cW_main : cW witnessFn = mW := by simp [cW, Ne.symm fnF_ne]
theorem cW_f : cW fnF = fW := by simp [cW]

/-- `main`'s map after its body: `x` renamed to `v0` by the call. -/
def mRhoEnd : Rho EarlyTy witnessLowering.literal := updateRho (fun _ => none) ⟨0⟩ (some ⟨u8, .value ⟨0⟩⟩)

/-- `f`'s map at the end of `B0`: `y` renamed to `v0` by the op (not empty). -/
def fRhoEnd : Rho EarlyTy witnessLowering.literal := updateRho (fun _ => none) ⟨1⟩ (some ⟨u8, .value ⟨0⟩⟩)

/-- The call renames its destination `x` to `main`'s register `v0`. -/
theorem mCall :
    InstRenames (language := pLanguage) cMem witnessFn ⟨0⟩ 1 (fun _ => none) ⟨co, .call fnF (some ⟨u8, xP⟩) [] []⟩
      [.located co (.call fnF (some ⟨u8, .reg ⟨0⟩⟩) [] [])] [] mRhoEnd :=
  InstRenames.call (loads := []) .nil (.some (.virtual ⟨0⟩ ⟨0⟩ (by intro _ _ _ h; cases h)))

theorem mInsts :
    InstsRename (language := pLanguage) cMem witnessFn ⟨0⟩ 0 (fun _ => none) mBody mSBody [co] mRhoEnd :=
  .cons (.beginVirtual rfl) (.of_loadDests_nil rfl)
    (.cons mCall (.of_loadDests_nil rfl) .nil)

theorem fInsts :
    InstsRename (language := pLanguage) cMem fnF ⟨0⟩ 0 (fun _ => none) fBody fSBody [co] fRhoEnd :=
  .cons (.beginMaterialized rfl) (.of_loadDests_nil rfl)
    (.cons (.op (mAddrs := []) .nil (.materialized _)) (.of_loadDests_nil rfl)
      (.cons (.beginVirtual rfl) (.of_loadDests_nil rfl)
        (.cons (.op (mAddrs := []) .nil (.virtual ⟨1⟩ ⟨0⟩ (by intro _ _ _ h; cases h)))
          (.of_loadDests_nil rfl) .nil)))

/-- **The edge's load is fresh against a nonempty map**: `fRhoEnd` maps `y` to `v0`, and the load
writes `v1`. -/
theorem cLoadsFresh : LoadsFresh (language := pLanguage) fRhoEnd fLoads := by
  intro z sr _ h
  unfold fRhoEnd updateRho at h
  split at h
  · cases h; decide
  · cases h

theorem fRhoEnd_ne : fRhoEnd ⟨1⟩ ≠ none := by simp [fRhoEnd, updateRho]

def fSlots : List (EdgeSlot EarlyTy Unit) := [.virt u8 ⟨2⟩ ⟨2⟩ ()]

def cBlkF (i : Nat) : MemoryBlock witnessLowering :=
  ((cRV.metaView.functions[1]?.map fun f => f.2.2.blocks[i]?)).join.getD ⟨⟨0⟩, [], [], .invalid, []⟩
def cBlkM : MemoryBlock witnessLowering :=
  ((cRV.metaView.functions[0]?.map fun f => f.2.2.blocks[0]?)).join.getD ⟨⟨0⟩, [], [], .invalid, []⟩

/-- **The edge `B0 → B1` meets the edge clause**, through `S = B2` and `C = B3`. -/
theorem fEdge :
    EdgeRenaming (language := pLanguage) cMem cRV 1 fnF fSite fEntry1 ⟨1⟩ ⟨2⟩ ⟨3⟩ fArgs fLoads fSArgs
      fRhoEnd fRhoEnd fSlots [3] [] (cBlkF 2) (cBlkF 3) (cBlkF 1) fB1 where
  argsRename := .cons (ReadRenames.materializedLoad .copy ⟨⟨0⟩, []⟩ ⟨1⟩) .nil
  loadsFresh := cLoadsFresh
  tysEq := rfl
  blockOfM := by with_unfolding_all rfl
  paramsM := rfl
  blockOfS := by with_unfolding_all rfl
  paramsS := by with_unfolding_all rfl
  bodyS := by with_unfolding_all rfl
  endS := by with_unfolding_all rfl
  blockOfC := by with_unfolding_all rfl
  paramsC := by with_unfolding_all rfl
  bodyC := ⟨cSite, by with_unfolding_all rfl⟩
  endC := by with_unfolding_all rfl
  blockOfT := by with_unfolding_all rfl
  paramsT := by with_unfolding_all rfl
  psLen := by decide
  capFresh := by
    intro c hc x sr h
    simp only [edgeCaps, fSlots, EdgeSlot.allCaps, List.mem_cons, List.not_mem_nil,
      or_false, List.map, List.append_nil] at hc
    unfold fRhoEnd updateRho at h
    split at h
    · cases h; subst hc; decide
    · cases h
  carriedIncoming := fun _ hk => nomatch hk
  carriedVirtual := fun _ hk => nomatch hk
  carriedNotParam := fun _ hk => nomatch hk
  carriedRho := fun _ hk => nomatch hk
  carriedLitCopy := fun _ hk => nomatch hk
  xNodup := by decide
  pc := by decide
  nonInterfering := by
    intro z sr _ h
    unfold fRhoEnd updateRho at h
    split at h
    · cases h; decide
    · cases h
  entryAt := by
    intro j hj
    simp only [edgeJumps, fSlots, EdgeSlot.jumps, List.map_nil, List.append_nil, List.mem_cons,
      List.not_mem_nil, or_false] at hj
    subst hj; rfl
  keepLinear := by
    intro z e _ h hL
    unfold fRhoEnd updateRho at h
    split at h
    · cases h; exact absurd hL (by decide)
    · cases h
  agree := by
    intro z e hz h
    unfold fEntry1 at h
    split at h
    · rename_i hp; subst hp; exact absurd (by decide) hz
    · cases h

/-- The register view's entry blocks of `main` and `f`, found by id: closed facts (no bound state,
no origin parameter), shared by every state of the function through `blockAt_with`. `f`'s `B1` is
the edge clause's `fEdge.blockOfT`. -/
theorem cMetaM0 : blockOf (language := pLanguage) cRV.metaView witnessFn ⟨0⟩ = some cBlkM := by
  with_unfolding_all rfl
theorem cMetaF0 : blockOf (language := pLanguage) cRV.metaView fnF ⟨0⟩ = some (cBlkF 0) := by
  with_unfolding_all rfl

theorem mRenamingOf {g : MemoryGraph witnessLowering}
    (hg : cMem.graphAt (language := pLanguage) witnessFn = some g) :
    RenamingOf (language := pLanguage) cMem cRV 0 witnessFn g (cSSA.blocksOf witnessFn) mW := by
  cases (show cMem.graphAt (language := pLanguage) witnessFn = some ⟨⟨0⟩, #[mBlk]⟩ from rfl).symm.trans hg
  refine ⟨by simp [mW], ?_⟩
  intro b hb
  obtain rfl : b = mBlk := List.mem_singleton.mp hb
  exact ⟨⟨0⟩, mSBody, [co], mRhoEnd, rfl, by with_unfolding_all rfl, mInsts,
    ⟨⟨0⟩, cBlkM, rfl, blockAt_with cMetaM0,
      ⟨.value ⟨0⟩, mRhoEnd, .virtualCopy ⟨0⟩ _ rfl, by with_unfolding_all rfl⟩⟩⟩

theorem fRenamingOf {g : MemoryGraph witnessLowering}
    (hg : cMem.graphAt (language := pLanguage) fnF = some g) :
    RenamingOf (language := pLanguage) cMem cRV 1 fnF g (cSSA.blocksOf fnF) fW := by
  cases (show cMem.graphAt (language := pLanguage) fnF = some ⟨⟨0⟩, #[fB0, fB1]⟩ from rfl).symm.trans hg
  refine ⟨by simp [fW], ?_⟩
  intro b hb
  change b ∈ [fB0, fB1] at hb
  rcases List.mem_cons.mp hb with rfl | hb
  · exact ⟨⟨0⟩, fSBody, [co], fRhoEnd, rfl, by with_unfolding_all rfl, fInsts,
      ⟨⟨0⟩, cBlkF 0, rfl, blockAt_with cMetaF0,
        ⟨2⟩, by with_unfolding_all rfl,
        ⟨⟨3⟩, [u8], fArgs, fLoads, fSArgs, fRhoEnd, fSlots, [3], [], cBlkF 2, cBlkF 3, cBlkF 1, fB1,
          rfl, rfl, fEdge⟩⟩⟩
  · obtain rfl : b = fB1 := List.mem_singleton.mp hb
    exact ⟨⟨1⟩, [], [], fEntry1, rfl, by with_unfolding_all rfl, .nil,
      ⟨⟨1⟩, cBlkF 1, rfl, blockAt_with fEdge.blockOfT,
        ⟨.value ⟨3⟩, fEntry1, .virtualCopy ⟨2⟩ _ rfl, by with_unfolding_all rfl⟩⟩⟩

theorem mEntries {g : MemoryGraph witnessLowering}
    (hg : cMem.graphAt (language := pLanguage) witnessFn = some g) :
    EntryRenames (language := pLanguage) cMem cRV 0 witnessFn mW := by
  cases (show cMem.graphAt (language := pLanguage) witnessFn = some ⟨⟨0⟩, #[mBlk]⟩ from rfl).symm.trans hg
  unfold EntryRenames
  exact ⟨⟨⟨0⟩, #[mBlk]⟩, (cRV.metaView.graphAt witnessFn).getD ⟨⟨0⟩, #[]⟩, mBlk,
    cBlkM, [], rfl, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl,
    by with_unfolding_all rfl, rfl, by with_unfolding_all rfl, List.nodup_nil, List.nodup_nil,
    by simp, rfl, rfl⟩

theorem fEntries {g : MemoryGraph witnessLowering}
    (hg : cMem.graphAt (language := pLanguage) fnF = some g) :
    EntryRenames (language := pLanguage) cMem cRV 1 fnF fW := by
  cases (show cMem.graphAt (language := pLanguage) fnF = some ⟨⟨0⟩, #[fB0, fB1]⟩ from rfl).symm.trans hg
  unfold EntryRenames
  exact ⟨⟨⟨0⟩, #[fB0, fB1]⟩, (cRV.metaView.graphAt fnF).getD ⟨⟨0⟩, #[]⟩, fB0,
    cBlkF 0, [], rfl, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl,
    by with_unfolding_all rfl, rfl, by with_unfolding_all rfl, List.nodup_nil, List.nodup_nil,
    by simp, rfl, by funext p; simp only [fW, show ((⟨0⟩ : BlockId) = ⟨1⟩) = False by simp, ite_false]; rfl⟩

theorem cNoMatM {p : PlaceId} (h : cMem.classAt (language := pLanguage) witnessFn p = some .materialized) :
    False := by
  by_cases hp : p = ⟨0⟩
  · subst hp; simp [Memory.classAt, cMem, AList.lookup] at h
  · simp [Memory.classAt, cMem, AList.lookup, Ne.symm hp] at h

theorem cMatF {p : PlaceId} (h : cMem.classAt (language := pLanguage) fnF p = some .materialized) :
    p = ⟨0⟩ := by
  refine Classical.byContradiction fun hp => ?_
  by_cases h1 : p = ⟨1⟩
  · subst h1; simp [Memory.classAt, cMem, AList.lookup, Ne.symm fnF_ne] at h
  by_cases h2 : p = ⟨2⟩
  · subst h2; simp [Memory.classAt, cMem, AList.lookup, Ne.symm fnF_ne] at h
  simp [Memory.classAt, cMem, AList.lookup, Ne.symm fnF_ne, Ne.symm hp, Ne.symm h1, Ne.symm h2] at h

theorem mCompat : FrameCompat (language := pLanguage) cMem cSSA witnessFn (cSSA.baseOf witnessFn) where
  baseEq := rfl
  matRootType := fun _ hp => (cNoMatM hp).elim
  matClass := fun _ hp => (cNoMatM hp).elim
  matLayout := fun _ hp => (cNoMatM hp).elim
  matMutable := fun _ hp => (cNoMatM hp).elim

theorem fCompat : FrameCompat (language := pLanguage) cMem cSSA fnF (cSSA.baseOf fnF) where
  baseEq := rfl
  matRootType := fun p hp => by cases cMatF hp; with_unfolding_all rfl
  matClass := fun p hp => by cases cMatF hp; with_unfolding_all rfl
  matLayout := fun p hp => by cases cMatF hp; with_unfolding_all rfl
  matMutable := fun p hp => by cases cMatF hp; with_unfolding_all rfl

/-- **The two-function `ProgramRenaming`.** -/
def cP : ProgramRenaming (language := pLanguage) cMem cSSA where
  witnessOf := cW
  header := ⟨rfl, rfl, rfl, rfl⟩
  compat := fun fn h => by
    rcases cGraphAt h with rfl | rfl
    · exact mCompat
    · exact fCompat
  renamingOf := fun fn g hg => by
    rcases cGraphAt (by rw [hg]; rfl) with rfl | rfl
    · rw [cW_main, cBaseM]; exact mRenamingOf hg
    · rw [cW_f, cBaseF]; exact fRenamingOf hg
  defined := fun fn => by
    by_cases hm : fn = witnessFn
    · subst hm; rfl
    by_cases hf : fn = fnF
    · subst hf; rfl
    simp [Memory.graphAt, cMem, cSSA, AList.lookup, Ne.symm hm, Ne.symm hf]
  entries := fun fn g hg => by
    rcases cGraphAt (by rw [hg]; rfl) with rfl | rfl
    · rw [cW_main, cBaseM]; exact mEntries hg
    · rw [cW_f, cBaseF]; exact fEntries hg

/-! ## The run

Every checkpoint is lifted by `ProgRel.liftStep` (`cLift`). The source's invariants at each
reached state come from their step lemmas (`CSrc.step`), the target's from its own run from the
entry (`cReach`). The target fixes each step's choice, and the source's successor at it is pinned
by per-choice determinism (`LiftStep.matched_land`, `LiftStep.stutter_land`). -/

abbrev cQ0 : MemoryRegisters pLanguage witnessProfile := cRV.entryState

theorem cInitial : cRV.Initial cQ0 :=
  ⟨⟨rfl, rfl, ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩,
    ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩, by with_unfolding_all rfl,
    rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, _, by with_unfolding_all rfl⟩

theorem cMemInitial : cMem.Initial (language := pLanguage) cQ0 :=
  (initial_progRel cP cInitial).choose_spec.2.1

theorem cProgRel0 : ∃ rho, ProgRel (language := pLanguage) cMem cSSA cP rho [] [] [] cQ0 cQ0 :=
  ⟨_, (initial_progRel cP cInitial).choose_spec.2.2⟩

theorem cLayoutsWF : cMem.LayoutsWF := by
  intro t ht sl hs
  simp only [cMem, List.mem_cons, List.mem_nil_iff, or_false] at ht
  rcases ht with rfl | rfl
  · simp at hs
  · simp only [List.mem_cons, List.mem_nil_iff, or_false] at hs
    subst hs; with_unfolding_all decide

theorem cPP : cMem.PromotionPlacesWF pLanguage :=
  (Memory.checkPromotionPlaces_iff pLanguage cMem).mp (by with_unfolding_all rfl)
theorem cDB : cMem.DefinitelyBound (language := pLanguage) :=
  (Memory.checkDefinitelyBound_iff (language := pLanguage) cMem).mp (by decide +kernel)
theorem cVP : cMem.VirtualParamsWF :=
  (Memory.checkVirtualParams_iff cMem).mp (by decide +kernel)

/-- **The witness's static hypotheses** (`SimStatic`), built once: `cLift` and the end-to-end
refinement take them. -/
theorem cStatic : SimStatic (language := pLanguage) cMem cSSA :=
  ⟨cFormed, pLanguage_preservesOwnIdsBounded, cDB, cVP, cPP, cLayoutsWF⟩

/-- The source's invariants at a reached state, each with its own step lemma. -/
structure CSrc (q : MemoryRegisters pLanguage witnessProfile) : Prop where
  wf : cMem.StateWF (language := pLanguage) q
  core : Memory.StateCore q
  res : ResidentHandles (language := pLanguage) cMem q
  cert : CertBound (language := pLanguage) cMem q

theorem CSrc.initial : CSrc cQ0 :=
  ⟨Memory.StateWF.initial cMemInitial, (Memory.StateWF.initial cMemInitial).core,
    ResidentHandles.initial ⟨rfl, rfl, rfl⟩, CertBound.initial cDB cMemInitial⟩

theorem CSrc.step {q n : MemoryRegisters pLanguage witnessProfile} {ch : StepChoice pLanguage} (h : CSrc q)
    (hM : cMem.StepWith (language := pLanguage) ch q n) : CSrc n :=
  have hS := Memory.step_iff_stepWith.mpr ⟨ch, hM⟩
  have hRC := ResidentHandles.reachableStep ⟨h.core, h.res⟩ hS
  ⟨h.wf.step pLanguage_preservesOwnIdsBounded (Memory.VirtualPlacesWhole.of_promotionPlacesWF cPP) hS,
    hRC.1, hRC.2, h.cert.step cDB hS⟩

theorem cReach {n : MemoryRegisters pLanguage witnessProfile} (hS : Steps (cRV.Step (language := pLanguage)) cQ0 n) :
    cRV.metaView.StateWF (language := pLanguage) n ∧ Memory.StateCore n ∧
      ResidentHandles (language := pLanguage) cRV.metaView n :=
  SpikeRegView.reachable pLanguage_preservesOwnIdsBounded (cSSA.regView_virtualPlacesWhole (language := pLanguage))
    cInitial hS

/-- **Every checkpoint of the run lifts by `ProgRel.liftStep`.** -/
theorem cLift {rho : Rho EarlyTy witnessLowering.literal} {stk : List (SavedFrame witnessLowering)}
    {q q' : MemoryRegisters pLanguage witnessProfile}
    (hPR : ProgRel (language := pLanguage) cMem cSSA cP rho [] [] stk q q') (hS : CSrc q)
    (hT : Steps (cRV.Step (language := pLanguage)) cQ0 q') (hSafe : ∃ n, cMem.Step (language := pLanguage) q n)
    {plan : LiftPlan} (hPlan : cMem.liftPlan (language := pLanguage) q = some plan) :
    LiftStep (language := pLanguage) cP stk q q' plan :=
  ProgRel.liftStep cStatic cP hPR hS.wf hS.res
    hS.cert (cReach hT).1 (cReach hT).2.2 (hSafe.elim fun _ h => Memory.acts_of_step h) hPlan

abbrev cC : StepChoice pLanguage := ⟨[], none⟩

/-! ### `main`: `begin x` stutters, the call is matched -/

/-- Source, after `begin x` (virtual: only `live` changes). -/
abbrev cA1 : MemoryRegisters pLanguage witnessProfile := MemoryRegisters.advance { cQ0 with live := [⟨0⟩] }

theorem cM1 : cMem.StepWith (language := pLanguage) cC cQ0 cA1 := by
  unfold Memory.StepWith
  simp only [show cA1.resourceExhausted = false by with_unfolding_all rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨mBlk, by with_unfolding_all rfl, ?_⟩
  rw [show cQ0.instruction = 0 by with_unfolding_all rfl]
  refine ⟨rfl, ?_⟩
  simp only [Bool.false_eq_true, ↓reduceIte]
  exact ⟨none, _, rfl, ⟨List.not_mem_nil, Or.inl ⟨by with_unfolding_all rfl, rfl, rfl⟩⟩, rfl⟩

theorem cSrc1 : CSrc cA1 := CSrc.initial.step cM1

theorem cRel1 : ∃ rho, ProgRel (language := pLanguage) cMem cSSA cP rho [] [] [] cA1 cQ0 := by
  obtain ⟨rho0, h0⟩ := cProgRel0
  exact (cLift h0 CSrc.initial (.nil _) ⟨_, Memory.step_iff_stepWith.mpr ⟨_, cM1⟩⟩
    (plan := ⟨.stutter, 0, 0⟩) (by with_unfolding_all rfl)).stutter_land (Q := cSSA.Forced)
    cLayoutsWF CSrc.initial.wf.matSized (.refl _) cM1

/-- Source, at `f`'s entry: the call pushed `main`'s frame with destination `x`. -/
abbrev cF0 : MemoryRegisters pLanguage witnessProfile := calleeStart fnF ⟨0⟩ cA1 (some ⟨u8, xP⟩)

/-- Target, at `f`'s entry: the call pushed `main`'s frame with destination `v0` (root `0 + 0`). -/
abbrev cF0' : MemoryRegisters pLanguage witnessProfile := calleeStart fnF ⟨0⟩ cQ0 (some ⟨u8, xP⟩)

theorem cM2 : cMem.StepWith (language := pLanguage) cC cA1 cF0 := by
  unfold Memory.StepWith
  simp only [show cF0.resourceExhausted = false by with_unfolding_all rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨mBlk, by with_unfolding_all rfl, ?_⟩
  rw [show cA1.instruction = 1 by with_unfolding_all rfl]
  exact ⟨rfl, by with_unfolding_all rfl, [], cA1, _, fB0, rfl, by with_unfolding_all rfl,
    by with_unfolding_all rfl, rfl, by with_unfolding_all exact .nil _⟩

theorem cT2 : cRV.StepWith (language := pLanguage) cC cQ0 cF0' := by
  unfold SpikeRegView.StepWith
  simp only [show cF0'.resourceExhausted = false by with_unfolding_all rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨mSBody.map (decodeRegOp 0), cBlkM, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show cQ0.instruction = 0 by with_unfolding_all rfl]
  exact ⟨rfl, by with_unfolding_all rfl, [], cQ0, _, cBlkF 0, rfl, by with_unfolding_all rfl,
    by with_unfolding_all rfl, by with_unfolding_all rfl, by with_unfolding_all exact .nil _⟩

theorem cSteps2 : Steps (cRV.Step (language := pLanguage)) cQ0 cF0' :=
  .cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, cT2⟩) (.nil _)

theorem cRel2' : ∃ rho stk, ProgRel (language := pLanguage) cMem cSSA cP rho [] [] stk cF0 cF0' := by
  obtain ⟨rho1, h1⟩ := cRel1
  have hL := cLift h1 cSrc1 (.nil _) ⟨_, Memory.step_iff_stepWith.mpr ⟨_, cM2⟩⟩
    (plan := ⟨.matched, 0, 0⟩) (by with_unfolding_all rfl)
  exact hL.matched_land (Q := cSSA.Forced) (Q' := cSSA.Forced) cLayoutsWF cSrc1.wf.matSized (.refl _) cT2
    (by with_unfolding_all rfl) (.refl _) cM2

/-- **The call lands in `f` with `main`'s call site on the ghost stack** (`ProgRel.call_stack`). -/
theorem cRel2 : ∃ rho s stk, ProgRel (language := pLanguage) cMem cSSA cP rho [] [] (s :: stk) cF0 cF0' ∧
    s.blk = ⟨0⟩ ∧ s.idx = 1 := by
  obtain ⟨rho, stk, hR⟩ := cRel2'
  have hBlk : blockOf cMem cA1.frame cA1.block = some mBlk := by with_unfolding_all rfl
  have hOp : mBlk.body[cA1.instruction]? = some ⟨co, .call fnF (some ⟨u8, xP⟩) [] []⟩ := by
    with_unfolding_all rfl
  obtain ⟨s, stk', g, rfl, hB, hI, -⟩ := ProgRel.call_stack (language := pLanguage) (ssa := cSSA) (P := cP) (qR := cF0') hBlk hOp cM2 (show cF0.resourceExhausted = false by with_unfolding_all rfl) hR
  exact ⟨rho, s, stk', hR, hB.trans (by with_unfolding_all rfl), hI.trans (by with_unfolding_all rfl)⟩

/-! ### `f`'s `B0`: `begin m` and `m := seven()` are matched -/

/-! The source chain from `begin m` is parametric in the base `b` the allocator picks for `m`
(rd48 ruling Q1.3): every source state after `begin m` is indexed by `b`, and each step holds at every
`b` that fits (`CFits`). The matched run below uses it at `b = 16`, the target's own choice. -/

/-- `m` placed at address `b`. -/
def cStartM (b : Nat) (s : MemoryRegisters pLanguage witnessProfile) : MemoryRegisters pLanguage witnessProfile :=
  { s with
    live := [⟨0⟩]
    bytes := ⟨[(⟨0⟩, Mem.candidate ⟨0⟩ b 1 1)], 1⟩
    materialized := [(⟨0⟩, ⟨⟨⟨0⟩, b, some ⟨0⟩⟩, 1, 1⟩)] }

open ProgWitness (p7) in
/-- The state after `seven()` from `s` (no address, the store unchanged). -/
def cAfterOp (s : MemoryRegisters pLanguage witnessProfile) : MemoryRegisters pLanguage witnessProfile :=
  Memory.applyOperation (Memory.prepareAddresses s []) false (Memory.operationStore (Memory.prepareAddresses s []) false)

/-- `7`'s byte run. -/
def cBytes : List Mem.MByte := [.init 7 none]

/-- The write's owner state (it does not read the bytes). -/
def cOwners (s : MemoryRegisters pLanguage witnessProfile) : Own.State :=
  (cMem.authorizeWrite (language := pLanguage) (cAfterOp s) mP).getD {}

/-- After `m := seven()` from `s`: `m` written, its byte stored (`Memory.writes_fresh_whole`). -/
def cStored (s : MemoryRegisters pLanguage witnessProfile) : MemoryRegisters pLanguage witnessProfile :=
  { Memory.markWritten (cAfterOp s) mP (cOwners s) with
    bytes := (cAfterOp s).bytes.modify ⟨0⟩ fun x => { x with bytes := cBytes ++ x.bytes.drop cBytes.length } }

open ProgWitness (p7) in
/-- The virtual write of `7` into root `x` from `q` (`mem_write_virtual_only`'s state). -/
def cVWrite (q : MemoryRegisters pLanguage witnessProfile) (x : PlaceId) : MemoryRegisters pLanguage witnessProfile :=
  { q with
    initialized := if q.initialized.contains x then q.initialized else x :: q.initialized
    virtualValues := (x, p7) :: AList.erase q.virtualValues x }

/-! ### No evaluation under the base `b`

Every source state from `begin m` on carries `b` only in its `bytes` and `materialized` fields. A
check that reads other fields is proved by rewriting the state to those fields with the `rfl` field
lemmas of its step functions below (`cStepFields`); only a goal that no longer mentions `b` is then
evaluated. A check that reads `bytes` or `materialized` goes through a lemma about the store
(`Memory.writes_fresh_whole`, `Memory.readValue_copy_of_load`). -/

section AdvanceFields

/-! Generic field lemmas for `MemoryRegisters.advance` and the owner commit of `Memory.markWritten`
(reseal decision L14): they are about sealed `Contracts` definitions, so they stay here until the
reseal and then move next to their definitions. -/

variable {language : CoreLanguage} {profile : Profile}

theorem advance_toMemoryFrame (s : MemoryRegisters language profile) :
    s.advance.toMemoryFrame = {s.toMemoryFrame with instruction := s.instruction + 1} := rfl
theorem advance_bytes (s : MemoryRegisters language profile) : s.advance.bytes = s.bytes := rfl
theorem advance_callers (s : MemoryRegisters language profile) : s.advance.callers = s.callers := rfl
theorem advance_effects (s : MemoryRegisters language profile) : s.advance.effects = s.effects := rfl
theorem advance_ownership (s : MemoryRegisters language profile) : s.advance.ownership = s.ownership := rfl
theorem advance_nextAddressId (s : MemoryRegisters language profile) :
    s.advance.nextAddressId = s.nextAddressId := rfl
theorem advance_resourceExhausted (s : MemoryRegisters language profile) :
    s.advance.resourceExhausted = s.resourceExhausted := rfl

/-- **A write to an unaddressed state keeps its owners**: the owner commit of `Memory.markWritten`
looks the root up among the address ids, and there are none. -/
theorem markWritten_ownership_of_unaddressed {state : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace _ ty} {owners : Own.State}
    (h : state.addressIds = []) : (Memory.markWritten state place owners).ownership = state.ownership := by
  obtain ⟨⟨_, _, _, _, _, _, _, _, _, _⟩, _, _, _, _, _, _⟩ := state
  cases h
  show (if place.logical.path.isEmpty then _ else _) = _
  split
  · exact rfl
  · rfl

end AdvanceFields

/-! The fields of the witness's own step functions, each by `rfl`. -/

theorem cStartM_toMemoryFrame (b : Nat) (s : MemoryRegisters pLanguage witnessProfile) :
    (cStartM b s).toMemoryFrame =
      {s.toMemoryFrame with live := [⟨0⟩], materialized := [(⟨0⟩, ⟨⟨⟨0⟩, b, some ⟨0⟩⟩, 1, 1⟩)]} := rfl
theorem cStartM_bytes (b : Nat) (s : MemoryRegisters pLanguage witnessProfile) :
    (cStartM b s).bytes = ⟨[(⟨0⟩, Mem.candidate ⟨0⟩ b 1 1)], 1⟩ := rfl
theorem cStartM_callers (b : Nat) (s : MemoryRegisters pLanguage witnessProfile) :
    (cStartM b s).callers = s.callers := rfl
theorem cStartM_effects (b : Nat) (s : MemoryRegisters pLanguage witnessProfile) :
    (cStartM b s).effects = s.effects := rfl
theorem cStartM_ownership (b : Nat) (s : MemoryRegisters pLanguage witnessProfile) :
    (cStartM b s).ownership = s.ownership := rfl
theorem cStartM_nextAddressId (b : Nat) (s : MemoryRegisters pLanguage witnessProfile) :
    (cStartM b s).nextAddressId = s.nextAddressId := rfl
theorem cStartM_resourceExhausted (b : Nat) (s : MemoryRegisters pLanguage witnessProfile) :
    (cStartM b s).resourceExhausted = s.resourceExhausted := rfl

/-- **`seven()` changes nothing when no frame holds an address id** (`Memory.applyOperation_id`). -/
theorem cAfterOp_eq {s : MemoryRegisters pLanguage witnessProfile} (h : s.addressIds = [])
    (hc : ∀ c ∈ s.callers, c.caller.addressIds = []) : cAfterOp s = s :=
  Memory.applyOperation_id (Memory.operationStore_addressed_nil h hc)

theorem cStored_toMemoryFrame (s : MemoryRegisters pLanguage witnessProfile) :
    (cStored s).toMemoryFrame =
      {(cAfterOp s).toMemoryFrame with
        initialized := if (cAfterOp s).initialized.contains ⟨0⟩ then (cAfterOp s).initialized
          else ⟨0⟩ :: (cAfterOp s).initialized
        movedFields := (cAfterOp s).movedFields.filter (fun (owner, moved) =>
          owner != ⟨0⟩ || !([] : List FieldId).isPrefixOf moved)} := rfl
theorem cStored_bytes (s : MemoryRegisters pLanguage witnessProfile) :
    (cStored s).bytes =
      (cAfterOp s).bytes.modify ⟨0⟩ fun x => { x with bytes := cBytes ++ x.bytes.drop cBytes.length } := rfl
theorem cStored_callers (s : MemoryRegisters pLanguage witnessProfile) :
    (cStored s).callers = (cAfterOp s).callers := rfl
theorem cStored_effects (s : MemoryRegisters pLanguage witnessProfile) :
    (cStored s).effects = (cAfterOp s).effects := rfl
theorem cStored_nextAddressId (s : MemoryRegisters pLanguage witnessProfile) :
    (cStored s).nextAddressId = (cAfterOp s).nextAddressId := rfl
theorem cStored_resourceExhausted (s : MemoryRegisters pLanguage witnessProfile) :
    (cStored s).resourceExhausted = (cAfterOp s).resourceExhausted := rfl
/-- The owners after the write: those of `seven()`'s state when it holds no address id. -/
theorem cStored_ownership {s : MemoryRegisters pLanguage witnessProfile} (h : (cAfterOp s).addressIds = []) :
    (cStored s).ownership = (cAfterOp s).ownership := by
  show (Memory.markWritten (language := pLanguage) (cAfterOp s) mP (cOwners s)).ownership = _
  exact markWritten_ownership_of_unaddressed h

theorem cVWrite_toMemoryFrame (q : MemoryRegisters pLanguage witnessProfile) (x : PlaceId) :
    (cVWrite q x).toMemoryFrame =
      {q.toMemoryFrame with
        initialized := if q.initialized.contains x then q.initialized else x :: q.initialized
        virtualValues := (x, ProgWitness.p7) :: AList.erase q.virtualValues x} := rfl
theorem cVWrite_bytes (q : MemoryRegisters pLanguage witnessProfile) (x : PlaceId) :
    (cVWrite q x).bytes = q.bytes := rfl
theorem cVWrite_callers (q : MemoryRegisters pLanguage witnessProfile) (x : PlaceId) :
    (cVWrite q x).callers = q.callers := rfl
theorem cVWrite_effects (q : MemoryRegisters pLanguage witnessProfile) (x : PlaceId) :
    (cVWrite q x).effects = q.effects := rfl
theorem cVWrite_ownership (q : MemoryRegisters pLanguage witnessProfile) (x : PlaceId) :
    (cVWrite q x).ownership = q.ownership := rfl
theorem cVWrite_nextAddressId (q : MemoryRegisters pLanguage witnessProfile) (x : PlaceId) :
    (cVWrite q x).nextAddressId = q.nextAddressId := rfl
theorem cVWrite_resourceExhausted (q : MemoryRegisters pLanguage witnessProfile) (x : PlaceId) :
    (cVWrite q x).resourceExhausted = q.resourceExhausted := rfl

/-- `Interfaces.Memory.discardRemainder_of_noMoved` at the witness's lowering and `m` (the lowering's types are the
language's only up to unfolding, so the generic lemma does not rewrite there). -/
theorem cDiscard_unmoved {memory : Memory witnessLowering witnessProfile}
    {s : MemoryRegisters pLanguage witnessProfile} {allowCopy : Bool} {ceiling : Nat}
    (h : s.movedFields = []) : memory.discardRemainder (language := pLanguage) s mP allowCopy ceiling = false :=
  Concrete.Interfaces.Memory.discardRemainder_of_noMoved h

/-! ### The field checks

A check on a source state rewrites the state to its fields with `cStepFields` (and the predicate
and state lemmas the check names), so that the remaining goal mentions only fields the base `b`
does not reach; then core `decide` evaluates it. `decide` refuses a goal that still mentions a
local or a metavariable (the controls below), so no step evaluates under `b`. A check that must
stay open in `b` (a `materialized` lookup) is closed by the rewriting alone. -/

/-- **The fields of the witness's step functions**, one conjunct per step function and field: the
`rfl` field lemmas above, bundled so that `simp only [cStepFields]` rewrites any state the
witness builds to its fields. -/
theorem cStepFields :
    (∀ (s : MemoryRegisters pLanguage witnessProfile),
      s.advance.toMemoryFrame = {s.toMemoryFrame with instruction := s.instruction + 1} ∧
      s.advance.bytes = s.bytes ∧
      s.advance.callers = s.callers ∧
      s.advance.effects = s.effects ∧
      s.advance.ownership = s.ownership ∧
      s.advance.nextAddressId = s.nextAddressId ∧
      s.advance.resourceExhausted = s.resourceExhausted) ∧
    (∀ (callee : FnId) (entry : BlockId) (a : MemoryRegisters pLanguage witnessProfile)
        (dst : Option (Sigma (MemoryPlace pLanguage.operands.Ty))),
      (calleeStart callee entry a dst).toMemoryFrame = ⟨callee, entry, 0, [], [], [], [], [], [], []⟩ ∧
      (calleeStart callee entry a dst).bytes = a.bytes ∧
      (calleeStart callee entry a dst).callers = ⟨a.advance.toMemoryFrame, dst⟩ :: a.callers ∧
      (calleeStart callee entry a dst).effects = a.effects ∧
      (calleeStart callee entry a dst).ownership = a.ownership ∧
      (calleeStart callee entry a dst).nextAddressId = a.nextAddressId ∧
      (calleeStart callee entry a dst).resourceExhausted = false) ∧
    (∀ (b : Nat) (s : MemoryRegisters pLanguage witnessProfile),
      (cStartM b s).toMemoryFrame =
        {s.toMemoryFrame with live := [⟨0⟩], materialized := [(⟨0⟩, ⟨⟨⟨0⟩, b, some ⟨0⟩⟩, 1, 1⟩)]} ∧
      (cStartM b s).bytes = ⟨[(⟨0⟩, Mem.candidate ⟨0⟩ b 1 1)], 1⟩ ∧
      (cStartM b s).callers = s.callers ∧
      (cStartM b s).effects = s.effects ∧
      (cStartM b s).ownership = s.ownership ∧
      (cStartM b s).nextAddressId = s.nextAddressId ∧
      (cStartM b s).resourceExhausted = s.resourceExhausted) ∧
    (∀ (s : MemoryRegisters pLanguage witnessProfile),
      (cStored s).toMemoryFrame =
        {(cAfterOp s).toMemoryFrame with
          initialized := if (cAfterOp s).initialized.contains ⟨0⟩ then (cAfterOp s).initialized
            else ⟨0⟩ :: (cAfterOp s).initialized
          movedFields := (cAfterOp s).movedFields.filter (fun (owner, moved) =>
            owner != ⟨0⟩ || !([] : List FieldId).isPrefixOf moved)} ∧
      (cStored s).bytes =
        (cAfterOp s).bytes.modify ⟨0⟩ (fun x => { x with bytes := cBytes ++ x.bytes.drop cBytes.length }) ∧
      (cStored s).callers = (cAfterOp s).callers ∧
      (cStored s).effects = (cAfterOp s).effects ∧
      (cStored s).nextAddressId = (cAfterOp s).nextAddressId ∧
      (cStored s).resourceExhausted = (cAfterOp s).resourceExhausted) ∧
    (∀ (q : MemoryRegisters pLanguage witnessProfile) (x : PlaceId),
      (cVWrite q x).toMemoryFrame =
        {q.toMemoryFrame with
          initialized := if q.initialized.contains x then q.initialized else x :: q.initialized
          virtualValues := (x, ProgWitness.p7) :: AList.erase q.virtualValues x} ∧
      (cVWrite q x).bytes = q.bytes ∧
      (cVWrite q x).callers = q.callers ∧
      (cVWrite q x).effects = q.effects ∧
      (cVWrite q x).ownership = q.ownership ∧
      (cVWrite q x).nextAddressId = q.nextAddressId ∧
      (cVWrite q x).resourceExhausted = q.resourceExhausted) ∧
    (∀ (q : MemoryRegisters pLanguage witnessProfile) (place : PlaceId) (bytes : Mem.Memory),
      (endedWith q place bytes).toMemoryFrame =
        {q.toMemoryFrame with
          live := q.live.erase place
          initialized := q.initialized.erase place
          zeroValues := AList.erase q.zeroValues place
          virtualValues := AList.erase q.virtualValues place
          materialized := AList.erase q.materialized place
          addressIds := AList.erase q.addressIds place
          movedFields := q.movedFields.filter (fun (owner, _) => owner != place)} ∧
      (endedWith q place bytes).bytes = bytes ∧
      (endedWith q place bytes).ownership = (match AList.lookup q.addressIds place with
        | none => q.ownership
        | some id => Own.erasePlaces q.ownership [id]) ∧
      (endedWith q place bytes).callers = q.callers ∧
      (endedWith q place bytes).effects = q.effects ∧
      (endedWith q place bytes).nextAddressId = q.nextAddressId ∧
      (endedWith q place bytes).resourceExhausted = q.resourceExhausted) ∧
    (∀ (caller : MemoryContinuation pLanguage.operands.Ty pLanguage.operands.Val)
        (rest : List (MemoryContinuation pLanguage.operands.Ty pLanguage.operands.Val))
        (ended : MemoryRegisters pLanguage witnessProfile),
      (Memory.ReturnAt.resume caller rest ended).toMemoryFrame = caller.caller ∧
      (Memory.ReturnAt.resume caller rest ended).bytes = ended.bytes ∧
      (Memory.ReturnAt.resume caller rest ended).callers = rest ∧
      (Memory.ReturnAt.resume caller rest ended).effects = ended.effects ∧
      (Memory.ReturnAt.resume caller rest ended).ownership = ended.ownership ∧
      (Memory.ReturnAt.resume caller rest ended).nextAddressId = ended.nextAddressId ∧
      (Memory.ReturnAt.resume caller rest ended).resourceExhausted = false) :=
  ⟨fun s =>
      ⟨advance_toMemoryFrame s, advance_bytes s, advance_callers s, advance_effects s, advance_ownership s,
        advance_nextAddressId s, advance_resourceExhausted s⟩,
     fun callee entry a dst =>
      ⟨calleeStart_toMemoryFrame callee entry a dst, calleeStart_bytes callee entry a dst,
        calleeStart_callers callee entry a dst, calleeStart_effects callee entry a dst,
        calleeStart_ownership callee entry a dst, calleeStart_nextAddressId callee entry a dst,
        calleeStart_resourceExhausted callee entry a dst⟩,
     fun b s =>
      ⟨cStartM_toMemoryFrame b s, cStartM_bytes b s, cStartM_callers b s, cStartM_effects b s,
        cStartM_ownership b s, cStartM_nextAddressId b s, cStartM_resourceExhausted b s⟩,
     fun s =>
      ⟨cStored_toMemoryFrame s, cStored_bytes s, cStored_callers s, cStored_effects s,
        cStored_nextAddressId s, cStored_resourceExhausted s⟩,
     fun q x =>
      ⟨cVWrite_toMemoryFrame q x, cVWrite_bytes q x, cVWrite_callers q x, cVWrite_effects q x,
        cVWrite_ownership q x, cVWrite_nextAddressId q x, cVWrite_resourceExhausted q x⟩,
     fun q place bytes =>
      ⟨endedWith_toMemoryFrame q place bytes, endedWith_bytes q place bytes,
        endedWith_ownership q place bytes, endedWith_callers q place bytes, endedWith_effects q place bytes,
        endedWith_nextAddressId q place bytes, endedWith_resourceExhausted q place bytes⟩,
     fun caller rest ended =>
      ⟨Memory.ReturnAt.resume_toMemoryFrame caller rest ended,
        Memory.ReturnAt.resume_bytes caller rest ended, Memory.ReturnAt.resume_callers caller rest ended,
        Memory.ReturnAt.resume_effects caller rest ended,
        Memory.ReturnAt.resume_ownership caller rest ended,
        Memory.ReturnAt.resume_nextAddressId caller rest ended,
        Memory.ReturnAt.resume_resourceExhausted caller rest ended⟩⟩

/-! Controls for the closing `with_unfolding_all decide` of the field checks: it accepts a closed
goal and refuses a free variable, an unassigned metavariable, and a free variable visible only as
an instance argument, each with its own error and no other message (pinned by `#guard_msgs`).
The refusals are `#check`ed terms, not `example`s: a refused proof declares nothing, so the trust
scan's kernel leg never meets the `sorry` an error leaves behind. -/

example : (2 : Nat) + 2 = 4 := by
  with_unfolding_all decide
/-- error: Expected type must not contain free variables
  b = b

Hint: Use the `+revert` option to automatically clean up and revert free variables -/
#guard_msgs (error, drop info) in
#check fun (b : Nat) => (by with_unfolding_all decide : b = b)
/-- error: Expected type must not contain metavariables
  ?n✝ = 0 -/
#guard_msgs (error, drop info) in
#check (by with_unfolding_all decide : ?n = 0)
/-- error: Expected type must not contain free variables
  decide True = true

Hint: Use the `+revert` option to automatically clean up and revert free variables -/
#guard_msgs (error, drop info) in
#check fun (d : Decidable True) => (by with_unfolding_all decide : @decide True d = true)

/-! The same controls for the variant the field checks use on types, `letI` of the witness
language's type equality before `with_unfolding_all decide`: it accepts a closed type equation and
refuses a free type variable with the free-variable error. -/

example : (witnessU8Ty : pLanguage.operands.Ty) = witnessU8Ty := by
  letI := pLanguage.typeDecidableEq; with_unfolding_all decide
/-- error: Expected type must not contain free variables
  t = t

Hint: Use the `+revert` option to automatically clean up and revert free variables -/
#guard_msgs (error, drop info) in
#check fun (t : pLanguage.operands.Ty) =>
  (by letI := pLanguage.typeDecidableEq; with_unfolding_all decide : t = t)

/-- `f`'s blocks, found by id as `Memory.blockAt` finds them: closed facts, evaluated once at no
base. -/
theorem cBlockF0 :
    (do let graph ← cMem.graphAt (language := pLanguage) fnF; graph.blocks.find? (·.id == ⟨0⟩)) = some fB0 := by
  with_unfolding_all rfl
theorem cBlockF1 :
    (do let graph ← cMem.graphAt (language := pLanguage) fnF; graph.blocks.find? (·.id == ⟨1⟩)) = some fB1 := by
  with_unfolding_all rfl
theorem cBlockM :
    (do let graph ← cMem.graphAt (language := pLanguage) cQ0.frame; graph.blocks.find? (·.id == cQ0.block)) =
      some mBlk := by
  with_unfolding_all rfl
/-- `begin y` is the third instruction of `f`'s entry block. -/
theorem cBodyF0_2 : fB0.body[2]? = some ⟨co, .beginLifetime ⟨1⟩⟩ := by with_unfolding_all rfl
/-- The hosted result of returning `7`. -/
theorem cHostedP7 : pLanguage.hostedResult (.returned ProgWitness.p7) = some (.returned 7) := by
  with_unfolding_all rfl

def cCh0 (b : Nat) : StepChoice pLanguage := ⟨[(⟨0⟩, b)], none⟩

/-- **The allocator may place `m` at `b`**: the one-byte candidate fits the empty heap. -/
abbrev CFits (b : Nat) : Prop :=
  (⟨[], 0⟩ : Mem.Memory).Fits witnessProfile.memoryTarget (Mem.candidate ⟨0⟩ b 1 1)

theorem cFits16 : CFits 16 := by decide

abbrev cG1 (b : Nat) : MemoryRegisters pLanguage witnessProfile := (cStartM b cF0).advance
abbrev cG1' : MemoryRegisters pLanguage witnessProfile := (cStartM 16 cF0').advance

/-- `seven()` from `cG1 b` addresses nothing. -/
theorem cAfterOp_G1 (b : Nat) : cAfterOp (cG1 b) = cG1 b := cAfterOp_eq (by simp only [cStepFields] <;> with_unfolding_all decide) (by simp only [cStepFields] <;> with_unfolding_all decide)
theorem cAfterOp_G1' : cAfterOp cG1' = cG1' := cAfterOp_eq (by simp only [cStepFields] <;> with_unfolding_all decide) (by simp only [cStepFields] <;> with_unfolding_all decide)
/-- Nothing is moved at `cG1 b`, so a write there discards nothing. -/
theorem cDiscard_G1 (b : Nat) {allowCopy : Bool} {ceiling : Nat} :
    cMem.discardRemainder (language := pLanguage) (cG1 b) mP allowCopy ceiling = false :=
  cDiscard_unmoved (by simp only [cStepFields])
theorem cDiscard_G1' {allowCopy : Bool} {ceiling : Nat} :
    cRV.metaView.discardRemainder (language := pLanguage) cG1' mP allowCopy ceiling = false :=
  cDiscard_unmoved (by simp only [cStepFields])

theorem cM3 {b : Nat} (fits : CFits b) : cMem.StepWith (language := pLanguage) (cCh0 b) cF0 (cG1 b) := by
  unfold Memory.StepWith
  simp only [show cF0.resourceExhausted = false from rfl,
    show (cG1 b).resourceExhausted = false by simp only [cStepFields] <;> with_unfolding_all decide, Bool.false_eq_true, ↓reduceIte]
  refine ⟨fB0, by simp only [cStepFields, Memory.blockAt] <;> exact cBlockF0, ?_⟩
  rw [show cF0.instruction = 0 by simp only [cStepFields] <;> with_unfolding_all decide]
  refine ⟨rfl, ?_⟩
  simp only [Bool.false_eq_true, ↓reduceIte]
  exact ⟨some (⟨0⟩, b), _, rfl, ⟨List.not_mem_nil, Or.inr ⟨by simp only [cStepFields] <;> with_unfolding_all decide, ⟨1, 1, .nil⟩,
    by simp only [cStepFields] <;> with_unfolding_all decide, Or.inr ⟨by with_unfolding_all decide, ⟨0⟩, b, ⟨0⟩, _, rfl, Memory.alloc_of_fits fits, rfl⟩⟩⟩, rfl⟩

theorem cT3 : cRV.StepWith (language := pLanguage) (cCh0 16) cF0' cG1' := by
  unfold SpikeRegView.StepWith
  simp only [show cF0'.resourceExhausted = false from rfl,
    show cG1'.resourceExhausted = false from rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨fSBody.map (decodeRegOp 1), cBlkF 0, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show cF0'.instruction = 0 by with_unfolding_all rfl]
  refine ⟨rfl, ?_⟩
  simp only [Bool.false_eq_true, ↓reduceIte]
  exact ⟨some (⟨0⟩, 16), _, rfl, ⟨List.not_mem_nil, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩,
    by with_unfolding_all rfl, Or.inr ⟨by decide, ⟨0⟩, 16, ⟨0⟩, _, rfl, Memory.alloc_of_fits cFits16, rfl⟩⟩⟩, rfl⟩

theorem cSrc2 : CSrc cF0 := cSrc1.step cM2
theorem cSteps3 : Steps (cRV.Step (language := pLanguage)) cQ0 cG1' :=
  .cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, cT2⟩) (.cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, cT3⟩) (.nil _))

theorem cRel3 : ∃ rho stk, ProgRel (language := pLanguage) cMem cSSA cP rho [] [] stk (cG1 16) cG1' := by
  obtain ⟨rho, stk, hR⟩ := cRel2'
  have hL := cLift hR cSrc2 cSteps2 ⟨_, Memory.step_iff_stepWith.mpr ⟨_, cM3 cFits16⟩⟩
    (plan := ⟨.matched, 0, 0⟩) (by with_unfolding_all rfl)
  exact hL.matched_land (Q := cSSA.Forced) (Q' := cSSA.Forced) cLayoutsWF cSrc2.wf.matSized (.refl _) cT3
    (by with_unfolding_all rfl) (.refl _) (cM3 cFits16)

open ProgWitness (p7) in
/-- `seven`'s answer at `cG1 b`: the value `7`, no effects, the store unchanged. At `b = 16` it is
the answer the target fixes at `cG1'`. -/
def cCh1 (b : Nat) : StepChoice pLanguage :=
  ⟨[], some (p7, [], Memory.operationStore (Memory.prepareAddresses (cG1 b) []) false)⟩

open ProgWitness (p7) in
/-- **The codec reads `7`'s byte back as `7`** at `m`, on either side and at every ceiling. -/
theorem cBack (memory : Memory witnessLowering witnessProfile) (c : Nat) :
    memory.ReadsBack (language := pLanguage) mP cBytes p7 c := fun st h => by
  unfold Memory.loadMaterialized; rw [h]; rfl

abbrev cG2 (b : Nat) : MemoryRegisters pLanguage witnessProfile :=
  { (cStored (cG1 b)).advance with effects := (cStored (cG1 b)).effects ++ [] }
abbrev cG2' : MemoryRegisters pLanguage witnessProfile := { (cStored cG1').advance with effects := (cStored cG1').effects ++ [] }

/-- **The owners after `m := seven()` are `cG1 b`'s**: no frame holds an address id there. -/
theorem cOwn_G1 (b : Nat) : (cStored (cG1 b)).ownership = (cG1 b).ownership := by
  rw [cStored_ownership (by simp only [cStepFields, cAfterOp_G1 b]), cAfterOp_G1]

/-- **`m := seven()` from `st`** (`Memory.writes_fresh_whole`), where `m`'s block was allocated
in the empty heap at a base `b`: the hypotheses are the write's logical checks at `st`, the range
`m` holds, and the allocation that placed it; the write lands in `cStored st`. -/
theorem cWrites {memory : Memory witnessLowering witnessProfile}
    {st : MemoryRegisters pLanguage witnessProfile} {b : Nat}
    (valid : memory.validPlace (language := pLanguage) (cAfterOp st) mP = true)
    (live : (cAfterOp st).live.contains mP.logical.root = true)
    (mayInit : memory.mayInitialize (language := pLanguage) (cAfterOp st) mP
      witnessProfile.memoryTarget.addressCeiling = true)
    (auth : memory.authorizeWrite (language := pLanguage) (cAfterOp st) mP
      witnessProfile.memoryTarget.addressCeiling = some (cOwners st))
    (lay : memory.layoutAt (language := pLanguage) (cAfterOp st).frame mP.logical.root = some ⟨1, 1, .nil⟩)
    (found : AList.lookup (cAfterOp st).materialized mP.logical.root = some ⟨⟨⟨0⟩, b, some ⟨0⟩⟩, 1, 1⟩)
    (allocated : (⟨[], 0⟩ : Mem.Memory).alloc witnessProfile.memoryTarget ⟨0⟩ b 1 1
      witnessProfile.memoryTarget.addressCeiling = .ok (⟨0⟩, (cAfterOp st).bytes)) :
    memory.Writes (language := pLanguage) (cAfterOp st) mP ProgWitness.p7 (cStored st) ∧
      ∀ align', align' ∣ b →
        ((cAfterOp st).bytes.modify ⟨0⟩ fun x => { x with bytes := cBytes ++ x.bytes.drop cBytes.length }).load
          witnessProfile.memoryTarget ⟨⟨0⟩, b, some ⟨0⟩⟩ cBytes.length align'
          witnessProfile.memoryTarget.addressCeiling = some cBytes :=
  have written := (Memory.writes_fresh_whole (language := pLanguage) (lang := witnessLowering) (memory := memory)
    (s := cAfterOp st) (place := mP) (value := ProgWitness.p7) (c := witnessProfile.memoryTarget.addressCeiling)
    (owners := cOwners st) (l := ⟨1, 1, .nil⟩) (heap := ⟨[], 0⟩) (bs := cBytes)
    valid (fun _ => rfl) live mayInit auth rfl rfl lay Nat.one_pos found allocated rfl rfl
    (by simp [cBytes]) (cBack _ _))
  ⟨written.2.1, written.2.2.1⟩

/-- `m := seven()` from `cG1 b`: the write, and the stored byte read back at `b`. -/
theorem cWritten4 {b : Nat} (fits : CFits b) :
    cMem.Writes (language := pLanguage) (cAfterOp (cG1 b)) mP ProgWitness.p7 (cStored (cG1 b)) ∧
      ∀ align', align' ∣ b →
        ((cAfterOp (cG1 b)).bytes.modify ⟨0⟩ fun x => { x with bytes := cBytes ++ x.bytes.drop cBytes.length }).load
          witnessProfile.memoryTarget ⟨⟨0⟩, b, some ⟨0⟩⟩ cBytes.length align'
          witnessProfile.memoryTarget.addressCeiling = some cBytes :=
  cWrites (by simp only [cStepFields, cAfterOp_G1 b, Memory.validPlace,
      decide_eq_true_eq] <;> (letI := pLanguage.typeDecidableEq; with_unfolding_all decide)) (by simp only [cStepFields,
      cAfterOp_G1 b] <;> with_unfolding_all decide)
    (by simp only [cStepFields, cAfterOp_G1 b, Memory.mayInitialize, List.isEmpty_nil, List.contains_nil,
        Bool.not_false, ↓reduceIte] <;> with_unfolding_all decide)
    (by simp only [cStepFields, cAfterOp_G1 b, cOwners, Memory.authorizeWrite, Memory.writeOwnerView,
        cDiscard_G1 b, Memory.ownerView, List.any_nil, List.contains_nil, Bool.not_false, Bool.false_and,
        Bool.or_false, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide)
    (by simp only [cStepFields, cAfterOp_G1 b] <;> with_unfolding_all decide) (by simp only [cStepFields,
        cAfterOp_G1 b, AList.lookup, ↓reduceIte]) (Memory.alloc_of_fits fits)

open ProgWitness (p7) in
theorem cWrites4 {b : Nat} (fits : CFits b) :
    cMem.Writes (language := pLanguage) (cAfterOp (cG1 b)) mP p7 (cStored (cG1 b)) :=
  (cWritten4 fits).1

open ProgWitness (p7) in
theorem cWrites4' : cRV.metaView.Writes (language := pLanguage) (cAfterOp cG1') mP p7 (cStored cG1') :=
  (cWrites (by simp only [cStepFields, cAfterOp_G1', Memory.validPlace,
      decide_eq_true_eq] <;> (letI := pLanguage.typeDecidableEq; with_unfolding_all decide)) (by simp only [cStepFields,
      cAfterOp_G1'] <;> with_unfolding_all decide)
    (by simp only [cStepFields, cAfterOp_G1', Memory.mayInitialize, List.isEmpty_nil, List.contains_nil,
        Bool.not_false, ↓reduceIte] <;> with_unfolding_all decide)
    (by simp only [cStepFields, cAfterOp_G1', cOwners, Memory.authorizeWrite, Memory.writeOwnerView,
        cDiscard_G1', Memory.ownerView, List.any_nil, List.contains_nil, Bool.not_false, Bool.false_and,
        Bool.true_or, Bool.or_false, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide)
    (by simp only [cStepFields, cAfterOp_G1'] <;> with_unfolding_all decide) (by simp only [cStepFields,
        cAfterOp_G1', AList.lookup, ↓reduceIte]) (Memory.alloc_of_fits cFits16)).1

open ProgWitness (p7) in
theorem cM4 {b : Nat} (fits : CFits b) : cMem.StepWith (language := pLanguage) (cCh1 b) (cG1 b) (cG2 b) := by
  unfold Memory.StepWith
  simp only [show (cG1 b).resourceExhausted = false by simp only [cStepFields] <;> with_unfolding_all decide,
      Bool.false_eq_true, ↓reduceIte]
  refine ⟨fB0, by simp only [cStepFields, Memory.blockAt] <;> exact cBlockF0, ?_⟩
  rw [show (cG1 b).instruction = 1 by simp only [cStepFields] <;> with_unfolding_all decide]
  exact ⟨[], cG1 b, [], p7, [], _, cStored (cG1 b), rfl, rfl, rfl, rfl,
    ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ⟨rfl, cWrites4 fits⟩, rfl⟩

open ProgWitness (p7) in
theorem cT4 : cRV.StepWith (language := pLanguage) (cCh1 16) cG1' cG2' := by
  unfold SpikeRegView.StepWith
  simp only [show cG1'.resourceExhausted = false from rfl, Bool.false_eq_true, ↓reduceIte]
  refine ⟨fSBody.map (decodeRegOp 1), cBlkF 0, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show cG1'.instruction = 1 by with_unfolding_all rfl]
  exact ⟨[], cG1', [], p7, [], _, cStored cG1', rfl, rfl, rfl, rfl,
    ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl,
    .cons (pl := none) (by with_unfolding_all exact ⟨rfl, rfl⟩) cWrites4' (.nil _), rfl⟩

theorem cSrc3 {b : Nat} (fits : CFits b) : CSrc (cG1 b) := cSrc2.step (cM3 fits)
theorem cSteps4 : Steps (cRV.Step (language := pLanguage)) cQ0 cG2' :=
  .cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, cT2⟩) (.cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, cT3⟩)
    (.cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, cT4⟩) (.nil _)))

theorem cRel4 : ∃ rho stk, ProgRel (language := pLanguage) cMem cSSA cP rho [] [] stk (cG2 16) cG2' := by
  obtain ⟨rho, stk, hR⟩ := cRel3
  have hL := cLift hR (cSrc3 cFits16) cSteps3 ⟨_, Memory.step_iff_stepWith.mpr ⟨_, cM4 cFits16⟩⟩
    (plan := ⟨.matched, 0, 0⟩) (by with_unfolding_all rfl)
  exact hL.matched_land (Q := cSSA.Forced) (Q' := cSSA.Forced) cLayoutsWF (cSrc3 cFits16).wf.matSized (.refl _) cT4
    (by with_unfolding_all rfl) (.refl _) (cM4 cFits16)
/-! ### `begin y` stutters, `y := seven()` renames `y` to the register `v0` -/

/-- Source, after `begin y` (virtual: only `live` changes). -/
abbrev cG3 (b : Nat) : MemoryRegisters pLanguage witnessProfile := MemoryRegisters.advance { (cG2 b) with live := ⟨1⟩ :: (cG2 b).live }

/-- `seven()` from `cG3 b` addresses nothing. -/
theorem cAfterOp_G3 (b : Nat) : cAfterOp (cG3 b) = cG3 b :=
  cAfterOp_eq (by simp only [cStepFields, cAfterOp_G1 b, List.contains_nil, List.filter_nil,
      Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide) (by simp only [cStepFields,
      cAfterOp_G1 b] <;> with_unfolding_all decide)

theorem cM5 {b : Nat} : cMem.StepWith (language := pLanguage) cC (cG2 b) (cG3 b) := by
  unfold Memory.StepWith
  simp only [show (cG3 b).resourceExhausted = false by simp only [cStepFields,
      cAfterOp_G1 b] <;> with_unfolding_all decide, Bool.false_eq_true,
    ↓reduceIte]
  refine ⟨fB0, by simp only [cStepFields, cAfterOp_G1 b, Memory.blockAt, List.contains_nil, List.filter_nil,
      Bool.false_eq_true, ↓reduceIte] <;> exact cBlockF0, ?_⟩
  rw [show (cG2 b).instruction = 2 by simp only [cStepFields, cAfterOp_G1 b, List.contains_nil,
      List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide]
  refine ⟨rfl, ?_⟩
  simp only [Bool.false_eq_true, ↓reduceIte]
  exact ⟨none, _, rfl, ⟨by simp only [cStepFields, cAfterOp_G1 b, List.contains_nil, List.filter_nil,
      Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide, Or.inl ⟨by simp only [cStepFields,
      cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
      ↓reduceIte] <;> with_unfolding_all decide, rfl, rfl⟩⟩, rfl⟩

theorem cSrc4 {b : Nat} (fits : CFits b) : CSrc (cG2 b) := (cSrc3 fits).step (cM4 fits)

theorem cRel5 : ∃ rho stk, ProgRel (language := pLanguage) cMem cSSA cP rho [] [] stk (cG3 16) cG2' := by
  obtain ⟨rho, stk, hR⟩ := cRel4
  have h5 : ∃ rho', ProgRel (language := pLanguage) cMem cSSA cP rho' [] [] stk (cG3 16) cG2' := (cLift hR (cSrc4 cFits16) cSteps4 ⟨_, Memory.step_iff_stepWith.mpr ⟨_, (cM5 (b := 16))⟩⟩
    (plan := ⟨.stutter, 0, 0⟩) (by with_unfolding_all rfl)).stutter_land (Q := cSSA.Forced)
    cLayoutsWF (cSrc4 cFits16).wf.matSized (.refl _) (cM5 (b := 16))
  obtain ⟨rho', hR'⟩ := h5
  exact ⟨rho', stk, hR'⟩

open ProgWitness (p7) in
/-- `seven`'s answer at `y := seven()` from `cG3 b`; at `b = 16` the target fixes it at `cG2'`. -/
def cCh2 (b : Nat) : StepChoice pLanguage :=
  ⟨[], some (p7, [], Memory.operationStore (Memory.prepareAddresses (cG3 b) []) false)⟩

/-- Source, after `y := seven()`: `y` holds `7`. -/
abbrev cG4 (b : Nat) : MemoryRegisters pLanguage witnessProfile :=
  { (cVWrite (cAfterOp (cG3 b)) ⟨1⟩).advance with effects := (cVWrite (cAfterOp (cG3 b)) ⟨1⟩).effects ++ [] }

/-- Target, at `v0 := seven()`: the register's root `1 + 0` is begun, then written. -/
abbrev cStartR : MemoryRegisters pLanguage witnessProfile :=
  { cAfterOp cG2' with live := ⟨1⟩ :: (cAfterOp cG2').live }
abbrev cG4' : MemoryRegisters pLanguage witnessProfile :=
  { (cVWrite cStartR ⟨1⟩).advance with effects := (cVWrite cStartR ⟨1⟩).effects ++ [] }

open ProgWitness (p7) in
theorem cM6 {b : Nat} : cMem.StepWith (language := pLanguage) (cCh2 b) (cG3 b) (cG4 b) := by
  unfold Memory.StepWith
  simp only [show (cG3 b).resourceExhausted = false by simp only [cStepFields,
      cAfterOp_G1 b] <;> with_unfolding_all decide, Bool.false_eq_true,
    ↓reduceIte]
  refine ⟨fB0, by simp only [cStepFields, cAfterOp_G1 b, Memory.blockAt, List.contains_nil, List.filter_nil,
      Bool.false_eq_true, ↓reduceIte] <;> exact cBlockF0, ?_⟩
  rw [show (cG3 b).instruction = 3 by simp only [cStepFields, cAfterOp_G1 b, List.contains_nil,
      List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide]
  exact ⟨[], (cG3 b), [], p7, [], _, cVWrite (cAfterOp (cG3 b)) ⟨1⟩, rfl, rfl, rfl, rfl,
    ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl,
    ⟨rfl, mem_write_virtual_only (language := pLanguage) (lang := witnessLowering) (mem := cMem)
      (q := cAfterOp (cG3 b)) (ty := u8) (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b,
          List.contains_nil, List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide)
      (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil,
          Bool.false_eq_true,
          ↓reduceIte] <;> (letI := pLanguage.typeDecidableEq; with_unfolding_all decide)) (by simp only [cStepFields,
          cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
          ↓reduceIte] <;> with_unfolding_all decide) rfl
      (fun _ h => absurd h (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.not_mem_nil,
          List.contains_nil, List.filter_nil, Bool.false_eq_true, not_false_eq_true, ↓reduceIte]))
      (by simp only [cStepFields, cAfterOp_G3 b, cOwn_G1 b] <;> with_unfolding_all decide)
      (fun h => absurd h (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil,
          List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide)) _⟩, rfl⟩

open ProgWitness (p7) in
theorem cT6 : cRV.StepWith (language := pLanguage) (cCh2 16) cG2' cG4' := by
  unfold SpikeRegView.StepWith
  rw [show cG2'.resourceExhausted = false by with_unfolding_all rfl,
    show cG4'.resourceExhausted = false by with_unfolding_all rfl]
  simp only [Bool.false_eq_true, ↓reduceIte]
  refine ⟨fSBody.map (decodeRegOp 1), cBlkF 0, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show cG2'.instruction = 2 by with_unfolding_all rfl]
  refine ⟨[], cG2', [], p7, [], _, cVWrite cStartR ⟨1⟩, rfl, rfl, rfl, rfl,
    ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, .cons (pl := none) (started := cStartR) ?_ ?_ (.nil _), rfl⟩
  · show (if (cAfterOp cG2').live.contains ⟨1⟩ then _ else _)
    rw [show (cAfterOp cG2').live.contains ⟨1⟩ = false by with_unfolding_all decide]
    exact ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl, rfl⟩⟩
  · exact mem_write_virtual_only (mem := cRV.metaView) (ty := u8) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all decide) rfl (fun _ h => absurd h (by with_unfolding_all exact List.not_mem_nil))
      (by with_unfolding_all decide) (fun h => absurd h (by with_unfolding_all decide)) _

theorem cSrc5 {b : Nat} (fits : CFits b) : CSrc (cG3 b) := (cSrc4 fits).step cM5
theorem cSteps6 : Steps (cRV.Step (language := pLanguage)) cQ0 cG4' :=
  .cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, cT2⟩) (.cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, cT3⟩)
    (.cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, cT4⟩) (.cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, cT6⟩)
      (.nil _))))

/-- **At the end of `f`'s `B0` the two runs are related again**, after `y` was renamed to `v0`. -/
theorem cRel6 : ∃ rho stk, ProgRel (language := pLanguage) cMem cSSA cP rho [] [] stk (cG4 16) cG4' := by
  obtain ⟨rho, stk, hR⟩ := cRel5
  have hL := cLift hR (cSrc5 cFits16) cSteps4 ⟨_, Memory.step_iff_stepWith.mpr ⟨_, (cM6 (b := 16))⟩⟩
    (plan := ⟨.matched, 0, 0⟩) (by with_unfolding_all rfl)
  exact hL.matched_land (Q := cSSA.Forced) (Q' := cSSA.Forced) cLayoutsWF (cSrc5 cFits16).wf.matSized (.refl _) cT6
    (by with_unfolding_all rfl) (.refl _) (cM6 (b := 16))

/-! ### `f`'s edge `B0 → B1(copy m)`: the lift's own prefix, the matched transfer, the register jump

The target's forced prefix (the entry jump into `S`, the load of `m` into `v1`, the capture jump
into `C`) is the run the lift carries (`LiftStep.matched_inv`, from `EdgeRenaming.prefix_forcedRun`):
each concrete target step only advances it (`ForcedRun.next`), and its end is the lift's matched
point (`ForcedRun.zero`). No determinism is proved here. -/

theorem cSrc6 {b : Nat} (fits : CFits b) : CSrc (cG4 b) := (cSrc5 fits).step cM6

/-- Source, at `B1`'s entry: `z` (root `2`) begun. -/
abbrev cH0b (b : Nat) : MemoryRegisters pLanguage witnessProfile :=
  { (cG4 b) with block := ⟨1⟩, instruction := 0, live := ⟨2⟩ :: (cG4 b).live }
/-- Source, at `B1`'s entry: `z` holds `7`. -/
abbrev cH0 (b : Nat) : MemoryRegisters pLanguage witnessProfile := cVWrite (cH0b b) ⟨2⟩

/-- Target, at `S`'s entry. -/
abbrev cS' : MemoryRegisters pLanguage witnessProfile := { cG4' with block := ⟨2⟩, instruction := 0 }
/-- Target, after `v1 <- load copy m` (register root `1 + 1`). -/
abbrev cL' : MemoryRegisters pLanguage witnessProfile :=
  (cVWrite { cS' with live := ⟨2⟩ :: cS'.live } ⟨2⟩).advance
/-- Target, at `C`'s entry: `v2` (root `1 + 2`) holds `7`. -/
abbrev cCb' : MemoryRegisters pLanguage witnessProfile :=
  { cL' with block := ⟨3⟩, instruction := 0, live := ⟨3⟩ :: cL'.live }
abbrev cC' : MemoryRegisters pLanguage witnessProfile := cVWrite cCb' ⟨3⟩
/-- Target, after `C`'s synthetic transfer (no materialized parameter). -/
abbrev cX' : MemoryRegisters pLanguage witnessProfile := cC'.advance
/-- Target, at `T = B1`'s entry: `v3` (root `1 + 3`) holds `7`. -/
abbrev cTb' : MemoryRegisters pLanguage witnessProfile :=
  { cX' with block := ⟨1⟩, instruction := 0, live := ⟨4⟩ :: cX'.live }
abbrev cT' : MemoryRegisters pLanguage witnessProfile := cVWrite cTb' ⟨4⟩

open ProgWitness (p7) in
/-- **The jump reads `m`'s byte back at `b`** (`Memory.readValue_copy_of_load` over the store of
`cWritten4`): the bytes are read at the base the allocator chose, never at a fixed one. -/
theorem cReadM {b : Nat} (fits : CFits b) :
    cMem.readOperands (language := pLanguage) fArgs.memoryReads (cG4 b) = some ([p7], cG4 b) := by
  have load := (cWritten4 fits).2 1 (Nat.one_dvd _)
  rw [show (cAfterOp (cG1 b)).bytes = (cG1 b).bytes by rw [cAfterOp_G1]] at load
  have h := Memory.readValue_copy_of_load (language := pLanguage) (lang := witnessLowering) (memory := cMem)
    (st := cG4 b) (place := mP) (value := p7) (bs := cBytes) (range := ⟨⟨⟨0⟩, b, some ⟨0⟩⟩, 1, 1⟩) rfl
    (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, cOwn_G1 b, Memory.ownerView, List.contains_nil,
        List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide)
    (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, Memory.initializedAt, List.any_nil,
        List.contains_nil, List.filter_nil, Bool.not_false, Bool.false_eq_true,
        ↓reduceIte] <;> with_unfolding_all decide)
    (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, Memory.validPlace, List.contains_nil,
        List.filter_nil, Bool.false_eq_true, decide_eq_true_eq,
        ↓reduceIte] <;> (letI := pLanguage.typeDecidableEq; with_unfolding_all decide)) (by simp only [cStepFields,
        cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
        ↓reduceIte] <;> with_unfolding_all decide) rfl
    (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, Memory.zeroRoot, List.contains_nil,
        List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide)
    (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, Memory.rangeAt, AList.lookup, bind,
        Option.bind, pure, List.isEmpty_nil, List.contains_nil, List.filter_nil, Bool.false_eq_true,
        ↓reduceIte])
    (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b]; exact load) (cBack _ _)
  show cMem.readOperands (language := pLanguage) [⟨u8, .copy mP⟩] (cG4 b) = _
  simp only [Memory.readOperands]
  erw [h]
  rfl

open ProgWitness (p7) in
theorem cM7 {b : Nat} (fits : CFits b) : cMem.StepWith (language := pLanguage) cC (cG4 b) (cH0 b) := by
  unfold Memory.StepWith
  simp only [show (cH0 b).resourceExhausted = false by simp only [cStepFields, cAfterOp_G3 b,
      cAfterOp_G1 b] <;> with_unfolding_all decide, Bool.false_eq_true, ↓reduceIte]
  refine ⟨fB0, by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, Memory.blockAt, List.contains_nil,
      List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> exact cBlockF0, ?_⟩
  rw [show (cG4 b).instruction = 4 by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b,
      List.contains_nil, List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide]
  refine ⟨rfl, rfl, [p7], (cG4 b), fB1, cReadM fits, by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b,
      Memory.blockAt, List.contains_nil, List.filter_nil, Bool.false_eq_true,
      ↓reduceIte] <;> exact cBlockF1, rfl, ?_⟩
  refine .cons (pl := none) (started := (cH0b b)) ?_ ?_ (.nil _)
  · show (if ({ (cG4 b) with block := ⟨1⟩, instruction := 0 } : MemoryRegisters pLanguage witnessProfile).live.contains ⟨2⟩ then _ else _)
    rw [show ({ (cG4 b) with block := ⟨1⟩, instruction := 0 } : MemoryRegisters pLanguage witnessProfile).live.contains ⟨2⟩ = false by
      simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil,
          Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide]
    exact ⟨by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil,
        Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide, Or.inl ⟨by simp only [cStepFields,
        cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
        ↓reduceIte] <;> with_unfolding_all decide, rfl, rfl⟩⟩
  · exact mem_write_virtual_only (language := pLanguage) (lang := witnessLowering) (mem := cMem) (q := cH0b b)
      (ty := u8) (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil,
          List.filter_nil, Bool.false_eq_true,
          ↓reduceIte] <;> with_unfolding_all decide) (by simp only [cStepFields, cAfterOp_G3 b,
          cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
          ↓reduceIte] <;> (letI := pLanguage.typeDecidableEq; with_unfolding_all decide)) (by simp only [cStepFields,
          cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
          ↓reduceIte] <;> with_unfolding_all decide) rfl
      (fun _ h => absurd h (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.not_mem_nil,
          List.contains_nil, List.filter_nil, Bool.false_eq_true, not_false_eq_true,
          ↓reduceIte])) (by simp only [cStepFields, cAfterOp_G3 b, cOwn_G1 b] <;> with_unfolding_all decide)
      (fun h => absurd h (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil,
          List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide)) _

theorem cT7 : cRV.StepWith (language := pLanguage) cC cG4' cS' := by
  unfold SpikeRegView.StepWith
  rw [show cG4'.resourceExhausted = false by with_unfolding_all rfl]
  simp only [Bool.false_eq_true, ↓reduceIte]
  refine ⟨fSBody.map (decodeRegOp 1), cBlkF 0, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show cG4'.instruction = 3 by with_unfolding_all rfl]
  with_unfolding_all exact ⟨rfl, rfl, [], cG4', cBlkF 2, by with_unfolding_all rfl, by with_unfolding_all rfl,
    by with_unfolding_all rfl, by with_unfolding_all exact .nil _⟩

open ProgWitness (p7) in
theorem cT8 : cRV.StepWith (language := pLanguage) cC cS' cL' := by
  unfold SpikeRegView.StepWith
  rw [show cS'.resourceExhausted = false by with_unfolding_all rfl,
    show cL'.resourceExhausted = false by with_unfolding_all rfl]
  simp only [Bool.false_eq_true, ↓reduceIte]
  refine ⟨fLoads.map (decodeRegOp 1), cBlkF 2, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show cS'.instruction = 0 by with_unfolding_all rfl]
  refine ⟨rfl, p7, cS', _, by with_unfolding_all rfl,
    .cons (pl := none) (started := { cS' with live := ⟨2⟩ :: cS'.live }) ?_ ?_ (.nil _), rfl⟩
  · show (if cS'.live.contains ⟨2⟩ then _ else _)
    rw [show cS'.live.contains ⟨2⟩ = false by with_unfolding_all decide]
    exact ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl, rfl⟩⟩
  · exact mem_write_virtual_only (mem := cRV.metaView) (ty := u8) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all decide) rfl (fun _ h => absurd h (by with_unfolding_all exact List.not_mem_nil))
      (by with_unfolding_all decide) (fun h => absurd h (by with_unfolding_all decide)) _

open ProgWitness (p7) in
theorem cT9 : cRV.StepWith (language := pLanguage) cC cL' cC' := by
  unfold SpikeRegView.StepWith
  rw [show cL'.resourceExhausted = false by with_unfolding_all rfl,
    show cC'.resourceExhausted = false by with_unfolding_all rfl]
  simp only [Bool.false_eq_true, ↓reduceIte]
  refine ⟨fLoads.map (decodeRegOp 1), cBlkF 2, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show cL'.instruction = 1 by with_unfolding_all rfl]
  with_unfolding_all refine ⟨rfl, rfl, [p7], cL', cBlkF 3, by with_unfolding_all rfl, by with_unfolding_all rfl,
    by with_unfolding_all rfl, .cons (pl := none) (started := cCb') ?_ ?_ (.nil _)⟩
  · show (if ({ cL' with block := ⟨3⟩, instruction := 0 } : MemoryRegisters pLanguage witnessProfile).live.contains ⟨3⟩ then _ else _)
    rw [show ({ cL' with block := ⟨3⟩, instruction := 0 } : MemoryRegisters pLanguage witnessProfile).live.contains ⟨3⟩ = false by
      with_unfolding_all decide]
    exact ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl, rfl⟩⟩
  · exact mem_write_virtual_only (mem := cRV.metaView) (ty := u8) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all decide) rfl (fun _ h => absurd h (by with_unfolding_all exact List.not_mem_nil))
      (by with_unfolding_all decide) (fun h => absurd h (by with_unfolding_all decide)) _

theorem cT10 : cRV.StepWith (language := pLanguage) cC cC' cX' := by
  unfold SpikeRegView.StepWith
  rw [show cC'.resourceExhausted = false by with_unfolding_all rfl,
    show cX'.resourceExhausted = false by with_unfolding_all rfl]
  simp only [Bool.false_eq_true, ↓reduceIte]
  refine ⟨[decodeRegOp 1 (.synthetic cSite (.transfer [] []))], cBlkF 3, by with_unfolding_all rfl,
    by with_unfolding_all rfl, ?_⟩
  rw [show cC'.instruction = 0 by with_unfolding_all rfl]
  exact ⟨rfl, [], cC', cC', by with_unfolding_all rfl, rfl, .nil _, rfl⟩

open ProgWitness (p7) in
theorem cT11 : cRV.StepWith (language := pLanguage) cC cX' cT' := by
  unfold SpikeRegView.StepWith
  rw [show cX'.resourceExhausted = false by with_unfolding_all rfl,
    show cT'.resourceExhausted = false by with_unfolding_all rfl]
  simp only [Bool.false_eq_true, ↓reduceIte]
  refine ⟨[decodeRegOp 1 (.synthetic cSite (.transfer [] []))], cBlkF 3, by with_unfolding_all rfl,
    by with_unfolding_all rfl, ?_⟩
  rw [show cX'.instruction = 1 by with_unfolding_all rfl]
  with_unfolding_all refine ⟨rfl, rfl, [p7], cX', cBlkF 1, by with_unfolding_all rfl, by with_unfolding_all rfl,
    by with_unfolding_all rfl, .cons (pl := none) (started := cTb') ?_ ?_ (.nil _)⟩
  · show (if ({ cX' with block := ⟨1⟩, instruction := 0 } : MemoryRegisters pLanguage witnessProfile).live.contains ⟨4⟩ then _ else _)
    rw [show ({ cX' with block := ⟨1⟩, instruction := 0 } : MemoryRegisters pLanguage witnessProfile).live.contains ⟨4⟩ = false by
      with_unfolding_all decide]
    exact ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl, rfl⟩⟩
  · exact mem_write_virtual_only (mem := cRV.metaView) (ty := u8) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all decide) rfl (fun _ h => absurd h (by with_unfolding_all exact List.not_mem_nil))
      (by with_unfolding_all decide) (fun h => absurd h (by with_unfolding_all decide)) _

/-- **The edge lands related at `B1`'s entry.** The lift of the jump (plan: three forced steps,
the matched transfer, one forced step) is applied at the target's own run: the prefix is the
lift's, the transfer fixes the choice (`cC`) and the source's jump at it is the lift's match
(`Memory.StepWith.det`), and the register jump is the landing's forced suffix. -/
theorem cRel7 : ∃ rho stk, ProgRel (language := pLanguage) cMem cSSA cP rho [] [] stk (cH0 16) cT' := by
  obtain ⟨rho, stk, hR⟩ := cRel6
  have hL := cLift hR (cSrc6 cFits16) cSteps6 ⟨_, Memory.step_iff_stepWith.mpr ⟨_, (cM7 cFits16)⟩⟩
    (plan := ⟨.matched, 3, 1⟩) (by with_unfolding_all rfl)
  obtain ⟨q'L, run, -, sim, -⟩ := hL.matched_inv
  have st := fun {a b : MemoryRegisters pLanguage witnessProfile}
    (h : cRV.StepWith (language := pLanguage) cC a b) => SpikeRegView.step_iff_stepWith.mpr ⟨_, h⟩
  cases (((run.next (st cT7)).next (st cT8)).next (st cT9)).zero
  obtain ⟨n, hM, hLand⟩ := sim cC cX' cT10
  cases Memory.StepWith.det (language := pLanguage) cLayoutsWF (cSrc6 cFits16).wf.matSized hM (cM7 cFits16)
  cases hLand with
  | exhausted h => exact absurd h.exhausted' (by with_unfolding_all decide)
  | rel _ run2 hR' => cases (run2.next (st cT11)).zero; exact ⟨_, _, hR'⟩

/-! ### `f`'s `ret z` lands in `main`; `main`'s top-level return agrees

Both sides end the returning frame's live roots in order (`EndLocals`, each step by
`Ends.virtual_at` or `Ends.freed_at`): the source ends `z`, `y` (virtual) and `m` (its block freed),
the target its registers `v3`..`v0` (virtual roots `4..1`) and `m`. The caller's destination `x` is
live in the source's `main` (`begin x`); in the target it is the call's register root `0 + 0`, begun
by the write. -/

open ProgWitness (p7)

/-- Source, `f`'s locals ended: `z`, then `y` (virtual), then `m` (its block freed). -/
abbrev cE1 (b : Nat) : MemoryRegisters pLanguage witnessProfile := endedWith (cH0 b) ⟨2⟩ (cH0 b).bytes
abbrev cE2 (b : Nat) : MemoryRegisters pLanguage witnessProfile := endedWith (cE1 b) ⟨1⟩ (cE1 b).bytes
abbrev cE3 (b : Nat) : MemoryRegisters pLanguage witnessProfile := endedWith (cE2 b) ⟨0⟩ (((cE2 b).bytes.free ⟨0⟩).getD (cE2 b).bytes)

theorem cEnds {b : Nat} : cMem.EndLocals (language := pLanguage) (cH0 b).live (cH0 b) (cE3 b) := by
  rw [show (cH0 b).live = [⟨2⟩, ⟨1⟩, ⟨0⟩] by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b,
      List.contains_nil, List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide]
  refine .cons (Ends.virtual_at (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil,
      List.filter_nil, Bool.false_eq_true,
      ↓reduceIte] <;> with_unfolding_all decide) (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b,
      Memory.canEnd, Memory.endOwnerView, Memory.ownerView, cOwn_G1 b, List.filterMap_nil, List.isEmpty_nil,
      List.contains_nil, List.filter_nil, Bool.not_true, Bool.false_and, Bool.or_false, Bool.false_eq_true,
      ↓reduceIte] <;> with_unfolding_all decide) (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b,
      List.contains_nil, List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide))
    (.cons (Ends.virtual_at (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil,
        List.filter_nil, Bool.false_eq_true,
        ↓reduceIte] <;> with_unfolding_all decide) (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b,
        Memory.canEnd, Memory.endOwnerView, Memory.ownerView, cOwn_G1 b, List.filterMap_nil,
        List.isEmpty_nil, List.contains_nil, List.filter_nil, Bool.not_true, Bool.false_and, Bool.or_false,
        Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide) (by simp only [cStepFields,
        cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
        ↓reduceIte] <;> with_unfolding_all decide))
    (.cons (Ends.freed_at (range := ⟨⟨⟨0⟩, b, some ⟨0⟩⟩, 1, 1⟩) (block := ⟨0⟩) (by simp only [cStepFields,
        cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
        ↓reduceIte] <;> with_unfolding_all decide)
      (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, Memory.canEnd, Memory.endOwnerView,
          Memory.ownerView, cOwn_G1 b, List.filterMap_nil, List.isEmpty_nil, List.contains_nil,
          List.filter_nil, Bool.not_true, Bool.false_and, Bool.or_false, Bool.false_eq_true,
          ↓reduceIte] <;> with_unfolding_all decide) (by simp only [cStepFields, cAfterOp_G3 b,
          cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
          ↓reduceIte] <;> with_unfolding_all decide)
      (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, AList.lookup, AList.erase, PlaceId.mk.injEq,
          Nat.reduceEqDiff, List.contains_nil, List.filter_nil, Bool.false_eq_true, ↓reduceIte]) rfl
      (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, Mem.Memory.free, Mem.Memory.block,
          Mem.Memory.modify, AList.update, AList.lookup, Mem.candidate, Option.getD_some,
          ↓reduceIte])) (.nil _)))


/-- `main`'s saved continuation (the call pushed it): resume after the call, write `x`. -/
abbrev cK : MemoryContinuation pLanguage.operands.Ty pLanguage.operands.Val := ⟨cA1.advance.toMemoryFrame, some ⟨u8, xP⟩⟩

/-- Source, back in `main` after `ret z`: `x` holds `7`. (`cK` is typed at the language's own types,
so the resumed state is well typed without unfolding the lowering.) -/
abbrev cN0 (b : Nat) : MemoryRegisters pLanguage witnessProfile := Memory.ReturnAt.resume cK [] (cE3 b)
abbrev cN (b : Nat) : MemoryRegisters pLanguage witnessProfile := cVWrite (cN0 b) ⟨0⟩

/-- `main`'s entry state moved nothing (a closed fact: no base in it). -/
theorem cQ0_movedFields : cQ0.movedFields = [] := by with_unfolding_all rfl
/-- `main`'s entry state initialized nothing (closed). -/
theorem cQ0_initialized : cQ0.initialized = [] := by with_unfolding_all rfl
theorem cQ0_callers : cQ0.callers = [] := by with_unfolding_all rfl

/-- **`ret z` reads `z`'s value `7`** (virtual: no byte is read). -/
theorem cReadZ {b : Nat} :
    cMem.readOperands (language := pLanguage) [⟨u8, .copy zP⟩] (cH0 b) = some ([p7], cH0 b) := by
  have h : cMem.readValue (language := pLanguage) (cH0 b) (.copy zP) = some (p7, cH0 b) :=
    (Memory.copyRead_iff (language := pLanguage) (lang := witnessLowering) cMem (cH0 b) zP p7 (cH0 b)).mpr
      ⟨rfl, by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, cOwn_G1 b, Memory.ownerView,
          List.contains_nil, List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide,
        (virtual_loadValue_eq (language := pLanguage) (lang := witnessLowering) (memory := cMem) (state := cH0 b)
          (ty := u8) (r := ⟨2⟩) (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil,
              List.filter_nil, Bool.false_eq_true,
              ↓reduceIte] <;> with_unfolding_all decide) (by simp only [cStepFields, cAfterOp_G3 b,
              cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
              ↓reduceIte] <;> (letI := pLanguage.typeDecidableEq; with_unfolding_all decide))
          (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil,
              Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide) (by simp only [cStepFields,
              cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
              ↓reduceIte] <;> with_unfolding_all decide)
          (fun _ h => absurd h (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.not_mem_nil,
              List.contains_nil, List.filter_nil, Bool.false_eq_true, not_false_eq_true, ↓reduceIte]))).trans
          (by simp only [cStepFields, AList.lookup, AList.erase, cAfterOp_G3 b, cAfterOp_G1 b,
              List.contains_nil, List.filter_nil, Bool.false_eq_true, ↓reduceIte]), rfl⟩
  simp only [Memory.readOperands, h]
  rfl

theorem cM8 {b : Nat} : cMem.StepWith (language := pLanguage) cC (cH0 b) (cN b) := by
  unfold Memory.StepWith
  simp only [show (cH0 b).resourceExhausted = false by simp only [cStepFields, cAfterOp_G3 b,
      cAfterOp_G1 b] <;> with_unfolding_all decide,
    show (cN b).resourceExhausted = false by simp only [cStepFields] <;> with_unfolding_all decide, Bool.false_eq_true, ↓reduceIte]
  refine ⟨fB1, by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, Memory.blockAt, List.contains_nil,
      List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> exact cBlockF1, ?_⟩
  rw [show (cH0 b).instruction = 0 by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b,
      List.contains_nil, List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide]
  refine ⟨rfl, rfl, cK, [], [p7], (cH0 b), (cE3 b), by simp only [cStepFields, cK, cQ0_callers,
      cAfterOp_G3 b, cAfterOp_G1 b], cReadZ, cEnds, rfl, ?_⟩
  refine .cons (pl := none) (started := (cN0 b)) ?_ ?_ (.nil _)
  · show (if (cN0 b).live.contains ⟨0⟩ then _ else _)
    rw [show (cN0 b).live.contains ⟨0⟩ = true by simp only [cStepFields] <;> with_unfolding_all decide]
    exact ⟨rfl, rfl⟩
  · exact mem_write_virtual_only (language := pLanguage) (lang := witnessLowering) (mem := cMem) (q := cN0 b)
      (ty := u8) (by simp only [cStepFields] <;> with_unfolding_all decide) (by simp only [cStepFields] <;> (letI := pLanguage.typeDecidableEq; with_unfolding_all decide)) (by simp only [cStepFields] <;> with_unfolding_all decide) rfl
      (fun _ h => absurd h (by simp only [cStepFields, cQ0_movedFields, List.not_mem_nil,
          not_false_eq_true])) (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, cOwn_G1 b,
          List.contains_nil, List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide)
      (fun h => absurd h (by simp only [cStepFields] <;> with_unfolding_all decide)) _


/-- Target, `f`'s registers ended (`v3`, `v2`, `v1`, `v0`: virtual roots `4..1`), then `m`. -/
abbrev cE1' : MemoryRegisters pLanguage witnessProfile := endedWith cT' ⟨4⟩ cT'.bytes
abbrev cE2' : MemoryRegisters pLanguage witnessProfile := endedWith cE1' ⟨3⟩ cE1'.bytes
abbrev cE3' : MemoryRegisters pLanguage witnessProfile := endedWith cE2' ⟨2⟩ cE2'.bytes
abbrev cE4' : MemoryRegisters pLanguage witnessProfile := endedWith cE3' ⟨1⟩ cE3'.bytes
abbrev cE5' : MemoryRegisters pLanguage witnessProfile :=
  endedWith cE4' ⟨0⟩ ((cE4'.bytes.free ⟨0⟩).getD cE4'.bytes)

theorem cEnds' : cRV.metaView.EndLocals (language := pLanguage) cT'.live cT' cE5' := by
  rw [show cT'.live = [⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] by with_unfolding_all rfl]
  refine .cons (Ends.virtual_at (by with_unfolding_all decide) (by with_unfolding_all decide) (by with_unfolding_all rfl))
    (.cons (Ends.virtual_at (by with_unfolding_all decide) (by with_unfolding_all decide) (by with_unfolding_all rfl))
    (.cons (Ends.virtual_at (by with_unfolding_all decide) (by with_unfolding_all decide) (by with_unfolding_all rfl))
    (.cons (Ends.virtual_at (by with_unfolding_all decide) (by with_unfolding_all decide) (by with_unfolding_all rfl))
    (.cons (Ends.freed_at (by with_unfolding_all decide) (by with_unfolding_all decide) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl)) (.nil _)))))

abbrev cK' : MemoryContinuation EarlyTy pLanguage.operands.Val := ⟨cQ0.advance.toMemoryFrame, some ⟨u8, xP⟩⟩
abbrev cN0' : MemoryRegisters pLanguage witnessProfile := Memory.ReturnAt.resume cK' [] cE5'
/-- Target, back in `main`: the call's register root `0 + 0` is begun, then written. -/
abbrev cNb' : MemoryRegisters pLanguage witnessProfile := { cN0' with live := ⟨0⟩ :: cN0'.live }
abbrev cN' : MemoryRegisters pLanguage witnessProfile := cVWrite cNb' ⟨0⟩

theorem cT12 : cRV.StepWith (language := pLanguage) cC cT' cN' := by
  unfold SpikeRegView.StepWith
  rw [show cT'.resourceExhausted = false by with_unfolding_all rfl,
    show cN'.resourceExhausted = false by with_unfolding_all rfl]
  simp only [Bool.false_eq_true, ↓reduceIte]
  refine ⟨[], cBlkF 1, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  rw [show cT'.instruction = 0 by with_unfolding_all rfl]
  with_unfolding_all refine ⟨rfl, rfl, cK', [], [p7], cT', cE5', by with_unfolding_all rfl, by with_unfolding_all rfl,
    cEnds', by with_unfolding_all rfl, .cons (pl := none) (started := cNb') ?_ ?_ (.nil _)⟩
  · show (if cN0'.live.contains ⟨0⟩ then _ else _)
    rw [show cN0'.live.contains ⟨0⟩ = false by with_unfolding_all decide]
    exact ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl, rfl⟩⟩
  · exact mem_write_virtual_only (mem := cRV.metaView) (ty := u8) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all decide) rfl (fun _ h => absurd h (by with_unfolding_all exact List.not_mem_nil))
      (by with_unfolding_all decide) (fun h => absurd h (by with_unfolding_all decide)) _


theorem cSrc7 {b : Nat} (fits : CFits b) : CSrc (cH0 b) := (cSrc6 fits).step (cM7 fits)
theorem cSrc8 {b : Nat} (fits : CFits b) : CSrc (cN b) := (cSrc7 fits).step cM8

theorem cSteps11 : Steps (cRV.Step (language := pLanguage)) cQ0 cT' := by
  have st := fun {a b : MemoryRegisters pLanguage witnessProfile} {ch : StepChoice pLanguage}
    (h : cRV.StepWith (language := pLanguage) ch a b) => SpikeRegView.step_iff_stepWith.mpr ⟨_, h⟩
  exact .cons (st cT2) (.cons (st cT3) (.cons (st cT4) (.cons (st cT6) (.cons (st cT7) (.cons (st cT8)
    (.cons (st cT9) (.cons (st cT10) (.cons (st cT11) (.nil _)))))))))

theorem cSteps12 : Steps (cRV.Step (language := pLanguage)) cQ0 cN' :=
  steps_append cSteps11 (.cons (SpikeRegView.step_iff_stepWith.mpr ⟨_, cT12⟩) (.nil _))

/-- **At `f`'s `ret z` the ghost stack holds `main`'s frame** (`ProgRel.ret_stack`: the source has
one caller). -/
theorem cRel7_stack {rho : Rho EarlyTy witnessLowering.literal} {stk : List (SavedFrame witnessLowering)}
    (hR : ProgRel (language := pLanguage) cMem cSSA cP rho [] [] stk (cH0 16) cT') : ∃ s stk', stk = s :: stk' :=
  hR.ret_stack (c := cK) (cs := []) (by with_unfolding_all rfl)

/-- **The return lands related in `main`**, under the empty ghost stack. The lift of `ret z` (plan:
matched, no forced steps) is applied at the target's own return (`cT12`), the source's return at
the same choice is pinned by per-choice determinism (`LiftStep.matched_land`), and the source has no
caller left, so the ghost stack is empty. -/
theorem cRel8 : ∃ rho, ProgRel (language := pLanguage) cMem cSSA cP rho [] [] [] (cN 16) cN' := by
  obtain ⟨rho, stk, hR⟩ := cRel7
  have hL := cLift hR (cSrc7 cFits16) cSteps11 ⟨_, Memory.step_iff_stepWith.mpr ⟨_, (cM8 (b := 16))⟩⟩
    (plan := ⟨.matched, 0, 0⟩) (by with_unfolding_all rfl)
  obtain ⟨rho', stk', hR'⟩ := hL.matched_land (Q := cSSA.Forced) (Q' := cSSA.Forced) (q'L := cT') (qT := cN') (qR := cN') (n := (cN 16)) (ch := cC) cLayoutsWF
    (cSrc7 cFits16).wf.matSized (.refl _) cT12 (show cN'.resourceExhausted = false by with_unfolding_all rfl) (.refl _) (cM8 (b := 16))
  cases hR'.stack_nil (show (cN 16).callers = [] by with_unfolding_all rfl)
  exact ⟨rho', hR'⟩

/-- **`main`'s top-level return agrees.** The source at `ret x` observes the return of `7` (by
computation), and the register view at the related state observes the same outcome
(`terminalObservation_returned_agree`). -/
theorem cObs : ∃ status,
    cMem.terminalObservation (language := pLanguage) (cN 16) = some (.returned status ByteArray.empty) ∧
      cRV.terminalObservation (language := pLanguage) cN' = some (.returned status ByteArray.empty) := by
  obtain ⟨status, hObs⟩ : ∃ status, cMem.terminalObservation (language := pLanguage) (cN 16) =
      some (.returned status ByteArray.empty) := ⟨_, by with_unfolding_all rfl⟩
  refine ⟨status, hObs, ?_⟩
  obtain ⟨rho, hR⟩ := cRel8
  exact terminalObservation_returned_agree cP cFormed hR (srcM := mBlk) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl ⟨by with_unfolding_all rfl, by with_unfolding_all rfl,
      by with_unfolding_all decide, by with_unfolding_all decide, rfl⟩ (cSrc8 cFits16).wf (cReach cSteps12).1 hObs

end CallWitness
end Concrete.Memory.SSARenamingSpike
