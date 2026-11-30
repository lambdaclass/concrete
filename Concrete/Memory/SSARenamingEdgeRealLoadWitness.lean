import Concrete.Memory.SSARenamingEdgeLoadWitness
import Concrete.Memory.SSARenamingEdgeClause

/-!
# A real-load edge meeting the `RenamingOf` edge clause (IR1 spike, unsealed; non-vacuity)

The edge `B → T(m, x)` of `SSARenamingEdgeLoadWitness`, now with the `Memory` source block `B`
jumping to `T` with the arguments `copy s, 7` (`s` a materialized root, `m` a materialized and
`x` a virtual parameter), and the lowered program in the split shape the edge clause audits:

- `B` jumps to the split block `S = ⟨2⟩`;
- `S`'s body is the argument's one synthetic load `v9 ← load copy s`, and it jumps to the capture
  block `C = ⟨3⟩` with `v9, 7`;
- `C` captures both into its parameters `v6, v7`, transfers `v6` into `m`, and jumps to `T` with
  `v7` into `T`'s header register `v8` for `x`.

- `lEdge`: the edge meets `EdgeRenaming` with a nonempty load list;
- `lLoadsWF`: so `EdgeRenaming.loadsWellFormed` derives the loads' well-formedness on a real load
  (its premise is not vacuous).
-/

namespace Concrete.Memory.SSARenamingSpike
namespace EdgeRealLoadWitness
open EdgeWitness (u8 eTerm eSTerm)
open EdgeLoadWitness (eArgs eSArgs eSite eLoads)
open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

/-- The source program: `EdgeLoadWitness.eMem`, with `B` jumping to `T` with `copy s, 7`. -/
def lMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩)]
  functions := [(witnessFn,
    [(⟨0⟩, u8), (⟨1⟩, u8), (⟨2⟩, u8), (⟨3⟩, u8)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .jump ⟨⟨1⟩, eArgs.memoryReads⟩, []⟩,
      ⟨⟨1⟩, [⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩, ⟨u8, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩], [], eTerm, []⟩]⟩)]
  layouts := [(witnessFn, [(⟨1⟩, ⟨1, 1, .nil⟩), (⟨3⟩, ⟨0, 1, .nil⟩)])]
  storage := [(witnessFn,
    [(⟨0⟩, .virtual), (⟨1⟩, .materialized), (⟨2⟩, .virtual), (⟨3⟩, .materialized)])]
  mutableLocals := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

/-- The edge's slots: `m` materialized (capture `v6`), `x` virtual (capture `v7`). -/
def lSlots : List (EdgeSlot EarlyTy Unit) := [.mat u8 ⟨⟨1⟩, []⟩ ⟨6⟩ (), .virt u8 ⟨2⟩ ⟨7⟩ ()]

def lSite : CFGSite := .jumpEdge witnessFn ⟨2⟩ ⟨3⟩

/-- The lowered program in the split shape (base `4`: two materialized locals). -/
def lSSA : SpikeSSA witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩)]
  functions := [(witnessFn, [(⟨1⟩, u8), (⟨3⟩, u8)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .jump ⟨⟨2⟩, []⟩, []⟩,
      ⟨⟨1⟩, [⟨u8, ⟨8⟩⟩], [], eSTerm, []⟩,
      ⟨⟨2⟩, [], eLoads, .jump ⟨⟨3⟩, [⟨u8, .value ⟨9⟩⟩, ⟨u8, .literal ⟨[7]⟩⟩]⟩, []⟩,
      ⟨⟨3⟩, [⟨u8, ⟨6⟩⟩, ⟨u8, ⟨7⟩⟩], [.synthetic lSite (.transfer [⟨u8, ⟨⟨1⟩, []⟩⟩] [⟨u8, .value ⟨6⟩⟩])],
        .jump ⟨⟨1⟩, [⟨u8, .value ⟨7⟩⟩]⟩, []⟩]⟩)]
  layouts := [(witnessFn, [(⟨1⟩, ⟨1, 1, .nil⟩), (⟨3⟩, ⟨0, 1, .nil⟩)])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

theorem lFormed : SpikeSSA.Formed (language := r2Language) lSSA :=
  SpikeSSA.Formed.of_decide (language := r2Language) lSSA (by decide)

abbrev lRV : SpikeRegView witnessLowering witnessProfile := lSSA.regView (language := r2Language)

theorem lBase : lSSA.baseOf (language := r2Language) witnessFn = 4 := by decide

def lBlk (i : Nat) : MemoryBlock witnessLowering :=
  (lRV.metaView.functions.head?.map fun f => f.2.2.blocks[i]?).join.getD ⟨⟨0⟩, [], [], .ret none, []⟩
def lMemT : MemoryBlock witnessLowering :=
  (lMem.functions.head?.map fun f => f.2.2.blocks[1]?).join.getD ⟨⟨0⟩, [], [], .ret none, []⟩

/-- Nothing is renamed at the end of `B`. -/
def lRho : Rho EarlyTy witnessLowering.literal := fun _ => none

/-- `T`'s entry map: `x` is its header register `v8`. -/
def lEntry : Rho EarlyTy witnessLowering.literal := fun p =>
  if p = ⟨2⟩ then some ⟨u8, .value ⟨8⟩⟩ else none

/-- **The real-load edge meets the edge clause.** -/
theorem lEdge :
    EdgeRenaming (language := r2Language) lMem lRV 4 witnessFn eSite lEntry ⟨1⟩ ⟨2⟩ ⟨3⟩ eArgs eLoads eSArgs
      lRho lRho lSlots [8] [] (lBlk 2) (lBlk 3) (lBlk 1) lMemT where
  argsRename := .cons (ReadRenames.materializedLoad .copy ⟨⟨3⟩, []⟩ ⟨9⟩)
    (.cons (ReadRenames.literal ⟨[7]⟩) .nil)
  loadsFresh := fun _ _ _ h => nomatch h
  tysEq := rfl
  blockOfM := by with_unfolding_all rfl
  paramsM := rfl
  blockOfS := by with_unfolding_all rfl
  paramsS := by with_unfolding_all rfl
  bodyS := by with_unfolding_all rfl
  endS := by with_unfolding_all rfl
  blockOfC := by with_unfolding_all rfl
  paramsC := by with_unfolding_all rfl
  bodyC := ⟨lSite, by with_unfolding_all rfl⟩
  endC := by with_unfolding_all rfl
  blockOfT := by with_unfolding_all rfl
  paramsT := by with_unfolding_all rfl
  psLen := by decide
  capFresh := fun _ _ _ _ h => nomatch h
  carriedIncoming := fun _ hk => nomatch hk
  carriedVirtual := fun _ hk => nomatch hk
  carriedNotParam := fun _ hk => nomatch hk
  carriedRho := fun _ hk => nomatch hk
  carriedLitCopy := fun _ hk => nomatch hk
  xNodup := by decide
  pc := by decide
  nonInterfering := fun _ _ _ h => nomatch h
  entryAt := by
    intro j hj
    simp only [edgeJumps, lSlots, EdgeSlot.jumps, List.map_nil, List.append_nil, List.mem_cons,
      List.not_mem_nil, or_false] at hj
    subst hj; rfl
  keepLinear := fun _ _ _ h => nomatch h
  agree := by
    intro z e hz h
    unfold lEntry at h
    split at h
    · rename_i hp; subst hp; exact absurd (by decide) hz
    · cases h

/-- **Non-vacuity of `EdgeRenaming.loadsWellFormed`**: on the real-load edge the derived
well-formedness covers a nonempty load list. -/
theorem lLoadsWF :
    eLoads ≠ [] ∧ LoadsWellFormed (language := r2Language) lMem lRV witnessFn 4 lRho eLoads [] :=
  ⟨by simp [eLoads], lEdge.loadsWellFormed lFormed lBase (by
    intro p hp
    simp [eArgs, Args.promotionPlaces, MemoryRead.promotionPlaces] at hp
    subst hp; rfl)⟩

end EdgeRealLoadWitness
end Concrete.Memory.SSARenamingSpike
