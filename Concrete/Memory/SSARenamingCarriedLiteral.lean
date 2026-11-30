import Concrete.Memory.SSARenamingCarriedEdge
import Concrete.Memory.SSARenamingEdgeWitness

/-!
# A literal-carried root (IR1 spike, unsealed; gap 4)

A carried root's source at the capture jump is an `SSARead`, so a root that a predecessor binds
to a literal is passed as a literal header argument. This file runs the capture split of
`capture_carried_split` on a concrete edge whose carried root `x0` (a `u8`, so `Copy`) is held
as the literal `5` at the source:

- `Memory` is in `eQ` (`x0 = 5`, initialized), the `RegView` holds no register (`eQL'`), and
  `rho` maps `x0` to the literal `⟨[5]⟩` (`litRho`);
- the capture jump `S = 2 → C = 3` reads the argument literal `7` into capture register 10, and
  the carried literal `5` into capture register 11;
- after it, `R` holds with `x0` re-pointed to register 11, which now holds `5`.

If every predecessor binds the root to the same literal, the root is not carried: the target's
entry `rho` maps it to the literal, and the edge clause's agreement condition holds edge by edge.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace CarriedLiteral
open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface
open EdgeWitness

/-- `x0` is held as the literal `5`. -/
def litRho : Rho EarlyTy witnessLowering.literal :=
  fun p => if p = ⟨0⟩ then some ⟨u8, .literal ⟨[5]⟩⟩ else none

/-- The `RegView` state: no register is live. -/
def eQL' : MemoryRegisters r2Language witnessProfile :=
  ⟨⟨witnessFn, ⟨0⟩, 0, [], [], [], [], [], [], []⟩, Mem.Memory.empty, [], [], {}, 0, false⟩

theorem litR0 : R (language := r2Language) eMem eRV r2Base litRho [] [] eQ eQL' :=
  R.of_checkpoint {
    frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
    addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
    effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
    matKeysMat := (fun _ he => by cases he),
    initNodupMem := by decide, initNodupReg := by decide,
    ownBounded := Own.OwnIdsBounded.empty,
    noVirtAddrMem := fun _ _ => rfl, noVirtAddrReg := fun _ _ => rfl,
    noVirtMovedMem := (fun _ _ _ h => nomatch h),
    noVirtMovedReg := (fun _ _ _ h => nomatch h),
    noVirtZeroMem := fun _ _ hm => nomatch hm
    noVirtZeroReg := fun _ _ hm => nomatch hm
    matLiveAgree := fun p hp => by
      cases p with | mk n => match n with | 0 | 2 => cases hp | 1 => decide | n + 3 => cases hp
    matInitAgree := fun p hp => by
      cases p with | mk n => match n with | 0 | 2 => cases hp | 1 => decide | n + 3 => cases hp
    regLiveValid := fun _ hp => nomatch hp
    virtAgree := fun x xTy hx hTy hxInit hTrk => by
      simp only [eQ, List.mem_cons, List.not_mem_nil, or_false] at hxInit
      subst hxInit
      have hEq : u8 = xTy := Option.some.inj hTy
      subst hEq
      exact ⟨.literal ⟨[5]⟩, rfl, by with_unfolding_all rfl⟩
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := fun _ _ _ _ hwInit => nomatch hwInit
    linearRhoUnique := fun _ _ _ _ _ _ _ _ _ _ _ _ _ _ hxR _ _ => by
      unfold litRho at hxR
      split at hxR
      · obtain ⟨rfl, h⟩ := Sigma.mk.inj (Option.some.inj hxR); cases eq_of_heq h
      · cases hxR }

def litArgs : Args (MemoryRead EarlyTy witnessLowering.literal) [u8] := .cons (.literal ⟨[7]⟩) .nil
def litSArgs : Args (SSARead EarlyTy witnessLowering.literal) [u8] := .cons (.literal ⟨[7]⟩) .nil
/-- The carried `x0`: source the literal `5`, captured into register 11 (id 1). -/
def litJs : List (CaptureSlot EarlyTy witnessLowering.literal r2Language.operands.Val) :=
  [⟨u8, ⟨0⟩, .literal ⟨[5]⟩, ⟨1⟩, v5⟩]

/-- **The capture split with a literal-carried root.** The capture jump reads the argument
literal and the carried literal, and `R` holds after it with `x0` re-pointed to its capture
register. -/
theorem carried_literal_capture :
    ∃ qS' qL' qC',
      eRV.metaView.Transfer (language := r2Language) ⟨⟨2⟩, []⟩ eQL' qS' false ∧
      ExecSyntheticLoads (language := r2Language) eRV r2Base [] qS' qL' ∧
      eRV.metaView.Transfer (language := r2Language)
        ⟨⟨3⟩, (decodeArgs r2Base litSArgs).memoryReads ++
          captureReads (lang := witnessLowering) r2Base litJs⟩ qL' qC' false ∧
      ∃ caps : Pending EarlyTy r2Language.operands.Val,
        caps.map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue EarlyTy))) =
          ([⟨u8, ⟨0⟩⟩] : List (Sigma (SSAValue EarlyTy))) ∧
        R (language := r2Language) eMem eRV r2Base (rhoJump litRho litJs) litArgs.memoryReads caps
          eQ qC' ∧
        rhoJump (language := r2Language) litRho litJs ⟨0⟩ = some ⟨u8, .value ⟨1⟩⟩ := by
  obtain ⟨qS', qL', qC', h1, h2, h3, caps, hCaps, hR⟩ :=
    capture_carried_split (language := r2Language) (mem := eMem) (rv := eRV) (base := r2Base)
      (rho0 := litRho) (rho1 := litRho) (q := eQ) (q' := eQL') (qM := eQ)
      (siteOf := fun i => .jumpArg witnessFn ⟨0⟩ ⟨1⟩ i) (.jumpEdge witnessFn ⟨2⟩ ⟨3⟩)
      (S := ⟨2⟩) (C := ⟨3⟩) (mArgs := litArgs) (loads := []) (sArgs := litSArgs) (vals := [v7])
      [⟨u8, ⟨0⟩⟩] litJs eCompat litR0 trivial
      (.cons (ReadRenames.literal _) .nil)
      ⟨trivial, fun _ _ _ => trivial⟩
      (by
        intro c hc
        simp only [litJs, jumpTargets, List.map, List.cons_append, List.nil_append, List.mem_cons,
          List.not_mem_nil, or_false] at hc
        rcases hc with rfl | rfl <;> with_unfolding_all rfl)
      (by
        intro c _ x sr hx
        unfold litRho at hx
        split at hx
        · cases hx; trivial
        · cases hx)
      (by decide)
      (fun s hs => (eRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl
      (fun s hs => (eRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) (by with_unfolding_all rfl)
      rfl (by with_unfolding_all rfl)
      (by intro j hj; rw [List.mem_singleton.mp hj]; rfl)
      (by intro j hj lit _; rw [List.mem_singleton.mp hj]; rfl)
      (by
        intro j hj; rw [List.mem_singleton.mp hj]
        exact ⟨by with_unfolding_all rfl, rfl, by decide, by decide, rfl⟩)
      (by decide)
  refine ⟨qS', qL', qC', h1, h2, h3, caps, hCaps, hR, ?_⟩
  simp only [rhoJump, litJs, updateRho]; rfl

end CarriedLiteral
end Concrete.Memory.SSARenamingSpike
