import ConcreteChecks.StageInterfaces.BackendFixtures
import ConcreteChecks.StageInterfaces.SSAFixtures
import ConcreteChecks.StageInterfaces.EmptyJump
import ConcreteChecks.StageInterfaces.TrapsMatch
import Concrete.Memory.ReferenceSSA
import Concrete.Memory
import Concrete.Memory.CheckedAddGuard
import Concrete.Interfaces.Pipeline
import Concrete.Backend.LCBJob
import Concrete.Backend.ValidateEmit
import Concrete.BIR.Build
import Concrete.Interfaces.Carriers
import Concrete.Interfaces.Contracts
import ConcreteSpec.CoreEquations
import ConcreteChecks.KernelRefl
import Concrete.Memory.ReferenceSSAValidation
import Concrete.Memory.SSARenamingSim.Program

/-!
# Slice 0 freeze controls (unit F9c): checked-add, formation, feature policy, and selected emitter

Standalone freeze controls written directly against the frozen interface modules
(`Concrete.Interfaces.*`, `ConcreteSpec.*`), exercising:
1. Two-result `addWithOverflow` (`Memory`, `SSA`, `BIR`):
   - `20 + 22 → 42` across `Memory.Execution`, `SSA.Execution`, `BIR.Execution`,
     `ResidualAddsMatch`, `BuildsSSA`, and `BuildsBIR`;
   - `255 + 1 → status 134` with exact stderr across all three layers;
   - Two-site checked addition: first-site overflow traps at site 0 (never reaching site 1),
     second-site overflow traps at site 1 (never site 0), and in-range two-site sum returns 43;
   - Planted mutants: constant flag (always false / always true), inverted flag, swapped results
     (type-level rejection + wrong continuation value), aliased `dst`/`flag`, wrapped-on-overflow
     (unconditional jump using wrapped sum, plus unguarded plain add), and substituted origin;
   - Relaxed `ResidualAddsMatch` (2026-12-06 reseal): starting from the registered `buildSSA`
     output for the residual add, a mutant whose continuation reads the sum register directly
     is accepted by `BuildsSSA` and refused by the validator's exact-guard shape; an unchecked
     plain-add lowering is refused by the contract;
   - Frame-slot budget: two-result `addWithOverflow` charges 2 slots (`maxBIRSlots = 2` passes,
     `maxBIRSlots = 1` fails `BIR.WF` / `BuildsBIR` and matches `buildBIR` `.resource` refusal).
2. `RegisterFormation`:
   - Positive: `u8`/`u32` checked-add, zero-slot self-loop (passes even at `maxBIRSlots = 0`),
     parameterized loop;
   - Negative: aliased `dst`/`flag`, sibling-block non-dominance, diamond non-dominance,
     unreachable-block use-before-def, unreachable `.invalid` terminator, malformed literal,
     out-of-bounds trap slot index.
3. `firstUnsupported` (`u8` vs `u32`) and selected emitter (`emitGuarded`, `PassFunctions.emitEntry`):
   - `u8` accepted on both LCB and LLVM; `u32` accepted on LLVM and refused on LCB with
     `IntWidthSupported` rev 1;
   - Always-refusing emitter fails `emitEntry.Validated` on both backends;
   - Wrong rule / wrong revision rejected by `emitEntry.refusal` and `validateRule`;
   - Unreachable vs entry-reachable calls (`requiresLCBLinking`, `.lcbLinkingUnavailable`,
     `CallSupported`);
   - Missing helper job fails `LCBEncoding` / `EmitsLCB`, present helper job succeeds;
   - LCB-resource fixture (`trapCapacity < bir.sites.size`) beside an LLVM success within the
     capacity (`¬ trapCapacity < bir.sites.size`; the LLVM stage applies the same capacity).
-/

namespace StageInterfaceControls.CheckedAddControls

open Concrete.Contracts ConcreteSpec.Transition
open Concrete.Interfaces
open Concrete.Backend
open ConcreteSpec.Core
open ConcreteSpec.Core.SourcePathSpan
open ConcreteSpec.StageInterface
open LeanCompilerBackend.Verified

private abbrev s0Core : CoreLanguage := sliceLanguage slice0
private abbrev s0Lang : LoweringLanguage EarlyTy := sliceLoweringLanguage slice0
private abbrev u8Ty : EarlyTy := s0Lang.intTy .u8
private abbrev u32Ty : EarlyTy := s0Lang.intTy .u32
private abbrev boolTy : EarlyTy := s0Lang.bool

private def sourceLine : String := "fn main() -> u8 { return 255 + 1 + 250; }"
private def ctrlProj : Project :=
  Project.singleton mainSourcePath (SourceText.ofBytes sourceLine.toUTF8.data.toList)

private def ctrlMain : FnId :=
  ⟨⟨⟨⟨"pkg"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by decide⟩, ⟨"main"⟩⟩
private def ctrlHelper : FnId := { ctrlMain with name := ⟨"helper"⟩ }
private def ctrlExtern : FnId := { ctrlMain with name := ⟨"extern_fn"⟩ }

-- Site 0 points at the first `+` (byte 29, line 1, col 30); site 1 at the second `+` (byte 33, line 1, col 34).
private def span0 : FileSpan := ⟨⟨0⟩, 29, 30, 1, 30⟩
private def span1 : FileSpan := ⟨⟨0⟩, 33, 34, 1, 34⟩

private def orig0 : Origin := ⟨⟨0⟩, span0, ⟨.function ctrlMain, ⟨[]⟩⟩⟩
private def orig1 : Origin := ⟨⟨1⟩, span1, ⟨.function ctrlMain, ⟨[]⟩⟩⟩

private def lcbProfile (slots : Nat := 64) : Profile := ⟨.lcb, .x86_64Linux, slots, 4096, 1000000⟩
private def llvmProfile (slots : Nat := 64) : Profile := ⟨.llvm, .x86_64Linux, slots, 4096, 1000000⟩

private def trapLine0 : String :=
  s!"concrete: trap: overflow at {mainSourcePath.render.text}:1:30 (site 0)\n"
private def trapLine1 : String :=
  s!"concrete: trap: overflow at {mainSourcePath.render.text}:1:34 (site 1)\n"

private def trapObs0 : ConcreteSpec.Transition.Observation :=
  .trapped 134 .overflow ⟨⟨0⟩, ⟨mainSourcePath.render.text, 1, 30⟩⟩ trapLine0.toUTF8

private def trapObs1 : ConcreteSpec.Transition.Observation :=
  .trapped 134 .overflow ⟨⟨1⟩, ⟨mainSourcePath.render.text, 1, 34⟩⟩ trapLine1.toUTF8

private def retObs (n : UInt8) : ConcreteSpec.Transition.Observation :=
  .returned n ByteArray.empty

private theorem span0_binds : ∃ sp, orig0.lexical.Binds ctrlProj sp := by
  refine ⟨⟨⟨0⟩, 29, 30, by decide, 1, 30, by decide, by decide⟩,
    File.load mainSourcePath (SourceText.ofBytes sourceLine.toUTF8.data.toList),
    rfl, rfl, ?_, rfl, rfl, rfl, rfl⟩
  decide

private theorem span1_binds : ∃ sp, orig1.lexical.Binds ctrlProj sp := by
  refine ⟨⟨⟨0⟩, 33, 34, by decide, 1, 34, by decide, by decide⟩,
    File.load mainSourcePath (SourceText.ofBytes sourceLine.toUTF8.data.toList),
    rfl, rfl, ?_, rfl, rfl, rfl, rfl⟩
  decide

private theorem writeParams_nil_eq {profile : Profile} {mem : Memory s0Lang profile}
    {s1 s2 : MemoryRegisters s0Core profile} {ceil : Nat}
    (h : mem.WriteParams [] [] s1 s2 false ceil) : s2 = s1 := by
  cases h; rfl

private theorem mem_singleton_pair {α β : Type} {a a' : α} {b b' : β}
    (h : (a, b) ∈ [(a', b')]) : a = a' ∧ b = b' :=
  Prod.mk.inj (List.mem_singleton.mp h)

private theorem mem_singleton_triple {α β γ : Type} {a a' : α} {b b' : β} {c c' : γ}
    (h : (a, b, c) ∈ [(a', b', c')]) : a = a' ∧ b = b' ∧ c = c' :=
  let ⟨h1, h23⟩ := Prod.mk.inj (List.mem_singleton.mp h)
  ⟨h1, Prod.mk.inj h23⟩

private def mkRegState (profile : Profile) (blk : Nat) (pc : Nat)
    (live init : List PlaceId) (vals : AList PlaceId EarlyValue) : MemoryRegisters s0Core profile :=
  ⟨⟨ctrlMain, ⟨blk⟩, pc, vals, [], live, init, [], [], []⟩, Mem.Memory.empty, [], [], {}, 0, false⟩

private theorem obs_ne_ret_trap (n : UInt8) (status : UInt8) (k : TrapKind) (s : DiagnosticSite) (bs : ByteArray) :
    retObs n ≠ ConcreteSpec.Transition.Observation.trapped status k s bs := by
  intro h; cases h

private theorem obs_ne_ret_ret {a b : UInt8} (h : a ≠ b) : retObs a ≠ retObs b :=
  fun heq => h (ConcreteSpec.Transition.Observation.returned.inj heq).1

private theorem obs_ne_trap_site : trapObs0 ≠ trapObs1 := by
  intro h
  have hSite := (ConcreteSpec.Transition.Observation.trapped.inj h).2.2.1
  exact (by decide : (⟨0⟩ : SiteId) ≠ ⟨1⟩) (congrArg DiagnosticSite.id hSite)

/-! ## Section 1: Two-result `addWithOverflow` (`Memory`, `SSA`, `BIR`) and exact stderr -/

private def memPlace0 : MemoryPlace EarlyTy u8Ty := ⟨⟨⟨0⟩, []⟩, .virtual⟩

private def memAddBlock (a b : UInt8) : MemoryBlock s0Lang :=
  let inst : MemoryInst s0Lang :=
    .op (opcode := .arithmetic (.plain .add)) (types := [u8Ty, u8Ty]) (ty := u8Ty)
      memPlace0 () (.cons (.literal ⟨[a]⟩) (.cons (.literal ⟨[b]⟩) .nil))
      [⟨0, .overflow, .residual⟩] []
  ⟨⟨0⟩, [], [⟨orig0, .beginLifetime ⟨0⟩⟩, ⟨orig0, inst⟩],
    .ret (some ⟨u8Ty, .copy memPlace0⟩), []⟩

/-- Minimal Memory program executing a single residual plain `u8` addition `a + b` at `orig0`. -/
private def memAdd (profile : Profile) (a b : UInt8) : Memory s0Lang profile :=
  ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
    [(ctrlMain, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[memAddBlock a b]⟩)],
    [], [(ctrlMain, [(⟨0⟩, .virtual)])], [], []⟩

private def ssaAddB0 (a b : UInt8) : SSABlock s0Lang :=
  ⟨⟨0⟩, [],
    [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[a]⟩) (.literal ⟨[b]⟩))],
    .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨u8Ty, .value ⟨0⟩⟩]⟩, []⟩

private def ssaAddB1 (trapOrig : Origin := orig0) : SSABlock s0Lang :=
  ⟨⟨1⟩, [], [], .trap .overflow trapOrig, []⟩

private def ssaAddB2 : SSABlock s0Lang :=
  ⟨⟨2⟩, [⟨u8Ty, ⟨2⟩⟩], [], .ret (some ⟨u8Ty, .value ⟨2⟩⟩), []⟩

private def ssaAddEntry : SSABlock s0Lang := ⟨⟨3⟩,[],[],.jump ⟨⟨0⟩,[]⟩,[]⟩

/-- Canonical SSA lowering of `memAdd`: two-result `addWithOverflow` branching on `flag`
to empty trap block `b1` (`.trap .overflow orig0`) or continuation `b2` receiving wrapped `sum`. -/
private def ssaAdd (profile : Profile) (a b : UInt8) : SSA s0Lang profile :=
  ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
    [(ctrlMain, [], ⟨ssaAddEntry.id, #[ssaAddB0 a b, ssaAddB1, ssaAddB2, ssaAddEntry]⟩)], [], [], []⟩

/-- Canonical BIR lowering of `ssaAdd` with `sites := #[⟨.overflow, orig0⟩]`. -/
private def birAdd (profile : Profile) (a b : UInt8) (sites : TrapTable := #[⟨.overflow, orig0⟩]) :
    BIR s0Lang profile :=
  let b0 : Block _ _ _ :=
    ⟨⟨0⟩, [],
      [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[a]⟩) (.literal ⟨[b]⟩))],
      .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨u8Ty, .value ⟨0⟩⟩]⟩, []⟩
  let b1 : Block _ _ _ := ⟨⟨1⟩, [], [], .trap ⟨0⟩, []⟩
  let b2 : Block _ _ _ := ⟨⟨2⟩, [⟨u8Ty, ⟨2⟩⟩], [], .ret (some ⟨u8Ty, .value ⟨2⟩⟩), []⟩
  let pro : Block _ _ _ := ⟨⟨3⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩
  ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
    [(ctrlMain, [], ⟨pro.id, #[b0, b1, b2, pro]⟩)], [], sites, [], []⟩

private def ssaAddB0View (a b : UInt8) : MemoryBlock s0Lang :=
  ⟨⟨0⟩, [],
    [⟨orig0, .addWithOverflow .u8 ⟨⟨⟨0⟩, []⟩, .virtual⟩ ⟨⟨⟨1⟩, []⟩, .virtual⟩
      (.literal ⟨[a]⟩) (.literal ⟨[b]⟩)⟩],
    .branch (.copy ⟨⟨⟨1⟩, []⟩, .virtual⟩) ⟨⟨1⟩, []⟩
      ⟨⟨2⟩, [⟨u8Ty, .copy ⟨⟨⟨0⟩, []⟩, .virtual⟩⟩]⟩, []⟩

private theorem entryJump (profile : Profile) (a b : UInt8) :
    let step := (SSA.Execution (language := s0Core)).step (ssaAdd profile a b)
    let pro := mkRegState profile 3 0 [] [] []
    let head := mkRegState profile 0 0 [] [] []
    step pro head ∧ ∀ q, step pro q → q = head := by
  apply emptyJump (ops := []) (s := mkRegState profile 3 0 [] [] []) (id := ⟨0⟩)
    (src := ⟨⟨3⟩,[],[],.jump ⟨⟨0⟩,[]⟩,[]⟩) (dst := {ssaAddB0View a b with body := []})
  all_goals first | with_unfolding_all rfl | with_unfolding_all exact fun _ h => nomatch h

private theorem ssaAdd_20_22_step0 (profile : Profile) :
    let ssa := ssaAdd profile 20 22
    let s0 := mkRegState profile 0 0 [] [] []
    let s1 := mkRegState profile 0 1 [⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
      [(⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))]
    (SSA.Execution (language := s0Core)).step ssa s0 s1 ∧
    ∀ next, (SSA.Execution (language := s0Core)).step ssa s0 next → next = s1 := by
  intro ssa s0 s1
  let mid0 := mkRegState profile 0 0 [⟨0⟩] [] []
  let mid1 := mkRegState profile 0 0 [⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 42))]
  let mid2 := mkRegState profile 0 0 [⟨1⟩, ⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 42))]
  have hStep : (ssa.regView (language := s0Core)).metaView.InstructionStepWith s0 s1 false true
      (.addWithOverflow .u8 ⟨⟨⟨0⟩, []⟩, .virtual⟩ ⟨⟨⟨1⟩, []⟩, .virtual⟩
        (.literal ⟨[20]⟩) (.literal ⟨[22]⟩)) false := by
    refine ⟨rfl, rfl, Or.inl (by decide),
      .scalar (.int .u8 20), s0, .scalar (.int .u8 22), s0, 20, 22,
      { s1 with instruction := 0 }, by with_unfolding_all rfl, by with_unfolding_all rfl,
      rfl, rfl, ?_, rfl⟩
    apply Memory.WriteParams.cons (started := mid0) (stored := mid1)
    · exact ⟨List.not_mem_nil, Or.inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
        by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
    · apply Memory.WriteParams.cons (started := mid2) (stored := { s1 with instruction := 0 })
      · exact ⟨by simp [mid1, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
      · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
          by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
      · exact .nil _
  constructor
  · refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    exact (locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mpr hStep
  · intro next ⟨_, hst, _⟩
    change (ssa.regView (language := s0Core)).Step s0 next at hst
    simp only [RegView.Step, s0, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hinst := (locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      exact absurd hinst (Memory.addWithOverflow_virtual_cannot_exhaust
        (by with_unfolding_all rfl) (by with_unfolding_all rfl))
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hinst := (locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, _, _, lv, a1, rv, a2, x, y, stored, hl, hr, hlv, hrv, hwp, rfl⟩ := hinst
      have hlEq : (lv, a1) = (.scalar (.int .u8 20), s0) := by with_unfolding_all exact Option.some.inj hl.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hlEq
      have hrEq : (rv, a2) = (.scalar (.int .u8 22), s0) := by with_unfolding_all exact Option.some.inj hr.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hrEq
      have hx : x = 20 := by cases hlv; rfl
      have hy : y = 22 := by cases hrv; rfl
      subst hx; subst hy
      cases hwp with
      | cons hbeg1 hw1 hwp2 =>
        rename_i started1 stored1
        rcases hbeg1.2 with ⟨_, hEq1⟩ | ⟨hMat, _⟩
        · rw [hEq1] at hw1
          have hstor1 : stored1 = mid1 := by with_unfolding_all exact Option.some.inj hw1.2.2.1.symm
          rw [hstor1] at hwp2
          cases hwp2 with
          | cons hbeg2 hw2 hwp3 =>
            rename_i started2 stored2
            rcases hbeg2.2 with ⟨_, hEq2⟩ | ⟨hMat, _⟩
            · rw [hEq2] at hw2
              have hstor2 : stored2 = { s1 with instruction := 0 } := by
                with_unfolding_all exact Option.some.inj hw2.2.2.1.symm
              rw [hstor2] at hwp3
              cases hwp3
              rfl
            · exact absurd hMat (by with_unfolding_all intro h; cases h)
        · exact absurd hMat (by with_unfolding_all intro h; cases h)

private theorem ssaAdd_255_1_step0 (profile : Profile) :
    let ssa := ssaAdd profile 255 1
    let s0 := mkRegState profile 0 0 [] [] []
    let s1 := mkRegState profile 0 1 [⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
      [(⟨1⟩, .scalar (.bool true)), (⟨0⟩, .scalar (.int .u8 0))]
    (SSA.Execution (language := s0Core)).step ssa s0 s1 ∧
    ∀ next, (SSA.Execution (language := s0Core)).step ssa s0 next → next = s1 := by
  intro ssa s0 s1
  let mid0 := mkRegState profile 0 0 [⟨0⟩] [] []
  let mid1 := mkRegState profile 0 0 [⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 0))]
  let mid2 := mkRegState profile 0 0 [⟨1⟩, ⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 0))]
  have hStep : (ssa.regView (language := s0Core)).metaView.InstructionStepWith s0 s1 false true
      (.addWithOverflow .u8 ⟨⟨⟨0⟩, []⟩, .virtual⟩ ⟨⟨⟨1⟩, []⟩, .virtual⟩
        (.literal ⟨[255]⟩) (.literal ⟨[1]⟩)) false := by
    refine ⟨rfl, rfl, Or.inl (by decide),
      .scalar (.int .u8 255), s0, .scalar (.int .u8 1), s0, 255, 1,
      { s1 with instruction := 0 }, by with_unfolding_all rfl, by with_unfolding_all rfl,
      rfl, rfl, ?_, rfl⟩
    apply Memory.WriteParams.cons (started := mid0) (stored := mid1)
    · exact ⟨List.not_mem_nil, Or.inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
        by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
    · apply Memory.WriteParams.cons (started := mid2) (stored := { s1 with instruction := 0 })
      · exact ⟨by simp [mid1, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
      · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
          by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
      · exact .nil _
  constructor
  · refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    exact (locatedOutcomeAt (ssaAddB0View 255 1) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mpr hStep
  · intro next ⟨_, hst, _⟩
    change (ssa.regView (language := s0Core)).Step s0 next at hst
    simp only [RegView.Step, s0, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hinst := (locatedOutcomeAt (ssaAddB0View 255 1) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      exact absurd hinst (Memory.addWithOverflow_virtual_cannot_exhaust
        (by with_unfolding_all rfl) (by with_unfolding_all rfl))
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hinst := (locatedOutcomeAt (ssaAddB0View 255 1) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, _, _, lv, a1, rv, a2, x, y, stored, hl, hr, hlv, hrv, hwp, rfl⟩ := hinst
      have hlEq : (lv, a1) = (.scalar (.int .u8 255), s0) := by with_unfolding_all exact Option.some.inj hl.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hlEq
      have hrEq : (rv, a2) = (.scalar (.int .u8 1), s0) := by with_unfolding_all exact Option.some.inj hr.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hrEq
      have hx : x = 255 := by cases hlv; rfl
      have hy : y = 1 := by cases hrv; rfl
      subst hx; subst hy
      cases hwp with
      | cons hbeg1 hw1 hwp2 =>
        rename_i started1 stored1
        rcases hbeg1.2 with ⟨_, hEq1⟩ | ⟨hMat, _⟩
        · rw [hEq1] at hw1
          have hstor1 : stored1 = mid1 := by with_unfolding_all exact Option.some.inj hw1.2.2.1.symm
          rw [hstor1] at hwp2
          cases hwp2 with
          | cons hbeg2 hw2 hwp3 =>
            rename_i started2 stored2
            rcases hbeg2.2 with ⟨_, hEq2⟩ | ⟨hMat, _⟩
            · rw [hEq2] at hw2
              have hstor2 : stored2 = { s1 with instruction := 0 } := by
                with_unfolding_all exact Option.some.inj hw2.2.2.1.symm
              rw [hstor2] at hwp3
              cases hwp3
              rfl
            · exact absurd hMat (by with_unfolding_all intro h; cases h)
        · exact absurd hMat (by with_unfolding_all intro h; cases h)

private theorem ssaAdd_20_22_chain (profile : Profile) :
    let ssa := ssaAdd profile 20 22
    let s0 := mkRegState profile 0 0 [] [] []
    let s2 := mkRegState profile 2 0 [⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨2⟩, ⟨1⟩, ⟨0⟩]
      [(⟨2⟩, .scalar (.int .u8 42)), (⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))]
    DetChain ((SSA.Execution (language := s0Core)).step ssa) s0 s2 ∧
    (∀ o, (SSA.Execution (language := s0Core)).result ssa s2 o ↔ o = retObs 42) := by
  intro ssa s0 s2
  let s1 := mkRegState profile 0 1 [⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
    [(⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))]
  let b2View : MemoryBlock s0Lang :=
    ⟨⟨2⟩, [⟨u8Ty, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩], [],
      .ret (some ⟨u8Ty, .copy ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩), []⟩
  obtain ⟨h01, h01u⟩ := ssaAdd_20_22_step0 profile
  have h12 : (SSA.Execution (language := s0Core)).step ssa s1 s2 := by
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    refine (locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mpr ⟨rfl,
      .scalar (.bool false), s1, false, by with_unfolding_all rfl, rfl,
      [.scalar (.int .u8 42)], s1, b2View, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
    with_unfolding_all
      apply Memory.WriteParams.cons
        (started := mkRegState profile 2 0 [⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
        [(⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))])
        (stored := s2)
    · exact ⟨by simp [s1, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
        by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
    · exact .nil _
  have h12u : ∀ next, (SSA.Execution (language := s0Core)).step ssa s1 next → next = s2 := by
    intro next ⟨_, hst, _⟩
    change (ssa.regView (language := s0Core)).Step s1 next at hst
    simp only [RegView.Step, s1, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hrest := (locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hpo⟩ := hrest
      have hrdEq : (val, ar) = (.scalar (.bool false), s1) := by
        with_unfolding_all exact Option.some.inj hrd.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hrdEq
      have hfl : fl = false := by cases htst; rfl
      subst hfl
      have hroEq : (vs, ar2) = ([.scalar (.int .u8 42)], s1) := by
        with_unfolding_all exact Option.some.inj hro.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hroEq
      have htgtEq : tgt = b2View := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq
      exact (hpo.2.2 (by with_unfolding_all exact trivial)).elim
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hrest := (locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hwp⟩ := hrest
      have hrdEq : (val, ar) = (.scalar (.bool false), s1) := by
        with_unfolding_all exact Option.some.inj hrd.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hrdEq
      have hfl : fl = false := by cases htst; rfl
      subst hfl
      have hroEq : (vs, ar2) = ([.scalar (.int .u8 42)], s1) := by
        with_unfolding_all exact Option.some.inj hro.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hroEq
      have htgtEq : tgt = b2View := by
        with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq
      cases hwp with
      | cons hbeg hw hnil =>
        rename_i started' stored'
        rcases hbeg.2 with ⟨_, hEq⟩ | ⟨hMat, _⟩
        · rw [hEq] at hw
          have hstor' : stored' = s2 := by with_unfolding_all exact Option.some.inj hw.2.2.1.symm
          exact (writeParams_nil_eq hnil).trans hstor'
        · exact absurd hMat (by with_unfolding_all intro h; cases h)
  refine ⟨.cons h01 h01u (.cons h12 h12u (.nil s2)), fun o => ?_⟩
  have hr : (SSA.Execution (language := s0Core)).result ssa s2 (retObs 42) := by
    with_unfolding_all rfl
  exact ⟨fun h => (Option.some.inj (hr.symm.trans h)).symm, fun h => h ▸ hr⟩

private theorem ssaAdd_255_1_chain (profile : Profile) :
    let ssa := ssaAdd profile 255 1
    let s0 := mkRegState profile 0 0 [] [] []
    let s2 := mkRegState profile 1 0 [⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
      [(⟨1⟩, .scalar (.bool true)), (⟨0⟩, .scalar (.int .u8 0))]
    DetChain ((SSA.Execution (language := s0Core)).step ssa) s0 s2 ∧
    (∀ o, (SSA.Execution (language := s0Core)).result ssa s2 o ↔ o = trapObs0) := by
  intro ssa s0 s2
  let s1 := mkRegState profile 0 1 [⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
    [(⟨1⟩, .scalar (.bool true)), (⟨0⟩, .scalar (.int .u8 0))]
  let b1View : MemoryBlock s0Lang := ⟨⟨1⟩, [], [], .trap .overflow orig0, []⟩
  obtain ⟨h01, h01u⟩ := ssaAdd_255_1_step0 profile
  have h12 : (SSA.Execution (language := s0Core)).step ssa s1 s2 := by
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    with_unfolding_all
      exact (locatedOutcomeAt (rv := ssa.regView (language := s0Core)) (s := s1) (ssaAddB0View 255 1) rfl rfl).mpr
        ⟨rfl, .scalar (.bool true), s1, true, rfl, rfl, [], s1, b1View, rfl, rfl, rfl, .nil _⟩
  have h12u : ∀ next, (SSA.Execution (language := s0Core)).step ssa s1 next → next = s2 := by
    intro next ⟨_, hst, _⟩
    change (ssa.regView (language := s0Core)).Step s1 next at hst
    simp only [RegView.Step, s1, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hrest := (locatedOutcomeAt (ssaAddB0View 255 1) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hpo⟩ := hrest
      have hrdEq : (val, ar) = (.scalar (.bool true), s1) := by
        with_unfolding_all exact Option.some.inj hrd.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hrdEq
      have hfl : fl = true := by cases htst; rfl
      subst hfl
      have hroEq : (vs, ar2) = ([], s1) := by
        with_unfolding_all exact Option.some.inj hro.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hroEq
      have htgtEq : tgt = b1View := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq
      exact (hpo.2.2 (by with_unfolding_all exact trivial)).elim
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hrest := (locatedOutcomeAt (ssaAddB0View 255 1) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hwp⟩ := hrest
      have hrdEq : (val, ar) = (.scalar (.bool true), s1) := by
        with_unfolding_all exact Option.some.inj hrd.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hrdEq
      have hfl : fl = true := by cases htst; rfl
      subst hfl
      have hroEq : (vs, ar2) = ([], s1) := by
        with_unfolding_all exact Option.some.inj hro.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hroEq
      have htgtEq : tgt = b1View := by
        with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq
      cases hwp
      rfl
  refine ⟨.cons h01 h01u (.cons h12 h12u (.nil s2)), fun o => ?_⟩
  have hr : (SSA.Execution (language := s0Core)).result ssa s2 trapObs0 := by
    with_unfolding_all rfl
  exact ⟨fun h => (Option.some.inj (hr.symm.trans h)).symm, fun h => h ▸ hr⟩

private theorem memAdd_20_22_chain (profile : Profile) :
    let mem := memAdd profile 20 22
    let m0 := mkRegState profile 0 0 [] [] []
    let m2 := mkRegState profile 0 2 [⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 42))]
    DetChain ((Memory.Execution (language := s0Core)).step mem) m0 m2 ∧
    (∀ o, (Memory.Execution (language := s0Core)).result mem m2 o ↔ o = retObs 42) := by
  intro mem m0 m2
  let m1 := mkRegState profile 0 1 [⟨0⟩] [] []
  have h01 : (Memory.Execution (language := s0Core)).step mem m0 m1 := by
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    exact ⟨memAddBlock 20 22, by with_unfolding_all rfl, { m1 with instruction := 0 },
      ⟨List.not_mem_nil, Or.inl ⟨rfl, rfl⟩⟩, rfl⟩
  have h01u : ∀ next, (Memory.Execution (language := s0Core)).step mem m0 next → next = m1 := by
    intro next ⟨_, hst, _⟩
    change mem.Step m0 next false at hst
    simp only [Memory.Step, m0, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, blk, hblk, hrest⟩ := hst
      have hblkEq : blk = memAddBlock 20 22 := by with_unfolding_all exact Option.some.inj hblk.symm
      subst hblkEq
      exact absurd hrest.materialized (by with_unfolding_all intro h; cases h)
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      obtain ⟨blk, hblk, hrest⟩ := hst
      have hblkEq : blk = memAddBlock 20 22 := by with_unfolding_all exact Option.some.inj hblk.symm
      subst hblkEq
      obtain ⟨started, hbeg, rfl⟩ := hrest
      rcases hbeg.2 with ⟨_, rfl⟩ | ⟨hMat, _⟩
      · rfl
      · exact absurd hMat (by with_unfolding_all intro h; cases h)
  have h12 : (Memory.Execution (language := s0Core)).step mem m1 m2 := by
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    refine ⟨memAddBlock 20 22, by with_unfolding_all rfl,
      [.scalar (.int .u8 20), .scalar (.int .u8 22)], m1, [], .scalar (.int .u8 42), [],
      ⟨Mem.Memory.empty, {}, []⟩, { m2 with instruction := 1 },
      by with_unfolding_all rfl, by with_unfolding_all rfl, rfl,
      ⟨rfl, by with_unfolding_all rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
      by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
  have h12u : ∀ next, (Memory.Execution (language := s0Core)).step mem m1 next → next = m2 := by
    intro next ⟨_, hst, _⟩
    change mem.Step m1 next false at hst
    simp only [Memory.Step, m1, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, blk, hblk, hrest⟩ := hst
      have hblkEq : blk = memAddBlock 20 22 := by with_unfolding_all exact Option.some.inj hblk.symm
      subst hblkEq
      obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, hF, _⟩ := hrest
      exact hF.elim
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      obtain ⟨blk, hblk, hrest⟩ := hst
      have hblkEq : blk = memAddBlock 20 22 := by with_unfolding_all exact Option.some.inj hblk.symm
      subst hblkEq
      obtain ⟨vs, ar, ops, res, effs, chg, stor, hra, _, _, hop, _, hw, rfl⟩ := hrest
      have hraEq : (vs, ar) = ([.scalar (.int .u8 20), .scalar (.int .u8 22)], m1) := by
        with_unfolding_all exact Option.some.inj hra.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hraEq
      have hresEq : res = .scalar (.int .u8 42) := by
        have h := hop.2.1; with_unfolding_all exact (Res.ok.inj h).symm
      have heffs : effs = [] := hop.2.2.1
      have hchg : chg = ⟨Mem.Memory.empty, {}, []⟩ := hop.2.2.2.symm
      subst hresEq; subst heffs; subst hchg
      have hstor : stor = { m2 with instruction := 1 } := by
        with_unfolding_all exact Option.some.inj hw.2.2.1.symm
      subst hstor; rfl
  refine ⟨.cons h01 h01u (.cons h12 h12u (.nil m2)), fun o => ?_⟩
  have hr : (Memory.Execution (language := s0Core)).result mem m2 (retObs 42) := by
    with_unfolding_all rfl
  exact ⟨fun h => (Option.some.inj (hr.symm.trans h)).symm, fun h => h ▸ hr⟩

private theorem memAdd_255_1_chain (profile : Profile) :
    let mem := memAdd profile 255 1
    let m0 := mkRegState profile 0 0 [] [] []
    let m1 := mkRegState profile 0 1 [⟨0⟩] [] []
    DetChain ((Memory.Execution (language := s0Core)).step mem) m0 m1 ∧
    (∀ o, (Memory.Execution (language := s0Core)).result mem m1 o ↔ o = trapObs0) := by
  intro mem m0 m1
  have h01 : (Memory.Execution (language := s0Core)).step mem m0 m1 := by
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    exact ⟨memAddBlock 255 1, by with_unfolding_all rfl, { m1 with instruction := 0 },
      ⟨List.not_mem_nil, Or.inl ⟨rfl, rfl⟩⟩, rfl⟩
  have h01u : ∀ next, (Memory.Execution (language := s0Core)).step mem m0 next → next = m1 := by
    intro next ⟨_, hst, _⟩
    change mem.Step m0 next false at hst
    simp only [Memory.Step, m0, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, blk, hblk, hrest⟩ := hst
      have hblkEq : blk = memAddBlock 255 1 := by with_unfolding_all exact Option.some.inj hblk.symm
      subst hblkEq
      exact absurd hrest.materialized (by with_unfolding_all intro h; cases h)
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      obtain ⟨blk, hblk, hrest⟩ := hst
      have hblkEq : blk = memAddBlock 255 1 := by with_unfolding_all exact Option.some.inj hblk.symm
      subst hblkEq
      obtain ⟨started, hbeg, rfl⟩ := hrest
      rcases hbeg.2 with ⟨_, rfl⟩ | ⟨hMat, _⟩
      · rfl
      · exact absurd hMat (by with_unfolding_all intro h; cases h)
  refine ⟨.cons h01 h01u (.nil m1), fun o => ?_⟩
  have hr : (Memory.Execution (language := s0Core)).result mem m1 trapObs0 := by
    with_unfolding_all rfl
  exact ⟨fun h => (Option.some.inj (hr.symm.trans h)).symm, fun h => h ▸ hr⟩

private theorem residualAddsMatch_memAdd_ssaAdd (profile : Profile) (a b : UInt8) :
    ResidualAddsMatch (memAdd profile a b) (ssaAdd profile a b) := by
  let src : Occurrence := ⟨ctrlMain, ⟨0⟩, .instruction 1⟩
  let dst : Occurrence := ⟨ctrlMain, ⟨0⟩, .instruction 0⟩
  let mg : MemoryGraph s0Lang := ⟨⟨0⟩, #[memAddBlock a b]⟩
  let sg : SSAGraph s0Lang := ⟨ssaAddEntry.id, #[ssaAddB0 a b, ssaAddB1, ssaAddB2, ssaAddEntry]⟩
  have pair : CheckedAddPair (memAdd profile a b) (ssaAdd profile a b) src dst := by
    refine ⟨rfl, orig0, .u8, Or.inl ⟨.op (opcode := .arithmetic (.plain .add))
      (types := [u8Ty, u8Ty]) (ty := u8Ty) memPlace0 ()
      (.cons (.literal ⟨[a]⟩) (.cons (.literal ⟨[b]⟩) .nil)) [⟨0, .overflow, .residual⟩] [],
      ?_, ?_⟩, .reg ⟨0⟩, .reg ⟨1⟩, .literal ⟨[a]⟩, .literal ⟨[b]⟩, ?_, by simp [SSADest.Disjoint]⟩
    · exact ⟨_, mg, memAddBlock a b, 1, List.mem_cons_self, List.mem_cons_self, rfl, rfl, rfl⟩
    · exact ⟨memPlace0, .literal ⟨[a]⟩, .literal ⟨[b]⟩, .mk ⟨⟨0, .overflow, .residual⟩, List.mem_cons_self, rfl, rfl⟩⟩
    · exact ⟨[], sg, ssaAddB0 a b, 0, List.mem_cons_self, List.mem_cons_self, rfl, rfl, rfl⟩
  refine ⟨[(src, dst)], by simp, by simp, ?_, ?_, ?_, ?_⟩
  · intro p hp
    cases List.mem_singleton.mp hp
    exact .inl pair
  · intro occ op atOp residual
    obtain ⟨ls, g, block, idx, fn, inGraph, id, slot, fetched⟩ := atOp
    obtain ⟨fnEq, localsEq, graphEq⟩ := mem_singleton_triple fn
    subst ls
    subst g
    cases List.mem_singleton.mp inGraph
    have bound : idx < 2 := List.getElem?_eq_some_iff.mp fetched |>.1
    have which : idx = 0 ∨ idx = 1 := by omega
    rcases which with rfl | rfl
    · cases Option.some.inj fetched
      cases residual
    · have same : occ = src := by cases occ; simp_all [src, dst, memAddBlock]
      subst occ
      exact ⟨dst, List.mem_cons_self, pair⟩
  · intro occ origin t d f l r atOp
    obtain ⟨ls, g, block, idx, fn, inGraph, id, slot, fetched⟩ := atOp
    obtain ⟨fnEq, localsEq, graphEq⟩ := mem_singleton_triple fn
    subst ls
    subst g
    change block ∈ [ssaAddB0 a b, ssaAddB1, ssaAddB2, ssaAddEntry] at inGraph
    rcases List.mem_cons.mp inGraph with rfl | rest
    rotate_left
    · rcases List.mem_cons.mp rest with rfl | rest
      · cases idx <;> cases fetched
      · rcases List.mem_cons.mp rest with rfl | rest
        · cases idx <;> cases fetched
        · cases List.mem_singleton.mp rest; cases idx <;> cases fetched
    · have : idx = 0 := by
        cases idx <;> first | rfl | cases fetched
      subst idx
      have same : occ = dst := by cases occ; simp_all [src, dst, ssaAddB0]
      subst occ
      exact ⟨src, List.mem_cons_self, pair⟩
  · intro occ origin inst ty atOp plain
    obtain ⟨ls, g, block, idx, fn, inGraph, _, _, fetched⟩ := atOp
    obtain ⟨_, rfl, rfl⟩ := mem_singleton_triple fn
    change block ∈ [ssaAddB0 a b, ssaAddB1, ssaAddB2, ssaAddEntry] at inGraph
    rcases List.mem_cons.mp inGraph with rfl | rest
    rotate_left
    · rcases List.mem_cons.mp rest with rfl | rest
      · cases idx <;> cases fetched
      · rcases List.mem_cons.mp rest with rfl | rest
        · cases idx <;> cases fetched
        · cases List.mem_singleton.mp rest; cases idx <;> cases fetched
    · cases idx with
      | zero =>
        cases Option.some.inj fetched
        cases plain
      | succ => cases fetched

private theorem preservesOrigins_memAdd_ssaAdd (profile : Profile) (a b : UInt8) :
    PreservesOrigins (memAdd profile a b).origins (ssaAdd profile a b).origins := by
  have hM : (memAdd profile a b).origins = [orig0, orig0] := by with_unfolding_all rfl
  have hS : (ssaAdd profile a b).origins = [orig0, orig0] := by with_unfolding_all rfl
  rw [hM, hS]
  exact ⟨fun _ h => h, fun _ h => h⟩

private theorem buildsBIR_ssaAdd_birAdd (profile : Profile) (hSlots : 3 ≤ profile.maxBIRSlots) (a b : UInt8) :
    BuildsBIR (language := s0Core) (ssaAdd profile a b) (birAdd profile a b) := by
  apply Concrete.BIR.Build.build_buildsBIR
  unfold Concrete.BIR.Build.build
  have within : (ssaAdd profile a b).frameSlots ≤ profile.maxBIRSlots := hSlots
  split
  · rename_i over
    exact (Nat.not_lt_of_ge within over).elim
  · with_unfolding_all rfl

private theorem bir_observes_of_ssa_view {profile : Profile} {ssa : SSA s0Lang profile}
    {bir : BIR s0Lang profile} {obs : ConcreteSpec.Transition.Observation}
    (hView : ssa.regView (language := s0Core) = bir.regView (language := s0Core))
    (h : (SSA.Execution (language := s0Core)).observes ssa obs) :
    (BIR.Execution (language := s0Core)).observes bir obs := by
  have hStep : ∀ {a b},
      Steps ((SSA.Execution (language := s0Core)).step ssa) a b →
      Steps ((BIR.Execution (language := s0Core)).step bir) a b := by
    intro a b hs
    induction hs with
    | nil => exact .nil _
    | cons h1 _ ih =>
      refine .cons ?_ ih
      change (BIR.Execution (language := s0Core)).step bir _ _
      unfold BIR.Execution Semantics.onInput; dsimp only
      unfold SSA.Execution Semantics.onInput at h1; dsimp only at h1
      rw [← hView]; exact h1
  obtain ⟨q, ⟨q0, h0, hst⟩, hr⟩ := h
  refine ⟨q, ⟨q0, ?_, hStep hst⟩, ?_⟩
  · unfold BIR.Execution Semantics.onInput; dsimp only
    unfold SSA.Execution Semantics.onInput at h0; dsimp only at h0
    rw [← hView]; exact h0
  · unfold BIR.Execution Semantics.onInput; dsimp only
    unfold SSA.Execution Semantics.onInput at hr; dsimp only at hr
    rw [← hView]; exact hr

/-- Control 1a (`20 + 22 → 42`): end-to-end execution across Memory/SSA/BIR,
`ResidualAddsMatch`, `BuildsSSA`, and `BuildsBIR`. -/
theorem checkedAdd_20_22_returns_42 :
    let p := lcbProfile
    (Memory.Execution (language := s0Core)).observes (memAdd p 20 22) (retObs 42) ∧
    (SSA.Execution (language := s0Core)).observes (ssaAdd p 20 22) (retObs 42) ∧
    (BIR.Execution (language := s0Core)).observes (birAdd p 20 22) (retObs 42) ∧
    ResidualAddsMatch (memAdd p 20 22) (ssaAdd p 20 22) ∧
    BuildsSSA (language := s0Core) (memAdd p 20 22) (ssaAdd p 20 22) ∧
    BuildsBIR (language := s0Core) (ssaAdd p 20 22) (birAdd p 20 22) := by
  let p := lcbProfile
  obtain ⟨hmC, hmEnd⟩ := memAdd_20_22_chain p
  obtain ⟨body, hsEnd⟩ := ssaAdd_20_22_chain p
  obtain ⟨go, only⟩ := entryJump p 20 22
  have hsC := DetChain.cons go only body
  have hView : (ssaAdd p 20 22).regView (language := s0Core) =
      (birAdd p 20 22).regView (language := s0Core) := by with_unfolding_all rfl
  have hmObs : (Memory.Execution (language := s0Core)).observes (memAdd p 20 22) (retObs 42) :=
    (hmC.observes_iff (by with_unfolding_all rfl) (fun _ h => h) hmEnd (retObs 42)).mpr rfl
  have hsObs : (SSA.Execution (language := s0Core)).observes (ssaAdd p 20 22) (retObs 42) :=
    (hsC.observes_iff (by with_unfolding_all rfl) (fun _ h => by with_unfolding_all exact h) hsEnd (retObs 42)).mpr rfl
  have hbObs : (BIR.Execution (language := s0Core)).observes (birAdd p 20 22) (retObs 42) :=
    bir_observes_of_ssa_view hView hsObs
  have hRes := residualAddsMatch_memAdd_ssaAdd p 20 22
  have hRef : BehaviorRefinement (Memory.Execution (language := s0Core)) (SSA.Execution (language := s0Core))
      (Memory.Execution (language := s0Core)).result (SSA.Execution (language := s0Core)).result
      (memAdd p 20 22) (ssaAdd p 20 22) :=
    hsC.refines ⟨_, by with_unfolding_all rfl, hmC.toSteps⟩ ((hmEnd _).mpr rfl)
      (fun _ h => by with_unfolding_all exact h) hsEnd (by with_unfolding_all rfl)
  exact ⟨hmObs, hsObs, hbObs, hRes,
    ⟨rfl, rfl, rfl, ⟨rfl, rfl⟩, preservesOrigins_memAdd_ssaAdd p 20 22, hRes, hRef⟩,
    buildsBIR_ssaAdd_birAdd p (by decide) 20 22⟩

/-! ### Control 1a′: a checked add whose continuation reads the sum directly

The relaxed `ResidualAddsMatch` (the 2026-12-06 reseal) states the pairing only: a residual
add pairs with an SSA `addWithOverflow` of the same width and origin writing distinct
destinations. The exact guard shape (`SSA.GuardAt`: the continuation receives the sum as a
block parameter) moved behind the Memory→SSA validator (`ResidualAddsGuarded`).

The control starts from the registered producer: `buildSSA` accepts `memAdd`, and its lemmas
give `BuildsSSA` and the exact guard for the emitted program `producerOut`. The mutant
`ssaDirect` changes only that output's continuation: the branch passes no argument and the
continuation reads the sum register directly. The instruction table is unchanged, so the
producer's origin and pairing facts carry over; the mutant still observes `42`, so it meets
`BuildsSSA`, while the validator's exact-guard shape refuses it. -/

/-- The SSA graph the registered producer emits for `memAdd` (checked by `memAdd_lowered`). -/
private def producerAddGraph (a b : UInt8) : SSAGraph s0Lang :=
  ⟨ssaAddEntry.id, #[ssaAddEntry, {ssaAddB0 a b with boundaryOrigins := [orig0]}, ssaAddB1, ssaAddB2]⟩

/-- The registered producer's output for `memAdd`. -/
private def producerOut (profile : Profile) (a b : UInt8) : SSA s0Lang profile :=
  Concrete.Memory.ReferenceSSA.Register.candidate (memAdd profile a b)
    [(ctrlMain, [], producerAddGraph a b)]

private theorem memAdd_lowered :
    Concrete.Memory.ReferenceSSA.Register.lowerFunctions (memAdd lcbProfile 20 22).storage
      (memAdd lcbProfile 20 22).functions = .ok [(ctrlMain, [], producerAddGraph 20 22)] := by
  kernel_rfl

private theorem memAdd_built :
    Concrete.Memory.ReferenceSSA.buildSSA (slice := slice0) (memAdd lcbProfile 20 22) =
      .ok (producerOut lcbProfile 20 22) :=
  Concrete.Memory.ReferenceSSA.buildSSA_eq_candidate memAdd_lowered (by decide +kernel)

private theorem memAdd_handoff : (memAdd lcbProfile 20 22).HandoffWF (language := s0Core) := by
  letI : DecidableEq s0Core.operands.Ty := inferInstanceAs (DecidableEq EarlyTy)
  exact (Concrete.Memory.checkHandoff_iff _).mp (by decide +kernel)

/-- The validator's static facts for the producer's output. -/
private theorem producerOut_static :
    Concrete.Memory.SSAStaticCheck.StaticFacts (memAdd lcbProfile 20 22) (producerOut lcbProfile 20 22) :=
  Concrete.Memory.ReferenceSSA.buildSSA_static memAdd_built

/-- `BuildsSSA` for the producer's output, from the producer's lemmas. -/
private theorem producerOut_builds :
    BuildsSSA (language := s0Core) (memAdd lcbProfile 20 22) (producerOut lcbProfile 20 22) :=
  producerOut_static.buildsSSAWith
    (Concrete.Memory.SSARenaming.ssaRenaming_refines memAdd_handoff memAdd_built)

private def ssaDirectB0 (a b : UInt8) : SSABlock s0Lang :=
  ⟨⟨0⟩, [],
    [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[a]⟩) (.literal ⟨[b]⟩))],
    .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, [orig0]⟩

private def ssaDirectB2 : SSABlock s0Lang :=
  ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩

/-- The mutant: the producer's output whose branch passes no argument and whose continuation
returns the sum register directly. Every other block and field is the producer's. -/
private def ssaDirect (profile : Profile) (a b : UInt8) : SSA s0Lang profile :=
  { producerOut profile a b with
    functions := [(ctrlMain, [], ⟨ssaAddEntry.id, #[ssaAddEntry, ssaDirectB0 a b, ssaAddB1, ssaDirectB2]⟩)] }

private def ssaDirectB0View (a b : UInt8) : MemoryBlock s0Lang :=
  ⟨⟨0⟩, [],
    [⟨orig0, .addWithOverflow .u8 ⟨⟨⟨0⟩, []⟩, .virtual⟩ ⟨⟨⟨1⟩, []⟩, .virtual⟩
      (.literal ⟨[a]⟩) (.literal ⟨[b]⟩)⟩],
    .branch (.copy ⟨⟨⟨1⟩, []⟩, .virtual⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, [orig0]⟩

private theorem directEntryJump (profile : Profile) (a b : UInt8) :
    let step := (SSA.Execution (language := s0Core)).step (ssaDirect profile a b)
    let pro := mkRegState profile 3 0 [] [] []
    let head := mkRegState profile 0 0 [] [] []
    step pro head ∧ ∀ q, step pro q → q = head := by
  apply emptyJump (ops := []) (s := mkRegState profile 3 0 [] [] []) (id := ⟨0⟩)
    (src := ⟨⟨3⟩,[],[],.jump ⟨⟨0⟩,[]⟩,[]⟩) (dst := {ssaDirectB0View a b with body := []})
  all_goals first | with_unfolding_all rfl | with_unfolding_all exact fun _ h => nomatch h

private theorem ssaDirect_20_22_chain (profile : Profile) :
    let ssa := ssaDirect profile 20 22
    let s0 := mkRegState profile 0 0 [] [] []
    let s2 := mkRegState profile 2 0 [⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
      [(⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))]
    DetChain ((SSA.Execution (language := s0Core)).step ssa) s0 s2 ∧
    (∀ o, (SSA.Execution (language := s0Core)).result ssa s2 o ↔ o = retObs 42) := by
  intro ssa s0 s2
  let s1 := mkRegState profile 0 1 [⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
    [(⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))]
  let mid0 := mkRegState profile 0 0 [⟨0⟩] [] []
  let mid1 := mkRegState profile 0 0 [⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 42))]
  let mid2 := mkRegState profile 0 0 [⟨1⟩, ⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 42))]
  let b2View : MemoryBlock s0Lang :=
    ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .copy ⟨⟨⟨0⟩, []⟩, .virtual⟩⟩), []⟩
  have hStep : (ssa.regView (language := s0Core)).metaView.InstructionStepWith s0 s1 false true
      (.addWithOverflow .u8 ⟨⟨⟨0⟩, []⟩, .virtual⟩ ⟨⟨⟨1⟩, []⟩, .virtual⟩
        (.literal ⟨[20]⟩) (.literal ⟨[22]⟩)) false := by
    refine ⟨rfl, rfl, Or.inl (by decide),
      .scalar (.int .u8 20), s0, .scalar (.int .u8 22), s0, 20, 22,
      { s1 with instruction := 0 }, by with_unfolding_all rfl, by with_unfolding_all rfl,
      rfl, rfl, ?_, rfl⟩
    apply Memory.WriteParams.cons (started := mid0) (stored := mid1)
    · exact ⟨List.not_mem_nil, Or.inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
        by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
    · apply Memory.WriteParams.cons (started := mid2) (stored := { s1 with instruction := 0 })
      · exact ⟨by simp [mid1, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
      · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
          by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
      · exact .nil _
  have h01 : (SSA.Execution (language := s0Core)).step ssa s0 s1 := by
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    exact (locatedOutcomeAt (ssaDirectB0View 20 22) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl)).mpr hStep
  have h01u : ∀ next, (SSA.Execution (language := s0Core)).step ssa s0 next → next = s1 := by
    intro next ⟨_, hst, _⟩
    change (ssa.regView (language := s0Core)).Step s0 next at hst
    simp only [RegView.Step, s0, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hinst := (locatedOutcomeAt (ssaDirectB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      exact absurd hinst (Memory.addWithOverflow_virtual_cannot_exhaust
        (by with_unfolding_all rfl) (by with_unfolding_all rfl))
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hinst := (locatedOutcomeAt (ssaDirectB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, _, _, lv, a1, rv, a2, x, y, stored, hl, hr, hlv, hrv, hwp, rfl⟩ := hinst
      have hlEq : (lv, a1) = (.scalar (.int .u8 20), s0) := by
        with_unfolding_all exact Option.some.inj hl.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hlEq
      have hrEq : (rv, a2) = (.scalar (.int .u8 22), s0) := by
        with_unfolding_all exact Option.some.inj hr.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hrEq
      have hx : x = 20 := by cases hlv; rfl
      have hy : y = 22 := by cases hrv; rfl
      subst hx; subst hy
      cases hwp with
      | cons hbeg1 hw1 hwp2 =>
        rename_i started1 stored1
        rcases hbeg1.2 with ⟨_, hEq1⟩ | ⟨hMat, _⟩
        · rw [hEq1] at hw1
          have hstor1 : stored1 = mid1 := by with_unfolding_all exact Option.some.inj hw1.2.2.1.symm
          rw [hstor1] at hwp2
          cases hwp2 with
          | cons hbeg2 hw2 hwp3 =>
            rename_i started2 stored2
            rcases hbeg2.2 with ⟨_, hEq2⟩ | ⟨hMat, _⟩
            · rw [hEq2] at hw2
              have hstor2 : stored2 = { s1 with instruction := 0 } := by
                with_unfolding_all exact Option.some.inj hw2.2.2.1.symm
              rw [hstor2] at hwp3
              cases hwp3
              rfl
            · exact absurd hMat (by with_unfolding_all intro h; cases h)
        · exact absurd hMat (by with_unfolding_all intro h; cases h)
  have h12 : (SSA.Execution (language := s0Core)).step ssa s1 s2 := by
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    refine (locatedOutcomeAt (ssaDirectB0View 20 22) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl)).mpr ⟨rfl,
      .scalar (.bool false), s1, false, by with_unfolding_all rfl, rfl,
      [], s1, b2View, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
    with_unfolding_all exact .nil _
  have h12u : ∀ next, (SSA.Execution (language := s0Core)).step ssa s1 next → next = s2 := by
    intro next ⟨_, hst, _⟩
    change (ssa.regView (language := s0Core)).Step s1 next at hst
    simp only [RegView.Step, s1, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hrest := (locatedOutcomeAt (ssaDirectB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hpo⟩ := hrest
      have hrdEq : (val, ar) = (.scalar (.bool false), s1) := by
        with_unfolding_all exact Option.some.inj hrd.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hrdEq
      have hfl : fl = false := by cases htst; rfl
      subst hfl
      have hroEq : (vs, ar2) = ([], s1) := by
        with_unfolding_all exact Option.some.inj hro.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hroEq
      have htgtEq : tgt = b2View := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq
      exact (hpo.2.2 (by with_unfolding_all exact trivial)).elim
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hrest := (locatedOutcomeAt (ssaDirectB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hwp⟩ := hrest
      have hrdEq : (val, ar) = (.scalar (.bool false), s1) := by
        with_unfolding_all exact Option.some.inj hrd.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hrdEq
      have hfl : fl = false := by cases htst; rfl
      subst hfl
      have hroEq : (vs, ar2) = ([], s1) := by
        with_unfolding_all exact Option.some.inj hro.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hroEq
      have htgtEq : tgt = b2View := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq
      exact (writeParams_nil_eq hwp).trans (by with_unfolding_all rfl)
  refine ⟨.cons h01 h01u (.cons h12 h12u (.nil s2)), fun o => ?_⟩
  have hr : (SSA.Execution (language := s0Core)).result ssa s2 (retObs 42) := by
    with_unfolding_all rfl
  exact ⟨fun h => (Option.some.inj (hr.symm.trans h)).symm, fun h => h ▸ hr⟩

/-- Each function's block identifiers and bodies: what `SSA.InstructionAt` reads. -/
private def bodyTable {profile : Profile} (ssa : SSA s0Lang profile) :
    List (FnId × List (BlockId × List (SSAOp s0Lang))) :=
  List.map (fun f : FnId × LocalTypes EarlyTy × SSAGraph s0Lang =>
    (f.1, List.map (fun b : SSABlock s0Lang => (b.id, b.body)) f.2.2.blocks.toList)) ssa.functions

/-- Programs with the same body table have the same instruction table: block parameters and
terminators do not matter. -/
private theorem instructionAt_of_same_bodies {profile : Profile} {p q : SSA s0Lang profile}
    (same : bodyTable p = bodyTable q)
    {occ : Occurrence} {op : SSAOp s0Lang} (at_p : p.InstructionAt occ op) : q.InstructionAt occ op := by
  obtain ⟨locals, graph, block, idx, fnMem, blockMem, idEq, slot, fetched⟩ := at_p
  have inP := List.mem_map_of_mem
    (f := fun f : FnId × LocalTypes EarlyTy × SSAGraph s0Lang =>
      (f.1, List.map (fun b : SSABlock s0Lang => (b.id, b.body)) f.2.2.blocks.toList)) fnMem
  change _ ∈ bodyTable p at inP
  rw [same] at inP
  obtain ⟨⟨fn', locals', graph'⟩, fnMem', fnEq⟩ := List.mem_map.mp inP
  obtain ⟨rfl, blocksEq⟩ := Prod.mk.inj fnEq
  have inBlocks := List.mem_map_of_mem (f := fun b : SSABlock s0Lang => (b.id, b.body)) blockMem
  change _ ∈ List.map (fun b : SSABlock s0Lang => (b.id, b.body)) graph.blocks.toList at inBlocks
  change List.map (fun b : SSABlock s0Lang => (b.id, b.body)) graph'.blocks.toList =
    List.map (fun b : SSABlock s0Lang => (b.id, b.body)) graph.blocks.toList at blocksEq
  rw [← blocksEq] at inBlocks
  obtain ⟨block', blockMem', blockEq⟩ := List.mem_map.mp inBlocks
  obtain ⟨idEq', bodyEq⟩ := Prod.mk.inj blockEq
  exact ⟨locals', graph', block', idx, fnMem', blockMem', idEq'.trans idEq, slot, bodyEq ▸ fetched⟩

/-- `ResidualAddsMatch` reads the SSA program only through its instruction table. -/
private theorem residualAddsMatch_of_same_instructions {profile : Profile}
    {m : Memory s0Lang profile} {p q : SSA s0Lang profile}
    (fwd : ∀ {occ op}, p.InstructionAt occ op → q.InstructionAt occ op)
    (bwd : ∀ {occ op}, q.InstructionAt occ op → p.InstructionAt occ op)
    (matched : ResidualAddsMatch m p) : ResidualAddsMatch m q := by
  have checked : ∀ {src dst}, CheckedAddPair m p src dst → CheckedAddPair m q src dst :=
    fun ⟨fnEq, origin, t, source, dst, flag, lhs, rhs, target, disjoint⟩ =>
      ⟨fnEq, origin, t, source, dst, flag, lhs, rhs, fwd target, disjoint⟩
  have plain : ∀ {src dst}, PlainAddPair m p src dst → PlainAddPair m q src dst :=
    fun ⟨fnEq, origin, ty, mInst, sInst, source, target, mPlain, sPlain⟩ =>
      ⟨fnEq, origin, ty, mInst, sInst, source, fwd target, mPlain, sPlain⟩
  obtain ⟨pairs, srcNodup, dstNodup, sound, residual, overflow, plainAdds⟩ := matched
  refine ⟨pairs, srcNodup, dstNodup, fun pair mem => (sound pair mem).imp checked plain,
    fun occ op at_m has => ?_, fun occ origin t d f l r at_q => ?_, fun occ origin inst ty at_q isAdd => ?_⟩
  · obtain ⟨dst, mem, pair⟩ := residual occ op at_m has
    exact ⟨dst, mem, checked pair⟩
  · obtain ⟨src, mem, pair⟩ := overflow occ origin t d f l r (bwd at_q)
    exact ⟨src, mem, checked pair⟩
  · obtain ⟨src, mem, pair⟩ := plainAdds occ origin inst ty (bwd at_q) isAdd
    exact ⟨src, mem, plain pair⟩

/-- The mutation keeps every block's identifier and body. -/
private theorem ssaDirect_same_bodies (profile : Profile) (a b : UInt8) :
    bodyTable (producerOut profile a b) = bodyTable (ssaDirect profile a b) := rfl

/-- The residual add of `memAdd` at its stored position. -/
private theorem memAdd_residual_at (profile : Profile) (a b : UInt8) :
    (memAdd profile a b).InstructionAt ⟨ctrlMain, ⟨0⟩, .instruction 1⟩
      ⟨orig0, .op (opcode := .arithmetic (.plain .add)) (types := [u8Ty, u8Ty]) (ty := u8Ty)
        memPlace0 () (.cons (.literal ⟨[a]⟩) (.cons (.literal ⟨[b]⟩) .nil))
        [⟨0, .overflow, .residual⟩] []⟩ :=
  ⟨_, _, memAddBlock a b, 1, List.mem_cons_self, List.mem_cons_self, rfl, rfl, rfl⟩

/-- The only SSA guard candidate passes no argument to its continuation, so no exact guard
(`SSA.GuardAt`) exists in `ssaDirect`. -/
private theorem ssaDirect_no_guard (profile : Profile) (a b : UInt8) (occ : Occurrence)
    (t : IntTy) (origin : Origin) : ¬ (ssaDirect profile a b).GuardAt occ t origin := by
  rintro ⟨ls, g, block, idx, d, f, l, r, no, next, param, fn, inGraph, _, _, _, fetched, guards⟩
  obtain ⟨_, rfl, rfl⟩ := mem_singleton_triple fn
  change block ∈ [ssaAddEntry, ssaDirectB0 a b, ssaAddB1, ssaDirectB2] at inGraph
  obtain ⟨_, _, yes, _, ending, _, _, _, _, _, _, _, _, _, _, k, argument, _⟩ := guards
  rcases List.mem_cons.mp inGraph with rfl | rest
  · cases idx <;> cases fetched
  rcases List.mem_cons.mp rest with rfl | rest
  · cases ending
    cases k <;> cases argument
  rcases List.mem_cons.mp rest with rfl | rest
  · cases idx <;> cases fetched
  · cases List.mem_singleton.mp rest; cases idx <;> cases fetched

/-- Control 1a′: the registered producer's output for `memAdd` meets `BuildsSSA` and the
validator's exact guard. The mutant `ssaDirect` (its continuation reads the sum directly)
observes the same result, meets `BuildsSSA` with the producer's origin and pairing evidence,
and is refused by the exact-guard correspondence. -/
theorem checkedAdd_direct_continuation_accepted :
    let p := lcbProfile
    BuildsSSA (language := s0Core) (memAdd p 20 22) (producerOut p 20 22) ∧
    ResidualAddsGuarded (memAdd p 20 22) (producerOut p 20 22) ∧
    (SSA.Execution (language := s0Core)).observes (ssaDirect p 20 22) (retObs 42) ∧
    BuildsSSA (language := s0Core) (memAdd p 20 22) (ssaDirect p 20 22) ∧
    ¬ ResidualAddsGuarded (memAdd p 20 22) (ssaDirect p 20 22) := by
  let p := lcbProfile
  obtain ⟨project, entry, layouts, header, origins, pairs, _⟩ := producerOut_builds
  obtain ⟨hmC, hmEnd⟩ := memAdd_20_22_chain p
  obtain ⟨body, hsEnd⟩ := ssaDirect_20_22_chain p
  obtain ⟨go, only⟩ := directEntryJump p 20 22
  have hsC := DetChain.cons go only body
  have hsObs : (SSA.Execution (language := s0Core)).observes (ssaDirect p 20 22) (retObs 42) :=
    (hsC.observes_iff (by with_unfolding_all rfl) (fun _ h => by with_unfolding_all exact h)
      hsEnd (retObs 42)).mpr rfl
  have hRef : BehaviorRefinement (Memory.Execution (language := s0Core))
      (SSA.Execution (language := s0Core))
      (Memory.Execution (language := s0Core)).result (SSA.Execution (language := s0Core)).result
      (memAdd p 20 22) (ssaDirect p 20 22) :=
    hsC.refines ⟨_, by with_unfolding_all rfl, hmC.toSteps⟩ ((hmEnd _).mpr rfl)
      (fun _ h => by with_unfolding_all exact h) hsEnd (by with_unfolding_all rfl)
  have sameOrigins : (ssaDirect p 20 22).origins = (producerOut p 20 22).origins := rfl
  have directPairs : ResidualAddsMatch (memAdd p 20 22) (ssaDirect p 20 22) :=
    residualAddsMatch_of_same_instructions
      (instructionAt_of_same_bodies (ssaDirect_same_bodies p 20 22))
      (instructionAt_of_same_bodies (ssaDirect_same_bodies p 20 22).symm) pairs
  refine ⟨producerOut_builds, producerOut_static.adds, hsObs,
    ⟨project, entry, layouts, header, sameOrigins ▸ origins, directPairs, hRef⟩, ?_⟩
  rintro ⟨_, _, _, _, complete, _⟩
  obtain ⟨target, _, _, origin, t, paired⟩ := complete _ _ (memAdd_residual_at p 20 22)
    ⟨⟨0, .overflow, .residual⟩, List.mem_cons_self, rfl, rfl⟩
  rcases paired with ⟨_, _, _, guard⟩ | ⟨_, _, _, _, _, _, _, _, memAt, _, _⟩
  · exact ssaDirect_no_guard p 20 22 target t origin guard
  · obtain ⟨_, _, block, idx, fn, inGraph, _, slot, fetched⟩ := memAt
    obtain ⟨_, rfl, rfl⟩ := mem_singleton_triple fn
    cases List.mem_singleton.mp inGraph
    cases slot
    cases fetched

/-! ### Mutant 2e(ii): the producer's checked add lowered as an unchecked plain add

The control edits the registered producer's output `producerOut` in two places: the residual
add's `addWithOverflow` becomes an unchecked plain add of the same operands into the same
destination, and the overflow branch becomes an unconditional jump to its no-overflow
continuation. The trap block, the boundary origins and every other field are the producer's.
The edit observes the same `42`, keeps the origin set and every other `BuildsSSA` clause, and
`ResidualAddsMatch` alone refuses it: the residual add has no `addWithOverflow` partner. -/

/-- A checked `u8` add becomes the unchecked plain add of the same operands. -/
private def uncheckOp : SSAOp s0Lang → SSAOp s0Lang
  | .located origin (.addWithOverflow .u8 dst _ lhs rhs) =>
    .located origin (.op (opcode := .arithmetic (.plain .add)) (types := [u8Ty, u8Ty]) (ty := u8Ty)
      dst () (.cons lhs (.cons rhs .nil)) [] [])
  | op => op

/-- In a block, checked adds become unchecked and an overflow branch becomes a jump to its
no-overflow continuation. -/
private def uncheckBlock (block : SSABlock s0Lang) : SSABlock s0Lang :=
  let body := block.body.map uncheckOp
  match block.ending with
  | .branch _ _ no => { block with body := body, ending := .jump no }
  | _ => { block with body := body }

/-- The targeted edit, applied to every block of every graph. -/
private def uncheck {profile : Profile} (ssa : SSA s0Lang profile) : SSA s0Lang profile :=
  { ssa with functions := List.map (fun row => (row.1, row.2.1,
      { row.2.2 with blocks := row.2.2.blocks.map uncheckBlock })) ssa.functions }

private def uncheckedB0 (a b : UInt8) : SSABlock s0Lang :=
  ⟨⟨0⟩, [],
    [.located orig0 (.op (opcode := .arithmetic (.plain .add)) (types := [u8Ty, u8Ty]) (ty := u8Ty)
      (.reg ⟨0⟩) () (.cons (.literal ⟨[a]⟩) (.cons (.literal ⟨[b]⟩) .nil)) [] [])],
    .jump ⟨⟨2⟩, [⟨u8Ty, .value ⟨0⟩⟩]⟩, [orig0]⟩

/-- The edited output, written out. -/
private def uncheckedOut (profile : Profile) (a b : UInt8) : SSA s0Lang profile :=
  { producerOut profile a b with
    functions := [(ctrlMain, [], ⟨ssaAddEntry.id, #[ssaAddEntry, uncheckedB0 a b, ssaAddB1, ssaAddB2]⟩)] }

private theorem uncheck_producerOut (profile : Profile) (a b : UInt8) :
    uncheck (producerOut profile a b) = uncheckedOut profile a b := by
  with_unfolding_all rfl

private def uncheckedB0View (a b : UInt8) : MemoryBlock s0Lang :=
  ⟨⟨0⟩, [],
    [⟨orig0, .op (opcode := .arithmetic (.plain .add)) (types := [u8Ty, u8Ty]) (ty := u8Ty)
      ⟨⟨⟨0⟩, []⟩, .virtual⟩ () (.cons (.literal ⟨[a]⟩) (.cons (.literal ⟨[b]⟩) .nil)) [] []⟩],
    .jump ⟨⟨2⟩, [⟨u8Ty, .copy ⟨⟨⟨0⟩, []⟩, .virtual⟩⟩]⟩, [orig0]⟩

private theorem uncheckedEntryJump (profile : Profile) (a b : UInt8) :
    let step := (SSA.Execution (language := s0Core)).step (uncheckedOut profile a b)
    let pro := mkRegState profile 3 0 [] [] []
    let head := mkRegState profile 0 0 [] [] []
    step pro head ∧ ∀ q, step pro q → q = head := by
  apply emptyJump (ops := []) (s := mkRegState profile 3 0 [] [] []) (id := ⟨0⟩)
    (src := ⟨⟨3⟩,[],[],.jump ⟨⟨0⟩,[]⟩,[]⟩) (dst := {uncheckedB0View a b with body := []})
  all_goals first | with_unfolding_all rfl | with_unfolding_all exact fun _ h => nomatch h

private theorem unchecked_step0 (profile : Profile) :
    let ssa := uncheckedOut profile 20 22
    let s0 := mkRegState profile 0 0 [] [] []
    let s1 := mkRegState profile 0 1 [⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 42))]
    (SSA.Execution (language := s0Core)).step ssa s0 s1 ∧
    ∀ next, (SSA.Execution (language := s0Core)).step ssa s0 next → next = s1 := by
  intro ssa s0 s1
  let mid0 := mkRegState profile 0 0 [⟨0⟩] [] []
  let mid1 := mkRegState profile 0 0 [⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 42))]
  have hStep : (ssa.regView (language := s0Core)).metaView.InstructionStepWith s0 s1 false true
      (.op (opcode := .arithmetic (.plain .add)) (types := [u8Ty, u8Ty]) (ty := u8Ty)
        ⟨⟨⟨0⟩, []⟩, .virtual⟩ () (.cons (.literal ⟨[20]⟩) (.cons (.literal ⟨[22]⟩) .nil)) [] []) false := by
    refine ⟨[.scalar (.int .u8 20), .scalar (.int .u8 22)], s0, [], .scalar (.int .u8 42), [],
      ⟨Mem.Memory.empty, {}, []⟩, mid1,
      by with_unfolding_all rfl, by with_unfolding_all rfl, rfl,
      ⟨rfl, by with_unfolding_all rfl, rfl, rfl⟩, rfl, ?_, by with_unfolding_all rfl⟩
    show Memory.WriteParams _ _ _ _ _ false _
    apply Memory.WriteParams.cons (started := mid0) (stored := mid1)
    · exact ⟨List.not_mem_nil, Or.inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
        by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
    · exact .nil _
  constructor
  · refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    exact (locatedOutcomeAt (uncheckedB0View 20 22) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl)).mpr hStep
  · intro next ⟨_, hst, _⟩
    change (ssa.regView (language := s0Core)).Step s0 next at hst
    simp only [RegView.Step, s0, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hinst := (locatedOutcomeAt (uncheckedB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      obtain ⟨vs, ar, ops, res, effs, chg, stor, hra, _, hops, hop, _, hw, _⟩ := hinst
      have hraEq : (vs, ar) = ([.scalar (.int .u8 20), .scalar (.int .u8 22)], s0) := by
        with_unfolding_all exact Option.some.inj hra.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hraEq
      have hopsEq : ops = [] := by with_unfolding_all exact (Option.some.inj hops).symm
      subst hopsEq
      have hchg : chg = ⟨Mem.Memory.empty, {}, []⟩ := hop.2.2.2.symm
      subst hchg
      exact (hw.2.2 (by with_unfolding_all exact trivial)).elim
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hinst := (locatedOutcomeAt (uncheckedB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨vs, ar, ops, res, effs, chg, stor, hra, _, hops, hop, _, hw, rfl⟩ := hinst
      have hraEq : (vs, ar) = ([.scalar (.int .u8 20), .scalar (.int .u8 22)], s0) := by
        with_unfolding_all exact Option.some.inj hra.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hraEq
      have hopsEq : ops = [] := by with_unfolding_all exact (Option.some.inj hops).symm
      subst hopsEq
      have hresEq : res = .scalar (.int .u8 42) := by
        have h := hop.2.1; with_unfolding_all exact (Res.ok.inj h).symm
      have heffs : effs = [] := hop.2.2.1
      have hchg : chg = ⟨Mem.Memory.empty, {}, []⟩ := hop.2.2.2.symm
      subst hresEq; subst heffs; subst hchg
      change Memory.WriteParams _ _ _ _ _ false _ at hw
      cases hw with
      | cons hbeg hw1 hnil =>
        rename_i started stored1
        rcases hbeg.2 with ⟨_, hEq⟩ | ⟨hMat, _⟩
        · rw [hEq] at hw1
          have hstor : stored1 = mid1 := by with_unfolding_all exact Option.some.inj hw1.2.2.1.symm
          have hstored := (writeParams_nil_eq hnil).trans hstor
          subst hstored
          with_unfolding_all rfl
        · exact absurd hMat (by with_unfolding_all intro h; cases h)

private theorem unchecked_chain (profile : Profile) :
    let ssa := uncheckedOut profile 20 22
    let s0 := mkRegState profile 0 0 [] [] []
    let s2 := mkRegState profile 2 0 [⟨2⟩, ⟨0⟩] [⟨2⟩, ⟨0⟩]
      [(⟨2⟩, .scalar (.int .u8 42)), (⟨0⟩, .scalar (.int .u8 42))]
    DetChain ((SSA.Execution (language := s0Core)).step ssa) s0 s2 ∧
    (∀ o, (SSA.Execution (language := s0Core)).result ssa s2 o ↔ o = retObs 42) := by
  intro ssa s0 s2
  let s1 := mkRegState profile 0 1 [⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 42))]
  let b2View : MemoryBlock s0Lang :=
    ⟨⟨2⟩, [⟨u8Ty, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩], [],
      .ret (some ⟨u8Ty, .copy ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩), []⟩
  let started := mkRegState profile 2 0 [⟨2⟩, ⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 42))]
  obtain ⟨h01, h01u⟩ := unchecked_step0 profile
  have h12 : (SSA.Execution (language := s0Core)).step ssa s1 s2 := by
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    refine (locatedOutcomeAt (uncheckedB0View 20 22) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl)).mpr ⟨rfl,
      [.scalar (.int .u8 42)], s1, b2View, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
    with_unfolding_all
      apply Memory.WriteParams.cons (started := started) (stored := s2)
    · exact ⟨by simp [s1, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun,
        by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
    · exact .nil _
  have h12u : ∀ next, (SSA.Execution (language := s0Core)).step ssa s1 next → next = s2 := by
    intro next ⟨_, hst, _⟩
    change (ssa.regView (language := s0Core)).Step s1 next at hst
    simp only [RegView.Step, s1, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hrest := (locatedOutcomeAt (uncheckedB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      obtain ⟨_, vs, ar2, tgt, hro, hba, _, hpo⟩ := hrest
      have hroEq : (vs, ar2) = ([.scalar (.int .u8 42)], s1) := by
        with_unfolding_all exact Option.some.inj hro.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hroEq
      have htgtEq : tgt = b2View := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq
      exact (hpo.2.2 (by with_unfolding_all exact trivial)).elim
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hrest := (locatedOutcomeAt (uncheckedB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, vs, ar2, tgt, hro, hba, _, hwp⟩ := hrest
      have hroEq : (vs, ar2) = ([.scalar (.int .u8 42)], s1) := by
        with_unfolding_all exact Option.some.inj hro.symm
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj hroEq
      have htgtEq : tgt = b2View := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq
      cases hwp with
      | cons hbeg hw hnil =>
        rename_i started' stored'
        rcases hbeg.2 with ⟨_, hEq⟩ | ⟨hMat, _⟩
        · rw [hEq] at hw
          have hstor' : stored' = s2 := by with_unfolding_all exact Option.some.inj hw.2.2.1.symm
          exact (writeParams_nil_eq hnil).trans hstor'
        · exact absurd hMat (by with_unfolding_all intro h; cases h)
  refine ⟨.cons h01 h01u (.cons h12 h12u (.nil s2)), fun o => ?_⟩
  have hr : (SSA.Execution (language := s0Core)).result ssa s2 (retObs 42) := by
    with_unfolding_all rfl
  exact ⟨fun h => (Option.some.inj (hr.symm.trans h)).symm, fun h => h ▸ hr⟩

/-- Negative control for the relaxed `ResidualAddsMatch`, from the registered producer: the
producer's output meets `BuildsSSA`; the edit `uncheck` lowers its residual add as an unchecked
plain add and still observes `42`, keeps the project, entry, layouts, header and origin set, and
refines the Memory program; but the residual add has no `addWithOverflow` partner, so
`ResidualAddsMatch` refuses it. -/
theorem checkedAdd_unchecked_lowering_refused :
    BuildsSSA (language := s0Core) (memAdd lcbProfile 20 22) (producerOut lcbProfile 20 22) ∧
    (SSA.Execution (language := s0Core)).observes (uncheck (producerOut lcbProfile 20 22)) (retObs 42) ∧
    ((uncheck (producerOut lcbProfile 20 22)).project = (memAdd lcbProfile 20 22).project ∧
      (uncheck (producerOut lcbProfile 20 22)).entry = (memAdd lcbProfile 20 22).entry ∧
      (uncheck (producerOut lcbProfile 20 22)).layouts = (memAdd lcbProfile 20 22).layouts ∧
      ((uncheck (producerOut lcbProfile 20 22)).signatures = (memAdd lcbProfile 20 22).signatures ∧
        (uncheck (producerOut lcbProfile 20 22)).declarations = (memAdd lcbProfile 20 22).declarations) ∧
      PreservesOrigins (memAdd lcbProfile 20 22).origins (uncheck (producerOut lcbProfile 20 22)).origins ∧
      BehaviorRefinement (Memory.Execution (language := s0Core)) (SSA.Execution (language := s0Core))
        (Memory.Execution (language := s0Core)).result (SSA.Execution (language := s0Core)).result
        (memAdd lcbProfile 20 22) (uncheck (producerOut lcbProfile 20 22))) ∧
    ¬ ResidualAddsMatch (memAdd lcbProfile 20 22) (uncheck (producerOut lcbProfile 20 22)) := by
  rw [uncheck_producerOut]
  let p := lcbProfile
  obtain ⟨project, entry, layouts, header, origins, _⟩ := producerOut_builds
  obtain ⟨hmC, hmEnd⟩ := memAdd_20_22_chain p
  obtain ⟨body, hsEnd⟩ := unchecked_chain p
  obtain ⟨go, only⟩ := uncheckedEntryJump p 20 22
  have hsC := DetChain.cons go only body
  have hsObs : (SSA.Execution (language := s0Core)).observes (uncheckedOut p 20 22) (retObs 42) :=
    (hsC.observes_iff (by with_unfolding_all rfl) (fun _ h => by with_unfolding_all exact h)
      hsEnd (retObs 42)).mpr rfl
  have hRef : BehaviorRefinement (Memory.Execution (language := s0Core))
      (SSA.Execution (language := s0Core))
      (Memory.Execution (language := s0Core)).result (SSA.Execution (language := s0Core)).result
      (memAdd p 20 22) (uncheckedOut p 20 22) :=
    hsC.refines ⟨_, by with_unfolding_all rfl, hmC.toSteps⟩ ((hmEnd _).mpr rfl)
      (fun _ h => by with_unfolding_all exact h) hsEnd (by with_unfolding_all rfl)
  have sameOrigins : (uncheckedOut p 20 22).origins = (producerOut p 20 22).origins := by
    with_unfolding_all rfl
  refine ⟨producerOut_builds, hsObs,
    ⟨project, entry, layouts, header, sameOrigins ▸ origins, hRef⟩, ?_⟩
  rintro ⟨_, _, _, _, complete, _⟩
  obtain ⟨_, _, _, _, _, _, _, _, _, _, atSSA, _⟩ := complete _ _ (memAdd_residual_at p 20 22)
    ⟨⟨0, .overflow, .residual⟩, List.mem_cons_self, rfl, rfl⟩
  obtain ⟨_, _, block, idx, fn, inGraph, _, _, fetched⟩ := atSSA
  obtain ⟨_, rfl, rfl⟩ := mem_singleton_triple fn
  change block ∈ [ssaAddEntry, uncheckedB0 20 22, ssaAddB1, ssaAddB2] at inGraph
  rcases List.mem_cons.mp inGraph with rfl | rest
  · cases idx <;> cases fetched
  rcases List.mem_cons.mp rest with rfl | rest
  · cases idx <;> cases fetched
  rcases List.mem_cons.mp rest with rfl | rest
  · cases idx <;> cases fetched
  · cases List.mem_singleton.mp rest; cases idx <;> cases fetched

/-- Control 1b (`255 + 1 → status 134` with exact stderr): end-to-end execution across Memory/SSA/BIR,
`ResidualAddsMatch`, `BuildsSSA`, and `BuildsBIR`. -/
theorem checkedAdd_255_1_traps_134_exact_stderr :
    let p := lcbProfile
    (Memory.Execution (language := s0Core)).observes (memAdd p 255 1) trapObs0 ∧
    (SSA.Execution (language := s0Core)).observes (ssaAdd p 255 1) trapObs0 ∧
    (BIR.Execution (language := s0Core)).observes (birAdd p 255 1) trapObs0 ∧
    trapObs0.stderr = trapLine0.toUTF8 ∧
    ResidualAddsMatch (memAdd p 255 1) (ssaAdd p 255 1) ∧
    BuildsSSA (language := s0Core) (memAdd p 255 1) (ssaAdd p 255 1) ∧
    BuildsBIR (language := s0Core) (ssaAdd p 255 1) (birAdd p 255 1) := by
  let p := lcbProfile
  obtain ⟨hmC, hmEnd⟩ := memAdd_255_1_chain p
  obtain ⟨body, hsEnd⟩ := ssaAdd_255_1_chain p
  obtain ⟨go, only⟩ := entryJump p 255 1
  have hsC := DetChain.cons go only body
  have hView : (ssaAdd p 255 1).regView (language := s0Core) =
      (birAdd p 255 1).regView (language := s0Core) := by with_unfolding_all rfl
  have hmObs := (hmC.observes_iff (by with_unfolding_all rfl) (fun _ h => h) hmEnd trapObs0).mpr rfl
  have hsObs := (hsC.observes_iff (by with_unfolding_all rfl) (fun _ h => by with_unfolding_all exact h) hsEnd trapObs0).mpr rfl
  have hbObs : (BIR.Execution (language := s0Core)).observes (birAdd p 255 1) trapObs0 :=
    bir_observes_of_ssa_view hView hsObs
  have hRes := residualAddsMatch_memAdd_ssaAdd p 255 1
  have hRef : BehaviorRefinement (Memory.Execution (language := s0Core)) (SSA.Execution (language := s0Core))
      (Memory.Execution (language := s0Core)).result (SSA.Execution (language := s0Core)).result
      (memAdd p 255 1) (ssaAdd p 255 1) :=
    hsC.refines ⟨_, by with_unfolding_all rfl, hmC.toSteps⟩ ((hmEnd _).mpr rfl)
      (fun _ h => by with_unfolding_all exact h) hsEnd (by with_unfolding_all rfl)
  exact ⟨hmObs, hsObs, hbObs, rfl, hRes,
    ⟨rfl, rfl, rfl, ⟨rfl, rfl⟩, preservesOrigins_memAdd_ssaAdd p 255 1, hRes, hRef⟩,
    buildsBIR_ssaAdd_birAdd p (by decide) 255 1⟩

/-! ## Control 1c: Two-site checked addition (first-site trap vs second-site trap vs success) -/

/-- Two sequential guarded `addWithOverflow` sites (`orig0` for `a + b`, `orig1` for `(a + b) + c`). -/
private def birTwoSite (profile : Profile) (a b c : UInt8) : BIR s0Lang profile :=
  let b0 : Block _ _ _ :=
    ⟨⟨0⟩, [],
      [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[a]⟩) (.literal ⟨[b]⟩))],
      .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨u8Ty, .value ⟨0⟩⟩]⟩, []⟩
  let b1 : Block _ _ _ := ⟨⟨1⟩, [], [], .trap ⟨0⟩, []⟩
  let b2 : Block _ _ _ :=
    ⟨⟨2⟩, [⟨u8Ty, ⟨2⟩⟩],
      [.located orig1 (.addWithOverflow .u8 (.reg ⟨3⟩) (.reg ⟨4⟩) (.value ⟨2⟩) (.literal ⟨[c]⟩))],
      .branch (.value ⟨4⟩) ⟨⟨3⟩, []⟩ ⟨⟨4⟩, [⟨u8Ty, .value ⟨3⟩⟩]⟩, []⟩
  let b3 : Block _ _ _ := ⟨⟨3⟩, [], [], .trap ⟨1⟩, []⟩
  let b4 : Block _ _ _ := ⟨⟨4⟩, [⟨u8Ty, ⟨5⟩⟩], [], .ret (some ⟨u8Ty, .value ⟨5⟩⟩), []⟩
  ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
    [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2, b3, b4]⟩)], [],
    #[⟨.overflow, orig0⟩, ⟨.overflow, orig1⟩], [], []⟩

private def twoSiteB1View : MemoryBlock s0Lang :=
  ⟨⟨1⟩, [], [], .trap .overflow orig0, []⟩

private def twoSiteB2View (c : UInt8) : MemoryBlock s0Lang :=
  ⟨⟨2⟩, [⟨u8Ty, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩],
    [⟨orig1, .addWithOverflow .u8 ⟨⟨⟨3⟩, []⟩, .virtual⟩ ⟨⟨⟨4⟩, []⟩, .virtual⟩
      (.copy ⟨⟨⟨2⟩, []⟩, .virtual⟩) (.literal ⟨[c]⟩)⟩],
    .branch (.copy ⟨⟨⟨4⟩, []⟩, .virtual⟩) ⟨⟨3⟩, []⟩
      ⟨⟨4⟩, [⟨u8Ty, .copy ⟨⟨⟨3⟩, []⟩, .virtual⟩⟩]⟩, []⟩

private def twoSiteB3View : MemoryBlock s0Lang :=
  ⟨⟨3⟩, [], [], .trap .overflow orig1, []⟩

private def twoSiteB4View : MemoryBlock s0Lang :=
  ⟨⟨4⟩, [⟨u8Ty, ⟨⟨⟨5⟩, []⟩, .virtual⟩⟩], [],
    .ret (some ⟨u8Ty, .copy ⟨⟨⟨5⟩, []⟩, .virtual⟩⟩), []⟩

private theorem birTwoSite_first_chain :
    let p := lcbProfile
    let firstTraps := birTwoSite p 255 1 250
    let s0 := mkRegState p 0 0 [] [] []
    let s2 := mkRegState p 1 0 [⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
      [(⟨1⟩, .scalar (.bool true)), (⟨0⟩, .scalar (.int .u8 0))]
    DetChain ((BIR.Execution (language := s0Core)).step firstTraps) s0 s2 ∧
    (∀ o, (BIR.Execution (language := s0Core)).result firstTraps s2 o ↔ o = trapObs0) := by
  intro p firstTraps s0 s2
  let s1 := mkRegState p 0 1 [⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
    [(⟨1⟩, .scalar (.bool true)), (⟨0⟩, .scalar (.int .u8 0))]
  let mid0 := mkRegState p 0 0 [⟨0⟩] [] []
  let mid1 := mkRegState p 0 0 [⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 0))]
  let mid2 := mkRegState p 0 0 [⟨1⟩, ⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 0))]
  have step01 : (BIR.Execution (language := s0Core)).step firstTraps s0 s1 := by
    refine ⟨by with_unfolding_all rfl, ((locatedOutcomeAt (ssaAddB0View 255 1) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mpr ?_),
      ⟨_, by with_unfolding_all rfl⟩⟩
    refine ⟨rfl, rfl, Or.inl (by decide),
      .scalar (.int .u8 255), s0, .scalar (.int .u8 1), s0, 255, 1,
      { s1 with instruction := 0 }, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, rfl, ?_, rfl⟩
    apply Memory.WriteParams.cons (started := mid0) (stored := mid1)
    · exact ⟨List.not_mem_nil, Or.inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun, by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
    · apply Memory.WriteParams.cons (started := mid2) (stored := { s1 with instruction := 0 })
      · exact ⟨by simp [mid1, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
      · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun, by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
      · exact .nil _
  have step01u : ∀ next, (BIR.Execution (language := s0Core)).step firstTraps s0 next → next = s1 := by
    intro next ⟨_, hst, _⟩
    change (firstTraps.regView (language := s0Core)).Step s0 next at hst
    simp only [RegView.Step, s0, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hinst := (locatedOutcomeAt (ssaAddB0View 255 1) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      exact absurd hinst (Memory.addWithOverflow_virtual_cannot_exhaust
        (by with_unfolding_all rfl) (by with_unfolding_all rfl))
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hinst := (locatedOutcomeAt (ssaAddB0View 255 1) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, _, _, lv, a1, rv, a2, x, y, stored, hl, hr, hlv, hrv, hwp, rfl⟩ := hinst
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hl.symm : (lv, a1) = (.scalar (.int .u8 255), s0))
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hr.symm : (rv, a2) = (.scalar (.int .u8 1), s0))
      have hx : x = 255 := by cases hlv; rfl
      have hy : y = 1 := by cases hrv; rfl
      subst hx; subst hy
      cases hwp with
      | cons hbeg1 hw1 hwp2 =>
        rename_i started1 stored1
        rcases hbeg1.2 with ⟨_, hEq1⟩ | ⟨hMat, _⟩
        · rw [hEq1] at hw1
          have hstor1 : stored1 = mid1 := by with_unfolding_all exact Option.some.inj hw1.2.2.1.symm
          rw [hstor1] at hwp2
          cases hwp2 with
          | cons hbeg2 hw2 hwp3 =>
            rename_i started2 stored2
            rcases hbeg2.2 with ⟨_, hEq2⟩ | ⟨hMat, _⟩
            · rw [hEq2] at hw2
              have hstor2 : stored2 = { s1 with instruction := 0 } := by
                with_unfolding_all exact Option.some.inj hw2.2.2.1.symm
              rw [hstor2] at hwp3
              cases hwp3; rfl
            · exact absurd hMat (by with_unfolding_all intro h; cases h)
        · exact absurd hMat (by with_unfolding_all intro h; cases h)
  have step12 : (BIR.Execution (language := s0Core)).step firstTraps s1 s2 := by
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    with_unfolding_all exact (locatedOutcomeAt (rv := firstTraps.regView (language := s0Core)) (s := s1) (ssaAddB0View 255 1) rfl rfl).mpr ⟨rfl, .scalar (.bool true), s1, true,
        by with_unfolding_all rfl, rfl, [], s1, twoSiteB1View,
        by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, .nil _⟩
  have step12u : ∀ next, (BIR.Execution (language := s0Core)).step firstTraps s1 next → next = s2 := by
    intro next ⟨_, hst, _⟩
    change (firstTraps.regView (language := s0Core)).Step s1 next at hst
    simp only [RegView.Step, s1, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hrest := (locatedOutcomeAt (ssaAddB0View 255 1) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hpo⟩ := hrest
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hrd.symm : (val, ar) = (.scalar (.bool true), s1))
      have hfl : fl = true := by cases htst; rfl
      subst hfl
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hro.symm : (vs, ar2) = ([], s1))
      have htgtEq : tgt = twoSiteB1View := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq; exact (hpo.2.2 (by with_unfolding_all exact trivial)).elim
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hrest := (locatedOutcomeAt (ssaAddB0View 255 1) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hwp⟩ := hrest
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hrd.symm : (val, ar) = (.scalar (.bool true), s1))
      have hfl : fl = true := by cases htst; rfl
      subst hfl
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hro.symm : (vs, ar2) = ([], s1))
      have htgtEq : tgt = twoSiteB1View := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq; cases hwp; rfl
  refine ⟨.cons step01 step01u (.cons step12 step12u (.nil s2)), fun o => ?_⟩
  have hr : (BIR.Execution (language := s0Core)).result firstTraps s2 trapObs0 := by
    with_unfolding_all rfl
  exact ⟨fun h => (Option.some.inj (hr.symm.trans h)).symm, fun h => h ▸ hr⟩

private theorem birTwoSite_prefix_step0 (c : UInt8) :
    let p := lcbProfile
    let prog := birTwoSite p 20 22 c
    let s0 := mkRegState p 0 0 [] [] []
    let s1 := mkRegState p 0 1 [⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
      [(⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))]
    (BIR.Execution (language := s0Core)).step prog s0 s1 ∧
    ∀ next, (BIR.Execution (language := s0Core)).step prog s0 next → next = s1 := by
  intro p prog s0 s1
  let mid0 := mkRegState p 0 0 [⟨0⟩] [] []
  let mid1 := mkRegState p 0 0 [⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 42))]
  let mid2 := mkRegState p 0 0 [⟨1⟩, ⟨0⟩] [⟨0⟩] [(⟨0⟩, .scalar (.int .u8 42))]
  have step01 : (BIR.Execution (language := s0Core)).step prog s0 s1 := by
    refine ⟨by with_unfolding_all rfl, ((locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mpr ?_),
      ⟨_, by with_unfolding_all rfl⟩⟩
    refine ⟨rfl, rfl, Or.inl (by decide),
      .scalar (.int .u8 20), s0, .scalar (.int .u8 22), s0, 20, 22,
      { s1 with instruction := 0 }, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, rfl, ?_, rfl⟩
    apply Memory.WriteParams.cons (started := mid0) (stored := mid1)
    · exact ⟨List.not_mem_nil, Or.inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun, by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
    · apply Memory.WriteParams.cons (started := mid2) (stored := { s1 with instruction := 0 })
      · exact ⟨by simp [mid1, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
      · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun, by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
      · exact .nil _
  refine ⟨step01, fun next ⟨_, hst, _⟩ => ?_⟩
  change (prog.regView (language := s0Core)).Step s0 next at hst
  simp only [RegView.Step, s0, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
  cases hne : next.resourceExhausted with
  | true =>
    rw [ite_eq_left (by simp [hne])] at hst
    obtain ⟨_, _, outcome⟩ := hst
    have hinst := (locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl)).mp outcome
    exact absurd hinst (Memory.addWithOverflow_virtual_cannot_exhaust
      (by with_unfolding_all rfl) (by with_unfolding_all rfl))
  | false =>
    rw [ite_eq_right (by simp [hne])] at hst
    have hinst := (locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl)).mp hst
    obtain ⟨_, _, _, lv, a1, rv, a2, x, y, stored, hl, hr, hlv, hrv, hwp, rfl⟩ := hinst
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hl.symm : (lv, a1) = (.scalar (.int .u8 20), s0))
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hr.symm : (rv, a2) = (.scalar (.int .u8 22), s0))
    have hx : x = 20 := by cases hlv; rfl
    have hy : y = 22 := by cases hrv; rfl
    subst hx; subst hy
    cases hwp with
    | cons hbeg1 hw1 hwp2 =>
      rename_i started1 stored1
      rcases hbeg1.2 with ⟨_, hEq1⟩ | ⟨hMat, _⟩
      · rw [hEq1] at hw1
        have hstor1 : stored1 = mid1 := by with_unfolding_all exact Option.some.inj hw1.2.2.1.symm
        rw [hstor1] at hwp2
        cases hwp2 with
        | cons hbeg2 hw2 hwp3 =>
          rename_i started2 stored2
          rcases hbeg2.2 with ⟨_, hEq2⟩ | ⟨hMat, _⟩
          · rw [hEq2] at hw2
            have hstor2 : stored2 = { s1 with instruction := 0 } := by
              with_unfolding_all exact Option.some.inj hw2.2.2.1.symm
            rw [hstor2] at hwp3
            cases hwp3; rfl
          · exact absurd hMat (by with_unfolding_all intro h; cases h)
      · exact absurd hMat (by with_unfolding_all intro h; cases h)

private theorem birTwoSite_prefix_chain (c : UInt8) :
    let p := lcbProfile
    let prog := birTwoSite p 20 22 c
    let s0 := mkRegState p 0 0 [] [] []
    let s2 := mkRegState p 2 0 [⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨2⟩, ⟨1⟩, ⟨0⟩]
      [(⟨2⟩, .scalar (.int .u8 42)), (⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))]
    DetChain ((BIR.Execution (language := s0Core)).step prog) s0 s2 := by
  intro p prog s0 s2
  let s1 := mkRegState p 0 1 [⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
    [(⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))]
  obtain ⟨step01, step01u⟩ := birTwoSite_prefix_step0 c
  have step12 : (BIR.Execution (language := s0Core)).step prog s1 s2 := by
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    refine (locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mpr ⟨rfl,
      .scalar (.bool false), s1, false, by with_unfolding_all rfl, rfl,
      [.scalar (.int .u8 42)], s1, {twoSiteB2View c with body := []},
      by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
    with_unfolding_all
      apply Memory.WriteParams.cons
        (started := mkRegState p 2 0 [⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨1⟩, ⟨0⟩]
        [(⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))])
        (stored := s2)
    · exact ⟨by simp [s1, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun, by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
    · exact .nil _
  have step12u : ∀ next, (BIR.Execution (language := s0Core)).step prog s1 next → next = s2 := by
    intro next ⟨_, hst, _⟩
    change (prog.regView (language := s0Core)).Step s1 next at hst

    simp only [RegView.Step, s1, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hrest := (locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hpo⟩ := hrest
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hrd.symm : (val, ar) = (.scalar (.bool false), s1))
      have hfl : fl = false := by cases htst; rfl
      subst hfl
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hro.symm : (vs, ar2) = ([.scalar (.int .u8 42)], s1))
      have htgtEq : tgt = {twoSiteB2View c with body := []} := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq; exact (hpo.2.2 trivial).elim
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hrest := (locatedOutcomeAt (ssaAddB0View 20 22) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hwp⟩ := hrest
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hrd.symm : (val, ar) = (.scalar (.bool false), s1))
      have hfl : fl = false := by cases htst; rfl
      subst hfl
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hro.symm : (vs, ar2) = ([.scalar (.int .u8 42)], s1))
      have htgtEq : tgt = {twoSiteB2View c with body := []} := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq
      cases hwp with
      | cons hbeg hw hnil =>
        rename_i started' stored'
        rcases hbeg.2 with ⟨_, hEq⟩ | ⟨hMat, _⟩
        · rw [hEq] at hw
          have hstor' : stored' = s2 := Option.some.inj hw.2.2.1.symm
          exact (writeParams_nil_eq hnil).trans hstor'
        · exact absurd hMat (by intro h; cases h)
  exact .cons step01 step01u (.cons step12 step12u (.nil _))

private theorem birTwoSite_second_chain :
    let p := lcbProfile
    let secondTraps := birTwoSite p 20 22 250
    let base : AList PlaceId EarlyValue :=
      [(⟨2⟩, .scalar (.int .u8 42)), (⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))]
    let s0 := mkRegState p 0 0 [] [] []
    let s4 := mkRegState p 3 0 [⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩]
      ((⟨4⟩, .scalar (.bool true)) :: (⟨3⟩, .scalar (.int .u8 36)) :: base)
    DetChain ((BIR.Execution (language := s0Core)).step secondTraps) s0 s4 ∧
    (∀ o, (BIR.Execution (language := s0Core)).result secondTraps s4 o ↔ o = trapObs1) := by
  intro p secondTraps base s0 s4
  let s2 := mkRegState p 2 0 [⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨2⟩, ⟨1⟩, ⟨0⟩] base
  let s3 := mkRegState p 2 1 [⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩]
    ((⟨4⟩, .scalar (.bool true)) :: (⟨3⟩, .scalar (.int .u8 36)) :: base)
  let mid0 := mkRegState p 2 0 [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨2⟩, ⟨1⟩, ⟨0⟩] base
  let mid1 := mkRegState p 2 0 [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩]
    ((⟨3⟩, .scalar (.int .u8 36)) :: base)
  let mid2 := mkRegState p 2 0 [⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩]
    ((⟨3⟩, .scalar (.int .u8 36)) :: base)
  have step23 : (BIR.Execution (language := s0Core)).step secondTraps s2 s3 := by
    refine ⟨by with_unfolding_all rfl, ((locatedOutcomeAt (twoSiteB2View 250) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mpr ?_),
      ⟨_, by with_unfolding_all rfl⟩⟩
    refine ⟨rfl, rfl, Or.inl (by decide),
      .scalar (.int .u8 42), s2, .scalar (.int .u8 250), s2, 42, 250,
      { s3 with instruction := 0 }, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, rfl, ?_, rfl⟩
    apply Memory.WriteParams.cons (started := mid0) (stored := mid1)
    · exact ⟨by simp [s2, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun, by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
    · apply Memory.WriteParams.cons (started := mid2) (stored := { s3 with instruction := 0 })
      · exact ⟨by simp [mid1, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
      · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun, by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
      · exact .nil _
  have step23u : ∀ next, (BIR.Execution (language := s0Core)).step secondTraps s2 next → next = s3 := by
    intro next ⟨_, hst, _⟩
    change (secondTraps.regView (language := s0Core)).Step s2 next at hst
    simp only [RegView.Step, s2, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hinst := (locatedOutcomeAt (twoSiteB2View 250) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      exact absurd hinst (Memory.addWithOverflow_virtual_cannot_exhaust
        (by with_unfolding_all rfl) (by with_unfolding_all rfl))
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hinst := (locatedOutcomeAt (twoSiteB2View 250) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, _, _, lv, a1, rv, a2, x, y, stored, hl, hr, hlv, hrv, hwp, rfl⟩ := hinst
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hl.symm : (lv, a1) = (.scalar (.int .u8 42), s2))
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hr.symm : (rv, a2) = (.scalar (.int .u8 250), s2))
      have hx : x = 42 := by cases hlv; rfl
      have hy : y = 250 := by cases hrv; rfl
      subst hx; subst hy
      cases hwp with
      | cons hbeg1 hw1 hwp2 =>
        rename_i started1 stored1
        rcases hbeg1.2 with ⟨_, hEq1⟩ | ⟨hMat, _⟩
        · rw [hEq1] at hw1
          have hstor1 : stored1 = mid1 := by with_unfolding_all exact Option.some.inj hw1.2.2.1.symm
          rw [hstor1] at hwp2
          cases hwp2 with
          | cons hbeg2 hw2 hwp3 =>
            rename_i started2 stored2
            rcases hbeg2.2 with ⟨_, hEq2⟩ | ⟨hMat, _⟩
            · rw [hEq2] at hw2
              have hstor2 : stored2 = { s3 with instruction := 0 } := by
                with_unfolding_all exact Option.some.inj hw2.2.2.1.symm
              rw [hstor2] at hwp3
              cases hwp3; rfl
            · exact absurd hMat (by with_unfolding_all intro h; cases h)
        · exact absurd hMat (by with_unfolding_all intro h; cases h)
  have step34 : (BIR.Execution (language := s0Core)).step secondTraps s3 s4 := by
    refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
    with_unfolding_all exact (locatedOutcomeAt (rv := secondTraps.regView (language := s0Core)) (s := s3) (twoSiteB2View 250) rfl rfl).mpr ⟨rfl, .scalar (.bool true), s3, true,
        by with_unfolding_all rfl, rfl, [], s3, twoSiteB3View,
        by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, .nil _⟩
  have step34u : ∀ next, (BIR.Execution (language := s0Core)).step secondTraps s3 next → next = s4 := by
    intro next ⟨_, hst, _⟩
    change (secondTraps.regView (language := s0Core)).Step s3 next at hst
    simp only [RegView.Step, s3, mkRegState, Bool.false_eq_true, ↓reduceIte] at hst
    cases hne : next.resourceExhausted with
    | true =>
      rw [ite_eq_left (by simp [hne])] at hst
      obtain ⟨_, _, outcome⟩ := hst
      have hrest := (locatedOutcomeAt (twoSiteB2View 250) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp outcome
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hpo⟩ := hrest
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hrd.symm : (val, ar) = (.scalar (.bool true), s3))
      have hfl : fl = true := by cases htst; rfl
      subst hfl
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hro.symm : (vs, ar2) = ([], s3))
      have htgtEq : tgt = twoSiteB3View := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq; exact (hpo.2.2 (by with_unfolding_all exact trivial)).elim
    | false =>
      rw [ite_eq_right (by simp [hne])] at hst
      have hrest := (locatedOutcomeAt (twoSiteB2View 250) (by with_unfolding_all rfl)
        (by with_unfolding_all rfl)).mp hst
      obtain ⟨_, val, ar, fl, hrd, htst, vs, ar2, tgt, hro, hba, _, hwp⟩ := hrest
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hrd.symm : (val, ar) = (.scalar (.bool true), s3))
      have hfl : fl = true := by cases htst; rfl
      subst hfl
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (by with_unfolding_all exact Option.some.inj hro.symm : (vs, ar2) = ([], s3))
      have htgtEq : tgt = twoSiteB3View := by with_unfolding_all exact Option.some.inj hba.symm
      subst htgtEq; cases hwp; rfl
  refine ⟨(birTwoSite_prefix_chain 250).append (.cons step23 step23u (.cons step34 step34u (.nil s4))), fun o => ?_⟩
  have hr : (BIR.Execution (language := s0Core)).result secondTraps s4 trapObs1 := by
    with_unfolding_all rfl
  exact ⟨fun h => (Option.some.inj (hr.symm.trans h)).symm, fun h => h ▸ hr⟩

/-- Control 1c: When site 0 overflows (`255 + 1 + 250`), execution traps at site 0 (and NEVER
observes site 1); when site 0 fits and site 1 overflows (`20 + 22 + 250`), execution traps at
site 1 (and NEVER observes site 0); when both fit (`20 + 22 + 1`), execution returns 43.
All three pass `BIR.RegisterFormation`. -/
theorem two_site_checked_add_first_and_second_overflow :
    let p := lcbProfile
    let firstTraps := birTwoSite p 255 1 250
    let secondTraps := birTwoSite p 20 22 250
    let bothFit := birTwoSite p 20 22 1
    firstTraps.RegisterFormation (language := s0Core) ∧
    secondTraps.RegisterFormation (language := s0Core) ∧
    bothFit.RegisterFormation (language := s0Core) ∧
    (BIR.Execution (language := s0Core)).observes firstTraps trapObs0 ∧
    ¬ (BIR.Execution (language := s0Core)).observes firstTraps trapObs1 ∧
    (BIR.Execution (language := s0Core)).observes secondTraps trapObs1 ∧
    ¬ (BIR.Execution (language := s0Core)).observes secondTraps trapObs0 ∧
    (BIR.Execution (language := s0Core)).observes bothFit (retObs 43) := by
  let p := lcbProfile
  let firstTraps := birTwoSite p 255 1 250
  let secondTraps := birTwoSite p 20 22 250
  let bothFit := birTwoSite p 20 22 1
  have hFirstIff := birTwoSite_first_chain.1.observes_iff (by with_unfolding_all rfl)
    (fun _ h => by with_unfolding_all exact h) birTwoSite_first_chain.2
  have hFirst : (BIR.Execution (language := s0Core)).observes firstTraps trapObs0 :=
    (hFirstIff trapObs0).mpr rfl
  have hFirstNot1 : ¬ (BIR.Execution (language := s0Core)).observes firstTraps trapObs1 :=
    fun h => obs_ne_trap_site ((hFirstIff trapObs1).mp h).symm
  have hSecondIff := birTwoSite_second_chain.1.observes_iff (by with_unfolding_all rfl)
    (fun _ h => by with_unfolding_all exact h) birTwoSite_second_chain.2
  have hSecond : (BIR.Execution (language := s0Core)).observes secondTraps trapObs1 :=
    (hSecondIff trapObs1).mpr rfl
  have hSecondNot0 : ¬ (BIR.Execution (language := s0Core)).observes secondTraps trapObs0 :=
    fun h => obs_ne_trap_site ((hSecondIff trapObs0).mp h)
  -- 3. Both sites succeed (`20 + 22 + 1 = 43`): b2 → b4 (return 43).
  have hBoth : (BIR.Execution (language := s0Core)).observes bothFit (retObs 43) := by
    let base : AList PlaceId EarlyValue :=
      [(⟨2⟩, .scalar (.int .u8 42)), (⟨1⟩, .scalar (.bool false)), (⟨0⟩, .scalar (.int .u8 42))]
    let s2 := mkRegState p 2 0 [⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨2⟩, ⟨1⟩, ⟨0⟩] base
    let s3 := mkRegState p 2 1 [⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩]
      ((⟨4⟩, .scalar (.bool false)) :: (⟨3⟩, .scalar (.int .u8 43)) :: base)
    let s4 := mkRegState p 4 0 [⟨5⟩, ⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨5⟩, ⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩]
      ((⟨5⟩, .scalar (.int .u8 43)) :: (⟨4⟩, .scalar (.bool false)) :: (⟨3⟩, .scalar (.int .u8 43)) :: base)
    have step23 : (BIR.Execution (language := s0Core)).step bothFit s2 s3 := by
      refine ⟨by with_unfolding_all rfl, ((locatedOutcomeAt (twoSiteB2View 1) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mpr ?_),
        ⟨_, by with_unfolding_all rfl⟩⟩
      refine ⟨rfl, rfl, Or.inl (by decide),
        .scalar (.int .u8 42), s2, .scalar (.int .u8 1), s2, 42, 1,
        { s3 with instruction := 0 }, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, rfl, ?_, rfl⟩
      apply Memory.WriteParams.cons
        (started := mkRegState p 2 0 [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨2⟩, ⟨1⟩, ⟨0⟩] base)
        (stored := mkRegState p 2 0 [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩]
          ((⟨3⟩, .scalar (.int .u8 43)) :: base))
      · exact ⟨by simp [s2, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
      · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun, by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
      · apply Memory.WriteParams.cons
          (started := mkRegState p 2 0 [⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩]
            ((⟨3⟩, .scalar (.int .u8 43)) :: base))
          (stored := { s3 with instruction := 0 })
        · exact ⟨by simp [mkRegState], Or.inl ⟨rfl, rfl⟩⟩
        · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun, by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
        · exact .nil _
    have step34 : (BIR.Execution (language := s0Core)).step bothFit s3 s4 := by
      refine ⟨by with_unfolding_all rfl, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
      refine (locatedOutcomeAt (twoSiteB2View 1) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mpr ⟨rfl, .scalar (.bool false), s3, false,
        by with_unfolding_all rfl, rfl, [.scalar (.int .u8 43)], s3, twoSiteB4View,
        by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
      apply Memory.WriteParams.cons
        (started := mkRegState p 4 0 [⟨5⟩, ⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] [⟨4⟩, ⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩]
          ((⟨4⟩, .scalar (.bool false)) :: (⟨3⟩, .scalar (.int .u8 43)) :: base))
        (stored := s4)
      · exact ⟨by simp [s3, mkRegState], Or.inl ⟨rfl, rfl⟩⟩
      · exact ⟨⟨by with_unfolding_all rfl, nofun⟩, nofun, by with_unfolding_all rfl, by with_unfolding_all rfl, nofun⟩
      · exact .nil _
    have appendSteps : ∀ {a b c : (BIR.Execution (language := s0Core) (lang := s0Lang) (profile := p)).State},
        Steps ((BIR.Execution (language := s0Core)).step bothFit) a b →
        Steps ((BIR.Execution (language := s0Core)).step bothFit) b c →
        Steps ((BIR.Execution (language := s0Core)).step bothFit) a c := by
      intro a b c h1 h2; induction h1 with | nil => exact h2 | cons h _ ih => exact .cons h (ih h2)
    exact ⟨s4, ⟨mkRegState p 0 0 [] [] [], by with_unfolding_all rfl,
      appendSteps (birTwoSite_prefix_chain 1).toSteps (.cons step23 (.cons step34 (.nil _)))⟩, by with_unfolding_all rfl⟩
  exact ⟨by decide, by decide, by decide, hFirst, hFirstNot1, hSecond, hSecondNot0, hBoth⟩

/-! ## Section 2: Planted checked-add mutants (all 6 required mutation classes) -/

-- Mutant 2c (type-level `dst`/`flag` controls): `SSAValue EarlyTy u8Ty` (`dst`) and
-- `SSAValue EarlyTy boolTy` (`flag`) are statically distinct across `ret`, `.branch`
-- continuation arguments, `.branch` condition, and both result slots of `addWithOverflow`.

-- Positive baseline: well-typed `addWithOverflow` block using `flgV` as branch condition and
-- `dstV` as `u8Ty` continuation argument elaborates cleanly.
example (dstV : SSAValue EarlyTy u8Ty) (flgV : SSAValue EarlyTy boolTy) : SSABlock s0Lang :=
  ⟨⟨0⟩, [], [.located orig0 (.addWithOverflow .u8 (.reg dstV) (.reg flgV) (.literal ⟨[20]⟩) (.literal ⟨[22]⟩))],
    .branch (.value flgV) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨u8Ty, .value dstV⟩]⟩, []⟩

-- 2c(i): Bool overflow flag cannot be returned where a `u8Ty` value is expected.
/--
error: Application type mismatch: The argument
  flgV
has type
  SSAValue EarlyTy boolTy
but is expected to have type
  SSAValue EarlyTy u8Ty
in the application
  SSARead.value flgV
-/
#guard_msgs in
example (flgV : SSAValue EarlyTy boolTy) : SSABlock s0Lang :=
  ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .value flgV⟩), []⟩

-- 2c(ii): Bool overflow flag cannot be passed as a `u8Ty` continuation jump argument.
/--
error: Application type mismatch: The argument
  flgV
has type
  SSAValue EarlyTy boolTy
but is expected to have type
  SSAValue EarlyTy u8Ty
in the application
  SSARead.value flgV
-/
#guard_msgs in
example (dstV : SSAValue EarlyTy u8Ty) (flgV : SSAValue EarlyTy boolTy) : SSABlock s0Lang :=
  ⟨⟨0⟩, [], [.located orig0 (.addWithOverflow .u8 (.reg dstV) (.reg flgV) (.literal ⟨[20]⟩) (.literal ⟨[22]⟩))],
    .branch (.value flgV) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨u8Ty, .value flgV⟩]⟩, []⟩

-- 2c(iii): Integer sum `dst` (`u8Ty`) cannot be used as the `.branch` condition (`s0Lang.bool`).
/--
error: Application type mismatch: The argument
  dstV
has type
  SSAValue EarlyTy u8Ty
but is expected to have type
  SSAValue EarlyTy s0Lang.bool
in the application
  SSARead.value dstV
-/
#guard_msgs in
example (dstV : SSAValue EarlyTy u8Ty) (flgV : SSAValue EarlyTy boolTy) : SSABlock s0Lang :=
  ⟨⟨0⟩, [], [.located orig0 (.addWithOverflow .u8 (.reg dstV) (.reg flgV) (.literal ⟨[20]⟩) (.literal ⟨[22]⟩))],
    .branch (.value dstV) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨u8Ty, .value dstV⟩]⟩, []⟩

-- 2c(iv): `addWithOverflow`'s `dst` slot rejects a `boolTy` SSA register.
/--
error: Application type mismatch: The argument
  badDst
has type
  SSAValue EarlyTy boolTy
but is expected to have type
  SSAValue EarlyTy (s0Lang.intTy IntTy.u8)
in the application
  SSADest.reg badDst
-/
#guard_msgs in
example (badDst : SSAValue EarlyTy boolTy) (flgV : SSAValue EarlyTy boolTy) : SSAInst s0Lang :=
  .addWithOverflow .u8 (.reg badDst) (.reg flgV) (.literal ⟨[20]⟩) (.literal ⟨[22]⟩)

-- 2c(v): `addWithOverflow`'s `flag` slot rejects a `u8Ty` SSA register.
/--
error: Application type mismatch: The argument
  badFlag
has type
  SSAValue EarlyTy u8Ty
but is expected to have type
  SSAValue EarlyTy s0Lang.bool
in the application
  SSADest.reg badFlag
-/
#guard_msgs in
example (dstV : SSAValue EarlyTy u8Ty) (badFlag : SSAValue EarlyTy u8Ty) : SSAInst s0Lang :=
  .addWithOverflow .u8 (.reg dstV) (.reg badFlag) (.literal ⟨[20]⟩) (.literal ⟨[22]⟩)

/-- Mutant 2a (constant flag), 2b (inverted flag), 2c (wrong continuation value),
2d (aliased `dst`/`flag`), 2e (wrapped-on-overflow + unguarded plain add), and
2f (substituted origin) are ALL rejected by the Memory→SSA validator's `checkAdds`; 2d also
fails `RegisterFormation` and 2f also fails `BuildsBIR`. Since the 2026-12-06 reseal the exact
guard shape is the validator's (`ResidualAddsGuarded`), not `ResidualAddsMatch`'s; the
contract refuses an unchecked lowering (`checkedAdd_unchecked_lowering_refused`) and accepts a
differently shaped guard (`checkedAdd_direct_continuation_accepted`). -/
theorem checkedAdd_mutants_rejected :
    let p := lcbProfile
    -- 2a: Constant false flag on `255 + 1` (computed from `0 + 0`, so `RegisterFormation` passes!)
    let constFalseSSA : SSA s0Lang p :=
      let b0 : SSABlock s0Lang :=
        ⟨⟨0⟩, [],
          [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[255]⟩) (.literal ⟨[1]⟩)),
           .located orig0 (.addWithOverflow .u8 (.reg ⟨3⟩) (.reg ⟨4⟩) (.literal ⟨[0]⟩) (.literal ⟨[0]⟩))],
          .branch (.value ⟨4⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨u8Ty, .value ⟨0⟩⟩]⟩, []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨ssaAddEntry.id, #[b0, ssaAddB1, ssaAddB2, ssaAddEntry]⟩)], [], [], []⟩
    -- 2a(ii): Constant true flag on `20 + 22` (computed from `255 + 1`, so `RegisterFormation` passes!)
    let constTrueSSA : SSA s0Lang p :=
      let b0 : SSABlock s0Lang :=
        ⟨⟨0⟩, [],
          [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[20]⟩) (.literal ⟨[22]⟩)),
           .located orig0 (.addWithOverflow .u8 (.reg ⟨3⟩) (.reg ⟨4⟩) (.literal ⟨[255]⟩) (.literal ⟨[1]⟩))],
          .branch (.value ⟨4⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨u8Ty, .value ⟨0⟩⟩]⟩, []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨ssaAddEntry.id, #[b0, ssaAddB1, ssaAddB2, ssaAddEntry]⟩)], [], [], []⟩
    -- 2b: Inverted flag on `20 + 22` (swaps `yes` and `no` edges of `.branch`).
    let invertedSSA : SSA s0Lang p :=
      let b0 : SSABlock s0Lang :=
        ⟨⟨0⟩, [],
          [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[20]⟩) (.literal ⟨[22]⟩))],
          .branch (.value ⟨1⟩) ⟨⟨2⟩, [⟨u8Ty, .value ⟨0⟩⟩]⟩ ⟨⟨1⟩, []⟩, []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨ssaAddEntry.id, #[b0, ssaAddB1, ssaAddB2, ssaAddEntry]⟩)], [], [], []⟩
    -- 2c: Wrong continuation value (passes literal `0` instead of `.value ⟨0⟩` on `20 + 22`).
    let wrongContSSA : SSA s0Lang p :=
      let b0 : SSABlock s0Lang :=
        ⟨⟨0⟩, [],
          [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[20]⟩) (.literal ⟨[22]⟩))],
          .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨u8Ty, .literal ⟨[0]⟩⟩]⟩, []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨ssaAddEntry.id, #[b0, ssaAddB1, ssaAddB2, ssaAddEntry]⟩)], [], [], []⟩
    -- 2d: Aliased `dst`/`flag` (`dst.id = flag.id = 0`).
    let aliasedSSA : SSA s0Lang p :=
      let b0 : SSABlock s0Lang :=
        ⟨⟨0⟩, [],
          [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨0⟩) (.literal ⟨[20]⟩) (.literal ⟨[22]⟩))],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨ssaAddEntry.id, #[b0, ssaAddEntry]⟩)], [], [], []⟩
    -- 2e(i): Wrapped-on-overflow (jumps straight to continuation using wrapped sum, ignoring flag).
    let wrappedJumpSSA : SSA s0Lang p :=
      let b0 : SSABlock s0Lang :=
        ⟨⟨0⟩, [],
          [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[255]⟩) (.literal ⟨[1]⟩))],
          .jump ⟨⟨2⟩, [⟨u8Ty, .value ⟨0⟩⟩]⟩, []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨ssaAddEntry.id, #[b0, ssaAddB2, ssaAddEntry]⟩)], [], [], []⟩
    -- 2e(ii): Unguarded plain add left in SSA at `orig0`.
    let unguardedPlainSSA : SSA s0Lang p :=
      let b0 : SSABlock s0Lang :=
        ⟨⟨0⟩, [],
          [.located orig0 (.op (opcode := .arithmetic (.plain .add)) (types := [u8Ty, u8Ty]) (ty := u8Ty) (.reg ⟨0⟩) () (.cons (.literal ⟨[20]⟩) (.cons (.literal ⟨[22]⟩) .nil)) [] [])],
          .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨ssaAddEntry.id, #[b0, ssaAddEntry]⟩)], [], [], []⟩
    -- 2f: Substituted trap origin (`orig1` on trap block `b1` / `bir.sites[0]`).
    let substOrigSSA : SSA s0Lang p :=
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨ssaAddEntry.id, #[ssaAddB0 255 1, ssaAddB1 orig1, ssaAddB2, ssaAddEntry]⟩)], [], [], []⟩
    let substOrigBIR := birAdd p 255 1 #[⟨.overflow, orig1⟩]
    -- Assertions:
    constFalseSSA.RegisterFormation (language := s0Core) ∧
    !Concrete.Memory.SSAStaticCheck.checkAdds (memAdd p 255 1) constFalseSSA ∧
    constTrueSSA.RegisterFormation (language := s0Core) ∧
    !Concrete.Memory.SSAStaticCheck.checkAdds (memAdd p 20 22) constTrueSSA ∧
    !Concrete.Memory.SSAStaticCheck.checkAdds (memAdd p 20 22) invertedSSA ∧
    !Concrete.Memory.SSAStaticCheck.checkAdds (memAdd p 20 22) wrongContSSA ∧
    ¬ aliasedSSA.RegisterFormation (language := s0Core) ∧
    !Concrete.Memory.SSAStaticCheck.checkAdds (memAdd p 20 22) aliasedSSA ∧
    wrappedJumpSSA.RegisterFormation (language := s0Core) ∧
    !Concrete.Memory.SSAStaticCheck.checkAdds (memAdd p 255 1) wrappedJumpSSA ∧
    !Concrete.Memory.SSAStaticCheck.checkAdds (memAdd p 20 22) unguardedPlainSSA ∧
    !Concrete.Memory.SSAStaticCheck.checkAdds (memAdd p 255 1) substOrigSSA ∧
    ¬ BuildsBIR (language := s0Core) (ssaAdd p 255 1) substOrigBIR := by
  intro p constFalseSSA constTrueSSA invertedSSA wrongContSSA aliasedSSA wrappedJumpSSA
    unguardedPlainSSA substOrigSSA substOrigBIR
  refine ⟨by decide +kernel, by decide +kernel, by decide +kernel, by decide +kernel,
    by decide +kernel, by decide +kernel, by decide +kernel, by decide +kernel,
    by decide +kernel, by decide +kernel, by decide +kernel, by decide +kernel, ?_⟩
  intro built
  obtain ⟨entry, site, _, origins⟩ := trapsMatch_site (slot := ⟨0⟩) built.2.2.1
    (List.mem_singleton_self _) (List.mem_cons_of_mem _ List.mem_cons_self) rfl rfl
    (by decide) rfl rfl
  have substituted : some orig1 = some entry.origin := by
    with_unfolding_all exact congrArg (Option.map (·.origin)) site
  exact (by decide : orig0 ≠ orig1) ((Option.some.inj substituted).trans origins).symm

theorem memory_addWithOverflow_aliased_stuck (profile : Profile)
    (mem : Memory s0Lang profile) (st next : MemoryRegisters s0Core profile)
    (logical startDefs exhausting : Bool) :
    ¬ mem.InstructionStepWith st next logical startDefs
      (.addWithOverflow .u8 ⟨⟨⟨0⟩, []⟩, .virtual⟩ ⟨⟨⟨0⟩, []⟩, .virtual⟩
        (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)) exhausting :=
  Memory.addWithOverflow_aliased_stuck rfl rfl rfl

/-! ## Section 3: Frame-slot budget (2-slot passes, 1-slot fails) and `RegisterFormation` -/

private def birSingleAdd (profile : Profile) : BIR s0Lang profile :=
  let b0 : Block _ _ _ :=
    ⟨⟨0⟩, [],
      [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[20]⟩) (.literal ⟨[22]⟩))],
      .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
  ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
    [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩


open StageInterfaceControls.SSAFixtures in
private def finalSingleAddSSA (p : Profile) : SSA lowering p :=
  ssa p ⟨⟨0⟩, #[⟨⟨0⟩, [],
    [.located addOrigin (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (byteRead 20) (byteRead 22))],
    .ret (some ⟨byteTy, .value ⟨0⟩⟩), []⟩]⟩

open StageInterfaceControls.SSAFixtures in
private def finalSingleAddBIR (p : Profile) : BIR lowering p :=
  bir p ⟨⟨0⟩, #[⟨⟨0⟩, [],
    [.located addOrigin (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (byteRead 20) (byteRead 22))],
    .ret (some ⟨byteTy, .value ⟨0⟩⟩), []⟩]⟩

/-- A two-result addition uses exactly two slots in the final build stage. -/
theorem checkedAdd_slot_budget_2_passes_1_fails :
    let p2 := lcbProfile 2
    let p1 := lcbProfile 1
    let ssa2 := finalSingleAddSSA p2
    let bir2 := finalSingleAddBIR p2
    let ssa1 := finalSingleAddSSA p1
    let bir1 := finalSingleAddBIR p1
    ssa2.frameSlots = 2 ∧
    bir2.frameSlots = 2 ∧
    bir2.WF (language := s0Core) ∧
    BuildsBIR (language := s0Core) ssa2 bir2 ∧
    ¬ bir1.WF (language := s0Core) ∧
    ¬ BuildsBIR (language := s0Core) ssa1 bir1 ∧
    (Concrete.BIR.Build.buildEntry (language := s0Core)).run ssa1 =
      .error (.resource (Concrete.BIR.Build.frameSlotRefusal 2 1)) ∧
    (Concrete.BIR.Build.buildEntry (language := s0Core)).refusal ssa1
      (.resource (Concrete.BIR.Build.frameSlotRefusal 2 1)) := by
  intro p2 p1 ssa2 bir2 ssa1 bir1
  have wf2 := (Concrete.SSA.checkHandoff_iff (language := s0Core) ssa2).mp (by with_unfolding_all rfl)
  have wf1 := (Concrete.SSA.checkHandoff_iff (language := s0Core) ssa1).mp (by with_unfolding_all rfl)
  have success := (Concrete.BIR.Build.build_validated (language := s0Core)).1 ssa2 bir2 wf2 rfl
  exact ⟨rfl, rfl, success.1, success.2.1,
    fun h => (by decide : ¬ 2 ≤ 1) h.2.2.1,
    fun h => (by decide : ¬ 2 ≤ 1) h.2.2.2.2.1,
    rfl, (Concrete.BIR.Build.build_validated (language := s0Core)).2 ssa1 _ wf1 rfl⟩

/-- Control 3b: `RegisterFormation` positive controls (`u8`/`u32` checked-add, zero-slot self-loop
with `maxBIRSlots = 0`, parameterized loop) and negative controls (sibling-block non-dominance,
diamond non-dominance, unreachable use-before-def, unreachable `.invalid`, malformed `u32` literal,
out-of-bounds trap slot; aliased `dst`/`flag` is covered in `checkedAdd_mutants_rejected`). -/
theorem registerFormation_controls :
    let p := lcbProfile
    let p0 := lcbProfile 0
    let goodU8 := birAdd p 20 22
    let goodU32 : BIR s0Lang p :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [.located orig0 (.addWithOverflow .u32 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[20, 0, 0, 0]⟩) (.literal ⟨[22, 0, 0, 0]⟩))],
          .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩
      let b1 : Block _ _ _ := ⟨⟨1⟩, [], [], .trap ⟨0⟩, []⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .ret (some ⟨u32Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u32Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2]⟩)], [], #[⟨.overflow, orig0⟩], [], []⟩
    let zeroLoop : BIR s0Lang p0 :=
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩]⟩)], [], #[], [], []⟩
    let paramLoop : BIR s0Lang p :=
      let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .jump ⟨⟨1⟩, [⟨u8Ty, .literal ⟨[1]⟩⟩]⟩, []⟩
      let b1 : Block _ _ _ :=
        ⟨⟨1⟩, [⟨u8Ty, ⟨0⟩⟩],
          [.located orig0 (.addWithOverflow .u8 (.reg ⟨1⟩) (.reg ⟨2⟩) (.value ⟨0⟩) (.literal ⟨[1]⟩))],
          .branch (.value ⟨2⟩) ⟨⟨1⟩, [⟨u8Ty, .value ⟨1⟩⟩]⟩ ⟨⟨2⟩, []⟩, []⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2]⟩)], [], #[], [], []⟩
    let siblingNonDom : BIR s0Lang p :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[1]⟩) (.literal ⟨[1]⟩))],
          .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩
      let b1 : Block _ _ _ :=
        ⟨⟨1⟩, [],
          [.located orig1 (.op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) (.reg ⟨2⟩) () (.cons (.literal ⟨[7]⟩) .nil) [] [])],
          .ret (some ⟨u8Ty, .value ⟨2⟩⟩), []⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .value ⟨2⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2]⟩)], [], #[], [], []⟩
    let diamondNonDom : BIR s0Lang p :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[1]⟩) (.literal ⟨[1]⟩))],
          .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩
      let b1 : Block _ _ _ :=
        ⟨⟨1⟩, [],
          [.located orig1 (.op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) (.reg ⟨2⟩) () (.cons (.literal ⟨[7]⟩) .nil) [] [])],
          .jump ⟨⟨3⟩, []⟩, []⟩
      let b2 : Block _ _ _ := ⟨⟨2⟩, [], [], .jump ⟨⟨3⟩, []⟩, []⟩
      let b3 : Block _ _ _ := ⟨⟨3⟩, [], [], .ret (some ⟨u8Ty, .value ⟨2⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2, b3]⟩)], [], #[], [], []⟩
    let deadUseBeforeDef : SSA s0Lang p :=
      let b0 : SSABlock s0Lang := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
      let dead : SSABlock s0Lang :=
        ⟨⟨1⟩, [],
          [.located orig0 (.op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) (.reg ⟨1⟩) () (.cons (.value ⟨0⟩) .nil) [] []),
           .located orig1 (.op (opcode := .read) (types := [u8Ty]) (ty := u8Ty) (.reg ⟨0⟩) () (.cons (.literal ⟨[1]⟩) .nil) [] [])],
          .ret (some ⟨u8Ty, .value ⟨1⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, dead]⟩)], [], [], []⟩
    let deadInvalid : SSA s0Lang p :=
      let b0 : SSABlock s0Lang := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
      let dead : SSABlock s0Lang := ⟨⟨1⟩, [], [], .invalid, []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0, dead]⟩)], [], [], []⟩
    let badLitU32 : BIR s0Lang p :=
      let b0 : Block _ _ _ :=
        ⟨⟨0⟩, [],
          [.located orig0 (.addWithOverflow .u32 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[20]⟩) (.literal ⟨[22, 0, 0, 0]⟩))],
          .ret (some ⟨u32Ty, .value ⟨0⟩⟩), []⟩
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u32Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩
    let badTrapSlot : BIR s0Lang p := { goodU8 with sites := #[] }
    goodU8.RegisterFormation (language := s0Core) ∧
    goodU32.RegisterFormation (language := s0Core) ∧
    zeroLoop.frameSlots = 0 ∧
    zeroLoop.RegisterFormation (language := s0Core) ∧
    zeroLoop.WF (language := s0Core) ∧
    paramLoop.RegisterFormation (language := s0Core) ∧
    ¬ siblingNonDom.RegisterFormation (language := s0Core) ∧
    ¬ diamondNonDom.RegisterFormation (language := s0Core) ∧
    ¬ deadUseBeforeDef.RegisterFormation (language := s0Core) ∧
    ¬ deadInvalid.RegisterFormation (language := s0Core) ∧
    ¬ badLitU32.RegisterFormation (language := s0Core) ∧
    ¬ badTrapSlot.RegisterFormation (language := s0Core) := by
  intro p p0 goodU8 goodU32 zeroLoop paramLoop siblingNonDom diamondNonDom
    deadUseBeforeDef deadInvalid badLitU32 badTrapSlot
  have hZeroView : (zeroLoop.regView (language := s0Core)).metaView =
      ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
        [(ctrlMain, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩]⟩)],
        [], [(ctrlMain, [])], [], []⟩ := by
    with_unfolding_all rfl
  have hZeroMemWF : (zeroLoop.regView (language := s0Core)).metaView.ViewWF (language := s0Core) := by
    rw [hZeroView]
    have hNodup1 : [ctrlMain].Nodup := List.nodup_cons.mpr ⟨List.not_mem_nil, List.nodup_nil⟩
    refine ⟨?_, List.mem_cons_self, (fun _ h => nomatch h), (fun _ h => nomatch h),
      ⟨List.nodup_nil, ⟨List.nodup_nil, (fun _ h => nomatch h)⟩, (fun _ _ h => nomatch h)⟩,
      ⟨List.nodup_nil, (fun _ _ h => nomatch h)⟩,
      (Concrete.Memory.checkLayoutsMatch_iff _ _).mp (by with_unfolding_all rfl),
      (Concrete.Memory.checkHandoffTables_iff _).mp (by with_unfolding_all rfl),
      (Concrete.Memory.checkOpSignatures_iff _).mp (by with_unfolding_all rfl)⟩
    refine ⟨hNodup1, hNodup1, hNodup1, List.nodup_nil,
      (fun _ _ h => by obtain ⟨rfl, rfl⟩ := mem_singleton_pair h; exact List.nodup_nil),
      (fun _ _ h => nomatch h), ?_⟩
    intro fn ls gr h
    obtain ⟨rfl, rfl, rfl⟩ := mem_singleton_triple h
    refine ⟨List.nodup_nil, ⟨by decide, ⟨_, List.mem_cons_self, rfl⟩, ?_⟩,
      ⟨⟨[], some u8Ty⟩, rfl, ⟨_, List.mem_cons_self, rfl, rfl⟩, ?_⟩⟩
    · intro blk hblk edge hedge
      rcases List.mem_singleton.mp hblk with rfl
      rcases List.mem_singleton.mp hedge with rfl
      exact ⟨_, List.mem_cons_self, rfl, rfl⟩
    · intro blk hblk
      rcases List.mem_singleton.mp hblk with rfl
      exact ⟨trivial, fun _ h => nomatch h⟩
  have hZeroWF : zeroLoop.WF (language := s0Core) := by
    refine ⟨by decide, ?_, by decide, ?_, (fun _ h => nomatch h), ⟨hZeroMemWF, ?_, by with_unfolding_all rfl⟩⟩
    · intro fn hfn blk hblk slot htrap
      rcases List.mem_singleton.mp hfn with rfl
      rcases List.mem_singleton.mp hblk with rfl
      cases htrap
    · intro orig h
      have h' : orig ∈ ([] : List Origin) := by with_unfolding_all exact h
      cases h'
    · intro fn hf block hb op ho
      with_unfolding_all
        cases List.mem_singleton.mp hf
        cases List.mem_singleton.mp hb
        cases ho
  exact ⟨by decide, by decide, rfl, by decide, hZeroWF, by decide,
    by decide, by decide, by decide, by decide, by decide, by decide⟩

/-! ## Section 4: `firstUnsupported` (`u8` vs `u32`), selected emitter, calls, helper jobs,
and LLVM-success / LCB-resource contrast -/

private def birU32 (profile : Profile) : BIR s0Lang profile :=
  let b0 : Block _ _ _ :=
    ⟨⟨0⟩, [],
      [.located orig0 (.addWithOverflow .u32 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[20, 0, 0, 0]⟩) (.literal ⟨[22, 0, 0, 0]⟩))],
      .ret (some ⟨u32Ty, .value ⟨0⟩⟩), []⟩
  ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u32Ty⟩)],
    [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩

private def birBodyU32InU8 (profile : Profile) : BIR s0Lang profile :=
  let b0 : Block _ _ _ :=
    ⟨⟨0⟩, [],
      [.located orig0 (.addWithOverflow .u32 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[1, 0, 0, 0]⟩) (.literal ⟨[2, 0, 0, 0]⟩))],
      .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
  ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩)],
    [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], [], #[], [], []⟩

private def birUnreachCall (profile : Profile) : BIR s0Lang profile :=
  let b0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
  let dead : Block _ _ _ :=
    ⟨⟨1⟩, [], [.located orig1 (.call ctrlHelper (some ⟨u8Ty, .reg ⟨0⟩⟩) [] [])],
      .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
  let h0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[1]⟩⟩), []⟩
  ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩), (ctrlHelper, ⟨[], some u8Ty⟩)],
    [(ctrlMain, [], ⟨⟨0⟩, #[b0, dead]⟩), (ctrlHelper, [], ⟨⟨0⟩, #[h0]⟩)], [], #[], [], []⟩

private def birReachCall (profile : Profile) : BIR s0Lang profile :=
  let b0 : Block _ _ _ :=
    ⟨⟨0⟩, [], [.located orig1 (.call ctrlHelper (some ⟨u8Ty, .reg ⟨0⟩⟩) [] [])],
      .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
  let h0 : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[1]⟩⟩), []⟩
  ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some u8Ty⟩), (ctrlHelper, ⟨[], some u8Ty⟩)],
    [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩), (ctrlHelper, [], ⟨⟨0⟩, #[h0]⟩)], [], #[], [], []⟩

private def lcbWordFn (n : Nat) : Source.Function :=
  ⟨.word, #[], #[], #[⟨#[], #[], .ret (.literal (.word (BitVec.ofNat 32 n)))⟩]⟩

private def dummyLLVMOut (p : Profile) : LLVMInput p :=
  ⟨⟨[llvmBodyDefinition, .label .entry,
     .terminator (.ret (.integer .u32, .immediate (.natural 42))), .endFunction]⟩,
   ⟨launcherItems []⟩, #[]⟩

private def dummyLCBOut (p : Profile) (extra : AList FnId FunctionJob := []) : LCBInput p :=
  ⟨lcbWordFn 42, extra, #[], (Runtime.qbeDiagnostics []).toUTF8⟩

/-- Control 4a & 4b: `u8` vs `u32` across LCB and LLVM (`firstUnsupported`, `firstUnsupportedRule`,
`emitGuarded`), plus unreachable vs entry-reachable calls (`requiresLCBLinking` precedes
`firstUnsupported` on LCB, `CallSupported` fires on LLVM). -/
theorem firstUnsupported_and_emitGuarded_controls :
    let lcb := lcbProfile
    let llvm := llvmProfile
    let u8LCB := birSingleAdd lcb
    let u8LLVM := birSingleAdd llvm
    let u32LCB := birU32 lcb
    let u32LLVM := birU32 llvm
    let bodyU32LCB := birBodyU32InU8 lcb
    let unreachLCB := birUnreachCall lcb
    let reachLCB := birReachCall lcb
    let reachLLVM := birReachCall llvm
    -- Width policy: `u8` accepted on both, `u32` accepted on LLVM and refused on LCB (rev 1).
    firstUnsupported (language := s0Core) u8LCB = none ∧
    firstUnsupported (language := s0Core) u8LLVM = none ∧
    firstUnsupported (language := s0Core) u32LLVM = none ∧
    firstUnsupported (language := s0Core) u32LCB =
      some (.unsupportedWidth .u32 ctrlMain .signatureResult) ∧
    firstUnsupported (language := s0Core) bodyU32LCB =
      some (.unsupportedWidth .u32 ctrlMain (.instruction ⟨0⟩ 0)) ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.IntWidthSupported, 2⟩).isNone = true ∧
    -- `emitGuarded` enforces `firstUnsupported` on `u32` LCB while allowing `u32` LLVM:
    (emitGuarded (language := s0Core) (profile := lcb) (fun _ => .ok (dummyLCBOut lcb)) u32LCB).isOk = false ∧
    (emitGuarded (language := s0Core) (profile := llvm) (fun _ => .ok (dummyLLVMOut llvm)) u32LLVM).isOk = true ∧
    -- Unreachable call allowed (`requiresLCBLinking = false`, `firstUnsupported = none`);
    -- entry-reachable call refused with `.lcbLinkingUnavailable` on LCB and `.unsupportedFeature` on LLVM.
    unreachLCB.requiresLCBLinking = false ∧
    firstUnsupported (language := s0Core) unreachLCB = none ∧
    reachLCB.requiresLCBLinking = true ∧
    firstUnsupported (language := s0Core) reachLCB =
      some (.unsupportedCall .reachableInternalCall (some ctrlHelper) ctrlMain (.instruction ⟨0⟩ 0)) ∧
    (match emitGuarded (language := s0Core) (profile := lcb) (fun _ => .ok (dummyLCBOut lcb)) reachLCB with
      | .error .lcbLinkingUnavailable => true
      | _ => false) = true ∧
    (match emitGuarded (language := s0Core) (profile := llvm) (fun _ => .ok (dummyLLVMOut llvm)) reachLLVM with
      | .error (.unsupportedFeature _ (.unsupportedCall .reachableInternalCall (some fn) _ _)) => fn == ctrlHelper
      | _ => false) = true := by
  decide


open StageInterfaceControls.SSAFixtures in
private def finalWidthRefusalBIR (p : Profile) : BIR lowering p :=
  ⟨ctrlProj, ctrlMain, [(ctrlMain, ⟨[], some (lowering.intTy .u32)⟩)],
    [(ctrlMain, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [],
      .ret (some ⟨lowering.intTy .u32, .literal ⟨[42, 0, 0, 0]⟩⟩), []⟩]⟩)], [], #[], [], []⟩

/-- The final contracts reject spurious refusals and mismatched feature causes. -/
theorem always_refusing_emitter_and_wrong_rule_rejected :
    let lcb := lcbProfile
    let llvm := llvmProfile
    let refuse := StageFailure.unsupportedProfile ⟨`bogus, 99⟩
    let badLCB := (registry (StageInterfaceControls.backendControlPassesWithEmit lcb fun _ => .error refuse)).emit
    let badLLVM := (registry (StageInterfaceControls.backendControlPassesWithEmit llvm fun _ => .error refuse)).emit
    ¬ badLCB.Validated ∧ ¬ badLLVM.Validated ∧
    ¬ badLCB.refusal (finalWidthRefusalBIR lcb) (.unsupportedProfile ⟨BackendPolicy.intWidthRule.name, 2⟩) ∧
    ¬ badLCB.refusal (finalWidthRefusalBIR lcb)
      (.unsupportedFeature lcb (.unsupportedOperation .addWithOverflow ctrlMain .signatureResult)) := by
  intro lcb llvm refuse badLCB badLLVM
  have wf (p : Profile) (formed : (finalSingleAddSSA p).WF (language := s0Core))
      (ok : Concrete.BIR.Build.build (finalSingleAddSSA p) = .ok (finalSingleAddBIR p)) :
      (finalSingleAddBIR p).WF (language := s0Core) :=
    Concrete.BIR.Build.build_wf_register ok formed
  refine ⟨?_, ?_, ?_, ?_⟩
  · intro valid
    have formed := (Concrete.SSA.checkHandoff_iff (language := s0Core) (finalSingleAddSSA lcb)).mp
      (by with_unfolding_all rfl)
    have refusal := valid.2 (finalSingleAddBIR lcb) _ (wf lcb formed rfl) rfl
    rcases refusal with ⟨_, eq⟩ | ⟨_, _, eq⟩ | ⟨_, _, _, _, eq⟩ | ⟨_, _, _, _, _, _, _, _, eq⟩ <;> dsimp only [refuse] at eq <;> cases eq
  · intro valid
    have formed := (Concrete.SSA.checkHandoff_iff (language := s0Core) (finalSingleAddSSA llvm)).mp
      (by with_unfolding_all rfl)
    rcases valid.2 (finalSingleAddBIR llvm) _ (wf llvm formed rfl) rfl with ⟨_, eq⟩ | ⟨_, _, _, eq⟩ <;>
      dsimp only [refuse] at eq <;> cases eq
  · intro refusal
    rcases refusal with ⟨_, eq⟩ | ⟨_, _, eq⟩ | ⟨_, _, _, _, eq⟩ | ⟨_, _, _, _, _, _, _, _, eq⟩ <;> cases eq
  · intro refusal
    rcases refusal with ⟨_, eq⟩ | ⟨_, _, eq⟩ | ⟨_, _, cause, scan, eq⟩ | ⟨_, _, _, _, _, _, _, _, eq⟩
    · cases eq
    · cases eq
    · have actual : firstUnsupported (language := s0Core) (finalWidthRefusalBIR lcb) =
          some (.unsupportedWidth .u32 ctrlMain .signatureResult) := rfl
      have found : firstUnsupported (language := s0Core) (finalWidthRefusalBIR lcb) = some cause := scan
      rw [actual] at found
      cases Option.some.inj found
      cases eq
    · cases eq

/-- Control 4d: Missing helper job fails `LCBEncoding` and `EmitsLCB`, while supplying the helper's
keyed `FunctionJob` with a distinct symbol passes `EmitsLCB`. -/
theorem missing_helper_job_rejected_and_present_accepted :
    let lcb := lcbProfile
    let birTwoFn := birUnreachCall lcb
    let missingHelperOut : LCBInput lcb := dummyLCBOut lcb []
    let helperJob : FunctionJob :=
      { code :=
        { symbol := { namespaceName := "concrete", name := "concrete_helper", exported := false }
          body := lcbWordFn 1
          abi := planAbi (lcbWordFn 1)
          layout := planFrame (lcbWordFn 1) } }
    let fullOut : LCBInput lcb := dummyLCBOut lcb [(ctrlHelper, helperJob)]
    ¬ LCBEncoding s0Core birTwoFn missingHelperOut ∧
    ¬ EmitsLCB s0Core birTwoFn missingHelperOut ∧
    EmitsLCB s0Core birTwoFn fullOut := by
  intro lcb birTwoFn missingHelperOut helperJob fullOut
  have hMissing : ¬ LCBEncoding s0Core birTwoFn missingHelperOut := by
    intro hEnc
    have hMem : ctrlHelper ∈ birTwoFn.entry :: List.map Prod.fst missingHelperOut.additionalJobs :=
      (hEnc.2.2.2.2.2.2.1 ctrlHelper).mp (List.mem_cons_of_mem _ List.mem_cons_self)
    rcases List.mem_singleton.mp hMem with hEq
    exact (by decide : ctrlHelper ≠ ctrlMain) hEq
  have hRef : BehaviorRefinement (BIR.Execution (language := s0Core))
      (LCBInput.Execution (profile := lcb) s0Core.operands.Event birTwoFn.project)
      (BIR.Execution (language := s0Core)).result
      (LCBInput.Execution (profile := lcb) s0Core.operands.Event birTwoFn.project).result
      birTwoFn fullOut := by
    let p0 := mkRegState lcb 0 0 [] [] []
    let q0 : Option Source.State := some ⟨0, 0, #[]⟩
    have hpRes : (BIR.Execution (language := s0Core)).result birTwoFn p0 (retObs 42) := by
      with_unfolding_all rfl
    have hqRes : (LCBInput.Execution (profile := lcb) s0Core.operands.Event birTwoFn.project).result
        fullOut q0 (retObs 42) := by
      with_unfolding_all rfl
    exact (DetChain.nil q0).refines ⟨p0, by with_unfolding_all rfl, .nil p0⟩ hpRes
      (fun _ h => by with_unfolding_all exact h)
      (fun o => ⟨fun h => (Option.some.inj (hqRes.symm.trans h)).symm, fun h => h ▸ hqRes⟩)
      (by with_unfolding_all rfl)
  have hEmits : EmitsLCB s0Core birTwoFn fullOut := by
    refine ⟨rfl, by cbv, ?_, ?_, rfl, ⟨[], rfl, rfl⟩, hRef,
      by decide, by decide, ?_, by decide, ?_⟩
    · intro pair hpair
      rcases List.mem_singleton.mp hpair with rfl
      cbv
    · exact List.nodup_cons.mpr ⟨by decide, List.nodup_cons.mpr ⟨List.not_mem_nil, List.nodup_nil⟩⟩
    · intro fn; simp [birTwoFn, birUnreachCall, fullOut, dummyLCBOut, List.map]
    · intro fn hfn blk hblk slot htrap
      rcases List.mem_cons.mp hfn with rfl | hfn2
      · rcases List.mem_cons.mp hblk with rfl | hblk2
        · cases htrap
        · rcases List.mem_singleton.mp hblk2 with rfl; cases htrap
      · rcases List.mem_singleton.mp hfn2 with rfl
        rcases List.mem_singleton.mp hblk with rfl; cases htrap
  exact ⟨hMissing, fun h => hMissing h.2.2.2, hEmits⟩


/-- LCB rejects an oversized trap table before encoding. The LLVM stage applies the same capacity
(audit 2026-12-11, B1) and accepts a formed, supported input within it. -/
theorem llvm_success_vs_lcb_trapCapacity_resource
    (birLCB : BIR s0Lang lcbProfile) (birLLVM : BIR s0Lang llvmProfile)
    (hOverLCB : LCBInput.trapCapacity < birLCB.sites.size)
    (hWithinLLVM : ¬ LCBInput.trapCapacity < birLLVM.sites.size)
    (wf : birLLVM.WF (language := s0Core))
    (supported : firstUnsupported (language := s0Core) birLLVM = none) :
    let lcbEntry : Stage (BIR s0Lang lcbProfile) StageFailure (LCBInput lcbProfile) :=
      (registry (StageInterfaceControls.backendControlPasses _)).emit
    let llvmEntry : Stage (BIR s0Lang llvmProfile) StageFailure (LLVMInput llvmProfile) :=
      (registry (StageInterfaceControls.backendControlPasses _)).emit
    lcbEntry.run birLCB = .error (.resource (LCBInput.trapCapacityRefusal birLCB.sites.size)) ∧
    lcbEntry.refusal birLCB (.resource (LCBInput.trapCapacityRefusal birLCB.sites.size)) ∧
    ∃ out, llvmEntry.run birLLVM = .ok out := by
  intro lcbEntry llvmEntry
  refine ⟨?_, Or.inl ⟨hOverLCB, rfl⟩, ?_⟩
  · change emitGuarded (language := s0Core) (Concrete.Backend.ValidateEmit.emit (language := s0Core)) birLCB = _
    refine (Concrete.Backend.ValidateEmit.emitGuarded_emit_lcb (language := s0Core) birLCB).trans ?_
    unfold Concrete.Backend.EmitLCB.emitBIR Concrete.Backend.EmitLCB.emitBIRUnvalidated
    simp only [lcbProfile, bne_self_eq_false, Bool.false_eq_true, hOverLCB,
      ↓reduceIte, throw, throwThe, MonadExceptOf.throw, bind, Except.bind]
    rfl
  · obtain ⟨out, emitted, _⟩ := Concrete.Backend.EmitLLVM.emitBIR_ok_of_wf rfl wf supported
    refine ⟨out, ?_⟩
    change emitGuarded (language := s0Core) (Concrete.Backend.ValidateEmit.emit (language := s0Core)) birLLVM = _
    exact (Concrete.Backend.ValidateEmit.emitGuarded_emit_llvm (language := s0Core) birLLVM
      hWithinLLVM).trans emitted

section FinalCarrier

open StageInterfaceControls.SSAFixtures

private def finalGuard (body : List (SSAOp lowering)) : SSABlock lowering :=
  { guardedAdd 20 22 with body }

private def finalGuardGraph (guard : SSABlock lowering) : SSAGraph lowering :=
  ⟨addEntry.id, #[guard, ⟨⟨1⟩, [], [], .trap .overflow addOrigin, []⟩, addContinuation, addEntry]⟩

example :
    let guard := guardedAdd 20 22
    (finalGuardGraph guard).BlockGuardsAddWithOverflow guard .u8 addOrigin ⟨0⟩ ⟨1⟩
      (byteRead 20) (byteRead 22) ⟨⟨2⟩, [⟨byteTy, .value ⟨0⟩⟩]⟩ addContinuation ⟨2⟩ := by
  intro guard
  exact ⟨by decide, rfl, ⟨⟨1⟩, []⟩, ⟨⟨1⟩, [], [], .trap .overflow addOrigin, []⟩, rfl, rfl,
    by simp [finalGuardGraph], rfl,
    rfl, rfl, rfl, by simp [finalGuardGraph], rfl, by decide, rfl, 0, rfl, rfl⟩

example :
    let guard := finalGuard ((guardedAdd 20 22).body ++
      [.synthetic (.entryPrologue main) (.transfer [] [])])
    ¬ (finalGuardGraph guard).BlockGuardsAddWithOverflow guard .u8 addOrigin ⟨0⟩ ⟨1⟩
      (byteRead 20) (byteRead 22) ⟨⟨2⟩, [⟨byteTy, .value ⟨0⟩⟩]⟩ addContinuation ⟨2⟩ := by
  intro guard h
  have last := h.2.1
  cases last

end FinalCarrier

end StageInterfaceControls.CheckedAddControls
