import Concrete.Memory
import Concrete.BIR.Build
import Concrete.Validation.RegisterFormation
import ConcreteChecks.StageInterfaces.SSAFixtures
import ConcreteChecks.StageInterfaces.Refinement
import ConcreteChecks.StageInterfaces.TrapsMatch

namespace StageInterfaceControls.D5BIR

open Concrete.BIR.Build Concrete.Contracts Concrete.Interfaces
open ConcreteSpec Core Core.SourcePathSpan StageInterface

private abbrev s0Lang : CoreLanguage := sliceLanguage slice0
private abbrev s0Low : LoweringLanguage s0Lang.operands.Ty := sliceLoweringLanguage slice0

private def mainFn : FnId := ⟨⟨⟨⟨"d5"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by decide⟩, ⟨"main"⟩⟩


private def otherProject : Project :=
  Project.singleton mainSourcePath (SourceText.ofBytes [97, 9, 99])

private theorem otherProject_ne_tabProject : otherProject ≠ tabProject := by
  intro h
  have hb := congrArg (fun p => (p.fileAt ⟨0⟩).map fun f => f.source.bytes[2]?) h
  have hDiff : some (some (99 : Nat)) ≠ some (some 98) := by decide
  exact hDiff hb

private def span0 : FileSpan := ⟨⟨0⟩, 0, 1, 1, 1⟩
private def span1 : FileSpan := ⟨⟨0⟩, 2, 3, 1, 3⟩
private def span2 : FileSpan := ⟨⟨0⟩, 0, 2, 1, 1⟩


private def orig0 : Origin := ⟨⟨0⟩, span0, ⟨.function mainFn, ⟨[]⟩⟩⟩
private def orig1 : Origin := ⟨⟨1⟩, span1, ⟨.function mainFn, ⟨[]⟩⟩⟩
private def orig2 : Origin := ⟨⟨2⟩, span2, ⟨.function mainFn, ⟨[]⟩⟩⟩

private def dummyRule : RuleId := ⟨`StageInterfaceControls.D5BIR.unused, 1⟩

/-- Build a Slice 0 `Passes` bundle whose `buildBIR` field is `fn`. -/
private def passesWithBuildBIR (profile : Profile)
    (fn : SSA s0Low profile → Except StageFailure (BIR s0Low profile)) : Passes slice0 profile where
  lex _ := .error (.missingFile ⟨0⟩)
  elaborate _ := .error (.invalidTree ⟨0⟩)
  checkCore _ := .error (.fragment (.unsupportedSlice slice0))
  lowerCore _ := .error (.invalidInput dummyRule)
  lowerUnchecked _ := .error (.invalidInput dummyRule)
  lowerMemory _ := .error (.invalidInput dummyRule)
  buildSSA _ := .error (.invalidInput dummyRule)
  buildBIR := fn
  emit _ := .error (.invalidInput dummyRule)

private def productionPasses (p : Profile) : Passes slice0 p :=
  passesWithBuildBIR p build

private theorem production_validated (p : Profile) :
    (registry (productionPasses p)).buildBIR.Validated :=
  build_registered_validated _ rfl

section FinalCarrier

open StageInterfaceControls.SSAFixtures

example :
    let p := profile .lcb 3
    (registry (productionPasses p)).buildBIR.run (ssaAdd p 20 22) =
      .ok (birAdd p 20 22) := rfl

example :
    let p := profile .lcb 2
    (registry (productionPasses p)).buildBIR.run (ssaAdd p 20 22) =
      .error (.resource (frameSlotRefusal 3 2)) := rfl

example :
    let p := profile .llvm 0
    (registry (productionPasses p)).buildBIR.run (ssaReturning p ⟨17⟩ 42) =
      .ok (birReturning p ⟨17⟩ 42) := rfl

-- The final stage certifies both the formed success and the measured slot refusal.
example :
    let p := profile .lcb 3
    let input := ssaAdd p 20 22
    let output := birAdd p 20 22
    BIR.WF (language := language) output ∧ BuildsBIR (language := language) input output := by
  intro p input output
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  have success := (production_validated p).1 input output wf rfl
  exact ⟨success.1, success.2.1⟩

example :
    let p := profile .lcb 2
    let input := ssaAdd p 20 22
    (registry (productionPasses p)).buildBIR.refusal input (.resource (frameSlotRefusal 3 2)) := by
  intro p input
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  exact (production_validated p).2 input _ wf rfl


private def helperFn : FnId := { mainFn with name := ⟨"helper"⟩ }

private def helperOrigin : Origin := ⟨⟨1⟩, span1, ⟨.function helperFn, ⟨[]⟩⟩⟩

private def multiFnSSA (p : Profile) : SSA lowering p :=
  let entry : SSABlock lowering := ⟨⟨0⟩, [], [], .trap .abort orig0, []⟩
  let helper : SSAGraph lowering := ⟨⟨0⟩, #[
    ⟨⟨0⟩, [], [.located helperOrigin
      (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (byteRead 10) (byteRead 20))],
      .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩,
    ⟨⟨1⟩, [], [], .trap .overflow helperOrigin, []⟩,
    ⟨⟨2⟩, [], [], .ret (some ⟨byteTy, .value ⟨0⟩⟩), []⟩]⟩
  ⟨tabProject, mainFn, [(mainFn, ⟨[], some byteTy⟩), (helperFn, ⟨[], some byteTy⟩)],
    [(mainFn, [], ⟨⟨0⟩, #[entry]⟩), (helperFn, [], helper)], [], [], []⟩

/-- The slot ceiling is per frame, while trap indices are allocated across the program. -/
theorem cross_function_slots_and_trap_table :
    let p1 := profile .lcb 1
    let p2 := profile .lcb 2
    let failed := (registry (productionPasses p1)).buildBIR
    let passed := (registry (productionPasses p2)).buildBIR
    let bound := .resource (frameSlotRefusal 2 1)
    failed.run (multiFnSSA p1) = .error bound ∧ failed.refusal (multiFnSSA p1) bound ∧
    ∃ output, passed.run (multiFnSSA p2) = .ok output ∧ passed.success (multiFnSSA p2) output ∧
      output.frameSlots = 2 ∧ output.sites = #[⟨.abort, orig0⟩, ⟨.overflow, helperOrigin⟩] ∧
      (do let (_, entry) ← AList.lookup output.functions mainFn
          let block ← entry.blocks[0]?
          pure block.ending) = some (.trap ⟨0⟩) ∧
      (do let (_, helper) ← AList.lookup output.functions helperFn
          let block ← helper.blocks[1]?
          pure block.ending) = some (.trap ⟨1⟩) := by
  intro p1 p2 failed passed bound
  have wf1 := (Concrete.SSA.checkHandoff_iff (language := language) (multiFnSSA p1)).mp (by decide +kernel)
  have wf2 := (Concrete.SSA.checkHandoff_iff (language := language) (multiFnSSA p2)).mp (by decide +kernel)
  exact ⟨rfl, (production_validated p1).2 _ _ wf1 rfl, _, rfl,
    (production_validated p2).1 _ _ wf2 rfl |>.2, rfl, rfl, rfl, rfl⟩

private def buildMutant {p : Profile} (run : SSA lowering p → Except StageFailure (BIR lowering p)) :
    Stage (SSA lowering p) StageFailure (BIR lowering p) :=
  (registry (passesWithBuildBIR p run)).buildBIR

private def finalTwoSite (p : Profile) : SSA lowering p :=
  { ssa p ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (byteRead 100) (byteRead 100))],
        .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩,
      ⟨⟨1⟩, [], [], .trap .overflow orig0, []⟩,
      ⟨⟨2⟩, [], [.located orig1 (.addWithOverflow .u8 (.reg ⟨2⟩) (.reg ⟨3⟩) (.value ⟨0⟩) (byteRead 100))],
        .branch (.value ⟨3⟩) ⟨⟨3⟩, []⟩ ⟨⟨4⟩, []⟩, []⟩,
      ⟨⟨3⟩, [], [], .trap .overflow orig1, []⟩,
      ⟨⟨4⟩, [], [], .ret (some ⟨byteTy, .value ⟨2⟩⟩), []⟩,
      ⟨⟨5⟩, [], [], .trap .abort orig2, []⟩]⟩ with project := tabProject }

private def finalMutableLocal (p : Profile) : SSA lowering p :=
  { ssaReturning p ⟨0⟩ 42 with
    functions := [(main, [(⟨0⟩, byteTy)], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨byteTy, byteRead 42⟩), []⟩]⟩)]
    layouts := [(main, [(⟨0⟩, Layout.scalar 1 1)])]
    mutableLocals := [(main, [⟨0⟩])] }

private def finalZeroSlotLoop (p : Profile) : SSA lowering p :=
  ssa p ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩]⟩

-- A successful build cannot substitute a different return literal: the SSA entry
-- returns 42 at once, so the BIR returning 43 fails `BIR.PreservesProgram`.
example :
    let p := profile .lcb 0
    ¬ (buildMutant (p := p) fun _ => build (ssaReturning p ⟨0⟩ 43)).Validated := by
  intro p valid
  let input := ssaReturning p ⟨0⟩ 42
  let output := birReturning p ⟨0⟩ 43
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  have built := (valid.1 input output wf rfl).2.1
  let start := (input.regView (language := language)).entryState
  have sourceResult : (SSA.Execution (language := language)).result input start
      (.returned 42 ByteArray.empty) := by with_unfolding_all rfl
  have safe := stationarySafe (SSA.Execution (language := language)) input start _
    (fun _ h => by with_unfolding_all exact h) sourceResult
  have targetResult : (BIR.Execution (language := language)).result output start
      (.returned 43 ByteArray.empty) := by with_unfolding_all rfl
  obtain ⟨matched, _, _⟩ := built.refines safe
  obtain ⟨q, reached, result, _⟩ := matched start _
    ⟨start, by with_unfolding_all rfl, .nil _⟩ targetResult
  obtain rfl := reachableTerminal _ _ start _ (fun _ h => by with_unfolding_all exact h)
    sourceResult q reached
  have same := Option.some.inj (sourceResult.symm.trans result)
  cases same

-- Changing the kind of the issued trap breaks `TrapsMatch`.
example :
    let p := profile .lcb 3
    let output := birAdd p 20 22 #[⟨.abort, addOrigin⟩]
    ¬ (buildMutant (p := p) fun _ => .ok output).Validated := by
  intro p output valid
  let input := ssaAdd p 20 22
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  have built := (valid.1 input output wf rfl).2.1
  obtain ⟨entry, site, kinds, _⟩ := trapsMatch_site (slot := ⟨0⟩) built.2.2.1
    (List.mem_singleton_self _) (List.mem_cons_of_mem _ List.mem_cons_self) rfl rfl
    (by decide) rfl rfl
  have abort : some (TrapKind.abort : TrapKind) = some entry.kind := by
    with_unfolding_all exact congrArg (Option.map (·.kind)) site
  cases (Option.some.inj abort).trans kinds

-- Swapping two same-kind slots changes the diagnostic site, which `TrapsMatch` refuses.
example :
    let p := profile .lcb 4
    let _input := finalTwoSite p
    let bad (output : BIR lowering p) := { output with sites := #[⟨.overflow, orig1⟩, ⟨.overflow, orig0⟩, ⟨.abort, orig2⟩] }
    ¬ (buildMutant (p := p) fun s => (build s).map bad).Validated := by
  intro p input bad valid
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  let output := (build input).toOption.get (by with_unfolding_all rfl)
  have built := (valid.1 input (bad output) wf (by with_unfolding_all rfl)).2.1
  obtain ⟨entry, site, _, origins⟩ := trapsMatch_site (slot := ⟨0⟩) built.2.2.1
    (List.mem_singleton_self _) (List.mem_cons_of_mem _ List.mem_cons_self) rfl
    (by with_unfolding_all rfl) (by with_unfolding_all decide) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl)
  have swapped : some orig1 = some entry.origin := by
    with_unfolding_all exact congrArg (Option.map (·.origin)) site
  have wrong := (Option.some.inj swapped).trans origins
  have ids := congrArg Origin.operation wrong
  cases ids

-- An empty trap table leaves slot 0 of the entry's trap terminator dangling, which
-- `TrapSlotsWF` refuses.
example :
    let p := profile .lcb 3
    let output := birAdd p 20 22 #[]
    ¬ output.TrapSlotsWF ∧ ¬ (buildMutant (p := p) fun _ => .ok output).Validated := by
  intro p output
  have dangling : ¬ output.TrapSlotsWF := by
    intro slots
    obtain ⟨entry, site⟩ := slots _ (List.mem_singleton_self _) _
      (List.mem_cons_of_mem _ List.mem_cons_self) ⟨0⟩ rfl
    have empty : (none : Option TrapEntry) = some entry := site
    cases empty
  refine ⟨dangling, fun valid => dangling ?_⟩
  let input := ssaAdd p 20 22
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  exact (valid.1 input output wf rfl).2.1.2.1

-- A well-formed one-slot table whose entry names another origin: every issued slot resolves,
-- so `TrapSlotsWF` holds, and `TrapsMatch` refuses the origin.
example :
    let p := profile .lcb 3
    let output := birAdd p 20 22 #[⟨.overflow, orig1⟩]
    output.TrapSlotsWF ∧ ¬ (buildMutant (p := p) fun _ => .ok output).Validated := by
  intro p output
  refine ⟨?_, fun valid => ?_⟩
  · intro fn member block included slot ending
    cases List.mem_singleton.mp member
    rcases List.mem_cons.mp included with rfl | included
    · cases ending
    rcases List.mem_cons.mp included with rfl | included
    · cases ending
      exact ⟨_, rfl⟩
    rcases List.mem_cons.mp included with rfl | included
    · cases ending
    rcases List.mem_cons.mp included with rfl | included
    · cases ending
    · cases included
  let input := ssaAdd p 20 22
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  have built := (valid.1 input output wf rfl).2.1
  obtain ⟨entry, site, _, origins⟩ := trapsMatch_site (slot := ⟨0⟩) built.2.2.1
    (List.mem_singleton_self _) (List.mem_cons_of_mem _ List.mem_cons_self) rfl rfl
    (by decide) rfl rfl
  have other : some orig1 = some entry.origin := by
    with_unfolding_all exact congrArg (Option.map (·.origin)) site
  have ids := congrArg Origin.operation ((Option.some.inj other).trans origins)
  cases ids

example :
    let p := profile .lcb 0
    ¬ (buildMutant (p := p) fun _ => .ok { birReturning p ⟨0⟩ 42 with project := otherProject }).Validated := by
  intro p valid
  let input : SSA lowering p := { ssaReturning p ⟨0⟩ 42 with project := tabProject }
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  exact otherProject_ne_tabProject ((valid.1 input _ wf rfl).2.1.1)

example :
    let p := profile .lcb 0
    ¬ (buildMutant (p := p) fun s => (build s).map fun b => { b with mutableLocals := [] }).Validated := by
  intro p valid
  let input := finalMutableLocal p
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  obtain ⟨output, built⟩ := build_ok_of_wf wf (by decide)
  have ok : (build input).map (fun b => { b with mutableLocals := [] }) =
      .ok ({ output with mutableLocals := [] } : BIR lowering p) := congrArg (Except.map (fun b : BIR lowering p => ({ b with mutableLocals := [] } : BIR lowering p))) built
  have wrong : ([] : AList FnId (List PlaceId)) = [(main, [⟨0⟩])] :=
    (valid.1 input { output with mutableLocals := [] } wf ok).2.2
  cases wrong

-- A slot-limit refusal is invalid for a zero-slot loop.
example :
    let p := profile .lcb 0
    ¬ (buildMutant (p := p) fun _ => .error (.resource (frameSlotRefusal 0 0))).Validated := by
  intro p valid
  let input := finalZeroSlotLoop p
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  exact (by decide : ¬ 0 < 0) ((valid.2 input _ wf rfl).2.2.2)

-- A refusal must cite the registered revision of the frame-slot rule.
example :
    let p := profile .lcb 2
    let bad : ResourceRefusal := ⟨⟨`Concrete.Interfaces.BIR.frameSlots, 2⟩, 3, 2⟩
    ¬ (buildMutant (p := p) fun _ => .error (.resource bad)).Validated := by
  intro p bad valid
  let input := ssaAdd p 20 22
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  have wrong : 2 = 1 := congrArg RuleId.rev (valid.2 input _ wf rfl).1
  cases wrong

-- An accepted BIR must remain within the final carrier's slot budget.
example :
    let p := profile .lcb 2
    ¬ (buildMutant (p := p) fun _ => .ok (birAdd p 20 22)).Validated := by
  intro p valid
  let input := ssaAdd p 20 22
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  exact (by decide : ¬ 3 ≤ 2) ((valid.1 input (birAdd p 20 22) wf rfl).1.2.2.1)

example :
    let p := profile .lcb 0
    ¬ (buildMutant (p := p) fun _ => .error (.invalidInput dummyRule)).Validated := by
  intro p valid
  let input := ssaReturning p ⟨0⟩ 42
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  exact valid.2 input _ wf rfl

end FinalCarrier

end StageInterfaceControls.D5BIR
