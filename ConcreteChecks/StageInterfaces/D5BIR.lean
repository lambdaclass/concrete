import Concrete.Memory
import Concrete.BIR.Build
import Concrete.Validation.RegisterFormation
import ConcreteChecks.StageInterfaces.SSAFixtures
import ConcreteChecks.StageInterfaces.Refinement
import ConcreteChecks.StageInterfaces.TrapsMatch

namespace StageInterfaceControls.D5BIR

open Concrete.BIR.Build Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces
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
    (registry (productionPasses p)).buildBIR.run (ssaAdd p 20 22, 0) =
      .ok (birAdd p 20 22) := rfl

example :
    let p := profile .lcb 2
    (registry (productionPasses p)).buildBIR.run (ssaAdd p 20 22, 0) =
      .error (.resource (frameSlotRefusal 3 2)) := rfl

example :
    let p := profile .llvm 0
    (registry (productionPasses p)).buildBIR.run (ssaReturning p ⟨17⟩ 42, 0) =
      .ok (birReturning p ⟨17⟩ 42) := rfl

-- The final stage certifies both the formed success and the measured slot refusal.
example :
    let p := profile .lcb 3
    let input := ssaAdd p 20 22
    let output := birAdd p 20 22
    BIR.WF (language := language) output ∧ BuildsBIR (language := language) input output := by
  intro p input output
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  have success := (production_validated p).1 (input, 0) output wf rfl
  exact ⟨success.1, success.2.1⟩

example :
    let p := profile .lcb 2
    let input := ssaAdd p 20 22
    (registry (productionPasses p)).buildBIR.refusal (input, 0) (.resource (frameSlotRefusal 3 2)) := by
  intro p input
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  exact (production_validated p).2 (input, 0) _ wf rfl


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
    failed.run (multiFnSSA p1, 0) = .error bound ∧ failed.refusal (multiFnSSA p1, 0) bound ∧
    ∃ output, passed.run (multiFnSSA p2, 0) = .ok output ∧ passed.success (multiFnSSA p2, 0) output ∧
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
    (production_validated p2).1 (_, 0) _ wf2 rfl |>.2, rfl, rfl, rfl, rfl⟩

private def buildMutant {p : Profile} (run : SSA lowering p → Except StageFailure (BIR lowering p)) :
    Stage (SSA lowering p × Nat) StageFailure (BIR lowering p) :=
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
  have built := (valid.1 (input, 0) output wf rfl).2.1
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
  have built := (valid.1 (input, 0) output wf rfl).2.1
  obtain ⟨entry, site, kinds, _⟩ := trapsMatch_site (slot := ⟨0⟩) built.2.2.1
    (List.mem_singleton_self _) (List.mem_cons_of_mem _ List.mem_cons_self) rfl rfl
    (by decide) rfl rfl
  have abort : some (TrapKind.abort : TrapKind) = some entry.kind := by
    with_unfolding_all exact congrArg (Option.map (·.kind)) site
  cases (Option.some.inj abort).trans kinds

/-! ### Trap-table controls on the registered builder

`trapPairSSA` returns 42 from its entry block; two unreachable blocks trap with `.overflow` at
`orig0` and at `orig1`, so the input already carries both origins. The registered builder gives it a
two-entry trap table. Each control edits that output in one place and proves every other
`BuildsBIR` clause, carried from the builder's own `BuildsBIR` where the edit keeps the field: the
entry returns 42 at once in both programs, so the behavior clause composes, and the targeted clause
alone refuses the edit, also through the registered stage's `Validated`. -/

private def trapPairSSA (p : Profile) : SSA lowering p :=
  ssa p ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨byteTy, byteRead 42⟩), []⟩,
    ⟨⟨1⟩, [], [], .trap .overflow orig0, []⟩, ⟨⟨2⟩, [], [], .trap .overflow orig1, []⟩]⟩

private abbrev trapProfile : Profile := profile .lcb 0

private theorem trapPair_wf : (trapPairSSA trapProfile).WF (language := language) :=
  (Concrete.SSA.checkHandoff_iff (language := language) _).mp (by decide +kernel)

/-- The registered builder's output for `trapPairSSA`: the trap blocks issue slots 0 and 1 of a
two-entry table. -/
private def trapPairBIR (p : Profile) : BIR lowering p :=
  bir p ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨byteTy, byteRead 42⟩), []⟩,
    ⟨⟨1⟩, [], [], .trap ⟨0⟩, []⟩, ⟨⟨2⟩, [], [], .trap ⟨1⟩, []⟩]⟩
    #[⟨.overflow, orig0⟩, ⟨.overflow, orig1⟩]

private theorem trapPair_build : build (trapPairSSA trapProfile) = .ok (trapPairBIR trapProfile) := rfl

/-- The registered builder's output for `trapPairSSA`, with its `BuildsBIR` evidence. -/
private theorem trapPair_built :
    ∃ output, build (trapPairSSA trapProfile) = .ok output ∧
      BuildsBIR (language := language) (trapPairSSA trapProfile) output := by
  obtain ⟨output, built⟩ := build_ok_of_wf trapPair_wf (by decide +kernel)
  exact ⟨output, built, ((production_validated trapProfile).1 (_, 0) output trapPair_wf built).2.1⟩

/-- Two BIR programs that observe the same result, with the same trace, at their entry states. -/
private theorem birEntryRefines {p : Profile} {b b' : BIR lowering p} {o : ConcreteSpec.Transition.Observation}
    (source : (BIR.Execution (language := language)).result b ((b.regView (language := language)).entryState) o)
    (target : (BIR.Execution (language := language)).result b' ((b'.regView (language := language)).entryState) o)
    (traces : (BIR.Execution (language := language)).trace b ((b.regView (language := language)).entryState) =
      (BIR.Execution (language := language)).trace b' ((b'.regView (language := language)).entryState)) :
    BehaviorRefinement (BIR.Execution (language := language)) (BIR.Execution (language := language))
      (BIR.Execution (language := language)).result (BIR.Execution (language := language)).result b b' :=
  stationaryRefines _ _ _ _ _ _ o o (fun _ => Iff.rfl) (fun _ => Iff.rfl) source target source
    (fun _ => ⟨fun h => (Option.some.inj (target.symm.trans h)).symm, fun h => h ▸ target⟩) traces

set_option maxRecDepth 8192 in
private theorem trapPair_trace : (BIR.Execution (language := language)).trace (trapPairBIR trapProfile) (((trapPairBIR trapProfile).regView (language := language)).entryState) = [] := by
  with_unfolding_all rfl

/-- The targeted edit for `TrapsMatch`: reverse the trap table. On the two-entry table it exchanges
the entries, so each trap slot names the other origin while every slot still resolves. -/
private def reverseSites {p : Profile} (b : BIR lowering p) : BIR lowering p :=
  { b with sites := b.sites.toList.reverse.toArray }

/-- The edit applied to the builder's output, written out: the table entries exchanged. -/
private def swappedBIR (p : Profile) : BIR lowering p :=
  bir p ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨byteTy, byteRead 42⟩), []⟩,
    ⟨⟨1⟩, [], [], .trap ⟨0⟩, []⟩, ⟨⟨2⟩, [], [], .trap ⟨1⟩, []⟩]⟩
    #[⟨.overflow, orig1⟩, ⟨.overflow, orig0⟩]

private theorem reverseSites_trapPair : reverseSites (trapPairBIR trapProfile) = swappedBIR trapProfile := rfl

set_option maxRecDepth 8192 in
private theorem swapped_trace : (BIR.Execution (language := language)).trace (swappedBIR trapProfile) (((swappedBIR trapProfile).regView (language := language)).entryState) = [] := by
  with_unfolding_all rfl

/-- Every slot that resolved still resolves: the table keeps its size. -/
private theorem reverseSites_trapSlotsWF {p : Profile} {b : BIR lowering p} (wf : b.TrapSlotsWF) :
    (reverseSites b).TrapSlotsWF := by
  intro fn member block included slot ending
  obtain ⟨entry, site⟩ := wf fn member block included slot ending
  have bound : slot.index < b.sites.size := by
    rcases Nat.lt_or_ge slot.index b.sites.size with inside | outside
    · exact inside
    · rw [Array.getElem?_eq_none outside] at site
      cases site
  have bound' : slot.index < (reverseSites b).sites.size := by
    simpa [reverseSites] using bound
  exact ⟨_, Array.getElem?_eq_getElem bound'⟩

set_option maxRecDepth 8192 in
/-- `TrapsMatch` alone refuses the exchanged table: the edited output keeps the project, entry,
declarations, functions and frame slots, every slot still resolves, the origin set is unchanged,
and it observes what the builder's output observes; but the slot of the trap at `orig0` now names
`orig1`. -/
example :
    let input := trapPairSSA trapProfile
    ∃ output, build input = .ok output ∧ BuildsBIR (language := language) input output ∧
      let edited := reverseSites output
      (edited.project = input.project ∧ edited.TrapSlotsWF ∧ PreservesOrigins input.origins edited.origins ∧
        edited.frameSlots ≤ trapProfile.maxBIRSlots ∧ BIR.EntryMatches (language := language) input edited ∧
        BIR.PreservesProgram (language := language) input edited) ∧
      ¬ edited.TrapsMatch input ∧
      ¬ (buildMutant (p := trapProfile) fun s => (build s).map reverseSites).Validated := by
  intro input
  obtain ⟨output, built, builds⟩ := trapPair_built
  have ⟨project, slots, _, origins, frame, entry, refines⟩ := builds
  have hout : output = trapPairBIR trapProfile := Except.ok.inj (built.symm.trans trapPair_build)
  have forward : ∀ o ∈ (reverseSites output).origins, o ∈ output.origins := by
    subst hout; rw [reverseSites_trapPair]; decide +kernel
  have backward : ∀ o ∈ output.origins, o ∈ (reverseSites output).origins := by
    subst hout; rw [reverseSites_trapPair]; decide +kernel
  have unmatched : ¬ (reverseSites output).TrapsMatch input := by
    intro traps
    subst hout
    obtain ⟨entry, site, _, origins⟩ := trapsMatch_site (slot := ⟨0⟩) traps
      (List.mem_singleton_self _) (List.mem_cons_of_mem _ List.mem_cons_self) rfl
      (by with_unfolding_all rfl) (by with_unfolding_all decide) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl)
    have exchanged : some orig1 = some entry.origin := by
      with_unfolding_all exact congrArg (Option.map (·.origin)) site
    have ids := congrArg Origin.operation ((Option.some.inj exchanged).trans origins)
    cases ids
  refine ⟨output, built, builds, ⟨project, reverseSites_trapSlotsWF slots,
      ⟨fun o member => origins.1 o (forward o member),
        fun o member => backward o (origins.2 o member)⟩, frame, entry,
      behaviorTrans refines (birEntryRefines (o := .returned 42 ByteArray.empty) ?_ ?_ ?_)⟩, unmatched, fun valid => unmatched ?_⟩
  · subst hout; with_unfolding_all rfl
  · subst hout; rw [reverseSites_trapPair]; with_unfolding_all rfl
  · subst hout; rw [reverseSites_trapPair]; exact trapPair_trace.trans swapped_trace.symm
  · exact (valid.1 (input, 0) (reverseSites output) trapPair_wf (congrArg (Except.map reverseSites) built)).2.1.2.2.1

/-- A block with a trap slot past every table: no SSA block has its identifier. -/
private def danglingBlock : BIRBlockOf lowering := ⟨⟨3⟩, [], [], .trap ⟨7⟩, []⟩

/-- The targeted edit for `TrapSlotsWF`: every graph gains `danglingBlock`. -/
private def addDangling {p : Profile} (b : BIR lowering p) : BIR lowering p :=
  { b with functions := List.map (fun row => (row.1, row.2.1,
      { row.2.2 with blocks := row.2.2.blocks.push danglingBlock })) b.functions }

/-- The edit applied to the builder's output, written out. -/
private def danglingBIR (p : Profile) : BIR lowering p :=
  bir p ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨byteTy, byteRead 42⟩), []⟩,
    ⟨⟨1⟩, [], [], .trap ⟨0⟩, []⟩, ⟨⟨2⟩, [], [], .trap ⟨1⟩, []⟩, danglingBlock]⟩
    #[⟨.overflow, orig0⟩, ⟨.overflow, orig1⟩]

private theorem addDangling_trapPair : addDangling (trapPairBIR trapProfile) = danglingBIR trapProfile := rfl

set_option maxRecDepth 8192 in
private theorem dangling_trace : (BIR.Execution (language := language)).trace (danglingBIR trapProfile) (((danglingBIR trapProfile).regView (language := language)).entryState) = [] := by
  with_unfolding_all rfl

/-- Every block of the builder's graph remains, with its trap slot and the same table. -/
private theorem addDangling_trapsMatch {p : Profile} {s : SSA lowering p} {b : BIR lowering p}
    (matched : b.TrapsMatch s) : (addDangling b).TrapsMatch s := by
  intro fn member block included kind origin trap
  obtain ⟨after, inAfter, sameFn, next, inNext, sameId, rest⟩ :=
    matched fn member block included kind origin trap
  refine ⟨_, List.mem_map.mpr ⟨after, inAfter, rfl⟩, sameFn, next, ?_, sameId, rest⟩
  simp only [Array.toList_push, List.mem_append, List.mem_singleton]
  exact .inl inNext

set_option maxRecDepth 8192 in
/-- `TrapSlotsWF` alone refuses the dangling slot: the edited output keeps the project, entry,
declarations, trap table, origins and frame slots, every SSA trap keeps its matching slot, and it
observes what the builder's output observes; but the added block's slot 7 resolves in no table
entry. -/
example :
    let input := trapPairSSA trapProfile
    ∃ output, build input = .ok output ∧ BuildsBIR (language := language) input output ∧
      let edited := addDangling output
      (edited.project = input.project ∧ edited.TrapsMatch input ∧ PreservesOrigins input.origins edited.origins ∧
        edited.frameSlots ≤ trapProfile.maxBIRSlots ∧ BIR.EntryMatches (language := language) input edited ∧
        BIR.PreservesProgram (language := language) input edited) ∧
      ¬ edited.TrapSlotsWF ∧
      ¬ (buildMutant (p := trapProfile) fun s => (build s).map addDangling).Validated := by
  intro input
  obtain ⟨output, built, builds⟩ := trapPair_built
  have ⟨project, _, traps, origins, frame, entry, refines⟩ := builds
  have hout : output = trapPairBIR trapProfile := Except.ok.inj (built.symm.trans trapPair_build)
  have sameOrigins : (addDangling output).origins = output.origins := by
    subst hout; rw [addDangling_trapPair]; with_unfolding_all rfl
  have sameSlots : (addDangling output).frameSlots = output.frameSlots := by
    subst hout; rw [addDangling_trapPair]; with_unfolding_all rfl
  have dangling : ¬ (addDangling output).TrapSlotsWF := by
    intro slots
    cases rows : output.functions with
    | nil => subst hout; with_unfolding_all cases rows
    | cons row rest =>
      have member : (row.1, row.2.1, { row.2.2 with blocks := row.2.2.blocks.push danglingBlock }) ∈
          (addDangling output).functions := by
        unfold addDangling
        rw [rows]
        exact List.mem_map_of_mem (f := fun (row : FnId × LocalTypes EarlyTy × BIRGraph lowering) =>
          (row.1, row.2.1, { row.2.2 with blocks := row.2.2.blocks.push danglingBlock })) List.mem_cons_self
      obtain ⟨entry, site⟩ := slots _ member danglingBlock (by simp) ⟨7⟩ rfl
      have none : output.sites[7]? = none := by subst hout; with_unfolding_all rfl
      change output.sites[7]? = some entry at site
      rw [none] at site
      cases site
  refine ⟨output, built, builds, ⟨project, addDangling_trapsMatch traps, sameOrigins ▸ origins,
      sameSlots ▸ frame, entry, behaviorTrans refines (birEntryRefines (o := .returned 42 ByteArray.empty) ?_ ?_ ?_)⟩, dangling,
      fun valid => dangling ?_⟩
  · subst hout; with_unfolding_all rfl
  · subst hout; rw [addDangling_trapPair]; with_unfolding_all rfl
  · subst hout; rw [addDangling_trapPair]; exact trapPair_trace.trans dangling_trace.symm
  · exact (valid.1 (input, 0) (addDangling output) trapPair_wf (congrArg (Except.map addDangling) built)).2.1.2.1

example :
    let p := profile .lcb 0
    ¬ (buildMutant (p := p) fun _ => .ok { birReturning p ⟨0⟩ 42 with project := otherProject }).Validated := by
  intro p valid
  let input : SSA lowering p := { ssaReturning p ⟨0⟩ 42 with project := tabProject }
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  exact otherProject_ne_tabProject ((valid.1 (input, 0) _ wf rfl).2.1.1)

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
    (valid.1 (input, 0) { output with mutableLocals := [] } wf ok).2.2
  cases wrong

-- A slot-limit refusal is invalid for a zero-slot loop.
example :
    let p := profile .lcb 0
    ¬ (buildMutant (p := p) fun _ => .error (.resource (frameSlotRefusal 0 0))).Validated := by
  intro p valid
  let input := finalZeroSlotLoop p
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  exact (by decide : ¬ 0 < 0) ((valid.2 (input, 0) _ wf rfl).2.2.2)

-- A refusal must cite the registered revision of the frame-slot rule.
example :
    let p := profile .lcb 2
    let bad : ResourceRefusal := ⟨⟨`Concrete.Interfaces.BIR.frameSlots, 2⟩, 3, 2⟩
    ¬ (buildMutant (p := p) fun _ => .error (.resource bad)).Validated := by
  intro p bad valid
  let input := ssaAdd p 20 22
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  have wrong : 2 = 1 := congrArg RuleId.rev (valid.2 (input, 0) _ wf rfl).1
  cases wrong

-- An accepted BIR must remain within the final carrier's slot budget.
example :
    let p := profile .lcb 2
    ¬ (buildMutant (p := p) fun _ => .ok (birAdd p 20 22)).Validated := by
  intro p valid
  let input := ssaAdd p 20 22
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  exact (by decide : ¬ 3 ≤ 2) ((valid.1 (input, 0) (birAdd p 20 22) wf rfl).1.2.2.1)

example :
    let p := profile .lcb 0
    ¬ (buildMutant (p := p) fun _ => .error (.invalidInput dummyRule)).Validated := by
  intro p valid
  let input := ssaReturning p ⟨0⟩ 42
  have wf := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  exact valid.2 (input, 0) _ wf rfl

end FinalCarrier

end StageInterfaceControls.D5BIR
