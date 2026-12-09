import ConcreteChecks.KernelRefl
import ConcreteChecks.StageInterfaces.Memory.EntryReentry
open Concrete Concrete.Memory Concrete.Interfaces Concrete.Contracts ConcreteSpec.Transition ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
/-! The helper branches on overflow of `p + 255`. At 7 it re-enters with 0.
At 0 the add yields 255 without overflow, the helper returns, and main returns 42. -/

namespace StageInterfaceControls.EntryReentry.Terminating
open StageInterfaceControls.EntryReentry

private abbrev bool := EarlyTy.scalar .bool
private abbrev sum : MemoryPlace EarlyTy u8 := ⟨⟨⟨2⟩,[]⟩,.virtual⟩
private abbrev carry : MemoryPlace EarlyTy bool := ⟨⟨⟨3⟩,[]⟩,.virtual⟩
private def test : EarlyMemBlock slice0 :=
  ⟨⟨0⟩,[⟨uT,p⟩],[⟨origin,.beginLifetime ⟨2⟩⟩,⟨origin,.beginLifetime ⟨3⟩⟩,
    ⟨origin,.addWithOverflow .u8 sum carry (.copy p) (.literal ⟨[255]⟩)⟩],
    .branch (.copy carry) ⟨⟨2⟩,[]⟩ ⟨⟨3⟩,[]⟩,[]⟩
private def back : EarlyMemBlock slice0 :=
  ⟨⟨2⟩,[],[⟨origin,.endLifetime ⟨3⟩⟩,⟨origin,.endLifetime ⟨2⟩⟩],
    .jump ⟨⟨0⟩,[⟨uT,.literal ⟨[0]⟩⟩]⟩,[]⟩
private def doneBlock : EarlyMemBlock slice0 := ⟨⟨3⟩,[],[],.ret none,[]⟩
private def graph : EarlyMemGraph slice0 := ⟨⟨0⟩,#[test,h1,back,doneBlock]⟩
def input : EarlyMem slice0 profile := {src with
  functions := [(base.entry,[(⟨0⟩,u8)],mg),(helper,[(⟨0⟩,uT),(⟨1⟩,u8),(⟨2⟩,u8),(⟨3⟩,bool)],graph)]
  storage := [(base.entry,[(⟨0⟩,.virtual)]),(helper,[(⟨0⟩,.materialized),(⟨1⟩,.virtual),(⟨2⟩,.virtual),(⟨3⟩,.virtual)])]}
theorem admitted : input.HandoffWF (language := L) := by
  letI := L.typeDecidableEq
  exact (checkHandoff_iff (language := L) _).mp (by decide +kernel)
private abbrev j (n : Nat) : EarlySSATerm slice0 := .jump ⟨⟨n⟩,[]⟩
private def targetGraph : EarlySSAGraph slice0 := ⟨⟨9⟩,#[
  ⟨⟨9⟩,[⟨u8,⟨6⟩⟩],[.synthetic (.entryPrologue helper) (.transfer [⟨u8,p.logical⟩] [⟨u8,.value ⟨6⟩⟩])],j 0,[]⟩,
  ⟨⟨0⟩,[],[.synthetic (.instOperand helper ⟨0⟩ 2 0) (.load .copy ⟨0⟩ p.logical),
    .located origin (.addWithOverflow .u8 (.reg ⟨1⟩) (.reg ⟨2⟩) (.value ⟨0⟩) (.literal ⟨[255]⟩))],
    .branch (.value ⟨2⟩) ⟨⟨4⟩,[]⟩ ⟨⟨5⟩,[]⟩,[origin,origin]⟩,
  ⟨⟨4⟩,[],[],j 2,[]⟩,⟨⟨5⟩,[],[],j 3,[]⟩,
  ⟨⟨1⟩,[],[.located origin (.addWithOverflow .u8 (.reg ⟨3⟩) (.reg ⟨4⟩) (.literal ⟨[1]⟩) (.literal ⟨[2]⟩))],
    .branch (.value ⟨4⟩) ⟨⟨6⟩,[]⟩ ⟨⟨7⟩,[⟨u8,.value ⟨3⟩⟩]⟩,[origin]⟩,
  ⟨⟨6⟩,[],[],.trap .overflow origin,[]⟩,⟨⟨7⟩,[⟨u8,⟨5⟩⟩],[],.ret none,[]⟩,
  ⟨⟨2⟩,[],[],j 8,[origin,origin]⟩,⟨⟨8⟩,[],[.synthetic (.jumpEdge helper ⟨2⟩ ⟨0⟩) (.transfer [⟨u8,p.logical⟩] [⟨u8,.literal ⟨[0]⟩⟩])],j 0,[]⟩,
  ⟨⟨3⟩,[],[],.ret none,[]⟩]⟩

private def mainLowering := lowerFunctions src.storage (src.functions.take 1)

private theorem mainLowered : mainLowering.toOption.isSome = true := by decide +kernel

/-- The checked reference graph includes both split branch arms and the back-edge store. -/
def targetProgram : EarlySSA slice0 profile :=
  candidate input (mainLowering.toOption.get mainLowered ++ [(helper,[(⟨0⟩,u8)],targetGraph)])

theorem constructed : Prod.fst <$> (registry referencePasses).buildSSA.run input = .ok targetProgram := by
  have lowered : lowerFunctions input.storage input.functions = .ok targetProgram.functions := by
    kernel_rfl
  have accepted : (buildSSA input).isOk = true := by decide +kernel
  exact buildSSA_eq_candidate (memory := input) (functions := targetProgram.functions) lowered accepted

private abbrev byte (n : Nat) : EarlyValue := .scalar (.int .u8 n)
private abbrev flag (b : Bool) : EarlyValue := .scalar (.bool b)
private def loc (s : S) (b i : Nat) : S := {s with block := ⟨b⟩,instruction := i}
private def opens (s : S) (r : Nat) : S := {s with live := ⟨r⟩ :: s.live}
private def setReg (s : S) (r : Nat) (v : EarlyValue) : S :=
  let key : PlaceId := ⟨r⟩
  {s with virtualValues := (key,v) :: AList.erase s.virtualValues key
          initialized := if s.initialized.contains key then s.initialized else key :: s.initialized}
private def reg (s : S) (r : Nat) (v : EarlyValue) : S :=
  setReg (if s.live.contains ⟨r⟩ then s else opens s r) r v
private def dropReg (s : S) (r : Nat) : S :=
  {s with live := s.live.erase ⟨r⟩,initialized := s.initialized.erase ⟨r⟩,
          virtualValues := AList.erase s.virtualValues ⟨r⟩}
private def reserve (s : S) : S :=
  {s with live := ⟨0⟩ :: s.live,materialized := (started ⟨0⟩ 1).materialized,bytes := (started ⟨0⟩ 1).bytes}
private def setByte (s : S) (v : Fin 256) : S :=
  {s with initialized := if s.initialized.contains ⟨0⟩ then s.initialized else ⟨0⟩ :: s.initialized,
          bytes := ⟨[(⟨0⟩,{Mem.candidate ⟨0⟩ 1 1 1 with bytes := [.init v none]})],1⟩}
private def finish : S := {s0.advance with bytes := ((setByte arrived 0).bytes.free ⟨0⟩).getD Mem.Memory.empty}
abbrev result42 := ConcreteSpec.Transition.Observation.returned 42 ByteArray.empty

private def mEntry := E ⟨0⟩ 1
private def mSumOpen := (opens mEntry 2).advance
private def mFlagOpen := (opens mSumOpen 3).advance
private def mBranch := (setReg (setReg mFlagOpen 2 (byte 6)) 3 (flag true)).advance
private def mBack := loc mBranch 2 0
private def mFlagEnded := (dropReg mBack 3).advance
private def mJump := (dropReg mFlagEnded 2).advance
private def mReentered := loc (setByte mJump 0) 0 0
private def mSumReopened := (opens mReentered 2).advance
private def mFlagReopened := (opens mSumReopened 3).advance
private def mExitBranch := (setReg (setReg mFlagReopened 2 (byte 255)) 3 (flag false)).advance
private def mReturn := loc mExitBranch 3 0

private abbrev rv := targetProgram.regView (language := L)
private abbrev view := rv.metaView
private abbrev tgt := Interfaces.SSA.Execution (language := L) (lang := low) (profile := profile)
private def sEntry := loc s0 4 0
private def sCallee := reg (loc arrived 9 0) 7 seven
private def sReserved := reserve sCallee
private def sInitialized := (setByte sReserved 7).advance
private def sHead := loc sInitialized 0 0
private def sLoaded := (reg sHead 1 seven).advance
private def sBranch := (reg (reg sLoaded 2 (byte 6)) 3 (flag true)).advance
private def sTaken := loc sBranch 4 0
private def sBack := loc sTaken 2 0
private def sStore := loc sBack 8 0
private def sJump := (setByte sStore 0).advance
private def sReentered := loc sJump 0 0
private def sReloaded := (reg sReentered 1 (byte 0)).advance
private def sExitBranch := (reg (reg sReloaded 2 (byte 255)) 3 (flag false)).advance
private def sExitEdge := loc sExitBranch 5 0
private def sReturn := loc sExitEdge 3 0
-- Each tactic supplies a constructor of the execution relation for concrete operands and states.
local macro "writesV" : tactic => `(tactic| with_unfolding_all exact
  ⟨⟨rfl,fun _ => rfl⟩,(fun h => nomatch h),rfl,rfl,(fun h => nomatch h)⟩)
local macro "writesP" : tactic => `(tactic| with_unfolding_all
  refine ⟨⟨rfl,fun _ => rfl⟩,(fun _ => ⟨⟨1,1,.nil⟩,rfl,⟨nofun,nofun⟩⟩),rfl,rfl,fun _ => .inr ?_⟩
  refine ⟨_,_,rfl,rfl,fun _ => ⟨_,_,.head _,by decide⟩,?_⟩
  intro off bs h
  cases List.mem_singleton.mp h
  exact ⟨by decide,by decide,rfl⟩)
local macro "startsP" : tactic => `(tactic| with_unfolding_all exact
  ⟨by decide,.inr ⟨rfl,⟨1,1,.nil⟩,rfl,.inr ⟨by decide,⟨0⟩,1,⟨0⟩,_,rfl,rfl⟩⟩⟩)
local macro "startsV" : tactic => `(tactic| with_unfolding_all exact ⟨by decide,.inl ⟨rfl,rfl⟩⟩)
local macro "endsV" : tactic => `(tactic| with_unfolding_all exact ⟨⟨by decide,rfl⟩,.inl ⟨rfl,rfl⟩⟩)
local macro "endsP" : tactic => `(tactic| with_unfolding_all exact
  ⟨⟨by decide,rfl⟩,.inr ⟨rfl,.inr ⟨_,_,_,rfl,rfl,rfl,rfl⟩⟩⟩)
local macro "fetch" m:term:max s:term:max : tactic => `(tactic| with_unfolding_all
  refine ⟨rfl,⟨(($m).blockAt (language := L) $s).getD h0,rfl,?_⟩,[],rfl⟩)
local macro "overflowPair" : tactic => `(tactic| with_unfolding_all
  refine ⟨rfl,rfl,.inl (by decide),_,_,_,_,_,_,_,rfl,rfl,rfl,rfl,?_,rfl⟩)
local macro "jumpNil" m:term:max s:term:max : tactic => `(tactic| with_unfolding_all
  exact ⟨rfl,[],_,(($m).blockAt (language := L) $s).getD h0,rfl,rfl,rfl,.nil _⟩)
local macro "branchNil" m:term:max s:term:max : tactic => `(tactic| with_unfolding_all
  exact ⟨rfl,_,_,_,rfl,rfl,[],_,(($m).blockAt (language := L) $s).getD h0,rfl,rfl,rfl,.nil _⟩)

private theorem sourceCall : sem.step input s0 mEntry := by
  fetch input s0
  with_unfolding_all refine ⟨rfl,[seven],s0,graph,test,rfl,rfl,rfl,rfl,.cons (started := started ⟨0⟩ 1) (stored := mEntry) ?_ ?_ (.nil _)⟩
  · startsP
  · writesP

private theorem sourceOpenSum : sem.step input mEntry mSumOpen := by
  fetch input mEntry
  with_unfolding_all refine ⟨_,?_,rfl⟩
  startsV

private theorem sourceOpenFlag : sem.step input mSumOpen mFlagOpen := by
  fetch input mSumOpen
  with_unfolding_all refine ⟨_,?_,rfl⟩
  startsV

private theorem sourceAddFirst : sem.step input mFlagOpen mBranch := by
  fetch input mFlagOpen
  overflowPair
  with_unfolding_all refine ⟨setReg mFlagOpen 2 (byte 6),?_,?_⟩ <;> writesV

private theorem sourceTakeBack : sem.step input mBranch mBack := by
  fetch input mBranch
  branchNil input mBack

private theorem sourceEndFlag : sem.step input mBack mFlagEnded := by
  fetch input mBack
  with_unfolding_all refine ⟨_,?_,rfl⟩
  endsV

private theorem sourceEndSum : sem.step input mFlagEnded mJump := by
  fetch input mFlagEnded
  with_unfolding_all refine ⟨_,?_,rfl⟩
  endsV

private theorem sourceOverwrite : sem.step input mJump mReentered := by
  fetch input mJump
  with_unfolding_all refine ⟨rfl,[byte 0],mJump,test,rfl,rfl,rfl,.cons (started := loc mJump 0 0) (stored := mReentered) rfl ?_ (.nil _)⟩
  writesP

private theorem sourceReopenSum : sem.step input mReentered mSumReopened := by
  fetch input mReentered
  with_unfolding_all refine ⟨_,?_,rfl⟩
  startsV

private theorem sourceReopenFlag : sem.step input mSumReopened mFlagReopened := by
  fetch input mSumReopened
  with_unfolding_all refine ⟨_,?_,rfl⟩
  startsV

private theorem sourceAddSecond : sem.step input mFlagReopened mExitBranch := by
  fetch input mFlagReopened
  overflowPair
  with_unfolding_all refine ⟨setReg mFlagReopened 2 (byte 255),?_,?_⟩ <;> writesV

private theorem sourceTakeExit : sem.step input mExitBranch mReturn := by
  fetch input mExitBranch
  branchNil input mReturn

private theorem sourceReturn : sem.step input mReturn finish := by
  fetch input mReturn
  with_unfolding_all refine ⟨rfl,_,_,[],_,{loc arrived 3 0 with bytes := finish.bytes},rfl,rfl,?_,rfl,.nil _⟩
  repeat' (apply Interfaces.Memory.EndLocals.cons; first | endsV | endsP)
  exact .nil _

/-- Concrete source execution through both visits to the helper entry. -/
theorem source_returns_42 : sem.observes input result42 := by
  refine ⟨finish,⟨s0,by with_unfolding_all rfl,?_⟩,by with_unfolding_all rfl⟩
  exact .cons sourceCall <| .cons sourceOpenSum <| .cons sourceOpenFlag <|
    .cons sourceAddFirst <| .cons sourceTakeBack <| .cons sourceEndFlag <|
    .cons sourceEndSum <| .cons sourceOverwrite <| .cons sourceReopenSum <|
    .cons sourceReopenFlag <| .cons sourceAddSecond <| .cons sourceTakeExit <|
    .cons sourceReturn <| .nil _

local macro "fetchRegister" s:term:max : tactic => `(tactic| with_unfolding_all
  refine ⟨rfl, ⟨(rv.bodyAt (language := L) ($s).frame ($s).block).getD [],
    (view.blockAt (language := L) $s).getD h0, rfl, rfl, ?_⟩, [], rfl⟩)

private theorem targetEnter : tgt.step targetProgram sEntry s0 := by
  fetchRegister sEntry
  jumpNil view s0

private theorem targetCall : tgt.step targetProgram s0 sCallee := by
  fetchRegister s0
  with_unfolding_all refine ⟨rfl,[seven],s0,_,_,rfl,rfl,rfl,rfl,.cons (started := opens (loc arrived 9 0) 7) (stored := sCallee) ?_ ?_ (.nil _)⟩
  · startsV
  · writesV

private theorem targetInitialize : tgt.step targetProgram sCallee sInitialized := by
  fetchRegister sCallee
  with_unfolding_all
    refine ⟨[seven], sCallee, _, rfl, rfl, .cons (started := sReserved) ?_ ?_ (.nil _), rfl⟩
  · startsP
  · writesP

private theorem targetJumpToHead : tgt.step targetProgram sInitialized sHead := by
  fetchRegister sInitialized
  jumpNil view sHead

private theorem targetLoad : tgt.step targetProgram sHead sLoaded := by
  fetchRegister sHead
  with_unfolding_all refine ⟨_,_,_,rfl,.cons (started := opens sHead 1) ?_ ?_ (.nil _),rfl⟩
  · startsV
  · writesV

private theorem targetAddFirst : tgt.step targetProgram sLoaded sBranch := by
  fetchRegister sLoaded
  overflowPair
  with_unfolding_all refine .cons (started := opens sLoaded 2) (stored := reg sLoaded 2 (byte 6)) ?_ ?_ (.cons (started := opens (reg sLoaded 2 (byte 6)) 3) ?_ ?_ (.nil _))
  all_goals first | rfl | startsV | writesV

private theorem targetTakeBack : tgt.step targetProgram sBranch sTaken := by
  fetchRegister sBranch
  branchNil view sTaken

private theorem targetEnterBack : tgt.step targetProgram sTaken sBack := by
  fetchRegister sTaken
  jumpNil view sBack

private theorem targetJumpToStore : tgt.step targetProgram sBack sStore := by
  fetchRegister sBack
  jumpNil view sStore

private theorem targetOverwrite : tgt.step targetProgram sStore sJump := by
  fetchRegister sStore
  with_unfolding_all
    refine ⟨[byte 0], sStore, _, rfl, rfl, .cons rfl ?_ (.nil _), rfl⟩
  writesP

private theorem targetReenter : tgt.step targetProgram sJump sReentered := by
  fetchRegister sJump
  jumpNil view sReentered

private theorem targetReload : tgt.step targetProgram sReentered sReloaded := by
  fetchRegister sReentered
  with_unfolding_all refine ⟨_,_,_,rfl,.cons (started := sReentered) ?_ ?_ (.nil _),rfl⟩
  · rfl
  · writesV

private theorem targetAddSecond : tgt.step targetProgram sReloaded sExitBranch := by
  fetchRegister sReloaded
  overflowPair
  with_unfolding_all refine .cons (started := sReloaded) (stored := reg sReloaded 2 (byte 255)) ?_ ?_ (.cons (started := reg sReloaded 2 (byte 255)) ?_ ?_ (.nil _))
  all_goals first | rfl | startsV | writesV

private theorem targetTakeExit : tgt.step targetProgram sExitBranch sExitEdge := by
  fetchRegister sExitBranch
  branchNil view sExitEdge

private theorem targetEnterReturn : tgt.step targetProgram sExitEdge sReturn := by
  fetchRegister sExitEdge
  jumpNil view sReturn

private theorem targetReturn : tgt.step targetProgram sReturn finish := by
  fetchRegister sReturn
  with_unfolding_all refine ⟨rfl,_,_,[],_,{loc arrived 3 0 with bytes := finish.bytes},rfl,rfl,?_,rfl,.nil _⟩
  repeat' (apply Interfaces.Memory.EndLocals.cons; first | endsV | endsP)
  exact .nil _

/-- The actual builder output follows its taken edge, re-enters once and returns 42. -/
theorem target_returns_42 : tgt.observes targetProgram result42 := by
  refine ⟨finish,⟨sEntry,by with_unfolding_all rfl,?_⟩,by with_unfolding_all rfl⟩
  exact .cons targetEnter <| .cons targetCall <|
    .cons targetInitialize <| .cons targetJumpToHead <| .cons targetLoad <|
    .cons targetAddFirst <| .cons targetTakeBack <| .cons targetEnterBack <|
    .cons targetJumpToStore <| .cons targetOverwrite <| .cons targetReenter <|
    .cons targetReload <| .cons targetAddSecond <| .cons targetTakeExit <|
    .cons targetEnterReturn <| .cons targetReturn <| .nil _

end StageInterfaceControls.EntryReentry.Terminating
