import Concrete.Memory.Lowering
import Concrete.SSA
import Concrete.Interfaces.Contracts

/-! A plain add and a residual add sharing an origin each have their own SSA image. -/
namespace ConcreteChecks.SharedOrigin
open Concrete Concrete.Memory Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private abbrev language := sliceLanguage slice0
private abbrev low := sliceLoweringLanguage slice0
private abbrev profile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩
private abbrev u8 : EarlyTy := .scalar (.int .u8)
private abbrev base : MIR low profile := bindReturnControl slice0
private abbrev mainFn := base.entry
private abbrev p0 : Place EarlyTy u8 := ⟨⟨0⟩, []⟩
private abbrev p1 : Place EarlyTy u8 := ⟨⟨1⟩, []⟩
private def origin : Origin := base.functions[0].2.2.blocks[0].body[0].origin
private abbrev residual : OperationCheck := ⟨0, .overflow, .residual⟩

private abbrev vp0 : MemoryPlace EarlyTy u8 := ⟨p0, .virtual⟩
private abbrev vp1 : MemoryPlace EarlyTy u8 := ⟨p1, .virtual⟩

private def add1 : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) vp1 ()
    (.cons (.literal ⟨[1]⟩) (.cons (.literal ⟨[2]⟩) .nil)) [] []

private def add2 : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) vp0 ()
    (.cons (.copy vp1) (.cons (.copy vp1) .nil)) [residual] []

private def mBlock : MemoryBlock low :=
  ⟨⟨0⟩, [], [⟨origin, add1⟩, ⟨origin, add2⟩], .ret (some ⟨u8, .copy vp0⟩), []⟩

private def mLocals : LocalTypes EarlyTy := [(⟨0⟩, u8), (⟨1⟩, u8)]

private def memory : Interfaces.Memory low profile :=
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, mLocals, ⟨⟨0⟩, #[mBlock]⟩)]
    storage := [(mainFn, [(⟨0⟩, .virtual), (⟨1⟩, .virtual)])], layouts := [(mainFn, [])] }

private abbrev mg : MemoryGraph low := ⟨⟨0⟩, #[mBlock]⟩
private def plainOp : LocatedOp (LegacySSAInst low) :=
  ⟨origin, .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) (ty := u8) ⟨0⟩ ()
    (.cons (.literal ⟨[1]⟩) (.cons (.literal ⟨[2]⟩) .nil)) []⟩
private def checkedOp : LocatedOp (LegacySSAInst low) :=
  ⟨origin, .addWithOverflow .u8 ⟨1⟩ ⟨2⟩ (.value ⟨0⟩) (.value ⟨0⟩)⟩
private def successEdge : CFGEdge (Sigma (LegacySSARead EarlyTy low.literal)) :=
  ⟨⟨2⟩, [⟨u8, .value ⟨1⟩⟩]⟩
private def headBlock : LegacySSABlock low := ⟨⟨0⟩, [], [plainOp, checkedOp],
  .branch (.value ⟨2⟩) ⟨⟨1⟩, []⟩ successEdge, []⟩
private def trapBlock : LegacySSABlock low := ⟨⟨1⟩, [], [], .trap .overflow origin, []⟩
private def cont : LegacySSABlock low :=
  ⟨⟨2⟩, [⟨u8, ⟨3⟩⟩], [], .ret (some ⟨u8, .value ⟨3⟩⟩), []⟩
private def pro : LegacySSABlock low := ⟨⟨3⟩,[],[],.jump ⟨⟨0⟩,[]⟩,[]⟩
private abbrev sg : LegacySSAGraph low := ⟨pro.id, #[headBlock, trapBlock, cont, pro]⟩
private def ssa : Interfaces.LegacySSA low profile :=
  {project := memory.project, entry := mainFn, signatures := memory.signatures,
   functions := [(mainFn, [], sg)], layouts := memory.layouts}

private def contEnv : LegacySSAEnv EarlyTy low := LegacySSAEnv.empty.set ⟨0⟩ ⟨u8, .value ⟨3⟩⟩
private def firstEnv : LegacySSAEnv EarlyTy low := LegacySSAEnv.empty.set ⟨1⟩ ⟨u8, .value ⟨0⟩⟩

private theorem lowers : sg.LowersFrom mg := by
  refine ⟨id, fun _ => LegacySSAEnv.empty, fun _ => [(headBlock, checkedOp)],
    fun _ => [(headBlock, plainOp)], ?_, ?_, ?_, ?_, by unfold LegacySSAGraph.EdgeCoverage; decide +kernel⟩
  · exact ⟨mBlock,.head _,rfl,pro,.tail _ (.tail _ (.tail _ (.head _))),rfl,
      (by intro m hm; cases List.mem_singleton.mp hm; decide),rfl,.nil,headBlock,.head _,rfl,rfl,
      rfl,rfl,fun _ _ _ h => nomatch h⟩
  · intro mb hm
    obtain rfl := List.mem_singleton.mp hm
    refine ⟨headBlock,.head _,rfl,⟨id,fun _ _ _ _ eq => eq,?_⟩,(fun _ _ _ h => nomatch h),?_⟩
    · intro i _ _ h; change ([] : List (Sigma (MemoryPlace EarlyTy)))[i]? = _ at h; simp at h
    refine LegacySSAGraph.InstsLowerTrace.op (lang := low) (opcode := .arithmetic (.plain .add))
      (mOrigin := origin) (mDst := vp1) (op := ())
      (mArgs := .cons (.literal ⟨[1]⟩) (.cons (.literal ⟨[2]⟩) .nil))
      (env := LegacySSAEnv.empty) (checks := []) (addresses := []) (opLoads := []) (stores := []) (sRest := [checkedOp])
      (env' := firstEnv) (sDst := ⟨0⟩)
      (sArgs := .cons (.literal ⟨[1]⟩) (.cons (.literal ⟨[2]⟩) .nil))
      (fun ⟨_, member, _⟩ => nomatch member) (.direct rfl (.direct rfl .nil)) ⟨rfl, rfl, rfl⟩ ?_
    have guard : sg.BlockGuardsAddWithOverflow headBlock .u8 origin ⟨1⟩ ⟨2⟩
        (.value ⟨0⟩) (.value ⟨0⟩) successEdge cont ⟨3⟩ :=
      ⟨by decide, rfl, ⟨⟨1⟩, []⟩, trapBlock, rfl, rfl, .tail _ (.head _), rfl, rfl,
       rfl, rfl, .tail _ (.tail _ (.head _)), rfl, by decide, rfl, 0, rfl, rfl⟩
    have transfer : LegacyEdgeTransfersEnv (firstEnv.set ⟨0⟩ ⟨u8, .value ⟨1⟩⟩) successEdge cont contEnv := by
      refine ⟨rfl, rfl, fun root ty targetRead lookup => ?_⟩
      unfold contEnv LegacySSAEnv.set LegacySSAEnv.empty at lookup
      split at lookup
      · rename_i hr; subst hr
        cases Option.some.inj lookup
        exact ⟨0, ⟨3⟩, .value ⟨1⟩, rfl, rfl, rfl, rfl⟩
      · cases lookup
    refine LegacySSAGraph.InstsLowerTrace.residualAdd (lang := low) (t := .u8) (mInst := add2)
      (env := firstEnv) (envCont := contEnv)
      (mDst := vp0) (mLhs := .copy vp1) (mRhs := .copy vp1)
      (opLoads := []) (contStores := []) (restContBody := [])
      (.mk ⟨residual, .head _, rfl, rfl⟩) (.direct ⟨rfl, rfl⟩ (.direct ⟨rfl, rfl⟩ .nil)) guard
      ⟨rfl, rfl, transfer, rfl, rfl⟩ rfl ?_
    exact .nil ⟨.value ⟨3⟩, .direct ⟨rfl, rfl⟩ .nil, rfl⟩
  all_goals
    intro block hb op ho
    rcases List.mem_cons.mp hb with rfl | tail
    · rcases List.mem_cons.mp ho with rfl | tail
      · first | exact True.intro | exact fun _ => ⟨mBlock, .head _, .head _⟩
      · obtain rfl := List.mem_singleton.mp tail
        first | exact ⟨mBlock, .head _, .head _⟩ | exact False.elim
    · rcases List.mem_cons.mp tail with rfl | last
      · cases ho
      · rcases List.mem_cons.mp last with rfl | last
        · cases ho
        · cases List.mem_singleton.mp last; cases ho

private theorem matched : LegacyResidualAddsMatch memory ssa := by
  constructor
  · rintro fn ls g hf _
    cases List.mem_singleton.mp hf
    exact ⟨[], sg, .head _, lowers⟩
  · rintro fn ls g hf block hb op ho
    cases List.mem_singleton.mp hf
    rcases List.mem_cons.mp hb with rfl | tail
    · rcases List.mem_cons.mp ho with rfl | last
      · trivial
      · obtain rfl := List.mem_singleton.mp last
        exact ⟨by decide, mLocals, mg, .head _, .inl ⟨⟨mBlock, .head _, _, .tail _ (.head _),
          ⟨residual, .head _, rfl, rfl⟩⟩, lowers⟩⟩
    · rcases List.mem_cons.mp tail with rfl | last
      · cases ho
      · rcases List.mem_cons.mp last with rfl | last
        · cases ho
        · cases List.mem_singleton.mp last; cases ho

theorem shared_origin_has_structural_output :
    memory.HandoffWF (language := language) ∧ memory.InstructionsFormed language ∧
    memory.DefinitelyBound (language := language) ∧ ssa.WF (language := language) ∧
    LegacyBuildsSSAStructure memory ssa ∧ ssa.mutableLocals = memory.materializedMutableLocals := by
  letI := language.typeDecidableEq
  have origins : PreservesOrigins memory.origins ssa.origins := by
    have hm : memory.origins = [origin, origin] := rfl
    have hs : ssa.origins = [origin, origin, origin] := rfl
    simp [PreservesOrigins, hm, hs]
  exact ⟨(checkHandoff_iff _).mp (by decide +kernel),
    (Interfaces.Memory.checkInstructionsFormed_iff ..).mp (by decide +kernel),
    (Interfaces.Memory.checkDefinitelyBound_iff _).mp (by decide +kernel),
    (Concrete.SSA.legacyCheckHandoff_iff _).mp (by decide +kernel),
    ⟨rfl, rfl, rfl, ⟨rfl, rfl⟩, origins, matched, trivial⟩, rfl⟩

end ConcreteChecks.SharedOrigin
