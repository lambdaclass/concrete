import Concrete.Memory.Lifetimes
import Concrete.Memory.ReferenceSSA
import Concrete.SSA
import Concrete.Interfaces.Contracts

namespace ConcreteChecks.FieldRead
open Concrete Concrete.Memory Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private abbrev low := sliceLoweringLanguage slice0
private abbrev profile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩
private abbrev base : MIR low profile := bindReturnControl slice0
private abbrev u8 : EarlyTy := .scalar (.int .u8)
private def decl : DeclId := ⟨base.entry.module, ⟨"Record"⟩⟩
private abbrev record := EarlyTy.nominal decl
private def field : FieldId := ⟨.struct decl, ⟨"byte"⟩⟩
private def shape : Layout := ⟨1, 1, .cons field 0 (.scalar 1 1) .nil⟩
private abbrev language : CoreLanguage := {sliceLanguage slice0 with
  layout := fun ds target (ty : EarlyTy) => if ty == record then some shape else (sliceLanguage slice0).layout ds target ty
  fieldType := fun (ty : EarlyTy) f => if ty == record && f == field then some u8 else none}
private abbrev root : Place EarlyTy record := ⟨⟨0⟩, []⟩
private abbrev byte : Place EarlyTy u8 := ⟨root.root, [field]⟩
private abbrev dst : Place EarlyTy u8 := ⟨⟨1⟩, []⟩
private abbrev resultPlace : MemoryPlace EarlyTy u8 := ⟨dst, .virtual⟩
private def origin : Origin := base.functions[0].2.2.blocks[0].body[0].origin
private abbrev check : OperationCheck := ⟨0, .overflow, .residual⟩
private abbrev locals : LocalTypes EarlyTy := [(root.root, record), (dst.root, u8)]
private def mir : MIR low profile := {base with
  declarations := [(decl, ⟨decl.name, true, [(field.name, .int .u8)]⟩)]
  signatures := [(base.entry, ⟨[record], some u8⟩)]
  functions := [(base.entry, locals, ⟨⟨0⟩, #[⟨⟨0⟩, [⟨record, root⟩], [⟨origin,
    .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) dst ()
      (.cons (.copy byte) (.cons (.literal ⟨[1]⟩) .nil)) [check] []⟩], .ret (some ⟨u8, .copy dst⟩), []⟩]⟩)]}
private def add (storage : StorageClass) : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) resultPlace ()
    (.cons (.copy ⟨byte, storage⟩) (.cons (.literal ⟨[1]⟩) .nil)) [check] []
private def block : MemoryBlock low :=
  ⟨⟨0⟩, [⟨record, ⟨root, .materialized⟩⟩], [⟨origin, .beginLifetime dst.root⟩, ⟨origin, add .materialized⟩],
    .ret (some ⟨u8, .copy resultPlace⟩), []⟩
private def memory : Interfaces.Memory low profile := {
  project := mir.project, entry := mir.entry, declarations := mir.declarations, signatures := mir.signatures
  functions := [(base.entry, locals, ⟨⟨0⟩, #[block]⟩)]
  storage := [(base.entry, [(root.root, .materialized), (dst.root, .virtual)])]
  layouts := [(base.entry, [(root.root, shape)])]}

private theorem admitted : mir.HandoffWF (language := language) := by
  letI := language.typeDecidableEq
  refine ⟨(checkView_iff _).mp (by decide +kernel), ?_, (checkPromotion_iff _).mp (by decide +kernel)⟩
  intro fn ls graph hf place ty hm _
  cases List.mem_singleton.mp hf
  rcases List.mem_cons.mp hm with h | tail
  · cases h; exact ⟨shape, by rfl, by decide +kernel⟩
  · cases List.mem_singleton.mp tail
    exact ⟨.scalar 1 1, by rfl, by decide +kernel⟩

/-- Storage erasure makes a projected operand impossible to promote. The classified
program has a handoff and translates this occurrence into one load from the field. -/
theorem residual_field_read :
    mir.HandoffWF (language := language) ∧ lowerGraph (language := language) mir = .ok memory ∧
    memory.HandoffWF (language := language) ∧
    ReferenceSSA.lowerRead (slice := slice0) (some origin) LegacySSAEnv.empty (.copy ⟨byte, .materialized⟩) 1 =
      .ok ([⟨origin, .load ⟨1⟩ byte⟩], .value ⟨1⟩, 2) ∧
    ∀ ssa : Interfaces.LegacySSA low profile, ¬ LegacyBuildsSSAStructure (mir.logicalView (language := language)) ssa := by
  have ok : lowerGraph (language := language) mir = .ok memory := by with_unfolding_all rfl
  refine ⟨admitted, ok, (lowerGraph_handoff ok admitted.1 admitted.promotionWF).handoff, rfl, ?_⟩
  intro ssa built
  let view := mir.logicalView (language := language)
  let graph := view.functions[0].2.2
  let first := graph.blocks[0]'(by decide +kernel)
  have matchAdds : LegacyResidualAddsMatch view ssa := built.2.2.2.2.2.1
  have residual : (add .virtual).HasResidualAdd := ⟨check, .head _, rfl, rfl⟩
  obtain ⟨t, d, lhs, rhs, _, _, _, _, _, _, env, loads, _, plain, _, _, img, _⟩ :=
    matchAdds.guards_of_residualAdd (fn := base.entry) (mLocals := locals) (mGraph := graph)
      (mBlock := first) (mOp := ⟨origin, add .virtual⟩) (.head _)
      (by with_unfolding_all exact List.Mem.head _) (by with_unfolding_all exact List.Mem.head _) residual
  cases t <;> cases plain
  exact (List.cons_ne_nil field []) img.1

private abbrev loadByte : LocatedOp (LegacySSAInst low) := ⟨origin, .load ⟨0⟩ byte⟩
private abbrev guarded : LocatedOp (LegacySSAInst low) :=
  ⟨origin, .addWithOverflow .u8 ⟨1⟩ ⟨2⟩ (.value ⟨0⟩) (.literal ⟨[1]⟩)⟩
private abbrev onSuccess : CFGEdge (Sigma (LegacySSARead EarlyTy low.literal)) := ⟨⟨2⟩, [⟨u8, .value ⟨1⟩⟩]⟩
private def entryStores : List (LocatedOp (LegacySSAInst low)) :=
  [⟨origin, .beginLifetime root.root⟩, ⟨origin, .store root (.value ⟨4⟩)⟩]
private def pro : LegacySSABlock low := ⟨⟨3⟩,[⟨record, ⟨4⟩⟩],entryStores,.jump ⟨⟨0⟩,[]⟩,[]⟩
private def headBlock : LegacySSABlock low := ⟨⟨0⟩, [], [loadByte, guarded],
  .branch (.value ⟨2⟩) ⟨⟨1⟩, []⟩ onSuccess, [origin]⟩
private def trapBlock : LegacySSABlock low := ⟨⟨1⟩, [], [], .trap .overflow origin, []⟩
private def cont : LegacySSABlock low := ⟨⟨2⟩, [⟨u8, ⟨3⟩⟩], [], .ret (some ⟨u8, .value ⟨3⟩⟩), []⟩
private abbrev sg : LegacySSAGraph low := ⟨pro.id, #[pro,headBlock,trapBlock,cont]⟩
private abbrev mg : MemoryGraph low := ⟨⟨0⟩, #[block]⟩
private def afterGuard : LegacySSAEnv EarlyTy low := LegacySSAEnv.empty.set dst.root ⟨u8, .value ⟨3⟩⟩
private def ssa : Interfaces.LegacySSA low profile := {
  project := memory.project, entry := memory.entry, signatures := memory.signatures, declarations := memory.declarations
  functions := [(base.entry, [(root.root, record)], sg)], layouts := memory.layouts}

private theorem lowers : sg.LowersFrom mg := by
  refine ⟨id, fun _ => LegacySSAEnv.empty, fun _ => [(headBlock, guarded)], fun _ => [], ?_, ?_, ?_, ?_, by unfold LegacySSAGraph.EdgeCoverage; decide +kernel⟩
  · exact ⟨block,.head _,rfl,pro,.head _,rfl,(by intro m hm; cases List.mem_singleton.mp hm; decide),
      rfl,.consMaterialized rfl (.inr rfl) .nil,headBlock,.tail _ (.head _),rfl,rfl,
      rfl,rfl,fun _ _ _ h => nomatch h⟩
  · intro mb hm
    obtain rfl := List.mem_singleton.mp hm
    refine ⟨headBlock,.tail _ (.head _),rfl,⟨id,fun _ _ _ _ eq => eq,?_⟩,(fun _ _ _ h => nomatch h),?_⟩
    · intro i ty p hp virtual
      cases i with
      | zero => cases Option.some.inj hp; cases virtual
      | succ i => change ([] : List (Sigma (MemoryPlace EarlyTy)))[i]? = _ at hp; simp at hp
    apply LegacySSAGraph.InstsLowerTrace.beginLifetime (sPrefix := []) (.inl rfl)
    have guard : sg.BlockGuardsAddWithOverflow headBlock .u8 origin ⟨1⟩ ⟨2⟩
        (.value ⟨0⟩) (.literal ⟨[1]⟩) onSuccess cont ⟨3⟩ :=
      ⟨by decide, rfl, ⟨⟨1⟩, []⟩, trapBlock, rfl, rfl, .tail _ (.tail _ (.head _)), rfl, rfl, rfl, rfl,
       .tail _ (.tail _ (.tail _ (.head _))), rfl, by decide, rfl, 0, rfl, rfl⟩
    have transfer : LegacyEdgeTransfersEnv (LegacySSAEnv.empty.set dst.root ⟨u8, .value ⟨1⟩⟩) onSuccess cont afterGuard := by
      refine ⟨rfl, rfl, fun place ty read h => ?_⟩
      unfold afterGuard LegacySSAEnv.set LegacySSAEnv.empty at h
      split at h
      · rename_i eq; subst eq
        cases Option.some.inj h
        exact ⟨0, ⟨3⟩, .value ⟨1⟩, rfl, rfl, rfl, rfl⟩
      · cases h
    refine LegacySSAGraph.InstsLowerTrace.residualAdd (lang := low) (t := .u8) (mInst := add .materialized)
      (env := LegacySSAEnv.empty) (envCont := afterGuard) (mDst := resultPlace)
      (mLhs := .copy ⟨byte, .materialized⟩) (mRhs := .literal ⟨[1]⟩)
      (opLoads := [loadByte]) (contStores := []) (restContBody := [])
      (.mk ⟨check, .head _, rfl, rfl⟩) (.load rfl (.direct rfl .nil)) guard
      ⟨rfl, rfl, transfer, rfl, rfl⟩ rfl ?_
    exact .nil ⟨.value ⟨3⟩, .direct ⟨rfl, rfl⟩ .nil, rfl⟩
  all_goals
    intro b hb op ho
    rcases List.mem_cons.mp hb with rfl | tail
    · rcases List.mem_cons.mp ho with rfl | ho
      · first | trivial | exact False.elim
      · cases List.mem_singleton.mp ho; first | trivial | exact False.elim
    rcases List.mem_cons.mp tail with rfl | tail
    · change op ∈ [_, _] at ho
      simp only [List.mem_cons, List.not_mem_nil, or_false] at ho
      rcases ho with rfl | rfl <;> first
        | exact True.intro
        | exact ⟨block, .head _, .head _⟩
        | exact False.elim
    · rcases List.mem_cons.mp tail with rfl | last
      · cases ho
      · obtain rfl := List.mem_singleton.mp last
        cases ho

/-- The field load feeds the overflow guard, and its wrapped result reaches the return.
The reference function builder produces this very graph. -/
theorem classified_field_has_structural_output :
    ReferenceSSA.lowerFunction (slice := slice0) memory.storage (some origin) (base.entry, locals, mg) =
      .ok (base.entry, [(root.root, record)], sg) ∧
    ssa.WF (language := language) ∧ LegacyBuildsSSAStructure memory ssa ∧
      ssa.mutableLocals = memory.materializedMutableLocals := by
  have residual : mg.HasResidualAdd :=
    ⟨block, .head _, ⟨origin, add .materialized⟩, .tail _ (.head _), check, .head _, rfl, rfl⟩
  have origins : PreservesOrigins memory.origins ssa.origins := by
    have hm : memory.origins = [origin, origin] := rfl
    have hs : ssa.origins = [origin, origin, origin, origin, origin, origin] := rfl
    simp [PreservesOrigins, hm, hs]
  refine ⟨by with_unfolding_all rfl, (Concrete.SSA.legacyCheckHandoff_iff _).mp (by decide +kernel),
    ⟨rfl, rfl, rfl, ⟨rfl, rfl⟩, origins, ⟨?_, ?_⟩, trivial⟩, rfl⟩
  · intro fn ls g hf _
    cases List.mem_singleton.mp hf
    exact ⟨_, sg, .head _, lowers⟩
  · intro fn ls g hf b hb op ho
    cases List.mem_singleton.mp hf
    rcases List.mem_cons.mp hb with rfl | tail
    · rcases List.mem_cons.mp ho with rfl | ho
      · first | trivial | exact False.elim
      · cases List.mem_singleton.mp ho; first | trivial | exact False.elim
    rcases List.mem_cons.mp tail with rfl | tail
    · change op ∈ [_, _] at ho
      simp only [List.mem_cons, List.not_mem_nil, or_false] at ho
      rcases ho with rfl | rfl <;> first
        | exact True.intro
        | exact ⟨by decide, locals, mg, .head _, .inl ⟨residual, lowers⟩⟩
    · rcases List.mem_cons.mp tail with rfl | last
      · cases ho
      · obtain rfl := List.mem_singleton.mp last
        cases ho

end ConcreteChecks.FieldRead
