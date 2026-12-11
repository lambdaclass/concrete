import Concrete.Memory.Lifetimes
import Concrete.Memory.ReferenceSSA
import Concrete.Validation.RegisterFormation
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
  zeroSizedConstructor := fun _ _ _ _ => false
  zeroSizedConstructorSound := fun _ _ _ _ h => absurd h Bool.false_ne_true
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


/-- Storage erasure makes the field operand impossible to promote. The classified
program reads the field with a synthetic copy before its checked add. -/
theorem residual_field_read :
    mir.HandoffWF (language := language) ∧ lowerGraph (language := language) mir = .ok memory ∧
    memory.HandoffWF (language := language) ∧
    ReferenceSSA.Register.lowerRead (slice := slice0) (.instOperand base.entry ⟨0⟩ 1 0)
      ReferenceSSA.Register.Env.empty (.copy ⟨byte, .materialized⟩) 1 =
      .ok ([.synthetic (.instOperand base.entry ⟨0⟩ 1 0) (.load .copy ⟨1⟩ byte)], .value ⟨1⟩, 2) ∧
    ¬ (mir.logicalView (language := language)).PromotionWF (language := language) := by
  have ok : lowerGraph (language := language) mir = .ok memory := by with_unfolding_all rfl
  refine ⟨admitted, ok, (lowerGraph_handoff ok admitted.1 admitted.promotionWF).handoff, rfl, ?_⟩
  intro valid
  have checked := (checkPromotion_iff _).mpr valid
  have rejected : checkPromotion (language := language) (mir.logicalView (language := language)) = false :=
    by with_unfolding_all rfl
  rw [rejected] at checked
  contradiction

private def headBlock : SSABlock low := ⟨⟨0⟩, [],
  [.synthetic (.instOperand base.entry ⟨0⟩ 1 0) (.load .copy ⟨0⟩ byte),
   .located origin (.addWithOverflow .u8 (.reg ⟨1⟩) (.reg ⟨2⟩) (.value ⟨0⟩) (.literal ⟨[1]⟩))],
  .branch (.value ⟨2⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨u8, .value ⟨1⟩⟩]⟩, [origin]⟩

private def prologue : SSABlock low := ⟨⟨3⟩, [⟨record, ⟨4⟩⟩],
  [.synthetic (.entryPrologue base.entry) (.transfer [⟨record, root⟩] [⟨record, .value ⟨4⟩⟩])],
  .jump ⟨⟨0⟩, []⟩, []⟩

private def graph : SSAGraph low := ⟨prologue.id, #[
  prologue, headBlock, ⟨⟨1⟩, [], [], .trap .overflow origin, []⟩,
  ⟨⟨2⟩, [⟨u8, ⟨3⟩⟩], [], .ret (some ⟨u8, .value ⟨3⟩⟩), []⟩]⟩

private def ssa : Interfaces.SSA low profile :=
  ReferenceSSA.Register.candidate memory [(base.entry, [(root.root, record)], graph)]

/-- The physical field load occupies body slot zero, so the guard is accounted
for at slot one. The prologue initializes the materialized parameter separately. -/
theorem classified_field_has_structural_output :
    ReferenceSSA.Register.lowerFunction (slice := slice0) memory.storage
      (base.entry, locals, ⟨⟨0⟩, #[block]⟩) = .ok (base.entry, [(root.root, record)], graph) ∧
    ssa.WF (language := language) ∧ SSAStaticCheck.checkAdds memory ssa = true ∧
    (⟨base.entry, ⟨0⟩, .instruction 1⟩, origin) ∈ ssa.occurrences := by
  exact ⟨by with_unfolding_all rfl, (Concrete.SSA.checkHandoff_iff _).mp (by decide +kernel),
    by with_unfolding_all rfl, by decide +kernel⟩

end ConcreteChecks.FieldRead
