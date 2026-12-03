import Concrete.Memory.Lowering
import Concrete.Memory.Promotion

/-! Formation and definite-binding controls for Memory-to-SSA promotion. -/
namespace ConcreteChecks.PromotionFormation
open Concrete Concrete.Memory Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private abbrev language := sliceLanguage slice0
private abbrev low := sliceLoweringLanguage slice0
private abbrev profile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩
private abbrev u8 : EarlyTy := .scalar (.int .u8)
private abbrev base : MIR low profile := bindReturnControl slice0
private abbrev p0 : MemoryPlace EarlyTy u8 := ⟨⟨⟨0⟩, []⟩, .virtual⟩
private abbrev p1 : MemoryPlace EarlyTy u8 := ⟨⟨⟨1⟩, []⟩, .virtual⟩
private def origin : Origin := base.functions[0].2.2.blocks[0].body[0].origin

private def program (blocks : List (MemoryBlock low)) : Interfaces.Memory low profile :=
  {project := base.project, entry := base.entry, signatures := base.signatures
   functions := [(base.entry, [(⟨0⟩, u8), (⟨1⟩, u8)], ⟨⟨0⟩, blocks.toArray⟩)]
   storage := [(base.entry, [(⟨0⟩, .virtual), (⟨1⟩, .virtual)])], layouts := [(base.entry, [])]}

private def block (id : Nat) (instructions : List (MemoryInst low)) (term : MemoryTerm low) :
    MemoryBlock low := ⟨⟨id⟩, [], instructions.map (⟨origin, ·⟩), term, []⟩
private def bytes (bs : List UInt8) : MemoryRead EarlyTy low.literal u8 := .literal ⟨bs⟩
private def ret (v : MemoryRead EarlyTy low.literal u8) : MemoryTerm low := .ret (some ⟨u8, v⟩)
private def jump (id : Nat) : MemoryTerm low := .jump ⟨⟨id⟩, []⟩
private def residual : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) p0 ()
    (.cons (.copy p1) (.cons (.copy p1) .nil)) [⟨0, .overflow, .residual⟩] []

private theorem illFormed (m : Interfaces.Memory low profile)
    (failed : m.checkInstructionsFormed language = false) : ¬ m.InstructionsFormed language :=
  fun formed => by rw [(Interfaces.Memory.checkInstructionsFormed_iff ..).mpr formed] at failed; contradiction
private theorem unbound (m : Interfaces.Memory low profile)
    (failed : m.checkDefinitelyBound (language := language) = false) : ¬ m.DefinitelyBound (language := language) :=
  fun bound => by rw [(Interfaces.Memory.checkDefinitelyBound_iff ..).mpr bound] at failed; contradiction

/-- Both occurrences read root 1 before it has any definition, as in the review witness. -/
theorem residual_read_before_definition_rejected :
    ¬ (program [block 0 [residual] (ret (.copy p0))]).DefinitelyBound (language := language) :=
  unbound _ (by with_unfolding_all decide)

theorem bad_instruction_literal_rejected :
    ¬ (program [block 0 [.bind p1 (bytes [])] (ret (.copy p1))]).InstructionsFormed language :=
  illFormed _ (by with_unfolding_all decide)

theorem bad_return_literal_rejected :
    ¬ (program [block 0 [] (ret (bytes []))]).InstructionsFormed language :=
  illFormed _ (by with_unfolding_all decide)

/-- A virtual scalar bound to a literal cannot be used as a destructure source,
even when the field list is empty. The following residual add forces structural lowering. -/
theorem literal_destructure_rejected :
    let add : MemoryInst low := .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8])
      p0 () (.cons (bytes [20]) (.cons (bytes [22]) .nil)) [⟨0, .overflow, .residual⟩] []
    let m := program [block 0 [.bind p1 (bytes [42]), .destructure p1 [], add] (ret (.copy p0))]
    m.DefinitelyBound (language := language) ∧ ¬ m.InstructionsFormed language ∧
      legacyInstLocalOk language [] profile.memoryTarget [] []
        (LegacySSAInst.destructure (lang := low) (ty := u8) (.register ⟨0⟩) []) = false := by
  exact ⟨(Interfaces.Memory.checkDefinitelyBound_iff _).mp (by decide +kernel),
    illFormed _ (by decide +kernel), by decide +kernel⟩

private def badPlace : Place EarlyTy u8 :=
  ⟨⟨0⟩, [⟨.struct ⟨base.entry.module, ⟨"record"⟩⟩, ⟨"field"⟩⟩]⟩

/-- A field projection on a declared scalar root fails on each side of promotion. -/
theorem invalid_place_rejected_by_both :
    ¬ (program [block 0 [] (ret (.copy ⟨badPlace, .materialized⟩))]).InstructionsFormed language ∧
    legacyInstLocalOk language [] profile.memoryTarget [] [(⟨0⟩, u8)]
      (LegacySSAInst.load (lang := low) ⟨1⟩ badPlace) = false := by
  exact ⟨illFormed _ (by with_unfolding_all decide), by with_unfolding_all decide⟩

private def diamond (right : List (MemoryInst low)) : Interfaces.Memory low profile :=
  let boolTy : EarlyTy := .scalar .bool
  let condition : MemoryPlace EarlyTy boolTy := ⟨⟨⟨2⟩, []⟩, .virtual⟩
  let entry := {block 0 [] (.branch (.copy condition) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩) with params := [⟨boolTy, condition⟩]}
  let m := program [entry, block 1 [.bind p1 (bytes [20])] (jump 3), block 2 right (jump 3),
    block 3 [residual] (ret (.copy p0))]
  {m with
    signatures := [(base.entry, ⟨[boolTy], some u8⟩)]
    functions := m.functions.map fun (locals, g) => ((⟨2⟩, boolTy) :: locals, g)
    storage := [(base.entry, [(⟨0⟩, .virtual), (⟨1⟩, .virtual), (⟨2⟩, .virtual)])]}

/-- Distinct values may reach a join. Removing the definition on just one edge fails. -/
theorem join_needs_every_predecessor :
    (diamond [.bind p1 (bytes [22])]).InstructionsFormed language ∧
    (diamond [.bind p1 (bytes [22])]).DefinitelyBound (language := language) ∧
    ¬ (diamond []).DefinitelyBound (language := language) := by
  exact ⟨(Interfaces.Memory.checkInstructionsFormed_iff ..).mp (by with_unfolding_all decide),
    (Interfaces.Memory.checkDefinitelyBound_iff _).mp (by with_unfolding_all decide),
    unbound _ (by with_unfolding_all decide)⟩

theorem disconnected_component_starts_empty :
    ¬ (program [block 0 [.bind p1 (bytes [42])] (ret (bytes [42])),
      block 1 [] (jump 2), block 2 [residual] (jump 1)]).DefinitelyBound (language := language) :=
  unbound _ (by with_unfolding_all decide)

theorem orphan_parameter_supplies_read :
    (program [block 0 [] (ret (bytes [42])),
      {block 1 [residual] (ret (.copy p0)) with params := [⟨u8, p1⟩]}]).DefinitelyBound
        (language := language) :=
  (Interfaces.Memory.checkDefinitelyBound_iff _).mp (by with_unfolding_all decide)

theorem lifetime_end_removes_binding :
    ¬ (program [block 0 [.bind p1 (bytes [42]), .endLifetime ⟨1⟩, residual]
      (ret (.copy p0))]).DefinitelyBound (language := language) :=
  unbound _ (by with_unfolding_all decide)

/-- Duplicate virtual parameter destinations cannot recover both SSA parameters
through one root-indexed lookup. Two distinct destinations remain admissible. -/
theorem virtual_parameter_destinations :
    let b := block 1 [residual] (ret (.copy p0))
    let e := block 0 [] (.jump ⟨⟨1⟩, [⟨u8, bytes [1]⟩, ⟨u8, bytes [2]⟩]⟩)
    ¬ (program [e, {b with params := [⟨u8, p1⟩, ⟨u8, p1⟩]}]).VirtualParamsWF ∧
      (program [e, {b with params := [⟨u8, p1⟩, ⟨u8, p0⟩]}]).VirtualParamsWF := by
  intro b e
  constructor
  · intro h
    have bad := (Interfaces.Memory.checkVirtualParams_iff _).mpr h
    contradiction
  · exact (Interfaces.Memory.checkVirtualParams_iff _).mp (by decide +kernel)

private abbrev physical : MemoryPlace EarlyTy u8 := ⟨p0.logical, .materialized⟩
/-- A physical read cannot become an SSA load when its root is absent from the
physical locals selected by the storage table. -/
theorem physical_read_of_virtual_root_rejected :
    let m := program [block 0 [.bind p0 (bytes [42])] (ret (.copy physical))]
    m.ViewWF (language := language) ∧ m.InstructionsFormed language ∧
      m.VirtualParamsWF ∧ m.DefinitelyBound (language := language) ∧
      ¬ m.HandoffWF (language := language) := by
  intro m
  letI := language.typeDecidableEq
  refine ⟨(checkView_iff (language := language) _).mp (by decide +kernel),
    (Interfaces.Memory.checkInstructionsFormed_iff ..).mp (by decide +kernel),
    (Interfaces.Memory.checkVirtualParams_iff _).mp (by decide +kernel),
    (Interfaces.Memory.checkDefinitelyBound_iff _).mp (by decide +kernel), ?_⟩
  intro h
  have bad : m.checkPromotionPlaces language = false := by decide +kernel
  rw [(Interfaces.Memory.checkPromotionPlaces_iff ..).mpr h.promotion.2.2.2] at bad
  contradiction

private def orphanParam (ty : EarlyTy) : Interfaces.Memory low profile :=
  let orphan := {block 1 [] (ret (bytes [42])) with params := [⟨ty, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩]}
  let m := program [block 0 [.bind p1 (bytes [1]), residual] (ret (.copy p0)), orphan]
  {m with functions := m.functions.map (fun (ls, g) => ((⟨2⟩, ty) :: ls, g))
          storage := [(base.entry, [(⟨2⟩, .virtual), (⟨0⟩, .virtual), (⟨1⟩, .virtual)])]}

/-- Even an unused parameter of a disconnected block must have a valid register
type. The entry's residual addition requires correspondence for the whole graph. -/
theorem undeclared_orphan_register_rejected :
    let m := orphanParam (.nominal ⟨base.entry.module, ⟨"Undeclared"⟩⟩)
    m.ViewWF (language := language) ∧ m.InstructionsFormed language ∧
      m.VirtualParamsWF ∧ m.DefinitelyBound (language := language) ∧
      ¬ m.HandoffWF (language := language) ∧ (orphanParam u8).HandoffWF (language := language) := by
  intro m
  letI := language.typeDecidableEq
  refine ⟨(checkView_iff (language := language) _).mp (by decide +kernel),
    (Interfaces.Memory.checkInstructionsFormed_iff ..).mp (by decide +kernel),
    (Interfaces.Memory.checkVirtualParams_iff _).mp (by decide +kernel),
    (Interfaces.Memory.checkDefinitelyBound_iff _).mp (by decide +kernel), ?_,
    (checkHandoff_iff (language := language) _).mp (by decide +kernel)⟩
  intro h
  have bad : m.checkPromotionPlaces language = false := by decide +kernel
  rw [(Interfaces.Memory.checkPromotionPlaces_iff ..).mpr h.promotion.2.2.2] at bad
  contradiction

private abbrev load (n : Nat) : LocatedOp (LegacySSAInst low) := ⟨origin, .load ⟨n⟩ physical.logical⟩

/-- Two uses of the same physical place require two matching results, in operand order. -/
theorem repeated_physical_operand_loads :
    let operands : List (Sigma (MemoryRead EarlyTy low.literal)) :=
      [⟨u8, .copy physical⟩, ⟨u8, .move physical⟩]
    let images : List (Sigma (LegacySSARead EarlyTy low.literal)) := [⟨u8, .value ⟨5⟩⟩, ⟨u8, .value ⟨6⟩⟩]
    LegacyOperandLoads LegacySSAEnv.empty operands images [load 5, load 6] ∧
    ¬ LegacyOperandLoads LegacySSAEnv.empty operands images [load 6, load 5] ∧
    ¬ LegacyOperandLoads LegacySSAEnv.empty operands images [load 5] := by
  dsimp only
  refine ⟨.load rfl (.load rfl .nil), ?_, ?_⟩
  · intro h
    cases h with
    | direct img _ => obtain ⟨_, _, _, mem, _⟩ := img; cases mem
  · intro h
    cases h with
    | direct img _ => obtain ⟨_, _, _, mem, _⟩ := img; cases mem
    | load _ tail =>
      cases tail with
      | direct img _ => obtain ⟨_, _, _, mem, _⟩ := img; cases mem

/-- A literal return cannot introduce a load, even when the extra place is declared. -/
theorem literal_return_rejects_stray_load (mg : MemoryGraph low) (sg : LegacySSAGraph low) :
    ¬ LegacyTermLowers mg sg id (fun _ => LegacySSAEnv.empty) LegacySSAEnv.empty [load 5]
      (ret (bytes [42])) (.ret (some ⟨u8, .literal ⟨[42]⟩⟩)) := by
  rintro ⟨_, loads, _⟩
  cases loads with
  | direct _ tail => cases tail
  | load src _ => cases src

end ConcreteChecks.PromotionFormation
