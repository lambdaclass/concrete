import Concrete.Memory

namespace Concrete.Interfaces

section EntryState

open ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- No register-view step from a PC past the end of the lowered body (or with no body or no
metadata block). -/
theorem RegView.step_none_of_past {rv : RegView lang profile} {q n : MemoryRegisters language profile}
    (h : ∀ body blk, rv.bodyAt q.frame q.block = some body → rv.metaView.blockAt q = some blk →
      body.length < q.instruction) : ¬ rv.Step q n := by
  have hO : ∀ p ex, ¬ rv.StepOutcome q p ex := by
    rintro p ex ⟨body, blk, hB, hBlk, hM⟩
    have hl := h body blk hB hBlk
    rw [List.getElem?_eq_none (by omega)] at hM
    exact absurd hM.1 (by omega)
  intro hS
  unfold RegView.Step at hS
  split at hS
  · exact hS
  split at hS
  · exact hO _ _ hS.2.choose_spec
  · exact hO _ _ hS

/-- No register-view observation from an unexhausted PC past the end of the lowered body (or with
no body or no metadata block). -/
theorem RegView.terminalObservation_none_of_past {rv : RegView lang profile}
    {q : MemoryRegisters language profile} (hEx : q.resourceExhausted = false)
    (h : ∀ body blk, rv.bodyAt q.frame q.block = some body → rv.metaView.blockAt q = some blk →
      body.length < q.instruction) :
    rv.terminalObservation q = none := by
  unfold RegView.terminalObservation
  cases hB : rv.bodyAt q.frame q.block with
  | none => simp [hEx]
  | some body =>
    cases hBlk : rv.metaView.blockAt q with
    | none => simp [hEx]
    | some blk =>
      have hl := h body blk hB hBlk
      have hne : q.instruction ≠ body.length := by omega
      simp [hEx, List.getElem?_eq_none (by omega : body.length ≤ q.instruction), hne]

/-- **The register view's hosted entry is initial or stuck.** Either `entryState` is a
`RegView.Initial` state, or it takes no step and has no hosted result (no entry graph, block or
lowered body, or an entry block with parameters, whose PC is then past the end of its lowered
body). This is the bridge `entry_initial_of_safe` draws for `Memory`, read against `bodies`. -/
theorem RegView.entryState_initial_or_stuck (rv : RegView lang profile) :
    rv.Initial rv.entryState ∨
      ((∀ n, ¬ rv.Step rv.entryState n) ∧ rv.hostedResult rv.entryState = none) := by
  have hStuck : (∀ body blk, rv.bodyAt rv.entryState.frame rv.entryState.block = some body →
      rv.metaView.blockAt rv.entryState = some blk → body.length < rv.entryState.instruction) →
      (∀ n, ¬ rv.Step rv.entryState n) ∧ rv.hostedResult rv.entryState = none := fun h =>
    ⟨fun _ => RegView.step_none_of_past h,
      RegView.hostedResult_none_of_observation (RegView.terminalObservation_none_of_past rfl h)⟩
  cases hg : rv.metaView.graphAt rv.metaView.entry with
  | none =>
    exact .inr (hStuck fun _ _ _ hb => by simp [Memory.blockAt, RegView.entryState, hg] at hb)
  | some g =>
    cases hf : g.blocks.find? (·.id == g.entry) with
    | none =>
      exact .inr (hStuck fun _ _ _ hb => by simp [Memory.blockAt, RegView.entryState, hg, hf] at hb)
    | some blk =>
      by_cases hp : blk.params.length = 0
      · cases hbd : rv.bodyAt rv.metaView.entry g.entry with
        | none =>
          exact .inr (hStuck fun _ _ hb _ => by simp [RegView.entryState, hg, hbd] at hb)
        | some body =>
          refine .inl ⟨⟨rfl, rfl, ⟨g, by simp [RegView.entryState, hg], by simp [RegView.entryState, hg]⟩,
            ⟨blk, by simp [Memory.blockAt, RegView.entryState, hg, hf], List.length_eq_zero_iff.mp hp⟩,
            by simp [RegView.entryState, hg, hf, List.length_eq_zero_iff.mp hp],
            rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩,
            body, by simp [RegView.entryState, hg, hbd]⟩
      · refine .inr (hStuck fun b _ hb _ => ?_)
        have hp' : blk.params ≠ [] := fun h => hp (by rw [h]; rfl)
        simp [RegView.entryState, hg] at hb
        simp [RegView.entryState, hg, hf, hp', hb]

end EntryState

open ConcreteSpec.Core ConcreteSpec.StageInterface

private theorem registerAlistLookupMem {κ α : Type} [DecidableEq κ] {l : AList κ α} {k : κ} {v : α}
    (h : AList.lookup l k = some v) : (k, v) ∈ l := by
  induction l with
  | nil => cases h
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [AList.lookup] at h
    split at h
    · rename_i heq; subst heq; cases Option.some.inj h; exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (ih h)

/-- Executable formation checker for one normalized register function CFG. -/
def checkFunctionRegisterFormed (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (prog : NormalizedRegProgram lang profile)
    (fn : FnId) (locals : LocalTypes language.operands.Ty)
    (graph : NormalizedCFG lang) :
    Bool :=
  letI := language.typeDecidableEq
  let nodes := graph.blocks.map Block.id
  let edges := graph.blocks.flatMap fun blk =>
    blk.ending.successors.map fun edge => (blk.id, edge.target)
  let defs := registerFunctionDefTable graph
  decide (List.map Prod.fst locals).Nodup &&
  locals.all (fun entry => typeValid language prog.declarations profile.memoryTarget entry.2) &&
  decide nodes.Nodup &&
  match AList.lookup prog.signatures fn with
  | none => false
  | some sig =>
    (graph.blocks.any fun entryBlk =>
      entryBlk.id == graph.entry && decide (entryBlk.params.map Sigma.fst = sig.parameters)) &&
    decide (List.map Prod.fst defs).Nodup &&
    defs.all (fun d => typeValid language prog.declarations profile.memoryTarget d.2.1) &&
    graph.blocks.all fun blk =>
      (blk.ending.successors.all fun edge =>
        graph.blocks.any fun tgt =>
          tgt.id == edge.target && decide (edge.arguments.map Sigma.fst = tgt.params.map Sigma.fst)) &&
      (match blk.ending with
        | .ret operand => decide (operand.map Sigma.fst = sig.result)
        | .invalid => false
        | _ => true) &&
      blk.ending.reads.all (ssaReadLiteralOk language) &&
      (blk.ending.regUses.all fun use =>
        match AList.lookup defs use.1 with
        | none => false
        | some (defTy, defSite) =>
          decide (defTy = use.2) && defSite.checkDominatesUse nodes edges graph.entry ⟨blk.id, .term⟩) &&
      blk.body.zipIdx.all fun pair =>
        ssaOpLocalOk language prog.declarations profile.memoryTarget prog.signatures locals pair.1 &&
        pair.1.regUses.all fun use =>
          match AList.lookup defs use.1 with
          | none => false
          | some (defTy, defSite) =>
            decide (defTy = use.2) && defSite.checkDominatesUse nodes edges graph.entry ⟨blk.id, .inst pair.2⟩

/-- Executable formation checker for a normalized register program. -/
def NormalizedRegProgram.checkFormed (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (prog : NormalizedRegProgram lang profile) : Bool :=
  decide (List.map Prod.fst prog.functions).Nodup &&
  decide (List.map Prod.fst prog.signatures).Nodup &&
  decide (List.map Prod.fst prog.layouts).Nodup &&
  decide (List.map Prod.fst prog.mutableLocals).Nodup &&
  decide (List.map Prod.fst prog.declarations).Nodup &&
  (AList.lookup prog.functions prog.entry).isSome &&
  prog.signatures.all (fun s =>
    s.2.parameters.all (typeValid language prog.declarations profile.memoryTarget) &&
    s.2.result.toList.all (typeValid language prog.declarations profile.memoryTarget)) &&
  prog.functions.all (fun fnEntry =>
    fnEntry.2.1.all fun localEntry =>
      match AList.lookup prog.layouts fnEntry.1 with
      | none => false
      | some fnLayouts =>
        match AList.lookup fnLayouts localEntry.1 with
        | none => false
        | some layout =>
          decide (language.layout prog.declarations profile.memoryTarget localEntry.2 = some layout) &&
          layout.WellFormed profile.memoryTarget) &&
  prog.layouts.all (fun layEntry =>
    decide (List.map Prod.fst layEntry.2).Nodup &&
    match AList.lookup prog.functions layEntry.1 with
    | none => false
    | some (locals, _) =>
      layEntry.2.all fun slot =>
        match AList.lookup locals slot.1 with
        | none => false
        | some ty =>
          decide (language.layout prog.declarations profile.memoryTarget ty = some slot.2) &&
          slot.2.WellFormed profile.memoryTarget) &&
  prog.mutableLocals.all (fun mutEntry =>
    match AList.lookup prog.functions mutEntry.1 with
    | none => false
    | some (locals, _) =>
      mutEntry.2.all fun root => (AList.lookup locals root).isSome) &&
  prog.functions.all fun fnEntry =>
    checkFunctionRegisterFormed language prog fnEntry.1 fnEntry.2.1 fnEntry.2.2

private theorem checkUseDominated_iff (language : CoreLanguage)
    (nodes : List BlockId) (edges : List (BlockId × BlockId)) (entry : BlockId)
    (defs : AList Nat (language.operands.Ty × DefSite))
    (use : Nat × language.operands.Ty) (useSite : UseSite) :
    (letI := language.typeDecidableEq
      match AList.lookup defs use.1 with
      | none => false
      | some (defTy, defSite) =>
        decide (defTy = use.2) && defSite.checkDominatesUse nodes edges entry useSite) = true ↔
      ∃ defSite, AList.lookup defs use.1 = some (use.2, defSite) ∧
        defSite.DominatesUse nodes edges entry useSite := by
  letI := language.typeDecidableEq
  cases hlook : AList.lookup defs use.1 with
  | none =>
    simp
  | some pair =>
    rcases pair with ⟨defTy, defSite⟩
    simp only [Bool.and_eq_true, decide_eq_true_eq, DefSite.checkDominatesUse_eq_true_iff]
    constructor
    · rintro ⟨rfl, hdom⟩
      exact ⟨defSite, rfl, hdom⟩
    · rintro ⟨ds, heq, hdom⟩
      rcases Prod.mk.inj (Option.some.inj heq) with ⟨rfl, rfl⟩
      exact ⟨rfl, hdom⟩

private theorem checkFunctionRegisterFormed_eq_true_iff (language : CoreLanguage)
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (prog : NormalizedRegProgram lang profile)
    (fn : FnId) (locals : LocalTypes language.operands.Ty)
    (graph : NormalizedCFG lang) :
    checkFunctionRegisterFormed language prog fn locals graph = true ↔
      FunctionRegisterFormed language prog fn locals graph := by
  letI := language.typeDecidableEq
  unfold checkFunctionRegisterFormed FunctionRegisterFormed
  dsimp only
  cases hsig : AList.lookup prog.signatures fn with
  | none =>
    simp
  | some sig =>
    simp only [Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true, Option.some.injEq,
      exists_eq_left']
    constructor
    · rintro ⟨⟨⟨hlocNd, hlocTy⟩, hnodNd⟩, ⟨⟨⟨hentry, hdefNd⟩, hdefTy⟩, hblks⟩⟩
      refine ⟨hlocNd, hlocTy, hnodNd, ?_, hdefNd, hdefTy, ?_⟩
      · obtain ⟨eb, hebMem, hebCond⟩ := List.any_eq_true.mp hentry
        have hc := Bool.and_eq_true_iff.mp hebCond
        exact ⟨eb, hebMem, eq_of_beq hc.1, of_decide_eq_true hc.2⟩
      · intro blk hblk
        have hb := hblks blk hblk
        rcases hb with ⟨⟨⟨⟨hedges, hend⟩, htermLits⟩, htermUses⟩, hbody⟩
        refine ⟨?_, ?_, htermLits, ?_, ?_⟩
        · intro edge hedge
          obtain ⟨tgt, htgtMem, htgtCond⟩ := List.any_eq_true.mp (hedges edge hedge)
          have hc := Bool.and_eq_true_iff.mp htgtCond
          exact ⟨tgt, htgtMem, eq_of_beq hc.1, of_decide_eq_true hc.2⟩
        · cases he : blk.ending with
          | jump _ => trivial
          | branch _ _ _ => trivial
          | ret operand => rw [he] at hend; exact of_decide_eq_true hend
          | trapOk => trivial
          | invalid => rw [he] at hend; cases hend
        · intro use huse
          exact (checkUseDominated_iff language _ _ _ _ use ⟨blk.id, .term⟩).mp (htermUses use huse)
        · intro pair hpair
          have hp := hbody pair hpair
          refine ⟨hp.1, fun use huse => ?_⟩
          exact (checkUseDominated_iff language _ _ _ _ use ⟨blk.id, .inst pair.2⟩).mp (hp.2 use huse)
    · rintro ⟨hlocNd, hlocTy, hnodNd, ⟨eb, hebMem, hebId, hebParams⟩, hdefNd, hdefTy, hblks⟩
      refine ⟨⟨⟨hlocNd, hlocTy⟩, hnodNd⟩, ⟨⟨⟨?_, hdefNd⟩, hdefTy⟩, ?_⟩⟩
      · exact List.any_eq_true.mpr ⟨eb, hebMem, by simp [hebId, hebParams]⟩
      · intro blk hblk
        obtain ⟨hedges, hend, htermLits, htermUses, hbody⟩ := hblks blk hblk
        refine ⟨⟨⟨⟨?_, ?_⟩, htermLits⟩, ?_⟩, ?_⟩
        · intro edge hedge
          obtain ⟨tgt, htgtMem, htgtId, htgtArgs⟩ := hedges edge hedge
          exact List.any_eq_true.mpr ⟨tgt, htgtMem, by simp [htgtId, htgtArgs]⟩
        · cases he : blk.ending with
          | jump _ => rfl
          | branch _ _ _ => rfl
          | ret operand => rw [he] at hend; exact decide_eq_true hend
          | trapOk => rfl
          | invalid => rw [he] at hend; exact hend.elim
        · intro use huse
          exact (checkUseDominated_iff language _ _ _ _ use ⟨blk.id, .term⟩).mpr (htermUses use huse)
        · intro pair hpair
          obtain ⟨hloc, huses⟩ := hbody pair hpair
          exact ⟨hloc, fun use huse =>
            (checkUseDominated_iff language _ _ _ _ use ⟨blk.id, .inst pair.2⟩).mpr (huses use huse)⟩

private theorem NormalizedRegProgram.checkFormed_eq_true_iff (language : CoreLanguage)
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (prog : NormalizedRegProgram lang profile) :
    prog.checkFormed language = true ↔ prog.Formed language := by
  unfold NormalizedRegProgram.checkFormed NormalizedRegProgram.Formed
  simp only [Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true]
  constructor
  · rintro ⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨hfnNd, hsigNd⟩, hlayNd⟩, hmutNd⟩, hdeclNd⟩, hentry⟩, hsigTy⟩, hfnLay⟩, hlayInv⟩, hmutInv⟩, hfns⟩
    refine ⟨hfnNd, hsigNd, hlayNd, hmutNd, hdeclNd, hentry, ⟨hsigTy, ?_, ?_⟩, ?_, ?_, ?_, ?_⟩
    · intro fn hfn
      obtain ⟨row, hrow, rfl⟩ := List.mem_map.mp hfn
      have owners := (hlayInv row hrow).2
      cases found : AList.lookup prog.functions row.1 with
      | none => simp [found] at owners
      | some val => exact List.mem_map.mpr ⟨_, registerAlistLookupMem found, rfl⟩
    · intro fn hfn
      obtain ⟨row, hrow, rfl⟩ := List.mem_map.mp hfn
      obtain ⟨sig, hs, _⟩ :=
        ((checkFunctionRegisterFormed_eq_true_iff language prog _ _ _).mp (hfns row hrow)).2.2.2
      simp [hs]
    · intro fnEntry hfn localEntry hloc
      have h := hfnLay fnEntry hfn localEntry hloc
      cases hl1 : AList.lookup prog.layouts fnEntry.1 with
      | none => simp [hl1] at h
      | some fnLayouts =>
        simp only [hl1] at h
        cases hl2 : AList.lookup fnLayouts localEntry.1 with
        | none => simp [hl2] at h
        | some layout =>
          simp only [hl2, Bool.and_eq_true, decide_eq_true_eq] at h
          exact ⟨fnLayouts, layout, rfl, hl2, h.1, h.2⟩
    · intro layEntry hlay
      obtain ⟨hnd, hrest⟩ := hlayInv layEntry hlay
      refine ⟨hnd, ?_⟩
      cases hfn : AList.lookup prog.functions layEntry.1 with
      | none => simp [hfn] at hrest
      | some pair =>
        rcases pair with ⟨locals, graph⟩
        simp only [hfn, List.all_eq_true] at hrest
        refine ⟨locals, graph, rfl, fun slot hslot => ?_⟩
        have hs := hrest slot hslot
        cases hlt : AList.lookup locals slot.1 with
        | none => simp [hlt] at hs
        | some ty =>
          simp only [hlt, Bool.and_eq_true, decide_eq_true_eq] at hs
          exact ⟨ty, rfl, hs.1, hs.2⟩
    · intro mutEntry hmut
      have h := hmutInv mutEntry hmut
      cases hfn : AList.lookup prog.functions mutEntry.1 with
      | none => simp [hfn] at h
      | some pair =>
        rcases pair with ⟨locals, graph⟩
        simp only [hfn, List.all_eq_true] at h
        exact ⟨locals, graph, rfl, h⟩
    · intro fnEntry hfn
      exact (checkFunctionRegisterFormed_eq_true_iff language prog _ _ _).mp (hfns fnEntry hfn)
  · rintro ⟨hfnNd, hsigNd, hlayNd, hmutNd, hdeclNd, hentry, hsigTy, hfnLay, hlayInv, hmutInv, hfns⟩
    refine ⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨hfnNd, hsigNd⟩, hlayNd⟩, hmutNd⟩, hdeclNd⟩, hentry⟩, hsigTy.signatureTypes⟩, ?_⟩, ?_⟩, ?_⟩, ?_⟩
    · intro fnEntry hfn localEntry hloc
      obtain ⟨fnLayouts, layout, hl1, hl2, hmatch, hwf⟩ := hfnLay fnEntry hfn localEntry hloc
      simp [hl1, hl2, hmatch, hwf]
    · intro layEntry hlay
      obtain ⟨hnd, locals, graph, hfn, hslots⟩ := hlayInv layEntry hlay
      refine ⟨hnd, ?_⟩
      simp only [hfn, List.all_eq_true]
      intro slot hslot
      obtain ⟨ty, hlt, hmatch, hwf⟩ := hslots slot hslot
      simp [hlt, hmatch, hwf]
    · intro mutEntry hmut
      obtain ⟨locals, graph, hfn, hroots⟩ := hmutInv mutEntry hmut
      simp only [hfn, List.all_eq_true]
      exact hroots
    · intro fnEntry hfn
      exact (checkFunctionRegisterFormed_eq_true_iff language prog _ _ _).mpr (hfns fnEntry hfn)

/-- Executable register-formation decision procedure matching `RegisterFormation`. -/
def checkRegisterFormation {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ir : RegisterIR lang profile) : Bool :=
  ir.normalize.checkFormed language

theorem checkRegisterFormation_eq_true_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (ir : RegisterIR lang profile) :
    checkRegisterFormation (language := language) ir = true ↔
      RegisterFormation (language := language) ir :=
  NormalizedRegProgram.checkFormed_eq_true_iff language ir.normalize

instance instDecidableRegisterFormation {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (ir : RegisterIR lang profile) : Decidable (RegisterFormation (language := language) ir) :=
  decidable_of_iff (checkRegisterFormation (language := language) ir = true)
    (checkRegisterFormation_eq_true_iff ir)

abbrev SSA.checkRegisterFormation {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (ssa : SSA lang profile) :
    Bool :=
  Concrete.Interfaces.checkRegisterFormation (language := language) (.ssa ssa)

theorem SSA.checkRegisterFormation_eq_true_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (ssa : SSA lang profile) :
    ssa.checkRegisterFormation (language := language) = true ↔
      ssa.RegisterFormation (language := language) :=
  Concrete.Interfaces.checkRegisterFormation_eq_true_iff (.ssa ssa)

abbrev BIR.checkRegisterFormation {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (bir : BIR lang profile) :
    Bool :=
  Concrete.Interfaces.checkRegisterFormation (language := language) (.bir bir)

theorem BIR.checkRegisterFormation_eq_true_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (bir : BIR lang profile) :
    bir.checkRegisterFormation (language := language) = true ↔
      bir.RegisterFormation (language := language) :=
  Concrete.Interfaces.checkRegisterFormation_eq_true_iff (.bir bir)

section FormationFacts

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

def SSA.LayoutOwnersLocal (ssa : SSA lang profile) (row : FnId × AList PlaceId Layout) : Prop :=
  match AList.lookup ssa.functions row.1 with
  | some (locals, _) => ∀ slot ∈ row.2, (AList.lookup locals slot.1).isSome = true
  | none => False

/-- Register formation supplies the static facts used by the renaming simulation. -/
structure SSA.Formed (ssa : SSA lang profile) : Prop where
  defsNodup : ∀ row ∈ ssa.functions, ((graphDefs row.2.2).map (·.2.id)).Nodup
  layoutSlotsLocal : ∀ row ∈ ssa.layouts, ssa.LayoutOwnersLocal row
  functionsNodup : (List.map Prod.fst ssa.functions).Nodup

private theorem normalizedDefIds {Ty : Type} {lowering : LoweringLanguage Ty}
    (graph : SSAGraph lowering) :
    List.map Prod.fst (registerFunctionDefTable (normalizeSSAGraph graph)) =
      (graphDefs graph).map (·.2.id) := by
  simp only [normalizeSSAGraph, registerFunctionDefTable, graphDefs, List.flatMap_map, List.map_flatMap]
  congr 1
  funext b
  simp only [List.map_append, List.map_map, List.map_flatMap, blockDefs, SSAOp.defs]
  congr 1
  have body : b.body.zipIdx.map Prod.fst = b.body := by simp
  have eq := congrArg (fun ops => ops.flatMap (fun op => (opDefs op).map (·.2.id))) body
  simp only [List.flatMap_map] at eq
  exact eq

theorem SSA.RegisterFormation.formed {ssa : SSA lang profile}
    (h : ssa.RegisterFormation (language := language)) : ssa.Formed := by
  let normalize := (RegisterIR.ssa ssa).normalize
  have formed : normalize.Formed language := h
  have fnKeys : (List.map Prod.fst ssa.functions).Nodup := by
    simpa only [normalize, RegisterIR.normalize, AList.map, List.map_map, Function.comp_def] using formed.1
  refine ⟨?_, ?_, fnKeys⟩
  · rintro ⟨fn, locals, graph⟩ member
    have row := formed.2.2.2.2.2.2.2.2.2.2 (fn, locals, normalizeSSAGraph graph)
      (List.mem_map_of_mem member)
    obtain ⟨_, _, _, sig, _, _, defs, _, _⟩ := row
    exact normalizedDefIds graph ▸ defs
  · intro row member
    obtain ⟨_, locals, graph, found, slots⟩ := formed.2.2.2.2.2.2.2.2.1 row member
    unfold SSA.LayoutOwnersLocal
    simp only [normalize, RegisterIR.normalize, AList.lookup_map] at found
    cases original : AList.lookup ssa.functions row.1 with
    | none => simp [original] at found
    | some entry =>
      obtain ⟨localTypes, cfg⟩ := entry
      simp only [original, Option.map_some, Option.some.injEq, Prod.mk.injEq] at found
      obtain ⟨rfl, _⟩ := found
      intro slot hslot
      obtain ⟨ty, typed, _, _⟩ := slots slot hslot
      simpa using congrArg Option.isSome typed

theorem SSA.WF.origins_bind {ssa : SSA lang profile}
    (wf : ssa.WF (language := language)) :
    ∀ origin ∈ ssa.origins, ∃ span, origin.lexical.Binds ssa.project span := by
  intro origin member
  simp only [SSA.origins, CFG.registerOrigins] at member
  obtain ⟨⟨fn, locals, graph⟩, hfn, rest⟩ := List.mem_flatMap.mp member
  obtain ⟨block, hb, rest⟩ := List.mem_flatMap.mp rest
  let rv := ssa.regView (language := language)
  let base := graphBase locals graph
  rcases List.mem_append.mp rest with bodyOrBoundary | term
  · rcases List.mem_append.mp bodyOrBoundary with body | boundary
    · obtain ⟨op, ho, eq⟩ := List.mem_filterMap.mp body
      cases op with
      | synthetic => cases eq
      | located origin' inst =>
        cases Option.some.inj eq
        let decodedBlocks := graph.blocks.toList.map fun b => (b.id, b.body.map (decodeRegOp base))
        have h1 : (fn, decodedBlocks) ∈ rv.bodies := by
          simp only [rv, SSA.regView, registerView, decodedBlocks, List.map_map]
          exact List.mem_map_of_mem hfn
        have h2 : (block.id, block.body.map (decodeRegOp base)) ∈ decodedBlocks :=
          List.mem_map_of_mem hb
        have h3 : RegOp.located origin (decodeInst base inst) ∈ block.body.map (decodeRegOp base) :=
          List.mem_map_of_mem ho
        exact (wf.2.2.1 _ h1 _ h2 _ h3).2
    · apply wf.2.1.origins_bind
      change origin ∈ rv.metaView.origins
      unfold Memory.origins CFG.origins
      simp only [rv, SSA.regView, registerView, List.flatMap_map, Array.toList_map]
      exact List.mem_flatMap.mpr ⟨(fn, locals, graph), hfn,
        List.mem_flatMap.mpr ⟨block, hb, List.mem_append_left _ (List.mem_append_right _ boundary)⟩⟩
  · apply wf.2.1.origins_bind
    change origin ∈ rv.metaView.origins
    unfold Memory.origins CFG.origins
    simp only [rv, SSA.regView, registerView, List.flatMap_map, Array.toList_map]
    refine List.mem_flatMap.mpr ⟨(fn, locals, graph), hfn, List.mem_flatMap.mpr ⟨block, hb, ?_⟩⟩
    apply List.mem_append_right
    cases termEq : block.ending with
    | trap kind o =>
      simp only [termEq, Terminator.origins] at term ⊢
      exact term
    | _ => simp [termEq, Terminator.origins] at term

end FormationFacts

end Concrete.Interfaces

namespace Concrete.SSA

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

/-- Validate SSA at its frozen boundary using `LegacyRegisterFormation` and the shared Memory handoff check. -/
def legacyCheckHandoff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ssa : Interfaces.LegacySSA lang profile) : Bool :=
  letI := language.typeDecidableEq
  ssa.checkRegisterFormation (language := language) &&
    Memory.checkView (language := language) (ssa.memoryView (language := language))

theorem legacyCheckHandoff_iff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ssa : Interfaces.LegacySSA lang profile) :
    legacyCheckHandoff (language := language) ssa = true ↔ ssa.WF (language := language) := by
  letI := language.typeDecidableEq
  simp only [legacyCheckHandoff, Bool.and_eq_true, Interfaces.LegacySSA.checkRegisterFormation_eq_true_iff,
    Memory.checkView_iff (language := language) (ssa.memoryView (language := language)),
    Interfaces.LegacySSA.WF]

private def checkBodyOrigin {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (rv : RegView lang profile) : MemoryViewOp lang → Bool
  | .located origin _ => Concrete.CFG.checkSpan rv.metaView.project origin.lexical
  | .synthetic .. => true

private theorem checkBodyOrigin_iff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (rv : RegView lang profile) (op : MemoryViewOp lang) :
    checkBodyOrigin (language := language) rv op = true ↔
      match op with
      | .located origin _ => ∃ span, origin.lexical.Binds rv.metaView.project span
      | .synthetic .. => True := by
  cases op with
  | located => exact Concrete.CFG.checkSpan_iff _ _
  | synthetic => simp [checkBodyOrigin]

/-- Validate the final SSA handoff against register formation and the decoded view. -/
def checkHandoff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ssa : Interfaces.SSA lang profile) : Bool :=
  letI := language.typeDecidableEq
  let rv := ssa.regView (language := language)
  ssa.checkRegisterFormation (language := language) &&
    (Concrete.Memory.checkView (language := language) rv.metaView &&
      (rv.bodies.all (fun fn => fn.2.all fun block => block.2.all fun op =>
        rv.opBodyOk (language := language) op && checkBodyOrigin rv op) &&
       decide (List.map (fun (fn, blocks) => (fn, List.map Prod.fst blocks)) rv.bodies =
         List.map (fun (fn, _, graph) => (fn, graph.blocks.toList.map Block.id)) rv.metaView.functions)))

theorem checkHandoff_iff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (ssa : Interfaces.SSA lang profile) :
    checkHandoff (language := language) ssa = true ↔ ssa.WF (language := language) := by
  letI := language.typeDecidableEq
  simp only [checkHandoff, Bool.and_eq_true, Interfaces.SSA.checkRegisterFormation_eq_true_iff,
    Concrete.Memory.checkView_iff, List.all_eq_true, checkBodyOrigin_iff, decide_eq_true_eq,
    Interfaces.SSA.WF, RegView.ViewWF, RegView.BodiesFormed, RegView.BodyKeysMatch]
  exact Iff.rfl

private abbrev controlLanguage := sliceLoweringLanguage slice0
private def controlProfile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩

private def loopControl (ending : Terminator
    (Sigma (LegacySSARead _ controlLanguage.literal)) (LegacySSARead _ controlLanguage.literal controlLanguage.bool)) :
    Interfaces.LegacySSA controlLanguage controlProfile :=
  let fn : FnId := ⟨⟨⟨⟨"control"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"control"⟩], by decide⟩, ⟨"main"⟩⟩
  let project := Project.singleton mainSourcePath (SourceText.ofBytes [])
  ⟨project, fn, [(fn, ⟨[], none⟩)], [(fn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], ending, []⟩]⟩)], [], [], []⟩

example : legacyCheckHandoff (language := sliceLanguage slice0) (loopControl (.jump ⟨⟨0⟩, []⟩)) = true :=
  by with_unfolding_all rfl
example : legacyCheckHandoff (language := sliceLanguage slice0) (loopControl .invalid) = false :=
  by with_unfolding_all rfl
example : legacyCheckHandoff (language := sliceLanguage slice0)
    ({ loopControl (.jump ⟨⟨0⟩, []⟩) with functions := [] } : Interfaces.LegacySSA controlLanguage controlProfile) = false := by with_unfolding_all rfl

private abbrev fixtureLanguage := sliceLoweringLanguage slice0
private def fixtureProfile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩

private def fixtureLoop (ending : Terminator
    (Sigma (SSARead _ fixtureLanguage.literal)) (SSARead _ fixtureLanguage.literal fixtureLanguage.bool)) :
    Interfaces.SSA fixtureLanguage fixtureProfile :=
  let fn : FnId := ⟨⟨⟨⟨"control"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"control"⟩], by decide⟩, ⟨"main"⟩⟩
  let project := Project.singleton mainSourcePath (SourceText.ofBytes [])
  ⟨project, fn, [(fn, ⟨[], none⟩)], [(fn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], ending, []⟩]⟩)], [], [], []⟩

example : checkHandoff (language := sliceLanguage slice0) (fixtureLoop (.jump ⟨⟨0⟩, []⟩)) = true :=
  by with_unfolding_all rfl
example : checkHandoff (language := sliceLanguage slice0) (fixtureLoop .invalid) = false :=
  by with_unfolding_all rfl
example : checkHandoff (language := sliceLanguage slice0)
    ({ fixtureLoop (.jump ⟨⟨0⟩, []⟩) with functions := [] } : Interfaces.SSA fixtureLanguage fixtureProfile) = false := by with_unfolding_all rfl

end Concrete.SSA
