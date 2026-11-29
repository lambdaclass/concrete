import Concrete.Interfaces.Contracts

/-! Preservation of instruction-local formation under Memory-to-SSA promotion. -/

namespace Concrete.Interfaces
open ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface

section

variable {Ty : Type} {lang : LoweringLanguage Ty} {env : SSAEnv Ty lang}

private theorem ReadImage.direct_unique {ty} {m : MemoryRead Ty lang.literal ty} {a b : SSARead Ty lang.literal ty}
    (x : ReadImage env [] m a) (y : ReadImage env [] m b) : a = b := by
  cases m with
  | literal => exact x.trans y.symm
  | copy p | move p =>
    cases p with | mk loc s =>
      cases s with
      | virtual => cases x.2.symm.trans y.2; rfl
      | materialized => obtain ⟨_, _, _, bad, _⟩ := x; cases bad

private theorem ReadImage.direct_no_load {ty} {m : MemoryRead Ty lang.literal ty} {a : SSARead Ty lang.literal ty}
    (x : ReadImage env [] m a) : m.loadSource = none := by
  cases m with
  | literal => rfl
  | copy p | move p =>
    cases p with | mk loc s =>
      cases s with
      | virtual => rfl
      | materialized => obtain ⟨_, _, _, bad, _⟩ := x; cases bad

/-- Fixing the incoming environment, source operands and load sequence uniquely determines
the SSA operand list, including repeated reads of one materialized place. -/
theorem OperandLoads.images_unique {ms ss tt ls}
    (left : OperandLoads env ms ss ls) (right : OperandLoads env ms tt ls) : ss = tt := by
  induction left generalizing tt with
  | nil => cases right; rfl
  | direct img _ ih =>
    cases right with
    | direct img' tail => rw [ReadImage.direct_unique img img', ih tail]
    | load src _ => rw [ReadImage.direct_no_load img] at src; cases src
  | load src _ ih =>
    cases right with
    | direct img _ => rw [ReadImage.direct_no_load img] at src; cases src
    | load _ tail => rw [ih tail]

end

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}

/-- A virtual renaming may carry literals from earlier instructions. Their decodings
are the only local formation facts that a subsequent use cannot read from its source. -/
def SSAEnv.LiteralsFormed (env : SSAEnv language.operands.Ty lang) : Prop :=
  ∀ root ty read, env root = some ⟨ty, read⟩ → read.formationOperand.check language [] = true

private theorem read_check_locals (ls : LocalTypes language.operands.Ty) {ty}
    (s : SSARead _ lang.literal ty) :
    s.formationOperand.check language ls = s.formationOperand.check language [] := by
  cases s <;> rfl

private theorem SSAEnv.LiteralsFormed.set {env : SSAEnv _ lang}
    (he : env.LiteralsFormed (language := language)) {r ty} {s : SSARead _ lang.literal ty}
    (hs : s.formationOperand.check language [] = true) :
    (env.set r ⟨ty, s⟩).LiteralsFormed (language := language) := by
  intro root t read h
  unfold SSAEnv.set at h
  split at h
  · cases Option.some.inj h
    exact hs
  · exact he _ _ _ h

private theorem ReadImage.check {env : SSAEnv _ lang} {ls : LocalTypes language.operands.Ty}
    {ty} {m : MemoryRead _ lang.literal ty} {s} {loads}
    (h : ReadImage env loads m s) (he : env.LiteralsFormed (language := language))
    (hm : m.formationOperand.check language ls = true) :
    s.formationOperand.check language [] = true := by
  cases m with
  | literal l => cases h; exact hm
  | copy p | move p =>
    cases p with | mk place storage =>
      cases storage with
      | virtual => exact he _ _ _ h.2
      | materialized => obtain ⟨v, rfl, _⟩ := h; rfl

private theorem EdgeTransfersEnv.literalsFormed {before after : SSAEnv _ lang} {edge block}
    (h : EdgeTransfersEnv before edge block after) (he : before.LiteralsFormed (language := language)) :
    after.LiteralsFormed (language := language) := by
  intro r t read lookup
  rcases h.2.2 r t read lookup with ⟨_, _, _, rfl, _⟩ | kept
  · rfl
  · exact he _ _ _ kept

variable (decls : Declarations) (target : Target)
    (sigs : AList FnId (FunctionSignature language.operands.Ty)) (ls : LocalTypes language.operands.Ty)

private abbrev FormedOps (ops : List (LocatedOp (SSAInst lang))) : Prop :=
  ∀ op ∈ ops, instLocalOk language decls target sigs ls op.instruction = true

private theorem OperandLoads.forms {env : SSAEnv _ lang} {ms ss loads}
    (h : OperandLoads env ms ss loads) (he : env.LiteralsFormed (language := language))
    (hm : ∀ r ∈ ms, r.2.formationOperand.check language ls = true) :
    FormedOps decls target sigs ls loads ∧
    ∀ s ∈ ss, s.2.formationOperand.check language [] = true := by
  induction h with
  | nil => exact ⟨nofun, nofun⟩
  | direct h _ ih =>
    obtain ⟨ops, reads⟩ := ih (fun r hr => hm r (.tail _ hr))
    refine ⟨ops, ?_⟩
    intro value hvalue
    rcases List.mem_cons.mp hvalue with rfl | mem
    · exact h.check he (hm _ (.head _))
    · exact reads _ mem
  | @load ty m p v origin _ _ _ src _ ih =>
    obtain ⟨ops, reads⟩ := ih (fun r hr => hm r (.tail _ hr))
    have valid := hm _ (.head _)
    have place : placeValid language ls p = true := by
      cases m with
      | literal => cases src
      | copy q | move q =>
        cases q with | mk place storage =>
          cases storage <;> simp [MemoryRead.loadSource] at src
          subst p
          exact valid
    constructor
    · intro value hvalue
      rcases List.mem_cons.mp hvalue with rfl | mem
      · simpa [instLocalOk, SSAInst.formationFacts, InstructionFacts.check, OperandFact.check,
          InstructionAction.check] using place
      · exact ops _ mem
    · intro value hvalue
      rcases List.mem_cons.mp hvalue with rfl | mem
      · rfl
      · exact reads _ mem

private theorem store_formed {ty} (p : Place _ ty) (s : SSARead _ lang.literal ty)
    (hp : placeValid language ls p = true) (hs : s.formationOperand.check language [] = true) :
    instLocalOk language decls target sigs ls (SSAInst.store (lang := lang) p s) = true := by
  change (s.formationOperand.check language ls && (placeValid language ls p && true) && true) = true
  rw [read_check_locals, hp, hs]
  rfl

private theorem WriteDest.forms {env env' : SSAEnv _ lang} {ty} {d : MemoryPlace _ ty}
    {s origin stores} (h : WriteDest origin d s env env' stores)
    (he : env.LiteralsFormed (language := language))
    (hd : placeValid language ls d.logical = true)
    (hs : s.formationOperand.check language [] = true) :
    FormedOps decls target sigs ls stores ∧ env'.LiteralsFormed (language := language) := by
  cases d with | mk place storage =>
    cases storage with
    | virtual => obtain ⟨_, rfl, rfl⟩ := h; exact ⟨nofun, he.set hs⟩
    | materialized =>
      obtain ⟨rfl, rfl⟩ := h
      refine ⟨?_, he⟩
      intro op hop
      cases List.mem_singleton.mp hop
      exact store_formed decls target sigs ls place s hd hs

private theorem WriteBindings.forms {env env' : SSAEnv _ lang} {origin mb sb stores}
    (h : WriteBindings origin mb sb env env' stores) (he : env.LiteralsFormed (language := language))
    (hd : ∀ p ∈ mb, placeValid language ls p.2.2.logical = true) :
    FormedOps decls target sigs ls stores ∧ env'.LiteralsFormed (language := language) ∧
    mb.map (fun p => (p.1, p.2.1)) = sb.map (fun p => (p.1, p.2.1)) := by
  induction h with
  | nil => exact ⟨nofun, he, rfl⟩
  | cons write _ ih =>
    obtain ⟨head, mid⟩ := write.forms decls target sigs ls he (hd _ (.head _)) rfl
    obtain ⟨tail, out, eq⟩ := ih mid fun p hp => hd p (.tail _ hp)
    exact ⟨fun op hop => (List.mem_append.mp hop).elim (head op) (tail op), out, congrArg (_ :: ·) eq⟩

private theorem placeValid.declared {ty} {p : Place language.operands.Ty ty}
    (h : placeValid language ls p = true) : (AList.lookup ls p.root).isSome = true := by
  unfold placeValid at h
  split at h <;> simp_all

private theorem ParamStores.forms {ms} {ss : List (Sigma (SSARead _ lang.literal))} {stores}
    (h : ParamStores ms ss stores)
    (hm : ∀ p ∈ ms, placeValid language ls p.2.logical = true)
    (hs : ∀ s ∈ ss, s.2.formationOperand.check language [] = true) :
    FormedOps decls target sigs ls stores := by
  induction h with
  | nil => exact nofun
  | consVirtual _ _ ih => exact ih (fun p hp => hm p (.tail _ hp)) (fun s hr => hs s (.tail _ hr))
  | @consMaterialized ty p s _ _ origin pre rest _ kind _ ih =>
    have tail := ih (fun p hp => hm p (.tail _ hp)) (fun s hr => hs s (.tail _ hr))
    have dest := hm _ (.head _)
    have src := hs _ (.head _)
    have root := placeValid.declared ls dest
    intro op hop
    rcases List.mem_append.mp hop with head | last
    · rcases kind with rfl | rfl <;> simp only [List.mem_cons, List.not_mem_nil, or_false] at head
      · subst op; exact store_formed decls target sigs ls p.logical s dest src
      · rcases head with rfl | rfl
        · simpa [instLocalOk, SSAInst.formationFacts, InstructionFacts.check, InstructionAction.check] using root
        · exact store_formed decls target sigs ls p.logical s dest src
    · exact tail op last

private theorem EdgeLowers.forms {mg sg bm ea env preparation edge targetEdge}
    (h : EdgeLowers (lang := lang) mg sg bm ea env preparation edge targetEdge)
    (he : env.LiteralsFormed (language := language))
    (hm : ∀ p ∈ edge.arguments, p.2.formationOperand.check language ls = true)
    (hp : ∀ b ∈ mg.blocks.toList, ∀ p ∈ b.params, placeValid language ls p.2.logical = true) :
    FormedOps decls target sigs ls preparation := by
  obtain ⟨b, hb, _, _, _, _, rfl, loads, stores, _⟩ := h
  obtain ⟨hl, hs⟩ := loads.forms decls target sigs ls he hm
  have hw := stores.forms decls target sigs ls (hp b hb) hs
  exact fun op hop => (List.mem_append.mp hop).elim (hl op) (hw op)

private theorem TermLowers.forms {mg sg bm ea env rest ending se}
    (h : TermLowers (lang := lang) mg sg bm ea env rest ending se)
    (he : env.LiteralsFormed (language := language))
    (hm : ∀ o ∈ ending.formationOperands, o.check language ls = true)
    (hp : ∀ b ∈ mg.blocks.toList, ∀ p ∈ b.params, placeValid language ls p.2.logical = true) :
    FormedOps decls target sigs ls rest := by
  cases ending with
  | invalid | trap => obtain ⟨rfl, _⟩ := h; exact nofun
  | ret arg =>
    cases arg with
    | none => obtain ⟨rfl, _⟩ := h; exact nofun
    | some arg =>
      obtain ⟨s, loads, _⟩ := h
      exact (loads.forms decls target sigs ls he (by
        intro p mem; cases List.mem_singleton.mp mem; exact hm _ (.head _))).1
  | jump e =>
    obtain ⟨_, _, jump⟩ := h
    exact jump.forms decls target sigs ls he
      (fun p hm' => hm _ (List.mem_map_of_mem (f := fun p => p.2.formationOperand) hm')) hp
  | branch test yes no =>
    obtain ⟨_, _, _, _, _, _, rfl, loads, _, left, right⟩ := h
    have ht := (loads.forms decls target sigs ls he (by
      intro p mem; cases List.mem_singleton.mp mem; exact hm _ (.head _))).1
    have args (p) (mem : p ∈ yes.arguments ++ no.arguments) :=
      hm _ (.tail _ (List.mem_map_of_mem (f := fun p => p.2.formationOperand) mem))
    have hy := left.forms decls target sigs ls he (fun p mem => args p (List.mem_append_left _ mem)) hp
    have hn := right.forms decls target sigs ls he (fun p mem => args p (List.mem_append_right _ mem)) hp
    intro op hop
    rcases List.mem_append.mp hop with pre | last
    · exact (List.mem_append.mp pre).elim (ht op) (hy op)
    · exact hn op last

private theorem args_memFacts {tys} (args : Args (MemoryRead language.operands.Ty lang.literal) tys) :
    args.formationOperands MemoryRead.formationOperand = args.memoryReads.map (fun r => r.2.formationOperand) := by
  induction args with | nil => rfl | cons _ _ ih => simp [Args.formationOperands, Args.memoryReads, ih]

private theorem args_ssaFacts {tys} (args : Args (SSARead language.operands.Ty lang.literal) tys) :
    args.formationOperands SSARead.formationOperand = args.toReads.map (fun r => r.2.formationOperand) := by
  induction args with | nil => rfl | cons _ _ ih => simp [Args.formationOperands, Args.toReads, ih]

private theorem OperandLoads.types {env : SSAEnv _ lang} {ms ss loads}
    (h : OperandLoads env ms ss loads) : ms.map Sigma.fst = ss.map Sigma.fst := by
  induction h with
  | nil => rfl
  | direct _ _ ih | load _ _ ih => exact congrArg (_ :: ·) ih

private theorem FormedOps.append {a b : List (LocatedOp (SSAInst lang))}
    (ha : FormedOps decls target sigs ls a) (hb : FormedOps decls target sigs ls b) :
    FormedOps decls target sigs ls (a ++ b) :=
  fun op member => (List.mem_append.mp member).elim (ha op) (hb op)

private theorem FormedOps.singleton {o} {i : SSAInst lang}
    (formed : instLocalOk language decls target sigs ls i = true) :
    FormedOps decls target sigs ls [⟨o, i⟩] := by
  intro op h; cases List.mem_singleton.mp h; exact formed

/-- Under a valid incoming renaming, every instruction in a lowered segment passes
the same local formation check used by register formation. This includes terminator
preparations and the loads and stores introduced by promotion. -/
theorem SSAGraph.InstsLower.instructionsFormed
    {mg sg bm ea sb env body ending rest emitted}
    (h : SSAGraph.InstsLower (lang := lang) mg sg bm ea sb env body ending rest emitted)
    (widths : ∀ t, language.scalarType (lang.intTy t) = some (.int t))
    (boolean : language.scalarType lang.bool = some .bool)
    (he : env.LiteralsFormed (language := language))
    (hp : ∀ b ∈ mg.blocks.toList, ∀ p ∈ b.params, placeValid language ls p.2.logical = true)
    (hb : ∀ op ∈ body, op.instruction.formationFacts.check language decls target sigs ls = true)
    (ht : ∀ o ∈ ending.formationOperands, o.check language ls = true) :
    ∀ op ∈ rest, instLocalOk language decls target sigs ls op.instruction = true := by
  obtain ⟨_, trace⟩ := h
  change FormedOps decls target sigs ls rest
  induction trace with
  | nil term => exact term.forms decls target sigs ls he ht hp
  | bind loads write _ ih | assign loads write _ ih =>
    have head := hb _ (.head _)
    simp only [MemoryInst.formationFacts, InstructionFacts.check, List.all_cons, List.all_nil,
      InstructionAction.check, Bool.and_true, Bool.and_eq_true] at head
    obtain ⟨pre, reads⟩ := loads.forms decls target sigs ls he (by
      intro r mem; cases List.mem_singleton.mp mem; exact head.1)
    obtain ⟨stores, out⟩ := write.forms decls target sigs ls he head.2 (reads _ (.head _))
    exact (pre.append _ _ _ _ stores).append _ _ _ _ (ih out (fun op h => hb op (.tail _ h)) ht)
  | @op origin opcode types ty dst op args checks addrs post ending block loads stores rest sv sargs env env' em plain
      _ prep write _ ih =>
    have head := hb _ (.head _)
    simp only [MemoryInst.formationFacts, InstructionFacts.check, args_memFacts, List.all_cons,
      List.all_map, List.all_eq_true, Function.comp_apply, Bool.and_eq_true] at head
    obtain ⟨pre, reads⟩ := prep.forms decls target sigs ls he head.1.2
    obtain ⟨ws, out⟩ := write.forms decls target sigs ls he head.1.1 rfl
    have main : instLocalOk language decls target sigs ls
        (SSAInst.op (lang := lang) sv op sargs (addrs.map fun p => ⟨p.1,p.2.logical⟩)) = true := by
      simp only [instLocalOk, SSAInst.formationFacts, InstructionFacts.check, args_ssaFacts,
        List.all_map, List.all_eq_true, Function.comp_apply, Bool.and_eq_true]
      exact ⟨fun r hr => (read_check_locals ls r.2).trans (reads r hr), head.2⟩
    exact ((pre.append _ _ _ _ (FormedOps.singleton _ _ _ _ main)).append _ _ _ _ ws).append _ _ _ _
      (ih out (fun op h => hb op (.tail _ h)) ht)
  | residualAdd residual prep guard update eq tail ih =>
    cases residual
    have head := hb _ (.head _)
    simp only [MemoryInst.formationFacts, InstructionFacts.check, Args.formationOperands, List.all_cons,
      Bool.and_eq_true, List.all_nil, Bool.and_true] at head
    obtain ⟨pre, reads⟩ := prep.forms decls target sigs ls he (by
      intro r hr; rcases List.mem_cons.mp hr with rfl | last
      · exact head.1.2.1
      · cases List.mem_singleton.mp last; exact head.1.2.2)
    apply pre.append _ _ _ _
    apply FormedOps.singleton
    simp only [instLocalOk, SSAInst.formationFacts, InstructionFacts.check, List.all_cons, List.all_nil,
      InstructionAction.check, widths, boolean, beq_self_eq_true, Bool.and_true, Bool.and_eq_true]
    exact ⟨(read_check_locals ls _).trans (reads _ (.head _)),
      (read_check_locals ls _).trans (reads _ (.tail _ (.head _)))⟩
  | addWithOverflow ne prep write flag _ ih =>
    have head := hb _ (.head _)
    simp only [MemoryInst.formationFacts, InstructionFacts.check, List.all_cons, List.all_nil,
      Bool.and_true, Bool.and_eq_true] at head
    obtain ⟨pre, reads⟩ := prep.forms decls target sigs ls he (by
      intro r hr; rcases List.mem_cons.mp hr with rfl | last
      · exact head.1.1
      · cases List.mem_singleton.mp last; exact head.1.2.1)
    obtain ⟨ws, mid⟩ := write.forms decls target sigs ls he head.1.2.2.1 rfl
    obtain ⟨fs, out⟩ := flag.forms decls target sigs ls mid head.1.2.2.2 rfl
    apply FormedOps.append _ _ _ _ _ (ih out (fun op h => hb op (.tail _ h)) ht)
    apply FormedOps.append _ _ _ _ _ fs
    apply FormedOps.append _ _ _ _ _ ws
    apply pre.append _ _ _ _
    apply FormedOps.singleton
    simp only [instLocalOk, SSAInst.formationFacts, InstructionFacts.check, List.all_cons,
      List.all_nil, Bool.and_true, Bool.and_eq_true]
    exact ⟨⟨(read_check_locals ls _).trans (reads _ (.head _)),
      (read_check_locals ls _).trans (reads _ (.tail _ (.head _)))⟩, head.2⟩
  | beginLifetime preparation _ ih | endLifetime preparation _ ih =>
    apply FormedOps.append _ _ _ _ _ (ih (by
      first | exact he | intro root _ _ eq; dsimp only at eq; split at eq <;> first | contradiction | exact he root _ _ eq)
      (fun op h => hb op (.tail _ h)) ht)
    rcases preparation with rfl | rfl
    · exact nofun
    · exact FormedOps.singleton _ _ _ _ (hb _ (.head _))
  | @destructure origin ty src bindings agg sbinds post ending block stores rest env env' em plain
      source write _ ih =>
    have head := hb _ (.head _)
    simp only [MemoryInst.formationFacts, InstructionFacts.check, List.all_cons, List.all_map,
      List.all_eq_true, Function.comp_apply, Bool.and_eq_true] at head
    obtain ⟨ws, out, fields⟩ := write.forms decls target sigs ls he head.1.2
    intro op hop
    rcases List.mem_cons.mp hop with rfl | tail
    · have action := fields ▸ head.2
      cases src with | mk p storage =>
        cases storage with
        | virtual =>
          obtain ⟨_, _, _, rfl⟩ := source
          simpa [instLocalOk, SSAInst.formationFacts, InstructionFacts.check] using action
        | materialized =>
          cases source
          exact Bool.and_eq_true_iff.mpr ⟨by simpa [SSAInst.formationFacts] using head.1.1, action⟩
    · exact (List.mem_append.mp tail).elim (ws op) (ih out (fun op h => hb op (.tail _ h)) ht op)
  | @call origin fn dst args checks post ending block loads stores rest sd ss env env' em plain
      prep write _ ih =>
    have head := hb _ (.head _)
    simp only [MemoryInst.formationFacts, InstructionFacts.check, List.all_append, List.all_map,
      List.all_eq_true, Function.comp_apply, Bool.and_eq_true] at head
    obtain ⟨pre, reads⟩ := prep.forms decls target sigs ls he head.1.1
    have checked : FormedOps decls target sigs ls stores ∧ env'.LiteralsFormed (language := language) ∧
        dst.map Sigma.fst = sd.map Sigma.fst := by
      cases dst with
      | none => obtain ⟨rfl, rfl, rfl⟩ := write; exact ⟨nofun, he, rfl⟩
      | some d =>
        obtain ⟨sv, rfl, w⟩ := write
        have ⟨ops, out⟩ := w.forms decls target sigs ls he (head.1.2 _ (.head _)) rfl
        exact ⟨ops, out, rfl⟩
    obtain ⟨ws, out, tys⟩ := checked
    apply FormedOps.append _ _ _ _ _ (ih out (fun op h => hb op (.tail _ h)) ht)
    apply FormedOps.append _ _ _ _ _ ws
    apply pre.append _ _ _ _
    apply FormedOps.singleton
    simp only [instLocalOk, SSAInst.formationFacts, InstructionFacts.check, List.all_map,
      List.all_eq_true, Function.comp_apply, Bool.and_eq_true, ← prep.types, ← tys]
    exact ⟨fun r hr => (read_check_locals ls r.2).trans (reads r hr), head.2⟩

end Concrete.Interfaces
