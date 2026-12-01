import Concrete.Memory.SSARenamingCallChoice

/-!
# The one program-level lift shape (IR1 spike, unsealed; rd35 lift-shape ruling)

Every program-level backward step (op, bind/assign, begin, end, jump, branch, call, return) has
one result type, `LiftStep`, indexed by a source-only, computable plan (`Memory.liftPlan`):

- `LiftPlan` is the class of the step (`stutter`: the source steps alone, the target does not move
  past its forced prefix; `matched`: every target step at a choice is matched by one source step at
  that choice) and two counts: `pre`, the length of the target's forced run before the stutter or
  the matched step, and `post`, the length of the target's forced run after a matched step before
  the related state.
- The counts are read off the source: `pre` is the number of materialized reads of the source
  instruction's operands (one synthetic load each, `InstRenames.loadCount`), or, at a jump or the
  selected arm of a branch, the edge's materialized reads plus the two jumps into the split block
  `S` and into the capture block `C`; `post` is `C`'s register jump (`1`) at a jump or branch, and
  `0` otherwise.
- The runs are forced runs through `SpikeSSA.Forced` (a decidable syntactic predicate: a synthetic
  load, or a jump or branch terminator). `Forced` only labels the steps a run may take; it does NOT
  mean "not a checkpoint": it also holds at checkpoints (a source block's own jump or branch into
  `S`, an op's first synthetic load). A run's meaning comes from the unique-step facts in
  `ForcedRun`, and its end is pinned by its count and `ForcedRun.det`, never by a `¬Forced` exit: a
  virtual bind followed by an op's loads leaves the target at a forced state.
- `Landed` is the related outcome of a matched step: both exhausted, or the target runs `post`
  forced steps to a state related by `ProgRel` under some map and some ghost stack. The ghost stack
  is existential; the call and return landing lemmas (`Landed.call_stack`, `ProgRel.ret_stack`)
  recover the pushed or popped frame, so one fixed `Landed` serves every lift.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open Concrete.Contracts (Steps)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## The forced-state predicate -/

/-- **A forced register-view state**, decided syntactically: the op at the PC is a synthetic load,
or the PC is at the block's end and the terminator is a jump or a branch. A synthetic transfer, a
located op, a return, a trap and an invalid terminator are not forced.

`forcedAt` is a syntactic label, not a position: it holds at the edge interiors and `C`'s register
jump, but also at checkpoints (a source block's own jump or branch into `S`, the first synthetic
load of an op). It never says "not a checkpoint". Which states a run passes through, and that each
has one successor, is carried by `ForcedRun` itself. That the lowered jumps and branches are only
the split edges' jumps is not claimed, by design: the `LiftPlan` counts together with
`ForcedRun.det` already fix which jumps a related run takes; `BuildsSSA` permits dead blocks; and
the reference lowering adds prologue, guard, trap, continuation and sink blocks. -/
def SpikeRegView.forcedAt (rv : SpikeRegView lang profile) (s : MemoryRegisters language profile) : Bool :=
  match rv.bodyAt s.frame s.block with
  | none => false
  | some body =>
    match body[s.instruction]? with
    | some (.synthetic _ (.load _ _ _)) => true
    | some _ => false
    | none =>
      decide (s.instruction = body.length) &&
        match rv.metaView.blockAt s with
        | some blk =>
          match blk.ending with
          | .jump _ => true
          | .branch _ _ _ => true
          | _ => false
        | none => false

/-- **The forced states of a lowered program** (`SpikeRegView.forcedAt` of its register view). -/
def SpikeSSA.Forced (ssa : SpikeSSA lang profile) (s : MemoryRegisters language profile) : Prop :=
  ssa.regView.forcedAt s = true

instance (ssa : SpikeSSA lang profile) : DecidablePred ssa.Forced :=
  fun s => inferInstanceAs (Decidable (ssa.regView.forcedAt s = true))

theorem SpikeRegView.forcedAt_load {rv : SpikeRegView lang profile} {s : MemoryRegisters language profile}
    {body : List (MemoryViewOp lang)} (hB : rv.bodyAt s.frame s.block = some body) {site : CFGSite}
    {mode : ReadMode} {ty : language.operands.Ty} {dst src : MemoryPlace language.operands.Ty ty}
    (hOp : body[s.instruction]? = some (.synthetic site (.load mode dst src))) :
    rv.forcedAt s = true := by
  unfold SpikeRegView.forcedAt; rw [hB]; simp only [hOp]

theorem SpikeRegView.forcedAt_end {rv : SpikeRegView lang profile} {s : MemoryRegisters language profile}
    {body : List (MemoryViewOp lang)} (hB : rv.bodyAt s.frame s.block = some body)
    (hPC : s.instruction = body.length) {blk : MemoryBlock lang} (hK : rv.metaView.blockAt s = some blk)
    (hE : (∃ e, blk.ending = .jump e) ∨ ∃ t y n, blk.ending = .branch t y n) :
    rv.forcedAt s = true := by
  unfold SpikeRegView.forcedAt; rw [hB]
  simp only [hPC, List.getElem?_eq_none (Nat.le_refl _), decide_true, Bool.true_and, hK]
  rcases hE with ⟨e, he⟩ | ⟨t, y, n, he⟩ <;> rw [he]

/-- A located op is not forced. -/
theorem SpikeRegView.forcedAt_located {rv : SpikeRegView lang profile} {s : MemoryRegisters language profile}
    {body : List (MemoryViewOp lang)} (hB : rv.bodyAt s.frame s.block = some body) {orig : Origin}
    {inst : MemoryInst lang} (hOp : body[s.instruction]? = some (.located orig inst)) :
    rv.forcedAt s = false := by
  unfold SpikeRegView.forcedAt; rw [hB]; simp only [hOp]

/-! ## Forced runs (rd29)

A forced run is a register-view run on which every state before its end satisfies `P` and has
exactly one successor, the next state of the run. `ForcedRun.of_steps` folds the per-state
inversion to the run level: every target run from a forced run's start either is still on it or
has passed its end. The edge prefix is a forced run inside the edge (`EdgeRenaming.prefix_forcedRun`),
and so is `C`'s register jump (`ChoiceFree.forcedRun`); the target-advance wrapper's rank is the
number of forced steps left. A state with forced steps left steps, so it is not exhausted. -/

/-- **A forced run of `k` register-view steps from `a` to `c` through `P`-states.** -/
inductive SpikeRegView.ForcedRun (rv : SpikeRegView lang profile) (P : MemoryRegisters language profile → Prop) :
    Nat → MemoryRegisters language profile → MemoryRegisters language profile → Prop where
  | refl (s : MemoryRegisters language profile) : SpikeRegView.ForcedRun rv P 0 s s
  | step {k : Nat} {s m t : MemoryRegisters language profile} :
      P s → rv.Step s m → (∀ n, rv.Step s n → n = m) → SpikeRegView.ForcedRun rv P k m t →
        SpikeRegView.ForcedRun rv P (k + 1) s t

variable {P : MemoryRegisters language profile → Prop}

theorem SpikeRegView.ForcedRun.steps {rv : SpikeRegView lang profile} {k : Nat}
    {a c : MemoryRegisters language profile} (h : rv.ForcedRun P k a c) : Steps rv.Step a c := by
  induction h with
  | refl => exact .nil _
  | step _ hS _ _ ih => exact .cons hS ih

/-- A state with forced steps left is a `P`-state that is not exhausted (it steps). -/
theorem SpikeRegView.ForcedRun.head {rv : SpikeRegView lang profile} {k : Nat}
    {a c : MemoryRegisters language profile} (h : rv.ForcedRun P (k + 1) a c) :
    P a ∧ a.resourceExhausted = false := by
  cases h with
  | step hP hS _ _ =>
    refine ⟨hP, ?_⟩
    cases hx : a.resourceExhausted
    · rfl
    · unfold SpikeRegView.Step at hS; rw [hx] at hS; exact hS.elim

/-- A forced step: the only successor of a state with forced steps left is the next state of the
run, and one fewer forced step is left. -/
theorem SpikeRegView.ForcedRun.next {rv : SpikeRegView lang profile} {k : Nat}
    {a c q : MemoryRegisters language profile} (h : rv.ForcedRun P (k + 1) a c) (hS : rv.Step a q) :
    rv.ForcedRun P k q c := by
  cases h with
  | step _ _ hU hR => rw [hU _ hS]; exact hR

theorem SpikeRegView.ForcedRun.zero {rv : SpikeRegView lang profile}
    {a c : MemoryRegisters language profile} (h : rv.ForcedRun P 0 a c) : a = c := by
  cases h; rfl

theorem SpikeRegView.ForcedRun.trans {rv : SpikeRegView lang profile} {j k : Nat}
    {a b c : MemoryRegisters language profile} (h1 : rv.ForcedRun P j a b) (h2 : rv.ForcedRun P k b c) :
    rv.ForcedRun P (k + j) a c := by
  induction h1 with
  | refl => exact h2
  | step hP hS hU _ ih => exact .step hP hS hU (ih h2)

/-- **The run-level fold of the interior inversion.** Every register-view run from the start of
a forced run is either still on it (a forced run of at most `k` steps is left) or has passed
through its end. -/
theorem SpikeRegView.ForcedRun.of_steps {rv : SpikeRegView lang profile} {k : Nat}
    {a c q : MemoryRegisters language profile} (h : rv.ForcedRun P k a c) (hR : Steps rv.Step a q) :
    (∃ j ≤ k, rv.ForcedRun P j q c) ∨ Steps rv.Step c q := by
  induction hR generalizing k with
  | nil => exact .inl ⟨k, Nat.le_refl _, h⟩
  | cons hS hT ih =>
    cases h with
    | refl => exact .inr (.cons hS hT)
    | step _ _ hU hRest =>
      rw [← hU _ hS] at hRest
      rcases ih hRest with ⟨j, hj, hJ⟩ | hP
      · exact .inl ⟨j, by omega, hJ⟩
      · exact .inr hP


/-- **Progress at a forced run's end, through an unforced state**: a run from the forced run's
start to a state that is not `P` and steps has passed the end, so the end steps (it is that state,
or the run's first step from it). -/
theorem SpikeRegView.ForcedRun.step_of_unforced {rv : SpikeRegView lang profile} {k : Nat}
    {a c b m : MemoryRegisters language profile} (h : rv.ForcedRun P k a c) (hR : Steps rv.Step a b)
    (hb : ¬ P b) (hS : rv.Step b m) : ∃ n, rv.Step c n := by
  rcases h.of_steps hR with ⟨j, -, hJ⟩ | hP
  · cases j with
    | zero => exact ⟨m, hJ.zero ▸ hS⟩
    | succ j => exact (hb hJ.head.1).elim
  · cases hP with
    | nil => exact ⟨m, hS⟩
    | cons hS' _ => exact ⟨_, hS'⟩

/-- **Progress at a forced run's end, through an exhausted state**: a run from the forced run's
start to an exhausted state has passed the end (forced states with steps left are not exhausted),
and it left the end, which is not exhausted, by a step. -/
theorem SpikeRegView.ForcedRun.step_of_exhausted {rv : SpikeRegView lang profile} {k : Nat}
    {a c b : MemoryRegisters language profile} (h : rv.ForcedRun P k a c) (hR : Steps rv.Step a b)
    (hb : b.resourceExhausted = true) (hc : c.resourceExhausted = false) : ∃ n, rv.Step c n := by
  rcases h.of_steps hR with ⟨j, -, hJ⟩ | hP
  · cases j with
    | zero => rw [hJ.zero, hc] at hb; cases hb
    | succ j => rw [hJ.head.2] at hb; cases hb
  · cases hP with
    | nil => rw [hc] at hb; cases hb
    | cons hS' _ => exact ⟨_, hS'⟩

theorem SpikeRegView.ForcedRun.mono {rv : SpikeRegView lang profile} {Q : MemoryRegisters language profile → Prop}
    (hPQ : ∀ s, P s → Q s) {k : Nat} {a c : MemoryRegisters language profile} (h : rv.ForcedRun P k a c) :
    rv.ForcedRun Q k a c := by
  induction h with
  | refl => exact .refl _
  | step hP hS hU _ ih => exact .step (hPQ _ hP) hS hU ih


/-- **A forced run is determined by its start and its length** (each forced state has one
successor). The predicates may differ. -/
theorem SpikeRegView.ForcedRun.det {rv : SpikeRegView lang profile} {Q : MemoryRegisters language profile → Prop}
    {k : Nat} {a b c : MemoryRegisters language profile} (h1 : rv.ForcedRun P k a b) (h2 : rv.ForcedRun Q k a c) :
    b = c := by
  induction h1 generalizing c with
  | refl => exact h2.zero
  | step _ _ hU _ ih =>
    cases h2 with
    | step _ hS2 _ hR2 => rw [hU _ hS2] at hR2; exact ih hR2

/-- **A forced step is silent**: a synthetic load reads and writes registers, and a jump or a branch
reads its operands and transfers, so the successor (normal or exhausted) has the same effects. -/
theorem SpikeSSA.forced_step_effects {ssa : SpikeSSA lang profile} {s n : MemoryRegisters language profile}
    (hF : ssa.Forced s) (hS : ssa.regView.Step s n) : n.effects = s.effects := by
  unfold SpikeRegView.Step at hS
  split at hS
  · exact hS.elim
  split at hS
  · rw [hS.1]
  obtain ⟨body, blk, hB, hBlk, hM⟩ := hS
  unfold SpikeSSA.Forced SpikeRegView.forcedAt at hF
  rw [hB] at hF
  cases hOp : body[s.instruction]? with
  | some op =>
    simp only [hOp] at hF hM
    cases op with
    | located o i => simp at hF
    | synthetic site syn =>
      cases syn with
      | transfer d a => simp at hF
      | load mode dst src =>
        obtain ⟨v, a, st, hR, hP, rfl⟩ := hM
        exact (ParamOutcome.effects hP).trans (readValue_frame_effects_inst hR).2.1
  | none =>
    simp only [hOp, hBlk] at hF hM
    obtain ⟨-, hC⟩ := hM
    cases hE : blk.ending with
    | jump e => rw [hE] at hC; exact Transfer.effects hC
    | branch t y no =>
      rw [hE] at hC
      obtain ⟨v, a, f, hR, -, hT⟩ := hC
      exact (Transfer.effects hT).trans (readValue_frame_effects_inst hR).2.1
    | _ => rw [hE] at hF; simp at hF

/-- **A forced run is silent** (`SpikeSSA.forced_step_effects` at each step): its end has the
effects of its start, so a state inside a forced prefix or suffix has the trace of the checkpoint it
is forced from or to. -/
theorem SpikeRegView.ForcedRun.effects {ssa : SpikeSSA lang profile} {k : Nat}
    {a c : MemoryRegisters language profile} (h : ssa.regView.ForcedRun ssa.Forced k a c) :
    c.effects = a.effects := by
  induction h with
  | refl => rfl
  | step hP hS _ _ ih => exact ih.trans (ssa.forced_step_effects hP hS)

/-! ## Counting materialized reads -/

/-- `1` for a read of a materialized place (one synthetic load), `0` otherwise. -/
def _root_.Concrete.Interfaces.MemoryRead.matCount {Ty : Type} {Literal : Ty → Type} {ty : Ty} : MemoryRead Ty Literal ty → Nat
  | .copy p | .move p =>
    match p.storage with
    | .materialized => 1
    | .virtual => 0
  | .literal _ => 0

/-- The number of materialized reads in an operand list. -/
def readsMatCount {Ty : Type} {Literal : Ty → Type} : List (Sigma (MemoryRead Ty Literal)) → Nat
  | [] => 0
  | r :: rest => r.2.matCount + readsMatCount rest

theorem readsMatCount_append {Ty : Type} {Literal : Ty → Type} (l₁ l₂ : List (Sigma (MemoryRead Ty Literal))) :
    readsMatCount (l₁ ++ l₂) = readsMatCount l₁ + readsMatCount l₂ := by
  induction l₁ with
  | nil => simp [readsMatCount]
  | cons r rest ih => simp only [List.cons_append, readsMatCount, ih]; omega

/-- **A renamed read emits one synthetic load per materialized read.** -/
theorem ReadRenames.loadCount {site : CFGSite} {rho rho' : Rho language.operands.Ty lang.literal}
    {ty : language.operands.Ty} {m : MemoryRead language.operands.Ty lang.literal ty}
    {ls : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sr : SSARead language.operands.Ty lang.literal ty}
    (h : ReadRenames site rho m ls sr rho') : ls.length = m.matCount := by
  cases h with
  | literal => rfl
  | virtualCopy => rfl
  | virtualMove => rfl
  | materializedLoad mode => cases mode <;> rfl

theorem ArgsRename.loadCount {siteOf : Nat → CFGSite} :
    ∀ {opIdx : Nat} {rho rho' : Rho language.operands.Ty lang.literal} {tys : List language.operands.Ty}
      {ms : Args (MemoryRead language.operands.Ty lang.literal) tys}
      {ls : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {ss : Args (SSARead language.operands.Ty lang.literal) tys},
      ArgsRename siteOf opIdx rho ms ls ss rho' → ls.length = readsMatCount ms.memoryReads
  | _, _, _, _, _, _, _, .nil => rfl
  | _, _, _, _, _, _, _, .cons hr rest => by
    rw [List.length_append, hr.loadCount, ArgsRename.loadCount rest]; rfl

theorem OperandsRename.loadCount {siteOf : Nat → CFGSite} :
    ∀ {opIdx : Nat} {rho rho' : Rho language.operands.Ty lang.literal}
      {ms : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {ls : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {ss : List (Sigma (SSARead language.operands.Ty lang.literal))},
      OperandsRename siteOf opIdx rho ms ls ss rho' → ls.length = readsMatCount ms
  | _, _, _, _, _, _, .nil => rfl
  | _, _, _, _, _, _, .cons hr rest => by
    rw [List.length_append, hr.loadCount, OperandsRename.loadCount rest]; rfl

/-! ## The plan -/

/-- **The class of a lift**: the source stutters alone, or every target step is matched. -/
inductive LiftClass where
  | stutter
  | matched
  deriving DecidableEq, Repr

/-- **The plan of a lift**: its class, the forced target steps before (`pre`) and after (`post`). -/
structure LiftPlan where
  cls : LiftClass
  pre : Nat
  post : Nat
  deriving DecidableEq, Repr

/-- The class of a destination or lifetime root by its storage: a virtual root is renamed (the
source stutters), a materialized one is kept (matched). -/
def LiftClass.ofStorage : StorageClass → LiftClass
  | .virtual => .stutter
  | .materialized => .matched

/-- **The plan of an instruction.** `pre` counts its operands' materialized reads. Bind and assign
take their class from the destination's storage tag (`PromotionPlacesWF` ties the tag to the root's
class), begin and end from the root's class (`mem.classAt`, as `InstRenames` does); op and call are
matched. The spike renames no `destructure` or `addWithOverflow`, so they have no plan. -/
def _root_.Concrete.Interfaces.Memory.instPlan (mem : Memory lang profile) (fn : FnId) : MemoryInst lang → Option LiftPlan
  | .bind dst src | .assign dst src => some ⟨.ofStorage dst.storage, src.matCount, 0⟩
  | .op _ _ args _ _ => some ⟨.matched, readsMatCount args.memoryReads, 0⟩
  | .call _ _ args _ => some ⟨.matched, readsMatCount args, 0⟩
  | .beginLifetime x | .endLifetime x => (mem.classAt fn x).map fun c => ⟨.ofStorage c, 0, 0⟩
  | .addWithOverflow .. | .destructure .. => none

/-- **The plan of a block end.** A jump runs the entry jump into `S`, the edge's loads and the
capture jump into `C` before `C`'s transfer, then `C`'s register jump; a branch does the same on the
arm its test selects in the source state. A return is matched with no forced steps. A trap or an
invalid end does not step. -/
def _root_.Concrete.Interfaces.Memory.termPlan (mem : Memory lang profile) (q : MemoryRegisters language profile) :
    MemoryTerm lang → Option LiftPlan
  | .jump e => some ⟨.matched, readsMatCount e.arguments + 2, 1⟩
  | .branch test yes no =>
    match mem.readValue q test with
    | some (v, _) => (language.operands.test v).map fun flag =>
        ⟨.matched, readsMatCount (if flag then yes else no).arguments + 2, 1⟩
    | none => none
  | .ret _ => some ⟨.matched, 0, 0⟩
  | .trap .. | .invalid => none

/-- **The plan of the step at a source state** (source-only and computable). -/
def _root_.Concrete.Interfaces.Memory.liftPlan (mem : Memory lang profile) (q : MemoryRegisters language profile) : Option LiftPlan :=
  match mem.blockAt q with
  | none => none
  | some blk =>
    match blk.body[q.instruction]? with
    | some op => mem.instPlan q.frame op.instruction
    | none => mem.termPlan q blk.ending

theorem _root_.Concrete.Interfaces.Memory.liftPlan_inst {mem : Memory lang profile} {q : MemoryRegisters language profile}
    {blk : MemoryBlock lang} (hBlk : mem.blockAt q = some blk) {o : LocatedOp (MemoryInst lang)}
    (hOp : blk.body[q.instruction]? = some o) : mem.liftPlan q = mem.instPlan q.frame o.instruction := by
  unfold Memory.liftPlan; rw [hBlk]; simp only [hOp]

theorem _root_.Concrete.Interfaces.Memory.liftPlan_term {mem : Memory lang profile} {q : MemoryRegisters language profile}
    {blk : MemoryBlock lang} (hBlk : mem.blockAt q = some blk) (hPC : q.instruction = blk.body.length) :
    mem.liftPlan q = mem.termPlan q blk.ending := by
  unfold Memory.liftPlan; rw [hBlk, hPC]; simp only [List.getElem?_eq_none (Nat.le_refl _)]

/-- **The forced steps before the step at a source state**: the plan's `pre`, and `0` where the
source has no plan (a trap or an invalid end, which do not step). The suffix index of `Left` reads
it, so a landing on a planless block end still has a rank. -/
def _root_.Concrete.Interfaces.Memory.liftPre (mem : Memory lang profile) (q : MemoryRegisters language profile) : Nat :=
  ((mem.liftPlan q).map (·.pre)).getD 0

theorem _root_.Concrete.Interfaces.Memory.liftPre_of_plan {mem : Memory lang profile}
    {q : MemoryRegisters language profile} {plan : LiftPlan} (h : mem.liftPlan q = some plan) :
    mem.liftPre q = plan.pre := by
  simp [Memory.liftPre, h]

/-! ## The lift result -/

section Lift

variable {mem : Memory lang profile} {ssa : SpikeSSA lang profile}

/-- **The related outcome of a matched step** from the source's `n` and the target's `qT`: both
exhausted, or the target is not exhausted and runs `post` forced steps to `qR`, related to `n` by
`ProgRel` under some map and some ghost stack. -/
inductive Landed (P : ProgramRenaming mem ssa) (post : Nat) (n qT : MemoryRegisters language profile) : Prop where
  | exhausted (h : ExhaustedRel n qT)
  | rel {qR : MemoryRegisters language profile} {rho' : Rho language.operands.Ty lang.literal}
      {stk' : List (SavedFrame lang)} (hN : qT.resourceExhausted = false)
      (run : ssa.regView.ForcedRun ssa.Forced post qT qR) (hR : ProgRel mem ssa P rho' [] [] stk' n qR)

/-- **The one program-level lift shape.** From a source state `q` related to `q'` under the ghost
stack `stk`, the target first runs `pre` forced steps to `q'L`. Then either the source stutters
(`stutter`: one step at the empty choice to `n`, decreasing `remainingInstructions`, related to
`q'L` under the same stack), or the target's next event at `q'L`, a step or a result, is matched
(`matched`, rd42 observing ruling): the hosted results agree there (`res`), and every target step
from `q'L` at a choice `ch` is matched by one source step at `ch` that lands (`sim`), and where
the source steps the target steps from `q'L` (`prog`, forward progress, the mirror of `sim`; rd45
progress ruling). Where the source observes, `sim` and `prog` are vacuous: the target has a result
at `q'L` by `res`, so it does not step there (`SpikeRegView.noStepWith_of_result`), and the source
does not step (`memHostedResult_none_of_step`); `LiftStep.observe` derives both, they are never
assumed.
A stutter has no forced suffix: its index pins `post = 0` (every stuttering plan, a virtual
bind/assign/begin/end, has `post = 0`), so a rank read off the plan never depends on a field the
constructor ignores. -/
inductive LiftStep (P : ProgramRenaming mem ssa) (stk : List (SavedFrame lang))
    (q q' : MemoryRegisters language profile) : LiftPlan → Prop where
  | stutter {pre : Nat} {q'L n : MemoryRegisters language profile}
      {rho' : Rho language.operands.Ty lang.literal}
      (run : ssa.regView.ForcedRun ssa.Forced pre q' q'L) (hM : mem.StepWith ⟨[], none⟩ q n)
      (dec : remainingInstructions mem n < remainingInstructions mem q)
      (hR : ProgRel mem ssa P rho' [] [] stk n q'L) : LiftStep P stk q q' ⟨.stutter, pre, 0⟩
  | matched {pre post : Nat} {q'L : MemoryRegisters language profile}
      (run : ssa.regView.ForcedRun ssa.Forced pre q' q'L)
      (res : ssa.regView.hostedResult q'L = memHostedResult mem q)
      (sim : ∀ ch qT, ssa.regView.StepWith ch q'L qT → ∃ n, mem.StepWith ch q n ∧ Landed P post n qT)
      (prog : ∀ n, mem.Step q n → ∃ qT, ssa.regView.Step q'L qT) :
      LiftStep P stk q q' ⟨.matched, pre, post⟩

/-- **A register-view state with a hosted result takes no step**, at any choice
(`SpikeRegView.hostedResult_none_of_step`). -/
theorem SpikeRegView.noStepWith_of_result {rv : SpikeRegView lang profile}
    {s t : MemoryRegisters language profile} {ch : StepChoice language} (h : rv.hostedResult s ≠ none) :
    ¬ rv.StepWith ch s t :=
  fun hW => h (SpikeRegView.hostedResult_none_of_step (SpikeRegView.step_iff_stepWith.mpr ⟨ch, hW⟩))

/-- **An observing source lifts as a matched step** (rd42 observing ruling). Given the target's
forced run to `q'L` and agreeing hosted results there, at a source state with a hosted result the
target has one too, so it takes no step at `q'L` and `sim` holds vacuously. Any suffix length. -/
theorem LiftStep.observe {P : ProgramRenaming mem ssa} {stk : List (SavedFrame lang)}
    {q q' q'L : MemoryRegisters language profile} {pre post : Nat}
    (run : ssa.regView.ForcedRun ssa.Forced pre q' q'L)
    (res : ssa.regView.hostedResult q'L = memHostedResult mem q) (hObs : memHostedResult mem q ≠ none) :
    LiftStep P stk q q' ⟨.matched, pre, post⟩ :=
  .matched run res (fun _ _ hT => (SpikeRegView.noStepWith_of_result (res ▸ hObs) hT).elim)
    fun _ hS => (hObs (memHostedResult_none_of_step hS)).elim

theorem LiftStep.stutter_inv {P : ProgramRenaming mem ssa} {stk : List (SavedFrame lang)}
    {q q' : MemoryRegisters language profile} {pre post : Nat}
    (h : LiftStep P stk q q' ⟨.stutter, pre, post⟩) :
    post = 0 ∧ ∃ (q'L n : MemoryRegisters language profile) (rho' : Rho language.operands.Ty lang.literal),
      ssa.regView.ForcedRun ssa.Forced pre q' q'L ∧ mem.StepWith ⟨[], none⟩ q n ∧
      remainingInstructions mem n < remainingInstructions mem q ∧ ProgRel mem ssa P rho' [] [] stk n q'L := by
  cases h with
  | stutter run hM dec hR => exact ⟨rfl, _, _, _, run, hM, dec, hR⟩

theorem LiftStep.matched_inv {P : ProgramRenaming mem ssa} {stk : List (SavedFrame lang)}
    {q q' : MemoryRegisters language profile} {pre post : Nat}
    (h : LiftStep P stk q q' ⟨.matched, pre, post⟩) :
    ∃ q'L : MemoryRegisters language profile, ssa.regView.ForcedRun ssa.Forced pre q' q'L ∧
      ssa.regView.hostedResult q'L = memHostedResult mem q ∧
      (∀ ch qT, ssa.regView.StepWith ch q'L qT → ∃ n, mem.StepWith ch q n ∧ Landed P post n qT) ∧
      (∀ n, mem.Step q n → ∃ qT, ssa.regView.Step q'L qT) := by
  cases h with
  | matched run res sim prog => exact ⟨_, run, res, sim, prog⟩

/-- **Every lift starts with the target's forced run of the plan's `pre` steps** (either class). -/
theorem LiftStep.run {P : ProgramRenaming mem ssa} {stk : List (SavedFrame lang)}
    {q q' : MemoryRegisters language profile} {plan : LiftPlan} (h : LiftStep P stk q q' plan) :
    ∃ L, ssa.regView.ForcedRun ssa.Forced plan.pre q' L := by
  cases h with
  | stutter run => exact ⟨_, run⟩
  | matched run => exact ⟨_, run⟩

/-- **A matched lift at a known target step lands at the source's own successor.** Given the
target's forced run to the matched point (`hRun`, any predicate: `ForcedRun.det`), a normal target
step from there at a choice `ch` followed by its forced suffix (`hRun'`), and any source step at
`ch` (`hM`), the source successor is the one the lift matched (per-choice determinism,
`Memory.StepWith.det`), and it is related by `ProgRel` to the end of the suffix. This is how a
concrete run threads the lifts: the target fixes the choice, the source is pinned by it. -/
theorem LiftStep.matched_land {P : ProgramRenaming mem ssa} {stk : List (SavedFrame lang)}
    {q q' q'L qT qR n : MemoryRegisters language profile} {pre post : Nat}
    {Q Q' : MemoryRegisters language profile → Prop}
    (h : LiftStep P stk q q' ⟨.matched, pre, post⟩) (wf : mem.LayoutsWF) (hMS : mem.MatSized q)
    (hRun : ssa.regView.ForcedRun Q pre q' q'L) {ch : StepChoice language}
    (hT : ssa.regView.StepWith ch q'L qT) (hNX : qT.resourceExhausted = false)
    (hRun' : ssa.regView.ForcedRun Q' post qT qR) (hM : mem.StepWith ch q n) :
    ∃ (rho' : Rho language.operands.Ty lang.literal) (stk' : List (SavedFrame lang)),
      ProgRel mem ssa P rho' [] [] stk' n qR := by
  obtain ⟨q'L', run, -, sim, -⟩ := h.matched_inv
  cases run.det hRun
  obtain ⟨n', hM', hL⟩ := sim ch qT hT
  cases Memory.StepWith.det wf hMS hM' hM
  cases hL with
  | exhausted hE => rw [hE.exhausted'] at hNX; cases hNX
  | rel _ run2 hR => cases run2.det hRun'; exact ⟨_, _, hR⟩

/-- **A stuttering lift at a known target run lands at the source's own successor.** The source
step at the empty choice is pinned by per-choice determinism, and the target stays at the end of
its forced run. -/
theorem LiftStep.stutter_land {P : ProgramRenaming mem ssa} {stk : List (SavedFrame lang)}
    {q q' q'L n : MemoryRegisters language profile} {pre post : Nat}
    {Q : MemoryRegisters language profile → Prop}
    (h : LiftStep P stk q q' ⟨.stutter, pre, post⟩) (wf : mem.LayoutsWF) (hMS : mem.MatSized q)
    (hRun : ssa.regView.ForcedRun Q pre q' q'L) (hM : mem.StepWith ⟨[], none⟩ q n) :
    ∃ rho' : Rho language.operands.Ty lang.literal, ProgRel mem ssa P rho' [] [] stk n q'L := by
  obtain ⟨-, q'L', n', rho', run, hM', -, hR⟩ := h.stutter_inv
  cases run.det hRun
  cases Memory.StepWith.det wf hMS hM' hM
  exact ⟨rho', hR⟩

/-! ## The explicit related state (B) -/

/-- **A hand-rolled least witness** (classical, no `Nat.find`): a satisfiable predicate on `Nat` has
a least witness. -/
theorem exists_least {Q : Nat → Prop} (h : ∃ m, Q m) : ∃ m, Q m ∧ ∀ k, Q k → m ≤ k := by
  obtain ⟨m, hm⟩ := h
  induction m using Nat.strongRecOn with
  | ind m ih =>
    by_cases hl : ∃ k, k < m ∧ Q k
    · obtain ⟨k, hk, hQ⟩ := hl
      exact ih k hk hQ
    · exact ⟨m, hm, fun k hk => Nat.le_of_not_lt fun hlt => hl ⟨k, hlt, hk⟩⟩

/-- **The target is `m` forced steps from where the source moves next** (rd39 rank ruling). Either
inside a lift's forced prefix (`inPrefix`): the lift (`LiftStep`, built while `q0` was the current
target state, under the same ghost stack as `h`) runs `plan.pre` forced steps from `q0` to `L`, and
the target has `m` forced steps left to the same `L`; or before a matched lift's forced suffix
(`suffix`): `k + 1` forced steps to a state `qR` related to `p`, then `p`'s `liftPre` (its plan's
`pre`, or `0` at a planless trap or invalid end, where the target does not step:
`ProgRel.noPlan_noStep`, rd41 ruling Q1).
The index is the number of forced steps REMAINING (no position from the start, no subtraction);
the rank is its least value (`simRank`). -/
inductive Left (P : ProgramRenaming mem ssa) (p q : MemoryRegisters language profile) : Nat → Prop where
  | inPrefix {rho : Rho language.operands.Ty lang.literal} {stk : List (SavedFrame lang)}
      {q0 L : MemoryRegisters language profile} {plan : LiftPlan} {m : Nat}
      (h : ProgRel mem ssa P rho [] [] stk p q0) (hPlan : mem.liftPlan p = some plan)
      (lift : LiftStep P stk p q0 plan) (toLift : ssa.regView.ForcedRun ssa.Forced plan.pre q0 L)
      (left : ssa.regView.ForcedRun ssa.Forced m q L) : Left P p q m
  | suffix {rho : Rho language.operands.Ty lang.literal} {stk : List (SavedFrame lang)}
      {qR : MemoryRegisters language profile} {k : Nat}
      (run : ssa.regView.ForcedRun ssa.Forced (k + 1) q qR) (h : ProgRel mem ssa P rho [] [] stk p qR) :
      Left P p q (k + 1 + mem.liftPre p)

/-- **Where the two runs stand relative to each other.** At a checkpoint (`rel`: `ProgRel` under some
map and ghost stack, with no index, since a trap or an invalid end has no plan); both exhausted; or
pending (`Left`: the target has forced steps to run before the source moves). -/
inductive SimPos (P : ProgramRenaming mem ssa) (p q : MemoryRegisters language profile) : Prop where
  | rel {rho : Rho language.operands.Ty lang.literal} {stk : List (SavedFrame lang)}
      (h : ProgRel mem ssa P rho [] [] stk p q)
  | exhausted (h : ExhaustedRel p q)
  | pending {m : Nat} (h : Left P p q m)

open Classical in
/-- **The rank of the program-level simulation**: the least index at which the target is pending
(`Left`), and `0` when it is not pending. -/
noncomputable def simRank (P : ProgramRenaming mem ssa) (p q : MemoryRegisters language profile) : Nat :=
  if h : ∃ m, Left P p q m then Classical.choose (exists_least h) else 0

theorem simRank_spec {P : ProgramRenaming mem ssa} {p q : MemoryRegisters language profile}
    (h : ∃ m, Left P p q m) : Left P p q (simRank P p q) ∧ ∀ k, Left P p q k → simRank P p q ≤ k := by
  unfold simRank
  rw [dite_eq_left_of_eq_true (eq_true h)]
  exact Classical.choose_spec (exists_least h)

theorem simRank_le {P : ProgramRenaming mem ssa} {p q : MemoryRegisters language profile} {m : Nat}
    (h : Left P p q m) : simRank P p q ≤ m :=
  (simRank_spec ⟨m, h⟩).2 m h

/-- A checkpoint pair has equal effects. -/
theorem ProgRel.effectsEq {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {p q : MemoryRegisters language profile}
    (h : ProgRel mem ssa P rho [] [] stk p q) : q.effects = p.effects :=
  (R.to_checkpoint h.1.1).effectsEq

/-- **A pending target has the source's effects**: it is forced (silently,
`SpikeRegView.ForcedRun.effects`) from or to a state related to the source. -/
theorem Left.effectsEq {P : ProgramRenaming mem ssa} {p q : MemoryRegisters language profile} {m : Nat}
    (h : Left P p q m) : q.effects = p.effects := by
  cases h with
  | inPrefix h _ _ toLift left => exact left.effects.symm.trans (toLift.effects.trans h.effectsEq)
  | suffix run h => exact run.effects.symm.trans h.effectsEq

/-- **The two runs have the same effects at every position.** -/
theorem SimPos.effectsEq {P : ProgramRenaming mem ssa} {p q : MemoryRegisters language profile}
    (h : SimPos P p q) : q.effects = p.effects := by
  cases h with
  | rel h => exact h.effectsEq
  | exhausted h => exact h.effectsEq
  | pending h => exact h.effectsEq

/-- **The explicit related state of the program-level simulation (B)**: the position (`SimPos`),
each side's physical-step invariant (`StateWF`) and heap layer (`StateCore ∧ ResidentHandles`),
and the source's certificate bound (`CertBound`). Every component has its own step lemma
(`Memory.StateWF.step`, `SpikeRegView.reachable`, `ResidentHandles.reachableStep`,
`CertBound.step`); only the position moves with the lifts. -/
structure SimState (P : ProgramRenaming mem ssa) (q q' : MemoryRegisters language profile) : Prop where
  pos : SimPos P q q'
  wf : mem.StateWF q
  core : Memory.StateCore q
  res : ResidentHandles mem q
  wf' : ssa.regView.metaView.StateWF q'
  core' : Memory.StateCore q'
  res' : ResidentHandles ssa.regView.metaView q'
  cert : CertBound mem q

/-! ## The landing lemmas (the ruling's branch condition) -/

/-- **Return landing (ruling (b)).** At a state whose caller list is non-empty, `ProgRel` forces the
ghost stack to be non-empty (`CallersRel` is positional). -/
theorem ProgRel.ret_stack {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q')
    {c : MemoryContinuation language.operands.Ty language.operands.Val}
    {cs : List (MemoryContinuation language.operands.Ty language.operands.Val)} (hC : q.callers = c :: cs) :
    ∃ s stk', stk = s :: stk' := by
  have h := hPR.2
  rw [hC] at h
  generalize q'.callers = cs' at h
  cases h with
  | cons _ _ => exact ⟨_, _, rfl⟩

/-- **Top-level landing.** At a state with no callers, `ProgRel` forces the ghost stack to be empty
(`CallersRel` is positional): the counterpart of `ProgRel.ret_stack` once the last frame returned. -/
theorem ProgRel.stack_nil {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') (hC : q.callers = []) : stk = [] :=
  List.eq_nil_of_length_eq_zero ((CallersRel.length hPR.2).2.trans (by rw [hC]; rfl))

/-- **Call landing (ruling (a)).** A normal source call step at `q` pushes the call site: whatever
ghost stack `stk'` relates its successor `n`, `stk'` is the pushed record `s` (at the call's block
and index) on some stack, and the callee has a graph. -/
theorem ProgRel.call_stack {P : ProgramRenaming mem ssa} {q n qR : MemoryRegisters language profile}
    {mBlk : MemoryBlock lang} (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {callee : FnId}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    {ch : StepChoice language} (hM : mem.StepWith ch q n) (hNX : n.resourceExhausted = false)
    {rho' : Rho language.operands.Ty lang.literal} {stk' : List (SavedFrame lang)}
    (hR : ProgRel mem ssa P rho' [] [] stk' n qR) :
    ∃ (s : SavedFrame lang) (stk'' : List (SavedFrame lang)) (g : MemoryGraph lang),
      stk' = s :: stk'' ∧ s.blk = q.block ∧ s.idx = q.instruction ∧ mem.graphAt callee = some g := by
  obtain ⟨-, -, values, a, g, entry, hReadM, hg, -, -, hPO⟩ :=
    Memory.step_inst hBlk hOp (Memory.step_iff_stepWith.mpr ⟨ch, hM⟩) hNX
  have hCtxA := (readOperands_evStep (mem := mem) hReadM).1
  have hCN : n.callers = ⟨a.advance.toMemoryFrame, mDst⟩ :: q.callers := by
    rw [WriteParams.callers (paramOutcome_false hPO)]
    show _ :: a.callers = _
    rw [readOperands_callers hReadM]
  have h := hR.2
  rw [hCN] at h
  generalize qR.callers = cs' at h
  cases h with
  | @cons s stk'' _ _ _ _ hc _ =>
    have hB := hc.blockEq
    have hI := hc.pcEq
    refine ⟨s, stk'', g, rfl, ?_, ?_, hg⟩
    · rw [← hB]; exact hCtxA.2.1
    · have : a.instruction + 1 = s.idx + 1 := hI
      have h2 : a.instruction = q.instruction := hCtxA.2.2.1
      omega

/-- **Call landing on `Landed`.** A matched source call step lands exhausted, or related under a
ghost stack that is the call site's record on some stack. -/
theorem Landed.call_stack {P : ProgramRenaming mem ssa} {q n qT : MemoryRegisters language profile}
    (hL : Landed P 0 n qT) {mBlk : MemoryBlock lang} (hBlk : blockOf mem q.frame q.block = some mBlk)
    {orig : Origin} {callee : FnId} {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    {ch : StepChoice language} (hM : mem.StepWith ch q n) :
    ExhaustedRel n qT ∨
      ∃ (rho' : Rho language.operands.Ty lang.literal)
        (s : SavedFrame lang) (stk'' : List (SavedFrame lang)) (g : MemoryGraph lang),
        qT.resourceExhausted = false ∧ ProgRel mem ssa P rho' [] [] (s :: stk'') n qT ∧
        s.blk = q.block ∧ s.idx = q.instruction ∧ mem.graphAt callee = some g := by
  cases hL with
  | exhausted h => exact .inl h
  | rel hN run hR =>
    rw [← run.zero] at hR
    have hNX : n.resourceExhausted = false := (R.to_checkpoint hR.1.1).exhaustedEq.symm.trans hN
    obtain ⟨s, stk'', g, rfl, hB, hI, hg⟩ := ProgRel.call_stack hBlk hOp hM hNX hR
    exact .inr ⟨_, s, stk'', g, hN, hR, hB, hI, hg⟩

end Lift

end Concrete.Memory.SSARenamingSpike

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.instPlan.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.liftPlan.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.termPlan.eq_1
