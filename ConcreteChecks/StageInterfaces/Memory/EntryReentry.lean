import Concrete.Memory.ReferenceSSA
import Concrete.Validation.RegisterFormation
import ConcreteChecks.StageInterfaces.Memory.EntryReentrySource
import ConcreteChecks.StageInterfaces.EmptyJump

open Concrete Concrete.Memory Concrete.Interfaces Concrete.Contracts ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA
set_option maxRecDepth 8000
namespace StageInterfaceControls.EntryReentry

private abbrev jumpTo (n : Nat) : EarlySSATerm slice0 := .jump ⟨⟨n⟩,[]⟩
private abbrev ret42 : EarlySSATerm slice0 := .ret (some ⟨u8,.literal ⟨[42]⟩⟩)
private def deadAdd (trap cont : Nat) (ending : EarlySSATerm slice0) : List (EarlySSABlock slice0) :=
  [⟨⟨1⟩,[],[⟨origin,.addWithOverflow .u8 ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩],
    .branch (.value ⟨1⟩) ⟨⟨trap⟩,[]⟩ ⟨⟨cont⟩,[⟨u8,.value ⟨0⟩⟩]⟩,[origin]⟩,
   ⟨⟨trap⟩,[],[],.trap .overflow origin,[]⟩,
   ⟨⟨cont⟩,[⟨u8,⟨2⟩⟩],[],ending,[]⟩]

/-- The explicit graph also fixes the registers, block identities, and the complete prologue body. -/
def output : EarlySSA slice0 profile :=
  let main : List (EarlySSABlock slice0) := [⟨⟨4⟩,[],[],jumpTo 0,[]⟩,
    ⟨⟨0⟩,[],[⟨origin,.call helper none [⟨uT,.literal uLit⟩]⟩],ret42,[]⟩]
  let fn : List (EarlySSABlock slice0) := [
    ⟨⟨5⟩,[⟨uT,⟨3⟩⟩],[⟨origin,.beginLifetime ⟨0⟩⟩,⟨origin,.store p.logical (.value ⟨3⟩)⟩],jumpTo 0,[]⟩,
    ⟨⟨0⟩,[],[],jumpTo 2,[]⟩,⟨⟨2⟩,[],[⟨origin,.store p.logical (.literal uLit)⟩],jumpTo 0,[]⟩]
  candidate src [(base.entry,[],⟨⟨4⟩,(main ++ deadAdd 2 3 ret42).toArray⟩),
    (helper,[(⟨0⟩,uT)],⟨⟨5⟩,(fn ++ deadAdd 3 4 (.ret none)).toArray⟩)]

theorem constructed : buildLegacySSA src = .ok output := by with_unfolding_all rfl

private abbrev view := output.memoryView (language := L)
private def atPC (s : S) (bid pc : Nat) : S := {s with block := ⟨bid⟩, instruction := pc}
private def mainPro := atPC s0 4 0
private def callee := atPC arrived 5 0
private def param (s : S) : S :=
  {s with virtualValues := [(⟨4⟩,seven)], live := s.live ++ [⟨4⟩], initialized := s.initialized ++ [⟨4⟩]}
private def fresh := param callee
private def reserved (sp b) := atPC (param (started sp b)) 5 0
private def stored (sp b) := atPC (param (E sp b)) 5 1
private def bodyState (sp b bid pc) := atPC (param (E sp b)) bid pc
private def fetched (s : S) := (view.blockAt (language := L) s).getD h0

private theorem main_jump : tgt.step output mainPro s0 ∧ ∀ q, tgt.step output mainPro q → q = s0 := by
  apply emptyJump (s := mainPro) (id := ⟨0⟩) (src := fetched mainPro) (dst := fetched s0)
  all_goals first | with_unfolding_all rfl | with_unfolding_all exact fun _ h => nomatch h

private abbrev vr : MemoryPlace EarlyTy uT := ⟨⟨⟨4⟩,[]⟩,.virtual⟩
private def opened : S := {callee with live := [⟨4⟩]}

private theorem call_params : view.WriteParams (language := L) [⟨uT,vr⟩] [seven] callee fresh false := by
  refine .cons (started := opened) (stored := fresh) ?_ ?_ (.nil _)
  · with_unfolding_all exact ⟨by decide,.inl ⟨rfl,rfl⟩⟩
  · with_unfolding_all exact ⟨⟨rfl,fun _ => rfl⟩,(fun h => nomatch h),rfl,rfl,(fun h => nomatch h)⟩

private theorem call_params_only {q ex}
    (h : view.ParamOutcome (language := L) [⟨uT,vr⟩] [seven] callee q ex) : q = fresh ∧ ex = false := by
  cases ex with
  | true => exact (h.2.2 trivial).elim
  | false =>
    cases h with
    | cons began store rest =>
      obtain ⟨_, ⟨_,rfl⟩ | ⟨bad,_⟩⟩ := (began : view.Begins (language := L) callee _ _)
      · cases Option.some.inj ((call_params_write : _).symm.trans store.2.2.1)
        cases rest
        exact ⟨rfl,rfl⟩
      · cases bad
where
  call_params_write : view.writeValue (language := L) opened vr seven = some fresh := by with_unfolding_all rfl

private theorem call_out {q ex} (h : view.StepOutcome (language := L) s0 q ex true) : q = fresh ∧ ex = false := by
  have ins := h.instructionAtWith (block := fetched s0) (op := callOp) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
  obtain ⟨_,values,st,graph,entry,read,gf,bf,_,params⟩ := ins
  cases Option.some.inj ((by with_unfolding_all rfl : _ = some ([seven],s0)).symm.trans read)
  cases Option.some.inj ((by with_unfolding_all rfl : _ = some ((view.graphAt helper).getD hg)).symm.trans gf)
  cases Option.some.inj ((by with_unfolding_all rfl : _ = some (fetched callee)).symm.trans bf)
  with_unfolding_all exact call_params_only params

private theorem call_exact : tgt.step output s0 fresh ∧ ∀ q, tgt.step output s0 q → q = fresh := by
  constructor
  · with_unfolding_all exact ⟨rfl,⟨fetched s0,rfl,rfl,[seven],s0,_,fetched callee,rfl,rfl,rfl,rfl,call_params⟩,[],rfl⟩
  · intro q h
    have raw : view.Step (language := L) s0 q true := h.2.1
    exact (call_out (raw.normal fun _ bad => Bool.noConfusion (call_out bad).2)).1

private theorem begin_one : view.Begins (language := L) fresh ⟨0⟩ (reserved ⟨0⟩ 1) := by
  with_unfolding_all exact ⟨by decide,.inr ⟨rfl,⟨1,1,.nil⟩,rfl,.inr ⟨by decide,⟨0⟩,1,⟨0⟩,_,rfl,rfl⟩⟩⟩

private theorem begin_inv {st} (began : view.Begins (language := L) fresh ⟨0⟩ st) :
    ∃ sp b, st = reserved sp b := by
  obtain ⟨_, hv | ⟨_,lay,hlay,hz | ⟨_,sp,b,blk,bytes,halloc,rfl⟩⟩⟩ := began
  · cases hv.1
  · cases Option.some.inj (hlay.symm.trans (by with_unfolding_all rfl : _ = some ⟨1,1,.nil⟩))
    exact absurd hz.1 (by decide)
  · cases Option.some.inj (hlay.symm.trans (by with_unfolding_all rfl : _ = some ⟨1,1,.nil⟩))
    unfold Mem.Memory.alloc at halloc
    dsimp only at halloc
    split at halloc
    · cases halloc; exact ⟨sp,b,rfl⟩
    · cases halloc

private theorem fresh_progress : tgt.step output fresh (reserved ⟨0⟩ 1).advance := by
  with_unfolding_all exact ⟨rfl,⟨fetched fresh,rfl,_,begin_one,rfl⟩,[],rfl⟩

private theorem fresh_only {q} (step : tgt.step output fresh q) : ∃ sp b, q = (reserved sp b).advance := by
  have raw : view.Step (language := L) fresh q true := step.2.1
  have get {q ex} (out : view.StepOutcome (language := L) fresh q ex true) :=
    out.instructionAtWith (block := fetched fresh) (op := ⟨origin,.beginLifetime ⟨0⟩⟩)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl)
  obtain ⟨st,began,rfl⟩ := get (raw.normal (fun _ bad => (get bad).unavailable ⟨_,begin_one⟩))
  obtain ⟨sp,b,rfl⟩ := begin_inv began
  exact ⟨sp,b,rfl⟩

private def storeFirst (sp b) := (reserved sp b).advance
private def edge (sp b) := bodyState sp b 2 0

private theorem physical_first (sp b) :
    view.Writes (language := L) (storeFirst sp b) p seven (stored sp b) := by
  refine ⟨⟨by with_unfolding_all rfl, fun _ => rfl⟩,
    (fun _ => ⟨⟨1,1,.nil⟩,rfl,⟨nofun,nofun⟩⟩),?_,?_⟩
  · rw [write_slot view sp b (storeFirst sp b) [.uninit] rfl rfl (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)]
    <;> with_unfolding_all rfl
  · with_unfolding_all exact stores_E sp b

private theorem physical_again (sp b) :
    view.Writes (language := L) (edge sp b) p seven (edge sp b) := by
  refine ⟨⟨by with_unfolding_all rfl, fun _ => rfl⟩,
    (fun _ => ⟨⟨1,1,.nil⟩,rfl,⟨nofun,nofun⟩⟩),?_,?_⟩
  · rw [write_slot view sp b (edge sp b) [.init 7 none] rfl rfl (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)]
    <;> with_unfolding_all rfl
  · with_unfolding_all exact stores_E sp b

private def ExactStep (a b : S) : Prop := tgt.step output a b ∧ ∀ q, tgt.step output a q → q = b

private theorem store_exact {s st : S} {r : MemoryRead EarlyTy low.literal uT}
    (pc : (fetched s).body[s.instruction]? = some ⟨origin,.assign p r⟩)
    (block : view.blockAt (language := L) s = some (fetched s))
    (read : view.readValue (language := L) s r = some (seven,s))
    (write : view.Writes (language := L) s p seven st)
    (running : s.resourceExhausted = false) (normal : st.advance.resourceExhausted = false)
    (ready : ∀ o, ¬ tgt.result output s o) (trace : tgt.trace output s = tgt.trace output st.advance) :
    ExactStep s st.advance := by
  have invert {q ex} (out : view.StepOutcome (language := L) s q ex true) : q = st.advance ∧ ex = false := by
    have ins := out.instructionAtWith block pc
    cases ex with
    | true => exact ins.elim
    | false =>
      obtain ⟨v,t,w,hr,hw,rfl⟩ := ins
      cases Option.some.inj (read.symm.trans hr)
      cases Option.some.inj (write.2.2.1.symm.trans hw.2.2.1)
      exact ⟨rfl,rfl⟩
  constructor
  · refine ⟨Option.eq_none_iff_forall_ne_some.mpr ready,?_,[],by rw [List.append_nil]; with_unfolding_all exact trace⟩
    change view.Step (language := L) s st.advance true
    simp only [Interfaces.Memory.Step,running,normal,Bool.false_eq_true,ite_false]
    exact ⟨fetched s,block,by rw [pc]; exact ⟨seven,s,st,read,write,rfl⟩⟩
  · intro q step
    have raw : view.Step (language := L) s q true := step.2.1
    exact (invert (raw.normal fun _ bad => Bool.noConfusion (invert bad).2)).1

private theorem pro_store (sp b) : ExactStep (storeFirst sp b) (bodyState sp b 5 2) := by
  apply store_exact (st := stored sp b) (r := .copy vr) _ _ _ (physical_first sp b)
  all_goals first | with_unfolding_all rfl | with_unfolding_all exact fun _ h => nomatch h

private theorem edge_store (sp b) : ExactStep (edge sp b) (bodyState sp b 2 1) := by
  apply store_exact (st := edge sp b) (r := .literal uLit) _ _ _ (physical_again sp b)
  all_goals first | with_unfolding_all rfl | with_unfolding_all exact fun _ h => nomatch h

private theorem pro_head (sp b) : ExactStep (bodyState sp b 5 2) (bodyState sp b 0 0) := by
  apply emptyJump (s := bodyState sp b 5 2) (id := ⟨0⟩)
    (src := fetched (bodyState sp b 5 2)) (dst := fetched (bodyState sp b 0 0))
  all_goals first | with_unfolding_all rfl | with_unfolding_all exact fun _ h => nomatch h

private theorem head_edge (sp b) : ExactStep (bodyState sp b 0 0) (edge sp b) := by
  apply emptyJump (s := bodyState sp b 0 0) (id := ⟨2⟩)
    (src := fetched (bodyState sp b 0 0)) (dst := fetched (edge sp b))
  all_goals first | with_unfolding_all rfl | with_unfolding_all exact fun _ h => nomatch h

private theorem edge_head (sp b) : ExactStep (bodyState sp b 2 1) (bodyState sp b 0 0) := by
  apply emptyJump (s := bodyState sp b 2 1) (id := ⟨0⟩)
    (src := fetched (bodyState sp b 2 1)) (dst := fetched (bodyState sp b 0 0))
  all_goals first | with_unfolding_all rfl | with_unfolding_all exact fun _ h => nomatch h

private inductive Reach : S → Prop where
  | main : Reach mainPro
  | call : Reach s0
  | first : Reach fresh
  | write (sp b) : Reach (storeFirst sp b)
  | enter (sp b) : Reach (bodyState sp b 5 2)
  | head (sp b) : Reach (bodyState sp b 0 0)
  | assign (sp b) : Reach (edge sp b)
  | back (sp b) : Reach (bodyState sp b 2 1)

private theorem reachable {q : S} (h : tgt.finite output q) : Reach q := by
  obtain ⟨start,init,path⟩ := h
  have initial : start = mainPro := by with_unfolding_all exact init
  have closed {u v : S} (ru : Reach u) (step : tgt.step output u v) : Reach v := by
    cases ru with
    | main => exact (main_jump.2 _ step) ▸ Reach.call
    | call => exact (call_exact.2 _ step) ▸ Reach.first
    | first => obtain ⟨sp,b,rfl⟩ := fresh_only step; exact .write sp b
    | write sp b => exact ((pro_store sp b).2 _ step) ▸ Reach.enter sp b
    | enter sp b => exact ((pro_head sp b).2 _ step) ▸ Reach.head sp b
    | head sp b => exact ((head_edge sp b).2 _ step) ▸ Reach.assign sp b
    | assign sp b => exact ((edge_store sp b).2 _ step) ▸ Reach.back sp b
    | back sp b => exact ((edge_head sp b).2 _ step) ▸ Reach.head sp b
  have grow {u v : S} (path : Steps (tgt.step output) u v) (ru : Reach u) : Reach v := by
    induction path with
    | nil => exact ru
    | cons step _ ih => exact ih (closed ru step)
  exact grow path (initial ▸ Reach.main)

theorem target_safe : ProgramSafe tgt output := by
  rintro q ⟨path,stuck,_⟩
  cases reachable path with
  | main => exact stuck _ main_jump.1
  | call => exact stuck _ call_exact.1
  | first => exact stuck _ fresh_progress
  | write sp b => exact stuck _ (pro_store sp b).1
  | enter sp b => exact stuck _ (pro_head sp b).1
  | head sp b => exact stuck _ (head_edge sp b).1
  | assign sp b => exact stuck _ (edge_store sp b).1
  | back sp b => exact stuck _ (edge_head sp b).1

private def sourceRun : Nat → S
  | 0 => s0
  | _ + 1 => E ⟨0⟩ 1

theorem source_diverges : sem.diverges src sourceRun :=
  ⟨initial_is, fun i => by cases i with | zero => exact call_step | succ n => exact loop_step _ _⟩

private def lapState : Nat → S
  | 0 => bodyState ⟨0⟩ 1 0 0
  | 1 => edge ⟨0⟩ 1
  | _ => bodyState ⟨0⟩ 1 2 1

private def lap (n : Nat) := lapState (n % 3)

private theorem lap_step (n : Nat) : tgt.step output (lap n) (lap (n+1)) := by
  have bound := Nat.mod_lt n (by decide : 0 < 3)
  have parts : n % 3 = 0 ∨ n % 3 = 1 ∨ n % 3 = 2 := by omega
  change tgt.step output (lapState (n % 3)) (lapState ((n+1) % 3))
  rw [Nat.add_mod n 1 3]
  rcases parts with h | h | h
  · rw [h]; exact (head_edge ⟨0⟩ 1).1
  · rw [h]; exact (edge_store ⟨0⟩ 1).1
  · rw [h]; exact (edge_head ⟨0⟩ 1).1

/-- After five steps the reference output repeats a silent three-step loop. -/
theorem target_diverges : ∃ run, tgt.diverges output run := by
  let run : Nat → S
    | 0 => mainPro
    | 1 => s0
    | 2 => fresh
    | 3 => storeFirst ⟨0⟩ 1
    | 4 => bodyState ⟨0⟩ 1 5 2
    | n+5 => lap n
  refine ⟨run,by with_unfolding_all rfl,?_⟩
  intro i
  match i with
  | 0 => exact main_jump.1
  | 1 => exact call_exact.1
  | 2 => exact fresh_progress
  | 3 => exact (pro_store _ _).1
  | 4 => exact (pro_head _ _).1
  | n+5 => exact lap_step n

private theorem run_reached {run} (h : tgt.diverges output run) (i : Nat) : tgt.finite output (run i) := by
  refine ⟨run 0,h.1,?_⟩
  have snoc {a b c : S} (h : Steps (tgt.step output) a b) (step : tgt.step output b c) :
      Steps (tgt.step output) a c := by
    induction h with
    | nil => exact .cons step (.nil _)
    | cons first _ ih => exact .cons first (ih step)
  induction i with
  | zero => exact .nil _
  | succ i ih => exact snoc ih (h.2 i)

theorem reference_refines : BehaviorRefinement sem tgt sem.result tgt.result src output := by
  intro _
  refine ⟨?_,?_,target_safe⟩
  · intro q o path hr
    cases reachable path <;> revert hr <;> with_unfolding_all exact fun h => nomatch h
  · intro run infinite
    refine ⟨sourceRun,source_diverges,?_⟩
    have emptySource (i : Nat) : sem.trace src (sourceRun i) = [] := by cases i <;> with_unfolding_all rfl
    have silent {q : S} (reach : Reach q) : tgt.trace output q = [] := by
      cases reach <;> with_unfolding_all rfl
    have emptyTarget (i : Nat) := silent (reachable (run_reached infinite i))
    simp only [emptySource,emptyTarget]
    exact fun _ => Iff.rfl

private def registerOutput : Interfaces.SSA low profile :=
  let jump n : ReferenceSSA.Register.EarlySSATerm slice0 := .jump ⟨⟨n⟩, []⟩
  let result : ReferenceSSA.Register.EarlySSATerm slice0 := .ret (some ⟨u8, .literal ⟨[42]⟩⟩)
  let dead (trap cont : Nat) ending : List (SSABlock low) :=
    [⟨⟨1⟩, [], [.located origin (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩)
        (.literal ⟨[1]⟩) (.literal ⟨[2]⟩))],
      .branch (.value ⟨1⟩) ⟨⟨trap⟩, []⟩ ⟨⟨cont⟩, [⟨u8, .value ⟨0⟩⟩]⟩, [origin]⟩,
      ⟨⟨trap⟩, [], [], .trap .overflow origin, []⟩,
      ⟨⟨cont⟩, [⟨u8, ⟨2⟩⟩], [], ending, []⟩]
  let main : List (SSABlock low) := [⟨⟨4⟩, [], [], jump 0, []⟩,
    ⟨⟨0⟩, [], [.located origin (.call helper none [⟨uT, .literal uLit⟩] [])], result, []⟩]
  let callee : List (SSABlock low) := [
    ⟨⟨5⟩, [⟨uT, ⟨3⟩⟩], [.synthetic (.entryPrologue helper)
      (.transfer [⟨uT, p.logical⟩] [⟨uT, .value ⟨3⟩⟩])], jump 0, []⟩,
    ⟨⟨0⟩, [], [], jump 2, []⟩,
    ⟨⟨2⟩, [], [.synthetic (.jumpEdge helper ⟨0⟩ ⟨0⟩)
      (.transfer [⟨uT, p.logical⟩] [⟨uT, .literal uLit⟩])], jump 0, []⟩]
  ReferenceSSA.Register.candidate src [(base.entry, [], ⟨⟨4⟩, (main ++ dead 2 3 result).toArray⟩),
    (helper, [(⟨0⟩, uT)], ⟨⟨5⟩, (callee ++ dead 3 4 (.ret none)).toArray⟩)]

/-- The real producer uses a distinct call entry and sends the source backedge to the
body head. Both the prologue and the backedge transfer parameters as a group. -/
theorem register_entry_reentry :
    ReferenceSSA.buildSSA src = .ok registerOutput ∧ registerOutput.WF (language := L) := by
  exact ⟨by with_unfolding_all rfl, (Concrete.SSA.checkHandoff_iff _).mp (by decide +kernel)⟩

private def withCallCheck (check : OperationCheck) : EarlyMem slice0 profile :=
  { src with functions := List.map (fun (fn, locals, graph) =>
      let blocks := graph.blocks.map fun block =>
        let body := block.body.map fun op =>
          match op.instruction with
          | .call callee dst args _ => {op with instruction := .call callee dst args [check]}
          | _ => op
        {block with body}
      (fn, locals, {graph with blocks})) src.functions }


/-- The input passes Memory formation, and the producer refuses its residual call check. -/
theorem register_residual_call_refused :
    (withCallCheck residual).HandoffWF (language := L) ∧
    ReferenceSSA.buildSSA (withCallCheck residual) = .error residualCheckRefusal := by
  letI := L.typeDecidableEq
  exact ⟨(Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel),
    by with_unfolding_all rfl⟩

private def discharged : OperationCheck := { residual with disposition := .discharged }

theorem register_discharged_call_retained :
    ∃ ssa, ReferenceSSA.buildSSA (withCallCheck discharged) = .ok ssa ∧
      (ssa.functions.flatMap (fun (_, _, graph) => graph.blocks.toList.flatMap Block.body)).any
        (fun op => match op with
          | .located _ (.call _ _ _ checks) => decide (checks = [discharged])
          | _ => false) = true := by
  with_unfolding_all exact ⟨_, rfl, rfl⟩

private def withDeadOperation (op : MemoryInst low) : EarlyMem slice0 profile :=
  let dead := { m1 with body := [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, op⟩] }
  { src with functions := [(base.entry, [(⟨0⟩, u8)], ⟨⟨0⟩, #[m0, dead]⟩),
      (helper, [(⟨0⟩, uT), (⟨1⟩, u8)], hg)] }

private def deadArithmetic (opcode : ArithOp) (checks : List OperationCheck) : MemoryInst low :=
  .op (opcode := .arithmetic (.plain opcode)) (types := [u8, u8])
    (⟨⟨⟨0⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy u8) ()
    (.cons (.literal ⟨[2]⟩) (.cons (.literal ⟨[1]⟩) .nil)) checks []

theorem register_nonzero_discriminator_refused :
    ReferenceSSA.buildSSA (withDeadOperation (deadArithmetic .add
      [{ residual with discriminator := 1 }])) = .error residualCheckRefusal ∧
    (ReferenceSSA.buildSSA (withDeadOperation (deadArithmetic .add
      [{ discharged with discriminator := 1 }]))).toOption.isSome = true := by
  with_unfolding_all exact ⟨rfl, rfl⟩

theorem register_residual_non_add_refused :
    ReferenceSSA.buildSSA (withDeadOperation (deadArithmetic .sub [residual])) =
      .error residualCheckRefusal ∧
    (ReferenceSSA.buildSSA (withDeadOperation (deadArithmetic .sub [discharged]))).toOption.isSome =
      true := by
  with_unfolding_all exact ⟨rfl, rfl⟩

theorem register_mixed_residual_checks_refused :
    ReferenceSSA.buildSSA (withDeadOperation (deadArithmetic .add
      [residual, { residual with discriminator := 1 }])) = .error residualCheckRefusal ∧
    (ReferenceSSA.buildSSA (withDeadOperation (deadArithmetic .add
      [residual, { discharged with discriminator := 1 }]))).toOption.isSome = true := by
  with_unfolding_all exact ⟨rfl, rfl⟩

end StageInterfaceControls.EntryReentry
