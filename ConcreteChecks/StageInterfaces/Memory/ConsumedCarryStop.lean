import ConcreteChecks.StageInterfaces.Memory.EntryReentry
import Concrete.Memory.Execution

namespace StageInterfaceControls.ConsumedCarryStop

open Concrete Concrete.Interfaces Concrete.Contracts ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA
open StageInterfaceControls.EntryReentry (base origin)

abbrev L := sliceLanguage slice0
abbrev low := EarlyLowering slice0
abbrev P : Profile := ⟨.llvm, .x86_64Linux, 32, 4096, 1000000⟩
abbrev u8 := EarlyTy.scalar (.int .u8)
def decl : DeclId := ⟨base.entry.module, ⟨"Token"⟩⟩
abbrev token := EarlyTy.nominal decl
def holder : MemoryPlace EarlyTy token := ⟨⟨⟨0⟩, []⟩, .virtual⟩
def sum : MemoryPlace EarlyTy u8 := ⟨⟨⟨1⟩, []⟩, .virtual⟩
def makeToken : MemoryInst low :=
  .op (opcode := .named ⟨"constructEmpty"⟩) (types := []) holder () .nil [] []
def takeToken : MemoryInst low := .destructure holder []
def checkedSum : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) sum ()
    (.cons (.literal ⟨[20]⟩) (.cons (.literal ⟨[22]⟩) .nil)) [⟨0, .overflow, .residual⟩] []
def body : EarlyMemBlock slice0 :=
  ⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, makeToken⟩, ⟨origin, takeToken⟩,
    ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, checkedSum⟩], .trap .abort origin, []⟩
def input : EarlyMem slice0 P :=
  {project := base.project, entry := base.entry, signatures := [(base.entry, ⟨[], some u8⟩)],
   functions := [(base.entry, [(⟨0⟩, token), (⟨1⟩, u8)], ⟨⟨0⟩, #[body]⟩)],
   storage := [(base.entry, [(⟨0⟩, .virtual), (⟨1⟩, .virtual)])], layouts := [],
   declarations := [(decl, ⟨decl.name, false, []⟩)]}

def retainedInput : EarlyMem slice0 P :=
  let retainedBody := {body with body :=
    [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, makeToken⟩,
     ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, checkedSum⟩, ⟨origin, takeToken⟩]}
  {input with functions := [(base.entry, [(⟨0⟩, token), (⟨1⟩, u8)], ⟨⟨0⟩, #[retainedBody]⟩)]}

def passes : Passes slice0 P :=
  {ConcreteChecks.StageInterfaces.D5Core.corePasses slice0 P with
    buildSSA := buildSSA, buildBIR := Concrete.BIR.Build.build}
abbrev route := registry passes
theorem formed : input.HandoffWF (language := L) := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) input).mp (by decide +kernel)
abbrev S := MemoryRegisters L P
abbrev src := Interfaces.Memory.Execution (language := L) (lang := low) (profile := P)
abbrev dst := BIR.Execution (language := L) (lang := low) (profile := P)
def start : S := input.entryState (language := L)
def opened : S := {start with live := [⟨0⟩]}
def bound : S := (input.writeValue (language := L) opened.advance holder (.other decl)).getD opened
def taken : S := ((input.readValue (language := L) bound.advance (.move holder)).map Prod.snd).getD bound
def sumOpen : S := {taken.advance with live := [⟨1⟩, ⟨0⟩]}
def summed : S := (input.writeValue (language := L) sumOpen.advance sum (.scalar (.int .u8 42))).getD sumOpen

set_option maxHeartbeats 1000000 in
example : (input.readValue (language := L) bound.advance (.move holder)).isSome = true := by decide +kernel
set_option maxHeartbeats 1000000 in
example : (input.writeValue (language := L) sumOpen.advance sum (.scalar (.int .u8 42))).isSome = true := by decide +kernel
set_option maxHeartbeats 1000000 in
example : (buildSSA input).isOk = true := by decide +kernel
set_option maxHeartbeats 1000000 in
example : L.activeFields input.declarations token (.other decl) = some [] := by decide +kernel

def states : Nat → S
  | 0 => start | 1 => opened.advance | 2 => bound.advance | 3 => taken.advance
  | 4 => sumOpen.advance | _ => summed.advance

def atInst (i : Nat) (op : MemoryInst low) : Prop :=
  body.body[(states i).instruction]? = some ⟨origin, op⟩

theorem makeOutcome {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {memory : Interfaces.Memory lang profile}
    {q n : MemoryRegisters language profile} {b : MemoryBlock lang} {op : LocatedOp (MemoryInst lang)}
    (lookup : memory.blockAt q = some b)
    (pc : b.body[q.instruction]? = some op)
    (tick : memory.InstructionStepWith q n false false op.instruction) :
    memory.StepOutcome q n false := by
  refine ⟨b, lookup, ?_⟩
  rw [pc]
  exact tick

theorem stepAt {i op} (found : input.blockAt (language := L) (states i) = some body)
    (pc : atInst i op) {next : S} (nonEx : (states i).resourceExhausted = false)
    (normal : ∀ n : S, input.InstructionStepWith (language := L) (states i) n false false op false ↔ n = next)
    (noEx : ∀ n : S, ¬ input.InstructionStepWith (language := L) (states i) n false false op true)
    (expected : next.resourceExhausted = false) (n : S) :
    src.step input (states i) n ↔ n = next := by
  refine (Interfaces.Memory.execution_step_iff (language := L) (mem := input)).trans ?_
  unfold Interfaces.Memory.Step
  simp only [nonEx, Bool.false_eq_true, ite_false]
  constructor
  · split
    · rintro ⟨_, p, tick⟩
      exact (noEx p (tick.instructionAtWith found pc)).elim
    · intro tick
      exact (normal n).mp (tick.instructionAtWith found pc)
  · rintro rfl
    rw [expected]
    exact makeOutcome found pc ((normal n).mpr rfl)

theorem beginNormal {q opened n : S} {root : PlaceId}
    (cls : input.classAt (language := L) q.frame root = some .virtual)
    (fresh : root ∉ q.live) (eq : opened = {q with live := root :: q.live}) :
    input.InstructionStepWith (language := L) q n false false (.beginLifetime root) false ↔
      n = opened.advance := by
  cases eq
  constructor
  · rintro ⟨_, ⟨_, h | h⟩, rfl⟩
    · rw [h.2]
    · exact nomatch Option.some.inj (cls.symm.trans h.1)
  · rintro rfl
    exact ⟨_, ⟨fresh, .inl ⟨cls, rfl⟩⟩, rfl⟩

theorem beginNoEx {q n : S} {root : PlaceId}
    (cls : input.classAt (language := L) q.frame root = some .virtual) :
    ¬ input.InstructionStepWith (language := L) q n false false (.beginLifetime root) true := by
  intro h
  exact nomatch Option.some.inj (cls.symm.trans h.materialized)

set_option maxHeartbeats 1000000 in
theorem step0 (n : S) : src.step input (states 0) n ↔ n = states 1 := by
  apply stepAt (op := .beginLifetime ⟨0⟩)
  · rfl
  · rfl
  · rfl
  · intro n
    exact beginNormal rfl (by decide +kernel) rfl
  · intro n
    exact beginNoEx rfl
  · rfl

set_option maxHeartbeats 1000000 in
theorem step3 (n : S) : src.step input (states 3) n ↔ n = states 4 := by
  apply stepAt (op := .beginLifetime ⟨1⟩)
  · rfl
  · rfl
  · rfl
  · intro n
    exact beginNormal rfl (by decide +kernel) rfl
  · intro n
    exact beginNoEx rfl
  · rfl

set_option maxHeartbeats 1000000 in
theorem step2 (n : S) : src.step input (states 2) n ↔ n = states 3 := by
  have read : input.readValue (language := L) (states 2) (.move holder) = some (.other decl, taken) := by
    with_unfolding_all rfl
  apply stepAt (op := takeToken)
  · rfl
  · rfl
  · with_unfolding_all rfl
  · intro n
    constructor
    · rintro ⟨value, afterRead, fields, stored, hr, _, hf, hp, rfl⟩
      change input.readValue (language := L) (states 2) (.move holder) = some (value, afterRead) at hr
      cases Option.some.inj (read.symm.trans hr)
      have : [] = fields := Option.some.inj hf
      subst fields
      change input.WriteParams (language := L) [] [] taken stored false _ at hp
      cases hp
      rfl
    · rintro rfl
      exact ⟨.other decl, taken, [], taken, read,
        ⟨.nil, [], by decide +kernel, nofun, nofun⟩, rfl, .nil _, rfl⟩
  · rintro n ⟨_, _, fields, _, _, _, hf, hp, _⟩
    have : [] = fields := Option.some.inj hf
    subst fields
    have raw : input.WriteParams (language := L) [] [] _ _ true _ := hp.1
    cases raw
  · with_unfolding_all rfl


theorem virtualWrites {q n : S} {ty : EarlyTy} {place : MemoryPlace EarlyTy ty} {value : EarlyValue}
    (virt : place.storage = .virtual)
    (valid : input.validPlace (language := L) q place = true)
    (uninit : Interfaces.Memory.initializedAt q place.logical.root place.logical.path = false)
    (wrote : input.writeValue (language := L) q place value = some n)
    (loaded : input.loadValue (language := L) n place = some value) :
    input.Writes (language := L) q place value n := by
  refine ⟨⟨valid, ?_⟩, ?_, wrote, loaded, ?_⟩
  · simp [uninit]
  · rw [virt]
    exact nofun
  · rw [virt]
    exact nofun

set_option maxHeartbeats 1000000 in
theorem step1 (n : S) : src.step input (states 1) n ↔ n = states 2 := by
  have wrote : input.writeValue (language := L) (states 1) holder (.other decl) = some bound := by with_unfolding_all rfl
  apply stepAt (op := makeToken)
  · rfl
  · rfl
  · rfl
  · intro n
    constructor
    · rintro ⟨values, afterReads, operands, result, effects, changed, stored, read, _, resolved, hop, _, hw, rfl⟩
      have hRead : ([], states 1) = (values, afterReads) := Option.some.inj read
      cases hRead
      have hAddr : [] = operands := Option.some.inj resolved
      subst operands
      obtain ⟨_, hr, rfl, rfl⟩ := hop
      have : Res.ok ((.other decl : EarlyValue)) = .ok result := hr
      cases Res.ok.inj this
      have heq : some bound = some stored := wrote.symm.trans hw.2.2.1
      cases Option.some.inj heq
      rfl
    · rintro rfl
      refine ⟨[], states 1, [], .other decl, [], _, bound, rfl, rfl, rfl,
        ⟨rfl, by with_unfolding_all rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
      exact virtualWrites rfl (by with_unfolding_all rfl) (by with_unfolding_all rfl) wrote (by with_unfolding_all rfl)
  · rintro n ⟨_, _, _, _, _, _, _, _, _, _, _, _, bad, _⟩
    exact bad
  · with_unfolding_all rfl

set_option maxHeartbeats 1000000 in
theorem step4 (n : S) : src.step input (states 4) n ↔ n = states 5 := by
  let a : EarlyValue := .scalar (.int .u8 20)
  let b : EarlyValue := .scalar (.int .u8 22)
  let result : EarlyValue := .scalar (.int .u8 42)
  have wrote : input.writeValue (language := L) (states 4) sum result = some summed := by with_unfolding_all rfl
  apply stepAt (op := checkedSum)
  · rfl
  · rfl
  · with_unfolding_all rfl
  · intro n
    constructor
    · rintro ⟨values, afterReads, operands, out, effects, changed, stored, read, _, resolved, hop, _, hw, rfl⟩
      have hRead : ([a,b], states 4) = (values, afterReads) := Option.some.inj read
      cases hRead
      have hAddr : [] = operands := Option.some.inj resolved
      subst operands
      obtain ⟨_, hr, rfl, rfl⟩ := hop
      have : Res.ok result = .ok out := hr
      cases Res.ok.inj this
      have heq : some summed = some stored := wrote.symm.trans hw.2.2.1
      cases Option.some.inj heq
      rfl
    · rintro rfl
      refine ⟨[a,b], states 4, [], result, [], _, summed, rfl, rfl, rfl,
        ⟨rfl, by with_unfolding_all rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
      exact virtualWrites rfl (by with_unfolding_all rfl) (by with_unfolding_all rfl) wrote (by with_unfolding_all rfl)
  · rintro n ⟨_, _, _, _, _, _, _, _, _, _, _, _, bad, _⟩
    exact bad
  · with_unfolding_all rfl


set_option maxHeartbeats 1000000 in
theorem lastTrap : ∃ status site bytes, src.result input (states 5) (.trapped status .abort site bytes) := by
  with_unfolding_all exact ⟨_, _, _, rfl⟩

theorem lastResult : ∃ o, src.result input (states 5) o := by
  obtain ⟨_, _, _, observed⟩ := lastTrap
  exact ⟨_, observed⟩

theorem sourceAborts : ∃ status site bytes, src.observes input (.trapped status .abort site bytes) := by
  obtain ⟨status, site, bytes, observed⟩ := lastTrap
  refine ⟨status, site, bytes, states 5, ⟨states 0, rfl, ?_⟩, observed⟩
  exact .cons ((step0 _).mpr rfl) (.cons ((step1 _).mpr rfl) (.cons ((step2 _).mpr rfl)
    (.cons ((step3 _).mpr rfl) (.cons ((step4 _).mpr rfl) (.nil _)))))

set_option maxHeartbeats 1000000 in
theorem sourceSafe : ProgramSafe src input := by
  have progress (i : Nat) (hi : i < 5) (n : S) :
      src.step input (states i) n ↔ n = states (i + 1) := by
    have cases : i = 0 ∨ i = 1 ∨ i = 2 ∨ i = 3 ∨ i = 4 := by omega
    rcases cases with rfl | rfl | rfl | rfl | rfl
    all_goals first | exact step0 n | exact step1 n | exact step2 n | exact step3 n | exact step4 n
  have invariant {q n : S} (tick : src.step input q n) (atState : ∃ i, i ≤ 5 ∧ q = states i) :
      ∃ i, i ≤ 5 ∧ n = states i := by
    obtain ⟨i, hi, rfl⟩ := atState
    by_cases lt : i < 5
    · exact ⟨i + 1, by omega, (progress i lt n).mp tick⟩
    · have : i = 5 := by omega
      subst i
      obtain ⟨o, ho⟩ := lastResult
      exact (src.terminal input _ o ho _ tick).elim
  have reachable {q n : S} (steps : Steps (src.step input) q n)
      (atState : ∃ i, i ≤ 5 ∧ q = states i) : ∃ i, i ≤ 5 ∧ n = states i := by
    induction steps with
    | nil => exact atState
    | cons tick _ ih => exact ih (invariant tick atState)
  rintro q ⟨⟨entry, initial, steps⟩, noStep, noResult⟩
  have he : entry = states 0 := initial
  obtain ⟨i, hi, rfl⟩ := reachable steps ⟨0, by decide, he⟩
  by_cases lt : i < 5
  · exact noStep _ ((progress i lt _).mpr rfl)
  · have : i = 5 := by omega
    subst i
    obtain ⟨o, ho⟩ := lastResult
    exact noResult o ho


set_option maxHeartbeats 1000000 in
def ssa := (route.buildSSA.run input).toOption.get (by decide +kernel)
set_option maxHeartbeats 1000000 in
def bir := (route.buildBIR.run ssa).toOption.get (by decide +kernel)
abbrev actualView := bir.regView (language := L)
theorem okGet {ε α : Type} (r : Except ε α) (h : r.toOption.isSome = true) :
    r = .ok (r.toOption.get h) := by
  cases r with
  | error e => cases h
  | ok a => rfl

set_option maxHeartbeats 1000000 in
theorem registeredAccepts :
    route.buildSSA.run input = .ok ssa ∧ route.buildBIR.run ssa = .ok bir :=
  ⟨okGet _ _, okGet _ _⟩

def t0 : S := {start with block := ⟨3⟩}
def t1 : S := start
def t2 : S := bound
def tBound : S := {bound with instruction := 0}
def t3 : S := taken
def sumReg : MemoryPlace EarlyTy u8 := sum
def flagReg : MemoryPlace EarlyTy (.scalar .bool) := ⟨⟨⟨2⟩, []⟩, .virtual⟩
def tSumOpen : S := {t3 with live := [⟨1⟩, ⟨0⟩]}
def tSum : S := {tSumOpen with initialized := [⟨1⟩], virtualValues := [(⟨1⟩, .scalar (.int .u8 42))]}
def tFlagOpen : S := {tSum with live := [⟨2⟩, ⟨1⟩, ⟨0⟩]}
def tFlag : S :=
  {tFlagOpen with
    initialized := [⟨2⟩, ⟨1⟩]
    virtualValues := (⟨2⟩, .scalar (.bool false)) :: tSum.virtualValues}
def t4 : S := tFlag.advance

def continuationArgs : List (Sigma (MemoryRead EarlyTy low.literal)) := [⟨u8, .copy sumReg⟩]

def branchBlock : MemoryBlock low :=
  ⟨⟨0⟩, [], [], .branch (.copy flagReg) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, continuationArgs⟩, [origin, origin]⟩

def entryBlock : MemoryBlock low := ⟨⟨3⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩
def trapBlock : MemoryBlock low := ⟨⟨1⟩, [], [], .trap .overflow origin, []⟩
def contBlock : MemoryBlock low :=
  ⟨⟨2⟩, [⟨u8, ⟨⟨⟨3⟩, []⟩, .virtual⟩⟩],
    [], .trap .abort origin, []⟩
def branchOps : List (MemoryViewOp low) :=
    [.located origin makeToken, .located origin takeToken,
      .located origin (.addWithOverflow .u8 sumReg flagReg (.literal ⟨[20]⟩) (.literal ⟨[22]⟩))]
def regs : LocalTypes EarlyTy := [(⟨0⟩, token), (⟨1⟩, u8), (⟨2⟩, .scalar .bool), (⟨3⟩, u8)]
def metadata : Interfaces.Memory low P :=
  {input with
   functions := [(input.entry, regs, ⟨⟨3⟩, #[entryBlock, branchBlock, trapBlock, contBlock]⟩)]
   storage := [(input.entry, List.map (fun r => (r.1, .virtual)) regs)]
   mutableLocals := [(input.entry, List.map Prod.fst regs)]}
def view : RegView low P := ⟨metadata, [(input.entry, [(⟨3⟩, []), (⟨0⟩, branchOps), (⟨1⟩, []), (⟨2⟩, [])])]⟩

set_option maxHeartbeats 1000000 in
def lowered := (Register.lowerFunctions input.storage input.functions).toOption.get (by decide +kernel)
def candidate := Register.candidate input lowered

set_option maxHeartbeats 1000000 in
theorem candidateOk : buildSSA input = .ok candidate := by
  have pre : preflightResidualChecks input = .ok () := rfl
  have lower : Register.lowerFunctions input.storage input.functions = .ok lowered := okGet _ _
  have formation : Concrete.SSA.checkHandoff (language := L) (Register.candidate input lowered) = true := by decide +kernel
  have adds : Concrete.Memory.SSAStaticCheck.checkAdds input (Register.candidate input lowered) = true := by decide +kernel
  have static : Concrete.Memory.SSAStaticCheck.checkStatic input candidate = true := by decide +kernel
  rw [buildSSA.eq_1, pre]
  change (do
    let functions ← (Register.lowerFunctions input.storage input.functions).mapError
      (fun rule => StageFailure.validationFailed rule .program)
    let out := Register.candidate input functions
    unless Concrete.SSA.checkHandoff (language := L) out do
      throw (StageFailure.validationFailed ⟨``Concrete.Interfaces.SSA.WF, 1⟩ .program)
    unless Concrete.Memory.SSAStaticCheck.checkAdds input out do
      throw (StageFailure.validationFailed ⟨``Concrete.Interfaces.ResidualAddsMatch, 1⟩ .program)
    unless Concrete.Memory.SSAStaticCheck.checkStatic input out do
      throw staticRefusal
    return out) = .ok candidate
  rw [lower]
  with_unfolding_all simp only [Except.mapError, bind, Except.bind, formation, adds, show Concrete.Memory.SSAStaticCheck.checkStatic input
    (Register.candidate input lowered) = true from static, ite_true]
  rfl

set_option maxHeartbeats 2000000 in
theorem viewEq : actualView = view := by
  have built : Concrete.BIR.Build.build ssa = .ok bir := registeredAccepts.2
  have made : buildSSA input = .ok ssa := registeredAccepts.1
  have same : ssa = candidate := Option.some.inj (congrArg Except.toOption (made.symm.trans candidateOk))
  have first : actualView = ssa.regView (language := L) :=
    (Concrete.BIR.Build.build_regView_eq built).symm
  have second : ssa.regView (language := L) = candidate.regView (language := L) :=
    congrArg (fun s => s.regView (language := L)) same
  have last : candidate.regView (language := L) = view := by with_unfolding_all rfl
  exact first.trans (second.trans last)

set_option maxHeartbeats 2000000 in
theorem t01 : view.Step (language := L) t0 t1 := by
  with_unfolding_all
    exact ⟨[], entryBlock, rfl, rfl, rfl, [], t0, branchBlock, rfl, rfl, rfl, .nil _⟩

set_option maxHeartbeats 2000000 in
theorem t12 : view.Step (language := L) t1 t2 := by
  with_unfolding_all
    refine ⟨_, _, rfl, rfl, [], t1, [], .other decl, [], _, _, rfl, rfl, rfl,
      ⟨rfl, rfl, rfl, rfl⟩, rfl, .cons (started := opened) (stored := tBound) ?_ ?_ (.nil _), rfl⟩
    · exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩

set_option maxHeartbeats 2000000 in
theorem t23 : view.Step (language := L) t2 t3 := by
  with_unfolding_all
    refine ⟨_, _, rfl, rfl, .other decl, _, [], _, rfl, ?_, rfl, .nil _, rfl⟩
    exact ⟨.nil, [], rfl, nofun, nofun⟩

set_option maxHeartbeats 2000000 in
theorem t34 : view.Step (language := L) t3 t4 := by
  with_unfolding_all
    refine ⟨_, _, rfl, rfl, rfl, rfl, ?_, .scalar (.int .u8 20), t3,
      .scalar (.int .u8 22), t3, 20, 22, tFlag, rfl, rfl, rfl, rfl, ?_, rfl⟩
    · decide +kernel
    · refine .cons (started := tSumOpen) (stored := tSum) ?_ ?_
          (.cons (started := tFlagOpen) (stored := tFlag) ?_ ?_ (.nil _))
      · exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩
      · exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩
      · exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩
      · exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩


private def guardArguments (ssa : Register.EarlySSA slice0 P) :
    List (List (EarlyTy × Option Nat)) :=
  ssa.functions.flatMap fun (_, _, (graph : Register.EarlySSAGraph slice0)) =>
    graph.blocks.toList.filterMap fun block =>
      match block.ending with
      | .branch _ _ cont =>
        some (cont.arguments.map fun ⟨ty, read⟩ =>
          (ty, match read with | .value value => some value.id | .literal _ => none))
      | _ => none

set_option maxHeartbeats 2000000 in
theorem retainedTokenCarried :
    (match route.buildSSA.run retainedInput with
    | .error _ => false
    | .ok ssa => (route.buildBIR.run ssa).isOk && guardArguments ssa == [[(u8, some 1), (token, some 0)]]) = true := by
  decide +kernel

abbrev regExec := registerExecution (language := L) (lang := low) (profile := P)

def contStart : S := {t4 with block := ⟨2⟩, instruction := 0}
def contOpened : S := {contStart with live := ⟨3⟩ :: contStart.live}
def contWritten : S := {contOpened with
  initialized := ⟨3⟩ :: contOpened.initialized
  virtualValues := (⟨3⟩, .scalar (.int .u8 42)) :: contOpened.virtualValues}
def t5 : S := contWritten

set_option maxHeartbeats 2000000 in
theorem t45 : view.Step (language := L) t4 t5 := by
  with_unfolding_all
    refine ⟨_, _, rfl, rfl, rfl, .scalar (.bool false), t4, false, rfl, rfl,
      _, _, _, rfl, rfl, rfl, .cons (started := contOpened) (stored := contWritten) ?_ ?_ (.nil _)⟩
    · exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨rfl, nofun⟩, nofun, rfl, rfl, nofun⟩

theorem targetFollowsSource :
    ∃ observation, src.observes input observation ∧ dst.observes bir observation := by
  obtain ⟨status, site, bytes, result⟩ := lastTrap
  refine ⟨.trapped status .abort site bytes, ⟨states 5, ⟨states 0, rfl, ?_⟩, result⟩, ?_⟩
  · exact .cons ((step0 _).mpr rfl) (.cons ((step1 _).mpr rfl) (.cons ((step2 _).mpr rfl)
      (.cons ((step3 _).mpr rfl) (.cons ((step4 _).mpr rfl) (.nil _)))))
  change regExec.observes actualView _
  rw [viewEq]
  have tick {q n : S} (step : view.Step (language := L) q n)
      (trace : regExec.trace view n = regExec.trace view q ++ []) : regExec.step view q n :=
    ⟨RegView.hostedResult_none_of_step step, step, [], trace.symm⟩
  refine ⟨t5, ⟨t0, by with_unfolding_all rfl, .cons (tick t01 ?_) (.cons (tick t12 ?_)
    (.cons (tick t23 ?_) (.cons (tick t34 ?_) (.cons ?_ (.nil _)))))⟩, ?_⟩
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · exact ⟨RegView.hostedResult_none_of_step t45, t45, regExec.trace view t5, by with_unfolding_all rfl⟩
  · with_unfolding_all exact result

end StageInterfaceControls.ConsumedCarryStop
