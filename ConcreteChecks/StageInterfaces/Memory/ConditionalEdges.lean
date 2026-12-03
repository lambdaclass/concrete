import Concrete.Memory.Execution
import Concrete.Memory.Lowering
import Concrete.Memory.ReferenceSSALegacy
import ConcreteChecks.StageInterfaces.EmptyJump

/-! Both programs return 42 on the taken arm. The other arm would load a
materialized slot whose lifetime has never begun. In the second program a
residual addition in the taken block also requires the full lowering trace. -/
namespace StageInterfaceControls.ConditionalEdges
open Concrete Concrete.Memory Concrete.Interfaces Concrete.Contracts ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA
set_option maxRecDepth 6000

private abbrev profile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩
private abbrev low := EarlyLowering slice0
private abbrev L := sliceLanguage slice0
private abbrev base := bindReturnControl slice0
private abbrev origin := base.functions[0].2.2.blocks[0].body[0].origin
private abbrev u8 := EarlyTy.scalar (.int .u8)
private abbrev mat : MemoryPlace EarlyTy u8 := ⟨⟨⟨0⟩,[]⟩,.materialized⟩
private abbrev virtual (k : Nat) (ty : EarlyTy) : MemoryPlace EarlyTy ty := ⟨⟨⟨k⟩,[]⟩,.virtual⟩
private abbrev sum := virtual 2 u8
private abbrev flag := virtual 3 (.scalar .bool)
private abbrev residual := virtual 4 u8
private abbrev readByte (n : UInt8) : MemoryRead EarlyTy low.literal u8 := .literal ⟨[n]⟩
private abbrev checked : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8,u8]) residual ()
    (.cons (readByte 1) (.cons (readByte 2) .nil)) [⟨0,.overflow,.residual⟩] []

private def entry : EarlyMemBlock slice0 :=
  ⟨⟨0⟩,[],[⟨origin,.beginLifetime sum.logical.root⟩,⟨origin,.beginLifetime flag.logical.root⟩,
    ⟨origin,.addWithOverflow .u8 sum flag (readByte 255) (readByte 1)⟩],
    .branch (.copy flag) ⟨⟨1⟩,[]⟩ ⟨⟨2⟩,[⟨u8,.copy mat⟩]⟩,[]⟩
private def taken (withAdd : Bool) : EarlyMemBlock slice0 :=
  ⟨⟨1⟩,[],if withAdd then [⟨origin,.beginLifetime residual.logical.root⟩,⟨origin,checked⟩] else [],
    .ret (some ⟨u8,readByte 42⟩),[]⟩
private def untaken : EarlyMemBlock slice0 :=
  ⟨⟨2⟩,[⟨u8,virtual 1 u8⟩],[],.ret (some ⟨u8,readByte 0⟩),[]⟩

def sourceProgram (withAdd : Bool) : EarlyMem slice0 profile :=
  let places : List (Sigma (MemoryPlace EarlyTy)) := [⟨u8,mat⟩,⟨u8,virtual 1 u8⟩,⟨u8,sum⟩,⟨_,flag⟩] ++
    (if withAdd then [⟨u8,residual⟩] else [])
  {project := base.project, entry := base.entry, declarations := base.declarations, signatures := base.signatures
   functions := [(base.entry,places.map (fun p => (p.2.logical.root,p.1)),⟨⟨0⟩,#[entry,taken withAdd,untaken]⟩)]
   storage := [(base.entry,places.map (fun p => (p.2.logical.root,p.2.storage)))]
   layouts := [(base.entry,[(mat.logical.root,⟨1,1,.nil⟩)])]}

private abbrev retByte (n : UInt8) : EarlySSATerm slice0 := .ret (some ⟨u8,.literal ⟨[n]⟩⟩)
private abbrev jump (id : Nat) : EarlySSATerm slice0 := .jump ⟨⟨id⟩,[]⟩

def referenceProgram (withAdd : Bool) : EarlySSA slice0 profile :=
  let first : EarlySSABlock slice0 := ⟨⟨0⟩,[],
    [⟨origin,.addWithOverflow .u8 ⟨1⟩ ⟨2⟩ (.literal ⟨[255]⟩) (.literal ⟨[1]⟩)⟩],
    .branch (.value ⟨2⟩) ⟨⟨3⟩,[]⟩ ⟨⟨4⟩,[]⟩,[origin,origin]⟩
  let yesBlock : EarlySSABlock slice0 := ⟨⟨3⟩,[],[],jump 1,[]⟩
  let noBlock : EarlySSABlock slice0 := ⟨⟨4⟩,[],[⟨origin,.load ⟨3⟩ mat.logical⟩],
    .jump ⟨⟨2⟩,[⟨u8,.value ⟨3⟩⟩]⟩,[]⟩
  let success : List (EarlySSABlock slice0) := if withAdd then
    [⟨⟨1⟩,[],[⟨origin,.addWithOverflow .u8 ⟨4⟩ ⟨5⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)⟩],
       .branch (.value ⟨5⟩) ⟨⟨5⟩,[]⟩ ⟨⟨6⟩,[⟨u8,.value ⟨4⟩⟩]⟩,[origin]⟩,
     ⟨⟨5⟩,[],[],.trap .overflow origin,[]⟩, ⟨⟨6⟩,[⟨u8,⟨6⟩⟩],[],retByte 42,[]⟩]
    else [⟨⟨1⟩,[],[],retByte 42,[]⟩]
  let other : EarlySSABlock slice0 := ⟨⟨2⟩,[⟨u8,⟨0⟩⟩],[],retByte 0,[]⟩
  let pro : EarlySSABlock slice0 := ⟨⟨if withAdd then 7 else 5⟩,[],[],jump 0,[]⟩
  candidate (sourceProgram withAdd) [(base.entry,[(mat.logical.root,u8)],
    ⟨pro.id,([pro,first,yesBlock,noBlock] ++ success ++ [other]).toArray⟩)]

private theorem admitted (b : Bool) : (sourceProgram b).HandoffWF (language := L) := by
  letI := L.typeDecidableEq
  apply (Concrete.Memory.checkHandoff_iff (language := L) _).mp
  cases b <;> decide +kernel

private theorem constructed (b : Bool) : buildLegacySSA (sourceProgram b) = .ok (referenceProgram b) := by cases b <;> rfl

private abbrev source := Interfaces.Memory.Execution (lang := low) (language := L) (profile := profile)
private abbrev target := LegacySSA.Execution (lang := low) (language := L) (profile := profile)
private abbrev S := MemoryRegisters L profile
private abbrev view (b : Bool) := (referenceProgram b).memoryView (language := L)
private abbrev obs := Concrete.Contracts.Observation.returned 42 ByteArray.empty
private abbrev M := EarlyMem slice0 profile
private def initial : S := ⟨⟨base.entry,⟨0⟩,0,[],[],[],[],[],[],[]⟩,Mem.Memory.empty,[],[],{},0,false⟩
private def opened (s : S) (r : PlaceId) : S := {s with live := r :: s.live}
private def enter (s : S) (id : Nat) : S := {s with block := ⟨id⟩, instruction := 0}
private def callEntry (b : Bool) := enter initial (if b then 7 else 5)
private def setReg (s : S) (r : PlaceId) (v : EarlyValue) : S :=
  {s with initialized := r :: s.initialized, virtualValues := (r,v) :: s.virtualValues}
private def reg (s : S) (r : Nat) (v : EarlyValue) := setReg (opened s ⟨r⟩) ⟨r⟩ v
private abbrev byte (n : Int) : EarlyValue := .scalar (.int .u8 n)
private abbrev truth (v : Bool) : EarlyValue := .scalar (.bool v)

private def tBranch := (reg (reg initial 2 (byte 0)) 3 (truth true)).advance
private def tEdge := enter tBranch 3
private def tTaken := enter tEdge 1
private def tGuard := (reg (reg tTaken 5 (byte 3)) 6 (truth false)).advance
private def tReturn := reg (enter tGuard 6) 7 (byte 3)

private def sFlag := (opened initial sum.logical.root).advance
private def sAdd := (opened sFlag flag.logical.root).advance
private def sBranch := (setReg (setReg sAdd sum.logical.root (byte 0)) flag.logical.root (truth true)).advance
private def sTaken := enter sBranch 1
private def sResidual := (opened sTaken residual.logical.root).advance
private def sReturn := (setReg sResidual residual.logical.root (byte 3)).advance

private theorem sourceTrace (b : Bool) :
    source.finite (sourceProgram b) (if b then sReturn else sTaken) := by
  have beginSum : source.step (sourceProgram b) initial sFlag := by
    cases b <;> with_unfolding_all exact ⟨rfl,⟨entry,rfl,opened initial sum.logical.root,
      ⟨by decide,.inl ⟨rfl,rfl⟩⟩,rfl⟩,[],rfl⟩
  have beginFlag : source.step (sourceProgram b) sFlag sAdd := by
    cases b <;> with_unfolding_all exact ⟨rfl,⟨entry,rfl,opened sFlag flag.logical.root,
      ⟨by decide,.inl ⟨rfl,rfl⟩⟩,rfl⟩,[],rfl⟩
  have arithmetic : source.step (sourceProgram b) sAdd sBranch := by
    cases b <;> with_unfolding_all
      refine ⟨rfl,⟨entry,rfl,rfl,rfl,.inl (by decide),_,sAdd,_,sAdd,255,1,_,rfl,rfl,rfl,rfl,?_,rfl⟩,[],rfl⟩
      exact ⟨setReg sAdd sum.logical.root (byte 0),
        ⟨⟨rfl,fun _ => rfl⟩,nofun,rfl,rfl,nofun⟩,
        ⟨⟨rfl,fun _ => rfl⟩,nofun,rfl,rfl,nofun⟩⟩
  have branch : source.step (sourceProgram b) sBranch sTaken := by
    cases b <;> with_unfolding_all exact ⟨rfl,⟨entry,rfl,rfl,truth true,sBranch,true,rfl,rfl,
      [],sBranch,taken _,rfl,rfl,rfl,.nil _⟩,[],rfl⟩
  refine ⟨initial,by cases b <;> rfl,.cons beginSum (.cons beginFlag (.cons arithmetic (.cons branch ?_)))⟩
  cases b with
  | false => exact .nil _
  | true =>
    have beginResult : source.step (sourceProgram true) sTaken sResidual := by
      with_unfolding_all exact ⟨rfl,⟨taken true,rfl,opened sTaken residual.logical.root,
        ⟨by decide,.inl ⟨rfl,rfl⟩⟩,rfl⟩,[],rfl⟩
    have add : source.step (sourceProgram true) sResidual sReturn := by
      with_unfolding_all
        refine ⟨rfl,⟨taken true,rfl,[byte 1,byte 2],sResidual,[],byte 3,[],⟨Mem.Memory.empty,{},[]⟩,
          setReg sResidual residual.logical.root (byte 3),rfl,rfl,rfl,⟨rfl,rfl,rfl,rfl⟩,rfl,?_,rfl⟩,[],rfl⟩
        exact ⟨⟨rfl,fun _ => rfl⟩,nofun,rfl,rfl,nofun⟩
    exact .cons beginResult (.cons add (.nil _))

/-- A successful concrete transition and the inversion needed to rule out
both alternative successors and a spurious resource-exhaustion result. -/
private structure Exact (outcome : S → Bool → Prop) (result : S) : Prop where
  step : outcome result false
  unique : ∀ {q ex}, outcome q ex → q = result ∧ ex = false

private def Placed (m : M) (ps : List (Sigma (MemoryPlace EarlyTy))) (vs : List EarlyValue) (s q : S) (limit : Nat := profile.memoryTarget.addressCeiling) : Prop :=
  m.WriteParams (language := L) ps vs s q false limit ∧
    ∀ other, m.WriteParams (language := L) ps vs s other false limit → other = q

private theorem emptyWrites {pr : Profile} {m : Memory low pr} {s q : MemoryRegisters L pr} {k : Nat}
    (h : m.WriteParams (language := L) [] [] s q false k) : q = s := by cases h; rfl

private theorem consWrites {pr : Profile} {m : Memory low pr} {s q : MemoryRegisters L pr}
    {k ty ps vs v} {p : MemoryPlace EarlyTy ty}
    (h : m.WriteParams (language := L) (⟨ty,p⟩ :: ps) (v :: vs) s q false k) :
    ∃ started stored, (if s.live.contains p.logical.root then started = s
      else m.Begins (language := L) s p.logical.root started k) ∧
      m.Writes (language := L) started p v stored k ∧ m.WriteParams (language := L) ps vs stored q false k := by
  cases h with | cons a b c => exact ⟨_,_,a,b,c⟩

private theorem placedNil (m : M) (s : S) {limit : Nat} : Placed m [] [] s s limit :=
  ⟨.nil _,fun _ h => emptyWrites h⟩

private theorem placedCons {m : M} {ps vs s q ty value limit} {p : MemoryPlace EarlyTy ty}
    (fresh : p.logical.root ∉ s.live)
    (cls : m.classAt (language := L) s.frame p.logical.root = some .virtual)
    (write : m.Writes (language := L) (opened s p.logical.root) p value (reg s p.logical.root.id value) limit)
    (tail : Placed m ps vs (reg s p.logical.root.id value) q limit) :
    Placed m (⟨ty,p⟩ :: ps) (value :: vs) s q limit := by
  have test : s.live.contains p.logical.root = false := by simpa using fresh
  constructor
  · exact .cons (by rw [test]; exact ⟨fresh,.inl ⟨cls,rfl⟩⟩) write tail.1
  · intro other h
    obtain ⟨started,stored,begin,store,rest⟩ := consWrites h
    rw [test] at begin
    rcases begin.2 with ⟨_,rfl⟩ | ⟨bad,_⟩
    · cases Option.some.inj (store.2.2.1.symm.trans write.2.2.1)
      exact tail.2 _ rest
    · rw [cls] at bad; cases bad

private theorem exactParams {m : M} {ps vs s q} (placed : Placed m ps vs s q)
    (fits : m.ParamSpaceFits (language := L) ps s) :
    Exact (m.ParamOutcome (language := L) ps vs s · ·) q := by
  refine ⟨placed.1,?_⟩
  intro other ex h
  cases ex with
  | false => exact ⟨placed.2 _ h,rfl⟩
  | true => exact (h.2.2 fits).elim

private theorem exactAdd {m : M} {s q : S} {d : MemoryPlace EarlyTy u8}
    {f : MemoryPlace EarlyTy (.scalar .bool)} {lhs rhs : MemoryRead EarlyTy low.literal u8} {x y : Int}
    (diff : d.logical.root ≠ f.logical.root)
    (left : m.readValue (language := L) s lhs = some (byte x,s))
    (right : m.readValue (language := L) s rhs = some (byte y,s))
    (params : Exact (m.ParamOutcome (language := L) [⟨_,d⟩,⟨_,f⟩]
      [byte (wrapping .u8 .add x y),truth (decide (ConcreteSpec.Core.checked .u8 .add x y = .error .overflow))] s · ·) q) :
    Exact (fun next ex => m.InstructionStepWith (language := L) s next false true
      (.addWithOverflow .u8 d f lhs rhs) ex) q.advance := by
  refine ⟨⟨rfl,rfl,.inl diff,_,s,_,s,x,y,q,left,right,rfl,rfl,params.step,rfl⟩,?_⟩
  rintro other ex ⟨_,_,_,lv,l,rv,r,i,j,stored,hl,hr,hi,hj,write,rfl⟩
  cases Option.some.inj (left.symm.trans hl)
  cases Option.some.inj (right.symm.trans hr)
  cases hi; cases hj
  obtain ⟨rfl,h⟩ := params.unique write
  exact ⟨rfl,h⟩

private theorem exactTransfer {m : M} {s q : S} {edge values block}
    (args : m.readOperands (language := L) edge.arguments s = some (values,s))
    (lookup : m.blockAt (language := L) {s with block := edge.target} = some block)
    (types : edge.arguments.map Sigma.fst = block.params.map Sigma.fst)
    (params : Exact (m.ParamOutcome (language := L) block.params values (enter s edge.target.id) · ·) q) :
    Exact (m.Transfer (language := L) edge s · ·) q := by
  refine ⟨⟨values,s,block,args,lookup,types,params.step⟩,?_⟩
  rintro other ex ⟨vs,after,dst,read,found,_,write⟩
  cases Option.some.inj (args.symm.trans read)
  cases Option.some.inj (lookup.symm.trans found)
  exact params.unique write

private theorem exactBranch {m : M} {s q : S} {t y n v}
    (read : m.readValue (language := L) s t = some (truth v,s))
    (edge : Exact (m.Transfer (language := L) (if v then y else n) s · ·) q) :
    Exact (fun next ex => m.ControlStep (language := L) s next (.branch t y n) ex) q := by
  refine ⟨⟨_,s,v,read,rfl,edge.step⟩,?_⟩
  rintro other ex ⟨val,after,flag,got,test,tr⟩
  cases Option.some.inj (read.symm.trans got)
  cases Option.some.inj (show some v = some flag from test)
  exact edge.unique tr

private theorem atInst {m : M} {s q : S} {block op}
    (found : m.blockAt (language := L) s = some block)
    (pc : block.body[s.instruction]? = some op)
    (h : Exact (fun next ex => m.InstructionStepWith (language := L) s next false true op.instruction ex) q) :
    Exact (fun next ex => m.StepOutcome (language := L) s next ex true) q :=
  ⟨⟨block,found,by rw [pc]; exact h.step⟩,fun tick => h.unique (tick.instructionAtWith found pc)⟩

private theorem atEnd {m : M} {s q : S} {block}
    (found : m.blockAt (language := L) s = some block) (pc : s.instruction = block.body.length)
    (h : Exact (fun next ex => m.ControlStep (language := L) s next block.ending ex) q) :
    Exact (fun next ex => m.StepOutcome (language := L) s next ex true) q := by
  have ended : block.body[s.instruction]? = none := List.getElem?_eq_none (by omega)
  exact ⟨⟨block,found,by rw [ended]; exact ⟨pc,h.step⟩⟩,fun tick => h.unique (tick.terminatorAt found ended)⟩

private theorem exactHosted {b : Bool} {s q : S}
    (h : Exact (fun next ex => (view b).StepOutcome (language := L) s next ex true) q)
    (running : s.resourceExhausted = false) (normal : q.resourceExhausted = false)
    (ready : ∀ o, ¬ target.result (referenceProgram b) s o)
    (trace : target.trace (referenceProgram b) s = target.trace (referenceProgram b) q) :
    target.step (referenceProgram b) s q ∧ ∀ other, target.step (referenceProgram b) s other → other = q := by
  refine ⟨⟨?_,?_,[],by rw [List.append_nil]; with_unfolding_all exact trace⟩,?_⟩
  · apply Option.eq_none_iff_forall_ne_some.mpr ready
  · change (view b).Step (language := L) s q true
    simpa only [Interfaces.Memory.Step,running,normal,Bool.false_eq_true,↓reduceIte] using h.step
  · intro other tick
    have raw : (view b).Step (language := L) s other true := tick.2.1
    exact (h.unique (raw.normal fun _ bad => Bool.noConfusion (h.unique bad).2)).1

private def fetched (b : Bool) (s : S) := ((view b).blockAt (language := L) s).getD entry

private abbrev addOp (d f : Nat) (x y : UInt8) : LocatedOp (MemoryInst low) :=
  ⟨origin,.addWithOverflow .u8 (virtual d u8) (virtual f (.scalar .bool)) (readByte x) (readByte y)⟩

local macro "placeRegisters" : tactic => `(tactic|
  (apply exactParams
   · repeat' (apply placedCons
              · decide
              · with_unfolding_all rfl
              · with_unfolding_all exact ⟨⟨rfl,fun _ => rfl⟩,(fun h => nomatch h),rfl,rfl,(fun h => nomatch h)⟩)
     exact placedNil _ _
   · exact trivial))

private theorem targetPrefix (b : Bool) :
    DetChain (target.step (referenceProgram b)) (callEntry b) tTaken := by
  have pro : target.step (referenceProgram b) (callEntry b) initial ∧
      ∀ q, target.step (referenceProgram b) (callEntry b) q → q = initial := by
    apply emptyJump (s := callEntry b) (id := ⟨0⟩)
      (src := fetched b (callEntry b)) (dst := fetched b initial)
    all_goals cases b <;> first | with_unfolding_all rfl | with_unfolding_all exact fun _ h => nomatch h
  have first : Exact (fun next ex => (view b).StepOutcome (language := L) initial next ex true) tBranch := by
    cases b with
    | false => with_unfolding_all
      apply atInst (m := view false) (s := initial) (block := fetched false initial) (op := addOp 2 3 255 1) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      apply exactAdd (x := 255) (y := 1) (by decide) rfl rfl
      placeRegisters
    | true => with_unfolding_all
      apply atInst (m := view true) (s := initial) (block := fetched true initial) (op := addOp 2 3 255 1) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      apply exactAdd (x := 255) (y := 1) (by decide) rfl rfl
      placeRegisters
  have choice : Exact (fun next ex => (view b).StepOutcome (language := L) tBranch next ex true) tEdge := by
    cases b with
    | false => with_unfolding_all
      apply atEnd (m := view false) (s := tBranch) (block := fetched false tBranch) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      apply exactBranch (v := true) rfl
      apply exactTransfer (values := []) (block := fetched false tEdge) (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      placeRegisters
    | true => with_unfolding_all
      apply atEnd (m := view true) (s := tBranch) (block := fetched true tBranch) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      apply exactBranch (v := true) rfl
      apply exactTransfer (values := []) (block := fetched true tEdge) (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      placeRegisters
  have jump : Exact (fun next ex => (view b).StepOutcome (language := L) tEdge next ex true) tTaken := by
    cases b with
    | false => with_unfolding_all
      apply atEnd (m := view false) (s := tEdge) (block := fetched false tEdge) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      apply exactTransfer (values := []) (block := fetched false tTaken) (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      placeRegisters
    | true => with_unfolding_all
      apply atEnd (m := view true) (s := tEdge) (block := fetched true tEdge) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      apply exactTransfer (values := []) (block := fetched true tTaken) (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      placeRegisters
  have firstTick := exactHosted (b := b) first rfl rfl (by cases b <;> with_unfolding_all exact fun _ h => nomatch h)
    (by cases b <;> with_unfolding_all rfl)
  have secondTick := exactHosted (b := b) choice rfl rfl (by cases b <;> with_unfolding_all exact fun _ h => nomatch h)
    (by cases b <;> with_unfolding_all rfl)
  have thirdTick := exactHosted (b := b) jump rfl rfl (by cases b <;> with_unfolding_all exact fun _ h => nomatch h)
    (by cases b <;> with_unfolding_all rfl)
  exact .cons pro.1 pro.2 (.cons firstTick.1 firstTick.2 (.cons secondTick.1 secondTick.2 (.cons thirdTick.1 thirdTick.2 (.nil _))))

private theorem targetSuffix : DetChain (target.step (referenceProgram true)) tTaken tReturn := by
  have checkedStep : Exact (fun next ex => (view true).StepOutcome (language := L) tTaken next ex true) tGuard := by
    with_unfolding_all
      apply atInst (m := view true) (s := tTaken) (block := fetched true tTaken) (op := addOp 5 6 1 2) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      apply exactAdd (x := 1) (y := 2) (by decide) rfl rfl
      placeRegisters
  have continuation : Exact (fun next ex => (view true).StepOutcome (language := L) tGuard next ex true) tReturn := by
    with_unfolding_all
      apply atEnd (m := view true) (s := tGuard) (block := fetched true tGuard) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      apply exactBranch (v := false) rfl
      apply exactTransfer (values := [byte 3]) (block := fetched true tReturn) (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      placeRegisters
  have first := exactHosted (b := true) checkedStep rfl rfl (by with_unfolding_all exact fun _ h => nomatch h)
    (by with_unfolding_all rfl)
  have second := exactHosted (b := true) continuation rfl rfl (by with_unfolding_all exact fun _ h => nomatch h)
    (by with_unfolding_all rfl)
  exact .cons first.1 first.2 (.cons second.1 second.2 (.nil _))

/-- The input is admitted and its exact reference output safely refines the return of 42. -/
def ReferenceRefines (b : Bool) : Prop :=
    (sourceProgram b).HandoffWF (language := L) ∧ buildLegacySSA (sourceProgram b) = .ok (referenceProgram b) ∧
    source.observes (sourceProgram b) obs ∧ target.observes (referenceProgram b) obs ∧ ProgramSafe target (referenceProgram b) ∧
    BehaviorRefinement source target source.result target.result (sourceProgram b) (referenceProgram b)

private theorem control (b : Bool) : ReferenceRefines b := by
  let p := if b then sReturn else sTaken
  let q := if b then tReturn else tTaken
  have hp := sourceTrace b
  have result : source.result (sourceProgram b) p obs := by cases b <;> with_unfolding_all rfl
  have chain : DetChain (target.step (referenceProgram b)) (callEntry b) q := by
    cases b with
    | false => exact targetPrefix false
    | true => exact (targetPrefix true).append targetSuffix
  have finish : target.result (referenceProgram b) q obs := by cases b <;> with_unfolding_all rfl
  have only : ∀ o, target.result (referenceProgram b) q o ↔ o = obs :=
    fun _ => ⟨fun hr => (Option.some.inj (finish.symm.trans hr)).symm,fun eq => eq ▸ finish⟩
  have start : ∀ s, target.initial (referenceProgram b) s → s = callEntry b := by cases b <;> with_unfolding_all exact fun _ h => h
  refine ⟨admitted b,constructed b,⟨p,hp,result⟩,⟨q,⟨callEntry b,?_,chain.toSteps⟩,finish⟩,
    chain.safe start finish,DetChain.refines hp result start chain only ?_⟩
  · cases b <;> with_unfolding_all rfl
  · cases b <;> with_unfolding_all rfl

/-- The original untaken materialized read never executes. -/
theorem untakenRefinement : ReferenceRefines false := control false

/-- The same control with a residual add also executes its overflow guard and continuation. -/
theorem forcedEdgeRefinement : ReferenceRefines true := control true

namespace SplitBlockChecks

private def mergeArms (b : EarlySSABlock slice0) : EarlySSABlock slice0 :=
  match b.ending with
  | .branch test yes _ => if b.id = ⟨0⟩ then {b with ending := .branch test yes yes} else b
  | _ => b

private def memory : EarlyMemGraph slice0 := (sourceProgram true).functions[0].2.2
private def output : EarlySSAGraph slice0 := (referenceProgram true).functions[0].2.2
private def shared : EarlySSAGraph slice0 := {output with blocks := output.blocks.map mergeArms}

/-- Redirecting the untaken arm into the taken arm's preparation both shares
block 3 and orphans block 4. Each occurrence count independently rejects it. -/
theorem shared_edge_rejected : ¬ LegacySSAGraph.EdgeCoverage memory shared id := by
  intro coverage
  have counts := List.perm_iff_count.mp coverage (⟨3⟩ : BlockId)
  revert counts
  decide +kernel

theorem orphan_edge_rejected : ¬ LegacySSAGraph.EdgeCoverage memory shared id := by
  intro coverage
  have counts := List.perm_iff_count.mp coverage (⟨4⟩ : BlockId)
  revert counts
  decide +kernel

-- Repeated explicit reads of one virtual root capture it once.
private abbrev arg : Sigma (MemoryRead EarlyTy low.literal) := ⟨u8,.copy sum⟩

theorem repeated_root_captured_once :
    let env : EarlySSAEnv slice0 := LegacySSAEnv.empty.set sum.logical.root ⟨u8,.value ⟨9⟩⟩
    let plan := edgePlan (edgeInputs (computeBlockPlans memory).1 ⟨⟨1⟩,[arg,arg]⟩) env 10
    plan.arguments = [⟨u8,.value ⟨9⟩⟩] ∧ plan.params = [⟨u8,⟨10⟩⟩] := ⟨rfl,rfl⟩

/-- A predecessor value in scope at both ends still needs a transfer slot. -/
theorem uncaptured_read_rejected :
    let env : EarlySSAEnv slice0 := LegacySSAEnv.empty.set sum.logical.root ⟨u8,.value ⟨9⟩⟩
    let b : EarlySSABlock slice0 := ⟨⟨1⟩,[],[],retByte 42,[]⟩
    ¬ LegacyEdgeTransfersEnv env ⟨b.id,[]⟩ b env := by
  intro env b transfer
  obtain ⟨i,v,rd,_,slot,_⟩ := transfer.2.2 sum.logical.root u8 (.value ⟨9⟩) (by rfl)
  change ([] : List (Sigma (LegacySSAValue EarlyTy)))[i]? = _ at slot
  simp at slot

/-- Two roots may name the same predecessor read. One incoming slot cannot bind both roots locally. -/
theorem aliased_capture_rejected :
    let bind (v : LegacySSAValue EarlyTy u8) : EarlySSAEnv slice0 :=
      (LegacySSAEnv.empty.set ⟨2⟩ ⟨u8,.value v⟩).set ⟨3⟩ ⟨u8,.value v⟩
    let b : EarlySSABlock slice0 := ⟨⟨1⟩,[⟨u8,⟨10⟩⟩],[],retByte 42,[]⟩
    ¬ LegacyEdgeCaptures (bind ⟨9⟩) (bind ⟨10⟩) (bind ⟨10⟩) ⟨⟨1⟩,[]⟩ ⟨b.id,[⟨u8,.value ⟨9⟩⟩]⟩ b := by
  intro bind b h
  obtain ⟨captured,_,args,all,_⟩ := h
  have len : captured.length = 1 := by simpa using congrArg List.length args
  obtain ⟨item,rfl⟩ := List.length_eq_one_iff.mp len
  have left := all ⟨2⟩ (by decide)
  have right := all ⟨3⟩ (by decide)
  have eq := (List.mem_singleton.mp left).trans (List.mem_singleton.mp right).symm
  exact (by decide : (⟨2⟩ : PlaceId) ≠ ⟨3⟩) eq

end SplitBlockChecks

end StageInterfaceControls.ConditionalEdges
