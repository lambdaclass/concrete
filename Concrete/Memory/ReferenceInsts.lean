import Concrete.Memory.ReferenceAvailable
import Concrete.Memory.ReferenceFunctions
import Concrete.Memory.ReferenceSegment
import Concrete.Memory.ReferencePlanFormation
import Concrete.Memory.ReferenceTermFormation
import Concrete.Memory.ReferenceInstructionFormation

namespace Concrete.Memory.ReferenceSSA
open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

private theorem plain_signature {slice : Slice} {ds t} {tys : List EarlyTy} {ty : EarlyTy} {addrs}
    (h : opcodeSignatureOk (sliceLanguage slice) ds t (.arithmetic (.plain .add)) tys ty addrs = true) :
    ∃ w, ty = .scalar (.int w) ∧ tys = [.scalar (.int w), .scalar (.int w)] := by
  obtain ⟨_,h⟩ := Bool.and_eq_true_iff.mp h
  obtain ⟨_,h⟩ := Bool.and_eq_true_iff.mp h
  cases tys with
  | nil => cases h
  | cons a xs =>
    cases xs with
    | nil => cases h
    | cons b xs =>
      cases xs with
      | cons => cases h
      | nil =>
        change ((isIntType (sliceLanguage slice) ty && decide (a = ty)) && decide (b = ty)) = true at h
        obtain ⟨h,hb⟩ := Bool.and_eq_true_iff.mp h
        obtain ⟨hint,ha⟩ := Bool.and_eq_true_iff.mp h
        have ha := of_decide_eq_true ha
        have hb := of_decide_eq_true hb
        subst a; subst b
        cases ty with
        | nominal => cases hint
        | scalar s => cases s <;> first | exact ⟨_,rfl,rfl⟩ | cases hint

private theorem not_malformed {slice : Slice} {ds t sigs ls} {inst : MemoryInst (EarlyLowering slice)}
    (formed : inst.formationFacts.check (sliceLanguage slice) ds t sigs ls = true)
    (res : inst.HasResidualAdd) : classifyResidualAdd inst ≠ .malformed res := by
  cases inst <;> try exact False.elim res
  rename_i code tys ty dst op args checks addresses
  cases code <;> try exact False.elim res
  rename_i machine
  cases machine <;> try exact False.elim res
  rename_i kind
  cases kind <;> try exact False.elim res
  obtain ⟨w,rfl,rfl⟩ := plain_signature (slice := slice) (tys := tys) (ty := ty) (addrs := addresses.map fun p => ⟨p.1,p.2.logical⟩) (ds := ds) (t := t) (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp formed).2).1
  cases args with | cons l rest =>
    cases rest with | cons r rest =>
      cases rest
      dsimp only [classifyResidualAdd]
      rw [dite_eq_left ((hasResidualOverflow_eq_true_iff checks).mpr res)]
      cases w <;> intro eq <;> cases eq

private theorem argFormation {slice : Slice} {ts} (xs : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) ts) :
    xs.formationOperands MemoryRead.formationOperand = xs.memoryReads.map (fun x => x.2.formationOperand) ∧
    xs.promotionPlaces = xs.memoryReads.flatMap (fun x => x.2.promotionPlaces) := by
  induction xs with
  | nil => exact ⟨rfl,rfl⟩
  | cons x xs ih => exact ⟨congrArg (_ :: ·) ih.1,congrArg (_ ++ ·) ih.2⟩

private theorem available_aggregate {slice : Slice} {cs} {env : EarlySSAEnv slice} {facts} (av : Available cs env facts)
    {ty : EarlyTy} (p : Place EarlyTy ty) (need : facts p.root ty)
    (aggregate : ((sliceLanguage slice).scalarType ty).isNone = true) :
    ∃ v, lookupTyped env p.root ty = some (.value v) := by
  obtain ⟨s,lookup⟩ := av.covers _ _ need
  cases s with
  | value v => exact ⟨v, lookupTyped_eq_some_iff.mpr lookup⟩
  | literal l =>
    have decoded := av.formed _ _ _ lookup
    obtain ⟨value,got⟩ := Option.isSome_iff_exists.mp decoded
    obtain ⟨scalar,hs⟩ := slice_literal_scalar (slice := slice) got
    simp [hs] at aggregate

private theorem step_total {slice : Slice} {cs : AList PlaceId StorageClass} {g : EarlyMemGraph slice}
    {plans fallback env facts} (av : Available cs env facts) (nd : (List.map Prod.fst cs).Nodup)
    (f : LocalFrame slice) (fe : f.env env)
    (classes : ∀ r t, (r,t) ∈ f.source → ∃ c, AList.lookup cs r = some c)
    (physical : ∀ r, AList.lookup cs r = some .materialized → (AList.lookup f.source r).isSome = true → (AList.lookup f.physical r).isSome = true)
    (origin : Origin) (inst : MemoryInst (EarlyLowering slice))
    (formed : inst.formationFacts.check (sliceLanguage slice) f.declarations f.target f.signatures f.source = true)
    (places : Classified cs inst.promotionPlaces) (place : ∀ p ∈ inst.promotionPlaces, f.place p.2)
    (ready : BindingEvent.Ready facts (inst.bindingEvents (sliceLanguage slice).operands.isCopy))
    (post : List (LocatedOp (MemoryInst (EarlyLowering slice)))) (ending : MemoryTerm (EarlyLowering slice))
    (ih : ∀ env' nr nb, Available cs env' (BindingEvent.after facts (inst.bindingEvents (sliceLanguage slice).operands.isCopy)) →
      f.env env' → ∃ seg, lowerInsts cs g plans fallback env' post ending nr nb = .ok seg ∧ f.segment seg) (nr nb : Nat) :
    ∃ seg, lowerInsts cs g plans fallback env (⟨origin,inst⟩ :: post) ending nr nb = .ok seg ∧ f.segment seg := by
  simp only [lowerInsts]
  cases hc : classifyResidualAdd inst with
  | malformed res => exact False.elim (not_malformed formed res hc)
  | residual t d l r op checks addrs res =>
    have ready' : BindingEvent.Ready facts ((l.bindingEvents ++ r.bindingEvents) ++ d.bindingWrites) := by
      simpa only [MemoryInst.bindingEvents,Args.bindingEvents_eq,Args.memoryReads,List.flatMap_cons,List.flatMap_nil,List.append_nil] using ready
    obtain ⟨readPair,_⟩ := (BindingEvent.ready_append ..).mp ready'
    obtain ⟨readyL,readyR⟩ := (BindingEvent.ready_append ..).mp readPair
    have operandPlaces : Classified cs (l.promotionPlaces ++ r.promotionPlaces) := by
      apply places.mono
      intro p h; apply List.mem_cons_of_mem
      apply List.mem_append_left; simpa [Args.promotionPlaces] using h
    obtain ⟨lops,x,n1,lok⟩ := lowerRead_total env facts origin l nr av.covers readyL
      (fun p h => operandPlaces.whole p (List.mem_append_left _ h))
    obtain ⟨rops,y,n2,rok⟩ := lowerRead_total env _ origin r n1 (av.after_read l).covers readyR
      (fun p h => operandPlaces.whole p (List.mem_append_right _ h))
    let c := continuationPlan cs env d ⟨n2⟩ (n2+2)
    have ok := places.place _ (.head _)
    have avail := ((av.after_read l).after_read r).continuation nd d ⟨n2⟩ (n2+2) ok.1
    have plL (p) (h : p ∈ l.promotionPlaces) := place p (.tail _ (List.mem_append_left _ (List.mem_append_left _ h)))
    have plR (p) (h : p ∈ r.promotionPlaces) := place p (.tail _ (List.mem_append_left _ (List.mem_append_right _ (List.mem_append_left _ h))))
    have lhsGood := f.lowerRead lok fe.1 (List.all_eq_true.mp (Bool.and_eq_true_iff.mp formed).1 _ (.tail _ (.head _))) plL
    have rhsGood := f.lowerRead rok fe.1 (List.all_eq_true.mp (Bool.and_eq_true_iff.mp formed).1 _ (.tail _ (.tail _ (.head _)))) plR
    have ⟨params,args,contEnv⟩ := f.continuation cs env d ⟨n2⟩ (n2+2) fe (place _ (.head _)).1
    have added := f.overflow origin t ⟨n2⟩ ⟨n2+1⟩ x y lhsGood.2 rhsGood.2
    obtain ⟨seg,tail,tailOk⟩ := ih c.env c.nextReg (nb+2) (by
      simpa only [MemoryInst.bindingEvents,Args.bindingEvents_eq,Args.memoryReads,List.flatMap_cons,List.flatMap_nil,List.append_nil,BindingEvent.after_append] using avail) contEnv
    simp only [bind,Except.bind,lok,rok]
    cases hst : d.storage with
    | virtual =>
      have path : d.logical.path = [] := ok.2 hst
      simp only [path,List.isEmpty_nil,Bool.not_true,Bool.false_eq_true,↓reduceIte,pure,Except.pure]
      erw [tail]
      exact ⟨_,rfl,f.splitSegment seg tailOk t origin n2 nb d cs env x y lhsGood.1 rhsGood.1 (stores := []) nofun added params args⟩
    | materialized =>
      simp only [pure,Except.pure]
      erw [tail]
      have written := f.store origin d.logical (.value ⟨n2+2⟩) ((place _ (.head _)).2 hst) rfl
      exact ⟨_,rfl,f.splitSegment seg tailOk t origin n2 nb d cs env x y lhsGood.1 rhsGood.1 written added params args⟩
  | other _ =>
    cases inst with
    | bind d r | assign d r =>
      obtain ⟨readReady,_⟩ := (BindingEvent.ready_append ..).mp ready
      obtain ⟨ops,v,n1,read⟩ := lowerRead_total env facts origin r nr av.covers readReady
        (fun p h => places.whole p (.tail _ h))
      have src := f.lowerRead read fe.1 (List.all_eq_true.mp (Bool.and_eq_true_iff.mp formed).1 _ (.head _)) (fun p h => place p (.tail _ h))
      have valid := src.2
      obtain ⟨stores,mid,write,available⟩ := lowerWrite_total (av.after_read r) origin d v (places.place _ (.head _)) valid
      have written := f.write (lowerWrite_sound write).1 fe (place _ (.head _)) valid
      obtain ⟨seg,tail,tailOk⟩ := ih mid n1 nb (by simpa only [MemoryInst.bindingEvents,BindingEvent.after_append] using available) written.2
      simp only [read,write,tail,bind,Except.bind,pure,Except.pure,Except.ok.injEq,exists_eq_left']
      exact f.prependOps tailOk (f.ops_append src.1 written.1) _
    | op d op args checks addresses =>
      obtain ⟨r,_⟩ := (BindingEvent.ready_append ..).mp ready
      rw [Args.bindingEvents_eq] at r
      obtain ⟨ops,vs,n1,read⟩ := lowerArgs_total env origin args nr facts av.covers r
        (fun p h => places.whole p (.tail _ (List.mem_append_left _ h)))
      obtain ⟨stores,mid,write,available⟩ := lowerWrite_total (av.after_reads args.memoryReads) origin d (.value ⟨n1⟩)
        (places.place _ (.head _)) rfl
      have rf : ∀ a ∈ args.memoryReads, a.2.formationOperand.check (sliceLanguage slice) f.source = true := by
        intro a ha
        apply List.all_eq_true.mp (Bool.and_eq_true_iff.mp formed).1
        apply List.mem_cons_of_mem
        rw [(argFormation args).1]
        exact List.mem_map_of_mem ha
      have pf : ∀ a ∈ args.memoryReads, ∀ p ∈ a.2.promotionPlaces, f.place p.2 := by
        intro a ha p hp
        apply place p (.tail _ (List.mem_append_left _ ?_))
        rw [(argFormation args).2]; exact List.mem_flatMap.mpr ⟨a,ha,hp⟩
      have src := f.operandLoads (lowerArgs_sound read) fe.1 rf pf
      have written := f.write (lowerWrite_sound write).1 fe (place _ (.head _)) rfl
      have produced := f.ordinaryOp origin ⟨n1⟩ op vs addresses formed (place _ (.head _)).1 src.2
      obtain ⟨seg,tail,tailOk⟩ := ih mid (n1+1) nb (by simpa only [MemoryInst.bindingEvents,Args.bindingEvents_eq,BindingEvent.after_append] using available) written.2
      simp only [read,write,tail,bind,Except.bind,pure,Except.pure,Except.ok.injEq,exists_eq_left']
      exact f.prependOps tailOk (f.ops_append (f.ops_append src.1 produced) written.1) _
    | addWithOverflow t d flag l r =>
      obtain ⟨ready,_⟩ := (BindingEvent.ready_append ..).mp ready
      obtain ⟨ready,_⟩ := (BindingEvent.ready_append ..).mp ready
      obtain ⟨rl,rr⟩ := (BindingEvent.ready_append ..).mp ready
      obtain ⟨lops,x,n1,lok⟩ := lowerRead_total env facts origin l nr av.covers rl
        (fun p h => places.whole p (.tail _ (.tail _ (List.mem_append_left _ h))))
      obtain ⟨rops,y,n2,rok⟩ := lowerRead_total env _ origin r n1 (av.after_read l).covers rr
        (fun p h => places.whole p (.tail _ (.tail _ (List.mem_append_right _ h))))
      obtain ⟨dops,mid,dok,avail⟩ := lowerWrite_total ((av.after_read l).after_read r) origin d (.value ⟨n2⟩)
        (places.place _ (.head _)) rfl
      obtain ⟨fops,last,fok,available⟩ := lowerWrite_total avail origin flag (.value ⟨n2+1⟩) (places.place _ (.tail _ (.head _))) rfl
      have lhsGood := f.lowerRead lok fe.1 (List.all_eq_true.mp (Bool.and_eq_true_iff.mp formed).1 _ (.head _))
        (fun p hp => place p (.tail _ (.tail _ (List.mem_append_left _ hp))))
      have rhsGood := f.lowerRead rok fe.1 (List.all_eq_true.mp (Bool.and_eq_true_iff.mp formed).1 _ (.tail _ (.head _)))
        (fun p hp => place p (.tail _ (.tail _ (List.mem_append_right _ hp))))
      have w1 := f.write (lowerWrite_sound dok).1 fe (place _ (.head _)) rfl
      have w2 := f.write (lowerWrite_sound fok).1 w1.2 (place _ (.tail _ (.head _))) rfl
      have added := f.overflow origin t ⟨n2⟩ ⟨n2+1⟩ x y lhsGood.2 rhsGood.2
      obtain ⟨seg,tail,tailOk⟩ := ih last (n2+2) nb (by simpa only [MemoryInst.bindingEvents,BindingEvent.after_append] using available) w2.2
      simp only [lok,rok,bind,Except.bind]
      erw [dok]
      dsimp only
      erw [fok]
      dsimp only
      rw [tail]
      exact ⟨_,rfl,f.prependOps tailOk (f.ops_append (f.ops_append (f.ops_append (f.ops_append lhsGood.1 rhsGood.1) added) w1.1) w2.1) _⟩
    | beginLifetime r =>
      obtain ⟨t,ht⟩ := Option.isSome_iff_exists.mp (Bool.and_eq_true_iff.mp formed).2
      obtain ⟨c,hc⟩ := classes r t (AList.lookup_mem ht)
      obtain ⟨seg,tail,tailOk⟩ := ih env nr nb av fe
      cases c with
      | virtual =>
        simp only [hc,tail,bind,Except.bind,pure,Except.pure,Except.ok.injEq,exists_eq_left']
        exact f.unchanged tailOk _
      | materialized =>
        have op := (f.lifetime (physical r hc (Bool.and_eq_true_iff.mp formed).2) origin).1
        simp only [hc,tail,bind,Except.bind,pure,Except.pure,Except.ok.injEq,exists_eq_left']
        exact f.prependOps tailOk op _
    | endLifetime r =>
      obtain ⟨t,ht⟩ := Option.isSome_iff_exists.mp (Bool.and_eq_true_iff.mp formed).2
      obtain ⟨c,hc⟩ := classes r t (AList.lookup_mem ht)
      obtain ⟨seg,tail,tailOk⟩ := ih _ nr nb (av.forget r) (f.forget_env fe r)
      cases c with
      | virtual =>
        simp only [hc,tail,bind,Except.bind,pure,Except.pure,Except.ok.injEq,exists_eq_left']
        exact f.unchanged tailOk _
      | materialized =>
        have op := (f.lifetime (physical r hc (Bool.and_eq_true_iff.mp formed).2) origin).2
        simp only [hc,tail,bind,Except.bind,pure,Except.pure,Except.ok.injEq,exists_eq_left']
        exact f.prependOps tailOk op _
    | call fn dst args checks =>
      obtain ⟨ready,_⟩ := (BindingEvent.ready_append ..).mp ready
      obtain ⟨ops,args',n1,read,types⟩ := lowerOperands_total env origin args nr facts av.covers ready
        (fun p h => places.whole p (List.mem_append_right _ h))
      have src := f.operandLoads (lowerOperands_sound read) fe.1
        (fun a ha => List.all_eq_true.mp (Bool.and_eq_true_iff.mp formed).1 _ (List.mem_append_left _ (List.mem_map_of_mem ha)))
        (fun a ha p hp => place p (List.mem_append_right _ (List.mem_flatMap.mpr ⟨a,ha,hp⟩)))
      cases dst with
      | none =>
        obtain ⟨seg,tail,tailOk⟩ := ih env n1 nb (by simpa [MemoryInst.bindingEvents] using av.after_reads args) fe
        have called := f.call origin fn none args' formed src.2 types.symm rfl nofun
        simp only [read,tail,bind,Except.bind,pure,Except.pure,List.append_nil,Except.ok.injEq,exists_eq_left']
        exact f.prependOps tailOk (f.ops_append src.1 called) _
      | some dst =>
        obtain ⟨ty,d⟩ := dst
        obtain ⟨stores,mid,write,available⟩ := lowerWrite_total (av.after_reads args) origin d (.value ⟨n1⟩)
          (places.place ⟨ty,d⟩ (.head _)) rfl
        have pd := place ⟨ty,d⟩ (.head _)
        have wr := f.write (lowerWrite_sound write).1 fe pd rfl
        obtain ⟨seg,tail,tailOk⟩ := ih mid (n1+1) nb (by simpa [MemoryInst.bindingEvents,BindingEvent.after_append] using available) wr.2
        have called := f.call origin fn (some ⟨ty,⟨n1⟩⟩) args' formed src.2 types.symm rfl (fun q h => List.mem_singleton.mp h ▸ pd.1)
        simp only [read,write,tail,bind,Except.bind,pure,Except.pure,Except.ok.injEq,exists_eq_left']
        exact f.prependOps tailOk (f.ops_append (f.ops_append src.1 called) wr.1) _
    | @destructure ty src ds =>
      let read : MemoryRead EarlyTy (EarlyLowering slice).literal _ :=
        if (sliceLanguage slice).operands.isCopy ty then .copy src else .move src
      have rr : BindingEvent.Ready facts read.bindingEvents := ((BindingEvent.ready_append ..).mp ready).1
      obtain ⟨bs,stores,mid,n1,write,available⟩ := lowerDestructureBindings_total (av.after_read read) origin ds nr
        (places.mono fun _ h => .tail _ h)
      obtain ⟨storesOk,envOk,fields,vs⟩ := f.writeBindings (lowerDestructureBindings_sound write).1 fe (fun b h => place b.2 (.tail _ (List.mem_map_of_mem h)))
      obtain ⟨seg,tail,tailOk⟩ := ih mid n1 nb (by simpa only [MemoryInst.bindingEvents,BindingEvent.after_append,read] using available) envOk
      obtain ⟨pl,cls⟩ := src
      cases cls with
      | materialized =>
        have op := f.destructure origin _ (.materialized pl) formed ((place _ (.head _)).2 rfl) fields vs
        simp only [write,tail,bind,Except.bind,pure,Except.pure,Except.ok.injEq,exists_eq_left']
        exact f.prependOps (f.prependOps tailOk storesOk seg.boundaryOrigins) op _
      | virtual =>
        have agg := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp formed).2).1).1
        have need : facts pl.root ty := by
          unfold read at rr; split at rr <;> exact (rr pl.root _).1 ⟨rfl,rfl⟩
        obtain ⟨reg,found⟩ := available_aggregate av pl need agg
        have path : pl.path = [] := (places.place _ (.head _)).2 rfl
        have op := f.destructure origin _ (.register reg) formed trivial fields vs
        simp only [path,List.isEmpty_nil,Bool.not_true,Bool.false_eq_true,↓reduceIte,found,write,tail,bind,Except.bind,pure,Except.pure,Except.ok.injEq,exists_eq_left']
        exact f.prependOps (f.prependOps tailOk storesOk seg.boundaryOrigins) op _

/-- Total lowering at every original block, including predecessorless components
and continuations created by checked arithmetic. -/
theorem regularSegments_formed {slice : Slice} {profile : Profile} {m : EarlyMem slice profile}
    (wf : m.HandoffWF (language := sliceLanguage slice)) {fn ls g} (hf : (fn,ls,g) ∈ m.functions)
    {b : EarlyMemBlock slice} (hb : b ∈ g.blocks.toList) (origin : Origin) (nr nb first : Nat) :
    ∃ seg, lowerInsts ((AList.lookup m.storage fn).getD []) g (computeBlockPlans g).1 (some origin)
        (makePlan g b first).1.env b.body b.ending nr nb = .ok seg ∧ (functionFrame m fn ls).segment seg := by
  let f := functionFrame m fn ls
  let cs := (AList.lookup m.storage fn).getD []
  have nd : (List.map Prod.fst cs).Nodup := by
    cases h : AList.lookup m.storage fn with
    | none => simp [cs,h]
    | some c => simpa [cs,h] using wf.tablesWF.2.2.2.2.1 fn c (AList.lookup_mem h)
  have declared (r t) (h : (r,t) ∈ ls) : ∃ c, AList.lookup cs r = some c := by
    obtain ⟨table,found,virt | mat⟩ := wf.layoutsMatch.1 fn ls g hf r t h
    · exact ⟨.virtual,by simpa [cs,found] using virt⟩
    · exact ⟨.materialized,by simpa [cs,found] using mat.1⟩
  have physical (r) (hr : AList.lookup cs r = some .materialized) (present : (AList.lookup ls r).isSome = true) :
      (AList.lookup f.physical r).isSome = true := by
    obtain ⟨t,h⟩ := Option.isSome_iff_exists.mp present
    have member : (r,t) ∈ f.physical := List.mem_filter.mpr ⟨AList.lookup_mem h,beq_iff_eq.mpr hr⟩
    obtain ⟨_,lookup⟩ := AList.lookup_isSome_of_mem member
    rw [lookup]; rfl
  let events (ops : List (LocatedOp (MemoryInst (EarlyLowering slice)))) : List (BindingEvent EarlyTy) :=
    ops.flatMap fun op => op.instruction.bindingEvents (sliceLanguage slice).operands.isCopy
  have total (ops : List (LocatedOp (MemoryInst (EarlyLowering slice)))) (inBody : ∀ o ∈ ops, o ∈ b.body)
      (env : EarlySSAEnv slice) (facts : Facts) (av : Available cs env facts) (he : f.env env)
      (read : BindingEvent.Ready facts (events ops))
      (term : TermReady g (BindingEvent.after facts (events ops)) b.ending) (next block : Nat) :
      ∃ seg, lowerInsts cs g (computeBlockPlans g).1 (some origin) env ops b.ending next block = .ok seg ∧ f.segment seg := by
    induction ops generalizing env facts next block with
    | nil =>
      obtain ⟨seg,done⟩ := lowerTerm_total wf hf hb origin env av term next block
      have h := f.lowerTerm done he
        (fun b hb p hp => functionFrame_place wf hf hb (List.mem_append_left _ (List.mem_append_left _ hp)))
        ((wf.promotion.1 _ hf _ hb).2.2)
        (fun p hp => functionFrame_place wf hf hb (List.mem_append_right _ hp))
      exact ⟨seg,done,h⟩
    | cons op post ih =>
      obtain ⟨inOrigin,inst⟩ := op
      have here := inBody _ (.head _)
      obtain ⟨one,more⟩ := (BindingEvent.ready_append ..).mp read
      change TermReady g (BindingEvent.after facts ((inst.bindingEvents (sliceLanguage slice).operands.isCopy : List (BindingEvent EarlyTy)) ++ events post)) b.ending at term
      rw [BindingEvent.after_append] at term
      have member {p} (h : p ∈ inst.promotionPlaces) : p ∈ MemoryBlock.promotionPlaces b :=
        List.mem_append_left _ (List.mem_append_right _ (List.mem_flatMap.mpr ⟨_, here, h⟩))
      have places : Classified cs inst.promotionPlaces :=
        ⟨fun p h => (wf.promotion.2.2.2.2.2 _ hf b hb p (member h)).1,
         fun p h => wf.promotion.2.2.2.1 _ hf b hb p (member h)⟩
      exact step_total av nd f he declared physical inOrigin inst ((wf.promotion.1 _ hf b hb).2.1 _ here)
        places (fun p h => functionFrame_place wf hf hb (List.mem_append_left _ (List.mem_append_right _ (List.mem_flatMap.mpr ⟨_,here,h⟩))))
        one post b.ending (fun e n k a formed => ih (fun op h => inBody op (.tail _ h)) e _ a formed more term n k) next block
  obtain ⟨ready,term⟩ := block_binding_ready (wf.promotion.2.2.1 _ hf) hb
  exact total b.body (fun _ => id) _ _
    ⟨makePlan_available wf hf hb first, makePlan_stored wf hf hb, makePlan_literalsFormed g b first⟩ (makePlan_envFormed wf hf hb first) ready term nr nb

theorem regularBodiesTotal {slice : Slice} {profile : Profile} {m : EarlyMem slice profile}
    (wf : m.HandoffWF (language := sliceLanguage slice)) : RegularBodiesTotal m := by
  intro fn ls g hf b hb origin nr nb first
  obtain ⟨seg,done,_⟩ := regularSegments_formed wf hf hb origin nr nb first
  exact ⟨seg,done⟩

end Concrete.Memory.ReferenceSSA
