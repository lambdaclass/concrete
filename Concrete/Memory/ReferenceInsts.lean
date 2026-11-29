import Concrete.Memory.ReferenceAvailable
import Concrete.Memory.ReferenceFunctions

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

private theorem read_literal_formed {slice : Slice} {env : EarlySSAEnv slice} {o ty next}
    {r : MemoryRead EarlyTy (EarlyLowering slice).literal ty} {ops v nr} {ls : LocalTypes EarlyTy}
    (done : lowerRead o env r next = .ok (ops,v,nr)) (formed : env.LiteralsFormed (language := sliceLanguage slice))
    (operand : r.formationOperand.check (sliceLanguage slice) ls = true) :
    v.formationOperand.check (sliceLanguage slice) [] = true := by
  cases (lowerRead_sound done .nil).images with | cons img _ => exact img.check formed operand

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
    {m : EarlyMem slice profile} {ls : LocalTypes EarlyTy} (classes : ∀ r t, (r,t) ∈ ls → ∃ c, AList.lookup cs r = some c)
    (origin : Origin) (inst : MemoryInst (EarlyLowering slice))
    (formed : inst.formationFacts.check (sliceLanguage slice) m.declarations profile.memoryTarget m.signatures ls = true)
    (places : Classified cs inst.promotionPlaces)
    (ready : BindingEvent.Ready facts (inst.bindingEvents (sliceLanguage slice).operands.isCopy))
    (post : List (LocatedOp (MemoryInst (EarlyLowering slice)))) (ending : MemoryTerm (EarlyLowering slice))
    (ih : ∀ env' nr nb, Available cs env' (BindingEvent.after facts (inst.bindingEvents (sliceLanguage slice).operands.isCopy)) →
      ∃ seg, lowerInsts cs g plans fallback env' post ending nr nb = .ok seg) (nr nb : Nat) :
    ∃ seg, lowerInsts cs g plans fallback env (⟨origin,inst⟩ :: post) ending nr nb = .ok seg := by
  simp only [lowerInsts]
  cases hc : classifyResidualAdd inst with
  | malformed res => exact False.elim (not_malformed formed res hc)
  | residual t d l r op checks addrs res =>
    have ready' : BindingEvent.Ready facts ((l.bindingEvents ++ r.bindingEvents) ++ d.bindingWrites) := by
      simpa only [MemoryInst.bindingEvents,Args.bindingEvents_eq,Args.memoryReads,List.flatMap_cons,List.flatMap_nil,List.append_nil] using ready
    obtain ⟨readPair,_⟩ := (BindingEvent.ready_append ..).mp ready'
    obtain ⟨readyL,readyR⟩ := (BindingEvent.ready_append ..).mp readPair
    have operandPlaces : Classified cs (l.promotionPlaces ++ r.promotionPlaces) := by
      intro p h; apply places p; apply List.mem_cons_of_mem
      apply List.mem_append_left; simpa [Args.promotionPlaces] using h
    obtain ⟨lops,x,n1,lok⟩ := lowerRead_total env facts origin l nr av.covers readyL
      (fun p h => operandPlaces.whole p (List.mem_append_left _ h))
    obtain ⟨rops,y,n2,rok⟩ := lowerRead_total env _ origin r n1 (av.after_read l).covers readyR
      (fun p h => operandPlaces.whole p (List.mem_append_right _ h))
    let c := continuationPlan cs env d ⟨n2⟩ (n2+2)
    have ok := places _ (.head _)
    have avail := ((av.after_read l).after_read r).continuation nd d ⟨n2⟩ (n2+2) ok.1
    obtain ⟨seg,tail⟩ := ih c.env c.nextReg (nb+2) (by
      simpa only [MemoryInst.bindingEvents,Args.bindingEvents_eq,Args.memoryReads,List.flatMap_cons,List.flatMap_nil,List.append_nil,BindingEvent.after_append] using avail)
    simp only [bind,Except.bind,lok,rok]
    cases hst : d.storage with
    | virtual =>
      have path : d.logical.path = [] := ok.2 hst
      simp only [path,List.isEmpty_nil,Bool.not_true,Bool.false_eq_true,↓reduceIte,pure,Except.pure]
      erw [tail]
      exact ⟨_,rfl⟩
    | materialized =>
      simp only [pure,Except.pure]
      erw [tail]
      exact ⟨_,rfl⟩
  | other _ =>
    cases inst with
    | bind d r | assign d r =>
      obtain ⟨readReady,_⟩ := (BindingEvent.ready_append ..).mp ready
      obtain ⟨ops,v,n1,read⟩ := lowerRead_total env facts origin r nr av.covers readReady
        (fun p h => places.whole p (.tail _ h))
      have valid := read_literal_formed read av.formed
        (List.all_eq_true.mp (Bool.and_eq_true_iff.mp formed).1 _ (.head _))
      obtain ⟨stores,mid,write,available⟩ := lowerWrite_total (av.after_read r) origin d v (places _ (.head _)) valid
      obtain ⟨seg,tail⟩ := ih mid n1 nb (by simpa only [MemoryInst.bindingEvents,BindingEvent.after_append] using available)
      simp [read,write,tail,bind,Except.bind,pure,Except.pure]
    | op d _ args checks addresses =>
      obtain ⟨r,_⟩ := (BindingEvent.ready_append ..).mp ready
      rw [Args.bindingEvents_eq] at r
      obtain ⟨ops,vs,n1,read⟩ := lowerArgs_total env origin args nr facts av.covers r
        (fun p h => places.whole p (.tail _ (List.mem_append_left _ h)))
      obtain ⟨stores,mid,write,available⟩ := lowerWrite_total (av.after_reads args.memoryReads) origin d (.value ⟨n1⟩)
        (places _ (.head _)) rfl
      obtain ⟨seg,tail⟩ := ih mid (n1+1) nb (by simpa only [MemoryInst.bindingEvents,Args.bindingEvents_eq,BindingEvent.after_append] using available)
      simp [read,write,tail,bind,Except.bind,pure,Except.pure]
    | addWithOverflow t d f l r =>
      obtain ⟨ready,_⟩ := (BindingEvent.ready_append ..).mp ready
      obtain ⟨ready,_⟩ := (BindingEvent.ready_append ..).mp ready
      obtain ⟨rl,rr⟩ := (BindingEvent.ready_append ..).mp ready
      obtain ⟨lops,x,n1,lok⟩ := lowerRead_total env facts origin l nr av.covers rl
        (fun p h => places.whole p (.tail _ (.tail _ (List.mem_append_left _ h))))
      obtain ⟨rops,y,n2,rok⟩ := lowerRead_total env _ origin r n1 (av.after_read l).covers rr
        (fun p h => places.whole p (.tail _ (.tail _ (List.mem_append_right _ h))))
      obtain ⟨dops,mid,dok,avail⟩ := lowerWrite_total ((av.after_read l).after_read r) origin d (.value ⟨n2⟩)
        (places _ (.head _)) rfl
      obtain ⟨fops,last,fok,available⟩ := lowerWrite_total avail origin f (.value ⟨n2+1⟩) (places _ (.tail _ (.head _))) rfl
      obtain ⟨seg,tail⟩ := ih last (n2+2) nb (by simpa only [MemoryInst.bindingEvents,BindingEvent.after_append] using available)
      simp only [lok,rok,bind,Except.bind]
      erw [dok]
      dsimp only
      erw [fok]
      dsimp only
      rw [tail]
      exact ⟨_,rfl⟩
    | beginLifetime r =>
      obtain ⟨t,ht⟩ := Option.isSome_iff_exists.mp (Bool.and_eq_true_iff.mp formed).2
      obtain ⟨c,hc⟩ := classes r t (AList.lookup_mem ht)
      obtain ⟨seg,tail⟩ := ih env nr nb av
      cases c <;> simp [hc,tail,bind,Except.bind,pure,Except.pure]
    | endLifetime r =>
      obtain ⟨t,ht⟩ := Option.isSome_iff_exists.mp (Bool.and_eq_true_iff.mp formed).2
      obtain ⟨c,hc⟩ := classes r t (AList.lookup_mem ht)
      obtain ⟨seg,tail⟩ := ih _ nr nb (av.forget r)
      cases c <;> simp [hc,tail,bind,Except.bind,pure,Except.pure]
    | call fn dst args checks =>
      obtain ⟨ready,_⟩ := (BindingEvent.ready_append ..).mp ready
      obtain ⟨ops,args',n1,read,_⟩ := lowerOperands_total env origin args nr facts av.covers ready
        (fun p h => places.whole p (List.mem_append_right _ h))
      cases dst with
      | none =>
        obtain ⟨seg,tail⟩ := ih env n1 nb (by simpa [MemoryInst.bindingEvents] using av.after_reads args)
        simp [read,tail,bind,Except.bind,pure,Except.pure]
      | some dst =>
        obtain ⟨ty,d⟩ := dst
        obtain ⟨stores,mid,write,available⟩ := lowerWrite_total (av.after_reads args) origin d (.value ⟨n1⟩)
          (places ⟨ty,d⟩ (.head _)) rfl
        obtain ⟨seg,tail⟩ := ih mid (n1+1) nb (by simpa [MemoryInst.bindingEvents,BindingEvent.after_append] using available)
        simp [read,write,tail,bind,Except.bind,pure,Except.pure]
    | @destructure ty src ds =>
      let read : MemoryRead EarlyTy (EarlyLowering slice).literal _ :=
        if (sliceLanguage slice).operands.isCopy ty then .copy src else .move src
      have rr : BindingEvent.Ready facts read.bindingEvents := ((BindingEvent.ready_append ..).mp ready).1
      obtain ⟨bs,stores,mid,n1,write,available⟩ := lowerDestructureBindings_total (av.after_read read) origin ds nr
        (fun p h => places p (.tail _ h))
      obtain ⟨seg,tail⟩ := ih mid n1 nb (by simpa only [MemoryInst.bindingEvents,BindingEvent.after_append,read] using available)
      obtain ⟨pl,cls⟩ := src
      cases cls with
      | materialized => simp [write,tail,bind,Except.bind,pure,Except.pure]
      | virtual =>
        have agg := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp formed).2).1).1
        have need : facts pl.root ty := by
          unfold read at rr; split at rr <;> exact (rr pl.root _).1 ⟨rfl,rfl⟩
        obtain ⟨reg,found⟩ := available_aggregate av pl need agg
        have path : pl.path = [] := (places _ (.head _)).2 rfl
        simp [path,found,write,tail,bind,Except.bind,pure,Except.pure]

/-- Total lowering at every original block, including predecessorless components
and continuations created by checked arithmetic. -/
theorem regularBodiesTotal {slice : Slice} {m : EarlyMem slice profile}
    (wf : m.HandoffWF (language := sliceLanguage slice)) : RegularBodiesTotal m := by
  intro fn ls g hf b hb origin nr nb first
  let cs := (AList.lookup m.storage fn).getD []
  have nd : (List.map Prod.fst cs).Nodup := by
    cases h : AList.lookup m.storage fn with
    | none => simp [cs,h]
    | some c => simpa [cs,h] using wf.tablesWF.2.2.2.2.1 fn c (AList.lookup_mem h)
  have declared (r t) (h : (r,t) ∈ ls) : ∃ c, AList.lookup cs r = some c := by
    obtain ⟨table,found,virt | mat⟩ := wf.layoutsMatch.1 fn ls g hf r t h
    · exact ⟨.virtual,by simpa [cs,found] using virt⟩
    · exact ⟨.materialized,by simpa [cs,found] using mat.1⟩
  let events (ops : List (LocatedOp (MemoryInst (EarlyLowering slice)))) : List (BindingEvent EarlyTy) :=
    ops.flatMap fun op => op.instruction.bindingEvents (sliceLanguage slice).operands.isCopy
  have total (ops : List (LocatedOp (MemoryInst (EarlyLowering slice)))) (inBody : ∀ o ∈ ops, o ∈ b.body)
      (env : EarlySSAEnv slice) (facts : Facts) (av : Available cs env facts)
      (read : BindingEvent.Ready facts (events ops))
      (term : TermReady g (BindingEvent.after facts (events ops)) b.ending) (next block : Nat) :
      ∃ seg, lowerInsts cs g (computeBlockPlans g).1 (some origin) env ops b.ending next block = .ok seg := by
    induction ops generalizing env facts next block with
    | nil =>
      obtain ⟨ins,ending,last,done⟩ := lowerTerm_total wf hf hb origin env facts av.covers term next
      simp [lowerInsts,done,bind,Except.bind,pure,Except.pure]
    | cons op post ih =>
      obtain ⟨inOrigin,inst⟩ := op
      have here := inBody _ (.head _)
      obtain ⟨one,more⟩ := (BindingEvent.ready_append ..).mp read
      change TermReady g (BindingEvent.after facts ((inst.bindingEvents (sliceLanguage slice).operands.isCopy : List (BindingEvent EarlyTy)) ++ events post)) b.ending at term
      rw [BindingEvent.after_append] at term
      have places : Classified cs inst.promotionPlaces := by
        intro p h
        have pIn : p ∈ MemoryBlock.promotionPlaces b :=
          List.mem_append_left _ (List.mem_append_right _ (List.mem_flatMap.mpr ⟨_,here,h⟩))
        have flags := wf.2.2.2.2 _ hf b hb p pIn
        exact ⟨flags.1,flags.2.1⟩
      exact step_total av nd (m := m) declared inOrigin inst ((wf.2.1 _ hf b hb).2.1 _ here)
        places one post b.ending (fun e n k a => ih (fun op h => inBody op (.tail _ h)) e _ a more term n k) next block
  obtain ⟨ready,term⟩ := block_binding_ready (wf.2.2.2.1 _ hf) hb
  exact total b.body (fun _ => id) _ _
    ⟨makePlan_available wf hf hb first, makePlan_stored wf hf hb, makePlan_literalsFormed g b first⟩ ready term nr nb

end Concrete.Memory.ReferenceSSA
