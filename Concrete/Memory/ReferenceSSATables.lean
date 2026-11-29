import Concrete.Memory.ReferenceSSA
import ConcreteSpec.Proofs.Basics

namespace Concrete.Memory.ReferenceSSA
open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

/-- Physical locals retain their source order when virtual slots leave the frame. -/
def physicalLocals (storage : AList FnId (AList PlaceId StorageClass)) (fn : FnId) (ls : LocalTypes EarlyTy) :=
  ls.filter fun p => AList.lookup ((AList.lookup storage fn).getD []) p.1 == some .materialized

theorem physicalLocals_formed {slice : Slice} {profile : Profile} {m : EarlyMem slice profile}
    (wf : m.HandoffWF (language := EarlyLang slice)) {fn ls g} (hm : (fn,ls,g) ∈ m.functions) :
    (List.map Prod.fst (physicalLocals m.storage fn ls)).Nodup ∧
    ∀ p ∈ physicalLocals m.storage fn ls, typeValid (EarlyLang slice) m.declarations profile.memoryTarget p.2 = true := by
  refine ⟨(wf.tablesWF.2.2.2.2.2.2 _ _ _ hm).1.sublist ((List.filter_sublist ..).map Prod.fst), ?_⟩
  intro p hp
  obtain ⟨old, mat⟩ := List.mem_filter.mp hp
  obtain ⟨classes, hc, virt | ⟨_, _, _, _, _, actual⟩⟩ := wf.layoutsMatch.1 fn ls g hm p.1 p.2 old
  · simp [hc, virt] at mat
  · simp [typeValid, actual]

theorem lowerFunction_tables {slice : Slice} {storage fallback} {src dst}
    (run : lowerFunction (slice := slice) storage fallback src = .ok dst) :
    dst.1 = src.1 ∧ dst.2.1 = physicalLocals storage src.1 src.2.1 := by
  obtain ⟨fn, ls, g⟩ := src
  simp only [lowerFunction, bind, Except.bind, pure, Except.pure] at run
  split at run <;> split at run <;> try contradiction
  all_goals cases run; exact ⟨rfl, rfl⟩

private theorem functions_correspond {slice : Slice} {storage fallback} {sources targets}
    (run : lowerFunctions (slice := slice) storage fallback sources = .ok targets) :
    List.map Prod.fst targets = List.map Prod.fst sources ∧
    (∀ s ∈ sources, ∃ t ∈ targets, lowerFunction storage fallback s = .ok t) ∧
    (∀ t ∈ targets, ∃ s ∈ sources, lowerFunction storage fallback s = .ok t) := by
  induction sources generalizing targets with
  | nil =>
    cases run
    exact ⟨rfl, (fun _ h => nomatch h), (fun _ h => nomatch h)⟩
  | cons s tail ih =>
    simp only [lowerFunctions, bind, Except.bind, pure, Except.pure] at run
    cases hs : lowerFunction storage fallback s with
    | error e => simp [hs] at run
    | ok t =>
      cases ht : lowerFunctions storage fallback tail with
      | error e => simp [hs, ht] at run
      | ok rest =>
        simp only [hs, ht, Except.ok.injEq] at run
        subst targets
        obtain ⟨keys, fwd, bwd⟩ := ih ht
        refine ⟨by simp only [List.map_cons, (lowerFunction_tables hs).1, keys], ?_, ?_⟩
        · intro src hm
          rcases List.mem_cons.mp hm with rfl | h
          · exact ⟨_, .head _, hs⟩
          · obtain ⟨dst, hdst, eq⟩ := fwd src h
            exact ⟨dst, .tail _ hdst, eq⟩
        · intro dst hm
          rcases List.mem_cons.mp hm with rfl | h
          · exact ⟨_, .head _, hs⟩
          · obtain ⟨src, hsrc, eq⟩ := bwd dst h
            exact ⟨src, .tail _ hsrc, eq⟩

theorem lowerFunctions_keys {slice : Slice} {storage fallback} {sources targets}
    (run : lowerFunctions (slice := slice) storage fallback sources = .ok targets) :
    List.map Prod.fst targets = List.map Prod.fst sources := (functions_correspond run).1

theorem lowerFunctions_forward {slice : Slice} {storage fallback} {sources targets}
    (run : lowerFunctions (slice := slice) storage fallback sources = .ok targets) :
    ∀ s ∈ sources, ∃ t ∈ targets, lowerFunction storage fallback s = .ok t := (functions_correspond run).2.1

theorem lowerFunctions_backward {slice : Slice} {storage fallback} {sources targets}
    (run : lowerFunctions (slice := slice) storage fallback sources = .ok targets) :
    ∀ t ∈ targets, ∃ s ∈ sources, lowerFunction storage fallback s = .ok t := (functions_correspond run).2.2

/-- The register graph changes code and locals. The global tables are copied,
with the source mutability list filtered by the same storage classification. -/
def candidate {slice : Slice} {profile : Profile} (m : EarlyMem slice profile)
    (functions : AList FnId (LocalTypes EarlyTy × EarlySSAGraph slice)) : EarlySSA slice profile :=
  ⟨m.project, m.entry, m.signatures, functions, m.layouts, m.materializedMutableLocals, m.declarations⟩

theorem candidate_registerFormation {slice : Slice} {profile : Profile} {m : EarlyMem slice profile}
    (wf : m.HandoffWF (language := EarlyLang slice)) {functions}
    (run : lowerFunctions m.storage m.origins.head? m.functions = .ok functions)
    (formed : ∀ r ∈ (RegisterIR.ssa (candidate m functions)).normalize.functions,
      FunctionRegisterFormed (EarlyLang slice) (RegisterIR.ssa (candidate m functions)).normalize r.1 r.2.1 r.2.2) :
    (candidate m functions).RegisterFormation (language := EarlyLang slice) := by
  let prog := (RegisterIR.ssa (candidate m functions)).normalize
  have keys : List.map Prod.fst prog.functions = List.map Prod.fst m.functions := by
    simpa only [prog, RegisterIR.normalize, candidate, List.map_map, Function.comp_def] using lowerFunctions_keys run
  have fnUnique := keys ▸ wf.tablesWF.1
  have normMem {t} (ht : t ∈ functions) : ∃ g, (t.1, t.2.1, g) ∈ prog.functions :=
    ⟨_, List.mem_map.mpr ⟨t,ht,rfl⟩⟩
  have mutKeys : List.map Prod.fst prog.mutableLocals = List.map Prod.fst m.mutableLocals := by
    simp only [prog, RegisterIR.normalize, candidate, Memory.materializedMutableLocals, List.map_map, Function.comp_def]
  refine ⟨fnUnique, wf.tablesWF.2.1, wf.tablesWF.2.2.2.1, mutKeys ▸ wf.mutableLocalsWF.1,
    wf.declarationsWF.1, ?_, ?_, ?_, ?_, ?_, formed⟩
  · obtain ⟨⟨_, data⟩, hm, eq⟩ := List.mem_map.mp (keys ▸ wf.entry_mem)
    obtain ⟨_, found⟩ := AList.lookup_isSome_of_mem hm
    change (AList.lookup prog.functions m.entry).isSome = true
    change _ = m.entry at eq
    rw [← eq, found]
    rfl
  · change TablesFormed _ _ _ _ (List.map Prod.fst prog.functions) _
    rw [keys]
    exact wf.tablesFormed
  · intro r hr p hp
    obtain ⟨t, ht, rfl⟩ := List.mem_map.mp hr
    obtain ⟨src, hm, hrun⟩ := lowerFunctions_backward run t ht
    obtain ⟨hfn, hls⟩ := lowerFunction_tables hrun
    change p ∈ t.2.1 at hp
    rw [hls] at hp
    obtain ⟨old, mat⟩ := List.mem_filter.mp hp
    obtain ⟨classes, hc, virt | ⟨_, slots, l, hs, hpl, actual⟩⟩ :=
      wf.layoutsMatch.1 src.1 src.2.1 src.2.2 hm p.1 p.2 old
    · simp [hc, virt] at mat
    · exact ⟨slots, l, hfn ▸ hs, hpl, actual, wf.layoutsWF _ (AList.lookup_mem hs) _ (AList.lookup_mem hpl)⟩
  · intro tab ht
    refine ⟨wf.tablesWF.2.2.2.2.2.1 tab.1 tab.2 ht, ?_⟩
    obtain ⟨src, hm, hfn⟩ := List.mem_map.mp (wf.tablesFormed.layoutOwners tab.1 (List.mem_map_of_mem ht))
    obtain ⟨sfn, sls, sg⟩ := src
    obtain ⟨t, htar, hrun⟩ := lowerFunctions_forward run (sfn, sls, sg) hm
    obtain ⟨key, filtered⟩ := lowerFunction_tables hrun
    obtain ⟨g, hg⟩ := normMem htar
    have eqKey := key.trans hfn
    refine ⟨_, _, eqKey ▸ AList.lookup_of_mem fnUnique hg, ?_⟩
    intro slot hs
    obtain ⟨ls, mg, ty, cl, hsfn, hl, hcl, hmat, actual⟩ := wf.layoutsMatch.2 tab.1 tab.2 slot.1 slot.2 ht hs
    change sfn = tab.1 at hfn
    have same : some (ls, mg) = some (sls, sg) := (AList.lookup_of_mem wf.tablesWF.1 hsfn).symm.trans (hfn ▸ AList.lookup_of_mem wf.tablesWF.1 hm)
    cases Option.some.inj same
    have u := (wf.tablesWF.2.2.2.2.2.2 _ _ _ hsfn).1
    have filteredUnique : (List.map Prod.fst t.2.1).Nodup := by
      rw [filtered]
      exact u.sublist ((List.filter_sublist ..).map Prod.fst)
    have kept : (slot.1, ty) ∈ t.2.1 := by
      rw [filtered]
      exact List.mem_filter.mpr ⟨hl, by simp [hfn, hcl, hmat]⟩
    exact ⟨ty, AList.lookup_of_mem filteredUnique kept, actual, wf.layoutsWF tab ht slot hs⟩
  · intro dst hd
    obtain ⟨src, hm, eq⟩ := List.mem_map.mp hd
    subst dst
    obtain ⟨ls,g,hfn,decl⟩ := wf.mutableLocalsWF.2 src.1 src.2 hm
    obtain ⟨t, ht, hrun⟩ := lowerFunctions_forward run (src.1,ls,g) hfn
    obtain ⟨key, filtered⟩ := lowerFunction_tables hrun
    obtain ⟨g', hg⟩ := normMem ht
    refine ⟨_, _, key ▸ AList.lookup_of_mem fnUnique hg, ?_⟩
    intro root hr
    obtain ⟨old, mat⟩ := List.mem_filter.mp hr
    obtain ⟨ty,hp⟩ := decl root old
    have kept : (root,ty) ∈ t.2.1 := by
      rw [filtered]
      exact List.mem_filter.mpr ⟨hp, mat⟩
    obtain ⟨_, lookup⟩ := AList.lookup_isSome_of_mem kept
    exact Option.isSome_iff_exists.mpr ⟨_, lookup⟩

end Concrete.Memory.ReferenceSSA
