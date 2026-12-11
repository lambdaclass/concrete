import Concrete.Memory.ReferenceSSAAnalysis
import Concrete.Memory.Lowering
import Concrete.Memory.Refinement
open Concrete Concrete.Memory Concrete.Interfaces Concrete.Contracts ConcreteSpec.Transition ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA
set_option maxRecDepth 8000
set_option maxHeartbeats 4000000
namespace StageInterfaceControls.EntryReentry

/-- A call enters a helper whose only reachable edge writes 7 back to its own materialized entry parameter. -/
abbrev profile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩
abbrev low := EarlyLowering slice0
abbrev L := sliceLanguage slice0
abbrev base := bindReturnControl slice0
abbrev origin := base.functions[0].2.2.blocks[0].body[0].origin
abbrev u8 := EarlyTy.scalar (.int .u8)
abbrev uT := EarlyTy.scalar (.int .u8)
abbrev helper : FnId := { base.entry with name := ⟨"helper"⟩ }
abbrev uLit : low.literal uT := ⟨[7]⟩
abbrev residual : OperationCheck := ⟨0, .overflow, .residual⟩
abbrev checked (root : PlaceId) : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) (⟨⟨root,[]⟩,.virtual⟩ : MemoryPlace EarlyTy u8) ()
    (.cons (.literal ⟨[1]⟩) (.cons (.literal ⟨[2]⟩) .nil)) [residual] []
abbrev p : MemoryPlace EarlyTy uT := ⟨⟨⟨0⟩,[]⟩,.materialized⟩
def m0 : EarlyMemBlock slice0 :=
  ⟨⟨0⟩, [], [⟨origin, .call helper none [⟨uT, .literal uLit⟩]⟩], .ret (some ⟨u8, .literal ⟨[42]⟩⟩), []⟩
def m1 : EarlyMemBlock slice0 :=
  ⟨⟨1⟩, [], [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, checked ⟨0⟩⟩], .ret (some ⟨u8, .literal ⟨[42]⟩⟩), []⟩
def h0 : EarlyMemBlock slice0 := ⟨⟨0⟩, [⟨uT, p⟩], [], .jump ⟨⟨0⟩, [⟨uT, .literal uLit⟩]⟩, []⟩
def h1 : EarlyMemBlock slice0 :=
  ⟨⟨1⟩, [], [⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, checked ⟨1⟩⟩], .ret none, []⟩
def mg : EarlyMemGraph slice0 := ⟨⟨0⟩, #[m0, m1]⟩
def hg : EarlyMemGraph slice0 := ⟨⟨0⟩, #[h0, h1]⟩
def src : EarlyMem slice0 profile := {
  project := base.project, entry := base.entry, declarations := base.declarations
  signatures := [(base.entry, ⟨[], some u8⟩), (helper, ⟨[uT], none⟩)]
  functions := [(base.entry, [(⟨0⟩, u8)], mg), (helper, [(⟨0⟩, uT), (⟨1⟩, u8)], hg)]
  storage := [(base.entry, [(⟨0⟩, .virtual)]), (helper, [(⟨0⟩, .materialized), (⟨1⟩, .virtual)])]
  layouts := [(base.entry, []), (helper, [(⟨0⟩, ⟨1, 1, .nil⟩)])]
  mutableLocals := [(helper, [⟨0⟩])]}

def workFixture (limit : Nat) : EarlyMem slice0 { profile with maxSSAWork := limit } :=
  { project := src.project, entry := src.entry, declarations := src.declarations
    signatures := src.signatures, functions := src.functions, storage := src.storage
    layouts := src.layouts, mutableLocals := src.mutableLocals }

theorem admitted : src.HandoffWF (language := L) := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

abbrev S := MemoryRegisters L profile
abbrev sem := Interfaces.Memory.Execution (lang := low) (language := L) (profile := profile)
abbrev seven : EarlyValue := .scalar (.int .u8 7)
def s0 : S := ⟨⟨base.entry,⟨0⟩,0,[],[],[],[],[],[],[]⟩,Mem.Memory.empty,[],[],{},0,false⟩
def arrived : S := {s0 with frame := helper, callers := [⟨s0.advance.toMemoryFrame, none⟩]}
def rng (sp : AddrSpace) (b : Nat) : Hybrid.Range := ⟨⟨sp,b,some ⟨0⟩⟩,1,1⟩
def started (sp : AddrSpace) (b : Nat) : S := {arrived with
  live := [p.logical.root], materialized := [(p.logical.root, rng sp b)],
  bytes := ⟨[(⟨0⟩, Mem.candidate sp b 1 1)], 1⟩}
def E (sp : AddrSpace) (b : Nat) : S := {started sp b with
  initialized := [p.logical.root],
  bytes := ⟨[(⟨0⟩, {Mem.candidate sp b 1 1 with bytes := [.init 7 none]})], 1⟩}

theorem initial_is : sem.initial src s0 := by with_unfolding_all rfl

theorem store_at (sp b) (blk : List Mem.MByte) (h : blk.length = 1) :
    Mem.Memory.store profile.memoryTarget ⟨[(⟨0⟩, {Mem.candidate sp b 1 1 with bytes := blk})], 1⟩ ⟨sp, b + 0, some ⟨0⟩⟩ [.init 7 none] 1
      = some ⟨[(⟨0⟩, {Mem.candidate sp b 1 1 with bytes := [.init 7 none]})], 1⟩ := by
  match blk, h with
  | [_], _ => simp [Mem.Memory.store, Mem.Memory.access, Mem.Memory.block, Mem.Memory.modify, Mem.candidate, AList.lookup, AList.update, Nat.mod_one]

/-- One materialized write of 7 into the single byte slot, from any prior byte. -/
theorem write_slot (m : EarlyMem slice0 profile) (sp b) (st : S) (blk : List Mem.MByte) (hblk : blk.length = 1)
    (hlive : st.live.contains ⟨0⟩ = true) (hmay : m.mayInitialize (language := L) st p = true)
    {O} (hO : m.authorizeWrite (language := L) st p = some O)
    (hzero : m.zeroRoot (language := L) (Interfaces.Memory.markWritten st p O).frame ⟨0⟩ = false)
    (hrange : m.rangeAt (language := L) (Interfaces.Memory.markWritten st p O) p.logical = some (rng sp b))
    (hbytes : (Interfaces.Memory.markWritten st p O).bytes = ⟨[(⟨0⟩, {Mem.candidate sp b 1 1 with bytes := blk})], 1⟩) :
    m.writeValue (language := L) st p seven =
      some {Interfaces.Memory.markWritten st p O with
        bytes := ⟨[(⟨0⟩, {Mem.candidate sp b 1 1 with bytes := [.init 7 none]})], 1⟩} := by
  have hruns : Interfaces.Memory.byteRuns (language := L) profile.memoryTarget uT seven = some [(0, [.init 7 none])] := by
    with_unfolding_all rfl
  have hstore : Interfaces.Memory.storeRuns profile.memoryTarget profile.memoryTarget.addressCeiling (rng sp b)
      [(0, [.init 7 none])] (Interfaces.Memory.markWritten st p O).bytes =
      some ⟨[(⟨0⟩, {Mem.candidate sp b 1 1 with bytes := [.init 7 none]})], 1⟩ := by
    rw [hbytes]
    simp only [Interfaces.Memory.storeRuns, List.foldlM, rng, Interfaces.Memory.atOffset]
    simp only [List.length_singleton, Nat.zero_add, Nat.le_refl, ite_true, bind, Option.bind]
    rw [store_at sp b blk hblk]
    rfl
  unfold Interfaces.Memory.writeValue
  simp only [hlive, hmay, hO, Bool.not_true, Bool.or_false, Bool.false_eq_true, ite_false]
  change (if m.zeroRoot (language := L) (Interfaces.Memory.markWritten st p O).frame ⟨0⟩ = true then _ else _) = _
  rw [hzero]
  simp only [Bool.false_eq_true, ite_false]
  change (do let range ← m.rangeAt (language := L) (Interfaces.Memory.markWritten st p O) p.logical; _) = _
  rw [hrange]
  simp only [bind, Option.bind, hruns, hstore]
  rfl
theorem write_first (sp b) : src.writeValue (language := L) (started sp b) p seven = some (E sp b) := by
  obtain ⟨O, hO⟩ : ∃ O, src.authorizeWrite (language := L) (started sp b) p = some O := ⟨_, by with_unfolding_all rfl⟩
  rw [write_slot src sp b (started sp b) [.uninit] rfl rfl (by with_unfolding_all rfl) hO
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)]
  revert hO
  with_unfolding_all exact fun hO => by cases (Option.some.inj ((by rfl : _ = _).symm.trans hO)); rfl

theorem write_again (sp b) : src.writeValue (language := L) (E sp b) p seven = some (E sp b) := by
  obtain ⟨O, hO⟩ : ∃ O, src.authorizeWrite (language := L) (E sp b) p = some O := ⟨_, by with_unfolding_all rfl⟩
  rw [write_slot src sp b (E sp b) [.init 7 none] rfl rfl (by with_unfolding_all rfl) hO
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)]
  revert hO
  with_unfolding_all exact fun hO => by cases (Option.some.inj ((by rfl : _ = _).symm.trans hO)); rfl

theorem bytes_load (sp b) : (E sp b).bytes.load profile.memoryTarget ⟨sp, b, some ⟨0⟩⟩ 1 1 = some [.init 7 none] := by
  simp [E, Mem.Memory.load, Mem.Memory.access, Mem.Memory.block, Mem.candidate, AList.lookup, Nat.mod_one]

theorem bytes_load0 (sp b) : (E sp b).bytes.load profile.memoryTarget ⟨sp, b + 0, some ⟨0⟩⟩ 1 1 = some [.init 7 none] :=
  bytes_load sp b

theorem load_E (sp b) : src.loadValue (language := L) (E sp b) p = some seven := by
  have hm : src.loadMaterialized (language := L) (E sp b) p profile.memoryTarget = some seven := by
    unfold Interfaces.Memory.loadMaterialized
    have hr : src.rangeAt (language := L) (E sp b) p.logical = some (rng sp b) := by with_unfolding_all rfl
    rw [hr]
    simp only [Option.bind, rng, bytes_load]
    with_unfolding_all rfl
  unfold Interfaces.Memory.loadValue Interfaces.Memory.loadBacking
  have h1 : Interfaces.Memory.initializedAt (E sp b) p.logical.root p.logical.path = true := by with_unfolding_all rfl
  have h2 : src.validPlace (language := L) (E sp b) p = true := by with_unfolding_all rfl
  have h3 : (E sp b).live.contains p.logical.root = true := by with_unfolding_all rfl
  have h4 : src.zeroRoot (language := L) (E sp b).frame p.logical.root = false := by with_unfolding_all rfl
  simp only [h1, h2, h3, Bool.not_true, Bool.false_eq_true, ite_false, ite_true]
  change (if src.zeroRoot (language := L) (E sp b).frame p.logical.root = true then _ else _) = _
  rw [h4]
  exact hm

theorem stores_E (sp b) : src.StoresValue (language := L) (E sp b) p seven := by
  refine ⟨load_E sp b, fun _ => .inr ⟨rng sp b, [(0, [.init 7 none])], by with_unfolding_all rfl,
    by with_unfolding_all rfl, fun _ => ⟨_, _, .head _, by decide⟩, ?_⟩⟩
  intro offset bytes member
  cases List.mem_singleton.mp member
  refine ⟨by simp [rng], by decide, ?_⟩
  exact bytes_load0 sp b

theorem writes_first (sp b) : src.Writes (language := L) (started sp b) p seven (E sp b) :=
  ⟨⟨by with_unfolding_all rfl, fun _ => rfl⟩, fun _ => ⟨⟨1,1,.nil⟩, rfl, ⟨nofun, nofun⟩⟩,
    write_first sp b, stores_E sp b⟩

theorem writes_again (sp b) : src.Writes (language := L) (E sp b) p seven (E sp b) :=
  ⟨⟨by with_unfolding_all rfl, fun _ => rfl⟩, fun _ => ⟨⟨1,1,.nil⟩, rfl, ⟨nofun, nofun⟩⟩,
    write_again sp b, stores_E sp b⟩

theorem call_step : sem.step src s0 (E ⟨0⟩ 1) := by
  with_unfolding_all
    refine ⟨rfl, ⟨m0, rfl, rfl, [seven], s0, hg, h0, rfl, rfl, rfl, rfl, ?_⟩, [], rfl⟩
    exact .cons (started := started ⟨0⟩ 1) (stored := E ⟨0⟩ 1)
      ⟨by decide, .inr ⟨rfl, ⟨1,1,.nil⟩, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, (started ⟨0⟩ 1).bytes, rfl, rfl⟩⟩⟩
      (writes_first ⟨0⟩ 1) (.nil _)

theorem loop_step (sp b) : sem.step src (E sp b) (E sp b) := by
  with_unfolding_all
    refine ⟨rfl, ⟨h0, rfl, rfl, [seven], E sp b, h0, rfl, rfl, rfl, ?_⟩, [], rfl⟩
    exact .cons (started := E sp b) (stored := E sp b) rfl (writes_again sp b) (.nil _)

theorem loop_inv (sp b) {q : S} (h : sem.step src (E sp b) q) : q = E sp b := by
  have raw : src.Step (language := L) (E sp b) q := h.2.1
  unfold Interfaces.Memory.Step at raw
  simp only [show (E sp b).resourceExhausted = false from rfl, Bool.false_eq_true, ite_false] at raw
  split at raw
  · obtain ⟨_, part, out⟩ := raw
    have tr := out.terminatorAt (block := h0) (by with_unfolding_all rfl) (by rfl)
    obtain ⟨values, afterRead, block, reads, found, _, params⟩ := tr
    have eqRead : some ([seven], E sp b) = some (values, afterRead) := reads
    cases Option.some.inj eqRead
    have eqDst : some h0 = some block := found
    cases Option.some.inj eqDst
    exact (params.2.2 trivial).elim
  · have tr := raw.terminatorAt (block := h0) (by with_unfolding_all rfl) (by rfl)
    obtain ⟨values, afterRead, block, reads, found, _, params⟩ := tr
    have eqRead : some ([seven], E sp b) = some (values, afterRead) := reads
    cases Option.some.inj eqRead
    have eqDst : some h0 = some block := found
    cases Option.some.inj eqDst
    have writes : src.WriteParams (language := L) [⟨uT, p⟩] [seven] (E sp b) q false := params
    cases writes with
    | cons began store rest =>
      have same : _ = E sp b := began
      cases same
      cases Option.some.inj ((write_again sp b).symm.trans store.2.2.1)
      cases rest
      rfl

abbrev callOp : LocatedOp (MemoryInst low) := ⟨origin, .call helper none [⟨uT, .literal uLit⟩]⟩

theorem call_inv {q : S} (h : sem.step src s0 q) : ∃ sp b, q = E sp b := by
  have raw : src.Step (language := L) s0 q := h.2.1
  unfold Interfaces.Memory.Step at raw
  simp only [show s0.resourceExhausted = false from rfl, Bool.false_eq_true, ite_false] at raw
  split at raw
  · obtain ⟨_, part, out⟩ := raw
    have ins := out.instructionAtWith (block := m0) (op := callOp) (by with_unfolding_all rfl) (by rfl)
    obtain ⟨_, values, afterRead, graph, entry, reads, gf, bf, _, params⟩ := ins
    have eqRead : some ([seven], s0) = some (values, afterRead) := reads
    cases Option.some.inj eqRead
    have eqG : some hg = some graph := gf
    cases Option.some.inj eqG
    have eqE : some h0 = some entry := bf
    cases Option.some.inj eqE
    exact (params.2.2 (by with_unfolding_all exact ⟨⟨0⟩, 1, _, _, rfl, trivial⟩)).elim
  · have ins := raw.instructionAtWith (block := m0) (op := callOp) (by with_unfolding_all rfl) (by rfl)
    obtain ⟨_, values, afterRead, graph, entry, reads, gf, bf, _, params⟩ := ins
    have eqRead : some ([seven], s0) = some (values, afterRead) := reads
    cases Option.some.inj eqRead
    have eqG : some hg = some graph := gf
    cases Option.some.inj eqG
    have eqE : some h0 = some entry := bf
    cases Option.some.inj eqE
    have writes : src.WriteParams (language := L) [⟨uT, p⟩] [seven] arrived q false := params
    cases writes with
    | @cons _ _ _ _ _ _ st stored _ _ _ began store rest =>
      have began' : src.Begins (language := L) arrived p.logical.root st := began
      obtain ⟨_, hv | ⟨_, lay, hlay, hz | ⟨_, sp, b, blk, bytes, halloc, hst⟩⟩⟩ := began'
      · exact absurd hv.1 (by with_unfolding_all decide)
      · have : some lay = some ⟨1,1,.nil⟩ := hlay.symm.trans (by with_unfolding_all rfl)
        cases Option.some.inj this
        exact absurd hz.1 (by decide)
      · have : some lay = some ⟨1,1,.nil⟩ := hlay.symm.trans (by with_unfolding_all rfl)
        cases Option.some.inj this
        unfold Mem.Memory.alloc at halloc
        dsimp only at halloc
        split at halloc
        · cases halloc
          have hS : st = started sp b := by subst hst; rfl
          subst hS
          cases Option.some.inj ((write_first sp b).symm.trans store.2.2.1)
          cases rest
          exact ⟨sp, b, rfl⟩
        · cases halloc

theorem source_reach {q : S} (h : sem.finite src q) : q = s0 ∨ ∃ sp b, q = E sp b := by
  obtain ⟨start, hinit, steps⟩ := h
  have hs : start = s0 := (hinit : start = _).trans (initial_is : s0 = _).symm
  subst hs
  have reach : ∀ {a c}, ConcreteSpec.Transition.Steps (sem.step src) a c →
      (a = s0 ∨ ∃ sp b, a = E sp b) → (c = s0 ∨ ∃ sp b, c = E sp b) := by
    intro a c h
    induction h with
    | nil => exact id
    | cons hstep _ ih =>
      intro ha
      apply ih
      rcases ha with rfl | ⟨sp, b, rfl⟩
      · exact .inr (call_inv hstep)
      · exact .inr ⟨sp, b, loop_inv sp b hstep⟩
  exact reach steps (.inl rfl)

theorem source_safe : ProgramSafe sem src := by
  rintro q ⟨reached, noStep, _⟩
  rcases source_reach reached with rfl | ⟨sp, b, rfl⟩
  · exact noStep _ call_step
  · exact noStep _ (loop_step sp b)

/-- The source never produces an observation: it does not return 42 or anything else,
because the helper loop never exits. -/
theorem source_no_result {q : S} {o} (h : sem.finite src q) (r : sem.result src q o) : False := by
  rcases source_reach h with rfl | ⟨sp, b, rfl⟩
  · revert r; with_unfolding_all exact fun h => nomatch h
  · revert r; with_unfolding_all exact fun h => nomatch h

end StageInterfaceControls.EntryReentry
