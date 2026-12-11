import Concrete.Memory.RunLemmas
import Concrete.Interfaces.Carriers
import Concrete.Memory
import Concrete.Memory.Lowering
import Concrete.Interfaces.Contracts

/-! # Rollback of a failed parameter transfer, as a mutation control

The fixture shared by the transfer controls (Concrete/Memory/TransferControl.lean) and the
theorems that scripts/checks/compiler/memory_exhaustion_mutation.py pins and rebuilds against
mutants of `Memory.Step` and `WriteParams` (Concrete/Interfaces/Contracts.lean):

- `exhaustion_at_head`: the reachable jump may exhaust at its head, before any write;
- `exhausting_write_path`: it may also exhaust after writing its first parameter, with bytes that
  differ from the checkpoint's;
- `rollback_after_write`: whichever derivation exhausts, the committed step restores the whole
  register state, bytes included, and it is the only step;
- `head_only_rollback`: a jump that can exhaust only at its head restores the bytes.

The imports are kept narrow on purpose: the control is rebuilt in a variant library in which
`Step` or `WriteParams` is mutated, and every module of its import closure other than Contracts
must stay type-correct under those mutants, so no module of the closure may prove anything about
them (Concrete/Memory/Execution.lean, Refinement.lean and TransferProgress.lean do; the harness
refuses a closure that reaches them). -/

namespace Concrete.Memory.TransferRollbackControl

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

-- A single live backing object leaves addresses 1, 2 and 3 available. Supply
-- its layout through the language interface so the fixture fits in two steps.
def backingSize := 2^64 - 5
def aggregateId : DeclId := ⟨(bindReturnControl slice0).entry.module, ⟨"suffix"⟩⟩
def backingId : DeclId := ⟨(bindReturnControl slice0).entry.module, ⟨"backing"⟩⟩
abbrev backingTy : (sliceLanguage slice0).operands.Ty := .nominal backingId
abbrev suffixTyVal : (sliceLanguage slice0).operands.Ty := .nominal aggregateId
def suffixRuns : List (Nat × List Mem.MByte) := [(0, [.init 42 none]), (4, [])]
abbrev Language : CoreLanguage := {sliceLanguage slice0 with
  zeroSizedConstructor := fun _ _ _ _ => false
  zeroSizedConstructorSound := fun _ _ _ _ h => absurd h Bool.false_ne_true
  operands := {(sliceLanguage slice0).operands with
    isCopy := fun (ty : EarlyTy) => ty == suffixTyVal || (sliceLanguage slice0).operands.isCopy ty}
  safety := fun op => match op with
    | .expression expr => (sliceLanguage slice0).safety (.expression expr)
    | .primitive prim args => (sliceLanguage slice0).safety (.primitive prim args)
    | .call callee args => (sliceLanguage slice0).safety (.call callee args)
    | .abort => (sliceLanguage slice0).safety .abort
  layout := fun env target (ty : EarlyTy) =>
    if ty == backingTy then some ⟨backingSize, 1, .nil⟩
    else if ty == suffixTyVal then some ⟨4, 1, .nil⟩
    else (sliceLanguage slice0).layout env target ty
  literal := fun (ty : EarlyTy) bytes =>
    if ty == suffixTyVal then if bytes == [42] then some (.other aggregateId) else none
    else (sliceLanguage slice0).literal ty bytes
  literalCopy := fun (ty : EarlyTy) bytes value h => by
    change (if ty == suffixTyVal then _ else _) = some value at h
    change (ty == suffixTyVal || (sliceLanguage slice0).operands.isCopy ty) = true
    by_cases eq : ty == suffixTyVal
    · simp [eq]
    · rw [ite_eq_right eq] at h
      simp [eq, (sliceLanguage slice0).literalCopy _ _ _ h]
  encodeOther := fun _ (ty : EarlyTy) (v : DeclId) =>
    if ty == suffixTyVal then if v == aggregateId then some suffixRuns else none
    else none
  decodeOther := fun _ (ty : EarlyTy) (bytes : List Mem.MByte) =>
    if ty == suffixTyVal then if bytes.head? == some (.init 42 none) then some aggregateId else none
    else none}
abbrev Lowering := sliceLoweringLanguage slice0
abbrev profile : Profile := ⟨.lcb, .x86_64Linux, 4, 4096, 1000000⟩
abbrev State := MemoryRegisters Language profile
abbrev M := Interfaces.Memory Lowering profile
abbrev exec := Interfaces.Memory.Execution (language := Language) (lang := Lowering) (profile := profile)
abbrev mir := bindReturnControl slice0
abbrev u8Ty : Language.operands.Ty := .scalar (.int .u8)
abbrev u16Ty : Language.operands.Ty := .scalar (.int .u16)
def byte : MemoryPlace _ u8Ty := ⟨⟨⟨0⟩, []⟩, .materialized⟩
def word : MemoryPlace _ u16Ty := ⟨⟨⟨1⟩, []⟩, .materialized⟩
def byteValue : Language.operands.Val := .scalar (.int .u8 42)
def wordValue : Language.operands.Val := .scalar (.int .u16 42)
def backing : PlaceId := ⟨2⟩
def origin := mir.functions[0].2.2.blocks[0].body[0].origin
def locals : LocalTypes Language.operands.Ty :=
  [(byte.logical.root, u8Ty), (word.logical.root, u16Ty), (backing, backingTy)]
def layouts : AList FnId (AList PlaceId Layout) :=
  [(mir.entry, [(byte.logical.root, ⟨1, 1, .nil⟩), (word.logical.root, ⟨2, 2, .nil⟩), (backing, ⟨backingSize, 1, .nil⟩)])]
def params : List (Sigma (MemoryPlace Language.operands.Ty)) := [⟨u8Ty, byte⟩, ⟨u16Ty, word⟩]
def edge : CFGEdge (Sigma (MemoryRead _ Lowering.literal)) :=
  ⟨⟨1⟩, [⟨u8Ty, .literal ⟨[42]⟩⟩, ⟨u16Ty, .literal ⟨[42, 0]⟩⟩]⟩

-- In the rollback case a preceding begin reserves the first parameter's byte.
def entryBlock (preopen : Bool) : MemoryBlock Lowering :=
  let body := [⟨origin, .beginLifetime backing⟩] ++
    (if preopen then [⟨origin, .beginLifetime byte.logical.root⟩] else [])
  ⟨⟨0⟩, [], body, .jump edge, []⟩

def destination : MemoryBlock Lowering := ⟨⟨1⟩, params, [], .ret (some ⟨u8Ty, .copy byte⟩), []⟩

def program (preopen : Bool) : M :=
  {project := mir.project, entry := mir.entry, signatures := mir.signatures
   functions := [(mir.entry, locals, ⟨⟨0⟩, #[entryBlock preopen, destination]⟩)]
   storage := [(mir.entry, List.map (fun decl => (decl.1, .materialized)) locals)]
   layouts}

def start : State := ⟨⟨mir.entry, ⟨0⟩, 0, [], [], [], [], [], [], []⟩, .empty, [], [], {}, 0, false⟩
def reserved (s : State) (root : PlaceId) (base size align : Nat) : State :=
  let ptr : Mem.Ptr := ⟨⟨0⟩, base, some ⟨s.bytes.next⟩⟩
  {s with live := root :: s.live, materialized := (root, ⟨ptr, size, align⟩) :: s.materialized
          bytes := ⟨(⟨s.bytes.next⟩, Mem.candidate ⟨0⟩ base size align) :: s.bytes.blocks, s.bytes.next + 1⟩}
def jumping := (reserved start backing 4 backingSize 1).advance
def arriving : State := {jumping with block := edge.target, instruction := 0}
def openByte (base : Nat) := reserved arriving byte.logical.root base 1 1
def writtenByte (base : Nat) : State :=
  ((program false).writeValue (language := Language) (openByte base) byte byteValue).getD arriving
def forced := (reserved jumping byte.logical.root 2 1 1).advance

theorem handoff (preopen : Bool) : (program preopen).HandoffWF (language := Language) := by
  letI := Language.typeDecidableEq
  cases preopen <;> exact (checkHandoff_iff _).mp (by with_unfolding_all decide)

theorem reach_jump (preopen : Bool) : exec.finite (program preopen) jumping := by
  refine ⟨start, by cases preopen <;> with_unfolding_all rfl, .cons (b := jumping) ?_ (.nil _)⟩
  cases preopen <;> with_unfolding_all
    exact ⟨rfl, ⟨_, rfl, _, ⟨nofun, .inr ⟨rfl, _, rfl, .inr
      ⟨by decide, ⟨0⟩, 4, ⟨0⟩, _, rfl, rfl⟩⟩⟩, rfl⟩, [], rfl⟩

theorem write_byte (base : Nat) (h : base = 1 ∨ base = 2) (ceiling : Nat := profile.memoryTarget.addressCeiling) :
    (program false).Writes (language := Language) (openByte base) byte byteValue (writtenByte base) ceiling := by
  rcases h with rfl | rfl <;> with_unfolding_all
    refine ⟨⟨rfl, nofun⟩, fun _ => ⟨_, rfl, nofun, nofun⟩, rfl, rfl,
      fun _ => .inr ⟨_, [(0, [.init 42 none])], rfl, rfl, fun _ => ⟨0, _, .head _, by decide⟩, ?_⟩⟩
    intro off bytes present
    cases List.mem_singleton.mp present
    exact ⟨by decide, by decide, rfl⟩

-- Once byte 2 is occupied, the sole aligned candidate below the backing
-- object overlaps that byte. Every larger candidate overlaps the backing.
theorem no_word_allocation {bytes : Mem.Memory} {contents : List Mem.MByte}
    (byteBlock : (⟨1⟩, {Mem.candidate ⟨0⟩ 2 1 1 with bytes := contents}) ∈ bytes.blocks)
    (backingBlock : (⟨0⟩, Mem.candidate ⟨0⟩ 4 backingSize 1) ∈ bytes.blocks)
    {space base block reservedBytes} :
    bytes.alloc profile.memoryTarget space base 2 2 ≠ .ok (block, reservedBytes) := by
  intro alloc
  unfold Mem.Memory.alloc at alloc
  dsimp only at alloc
  split at alloc
  · rename_i fits
    obtain rfl : space = ⟨0⟩ := List.mem_singleton.mp fits.2.2.2.2.2.2
    have aligned : base % 2 = 0 := fits.2.1
    have nonnull : base ≠ 0 := fits.2.2.2.2.1 (by decide : 0 < 2)
    have top : base + 2 < 2^64 := fits.2.2.1
    by_cases atByte : base = 2
    · subst base
      apply fits.2.2.2.2.2.1 _ byteBlock rfl
      exact ⟨rfl, (by decide : 0 < 1), (by decide : 0 < 2), (by decide : 2 < 2 + 2), (by decide : 2 < 2 + 1)⟩
    · apply fits.2.2.2.2.2.1 (⟨0⟩, Mem.candidate ⟨0⟩ 4 backingSize 1)
        backingBlock rfl
      refine ⟨rfl, by decide, (by decide : 0 < 2), ?_, ?_⟩
      · change 4 < base + 2
        omega
      · change base < 4 + (2^64 - 5)
        omega
  · contradiction

theorem fragmented {m : M} {s : State}
    (fresh : word.logical.root ∉ s.live)
    (cls : m.classAt (language := Language) s.frame word.logical.root = some .materialized)
    (shape : m.layoutAt (language := Language) s.frame word.logical.root = some ⟨2, 2, .nil⟩)
    (bytes : s.bytes = (writtenByte 2).bytes) : m.BeginExhausted (language := Language) s word.logical.root := by
  refine ⟨⟨reserved s word.logical.root (2^64) 2 2, fresh, .inr ⟨cls, _, shape, .inr
    ⟨by decide, ⟨0⟩, 2^64, ⟨s.bytes.next⟩, _, ?_, rfl⟩⟩⟩, ?_⟩
  · change s.bytes.alloc _ _ _ _ _ _ = .ok (_, ⟨_ :: s.bytes.blocks, s.bytes.next + 1⟩)
    have bound : m.transferCeiling (language := Language) s [word.logical.root] = 2^64 + 4 := by
      unfold Interfaces.Memory.transferCeiling Interfaces.Memory.freshLayouts
      simp [Interfaces.Memory.freshLayoutsFrom, fresh, cls, shape]
      rfl
    rw [bound, bytes]
    with_unfolding_all rfl
  rintro ⟨_, _, ⟨hv, _⟩ | ⟨_, layout, hl, zero | placed⟩⟩
  · cases cls.symm.trans hv
  all_goals cases Option.some.inj (hl.symm.trans shape)
  · exact (by decide : (2 : Nat) ≠ 0) zero.1
  · obtain ⟨_, space, base, _, _, alloc, _⟩ := placed
    rw [bytes] at alloc
    exact no_word_allocation (by with_unfolding_all exact List.mem_cons_self ..)
      (by with_unfolding_all exact List.mem_cons_of_mem _ (List.mem_cons_self ..)) alloc

theorem jump_outcome (preopen : Bool) {q next : State} {mode}
    (atPC : q = (if preopen then forced else jumping))
    (raw : (program preopen).StepOutcome (language := Language) q next mode) :
    (program preopen).ParamOutcome (language := Language) params [byteValue, wordValue]
      {q with block := edge.target, instruction := 0} next mode := by
  have transfer := raw.terminatorAt (language := Language)
    (block := entryBlock preopen)
    (by subst q; cases preopen <;> with_unfolding_all rfl)
    (by subst q; cases preopen <;> with_unfolding_all rfl)
  change (program preopen).Transfer (language := Language) edge q next mode at transfer
  obtain ⟨values, read, block, hr, hb, _, outcome⟩ := transfer
  have args : some ([byteValue, wordValue], q) = some (values, read) := by with_unfolding_all exact hr
  cases args
  have lookup : some destination = some block := by
    subst q
    cases preopen <;> with_unfolding_all exact hb
  cases lookup
  exact outcome

-- No placement of the u16 avoids the byte written at 2 and the backing object.
private theorem word_unplaceable :
    ¬ (program true).ParamSpaceFits (language := Language) [⟨u16Ty, word⟩] (writtenByte 2) := by
  rintro ⟨space, base, block, mem, alloc, _⟩
  exact no_word_allocation (by with_unfolding_all exact List.mem_cons_self ..)
    (by with_unfolding_all exact List.mem_cons_of_mem _ (List.mem_cons_self ..)) alloc

theorem written_bytes_differ : (writtenByte 2).bytes ≠ forced.bytes := by
  intro eq
  have contents := congrArg (fun m : Mem.Memory => m.blocks.head?.bind (fun b => b.2.bytes.head?)) eq
  have impossible : some (Mem.MByte.init 42 none) = some .uninit := by with_unfolding_all exact contents
  contradiction

-- The complete transfer is valid under its transfer ceiling (the u16 fits above 2^64), and no
-- joint placement exists at the checkpoint. Every `cons` below states its index `exhausting`, which
-- the harness's false-only mutant of `WriteParams.cons` leaves unconstrained.
private theorem blocked_valid :
    (program true).ParamsValid (language := Language) params [byteValue, wordValue] (openByte 2) ∧
      ¬ (program true).ParamSpaceFits (language := Language) params (openByte 2) := by
  let opened := reserved (writtenByte 2) word.logical.root (2^64) 2 2
  let limit := (program true).transferCeiling (language := Language) (openByte 2) (params.map fun p => p.2.logical.root)
  let stored := ((program true).writeValue (language := Language) opened word wordValue limit).getD opened
  refine ⟨⟨by with_unfolding_all decide, stored, .cons (exhausting := false) (stored := writtenByte 2) rfl
    (by with_unfolding_all exact write_byte 2 (.inr rfl) _) (.cons (exhausting := false) (started := opened) ?_ ?_ (.nil _))⟩, ?_⟩
  · with_unfolding_all exact ⟨by decide, .inr ⟨rfl, _, rfl, .inr
      ⟨by decide, ⟨0⟩, 2^64, ⟨2⟩, _, rfl, rfl⟩⟩⟩
  · with_unfolding_all
      refine ⟨⟨rfl, nofun⟩, fun _ => ⟨_, rfl, nofun, nofun⟩, rfl, rfl,
        fun _ => .inr ⟨_, [(0, [.init 42 none, .init 0 none])], rfl, rfl,
          fun _ => ⟨0, _, .head _, by decide⟩, ?_⟩⟩
      intro off bytes present
      cases List.mem_singleton.mp present
      exact ⟨by decide, by decide, rfl⟩
  · rintro ⟨space, base, block, mem, alloc, _⟩
    exact no_word_allocation (by with_unfolding_all exact List.mem_cons_self ..)
      (by with_unfolding_all exact List.mem_cons_of_mem _ (List.mem_cons_self ..)) alloc

/-- The jump may abort at its head: `WriteParams.exhausted` applies to the whole parameter list at
the checkpoint, before any write, so the abandoned state carries the checkpoint's bytes. A theorem
claiming that every exhausting derivation writes is false. -/
theorem exhaustion_at_head :
    (program true).StepOutcome (language := Language) forced (openByte 2) true ∧
      (openByte 2).bytes = forced.bytes :=
  ⟨by with_unfolding_all exact ⟨_, rfl, rfl, _, _, _, rfl, rfl, rfl,
      .exhausted blocked_valid.2, blocked_valid⟩, by with_unfolding_all rfl⟩

/-- The jump may also abort after writing its first parameter: `WriteParams.cons` writes the u8 at
2 and the u16's reservation then fails. The abandoned state holds bytes that differ from the
checkpoint's, so restoring the checkpoint's bytes is a real rollback. -/
theorem exhausting_write_path :
    ∃ partialState, (program true).StepOutcome (language := Language) forced partialState true ∧
      partialState.bytes ≠ forced.bytes := by
  have wrote : (program true).Writes (language := Language) (openByte 2) byte byteValue (writtenByte 2) := by
    with_unfolding_all exact write_byte 2 (.inr rfl)
  have path : (program true).ParamOutcome (language := Language) params [byteValue, wordValue]
      (openByte 2) (writtenByte 2) true :=
    ⟨.cons rfl wrote (.exhausted word_unplaceable), blocked_valid⟩
  exact ⟨writtenByte 2, by with_unfolding_all exact ⟨_, rfl, rfl, _, _, _, rfl, rfl, rfl, path⟩,
    written_bytes_differ⟩

/-- A live first destination admits the u8 write at 2, and the later reservation fails for
every placement; the jump may also abort at its head (`exhaustion_at_head`). The theorem states
that an exhausting derivation of the reachable jump abandons bytes that differ from the
checkpoint's (`exhausting_write_path`), and that execution nevertheless terminates at the original
jump with the entire register state restored, bytes included, by the only step there is. -/
theorem rollback_after_write :
    (program true).HandoffWF (language := Language) ∧ exec.finite (program true) forced ∧
    (∃ partialState, (program true).StepOutcome (language := Language) forced partialState true ∧
      partialState.bytes ≠ forced.bytes) ∧
    exec.step (program true) forced {forced with resourceExhausted := true} ∧
    exec.result (program true) {forced with resourceExhausted := true} .resourceExhausted ∧
    ∀ next, exec.step (program true) forced next → next = {forced with resourceExhausted := true} := by
  refine ⟨handoff true, finite_next (reach_jump true) ?_, exhausting_write_path, ?_, by with_unfolding_all rfl, ?_⟩
  · with_unfolding_all
      exact ⟨rfl, ⟨_, rfl, _, ⟨by decide, .inr ⟨rfl, _, rfl, .inr
        ⟨by decide, ⟨0⟩, 2, ⟨1⟩, _, rfl, rfl⟩⟩⟩, rfl⟩, [], rfl⟩
  · with_unfolding_all exact ⟨rfl, ⟨rfl, openByte 2, exhaustion_at_head.1⟩, [], rfl⟩
  · intro next step
    have tick := step.2.1
    change (program true).Step (language := Language) forced next at tick
    unfold Interfaces.Memory.Step at tick
    rw [show forced.resourceExhausted = false from rfl] at tick
    simp only [Bool.false_eq_true, ite_false] at tick
    split at tick
    · exact tick.1
    · have path := jump_outcome true rfl tick
      change (program true).WriteParams (language := Language) params [byteValue, wordValue] (openByte 2) next false at path
      cases path with
      | cons first stores tail =>
        obtain rfl := first
        have eq := Option.some.inj ((write_byte 2 (.inr rfl)).2.2.1.symm.trans stores.2.2.1)
        cases eq
        cases tail with
        | cons beginWord _ _ =>
          have blocked : (program true).BeginExhausted (language := Language) (writtenByte 2) word.logical.root :=
            fragmented (by decide) rfl rfl rfl
          exact (blocked.unavailable ⟨_, beginWord⟩).elim

/-! ## A jump that can exhaust only at its head

The jump passes the u16 alone, from a state whose byte at 2 is written: no placement of the u16
exists (`fragmented`), so `WriteParams.cons` never applies and every exhausting derivation is
`WriteParams.exhausted` at the checkpoint. The harness requires `head_only_rollback` to hold under
every mutant it kills, so a kill comes from the written prefix and not from collateral breakage.

`headState` is constructed, not reached: `headOnly`'s entry block is the jump alone, so from its
initial state the u16 always fits and no run of `headOnly` arrives at `headState`. The observer
does not need reachability. Its role is specificity: `Step` and `StepOutcome` are defined on every
state, so `head_only_rollback` is a statement about the committed step's rule (an exhausted jump
that cannot write keeps the checkpoint's bytes) and fails only when the rule changes what an
exhausted step that wrote nothing keeps, wherever the state comes from. A mutant that changes the
rule elsewhere can leave it true: the bytes-only mutant does, because with nothing written the
partial bytes are the checkpoint's. Behaviour of reachable runs is `rollback_after_write`'s
claim, whose fixture state `forced` is reached (`exec.finite (program true) forced`). -/

def headEdge : CFGEdge (Sigma (MemoryRead _ Lowering.literal)) := ⟨⟨1⟩, [⟨u16Ty, .literal ⟨[42, 0]⟩⟩]⟩
def headEntry : MemoryBlock Lowering := ⟨⟨0⟩, [], [], .jump headEdge, []⟩
def headDestination : MemoryBlock Lowering := ⟨⟨1⟩, [⟨u16Ty, word⟩], [], .ret (some ⟨u16Ty, .copy word⟩), []⟩
def headOnly : M := {program false with functions := [(mir.entry, locals, ⟨⟨0⟩, #[headEntry, headDestination]⟩)]}
def headState : State := {writtenByte 2 with block := ⟨0⟩, instruction := 0}
def headArrived : State := {headState with block := headEdge.target, instruction := 0}

private theorem head_unplaceable :
    ¬ headOnly.ParamSpaceFits (language := Language) [⟨u16Ty, word⟩] headArrived := by
  rintro ⟨space, base, block, mem, alloc, _⟩
  exact no_word_allocation (by with_unfolding_all exact List.mem_cons_self ..)
    (by with_unfolding_all exact List.mem_cons_of_mem _ (List.mem_cons_self ..)) alloc

private theorem head_valid : headOnly.ParamsValid (language := Language) [⟨u16Ty, word⟩] [wordValue] headArrived := by
  let opened := reserved headArrived word.logical.root (2^64) 2 2
  let limit := headOnly.transferCeiling (language := Language) headArrived
    ([⟨u16Ty, word⟩].map fun (p : Sigma (MemoryPlace Language.operands.Ty)) => p.2.logical.root)
  let stored := (headOnly.writeValue (language := Language) opened word wordValue limit).getD opened
  refine ⟨by with_unfolding_all decide, stored, .cons (exhausting := false) (started := opened) ?_ ?_ (.nil _)⟩
  · with_unfolding_all exact ⟨by decide, .inr ⟨rfl, _, rfl, .inr
      ⟨by decide, ⟨0⟩, 2^64, ⟨2⟩, _, rfl, rfl⟩⟩⟩
  · with_unfolding_all
      refine ⟨⟨rfl, nofun⟩, fun _ => ⟨_, rfl, nofun, nofun⟩, rfl, rfl,
        fun _ => .inr ⟨_, [(0, [.init 42 none, .init 0 none])], rfl, rfl,
          fun _ => ⟨0, _, .head _, by decide⟩, ?_⟩⟩
      intro off bytes present
      cases List.mem_singleton.mp present
      exact ⟨by decide, by decide, rfl⟩

-- Every placement sequence of the u16 from the checkpoint is the head abort. The index `mode`
-- stays a variable so that both constructors remain to be refuted or used, whatever indices the
-- constructors of `WriteParams` admit.
private theorem head_params {next : State} {mode}
    (path : headOnly.WriteParams (language := Language) [⟨u16Ty, word⟩] [wordValue] headArrived next mode) :
    next = headArrived ∧ mode = true := by
  cases path with
  | cons first _ _ =>
    have blocked : headOnly.BeginExhausted (language := Language) headArrived word.logical.root :=
      fragmented (by decide) rfl rfl rfl
    simp only [show headArrived.live.contains word.logical.root = false by with_unfolding_all decide,
      Bool.false_eq_true, ite_false] at first
    exact (blocked.unavailable ⟨_, first⟩).elim
  | exhausted _ => exact ⟨rfl, rfl⟩

private theorem head_outcome {next : State} {mode}
    (raw : headOnly.StepOutcome (language := Language) headState next mode) :
    next.bytes = headState.bytes ∧ mode = true := by
  have transfer := raw.terminatorAt (language := Language) (block := headEntry)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl)
  change headOnly.Transfer (language := Language) headEdge headState next mode at transfer
  obtain ⟨values, read, block, hr, hb, _, outcome⟩ := transfer
  have args : some ([wordValue], headState) = some (values, read) := by with_unfolding_all exact hr
  cases args
  have lookup : some headDestination = some block := by with_unfolding_all exact hb
  cases lookup
  cases mode
  · exact absurd (head_params outcome).2 Bool.false_ne_true
  · obtain ⟨path, -⟩ := outcome
    obtain ⟨rfl, _⟩ := head_params path
    exact ⟨rfl, rfl⟩

/-- The head-only jump can exhaust, and every step from it, committed or aborted, keeps the
checkpoint's bytes. The exhausted branch reads the committed bytes from whatever equation `Step`
states for its successor, so the proof does not depend on the order or nesting of that branch's
conjuncts. -/
theorem head_only_rollback :
    (∃ partialState, headOnly.StepOutcome (language := Language) headState partialState true) ∧
    ∀ next, headOnly.Step (language := Language) headState next → next.bytes = headState.bytes := by
  refine ⟨⟨headArrived, by with_unfolding_all exact ⟨_, rfl, rfl, _, _, _, rfl, rfl, rfl,
      .exhausted head_unplaceable, head_valid, head_unplaceable⟩⟩, fun next tick => ?_⟩
  unfold Interfaces.Memory.Step at tick
  rw [show headState.resourceExhausted = false from rfl] at tick
  simp only [Bool.false_eq_true, ite_false] at tick
  split at tick
  · -- Curry the exhausted branch into one hypothesis per conjunct, whatever the order and nesting
    -- of its conjunctions and existentials.
    revert tick
    simp only [and_imp, forall_exists_index]
    intros
    have kept := (head_outcome ‹headOnly.StepOutcome (language := Language) headState _ true›).1
    subst_vars
    exact kept ▸ rfl
  · exact absurd (head_outcome tick).2 Bool.false_ne_true

end Concrete.Memory.TransferRollbackControl
