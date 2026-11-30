import Concrete.Memory.SSARenamingEdgeSpike

/-!
# Loop witness through the capture split (IR1 spike, unsealed)

**Invalid input.** `checkDefinitelyBound (loopMem oc) = false`
(`LoopCarried.loopMem_invalid`): `B_exit` consumes `x`, which is unbound on
`B0 → B1 → B_exit`. The valid variant, which also shows the obstruction and its fix by
carried header parameters, is `Concrete.Memory.SSARenamingLoopCarried`. This file is kept
for the stuck register jump (`loop_split_stuck`). The displaced-alias extension (`ext = true`)
is **rejected**: `c_x` is defined only in the capture block but used in `B_exit`, which breaks
dominance, and the join still mismatches.

The item-8 loop with its exit branch runs in `Memory` from `Initial` to a `returned`
observation (`run_b0` … `run_returns`), even though the checker rejects it.

```
B0:            begin x; begin w; w = makeTok(); begin t; t = yes()
               jump B1(first := copy t, y := move w)
B1(first, y):  branch first ? B_store : B_exit
B_store:       bind x (.move y); w = makeTok(); begin f; f = no()
               jump B1(first := copy f, y := move w)
B_exit:        begin r; r = consume(move x, move y); ret copy r
```

`B_store` runs once: on the back edge `x` holds the token that came in as `y`, and `y` gets
the new token; `B_exit` consumes both.

`loopRV` lowers `bind x (.move y)` to no instruction (`x` re-points to `y`'s header register)
and the back edge to the decided split shape `B_store → S → C → B1`.

- Design (c) as specified (`ext = false`), where the capture jump captures only the jump
  arguments, fails on this edge. `loop_R11`: `R` holds at the back-edge source.
  `loop_pfresh_fails`: the corrected step-3 side condition (`hPFresh` of
  `mixed_edge_simulates`) is false, since `x` aliases the written parameter register but is
  not a re-pointed parameter. `loop_split_stuck`: every `RegView` run through the split is
  stuck at the register jump, while `Memory` takes the edge.
- The extension (`ext = true`) also captures the displaced alias `x` into a capture register
  `c_x`. `loop_ext_edge`: `R` before and after the edge. `loop_ext_returns`: the lowered
  program then finishes with a `returned` observation, like the source.

The model is parametric in the origin `o` attached to every instruction.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace LoopWitness
open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

abbrev u8 : EarlyTy := witnessU8Ty
abbrev tok : EarlyTy := witnessLinTy
abbrev bt : EarlyTy := witnessLowering.bool

abbrev loopLanguage : CoreLanguage :=
  { sliceLanguage slice0 with
    operation := fun _ op inputs output values _ addresses before result effects after =>
      ((op = .named ⟨"makeTok"⟩ ∧ inputs = [] ∧ output = tok ∧
        values = [] ∧ addresses = [] ∧ result = .other witnessLinDecl ∧
        effects = [] ∧ after = before) ∨
       (op = .named ⟨"yes"⟩ ∧ inputs = [] ∧ output = bt ∧
        values = [] ∧ addresses = [] ∧ result = .scalar (.bool true) ∧
        effects = [] ∧ after = before) ∨
       (op = .named ⟨"no"⟩ ∧ inputs = [] ∧ output = bt ∧
        values = [] ∧ addresses = [] ∧ result = .scalar (.bool false) ∧
        effects = [] ∧ after = before) ∨
       (op = .named ⟨"consume"⟩ ∧ inputs = [tok, tok] ∧ output = u8 ∧
        values = [.other witnessLinDecl, .other witnessLinDecl] ∧ addresses = [] ∧
        result = .scalar (.int .u8 0) ∧ effects = [] ∧ after = before))
    preservesResidentHandles := by
      intro _ _ _ _ _ _ _ before _ _ after h hwf
      rcases h with ⟨_, _, _, _, _, _, _, rfl⟩ | ⟨_, _, _, _, _, _, _, rfl⟩ |
          ⟨_, _, _, _, _, _, _, rfl⟩ | ⟨_, _, _, _, _, _, _, rfl⟩ <;>
        exact ⟨hwf, Nat.le_refl _, fun _ _ hb hl => ⟨_, hb, hl, rfl, rfl, rfl, rfl⟩⟩ }

def vp (i : Nat) {ty : EarlyTy} : MemoryPlace EarlyTy ty := ⟨⟨⟨i⟩, []⟩, .virtual⟩

section
variable (o : Origin)

def nullOp (name : String) (ty : EarlyTy) (i : Nat) : LocatedOp (MemoryInst witnessLowering) :=
  ⟨o, .op (ty := ty) (vp i) (opcode := .named ⟨name⟩) () .nil [] []⟩

/-- The source program. Locals: `x : tok` 0, `y : tok` 1 (header param), `first : bool` 2
(header param), `w : tok` 3, `r : u8` 4, `t : bool` 5, `f : bool` 6. All are virtual; only
`first` is mutable. `B0` makes `w` and `t = true`; `B1(first, y)` branches on `first`;
`B_store` (`⟨2⟩`) runs `bind x (.move y)`, remakes `w` and sets `f = false` before the back edge;
`B_exit` (`⟨3⟩`) consumes `x` and `y` and returns. -/
def loopMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩)]
  functions := [(witnessFn,
    [(⟨0⟩, tok), (⟨1⟩, tok), (⟨2⟩, bt), (⟨3⟩, tok), (⟨4⟩, u8), (⟨5⟩, bt), (⟨6⟩, bt)],
    ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], [⟨o, .beginLifetime ⟨0⟩⟩, ⟨o, .beginLifetime ⟨3⟩⟩, nullOp o "makeTok" tok 3,
          ⟨o, .beginLifetime ⟨5⟩⟩, nullOp o "yes" bt 5],
        .jump ⟨⟨1⟩, [⟨bt, .copy (vp 5)⟩, ⟨tok, .move (vp 3)⟩]⟩, []⟩,
      ⟨⟨1⟩, [⟨bt, vp 2⟩, ⟨tok, vp 1⟩], [],
        .branch (.copy (vp 2 (ty := bt))) ⟨⟨2⟩, []⟩ ⟨⟨3⟩, []⟩, []⟩,
      ⟨⟨2⟩, [], [⟨o, .bind (ty := tok) (vp 0) (.move (vp 1))⟩, nullOp o "makeTok" tok 3,
          ⟨o, .beginLifetime ⟨6⟩⟩, nullOp o "no" bt 6],
        .jump ⟨⟨1⟩, [⟨bt, .copy (vp 6)⟩, ⟨tok, .move (vp 3)⟩]⟩, []⟩,
      ⟨⟨3⟩, [], [⟨o, .beginLifetime ⟨4⟩⟩,
          ⟨o, .op (ty := u8) (vp 4) (opcode := .named ⟨"consume"⟩) ()
            (.cons (.move (vp 0 (ty := tok))) (.cons (.move (vp 1 (ty := tok))) .nil)) [] []⟩],
        .ret (some ⟨u8, .copy (vp 4)⟩), []⟩
    ]⟩)]
  layouts := [(witnessFn, [])]
  storage := [(witnessFn,
    [(⟨0⟩, .virtual), (⟨1⟩, .virtual), (⟨2⟩, .virtual), (⟨3⟩, .virtual), (⟨4⟩, .virtual),
      (⟨5⟩, .virtual), (⟨6⟩, .virtual)])]
  mutableLocals := [(witnessFn, [⟨2⟩])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]
end

abbrev V := loopLanguage.operands.Val
def K : V := .other witnessLinDecl
def T : V := .scalar (.bool true)
def F : V := .scalar (.bool false)
def Z : V := .scalar (.int .u8 0)

def mq (blk instr : Nat) (vv : List (Nat × V)) (live init : List Nat) :
    MemoryRegisters loopLanguage witnessProfile :=
  ⟨⟨witnessFn, ⟨blk⟩, instr, vv.map (fun e => (⟨e.1⟩, e.2)), [], live.map PlaceId.mk,
      init.map PlaceId.mk, [], [], []⟩,
    Mem.Memory.empty, [], [], {}, 0, false⟩

theorem step_inst {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {mem : Memory lang profile}
    {q q' : MemoryRegisters language profile} {blk : MemoryBlock lang}
    {op : LocatedOp (MemoryInst lang)}
    (hB : mem.blockAt q = some blk) (hOp : blk.body[q.instruction]? = some op)
    (hEx : q.resourceExhausted = false) (hEx' : q'.resourceExhausted = false)
    (h : mem.InstructionStepWith q q' false false op.instruction false) : mem.Step q q' := by
  unfold Memory.Step
  rw [hEx, hEx']
  simp only [Bool.false_eq_true, ↓reduceIte]
  exact ⟨blk, hB, by rw [hOp]; exact h⟩

theorem step_ctrl {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {mem : Memory lang profile}
    {q q' : MemoryRegisters language profile} {blk : MemoryBlock lang}
    (hB : mem.blockAt q = some blk) (hOp : blk.body[q.instruction]? = none)
    (hLen : q.instruction = blk.body.length)
    (hEx : q.resourceExhausted = false) (hEx' : q'.resourceExhausted = false)
    (h : mem.ControlStep q q' blk.ending false) : mem.Step q q' := by
  unfold Memory.Step
  rw [hEx, hEx']
  simp only [Bool.false_eq_true, ↓reduceIte]
  exact ⟨blk, hB, by rw [hOp]; exact ⟨hLen, h⟩⟩

/-- A virtual write of a fresh or Copy value (no backing storage). -/
local macro "vwrites" : tactic => `(tactic|
  exact ⟨⟨by with_unfolding_all rfl,
      fun h => by first | with_unfolding_all rfl | with_unfolding_all cases h⟩,
    (fun h => by cases h), by with_unfolding_all rfl,
    ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩)

section
variable (o : Origin)

theorem s_begin (blk i : Nat) (vv : List (Nat × V)) (live init : List Nat) (p : Nat)
    (hB : ∃ b, (loopMem o).blockAt (language := loopLanguage) (mq blk i vv live init) = some b ∧
      b.body[i]? = some ⟨o, .beginLifetime ⟨p⟩⟩)
    (hCls : (loopMem o).classAt witnessFn ⟨p⟩ = some .virtual) (hNot : p ∉ live) :
    (loopMem o).Step (language := loopLanguage) (mq blk i vv live init) (mq blk (i + 1) vv (p :: live) init) := by
  obtain ⟨b, hB, hOp⟩ := hB
  refine step_inst (language := loopLanguage) hB hOp rfl rfl ?_
  refine ⟨_, ⟨?_, Or.inl ⟨hCls, rfl⟩⟩, rfl⟩
  simp only [mq, List.mem_map]
  rintro ⟨q, hq, hEq⟩
  cases hEq
  exact hNot hq
end

def L1 : List Nat := [1, 2, 5, 3, 0]
def L2 : List Nat := [6, 1, 2, 5, 3, 0]
def s5 : MemoryRegisters loopLanguage witnessProfile := mq 0 5 [(5, T), (3, K)] [5, 3, 0] [5, 3]
def s6 : MemoryRegisters loopLanguage witnessProfile := mq 1 0 [(1, K), (2, T), (5, T)] L1 [1, 2, 5]
def s7 : MemoryRegisters loopLanguage witnessProfile := mq 2 0 [(1, K), (2, T), (5, T)] L1 [1, 2, 5]
def s8 : MemoryRegisters loopLanguage witnessProfile := mq 2 1 [(0, K), (2, T), (5, T)] L1 [0, 2, 5]
def s9 : MemoryRegisters loopLanguage witnessProfile :=
  mq 2 2 [(3, K), (0, K), (2, T), (5, T)] L1 [3, 0, 2, 5]
def s10 : MemoryRegisters loopLanguage witnessProfile :=
  mq 2 3 [(3, K), (0, K), (2, T), (5, T)] L2 [3, 0, 2, 5]
/-- The back-edge source state: `x` holds the token that came in as `y`. -/
def s11 : MemoryRegisters loopLanguage witnessProfile :=
  mq 2 4 [(6, F), (3, K), (0, K), (2, T), (5, T)] L2 [6, 3, 0, 2, 5]
def s12 : MemoryRegisters loopLanguage witnessProfile :=
  mq 1 0 [(1, K), (2, F), (6, F), (0, K), (5, T)] L2 [1, 6, 0, 2, 5]
def s13 : MemoryRegisters loopLanguage witnessProfile :=
  mq 3 0 [(1, K), (2, F), (6, F), (0, K), (5, T)] L2 [1, 6, 0, 2, 5]
def s14 : MemoryRegisters loopLanguage witnessProfile :=
  mq 3 1 [(1, K), (2, F), (6, F), (0, K), (5, T)] (4 :: L2) [1, 6, 0, 2, 5]
def s15 : MemoryRegisters loopLanguage witnessProfile :=
  mq 3 2 [(4, Z), (2, F), (6, F), (5, T)] (4 :: L2) [4, 6, 2, 5]

section
variable (o : Origin)

theorem run_b0 :
    (loopMem o).Initial (language := loopLanguage) (mq 0 0 [] [] []) ∧
    (loopMem o).Step (language := loopLanguage) (mq 0 0 [] [] []) (mq 0 1 [] [0] []) ∧
    (loopMem o).Step (language := loopLanguage) (mq 0 1 [] [0] []) (mq 0 2 [] [3, 0] []) ∧
    (loopMem o).Step (language := loopLanguage) (mq 0 2 [] [3, 0] []) (mq 0 3 [(3, K)] [3, 0] [3]) ∧
    (loopMem o).Step (language := loopLanguage) (mq 0 3 [(3, K)] [3, 0] [3])
      (mq 0 4 [(3, K)] [5, 3, 0] [3]) ∧
    (loopMem o).Step (language := loopLanguage) (mq 0 4 [(3, K)] [5, 3, 0] [3]) s5 := by
  refine ⟨⟨rfl, rfl, ⟨_, by with_unfolding_all rfl, rfl⟩, ⟨_, by with_unfolding_all rfl, rfl⟩,
    rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, ?_, ?_, ?_, ?_, ?_⟩
  · exact s_begin o 0 0 [] [] [] 0 ⟨_, by with_unfolding_all rfl, rfl⟩ (by with_unfolding_all rfl) (by decide)
  · exact s_begin o 0 1 [] [0] [] 3 ⟨_, by with_unfolding_all rfl, rfl⟩ (by with_unfolding_all rfl) (by decide)
  · refine step_inst (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], K, [], Memory.operationStore (mq 0 2 [] [3, 0] []) false,
      mq 0 2 [(3, K)] [3, 0] [3], by with_unfolding_all rfl, rfl, rfl,
      Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    vwrites
  · exact s_begin o 0 3 [(3, K)] [3, 0] [3] 5 ⟨_, by with_unfolding_all rfl, rfl⟩
      (by with_unfolding_all rfl) (by decide)
  · refine step_inst (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], T, [], Memory.operationStore (mq 0 4 [(3, K)] [5, 3, 0] [3]) false,
      mq 0 4 [(5, T), (3, K)] [5, 3, 0] [5, 3], by with_unfolding_all rfl, rfl, rfl,
      Or.inr (Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩), rfl, ?_, rfl⟩
    vwrites
end

section
variable (o : Origin)

theorem run_jump1 : (loopMem o).Step (language := loopLanguage) s5 s6 := by
  refine step_ctrl (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl rfl ?_
  refine ⟨[T, K], mq 0 5 [(5, T)] [5, 3, 0] [5], _, by with_unfolding_all rfl,
    by with_unfolding_all rfl, rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  refine .cons (started := mq 1 0 [(5, T)] [2, 5, 3, 0] [5])
    (stored := mq 1 0 [(2, T), (5, T)] [2, 5, 3, 0] [2, 5]) ?_ (by vwrites) ?_
  · show (if (mq 1 0 [(5, T)] [5, 3, 0] [5]).live.contains ⟨2⟩ then _ else _)
    rw [show (mq 1 0 [(5, T)] [5, 3, 0] [5]).live.contains ⟨2⟩ = false by decide]
    exact ⟨by decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
  refine .cons (started := mq 1 0 [(2, T), (5, T)] L1 [2, 5]) (stored := s6) ?_ (by vwrites) (.nil s6)
  show (if (mq 1 0 [(2, T), (5, T)] [2, 5, 3, 0] [2, 5]).live.contains ⟨1⟩ then _ else _)
  rw [show (mq 1 0 [(2, T), (5, T)] [2, 5, 3, 0] [2, 5]).live.contains ⟨1⟩ = false by decide]
  exact ⟨by decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩

theorem run_branch1 : (loopMem o).Step (language := loopLanguage) s6 s7 := by
  refine step_ctrl (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl rfl ?_
  refine ⟨T, s6, true, by with_unfolding_all rfl, rfl, ?_⟩
  refine ⟨[], s6, _, rfl, by with_unfolding_all rfl, rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  exact .nil _

theorem run_bind : (loopMem o).Step (language := loopLanguage) s7 s8 := by
  refine step_inst (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
  refine ⟨K, mq 2 0 [(2, T), (5, T)] L1 [2, 5], mq 2 0 [(0, K), (2, T), (5, T)] L1 [0, 2, 5],
    by with_unfolding_all rfl, ?_, rfl⟩
  vwrites

theorem run_store : (loopMem o).Step (language := loopLanguage) s8 s9 ∧
    (loopMem o).Step (language := loopLanguage) s9 s10 ∧
    (loopMem o).Step (language := loopLanguage) s10 s11 := by
  refine ⟨?_, s_begin o 2 2 _ _ _ 6 ⟨_, by with_unfolding_all rfl, rfl⟩ (by with_unfolding_all rfl) (by decide), ?_⟩
  · refine step_inst (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], K, [], Memory.operationStore s8 false,
      mq 2 1 [(3, K), (0, K), (2, T), (5, T)] L1 [3, 0, 2, 5], by with_unfolding_all rfl, rfl, rfl,
      Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    vwrites
  · refine step_inst (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], F, [], Memory.operationStore s10 false,
      mq 2 3 [(6, F), (3, K), (0, K), (2, T), (5, T)] L2 [6, 3, 0, 2, 5], by with_unfolding_all rfl, rfl, rfl,
      Or.inr (Or.inr (Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩)), rfl, ?_, rfl⟩
    vwrites

theorem run_jump2 : (loopMem o).Step (language := loopLanguage) s11 s12 := by
  refine step_ctrl (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl rfl ?_
  refine ⟨[F, K], mq 2 4 [(6, F), (0, K), (2, T), (5, T)] L2 [6, 0, 2, 5], _, by with_unfolding_all rfl,
    by with_unfolding_all rfl, rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  refine .cons (started := mq 1 0 [(6, F), (0, K), (2, T), (5, T)] L2 [6, 0, 2, 5])
    (stored := mq 1 0 [(2, F), (6, F), (0, K), (5, T)] L2 [6, 0, 2, 5]) ?_ (by vwrites) ?_
  · show (if (mq 1 0 [(6, F), (0, K), (2, T), (5, T)] L2 [6, 0, 2, 5]).live.contains ⟨2⟩ then _ else _)
    rw [show (mq 1 0 [(6, F), (0, K), (2, T), (5, T)] L2 [6, 0, 2, 5]).live.contains ⟨2⟩ = true by decide]
    rfl
  refine .cons (started := mq 1 0 [(2, F), (6, F), (0, K), (5, T)] L2 [6, 0, 2, 5]) (stored := s12) ?_
    (by vwrites) (.nil s12)
  show (if (mq 1 0 [(2, F), (6, F), (0, K), (5, T)] L2 [6, 0, 2, 5]).live.contains ⟨1⟩ then _ else _)
  rw [show (mq 1 0 [(2, F), (6, F), (0, K), (5, T)] L2 [6, 0, 2, 5]).live.contains ⟨1⟩ = true by decide]
  rfl

theorem run_exit : (loopMem o).Step (language := loopLanguage) s12 s13 ∧
    (loopMem o).Step (language := loopLanguage) s13 s14 ∧
    (loopMem o).Step (language := loopLanguage) s14 s15 := by
  refine ⟨?_, s_begin o 3 0 _ _ _ 4 ⟨_, by with_unfolding_all rfl, rfl⟩ (by with_unfolding_all rfl) (by decide), ?_⟩
  · refine step_ctrl (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨F, s12, false, by with_unfolding_all rfl, rfl, ?_⟩
    refine ⟨[], s12, _, rfl, by with_unfolding_all rfl, rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    exact .nil _
  · refine step_inst (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[K, K], mq 3 1 [(2, F), (6, F), (5, T)] (4 :: L2) [6, 2, 5], [], Z, [],
      Memory.operationStore (mq 3 1 [(2, F), (6, F), (5, T)] (4 :: L2) [6, 2, 5]) false,
      mq 3 1 [(4, Z), (2, F), (6, F), (5, T)] (4 :: L2) [4, 6, 2, 5], by with_unfolding_all rfl, rfl, rfl,
      Or.inr (Or.inr (Or.inr ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩)), rfl, ?_, rfl⟩
    vwrites

theorem run_returns : ∃ status,
    (loopMem o).terminalObservation (language := loopLanguage) s15 = some (.returned status ByteArray.empty) :=
  ⟨_, by with_unfolding_all rfl⟩
end

/-! ### RegView lowering with the per-edge split -/

def rp (i : Nat) {ty : EarlyTy} : MemoryRead EarlyTy witnessLowering.literal ty := .copy (vp i)
def rm (i : Nat) {ty : EarlyTy} : MemoryRead EarlyTy witnessLowering.literal ty := .move (vp i)

section
variable (o : Origin)

/-- Registers (base 10): `first` 10, `y` 11, `w` 12, `t` 13, `f` 14, `r` 15, capture registers
`c_first` 16, `c_y` 17, and (only with `ext`) the displaced-alias capture `c_x` 18. `bind x (.move y)`
lowers to no instruction (`x` re-points to `y`'s register 11). The back edge `B_store → B1` goes
`B_store → S` (`⟨4⟩`, no loads: no materialized argument) `→ C` (`⟨5⟩`, the capture jump reads
only registers) `→ B1` (the register jump writes `B1`'s parameter registers 10 and 11). With
`ext = false` this is design (c) as specified: the capture jump captures only the jump arguments.
With `ext = true` the capture jump also moves the displaced alias `x` (register 11) into `c_x`. -/
def loopRV (ext : Bool) : SpikeRegView witnessLowering witnessProfile where
  metaView := {
    project := witnessProject
    entry := witnessFn
    signatures := [(witnessFn, ⟨[], some u8⟩)]
    functions := [(witnessFn,
      [(⟨10⟩, bt), (⟨11⟩, tok), (⟨12⟩, tok), (⟨13⟩, bt), (⟨14⟩, bt), (⟨15⟩, u8), (⟨16⟩, bt),
        (⟨17⟩, tok), (⟨18⟩, tok)],
      ⟨⟨0⟩, #[
        ⟨⟨0⟩, [], [nullOp o "makeTok" tok 12, nullOp o "yes" bt 13],
          .jump ⟨⟨1⟩, [⟨bt, rp 13⟩, ⟨tok, rm 12⟩]⟩, []⟩,
        ⟨⟨1⟩, [⟨bt, vp 10⟩, ⟨tok, vp 11⟩], [], .branch (rp 10 (ty := bt)) ⟨⟨2⟩, []⟩ ⟨⟨3⟩, []⟩, []⟩,
        ⟨⟨2⟩, [], [nullOp o "makeTok" tok 12, nullOp o "no" bt 14], .jump ⟨⟨4⟩, []⟩, []⟩,
        ⟨⟨3⟩, [], [⟨o, .beginLifetime ⟨15⟩⟩, ⟨o, .op (ty := u8) (vp 15) (opcode := .named ⟨"consume"⟩) ()
            (.cons (rm 18 (ty := tok)) (.cons (rm 11 (ty := tok)) .nil)) [] []⟩],
          .ret (some ⟨u8, rp 15⟩), []⟩,
        ⟨⟨4⟩, [], [], .jump ⟨⟨5⟩,
          if ext then [⟨bt, rp 14⟩, ⟨tok, rm 12⟩, ⟨tok, rm 11⟩] else [⟨bt, rp 14⟩, ⟨tok, rm 12⟩]⟩, []⟩,
        ⟨⟨5⟩, if ext then [⟨bt, vp 16⟩, ⟨tok, vp 17⟩, ⟨tok, vp 18⟩] else [⟨bt, vp 16⟩, ⟨tok, vp 17⟩],
          [], .jump ⟨⟨1⟩, [⟨bt, rp 16⟩, ⟨tok, rm 17⟩]⟩, []⟩
      ]⟩)]
    layouts := [(witnessFn, [])]
    storage := [(witnessFn,
      [(⟨10⟩, .virtual), (⟨11⟩, .virtual), (⟨12⟩, .virtual), (⟨13⟩, .virtual), (⟨14⟩, .virtual),
        (⟨15⟩, .virtual), (⟨16⟩, .virtual), (⟨17⟩, .virtual), (⟨18⟩, .virtual)])]
    mutableLocals := [(witnessFn, [⟨10⟩, ⟨11⟩, ⟨12⟩, ⟨13⟩, ⟨14⟩, ⟨15⟩, ⟨16⟩, ⟨17⟩, ⟨18⟩])]
    declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)] }
  bodies := []

theorem loopMem_not_mat (p : PlaceId) : (loopMem o).classAt witnessFn p ≠ some .materialized := by
  intro hp
  unfold Memory.classAt loopMem at hp
  simp only [AList.lookup] at hp
  cases p with | mk n =>
  match n with
  | 0 | 1 | 2 | 3 | 4 | 5 | 6 => cases hp
  | n + 7 => cases hp

theorem loopCompat (ext : Bool) :
    FrameCompat (language := loopLanguage) (loopMem o) (loopRV o ext) witnessFn 10 where
  declsEq := rfl
  memMatRootsBelowBase := fun p _ hp => absurd hp (loopMem_not_mat o p)
  memMatClassBelowBase := fun p hp => absurd hp (loopMem_not_mat o p)
  matRootType := fun p hp => absurd hp (loopMem_not_mat o p)
  matClass := fun p hp => absurd hp (loopMem_not_mat o p)
  matLayout := fun p hp => absurd hp (loopMem_not_mat o p)
  matMutable := fun p hp => absurd hp (loopMem_not_mat o p)
  virtNoLayout := fun p _ => by
    unfold Memory.layoutAt loopMem
    simp only [AList.lookup]
    rfl
  regVirtual := fun v ty hTy => by
    unfold Memory.rootType loopRV at hTy
    unfold Memory.classAt Memory.layoutAt loopRV
    simp only [AList.lookup] at hTy ⊢
    match v with
    | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 => exact ⟨rfl, rfl, rfl⟩
    | v + 9 =>
      have hne : ∀ k, k < 19 → (({ id := k } : PlaceId) ≠ { id := 10 + (v + 9) }) := by
        intro k hk h; cases h; omega
      simp [Option.bind, AList.lookup, hne 10 (by omega), hne 11 (by omega), hne 12 (by omega),
        hne 13 (by omega), hne 14 (by omega), hne 15 (by omega), hne 16 (by omega),
        hne 17 (by omega), hne 18 (by omega)] at hTy
  regClassAboveBase := fun p hp => by
    unfold Memory.classAt loopRV at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 => cases hp
    | n + 10 => show 10 ≤ n + 10; omega
end

/-! ### The back edge under design (c) -/

/-- `rho` at the back-edge source `s11` under the zero-instruction `bind x (.move y)`:
`x` is re-pointed to `y`'s header register (value 1, register 11). `y` was moved. -/
def rho11 : Rho EarlyTy witnessLowering.literal := fun p =>
  if p = ⟨0⟩ then some ⟨tok, .value ⟨1⟩⟩
  else if p = ⟨2⟩ then some ⟨bt, .value ⟨0⟩⟩
  else if p = ⟨3⟩ then some ⟨tok, .value ⟨2⟩⟩
  else if p = ⟨5⟩ then some ⟨bt, .value ⟨3⟩⟩
  else if p = ⟨6⟩ then some ⟨bt, .value ⟨4⟩⟩
  else none

def RL : List Nat := [14, 12, 11, 10, 13]
/-- The `RegView` state at the end of `B_store` (no instruction for the `bind`). -/
def r11 : MemoryRegisters loopLanguage witnessProfile :=
  mq 2 2 [(14, F), (12, K), (11, K), (10, T), (13, T)] RL RL

theorem rho11_linear (x : PlaceId) (t : EarlyTy) (v : SSAValue EarlyTy t)
    (h : rho11 x = some ⟨t, .value v⟩) (hl : loopLanguage.operands.isCopy t = false) :
    (x = ⟨0⟩ ∧ v.id = 1) ∨ (x = ⟨3⟩ ∧ v.id = 2) := by
  unfold rho11 at h
  split at h
  · rename_i hx; cases h; exact Or.inl ⟨hx, rfl⟩
  split at h
  · cases h; exact absurd hl (by decide)
  split at h
  · rename_i hx; cases h; exact Or.inr ⟨hx, rfl⟩
  split at h
  · cases h; exact absurd hl (by decide)
  split at h
  · cases h; exact absurd hl (by decide)
  cases h

section
variable (o : Origin)

/-- **`R` holds at the back-edge source** under the zero-instruction move. -/
theorem loop_R11 (ext : Bool) :
    R (language := loopLanguage) (loopMem o) (loopRV o ext) 10 rho11 [] [] s11 r11 :=
  R.of_checkpoint {
    frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
    addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
    effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
    matKeysMat := (fun _ he => by cases he),
    initNodupMem := by decide, initNodupReg := by decide,
    ownBounded := Own.OwnIdsBounded.empty,
    noVirtAddrMem := fun _ _ => rfl, noVirtAddrReg := fun _ _ => rfl,
    noVirtMovedMem := (fun _ _ _ h => nomatch h),
    noVirtMovedReg := (fun _ _ _ h => nomatch h),
    noVirtZeroMem := fun _ _ hm => nomatch hm
    noVirtZeroReg := fun _ _ hm => nomatch hm
    matLiveAgree := fun p hp => absurd hp (loopMem_not_mat o p)
    matInitAgree := fun p hp => absurd hp (loopMem_not_mat o p)
    regLiveValid := fun p hp => by
      simp only [r11, mq, RL, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
        or_false] at hp
      rcases hp with rfl | rfl | rfl | rfl | rfl <;> exact Or.inr ⟨by decide, by with_unfolding_all rfl⟩
    virtAgree := fun x xTy hx hTy hxInit hTrk => by
      simp only [s11, mq, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
        or_false] at hxInit
      rcases hxInit with rfl | rfl | rfl | rfl | rfl
      · have hEq : bt = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨4⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : tok = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨2⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : tok = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨1⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : bt = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨0⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : bt = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨3⟩, rfl, rfl, by decide, by decide, rfl⟩
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := fun w wTy hwTy hwLin hwInit => by
      simp only [r11, mq, RL, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
        or_false, PlaceId.mk.injEq] at hwInit
      rcases hwInit with h | h | h | h | h
      · have hw : w = 4 := by omega
        subst hw
        have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
      · have hw : w = 2 := by omega
        subst hw
        have hEqTy : tok = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨3⟩, rfl, rfl, by decide, rfl⟩
      · have hw : w = 1 := by omega
        subst hw
        have hEqTy : tok = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨0⟩, rfl, rfl, by decide, rfl⟩
      · have hw : w = 0 := by omega
        subst hw
        have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
      · have hw : w = 3 := by omega
        subst hw
        have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
    linearRhoUnique := fun x z tx tz vx vz _ _ _ _ hlx hlz _ _ hrx hrz hid => by
      rcases rho11_linear x tx vx hrx hlx with ⟨rfl, h1⟩ | ⟨rfl, h1⟩ <;>
        rcases rho11_linear z tz vz hrz hlz with ⟨rfl, h2⟩ | ⟨rfl, h2⟩
      · rfl
      · omega
      · omega
      · rfl }
end

theorem begins_virtual_eq {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {mem : Memory lang profile} {s n : MemoryRegisters language profile}
    {r : PlaceId} {c : Nat} (h : mem.Begins s r n c) (hc : mem.classAt s.frame r = some .virtual) :
    n = {s with live := r :: s.live} := by
  obtain ⟨-, hCase⟩ := h
  rcases hCase with ⟨_, rfl⟩ | ⟨hm, _⟩
  · rfl
  · rw [hc] at hm; cases hm

theorem writeParams_nil_eq {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {mem : Memory lang profile} {s n : MemoryRegisters language profile} {c : Nat}
    (h : mem.WriteParams [] [] s n false c) : n = s := by
  cases h; rfl

theorem writeParams_nil_not_exhausting {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {mem : Memory lang profile} {s n : MemoryRegisters language profile} {c : Nat}
    (h : mem.WriteParams [] [] s n true c) : False := nomatch h

theorem started_fresh {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {mem : Memory lang profile} {s st : MemoryRegisters language profile}
    {r : PlaceId} {c : Nat}
    (h : if s.live.contains r then st = s else mem.Begins s r st c) (hr : s.live.contains r = false)
    (hc : mem.classAt s.frame r = some .virtual) : st = {s with live := r :: s.live} := by
  rw [hr] at h
  exact begins_virtual_eq h hc

theorem started_live {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {mem : Memory lang profile} {s st : MemoryRegisters language profile}
    {r : PlaceId} {c : Nat}
    (h : if s.live.contains r then st = s else mem.Begins s r st c) (hr : s.live.contains r = true) :
    st = s := by
  rw [hr] at h
  exact h

theorem virtual_params_fit {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {mem : Memory lang profile} {s : MemoryRegisters language profile}
    {params : List (Sigma (MemoryPlace language.operands.Ty))}
    (h : mem.freshLayouts s (params.map fun p => p.2.logical.root) = []) :
    mem.ParamSpaceFits params s := by
  unfold Memory.ParamSpaceFits
  rw [h]
  exact trivial

def loopSlots : List (EdgeSlot EarlyTy V) := [.virt bt ⟨2⟩ ⟨6⟩ F, .virt tok ⟨1⟩ ⟨7⟩ K]
def loopJs : List (JumpSlot EarlyTy V) := [⟨bt, ⟨2⟩, ⟨6⟩, ⟨0⟩, F⟩, ⟨tok, ⟨1⟩, ⟨7⟩, ⟨1⟩, K⟩]

section
variable (o : Origin)

/-- **The corrected step-3 side condition fails on this edge.** After the `Memory` edge (`s12`),
`x` is initialized and still renames to `y`'s header register (value 1), which the register jump
writes, but `x` is not a re-pointed parameter (`jumpXs loopJs = [first, y]`). This is exactly
`hPFresh` of `mixed_edge_simulates` (and of `register_jump_simulates`) for this edge. -/
theorem loop_pfresh_fails :
    ¬ (∀ j ∈ loopJs, ∀ z ∈ s12.initialized,
        (loopMem o).classAt (language := loopLanguage) s11.frame z = some .virtual →
        ∀ tz (r : SSAValue EarlyTy tz),
          EdgeSlot.rhoAfter rho11 loopSlots z = some ⟨tz, .value r⟩ → r.id = j.p.id →
          z ∈ jumpXs (language := loopLanguage) loopJs) := by
  intro h
  have hx := h ⟨tok, ⟨1⟩, ⟨7⟩, ⟨1⟩, K⟩ (by simp [loopJs]) ⟨0⟩ (by decide)
    (by with_unfolding_all rfl) tok ⟨1⟩ (by with_unfolding_all rfl) rfl
  exact absurd hx (by decide)

def qS0 : MemoryRegisters loopLanguage witnessProfile :=
  mq 4 0 [(14, F), (12, K), (11, K), (10, T), (13, T)] RL RL
def qC0 : MemoryRegisters loopLanguage witnessProfile :=
  mq 5 0 [(17, K), (16, F), (14, F), (11, K), (10, T), (13, T)] (17 :: 16 :: RL) [17, 16, 14, 11, 10, 13]

theorem rv_not_mat (ext : Bool) (p : PlaceId) :
    (loopRV o ext).metaView.classAt witnessFn p ≠ some .materialized := by
  intro hp
  unfold Memory.classAt loopRV at hp
  simp only [AList.lookup] at hp
  cases p with | mk n =>
  match n with
  | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 | 13 | 14 | 15 | 16 | 17 | 18 => cases hp
  | n + 19 => cases hp

/-- **Every `RegView` run of design (c) through the split is stuck at the register jump.**
From `r11` (related to `s11` by `R`, `loop_R11`), entering the split block and taking the
capture jump are forced (any exhaustion flag), and then no register jump to `B1` exists, for
either exhaustion flag: `B1`'s parameter register 11 is still initialized (it holds `x`'s token),
and `Writes` refuses to overwrite an initialized non-Copy register. Meanwhile `Memory` takes the
same edge (`run_jump2`) and the program returns (`run_exit`, `run_returns`). -/
theorem loop_split_stuck :
    ∀ qS qC e1 e2,
      (loopRV o false).metaView.Transfer (language := loopLanguage) ⟨⟨4⟩, []⟩ r11 qS e1 →
      (loopRV o false).metaView.Transfer (language := loopLanguage)
        ⟨⟨5⟩, [⟨bt, rp 14⟩, ⟨tok, rm 12⟩]⟩ qS qC e2 →
      ¬ ∃ n e, (loopRV o false).metaView.Transfer (language := loopLanguage)
        ⟨⟨1⟩, [⟨bt, rp 16⟩, ⟨tok, rm 17⟩]⟩ qC n e := by
  intro qS qC e1 e2 h1 h2
  -- enter S
  obtain ⟨vals1, aR1, blk1, hRead1, hBlk1, _, hPO1⟩ := h1
  have hR1 : (loopRV o false).metaView.readOperands (language := loopLanguage) [] r11 = some ([], r11) := rfl
  rw [hR1] at hRead1
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hRead1)
  have hB1 : (loopRV o false).metaView.blockAt (language := loopLanguage) { r11 with block := ⟨4⟩ } =
      some ⟨⟨4⟩, [], [], .jump ⟨⟨5⟩, [⟨bt, rp 14⟩, ⟨tok, rm 12⟩]⟩, []⟩ := by
    with_unfolding_all rfl
  rw [hB1] at hBlk1
  obtain rfl := Option.some.inj hBlk1
  have hqS : qS = qS0 := by
    cases e1
    · simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte] at hPO1
      exact writeParams_nil_eq hPO1
    · simp only [Memory.ParamOutcome, ↓reduceIte] at hPO1
      exact (writeParams_nil_not_exhausting hPO1.1).elim
  subst hqS
  -- the capture jump
  obtain ⟨vals2, aR2, blk2, hRead2, hBlk2, _, hPO2⟩ := h2
  have hR2 : (loopRV o false).metaView.readOperands (language := loopLanguage)
      [⟨bt, rp 14⟩, ⟨tok, rm 12⟩] qS0 =
      some ([F, K], mq 4 0 [(14, F), (11, K), (10, T), (13, T)] RL [14, 11, 10, 13]) := by
    with_unfolding_all rfl
  rw [hR2] at hRead2
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hRead2)
  have hB2 : (loopRV o false).metaView.blockAt (language := loopLanguage) { qS0 with block := ⟨5⟩ } =
      some ⟨⟨5⟩, [⟨bt, vp 16⟩, ⟨tok, vp 17⟩], [], .jump ⟨⟨1⟩, [⟨bt, rp 16⟩, ⟨tok, rm 17⟩]⟩, []⟩ := by
    with_unfolding_all rfl
  rw [hB2] at hBlk2
  obtain rfl := Option.some.inj hBlk2
  have hqC : qC = qC0 := by
    cases e2
    · simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte] at hPO2
      obtain ⟨st1, sd1, hBeg1, hWr1, hRest⟩ := WriteParams.cons_inv hPO2
      obtain ⟨st2, sd2, hBeg2, hWr2, hNil⟩ := WriteParams.cons_inv hRest
      have hst1 : st1 = mq 5 0 [(14, F), (11, K), (10, T), (13, T)] (16 :: RL) [14, 11, 10, 13] :=
        started_fresh hBeg1 (by decide) (by with_unfolding_all rfl)
      subst hst1
      have hsd1 := hWr1.2.2.1
      rw [show (loopRV o false).metaView.writeValue (language := loopLanguage)
          (mq 5 0 [(14, F), (11, K), (10, T), (13, T)] (16 :: RL) [14, 11, 10, 13]) (vp 16 (ty := bt)) F =
          some (mq 5 0 [(16, F), (14, F), (11, K), (10, T), (13, T)] (16 :: RL) [16, 14, 11, 10, 13]) by
        with_unfolding_all rfl] at hsd1
      obtain rfl := Option.some.inj hsd1
      have hst2 : st2 = mq 5 0 [(16, F), (14, F), (11, K), (10, T), (13, T)] (17 :: 16 :: RL)
          [16, 14, 11, 10, 13] :=
        started_fresh hBeg2 (by decide) (by with_unfolding_all rfl)
      subst hst2
      have hsd2 := hWr2.2.2.1
      rw [show (loopRV o false).metaView.writeValue (language := loopLanguage)
          (mq 5 0 [(16, F), (14, F), (11, K), (10, T), (13, T)] (17 :: 16 :: RL) [16, 14, 11, 10, 13])
          (vp 17 (ty := tok)) K = some qC0 by with_unfolding_all rfl] at hsd2
      obtain rfl := Option.some.inj hsd2
      exact writeParams_nil_eq hNil
    · simp only [Memory.ParamOutcome, ↓reduceIte] at hPO2
      exact absurd (virtual_params_fit (by with_unfolding_all rfl)) hPO2.2.2
  subst hqC
  -- the register jump
  rintro ⟨n, e, vals3, aR3, blk3, hRead3, hBlk3, _, hPO3⟩
  have hR3 : (loopRV o false).metaView.readOperands (language := loopLanguage)
      [⟨bt, rp 16⟩, ⟨tok, rm 17⟩] qC0 =
      some ([F, K], mq 5 0 [(16, F), (14, F), (11, K), (10, T), (13, T)] (17 :: 16 :: RL)
        [16, 14, 11, 10, 13]) := by
    with_unfolding_all rfl
  rw [hR3] at hRead3
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hRead3)
  have hB3 : (loopRV o false).metaView.blockAt (language := loopLanguage) { qC0 with block := ⟨1⟩ } =
      some ⟨⟨1⟩, [⟨bt, vp 10⟩, ⟨tok, vp 11⟩], [], .branch (rp 10 (ty := bt)) ⟨⟨2⟩, []⟩ ⟨⟨3⟩, []⟩, []⟩ := by
    with_unfolding_all rfl
  rw [hB3] at hBlk3
  obtain rfl := Option.some.inj hBlk3
  cases e
  · simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte] at hPO3
    obtain ⟨st1, sd1, hBeg1, hWr1, hRest⟩ := WriteParams.cons_inv hPO3
    obtain ⟨st2, sd2, hBeg2, hWr2, _⟩ := WriteParams.cons_inv hRest
    have hst1 : st1 = mq 1 0 [(16, F), (14, F), (11, K), (10, T), (13, T)] (17 :: 16 :: RL)
        [16, 14, 11, 10, 13] :=
      started_live hBeg1 (by decide)
    subst hst1
    have hsd1 := hWr1.2.2.1
    rw [show (loopRV o false).metaView.writeValue (language := loopLanguage)
        (mq 1 0 [(16, F), (14, F), (11, K), (10, T), (13, T)] (17 :: 16 :: RL) [16, 14, 11, 10, 13])
        (vp 10 (ty := bt)) F =
        some (mq 1 0 [(10, F), (16, F), (14, F), (11, K), (13, T)] (17 :: 16 :: RL) [16, 14, 11, 10, 13]) by
      with_unfolding_all rfl] at hsd1
    obtain rfl := Option.some.inj hsd1
    have hst2 : st2 = mq 1 0 [(10, F), (16, F), (14, F), (11, K), (13, T)] (17 :: 16 :: RL)
        [16, 14, 11, 10, 13] :=
      started_live hBeg2 (by decide)
    subst hst2
    have hCopy := hWr2.1.2 (by with_unfolding_all rfl)
    exact absurd hCopy (by decide)
  · simp only [Memory.ParamOutcome, ↓reduceIte] at hPO3
    exact absurd (virtual_params_fit (by with_unfolding_all rfl)) hPO3.2.2
end

/-! ### The proposed extension: capture the displaced alias -/

def rho12 : Rho EarlyTy witnessLowering.literal := fun p =>
  if p = ⟨0⟩ then some ⟨tok, .value ⟨8⟩⟩
  else if p = ⟨1⟩ then some ⟨tok, .value ⟨1⟩⟩
  else if p = ⟨2⟩ then some ⟨bt, .value ⟨0⟩⟩
  else if p = ⟨3⟩ then some ⟨tok, .value ⟨2⟩⟩
  else if p = ⟨5⟩ then some ⟨bt, .value ⟨3⟩⟩
  else if p = ⟨6⟩ then some ⟨bt, .value ⟨4⟩⟩
  else none

def XL : List Nat := 18 :: 17 :: 16 :: RL
def qCx : MemoryRegisters loopLanguage witnessProfile :=
  mq 5 0 [(18, K), (17, K), (16, F), (14, F), (10, T), (13, T)] XL [18, 17, 16, 14, 10, 13]
/-- The `RegView` state after the extended edge. -/
def n1 : MemoryRegisters loopLanguage witnessProfile :=
  mq 1 0 [(11, K), (10, F), (18, K), (16, F), (14, F), (13, T)] XL [11, 18, 16, 14, 10, 13]
def n2 : MemoryRegisters loopLanguage witnessProfile :=
  mq 3 0 [(11, K), (10, F), (18, K), (16, F), (14, F), (13, T)] XL [11, 18, 16, 14, 10, 13]
def n3 : MemoryRegisters loopLanguage witnessProfile :=
  mq 3 1 [(11, K), (10, F), (18, K), (16, F), (14, F), (13, T)] (15 :: XL) [11, 18, 16, 14, 10, 13]
def n4 : MemoryRegisters loopLanguage witnessProfile :=
  mq 3 2 [(15, Z), (10, F), (16, F), (14, F), (13, T)] (15 :: XL) [15, 16, 14, 10, 13]

theorem rho12_linear (x : PlaceId) (t : EarlyTy) (v : SSAValue EarlyTy t)
    (h : rho12 x = some ⟨t, .value v⟩) (hl : loopLanguage.operands.isCopy t = false) :
    (x = ⟨0⟩ ∧ v.id = 8) ∨ (x = ⟨1⟩ ∧ v.id = 1) ∨ (x = ⟨3⟩ ∧ v.id = 2) := by
  unfold rho12 at h
  split at h
  · rename_i hx; cases h; exact Or.inl ⟨hx, rfl⟩
  split at h
  · rename_i hx; cases h; exact Or.inr (Or.inl ⟨hx, rfl⟩)
  split at h
  · cases h; exact absurd hl (by decide)
  split at h
  · rename_i hx; cases h; exact Or.inr (Or.inr ⟨hx, rfl⟩)
  split at h
  · cases h; exact absurd hl (by decide)
  split at h
  · cases h; exact absurd hl (by decide)
  cases h

section
variable (o : Origin)

/-- **The extended edge simulates.** `RegView` takes the split edge with `c_x` (three steps:
enter `S`, the capture jump also moving register 11 into `c_x` = 18, the register jump), while
`Memory` takes the source edge `s11 → s12`; `R` holds at both ends, with `x` re-pointed to
`c_x` and `y` to its header register. -/
theorem loop_ext_edge :
    R (language := loopLanguage) (loopMem o) (loopRV o true) 10 rho11 [] [] s11 r11 ∧
    (loopMem o).Step (language := loopLanguage) s11 s12 ∧
    (loopRV o true).metaView.Step (language := loopLanguage) r11 qS0 ∧
    (loopRV o true).metaView.Step (language := loopLanguage) qS0 qCx ∧
    (loopRV o true).metaView.Step (language := loopLanguage) qCx n1 ∧
    R (language := loopLanguage) (loopMem o) (loopRV o true) 10 rho12 [] [] s12 n1 := by
  refine ⟨loop_R11 o true, run_jump2 o, ?_, ?_, ?_, ?_⟩
  · refine step_ctrl (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], r11, _, rfl, by with_unfolding_all rfl, rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    exact .nil _
  · refine step_ctrl (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[F, K, K], mq 4 0 [(14, F), (10, T), (13, T)] RL [14, 10, 13], _, by with_unfolding_all rfl,
      by with_unfolding_all rfl, rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    refine .cons (started := mq 5 0 [(14, F), (10, T), (13, T)] (16 :: RL) [14, 10, 13])
      (stored := mq 5 0 [(16, F), (14, F), (10, T), (13, T)] (16 :: RL) [16, 14, 10, 13]) ?_ (by vwrites) ?_
    · show (if (mq 5 0 [(14, F), (10, T), (13, T)] RL [14, 10, 13]).live.contains ⟨16⟩ then _ else _)
      rw [show (mq 5 0 [(14, F), (10, T), (13, T)] RL [14, 10, 13]).live.contains ⟨16⟩ = false by decide]
      exact ⟨by decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
    refine .cons (started := mq 5 0 [(16, F), (14, F), (10, T), (13, T)] (17 :: 16 :: RL) [16, 14, 10, 13])
      (stored := mq 5 0 [(17, K), (16, F), (14, F), (10, T), (13, T)] (17 :: 16 :: RL) [17, 16, 14, 10, 13])
      ?_ (by vwrites) ?_
    · show (if (mq 5 0 [(16, F), (14, F), (10, T), (13, T)] (16 :: RL) [16, 14, 10, 13]).live.contains ⟨17⟩
        then _ else _)
      rw [show (mq 5 0 [(16, F), (14, F), (10, T), (13, T)] (16 :: RL) [16, 14, 10, 13]).live.contains ⟨17⟩
        = false by decide]
      exact ⟨by decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
    refine .cons (started := mq 5 0 [(17, K), (16, F), (14, F), (10, T), (13, T)] XL [17, 16, 14, 10, 13])
      (stored := qCx) ?_ (by vwrites) (.nil qCx)
    show (if (mq 5 0 [(17, K), (16, F), (14, F), (10, T), (13, T)] (17 :: 16 :: RL)
      [17, 16, 14, 10, 13]).live.contains ⟨18⟩ then _ else _)
    rw [show (mq 5 0 [(17, K), (16, F), (14, F), (10, T), (13, T)] (17 :: 16 :: RL)
      [17, 16, 14, 10, 13]).live.contains ⟨18⟩ = false by decide]
    exact ⟨by decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
  · refine step_ctrl (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[F, K], mq 5 0 [(18, K), (16, F), (14, F), (10, T), (13, T)] XL [18, 16, 14, 10, 13], _,
      by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    refine .cons (started := mq 1 0 [(18, K), (16, F), (14, F), (10, T), (13, T)] XL [18, 16, 14, 10, 13])
      (stored := mq 1 0 [(10, F), (18, K), (16, F), (14, F), (13, T)] XL [18, 16, 14, 10, 13])
      ?_ (by vwrites) ?_
    · show (if (mq 1 0 [(18, K), (16, F), (14, F), (10, T), (13, T)] XL [18, 16, 14, 10, 13]).live.contains
        ⟨10⟩ then _ else _)
      rw [show (mq 1 0 [(18, K), (16, F), (14, F), (10, T), (13, T)] XL [18, 16, 14, 10, 13]).live.contains
        ⟨10⟩ = true by decide]
      rfl
    refine .cons (started := mq 1 0 [(10, F), (18, K), (16, F), (14, F), (13, T)] XL [18, 16, 14, 10, 13])
      (stored := n1) ?_ (by vwrites) (.nil n1)
    show (if (mq 1 0 [(10, F), (18, K), (16, F), (14, F), (13, T)] XL [18, 16, 14, 10, 13]).live.contains
      ⟨11⟩ then _ else _)
    rw [show (mq 1 0 [(10, F), (18, K), (16, F), (14, F), (13, T)] XL [18, 16, 14, 10, 13]).live.contains
      ⟨11⟩ = true by decide]
    rfl
  · exact R.of_checkpoint {
      frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
      addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
      effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
      matKeysMat := (fun _ he => by cases he),
      initNodupMem := by decide, initNodupReg := by decide,
      ownBounded := Own.OwnIdsBounded.empty,
      noVirtAddrMem := fun _ _ => rfl, noVirtAddrReg := fun _ _ => rfl,
      noVirtMovedMem := (fun _ _ _ h => nomatch h),
      noVirtMovedReg := (fun _ _ _ h => nomatch h),
      noVirtZeroMem := fun _ _ hm => nomatch hm
      noVirtZeroReg := fun _ _ hm => nomatch hm
      matLiveAgree := fun p hp => absurd hp (loopMem_not_mat o p)
      matInitAgree := fun p hp => absurd hp (loopMem_not_mat o p)
      regLiveValid := fun p hp => by
        simp only [n1, mq, XL, RL, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
          or_false] at hp
        rcases hp with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl <;>
          exact Or.inr ⟨by decide, by with_unfolding_all rfl⟩
      virtAgree := fun x xTy hx hTy hxInit hTrk => by
        simp only [s12, mq, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
          or_false] at hxInit
        rcases hxInit with rfl | rfl | rfl | rfl | rfl
        · have hEq : tok = xTy := Option.some.inj hTy
          subst hEq
          exact ⟨.value ⟨1⟩, rfl, rfl, by decide, by decide, rfl⟩
        · have hEq : bt = xTy := Option.some.inj hTy
          subst hEq
          exact ⟨.value ⟨4⟩, rfl, rfl, by decide, by decide, rfl⟩
        · have hEq : tok = xTy := Option.some.inj hTy
          subst hEq
          exact ⟨.value ⟨8⟩, rfl, rfl, by decide, by decide, rfl⟩
        · have hEq : bt = xTy := Option.some.inj hTy
          subst hEq
          exact ⟨.value ⟨0⟩, rfl, rfl, by decide, by decide, rfl⟩
        · have hEq : bt = xTy := Option.some.inj hTy
          subst hEq
          exact ⟨.value ⟨3⟩, rfl, rfl, by decide, by decide, rfl⟩
      pendingAgree := fun _ h => nomatch h
      pendingNodup := List.nodup_nil
      pendingDisjointRho := fun _ h => nomatch h
      linearOwned := fun w wTy hwTy hwLin hwInit => by
        simp only [n1, mq, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
          or_false, PlaceId.mk.injEq] at hwInit
        rcases hwInit with h | h | h | h | h | h
        · have hw : w = 1 := by omega
          subst hw
          have hEqTy : tok = wTy := Option.some.inj hwTy; subst hEqTy
          exact Or.inr ⟨⟨1⟩, rfl, rfl, by decide, rfl⟩
        · have hw : w = 8 := by omega
          subst hw
          have hEqTy : tok = wTy := Option.some.inj hwTy; subst hEqTy
          exact Or.inr ⟨⟨0⟩, rfl, rfl, by decide, rfl⟩
        · have hw : w = 6 := by omega
          subst hw
          have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
        · have hw : w = 4 := by omega
          subst hw
          have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
        · have hw : w = 0 := by omega
          subst hw
          have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
        · have hw : w = 3 := by omega
          subst hw
          have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
      linearRhoUnique := fun x z tx tz vx vz _ _ _ _ hlx hlz hix hiz hrx hrz hid => by
        rcases rho12_linear x tx vx hrx hlx with ⟨rfl, h1⟩ | ⟨rfl, h1⟩ | ⟨rfl, h1⟩ <;>
          rcases rho12_linear z tz vz hrz hlz with ⟨rfl, h2⟩ | ⟨rfl, h2⟩ | ⟨rfl, h2⟩ <;>
          first | rfl | omega | exact absurd hix (by decide) | exact absurd hiz (by decide) }

/-- **The extended lowering then finishes like the source.** From `n1`, `RegView` branches to
`B_exit`, consumes `c_x` and `y`'s register, and reaches a `returned` observation. -/
theorem loop_ext_returns :
    (loopRV o true).metaView.Step (language := loopLanguage) n1 n2 ∧
    (loopRV o true).metaView.Step (language := loopLanguage) n2 n3 ∧
    (loopRV o true).metaView.Step (language := loopLanguage) n3 n4 ∧
    ∃ status, (loopRV o true).metaView.terminalObservation (language := loopLanguage) n4 =
      some (.returned status ByteArray.empty) := by
  refine ⟨?_, ?_, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
  · refine step_ctrl (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨F, n1, false, by with_unfolding_all rfl, rfl, ?_⟩
    refine ⟨[], n1, _, rfl, by with_unfolding_all rfl, rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    exact .nil _
  · refine step_inst (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    exact ⟨_, ⟨by decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩, rfl⟩
  · refine step_inst (language := loopLanguage) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[K, K], mq 3 1 [(10, F), (16, F), (14, F), (13, T)] (15 :: XL) [16, 14, 10, 13], [], Z, [],
      Memory.operationStore (mq 3 1 [(10, F), (16, F), (14, F), (13, T)] (15 :: XL) [16, 14, 10, 13]) false,
      mq 3 1 [(15, Z), (10, F), (16, F), (14, F), (13, T)] (15 :: XL) [15, 16, 14, 10, 13],
      by with_unfolding_all rfl, rfl, rfl,
      Or.inr (Or.inr (Or.inr ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩)), rfl, ?_, rfl⟩
    vwrites
end

section
variable (o : Origin)

/-- **Item 6 summary.** The source is safe and returns; at the back-edge source `R` holds
under the zero-instruction move; design (c)'s side condition fails and its split run is stuck;
the displaced-alias capture restores `R` across the edge. -/
theorem loop_capture_split_obstruction :
    (loopMem o).Initial (language := loopLanguage) (mq 0 0 [] [] []) ∧
    (∃ status, (loopMem o).terminalObservation (language := loopLanguage) s15 =
      some (.returned status ByteArray.empty)) ∧
    R (language := loopLanguage) (loopMem o) (loopRV o false) 10 rho11 [] [] s11 r11 ∧
    (loopMem o).Step (language := loopLanguage) s11 s12 ∧
    ¬ (∀ j ∈ loopJs, ∀ z ∈ s12.initialized,
        (loopMem o).classAt (language := loopLanguage) s11.frame z = some .virtual →
        ∀ tz (r : SSAValue EarlyTy tz),
          EdgeSlot.rhoAfter rho11 loopSlots z = some ⟨tz, .value r⟩ → r.id = j.p.id →
          z ∈ jumpXs (language := loopLanguage) loopJs) ∧
    (∀ qS qC e1 e2,
      (loopRV o false).metaView.Transfer (language := loopLanguage) ⟨⟨4⟩, []⟩ r11 qS e1 →
      (loopRV o false).metaView.Transfer (language := loopLanguage)
        ⟨⟨5⟩, [⟨bt, rp 14⟩, ⟨tok, rm 12⟩]⟩ qS qC e2 →
      ¬ ∃ n e, (loopRV o false).metaView.Transfer (language := loopLanguage)
        ⟨⟨1⟩, [⟨bt, rp 16⟩, ⟨tok, rm 17⟩]⟩ qC n e) ∧
    R (language := loopLanguage) (loopMem o) (loopRV o true) 10 rho12 [] [] s12 n1 :=
  ⟨(run_b0 o).1, run_returns o, loop_R11 o false, run_jump2 o, loop_pfresh_fails o,
    loop_split_stuck o, (loop_ext_edge o).2.2.2.2.2⟩
end

end LoopWitness
end Concrete.Memory.SSARenamingSpike
