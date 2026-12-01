import Concrete.Memory.SSARenamingLoopWitness
import Concrete.Memory.SSARenamingTermClause

/-!
# The valid loop variant through carried header parameters (IR1 spike, unsealed)

`LoopWitness.loopMem` is not a valid input (`loopMem_invalid`): `B_exit` consumes `x`, which
is unbound on `B0 → B1 → B_exit`. The valid variant binds `x` in `B0`, and `B_store` consumes
it before the zero-instruction `bind x (.move y)`:

```
B0:            begin x; x = makeTok(); begin w; w = makeTok(); begin t; t = yes()
               jump B1(first := copy t, y := move w)
B1(first, y):  branch first ? B_store : B_exit
B_store:       begin d; d = eat(move x); bind x (.move y); w = makeTok(); begin f; f = no()
               jump B1(first := copy f, y := move w)
B_exit:        begin r; r = consume(move x, move y); ret copy r
```

- `carMem_definitelyBound`: the checker accepts it. `carMem_incoming`: the certificate's least
  incoming set at `B1` is `{x}`, so `x` is `B1`'s carried root.
- `nocarry_fails`: without carried parameters, the step-3 side condition fails on the back edge
  and the two edges disagree on `x` at the join.
- With `x` carried (`carRV`): both edges take the same capture split, which captures `x`
  with the arguments and writes `B1`'s header register 12 for it. `R` holds at both ends of
  both edges (`car_R_b0end`, `car_R_entry`, `car_R_back_src`, `car_R_back`) with **one** entry
  `rho` of `B1` (`rhoB1`). The lowering runs from its initial state to a `returned`
  observation, like the source (`car_loop`).

The program is closed (origin `oc`) so that the kernel evaluates the checker on it.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace LoopCarried
open Concrete.Interfaces
open Concrete.Contracts (Steps)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface
open LoopWitness (u8 tok bt vp nullOp)

/-- The loop language with an extra one-token consumer `eat`. -/
abbrev carLanguage : CoreLanguage :=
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
       (op = .named ⟨"eat"⟩ ∧ inputs = [tok] ∧ output = u8 ∧
        values = [.other witnessLinDecl] ∧ addresses = [] ∧
        result = .scalar (.int .u8 0) ∧ effects = [] ∧ after = before) ∨
       (op = .named ⟨"consume"⟩ ∧ inputs = [tok, tok] ∧ output = u8 ∧
        values = [.other witnessLinDecl, .other witnessLinDecl] ∧ addresses = [] ∧
        result = .scalar (.int .u8 0) ∧ effects = [] ∧ after = before))
    preservesResidentHandles := by
      intro _ _ _ _ _ _ _ before _ _ after h hwf
      rcases h with ⟨_, _, _, _, _, _, _, rfl⟩ | ⟨_, _, _, _, _, _, _, rfl⟩ |
          ⟨_, _, _, _, _, _, _, rfl⟩ | ⟨_, _, _, _, _, _, _, rfl⟩ | ⟨_, _, _, _, _, _, _, rfl⟩ <;>
        exact ⟨hwf, Nat.le_refl _, fun _ _ hb hl => ⟨_, hb, hl, rfl, rfl, rfl, rfl⟩⟩ }

/-- The origin attached to every instruction of the witness. The program is closed so that
the kernel can evaluate `checkDefinitelyBound` on it. -/
def oc : Origin := ⟨⟨0⟩, ⟨⟨0⟩, 0, 2, 1, 1⟩, ⟨.function witnessFn, ⟨[]⟩⟩⟩

/-- The valid variant. Locals: `x : tok` 0, `y : tok` 1 (header param), `first : bool` 2
(header param), `w : tok` 3, `r : u8` 4, `t : bool` 5, `f : bool` 6, `d : u8` 7. -/
def carMem (o : Origin := oc) : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩)]
  functions := [(witnessFn,
    [(⟨0⟩, tok), (⟨1⟩, tok), (⟨2⟩, bt), (⟨3⟩, tok), (⟨4⟩, u8), (⟨5⟩, bt), (⟨6⟩, bt), (⟨7⟩, u8)],
    ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], [⟨o, .beginLifetime ⟨0⟩⟩, nullOp o "makeTok" tok 0,
          ⟨o, .beginLifetime ⟨3⟩⟩, nullOp o "makeTok" tok 3,
          ⟨o, .beginLifetime ⟨5⟩⟩, nullOp o "yes" bt 5],
        .jump ⟨⟨1⟩, [⟨bt, .copy (vp 5)⟩, ⟨tok, .move (vp 3)⟩]⟩, []⟩,
      ⟨⟨1⟩, [⟨bt, vp 2⟩, ⟨tok, vp 1⟩], [],
        .branch (.copy (vp 2 (ty := bt))) ⟨⟨2⟩, []⟩ ⟨⟨3⟩, []⟩, []⟩,
      ⟨⟨2⟩, [], [⟨o, .beginLifetime ⟨7⟩⟩,
          ⟨o, .op (ty := u8) (vp 7) (opcode := .named ⟨"eat"⟩) ()
            (.cons (.move (vp 0 (ty := tok))) .nil) [] []⟩,
          ⟨o, .bind (ty := tok) (vp 0) (.move (vp 1))⟩, nullOp o "makeTok" tok 3,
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
      (⟨5⟩, .virtual), (⟨6⟩, .virtual), (⟨7⟩, .virtual)])]
  mutableLocals := [(witnessFn, [⟨2⟩])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

theorem carMem_definitelyBound :
    carMem.checkDefinitelyBound (language := carLanguage) = true := by decide +kernel

/-- The certificate's least incoming set at the header `B1` is `{x}`: `x` is the only root
bound on arrival that is not a header parameter, so it is the carried root of `B1`. At
`B_exit` it is `{x, y}`. -/
theorem carMem_incoming :
    (letI := carLanguage.typeDecidableEq
     (carMem.functions.head?.map fun f =>
      ((f.2.2.incomingBindings carLanguage.operands.isCopy ⟨1⟩).map (·.1),
       (f.2.2.incomingBindings carLanguage.operands.isCopy ⟨3⟩).map (·.1)))) =
      some ([⟨0⟩], [⟨0⟩, ⟨1⟩]) := by decide +kernel

abbrev V := carLanguage.operands.Val
def K : V := .other witnessLinDecl
def T : V := .scalar (.bool true)
def F : V := .scalar (.bool false)
def Z : V := .scalar (.int .u8 0)

def cq (blk instr : Nat) (vv : List (Nat × V)) (live init : List Nat) :
    MemoryRegisters carLanguage witnessProfile :=
  ⟨⟨witnessFn, ⟨blk⟩, instr, vv.map (fun e => (⟨e.1⟩, e.2)), [], live.map PlaceId.mk,
      init.map PlaceId.mk, [], [], []⟩,
    Mem.Memory.empty, [], [], {}, 0, false⟩

theorem c_begin {mem : Memory witnessLowering witnessProfile}
    (blk i : Nat) (vv : List (Nat × V)) (live init : List Nat) (p : Nat)
    (hB : ∃ b, mem.blockAt (language := carLanguage) (cq blk i vv live init) = some b ∧
      b.body[i]? = some ⟨oc, .beginLifetime ⟨p⟩⟩)
    (hCls : mem.classAt witnessFn ⟨p⟩ = some .virtual) (hNot : p ∉ live) :
    mem.Step (language := carLanguage) (cq blk i vv live init) (cq blk (i + 1) vv (p :: live) init) := by
  obtain ⟨b, hB, hOp⟩ := hB
  refine LoopWitness.step_inst (language := carLanguage) hB hOp rfl rfl ?_
  refine ⟨_, ⟨?_, Or.inl ⟨hCls, rfl⟩⟩, rfl⟩
  simp only [cq, List.mem_map]
  rintro ⟨q, hq, hEq⟩
  cases hEq
  exact hNot hq

/-! ### The source runs safely and returns -/

def L1 : List Nat := [1, 2, 5, 3, 0]
def L2 : List Nat := [6, 7, 1, 2, 5, 3, 0]
/-- The end of `B0`: `x`, `w` and `t` are bound. -/
def c6 : MemoryRegisters carLanguage witnessProfile := cq 0 6 [(5, T), (3, K), (0, K)] [5, 3, 0] [5, 3, 0]
def c7 : MemoryRegisters carLanguage witnessProfile := cq 1 0 [(1, K), (2, T), (5, T), (0, K)] L1 [1, 2, 5, 0]
def c8 : MemoryRegisters carLanguage witnessProfile := cq 2 0 [(1, K), (2, T), (5, T), (0, K)] L1 [1, 2, 5, 0]
def c10 : MemoryRegisters carLanguage witnessProfile :=
  cq 2 2 [(7, Z), (1, K), (2, T), (5, T)] (7 :: L1) [7, 1, 2, 5]
def c11b : MemoryRegisters carLanguage witnessProfile :=
  cq 2 3 [(0, K), (7, Z), (2, T), (5, T)] (7 :: L1) [0, 7, 2, 5]
def c12b : MemoryRegisters carLanguage witnessProfile :=
  cq 2 4 [(3, K), (0, K), (7, Z), (2, T), (5, T)] (7 :: L1) [3, 0, 7, 2, 5]
/-- The back-edge source: `x` holds the token that came in as `y`. -/
def c11 : MemoryRegisters carLanguage witnessProfile :=
  cq 2 6 [(6, F), (3, K), (0, K), (7, Z), (2, T), (5, T)] L2 [6, 3, 0, 7, 2, 5]
def c12 : MemoryRegisters carLanguage witnessProfile :=
  cq 1 0 [(1, K), (2, F), (6, F), (0, K), (7, Z), (5, T)] L2 [1, 6, 0, 7, 2, 5]
def c13 : MemoryRegisters carLanguage witnessProfile :=
  cq 3 0 [(1, K), (2, F), (6, F), (0, K), (7, Z), (5, T)] L2 [1, 6, 0, 7, 2, 5]
def c14 : MemoryRegisters carLanguage witnessProfile :=
  cq 3 1 [(1, K), (2, F), (6, F), (0, K), (7, Z), (5, T)] (4 :: L2) [1, 6, 0, 7, 2, 5]
def c15 : MemoryRegisters carLanguage witnessProfile :=
  cq 3 2 [(4, Z), (2, F), (6, F), (7, Z), (5, T)] (4 :: L2) [4, 6, 7, 2, 5]

theorem car_b0 :
    carMem.Initial (language := carLanguage) (cq 0 0 [] [] []) ∧
    carMem.Step (language := carLanguage) (cq 0 0 [] [] []) (cq 0 1 [] [0] []) ∧
    carMem.Step (language := carLanguage) (cq 0 1 [] [0] []) (cq 0 2 [(0, K)] [0] [0]) ∧
    carMem.Step (language := carLanguage) (cq 0 2 [(0, K)] [0] [0]) (cq 0 3 [(0, K)] [3, 0] [0]) ∧
    carMem.Step (language := carLanguage) (cq 0 3 [(0, K)] [3, 0] [0])
      (cq 0 4 [(3, K), (0, K)] [3, 0] [3, 0]) ∧
    carMem.Step (language := carLanguage) (cq 0 4 [(3, K), (0, K)] [3, 0] [3, 0])
      (cq 0 5 [(3, K), (0, K)] [5, 3, 0] [3, 0]) ∧
    carMem.Step (language := carLanguage) (cq 0 5 [(3, K), (0, K)] [5, 3, 0] [3, 0]) c6 := by
  refine ⟨⟨rfl, rfl, ⟨_, by with_unfolding_all rfl, rfl⟩, ⟨_, by with_unfolding_all rfl, rfl⟩,
    rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · exact c_begin 0 0 [] [] [] 0 ⟨_, by with_unfolding_all rfl, rfl⟩ (by with_unfolding_all rfl) (by decide)
  · refine LoopWitness.step_inst (language := carLanguage) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], K, [], Memory.operationStore (cq 0 1 [] [0] []) false,
      cq 0 1 [(0, K)] [0] [0], by with_unfolding_all rfl, rfl, rfl,
      Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    exact Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
      (by with_unfolding_all rfl) (by with_unfolding_all rfl)
  · exact c_begin 0 2 _ _ _ 3 ⟨_, by with_unfolding_all rfl, rfl⟩ (by with_unfolding_all rfl) (by decide)
  · refine LoopWitness.step_inst (language := carLanguage) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], K, [], Memory.operationStore (cq 0 3 [(0, K)] [3, 0] [0]) false,
      cq 0 3 [(3, K), (0, K)] [3, 0] [3, 0], by with_unfolding_all rfl, rfl, rfl,
      Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    exact Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
      (by with_unfolding_all rfl) (by with_unfolding_all rfl)
  · exact c_begin 0 4 _ _ _ 5 ⟨_, by with_unfolding_all rfl, rfl⟩ (by with_unfolding_all rfl) (by decide)
  · refine LoopWitness.step_inst (language := carLanguage) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], T, [], Memory.operationStore (cq 0 5 [(3, K), (0, K)] [5, 3, 0] [3, 0]) false,
      cq 0 5 [(5, T), (3, K), (0, K)] [5, 3, 0] [5, 3, 0], by with_unfolding_all rfl, rfl, rfl,
      Or.inr (Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩), rfl, ?_, rfl⟩
    exact Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
      (by with_unfolding_all rfl) (by with_unfolding_all rfl)

theorem car_jump1 : carMem.Step (language := carLanguage) c6 c7 := by
  refine LoopWitness.step_ctrl (language := carLanguage) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
  refine ⟨[T, K], cq 0 6 [(5, T), (0, K)] [5, 3, 0] [5, 0], _, by with_unfolding_all rfl,
    by with_unfolding_all rfl, rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  refine .cons (started := cq 1 0 [(5, T), (0, K)] [2, 5, 3, 0] [5, 0])
    (stored := cq 1 0 [(2, T), (5, T), (0, K)] [2, 5, 3, 0] [2, 5, 0]) ?_
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) ?_
  · show (if (cq 1 0 [(5, T), (0, K)] [5, 3, 0] [5, 0]).live.contains ⟨2⟩ then _ else _)
    rw [show (cq 1 0 [(5, T), (0, K)] [5, 3, 0] [5, 0]).live.contains ⟨2⟩ = false by decide]
    exact ⟨by decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
  refine .cons (started := cq 1 0 [(2, T), (5, T), (0, K)] L1 [2, 5, 0]) (stored := c7) ?_
    (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
      (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil c7)
  show (if (cq 1 0 [(2, T), (5, T), (0, K)] [2, 5, 3, 0] [2, 5, 0]).live.contains ⟨1⟩ then _ else _)
  rw [show (cq 1 0 [(2, T), (5, T), (0, K)] [2, 5, 3, 0] [2, 5, 0]).live.contains ⟨1⟩ = false by decide]
  exact ⟨by decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩

theorem car_branch1 : carMem.Step (language := carLanguage) c7 c8 := by
  refine LoopWitness.step_ctrl (language := carLanguage) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
  refine ⟨T, c7, true, by with_unfolding_all rfl, rfl, ?_⟩
  refine ⟨[], c7, _, rfl, by with_unfolding_all rfl, rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  exact .nil _

theorem car_store :
    carMem.Step (language := carLanguage) c8 (cq 2 1 [(1, K), (2, T), (5, T), (0, K)] (7 :: L1) [1, 2, 5, 0]) ∧
    carMem.Step (language := carLanguage) (cq 2 1 [(1, K), (2, T), (5, T), (0, K)] (7 :: L1) [1, 2, 5, 0]) c10 ∧
    carMem.Step (language := carLanguage) c10 c11b ∧
    carMem.Step (language := carLanguage) c11b c12b ∧
    carMem.Step (language := carLanguage) c12b (cq 2 5 [(3, K), (0, K), (7, Z), (2, T), (5, T)] L2 [3, 0, 7, 2, 5]) ∧
    carMem.Step (language := carLanguage) (cq 2 5 [(3, K), (0, K), (7, Z), (2, T), (5, T)] L2 [3, 0, 7, 2, 5]) c11 := by
  refine ⟨c_begin 2 0 _ _ _ 7 ⟨_, by with_unfolding_all rfl, rfl⟩ (by with_unfolding_all rfl) (by decide),
    ?_, ?_, ?_, c_begin 2 4 _ _ _ 6 ⟨_, by with_unfolding_all rfl, rfl⟩ (by with_unfolding_all rfl) (by decide), ?_⟩
  · refine LoopWitness.step_inst (language := carLanguage) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[K], cq 2 1 [(1, K), (2, T), (5, T)] (7 :: L1) [1, 2, 5], [], Z, [],
      Memory.operationStore (cq 2 1 [(1, K), (2, T), (5, T)] (7 :: L1) [1, 2, 5]) false,
      cq 2 1 [(7, Z), (1, K), (2, T), (5, T)] (7 :: L1) [7, 1, 2, 5], by with_unfolding_all rfl, rfl, rfl,
      Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩))), rfl, ?_, rfl⟩
    exact Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
      (by with_unfolding_all rfl) (by with_unfolding_all rfl)
  · refine LoopWitness.step_inst (language := carLanguage) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨K, cq 2 2 [(7, Z), (2, T), (5, T)] (7 :: L1) [7, 2, 5], cq 2 2 [(0, K), (7, Z), (2, T), (5, T)] (7 :: L1) [0, 7, 2, 5],
      by with_unfolding_all rfl, ?_, rfl⟩
    exact Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
      (by with_unfolding_all rfl) (by with_unfolding_all rfl)
  · refine LoopWitness.step_inst (language := carLanguage) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], K, [], Memory.operationStore c11b false,
      cq 2 3 [(3, K), (0, K), (7, Z), (2, T), (5, T)] (7 :: L1) [3, 0, 7, 2, 5], by with_unfolding_all rfl, rfl, rfl,
      Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    exact Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
      (by with_unfolding_all rfl) (by with_unfolding_all rfl)
  · refine LoopWitness.step_inst (language := carLanguage) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], F, [], Memory.operationStore (cq 2 5 [(3, K), (0, K), (7, Z), (2, T), (5, T)] L2 [3, 0, 7, 2, 5]) false,
      cq 2 5 [(6, F), (3, K), (0, K), (7, Z), (2, T), (5, T)] L2 [6, 3, 0, 7, 2, 5], by with_unfolding_all rfl, rfl, rfl,
      Or.inr (Or.inr (Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩)), rfl, ?_, rfl⟩
    exact Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
      (by with_unfolding_all rfl) (by with_unfolding_all rfl)

/-- The `Memory` back edge as a transfer. -/
theorem car_transfer2 : carMem.Transfer (language := carLanguage)
    ⟨⟨1⟩, [⟨bt, .copy (vp 6)⟩, ⟨tok, .move (vp 3)⟩]⟩ c11 c12 false := by
  refine ⟨[F, K], cq 2 6 [(6, F), (0, K), (7, Z), (2, T), (5, T)] L2 [6, 0, 7, 2, 5], _,
    by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  refine .cons (started := cq 1 0 [(6, F), (0, K), (7, Z), (2, T), (5, T)] L2 [6, 0, 7, 2, 5])
    (stored := cq 1 0 [(2, F), (6, F), (0, K), (7, Z), (5, T)] L2 [6, 0, 7, 2, 5]) ?_
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) ?_
  · show (if (cq 1 0 [(6, F), (0, K), (7, Z), (2, T), (5, T)] L2 [6, 0, 7, 2, 5]).live.contains ⟨2⟩
      then _ else _)
    rw [show (cq 1 0 [(6, F), (0, K), (7, Z), (2, T), (5, T)] L2 [6, 0, 7, 2, 5]).live.contains ⟨2⟩
      = true by decide]
    rfl
  refine .cons (started := cq 1 0 [(2, F), (6, F), (0, K), (7, Z), (5, T)] L2 [6, 0, 7, 2, 5])
    (stored := c12) ?_
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil c12)
  show (if (cq 1 0 [(2, F), (6, F), (0, K), (7, Z), (5, T)] L2 [6, 0, 7, 2, 5]).live.contains ⟨1⟩
    then _ else _)
  rw [show (cq 1 0 [(2, F), (6, F), (0, K), (7, Z), (5, T)] L2 [6, 0, 7, 2, 5]).live.contains ⟨1⟩
    = true by decide]
  rfl

theorem car_jump2 : carMem.Step (language := carLanguage) c11 c12 :=
  LoopWitness.step_ctrl (language := carLanguage) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl
    (by with_unfolding_all exact car_transfer2)

theorem car_exit : carMem.Step (language := carLanguage) c12 c13 ∧
    carMem.Step (language := carLanguage) c13 c14 ∧
    carMem.Step (language := carLanguage) c14 c15 := by
  refine ⟨?_, c_begin 3 0 _ _ _ 4 ⟨_, by with_unfolding_all rfl, rfl⟩ (by with_unfolding_all rfl) (by decide), ?_⟩
  · refine LoopWitness.step_ctrl (language := carLanguage) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨F, c12, false, by with_unfolding_all rfl, rfl, ?_⟩
    refine ⟨[], c12, _, rfl, by with_unfolding_all rfl, rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    exact .nil _
  · refine LoopWitness.step_inst (language := carLanguage) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[K, K], cq 3 1 [(2, F), (6, F), (7, Z), (5, T)] (4 :: L2) [6, 7, 2, 5], [], Z, [],
      Memory.operationStore (cq 3 1 [(2, F), (6, F), (7, Z), (5, T)] (4 :: L2) [6, 7, 2, 5]) false,
      cq 3 1 [(4, Z), (2, F), (6, F), (7, Z), (5, T)] (4 :: L2) [4, 6, 7, 2, 5], by with_unfolding_all rfl, rfl, rfl,
      Or.inr (Or.inr (Or.inr (Or.inr ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩))), rfl, ?_, rfl⟩
    exact Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
      (by with_unfolding_all rfl) (by with_unfolding_all rfl)

theorem car_returns : ∃ status,
    carMem.terminalObservation (language := carLanguage) c15 = some (.returned status ByteArray.empty) :=
  ⟨_, by with_unfolding_all rfl⟩

/-! ### The lowering with carried header parameters

Registers (base `0`, computed: the program has no materialized local and no lifetime op, so
register `v` lives at root `v`): the header parameters `first` 10, `y` 11 and the carried `x` 12;
`x0` 13 (`x` in `B0`), `w` 14 (`B0`'s definition) and 25 (`B_store`'s), `t` 15, `f` 16, `d` 17,
`r` 18; the back-edge capture registers 19, 20, 21 and the entry-edge capture registers 22,
23, 24. Every register has exactly one definition (formation clause 6, `carFormed`).

The lowering follows the agreed rules: a virtual `beginLifetime` lowers to nothing
(`InstRenames.beginVirtual`), and a register comes alive at its definition (a located op steps
with `startDefinitions := true`). `bind x (.move y)` lowers to no instruction (`x` re-points to
`y`'s header register 11). Both edges into `B1` take the same capture split: the split block
(`⟨4⟩`, `⟨6⟩`) captures the arguments and the carried root `x` in one jump, and the capture
block (`⟨5⟩`, `⟨7⟩`) runs its synthetic `transfer` (empty: no materialized capture) and jumps
to `B1`, writing all three header registers. `B1`'s branch arms take the split too (`⟨8⟩ → ⟨9⟩
→ B_store`, `⟨10⟩ → ⟨11⟩ → B_exit`), with no parameters and no carried roots. `B_exit` reads `x`
from its header register 12, which dominates it. -/

def rp (i : Nat) {ty : EarlyTy} : MemoryRead EarlyTy witnessLowering.literal ty := .copy (vp i)
def rm (i : Nat) {ty : EarlyTy} : MemoryRead EarlyTy witnessLowering.literal ty := .move (vp i)

open LoopWitness (sv snull)

/-- **The lowered program**, one carrier (`SpikeSSA`); `carRV` is its register view. -/
def carSSA : SpikeSSA witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩)]
  functions := [(witnessFn, [],
    ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], [snull oc "makeTok" tok 13, snull oc "makeTok" tok 14, snull oc "yes" bt 15],
        .jump ⟨⟨6⟩, []⟩, []⟩,
      ⟨⟨1⟩, [⟨bt, ⟨10⟩⟩, ⟨tok, ⟨11⟩⟩, ⟨tok, ⟨12⟩⟩], [],
        .branch (sv 10 (ty := bt)) ⟨⟨8⟩, []⟩ ⟨⟨10⟩, []⟩, []⟩,
      ⟨⟨2⟩, [], [
          .located oc (.op (ty := u8) (.reg ⟨17⟩) (opcode := .named ⟨"eat"⟩) () (.cons (sv 12 (ty := tok)) .nil)),
          snull oc "makeTok" tok 25, snull oc "no" bt 16],
        .jump ⟨⟨4⟩, []⟩, []⟩,
      ⟨⟨3⟩, [], [.located oc (.op (ty := u8) (.reg ⟨18⟩) (opcode := .named ⟨"consume"⟩) ()
          (.cons (sv 12 (ty := tok)) (.cons (sv 11 (ty := tok)) .nil)))],
        .ret (some ⟨u8, sv 18⟩), []⟩,
      ⟨⟨4⟩, [], [], .jump ⟨⟨5⟩, [⟨bt, sv 16⟩, ⟨tok, sv 25⟩, ⟨tok, sv 11⟩]⟩, []⟩,
      ⟨⟨5⟩, [⟨bt, ⟨19⟩⟩, ⟨tok, ⟨20⟩⟩, ⟨tok, ⟨21⟩⟩],
        [.synthetic (.jumpEdge witnessFn ⟨4⟩ ⟨5⟩) (.transfer [] [])],
        .jump ⟨⟨1⟩, [⟨bt, sv 19⟩, ⟨tok, sv 20⟩, ⟨tok, sv 21⟩]⟩, []⟩,
      ⟨⟨6⟩, [], [], .jump ⟨⟨7⟩, [⟨bt, sv 15⟩, ⟨tok, sv 14⟩, ⟨tok, sv 13⟩]⟩, []⟩,
      ⟨⟨7⟩, [⟨bt, ⟨22⟩⟩, ⟨tok, ⟨23⟩⟩, ⟨tok, ⟨24⟩⟩],
        [.synthetic (.jumpEdge witnessFn ⟨6⟩ ⟨7⟩) (.transfer [] [])],
        .jump ⟨⟨1⟩, [⟨bt, sv 22⟩, ⟨tok, sv 23⟩, ⟨tok, sv 24⟩]⟩, []⟩,
      ⟨⟨8⟩, [], [], .jump ⟨⟨9⟩, []⟩, []⟩,
      ⟨⟨9⟩, [], [.synthetic (.branchYes witnessFn ⟨1⟩ ⟨2⟩) (.transfer [] [])], .jump ⟨⟨2⟩, []⟩, []⟩,
      ⟨⟨10⟩, [], [], .jump ⟨⟨11⟩, []⟩, []⟩,
      ⟨⟨11⟩, [], [.synthetic (.branchNo witnessFn ⟨1⟩ ⟨3⟩) (.transfer [] [])], .jump ⟨⟨3⟩, []⟩, []⟩
    ]⟩)]
  layouts := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

theorem carFormed : SpikeSSA.Formed (language := carLanguage) carSSA := SpikeSSA.Formed.of_decide (language := carLanguage) carSSA (by decide)

/-- The register view, built by the constructor. -/
abbrev carRV : SpikeRegView witnessLowering witnessProfile := carSSA.regView (language := carLanguage)

/-- The computed register base. -/
theorem carBase : carSSA.baseOf witnessFn = 0 := rfl

abbrev RV := carRV.metaView

/-! The metadata blocks the runs below fetch, written out (`metaBlock` of the lowered blocks: an
empty body, registers at base `0`); each is checked against `RV.blockAt` by evaluation. -/
abbrev mB1 : MemoryBlock witnessLowering :=
  ⟨⟨1⟩, [⟨bt, vp 10⟩, ⟨tok, vp 11⟩, ⟨tok, vp 12⟩], [], .branch (rp 10 (ty := bt)) ⟨⟨8⟩, []⟩ ⟨⟨10⟩, []⟩, []⟩
abbrev mB4 : MemoryBlock witnessLowering :=
  ⟨⟨4⟩, [], [], .jump ⟨⟨5⟩, [⟨bt, rp 16⟩, ⟨tok, rm 25⟩, ⟨tok, rm 11⟩]⟩, []⟩
abbrev mB5 : MemoryBlock witnessLowering :=
  ⟨⟨5⟩, [⟨bt, vp 19⟩, ⟨tok, vp 20⟩, ⟨tok, vp 21⟩], [], .jump ⟨⟨1⟩, [⟨bt, rp 19⟩, ⟨tok, rm 20⟩, ⟨tok, rm 21⟩]⟩, []⟩
abbrev mB6 : MemoryBlock witnessLowering :=
  ⟨⟨6⟩, [], [], .jump ⟨⟨7⟩, [⟨bt, rp 15⟩, ⟨tok, rm 14⟩, ⟨tok, rm 13⟩]⟩, []⟩
abbrev mB7 : MemoryBlock witnessLowering :=
  ⟨⟨7⟩, [⟨bt, vp 22⟩, ⟨tok, vp 23⟩, ⟨tok, vp 24⟩], [], .jump ⟨⟨1⟩, [⟨bt, rp 22⟩, ⟨tok, rm 23⟩, ⟨tok, rm 24⟩]⟩, []⟩
abbrev mB8 : MemoryBlock witnessLowering := ⟨⟨8⟩, [], [], .jump ⟨⟨9⟩, []⟩, []⟩
abbrev mB10 : MemoryBlock witnessLowering := ⟨⟨10⟩, [], [], .jump ⟨⟨11⟩, []⟩, []⟩

/-- The lowering's step: `SpikeRegView.Step`, fetching from `carRV.bodies`. -/
abbrev RVStep (s s' : MemoryRegisters carLanguage witnessProfile) : Prop :=
  carRV.Step (language := carLanguage) s s'

theorem stepT_inst {q q' : MemoryRegisters carLanguage witnessProfile} {body : List (MemoryViewOp witnessLowering)}
    {blk : MemoryBlock witnessLowering} {o : Origin} {inst : MemoryInst witnessLowering}
    (hBody : carRV.bodyAt q.frame q.block = some body) (hB : RV.blockAt (language := carLanguage) q = some blk)
    (hOp : body[q.instruction]? = some (.located o inst))
    (hEx : q.resourceExhausted = false) (hEx' : q'.resourceExhausted = false)
    (h : RV.InstructionStepWith (language := carLanguage) q q' false true inst false) :
    RVStep q q' :=
  SpikeRegView.step_op hBody hB hOp hEx hEx' h

theorem stepT_ctrl {q q' : MemoryRegisters carLanguage witnessProfile} {body : List (MemoryViewOp witnessLowering)}
    {blk : MemoryBlock witnessLowering}
    (hBody : carRV.bodyAt q.frame q.block = some body) (hB : RV.blockAt (language := carLanguage) q = some blk)
    (hLen : q.instruction = body.length)
    (hEx : q.resourceExhausted = false) (hEx' : q'.resourceExhausted = false)
    (h : RV.ControlStep (language := carLanguage) q q' blk.ending false) : RVStep q q' :=
  SpikeRegView.step_ctrl hBody hB hLen hEx hEx' h

/-- A capture block's empty synthetic `transfer` (no materialized capture) only advances the PC. -/
theorem stepT_synth {q : MemoryRegisters carLanguage witnessProfile} {body : List (MemoryViewOp witnessLowering)}
    {blk : MemoryBlock witnessLowering} {site : CFGSite}
    (hBody : carRV.bodyAt q.frame q.block = some body) (hB : RV.blockAt (language := carLanguage) q = some blk)
    (hOp : body[q.instruction]? = some (.synthetic site (.transfer [] [])))
    (hEx : q.resourceExhausted = false) : RVStep q { q with instruction := q.instruction + 1 } := by
  refine SpikeRegView.step_op hBody hB hOp hEx hEx ⟨[], q, q, rfl, rfl, ?_, rfl⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  exact .nil _

def EL : List Nat := [24, 23, 22, 15, 14, 13]
def BL : List Nat := 12 :: 11 :: 10 :: EL
def RLc : List Nat := 16 :: 25 :: 17 :: BL
def XL : List Nat := 21 :: 20 :: 19 :: RLc
/-- The end of `B0` in the lowering. -/
def e0 : MemoryRegisters carLanguage witnessProfile := cq 0 3 [(15, T), (14, K), (13, K)] [15, 14, 13] [15, 14, 13]
def eS : MemoryRegisters carLanguage witnessProfile := cq 6 0 [(15, T), (14, K), (13, K)] [15, 14, 13] [15, 14, 13]
def eC : MemoryRegisters carLanguage witnessProfile :=
  cq 7 0 [(24, K), (23, K), (22, T), (15, T)] EL [24, 23, 22, 15]
/-- The entry-edge capture block after its synthetic `transfer`. -/
def eC1 : MemoryRegisters carLanguage witnessProfile :=
  cq 7 1 [(24, K), (23, K), (22, T), (15, T)] EL [24, 23, 22, 15]
/-- `B1` entered from `B0`. -/
def e3 : MemoryRegisters carLanguage witnessProfile :=
  cq 1 0 [(12, K), (11, K), (10, T), (22, T), (15, T)] BL [12, 11, 10, 22, 15]
def e4 : MemoryRegisters carLanguage witnessProfile :=
  cq 2 0 [(12, K), (11, K), (10, T), (22, T), (15, T)] BL [12, 11, 10, 22, 15]
/-- The back-edge source in the lowering: `x` aliases `y`'s header register 11. -/
def r11 : MemoryRegisters carLanguage witnessProfile :=
  cq 2 3 [(16, F), (25, K), (17, Z), (11, K), (10, T), (22, T), (15, T)] RLc [16, 25, 17, 11, 10, 22, 15]
def qS : MemoryRegisters carLanguage witnessProfile :=
  cq 4 0 [(16, F), (25, K), (17, Z), (11, K), (10, T), (22, T), (15, T)] RLc [16, 25, 17, 11, 10, 22, 15]
def qC : MemoryRegisters carLanguage witnessProfile :=
  cq 5 0 [(21, K), (20, K), (19, F), (16, F), (17, Z), (10, T), (22, T), (15, T)] XL
    [21, 20, 19, 16, 17, 10, 22, 15]
/-- `B1` entered from the back edge. -/
def n1 : MemoryRegisters carLanguage witnessProfile :=
  cq 1 0 [(12, K), (11, K), (10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL
    [12, 11, 19, 16, 17, 10, 22, 15]
def n2 : MemoryRegisters carLanguage witnessProfile :=
  cq 3 0 [(12, K), (11, K), (10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL
    [12, 11, 19, 16, 17, 10, 22, 15]
def n3 : MemoryRegisters carLanguage witnessProfile :=
  cq 3 1 [(18, Z), (10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] (18 :: XL)
    [18, 19, 16, 17, 10, 22, 15]

/-- **The lowering runs `B0`** from its initial state to the end of `B0`. -/
theorem rv_b0 :
    carRV.Initial (language := carLanguage) (cq 0 0 [] [] []) ∧
    RVStep (cq 0 0 [] [] []) (cq 0 1 [(13, K)] [13] [13]) ∧
    RVStep (cq 0 1 [(13, K)] [13] [13]) (cq 0 2 [(14, K), (13, K)] [14, 13] [14, 13]) ∧
    RVStep (cq 0 2 [(14, K), (13, K)] [14, 13] [14, 13]) e0 := by
  refine ⟨⟨⟨rfl, rfl, ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩, ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩,
    rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, _, by with_unfolding_all rfl⟩,
    ?_, ?_, ?_⟩
  · refine stepT_inst (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], K, [], Memory.operationStore (cq 0 0 [] [] []) false,
      cq 0 0 [(13, K)] [13] [13], by with_unfolding_all rfl, rfl, rfl,
      Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    simp only [Bool.false_or, ↓reduceIte, Memory.ParamOutcome, Bool.false_eq_true]
    exact .cons (Memory.paramStart_virtual (by with_unfolding_all decide) (by with_unfolding_all rfl))
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil _)
  · refine stepT_inst (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], K, [], Memory.operationStore (cq 0 1 [(13, K)] [13] [13]) false,
      cq 0 1 [(14, K), (13, K)] [14, 13] [14, 13], by with_unfolding_all rfl, rfl, rfl,
      Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    simp only [Bool.false_or, ↓reduceIte, Memory.ParamOutcome, Bool.false_eq_true]
    exact .cons (Memory.paramStart_virtual (by with_unfolding_all decide) (by with_unfolding_all rfl))
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil _)
  · refine stepT_inst (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], T, [], Memory.operationStore (cq 0 2 [(14, K), (13, K)] [14, 13] [14, 13]) false,
      cq 0 2 [(15, T), (14, K), (13, K)] [15, 14, 13] [15, 14, 13], by with_unfolding_all rfl, rfl, rfl,
      Or.inr (Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩), rfl, ?_, rfl⟩
    simp only [Bool.false_or, ↓reduceIte, Memory.ParamOutcome, Bool.false_eq_true]
    exact .cons (Memory.paramStart_virtual (by with_unfolding_all decide) (by with_unfolding_all rfl))
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil _)

/-- An argument-free jump. -/
theorem rv_goto (s : MemoryRegisters carLanguage witnessProfile) (b : BlockId) {body : List (MemoryViewOp witnessLowering)}
    (blk : MemoryBlock witnessLowering)
    (hBody : carRV.bodyAt s.frame s.block = some body) (hB : RV.blockAt (language := carLanguage) s = some blk)
    (hLen : s.instruction = body.length) (hEnd : blk.ending = .jump ⟨b, []⟩)
    (hBlk : ∃ tb, RV.blockAt (language := carLanguage) { s with block := b } = some tb ∧ tb.params = [])
    (hEx : s.resourceExhausted = false) :
    RVStep s { s with block := b, instruction := 0 } := by
  obtain ⟨tb, hTB, hTP⟩ := hBlk
  refine stepT_ctrl hBody hB hLen hEx hEx ?_
  rw [hEnd]
  refine ⟨[], s, tb, rfl, hTB, by rw [hTP]; rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  rw [hTP]; exact .nil _

/-- The entry edge's register jump `C0 → B1`. -/
theorem rvT_E : RV.Transfer (language := carLanguage)
    ⟨⟨1⟩, [⟨bt, rp 22⟩, ⟨tok, rm 23⟩, ⟨tok, rm 24⟩]⟩ eC e3 false := by
    refine ⟨[T, K, K], cq 7 0 [(22, T), (15, T)] EL [22, 15], mB1, by with_unfolding_all rfl,
      by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    refine .cons (started := cq 1 0 [(22, T), (15, T)] (10 :: EL) [22, 15])
      (stored := cq 1 0 [(10, T), (22, T), (15, T)] (10 :: EL) [10, 22, 15]) ?_
        (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
          (by with_unfolding_all rfl) (by with_unfolding_all rfl)) ?_
    · exact Memory.paramStart_virtual (by decide) (by with_unfolding_all rfl)
    refine .cons (started := cq 1 0 [(10, T), (22, T), (15, T)] (11 :: 10 :: EL) [10, 22, 15])
      (stored := cq 1 0 [(11, K), (10, T), (22, T), (15, T)] (11 :: 10 :: EL) [11, 10, 22, 15]) ?_
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) ?_
    · exact Memory.paramStart_virtual (by decide) (by with_unfolding_all rfl)
    refine .cons (started := cq 1 0 [(11, K), (10, T), (22, T), (15, T)] BL [11, 10, 22, 15]) (stored := e3) ?_
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil e3)
    exact Memory.paramStart_virtual (by decide) (by with_unfolding_all rfl)

/-- **The entry edge** `B0 → S0 → C0 → B1`: the split block captures `first`, `y` and the
carried `x` (from its `B0` register 13), and the capture block runs its synthetic `transfer`
and writes the three header registers. -/
theorem rv_entry_edge :
    RVStep e0 eS ∧ RVStep eS eC ∧ RVStep eC eC1 ∧
    RVStep eC1 e3 := by
  refine ⟨rv_goto e0 ⟨6⟩ _ (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩ rfl, ?_,
    stepT_synth (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl,
    stepT_ctrl (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl
      (by with_unfolding_all exact Transfer.setPC 1 rvT_E)⟩
  · refine stepT_ctrl (blk := mB6) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[T, K, K], cq 6 0 [(15, T)] [15, 14, 13] [15], mB7, by with_unfolding_all rfl,
      by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    refine .cons (started := cq 7 0 [(15, T)] [22, 15, 14, 13] [15])
      (stored := cq 7 0 [(22, T), (15, T)] [22, 15, 14, 13] [22, 15]) ?_
        (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
          (by with_unfolding_all rfl) (by with_unfolding_all rfl)) ?_
    · exact Memory.paramStart_virtual (by decide) (by with_unfolding_all rfl)
    refine .cons (started := cq 7 0 [(22, T), (15, T)] [23, 22, 15, 14, 13] [22, 15])
      (stored := cq 7 0 [(23, K), (22, T), (15, T)] [23, 22, 15, 14, 13] [23, 22, 15]) ?_
        (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
          (by with_unfolding_all rfl) (by with_unfolding_all rfl)) ?_
    · exact Memory.paramStart_virtual (by decide) (by with_unfolding_all rfl)
    refine .cons (started := cq 7 0 [(23, K), (22, T), (15, T)] EL [23, 22, 15]) (stored := eC) ?_
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil eC)
    exact Memory.paramStart_virtual (by decide) (by with_unfolding_all rfl)

/-- **`B1` and `B_store` in the lowering**, from the entry-edge state to the back-edge source:
`eat` consumes `x` from its header register 12, the `bind` emits nothing, and `B_store`'s
`makeTok` defines the fresh register 25. -/
theorem rv_store :
    RVStep e3 { e3 with block := ⟨8⟩ } ∧ RVStep { e3 with block := ⟨8⟩ } { e3 with block := ⟨9⟩ } ∧
    RVStep { e3 with block := ⟨9⟩ } { e3 with block := ⟨9⟩, instruction := 1 } ∧
    RVStep { e3 with block := ⟨9⟩, instruction := 1 } e4 ∧
    RVStep e4 (cq 2 1 [(17, Z), (11, K), (10, T), (22, T), (15, T)] (17 :: BL) [17, 11, 10, 22, 15]) ∧
    RVStep (cq 2 1 [(17, Z), (11, K), (10, T), (22, T), (15, T)] (17 :: BL) [17, 11, 10, 22, 15])
      (cq 2 2 [(25, K), (17, Z), (11, K), (10, T), (22, T), (15, T)] (25 :: 17 :: BL)
        [25, 17, 11, 10, 22, 15]) ∧
    RVStep (cq 2 2 [(25, K), (17, Z), (11, K), (10, T), (22, T), (15, T)] (25 :: 17 :: BL)
        [25, 17, 11, 10, 22, 15]) r11 := by
  refine ⟨?_, ?_, stepT_synth (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl, ?_, ?_, ?_, ?_⟩
  · refine stepT_ctrl (blk := mB1) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨T, e3, true, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
    refine ⟨[], e3, mB8, rfl, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    exact .nil _
  · exact rv_goto _ ⟨9⟩ _ (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩ rfl
  · exact rv_goto _ ⟨2⟩ _ (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩ rfl
  · refine stepT_inst (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[K], cq 2 0 [(11, K), (10, T), (22, T), (15, T)] BL [11, 10, 22, 15], [], Z, [],
      Memory.operationStore (cq 2 0 [(11, K), (10, T), (22, T), (15, T)] BL [11, 10, 22, 15]) false,
      cq 2 0 [(17, Z), (11, K), (10, T), (22, T), (15, T)] (17 :: BL) [17, 11, 10, 22, 15],
      by with_unfolding_all rfl, rfl, rfl,
      Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩))), rfl, ?_, rfl⟩
    simp only [Bool.false_or, ↓reduceIte, Memory.ParamOutcome, Bool.false_eq_true]
    exact .cons (Memory.paramStart_virtual (by with_unfolding_all decide) (by with_unfolding_all rfl))
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil _)
  · refine stepT_inst (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], K, [], Memory.operationStore
        (cq 2 1 [(17, Z), (11, K), (10, T), (22, T), (15, T)] (17 :: BL) [17, 11, 10, 22, 15]) false,
      cq 2 1 [(25, K), (17, Z), (11, K), (10, T), (22, T), (15, T)] (25 :: 17 :: BL) [25, 17, 11, 10, 22, 15],
      by with_unfolding_all rfl, rfl, rfl, Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    simp only [Bool.false_or, ↓reduceIte, Memory.ParamOutcome, Bool.false_eq_true]
    exact .cons (Memory.paramStart_virtual (by with_unfolding_all decide) (by with_unfolding_all rfl))
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil _)
  · refine stepT_inst (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[], _, [], F, [], Memory.operationStore
        (cq 2 2 [(25, K), (17, Z), (11, K), (10, T), (22, T), (15, T)] (25 :: 17 :: BL)
          [25, 17, 11, 10, 22, 15]) false,
      cq 2 2 [(16, F), (25, K), (17, Z), (11, K), (10, T), (22, T), (15, T)] RLc [16, 25, 17, 11, 10, 22, 15],
      by with_unfolding_all rfl, rfl, rfl, Or.inr (Or.inr (Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩)),
      rfl, ?_, rfl⟩
    simp only [Bool.false_or, ↓reduceIte, Memory.ParamOutcome, Bool.false_eq_true]
    exact .cons (Memory.paramStart_virtual (by with_unfolding_all decide) (by with_unfolding_all rfl))
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil _)

/-- The back edge's three transfers: `B_store → S` (no arguments), the capture jump
`S → C`, and the register jump `C → B1`. -/
theorem rvT_S : RV.Transfer (language := carLanguage) ⟨⟨4⟩, []⟩ r11 qS false := by
  refine ⟨[], r11, mB4, rfl, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  exact .nil _

theorem rvT_C : RV.Transfer (language := carLanguage)
    ⟨⟨5⟩, [⟨bt, rp 16⟩, ⟨tok, rm 25⟩, ⟨tok, rm 11⟩]⟩ qS qC false := by
  refine ⟨[F, K, K], cq 4 0 [(16, F), (17, Z), (10, T), (22, T), (15, T)] RLc [16, 17, 10, 22, 15], mB5,
    by with_unfolding_all rfl, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  refine .cons (started := cq 5 0 [(16, F), (17, Z), (10, T), (22, T), (15, T)] (19 :: RLc) [16, 17, 10, 22, 15])
    (stored := cq 5 0 [(19, F), (16, F), (17, Z), (10, T), (22, T), (15, T)] (19 :: RLc)
      [19, 16, 17, 10, 22, 15]) ?_
        (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
          (by with_unfolding_all rfl) (by with_unfolding_all rfl)) ?_
  · exact Memory.paramStart_virtual (by decide) (by with_unfolding_all rfl)
  refine .cons (started := cq 5 0 [(19, F), (16, F), (17, Z), (10, T), (22, T), (15, T)] (20 :: 19 :: RLc)
      [19, 16, 17, 10, 22, 15])
    (stored := cq 5 0 [(20, K), (19, F), (16, F), (17, Z), (10, T), (22, T), (15, T)] (20 :: 19 :: RLc)
      [20, 19, 16, 17, 10, 22, 15]) ?_
        (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
          (by with_unfolding_all rfl) (by with_unfolding_all rfl)) ?_
  · exact Memory.paramStart_virtual (by decide) (by with_unfolding_all rfl)
  refine .cons (started := cq 5 0 [(20, K), (19, F), (16, F), (17, Z), (10, T), (22, T), (15, T)] XL
      [20, 19, 16, 17, 10, 22, 15]) (stored := qC) ?_
        (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
          (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil qC)
  exact Memory.paramStart_virtual (by decide) (by with_unfolding_all rfl)

theorem rvT_T : RV.Transfer (language := carLanguage)
    ⟨⟨1⟩, [⟨bt, rp 19⟩, ⟨tok, rm 20⟩, ⟨tok, rm 21⟩]⟩ qC n1 false := by
  refine ⟨[F, K, K], cq 5 0 [(19, F), (16, F), (17, Z), (10, T), (22, T), (15, T)] XL
    [19, 16, 17, 10, 22, 15], mB1, by with_unfolding_all rfl, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  refine .cons (started := cq 1 0 [(19, F), (16, F), (17, Z), (10, T), (22, T), (15, T)] XL
      [19, 16, 17, 10, 22, 15])
    (stored := cq 1 0 [(10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL [19, 16, 17, 10, 22, 15])
    ?_
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) ?_
  · show (if (cq 1 0 [(19, F), (16, F), (17, Z), (10, T), (22, T), (15, T)] XL
      [19, 16, 17, 10, 22, 15]).live.contains ⟨10⟩ then _ else _)
    rw [show (cq 1 0 [(19, F), (16, F), (17, Z), (10, T), (22, T), (15, T)] XL
      [19, 16, 17, 10, 22, 15]).live.contains ⟨10⟩ = true by decide]
    rfl
  refine .cons (started := cq 1 0 [(10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL
      [19, 16, 17, 10, 22, 15])
    (stored := cq 1 0 [(11, K), (10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL
      [11, 19, 16, 17, 10, 22, 15]) ?_
        (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
          (by with_unfolding_all rfl) (by with_unfolding_all rfl)) ?_
  · show (if (cq 1 0 [(10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL
      [19, 16, 17, 10, 22, 15]).live.contains ⟨11⟩ then _ else _)
    rw [show (cq 1 0 [(10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL
      [19, 16, 17, 10, 22, 15]).live.contains ⟨11⟩ = true by decide]
    rfl
  refine .cons (started := cq 1 0 [(11, K), (10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL
      [11, 19, 16, 17, 10, 22, 15]) (stored := n1) ?_
        (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
          (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil n1)
  show (if (cq 1 0 [(11, K), (10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL
    [11, 19, 16, 17, 10, 22, 15]).live.contains ⟨12⟩ then _ else _)
  rw [show (cq 1 0 [(11, K), (10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL
    [11, 19, 16, 17, 10, 22, 15]).live.contains ⟨12⟩ = true by decide]
  rfl

/-- **The back edge** `B_store → S → C → B1`: the split block captures `first`, `y` and the
carried `x` (from `y`'s old header register 11, which it aliases), and the capture block runs
its synthetic `transfer` and writes the three header registers. -/
theorem rv_back_edge :
    RVStep r11 qS ∧ RVStep qS qC ∧ RVStep qC { qC with instruction := 1 } ∧
    RVStep { qC with instruction := 1 } n1 :=
  ⟨rv_goto r11 ⟨4⟩ _ (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩ rfl,
   stepT_ctrl (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl
     (by with_unfolding_all exact rvT_C),
   stepT_synth (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl,
   stepT_ctrl (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl
     (by with_unfolding_all exact Transfer.setPC 1 rvT_T)⟩

/-- **The lowering finishes like the source.** From `B1` entered by the back edge, it branches
to `B_exit` through the arm's split blocks, consumes `x` from its header register 12 and `y`
from 11, and returns. -/
theorem rv_returns :
    RVStep n1 { n1 with block := ⟨10⟩ } ∧ RVStep { n1 with block := ⟨10⟩ } { n1 with block := ⟨11⟩ } ∧
    RVStep { n1 with block := ⟨11⟩ } { n1 with block := ⟨11⟩, instruction := 1 } ∧
    RVStep { n1 with block := ⟨11⟩, instruction := 1 } n2 ∧ RVStep n2 n3 ∧
    ∃ status, carRV.terminalObservation (language := carLanguage) n3 =
      some (.returned status ByteArray.empty) := by
  refine ⟨?_, ?_, stepT_synth (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl, ?_, ?_, ⟨_, by with_unfolding_all rfl⟩⟩
  · refine stepT_ctrl (blk := mB1) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨F, n1, false, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
    refine ⟨[], n1, mB10, rfl, by with_unfolding_all rfl, by with_unfolding_all rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    exact .nil _
  · exact rv_goto _ ⟨11⟩ _ (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩ rfl
  · exact rv_goto _ ⟨3⟩ _ (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) ⟨_, by with_unfolding_all rfl, by with_unfolding_all rfl⟩ rfl
  · refine stepT_inst (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl ?_
    refine ⟨[K, K], cq 3 0 [(10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL
        [19, 16, 17, 10, 22, 15], [], Z, [],
      Memory.operationStore (cq 3 0 [(10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] XL
        [19, 16, 17, 10, 22, 15]) false,
      cq 3 0 [(18, Z), (10, F), (19, F), (16, F), (17, Z), (22, T), (15, T)] (18 :: XL)
        [18, 19, 16, 17, 10, 22, 15], by with_unfolding_all rfl, rfl, rfl,
      Or.inr (Or.inr (Or.inr (Or.inr ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩))), rfl, ?_, rfl⟩
    simp only [Bool.false_or, ↓reduceIte, Memory.ParamOutcome, Bool.false_eq_true]
    exact .cons (Memory.paramStart_virtual (by with_unfolding_all decide) (by with_unfolding_all rfl))
      (Memory.writes_virtual (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) (by with_unfolding_all rfl)) (.nil _)

/-! ### `R` at both ends of both edges, with one entry `rho` at `B1` -/

theorem carMem_not_mat (p : PlaceId) : carMem.classAt witnessFn p ≠ some .materialized := by
  intro hp
  unfold Memory.classAt carMem at hp
  simp only [AList.lookup] at hp
  cases p with | mk n =>
  match n with
  | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 => cases hp
  | n + 8 => cases hp

/-- `rho` at the end of `B0`: `x` in 13, `w` in 14, `t` in 15. -/
def rhoE : Rho EarlyTy witnessLowering.literal := fun p =>
  if p = ⟨0⟩ then some ⟨tok, .value ⟨13⟩⟩
  else if p = ⟨3⟩ then some ⟨tok, .value ⟨14⟩⟩
  else if p = ⟨5⟩ then some ⟨bt, .value ⟨15⟩⟩
  else none

theorem rhoE_linear (x : PlaceId) (t : EarlyTy) (v : SSAValue EarlyTy t)
    (h : rhoE x = some ⟨t, .value v⟩) (hl : carLanguage.operands.isCopy t = false) :
    (x = ⟨0⟩ ∧ v.id = 13) ∨ (x = ⟨3⟩ ∧ v.id = 14) := by
  unfold rhoE at h
  split at h
  · rename_i hx; cases h; exact Or.inl ⟨hx, rfl⟩
  split at h
  · rename_i hx; cases h; exact (Or.inr (⟨hx, rfl⟩))
  split at h
  · cases h; exact absurd hl (by decide)
  cases h
/-- **The entry `rho` of `B1`**, shared by both incoming edges: the header parameters `first` (10), `y` (11) and the carried `x` (12), and the roots bound in the same register on every edge that binds them: `t` (15), `f` (16), `d` (17). -/
def rhoB1 : Rho EarlyTy witnessLowering.literal := fun p =>
  if p = ⟨0⟩ then some ⟨tok, .value ⟨12⟩⟩
  else if p = ⟨1⟩ then some ⟨tok, .value ⟨11⟩⟩
  else if p = ⟨2⟩ then some ⟨bt, .value ⟨10⟩⟩
  else if p = ⟨5⟩ then some ⟨bt, .value ⟨15⟩⟩
  else if p = ⟨6⟩ then some ⟨bt, .value ⟨16⟩⟩
  else if p = ⟨7⟩ then some ⟨u8, .value ⟨17⟩⟩
  else none

theorem rhoB1_linear (x : PlaceId) (t : EarlyTy) (v : SSAValue EarlyTy t)
    (h : rhoB1 x = some ⟨t, .value v⟩) (hl : carLanguage.operands.isCopy t = false) :
    (x = ⟨0⟩ ∧ v.id = 12) ∨ (x = ⟨1⟩ ∧ v.id = 11) := by
  unfold rhoB1 at h
  split at h
  · rename_i hx; cases h; exact Or.inl ⟨hx, rfl⟩
  split at h
  · rename_i hx; cases h; exact (Or.inr (⟨hx, rfl⟩))
  split at h
  · cases h; exact absurd hl (by decide)
  split at h
  · cases h; exact absurd hl (by decide)
  split at h
  · cases h; exact absurd hl (by decide)
  split at h
  · cases h; exact absurd hl (by decide)
  cases h
/-- `rho` at the back-edge source: `x` re-points to `y`'s header register 11 (the zero-instruction `bind`), and `y` was moved. -/
def rho11 : Rho EarlyTy witnessLowering.literal := fun p =>
  if p = ⟨0⟩ then some ⟨tok, .value ⟨11⟩⟩
  else if p = ⟨2⟩ then some ⟨bt, .value ⟨10⟩⟩
  else if p = ⟨3⟩ then some ⟨tok, .value ⟨25⟩⟩
  else if p = ⟨5⟩ then some ⟨bt, .value ⟨15⟩⟩
  else if p = ⟨6⟩ then some ⟨bt, .value ⟨16⟩⟩
  else if p = ⟨7⟩ then some ⟨u8, .value ⟨17⟩⟩
  else none

theorem rho11_linear (x : PlaceId) (t : EarlyTy) (v : SSAValue EarlyTy t)
    (h : rho11 x = some ⟨t, .value v⟩) (hl : carLanguage.operands.isCopy t = false) :
    (x = ⟨0⟩ ∧ v.id = 11) ∨ (x = ⟨3⟩ ∧ v.id = 25) := by
  unfold rho11 at h
  split at h
  · rename_i hx; cases h; exact Or.inl ⟨hx, rfl⟩
  split at h
  · cases h; exact absurd hl (by decide)
  split at h
  · rename_i hx; cases h; exact (Or.inr (⟨hx, rfl⟩))
  split at h
  · cases h; exact absurd hl (by decide)
  split at h
  · cases h; exact absurd hl (by decide)
  split at h
  · cases h; exact absurd hl (by decide)
  cases h

theorem car_R_b0end : R (language := carLanguage) carMem carRV 0 rhoE [] [] c6 e0 :=
  R.of_checkpoint {
    frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
    addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
    effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
    matLiveAgree := fun p hp => absurd hp (carMem_not_mat p)
    matInitAgree := fun p hp => absurd hp (carMem_not_mat p)
    regLiveValid := fun p hp => by
      simp only [e0, cq, List.map_cons, List.map_nil, List.mem_cons,
        List.not_mem_nil, or_false] at hp
      rcases hp with rfl | rfl | rfl <;> exact Or.inr ⟨by decide, by with_unfolding_all rfl⟩
    virtAgree := fun x xTy hx hTy hxInit hTrk => by
      simp only [c6, cq, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
        or_false] at hxInit
      rcases hxInit with rfl | rfl | rfl
      · have hEq : bt = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨15⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : tok = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨14⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : tok = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨13⟩, rfl, rfl, by decide, by decide, rfl⟩
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := fun w wTy hwTy hwLin hwInit => by
      simp only [e0, cq, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
        or_false, PlaceId.mk.injEq] at hwInit
      rcases hwInit with h | h | h
      · have hw : w = 15 := by omega
        subst hw
        have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
      · have hw : w = 14 := by omega
        subst hw
        have hEqTy : tok = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨3⟩, rfl, rfl, by decide, rfl⟩
      · have hw : w = 13 := by omega
        subst hw
        have hEqTy : tok = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨0⟩, rfl, rfl, by decide, rfl⟩
    linearRhoUnique := fun x z tx tz vx vz _ _ _ _ hlx hlz hix hiz hrx hrz hid => by
      rcases rhoE_linear x tx vx hrx hlx with ⟨rfl, h1⟩ | ⟨rfl, h1⟩ <;>
        rcases rhoE_linear z tz vz hrz hlz with ⟨rfl, h2⟩ | ⟨rfl, h2⟩ <;>
        first | rfl | omega | exact absurd hix (by decide) | exact absurd hiz (by decide) }

theorem car_R_entry : R (language := carLanguage) carMem carRV 0 rhoB1 [] [] c7 e3 :=
  R.of_checkpoint {
    frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
    addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
    effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
    matLiveAgree := fun p hp => absurd hp (carMem_not_mat p)
    matInitAgree := fun p hp => absurd hp (carMem_not_mat p)
    regLiveValid := fun p hp => by
      simp only [e3, cq, EL, BL, List.map_cons, List.map_nil, List.mem_cons,
        List.not_mem_nil, or_false] at hp
      rcases hp with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl <;> exact Or.inr ⟨by decide, by with_unfolding_all rfl⟩
    virtAgree := fun x xTy hx hTy hxInit hTrk => by
      simp only [c7, cq, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
        or_false] at hxInit
      rcases hxInit with rfl | rfl | rfl | rfl
      · have hEq : tok = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨11⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : bt = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨10⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : bt = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨15⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : tok = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨12⟩, rfl, rfl, by decide, by decide, rfl⟩
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := fun w wTy hwTy hwLin hwInit => by
      simp only [e3, cq, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
        or_false, PlaceId.mk.injEq] at hwInit
      rcases hwInit with h | h | h | h | h
      · have hw : w = 12 := by omega
        subst hw
        have hEqTy : tok = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨0⟩, rfl, rfl, by decide, rfl⟩
      · have hw : w = 11 := by omega
        subst hw
        have hEqTy : tok = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨1⟩, rfl, rfl, by decide, rfl⟩
      · have hw : w = 10 := by omega
        subst hw
        have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
      · have hw : w = 22 := by omega
        subst hw
        have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
      · have hw : w = 15 := by omega
        subst hw
        have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
    linearRhoUnique := fun x z tx tz vx vz _ _ _ _ hlx hlz hix hiz hrx hrz hid => by
      rcases rhoB1_linear x tx vx hrx hlx with ⟨rfl, h1⟩ | ⟨rfl, h1⟩ <;>
        rcases rhoB1_linear z tz vz hrz hlz with ⟨rfl, h2⟩ | ⟨rfl, h2⟩ <;>
        first | rfl | omega | exact absurd hix (by decide) | exact absurd hiz (by decide) }

theorem car_R_back_src : R (language := carLanguage) carMem carRV 0 rho11 [] [] c11 r11 :=
  R.of_checkpoint {
    frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
    addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
    effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
    matLiveAgree := fun p hp => absurd hp (carMem_not_mat p)
    matInitAgree := fun p hp => absurd hp (carMem_not_mat p)
    regLiveValid := fun p hp => by
      simp only [r11, cq, EL, BL, RLc, List.map_cons, List.map_nil, List.mem_cons,
        List.not_mem_nil, or_false] at hp
      rcases hp with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl <;> exact Or.inr ⟨by decide, by with_unfolding_all rfl⟩
    virtAgree := fun x xTy hx hTy hxInit hTrk => by
      simp only [c11, cq, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
        or_false] at hxInit
      rcases hxInit with rfl | rfl | rfl | rfl | rfl | rfl
      · have hEq : bt = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨16⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : tok = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨25⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : tok = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨11⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : u8 = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨17⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : bt = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨10⟩, rfl, rfl, by decide, by decide, rfl⟩
      · have hEq : bt = xTy := Option.some.inj hTy
        subst hEq
        exact ⟨.value ⟨15⟩, rfl, rfl, by decide, by decide, rfl⟩
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := fun w wTy hwTy hwLin hwInit => by
      simp only [r11, cq, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil,
        or_false, PlaceId.mk.injEq] at hwInit
      rcases hwInit with h | h | h | h | h | h | h
      · have hw : w = 16 := by omega
        subst hw
        have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
      · have hw : w = 25 := by omega
        subst hw
        have hEqTy : tok = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨3⟩, rfl, rfl, by decide, rfl⟩
      · have hw : w = 17 := by omega
        subst hw
        have hEqTy : u8 = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
      · have hw : w = 11 := by omega
        subst hw
        have hEqTy : tok = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨0⟩, rfl, rfl, by decide, rfl⟩
      · have hw : w = 10 := by omega
        subst hw
        have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
      · have hw : w = 22 := by omega
        subst hw
        have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
      · have hw : w = 15 := by omega
        subst hw
        have hEqTy : bt = wTy := Option.some.inj hwTy; subst hEqTy; cases hwLin
    linearRhoUnique := fun x z tx tz vx vz _ _ _ _ hlx hlz hix hiz hrx hrz hid => by
      rcases rho11_linear x tx vx hrx hlx with ⟨rfl, h1⟩ | ⟨rfl, h1⟩ <;>
        rcases rho11_linear z tz vz hrz hlz with ⟨rfl, h2⟩ | ⟨rfl, h2⟩ <;>
        first | rfl | omega | exact absurd hix (by decide) | exact absurd hiz (by decide) }

/-! ### The back edge from the generic theorem

The back edge meets the `RenamingOf` edge clause (`car_back_clause`), so `R` after it under
`B1`'s entry `rho` follows from `EdgeRenaming.simulates`. The run's states are the concrete
ones, because transfers into virtual parameters have one successor. -/

/-- The loop's states have no addresses, moves, callers, zero values or ownership: they are well
formed when their lists are. -/
theorem cq_wf (memory : Memory witnessLowering witnessProfile) {blk instr : Nat} {vv : List (Nat × V)}
    {live init : List Nat} (hLN : (live.map PlaceId.mk).Nodup) (hIN : (init.map PlaceId.mk).Nodup)
    (hIL : ∀ p ∈ init.map PlaceId.mk, p ∈ live.map PlaceId.mk) :
    Memory.StateWF (language := carLanguage) memory (cq blk instr vv live init) :=
  Memory.StateWF.of_unaddressed (language := carLanguage) ⟨hLN, .nil, fun _ _ h => nomatch h⟩ hIN hIL
    (fun _ h => nomatch h) (fun _ h => nomatch h) (fun _ _ h => nomatch h) rfl rfl rfl .empty

theorem carCompat : FrameCompat (language := carLanguage) carMem carSSA witnessFn 0 where
  baseEq := rfl
  matRootType := fun p hp => absurd hp (carMem_not_mat p)
  matClass := fun p hp => absurd hp (carMem_not_mat p)
  matLayout := fun p hp => absurd hp (carMem_not_mat p)
  matMutable := fun p hp => absurd hp (carMem_not_mat p)

theorem carHeader : HeaderAgree (language := carLanguage) carMem carSSA := ⟨rfl, rfl, rfl, rfl⟩

/-- `rho` after the back edge's argument reads (`move w` clears `w`). -/
def rho11a : Rho EarlyTy witnessLowering.literal := updateRho rho11 ⟨3⟩ none

/-- The back edge's source arguments `first := copy f`, `y := move w`. -/
def backArgs : Args (MemoryRead carLanguage.operands.Ty witnessLowering.literal) [bt, tok] :=
  .cons (.copy (vp 6)) (.cons (.move (vp 3)) .nil)
/-- Their renaming: `f` in register 16, `w` in register 25. -/
def backSArgs : Args (SSARead carLanguage.operands.Ty witnessLowering.literal) [bt, tok] :=
  .cons (.value ⟨16⟩) (.cons (.value ⟨25⟩) .nil)
/-- `B1`'s parameters `first`, `y` with their capture registers 19, 20. -/
def backSlots0 : List (EdgeSlot carLanguage.operands.Ty Unit) := [.virt bt ⟨2⟩ ⟨19⟩ (), .virt tok ⟨1⟩ ⟨20⟩ ()]
/-- The carried `x`: in register 11 at the source, captured into 21, header register 12. -/
def backKs0 : List (CarriedSlot carLanguage.operands.Ty witnessLowering.literal Unit) :=
  [⟨tok, ⟨0⟩, .value ⟨11⟩, ⟨21⟩, ⟨12⟩, ()⟩]
def blkAt (i : Nat) : MemoryBlock witnessLowering :=
  (carRV.metaView.functions.head?.map fun f => f.2.2.blocks[i]?).join.getD ⟨⟨0⟩, [], [], .ret none, []⟩
def memBlk1 : MemoryBlock witnessLowering :=
  (carMem.functions.head?.map fun f => f.2.2.blocks[1]?).join.getD ⟨⟨0⟩, [], [], .ret none, []⟩

/-- `rho11` maps a root outside `{first, y, x}` to a register outside `{10, 11, 12}`, and
`rho11a` maps one to a register outside the capture registers `{19, 20, 21}` and agrees there with
`rhoB1`. -/
theorem rho11_cases (z : PlaceId) (sr : Sigma (SSARead EarlyTy witnessLowering.literal))
    (h : rho11 z = some sr) :
    (z = ⟨0⟩ ∧ sr = ⟨tok, .value ⟨11⟩⟩) ∨ (z = ⟨2⟩ ∧ sr = ⟨bt, .value ⟨10⟩⟩) ∨
    (z = ⟨3⟩ ∧ sr = ⟨tok, .value ⟨25⟩⟩) ∨ (z = ⟨5⟩ ∧ sr = ⟨bt, .value ⟨15⟩⟩) ∨
    (z = ⟨6⟩ ∧ sr = ⟨bt, .value ⟨16⟩⟩) ∨ (z = ⟨7⟩ ∧ sr = ⟨u8, .value ⟨17⟩⟩) := by
  unfold rho11 at h
  split at h; · exact Or.inl ⟨by assumption, (Option.some.inj h).symm⟩
  split at h; · exact Or.inr (Or.inl ⟨by assumption, (Option.some.inj h).symm⟩)
  split at h; · exact Or.inr (Or.inr (Or.inl ⟨by assumption, (Option.some.inj h).symm⟩))
  split at h; · exact Or.inr (Or.inr (Or.inr (Or.inl ⟨by assumption, (Option.some.inj h).symm⟩)))
  split at h; · exact Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨by assumption, (Option.some.inj h).symm⟩))))
  split at h; · exact Or.inr (Or.inr (Or.inr (Or.inr (Or.inr ⟨by assumption, (Option.some.inj h).symm⟩))))
  cases h

/-- The carried `x` is in the certificate's incoming set at `B1`. -/
theorem car_x_incoming :
    letI := carLanguage.typeDecidableEq
    ((⟨0⟩ : PlaceId), tok) ∈ ((carMem.functions.head?.map fun f =>
      f.2.2.incomingBindings carLanguage.operands.isCopy ⟨1⟩).getD []) := by decide +kernel

/-- **The back edge meets the `RenamingOf` edge clause.** -/
theorem car_back_clause :
    EdgeRenaming (language := carLanguage) carMem carRV 0 witnessFn (fun i => .jumpArg witnessFn ⟨2⟩ ⟨1⟩ i)
      rhoB1 ⟨1⟩ ⟨4⟩ ⟨5⟩ backArgs [] backSArgs rho11 rho11a backSlots0 [10, 11] backKs0
      (blkAt 4) (blkAt 5) (blkAt 1) memBlk1 where
  argsRename := .cons (ReadRenames.virtualCopy ⟨6⟩ (.value ⟨16⟩) rfl)
    (.cons (ReadRenames.virtualMove ⟨3⟩ (.value ⟨25⟩) rfl) .nil)
  loadsFresh := .nil
  tysEq := rfl
  blockOfM := by with_unfolding_all rfl
  paramsM := rfl
  blockOfS := by with_unfolding_all rfl
  paramsS := by with_unfolding_all rfl
  bodyS := by with_unfolding_all rfl
  endS := by with_unfolding_all rfl
  blockOfC := by with_unfolding_all rfl
  paramsC := by with_unfolding_all rfl
  bodyC := ⟨.jumpEdge witnessFn ⟨4⟩ ⟨5⟩, by with_unfolding_all rfl⟩
  endC := by with_unfolding_all rfl
  blockOfT := by with_unfolding_all rfl
  paramsT := by with_unfolding_all rfl
  psLen := by decide
  capFresh := by
    intro c hc x sr hx
    simp only [edgeCaps, backSlots0, backKs0, EdgeSlot.allCaps, List.map_cons, List.map,
      List.cons_append, List.nil_append, List.mem_cons, List.not_mem_nil, or_false] at hc
    unfold rho11a updateRho at hx
    split at hx
    · cases hx
    · rcases rho11_cases x sr hx with ⟨_, rfl⟩ | ⟨_, rfl⟩ | ⟨_, rfl⟩ | ⟨_, rfl⟩ | ⟨_, rfl⟩ | ⟨_, rfl⟩ <;>
        rcases hc with rfl | rfl | rfl <;> decide
  carriedIncoming := by
    intro k hk
    obtain rfl := List.mem_singleton.mp hk
    exact ⟨_, rfl, by with_unfolding_all exact car_x_incoming⟩
  carriedVirtual := by
    intro k hk
    obtain rfl := List.mem_singleton.mp hk
    exact ⟨rfl, rfl⟩
  carriedNotParam := by
    intro k hk sl hsl
    obtain rfl := List.mem_singleton.mp hk
    simp only [backSlots0, List.mem_cons, List.not_mem_nil, or_false] at hsl
    rcases hsl with rfl | rfl <;> decide
  carriedRho := by
    intro k hk
    obtain rfl := List.mem_singleton.mp hk
    rfl
  carriedLitCopy := by
    intro k hk lit hl
    obtain rfl := List.mem_singleton.mp hk
    cases hl
  xNodup := by decide
  pc := by
    intro j hj j' hj'
    simp only [edgeJumps, backSlots0, backKs0, EdgeSlot.jumps, List.map,
      List.cons_append, List.nil_append, List.mem_cons, List.not_mem_nil, or_false] at hj hj'
    rcases hj with rfl | rfl | rfl <;> rcases hj' with rfl | rfl | rfl <;> decide
  nonInterfering := by
    intro z sr hz h
    rcases rho11_cases z sr h with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;>
      first | exact absurd (by decide) hz | decide
  entryAt := by
    intro j hj
    simp only [edgeJumps, backSlots0, backKs0, EdgeSlot.jumps, List.map,
      List.cons_append, List.nil_append, List.mem_cons, List.not_mem_nil, or_false] at hj
    rcases hj with rfl | rfl | rfl <;> rfl
  keepLinear := by
    intro z e hz h hc
    clear hc
    unfold rho11a updateRho at h
    split at h
    · cases h
    · rcases rho11_cases z e h with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;>
        first | exact absurd (by decide) hz | (rename_i hne; exact absurd rfl hne) | rfl
  agree := by
    intro z e hz h
    unfold rhoB1 at h
    repeat (split at h; · (rename_i hp; subst hp; first | exact absurd (by decide) hz | (cases h; rfl)))
    cases h

/-- The `Memory` state after the back edge's argument reads (`move w`). -/
def c11r : MemoryRegisters carLanguage witnessProfile := cq 2 6 [(6, F), (0, K), (7, Z), (2, T), (5, T)] L2 [6, 0, 7, 2, 5]

/-- Every parameter of the lowering's block `b` is a virtual register (the constructor fact). -/
theorem carRV_params_virtual (q : MemoryRegisters carLanguage witnessProfile) (b : BlockId) (blk : MemoryBlock witnessLowering) (hb : RV.blockAt (language := carLanguage) { q with block := b } = some blk) :
    ∀ p ∈ blk.params, p.2.storage = .virtual ∧ RV.classAt q.frame p.2.logical.root = some .virtual :=
  carSSA.regView_params_virtual (language := carLanguage) carFormed _ _ hb

/-- The back edge's source block `B2` of the source program. -/
def memBlk2 : MemoryBlock witnessLowering :=
  (carMem.functions.head?.map fun f => f.2.2.blocks[2]?).join.getD ⟨⟨0⟩, [], [], .ret none, []⟩

/-- **The definite-binding certificate holds at the back-edge source**: `c11` is reached from
`Initial` by fourteen `Memory` steps, each of which keeps `CertBound`. -/
theorem car_cert_c11 : CertBound (language := carLanguage) carMem c11 := by
  have hDB := (Memory.checkDefinitelyBound_iff (language := carLanguage) carMem).mp carMem_definitelyBound
  obtain ⟨h0, s1, s2, s3, s4, s5, s6⟩ := car_b0
  obtain ⟨t1, t2, t3, t4, t5, t6⟩ := car_store
  exact (((((CertBound.initial hDB h0).step hDB s1).step hDB s2 |>.step hDB s3 |>.step hDB s4
    |>.step hDB s5 |>.step hDB s6 |>.step hDB car_jump1 |>.step hDB car_branch1
    |>.step hDB t1 |>.step hDB t2 |>.step hDB t3 |>.step hDB t4 |>.step hDB t5 |>.step hDB t6)))

/-- **`R` after the back edge, from the generic theorem**, under the same entry `rho` of `B1`
as the entry edge (`car_R_entry`). The carried root `x` is bound by the certificate, not by a
hypothesis. -/
theorem car_R_back : R (language := carLanguage) carMem carRV 0 rhoB1 [] [] c12 n1 := by
  obtain ⟨ks, hks, qS', qL', qC', qa, qt, n'', vs, h1, h2, h3, h4, h5, h6, hR⟩ :=
    car_back_clause.simulates_parts (language := carLanguage) carFormed carHeader (q := c11) (qMid := c11r) (vals := [F, K]) rfl 
      carCompat (by decide) car_R_back_src (cq_wf carMem (by decide) (by decide) (by decide)) (cq_wf carRV.metaView (by decide) (by decide) (by decide))
      (by
        refine ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, fun v q1 h => ?_⟩
        have h' : carMem.readValue (language := carLanguage) c11 (.copy (vp 6 (ty := bt))) = some (F, c11) := by
          with_unfolding_all rfl
        obtain ⟨-, rfl⟩ := Prod.mk.inj (Option.some.inj (h.symm.trans h'))
        exact ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, fun _ _ _ => trivial⟩)
      [.virt bt ⟨2⟩ ⟨19⟩ F, .virt tok ⟨1⟩ ⟨20⟩ K] rfl
      (by with_unfolding_all rfl) rfl
      ⟨rfl, rfl, fun _ => ⟨rfl, by decide⟩, by decide, rfl, rfl, fun h => absurd h (by decide), by decide, trivial⟩
      car_transfer2
      (fun x t hI hC => CertBound.carried (srcM := memBlk2)
        ((Memory.checkDefinitelyBound_iff (language := carLanguage) carMem).mp carMem_definitelyBound)
        car_cert_c11 (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
        (by with_unfolding_all rfl) hI hC)
  have hl := congrArg List.length hks
  simp only [List.length_map, backKs0] at hl
  obtain ⟨⟨kty, kx, kcur, kcap, kparam, kv⟩, rfl⟩ := List.length_eq_one_iff.mp hl
  simp only [List.map_cons, List.map_nil, backKs0, CarriedSlot.shape] at hks
  cases hks
  have e1 : qS' = qS := Transfer.unique_of_virtual
    (fun blk hb => carRV_params_virtual r11 _ blk hb) h1 rvT_S
  subst e1
  have e2 := ExecSyntheticLoads.nil_eq h2
  subst e2
  have e3 : qC' = qC := Transfer.unique_of_virtual
    (fun blk hb => carRV_params_virtual qS _ blk hb) h3 (by with_unfolding_all exact rvT_C)
  subst e3
  have h4' : RV.readOperands (language := carLanguage) [] qC = some ([], qC) := rfl
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (h4'.symm.trans h4))
  have e5 : qt = qC := WriteParams.nil_eq (show RV.WriteParams (language := carLanguage) [] [] qC qt false _ from h5)
  subst e5
  have e6 : n'' = n1 := Transfer.unique_of_virtual
    (fun blk hb => carRV_params_virtual qC _ blk hb) h6 (by with_unfolding_all exact rvT_T)
  subst e6
  exact hR

/-- **The back edge as register-view program steps.** From the end of the lowered `B2`, the
`RegView` runs `B2`'s jump, the split block, the capture block's synthetic `transfer` and its
jump to `B1`, each a `SpikeRegView.Step` fetched from `carRV.bodies`, into a state related to
`c12` under `B1`'s entry `rho`. -/
theorem car_back_steps :
    ∃ n'', Steps (carRV.Step (language := carLanguage)) r11 n'' ∧ R (language := carLanguage) carMem carRV 0 rhoB1 [] [] c12 n'' :=
  have h := car_back_clause.simulates (language := carLanguage) carFormed carHeader (q := c11) (qMid := c11r) (vals := [F, K]) rfl 
      carCompat (by decide) car_R_back_src (cq_wf carMem (by decide) (by decide) (by decide)) (cq_wf carRV.metaView (by decide) (by decide) (by decide))
      (by
        refine ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, fun v q1 h => ?_⟩
        have h' : carMem.readValue (language := carLanguage) c11 (.copy (vp 6 (ty := bt))) = some (F, c11) := by
          with_unfolding_all rfl
        obtain ⟨-, rfl⟩ := Prod.mk.inj (Option.some.inj (h.symm.trans h'))
        exact ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, fun _ _ _ => trivial⟩)
      [.virt bt ⟨2⟩ ⟨19⟩ F, .virt tok ⟨1⟩ ⟨20⟩ K] rfl
      (by with_unfolding_all rfl) rfl
      ⟨rfl, rfl, fun _ => ⟨rfl, by decide⟩, by decide, rfl, rfl, fun h => absurd h (by decide), by decide, trivial⟩
      car_transfer2
      (srcM := memBlk2)
      ((Memory.checkDefinitelyBound_iff (language := carLanguage) carMem).mp carMem_definitelyBound)
      car_cert_c11 (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl
    (blkB := blkAt 2) (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl)
  let ⟨n'', ⟨hS, _⟩, hR⟩ := h
  ⟨n'', hS, hR⟩

/-- `B1`'s branch arm to `B_store` meets the `RenamingOf` edge clause: split block `⟨8⟩`, capture
block `⟨9⟩`, no parameters and no carried roots, so `B_store`'s entry `rho` is `rhoB1`. -/
theorem car_branch_yes_clause :
    EdgeRenaming (language := carLanguage) carMem carRV 0 witnessFn
      (fun i => .branchYesArg witnessFn ⟨1⟩ ⟨2⟩ i) rhoB1 ⟨2⟩ ⟨8⟩ ⟨9⟩ .nil [] .nil rhoB1 rhoB1 [] [] []
      (blkAt 8) (blkAt 9) (blkAt 2) memBlk2 where
  argsRename := .nil
  loadsFresh := .nil
  tysEq := rfl
  blockOfM := by with_unfolding_all rfl
  paramsM := rfl
  blockOfS := by with_unfolding_all rfl
  paramsS := by with_unfolding_all rfl
  bodyS := by with_unfolding_all rfl
  endS := by with_unfolding_all rfl
  blockOfC := by with_unfolding_all rfl
  paramsC := by with_unfolding_all rfl
  bodyC := ⟨.branchYes witnessFn ⟨1⟩ ⟨2⟩, by with_unfolding_all rfl⟩
  endC := by with_unfolding_all rfl
  blockOfT := by with_unfolding_all rfl
  paramsT := by with_unfolding_all rfl
  psLen := by decide
  capFresh := fun c hc => by simp [edgeCaps, EdgeSlot.allCaps] at hc
  carriedIncoming := fun k hk => nomatch hk
  carriedVirtual := fun k hk => nomatch hk
  carriedNotParam := fun k hk => nomatch hk
  carriedRho := fun k hk => nomatch hk
  carriedLitCopy := fun k hk => nomatch hk
  xNodup := by decide
  pc := fun j hj => by simp [edgeJumps, EdgeSlot.jumps] at hj
  nonInterfering := fun z sr _ _ => by
    obtain ⟨t, r⟩ := sr
    cases r <;> simp [edgeJumps, EdgeSlot.jumps]
  entryAt := fun j hj => by simp [edgeJumps, EdgeSlot.jumps] at hj
  keepLinear := fun _ _ _ h _ => h
  agree := fun _ _ _ h => h

/-- **The branch at `B1` from the generic theorem** (`branch_simulates_at`): from `B1` entered by the
entry edge, the source branches to `B_store` (`first` is true); the lowering branches on register
10 into the arm's split block and runs the split into `B_store`, all `SpikeRegView.Step`s, into a
state related to `c8` under `B_store`'s entry `rho`. -/
theorem car_branch_steps :
    ∃ n'', Steps (carRV.Step (language := carLanguage)) e3 n'' ∧
      R (language := carLanguage) carMem carRV 0 rhoB1 [] [] c8 n'' := by
  have hDB := (Memory.checkDefinitelyBound_iff (language := carLanguage) carMem).mp carMem_definitelyBound
  have hCert : CertBound (language := carLanguage) carMem c7 := by
    obtain ⟨h0, s1, s2, s3, s4, s5, s6⟩ := car_b0
    exact (((CertBound.initial hDB h0).step hDB s1).step hDB s2 |>.step hDB s3 |>.step hDB s4
      |>.step hDB s5 |>.step hDB s6 |>.step hDB car_jump1)
  have hT : carMem.Transfer (language := carLanguage) ⟨⟨2⟩, []⟩ c7 c8 false := by
    refine ⟨[], c7, _, rfl, by with_unfolding_all rfl, rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    exact .nil _
  obtain ⟨n'', ⟨hS, -⟩, hR⟩ := branch_simulates_at (language := carLanguage) carFormed carHeader (flag := true) (sTest := .value ⟨10⟩) (src := ⟨1⟩)
    (ReadRenames.virtualCopy ⟨2⟩ (.value ⟨10⟩) rfl) car_branch_yes_clause rfl rfl rfl carCompat (fun _ h => nomatch h) car_R_entry
    (cq_wf carMem (by decide) (by decide) (by decide)) (cq_wf carRV.metaView (by decide) (by decide) (by decide))
    ⟨rfl, rfl, by decide, by decide, rfl⟩ (v := T) (by with_unfolding_all rfl) rfl trivial [] rfl rfl rfl
    trivial hT hDB hCert (srcM := memBlk1) (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl
    (bodyB := []) (blkB := blkAt 1) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl
  exact ⟨n'', hS, hR⟩

/-! ### Without carried parameters the valid variant fails

Design (c) without carried roots re-points only the header parameters. On each edge the
register jump then keeps every other root where the edge source had it (`hOther` of
`mixed_edge_simulates`). -/

/-- The back edge without carrying `x`: captures 19, 20 for `first`, `y`. -/
def ncBackSlots : List (EdgeSlot EarlyTy V) := [.virt bt ⟨2⟩ ⟨19⟩ F, .virt tok ⟨1⟩ ⟨20⟩ K]
def ncBackJs : List (JumpSlot EarlyTy V) := [⟨bt, ⟨2⟩, ⟨19⟩, ⟨10⟩, F⟩, ⟨tok, ⟨1⟩, ⟨20⟩, ⟨11⟩, K⟩]
/-- The entry edge without carrying `x`: captures 22, 23 for `first`, `y`. -/
def ncEntrySlots : List (EdgeSlot EarlyTy V) := [.virt bt ⟨2⟩ ⟨22⟩ T, .virt tok ⟨1⟩ ⟨23⟩ K]
/-- `rho` after the argument reads (`move w` clears `w`). -/
def rhoEa : Rho EarlyTy witnessLowering.literal := updateRho rhoE ⟨3⟩ none

/-- **The design without carried parameters fails on the valid variant, twice.**
1. The step-3 side condition `hPFresh` fails on the back edge: `x` is initialized after
   the edge and still aliases `y`'s header register 11, but it is not re-pointed.
2. The join fails: the two edges leave `x` in different registers (13 from `B0`, 11 from
   the back edge), so no single entry `rho` of `B1` agrees with both. -/
theorem nocarry_fails :
    ¬ (∀ j ∈ ncBackJs, ∀ z ∈ c12.initialized,
        carMem.classAt (language := carLanguage) c11.frame z = some .virtual →
        ∀ tz (r : SSAValue EarlyTy tz),
          EdgeSlot.rhoAfter rho11a ncBackSlots z = some ⟨tz, .value r⟩ → r.id = j.p.id →
          z ∈ jumpXs (language := carLanguage) ncBackJs) ∧
    ¬ ∃ e : Rho EarlyTy witnessLowering.literal,
        e ⟨0⟩ = EdgeSlot.rhoAfter rhoEa ncEntrySlots ⟨0⟩ ∧
        e ⟨0⟩ = EdgeSlot.rhoAfter rho11a ncBackSlots ⟨0⟩ := by
  refine ⟨fun h => ?_, fun ⟨e, h1, h2⟩ => ?_⟩
  · have hx := h ⟨tok, ⟨1⟩, ⟨20⟩, ⟨11⟩, K⟩ (by simp [ncBackJs]) ⟨0⟩ (by decide)
      (by with_unfolding_all rfl) tok ⟨11⟩ (by with_unfolding_all rfl) rfl
    exact absurd hx (by decide)
  · have h := h1.symm.trans h2
    have h' : (some ⟨tok, .value ⟨13⟩⟩ : Option (Sigma (SSARead EarlyTy witnessLowering.literal))) =
        some ⟨tok, .value ⟨11⟩⟩ := h
    simp at h'

/-- The old item-8 loop (`LoopWitness.loopMem`) is **not a valid input**: `B_exit` consumes
`x`, which is unbound on `B0 → B1 → B_exit`. -/
theorem loopMem_invalid :
    (LoopWitness.loopMem oc).checkDefinitelyBound (language := LoopWitness.loopLanguage) = false := by
  decide +kernel

/-- **The valid loop through carried parameters.** The source runs from `Initial` and returns.
The lowering runs from its initial state through both edges (each the capture split with the
carried `x`) and returns too. `R` relates the two at both ends of both edges, and both edges
into `B1` arrive under the same entry `rho`. -/
theorem car_loop :
    carMem.checkDefinitelyBound (language := carLanguage) = true ∧
    carMem.Initial (language := carLanguage) (cq 0 0 [] [] []) ∧
    (∃ status, carMem.terminalObservation (language := carLanguage) c15 =
      some (.returned status ByteArray.empty)) ∧
    carRV.Initial (language := carLanguage) (cq 0 0 [] [] []) ∧
    (∃ status, carRV.terminalObservation (language := carLanguage) n3 =
      some (.returned status ByteArray.empty)) ∧
    R (language := carLanguage) carMem carRV 0 rhoE [] [] c6 e0 ∧
    carMem.Step (language := carLanguage) c6 c7 ∧
    R (language := carLanguage) carMem carRV 0 rhoB1 [] [] c7 e3 ∧
    R (language := carLanguage) carMem carRV 0 rho11 [] [] c11 r11 ∧
    carMem.Step (language := carLanguage) c11 c12 ∧
    R (language := carLanguage) carMem carRV 0 rhoB1 [] [] c12 n1 :=
  ⟨carMem_definitelyBound, car_b0.1, car_returns, rv_b0.1, rv_returns.2.2.2.2.2, car_R_b0end,
    car_jump1, car_R_entry, car_R_back_src, car_jump2, car_R_back⟩

end LoopCarried
end Concrete.Memory.SSARenamingSpike
