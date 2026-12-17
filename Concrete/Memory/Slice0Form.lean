import Concrete.Memory.Slice0SSA
import Concrete.SSA.ZSTErasure.WF

/-!
# The segment a slice-0 program lowers to

`SegOk` states what one lowered segment is: straight-line blocks of `u8` additions whose reads are
literals or registers defined earlier in the same block, registers and blocks numbered
consecutively, and branches to blocks of the segment with matching parameters. `lowerInsts_segOk`
proves it of every segment `lowerInsts` produces from scoped rows.

From that shape, `ssaWF_memoryOf` proves the candidate the producer builds is `SSA.WF`, so on a
slice-0 program the registered SSA producer refuses only at its metered renaming check
(`buildSSA_refusal_renaming`), and an accepted one is the segment's (`buildSSA_segment`).
-/

namespace Concrete.Memory.Slice0Shape

open ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Frontend.CoreRefusals (Scoped)
open Concrete.Core.LowerMIR (byteTy encodeU8Literal)

variable {slice : Slice}

def boolTy : EarlyTy := .scalar .bool

/-- The registers in scope at a program point, with their types. -/
abbrev Regs := List (Nat × EarlyTy)

/-- A `u8` read of a valid literal or of a register in scope. -/
def ReadOk (regs : Regs) (read : SSARead EarlyTy (EarlyLowering slice).literal byteTy) : Prop :=
  match read with
  | .literal l => ssaReadLiteralOk (sliceLanguage slice) (lang := EarlyLowering slice)
      ⟨byteTy, .literal l⟩ = true
  | .value v => (v.id, byteTy) ∈ regs

theorem ReadOk.mono {regs more : Regs} {read : SSARead EarlyTy (EarlyLowering slice).literal byteTy}
    (sub : ∀ r ∈ regs, r ∈ more) (ok : ReadOk regs read) : ReadOk more read := by
  cases read with
  | literal => exact ok
  | value => exact sub _ ok

def EnvOk (regs : Regs) (env : Env slice) : Prop :=
  ∀ p ty read, env p = some ⟨ty, read⟩ → ∃ same : ty = byteTy, ReadOk regs (same ▸ read)

theorem EnvOk.mono {regs more : Regs} {env : Env slice} (sub : ∀ r ∈ regs, r ∈ more)
    (ok : EnvOk regs env) : EnvOk more env := fun p ty read found =>
  let ⟨same, here⟩ := ok p ty read found; ⟨same, here.mono sub⟩

theorem EnvOk.set {regs : Regs} {env : Env slice} (ok : EnvOk regs env) (root : PlaceId)
    {read : SSARead EarlyTy (EarlyLowering slice).literal byteTy} (here : ReadOk regs read) :
    EnvOk regs (env.set root ⟨byteTy, read⟩) := by
  intro p ty other found
  unfold Env.set at found
  split at found
  · cases found; exact ⟨rfl, here⟩
  · exact ok p ty other found

/-- The additions slice 0 emits, each reading registers in scope. The registers they define are added
to the scope; that they are fresh is `SegOk`'s consecutive numbering, not stated here. -/
inductive BodyOk : Regs → Body slice → Regs → Prop
  | nil {regs} : BodyOk regs [] regs
  | add {regs rest out o n left right} : ReadOk regs left → ReadOk regs right →
      BodyOk (regs ++ [(n, byteTy)]) rest out →
      BodyOk regs (.located o (.op (opcode := .arithmetic (.plain .add)) (ty := byteTy) (.reg ⟨n⟩) ()
        (.cons left (.cons right .nil)) [⟨0, .overflow, .discharged⟩] []) :: rest) out
  | overflow {regs rest out o n m left right} : ReadOk regs left → ReadOk regs right →
      BodyOk (regs ++ [(n, byteTy), (m, boolTy)]) rest out →
      BodyOk regs (.located o (.addWithOverflow .u8 (.reg ⟨n⟩) (.reg ⟨m⟩) left right) :: rest) out

/-- A block's identity and its parameter types. -/
abbrev Sig := BlockId × List EarlyTy

def blockSig (b : EarlySSABlock slice) : Sig := (b.id, b.params.map Sigma.fst)

def ArgOk (regs : Regs) (arg : TypedRead slice) : Prop :=
  ∃ read, arg = ⟨byteTy, read⟩ ∧ ReadOk regs read

inductive EndingOk (sigs : List Sig) (regs : Regs) : EarlySSATerm slice → Prop
  | ret {read} : ReadOk regs read → EndingOk sigs regs (.ret (some ⟨byteTy, read⟩))
  | trap {o} : EndingOk sigs regs (.trap .overflow o)
  | jump {target} : (target, []) ∈ sigs → EndingOk sigs regs (.jump ⟨target, []⟩)
  | branch {flag trapId cont args} : (flag, boolTy) ∈ regs → (trapId, []) ∈ sigs →
      (cont, args.map Sigma.fst) ∈ sigs → (∀ arg ∈ args, ArgOk regs arg) →
      EndingOk sigs regs (.branch (.value ⟨flag⟩) ⟨trapId, []⟩ ⟨cont, args⟩)

theorem EndingOk.mono {sigs more : List Sig} {regs : Regs} {term : EarlySSATerm slice}
    (sub : ∀ s ∈ sigs, s ∈ more) (ok : EndingOk sigs regs term) : EndingOk more regs term := by
  cases ok with
  | ret h => exact .ret h
  | trap => exact .trap
  | jump h => exact .jump (sub _ h)
  | branch f t c a => exact .branch f (sub _ t) (sub _ c) a

def paramRegs (params : List (Sigma (SSAValue EarlyTy))) : Regs := params.map fun p => (p.2.id, p.1)

structure BlockOk (sigs : List Sig) (b : EarlySSABlock slice) : Prop where
  params : ∀ p ∈ b.params, p.1 = byteTy
  code : ∃ out, BodyOk (paramRegs b.params) b.body out ∧ EndingOk sigs out b.ending

theorem BlockOk.mono {sigs more : List Sig} {b : EarlySSABlock slice}
    (sub : ∀ s ∈ sigs, s ∈ more) (ok : BlockOk sigs b) : BlockOk more b :=
  ⟨ok.params, let ⟨out, body, ending⟩ := ok.code; ⟨out, body, ending.mono sub⟩⟩

/-- The register numbers a body defines, in order. -/
def bodyIds (body : Body slice) : List Nat := body.flatMap fun op => (opDefs op).map (·.2.id)

def blockIds (b : EarlySSABlock slice) : List Nat := b.params.map (·.2.id) ++ bodyIds b.body

def bodyOrigins (body : Body slice) : List Origin := body.filterMap fun
  | .located o _ => some o
  | .synthetic .. => none

def blockOrigins (b : EarlySSABlock slice) : List Origin :=
  bodyOrigins b.body ++ b.boundaryOrigins ++ b.ending.origins

structure SegOk (regs : Regs) (nr nb : Nat) (origins : List Origin) (seg : LoweredSegment slice) :
    Prop where
  code : ∃ out, BodyOk regs seg.body out ∧ EndingOk (seg.extraBlocks.map blockSig) out seg.ending
  blocks : ∀ b ∈ seg.extraBlocks, BlockOk (seg.extraBlocks.map blockSig) b
  regsUp : nr ≤ seg.nextReg
  defs : bodyIds seg.body ++ seg.extraBlocks.flatMap blockIds = List.range' nr (seg.nextReg - nr)
  blocksUp : nb ≤ seg.nextBlock
  ids : seg.extraBlocks.map (·.id.id) = List.range' nb (seg.nextBlock - nb)
  origins : ∀ o, o ∈ bodyOrigins seg.body ++ seg.boundaryOrigins ++ seg.ending.origins ++
    seg.extraBlocks.flatMap blockOrigins → o ∈ origins

/-- A statement's literals are valid `u8` literals. -/
def AtomValid (slice : Slice) : Slice0.Atom → Prop
  | .lit n => ssaReadLiteralOk (sliceLanguage slice) (lang := EarlyLowering slice)
      ⟨byteTy, .literal ⟨encodeU8Literal n⟩⟩ = true
  | .var _ => True

def ExprValid (slice : Slice) : Slice0.Expr → Prop
  | .atom a => AtomValid slice a
  | .add l r => AtomValid slice l ∧ AtomValid slice r

theorem lowerRead_ok {regs : Regs} {env : Env slice} {scope : List PlaceId} {a : Slice0.Atom}
    (ok : EnvOk regs env) (covers : Covers scope env) (reads : Reads scope a)
    (valid : AtomValid slice a) (site : CFGSite) (nr : Nat) :
    ∃ read, lowerRead site env (memRead (slice := slice) a) nr = .ok ([], read, nr) ∧
      ReadOk regs read := by
  cases a with
  | lit n => exact ⟨_, rfl, valid⟩
  | var x =>
    obtain ⟨⟨ty, read⟩, found⟩ := Option.isSome_iff_exists.mp (covers _ reads)
    obtain ⟨rfl, here⟩ := ok _ ty read found
    refine ⟨read, ?_, here⟩
    have typed : lookupTyped env ⟨x.id⟩ byteTy = some read := by
      simp only [lookupTyped, found, dite_true]
    simp only [memRead, lowerRead, place, List.isEmpty_nil, ite_true]
    rw [typed]

theorem allocFresh_ids (types : List EarlyTy) (next : Nat) :
    (allocFreshParams types next).1.map (·.2.id) = List.range' next types.length ∧
      (allocFreshParams types next).2 = next + types.length := by
  induction types generalizing next with
  | nil => exact ⟨rfl, rfl⟩
  | cons ty rest ih =>
    obtain ⟨ids, last⟩ := ih (next + 1)
    simp only [allocFreshParams, List.map_cons, List.length_cons, List.range'_succ, ids, last, true_and]
    omega

theorem envFromSlots_ok {slots : List (PlaceId × EarlyTy)}
    {params : List (Sigma (SSAValue EarlyTy))} (all : ∀ p ∈ params, p.1 = byteTy) :
    EnvOk (paramRegs params) (envFromSlots (slice := slice) slots params) := by
  induction slots generalizing params with
  | nil => exact fun _ _ _ found => nomatch found
  | cons slot rest ih =>
    cases params with
    | nil => exact fun _ _ _ found => nomatch found
    | cons param params =>
      obtain ⟨ty, v⟩ := param
      obtain rfl : ty = byteTy := all _ (.head _)
      exact ((ih fun p m => all p (.tail _ m)).mono fun _ m => .tail _ m).set slot.1
        (read := .value v) (.head _)

/-- The continuation of a residual addition. -/
theorem continuation_ok {all : List Row} {env : Env slice} {scope : List PlaceId} {x : Var}
    {regs : Regs} {wrapped first : Nat} (ok : EnvOk regs env) (covers : Covers scope env)
    (within : ∀ p ∈ scope, p ∈ names all) (bound : (wrapped, byteTy) ∈ regs) :
    let cont := continuationPlan (classes all) env (place x) ⟨wrapped⟩ first
    EnvOk (paramRegs cont.params) cont.env ∧ Covers (⟨x.id⟩ :: scope) cont.env ∧
      (∀ p ∈ cont.params, p.1 = byteTy) ∧ (∀ arg ∈ cont.arguments, ArgOk regs arg) ∧
      cont.arguments.map Sigma.fst = cont.params.map Sigma.fst ∧ first ≤ cont.nextReg ∧
      cont.params.map (·.2.id) = List.range' first (cont.nextReg - first) := by
  have bytes : Bytes env := fun p read found => (ok p read.1 read.2 found).1
  let carried := carryBindings (classes all) env (some ⟨x.id⟩)
  let slots := carried.map fun (r, v) => (r, v.1)
  let extra := allocFreshParams (slots.map Prod.snd) (first + 1)
  have types : extra.1.map Sigma.fst = slots.map Prod.snd := allocFreshParams_types _ _
  have byte : ∀ p ∈ extra.1, p.1 = byteTy := by
    intro p m
    obtain ⟨_, inSlots, same⟩ := List.mem_map.mp (types ▸ List.mem_map_of_mem (f := Sigma.fst) m)
    obtain ⟨⟨root, read⟩, inCarried, rfl⟩ := List.mem_map.mp inSlots
    exact same ▸ bytes root read (carryBindings_lookup inCarried)
  obtain ⟨ids, last⟩ := allocFresh_ids (slots.map Prod.snd) (first + 1)
  refine ⟨?_, (continuation_env bytes covers within _ _).2, ?_, ?_, ?_, ?_, ?_⟩
  · exact ((envFromSlots_ok byte).mono fun _ m => .tail _ m).set _ (read := .value ⟨first⟩) (.head _)
  · intro p m
    rcases List.mem_cons.mp m with rfl | m
    · rfl
    · exact byte p m
  · intro arg m
    rcases List.mem_cons.mp m with rfl | m
    · exact ⟨_, rfl, bound⟩
    · obtain ⟨⟨root, ty, read⟩, inCarried, rfl⟩ := List.mem_map.mp m
      obtain ⟨rfl, here⟩ := ok root ty read (carryBindings_lookup inCarried)
      exact ⟨read, rfl, here⟩
  · change byteTy :: (carried.map Prod.snd).map Sigma.fst = byteTy :: extra.1.map Sigma.fst
    rw [types]
    simp only [slots, List.map_map, Function.comp_def]
  · change first ≤ extra.2
    rw [last]; omega
  · change first :: extra.1.map (·.2.id) = List.range' first (extra.2 - first)
    rw [ids, last, show first + 1 + (slots.map Prod.snd).length - first =
      (slots.map Prod.snd).length + 1 by omega, List.range'_succ]

private theorem range'_glue {a b c : Nat} (ab : a ≤ b) (bc : b ≤ c) :
    List.range' a (b - a) ++ List.range' b (c - b) = List.range' a (c - a) := by
  have split := List.range'_append_1 (s := a) (m := b - a) (n := c - b)
  rw [show a + (b - a) = b by omega, show b - a + (c - b) = c - a by omega] at split
  exact split

/-- A continuation's parameters number at most one register per local after its result's. -/
private theorem continuation_nextReg_le (rows : List Row) (env : Env slice) (x : Var)
    (wrapped : SSAValue EarlyTy byteTy) (first : Nat) :
    (continuationPlan (classes rows) env (place x) wrapped first).nextReg ≤ first + 1 + rows.length := by
  have next (types : List EarlyTy) (n : Nat) : (allocFreshParams types n).2 = n + types.length := by
    induction types generalizing n with
    | nil => rfl
    | cons _ rest ih => exact (ih (n + 1)).trans (by simp only [List.length_cons]; omega)
  change (allocFreshParams _ (first + 1)).2 ≤ _
  rw [next, List.length_map, List.length_map]
  refine Nat.add_le_add_left (Nat.le_trans (List.length_filterMap_le ..) ?_) _
  simp [classes]

/-- **Every segment lowered from scoped rows with valid literals is `SegOk`**, and defines at most
`all.length + 3` registers per row: an addition's two results, and its continuation's parameters, the
result and the other locals. -/
theorem lowerInsts_segOk {all rows : List Row} {bound : List Var} {scope : List PlaceId}
    {ret : Slice0.Atom} (wellScoped : Scoped bound (rows.map (·.stmt)) ret)
    (known : ∀ x ∈ bound, (⟨x.id⟩ : PlaceId) ∈ scope)
    (within : ∀ p ∈ scope, p ∈ names all) (sub : ∀ row ∈ rows, row ∈ all)
    (valid : ∀ row ∈ rows, ExprValid slice row.stmt.e) (retValid : AtomValid slice ret)
    (graph : EarlyMemGraph slice) (plans : List (BlockPlan slice)) (fn : FnId) (source : BlockId)
    {env : Env slice} {regs : Regs} (ok : EnvOk regs env) (covers : Covers scope env)
    (index nr nb : Nat) :
    ∃ seg, lowerInsts (classes all) graph plans fn source index env (memBody rows)
        (.ret (some ⟨byteTy, memRead ret⟩)) nr nb = .ok seg ∧
      SegOk regs nr nb (rows.map (·.origin)) seg ∧
      seg.nextReg ≤ nr + rows.length * (all.length + 3) := by
  induction rows generalizing bound scope env regs index nr nb with
  | nil =>
    obtain ⟨read, done, here⟩ := lowerRead_ok ok covers (reads_of_bound known wellScoped) retValid
      (.returnVal fn source) nr
    refine ⟨⟨[], .ret (some ⟨byteTy, read⟩), [], [], nr, nb⟩, ?_, ⟨⟨regs, .nil, .ret here⟩, nofun,
      Nat.le_refl _, by simp [bodyIds], Nat.le_refl _, by simp, by simp [bodyOrigins, Terminator.origins]⟩, Nat.le_add_right _ _⟩
    change lowerTerm graph plans fn source env _ nr nb = _
    simp only [lowerTerm, done, bind, Except.bind, pure, Except.pure]
  | cons row rest ih =>
    obtain ⟨o, ⟨x, e⟩, d⟩ := row
    obtain ⟨-, reads, tail⟩ := wellScoped
    have here : (⟨x.id⟩ : PlaceId) ∈ names all :=
      List.mem_map_of_mem (f := fun row : Row => (⟨row.stmt.x.id⟩ : PlaceId)) (sub _ (.head _))
    have next := @ih _ (⟨x.id⟩ :: scope) tail
      (fun y m => (List.mem_cons.mp m).elim (fun same => same ▸ .head _) fun m => .tail _ (known y m))
      (fun p m => (List.mem_cons.mp m).elim (fun same => same ▸ here) (within p))
      (fun row m => sub row (.tail _ m)) (fun row m => valid row (.tail _ m))
    have read (a : Slice0.Atom) (h : Reads scope a) (v : AtomValid slice a) (site : CFGSite) :=
      lowerRead_ok ok covers h v site nr
    have validHere : ExprValid slice e := valid _ (.head _)
    have step : (⟨o, ⟨x, e⟩, d⟩ :: rest : List Row).length * (all.length + 3) =
        rest.length * (all.length + 3) + (all.length + 3) := Nat.succ_mul ..
    cases e with
    | atom a =>
      obtain ⟨value, done, good⟩ := read a (reads_of_bound known reads) validHere _
      obtain ⟨seg, lowered, seg', few⟩ := next (ok.set ⟨x.id⟩ good)
        (Covers.set (fun p m _ => covers p m) _) (index + 2) nr nb
      refine ⟨_, lowerInsts_atom here done lowered, ⟨seg'.code, seg'.blocks, seg'.regsUp, seg'.defs,
        seg'.blocksUp, seg'.ids, ?_⟩, show seg.nextReg ≤ _ by omega⟩
      intro o' m
      have rest' := seg'.origins o'
      simp only [List.mem_append, List.mem_cons, List.map_cons] at m rest' ⊢
      grind
    | add l r =>
      obtain ⟨left, doneL, goodL⟩ := read l (reads_of_bound known reads.1) validHere.1 _
      obtain ⟨right, doneR, goodR⟩ := read r (reads_of_bound known reads.2) validHere.2 _
      cases d with
      | discharged =>
        obtain ⟨seg, lowered, seg', few⟩ := next (regs := regs ++ [(nr, byteTy)])
          ((ok.mono fun _ m => List.mem_append_left _ m).set ⟨x.id⟩ (read := .value ⟨nr⟩)
            (List.mem_append_right _ (.head _)))
          (Covers.set (fun p m _ => covers p m) _) (index + 2) (nr + 1) nb
        obtain ⟨out, body, ending⟩ := seg'.code
        have up := seg'.regsUp
        refine ⟨_, lowerInsts_discharged here doneL doneR lowered,
          ⟨⟨out, .add goodL goodR body, ending⟩, seg'.blocks, Nat.le_of_succ_le up, ?_,
            seg'.blocksUp, seg'.ids, ?_⟩, show seg.nextReg ≤ _ by omega⟩
        · change nr :: (bodyIds seg.body ++ seg.extraBlocks.flatMap blockIds) = _
          rw [seg'.defs, show seg.nextReg - nr = seg.nextReg - (nr + 1) + 1 by omega,
            List.range'_succ]
        · intro o' m
          have rest' := seg'.origins o'
          simp only [bodyOrigins, List.filterMap_cons, List.mem_append, List.mem_cons,
            List.map_cons] at m rest' ⊢
          grind
      | residual =>
        obtain ⟨contEnv, contCovers, contByte, argsOk, argTypes, contUp, contIds⟩ :=
          continuation_ok (x := x) (wrapped := nr) (first := nr + 2)
            (ok.mono (more := regs ++ [(nr, byteTy), (nr + 1, boolTy)]) fun _ m =>
              List.mem_append_left _ m) covers within (List.mem_append_right _ (.head _))
        have params := continuation_nextReg_le all env x ⟨nr⟩ (nr + 2)
        obtain ⟨seg, lowered, seg', few⟩ := next contEnv contCovers (index + 2)
          (continuationPlan (classes all) env (place x) ⟨nr⟩ (nr + 2)).nextReg (nb + 2)
        have up := seg'.regsUp
        have bup := seg'.blocksUp
        let cont := continuationPlan (classes all) env (place x) ⟨nr⟩ (nr + 2)
        let added : List Sig := (residualBlocks all env x o nr nb seg).map blockSig
        have old : ∀ s ∈ seg.extraBlocks.map blockSig, s ∈ added := fun _ m => .tail _ (.tail _ m)
        obtain ⟨out, body, ending⟩ := seg'.code
        refine ⟨_, lowerInsts_residual here doneL doneR lowered,
          ⟨⟨_, .overflow goodL goodR .nil, .branch (List.mem_append_right _ (.tail _ (.head _)))
            (.head _) (argTypes ▸ .tail _ (.head _)) argsOk⟩, ?_,
            show nr ≤ seg.nextReg by omega, ?_, show nb ≤ seg.nextBlock by omega, ?_, ?_⟩,
            show seg.nextReg ≤ _ by omega⟩
        · intro b m
          rcases List.mem_cons.mp m with rfl | m
          · exact ⟨nofun, _, .nil, .trap⟩
          rcases List.mem_cons.mp m with rfl | m
          · exact ⟨contByte, out, body, ending.mono old⟩
          · exact (seg'.blocks b m).mono old
        · change nr :: (nr + 1) :: ([] ++ ((cont.params.map (·.2.id) ++ bodyIds seg.body) ++
            seg.extraBlocks.flatMap blockIds)) = _
          rw [List.nil_append, List.append_assoc, seg'.defs, contIds, range'_glue contUp up,
            show seg.nextReg - nr = seg.nextReg - (nr + 2) + 1 + 1 by omega, List.range'_succ,
            List.range'_succ]
        · change nb :: (nb + 1) :: seg.extraBlocks.map (·.id.id) = _
          rw [seg'.ids, show seg.nextBlock - nb = seg.nextBlock - (nb + 2) + 1 + 1 by omega,
            List.range'_succ, List.range'_succ]
        · intro o' m
          have rest' := seg'.origins o'
          simp only [residualBlocks, List.flatMap_cons, blockOrigins, bodyOrigins, Terminator.origins,
            List.filterMap_cons, List.filterMap_nil, List.mem_append, List.mem_cons,
            List.not_mem_nil, List.map_cons, or_false, false_or] at m rest' ⊢
          grind

/-! ## Formation facts of one body -/

private theorem readOperand_ok {regs : Regs} {read : SSARead EarlyTy (EarlyLowering slice).literal byteTy}
    (ok : ReadOk regs read) (locals : LocalTypes EarlyTy) :
    OperandFact.check (sliceLanguage slice) locals (SSARead.formationOperand read) = true := by
  cases read with
  | literal => exact ok
  | value => rfl

theorem BodyOk.facts {regs out : Regs} {body : Body slice} (ok : BodyOk regs body out) (k : Nat) :
    (∀ pair ∈ body.zipIdx k,
      (∀ decls target sigs locals, ssaOpLocalOk (sliceLanguage slice) decls target sigs locals pair.1 = true) ∧
      ∀ use ∈ pair.1.regUses, use ∈ regs ∨ ∃ q ∈ body.zipIdx k, q.2 < pair.2 ∧ use ∈ q.1.defs) ∧
    ∀ use ∈ out, use ∈ regs ∨ ∃ q ∈ body.zipIdx k, use ∈ q.1.defs := by
  induction ok generalizing k with
  | nil => exact ⟨nofun, fun _ m => .inl m⟩
  | @add regs rest out o n left right hl hr _ ih =>
    obtain ⟨each, last⟩ := ih (k + 1)
    refine ⟨fun pair m => ?_, fun use m => ?_⟩
    · rcases List.mem_cons.mp m with rfl | m
      · refine ⟨fun decls target sigs locals => ?_, fun use m => .inl ?_⟩
        · have l := readOperand_ok hl locals
          have r := readOperand_ok hr locals
          simp only [ssaOpLocalOk, SSAInst.checks, SSAInst.formationFacts, InstructionFacts.check,
            SSADest.formationOperands, Args.formationOperands, List.nil_append, List.all_cons,
            List.all_nil]
          rw [l, r]
          rfl
        · obtain ⟨read, inReads, found⟩ := List.mem_filterMap.mp m
          rcases List.mem_cons.mp inReads with rfl | inReads
          · cases left with
            | literal => cases found
            | value => cases found; exact hl
          · obtain rfl := List.mem_singleton.mp inReads
            cases right with
            | literal => cases found
            | value => cases found; exact hr
      · obtain ⟨localOk, uses⟩ := each pair m
        refine ⟨localOk, fun use mem => ?_⟩
        have below : k < pair.2 := Nat.lt_of_lt_of_le (Nat.lt_succ_self k) (List.le_snd_of_mem_zipIdx m)
        rcases uses use mem with inRegs | ⟨q, inRest, before, defines⟩
        · rcases List.mem_append.mp inRegs with old | new
          · exact .inl old
          · exact .inr ⟨_, .head _, below, new⟩
        · exact .inr ⟨q, .tail _ inRest, before, defines⟩
    · rcases last use m with inRegs | ⟨q, inRest, defines⟩
      · rcases List.mem_append.mp inRegs with old | new
        · exact .inl old
        · exact .inr ⟨_, .head _, new⟩
      · exact .inr ⟨q, .tail _ inRest, defines⟩
  | @overflow regs rest out o n m' left right hl hr _ ih =>
    obtain ⟨each, last⟩ := ih (k + 1)
    refine ⟨fun pair m => ?_, fun use m => ?_⟩
    · rcases List.mem_cons.mp m with rfl | m
      · refine ⟨fun decls target sigs locals => ?_, fun use m => .inl ?_⟩
        · have l := readOperand_ok hl locals
          have r := readOperand_ok hr locals
          simp only [ssaOpLocalOk, SSAInst.checks, SSAInst.formationFacts, InstructionFacts.check,
            SSADest.formationOperands, List.append_nil, List.all_cons, List.all_nil]
          have both := Bool.and_eq_true_iff.mpr ⟨l, Bool.and_eq_true_iff.mpr ⟨r, rfl⟩⟩
          exact Bool.and_eq_true_iff.mpr ⟨Bool.and_eq_true_iff.mpr
            ⟨rfl, Bool.and_eq_true_iff.mpr ⟨both, rfl⟩⟩, rfl⟩
        · obtain ⟨read, inReads, found⟩ := List.mem_filterMap.mp m
          rcases List.mem_cons.mp inReads with rfl | inReads
          · cases left with
            | literal => cases found
            | value => cases found; exact hl
          · obtain rfl := List.mem_singleton.mp inReads
            cases right with
            | literal => cases found
            | value => cases found; exact hr
      · obtain ⟨localOk, uses⟩ := each pair m
        refine ⟨localOk, fun use mem => ?_⟩
        have below : k < pair.2 := Nat.lt_of_lt_of_le (Nat.lt_succ_self k) (List.le_snd_of_mem_zipIdx m)
        rcases uses use mem with inRegs | ⟨q, inRest, before, defines⟩
        · rcases List.mem_append.mp inRegs with old | new
          · exact .inl old
          · exact .inr ⟨_, .head _, below, new⟩
        · exact .inr ⟨q, .tail _ inRest, before, defines⟩
    · rcases last use m with inRegs | ⟨q, inRest, defines⟩
      · rcases List.mem_append.mp inRegs with old | new
        · exact .inl old
        · exact .inr ⟨_, .head _, new⟩
      · exact .inr ⟨q, .tail _ inRest, defines⟩

theorem BodyOk.defTypes {regs out : Regs} {body : Body slice} (ok : BodyOk regs body out) :
    ∀ op ∈ body, ∀ use ∈ op.defs, use.2 = byteTy ∨ use.2 = boolTy := by
  induction ok with
  | nil => exact nofun
  | add _ _ _ ih =>
    intro op m use defines
    rcases List.mem_cons.mp m with rfl | m
    · rw [List.mem_singleton.mp defines]; exact .inl rfl
    · exact ih op m use defines
  | overflow _ _ _ ih =>
    intro op m use defines
    rcases List.mem_cons.mp m with rfl | m
    · rcases List.mem_cons.mp defines with rfl | defines
      · exact .inl rfl
      · rw [List.mem_singleton.mp defines]; exact .inr rfl
    · exact ih op m use defines

/-! ## Formation of the function -/

/-- A function's blocks: each is `BlockOk` against the function's own blocks, block and register
identities are distinct, and the entry takes no parameters. -/
structure FunctionOk (entry : BlockId) (blocks : List (EarlySSABlock slice)) : Prop where
  each : ∀ b ∈ blocks, BlockOk (blocks.map blockSig) b
  ids : (blocks.map Block.id).Nodup
  defs : (blocks.flatMap blockIds).Nodup
  entry : ∃ b ∈ blocks, b.id = entry ∧ b.params = []

private def entries (b : EarlySSABlock slice) : AList Nat (EarlyTy × DefSite) :=
  (b.params.map fun p => (p.2.id, (p.1, ⟨b.id, .param⟩))) ++
    (b.body.zipIdx.flatMap fun (op, idx) => op.defs.map fun (id, ty) => (id, (ty, ⟨b.id, .inst idx⟩)))

private theorem entries_keys (b : EarlySSABlock slice) : List.map Prod.fst (entries b) = blockIds b := by
  unfold entries blockIds bodyIds
  rw [List.map_append, List.map_map, List.map_flatMap]
  congr 1
  have body : b.body.zipIdx.map Prod.fst = b.body := by simp
  have same := congrArg (fun ops => ops.flatMap (fun op => (opDefs op).map (·.2.id))) body
  simp only [List.flatMap_map] at same
  rw [← same]
  congr 1
  funext ⟨op, idx⟩
  simp only [SSAOp.defs, List.map_map]
  rfl

private theorem defTable_eq (entry : BlockId) (blocks : List (EarlySSABlock slice)) :
    registerFunctionDefTable (normalizeSSAGraph ⟨entry, blocks.toArray⟩) = blocks.flatMap entries := by
  simp only [registerFunctionDefTable, normalizeSSAGraph, List.flatMap_map]
  rfl

/-- What formation reads of an ending. -/
theorem EndingOk.facts {sigs : List Sig} {regs : Regs} {term : EarlySSATerm slice}
    (ok : EndingOk sigs regs term) :
    (∀ edge ∈ (RegTerminator.ofSSA term).successors,
      (edge.target, edge.arguments.map Sigma.fst) ∈ sigs) ∧
    (match RegTerminator.ofSSA term with
      | .ret operand => operand.map Sigma.fst = some byteTy
      | .invalid => False
      | _ => True) ∧
    (∀ r ∈ (RegTerminator.ofSSA term).reads, ssaReadLiteralOk (sliceLanguage slice)
      (lang := EarlyLowering slice) r = true) ∧
    ∀ use ∈ (RegTerminator.ofSSA term).regUses, use ∈ regs := by
  have literal {arg : TypedRead slice} (ok : ArgOk regs arg) : ssaReadLiteralOk (sliceLanguage slice)
      (lang := EarlyLowering slice) arg = true := by
    obtain ⟨read, rfl, here⟩ := ok
    exact readOperand_ok here []
  cases ok with
  | @ret read h =>
    refine ⟨nofun, rfl, fun r m => ?_, fun use m => ?_⟩
    · obtain rfl := List.mem_singleton.mp m
      exact literal ⟨read, rfl, h⟩
    · obtain ⟨arg, mem, found⟩ := List.mem_filterMap.mp m
      obtain rfl := List.mem_singleton.mp mem
      cases read with
      | literal => cases found
      | value => cases found; exact h
  | trap => exact ⟨nofun, trivial, nofun, nofun⟩
  | jump h =>
    refine ⟨fun edge m => ?_, trivial, nofun, nofun⟩
    obtain rfl := List.mem_singleton.mp m
    exact h
  | @branch flag trapId cont args f t c a =>
    refine ⟨fun edge m => ?_, trivial, fun r m => ?_, fun use m => ?_⟩
    · rcases List.mem_cons.mp m with rfl | m
      · exact t
      · obtain rfl := List.mem_singleton.mp m
        exact c
    · rcases List.mem_cons.mp m with rfl | m
      · rfl
      · exact literal (a r m)
    · obtain ⟨arg, mem, found⟩ := List.mem_filterMap.mp m
      rcases List.mem_cons.mp mem with rfl | mem
      · cases found; exact f
      · obtain ⟨read, rfl, here⟩ := a arg mem
        cases read with
        | literal => cases found
        | value => cases found; exact here

theorem FunctionOk.formed {profile : Profile} {entry : BlockId} {blocks : List (EarlySSABlock slice)}
    (ok : FunctionOk entry blocks) {fn : FnId}
    {prog : NormalizedRegProgram (EarlyLowering slice) profile}
    (signature : AList.lookup prog.signatures fn = some ⟨[], some byteTy⟩) :
    FunctionRegisterFormed (sliceLanguage slice) prog fn []
      (normalizeSSAGraph ⟨entry, blocks.toArray⟩) := by
  have table := defTable_eq entry blocks
  have keys : (List.map Prod.fst (registerFunctionDefTable
      (normalizeSSAGraph (lang := EarlyLowering slice) ⟨entry, blocks.toArray⟩))).Nodup := by
    rw [table, List.map_flatMap]
    simp only [entries_keys]
    exact ok.defs
  have nodes : (normalizeSSAGraph (lang := EarlyLowering slice) ⟨entry, blocks.toArray⟩).blocks.map Block.id =
      blocks.map Block.id := by
    simp only [normalizeSSAGraph, List.map_map]; rfl
  refine ⟨.nil, nofun, nodes ▸ ok.ids, ⟨⟨[], some byteTy⟩, signature, ?_, keys, ?_, ?_⟩⟩
  · obtain ⟨b, member, same, none⟩ := ok.entry
    refine ⟨_, List.mem_map_of_mem member, same, ?_⟩
    change b.params.map Sigma.fst = []
    rw [none]; rfl
  · intro d member
    obtain ⟨b, inBlocks, inEntries⟩ := List.mem_flatMap.mp ((congrArg (d ∈ ·) table).mp member)
    obtain ⟨params, out, body, -⟩ := ok.each b inBlocks
    have scalar : d.2.1 = byteTy ∨ d.2.1 = boolTy := by
      rcases List.mem_append.mp inEntries with inParams | inBody
      · obtain ⟨p, m, rfl⟩ := List.mem_map.mp inParams
        exact .inl (params p m)
      · obtain ⟨⟨op, idx⟩, m, inDefs⟩ := List.mem_flatMap.mp inBody
        obtain ⟨use, defines, rfl⟩ := List.mem_map.mp inDefs
        exact body.defTypes op (List.fst_mem_of_mem_zipIdx m) use defines
    rcases scalar with same | same <;> rw [same] <;> rfl
  · intro blk member
    obtain ⟨b, inBlocks, rfl⟩ := List.mem_map.mp member
    obtain ⟨params, out, body, ending⟩ := ok.each b inBlocks
    obtain ⟨each, atEnd⟩ := body.facts 0
    obtain ⟨edges, result, literals, termUses⟩ := ending.facts
    have look {key : Nat} {value : EarlyTy × DefSite} (m : (key, value) ∈ entries b) :
        AList.lookup (registerFunctionDefTable
          (normalizeSSAGraph (lang := EarlyLowering slice) ⟨entry, blocks.toArray⟩)) key = some value :=
      AList.lookup_of_mem keys ((congrArg ((key, value) ∈ ·) table).mpr
        (List.mem_flatMap.mpr ⟨b, inBlocks, m⟩))
    have param {use : Nat × EarlyTy} (m : use ∈ paramRegs b.params) :
        (use.1, (use.2, (⟨b.id, .param⟩ : DefSite))) ∈ entries b := by
      obtain ⟨p, inParams, rfl⟩ := List.mem_map.mp m
      exact List.mem_append_left _ (List.mem_map_of_mem (f := fun p : Sigma (SSAValue EarlyTy) =>
        (p.2.id, (p.1, (⟨b.id, .param⟩ : DefSite)))) inParams)
    have inst {use : Nat × EarlyTy} {q : SSAOp (EarlyLowering slice) × Nat} (m : q ∈ b.body.zipIdx)
        (d : use ∈ q.1.defs) : (use.1, (use.2, (⟨b.id, .inst q.2⟩ : DefSite))) ∈ entries b :=
      List.mem_append_right _ (List.mem_flatMap.mpr ⟨q, m, List.mem_map_of_mem
        (f := fun use : Nat × EarlyTy => (use.1, (use.2, (⟨b.id, .inst q.2⟩ : DefSite)))) d⟩)
    refine ⟨?_, ?_, literals, ?_, ?_⟩
    · intro edge m
      obtain ⟨target, inTargets, same⟩ := List.mem_map.mp (edges edge m)
      refine ⟨_, List.mem_map_of_mem inTargets, congrArg Prod.fst same, (congrArg Prod.snd same).symm⟩
    · revert result
      generalize b.ending = term
      cases term <;> exact id
    · intro use m
      rcases atEnd use (termUses use m) with inParams | ⟨q, inBody, defines⟩
      · exact ⟨_, look (param inParams), by simp [DefSite.DominatesUse, DefPoint.strictlyBefore]⟩
      · exact ⟨_, look (inst inBody defines), by simp [DefSite.DominatesUse, DefPoint.strictlyBefore]⟩
    · intro pair m
      obtain ⟨localOk, uses⟩ := each pair m
      refine ⟨localOk _ _ _ _, fun use mem => ?_⟩
      rcases uses use mem with inParams | ⟨q, inBody, before, defines⟩
      · exact ⟨_, look (param inParams), by simp [DefSite.DominatesUse, DefPoint.strictlyBefore]⟩
      · exact ⟨_, look (inst inBody defines), by
          simp [DefSite.DominatesUse, DefPoint.strictlyBefore, before]⟩

/-! ## Formation of the program -/

/-- The blocks of the register function, from its one segment. -/
def ssaBlocks (seg : LoweredSegment slice) (last : Origin) : List (EarlySSABlock slice) :=
  ⟨⟨seg.nextBlock⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩ ::
    ⟨⟨0⟩, [], seg.body, seg.ending, last :: seg.boundaryOrigins⟩ :: seg.extraBlocks

theorem functionOk_of_seg {origins : List Origin} {seg : LoweredSegment slice} (last : Origin)
    (ok : SegOk [] 0 1 origins seg) : FunctionOk ⟨seg.nextBlock⟩ (ssaBlocks seg last) := by
  obtain ⟨out, body, ending⟩ := ok.code
  have old : ∀ s ∈ seg.extraBlocks.map blockSig, s ∈ (ssaBlocks seg last).map blockSig :=
    fun _ m => .tail _ (.tail _ m)
  refine ⟨fun b m => ?_, ?_, ?_, ⟨_, .head _, rfl, rfl⟩⟩
  · rcases List.mem_cons.mp m with rfl | m
    · exact ⟨nofun, _, .nil, .jump (.tail _ (.head _))⟩
    rcases List.mem_cons.mp m with rfl | m
    · exact ⟨nofun, out, body, ending.mono old⟩
    · exact (ok.blocks b m).mono old
  · have keys : ((ssaBlocks seg last).map fun b => b.id.id).Nodup := by
      change (seg.nextBlock :: 0 :: seg.extraBlocks.map (·.id.id)).Nodup
      rw [ok.ids]
      have up := ok.blocksUp
      refine List.nodup_cons.mpr ⟨?_, List.nodup_cons.mpr ⟨?_, List.nodup_range'⟩⟩
      · simp only [List.mem_cons, List.mem_range'_1]; omega
      · simp only [List.mem_range'_1]; omega
    exact List.pairwise_map.mpr ((List.pairwise_map.mp keys).imp fun ne same =>
      ne (congrArg BlockId.id same))
  · change (bodyIds seg.body ++ seg.extraBlocks.flatMap blockIds).Nodup
    rw [ok.defs]
    exact List.nodup_range'

theorem registerFormation_memoryOf {profile : Profile} (project : SourcePathSpan.Project) {rows : List Row}
    {ret : Slice0.Atom} (last : Origin) {origins : List Origin} {seg : LoweredSegment slice}
    (memoryWF : (memoryOf (slice := slice) (profile := profile) project rows ret last).HandoffWF
      (language := sliceLanguage slice))
    (ok : SegOk [] 0 1 origins seg) :
    SSA.RegisterFormation (language := sliceLanguage slice)
      (candidate (memoryOf (profile := profile) project rows ret last) (ssaFunctions seg last)) := by
  have one {α : Type} (a : α) : [a].Nodup := List.nodup_cons.mpr ⟨nofun, .nil⟩
  refine ⟨one _, one _, one _, .nil, .nil, rfl, memoryWF.tablesFormed, ?_, ?_, nofun, ?_⟩
  · intro f m l declared
    rw [List.mem_singleton.mp m] at declared
    cases declared
  · intro l m
    rw [List.mem_singleton.mp m]
    exact ⟨.nil, _, _, rfl, nofun⟩
  · intro f m
    rw [List.mem_singleton.mp m]
    exact (functionOk_of_seg last ok).formed rfl

private theorem mem_rowOrigins {project : SourcePathSpan.Project} {profile : Profile} {rows : List Row}
    {ret : Slice0.Atom} {last o : Origin} (h : o ∈ last :: rows.map (·.origin)) :
    o ∈ (memoryOf (slice := slice) (profile := profile) project rows ret last).origins := by
  refine List.mem_flatMap.mpr ⟨_, .head _, List.mem_flatMap.mpr ⟨memBlock rows ret last, .head _,
    List.mem_append_left _ ?_⟩⟩
  rcases List.mem_cons.mp h with rfl | h
  · exact List.mem_append_right _ (.head _)
  · obtain ⟨row, m, rfl⟩ := List.mem_map.mp h
    exact List.mem_append_left _ (List.mem_map.mpr ⟨⟨row.origin, .beginLifetime ⟨row.stmt.x.id⟩⟩,
      List.mem_flatMap.mpr ⟨row, m, .head _⟩, rfl⟩)

private theorem one_nodup {α : Type} (a : α) : [a].Nodup := List.nodup_cons.mpr ⟨nofun, .nil⟩

private theorem graphDefs_ids (entry : BlockId) (blocks : List (EarlySSABlock slice)) :
    (graphDefs (⟨entry, blocks.toArray⟩ : EarlySSAGraph slice)).map (·.2.id) =
      blocks.flatMap blockIds := by
  simp only [graphDefs, List.map_flatMap, blockDefs, List.map_append]
  rfl

private theorem EndingOk.edges {sigs : List Sig} {regs : Regs} {term : EarlySSATerm slice}
    (ok : EndingOk sigs regs term) :
    ∀ edge ∈ Terminator.successors term, (edge.target, edge.arguments.map Sigma.fst) ∈ sigs := by
  cases ok with
  | ret | trap => exact nofun
  | jump h =>
    intro edge m
    obtain rfl := List.mem_singleton.mp m
    exact h
  | branch f t c a =>
    intro edge m
    rcases List.mem_cons.mp m with rfl | m
    · exact t
    · obtain rfl := List.mem_singleton.mp m
      exact c

section Generic

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}

open Concrete.SSA.ZSTErasure

private theorem metaGraphAt_blocks (base : Nat) (entry : BlockId) (blocks : List (SSABlock lang)) :
    (metaGraphAt (language := language) base ⟨entry, blocks.toArray⟩).blocks.toList =
      blocks.map (metaBlockAt base) := by
  simp only [metaGraphAt, Array.toList_map]

private theorem metaGraphAt_wf (base : Nat) {entry : BlockId} {blocks : List (SSABlock lang)}
    (ids : (blocks.map Block.id).Nodup) (entered : ∃ b ∈ blocks, b.id = entry)
    (edges : ∀ b ∈ blocks, ∀ edge ∈ Terminator.successors b.ending, ∃ next ∈ blocks,
      next.id = edge.target ∧ next.params.map Sigma.fst = edge.arguments.map Sigma.fst) :
    (metaGraphAt (language := language) base ⟨entry, blocks.toArray⟩).WF
      Terminator.successors Sigma.fst Sigma.fst := by
  have list := metaGraphAt_blocks (language := language) base entry blocks
  refine ⟨?_, ?_, fun block m edge inEdges => ?_⟩
  · rw [list, List.map_map]
    exact ids
  · obtain ⟨b, member, same⟩ := entered
    exact ⟨_, list ▸ List.mem_map_of_mem member, same⟩
  · obtain ⟨b, inList, rfl⟩ := List.mem_map.mp (list ▸ m)
    simp only [metaBlockAt, lowerSSATerm_successors, List.mem_map] at inEdges
    obtain ⟨e, inTerm, rfl⟩ := inEdges
    obtain ⟨next, inNext, same, types⟩ := edges b inList e inTerm
    refine ⟨_, list ▸ List.mem_map_of_mem inNext, same, ?_⟩
    simpa [metaBlockAt, Interfaces.lowerEdge, BIR.operand, List.map_map, Function.comp_def]
      using types.symm

private theorem metaGraphAt_signature {profile : Profile} (memory : Interfaces.Memory lang profile)
    {fn : FnId} (base : Nat) {entry : BlockId} {blocks : List (SSABlock lang)}
    {signature : FunctionSignature language.operands.Ty}
    (declared : AList.lookup memory.signatures fn = some signature)
    (entered : ∃ b ∈ blocks, b.id = entry ∧ b.params.map Sigma.fst = signature.parameters)
    (results : ∀ b ∈ blocks, match b.ending with
      | .ret operand => operand.map Sigma.fst = signature.result
      | .invalid => False
      | _ => True) :
    memory.SignatureMatches fn (metaGraphAt (language := language) base ⟨entry, blocks.toArray⟩) := by
  have list := metaGraphAt_blocks (language := language) base entry blocks
  refine ⟨signature, declared, ?_, fun block m => ?_⟩
  · obtain ⟨b, member, same, types⟩ := entered
    refine ⟨_, list ▸ List.mem_map_of_mem member, same, ?_⟩
    simpa [metaBlockAt, List.map_map, Function.comp_def] using types
  · obtain ⟨b, inList, rfl⟩ := List.mem_map.mp (list ▸ m)
    refine ⟨?_, fun op none => by simp [metaBlockAt] at none⟩
    have result := results b inList
    simp only [metaBlockAt]
    revert result
    generalize b.ending = term
    cases term <;> simp [lowerSSATerm, Option.map_map, Function.comp_def, BIR.operand]

end Generic

private theorem mem_bodyOrigins {body : Body slice} {o : Origin} {inst}
    (m : RegOp.located o inst ∈ body) : o ∈ bodyOrigins body :=
  List.mem_filterMap.mpr ⟨_, m, rfl⟩

/-- Every origin of the register function is one of the Memory body's. -/
theorem ssaBlocks_origins {origins : List Origin} {last : Origin} {seg : LoweredSegment slice}
    (ok : SegOk [] 0 1 origins seg) {b : EarlySSABlock slice} (m : b ∈ ssaBlocks seg last)
    {o : Origin} (h : o ∈ blockOrigins b) : o ∈ last :: origins := by
  have all := ok.origins o
  rcases List.mem_cons.mp m with rfl | m
  · cases h
  rcases List.mem_cons.mp m with rfl | m
  · simp only [blockOrigins, List.mem_append, List.mem_cons] at h all ⊢
    grind
  · exact .tail _ (all (List.mem_append_right _ (List.mem_flatMap.mpr ⟨b, m, h⟩)))

open Concrete.SSA.ZSTErasure in
theorem viewWF_memoryOf {profile : Profile} (project : SourcePathSpan.Project) {rows : List Row}
    {ret : Slice0.Atom} (last : Origin) {seg : LoweredSegment slice}
    (memoryWF : (memoryOf (slice := slice) (profile := profile) project rows ret last).HandoffWF
      (language := sliceLanguage slice))
    (ok : SegOk [] 0 1 (rows.map (·.origin)) seg) :
    ((candidate (memoryOf (profile := profile) project rows ret last) (ssaFunctions seg last)).regView
      (language := sliceLanguage slice)).metaView.ViewWF (language := sliceLanguage slice) := by
  have fn := functionOk_of_seg last ok
  let ssa := candidate (memoryOf (slice := slice) (profile := profile) project rows ret last)
    (ssaFunctions seg last)
  let graph : EarlySSAGraph slice := ⟨⟨seg.nextBlock⟩, (ssaBlocks seg last).toArray⟩
  let base := graphBase (language := sliceLanguage slice) [] graph
  let registers := registerDecls (language := sliceLanguage slice) base graph
  have functions {f locals g} (m : (f, locals, g) ∈ (ssa.regView (language := sliceLanguage slice)).metaView.functions) :
      f = earlyEntry ∧ locals = registers ∧
        g = metaGraphAt (language := sliceLanguage slice) base graph := by
    obtain ⟨l, G, member, rfl, rfl⟩ := (mem_metaView_functions ssa _ _ _).mp m
    cases List.mem_singleton.mp member
    exact ⟨rfl, rfl, rfl⟩
  have storage {f classes} (m : (f, classes) ∈ (ssa.regView (language := sliceLanguage slice)).metaView.storage) :
      f = earlyEntry ∧ classes = List.map (fun r => (r.1, StorageClass.virtual)) registers := by
    obtain ⟨l, G, member, rfl⟩ := (mem_metaView_storage ssa _ _).mp m
    cases List.mem_singleton.mp member
    exact ⟨rfl, rfl⟩
  have list := metaGraphAt_blocks (language := sliceLanguage slice) base ⟨seg.nextBlock⟩
    (ssaBlocks seg last)
  have keys : (List.map Prod.fst registers).Nodup :=
    locals_registerDecls_keys_nodup (language := sliceLanguage slice) [] graph .nil
      ((graphDefs_ids _ _).symm ▸ fn.defs)
  refine ⟨⟨one_nodup _, one_nodup _, one_nodup _, one_nodup _, ?_, ?_, ?_⟩, .head _, ?_, ?_,
    memoryWF.declarationsWF, ?_, ?_, memoryWF.tablesFormed, ?_⟩
  · intro f classes m
    obtain ⟨-, rfl⟩ := storage m
    rw [List.map_map]
    exact keys
  · intro f layouts m
    cases List.mem_singleton.mp m
    exact .nil
  · intro f locals g m
    obtain ⟨rfl, rfl, rfl⟩ := functions m
    refine ⟨keys, ?_, ?_⟩
    · refine metaGraphAt_wf (language := sliceLanguage slice) base fn.ids
        ⟨_, .head _, rfl⟩ fun b inList edge inEdges => ?_
      obtain ⟨-, out, -, ending⟩ := fn.each b inList
      obtain ⟨next, inNext, same⟩ := List.mem_map.mp (ending.edges edge inEdges)
      exact ⟨next, inNext, congrArg Prod.fst same, congrArg Prod.snd same⟩
    · refine metaGraphAt_signature (language := sliceLanguage slice) _ base
        (signature := ⟨[], some byteTy⟩) rfl ⟨_, .head _, rfl, rfl⟩ fun b inList => ?_
      obtain ⟨-, out, -, ending⟩ := fn.each b inList
      generalize b.ending = term at ending ⊢
      cases ending <;> first | rfl | trivial
  · intro o m
    obtain ⟨⟨f, locals, g⟩, inFunctions, inGraph⟩ := List.mem_flatMap.mp m
    obtain ⟨rfl, rfl, rfl⟩ := functions inFunctions
    obtain ⟨block, inBlocks, inBlock⟩ := List.mem_flatMap.mp inGraph
    obtain ⟨b, inList, rfl⟩ := List.mem_map.mp (list ▸ inBlocks)
    refine memoryWF.origins_bind o (mem_rowOrigins (ssaBlocks_origins ok inList ?_))
    have same : (lowerSSATerm (language := sliceLanguage slice) base b.ending).origins = b.ending.origins := by
      cases b.ending <;> rfl
    simp only [metaBlockAt, List.map_nil, List.nil_append, List.mem_append, same] at inBlock
    simp only [blockOrigins, List.mem_append]
    exact inBlock.elim (fun h => .inl (.inr h)) .inr
  · intro table m slot inSlots
    cases List.mem_singleton.mp m
    cases inSlots
  · refine mutableLocalsWF_foldl _ ?_ _ ?_ _ ?_ _ ⟨.nil, nofun⟩
    · exact one_nodup _
    · rintro T ⟨fn, l, g, b, r⟩; rfl
    · rintro ⟨fn, l, g, b, r⟩ m
      exact ⟨_, List.mem_map_of_mem m⟩
  · refine ⟨fun f locals g m place ty declared => ?_, fun f slots place d m inSlots => ?_⟩
    · obtain ⟨rfl, rfl, rfl⟩ := functions m
      exact ⟨_, rfl, .inl (storageClasses_register (language := sliceLanguage slice) [] graph
        (List.mem_map_of_mem (f := Prod.fst) declared))⟩
    · cases List.mem_singleton.mp m
      cases inSlots
  · rintro ⟨f, locals, g⟩ m block inBlocks op inBody
    obtain ⟨rfl, rfl, rfl⟩ := functions m
    obtain ⟨b, -, rfl⟩ := List.mem_map.mp (list ▸ inBlocks)
    cases inBody

private theorem BodyOk.opBodyOk {profile : Profile} {regs out : Regs} {body : Body slice}
    (ok : BodyOk regs body out) (rv : RegView (EarlyLowering slice) profile) (base : Nat) :
    ∀ op ∈ body, rv.opBodyOk (language := sliceLanguage slice) (decodeRegOp base op) = true := by
  induction ok with
  | nil => exact nofun
  | add _ _ _ ih =>
    intro op m
    rcases List.mem_cons.mp m with rfl | m
    · rfl
    · exact ih op m
  | overflow _ _ _ ih =>
    intro op m
    rcases List.mem_cons.mp m with rfl | m
    · rfl
    · exact ih op m

/-- **The SSA candidate of a scoped slice-0 program is well formed.** -/
theorem ssaWF_memoryOf {profile : Profile} (project : SourcePathSpan.Project) {rows : List Row}
    {ret : Slice0.Atom} (last : Origin) {seg : LoweredSegment slice}
    (memoryWF : (memoryOf (slice := slice) (profile := profile) project rows ret last).HandoffWF
      (language := sliceLanguage slice))
    (ok : SegOk [] 0 1 (rows.map (·.origin)) seg) :
    SSA.WF (language := sliceLanguage slice)
      (candidate (memoryOf (profile := profile) project rows ret last) (ssaFunctions seg last)) := by
  refine ⟨registerFormation_memoryOf project last memoryWF ok,
    viewWF_memoryOf project last memoryWF ok, ?_, Concrete.SSA.ZSTErasure.regView_bodyKeysMatch _⟩
  intro f inBodies block inBlocks viewOp inOps
  simp only [SSA.regView, registerView, List.map_map, List.mem_map, Function.comp_def] at inBodies
  obtain ⟨a, member, rfl⟩ := inBodies
  cases List.mem_singleton.mp member
  obtain ⟨b, inList, rfl⟩ := List.mem_map.mp inBlocks
  obtain ⟨op, inBody, rfl⟩ := List.mem_map.mp inOps
  obtain ⟨-, out, body, -⟩ := (functionOk_of_seg last ok).each b inList
  refine ⟨body.opBodyOk _ _ op inBody, ?_⟩
  cases op with
  | located o inst =>
    exact memoryWF.origins_bind o (mem_rowOrigins (ssaBlocks_origins ok inList
      (List.mem_append_left _ (List.mem_append_left _ (mem_bodyOrigins inBody)))))
  | synthetic site inst => cases inst <;> trivial

/-! ## Literals are valid, from the Memory check -/

private theorem atom_valid {locals : LocalTypes EarlyTy} {a : Slice0.Atom}
    (checked : OperandFact.check (sliceLanguage slice) locals
      (MemoryRead.formationOperand (memRead (slice := slice) a)) = true) : AtomValid slice a := by
  cases a with
  | var => trivial
  | lit => exact checked

theorem rows_valid {profile : Profile} {project : SourcePathSpan.Project} {rows : List Row}
    {ret : Slice0.Atom} {last : Origin}
    (formed : (memoryOf (slice := slice) (profile := profile) project rows ret last).InstructionsFormed
      (sliceLanguage slice)) :
    (∀ row ∈ rows, ExprValid slice row.stmt.e) ∧ AtomValid slice ret := by
  obtain ⟨-, body, ending⟩ := formed _ (.head _) _ (.head _)
  refine ⟨fun row m => ?_, atom_valid (ending _ (.head _))⟩
  have here := body ⟨row.origin, row.memInst⟩ (List.mem_flatMap.mpr ⟨row, m, .tail _ (.head _)⟩)
  obtain ⟨o, ⟨x, e⟩, d⟩ := row
  have operands := List.all_eq_true.mp (Bool.and_eq_true_iff.mp here).1
  cases e with
  | atom a => exact atom_valid (operands _ (.head _))
  | add l r => exact ⟨atom_valid (operands _ (.tail _ (.head _))),
      atom_valid (operands _ (.tail _ (.tail _ (.head _))))⟩

/-- What the registered producer computes on a slice-0 program: one well-formed candidate, of one
segment, lowered from the rows as `Lowers` states. -/
theorem segment_of_memory {profile : Profile} {core : CoreInput (sliceLanguage slice)}
    {p : EarlyProgram} {ds : Discharges (sliceLanguage slice)}
    {mir : MIR (sliceLoweringLanguage slice) profile} {memory : EarlyMem slice profile}
    (decoded : core.decode = .ok (.zero p))
    (wellScoped : Scoped [] (p.bindings.map (·.statement)) p.ret)
    (coreRan : Core.LowerMIR.lowerWith core ds = .ok mir)
    (memoryRan : Validate.lowerMemory mir = .ok memory)
    (memoryWF : memory.HandoffWF (language := sliceLanguage slice)) :
    ∃ rows last seg, memory = memoryOf core.project rows p.ret last ∧
      Lowers rows p.ret rows Env.empty 0 1 seg ∧ SegOk [] 0 1 (rows.map (·.origin)) seg ∧
      seg.nextReg ≤ p.bindings.length * (p.bindings.length + 3) ∧
      lowerFunctions memory.storage memory.functions = .ok (ssaFunctions seg last) ∧
      (candidate memory (ssaFunctions seg last)).WF (language := sliceLanguage slice) := by
  obtain ⟨rows, last, same, rfl⟩ := lowerWith_zero decoded coreRan
  have scoped' : Scoped [] (rows.map (·.stmt)) p.ret := same ▸ wellScoped
  obtain rfl : memoryOf core.project rows p.ret last = memory :=
    Except.ok.inj ((lowerMemory_mirOf core.project last scoped').symm.trans memoryRan)
  obtain ⟨seg, lowered, trace, functions⟩ := lowerFunctions_memoryOf (profile := profile) core.project last
    scoped' (memoryWF.promotion.2.2.1 _ (.head _))
  obtain ⟨valid, retValid⟩ := rows_valid memoryWF.promotion.1
  obtain ⟨seg', lowered', ok, few⟩ := lowerInsts_segOk (all := rows) (rows := rows) (bound := [])
    (scope := []) (env := Env.empty) (regs := []) scoped' nofun nofun (fun _ m => m)
    valid retValid (memGraph rows p.ret last) [⟨⟨0⟩, [], [], Env.empty, []⟩] earlyEntry ⟨0⟩
    (fun _ _ _ found => nomatch found) nofun 0 0 1
  obtain rfl : seg' = seg := Except.ok.inj (lowered'.symm.trans lowered)
  have count : rows.length = p.bindings.length := by simpa using congrArg List.length same
  rw [Nat.zero_add, count] at few
  exact ⟨rows, last, seg', rfl, trace, ok, few, functions, ssaWF_memoryOf core.project last memoryWF ok⟩

/-- **The registered SSA producer refuses a slice-0 program only when its metered renaming check
fails**, on a candidate that is `SSA.WF`. -/
theorem buildSSA_refusal_renaming {profile : Profile} {core : CoreInput (sliceLanguage slice)}
    {p : EarlyProgram} {ds : Discharges (sliceLanguage slice)}
    {mir : MIR (sliceLoweringLanguage slice) profile} {memory : EarlyMem slice profile}
    {failure : StageFailure}
    (decoded : core.decode = .ok (.zero p))
    (wellScoped : Scoped [] (p.bindings.map (·.statement)) p.ret)
    (coreRan : Core.LowerMIR.lowerWith core ds = .ok mir)
    (memoryRan : Validate.lowerMemory mir = .ok memory)
    (memoryWF : memory.HandoffWF (language := sliceLanguage slice))
    (refused : buildSSAWithWork memory = .error failure) :
    ∃ functions, lowerFunctions memory.storage memory.functions = .ok functions ∧
      let ssa := candidate memory functions
      ssa.WF (language := sliceLanguage slice) ∧
      ∃ reason, SSARenamingCheck.checkProducerRenaming memory ssa rfl = .error reason ∧
        failure = reason.toStageFailure profile := by
  obtain ⟨rows, last, seg, rfl, -, -, -, functions, wf⟩ :=
    segment_of_memory decoded wellScoped coreRan memoryRan memoryWF
  refine ⟨_, functions, wf, ?_⟩
  have copies := (checkVirtualRootsCopy_iff _).mpr memoryWF.promotion.2.2.2.2
  unfold buildSSAWithWork at refused
  rw [ite_eq_left copies] at refused
  exact (buildSSAImage_refusal (Core.LowerMIR.lowerMemory_SSAResidualChecksSupported coreRan memoryRan)
    (lifetimes_memoryOf core.project rows p.ret last) functions refused).resolve_left
      fun bad => bad.1 wf

/-- A body's frame slots are the registers it defines. -/
private theorem BodyOk.slots {regs out : Regs} {body : Body slice} (ok : BodyOk regs body out) (n : Nat) :
    body.foldl (fun count op => count + op.slotCount) n = n + (bodyIds body).length := by
  induction ok generalizing n with
  | nil => rfl
  | add _ _ _ ih => exact (ih (n + 1)).trans (Nat.add_right_comm n 1 _)
  | overflow _ _ _ ih => exact (ih (n + 2)).trans (by simp only [bodyIds, List.flatMap_cons, List.length_append]; exact Nat.add_assoc n 2 _)

private theorem blocks_slots {sigs : List Sig} {blocks : List (EarlySSABlock slice)}
    (ok : ∀ b ∈ blocks, BlockOk sigs b) (n : Nat) :
    blocks.foldl (fun slots b => b.body.foldl (fun count op => count + op.slotCount)
      (slots + b.params.length)) n = n + (blocks.flatMap blockIds).length := by
  induction blocks generalizing n with
  | nil => rfl
  | cons b rest ih =>
    obtain ⟨-, out, body, -⟩ := ok b (.head _)
    rw [List.foldl_cons, body.slots, ih fun b m => ok b (.tail _ m)]
    simp only [List.flatMap_cons, List.length_append, blockIds, List.length_map]
    omega

/-- **The frame slots of a slice-0 program are the registers its segment numbers.** -/
theorem SegOk.frameSlots {profile : Profile} {origins : List Origin} {seg : LoweredSegment slice}
    {last : Origin} (ok : SegOk [] 0 1 origins seg) {ssa : EarlySSA slice profile}
    (functions : ssa.functions = ssaFunctions seg last) : ssa.frameSlots = seg.nextReg := by
  obtain ⟨out, body, -⟩ := ok.code
  have defs := congrArg List.length ok.defs
  rw [List.length_append, List.length_range', Nat.sub_zero] at defs
  have total := blocks_slots ok.blocks (seg.body.foldl (fun count op => count + op.slotCount) 0)
  change ssa.functions.foldl _ 0 = _
  rw [functions]
  change max 0 (Array.foldl _ 0 (List.toArray _)) = _
  rw [Nat.zero_max, List.foldl_toArray]
  exact total.trans (by rw [body.slots, Nat.zero_add, defs])

/-- An accepted slice-0 program's SSA is the one segment's, which numbers at most `n * (n + 3)`
registers for `n` bindings. -/
theorem buildSSA_segment {profile : Profile} {core : CoreInput (sliceLanguage slice)}
    {p : EarlyProgram} {ds : Discharges (sliceLanguage slice)}
    {mir : MIR (sliceLoweringLanguage slice) profile} {memory : EarlyMem slice profile}
    {ssa : EarlySSA slice profile × Nat}
    (decoded : core.decode = .ok (.zero p))
    (wellScoped : Scoped [] (p.bindings.map (·.statement)) p.ret)
    (coreRan : Core.LowerMIR.lowerWith core ds = .ok mir)
    (memoryRan : Validate.lowerMemory mir = .ok memory)
    (memoryWF : memory.HandoffWF (language := sliceLanguage slice))
    (built : buildSSAWithWork memory = .ok ssa) :
    ∃ rows last seg, Lowers rows p.ret rows Env.empty 0 1 seg ∧ SegOk [] 0 1 (rows.map (·.origin)) seg ∧
      ssa.1.functions = ssaFunctions seg last ∧ ssa.1.signatures = [(earlyEntry, ⟨[], some byteTy⟩)] ∧
      seg.nextReg ≤ p.bindings.length * (p.bindings.length + 3) := by
  obtain ⟨rows, last, seg, rfl, trace, ok, few, functions, -⟩ :=
    segment_of_memory decoded wellScoped coreRan memoryRan memoryWF
  refine ⟨rows, last, seg, trace, ok, ?_⟩
  unfold buildSSAWithWork at built
  split at built
  case isFalse => cases built
  unfold buildSSAImage at built
  rw [functions] at built
  simp only [bind, Except.bind, pure, Except.pure, Except.mapError] at built
  repeat' split at built
  all_goals first | cases built | skip
  all_goals exact ⟨rfl, rfl, few⟩

-- Equation lemmas realized here, for the modules that use them (ISS-0085).
#guard_msgs (drop info) in #print axioms Concrete.Memory.Slice0Shape.ssaBlocks.eq_1

end Concrete.Memory.Slice0Shape
