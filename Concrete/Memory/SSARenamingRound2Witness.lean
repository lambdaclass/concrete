import Concrete.Memory.SSARenamingReady

/-!
# Round-2 register-view witnesses (IR1 spike, unsealed)

The Round-2 positive instantiations and the linear-moves witnesses, over register views built by
`SpikeSSA.regView` (so they come after `SSARenamingRegView` in the import order).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface


/-! ## 6. Concrete Round-2 Positive Instantiations and Linear-Moves Witnesses (Items 1, 2, 8)

1. `concrete_op_with_loads_immutable_linear_dest`: non-vacuously instantiates
   `op_with_loads_simulates` on an **immutable linear destination** (`isCopy = false`,
   `mutableLocals = []`, `x ∉ q.initialized` — Item 1) with **4 mixed operands**
   `[virtual .copy, materialized .copy, literal, materialized .move]` preceded by 2 synthetic
   `.load` stutters executed via `ExecSyntheticLoads` (Item 2b).
2. `concrete_zero_linear_move_step`: non-vacuously instantiates `bind_virtual_zero_simulates`
   on an immutable linear move `bind x (.move y)` (Item 2a + Item 8 soundness of ownership
   transfer by `rho` alias).
3. `linear_loop_zero_move_stuck`: a step-local fact
   on a loop back-edge. If `bind x (.move y)` aliases `x` to `y`'s header-parameter register
   `v_y` and `x` stays initialized across the back-edge, the parameter write interferes:
   `DefNonInterfering` rejects it and the `RegView` `Transfer` is stuck. This shows that
   `DefNonInterfering` must be checked at block parameters. The model elides the loop exit,
   so its source is not a safe program; under a safe source `x` is consumed before the
   back-edge. -/
section Round2Witnesses

def r2MixMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some witnessU8Ty⟩)]
  functions := [(witnessFn,
    [(⟨0⟩, witnessLinTy), (⟨1⟩, witnessU8Ty), (⟨2⟩, witnessU8Ty), (⟨3⟩, witnessLinTy)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨witnessU8Ty, .literal ⟨[0]⟩⟩), []⟩]⟩)]
  layouts := [(witnessFn, [(⟨2⟩, ⟨0, 1, .nil⟩), (⟨3⟩, ⟨0, 1, .nil⟩)])]
  storage := [(witnessFn,
    [(⟨0⟩, .virtual), (⟨1⟩, .virtual), (⟨2⟩, .materialized), (⟨3⟩, .materialized)])]
  mutableLocals := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

/-- The origin of the Round-2 witnesses' lowered ops. -/
def r2Origin : Origin := ⟨⟨0⟩, ⟨⟨0⟩, 0, 2, 1, 1⟩, ⟨.function witnessFn, ⟨[]⟩⟩⟩

/-- The arguments of the mixed op: `u`'s register (`⟨6⟩`), the two loaded registers (`⟨7⟩`,
`⟨8⟩`) and a literal. -/
def r2MixSArgs : Args (SSARead EarlyTy witnessLowering.literal)
    [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] :=
  .cons (.value ⟨6⟩) (.cons (.value ⟨7⟩) (.cons (.literal ⟨[30]⟩) (.cons (.value ⟨8⟩) .nil)))

/-- The two loads before the mixed op: `m1` copied into `⟨7⟩`, `m2` moved into `⟨8⟩`. -/
def r2MixLoads : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
  [.synthetic (.instOperand witnessFn ⟨0⟩ 0 1) (.load .copy (⟨7⟩ : SSAValue EarlyTy witnessU8Ty) ⟨⟨2⟩, []⟩),
   .synthetic (.instOperand witnessFn ⟨0⟩ 0 3) (.load .move (⟨8⟩ : SSAValue EarlyTy witnessLinTy) ⟨⟨3⟩, []⟩)]

/-- The lowered program. Its materialized locals are `m1 = ⟨2⟩` and `m2 = ⟨3⟩`, so the computed
register base is `4` and register `v` lives at root `4 + v`: `u` is `⟨6⟩` (root 10, `B`'s
parameter, written by the entry block `⟨1⟩`), the loads define `⟨7⟩`, `⟨8⟩` (roots 11, 12), and
the op at `r2Origin` defines `x`'s register `⟨9⟩` (root 13). -/
def r2MixSSA : SpikeSSA witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some witnessU8Ty⟩)]
  functions := [(witnessFn, [(⟨2⟩, witnessU8Ty), (⟨3⟩, witnessLinTy)],
    ⟨⟨1⟩, #[
      ⟨⟨0⟩, [⟨witnessU8Ty, ⟨6⟩⟩],
        r2MixLoads ++ [.located r2Origin (.op (ty := witnessLinTy) (.reg ⟨9⟩)
          (opcode := .named ⟨"mixToToken"⟩) () r2MixSArgs)],
        .ret (some ⟨witnessU8Ty, .literal ⟨[0]⟩⟩), []⟩,
      ⟨⟨1⟩, [], [], .jump ⟨⟨0⟩, [⟨witnessU8Ty, .literal ⟨[10]⟩⟩]⟩, []⟩]⟩)]
  layouts := [(witnessFn, [(⟨2⟩, ⟨0, 1, .nil⟩), (⟨3⟩, ⟨0, 1, .nil⟩)])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

theorem r2MixFormed : r2MixSSA.Formed :=
  SpikeSSA.Formed.of_decide r2MixSSA (by decide)

abbrev r2MixRV : SpikeRegView witnessLowering witnessProfile := r2MixSSA.regView

/-- The computed register base. -/
abbrev r2MixBase : Nat := r2MixSSA.baseOf witnessFn

theorem r2MixBase_eq : r2MixBase = 4 := rfl

theorem r2MixCompat :
    FrameCompat (language := r2Language) r2MixMem r2MixRV witnessFn r2MixBase where
  declsEq := rfl
  matClass := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 => cases hp
    | 2 | 3 => with_unfolding_all rfl
    | n + 4 => cases hp
  matRootType := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 => cases hp
    | 2 | 3 => with_unfolding_all rfl
    | n + 4 => cases hp
  matLayout := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 => cases hp
    | 2 | 3 => with_unfolding_all rfl
    | n + 4 => cases hp
  matMutable := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 => cases hp
    | 2 | 3 => with_unfolding_all rfl
    | n + 4 => cases hp
  virtNoLayout := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    unfold Memory.layoutAt r2MixMem
    simp only [AList.lookup] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 1 => rfl
    | 2 | 3 => cases hp
    | n + 4 => cases hp
  memMatRootsBelowBase := fun p ty hp _ => by
    unfold Memory.classAt r2MixMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 => cases hp
    | 2 | 3 => rw [r2MixBase_eq]; decide
    | n + 4 => cases hp
  memMatClassBelowBase := fun p hp => by
    unfold Memory.classAt r2MixMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 => cases hp
    | 2 | 3 => rw [r2MixBase_eq]; decide
    | n + 4 => cases hp
  regVirtual := r2MixSSA.regView_regVirtual r2MixFormed witnessFn
  regVirtTyped := r2MixSSA.regView_virtTyped witnessFn
  regClassAboveBase := r2MixSSA.regView_classAboveBase witnessFn

/-- **Concrete Positive Witness #1 (Items 1 & 2b)**:
Non-vacuously executes `op_with_loads_simulates` on an **immutable linear virtual destination**
`x = ⟨0⟩ : Token` (`isCopy = false`, `mutableLocals = []`, `x ∉ q0.initialized`) with **4 mixed
operands** `[virtual .copy u, materialized .copy m1, literal 30, materialized .move m2]`,
preceded by 2 synthetic `.load` steps (`ExecSyntheticLoads`), proving:
- `hXWritePerm` succeeds for an immutable linear destination (Item 1);
- both synthetic `.load` stutters execute and are consumed by `.op` via `readOperands_commute_virt`
  and `readValue_pending_simulates`, returning to checkpoint `R ... [] [] q1 q''` (Item 2b). -/
theorem concrete_op_with_loads_immutable_linear_dest :
    let v0 : SSAValue EarlyTy witnessU8Ty := ⟨6⟩
    let v1 : SSAValue EarlyTy witnessU8Ty := ⟨7⟩
    let v2 : SSAValue EarlyTy witnessLinTy := ⟨8⟩
    let v3 : SSAValue EarlyTy witnessLinTy := ⟨9⟩
    let rho0 : Rho EarlyTy witnessLowering.literal :=
      fun p => if p = ⟨1⟩ then some ⟨witnessU8Ty, .value v0⟩ else none
    let q0 : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0,
        [(⟨1⟩, .scalar (.int .u8 10))], [],
        [⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩], [⟨1⟩, ⟨2⟩, ⟨3⟩],
        [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let q0' : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0,
        [(⟨10⟩, .scalar (.int .u8 10))], [],
        [⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨10⟩, ⟨2⟩, ⟨3⟩],
        [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let mArgs : Args (MemoryRead EarlyTy witnessLowering.literal)
        [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] :=
      .cons (.copy ⟨⟨⟨1⟩, []⟩, .virtual⟩)
        (.cons (.copy ⟨⟨⟨2⟩, []⟩, .materialized⟩)
          (.cons (.literal ⟨[30]⟩)
            (.cons (.move ⟨⟨⟨3⟩, []⟩, .materialized⟩) .nil)))
    let sArgs : Args (SSARead EarlyTy witnessLowering.literal)
        [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] :=
      .cons (.value v0) (.cons (.value v1) (.cons (.literal ⟨[30]⟩) (.cons (.value v2) .nil)))
    let loads : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
      [.synthetic (.instOperand witnessFn ⟨0⟩ 0 1) (.load .copy v1 ⟨⟨2⟩, []⟩),
       .synthetic (.instOperand witnessFn ⟨0⟩ 0 3) (.load .move v2 ⟨⟨3⟩, []⟩)]
    r2Language.operands.isCopy witnessLinTy = false ∧
    ((AList.lookup r2MixMem.mutableLocals witnessFn).getD []).contains ⟨0⟩ = false ∧
    ⟨0⟩ ∉ q0.initialized ∧
    ∃ qLoaded' q'' q1,
      ExecSyntheticLoads (language := r2Language) r2MixRV r2MixBase loads q0' qLoaded' ∧
      r2MixRV.opStep (language := r2Language) qLoaded' q''
        (.located r2Origin (.op (BIR.register r2MixBase v3)
          (opcode := .named ⟨"mixToToken"⟩) () (decodeArgs r2MixBase sArgs) [] [])) false ∧
      r2MixMem.InstructionStepWith (language := r2Language) q0 q1 false false
        (.op (ty := witnessLinTy) ⟨⟨⟨0⟩, []⟩, .virtual⟩ (opcode := .named ⟨"mixToToken"⟩) () mArgs [] []) false ∧
      R (language := r2Language) r2MixMem r2MixRV r2MixBase
        (updateRho rho0 ⟨0⟩ (some ⟨witnessLinTy, .value v3⟩))
        [] [] q1 q'' ∧
      R (language := r2Language) r2MixMem r2MixRV r2MixBase rho0 [] [] q0 q0' ∧
      LoadsWellFormed (language := r2Language) r2MixMem r2MixRV witnessFn r2MixBase rho0 loads [] ∧
      ArgsRename (language := r2Language) (lang := witnessLowering)
        (.instOperand witnessFn ⟨0⟩ 0) 0 rho0 mArgs loads sArgs rho0 ∧
      MixedArgsReady (language := r2Language) r2MixMem q0 mArgs ∧
      DefNonInterfering (language := r2Language) (lang := witnessLowering) rho0 ⟨0⟩ v3.id := by
  let v0 : SSAValue EarlyTy witnessU8Ty := ⟨6⟩
  let v1 : SSAValue EarlyTy witnessU8Ty := ⟨7⟩
  let v2 : SSAValue EarlyTy witnessLinTy := ⟨8⟩
  let v3 : SSAValue EarlyTy witnessLinTy := ⟨9⟩
  let rho0 : Rho EarlyTy witnessLowering.literal :=
    fun p => if p = ⟨1⟩ then some ⟨witnessU8Ty, .value v0⟩ else none
  let q0 : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0,
      [(⟨1⟩, .scalar (.int .u8 10))], [],
      [⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩], [⟨1⟩, ⟨2⟩, ⟨3⟩],
      [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let q0' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0,
      [(⟨10⟩, .scalar (.int .u8 10))], [],
      [⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨10⟩, ⟨2⟩, ⟨3⟩],
      [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let q1' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 1,
      [(⟨11⟩, .scalar (.int .u8 20)), (⟨10⟩, .scalar (.int .u8 10))], [],
      [⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩],
      [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let qLoaded' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 2,
      [(⟨12⟩, .other witnessLinDecl), (⟨11⟩, .scalar (.int .u8 20)), (⟨10⟩, .scalar (.int .u8 10))], [],
      [⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩],
      [(⟨2⟩, .scalar (.int .u8 20))], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let qAfterReads' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 2,
      [(⟨11⟩, .scalar (.int .u8 20)), (⟨10⟩, .scalar (.int .u8 10))], [],
      [⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨11⟩, ⟨10⟩, ⟨2⟩],
      [(⟨2⟩, .scalar (.int .u8 20))], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let qStored' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 2,
      [(⟨13⟩, .other witnessLinDecl), (⟨11⟩, .scalar (.int .u8 20)), (⟨10⟩, .scalar (.int .u8 10))], [],
      [⟨13⟩, ⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨13⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩],
      [(⟨2⟩, .scalar (.int .u8 20))], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let q'' : MemoryRegisters r2Language witnessProfile := qStored'.advance
  let mArgs : Args (MemoryRead EarlyTy witnessLowering.literal)
      [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] :=
    .cons (.copy ⟨⟨⟨1⟩, []⟩, .virtual⟩)
      (.cons (.copy ⟨⟨⟨2⟩, []⟩, .materialized⟩)
        (.cons (.literal ⟨[30]⟩)
          (.cons (.move ⟨⟨⟨3⟩, []⟩, .materialized⟩) .nil)))
  let sArgs : Args (SSARead EarlyTy witnessLowering.literal)
      [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] :=
    .cons (.value v0) (.cons (.value v1) (.cons (.literal ⟨[30]⟩) (.cons (.value v2) .nil)))
  let loads : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
    [.synthetic (.instOperand witnessFn ⟨0⟩ 0 1) (.load .copy v1 ⟨⟨2⟩, []⟩),
     .synthetic (.instOperand witnessFn ⟨0⟩ 0 3) (.load .move v2 ⟨⟨3⟩, []⟩)]
  have hR0 : R (language := r2Language) r2MixMem r2MixRV r2MixBase rho0 [] [] q0 q0' :=
    R.of_checkpoint {
      frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
      addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
      effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
      matLiveAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 1 => cases hp | 2 | 3 => decide | n + 4 => cases hp
      matInitAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 1 => cases hp | 2 | 3 => decide | n + 4 => cases hp
      regLiveValid := fun p hp => by
        simp only [q0', List.mem_cons, List.not_mem_nil, or_false] at hp
        rcases hp with rfl | rfl | rfl
        · exact Or.inr ⟨by decide, rfl⟩
        · exact Or.inl ⟨rfl, by decide⟩
        · exact Or.inl ⟨rfl, by decide⟩
      virtAgree := fun x xTy hx hTy hxInit hTrk => by
        simp only [q0, List.mem_cons, List.not_mem_nil, or_false] at hxInit
        rcases hxInit with rfl | rfl | rfl
        · have hEq : witnessU8Ty = xTy := Option.some.inj hTy
          subst hEq
          exact ⟨.value v0, rfl, rfl, by decide, by decide, rfl⟩
        · cases hx
        · cases hx
      pendingAgree := fun _ h => nomatch h
      pendingNodup := List.nodup_nil
      pendingDisjointRho := fun _ h => nomatch h
      linearOwned := fun w wTy hwTy hwLin hwInit => by
        simp only [q0', List.mem_cons, List.not_mem_nil, or_false] at hwInit
        rcases hwInit with hEq | hEq | hEq
        · have hw0 : w = 6 := by
            have := PlaceId.mk.inj hEq; rw [r2MixBase_eq] at this; omega
          subst hw0
          have hEqTy : witnessU8Ty = wTy := Option.some.inj hwTy
          subst hEqTy; cases hwLin
        · have := PlaceId.mk.inj hEq; rw [r2MixBase_eq] at this; omega
        · have := PlaceId.mk.inj hEq; rw [r2MixBase_eq] at this; omega
      linearRhoUnique := fun x _ xTy _ _ _ _ _ hTy _ hLin _ _ _ hRho _ _ => by
        by_cases h1 : x = ⟨1⟩
        · subst h1
          have hEqTy : witnessU8Ty = xTy := Option.some.inj hTy
          subst hEqTy; cases hLin
        · simp [rho0, h1] at hRho }
  have hStepLoad1 : r2MixRV.opStep (language := r2Language) q0' q1'
      (.synthetic (.instOperand witnessFn ⟨0⟩ 0 1)
        (.load .copy (BIR.register r2MixBase v1) ⟨⟨⟨2⟩, []⟩, .materialized⟩)) false := by
    refine ⟨.scalar (.int .u8 20), q0', { q1' with instruction := 0 }, ?_, ?_, rfl⟩
    · with_unfolding_all rfl
    · refine .cons (started := { q0' with live := [⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩] })
        ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
        ⟨⟨by with_unfolding_all decide, fun _ => rfl⟩, (fun h => by cases h),
          by with_unfolding_all rfl, ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
        (.nil _)
  have hStepLoad2 : r2MixRV.opStep (language := r2Language) q1' qLoaded'
      (.synthetic (.instOperand witnessFn ⟨0⟩ 0 3)
        (.load .move (BIR.register r2MixBase v2) ⟨⟨⟨3⟩, []⟩, .materialized⟩)) false := by
    let afterR : MemoryRegisters r2Language witnessProfile :=
      { q1' with initialized := [⟨11⟩, ⟨10⟩, ⟨2⟩], zeroValues := [(⟨2⟩, .scalar (.int .u8 20))] }
    refine ⟨.other witnessLinDecl, afterR, { qLoaded' with instruction := 1 }, ?_, ?_, rfl⟩
    · with_unfolding_all rfl
    · refine .cons (started := { afterR with live := [⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩] })
        ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
        ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
          (fun h => by cases h), by with_unfolding_all rfl,
          ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
        (.nil _)
  have hExecLoads : ExecSyntheticLoads (language := r2Language) r2MixRV r2MixBase loads q0' qLoaded' :=
    .load hStepLoad1 (.load hStepLoad2 .nil)
  have hOpStep : r2MixRV.opStep (language := r2Language) qLoaded' q''
      (.located r2Origin (.op (BIR.register r2MixBase v3)
        (opcode := .named ⟨"mixToToken"⟩) () (decodeArgs r2MixBase sArgs) [] [])) false := by
    refine ⟨[.scalar (.int .u8 10), .scalar (.int .u8 20), .scalar (.int .u8 30), .other witnessLinDecl],
      qAfterReads', [], .other witnessLinDecl, [],
      Memory.operationStore qAfterReads' false, qStored',
      ?_, rfl, rfl, Or.inl ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    · with_unfolding_all rfl
    · simp only [Bool.false_or, ↓reduceIte]
      have hApp : Memory.applyOperation (Memory.prepareAddresses qAfterReads' []) false
          (Memory.operationStore qAfterReads' false) =
          qAfterReads' := by with_unfolding_all rfl
      rw [hApp]
      refine .cons (started := { qAfterReads' with live := [⟨13⟩, ⟨12⟩, ⟨11⟩, ⟨10⟩, ⟨2⟩, ⟨3⟩] })
        ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩
        ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
          (fun h => by cases h), by with_unfolding_all rfl,
          ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
        (.nil _)
  have hArgsRen : ArgsRename (language := r2Language) (lang := witnessLowering)
      (.instOperand witnessFn ⟨0⟩ 0) 0 rho0 mArgs loads sArgs rho0 := by
    dsimp only [mArgs, loads, sArgs]
    have hR1 : ReadRenames (language := r2Language) (lang := witnessLowering)
        (.instOperand witnessFn ⟨0⟩ 0 0) rho0 (.copy ⟨⟨⟨1⟩, []⟩, .virtual⟩) [] (.value v0) rho0 :=
      ReadRenames.virtualCopy (language := r2Language) (lang := witnessLowering) (rho := rho0)
        (site := .instOperand witnessFn ⟨0⟩ 0 0) ⟨1⟩ (.value v0) rfl
    have hR2 : ReadRenames (language := r2Language) (lang := witnessLowering)
        (.instOperand witnessFn ⟨0⟩ 0 1) rho0 (ReadMode.copy.toMemoryRead ⟨⟨⟨2⟩, []⟩, .materialized⟩)
        [.synthetic (.instOperand witnessFn ⟨0⟩ 0 1) (.load .copy v1 ⟨⟨2⟩, []⟩)] (.value v1) rho0 := by
      refine ReadRenames.materializedLoad (language := r2Language) (lang := witnessLowering)
        (rho := rho0) .copy ⟨⟨2⟩, []⟩ v1 ?_
      intro z sr hz
      by_cases h1 : z = ⟨1⟩
      · subst h1; simp only [rho0, ↓reduceIte] at hz
        obtain rfl := Option.some.inj hz.symm; decide
      · simp [rho0, h1] at hz
    have hR3 : ReadRenames (language := r2Language) (lang := witnessLowering)
        (.instOperand witnessFn ⟨0⟩ 0 2) rho0 (.literal (ty := witnessU8Ty) ⟨[30]⟩) [] (.literal ⟨[30]⟩) rho0 :=
      .literal ⟨[30]⟩
    have hR4 : ReadRenames (language := r2Language) (lang := witnessLowering)
        (.instOperand witnessFn ⟨0⟩ 0 3) rho0 (ReadMode.move.toMemoryRead ⟨⟨⟨3⟩, []⟩, .materialized⟩)
        [.synthetic (.instOperand witnessFn ⟨0⟩ 0 3) (.load .move v2 ⟨⟨3⟩, []⟩)] (.value v2) rho0 := by
      refine ReadRenames.materializedLoad (language := r2Language) (lang := witnessLowering)
        (rho := rho0) .move ⟨⟨3⟩, []⟩ v2 ?_
      intro z sr hz
      by_cases h1 : z = ⟨1⟩
      · subst h1; simp only [rho0, ↓reduceIte] at hz
        obtain rfl := Option.some.inj hz.symm; decide
      · simp [rho0, h1] at hz
    exact .cons hR1 (.cons hR2 (.cons hR3 (.cons hR4 .nil)))
  have hLoadsWF : LoadsWellFormed (language := r2Language) r2MixMem r2MixRV witnessFn r2MixBase rho0 loads [] := by
    refine ⟨rfl, rfl, rfl, ?_, by decide, rfl, rfl, rfl, ?_, by decide, trivial⟩
    · intro z sr hz
      by_cases h1 : z = ⟨1⟩
      · subst h1; simp only [rho0, ↓reduceIte] at hz; obtain rfl := Option.some.inj hz.symm; decide
      · simp [rho0, h1] at hz
    · intro z sr hz
      by_cases h1 : z = ⟨1⟩
      · subst h1; simp only [rho0, ↓reduceIte] at hz; obtain rfl := Option.some.inj hz.symm; decide
      · simp [rho0, h1] at hz
  have hArgsReady : MixedArgsReady (language := r2Language) r2MixMem q0 mArgs := by
    refine ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, fun _ qA h1 => ?_⟩
    have hF1 : qA.frame = witnessFn := (readValue_frame_effects_inst h1).1
    refine ⟨by change r2MixMem.classAt qA.frame ⟨2⟩ = some .materialized; rw [hF1]; rfl, fun _ qB h2 => ?_⟩
    have hF2 : qB.frame = witnessFn := (readValue_frame_effects_inst h2).1.trans hF1
    refine ⟨trivial, fun _ qC h3 => ?_⟩
    have hF3 : qC.frame = witnessFn := (readValue_frame_effects_inst h3).1.trans hF2
    exact ⟨by change r2MixMem.classAt qC.frame ⟨3⟩ = some .materialized; rw [hF3]; rfl, fun _ _ _ => trivial⟩
  have hNonInt : DefNonInterfering (language := r2Language) (lang := witnessLowering) rho0 ⟨0⟩ v3.id := by
    intro z sr _ hz
    by_cases h1 : z = ⟨1⟩
    · subst h1; simp only [rho0, ↓reduceIte] at hz; obtain rfl := Option.some.inj hz.symm; decide
    · simp [rho0, h1] at hz
  have hZeroNV : ∀ (mem' : Memory witnessLowering witnessProfile) (q : MemoryRegisters r2Language witnessProfile),
      mem'.classAt witnessFn ⟨2⟩ = some .materialized → mem'.classAt witnessFn ⟨3⟩ = some .materialized →
      q.frame = witnessFn →
      q.zeroValues = [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)] →
      ∀ root val, (root, val) ∈ q.zeroValues → mem'.classAt q.frame root ≠ some .virtual := by
    intro mem' q h2 h3 hF hZ root val hm
    rw [hZ] at hm
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hm
    rw [hF]
    rcases hm with hEq | hEq <;> (have hR := (Prod.mk.inj hEq).1; subst hR) <;> simp [h2, h3]
  have hWF0 : Memory.StateWF (language := r2Language) r2MixMem q0 := Memory.StateWF.of_unaddressed (language := r2Language) (by decide) (by decide) (by decide)
    (fun _ h => nomatch h) (fun _ h => nomatch h) (hZeroNV _ _ rfl rfl rfl rfl) rfl rfl rfl .empty
  have hWF0' : Memory.StateWF (language := r2Language) r2MixRV.metaView q0' := Memory.StateWF.of_unaddressed (language := r2Language) (by decide) (by decide) (by decide)
    (fun _ h => nomatch h) (fun _ h => nomatch h) (hZeroNV _ _ rfl rfl rfl rfl) rfl rfl rfl .empty
  obtain ⟨q1, hMemStep, hR1, _⟩ :=
    op_with_loads_simulates (language := r2Language) (lang := witnessLowering)
      (addrs := []) r2Language_preservesOwnIdsBounded (fun _ _ _ _ _ _ => rfl) (fun _ _ _ _ _ _ => rfl)
      r2MixCompat hR0 hWF0 hWF0' hLoadsWF hArgsRen hArgsReady
      (fun _ h => nomatch h) rfl rfl (by decide)
      (readArgs_writePerm fun h => absurd h (by decide)) rfl hNonInt hExecLoads hOpStep
  exact ⟨rfl, rfl, by decide, qLoaded', q'', q1, hExecLoads, hOpStep, hMemStep, hR1,
    hR0, hLoadsWF, hArgsRen, hArgsReady, hNonInt⟩

/-- **Concrete Positive Witness #2 (Item 2a & Item 8 soundness)**:
Non-vacuously executes `bind_virtual_zero_simulates` on an immutable linear virtual move
`bind x (.move y)` (`isCopy = false`, `mutableLocals = []`): `RegView` takes **zero steps**
(`q'` unchanged!), `Memory` moves `y` to `x`, and ownership of `v_y` transfers from `y` to `x`
as the `rho` alias inside `R`. -/
theorem concrete_zero_linear_move_step :
    let vY : SSAValue EarlyTy witnessLinTy := ⟨8⟩
    let rho0 : Rho EarlyTy witnessLowering.literal :=
      fun p => if p = ⟨3⟩ then some ⟨witnessLinTy, .value vY⟩ else none
    let mem : Memory witnessLowering witnessProfile := {
      r2MixMem with
      layouts := [(witnessFn, [])]
      storage := [(witnessFn, [(⟨0⟩, .virtual), (⟨3⟩, .virtual)])] }
    let rv : SpikeRegView witnessLowering witnessProfile := r2MixRV
    let q0 : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨3⟩, .other witnessLinDecl)], [], [⟨0⟩, ⟨3⟩], [⟨3⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let q0' : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨12⟩, .other witnessLinDecl)], [], [⟨12⟩], [⟨12⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    ∃ q1,
      mem.InstructionStepWith (language := r2Language) q0 q1 false false
        (.bind (ty := witnessLinTy) ⟨⟨⟨0⟩, []⟩, .virtual⟩ (.move ⟨⟨⟨3⟩, []⟩, .virtual⟩)) false ∧
      R (language := r2Language) mem rv r2MixBase
        (updateRho (updateRho rho0 ⟨3⟩ none) ⟨0⟩ (some ⟨witnessLinTy, .value vY⟩))
        [] [] q1 q0' := by
  let vY : SSAValue EarlyTy witnessLinTy := ⟨8⟩
  let rho0 : Rho EarlyTy witnessLowering.literal :=
    fun p => if p = ⟨3⟩ then some ⟨witnessLinTy, .value vY⟩ else none
  let mem : Memory witnessLowering witnessProfile := {
    r2MixMem with
    layouts := [(witnessFn, [])]
    storage := [(witnessFn, [(⟨0⟩, .virtual), (⟨3⟩, .virtual)])] }
  let q0 : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨3⟩, .other witnessLinDecl)], [], [⟨0⟩, ⟨3⟩], [⟨3⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let q0' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨12⟩, .other witnessLinDecl)], [], [⟨12⟩], [⟨12⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  have hR0 : R (language := r2Language) mem r2MixRV r2MixBase rho0 [] [] q0 q0' :=
    R.of_checkpoint {
      frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
      addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
      effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
      matLiveAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 3 => cases hp | 1 | 2 => cases hp | n + 4 => cases hp
      matInitAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 3 => cases hp | 1 | 2 => cases hp | n + 4 => cases hp
      regLiveValid := fun p hp => by
        have hEq := List.mem_singleton.mp hp; subst hEq; exact Or.inr ⟨by decide, rfl⟩
      virtAgree := fun x xTy hx hTy hxInit hTrk => by
        have hEq := List.mem_singleton.mp hxInit; subst hEq
        have hEqTy : witnessLinTy = xTy := Option.some.inj hTy; subst hEqTy
        exact ⟨.value vY, rfl, rfl, List.mem_cons_self, List.mem_cons_self, rfl⟩
      pendingAgree := fun _ h => nomatch h
      pendingNodup := List.nodup_nil
      pendingDisjointRho := fun _ h => nomatch h
      linearOwned := fun w wTy hwTy hwLin hwInit => by
        have hEq := List.mem_singleton.mp hwInit
        have hw2 : w = 8 := by have := PlaceId.mk.inj hEq; rw [r2MixBase_eq] at this; omega
        subst hw2
        have hEqTy : witnessLinTy = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨3⟩, rfl, rfl, List.mem_cons_self, rfl⟩
      linearRhoUnique := fun x z _ _ _ _ _ _ _ _ _ _ _ _ hxR hzR _ => by
        by_cases h3 : x = ⟨3⟩ <;> by_cases h3' : z = ⟨3⟩
        · exact h3.trans h3'.symm
        · simp [rho0, h3'] at hzR
        · simp [rho0, h3] at hxR
        · simp [rho0, h3] at hxR }
  obtain ⟨q1, hStep, hR1, _⟩ :=
    bind_virtual_zero_simulates (language := r2Language) (lang := witnessLowering)
      (fn := witnessFn) (blk := ⟨0⟩) (instIdx := 0) (x := ⟨0⟩) (loads := []) (pending := [])
      (mem := mem) (q := q0) (q' := q0')
      (fun _ _ _ _ _ _ => rfl)
      (Memory.StateWF.of_unaddressed (language := r2Language) (by decide) (by decide) (by decide) (fun _ h => nomatch h) (fun _ h => nomatch h)
        (fun _ _ h => nomatch h) rfl rfl rfl .empty)
      hR0 trivial (.virtualMove ⟨3⟩ (.value vY) rfl)
      ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, .other witnessLinDecl, rfl⟩
      rfl rfl (by decide) (readValue_writePerm fun h => absurd h (by decide))
  exact ⟨q1, hStep, hR1⟩

/-! ### Item 8: interference at a loop back-edge

The prose program below is safe (it runs `B_store` once, then exits). The Lean model
`linLoopMem` keeps only the blocks the local steps use: its `B1` jumps straight to `B_store`,
and `B0`/`B_exit` are stubs. Every fact below is a single-step or three-step fact, so it does
not depend on the elided exit path.

The prose program has immutable virtual locals
`x : Token` (`⟨0⟩`), `y : Token` (`⟨1⟩`, header block param), `first : u8` (`⟨2⟩`, header
block param), `w : Token` (`⟨3⟩`):
- `B0`: `x` is live & UNINITIALIZED (`Token` is linear, so `x` cannot be a block param of `B1`);
  `w = makeTok()`; `jump B1(first := 1, y := move w)`
- `B1(first : u8, y : Token)`: `branch first ? B_store : B_exit`
- `B_store`: `bind x (.move y)`; `w = makeTok()`; `jump B1(first := 0, y := move w)`
- `B_exit`: uses both `x` and `y` and exits cleanly.

Below we prove all three mathematical facts:
1. `linear_loop_memory_backedge_succeeds`: in `Memory`, `B_store`'s `bind x (.move y)`,
   `makeTok()`, and back-edge `Transfer` to `B1(first := 0, y := move w)` all succeed cleanly!
2. `linear_loop_zero_move_stuck`: under zero-instruction copy-propagation of non-Copy
   `bind x (.move y)` (`rho x = v_y`, so `x` owns `v_y`), `v_y` remains initialized at the
   back-edge `B_store → B1`, causing BOTH `¬ DefNonInterfering` AND `¬ ∃ qNext, Transfer ...`
   in `RegView`. The model elides the loop exit, so its source is not a safe program. -/

private def linLoopMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some witnessU8Ty⟩)]
  functions := [(witnessFn,
    [(⟨0⟩, witnessLinTy), (⟨1⟩, witnessLinTy), (⟨2⟩, witnessU8Ty), (⟨3⟩, witnessLinTy)],
    ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], [], .jump ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[1]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨3⟩, []⟩, .virtual⟩⟩]⟩, []⟩,
      ⟨⟨1⟩, [⟨witnessU8Ty, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩, ⟨witnessLinTy, ⟨⟨⟨1⟩, []⟩, .virtual⟩⟩],
        [], .jump ⟨⟨2⟩, []⟩, []⟩,
      ⟨⟨2⟩, [], [], .jump ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨3⟩, []⟩, .virtual⟩⟩]⟩, []⟩,
      ⟨⟨3⟩, [], [], .ret (some ⟨witnessU8Ty, .literal ⟨[0]⟩⟩), []⟩
    ]⟩)]
  layouts := [(witnessFn, [])]
  storage := [(witnessFn,
    [(⟨0⟩, .virtual), (⟨1⟩, .virtual), (⟨2⟩, .virtual), (⟨3⟩, .virtual)])]
  mutableLocals := [(witnessFn, [⟨2⟩])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

/-- The lowered program. It has no materialized local, so the computed register base is `0` and
register `v` lives at root `v`: `first` 10 and `y` 11 (`B1`'s parameters), `w` 12 (defined in `B0`)
and 13 (defined in `B_store`: one definition per register). -/
private def linLoopSSA : SpikeSSA witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some witnessU8Ty⟩)]
  functions := [(witnessFn, [],
    ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], [.located r2Origin (.op (ty := witnessLinTy) (.reg ⟨12⟩) (opcode := .named ⟨"makeTok"⟩) () .nil)],
        .jump ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[1]⟩⟩, ⟨witnessLinTy, .value ⟨12⟩⟩]⟩, []⟩,
      ⟨⟨1⟩, [⟨witnessU8Ty, ⟨10⟩⟩, ⟨witnessLinTy, ⟨11⟩⟩], [], .jump ⟨⟨2⟩, []⟩, []⟩,
      ⟨⟨2⟩, [], [.located r2Origin (.op (ty := witnessLinTy) (.reg ⟨13⟩) (opcode := .named ⟨"makeTok"⟩) () .nil)],
        .jump ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .value ⟨13⟩⟩]⟩, []⟩,
      ⟨⟨3⟩, [], [], .ret (some ⟨witnessU8Ty, .literal ⟨[0]⟩⟩), []⟩
    ]⟩)]
  layouts := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

private theorem linLoopFormed : linLoopSSA.Formed := SpikeSSA.Formed.of_decide linLoopSSA (by decide)

private abbrev linLoopRV : SpikeRegView witnessLowering witnessProfile := linLoopSSA.regView

private theorem linLoopMem_not_mat (p : PlaceId) : linLoopMem.classAt witnessFn p ≠ some .materialized := by
  intro hp
  unfold Memory.classAt linLoopMem at hp
  simp only [AList.lookup] at hp
  cases p with | mk n =>
  match n with
  | 0 | 1 | 2 | 3 => cases hp
  | n + 4 => cases hp

private theorem linLoopCompat :
    FrameCompat (language := r2Language) linLoopMem linLoopRV witnessFn (linLoopSSA.baseOf witnessFn) where
  declsEq := rfl
  memMatRootsBelowBase := fun p _ hp => absurd hp (linLoopMem_not_mat p)
  memMatClassBelowBase := fun p hp => absurd hp (linLoopMem_not_mat p)
  matRootType := fun p hp => absurd hp (linLoopMem_not_mat p)
  matClass := fun p hp => absurd hp (linLoopMem_not_mat p)
  matLayout := fun p hp => absurd hp (linLoopMem_not_mat p)
  matMutable := fun p hp => absurd hp (linLoopMem_not_mat p)
  virtNoLayout := fun p _ => by
    unfold Memory.layoutAt linLoopMem
    simp only [AList.lookup]
    rfl
  regVirtual := linLoopSSA.regView_regVirtual linLoopFormed witnessFn
  regVirtTyped := linLoopSSA.regView_virtTyped witnessFn
  regClassAboveBase := linLoopSSA.regView_classAboveBase witnessFn

/-- **Item 8 Witness A (`Memory` side of the back-edge)**:
In `linLoopMem`, starting at `B_store` (`⟨2⟩`) with `first = 1`, `y = Token`, `x` uninitialized,
`Memory` executes `bind x (.move y)`, then `w = makeTok()`, then the back-edge
`Transfer` to `B1(first := 0, y := move w)` reaching iteration 2 with BOTH `x` and `y` initialized! -/
theorem linear_loop_memory_backedge_succeeds :
    let qStore : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨2⟩, 0,
        [(⟨2⟩, .scalar (.int .u8 1)), (⟨1⟩, .other witnessLinDecl)], [],
        [⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩], [⟨2⟩, ⟨1⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let backEdge : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
      ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨3⟩, []⟩, .virtual⟩⟩]⟩
    ∃ q1 q2 qIter2,
      linLoopMem.InstructionStepWith (language := r2Language) qStore q1 false false
        (.bind (ty := witnessLinTy) ⟨⟨⟨0⟩, []⟩, .virtual⟩ (.move ⟨⟨⟨1⟩, []⟩, .virtual⟩)) false ∧
      linLoopMem.InstructionStepWith (language := r2Language) q1 q2 false false
        (.op (ty := witnessLinTy) ⟨⟨⟨3⟩, []⟩, .virtual⟩ (opcode := .named ⟨"makeTok"⟩) () .nil [] []) false ∧
      linLoopMem.Transfer (language := r2Language) backEdge q2 qIter2 false ∧
      ⟨0⟩ ∈ qIter2.initialized ∧ ⟨1⟩ ∈ qIter2.initialized := by
  let qStore : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨2⟩, 0,
      [(⟨2⟩, .scalar (.int .u8 1)), (⟨1⟩, .other witnessLinDecl)], [],
      [⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩], [⟨2⟩, ⟨1⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let qAfterMove : MemoryRegisters r2Language witnessProfile :=
    { qStore with initialized := [⟨2⟩], virtualValues := [(⟨2⟩, .scalar (.int .u8 1))] }
  let q1Stored : MemoryRegisters r2Language witnessProfile :=
    { qAfterMove with
      initialized := [⟨0⟩, ⟨2⟩]
      virtualValues := [(⟨0⟩, .other witnessLinDecl), (⟨2⟩, .scalar (.int .u8 1))] }
  let q1 : MemoryRegisters r2Language witnessProfile := q1Stored.advance
  let q2Stored : MemoryRegisters r2Language witnessProfile :=
    { q1 with
      initialized := [⟨3⟩, ⟨0⟩, ⟨2⟩]
      virtualValues := [(⟨3⟩, .other witnessLinDecl), (⟨0⟩, .other witnessLinDecl), (⟨2⟩, .scalar (.int .u8 1))] }
  let q2 : MemoryRegisters r2Language witnessProfile := q2Stored.advance
  let qAfterEdgeRead : MemoryRegisters r2Language witnessProfile :=
    { q2 with
      initialized := [⟨0⟩, ⟨2⟩]
      virtualValues := [(⟨0⟩, .other witnessLinDecl), (⟨2⟩, .scalar (.int .u8 1))] }
  let qEntry : MemoryRegisters r2Language witnessProfile :=
    { qAfterEdgeRead with block := ⟨1⟩, instruction := 0 }
  let qAfterP1 : MemoryRegisters r2Language witnessProfile :=
    { qEntry with
      virtualValues := [(⟨2⟩, .scalar (.int .u8 0)), (⟨0⟩, .other witnessLinDecl)] }
  let qIter2 : MemoryRegisters r2Language witnessProfile :=
    { qAfterP1 with
      initialized := [⟨1⟩, ⟨0⟩, ⟨2⟩]
      virtualValues := [(⟨1⟩, .other witnessLinDecl), (⟨2⟩, .scalar (.int .u8 0)), (⟨0⟩, .other witnessLinDecl)] }
  let backEdge : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
    ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨3⟩, []⟩, .virtual⟩⟩]⟩
  refine ⟨q1, q2, qIter2, ?_, ?_, ?_, by decide, by decide⟩
  · refine ⟨.other witnessLinDecl, qAfterMove, q1Stored, by with_unfolding_all rfl, ?_, rfl⟩
    refine ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
      (fun h => by cases h), by with_unfolding_all rfl,
      ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
  · refine ⟨[], q1, [], .other witnessLinDecl, [], Memory.operationStore q1 false, q2Stored,
      rfl, rfl, rfl, Or.inr ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
    have hApp : Memory.applyOperation (Memory.prepareAddresses q1 []) false
        (Memory.operationStore q1 false) = q1 := by
      with_unfolding_all rfl
    simp only [Bool.false_or]
    rw [hApp]
    refine ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
      (fun h => by cases h), by with_unfolding_all rfl,
      ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
  · refine ⟨[.scalar (.int .u8 0), .other witnessLinDecl], qAfterEdgeRead,
      ⟨⟨1⟩, [⟨witnessU8Ty, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩, ⟨witnessLinTy, ⟨⟨⟨1⟩, []⟩, .virtual⟩⟩],
        [], .jump ⟨⟨2⟩, []⟩, []⟩,
      by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    refine .cons (started := qEntry) rfl
      ⟨⟨by with_unfolding_all decide, fun _ => rfl⟩, (fun h => by cases h),
        by with_unfolding_all rfl, ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩ ?_
    refine .cons (started := qAfterP1) rfl
      ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all cases h⟩,
        (fun h => by cases h), by with_unfolding_all rfl,
        ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩
      (.nil qIter2)

/-- **Item 8 Witness B (Zero-instruction non-Copy move is STUCK at loop back-edge)**:
Under zero-instruction copy-propagation of `bind x (.move y)`:
- `rho_back` maps `x ↦ v_y` (`⟨1⟩`), so `x` owns `v_y`, and in `RegView`'s
  state `qBack'` right after `w = makeTok()`, register `v_y` (`⟨11⟩`) is STILL initialized!
- Consequently:
  1. `¬ DefNonInterfering rho_back y v_y.id` (the renaming witness rejects `B1`'s
     param `y ← v_y` because `x ≠ y` still aliases `v_y`); AND
  2. **`¬ ∃ qNext, linLoopRV.metaView.Transfer backEdgeRV qBack' qNext false`** — `RegView`
     gets unconditionally stuck because `ParamOutcome` refuses to overwrite initialized linear
     register `⟨11⟩` (`isCopy witnessLinTy = false`)! -/
theorem linear_loop_zero_move_stuck :
    let vFirst : SSAValue EarlyTy witnessU8Ty := ⟨10⟩
    let vY : SSAValue EarlyTy witnessLinTy := ⟨11⟩
    let vW : SSAValue EarlyTy witnessLinTy := ⟨13⟩
    let rhoBack : Rho EarlyTy witnessLowering.literal :=
      fun p =>
        if p = ⟨0⟩ then some ⟨witnessLinTy, .value vY⟩
        else if p = ⟨2⟩ then some ⟨witnessU8Ty, .value vFirst⟩
        else if p = ⟨3⟩ then some ⟨witnessLinTy, .value vW⟩
        else none
    let qBack' : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨2⟩, 1,
        [(⟨13⟩, .other witnessLinDecl), (⟨10⟩, .scalar (.int .u8 1)), (⟨11⟩, .other witnessLinDecl)], [],
        [⟨13⟩, ⟨10⟩, ⟨11⟩], [⟨13⟩, ⟨10⟩, ⟨11⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let backEdgeRV : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
      ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨13⟩, []⟩, .virtual⟩⟩]⟩
    ¬ DefNonInterfering (language := r2Language) (lang := witnessLowering) rhoBack ⟨1⟩ vY.id ∧
    ¬ ∃ qNext, linLoopRV.metaView.Transfer (language := r2Language) backEdgeRV qBack' qNext false := by
  let vFirst : SSAValue EarlyTy witnessU8Ty := ⟨10⟩
  let vY : SSAValue EarlyTy witnessLinTy := ⟨11⟩
  let vW : SSAValue EarlyTy witnessLinTy := ⟨13⟩
  let rhoBack : Rho EarlyTy witnessLowering.literal :=
    fun p =>
      if p = ⟨0⟩ then some ⟨witnessLinTy, .value vY⟩
      else if p = ⟨2⟩ then some ⟨witnessU8Ty, .value vFirst⟩
      else if p = ⟨3⟩ then some ⟨witnessLinTy, .value vW⟩
      else none
  let qBack' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨2⟩, 1,
      [(⟨13⟩, .other witnessLinDecl), (⟨10⟩, .scalar (.int .u8 1)), (⟨11⟩, .other witnessLinDecl)], [],
      [⟨13⟩, ⟨10⟩, ⟨11⟩], [⟨13⟩, ⟨10⟩, ⟨11⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let backEdgeRV : CFGEdge (Sigma (MemoryRead EarlyTy witnessLowering.literal)) :=
    ⟨⟨1⟩, [⟨witnessU8Ty, .literal ⟨[0]⟩⟩, ⟨witnessLinTy, .move ⟨⟨⟨13⟩, []⟩, .virtual⟩⟩]⟩
  refine ⟨?_, ?_⟩
  · intro hNI
    exact hNI.apply ⟨0⟩ _ (by decide) rfl rfl
  · rintro ⟨qNext, values, afterRead, blk, hRead, hBlk, _, hPO⟩
    let qAfterR : MemoryRegisters r2Language witnessProfile :=
      { qBack' with
        initialized := [⟨10⟩, ⟨11⟩]
        virtualValues := [(⟨10⟩, .scalar (.int .u8 1)), (⟨11⟩, .other witnessLinDecl)] }
    have hReadEq : linLoopRV.metaView.readOperands (language := r2Language) backEdgeRV.arguments qBack' =
        some ([.scalar (.int .u8 0), .other witnessLinDecl], qAfterR) := by
      with_unfolding_all rfl
    rw [hReadEq] at hRead
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hRead)
    have hBlkEq : linLoopRV.metaView.blockAt (language := r2Language) { qBack' with block := ⟨1⟩ } =
        some ⟨⟨1⟩, [⟨witnessU8Ty, ⟨⟨⟨10⟩, []⟩, .virtual⟩⟩, ⟨witnessLinTy, ⟨⟨⟨11⟩, []⟩, .virtual⟩⟩],
          [], .jump ⟨⟨2⟩, []⟩, []⟩ := by
      with_unfolding_all rfl
    dsimp only [backEdgeRV] at hBlk
    rw [hBlkEq] at hBlk
    obtain rfl := Option.some.inj hBlk
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte] at hPO
    obtain ⟨started, _, hBeg1, hWr1, hRest⟩ := WriteParams.cons_inv hPO
    obtain ⟨started₁, _, hBeg2, hWr2, _⟩ := WriteParams.cons_inv hRest
    have hSt1 : started = { qAfterR with block := ⟨1⟩, instruction := 0 } := by
      have h := hBeg1
      split at h
      · simpa using h
      · rename_i hn; exact absurd (by with_unfolding_all decide) hn
    subst hSt1
    have hW1 := hWr1.2.2.1
    have hW1Eq : linLoopRV.metaView.writeValue (language := r2Language)
        { qAfterR with block := ⟨1⟩, instruction := 0 }
        (ty := witnessU8Ty) ⟨⟨⟨10⟩, []⟩, .virtual⟩ (.scalar (.int .u8 0)) =
        some { qAfterR with
          block := ⟨1⟩, instruction := 0
          virtualValues := [(⟨10⟩, .scalar (.int .u8 0)), (⟨11⟩, .other witnessLinDecl)] } := by
      with_unfolding_all rfl
    rw [hW1Eq] at hW1
    obtain rfl := Option.some.inj hW1
    have hSt2 : started₁ = { qAfterR with
        block := ⟨1⟩, instruction := 0
        virtualValues := [(⟨10⟩, .scalar (.int .u8 0)), (⟨11⟩, .other witnessLinDecl)] } := by
      have h := hBeg2
      split at h
      · simpa using h
      · rename_i hn; exact absurd (by with_unfolding_all decide) hn
    subst hSt2
    have hCopy11 := hWr2.1.2 (by with_unfolding_all rfl)
    cases hCopy11


end Round2Witnesses

/-! ## Concrete op progress instance -/

section ProgressWitness

/-- **Concrete instance of `op_with_loads_progress`** on the Round-2 mixed witness (a
virtual Copy argument, a materialized Copy argument loaded into a register, a literal, and a
materialized linear argument loaded and moved, defining an immutable linear destination):
the `Memory` `.op` step obtained in `concrete_op_with_loads_immutable_linear_dest` is matched by
a `RegView` run of the load prefix and the `.op`, related by `R` to a `Memory` `.op` step. -/
theorem concrete_op_with_loads_progress :
    let v0 : SSAValue EarlyTy witnessU8Ty := ⟨6⟩
    let v1 : SSAValue EarlyTy witnessU8Ty := ⟨7⟩
    let v2 : SSAValue EarlyTy witnessLinTy := ⟨8⟩
    let v3 : SSAValue EarlyTy witnessLinTy := ⟨9⟩
    let rho0 : Rho EarlyTy witnessLowering.literal :=
      fun p => if p = ⟨1⟩ then some ⟨witnessU8Ty, .value v0⟩ else none
    let q0 : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0,
        [(⟨1⟩, .scalar (.int .u8 10))], [],
        [⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩], [⟨1⟩, ⟨2⟩, ⟨3⟩],
        [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let q0' : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0,
        [(⟨10⟩, .scalar (.int .u8 10))], [],
        [⟨10⟩, ⟨2⟩, ⟨3⟩], [⟨10⟩, ⟨2⟩, ⟨3⟩],
        [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let mArgs : Args (MemoryRead EarlyTy witnessLowering.literal)
        [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] :=
      .cons (.copy ⟨⟨⟨1⟩, []⟩, .virtual⟩)
        (.cons (.copy ⟨⟨⟨2⟩, []⟩, .materialized⟩)
          (.cons (.literal ⟨[30]⟩)
            (.cons (.move ⟨⟨⟨3⟩, []⟩, .materialized⟩) .nil)))
    let sArgs : Args (SSARead EarlyTy witnessLowering.literal)
        [witnessU8Ty, witnessU8Ty, witnessU8Ty, witnessLinTy] :=
      .cons (.value v0) (.cons (.value v1) (.cons (.literal ⟨[30]⟩) (.cons (.value v2) .nil)))
    let loads : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
      [.synthetic (.instOperand witnessFn ⟨0⟩ 0 1) (.load .copy v1 ⟨⟨2⟩, []⟩),
       .synthetic (.instOperand witnessFn ⟨0⟩ 0 3) (.load .move v2 ⟨⟨3⟩, []⟩)]
    ∃ qLoaded' q'',
      ExecSyntheticLoads (language := r2Language) r2MixRV r2MixBase loads q0' qLoaded' ∧
      r2MixRV.opStep (language := r2Language) qLoaded' q''
        (.located r2Origin (.op (BIR.register r2MixBase v3)
          (opcode := .named ⟨"mixToToken"⟩) () (decodeArgs r2MixBase sArgs) [] [])) false ∧
      ∃ q1,
        r2MixMem.InstructionStepWith (language := r2Language) q0 q1 false false
          (.op (ty := witnessLinTy) ⟨⟨⟨0⟩, []⟩, .virtual⟩ (opcode := .named ⟨"mixToToken"⟩) () mArgs [] []) false ∧
        R (language := r2Language) r2MixMem r2MixRV r2MixBase
          (updateRho rho0 ⟨0⟩ (some ⟨witnessLinTy, .value v3⟩)) [] [] q1 q'' ∧
        q1.effects = q''.effects := by
  intro v0 v1 v2 v3 rho0 q0 q0' mArgs sArgs loads
  obtain ⟨-, -, -, -, -, q1, -, -, hMem, -, hR0, hWF, hRen, hReady, hNI⟩ :=
    concrete_op_with_loads_immutable_linear_dest
  have hZeroNV : ∀ (mem' : Memory witnessLowering witnessProfile) (q : MemoryRegisters r2Language witnessProfile),
      mem'.classAt witnessFn ⟨2⟩ = some .materialized → mem'.classAt witnessFn ⟨3⟩ = some .materialized →
      q.frame = witnessFn →
      q.zeroValues = [(⟨2⟩, .scalar (.int .u8 20)), (⟨3⟩, .other witnessLinDecl)] →
      ∀ root val, (root, val) ∈ q.zeroValues → mem'.classAt q.frame root ≠ some .virtual := by
    intro mem' q h2 h3 hF hZ root val hm
    rw [hZ] at hm
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hm
    rw [hF]
    rcases hm with hEq | hEq <;> (have hR := (Prod.mk.inj hEq).1; subst hR) <;> simp [h2, h3]
  have hWF0 : Memory.StateWF (language := r2Language) r2MixMem q0 :=
    Memory.StateWF.of_unaddressed (language := r2Language) (by decide) (by decide) (by decide)
      (fun _ h => nomatch h) (fun _ h => nomatch h) (hZeroNV _ _ rfl rfl rfl rfl) rfl rfl rfl .empty
  have hWF0' : Memory.StateWF (language := r2Language) r2MixRV.metaView q0' :=
    Memory.StateWF.of_unaddressed (language := r2Language) (by decide) (by decide) (by decide)
      (fun _ h => nomatch h) (fun _ h => nomatch h) (hZeroNV _ _ rfl rfl rfl rfl) rfl rfl rfl .empty
  exact op_with_loads_progress (language := r2Language) (lang := witnessLowering) (orig := r2Origin)
    (addrs := []) r2Language_preservesOwnIdsBounded (fun _ _ _ _ _ _ => rfl) (fun _ _ _ _ _ _ => rfl)
    r2MixCompat hR0 hWF0 hWF0' hWF hRen hReady
    (fun _ h => nomatch h) rfl rfl (by decide) (readArgs_writePerm fun h => absurd h (by decide)) rfl hNI hMem

end ProgressWitness


section SelfMove

/-! ## Witness: the self-move of an immutable linear root -/

/-- **The self-move `x := move x` (rd21 task 1).** An immutable (`mutableLocals = []`) linear
virtual root `⟨3⟩`, initialized and holding `v_y`, is bound to its own move. The before-read
permission fails (`⟨3⟩` is initialized and not mutable), yet the step is accepted: the read
un-initializes `⟨3⟩` (`virtual_move_uninit`), so the after-read permission holds and `Memory`
writes `⟨3⟩` fresh. The register view takes zero steps, and `R` relates the result to the unchanged
register state with `⟨3⟩` still renamed to `v_y`. -/
theorem concrete_zero_linear_self_move_step :
    let vY : SSAValue EarlyTy witnessLinTy := ⟨8⟩
    let rho0 : Rho EarlyTy witnessLowering.literal :=
      fun p => if p = ⟨3⟩ then some ⟨witnessLinTy, .value vY⟩ else none
    let mem : Memory witnessLowering witnessProfile := {
      r2MixMem with
      layouts := [(witnessFn, [])]
      storage := [(witnessFn, [(⟨0⟩, .virtual), (⟨3⟩, .virtual)])] }
    let rv : SpikeRegView witnessLowering witnessProfile := r2MixRV
    let q0 : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨3⟩, .other witnessLinDecl)], [], [⟨0⟩, ⟨3⟩], [⟨3⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let q0' : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨12⟩, .other witnessLinDecl)], [], [⟨12⟩], [⟨12⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    (⟨3⟩ ∈ q0.initialized ∧ ((AList.lookup mem.mutableLocals q0.frame).getD []).contains ⟨3⟩ = false) ∧
    ∃ q1,
      mem.InstructionStepWith (language := r2Language) q0 q1 false false
        (.bind (ty := witnessLinTy) ⟨⟨⟨3⟩, []⟩, .virtual⟩ (.move ⟨⟨⟨3⟩, []⟩, .virtual⟩)) false ∧
      R (language := r2Language) mem rv r2MixBase
        (updateRho (updateRho rho0 ⟨3⟩ none) ⟨3⟩ (some ⟨witnessLinTy, .value vY⟩))
        [] [] q1 q0' := by
  let vY : SSAValue EarlyTy witnessLinTy := ⟨8⟩
  let rho0 : Rho EarlyTy witnessLowering.literal :=
    fun p => if p = ⟨3⟩ then some ⟨witnessLinTy, .value vY⟩ else none
  let mem : Memory witnessLowering witnessProfile := {
    r2MixMem with
    layouts := [(witnessFn, [])]
    storage := [(witnessFn, [(⟨0⟩, .virtual), (⟨3⟩, .virtual)])] }
  let q0 : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨3⟩, .other witnessLinDecl)], [], [⟨0⟩, ⟨3⟩], [⟨3⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let q0' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨12⟩, .other witnessLinDecl)], [], [⟨12⟩], [⟨12⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  have hWF0 : mem.StateWF (language := r2Language) q0 :=
    Memory.StateWF.of_unaddressed (language := r2Language) (by decide) (by decide) (by decide)
      (fun _ h => nomatch h) (fun _ h => nomatch h) (fun _ _ h => nomatch h) rfl rfl rfl .empty
  have hR0 : R (language := r2Language) mem r2MixRV r2MixBase rho0 [] [] q0 q0' :=
    R.of_checkpoint {
      frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
      addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
      effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
      matLiveAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 3 => cases hp | 1 | 2 => cases hp | n + 4 => cases hp
      matInitAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 3 => cases hp | 1 | 2 => cases hp | n + 4 => cases hp
      regLiveValid := fun p hp => by
        have hEq := List.mem_singleton.mp hp; subst hEq; exact Or.inr ⟨by decide, rfl⟩
      virtAgree := fun x xTy hx hTy hxInit hTrk => by
        have hEq := List.mem_singleton.mp hxInit; subst hEq
        have hEqTy : witnessLinTy = xTy := Option.some.inj hTy; subst hEqTy
        exact ⟨.value vY, rfl, rfl, List.mem_cons_self, List.mem_cons_self, rfl⟩
      pendingAgree := fun _ h => nomatch h
      pendingNodup := List.nodup_nil
      pendingDisjointRho := fun _ h => nomatch h
      linearOwned := fun w wTy hwTy hwLin hwInit => by
        have hEq := List.mem_singleton.mp hwInit
        have hw2 : w = 8 := by have := PlaceId.mk.inj hEq; rw [r2MixBase_eq] at this; omega
        subst hw2
        have hEqTy : witnessLinTy = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨3⟩, rfl, rfl, List.mem_cons_self, rfl⟩
      linearRhoUnique := fun x z _ _ _ _ _ _ _ _ _ _ _ _ hxR hzR _ => by
        by_cases h3 : x = ⟨3⟩ <;> by_cases h3' : z = ⟨3⟩
        · exact h3.trans h3'.symm
        · simp [rho0, h3'] at hzR
        · simp [rho0, h3] at hxR
        · simp [rho0, h3] at hxR }
  obtain ⟨q1, hStep, hR1, _⟩ :=
    bind_virtual_zero_simulates (language := r2Language) (lang := witnessLowering)
      (fn := witnessFn) (blk := ⟨0⟩) (instIdx := 0) (x := ⟨3⟩) (loads := []) (pending := [])
      (mem := mem) (q := q0) (q' := q0')
      (fun _ _ _ _ _ _ => rfl) hWF0
      hR0 trivial (.virtualMove ⟨3⟩ (.value vY) rfl)
      ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, .other witnessLinDecl, rfl⟩
      rfl rfl (by decide) (fun _ _ h hIn => absurd hIn (virtual_move_uninit hWF0 h))
  exact ⟨⟨by decide, rfl⟩, q1, hStep, hR1⟩


end SelfMove

end Concrete.Memory.SSARenamingSpike
