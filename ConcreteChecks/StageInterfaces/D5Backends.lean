import ConcreteChecks.StageInterfaces.BackendFixtures
import ConcreteChecks.StageInterfaces.SSAFixtures
import Concrete.Memory
import Concrete.Backend.ValidateEmit
import Concrete.BIR.Build
import Concrete.Validation.RegisterFormation
import Concrete.Backend.EmitLLVM
import Concrete.Interfaces.Contracts

/-!
# D5 production backend witnesses, width-policy controls (`ISS-0115`/`ISS-0117`), and mutants

Standalone controls on the fixed Slice 0 instance (`slice0`, `sliceLanguage slice0`,
`sliceLoweringLanguage slice0`) exercising the final BIR emitter stages and their success and refusal contracts:

1. **Universal registered validation and soundness on fixed `slice0`**:
   - final emitter stage validation across LCB and LLVM profiles;
   - unconditional validation and trust on LCB (`.kind = .directProof`);
   - conditional trust on LLVM under `P_print`
     (`.kind = .namedPremise "P_print"`).
2. **Reachable whole-program witnesses**:
   - straight-line `return 42` on LCB (`EmitsLCB`, `validateJob`, observes exit 42 in both
     `BIR.Execution` and `LCBInput.Execution`) and LLVM (`LLVMMetadataMatches`, `LauncherMatches`,
     `ComponentOwnsSymbols`, distinct `x86_64Linux` vs `aarch64Macos` component and launcher headers);
   - two-result `u8` `addWithOverflow`:
     - `20 + 22` → exit 42 on LCB (`LCBEncoding` + `LCBInput.Execution`) and LLVM
       (`@llvm.uadd.with.overflow.i8` declaration + `LLVMMetadataMatches`);
     - `255 + 1` → trap 134 with exact stderr `concrete: trap: overflow at src/main.con:1:1 (site 0)\n`
       on LCB (`LCBEncoding` + `LCBInput.Execution`) and LLVM (`launcherItems`);
   - **`ISS-0117` width-policy contrast**: well-formed `u32` arithmetic accepted by LLVM
     (`LLVMMetadataMatches`) and refused by LCB with `.unsupportedFeature` citing
     `BackendPolicy.intWidthRule` (`IntWidthSupported@1`), paired with passing LCB controls for
     `u8`, `i8`, `u16`, and `i16`;
   - entry zero-slot self-loop (trampoline block 0 inserted, diverges in both `BIR.Execution`
     and `LCBInput.Execution`);
   - same-target parameterized branch (split block inserted, observes exit 42 on `true` and
     exit 7 on `false` in `LCBInput.Execution`);
   - unreachable helper function containing a `.call` (`requiresLCBLinking = false`,
     `additionalJobs` gets validated `concrete_fn_0`, `EmitsLCB`);
   - LCB refusal precedence:
     - `requiresLCBLinking = true` beats `firstUnsupported` (`.lcbLinkingUnavailable`);
     - `.load` refused with `BackendPolicy.storageFormRule` (`StorageFormSupported@1`);
     - Case 4 `.invalidLCBJob` on a 9-parameter well-formed entry BIR where `EmitLCB.emitBIRUnvalidated`
       succeeds with `LCBEncoding` and `validateJobs` rejects `parameters > 8`.
3. **Eleven rejected wrong-compiler mutants**, proving `¬ mutant.Validated` on the final stages
   (and refusal-cause rejection on fixed `slice0`) across both LCB and LLVM profiles.
-/

namespace StageInterfaceControls.D5Backends

open StageInterfaceControls (backendControlPasses backendControlPassesWithEmit)
open Concrete.Backend
open Concrete.Backend.LCBWordLemmas
open Concrete.Backend.ValidateEmit
open Concrete.Contracts ConcreteSpec.Transition
open Concrete.Interfaces
open ConcreteSpec Core Core.SourcePathSpan StageInterface
open LeanCompilerBackend.Verified

private abbrev s0Lang : CoreLanguage := sliceLanguage slice0
private abbrev s0Low : LoweringLanguage s0Lang.operands.Ty := sliceLoweringLanguage slice0
private abbrev u8Ty : s0Lang.operands.Ty := s0Low.intTy .u8

private def mainFn : FnId := ⟨⟨⟨⟨"d5"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by decide⟩, ⟨"main"⟩⟩
private def helperFn : FnId := ⟨⟨⟨⟨"d5"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by decide⟩, ⟨"helper"⟩⟩

private theorem helperFn_ne_mainFn : helperFn ≠ mainFn := by
  intro h
  have hn := congrArg (fun f => f.name.text) h
  exact (show "helper" ≠ "main" from by decide) hn

private abbrev lcbLinux : Profile := ⟨.lcb, .x86_64Linux, 16, 4096, 1000000⟩
private abbrev lcbMac : Profile := ⟨.lcb, .aarch64Macos, 16, 4096, 1000000⟩
private abbrev llvmLinux : Profile := ⟨.llvm, .x86_64Linux, 16, 4096, 1000000⟩
private abbrev llvmMac : Profile := ⟨.llvm, .aarch64Macos, 16, 4096, 1000000⟩

private def span0 : FileSpan := ⟨⟨0⟩, 0, 1, 1, 1⟩
private def orig0 : Origin := ⟨⟨0⟩, span0, ⟨.function mainFn, ⟨[]⟩⟩⟩
private def origHelper : Origin := ⟨⟨1⟩, span0, ⟨.function helperFn, ⟨[]⟩⟩⟩

private def expectedTrapSite : DiagnosticSite :=
  ⟨⟨0⟩, ⟨mainSourcePath.render.text, 1, 1⟩⟩

private def expectedOverflowLine : String :=
  s!"concrete: trap: overflow at {mainSourcePath.render.text}:1:1 (site 0)\n"

private theorem runtimeSite_orig0 : runtimeSite tabProject orig0 = some expectedTrapSite := rfl

private theorem renderTrapLine_overflow0 :
    ConcreteSpec.Transition.renderTrapLine .overflow expectedTrapSite = expectedOverflowLine := rfl

private def dummyRule : RuleId := ⟨`StageInterfaceControls.D5Backends.unused, 1⟩

theorem d5_emit_validated_lcbLinux : (registry (backendControlPasses lcbLinux)).emit.Validated :=
  emit_validated (backendControlPasses lcbLinux) rfl

theorem d5_emit_validated_lcbMac : (registry (backendControlPasses lcbMac)).emit.Validated :=
  emit_validated (backendControlPasses lcbMac) rfl

theorem d5_emit_validated_llvmLinux : (registry (backendControlPasses llvmLinux)).emit.Validated :=
  emit_llvm_validated (backendControlPasses llvmLinux) rfl

theorem d5_emit_validated_llvmMac : (registry (backendControlPasses llvmMac)).emit.Validated :=
  emit_llvm_validated (backendControlPasses llvmMac) rfl

theorem d5_emit_sound_lcbLinux :
    (registry (backendControlPasses lcbLinux)).emit.kind = .directProof ∧
    Stage.Sound (backendControlPasses lcbLinux) .emit :=
  ⟨rfl, emit_sound_lcb (backendControlPasses lcbLinux) rfl rfl⟩

theorem d5_emit_sound_llvmMac
    (hPrint : ∀ (bir : BIR s0Low llvmMac) (output : LLVMInput llvmMac),
      BIR.WF (language := s0Lang) bir →
      EmitLLVM.emitBIR (language := s0Lang) bir = .ok output →
      bir.P_print (language := s0Lang) output) :
    (registry (backendControlPasses llvmMac)).emit.kind = .namedPremise "P_print" ∧
    Stage.Sound (backendControlPasses llvmMac) .emit :=
  ⟨rfl, emit_sound_llvm_of_print (backendControlPasses llvmMac) rfl
    (fun bir output hWF _ hEmit => hPrint bir output hWF hEmit)⟩

/-! ### Shared Slice 0 BIR fixtures -/

private def checkedAddBody (a b : UInt8) : List (SSAOp s0Low) :=
  [.located orig0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[a]⟩) (.literal ⟨[b]⟩))]

private def checkedAddSSA (a b : UInt8) (profile : Profile) : SSA s0Low profile :=
  ⟨tabProject, mainFn, [(mainFn, ⟨[], some u8Ty⟩)],
    [(mainFn, [], ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], checkedAddBody a b, .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩,
      ⟨⟨1⟩, [], [], .trap .overflow orig0, []⟩,
      ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩]⟩)], [], [], []⟩

private def checkedAddBIR (a b : UInt8) (profile : Profile) : BIR s0Low profile :=
  ⟨tabProject, mainFn, [(mainFn, ⟨[], some u8Ty⟩)],
    [(mainFn, [], ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], checkedAddBody a b, .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, []⟩, []⟩,
      ⟨⟨1⟩, [], [], .trap ⟨0⟩, []⟩,
      ⟨⟨2⟩, [], [], .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩]⟩)], [], #[⟨.overflow, orig0⟩], [], []⟩

private def intLitBytes (t : Core.IntTy) (n : UInt8) : List UInt8 :=
  n :: List.replicate (t.byteSize - 1) 0

private def widthArithBody (t : Core.IntTy) : List (SSAOp s0Low) :=
  let ty := s0Low.intTy t
  let lhs : SSARead EarlyTy s0Low.literal ty := .literal ⟨intLitBytes t 1⟩
  let rhs : SSARead EarlyTy s0Low.literal ty := .literal ⟨intLitBytes t 2⟩
  [.located orig0 (.op (opcode := .arithmetic (.wrapping .add)) (types := [ty, ty]) (ty := ty)
    (.reg ⟨0⟩) () (.cons lhs (.cons rhs .nil)))]

private def widthArithSSA (t : Core.IntTy) (profile : Profile) : SSA s0Low profile :=
  ⟨tabProject, mainFn, [(mainFn, ⟨[], some u8Ty⟩)],
    [(mainFn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], widthArithBody t, .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩]⟩)],
    [], [], []⟩

private def widthArithBIR (t : Core.IntTy) (profile : Profile) : BIR s0Low profile :=
  ⟨tabProject, mainFn, [(mainFn, ⟨[], some u8Ty⟩)],
    [(mainFn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], widthArithBody t, .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩]⟩)],
    [], #[], [], []⟩

private def entryLoopSSA : SSA s0Low lcbLinux :=
  ⟨tabProject, mainFn, [(mainFn, ⟨[], some u8Ty⟩)],
    [(mainFn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩]⟩)], [], [], []⟩

private def entryLoopBIR : BIR s0Low lcbLinux :=
  (Concrete.BIR.Build.build entryLoopSSA).toOption.get (by with_unfolding_all rfl)

private def sameTargetBranchSSA (flag : Bool) : SSA s0Low lcbLinux :=
  let aByte : UInt8 := if flag then 255 else 0
  let blk0 : SSABlock s0Low :=
    ⟨⟨0⟩, [],
      [.located orig0 (.addWithOverflow .u8 (.reg ⟨1⟩) (.reg ⟨2⟩) (.literal ⟨[aByte]⟩) (.literal ⟨[1]⟩))],
      .branch (.value ⟨2⟩) ⟨⟨1⟩, [⟨u8Ty, .literal ⟨[42]⟩⟩]⟩ ⟨⟨1⟩, [⟨u8Ty, .literal ⟨[7]⟩⟩]⟩, []⟩
  let blk1 : SSABlock s0Low :=
    ⟨⟨1⟩, [⟨u8Ty, ⟨0⟩⟩], [], .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
  ⟨tabProject, mainFn, [(mainFn, ⟨[], some u8Ty⟩)],
    [(mainFn, [], ⟨⟨0⟩, #[blk0, blk1]⟩)], [], [], []⟩

private def sameTargetBranchBIR (flag : Bool) : BIR s0Low lcbLinux :=
  (Concrete.BIR.Build.build (sameTargetBranchSSA flag)).toOption.get (by cases flag <;> with_unfolding_all rfl)

private def linkingAndU32BIR : BIR s0Low lcbLinux :=
  let mainBlk : EmitLCB.BIRBlock s0Low :=
    ⟨⟨0⟩, [], widthArithBody .u32 ++ [.located orig0 (.call helperFn (some ⟨u8Ty, .reg ⟨1⟩⟩) [])],
      .ret (some ⟨u8Ty, .value ⟨1⟩⟩), []⟩
  let helperBlk : EmitLCB.BIRBlock s0Low :=
    ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), []⟩
  ⟨tabProject, mainFn,
    [(mainFn, ⟨[], some u8Ty⟩), (helperFn, ⟨[], some u8Ty⟩)],
    [(mainFn, [], ⟨⟨0⟩, #[mainBlk]⟩), (helperFn, [], ⟨⟨0⟩, #[helperBlk]⟩)],
    [], #[], [], []⟩

private def loadBIR : BIR s0Low lcbLinux :=
  let blk : EmitLCB.BIRBlock s0Low :=
    ⟨⟨0⟩, [], [.synthetic (.entryPrologue mainFn) (.load (ty := u8Ty) .copy ⟨0⟩ ⟨⟨0⟩, []⟩)],
      .ret (some ⟨u8Ty, .value ⟨0⟩⟩), []⟩
  ⟨tabProject, mainFn, [(mainFn, ⟨[], some u8Ty⟩)],
    [(mainFn, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[blk]⟩)],
    [(mainFn, [(⟨0⟩, ⟨1, 1, .nil⟩)])], #[], [], []⟩

private def nineParamSSA : SSA s0Low lcbLinux :=
  let params : List (Sigma (SSAValue s0Lang.operands.Ty)) :=
    (List.range 9).map fun n => ⟨u8Ty, ⟨n⟩⟩
  ⟨tabProject, mainFn, [(mainFn, ⟨List.replicate 9 u8Ty, some u8Ty⟩)],
    [(mainFn, [], ⟨⟨0⟩, #[⟨⟨0⟩, params, [], .ret (some ⟨u8Ty, .literal ⟨[0]⟩⟩), [orig0]⟩]⟩)], [], [], []⟩

private def nineParamBIR : BIR s0Low lcbLinux :=
  (Concrete.BIR.Build.build nineParamSSA).toOption.get (by with_unfolding_all rfl)

/-! ### Standalone `validateJob`, LLVM header, runtime-bytes, and constructive LCB step helpers -/

private def retBody (n : Int) : Source.Function :=
  { resultWidth := .word
    parameters := #[]
    valueWidths := #[]
    blocks := #[{ phis := #[]
                  instructions := #[]
                  terminator := .ret (.literal (.word (BitVec.ofInt 32 n))) }] }

private theorem validateJob_ret42 : validateJob (LCBJob.lcbFunctionJob (retBody 42)) = .ok () := by
  unfold validateJob validateJobWithWork LCBJob.lcbFunctionJob LCBJob.bodySymbol
  dsimp only
  simp only [bne_self_eq_false]
  with_unfolding_all rfl

private theorem validateJob_ret43 : validateJob (LCBJob.lcbFunctionJob (retBody 43)) = .ok () := by
  unfold validateJob validateJobWithWork LCBJob.lcbFunctionJob LCBJob.bodySymbol
  dsimp only
  simp only [bne_self_eq_false]
  with_unfolding_all rfl

private theorem validateJob_ret134 : validateJob (LCBJob.lcbFunctionJob (retBody 134)) = .ok () := by
  unfold validateJob validateJobWithWork LCBJob.lcbFunctionJob LCBJob.bodySymbol
  dsimp only
  simp only [bne_self_eq_false]
  with_unfolding_all rfl

private theorem validateJob_dupHelper :
    validateJob { EmitLCB.helperJob 0 with
      code := { (EmitLCB.helperJob 0).code with symbol := LCBJob.bodySymbol } } = .ok () := by
  unfold validateJob validateJobWithWork EmitLCB.helperJob LCBJob.bodySymbol
  dsimp only
  simp only [bne_self_eq_false]
  with_unfolding_all rfl

private theorem validateJob_nineParam_err :
    validateJob (LCBJob.lcbFunctionJob
      { resultWidth := .word
        parameters := Array.replicate 9 .word
        valueWidths := Array.replicate 9 .word
        blocks := #[{ phis := #[]
                      instructions := #[]
                      terminator := .ret (.literal (.word (BitVec.ofInt 32 0))) }] }) =
      .error (.admission (.resourceLimit "parameters" 9 8)) := by
  unfold validateJob validateJobWithWork LCBJob.lcbFunctionJob LCBJob.bodySymbol
  dsimp only
  simp only [bne_self_eq_false]
  with_unfolding_all rfl

private theorem prefixByte (head tail : String) (idx : Nat) (h : idx < head.toUTF8.data.size) :
    (head ++ tail).toUTF8.data[idx]? = head.toUTF8.data[idx]? := by
  change (head.toUTF8 ++ tail.toUTF8).data[idx]? = _
  rw [ByteArray.data_append, Array.getElem?_append_left h]

private theorem suffixByte (head tail : String) (idx : Nat) (h : head.toUTF8.data.size ≤ idx) :
    (head ++ tail).toUTF8.data[idx]? = tail.toUTF8.data[idx - head.toUTF8.data.size]? := by
  change (head.toUTF8 ++ tail.toUTF8).data[idx]? = _
  rw [ByteArray.data_append, Array.getElem?_append_right h]

private theorem llvm_linux_ne_mac_bytesAt (in₁ : LLVMInput llvmLinux) (in₂ : LLVMInput llvmMac)
    (role : LLVMRole) : in₁.bytesAt role ≠ in₂.bytesAt role := by
  intro heq
  have hPrefSz : ("target datalayout = \"").toUTF8.data.size = 21 := by decide
  have h1 : 25 < ("target datalayout = \"" ++ llvmLinux.llvmDataLayout).toUTF8.data.size := by
    change 25 < (("target datalayout = \"").toUTF8 ++ llvmLinux.llvmDataLayout.toUTF8).data.size
    rw [ByteArray.data_append, Array.size_append, hPrefSz]
    have : 4 < llvmLinux.llvmDataLayout.toUTF8.data.size := by decide
    omega
  have h2 : 25 < ("target datalayout = \"" ++ llvmMac.llvmDataLayout).toUTF8.data.size := by
    change 25 < (("target datalayout = \"").toUTF8 ++ llvmMac.llvmDataLayout.toUTF8).data.size
    rw [ByteArray.data_append, Array.size_append, hPrefSz]
    have : 4 < llvmMac.llvmDataLayout.toUTF8.data.size := by decide
    omega
  have hPre : ∀ (a b c d e : String), 25 < a.toUTF8.data.size →
      (((((a ++ b) ++ c) ++ d) ++ e).toUTF8).data[25]? = a.toUTF8.data[25]? := by
    intro a b c d e ha
    have hSz1 : 25 < (a ++ b).toUTF8.data.size := by
      change 25 < (a.toUTF8 ++ b.toUTF8).data.size; rw [ByteArray.data_append, Array.size_append]; omega
    have hSz2 : 25 < ((a ++ b) ++ c).toUTF8.data.size := by
      change 25 < ((a ++ b).toUTF8 ++ c.toUTF8).data.size; rw [ByteArray.data_append, Array.size_append]; omega
    have hSz3 : 25 < (((a ++ b) ++ c) ++ d).toUTF8.data.size := by
      change 25 < (((a ++ b) ++ c).toUTF8 ++ d.toUTF8).data.size; rw [ByteArray.data_append, Array.size_append]; omega
    rw [prefixByte _ e 25 hSz3, prefixByte _ d 25 hSz2, prefixByte _ c 25 hSz1, prefixByte _ b 25 ha]
  have hb := congrArg (fun ba => ba.data[25]?) heq
  unfold LLVMInput.bytesAt at hb
  dsimp only [toString] at hb
  rw [hPre _ _ _ _ _ h1, hPre _ _ _ _ _ h2] at hb
  rw [suffixByte _ _ 25 (by omega), suffixByte _ _ 25 (by omega), hPrefSz] at hb
  exact (show llvmLinux.llvmDataLayout.toUTF8.data[4]? ≠ llvmMac.llvmDataLayout.toUTF8.data[4]? by decide) hb

private theorem runtimeBytes_nil_size_ne_zero : (EmitLCB.runtimeBytes []).size ≠ 0 := by
  unfold EmitLCB.runtimeBytes Runtime.qbeDiagnostics
  dsimp only
  change (_ ++ "}\n").toUTF8.size ≠ 0
  change (_ ++ ("}\n").toUTF8).size ≠ 0
  rw [ByteArray.size_append]
  have h2 : ("}\n").toUTF8.size = 2 := by decide
  omega

private theorem sourceSteps_to_lcbSteps {E : Type} {profile : Profile}
    (project : Project) (out : LCBInput profile) :
    ∀ {k : Nat} {s s' : Source.State}, Source.Steps out.body k s s' →
      Steps ((LCBInput.Execution E project).step out) (some s) (some s')
  | _, _, _, .zero _ => .nil _
  | _, _, _, .succ h1 hRest => .cons ⟨_, _, rfl, rfl, h1⟩ (sourceSteps_to_lcbSteps project out hRest)

private theorem lcb_observes_of_steps {E : Type} {profile : Profile}
    (project : Project) (out : LCBInput profile) {k : Nat} {s0 sEnd : Source.State}
    {w : BitVec 32} {obs : ConcreteSpec.Transition.Observation}
    (hInit : Source.initial out.body #[] = .ok s0)
    (hSteps : Source.Steps out.body k s0 sEnd)
    (hRet : Source.step out.body sEnd = .ok (.returned (.word w)))
    (hRes : (if w.toNat < 256 then some (.returned (UInt8.ofNat w.toNat) ByteArray.empty)
             else do
               let entry ← out.sites[w.toNat - 256]?
               let site ← runtimeSite project entry.origin
               pure (.trapped 134 entry.kind site (ConcreteSpec.Transition.renderTrapLine entry.kind site).toUTF8)) = some obs) :
    (LCBInput.Execution E project).observes out obs := by
  refine ⟨some sEnd, ⟨some s0, ?_, sourceSteps_to_lcbSteps project out hSteps⟩, ?_⟩
  · change some s0 = (Source.initial out.body #[]).toOption
    rw [hInit]; rfl
  · change (match Source.step out.body sEnd with | .ok (.returned v) => _ | _ => none) = some obs
    rw [hRet]
    with_unfolding_all exact hRes

private theorem lcb_observes_u8 {E : Type} {profile : Profile}
    (project : Project) (out : LCBInput profile) {k : Nat} {s0 sEnd : Source.State}
    {n : Int} (hn : Core.IntTy.u8.InRange n)
    (hInit : Source.initial out.body #[] = .ok s0)
    (hSteps : Source.Steps out.body k s0 sEnd)
    (hRet : Source.step out.body sEnd = .ok (.returned (word n))) :
    (LCBInput.Execution E project).observes out (.returned (UInt8.ofNat n.toNat) ByteArray.empty) := by
  refine lcb_observes_of_steps project out hInit hSteps hRet ?_
  have hLt : (wordBits n).toNat < 256 := u8_wordBits_lt hn
  have hEq : (wordBits n).toNat = n.toNat := u8_wordBits_toNat hn
  rw [ite_eq_left hLt, hEq]

private theorem lcb_observes_trap {E : Type} {profile : Profile}
    (project : Project) (out : LCBInput profile) {k : Nat} {s0 sEnd : Source.State}
    {slot : Nat} {entry : TrapEntry} {site : DiagnosticSite}
    (hSlot : slot < LCBWordLemmas.trapCapacity)
    (hInit : Source.initial out.body #[] = .ok s0)
    (hSteps : Source.Steps out.body k s0 sEnd)
    (hRet : Source.step out.body sEnd = .ok (.returned (trapWord slot)))
    (hSite : out.sites[slot]? = some entry)
    (hRt : runtimeSite project entry.origin = some site) :
    (LCBInput.Execution E project).observes out
      (.trapped 134 entry.kind site (ConcreteSpec.Transition.renderTrapLine entry.kind site).toUTF8) := by
  refine lcb_observes_of_steps project out hInit hSteps hRet ?_
  have hNotLt : ¬ (trapWordBits slot).toNat < 256 := trapWordBits_not_lt hSlot
  have hSub : (trapWordBits slot).toNat - 256 = slot := trapWordBits_sub hSlot
  simp only [hNotLt, ↓reduceIte, hSub, hSite, hRt, bind, Option.bind, pure]

private theorem transfer_one_phi {f : Source.Function} {pred target : Source.BlockId}
    {tb : Source.Block} {phi : Source.Phi} {opnd : Source.Operand} {v : Source.Value}
    {env env' : Source.Environment}
    (hb : f.blocks[target]? = some tb)
    (hphi : tb.phis = #[phi])
    (hinc : phi.incoming.filter (·.1 == pred) = #[(pred, opnd)])
    (hrd : Source.read env phi.width opnd = .ok v)
    (hwr : Source.write f env phi.destination v = .ok env') :
    Source.transfer f pred target env = .ok ⟨target, 0, env'⟩ := by
  unfold Source.transfer
  rw [hb]
  dsimp only
  rw [hphi, ← Array.forIn_toList]
  have hSz : (#[(pred, opnd)] : Array (Source.BlockId × Source.Operand)).size = 1 := rfl
  have hGet0 : (#[(pred, opnd)] : Array (Source.BlockId × Source.Operand))[0]? = some (pred, opnd) := rfl
  simp only [List.forIn_cons, List.forIn_nil, hinc, hSz, bne_self_eq_false, Array.any_empty,
    Bool.false_or, Bool.false_eq_true, ↓reduceIte, hGet0, hrd, Array.push_empty,
    bind, Except.bind, pure, Except.pure, ← Array.forIn_toList, hwr]

/-! ### Well-formedness proofs for all Slice 0 BIR fixtures -/

private theorem checkedAddBIR_wf (a b : UInt8) (profile : Profile)
    (formed : Concrete.SSA.checkHandoff (language := s0Lang) (checkedAddSSA a b profile) = true)
    (built : Concrete.BIR.Build.build (checkedAddSSA a b profile) = .ok (checkedAddBIR a b profile)) :
    BIR.WF (language := s0Lang) (checkedAddBIR a b profile) :=
  Concrete.BIR.Build.build_wf_register built ((Concrete.SSA.checkHandoff_iff (language := s0Lang) _).mp formed)

private theorem widthArithBIR_wf (t : Core.IntTy) (profile : Profile)
    (formed : Concrete.SSA.checkHandoff (language := s0Lang) (widthArithSSA t profile) = true)
    (built : Concrete.BIR.Build.build (widthArithSSA t profile) = .ok (widthArithBIR t profile)) :
    BIR.WF (language := s0Lang) (widthArithBIR t profile) :=
  Concrete.BIR.Build.build_wf_register built ((Concrete.SSA.checkHandoff_iff (language := s0Lang) _).mp formed)

private theorem entryLoopBIR_wf : entryLoopBIR.WF (language := s0Lang) :=
  Concrete.BIR.Build.build_wf_register (ssa := entryLoopSSA) rfl
    ((Concrete.SSA.checkHandoff_iff (language := s0Lang) _).mp (by decide +kernel))

private theorem sameTargetBranchBIR_wf (flag : Bool) : (sameTargetBranchBIR flag).WF (language := s0Lang) := by
  cases flag <;> exact Concrete.BIR.Build.build_wf_register (ssa := sameTargetBranchSSA _) rfl
    ((Concrete.SSA.checkHandoff_iff (language := s0Lang) _).mp (by decide +kernel))

private theorem nineParamBIR_wf : nineParamBIR.WF (language := s0Lang) :=
  Concrete.BIR.Build.build_wf_register (ssa := nineParamSSA) rfl
    ((Concrete.SSA.checkHandoff_iff (language := s0Lang) _).mp (by decide +kernel))

/-! ### Explicit emitted LCB bodies for fast constructive execution proofs -/

private def checkedAddLCBBody (x y : Int) : Source.Function :=
  { resultWidth := .word
    parameters := #[]
    valueWidths := Array.replicate 6 .word
    blocks := #[
      { phis := #[]
        instructions := (checkedOpExpansion .add .u8 0
          (.literal (word x)) (.literal (word y))).toArray
        terminator := .branch (.local 5) 1 2 },
      { phis := #[]
        instructions := #[]
        terminator := .ret (.literal (trapWord 0)) },
      { phis := #[]
        instructions := #[]
        terminator := .ret (.local 3) }] }

private def entryLoopLCBBody : Source.Function :=
  { resultWidth := .word
    parameters := #[]
    valueWidths := #[]
    blocks := #[
      { phis := #[], instructions := #[], terminator := .jump 1 },
      { phis := #[], instructions := #[], terminator := .jump 1 }] }

private def sameTargetBranchLCBBody (x : Int) : Source.Function :=
  { resultWidth := .word
    parameters := #[]
    valueWidths := Array.replicate 7 .word
    blocks := #[
      { phis := #[]
        instructions := (checkedOpExpansion .add .u8 0
          (.literal (word x)) (.literal (word 1))).toArray
        terminator := .branch (.local 5) 1 2 },
      { phis := #[{ destination := 6, width := .word,
                    incoming := #[(0, .literal (word 42)), (2, .literal (word 7))] }]
        instructions := #[]
        terminator := .ret (.local 6) },
      { phis := #[]
        instructions := #[]
        terminator := .jump 1 }] }

private theorem retBody_observes {profile : Profile} (out : LCBInput profile)
    {n : Int} (hn : Core.IntTy.u8.InRange n) (hBody : out.body = retBody n) :
    (LCBInput.Execution s0Lang.operands.Event tabProject).observes out
      (.returned (UInt8.ofNat n.toNat) ByteArray.empty) := by
  have hInit : Source.initial out.body #[] = .ok ⟨0, 0, #[]⟩ := by
    rw [hBody]
    exact initial_no_params (f := retBody n)
      (entry := { phis := #[], instructions := #[], terminator := .ret (.literal (word n)) })
      rfl rfl rfl
  have hRet : Source.step out.body ⟨0, 0, #[]⟩ = .ok (.returned (word n)) := by
    rw [hBody]
    exact step_ret (f := retBody n) (s := ⟨0, 0, #[]⟩)
      (lb := { phis := #[], instructions := #[], terminator := .ret (.literal (word n)) })
      rfl rfl rfl (read_word_literal #[] n)
  exact lcb_observes_u8 tabProject out hn hInit (.zero _) hRet

private theorem checkedAddLCB_block0_steps {x y : Int}
    (hx : Core.IntTy.u8.InRange x) (hy : Core.IntTy.u8.InRange y) :
    ∃ u₄, Source.Steps (checkedAddLCBBody x y) 6
      ⟨0, 0, Array.replicate 6 none⟩
      ⟨0, 6,
        ((set4 (Array.replicate 6 none) 0
          (some (.word (raw .add x y)))
          (some (.word (biased .u8 (raw .add x y))))
          (some (.word (masked .u8 (biased .u8 (raw .add x y)))))
          (some (word (wrap .u8 (x + y))))).set! 4 u₄).set!
          5 (some (boolWord (decide (checked .u8 .add x y = .error .overflow))))⟩ := by
  let f := checkedAddLCBBody x y
  let lb0 : Source.Block :=
    { phis := #[]
      instructions := (checkedOpExpansion .add .u8 0
        (.literal (word x)) (.literal (word y))).toArray
      terminator := .branch (.local 5) 1 2 }
  have hq : ∀ k, k < 6 → lb0.instructions[0 + k]? =
      (checkedOpExpansion .add .u8 0 (.literal (word x)) (.literal (word y)))[k]? := by
    intro k _
    rw [Nat.zero_add]
    exact List.getElem?_toArray
  have hW : ∀ m, m < (Array.replicate 6 (none : Option Source.Value)).size →
      f.valueWidths[m]? = some .word := by
    intro m hm
    simp only [Array.size_replicate] at hm
    simp [f, checkedAddLCBBody, hm]
  exact checkedAdd_steps (f := f) (s := ⟨0, 0, Array.replicate 6 none⟩) (lb := lb0) (n := 0)
    (t := .u8) rfl hx hy rfl hq (read_word_literal _ x) (read_word_literal _ y) hW
    (by simp)

/-! ### 2. Whole-program emitter witnesses -/

private theorem registeredLCBEmitOk {bir : BIR s0Low lcbLinux} {out : LCBInput lcbLinux}
    (emitted : EmitLCB.emitBIRUnvalidated (language := s0Lang) bir = .ok out)
    (validated : EmitLCB.validateJobs out = .ok ()) :
    (registry (backendControlPasses lcbLinux)).emit.run bir = .ok out := by
  change emitGuarded (language := s0Lang) (ValidateEmit.emit (language := s0Lang)) bir = _
  rw [emitGuarded_emit_lcb]
  unfold EmitLCB.emitBIR
  rw [emitted]
  dsimp only [bind, Except.bind, Except.mapError, pure, Except.pure]
  rw [validated]
  rfl

-- Witness 2a: Two-result `u8` `addWithOverflow` (`20 + 22`) on LCB (`LCBEncoding` + exact exit 42)
-- and LLVM (`LLVMMetadataMatches` + `@llvm.uadd.with.overflow.i8` declaration).
theorem d5_witness_2a_checkedAdd_ok :
    ∃ (outLCB : LCBInput lcbLinux) (outLLVM : LLVMInput llvmMac),
      EmitLCB.emitBIRUnvalidated (language := s0Lang) (checkedAddBIR 20 22 lcbLinux) = .ok outLCB ∧
      (registry (backendControlPasses lcbLinux)).emit.run (checkedAddBIR 20 22 lcbLinux) = .ok outLCB ∧
      LCBEncoding s0Lang (checkedAddBIR 20 22 lcbLinux) outLCB ∧
      (LCBInput.Execution s0Lang.operands.Event tabProject).observes outLCB
        (.returned 42 ByteArray.empty) ∧
      (registry (backendControlPasses llvmMac)).emit.run (checkedAddBIR 20 22 llvmMac) = .ok outLLVM ∧
      LLVMMetadataMatches (checkedAddBIR 20 22 llvmMac) outLLVM ∧
      (.declare (.overflowPair .u8) (.overflow .add .u8) [.integer .u8, .integer .u8] ∈
        outLLVM.component.items) := by
  let outLCB : LCBInput lcbLinux :=
    ⟨checkedAddLCBBody 20 22, [], #[⟨.overflow, orig0⟩], EmitLCB.runtimeBytes [expectedOverflowLine]⟩
  have hOutLCB : EmitLCB.emitBIRUnvalidated (language := s0Lang) (checkedAddBIR 20 22 lcbLinux) = .ok outLCB := rfl
  have hEnc := emitBIRLCB_encoding (checkedAddBIR_wf 20 22 lcbLinux (by decide +kernel) rfl) hOutLCB
  have hLcbObs : (LCBInput.Execution s0Lang.operands.Event tabProject).observes outLCB
      (.returned 42 ByteArray.empty) := by
    have hInit : Source.initial outLCB.body #[] = .ok ⟨0, 0, Array.replicate 6 none⟩ :=
      initial_no_params (f := checkedAddLCBBody 20 22) rfl rfl rfl
    obtain ⟨u₄, hSteps6⟩ := checkedAddLCB_block0_steps (x := 20) (y := 22) (by decide) (by decide)
    let env6 := ((set4 (Array.replicate 6 none) 0
      (some (.word (raw .add 20 22)))
      (some (.word (biased .u8 (raw .add 20 22))))
      (some (.word (masked .u8 (biased .u8 (raw .add 20 22)))))
      (some (word (wrap .u8 (20 + 22))))).set! 4 u₄).set!
      5 (some (boolWord (decide (checked .u8 .add 20 22 = .error .overflow))))
    have hFlagFalse : decide (checked .u8 .add 20 22 = .error .overflow) = false := by decide
    have hWrap42 : wrap .u8 (20 + 22) = 42 := by decide
    have hEnvSz4 : (set4 (Array.replicate 6 none) 0
      (some (.word (raw .add 20 22)))
      (some (.word (biased .u8 (raw .add 20 22))))
      (some (.word (masked .u8 (biased .u8 (raw .add 20 22)))))
      (some (word (wrap .u8 (20 + 22))))).size = 6 := by
      rw [size_set4]; simp
    have hRdFlag : Source.read env6 .word (.local 5) = .ok (boolWord false) := by
      dsimp only [env6]
      rw [hFlagFalse]
      exact read_set_self (by rw [size_set!, hEnvSz4]; omega) rfl
    have hBr : Source.Step outLCB.body ⟨0, 6, env6⟩ ⟨2, 0, env6⟩ :=
      step_branch (f := checkedAddLCBBody 20 22) (s := ⟨0, 6, env6⟩) rfl rfl rfl hRdFlag
        (by
          rw [boolWord_branch]
          exact transfer_no_phis (f := checkedAddLCBBody 20 22) rfl rfl)
    have hRdRes : Source.read env6 .word (.local 3) = .ok (word 42) := by
      dsimp only [env6, set4]
      rw [read_set_other (by omega), read_set_other (by omega), hWrap42]
      exact read_set_self (by rw [size_set!, size_set!, size_set!]; simp) rfl
    have hRet : Source.step outLCB.body ⟨2, 0, env6⟩ = .ok (.returned (word 42)) :=
      step_ret (f := checkedAddLCBBody 20 22) (s := ⟨2, 0, env6⟩) rfl rfl rfl hRdRes
    exact lcb_observes_u8 tabProject outLCB (n := 42) (by decide) hInit
      (steps_append hSteps6 (.succ hBr (.zero _))) hRet
  obtain ⟨outLLVM, hOutLLVM⟩ :
      ∃ o, EmitLLVM.emitBIR (language := s0Lang) (checkedAddBIR 20 22 llvmMac) = .ok o :=
    ⟨_, rfl⟩
  have hRunLLVM : (registry (backendControlPasses llvmMac)).emit.run (checkedAddBIR 20 22 llvmMac) = .ok outLLVM := hOutLLVM
  have hDeclMem : .declare (.overflowPair .u8) (.overflow .add .u8) [.integer .u8, .integer .u8] ∈
      outLLVM.component.items := by
    cases Except.ok.inj hOutLLVM
    exact List.mem_cons_self
  exact ⟨outLCB, outLLVM, hOutLCB, registeredLCBEmitOk hOutLCB (by decide +kernel), hEnc, hLcbObs, hRunLLVM,
    EmitLLVM.emitBIR_metadataMatches hOutLLVM, hDeclMem⟩

-- Witness 2b: Overflowing `u8` `addWithOverflow` (`255 + 1`) observes trap 134 with exact stderr
-- `concrete: trap: overflow at src/main.con:1:1 (site 0)\n` on LCB and exact `launcherItems` on LLVM.
theorem d5_witness_2b_checkedAdd_overflow_trap :
    ∃ (outLCB : LCBInput lcbLinux) (outLLVM : LLVMInput llvmMac),
      EmitLCB.emitBIRUnvalidated (language := s0Lang) (checkedAddBIR 255 1 lcbLinux) = .ok outLCB ∧
      (registry (backendControlPasses lcbLinux)).emit.run (checkedAddBIR 255 1 lcbLinux) = .ok outLCB ∧
      LCBEncoding s0Lang (checkedAddBIR 255 1 lcbLinux) outLCB ∧
      (LCBInput.Execution s0Lang.operands.Event tabProject).observes outLCB
        (.trapped 134 .overflow expectedTrapSite expectedOverflowLine.toUTF8) ∧
      (registry (backendControlPasses llvmMac)).emit.run (checkedAddBIR 255 1 llvmMac) = .ok outLLVM ∧
      LLVMMetadataMatches (checkedAddBIR 255 1 llvmMac) outLLVM ∧
      outLLVM.launcher.items = launcherItems [expectedOverflowLine] := by
  let outLCB : LCBInput lcbLinux :=
    ⟨checkedAddLCBBody 255 1, [], #[⟨.overflow, orig0⟩], EmitLCB.runtimeBytes [expectedOverflowLine]⟩
  have hOutLCB : EmitLCB.emitBIRUnvalidated (language := s0Lang) (checkedAddBIR 255 1 lcbLinux) = .ok outLCB := rfl
  have hEnc := emitBIRLCB_encoding (checkedAddBIR_wf 255 1 lcbLinux (by decide +kernel) rfl) hOutLCB
  have hLcbObs : (LCBInput.Execution s0Lang.operands.Event tabProject).observes outLCB
      (.trapped 134 .overflow expectedTrapSite expectedOverflowLine.toUTF8) := by
    have hInit : Source.initial outLCB.body #[] = .ok ⟨0, 0, Array.replicate 6 none⟩ :=
      initial_no_params (f := checkedAddLCBBody 255 1) rfl rfl rfl
    obtain ⟨u₄, hSteps6⟩ := checkedAddLCB_block0_steps (x := 255) (y := 1) (by decide) (by decide)
    let env6 := ((set4 (Array.replicate 6 none) 0
      (some (.word (raw .add 255 1)))
      (some (.word (biased .u8 (raw .add 255 1))))
      (some (.word (masked .u8 (biased .u8 (raw .add 255 1)))))
      (some (word (wrap .u8 (255 + 1))))).set! 4 u₄).set!
      5 (some (boolWord (decide (checked .u8 .add 255 1 = .error .overflow))))
    have hFlagTrue : decide (checked .u8 .add 255 1 = .error .overflow) = true := by decide
    have hEnvSz4 : (set4 (Array.replicate 6 none) 0
      (some (.word (raw .add 255 1)))
      (some (.word (biased .u8 (raw .add 255 1))))
      (some (.word (masked .u8 (biased .u8 (raw .add 255 1)))))
      (some (word (wrap .u8 (255 + 1))))).size = 6 := by
      rw [size_set4]; simp
    have hRdFlag : Source.read env6 .word (.local 5) = .ok (boolWord true) := by
      dsimp only [env6]
      rw [hFlagTrue]
      exact read_set_self (by rw [size_set!, hEnvSz4]; omega) rfl
    have hBr : Source.Step outLCB.body ⟨0, 6, env6⟩ ⟨1, 0, env6⟩ :=
      step_branch (f := checkedAddLCBBody 255 1) (s := ⟨0, 6, env6⟩) rfl rfl rfl hRdFlag
        (by
          rw [boolWord_branch]
          exact transfer_no_phis (f := checkedAddLCBBody 255 1) rfl rfl)
    have hRet : Source.step outLCB.body ⟨1, 0, env6⟩ = .ok (.returned (trapWord 0)) :=
      step_ret (f := checkedAddLCBBody 255 1) (s := ⟨1, 0, env6⟩) rfl rfl rfl
        (read_literal env6 (trapWordBits 0))
    have hObs := lcb_observes_trap (E := s0Lang.operands.Event) tabProject outLCB (slot := 0)
      (entry := ⟨.overflow, orig0⟩) (site := expectedTrapSite) (by decide) hInit
      (steps_append hSteps6 (.succ hBr (.zero _))) hRet rfl runtimeSite_orig0
    simpa only [renderTrapLine_overflow0] using hObs
  obtain ⟨outLLVM, hOutLLVM⟩ :
      ∃ o, EmitLLVM.emitBIR (language := s0Lang) (checkedAddBIR 255 1 llvmMac) = .ok o :=
    ⟨_, rfl⟩
  have hRunLLVM : (registry (backendControlPasses llvmMac)).emit.run (checkedAddBIR 255 1 llvmMac) = .ok outLLVM := hOutLLVM
  have hMeta := EmitLLVM.emitBIR_metadataMatches hOutLLVM
  have hLaunch : outLLVM.launcher.items = launcherItems [expectedOverflowLine] := by
    obtain ⟨diags, hDiags, _, hItems, _⟩ := hMeta.launcherMatches
    have hD : diags = [expectedOverflowLine] := Option.some.inj (hDiags.symm.trans rfl)
    rw [hItems, hD]
  exact ⟨outLCB, outLLVM, hOutLCB, registeredLCBEmitOk hOutLCB (by decide +kernel), hEnc, hLcbObs, hRunLLVM, hMeta, hLaunch⟩

-- Witness 3 (`ISS-0117` width-policy contrast): well-formed `u32` arithmetic is ACCEPTED by LLVM
-- and REFUSED by LCB with `.unsupportedFeature` citing `BackendPolicy.intWidthRule`, while
-- `u8`, `i8`, `u16`, and `i16` are all ACCEPTED by LCB with `LCBEncoding`.
theorem d5_witness_3_width_policy_iss0117 :
    (∃ outLLVM, (registry (backendControlPasses llvmLinux)).emit.run (widthArithBIR .u32 llvmLinux) = .ok outLLVM ∧
      LLVMMetadataMatches (widthArithBIR .u32 llvmLinux) outLLVM) ∧
    (registry (backendControlPasses lcbLinux)).emit.run (widthArithBIR .u32 lcbLinux) =
      .error (.unsupportedFeature lcbLinux (.unsupportedWidth .u32 mainFn (.instruction ⟨0⟩ 0))) ∧
    FeatureCause.rule (profile := lcbLinux) (.unsupportedWidth .u32 mainFn (.instruction ⟨0⟩ 0)) =
      BackendPolicy.intWidthRule ∧
    (∀ t ∈ ([.u8, .i8, .u16, .i16] : List Core.IntTy),
      ∃ outLCB, EmitLCB.emitBIRUnvalidated (language := s0Lang) (widthArithBIR t lcbLinux) = .ok outLCB ∧
        LCBEncoding s0Lang (widthArithBIR t lcbLinux) outLCB) := by
  obtain ⟨outLLVM, hOutLLVM⟩ :
      ∃ o, EmitLLVM.emitBIR (language := s0Lang) (widthArithBIR .u32 llvmLinux) = .ok o :=
    ⟨_, rfl⟩
  refine ⟨⟨outLLVM, hOutLLVM, EmitLLVM.emitBIR_metadataMatches hOutLLVM⟩, rfl, rfl, ?_⟩
  intro t ht
  simp only [List.mem_cons, List.not_mem_nil, or_false] at ht
  rcases ht with rfl | rfl | rfl | rfl
  · exact ⟨_, rfl, emitBIRLCB_encoding (widthArithBIR_wf .u8 lcbLinux (by decide +kernel) rfl) rfl⟩
  · exact ⟨_, rfl, emitBIRLCB_encoding (widthArithBIR_wf .i8 lcbLinux (by decide +kernel) rfl) rfl⟩
  · exact ⟨_, rfl, emitBIRLCB_encoding (widthArithBIR_wf .u16 lcbLinux (by decide +kernel) rfl) rfl⟩
  · exact ⟨_, rfl, emitBIRLCB_encoding (widthArithBIR_wf .i16 lcbLinux (by decide +kernel) rfl) rfl⟩

-- Witness 4: Entry zero-slot self-loop inserts synthetic trampoline block 0 and diverges in both
-- `BIR.Execution` and `LCBInput.Execution`.
theorem d5_witness_4_entry_self_loop_diverges :
    ∃ outLCB : LCBInput lcbLinux,
      EmitLCB.emitBIRUnvalidated (language := s0Lang) entryLoopBIR = .ok outLCB ∧
      LCBEncoding s0Lang entryLoopBIR outLCB ∧
      outLCB.body.blocks.size = 2 ∧
      (∃ run, (LCBInput.Execution s0Lang.operands.Event tabProject).diverges outLCB run) ∧
      (∃ run, (BIR.Execution (language := s0Lang)).diverges entryLoopBIR run) := by
  let outLCB : LCBInput lcbLinux := ⟨entryLoopLCBBody, [], #[], EmitLCB.runtimeBytes []⟩
  have hOutLCB : EmitLCB.emitBIRUnvalidated (language := s0Lang) entryLoopBIR = .ok outLCB := rfl
  have hEnc := emitBIRLCB_encoding entryLoopBIR_wf hOutLCB
  have hLcbDiv : ∃ run, (LCBInput.Execution s0Lang.operands.Event tabProject).diverges outLCB run := by
    let run : Nat → Option Source.State := fun n =>
      match n with
      | 0 => some ⟨0, 0, #[]⟩
      | _ + 1 => some ⟨1, 0, #[]⟩
    have hInit : Source.initial entryLoopLCBBody #[] = .ok ⟨0, 0, #[]⟩ :=
      initial_no_params (f := entryLoopLCBBody) rfl rfl rfl
    have hStep0 : Source.Step entryLoopLCBBody ⟨0, 0, #[]⟩ ⟨1, 0, #[]⟩ :=
      step_jump (f := entryLoopLCBBody) (s := ⟨0, 0, #[]⟩) rfl rfl rfl
        (transfer_no_phis (f := entryLoopLCBBody) rfl rfl)
    have hStep1 : Source.Step entryLoopLCBBody ⟨1, 0, #[]⟩ ⟨1, 0, #[]⟩ :=
      step_jump (f := entryLoopLCBBody) (s := ⟨1, 0, #[]⟩) rfl rfl rfl
        (transfer_no_phis (f := entryLoopLCBBody) rfl rfl)
    refine ⟨run, ?_, ?_⟩
    · change some ⟨0, 0, #[]⟩ = (Source.initial entryLoopLCBBody #[]).toOption
      rw [hInit]; rfl
    · intro i
      cases i with
      | zero => exact ⟨⟨0, 0, #[]⟩, ⟨1, 0, #[]⟩, rfl, rfl, hStep0⟩
      | succ _ => exact ⟨⟨1, 0, #[]⟩, ⟨1, 0, #[]⟩, rfl, rfl, hStep1⟩
  have hBirDiv : ∃ run, (BIR.Execution (language := s0Lang)).diverges entryLoopBIR run := by
    let p0 := entryLoopBIR.regView.entryState (language := s0Lang)
    refine ⟨fun _ => p0, rfl, fun _ => ?_⟩
    exact execCollapsedStep_sound entryLoopBIR_wf rfl rfl rfl rfl (by with_unfolding_all rfl)
  exact ⟨outLCB, hOutLCB, hEnc, rfl, hLcbDiv, hBirDiv⟩

private theorem sameTargetBranch_block0_steps {x : Int} (hx : Core.IntTy.u8.InRange x) :
    ∃ u₄, Source.Steps (sameTargetBranchLCBBody x) 6
      ⟨0, 0, Array.replicate 7 none⟩
      ⟨0, 6,
        ((set4 (Array.replicate 7 none) 0
          (some (.word (raw .add x 1)))
          (some (.word (biased .u8 (raw .add x 1))))
          (some (.word (masked .u8 (biased .u8 (raw .add x 1)))))
          (some (word (wrap .u8 (x + 1))))).set! 4 u₄).set!
          5 (some (boolWord (decide (checked .u8 .add x 1 = .error .overflow))))⟩ := by
  let f := sameTargetBranchLCBBody x
  let lb0 : Source.Block :=
    { phis := #[]
      instructions := (checkedOpExpansion .add .u8 0
        (.literal (word x)) (.literal (word 1))).toArray
      terminator := .branch (.local 5) 1 2 }
  have hq : ∀ k, k < 6 → lb0.instructions[0 + k]? =
      (checkedOpExpansion .add .u8 0 (.literal (word x)) (.literal (word 1)))[k]? := by
    intro k _
    rw [Nat.zero_add]
    exact List.getElem?_toArray
  have hW : ∀ m, m < (Array.replicate 7 (none : Option Source.Value)).size →
      f.valueWidths[m]? = some .word := by
    intro m hm
    simp only [Array.size_replicate] at hm
    simp [f, sameTargetBranchLCBBody, hm]
  exact checkedAdd_steps (f := f) (s := ⟨0, 0, Array.replicate 7 none⟩) (lb := lb0) (n := 0)
    (t := .u8) rfl hx (by decide) rfl hq (read_word_literal _ x) (read_word_literal _ 1) hW
    (by simp)

private theorem sameTargetBranch_observes_true :
    (LCBInput.Execution s0Lang.operands.Event tabProject).observes
      (⟨sameTargetBranchLCBBody 255, [], #[], EmitLCB.runtimeBytes []⟩ : LCBInput lcbLinux)
      (.returned 42 ByteArray.empty) := by
  let outT : LCBInput lcbLinux := ⟨sameTargetBranchLCBBody 255, [], #[], EmitLCB.runtimeBytes []⟩
  have hInit : Source.initial outT.body #[] = .ok ⟨0, 0, Array.replicate 7 none⟩ :=
    initial_no_params (f := sameTargetBranchLCBBody 255) rfl rfl rfl
  obtain ⟨u₄, hSteps6⟩ := sameTargetBranch_block0_steps (x := 255) (by decide)
  let env6 := ((set4 (Array.replicate 7 none) 0
    (some (.word (raw .add 255 1)))
    (some (.word (biased .u8 (raw .add 255 1))))
    (some (.word (masked .u8 (biased .u8 (raw .add 255 1)))))
    (some (word (wrap .u8 (255 + 1))))).set! 4 u₄).set!
    5 (some (boolWord (decide (checked .u8 .add 255 1 = .error .overflow))))
  have hFlagTrue : decide (checked .u8 .add 255 1 = .error .overflow) = true := by decide
  have hEnv6Sz : env6.size = 7 := by
    dsimp only [env6]; rw [size_set!, size_set!, size_set4]; simp
  have hRdFlag : Source.read env6 .word (.local 5) = .ok (boolWord true) := by
    dsimp only [env6]; rw [hFlagTrue]
    exact read_set_self (by rw [size_set!, size_set4]; simp) rfl
  let env7 := env6.set! 6 (some (word 42))
  have hTr1 : Source.transfer outT.body 0 1 env6 = .ok ⟨1, 0, env7⟩ :=
    transfer_one_phi (f := sameTargetBranchLCBBody 255) (pred := 0) (target := 1)
      rfl rfl rfl (read_word_literal env6 42)
      (write_ok (f := sameTargetBranchLCBBody 255) (n := 6) (by simp [sameTargetBranchLCBBody])
        (by omega) rfl)
  have hBr : Source.Step outT.body ⟨0, 6, env6⟩ ⟨1, 0, env7⟩ :=
    step_branch (f := sameTargetBranchLCBBody 255) (s := ⟨0, 6, env6⟩) rfl rfl rfl hRdFlag
      (by rw [boolWord_branch]; exact hTr1)
  have hRd6 : Source.read env7 .word (.local 6) = .ok (word 42) :=
    read_set_self (env := env6) (n := 6) (v := word 42) (by omega) rfl
  have hRet : Source.step outT.body ⟨1, 0, env7⟩ = .ok (.returned (word 42)) :=
    step_ret (f := sameTargetBranchLCBBody 255) (s := ⟨1, 0, env7⟩)
      (lb := { phis := #[{ destination := 6, width := .word,
                           incoming := #[(0, .literal (word 42)), (2, .literal (word 7))] }]
               instructions := #[]
               terminator := .ret (.local 6) })
      rfl rfl rfl hRd6
  exact lcb_observes_u8 tabProject outT (n := 42) (by decide) hInit
    (steps_append hSteps6 (.succ hBr (.zero _))) hRet

private theorem sameTargetBranch_observes_false :
    (LCBInput.Execution s0Lang.operands.Event tabProject).observes
      (⟨sameTargetBranchLCBBody 0, [], #[], EmitLCB.runtimeBytes []⟩ : LCBInput lcbLinux)
      (.returned 7 ByteArray.empty) := by
  let outF : LCBInput lcbLinux := ⟨sameTargetBranchLCBBody 0, [], #[], EmitLCB.runtimeBytes []⟩
  have hInit : Source.initial outF.body #[] = .ok ⟨0, 0, Array.replicate 7 none⟩ :=
    initial_no_params (f := sameTargetBranchLCBBody 0) rfl rfl rfl
  obtain ⟨u₄, hSteps6⟩ := sameTargetBranch_block0_steps (x := 0) (by decide)
  let env6 := ((set4 (Array.replicate 7 none) 0
    (some (.word (raw .add 0 1)))
    (some (.word (biased .u8 (raw .add 0 1))))
    (some (.word (masked .u8 (biased .u8 (raw .add 0 1)))))
    (some (word (wrap .u8 (0 + 1))))).set! 4 u₄).set!
    5 (some (boolWord (decide (checked .u8 .add 0 1 = .error .overflow))))
  have hFlagFalse : decide (checked .u8 .add 0 1 = .error .overflow) = false := by decide
  have hEnv6Sz : env6.size = 7 := by
    dsimp only [env6]; rw [size_set!, size_set!, size_set4]; simp
  have hRdFlag : Source.read env6 .word (.local 5) = .ok (boolWord false) := by
    dsimp only [env6]; rw [hFlagFalse]
    exact read_set_self (by rw [size_set!, size_set4]; simp) rfl
  have hBr : Source.Step outF.body ⟨0, 6, env6⟩ ⟨2, 0, env6⟩ :=
    step_branch (f := sameTargetBranchLCBBody 0) (s := ⟨0, 6, env6⟩) rfl rfl rfl hRdFlag
      (by
        rw [boolWord_branch]
        exact transfer_no_phis (f := sameTargetBranchLCBBody 0) rfl rfl)
  let env7 := env6.set! 6 (some (word 7))
  have hTr1 : Source.transfer outF.body 2 1 env6 = .ok ⟨1, 0, env7⟩ :=
    transfer_one_phi (f := sameTargetBranchLCBBody 0) (pred := 2) (target := 1)
      rfl rfl rfl (read_word_literal env6 7)
      (write_ok (f := sameTargetBranchLCBBody 0) (n := 6) (by simp [sameTargetBranchLCBBody])
        (by omega) rfl)
  have hJmp : Source.Step outF.body ⟨2, 0, env6⟩ ⟨1, 0, env7⟩ :=
    step_jump (f := sameTargetBranchLCBBody 0) (s := ⟨2, 0, env6⟩) rfl rfl rfl hTr1
  have hRd6 : Source.read env7 .word (.local 6) = .ok (word 7) :=
    read_set_self (env := env6) (n := 6) (v := word 7) (by omega) rfl
  have hRet : Source.step outF.body ⟨1, 0, env7⟩ = .ok (.returned (word 7)) :=
    step_ret (f := sameTargetBranchLCBBody 0) (s := ⟨1, 0, env7⟩)
      (lb := { phis := #[{ destination := 6, width := .word,
                           incoming := #[(0, .literal (word 42)), (2, .literal (word 7))] }]
               instructions := #[]
               terminator := .ret (.local 6) })
      rfl rfl rfl hRd6
  exact lcb_observes_u8 tabProject outF (n := 7) (by decide) hInit
    (steps_append hSteps6 (.succ hBr (.succ hJmp (.zero _)))) hRet

-- Witness 5: Same-target parameterized branch inserts a split block (`blocks.size = 3`) and
-- observes exit 42 on `true` and exit 7 on `false` in `LCBInput.Execution`.
theorem d5_witness_5_same_target_branch_split :
    ∃ (outT outF : LCBInput lcbLinux),
      EmitLCB.emitBIRUnvalidated (language := s0Lang) (sameTargetBranchBIR true) = .ok outT ∧
      (registry (backendControlPasses lcbLinux)).emit.run (sameTargetBranchBIR true) = .ok outT ∧
      EmitLCB.emitBIRUnvalidated (language := s0Lang) (sameTargetBranchBIR false) = .ok outF ∧
      (registry (backendControlPasses lcbLinux)).emit.run (sameTargetBranchBIR false) = .ok outF ∧
      LCBEncoding s0Lang (sameTargetBranchBIR true) outT ∧
      LCBEncoding s0Lang (sameTargetBranchBIR false) outF ∧
      outT.body.blocks.size = 3 ∧
      (LCBInput.Execution s0Lang.operands.Event tabProject).observes outT (.returned 42 ByteArray.empty) ∧
      (LCBInput.Execution s0Lang.operands.Event tabProject).observes outF (.returned 7 ByteArray.empty) := by
  let outT : LCBInput lcbLinux := ⟨sameTargetBranchLCBBody 255, [], #[], EmitLCB.runtimeBytes []⟩
  let outF : LCBInput lcbLinux := ⟨sameTargetBranchLCBBody 0, [], #[], EmitLCB.runtimeBytes []⟩
  have hOutT : EmitLCB.emitBIRUnvalidated (language := s0Lang) (sameTargetBranchBIR true) = .ok outT := rfl
  have hOutF : EmitLCB.emitBIRUnvalidated (language := s0Lang) (sameTargetBranchBIR false) = .ok outF := rfl
  have hEncT := emitBIRLCB_encoding (sameTargetBranchBIR_wf true) hOutT
  have hEncF := emitBIRLCB_encoding (sameTargetBranchBIR_wf false) hOutF
  exact ⟨outT, outF, hOutT, registeredLCBEmitOk hOutT (by decide +kernel),
    hOutF, registeredLCBEmitOk hOutF (by decide +kernel), hEncT, hEncF, rfl,
    sameTargetBranch_observes_true, sameTargetBranch_observes_false⟩

-- Witness 7: LCB refusal precedence (`requiresLCBLinking` beats `firstUnsupported`; `.load` cites
-- `StorageFormSupported@1`; Case 4 `.invalidLCBJob` on 9-parameter entry BIR with `LCBEncoding`).
theorem d5_witness_7_lcb_refusal_precedence :
    linkingAndU32BIR.requiresLCBLinking = true ∧
    (firstUnsupported (language := s0Lang) linkingAndU32BIR).isSome = true ∧
    (registry (backendControlPasses lcbLinux)).emit.run linkingAndU32BIR =
      .error .lcbLinkingUnavailable ∧
    (registry (backendControlPasses lcbLinux)).emit.run loadBIR =
      .error (.unsupportedFeature lcbLinux (.unsupportedStorage .load mainFn (.instruction ⟨0⟩ 0))) ∧
    FeatureCause.rule (profile := lcbLinux) (.unsupportedStorage .load mainFn (.instruction ⟨0⟩ 0)) =
      BackendPolicy.storageFormRule ∧
    (∃ reason out,
      EmitLCB.emitBIRUnvalidated (language := s0Lang) nineParamBIR = .ok out ∧
      LCBEncoding s0Lang nineParamBIR out ∧
      (registry (backendControlPasses lcbLinux)).emit.run nineParamBIR =
        .error (.invalidLCBJob reason)) := by
  let out9 : LCBInput lcbLinux :=
    ⟨{ resultWidth := .word
       parameters := Array.replicate 9 .word
       valueWidths := Array.replicate 9 .word
       blocks := #[{ phis := #[]
                     instructions := #[]
                     terminator := .ret (.literal (.word (BitVec.ofInt 32 0))) }] },
     [], #[], EmitLCB.runtimeBytes []⟩
  have hOut9 : EmitLCB.emitBIRUnvalidated (language := s0Lang) nineParamBIR = .ok out9 := rfl
  have hEnc9 := emitBIRLCB_encoding nineParamBIR_wf hOut9
  have hVal9 : EmitLCB.validateJobs out9 = .error (.admission (.resourceLimit "parameters" 9 8)) := by
    unfold EmitLCB.validateJobs
    change validateJob (LCBJob.lcbFunctionJob _) >>= (fun _ => .ok ()) = _
    rw [validateJob_nineParam_err]; rfl
  have hRun9 : (registry (backendControlPasses lcbLinux)).emit.run nineParamBIR =
      .error (.invalidLCBJob (.admission (.resourceLimit "parameters" 9 8))) := by
    change EmitLCB.emitBIR (language := s0Lang) nineParamBIR = _
    unfold EmitLCB.emitBIR
    rw [hOut9]
    dsimp only [bind, Except.bind, Except.mapError, pure, Except.pure]
    rw [hVal9]
    rfl
  exact ⟨rfl, rfl, rfl, rfl, rfl, _, out9, hOut9, hEnc9, hRun9⟩

section FinalCarrier

open StageInterfaceControls.SSAFixtures

example :
    let bir := birAdd (profile .lcb) 20 22
    (Concrete.Backend.ValidateEmit.emit (language := language) bir).toOption.isSome = true := by decide +kernel

example :
    let bir := birAdd (profile .llvm) 255 1
    (Concrete.Backend.ValidateEmit.emit (language := language) bir).toOption.isSome = true := by with_unfolding_all rfl

example :
    let p := profile .llvm
    let graph : BIRGraph lowering := ⟨⟨0⟩, #[⟨⟨0⟩, [],
      [.synthetic (.entryPrologue main) (.transfer [] [])],
      .ret (some ⟨byteTy, byteRead 42⟩), []⟩]⟩
    Concrete.Backend.ValidateEmit.emit (language := language) (bir p graph) =
      .error (.unsupportedFeature p (.unsupportedStorage .store main (.instruction ⟨0⟩ 0))) := rfl

-- The guarded-add fixture satisfies the final LLVM stage's full success clause.
example :
    let p := profile .llvm
    let bir := birAdd p 255 1
    ∃ out, (registry (backendControlPasses p)).emit.run bir = .ok out ∧
      firstUnsupported (language := language) bir = none ∧ LLVMMetadataMatches bir out := by
  intro p bir
  let input := ssaAdd p 255 1
  have wfSSA := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  have wf := Concrete.BIR.Build.build_wf_register (bir := bir) (ssa := input) rfl wfSSA
  obtain ⟨out, ok, _⟩ :=
    Concrete.Backend.EmitLLVM.emitBIR_ok_of_wf (bir := bir) rfl wf rfl
  have run : (registry (backendControlPasses p)).emit.run bir = .ok out := by
    change emitGuarded (language := language) (ValidateEmit.emit (language := language)) bir = _
    exact (emitGuarded_emit_llvm (language := language) bir (by decide)).trans ok
  exact ⟨out, run, (emit_llvm_validated (backendControlPasses p) rfl).1 bir out wf run |>.2⟩

-- The same fixture reaches the final LCB encoder and its exact job validator.
example :
    let p := profile .lcb
    let bir := birAdd p 20 22
    ∃ out, Concrete.Backend.EmitLCB.emitBIRUnvalidated (language := language) bir = .ok out ∧
      firstUnsupported (language := language) bir = none ∧ out.sites = bir.sites := by
  intro p bir
  let input := ssaAdd p 20 22
  have wfSSA := (Concrete.SSA.checkHandoff_iff (language := language) input).mp (by with_unfolding_all rfl)
  have wf := Concrete.BIR.Build.build_wf_register (bir := bir) (ssa := input) rfl wfSSA
  obtain ⟨out, ok⟩ :=
    Concrete.Backend.EmitLCB.emitBIRUnvalidated_ok_of_wf (bir := bir) rfl wf (by decide) rfl rfl
  obtain ⟨_, scan, _, sites, _⟩ := Concrete.Backend.EmitLCB.emitBIRUnvalidated_structural wf ok
  exact ⟨out, ok, scan, sites⟩


private def lcbMutant
    (emit : BIR lowering lcbLinux → Except StageFailure (LCBInput lcbLinux)) :
    Stage (BIR lowering lcbLinux) StageFailure (LCBInput lcbLinux) :=
  (registry (backendControlPassesWithEmit lcbLinux emit)).emit

private def llvmMutant {target : LCB.Target} {slots stack work : Nat}
    (emit : BIR lowering ⟨.llvm, target, slots, stack, work⟩ →
      Except StageFailure (LLVMInput ⟨.llvm, target, slots, stack, work⟩)) :
    Stage (BIR lowering ⟨.llvm, target, slots, stack, work⟩) StageFailure
      (LLVMInput ⟨.llvm, target, slots, stack, work⟩) :=
  (registry (backendControlPassesWithEmit _ emit)).emit

private def finalReturnSSA (p : Profile) (value : UInt8) : SSA lowering p :=
  { ssaReturning p ⟨0⟩ value with project := tabProject }

private def finalReturn (p : Profile) (value : UInt8) : BIR lowering p :=
  { birReturning p ⟨0⟩ value with project := tabProject }

private theorem finalReturn_wf (p : Profile) :
    (finalReturn p 42).WF (language := language) := by
  have formed := (Concrete.SSA.checkHandoff_iff (language := language) (finalReturnSSA p 42)).mp
    (by with_unfolding_all rfl)
  exact Concrete.BIR.Build.build_wf_register (ssa := finalReturnSSA p 42) (bir := finalReturn p 42) rfl formed

private def finalHelperSSA : SSA lowering lcbLinux :=
  ⟨tabProject, mainFn, [(mainFn, ⟨[], some u8Ty⟩), (helperFn, ⟨[], some u8Ty⟩)],
    [(mainFn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨byteTy, byteRead 42⟩), [orig0]⟩]⟩),
     (helperFn, [], ⟨⟨0⟩, #[⟨⟨0⟩, [],
       [.located origHelper (.call mainFn (some ⟨byteTy, .reg ⟨0⟩⟩) [])],
       .ret (some ⟨byteTy, .value ⟨0⟩⟩), []⟩]⟩)], [], [], []⟩

private def finalHelper : BIR lowering lcbLinux :=
  (Concrete.BIR.Build.build finalHelperSSA).toOption.get (by with_unfolding_all rfl)

private theorem finalHelper_wf : finalHelper.WF (language := language) :=
  Concrete.BIR.Build.build_wf_register (ssa := finalHelperSSA) (bir := finalHelper) rfl
    ((Concrete.SSA.checkHandoff_iff (language := language) finalHelperSSA).mp (by with_unfolding_all rfl))

-- Witness 6: Unreachable helper function containing a `.call` has `requiresLCBLinking = false`,
-- satisfies `EmitsLCB` and emits uniquely named `concrete_fn_0`
-- in `additionalJobs`.
theorem d5_witness_6_unreachable_helper_call :
    finalHelper.requiresLCBLinking = false ∧
    ∃ out : LCBInput lcbLinux,
      (registry (backendControlPasses lcbLinux)).emit.run finalHelper = .ok out ∧
      EmitsLCB s0Lang finalHelper out ∧
      out.additionalJobs.length = 1 ∧
      List.map (fun p => p.2.code.symbol.name) out.additionalJobs = ["concrete_fn_0"] := by
  let out : LCBInput lcbLinux :=
    ⟨retBody 42, [(helperFn, EmitLCB.helperJob 0)], #[], EmitLCB.runtimeBytes []⟩
  have hOut : EmitLCB.emitBIRUnvalidated (language := s0Lang) finalHelper = .ok out := rfl
  have hVal : EmitLCB.validateJobs out = .ok () := by
    unfold EmitLCB.validateJobs
    change validateJob (LCBJob.lcbFunctionJob (retBody 42)) >>= (fun _ =>
      validateJob (EmitLCB.helperJob 0) >>= (fun _ => .ok ())) = .ok ()
    rw [validateJob_ret42, EmitLCB.helperJob_validateJob 0]; rfl
  have hEmit : EmitLCB.emitBIR (language := s0Lang) finalHelper = .ok out := by
    unfold EmitLCB.emitBIR
    rw [hOut]
    dsimp only [bind, Except.bind, Except.mapError, pure, Except.pure]
    rw [hVal]
  have hRun : (registry (backendControlPasses lcbLinux)).emit.run finalHelper = .ok out := hEmit
  have hEmits := (d5_emit_validated_lcbLinux.1 _ _ finalHelper_wf hRun).2.2
  exact ⟨rfl, out, hRun, hEmits, rfl, rfl⟩

/-- An unsupported width on the final LCB route produces no assembly. -/
theorem finalLCB_width_refusal_has_no_assembly :
    assembleBIRLCB (language := language) (widthArithBIR .u32 lcbLinux) =
      .error (.inl (.unsupportedFeature lcbLinux
        (.unsupportedWidth .u32 mainFn (.instruction ⟨0⟩ 0)))) :=
  assembleBIRLCB_of_emit_error (by with_unfolding_all rfl)

private theorem finalReturn_result :
    (BIR.Execution (language := language)).result (finalReturn lcbLinux 42)
      (finalReturn lcbLinux 42).regView.entryState (.returned 42 ByteArray.empty) :=
  by with_unfolding_all rfl

-- Witness 1a: `return 42` through the final LCB stage observes exit 42 in both BIR and LCB
-- and establishes `EmitsLCB`.
theorem d5_witness_1a_return42_lcb :
    ∃ out : LCBInput lcbLinux,
      (registry (backendControlPasses lcbLinux)).emit.run (finalReturn lcbLinux 42) = .ok out ∧
      ValidateEmit.emit (language := s0Lang) (finalReturn lcbLinux 42) = .ok out ∧
      EmitsLCB s0Lang (finalReturn lcbLinux 42) out ∧
      (BIR.Execution (language := s0Lang)).observes (finalReturn lcbLinux 42) (.returned 42 ByteArray.empty) ∧
      (LCBInput.Execution s0Lang.operands.Event tabProject).observes out (.returned 42 ByteArray.empty) := by
  let out : LCBInput lcbLinux := ⟨retBody 42, [], #[], EmitLCB.runtimeBytes []⟩
  have hUnval : EmitLCB.emitBIRUnvalidated (language := s0Lang) (finalReturn lcbLinux 42) = .ok out := rfl
  have hVal : EmitLCB.validateJobs out = .ok () := by
    unfold EmitLCB.validateJobs
    change validateJob (LCBJob.lcbFunctionJob (retBody 42)) >>= (fun _ => .ok ()) = .ok ()
    rw [validateJob_ret42]; rfl
  have hEmit : EmitLCB.emitBIR (language := s0Lang) (finalReturn lcbLinux 42) = .ok out := by
    unfold EmitLCB.emitBIR
    rw [hUnval]
    dsimp only [bind, Except.bind, Except.mapError, pure, Except.pure]
    rw [hVal]
  have hRun : (registry (backendControlPasses lcbLinux)).emit.run (finalReturn lcbLinux 42) = .ok out := hEmit
  have hEmits : EmitsLCB s0Lang (finalReturn lcbLinux 42) out :=
    (d5_emit_validated_lcbLinux.1
      _ _ (finalReturn_wf lcbLinux) hRun).2.2
  have hBirObs : (BIR.Execution (language := s0Lang)).observes (finalReturn lcbLinux 42)
      (.returned 42 ByteArray.empty) :=
    ⟨_, ⟨_, rfl, .nil _⟩, finalReturn_result⟩
  have hLcbObs : (LCBInput.Execution s0Lang.operands.Event tabProject).observes out
      (.returned 42 ByteArray.empty) :=
    retBody_observes out (by decide) rfl
  exact ⟨out, hRun, hUnval, hEmits, hBirObs, hLcbObs⟩

-- Witness 1b: `return 42` through the final LLVM stages on `x86_64Linux` vs `aarch64Macos`
-- establishes `LLVMMetadataMatches`, `LauncherMatches`, `ComponentOwnsSymbols`, and distinct
-- target headers on BOTH `.component` and `.launcher`.
theorem d5_witness_1b_return42_llvm_targets :
    ∃ (outLinux : LLVMInput llvmLinux) (outMac : LLVMInput llvmMac),
      (registry (backendControlPasses llvmLinux)).emit.run (finalReturn llvmLinux 42) = .ok outLinux ∧
      (registry (backendControlPasses llvmMac)).emit.run (finalReturn llvmMac 42) = .ok outMac ∧
      LLVMMetadataMatches (finalReturn llvmLinux 42) outLinux ∧
      LLVMMetadataMatches (finalReturn llvmMac 42) outMac ∧
      outLinux.packageBytes.component ≠ outMac.packageBytes.component ∧
      outLinux.packageBytes.launcher ≠ outMac.packageBytes.launcher := by
  obtain ⟨outLinux, hOutL⟩ : ∃ o, EmitLLVM.emitBIR (language := s0Lang) (finalReturn llvmLinux 42) = .ok o :=
    ⟨_, rfl⟩
  obtain ⟨outMac, hOutM⟩ : ∃ o, EmitLLVM.emitBIR (language := s0Lang) (finalReturn llvmMac 42) = .ok o :=
    ⟨_, rfl⟩
  exact ⟨outLinux, outMac, hOutL, hOutM,
    EmitLLVM.emitBIR_metadataMatches hOutL, EmitLLVM.emitBIR_metadataMatches hOutM,
    llvm_linux_ne_mac_bytesAt outLinux outMac .component,
    llvm_linux_ne_mac_bytesAt outLinux outMac .launcher⟩

private theorem finalReturn_safe : ProgramSafe (BIR.Execution (language := language)) (finalReturn lcbLinux 42) := by
  intro st hStuck
  obtain ⟨⟨start, init, steps⟩, _, noResult⟩ := hStuck
  change start = (finalReturn lcbLinux 42).regView.entryState (language := language) at init
  subst start
  cases steps with
  | nil => exact noResult _ finalReturn_result
  | cons tick _ => exact (BIR.Execution.terminal _ _ _ finalReturn_result _ tick).elim

private theorem lcbWrongReturn {n : Int} {out : LCBInput lcbLinux}
    (range : Core.IntTy.u8.InRange n) (wrong : UInt8.ofNat n.toNat ≠ 42) (body : out.body = retBody n) :
    ¬ EmitsLCB language (finalReturn lcbLinux 42) out := by
  intro emits
  have refined := emits.2.2.2.2.2.2.1 finalReturn_safe
  obtain ⟨q, reached, finished⟩ := retBody_observes out range body
  obtain ⟨p, ⟨start, init, steps⟩, result, _⟩ := refined.1 q _ reached finished
  change start = (finalReturn lcbLinux 42).regView.entryState (language := language) at init
  subst start
  cases steps with
  | nil =>
    change (finalReturn lcbLinux 42).regView.hostedResult _ = some _ at result
    have h := BIR.execution_result_iff.mp finalReturn_result
    exact wrong (ConcreteSpec.Transition.Observation.returned.inj (Option.some.inj (result.symm.trans h))).1
  | cons tick _ => exact (BIR.Execution.terminal _ _ _ finalReturn_result _ tick).elim

theorem d5_mutant_01_lcb_wrong_return_literal :
    ¬ (lcbMutant fun _ => EmitLCB.emitBIRUnvalidated (language := language) (finalReturn lcbLinux 43)).Validated := by
  intro valid
  let out : LCBInput lcbLinux := ⟨retBody 43, [], #[], EmitLCB.runtimeBytes []⟩
  have run : (lcbMutant fun _ => EmitLCB.emitBIRUnvalidated (language := language) (finalReturn lcbLinux 43)).run
      (finalReturn lcbLinux 42) = .ok out := by
    change (EmitLCB.validateJobs out).mapError StageFailure.invalidLCBJob >>= (fun _ => .ok out) = _
    have ok : EmitLCB.validateJobs out = .ok () := by
      change validateJob (LCBJob.lcbFunctionJob (retBody 43)) >>= (fun _ => .ok ()) = .ok ()
      rw [validateJob_ret43]; rfl
    rw [ok]; rfl
  exact lcbWrongReturn (n := 43) (by decide) (by decide) rfl ((valid.1 _ out (finalReturn_wf _) run).2.2)

theorem d5_mutant_02_lcb_wrong_body_exit_134 :
    let patch (out : LCBInput lcbLinux) := { out with body := retBody 134 }
    ¬ (lcbMutant fun bir => (EmitLCB.emitBIRUnvalidated (language := language) bir).map patch).Validated := by
  intro patch valid
  let out : LCBInput lcbLinux := ⟨retBody 134, [], #[], EmitLCB.runtimeBytes []⟩
  have run : (lcbMutant fun bir => (EmitLCB.emitBIRUnvalidated (language := language) bir).map patch).run
      (finalReturn lcbLinux 42) = .ok out := by
    change (EmitLCB.validateJobs out).mapError StageFailure.invalidLCBJob >>= (fun _ => .ok out) = _
    have ok : EmitLCB.validateJobs out = .ok () := by
      change validateJob (LCBJob.lcbFunctionJob (retBody 134)) >>= (fun _ => .ok ()) = .ok ()
      rw [validateJob_ret134]; rfl
    rw [ok]; rfl
  exact lcbWrongReturn (n := 134) (by decide) (by decide) rfl ((valid.1 _ out (finalReturn_wf _) run).2.2)

theorem d5_mutant_03_lcb_empty_runtime_input :
    let patch (out : LCBInput lcbLinux) := { out with runtimeInput := ByteArray.empty }
    ¬ (lcbMutant fun bir => (EmitLCB.emitBIRUnvalidated (language := language) bir).map patch).Validated := by
  intro patch valid
  let out : LCBInput lcbLinux := ⟨retBody 42, [], #[], ByteArray.empty⟩
  have run : (lcbMutant fun bir => (EmitLCB.emitBIRUnvalidated (language := language) bir).map patch).run
      (finalReturn lcbLinux 42) = .ok out := by
    change (EmitLCB.validateJobs out).mapError StageFailure.invalidLCBJob >>= (fun _ => .ok out) = _
    have ok : EmitLCB.validateJobs out = .ok () := by
      change validateJob (LCBJob.lcbFunctionJob (retBody 42)) >>= (fun _ => .ok ()) = .ok ()
      rw [validateJob_ret42]; rfl
    rw [ok]; rfl
  have runtime := (valid.1 _ out (finalReturn_wf _) run).2.2.2.2.2.2.2.1
  obtain ⟨diagnostics, table, bytes⟩ := runtime
  change Option.some [] = some diagnostics at table
  obtain rfl := (Option.some.inj table).symm
  have wrong := congrArg ByteArray.size bytes
  exact (by decide : (0 : Nat) ≠ (EmitLCB.runtimeBytes []).size) wrong

theorem d5_mutant_04_lcb_dropped_additional_jobs :
    let patch (out : LCBInput lcbLinux) := { out with additionalJobs := [] }
    ¬ (lcbMutant fun bir => (EmitLCB.emitBIRUnvalidated (language := language) bir).map patch).Validated := by
  intro patch valid
  let out : LCBInput lcbLinux := ⟨retBody 42, [], #[], EmitLCB.runtimeBytes []⟩
  have run : (lcbMutant fun bir => (EmitLCB.emitBIRUnvalidated (language := language) bir).map patch).run
      finalHelper = .ok out := by
    change (EmitLCB.validateJobs out).mapError StageFailure.invalidLCBJob >>= (fun _ => .ok out) = _
    have ok : EmitLCB.validateJobs out = .ok () := by
      change validateJob (LCBJob.lcbFunctionJob (retBody 42)) >>= (fun _ => .ok ()) = .ok ()
      rw [validateJob_ret42]; rfl
    rw [ok]; rfl
  have functions := (valid.1 _ out finalHelper_wf run).2.2.2.2.2.2.2.2.2.2.2.1
  have missing : helperFn ∈ [mainFn] := (functions helperFn).mp (by
    change helperFn ∈ [mainFn, helperFn]
    simp)
  exact helperFn_ne_mainFn (List.mem_singleton.mp missing)

theorem d5_mutant_05_lcb_duplicate_helper_symbol :
    let patch (out : LCBInput lcbLinux) := { out with additionalJobs := List.map (fun (fn, job) =>
      (fn, { job with code := { job.code with symbol := LCBJob.bodySymbol } })) out.additionalJobs }
    ¬ (lcbMutant fun bir => (EmitLCB.emitBIRUnvalidated (language := language) bir).map patch).Validated := by
  intro patch valid
  let helper : FunctionJob :=
    { EmitLCB.helperJob 0 with code := { (EmitLCB.helperJob 0).code with symbol := LCBJob.bodySymbol } }
  let out : LCBInput lcbLinux := ⟨retBody 42, [(helperFn, helper)], #[], EmitLCB.runtimeBytes []⟩
  have run : (lcbMutant fun bir => (EmitLCB.emitBIRUnvalidated (language := language) bir).map patch).run
      finalHelper = .ok out := by
    change (EmitLCB.validateJobs out).mapError StageFailure.invalidLCBJob >>= (fun _ => .ok out) = _
    have ok : EmitLCB.validateJobs out = .ok () := by
      change validateJob (LCBJob.lcbFunctionJob (retBody 42)) >>= (fun _ =>
        validateJob helper >>= (fun _ => .ok ())) = .ok ()
      rw [validateJob_ret42, validateJob_dupHelper]; rfl
    rw [ok]; rfl
  have symbols := (valid.1 _ out finalHelper_wf run).2.2.2.2.2.1
  change (["concrete_body", "concrete_body"]).Nodup at symbols
  exact (List.nodup_cons.mp symbols).1 List.mem_cons_self

theorem d5_mutant_06_lcb_spurious_u8_refusal :
    ¬ (lcbMutant fun _ => .error
      (.unsupportedFeature lcbLinux (.unsupportedWidth .u8 mainFn (.instruction ⟨0⟩ 0)))).Validated := by
  intro valid
  let bir := finalReturn lcbLinux 42
  have refused := valid.2 bir _ (finalReturn_wf _) rfl
  rcases refused with ⟨_, eq⟩ | ⟨_, _, eq⟩ | ⟨_, _, cause, scan, _⟩ | ⟨_, _, _, _, _, _, _, _, eq⟩
  · cases eq
  · cases eq
  · have noneFound : firstUnsupported (language := language) bir = none := rfl
    rw [noneFound] at scan
    cases scan
  · cases eq

theorem d5_mutant_07_lcb_invalid_input_refusal :
    ¬ (lcbMutant fun _ => .error (.invalidInput dummyRule)).Validated := by
  intro valid
  have refused := valid.2 (finalReturn lcbLinux 42) _ (finalReturn_wf _) rfl
  rcases refused with ⟨_, eq⟩ | ⟨_, _, eq⟩ | ⟨_, _, _, _, eq⟩ | ⟨_, _, _, _, _, _, _, _, eq⟩ <;> cases eq

theorem d5_mutant_08_lcb_wrong_feature_cause_iss0117 :
    ¬ (registry (backendControlPasses lcbLinux)).emit.refusal (widthArithBIR .u32 lcbLinux)
      (.unsupportedFeature lcbLinux
        (.unsupportedOperation (.arithmetic (.wrapping .add)) mainFn (.instruction ⟨0⟩ 0))) := by
  intro refused
  rcases refused with ⟨_, eq⟩ | ⟨_, _, eq⟩ | ⟨_, _, cause, scan, eq⟩ | ⟨_, _, _, _, _, _, _, _, eq⟩
  · cases eq
  · cases eq
  · have actual : firstUnsupported (language := language) (widthArithBIR .u32 lcbLinux) =
        some (.unsupportedWidth .u32 mainFn (.instruction ⟨0⟩ 0)) := rfl
    rw [actual] at scan
    cases Option.some.inj scan
    cases (StageFailure.unsupportedFeature.inj eq).2
  · cases eq

theorem d5_mutant_09_llvm_empty_launcher :
    let patch (out : LLVMInput llvmMac) := { out with launcher := ⟨[]⟩ }
    ¬ (llvmMutant fun bir => (EmitLLVM.emitBIR (language := language) bir).map patch).Validated := by
  intro patch valid
  let bir := finalReturn llvmMac 42
  let out := (EmitLLVM.emitBIR (language := language) bir).toOption.get (by with_unfolding_all rfl)
  have run : (llvmMutant fun bir => (EmitLLVM.emitBIR (language := language) bir).map patch).run bir =
      .ok (patch out) := by with_unfolding_all rfl
  obtain ⟨_, _, _, launcher, _⟩ := (valid.1 bir _ (finalReturn_wf _) run).2.2.launcherMatches
  cases launcher

theorem d5_mutant_10_llvm_component_defines_main :
    let patch (out : LLVMInput llvmMac) :=
      { out with component := ⟨out.component.items ++ [.define false (.integer .u32) .main []]⟩ }
    ¬ (llvmMutant fun bir => (EmitLLVM.emitBIR (language := language) bir).map patch).Validated := by
  intro patch valid
  let bir := finalReturn llvmMac 42
  let out := (EmitLLVM.emitBIR (language := language) bir).toOption.get (by with_unfolding_all rfl)
  have run : (llvmMutant fun bir => (EmitLLVM.emitBIR (language := language) bir).map patch).run bir =
      .ok (patch out) := by with_unfolding_all rfl
  obtain ⟨diagnostics, _, _, launcher, owns⟩ := (valid.1 bir _ (finalReturn_wf _) run).2.2.launcherMatches
  have inComp : LLVM.Global.main ∈ llvmModuleDefines (patch out).component.items := by
    simp [patch, llvmModuleDefines, llvmItemDefines]
  have inLaunch : LLVM.Global.main ∈ llvmModuleDefines (patch out).launcher.items := by
    rw [launcher, llvmModuleDefines_launcherItems]
    exact List.mem_append_right _ (by simp)
  exact owns.1 .main inComp inLaunch

theorem d5_mutant_11_llvm_spurious_u32_refusal :
    ¬ (llvmMutant (target := llvmLinux.backendTarget) (slots := llvmLinux.maxBIRSlots)
      (stack := llvmLinux.maxImageStackBytes) (work := llvmLinux.maxSSAWork) fun _ =>
        .error (.unsupportedFeature llvmLinux (.unsupportedWidth .u32 mainFn (.instruction ⟨0⟩ 0)))).Validated := by
  intro valid
  have wf := widthArithBIR_wf .u32 llvmLinux (by decide +kernel) rfl
  rcases valid.2 (widthArithBIR .u32 llvmLinux) _ wf rfl with ⟨_, eq⟩ | ⟨_, cause, scan, _⟩
  · cases eq
  · have noneFound : firstUnsupported (language := language) (widthArithBIR .u32 llvmLinux) = none := rfl
    rw [noneFound] at scan
    cases scan

end FinalCarrier

end StageInterfaceControls.D5Backends
