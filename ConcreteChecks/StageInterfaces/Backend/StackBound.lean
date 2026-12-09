import Concrete.Parse
import Concrete.Slice0EndToEnd
import Concrete.Backend.StackBound.Slice0
import ConcreteChecks.StageInterfaces.Slice0EndToEnd
import ConcreteChecks.KernelRefl

/-!
# Registered-Producer Stack-Bound Controls (Round 1)

Exercises `Concrete.Backend.StackBound` and `Concrete.Backend.StackBound.Slice0` through the
registered Slice 0 compiler pipeline (`Registry.pipeline (Slice0EndToEnd.passes profile) route`)
and LCB's real `compileFunction (LCBJob.lcbFunctionJob output.body)`, plus extensible call-graph
controls for calls, bounded/unbounded recursion, and fail-closed refusals.

Every Slice 0 positive and negative control runs on the exact same registered compiler output,
isolating only the budget limit (`maxStackBytes = bound` vs `maxStackBytes = bound - 1`):
1. `fn main() -> u8 { return 20 + 22; }` (exact `Slice0EndToEnd.output` on both `.checked`
   (32 B) and `.unchecked` (64 B)): exact-bound acceptance + `Slice0MachineSoundness`,
   1-byte over-limit refusal citing `ClauseAccepted@1` + 1-step MIR/assembly violation witness,
   and cross-route budget separation at 32 B.
2. `fn main() -> u8 { return 42; }` (0 B frame on both routes): exact zero-frame acceptance at
   `maxStackBytes = 0` + `Slice0MachineSoundness` (0-step assembly attainment, 1-step MIR).
3. `fn main() -> u8 { let a: u8 = 10; let b: u8 = 20; let c: u8 = a + b; return c + 12; }`
   (64 B on `.checked`; 192 B with 4 phi-staging slots on `.unchecked`): exact-bound acceptance
   reflecting LCB's `planFrame` value + phi-staging layout, and `191`-byte refusal isolating
   the budget deficit.
4. Extensible multi-function call-graph controls: acyclic diamond, direct/mutual/nested bounded
   recursion, unpermitted direct & mutual recursion refusals, indirect/unresolved/unmodelled-foreign
   call refusals, premise acceptance/refusal isolation, and duplicate-function refusal.
-/

namespace ConcreteChecks.StageInterfaces.Backend.StackBound

open Concrete Concrete.Contracts Concrete.Interfaces
open Concrete.Backend.LCBJob (lcbFunctionJob)
open Concrete.Backend.StackBound
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.Project
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open LeanCompilerBackend.Verified

universe u v in
private theorem ok_of_isSome {ε : Type u} {α : Type v} {x : Except ε α} (h : x.toOption.isSome = true) :
    x = .ok (x.toOption.get h) := by
  cases x with
  | error _ => cases h
  | ok _ => rfl

private theorem some_ok_of_isSome {ε α : Type} {x : Option (Except ε α)}
    (h : (x.bind (·.toOption)).isSome = true) :
    x = some (.ok ((x.bind (·.toOption)).get h)) := by
  cases x with
  | none => cases h
  | some result =>
    cases result with
    | error _ => cases h
    | ok _ => rfl

private theorem run_next {A R B C : Type} (stage : Stage A R B) (rest : Pipeline B C) (x : A) {y : B}
    (h : stage.run x = .ok y) : (Pipeline.next stage rest).run x = rest.run y := by
  simp only [Pipeline.run, h]

/-- Post-parse suffix of `Registry.pipeline passes route`, definitionally equal to the tail of
`Registry.pipeline` after `lexer` and `parser` so kernel reduction uses the certified sparse
parse witness without re-running the unoptimized parser. -/
private def afterParse {profile : Profile} (passes : Passes slice0 profile) (route : Route) :
    Pipeline (Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start))
      (BackendOutput profile) :=
  let r := registry passes
  let lowering :=
    pipelineAppend r.mirPasses
      (.next r.lowerMemory
        (pipelineAppend r.memoryPasses
          (.next r.buildSSA
            (pipelineAppend r.ssaPasses
              (.next r.buildBIR
                (pipelineAppend r.birPasses (.next r.emit .done)))))))
  let core := match route with
    | .checked => Pipeline.next r.admission.toStage (.next r.lowerCore lowering)
    | .unchecked => Pipeline.next r.eligibility (.next r.typing (.next r.lowerUnchecked lowering))
  .next r.elaborator core

private theorem pipeline_run_eq_afterParse {profile : Profile} (passes : Passes slice0 profile)
    (route : Route) (src : Source) (st : TokenStream)
    (a : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start))
    (hLex : (registry passes).lexer.run src = .ok st)
    (hParse : (registry passes).parser.run st = .ok a) :
    (Registry.pipeline passes route).run src = (afterParse passes route).run a := by
  cases route
  · change (Pipeline.next (registry passes).lexer
      (.next (registry passes).parser (afterParse passes .checked))).run src = _
    rw [run_next _ _ _ hLex, run_next _ _ _ hParse]
  · change (Pipeline.next (registry passes).lexer
      (.next (registry passes).parser (afterParse passes .unchecked))).run src = _
    rw [run_next _ _ _ hLex, run_next _ _ _ hParse]

/-- Derive `checkLCBInputBudget` acceptance algebraically once `(planFrame output.body).frameBytes`
is known, avoiding repeated kernel pipeline re-reduction. -/
private theorem checkLCBInputBudget_ok_of_frameBytes {profile : Profile} {entry : FnId}
    {output : LCBInput profile} {bound limit : Nat}
    (hFrame : (planFrame output.body).frameBytes = bound) (hLe : bound ≤ limit) :
    checkLCBInputBudget entry output limit = .ok ⟨entry, bound, limit, []⟩ := by
  unfold checkLCBInputBudget checkStackBudget lcbInputCallGraph
  rw [show analyzeCallGraph (slice0CallGraph entry output.body) entry =
    .ok ⟨entry, bound, []⟩ by rw [← hFrame]; exact analyzeSlice0_eq entry output.body]
  have hNotGt : ¬ (bound > limit) := Nat.not_lt.mpr hLe
  simp only [hNotGt, ↓reduceIte, List.find?_nil]

/-- Derive `checkLCBInputBudget` over-limit refusal algebraically once
`(planFrame output.body).frameBytes` is known. -/
private theorem checkLCBInputBudget_err_of_frameBytes {profile : Profile} {entry : FnId}
    {output : LCBInput profile} {bound limit : Nat}
    (hFrame : (planFrame output.body).frameBytes = bound) (hGt : bound > limit) :
    checkLCBInputBudget entry output limit = .error (.exceedsBudget entry bound limit) := by
  unfold checkLCBInputBudget checkStackBudget lcbInputCallGraph
  rw [show analyzeCallGraph (slice0CallGraph entry output.body) entry =
    .ok ⟨entry, bound, []⟩ by rw [← hFrame]; exact analyzeSlice0_eq entry output.body]
  simp only [hGt, ↓reduceIte]

/-! ## 1. Registered Slice 0 Controls: `fn main() -> u8 { return 20 + 22; }` (32 B / 64 B) -/

section Add20_22

private theorem addLexed : (Concrete.Lex.lexStream Slice0EndToEnd.source).toOption.isSome = true := by
  decide +kernel

private theorem addParsedSparse :
    ((Concrete.Parse.KernelEval.runEarlySparse
        Slice0EndToEnd.stream.parserView).2.bind (·.toOption)).isSome = true := by
  decide +kernel

private theorem addLexRun :
    (registry Slice0EndToEnd.passes).lexer.run Slice0EndToEnd.source = .ok Slice0EndToEnd.stream := by
  have h := ok_of_isSome addLexed
  exact h

private theorem addParseRun :
    (registry Slice0EndToEnd.passes).parser.run Slice0EndToEnd.stream = .ok Slice0EndToEnd.ast :=
  Concrete.Parse.KernelEval.parserEntry_run_of_sparse (some_ok_of_isSome addParsedSparse)

set_option maxRecDepth 8192 in
private theorem addFast_ok (route : Route) :
    ((afterParse Slice0EndToEnd.passes route).run Slice0EndToEnd.ast).toOption.isSome = true := by
  cases route <;> decide +kernel

private def addFast (route : Route) : LCBInput Slice0EndToEnd.profile :=
  ((afterParse Slice0EndToEnd.passes route).run Slice0EndToEnd.ast).toOption.get (addFast_ok route)

private theorem addFast_eq_output (route : Route) :
    addFast route = Slice0EndToEnd.output route := by
  have h1 : (Registry.pipeline Slice0EndToEnd.passes route).run Slice0EndToEnd.source =
      .ok (addFast route) := by
    rw [pipeline_run_eq_afterParse Slice0EndToEnd.passes route Slice0EndToEnd.source
      Slice0EndToEnd.stream Slice0EndToEnd.ast addLexRun addParseRun]
    exact ok_of_isSome (addFast_ok route)
  exact Except.ok.inj (h1.symm.trans (Slice0EndToEnd.ran route))

set_option maxRecDepth 8192 in
private theorem addCompiledFast_ok (route : Route) :
    (compileFunction (lcbFunctionJob (addFast route).body)).toOption.isSome = true := by
  cases route <;> decide +kernel

/-- Real LCB compiled artifact for `Slice0EndToEnd.output route` (`fn main() -> u8 { return 20 + 22; }`). -/
def addArtifact (route : Route) : FunctionArtifact :=
  (compileFunction (lcbFunctionJob (addFast route).body)).toOption.get (addCompiledFast_ok route)

theorem addCompiled (route : Route) :
    compileFunction (lcbFunctionJob (Slice0EndToEnd.output route).body) = .ok (addArtifact route) := by
  rw [← addFast_eq_output route]
  exact ok_of_isSome (addCompiledFast_ok route)

set_option maxRecDepth 8192 in
private theorem add_checked_frameBytes_fast :
    (planFrame (addFast .checked).body).frameBytes = 32 := by
  decide +kernel

set_option maxRecDepth 8192 in
private theorem add_unchecked_frameBytes_fast :
    (planFrame (addFast .unchecked).body).frameBytes = 64 := by
  decide +kernel

theorem add_checked_frameBytes :
    (planFrame (Slice0EndToEnd.output .checked).body).frameBytes = 32 := by
  rw [← addFast_eq_output .checked]; exact add_checked_frameBytes_fast

theorem add_unchecked_frameBytes :
    (planFrame (Slice0EndToEnd.output .unchecked).body).frameBytes = 64 := by
  rw [← addFast_eq_output .unchecked]; exact add_unchecked_frameBytes_fast

/-- Exact `planFrame` bounds computed through `analyzeSlice0`: 32 B (`.checked`), 64 B (`.unchecked`). -/
theorem add_checked_bound :
    analyzeSlice0 slice0EntryId (Slice0EndToEnd.output .checked).body = .ok ⟨slice0EntryId, 32, []⟩ := by
  rw [analyzeSlice0_eq, add_checked_frameBytes]

theorem add_unchecked_bound :
    analyzeSlice0 slice0EntryId (Slice0EndToEnd.output .unchecked).body = .ok ⟨slice0EntryId, 64, []⟩ := by
  rw [analyzeSlice0_eq, add_unchecked_frameBytes]

/-- Positive control (exact bound, `.checked`): `maxStackBytes = 32` is accepted. -/
theorem add_checked_exact_accepted :
    checkLCBInputBudget slice0EntryId (Slice0EndToEnd.output .checked) 32 =
      .ok ⟨slice0EntryId, 32, 32, []⟩ :=
  checkLCBInputBudget_ok_of_frameBytes add_checked_frameBytes (Nat.le_refl 32)

/-- Soundness theorem instantiated on the exact registered `.checked` output and LCB artifact. -/
theorem add_checked_exact_sound :
    Slice0MachineSoundness slice0EntryId (Slice0EndToEnd.output .checked).body (addArtifact .checked) 32
      ⟨slice0EntryId, 32, 32, []⟩ :=
  lcbInput_sound_lcb_machine (addCompiled .checked) add_checked_exact_accepted

/-- Negative control (over-limit by 1 byte, `.checked`): the EXACT same registered output fails
at `maxStackBytes = 31`, citing `ClauseAccepted@1`, refuting `ClauseAccepted`, and witnessing
a 1-step MIR and assembly exceedance over 31 bytes. -/
theorem add_checked_overlimit_refused :
    checkLCBInputBudget slice0EntryId (Slice0EndToEnd.output .checked) 31 =
      .error (.exceedsBudget slice0EntryId 32 31) :=
  checkLCBInputBudget_err_of_frameBytes add_checked_frameBytes (by omega)

theorem add_checked_overlimit_witness :
    31 < (planFrame (Slice0EndToEnd.output .checked).body).frameBytes ∧
    (StackBudgetRefusal.exceedsBudget slice0EntryId 32 31).ruleId = clauseRule ∧
    validateRule (StackBudgetRefusal.exceedsBudget slice0EntryId 32 31).ruleId =
      some registeredStackPolicyRule ∧
    ¬ ClauseAccepted (⟨.maxStackBytes 31, []⟩,
        stackOnlyFacts slice0EntryId (analyzeSlice0 slice0EntryId (Slice0EndToEnd.output .checked).body)) ∧
    (∀ args s, Machine.EntryState (addArtifact .checked).code.stackMIR.parameters args
        (addArtifact .checked).code.stackMIR.layout.frameBytes false s →
      ∃ t, Machine.Step (Machine.stepMIR (addArtifact .checked).code.stackMIR) s t ∧
        31 < stackDepth t.data) ∧
    (∀ args s, Machine.EntryState (addArtifact .checked).code.assembly.parameters args
        (addArtifact .checked).code.assembly.frameBytes true s →
      ∃ t, Machine.Step (Machine.stepAssembly (addArtifact .checked).code.assembly) s t ∧
        31 < stackDepth t.data) := by
  obtain ⟨hLt, _, hRule, hVal, hNot, hMach⟩ := slice0_refusal_sound add_checked_overlimit_refused
  obtain ⟨hMir, hAsm⟩ := hMach (addArtifact .checked) (addCompiled .checked)
  exact ⟨hLt, hRule, hVal, hNot, hMir, hAsm⟩

/-- Positive control (exact bound, `.unchecked`): `maxStackBytes = 64` is accepted and sound. -/
theorem add_unchecked_exact_accepted :
    checkLCBInputBudget slice0EntryId (Slice0EndToEnd.output .unchecked) 64 =
      .ok ⟨slice0EntryId, 64, 64, []⟩ :=
  checkLCBInputBudget_ok_of_frameBytes add_unchecked_frameBytes (Nat.le_refl 64)

theorem add_unchecked_exact_sound :
    Slice0MachineSoundness slice0EntryId (Slice0EndToEnd.output .unchecked).body (addArtifact .unchecked) 64
      ⟨slice0EntryId, 64, 64, []⟩ :=
  lcbInput_sound_lcb_machine (addCompiled .unchecked) add_unchecked_exact_accepted

/-- Negative control (over-limit by 1 byte, `.unchecked`): `maxStackBytes = 63` is refused. -/
theorem add_unchecked_overlimit_refused :
    checkLCBInputBudget slice0EntryId (Slice0EndToEnd.output .unchecked) 63 =
      .error (.exceedsBudget slice0EntryId 64 63) :=
  checkLCBInputBudget_err_of_frameBytes add_unchecked_frameBytes (by omega)

theorem add_unchecked_overlimit_rule :
    (StackBudgetRefusal.exceedsBudget slice0EntryId 64 63).ruleId = clauseRule ∧
    ¬ ClauseAccepted (⟨.maxStackBytes 63, []⟩,
        stackOnlyFacts slice0EntryId (analyzeSlice0 slice0EntryId (Slice0EndToEnd.output .unchecked).body)) := by
  obtain ⟨_, _, hRule, _, hNot, _⟩ := slice0_refusal_sound add_unchecked_overlimit_refused
  exact ⟨hRule, hNot⟩

/-- Cross-route budget separation: at 32 B, `.checked` (32 B) is accepted while `.unchecked`
(64 B) is refused with `ClauseAccepted@1` on the exact same `.con` source. -/
theorem add_unchecked_refused_at_32 :
    checkLCBInputBudget slice0EntryId (Slice0EndToEnd.output .unchecked) 32 =
      .error (.exceedsBudget slice0EntryId 64 32) :=
  checkLCBInputBudget_err_of_frameBytes add_unchecked_frameBytes (by omega)

end Add20_22

/-! ## 2. Registered Slice 0 Zero-Frame Control: `fn main() -> u8 { return 42; }` (0 B) -/

section ZeroFrame

def constSource : Source :=
  ⟨Project.singleton mainSourcePath
    (SourceText.ofBytes "fn main() -> u8 { return 42; }".toUTF8.toList), ⟨0⟩, slice0⟩

private theorem constLexed : (Concrete.Lex.lexStream constSource).toOption.isSome = true := by
  decide +kernel

def constStream : TokenStream := (Concrete.Lex.lexStream constSource).toOption.get constLexed

private theorem constParsedSparse :
    ((Concrete.Parse.KernelEval.runEarlySparse constStream.parserView).2.bind (·.toOption)).isSome = true := by
  decide +kernel

def constAst : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start) :=
  ((Concrete.Parse.KernelEval.runEarlySparse constStream.parserView).2.bind (·.toOption)).get constParsedSparse

private theorem constLexRun :
    (registry Slice0EndToEnd.passes).lexer.run constSource = .ok constStream :=
  ok_of_isSome constLexed

private theorem constParseRun :
    (registry Slice0EndToEnd.passes).parser.run constStream = .ok constAst :=
  Concrete.Parse.KernelEval.parserEntry_run_of_sparse (some_ok_of_isSome constParsedSparse)

set_option maxRecDepth 8192 in
private theorem constFast_ok (route : Route) :
    ((afterParse Slice0EndToEnd.passes route).run constAst).toOption.isSome = true := by
  cases route <;> decide +kernel

def constOutput (route : Route) : LCBInput Slice0EndToEnd.profile :=
  ((afterParse Slice0EndToEnd.passes route).run constAst).toOption.get (constFast_ok route)

theorem constRan (route : Route) :
    (Registry.pipeline Slice0EndToEnd.passes route).run constSource = .ok (constOutput route) := by
  rw [pipeline_run_eq_afterParse Slice0EndToEnd.passes route constSource constStream constAst
    constLexRun constParseRun]
  exact ok_of_isSome (constFast_ok route)

set_option maxRecDepth 8192 in
private theorem constCompiled_ok (route : Route) :
    (compileFunction (lcbFunctionJob (constOutput route).body)).toOption.isSome = true := by
  cases route <;> decide +kernel

def constArtifact (route : Route) : FunctionArtifact :=
  (compileFunction (lcbFunctionJob (constOutput route).body)).toOption.get (constCompiled_ok route)

theorem constCompiled (route : Route) :
    compileFunction (lcbFunctionJob (constOutput route).body) = .ok (constArtifact route) :=
  ok_of_isSome (constCompiled_ok route)

set_option maxRecDepth 8192 in
theorem const_frameBytes (route : Route) :
    (planFrame (constOutput route).body).frameBytes = 0 := by
  cases route <;> decide +kernel

/-- Zero-frame exactness control: `return 42;` compiles to a 0-byte frame on both routes,
passes even at `maxStackBytes = 0`, and meets `Slice0MachineSoundness`. -/
theorem const_zero_frame_accepted (route : Route) :
    checkLCBInputBudget slice0EntryId (constOutput route) 0 =
      .ok ⟨slice0EntryId, 0, 0, []⟩ :=
  checkLCBInputBudget_ok_of_frameBytes (const_frameBytes route) (Nat.le_refl 0)

theorem const_zero_frame_sound (route : Route) :
    Slice0MachineSoundness slice0EntryId (constOutput route).body (constArtifact route) 0
      ⟨slice0EntryId, 0, 0, []⟩ :=
  lcbInput_sound_lcb_machine (constCompiled route) (const_zero_frame_accepted route)

end ZeroFrame

/-! ## 3. Registered Slice 0 Multi-Let / Phi-Staging Control (64 B / 192 B) -/

section MultiLetPhi

def letSource : Source :=
  ⟨Project.singleton mainSourcePath
    (SourceText.ofBytes
      "fn main() -> u8 { let a: u8 = 10; let b: u8 = 20; let c: u8 = a + b; return c + 12; }".toUTF8.toList),
    ⟨0⟩, slice0⟩

abbrev letProfile : Profile := Concrete.Slice0EndToEnd.LCBProfile .aarch64Macos 16 4096 1000000

abbrev letPasses : Passes slice0 letProfile := Concrete.Slice0EndToEnd.passes letProfile

private theorem letLexed : (Concrete.Lex.lexStream letSource).toOption.isSome = true := by
  decide +kernel

def letStream : TokenStream := (Concrete.Lex.lexStream letSource).toOption.get letLexed

private theorem letParsedSparse :
    ((Concrete.Parse.KernelEval.runEarlySparse letStream.parserView).2.bind (·.toOption)).isSome = true := by
  decide +kernel

def letAst : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start) :=
  ((Concrete.Parse.KernelEval.runEarlySparse letStream.parserView).2.bind (·.toOption)).get letParsedSparse

private theorem letLexRun :
    (registry letPasses).lexer.run letSource = .ok letStream :=
  ok_of_isSome letLexed

private theorem letParseRun :
    (registry letPasses).parser.run letStream = .ok letAst :=
  Concrete.Parse.KernelEval.parserEntry_run_of_sparse (some_ok_of_isSome letParsedSparse)

set_option maxRecDepth 16384 in
private theorem letFast_ok (route : Route) :
    ((afterParse letPasses route).run letAst).toOption.isSome = true := by
  cases route <;> decide +kernel

def letOutput (route : Route) : LCBInput letProfile :=
  ((afterParse letPasses route).run letAst).toOption.get (letFast_ok route)

theorem letRan (route : Route) :
    (Registry.pipeline letPasses route).run letSource = .ok (letOutput route) := by
  rw [pipeline_run_eq_afterParse letPasses route letSource letStream letAst letLexRun letParseRun]
  exact ok_of_isSome (letFast_ok route)

set_option maxRecDepth 16384 in
private theorem letCompiled_ok (route : Route) :
    (compileFunction (lcbFunctionJob (letOutput route).body)).toOption.isSome = true := by
  cases route <;> decide +kernel

def letArtifact (route : Route) : FunctionArtifact :=
  (compileFunction (lcbFunctionJob (letOutput route).body)).toOption.get (letCompiled_ok route)

theorem letCompiled (route : Route) :
    compileFunction (lcbFunctionJob (letOutput route).body) = .ok (letArtifact route) :=
  ok_of_isSome (letCompiled_ok route)

set_option maxRecDepth 16384 in
/-- Unchecked lowering of `let3` allocates 19 value slots and 4 phi-staging slots in `planFrame`,
yielding `((8 * (19 + 4) + 15) / 16) * 16 = 192` bytes (vs 64 bytes on `.checked`). -/
theorem let_unchecked_has_phi_staging :
    (planFrame (letOutput .unchecked).body).stageOffsets.size = 4 ∧
    (planFrame (letOutput .unchecked).body).frameBytes = 192 := by
  decide +kernel

set_option maxRecDepth 16384 in
theorem let_checked_frameBytes :
    (planFrame (letOutput .checked).body).frameBytes = 64 := by
  decide +kernel

theorem let_unchecked_exact_accepted :
    checkLCBInputBudget slice0EntryId (letOutput .unchecked) 192 =
      .ok ⟨slice0EntryId, 192, 192, []⟩ :=
  checkLCBInputBudget_ok_of_frameBytes let_unchecked_has_phi_staging.2 (Nat.le_refl 192)

theorem let_unchecked_exact_sound :
    Slice0MachineSoundness slice0EntryId (letOutput .unchecked).body (letArtifact .unchecked) 192
      ⟨slice0EntryId, 192, 192, []⟩ :=
  lcbInput_sound_lcb_machine (letCompiled .unchecked) let_unchecked_exact_accepted

theorem let_unchecked_overlimit_refused :
    checkLCBInputBudget slice0EntryId (letOutput .unchecked) 191 =
      .error (.exceedsBudget slice0EntryId 192 191) :=
  checkLCBInputBudget_err_of_frameBytes let_unchecked_has_phi_staging.2 (by omega)

theorem let_unchecked_overlimit_witness :
    191 < (planFrame (letOutput .unchecked).body).frameBytes ∧
    (StackBudgetRefusal.exceedsBudget slice0EntryId 192 191).ruleId = clauseRule ∧
    (∀ args s, Machine.EntryState (letArtifact .unchecked).code.assembly.parameters args
        (letArtifact .unchecked).code.assembly.frameBytes true s →
      ∃ t, Machine.Step (Machine.stepAssembly (letArtifact .unchecked).code.assembly) s t ∧
        191 < stackDepth t.data) := by
  obtain ⟨hLt, _, hRule, _, _, hMach⟩ := slice0_refusal_sound let_unchecked_overlimit_refused
  obtain ⟨_, hAsm⟩ := hMach (letArtifact .unchecked) (letCompiled .unchecked)
  exact ⟨hLt, hRule, hAsm⟩

theorem let_checked_exact_accepted :
    checkLCBInputBudget slice0EntryId (letOutput .checked) 64 =
      .ok ⟨slice0EntryId, 64, 64, []⟩ :=
  checkLCBInputBudget_ok_of_frameBytes let_checked_frameBytes (Nat.le_refl 64)

theorem let_checked_exact_sound :
    Slice0MachineSoundness slice0EntryId (letOutput .checked).body (letArtifact .checked) 64
      ⟨slice0EntryId, 64, 64, []⟩ :=
  lcbInput_sound_lcb_machine (letCompiled .checked) let_checked_exact_accepted

end MultiLetPhi

/-! ## 4. Extensible Multi-Function Call-Graph and Recursion Controls -/

section CallGraphControls

private def fnId (name : String) : FnId := ⟨slice0EntryId.module, ⟨name⟩⟩

private def premForeign : PremiseId :=
  ⟨.foreignFunction, .package slice0EntryId.module.package ⟨⟨"concrete_rt_write_all"⟩⟩⟩

private def fnMain : FnId := fnId "main"
private def fnF : FnId := fnId "f"
private def fnG : FnId := fnId "g"
private def fnH : FnId := fnId "h"

/-- Acyclic diamond: `main (32)` → `f (48, ov 16)` → `h (64, ov 16)` (176 B) vs
`main (32)` → `g (80, ov 16)` → `h (64, ov 16)` (208 B). Worst-case bound = 208 B. -/
private def diamondGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnF 16, .direct fnG 16] }
      , { id := fnF, frameBytes := 48, recursion := .forbidden,
          calls := [.direct fnH 16] }
      , { id := fnG, frameBytes := 80, recursion := .forbidden,
          calls := [.direct fnH 16] }
      , { id := fnH, frameBytes := 64, recursion := .forbidden, calls := [] } ] }

theorem diamond_exact_bound :
    checkStackBudget diamondGraph fnMain 208 [] = .ok ⟨fnMain, 208, 208, []⟩ := by
  decide

theorem diamond_overlimit_refused :
    checkStackBudget diamondGraph fnMain 207 [] = .error (.exceedsBudget fnMain 208 207) := by
  decide

/-- Concrete dynamic `CallStack` along `main → g → h` attains the exact 208 B bound and
instantiates `checkStackBudget_callStack_sound`. -/
theorem diamond_callStack_tight :
    let cs : CallStack := .frame fnMain 32 16 (.frame fnG 80 16 (.leaf fnH 64))
    cs.totalBytes = 208 ∧ cs.totalBytes ≤ 208 := by
  let cs : CallStack := .frame fnMain 32 16 (.frame fnG 80 16 (.leaf fnH 64))
  have hVal : cs.Valid diamondGraph := by
    simp [cs, CallStack.Valid, diamondGraph, CallGraph.lookup, CallStack.root,
      fnMain, fnF, fnG, fnH, fnId]
  have hRec : cs.RespectsRecursion diamondGraph := by
    simp [cs, CallStack.RespectsRecursion, CallStack.RespectsRecursionAux,
      diamondGraph, CallGraph.lookup, CallStack.countBefore, RecursionPolicy.maxActivations,
      fnMain, fnF, fnG, fnH, fnId]
  have hBound := (checkStackBudget_callStack_sound diamond_exact_bound rfl hVal hRec).1
  exact ⟨rfl, hBound⟩

/-- Direct recursion without variant permission is refused fail-closed citing `ClauseAccepted@1`. -/
private def forbiddenSelfRecGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnMain 16] } ] }

theorem forbidden_self_rec_refused :
    checkStackBudget forbiddenSelfRecGraph fnMain 4096 [] =
      .error (.noBound fnMain 4096 (.unboundedRecursion fnMain)) := by
  decide

theorem forbidden_self_rec_cites_rule :
    (StackBudgetRefusal.noBound fnMain 4096 (.unboundedRecursion fnMain)).ruleId = clauseRule ∧
    ¬ ClauseAccepted (⟨.maxStackBytes 4096, []⟩,
        stackOnlyFacts fnMain (analyzeCallGraph forbiddenSelfRecGraph fnMain)) := by
  have hm := checkStackBudget_matches_checkClause forbiddenSelfRecGraph fnMain 4096 []
  rw [forbidden_self_rec_refused] at hm
  exact ⟨hm.1, hm.2.2.2⟩

/-- Direct recursion WITH declared variant depth `maxDepth = 3`:
`3 * (32 + 16) + 32 = 176` B (4 simultaneous activations). -/
private def boundedSelfRecGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .bounded 3,
          calls := [.direct fnMain 16] } ] }

theorem bounded_self_rec_exact :
    checkStackBudget boundedSelfRecGraph fnMain 176 [] = .ok ⟨fnMain, 176, 176, []⟩ := by
  decide

theorem bounded_self_rec_overlimit :
    checkStackBudget boundedSelfRecGraph fnMain 175 [] =
      .error (.exceedsBudget fnMain 176 175) := by
  decide

theorem bounded_self_rec_callStack_tight :
    let cs : CallStack :=
      .frame fnMain 32 16 (.frame fnMain 32 16 (.frame fnMain 32 16 (.leaf fnMain 32)))
    cs.totalBytes = 176 ∧ cs.totalBytes ≤ 176 := by
  let cs : CallStack :=
    .frame fnMain 32 16 (.frame fnMain 32 16 (.frame fnMain 32 16 (.leaf fnMain 32)))
  have hVal : cs.Valid boundedSelfRecGraph := by
    simp [cs, CallStack.Valid, boundedSelfRecGraph, CallGraph.lookup, CallStack.root]
  have hRec : cs.RespectsRecursion boundedSelfRecGraph := by
    simp [cs, CallStack.RespectsRecursion, CallStack.RespectsRecursionAux,
      boundedSelfRecGraph, CallGraph.lookup, CallStack.countBefore, RecursionPolicy.maxActivations,
      dropUntil]
  have hBound := (checkStackBudget_callStack_sound bounded_self_rec_exact rfl hVal hRec).1
  exact ⟨rfl, hBound⟩

/-- Mutual recursion `main ↔ f` without permission is refused fail-closed. -/
private def forbiddenMutualGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnF 16] }
      , { id := fnF, frameBytes := 48, recursion := .forbidden,
          calls := [.direct fnMain 16] } ] }

theorem forbidden_mutual_refused :
    checkStackBudget forbiddenMutualGraph fnMain 4096 [] =
      .error (.noBound fnMain 4096 (.unboundedRecursion fnMain)) := by
  decide

/-- Mutual recursion `main (.bounded 2) ↔ f (.forbidden)` with exit path through `f → h (16)`:
cycle weight = `32 + (16 + 48 + 16) = 112`; exit weight from `main` = `32 + 16 + 48 + 16 + 16 = 128`;
total = `2 * 112 + 128 = 352` B. -/
private def boundedMutualGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .bounded 2,
          calls := [.direct fnF 16] }
      , { id := fnF, frameBytes := 48, recursion := .forbidden,
          calls := [.direct fnMain 16, .direct fnH 16] }
      , { id := fnH, frameBytes := 16, recursion := .forbidden, calls := [] } ] }

theorem bounded_mutual_exact :
    checkStackBudget boundedMutualGraph fnMain 352 [] = .ok ⟨fnMain, 352, 352, []⟩ := by
  decide

theorem bounded_mutual_overlimit :
    checkStackBudget boundedMutualGraph fnMain 351 [] =
      .error (.exceedsBudget fnMain 352 351) := by
  decide

/-- Nested bounded recursion: `main (.bounded 2)` calls `f (.bounded 1)` which recurses into
`f` and also calls back to `main`.
Inner cycle at `f`: `1 * (48 + 16) = 64`; `f` back-edge to `main` = `64 + 48 + 16 = 128`,
`f` exit = `64 + 48 = 112`.
Outer cycle at `main`: self-edge = `16 + 128 = 144`, `2 * (32 + 144) + 32 + (16 + 112) = 512` B. -/
private def nestedBoundedGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .bounded 2,
          calls := [.direct fnF 16] }
      , { id := fnF, frameBytes := 48, recursion := .bounded 1,
          calls := [.direct fnF 16, .direct fnMain 16] } ] }

theorem nested_bounded_exact :
    checkStackBudget nestedBoundedGraph fnMain 512 [] = .ok ⟨fnMain, 512, 512, []⟩ := by
  decide

theorem nested_bounded_overlimit :
    checkStackBudget nestedBoundedGraph fnMain 511 [] =
      .error (.exceedsBudget fnMain 512 511) := by
  decide

/-- Indirect call refuses fail-closed. -/
private def indirectCallGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden, calls := [.indirect] } ] }

theorem indirect_call_refused :
    checkStackBudget indirectCallGraph fnMain 4096 [] =
      .error (.noBound fnMain 4096 (.indirectCall fnMain)) := by
  decide

/-- Unresolved callee refuses fail-closed. -/
private def unresolvedCallGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnH 16] } ] }

theorem unresolved_call_refused :
    checkStackBudget unresolvedCallGraph fnMain 4096 [] =
      .error (.noBound fnMain 4096 (.unresolvedCallee (some fnMain) fnH)) := by
  decide

/-- Unmodelled foreign call (`boundBytes = none`) refuses fail-closed. -/
private def unmodelledForeignGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.foreign "puts" 16 none] } ] }

theorem unmodelled_foreign_refused :
    checkStackBudget unmodelledForeignGraph fnMain 4096 [] =
      .error (.noBound fnMain 4096 (.foreignCall fnMain "puts")) := by
  decide

/-- Modelled foreign call isolates premise acceptance: rejected when `allowed = []`, accepted
at exact bound `32 + 16 + 128 = 176` when `allowed = [premForeign]`, refused at `175` even when
`premForeign` is allowed. -/
private def modelledForeignGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.foreign "concrete_rt_write_all" 16 (some (128, premForeign))] } ] }

theorem modelled_foreign_unaccepted_premise_refused :
    checkStackBudget modelledForeignGraph fnMain 176 [] =
      .error (.unacceptedPremise fnMain 176 176 premForeign) := by
  decide

theorem modelled_foreign_accepted_with_premise :
    checkStackBudget modelledForeignGraph fnMain 176 [premForeign] =
      .ok ⟨fnMain, 176, 176, [premForeign]⟩ := by
  decide

theorem modelled_foreign_overlimit_refused :
    checkStackBudget modelledForeignGraph fnMain 175 [premForeign] =
      .error (.exceedsBudget fnMain 176 175) := by
  decide

/-- Duplicate function entry in `CallGraph` refuses fail-closed. -/
private def duplicateFnGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden, calls := [] }
      , { id := fnMain, frameBytes := 64, recursion := .forbidden, calls := [] } ] }

theorem duplicate_fn_refused :
    checkStackBudget duplicateFnGraph fnMain 4096 [] =
      .error (.noBound fnMain 4096 (.duplicateFunction fnMain)) := by
  decide

end CallGraphControls

end ConcreteChecks.StageInterfaces.Backend.StackBound
