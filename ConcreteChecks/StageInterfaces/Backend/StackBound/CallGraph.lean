import Concrete.Backend.StackBound.Slice0Check

/-!
# Call-graph analyzer controls

Controls 2 and 4 of `ConcreteChecks.StageInterfaces.Backend.StackBound`: entry-order invariance,
OD82 SCC recursion, fail-closed call-graph refusals, premise collection, the certificate's
header, operand, guard-order and index checks, and the backend-parametric `FrameSizeSource`
controls. Each is a closed evaluation of the analyzer (`analyzeCallGraph`, `checkStackBudget`,
`checkBudgetWithSource`) on a small graph, or a theorem instantiated on one.
-/

namespace ConcreteChecks.StageInterfaces.Backend.StackBound

open Concrete Concrete.Backend.StackBound
open ConcreteSpec.Core ConcreteSpec.Project

/-! ## F1 Entry-Order Invariance, OD82 SCC Recursion, and Fail-Closed Call-Graph Controls -/

section CallGraphControls

/-- A function of the Slice 0 entry's module, by local name (shared with the scale controls). -/
def fnId (name : String) : FnId := ⟨slice0EntryId.module, ⟨name⟩⟩

private def premForeign : PremiseId :=
  ⟨.foreignFunction, .package slice0EntryId.module.package ⟨⟨"concrete_rt_write_all"⟩⟩⟩

def fnMain : FnId := fnId "main"
private def fnA : FnId := fnId "a"
private def fnB : FnId := fnId "b"
private def fnF : FnId := fnId "f"
private def fnG : FnId := fnId "g"
private def fnH : FnId := fnId "h"
private def fnWrapAB : FnId := fnId "wrap_ab"
private def fnWrapBA : FnId := fnId "wrap_ba"
private def fnWrapA : FnId := fnId "wrap_a"
private def fnWrapB : FnId := fnId "wrap_b"

/-- Reviewer's F1 reproducer: mutual recursion `a ↔ b` where `a` declares the component's sole
OD82 measure `.bounded 3` and `b` is `.forbidden`, with exit `b → h`.
* `maxInEdge({a, b}) = max(32 + 16, 48 + 16) = 64`
* `maxExit({a, b}) = max(32, 48 + 16 + 16) = 80`
* `compBound({a, b}) = 3 * 64 + 80 = 272` bytes
Entering at `a` or `b` gives `272`; each wrapper (`wrap [a, b]`, `wrap [b, a]`, `wrap [a]`,
`wrap [b]`: frame `16`, call overhead `16`) gives `16 + 16 + 272 = 304`, whichever member it calls
and in whichever order. -/
private def mutualOrderGraph : CallGraph :=
  { functions :=
      [ { id := fnA, frameBytes := 32, recursion := .bounded 3,
          calls := [.direct fnB 16] }
      , { id := fnB, frameBytes := 48, recursion := .forbidden,
          calls := [.direct fnA 16, .direct fnH 16] }
      , { id := fnH, frameBytes := 16, recursion := .forbidden, calls := [] }
      , { id := fnWrapAB, frameBytes := 16, recursion := .forbidden,
          calls := [.direct fnA 16, .direct fnB 16] }
      , { id := fnWrapBA, frameBytes := 16, recursion := .forbidden,
          calls := [.direct fnB 16, .direct fnA 16] }
      , { id := fnWrapA, frameBytes := 16, recursion := .forbidden,
          calls := [.direct fnA 16] }
      , { id := fnWrapB, frameBytes := 16, recursion := .forbidden,
          calls := [.direct fnB 16] } ] }

theorem f1_reproducer_entry_a :
    analyzeCallGraph mutualOrderGraph fnA = .ok ⟨fnA, 272, []⟩ := by
  decide

theorem f1_reproducer_entry_b :
    analyzeCallGraph mutualOrderGraph fnB = .ok ⟨fnB, 272, []⟩ := by
  decide

theorem f1_reproducer_wrapper_ab :
    analyzeCallGraph mutualOrderGraph fnWrapAB = .ok ⟨fnWrapAB, 304, []⟩ := by
  decide

theorem f1_reproducer_wrapper_ba :
    analyzeCallGraph mutualOrderGraph fnWrapBA = .ok ⟨fnWrapBA, 304, []⟩ := by
  decide

theorem f1_reproducer_wrapper_a :
    analyzeCallGraph mutualOrderGraph fnWrapA = .ok ⟨fnWrapA, 304, []⟩ := by
  decide

theorem f1_reproducer_wrapper_b :
    analyzeCallGraph mutualOrderGraph fnWrapB = .ok ⟨fnWrapB, 304, []⟩ := by
  decide

/-- Policy acceptance and 1-byte over-limit refusal agree from both `a` and `b`. -/
theorem f1_reproducer_budget_entry_b :
    checkStackBudget mutualOrderGraph fnB 272 [] = .ok ⟨fnB, 272, 272, []⟩ ∧
    checkStackBudget mutualOrderGraph fnB 271 [] =
      .error ⟨⟨fnB, .maxStackBytes 271, .function, .contradicted⟩, some 272, none⟩ := by
  decide

/-- Concrete dynamic `CallStack` entering `a ↔ b` at `b` (`b → a → b → a`, 3 in-SCC edges =
`48+16 + 32+16 + 48+16 + 32 = 208 ≤ 272`) instantiating `checkStackBudget_callStack_sound` with
canonical `SameSCC` `RespectsRecursion`. -/
theorem f1_reproducer_callStack_from_b :
    let cs : CallStack :=
      .frame fnB 48 16 (.frame fnA 32 16 (.frame fnB 48 16 (.leaf fnA 32)))
    cs.totalBytes = 208 ∧ cs.totalBytes ≤ 272 := by
  let cs : CallStack :=
    .frame fnB 48 16 (.frame fnA 32 16 (.frame fnB 48 16 (.leaf fnA 32)))
  have hAB : DirectEdge mutualOrderGraph fnA fnB :=
    ⟨{ id := fnA, frameBytes := 32, recursion := .bounded 3, calls := [.direct fnB 16] }, 16,
      by decide, List.Mem.head _⟩
  have hBA : DirectEdge mutualOrderGraph fnB fnA :=
    ⟨{ id := fnB, frameBytes := 48, recursion := .forbidden,
       calls := [.direct fnA 16, .direct fnH 16] }, 16, by decide, List.Mem.head _⟩
  have hSameAB : SameSCC mutualOrderGraph fnA fnB :=
    ⟨.step hAB (.refl _), .step hBA (.refl _)⟩
  have hSameBA : SameSCC mutualOrderGraph fnB fnA := hSameAB.symm
  have hLookA : mutualOrderGraph.lookup fnA =
      some { id := fnA, frameBytes := 32, recursion := .bounded 3, calls := [.direct fnB 16] } := by
    decide
  have hVal : cs.Valid mutualOrderGraph := by
    simp [cs, CallStack.Valid, mutualOrderGraph, CallGraph.lookup, CallStack.root,
      fnA, fnB, fnH, fnId]
  have hRec : cs.RespectsRecursion mutualOrderGraph := by
    refine ⟨?_, ?_, ?_, trivial⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnA, _, 3, hSameBA, hLookA, rfl, by omega⟩
        | step _ h2 =>
          cases h2 with
          | single => exact .inr ⟨fnA, _, 3, hSameBA, hLookA, rfl, by omega⟩
          | step _ h3 =>
            cases h3 with
            | single => exact .inr ⟨fnA, _, 3, hSameBA, hLookA, rfl, by omega⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnA, _, 3, SameSCC.refl _ _, hLookA, rfl, by omega⟩
        | step _ h2 =>
          cases h2 with
          | single => exact .inr ⟨fnA, _, 3, SameSCC.refl _ _, hLookA, rfl, by omega⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnA, _, 3, hSameBA, hLookA, rfl, by omega⟩
  have hBound := (checkStackBudget_callStack_sound f1_reproducer_budget_entry_b.1 rfl hVal hRec).1
  exact ⟨rfl, hBound⟩

/-- OD82 two-variants-in-same-SCC refusal: both `a` and `b` declare `.bounded` in the same SCC
`{a, b}`, so `analyzeCallGraph` refuses fail-closed with `.multipleComponentVariants [fnA, fnB]`
regardless of whether entered at `a` or `b`. -/
private def twoVariantsSameSCCGraph : CallGraph :=
  { functions :=
      [ { id := fnA, frameBytes := 32, recursion := .bounded 2,
          calls := [.direct fnB 16] }
      , { id := fnB, frameBytes := 48, recursion := .bounded 1,
          calls := [.direct fnB 16, .direct fnA 16] } ] }

theorem od82_multiple_variants_refused_from_both_entries :
    analyzeCallGraph twoVariantsSameSCCGraph fnA = .error (.multipleComponentVariants [fnA, fnB]) ∧
    analyzeCallGraph twoVariantsSameSCCGraph fnB = .error (.multipleComponentVariants [fnA, fnB]) ∧
    checkStackBudget twoVariantsSameSCCGraph fnA 4096 [] =
      .error ⟨⟨fnA, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.multipleComponentVariants [fnA, fnB])⟩ := by
  decide

/-- Distinct nested recursive SCCs: outer SCC `{main}` (`.bounded 2`, self-loop + call to `f`)
calling inner SCC `{f}` (`.bounded 1`, self-loop + call to `h`):
* inner SCC `{f}`: `1 * (48 + 16) + (48 + 16 + 16) = 144` B
* outer SCC `{main}`: `2 * (32 + 16) + (32 + 16 + 144) = 288` B -/
private def nestedSCCGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .bounded 2,
          calls := [.direct fnMain 16, .direct fnF 16] }
      , { id := fnF, frameBytes := 48, recursion := .bounded 1,
          calls := [.direct fnF 16, .direct fnH 16] }
      , { id := fnH, frameBytes := 16, recursion := .forbidden, calls := [] } ] }

theorem nested_scc_exact_and_overlimit :
    checkStackBudget nestedSCCGraph fnMain 288 [] = .ok ⟨fnMain, 288, 288, []⟩ ∧
    checkStackBudget nestedSCCGraph fnMain 287 [] =
      .error ⟨⟨fnMain, .maxStackBytes 287, .function, .contradicted⟩, some 288, none⟩ := by
  decide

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
    checkStackBudget diamondGraph fnMain 207 [] =
      .error ⟨⟨fnMain, .maxStackBytes 207, .function, .contradicted⟩, some 208, none⟩ := by
  decide

theorem diamond_callStack_tight :
    let cs : CallStack := .frame fnMain 32 16 (.frame fnG 80 16 (.leaf fnH 64))
    cs.totalBytes = 208 ∧ cs.totalBytes ≤ 208 := by
  let cs : CallStack := .frame fnMain 32 16 (.frame fnG 80 16 (.leaf fnH 64))
  have hVal : cs.Valid diamondGraph := by
    simp [cs, CallStack.Valid, diamondGraph, CallGraph.lookup, CallStack.root,
      fnMain, fnF, fnG, fnH, fnId]
  have hNoOutH : ∀ u, DirectEdge diamondGraph fnH u → False := by
    intro u ⟨fn, ov, hLook, hCall⟩
    have hEq : fn = ⟨fnH, 64, .forbidden, []⟩ := by
      have h : diamondGraph.lookup fnH = some ⟨fnH, 64, .forbidden, []⟩ := by decide
      rw [h] at hLook; exact (Option.some.inj hLook).symm
    subst hEq; cases hCall
  have hNoBackG : ¬ Reachable diamondGraph fnH fnG := by
    intro hR
    generalize h1 : fnH = a at hR
    generalize h2 : fnG = b at hR
    cases hR with
    | refl => exact (by decide : fnH ≠ fnG) (h1.trans h2.symm)
    | step e _ => subst h1; exact hNoOutH _ e
  have hNoBackMain : ¬ Reachable diamondGraph fnG fnMain := by
    intro hR
    generalize h1 : fnG = a at hR
    generalize h2 : fnMain = b at hR
    cases hR with
    | refl => exact (by decide : fnG ≠ fnMain) (h1.trans h2.symm)
    | step e hR2 =>
      subst h1; subst h2
      rcases e with ⟨fn, ov, hLook, hCall⟩
      have hEq : fn = ⟨fnG, 80, .forbidden, [.direct fnH 16]⟩ := by
        have h : diamondGraph.lookup fnG = some ⟨fnG, 80, .forbidden, [.direct fnH 16]⟩ := by decide
        rw [h] at hLook; exact (Option.some.inj hLook).symm
      subst hEq
      have hSite := List.mem_singleton.mp hCall
      cases hSite
      generalize h3 : fnH = c at hR2
      generalize h4 : fnMain = d at hR2
      cases hR2 with
      | refl => exact (by decide : fnH ≠ fnMain) (h3.trans h4.symm)
      | step e2 _ => subst h3; exact hNoOutH _ e2
  have hRec : cs.RespectsRecursion diamondGraph := by
    refine ⟨?_, ?_, trivial⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => rename_i hSame; exact (hNoBackMain hSame.2).elim
        | step hSame _ => exact (hNoBackMain hSame.2).elim
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => rename_i hSame; exact (hNoBackG hSame.2).elim
  have hBound := (checkStackBudget_callStack_sound diamond_exact_bound rfl hVal hRec).1
  exact ⟨rfl, hBound⟩

/-- Direct recursion without variant permission is refused fail-closed citing
`ConcreteSpec.Project.ClauseAccepted@1` (`clauseRule`). -/
private def forbiddenSelfRecGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnMain 16] } ] }

theorem forbidden_self_rec_refused :
    checkStackBudget forbiddenSelfRecGraph fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.unboundedRecursion [fnMain])⟩ := by
  decide

theorem forbidden_self_rec_cites_rule :
    (StackBudgetRefusal.mk ⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩ none
      (some (.unboundedRecursion [fnMain]))).ruleId = clauseRule ∧
    validateRule clauseRule = some registeredStackPolicyRule ∧
    ¬ ClauseAccepted (⟨.maxStackBytes 4096, []⟩,
        stackOnlyFacts fnMain (analyzeCallGraph forbiddenSelfRecGraph fnMain)) := by
  refine ⟨rfl, validateRule_stackPolicyRule, ?_⟩
  intro hAcc
  have hOk := (checkStackBudget_isOk_iff forbiddenSelfRecGraph fnMain 4096 []).mpr hAcc
  rw [forbidden_self_rec_refused] at hOk
  cases hOk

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
      .error ⟨⟨fnMain, .maxStackBytes 175, .function, .contradicted⟩, some 176, none⟩ := by
  decide

theorem bounded_self_rec_callStack_tight :
    let cs : CallStack :=
      .frame fnMain 32 16 (.frame fnMain 32 16 (.frame fnMain 32 16 (.leaf fnMain 32)))
    cs.totalBytes = 176 ∧ cs.totalBytes ≤ 176 := by
  let cs : CallStack :=
    .frame fnMain 32 16 (.frame fnMain 32 16 (.frame fnMain 32 16 (.leaf fnMain 32)))
  have hLook : boundedSelfRecGraph.lookup fnMain =
      some ⟨fnMain, 32, .bounded 3, [.direct fnMain 16]⟩ := by decide
  have hVal : cs.Valid boundedSelfRecGraph := by
    simp [cs, CallStack.Valid, boundedSelfRecGraph, CallGraph.lookup, CallStack.root]
  have hRec : cs.RespectsRecursion boundedSelfRecGraph := by
    refine ⟨?_, ?_, ?_, trivial⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
        | step _ h2 =>
          cases h2 with
          | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
          | step _ h3 =>
            cases h3 with
            | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
        | step _ h2 =>
          cases h2 with
          | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
  have hBound := (checkStackBudget_callStack_sound bounded_self_rec_exact rfl hVal hRec).1
  exact ⟨rfl, hBound⟩

/-- Unpermitted mutual recursion `a ↔ b` is refused fail-closed with identical canonical component
list `[a, b]` from BOTH entry `a` and entry `b`. -/
private def forbiddenMutualGraph : CallGraph :=
  { functions :=
      [ { id := fnA, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnB 16] }
      , { id := fnB, frameBytes := 48, recursion := .forbidden,
          calls := [.direct fnA 16] } ] }

theorem forbidden_mutual_refused_both_entries :
    analyzeCallGraph forbiddenMutualGraph fnA = .error (.unboundedRecursion [fnA, fnB]) ∧
    analyzeCallGraph forbiddenMutualGraph fnB = .error (.unboundedRecursion [fnA, fnB]) := by
  decide

/-- Indirect call refuses fail-closed. -/
private def indirectCallGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden, calls := [.indirect] } ] }

theorem indirect_call_refused :
    checkStackBudget indirectCallGraph fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.indirectCall fnMain)⟩ := by
  decide

/-- Unresolved callee refuses fail-closed. -/
private def unresolvedCallGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnH 16] } ] }

theorem unresolved_call_refused :
    checkStackBudget unresolvedCallGraph fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.unresolvedCallee (some fnMain) fnH)⟩ := by
  decide

/-- Unmodelled foreign call (`boundBytes = none`) refuses fail-closed. -/
private def unmodelledForeignGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.foreign "puts" 16 none] } ] }

theorem unmodelled_foreign_refused :
    checkStackBudget unmodelledForeignGraph fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.foreignCall fnMain "puts")⟩ := by
  decide

/-- Modelled foreign call isolates premise acceptance: rejected when `allowed = []`, accepted
at exact bound `32 + 16 + 128 = 176` when `allowed = [premForeign]`, refused at `175` even when
`premForeign` is allowed. -/
private def modelledForeignGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.foreign "concrete_rt_write_all" 16 (some (128, premForeign))] } ] }

theorem modelled_foreign_premise_isolation :
    checkStackBudget modelledForeignGraph fnMain 176 [] =
      .error ⟨⟨fnMain, .maxStackBytes 176, .function, .unacceptedAssumption premForeign⟩,
        some 176, none⟩ ∧
    checkStackBudget modelledForeignGraph fnMain 176 [premForeign] =
      .ok ⟨fnMain, 176, 176, [premForeign]⟩ ∧
    checkStackBudget modelledForeignGraph fnMain 175 [premForeign] =
      .error ⟨⟨fnMain, .maxStackBytes 175, .function, .contradicted⟩, some 176, none⟩ := by
  decide +kernel

/-- A package-scoped foreign-function premise of the entry's package, by key (shared with the
scale controls). -/
def premAt (key : String) : PremiseId :=
  ⟨.foreignFunction, .package slice0EntryId.module.package ⟨⟨key⟩⟩⟩

/-- Premise collection: the report carries exactly the premises of the modelled foreign call sites
on functions reachable from `entry`, once each, in first-occurrence order over the certified
components from the entry's component to the sinks (`main` first, `h` last). `p1` occurs three
times and `p2`, `p3` twice on reachable sites; `p4` sits only on the unreachable `z` and must not
appear. `analyzeWithSource` then merges the source's premises (`p3` again, new `p5`) without
duplicates. -/
private def premiseDiamondGraph : CallGraph :=
  let fx (key : String) : CallSite := .foreign "ext" 0 (some (8, premAt key))
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnA 0, .direct fnB 0, fx "p1", fx "p1"] }
      , { id := fnA, frameBytes := 16, recursion := .forbidden, calls := [.direct fnH 0, fx "p2"] }
      , { id := fnB, frameBytes := 16, recursion := .forbidden,
          calls := [.direct fnH 0, fx "p2", fx "p3"] }
      , { id := fnH, frameBytes := 16, recursion := .forbidden, calls := [fx "p3", fx "p1"] }
      , { id := fnId "z", frameBytes := 16, recursion := .forbidden, calls := [fx "p4"] } ] }

private def premiseSource : FrameSizeSource Nat where
  kind := .finalLinkedBinary "llvm"
  frameBytes := fun n => some n
  callOverhead := fun _ _ => 0
  foreignCallOverhead := fun _ _ => 0
  sourcePremises := [premAt "p3", premAt "p5", premAt "p3"]

private def premiseDiamondSkeleton : CallGraphSkeleton Nat :=
  { functions := premiseDiamondGraph.functions.map fun fn =>
      { id := fn.id, payload := fn.frameBytes, recursion := fn.recursion,
        calls := fn.calls.map fun
          | .direct callee _ => .direct callee
          | .indirect => .indirect
          | .foreign sym _ bound => .foreign sym bound } }

theorem premise_collection_exact :
    analyzeCallGraph premiseDiamondGraph fnMain =
      .ok ⟨fnMain, 72, [premAt "p1", premAt "p2", premAt "p3"]⟩ ∧
    analyzeWithSource premiseSource premiseDiamondSkeleton fnMain =
      .ok ⟨fnMain, 72, [premAt "p1", premAt "p2", premAt "p3", premAt "p5"]⟩ := by
  decide +kernel

/-- `certValid` refuses a certificate with more components than functions in its
header check, before any walk. The certificate comes from the producer (`buildCondensation` on
`premiseDiamondGraph`); the producer's certificate passes both the header and full validation,
and the same certificate padded with empty components (and a matching `isCyclic`, so every array
size still agrees) fails exactly the `comps.size ≤ |V|` header conjunct. -/
private def paddedCertVerdicts (g : CallGraph) (entry : FnId) (pad : Nat) :
    Option (Bool × Bool × Bool × Bool) :=
  let fns := g.functions.toArray
  match buildFnIndex fns with
  | .error _ => none
  | .ok idx =>
    match idx.lookup entry with
    | none => none
    | some entryIdx =>
      match buildCondensation fns idx entryIdx with
      | .error _ => none
      | .ok cert =>
        let padded := { cert with
          comps := cert.comps ++ Array.replicate pad []
          isCyclic := cert.isCyclic ++ Array.replicate pad false }
        some (certHeaderOk fns entry cert, certValid fns entry cert,
          certHeaderOk fns entry padded, certValid fns entry padded)

theorem padded_certificate_refused_by_header :
    paddedCertVerdicts premiseDiamondGraph fnMain 2 = some (true, true, false, false) := by
  decide +kernel

/-- `certValid` refuses certificate depths `≥ |V|` in `certOperandsOk`, before any walk. The
certificate comes from the producer (`buildCondensation` on `mutualOrderGraph` from `wrap_ab`,
7 functions, one 2-node component whose spanning-tree depths are compared). Adding the same
`shift` to every `fwdDepth` and `bwdDepth` entry keeps every depth comparison's outcome, so only
the operand bound can refuse the shifted certificate: the verdicts are (producer certificate
accepted, shifted header ok, shifted operands ok, shifted certificate accepted). The producer's
depths are at most `1`, so `shift = 5` keeps every depth below `|V| = 7` and is accepted, and
`shift = 6` is the smallest shift that reaches `|V|`; `2^1000000` is the review's operand. -/
private def shiftedCertVerdicts (g : CallGraph) (entry : FnId) (shift : Nat) :
    Option (Bool × Bool × Bool × Bool) :=
  let fns := g.functions.toArray
  match buildFnIndex fns with
  | .error _ => none
  | .ok idx =>
    match idx.lookup entry with
    | none => none
    | some entryIdx =>
      match buildCondensation fns idx entryIdx with
      | .error _ => none
      | .ok cert =>
        let shifted := { cert with
          fwdDepth := cert.fwdDepth.map (· + shift)
          bwdDepth := cert.bwdDepth.map (· + shift) }
        some (certValid fns entry cert, certHeaderOk fns entry shifted,
          certOperandsOk fns shifted, certValid fns entry shifted)

theorem shifted_depths_refused_by_operands :
    shiftedCertVerdicts mutualOrderGraph fnWrapAB 5 = some (true, true, true, true) ∧
    shiftedCertVerdicts mutualOrderGraph fnWrapAB 6 = some (true, true, false, false) := by
  decide +kernel

theorem huge_depths_refused_by_operands :
    shiftedCertVerdicts mutualOrderGraph fnWrapAB (2 ^ 1000000) = some (true, true, false, false) := by
  decide +kernel

/-- Mismatched-index control (the round-7 review's reproducer). `boundPair` is `main → b` with `b`
defined; `strayPair` has the same shape and identifiers except that its second function is `a`,
so `main`'s direct call to `b` is unresolved there. The certificate is the producer's
(`buildCondensation`) for `boundPair`, and `boundIdx` is `buildFnIndex` of `boundPair`: an index
built for a different function array. The verdicts are (the guarded checks of `certValid` run on
`strayPair` with `boundIdx`, `certValid` on `boundPair`, `certValid` on `strayPair`). The first is
`true`: a validator that took its index from the caller would accept `strayPair` with an
unresolved direct call. `certValid` takes no index and builds `strayPair`'s own, so it refuses;
`certValid_direct_callees_resolved` proves the same for every input. -/
private def boundPair : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 16, recursion := .forbidden, calls := [.direct fnB 0] }
      , { id := fnB, frameBytes := 16, recursion := .forbidden, calls := [] } ] }

private def strayPair : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 16, recursion := .forbidden, calls := [.direct fnB 0] }
      , { id := fnA, frameBytes := 16, recursion := .forbidden, calls := [] } ] }

private def mismatchedIndexVerdicts : Option (Bool × Bool × Bool) :=
  let boundFns := boundPair.functions.toArray
  let strayFns := strayPair.functions.toArray
  match buildFnIndex boundFns with
  | .error _ => none
  | .ok boundIdx =>
    match boundIdx.lookup fnMain with
    | none => none
    | some entryIdx =>
      match buildCondensation boundFns boundIdx entryIdx with
      | .error _ => none
      | .ok cert =>
        some (certHeaderOk strayFns fnMain cert && certOperandsOk strayFns cert &&
            certWalkOk strayFns boundIdx cert,
          certValid boundFns fnMain cert, certValid strayFns fnMain cert)

theorem mismatched_index_refused :
    mismatchedIndexVerdicts = some (true, true, false) ∧
    analyzeCallGraph strayPair fnMain = .error (.unresolvedCallee (some fnMain) fnB) := by
  decide +kernel

/-- Guard placement: given the index `buildFnIndex fns` returns, `certValid` is the short-circuit
conjunction of `certHeaderOk`, then `certOperandsOk`, then `certWalkOk`, so the walk is not
evaluated unless both checks accept. Proved by unfolding alone (`rfl`): moving
`certOperandsOk` after `certWalkOk` keeps every verdict (the conjunction is commutative) but
breaks this definitional equation. `analyzeCallGraph` runs the same guarded checks
(`certValidAt`). -/
theorem certValid_guard_order {fns : Array FunctionSummary} {entry : FnId}
    {cert : CondensationCert} {fnIdx : FnIndex} (h : buildFnIndex fns = .ok fnIdx) :
    certValid fns entry cert =
      (certHeaderOk fns entry cert && certOperandsOk fns cert && certWalkOk fns fnIdx cert) := by
  unfold certValid
  rw [h]
  rfl

/-- Dropped-premise control (the review's round-5 mutation): `r` declares the component's bound
(`.bounded 2`), calls itself, and makes one modelled foreign call carrying `premAt "pr"`.
`compBound({r}) = 2 * 16 + (16 + 8) = 56`, so `main` (16 B) has bound `72`. The analysis reports
the premise; the policy accepts at `72` only when `premAt "pr"` is acceptable, and refuses with
`.unacceptedAssumption` otherwise. The last conjunct takes the analyzer's own report, erases exactly
that one premise (`List.erase`), and runs the same policy route (`checkAnalysisBudget`) on it: it
accepts, so an analyzer that dropped the premise flips the verdict, and this theorem and
`dropped_premise_caught_by_completeness` fail to elaborate. -/
private def recForeignMain : FunctionSummary :=
  { id := fnMain, frameBytes := 16, recursion := .forbidden, calls := [.direct (fnId "r") 0] }

private def recForeignR : FunctionSummary :=
  { id := fnId "r", frameBytes := 16, recursion := .bounded 2,
    calls := [.direct (fnId "r") 0, .foreign "ext" 0 (some (8, premAt "pr"))] }

private def recForeignGraph : CallGraph := { functions := [recForeignMain, recForeignR] }

theorem dropped_premise_flips_acceptance :
    analyzeCallGraph recForeignGraph fnMain = .ok ⟨fnMain, 72, [premAt "pr"]⟩ ∧
    checkStackBudget recForeignGraph fnMain 72 [premAt "pr"] =
      .ok ⟨fnMain, 72, 72, [premAt "pr"]⟩ ∧
    checkStackBudget recForeignGraph fnMain 72 [] =
      .error ⟨⟨fnMain, .maxStackBytes 72, .function, .unacceptedAssumption (premAt "pr")⟩,
        some 72, none⟩ ∧
    checkAnalysisBudget fnMain 72 []
        ((analyzeCallGraph recForeignGraph fnMain).map fun r =>
          { r with premises := r.premises.erase (premAt "pr") }) = .ok ⟨fnMain, 72, 72, []⟩ := by
  decide +kernel

/-- The same refusal derived from the general theorem `checkStackBudget_refuses_unaccepted_premise`
(premise completeness consumed by the policy), for every budget: `r` is reachable from `main`
and carries `premAt "pr"`. -/
theorem dropped_premise_caught_by_completeness (budget : Nat) :
    (checkStackBudget recForeignGraph fnMain budget []).isOk = false :=
  checkStackBudget_refuses_unaccepted_premise (p := premAt "pr")
    ⟨fnId "r", recForeignR, "ext", 0, 8,
      .step ⟨recForeignMain, 0, by decide, List.Mem.head _⟩ (.refl _), by decide, by decide⟩
    (by simp)

/-- Duplicate function entry in `CallGraph` refuses fail-closed. -/
private def duplicateFnGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden, calls := [] }
      , { id := fnMain, frameBytes := 64, recursion := .forbidden, calls := [] } ] }

theorem duplicate_fn_refused :
    checkStackBudget duplicateFnGraph fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.duplicateFunction fnMain)⟩ := by
  decide

/-! ## F2 & F6b Backend-Parametric `FrameSizeSource` Controls -/

private def twoFnSkeleton : CallGraphSkeleton Nat :=
  { functions :=
      [ { id := fnMain, payload := 48, recursion := .forbidden, calls := [.direct fnH] }
      , { id := fnH, payload := 64, recursion := .forbidden, calls := [] } ] }

private def foreignOverheadSkeleton : CallGraphSkeleton Nat :=
  { functions :=
      [ { id := fnMain, payload := 32, recursion := .forbidden,
          calls := [.foreign "concrete_rt_write_all" (some (128, premForeign))] } ] }

private def mockLinkedLLVMFrameSource : FrameSizeSource Nat where
  kind := .finalLinkedBinary "llvm"
  frameBytes := fun n => some n
  callOverhead := fun _ _ => 16
  foreignCallOverhead := fun _ sym => if sym == "concrete_rt_write_all" then 24 else 8
  sourcePremises := []

/-- Backend-parametric analyzer accepts a linked-binary `FrameSizeSource` (exact 128 B direct
bound), applies `foreignCallOverhead` (24 B, distinct from `callOverhead` 16 B, giving
`32 + 24 + 128 = 184` B on `.foreign`, isolating F6b), and fails closed with `.missingFrameSize`
on BOTH `unavailableFrameSource "llvm"` and `unavailableFrameSource "lcb"`. -/
theorem f2_backend_parametric_sources :
    checkBudgetWithSource mockLinkedLLVMFrameSource twoFnSkeleton fnMain 128 [] =
      .ok ⟨fnMain, 128, 128, []⟩ ∧
    checkBudgetWithSource mockLinkedLLVMFrameSource twoFnSkeleton fnMain 127 [] =
      .error ⟨⟨fnMain, .maxStackBytes 127, .function, .contradicted⟩, some 128, none⟩ ∧
    checkBudgetWithSource mockLinkedLLVMFrameSource foreignOverheadSkeleton fnMain 184 [premForeign] =
      .ok ⟨fnMain, 184, 184, [premForeign]⟩ ∧
    checkBudgetWithSource mockLinkedLLVMFrameSource foreignOverheadSkeleton fnMain 183 [premForeign] =
      .error ⟨⟨fnMain, .maxStackBytes 183, .function, .contradicted⟩, some 184, none⟩ ∧
    checkBudgetWithSource (unavailableFrameSource "llvm") twoFnSkeleton fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.missingFrameSize fnMain)⟩ ∧
    checkBudgetWithSource (unavailableFrameSource "lcb") twoFnSkeleton fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.missingFrameSize fnMain)⟩ := by
  decide +kernel

end CallGraphControls

end ConcreteChecks.StageInterfaces.Backend.StackBound
