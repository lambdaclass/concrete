import ConcreteSpec.Spec.ProjectPolicy
import ConcreteSpec.Spec.Rules

/-!
# Static Stack-Bound Analyzer (Round 1: Design, Call-Graph Soundness, and Policy Enforcement)

## Design

Concrete follows the owner rules of **no hidden traps** and **compile-time bounded execution**
(SPARK style): a program's worst-case stack demand must be statically bounded and compared
against the project's `[policy] max-stack-bytes` budget (default `8 MiB`,
`Driver.productionImageStackBytes`; Amendment 2026-12-06, ROADMAP R-0575, R-0581, R-0508,
R-0754, R-0505, R-0704) before an artifact is accepted.

### 1. Frame sizes come from the backend's own frame layout, never BIR slots (R-0581)

Per-function frame sizes are taken directly from the backend's own frame planner —
`LeanCompilerBackend.Verified.planFrame f` on the verified LCB path, which computes
`((8 * (f.valueWidths.size + phiCapacity f) + 15) / 16) * 16` covering every value slot and
phi-staging slot at 16-byte alignment, and is checked identically by `StackMIR.lower`,
`StackMIR.validate`, `TypedA64.select`, and `TypedA64.validate`. Stack bytes are never
estimated from BIR virtual slot counts.

### 2. Call-graph stack-bound analysis (`analyzeCallGraph`)

A whole program is summarized as a `CallGraph` of `FunctionSummary` nodes, each carrying:
* its function identity `id : FnId`;
* its compiler-allocated `frameBytes : Nat`;
* its declared `RecursionPolicy`:
  - `.forbidden` (default): any call-graph cycle reaching this function is refused fail-closed;
  - `.bounded maxDepth`: recursion is explicitly permitted with a statically verified upper
    bound `maxDepth` on simultaneous recursive re-entries into this function before returning to
    any outer caller (discharged from a declared decreasing variant / recursion permission,
    SPARK `Subprogram_Variant` style, when Slice 5 introduces calls and recursion);
* its list of outgoing `CallSite`s:
  - `.direct callee callOverheadBytes`: direct internal call adding ABI call-edge overhead
    (return-address / saved-frame / outgoing-stack-argument bytes not already inside the
    caller's `frameBytes`);
  - `.indirect`: indirect call with no closed callee set — refused fail-closed;
  - `.foreign symbol callOverheadBytes boundBytes`: external/opaque call — refused fail-closed
    when `boundBytes = none`; when `some (bytes, premise)` is supplied, adds
    `callOverheadBytes + bytes` and propagates `premise` into the evidence ledger so policy
    clauses can explicitly allow or reject it.

`analyzeNode` traverses from `entry` maintaining the active call stack `active : List FnId` and
returning a `NodeBound` containing:
* `exitBytes`: worst-case stack bytes along any execution path from this node that does not
  jump back to an ancestor in `active`;
* `backEdges`: for each reachable ancestor `anc ∈ active`, the worst-case stack bytes from
  entering this node up to the call edge back into `anc` (including any nested bounded cycles
  closed at or below this node);
* `premises`: deduplicated list of external-call `PremiseId`s relied on.

At node `u`, after analyzing all outgoing edges with `active' = u :: active`:
* If no back-edge targets `u`: `exitBytes := frameBytes(u) + maxChildExit`, and every ancestor
  back-edge weight shifts by `frameBytes(u)`.
* If a back-edge targets `u` with maximum edge-return weight `selfEdgeCost`:
  - if `u.recursion = .forbidden`, fail closed with `.unboundedRecursion u`;
  - if `u.recursion = .bounded maxDepth`, let `cycleBudget := maxDepth * (frameBytes(u) + selfEdgeCost)`:
    `exitBytes := cycleBudget + frameBytes(u) + maxChildExit`, and every strict-ancestor
    back-edge weight shifts by `cycleBudget + frameBytes(u)`.

Duplicate function IDs, missing callees, indirect calls, unmodelled foreign calls, and
unpermitted cycles all fail closed with a typed `StackBoundError` (no bound produced).

### 3. Policy comparison and registered Rule ID (`checkStackBudget`)

The analysis result projects directly into `ConcreteSpec.Project.Evidence Nat`
(`FunctionFacts.stackBytes`): `.established bound premises .function` on success and
`.unknown .function` on failure. `checkStackBudget` compares `bound` against `maxStackBytes`
and checks that every relied-on premise is in `acceptableAssumptions`. Acceptance and refusal
are proved equivalent to `ConcreteSpec.Project.checkClause` and the registered specification
judgment `ConcreteSpec.Project.ClauseAccepted` at revision 1
(`ConcreteSpec.Project.clauseRule = ⟨`ConcreteSpec.Project.ClauseAccepted, 1⟩`). Every refusal
(no bound, budget exceeded, or unaccepted premise) cites `stackPolicyRule` (`ClauseAccepted@1`).

### 4. Soundness theorem against the LCB machine semantics

* **General multi-frame target contract (Slices 5+ / LP0)**: `analyzeCallGraph_sound` proves
  that for any dynamic `CallStack` rooted at `entry` whose frames respect `fn.frameBytes` and
  edge overheads (`CallStack.Valid`) and whose cycles obey declared variant depth bounds
  (`CallStack.RespectsRecursion`), `cs.totalBytes ≤ report.boundBytes` (and hence
  `≤ maxStackBytes` when accepted by `checkStackBudget`). When LCB gains linked multi-function
  calls (LP0), the multi-frame LCB machine soundness theorem will supply `CallStack.Valid` from
  per-function frame preservation and `CallStack.RespectsRecursion` from source variant proofs.

* **Slice 0 instantiation (proved unconditionally in `Concrete.Backend.StackBound.Slice0`)**: Slice 0 has a single function
  (`concrete_body`, no calls; `additionalJobs` are unreachable when `requiresLCBLinking = false`).
  `analyzeSlice0` and `checkSlice0Budget` run the exact general `analyzeCallGraph` /
  `checkStackBudget` engine on the singleton leaf call graph with `frameBytes = (planFrame f).frameBytes`
  and `premises = []`. `slice0_sound_lcb_machine` (and its `LCBInput` corollary
  `lcbInput_sound_lcb_machine`) proves directly against BOTH `LeanCompilerBackend.Verified.Machine.stepMIR`
  and `LeanCompilerBackend.Verified.Machine.stepAssembly` on the compiler's own
  `compileFunction (LCBJob.lcbFunctionJob f) = .ok artifact`:
  1. **Exact bound and policy acceptance**: `cert.boundBytes = (planFrame f).frameBytes ≤ maxStackBytes`
     and `ClauseAccepted` holds for `Clause.maxStackBytes maxStackBytes`.
  2. **Provisioning adequacy (no stack-entry fault)**: for every matching argument vector and
     every 16-byte aligned `entrySP` with `maxStackBytes ≤ entrySP < 2^64`, `Machine.initial`
     succeeds for both `stackMIR` and `assembly` and establishes `Machine.EntryState`.
  3. **Dynamic stack-depth upper bound**: at every state `t` reachable in `n` steps of
     `Machine.stepMIR` or `Machine.stepAssembly` from any valid `EntryState`,
     `stackDepth t.data ≤ cert.boundBytes ≤ maxStackBytes` and
     `entrySP - cert.boundBytes ≤ t.data.sp ≤ entrySP`.
  4. **Memory-access containment**: every successful `Machine.address` (load/store) from any
     reachable state stays strictly inside `[entrySP - cert.boundBytes, entrySP)`.
  5. **Return stack restoration**: every returning transition restores `d.sp = entrySP`
     (`stackDepth d = 0`).
  6. **Tightness (exactness)**: `stackDepth = cert.boundBytes` is actually attained in 1 step
     of `Machine.stepMIR` (and in `≤ 1` step of `Machine.stepAssembly`: 0 when 0, 1 when > 0).
  7. **Refusal soundness (`slice0_refusal_sound`)**: every Slice 0 refusal has
     `maxStackBytes < (planFrame f).frameBytes`, cites `ClauseAccepted@1`, refutes
     `ClauseAccepted`, and (for any compiled artifact) witnesses a 1-step `stepMIR` and
     `stepAssembly` transition whose live `stackDepth` strictly exceeds `maxStackBytes`.

### 5. Scope boundaries and next-round obligations

Round 1 covers the LCB verified-path body (`concrete_body`) against `LeanCompilerBackend.Verified.Machine`
with zero premises (`premises = []`). Subsequent rounds own:
1. Decoding `[policy] max-stack-bytes` in `ConcreteSpec.Spec.Manifest`, threading it through
   `Driver.Project.resolve`, `Driver.productionProfile`, `Certificate.ProjectMatches`
   (Amendment 2026-12-06 items 1–2, 5).
2. Pre-publication enforcement in `Driver.selectBuild` and reporting in `concrete facts` (R-0575).
3. Runtime wrapper (`main`, `concrete_rt_write_all`), compatibility backends (`AMD64`, `AArch64`),
   and final-binary ELF/Mach-O stack-bound composition discharging `P_image_stack` (R-0754, R-0505,
   R-0704; runtime/loader/launch premises `P_lcb_native`, `P_lcb_compatibility`, `P_rt`, `P_loader`,
   `P_launch`).
4. Multi-function LCB call-stack machine semantics and variant-to-`RespectsRecursion` discharge
   (Slice 5 / LP0 / R-0572).
-/

namespace Concrete.Backend.StackBound

open ConcreteSpec.Core (FnId PremiseId RuleId RegisteredRule registeredRules validateRule)
open ConcreteSpec.Project (Clause Evidence FunctionFacts PolicyRefusal Requirement
  ClauseAccepted checkClause checkClause_correct clauseRule)

/-! ## 1. Extensible Call-Graph Model and Static Stack-Bound Analyzer -/

/-- Declared recursion policy for a function in the call graph. Without an explicit
permission and verified maximum re-entry depth (from a decreasing variant in Slice 5+),
any cycle reaching the function is refused fail-closed. -/
inductive RecursionPolicy where
  | forbidden
  | bounded (maxDepth : Nat)
  deriving DecidableEq, Repr

/-- Maximum simultaneous activations of a function before returning to an outer caller:
`1` when recursion is forbidden (`0` re-entries), `maxDepth + 1` when bounded by `maxDepth`. -/
def RecursionPolicy.maxActivations : RecursionPolicy → Nat
  | .forbidden => 1
  | .bounded maxDepth => maxDepth + 1

/-- One outgoing call site in a function's call-graph summary. -/
inductive CallSite where
  /-- Direct internal call adding `callOverheadBytes` beyond the caller's own `frameBytes`. -/
  | direct (callee : FnId) (callOverheadBytes : Nat)
  /-- Indirect call with no closed callee set (always refused fail-closed). -/
  | indirect
  /-- External/foreign call: refused when `boundBytes = none`; otherwise adds
  `callOverheadBytes + bytes` and records `premise` in the resulting evidence. -/
  | foreign (symbol : String) (callOverheadBytes : Nat)
      (boundBytes : Option (Nat × PremiseId))
  deriving DecidableEq, Repr

/-- Per-function stack-bound summary derived from the compiler's own frame layout. -/
structure FunctionSummary where
  id : FnId
  frameBytes : Nat
  recursion : RecursionPolicy := .forbidden
  calls : List CallSite := []
  deriving DecidableEq, Repr

/-- Whole-program call graph of backend-laid-out functions. -/
structure CallGraph where
  functions : List FunctionSummary
  deriving DecidableEq, Repr

/-- Look up a function summary by `FnId`. -/
def CallGraph.lookup (g : CallGraph) (id : FnId) : Option FunctionSummary :=
  g.functions.find? (fun fn => fn.id == id)

/-- Return the first duplicate `FnId` in `g.functions`, if any. -/
def CallGraph.duplicateId? (g : CallGraph) : Option FnId :=
  let rec go (seen : List FnId) : List FunctionSummary → Option FnId
    | [] => none
    | fn :: rest =>
      if seen.contains fn.id then some fn.id
      else go (fn.id :: seen) rest
  go [] g.functions

/-- Why no finite compile-time stack bound could be established (fail closed). -/
inductive StackBoundError where
  | duplicateFunction (fn : FnId)
  | unresolvedCallee (caller : Option FnId) (callee : FnId)
  | indirectCall (caller : FnId)
  | foreignCall (caller : FnId) (symbol : String)
  | unboundedRecursion (cycleHeader : FnId)
  | analysisFuelExhausted (fn : FnId)
  deriving DecidableEq, Repr

/-- Successful static stack-bound computation over a call graph. -/
structure StackBoundReport where
  entry : FnId
  boundBytes : Nat
  premises : List PremiseId
  deriving DecidableEq, Repr

/-- Intermediate per-node result: worst-case stack bytes exiting without returning to any
active ancestor, plus worst-case stack bytes up to each reachable active ancestor. -/
structure NodeBound where
  exitBytes : Nat
  backEdges : List (FnId × Nat)
  premises : List PremiseId
  deriving DecidableEq, Repr

/-- Record a back-edge weight to ancestor `anc`, retaining the maximum across paths. -/
def mergeBackEdge (anc : FnId) (weight : Nat) : List (FnId × Nat) → List (FnId × Nat)
  | [] => [(anc, weight)]
  | (a, w) :: rest =>
    if a == anc then (a, max weight w) :: rest
    else (a, w) :: mergeBackEdge anc weight rest

/-- Merge a list of back-edge bounds into an accumulator. -/
def mergeBackEdges : List (FnId × Nat) → List (FnId × Nat) → List (FnId × Nat)
  | [], acc => acc
  | (a, w) :: rest, acc => mergeBackEdges rest (mergeBackEdge a w acc)

/-- Look up the recorded upper bound for reaching active ancestor `anc`. -/
def lookupBackEdge (edges : List (FnId × Nat)) (anc : FnId) : Option Nat :=
  (edges.find? (fun p => p.1 == anc)).map Prod.snd

/-- Append premises while preserving deduplication. -/
def appendUniquePremises (acc : List PremiseId) : List PremiseId → List PremiseId
  | [] => acc
  | p :: ps =>
    if acc.contains p then appendUniquePremises acc ps
    else appendUniquePremises (acc ++ [p]) ps

/-- Analyze all outgoing call sites of `caller` under `active` (which already contains `caller`),
accumulating `(maxExit, backEdges, premises)`. -/
def analyzeCalls (analyzeChild : FnId → Except StackBoundError NodeBound)
    (active : List FnId) (caller : FnId) :
    List CallSite → Nat → List (FnId × Nat) → List PremiseId →
    Except StackBoundError (Nat × List (FnId × Nat) × List PremiseId)
  | [], maxExit, backs, prems => .ok (maxExit, backs, prems)
  | site :: rest, maxExit, backs, prems =>
    match site with
    | .indirect => .error (.indirectCall caller)
    | .foreign sym _ none => .error (.foreignCall caller sym)
    | .foreign _ overhead (some (fb, prem)) =>
      analyzeCalls analyzeChild active caller rest
        (max maxExit (overhead + fb)) backs (appendUniquePremises prems [prem])
    | .direct callee overhead =>
      if active.contains callee then
        analyzeCalls analyzeChild active caller rest
          maxExit (mergeBackEdge callee overhead backs) prems
      else
        match analyzeChild callee with
        | .error e => .error e
        | .ok child =>
          let shifted := child.backEdges.map fun (a, w) => (a, overhead + w)
          analyzeCalls analyzeChild active caller rest
            (max maxExit (overhead + child.exitBytes))
            (mergeBackEdges shifted backs)
            (appendUniquePremises prems child.premises)

/-- Structurally recursive call-graph stack-bound computation from `id` with active caller
stack `active` and recursion fuel `fuel`. -/
def analyzeNode (g : CallGraph) : Nat → List FnId → FnId → Except StackBoundError NodeBound
  | 0, _, id => .error (.analysisFuelExhausted id)
  | fuel + 1, active, id =>
    match g.lookup id with
    | none => .error (.unresolvedCallee active.head? id)
    | some fn =>
      match analyzeCalls (analyzeNode g fuel (id :: active)) (id :: active) id fn.calls 0 [] [] with
      | .error e => .error e
      | .ok (maxExit, childBacks, prems) =>
        match lookupBackEdge childBacks id with
        | none =>
          .ok { exitBytes := fn.frameBytes + maxExit
                backEdges := childBacks.map fun (a, w) => (a, fn.frameBytes + w)
                premises := prems }
        | some selfEdgeCost =>
          match fn.recursion with
          | .forbidden => .error (.unboundedRecursion id)
          | .bounded maxDepth =>
            let cycleBudget := maxDepth * (fn.frameBytes + selfEdgeCost)
            let outerBacks := (childBacks.filter fun p => p.1 != id).map fun (a, w) =>
              (a, cycleBudget + fn.frameBytes + w)
            .ok { exitBytes := cycleBudget + fn.frameBytes + maxExit
                  backEdges := outerBacks
                  premises := prems }

/-- Compute the worst-case compile-time stack bound for `entry` over `g`.
Rejects duplicate function definitions and fails closed on any unbounded cycle, indirect
call, missing callee, or unmodelled foreign call. -/
def analyzeCallGraph (g : CallGraph) (entry : FnId) : Except StackBoundError StackBoundReport :=
  match g.duplicateId? with
  | some dup => .error (.duplicateFunction dup)
  | none =>
    match analyzeNode g (g.functions.length + 1) [] entry with
    | .error e => .error e
    | .ok nb => .ok ⟨entry, nb.exitBytes, nb.premises⟩

/-! ## 2. General Multi-Frame Call-Stack Soundness of `analyzeCallGraph` -/

/-- A dynamic call-stack configuration along a call graph: either a single active leaf frame,
a frame suspended at a bounded foreign call, or a frame suspended at a direct internal call
above a nested callee call stack. -/
inductive CallStack where
  | leaf (fn : FnId) (liveBytes : Nat)
  | foreignTop (fn : FnId) (liveBytes : Nat) (symbol : String)
      (callOverheadBytes : Nat) (foreignBytes : Nat) (premise : PremiseId)
  | frame (fn : FnId) (liveBytes : Nat) (callOverheadBytes : Nat) (callee : CallStack)
  deriving DecidableEq, Repr

/-- Root function at the bottom of a dynamic call stack. -/
def CallStack.root : CallStack → FnId
  | .leaf fn _ | .foreignTop fn _ _ _ _ _ | .frame fn _ _ _ => fn

/-- Number of Concrete frames in a dynamic call stack. -/
def CallStack.depth : CallStack → Nat
  | .leaf _ _ | .foreignTop _ _ _ _ _ _ => 1
  | .frame _ _ _ rest => 1 + rest.depth

/-- Total live stack bytes in use by a dynamic call stack. -/
def CallStack.totalBytes : CallStack → Nat
  | .leaf _ live => live
  | .foreignTop _ live _ overhead foreign _ => live + overhead + foreign
  | .frame _ live overhead rest => live + overhead + rest.totalBytes

/-- Every frame in `cs` exists in `g`, uses at most its compiler-allocated `frameBytes`,
and follows a call site declared in `g`. -/
def CallStack.Valid (g : CallGraph) : CallStack → Prop
  | .leaf fn live =>
    ∃ summary, g.lookup fn = some summary ∧ live ≤ summary.frameBytes
  | .foreignTop fn live sym overhead foreign prem =>
    ∃ summary fb, g.lookup fn = some summary ∧ live ≤ summary.frameBytes ∧
      CallSite.foreign sym overhead (some (fb, prem)) ∈ summary.calls ∧ foreign ≤ fb
  | .frame fn live overhead rest =>
    (∃ summary, g.lookup fn = some summary ∧ live ≤ summary.frameBytes ∧
      CallSite.direct rest.root overhead ∈ summary.calls) ∧
    rest.Valid g

/-- Split `cs` at the first frame belonging to `active`, returning `(hit, prefixBytes, tail)`
where `prefixBytes` sums `liveBytes + callOverheadBytes` strictly before `tail`. -/
def CallStack.splitAtHit (active : List FnId) : CallStack → Option (FnId × Nat × CallStack)
  | cs@(.leaf fn _) =>
    if active.contains fn then some (fn, 0, cs) else none
  | cs@(.foreignTop fn _ _ _ _ _) =>
    if active.contains fn then some (fn, 0, cs) else none
  | cs@(.frame fn live overhead rest) =>
    if active.contains fn then some (fn, 0, cs)
    else (rest.splitAtHit active).map fun (anc, pre, tail) => (anc, live + overhead + pre, tail)

/-- Count activations of `u` in `cs` strictly before the first frame belonging to `active`. -/
def CallStack.countBefore (u : FnId) (active : List FnId) : CallStack → Nat
  | .leaf fn _ | .foreignTop fn _ _ _ _ _ =>
    if active.contains fn then 0 else if fn == u then 1 else 0
  | .frame fn _ _ rest =>
    if active.contains fn then 0
    else (if fn == u then 1 else 0) + rest.countBefore u active

/-- Drop active callers down to `u` (inclusive), matching a cycle return to ancestor `u`. -/
def dropUntil (u : FnId) : List FnId → List FnId
  | [] => []
  | a :: rest => if a == u then a :: rest else dropUntil u rest

/-- Dynamic recursion-depth discipline (discharged from source variant proofs in Slice 5+):
upon entering a function `fn ∉ active`, `fn` appears at most `fn.recursion.maxActivations`
times before returning to any outer caller in `active`. -/
def CallStack.RespectsRecursionAux (g : CallGraph) (active : List FnId) : CallStack → Prop
  | cs@(.leaf fn _) =>
    ∀ summary, g.lookup fn = some summary →
      active.contains fn = false → cs.countBefore fn active ≤ summary.recursion.maxActivations
  | cs@(.foreignTop fn _ _ _ _ _) =>
    ∀ summary, g.lookup fn = some summary →
      active.contains fn = false → cs.countBefore fn active ≤ summary.recursion.maxActivations
  | cs@(.frame fn _ _ rest) =>
    (∀ summary, g.lookup fn = some summary →
      active.contains fn = false → cs.countBefore fn active ≤ summary.recursion.maxActivations) ∧
    rest.RespectsRecursionAux g (if active.contains fn then dropUntil fn active else fn :: active)

/-- Top-level dynamic recursion-depth discipline starting from an empty caller stack. -/
def CallStack.RespectsRecursion (g : CallGraph) (cs : CallStack) : Prop :=
  cs.RespectsRecursionAux g []

/-! ### Back-edge lookup and merge lemmas -/

private theorem lookupBackEdge_mergeBackEdge_self (anc : FnId) (w : Nat)
    (edges : List (FnId × Nat)) :
    ∃ w', lookupBackEdge (mergeBackEdge anc w edges) anc = some w' ∧ w ≤ w' ∧
      (∀ old, lookupBackEdge edges anc = some old → old ≤ w') := by
  induction edges with
  | nil =>
    exact ⟨w, by simp [mergeBackEdge, lookupBackEdge], Nat.le_refl w, fun _ h => by cases h⟩
  | cons hd tl ih =>
    rcases hd with ⟨a, w0⟩
    by_cases h : a = anc
    · subst h
      refine ⟨max w w0, ?_, Nat.le_max_left w w0, ?_⟩
      · simp [mergeBackEdge, lookupBackEdge]
      · intro old hold
        simp only [lookupBackEdge, List.find?_cons, beq_self_eq_true, Option.map_some,
          Option.some.injEq] at hold
        subst hold
        exact Nat.le_max_right w w0
    · have hbeq : (a == anc) = false := beq_eq_false_iff_ne.mpr h
      obtain ⟨w', hw', hle, hold⟩ := ih
      refine ⟨w', ?_, hle, ?_⟩
      · simp only [mergeBackEdge, hbeq, Bool.false_eq_true, ↓reduceIte, lookupBackEdge,
          List.find?_cons] at hw' ⊢
        exact hw'
      · intro old ho
        simp only [lookupBackEdge, List.find?_cons, hbeq] at ho
        exact hold old ho

private theorem lookupBackEdge_mergeBackEdge_other {anc x : FnId} (hne : x ≠ anc) (w : Nat)
    (edges : List (FnId × Nat)) :
    lookupBackEdge (mergeBackEdge anc w edges) x = lookupBackEdge edges x := by
  induction edges with
  | nil =>
    have hbeq : (anc == x) = false := beq_eq_false_iff_ne.mpr hne.symm
    simp [mergeBackEdge, lookupBackEdge, hbeq]
  | cons hd tl ih =>
    rcases hd with ⟨a, w0⟩
    by_cases ha : a = anc
    · subst ha
      have hbeq : (a == x) = false := beq_eq_false_iff_ne.mpr hne.symm
      simp [mergeBackEdge, lookupBackEdge, hbeq]
    · have hbeqA : (a == anc) = false := beq_eq_false_iff_ne.mpr ha
      simp only [mergeBackEdge, hbeqA, Bool.false_eq_true, ↓reduceIte, lookupBackEdge,
        List.find?_cons]
      cases a == x
      · exact ih
      · rfl

private theorem lookupBackEdge_mergeBackEdge_mono (anc : FnId) (w : Nat)
    (edges : List (FnId × Nat)) (x : FnId) (old : Nat)
    (h : lookupBackEdge edges x = some old) :
    ∃ w', lookupBackEdge (mergeBackEdge anc w edges) x = some w' ∧ old ≤ w' := by
  by_cases hxa : x = anc
  · subst hxa
    obtain ⟨w', hw', _, hold⟩ := lookupBackEdge_mergeBackEdge_self x w edges
    exact ⟨w', hw', hold old h⟩
  · rw [lookupBackEdge_mergeBackEdge_other hxa]
    exact ⟨old, h, Nat.le_refl old⟩

private theorem lookupBackEdge_mergeBackEdges_mono (src acc : List (FnId × Nat))
    (x : FnId) (old : Nat) (h : lookupBackEdge acc x = some old) :
    ∃ w', lookupBackEdge (mergeBackEdges src acc) x = some w' ∧ old ≤ w' := by
  induction src generalizing acc old with
  | nil => exact ⟨old, h, Nat.le_refl old⟩
  | cons hd tl ih =>
    rcases hd with ⟨a, w⟩
    obtain ⟨w1, hw1, hle1⟩ := lookupBackEdge_mergeBackEdge_mono a w acc x old h
    obtain ⟨w2, hw2, hle2⟩ := ih (mergeBackEdge a w acc) w1 hw1
    exact ⟨w2, hw2, Nat.le_trans hle1 hle2⟩

private theorem lookupBackEdge_mergeBackEdges_of_mem {src acc : List (FnId × Nat)}
    {x : FnId} {w : Nat} (h : (x, w) ∈ src) :
    ∃ w', lookupBackEdge (mergeBackEdges src acc) x = some w' ∧ w ≤ w' := by
  induction src generalizing acc with
  | nil => cases h
  | cons hd tl ih =>
    rcases hd with ⟨a, w0⟩
    cases h with
    | head =>
      obtain ⟨w1, hw1, hle1, _⟩ := lookupBackEdge_mergeBackEdge_self x w acc
      obtain ⟨w2, hw2, hle2⟩ := lookupBackEdge_mergeBackEdges_mono tl (mergeBackEdge x w acc) x w1 hw1
      exact ⟨w2, hw2, Nat.le_trans hle1 hle2⟩
    | tail _ htl =>
      exact ih htl

private theorem lookupBackEdge_map (edges : List (FnId × Nat)) (f : Nat → Nat) (x : FnId) :
    lookupBackEdge (edges.map fun (a, w) => (a, f w)) x = (lookupBackEdge edges x).map f := by
  induction edges with
  | nil => rfl
  | cons hd tl ih =>
    rcases hd with ⟨a, w⟩
    simp only [List.map_cons, lookupBackEdge, List.find?_cons]
    cases a == x
    · exact ih
    · rfl

private theorem lookupBackEdge_filter_ne (edges : List (FnId × Nat)) {u x : FnId} (hne : x ≠ u) :
    lookupBackEdge (edges.filter fun p => p.1 != u) x = lookupBackEdge edges x := by
  induction edges with
  | nil => rfl
  | cons hd tl ih =>
    rcases hd with ⟨a, w⟩
    by_cases hau : a = u
    · subst hau
      have hax : (a == x) = false := beq_eq_false_iff_ne.mpr hne.symm
      simp only [List.filter_cons, bne_self_eq_false, Bool.false_eq_true, ↓reduceIte,
        lookupBackEdge, List.find?_cons, hax]
      exact ih
    · have hbne : (a != u) = true := bne_iff_ne.mpr hau
      simp only [List.filter_cons, hbne, ↓reduceIte, lookupBackEdge, List.find?_cons]
      cases a == x
      · exact ih
      · rfl

private theorem lookupBackEdge_mem {edges : List (FnId × Nat)} {x : FnId} {w : Nat}
    (h : lookupBackEdge edges x = some w) : (x, w) ∈ edges := by
  induction edges with
  | nil => cases h
  | cons hd tl ih =>
    rcases hd with ⟨a, w0⟩
    simp only [lookupBackEdge, List.find?_cons] at h
    cases hax : a == x with
    | true =>
      rw [hax] at h
      simp only [Option.map_some, Option.some.injEq] at h
      have heq := eq_of_beq hax
      subst heq; subst h
      exact List.mem_cons_self
    | false =>
      rw [hax] at h
      exact List.mem_cons_of_mem _ (ih h)

private theorem analyzeCalls_mono {analyzeChild : FnId → Except StackBoundError NodeBound}
    {active : List FnId} {caller : FnId} {sites : List CallSite}
    {exit0 exit1 : Nat} {backs0 backs1 : List (FnId × Nat)} {prems0 prems1 : List PremiseId}
    (h : analyzeCalls analyzeChild active caller sites exit0 backs0 prems0 =
      .ok (exit1, backs1, prems1)) :
    exit0 ≤ exit1 ∧
    (∀ x w, lookupBackEdge backs0 x = some w → ∃ w', lookupBackEdge backs1 x = some w' ∧ w ≤ w') ∧
    (∀ sym ov fb prem, CallSite.foreign sym ov (some (fb, prem)) ∈ sites → ov + fb ≤ exit1) ∧
    (∀ callee ov, CallSite.direct callee ov ∈ sites →
      if active.contains callee then
        ∃ w', lookupBackEdge backs1 callee = some w' ∧ ov ≤ w'
      else
        ∃ child, analyzeChild callee = .ok child ∧ ov + child.exitBytes ≤ exit1 ∧
          ∀ anc w, lookupBackEdge child.backEdges anc = some w →
            ∃ w', lookupBackEdge backs1 anc = some w' ∧ ov + w ≤ w') := by
  induction sites generalizing exit0 backs0 prems0 with
  | nil =>
    simp only [analyzeCalls, Except.ok.injEq, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl, rfl⟩ := h
    exact ⟨Nat.le_refl _, fun x w hw => ⟨w, hw, Nat.le_refl w⟩,
      fun _ _ _ _ hm => (by cases hm), fun _ _ hm => (by cases hm)⟩
  | cons site rest ih =>
    cases site with
    | indirect =>
      simp [analyzeCalls] at h
    | foreign sym ov bound =>
      cases bound with
      | none => simp [analyzeCalls] at h
      | some bp =>
        rcases bp with ⟨fb, prem⟩
        simp only [analyzeCalls] at h
        obtain ⟨hex, hbm, hfor, hdir⟩ := ih h
        refine ⟨Nat.le_trans (Nat.le_max_left _ _) hex, hbm, ?_, ?_⟩
        · intro s' ov' fb' p' hm
          cases hm with
          | head => exact Nat.le_trans (Nat.le_max_right _ _) hex
          | tail _ htl => exact hfor s' ov' fb' p' htl
        · intro c ov' hm
          cases hm with
          | tail _ htl => exact hdir c ov' htl
    | direct callee ov =>
      simp only [analyzeCalls] at h
      cases hact : active.contains callee with
      | true =>
        rw [hact] at h
        simp only [↓reduceIte] at h
        obtain ⟨hex, hbm, hfor, hdir⟩ := ih h
        refine ⟨hex, ?_, ?_, ?_⟩
        · intro x w hx
          obtain ⟨w1, hw1, hle1⟩ := lookupBackEdge_mergeBackEdge_mono callee ov backs0 x w hx
          obtain ⟨w2, hw2, hle2⟩ := hbm x w1 hw1
          exact ⟨w2, hw2, Nat.le_trans hle1 hle2⟩
        · intro s' ov' fb' p' hm
          cases hm with
          | tail _ htl => exact hfor s' ov' fb' p' htl
        · intro c ov' hm
          cases hm with
          | head =>
            simp only [hact, ↓reduceIte]
            obtain ⟨w1, hw1, hle1, _⟩ := lookupBackEdge_mergeBackEdge_self callee ov backs0
            obtain ⟨w2, hw2, hle2⟩ := hbm callee w1 hw1
            exact ⟨w2, hw2, Nat.le_trans hle1 hle2⟩
          | tail _ htl => exact hdir c ov' htl
      | false =>
        rw [hact] at h
        simp only [Bool.false_eq_true, ↓reduceIte] at h
        cases hch : analyzeChild callee with
        | error e => rw [hch] at h; cases h
        | ok child =>
          rw [hch] at h
          obtain ⟨hex, hbm, hfor, hdir⟩ := ih h
          refine ⟨Nat.le_trans (Nat.le_max_left _ _) hex, ?_, ?_, ?_⟩
          · intro x w hx
            obtain ⟨w1, hw1, hle1⟩ := lookupBackEdge_mergeBackEdges_mono
              (child.backEdges.map fun (a, w) => (a, ov + w)) backs0 x w hx
            obtain ⟨w2, hw2, hle2⟩ := hbm x w1 hw1
            exact ⟨w2, hw2, Nat.le_trans hle1 hle2⟩
          · intro s' ov' fb' p' hm
            cases hm with
            | tail _ htl => exact hfor s' ov' fb' p' htl
          · intro c ov' hm
            cases hm with
            | head =>
              simp only [hact, Bool.false_eq_true, ↓reduceIte]
              refine ⟨child, hch, Nat.le_trans (Nat.le_max_right _ _) hex, ?_⟩
              intro anc w hw
              have hmem : (anc, ov + w) ∈ child.backEdges.map fun (a, w) => (a, ov + w) :=
                List.mem_map.mpr ⟨(anc, w), lookupBackEdge_mem hw, rfl⟩
              obtain ⟨w1, hw1, hle1⟩ := lookupBackEdge_mergeBackEdges_of_mem (acc := backs0) hmem
              obtain ⟨w2, hw2, hle2⟩ := hbm anc w1 hw1
              exact ⟨w2, hw2, Nat.le_trans hle1 hle2⟩
            | tail _ htl => exact hdir c ov' htl

/-! ### CallStack splitting and recursion-count lemmas -/

private theorem splitAtHit_props {g : CallGraph} {active : List FnId} {cs : CallStack} {anc : FnId}
    {pre : Nat} {tail : CallStack} (h : cs.splitAtHit active = some (anc, pre, tail)) :
    active.contains anc = true ∧ tail.root = anc ∧ tail.depth ≤ cs.depth ∧
    (active.contains cs.root = false → tail.depth < cs.depth) ∧
    (cs.Valid g → tail.Valid g) := by
  induction cs generalizing pre with
  | leaf fn live =>
    unfold CallStack.splitAtHit at h
    cases hc : active.contains fn <;> simp only [hc, Bool.false_eq_true, ↓reduceIte] at h
    · cases h
    · cases Option.some.inj h
      refine ⟨hc, rfl, Nat.le_refl _, fun h0 => ?_, id⟩
      simp only [CallStack.root, hc] at h0; cases h0
  | foreignTop fn live sym ov fb prem =>
    unfold CallStack.splitAtHit at h
    cases hc : active.contains fn <;> simp only [hc, Bool.false_eq_true, ↓reduceIte] at h
    · cases h
    · cases Option.some.inj h
      refine ⟨hc, rfl, Nat.le_refl _, fun h0 => ?_, id⟩
      simp only [CallStack.root, hc] at h0; cases h0
  | frame fn live ov rest ih =>
    unfold CallStack.splitAtHit at h
    cases hc : active.contains fn with
    | true =>
      simp only [hc, ↓reduceIte, Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl, rfl⟩ := h
      refine ⟨hc, rfl, Nat.le_refl _, fun h0 => ?_, id⟩
      simp only [CallStack.root, hc] at h0; cases h0
    | false =>
      simp only [hc, Bool.false_eq_true, ↓reduceIte] at h
      cases hr : rest.splitAtHit active with
      | none => rw [hr] at h; cases h
      | some res =>
        rcases res with ⟨a', p', t'⟩
        rw [hr] at h
        simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl, rfl⟩ := h
        obtain ⟨hmem, hroot, hle, _, hval⟩ := ih hr
        refine ⟨hmem, hroot, by simp [CallStack.depth]; omega,
          fun _ => by simp [CallStack.depth]; omega, fun hv => hval hv.2⟩

private theorem splitAtHit_totalBytes {active : List FnId} {cs : CallStack} {anc : FnId}
    {pre : Nat} {tail : CallStack} (h : cs.splitAtHit active = some (anc, pre, tail)) :
    cs.totalBytes = pre + tail.totalBytes := by
  induction cs generalizing pre with
  | leaf fn live =>
    unfold CallStack.splitAtHit at h
    cases hc : active.contains fn <;> simp only [hc, Bool.false_eq_true, ↓reduceIte] at h
    · cases h
    · cases Option.some.inj h; simp
  | foreignTop fn live sym ov fb prem =>
    unfold CallStack.splitAtHit at h
    cases hc : active.contains fn <;> simp only [hc, Bool.false_eq_true, ↓reduceIte] at h
    · cases h
    · cases Option.some.inj h; simp
  | frame fn live ov rest ih =>
    unfold CallStack.splitAtHit at h
    cases hc : active.contains fn with
    | true =>
      simp only [hc, ↓reduceIte, Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl, rfl⟩ := h; simp
    | false =>
      simp only [hc, Bool.false_eq_true, ↓reduceIte] at h
      cases hr : rest.splitAtHit active with
      | none => rw [hr] at h; cases h
      | some res =>
        rcases res with ⟨a', p', t'⟩
        rw [hr] at h
        simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl, rfl⟩ := h
        have := ih hr
        simp only [CallStack.totalBytes]
        omega

private theorem splitAtHit_cons_none {u : FnId} {active : List FnId} {cs : CallStack}
    (h : cs.splitAtHit (u :: active) = none) : cs.splitAtHit active = none := by
  induction cs with
  | leaf fn live =>
    unfold CallStack.splitAtHit at h ⊢
    cases hc : active.contains fn with
    | false => rfl
    | true =>
      have hc' : (u :: active).contains fn = true := by simp only [List.contains_cons, hc, Bool.or_true]
      rw [hc'] at h; cases h
  | foreignTop fn live sym ov fb prem =>
    unfold CallStack.splitAtHit at h ⊢
    cases hc : active.contains fn with
    | false => rfl
    | true =>
      have hc' : (u :: active).contains fn = true := by simp only [List.contains_cons, hc, Bool.or_true]
      rw [hc'] at h; cases h
  | frame fn live ov rest ih =>
    unfold CallStack.splitAtHit at h ⊢
    cases hc : active.contains fn with
    | true =>
      have hc' : (u :: active).contains fn = true := by simp only [List.contains_cons, hc, Bool.or_true]
      rw [hc'] at h; cases h
    | false =>
      cases hfu : fn == u with
      | true =>
        have hc' : (u :: active).contains fn = true := by simp only [List.contains_cons, hfu, Bool.true_or]
        rw [hc'] at h; cases h
      | false =>
        have hc' : (u :: active).contains fn = false := by simp only [List.contains_cons, hfu, hc, Bool.or_self]
        rw [hc'] at h
        simp only [Bool.false_eq_true, ↓reduceIte] at h ⊢
        cases hr : rest.splitAtHit (u :: active) with
        | some _ => rw [hr] at h; cases h
        | none => rw [ih hr]; rfl

private theorem splitAtHit_cons_ne {u anc : FnId} {active : List FnId} {cs tail : CallStack}
    {pre : Nat} (hne : anc ≠ u) (h : cs.splitAtHit (u :: active) = some (anc, pre, tail)) :
    cs.splitAtHit active = some (anc, pre, tail) := by
  induction cs generalizing pre with
  | leaf fn live =>
    unfold CallStack.splitAtHit at h ⊢
    cases hfu : fn == u with
    | true =>
      simp only [List.contains_cons, hfu, Bool.true_or, ↓reduceIte, Option.some.injEq,
        Prod.mk.injEq] at h
      exact absurd (h.1.symm.trans (eq_of_beq hfu)) hne
    | false =>
      simp only [List.contains_cons, hfu, Bool.false_or] at h
      exact h
  | foreignTop fn live sym ov fb prem =>
    unfold CallStack.splitAtHit at h ⊢
    cases hfu : fn == u with
    | true =>
      simp only [List.contains_cons, hfu, Bool.true_or, ↓reduceIte, Option.some.injEq,
        Prod.mk.injEq] at h
      exact absurd (h.1.symm.trans (eq_of_beq hfu)) hne
    | false =>
      simp only [List.contains_cons, hfu, Bool.false_or] at h
      exact h
  | frame fn live ov rest ih =>
    unfold CallStack.splitAtHit at h ⊢
    cases hfu : fn == u with
    | true =>
      simp only [List.contains_cons, hfu, Bool.true_or, ↓reduceIte, Option.some.injEq,
        Prod.mk.injEq] at h
      exact absurd (h.1.symm.trans (eq_of_beq hfu)) hne
    | false =>
      simp only [List.contains_cons, hfu, Bool.false_or] at h
      cases hc : active.contains fn with
      | true => simp only [hc, ↓reduceIte] at h ⊢; exact h
      | false =>
        simp only [hc, Bool.false_eq_true, ↓reduceIte] at h ⊢
        cases hr : rest.splitAtHit (u :: active) with
        | none => rw [hr] at h; cases h
        | some res =>
          rcases res with ⟨a', p', t'⟩
          rw [hr] at h
          simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq] at h
          obtain ⟨rfl, rfl, rfl⟩ := h
          rw [ih hr]
          rfl

private theorem splitAtHit_cons_self {u : FnId} {active : List FnId} {cs tail : CallStack}
    {pre : Nat} (hnot : active.contains u = false)
    (h : cs.splitAtHit (u :: active) = some (u, pre, tail)) :
    (tail.splitAtHit active = none → cs.splitAtHit active = none) ∧
    (∀ anc pre' tail', tail.splitAtHit active = some (anc, pre', tail') →
      cs.splitAtHit active = some (anc, pre + pre', tail')) ∧
    cs.countBefore u active = tail.countBefore u active := by
  induction cs generalizing pre with
  | leaf fn live =>
    unfold CallStack.splitAtHit at h
    cases hc : (u :: active).contains fn <;> simp only [hc, Bool.false_eq_true, ↓reduceIte] at h
    · cases h
    · cases h
      exact ⟨id, fun _ _ _ h1 => by simpa using h1, rfl⟩
  | foreignTop fn live sym ov fb prem =>
    unfold CallStack.splitAtHit at h
    cases hc : (u :: active).contains fn <;> simp only [hc, Bool.false_eq_true, ↓reduceIte] at h
    · cases h
    · cases h
      exact ⟨id, fun _ _ _ h1 => by simpa using h1, rfl⟩
  | frame fn live ov rest ih =>
    unfold CallStack.splitAtHit at h
    cases hfu : fn == u with
    | true =>
      simp only [List.contains_cons, hfu, Bool.true_or, ↓reduceIte] at h
      cases h
      exact ⟨id, fun _ _ _ h1 => by simpa using h1, rfl⟩
    | false =>
      cases hc : active.contains fn with
      | true =>
        simp only [List.contains_cons, hfu, hc, Bool.false_or, ↓reduceIte, Option.some.injEq,
          Prod.mk.injEq] at h
        have hfn : fn = u := h.1
        subst hfn
        rw [hnot] at hc; cases hc
      | false =>
        simp only [List.contains_cons, hfu, hc, Bool.or_self, Bool.false_eq_true, ↓reduceIte] at h
        cases hr : rest.splitAtHit (u :: active) with
        | none => rw [hr] at h; cases h
        | some res =>
          rcases res with ⟨a', p', t'⟩
          rw [hr] at h
          simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq] at h
          obtain ⟨rfl, rfl, rfl⟩ := h
          obtain ⟨hNone, hSome, hCnt⟩ := ih hr
          refine ⟨?_, ?_, ?_⟩
          · intro htn
            simp only [CallStack.splitAtHit, hc, Bool.false_eq_true, ↓reduceIte, hNone htn]
            rfl
          · intro anc pre' tail' hts
            simp only [CallStack.splitAtHit, hc, Bool.false_eq_true, ↓reduceIte,
              hSome anc pre' tail' hts, Option.map_some, Option.some.injEq, Prod.mk.injEq,
              true_and, and_true]
            omega
          · simp only [CallStack.countBefore, hc, hfu, Bool.false_eq_true, ↓reduceIte, Nat.zero_add]
            exact hCnt

private theorem dropUntil_cons_ne {u a : FnId} (hne : a ≠ u) (l : List FnId) :
    dropUntil u (a :: l) = dropUntil u l := by
  simp [dropUntil, beq_eq_false_iff_ne.mpr hne]

private theorem dropUntil_self (u : FnId) (l : List FnId) :
    dropUntil u (u :: l) = u :: l := by
  simp [dropUntil]

private theorem dropUntil_append_of_ne {u : FnId} (extra active : List FnId)
    (hex : ∀ a ∈ extra, a ≠ u) :
    dropUntil u (extra ++ u :: active) = u :: active := by
  induction extra with
  | nil => exact dropUntil_self u active
  | cons e es ih =>
    rw [List.cons_append, dropUntil_cons_ne (hex e List.mem_cons_self)]
    exact ih fun a ha => hex a (List.mem_cons_of_mem _ ha)

private theorem splitAtHit_respectsRecursion {g : CallGraph} {u : FnId} {active : List FnId}
    {rest tail : CallStack} {pre : Nat}
    (hnot : active.contains u = false)
    (hHit : rest.splitAtHit (u :: active) = some (u, pre, tail))
    (hRec : rest.RespectsRecursionAux g (u :: active))
    (hCnt : ∀ summary, g.lookup u = some summary →
      tail.countBefore u active ≤ summary.recursion.maxActivations) :
    tail.RespectsRecursionAux g active := by
  have go : ∀ (extra : List FnId) (cs : CallStack) (p : Nat),
      (∀ a ∈ extra, a ≠ u) →
      cs.splitAtHit (u :: active) = some (u, p, tail) →
      cs.RespectsRecursionAux g (extra ++ u :: active) →
      tail.RespectsRecursionAux g active := by
    intro extra cs
    induction cs generalizing extra with
    | leaf fn live =>
      intro p _ hS _
      unfold CallStack.splitAtHit at hS
      cases hc : (u :: active).contains fn <;> simp only [hc, Bool.false_eq_true, ↓reduceIte] at hS
      · cases hS
      · cases hS
        exact fun summary hL _ => hCnt summary hL
    | foreignTop fn live sym ov fb prem =>
      intro p _ hS _
      unfold CallStack.splitAtHit at hS
      cases hc : (u :: active).contains fn <;> simp only [hc, Bool.false_eq_true, ↓reduceIte] at hS
      · cases hS
      · cases hS
        exact fun summary hL _ => hCnt summary hL
    | frame fn live ov sub ih =>
      intro p hex hS hR
      unfold CallStack.splitAtHit at hS
      cases hfu : fn == u with
      | true =>
        have heq := eq_of_beq hfu
        subst heq
        simp only [List.contains_cons, beq_self_eq_true, Bool.true_or, ↓reduceIte] at hS
        cases hS
        have hdrop : dropUntil fn (extra ++ fn :: active) = fn :: active :=
          dropUntil_append_of_ne extra active hex
        have hmem : (extra ++ fn :: active).contains fn = true := by
          simp
        have hSub : sub.RespectsRecursionAux g (fn :: active) := by
          have hr2 := hR.2
          simp only [hmem, ↓reduceIte, hdrop] at hr2
          exact hr2
        refine ⟨fun summary hL _ => hCnt summary hL, ?_⟩
        simp only [hnot, Bool.false_eq_true, ↓reduceIte]
        exact hSub
      | false =>
        have hne : fn ≠ u := fun h => by rw [h, beq_self_eq_true] at hfu; cases hfu
        cases hc : active.contains fn with
        | true =>
          simp only [List.contains_cons, hfu, hc, Bool.false_or, ↓reduceIte, Option.some.injEq,
            Prod.mk.injEq] at hS
          exact absurd hS.1 hne
        | false =>
          simp only [List.contains_cons, hfu, hc, Bool.or_self, Bool.false_eq_true, ↓reduceIte] at hS
          cases hsub : sub.splitAtHit (u :: active) with
          | none => rw [hsub] at hS; cases hS
          | some res =>
            rcases res with ⟨a', p', t'⟩
            rw [hsub] at hS
            simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq] at hS
            obtain ⟨hAu, rfl, rfl⟩ := hS
            subst a'
            have hr2 := hR.2
            cases hmem : (extra ++ u :: active).contains fn with
            | false =>
              simp only [hmem, Bool.false_eq_true, ↓reduceIte] at hr2
              exact ih (fn :: extra) p'
                (fun a ha => by cases ha with | head => exact hne | tail _ ht => exact hex a ht)
                hsub hr2
            | true =>
              simp only [hmem, ↓reduceIte] at hr2
              have hdropSplit : ∀ (ext : List FnId),
                  (∀ a ∈ ext, a ≠ u) →
                  (ext ++ u :: active).contains fn = true →
                  ∃ extra', dropUntil fn (ext ++ u :: active) = extra' ++ u :: active ∧
                    ∀ a ∈ extra', a ≠ u := by
                intro ext
                induction ext with
                | nil =>
                  intro _ hm
                  simp only [List.nil_append, List.contains_cons, hfu, hc, Bool.or_self] at hm
                  cases hm
                | cons e es ihe =>
                  intro hex' hm
                  by_cases he : e = fn
                  · subst he
                    exact ⟨e :: es, by simp [dropUntil], hex'⟩
                  · rw [List.cons_append, dropUntil_cons_ne he]
                    have hne' : (fn == e) = false := beq_eq_false_iff_ne.mpr (Ne.symm he)
                    have hmem' : (es ++ u :: active).contains fn = true := by
                      simp only [List.cons_append, List.contains_cons, hne', Bool.false_or] at hm
                      exact hm
                    exact ihe (fun a ha => hex' a (List.mem_cons_of_mem _ ha)) hmem'
              obtain ⟨extra', hdeq, hex'⟩ := hdropSplit extra hex hmem
              rw [hdeq] at hr2
              exact ih extra' p' hex' hsub hr2
  exact go [] rest pre (fun _ hm => nomatch hm) hHit hRec

/-! ### Core inductive soundness theorem for `analyzeNode` and `analyzeCallGraph` -/

private theorem analyzeNode_sound (g : CallGraph) :
    ∀ (fuel : Nat) (active : List FnId) (u : FnId) (nb : NodeBound),
      analyzeNode g fuel active u = .ok nb →
      active.contains u = false →
      ∀ (cs : CallStack),
        cs.root = u →
        cs.Valid g →
        cs.RespectsRecursionAux g active →
        (cs.splitAtHit active = none → cs.totalBytes ≤ nb.exitBytes) ∧
        (∀ anc pre tail, cs.splitAtHit active = some (anc, pre, tail) →
          ∃ w, lookupBackEdge nb.backEdges anc = some w ∧ pre ≤ w) := by
  intro fuel
  induction fuel with
  | zero =>
    intro _ _ _ h; simp [analyzeNode] at h
  | succ fuel ihFuel =>
    intro active u nb hNode hNotAct
    simp only [analyzeNode] at hNode
    cases hLook : g.lookup u with
    | none => rw [hLook] at hNode; cases hNode
    | some fn =>
      rw [hLook] at hNode
      dsimp only at hNode
      cases hCalls : analyzeCalls (analyzeNode g fuel (u :: active)) (u :: active) u fn.calls 0 [] [] with
      | error e => rw [hCalls] at hNode; cases hNode
      | ok res =>
        rcases res with ⟨maxExit, childBacks, prems⟩
        rw [hCalls] at hNode
        dsimp only at hNode
        obtain ⟨_, _, hFor, hDir⟩ := analyzeCalls_mono hCalls
        have inner : ∀ (d : Nat) (cs : CallStack),
            cs.depth ≤ d →
            cs.root = u →
            cs.Valid g →
            cs.RespectsRecursionAux g active →
            (match lookupBackEdge childBacks u with
             | none =>
               (cs.splitAtHit active = none → cs.totalBytes ≤ fn.frameBytes + maxExit) ∧
               (∀ anc pre tail, cs.splitAtHit active = some (anc, pre, tail) →
                 ∃ w, lookupBackEdge childBacks anc = some w ∧ pre ≤ fn.frameBytes + w)
             | some selfEdgeCost =>
               let k := cs.countBefore u active - 1
               (cs.splitAtHit active = none →
                 cs.totalBytes ≤ k * (fn.frameBytes + selfEdgeCost) + fn.frameBytes + maxExit) ∧
               (∀ anc pre tail, cs.splitAtHit active = some (anc, pre, tail) →
                 ∃ w, lookupBackEdge childBacks anc = some w ∧ anc ≠ u ∧
                   pre ≤ k * (fn.frameBytes + selfEdgeCost) + fn.frameBytes + w)) := by
          intro d
          induction d with
          | zero =>
            intro cs hd
            cases cs <;> simp [CallStack.depth] at hd
          | succ d ihD =>
            intro cs hd hRoot hVal hRec
            cases cs with
            | leaf fn' live =>
              simp only [CallStack.root] at hRoot; subst fn'
              obtain ⟨s', hL', hLive⟩ := hVal
              rw [hLook] at hL'; cases Option.some.inj hL'
              have hNoHit : (CallStack.leaf u live).splitAtHit active = none := by
                simp only [CallStack.splitAtHit, hNotAct, Bool.false_eq_true, ↓reduceIte]
              cases lookupBackEdge childBacks u with
              | none =>
                refine ⟨fun _ => by simp only [CallStack.totalBytes]; omega,
                  fun _ _ _ hh => by rw [hNoHit] at hh; cases hh⟩
              | some selfW =>
                refine ⟨fun _ => by simp only [CallStack.totalBytes]; omega,
                  fun _ _ _ hh => by rw [hNoHit] at hh; cases hh⟩
            | foreignTop fn' live sym ov fb prem =>
              simp only [CallStack.root] at hRoot; subst fn'
              obtain ⟨s', fb', hL', hLive, hMem, hFb⟩ := hVal
              rw [hLook] at hL'; cases Option.some.inj hL'
              have hFBound := hFor sym ov fb' prem hMem
              have hNoHit : (CallStack.foreignTop u live sym ov fb prem).splitAtHit active = none := by
                simp only [CallStack.splitAtHit, hNotAct, Bool.false_eq_true, ↓reduceIte]
              cases lookupBackEdge childBacks u with
              | none =>
                refine ⟨fun _ => by simp only [CallStack.totalBytes]; omega,
                  fun _ _ _ hh => by rw [hNoHit] at hh; cases hh⟩
              | some selfW =>
                refine ⟨fun _ => by simp only [CallStack.totalBytes]; omega,
                  fun _ _ _ hh => by rw [hNoHit] at hh; cases hh⟩
            | frame fn' live ov rest =>
              simp only [CallStack.root] at hRoot; subst fn'
              obtain ⟨⟨s', hL', hLive, hMem⟩, hRestVal⟩ := hVal
              rw [hLook] at hL'; cases Option.some.inj hL'
              have hRestRec : rest.RespectsRecursionAux g (u :: active) := by
                have hr2 := hRec.2
                simp only [hNotAct, Bool.false_eq_true, ↓reduceIte] at hr2
                exact hr2
              have hEdge := hDir rest.root ov hMem
              cases hRestHit : rest.splitAtHit (u :: active) with
              | none =>
                have hRestNotAct : (u :: active).contains rest.root = false := by
                  cases hc : (u :: active).contains rest.root with
                  | false => rfl
                  | true =>
                    cases rest <;> simp only [CallStack.root] at hc <;>
                      simp only [CallStack.splitAtHit, hc, ↓reduceIte] at hRestHit <;> cases hRestHit
                rw [hRestNotAct] at hEdge
                simp only [Bool.false_eq_true, ↓reduceIte] at hEdge
                obtain ⟨child, hChildNode, hChildExit, _⟩ := hEdge
                have hChildBound := (ihFuel (u :: active) rest.root child hChildNode hRestNotAct
                  rest rfl hRestVal hRestRec).1 hRestHit
                have hNoHit : (CallStack.frame u live ov rest).splitAtHit active = none := by
                  simp only [CallStack.splitAtHit, hNotAct, Bool.false_eq_true, ↓reduceIte,
                    splitAtHit_cons_none hRestHit]
                  rfl
                cases lookupBackEdge childBacks u with
                | none =>
                  refine ⟨fun _ => by simp only [CallStack.totalBytes]; omega,
                    fun _ _ _ hh => by rw [hNoHit] at hh; cases hh⟩
                | some selfW =>
                  refine ⟨fun _ => by simp only [CallStack.totalBytes]; omega,
                    fun _ _ _ hh => by rw [hNoHit] at hh; cases hh⟩
              | some hitRes =>
                rcases hitRes with ⟨hit, preRest, tailRest⟩
                obtain ⟨hHitMem, hTailRoot, hTailLe, _, hTailVal⟩ := splitAtHit_props (g := g) hRestHit
                have hHitBound : ∃ wHit, lookupBackEdge childBacks hit = some wHit ∧
                    ov + preRest ≤ wHit := by
                  cases hRootAct : (u :: active).contains rest.root with
                  | true =>
                    rw [hRootAct] at hEdge
                    simp only [↓reduceIte] at hEdge
                    have hPreZero : hit = rest.root ∧ preRest = 0 := by
                      cases rest <;> simp only [CallStack.root] at hRootAct ⊢ <;>
                        simp only [CallStack.splitAtHit, hRootAct, ↓reduceIte, Option.some.injEq,
                          Prod.mk.injEq] at hRestHit <;>
                        exact ⟨hRestHit.1.symm, hRestHit.2.1.symm⟩
                    obtain ⟨rfl, rfl⟩ := hPreZero
                    obtain ⟨w', hw', hle⟩ := hEdge
                    exact ⟨w', hw', by omega⟩
                  | false =>
                    rw [hRootAct] at hEdge
                    simp only [Bool.false_eq_true, ↓reduceIte] at hEdge
                    obtain ⟨child, hChildNode, _, hChildBacks⟩ := hEdge
                    obtain ⟨wc, hwc, hleC⟩ := (ihFuel (u :: active) rest.root child hChildNode hRootAct
                      rest rfl hRestVal hRestRec).2 hit preRest tailRest hRestHit
                    obtain ⟨w', hw', hle'⟩ := hChildBacks hit wc hwc
                    exact ⟨w', hw', by omega⟩
                obtain ⟨wHit, hwHit, hleHit⟩ := hHitBound
                by_cases hHitU : hit = u
                · cases hHitU
                  rw [hwHit]
                  obtain ⟨hTailNone, hTailSome, hRestCnt⟩ := splitAtHit_cons_self hNotAct hRestHit
                  have hCntSelf : (CallStack.frame u live ov rest).countBefore u active =
                      1 + tailRest.countBefore u active := by
                    simp only [CallStack.countBefore, hNotAct, beq_self_eq_true,
                      Bool.false_eq_true, ↓reduceIte, hRestCnt]
                  have hTailPos : 1 ≤ tailRest.countBefore u active := by
                    cases tailRest with
                    | leaf fn'' _ =>
                      simp only [CallStack.root] at hTailRoot; subst fn''
                      simp only [CallStack.countBefore, hNotAct, beq_self_eq_true,
                        Bool.false_eq_true, ↓reduceIte]
                      exact Nat.le_refl 1
                    | foreignTop fn'' _ _ _ _ _ =>
                      simp only [CallStack.root] at hTailRoot; subst fn''
                      simp only [CallStack.countBefore, hNotAct, beq_self_eq_true,
                        Bool.false_eq_true, ↓reduceIte]
                      exact Nat.le_refl 1
                    | frame fn'' _ _ _ =>
                      simp only [CallStack.root] at hTailRoot; subst fn''
                      simp only [CallStack.countBefore, hNotAct, beq_self_eq_true,
                        Bool.false_eq_true, ↓reduceIte]
                      omega
                  have hTailCntBound : ∀ summary, g.lookup u = some summary →
                      tailRest.countBefore u active ≤ summary.recursion.maxActivations := by
                    intro summary hLu
                    have hOuter := hRec.1 summary hLu hNotAct
                    omega
                  have hTailRec := splitAtHit_respectsRecursion hNotAct hRestHit hRestRec hTailCntBound
                  have hTailDepth : tailRest.depth ≤ d := by
                    simp only [CallStack.depth] at hd; omega
                  have hIH := ihD tailRest hTailDepth hTailRoot (hTailVal hRestVal) hTailRec
                  rw [hwHit] at hIH
                  have hK : (CallStack.frame u live ov rest).countBefore u active - 1 =
                      (tailRest.countBefore u active - 1) + 1 := by omega
                  refine ⟨?_, ?_⟩
                  · intro hNoHit
                    have hTailNoHit : tailRest.splitAtHit active = none := by
                      cases hts : tailRest.splitAtHit active with
                      | none => rfl
                      | some res' =>
                        rcases res' with ⟨a', p', t'⟩
                        have hSome := hTailSome a' p' t' hts
                        simp only [CallStack.splitAtHit, hNotAct, Bool.false_eq_true, ↓reduceIte,
                          hSome, Option.map_some] at hNoHit
                        cases hNoHit
                    have hTailTotal := hIH.1 hTailNoHit
                    have hRestTotal := splitAtHit_totalBytes hRestHit
                    simp only [CallStack.totalBytes]
                    rw [hK, Nat.add_mul, Nat.one_mul]
                    omega
                  · intro anc pre tail hSome
                    simp only [CallStack.splitAtHit, hNotAct, Bool.false_eq_true, ↓reduceIte] at hSome
                    cases hts : tailRest.splitAtHit active with
                    | none =>
                      rw [hTailNone hts] at hSome; cases hSome
                    | some res' =>
                      rcases res' with ⟨a', p', t'⟩
                      rw [hTailSome a' p' t' hts] at hSome
                      simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq] at hSome
                      obtain ⟨rfl, rfl, rfl⟩ := hSome
                      obtain ⟨wA, hwA, hAncNe, hleA⟩ := hIH.2 a' p' t' hts
                      refine ⟨wA, hwA, hAncNe, ?_⟩
                      rw [hK, Nat.add_mul, Nat.one_mul]
                      omega
                · have hHitEq := splitAtHit_cons_ne hHitU hRestHit
                  have hFrameHit : (CallStack.frame u live ov rest).splitAtHit active =
                      some (hit, live + ov + preRest, tailRest) := by
                    simp only [CallStack.splitAtHit, hNotAct, Bool.false_eq_true, ↓reduceIte,
                      hHitEq, Option.map_some]
                  cases lookupBackEdge childBacks u with
                  | none =>
                    refine ⟨fun hNo => (by rw [hFrameHit] at hNo; cases hNo), ?_⟩
                    intro anc pre tail hSome
                    rw [hFrameHit] at hSome
                    simp only [Option.some.injEq, Prod.mk.injEq] at hSome
                    obtain ⟨rfl, rfl, rfl⟩ := hSome
                    exact ⟨wHit, hwHit, by omega⟩
                  | some selfW =>
                    refine ⟨fun hNo => (by rw [hFrameHit] at hNo; cases hNo), ?_⟩
                    intro anc pre tail hSome
                    rw [hFrameHit] at hSome
                    simp only [Option.some.injEq, Prod.mk.injEq] at hSome
                    obtain ⟨rfl, rfl, rfl⟩ := hSome
                    exact ⟨wHit, hwHit, hHitU, by omega⟩
        intro cs hRoot hVal hRec
        have hIn := inner cs.depth cs (Nat.le_refl _) hRoot hVal hRec
        cases hSelf : lookupBackEdge childBacks u with
        | none =>
          rw [hSelf] at hNode hIn
          cases Except.ok.inj hNode
          refine ⟨hIn.1, ?_⟩
          intro anc pre tail hSome
          obtain ⟨w, hw, hle⟩ := hIn.2 anc pre tail hSome
          refine ⟨fn.frameBytes + w, ?_, hle⟩
          rw [lookupBackEdge_map, hw]; rfl
        | some selfW =>
          rw [hSelf] at hNode hIn
          cases hPol : fn.recursion with
          | forbidden => rw [hPol] at hNode; cases hNode
          | bounded maxDepth =>
            rw [hPol] at hNode
            cases Except.ok.inj hNode
            have hCountLe : cs.countBefore u active ≤ maxDepth + 1 := by
              have hOuter : cs.countBefore u active ≤ fn.recursion.maxActivations := by
                cases cs with
                | leaf fn' _ =>
                  simp only [CallStack.root] at hRoot; subst fn'
                  exact hRec fn hLook hNotAct
                | foreignTop fn' _ _ _ _ _ =>
                  simp only [CallStack.root] at hRoot; subst fn'
                  exact hRec fn hLook hNotAct
                | frame fn' _ _ _ =>
                  simp only [CallStack.root] at hRoot; subst fn'
                  exact hRec.1 fn hLook hNotAct
              simpa [hPol, RecursionPolicy.maxActivations] using hOuter
            have hKLe : cs.countBefore u active - 1 ≤ maxDepth := by omega
            have hMulLe : (cs.countBefore u active - 1) * (fn.frameBytes + selfW) ≤
                maxDepth * (fn.frameBytes + selfW) :=
              Nat.mul_le_mul_right (fn.frameBytes + selfW) hKLe
            dsimp only
            refine ⟨fun hNone => Nat.le_trans (hIn.1 hNone) (by omega), ?_⟩
            intro anc pre tail hSome
            obtain ⟨w, hw, hAncNe, hle⟩ := hIn.2 anc pre tail hSome
            refine ⟨maxDepth * (fn.frameBytes + selfW) + fn.frameBytes + w, ?_, by omega⟩
            rw [lookupBackEdge_map, lookupBackEdge_filter_ne _ hAncNe, hw]
            rfl

private theorem splitAtHit_nil (cs : CallStack) : cs.splitAtHit [] = none := by
  induction cs with
  | leaf _ _ => rfl
  | foreignTop _ _ _ _ _ _ => rfl
  | frame _ _ _ _ ih => simp [CallStack.splitAtHit, ih]

/-- **General multi-frame call-graph soundness theorem.**
For every call graph accepted by `analyzeCallGraph g entry = .ok report`, every dynamic
call stack rooted at `entry` whose frames stay within their allocated `frameBytes` and
whose cycles obey declared recursion depth bounds uses at most `report.boundBytes` bytes. -/
theorem analyzeCallGraph_sound {g : CallGraph} {entry : FnId} {report : StackBoundReport}
    (analyzed : analyzeCallGraph g entry = .ok report)
    {cs : CallStack} (hRoot : cs.root = entry)
    (hValid : cs.Valid g) (hRec : cs.RespectsRecursion g) :
    cs.totalBytes ≤ report.boundBytes := by
  unfold analyzeCallGraph at analyzed
  cases hDup : g.duplicateId? with
  | some _ => rw [hDup] at analyzed; cases analyzed
  | none =>
    rw [hDup] at analyzed
    dsimp only at analyzed
    cases hNode : analyzeNode g (g.functions.length + 1) [] entry with
    | error _ => rw [hNode] at analyzed; cases analyzed
    | ok nb =>
      rw [hNode] at analyzed
      cases Except.ok.inj analyzed
      exact (analyzeNode_sound g (g.functions.length + 1) [] entry nb hNode rfl cs hRoot hValid hRec).1
        (splitAtHit_nil cs)

/-! ## 3. Policy Enforcement against `[policy] max-stack-bytes` and Registered Rule ID -/

/-- The registered specification rule ID cited on every stack-budget refusal:
`ConcreteSpec.Project.ClauseAccepted@1`. -/
def stackPolicyRule : RuleId := clauseRule

/-- Proof witness that `stackPolicyRule` is registered in `ConcreteSpec.Core.registeredRules`. -/
def registeredStackPolicyRule : RegisteredRule :=
  ⟨stackPolicyRule, by decide⟩

theorem validateRule_stackPolicyRule :
    validateRule stackPolicyRule = some registeredStackPolicyRule := by
  decide

/-- Project a static stack-bound analysis outcome into `ConcreteSpec.Project.Evidence Nat`. -/
def analysisEvidence : Except StackBoundError StackBoundReport → Evidence Nat
  | .ok report => .established report.boundBytes report.premises .function
  | .error _ => .unknown .function

/-- Attach static stack-bound evidence to an existing `FunctionFacts` record. -/
def withStackEvidence (facts : FunctionFacts)
    (analysis : Except StackBoundError StackBoundReport) : FunctionFacts :=
  { facts with stackBytes := analysisEvidence analysis }

/-- Construct a `FunctionFacts` record carrying only the static stack-bound evidence. -/
def stackOnlyFacts (entry : FnId)
    (analysis : Except StackBoundError StackBoundReport) : FunctionFacts :=
  { name := entry
    allocates := .unknown .function
    blocks := .unknown .function
    callsForeign := .unknown .function
    terminates := .unknown .function
    stackBytes := analysisEvidence analysis }

/-- Typed refusal returned when a program fails `[policy] max-stack-bytes`. -/
inductive StackBudgetRefusal where
  | noBound (entry : FnId) (limitBytes : Nat) (reason : StackBoundError)
  | exceedsBudget (entry : FnId) (boundBytes limitBytes : Nat)
  | unacceptedPremise (entry : FnId) (boundBytes limitBytes : Nat) (premise : PremiseId)
  deriving DecidableEq, Repr

/-- Every stack-budget refusal cites the exact registered specification rule `ClauseAccepted@1`. -/
def StackBudgetRefusal.ruleId (_ : StackBudgetRefusal) : RuleId := stackPolicyRule

/-- Registered rule handle for diagnostic rendering and audit checks. -/
def StackBudgetRefusal.registeredRule (_ : StackBudgetRefusal) : RegisteredRule :=
  registeredStackPolicyRule

/-- Exact projection into `ConcreteSpec.Project.PolicyRefusal`. -/
def StackBudgetRefusal.toPolicyRefusal : StackBudgetRefusal → PolicyRefusal
  | .noBound fn limit _ => ⟨fn, .maxStackBytes limit, .function, .unknown⟩
  | .exceedsBudget fn _ limit => ⟨fn, .maxStackBytes limit, .function, .contradicted⟩
  | .unacceptedPremise fn _ limit prem =>
    ⟨fn, .maxStackBytes limit, .function, .unacceptedAssumption prem⟩

/-- Accepted compile-time stack-budget result. -/
structure StackBudgetCertificate where
  entry : FnId
  boundBytes : Nat
  limitBytes : Nat
  premises : List PremiseId
  deriving DecidableEq, Repr

/-- Compare a call graph's static stack bound against `maxStackBytes` (from `Concrete.toml`
`[policy] max-stack-bytes` or its default `8 MiB`), refusing with `ClauseAccepted@1` when no
bound exists, the bound exceeds `maxStackBytes`, or an unaccepted premise is required. -/
def checkStackBudget (g : CallGraph) (entry : FnId) (maxStackBytes : Nat)
    (acceptableAssumptions : List PremiseId := []) :
    Except StackBudgetRefusal StackBudgetCertificate :=
  match analyzeCallGraph g entry with
  | .error reason => .error (.noBound entry maxStackBytes reason)
  | .ok report =>
    if report.boundBytes > maxStackBytes then
      .error (.exceedsBudget entry report.boundBytes maxStackBytes)
    else
      match report.premises.find? (fun p => !acceptableAssumptions.contains p) with
      | some prem => .error (.unacceptedPremise entry report.boundBytes maxStackBytes prem)
      | none => .ok ⟨entry, report.boundBytes, maxStackBytes, report.premises⟩

/-- Every `checkStackBudget` verdict matches `ConcreteSpec.Project.checkClause` directly. -/
theorem checkStackBudget_matches_checkClause (g : CallGraph) (entry : FnId)
    (maxStackBytes : Nat) (allowed : List PremiseId) :
    let req : Requirement := ⟨.maxStackBytes maxStackBytes, allowed⟩
    let facts : FunctionFacts := stackOnlyFacts entry (analyzeCallGraph g entry)
    match checkStackBudget g entry maxStackBytes allowed with
    | .ok cert =>
      cert.entry = entry ∧ cert.limitBytes = maxStackBytes ∧
      analyzeCallGraph g entry = .ok ⟨entry, cert.boundBytes, cert.premises⟩ ∧
      cert.boundBytes ≤ maxStackBytes ∧
      (∀ p ∈ cert.premises, p ∈ allowed) ∧
      checkClause req facts = .ok () ∧
      ClauseAccepted (req, facts)
    | .error refusal =>
      refusal.ruleId = clauseRule ∧
      validateRule refusal.ruleId = some registeredStackPolicyRule ∧
      checkClause req facts = .error refusal.toPolicyRefusal ∧
      ¬ ClauseAccepted (req, facts) := by
  dsimp only
  unfold checkStackBudget
  cases hA : analyzeCallGraph g entry with
  | error reason =>
    have hCl : checkClause ⟨.maxStackBytes maxStackBytes, allowed⟩
        (stackOnlyFacts entry (.error reason)) =
        Except.error ⟨entry, .maxStackBytes maxStackBytes, .function, .unknown⟩ := rfl
    have hNot : ¬ ClauseAccepted (⟨.maxStackBytes maxStackBytes, allowed⟩,
        stackOnlyFacts entry (.error reason)) := by
      intro hAcc
      have hOk := (checkClause_correct ⟨.maxStackBytes maxStackBytes, allowed⟩
        (stackOnlyFacts entry (.error reason))).mpr hAcc
      rw [hCl] at hOk
      cases hOk
    exact ⟨rfl, validateRule_stackPolicyRule, hCl, hNot⟩
  | ok report =>
    have hEntry : report.entry = entry := by
      unfold analyzeCallGraph at hA
      cases hD : g.duplicateId? with
      | some _ => rw [hD] at hA; cases hA
      | none =>
        rw [hD] at hA; dsimp only at hA
        cases hN : analyzeNode g (g.functions.length + 1) [] entry with
        | error _ => rw [hN] at hA; cases hA
        | ok _ => rw [hN] at hA; cases Except.ok.inj hA; rfl
    by_cases hGt : report.boundBytes > maxStackBytes
    · have hLeFalse : decide (report.boundBytes ≤ maxStackBytes) = false :=
        decide_eq_false (Nat.not_le_of_gt hGt)
      have hCl : checkClause ⟨.maxStackBytes maxStackBytes, allowed⟩
          (stackOnlyFacts entry (.ok report)) =
          Except.error ⟨entry, .maxStackBytes maxStackBytes, .function, .contradicted⟩ := by
        change (if !(decide (report.boundBytes ≤ maxStackBytes)) then
          Except.error (PolicyRefusal.mk entry (.maxStackBytes maxStackBytes) .function .contradicted)
          else match report.premises.find? (fun id => !allowed.contains id) with
            | some id => Except.error (PolicyRefusal.mk entry (.maxStackBytes maxStackBytes) .function (.unacceptedAssumption id))
            | none => Except.ok ()) = _
        rw [hLeFalse]; rfl
      have hNot : ¬ ClauseAccepted (⟨.maxStackBytes maxStackBytes, allowed⟩,
          stackOnlyFacts entry (.ok report)) := by
        intro hAcc
        have hOk := (checkClause_correct ⟨.maxStackBytes maxStackBytes, allowed⟩
          (stackOnlyFacts entry (.ok report))).mpr hAcc
        rw [hCl] at hOk
        cases hOk
      simp only [hGt, ↓reduceIte]
      exact ⟨rfl, validateRule_stackPolicyRule, hCl, hNot⟩
    · have hLe : report.boundBytes ≤ maxStackBytes := Nat.le_of_not_gt hGt
      have hLeTrue : decide (report.boundBytes ≤ maxStackBytes) = true := decide_eq_true hLe
      simp only [hGt, ↓reduceIte]
      cases hFind : report.premises.find? (fun p => !allowed.contains p) with
      | some prem =>
        have hCl : checkClause ⟨.maxStackBytes maxStackBytes, allowed⟩
            (stackOnlyFacts entry (.ok report)) =
            Except.error ⟨entry, .maxStackBytes maxStackBytes, .function, .unacceptedAssumption prem⟩ := by
          change (if !(decide (report.boundBytes ≤ maxStackBytes)) then
            Except.error (PolicyRefusal.mk entry (.maxStackBytes maxStackBytes) .function .contradicted)
            else match report.premises.find? (fun id => !allowed.contains id) with
              | some id => Except.error (PolicyRefusal.mk entry (.maxStackBytes maxStackBytes) .function (.unacceptedAssumption id))
              | none => Except.ok ()) = _
          rw [hLeTrue, hFind]; rfl
        have hNot : ¬ ClauseAccepted (⟨.maxStackBytes maxStackBytes, allowed⟩,
            stackOnlyFacts entry (.ok report)) := by
          intro hAcc
          have hOk := (checkClause_correct ⟨.maxStackBytes maxStackBytes, allowed⟩
            (stackOnlyFacts entry (.ok report))).mpr hAcc
          rw [hCl] at hOk
          cases hOk
        exact ⟨rfl, validateRule_stackPolicyRule, hCl, hNot⟩
      | none =>
        have hCl : checkClause ⟨.maxStackBytes maxStackBytes, allowed⟩
            (stackOnlyFacts entry (.ok report)) = Except.ok () := by
          change (if !(decide (report.boundBytes ≤ maxStackBytes)) then
            Except.error (PolicyRefusal.mk entry (.maxStackBytes maxStackBytes) .function .contradicted)
            else match report.premises.find? (fun id => !allowed.contains id) with
              | some id => Except.error (PolicyRefusal.mk entry (.maxStackBytes maxStackBytes) .function (.unacceptedAssumption id))
              | none => Except.ok ()) = _
          rw [hLeTrue, hFind]; rfl
        have hAcc : ClauseAccepted (⟨.maxStackBytes maxStackBytes, allowed⟩,
            stackOnlyFacts entry (.ok report)) :=
          (checkClause_correct ⟨.maxStackBytes maxStackBytes, allowed⟩
            (stackOnlyFacts entry (.ok report))).mp (by rw [hCl]; rfl)
        have hAllMem : ∀ p ∈ report.premises, p ∈ allowed := by
          intro p hp
          have hFalse := List.find?_eq_none.mp hFind p hp
          simpa using hFalse
        rcases report with ⟨rEntry, rBound, rPrems⟩
        subst hEntry
        exact ⟨rfl, rfl, rfl, hLe, hAllMem, hCl, hAcc⟩

/-- Soundness corollary: every valid call stack of a budget-accepted call graph stays within
both `cert.boundBytes` and `maxStackBytes`. -/
theorem checkStackBudget_callStack_sound {g : CallGraph} {entry : FnId} {maxStackBytes : Nat}
    {allowed : List PremiseId} {cert : StackBudgetCertificate}
    (accepted : checkStackBudget g entry maxStackBytes allowed = .ok cert)
    {cs : CallStack} (hRoot : cs.root = entry)
    (hValid : cs.Valid g) (hRec : cs.RespectsRecursion g) :
    cs.totalBytes ≤ cert.boundBytes ∧ cs.totalBytes ≤ maxStackBytes := by
  have hm := checkStackBudget_matches_checkClause g entry maxStackBytes allowed
  rw [accepted] at hm
  obtain ⟨_, _, hAn, hLe, _, _, _⟩ := hm
  have hB := analyzeCallGraph_sound hAn hRoot hValid hRec
  exact ⟨hB, Nat.le_trans hB hLe⟩

/-- On a single-function leaf call graph `{ functions := [⟨entry, frameBytes, .forbidden, []⟩] }`,
`analyzeCallGraph` succeeds with exact bound `frameBytes` and zero premises. -/
theorem analyzeCallGraph_singleton_leaf (entry : FnId) (frameBytes : Nat) :
    analyzeCallGraph
        { functions := [{ id := entry, frameBytes, recursion := .forbidden, calls := [] }] }
        entry =
      .ok ⟨entry, frameBytes, []⟩ := by
  simp [analyzeCallGraph, CallGraph.duplicateId?, CallGraph.duplicateId?.go,
    analyzeNode, CallGraph.lookup, analyzeCalls, lookupBackEdge]

end Concrete.Backend.StackBound

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realize equation lemmas of exported definitions here so all importers share one realization.
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.RecursionPolicy.maxActivations.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.RecursionPolicy.maxActivations.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallGraph.lookup.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallGraph.duplicateId?.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallGraph.duplicateId?.go.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallGraph.duplicateId?.go.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.mergeBackEdge.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.mergeBackEdge.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.mergeBackEdges.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.mergeBackEdges.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.lookupBackEdge.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.appendUniquePremises.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.appendUniquePremises.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analyzeCalls.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analyzeCalls.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analyzeNode.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analyzeNode.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analyzeCallGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.root.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.root.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.root.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.depth.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.depth.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.depth.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.totalBytes.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.totalBytes.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.totalBytes.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.Valid.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.Valid.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.Valid.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.splitAtHit.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.splitAtHit.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.splitAtHit.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.countBefore.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.countBefore.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.countBefore.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.dropUntil.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.dropUntil.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.RespectsRecursionAux.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.RespectsRecursionAux.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.RespectsRecursionAux.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.RespectsRecursion.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.stackPolicyRule.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.registeredStackPolicyRule.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analysisEvidence.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analysisEvidence.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.withStackEvidence.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.stackOnlyFacts.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.StackBudgetRefusal.ruleId.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.StackBudgetRefusal.registeredRule.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.StackBudgetRefusal.toPolicyRefusal.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.StackBudgetRefusal.toPolicyRefusal.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.StackBudgetRefusal.toPolicyRefusal.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.checkStackBudget.eq_1
