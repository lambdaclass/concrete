import ConcreteSpec.Spec.ProjectPolicy
import ConcreteSpec.Spec.Rules

/-!
# Static Stack-Bound Analyzer (Round 2: SCC Condensation, Backend-Parametric Frame Sources, Policy)

## Design

Concrete follows the owner rules of **no hidden traps** and **compile-time bounded execution**
(SPARK style): a program's worst-case stack demand must be statically bounded and checked
against the project's `[policy] max-stack-bytes` budget (default `8 MiB`,
`Driver.productionImageStackBytes`; Amendment 2026-12-06, ROADMAP R-0575, R-0581, R-0508,
R-0754, R-0505, R-0704) before publication, refusing with `MaxStackBytesAccepted@1` when the
bound is unknown, exceeds the budget, or depends on an unaccepted premise.

### 1. Frame sizes are backend-parametric; the admitted Slice 0 bound comes from final linked binaries (R-0581, R-0754)

Per Amendment 2026-12-06 item 3 and ROADMAP R-0581 / R-0754, stack bytes are **never** derived
from BIR virtual slot counts, and the final admitted stack bound on **both LLVM and LCB** must
come from each backend's final linked binary (covering Concrete-owned `main`, `concrete_body`,
`concrete_rt_write_all`, and external-call entry depths), decoded in Lean without Python or Bash
in the installed CLI path.

To keep the call-graph analyzer, SCC condensation, soundness theorem, and policy enforcement
shared across all backends, this module is parameterized over a `FrameSizeSource Fn` supplying
per-function `frameBytes : Fn → Option Nat` (failing closed with `.missingFrameSize` on `none`),
ABI `callOverhead : Fn → FnId → Nat`, and any `sourcePremises : List PremiseId`:

* **`lcbPlanFrameSource`** (in `Concrete.Backend.StackBound.Slice0`): uses LCB's verified
  pre-emission frame planner `LeanCompilerBackend.Verified.planFrame f`
  (`((8 * (f.valueWidths.size + phiCapacity f) + 15) / 16) * 16`, 16-byte aligned, capped at
  `4080` bytes). This is an **LCB artifact-level frame fact** covering `concrete_body` at the
  `StackMIR` / `TypedA64` boundary that the eventual final-image binary decoder must agree with
  on LCB; it does **not** cover LLVM, `main`, `concrete_rt_write_all`, or linked binary bytes.
* **Final linked binary source (LLVM and LCB — next round, R-0754)**: needs an ELF (and Mach-O
  when required) parser plus target ISA prologue/frame decoder over the published executable
  bytes to populate `FrameSizeSource` for `main`, `concrete_body`, and `concrete_rt_write_all`
  on both backends. ELF parsing is being built on branch `wip/image-checker-m1` (this branch
  does not depend on it yet). Meanwhile:
  - on LCB, `Driver.selectBuild` enforces `checkLCBInputBudget` (`lcbPlanFrameSource`) before
    publication, and whole-image stack adequacy beyond `concrete_body` remains covered by the
    named catalog premise `P_image_stack` (alongside `P_lcb_native` / `P_lcb_compatibility`,
    `P_lcb_runtime_lowering`, `P_assembler`, `P_linker`, `P_image_decode`, `P_loader`, `P_rt`);
  - on LLVM, `unavailableFrameSource "llvm"` fails closed as `notEstablished` in `concrete facts`
    (never substituting BIR slot counts), and whole-image stack adequacy remains covered by
    `P_image_stack` (alongside `P_print`, `P_toolchain[llvm]`, `P_linker`, `P_image_decode`,
    `P_loader`, `P_rt`) until R-0754 connects the final-image decoder.

### 2. SCC-based call-graph analysis and OD82 one-measure-per-component recursion

A call graph `CallGraph` consists of `FunctionSummary` nodes carrying:
* `id : FnId` (unique across `g.functions`; duplicates fail closed with `.duplicateFunction`);
* `frameBytes : Nat` (from a `FrameSizeSource`);
* `recursion : RecursionPolicy`:
  - `.forbidden` (default): this function declares no recursion measure;
  - `.bounded maxDepth`: this function declares the component's verified decreasing-variant depth
    `maxDepth : Nat` (maximum number of in-component call edges in any contiguous run inside its
    strongly connected component, i.e., up to `maxDepth + 1` frames in the component);
* `calls : List CallSite`:
  - `.direct callee callOverheadBytes` (internal call);
  - `.indirect` (always refused fail-closed with `.indirectCall`);
  - `.foreign symbol callOverheadBytes boundBytes` (refused fail-closed with `.foreignCall` when
    `boundBytes = none`; otherwise adds `callOverheadBytes + bytes` and propagates `premise`).

Per OD82 (`docs/decisions.md` bounded execution, ROADMAP Slice 5: "one function `#[variant]` or
permission per recursive component"):
1. `analyzeCallGraph g entry` runs iterative Tarjan's algorithm over the subgraph reachable from
   `entry` in **O(|V| + |E|)** time, bucket-collects each strongly connected component's members
   in canonical `g.functions` index order, builds forward and backward spanning trees inside
   each multi-node SCC, and validates the condensation certificate in **O(|V| + |E|)** time
   (`certValid`). Validation proves exact SCC equivalence (`compOf u = compOf v ↔ SameSCC u v`)
   and topological ordering (`u → v` implies `compOf v ≤ compOf u`, strictly `<` for acyclic
   singletons).
2. `evalComps` folds the condensation DAG bottom-up in **O(|V| + |E|)** time (computing each
   node and component **once** — linear even on deep diamond chains, fixing exponential blowup):
   - **Trivial (acyclic) SCC** `{u}` (no self-loop):
     `compBound = u.frameBytes + max(outgoing direct/foreign edge costs)`.
   - **Non-trivial (recursive) SCC** `C` (self-loop or `|C| ≥ 2`):
     * `0` members with `.bounded _` → refused fail-closed with `.unboundedRecursion`;
     * `≥ 2` members with `.bounded _` → refused fail-closed with `.multipleComponentVariants`;
     * **exactly 1** member with `.bounded maxDepth` →
       `compBound(C) = maxDepth * maxInEdge(C) + maxExit(C)`,
       where `maxInEdge(C) = max { frameBytes(u) + ov | u ∈ C, (direct v ov) ∈ u.calls, v ∈ C }`
       and `maxExit(C) = max_{u ∈ C} (frameBytes(u) + max outgoing non-C edge cost)`.
3. Because SCCs, canonical member lists, `maxInEdge`, `maxExit`, and variant counts depend only
   on the strongly connected components of the reachable subgraph and never on DFS entry order,
   entering a mutual recursion cycle `a ↔ b` at `a`, at `b`, or from any wrapper yields the exact
   same verdict and byte bound.

### 3. Policy comparison and registered Rule ID (`MaxStackBytesAccepted@1`)

`checkStackBudget` projects the analysis outcome into `ConcreteSpec.Project.FunctionFacts`
(`stackOnlyFacts`) and calls the specification's `ConcreteSpec.Project.checkClause` directly
(one implementation, no duplicate checker). Acceptance and refusal correspond directly to
`ConcreteSpec.Project.MaxStackBytesAccepted@1` (definitionally `ClauseAccepted` for
`Clause.maxStackBytes`, registered in `ConcreteSpec.Core.registeredRules`). Manifest decoding
for `[policy] max-stack-bytes` separately cites `ConcreteSpec.Project.Manifest.MaxStackBytesAccepted@1`
on invalid TOML values (`MANIFEST-VALUE`).

### 4. Soundness targets and explicit remaining premises

* **General multi-frame call-stack soundness (`analyzeCallGraph_sound`, `checkStackBudget_callStack_sound`)**:
  For every `CallGraph` accepted by `analyzeCallGraph g entry = .ok report`, every valid
  dynamic `CallStack` rooted at `entry` (`CallStack.Valid g`) whose maximal contiguous in-SCC
  frame runs obey the component's declared variant depth (`CallStack.RespectsRecursion g`,
  stated purely over canonical graph mutual reachability `SameSCC g`) satisfies
  `cs.totalBytes ≤ report.boundBytes` (and `≤ maxStackBytes` when accepted by `checkStackBudget`).
  When Slice 5 / LP0 introduces multi-function calls and `#[variant]` proofs, each function-level
  decreasing variant discharges `CallStack.RespectsRecursion` directly, and multi-frame machine
  semantics will supply `CallStack.Valid`.
* **Slice 0 LCB machine instantiation (`Concrete.Backend.StackBound.Slice0`)**:
  `slice0_sound_lcb_machine` proves against `LeanCompilerBackend.Verified.Machine.stepMIR` and
  `Machine.stepAssembly` on `compileFunction (LCBJob.lcbFunctionJob f) = .ok artifact` that
  `artifact.code.stackMIR.layout = planFrame f`, `artifact.code.assembly.frameBytes = cert.boundBytes ≤ maxStackBytes`,
  16-byte alignment, the 4080-byte LCB frame cap, non-wraparound `Machine.initial` entry-state
  arithmetic (`maxStackBytes ≤ entrySP < 2^64` — purely arithmetic, **not** OS stack
  provisioning), step invariants (`stackDepth ≤ cert.boundBytes`, `Machine.address` containment,
  return restoration), 1-step exact attainment (`mir_exact`, `asm_exact`), and 1-step refusal
  violation witnesses (`slice0_refusal_sound`).
  Note the strength caveat: `Machine.enter`/`leave` and `Machine.address` already guard `sp` and
  frame accesses on non-stuck `Machine.Steps`. Carrying this bound from LCB's abstract machine
  to real hardware relies explicitly on:
  1. **LCB's no-stuck obligation** (proving stuck `Machine` transitions are unreachable for
     admitted jobs — an open LCB C01 obligation);
  2. **Assembly-to-bytes and linking refinement** (`P_lcb_native` / `P_lcb_compatibility`,
     `P_assembler`, `P_linker`, `P_image_decode`, `P_loader`, `P_isa`);
  3. **Runtime wrapper and OS stack provisioning** (`P_rt`, `P_image_stack`, `P_launch`;
     R-0754, R-0505, R-0584, R-0621, R-0704).
-/

namespace Concrete.Backend.StackBound

open ConcreteSpec.Core (FnId PremiseId RuleId RegisteredRule registeredRules validateRule)
open ConcreteSpec.Project (Clause Evidence FunctionFacts PolicyRefusal Requirement
  ClauseAccepted MaxStackBytesAccepted checkClause checkClause_correct
  checkClause_maxStackBytes_correct maxStackBytesPolicyRule)

/-! ## 1. Call-Graph Model and Backend-Parametric Frame-Size Source -/

/-- Declared recursion annotation on a function. Under OD82, a non-trivial strongly connected
component (including a self-loop) must carry **exactly one** `.bounded maxDepth` declaration
across its member functions, bounding the number of in-component call edges in any contiguous
run inside that component (`maxDepth + 1` frames). -/
inductive RecursionPolicy where
  | forbidden
  | bounded (maxDepth : Nat)
  deriving DecidableEq, Repr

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

/-- Per-function stack-bound summary populated from a backend `FrameSizeSource`. -/
structure FunctionSummary where
  id : FnId
  frameBytes : Nat
  recursion : RecursionPolicy := .forbidden
  calls : List CallSite := []
  deriving DecidableEq, Repr

/-- Whole-program call graph of functions with backend-supplied frame sizes. -/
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

/-- Provenance of per-function frame sizes and ABI call-edge overheads. -/
inductive FrameSourceKind where
  /-- Verified LCB pre-emission frame planner (`LeanCompilerBackend.Verified.planFrame`). -/
  | lcbPlanFrame
  /-- Decoded final linked binary (ELF / Mach-O), per Amendment 2026-12-06 item 3 & R-0754. -/
  | finalLinkedBinary (backend : String)
  deriving DecidableEq, Repr

/-- Backend-parametric per-function frame-size and call-edge overhead provider over a backend
function payload `Fn`. Returning `none` fails closed (`.missingFrameSize`). -/
structure FrameSizeSource (Fn : Type) where
  kind : FrameSourceKind
  frameBytes : Fn → Option Nat
  callOverhead : Fn → FnId → Nat
  sourcePremises : List PremiseId := []

/-- Fail-closed placeholder source for a backend whose final-binary frame decoder is not yet
connected (e.g., LLVM prior to R-0754). Never substitutes BIR slot counts (R-0581). -/
def unavailableFrameSource {Fn : Type} (backend : String) : FrameSizeSource Fn where
  kind := .finalLinkedBinary backend
  frameBytes := fun _ => none
  callOverhead := fun _ _ => 0
  sourcePremises := []

/-- Backend-independent outgoing call site before attaching ABI call overheads. -/
inductive RawCallSite where
  | direct (callee : FnId)
  | indirect
  | foreign (symbol : String) (boundBytes : Option (Nat × PremiseId))
  deriving DecidableEq, Repr

/-- Backend-independent function node carrying a backend payload `Fn`. -/
structure FunctionSkeleton (Fn : Type) where
  id : FnId
  payload : Fn
  recursion : RecursionPolicy := .forbidden
  calls : List RawCallSite := []

/-- Backend-independent call-graph skeleton instantiated with any `FrameSizeSource Fn`. -/
structure CallGraphSkeleton (Fn : Type) where
  functions : List (FunctionSkeleton Fn)

/-- Why no finite compile-time stack bound could be established (fail closed). -/
inductive StackBoundError where
  | duplicateFunction (fn : FnId)
  | unresolvedCallee (caller : Option FnId) (callee : FnId)
  | indirectCall (caller : FnId)
  | foreignCall (caller : FnId) (symbol : String)
  | missingFrameSize (fn : FnId)
  | unboundedRecursion (component : List FnId)
  | multipleComponentVariants (fns : List FnId)
  | invalidCondensation (entry : FnId)
  deriving DecidableEq, Repr

/-- Successful static stack-bound computation over a call graph. -/
structure StackBoundReport where
  entry : FnId
  boundBytes : Nat
  premises : List PremiseId
  deriving DecidableEq, Repr

/-- Append premises while preserving deduplication. -/
def appendUniquePremises (acc : List PremiseId) : List PremiseId → List PremiseId
  | [] => acc
  | p :: ps =>
    if acc.contains p then appendUniquePremises acc ps
    else appendUniquePremises (acc ++ [p]) ps

/-- Materialize a `CallGraph` from a backend-independent skeleton and a `FrameSizeSource`,
failing closed if any function's frame size is unavailable. -/
def instantiateCallGraph {Fn : Type} (source : FrameSizeSource Fn)
    (skeleton : CallGraphSkeleton Fn) : Except StackBoundError CallGraph := do
  let mut summaries : List FunctionSummary := []
  for node in skeleton.functions do
    let some fb := source.frameBytes node.payload
      | throw (.missingFrameSize node.id)
    let calls := node.calls.map fun
      | .direct callee => .direct callee (source.callOverhead node.payload callee)
      | .indirect => .indirect
      | .foreign sym bound => .foreign sym (source.callOverhead node.payload node.id) bound
    summaries := summaries ++ [{ id := node.id, frameBytes := fb, recursion := node.recursion, calls }]
  return { functions := summaries }

/-! ## 2. O(|V| + |E|) SCC Condensation, Certificate Validation, and Topological DP -/

/-- Find the index of `id` in `fns`, short-circuiting on the local function name first. -/
def findFnIdx (fns : Array FunctionSummary) (id : FnId) : Option Nat :=
  let rec go (i : Nat) (fuel : Nat) : Option Nat :=
    match fuel with
    | 0 => none
    | fuel' + 1 =>
      match fns[i]? with
      | none => none
      | some fn =>
        if fn.id.name == id.name && fn.id == id then some i
        else go (i + 1) fuel'
  go 0 fns.size

/-- Check whether `fn` contains a direct call to `callee`. -/
def hasDirectCallTo (fn : FunctionSummary) (callee : FnId) : Bool :=
  fn.calls.any fun
    | .direct target _ => target.name == callee.name && target == callee
    | _ => false

/-- Check outgoing call sites of reachable node `idx` and resolve direct callees to indices. -/
private def resolveNodeCalls (fns : Array FunctionSummary) (idx : Nat) :
    Except StackBoundError (List Nat) :=
  match fns[idx]? with
  | none => .error (.invalidCondensation ⟨⟨⟨⟨""⟩, ⟨⟨""⟩⟩⟩, [⟨""⟩], by decide⟩, ⟨""⟩⟩)
  | some fn =>
    let rec go : List CallSite → List Nat → Except StackBoundError (List Nat)
      | [], acc => .ok acc.reverse
      | .indirect :: _, _ => .error (.indirectCall fn.id)
      | .foreign sym _ none :: _, _ => .error (.foreignCall fn.id sym)
      | .foreign _ _ (some _) :: rest, acc => go rest acc
      | .direct callee _ :: rest, acc =>
        match findFnIdx fns callee with
        | none => .error (.unresolvedCallee (some fn.id) callee)
        | some j => go rest (j :: acc)
    go fn.calls []

/-- Build resolved adjacency lists for nodes reachable from `entryIdx`, failing closed on
unresolved callees, indirect calls, or unmodelled foreign calls. -/
private def resolveReachable (fns : Array FunctionSummary) (entryIdx : Nat) :
    Except StackBoundError (Array (List Nat) × Nat) :=
  let n := fns.size
  let rec loop (fuel : Nat) (work : List Nat) (visited : Array Bool)
      (adj : Array (List Nat)) (edgeCount : Nat) :
      Except StackBoundError (Array (List Nat) × Nat) :=
    match fuel, work with
    | _, [] => .ok (adj, edgeCount)
    | 0, _ => .ok (adj, edgeCount)
    | fuel' + 1, u :: rest =>
      if visited.getD u false then
        loop fuel' rest visited adj edgeCount
      else
        match resolveNodeCalls fns u with
        | .error e => .error e
        | .ok nbrs =>
          let visited' := visited.set! u true
          let adj' := adj.set! u nbrs
          loop fuel' (nbrs ++ rest) visited' adj' (edgeCount + nbrs.length)
  let fuel := fns.foldl (fun acc fn => acc + fn.calls.length + 1) 1
  loop fuel [entryIdx] (Array.replicate n false) (Array.replicate n []) 0

/-- State of iterative Tarjan's strongly connected components algorithm. -/
private structure TarjanState where
  nextDisc : Nat
  disc : Array (Option Nat)
  low : Array Nat
  onStack : Array Bool
  sccStack : List Nat
  dfsStack : List (Nat × List Nat)
  comps : Array (List Nat)

/-- Pop one SCC rooted at `root` from Tarjan's stack. -/
private def popSCC (root : Nat) :
    Nat → List Nat → Array Bool → List Nat → List Nat × Array Bool × List Nat
  | 0, sccSt, onSt, acc => (sccSt, onSt, acc)
  | _, [], onSt, acc => ([], onSt, acc)
  | fuel + 1, x :: xs, onSt, acc =>
    let onSt' := onSt.set! x false
    let acc' := x :: acc
    if x == root then (xs, onSt', acc')
    else popSCC root fuel xs onSt' acc'

/-- Iterative Tarjan SCC computation in O(|V| + |E|) steps, emitting components in reverse
topological order (sinks first, `entry`'s component last). -/
private def tarjanLoop (adj : Array (List Nat)) : Nat → TarjanState → TarjanState
  | 0, st => st
  | fuel + 1, st =>
    match st.dfsStack with
    | [] => st
    | (u, v :: rest) :: frames =>
      match st.disc.getD v none with
      | none =>
        let d := st.nextDisc
        let st' : TarjanState :=
          { nextDisc := d + 1
            disc := st.disc.set! v (some d)
            low := st.low.set! v d
            onStack := st.onStack.set! v true
            sccStack := v :: st.sccStack
            dfsStack := (v, adj.getD v []) :: (u, rest) :: frames
            comps := st.comps }
        tarjanLoop adj fuel st'
      | some dv =>
        if st.onStack.getD v false then
          let lu := min (st.low.getD u 0) dv
          let st' := { st with low := st.low.set! u lu, dfsStack := (u, rest) :: frames }
          tarjanLoop adj fuel st'
        else
          tarjanLoop adj fuel { st with dfsStack := (u, rest) :: frames }
    | (u, []) :: frames =>
      let lu := st.low.getD u 0
      let low' := match frames with
        | (p, _) :: _ => st.low.set! p (min (st.low.getD p 0) lu)
        | [] => st.low
      let du := (st.disc.getD u none).getD 0
      if lu == du then
        let (sccSt', onSt', comp) := popSCC u (st.sccStack.length + 1) st.sccStack st.onStack []
        let st' :=
          { st with
            low := low'
            onStack := onSt'
            sccStack := sccSt'
            dfsStack := frames
            comps := st.comps.push comp }
        tarjanLoop adj fuel st'
      else
        tarjanLoop adj fuel { st with low := low', dfsStack := frames }

/-- Bucket-collect component member lists in canonical ascending `g.functions` index order (O(N)). -/
private def canonicalizeComps (n m : Nat) (compOf : Array (Option Nat)) : Array (List Nat) :=
  let rec go (i : Nat) (acc : Array (List Nat)) : Array (List Nat) :=
    match i with
    | 0 => acc
    | i' + 1 =>
      let acc' := match compOf.getD i' none with
        | some c => acc.set! c (i' :: acc.getD c [])
        | none => acc
      go i' acc'
  go n (Array.replicate m [])

/-- Assign `compOf[u] = some c` for each `u ∈ comps[c]`. -/
private def assignCompOf (n : Nat) (comps : Array (List Nat)) : Array (Option Nat) :=
  let rec markComp (c : Nat) : List Nat → Array (Option Nat) → Array (Option Nat)
    | [], arr => arr
    | u :: us, arr => markComp c us (arr.set! u (some c))
  let rec go (c : Nat) (fuel : Nat) (arr : Array (Option Nat)) : Array (Option Nat) :=
    match fuel with
    | 0 => arr
    | fuel' + 1 =>
      match comps[c]? with
      | none => arr
      | some us => go (c + 1) fuel' (markComp c us arr)
  go 0 comps.size (Array.replicate n none)

/-- Fueled BFS inside one SCC `c` from root `r` along adjacency `edgeAdj`, recording shortest
depths and parent pointers. -/
private def bfsInComp (edgeAdj : Array (List Nat)) (compOf : Array (Option Nat)) (c : Nat)
    (r : Nat) (depth : Array Nat) (parent : Array (Option Nat)) :
    Array Nat × Array (Option Nat) :=
  let n := edgeAdj.size
  let rec expandNbrs (u du : Nat) :
      List Nat → List Nat → Array Bool → Array Nat → Array (Option Nat) →
      List Nat × Array Bool × Array Nat × Array (Option Nat)
    | [], nextQ, vis, dep, par => (nextQ, vis, dep, par)
    | v :: vs, nextQ, vis, dep, par =>
      if compOf.getD v none == some c && !(vis.getD v false) then
        expandNbrs u du vs (v :: nextQ) (vis.set! v true) (dep.set! v (du + 1)) (par.set! v (some u))
      else
        expandNbrs u du vs nextQ vis dep par
  let rec loop (fuel : Nat) (curr nextQ : List Nat) (vis : Array Bool)
      (dep : Array Nat) (par : Array (Option Nat)) : Array Nat × Array (Option Nat) :=
    match fuel with
    | 0 => (dep, par)
    | fuel' + 1 =>
      match curr with
      | [] =>
        if nextQ.isEmpty then (dep, par)
        else loop fuel' nextQ.reverse [] vis dep par
      | u :: us =>
        let du := dep.getD u 0
        let (nextQ', vis', dep', par') := expandNbrs u du (edgeAdj.getD u []) nextQ vis dep par
        loop fuel' us nextQ' vis' dep' par'
  let vis0 := (Array.replicate n false).set! r true
  loop (2 * n + 2) [r] [] vis0 (depth.set! r 0) (parent.set! r none)

/-- Build reverse in-component adjacency lists for multi-node SCCs in one O(|V| + |E|) pass. -/
private def buildRevInCompAdj (adj : Array (List Nat)) (compOf : Array (Option Nat)) :
    Array (List Nat) :=
  let n := adj.size
  let rec addEdges (u cu : Nat) : List Nat → Array (List Nat) → Array (List Nat)
    | [], rev => rev
    | v :: vs, rev =>
      if compOf.getD v none == some cu then
        addEdges u cu vs (rev.set! v (u :: rev.getD v []))
      else
        addEdges u cu vs rev
  let rec go (u : Nat) (fuel : Nat) (rev : Array (List Nat)) : Array (List Nat) :=
    match fuel with
    | 0 => rev
    | fuel' + 1 =>
      match compOf.getD u none with
      | some cu => go (u + 1) fuel' (addEdges u cu (adj.getD u []) rev)
      | none => go (u + 1) fuel' rev
  go 0 n (Array.replicate n [])

/-- Independently checkable SCC condensation certificate for `CallGraph`. -/
structure CondensationCert where
  entryIdx : Nat
  entryComp : Nat
  comps : Array (List Nat)
  compOf : Array (Option Nat)
  isCyclic : Array Bool
  fwdDepth : Array Nat
  fwdParent : Array (Option Nat)
  bwdDepth : Array Nat
  bwdParent : Array (Option Nat)
  deriving DecidableEq, Repr

/-- Build `isCyclic` and spanning-tree arrays for components `0 .. m - 1`. -/
private def buildCompMeta (adj revAdj : Array (List Nat)) (compOf : Array (Option Nat))
    (comps : Array (List Nat)) :
    Nat → Nat → Array Bool → Array Nat → Array (Option Nat) → Array Nat → Array (Option Nat) →
    Array Bool × Array Nat × Array (Option Nat) × Array Nat × Array (Option Nat)
  | _, 0, isCyc, fd, fp, bd, bp => (isCyc, fd, fp, bd, bp)
  | c, fuel + 1, isCyc, fd, fp, bd, bp =>
    let members := comps.getD c []
    let cyclic := members.any fun u =>
      (adj.getD u []).any fun v => compOf.getD v none == some c
    let isCyc' := isCyc.set! c cyclic
    match members with
    | r :: _ :: _ =>
      let (fd', fp') := bfsInComp adj compOf c r fd fp
      let (bd', bp') := bfsInComp revAdj compOf c r bd bp
      buildCompMeta adj revAdj compOf comps (c + 1) fuel isCyc' fd' fp' bd' bp'
    | _ =>
      buildCompMeta adj revAdj compOf comps (c + 1) fuel isCyc' fd fp bd bp

/-- Build the SCC condensation certificate from `entryIdx` in O(|V| + |E|) time. -/
private def buildCondensation (fns : Array FunctionSummary) (entryIdx : Nat) :
    Except StackBoundError CondensationCert :=
  let n := fns.size
  match resolveReachable fns entryIdx with
  | .error e => .error e
  | .ok (adj, edgeCount) =>
    let init : TarjanState :=
      { nextDisc := 1
        disc := (Array.replicate n none).set! entryIdx (some 0)
        low := Array.replicate n 0
        onStack := (Array.replicate n false).set! entryIdx true
        sccStack := [entryIdx]
        dfsStack := [(entryIdx, adj.getD entryIdx [])]
        comps := #[] }
    let finished := tarjanLoop adj (2 * n + edgeCount + 4) init
    let m := finished.comps.size
    let compOf := assignCompOf n finished.comps
    let comps := canonicalizeComps n m compOf
    match compOf.getD entryIdx none with
    | none =>
      .error (.invalidCondensation
        (fns.getD entryIdx ⟨⟨⟨⟨⟨""⟩, ⟨⟨""⟩⟩⟩, [⟨""⟩], by decide⟩, ⟨""⟩⟩, 0, .forbidden, []⟩).id)
    | some entryComp =>
      let revAdj := buildRevInCompAdj adj compOf
      let (isCyclic, fwdDepth, fwdParent, bwdDepth, bwdParent) :=
        buildCompMeta adj revAdj compOf comps 0 m
          (Array.replicate m false) (Array.replicate n 0) (Array.replicate n none)
          (Array.replicate n 0) (Array.replicate n none)
      .ok { entryIdx, entryComp, comps, compOf, isCyclic, fwdDepth, fwdParent, bwdDepth, bwdParent }

/-- Check that every outgoing edge of `fns[u]` is valid and respects the condensation order. -/
def checkNodeEdges (fns : Array FunctionSummary) (cert : CondensationCert) (c : Nat)
    (cyclic : Bool) (u : Nat) : Bool :=
  match fns[u]? with
  | none => false
  | some fn =>
    fn.calls.all fun site =>
      match site with
      | .indirect => false
      | .foreign _ _ none => false
      | .foreign _ _ (some _) => true
      | .direct callee _ =>
        match findFnIdx fns callee with
        | none => false
        | some v =>
          match cert.compOf[v]? with
          | some (some cv) => if cyclic then cv ≤ c else cv < c
          | _ => false

/-- Check forward and backward spanning-tree witnesses for member `u` of component `c`
with canonical root `r` in O(1) time. -/
def checkNodeSpanning (fns : Array FunctionSummary) (cert : CondensationCert)
    (c r u : Nat) : Bool :=
  if u == r then true
  else
    match fns[u]? with
    | none => false
    | some fnU =>
      let fwdOk := match cert.fwdParent[u]? with
        | some (some p) =>
          (cert.compOf[p]? == some (some c)) &&
          (match fns[p]? with
           | some fnP => hasDirectCallTo fnP fnU.id
           | none => false) &&
          cert.fwdDepth.getD p 0 < cert.fwdDepth.getD u 0
        | _ => false
      let bwdOk := match cert.bwdParent[u]? with
        | some (some q) =>
          (cert.compOf[q]? == some (some c)) &&
          (match fns[q]? with
           | some fnQ => hasDirectCallTo fnU fnQ.id
           | none => false) &&
          cert.bwdDepth.getD q 0 < cert.bwdDepth.getD u 0
        | _ => false
      fwdOk && bwdOk

/-- O(|V| + |E|) validator of a `CondensationCert` against `fns` and `entry`.
Acceptance guarantees:
1. `entryIdx` is `entry` and belongs to `entryComp`;
2. every component is nonempty and every member's `compOf` matches its component;
3. every outgoing edge from every reachable node is resolved, non-indirect, modelled if foreign,
   and respects the topological condensation order (strictly decreasing on acyclic components);
4. every multi-node component has verified forward and backward spanning trees from its root,
   certifying exact mutual reachability (`SameSCC`). -/
def certValid (fns : Array FunctionSummary) (entry : FnId) (cert : CondensationCert) : Bool :=
  let n := fns.size
  let m := cert.comps.size
  cert.compOf.size == n &&
  cert.isCyclic.size == m &&
  cert.fwdDepth.size == n &&
  cert.fwdParent.size == n &&
  cert.bwdDepth.size == n &&
  cert.bwdParent.size == n &&
  cert.entryIdx < n &&
  cert.entryComp < m &&
  (match fns[cert.entryIdx]? with | some fn => fn.id == entry | none => false) &&
  (cert.compOf[cert.entryIdx]? == some (some cert.entryComp)) &&
  (List.range m).all (fun c =>
    match cert.comps[c]? with
    | some (r :: rest) =>
      let members := r :: rest
      let cyclic := cert.isCyclic.getD c false
      members.all fun u =>
        u < n &&
        (cert.compOf[u]? == some (some c)) &&
        checkNodeEdges fns cert c cyclic u &&
        checkNodeSpanning fns cert c r u
    | _ => false) &&
  (List.range n).all (fun u =>
    match cert.compOf[u]? with
    | some (some c) => c < m && (cert.comps.getD c []).contains u
    | _ => true)

/-- Fold one node's outgoing calls against already-computed downstream component bounds/premises,
accumulating `(maxExitAfterFrame, maxInEdgeCost, premises)`. -/
def scanNodeCalls (fns : Array FunctionSummary) (compOf : Array (Option Nat))
    (bounds : Array Nat) (prems : Array (List PremiseId)) (c frameBytes : Nat) :
    List CallSite → Nat → Nat → List PremiseId → Nat × Nat × List PremiseId
  | [], maxExit, maxIn, accP => (maxExit, maxIn, accP)
  | site :: rest, maxExit, maxIn, accP =>
    match site with
    | .indirect => scanNodeCalls fns compOf bounds prems c frameBytes rest maxExit maxIn accP
    | .foreign _ _ none =>
      scanNodeCalls fns compOf bounds prems c frameBytes rest maxExit maxIn accP
    | .foreign _ overhead (some (fb, prem)) =>
      scanNodeCalls fns compOf bounds prems c frameBytes rest
        (max maxExit (overhead + fb)) maxIn (appendUniquePremises accP [prem])
    | .direct callee overhead =>
      match findFnIdx fns callee with
      | none => scanNodeCalls fns compOf bounds prems c frameBytes rest maxExit maxIn accP
      | some v =>
        match compOf[v]? with
        | some (some cv) =>
          if cv == c then
            scanNodeCalls fns compOf bounds prems c frameBytes rest
              maxExit (max maxIn (frameBytes + overhead)) accP
          else
            scanNodeCalls fns compOf bounds prems c frameBytes rest
              (max maxExit (overhead + bounds.getD cv 0)) maxIn
              (appendUniquePremises accP (prems.getD cv []))
        | _ => scanNodeCalls fns compOf bounds prems c frameBytes rest maxExit maxIn accP

/-- Aggregate `(maxExit, maxInEdge, premises)` across all member nodes of component `c`. -/
def scanCompMembers (fns : Array FunctionSummary) (compOf : Array (Option Nat))
    (bounds : Array Nat) (prems : Array (List PremiseId)) (c : Nat) :
    List Nat → Nat → Nat → List PremiseId → Nat × Nat × List PremiseId
  | [], maxExit, maxIn, accP => (maxExit, maxIn, accP)
  | u :: us, maxExit, maxIn, accP =>
    match fns[u]? with
    | none => scanCompMembers fns compOf bounds prems c us maxExit maxIn accP
    | some fn =>
      let (uExitAfter, uIn, uP) :=
        scanNodeCalls fns compOf bounds prems c fn.frameBytes fn.calls 0 0 accP
      scanCompMembers fns compOf bounds prems c us
        (max maxExit (fn.frameBytes + uExitAfter)) (max maxIn uIn) uP

/-- Collect all `(fnId, maxDepth)` declarations of `.bounded` policies inside a component. -/
def collectComponentVariants (fns : Array FunctionSummary) : List Nat → List (FnId × Nat)
  | [] => []
  | u :: us =>
    match fns[u]? with
    | some fn =>
      match fn.recursion with
      | .bounded d => (fn.id, d) :: collectComponentVariants fns us
      | .forbidden => collectComponentVariants fns us
    | none => collectComponentVariants fns us

/-- Collect the canonical `FnId` list for a component's member indices. -/
def componentFnIds (fns : Array FunctionSummary) : List Nat → List FnId
  | [] => []
  | u :: us =>
    match fns[u]? with
    | some fn => fn.id :: componentFnIds fns us
    | none => componentFnIds fns us

/-- Evaluate one component `c` given already-computed bounds and premises for `< c`. -/
def evalOneComp (fns : Array FunctionSummary) (cert : CondensationCert)
    (bounds : Array Nat) (prems : Array (List PremiseId)) (c : Nat) :
    Except StackBoundError (Nat × List PremiseId) :=
  let members := cert.comps.getD c []
  let (maxExit, maxInEdge, compPrems) :=
    scanCompMembers fns cert.compOf bounds prems c members 0 0 []
  if cert.isCyclic.getD c false then
    match collectComponentVariants fns members with
    | [] => .error (.unboundedRecursion (componentFnIds fns members))
    | [(_, maxDepth)] => .ok (maxDepth * maxInEdge + maxExit, compPrems)
    | variants => .error (.multipleComponentVariants (variants.map Prod.fst))
  else
    .ok (maxExit, compPrems)

/-- Bottom-up topological DP over components `0 .. m - 1` (each node computed once: O(|V| + |E|)). -/
def evalComps (fns : Array FunctionSummary) (cert : CondensationCert) :
    Nat → Nat → Array Nat → Array (List PremiseId) →
    Except StackBoundError (Array Nat × Array (List PremiseId))
  | _, 0, bounds, prems => .ok (bounds, prems)
  | c, fuel + 1, bounds, prems =>
    match evalOneComp fns cert bounds prems c with
    | .error e => .error e
    | .ok (cb, cp) => evalComps fns cert (c + 1) fuel (bounds.push cb) (prems.push cp)

/-- Compute the worst-case compile-time stack bound for `entry` over `g` in O(|V| + |E|) time.
Rejects duplicate functions, unresolved callees, indirect calls, unmodelled foreign calls,
and any recursive SCC without exactly one declared `.bounded` measure (OD82). -/
def analyzeCallGraph (g : CallGraph) (entry : FnId) : Except StackBoundError StackBoundReport :=
  match g.duplicateId? with
  | some dup => .error (.duplicateFunction dup)
  | none =>
    let fns := g.functions.toArray
    match findFnIdx fns entry with
    | none => .error (.unresolvedCallee none entry)
    | some entryIdx =>
      match buildCondensation fns entryIdx with
      | .error e => .error e
      | .ok cert =>
        if certValid fns entry cert then
          match evalComps fns cert 0 cert.comps.size #[] #[] with
          | .error e => .error e
          | .ok (bounds, prems) =>
            .ok ⟨entry, bounds.getD cert.entryComp 0, prems.getD cert.entryComp []⟩
        else
          .error (.invalidCondensation entry)

/-- Backend-parametric static stack-bound analysis over a `CallGraphSkeleton` and a
`FrameSizeSource`, attaching `source.sourcePremises` to any established report. -/
def analyzeWithSource {Fn : Type} (source : FrameSizeSource Fn)
    (skeleton : CallGraphSkeleton Fn) (entry : FnId) :
    Except StackBoundError StackBoundReport :=
  match instantiateCallGraph source skeleton with
  | .error e => .error e
  | .ok g =>
    match analyzeCallGraph g entry with
    | .error e => .error e
    | .ok report =>
      .ok { report with premises := appendUniquePremises report.premises source.sourcePremises }

/-! ## 3. Canonical SCC Semantics and General Multi-Frame Soundness Proof -/

/-- One direct internal call edge `u → v` declared in `g`. -/
def DirectEdge (g : CallGraph) (u v : FnId) : Prop :=
  ∃ fn overhead, g.lookup u = some fn ∧ CallSite.direct v overhead ∈ fn.calls

/-- Directed reachability `u →* v` in `g` along direct internal calls. -/
inductive Reachable (g : CallGraph) : FnId → FnId → Prop where
  | refl (u : FnId) : Reachable g u u
  | step {u v w : FnId} : DirectEdge g u v → Reachable g v w → Reachable g u w

theorem Reachable.trans {g : CallGraph} {u v w : FnId}
    (h1 : Reachable g u v) (h2 : Reachable g v w) : Reachable g u w := by
  induction h1 with
  | refl _ => exact h2
  | step e _ ih => exact .step e (ih h2)

/-- Canonical strongly connected component equivalence on `g`, independent of traversal order. -/
def SameSCC (g : CallGraph) (u v : FnId) : Prop :=
  Reachable g u v ∧ Reachable g v u

theorem SameSCC.refl (g : CallGraph) (u : FnId) : SameSCC g u u :=
  ⟨.refl u, .refl u⟩

theorem SameSCC.symm {g : CallGraph} {u v : FnId} (h : SameSCC g u v) : SameSCC g v u :=
  ⟨h.2, h.1⟩

theorem SameSCC.trans {g : CallGraph} {u v w : FnId}
    (h1 : SameSCC g u v) (h2 : SameSCC g v w) : SameSCC g u w :=
  ⟨h1.1.trans h2.1, h2.2.trans h1.2⟩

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

/-- Total live stack bytes in use by a dynamic call stack. -/
def CallStack.totalBytes : CallStack → Nat
  | .leaf _ live => live
  | .foreignTop _ live _ overhead foreign _ => live + overhead + foreign
  | .frame _ live overhead rest => live + overhead + rest.totalBytes

/-- Every frame in `cs` exists in `g`, uses at most its allocated `frameBytes`, and follows a
call site declared in `g`. -/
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

/-- `InSCCPrefix g comp cs k` holds when `cs` starts with `k` consecutive direct call edges
(i.e. `k + 1` frames) whose functions all belong to the same canonical SCC as `comp`. -/
inductive InSCCPrefix (g : CallGraph) (comp : FnId) : CallStack → Nat → Prop where
  | single (cs : CallStack) : SameSCC g comp cs.root → InSCCPrefix g comp cs 0
  | step {fn : FnId} {live ov : Nat} {rest : CallStack} {k : Nat} :
      SameSCC g comp fn →
      InSCCPrefix g comp rest k →
      InSCCPrefix g comp (.frame fn live ov rest) (k + 1)

theorem InSCCPrefix.congr {g : CallGraph} {a b : FnId} {cs : CallStack} {k : Nat}
    (hSame : SameSCC g a b) (h : InSCCPrefix g b cs k) : InSCCPrefix g a cs k := by
  induction h with
  | single cs hRoot => exact .single cs (hSame.trans hRoot)
  | step hFn _ ih => exact .step (hSame.trans hFn) ih

/-- OD82 per-component recursion bound on a dynamic call stack, stated purely over canonical SCCs
(`SameSCC g`), independent of DFS or entry order: at every frame suffix `sub` of `cs`, every
contiguous in-SCC run of `k` edges (`k + 1` frames) inside `sub.root`'s SCC satisfies `k = 0`
(no in-component edge) or `k ≤ maxDepth` for a function in that SCC declaring `.bounded maxDepth`.
This is the exact property discharged by a function-level decreasing `#[variant]` measure in
Slice 5. -/
def CallStack.RespectsRecursion (g : CallGraph) : CallStack → Prop
  | .leaf _ _ => True
  | .foreignTop _ _ _ _ _ _ => True
  | cs@(.frame fn _ _ rest) =>
    (∀ k, InSCCPrefix g fn cs k →
      k = 0 ∨ ∃ v summary maxDepth, SameSCC g fn v ∧ g.lookup v = some summary ∧
        summary.recursion = .bounded maxDepth ∧ k ≤ maxDepth) ∧
    rest.RespectsRecursion g

/-! ### Helper lemmas for `duplicateId?`, `findFnIdx`, `certValid`, and `evalComps` -/

private theorem dup_go_none_not_mem {seen : List FnId} {fns : List FunctionSummary}
    (h : CallGraph.duplicateId?.go seen fns = none) :
    ∀ fn ∈ fns, fn.id ∉ seen := by
  induction fns generalizing seen with
  | nil => intro _ hMem; cases hMem
  | cons x xs ih =>
    unfold CallGraph.duplicateId?.go at h
    by_cases hc : x.id ∈ seen
    · simp [hc] at h
    · simp [hc] at h
      intro fn hMem
      rcases List.mem_cons.mp hMem with rfl | hIn
      · exact hc
      · have hRest := ih h fn hIn
        exact fun hInSeen => hRest (List.mem_cons_of_mem x.id hInSeen)

private theorem dup_go_none_nodup {seen : List FnId} {fns : List FunctionSummary}
    (h : CallGraph.duplicateId?.go seen fns = none) :
    (fns.map FunctionSummary.id).Nodup := by
  induction fns generalizing seen with
  | nil => exact List.nodup_nil
  | cons x xs ih =>
    unfold CallGraph.duplicateId?.go at h
    by_cases hc : x.id ∈ seen
    · simp [hc] at h
    · simp [hc] at h
      refine List.nodup_cons.mpr ⟨?_, ih h⟩
      intro hMem
      obtain ⟨fn, hFnMem, hIdEq⟩ := List.mem_map.mp hMem
      have hNotIn := dup_go_none_not_mem h fn hFnMem
      exact hNotIn (by rw [hIdEq]; exact List.Mem.head seen)

private theorem duplicateId?_none_nodup {g : CallGraph} (h : g.duplicateId? = none) :
    (g.functions.map FunctionSummary.id).Nodup :=
  dup_go_none_nodup h

private theorem array_getElem?_toArray {α : Type _} (l : List α) (i : Nat) :
    l.toArray[i]? = l[i]? := by
  simp

private theorem lookup_of_getElem? {g : CallGraph} (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    {i : Nat} {fn : FunctionSummary} (hGet : g.functions.toArray[i]? = some fn) :
    g.lookup fn.id = some fn := by
  rcases g with ⟨fns⟩
  dsimp only [CallGraph.lookup] at hNodup hGet ⊢
  rw [array_getElem?_toArray] at hGet
  induction fns generalizing i with
  | nil => cases hGet
  | cons x xs ih =>
    simp only [List.map_cons, List.nodup_cons] at hNodup
    cases i with
    | zero =>
      simp only [List.getElem?_cons_zero, Option.some.injEq] at hGet
      subst hGet
      simp [List.find?]
    | succ i' =>
      simp only [List.getElem?_cons_succ] at hGet
      have hNe : x.id ≠ fn.id := by
        intro hEq
        exact hNodup.1 (List.mem_map.mpr ⟨fn, List.mem_of_getElem? hGet, hEq.symm⟩)
      have hBeq : (x.id == fn.id) = false := beq_eq_false_iff_ne.mpr hNe
      simp only [List.find?, hBeq]
      exact ih hNodup.2 hGet

private theorem idx_eq_of_id_eq {g : CallGraph} (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    {i j : Nat} {fi fj : FunctionSummary}
    (hi : g.functions.toArray[i]? = some fi) (hj : g.functions.toArray[j]? = some fj)
    (hEq : fi.id = fj.id) : i = j := by
  rw [array_getElem?_toArray] at hi hj
  have hiLt : i < (g.functions.map FunctionSummary.id).length := by
    rw [List.length_map]; exact (List.getElem?_eq_some_iff.mp hi).1
  have hjLt : j < (g.functions.map FunctionSummary.id).length := by
    rw [List.length_map]; exact (List.getElem?_eq_some_iff.mp hj).1
  have hMapEq : (g.functions.map FunctionSummary.id)[i]? = (g.functions.map FunctionSummary.id)[j]? := by
    rw [List.getElem?_map, List.getElem?_map, hi, hj, Option.map_some, Option.map_some, hEq]
  exact hNodup.eq_of_getElem?_eq hiLt hMapEq

private theorem findFnIdx_go_some {fns : Array FunctionSummary} {id : FnId} {i fuel v : Nat}
    (h : findFnIdx.go fns id i fuel = some v) :
    ∃ fn, fns[v]? = some fn ∧ fn.id = id := by
  induction fuel generalizing i with
  | zero => simp [findFnIdx.go] at h
  | succ fuel' ih =>
    unfold findFnIdx.go at h
    cases hGet : fns[i]? with
    | none => simp [hGet] at h
    | some fn =>
      simp only [hGet] at h
      split at h
      · rename_i hCond
        cases Option.some.inj h
        simp only [Bool.and_eq_true, beq_iff_eq] at hCond
        exact ⟨fn, hGet, hCond.2⟩
      · exact ih h

private theorem findFnIdx_some {fns : Array FunctionSummary} {id : FnId} {v : Nat}
    (h : findFnIdx fns id = some v) :
    ∃ fn, fns[v]? = some fn ∧ fn.id = id :=
  findFnIdx_go_some h

private theorem hasDirectCallTo_true {fn : FunctionSummary} {callee : FnId}
    (h : hasDirectCallTo fn callee = true) :
    ∃ overhead, CallSite.direct callee overhead ∈ fn.calls := by
  unfold hasDirectCallTo at h
  obtain ⟨site, hMem, hMatch⟩ := List.any_eq_true.mp h
  cases site with
  | direct target overhead =>
    simp only [Bool.and_eq_true, beq_iff_eq] at hMatch
    exact ⟨overhead, hMatch.2 ▸ hMem⟩
  | indirect => cases hMatch
  | foreign _ _ _ => cases hMatch

private theorem array_getD_eq_of_getElem? {α : Type _} {a : Array α} {i : Nat} {x d : α}
    (h : a[i]? = some x) : a.getD i d = x := by
  have ⟨hlt, heq⟩ := Array.getElem?_eq_some_iff.mp h
  simp [Array.getD, hlt, heq]

/-- Unpacked structural invariants established by `certValid fns entry cert = true`. -/
private structure CertFacts (fns : Array FunctionSummary) (entry : FnId)
    (cert : CondensationCert) : Prop where
  compOf_size : cert.compOf.size = fns.size
  isCyclic_size : cert.isCyclic.size = cert.comps.size
  entryIdx_lt : cert.entryIdx < fns.size
  entryComp_lt : cert.entryComp < cert.comps.size
  entry_id : ∃ fn, fns[cert.entryIdx]? = some fn ∧ fn.id = entry
  entry_comp : cert.compOf[cert.entryIdx]? = some (some cert.entryComp)
  comp_valid : ∀ c < cert.comps.size,
    ∃ r rest, cert.comps[c]? = some (r :: rest) ∧
      ∀ u ∈ r :: rest,
        u < fns.size ∧
        cert.compOf[u]? = some (some c) ∧
        checkNodeEdges fns cert c (cert.isCyclic.getD c false) u = true ∧
        checkNodeSpanning fns cert c r u = true
  compOf_mem : ∀ u < fns.size, ∀ c,
    cert.compOf[u]? = some (some c) → c < cert.comps.size ∧ u ∈ cert.comps.getD c []

private theorem certValid_facts {fns : Array FunctionSummary} {entry : FnId}
    {cert : CondensationCert} (h : certValid fns entry cert = true) :
    CertFacts fns entry cert := by
  unfold certValid at h
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at h
  obtain ⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨hCompOfSz, hCycSz⟩, _⟩, _⟩, _⟩, _⟩, hEntLt⟩, hEntCompLt⟩, hEntId⟩, hEntComp⟩, hAllComps⟩, hAllNodes⟩ := h
  refine ⟨hCompOfSz, hCycSz, hEntLt, hEntCompLt, ?_, hEntComp, ?_, ?_⟩
  · cases hGet : fns[cert.entryIdx]? with
    | none => simp [hGet] at hEntId
    | some fn =>
      simp only [hGet, beq_iff_eq] at hEntId
      exact ⟨fn, rfl, hEntId⟩
  · intro c hc
    have hC := List.all_eq_true.mp hAllComps c (List.mem_range.mpr hc)
    cases hGet : cert.comps[c]? with
    | none => simp [hGet] at hC
    | some ms =>
      cases ms with
      | nil => simp [hGet] at hC
      | cons r rest =>
        simp only [hGet] at hC
        refine ⟨r, rest, rfl, ?_⟩
        intro u hu
        have hU := List.all_eq_true.mp hC u hu
        simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at hU
        exact ⟨hU.1.1.1, hU.1.1.2, hU.1.2, hU.2⟩
  · intro u hu c hEq
    have hU := List.all_eq_true.mp hAllNodes u (List.mem_range.mpr hu)
    simp only [hEq, Bool.and_eq_true, decide_eq_true_eq, List.elem_eq_mem] at hU
    exact hU

private theorem checkNodeEdges_direct {fns : Array FunctionSummary} {cert : CondensationCert}
    {c : Nat} {cyclic : Bool} {u : Nat} {fn : FunctionSummary} {callee : FnId} {ov : Nat}
    (hCheck : checkNodeEdges fns cert c cyclic u = true)
    (hGet : fns[u]? = some fn)
    (hCall : CallSite.direct callee ov ∈ fn.calls) :
    ∃ v fnV cv, findFnIdx fns callee = some v ∧ fns[v]? = some fnV ∧ fnV.id = callee ∧
      cert.compOf[v]? = some (some cv) ∧ (if cyclic then cv ≤ c else cv < c) := by
  unfold checkNodeEdges at hCheck
  rw [hGet] at hCheck
  have hSite := List.all_eq_true.mp hCheck (.direct callee ov) hCall
  dsimp only at hSite
  cases hIdx : findFnIdx fns callee with
  | none => simp [hIdx] at hSite
  | some v =>
    rw [hIdx] at hSite
    obtain ⟨fnV, hGetV, hIdV⟩ := findFnIdx_some hIdx
    cases hComp : cert.compOf[v]? with
    | none => simp [hComp] at hSite
    | some opt =>
      cases opt with
      | none => simp [hComp] at hSite
      | some cv =>
        simp only [hComp] at hSite
        refine ⟨v, fnV, cv, rfl, hGetV, hIdV, hComp, ?_⟩
        cases cyclic <;> simpa using hSite

/-- Forward spanning-tree soundness: every member of `cert.comps[c]` is reachable from its root `r`. -/
private theorem certFacts_fwd_reachable {g : CallGraph} {entry : FnId} {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray entry cert)
    {c : Nat} (hc : c < cert.comps.size) {r : Nat} {rest : List Nat}
    (hComp : cert.comps[c]? = some (r :: rest))
    {fnR : FunctionSummary} (hGetR : g.functions.toArray[r]? = some fnR) :
    ∀ d u fnU, u ∈ r :: rest → g.functions.toArray[u]? = some fnU →
      cert.fwdDepth.getD u 0 ≤ d → Reachable g fnR.id fnU.id := by
  intro d
  induction d with
  | zero =>
    intro u fnU hMem hGetU hDep
    obtain ⟨r', rest', hComp', hAll⟩ := hf.comp_valid c hc
    rw [hComp] at hComp'
    cases Option.some.inj hComp'
    have hSpan := (hAll u hMem).2.2.2
    unfold checkNodeSpanning at hSpan
    by_cases hEq : u = r
    · subst hEq
      rw [hGetR] at hGetU; cases Option.some.inj hGetU
      exact .refl _
    · have hBeq : (u == r) = false := beq_eq_false_iff_ne.mpr hEq
      simp only [hBeq, Bool.false_eq_true, ↓reduceIte, hGetU, Bool.and_eq_true] at hSpan
      have hFwd := hSpan.1
      cases hPar : cert.fwdParent[u]? with
      | none => simp [hPar] at hFwd
      | some opt =>
        cases opt with
        | none => simp [hPar] at hFwd
        | some p =>
          simp only [hPar, Bool.and_eq_true, decide_eq_true_eq] at hFwd
          omega
  | succ d ih =>
    intro u fnU hMem hGetU hDep
    obtain ⟨r', rest', hComp', hAll⟩ := hf.comp_valid c hc
    rw [hComp] at hComp'
    cases Option.some.inj hComp'
    have hSpan := (hAll u hMem).2.2.2
    unfold checkNodeSpanning at hSpan
    by_cases hEq : u = r
    · subst hEq
      rw [hGetR] at hGetU; cases Option.some.inj hGetU
      exact .refl _
    · have hBeq : (u == r) = false := beq_eq_false_iff_ne.mpr hEq
      simp only [hBeq, Bool.false_eq_true, ↓reduceIte, hGetU, Bool.and_eq_true] at hSpan
      have hFwd := hSpan.1
      cases hPar : cert.fwdParent[u]? with
      | none => simp [hPar] at hFwd
      | some opt =>
        cases opt with
        | none => simp [hPar] at hFwd
        | some p =>
          simp only [hPar, Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at hFwd
          obtain ⟨⟨hPComp, hCallP⟩, hDepLt⟩ := hFwd
          cases hGetP : g.functions.toArray[p]? with
          | none => simp [hGetP] at hCallP
          | some fnP =>
            simp only [hGetP] at hCallP
            have hpLt : p < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGetP).1
            have hPMem : p ∈ r :: rest :=
              (array_getD_eq_of_getElem? hComp) ▸ (hf.compOf_mem p hpLt c hPComp).2
            obtain ⟨ov, hOvMem⟩ := hasDirectCallTo_true hCallP
            have hEdge : DirectEdge g fnP.id fnU.id :=
              ⟨fnP, ov, lookup_of_getElem? hNodup hGetP, hOvMem⟩
            have hReachP := ih p fnP hPMem hGetP (by omega)
            exact hReachP.trans (.step hEdge (.refl _))

/-- Backward spanning-tree soundness: the root `r` is reachable from every member of `cert.comps[c]`. -/
private theorem certFacts_bwd_reachable {g : CallGraph} {entry : FnId} {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray entry cert)
    {c : Nat} (hc : c < cert.comps.size) {r : Nat} {rest : List Nat}
    (hComp : cert.comps[c]? = some (r :: rest))
    {fnR : FunctionSummary} (hGetR : g.functions.toArray[r]? = some fnR) :
    ∀ d u fnU, u ∈ r :: rest → g.functions.toArray[u]? = some fnU →
      cert.bwdDepth.getD u 0 ≤ d → Reachable g fnU.id fnR.id := by
  intro d
  induction d with
  | zero =>
    intro u fnU hMem hGetU hDep
    obtain ⟨r', rest', hComp', hAll⟩ := hf.comp_valid c hc
    rw [hComp] at hComp'
    cases Option.some.inj hComp'
    have hSpan := (hAll u hMem).2.2.2
    unfold checkNodeSpanning at hSpan
    by_cases hEq : u = r
    · subst hEq
      rw [hGetR] at hGetU; cases Option.some.inj hGetU
      exact .refl _
    · have hBeq : (u == r) = false := beq_eq_false_iff_ne.mpr hEq
      simp only [hBeq, Bool.false_eq_true, ↓reduceIte, hGetU, Bool.and_eq_true] at hSpan
      have hBwd := hSpan.2
      cases hPar : cert.bwdParent[u]? with
      | none => simp [hPar] at hBwd
      | some opt =>
        cases opt with
        | none => simp [hPar] at hBwd
        | some q =>
          simp only [hPar, Bool.and_eq_true, decide_eq_true_eq] at hBwd
          omega
  | succ d ih =>
    intro u fnU hMem hGetU hDep
    obtain ⟨r', rest', hComp', hAll⟩ := hf.comp_valid c hc
    rw [hComp] at hComp'
    cases Option.some.inj hComp'
    have hSpan := (hAll u hMem).2.2.2
    unfold checkNodeSpanning at hSpan
    by_cases hEq : u = r
    · subst hEq
      rw [hGetR] at hGetU; cases Option.some.inj hGetU
      exact .refl _
    · have hBeq : (u == r) = false := beq_eq_false_iff_ne.mpr hEq
      simp only [hBeq, Bool.false_eq_true, ↓reduceIte, hGetU, Bool.and_eq_true] at hSpan
      have hBwd := hSpan.2
      cases hPar : cert.bwdParent[u]? with
      | none => simp [hPar] at hBwd
      | some opt =>
        cases opt with
        | none => simp [hPar] at hBwd
        | some q =>
          simp only [hPar, Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at hBwd
          obtain ⟨⟨hQComp, hCallQ⟩, hDepLt⟩ := hBwd
          cases hGetQ : g.functions.toArray[q]? with
          | none => simp [hGetQ] at hCallQ
          | some fnQ =>
            simp only [hGetQ] at hCallQ
            have hqLt : q < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGetQ).1
            have hQMem : q ∈ r :: rest :=
              (array_getD_eq_of_getElem? hComp) ▸ (hf.compOf_mem q hqLt c hQComp).2
            obtain ⟨ov, hOvMem⟩ := hasDirectCallTo_true hCallQ
            have hEdge : DirectEdge g fnU.id fnQ.id :=
              ⟨fnU, ov, lookup_of_getElem? hNodup hGetU, hOvMem⟩
            exact .step hEdge (ih q fnQ hQMem hGetQ (by omega))

/-- Every two members of the same certified component are mutually reachable (`SameSCC`). -/
private theorem certFacts_comp_sameSCC {g : CallGraph} {entry : FnId} {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray entry cert)
    {c : Nat} (hc : c < cert.comps.size) {u v : Nat} {fnU fnV : FunctionSummary}
    (hGetU : g.functions.toArray[u]? = some fnU) (hGetV : g.functions.toArray[v]? = some fnV)
    (hCu : cert.compOf[u]? = some (some c)) (hCv : cert.compOf[v]? = some (some c)) :
    SameSCC g fnU.id fnV.id := by
  have huLt : u < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGetU).1
  have hvLt : v < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGetV).1
  obtain ⟨r, rest, hComp, hAll⟩ := hf.comp_valid c hc
  have hDComp : cert.comps.getD c [] = r :: rest := array_getD_eq_of_getElem? hComp
  have huMem : u ∈ r :: rest := hDComp ▸ (hf.compOf_mem u huLt c hCu).2
  have hvMem : v ∈ r :: rest := hDComp ▸ (hf.compOf_mem v hvLt c hCv).2
  have hrLt : r < g.functions.toArray.size := (hAll r (List.Mem.head _)).1
  have hGetR : g.functions.toArray[r]? = some (g.functions.toArray[r]'hrLt) :=
    Array.getElem?_eq_getElem hrLt
  let fnR := g.functions.toArray[r]'hrLt
  have hRU := certFacts_fwd_reachable hNodup hf hc hComp hGetR _ u fnU huMem hGetU (Nat.le_refl _)
  have hUR := certFacts_bwd_reachable hNodup hf hc hComp hGetR _ u fnU huMem hGetU (Nat.le_refl _)
  have hRV := certFacts_fwd_reachable hNodup hf hc hComp hGetR _ v fnV hvMem hGetV (Nat.le_refl _)
  have hVR := certFacts_bwd_reachable hNodup hf hc hComp hGetR _ v fnV hvMem hGetV (Nat.le_refl _)
  exact ⟨hUR.trans hRV, hVR.trans hRU⟩

/-- Reachability never increases the certified component index (`compOf v ≤ compOf u`). -/
private theorem certFacts_reachable_le {g : CallGraph} {entry : FnId} {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray entry cert)
    {a b : FnId} (hReach : Reachable g a b) :
    ∀ (u : Nat) (fnU : FunctionSummary) (cu : Nat),
      g.functions.toArray[u]? = some fnU → fnU.id = a →
      cert.compOf[u]? = some (some cu) →
      ∃ (v : Nat) (fnV : FunctionSummary) (cv : Nat),
        g.functions.toArray[v]? = some fnV ∧ fnV.id = b ∧
        cert.compOf[v]? = some (some cv) ∧ cv ≤ cu := by
  induction hReach with
  | refl _ =>
    intro u fnU cu hGet hId hComp
    exact ⟨u, fnU, cu, hGet, hId, hComp, Nat.le_refl cu⟩
  | step hEdge _ ih =>
    intro u fnU cu hGet hId hComp
    obtain ⟨fn, ov, hLook, hCall⟩ := hEdge
    have hLookU := lookup_of_getElem? hNodup hGet
    rw [hId] at hLookU
    rw [hLookU] at hLook
    cases Option.some.inj hLook
    have huLt : u < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGet).1
    obtain ⟨hCuLt, hUMem⟩ := hf.compOf_mem u huLt cu hComp
    obtain ⟨r, rest, hCompGet, hAll⟩ := hf.comp_valid cu hCuLt
    have hUMem' : u ∈ r :: rest := (array_getD_eq_of_getElem? hCompGet) ▸ hUMem
    have hEdges := (hAll u hUMem').2.2.1
    obtain ⟨w, fnW, cw, _, hGetW, hIdW, hCompW, hCwCond⟩ :=
      checkNodeEdges_direct hEdges hGet hCall
    have hCwLe : cw ≤ cu := by
      cases hCyc : cert.isCyclic.getD cu false <;> simp [hCyc] at hCwCond <;> omega
    obtain ⟨v, fnV, cv, hGetV, hIdV, hCompV, hCvLe⟩ := ih w fnW cw hGetW hIdW hCompW
    exact ⟨v, fnV, cv, hGetV, hIdV, hCompV, Nat.le_trans hCvLe hCwLe⟩

/-- Exact SCC membership: any function mutually reachable with `u ∈ cert.comps[c]` lies in the
same component `c`. -/
private theorem certFacts_sameSCC_in_comp {g : CallGraph} {entry : FnId} {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray entry cert)
    {u cu : Nat} {fnU : FunctionSummary} {b : FnId}
    (hGetU : g.functions.toArray[u]? = some fnU)
    (hCompU : cert.compOf[u]? = some (some cu))
    (hSame : SameSCC g fnU.id b) :
    ∃ v fnV, g.functions.toArray[v]? = some fnV ∧ fnV.id = b ∧
      cert.compOf[v]? = some (some cu) ∧ v ∈ cert.comps.getD cu [] := by
  obtain ⟨v, fnV, cv, hGetV, hIdV, hCompV, hCvLe⟩ :=
    certFacts_reachable_le hNodup hf hSame.1 u fnU cu hGetU rfl hCompU
  obtain ⟨u', fnU', cu', hGetU', hIdU', hCompU', hCu'Le⟩ :=
    certFacts_reachable_le hNodup hf hSame.2 v fnV cv hGetV hIdV hCompV
  have hUEq : u' = u := idx_eq_of_id_eq hNodup hGetU' hGetU hIdU'
  subst hUEq
  rw [hCompU] at hCompU'
  have hCuEq : cu' = cu := Option.some.inj (Option.some.inj hCompU').symm
  have hCvEq : cv = cu := by omega
  subst hCvEq
  have hvLt : v < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGetV).1
  exact ⟨v, fnV, hGetV, hIdV, hCompV, (hf.compOf_mem v hvLt cv hCompV).2⟩

/-! ### Helper lemmas for `scanNodeCalls`, `scanCompMembers`, `collectComponentVariants`, `evalComps` -/

private theorem scanNodeCalls_mono (fns : Array FunctionSummary) (compOf : Array (Option Nat))
    (bounds : Array Nat) (prems : Array (List PremiseId)) (c fb : Nat)
    (sites : List CallSite) (e0 i0 : Nat) (p0 : List PremiseId) :
    e0 ≤ (scanNodeCalls fns compOf bounds prems c fb sites e0 i0 p0).1 ∧
    i0 ≤ (scanNodeCalls fns compOf bounds prems c fb sites e0 i0 p0).2.1 := by
  induction sites generalizing e0 i0 p0 with
  | nil => exact ⟨Nat.le_refl _, Nat.le_refl _⟩
  | cons site rest ih =>
    cases site with
    | indirect =>
      simp only [scanNodeCalls]
      exact ih e0 i0 p0
    | foreign sym ov bound =>
      cases bound with
      | none =>
        simp only [scanNodeCalls]
        exact ih e0 i0 p0
      | some pair =>
        simp only [scanNodeCalls]
        have h := ih (max e0 (ov + pair.1)) i0 (appendUniquePremises p0 [pair.2])
        exact ⟨Nat.le_trans (Nat.le_max_left _ _) h.1, h.2⟩
    | direct callee ov =>
      simp only [scanNodeCalls]
      cases findFnIdx fns callee with
      | none => exact ih e0 i0 p0
      | some v =>
        dsimp only
        cases compOf[v]? with
        | none => exact ih e0 i0 p0
        | some opt =>
          cases opt with
          | none => exact ih e0 i0 p0
          | some cv =>
            dsimp only
            by_cases hEq : cv = c
            · simp only [hEq, beq_self_eq_true, ↓reduceIte]
              have h := ih e0 (max i0 (fb + ov)) p0
              exact ⟨h.1, Nat.le_trans (Nat.le_max_left _ _) h.2⟩
            · have hBeq : (cv == c) = false := beq_eq_false_iff_ne.mpr hEq
              simp only [hBeq, Bool.false_eq_true, ↓reduceIte]
              have h := ih (max e0 (ov + bounds.getD cv 0)) i0
                (appendUniquePremises p0 (prems.getD cv []))
              exact ⟨Nat.le_trans (Nat.le_max_left _ _) h.1, h.2⟩

private theorem scanNodeCalls_foreign_le {fns : Array FunctionSummary} {compOf : Array (Option Nat)}
    {bounds : Array Nat} {prems : Array (List PremiseId)} {c fb : Nat}
    {sites : List CallSite} {e0 i0 : Nat} {p0 : List PremiseId}
    {sym : String} {ov fbytes : Nat} {prem : PremiseId}
    (hMem : CallSite.foreign sym ov (some (fbytes, prem)) ∈ sites) :
    ov + fbytes ≤ (scanNodeCalls fns compOf bounds prems c fb sites e0 i0 p0).1 := by
  induction sites generalizing e0 i0 p0 with
  | nil => cases hMem
  | cons site rest ih =>
    rcases List.mem_cons.mp hMem with rfl | hIn
    · simp only [scanNodeCalls]
      exact Nat.le_trans (Nat.le_max_right _ _)
        (scanNodeCalls_mono fns compOf bounds prems c fb rest _ _ _).1
    · cases site with
      | indirect => simp only [scanNodeCalls]; exact ih hIn
      | foreign _ _ bound =>
        cases bound with
        | none => simp only [scanNodeCalls]; exact ih hIn
        | some _ => simp only [scanNodeCalls]; exact ih hIn
      | direct callee _ =>
        simp only [scanNodeCalls]
        cases findFnIdx fns callee with
        | none => exact ih hIn
        | some v =>
          dsimp only
          cases compOf[v]? with
          | none => exact ih hIn
          | some opt =>
            cases opt with
            | none => exact ih hIn
            | some cv =>
              dsimp only
              split <;> exact ih hIn

private theorem scanNodeCalls_direct_in_le {fns : Array FunctionSummary} {compOf : Array (Option Nat)}
    {bounds : Array Nat} {prems : Array (List PremiseId)} {c fb : Nat}
    {sites : List CallSite} {e0 i0 : Nat} {p0 : List PremiseId}
    {callee : FnId} {ov v : Nat}
    (hMem : CallSite.direct callee ov ∈ sites)
    (hIdx : findFnIdx fns callee = some v) (hComp : compOf[v]? = some (some c)) :
    fb + ov ≤ (scanNodeCalls fns compOf bounds prems c fb sites e0 i0 p0).2.1 := by
  induction sites generalizing e0 i0 p0 with
  | nil => cases hMem
  | cons site rest ih =>
    rcases List.mem_cons.mp hMem with rfl | hIn
    · simp only [scanNodeCalls, hIdx, hComp, beq_self_eq_true, ↓reduceIte]
      exact Nat.le_trans (Nat.le_max_right _ _)
        (scanNodeCalls_mono fns compOf bounds prems c fb rest _ _ _).2
    · cases site with
      | indirect => simp only [scanNodeCalls]; exact ih hIn
      | foreign _ _ bound =>
        cases bound with
        | none => simp only [scanNodeCalls]; exact ih hIn
        | some _ => simp only [scanNodeCalls]; exact ih hIn
      | direct callee' _ =>
        simp only [scanNodeCalls]
        cases findFnIdx fns callee' with
        | none => exact ih hIn
        | some v' =>
          dsimp only
          cases compOf[v']? with
          | none => exact ih hIn
          | some opt =>
            cases opt with
            | none => exact ih hIn
            | some cv' =>
              dsimp only
              split <;> exact ih hIn

private theorem scanNodeCalls_direct_out_le {fns : Array FunctionSummary}
    {compOf : Array (Option Nat)} {bounds : Array Nat} {prems : Array (List PremiseId)}
    {c fb : Nat} {sites : List CallSite} {e0 i0 : Nat} {p0 : List PremiseId}
    {callee : FnId} {ov v cv : Nat}
    (hMem : CallSite.direct callee ov ∈ sites)
    (hIdx : findFnIdx fns callee = some v) (hComp : compOf[v]? = some (some cv)) (hNe : cv ≠ c) :
    ov + bounds.getD cv 0 ≤ (scanNodeCalls fns compOf bounds prems c fb sites e0 i0 p0).1 := by
  induction sites generalizing e0 i0 p0 with
  | nil => cases hMem
  | cons site rest ih =>
    rcases List.mem_cons.mp hMem with rfl | hIn
    · simp only [scanNodeCalls, hIdx, hComp, beq_eq_false_iff_ne.mpr hNe, Bool.false_eq_true, ↓reduceIte]
      exact Nat.le_trans (Nat.le_max_right _ _)
        (scanNodeCalls_mono fns compOf bounds prems c fb rest _ _ _).1
    · cases site with
      | indirect => simp only [scanNodeCalls]; exact ih hIn
      | foreign _ _ bound =>
        cases bound with
        | none => simp only [scanNodeCalls]; exact ih hIn
        | some _ => simp only [scanNodeCalls]; exact ih hIn
      | direct callee' _ =>
        simp only [scanNodeCalls]
        cases findFnIdx fns callee' with
        | none => exact ih hIn
        | some v' =>
          dsimp only
          cases compOf[v']? with
          | none => exact ih hIn
          | some opt =>
            cases opt with
            | none => exact ih hIn
            | some cv' =>
              dsimp only
              split <;> exact ih hIn

private theorem scanCompMembers_mono (fns : Array FunctionSummary) (compOf : Array (Option Nat))
    (bounds : Array Nat) (prems : Array (List PremiseId)) (c : Nat)
    (members : List Nat) (e0 i0 : Nat) (p0 : List PremiseId) :
    e0 ≤ (scanCompMembers fns compOf bounds prems c members e0 i0 p0).1 ∧
    i0 ≤ (scanCompMembers fns compOf bounds prems c members e0 i0 p0).2.1 := by
  induction members generalizing e0 i0 p0 with
  | nil => exact ⟨Nat.le_refl _, Nat.le_refl _⟩
  | cons u us ih =>
    unfold scanCompMembers
    cases fns[u]? with
    | none => exact ih e0 i0 p0
    | some fn =>
      have h := ih (max e0 (fn.frameBytes + (scanNodeCalls fns compOf bounds prems c fn.frameBytes fn.calls 0 0 p0).1))
        (max i0 (scanNodeCalls fns compOf bounds prems c fn.frameBytes fn.calls 0 0 p0).2.1)
        (scanNodeCalls fns compOf bounds prems c fn.frameBytes fn.calls 0 0 p0).2.2
      exact ⟨Nat.le_trans (Nat.le_max_left _ _) h.1, Nat.le_trans (Nat.le_max_left _ _) h.2⟩

private theorem scanCompMembers_mem_le {fns : Array FunctionSummary} {compOf : Array (Option Nat)}
    {bounds : Array Nat} {prems : Array (List PremiseId)} {c : Nat}
    {members : List Nat} {e0 i0 : Nat} {p0 : List PremiseId}
    {u : Nat} {fn : FunctionSummary} (hMem : u ∈ members) (hGet : fns[u]? = some fn) :
    fn.frameBytes + (scanNodeCalls fns compOf bounds prems c fn.frameBytes fn.calls 0 0 []).1 ≤
      (scanCompMembers fns compOf bounds prems c members e0 i0 p0).1 ∧
    (scanNodeCalls fns compOf bounds prems c fn.frameBytes fn.calls 0 0 []).2.1 ≤
      (scanCompMembers fns compOf bounds prems c members e0 i0 p0).2.1 := by
  -- Note: the two Nat components of `scanNodeCalls` do not depend on `accP`.
  have hIndep : ∀ (sites : List CallSite) (a b : Nat) (p1 p2 : List PremiseId),
      (scanNodeCalls fns compOf bounds prems c fn.frameBytes sites a b p1).1 =
        (scanNodeCalls fns compOf bounds prems c fn.frameBytes sites a b p2).1 ∧
      (scanNodeCalls fns compOf bounds prems c fn.frameBytes sites a b p1).2.1 =
        (scanNodeCalls fns compOf bounds prems c fn.frameBytes sites a b p2).2.1 := by
    intro sites
    induction sites with
    | nil => intro _ _ _ _; exact ⟨rfl, rfl⟩
    | cons s ss ihS =>
      intro a b p1 p2
      cases s with
      | indirect => simp only [scanNodeCalls]; exact ihS a b p1 p2
      | foreign _ _ bound =>
        cases bound with
        | none => simp only [scanNodeCalls]; exact ihS a b p1 p2
        | some _ => simp only [scanNodeCalls]; exact ihS _ _ _ _
      | direct callee _ =>
        simp only [scanNodeCalls]
        cases findFnIdx fns callee with
        | none => exact ihS a b p1 p2
        | some v =>
          dsimp only
          cases compOf[v]? with
          | none => exact ihS a b p1 p2
          | some opt =>
            cases opt with
            | none => exact ihS a b p1 p2
            | some cv =>
              dsimp only
              split <;> exact ihS _ _ _ _
  induction members generalizing e0 i0 p0 with
  | nil => cases hMem
  | cons x xs ih =>
    rcases List.mem_cons.mp hMem with rfl | hIn
    · unfold scanCompMembers
      rw [hGet]
      dsimp only
      have hMono := scanCompMembers_mono fns compOf bounds prems c xs
        (max e0 (fn.frameBytes + (scanNodeCalls fns compOf bounds prems c fn.frameBytes fn.calls 0 0 p0).1))
        (max i0 (scanNodeCalls fns compOf bounds prems c fn.frameBytes fn.calls 0 0 p0).2.1)
        (scanNodeCalls fns compOf bounds prems c fn.frameBytes fn.calls 0 0 p0).2.2
      have hEqP := hIndep fn.calls 0 0 p0 []
      rw [← hEqP.1, ← hEqP.2]
      exact ⟨Nat.le_trans (Nat.le_max_right _ _) hMono.1, Nat.le_trans (Nat.le_max_right _ _) hMono.2⟩
    · unfold scanCompMembers
      cases fns[x]? with
      | none => exact ih hIn
      | some _ => exact ih hIn

private theorem collectComponentVariants_mem {fns : Array FunctionSummary} {members : List Nat}
    {u : Nat} {fn : FunctionSummary} {d : Nat}
    (hMem : u ∈ members) (hGet : fns[u]? = some fn) (hRec : fn.recursion = .bounded d) :
    (fn.id, d) ∈ collectComponentVariants fns members := by
  induction members with
  | nil => cases hMem
  | cons x xs ih =>
    rcases List.mem_cons.mp hMem with rfl | hIn
    · simp [collectComponentVariants, hGet, hRec]
    · unfold collectComponentVariants
      cases fns[x]? with
      | none => dsimp only; exact ih hIn
      | some fx =>
        dsimp only
        cases fx.recursion with
        | forbidden => dsimp only; exact ih hIn
        | bounded _ => dsimp only; exact List.mem_cons_of_mem _ (ih hIn)

private theorem scanNodeCalls_bounds_agree {fns : Array FunctionSummary} {compOf : Array (Option Nat)}
    {b1 b2 : Array Nat} {p1 p2 : Array (List PremiseId)} {c fb : Nat}
    (hAgree : ∀ k < c, b1.getD k 0 = b2.getD k 0)
    (sites : List CallSite)
    (hSiteLt : ∀ callee ov, CallSite.direct callee ov ∈ sites →
      ∀ v cv, findFnIdx fns callee = some v → compOf[v]? = some (some cv) → cv ≤ c)
    (e0 i0 : Nat) (acc1 acc2 : List PremiseId) :
    (scanNodeCalls fns compOf b1 p1 c fb sites e0 i0 acc1).1 =
      (scanNodeCalls fns compOf b2 p2 c fb sites e0 i0 acc2).1 ∧
    (scanNodeCalls fns compOf b1 p1 c fb sites e0 i0 acc1).2.1 =
      (scanNodeCalls fns compOf b2 p2 c fb sites e0 i0 acc2).2.1 := by
  induction sites generalizing e0 i0 acc1 acc2 with
  | nil => exact ⟨rfl, rfl⟩
  | cons site rest ih =>
    have hRest : ∀ callee ov, CallSite.direct callee ov ∈ rest →
        ∀ v cv, findFnIdx fns callee = some v → compOf[v]? = some (some cv) → cv ≤ c :=
      fun callee ov hM => hSiteLt callee ov (List.mem_cons_of_mem _ hM)
    cases site with
    | indirect => simp only [scanNodeCalls]; exact ih hRest e0 i0 acc1 acc2
    | foreign _ _ bound =>
      cases bound with
      | none => simp only [scanNodeCalls]; exact ih hRest e0 i0 acc1 acc2
      | some _ => simp only [scanNodeCalls]; exact ih hRest _ _ _ _
    | direct callee ov =>
      simp only [scanNodeCalls]
      cases hIdx : findFnIdx fns callee with
      | none => exact ih hRest e0 i0 acc1 acc2
      | some v =>
        dsimp only
        cases hComp : compOf[v]? with
        | none => exact ih hRest e0 i0 acc1 acc2
        | some opt =>
          cases opt with
          | none => exact ih hRest e0 i0 acc1 acc2
          | some cv =>
            dsimp only
            by_cases hEq : cv = c
            · simp only [hEq, beq_self_eq_true, ↓reduceIte]
              exact ih hRest _ _ _ _
            · have hLe := hSiteLt callee ov (List.Mem.head _) v cv hIdx hComp
              have hLt : cv < c := by omega
              simp only [beq_eq_false_iff_ne.mpr hEq, Bool.false_eq_true, ↓reduceIte, hAgree cv hLt]
              exact ih hRest _ _ _ _

private theorem scanCompMembers_bounds_agree {fns : Array FunctionSummary} {compOf : Array (Option Nat)}
    {b1 b2 : Array Nat} {p1 p2 : Array (List PremiseId)} {c : Nat}
    (hAgree : ∀ k < c, b1.getD k 0 = b2.getD k 0)
    (members : List Nat)
    (hMemLt : ∀ u ∈ members, ∀ fn, fns[u]? = some fn →
      ∀ callee ov, CallSite.direct callee ov ∈ fn.calls →
      ∀ v cv, findFnIdx fns callee = some v → compOf[v]? = some (some cv) → cv ≤ c)
    (e0 i0 : Nat) (acc1 acc2 : List PremiseId) :
    (scanCompMembers fns compOf b1 p1 c members e0 i0 acc1).1 =
      (scanCompMembers fns compOf b2 p2 c members e0 i0 acc2).1 ∧
    (scanCompMembers fns compOf b1 p1 c members e0 i0 acc1).2.1 =
      (scanCompMembers fns compOf b2 p2 c members e0 i0 acc2).2.1 := by
  induction members generalizing e0 i0 acc1 acc2 with
  | nil => exact ⟨rfl, rfl⟩
  | cons u us ih =>
    have hRest : ∀ u' ∈ us, ∀ fn, fns[u']? = some fn →
        ∀ callee ov, CallSite.direct callee ov ∈ fn.calls →
        ∀ v cv, findFnIdx fns callee = some v → compOf[v]? = some (some cv) → cv ≤ c :=
      fun u' hM => hMemLt u' (List.mem_cons_of_mem _ hM)
    unfold scanCompMembers
    cases hGet : fns[u]? with
    | none => exact ih hRest e0 i0 acc1 acc2
    | some fn =>
      dsimp only
      have hNode := scanNodeCalls_bounds_agree (p1 := p1) (p2 := p2) (fb := fn.frameBytes)
        hAgree fn.calls (hMemLt u (List.Mem.head _) fn hGet) 0 0 acc1 acc2
      rw [hNode.1, hNode.2]
      exact ih hRest _ _ _ _

private theorem array_getD_push_lt {α : Type _} (a : Array α) (x d : α) {k : Nat} (hk : k < a.size) :
    (a.push x).getD k d = a.getD k d := by
  have hk' : k < a.size + 1 := Nat.lt_trans hk (Nat.lt_succ_self _)
  simp [Array.getD, hk, hk', Array.getElem_push_lt hk]

private theorem array_getD_push_eq {α : Type _} (a : Array α) (x d : α) :
    (a.push x).getD a.size d = x := by
  simp [Array.getD, Array.getElem_push_eq]

private theorem evalComps_prefix {fns : Array FunctionSummary} {cert : CondensationCert}
    {c fuel : Nat} {b0 bFinal : Array Nat} {p0 pFinal : Array (List PremiseId)}
    (hEval : evalComps fns cert c fuel b0 p0 = .ok (bFinal, pFinal)) :
    bFinal.size = b0.size + fuel ∧
    (∀ k < b0.size, bFinal.getD k 0 = b0.getD k 0) ∧
    (∀ i < fuel, ∃ bStep pStep cb cp,
      bStep.size = b0.size + i ∧
      (∀ k < b0.size + i, bFinal.getD k 0 = bStep.getD k 0) ∧
      evalOneComp fns cert bStep pStep (c + i) = .ok (cb, cp) ∧
      bFinal.getD (b0.size + i) 0 = cb) := by
  induction fuel generalizing c b0 p0 with
  | zero =>
    unfold evalComps at hEval
    cases hEval
    refine ⟨by omega, fun _ _ => rfl, fun i hi => by omega⟩
  | succ fuel' ih =>
    unfold evalComps at hEval
    cases hOne : evalOneComp fns cert b0 p0 c with
    | error e => simp [hOne] at hEval
    | ok res =>
      rcases res with ⟨cb, cp⟩
      simp only [hOne] at hEval
      obtain ⟨hSz, hPres, hSteps⟩ := ih hEval
      have hPushSz : (b0.push cb).size = b0.size + 1 := Array.size_push ..
      refine ⟨by omega, ?_, ?_⟩
      · intro k hk
        have h1 := hPres k (by omega)
        rw [h1, array_getD_push_lt b0 cb 0 hk]
      · intro i hi
        cases i with
        | zero =>
          refine ⟨b0, p0, cb, cp, by omega, ?_, by simpa using hOne, ?_⟩
          · intro k hk
            have h1 := hPres k (by omega)
            rw [h1, array_getD_push_lt b0 cb 0 (by omega)]
          · have h1 := hPres b0.size (by omega)
            rw [Nat.add_zero, h1, array_getD_push_eq]
        | succ i' =>
          obtain ⟨bStep, pStep, cb', cp', hBSz, hBPres, hStepOne, hBVal⟩ := hSteps i' (by omega)
          refine ⟨bStep, pStep, cb', cp', by omega, ?_, ?_, ?_⟩
          · intro k hk
            exact hBPres k (by omega)
          · have hIdx : c + (i' + 1) = c + 1 + i' := by omega
            rw [hIdx]; exact hStepOne
          · have hIdx : b0.size + (i' + 1) = (b0.push cb).size + i' := by omega
            rw [hIdx]; exact hBVal

private theorem evalComps_spec {fns : Array FunctionSummary} {entry : FnId}
    {cert : CondensationCert} (hf : CertFacts fns entry cert)
    {bFinal : Array Nat} {pFinal : Array (List PremiseId)}
    (hEval : evalComps fns cert 0 cert.comps.size #[] #[] = .ok (bFinal, pFinal)) :
    ∀ c < cert.comps.size,
      let members := cert.comps.getD c []
      let scan := scanCompMembers fns cert.compOf bFinal pFinal c members 0 0 []
      (cert.isCyclic.getD c false = false → bFinal.getD c 0 = scan.1) ∧
      (cert.isCyclic.getD c false = true →
        ∃ vid maxDepth,
          collectComponentVariants fns members = [(vid, maxDepth)] ∧
          bFinal.getD c 0 = maxDepth * scan.2.1 + scan.1) := by
  obtain ⟨_, _, hSteps⟩ := evalComps_prefix hEval
  intro c hc
  obtain ⟨bStep, pStep, cb, cp, _, hBPres, hOne, hBVal⟩ := hSteps c hc
  simp only [Nat.zero_add, Array.size_empty] at hBPres hOne hBVal
  obtain ⟨r, rest, hCompGet, hAll⟩ := hf.comp_valid c hc
  have hMembersEq : cert.comps.getD c [] = r :: rest := array_getD_eq_of_getElem? hCompGet
  have hMemLt : ∀ u ∈ cert.comps.getD c [], ∀ fn, fns[u]? = some fn →
      ∀ callee ov, CallSite.direct callee ov ∈ fn.calls →
      ∀ v cv, findFnIdx fns callee = some v → cert.compOf[v]? = some (some cv) → cv ≤ c := by
    intro u hUMem fn hGet callee ov hCall v cv hIdx hCompV
    have hEdges := (hAll u (hMembersEq ▸ hUMem)).2.2.1
    obtain ⟨v', _, cv', hIdx', _, _, hCompV', hCond⟩ := checkNodeEdges_direct hEdges hGet hCall
    rw [hIdx] at hIdx'; cases Option.some.inj hIdx'
    rw [hCompV] at hCompV'; cases Option.some.inj (Option.some.inj hCompV')
    cases hCyc : cert.isCyclic.getD c false <;> simp [hCyc] at hCond <;> omega
  have hAgree : ∀ k < c, bStep.getD k 0 = bFinal.getD k 0 :=
    fun k hk => (hBPres k hk).symm
  have hScanEq := scanCompMembers_bounds_agree (p1 := pStep) (p2 := pFinal)
    hAgree (cert.comps.getD c []) hMemLt 0 0 [] []
  unfold evalOneComp at hOne
  dsimp only at hOne
  rw [hScanEq.1, hScanEq.2] at hOne
  constructor
  · intro hFalse
    simp only [hFalse, Bool.false_eq_true, ↓reduceIte, Except.ok.injEq, Prod.mk.injEq] at hOne
    rw [hBVal, ← hOne.1]
  · intro hTrue
    simp only [hTrue, ↓reduceIte] at hOne
    cases hVars : collectComponentVariants fns (cert.comps.getD c []) with
    | nil => simp only [hVars] at hOne; cases hOne
    | cons first tail =>
      cases tail with
      | nil =>
        rcases first with ⟨vid, maxDepth⟩
        simp only [hVars, Except.ok.injEq, Prod.mk.injEq] at hOne
        exact ⟨vid, maxDepth, rfl, by rw [hBVal, ← hOne.1]⟩
      | cons _ _ => simp only [hVars] at hOne; cases hOne

/-- Peel the maximal leading contiguous run of frames in `cs` that stay inside component `c`. -/
private theorem peelInSCCRun {g : CallGraph} {entry : FnId} {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray entry cert)
    {bFinal : Array Nat} {pFinal : Array (List PremiseId)}
    {c : Nat} (hc : c < cert.comps.size)
    (cs : CallStack) (hValid : cs.Valid g) :
    ∀ (u : Nat) (fnU : FunctionSummary),
      g.functions.toArray[u]? = some fnU →
      fnU.id = cs.root →
      cert.compOf[u]? = some (some c) →
      let members := cert.comps.getD c []
      let scan := scanCompMembers g.functions.toArray cert.compOf bFinal pFinal c members 0 0 []
      ∃ (k exitBytes : Nat),
        InSCCPrefix g fnU.id cs k ∧
        cs.totalBytes ≤ k * scan.2.1 + exitBytes ∧
        (k = 0 ∨ cert.isCyclic.getD c false = true) ∧
        (exitBytes ≤ scan.1 ∨
          ∃ (lead v : Nat) (fnV : FunctionSummary) (cv : Nat) (rest : CallStack),
            g.functions.toArray[v]? = some fnV ∧
            fnV.id = rest.root ∧
            cert.compOf[v]? = some (some cv) ∧
            cv < c ∧
            rest.Valid g ∧
            (cs.RespectsRecursion g → rest.RespectsRecursion g) ∧
            lead + bFinal.getD cv 0 ≤ scan.1 ∧
            exitBytes ≤ lead + rest.totalBytes) := by
  induction cs with
  | leaf fn live =>
    intro u fnU hGetU hIdU hCompU
    simp only [CallStack.root] at hIdU
    obtain ⟨summary, hLook, hLive⟩ := hValid
    have hLookU := lookup_of_getElem? hNodup hGetU
    rw [hIdU] at hLookU
    rw [hLookU] at hLook; cases Option.some.inj hLook
    have huLt : u < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGetU).1
    have huMem : u ∈ cert.comps.getD c [] := (hf.compOf_mem u huLt c hCompU).2
    have hMemLe := scanCompMembers_mem_le (compOf := cert.compOf) (bounds := bFinal)
      (prems := pFinal) (c := c) (e0 := 0) (i0 := 0) (p0 := []) huMem hGetU
    refine ⟨0, live, .single (.leaf fn live) (hIdU ▸ SameSCC.refl g fn), ?_, .inl rfl, .inl ?_⟩
    · simp [CallStack.totalBytes]
    · omega
  | foreignTop fn live sym ov fbytes prem =>
    intro u fnU hGetU hIdU hCompU
    simp only [CallStack.root] at hIdU
    obtain ⟨summary, fb, hLook, hLive, hCallMem, hFLe⟩ := hValid
    have hLookU := lookup_of_getElem? hNodup hGetU
    rw [hIdU] at hLookU
    rw [hLookU] at hLook; cases Option.some.inj hLook
    have huLt : u < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGetU).1
    have huMem : u ∈ cert.comps.getD c [] := (hf.compOf_mem u huLt c hCompU).2
    have hMemLe := scanCompMembers_mem_le (compOf := cert.compOf) (bounds := bFinal)
      (prems := pFinal) (c := c) (e0 := 0) (i0 := 0) (p0 := []) huMem hGetU
    have hForLe := scanNodeCalls_foreign_le (fns := g.functions.toArray) (compOf := cert.compOf)
      (bounds := bFinal) (prems := pFinal) (c := c) (fb := fnU.frameBytes)
      (e0 := 0) (i0 := 0) (p0 := []) hCallMem
    refine ⟨0, live + ov + fbytes, .single (.foreignTop fn live sym ov fbytes prem)
      (hIdU ▸ SameSCC.refl g fn), ?_, .inl rfl, .inl ?_⟩
    · simp [CallStack.totalBytes]
    · omega
  | frame fn live ov rest ih =>
    intro u fnU hGetU hIdU hCompU
    simp only [CallStack.root] at hIdU
    obtain ⟨⟨summary, hLook, hLive, hCallMem⟩, hRestValid⟩ := hValid
    have hLookU := lookup_of_getElem? hNodup hGetU
    rw [hIdU] at hLookU
    rw [hLookU] at hLook; cases Option.some.inj hLook
    have huLt : u < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGetU).1
    have huMem : u ∈ cert.comps.getD c [] := (hf.compOf_mem u huLt c hCompU).2
    obtain ⟨r, restM, hCompGet, hAll⟩ := hf.comp_valid c hc
    have hEdges := (hAll u ((array_getD_eq_of_getElem? hCompGet) ▸ huMem)).2.2.1
    obtain ⟨v, fnV, cv, hIdxV, hGetV, hIdV, hCompV, hCvCond⟩ :=
      checkNodeEdges_direct hEdges hGetU hCallMem
    have hMemLe := scanCompMembers_mem_le (compOf := cert.compOf) (bounds := bFinal)
      (prems := pFinal) (c := c) (e0 := 0) (i0 := 0) (p0 := []) huMem hGetU
    by_cases hSameC : cv = c
    · subst hSameC
      have hCycTrue : cert.isCyclic.getD cv false = true := by
        cases hC : cert.isCyclic.getD cv false
        · simp [hC] at hCvCond
        · rfl
      have hInLe := scanNodeCalls_direct_in_le (bounds := bFinal) (prems := pFinal)
        (fb := fnU.frameBytes) (e0 := 0) (i0 := 0) (p0 := []) hCallMem hIdxV hCompV
      have hEdgeCost : live + ov ≤
          (scanCompMembers g.functions.toArray cert.compOf bFinal pFinal cv
            (cert.comps.getD cv []) 0 0 []).2.1 := by omega
      obtain ⟨k', exitBytes, hPref', hTot', _, hExit'⟩ := ih hRestValid v fnV hGetV hIdV hCompV
      have hUV : SameSCC g fnU.id fnV.id :=
        certFacts_comp_sameSCC hNodup hf hc hGetU hGetV hCompU hCompV
      refine ⟨k' + 1, exitBytes, .step (hIdU ▸ SameSCC.refl g fn) (hPref'.congr hUV), ?_,
        .inr hCycTrue, ?_⟩
      · simp only [CallStack.totalBytes, Nat.succ_mul]
        omega
      · rcases hExit' with hLe | ⟨lead, w, fnW, cw, rest2, hGetW, hIdW, hCompW, hCwLt,
            hRest2Valid, hRec2, hLeadBound, hExitBound⟩
        · exact .inl hLe
        · exact .inr ⟨lead, w, fnW, cw, rest2, hGetW, hIdW, hCompW, hCwLt,
            hRest2Valid, fun hRecCs => hRec2 hRecCs.2, hLeadBound, hExitBound⟩
    · have hCvLt : cv < c := by
        cases hC : cert.isCyclic.getD c false <;> simp [hC] at hCvCond <;> omega
      have hOutLe := scanNodeCalls_direct_out_le (bounds := bFinal) (prems := pFinal)
        (fb := fnU.frameBytes) (e0 := 0) (i0 := 0) (p0 := []) hCallMem hIdxV hCompV hSameC
      refine ⟨0, live + ov + rest.totalBytes,
        .single (.frame fn live ov rest) (hIdU ▸ SameSCC.refl g fn), ?_, .inl rfl, .inr ?_⟩
      · simp [CallStack.totalBytes]
      · exact ⟨fnU.frameBytes + ov, v, fnV, cv, rest, hGetV, hIdV, hCompV, hCvLt,
          hRestValid, fun hRecCs => hRecCs.2, by omega, by omega⟩

/-- Strong-induction soundness over the topological condensation DAG. -/
private theorem comp_bound_sound {g : CallGraph} {entry : FnId} {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray entry cert)
    {bFinal : Array Nat} {pFinal : Array (List PremiseId)}
    (hEval : evalComps g.functions.toArray cert 0 cert.comps.size #[] #[] = .ok (bFinal, pFinal)) :
    ∀ (c : Nat), c < cert.comps.size →
      ∀ (cs : CallStack) (u : Nat) (fnU : FunctionSummary),
        cs.Valid g →
        cs.RespectsRecursion g →
        g.functions.toArray[u]? = some fnU →
        fnU.id = cs.root →
        cert.compOf[u]? = some (some c) →
        cs.totalBytes ≤ bFinal.getD c 0 := by
  intro c
  induction c using Nat.strongRecOn with
  | ind c ih =>
    intro hc cs u fnU hValid hRec hGetU hIdU hCompU
    obtain ⟨k, exitBytes, hPref, hTot, hCycOrZero, hExit⟩ :=
      peelInSCCRun hNodup hf hc cs hValid u fnU hGetU hIdU hCompU
    have hExitLe : exitBytes ≤
        (scanCompMembers g.functions.toArray cert.compOf bFinal pFinal c
          (cert.comps.getD c []) 0 0 []).1 := by
      rcases hExit with hLe | ⟨lead, v, fnV, cv, rest, hGetV, hIdV, hCompV, hCvLt,
          hRestValid, hRestRecImp, hLeadBound, hExitBound⟩
      · exact hLe
      · have hRestBound : rest.totalBytes ≤ bFinal.getD cv 0 :=
          ih cv hCvLt (Nat.lt_trans hCvLt hc) rest v fnV hRestValid (hRestRecImp hRec)
            hGetV hIdV hCompV
        omega
    have hCompSpec := evalComps_spec hf hEval c hc
    cases hIsCyc : cert.isCyclic.getD c false with
    | false =>
      have hkZero : k = 0 := by
        rcases hCycOrZero with rfl | hT
        · rfl
        · rw [hIsCyc] at hT; cases hT
      have hBoundEq := hCompSpec.1 hIsCyc
      rw [hBoundEq]
      rw [hkZero] at hTot
      simp only [Nat.zero_mul, Nat.zero_add] at hTot
      omega
    | true =>
      obtain ⟨vid, maxDepth, hVars, hBoundEq⟩ := hCompSpec.2 hIsCyc
      rw [hBoundEq]
      have hkLe : k ≤ maxDepth := by
        cases k with
        | zero => exact Nat.zero_le _
        | succ k' =>
          cases cs with
          | leaf _ _ => cases hPref
          | foreignTop _ _ _ _ _ _ => cases hPref
          | frame fn live ov rest =>
            simp only [CallStack.root] at hIdU
            have hStepRec := hRec.1 (k' + 1) (hIdU ▸ hPref)
            rcases hStepRec with hContra | ⟨w, summary, d, hSame, hLookW, hRecW, hkD⟩
            · cases hContra
            · obtain ⟨wIdx, fnW, hGetW, hIdW, _, hwMem⟩ :=
                certFacts_sameSCC_in_comp hNodup hf hGetU hCompU (hIdU.symm ▸ hSame)
              have hLookW' := lookup_of_getElem? hNodup hGetW
              rw [hIdW] at hLookW'
              rw [hLookW'] at hLookW; cases Option.some.inj hLookW
              have hInVars := collectComponentVariants_mem hwMem hGetW hRecW
              rw [hVars] at hInVars
              have hPairEq := List.mem_singleton.mp hInVars
              cases hPairEq
              exact hkD
      have hMulLe : k * (scanCompMembers g.functions.toArray cert.compOf bFinal pFinal c
          (cert.comps.getD c []) 0 0 []).2.1 ≤
          maxDepth * (scanCompMembers g.functions.toArray cert.compOf bFinal pFinal c
          (cert.comps.getD c []) 0 0 []).2.1 :=
        Nat.mul_le_mul_right _ hkLe
      omega

/-- General multi-frame call-stack soundness theorem (order-independent, SCC-based):
if `analyzeCallGraph g entry = .ok report`, then every valid dynamic `CallStack` rooted at `entry`
whose contiguous in-SCC runs obey OD82 per-component recursion bounds (`CallStack.RespectsRecursion`)
uses at most `report.boundBytes` bytes. -/
theorem analyzeCallGraph_sound {g : CallGraph} {entry : FnId} {report : StackBoundReport}
    (hAnalyze : analyzeCallGraph g entry = .ok report)
    {cs : CallStack} (hRoot : cs.root = entry)
    (hValid : cs.Valid g) (hRec : cs.RespectsRecursion g) :
    cs.totalBytes ≤ report.boundBytes := by
  unfold analyzeCallGraph at hAnalyze
  cases hDup : g.duplicateId? with
  | some dup => simp [hDup] at hAnalyze
  | none =>
    simp only [hDup] at hAnalyze
    have hNodup := duplicateId?_none_nodup hDup
    cases hEnt : findFnIdx g.functions.toArray entry with
    | none => simp [hEnt] at hAnalyze
    | some entryIdx =>
      simp only [hEnt] at hAnalyze
      cases hBuild : buildCondensation g.functions.toArray entryIdx with
      | error e => simp [hBuild] at hAnalyze
      | ok cert =>
        simp only [hBuild] at hAnalyze
        cases hCert : certValid g.functions.toArray entry cert with
        | false => simp [hCert] at hAnalyze
        | true =>
          simp only [hCert, ↓reduceIte] at hAnalyze
          have hf := certValid_facts hCert
          cases hEval : evalComps g.functions.toArray cert 0 cert.comps.size #[] #[] with
          | error e => simp [hEval] at hAnalyze
          | ok res =>
            rcases res with ⟨bFinal, pFinal⟩
            simp only [hEval, Except.ok.injEq] at hAnalyze
            subst hAnalyze
            obtain ⟨fnE, hGetE, hIdE⟩ := hf.entry_id
            exact comp_bound_sound hNodup hf hEval cert.entryComp hf.entryComp_lt
              cs cert.entryIdx fnE hValid hRec hGetE (hIdE.trans hRoot.symm) hf.entry_comp

/-- Backend-parametric soundness corollary: if `analyzeWithSource source skeleton entry = .ok report`,
then for the instantiated call graph `g`, every valid recursion-respecting `CallStack` rooted at
`entry` uses at most `report.boundBytes` bytes. -/
theorem analyzeWithSource_sound {Fn : Type} {source : FrameSizeSource Fn}
    {skeleton : CallGraphSkeleton Fn} {entry : FnId} {report : StackBoundReport}
    (hAnalyze : analyzeWithSource source skeleton entry = .ok report) :
    ∃ g, instantiateCallGraph source skeleton = .ok g ∧
      ∀ cs : CallStack, cs.root = entry → cs.Valid g → cs.RespectsRecursion g →
        cs.totalBytes ≤ report.boundBytes := by
  unfold analyzeWithSource at hAnalyze
  cases hInst : instantiateCallGraph source skeleton with
  | error e => simp [hInst] at hAnalyze
  | ok g =>
    simp only [hInst] at hAnalyze
    cases hGraph : analyzeCallGraph g entry with
    | error e => simp [hGraph] at hAnalyze
    | ok raw =>
      simp only [hGraph, Except.ok.injEq] at hAnalyze
      subst hAnalyze
      exact ⟨g, rfl, fun cs hRoot hValid hRec => analyzeCallGraph_sound hGraph hRoot hValid hRec⟩

/-- Closed-form specialization for a single leaf function (e.g. Slice 0 `concrete_body`):
`analyzeCallGraph ⟨[fn]⟩ fn.id = .ok ⟨fn.id, fn.frameBytes, []⟩`. -/
theorem analyzeCallGraph_singleton_leaf (fn : FunctionSummary) (hNoCalls : fn.calls = []) :
    analyzeCallGraph ⟨[fn]⟩ fn.id = .ok ⟨fn.id, fn.frameBytes, []⟩ := by
  rcases fn with ⟨id, fb, recPol, calls⟩
  dsimp only at hNoCalls
  subst hNoCalls
  simp [analyzeCallGraph, CallGraph.duplicateId?, CallGraph.duplicateId?.go,
    findFnIdx, findFnIdx.go, buildCondensation, buildCompMeta, resolveReachable,
    resolveReachable.loop, resolveNodeCalls, resolveNodeCalls.go, tarjanLoop, popSCC,
    assignCompOf, assignCompOf.go, assignCompOf.markComp, canonicalizeComps,
    canonicalizeComps.go, buildRevInCompAdj, buildRevInCompAdj.go,
    buildRevInCompAdj.addEdges, certValid, checkNodeEdges, checkNodeSpanning,
    evalComps, evalOneComp, scanCompMembers, scanNodeCalls]

/-! ## 4. Project Policy Enforcement (`ConcreteSpec.Project.MaxStackBytesAccepted@1`) -/

/-- Registered policy rule ID for `[policy] max-stack-bytes` enforcement
(`ConcreteSpec.Project.MaxStackBytesAccepted@1`, Amendment 2026-12-06). -/
def stackPolicyRule : RuleId := maxStackBytesPolicyRule

/-- Registered rule witness in `ConcreteSpec.Core.registeredRules`. -/
def registeredStackPolicyRule : RegisteredRule :=
  ⟨stackPolicyRule, by decide⟩

theorem validateRule_stackPolicyRule :
    validateRule stackPolicyRule = some registeredStackPolicyRule := by
  decide

/-- Project a stack-bound analysis outcome into `ConcreteSpec.Project.Evidence Nat`. -/
def analysisEvidence : Except StackBoundError StackBoundReport → Evidence Nat
  | .ok report => .established report.boundBytes report.premises .function
  | .error _ => .unknown .function

/-- Build a `FunctionFacts` record whose stack-byte evidence comes from `analysis`, leaving
unrelated policy dimensions explicitly `.unknown` (fail-closed if queried). -/
def stackOnlyFacts (entry : FnId) (analysis : Except StackBoundError StackBoundReport) :
    FunctionFacts where
  name := entry
  allocates := .unknown .function
  blocks := .unknown .function
  callsForeign := .unknown .function
  terminates := .unknown .function
  stackBytes := analysisEvidence analysis

/-- Refusal produced when stack-budget enforcement fails (analysis failure, bound exceeding
`maxStackBytes`, or an unaccepted premise). Always cites `MaxStackBytesAccepted@1`. -/
structure StackBudgetRefusal where
  policy : PolicyRefusal
  boundBytes : Option Nat
  analysisError : Option StackBoundError
  deriving DecidableEq, Repr

def StackBudgetRefusal.ruleId (_ : StackBudgetRefusal) : RuleId := stackPolicyRule

def StackBudgetRefusal.registeredRule (_ : StackBudgetRefusal) : RegisteredRule :=
  registeredStackPolicyRule

/-- Accepted stack-budget certificate carrying the verified bound, configured budget, and
propagated premise set. -/
structure StackBudgetCertificate where
  entry : FnId
  boundBytes : Nat
  limitBytes : Nat
  premises : List PremiseId
  deriving DecidableEq, Repr

/-- Enforce `[policy] max-stack-bytes` over an analysis outcome by calling the specification's
`ConcreteSpec.Project.checkClause` directly (single source of truth). -/
def checkAnalysisBudget (entry : FnId) (maxStackBytes : Nat)
    (acceptableAssumptions : List PremiseId)
    (analysis : Except StackBoundError StackBoundReport) :
    Except StackBudgetRefusal StackBudgetCertificate :=
  let req : Requirement := ⟨.maxStackBytes maxStackBytes, acceptableAssumptions⟩
  match checkClause req (stackOnlyFacts entry analysis) with
  | .error refusal =>
    match analysis with
    | .ok report => .error ⟨refusal, some report.boundBytes, none⟩
    | .error err => .error ⟨refusal, none, some err⟩
  | .ok () =>
    match analysis with
    | .ok report => .ok ⟨entry, report.boundBytes, maxStackBytes, report.premises⟩
    | .error err =>
      .error ⟨⟨entry, .maxStackBytes maxStackBytes, .function, .unknown⟩, none, some err⟩

/-- Enforce `[policy] max-stack-bytes` on a `CallGraph`. -/
def checkStackBudget (g : CallGraph) (entry : FnId) (maxStackBytes : Nat)
    (acceptableAssumptions : List PremiseId := []) :
    Except StackBudgetRefusal StackBudgetCertificate :=
  checkAnalysisBudget entry maxStackBytes acceptableAssumptions (analyzeCallGraph g entry)

/-- Backend-parametric policy enforcement over a `CallGraphSkeleton` and a `FrameSizeSource`. -/
def checkBudgetWithSource {Fn : Type} (source : FrameSizeSource Fn)
    (skeleton : CallGraphSkeleton Fn) (entry : FnId) (maxStackBytes : Nat)
    (acceptableAssumptions : List PremiseId := []) :
    Except StackBudgetRefusal StackBudgetCertificate :=
  checkAnalysisBudget entry maxStackBytes acceptableAssumptions
    (analyzeWithSource source skeleton entry)

theorem checkAnalysisBudget_isOk_iff (entry : FnId) (maxStackBytes : Nat)
    (acceptableAssumptions : List PremiseId)
    (analysis : Except StackBoundError StackBoundReport) :
    (checkAnalysisBudget entry maxStackBytes acceptableAssumptions analysis).isOk = true ↔
      MaxStackBytesAccepted (maxStackBytes, acceptableAssumptions, stackOnlyFacts entry analysis) := by
  rw [← checkClause_maxStackBytes_correct]
  unfold checkAnalysisBudget
  cases analysis with
  | error err =>
    simp [checkClause, stackOnlyFacts, analysisEvidence]
    rfl
  | ok report =>
    cases hCheck : checkClause ⟨.maxStackBytes maxStackBytes, acceptableAssumptions⟩
        (stackOnlyFacts entry (.ok report)) <;> simp [hCheck, Except.isOk, Except.toBool]

theorem checkAnalysisBudget_ok {entry : FnId} {maxStackBytes : Nat}
    {acceptableAssumptions : List PremiseId}
    {analysis : Except StackBoundError StackBoundReport} {cert : StackBudgetCertificate}
    (h : checkAnalysisBudget entry maxStackBytes acceptableAssumptions analysis = .ok cert) :
    ∃ report, analysis = .ok report ∧
      cert = ⟨entry, report.boundBytes, maxStackBytes, report.premises⟩ ∧
      cert.boundBytes ≤ maxStackBytes ∧
      (∀ p ∈ cert.premises, p ∈ acceptableAssumptions) ∧
      MaxStackBytesAccepted (maxStackBytes, acceptableAssumptions, stackOnlyFacts entry analysis) := by
  have hAcc : MaxStackBytesAccepted
      (maxStackBytes, acceptableAssumptions, stackOnlyFacts entry analysis) :=
    (checkAnalysisBudget_isOk_iff entry maxStackBytes acceptableAssumptions analysis).mp
      (by simp [h, Except.isOk, Except.toBool])
  unfold checkAnalysisBudget at h
  cases hCheck : checkClause ⟨.maxStackBytes maxStackBytes, acceptableAssumptions⟩
      (stackOnlyFacts entry analysis) with
  | error refusal =>
    simp only [hCheck] at h
    cases analysis <;> cases h
  | ok u =>
    cases u
    simp only [hCheck] at h
    cases analysis with
    | error err => cases h
    | ok report =>
      cases h
      have hProps : (decide (report.boundBytes ≤ maxStackBytes) &&
          report.premises.all acceptableAssumptions.contains) = true := hAcc
      simp only [Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true, List.elem_eq_mem] at hProps
      exact ⟨report, rfl, rfl, hProps.1, hProps.2, hAcc⟩

/-- Direct specification agreement for `checkStackBudget`: acceptance matches
`ConcreteSpec.Project.MaxStackBytesAccepted` (`MaxStackBytesAccepted@1`). -/
theorem checkStackBudget_isOk_iff (g : CallGraph) (entry : FnId) (maxStackBytes : Nat)
    (acceptableAssumptions : List PremiseId := []) :
    (checkStackBudget g entry maxStackBytes acceptableAssumptions).isOk = true ↔
      MaxStackBytesAccepted
        (maxStackBytes, acceptableAssumptions, stackOnlyFacts entry (analyzeCallGraph g entry)) :=
  checkAnalysisBudget_isOk_iff entry maxStackBytes acceptableAssumptions (analyzeCallGraph g entry)

theorem checkStackBudget_spec {g : CallGraph} {entry : FnId} {maxStackBytes : Nat}
    {acceptableAssumptions : List PremiseId} {cert : StackBudgetCertificate}
    (h : checkStackBudget g entry maxStackBytes acceptableAssumptions = .ok cert) :
    ∃ report, analyzeCallGraph g entry = .ok report ∧
      cert = ⟨entry, report.boundBytes, maxStackBytes, report.premises⟩ ∧
      cert.boundBytes ≤ maxStackBytes ∧
      (∀ p ∈ cert.premises, p ∈ acceptableAssumptions) ∧
      MaxStackBytesAccepted
        (maxStackBytes, acceptableAssumptions, stackOnlyFacts entry (analyzeCallGraph g entry)) :=
  checkAnalysisBudget_ok h

/-- End-to-end call-stack policy soundness: if `checkStackBudget` accepts `g`, then every valid
OD82-recursion-respecting dynamic `CallStack` rooted at `entry` fits within `cert.boundBytes`
and within the configured `maxStackBytes` budget. -/
theorem checkStackBudget_callStack_sound {g : CallGraph} {entry : FnId} {maxStackBytes : Nat}
    {acceptableAssumptions : List PremiseId} {cert : StackBudgetCertificate}
    (h : checkStackBudget g entry maxStackBytes acceptableAssumptions = .ok cert)
    {cs : CallStack} (hRoot : cs.root = entry)
    (hValid : cs.Valid g) (hRec : cs.RespectsRecursion g) :
    cs.totalBytes ≤ cert.boundBytes ∧ cert.boundBytes ≤ maxStackBytes := by
  obtain ⟨report, hAnalyze, hCertEq, hBoundLe, _, _⟩ := checkStackBudget_spec h
  have hStack := analyzeCallGraph_sound hAnalyze hRoot hValid hRec
  rw [hCertEq] at hBoundLe ⊢
  exact ⟨hStack, hBoundLe⟩

/-- Backend-parametric policy soundness: if `checkBudgetWithSource` accepts `skeleton`, then for
the instantiated call graph `g`, every valid recursion-respecting `CallStack` fits within
`cert.boundBytes ≤ maxStackBytes` and satisfies `MaxStackBytesAccepted@1`. -/
theorem checkBudgetWithSource_sound {Fn : Type} {source : FrameSizeSource Fn}
    {skeleton : CallGraphSkeleton Fn} {entry : FnId} {maxStackBytes : Nat}
    {acceptableAssumptions : List PremiseId} {cert : StackBudgetCertificate}
    (h : checkBudgetWithSource source skeleton entry maxStackBytes acceptableAssumptions = .ok cert) :
    MaxStackBytesAccepted
      (maxStackBytes, acceptableAssumptions,
        stackOnlyFacts entry (analyzeWithSource source skeleton entry)) ∧
    cert.boundBytes ≤ maxStackBytes ∧
    ∃ g, instantiateCallGraph source skeleton = .ok g ∧
      ∀ cs : CallStack, cs.root = entry → cs.Valid g → cs.RespectsRecursion g →
        cs.totalBytes ≤ cert.boundBytes := by
  obtain ⟨report, hAnalyze, hCertEq, hBoundLe, _, hAcc⟩ := checkAnalysisBudget_ok h
  obtain ⟨g, hInst, hSound⟩ := analyzeWithSource_sound hAnalyze
  refine ⟨hAcc, hBoundLe, g, hInst, ?_⟩
  rw [hCertEq]
  exact hSound

end Concrete.Backend.StackBound

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analyzeCallGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analyzeWithSource.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.checkAnalysisBudget.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.checkStackBudget.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.checkBudgetWithSource.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.stackOnlyFacts.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analysisEvidence.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.stackPolicyRule.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.registeredStackPolicyRule.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.StackBudgetRefusal.ruleId.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.StackBudgetRefusal.registeredRule.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.unavailableFrameSource.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.instantiateCallGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.appendUniquePremises.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.appendUniquePremises.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.appendUniquePremises.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallGraph.lookup.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.Valid.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.Valid.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.Valid.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.Valid.eq_def
