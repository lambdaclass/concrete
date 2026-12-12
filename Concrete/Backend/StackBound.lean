import ConcreteSpec.Spec.ProjectPolicy
import ConcreteSpec.Spec.Rules

/-!
# Static Stack-Bound Analyzer (Round 3: Hash Callee Index, Honest Scope, SCC Condensation)

## Design

Concrete follows the owner rules of **no hidden traps** and **compile-time bounded execution**
(SPARK style): a program's worst-case stack demand must be statically bounded and checked against
the project's `[policy] max-stack-bytes` budget (default `8 MiB`,
`Driver.productionImageStackBytes`; Amendment 2026-12-06, ROADMAP R-0575, R-0581, R-0508,
R-0754, R-0505, R-0704) once the bound is derived from each backend's final linked binary.

### 1. Frame sizes are backend-parametric; interim ruling on enforcement (2026-12-09)

Per Amendment 2026-12-06 item 3 and ROADMAP R-0581 / R-0754, stack bytes are **never** derived
from BIR virtual slot counts, and the final admitted stack bound on **both LLVM and LCB** must
come from each backend's final linked binary (covering Concrete-owned `main`, `concrete_body`,
`concrete_rt_write_all`, and external-call entry depths), decoded in Lean without Python or Bash
in the installed CLI path.

To keep the call-graph analyzer, SCC condensation, soundness theorem, and policy comparison shared
across all backends, this module is parameterized over a `FrameSizeSource Fn` supplying
per-function `frameBytes : Fn → Option Nat` (failing closed with `.missingFrameSize` on `none`),
direct ABI `callOverhead : Fn → FnId → Nat`, foreign ABI `foreignCallOverhead : Fn → String → Nat`,
and any `sourcePremises : List PremiseId`:

* **`lcbPlanFrameSource`** (in `Concrete.Backend.StackBound.Slice0Check`): uses LCB's verified
  pre-emission frame planner `LeanCompilerBackend.Verified.planFrame f`
  (`((8 * (f.valueWidths.size + phiCapacity f) + 15) / 16) * 16`, 16-byte aligned, capped at
  `4080` bytes). This is an **internal LCB `concrete_body` body-frame fact** at the pre-emission
  `StackMIR` / `TypedA64` boundary (excluding return address, saved frame pointer, `main`,
  `concrete_rt_write_all`, startup, and libc).
* **Interim Coordinator Ruling (2026-12-09, `docs/decisions.md#amendment-2026-12-06-stack-budget`)**:
  Until the final linked binary bound is decoded on both LLVM and LCB (needs the ELF reader on
  `wip/image-checker-m1`, R-0754):
  - the compiler does **not** report a `[policy] max-stack-bytes` budget as accepted or enforced
    on either backend;
  - `lcbPlanFrameSource` is kept strictly as an internal body-frame fact, never compared against
    the user's `[policy] max-stack-bytes` budget as if it were the linked image's stack;
  - `concrete facts` and the driver facts helpers report `[policy] max-stack-bytes` as
    `notEstablished` for **both** LLVM and LCB;
  - `P_image_stack` (`ImageStackAdequate` / `LaunchReady`) remains anchored to the target
    profile's fixed 8 MiB OS-provisioning allowance (`Driver.productionImageStackBytes`) and is
    **never** instantiated with the user's `[policy] max-stack-bytes` budget.

### 2. SCC call-graph analysis and OD82 one-measure-per-component recursion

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
    `boundBytes = none`; otherwise adds `callOverheadBytes + bytes` and records `premise`).

Per OD82 (`docs/decisions.md` bounded execution, ROADMAP Slice 5: "one function `#[variant]` or
permission per recursive component"):
1. `analyzeCallGraph g entry` builds a single `FnId → Nat` bucketed hash index (`buildFnIndex`,
   load factor `≤ 0.5`) checking duplicates in one pass, runs iterative Tarjan's algorithm over
   the subgraph reachable from `entry`, bucket-collects each strongly connected component's
   members in canonical `g.functions` index order, builds forward and backward spanning trees
   inside each multi-node SCC with shared visited arrays, and validates the condensation
   certificate with `certValid`'s checks (`certHeaderOk`, then `certOperandsOk`, then
   `certWalkOk`) against that same index, each in `O(|V| + |E|)` steps (see "Cost" below).
   Validation proves exact SCC equivalence (`compOf u = compOf v ↔ SameSCC u v`)
   and topological ordering (`u → v` implies `compOf v ≤ compOf u`, strictly `<` for acyclic
   singletons).

   Cost. This is an accounting argument, not a Lean theorem, and no control checks it.
   - Input size. `N` is the total size of the input: the bytes of every identifier occurrence in
     the graph (function identifiers, direct callee identifiers, premise identifiers, `entry`);
     the bit length, counted as at least 1, of every number in it (`frameBytes`, call overheads,
     foreign `boundBytes`, declared `maxDepth`); for `certValid` run on a supplied certificate,
     the bit length of every number in that certificate (component members, `entryIdx`,
     `entryComp`, depths and parents); for `analyzeWithSource`, the identifiers of
     `source.sourcePremises` and the numbers the `source` callbacks return; and one for each
     function, call site, premise occurrence and certificate entry. So `|V| + |E| ≤ N`.
     The `FnIndex` is counted too: none of these functions takes one as input. Each builds it
     from the function array it validates (`buildFnIndex`; `certValid` takes no index), so it
     holds exactly the `|V|` identifiers of that array, at most `|V|` per chain, in
     `indexBucketCount |V| ≤ 4|V| + 1` buckets, all already counted in `N`.
   - Steps. `analyzeCallGraph`, `certValid` and `analyzeWithSource` each take `O(N)` steps: one
     step is one identifier hash, one `FnIndex` or `dedupPremises` lookup or insertion, one
     comparison of an identifier with another, or one arithmetic, comparison or array operation.
     Every function above is a pass of `O(|V| + |E|)` steps over the graph or the certificate,
     except the two `dedupPremises` calls (one insertion per premise occurrence) and the operand
     and member checks on a supplied certificate (one step per certificate entry).
   - Worst-case time, guaranteed: `O(N^2)` for `analyzeCallGraph`, `certValid` and
     `analyzeWithSource`, the latter plus `T_src`, the total time of the `source.frameBytes`,
     `source.callOverhead` and `source.foreignCallOverhead` calls, which this module does not bound
     (`instantiateCallGraph` makes one call per function and per call site). Each step costs
     `O(N)`:
     * a lookup or insertion hashes one identifier occurrence and compares it with every entry of
       one chain. `hashFnId` and `hashPremiseId` are deterministic and unseeded (FNV-1a), so
       identifiers chosen to collide put every function in one `FnIndex` chain and every premise
       in one `dedupPremises` chain, in either of the two `dedupPremises` calls. A chain holds
       distinct identifiers, and comparing two identifiers costs at most their byte length plus
       a constant, so one chain scan costs `O(N)` even then;
     * every number `evalComps` computes is a sum, along one path of at most `|V|` components, of
       terms `maxDepth * maxInEdge + edge cost`, so its bit length is `O(N)`, and an addition,
       maximum or comparison costs `O(N)`. The multiplications, one per recursive component,
       together cost `O(N^2)`: each `maxInEdge` has `O(N)` bits and each `maxDepth` is a distinct
       input number counted in `N`;
     * in `certValid` on a supplied certificate, `certHeaderOk` compares `comps.size` and the array
       sizes with `|V|` and the entry identifier with `entry` (`O(N)`), `certOperandsOk` compares
       each depth and parent with `|V|` (each comparison costs at most the number's bit length), and
       every other certificate number is compared with `|V|` or `comps.size` before use, so all
       later arithmetic and ordering is on numbers `< |V|`: `certWalkOk` runs only after both
       checks accept (`certValid_guard_order`, next to `certValid`). `markCompMembers` stops at
       the first out-of-range or repeated member, so at most `|V| + 1` member entries are read.
       `huge_depths_refused_by_operands` in the controls file refuses a producer certificate whose
       depths are shifted by `2^1000000`;
     * array operations on indices and counters below `N + 4`, and an array copy of `O(N)`
       entries if an update is not in place, cost `O(N)`.
   - Expected time, not guaranteed: when every chain scanned has `O(1)` entries and every
     identifier and graph number has bounded size, the steps above cost `O(1)` each and the time
     is `O(N)`, which is `O(|V| + |E|)` plus the premise count. The tables have load factor
     `≤ 0.5`, but the hash is unseeded, so short chains are not a guarantee for any input: they
     are checked by a control, not proved, only for the identifiers of the 4,000-function chain
     graph (longest `FnIndex` chain `≤ 12`).
   Collisions affect only time, never the verdict, the bound, or the premise set: the proofs do
   not depend on bucket placement.
   What is proved about premises: `analyzeCallGraph_premises_complete` (every premise of a
   modelled foreign call site reachable from `entry`, `ReachableForeignPremise`, is in the
   report), `analyzeCallGraph_premises_declared` (every reported premise is on a modelled foreign
   call site of some function of `g`), `analyzeWithSource_premises_complete`, `mem_dedupPremises`,
   and the policy consequences `checkStackBudget_premises_accepted`,
   `checkStackBudget_refuses_unaccepted_premise`, `checkStackBudget_callStack_sound` and
   `checkBudgetWithSource_sound`. Not proved, checked by `premise_collection_exact` in the controls
   file: that every reported premise is on a site reachable from `entry` (the report collects over
   the certificate's components; the producer only puts reachable functions there, but
   `certValid` does not check that every component is reachable, so an over-approximation could
   only add refusals), and that the report has no duplicates.
   Finding (2026-12-10 review): the earlier wall-clock growth control was removed rather than kept
   as a timing assertion. A deterministic replacement would count the analyzer's own steps, which
   needs a counter threaded through every loop above, including the proof-bearing `buildFnIndex`,
   `certValid` and `evalComps`; that changes the algorithm's code and is not done here. The
   controls check results at scale (4,000 functions, 4,000 premises), not running time.
2. `evalComps` folds the condensation DAG bottom-up in `O(|V| + |E|)` steps (see "Cost"),
   computing each node and component **once** (avoiding exponential blowup on diamond chains);
   it computes bounds only, never premises:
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
   entering a mutual recursion cycle `a ↔ b` at `a` or at `b` yields the same verdict and the same
   component bound, and a wrapper entering it at either member, in either order, gets that
   component bound plus its own frame and call overhead (in the controls' `mutualOrderGraph`:
   `272` bytes from `a` or `b`, `304 = 16 + 16 + 272` from each of the four wrappers).

### 3. Policy comparison and registered Rule ID (`ConcreteSpec.Project.ClauseAccepted@1`)

`checkStackBudget` projects the analysis outcome into `ConcreteSpec.Project.FunctionFacts`
(`stackOnlyFacts`) and calls the specification's `ConcreteSpec.Project.checkClause` directly
(one implementation, no duplicate checker). Acceptance and refusal correspond directly to
`ConcreteSpec.Project.ClauseAccepted@1` (`clauseRule`, specialized to `Clause.maxStackBytes`,
registered in `ConcreteSpec.Core.registeredRules`). Manifest decoding for
`[policy] max-stack-bytes` cites the sole `MaxStackBytesAccepted@1` rule,
`ConcreteSpec.Project.Manifest.MaxStackBytesAccepted@1`, on invalid TOML values (`MANIFEST-VALUE`).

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
* **Slice 0 LCB body-frame machine instantiation (`Concrete.Backend.StackBound.Slice0`)**:
  `slice0_body_frame_sound_lcb_machine` proves against `LeanCompilerBackend.Verified.Machine.stepMIR`
  and `Machine.stepAssembly` on `compileFunction (LCBJob.lcbFunctionJob f) = .ok artifact` that
  `artifact.code.stackMIR.layout = planFrame f`, `artifact.code.assembly.frameBytes = report.boundBytes`,
  16-byte alignment, the 4080-byte LCB frame cap, non-wraparound `Machine.initial` entry-state
  arithmetic (`report.boundBytes ≤ entrySP < 2^64` — purely arithmetic, **not** OS stack
  provisioning), step invariants (`stackDepth ≤ report.boundBytes`, `Machine.address` containment,
  return restoration), and 1-step exact attainment (`mir_exact`, `asm_exact`). This theorem is
  strictly about the internal LCB `concrete_body` body frame bytes (excluding return address,
  saved frame pointer, `main`, `concrete_rt_write_all`, startup, and libc), not about any
  user-configured `[policy] max-stack-bytes` budget.
  Note the strength caveat: `Machine.enter`/`leave` and `Machine.address` already guard `sp` and
  frame accesses on non-stuck `Machine.Steps`. Carrying a bound from LCB's abstract machine
  to real hardware relies explicitly on:
  1. **LCB's no-stuck obligation** (proving stuck `Machine` transitions are unreachable for
     admitted jobs — an open LCB C01 obligation);
  2. **Assembly-to-bytes and linking refinement** (`P_lcb_native` / `P_lcb_compatibility`,
     `P_assembler`, `P_linker`, `P_image_decode`, `P_loader`, `P_isa`);
  3. **Final linked binary decoding, runtime wrapper, and OS stack provisioning** (`P_rt`,
     `P_image_stack`, `P_launch`; R-0754, R-0505, R-0584, R-0621, R-0704).
-/

namespace Concrete.Backend.StackBound

open ConcreteSpec.Core (FnId PremiseId RuleId RegisteredRule registeredRules validateRule)
open ConcreteSpec.Project (Clause Evidence FunctionFacts PolicyRefusal Requirement
  ClauseAccepted clauseRule checkClause checkClause_correct)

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

/-- Look up a function summary by `FnId` (specification-level linear reference lookup). -/
def CallGraph.lookup (g : CallGraph) (id : FnId) : Option FunctionSummary :=
  g.functions.find? (fun fn => fn.id == id)

/-- Provenance of per-function frame sizes and ABI call-edge overheads. -/
inductive FrameSourceKind where
  /-- Internal LCB pre-emission body-frame planner (`LeanCompilerBackend.Verified.planFrame`),
  covering `concrete_body` body frame bytes only (excludes return address, saved frame pointer,
  `main`, `concrete_rt_write_all`, startup, and libc). -/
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
  foreignCallOverhead : Fn → String → Nat := fun _ _ => 0
  sourcePremises : List PremiseId := []

/-- Fail-closed placeholder source for a backend whose final-binary frame decoder is not yet
connected (both LCB and LLVM whole-image bounds prior to R-0754). Never substitutes BIR slot
counts (R-0581) or LCB body-frame counts. -/
def unavailableFrameSource {Fn : Type} (backend : String) : FrameSizeSource Fn where
  kind := .finalLinkedBinary backend
  frameBytes := fun _ => none
  callOverhead := fun _ _ => 0
  foreignCallOverhead := fun _ _ => 0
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

/-- Materialize a `CallGraph` from a backend-independent skeleton and a `FrameSizeSource` with
one `source` call per function and per call site and `O(|V| + |E|)` other steps, failing closed if any function's frame size is unavailable. -/
def instantiateCallGraph {Fn : Type} (source : FrameSizeSource Fn)
    (skeleton : CallGraphSkeleton Fn) : Except StackBoundError CallGraph :=
  let rec go : List (FunctionSkeleton Fn) → List FunctionSummary →
      Except StackBoundError CallGraph
    | [], revAcc => .ok { functions := revAcc.reverse }
    | node :: rest, revAcc =>
      match source.frameBytes node.payload with
      | none => .error (.missingFrameSize node.id)
      | some fb =>
        let calls := node.calls.map fun
          | .direct callee => .direct callee (source.callOverhead node.payload callee)
          | .indirect => .indirect
          | .foreign sym bound => .foreign sym (source.foreignCallOverhead node.payload sym) bound
        go rest ({ id := node.id, frameBytes := fb, recursion := node.recursion, calls } :: revAcc)
  go skeleton.functions []

/-! ## 2. Callee Index, SCC Condensation, Certificate Validation, and DP

Counts below are in steps (module header, "Cost"): a hash lookup is one step however long its
chain. The guaranteed time bound is the header's `O(N^2)`; linear time is the expected case only. -/

/-- Pure-Lean FNV-1a 64-bit hash over UTF-8 bytes (reducible in both kernel and runtime). -/
def hashStr (init : UInt64) (s : String) : UInt64 :=
  s.toUTF8.data.foldl (fun h b => (h ^^^ b.toUInt64) * 1099511628211) init

private def hashNameList (init : UInt64) : List ConcreteSpec.Name → UInt64
  | [] => init
  | x :: xs => hashNameList (hashStr (init * 1099511628211 ^^^ 0x9e3779b97f4a7c15) x.text) xs

/-- Hash a module-qualified item (local name, package identity, module path) from `init`. -/
private def hashQualified (init : UInt64) (module : ConcreteSpec.Core.ModuleId) (name : ConcreteSpec.Name) : UInt64 :=
  let h1 := hashStr init name.text
  let h2 := hashStr (h1 * 1099511628211 ^^^ 0x9e3779b97f4a7c15) module.package.name.text
  let h3 := hashStr (h2 * 1099511628211 ^^^ 0x9e3779b97f4a7c15) module.package.version.token.text
  hashNameList h3 module.path

/-- Structural 64-bit hash of a `FnId` covering local name, package identity, and module path. -/
def hashFnId (id : FnId) : UInt64 :=
  hashQualified 14695981039346656037 id.module id.name

/-- Fold one constructor tag into a hash. -/
private def hashTag (h : UInt64) (tag : Nat) : UInt64 :=
  (h ^^^ tag.toUInt64) * 1099511628211

/-- Fold one function-relative key segment (construct kind, segment-name variant and payload). -/
private def hashKeySegment (h : UInt64) (seg : ConcreteSpec.Core.KeySegment) : UInt64 :=
  let h := hashTag h seg.kind.ctorIdx
  match seg.name with
  | .named n => hashStr (hashTag h 0) n.text
  | .pinned l => hashStr (hashTag h 1) l.text
  | .ordinal k => hashTag (hashTag h 2) k

/-- Structural 64-bit hash of a `PremiseId` covering its kind and every field of its scope:
package identity and package-relative key, or the stable key's owner and full relative path. -/
def hashPremiseId (p : PremiseId) : UInt64 :=
  let h := hashTag 14695981039346656037 p.kind.ctorIdx
  match p.scope with
  | .package pkg rel =>
    let h := hashStr (hashTag h 0) pkg.name.text
    let h := hashStr (h * 1099511628211 ^^^ 0x9e3779b97f4a7c15) pkg.version.token.text
    hashStr (h * 1099511628211 ^^^ 0x9e3779b97f4a7c15) rel.token.text
  | .function key =>
    let h := hashTag h 1
    let h := match key.owner with
      | .function f => hashQualified (hashTag h 0) f.module f.name
      | .declaration d => hashQualified (hashTag h 1) d.module d.name
      | .constant c => hashQualified (hashTag h 2) c.module c.name
    key.relative.path.foldl hashKeySegment h

/-- Bucket table capacity: `1` for `n ≤ 1` (so singleton bucket index simplifies immediately via
`Nat.mod_one`), and the smallest power of two `≥ 2 * n` (at least `8`) for `n ≥ 2` (load factor
`≤ 0.5`). -/
def indexBucketCount (n : Nat) : Nat :=
  if n ≤ 1 then 1
  else
    let target := 2 * n
    let rec go (p fuel : Nat) : Nat :=
      match fuel with
      | 0 => p
      | fuel' + 1 => if p ≥ target then p else go (p * 2) fuel'
    go 8 64

private theorem indexBucketCount_pos (n : Nat) : 0 < indexBucketCount n := by
  unfold indexBucketCount
  split
  · omega
  · have hGo : ∀ p fuel, 0 < p → 0 < indexBucketCount.go (2 * n) p fuel := by
      intro p fuel
      induction fuel generalizing p with
      | zero => intro hp; exact hp
      | succ fuel' ih =>
        intro hp
        unfold indexBucketCount.go
        split
        · exact hp
        · exact ih (p * 2) (by omega)
    exact hGo 8 64 (by omega)

/-- Prebuilt `FnId → Nat` bucketed hash index (load factor `≤ 0.5`). A lookup scans one chain:
at most `|V|` entries; expected `O(1)` entries, not guaranteed (the hash is unseeded). -/
structure FnIndex where
  buckets : Array (List (FnId × Nat))
  hPos : 0 < buckets.size

/-- Bucket slot for `id` in a table of capacity `cap`. -/
def FnIndex.bucketOf (cap : Nat) (id : FnId) : Nat :=
  (hashFnId id).toNat % cap

/-- Scan a single hash bucket chain for `id`, checking local `name` before full `FnId`. -/
def FnIndex.findInChain (id : FnId) : List (FnId × Nat) → Option Nat
  | [] => none
  | (k, v) :: rest =>
    if k.name == id.name && k == id then some v
    else findInChain id rest

/-- Look up `id` in `idx`: one hash of `id` and one chain scan (see `FnIndex`). -/
def FnIndex.lookup (idx : FnIndex) (id : FnId) : Option Nat :=
  let b := FnIndex.bucketOf idx.buckets.size id
  have hb : b < idx.buckets.size := Nat.mod_lt _ idx.hPos
  FnIndex.findInChain id idx.buckets[b]

/-- Build `FnIndex` over `fns` in one pass of `|V|` insertions, failing closed with `.error dup` on the first duplicate `FnId`. -/
def buildFnIndex (fns : Array FunctionSummary) : Except FnId FnIndex :=
  let cap := indexBucketCount fns.size
  let hCap : 0 < cap := indexBucketCount_pos fns.size
  let rec go (i fuel : Nat) (buckets : Array (List (FnId × Nat)))
      (hSz : buckets.size = cap) : Except FnId FnIndex :=
    match fuel with
    | 0 => .ok ⟨buckets, hSz ▸ hCap⟩
    | fuel' + 1 =>
      match fns[i]? with
      | none => .ok ⟨buckets, hSz ▸ hCap⟩
      | some fn =>
        let b := FnIndex.bucketOf cap fn.id
        have hb : b < buckets.size := hSz ▸ Nat.mod_lt _ hCap
        let chain := buckets[b]
        match FnIndex.findInChain fn.id chain with
        | some _ => .error fn.id
        | none =>
          let buckets' := buckets.set b ((fn.id, i) :: chain) hb
          have hSz' : buckets'.size = cap := by
            rw [Array.size_set]; exact hSz
          go (i + 1) fuel' buckets' hSz'
  go 0 fns.size (Array.replicate cap []) Array.size_replicate

/-- Return the first duplicate `FnId` in `g.functions`, if any (one `buildFnIndex`). -/
def CallGraph.duplicateId? (g : CallGraph) : Option FnId :=
  match buildFnIndex g.functions.toArray with
  | .error dup => some dup
  | .ok _ => none

/-- Deduplicate `ps`, keeping first occurrences in order, against a bucketed hash set of
`indexBucketCount ps.length` chains (load factor `≤ 0.5`): one hash and one chain scan per
element. A chain holds at most the `d` distinct premises seen so far; expected `O(1)` of them,
not guaranteed (the hash is unseeded; see the module header, "Cost"). -/
def dedupPremises (ps : List PremiseId) : List PremiseId :=
  let cap := indexBucketCount ps.length
  let rec go : List PremiseId → Array (List PremiseId) → List PremiseId → List PremiseId
    | [], _, revAcc => revAcc.reverse
    | p :: rest, seen, revAcc =>
      let b := (hashPremiseId p).toNat % cap
      let chain := seen.getD b []
      if chain.contains p then go rest seen revAcc
      else go rest (seen.set! b (p :: chain)) (p :: revAcc)
  go ps (Array.replicate cap []) []

/-- Check outgoing call sites of reachable node `idx` and resolve direct callees via `fnIdx`
(one lookup per direct call site). -/
private def resolveNodeCalls (fns : Array FunctionSummary) (fnIdx : FnIndex) (idx : Nat) :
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
        match fnIdx.lookup callee with
        | none => .error (.unresolvedCallee (some fn.id) callee)
        | some j => go rest (j :: acc)
    go fn.calls []

/-- Build resolved adjacency lists for nodes reachable from `entryIdx` in `O(|V| + |E|)` steps,
failing closed on unresolved callees, indirect calls, or
unmodelled foreign calls. -/
private def resolveReachable (fns : Array FunctionSummary) (fnIdx : FnIndex) (entryIdx : Nat) :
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
        match resolveNodeCalls fns fnIdx u with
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

/-- Pop one SCC rooted at `root` from Tarjan's stack in O(|comp|) time. -/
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
topological order (sinks first, `entry`'s component last). Passes `popFuel = adj.size + 1` to
`popSCC` (never calling `List.length` on `sccStack`) so chain unwinding stays linear. -/
private def tarjanLoop (adj : Array (List Nat)) (popFuel : Nat) :
    Nat → TarjanState → TarjanState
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
        tarjanLoop adj popFuel fuel st'
      | some dv =>
        if st.onStack.getD v false then
          let lu := min (st.low.getD u 0) dv
          let st' := { st with low := st.low.set! u lu, dfsStack := (u, rest) :: frames }
          tarjanLoop adj popFuel fuel st'
        else
          tarjanLoop adj popFuel fuel { st with dfsStack := (u, rest) :: frames }
    | (u, []) :: frames =>
      let lu := st.low.getD u 0
      let low' := match frames with
        | (p, _) :: _ => st.low.set! p (min (st.low.getD p 0) lu)
        | [] => st.low
      let du := (st.disc.getD u none).getD 0
      if lu == du then
        let (sccSt', onSt', comp) := popSCC u popFuel st.sccStack st.onStack []
        let st' :=
          { st with
            low := low'
            onStack := onSt'
            sccStack := sccSt'
            dfsStack := frames
            comps := st.comps.push comp }
        tarjanLoop adj popFuel fuel st'
      else
        tarjanLoop adj popFuel fuel { st with low := low', dfsStack := frames }

/-- Bucket-collect component member lists in canonical ascending `g.functions` index order (O(|V|)). -/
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

/-- Assign `compOf[u] = some c` for each `u ∈ comps[c]` in O(|V|) time. -/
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

/-- Fueled BFS inside one SCC `c` from root `r` along adjacency `edgeAdj`, threading a shared
`vis` array across disjoint components so multi-SCC graphs stay O(|V| + |E|). -/
private def bfsInComp (edgeAdj : Array (List Nat)) (compOf : Array (Option Nat)) (c : Nat)
    (r : Nat) (compLen : Nat) (vis : Array Bool) (depth : Array Nat)
    (parent : Array (Option Nat)) :
    Array Bool × Array Nat × Array (Option Nat) :=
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
      (dep : Array Nat) (par : Array (Option Nat)) :
      Array Bool × Array Nat × Array (Option Nat) :=
    match fuel with
    | 0 => (vis, dep, par)
    | fuel' + 1 =>
      match curr with
      | [] =>
        if nextQ.isEmpty then (vis, dep, par)
        else loop fuel' nextQ.reverse [] vis dep par
      | u :: us =>
        let du := dep.getD u 0
        let (nextQ', vis', dep', par') := expandNbrs u du (edgeAdj.getD u []) nextQ vis dep par
        loop fuel' us nextQ' vis' dep' par'
  let vis0 := vis.set! r true
  loop (2 * compLen + 2) [r] [] vis0 (depth.set! r 0) (parent.set! r none)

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

/-- Build `isCyclic` and spanning-tree arrays for components `0 .. m - 1` using shared visited
arrays (O(|V| + |E|) across all components). -/
private def buildCompMeta (adj revAdj : Array (List Nat)) (compOf : Array (Option Nat))
    (comps : Array (List Nat)) :
    Nat → Nat → Array Bool → Array Bool → Array Bool → Array Nat → Array (Option Nat) →
    Array Nat → Array (Option Nat) →
    Array Bool × Array Nat × Array (Option Nat) × Array Nat × Array (Option Nat)
  | _, 0, isCyc, _, _, fd, fp, bd, bp => (isCyc, fd, fp, bd, bp)
  | c, fuel + 1, isCyc, fVis, bVis, fd, fp, bd, bp =>
    let members := comps.getD c []
    let cyclic := members.any fun u =>
      (adj.getD u []).any fun v => compOf.getD v none == some c
    let isCyc' := isCyc.set! c cyclic
    match members with
    | r :: _ :: _ =>
      let len := members.length
      let (fVis', fd', fp') := bfsInComp adj compOf c r len fVis fd fp
      let (bVis', bd', bp') := bfsInComp revAdj compOf c r len bVis bd bp
      buildCompMeta adj revAdj compOf comps (c + 1) fuel isCyc' fVis' bVis' fd' fp' bd' bp'
    | _ =>
      buildCompMeta adj revAdj compOf comps (c + 1) fuel isCyc' fVis bVis fd fp bd bp

/-- Build the SCC condensation certificate from `entryIdx` in `O(|V| + |E|)` steps (hash-indexed
callee resolution, iterative Tarjan and shared-visited BFS). -/
def buildCondensation (fns : Array FunctionSummary) (fnIdx : FnIndex) (entryIdx : Nat) :
    Except StackBoundError CondensationCert :=
  let n := fns.size
  match resolveReachable fns fnIdx entryIdx with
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
    let finished := tarjanLoop adj (n + 1) (2 * n + edgeCount + 4) init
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
          (Array.replicate m false) (Array.replicate n false) (Array.replicate n false)
          (Array.replicate n 0) (Array.replicate n none)
          (Array.replicate n 0) (Array.replicate n none)
      .ok ({ entryIdx, entryComp, comps, compOf, isCyclic, fwdDepth, fwdParent, bwdDepth,
             bwdParent })

/-- Tail-recursive range check `∀ i < n, p i = true` in O(n) time and O(1) space. -/
def allRange (n : Nat) (p : Nat → Bool) : Bool :=
  let rec go (i fuel : Nat) : Bool :=
    match fuel with
    | 0 => true
    | fuel' + 1 => if p i then go (i + 1) fuel' else false
  go 0 n

/-- Mark every member of every component in `comps` in a single O(|V|) pass, refusing any
out-of-range or duplicated member index. -/
def markCompMembers (n : Nat) (comps : Array (List Nat)) : Option (Array Bool) :=
  let rec markList : List Nat → Array Bool → Option (Array Bool)
    | [], seen => some seen
    | u :: us, seen =>
      if u < n && !(seen.getD u false) then
        markList us (seen.set! u true)
      else none
  let rec go (c fuel : Nat) (seen : Array Bool) : Option (Array Bool) :=
    match fuel with
    | 0 => some seen
    | fuel' + 1 =>
      match comps[c]? with
      | none => none
      | some us =>
        match markList us seen with
        | none => none
        | some seen' => go (c + 1) fuel' seen'
  go 0 comps.size (Array.replicate n false)

/-- Single pass over node `u`'s outgoing call sites in component `c`: verifies every site is
valid, resolves direct callees via `fnIdx` (one lookup per edge), checks
the topological condensation order (`cv ≤ c` if cyclic, `cv < c` if acyclic), and records valid
forward and backward in-component spanning-tree edges into `fwdOk` / `bwdOk`. -/
def verifyNodeCalls (fnIdx : FnIndex) (cert : CondensationCert) (c : Nat) (cyclic : Bool)
    (u : Nat) : List CallSite → Array Bool → Array Bool → Option (Array Bool × Array Bool)
  | [], fwdOk, bwdOk => some (fwdOk, bwdOk)
  | site :: rest, fwdOk, bwdOk =>
    match site with
    | .indirect => none
    | .foreign _ _ none => none
    | .foreign _ _ (some _) => verifyNodeCalls fnIdx cert c cyclic u rest fwdOk bwdOk
    | .direct callee _ =>
      match fnIdx.lookup callee with
      | none => none
      | some v =>
        match cert.compOf[v]? with
        | some (some cv) =>
          if (if cyclic then cv ≤ c else cv < c) then
            let fwdOk' :=
              if cv == c && cert.fwdParent[v]? == some (some u) &&
                  cert.fwdDepth.getD u 0 < cert.fwdDepth.getD v 0 then
                fwdOk.set! v true
              else fwdOk
            let bwdOk' :=
              if cv == c && cert.bwdParent[u]? == some (some v) &&
                  cert.bwdDepth.getD v 0 < cert.bwdDepth.getD u 0 then
                bwdOk.set! u true
              else bwdOk
            verifyNodeCalls fnIdx cert c cyclic u rest fwdOk' bwdOk'
          else none
        | _ => none

/-- Verify every member `u` of component `c` (`u < n`, `compOf[u] = some c`, outgoing edges and
spanning-tree edge witnesses). -/
def verifyCompMembers (fns : Array FunctionSummary) (fnIdx : FnIndex) (cert : CondensationCert)
    (c : Nat) (cyclic : Bool) :
    List Nat → Array Bool → Array Bool → Option (Array Bool × Array Bool)
  | [], fwdOk, bwdOk => some (fwdOk, bwdOk)
  | u :: us, fwdOk, bwdOk =>
    if u < fns.size && cert.compOf[u]? == some (some c) then
      match fns[u]? with
      | none => none
      | some fn =>
        match verifyNodeCalls fnIdx cert c cyclic u fn.calls fwdOk bwdOk with
        | none => none
        | some (fwdOk', bwdOk') => verifyCompMembers fns fnIdx cert c cyclic us fwdOk' bwdOk'
    else none

/-- Verify all components `0 .. m - 1` in one sweep (`O(|V| + |E|)` steps),
accumulating forward and backward spanning-tree edge witnesses across all components. -/
def verifyAllComps (fns : Array FunctionSummary) (fnIdx : FnIndex) (cert : CondensationCert) :
    Nat → Nat → Array Bool → Array Bool → Option (Array Bool × Array Bool)
  | _, 0, fwdOk, bwdOk => some (fwdOk, bwdOk)
  | c, fuel + 1, fwdOk, bwdOk =>
    match cert.comps[c]? with
    | some (r :: rest) =>
      let cyclic := cert.isCyclic.getD c false
      match verifyCompMembers fns fnIdx cert c cyclic (r :: rest) fwdOk bwdOk with
      | none => none
      | some (fwdOk', bwdOk') => verifyAllComps fns fnIdx cert (c + 1) fuel fwdOk' bwdOk'
    | _ => none

/-- Shape check `certValid` runs before any walk (a fixed number of size and index comparisons
and one comparison of the entry's identifier with `entry`): at most `|V|` components (each
valid component is nonempty and member lists are disjoint, so a valid certificate never has
more), every per-node array of size `|V|`, `isCyclic` of size `comps.size`, and the entry
fields in range and naming `entry`. -/
def certHeaderOk (fns : Array FunctionSummary) (entry : FnId) (cert : CondensationCert) : Bool :=
  let n := fns.size
  let m := cert.comps.size
  m ≤ n &&
    cert.compOf.size == n &&
    cert.isCyclic.size == m &&
    cert.fwdDepth.size == n &&
    cert.fwdParent.size == n &&
    cert.bwdDepth.size == n &&
    cert.bwdParent.size == n &&
    cert.entryIdx < n &&
    cert.entryComp < m &&
    (match fns[cert.entryIdx]? with | some fn => fn.id == entry | none => false) &&
    (cert.compOf[cert.entryIdx]? == some (some cert.entryComp))

/-- Operand-range check `certValid` runs after `certHeaderOk` and before any walk: every
`fwdDepth` and `bwdDepth` entry and every `fwdParent` and `bwdParent` index is `< |V|`. The
producer's certificate meets these bounds (BFS depths inside a component are below its size and
parents are node indices). Every other certificate number is compared only against `|V|` or
`comps.size` before use (`certHeaderOk`, `markCompMembers`, the `compOf` coverage check), so
after this check every number `certValid` does arithmetic or ordering on is `< |V|`; a hostile
certificate cannot make one comparison cost more than a comparison of two values below `|V|`.
The check is `O(|V|)` comparisons, each between a certificate number and `|V|`. -/
def certOperandsOk (fns : Array FunctionSummary) (cert : CondensationCert) : Bool :=
  let n := fns.size
  let parentOk : Option Nat → Bool
    | some p => p < n
    | none => true
  allRange n fun u =>
    cert.fwdDepth.getD u 0 < n && cert.bwdDepth.getD u 0 < n &&
      parentOk (cert.fwdParent.getD u none) && parentOk (cert.bwdParent.getD u none)

/-- Certificate walk `certValid` runs after `certHeaderOk` and `certOperandsOk` (short-circuit
`&&`, so it runs only when both hold; `certValid_guard_order` pins that placement): `markCompMembers` stops at the first out-of-range or repeated member (so at most
`|V| + 1` member entries are read), every `compOf` entry must name an in-range component listing
that node, and each accepted member's calls are verified once (single-pass spanning-tree edge
verification rather than quadratic list membership or repeated adjacency scans). It resolves
direct callees through `fnIdx`, so its verdict is about `fns` only when `fnIdx` is the index
`buildFnIndex fns` returns. Private: it runs only inside `certValidAt`, which `certValid` and
`analyzeCallGraph` call with the index each builds from the same `fns`. -/
private def certWalkOk (fns : Array FunctionSummary) (fnIdx : FnIndex) (cert : CondensationCert) : Bool :=
  let n := fns.size
  let m := cert.comps.size
  match markCompMembers n cert.comps with
  | none => false
  | some seen =>
    let compOfCovered := allRange n fun u =>
      match cert.compOf[u]? with
      | some (some c) => c < m && seen.getD u false
      | _ => true
    if !compOfCovered then false
    else
      match verifyAllComps fns fnIdx cert 0 m
          (Array.replicate n false) (Array.replicate n false) with
      | none => false
      | some (fwdOk, bwdOk) =>
        allRange m fun c =>
          match cert.comps[c]? with
          | some (_ :: rest) =>
            rest.all fun u => fwdOk.getD u false && bwdOk.getD u false
          | _ => false

/-- The guarded validation against an index `buildFnIndex fns` returned: header, then operands,
then the walk. Private: `analyzeCallGraph` calls it with the index it built from the same `fns`
(one index build per analysis), and `certValid` with the index it builds itself, so no caller can
supply an index built for a different function array. -/
private def certValidAt (fns : Array FunctionSummary) (fnIdx : FnIndex) (entry : FnId)
    (cert : CondensationCert) : Bool :=
  certHeaderOk fns entry cert && certOperandsOk fns cert && certWalkOk fns fnIdx cert

/-- Validator of a `CondensationCert` against `fns` and `entry`. It takes no index: it builds
`FnIndex` from `fns` itself (`buildFnIndex`, refusing `fns` with a duplicate identifier), then
refuses `comps.size > |V|` and any array of the wrong size (`certHeaderOk`), then any depth or
parent index `≥ |V|` (`certOperandsOk`), then runs the walk (`certWalkOk`). The two checks
before the walk bound the header fields, depths and parents, not the component members: the walk
reads the members and refuses the first one `≥ |V|` or repeated (`markCompMembers`), then any
`compOf` entry naming a component `≥ comps.size` or a node no component lists, before it uses
either (time: module header, "Cost"; the index costs the same as in `analyzeCallGraph`).
Acceptance guarantees:
1. the identifiers of `fns` are distinct;
2. `entryIdx` is `entry` and belongs to `entryComp`;
3. every component is nonempty, member lists are disjoint, and `compOf[u] = some c ↔ u ∈ comps[c]`;
4. no call site of a component member is indirect or an unmodelled foreign call; every direct
   call of a component member names a function of `fns` (`certValid_direct_callees_resolved`)
   and its callee's component is at most the caller's, strictly below it on acyclic components;
   a modelled foreign call names an external symbol, which is not resolved against `fns`;
5. every multi-node component has verified forward and backward spanning-tree parent edges from
   its root, certifying exact mutual reachability (`SameSCC`). -/
def certValid (fns : Array FunctionSummary) (entry : FnId) (cert : CondensationCert) : Bool :=
  match buildFnIndex fns with
  | .error _ => false
  | .ok fnIdx => certValidAt fns fnIdx entry cert

/-- Guard placement: given the index `buildFnIndex fns` returns, `certValid` is the short-circuit
conjunction of `certHeaderOk`, then `certOperandsOk`, then the walk, so the walk is not evaluated
unless both checks accept. Proved by unfolding alone (`rfl`): moving `certOperandsOk` after the
walk keeps every verdict (the conjunction is commutative) but breaks this definitional equation,
and this module no longer elaborates. Private, as the walk is. -/
private theorem certValid_guard_order {fns : Array FunctionSummary} {entry : FnId}
    {cert : CondensationCert} {fnIdx : FnIndex} (h : buildFnIndex fns = .ok fnIdx) :
    certValid fns entry cert =
      (certHeaderOk fns entry cert && certOperandsOk fns cert && certWalkOk fns fnIdx cert) := by
  unfold certValid
  rw [h]
  rfl

/-- A certificate failing `certHeaderOk` (for example one with more components than functions)
is refused by `certValid` before `markCompMembers` or any other walk runs. -/
theorem certValid_eq_false_of_header {fns : Array FunctionSummary}
    {entry : FnId} {cert : CondensationCert} (h : certHeaderOk fns entry cert = false) :
    certValid fns entry cert = false := by
  unfold certValid
  split <;> simp [certValidAt, h]

/-- A certificate failing `certOperandsOk` (a depth or parent index `≥ |V|`) is refused by
`certValid` before `markCompMembers` or any other walk runs. -/
theorem certValid_eq_false_of_operands {fns : Array FunctionSummary}
    {entry : FnId} {cert : CondensationCert} (h : certOperandsOk fns cert = false) :
    certValid fns entry cert = false := by
  unfold certValid
  split <;> simp [certValidAt, h]

/-- Fold one node's outgoing calls against already-computed downstream component bounds using the
prebuilt `fnIdx` (one lookup per direct call site), accumulating
`(maxExitAfterFrame, maxInEdgeCost)`. Premises are not propagated here: `analyzeCallGraph` collects
them once over the certified components (`certPremiseOccs`, `dedupPremises`). -/
def scanNodeCalls (fnIdx : FnIndex) (compOf : Array (Option Nat))
    (bounds : Array Nat) (c frameBytes : Nat) :
    List CallSite → Nat → Nat → Nat × Nat
  | [], maxExit, maxIn => (maxExit, maxIn)
  | site :: rest, maxExit, maxIn =>
    match site with
    | .indirect => scanNodeCalls fnIdx compOf bounds c frameBytes rest maxExit maxIn
    | .foreign _ _ none =>
      scanNodeCalls fnIdx compOf bounds c frameBytes rest maxExit maxIn
    | .foreign _ overhead (some (fb, _)) =>
      scanNodeCalls fnIdx compOf bounds c frameBytes rest (max maxExit (overhead + fb)) maxIn
    | .direct callee overhead =>
      match fnIdx.lookup callee with
      | none => scanNodeCalls fnIdx compOf bounds c frameBytes rest maxExit maxIn
      | some v =>
        match compOf[v]? with
        | some (some cv) =>
          if cv == c then
            scanNodeCalls fnIdx compOf bounds c frameBytes rest
              maxExit (max maxIn (frameBytes + overhead))
          else
            scanNodeCalls fnIdx compOf bounds c frameBytes rest
              (max maxExit (overhead + bounds.getD cv 0)) maxIn
        | _ => scanNodeCalls fnIdx compOf bounds c frameBytes rest maxExit maxIn

/-- Aggregate `(maxExit, maxInEdge)` across all member nodes of component `c`. -/
def scanCompMembers (fns : Array FunctionSummary) (fnIdx : FnIndex) (compOf : Array (Option Nat))
    (bounds : Array Nat) (c : Nat) :
    List Nat → Nat → Nat → Nat × Nat
  | [], maxExit, maxIn => (maxExit, maxIn)
  | u :: us, maxExit, maxIn =>
    match fns[u]? with
    | none => scanCompMembers fns fnIdx compOf bounds c us maxExit maxIn
    | some fn =>
      let (uExitAfter, uIn) := scanNodeCalls fnIdx compOf bounds c fn.frameBytes fn.calls 0 0
      scanCompMembers fns fnIdx compOf bounds c us
        (max maxExit (fn.frameBytes + uExitAfter)) (max maxIn uIn)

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

/-- Evaluate one component `c` given already-computed bounds for `< c`. -/
def evalOneComp (fns : Array FunctionSummary) (fnIdx : FnIndex) (cert : CondensationCert)
    (bounds : Array Nat) (c : Nat) : Except StackBoundError Nat :=
  let members := cert.comps.getD c []
  let (maxExit, maxInEdge) := scanCompMembers fns fnIdx cert.compOf bounds c members 0 0
  if cert.isCyclic.getD c false then
    match collectComponentVariants fns members with
    | [] => .error (.unboundedRecursion (componentFnIds fns members))
    | [(_, maxDepth)] => .ok (maxDepth * maxInEdge + maxExit)
    | variants => .error (.multipleComponentVariants (variants.map Prod.fst))
  else
    .ok maxExit

/-- Bottom-up topological DP over components `0 .. m - 1` (each node and edge processed once:
`O(|V| + |E|)` steps). -/
def evalComps (fns : Array FunctionSummary) (fnIdx : FnIndex) (cert : CondensationCert) :
    Nat → Nat → Array Nat → Except StackBoundError (Array Nat)
  | _, 0, bounds => .ok bounds
  | c, fuel + 1, bounds =>
    match evalOneComp fns fnIdx cert bounds c with
    | .error e => .error e
    | .ok cb => evalComps fns fnIdx cert (c + 1) fuel (bounds.push cb)

/-- Premises of the modelled foreign call sites in `calls`, in call order (one entry per site). -/
def sitePremises (calls : List CallSite) : List PremiseId :=
  calls.filterMap fun
    | .foreign _ _ (some (_, p)) => some p
    | _ => none

/-- Premise occurrences of the modelled foreign call sites of every member of every component of
`comps`, from the last component to the first (for the producer's certificate, which numbers
components sinks first, this is the entry's component first), then member order, then call order
(one entry per site, so `O(|V| + |E|)` entries for a certificate `certValid` accepted). -/
def certPremiseOccs (fns : Array FunctionSummary) (comps : Array (List Nat)) : List PremiseId :=
  comps.toList.reverse.flatMap fun members => members.flatMap fun u =>
    match fns[u]? with
    | some fn => sitePremises fn.calls
    | none => []

/-- Compute the worst-case compile-time stack bound for `entry` over `g` in `O(|V| + |E|)` steps
(builds `FnIndex` once for duplicate detection and all callee lookups; time: module header,
"Cost"). Rejects duplicate functions, unresolved callees, indirect
calls, unmodelled foreign calls, and any recursive SCC without exactly one declared `.bounded`
measure (OD82). The report's premises are the deduplicated premises of the modelled foreign call
sites of the members of the validated certificate's components (`certPremiseOccs`), in
first-occurrence order; `analyzeCallGraph_premises_complete` proves every premise of a reachable
modelled foreign call site is among them. -/
def analyzeCallGraph (g : CallGraph) (entry : FnId) : Except StackBoundError StackBoundReport :=
  let fns := g.functions.toArray
  match buildFnIndex fns with
  | .error dup => .error (.duplicateFunction dup)
  | .ok fnIdx =>
    match fnIdx.lookup entry with
    | none => .error (.unresolvedCallee none entry)
    | some entryIdx =>
      match buildCondensation fns fnIdx entryIdx with
      | .error e => .error e
      | .ok cert =>
        if certValidAt fns fnIdx entry cert then
          match evalComps fns fnIdx cert 0 cert.comps.size #[] with
          | .error e => .error e
          | .ok bounds =>
            .ok ⟨entry, bounds.getD cert.entryComp 0, dedupPremises (certPremiseOccs fns cert.comps)⟩
        else
          .error (.invalidCondensation entry)

/-- Backend-parametric static stack-bound analysis over a `CallGraphSkeleton` and a
`FrameSizeSource`, attaching `source.sourcePremises` to any established report (deduplicated with
`dedupPremises`, one insertion per premise occurrence; time: module header, "Cost"). -/
def analyzeWithSource {Fn : Type} (source : FrameSizeSource Fn)
    (skeleton : CallGraphSkeleton Fn) (entry : FnId) :
    Except StackBoundError StackBoundReport :=
  match instantiateCallGraph source skeleton with
  | .error e => .error e
  | .ok g =>
    match analyzeCallGraph g entry with
    | .error e => .error e
    | .ok report =>
      .ok { report with premises := dedupPremises (report.premises ++ source.sourcePremises) }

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

/-- `p` is the premise of a modelled foreign call site of a function reachable from `entry` along
direct internal calls: the premises a successful analysis must report (completeness:
`analyzeCallGraph_premises_complete`). -/
def ReachableForeignPremise (g : CallGraph) (entry : FnId) (p : PremiseId) : Prop :=
  ∃ u fn sym ov fb, Reachable g entry u ∧ g.lookup u = some fn ∧
    CallSite.foreign sym ov (some (fb, p)) ∈ fn.calls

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

/-! ### Helper lemmas for `FnIndex`, `buildFnIndex`, `certValid`, and `evalComps` -/

private theorem array_getElem?_toArray {α : Type _} (l : List α) (i : Nat) :
    l.toArray[i]? = l[i]? := by
  simp

private theorem array_getD_eq_of_getElem? {α : Type _} {a : Array α} {i : Nat} {x d : α}
    (h : a[i]? = some x) : a.getD i d = x := by
  have ⟨hlt, heq⟩ := Array.getElem?_eq_some_iff.mp h
  simp [Array.getD, hlt, heq]

private theorem array_getD_replicate_false (n i : Nat) :
    (Array.replicate n false).getD i false = false := by
  by_cases hi : i < n
  · simp [Array.getD, hi]
  · simp [Array.getD, hi]

private theorem array_getD_set!_eq_true {a : Array Bool} {i j : Nat}
    (h : (a.set! i true).getD j false = true) :
    j = i ∨ a.getD j false = true := by
  by_cases hij : j = i
  · exact .inl hij
  · right
    simp only [Array.set!, Array.setIfInBounds] at h
    by_cases hi : i < a.size
    · simp only [hi, ↓reduceDIte] at h
      have ⟨hj', hEl⟩ : ∃ hlt : j < (a.set i true hi).size, (a.set i true hi)[j]'hlt = true := by
        simpa [Array.getD] using h
      have hj : j < a.size := by rw [Array.size_set] at hj'; exact hj'
      rw [Array.getElem_set_ne hi hj (Ne.symm hij)] at hEl
      simpa [Array.getD, hj] using hEl
    · simp only [hi, ↓reduceDIte] at h
      exact h

private theorem findInChain_some {id : FnId} {chain : List (FnId × Nat)} {v : Nat}
    (h : FnIndex.findInChain id chain = some v) :
    (id, v) ∈ chain := by
  induction chain with
  | nil => simp [FnIndex.findInChain] at h
  | cons p rest ih =>
    rcases p with ⟨k, idx⟩
    unfold FnIndex.findInChain at h
    split at h
    · rename_i hCond
      cases Option.some.inj h
      simp only [Bool.and_eq_true, beq_iff_eq] at hCond
      rcases hCond with ⟨_, rfl⟩
      exact List.Mem.head _
    · exact List.mem_cons_of_mem _ (ih h)

private theorem findInChain_none {id : FnId} {chain : List (FnId × Nat)}
    (h : FnIndex.findInChain id chain = none) :
    ∀ v, (id, v) ∉ chain := by
  induction chain with
  | nil => intro _ hMem; cases hMem
  | cons p rest ih =>
    rcases p with ⟨k, idx⟩
    unfold FnIndex.findInChain at h
    split at h
    · cases h
    · rename_i hNot
      intro v hMem
      rcases List.mem_cons.mp hMem with hEq | hIn
      · cases hEq
        simp at hNot
      · exact ih h v hIn

private theorem array_mem_set_of_mem {α : Type _} {a : Array (List α)} {b k : Nat} {x y : α}
    (hb : b < a.size) (hk : k < a.size) (hMem : y ∈ a[k]) :
    y ∈ (a.set b (x :: a[b]) hb)[k]'(by rw [Array.size_set]; exact hk) := by
  by_cases h : k = b
  · subst h; rw [Array.getElem_set_self]; exact List.mem_cons_of_mem _ hMem
  · rw [Array.getElem_set_ne hb hk (Ne.symm h)]; exact hMem

/-- Invariant maintained across `buildFnIndex.go` after inserting indices `0 .. limit - 1`. -/
private structure FnIndexInv (fns : Array FunctionSummary) (limit : Nat)
    (buckets : Array (List (FnId × Nat))) : Prop where
  entry_valid : ∀ b (hb : b < buckets.size), ∀ p ∈ buckets[b],
    p.2 < limit ∧ ∃ fn, fns[p.2]? = some fn ∧ fn.id = p.1
  prefix_mem : ∀ k < limit, ∀ fn, fns[k]? = some fn →
    ∀ hPos : 0 < buckets.size,
      (fn.id, k) ∈ buckets[FnIndex.bucketOf buckets.size fn.id]'(Nat.mod_lt _ hPos)
  prefix_distinct : ∀ j k, j < k → k < limit → ∀ fj fk,
    fns[j]? = some fj → fns[k]? = some fk → fj.id ≠ fk.id

private theorem buildFnIndex_go_inv {fns : Array FunctionSummary} {cap : Nat}
    (hCap : 0 < cap) {i fuel : Nat} {buckets : Array (List (FnId × Nat))}
    (hSz : buckets.size = cap) (hInv : FnIndexInv fns i buckets)
    {idx : FnIndex}
    (hGo : buildFnIndex.go fns cap hCap i fuel buckets hSz = .ok idx) :
    i + fuel ≥ fns.size →
    FnIndexInv fns fns.size idx.buckets := by
  induction fuel generalizing i buckets with
  | zero =>
    intro hGe
    unfold buildFnIndex.go at hGo
    cases Except.ok.inj hGo
    refine ⟨?_, ?_, ?_⟩
    · intro b hb p hp
      obtain ⟨hLt, hFn⟩ := hInv.entry_valid b hb p hp
      obtain ⟨fn, hGet, hId⟩ := hFn
      have hPLt : p.2 < fns.size := (Array.getElem?_eq_some_iff.mp hGet).1
      exact ⟨hPLt, fn, hGet, hId⟩
    · intro k hk fn hGet hPos
      exact hInv.prefix_mem k (by omega) fn hGet hPos
    · intro j k hjk hk fj fk hGetJ hGetK
      exact hInv.prefix_distinct j k hjk (by omega) fj fk hGetJ hGetK
  | succ fuel' ih =>
    intro hGe
    unfold buildFnIndex.go at hGo
    cases hGet : fns[i]? with
    | none =>
      simp only [hGet] at hGo
      cases Except.ok.inj hGo
      have hiGe : fns.size ≤ i := by
        cases Nat.lt_or_ge i fns.size with
        | inl hlt =>
          rw [Array.getElem?_eq_getElem hlt] at hGet
          cases hGet
        | inr hge => exact hge
      refine ⟨?_, ?_, ?_⟩
      · intro b hb p hp
        obtain ⟨_, fn, hGetP, hIdP⟩ := hInv.entry_valid b hb p hp
        exact ⟨(Array.getElem?_eq_some_iff.mp hGetP).1, fn, hGetP, hIdP⟩
      · intro k hk fn hGetK hPos
        exact hInv.prefix_mem k (by omega) fn hGetK hPos
      · intro j k hjk hk fj fk hGetJ hGetK
        exact hInv.prefix_distinct j k hjk (by omega) fj fk hGetJ hGetK
    | some fn =>
      simp only [hGet] at hGo
      let b := FnIndex.bucketOf cap fn.id
      have hb : b < buckets.size := hSz ▸ Nat.mod_lt _ hCap
      cases hFind : FnIndex.findInChain fn.id buckets[b] with
      | some v =>
        simp [b, hFind] at hGo
      | none =>
        simp only [b, hFind] at hGo
        have hNotIn := findInChain_none hFind
        have hFresh : ∀ j < i, ∀ fj, fns[j]? = some fj → fj.id ≠ fn.id := by
          intro j hj fj hGetJ hEq
          have hPosB : 0 < buckets.size := hSz ▸ hCap
          have hMem := hInv.prefix_mem j hj fj hGetJ hPosB
          have hBktEq : FnIndex.bucketOf buckets.size fj.id = b := by
            simp only [b, hSz, hEq]
          have hMemB : (fn.id, j) ∈ buckets[b] := by
            rw [← hEq]
            simpa [hBktEq] using hMem
          exact hNotIn j hMemB
        let buckets' := buckets.set b ((fn.id, i) :: buckets[b]) hb
        have hSz' : buckets'.size = cap := by rw [Array.size_set]; exact hSz
        have hInv' : FnIndexInv fns (i + 1) buckets' := by
          refine ⟨?_, ?_, ?_⟩
          · intro b' hb' p hp
            by_cases hEqB : b' = b
            · subst hEqB
              simp only [buckets', Array.getElem_set_self] at hp
              rcases List.mem_cons.mp hp with rfl | hOld
              · exact ⟨by omega, fn, hGet, rfl⟩
              · obtain ⟨hLt, hFn⟩ := hInv.entry_valid b hb p hOld
                exact ⟨by omega, hFn⟩
            · have hb'Old : b' < buckets.size := by rw [Array.size_set] at hb'; exact hb'
              simp only [buckets', Array.getElem_set_ne hb hb'Old (Ne.symm hEqB)] at hp
              obtain ⟨hLt, hFn⟩ := hInv.entry_valid b' hb'Old p hp
              exact ⟨by omega, hFn⟩
          · intro k hk fnK hGetK hPos'
            have hSzEq : buckets'.size = buckets.size := Array.size_set ..
            by_cases hKi : k = i
            · subst hKi
              rw [hGet] at hGetK; cases Option.some.inj hGetK
              have hIdxEq : FnIndex.bucketOf buckets'.size fn.id = b := by
                simp only [b, hSz']
              have hEqEl : buckets'[FnIndex.bucketOf buckets'.size fn.id]'(Nat.mod_lt _ hPos') =
                  (fn.id, k) :: buckets[b] := by
                simp only [hIdxEq, buckets', Array.getElem_set_self]
              rw [hEqEl]
              exact List.Mem.head _
            · have hkLt : k < i := by omega
              have hPosOld : 0 < buckets.size := hSzEq ▸ hPos'
              have hOldMem := hInv.prefix_mem k hkLt fnK hGetK hPosOld
              have hbkEq : FnIndex.bucketOf buckets'.size fnK.id =
                  FnIndex.bucketOf buckets.size fnK.id := by
                simp only [hSzEq]
              have hGoal := array_mem_set_of_mem (x := (fn.id, i)) hb (Nat.mod_lt _ hPosOld) hOldMem
              have hElEq :
                  buckets'[FnIndex.bucketOf buckets'.size fnK.id]'(Nat.mod_lt _ hPos') =
                    (buckets.set b ((fn.id, i) :: buckets[b]) hb)[FnIndex.bucketOf buckets.size fnK.id]'(by
                      rw [Array.size_set]; exact Nat.mod_lt _ hPosOld) := by
                simp only [buckets', hbkEq]
              rw [hElEq]
              exact hGoal
          · intro j k hjk hk fj fk hGetJ hGetK
            by_cases hKi : k = i
            · subst hKi
              rw [hGet] at hGetK; cases Option.some.inj hGetK
              exact hFresh j hjk fj hGetJ
            · exact hInv.prefix_distinct j k hjk (by omega) fj fk hGetJ hGetK
        exact ih hSz' hInv' hGo (by omega)

private theorem buildFnIndex_inv {fns : Array FunctionSummary} {idx : FnIndex}
    (h : buildFnIndex fns = .ok idx) : FnIndexInv fns fns.size idx.buckets := by
  unfold buildFnIndex at h
  have hInv0 : FnIndexInv fns 0 (Array.replicate (indexBucketCount fns.size) []) := by
    refine ⟨?_, fun k hk => by omega, fun j k hjk hk => by omega⟩
    intro b hb p hp
    simp only [Array.getElem_replicate] at hp
    cases hp
  exact buildFnIndex_go_inv (indexBucketCount_pos fns.size) Array.size_replicate hInv0 h (by omega)

/-- Every lookup in an index `buildFnIndex fns` returned names a function of `fns`. -/
private theorem buildFnIndex_lookup_sound {fns : Array FunctionSummary} {idx : FnIndex}
    (h : buildFnIndex fns = .ok idx) :
    ∀ id v, idx.lookup id = some v → ∃ fn, fns[v]? = some fn ∧ fn.id = id := by
  intro id v hLook
  unfold FnIndex.lookup at hLook
  have hMem := findInChain_some hLook
  obtain ⟨_, fn, hGet, hId⟩ := (buildFnIndex_inv h).entry_valid _ (Nat.mod_lt _ idx.hPos) (id, v) hMem
  exact ⟨fn, hGet, hId⟩

private theorem buildFnIndex_ok {g : CallGraph} {idx : FnIndex}
    (h : buildFnIndex g.functions.toArray = .ok idx) :
    (g.functions.map FunctionSummary.id).Nodup ∧
    (∀ id v, idx.lookup id = some v → ∃ fn, g.functions.toArray[v]? = some fn ∧ fn.id = id) := by
  have hInv := buildFnIndex_inv h
  refine ⟨?_, buildFnIndex_lookup_sound h⟩
  rw [List.nodup_iff_pairwise_ne, List.pairwise_iff_getElem]
  intro j k hj hk hjk
  have hjLen : j < g.functions.length := by simpa using hj
  have hkLen : k < g.functions.length := by simpa using hk
  have hGetJ : g.functions.toArray[j]? = some g.functions[j] := by
    rw [array_getElem?_toArray, List.getElem?_eq_getElem hjLen]
  have hGetK : g.functions.toArray[k]? = some g.functions[k] := by
    rw [array_getElem?_toArray, List.getElem?_eq_getElem hkLen]
  have hNe := hInv.prefix_distinct j k hjk (by simpa using hkLen) _ _ hGetJ hGetK
  simpa using hNe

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
  have hMapEq : (g.functions.map FunctionSummary.id)[i]? = (g.functions.map FunctionSummary.id)[j]? := by
    rw [List.getElem?_map, List.getElem?_map, hi, hj, Option.map_some, Option.map_some, hEq]
  exact hNodup.eq_of_getElem?_eq hiLt hMapEq

private theorem allRange_go_eq_true {p : Nat → Bool} {i fuel : Nat}
    (h : allRange.go p i fuel = true) :
    ∀ k, i ≤ k → k < i + fuel → p k = true := by
  induction fuel generalizing i with
  | zero => intro k hk1 hk2; omega
  | succ fuel' ih =>
    unfold allRange.go at h
    cases hPi : p i with
    | false => simp [hPi] at h
    | true =>
      simp only [hPi, ↓reduceIte] at h
      intro k hk1 hk2
      by_cases hEq : k = i
      · subst hEq; exact hPi
      · exact ih h k (by omega) (by omega)

private theorem allRange_eq_true {n : Nat} {p : Nat → Bool} (h : allRange n p = true) :
    ∀ i < n, p i = true :=
  fun i hi => allRange_go_eq_true h i (Nat.zero_le i) (by omega)

private theorem markCompMembers_markList_inv {n : Nat} {comps : Array (List Nat)} {c : Nat}
    {us : List Nat} {seen0 seen1 : Array Bool}
    (hInv0 : ∀ u, seen0.getD u false = true → ∃ c' < comps.size, u ∈ comps.getD c' [])
    (hc : c < comps.size) (hSub : ∀ u ∈ us, u ∈ comps.getD c [])
    (hMark : markCompMembers.markList n us seen0 = some seen1) :
    ∀ u, seen1.getD u false = true → ∃ c' < comps.size, u ∈ comps.getD c' [] := by
  induction us generalizing seen0 with
  | nil =>
    unfold markCompMembers.markList at hMark
    cases Option.some.inj hMark
    exact hInv0
  | cons x xs ih =>
    unfold markCompMembers.markList at hMark
    split at hMark
    · refine ih (seen0 := seen0.set! x true) ?_ (fun u hu => hSub u (List.mem_cons_of_mem _ hu)) hMark
      intro u hu
      rcases array_getD_set!_eq_true hu with rfl | hOld
      · exact ⟨c, hc, hSub u (List.Mem.head _)⟩
      · exact hInv0 u hOld
    · cases hMark

private theorem markCompMembers_go_inv {n : Nat} {comps : Array (List Nat)} {c fuel : Nat}
    {seen0 seen1 : Array Bool}
    (hInv0 : ∀ u, seen0.getD u false = true → ∃ c' < comps.size, u ∈ comps.getD c' [])
    (hGo : markCompMembers.go n comps c fuel seen0 = some seen1) :
    ∀ u, seen1.getD u false = true → ∃ c' < comps.size, u ∈ comps.getD c' [] := by
  induction fuel generalizing c seen0 with
  | zero =>
    unfold markCompMembers.go at hGo
    cases Option.some.inj hGo
    exact hInv0
  | succ fuel' ih =>
    unfold markCompMembers.go at hGo
    cases hGet : comps[c]? with
    | none => simp [hGet] at hGo
    | some us =>
      simp only [hGet] at hGo
      cases hMark : markCompMembers.markList n us seen0 with
      | none => simp [hMark] at hGo
      | some seen' =>
        simp only [hMark] at hGo
        have hc : c < comps.size := (Array.getElem?_eq_some_iff.mp hGet).1
        have hSub : ∀ u ∈ us, u ∈ comps.getD c [] := by
          rw [array_getD_eq_of_getElem? hGet]; exact fun _ hu => hu
        exact ih (markCompMembers_markList_inv hInv0 hc hSub hMark) hGo

private theorem markCompMembers_mem {n : Nat} {comps : Array (List Nat)} {seen : Array Bool}
    (h : markCompMembers n comps = some seen) {u : Nat} (hu : seen.getD u false = true) :
    ∃ c < comps.size, u ∈ comps.getD c [] := by
  unfold markCompMembers at h
  refine markCompMembers_go_inv (seen0 := Array.replicate n false) ?_ h u hu
  intro x hx
  rw [array_getD_replicate_false] at hx
  cases hx

/-- Forward spanning-tree edge witness recorded by `verifyNodeCalls`: some node `p` in the same
certified component `c` has a direct call to `fnV.id` and strictly smaller `fwdDepth`. -/
private def FwdWitness (fns : Array FunctionSummary) (cert : CondensationCert) (v : Nat) : Prop :=
  ∃ p c fnP fnV ov,
    p < fns.size ∧
    fns[p]? = some fnP ∧
    fns[v]? = some fnV ∧
    cert.compOf[p]? = some (some c) ∧
    cert.compOf[v]? = some (some c) ∧
    CallSite.direct fnV.id ov ∈ fnP.calls ∧
    cert.fwdDepth.getD p 0 < cert.fwdDepth.getD v 0

/-- Backward spanning-tree edge witness recorded by `verifyNodeCalls`: `fnU` calls some node `q`
in the same certified component `c` with strictly smaller `bwdDepth`. -/
private def BwdWitness (fns : Array FunctionSummary) (cert : CondensationCert) (u : Nat) : Prop :=
  ∃ q c fnU fnQ ov,
    q < fns.size ∧
    fns[u]? = some fnU ∧
    fns[q]? = some fnQ ∧
    cert.compOf[u]? = some (some c) ∧
    cert.compOf[q]? = some (some c) ∧
    CallSite.direct fnQ.id ov ∈ fnU.calls ∧
    cert.bwdDepth.getD q 0 < cert.bwdDepth.getD u 0

private theorem verifyNodeCalls_props {fns : Array FunctionSummary} {fnIdx : FnIndex}
    (hIdxSound : ∀ id v, fnIdx.lookup id = some v → ∃ fnV, fns[v]? = some fnV ∧ fnV.id = id)
    {cert : CondensationCert} {c : Nat} {cyclic : Bool} {u : Nat} {fnU : FunctionSummary}
    (huLt : u < fns.size) (hGetU : fns[u]? = some fnU) (hCompU : cert.compOf[u]? = some (some c))
    {sites : List CallSite} (hSub : ∀ s ∈ sites, s ∈ fnU.calls)
    {fwd0 bwd0 fwd1 bwd1 : Array Bool}
    (hFwd0 : ∀ x, fwd0.getD x false = true → FwdWitness fns cert x)
    (hBwd0 : ∀ x, bwd0.getD x false = true → BwdWitness fns cert x)
    (hVer : verifyNodeCalls fnIdx cert c cyclic u sites fwd0 bwd0 = some (fwd1, bwd1)) :
    (∀ callee ov, CallSite.direct callee ov ∈ sites →
      ∃ v fnV cv, fnIdx.lookup callee = some v ∧ fns[v]? = some fnV ∧ fnV.id = callee ∧
        cert.compOf[v]? = some (some cv) ∧ (if cyclic then cv ≤ c else cv < c)) ∧
    (∀ x, fwd1.getD x false = true → FwdWitness fns cert x) ∧
    (∀ x, bwd1.getD x false = true → BwdWitness fns cert x) := by
  induction sites generalizing fwd0 bwd0 with
  | nil =>
    unfold verifyNodeCalls at hVer
    cases Option.some.inj hVer
    exact ⟨(fun _ _ hM => by cases hM), hFwd0, hBwd0⟩
  | cons site rest ih =>
    have hRestSub : ∀ s ∈ rest, s ∈ fnU.calls := fun s hs => hSub s (List.mem_cons_of_mem _ hs)
    cases site with
    | indirect => simp [verifyNodeCalls] at hVer
    | foreign _ _ bound =>
      cases bound with
      | none => simp [verifyNodeCalls] at hVer
      | some _ =>
        unfold verifyNodeCalls at hVer
        obtain ⟨hEdges, hF, hB⟩ := ih hRestSub hFwd0 hBwd0 hVer
        refine ⟨?_, hF, hB⟩
        intro callee ov hM
        rcases List.mem_cons.mp hM with hEq | hIn
        · cases hEq
        · exact hEdges callee ov hIn
    | direct callee ov =>
      unfold verifyNodeCalls at hVer
      cases hLook : fnIdx.lookup callee with
      | none => simp [hLook] at hVer
      | some v =>
        simp only [hLook] at hVer
        obtain ⟨fnV, hGetV, hIdV⟩ := hIdxSound callee v hLook
        cases hCompV : cert.compOf[v]? with
        | none => simp [hCompV] at hVer
        | some opt =>
          cases opt with
          | none => simp [hCompV] at hVer
          | some cv =>
            simp only [hCompV] at hVer
            by_cases hOrd : (if cyclic then cv ≤ c else cv < c)
            · simp only [hOrd, ↓reduceIte] at hVer
              have hFwd' : ∀ x,
                  (if ((cv == c && (cert.fwdParent[v]? == some (some u))) &&
                      decide (cert.fwdDepth.getD u 0 < cert.fwdDepth.getD v 0)) = true
                    then fwd0.set! v true else fwd0).getD x false = true →
                  FwdWitness fns cert x := by
                intro x hx
                split at hx
                · rename_i hCond
                  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at hCond
                  rcases array_getD_set!_eq_true hx with rfl | hOld
                  · have hCvEq : cv = c := hCond.1.1
                    subst hCvEq
                    exact ⟨u, cv, fnU, fnV, ov, huLt, hGetU, hGetV, hCompU, hCompV,
                      hIdV ▸ hSub (.direct callee ov) (List.Mem.head _), hCond.2⟩
                  · exact hFwd0 x hOld
                · exact hFwd0 x hx
              have hBwd' : ∀ x,
                  (if ((cv == c && (cert.bwdParent[u]? == some (some v))) &&
                      decide (cert.bwdDepth.getD v 0 < cert.bwdDepth.getD u 0)) = true
                    then bwd0.set! u true else bwd0).getD x false = true →
                  BwdWitness fns cert x := by
                intro x hx
                split at hx
                · rename_i hCond
                  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at hCond
                  rcases array_getD_set!_eq_true hx with rfl | hOld
                  · have hCvEq : cv = c := hCond.1.1
                    subst hCvEq
                    have hvLt : v < fns.size := (Array.getElem?_eq_some_iff.mp hGetV).1
                    exact ⟨v, cv, fnU, fnV, ov, hvLt, hGetU, hGetV, hCompU, hCompV,
                      hIdV ▸ hSub (.direct callee ov) (List.Mem.head _), hCond.2⟩
                  · exact hBwd0 x hOld
                · exact hBwd0 x hx
              obtain ⟨hEdges, hF, hB⟩ := ih hRestSub hFwd' hBwd' hVer
              refine ⟨?_, hF, hB⟩
              intro callee' ov' hM
              rcases List.mem_cons.mp hM with hEq | hIn
              · cases hEq
                exact ⟨v, fnV, cv, hLook, hGetV, hIdV, hCompV, hOrd⟩
              · exact hEdges callee' ov' hIn
            · simp only [hOrd, ↓reduceIte] at hVer
              cases hVer

private theorem verifyCompMembers_props {fns : Array FunctionSummary} {fnIdx : FnIndex}
    (hIdxSound : ∀ id v, fnIdx.lookup id = some v → ∃ fnV, fns[v]? = some fnV ∧ fnV.id = id)
    {cert : CondensationCert} {c : Nat} {cyclic : Bool} {members : List Nat}
    {fwd0 bwd0 fwd1 bwd1 : Array Bool}
    (hFwd0 : ∀ x, fwd0.getD x false = true → FwdWitness fns cert x)
    (hBwd0 : ∀ x, bwd0.getD x false = true → BwdWitness fns cert x)
    (hVer : verifyCompMembers fns fnIdx cert c cyclic members fwd0 bwd0 = some (fwd1, bwd1)) :
    (∀ u ∈ members,
      u < fns.size ∧
      cert.compOf[u]? = some (some c) ∧
      ∀ fn, fns[u]? = some fn →
        ∀ callee ov, CallSite.direct callee ov ∈ fn.calls →
          ∃ v fnV cv, fnIdx.lookup callee = some v ∧ fns[v]? = some fnV ∧ fnV.id = callee ∧
            cert.compOf[v]? = some (some cv) ∧ (if cyclic then cv ≤ c else cv < c)) ∧
    (∀ x, fwd1.getD x false = true → FwdWitness fns cert x) ∧
    (∀ x, bwd1.getD x false = true → BwdWitness fns cert x) := by
  induction members generalizing fwd0 bwd0 with
  | nil =>
    unfold verifyCompMembers at hVer
    cases Option.some.inj hVer
    exact ⟨(fun _ hM => by cases hM), hFwd0, hBwd0⟩
  | cons u us ih =>
    unfold verifyCompMembers at hVer
    split at hVer
    · rename_i hCond
      simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at hCond
      obtain ⟨huLt, hCompU⟩ := hCond
      cases hGetU : fns[u]? with
      | none => simp [hGetU] at hVer
      | some fnU =>
        simp only [hGetU] at hVer
        cases hNode : verifyNodeCalls fnIdx cert c cyclic u fnU.calls fwd0 bwd0 with
        | none => simp [hNode] at hVer
        | some pair =>
          rcases pair with ⟨fwd', bwd'⟩
          simp only [hNode] at hVer
          obtain ⟨hEdgesU, hFwd', hBwd'⟩ :=
            verifyNodeCalls_props hIdxSound huLt hGetU hCompU (fun _ hs => hs) hFwd0 hBwd0 hNode
          obtain ⟨hRest, hF, hB⟩ := ih hFwd' hBwd' hVer
          refine ⟨?_, hF, hB⟩
          intro x hx
          rcases List.mem_cons.mp hx with rfl | hIn
          · refine ⟨huLt, hCompU, ?_⟩
            intro fn hGetX
            rw [hGetU] at hGetX; cases Option.some.inj hGetX
            exact hEdgesU
          · exact hRest x hIn
    · cases hVer

private theorem verifyAllComps_props {fns : Array FunctionSummary} {fnIdx : FnIndex}
    (hIdxSound : ∀ id v, fnIdx.lookup id = some v → ∃ fnV, fns[v]? = some fnV ∧ fnV.id = id)
    {cert : CondensationCert} {c0 fuel : Nat} {fwd0 bwd0 fwd1 bwd1 : Array Bool}
    (hFwd0 : ∀ x, fwd0.getD x false = true → FwdWitness fns cert x)
    (hBwd0 : ∀ x, bwd0.getD x false = true → BwdWitness fns cert x)
    (hVer : verifyAllComps fns fnIdx cert c0 fuel fwd0 bwd0 = some (fwd1, bwd1)) :
    (∀ c, c0 ≤ c → c < c0 + fuel →
      ∃ r rest, cert.comps[c]? = some (r :: rest) ∧
        ∀ u ∈ r :: rest,
          u < fns.size ∧
          cert.compOf[u]? = some (some c) ∧
          ∀ fn, fns[u]? = some fn →
            ∀ callee ov, CallSite.direct callee ov ∈ fn.calls →
              ∃ v fnV cv, fnIdx.lookup callee = some v ∧ fns[v]? = some fnV ∧ fnV.id = callee ∧
                cert.compOf[v]? = some (some cv) ∧
                (if cert.isCyclic.getD c false then cv ≤ c else cv < c)) ∧
    (∀ x, fwd1.getD x false = true → FwdWitness fns cert x) ∧
    (∀ x, bwd1.getD x false = true → BwdWitness fns cert x) := by
  induction fuel generalizing c0 fwd0 bwd0 with
  | zero =>
    unfold verifyAllComps at hVer
    cases Option.some.inj hVer
    exact ⟨fun _ h1 h2 => by omega, hFwd0, hBwd0⟩
  | succ fuel' ih =>
    unfold verifyAllComps at hVer
    cases hComp : cert.comps[c0]? with
    | none => simp [hComp] at hVer
    | some ms =>
      cases ms with
      | nil => simp [hComp] at hVer
      | cons r rest =>
        simp only [hComp] at hVer
        cases hMem : verifyCompMembers fns fnIdx cert c0 (cert.isCyclic.getD c0 false)
            (r :: rest) fwd0 bwd0 with
        | none =>
          rw [hMem] at hVer
          cases hVer
        | some pair =>
          rcases pair with ⟨fwd', bwd'⟩
          rw [hMem] at hVer
          obtain ⟨hC0, hFwd', hBwd'⟩ := verifyCompMembers_props hIdxSound hFwd0 hBwd0 hMem
          obtain ⟨hRest, hF, hB⟩ := ih hFwd' hBwd' hVer
          refine ⟨?_, hF, hB⟩
          intro c hc1 hc2
          by_cases hEq : c = c0
          · subst hEq
            exact ⟨r, rest, hComp, hC0⟩
          · exact hRest c (by omega) (by omega)

/-- Unpacked structural invariants established by `certValidAt fns fnIdx entry cert = true`. -/
private structure CertFacts (fns : Array FunctionSummary) (fnIdx : FnIndex) (entry : FnId)
    (cert : CondensationCert) : Prop where
  compOf_size : cert.compOf.size = fns.size
  isCyclic_size : cert.isCyclic.size = cert.comps.size
  entryIdx_lt : cert.entryIdx < fns.size
  entryComp_lt : cert.entryComp < cert.comps.size
  entry_id : ∃ fn, fns[cert.entryIdx]? = some fn ∧ fn.id = entry
  entry_comp : cert.compOf[cert.entryIdx]? = some (some cert.entryComp)
  comp_valid : ∀ c < cert.comps.size,
    ∃ r rest, cert.comps[c]? = some (r :: rest) ∧
      (∀ u ∈ r :: rest,
        u < fns.size ∧
        cert.compOf[u]? = some (some c) ∧
        ∀ fn, fns[u]? = some fn →
          ∀ callee ov, CallSite.direct callee ov ∈ fn.calls →
            ∃ v fnV cv, fnIdx.lookup callee = some v ∧ fns[v]? = some fnV ∧ fnV.id = callee ∧
              cert.compOf[v]? = some (some cv) ∧
              (if cert.isCyclic.getD c false then cv ≤ c else cv < c)) ∧
      (∀ u ∈ rest, FwdWitness fns cert u ∧ BwdWitness fns cert u)
  compOf_mem : ∀ u < fns.size, ∀ c,
    cert.compOf[u]? = some (some c) → c < cert.comps.size ∧ u ∈ cert.comps.getD c []

private theorem certValid_facts {fns : Array FunctionSummary} {fnIdx : FnIndex}
    (hIdxSound : ∀ id v, fnIdx.lookup id = some v → ∃ fnV, fns[v]? = some fnV ∧ fnV.id = id)
    {entry : FnId} {cert : CondensationCert}
    (h : certValidAt fns fnIdx entry cert = true) :
    CertFacts fns fnIdx entry cert := by
  unfold certValidAt at h
  have hHdr : certHeaderOk fns entry cert = true := by
    cases hX : certHeaderOk fns entry cert <;> simp [hX] at h ⊢
  replace h : certWalkOk fns fnIdx cert = true := by
    cases hX : certWalkOk fns fnIdx cert <;> simp [hX] at h ⊢
  unfold certWalkOk at h
  dsimp only at h
  unfold certHeaderOk at hHdr
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at hHdr
  obtain ⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨_, hCompOfSz⟩, hCycSz⟩, _⟩, _⟩, _⟩, _⟩, hEntLt⟩, hEntCompLt⟩, hEntId⟩, hEntComp⟩ :=
    hHdr
  cases hMark : markCompMembers fns.size cert.comps with
  | none => simp [hMark] at h
  | some seen =>
    simp only [hMark] at h
    cases hCov : allRange fns.size (fun u =>
        match cert.compOf[u]? with
        | some (some c) => decide (c < cert.comps.size) && seen.getD u false
        | _ => true) with
    | false =>
      rw [hCov] at h
      simp at h
    | true =>
      rw [hCov] at h
      simp only [Bool.not_true, Bool.false_eq_true, ↓reduceIte] at h
      cases hVer : verifyAllComps fns fnIdx cert 0 cert.comps.size
          (Array.replicate fns.size false) (Array.replicate fns.size false) with
      | none => simp [hVer] at h
      | some pair =>
        rcases pair with ⟨fwdOk, bwdOk⟩
        simp only [hVer] at h
        have hAllSpan := allRange_eq_true h
        have hEmptyF : ∀ x, (Array.replicate fns.size false).getD x false = true →
            FwdWitness fns cert x := fun x hx => by rw [array_getD_replicate_false] at hx; cases hx
        have hEmptyB : ∀ x, (Array.replicate fns.size false).getD x false = true →
            BwdWitness fns cert x := fun x hx => by rw [array_getD_replicate_false] at hx; cases hx
        obtain ⟨hComps, hFwdAll, hBwdAll⟩ := verifyAllComps_props hIdxSound hEmptyF hEmptyB hVer
        have hAllCov := allRange_eq_true hCov
        refine ⟨hCompOfSz, hCycSz, hEntLt, hEntCompLt, ?_, hEntComp, ?_, ?_⟩
        · cases hGet : fns[cert.entryIdx]? with
          | none => simp [hGet] at hEntId
          | some fn =>
            simp only [hGet, beq_iff_eq] at hEntId
            exact ⟨fn, rfl, hEntId⟩
        · intro c hc
          obtain ⟨r, rest, hCompGet, hMemProps⟩ := hComps c (Nat.zero_le c) (by omega)
          refine ⟨r, rest, hCompGet, hMemProps, ?_⟩
          intro u hu
          have hSpanC := hAllSpan c hc
          rw [hCompGet] at hSpanC
          have hSpanU := List.all_eq_true.mp hSpanC u hu
          simp only [Bool.and_eq_true] at hSpanU
          exact ⟨hFwdAll u hSpanU.1, hBwdAll u hSpanU.2⟩
        · intro u hu c hCompU
          have hCovU := hAllCov u hu
          simp only [hCompU, Bool.and_eq_true, decide_eq_true_eq] at hCovU
          obtain ⟨c', hc', huInC'⟩ := markCompMembers_mem hMark hCovU.2
          obtain ⟨r', rest', hCompGet', hMemProps'⟩ := hComps c' (Nat.zero_le c') (by omega)
          have huIn' : u ∈ r' :: rest' := (array_getD_eq_of_getElem? hCompGet') ▸ huInC'
          have hCompU' := (hMemProps' u huIn').2.1
          rw [hCompU] at hCompU'
          have hcEq : c = c' := Option.some.inj (Option.some.inj hCompU')
          subst hcEq
          exact ⟨hCovU.1, huInC'⟩

/-- `certValid` accepts only with the index it built from `fns`, so its acceptance gives
`CertFacts` for that index with no premise on any caller-supplied index. -/
private theorem certValid_facts_built {fns : Array FunctionSummary} {entry : FnId}
    {cert : CondensationCert} (h : certValid fns entry cert = true) :
    ∃ fnIdx, buildFnIndex fns = .ok fnIdx ∧ CertFacts fns fnIdx entry cert := by
  unfold certValid at h
  cases hIdx : buildFnIndex fns with
  | error _ => simp [hIdx] at h
  | ok fnIdx =>
    simp only [hIdx] at h
    exact ⟨fnIdx, rfl, certValid_facts (buildFnIndex_lookup_sound hIdx) h⟩

/-- If `certValid fns entry cert` accepts, every direct call site of every member of every
component of `cert` names a function of `fns`: an unresolved direct callee is refused. The
validator builds its index from `fns` (`certValid` takes none), so this holds for every `fns`,
`entry` and `cert`. -/
theorem certValid_direct_callees_resolved {fns : Array FunctionSummary} {entry : FnId}
    {cert : CondensationCert} (h : certValid fns entry cert = true)
    {c : Nat} {us : List Nat} (hc : cert.comps[c]? = some us) {u : Nat} (hu : u ∈ us)
    {fn : FunctionSummary} (hGet : fns[u]? = some fn)
    {callee : FnId} {ov : Nat} (hCall : CallSite.direct callee ov ∈ fn.calls) :
    ∃ (v : Nat) (fnV : FunctionSummary), fns[v]? = some fnV ∧ fnV.id = callee := by
  obtain ⟨fnIdx, -, hf⟩ := certValid_facts_built h
  have hcLt : c < cert.comps.size := by
    rcases Nat.lt_or_ge c cert.comps.size with hlt | hge
    · exact hlt
    · rw [Array.getElem?_eq_none hge] at hc; cases hc
  obtain ⟨r, rest, hComp, hMem, -⟩ := hf.comp_valid c hcLt
  rw [hComp] at hc
  cases hc
  obtain ⟨-, -, hCalls⟩ := hMem u hu
  obtain ⟨v, fnV, -, -, hGetV, hIdV, -⟩ := hCalls fn hGet callee ov hCall
  exact ⟨v, fnV, hGetV, hIdV⟩

/-- Forward spanning-tree soundness: every member of `cert.comps[c]` is reachable from its root `r`. -/
private theorem certFacts_fwd_reachable {g : CallGraph} {fnIdx : FnIndex} {entry : FnId}
    {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray fnIdx entry cert)
    {c : Nat} (hc : c < cert.comps.size) {r : Nat} {rest : List Nat}
    (hComp : cert.comps[c]? = some (r :: rest))
    {fnR : FunctionSummary} (hGetR : g.functions.toArray[r]? = some fnR) :
    ∀ d u fnU, u ∈ r :: rest → g.functions.toArray[u]? = some fnU →
      cert.fwdDepth.getD u 0 ≤ d → Reachable g fnR.id fnU.id := by
  intro d
  induction d with
  | zero =>
    intro u fnU hMem hGetU hDep
    obtain ⟨r', rest', hComp', _, hSpan⟩ := hf.comp_valid c hc
    rw [hComp] at hComp'; cases Option.some.inj hComp'
    rcases List.mem_cons.mp hMem with rfl | hInRest
    · rw [hGetR] at hGetU; cases Option.some.inj hGetU
      exact .refl _
    · obtain ⟨_, _, _, _, _, _, _, _, _, _, _, hDepLt⟩ := (hSpan u hInRest).1
      omega
  | succ d ih =>
    intro u fnU hMem hGetU hDep
    obtain ⟨r', rest', hComp', hAll, hSpan⟩ := hf.comp_valid c hc
    rw [hComp] at hComp'; cases Option.some.inj hComp'
    rcases List.mem_cons.mp hMem with rfl | hInRest
    · rw [hGetR] at hGetU; cases Option.some.inj hGetU
      exact .refl _
    · obtain ⟨p, c', fnP, fnU', ov, hpLt, hGetP, hGetU', hCompP, hCompU', hCallP, hDepLt⟩ :=
        (hSpan u hInRest).1
      rw [hGetU] at hGetU'; cases Option.some.inj hGetU'
      have hCompU := (hAll u (List.mem_cons_of_mem _ hInRest)).2.1
      rw [hCompU] at hCompU'
      have hcEq : c = c' := Option.some.inj (Option.some.inj hCompU')
      subst hcEq
      have hPMem : p ∈ r :: rest :=
        (array_getD_eq_of_getElem? hComp) ▸ (hf.compOf_mem p hpLt c hCompP).2
      have hEdge : DirectEdge g fnP.id fnU.id :=
        ⟨fnP, ov, lookup_of_getElem? hNodup hGetP, hCallP⟩
      have hReachP := ih p fnP hPMem hGetP (by omega)
      exact hReachP.trans (.step hEdge (.refl _))

/-- Backward spanning-tree soundness: the root `r` is reachable from every member of `cert.comps[c]`. -/
private theorem certFacts_bwd_reachable {g : CallGraph} {fnIdx : FnIndex} {entry : FnId}
    {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray fnIdx entry cert)
    {c : Nat} (hc : c < cert.comps.size) {r : Nat} {rest : List Nat}
    (hComp : cert.comps[c]? = some (r :: rest))
    {fnR : FunctionSummary} (hGetR : g.functions.toArray[r]? = some fnR) :
    ∀ d u fnU, u ∈ r :: rest → g.functions.toArray[u]? = some fnU →
      cert.bwdDepth.getD u 0 ≤ d → Reachable g fnU.id fnR.id := by
  intro d
  induction d with
  | zero =>
    intro u fnU hMem hGetU hDep
    obtain ⟨r', rest', hComp', _, hSpan⟩ := hf.comp_valid c hc
    rw [hComp] at hComp'; cases Option.some.inj hComp'
    rcases List.mem_cons.mp hMem with rfl | hInRest
    · rw [hGetR] at hGetU; cases Option.some.inj hGetU
      exact .refl _
    · obtain ⟨_, _, _, _, _, _, _, _, _, _, _, hDepLt⟩ := (hSpan u hInRest).2
      omega
  | succ d ih =>
    intro u fnU hMem hGetU hDep
    obtain ⟨r', rest', hComp', hAll, hSpan⟩ := hf.comp_valid c hc
    rw [hComp] at hComp'; cases Option.some.inj hComp'
    rcases List.mem_cons.mp hMem with rfl | hInRest
    · rw [hGetR] at hGetU; cases Option.some.inj hGetU
      exact .refl _
    · obtain ⟨q, c', fnU', fnQ, ov, hqLt, hGetU', hGetQ, hCompU', hCompQ, hCallQ, hDepLt⟩ :=
        (hSpan u hInRest).2
      rw [hGetU] at hGetU'; cases Option.some.inj hGetU'
      have hCompU := (hAll u (List.mem_cons_of_mem _ hInRest)).2.1
      rw [hCompU] at hCompU'
      have hcEq : c = c' := Option.some.inj (Option.some.inj hCompU')
      subst hcEq
      have hQMem : q ∈ r :: rest :=
        (array_getD_eq_of_getElem? hComp) ▸ (hf.compOf_mem q hqLt c hCompQ).2
      have hEdge : DirectEdge g fnU.id fnQ.id :=
        ⟨fnU, ov, lookup_of_getElem? hNodup hGetU, hCallQ⟩
      exact .step hEdge (ih q fnQ hQMem hGetQ (by omega))

/-- Every two members of the same certified component are mutually reachable (`SameSCC`). -/
private theorem certFacts_comp_sameSCC {g : CallGraph} {fnIdx : FnIndex} {entry : FnId}
    {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray fnIdx entry cert)
    {c : Nat} (hc : c < cert.comps.size) {u v : Nat} {fnU fnV : FunctionSummary}
    (hGetU : g.functions.toArray[u]? = some fnU) (hGetV : g.functions.toArray[v]? = some fnV)
    (hCu : cert.compOf[u]? = some (some c)) (hCv : cert.compOf[v]? = some (some c)) :
    SameSCC g fnU.id fnV.id := by
  have huLt : u < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGetU).1
  have hvLt : v < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGetV).1
  obtain ⟨r, rest, hComp, hAll, _⟩ := hf.comp_valid c hc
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
private theorem certFacts_reachable_le {g : CallGraph} {fnIdx : FnIndex} {entry : FnId}
    {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray fnIdx entry cert)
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
    obtain ⟨r, rest, hCompGet, hAll, _⟩ := hf.comp_valid cu hCuLt
    have hUMem' : u ∈ r :: rest := (array_getD_eq_of_getElem? hCompGet) ▸ hUMem
    obtain ⟨w, fnW, cw, _, hGetW, hIdW, hCompW, hCwCond⟩ :=
      (hAll u hUMem').2.2 fnU hGet _ ov hCall
    have hCwLe : cw ≤ cu := by
      cases hCyc : cert.isCyclic.getD cu false <;> simp [hCyc] at hCwCond <;> omega
    obtain ⟨v, fnV, cv, hGetV, hIdV, hCompV, hCvLe⟩ := ih w fnW cw hGetW hIdW hCompW
    exact ⟨v, fnV, cv, hGetV, hIdV, hCompV, Nat.le_trans hCvLe hCwLe⟩

/-- Exact SCC membership: any function mutually reachable with `u ∈ cert.comps[c]` lies in the
same component `c`. -/
private theorem certFacts_sameSCC_in_comp {g : CallGraph} {fnIdx : FnIndex} {entry : FnId}
    {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray fnIdx entry cert)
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

private theorem scanNodeCalls_mono (fnIdx : FnIndex) (compOf : Array (Option Nat))
    (bounds : Array Nat) (c fb : Nat)
    (sites : List CallSite) (e0 i0 : Nat) :
    e0 ≤ (scanNodeCalls fnIdx compOf bounds c fb sites e0 i0).1 ∧
    i0 ≤ (scanNodeCalls fnIdx compOf bounds c fb sites e0 i0).2 := by
  induction sites generalizing e0 i0 with
  | nil => exact ⟨Nat.le_refl _, Nat.le_refl _⟩
  | cons site rest ih =>
    cases site with
    | indirect =>
      simp only [scanNodeCalls]
      exact ih e0 i0
    | foreign sym ov bound =>
      cases bound with
      | none =>
        simp only [scanNodeCalls]
        exact ih e0 i0
      | some pair =>
        simp only [scanNodeCalls]
        have h := ih (max e0 (ov + pair.1)) i0
        exact ⟨Nat.le_trans (Nat.le_max_left _ _) h.1, h.2⟩
    | direct callee ov =>
      simp only [scanNodeCalls]
      cases fnIdx.lookup callee with
      | none => exact ih e0 i0
      | some v =>
        dsimp only
        cases compOf[v]? with
        | none => exact ih e0 i0
        | some opt =>
          cases opt with
          | none => exact ih e0 i0
          | some cv =>
            dsimp only
            by_cases hEq : cv = c
            · simp only [hEq, beq_self_eq_true, ↓reduceIte]
              have h := ih e0 (max i0 (fb + ov))
              exact ⟨h.1, Nat.le_trans (Nat.le_max_left _ _) h.2⟩
            · have hBeq : (cv == c) = false := beq_eq_false_iff_ne.mpr hEq
              simp only [hBeq, Bool.false_eq_true, ↓reduceIte]
              have h := ih (max e0 (ov + bounds.getD cv 0)) i0
              exact ⟨Nat.le_trans (Nat.le_max_left _ _) h.1, h.2⟩

private theorem scanNodeCalls_foreign_le {fnIdx : FnIndex} {compOf : Array (Option Nat)}
    {bounds : Array Nat} {c fb : Nat}
    {sites : List CallSite} {e0 i0 : Nat}
    {sym : String} {ov fbytes : Nat} {prem : PremiseId}
    (hMem : CallSite.foreign sym ov (some (fbytes, prem)) ∈ sites) :
    ov + fbytes ≤ (scanNodeCalls fnIdx compOf bounds c fb sites e0 i0).1 := by
  induction sites generalizing e0 i0 with
  | nil => cases hMem
  | cons site rest ih =>
    rcases List.mem_cons.mp hMem with rfl | hIn
    · simp only [scanNodeCalls]
      exact Nat.le_trans (Nat.le_max_right _ _)
        (scanNodeCalls_mono fnIdx compOf bounds c fb rest _ _).1
    · cases site with
      | indirect => simp only [scanNodeCalls]; exact ih hIn
      | foreign _ _ bound =>
        cases bound with
        | none => simp only [scanNodeCalls]; exact ih hIn
        | some _ => simp only [scanNodeCalls]; exact ih hIn
      | direct callee _ =>
        simp only [scanNodeCalls]
        cases fnIdx.lookup callee with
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

private theorem scanNodeCalls_direct_in_le {fnIdx : FnIndex} {compOf : Array (Option Nat)}
    {bounds : Array Nat} {c fb : Nat}
    {sites : List CallSite} {e0 i0 : Nat}
    {callee : FnId} {ov v : Nat}
    (hMem : CallSite.direct callee ov ∈ sites)
    (hIdx : fnIdx.lookup callee = some v) (hComp : compOf[v]? = some (some c)) :
    fb + ov ≤ (scanNodeCalls fnIdx compOf bounds c fb sites e0 i0).2 := by
  induction sites generalizing e0 i0 with
  | nil => cases hMem
  | cons site rest ih =>
    rcases List.mem_cons.mp hMem with rfl | hIn
    · simp only [scanNodeCalls, hIdx, hComp, beq_self_eq_true, ↓reduceIte]
      exact Nat.le_trans (Nat.le_max_right _ _)
        (scanNodeCalls_mono fnIdx compOf bounds c fb rest _ _).2
    · cases site with
      | indirect => simp only [scanNodeCalls]; exact ih hIn
      | foreign _ _ bound =>
        cases bound with
        | none => simp only [scanNodeCalls]; exact ih hIn
        | some _ => simp only [scanNodeCalls]; exact ih hIn
      | direct callee' _ =>
        simp only [scanNodeCalls]
        cases fnIdx.lookup callee' with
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

private theorem scanNodeCalls_direct_out_le {fnIdx : FnIndex}
    {compOf : Array (Option Nat)} {bounds : Array Nat}
    {c fb : Nat} {sites : List CallSite} {e0 i0 : Nat}
    {callee : FnId} {ov v cv : Nat}
    (hMem : CallSite.direct callee ov ∈ sites)
    (hIdx : fnIdx.lookup callee = some v) (hComp : compOf[v]? = some (some cv)) (hNe : cv ≠ c) :
    ov + bounds.getD cv 0 ≤ (scanNodeCalls fnIdx compOf bounds c fb sites e0 i0).1 := by
  induction sites generalizing e0 i0 with
  | nil => cases hMem
  | cons site rest ih =>
    rcases List.mem_cons.mp hMem with rfl | hIn
    · simp only [scanNodeCalls, hIdx, hComp, beq_eq_false_iff_ne.mpr hNe, Bool.false_eq_true, ↓reduceIte]
      exact Nat.le_trans (Nat.le_max_right _ _)
        (scanNodeCalls_mono fnIdx compOf bounds c fb rest _ _).1
    · cases site with
      | indirect => simp only [scanNodeCalls]; exact ih hIn
      | foreign _ _ bound =>
        cases bound with
        | none => simp only [scanNodeCalls]; exact ih hIn
        | some _ => simp only [scanNodeCalls]; exact ih hIn
      | direct callee' _ =>
        simp only [scanNodeCalls]
        cases fnIdx.lookup callee' with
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

private theorem scanCompMembers_mono (fns : Array FunctionSummary) (fnIdx : FnIndex)
    (compOf : Array (Option Nat)) (bounds : Array Nat)
    (c : Nat) (members : List Nat) (e0 i0 : Nat) :
    e0 ≤ (scanCompMembers fns fnIdx compOf bounds c members e0 i0).1 ∧
    i0 ≤ (scanCompMembers fns fnIdx compOf bounds c members e0 i0).2 := by
  induction members generalizing e0 i0 with
  | nil => exact ⟨Nat.le_refl _, Nat.le_refl _⟩
  | cons u us ih =>
    unfold scanCompMembers
    cases fns[u]? with
    | none => exact ih e0 i0
    | some fn =>
      have h := ih
        (max e0 (fn.frameBytes + (scanNodeCalls fnIdx compOf bounds c fn.frameBytes fn.calls 0 0).1))
        (max i0 (scanNodeCalls fnIdx compOf bounds c fn.frameBytes fn.calls 0 0).2)
      exact ⟨Nat.le_trans (Nat.le_max_left _ _) h.1, Nat.le_trans (Nat.le_max_left _ _) h.2⟩

private theorem scanCompMembers_mem_le {fns : Array FunctionSummary} {fnIdx : FnIndex}
    {compOf : Array (Option Nat)} {bounds : Array Nat} {c : Nat}
    {members : List Nat} {e0 i0 : Nat}
    {u : Nat} {fn : FunctionSummary} (hMem : u ∈ members) (hGet : fns[u]? = some fn) :
    fn.frameBytes + (scanNodeCalls fnIdx compOf bounds c fn.frameBytes fn.calls 0 0).1 ≤
      (scanCompMembers fns fnIdx compOf bounds c members e0 i0).1 ∧
    (scanNodeCalls fnIdx compOf bounds c fn.frameBytes fn.calls 0 0).2 ≤
      (scanCompMembers fns fnIdx compOf bounds c members e0 i0).2 := by
  induction members generalizing e0 i0 with
  | nil => cases hMem
  | cons x xs ih =>
    rcases List.mem_cons.mp hMem with rfl | hIn
    · unfold scanCompMembers
      rw [hGet]
      dsimp only
      have hMono := scanCompMembers_mono fns fnIdx compOf bounds c xs
        (max e0 (fn.frameBytes + (scanNodeCalls fnIdx compOf bounds c fn.frameBytes fn.calls 0 0).1))
        (max i0 (scanNodeCalls fnIdx compOf bounds c fn.frameBytes fn.calls 0 0).2)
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

private theorem scanNodeCalls_bounds_agree {fnIdx : FnIndex} {compOf : Array (Option Nat)}
    {b1 b2 : Array Nat} {c fb : Nat}
    (hAgree : ∀ k < c, b1.getD k 0 = b2.getD k 0)
    (sites : List CallSite)
    (hSiteLt : ∀ callee ov, CallSite.direct callee ov ∈ sites →
      ∀ v cv, fnIdx.lookup callee = some v → compOf[v]? = some (some cv) → cv ≤ c)
    (e0 i0 : Nat) :
    (scanNodeCalls fnIdx compOf b1 c fb sites e0 i0).1 =
      (scanNodeCalls fnIdx compOf b2 c fb sites e0 i0).1 ∧
    (scanNodeCalls fnIdx compOf b1 c fb sites e0 i0).2 =
      (scanNodeCalls fnIdx compOf b2 c fb sites e0 i0).2 := by
  induction sites generalizing e0 i0 with
  | nil => exact ⟨rfl, rfl⟩
  | cons site rest ih =>
    have hRest : ∀ callee ov, CallSite.direct callee ov ∈ rest →
        ∀ v cv, fnIdx.lookup callee = some v → compOf[v]? = some (some cv) → cv ≤ c :=
      fun callee ov hM => hSiteLt callee ov (List.mem_cons_of_mem _ hM)
    cases site with
    | indirect => simp only [scanNodeCalls]; exact ih hRest e0 i0
    | foreign _ _ bound =>
      cases bound with
      | none => simp only [scanNodeCalls]; exact ih hRest e0 i0
      | some _ => simp only [scanNodeCalls]; exact ih hRest _ _
    | direct callee ov =>
      simp only [scanNodeCalls]
      cases hIdx : fnIdx.lookup callee with
      | none => exact ih hRest e0 i0
      | some v =>
        dsimp only
        cases hComp : compOf[v]? with
        | none => exact ih hRest e0 i0
        | some opt =>
          cases opt with
          | none => exact ih hRest e0 i0
          | some cv =>
            dsimp only
            by_cases hEq : cv = c
            · simp only [hEq, beq_self_eq_true, ↓reduceIte]
              exact ih hRest _ _
            · have hLe := hSiteLt callee ov (List.Mem.head _) v cv hIdx hComp
              have hLt : cv < c := by omega
              simp only [beq_eq_false_iff_ne.mpr hEq, Bool.false_eq_true, ↓reduceIte, hAgree cv hLt]
              exact ih hRest _ _

private theorem scanCompMembers_bounds_agree {fns : Array FunctionSummary} {fnIdx : FnIndex}
    {compOf : Array (Option Nat)} {b1 b2 : Array Nat} {c : Nat}
    (hAgree : ∀ k < c, b1.getD k 0 = b2.getD k 0)
    (members : List Nat)
    (hMemLt : ∀ u ∈ members, ∀ fn, fns[u]? = some fn →
      ∀ callee ov, CallSite.direct callee ov ∈ fn.calls →
      ∀ v cv, fnIdx.lookup callee = some v → compOf[v]? = some (some cv) → cv ≤ c)
    (e0 i0 : Nat) :
    (scanCompMembers fns fnIdx compOf b1 c members e0 i0).1 =
      (scanCompMembers fns fnIdx compOf b2 c members e0 i0).1 ∧
    (scanCompMembers fns fnIdx compOf b1 c members e0 i0).2 =
      (scanCompMembers fns fnIdx compOf b2 c members e0 i0).2 := by
  induction members generalizing e0 i0 with
  | nil => exact ⟨rfl, rfl⟩
  | cons u us ih =>
    have hRest : ∀ u' ∈ us, ∀ fn, fns[u']? = some fn →
        ∀ callee ov, CallSite.direct callee ov ∈ fn.calls →
        ∀ v cv, fnIdx.lookup callee = some v → compOf[v]? = some (some cv) → cv ≤ c :=
      fun u' hM => hMemLt u' (List.mem_cons_of_mem _ hM)
    unfold scanCompMembers
    cases hGet : fns[u]? with
    | none => exact ih hRest e0 i0
    | some fn =>
      dsimp only
      have hNode := scanNodeCalls_bounds_agree (fb := fn.frameBytes)
        hAgree fn.calls (hMemLt u (List.Mem.head _) fn hGet) 0 0
      rw [hNode.1, hNode.2]
      exact ih hRest _ _

private theorem array_getD_push_lt {α : Type _} (a : Array α) (x d : α) {k : Nat} (hk : k < a.size) :
    (a.push x).getD k d = a.getD k d := by
  have hk' : k < a.size + 1 := Nat.lt_trans hk (Nat.lt_succ_self _)
  simp [Array.getD, hk, hk', Array.getElem_push_lt hk]

private theorem array_getD_push_eq {α : Type _} (a : Array α) (x d : α) :
    (a.push x).getD a.size d = x := by
  simp [Array.getD, Array.getElem_push_eq]

private theorem evalComps_prefix {fns : Array FunctionSummary} {fnIdx : FnIndex}
    {cert : CondensationCert} {c fuel : Nat} {b0 bFinal : Array Nat}
    (hEval : evalComps fns fnIdx cert c fuel b0 = .ok bFinal) :
    bFinal.size = b0.size + fuel ∧
    (∀ k < b0.size, bFinal.getD k 0 = b0.getD k 0) ∧
    (∀ i < fuel, ∃ bStep cb,
      bStep.size = b0.size + i ∧
      (∀ k < b0.size + i, bFinal.getD k 0 = bStep.getD k 0) ∧
      evalOneComp fns fnIdx cert bStep (c + i) = .ok cb ∧
      bFinal.getD (b0.size + i) 0 = cb) := by
  induction fuel generalizing c b0 with
  | zero =>
    unfold evalComps at hEval
    cases hEval
    refine ⟨by omega, fun _ _ => rfl, fun i hi => by omega⟩
  | succ fuel' ih =>
    unfold evalComps at hEval
    cases hOne : evalOneComp fns fnIdx cert b0 c with
    | error e => simp [hOne] at hEval
    | ok cb =>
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
          refine ⟨b0, cb, by omega, ?_, by simpa using hOne, ?_⟩
          · intro k hk
            have h1 := hPres k (by omega)
            rw [h1, array_getD_push_lt b0 cb 0 (by omega)]
          · have h1 := hPres b0.size (by omega)
            rw [Nat.add_zero, h1, array_getD_push_eq]
        | succ i' =>
          obtain ⟨bStep, cb', hBSz, hBPres, hStepOne, hBVal⟩ := hSteps i' (by omega)
          refine ⟨bStep, cb', by omega, ?_, ?_, ?_⟩
          · intro k hk
            exact hBPres k (by omega)
          · have hIdx : c + (i' + 1) = c + 1 + i' := by omega
            rw [hIdx]; exact hStepOne
          · have hIdx : b0.size + (i' + 1) = (b0.push cb).size + i' := by omega
            rw [hIdx]; exact hBVal

private theorem evalComps_spec {fns : Array FunctionSummary} {fnIdx : FnIndex} {entry : FnId}
    {cert : CondensationCert} (hf : CertFacts fns fnIdx entry cert)
    {bFinal : Array Nat}
    (hEval : evalComps fns fnIdx cert 0 cert.comps.size #[] = .ok bFinal) :
    ∀ c < cert.comps.size,
      let members := cert.comps.getD c []
      let scan := scanCompMembers fns fnIdx cert.compOf bFinal c members 0 0
      (cert.isCyclic.getD c false = false → bFinal.getD c 0 = scan.1) ∧
      (cert.isCyclic.getD c false = true →
        ∃ vid maxDepth,
          collectComponentVariants fns members = [(vid, maxDepth)] ∧
          bFinal.getD c 0 = maxDepth * scan.2 + scan.1) := by
  obtain ⟨_, _, hSteps⟩ := evalComps_prefix hEval
  intro c hc
  obtain ⟨bStep, cb, _, hBPres, hOne, hBVal⟩ := hSteps c hc
  simp only [Nat.zero_add, Array.size_empty] at hBPres hOne hBVal
  obtain ⟨r, rest, hCompGet, hAll, _⟩ := hf.comp_valid c hc
  have hMembersEq : cert.comps.getD c [] = r :: rest := array_getD_eq_of_getElem? hCompGet
  have hMemLt : ∀ u ∈ cert.comps.getD c [], ∀ fn, fns[u]? = some fn →
      ∀ callee ov, CallSite.direct callee ov ∈ fn.calls →
      ∀ v cv, fnIdx.lookup callee = some v → cert.compOf[v]? = some (some cv) → cv ≤ c := by
    intro u hUMem fn hGet callee ov hCall v cv hIdx hCompV
    obtain ⟨v', _, cv', hIdx', _, _, hCompV', hCond⟩ :=
      (hAll u (hMembersEq ▸ hUMem)).2.2 fn hGet callee ov hCall
    rw [hIdx] at hIdx'; cases Option.some.inj hIdx'
    rw [hCompV] at hCompV'; cases Option.some.inj (Option.some.inj hCompV')
    cases hCyc : cert.isCyclic.getD c false <;> simp [hCyc] at hCond <;> omega
  have hAgree : ∀ k < c, bStep.getD k 0 = bFinal.getD k 0 :=
    fun k hk => (hBPres k hk).symm
  have hScanEq := scanCompMembers_bounds_agree hAgree (cert.comps.getD c []) hMemLt 0 0
  unfold evalOneComp at hOne
  dsimp only at hOne
  rw [hScanEq.1, hScanEq.2] at hOne
  constructor
  · intro hFalse
    simp only [hFalse, Bool.false_eq_true, ↓reduceIte, Except.ok.injEq] at hOne
    rw [hBVal, ← hOne]
  · intro hTrue
    simp only [hTrue, ↓reduceIte] at hOne
    cases hVars : collectComponentVariants fns (cert.comps.getD c []) with
    | nil => simp only [hVars] at hOne; cases hOne
    | cons first tail =>
      cases tail with
      | nil =>
        rcases first with ⟨vid, maxDepth⟩
        simp only [hVars, Except.ok.injEq] at hOne
        exact ⟨vid, maxDepth, rfl, by rw [hBVal, ← hOne]⟩
      | cons _ _ => simp only [hVars] at hOne; cases hOne

/-- Peel the maximal leading contiguous run of frames in `cs` that stay inside component `c`. -/
private theorem peelInSCCRun {g : CallGraph} {fnIdx : FnIndex} {entry : FnId}
    {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray fnIdx entry cert)
    {bFinal : Array Nat}
    {c : Nat} (hc : c < cert.comps.size)
    (cs : CallStack) (hValid : cs.Valid g) :
    ∀ (u : Nat) (fnU : FunctionSummary),
      g.functions.toArray[u]? = some fnU →
      fnU.id = cs.root →
      cert.compOf[u]? = some (some c) →
      let members := cert.comps.getD c []
      let scan := scanCompMembers g.functions.toArray fnIdx cert.compOf bFinal c members 0 0
      ∃ (k exitBytes : Nat),
        InSCCPrefix g fnU.id cs k ∧
        cs.totalBytes ≤ k * scan.2 + exitBytes ∧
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
    have hMemLe := scanCompMembers_mem_le (fnIdx := fnIdx) (compOf := cert.compOf)
      (bounds := bFinal) (c := c) (e0 := 0) (i0 := 0) huMem hGetU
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
    have hMemLe := scanCompMembers_mem_le (fnIdx := fnIdx) (compOf := cert.compOf)
      (bounds := bFinal) (c := c) (e0 := 0) (i0 := 0) huMem hGetU
    have hForLe := scanNodeCalls_foreign_le (fnIdx := fnIdx) (compOf := cert.compOf)
      (bounds := bFinal) (c := c) (fb := fnU.frameBytes)
      (e0 := 0) (i0 := 0) hCallMem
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
    obtain ⟨r, restM, hCompGet, hAll, _⟩ := hf.comp_valid c hc
    obtain ⟨v, fnV, cv, hIdxV, hGetV, hIdV, hCompV, hCvCond⟩ :=
      (hAll u ((array_getD_eq_of_getElem? hCompGet) ▸ huMem)).2.2 fnU hGetU _ ov hCallMem
    have hMemLe := scanCompMembers_mem_le (fnIdx := fnIdx) (compOf := cert.compOf)
      (bounds := bFinal) (c := c) (e0 := 0) (i0 := 0) huMem hGetU
    by_cases hSameC : cv = c
    · subst hSameC
      have hCycTrue : cert.isCyclic.getD cv false = true := by
        cases hC : cert.isCyclic.getD cv false
        · simp [hC] at hCvCond
        · rfl
      have hInLe := scanNodeCalls_direct_in_le (bounds := bFinal)
        (fb := fnU.frameBytes) (e0 := 0) (i0 := 0) hCallMem hIdxV hCompV
      have hEdgeCost : live + ov ≤
          (scanCompMembers g.functions.toArray fnIdx cert.compOf bFinal cv
            (cert.comps.getD cv []) 0 0).2 := by omega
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
      have hOutLe := scanNodeCalls_direct_out_le (bounds := bFinal)
        (fb := fnU.frameBytes) (e0 := 0) (i0 := 0) hCallMem hIdxV hCompV hSameC
      refine ⟨0, live + ov + rest.totalBytes,
        .single (.frame fn live ov rest) (hIdU ▸ SameSCC.refl g fn), ?_, .inl rfl, .inr ?_⟩
      · simp [CallStack.totalBytes]
      · exact ⟨fnU.frameBytes + ov, v, fnV, cv, rest, hGetV, hIdV, hCompV, hCvLt,
          hRestValid, fun hRecCs => hRecCs.2, by omega, by omega⟩

/-- Strong-induction soundness over the topological condensation DAG. -/
private theorem comp_bound_sound {g : CallGraph} {fnIdx : FnIndex} {entry : FnId}
    {cert : CondensationCert}
    (hNodup : (g.functions.map FunctionSummary.id).Nodup)
    (hf : CertFacts g.functions.toArray fnIdx entry cert)
    {bFinal : Array Nat}
    (hEval : evalComps g.functions.toArray fnIdx cert 0 cert.comps.size #[] = .ok bFinal) :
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
        (scanCompMembers g.functions.toArray fnIdx cert.compOf bFinal c
          (cert.comps.getD c []) 0 0).1 := by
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
      have hMulLe : k * (scanCompMembers g.functions.toArray fnIdx cert.compOf bFinal c
          (cert.comps.getD c []) 0 0).2 ≤
          maxDepth * (scanCompMembers g.functions.toArray fnIdx cert.compOf bFinal c
          (cert.comps.getD c []) 0 0).2 :=
        Nat.mul_le_mul_right _ hkLe
      omega

/-- What a successful `analyzeCallGraph` run establishes: the identifiers are distinct, the
certificate passed `certValidAt` against the index the analysis built from `g` (`CertFacts`),
`evalComps` returned the component bounds, and the report is the entry component's bound with
the deduplicated premises of the certified components. Both the byte-bound and the premise theorems below start from this one inversion. -/
private theorem analyzeCallGraph_ok_inv {g : CallGraph} {entry : FnId} {report : StackBoundReport}
    (hAnalyze : analyzeCallGraph g entry = .ok report) :
    ∃ fnIdx cert bFinal, (g.functions.map FunctionSummary.id).Nodup ∧
      CertFacts g.functions.toArray fnIdx entry cert ∧
      evalComps g.functions.toArray fnIdx cert 0 cert.comps.size #[] = .ok bFinal ∧
      report.boundBytes = bFinal.getD cert.entryComp 0 ∧
      report.premises = dedupPremises (certPremiseOccs g.functions.toArray cert.comps) := by
  unfold analyzeCallGraph at hAnalyze
  cases hIdx : buildFnIndex g.functions.toArray with
  | error dup => simp [hIdx] at hAnalyze
  | ok fnIdx =>
    simp only [hIdx] at hAnalyze
    obtain ⟨hNodup, hIdxSound⟩ := buildFnIndex_ok hIdx
    cases hEnt : fnIdx.lookup entry with
    | none => simp [hEnt] at hAnalyze
    | some entryIdx =>
      simp only [hEnt] at hAnalyze
      cases hBuild : buildCondensation g.functions.toArray fnIdx entryIdx with
      | error e => simp [hBuild] at hAnalyze
      | ok cert =>
        simp only [hBuild] at hAnalyze
        cases hCert : certValidAt g.functions.toArray fnIdx entry cert with
        | false => simp [hCert] at hAnalyze
        | true =>
          simp only [hCert, ↓reduceIte] at hAnalyze
          cases hEval : evalComps g.functions.toArray fnIdx cert 0 cert.comps.size #[] with
          | error e => simp [hEval] at hAnalyze
          | ok bFinal =>
            simp only [hEval, Except.ok.injEq] at hAnalyze
            subst hAnalyze
            exact ⟨fnIdx, cert, bFinal, hNodup, certValid_facts hIdxSound hCert, hEval, rfl, rfl⟩

/-- General multi-frame call-stack soundness theorem (order-independent, SCC-based):
if `analyzeCallGraph g entry = .ok report`, then every valid dynamic `CallStack` rooted at `entry`
whose contiguous in-SCC runs obey OD82 per-component recursion bounds (`CallStack.RespectsRecursion`)
uses at most `report.boundBytes` bytes. -/
theorem analyzeCallGraph_sound {g : CallGraph} {entry : FnId} {report : StackBoundReport}
    (hAnalyze : analyzeCallGraph g entry = .ok report)
    {cs : CallStack} (hRoot : cs.root = entry)
    (hValid : cs.Valid g) (hRec : cs.RespectsRecursion g) :
    cs.totalBytes ≤ report.boundBytes := by
  obtain ⟨_, cert, _, hNodup, hf, hEval, hBound, _⟩ := analyzeCallGraph_ok_inv hAnalyze
  obtain ⟨fnE, hGetE, hIdE⟩ := hf.entry_id
  rw [hBound]
  exact comp_bound_sound hNodup hf hEval cert.entryComp hf.entryComp_lt
    cs cert.entryIdx fnE hValid hRec hGetE (hIdE.trans hRoot.symm) hf.entry_comp

private theorem mem_getD_set! {α : Type} {a : Array (List α)} {i b : Nat} {v : List α} {x : α}
    (h : x ∈ (a.set! i v).getD b []) : x ∈ v ∨ x ∈ a.getD b [] := by
  simp only [Array.set!, Array.getD_eq_getD_getElem?, Array.getElem?_setIfInBounds] at h ⊢
  split at h
  · split at h
    · exact .inl (by simpa using h)
    · simp at h
  · exact .inr h

private theorem mem_getD_replicate {α : Type} {n b : Nat} {x : α}
    (h : x ∈ (Array.replicate n ([] : List α)).getD b []) : False := by
  simp only [Array.getD_eq_getD_getElem?, Array.getElem?_replicate] at h
  split at h <;> simp at h

private theorem dedupPremises_go_mem (cap : Nat) :
    ∀ (ps : List PremiseId) (seen : Array (List PremiseId)) (revAcc : List PremiseId),
      (∀ b x, x ∈ seen.getD b [] → x ∈ revAcc) →
      ∀ p, p ∈ dedupPremises.go cap ps seen revAcc ↔ p ∈ revAcc ∨ p ∈ ps := by
  intro ps
  induction ps with
  | nil => intro seen revAcc _ p; simp [dedupPremises.go]
  | cons q rest ih =>
    intro seen revAcc hInv p
    unfold dedupPremises.go
    dsimp only
    split
    · rename_i hHit
      have hq : q ∈ revAcc := hInv _ q (List.contains_iff_mem.mp hHit)
      rw [ih seen revAcc hInv p]
      constructor
      · rintro (h | h)
        · exact .inl h
        · exact .inr (List.mem_cons_of_mem _ h)
      · rintro (h | h)
        · exact .inl h
        · rcases List.mem_cons.mp h with rfl | h
          · exact .inl hq
          · exact .inr h
    · have hInv' : ∀ b x,
          x ∈ (seen.set! ((hashPremiseId q).toNat % cap)
            (q :: seen.getD ((hashPremiseId q).toNat % cap) [])).getD b [] →
          x ∈ q :: revAcc := by
        intro b x hx
        rcases mem_getD_set! hx with hx | hx
        · rcases List.mem_cons.mp hx with rfl | hx
          · exact List.mem_cons_self
          · exact List.mem_cons_of_mem _ (hInv _ x hx)
        · exact List.mem_cons_of_mem _ (hInv _ x hx)
      rw [ih _ _ hInv' p]
      simp only [List.mem_cons]
      constructor
      · rintro ((h | h) | h)
        · exact .inr (.inl h)
        · exact .inl h
        · exact .inr (.inr h)
      · rintro (h | h | h)
        · exact .inl (.inr h)
        · exact .inl (.inl h)
        · exact .inr h

/-- `dedupPremises` neither invents nor drops a premise: its output has exactly the members of
its input. (Duplicate freedom of the output is checked by controls, not proved.) -/
theorem mem_dedupPremises (ps : List PremiseId) (p : PremiseId) :
    p ∈ dedupPremises ps ↔ p ∈ ps := by
  unfold dedupPremises
  rw [dedupPremises_go_mem _ ps _ [] (fun _ _ hx => (mem_getD_replicate hx).elim) p]
  simp

theorem mem_sitePremises {calls : List CallSite} {p : PremiseId} :
    p ∈ sitePremises calls ↔ ∃ sym ov fb, CallSite.foreign sym ov (some (fb, p)) ∈ calls := by
  unfold sitePremises
  rw [List.mem_filterMap]
  constructor
  · rintro ⟨site, hMem, hEq⟩
    rcases site with ⟨_, _⟩ | _ | ⟨sym, ov, _ | ⟨fb, q⟩⟩
    · simp at hEq
    · simp at hEq
    · simp at hEq
    · simp only [Option.some.injEq] at hEq
      subst hEq
      exact ⟨sym, ov, fb, hMem⟩
  · rintro ⟨sym, ov, fb, h⟩
    exact ⟨_, h, rfl⟩

/-- Every modelled foreign call site of every member of component `c` contributes its premise. -/
private theorem mem_certPremiseOccs_of_member {fns : Array FunctionSummary}
    {comps : Array (List Nat)} {c u : Nat} {fn : FunctionSummary} {sym : String} {ov fb : Nat}
    {p : PremiseId} (hc : c < comps.size) (hu : u ∈ comps.getD c []) (hGet : fns[u]? = some fn)
    (hSite : CallSite.foreign sym ov (some (fb, p)) ∈ fn.calls) :
    p ∈ certPremiseOccs fns comps := by
  unfold certPremiseOccs
  rw [List.mem_flatMap]
  refine ⟨comps.getD c [], ?_, ?_⟩
  · rw [Array.getD_eq_getD_getElem?, Array.getElem?_eq_getElem hc, Option.getD_some]
    exact List.mem_reverse.mpr (Array.getElem_mem_toList hc)
  · rw [List.mem_flatMap]
    refine ⟨u, hu, ?_⟩
    simp only [hGet]
    exact mem_sitePremises.mpr ⟨sym, ov, fb, hSite⟩

/-- Every entry of `certPremiseOccs` is the premise of a modelled foreign call site of some
function of `fns`. -/
private theorem certPremiseOccs_declared {fns : Array FunctionSummary} {comps : Array (List Nat)}
    {p : PremiseId} (h : p ∈ certPremiseOccs fns comps) :
    ∃ u : Nat, ∃ fn : FunctionSummary, ∃ sym ov fb, fns[u]? = some fn ∧
      CallSite.foreign sym ov (some (fb, p)) ∈ fn.calls := by
  unfold certPremiseOccs at h
  obtain ⟨members, _, hm⟩ := List.mem_flatMap.mp h
  obtain ⟨u, _, hu⟩ := List.mem_flatMap.mp hm
  cases hGet : fns[u]? with
  | none => simp [hGet] at hu
  | some fn =>
    simp only [hGet] at hu
    obtain ⟨sym, ov, fb, hS⟩ := mem_sitePremises.mp hu
    exact ⟨u, fn, sym, ov, fb, hGet, hS⟩

/-- Premise completeness, for every call graph: a successful analysis reports the premise of every
modelled foreign call site of every function reachable from `entry`. -/
theorem analyzeCallGraph_premises_complete {g : CallGraph} {entry : FnId}
    {report : StackBoundReport} (hAnalyze : analyzeCallGraph g entry = .ok report)
    {p : PremiseId} (hP : ReachableForeignPremise g entry p) : p ∈ report.premises := by
  obtain ⟨_, cert, _, hNodup, hf, _, _, hPrem⟩ := analyzeCallGraph_ok_inv hAnalyze
  obtain ⟨uId, fn, sym, ov, fb, hReach, hLook, hSite⟩ := hP
  rw [hPrem, mem_dedupPremises]
  obtain ⟨fnE, hGetE, hIdE⟩ := hf.entry_id
  obtain ⟨v, fnV, cv, hGetV, hIdV, hCompV, _⟩ :=
    certFacts_reachable_le hNodup hf hReach cert.entryIdx fnE cert.entryComp hGetE hIdE
      hf.entry_comp
  have hvLt : v < g.functions.toArray.size := (Array.getElem?_eq_some_iff.mp hGetV).1
  obtain ⟨hcv, hvMem⟩ := hf.compOf_mem v hvLt cv hCompV
  have hLookV := lookup_of_getElem? hNodup hGetV
  rw [hIdV, hLook] at hLookV
  cases hLookV
  exact mem_certPremiseOccs_of_member hcv hvMem hGetV hSite

/-- Every premise a successful analysis reports is the premise of a modelled foreign call site of
some function of `g`. (Not proved: that the function is reachable from `entry`. The producer only
puts reachable functions in its certificate, but `certValid` does not check reachability of every
component, so this direction is stated over `g`.) -/
theorem analyzeCallGraph_premises_declared {g : CallGraph} {entry : FnId}
    {report : StackBoundReport} (hAnalyze : analyzeCallGraph g entry = .ok report)
    {p : PremiseId} (hp : p ∈ report.premises) :
    ∃ fn ∈ g.functions, ∃ sym ov fb, CallSite.foreign sym ov (some (fb, p)) ∈ fn.calls := by
  obtain ⟨_, cert, _, _, _, _, _, hPrem⟩ := analyzeCallGraph_ok_inv hAnalyze
  rw [hPrem, mem_dedupPremises] at hp
  obtain ⟨u, fn, sym, ov, fb, hGet, hS⟩ := certPremiseOccs_declared hp
  rw [array_getElem?_toArray] at hGet
  exact ⟨fn, List.mem_of_getElem? hGet, sym, ov, fb, hS⟩

/-- What a successful `analyzeWithSource` run establishes: the skeleton instantiated to `g`,
`analyzeCallGraph g entry` succeeded with `raw`, and the report is `raw` with the source premises
appended and deduplicated. -/
private theorem analyzeWithSource_ok_inv {Fn : Type} {source : FrameSizeSource Fn}
    {skeleton : CallGraphSkeleton Fn} {entry : FnId} {report : StackBoundReport}
    (hAnalyze : analyzeWithSource source skeleton entry = .ok report) :
    ∃ g raw, instantiateCallGraph source skeleton = .ok g ∧ analyzeCallGraph g entry = .ok raw ∧
      report = { raw with premises := dedupPremises (raw.premises ++ source.sourcePremises) } := by
  unfold analyzeWithSource at hAnalyze
  cases hInst : instantiateCallGraph source skeleton with
  | error e => simp [hInst] at hAnalyze
  | ok g =>
    simp only [hInst] at hAnalyze
    cases hGraph : analyzeCallGraph g entry with
    | error e => simp [hGraph] at hAnalyze
    | ok raw =>
      simp only [hGraph, Except.ok.injEq] at hAnalyze
      exact ⟨g, raw, rfl, hGraph, hAnalyze.symm⟩

/-- Backend-parametric soundness corollary: if `analyzeWithSource source skeleton entry = .ok report`,
then for the instantiated call graph `g`, every valid recursion-respecting `CallStack` rooted at
`entry` uses at most `report.boundBytes` bytes. -/
theorem analyzeWithSource_sound {Fn : Type} {source : FrameSizeSource Fn}
    {skeleton : CallGraphSkeleton Fn} {entry : FnId} {report : StackBoundReport}
    (hAnalyze : analyzeWithSource source skeleton entry = .ok report) :
    ∃ g, instantiateCallGraph source skeleton = .ok g ∧
      ∀ cs : CallStack, cs.root = entry → cs.Valid g → cs.RespectsRecursion g →
        cs.totalBytes ≤ report.boundBytes := by
  obtain ⟨g, _, hInst, hGraph, rfl⟩ := analyzeWithSource_ok_inv hAnalyze
  exact ⟨g, hInst, fun cs hRoot hValid hRec => analyzeCallGraph_sound hGraph hRoot hValid hRec⟩

/-- Backend-parametric premise completeness: a successful `analyzeWithSource` report carries every
premise of a modelled foreign call site reachable from `entry` in the instantiated call graph and
every premise of `source.sourcePremises`. -/
theorem analyzeWithSource_premises_complete {Fn : Type} {source : FrameSizeSource Fn}
    {skeleton : CallGraphSkeleton Fn} {entry : FnId} {report : StackBoundReport}
    (hAnalyze : analyzeWithSource source skeleton entry = .ok report) :
    ∃ g, instantiateCallGraph source skeleton = .ok g ∧
      ∀ p, ReachableForeignPremise g entry p ∨ p ∈ source.sourcePremises →
        p ∈ report.premises := by
  obtain ⟨g, _, hInst, hGraph, rfl⟩ := analyzeWithSource_ok_inv hAnalyze
  refine ⟨g, hInst, fun p hp => ?_⟩
  rw [mem_dedupPremises, List.mem_append]
  rcases hp with hp | hp
  · exact .inl (analyzeCallGraph_premises_complete hGraph hp)
  · exact .inr hp

/-- Closed-form specialization for a single leaf function (e.g. internal Slice 0 `concrete_body`):
`analyzeCallGraph ⟨[fn]⟩ fn.id = .ok ⟨fn.id, fn.frameBytes, []⟩`. -/
theorem analyzeCallGraph_singleton_leaf (fn : FunctionSummary) (hNoCalls : fn.calls = []) :
    analyzeCallGraph ⟨[fn]⟩ fn.id = .ok ⟨fn.id, fn.frameBytes, []⟩ := by
  rcases fn with ⟨id, fb, recPol, calls⟩
  dsimp only at hNoCalls
  subst hNoCalls
  have hMod : FnIndex.bucketOf 1 id = 0 := Nat.mod_one _
  simp [analyzeCallGraph, buildFnIndex, buildFnIndex.go, indexBucketCount,
    FnIndex.lookup, FnIndex.findInChain, hMod,
    buildCondensation, buildCompMeta, resolveReachable, resolveReachable.loop,
    resolveNodeCalls, resolveNodeCalls.go, tarjanLoop, popSCC,
    assignCompOf, assignCompOf.go, assignCompOf.markComp, canonicalizeComps,
    canonicalizeComps.go, buildRevInCompAdj, buildRevInCompAdj.go,
    buildRevInCompAdj.addEdges, certValidAt, certWalkOk, certHeaderOk, markCompMembers, markCompMembers.go,
    markCompMembers.markList, allRange, allRange.go, verifyAllComps, verifyCompMembers,
    verifyNodeCalls, evalComps, evalOneComp, scanCompMembers, scanNodeCalls, certOperandsOk,
    certPremiseOccs, sitePremises,
    dedupPremises, dedupPremises.go]

/-! ## 4. Project Policy Comparison (`ConcreteSpec.Project.ClauseAccepted@1`) -/

/-- Registered policy rule ID for `[policy] max-stack-bytes` clause evaluation
(`ConcreteSpec.Project.ClauseAccepted@1`, specialized to `Clause.maxStackBytes`). -/
def stackPolicyRule : RuleId := clauseRule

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

/-- Refusal produced when stack-budget policy comparison fails (analysis failure, bound exceeding
`maxStackBytes`, or an unaccepted premise). Always cites `ConcreteSpec.Project.ClauseAccepted@1`. -/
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

/-- Compare an established whole-program stack analysis outcome against `[policy] max-stack-bytes`
by calling the specification's `ConcreteSpec.Project.checkClause` directly (single source of
truth). Must only be invoked on a whole-image stack bound (never on an internal body-frame fact). -/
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

/-- Compare a whole-program `CallGraph` stack bound against `[policy] max-stack-bytes`. -/
def checkStackBudget (g : CallGraph) (entry : FnId) (maxStackBytes : Nat)
    (acceptableAssumptions : List PremiseId := []) :
    Except StackBudgetRefusal StackBudgetCertificate :=
  checkAnalysisBudget entry maxStackBytes acceptableAssumptions (analyzeCallGraph g entry)

/-- Backend-parametric policy comparison over a `CallGraphSkeleton` and a `FrameSizeSource`. -/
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
      ClauseAccepted (⟨.maxStackBytes maxStackBytes, acceptableAssumptions⟩,
        stackOnlyFacts entry analysis) := by
  rw [← checkClause_correct]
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
      ClauseAccepted (⟨.maxStackBytes maxStackBytes, acceptableAssumptions⟩,
        stackOnlyFacts entry analysis) := by
  have hAcc : ClauseAccepted (⟨.maxStackBytes maxStackBytes, acceptableAssumptions⟩,
      stackOnlyFacts entry analysis) :=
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
`ConcreteSpec.Project.ClauseAccepted` (`ConcreteSpec.Project.ClauseAccepted@1`) for
`Clause.maxStackBytes`. -/
theorem checkStackBudget_isOk_iff (g : CallGraph) (entry : FnId) (maxStackBytes : Nat)
    (acceptableAssumptions : List PremiseId := []) :
    (checkStackBudget g entry maxStackBytes acceptableAssumptions).isOk = true ↔
      ClauseAccepted (⟨.maxStackBytes maxStackBytes, acceptableAssumptions⟩,
        stackOnlyFacts entry (analyzeCallGraph g entry)) :=
  checkAnalysisBudget_isOk_iff entry maxStackBytes acceptableAssumptions (analyzeCallGraph g entry)

theorem checkStackBudget_spec {g : CallGraph} {entry : FnId} {maxStackBytes : Nat}
    {acceptableAssumptions : List PremiseId} {cert : StackBudgetCertificate}
    (h : checkStackBudget g entry maxStackBytes acceptableAssumptions = .ok cert) :
    ∃ report, analyzeCallGraph g entry = .ok report ∧
      cert = ⟨entry, report.boundBytes, maxStackBytes, report.premises⟩ ∧
      cert.boundBytes ≤ maxStackBytes ∧
      (∀ p ∈ cert.premises, p ∈ acceptableAssumptions) ∧
      ClauseAccepted (⟨.maxStackBytes maxStackBytes, acceptableAssumptions⟩,
        stackOnlyFacts entry (analyzeCallGraph g entry)) :=
  checkAnalysisBudget_ok h

/-- Policy acceptance consumes premise completeness: if `checkStackBudget` accepts `g`, the premise
of every modelled foreign call site reachable from `entry` is among `acceptableAssumptions`. -/
theorem checkStackBudget_premises_accepted {g : CallGraph} {entry : FnId} {maxStackBytes : Nat}
    {acceptableAssumptions : List PremiseId} {cert : StackBudgetCertificate}
    (h : checkStackBudget g entry maxStackBytes acceptableAssumptions = .ok cert)
    {p : PremiseId} (hP : ReachableForeignPremise g entry p) : p ∈ acceptableAssumptions := by
  obtain ⟨report, hAnalyze, hCertEq, _, hAccAll, _⟩ := checkStackBudget_spec h
  exact hAccAll p (hCertEq ▸ analyzeCallGraph_premises_complete hAnalyze hP)

/-- `checkStackBudget` refuses every call graph with a reachable modelled foreign call whose
premise is not among `acceptableAssumptions`, whatever the budget. -/
theorem checkStackBudget_refuses_unaccepted_premise {g : CallGraph} {entry : FnId}
    {maxStackBytes : Nat} {acceptableAssumptions : List PremiseId} {p : PremiseId}
    (hP : ReachableForeignPremise g entry p) (hNot : p ∉ acceptableAssumptions) :
    (checkStackBudget g entry maxStackBytes acceptableAssumptions).isOk = false := by
  cases h : checkStackBudget g entry maxStackBytes acceptableAssumptions with
  | error _ => rfl
  | ok cert => exact absurd (checkStackBudget_premises_accepted h hP) hNot

/-- End-to-end call-stack policy soundness: if `checkStackBudget` accepts `g`, then every valid
OD82-recursion-respecting dynamic `CallStack` rooted at `entry` fits within `cert.boundBytes`
and within the configured `maxStackBytes` budget, and the premise of every modelled foreign call
site reachable from `entry` is among `acceptableAssumptions`. -/
theorem checkStackBudget_callStack_sound {g : CallGraph} {entry : FnId} {maxStackBytes : Nat}
    {acceptableAssumptions : List PremiseId} {cert : StackBudgetCertificate}
    (h : checkStackBudget g entry maxStackBytes acceptableAssumptions = .ok cert)
    {cs : CallStack} (hRoot : cs.root = entry)
    (hValid : cs.Valid g) (hRec : cs.RespectsRecursion g) :
    cs.totalBytes ≤ cert.boundBytes ∧ cert.boundBytes ≤ maxStackBytes ∧
      ∀ p, ReachableForeignPremise g entry p → p ∈ acceptableAssumptions := by
  obtain ⟨report, hAnalyze, hCertEq, hBoundLe, _, _⟩ := checkStackBudget_spec h
  have hStack := analyzeCallGraph_sound hAnalyze hRoot hValid hRec
  rw [hCertEq] at hBoundLe ⊢
  exact ⟨hStack, hBoundLe, fun _ hP => checkStackBudget_premises_accepted h hP⟩

/-- Backend-parametric policy soundness: if `checkBudgetWithSource` accepts `skeleton`, then for
the instantiated call graph `g`, every valid recursion-respecting `CallStack` rooted at `entry`
(`cs.root = entry`; stacks rooted at other functions are not covered) fits within
`cert.boundBytes ≤ maxStackBytes`, `ClauseAccepted@1` holds for `Clause.maxStackBytes`, and every
premise of a modelled foreign call site reachable from `entry` in `g`, and every premise of
`source.sourcePremises`, is among `acceptableAssumptions`. -/
theorem checkBudgetWithSource_sound {Fn : Type} {source : FrameSizeSource Fn}
    {skeleton : CallGraphSkeleton Fn} {entry : FnId} {maxStackBytes : Nat}
    {acceptableAssumptions : List PremiseId} {cert : StackBudgetCertificate}
    (h : checkBudgetWithSource source skeleton entry maxStackBytes acceptableAssumptions = .ok cert) :
    ClauseAccepted (⟨.maxStackBytes maxStackBytes, acceptableAssumptions⟩,
      stackOnlyFacts entry (analyzeWithSource source skeleton entry)) ∧
    cert.boundBytes ≤ maxStackBytes ∧
    ∃ g, instantiateCallGraph source skeleton = .ok g ∧
      (∀ cs : CallStack, cs.root = entry → cs.Valid g → cs.RespectsRecursion g →
        cs.totalBytes ≤ cert.boundBytes) ∧
      ∀ p, ReachableForeignPremise g entry p ∨ p ∈ source.sourcePremises →
        p ∈ acceptableAssumptions := by
  obtain ⟨report, hAnalyze, hCertEq, hBoundLe, hAccAll, hAcc⟩ := checkAnalysisBudget_ok h
  obtain ⟨g, hInst, hSound⟩ := analyzeWithSource_sound hAnalyze
  obtain ⟨g', hInst', hPrem⟩ := analyzeWithSource_premises_complete hAnalyze
  rw [hInst] at hInst'
  cases hInst'
  refine ⟨hAcc, hBoundLe, g, hInst, ?_, fun p hp => hAccAll p (hCertEq ▸ hPrem p hp)⟩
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
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.instantiateCallGraph.go.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.dedupPremises.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallGraph.lookup.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.Valid.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.Valid.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.Valid.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.CallStack.Valid.eq_def
