import ConcreteChecks.StageInterfaces.Backend.StackBound.BodyFrame
import ConcreteChecks.StageInterfaces.Backend.StackBound.CallGraph
import ConcreteChecks.StageInterfaces.Backend.StackBound.Scale
import ConcreteChecks.StageInterfaces.Backend.StackBound.Policy

/-!
# Registered-Producer Stack-Bound Controls (Round 3)

Exercises `Concrete.Backend.StackBound`, `Concrete.Backend.StackBound.Slice0`, and
`Concrete.Driver.Build` through the registered Slice 0 compiler pipeline (reusing
`Concrete.Driver.KernelEval.runSparse`, `Driver.KernelEval.run_of_sparse`, `Driver.run_erase`,
and `ConcreteChecks.except_ok_of_isSome`), LCB's real `compileFunction (lcbFunctionJob output.body)`,
the SCC-based call-graph analyzer, backend-parametric `FrameSizeSource`s, and
the 2026-12-09 interim Coordinator Ruling for `[policy] max-stack-bytes`.

The controls are split by cost so that each module elaborates in bounded time and memory:
control 1 in `StackBound.BodyFrame` (one kernel run of the registered pipeline per fixture and
route), controls 2 and 4 in `StackBound.CallGraph`, control 3 in `StackBound.Scale`, and control 5
in `StackBound.Policy`. This module imports all four.

Controls covered:
1. Registered Slice 0 internal LCB `concrete_body` body-frame controls (`analyzeSlice0BodyFrame`,
   `Slice0BodyFrameSoundness`, and 1-step MIR/assembly tightness witnesses — strictly internal body
   frame bytes excluding return address, saved frame pointer, `main`, `concrete_rt_write_all`,
   startup, and libc; never compared against `[policy] max-stack-bytes`):
   - `fn main() -> u8 { return 20 + 22; }` (32 B `.checked`, 64 B `.unchecked`)
   - `fn main() -> u8 { return 42; }` (0 B on both routes)
   - `let a..c` multi-let phi-staging (64 B `.checked`, 192 B `.unchecked` with 4 phi-staging slots)
2. Entry-order invariance, OD82 SCC, and rule-ID controls:
   - `a ↔ b` reproducer (`a: .bounded 3`, `b: .forbidden`) from `a`, `b`, wrapper `[a, b]`,
     wrapper `[b, a]`, wrapper `[a]`, and wrapper `[b]`: `272` bytes from `a` and from `b`, `304`
     (the component bound plus the wrapper's 16-byte frame and 16-byte call overhead) from each
     wrapper
   - Canonical `CallStack` witness on `a ↔ b` starting from `b` (`b → a → b → a`): 208 bytes,
     within the 272-byte bound and not tight to it
   - Two-variant-in-same-SCC refusal (`.multipleComponentVariants`) from both entries
   - Distinct nested recursive SCCs (`{main}` calling `{f}`)
   - Unpermitted mutual recursion (`a ↔ b`, both `.forbidden`) from both entries
   - Direct self-recursion (forbidden & bounded), indirect, unresolved, foreign (unmodelled &
     premise-isolated), duplicate function, and unique rule ID `ConcreteSpec.Project.ClauseAccepted@1`
   - Premise collection (`premise_collection_exact`): exactly the reachable foreign-site premises,
     once each, entry's component first, unreachable premises excluded, source premises merged
     without duplicates
   - Dropped premise (`dropped_premise_flips_acceptance`, `dropped_premise_caught_by_completeness`):
     a recursive function with a declared bound and a modelled foreign call reports its premise;
     the same policy route accepts the analyzer's own report with exactly that premise erased, and
     the general theorem
     `checkStackBudget_refuses_unaccepted_premise` refuses the graph for every budget
   - Certificate header (`padded_certificate_refused_by_header`): the producer's certificate
     passes `certHeaderOk` and `certValid`; padded with empty components beyond `|V|` it fails
     `certHeaderOk`, so `certValid` refuses it before any walk (`certValid_eq_false_of_header`)
   - Certificate operands (`shifted_depths_refused_by_operands`, `huge_depths_refused_by_operands`):
     the producer's certificate with every depth shifted by the same amount keeps every depth
     comparison's outcome; it is accepted while depths stay below `|V|` and refused by
     `certOperandsOk` from the first shift reaching `|V|`, including a shift by `2^1000000`
   - Guard placement: `certValid_guard_order`, a private theorem next to `certValid` in
     `Concrete.Backend.StackBound` (the walk `certWalkOk` is private), pins by `rfl` that
     `certValid` runs `certHeaderOk`, then `certOperandsOk`, then the walk
   - Mismatched index (`mismatched_index_refused`), through the validator: the producer's
     certificate for `main → b` passes `certHeaderOk` and `certOperandsOk` on a function array of
     the same shape whose `b` is replaced by `a`, and `certValid` accepts it on the first array and
     refuses it on the second, where `main`'s direct call is unresolved, as does `analyzeCallGraph`
3. Scaling controls (B1):
   - 30-layer diamond chain (62 functions, 120 edges, `2^30` paths): the analysis evaluated once by
     `decide +kernel`, and both budget checks decided on that report
   - 4,000-function graphs (chain, ring SCC, star SCC, 2,000 chained 2-node SCCs, duplicate-at-end)
     and a leaf with 4,000 distinct premises each occurring twice, each checked for its exact
     result, plus a deterministic hash-index bucket-spread check on `buildFnIndex`. These check
     results at scale; they measure no running time. The earlier wall-clock growth control was
     removed (2026-12-10): a timing assertion depends on machine load, and a deterministic step
     count would need a counter threaded through the proof-bearing loops. The cost text in
     `Concrete.Backend.StackBound` is an accounting argument with no executable check.
4. Backend-parametric `FrameSizeSource` controls (F2 & F6b):
   - Synthetic `finalLinkedBinary "llvm"` with distinct `callOverhead` and `foreignCallOverhead`
   - Fail-closed `unavailableFrameSource "llvm"` and `unavailableFrameSource "lcb"`
5. B2 interim Coordinator Ruling controls:
   - `[policy] max-stack-bytes` (`1`, `31`, `32`, `8388608`) resolves via
     `Driver.Project.resolve` / `Driver.imageStackBytesOf`;
   - `Driver.productionProfile` keeps `maxImageStackBytes = Driver.productionImageStackBytes`
     (`8388608`) on both LCB and LLVM (never instantiated with user `[policy] max-stack-bytes`);
   - `Driver.build` succeeds on both LCB and LLVM (neither backend refuses or accepts a build on
     the basis of LCB's 32-byte `planFrame` body-frame number alone);
   - `Driver.lcbStackFact` and `Driver.llvmStackFact` BOTH report `status = "notEstablished"`,
     `imageBoundBytes = none`, `policyStatus = "notEstablished"`, `accepted = false`, and
     `rule = clauseRule` for every budget (`1`, `31`, `32`, `8388608`), while `lcbStackFact` keeps
     `internalBodyFrameBytes = some 32` separate without comparing against budget;
   - `Concrete.Premises.stackBudgetStatus.render ∈ Concrete.Premises.trustedBaseLines`.
-/
