**PROPOSED RESEARCH & DESIGN NOTE (2026-12-06); decides no language rule. Sets the research goal and the hypotheses recorded in the [owner decisions of 2026-12-06](../../decisions.md#decided-2026-12-06-runtime-performance). Maps to the benchmark suite [R-0749](../../../ROADMAP.md#r-0749), to the new tasks [R-0750](../../../ROADMAP.md#r-0750) and [R-0751](../../../ROADMAP.md#r-0751), and to existing tasks [R-0711](../../../ROADMAP.md#r-0711), [R-0730](../../../ROADMAP.md#r-0730), [R-0731](../../../ROADMAP.md#r-0731) and [R-0727](../../../ROADMAP.md#r-0727).**

# 07 — Performance of Backend and Code Generation from Proved Guarantees

## Question

The owner's research question: can Concrete generate code that runs faster than C, C++, Rust and
Zig, because proved guarantees remove run-time checks and give the optimizer facts those languages
must assume or guess?

What the decided rules give is narrower than that phrasing, and this note keeps to it. Rule 18
([PHILOSOPHY.md](../../PHILOSOPHY.md)) excludes reachable *implicit language* traps from accepted
safe code: every operation that could fail at run time carries checked evidence that it cannot, or
its failure is handled by a branch written in the source. An explicit `abort()` remains, and
resource exhaustion and foreign behaviour are named premises. So an operation whose evidence is
discharged needs no check in the generated code; an operation handled by an explicit branch still
has that branch, unless an optimization proves it redundant. Ownership and second-class references
give disjointness for the footprints the checker actually proves disjoint, not for every pair of
accesses.

This note turns the question into hypotheses that measurement can refute. It names the
optimizations that could give large wins, says what each needs and what each risks, and fixes the
method for comparing languages. It claims no result. The benchmark suite that tests the hypotheses
is [R-0749](../../../ROADMAP.md#r-0749), the single owner of cross-language benchmark definitions and
results. Measured speed and size stay report-only until the owner sets a target against C from
measured data ([R-0623](../../../ROADMAP.md#r-0623),
[speed target](../../decisions.md#decided-2026-11-08-speed-target)).

## <a id="hypotheses"></a>1. Hypotheses

Each hypothesis is a statement about Concrete's LLVM backend unless it names LCB. LCB results are
recorded beside them, with the assurance of the measured route stated, and compared separately
([§4](#methodology)). The tolerances τ₁ and τ₂, the threshold L and the H3a attribution and cost
values below are fixed by R-0749's [preregistered protocol](#preregistration) before the first
measurement of the hypothesis they belong to.

- **H1 — at or above safe Rust where discharged evidence removes checks.** On kernels where every
  bounds and overflow check that idiomatic safe Rust keeps corresponds to a Concrete operation with
  discharged evidence, and the emitted Concrete code is verified to contain none of those checks,
  the Concrete/safe-Rust time ratio is at most 1 + τ₁. The expected source of the gain is the
  removed checks, their panic paths and the vectorization those paths can block.
- **H2 — parity with C and with C++ on general code.** On the general set, in the unhardened
  configurations, the Concrete/C time ratio and, separately, the Concrete/C++ time ratio each lie
  within [1 − τ₂, 1 + τ₂].
- **H3 — large wins only on specific workloads, through the levers of [§2](#levers).** A large
  speedup is a time ratio of at least L against a competitor's idiomatic program; "a multiple rather
  than a few percent" means L ≥ 2. H3 has two parts:
  - *H3a (per lever):* on the workloads a lever's task names, Concrete with the lever on has a large
    speedup over the idiomatic competitor; the lever's on/off ablation on the same SHA accounts for
    the speedup to at least a preregistered attribution threshold, so that a configuration already
    fast without the lever is not credited to it; and the gain exceeds a preregistered cost endpoint
    for what the lever's preconditions cost elsewhere in the benchmark set.
  - *H3b (only):* no large speedup occurs on a benchmark outside the named workloads, and none
    survives with every lever switched off.

  Against a hand-optimized program that applies the same transformation by hand, parity is the
  expected result, because a C programmer can write the transformed program directly. The claim is
  then that Concrete reaches the optimized form from the idiomatic source with a proof, not that it
  beats the optimized program.

## <a id="levers"></a>2. Levers

The guarantees these levers draw on are decided language rules
([PHILOSOPHY.md](../../PHILOSOPHY.md)): second-class references (rule 10), linear ownership, no
hidden traps (rule 18), predictable execution with termination evidence (rule 16), and explicit
authority through `with(...)` (rule 11). None of these rules makes a lever legal by itself. Each
lever is an optimization of the kind [R-0730](../../../ROADMAP.md#r-0730) admits: an untrusted
proposal checked by a proved validator, or a proved pass, never a heuristic that is trusted, with
its own eligibility evidence for each candidate. Every one must keep trap sites exact under R-0730's
split provenance rule.

### <a id="lever-layout"></a>(i) Layout synthesis

- **What.** Field reordering to remove padding, hot/cold splitting, and array-of-structs to
  struct-of-arrays, for private aggregates.
- **What Concrete would need.** Whether a private optimized layout is allowed at all is an owner
  decision ([R-0731](../../../ROADMAP.md#r-0731), [note 02](02-layout-plan-synthesis.md#1-the-spec-boundary-question-before-slice-6-ahead-of-the-slice-11-core-freeze)).
  If approved, each plan needs a kernel-checked representation refinement and behaviour refinement
  (`LowersMemory`, `Memory.RepresentsCheckpoint`, `BehaviorRefinement`), and canonical bytes are
  rematerialized at every observable boundary: public, ABI, `#[repr(C)]`, `ByteSafe`, FFI and raw
  exposure ([note 02 §3](02-layout-plan-synthesis.md)). Second-class references help in one respect:
  no reference outlives its scoped loan, so the program points at which a borrowed element must be
  in a given representation are finite and visible to the checker. They do not make a representation
  change unobservable, do not decide whether a given loan needs a conversion, and do not make any
  particular AoS-to-SoA transformation legal; the refinement proof does that, per plan constructor.
- **Comparison.** C and C++ expose layout through `offsetof`, pointer arithmetic and casts. Rust may reorder the fields of a `repr(Rust)`
  struct ([Rust reference, type layout](https://doc.rust-lang.org/stable/reference/type-layout.html)).
  A collection whose interface hands out `&T` to an element must present that element in its
  declared layout where the reference is observed, which constrains an AoS-to-SoA change, though a
  private representation can still change where those observations are preserved. Zig keeps
  declared order for `extern` and `packed` structs, and its standard library offers a manual
  struct-of-arrays container (`std.MultiArrayList`). This note makes no claim about which
  transformations a given Rust or Zig compiler performs; whether a pinned toolchain changes the
  representation of the layout kernels is a benchmark observation that
  [R-0749](../../../ROADMAP.md#r-0749) records from the emitted code. The interface and
  representation constraints above are the reason to test the lever, not evidence that it wins.
- **Guarantee drawn on.** Second-class references; the raw-memory boundary of C4
  (R-0610); the owner decisions of R-0731.
- **Owner.** R-0731. Packing and copy elision at slice 6, AoS↔SoA and hot/cold splitting at slices 7
  and 13, each subject to approval.
- **Risk.** Without approval Concrete keeps predictable default layouts and may pay padding that
  Rust's default reordering removes. Every borrow, FFI or raw exposure that needs the canonical
  layout costs a rematerialization, which can cost more than the plan saves. Rule 7 of the admission
  test asks that a reader can model the generated work: the chosen plan must be shown by
  `concrete inspect` ([R-0742](../../../ROADMAP.md#r-0742)).

### <a id="lever-vectorization"></a>(ii) Vectorization of loops whose checks are proved away

- **What.** Loops whose bodies contain no check for the operations with discharged evidence, and
  whose footprints are proved disjoint across iterations, handed to LLVM's vectorizer. Where an
  index depends on input and no range or contract evidence covers it, the source handles it with an
  explicit branch (rule 18); when that branch's outcome is invariant over a range, the loop can be
  versioned so the comparison runs once before a fast path and the original loop runs otherwise.
  Input-dependent safety can also be proved: a parameter range or a discharged `#[requires]`
  contract can discharge an index check without any branch in the loop.
- **Comparison.** Safe Rust keeps a bounds check on indexing the optimizer cannot prove, and the
  panic edge it adds can stop vectorization. C and C++ compilers vectorize without annotations when
  they can establish independence statically. Where they cannot, LLVM may version the loop with a
  run-time alias test, the programmer may assert independence with `restrict`, which C defines and
  C++ does not (Clang accepts `__restrict` as an extension), or the loop may stay scalar: LLVM can
  decline to vectorize for legality or cost reasons, and these outcomes are examples, not a
  complete list ([LLVM vectorizers](https://llvm.org/docs/Vectorizers.html)). Concrete's
  exclusivity facts, where the checker proves them, give the disjointness `restrict` asserts
  without proof; they do not oblige LLVM to vectorize.
- **Guarantee drawn on.** Rule 18 for operations with discharged evidence; `&mut` exclusivity and the
  C5 bridge for the actual footprints.
- **What a proved trap-free loop still needs.** The proofs [note 01 §4](01-validated-passes-and-ub-free-opt.md#4-ub-free-ownership-driven-mid-end-optimizations)
  lists: dependence (including loop-carried dependence within one mutable slice), tail, bounds,
  effect and first-trap order. After that, LLVM's own legality and cost-model checks still decide
  whether it vectorizes; a proved trap-free loop can be rejected as illegal or unprofitable.
- **Owner.** [R-0730](../../../ROADMAP.md#r-0730) (the proofs) and
  [R-0711](../../../ROADMAP.md#r-0711) (the hints LLVM reads). Loops arrive at slice 4, arrays and
  indexing at slice 7; explicit SIMD types are a separate, owner-gated language question
  ([R-0726](../../../ROADMAP.md#r-0726)).
- **Risk.** Against idiomatic Rust iterators, which avoid the checks, the expected gain is zero.
  Against C or C++ code whose independence the compiler establishes or the programmer asserts
  correctly, parity is expected. LCB has its own instruction selection and will not vectorize until
  LCB itself does, which is outside this note.

### <a id="lever-aliasing"></a>(iii) Exact aliasing facts for LLVM and the mid-end

- **What.** `noalias`, scoped alias metadata, `!range`, `nuw`/`nsw` and memory-effect attributes
  emitted where a fact proves them ([LLVM language reference](https://llvm.org/docs/LangRef.html)),
  and the same facts used by Concrete's own load/store forwarding, GVN and LICM.
- **Comparison.** rustc emits function-argument `noalias` for a `&mut T` parameter only when
  `T: Unpin`, and for a `&T` parameter only when `T` is `Freeze` (no `UnsafeCell` outside an indirection)
  ([rustc argument attributes](https://doc.rust-lang.org/stable/nightly-rustc/src/rustc_ty_utils/abi.rs.html)).
  Concrete can add disjointness of distinct owned roots and facts inside a function body, for the
  footprints the checker proves disjoint. C and C++ compilers derive such facts where their alias
  analysis can; beyond that, a C programmer may assert them with `restrict` (C++ has only the
  compiler extension), and otherwise the accesses are treated as possibly aliasing.
- **What the facts do not cover.** Shared loans may overlap; loop-carried dependence is a separate
  proof; roots reachable through raw pointers, trusted code or foreign calls get no exclusivity
  fact ([R-0730](../../../ROADMAP.md#r-0730) withholds them). An empty `with()` set is an empty
  permission set, not purity: a callee with no permissions can still read or write storage its
  caller lent it, abort explicitly, or carry a permitted unresolved termination obligation. Memory
  attributes therefore need R-0711's separate memory, trap, termination and speculation evidence.
- **Owner.** [R-0711](../../../ROADMAP.md#r-0711) (LLVM attributes) and
  [R-0730](../../../ROADMAP.md#r-0730) (the `FactTable`,
  [note 01 §3](01-validated-passes-and-ub-free-opt.md#3-first-class-facttable-carrier-through-bir)).
  Slice 3 for arithmetic facts, slices 4–7 for exclusivity.
- **Risk.** Over Rust the expected gain is small. Over C and C++ it is the gain on accesses their
  analyses cannot disambiguate and their programmers did not annotate. LLVM's use of scoped alias
  metadata is uneven, so a fact emitted is not a fact used: the suite must show the effect.

### <a id="lever-allocation"></a>(iv) Allocation planning from linear ownership

- **What.** A heap allocation is placed statically, in the stack frame, or in one frame-local region
  released at once; a uniquely owned value consumed by an operation that produces a value of the
  same layout reuses its storage in place.
- **What ownership gives and what it does not.** Linear ownership gives one owner and one visible
  consuming operation per value; second-class references keep every loan scoped. Neither proves the
  facts a placement needs. A callee can move or return the owning value itself while every
  reference stays second-class, so the heap value can escape the frame; the actual release can
  depend on the path taken; and a bounded number of steps does not bound the bytes an allocation
  requests. Each candidate therefore needs its own eligibility evidence, checked independently:
  - *nonescape*: on every path, the owning value is consumed inside the frame or region, never moved
    out through a return, a store or a call that takes ownership;
  - *release point*: the release on every path, including failure and cleanup paths, lies within
    the frame or region lifetime;
  - *size bound*: a proved bound on the requested bytes, independent of the step count;
  - *in-place reuse*: no live loan on the consumed value across the write, its last read before the
    overwrite, partial writes of the new value, and the failure and cleanup paths that may observe
    either value.
- **Comparison.** C, C++ and Rust compilers rely on escape analysis. Since C++14 an implementation
  may omit calls to replaceable global allocation functions made by a `new` expression
  ([C++ draft, \[expr.new\]](https://eel.is/c++draft/expr.new)); this does not extend to
  other allocators. LLVM removes some unused allocation pairs. Reuse in place is what Koka and
  Lean 4 do after a run-time reference-count test; in Concrete uniqueness is a static fact, but the
  reuse conditions above still need proof.
- **Guarantee drawn on.** Linear ownership; second-class references; per-lineage accounting (C7).
- **Refinement contract.** The pass proves that every allowed execution of the target program is
  related to an allowed execution of the source program with the same observations. Choices are
  matched through the shared environment and allocator history (C6): the source allocation request
  and the target placement are related by the same allocator state, so a target success is
  justified only by a source execution that also succeeds under that state. A promotion that turns a
  modelled allocation failure into success under some allocator state is therefore refused. Modelled
  failures (`AllocFailure<T>`) stay observable where the source contract makes them observable.
  Per-lineage accounting is preserved under the same relation: reported bounds stay sound for the
  target, and no bytes move into another allocator's lineage.
- **Owner.** New task [R-0750](../../../ROADMAP.md#r-0750), from slice 12 (allocation) and slice 13
  (`HeapArray`, `map_into`, `drain`). In-place reuse of non-heap destinations stays with R-0730
  (note 01 §4, item 3) and copy elision with R-0731.
- **Risk.** Allocation is visible by rule 3 and reported by rule 16. If a placement can be justified
  only by a semantics decision not yet taken (for example, whether the allocator oracle may choose
  success for a request the target no longer makes), that placement stays gated until the decision
  exists. [Foundation question 17](../../decisions.md#foundation-q17) concerns qualifying programs
  that observe allocation-dependent values such as addresses or padding; it neither defers modelled
  allocator errors nor allows dropping them. Stack placement raises the final-binary stack bound,
  which must account for it.

### <a id="lever-superoptimization"></a>(v) Proof-backed aggressive rewrites and superoptimization

- **What.** Rewrites a heuristic compiler would not risk, proposed by a solver, an e-graph or an LLM,
  each accepted only when a kernel-checked validator establishes refinement, exact trap sites and no
  resource regression.
- **Comparison.** Concrete's semantics is executable Lean with no undefined behaviour, so
  equivalence is a checkable statement. A superoptimizer for C must reason about undefined behaviour
  and the `poison` and `undef` values LLVM's own rewrites have mishandled.
- **Guarantee drawn on.** Rule 18; the executable semantics; explicit authority.
- **Owner.** [R-0732](../../../ROADMAP.md#r-0732) (validators, `concrete verify-opt`,
  [note 03](03-joint-solver-and-llm-verified-opt.md)), [R-0748](../../../ROADMAP.md#r-0748)
  (certificates), [R-0299](../../../ROADMAP.md#r-0299) (replay) and
  [R-0727](../../../ROADMAP.md#r-0727) (search with measured fitness).
- **Risk.** Large wins are confined to small hot kernels. Validation cost grows with function size,
  and the validator's work limit refuses large proposals. Most general code gains nothing.

### <a id="lever-partial-evaluation"></a>(vi) Partial evaluation and specialization

- **What.** Calls with arguments known at compile time are evaluated or specialized, and loops with
  a small proved bound are unrolled, with the compile-time work bounded before it runs.
- **Comparison.** C and C++ compilers inline, propagate constants and specialize functions under
  heuristic budgets. C++ `constexpr` and Zig `comptime` evaluate where the programmer asks. These
  are compiler decisions with no source form in Concrete, distinct from the owner-gated compile-time
  evaluation of [R-0716](../../../ROADMAP.md#r-0716) and from checked generic specialization
  ([R-0510](../../../ROADMAP.md#r-0510)).
- **Eligibility at slice 5.** The slice-5 fragment has integers of every width, `bool`, `Unit`,
  the empty non-`Copy` struct of slice 1, and functions with parameters and calls; it has no
  references (slice 7), no heap (slice 12) and no `with(...)` surface (slice 11). Pass eligibility
  starts narrower than the fragment: a candidate call's arguments and result are integers, `bool`
  or `Unit`, and every other admitted call, including one that takes or returns the empty linear
  struct, is left unchanged. Such a call has no effect beyond its result, its termination and its
  possible explicit abort. A candidate needs:
  termination evidence for the callee, not a written permission to leave it open; its may-abort and
  always-aborts facts (R-0600), so that an aborting evaluation leaves
  the call and its abort in place; and a work bound (below).
- **Eligibility as the fragment grows.** Each new surface adds evidence the candidate must carry:
  at slice 7, memory footprint evidence for lent storage (a call that reads or writes caller
  storage is not a pure function of its arguments); at slice 11, the authority facts, where an
  empty `with()` set is an empty permission set and the memory, trap, termination and speculation
  evidence R-0711 requires is still needed; at slice 12, allocation evidence.
- **Work bound.** [R-0733](../../../ROADMAP.md#r-0733) proves a source-to-IR bound on matched
  prefixes (`target.steps ≤ c₁ · source.steps + c₀`); it is not the cost of running the evaluator
  and not a closed bound for a given call. The pass needs either a checked bound for each candidate
  call (for example a counted loop over constant arguments, whose step count the checker computes)
  or an evaluator work budget enforced at run time: the fuel-indexed evaluator
  (R-0614) stops at its fuel limit, and `outOfFuel` leaves the call
  unspecialized, never refused.
- **Guarantee drawn on.** Termination evidence (rule 16, R-0574); the
  may-abort facts; the evaluator's adequacy (C8).
- **Owner.** New task [R-0751](../../../ROADMAP.md#r-0751), from slice 5 (functions and calls).
- **Risk.** Inputs known at compile time are uncommon in real workloads beyond tables and
  configuration. A call that would abort must keep its abort at run time and at its site, never
  become a compile-time error, since that would change which programs are accepted. Code growth is
  bounded by the per-function resource rule. Folding across module boundaries reads bodies, so it
  follows the body-dependent invalidation of [note 05](05-semantic-query-db-and-audit-diff.md).

## <a id="no-win"></a>3. Where we expect no win, and what Concrete pays

- **Unhardened C has no bounds or overflow checks to remove.** In the configurations H2 measures
  (`clang -O2`/`-O3` without sanitizers or hardening), C and C++ emit no bounds or overflow checks
  for the operations under test, so H1's source of gain does not exist against them. The hardened
  configurations add checks; C++ library hardening checks library preconditions such as container
  indexing, a different set from C's sanitizer checks. Results against hardened configurations are
  reported separately and are not H2 evidence.
- **LLVM does most of the backend work where LLVM is the backend.** For C, C++ and Rust built with
  clang and rustc, and for Zig built with its LLVM backend selected explicitly (Zig also has
  self-hosted backends), instruction selection, register allocation and scheduling are LLVM's.
  Concrete's LLVM-backend gain then comes only from the IR it hands LLVM and the facts attached to
  it. Every result records the backend actually used ([§4](#methodology)).
- **Input-dependent checks without evidence remain.** A check that depends on input and that no
  range or contract evidence discharges is an explicit branch in Concrete source. Its cost relative
  to a Rust check and panic path is an empirical question: the branch's handling is the
  programmer's code, not a panic, and it can be hoisted by versioning ([lever ii](#lever-vectorization))
  or removed by an optimization that proves it redundant.
- **Checked arithmetic.** Where evidence cannot be found, the programmer writes `checked_*` with a
  handled failure, or the `wrapping_*` form. Rust's release profile turns off the configurable
  overflow checks, so its `+`, `-`, `*` and similar operators wrap without a check, and this code
  can be slower than release Rust there. Division and remainder keep their checks in release Rust:
  a zero divisor and the signed `MIN / -1` and `MIN % -1` cases still panic
  ([Rust reference, overflow](https://doc.rust-lang.org/reference/expressions/operator-expr.html#overflow)),
  so for those operations release Rust pays checks that Concrete evidence can discharge.
- **No undefined behaviour to exploit.** C compilers use signed-overflow undefined behaviour to widen
  loop induction variables and to reason about loop trip counts. Concrete must prove the same ranges
  as facts (R-0711, R-0730) or lose those optimizations.
- **Predictable default layout.** Without R-0731's approval, Concrete keeps declared field order and
  its padding.
- **Second-class references** forbid returning a reference, so some programs copy or pass indices
  where Rust would return a borrow.
- **LCB has fewer optimizations than LLVM.** It is expected to trail the LLVM backend for a long
  time. Why any measured gap exists is an empirical question for the suite to report on, not
  something this note attributes in advance.

Gains that may be real but small: no landing pads for traps, which do not unwind (R-0616/R-0581),
and `nounwind` where it is proved. Non-unwinding traps do not by themselves remove unwind tables:
LLVM's `uwtable` attribute can require table entries for a function no exception passes through
([LLVM function attributes](https://llvm.org/docs/LangRef.html#function-attributes)), and targets
and debuggers may need them. The suite reports the unwind metadata actually present in each measured
artifact rather than assuming a saving.

## <a id="methodology"></a>4. Methodology

**Programs.** For each benchmark, one program per language (Concrete, C, C++, Rust, Zig), all
computing the same result by the same algorithm, in two variants:

- *idiomatic*: what a competent programmer in that language writes first (Rust may use iterators
  where they are natural; an indexed Rust variant is kept separately where it measures H1);
- *optimized*: the best version an expert writes in that language with the same algorithm, without
  inline assembly, and without intrinsics or SIMD types unless Concrete's version has the
  equivalent.

**Fairness rules.**

1. Compare idiomatic against idiomatic and optimized against optimized, never a tuned Concrete
   program against a naive one.
2. Publish every source, build command, input and raw measurement.
3. Every timed artifact satisfies the equivalence requirement below; an artifact that does not is
   excluded and the difference is recorded.
4. Benchmarks are chosen for coverage of workload classes, not for Concrete's results; a benchmark is
   never dropped because Concrete loses it.
5. The better of repeated runs is never selected, for any language or configuration.

**<a id="equivalence"></a>Equivalence requirement.** Every timed artifact must be shown equivalent
to a validated reference, and that showing covers every measured trace, not only qualification runs
of the same binary. The requirement is stated here in principle; how each part is checked is an
item of the [protocol requirements](#protocol-requirements).

- *Matched conditions.* Every program of a benchmark, in every language, runs under the same
  bounded scripted environment fixed by the suite revision: the same arguments, input bytes and file
  contents, and the same scripted response to each request, including scripted failures and, where a
  workload can observe them, allocator responses, so a run and its reference face the same
  allocator state (C6). A run that did not receive the scripted responses is refused as unmatched;
  it is neither equivalent nor divergent.
- *Full ordered observations.* Each benchmark defines its observation interface: which requests and
  responses are observable and at what granularity (for example a file opened and the bytes read
  from it, not each system call a language runtime happens to issue). An observation is the complete
  ordered trace at that interface: requests and responses in order, the bytes written to stdout and
  stderr, the terminal classification, for a trap or explicit abort its kind, typed site and
  diagnostic line, the exit status, and the observable final external state (C6,
  [FOUNDATION.md](../FOUNDATION.md)). Two runs with identical output and final state but different
  requests, a different order of requests or a different handling of a response are different
  observations.
- *Early slices.* Before slice 11 a Concrete program has no requests, but its observation is still
  its full terminal observation, not its exit status alone: a normal exit with its status, or an
  explicit abort or trap with its kind, typed site and diagnostic line (C6) together with exit 134
  on the hosted target. A binary that traps at the wrong site also exits 134, so exit status
  cannot stand for the trap.
- *Reference and witnesses.* The reference is derived from Concrete's Lean evaluator for the same
  program under the same script. Native execution cannot be forced to follow the evaluator's
  choices, so, as in Foundation qualification (P4), a native trace agrees with the reference only
  through a validated admissible choice witness, and every measured trace, each timed run's
  included, must be covered by one. A failed witness search or an `outOfFuel` evaluation is
  inconclusive, never agreement or proved divergence, and never a pass.
- *Concrete exactly, competitors through a mapping.* Concrete's own observations, its trap
  observations included, are compared with the reference exactly: kind, typed site and diagnostic
  line are not relaxed to a class. A competitor's terminal observation can differ in form from
  Concrete's (with the default panic hook a Rust panic prints a message, while a custom hook can
  print nothing; a C `abort()` raises `SIGABRT` and does not itself print a diagnostic), so a competitor's trace is compared through a
  cross-language outcome mapping, preregistered for each benchmark, that relates every terminal
  class of the Concrete program (normal exit, explicit abort or trap, startup refusal with exit
  125, a modelled failure the program reports,
  [Q7.10](../../decisions.md#decided-2026-11-05-core)) to the competitor's corresponding outcome.
  The mapping is applied before the comparison, and the witness and exclusion rules for competitor
  traces use that same comparison. An outcome the mapping does not name fails the requirement.
- *Full results.* For a slice-0 start-up program whose whole result is its `u8` exit status, the
  full observation is that status together with its stdout and stderr bytes and its termination
  kind; no different result with the same status exists. From the first workloads whose result is
  wider than the exit status, an 8-bit exit status alone can hide a wrong result, so each kernel
  checks its full result against the reference (for example a full-width digest computed inside
  the program), and every language's program checks the same thing.
- *Negative controls.* Each check is shown to detect what it guards against before results that
  rest on it count.

**<a id="retained-work"></a>Retained-work requirement.** An equivalent result does not show that the
timed binary did the work at run time: a compiler can fold some or all of it at compile time and
still produce the right result. Each benchmark therefore declares a work model, taken from the
reference evaluator's execution, and retained work must be established for each emitted artifact
that is timed, not inferred from the benchmark's source or its size: a larger input can make full
unrolling less attractive, but a closed-form replacement of a loop can remain valid at any size, so
size alone guarantees nothing. A binary whose work the suite cannot attribute is reported as
unverified work and kept out of hypothesis evidence. Start-up programs (slices 0–3) claim no work:
they are compared on binary size and process start-up only and are never reported as speed results.
Work a competitor's compiler folds is recorded with the fold.

Work Concrete removes on purpose with partial evaluation ([lever vi](#lever-partial-evaluation)) is
not ordinary timing and is not passed off as run-time speed. A binary built with that pass on is not
held to the ordinary rule for the work the pass records as removed, which would fail precisely
because the pass worked; it is qualified separately, with the pass on and off and the removed work
recorded, and that qualification decides whether and how its timings enter H3a.


**Toolchains and flags.** Pin every toolchain through the repository's nix flake and record exact
versions. Measure:

- C and C++: `clang -O2` and `clang -O3` (unhardened), and separately reported hardened modes
  (`-ftrapv` or `-fsanitize=undefined -fsanitize-trap=all` for C, libc++ hardening for C++);
- Rust: `--release` (configurable overflow checks off, the default; division and remainder checks
  remain) and release with `overflow-checks = true`;
  `codegen-units = 1` recorded as a variant;
- Zig: `ReleaseFast` and `ReleaseSafe` with the LLVM backend selected explicitly (`-fllvm`) for
  every comparison attributed to a shared backend; any self-hosted-backend result is labelled as
  such and kept out of those comparisons;
- Concrete: both backends, each with its assurance stated (below).

Prefer a clang whose LLVM version matches Concrete's LLVM backend, so front-end effects are not
confused with LLVM version effects; record each compiler's backend and LLVM version. Use the same
target CPU setting for every language, with a baseline target and a `native` variant.

**Assurance of each measured Concrete route.** A result names the route that produced the timed
binary and its assurance at that commit:

- *LLVM backend*: BIR → LLVM, unverified (R-0503), with its LLVM,
  linker and runtime premises.
- *LCB, before LP0*: the unverified LCB build of slice 0 onward
  (R-0578), labelled unverified.
- *LCB, after LP0*: the BIR → LCB → native proof for the slice 0–5 subset under its named premises
  (R-0572), for programs inside that subset only.
- *Final image*: validation of the linked image is a separate obligation
  (R-0505); no result claims it before R-0505 delivers it.

**Machines.** The machine classes CI uses: x86-64 Linux (concrete-ci-2) for the LLVM comparisons, and
the GitHub-hosted AArch64 macOS runner where LCB runs. Shared runners are noisy, so CPU-bound runs
belong on a dedicated machine when one exists, and results from a shared machine are labelled as
such.

**Measurement.** Each time ratio is reported with an uncertainty interval, and binary size and,
where the platform exposes them, retired instructions are reported beside time. The interval method is
[protocol item 8](#protocol-requirements); run order, counts, stability and retries are item 10,
bounded by fairness rule 5.

**<a id="preregistration"></a>Preregistered protocol.** The detailed measurement protocol depends on
workloads that arrive slice by slice, and fixing it in this note would leave it stale.
[R-0749](../../../ROADMAP.md#r-0749) therefore delivers, before its first measurement, a protocol
document, reviewed like code and recorded as a suite revision, that
satisfies every item of the list below. This list is the minimum the protocol must cover, not a
complete specification: R-0749's protocol review, done like code review before the first
measurement, owns the protocol's completeness and may add requirements. The rest of this note states principles the protocol must respect, not procedures. The
reviewed protocol applies from the first measurement, including the binary-size and start-up
measurements of slices 0–3; its speed-specific checks are exercised as their workloads arrive.

<a id="protocol-requirements"></a>**Protocol requirements.**

1. *Benchmark definitions.* The benchmark list, each lever's named workloads, and each benchmark's
   observation interface, script and work model.
2. *Witness rule for every measured trace.* How every measured trace, each timed run's included, is
   covered by a validated admissible choice witness: a witness per run, or a stated rule by which a
   validated witness covers another trace, with how that coverage is established; what counts as
   agreement, with Concrete's own observations compared exactly; and how inconclusive samples (a
   failed witness search, `outOfFuel`) and incomplete samples are recorded. Both are excluded from
   results.
3. *Early terminal observation.* How the full terminal observation of a pre-slice-11 program,
   including trap kind, typed site and diagnostic line as well as exit status, is captured and
   compared, with a wrong-site control: a variant that traps at another site with the same exit
   status must fail.
4. *Cross-language outcome mapping.* For each benchmark, the mapping from every terminal class of
   the Concrete program to the competitor's corresponding outcome and what is compared for each; it
   is applied before a competitor's trace is compared with the reference, and the witness and
   exclusion rules of item 2 use that same comparison for competitor traces. It states how
   termination by a signal (for example `SIGABRT` from a C `abort()`) is observed and mapped, and
   how an outcome that prints no diagnostic (for example a Rust panic under a custom hook that
   prints nothing) is compared with a Concrete trap that does.
5. *Full-result verification.* How each program's full result is checked against the reference
   in every language. For a start-up program whose whole result is its `u8` exit status, the full
   observation is that status together with stdout and stderr and the termination kind. The
   protocol states from which workloads a result wider than the exit status applies (from the
   first workloads whose result is wider) and, from then on, how that wider result is checked, with
   a negative control: a variant that produces a wrong result with the same exit status must be
   rejected. The method is chosen by R-0749.
6. *Retained-work evidence per workload class.* What establishes retained work for an emitted
   artifact in each class (start-up, loop kernels, call-heavy and recursive kernels, and later
   classes as they arrive), with half-work controls that must be detected: a loop variant that
   still produces the correct result and keeps scaling with size while doing half the work at run
   time, and a call-heavy variant that still produces the correct result while doing half the work.
7. *Intentional work removal ([R-0751](../../../ROADMAP.md#r-0751)).* A separate on/off
   qualification for work Concrete removes on purpose, with the removed work recorded, deciding
   whether and how its timings enter H3a.
8. *Hypothesis values and decisions.* τ₁, τ₂ and L; each hypothesis's endpoints, interval and
   decision rule, with supported, falsified and inconclusive outcomes mutually exclusive; and
   whether and when an inconclusive hypothesis is measured again.
9. *H3a decision.* The attribution threshold, the cost endpoint and the mutually exclusive outcomes
   of H3a ([§5](#falsification)).
10. *Run order and retries.* The run order across languages and configurations, run and warm-up
   counts, the stability criterion, the retry rules and how a result that stays unstable is
   recorded, keeping passed, failed, skipped, cancelled and incomplete distinct.
11. *H1 admission evidence.* What admits a kernel as a test of H1, established on the measured
   artifacts: the measured Rust artifact retains the relevant bounds and overflow checks, each of
   those checks corresponds to a Concrete operation with discharged evidence, and the measured
   Concrete artifact omits them. A kernel without that evidence is not an H1 test
   ([§5](#falsification)).
12. *Timing boundaries.* Where timing starts and stops for start-up runs and for kernel runs, and
   how observation capture, full-result verification and retained-work instrumentation are kept
   out of what is timed or, where they cannot be, accounted for in it, applied equally to every
   language, while every timed trace stays covered by the equivalence and retained-work
   requirements.

Any later change to the protocol is a new recorded revision, and results under different revisions
are not pooled.


**Recording.** Every result is recorded against the exact Concrete commit SHA, Concrete route and
its assurance, the backend each competitor actually used, target, machine class, toolchain versions,
flags and suite revision, like R-0550. Passed, failed, skipped, cancelled and incomplete
measurements stay distinct.

**Ablation.** Each lever has a switch. A speedup is attributed to a lever only when the same SHA,
run with the lever on and off, shows it to the attribution threshold of [protocol item 9](#protocol-requirements).

### <a id="growth"></a>Benchmark set growth per slice

The set grows with what the language can express ([slice table](../../../ROADMAP.md#vertical-slices)):

| Slices | What can be measured | Notes |
|---|---|---|
| 0–3 | Harness, recording, binary size and process start-up for a trivial program | No loops: a kernel's work is a constant that every compiler can fold. These slices validate the harness and the equivalence requirement and give size and start-up comparisons only, all under the reviewed protocol. |
| 4–5 | Loop kernels (slice 4), call-heavy and recursive kernels (slice 5) | The first speed comparisons, under the input caveat below. |
| 6–7 | Struct kernels, arrays and indexing, the first H1 kernels against indexed safe Rust, the first layout kernels if R-0731 is approved | |
| 11 | Programs that read input: `grep`-like scanning and parsing over files and arguments | The first comparisons free of the input caveat; R-0623's target against C is set from this point. |
| 12–15 | Allocation, `HeapArray`, `Vec`, maps: hashing, parsers, graph kernels, allocation-heavy workloads for [lever iv](#lever-allocation) | Allocation failures enter the equivalence requirement. |
| 18+ | Floating-point kernels: matrix multiplication, compression, inference kernels | |

**Input caveat (finding).** Before slice 11 a Concrete program reads no input: `main` returns an
exit code and every value is fixed at compile time. A kernel over constant inputs measures how much
each compiler folds as much as how fast its code runs, and C, Rust and Zig programs cannot be made
symmetric by hiding their inputs (for example behind `volatile`) because Concrete has no such form.
Until slice 11 the suite therefore uses the same constants in every language and relies on the
full-result check of the [equivalence requirement](#equivalence), the
[retained-work requirement](#retained-work) and their negative controls. Choosing larger kernels
does not settle the question: it can make full unrolling less attractive, but a closed-form
replacement can remain valid at any size, so retained work is established for each emitted artifact
([protocol item 6](#protocol-requirements)).

## <a id="falsification"></a>5. What would falsify each hypothesis

Each statement below says what result counts against a hypothesis. The interval each decision uses,
the decision rule, the exact boundaries between supported, falsified and inconclusive, which are
mutually exclusive, and whether and when an inconclusive hypothesis is measured again are
[protocol items 8 and 9](#protocol-requirements). An inconclusive result neither supports nor
falsifies a hypothesis.

- **H1** is falsified on its kernel set if the Concrete/safe-Rust time ratio is shown to exceed
  1 + τ₁. Only kernels where Concrete's emitted code is verified to contain none of the checks
  Rust's contains count. If Concrete's emitted code still carries such a check, the kernel is a
  missed-fact finding against R-0711 or R-0730, not a test of H1.
- **H2** is tested separately against C and against C++, on the unhardened configurations. For each
  language it is falsified if the time ratio is shown to lie above 1 + τ₂ (Concrete slower) or below
  1 − τ₂ (Concrete faster on general code). A result below 1 − τ₂ does not by itself count against
  H3b: it counts only under H3b's own conditions, a speedup of at least L on a benchmark outside
  every lever's named workloads or one that survives with every lever switched off. Each such result is
  attributed either to a language cost of [§3](#no-win), to a lever, or to a code generation defect,
  which is filed.
- **H3a** is falsified for a lever if, on its named workloads, the speedup over the idiomatic
  competitor with the lever on is shown to be below L, if the ablation is shown not to account for
  the speedup to the attribution threshold (for example, a configuration already beyond L with the
  lever off is not attributed to the lever because of a small ablation gain), or if the gain is shown
  not to exceed the cost endpoint. For R-0751, whether and how work it removes on purpose enters
  H3a is decided by its separate on/off qualification
  ([protocol item 7](#protocol-requirements)). A win against an idiomatic program that the optimized competitor matches supports
  the weaker claim of [§1](#hypotheses), not a speed advantage over that language.
- **H3b** is falsified if a benchmark outside every lever's named workloads shows a large speedup,
  or if a large speedup survives with every lever switched off. Either result is recorded and
  attributed before any lever is credited with it.

## <a id="priorities"></a>6. How results feed optimizer priorities

Per lever, the suite reports the measured gap, the ablation gain, and how many benchmarks it moves.
Those numbers rank the levers in a report to the owner; they recommend, and the roadmap order changes
only through the usual decision rules. A benchmark regression on a commit is a finding filed against
the task that owns the affected stage; the transform and its proof gates stay with that task. A
hypothesis that is falsified is recorded as such in this note, with the measurement it rests on. The
data that sets R-0623's target against C is the suite's C comparison from slice 11. R-0749 owns the
cross-language benchmark definitions and results;
[R-0424](../../../ROADMAP.md#r-0424) owns flagship and corpus tracking, and
[R-0740](../../../ROADMAP.md#r-0740)'s scorecard shows R-0749's latest recorded results rather than
measuring them again.
