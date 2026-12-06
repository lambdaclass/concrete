**PROPOSED RESEARCH & DESIGN NOTE (2026-12-06); decides no language rule. Sets the research goal and the hypotheses recorded in the [owner decisions of 2026-12-06](../../decisions.md#decided-2026-12-06-runtime-performance). Maps to the benchmark suite [R-0749](../../../ROADMAP.md#r-0749), to the new tasks [R-0750](../../../ROADMAP.md#r-0750) and [R-0751](../../../ROADMAP.md#r-0751), and to existing tasks [R-0711](../../../ROADMAP.md#r-0711), [R-0730](../../../ROADMAP.md#r-0730), [R-0731](../../../ROADMAP.md#r-0731) and [R-0727](../../../ROADMAP.md#r-0727).**

# 07 — Performance of Backend and Code Generation from Proved Guarantees

## Question

Can Concrete generate code that runs faster than C, C++, Rust and Zig? The argument for it: Concrete's
accepted safe code carries proved facts that the other languages either check at run time or leave to
the optimizer to guess. A bounds or overflow fact proved by the checker removes a check and its trap
path. A disjointness fact that follows from linear ownership and second-class references is exact,
not the result of a conservative alias analysis.

This note turns that argument into hypotheses that measurement can refute. It names the optimizations
that could give large wins, says what each needs and what each risks, and fixes the method for
comparing languages. It claims no result. The benchmark suite that tests the hypotheses is
[R-0749](../../../ROADMAP.md#r-0749). Measured speed and size stay report-only until the owner sets
a target against C from measured data ([R-0623](../../../ROADMAP.md#r-0623),
[speed target](../../decisions.md#decided-2026-11-08-speed-target)).

## <a id="hypotheses"></a>1. Hypotheses

Each hypothesis is a statement about Concrete's LLVM backend unless it names LCB. LCB results are
recorded beside them and compared separately ([§4](#methodology)).

- **H1 — at or above safe Rust where proofs remove checks.** On kernels where Concrete's evidence
  discharges every bounds and overflow check that idiomatic safe Rust keeps, Concrete runs at least
  as fast as safe Rust. The expected source of the gain is the removed checks, their panic paths and
  the vectorization those paths block.
- **H2 — parity with C and C++ on general code.** On code where C and C++ have no checks to remove,
  Concrete runs at parity: within a tolerance fixed before the first measurement.
- **H3 — large wins only on specific workloads, through the levers of [§2](#levers).** Large
  speedups, a multiple rather than a few percent, come only from the levers below and only on the
  workloads each names. Against idiomatic programs a lever can win outright. Against a hand-optimized
  program that applies the same transformation by hand, parity is the expected result, because a C
  programmer can write the transformed program directly. The claim is then that Concrete reaches the
  optimized form from the idiomatic source with a proof, not that it beats the optimized program.

## <a id="levers"></a>2. Levers

The guarantees these levers rely on are decided language rules
([PHILOSOPHY.md](../../PHILOSOPHY.md)): second-class references, linear ownership, no hidden traps
(rule 18), predictable execution with termination evidence (rule 16), and explicit effects through
`with(...)` (rule 11). Each lever is an optimization of the kind [R-0730](../../../ROADMAP.md#r-0730)
admits: an untrusted proposal checked by a proved validator, or a proved pass, never a heuristic
that is trusted. Every one must keep trap sites exact under R-0730's split provenance rule.

### <a id="lever-layout"></a>(i) Layout synthesis

- **What.** Field reordering to remove padding, hot/cold splitting, and array-of-structs to
  struct-of-arrays.
- **Why Concrete can.** References are second-class: no reference is stored or returned, so no
  pointer into an aggregate outlives a scoped borrow, and private layout is not observable to safe
  code. C and C++ expose layout through `offsetof`, pointer arithmetic and casts. Rust reorders the
  fields of a `repr(Rust)` struct but cannot change a collection from AoS to SoA, because a stored
  `&T` into an element fixes the element's layout. Zig keeps declared order for `extern` and `packed`
  structs and has no automatic AoS-to-SoA transform (its standard library offers a manual one).
- **Guarantee.** Second-class references; the raw-memory boundary of C4 (R-0610).
- **Owner.** [R-0731](../../../ROADMAP.md#r-0731), [note 02](02-layout-plan-synthesis.md). Packing
  and copy elision at slice 6, AoS↔SoA and hot/cold splitting at slices 7 and 13.
- **Risk.** It is owner-gated (private proved-convertible layouts). Concrete keeps predictable
  default layouts, so without approval it may pay padding that Rust's default reordering removes.
  Every borrow, FFI or raw exposure of an aggregate forces the materialized layout and a conversion,
  and the conversion can cost more than it saves. Rule 7 of the admission test asks that a reader can
  model the generated work: the chosen plan must be shown by `concrete inspect`
  ([R-0742](../../../ROADMAP.md#r-0742)).

### <a id="lever-vectorization"></a>(ii) Vectorization of loops whose checks are proved away

- **What.** Loop bodies with no trap path and with proved disjoint footprints, which LLVM's
  vectorizer accepts. Where an index is input-dependent, the source must handle it with an explicit
  branch (rule 18); when that branch's outcome is invariant over a range, the loop is versioned so
  the comparison runs once before a fast path and the original loop runs otherwise.
- **Why Concrete can.** Safe Rust keeps a bounds check on indexing that the optimizer cannot prove,
  and the panic path it adds stops vectorization; C has no check but needs `restrict` or a run-time
  alias test to vectorize. Concrete accepts no implicit trap, and its exclusivity facts give the
  disjointness `restrict` asserts without proof.
- **Guarantee.** No hidden traps; second-class references and `&mut` exclusivity (the C5 bridge).
- **Owner.** [R-0730](../../../ROADMAP.md#r-0730) (dependence, tail, bounds, effect and first-trap
  proofs, [note 01 §4](01-validated-passes-and-ub-free-opt.md#4-ub-free-ownership-driven-mid-end-optimizations))
  and [R-0711](../../../ROADMAP.md#r-0711) (the hints LLVM reads). Loops arrive at slice 4, arrays and
  indexing at slice 7; explicit SIMD types are a separate, owner-gated language question
  ([R-0726](../../../ROADMAP.md#r-0726)).
- **Risk.** Against idiomatic Rust iterators, which already avoid the checks, the expected gain is
  zero. Against C with `restrict`, it is parity. LCB has its own instruction selection and will not
  vectorize until LCB itself does, which is outside this note.

### <a id="lever-aliasing"></a>(iii) Exact aliasing facts for LLVM and the mid-end

- **What.** `noalias`, scoped alias metadata, `!range`, `nuw`/`nsw` and memory-effect attributes
  emitted where a fact proves them, and the same facts used by Concrete's own load/store forwarding,
  GVN and LICM.
- **Why Concrete can.** Function-argument `noalias` is what Rust already emits for `&mut T` and, with
  conditions, `&T`. Concrete adds disjointness of distinct owned roots, facts inside a function body,
  and memory effects that follow from an explicit `with(...)` set rather than an inference that must
  see every callee. C and C++ get this only where the programmer writes `restrict` and is right.
- **Guarantee.** Linear ownership; second-class references; explicit effects.
- **Owner.** [R-0711](../../../ROADMAP.md#r-0711) (LLVM attributes) and
  [R-0730](../../../ROADMAP.md#r-0730) (the `FactTable`,
  [note 01 §3](01-validated-passes-and-ub-free-opt.md#3-first-class-facttable-carrier-through-bir)).
  Slice 3 for arithmetic facts, slices 4–7 for exclusivity.
- **Risk.** Shared borrows may overlap, and roots reachable through raw pointers, trusted code or
  foreign calls get no exclusivity fact. Over Rust the expected gain is small; over C and C++ it is
  the gain of correct `restrict` everywhere. LLVM's use of scoped alias metadata is uneven, so a fact
  emitted is not a fact used: the suite must show the effect.

### <a id="lever-allocation"></a>(iv) Allocation planning from linear ownership

- **What.** A heap allocation whose size is bounded and whose release point the ownership rules fix
  is placed statically, in the stack frame, or in one frame-local region released at once. A uniquely
  owned value consumed by an operation that produces a value of the same layout reuses its storage
  in place.
- **Why Concrete can.** Linear ownership gives the exact release point and second-class references
  rule out escape, so the analysis is exact where C, C++ and Rust compilers need a conservative
  escape analysis (C++14 permits eliding `new`; LLVM removes unused allocation pairs and moves some
  fixed-size ones to the stack). Reuse in place is what Koka and Lean 4 do after a run-time
  reference-count test; Concrete knows uniqueness statically and needs no test.
- **Guarantee.** Linear ownership; second-class references; bounded execution for the size bound;
  per-lineage accounting (C7).
- **Owner.** New task [R-0750](../../../ROADMAP.md#r-0750), from slice 12 (allocation) and slice 13
  (`HeapArray`, `map_into`, `drain`). In-place reuse of non-heap destinations stays with R-0730
  (note 01 §4, item 3) and copy elision with R-0731.
- **Risk.** Allocation is visible by rule 3 and reported by rule 16, and the spec's allocation oracle
  decides which outcomes are admissible: removing an allocation must be a refinement under an
  admissible oracle choice, which the decided oracle may or may not allow for a fallible `alloc`. A
  placement may never move bytes into another allocator's lineage. Stack placement raises the
  final-binary stack bound, which must account for it. Allocation-dependent observations are not
  decided before the slice the [foundation question 17](../../decisions.md#foundation-q17) answer
  names.

### <a id="lever-superoptimization"></a>(v) Proof-backed aggressive rewrites and superoptimization

- **What.** Rewrites a heuristic compiler would not risk, proposed by a solver, an e-graph or an LLM,
  each accepted only when a kernel-checked validator establishes refinement, exact trap sites and no
  resource regression.
- **Why Concrete can.** Its semantics is executable Lean with no undefined behaviour, so equivalence
  is a checkable statement. A superoptimizer for C must reason about undefined behaviour and the
  `poison` and `undef` values LLVM's own rewrites have mishandled.
- **Guarantee.** No hidden traps; the executable semantics; explicit effects.
- **Owner.** [R-0732](../../../ROADMAP.md#r-0732) (validators, `concrete verify-opt`,
  [note 03](03-joint-solver-and-llm-verified-opt.md)), [R-0748](../../../ROADMAP.md#r-0748)
  (certificates), [R-0299](../../../ROADMAP.md#r-0299) (replay) and
  [R-0727](../../../ROADMAP.md#r-0727) (search with measured fitness).
- **Risk.** Large wins are confined to small hot kernels. Validation cost grows with function size,
  and the validator's work limit refuses large proposals. Most general code gains nothing.

### <a id="lever-partial-evaluation"></a>(vi) Partial evaluation and specialization

- **What.** Calls with arguments known at compile time are evaluated or specialized, and loops with
  a small proved bound are unrolled, with the compile-time work bounded in advance.
- **Why Concrete can.** C and C++ compilers inline, propagate constants and specialize functions
  under heuristic budgets because they do not know whether a call terminates or what it costs. C++
  `constexpr` and Zig `comptime` do this only where the programmer asks. Concrete's termination
  evidence and step bounds tell the compiler in advance what a call costs to evaluate, and an empty
  `with()` set makes purity a fact. These are compiler decisions with no source form, distinct from
  the owner-gated compile-time evaluation of [R-0716](../../../ROADMAP.md#r-0716) and from checked
  generic specialization ([R-0510](../../../ROADMAP.md#r-0510)).
- **Guarantee.** Bounded execution and termination evidence (rule 16, R-0574); step bounds
  ([R-0733](../../../ROADMAP.md#r-0733), [note 04](04-cost-preserving-and-compositional.md#1-cost-preserving-compilation));
  explicit effects.
- **Owner.** New task [R-0751](../../../ROADMAP.md#r-0751), from slice 5 (functions and calls).
- **Risk.** Inputs known at compile time are uncommon in real workloads beyond tables and
  configuration. A call that would trap must keep its trap at run time and at its site, never become
  a compile-time error, since that would change which programs are accepted. Code growth is bounded
  by the per-function resource rule. Folding across module boundaries reads bodies, so it follows the
  body-dependent invalidation of [note 05](05-semantic-query-db-and-audit-diff.md).

## <a id="no-win"></a>3. Where we expect no win, and what Concrete pays

- **C has no checks to remove.** H1's source of gain does not exist against C. H2 expects parity,
  not a win.
- **LLVM does most of the backend work.** On the LLVM backend, instruction selection, register
  allocation and scheduling are LLVM's in every language compared. Concrete's gain comes only from
  the IR it hands LLVM and the facts attached to it.
- **Input-dependent checks remain.** A check that depends on input is an explicit branch in Concrete
  source, at the same cost as Rust's check, unless versioning hoists it ([lever ii](#lever-vectorization)).
- **Checked arithmetic.** Where evidence cannot be found, the programmer writes `checked_*` with a
  handled failure, or the `wrapping_*` form. Rust's release profile wraps without a check, so this
  code can be slower than release Rust and equal to Rust with overflow checks on.
- **No undefined behaviour to exploit.** C compilers use signed-overflow undefined behaviour to widen
  loop induction variables and to reason about loop trip counts. Concrete must prove the same ranges
  as facts (R-0711, R-0730) or lose those optimizations.
- **Predictable default layout.** Without R-0731's approval, Concrete keeps declared field order and
  its padding.
- **Second-class references** forbid returning a reference, so some programs copy or pass indices
  where Rust would return a borrow.
- **LCB** is a verified backend with fewer optimizations. It is expected to trail LLVM for a long
  time; verified compilers such as CompCert have historically trailed optimizing compilers. That gap
  is the cost of the native proof and is recorded, not hidden.

Gains that are real but small: no unwinding tables or landing pads (traps do not unwind,
R-0616/R-0581), and `nounwind` everywhere it is proved.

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
3. Before timing, every program's output is compared with the others; a program whose output differs
   is excluded and the difference is recorded.
4. Fix tolerances, run counts and the benchmark list for a measurement before running it, and change
   them only in a recorded revision.
5. Benchmarks are chosen for coverage of workload classes, not for Concrete's results; a benchmark is
   never dropped because Concrete loses it.

**Toolchains and flags.** Pin every toolchain through the repository's nix flake and record exact
versions. Measure:

- C and C++: `clang -O2` and `clang -O3`, and a hardened mode (`-ftrapv` or
  `-fsanitize=undefined -fsanitize-trap=all` for C, libc++ hardening for C++);
- Rust: `--release` (overflow checks off, the default) and release with `overflow-checks = true`;
  `codegen-units = 1` recorded as a variant;
- Zig: `ReleaseFast` and `ReleaseSafe`;
- Concrete: both backends, LLVM and LCB.

Prefer a clang whose LLVM version matches Concrete's LLVM backend, so front-end effects are not
confused with LLVM version effects; record each compiler's LLVM version where it embeds one. Use the
same target CPU setting for every language, with a baseline target and a `native` variant.

**Machines.** The machine classes CI uses: x86-64 Linux (concrete-ci-2) for the LLVM comparisons, and
the GitHub-hosted AArch64 macOS runner where LCB runs. Shared runners are noisy, so CPU-bound runs
belong on a dedicated machine when one exists, and results from a shared machine are labelled as
such.

**Measurement.** Warm-up runs, then repeated runs interleaved across languages so drift affects all
of them equally. Report the median and a 95% confidence interval for the time ratio against each
competitor (geometric mean across a benchmark set), binary size, and, where the platform exposes
it, retired instructions, which are less noisy than time. An unstable result is retried and, if it
stays unstable, recorded as incomplete, as [R-0550](../../../ROADMAP.md#r-0550) does.

**Recording.** Every result is recorded against the exact Concrete commit SHA, backend, target,
machine class, toolchain versions and flags, like R-0550. Passed, failed, skipped and incomplete
measurements stay distinct.

**Ablation.** Each lever has a switch. A speedup is attributed to a lever only when the same SHA,
run with the lever on and off, shows it.

### <a id="growth"></a>Benchmark set growth per slice

The set grows with what the language can express ([slice table](../../../ROADMAP.md#vertical-slices)):

| Slices | What can be measured | Notes |
|---|---|---|
| 0–2 | Harness, recording, binary size and process start-up for a trivial program; tiny arithmetic kernels | No loops: a kernel's work is a constant and every compiler folds it. These slices validate the harness and give size and start-up comparisons only. |
| 3–5 | Branching kernels (slice 3), loop kernels (slice 4), call-heavy and recursive kernels (slice 5) | The first speed comparisons. See the input caveat below. |
| 6–7 | Struct kernels, arrays and indexing, the first H1 kernels against indexed safe Rust, the first layout kernels if R-0731 is approved | |
| 11 | Programs that read input: `grep`-like scanning and parsing over files and arguments | The first comparisons free of the input caveat; R-0623's target against C is set from this point. |
| 12–15 | Allocation, `HeapArray`, `Vec`, maps: hashing, parsers, graph kernels, allocation-heavy workloads for [lever iv](#lever-allocation) | |
| 18+ | Floating-point kernels: matrix multiplication, compression, inference kernels | |

**Input caveat (finding).** Before slice 11 a Concrete program reads no input: `main` returns an
exit code and every value is fixed at compile time. A kernel over constant inputs measures how much
each compiler folds as much as how fast its code runs, and C, Rust and Zig programs cannot be made
symmetric by hiding their inputs (for example behind `volatile`) because Concrete has no such form.
Until slice 11 the suite therefore (a) uses the same constants in every language, (b) sizes kernels
so that full unrolling and closed-form evaluation do not apply, (c) checks in each emitted binary
that the measured loop survives, and (d) reports a kernel any compiler folded separately from the
timed results.

## <a id="falsification"></a>5. What would falsify each hypothesis

- **H1** is falsified on its kernel set if the confidence interval of the Concrete/safe-Rust time
  ratio lies entirely above 1 plus the fixed tolerance, on kernels where Concrete's emitted code is
  verified to contain no check that Rust's contains. If Concrete still carries a check there, the
  result is a missed-fact finding against R-0711 or R-0730, not a test of H1.
- **H2** is falsified if the ratio against `clang -O2` lies entirely outside the tolerance band on the
  general set. Each such gap is attributed either to a language cost of [§3](#no-win) or to a code
  generation defect, which is filed.
- **H3** is falsified for a lever if its ablation shows no gain beyond noise on the benchmark named
  in its task, or if the gain does not exceed what the same lever's preconditions cost elsewhere in
  the set. A win against an idiomatic program that the optimized competitor matches supports the
  weaker claim of [§1](#hypotheses), not a speed advantage over that language.

## <a id="priorities"></a>6. How results feed optimizer priorities

Per lever, the suite reports the measured gap, the ablation gain, and how many benchmarks it moves.
Those numbers rank the levers in a report to the owner; they recommend, and the roadmap order changes
only through the usual decision rules. A benchmark regression on a commit is a finding filed against
the task that owns the affected stage. A hypothesis that is falsified is recorded as such in this
note, with the measurement it rests on. The data that sets R-0623's target against C is the
suite's C comparison from slice 11, and [R-0740](../../../ROADMAP.md#r-0740)'s scorecard shows the
latest results.
