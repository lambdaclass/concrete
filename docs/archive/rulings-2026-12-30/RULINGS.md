# Archived rulings, 2026-12-30

Records moved verbatim from [decisions.md](../../decisions.md) as of `9f651dd30`; only link paths
changed. Nothing here is in force. [README.md](README.md) says why each one moved.

<a id="decided-2026-12-02-step0-contents"></a>
## Decided 2026-12-02 — Contents of slice 0's landing step 0 (delegated ruling)

Status: decided (delegated Slice 0/1 decision). This is not the owner's own decision.
Source: delegated under the [November 25 delegation](../../decisions.md#decided-2026-11-25-freeze-and-grammar)
(item 7: Claude, Codex and agy all agree; scoped to Slices 0 and 1). All three models (Claude, agy
and Codex) agree on the final ruling (v4 with the v6 delta), so the delegation condition is met.
Reported to the owner on 2026-12-02.

Rulers A and B were two independent Claude (Opus) agents. Each read the facts on its own, and they
agreed on the first version (v1) after three reconcile rounds. Codex and agy then reviewed the
ruling over six rounds (five revisions). They found implementation errors, and the coordinator
revised the ruling each time (v2 to v6). Durable copies of the final ruling text and the verdict
summaries are in the PR #286 discussion ([final ruling and agy/Codex
verdicts](https://github.com/lambdaclass/concrete/pull/286#issuecomment-7338423823), [independent
Claude verdict and clarifications](https://github.com/lambdaclass/concrete/pull/286#issuecomment-7338626065)).

Verdicts, all dated 2026-12-02, each bound to the revision it covered:

| reviewer | model | ruling | verdict |
|---|---|---|---|
| ruler A | Claude (Opus) | v1 | agreed jointly with ruler B after reconcile |
| ruler B | Claude (Opus) | v1 | agreed jointly with ruler A after reconcile |
| coordinator | Claude (Opus) | v2–v6 | authored the revisions, folding in the Codex and agy findings |
| agy | Gemini (gemini-4-neon-xhigh) | v4 with the v6 delta | AGREE: no new blocking problem; both v5 reviews' blockers resolved |
| Codex | gpt-6.2-sol (Codex CLI 0.166.0) | v4 with the v6 delta | AGREE-WITH-FOLLOWUPS: no new blocker; one wording follow-up in the ruling, that the probe's earlier checks apply before its reseal branch |
| independent Claude reviewer | Claude (Opus) | v4 with the v6 delta | AGREE-WITH-FOLLOWUPS: 8 clarifications and no blockers; among them, G6 moves `finite_next` unchanged and does not land `steps_append` or `finite_steps` |

The owner decided only that step 0 lands alone, first, as an interim seal
([owner record](../../decisions.md#decided-2026-12-02-slice0-landing-and-size)). The ruling settles its contents:

1. **The seal is not split.** A pin covers a whole file byte for byte. The interim SSA-lowering
   tail of `Concrete/Interfaces/Contracts.lean` is coupled to content that survives. Its review
   covers soundness (no false, vacuous or weakened producer obligation), and it is marked interim.
2. **Commit order.** Each commit must build.
   1. The rebuilt prefix: 69 commits on `wip/slice0-freeze`, reproducing the tree of spike commit
      `9ae2db677` apart from the manifest.
   2. G1, the trust ban.
   3. G2, the External re-check, without the hunk that imports a module which never exists on
      step 0.
   4. The mutation-harness core: the final `scripts/checks/lib/mutant_build.py` and
      `module_graph.lean`.
   5. G6, the generic refinement lemmas, moved to `Concrete/Memory/RunLemmas.lean`. `finite_next`
      moves unchanged; `steps_append` and `finite_steps` do not land.
   6. G5a, the Lean module split (`Concrete/Memory/StepOutcome.lean`,
      `Concrete/Memory/TransferRollbackControl.lean` and the matching hunks). It lands here so that
      G3 sees the final set of Lean modules.
   7. G3, the equation owners, derived bottom-up on that final tree (item 3).
   8. G4, the trust-ban follow-ups.
   9. G7, the emit comparison and the Stages import.
   10. G5b, the rest of the mutation harness: its scripts and controls, the job split, the
       required checks, and peaks re-measured on step-0 CI.
   11. G8 onward if needed, one named group per further CI failure. Work stops if a fix needs proof
       content not already reviewed on `wip/fz-ir1`.
   12. Last, the re-pin of `scripts/checks/lib/stage_interfaces.sha256` and the doc changes in
       `docs/compiler/STAGE_INTERFACES.md`, keeping both the interim-seal paragraph and the
       mixed-lifetime explanation.
3. **Owner lines, derived bottom-up.** The derivation starts from empty owner bodies, an empty
   reseal ledger and an empty exceptions file. Each round runs the probe's census and owners modes
   separately, classifies every observation (definer, exporter, name), adds the owner lines and
   pins, and rebuilds. It uses the
   predicates of the reviewed probe `scripts/checks/compiler/import_fidelity.sh` at `6580b6917`.
   The probe is the authority for classification; the list below summarizes it. Each observation
   is one of:
   - a reseal pin;
   - an owner line, in the unsealed definer, in `<Root>.SealedEquations.<rest>` for a public
     name of a sealed definer, or in `ConcreteSpec/CoreEquations.lean` for a Lean-core collision between project
     modules;
   - an exceptions row;
   - unexplained, which stops the work.

   The rounds repeat until one adds nothing.
4. **Excluded.** `CheckpointSimulation.*` until its consumer lands, every `SSARenaming*` and other
   spike file, and the spike's landing-inventory rows. The emit-comparison commits are now included
   as G7.
5. **Gates on the exact tip.**
   1. Prefix and closed scope. The diff from `9ae2db677` to the prefix touches only the manifest,
      which equals its `wip/slice0-freeze` blob. The diff from `9ae2db677` to the tip touches only
      the named groups, the manifest, `docs/compiler/STAGE_INTERFACES.md` (and `docs/decisions.md`
      if touched), the regenerated goldens, and the files listed in the gate-8 evidence table,
      which carry step 0's own equation-owner wiring (clarification 5 of the independent Claude
      review).
   2. An inventory in the PR body sorts every path of that diff into exactly one class, including
      each file admitted through the gate-8 evidence table.
   3. A spike scan finds no spike name.
   4. The 22 sealed files are byte-identical to `9ae2db677`, and the seal check passes 22 of 22.
   5. The old→new SHA map has regrouped-from entries for each group.
   6. Full CI passes on the exact tip. That includes the three mutation checks, "Mutation controls
      (Lean)" and "LLVM mutation controls (${{ matrix.arch }})" for x86-64 and aarch64-macos, with
      zero re-measure warnings, measurements from step-0 CI, hook evidence and the landing gates.
   7. Review: a delta review of each group against its sources, a review of the complete PR diff
      against origin/main, and full CI on the merge-queue candidate.
   8. Owner lines. The landed owner lines equal the canonical realization lines that cover the
      cumulative owner-line demands across all rounds. The landed pins and exceptions equal the sets
      observed at the fixpoint round. No observation is unexplained. The per-round classified table
      is the evidence. The shipped `import_fidelity.sh` passes unmodified on the tip with the real
      ledgers.

   Step 0 is not split: `wip/slice0-freeze` was never green on its own (CI run 46609255840).

<a id="decided-2026-11-21-review-sandbox-removal"></a>
## Decided 2026-11-21: review sandbox branch removal

Status: decided
Source: owner

The question was whether to park or continue `wip/review-sandbox`, the reviewer-run
sandboxing branch, after 15 rounds with four findings open. Owner reply, verbatim:

~~~text
regarding it tooling park it or remove it fi it's good to clean as you prefer
~~~

The coordinator chose removal, with a backup outside the repository. Current review
tooling on main remains in service.

Two round-15 findings also apply to main at `88acab3d0`: delta reviews lack a bound
predecessor and verdict and findings notes can be published independently. Both are
recorded in the [issue ledger](../../../ISSUES.tsv) as ISS-0098 and ISS-0099, respectively.
The other two findings concern patch-digest verification and review-driver locks
introduced on the abandoned branch.

<a id="decided-2026-11-21-extra-review-rounds"></a>
## Decided 2026-11-21: extra review rounds

Status: decided
Source: owner

Owner reply, verbatim:

~~~text
yes move secret to after 1.0, 2 3 more rounds, arithmethci ok 4 more rounds,
~~~

The owner granted three more focused review rounds to the ownership spec piece
(`wip/spec-f16-own-o3`) and four more to the arithmetic switch-over
(`wip/spec-f31-scalar-migration`).

<a id="recent-decisions"></a>
## Recent decisions

Each row records a decision and its reason. A language rule itself is its Lean definition in
[ConcreteSpec/](../../../ConcreteSpec/), which governs once it lands. Older slice numbers, pre-Slice-0
Core-freeze timing, `B0`/`LP0` staging and upfront JSON schema-freeze notes in the pre-2026-11-22
bullets below are historical; current scheduling is governed by the
[2026-11-22 reordering](../../decisions.md#decided-2026-11-22-roadmap-reordering) and
[LLM inference / float-order](../../decisions.md#decided-2026-11-22-llm-inference-showcase-and-float-order) records.

- The core statement ([row](../../decisions.md#decided-project-core-statement)).
- Proof infrastructure from the first commit ([row](../../decisions.md#decided-project-proof-infrastructure)).
- No hidden traps, and termination evidence or a report of the permitted unresolved obligations ([row](../../decisions.md#decided-project-no-hidden-traps)).
- The `checked_*`, `#[proof]` and `#[may_not_terminate]` spellings ([row](../../decisions.md#decided-project-no-hidden-traps)).
- The per-function facts report and query ([row](../../decisions.md#decided-project-facts-report)).
- The predictable policy ([row](../../decisions.md#decided-project-predictable-policy)).
- Reproducible builds from slice 0 ([row](../../decisions.md#decided-project-reproducible-builds)).
- The spec layout: one library in modules ([row](../../decisions.md#decided-project-long-term-2026-11-06)).
- A minimal root ([row](../../decisions.md#decided-project-lean-root)).
- The LCB joins slice 0 ([row](../../decisions.md#decided-project-proof-infrastructure)).
- Policies and declared assumptions in `Concrete.toml` ([row](../../decisions.md#decided-project-concrete-toml)).
- `legacy/` kept until the new compiler implements a full real program such as RocksDB or ethrex ([row](../../decisions.md#decided-project-restart)).
- OS-level sandboxing is outside the compiler's scope ([row](../../decisions.md#decided-project-os-sandboxing)).
- Diagnostics are checker outputs ([row](../../decisions.md#decided-project-diagnostics-2026-11-06)).
- Heap facts and memory policies ([row](../../decisions.md#decided-project-memory-2026-11-06)).
- Secrets, noninterference and constant time ([row](../../decisions.md#decided-project-infoflow-2026-11-06)).
- The new compiler pipeline ([row](../../decisions.md#decided-project-pipeline-2026-11-06)).
- Thin vertical slices and their order ([row](../../decisions.md#decided-project-vertical-slices-2026-11-06)).
- What Concrete takes from SPARK ([row](../../decisions.md#decided-project-spark-2026-11-06)).
- Trap line, default layout and spec version ([row](../../decisions.md#decided-project-runtime-2026-11-06)).
- The slice-0 surface: `concrete build`, `concrete facts`, unsupported-form refusals, leading zeros ([row](../../decisions.md#decided-slice0-surface-2026-11-06)).
- The outside readers' model-first ordering ([row](../../decisions.md#decided-project-outside-readers)).
- Step bounds: the model at slices 4–5 and proofs at slice 8 ([row](../../decisions.md#decided-2026-11-07-step-bounds)).
- All seven showcases and their slices ([row](../../decisions.md#decided-2026-11-07-showcases)).
- Concurrency at final slice 28, then ethlambda and the encrypted tunnel ([row](../../decisions.md#decided-2026-11-07-final-slices)).
- Struct invariants in source at slice 17 ([revision](../../decisions.md#decided-project-spark-2026-11-06)).
- Test runner at slice 8, formatter at 17, LSP later ([row](../../decisions.md#decided-2026-11-07-tools)).
- Flagship and compiler speed tracking ([row](../../decisions.md#decided-2026-11-07-performance)).
- Stack bounds from slice 0 and randomness from slice 6 ([row](../../decisions.md#decided-2026-11-07-stack-randomness)).
- Where the decisions and their work are tracked, with a home and a gate per item ([row](../../decisions.md#decided-2026-11-07-tracking)).
- The trusted-base statement, differential fuzzer, sanitizers, binary-size tracking and frozen JSON schema ([row](../../decisions.md#decided-2026-11-07-early-evidence)).
- The documentation and tooling cleanup is approved, not performed by that record ([row](../../decisions.md#decided-2026-11-07-cleanup)).
- The shared foundation is written and frozen in Lean first, then each slice adds its rules ([row](../../decisions.md#decided-2026-11-07-foundation-first)).
- The Lean foundation, contracts C1–C10, and the answers to its sixteen questions ([row](../../decisions.md#decided-2026-11-08-foundation)).
- A std-per-slice table in the roadmap; no user-guide chapter per slice for now; the written grammar before the parser; a speed target against C at slice 16 ([row](../../decisions.md#decided-2026-11-08-std-table)).
- Capabilities stay as decided, `with(...)` permission sets plus grant values; confirmed, no revision ([row](../../decisions.md#decided-2026-11-08-capabilities-kept)).
- Every branch gets an agy review too ([row](../../decisions.md#decided-project-review)).
- The November 12 `char` decision ([row](../../decisions.md#decided-2026-11-12-char)).
- The source-backed language answers and limits of the surviving evidence ([row](../../decisions.md#decided-2026-11-08-language)).
- Eleven plan and process decisions: UBSan dropped, a complete adapter theorem, smaller landing scripts, Claude's quota on the critical path, the front end now, one decisions writer, risk-capped reviews, one clones folder, a later no-libc runtime, a compile-speed budget and the termination wording ([row](../../decisions.md#decided-2026-11-08-eleven)).
- Secrets, wiping and F26b deferred after 1.0 ([row](../../decisions.md#decided-2026-11-21-secrets-after-1-0)).
- Compiler stage scaling gate (`R-0550`) and checker-validated fix suggestions (`R-0479`) ([row](../../decisions.md#decided-2026-11-22-scaling-and-diagnostic-fixes)).
- Roadmap reordering (`B0a`/`B0b` split, `LP0` after Slice 5, incremental `A2i` with `A2c` Core freeze and `R-0178` JSON schema freeze at 0.1 / Slice 11, reordered Phases C & D, nightly heavy meta-gates, paused new Phase T meta-tooling) ([row](../../decisions.md#decided-2026-11-22-roadmap-reordering)).
- Local LLM inference showcase (`concrete-llm`), Slice 18/19 float swap, hard spec-first-per-slice rule, and `Concrete.toml` per-function step/complexity budgets ([row](../../decisions.md#decided-2026-11-22-llm-inference-showcase-and-float-order)).
- Explicit composable `[policy]` clauses in `Concrete.toml` with no opaque `"strict"` mode word (`concrete init --strict` emits explicit lines as a template) ([row](../../decisions.md#decided-2026-11-22-explicit-policy-clauses)).

<a id="rules-a-decision-changed"></a>
## Rules a decision has changed

The chapters were brought into line on 2026-11-03 under the owner's explicit prose-cleanup
revision of the Lean-only source decision. The table records the audit and its disposition; an
undecided dependency remains explicitly linked to the target Core proposal rather than designed here.

| Rules | What the audit found | Governing decision | Disposition |
|---|---|---|---|
| TRUST-9 | `main` receives a root resource, splits it, and resources descend from it. | authority rule 12; revised OD8/38 | Fixed in prose 2026-11-03. |
| TRUST-8/9/10 | Tokens model resources, effects appear as token parameters, and there is no separate effect system. | Authority introduction and rules 1–2, 8, 11 | Fixed in prose 2026-11-03. |
| TRUST-D1/4 | Capabilities include `File`, `Console`, and `Random`. | authority rule 13 | Fixed in prose 2026-11-03. |
| TRUST-4, TYPE-D1 rationale | `Std` expands to all operational capabilities. | authority rule 6 and introduction | Fixed in prose 2026-11-03. |
| Syntax introduction | Capability names are contextual; `ghost` is contextual. | authority rule 13; OD73/81/90; OD50 | Fixed in prose 2026-11-03. |
| MEM-5, OWN-15 tables | `alloc(v)` directly returns an owned heap value. | Allocation decision | Fixed in prose 2026-11-03. Allocator identities, dependency discipline and complete failure contracts remain [undecided: see the target Core proposal](../../decisions.md#core-allocator-identities). |
| MEM-5 and resource descriptions | Heap/container types have no allocator identity: `Heap<T>`, `Vec<T>`, `String`. | Allocation decision | Fixed in prose 2026-11-03. Allocator identities, dependency discipline and complete failure contracts remain [undecided: see the target Core proposal](../../decisions.md#core-allocator-identities). |
| STMT-2 | OOM is terminal; recovery is a workload-gated backlog item. | Allocation decision | Fixed in prose 2026-11-03. |
| MEM-5/7, TYPE-10, OWN-15 | `free(h)` releases storage and returns its payload; a Copy result can disappear as part of consumption. | OD59; clarified OD140 | Fixed in prose 2026-11-03. Allocator identities, dependency discipline and complete failure contracts remain [undecided: see the target Core proposal](../../decisions.md#core-allocator-identities). |
| STMT-7 | `main` takes no parameters until an implementation task lands. | authority rule 12; revised OD38 | Fixed in prose 2026-11-03. |
| STMT-7 | `main` returns `u8` or `Unit`, with `Unit` mapped to zero. | 2026-11-02 main decision | Fixed in prose 2026-11-03. |
| STMT-10 | Tests return `i32`. | Revised OD146 | Fixed in prose 2026-11-03. |
| SCOPE-2 | Types, traits, and modules are categorically “another namespace” and therefore not collisions. | Completed OD43; OD67 | Fixed in prose 2026-11-03. |
| TRAIT-D1 rationale | Impl target lookup includes a sibling submodule’s declarations as an implicit fallback. | Explicit-child decision, completed OD43 | Fixed in prose 2026-11-03. |
| Modules introduction and MOD-7 rationale; accepted examples throughout modules/types/FFI | Inline `mod m { … }` is an available module form. | OD33/61 | Fixed in prose 2026-11-03. |
| MOD-4 | Loads `X.con` or `X/mod.con`. | OD142 | Fixed in prose 2026-11-03. |
| TRUST-6 | Trusted functions, externs, and raw operations require `trusted mod`. | OD61 | Fixed in prose 2026-11-03. |
| PAT-1/6, SYN-4, scope introduction | `if let` and `while let` are supported forms with specified semantics. | OD52 | Fixed in prose 2026-11-03. |
| PAT-5/10/11, OWN-5/15 | Refutable destructuring uses `let … else`; rules explain its fallback and mutability. | OD52/85 | Fixed in prose 2026-11-03. |
| PAT-2/3/4/7/9, TYPE-5, OWN-15 | Guards affect matching, coverage, commitment, and moves. | OD55 | Fixed in prose 2026-11-03. |
| PAT-3/7, OWN-15, REF-9 rationale | Range patterns match integer intervals. | OD56/41 | Fixed in prose 2026-11-03. |
| TYPE-7/11, STMT-4/5, OWN-15;  | Struct update `..base` supplies fields, has evaluation order, and copies fields. | OD53 | Fixed in prose 2026-11-03. |
| TYPE-11/21/24, OWN-D1/15, REF-3/5, MOD-9;  | Newtypes exist, have representation rules, constructors, `.0`, casts, and imports. | OD54/123/155 | Fixed in prose 2026-11-03. |
| REF-D3, SCOPE-D1;  | Borrow blocks bind a region via `in R`. | OD57 | Fixed in prose 2026-11-03. |
| OWN-8 rationale; REF-5/12 rationale | Auto-borrowed receivers are ordinary supported places; elaboration builds implicit receiver borrows. | OD32 | Fixed in prose 2026-11-03. |
| MEM-4 accepted example; OWN-15 heap-field row | `h.f` works directly through `&Heap<S>`/`&mut Heap<S>`. | OD30/36 | Fixed in prose 2026-11-03. Exact heap-array view remains [undecided: see the target Core proposal](../../decisions.md#core-heap-array-view). |
| TRUST-13, TRUST-4 exception; accepted example  | Reference-to-pointer conversion is safe and needs neither trust nor `Unsafe`. | OD98 | Fixed in prose 2026-11-03. |
| MEM-9, ARITH-13 | Proven runtime violations are refused only outside trusted/`Unsafe` functions. | OD118 | Fixed in prose 2026-11-03. |
| CON-3 | Contracts read parameters and `result`. | OD143 | Fixed in prose 2026-11-03. |
| STMT-11 and execution prose; OWN-13 rationale | Remaining locals “are destroyed”; storage teardown versus `Destroy` remains open. | OD69 | Fixed in prose 2026-11-03. |
| OWN-17 | Deferred Copy results are implicitly dropped. | OD140; authority rule 9 | Fixed in prose 2026-11-03. |
| OWN-5; catalog | `discard` accepts any Copy value. | OD62 | Fixed in prose 2026-11-03. |
| REF-10 | An exclusive-reference binding may go unused. | OD62 | Fixed in prose 2026-11-03. |
| SYN-1 and introduction | The external EBNF governs acceptance exactly. | OD150/77 | Fixed in prose 2026-11-03. |
| SYN-6 | A char literal is any one character; non-ASCII behavior is left open. | OD137 | Fixed in prose 2026-11-03. Revised 2026-11-12: the earlier char-literal description is superseded ([decision](../../decisions.md#decided-2026-11-12-char)). |
| TYPE-6 | Comparisons take numbers only; bool/char support is unresolved. | OD42 | Fixed in prose 2026-11-03. Revised 2026-11-12: OD42’s mixed char/byte example is superseded ([decision](../../decisions.md#decided-2026-11-12-char)). |
| TRAIT-6 and introduction; rationale  | Ambiguous bound-method calls are refused and qualification does not exist. | OD6, completed 2026-11-02 by the qualified call `Trait::method(&x, ...)` | Fixed in prose 2026-11-03. |
| PAT-8 and accepted examples; PASS-6; CON-4 | Rules/examples still accept or regulate C-style `for` headers. | OD47/61 | Fixed in prose 2026-11-03. |
| Conformance examples across all 15 rule chapters; e.g. | Unqualified accepted fixtures use removed aliases/forms, wrong `main` results, or unused named bindings. | Alias/main decisions; OD33/52–57/62 and others above | Fixed in prose 2026-11-03. |
| README and overview authority description | Markdown sentences are normative except where semantics later lands; the written directory is the language source. | the Lean-only source decision (ROADMAP) | Fixed in prose 2026-11-03. |
