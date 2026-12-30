# ROADMAP.md "Rules in force", as of 2026-12-30

Moved verbatim from ROADMAP.md at `9f651dd30`; only link paths changed. It is history: the rules in force
are in [CURRENT_RULES.md](../../project/CURRENT_RULES.md).

## Rules in force

Every task follows these rules. Each is a summary that links the dated record holding the rule and
its reasons, or says which part still awaits the owner; this file holds no rule of its own. Language rules are not decided here: they are the owner decisions in [decisions.md](../../decisions.md#owner-decisions), and the project and architecture decisions are [there too](../../decisions.md#decided-project) (decision row P20, 2026-11-05).
The design rules (one form per situation, one owner per fact, the most transparent long-term option,
verbosity that buys clarity) get one home in `PHILOSOPHY.md` when the `wip/philosophy` branch lands.

1. **The owner decides the language.** No agent, orchestrator or reviewer chooses, encodes or ships
   any side of an open language question. That includes doing so inside a fix, a test or a document.
   Agents bring options and a recommendation. An answer counts only when the owner gives it
   explicitly, and whoever records it writes its date in [decisions.md](../../decisions.md)
   ([recording rule](../roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-02--owner-recording-rule),
   [AGENTS.md](../../../AGENTS.md#rules)).
2. **Lean is the specification.** Each rule is a Lean definition with its rule ID, a doc comment in
   plain words and its conformance examples. The normative definitions form one authoritative library
   in cohesive modules, with `ConcreteSpec/Spec.lean` as its public import, and proofs and tooling
   live in files that import it (R-0560); a browsable owner view is generated from the same sources
   ([revised 2026-11-06](../../decisions.md#decided-project-long-term-2026-11-06)). No prose is generated from Lean. Machine
   views (the rule registry, IDs and manifests) are derived and have a staleness gate. The user guide
   teaches and links the rules, and states none of its own. Prose chapters are retired as their rules
   land in Lean, and a chapter is retired only after a browsable rendering of the Lean rules and a
   rule-by-rule coverage report show that every rule it states has a Lean definition (R-0555)
   ([2026-11-01](../roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-01--lean-as-the-only-source),
   [revised 2026-11-04](../roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-04--lean-is-the-specification)).
3. **The new compiler is built from the spec.** `ConcreteSpec` imports nothing from any compiler. It
   holds:
   - the grammar as data, with its LL(1) check;
   - Core with identities from the start;
   - the statics as inductive judgments, the only normative form, with a checker proved to
     correspond;
   - the one elaborator;
   - the clock-indexed evaluator, which is the reference interpreter;
   - the conformance examples.

   The compiler imports it and builds a proved lowering chain below Core. Slice 0 starts with the
   unverified BIR → LLVM and BIR → LCB-IR → Lean Compiler Backend paths. CI extends
   cross-backend observation comparison in `B0b`; later slices extend the same paths. The BIR → LCB-IR adapter is the first backend proof (`B0b`), and the
   bounded BIR → LCB → native proof pilot follows slice 5 once branches, loops, calls, frames and
   the multi-frame trap ABI exist (LP0, [2026-11-06](../../decisions.md#decided-project-long-term-2026-11-06),
   revised [2026-11-22](../../decisions.md#decided-2026-11-22-roadmap-reordering))
   ([decision](../roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-01-and-2026-11-02--new-compiler-and-retention-contract),
   [revised 2026-11-05 and 2026-11-06](../../decisions.md#decided-project-proof-infrastructure)).
4. **The old tree is legacy.** The owner chose a `legacy/` folder on main on 2026-11-04 and approved
   the restart details below on 2026-11-05 (decision rows P5–P8, P21, P22;
   [record](../../decisions.md#decided-project-restart)).
   In one train, everything old moves under `legacy/`: the compiler, its scripts, tests, examples, std, proofs, gates, docs, research, site
   and bug ledger. `legacy/` is a byte-frozen snapshot of main's tree at the move commit. It is never
   patched and never run. One root check refuses any modification or addition under it, and any
   deletion except one its retention row (below) allows. Its gates are not
   re-run: they were qualified at `legacy-compiler-final`, and its evidence stays replayable from that
   tag. The differential oracle is built from the tag in its own isolated checkout, not from
   `legacy/` (R-0564). The infrastructure for the new root is prepared beside the old tree (T0,
   R-0568) and rehearsed on the exact candidate root (T1, R-0563), and the move comes after (T2,
   R-0558). The root starts minimal. A file comes back from
   `legacy/` only when a slice needs it, in that slice's change. Live tooling stays live: landing,
   review, the hooks, CI and the changelog. `legacy/` is kept much longer than first planned, as the
   reference for ideas the new design may have forgotten (owner, 2026-11-06): nothing is deleted at
   B3. A short ideas sweep of `legacy/` covers each of phases C, D and E's areas, at the latest at that phase's start
   (R-0591, R-0597, R-0598). `legacy/`, the old pipeline included, is deleted in one change once the
   new compiler implements a full real program such as RocksDB, ethrex or similar (LD, R-0590; in the
   slice plan the earliest is the RocksDB acceptance program after slice 17), and only when a final ideas sweep has dispositioned every idea (carried, planned,
   deferred or dropped on purpose), every row of the root retention manifest `RETENTION.tsv`
   (R-0562) is resolved, and the owner explicitly approves. Retained assets (corpora, regressions,
   examples, std, the bug ledger, the site and docs) migrate as slices need them. That manifest and
   the [task disposition table](../roadmap-2026-11/task_disposition.tsv) live outside
   `legacy/` and survive its deletion.
5. **Authority uses permissions and values.** `with(...)` is compile-time permission, and linear values
   are the resources. An operation needs both. `main` consumes the target's grant values. Allocation
   takes an allocator value and can fail. Filesystem access goes through directory values
   ([decision](../roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-01-and-2026-11-02--authority-design)).
6. **The proof grows in a fixed order.**
   1. State the semantic contract and the final theorem first, with values-to-bytes as a named
      boundary.
   2. Executable Core semantics, where running out of fuel is distinct from divergence, with type,
      ownership and effect soundness.
   3. One minimal end-to-end path, built in cumulative slices from slice 0: each used lowering lands
      with its preservation and output-invariant proofs, and the composed theorem, with its named
      premises, is checked from the first slice
      ([decision](../../decisions.md#decided-project-proof-infrastructure)).
   4. Functional models for safe code.
   5. Open-module correctness and C contracts.
   6. Ghost permissions for trusted code.
   7. SMT-checked lowering.
   8. Proof-producing equality saturation.

   Parsing, linking and native-image assumptions stay explicit, and only kernel-checked proofs count.
   Before items 4–7 are built, their supported subsets, representations and residual assumptions are
   proposed to the owner
   ([proof order](../roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-01--compiler-proof-order)).
7. **The specification criteria still bind.** These are owner decisions, audit, simplification,
   refusal coverage, conformance, code matching the spec, Lean links and the outside-reader test. They
   are read through rule 2
   ([criteria](../roadmap-2026-11/ROADMAP_DECISIONS.md#2026-10-30--specification-first)).
   Other documentation cites the Lean rules and loses any statement they contradict
   ([documentation rule](../roadmap-2026-11/ROADMAP_DECISIONS.md#2026-10-30--documentation-follows-the-spec)).
8. **Validation semantics do not change.** Every result is bound to an exact SHA. Every result is one
   of passed, failed, skipped, cancelled or incomplete
   ([promotion pipeline](../../../legacy/docs/project/PROMOTION_PIPELINE.md#promotion-pipeline)). A faster path never
   reports a check it did not run as passed.
9. **Codex reviews everything.** Every change, plan, specification, decision row and piece of
   infrastructure is reviewed by Codex before it is published or brought to the owner. A second,
   independent reviewer (Kimi, Grok or agy/Gemini) reviews as well when one is available; when none
   is, its absence is recorded with the review, never assumed
   ([record](../../decisions.md#decided-project-review)). Codex and agy review the grammar,
   with Gemini Neon for agy when available ([November 25 extension](../../decisions.md#decided-2026-11-25-freeze-and-grammar)).
10. <a id="rule-small-landings"></a>**Landings are small and are measured against size estimates**
    ([2026-12-02](../../decisions.md#decided-2026-12-02-slice0-landing-and-size)). There is no long-lived experimental branch. A proof spike gets a small
    fixed number of writer rounds, set per slice. When the rounds end, the pieces of its result that
    qualify land behind the normal checks, possibly as a partial landing. A piece qualifies only if
    it is self-contained, kernel-checked and `sorry`-free and leaves no dead code and no unproved
    pass on main. If no piece qualifies, the spike closes without a landing, and any further spike
    gets its own scope and round limit. A landing drops the spike's dead
    scaffolding, and each witness kept on main justifies a non-vacuity claim the validator cannot.
    Each landing step reports the lines it adds, removes and nets on main against its estimate,
    split into Lean lines in the slice-budget unit, other Lean lines and non-Lean lines under `scripts/` (scripts, goldens and data).
    Net lines judge the size goal; gross added and removed lines judge review size, since a small
    net can hide large churn. Rough gross estimates are set before each landing is prepared. A step well over its estimate is a
    non-blocking review finding: the reviewer escalates it to the coordinator, and to the owner
    when the overrun is large. Each slice also has a [size budget](../../../ROADMAP.md#slice-size-budgets), counted in
    the unit defined there, and reports its actual size at closure. Slice 0's landing steps, their
    estimates and the requirement that slice 0's steps 1–7 land much less than the spike adds beyond
    step 0 are in [R-0743](../../../ROADMAP.md#r-0743). Slice 0's step 0 is a one-time catch-up landing for branches
    from before 2026-12-02, not a precedent under this rule.
11. <a id="rule-green-freeze-points"></a>**Only a green version is frozen**
    ([2026-12-02](../../decisions.md#decided-2026-12-02-agreement-and-freeze-points)).
