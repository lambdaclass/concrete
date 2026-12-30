# Current rules

The rules every task follows today, on one page. Each line summarizes a recorded decision and links it;
the linked record governs, and this page makes no rule of its own. A change to a rule changes its line
here in the same commit. A line that no longer applies is removed, and its record moves to the
[rulings archive](../archive/rulings-2026-12-30/README.md) once nothing in it is in force.

Where things live: design rules in [PHILOSOPHY.md](../PHILOSOPHY.md), decisions in
[decisions.md](../decisions.md), the plan in [ROADMAP.md](../../ROADMAP.md), workflow in
[AGENTS.md](../../AGENTS.md).

Rules 1–11 keep the numbers they had in ROADMAP.md, because other documents cite them.

## Deciding

1. **The owner decides the language.** Agents bring options and a recommendation, and never choose,
   encode or ship a side of an open question. An answer is recorded with its date and the owner's words
   ([recording rule](../decisions.md#decided-project-recording), [AGENTS.md](../../AGENTS.md#rules)).
   For slices 0 and 1 only, Claude, Codex and agy may decide by unanimous agreement
   ([delegation](../decisions.md#decided-2026-12-02-agreement-and-freeze-points),
   [while agy is unavailable](../decisions.md#decided-2026-12-03-without-agy)). Mechanical defaults go on
   the [veto list](../decisions.md#mechanical-defaults-and-owner-veto-list).

## Building

2. **Lean is the specification.** Each rule is a Lean definition with a plain-words comment and
   examples; no prose is generated from it
   ([decision](../decisions.md#decided-project-lean-is-the-spec)).
3. **The compiler is built from the spec, spec first.** No compiler code for a construct without its
   Lean spec; the whole language need not be specified first
   ([decision](../decisions.md#decided-2026-11-22-llm-inference-showcase-and-float-order)).
4. **`legacy/` is frozen** until its deletion conditions are met and the owner approves
   ([decision](../decisions.md#decided-project-restart)).
5. **Authority uses permissions and values.** An operation needs both
   ([authority rules](../decisions.md#decided-2026-11-02-authority)).
6. **Proofs have a fixed order and an honest label.** Language features may land unproved, labelled and
   tested against the Lean evaluator. Proofs follow and gate only the verified label. Only the LCB
   backend is proved; LLVM never is
   ([2026-12-30](../decisions.md#decided-2026-12-30-real-programs-first),
   [proof order](../decisions.md#decided-project-proof-order)). Structural passes are checked by proved
   validators by default ([checker-first](../decisions.md#decided-2026-12-02-checker-first)).
7. **The specification criteria bind,** and other documents follow the spec
   ([decision](../decisions.md#decided-project-spec-first),
   [documentation](../decisions.md#decided-project-docs-follow)).

## Checking and landing

8. **Results are exact.** Each is bound to a commit SHA and is one of passed, failed, skipped,
   cancelled or incomplete. A check that did not run never counts as passed
   ([semantics](../../legacy/docs/project/PROMOTION_PIPELINE.md#promotion-pipeline)).
9. **Codex reviews everything,** with a second independent reviewer when one is available
   ([decision](../decisions.md#decided-project-review)). Soundness bugs, wrong semantics, false theorems
   and broken builds block; the rest are notes
   ([proportion](../decisions.md#decided-2026-11-22-direction)). Rounds are capped: two for docs and
   roadmap, three otherwise ([limit](../decisions.md#decided-2026-12-14-review-rounds)).
10. **Landings are small, and size budgets block.** Each slice has a
    [budget](../../ROADMAP.md#slice-size-budgets) for new code; a landing past it waits for the owner.
    Code already on main is outside every budget. No general machinery lands ahead of the slice that
    uses it ([2026-12-30](../decisions.md#decided-2026-12-30-real-programs-first),
    [2026-12-02](../decisions.md#decided-2026-12-02-slice0-landing-and-size)).
11. **Only a green version is frozen**
    ([decision](../decisions.md#decided-2026-12-02-agreement-and-freeze-points)).
12. **A proof step merges when its theorems are true.** A derivable premise may wait if it is stated
    exactly on the next step's list ([decision](../decisions.md#decided-2026-12-04-merge-rule)).
13. **New checking tools are stopped by default**
    ([decision](../decisions.md#decided-2026-12-02-slice0-landing-and-size), item 6;
    [Phase T restart rule](../../ROADMAP.md#phase-t-restart-rule)).
14. **At most two slices are in progress**
    ([decision](../decisions.md#decided-2026-11-25-freeze-and-grammar), item 4; how lanes count is an
    [open question](../decisions.md#decided-2026-12-30-real-programs-first)).
15. **At most two heavy runs per machine,** four on the development server
    ([decision](../decisions.md#decided-2026-12-16-heavy-runs)).
16. **Changes land through the merge queue** ([LANDING.md](../LANDING.md)). One writer edits
    `docs/decisions.md` and `ROADMAP.md` at a time
    ([decision](../decisions.md#decided-2026-11-08-one-writer)).
