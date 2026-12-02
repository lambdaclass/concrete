- Decisions and roadmap: record the owner's 2026-12-02 decisions in `docs/decisions.md`, with the
  owner's verbatim replies. Slice 0's landing has priority, and slice 1 may proceed in parallel
  within the two-slices-in-progress limit. Slice 0 lands in eight steps (R-0743). Step 0 is a
  landing of its own: `wip/slice0-freeze` (introducing `Concrete/Interfaces/Formation.lean` and
  the 22-file seal), the step-0 commits rebuilt from `wip/fz-ir1`, the ported repair groups, and an
  interim re-pin of `scripts/checks/lib/stage_interfaces.sha256`. It takes main from 106,859 to
  181,370 Lean lines through `2b45e8f39`, and to about 185k with the repair groups. Steps 1–7 add
  about +10–25k at the central estimate (+2k to +35k over the full range), giving about 195–211k.
  A new rule 10 keeps landings small. Spikes get a bounded number of writer rounds and land only as
  self-contained, kernel-checked, `sorry`-free pieces. Kept witnesses must justify a non-vacuity
  claim the validator cannot. Each step reports lines added, removed and net, and an overrun is a
  non-blocking, escalated finding. A per-slice size budget table, in net Lean lines under
  `ConcreteSpec/` and `Concrete/`, gives slice 0 two rows (step 0 measured at +55.2k, steps 1–7 at
  +10–25k). It totals about 0.53–1.03M and is re-planned once slice 0 lands. New checking-tool work
  proceeds only under the soundness condition of the November 20 risk rule. The checker-first proof
  strategy (R-0744) is an open proposal, listed as waiting for the owner, with its costs stated.
