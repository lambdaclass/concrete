- Decisions and roadmap: record the owner's 2026-12-02 decisions in `docs/decisions.md`, with the
  owner's verbatim replies. Slice 0's landing has priority, and slice 1 may proceed in parallel
  within the two-slices-in-progress limit. Its IR1 renaming proof moves from `wip/fz-ir1` to main
  in eight steps (R-0743). Step 0 is an interim seal of the stage contract files, landed alone.
  Step figures are net Lean and script lines on main: steps 1–7 sum to about +2k to +35k, with
  +10–25k central. A new rule 10 keeps landings small. Spikes get a bounded number of writer rounds
  and land only as self-contained, kernel-checked, `sorry`-free pieces. A step well over its
  estimate is a non-blocking finding that is escalated. A per-slice size budget table, in net Lean
  lines under `ConcreteSpec/` and `Concrete/`, totals about 0.5–1M and is re-planned once slice 0
  lands. New checking-tool work proceeds only under the soundness condition of the November 20 risk
  rule, which narrows the Phase T restart exception. The checker-first proof strategy (R-0744) is an
  open proposal, listed as waiting for the owner, with its costs stated.
