- Decisions and roadmap: record the owner's 2026-12-02 decisions in `docs/decisions.md`. Slice 0's
  landing has priority, with slice 1 in parallel within the two-slices-in-progress limit. Its IR1
  renaming proof moves from `wip/fz-ir1` to main in eight steps (R-0743). Step 0 is an interim seal
  of the contract file, landed alone. Step estimates count Lean and script lines and sum to about
  +2k to +35k net, with +10–25k central. A new rule 10 keeps landings small: spikes get a bounded
  number of writer rounds, and each step reports its size against its estimate. A per-slice size
  budget table, in proof, compiler and spec lines excluding std and tests, totals about 0.5–1M and
  is re-planned once slice 0 lands. New checking-tool work stops unless a missing check could let a
  wrong spec or proof through. The checker-first proof strategy (R-0744) is an open proposal that
  awaits two design reviews and the owner's decision.
