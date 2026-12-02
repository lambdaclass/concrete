- Roadmap: records the owner's 2026-12-02 decisions. Slice 0 lands before anything else: its IR1
  renaming proof moves from `wip/fz-ir1` to main in eight steps with Lean and script line
  estimates (R-0743). A new rule 10 keeps landings small: spikes get a bounded number of writer
  rounds, and each landing step reports its size against its estimate. A per-slice size budget table
  totals about 0.5–1M lines, re-planned once slice 0 lands. New checking-tool work stops unless a
  missing check could let a wrong spec or proof through. The checker-first proof strategy (R-0744) is
  an open proposal awaiting two design reviews and the owner's decision.
