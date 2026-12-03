- Decisions and roadmap: record the owner's 2026-12-02 decisions in `docs/decisions.md`, with the
  owner's verbatim replies. A separate entry records the contents of slice 0's landing step 0,
  decided under the owner's delegation for slices 0 and 1. Two independent Claude rulers agreed
  on its first version, and Claude (an independent reviewer), agy and Codex agree on the final
  version, which meets the delegation's condition.
  A corrected git-baseline measurement is kept apart from both. Slice 0's landing has priority, and
  slice 1 may proceed in parallel within the two-slices-in-progress limit. Slice 0 lands in eight
  steps (R-0743). Step 0, which the owner decided lands alone first as an interim seal, is a
  one-time catch-up landing. It holds `wip/slice0-freeze` (introducing
  `Concrete/Interfaces/Formation.lean` and the 22-file seal), 69 rebuilt step-0 commits, repair
  groups G1–G7 (plus G8 onward if CI needs them), and last the interim re-pin of
  `scripts/checks/lib/stage_interfaces.sha256` and the `docs/compiler/STAGE_INTERFACES.md` changes, with
  full CI green on the tip. Through `2b45e8f39` it adds +74,511 Lean lines outside `legacy/`
  (+55,197 in the slice-budget unit) and +6,065 non-Lean lines under
  `scripts/` (scripts, goldens and data). Main reaches at most about 185–186k
  Lean lines with the repair groups (+4–5k non-golden lines, all counted as Lean, an upper bound), and about 195–211k after steps 1–7 under a provisional proxy
  for their mixed-unit estimates. Steps 6 and 7 now have their own planning ranges, and every step has rough gross estimates. A new rule 10
  keeps landings small. Each step reports added, removed and net lines, split by unit, and an
  overrun is a non-blocking, escalated finding. A per-slice size budget table, in net Lean lines
  under `ConcreteSpec/` and `Concrete/`, gives slice 0 two rows (step 0 measured at +55.2k plus
  the repair groups, steps 1–7 at +10–25k as a provisional proxy), splits slices 13–15 provisionally, and
  subtotals about 0.53–1.03M before the repair groups and `LP0`. New
  checking-tool work proceeds only under the soundness condition of the November 20 risk rule;
  other proposed checks are not built. The checker-first proof strategy (R-0744) was at this point an open
  proposal (adopted later the same day), with per-compile kernel checking separated from nightly and release external
  re-checking. Its design reviews compare representative structural passes.
