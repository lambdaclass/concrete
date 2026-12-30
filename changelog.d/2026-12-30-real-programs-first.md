### Real programs first: two lanes, one proved backend, blocking size budgets

Documentation only. No compiler, proof, script or workflow changed, and no existing Lean is to be cut.

- The [owner decision of 2026-12-30](docs/decisions.md#decided-2026-12-30-real-programs-first):
  features may land unproved under a label, only the LCB backend is proved, size budgets block for new
  code, and [milestones](ROADMAP.md#milestones) set the order. It lists what it amends and eight open
  questions.
- [Three language proposals](docs/decisions.md#proposed-2026-12-30-language) await the owner's sign-off: a
  flat error form, field-disjoint borrows, and explicit capability widening. None is decided. Contracts
  are unchanged (OD117).
- New roadmap tasks [R-0764](ROADMAP.md#r-0764) to [R-0768](ROADMAP.md#r-0768): the unproved label, an
  image checker that covers every run, C export, the flat error form and the EVM flagship.
- The rules in force are on [one page](docs/project/CURRENT_RULES.md). The first batch of spent records
  moved to the [rulings archive](docs/archive/rulings-2026-12-30/README.md).
