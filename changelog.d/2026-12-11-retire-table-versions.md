### Project policy: per-table schema revisions retired

`TableVersionsAccepted@1` and its definitions (`VersionedTable`, `Tables`, `TableKind`,
`VersionRefusal`, `Tables.checkVersions`) are removed from `ConcreteSpec/Spec/ProjectPolicy.lean`
and the rule moves to `retiredRuleIds`. They gave `[policy]` and `[assumptions]` schema revisions
of their own. Item 2 of the converged pin design (docs/decisions.md#converged-2026-12-06-pin-design)
says that the language-rules pin selects the whole manifest schema, with no per-table versions.
The only consumer was the slice 1 driver check (`scripts/checks/compiler/slice1_driver.lean`),
whose three per-table revision controls are removed with it. `scripts/checks/compiler/rule_registry.lean`
checks that the identity is retired and no longer validates.
