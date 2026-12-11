### Slice 1: conformance rule coverage (R-0701)

`rulesForSlice ⟨1⟩` now returns slice 0's rules followed by `slice1Rules`, the rules slice 1 adds:
`FreshBinder`, `FreshPattern`, `ReadAllowed`, `ReturnDischarged`, `WildcardPermitted`,
`AbortReady`, `ProgramPermitted`, `StructDeclared`, `LanguagePinAccepted` and
`LanguageRulesVersionValueAccepted`. Before this change slice 1 made no coverage claim. The
exporter (`scripts/spec/rules.lean`) now fails if any of these rules lacks an elaborated accepted
or refused example. `rulesForSlice` checks by `decide` that each of them is registered, and
`rule_registry.lean` checks that slice 0's examples alone leave exactly `slice1Rules` missing.
