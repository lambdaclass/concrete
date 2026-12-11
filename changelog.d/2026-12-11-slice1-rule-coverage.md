### Slice 1: registry coverage (R-0701)

`rulesForSlice ⟨1⟩` now returns slice 0's rules followed by `Core.slice1Rules`, the rules slice 1
adds: `FreshBinder`, `FreshPattern`, `ReadAllowed`, `ReturnDischarged`, `WildcardPermitted`,
`AbortReady`, `ProgramPermitted`, `StructDeclared`, `LanguagePinAccepted`,
`LanguageRulesVersionValueAccepted`, `ClauseAccepted`, `PolicyItemKnown`,
`PolicyClauseValueAccepted` and `MaxStackBytesAccepted`. Before this change slice 1 made no
coverage claim. The exporter (`scripts/spec/rules.lean`) now fails if any of these rules lacks an
elaborated accepted or refused example. `rulesForSlice` checks by `decide` that each is registered.
`rule_registry.lean` pins the segment to literal names and revisions and checks that slice 0's
examples alone leave exactly that segment missing.
