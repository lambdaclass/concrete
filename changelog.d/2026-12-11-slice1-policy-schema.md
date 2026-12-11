### Manifest: slice 1's `[policy]` table in the 0.1 schema (spec only)

`ConcreteSpec/Spec/ManifestPolicy.lean` specifies the `[policy]` table slice 1 adds to the
language-rules 0.1 schema (docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite). The
keys are kebab-case with one spelling each: the boolean clauses `no-alloc`, `no-blocking`,
`no-foreign-calls`, `terminates` and `stack-bound`, and the integer `max-stack-bytes` (1 through
9223372036854775807). `PolicyKey.spelling_ofSpelling?` proves that decoding a spelling returns the
key it spells. Three new rules judge the table: `PolicyItemKnown@1`, `PolicyClauseValueAccepted@1`
and `MaxStackBytesAccepted@1`. `schemaV0_1Policy` decodes it alongside `schemaV0_1`'s items, and
`decodeV0_1Policy` composes it with the size check, the syntax, and the pin gate. Each required
clause accepts no named assumption. `[assumptions]` stays reserved.

The compiler still decodes with `schemaV0_1`, which refuses `[policy]`. Selecting the new schema
waits until the clauses are enforced. TOML booleans now carry their value
(`Manifest.Value.boolean`), so `Concrete/Refusal.lean` and the slice 1 driver match the new
argument; diagnostics are unchanged. The registry's slice 1 rules are now one segment of
`registeredRules`, `Core.slice1Rules`, which also takes `ClauseAccepted@1`.
`rule_registry.lean` pins them to literal names and revisions. `Core.specVersion` is 0.2.
