### Manifest: slice 1's `[policy]` table in the 0.1 schema (spec only)

`ConcreteSpec/Spec/Manifest.lean` adds the `[policy]` table slice 1 brings to the language-rules
0.1 schema (docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite). The keys are
kebab-case with one spelling each: the boolean clauses `no-alloc`, `no-blocking`,
`no-foreign-calls`, `terminates` and `stack-bound`, and the integer `max-stack-bytes` (1 through
9223372036854775807). `PolicyKey.spelling_ofSpelling?` proves that decoding a spelling returns the
key it spells.

The policy keys are admitted in stages, as the stack-budget amendment orders: a stage is the list
of admitted keys. `SchemaItemKnown@4` takes the stage with the item and knows the `policy` table
and each admitted key; at the stage that admits none it knows exactly revision 3's items, and
revision 3 is retired. Two new value rules judge the keys: `PolicyClauseValueAccepted@1` and
`MaxStackBytesAccepted@1`. One traversal, `schemaV0_1At`, decodes every stage, into
`Settings.maxStackBytes` and `Settings.clauses`. `schemaV0_1`, which the compiler selects, is
slice 0's closure stage (from main): it admits `max-stack-bytes` alone and refuses every clause key
citing `SchemaItemKnown@4`; `schemaV0_1Slice1` admits every key. `decodeWith` composes a schema with the
size check, the syntax and the pin gate, as the compiler's `decodeManifest` does. `Manifest.lean`
states that the 0.1 schema is unfrozen until A2c and immutable after it (Q3). Each required clause
accepts no named assumption. `[assumptions]` stays reserved.

The compiler's manifest refusal renders the two new value refusals as `MANIFEST-VALUE`, ready for
the stage that admits the keys. TOML booleans now carry their value (`Manifest.Value.boolean`), so
`Concrete/Refusal.lean` and the slice 1 driver match the new argument. The evidence codecs
write the boolean's value and the clause-value refusal (`SchemaError.clauseValue`), which changes
the encoding of existing values and refusals, so the record format (`Evidence.Records.format`) is
now `5`: replay refuses a record of format `4` by its number, and format `5`'s decoder refuses
format `4`'s encodings of a boolean value and of a `max-stack-bytes` value refusal
(`ConcreteChecks/Evidence/Records.lean`). The registry's slice 1
rules are now one segment of `registeredRules`, `Core.slice1Rules`, which also takes
`ClauseAccepted@1`. `rule_registry.lean` pins them to literal names and revisions.
`Core.specVersion` is 0.2.
