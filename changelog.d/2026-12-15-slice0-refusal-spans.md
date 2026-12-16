### Slice 0: where a refusal points

`Driver.Refusals.refusal_sound` (R-0759) now states the location as well as the rule: a refused
slice-0 source breaks the reported rule at exactly the reported primary span (`ForbidsAt`). This
covers the lexical rule, `Parsed@1`, the surface rules and the Core rules; before, only
`AdmittedProduction@3` and `DecimalLiteral@1` had a located theorem. `forbidsAt_unique` adds that the
verdict admits one span. `refusal_complete` still states the rule only.

`Driver.ManifestRefusals.decodeManifest_refused` does the same for the manifest: every refusal of
`decodeManifest` cites a rule and a span at which the bytes break that rule. For text that is not
TOML, or is nested too deeply, the span is where the specification's own recognizer stops, except that a
malformed bare value is cited whole, which `Manifest.WholeBareValue` states over the text alone. It
fixes both ends: two whole bare values of one text that overlap are the same.

The evidence record format (`Records.format`) is now `8`. The recognizer reports a malformed bare value as its
own error, and format `7`'s encoding of a depth error is the encoding of that new error, so a record
of format `7` is refused by its number.

No diagnostic changes. Where no decision fixes the location, the theorems state what is reported and
the module headers record the question:

* `LocalsUsed@1` (F1) and `Lexed@2` (F3) await an owner ruling. The verdict takes the ruling as a
  parameter, and `ForbidsAt.ruled` says what it must admit for today's spans to be the decided ones.
* `EntryName@1`, `FreshLocal@1`, `ExpectedTypeLiteral@1` and `LiteralTyped@1`.
* In the manifest: `SizeAccepted@1`, `EncodingAccepted@1`, the cited token of most syntax and depth
  refusals, and whether an unknown dotted path is cited whole or at its first segment.

`Driver.defaultBudgetIsDecided` moves from the gaps file into the `Concrete` library: the
default SSA work limit is the specification's `Manifest.ssaWorkTicksDefault` (64,000,000).

The trust report lists the new theorems. `RefusalSpec.lean` checks each rule's span on both routes
through the production run, and that a budget stop is the budget case of `accepted_or_stopped`.
