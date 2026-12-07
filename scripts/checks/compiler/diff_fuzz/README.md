# Slice 0 differential testing corpus

Generate the corpus from the repository root. The output directory must be
absent and its parent must exist.

```sh
nix develop -c env LEAN_NUM_THREADS=4 lake env lean -M 16000 --run \
  scripts/checks/compiler/diff_fuzz/Slice0.lean generate slice0-v1:20261207:0 64 corpus

nix develop -c env LEAN_NUM_THREADS=4 lake env lean -M 16000 --run \
  scripts/checks/compiler/diff_fuzz/Slice0.lean replay slice0-v1:20261207:45 case-45

nix develop -c env LEAN_NUM_THREADS=4 lake env lean -M 16000 --run \
  scripts/checks/compiler/diff_fuzz/Slice0.lean self-test
```

A key has the form `slice0-v1:<campaign>:<index>`. Both numbers use canonical
unsigned 64-bit decimal. A campaign starts at index zero. Its mandatory prefix
includes arithmetic and process boundaries, binding reuse, operand and statement
order, long addition chains, and single-defect source templates. The seeded tail
varies expression shape, literals, prior-local reads, statement count, and layout.
A given key selects the same source bytes independently of the campaign length.
Changes to key-to-source mapping require a new seed version.

Each case has an exact-byte `source.con` and a `record.json` containing the replay
key, source, expected class, and coverage. Source text is UTF-8 when it decodes
successfully. Invalid UTF-8 is stored as a JSON byte array. An overflow prediction
carries the zero-based addition ordinal in evaluation order. Refusal case labels
identify the input template and are separate from the future located rule IDs.
`coverage.json` counts cases with each label, once per case. The counts describe
generated inputs. Backend admission and route coverage require observations
from the downstream runners.

After an actual discrepancy, pass its predicate to `shrink`. It must compare the
same routes and recognize the same failure on each candidate. Successive candidates
decrease a structural weight and preserve the expected class. The result is a
local minimum under the implemented reductions. Pass it to `writeCase` to save
`minimized.con`, `minimizedSource`, and `minimizedExpected` alongside the original
and its replay key. In generation and replay, the minimized record fields are null.

## Integration dependencies

- After the reseal, run the spec interpreter on the emitted bytes. Use its
  observations and located refusals for differential comparisons. The tree
  predictions in this tool support generation and shrinking.
- After 7d, wire the installed CLI's checked and unchecked routes for both
  backends on all three targets. Compare exact return/trap observations,
  including stderr and trap location, and distinguish compiler refusal, backend
  limits, timeout, and infrastructure failure. Include target, route, backend,
  and effective policy in discrepancy records. Run the installed campaign and
  qualify its discrepancy predicates with the wrong-result and trap mutants.
- Manifest generation and manifest-policy differential checks belong to the
  follow-up campaign alongside the installed runner.
