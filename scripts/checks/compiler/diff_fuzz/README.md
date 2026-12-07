# Slice 0 differential testing corpus

Generate the corpus from the repository root. The output directory must be
absent and its parent must exist.

```sh
nix develop -c env LEAN_NUM_THREADS=4 lake env lean -M 16000 --run \
  scripts/checks/compiler/diff_fuzz/Slice0.lean generate slice0-v2:20261207:0 64 corpus

nix develop -c env LEAN_NUM_THREADS=4 lake env lean -M 16000 --run \
  scripts/checks/compiler/diff_fuzz/Slice0.lean replay slice0-v2:20261207:45 case-45

nix develop -c env LEAN_NUM_THREADS=4 lake env lean -M 16000 --run \
  scripts/checks/compiler/diff_fuzz/Slice0.lean self-test
```

A key has the form `slice0-v2:<campaign>:<index>`. Both numbers use canonical
unsigned 64-bit decimal. A campaign starts at index zero. Its mandatory prefix
includes arithmetic and process boundaries, binding reuse, operand and statement
order, LCB boundary chains, and single-defect source templates. The seeded tail
varies expression shape, literals, prior-local reads, statement count, and layout.
It also mutates generated programs with encoding, syntax, and unsupported-operator
cases. Bindings may first be read in any later statement, and a local read can
form a whole expression. Version 2 supersedes the review draft's version 1 keys.
A given key selects the same source bytes independently of the campaign length.
Changes to key-to-source mapping require a new seed version.

Each case has an exact-byte `source.con` and a `record.json` containing the replay
key, source, expected class, and coverage. Source text is UTF-8 when it decodes
successfully. Invalid UTF-8 is stored as a JSON byte array. An overflow prediction
carries the zero-based addition ordinal in evaluation order. Refusal case labels
identify the input defect and are separate from the future located rule IDs.
The 1,024-digit control is a source refusal for an out-of-range literal. The
1,025-digit control records `scanner-exhaustion` with a separate
`sourceRefusal` field for the declarative result. The shrinker preserves this
distinction. The checked LCB boundary chains have 120 through 123 additions,
which lower to 480, 484, 488, and 492 definitions and values. Their source
expectation is exit 42.
`coverage.json` counts cases with each label, once per case. The counts describe
generated inputs. Backend admission and route coverage require observations
from the downstream runners.

After an actual discrepancy, pass its predicate to `shrink`. It must compare the
same routes and recognize the same failure on each candidate. Successive candidates
decrease a structural weight and preserve the expected class. The result is a
local minimum under the implemented reductions. Pass it to `writeCase` to save
`minimized.con`, `minimizedSource`, and `minimizedExpected` alongside the original
and its replay key. In generation and replay, the minimized record fields are null.

The generated corpus gate runs as a separate step in the CI gates shard.
After building `Concrete`, run it locally with:

```sh
LEAN_NUM_THREADS=4 nix develop .#fuzz --command concrete-slice0-fuzz
```

Pass `--controls-only` to exercise the watchdog without compiling or running
the corpus. Lean starts each attempt in a fresh session, tracks its deadline
independently of its output, and sends KILL to the group before retrying.
The pinned Bash launcher applies the lower of each inherited soft or hard
limit and the watchdog ceiling (64 GiB of address space and 40,000 processes).
The Linux and macOS CI gate jobs run the same watchdog controls, including
kernel enforcement of a lower process and address-space ceiling.

The gate runs the generator self-test and submits replayed bytes to the
production registry. It checks returns on registered Memory carriers for
accepted inputs, and checks typed scanner, source and LCB limit observations.
The negative controls swap scanner and source expectations, change the LCB
resource name, and plant an incorrect return value. Mutation controls render
the unmutated producer tree with its original layout, then require successful
returns under the same registry as the refusal cases. The gate uses the
x86-64 Linux profile as a fixed target for these in-process checks.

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
