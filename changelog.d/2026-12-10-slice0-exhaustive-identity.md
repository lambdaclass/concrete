### Exhaustive harness: verdicts bound to the binaries under test, stricter summary

Four ways the slice 0 exhaustive harness (`ConcreteChecks/Exhaustive/Harness.lean`) could report
a pass it had not earned are closed. Logs move to version `slice0-exhaustive v3`, and `summary`
refuses v2 logs.

Every log line now carries the key of an identity the log declares (`# identity KEY ...`). The
identity is the SHA-256 of the `concrete` executable, of the unchecked builder, of their runtime
closure and of the native tool policy file, plus the native target. Before this change, a resumed
`run` reused final verdicts recorded with other binaries whenever the enumeration and the
expectations matched. Now it counts only the lines of its own identity. It reports how many lines
it discarded and runs those cases again. `summary` counts one identity: the one given with
`--identity KEY`, or else the only one with lines. When there are several, it lists them and
refuses.

The identity is computed from what the run executes. Before a run hashes anything, it copies
both builders into a private directory. It also copies the dynamic loader that the native tool
policy pins and every library that loader maps for the builders. The copies and the directory are
made read-only, the copies are hashed, and every case runs the builders through the copied loader
from that directory. Before, the harness hashed the builders at their paths and then ran those
paths, so a builder replaced during a run earned verdicts under the digest of the one it replaced.
The builders also ran on whatever C library the host's loader found, which the identity did not
name. The run refuses `LD_PRELOAD` and `LD_AUDIT`. A new `bundle` subcommand writes a stage to a directory with a
manifest that holds the identity and the SHA-256 of every file. `run --builders DIR` stages such a
directory and refuses it unless the stage reproduces the manifest exactly.

`summary` used to accept a `0/0` shard header, visit no shard and return success on an empty
tally, and it counted a missing shard as not run. It now refuses a header with no shards (shard
headers must be `I/N` with `I < N`, written without leading zeros), a missing shard, two logs of
one shard and a case count other than the enumeration's own. It also checks every counted line's
recorded expectation against the specification's current answer (`expect`, the oracle `run` uses)
and refuses a line recorded against another answer. At bound 4 this evaluates the specification on
all 572,790 cases, which took about 5 minutes locally (`count --atoms 4`, 306 s, measured on the
573,980 cases before repeated texts were dropped).

The `slice0-exhaustive` workflow now builds both builders once per run in a `builders` job. That
job runs the controls and uploads the bundle. Every shard downloads it, builds only the harness
library, and runs with `--builders`.

`selftest` adds controls through `stage`, `runShard`, `readLogs` and `summarize`. A resumed run
with an unchanged binary runs nothing, and one with a changed `concrete` binary runs every case
again. A `concrete` replaced at its path after a run's first case changes nothing the run executes:
all four cases pass under the original identity. A bundle stages to the identity of the builders
it was written from. A bundle with one byte appended to a builder is refused against its manifest,
and so is a bundle whose loader is not the policy's, even when its manifest names that loader.
The summary fixture has two identities: the builders under test pass shard 0, and an executable
that is not a compiler fails shard 0 (the same cases with a conflicting verdict) and shard 1
(other coverage). The summary controls refuse mixed identities, count each identity's lines only,
refuse a line whose recorded expectation was changed, a missing shard, a duplicate shard, a wrong
case count and a `0/0` header. Two log controls refuse a line under an undeclared identity and a
header whose shard index has a leading zero. A last control checks that `sha256sum` agrees with
`NativePolicy.hexDigest` on the policy file.
