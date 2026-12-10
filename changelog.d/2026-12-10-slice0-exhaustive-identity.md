### Exhaustive harness: verdicts bound to the binaries under test, stricter summary

Two ways the slice 0 exhaustive harness (`ConcreteChecks/Exhaustive/Harness.lean`) could report
a pass it had not earned are closed. Logs move to version `slice0-exhaustive v3`, and `summary`
refuses v2 logs.

Every log line now carries the key of an identity the log declares (`# identity KEY ...`). The
identity is the SHA-256 of the `concrete` executable, of the unchecked builder and of the native
tool policy file, plus the native target. Before this change, a resumed `run` reused final
verdicts recorded with other binaries whenever the enumeration and the expectations matched. Now
it counts only the lines of its own identity. It reports how many lines it discarded and runs
those cases again. `summary` counts one identity: the one given with `--identity KEY`, or else
the only one with lines. When there are several, it lists them and refuses.

`summary` used to accept a `0/0` shard header, visit no shard and return success on an empty
tally, and it counted a missing shard as not run. It now refuses a header with no shards (shard
headers must be `I/N` with `I < N`, written without leading zeros), a missing shard, two logs of
one shard and a case count other than the enumeration's own.

`selftest` adds controls through `runShard`, `readLogs` and `summarize`. A resumed run with an
unchanged binary runs nothing. A resumed run with a changed `concrete` binary runs every case
again. The summary controls refuse mixed identities, a missing shard, a duplicate shard, a wrong
case count and a `0/0` header. Two log controls refuse a line under an undeclared identity and a
header whose shard index has a leading zero. A last control checks that `sha256sum` agrees with
`NativePolicy.hexDigest` on the policy file.
