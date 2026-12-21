# CI: the Tests `gates` shard has 90 minutes

The x86-64 `gates` shard of Tests (`.github/workflows/lean_action_ci.yml`) ran 34 to 60 minutes on
`ubuntu-latest` and reached its 60-minute limit twice, once on main at `a42ae717f` (run
50605023577). Its limit is now 90 minutes, the `verify` shard's. Rebalancing the shards so that each
ends well inside its limit is tracked as ISS-0212.
