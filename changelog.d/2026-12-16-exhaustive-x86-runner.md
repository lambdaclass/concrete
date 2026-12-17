### Slice 0 exhaustive run on the x86-64 server

The first nightly x86-64 run (49920751928) stopped in its setup: a step sets the kernel's core
pattern with `sudo`, which the server's runner refuses, although the setting was already right. The
step now changes the setting only when it differs. The aarch64 run at 19 tokens passed
(49806893732, all 8 shards, 9 h 38 min), and the workflow states its measured times.
