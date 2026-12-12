#!/usr/bin/env bash
# limited_exec.sh MEM_MB CMD [ARGS...]: run CMD with its address space capped at MEM_MB MiB (Linux;
# Darwin does not enforce RLIMIT_AS) and a core size of 0. For the gates' tools (the `capped`
# prefix), inside bounded_run, which bounds their time and kills their process group; the process
# count is bounded by the gate's lib/limits.sh. Executables under test do not run through it: a
# failed `ulimit` or exec here is indistinguishable from the program's own exit, so they run under
# bounded_run -m, whose watchdog applies the same limits and records a launch failure as
# `launch-failed` (bounded.sh). MEM_MB 0 sets no address-space cap.
set -eu
mem_kb=$(($1 * 1024)); shift
if [ "$(uname -s)" = Linux ] && [ "$mem_kb" -gt 0 ]; then ulimit -v "$mem_kb"; fi
ulimit -c 0
exec "$@"
