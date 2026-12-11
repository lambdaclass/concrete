### No libc in checked slice-0 Linux images; aarch64-linux first

Recorded the owner's [2026-12-10 decision](docs/decisions.md#decided-2026-12-10-libc-target), which
adopts the matching Codex and agy recommendation. Checked slice-0 Linux images link no libc: a
Concrete-owned entry object makes the `write` and `exit_group` system calls directly
(`_start` and `_exit` call `exit_group`, a separate `write` stub calls `write`), and static musl
stays pinned for development comparisons and later hosted slices. aarch64-linux is the first
checked target, using the six unmodified DeepMind Arm64 ISA files, and slice 0 closes on it;
x86_64-linux and then aarch64-macos land alongside slice 1 under R-0505, before LP0. The roadmap
rows R-0754, R-0505, R-0584, R-0621 and R-0746 and the slice-0 closure text follow.
