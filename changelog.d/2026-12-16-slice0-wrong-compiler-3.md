### Wrong-compiler catalogue, round 13 (R-0757)

All 41 planted miscompilations now have a verdict at one commit, and none survives: 22 are stopped by the theorem
build, 1 by the seal (the theorem build fails too), 16 by tests (3 of them by the seal as well) and no theorem, and 2
(V4, E2) change nothing a slice-0 build produces.

- Seven had no verdict in round 12. V2 (a wrong trap word in the LLVM output) is stopped by five registered rows and
  the dual-route harness. No theorem stops V2, V1 or V6: checking LLVM images is slice 1 work. The other six (F5,
  L2, S1, S2, R2, R3) make the compiler refuse valid programs and are stopped by fixtures, all but R2 by rows too.
  That measurement predates R-0759's theorems, with which the theorem build stops those six.
- ISS-0195 is fixed: when the compiler refuses a program that a control of `tests.sh` needs, the control fails and
  names the program and the refusal. Before, some controls ended as a tool failure and the gate gave no verdict.
- The runner observes every witness row even when the compiler refuses an earlier one, and `--resume` reads
  back every row it writes.
- V4 and E2 are recorded as their own outcome with the argument. V4 must be measured again in slice 3.

The command that runs the whole catalogue, and how long it takes, is in
[the catalogue](docs/slice0/WRONG_COMPILER.md#running-the-whole-catalogue).

The stack-bound analysis accepts an LLVM body that uses `rbp` as an ordinary register, which the
twelve-site program is the first to make clang do. It may be read only while it holds data; reading
it while it holds a frame address, addressing through it, or returning without the caller's value
restored is still refused (seven new controls, and one known bound).
