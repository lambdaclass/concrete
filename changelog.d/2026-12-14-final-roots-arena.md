### Final roots: three more checkers and a Lean Kernel Arena qualification gate (R-0762, in progress)

`scripts/proofs/final_roots.lean` now runs eight checkers on slice 0's final roots. kefir
(DmitryKorolev/kefir `9f2ddbe`), nano-lean (sdiehl/nano-lean v0.4.8) and Tenet (keithadler/tenet
0.11.4), the revisions the Lean Kernel Arena runs, are Nix derivations in `nix/checkers.nix` (the
Rust ones with rust-overlay's toolchains, a new flake input; Tenet with `buildDotnetModule`), and
each checks the roots' `leanexport` stream; each must report having checked the stream's every
declaration record or constant (`export_inventory.py count`). nano-lean runs with an empty settings
file and no cache, so it skips nothing, and refuses non-standard axioms. The corrupted-proof
control targets all three, the producer-theorem control nano-lean and Tenet, and the
nonstandard-axiom control nano-lean, the one of them with an axiom allowlist; a control runs only
on a checker that accepts the honest roots, which kefir does not in the run below. Tenet runs with
.NET's workstation collector: the server collector it ships with reserves hundreds of gigabytes of
address space and dies by SIGSEGV under the 12 GiB address-space limit. lean4lean moves to
`396a638`, its `arena-v4.35.0` commit: the same kernel plus the NDJSON runner.

Every checker is now qualified on the Lean Kernel Arena's tests. `vendor/lean-kernel-arena` holds
the arena's test sources at `96f60f6` (Apache-2.0, cited in `NOTICE`); `nix/arena.nix` checks them
against that commit and rebuilds the arena's CI set at Lean v4.35.0 (the arena's own tests are at
v4.36.0): 268 tests, 140 to accept, 98 to reject and 30 with no prescribed outcome. A checker is
disqualified only by a wrong verdict, a rejection of a test prescribed accept or an exit 0 on one
prescribed reject; a decline, a refusal by axiom policy after the kernel accepts (the comparator's,
on tests that declare axioms), a time-out, an exhausted bound (lean4lean's fuel) or an error,
resource exhaustion included, is incomplete and disqualifies nothing. A checker without a wrong
verdict is qualified when it gave both a correct acceptance and a correct rejection, unexercised
otherwise. Only a qualified checker's acceptance of the roots counts (COUNTED, otherwise NOT
COUNTED); a decline or time-out on the roots is NO VERDICT and fails nothing by itself; the run
requires a counted acceptance from each of the original five checkers that the arena does not
disqualify, and, whatever the arena says of a checker, a counted refusal of each of the
corrupted-proof, producer-theorem, weakened-statement and nonstandard-axiom controls; the
weakened statement only the comparator targets, so no run passes without it. Arena runs get 16 GiB of address space, the roots' runs 12 GiB. The arena record,
every checker's verdict, Q's judgement, time and peak RSS on every test, is uploaded with the roots'
record.

nanoda moves from `998e0a8` to `7aa17cf`, the revision the arena runs, with the nested-inductive
name-capture fix (`a815a6a`) and the height and decline change of `904e7bc`; its thread stack is now
a configuration setting, so it is built unpatched (Nix and `lake_tool.sh`) and every run sets 256
MiB (`stack_size_bytes`, here and in `external.sh`).

FrankenLean, also named by the owner, now builds: its workspace's path dependencies outside its
repository, named one at a time by the Nix build log, are its owner's `asupersync` and
`fastmcp_rust` repositories, pinned and placed where the log names them (the flake package
`franken-lean`). It is not run: its CLI reads only `.olean` files, of Lean v4.36.0, so it refuses
the roots' v4.35.0 `.olean` at the header and cannot read the arena's tests. Nothing of it was read.

In a local x86_64 run at `2e7d4b4`'s tree (recorded under `40d24b1`, before the axiom-policy and
control-enforcement rules above) no checker gives a wrong verdict on the arena. Seven are qualified (all but
the comparator, which this host's AppArmor keeps from starting its sandbox, so it is unexercised
here and the run fails on it alone), and six acceptances of the roots count: `leanchecker`,
lean4lean, con-leche, nanoda, nano-lean and Tenet. kefir gives no verdict on the roots (an
allocation failure after 6874 of 25683 records under the 12 GiB limit). The controls reached the six
checkers that accepted the roots and were refused by each; none ran on kefir or the comparator, so
the weakened-statement control did not run. con-leche has 11 incomplete arena tests, ten declines
and a time-out. The final-roots job's limit
stays at 330 minutes.
