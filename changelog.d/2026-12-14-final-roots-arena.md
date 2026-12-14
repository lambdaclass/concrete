### Final roots: three more checkers and a Lean Kernel Arena qualification gate (R-0762, in progress)

`scripts/proofs/final_roots.lean` now runs eight checkers on slice 0's final roots. kefir
(DmitryKorolev/kefir `9f2ddbe`), nano-lean (sdiehl/nano-lean v0.4.8) and Tenet (keithadler/tenet
0.11.4), the revisions the Lean Kernel Arena runs, are Nix derivations in `nix/checkers.nix` (the
Rust ones with rust-overlay's toolchains, a new flake input; Tenet with `buildDotnetModule`), and
each checks the roots' `leanexport` stream; each must report having checked the stream's every
declaration record or constant (`export_inventory.py count`). nano-lean runs with an empty settings
file and no cache, so it skips nothing, and refuses non-standard axioms. The corrupted-proof
controls reach all three, the producer-theorem control nano-lean and Tenet, and the
nonstandard-axiom control nano-lean, the one of them with an axiom allowlist. lean4lean moves to
`396a638`, its `arena-v4.35.0` commit: the same kernel plus the NDJSON runner.

Every checker is now qualified on the Lean Kernel Arena's tests. `vendor/lean-kernel-arena` holds
the arena's test sources at `96f60f6` (Apache-2.0, cited in `NOTICE`); `nix/arena.nix` checks them
against that commit and rebuilds the arena's CI set at Lean v4.35.0 (the arena's own tests are at
v4.36.0): 268 tests, 140 to accept, 98 to reject and 30 with no prescribed outcome. A checker's
verdict on the roots counts only when, in the same run, it accepts every accept test and rejects
every reject test; otherwise its record row reads NOT COUNTED and the run fails. The arena record,
every checker's verdict, time and peak RSS on every test, is uploaded with the roots' record.

FrankenLean, also named by the owner, is not built: `cargo build --release` of its pinned commit
stops on a path dependency outside its repository, and its licence rules out looking inside it.
