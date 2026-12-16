### Final roots: the challenge gate and the export reader tightened (R-0762)

- The gate that hands the comparator its reference (`challenge` in `scripts/proofs/final_roots.lean`)
  takes no stream path. The challenge's stream is the path the gate's export returns, so a call
  naming a path beside the export no longer typechecks (ISS-0187). Control D also checks that the
  honest closure's challenge names that path.
- `scripts/proofs/export_inventory.py` holds each record of an export to exactly its kind's shape:
  its keys, the keys of the objects in it, its lists, and every reference a natural number. A
  reference written `true` or `1.0`, a record of two kinds or of none, and an object with a key too
  many or too few are refused by name, each with a negative control in `scripts/proofs/external.sh`
  (ISS-0190). On a 454 MB export of the roots its `count` and `decls` outputs are unchanged, and the
  check adds 14% to 19% to their time.
- `scripts/proofs/README.md` records what each checker did on the final roots in two CI runs on main
  (49777469707 at `d4b7adde9`, 49806536936 at `d9bbc55db`), one table per architecture with version,
  verdict, time, peak RSS and arena tally, in place of the earlier local x86_64 run. Seven checkers
  accept on both architectures: `leanchecker`, lean4lean, con-leche, nanoda, the comparator, nano-lean
  and Tenet. None gives a wrong verdict on the arena. kefir gives no verdict on the roots (an
  allocation error under the 12 GiB limit) and FrankenLean is not run, so neither has accepted them.
  Whether closure needs all four added checkers to accept stays an open owner question.
