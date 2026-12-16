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
