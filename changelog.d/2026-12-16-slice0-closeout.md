### Slice 0 closeout: records and the export reader

- `scripts/proofs/export_inventory.py` holds two more objects inside a record to their shape: the
  metadata (`exporter`, `lean` and `format`, each with exactly the keys the pinned exporters write) and a
  definition's reducibility hints (`opaque`, `abbrev` or `{"regular": height}`). Before, an extra key in
  either was accepted with unchanged output. Three negative controls in `scripts/proofs/external.sh`, each
  accepted by the earlier reader. Two refusals the shape check had made unreachable are removed;
  a kind the renderer does not know still ends the run with an error.
- `scripts/proofs/README.md` says that a reference to an undefined level or expression fails only when a
  declaration's rendering reaches it.
- R-0746: the aarch64-linux processor run of round 4's ISA conformance harness is recorded, from four CI
  runs on main (6000 vectors and 4 images each, 0 mismatches) in `docs/slice0/isa-conformance.md`. That
  document's open list now has the owner's 2026-12-14 answer on the x86 host.
- The owner's answer of 2026-12-16 on load is recorded: up to
  [four heavy runs at once on the development server](docs/decisions.md#decided-2026-12-16-heavy-runs);
  R-0543 follows. The other three answers of that day were recorded already.
- R-0743 says what closure condition (f), file:line:column diagnostics, has on main and what it lacks
  (ISS-0191).
