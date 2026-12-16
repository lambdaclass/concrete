### Planted bugs of the slice-0 enumeration (R-0756)

`lean --run scripts/checks/compiler/wrong_compiler.lean --enumeration` plants three bugs, one at a
time, in a scratch worktree, and runs one named program of the enumeration through the exhaustive
harness's own `run` before and after the patch: the catalogue's V6 in the LLVM emitter
(`return 0 + 0 + 1 + 255`, unchecked route), its N7 in the LCB runtime (`return 255`) and a new bug in
the specification's evaluator (`return 127 + 1`). A bug is caught only when the harness exits 0 with
the stated passing line before the patch, and exits 1 after it with a mismatch that differs from that
line in exactly the stated wrong result: for V6 the LLVM image prints the trap line of site 1 instead of
site 2, for N7 the LCB image aborts with `invalid result word`, and for the evaluator the specification
answers an overflow. A missing image or any other change is not a catch. V6 is the bug the catalogue
records as stopped by no check; this enumeration now catches it, as a test and not a proof. The smallest bound
whose enumeration holds its witness is 17 tokens.

The controls of this run state each plant's two runs on their own, by how each image's process ends and
the diagnostic it prints (hashed by `sha256sum`), so a wrong expected result in the plant fails a control.
The run also asks the harness's new `trace` subcommand, which is the log reader's own validation, whether
each recorded observation is well formed. One it refuses, such as an exit recorded under a wait status that
does not give it, makes the plant `INCOMPLETE`, and `--check` runs a control for that on each plant.

The evaluator bug also breaks the source-to-Core simulation, so `lake build` refuses it too.

Running V6 exposed a defect of the harness's `prepare`: in a `.lake` copied from another checkout, the
generated project's Lake manifest still named that checkout, and the unchecked builder was built from
its sources, so the patched compiler was not the one tested. `prepare` now removes the manifest first,
and `selftest` checks that it does.
