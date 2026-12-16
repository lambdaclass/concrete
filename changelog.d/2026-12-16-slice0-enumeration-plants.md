### Planted bugs of the slice-0 enumeration (R-0756)

`lean --run scripts/checks/compiler/wrong_compiler.lean --enumeration` plants three bugs, one at a
time, in a scratch worktree, and runs one named program of the enumeration through the exhaustive
harness's own `run` before and after the patch: the catalogue's V6 in the LLVM emitter
(`return 0 + 0 + 1 + 255`, unchecked route), its N7 in the LCB runtime (`return 255`) and a new bug in
the specification's evaluator (`return 127 + 1`). A bug is caught only when the case passes before the
patch, is a mismatch after it, and differs in the planted part alone: that backend's image, or the
specification's answer. V6 is the bug the catalogue records as stopped by no check. The smallest bound
whose enumeration holds its witness is 17 tokens.

The evaluator bug also breaks the source-to-Core simulation, so `lake build` refuses it too.

Running V6 exposed a defect of the harness's `prepare`: in a `.lake` copied from another checkout, the
generated project's Lake manifest still named that checkout, and the unchecked builder was built from
its sources, so the patched compiler was not the one tested. `prepare` now removes the manifest first.
