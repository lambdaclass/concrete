### `concrete verify` and build receipts (R-0743 step 7d.4)

`concrete build` writes, for each backend, a receipt (`<backend>.receipt`) and its pre-link
certificate (`<backend>.certificate`) in the same publication transaction as the executable.
`concrete verify OUTPUT-DIRECTORY SOURCE.con` checks a publication offline in two layers, and
accepts only when both pass:

* the Lean kernel checks `Concrete.Native.Verify.lcb p = true` (or `llvm`) for the files read,
  given as literals, in an environment imported from a private copy of the compiler's library whose
  manifest digest is the receipt's specification identity;
* compiled code reruns the build's plan without starting a process and compares every derived
  file with the published one, among them `lcb_rt.s` and the Linux `lcb_body.s`, which the kernel
  accepts by the receipt's digests (`P_lean_compiler`; the kernel-reducible LCB lowering is a
  tracked follow-up).

The record format (`Records.format`) is `6`: this branch's SSA-pass node and main's manifest-value
encoding were each numbered `5` from format `4`, and a record of format `5` is refused by its
number. The library identity covers every file the importer reads, including `.ir.sig` and `.ir`.
The process-start audit follows `finalizeImport`'s extension loading only from a call whose
`loadExts` is not the literal `false`, so imported `[init]` declarations stay unreachable from the
verifier.
