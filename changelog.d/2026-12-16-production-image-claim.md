### Image-validated receipts from `concrete build`

R-0754, slice 0. For an aarch64-linux LCB image, `concrete build` now publishes
`lcb.image-receipt`, a receipt whose binding is image-validated by the digest of the image's detached
certificate `lcb.cert`, or `lcb.image-receipt-refused` with the reason there is none.

- The producer is `Concrete.NativeImage.Receipt.issue`. It runs the registered run of the selection on
  its route, the native plan's check of the trace, the certificate's verifier on the exact text of
  `lcb.cert`, the comparison of its certificate with the one the image's bytes determine, the O-IW
  checks and the replay check. It replaces `Receipt.checkReceipt`, which took
  the certificate as an argument and traced only the checked route.
- `issue_image`: for every selection, trace and certificate file for which `issue` gives a file, the
  source program corresponds with the traced image (`Chain.SourceImage`), without the LCB-path
  premises of `Native.lcb_tracedImage` (assembler, linker, LCB lowering, runtime, trap rendering, image
  decoding). `issue_bytes_image` states it from the bytes the build reads. The premises the claim keeps
  are listed in the receipt (`openPremises_eq`); the loader and the image's stack budget are among them.
- `issue_agrees`: an issued receipt and its certificate file name one project, source and route. A
  selection (`Driver.Selection`) holds its loaded build, whose resolution is proved to be the one its
  manifest bytes resolve to. `Native.lcb_exe_image` states the result for the published `lcb.exe`.
- The certificate's `route` line is the compilation route (`trap` images: `unchecked`), in version 2 of
  the certificate text; `concrete verify-image` expects `checked`. Version 1 files are refused.
- Record format 8: the final-image node of an image-validated receipt records compiler-checked evidence
  (`EdgeEvidence.compilerChecked`), since compiled code makes the image's checks. `concrete facts`, the
  trust report and the verifier's documentation name `P_lean_compiler` for that claim. Receipts of
  format 7 are refused.
- On aarch64-linux the verify controls require that `lcb.cert` and `lcb.image-receipt` are issued.
- `issue_returnWords`: O-IW holds at the traced image, on either route. The premise catalog lists it as
  the discharge of `RouteReturnWords`.
- `lcb.receipt` stays driver-attested. `concrete verify` recomputes `lcb.image-receipt` in compiled code and
  compares the bytes.
- Witnesses: `tests/slice0/answer.con` on the checked route and `tests/slice0/trap.con` on the unchecked
  route (`ImageReceipt.answer_accepted`, `trap_accepted`). The census runs the build's record functions
  on both real builds.
- `concrete facts` and the trust report say that every claim about an LLVM image is conditional on its
  named premises and that the image is not independently checked.
