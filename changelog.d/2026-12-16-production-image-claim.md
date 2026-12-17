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
- Record format 9: the final-image node of an image-validated receipt records compiler-checked evidence
  (`EdgeEvidence.compilerChecked`), since compiled code makes the image's checks when it writes the
  receipt. Receipts of format 8 are refused, by their number and by the shape of their driver attestation.
- `concrete verify` has the Lean kernel check the published image. For a publication with
  `lcb.image-receipt`, the kernel checks `Concrete.Native.Verify.lcbImage p = true`: the published
  `lcb.cert` is the certificate the exact bytes of `lcb.exe` determine, and the image's checks accept it for
  the source, project, route and target. `lcbImage_sound` derives the source-to-image correspondence and
  O-IW from it. It takes 41 s and 3.7 GB for `answer` and 56 s for the largest published program of
  `tests/slice0`. The `lcb` verdict line reports it, or says that the image has no such claim.
- `lcbImage` requires the image's code to show the LCB backend, and `lcbImage_sound` concludes it: a
  certified image with LLVM's `write_all` is refused. `Receipt.issue_backend` proves it of every build with
  an issued receipt.
- The development CLI's `concrete verify-image` has the kernel check the same theorem of an LCB image, with
  no receipt, so an image the installed compiler published is checked by the kernel from a checkout. The
  installed CLI's `verify-image` runs the compiled verifier only.
- The kernel refuses a planted system call, altered runtime bytes, another source and a widened certificate
  on real builds, and the values compiled code computed for an accepted build do not make it accept an
  altered image (the image census, `--kernel`).
- On aarch64-linux, and on x86_64-linux for a build at that target, the verify controls require that
  `lcb.cert` and `lcb.image-receipt` are issued and that the kernel checks the image.
- `issue_returnWords`: O-IW holds at the traced image, on either route. The premise catalog lists it as
  the discharge of `RouteReturnWords`.
- `lcb.receipt` stays driver-attested. `concrete verify` also recomputes `lcb.image-receipt` in compiled code
  and compares the bytes.
- Witnesses: `tests/slice0/answer.con` on the checked route and `tests/slice0/trap.con` on the unchecked
  route (`ImageReceipt.answer_accepted`, `trap_accepted`). The census runs the build's record functions
  on both real builds.
- `concrete facts` and the trust report say that every claim about an LLVM image is conditional on its
  named premises and that the image is not independently checked.
