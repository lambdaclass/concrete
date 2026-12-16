### Isolating controls for the image-validated receipt

R-0754, slice 0; ISS-0185 and ISS-0186 in part.

- `ImageReceipt.wrongTable_refused`: a build refused only by the table check, on the unchecked route.
- `ImageReceipt.unconfinedImages_refused`, `unfreshImage_refused`: images that the replay and table
  checks accept and only the simulation check refuses, at a branch into the body, a store through
  a register other than the stack pointer, a `ret` of unknown target, and a load of a modifiable byte
  through another register.
- `ImageReceipt.unreturnedImage_refused`: an image whose body never returns, refused by the table and
  simulation checks.
- `ReturnCheck.returnsCheck_reaches`: the reach (a run-ready launch whose execution returns from the
  body to `main`) follows from the returns check and the replay check's provisioned launch. The
  separate reach check, which no image could isolate, is removed.
- `CertificateFileControls.flipped_digest_refused`: a certificate refused only for its image digest.
- The census links two of these images into real builds and runs `verify-image` on real builds' files.
- `Receipt.issue_stackStatus`: an issued receipt lists the image's stack budget as an open premise.
  `concrete facts` states which images the 8 MiB default is checked for.
