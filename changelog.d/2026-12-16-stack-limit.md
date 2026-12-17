### `[policy] max-stack-bytes` is checked on the linked image

R-0743, slice 0. `concrete build` compares the project's stack limit with the stack demand of each
linked image, computed by the final-image checker from the exact bytes it would publish
(`Driver.imageStackDemand`), after linking and before publication.

- On aarch64-linux, on both backends, a demand at most the limit is accepted. A larger one, and an
  image the checker does not accept, is refused (`POLICY`, exit 1) and nothing is published
  (`Native.admitStack_error_iff`, `Native.published_images_within`). Targets without a final-image
  checker (x86_64-linux, aarch64-macos) refuse a manifest that sets the limit before any native job.
- Without the key, every established demand is within the 8 MiB default
  (`Driver.imageStackDemand_le_default`); an image without one is built and reported `notEstablished`.
- The limit is the profile's image stack budget in every certificate and in the aarch64-linux image
  claim, so `concrete verify`'s kernel check of the image also requires the demand to be within it.
- The refusal cites the key in `Concrete.toml` as `path:line:col` (closes ISS-0191).
- New published file `<backend>.stack-fact`: the bound, its status and premises, its scope, the budget
  and the verdict. `concrete facts` takes no source, so it prints the status, premises and scope per
  backend and target and no build's bound or verdict (the owner has not yet answered whether it
  should). `concrete verify` recomputes the file. The LLVM image gets no receipt form.
- Record format 10: a certificate of a stack-policy refusal holds the profile with the limit, the
  manifest identity and, when an image was linked, its digest, and replays from the image's bytes, in
  `concrete build`'s order of checks: an earlier refusal, the source limits' included, wins. Its evidence
  is `kernelChecked` only where the kernel evaluates the replay; a refusal of a linked image, or after the
  Linux LCB assembly, is `compilerChecked` (`Certificate.RefusalStage.evidence`). The evidence producer can
  record one (`Evidence.Produce.refusal`); the CLI does not, so a refused build publishes no generation
  and no certificate. Records of format 9 are refused.
- No slice-0 source within the source limits reaches the production BIR-slot bound of 2^32
  (`Driver.NoOverRefusal.frameSlots_unreached`, ISS-0155); the value is unchanged.
- CI compares the published bound with the lowest stack byte a whole run moves the stack pointer to or
  addresses, measured under gdb on aarch64-linux hardware.
