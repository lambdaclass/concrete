### aarch64-linux image checker: one run for every launch

R-0754 milestone 2, steps 1 to 3 of the
[final-image plan](docs/proposals/final-image-decoder-plan.md#the-general-theorem-for-any-slice-0-aarch64-linux-image).
`Concrete.NativeImage.Arm64Launch` proves, once for all images, that a run whose instructions
touch the stack only through the stack pointer and other memory only in the image's segments runs
the same way under every admissible launch and every choice of the vDSO's bytes, given that the
stack mapping holds the bytes the run uses below the stack pointer (a launch premise the model's
`Admissible` does not imply). `Concrete.NativeImage.Arm64WriteAllSafe` follows the runtime's write
loop over every execution, every outcome of each `write` included, and
`Concrete.NativeImage.Arm64Refine` states the checker's claim (`RunsRefine`) and assembles it from
an every-execution half and a half under the launch premise.

`Concrete.NativeImage.Arm64Check` adds step 4: `check`, run by kernel evaluation on an image's
exact bytes with a per-image certificate (the expected observation, the stack window, the bound,
the reachable instructions with their forms, and how the checked run ends), and `check_sound`:
under all three arm64 profiles the reader accepts the image, and every admissible launch with the
certificate's stack room and every choice of the vDSO's bytes runs as `RunsRefine` states. `check`
verifies every claim of the certificate: its rows must be exactly the instructions the run
executes, once each, with their decoded forms; its ending must be the one the run reaches; its
window must be one Linux's `stack_expand` covers; and the image's entry must hold the entry object's
words, with the runtime's `write` and `_exit` calls landing on them (`check_entry`). A checked image
never reaches a UDF word, so never `abort` (`noAbort`). `certify` produces the certificate; `check`
does not trust it.

`ConcreteChecks.NativeImage.CheckWitnesses` runs the checker on the compiler's four committed
aarch64-linux images: each certificate is `certify`'s output, `check` accepts each image, and the
fixture launch gives each an admissible launch and an execution under the launch premise that ends
as expected. Each negative control changes one thing in an accepted pair, and the pair with it
restored is accepted: `check` refuses an image with one instruction replaced (with the original
rows), an image with a `svc #0` planted on its executed path (under the certificate `certify` gives
it, ending `.stop` at the unmodeled call), `_exit`'s words altered, another program's observation, a
wrong ending, an unused, conflicting or missing row, a window beyond `stack_expand`, and a bound one
step short.

`Concrete.NativeImage.LinuxEntry` now models how Linux provisions the initial stack: the argument
limits of `bprm_stack_limits`, `setup_arg_pages`' 128 KiB `stack_expand` clamped by the stack
rlimit, and the growth to the final stack pointer, so a launch's stack mapping is no longer a free
input. `check_sound` assumes the new residual environment premise `P_stack_provision` (the
provisioned mapping reaches the certificate's window below the stack pointer, which depends on the
rlimit and the argument sizes, not on the image) and derives the stack room from it. The witnesses
show every image's fixture launch meets it under all three profiles, and an admissible launch with
a 4 KiB stack rlimit, whose mapping starts at the stack pointer, faults at its first store.

`Concrete.NativeImage.Arm64Process` is a separate specification of the aarch64-linux process: its
own reading of the image's program headers, the bytes each load segment maps (file pages, the
zeroed tail of the last file page, anonymous pages), the stack and the vDSO, the initial state,
the vendored machine's steps and the observation read from the exit status and stderr bytes. That
reading is a function (`Reads.unique`). `Arm64ProcessLink` proves that for every image the
reference's decoder accepts, the process starts in the decoded execution's initial state and has
exactly its executions, so the two satisfy the same refinement contracts (`prefixSafety_iff`,
`maximalRefinement_iff`); the image claim is proved over the decoded machine and carried to the
process this way, and a claim discharges the decoded-process image premises
(`Arm64Claim.decodedPremises`). The verifier's reference registry now pairs each target's reference with
its execution policy, and `nativeReference .aarch64Linux` registers this process under
`aarch64LinuxPolicy`; the reference exists only at the aarch64-linux target.

`Arm64Claim.imageClaim` proves the conditional-stack image claim for an image `check` accepts,
over the Slice 0 source semantics that `registered_refines` is stated against, whose trap names
the structural diagnostic slot the compiler emits. Every image now has a stack demand the
target's checker determines from its bytes (`TargetReference.stackDemand`; for aarch64-linux
`Arm64Check.stackDemand`, the window of the certificate the checker computes from the bytes,
`Arm64Check.certificateOf`, when `check` accepts it), never chosen by a
claim's witness and never the profile's budget, which bounds it separately
([decision](docs/decisions.md#decided-2026-12-11-image-stack-demand)). Readiness
(`LaunchReady`, `RunReady`) asks a launch for that demand everywhere it is used: the image claim,
the image premises and the image-transport statement; no launch's initial stack mapping provides
the production profile's 8 MiB, which round 3's transport required. `ImageStackAdequate`
(`P_image_stack`) is stated at the demand, so a starved launch or a policy that provisions no stack
refutes it for the `answer` image. The claim's premises are a launch ready at the certificate's
window, the window's bound by the profile's, and that the certificate's observation reads as the
source's; uniqueness of the reading is derived.
`ConcreteChecks.NativeImage.ImageClaims` proves the claim for all four images, `answer` and
`trap` on both backends, on the production profile, with each source program read by the
registered frontend. An image-validated receipt binding now replays its claim through the
registry (`Certificate.ImageBindingReplays`, checked by `RegistryReceiptChecks` at a Slice 0
selection only), and a replayed claim gives the image step's source-to-image correspondence
(`Premises.SourceImageObservations`). The receipt of the production aarch64-linux LCB build of
`answer.con` passes the selected checks (`ImageReceipt.answerReceipt_selected`): the registered run
at the production profile, every trace of the native plan of its output whose linked image is the
committed one, that image's claim from the certificate its bytes determine, and a codec whose
evidence reader accepts only what holds (the canonical codec is ISS-0160's). Every conjunct but the
replay holds for every accepted trace (`ImageReceipt.checks_iff_replay`), and the receipt is refused
when only the source, the linked image (the `trap` image, or an image with no stack demand), the
registry or the evidence reader changes.

`Slice0EndToEnd.registered_returnWords` proves that every reachable return of a registered LCB
output's body returns a success word or an index into the diagnostic table its runtime renders
(the rendering is derived from the run, `registered_runtimeMatches`).
At the image, the obligation is stated as `Arm64Claim.ImageReturnWords`: for the image a registered
build links from the output (which lowers and links the rendered table), the return site into
`main` computed from the image's bytes (`Arm64Claim.returnSite`) exists, every run-ready launch
reaches it, and no return there carries a word outside the table.
`Arm64Claim.returnWords_of_simulation` gives it from a body simulation at that site
(`Arm64Claim.BodySimulation`), which is not proved yet (milestone 3). On the committed LCB images
the kernel computes the site and a run-ready launch reaches it. `noAbort` (no reachable UDF word in
a checked image) says nothing of the returned word. The fidelity of the process specification to a real Linux process is the
residual premise `P_process_fidelity`. `concrete build` does not run the checker, so no build's
receipt is image-validated yet.
