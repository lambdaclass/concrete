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
([decision](docs/decisions.md#decided-2026-12-11-image-stack-demand)). `certificateOf` follows the
reference run once (`Arm64Check.follow`, the walk `certify` also uses) to the first ending it
reaches. It stops at the first `write_all` call and refuses one whose steps exceed the steps left
before reading its buffer, and it refuses every `write` system call before stepping it, so it reads
no other buffer; `check` checks a `write_all` ending's steps before reading its buffer and steps no
`write` system call either (`detAt`).
Readiness (`LaunchReady`, `RunReady`) asks a launch for that demand everywhere it is used: the image claim,
the image premises and the image-transport statement; no launch's initial stack mapping provides
the production profile's 8 MiB, which round 3's transport required. `ImageStackAdequate`
(`P_image_stack`) is stated at the demand, so a starved launch or a policy that provisions no stack
refutes it for the `answer` image. The claim's premises are a launch ready at the certificate's
window, the window's bound by the profile's, and that the certificate's observation reads as the
source's; uniqueness of the reading is derived.
`ConcreteChecks.NativeImage.ImageClaims` proves the claim for all four images, `answer` and
`trap` on both backends, on the production profile, with each source program read by the
registered frontend. An image-validated receipt binding now replays its claim through the
registry (`Certificate.ImageBindingReplays`, checked by `ValidatedReceiptChecks`, the registered
receipt checks with that replay, at a Slice 0 selection only), and a replayed claim gives the image step's source-to-image correspondence
(`Premises.SourceImageObservations`). The production receipt producer `Receipt.issue` gives a
traced aarch64-linux LCB build's receipt file (the evidence layer's encoding, `Evidence.Records.receiptFile`,
within its record limits) and its evidence: the certificate the linked image's bytes determine
(`Arm64Check.certificateOf`), whose SHA-256 digest over its rendered bytes (`Receipt.evidenceOf`) the
image-validated binding records. The receipt is the evidence producer's (`Evidence.Produce.lcbRecord`)
with the image-validated binding. The
checker `Receipt.checkReceipt` consumes the receipt file and the evidence and decides the registered
checked run of the input, the native plan of its output, the plan's check of the trace, that the
evidence is the image's certificate, the binding's replay over the image the trace records
(`ImageReplay.replayCheck`, from the image's bytes), and that the receipt is the one the build and
the evidence determine, within the record limits; `Receipt.checkReceipt_sound` gives, from its
acceptance, that the file decodes to that receipt and the selected validated receipt checks
(`Certificate.SelectedValidatedReceiptChecks`) under the image's evidence reader
(`Receipt.imageEvidence`, which accepts only the digest of the certificate the image's bytes
determine and `check` accepts). The evidence bytes are the certificate's `Repr` rendering, and the
receipt's compiler and specification identities are fixed placeholder bytes, not yet the build's
(neither is the production route). The evidence record format is now 6 (after the merge with format 5, the boolean manifest value and clause-value refusal): it records the
`stackProvision` and `processFidelity` premises. Every conjunct but the replay holds for every accepted trace
(`Receipt.checks_iff_replay`). The opcode census issues and checks the receipts of the native
runner's real accepted builds under the pinned aarch64-linux policy: it accepts the builds of
`answer.con` and `zero.con`; refuses the `answer` build with the `zero` build's receipt (stale) at
the receipt and with its evidence's bound changed (corrupted) at the evidence; and refuses at the
replay the `zero` build with the `answer` image linked and the `answer` build with the `trap` image
linked. The kernel proves the same of the producer and checker for every accepted trace with those
images (`ImageReceipt.answer_accepted`, `staleReceipt_refused`, `corruptedEvidence_refused`,
`otherSource_refused`, `trapImage_refused`, where every other conjunct holds), and the receipt
checks fail under the image's evidence reader for every other evidence digest
(`otherDigest_refused`), for an image with no stack demand, and for a registry without the
reference.

`Slice0EndToEnd.registered_returnWords` proves that every reachable return of a registered LCB
output's body returns a success word or an index into the diagnostic table its runtime renders
(the rendering is derived from the run, `registered_runtimeMatches`).
At the image, the obligation is stated as `Arm64Claim.ImageReturnWords`: for the image a registered
build links from the output, the image calls its `concrete_body` from `main` (`Arm64Claim.callSite`,
computed from the image's bytes, with the body's extent from a hardened symbol table), the rendered
table is the one the image's return handler dispatches (`Arm64Claim.linkedTable`: for each word
`256 + i`, the bytes the run's memory holds at the handler's `write_all` call, from the reference
run's return from the body, over the extent the call writes, which must be the image's `site{i}`
object, and the invalid-word arm after the last), a
run-ready launch makes a return from the body into the site, and at every such return
(`Arm64Claim.BodyReturn`, a machine step from any instruction in the body's extent to the site) of every execution of
the machine relation, in every environment whose launch Linux admits for the image
(`Arm64Process.Admitted`, the registered policy's launch admission), the word is in the table; over
every environment it would be false of checked images, since an environment Linux does not admit
can place the vDSO over a load the body reads (`ConcreteChecks.NativeImage.ReturnControls`). A model that admits no
launch, or an image without a stack demand, makes the statement false rather than vacuous.
`Arm64Claim.returnWords_of_simulation` gives it from the table link and a body simulation
(`Arm64Claim.TableLinked`, `Arm64Claim.BodySimulation`), neither proved yet (milestone 3). On the
committed images the kernel computes the call site, on the LCB images the dispatched table, and that
a run-ready launch returns from the body into the site under the registered policy; a dispatch arm
redirected to another line, a handler that overwrites a line before writing it, and duplicated,
gapped, undefined, misplaced, out-of-section or overlapping `site` symbols, are refused (`ConcreteChecks.NativeImage.TableControls`). `noAbort` (no reachable UDF word in
a checked image) says nothing of the returned word. The fidelity of the process specification to a real Linux process is the
residual premise `P_process_fidelity`. `concrete build` does not run the checker, so no build's
receipt is image-validated yet.
