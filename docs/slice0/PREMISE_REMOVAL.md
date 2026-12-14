# Removing or narrowing slice 0's assumptions

Owner request, 2026-12-14: list what the slice-0 proof assumes, what each assumption needs to be
removed or narrowed, and whether CakeML and CompCert make the same assumption. Roadmap task
[R-0764](../../ROADMAP.md#r-0764) owns this plan. The authoritative list of premises and their
current status is the generated trusted base (`tests/golden/slice0_trusted_base.txt`) and the trust
report ([TRUST_REPORT.txt](TRUST_REPORT.txt)); this page is a plan, not a status record.

Every verified compiler rests on assumptions. The aim is not zero; it is to remove the ones that
can be removed, narrow and test the ones that cannot, and keep the remainder no larger than
CakeML's and CompCert's.

Columns:
- **Kind**: *remove* (a proof or a check can replace it), *narrow* (it stays but can be made
  smaller or validated by testing), *keep* (an irreducible base assumption; mitigated, not removed).
- **CakeML / CompCert**: whether that project rests on a comparable assumption. *Yes* means a
  comparable trusted component, *no* means its proof covers this, *n/a* means it has no such
  component. Bracketed numbers cite the sources at the end; "implicit" means the project relies
  on it without stating it.

## 1. Toolchain and backend (LLVM route)

| Premise | What it assumes | Kind | How | CakeML | CompCert |
|---|---|---|---|---|---|
| `P_print` | the LLVM text we print means what our model says | remove | LLVM-image equivalence (R-0754 milestone 3, part B): the LLVM image gets every conclusion the checked LCB image gets, so LLVM semantics drop out | n/a (no LLVM) | n/a (no LLVM) |
| `P_llvm_module_wf` | our LLVM modules are well formed | remove | same as above | n/a | n/a |
| `P_llvm_module_semantics` | LLVM's behaviour on our modules matches the model | remove | same as above | n/a | n/a |
| `P_toolchain[llvm]` | the LLVM toolchain compiles the modules faithfully | remove | same as above | n/a | n/a (no external optimizer is trusted) |

## 2. Toolchain and backend (LCB route)

| Premise | What it assumes | Kind | How | CakeML | CompCert |
|---|---|---|---|---|---|
| `P_lcb_native` | LCB lowering to assembly preserves behaviour | remove | the final-image checker (R-0754) validates the exact image, so the claim no longer goes through lowering; make the image-validated claim the only published native claim | no (proved down to machine bytes) [1] | mostly no (proved down to the assembly syntax tree; printing it as text is unverified) [6] |
| `P_lcb_compatibility` | the Linux compatibility path preserves behaviour | remove | same | n/a | n/a |
| `P_lcb_runtime_lowering` | lowering the runtime input to assembly preserves behaviour | remove | same | no (garbage collector and runtime go through the verified backend) [1] | partly (the libcompcert helpers are hand-written and assumed) [6] |
| `P_assembler` | the assembler preserves behaviour | remove | same (the checker reads the final bytes) | mostly no (proved in-logic assembler; the unverified wrapper in `cake.S` goes through the system assembler) [1, 5] | yes (external assembler) [6, 7] |
| `P_link_inputs` | the driver links the right inputs | remove | same | yes (the C compiler builds `basis_ffi.c` and links it with `cake.S`) [5] | yes (external linker and host C library) [6] |
| `P_linker` | the linker preserves behaviour | remove | same | yes (linking is not formalised) [1, 4] | yes (Valex validates output but is outside the proof) [6] |
| `P_image_decode` | the image decodes and runs as decoded | remove | discharged on image-validated receipts by the checker; extend to every published native claim | partly (theorem over the bytes, but the `installed` precondition rests on unverified wrapper and loader code) [1] | yes (semantics over a syntax tree, not encoded bytes) [6] |
| `P_build_orchestration` | the runner records the real native invocations and bytes | remove | binding the claim to the final image's digest and checking that image makes the build steps irrelevant | n/a | n/a |

## 3. Runtime and stack

| Premise | What it assumes | Kind | How | CakeML | CompCert |
|---|---|---|---|---|---|
| `P_rt` | the runtime entry preserves behaviour | remove | prove the no-libc runtime (R-0621) and cover it in the image checker | yes (C startup in `basis_ffi.c` and an unverified assembly wrapper) [3, 1] | yes (host libc and startup; external calls axiomatised) [6] |
| `P_trap_site` | the runtime prints the specified trap output | remove | same | yes (exhaustion messages and exit code come from unverified C) [5] | n/a (undefined behaviour is not trapped) |
| `P_image_stack` | the image's stack demand is as computed | remove | already discharged for proved-stack claims; make the proved-stack claim the default | no (running out is a defined early exit) [1] | yes (memory is modelled as infinite; stack bounds are left open) [8] |
| `P_stack_provision` | Linux provides at least that much stack | narrow | stays an OS fact; validate by test on each target | no (early exit is allowed behaviour; the C startup allocates the stack region) [1, 5] | yes [8] |

## 4. Operating system and hardware

| Premise | What it assumes | Kind | How | CakeML | CompCert |
|---|---|---|---|---|---|
| `P_isa` | the machine model agrees with the ISA and hardware | keep | hardware validation (R-0746); later, cross-check against Arm's official machine-readable specification | yes (ISA models) [2, 3] | yes (Asm semantics) [7] |
| `P_isa_aarch64` | each instruction form we use behaves as modelled | narrow | R-0746 hardware runs over every reachable form; the subset is already pinned | yes | yes |
| `P_loader` | Linux loads the exact image correctly | keep | narrow with an exec/ELF loading model validated by tests | yes [4] | yes [6] |
| `P_launch` | the OS admits the launch | keep | stated precondition | yes (implicit, not stated) | yes (implicit, not stated) |
| `P_live` | the OS schedules the process to an observation | keep | stated precondition | yes (implicit, not stated) | yes (implicit, not stated) |
| `P_stderr_exit` | stderr and exit are available | keep | stated precondition | yes (FFI oracle assumed to match the machine) | yes (libc I/O is an axiomatised external call) [6] |
| `P_process_fidelity` | the process model admits every behaviour Linux exhibits | narrow | validate the process model by tests (R-0746 style) | yes (the environment is assumed to touch only memory outside CakeML's region) | yes (implicit) |

## 5. Proof checker, compiler binary and evidence

| Premise | What it assumes | Kind | How | CakeML | CompCert |
|---|---|---|---|---|---|
| `P_lean_kernel` | the Lean kernel checks the theorems correctly | keep | several independent kernels re-check the final roots (R-0762; owner 2026-12-14: add more, including the recent independent Lean implementation) | yes (HOL4 kernel) [2] | yes (Coq kernel) [7] |
| `P_lean_compiler` | the Lean compiler, C compiler and linker build `concrete` faithfully | remove | for image-validated claims the output is checked, so the compiler binary need not be trusted; R-0761 builds it reproducibly from source | no (compiler bootstrapped in-logic down to bytes; HOL4 and the Poly/ML it runs on stay trusted) [1, 2] | yes (Coq extraction and the OCaml compiler) [7] |
| `P_lean_runtime` | the Lean runtime runs `concrete` faithfully | remove | same as above | partly (the compiler binary's own GC is verified; the C glue in `basis_ffi.c` is trusted) [1, 5] | yes (OCaml runtime) [7] |
| `P_output_directory_exclusive` | no other process changes the output directory during publication | narrow | publish through a held directory handle (ISS-0183) | n/a | n/a |
| `P_replay_identity` | replayed digests are the real compiler and spec digests | remove | kernel-evaluable digest encoding and kernel replay (step 7d.4) | n/a | n/a |
| `P_digest_binding` | SHA-256 is collision resistant on our encodings | keep | standard cryptographic assumption | n/a | n/a |

## Order of work

1. Milestone 3 (in progress): removes the LCB-route toolchain premises for every registered
   output, and with part B the four LLVM premises.
2. R-0621 runtime proof: removes `P_rt` and `P_trap_site`.
3. Step 7d.4 kernel replay: removes `P_replay_identity`.
4. Make the image-validated, proved-stack claim the only published native claim: removes
   `P_image_decode`, `P_image_stack`, `P_build_orchestration`, `P_lean_compiler` and
   `P_lean_runtime` for that claim.
5. Validation, not removal: R-0746 hardware runs (`P_isa`, `P_isa_aarch64`), process and loader
   models validated by tests, more independent kernels (`P_lean_kernel`).

What remains after this: the Lean kernel (checked by several independent kernels), the ISA model
(validated against hardware), the Linux loader and process model, and SHA-256. CakeML and
CompCert keep comparable assumptions for the first three; SHA-256 has no counterpart because
neither binds evidence by digest.

## Sources

1. Tan et al., "The verified CakeML compiler backend", JFP 2019, §9–11: https://cakeml.org/jfp19.pdf
2. Kumar et al., "CakeML: A Verified Implementation of ML", POPL 2014, §12.1: https://cakeml.org/popl14.pdf
3. Fox et al., "Verified Compilation of CakeML to Multiple Machine-Code Targets", CPP 2017, §8: https://cakeml.org/cpp17.pdf
4. Lööw et al., "Verified Compilation on a Verified Processor", PLDI 2019, §8: https://cakeml.org/pldi19.pdf
5. CakeML `how-to.md` and `basis/basis_ffi.c`: https://github.com/CakeML/cakeml/blob/master/how-to.md
6. CompCert user manual, §1.2–1.3 and chapter 2: https://compcert.org/man/manual001.html, https://compcert.org/man/manual002.html
7. Leroy, "Formal verification of a realistic compiler", CACM 2009: https://xavierleroy.org/publi/compcert-CACM.pdf
8. Leroy, "A formally verified compiler back-end", JAR 2009, §17.4: https://xavierleroy.org/publi/compcert-backend.pdf
