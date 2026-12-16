### Slice 0: the LLVM route composes from source to the emitted modules (ISS-0156)

`Concrete.Slice0EndToEnd.registered_refines_llvm` is the LLVM counterpart of `registered_refines`. For
every successful run of either slice-0 route on an LLVM profile, under the printer premise
`P_registered_print` at the registered emitter, the source program is safe and every behavior the
opaque `llvmBehaviors` gives the exact component and launcher bytes `concrete build` writes is a
source behavior: a termination with the same observation and trace, or a divergence with the same
visible trace, never a wrong behavior. `Driver.run_refines_llvm` and `Driver.bytes_refines_llvm`
restate it for the driver's run and for the bytes the command reads; they replace
`run_realizes_llvm` and `bytes_realizes_llvm`, which stated only that each stage ran and met its
contract.

- The terminal-observation fact is proved, not assumed: a well-formed BIR the backends' feature scan
  accepts never ends in `.resourceExhausted` (`Backend.NoExhaustion.result_ne_resourceExhausted`), for
  every program and both backends. Both backends now compose through one source-to-BIR theorem,
  `registered_refines_bir`, which needs no printer premise.
- The native image is a separate endpoint, `registered_llvm_image`, under the printer premise and the
  named LLVM-path premises (module well-formedness and semantics, object compilation, link inputs and
  the image premises). The generated chain lists the two endpoints as two proved links and has no gap on
  LLVM. LLVM images are not independently checked; that is slice 1 work.
- `ConcreteChecks.StageInterfaces.LLVMNonvacuity` exhibits the claim on two production runs: the checked
  route on a program that returns 42, and the unchecked route on one that traps on overflow. With launch
  admission suppressed no launch is ready, and with another program's modules the printer contract
  and the conclusion fail. The witnesses use an interpretation that reads the run's bytes as its BIR:
  Lean can prove no behavior of the opaque `llvmBehaviors`, so the registered premises have no exhibited
  instance until LLVM IR has a defined semantics (R-0755).
- The theorem is a catalog entry (`slice0_source_to_llvm`) and two final roots. The chain gate restates
  both endpoints, requires the two witnesses, and refuses a wrong printer (the two modules swapped), a
  dropped endpoint and any registered gap on LLVM.
