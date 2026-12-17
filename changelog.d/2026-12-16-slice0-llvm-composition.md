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
  LLVM. Slice 0 does not independently check the LLVM image a build produces; that is slice 1 work
  (R-0754).
- The source-to-module step is one theorem for every interpretation of the bytes,
  `registered_refines_llvm_under`: under the printer contract at that interpretation, at every
  well-formed BIR the bundle emits, every run is refined. At `llvmBehaviors` its hypothesis equals
  `P_registered_print`.
- The emitted bytes determine a program's behavior
  (`Concrete.Backend.LLVMDetermines.behaviors_of_bytes`): two safe, well-formed BIRs, the first within the
  trap capacity, that print as the same two modules have the same results, traces and divergences. The
  proof covers every such program of the slice and says nothing about LLVM. Safety is needed: plain and
  wrapping addition print as the same bytes, and the slice-0 BIR semantics gives only the plain one a
  meaning. `LLVMNonvacuity.same_bytes_one_stuck` exhibits two well-formed BIRs with the same emitted
  modules, one that returns 3 and one that is stuck.
- `ConcreteChecks.StageInterfaces.LLVMNonvacuity` exhibits the claim on two production runs: the checked
  route on a program that returns 42, and the unchecked route on one that traps on overflow with status
  134. Both use one interpretation fixed before any program, `referenceBehaviors`: bytes have a behavior
  when some safe, well-formed BIR prints as them and every such BIR has it. It is a reference, not
  LLVM. The printer contract holds at it for every BIR, and by the theorem above it gives each output
  its program's behavior. Lean can prove no behavior of the opaque `llvmBehaviors`, so the registered
  premises have no exhibited instance until LLVM IR has a defined semantics (R-0755).
- Two controls are pinned with the witnesses: with launch admission suppressed no launch is ready, and
  with the emitter changed at one BIR only, to return the other program's modules, the printer contract
  and the conclusion fail.
- The LCB route has the counterpart witness of an unchecked run that traps on overflow with status 134
  (`NativeNonvacuity.trap_witness`, ISS-0159).
- The theorem is a catalog entry (`slice0_source_to_llvm`) and two final roots. The chain gate restates
  both endpoints, the parametrized theorem and the reference interpretation, requires the witnesses and
  their controls, and refuses a witness whose printer contract covers only the run's own program or
  whose interpretation is chosen after the run, a wrong printer (the two modules swapped), a dropped
  endpoint and any registered gap on LLVM. The catalog lists the printer premise as a hypothesis of the
  LLVM theorem, and the trust report's summary names the theorems that assume it.
- The external re-check anchors the image theorem of each composed claim, LCB and LLVM, by name, and
  refuses a ledger that drops a claim, repeats one, names one theorem for both statements or exchanges
  the two.
