### The aarch64-linux machine model after the round-5 reviews

R-0754's `svc #0` model reads the system-call number and `write`'s descriptor at Linux's widths
(the low 32 bits of `x8` and `x0`). The machine step refuses every instruction of the system class
(exception generation, hints such as `WFI`, barriers, system-register moves and `DC ZVA`) except
`NOP` (`Arm64Svc.inDomain`; `svc #0` has its own rule), so a breakpoint, which the vendored
evaluator alone ends as `.Exited 101` or `.Halted`, has no step; a UDF word steps to `SIGILL`, and a `write` may end
the process by `SIGPIPE` after delivering part of its buffer.
The model has no waiting transition, so a call that blocks forever is outside its executions; the
process-model fidelity premise excepts it with the other outcomes the module headers of
`Concrete.NativeImage.Syscall` and `Concrete.NativeImage.Arm64Svc` list as not modelled, among them
signals sent from outside the process and a signal a `write` generates other than `SIGPIPE`, such
as `SIGXFSZ`.
The trap claim is conditional on the launch premise `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
It is a coordinator default recorded in `docs/decisions.md`; descriptor cases are examples, not
sufficient conditions. The model's errno rule is one predicate, `Syscall.ErrnoValid`.
The write steps `Arm64Run.ShortWrite` and `Arm64Run.FailedWrite` are stated in their documentation.
The write loop's theorem is `Arm64WriteAll.writeAllCall_sound`, stated with its premises in its documentation.
The fetch lemma (`Arm64Svc.fetch_image`) needs the memory to agree with the entry state only on
executable bytes, together with an accepted image, an admissible launch, an aligned program counter
and a successful four-byte fetch from the reader. The entry
object carries an empty `.note.GNU-stack` section; the pinned linker gives the same image with or
without it. The vendored-byte gate checks the files against the git objects of the upstream commit
the owner decision names, and requires the licence row, so a refreshed `PROVENANCE` cannot admit
changed bytes, and every one of its controls checks the exit status.
