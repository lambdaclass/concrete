### The aarch64-linux machine model after the round-5 reviews

R-0754's `svc #0` model reads the system-call number and `write`'s descriptor at Linux's widths
(the low 32 bits of `x8` and `x0`). The machine step refuses every system or exception-generating
instruction but `svc #0` (`Arm64Svc.inDomain`), so a breakpoint, which the vendored evaluator
alone ends as an exit, has no step; a UDF word steps to `SIGILL`, and a `write` may end the process
by `SIGPIPE`. The trap observation is conditional on the launch premise `StderrReady` (a coordinator
default in `docs/decisions.md`, catalogued as `P_stderr_exit`), and the whole-image runs now cover
every execution under it. The vendored-byte gate checks the files against the git objects of the
upstream commit the owner decision names, so a refreshed `PROVENANCE` cannot admit changed bytes,
and every one of its controls checks the exit status.
