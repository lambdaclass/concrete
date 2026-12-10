### The aarch64-linux machine model after the round-5 reviews

R-0754's `svc #0` model reads the system-call number and `write`'s descriptor at Linux's widths
(the low 32 bits of `x8` and `x0`). The machine step refuses every instruction of the system class
(exception generation, hints such as `WFI`, barriers, system-register moves and `DC ZVA`) except
`NOP` (`Arm64Svc.inDomain`; `svc #0` has its own rule), so a breakpoint, which the vendored
evaluator alone ends as an exit, has no step; a UDF word steps to `SIGILL`, and a `write` may end
the process by `SIGPIPE` after delivering part of its buffer. The trap observation is conditional
on the launch premise `StderrReady` (a coordinator default in `docs/decisions.md`, catalogued as
`P_stderr_exit`): every `write` of a nonempty buffer to fd 2 delivers at least one byte and
returns, and never fails or ends in a signal; that behaviour is the assumption, and descriptor cases are
examples, not sufficient conditions. Short writes are admitted, and the runtime's write
loop is proved, for both backends, to deliver the whole buffer under every schedule of them; the
four whole-image runs cover every execution under the premise. The fetch lemma needs the memory to
agree with the entry state only on executable bytes. The entry object carries an empty
`.note.GNU-stack` section; the pinned linker gives the same image with or without it. The
vendored-byte gate checks the files against the git objects of the upstream commit the owner
decision names, and requires the licence row, so a refreshed `PROVENANCE` cannot admit changed
bytes, and every one of its controls checks the exit status.
