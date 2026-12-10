# `IO.Process.Child.pid` leaks the child it is called on (Lean 4.35.0)

Status: written up for upstream on 2026-12-10, not filed. Upstream already fixed it on its
development branch: leanprover/lean4#15653 (commit `ea5194e367af3df2b86f9855023b3ae6de84f348`,
merged 2026-10-24), whose description lists "`IO.Process.Child.pid` no longer leaks the `Child`
object". The fix is in v4.37.0-rc1 and v4.37.0-rc2 and is not in v4.36.0. Filing this report
would duplicate a fixed issue; it is kept as the record of what the exhaustive harness works
around and why. When this repository's toolchain (`lean-toolchain`, now
`leanprover/lean4:v4.35.0`) reaches a release with the fix, `childPid` and `ChildLayout` in
`ConcreteChecks/Exhaustive/Harness.lean` are to be removed and `runProcess` is to call `Child.pid`.

## Report

**Title.** `IO.Process.Child.pid` takes the child as owned, but its runtime function never
releases it: each call leaks the `Child` and its open pipe handles.

**Affected version.** Lean 4.35.0 (`Lean (version 4.35.0, x86_64-unknown-linux-gnu, commit
eb6cafb7290e8bd5f2937522d8d804f58f02bafc, Release)`), on x86_64 Linux. v4.36.0 declares
`Child.pid` the same way.

**Cause.** `src/Init/System/IO.lean` declares

```lean
@[extern "lean_io_process_child_pid"] opaque Child.pid {cfg : @& StdioConfig} : Child cfg → UInt32
```

so the child argument is owned: a compiled or interpreted caller passes its reference to the
callee, which must release it. The runtime function (`src/runtime/process.cpp`, POSIX and
Windows) takes the argument as borrowed:

```cpp
extern "C" LEAN_EXPORT uint32_t lean_io_process_child_pid(b_obj_arg, b_obj_arg child) {
    static_assert(sizeof(pid_t) == sizeof(uint32), "pid_t is expected to be a 32-bit type"); // NOLINT
    pid_t pid = cnstr_get_uint32(child, 3 * sizeof(object *));
    return pid;
}
```

It never calls `lean_dec` on `child`. The `Child` object therefore never reaches reference count
zero, and neither do the handles in its `stdin`, `stdout` and `stderr` fields: every piped stream
keeps its descriptor open for the rest of the process. The declaration and the runtime function
disagree; either the declaration borrows the child (`@& Child cfg`, as `Child.wait`, `Child.kill`
and `Child.tryWait` do) or the function releases it.

**Minimal reproducer.** `Repro.lean`:

```lean
def openFds : IO Nat := return (← System.FilePath.readDir "/proc/self/fd").size

def main : IO Unit := do
  for readPid in [false, true] do
    let before ← openFds
    for _ in [0:100] do
      let child ← IO.Process.spawn { cmd := "true", stdout := .piped, stderr := .piped }
      if readPid then
        if child.pid == 0 then IO.println "no pid"
      discard child.wait
    IO.println s!"Child.pid called: {readPid}; open descriptors before 100 children: {before}, after: {← openFds}"
```

Run interpreted (`lean --run Repro.lean`) and compiled (`lean -c Repro.c Repro.lean`,
`leanc Repro.c -o repro`, `./repro`); both print, on the version above:

```
Child.pid called: false; open descriptors before 100 children: 12, after: 12
Child.pid called: true; open descriptors before 100 children: 12, after: 212
```

**Expected.** The second line ends `after: 12`: reading a child's process id releases nothing it
does not own and leaves no descriptor open.

**Actual.** Two descriptors (the `stdout` and `stderr` pipes) stay open per call. A long-running
program that reads the process id of every child it starts exhausts its descriptor limit.

**Workaround.** Do not call `Child.pid`. In this repository the exhaustive harness reads the field
through a borrowed `unsafeCast` view of the object (`childPid`), which depends on the runtime's
private layout of `Child`; a compiled `@[extern "lean_io_process_child_pid"]` declaration that
borrows the child would also work, but `lean --run` cannot call a new `@[extern]` declaration.

## Where it was found

The aarch64 bound-4 run of the `slice0-exhaustive` workflow (CI run 48467509245) recorded `INFRA`
(`too many open files`) for every case after 31,273 passes in shard 6 of 8. The harness called
`Child.pid` once per process it started, each with piped `stdout` and `stderr`
(`changelog.d/2026-12-10-slice0-exhaustive-descriptors.md`).

# `IO.Process.Child.wait` reports a death by signal as an exit status (Lean 4.35.0)

Status: written up for upstream on 2026-12-10, not filed, and not checked against an existing
issue or a later release. It is a separate defect from the leak above.

## Report

**Title.** `IO.Process.Child.wait` and `Child.tryWait` return `128 + signal` for a child killed
by a signal, the same value as `exit (128 + signal)`: a caller cannot tell the two apart.

**Affected version.** Lean 4.35.0 on POSIX systems (checked on x86_64 Linux).

**Cause.** In `src/runtime/process.cpp` (POSIX branch) of v4.35.0, `lean_io_process_child_wait`
decodes the status of `waitpid` as follows (`lean_io_process_child_try_wait` does the same):

```cpp
    if (WIFEXITED(status)) {
        return lean_io_result_mk_ok(box_uint32(static_cast<unsigned>(WEXITSTATUS(status))));
    } else {
        lean_assert(WIFSIGNALED(status));
        // use bash's convention
        return lean_io_result_mk_ok(box_uint32(128 + static_cast<unsigned>(WTERMSIG(status))));
    }
```

The result is a `UInt32`, but exit statuses fit in 8 bits, so the signal could be reported
without a collision (for example, above 255), or the API could return a sum of an exit status and
a signal. Because the child has been reaped, the caller cannot ask the kernel afterwards.

**Minimal reproducer.** `Repro.lean`:

```lean
def main : IO Unit := do
  let byExit ← IO.Process.spawn { cmd := "sh", args := #["-c", "exit 134"] }
  let bySignal ← IO.Process.spawn { cmd := "sh", args := #["-c", "kill -ABRT $$"] }
  IO.println s!"exit 134: {← byExit.wait}; killed by SIGABRT: {← bySignal.wait}"
```

`lean --run Repro.lean` prints `exit 134: 134; killed by SIGABRT: 134`.

**Expected.** The two endings are distinguishable: a process that called `exit (134)` and one that
SIGABRT killed are different outcomes (the second is a crash).

**Actual.** Both read as 134.

**Workaround.** The exhaustive harness reads each child's wait status from `/proc/PID/stat`
(field 52, `exit_code`) while the child is an unreaped zombie, and only then calls `Child.wait`.
It needs the child's process id for that (`childPid`, because of the leak above), and it takes the
status only from a zombie that `/proc` shows under the child's own name (`watch`).

## Where it was found

Review of the exhaustive harness (round 6): an image that writes the slice-0 trap line and then
dies by SIGABRT would read as the trap status 134 and pass. The `selftest` control that runs such
an image is now a `MISMATCH`.
