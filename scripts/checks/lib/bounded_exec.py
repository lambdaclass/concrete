#!/usr/bin/env python3
"""Run one command under a time budget, owning its whole process group (lib/bounded.sh's runner).

  bounded_exec.py --timeout SECS --kill-after SECS --status FILE [--limits MEM_MB] -- CMD [ARGS...]

The command inherits stdin, stdout and stderr (the caller redirects them) and runs as the leader of
a new session, so it and every descendant that does not create its own session share one process
group. With --limits, the command starts with a core size of 0 and, on Linux and for MEM_MB above
0, an address-space cap of MEM_MB MiB (soft and hard); a hard limit already below the cap cannot
give it, and the command is not started. The outcome goes to FILE, never to the command's streams,
so nothing the command prints can fake or hide it:
  exit N         the command ran and exited with status N; a status 126 or 127 only when it is
                 CMD's own (`own_loader_status`: a static ELF file; a dynamic one whose loader
                 resolves its libraries; a Mach-O file), since a dynamic loader or a script's
                 interpreter exits 127 or 126 when it cannot start the program, before any code
                 of the program runs
  signal S       a signal ended the command that the command raises against itself by its own
                 fault or abort (`PROGRAM_SIGNALS`: SIGABRT, SIGSEGV, SIGBUS, SIGILL, SIGFPE,
                 SIGTRAP, SIGSYS)
  interrupted S  any other signal ended it (SIGKILL, SIGTERM, SIGINT, SIGHUP, SIGPIPE, SIGXCPU, ...):
                 one this watchdog did not send (it signals the group only when the budget
                 expires, which is `timeout`), so it came from outside: the host, the OOM killer, a
                 user. Not the command's own behaviour.
  loader N       the command exited 126 or 127 and that status may be its loader's or
                 interpreter's (a missing shared library, a script's interpreter failing), so it is
                 not the command's own (`own_loader_status`).
  timeout        the budget expired: the group got SIGTERM, then, KILL_AFTER seconds later,
                 SIGKILL, whether or not the leader had already exited, so a descendant that
                 ignores SIGTERM does not outlive the attempt.
  launch-failed  the command never ran: a limit could not be set, or the exec failed (a missing or
                 unexecutable CMD, too little memory to load it), as the child reports through
                 Python's close-on-exec error pipe before any code of CMD runs. A status is
                 written only for a command that ran, so a launch failure is never read as one.
When the command finishes within its budget its group is left alone, as timeout(1) does.
Both durations must be finite numbers, the budget positive and the grace nonnegative.
This process exits 0 once FILE is written and 2 on a usage error. If it is itself cancelled
(SIGTERM, SIGHUP, SIGINT), it kills the command's group, writes no outcome, and exits 128+signal.

The outcome is read from the raw wait status (`termination`): an exit and a death by a signal are
never collapsed into one number here; lib/bounded.sh reports `signal S` as 128+S to its callers
and makes `interrupted` and `loader` runs INCOMPLETE.

Imported, it gives the Python check helpers `answer` (Concrete.CheckAnswer's protocol: lib/bounded.sh's
bounded_tool reads a helper's status as its answer only when the helper wrote it to BOUNDED_ANSWER),
and the dual-route observer (lib/slice0_dual_route.sh) `termination`, so both observers class a
run's end by the same rule.
"""
import math
import os
import platform
import resource
import shutil
import signal
import struct
import subprocess
import sys
import time


def answer(code):
    """Report CODE as this helper's answer: write it and a newline to the file BOUNDED_ANSWER names
    (nothing when the variable is unset or empty) and return it, for sys.exit. A failed write
    raises, so the helper then exits without an answer."""
    path = os.environ.get("BOUNDED_ANSWER", "")
    if path:
        with open(path, "w", encoding="ascii") as out:
            out.write(f"{code}\n")
    return code


# The signals a program raises against itself, by a fault of its own code or by abort(): the only
# signals whose death is the program's observation. Every other signal came from outside.
PROGRAM_SIGNALS = frozenset({signal.SIGABRT, signal.SIGSEGV, signal.SIGBUS, signal.SIGILL,
                             signal.SIGFPE, signal.SIGTRAP, signal.SIGSYS})

PT_INTERP = 3


def elf_interpreter(path):
    """For an ELF file at PATH: ("static", None) when it has no program interpreter (no PT_INTERP
    program header), ("dynamic", INTERP) with the interpreter's path otherwise. For a Mach-O file:
    ("macho", None). Anything else (a script, a file that cannot be read or parsed, a truncated or
    empty program header table, an interpreter path that is empty, unterminated or over 4096
    bytes): (None, None)."""
    try:
        with open(path, "rb") as f:
            head = f.read(64)
            if head[:4] in (b"\xcf\xfa\xed\xfe", b"\xce\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\xfe\xed\xfa\xce"):
                return ("macho", None)
            if len(head) < 52 or head[:4] != b"\x7fELF" or head[4] not in (1, 2) or head[5] not in (1, 2):
                return (None, None)
            end = "<" if head[5] == 1 else ">"
            wide = head[4] == 2
            if wide:
                if len(head) < 64:
                    return (None, None)
                (phoff,) = struct.unpack_from(end + "Q", head, 32)
                phentsize, phnum = struct.unpack_from(end + "HH", head, 54)
            else:
                (phoff,) = struct.unpack_from(end + "I", head, 28)
                phentsize, phnum = struct.unpack_from(end + "HH", head, 42)
            # PN_XNUM (0xffff) moves the count elsewhere; an entry too short for its fields is
            # malformed.
            if phentsize < (56 if wide else 32) or phnum == 0 or phnum == 0xFFFF:
                return (None, None)
            f.seek(phoff)
            table = f.read(phentsize * phnum)
            if len(table) != phentsize * phnum:
                return (None, None)
            for at in range(0, phentsize * phnum, phentsize):
                if struct.unpack_from(end + "I", table, at)[0] != PT_INTERP:
                    continue
                if wide:
                    (offset,) = struct.unpack_from(end + "Q", table, at + 8)
                    (size,) = struct.unpack_from(end + "Q", table, at + 32)
                else:
                    (offset,) = struct.unpack_from(end + "I", table, at + 4)
                    (size,) = struct.unpack_from(end + "I", table, at + 16)
                if size < 2 or size > 4096:
                    return (None, None)
                f.seek(offset)
                interp = f.read(size)
                if len(interp) != size or not interp.endswith(b"\0") or b"\0" in interp[:-1]:
                    return (None, None)
                return ("dynamic", os.fsdecode(interp[:-1]))
            return ("static", None)
    except (OSError, ValueError, struct.error):
        return (None, None)


def own_loader_status(path):
    """Whether an exit status 126 or 127 of the executable PATH (resolved through PATH when it has
    no slash) is the program's own, not its loader's or interpreter's:
      - an ELF file with no program interpreter: yes, the kernel started its code directly;
      - an ELF file with one: yes only when that interpreter, run on PATH in list mode after the
        run (`INTERP --list PATH`, as glibc's loader takes it), exits 0: it resolves every library
        the program needs. A loader that cannot load the program exits 127 before any of its
        code runs, and in list mode exits nonzero for the same missing library;
      - a Mach-O file: yes, dyld reports a failure to load by SIGABRT, never by exit 126 or 127;
      - anything else (a script, whose interpreter exits 126 or 127 for its own failures; a file
        that cannot be read or parsed): no."""
    if "/" not in path:
        path = shutil.which(path) or ""
    kind, interp = elf_interpreter(path)
    if kind in ("static", "macho"):
        return True
    if kind != "dynamic":
        return False
    try:
        listed = subprocess.run([interp, "--list", path], stdin=subprocess.DEVNULL,
                                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=30)
    except (OSError, subprocess.SubprocessError):
        return False
    return listed.returncode == 0


def termination(code, path):
    """The outcome of the executable PATH that ended with CODE, as subprocess reports a wait
    status (a negative CODE: killed by signal -CODE): `exit N`, `signal S`, `interrupted S` or
    `loader N` (the module's doc; `own_loader_status` decides a 126 or 127)."""
    if code < 0:
        return f"signal {-code}" if -code in PROGRAM_SIGNALS else f"interrupted {-code}"
    if code in (126, 127) and not own_loader_status(path):
        return f"loader {code}"
    return f"exit {code}"


class Cancelled(Exception):
    def __init__(self, sig):
        super().__init__(sig)
        self.sig = sig


def killpg(pgid, sig):
    try:
        os.killpg(pgid, sig)
    except (ProcessLookupError, PermissionError):
        pass


def group_alive(pgid):
    try:
        os.killpg(pgid, 0)
        return True
    except ProcessLookupError:
        return False
    except PermissionError:
        return True


def duration(text, positive):
    try:
        v = float(text)
    except ValueError:
        return None
    if not math.isfinite(v) or v < 0 or (positive and v == 0):
        return None
    return v


def usage(msg):
    print(f"bounded_exec: {msg}\n{__doc__}", file=sys.stderr)
    return 2


def main(argv):
    try:
        i = argv.index("--")
    except ValueError:
        return usage("missing --")
    opts, cmd = argv[:i], argv[i + 1:]
    if len(opts) not in (6, 8) or opts[0:6:2] != ["--timeout", "--kill-after", "--status"] or \
            (len(opts) == 8 and opts[6] != "--limits") or not cmd:
        return usage("expected --timeout SECS --kill-after SECS --status FILE [--limits MEM_MB] -- CMD...")
    budget, kill_after, status = duration(opts[1], True), duration(opts[3], False), opts[5]
    if budget is None or kill_after is None:
        return usage(f"invalid duration: --timeout {opts[1]} --kill-after {opts[3]}")
    mem_mb = None
    if len(opts) == 8:
        if not opts[7].isascii() or not opts[7].isdigit() or len(opts[7]) > 9:
            return usage(f"invalid --limits {opts[7]}")
        mem_mb = int(opts[7])

    def limits():
        resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
        if mem_mb and platform.system() == "Linux":
            cap = mem_mb * 1024 * 1024
            _, hard = resource.getrlimit(resource.RLIMIT_AS)
            if hard != resource.RLIM_INFINITY and hard < cap:
                raise OSError(f"the hard address-space limit {hard} is below the cap {cap}")
            resource.setrlimit(resource.RLIMIT_AS, (cap, cap))

    def start():
        signal.pthread_sigmask(signal.SIG_UNBLOCK, cancel_sigs)
        if mem_mb is not None:
            limits()

    def cancel(sig, _frame):
        raise Cancelled(sig)

    cancel_sigs = {signal.SIGTERM, signal.SIGHUP, signal.SIGINT}
    for s in cancel_sigs:
        signal.signal(s, cancel)
    pgid = None
    try:
        # Cancellation is held off while the child is created, so it can never arrive between the
        # child starting and its group being recorded; the child itself starts with them unblocked.
        signal.pthread_sigmask(signal.SIG_BLOCK, cancel_sigs)
        try:
            proc = subprocess.Popen(cmd, start_new_session=True, preexec_fn=start)
        except (OSError, subprocess.SubprocessError) as e:
            proc = None
            print(f"bounded_exec: cannot run {cmd[0]}: {e}", file=sys.stderr)
            outcome = "launch-failed"
        else:
            pgid = proc.pid
        finally:
            signal.pthread_sigmask(signal.SIG_UNBLOCK, cancel_sigs)  # a held signal is delivered here
        if proc is not None:
            try:
                outcome = termination(proc.wait(timeout=budget), cmd[0])
            except subprocess.TimeoutExpired:
                killpg(pgid, signal.SIGTERM)
                deadline = time.monotonic() + kill_after
                while time.monotonic() < deadline:
                    if proc.poll() is not None and not group_alive(pgid):
                        break
                    time.sleep(0.05)
                killpg(pgid, signal.SIGKILL)
                proc.wait()
                outcome = "timeout"
    except Cancelled as c:
        if pgid is not None:
            killpg(pgid, signal.SIGKILL)
            try:
                proc.wait(timeout=5)
            except Exception:
                pass
        return 128 + c.sig
    with open(status, "w") as fh:
        fh.write(outcome + "\n")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
