#!/usr/bin/env python3
"""Run one command under a time budget, owning its whole process group (lib/bounded.sh's runner).

  bounded_exec.py --timeout SECS --kill-after SECS --status FILE [--limits MEM_MB] -- CMD [ARGS...]

The command inherits stdin, stdout and stderr (the caller redirects them) and runs as the leader of
a new session, so it and every descendant that does not create its own session share one process
group. With --limits, the command starts with a core size of 0 and, on Linux and for MEM_MB above
0, an address-space cap of MEM_MB MiB (soft and hard); a hard limit already below the cap cannot
give it, and the command is not started. The outcome goes to FILE, never to the command's streams,
so nothing the command prints can fake or hide it:
  exit N         the command ran and finished with status N (128+S when killed by signal S, as a
                 shell reports)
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

Imported, it gives the Python check helpers `answer` (Concrete.CheckAnswer's protocol: lib/bounded.sh's
bounded_tool reads a helper's status as its answer only when the helper wrote it to BOUNDED_ANSWER).
"""
import math
import os
import platform
import resource
import signal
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
                rc = proc.wait(timeout=budget)
                outcome = f"exit {rc if rc >= 0 else 128 - rc}"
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
