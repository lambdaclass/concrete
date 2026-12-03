"""Offline controls for scripts/ci-wait.py (run by scripts/checks/ci_wait.sh).

    python3 -I scripts/checks/lib/ci_wait_test.py [path/to/ci-wait.py]

The waiter runs against a fake world: a scripted `gh` that answers each request from a plan and
fails the control on any request the plan did not expect, a fake monotonic clock and wall clock, and
a fake sleep that advances both and records each pause. A plan entry may also take time, so the
controls cover answers that arrive after the deadline. The lock controls use the real flock(2) on
files in a scratch directory, with a holder in another process that is killed.
"""

import importlib.util
import io
import json
import os
import signal
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from contextlib import redirect_stdout

WAITER_PATH = sys.argv.pop(1) if len(sys.argv) > 1 else os.path.join(
    os.path.dirname(os.path.abspath(__file__)), "..", "..", "ci-wait.py")
spec = importlib.util.spec_from_file_location("ci_wait", WAITER_PATH)
ci_wait = importlib.util.module_from_spec(spec)
spec.loader.exec_module(ci_wait)

T0 = 1_000_000  # the fake wall clock at the start
R = "repos/lambdaclass/concrete/actions"
SHA = "a" * 40
OTHER = "b" * 40
RUN = 77


def budget(remaining=4000, reset=T0 + 3600):
    return json.dumps({"resources": {"core": {"remaining": remaining, "reset": reset}}})


def run(status="completed", conclusion="success", attempt=1, sha=SHA):
    return json.dumps({"id": RUN, "run_attempt": attempt, "status": status,
                       "conclusion": conclusion if status == "completed" else None, "head_sha": sha})


def jobs(*named, total=None):
    """named: (name, conclusion) pairs; total defaults to their number."""
    listed = [{"name": n, "conclusion": c} for n, c in named]
    return json.dumps({"total_count": len(listed) if total is None else total, "jobs": listed})


def runs(*found):
    return json.dumps({"workflow_runs": [{"id": i, "head_sha": s, "name": n} for i, s, n in found]})


RUN_EP = f"{R}/runs/{RUN}"
LOCKS = tempfile.TemporaryDirectory(prefix="ci-wait-locks-")  # removed at exit


def jobs_ep(attempt=1, page=1):
    return f"{R}/runs/{RUN}/attempts/{attempt}/jobs?per_page=100&page={page}"


class FakeWorld(ci_wait.World):
    """plan: list of (endpoint, stdout, [exit status], [stderr], [seconds the call takes]).
    Every request is preceded by rate_limit, answered from `budgets` (full by default)."""

    def __init__(self, plan, budgets=(), lock_dir=None, real_pause=0.0):
        self.plan = list(plan)
        self.budgets = list(budgets)
        self.t = 0.0
        self.sleeps = []
        self.calls = []  # every gh endpoint, rate_limit included
        self.timeouts = []  # the time limit each gh call got, and the time left then
        self.unexpected = []
        self.notes = []
        self.lock_polls = 0
        self.real_pause = real_pause
        self._lock_dir = lock_dir or LOCKS.name

    def clock(self):
        return self.t

    def wall(self):
        return T0 + self.t

    def sleep(self, seconds):
        assert seconds > 0, f"slept {seconds}"
        self.sleeps.append(seconds)
        if seconds == ci_wait.LOCK_POLL:
            self.lock_polls += 1
        self.t += seconds
        if self.real_pause:
            time.sleep(self.real_pause)

    def note(self, text):
        self.notes.append(text)

    def lock_dir(self):
        return self._lock_dir

    git_answer = None  # what a short-SHA lookup finds
    git_cost = 0  # seconds the lookup takes

    def git_commit(self, rev, timeout=None):
        if timeout is None:  # a waiter that does not bound the lookup gets the old fixed limit
            timeout = 10
        self.git_timeouts = getattr(self, "git_timeouts", []) + [timeout]
        self.t += min(self.git_cost, timeout)
        return self.git_answer if self.git_cost < timeout else None

    def gh(self, endpoint, timeout):
        self.calls.append(endpoint)
        self.timeouts.append(timeout)
        if endpoint == "rate_limit":
            return 0, self.budgets.pop(0) if self.budgets else budget(), ""
        if not self.plan:
            self.unexpected.append(f"{endpoint} (after the plan ran out)")
            return 1, "", "unexpected"
        entry = self.plan.pop(0)
        want, out = entry[0], entry[1]
        status = entry[2] if len(entry) > 2 else 0
        err = entry[3] if len(entry) > 3 else ""
        cost = entry[4] if len(entry) > 4 else 0
        if want != endpoint:
            self.unexpected.append(f"{endpoint} (the plan expected {want})")
            return 1, "", "unexpected"
        self.t += cost
        return status, out, err


class Base(unittest.TestCase):
    def wait(self, world, *args, target=str(RUN)):
        out = io.StringIO()
        with redirect_stdout(out):
            code = ci_wait.main([*args, target], world)
        self.assertEqual(world.unexpected, [], "unexpected requests")
        self.assertEqual(world.plan, [], "planned requests that were not made")
        lines = out.getvalue().splitlines()
        if code != 2:
            self.assertEqual(len(lines), 1, f"one result line: {lines}")
        # Every REST request is preceded by its own rate_limit look.
        rest = [c for c in world.calls if c != "rate_limit"]
        looks = sum(1 for c in world.calls if c == "rate_limit")
        self.assertGreaterEqual(looks, len(rest))
        for i, c in enumerate(world.calls):
            if c != "rate_limit":
                self.assertEqual(world.calls[i - 1], "rate_limit", f"{c} without a budget look")
        return code, (lines[0] if lines else "")


class Verdicts(Base):
    def test_success(self):
        w = FakeWorld([(RUN_EP, run("in_progress")), (RUN_EP, run()), (jobs_ep(), jobs(("a", "success"))),
                       (RUN_EP, run())])
        self.assertEqual(self.wait(w), (0, f"ci-wait: run {RUN} sha {SHA} conclusion success failed -"))
        self.assertEqual(w.sleeps, [300])

    def test_failure_names_jobs(self):
        w = FakeWorld([(RUN_EP, run(conclusion="failure")),
                       (jobs_ep(), jobs(("a", "success"), ("b", "failure"), ("c", "cancelled"), ("d", "skipped"))),
                       (RUN_EP, run(conclusion="failure"))])
        self.assertEqual(self.wait(w), (1, f"ci-wait: run {RUN} sha {SHA} conclusion failure failed b, c (cancelled)"))

    def test_cancelled_is_no_verdict(self):
        w = FakeWorld([(RUN_EP, run(conclusion="cancelled")), (jobs_ep(), jobs()), (RUN_EP, run(conclusion="cancelled"))])
        self.assertEqual(self.wait(w)[0], 3)

    def test_pages(self):
        w = FakeWorld([(RUN_EP, run(conclusion="failure")),
                       (jobs_ep(), jobs(("a", "failure"), total=2)),
                       (jobs_ep(page=2), jobs(("b", "timed_out"), total=2)),
                       (RUN_EP, run(conclusion="failure"))])
        self.assertEqual(self.wait(w)[1], f"ci-wait: run {RUN} sha {SHA} conclusion failure failed a, b (timed_out)")

    def test_truncated_pages_are_unreadable(self):
        w = FakeWorld([(RUN_EP, run()), (jobs_ep(), jobs(("a", "success"), total=2)),
                       (jobs_ep(page=2), jobs(total=2))])
        self.assertEqual(self.wait(w, "--timeout", "300")[0], 3)
        self.assertTrue(any("1 of 2 jobs listed" in n for n in w.notes), w.notes)

    def test_rerun_after_jobs_read(self):
        w = FakeWorld([(RUN_EP, run(conclusion="failure")), (jobs_ep(), jobs(("a", "failure"))),
                       (RUN_EP, run("in_progress", attempt=2)),
                       (RUN_EP, run(attempt=2)), (jobs_ep(attempt=2), jobs(("a", "success"))), (RUN_EP, run(attempt=2))])
        self.assertEqual(self.wait(w), (0, f"ci-wait: run {RUN} sha {SHA} conclusion success failed -"))

    def test_same_attempt_in_progress_confirmation_is_not_success(self):
        # The confirmation disagrees on status only (same attempt): no verdict from the first read.
        w = FakeWorld([(RUN_EP, run()), (jobs_ep(), jobs(("a", "success"))), (RUN_EP, run("in_progress")),
                       (RUN_EP, run("in_progress"))])
        self.assertEqual(self.wait(w, "--timeout", "600"), (3, f"ci-wait: run {RUN} sha {SHA} conclusion timeout failed -"))

    def test_confirmation_must_agree_on_every_field(self):
        for changed in (run(conclusion="failure"), run(sha=OTHER), run(attempt=2)):
            w = FakeWorld([(RUN_EP, run()), (jobs_ep(), jobs(("a", "success"))), (RUN_EP, changed)])
            code, line = self.wait(w, "--timeout", "300")
            self.assertEqual(code, 3, changed)
            self.assertIn("conclusion timeout", line)

    def test_wrong_sha(self):
        listed = f"{R}/runs?per_page=20&head_sha={SHA}"
        w = FakeWorld([(listed, runs((RUN, OTHER, "CI")))])
        self.assertEqual(self.wait(w, target=SHA), (3, f"ci-wait: run {RUN} sha {OTHER} conclusion wrong-sha failed -"))
        w = FakeWorld([(listed, runs((RUN, SHA, "CI"))), (RUN_EP, run(sha=OTHER))])
        self.assertEqual(self.wait(w, target=SHA), (3, f"ci-wait: run {RUN} sha {OTHER} conclusion wrong-sha failed -"))


class Selection(Base):
    def test_appears_later(self):
        ep = f"{R}/runs?per_page=20&head_sha={SHA}"
        w = FakeWorld([(ep, runs()), (ep, runs((9, SHA, "Other"), (RUN, SHA, "CI"))),
                       (RUN_EP, run()), (jobs_ep(), jobs()), (RUN_EP, run())])
        self.assertEqual(self.wait(w, target=SHA)[0], 0)
        self.assertEqual(w.sleeps, [300])

    def test_no_run(self):
        ep = f"{R}/runs?per_page=20&head_sha={SHA}"
        w = FakeWorld([(ep, runs()), (ep, runs())])
        self.assertEqual(self.wait(w, "--appear-timeout", "600", target=SHA),
                         (3, f"ci-wait: run - sha {SHA} conclusion no-run failed -"))

    def test_appear_timeout_never_looks_after_it(self):
        ep = f"{R}/runs?per_page=20&head_sha={SHA}"
        w = FakeWorld([(ep, runs()), (ep, runs())])
        self.assertEqual(self.wait(w, "--appear-timeout", "450", target=SHA)[1].split()[6], "no-run")
        self.assertEqual(w.sleeps, [300, 150])

    def test_branch_and_event_are_encoded(self):
        ep = f"{R}/runs?per_page=20&branch=wip%2Fx&event=pull%20request"
        w = FakeWorld([(ep, runs((RUN, SHA, "CI"))), (RUN_EP, run()), (jobs_ep(), jobs()), (RUN_EP, run())])
        self.assertEqual(self.wait(w, "--event", "pull request", target="wip/x")[0], 0)


class Budget(Base):
    def test_rate_limited_sleeps_until_reset(self):
        w = FakeWorld([(RUN_EP, run()), (jobs_ep(), jobs()), (RUN_EP, run())],
                      budgets=[budget(5, T0 + 1000)])
        self.assertEqual(self.wait(w)[0], 0)
        self.assertEqual(w.sleeps, [1005])

    def test_reset_after_deadline_ends_at_once(self):
        w = FakeWorld([], budgets=[budget(5, T0 + 5000)])
        self.assertEqual(self.wait(w, "--timeout", "600")[1].split()[6], "timeout")
        self.assertEqual(w.sleeps, [])

    def test_reset_already_past_backs_off(self):
        w = FakeWorld([(RUN_EP, run()), (jobs_ep(), jobs()), (RUN_EP, run())], budgets=[budget(5, T0 - 10)])
        self.assertEqual(self.wait(w)[0], 0)
        self.assertEqual(w.sleeps, [300])

    def test_reset_after_deadline_during_jobs_is_failed_unreadable(self):
        w = FakeWorld([(RUN_EP, run())], budgets=[budget(), budget(5, T0 + 5000)])
        self.assertEqual(self.wait(w, "--timeout", "600"),
                         (3, f"ci-wait: run {RUN} sha {SHA} conclusion success failed unreadable"))
        self.assertEqual(w.sleeps, [])


class Unreadable(Base):
    def test_outage_backs_off_and_prints_gh_error(self):
        down = (RUN_EP, "", 1, "HTTP 502: Bad Gateway\n")
        w = FakeWorld([down, down, down, down, (RUN_EP, run()), (jobs_ep(), jobs()), (RUN_EP, run())])
        self.assertEqual(self.wait(w)[0], 0)
        self.assertEqual(w.sleeps, [300, 600, 900, 900])
        self.assertTrue(all("HTTP 502: Bad Gateway" in n for n in w.notes[:4]), w.notes)

    def test_shapes_are_unreadable(self):
        for bad in ("", "not json", "[]", json.dumps({"run_attempt": 1, "status": "done", "head_sha": SHA}),
                    json.dumps({"run_attempt": 1, "status": "completed", "conclusion": "maybe", "head_sha": SHA}),
                    json.dumps({"run_attempt": 0, "status": "queued", "head_sha": SHA}),
                    json.dumps({"run_attempt": True, "status": "queued", "head_sha": SHA}),
                    json.dumps({"run_attempt": 1, "status": "queued", "head_sha": 5})):
            w = FakeWorld([(RUN_EP, bad)])
            self.assertEqual(self.wait(w, "--timeout", "300")[1].split()[6], "timeout", bad)
            self.assertTrue(any("the run gave no readable answer" in n for n in w.notes), (bad, w.notes))
        w = FakeWorld([(RUN_EP, "")])
        self.wait(w, "--timeout", "300")
        self.assertTrue(any("gh exited 0 with no output" in n for n in w.notes), w.notes)
        w = FakeWorld([], budgets=[json.dumps({"resources": None})])
        self.assertEqual(self.wait(w, "--timeout", "300")[0], 3)
        self.assertTrue(any("rate limit: unexpected answer" in n for n in w.notes), w.notes)

    def test_unreadable_jobs_back_off_and_end_failed_unreadable(self):
        down = (jobs_ep(), "", 1, "HTTP 500\n")
        w = FakeWorld([(RUN_EP, run()), down, (RUN_EP, run()), down, (RUN_EP, run()), down])
        self.assertEqual(self.wait(w, "--timeout", "1000"),
                         (3, f"ci-wait: run {RUN} sha {SHA} conclusion success failed unreadable"))
        self.assertEqual(w.sleeps, [300, 600, 100])

    def test_unreadable_confirmation_is_failed_unreadable(self):
        w = FakeWorld([(RUN_EP, run()), (jobs_ep(), jobs()), (RUN_EP, "", 1, "HTTP 500\n")])
        self.assertEqual(self.wait(w, "--timeout", "300")[1], f"ci-wait: run {RUN} sha {SHA} conclusion success failed unreadable")

    def test_outage_until_timeout(self):
        down = (RUN_EP, "", 1, "HTTP 502\n")
        w = FakeWorld([down, down, down])
        self.assertEqual(self.wait(w, "--timeout", "1000")[1].split()[6], "timeout")
        self.assertEqual(w.sleeps, [300, 600, 100])


class Deadline(Base):
    def test_late_success_is_timeout(self):
        # The answer is success, but it arrives after the deadline.
        w = FakeWorld([(RUN_EP, run("in_progress")), (RUN_EP, run(), 0, "", 120)])
        self.assertEqual(self.wait(w, "--timeout", "400"), (3, f"ci-wait: run {RUN} sha {SHA} conclusion timeout failed -"))

    def test_late_confirmation_is_failed_unreadable(self):
        w = FakeWorld([(RUN_EP, run()), (jobs_ep(), jobs()), (RUN_EP, run(), 0, "", 120)])
        self.assertEqual(self.wait(w, "--timeout", "100"),
                         (3, f"ci-wait: run {RUN} sha {SHA} conclusion success failed unreadable"))

    def test_gh_calls_are_bounded_by_the_time_left(self):
        w = FakeWorld([(RUN_EP, run("in_progress")), (RUN_EP, run("in_progress"))])
        self.wait(w, "--timeout", "350")
        self.assertEqual(w.timeouts, [120, 120, 50, 50])

    def test_no_sleep_past_the_deadline(self):
        w = FakeWorld([(RUN_EP, run("queued")), (RUN_EP, run("queued"))])
        self.assertEqual(self.wait(w, "--timeout", "450")[1].split()[6], "timeout")
        self.assertEqual(w.sleeps, [300, 150])


class ShortSha(Base):
    def test_lookup_is_inside_the_deadline(self):
        # The lookup takes longer than the whole wait: no request, no verdict, timeout at the deadline.
        w = FakeWorld([])
        w.git_answer, w.git_cost = SHA, 2
        self.assertEqual(self.wait(w, "--timeout", "1", target="aaaaaaa"),
                         (3, "ci-wait: run - sha - conclusion timeout failed -"))
        self.assertEqual(w.git_timeouts, [1])
        self.assertEqual(w.calls, [])
        self.assertEqual(w.t, 1)
        # A lookup cut off by the deadline established nothing: no claim that the target is a branch.
        self.assertFalse(any("branch" in n for n in w.notes), w.notes)

    def test_lookup_time_counts_against_the_deadline(self):
        ep = f"{R}/runs?per_page=20&head_sha={SHA}"
        w = FakeWorld([(ep, runs()), (ep, runs())])
        w.git_answer, w.git_cost = SHA, 5
        self.assertEqual(self.wait(w, "--timeout", "400", target="aaaaaaa")[1].split()[6], "timeout")
        self.assertEqual(w.git_timeouts, [10])
        self.assertEqual(w.sleeps, [300, 95])

    def test_short_sha_found_and_not_found(self):
        ep = f"{R}/runs?per_page=20&head_sha={SHA}"
        w = FakeWorld([(ep, runs((RUN, SHA, "CI"))), (RUN_EP, run()), (jobs_ep(), jobs()), (RUN_EP, run())])
        w.git_answer = SHA
        self.assertEqual(self.wait(w, target="aaaaaaa")[0], 0)
        w = FakeWorld([(f"{R}/runs?per_page=20&branch=abcdef0", runs((RUN, SHA, "CI"))), (RUN_EP, run()),
                       (jobs_ep(), jobs()), (RUN_EP, run())])
        self.assertEqual(self.wait(w, target="abcdef0")[0], 0)


class Arguments(Base):
    def test_empty_or_blank_target_is_refused(self):
        for target in ("", " ", "\t", "\n", " 77", "wip/x ", "a\x00b", "a\x1bb", "a\x1fb", "a\x7fb"):
            w = FakeWorld([])
            out = io.StringIO()
            with redirect_stdout(out):
                self.assertEqual(ci_wait.main([target], w), 2, repr(target))
            self.assertEqual(w.calls, [], repr(target))
            self.assertEqual(out.getvalue(), "", repr(target))

    def test_unicode_branch_names_are_accepted(self):
        # git check-ref-format accepts these: an emoji with a zero-width joiner, a non-ASCII letter,
        # and a no-break space (only ASCII space and ASCII controls are refused).
        import urllib.parse
        for branch in ("wip/\U0001F469\u200D\U0001F4BB", "wip/\u00f1and\u00fa", "wip/a\u00a0b"):
            ep = f"{R}/runs?per_page=20&branch={urllib.parse.quote(branch, safe='')}"
            w = FakeWorld([(ep, runs((RUN, SHA, "CI"))), (RUN_EP, run()), (jobs_ep(), jobs()), (RUN_EP, run())])
            self.assertEqual(self.wait(w, target=branch), (0, f"ci-wait: run {RUN} sha {SHA} conclusion success failed -"),
                             repr(branch))

    def test_usage(self):
        for args in (["--interval", "60"], ["--interval", "0300"], ["--timeout", "x"], ["--repo", "bad"],
                     ["--bogus"], ["1", "2"], []):
            w = FakeWorld([])
            out = io.StringIO()
            with redirect_stdout(out):
                self.assertEqual(ci_wait.main(args if args in ([], ["1", "2"]) else [*args, "1"], w), 2, args)
            self.assertEqual(w.calls, [], args)
            self.assertEqual(out.getvalue(), "", args)


HOLDER = """
import fcntl, os, sys, time
fd = os.open(sys.argv[1], os.O_RDWR | os.O_CREAT, 0o600)
fcntl.flock(fd, fcntl.LOCK_EX)
print("held", flush=True)
time.sleep(600)
"""


class Locks(Base):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory(prefix="ci-wait-locks-")
        self.addCleanup(scratch.cleanup)
        self.dir = scratch.name
        os.chmod(self.dir, 0o700)
        self.path = ci_wait.lock_path(self.dir, "lambdaclass/concrete", RUN)

    def hold(self):
        holder = subprocess.Popen([sys.executable, "-I", "-c", HOLDER, self.path], stdout=subprocess.PIPE, text=True)
        self.addCleanup(lambda: (holder.poll() is None and holder.kill(), holder.wait(), holder.stdout.close()))
        self.assertEqual(holder.stdout.readline().strip(), "held")
        return holder

    def test_lock_held_to_the_deadline(self):
        self.hold()
        w = FakeWorld([], lock_dir=self.dir)
        self.assertEqual(self.wait(w, "--timeout", "35")[1].split()[6], "timeout")
        self.assertEqual(w.calls, [])
        self.assertEqual(w.sleeps, [10, 10, 10, 5])

    def test_two_waiters_holder_dies_exactly_one_polls(self):
        holder = self.hold()
        shared = {"in_flight": 0, "max": 0, "log": []}
        guard = threading.Lock()

        class Contender(FakeWorld):
            def gh(self, endpoint, timeout):
                with guard:
                    shared["in_flight"] += 1
                    shared["max"] = max(shared["max"], shared["in_flight"])
                    shared["log"].append(threading.current_thread().name)
                time.sleep(0.02)  # widen the window in which a second poller would overlap
                try:
                    return super().gh(endpoint, timeout)
                finally:
                    with guard:
                        shared["in_flight"] -= 1

        plan = [(RUN_EP, run("in_progress")), (RUN_EP, run()), (jobs_ep(), jobs()), (RUN_EP, run())]
        worlds = [Contender(list(plan), lock_dir=self.dir, real_pause=0.005) for _ in range(2)]
        results = [None, None]

        def go(i):
            results[i] = ci_wait.main([str(RUN)], worlds[i])

        threads = [threading.Thread(target=go, args=(i,), name=f"waiter{i}") for i in range(2)]
        for t in threads:
            t.start()
        end = time.monotonic() + 30
        while min(w.lock_polls for w in worlds) < 3 and time.monotonic() < end:
            time.sleep(0.01)
        self.assertGreaterEqual(min(w.lock_polls for w in worlds), 3, "both waiters wait on the lock")
        self.assertEqual(shared["log"], [], "no request while the holder lives")
        holder.send_signal(signal.SIGKILL)
        holder.wait()
        for t in threads:
            t.join(60)
            self.assertFalse(t.is_alive())
        self.assertEqual(results, [0, 0])
        self.assertEqual(shared["max"], 1, "two waiters polled at once")
        switches = sum(1 for a, b in zip(shared["log"], shared["log"][1:]) if a != b)
        self.assertEqual(switches, 1, f"one waiter polled, then the other: {shared['log']}")
        for w in worlds:
            self.assertEqual(w.unexpected, [])

    def test_lock_dir_open_to_others_is_refused(self):
        os.chmod(self.dir, 0o755)
        w = FakeWorld([], lock_dir=self.dir)
        out = io.StringIO()
        with redirect_stdout(out):
            self.assertEqual(ci_wait.main([str(RUN)], w), 2)
        self.assertEqual(w.calls, [])


class RealWorld(unittest.TestCase):
    """The real gh call and the script as a process, against a fake gh on PATH."""

    def setUp(self):
        scratch = tempfile.TemporaryDirectory(prefix="ci-wait-real-")
        self.addCleanup(scratch.cleanup)
        self.dir = scratch.name
        self.env = dict(os.environ, PATH=f"{self.dir}:{os.environ['PATH']}", CI_WAIT_LOCK_DIR=f"{self.dir}/locks")

    def fake_gh(self, body):
        path = os.path.join(self.dir, "gh")
        with open(path, "w") as f:
            f.write("#!/usr/bin/env bash\n" + body + "\n")
        os.chmod(path, 0o755)

    def test_a_slow_gh_is_killed_at_its_time_limit(self):
        self.fake_gh("sleep 30")
        old = os.environ["PATH"]
        os.environ["PATH"] = self.env["PATH"]
        try:
            start = time.monotonic()
            status, out, err = ci_wait.World().gh("rate_limit", 0.5)
        finally:
            os.environ["PATH"] = old
        self.assertLess(time.monotonic() - start, 10)
        self.assertEqual((status, out), (1, ""))
        self.assertIn("took longer", err)

    def test_the_script_ends_at_its_deadline(self):
        self.fake_gh('echo "gh $*" >> "$(dirname "$0")/calls"; exit 1')
        done = subprocess.run([sys.executable, "-I", WAITER_PATH, "--timeout", "0", str(RUN)], env=self.env,
                              capture_output=True, text=True, timeout=60)
        self.assertEqual((done.returncode, done.stdout), (3, f"ci-wait: run {RUN} sha - conclusion timeout failed -\n"))
        self.assertFalse(os.path.exists(os.path.join(self.dir, "calls")))

    def test_a_slow_git_lookup_ends_at_the_deadline(self):
        # Codex's probe: --timeout 1 and a 2 s short-SHA lookup must end at about 1 s, with no verdict.
        git = os.path.join(self.dir, "git")
        with open(git, "w") as f:
            f.write("#!/usr/bin/env bash\nsleep 2\necho " + SHA + "\n")
        os.chmod(git, 0o755)
        self.fake_gh('echo "gh $*" >> "$(dirname "$0")/calls"; exit 1')
        start = time.monotonic()
        done = subprocess.run([sys.executable, "-I", WAITER_PATH, "--timeout", "1", "aaaaaaa"], env=self.env,
                              capture_output=True, text=True, timeout=60)
        took = time.monotonic() - start
        self.assertEqual((done.returncode, done.stdout), (3, "ci-wait: run - sha - conclusion timeout failed -\n"))
        self.assertLess(took, 1.9)
        self.assertFalse(os.path.exists(os.path.join(self.dir, "calls")))

    def test_the_script_reads_a_run(self):
        answers = {"rate_limit": budget(), RUN_EP: run(conclusion="failure"), jobs_ep(): jobs(("a", "failure"))}
        cases = "\n".join(f"  '{ep}') cat <<'EOF'\n{out}\nEOF\n  ;;" for ep, out in answers.items())
        self.fake_gh(f'[ "$1" = api ] || exit 2\ncase "$2" in\n{cases}\n  *) echo "HTTP 404" >&2; exit 1 ;;\nesac')
        done = subprocess.run([sys.executable, "-I", WAITER_PATH, str(RUN)], env=self.env,
                              capture_output=True, text=True, timeout=60)
        self.assertEqual((done.returncode, done.stdout), (1, f"ci-wait: run {RUN} sha {SHA} conclusion failure failed a\n"))


if __name__ == "__main__":
    result = unittest.main(argv=[sys.argv[0]], verbosity=2, exit=False).result
    LOCKS.cleanup()
    sys.exit(0 if result.wasSuccessful() else 1)
