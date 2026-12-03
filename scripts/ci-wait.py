#!/usr/bin/env python3
"""Wait for one GitHub Actions run and print its result, without spending the shared API budget.

    python3 -I scripts/ci-wait.py [options] <run-id | commit SHA | branch>

    --repo OWNER/NAME     repository (lambdaclass/concrete)
    --workflow NAME       workflow whose runs a SHA or branch selects (CI)
    --event EVENT         only runs of this event, for a SHA or branch (any)
    --interval SECONDS    seconds between polls; 300 or more (300)
    --timeout SECONDS     the whole wait, from start to verdict (21600)
    --appear-timeout S    give up when no run exists for the SHA or branch (1800, at most --timeout)

A SHA or branch selects the newest matching run once; the wait then follows that run id. A short
SHA is expanded with git in the current directory.

Why (2026-12-02, ISS-0141): `gh run watch` polls every 3 s. A few watchers spent the 5000-request
hourly budget, every later gh call failed, and a watcher that read the empty answers as "still
pending" missed a finished run for five hours. So this waiter:
  * makes only explicit REST requests (`gh api`, no --paginate), one per poll, and asks
    `gh api rate_limit` (free of charge) before each; with fewer than 20 requests left it sleeps
    until the reset;
  * keeps one monotonic deadline, from the start. Every gh call is bounded by the time left (and
    by 120 s), no sleep runs past the deadline, and an answer that arrives after it is never a
    verdict;
  * accepts an answer only in its expected shape (a known status, a 40-hex head SHA, a known
    conclusion). Anything else is unreadable, never pending and never success: it prints gh's
    error and backs off (the interval, then doubled per unreadable answer in a row, at most 15
    minutes);
  * reads the jobs of the exact attempt whose conclusion it read, one request per page of 100,
    then reads the run again and gives a verdict only if attempt, head SHA, status and conclusion
    are all unchanged; otherwise (a rerun, say) it keeps waiting;
  * lets one waiter per run poll on a machine: others wait on an flock(2) lock, without API calls.
    The kernel releases the lock when its holder exits or is killed, so there is no stale lock.
It replaces `train.sh watch`, retired with legacy/scripts/land/train.sh.

Progress goes to stderr. Stdout gets exactly one line:
  ci-wait: run <id> sha <sha> conclusion <conclusion> failed <job>, <job>   (or "failed -")
Exit status: 0 success; 1 failure, timed_out or startup_failure; 2 usage error; 3 no verdict:
cancelled, skipped, neutral, stale or action_required, and also no-run, timeout, wrong-sha, and any
conclusion whose job list or confirmation could not be read ("failed unreadable").
"""

import fcntl
import json
import os
import re
import stat
import subprocess
import sys
import time
import urllib.parse

MIN_INTERVAL = 300  # the polling floor: never more often than every 5 minutes
RESERVE = 20  # requests left at which the waiter sleeps until the budget resets
BACKOFF_CAP = 900  # the longest pause after unreadable answers in a row (15 minutes)
LOCK_POLL = 10  # seconds between looks at another waiter's lock (local, no API)
GH_CALL_LIMIT = 120  # seconds one gh request may take
GIT_CALL_LIMIT = 10

STATUSES = {"requested", "queued", "pending", "waiting", "in_progress", "completed"}
CONCLUSIONS = {"success", "failure", "neutral", "cancelled", "skipped", "timed_out",
               "action_required", "stale", "startup_failure"}
EXIT = {"success": 0, "failure": 1, "timed_out": 1, "startup_failure": 1}  # anything else: 3
SHA_RE = re.compile(r"[0-9a-f]{40}")
SHORT_SHA_RE = re.compile(r"[0-9a-f]{7,39}")
COUNT_RE = re.compile(r"0|[1-9][0-9]*")  # no leading zero, so "0300" is refused, not read as 300
REPO_RE = re.compile(r"[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+")

# The three outcomes of one request, and the end of the wait (with its line and exit status).
READABLE, UNREADABLE, DEADLINE = "readable", "unreadable", "deadline"
DONE = "done"


class Usage(Exception):
    pass


class Shape(Exception):
    """An answer that is not in its expected shape."""


# --- the outside world (replaced by fakes in scripts/checks/lib/ci_wait_test.py) -------------------
class World:
    def clock(self):  # seconds, monotonic: the deadline
        return time.monotonic()

    def wall(self):  # seconds since the epoch: GitHub's rate-limit reset
        return time.time()

    def sleep(self, seconds):
        time.sleep(seconds)

    def note(self, text):
        print(f"ci-wait: {text}", file=sys.stderr, flush=True)

    def gh(self, endpoint, timeout):
        """`gh api ENDPOINT`: (exit status, stdout, stderr). A call over its time limit is killed."""
        try:
            done = subprocess.run(["gh", "api", endpoint], capture_output=True, text=True,
                                  timeout=timeout, stdin=subprocess.DEVNULL)
        except subprocess.TimeoutExpired:
            return 1, "", f"gh api took longer than {timeout:.0f}s"
        except OSError as error:
            return 1, "", f"gh could not run: {error}"
        return done.returncode, done.stdout, done.stderr

    def git_commit(self, rev, timeout):
        """The full SHA of commit REV in the current directory, or None. A lookup over its time
        limit is killed."""
        try:
            done = subprocess.run(["git", "rev-parse", "--verify", "--quiet", f"{rev}^{{commit}}"],
                                  capture_output=True, text=True, timeout=timeout,
                                  stdin=subprocess.DEVNULL)
        except (OSError, subprocess.TimeoutExpired):
            return None
        sha = done.stdout.strip()
        return sha if done.returncode == 0 and SHA_RE.fullmatch(sha) else None

    def lock_dir(self):
        # One directory per user, the same from every shell (TMPDIR and XDG_RUNTIME_DIR differ
        # between login, non-login and nix shells, which would split the waiters).
        return os.environ.get("CI_WAIT_LOCK_DIR") or f"/tmp/ci-wait-{os.getuid()}"


# --- answer shapes ---------------------------------------------------------------------------------
def need(ok):
    if not ok:
        raise Shape


def is_count(x, least=0):
    return type(x) is int and x >= least


def parse_budget(d):
    need(isinstance(d, dict))
    resources = d.get("resources")
    need(isinstance(resources, dict))
    core = resources.get("core")
    need(isinstance(core, dict) and is_count(core.get("remaining")) and is_count(core.get("reset")))
    return core["remaining"], core["reset"]


def parse_runs(d, workflow):
    """The newest run of WORKFLOW in a run list, as (id, head SHA), or None."""
    need(isinstance(d, dict) and isinstance(d.get("workflow_runs"), list))
    runs = d["workflow_runs"]
    for r in runs:
        need(isinstance(r, dict) and is_count(r.get("id"), 1) and isinstance(r.get("head_sha"), str)
             and SHA_RE.fullmatch(r["head_sha"]))
    runs = [r for r in runs if r.get("name") == workflow]
    return (runs[0]["id"], runs[0]["head_sha"]) if runs else None


def parse_run(d):
    """(attempt, head SHA, status, conclusion); the conclusion is None until the run completed."""
    need(isinstance(d, dict) and is_count(d.get("run_attempt"), 1) and d.get("status") in STATUSES
         and isinstance(d.get("head_sha"), str) and SHA_RE.fullmatch(d["head_sha"]))
    status, conclusion = d["status"], d.get("conclusion")
    if status == "completed":
        need(conclusion in CONCLUSIONS)
    else:
        need(conclusion is None or conclusion in CONCLUSIONS)
        conclusion = None
    return d["run_attempt"], d["head_sha"], status, conclusion


def parse_jobs(d):
    """(jobs in this page, total jobs, names of jobs that did not succeed or skip)."""
    need(isinstance(d, dict) and is_count(d.get("total_count")) and isinstance(d.get("jobs"), list))
    failed = []
    for j in d["jobs"]:
        need(isinstance(j, dict) and isinstance(j.get("name"), str) and j["name"]
             and j.get("conclusion") in CONCLUSIONS)
        if j["conclusion"] not in ("success", "skipped"):
            failed.append(j["name"] if j["conclusion"] == "failure" else f"{j['name']} ({j['conclusion']})")
    return len(d["jobs"]), d["total_count"], failed


# --- arguments -------------------------------------------------------------------------------------
def parse_args(argv):
    opts = {"--repo": "lambdaclass/concrete", "--workflow": "CI", "--event": "",
            "--interval": "300", "--timeout": "21600", "--appear-timeout": "1800"}
    target = None
    args = list(argv)
    while args:
        arg = args.pop(0)
        if arg in opts:
            if not args:
                raise Usage(f"{arg} needs a value")
            opts[arg] = args.pop(0)
        elif arg.startswith("-"):
            raise Usage(f"unknown option {arg}")
        elif target is not None:
            raise Usage("one run id, SHA or branch")
        else:
            target = arg
    if target is None:
        raise Usage("missing run id, SHA or branch")
    if not target or any(c == " " or ord(c) < 0x20 or ord(c) == 0x7F for c in target):
        # An empty target would select runs with no filter at all. Git refs never hold an ASCII
        # space or ASCII control character (git check-ref-format), so such a target can only be a
        # mistake; any other character, Unicode included, may be part of a branch name.
        raise Usage(f"not a run id, SHA or branch: {target!r}")
    for name in ("--interval", "--timeout", "--appear-timeout"):
        if not COUNT_RE.fullmatch(opts[name]):
            raise Usage(f"not a number of seconds: {opts[name]}")
    interval = int(opts["--interval"])
    if interval < MIN_INTERVAL:
        raise Usage(f"--interval {interval} polls more often than every {MIN_INTERVAL}s")
    if not REPO_RE.fullmatch(opts["--repo"]):
        raise Usage(f"not OWNER/NAME: {opts['--repo']}")
    return dict(target=target, repo=opts["--repo"], workflow=opts["--workflow"],
                event=opts["--event"], interval=interval, timeout=int(opts["--timeout"]),
                appear_timeout=int(opts["--appear-timeout"]))


def lock_path(lock_dir, repo, run_id):
    return os.path.join(lock_dir, f"{repo.replace('/', '_')}-{run_id}.lock")


# --- the waiter ------------------------------------------------------------------------------------
class Waiter:
    def __init__(self, world, opts):
        self.w = world
        self.o = opts
        self.deadline = world.clock() + opts["timeout"]
        self.appear_deadline = min(world.clock() + opts["appear_timeout"], self.deadline)
        self.fails = 0  # unreadable answers in a row
        self.delay = opts["interval"]  # the next pause
        self.lock_fd = None

    def left(self, until=None):
        return (self.deadline if until is None else until) - self.w.clock()

    def pause(self, seconds, until=None):
        """Sleeps SECONDS; True if it slept all of them before UNTIL (the deadline by default).
        If UNTIL comes first it sleeps until UNTIL and returns False: the next request could not
        start in time, so the caller ends the wait."""
        rest = self.left(until)
        if rest <= 0:
            return False
        if seconds >= rest:
            self.w.sleep(rest)
            return False
        self.w.sleep(seconds)
        return self.left(until) > 0

    def readable(self):
        self.fails = 0
        self.delay = self.o["interval"]

    def unreadable(self, what, error):
        cap = max(BACKOFF_CAP, self.o["interval"])
        self.fails += 1
        if self.fails > 1:
            self.delay = min(self.delay * 2, cap)
        self.w.note(f"{what} gave no readable answer ({self.fails} in a row): {error}; "
                    f"next try in {self.delay}s")

    def gh(self, endpoint):
        """One `gh api` call bounded by the time left: (READABLE, json) | (UNREADABLE, error) |
        (DEADLINE, None). An answer that arrives at or after the deadline is DEADLINE."""
        rest = self.left()
        if rest <= 0:
            return DEADLINE, None
        status, out, err = self.w.gh(endpoint, min(GH_CALL_LIMIT, rest))
        if self.left() <= 0:
            return DEADLINE, None
        lines = [line for line in (err or "").splitlines() if line.strip()]
        if status != 0 or not out.strip():
            return UNREADABLE, lines[-1] if lines else f"gh exited {status} with no output"
        try:
            return READABLE, json.loads(out)
        except ValueError:
            return UNREADABLE, f"not JSON: {out[:120]!r}"

    def request(self, endpoint, parse):
        """One REST request once the budget allows it, its answer checked by PARSE."""
        while True:
            state, answer = self.gh("rate_limit")
            if state != READABLE:
                return state, answer and f"rate limit: {answer}"
            try:
                remaining, reset = parse_budget(answer)
            except Shape:
                return UNREADABLE, "rate limit: unexpected answer"
            if remaining >= RESERVE:
                break
            wait = reset - self.w.wall() + 5
            if wait <= 5:  # a reset already past: GitHub has not rolled over yet; back off
                return UNREADABLE, f"rate limit spent ({remaining} left) with its reset already past"
            if wait >= self.left():
                self.w.note(f"rate limited: the budget resets in {wait:.0f}s, after the deadline")
                return DEADLINE, None
            self.w.note(f"rate limited: {remaining} requests left; sleeping {wait:.0f}s until the reset")
            if not self.pause(wait):
                return DEADLINE, None
        state, answer = self.gh(endpoint)
        if state != READABLE:
            return state, answer
        try:
            return READABLE, parse(answer)
        except Shape:
            return UNREADABLE, f"unexpected answer: {json.dumps(answer)[:120]}"

    # --- the steps ---
    def select(self):
        """The run a SHA or branch names: (READABLE, (id, sha)) or (DONE, (line, exit status))."""
        o = self.o
        query = {"per_page": "20"}
        if o["sha"]:
            query["head_sha"] = o["sha"]
        if o["branch"]:
            query["branch"] = o["branch"]
        if o["event"]:
            query["event"] = o["event"]
        endpoint = f"repos/{o['repo']}/actions/runs?" + urllib.parse.urlencode(query, quote_via=urllib.parse.quote, safe="")
        sha = o["sha"] or "-"
        while True:
            state, found = self.request(endpoint, lambda d: parse_runs(d, o["workflow"]))
            if state == DEADLINE:
                return self.result("-", sha, "timeout")
            if state == UNREADABLE:
                self.unreadable("the run list", found)
            elif found:
                self.readable()
                run_id, run_sha = found
                if o["sha"] and run_sha != o["sha"]:
                    return self.result(run_id, run_sha, "wrong-sha")
                self.w.note(f"following run {run_id} ({run_sha}): https://github.com/{o['repo']}/actions/runs/{run_id}")
                return READABLE, found
            else:
                self.readable()
                if self.left(self.appear_deadline) <= 0:
                    return self.result("-", sha, "no-run")
                self.w.note(f"no {o['workflow']} run for {o['target']} yet; next look in {self.delay}s")
                if not self.pause(self.delay, self.appear_deadline):
                    return self.result("-", sha, "no-run" if self.left() > 0 else "timeout")
                continue
            if not self.pause(self.delay):
                return self.result("-", sha, "timeout")

    def lock(self, run_id):
        """Waits, without API calls, until no other waiter on this machine follows RUN_ID."""
        directory = self.w.lock_dir()
        try:
            os.mkdir(directory, 0o700)
        except FileExistsError:
            pass
        info = os.lstat(directory)
        if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid() or info.st_mode & 0o077:
            raise Usage(f"{directory} must be a directory of this user, closed to others")
        fd = os.open(lock_path(directory, self.o["repo"], run_id),
                     os.O_RDWR | os.O_CREAT | os.O_NOFOLLOW | os.O_CLOEXEC, 0o600)
        announced = False
        while True:
            try:
                fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
                self.lock_fd = fd  # held until this process exits
                return True
            except BlockingIOError:
                pass
            if not announced:
                self.w.note(f"another ci-wait already follows run {run_id}; waiting for it, without API calls")
                announced = True
            if not self.pause(LOCK_POLL):
                os.close(fd)
                return False

    def jobs(self, run_id, attempt):
        """The failed jobs of exactly this attempt, one request per page."""
        failed, seen, page = [], 0, 1
        while True:
            endpoint = f"repos/{self.o['repo']}/actions/runs/{run_id}/attempts/{attempt}/jobs?per_page=100&page={page}"
            state, answer = self.request(endpoint, parse_jobs)
            if state != READABLE:
                return state, answer
            in_page, total, page_failed = answer
            failed += page_failed
            seen += in_page
            if seen >= total:
                return READABLE, failed
            if in_page == 0:
                return UNREADABLE, f"{seen} of {total} jobs listed"
            page += 1

    def follow(self, run_id, run_sha):
        """Waits for the run's verdict. A conclusion is final only when its jobs were read and a
        second read of the run agrees on attempt, head SHA, status and conclusion."""
        o = self.o
        endpoint = f"repos/{o['repo']}/actions/runs/{run_id}"
        unread = None  # a conclusion whose job list or confirmation could not be read yet
        while True:
            state, run = self.request(endpoint, parse_run)
            if state == DEADLINE:
                return self.no_verdict(run_id, run_sha, unread)
            if state == UNREADABLE:
                self.unreadable("the run", run)
            else:
                attempt, run_sha, status, conclusion = run
                if o["sha"] and run_sha != o["sha"]:
                    return self.result(run_id, run_sha, "wrong-sha")
                if status != "completed":
                    unread = None
                    self.readable()
                    self.w.note(f"run {run_id} attempt {attempt} ({run_sha}): {status}; next look in {self.delay}s")
                else:
                    state, failed = self.jobs(run_id, attempt)
                    what, error = f"the jobs of attempt {attempt}", failed
                    if state == READABLE:
                        state, again = self.request(endpoint, parse_run)
                        what, error = f"the confirmation of attempt {attempt}", again
                    if state == DEADLINE:
                        return self.no_verdict(run_id, run_sha, conclusion)
                    if state == UNREADABLE:
                        unread = conclusion
                        self.unreadable(what, error)
                    elif again == run:
                        self.readable()
                        return self.result(run_id, run_sha, conclusion, failed)
                    else:
                        unread = None
                        self.readable()
                        self.w.note(f"run {run_id} changed after its jobs were read (attempt {again[0]}, "
                                    f"{again[2]}, {again[3] or '-'}); next look in {self.delay}s")
            if not self.pause(self.delay):
                return self.no_verdict(run_id, run_sha, unread)

    def no_verdict(self, run_id, run_sha, unread):
        if unread:
            return self.result(run_id, run_sha, unread, unreadable=True)
        return self.result(run_id, run_sha, "timeout")

    def result(self, run_id, sha, conclusion, failed=(), unreadable=False):
        jobs = "unreadable" if unreadable else (", ".join(failed) or "-")
        code = 3 if unreadable else EXIT.get(conclusion, 3)
        return DONE, (f"ci-wait: run {run_id} sha {sha or '-'} conclusion {conclusion} failed {jobs}", code)

    def resolve(self):
        """A full SHA first (40 digits is never a run id), then a run id, then a short SHA, then a
        branch. The git lookup for a short SHA is bounded by the time left; None when the deadline
        passed during it."""
        o, target = self.o, self.o["target"]
        o.update(run_id=None, sha="", branch="")
        if SHA_RE.fullmatch(target):
            o["sha"] = target
        elif COUNT_RE.fullmatch(target):
            o["run_id"] = int(target)
        elif SHORT_SHA_RE.fullmatch(target):
            rest = self.left()
            if rest <= 0:
                return None
            sha = self.w.git_commit(target, min(GIT_CALL_LIMIT, rest))
            if self.left() <= 0:
                return None
            if sha:
                self.w.note(f"{target} is commit {sha}")
                o["sha"] = sha
            else:
                self.w.note(f"{target} is not a commit here; treating it as a branch name")
                o["branch"] = target
        else:
            o["branch"] = target
        return True

    def run(self):
        o = self.o
        if not self.resolve():
            return self.result("-", "-", "timeout")[1]
        run_id = o["run_id"]
        run_sha = o["sha"] or "-"
        if run_id is None:
            state, found = self.select()
            if state == DONE:
                return found
            run_id, run_sha = found
        if not self.lock(run_id):
            return self.result(run_id, run_sha, "timeout")[1]
        try:
            return self.follow(run_id, run_sha)[1]
        finally:
            os.close(self.lock_fd)  # releases the lock


def main(argv, world=None):
    world = world or World()
    try:
        opts = parse_args(argv)
        line, code = Waiter(world, opts).run()
    except Usage as error:
        world.note(str(error))
        world.note("usage: python3 -I scripts/ci-wait.py [options] <run-id | commit SHA | branch>")
        return 2
    print(line, flush=True)
    return code


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
