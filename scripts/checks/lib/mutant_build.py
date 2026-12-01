"""Build variants of the built workspace in which some module sources change, all variants of a
run in one bounded pool.

Lean resolves every module under the first `LEAN_PATH` entry that holds its root package's
directory (`Concrete/`, `ConcreteSpec/`, ...), and it never checks that an imported `.olean` was
built against the `.olean` files it now finds. So a variant directory placed first on `LEAN_PATH`
must hold, for every workspace module that the run loads, whatever library it belongs to: the
changed module rebuilt, every module that imports one of those (transitively) rebuilt after it,
and every other module linked to the built workspace. A dependent that is linked instead keeps
the code it was built with against the old definitions, and the run observes a library that never
existed.

The import graph is Lean's (scripts/checks/lib/module_graph.lean reads it from the `.olean`
files), never a hand-written module or package list: it covers every module built in this
workspace's `.lake/build/lib/lean`. `Variant.problems` re-reads the variant's own graph to find a
module that is missing, rebuilt without cause, or linked although it imports a rebuilt one.

Each module compiles with the options Lake gives it: the package's `leanOptions` and those of the
library (or executable) that owns it, read from lakefile.toml (`lean_options`); a lakefile field
that could change a module's command line and is not modelled here stops the run. Every Lean
process runs with `-j LEAN_NUM_THREADS` and `-M LEAN_MEMORY_MB` (`LEAN_LIMITS`).

`build_variants` compiles every (variant, module) task of a run in one ready-queue pool of `jobs`
workers, earlier variants first, and runs each variant's observation as soon as its own modules
are built; the variant's directory is removed once it is observed. The default `jobs` is
`cpu_count // LEAN_NUM_THREADS`, capped by the memory available to this process (the host's, or
its cgroup's when that is lower) divided by `LEAN_MEMORY_MB`; CONCRETE_MUTANT_JOBS overrides it.

A compile failure cancels only its own variant's later tasks. The failure a variant reports is the
first failing module in that variant's build order: every module before it is still built, so the
report does not depend on scheduling. Whether a failure is a harness error or the expected
observation is the caller's decision, made per variant (`Variant.failure`); `Variant.require_built`
is the harness-error case. A harness error exits with status 2 (`harness_main`).
"""

from concurrent.futures import FIRST_COMPLETED, ThreadPoolExecutor, wait
import heapq
import json
import os
from pathlib import Path
import platform
import shutil
import subprocess
import sys
import tempfile
import threading
import time
import tomllib

ROOT = Path(__file__).resolve().parents[3]
GRAPH = Path(__file__).with_name("module_graph.lean")
WORKSPACE_LIBRARY = ROOT / ".lake/build/lib/lean"
LAKEFILE = ROOT / "lakefile.toml"

# The memory budget of one Lean process (megabytes). The largest peak of the current mutants'
# builds and observations is 1.31 GB (ConcreteSpec modules of the refusal leg, -j 1); every variant
# reports its peak.
LEAN_MEMORY_MB = 2048
LEAN_THREADS = os.environ.get("LEAN_NUM_THREADS", "1")
LEAN_LIMITS = ["-j", LEAN_THREADS, "-M", str(LEAN_MEMORY_MB)]


class HarnessError(Exception):
    """The run cannot observe what it was asked to: never a verdict."""


def harness_main(main):
    """Run `main`; a harness error prints its cause and exits 2."""
    try:
        main()
    except HarnessError as error:
        print(f"harness error: {error}", file=sys.stderr, flush=True)
        sys.exit(2)


# Lakefile fields this module models. Any other field could change a module's command line.
PACKAGE_FIELDS = {"name", "version", "defaultTargets", "require", "leanOptions", "lean_lib", "lean_exe"}
LIBRARY_FIELDS = {"name", "roots", "globs", "leanOptions"}
EXECUTABLE_FIELDS = {"name", "root", "needs", "leanOptions"}


def _flags(options, where):
    flags = {}
    for key, value in options.items():
        if isinstance(value, bool):
            flags[key] = "true" if value else "false"
        elif isinstance(value, (int, str)):
            flags[key] = str(value)
        else:
            raise HarnessError(f"{LAKEFILE}: {where} option {key} = {value!r} is not modelled")
    return flags


def _targets():
    """[(owner, roots, globs, {option: value})] in Lake's lookup order: libraries, then executables."""
    config = tomllib.loads(LAKEFILE.read_text(encoding="utf-8"))
    unknown = config.keys() - PACKAGE_FIELDS
    if unknown:
        raise HarnessError(f"{LAKEFILE}: package fields {sorted(unknown)} are not modelled by mutant_build")
    package = _flags(config.get("leanOptions", {}), "package")
    targets = []
    for kind, fields, entries in (("lean_lib", LIBRARY_FIELDS, config.get("lean_lib", [])),
                                  ("lean_exe", EXECUTABLE_FIELDS, config.get("lean_exe", []))):
        for entry in entries:
            unknown = entry.keys() - fields
            if unknown:
                raise HarnessError(f"{LAKEFILE}: {kind} {entry.get('name')} fields {sorted(unknown)} "
                                   "are not modelled by mutant_build")
            if kind == "lean_lib":
                roots = entry.get("roots", [entry["name"]])
                globs = entry.get("globs", roots)
            else:
                roots = []
                globs = [entry.get("root", entry["name"])]
            options = dict(package)
            options.update(_flags(entry.get("leanOptions", {}), entry["name"]))
            targets.append((entry["name"], roots, globs, options))
    return targets


def _prefix(root, module):
    return module == root or module.startswith(root + ".")


def _glob(glob, module):
    if glob.endswith(".+"):
        return module.startswith(glob[:-2] + ".")
    if glob.endswith(".*"):
        return _prefix(glob[:-2], module)
    return module == glob


def lean_options(module):
    """The `-D` options Lake compiles `module` with: its package's `leanOptions` overridden by those
    of the first library whose roots or globs claim it (Lake's `isLocalModule`), else of the
    executable whose root it is."""
    for _, roots, globs, options in _targets():
        if any(_prefix(root, module) for root in roots) or any(_glob(glob, module) for glob in globs):
            return [f"-D{key}={value}" for key, value in sorted(options.items())]
    raise HarnessError(f"{module} belongs to no library or executable of {LAKEFILE}")


def workspace_library(env):
    """The `LEAN_PATH` entry of `env` that is this workspace's build library, spelled as Lean
    will report the `.olean` files found under it."""
    entries = [entry for entry in env["LEAN_PATH"].split(os.pathsep)
               if entry and Path(entry).resolve() == WORKSPACE_LIBRARY]
    if not entries:
        raise HarnessError(f"LEAN_PATH does not name the workspace library {WORKSPACE_LIBRARY}; "
                           "run under `lake env`")
    return entries[0]


def module_graph(roots, env=None, libraries=None):
    """{module: (olean path, [direct imports])} for the workspace modules reached from `roots`
    (module names or `.lean` files), as Lean resolves them under `env`'s LEAN_PATH (by default
    the process environment). `libraries` are the directories whose `.olean` files count as the
    workspace's; by default the workspace library alone."""
    env = os.environ if env is None else env
    libraries = [workspace_library(env)] if libraries is None else libraries
    result = subprocess.run(["lean", "--run", GRAPH, os.pathsep.join(map(str, libraries)), *map(str, roots)],
                            env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    if result.returncode != 0:
        raise HarnessError(f"module_graph failed (exit {result.returncode})\n{result.stderr}")
    graph = {}
    for line in result.stdout.splitlines():
        module, olean, imports = line.split("\t")
        graph[module] = (Path(olean), imports.split())
    if not graph:
        raise HarnessError(f"no workspace module is reached from {' '.join(map(str, roots))}")
    return graph


def dependents(graph, changed):
    """`changed` and every module of `graph` that imports one of them, transitively, in an order
    that builds each module after its imports (deterministic: it depends on the graph alone)."""
    users = {module: set() for module in graph}
    for module, (_, imports) in graph.items():
        for imported in imports:
            if imported in users:
                users[imported].add(module)
    reached, pending = set(changed), list(changed)
    while pending:
        for user in users[pending.pop()]:
            if user not in reached:
                reached.add(user)
                pending.append(user)
    order, done = [], set()

    def place(module):
        if module in done:
            return
        done.add(module)
        for imported in graph[module][1]:
            if imported in reached:
                place(imported)
        order.append(module)

    for module in sorted(reached):
        place(module)
    return order


def source_path(module):
    return Path(*module.split(".")).with_suffix(".lean")


_processes, _processes_lock, _stopping = set(), threading.Lock(), threading.Event()


def run_measured(command, env):
    """Run `command`; return (exit status, combined output, peak resident set in MB). A pool that
    stops kills every command still running here."""
    with tempfile.TemporaryFile() as output:
        with _processes_lock:
            if _stopping.is_set():
                raise HarnessError("the pool is stopping")
            process = subprocess.Popen(command, env=env, stdin=subprocess.DEVNULL, stdout=output,
                                       stderr=subprocess.STDOUT)
            _processes.add(process)
        try:
            _, status, usage = os.wait4(process.pid, 0)
        finally:
            with _processes_lock:
                _processes.discard(process)
        process.returncode = os.waitstatus_to_exitcode(status)
        output.seek(0)
        text = output.read().decode("utf-8", errors="replace")
    # ru_maxrss is in KiB on Linux and in bytes on Darwin.
    peak = usage.ru_maxrss / 1024 if platform.system() == "Linux" else usage.ru_maxrss / 2**20
    return process.returncode, text, peak


def _stop_all():
    with _processes_lock:
        _stopping.set()
        for process in _processes:
            process.kill()


def errors(output):
    """The error messages of a `lean --json` run, as (line, text)."""
    found = []
    for line in output.splitlines():
        if line.startswith("{"):
            row = json.loads(line)
            if row.get("severity") == "error":
                found.append((row.get("pos", {}).get("line"), row["data"]))
    return found


class BuildFailure:
    """The first module of a variant's build order that did not compile."""

    def __init__(self, module, changed, status, output):
        self.module, self.changed, self.status, self.output = module, changed, status, output

    @property
    def cause(self):
        return "the changed module" if self.changed else "a dependent of the changed modules"

    def errors(self):
        return errors(self.output)

    def __str__(self):
        return (f"{self.module} ({self.cause}) does not compile in the variant (exit {self.status}); "
                f"a variant that does not build observes nothing\n{self.output}")


class Variant:
    """A variant workspace for the run whose imports are `roots`, with `changes` ({source path: new
    text}) applied. `graph` is `module_graph(roots)`, computed once by the caller. `skip` names
    dependents to link instead of rebuilding: only negative controls use it, to show that
    `problems` reports such a variant. `build_variants` gives it a directory and builds it."""

    def __init__(self, label, roots, changes, graph, skip=()):
        self.label, self.roots, self.graph = label, roots, graph
        self.changes = {Path(path): text for path, text in changes.items()}
        changed = {".".join(path.with_suffix("").parts) for path in self.changes}
        outside = changed - graph.keys()
        if outside:
            raise HarnessError(f"{label}: changed modules outside the run's import closure: "
                               f"{', '.join(sorted(outside))}")
        self.changed = changed
        self.expected = dependents(graph, changed)
        self.rebuilt = [module for module in self.expected if module not in skip]
        self.directory = self.env = self.failure = None
        self.seconds = 0.0
        self.peak_mb = 0.0
        self.built = 0

    def _prepare(self, directory, env):
        self.directory = Path(directory).absolute()
        self.env = dict(env, LEAN_PATH=os.pathsep.join((str(self.directory), env["LEAN_PATH"])))
        for module, (olean, _) in self.graph.items():
            if module not in self.rebuilt:
                link = self.directory / source_path(module).with_suffix(".olean")
                link.parent.mkdir(parents=True, exist_ok=True)
                link.symlink_to(olean.resolve())
        for module in self.rebuilt:
            path = source_path(module)
            shadow = self.directory / path
            shadow.parent.mkdir(parents=True, exist_ok=True)
            shadow.write_text(self.changes[path] if path in self.changes else
                              (ROOT / path).read_text(encoding="utf-8"), encoding="utf-8")

    def _command(self, module):
        shadow = self.directory / source_path(module)
        return ["lean", *lean_options(module), *LEAN_LIMITS, "--json", f"--root={self.directory}",
                "-o", shadow.with_suffix(".olean"), shadow]

    def require_built(self):
        """The variant compiled and Lean would load exactly its library; otherwise a harness error."""
        if self.failure is not None:
            raise HarnessError(f"{self.label}: {self.failure}")
        problems = self.problems()
        if problems:
            raise HarnessError(f"{self.label}: the variant is inconsistent: {'; '.join(problems)}")

    def summary(self):
        return (f"{self.built} of {len(self.rebuilt)} modules rebuilt in {self.seconds:.1f}s, "
                f"peak {self.peak_mb:.0f} MB per Lean process")

    def problems(self):
        """What Lean would load wrongly from this variant: read back from the variant's `.olean`s."""
        graph = module_graph(self.roots, self.env, [self.directory, workspace_library(self.env)])
        found = []
        if graph.keys() != self.graph.keys():
            found.append(f"the variant reaches {sorted(graph.keys() ^ self.graph.keys())} differently")
        rebuilt = {module for module, (olean, _) in graph.items() if not olean.is_symlink()}
        expected = set(self.expected)
        for module, (olean, imports) in graph.items():
            if not olean.absolute().is_relative_to(self.directory):
                found.append(f"{module} is loaded from {olean}, outside the variant")
            if (module in rebuilt) != (module in expected):
                found.append(f"{module} is {'rebuilt' if module in rebuilt else 'linked'}, "
                             f"but it {'does not import' if module in rebuilt else 'imports'} a changed module")
            if module not in rebuilt:
                for imported in imports:
                    if imported in rebuilt:
                        found.append(f"{module} is linked to the built library but imports the rebuilt {imported}")
        return found


def available_mb():
    """Memory this process may still use: the host's available memory, lowered by every enclosing
    cgroup (v2) limit."""
    system = platform.system()
    if system == "Linux":
        with open("/proc/meminfo", encoding="ascii") as meminfo:
            fields = dict(line.split(":", 1) for line in meminfo)
        available = int(fields["MemAvailable"].split()[0]) * 1024
        with open("/proc/self/cgroup", encoding="ascii") as cgroup:
            paths = [line.strip().split(":", 2)[2] for line in cgroup if line.startswith("0::")]
        if paths:
            group = Path("/sys/fs/cgroup") / paths[0].lstrip("/")
            while True:
                limit, usage = group / "memory.max", group / "memory.current"
                if limit.exists() and usage.exists() and limit.read_text().strip() != "max":
                    available = min(available, int(limit.read_text()) - int(usage.read_text()))
                if group == Path("/sys/fs/cgroup"):
                    break
                group = group.parent
        return available // 2**20
    if system == "Darwin":
        output = subprocess.run(["vm_stat"], capture_output=True, text=True, check=True).stdout
        page = int(output.split("page size of ")[1].split()[0])
        pages = {line.split(":")[0].strip(): int(line.split(":")[1].strip().rstrip("."))
                 for line in output.splitlines()[1:] if ":" in line}
        free = sum(pages.get(f"Pages {kind}", 0) for kind in ("free", "inactive", "speculative", "purgeable"))
        return free * page // 2**20
    raise HarnessError(f"cannot measure available memory on {system}; set CONCRETE_MUTANT_JOBS")


def default_jobs():
    override = os.environ.get("CONCRETE_MUTANT_JOBS")
    if override is not None:
        if not override.isdigit() or int(override) < 1:
            raise HarnessError(f"CONCRETE_MUTANT_JOBS must be a positive integer, not {override!r}")
        return int(override), f"CONCRETE_MUTANT_JOBS={override}"
    if not LEAN_THREADS.isdigit() or int(LEAN_THREADS) < 1:
        raise HarnessError(f"LEAN_NUM_THREADS must be a positive integer, not {LEAN_THREADS!r}")
    cpus = os.cpu_count() or 1
    memory = available_mb()
    jobs = max(1, min(cpus // int(LEAN_THREADS), memory // LEAN_MEMORY_MB))
    return jobs, (f"{cpus} CPUs / {LEAN_THREADS} Lean threads, {memory} MB available / "
                  f"{LEAN_MEMORY_MB} MB per Lean process")


def build_variants(variants, observe, env=None, jobs=None):
    """Build every variant and return `[observe(variant) ...]` in the order given.

    One pool of `jobs` workers runs the (variant, module) compile tasks, earlier variants first and
    each module after its rebuilt imports, and then each variant's `observe` (which sees
    `variant.failure`, None when every module compiled). A failing module cancels the tasks of its
    own variant that come after it in build order; the others keep running so that the reported
    failure is the variant's first in build order. An exception from `observe` (or a harness error)
    stops the pool, killing the compilers it started."""
    env = dict(os.environ if env is None else env)
    if jobs is None:
        jobs, basis = default_jobs()
    else:
        basis = "set by the caller"
    print(f"mutant_build: {jobs} workers ({basis}), {len(variants)} variants, "
          f"{sum(len(v.rebuilt) for v in variants)} module builds", flush=True)
    # Per variant: build-order index of each rebuilt module, its unbuilt rebuilt imports and users.
    index = [{module: k for k, module in enumerate(v.rebuilt)} for v in variants]
    waiting = [{module: {i for i in v.graph[module][1] if i in index[n]} for module in v.rebuilt}
               for n, v in enumerate(variants)]
    users = [{module: [] for module in v.rebuilt} for v in variants]
    for n, v in enumerate(variants):
        for module in v.rebuilt:
            for imported in waiting[n][module]:
                users[n][imported].append(module)
    first_failure = [len(v.rebuilt) for v in variants]
    failures = [{} for _ in variants]
    compiling = [0] * len(variants)
    observing = [False] * len(variants)
    started, temporary = [None] * len(variants), [None] * len(variants)
    results, ready = [None] * len(variants), []
    # A ready entry is (variant, build-order index, module); the observation is (variant, len, None).
    for n, v in enumerate(variants):
        for module in v.rebuilt:
            if not waiting[n][module]:
                heapq.heappush(ready, (n, index[n][module], module))
    lock = threading.Lock()

    def finish_if_done(n):
        """Queue variant n's observation once none of its compiles runs or can still start: a module
        waiting on a failed or cancelled import never becomes ready."""
        if observing[n] or compiling[n]:
            return
        if any(entry[0] == n and entry[2] is not None and entry[1] < first_failure[n] for entry in ready):
            return
        observing[n] = True
        variant = variants[n]
        variant.seconds = time.monotonic() - started[n] if started[n] is not None else 0.0
        variant.failure = failures[n].get(first_failure[n])
        heapq.heappush(ready, (n, len(variant.rebuilt), None))

    def prepare(n):
        if started[n] is None:
            started[n] = time.monotonic()
            temporary[n] = tempfile.TemporaryDirectory(prefix="mutant-")
            variants[n]._prepare(temporary[n].name, env)

    def compile_task(n, module):
        return run_measured(variants[n]._command(module), variants[n].env)

    def observe_task(n):
        try:
            return observe(variants[n])
        finally:
            with lock:
                temporary[n].cleanup()

    for n, v in enumerate(variants):
        if not v.rebuilt:
            prepare(n)
            finish_if_done(n)
    running = {}
    pool = ThreadPoolExecutor(max_workers=jobs)
    try:
        while ready or running:
            while ready and len(running) < jobs:
                n, k, module = heapq.heappop(ready)
                if module is None:
                    running[pool.submit(observe_task, n)] = (n, k, module)
                elif k < first_failure[n]:
                    prepare(n)
                    compiling[n] += 1
                    running[pool.submit(compile_task, n, module)] = (n, k, module)
                else:
                    finish_if_done(n)  # cancelled: an earlier module of this variant failed
            if not running:
                continue
            done, _ = wait(running, return_when=FIRST_COMPLETED)
            for future in done:
                n, k, module = running.pop(future)
                if module is None:
                    results[n] = future.result()
                    failure = variants[n].failure
                    print(f"mutant_build: observed {variants[n].label}: {variants[n].summary()}"
                          + (f"; first failure {failure.module}" if failure else ""), flush=True)
                    continue
                compiling[n] -= 1
                status, output, peak = future.result()
                variant = variants[n]
                variant.peak_mb = max(variant.peak_mb, peak)
                if status == 0:
                    variant.built += 1
                    for user in users[n][module]:
                        waiting[n][user].discard(module)
                        if not waiting[n][user]:
                            heapq.heappush(ready, (n, index[n][user], user))
                else:
                    failures[n][k] = BuildFailure(module, source_path(module) in variant.changes,
                                                  status, output)
                    first_failure[n] = min(first_failure[n], k)
                finish_if_done(n)
    except BaseException:
        _stop_all()
        pool.shutdown(wait=True, cancel_futures=True)
        raise
    else:
        pool.shutdown(wait=True)
    finally:
        for n in range(len(variants)):
            if temporary[n] is not None:
                with lock:
                    temporary[n].cleanup()
    if any(not observed for observed in observing):
        raise HarnessError("the pool stopped before every variant was observed")
    return results
