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
that could change a module's command line and is not modelled here stops the run. A file that a
harness observes (an audit, a fixture, an emitter) is checked with the options of the library that
owns it, or else of the libraries that own its direct workspace imports, which must agree
(`observer_options`).

Every leg records its measurements: each a peak resident set of its Lean processes, the Lean thread
count it ran with, and the run that measured it (`configure`). Its declared peak is the largest
measured peak, its thread cap the largest measured thread count, and its per-process budget the
declared peak times `BUDGET_MARGIN`, rounded up to 64 MB. Every Lean process of the leg (module
compiles, observations, import-graph reads) runs through `run_measured`, which records its peak and
is stopped with the pool, with `-M` equal to the budget and `-j` equal to the leg's thread count,
never above the thread cap (`lean_limits`). What is enforced:
- a peak above the budget is a harness error, reported whatever the leg's verdicts were, and it
  takes precedence over them (exit 2, `harness_main`);
- Lean's own abort at `-M` ("excessive memory consumption") is a harness error where it occurs;
- a peak above the declared peak but within the budget passes with a CI warning to re-measure: the
  declared peak can fall behind the code by at most the margin before the leg fails.

`build_variants` compiles every (variant, module) task of a run in one ready-queue pool of `jobs`
workers, earlier variants first, and runs each variant's observation as soon as its own modules
are built; the variant's directory is removed once it is observed. The default `jobs` is the CPU
count, capped by the memory available to this process (the host's, or its cgroup's when that is
lower) divided by the budget; CONCRETE_MUTANT_JOBS overrides it. Each process gets
`cpu_count // jobs` threads, so the CPUs that memory leaves without a worker still serve the
workers that run.

A compile failure cancels only its own variant's later tasks. The failure a variant reports is the
first failing module in that variant's build order: every module before it is still built, so the
report does not depend on scheduling. Whether a failure is a harness error or the expected
observation is the caller's decision, made per variant (`Variant.failure`); `Variant.require_built`
is the harness-error case. A harness error exits with status 2 (`harness_main`).
"""

from collections import namedtuple
from concurrent.futures import FIRST_COMPLETED, ThreadPoolExecutor, wait
import functools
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

class HarnessError(Exception):
    """The run cannot observe what it was asked to: never a verdict."""


def harness_main(main):
    """Run `main`, then report the leg's measured peak against its budget however `main` ended (a
    wrong verdict raises SystemExit). A harness error, an exceeded budget included, prints its cause
    and exits 2; an exceeded budget replaces whatever `main` raised, whose cause is printed too."""
    try:
        try:
            main()
        finally:
            if _budget is not None:
                _budget.report()
    except HarnessError as error:
        print(f"harness error: {error}", file=sys.stderr, flush=True)
        if error.__context__ is not None and error.__context__ is not error:
            print(f"(raised while the leg was ending with: {error.__context__!r})", file=sys.stderr, flush=True)
        sys.exit(2)


# Lean prints this when a process passes its `-M` limit.
LEAN_MEMORY_ABORT = "excessive memory consumption"


Measurement = namedtuple("Measurement", "peak_mb threads where")


def peak_mb(maxrss, system=None):
    """A process's peak resident set (`ru_maxrss`: KiB on Linux, bytes on Darwin) in whole MB,
    rounded up. It is converted once, here: the leg compares, prints and records this integer, so a
    printed peak is exactly the value compared with the declared peak and the value to record."""
    unit = 1024 if (system or platform.system()) == "Linux" else 2**20
    return -(-maxrss // unit)


def peak_control():
    """A fractional peak just above an integer declared peak prints its ceiling and exceeds the
    declared peak (the leg warns to re-measure); a peak exactly at the declared peak does not."""
    import contextlib
    import io
    declared = 1633
    above = peak_mb(declared * 1024 + 1, "Linux")
    if above != declared + 1 or peak_mb(declared * 2**20 + 1, "Darwin") != declared + 1:
        raise HarnessError(f"peak control: {declared} MB plus 1 KiB converted to {above} MB, not {declared + 1}")
    for peak, warns in ((above, True), (peak_mb(declared * 1024, "Linux"), False)):
        budget = Budget([Measurement(declared, 1, "peak control")])
        budget.record(peak, ["lean", "peak-control"])
        printed = io.StringIO()
        with contextlib.redirect_stdout(printed):
            budget.report()
        lines = printed.getvalue()
        if f"mutant_build: peak {peak} MB of the" not in lines or ("::warning::" in lines) != warns:
            raise HarnessError(f"peak control: a {peak} MB peak against a declared {declared} MB printed {lines!r}")
    print(f"ok   peak control: {declared} MB + 1 KiB prints {above} MB and warns; {declared} MB does not")


# A leg's per-process budget is its measured peak times this margin (rounded up to 64 MB).
BUDGET_MARGIN = 1.25


class Budget:
    """The per-process memory budget of one leg, the worker and thread counts it implies on this
    machine, and the largest peak its Lean processes have reached so far."""

    def __init__(self, measurements):
        if not measurements or not all(
                isinstance(m, Measurement) and isinstance(m.peak_mb, int) and m.peak_mb > 0
                and isinstance(m.threads, int) and m.threads > 0 and m.where for m in measurements):
            raise HarnessError(f"a leg's measurements must be Measurement(peak MB, threads, run), not {measurements!r}")
        peak_mb = max(m.peak_mb for m in measurements)
        self.max_threads = max(m.threads for m in measurements)
        measured = "; ".join(f"{m.peak_mb} MB at {m.threads} thread{'s' if m.threads > 1 else ''}, {m.where}"
                             for m in measurements)
        self.declared_mb, self.measured = peak_mb, measured
        self.memory_mb = -(-int(peak_mb * BUDGET_MARGIN) // 64) * 64
        cpus = os.cpu_count() or 1
        override = os.environ.get("CONCRETE_MUTANT_JOBS")
        if override is not None:
            if not override.isdigit() or int(override) < 1:
                raise HarnessError(f"CONCRETE_MUTANT_JOBS must be a positive integer, not {override!r}")
            self.jobs = int(override)
            basis = f"CONCRETE_MUTANT_JOBS={override}"
        else:
            memory = available_mb()
            self.jobs = max(1, min(cpus, memory // self.memory_mb))
            basis = (f"{cpus} CPUs, {memory} MB available / {self.memory_mb} MB per Lean process "
                     f"({peak_mb} MB measured peak x {BUDGET_MARGIN}, {measured})")
        self.threads = max(1, min(cpus // self.jobs, self.max_threads))
        self.basis = (f"{basis}; {self.threads} Lean threads per process (at most {self.max_threads}, "
                      "the most a measurement ran with)")
        self.peak_mb, self.peak_command = 0, None
        self._lock = threading.Lock()

    @property
    def limits(self):
        return ["-j", str(self.threads), "-M", str(self.memory_mb)]

    def record(self, peak, command):
        with self._lock:
            if peak > self.peak_mb:
                self.peak_mb, self.peak_command = peak, command

    def report(self):
        """Print the leg's peak against its budget; a peak above the budget is a harness error."""
        where = " ".join(map(str, self.peak_command[:6])) if self.peak_command else "no Lean process"
        line = (f"mutant_build: peak {self.peak_mb} MB of the {self.memory_mb} MB budget "
                f"({100 * self.peak_mb / self.memory_mb:.0f}%; declared peak {self.declared_mb} MB) at {where}")
        print(line, flush=True)
        if self.peak_mb > self.memory_mb:
            raise HarnessError(f"a Lean process exceeded the leg's budget: re-measure its declared peak ({line})")
        if self.peak_mb > self.declared_mb:
            print(f"::warning::mutant_build: peak {self.peak_mb} MB exceeds the declared peak "
                  f"{self.declared_mb} MB at {self.threads} threads; re-measure and record it", flush=True)


_budget = None


def configure(measurements):
    """Set the leg's budget from its measurements ([Measurement]). Every harness calls it once,
    before any Lean process."""
    global _budget
    if _budget is not None:
        raise HarnessError("the leg's budget is configured twice")
    _budget = Budget(measurements)
    print(f"mutant_build: {_budget.jobs} workers ({_budget.basis})", flush=True)
    return _budget


def budget():
    if _budget is None:
        raise HarnessError("mutant_build.configure was not called before a Lean process")
    return _budget


def lean_limits():
    """`-j THREADS -M BUDGET` for every Lean process of the leg."""
    return budget().limits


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


def _targets(lakefile=LAKEFILE):
    """[(kind, owner, roots, globs, {option: value})] of a lakefile.toml in Lake's lookup order:
    libraries (kind `lean_lib`), then executables (`lean_exe`, no roots, the root module its glob). A field mutant_build does not model (srcDir, buildDir, ...) is refused."""
    config = tomllib.loads(lakefile.read_text(encoding="utf-8"))
    unknown = config.keys() - PACKAGE_FIELDS
    if unknown:
        raise HarnessError(f"{lakefile}: package fields {sorted(unknown)} are not modelled by mutant_build")
    package = _flags(config.get("leanOptions", {}), "package")
    targets = []
    for kind, fields, entries in (("lean_lib", LIBRARY_FIELDS, config.get("lean_lib", [])),
                                  ("lean_exe", EXECUTABLE_FIELDS, config.get("lean_exe", []))):
        for entry in entries:
            unknown = entry.keys() - fields
            if unknown:
                raise HarnessError(f"{lakefile}: {kind} {entry.get('name')} fields {sorted(unknown)} "
                                   "are not modelled by mutant_build")
            if kind == "lean_lib":
                roots = entry.get("roots", [entry["name"]])
                globs = entry.get("globs", roots)
            else:
                roots = []
                globs = [entry.get("root", entry["name"])]
            options = dict(package)
            options.update(_flags(entry.get("leanOptions", {}), entry["name"]))
            targets.append((kind, entry["name"], roots, globs, options))
    return targets


def _glob_modules(directory, globs, lakefile):
    """The modules Lake builds for a target's globs, with sources under `directory`: `X` itself,
    `X.*` for X and every module below it, `X.+` for every module below it."""
    found = set()
    for glob in globs:
        base = glob[:-2] if glob.endswith((".*", ".+")) else glob
        if not glob.endswith(".+"):
            if not (directory / source_path(base)).is_file():
                raise HarnessError(f"{lakefile}: target module {base} has no source file")
            found.add(base)
        if glob.endswith((".*", ".+")):
            below = sorted(".".join(path.relative_to(directory).with_suffix("").parts)
                           for path in (directory / Path(*base.split("."))).rglob("*.lean"))
            if not below:
                raise HarnessError(f"{lakefile}: glob {glob} matches no module")
            found.update(below)
    return found


def workspace_modules():
    """Every module Lake builds for the lakefile's targets, sorted: each library's glob modules
    (found as source files under the repository) and each executable's root module."""
    found = set()
    for _, _, _, globs, _ in _targets():
        found |= _glob_modules(ROOT, globs, LAKEFILE)
    return sorted(found)


def package_targets():
    """Rows `spec<TAB>library<TAB>module`, one per Lean module of every pinned package's default
    targets, which the package's `lake build` builds. `spec` is the Lake target that builds the
    module: a library as `pkg/lib`, an executable as its root module `@pkg/+root` (its modules,
    without compiling or linking the executable). `library` is the absolute directory of the
    package's .olean files (Lake's default build directory: a lakefile that moves it or its
    sources is refused by `_targets`), where `module` must be looked up: a package module can
    share its name with a project module (`Main`). Packages come from lake-manifest.json, each
    configured by its lakefile.toml; a package without one, no default target, a default target
    it does not declare or that builds no module, a default listed twice and a duplicated target
    name are refused."""
    manifest = json.loads((ROOT / "lake-manifest.json").read_text(encoding="utf-8"))
    directory = ROOT / manifest.get("packagesDir", ".lake/packages")
    rows = []
    for entry in manifest["packages"]:
        name = entry["name"].removeprefix("\u00ab").removesuffix("\u00bb")
        source = directory / name
        lakefile = source / "lakefile.toml"
        if not lakefile.is_file():
            raise HarnessError(f"pinned package {name} has no {lakefile.relative_to(ROOT)}")
        config = tomllib.loads(lakefile.read_text(encoding="utf-8"))
        declared = {}
        for kind, target, _, globs, _ in _targets(lakefile):
            if target in declared:
                raise HarnessError(f"{lakefile.relative_to(ROOT)}: target {target} is declared twice")
            declared[target] = (kind, globs)
        defaults = config.get("defaultTargets", [])
        if not defaults:
            raise HarnessError(f"{lakefile.relative_to(ROOT)}: no default targets")
        if len(set(defaults)) != len(defaults):
            raise HarnessError(f"{lakefile.relative_to(ROOT)}: a default target is listed twice in {defaults}")
        for default in defaults:
            if default not in declared:
                raise HarnessError(f"{lakefile.relative_to(ROOT)}: default target {default} is not a "
                                   "lean_lib or lean_exe it declares")
            kind, globs = declared[default]
            modules = sorted(_glob_modules(source, globs, lakefile))
            if not modules:
                raise HarnessError(f"{lakefile.relative_to(ROOT)}: default target {default} builds no module")
            # A library by its declared kind (also one with `roots = []`); an executable's one glob
            # is its root module.
            spec = f"{name}/{default}" if kind == "lean_lib" else f"@{name}/+{globs[0]}"
            library = source / ".lake/build/lib/lean"
            rows += [f"{spec}\t{library}\t{module}" for module in modules]
    return rows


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
    options = _owner_options(module)
    if options is None:
        raise HarnessError(f"{module} belongs to no library or executable of {LAKEFILE}")
    return options


def workspace_library(env):
    """The `LEAN_PATH` entry of `env` that is this workspace's build library, spelled as Lean
    will report the `.olean` files found under it."""
    entries = [entry for entry in env["LEAN_PATH"].split(os.pathsep)
               if entry and Path(entry).resolve() == WORKSPACE_LIBRARY]
    if not entries:
        raise HarnessError(f"LEAN_PATH does not name the workspace library {WORKSPACE_LIBRARY}; "
                           "run under `lake env`")
    return entries[0]


def _read_graph(roots, env=None, libraries=None):
    """(graph, {file root: [direct imports]}): see `module_graph`."""
    env = os.environ if env is None else env
    libraries = [workspace_library(env)] if libraries is None else libraries
    status, output, stderr = run_lean(["--run", GRAPH, os.pathsep.join(map(str, libraries)), *map(str, roots)],
                                      env)
    if status != 0:
        raise HarnessError(f"module_graph failed (exit {status})\n{output}{stderr}")
    graph, headers = {}, {}
    for line in output.splitlines():
        module, olean, imports = line.split("\t")
        if module == "@root":
            headers[olean] = imports.split()
        else:
            graph[module] = (Path(olean), imports.split())
    if not graph:
        raise HarnessError(f"no workspace module is reached from {' '.join(map(str, roots))}")
    return graph, headers


def module_graph(roots, env=None, libraries=None):
    """{module: (olean path, [direct imports])} for the workspace modules reached from `roots`
    (module names or `.lean` files), as Lean resolves them under `env`'s LEAN_PATH (by default
    the process environment). `libraries` are the directories whose `.olean` files count as the
    workspace's; by default the workspace library alone."""
    return _read_graph(roots, env, libraries)[0]


def _owner_options(module):
    for _, _, roots, globs, options in _targets():
        if any(_prefix(root, module) for root in roots) or any(_glob(glob, module) for glob in globs):
            return [f"-D{key}={value}" for key, value in sorted(options.items())]
    return None


def observer_options(path):
    """The `-D` options for checking the observed file `path` (relative to the repository root):
    those of the library that owns it when it is a workspace module, else those of the libraries
    that own its direct workspace imports, which must all agree. Computed once per path."""
    return list(_observer_options(Path(path)))


@functools.cache
def _observer_options(path):
    if path.is_absolute() and path.resolve().is_relative_to(ROOT):
        path = path.resolve().relative_to(ROOT)
    if not path.is_absolute():
        options = _owner_options(".".join(path.with_suffix("").parts))
        if options is not None:
            return tuple(options)
    graph, headers = _read_graph([path])
    imported = [name for name in headers[str(path)] if name in graph]
    found = {name: _owner_options(name) for name in imported}
    distinct = {tuple(options) for options in found.values() if options is not None}
    if not imported or None in found.values() or len(distinct) != 1:
        raise HarnessError(f"{path}: its direct workspace imports {found} do not determine one set of "
                           "Lean options")
    return distinct.pop()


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


def run_measured(command, env, merge=True):
    """Run `command` (stdin closed); return (exit status, stdout, stderr, peak resident set in MB),
    the outputs as bytes. With `merge` stderr is folded into stdout and returned empty. A pool
    that stops kills every command still running here; a Lean command's peak counts against the
    leg's budget (`Budget.record`)."""
    with tempfile.TemporaryFile() as output, tempfile.TemporaryFile() as errors_file:
        with _processes_lock:
            if _stopping.is_set():
                raise HarnessError("the pool is stopping")
            process = subprocess.Popen(command, env=env, stdin=subprocess.DEVNULL, stdout=output,
                                       stderr=subprocess.STDOUT if merge else errors_file)
            _processes.add(process)
        try:
            _, status, usage = os.wait4(process.pid, 0)
        finally:
            with _processes_lock:
                _processes.discard(process)
        process.returncode = os.waitstatus_to_exitcode(status)
        output.seek(0)
        errors_file.seek(0)
        stdout, stderr = output.read(), errors_file.read()
    peak = peak_mb(usage.ru_maxrss)
    if Path(str(command[0])).name == "lean":
        budget().record(peak, command)
        if process.returncode != 0 and LEAN_MEMORY_ABORT.encode() in stdout + stderr:
            raise HarnessError(f"a Lean process reached its -M {budget().memory_mb} MB limit "
                               f"(peak {peak} MB): re-measure the leg ({' '.join(map(str, command[:6]))})")
    return process.returncode, stdout, stderr, peak


LeanResult = namedtuple("LeanResult", "returncode stdout stderr")


def run_lean(arguments, env=None, options=(), text=True):
    """Run `lean OPTIONS LIMITS ARGUMENTS` through `run_measured`, under `env` (by default the
    process environment); return a `LeanResult`, its outputs as text unless `text` is false."""
    status, stdout, stderr, _ = run_measured(["lean", *options, *lean_limits(), *map(str, arguments)],
                                             dict(os.environ if env is None else env), merge=False)
    if not text:
        return LeanResult(status, stdout, stderr)
    return LeanResult(status, stdout.decode("utf-8", errors="replace"),
                      stderr.decode("utf-8", errors="replace"))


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
        self.peak_mb = 0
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
        return ["lean", *lean_options(module), *lean_limits(), "--json", f"--root={self.directory}",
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
                f"peak {self.peak_mb} MB per Lean process")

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


def build_variants(variants, observe, env=None, jobs=None):
    """Build every variant and return `[observe(variant) ...]` in the order given.

    One pool of `jobs` workers runs the (variant, module) compile tasks, earlier variants first and
    each module after its rebuilt imports, and then each variant's `observe` (which sees
    `variant.failure`, None when every module compiled). A failing module cancels the tasks of its
    own variant that come after it in build order; the others keep running so that the reported
    failure is the variant's first in build order. An exception from `observe` (or a harness error)
    stops the pool, killing the compilers it started."""
    env = dict(os.environ if env is None else env)
    jobs = budget().jobs if jobs is None else jobs
    print(f"mutant_build: {jobs} workers, {len(variants)} variants, "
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
        status, output, _, peak = run_measured(variants[n]._command(module), variants[n].env)
        return status, output.decode("utf-8", errors="replace"), peak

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


if __name__ == "__main__":
    # `python3 -I mutant_build.py workspace-modules`: the modules the lakefile's targets build.
    # `python3 -I mutant_build.py package-targets`: the pinned packages' default targets' modules,
    # with the Lake spec that builds each and the library holding it (`package_targets`).
    # `python3 -I mutant_build.py peak-control`: the peak conversion control (`peak_control`).
    if sys.argv[1:] not in (["workspace-modules"], ["package-targets"], ["peak-control"]):
        sys.exit("usage: mutant_build.py workspace-modules | package-targets | peak-control")
    try:
        if sys.argv[1] == "peak-control":
            peak_control()
        elif sys.argv[1] == "package-targets":
            print("\n".join(package_targets()))
        else:
            print("\n".join(workspace_modules()))
    except HarnessError as error:
        print(f"harness error: {error}", file=sys.stderr)
        sys.exit(2)
