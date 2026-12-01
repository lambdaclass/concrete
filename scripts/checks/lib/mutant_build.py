"""Build a variant of the built workspace in which some module sources change.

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

A variant whose changed module or one of its dependents does not compile is a harness error, never
an observation: the run stops and names the module.
"""

from pathlib import Path
import os
import subprocess

GRAPH = Path(__file__).with_name("module_graph.lean")
WORKSPACE_LIBRARY = Path(__file__).resolve().parents[3] / ".lake/build/lib/lean"


def workspace_library(env):
    """The `LEAN_PATH` entry of `env` that is this workspace's build library, spelled as Lean
    will report the `.olean` files found under it."""
    entries = [entry for entry in env["LEAN_PATH"].split(os.pathsep)
               if entry and Path(entry).resolve() == WORKSPACE_LIBRARY]
    if not entries:
        raise SystemExit(f"LEAN_PATH does not name the workspace library {WORKSPACE_LIBRARY}; "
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
                            env=env, stdout=subprocess.PIPE, text=True, check=True)
    graph = {}
    for line in result.stdout.splitlines():
        module, olean, imports = line.split("\t")
        graph[module] = (Path(olean), imports.split())
    if not graph:
        raise SystemExit(f"no workspace module is reached from {' '.join(map(str, roots))}")
    return graph


def dependents(graph, changed):
    """`changed` and every module of `graph` that imports one of them, transitively, in an order
    that builds each module after its imports."""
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


class Variant:
    """A variant workspace in `directory` for the run whose imports are `roots`, with `changes`
    ({source path: new text}) applied. `lean` is the compiler command line (with its options);
    `env` carries the built workspace's LEAN_PATH; `graph` is `module_graph(roots, env)`,
    computed once by the caller. `skip` names dependents to link instead of rebuilding: only the
    negative control uses it, to show that `problems` reports such a variant."""

    def __init__(self, directory, roots, changes, lean, env, graph, skip=()):
        self.directory, self.roots = Path(directory).absolute(), roots
        changed = {".".join(path.with_suffix("").parts) for path in changes}
        outside = changed - graph.keys()
        if outside:
            raise SystemExit(f"changed modules outside the run's import closure: {', '.join(sorted(outside))}")
        self.rebuilt = [module for module in dependents(graph, changed) if module not in skip]
        self.env = dict(env, LEAN_PATH=os.pathsep.join((str(self.directory), env["LEAN_PATH"])))
        for module, (olean, _) in graph.items():
            if module not in self.rebuilt:
                link = self.directory / source_path(module).with_suffix(".olean")
                link.parent.mkdir(parents=True, exist_ok=True)
                link.symlink_to(olean.resolve())
        changes = {Path(path): text for path, text in changes.items()}
        for module in self.rebuilt:
            path = source_path(module)
            shadow = self.directory / path
            shadow.parent.mkdir(parents=True, exist_ok=True)
            shadow.write_text(changes[path] if path in changes else path.read_text(encoding="utf-8"),
                              encoding="utf-8")
            result = subprocess.run([*lean, f"--root={self.directory}", "-o", shadow.with_suffix(".olean"), shadow],
                                    env=self.env, capture_output=True, text=True)
            if result.returncode != 0:
                cause = "the changed module" if path in changes else "a dependent of the changed modules"
                raise SystemExit(f"harness error: {module} ({cause}) does not compile in the variant "
                                 f"(exit {result.returncode}); a variant that does not build observes "
                                 f"nothing\n{result.stdout}{result.stderr}")
        self.graph, self.expected = graph, set(dependents(graph, changed))

    def problems(self):
        """What Lean would load wrongly from this variant: read back from the variant's `.olean`s."""
        graph = module_graph(self.roots, self.env, [self.directory, workspace_library(self.env)])
        found = []
        if graph.keys() != self.graph.keys():
            found.append(f"the variant reaches {sorted(graph.keys() ^ self.graph.keys())} differently")
        rebuilt = {module for module, (olean, _) in graph.items() if not olean.is_symlink()}
        for module, (olean, imports) in graph.items():
            if not olean.absolute().is_relative_to(self.directory):
                found.append(f"{module} is loaded from {olean}, outside the variant")
            if (module in rebuilt) != (module in self.expected):
                found.append(f"{module} is {'rebuilt' if module in rebuilt else 'linked'}, "
                             f"but it {'does not import' if module in rebuilt else 'imports'} a changed module")
            if module not in rebuilt:
                for imported in imports:
                    if imported in rebuilt:
                        found.append(f"{module} is linked to the built library but imports the rebuilt {imported}")
        return found
