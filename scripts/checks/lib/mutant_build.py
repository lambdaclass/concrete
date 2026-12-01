"""Build a variant of the built library in which some module sources change.

Lean resolves every module of a package (say `Concrete`) under the first `LEAN_PATH` entry that
holds the package's directory, and it never checks that an imported `.olean` was built against
the `.olean` files it now finds. So a variant directory placed first on `LEAN_PATH` must hold, for
every module of the package that the run loads: the changed module rebuilt, every module that
imports one of those (transitively) rebuilt after it, and every other module linked to the built
library. A dependent that is linked instead keeps the code it was built with against the old
definitions, and the run observes a library that never existed.

The import graph is Lean's (scripts/checks/lib/module_graph.lean reads it from the `.olean`
files), never a hand-written module list, and `Variant.problems` re-reads the variant's own graph
to find a module that is missing, rebuilt without cause, or linked although it imports a rebuilt one.
"""

from pathlib import Path
import os
import subprocess

GRAPH = Path(__file__).with_name("module_graph.lean")


def module_graph(package, roots, env=None):
    """{module: (olean path, [direct imports])} for the modules of `package` reached from `roots`
    (module names or `.lean` files), as Lean resolves them under `env`'s LEAN_PATH."""
    result = subprocess.run(["lean", "--run", GRAPH, package, *map(str, roots)],
                            env=env, stdout=subprocess.PIPE, text=True, check=True)
    graph = {}
    for line in result.stdout.splitlines():
        module, olean, imports = line.split("\t")
        graph[module] = (Path(olean), imports.split())
    if not graph:
        raise SystemExit(f"no module of {package} is reached from {' '.join(map(str, roots))}")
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
    """A variant library in `directory` for the run whose imports are `roots`, with `changes`
    ({source path: new text}) applied. `lean` is the compiler command line (with its options);
    `env` carries the built library's LEAN_PATH; `graph` is `module_graph(package, roots, env)`,
    computed once by the caller. `skip` names dependents to link instead of rebuilding: only the
    negative control uses it, to show that `problems` reports such a variant."""

    def __init__(self, directory, package, roots, changes, lean, env, graph, skip=()):
        self.directory, self.package, self.roots = Path(directory), package, roots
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
        # A compilation failure aborts the caller: a variant that does not build kills nothing.
        for module in self.rebuilt:
            path = source_path(module)
            shadow = self.directory / path
            shadow.parent.mkdir(parents=True, exist_ok=True)
            shadow.write_text(changes[path] if path in changes else path.read_text(encoding="utf-8"),
                              encoding="utf-8")
            subprocess.run([*lean, f"--root={self.directory}", "-o", shadow.with_suffix(".olean"), shadow],
                           env=self.env, check=True)
        self.graph, self.expected = graph, set(dependents(graph, changed))

    def problems(self):
        """What Lean would load wrongly from this variant: read back from the variant's `.olean`s."""
        graph = module_graph(self.package, self.roots, self.env)
        found = []
        if graph.keys() != self.graph.keys():
            found.append(f"the variant reaches {sorted(graph.keys() ^ self.graph.keys())} differently")
        rebuilt = {module for module, (olean, _) in graph.items() if not olean.is_symlink()}
        for module, (olean, imports) in graph.items():
            if not olean.absolute().is_relative_to(self.directory.absolute()):
                found.append(f"{module} is loaded from {olean}, outside the variant")
            if (module in rebuilt) != (module in self.expected):
                found.append(f"{module} is {'rebuilt' if module in rebuilt else 'linked'}, "
                             f"but it {'does not import' if module in rebuilt else 'imports'} a changed module")
            if module not in rebuilt:
                for imported in imports:
                    if imported in rebuilt:
                        found.append(f"{module} is linked to the built library but imports the rebuilt {imported}")
        return found
