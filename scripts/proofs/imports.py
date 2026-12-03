#!/usr/bin/env python3
"""Check exact direct imports, including constants in anonymous examples.

Run inside nix develop after building. --write updates import commands only,
retaining comments and complete declarations. The required trust gate runs this
check and its elaborated negative controls; the root owns population reachability.
"""
import argparse
from pathlib import Path
import re
import subprocess
import sys
import tempfile
from lean_lex import LexError, module_imports, rename_examples

ROOT = Path(__file__).resolve().parents[2]
MODULES = {'ConcreteSpec', 'ConcreteSpecEvidence'} | {
    '.'.join(p.relative_to(ROOT).with_suffix('').parts)
    for pkg in ('ConcreteSpec', 'ConcreteSpecEvidence')
    for p in (ROOT / pkg).rglob('*.lean')}


def run(command):
    result = subprocess.run(
        ['bash', str(ROOT / 'scripts/checks/lib/bounded.sh'), '300', *command],
        cwd=ROOT, text=True, capture_output=True)
    if result.returncode:
        print(result.stdout, end='', file=sys.stderr)
        print(result.stderr, end='', file=sys.stderr)
        raise SystemExit(result.returncode)
    return result.stdout


def inspect(module, temp):
    return run(["lake", "env", "env",
                "LEAN_PATH=" + str(temp.parent) + ":" +
                run(["lake", "env", "printenv", "LEAN_PATH"]).strip(),
                "lean", "--run", str(ROOT / "scripts/proofs/imports.lean"), module])


def is_tactics_module(module):
    return module == 'ConcreteSpec.Tactics' or module.startswith('ConcreteSpec.Tactics.')


def drop_import(source, module, replacement=None):
    """Remove the import command of `module`, or replace it by `import replacement`."""
    actual, spans, _ = module_imports(source, MODULES)
    for mod, (start, end) in zip(actual, spans):
        if mod == module:
            if replacement is not None:
                return source[:start] + f'import {replacement}' + source[end:]
            line_end = source.find('\n', end)
            line_end = len(source) if line_end < 0 else line_end + 1
            stop = line_end if not source[end:line_end].strip() else end
            return source[:start] + source[stop:]
    return source


class HarnessError(SystemExit):
    """A probe that produced no elaboration verdict; never read as an import being needed."""


def tactic_import_needed(source, module, temp, search):
    """A tactic module contributes no kernel constants; witness necessity by elaboration."""
    without = drop_import(source, module)
    probe = temp.with_name('ProbeWithoutTactic.lean')
    probe.write_text(rename_examples(without, lambda line: f'⟪import-example⟫{line}'))
    return not probe_elaborates(probe, search)


def probe_elaborates(probe, search, *, output=False, budget='300', echo=True):
    """Whether Lean elaborates `probe` (writing its .olean when `output`). Only Lean's own verdict
    counts: exit 0 elaborates, exit 1 with an error diagnostic located in the probe does not. Any
    other outcome (a timeout, which bounded.sh reports as INCOMPLETE with status 124, an
    out-of-memory kill, or another fault) is no verdict and raises a harness error, so an import is
    never kept, or dropped, on a run that did not finish."""
    command = ['bash', str(ROOT / 'scripts/checks/lib/bounded.sh'), budget,
               'lake', 'env', 'env', 'LEAN_PATH=' + search, 'lean',
               '-DwarningAsError=true', '-DautoImplicit=false', '-R', str(probe.parent)]
    if output:
        command += ['-o', str(probe.with_suffix('.olean'))]
    result = subprocess.run(command + [str(probe)], cwd=ROOT, text=True, capture_output=True)
    if result.returncode == 0:
        return True
    diagnostic = re.compile(rf'^{re.escape(str(probe))}:\d+:\d+: error', re.M)
    if result.returncode == 1 and diagnostic.search(result.stdout + result.stderr):
        return False
    if echo:
        print(result.stdout, end='', file=sys.stderr)
        print(result.stderr, end='', file=sys.stderr)
    kind = 'INCOMPLETE (timeout)' if result.returncode == 124 else f'exit {result.returncode}'
    raise HarnessError(f'imports: no verdict elaborating {probe.name}: {kind}')



def dependencies(source, temp, built_module=None, *, dropped=None):
    actual, _, _ = module_imports(source, MODULES)
    temp.write_text(rename_examples(source, lambda line: f'⟪import-example⟫{line}'))
    search = str(temp.parent) + ':' + run(['lake', 'env', 'printenv', 'LEAN_PATH']).strip()
    run(['lake', 'env', 'env', 'LEAN_PATH=' + search, 'lean', '-DwarningAsError=true',
         '-DautoImplicit=false', '-R', str(temp.parent), '-o', str(temp.with_suffix('.olean')), str(temp)])
    output = inspect(temp.stem, temp)
    if dropped is not None:
        dropped.extend(line.removeprefix('FOREIGN ') for line in output.splitlines()
                       if line.startswith('FOREIGN '))
    if built_module:
        built = inspect(built_module, temp)
        def named(text):
            return sorted(line for line in text.splitlines() if line.startswith('NAMED '))
        if named(output) != named(built):
            raise SystemExit(f'probe/built .olean dependency mismatch: {built_module}\n'
                             f'probe: {named(output)}\nbuilt: {named(built)}')
    deps = {line.removeprefix('IMPORT ') for line in output.splitlines()
            if line.startswith('IMPORT ')}
    for module in actual:
        if is_tactics_module(module) and module not in deps:
            if tactic_import_needed(source, module, temp, search):
                deps.add(module)
    deps = sorted(deps)
    if not deps:
        raise SystemExit('imports: empty dependency population')
    return deps


# Equation owners (ISS-0085, scripts/checks/compiler/import_fidelity.sh): `<Root>.SealedEquations.<rest>`
# realizes the equation lemmas of the sealed `<Root>.<rest>`, ConcreteSpec.CoreEquations those of Lean
# core definitions. A module imports the owner of every definition whose equations elaboration
# realizes, whether or not its proof terms cite them, and the owner imports the definer. So an
# owner import stands for its definer in the constant comparison, and CoreEquations for no project
# module; that it is needed at all is witnessed by elaboration (owner_import_needed).
CORE_EQUATIONS = 'ConcreteSpec.CoreEquations'


def stands_for(module):
    """The module an import counts as in the exactness comparison (None: no project module)."""
    if module == CORE_EQUATIONS:
        return None
    parts = module.split('.')
    if len(parts) > 2 and parts[1] == 'SealedEquations':
        return '.'.join([parts[0], *parts[2:]])
    return module


def owner_import_needed(source, module, temp, search):
    """An equation owner contributes realized names, which its importer's proof terms need not cite;
    witness necessity by elaboration, as for tactic modules. Without the owner import (its definer
    imported in its place, unless already imported), the module either fails to elaborate or
    realizes, and so exports, a declaration the owner exports."""
    actual, _, _ = module_imports(source, MODULES)
    definer = stands_for(module)
    without = drop_import(source, module, definer if definer is not None and definer not in actual else None)
    probe = temp.with_name('ProbeWithoutOwner.lean')
    probe.write_text(rename_examples(without, lambda line: f'⟪import-example⟫{line}'))
    if not probe_elaborates(probe, search, output=True):
        return True
    shared = run(['lake', 'env', 'env', 'LEAN_PATH=' + search, 'lean', '--run',
                  str(ROOT / 'scripts/proofs/imports.lean'), 'shared', probe.stem, module])
    return any(line.startswith('SHARED ') for line in shared.splitlines())


def unneeded_owner_imports(source, temp):
    """The equation-owner imports (ISS-0085) the module does not need, in source order."""
    actual, _, _ = module_imports(source, MODULES)
    owners = [m for m in actual if stands_for(m) != m]
    if not owners:
        return []
    search = str(temp.parent) + ':' + run(['lake', 'env', 'printenv', 'LEAN_PATH']).strip()
    return [m for m in owners if not owner_import_needed(source, m, temp, search)]


def matches(source, deps):
    actual, _, _ = module_imports(source, MODULES)
    return sorted({m for m in map(stands_for, actual) if m is not None}) == deps


def rewrite(source, deps, unneeded=()):
    actual, spans, _ = module_imports(source, MODULES)
    if not spans:
        raise SystemExit('imports: missing import header')
    # Keep each surviving command in its original slot: its trailing comment
    # describes that import, not an arbitrary member of a sorted replacement.
    remaining = set(deps)
    edits = []
    for module, (start, end) in zip(actual, spans):
        if module in unneeded:
            pass  # an unneeded equation owner: removed; its definer is imported if used
        elif stands_for(module) is None or (stands_for(module) != module and stands_for(module) in deps):
            remaining.discard(stands_for(module))  # an equation owner: kept, and it covers its definer
            continue
        elif module in remaining:
            remaining.remove(module)
            continue
        line_end = source.find('\n', end)
        line_end = len(source) if line_end < 0 else line_end + 1
        # Remove the newline only for a line with no trailing comment. Otherwise
        # leave the comment exactly where it was, including whitespace and EOL.
        stop = line_end if not source[end:line_end].strip() else end
        edits.append((start, stop, ''))
    newline = '\r\n' if '\r\n' in source else '\n'
    if remaining:
        edits.append((spans[0][0], spans[0][0],
                      ''.join(f'import {dep}{newline}' for dep in sorted(remaining))))
    for start, end, replacement in sorted(edits, reverse=True):
        source = source[:start] + replacement + source[end:]
    return source


def proof_paths(root):
    paths = sorted((root / 'ConcreteSpec/Proofs').rglob('*.lean'))
    if not paths:
        raise SystemExit('imports: empty specification proof-module population')
    evidence = sorted((root / 'ConcreteSpecEvidence').rglob('*.lean'))
    if not evidence:
        raise SystemExit('imports: empty evidence-module population')
    return paths + evidence


def declaring_owner_control(temp):
    # Keep both variants in isolated search paths: no stale realized lemmas may
    # leak from the pre-realized defining module into the lazy variant.
    for realized in (False, True):
        with tempfile.TemporaryDirectory(prefix='import-owner-') as directory:
            root = Path(directory)
            module_dir = root / 'ConcreteSpec'
            module_dir.mkdir()
            sources = {
                'ImportOwnerB': 'def ConcreteSpec.zg (n : Nat) := n\n',
                'ImportOwnerA': (
                    'import ConcreteSpec.ImportOwnerB\n'
                    'def ConcreteSpec.zf : Nat → Nat | 0 => ConcreteSpec.zg 0 | n+1 => n\n'
                    + ('theorem zf1 : ConcreteSpec.zf 1 = 0 := by rw [ConcreteSpec.zf.eq_2]\n'
                       if realized else '')),
            }
            synthetic = {f'ConcreteSpec.{name}' for name in sources}
            MODULES.update(synthetic)
            try:
                search = str(root) + ':' + run(['lake', 'env', 'printenv', 'LEAN_PATH']).strip()
                def compile_source(path, source):
                    path.write_text(source)
                    run(['lake', 'env', 'env', 'LEAN_PATH=' + search,
                         'lean', '-DwarningAsError=true', '-DautoImplicit=false',
                         '-R', str(root), '-o', str(path.with_suffix('.olean')), str(path)])
                for name, source in sources.items():
                    compile_source(module_dir / f'{name}.lean', source)
                for declaration in ('theorem zt', 'example'):
                    body = declaration + ' : ConcreteSpec.zf 1 = 0 := by rw [ConcreteSpec.zf.eq_2]\n'
                    minimal = 'import ConcreteSpec.ImportOwnerA\nopen ConcreteSpec\n' + body
                    compile_source(root / 'Built.lean', minimal)
                    probe = root / 'Probe.lean'
                    for source in (minimal, 'import ConcreteSpec.ImportOwnerB\n' + minimal):
                        dropped = []
                        deps = dependencies(source, probe, 'Built', dropped=dropped)
                        if bool(dropped) != (not realized):
                            raise SystemExit(f'declaring-owner precondition failed: realized={realized}, '
                                             f'{declaration}: foreign-owned constants {dropped}')
                        if deps != ['ConcreteSpec.ImportOwnerA'] or matches(source, deps) != (source == minimal):
                            raise SystemExit(f'declaring-owner control failed: realized={realized}, {declaration}: {deps}')
            finally:
                MODULES.difference_update(synthetic)
    print('imports: declaring-owner controls pass (named/examples, lazy/pre-realized)')


def harness_controls(temp):
    """probe_elaborates: an elaboration error is a verdict; a timeout or another fault is not."""
    search = str(temp.parent) + ':' + run(['lake', 'env', 'printenv', 'LEAN_PATH']).strip()
    probe = temp.with_name('ProbeHarness.lean')
    probe.write_text('example : True := trivial\n')
    if not probe_elaborates(probe, search):
        raise SystemExit('harness control: an elaborating probe was refused')
    probe.write_text('example : False := trivial\n')
    if probe_elaborates(probe, search):
        raise SystemExit('harness control: a probe with an elaboration error elaborated')
    for name, text, budget, expected in [
            ('fault', '#eval (IO.Process.exit 3 : IO Unit)\n', '300', 'exit 3'),
            ('timeout', '#eval IO.sleep 600000\n', '1', 'INCOMPLETE (timeout)')]:
        probe.write_text(text)
        try:
            probe_elaborates(probe, search, budget=budget, echo=False)
        except HarnessError as error:
            if not str(error.code).endswith(expected):
                raise SystemExit(f'harness control {name}: {error.code}')
        else:
            raise SystemExit(f'harness control {name}: read as a verdict')
    print('imports: harness controls pass (elaborates, error, fault, timeout)')


def equation_owner_controls(temp, good, base_deps):
    # Keep the separate-owner fixture out of the project import closure after reseal.
    definer = 'ConcreteSpec.ImportEquationControl'
    owner = 'ConcreteSpec.SealedEquations.ImportEquationControl'
    sources = {
        definer: 'def ConcreteSpec.ownerControlValue : Nat → Nat | 0 => 0 | n + 1 => n\n',
        owner: f'import {definer}\n'
               '#guard_msgs (drop info) in #print axioms ConcreteSpec.ownerControlValue.eq_1\n',
    }
    search = str(temp.parent) + ':' + run(['lake', 'env', 'printenv', 'LEAN_PATH']).strip()
    for module, source in sources.items():
        path = temp.parent.joinpath(*module.split('.')).with_suffix('.lean')
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(source)
        if not probe_elaborates(path, search, output=True):
            raise SystemExit(f'equation-owner fixture did not elaborate: {module}')

    MODULES.update(sources)
    try:
        owner_import = f'import {owner}\n{good}'
        with_definer = f'import {definer}\n{owner_import}'
        if not matches(with_definer, sorted(set(base_deps) | {definer})):
            raise SystemExit('equation-owner import control rejected')
        if matches(owner_import, base_deps):
            raise SystemExit('an equation owner of an unused definer accepted')
        header = f'import {owner}\nopen ConcreteSpec\nset_option linter.defProp false in\n'
        owner_used = header + 'def ownerUse := @ownerControlValue.eq_1\n'
        owner_unused = header + 'def ownerUse := @ownerControlValue\n'
        if unneeded_owner_imports(owner_used, temp) or not matches(owner_used, dependencies(owner_used, temp)):
            raise SystemExit('needed equation-owner import control rejected')
        if unneeded_owner_imports(owner_unused, temp) != [owner]:
            raise SystemExit('unneeded equation-owner import control accepted')
        fixed = rewrite(owner_unused, dependencies(owner_unused, temp), [owner])
        if (module_imports(fixed, MODULES)[0] != [definer] or
                unneeded_owner_imports(fixed, temp) or not matches(fixed, dependencies(fixed, temp))):
            raise SystemExit(f'unneeded equation-owner rewrite failed:\n{fixed}')
    finally:
        MODULES.difference_update(sources)


def controls(temp):
    harness_controls(temp)
    declaring_owner_control(temp)
    # Brand imports Basics itself: removing the explicit Basics import still
    # elaborates. Both an extra import and a transitive-only dependency must fail.
    good = ('-- leading comment\nimport ConcreteSpec.Spec.Basics -- keep me\n'
            '/- between imports -/\n\nimport ConcreteSpec.Spec.Brand\n'
            'open ConcreteSpec\n'
            'def importControl := Core.AList.lookup (κ := Nat) (α := Nat)\n')
    good += 'def brandControl : Brand.STy := .heap 0\n'
    scope = ('import ConcreteSpec.Spec.Basics\n'
             'open ConcreteSpec\nnamespace ConcreteSpec\n'
             'def scopeControl : Name := ⟨"scope"⟩\n')
    if dependencies(scope, temp) != ['ConcreteSpec.Spec.Basics']:
        raise SystemExit('open namespace probe control failed')
    equation = ('open ConcreteSpec\nset_option linter.defProp false in def probeEq := @ConcreteSpec.runBody.eq_2\n')
    minimal = 'import ConcreteSpec.Spec.Slice1Semantics\n' + equation
    extra_equation = 'import ConcreteSpec.Proofs.Slice1\n' + minimal
    eq_deps = dependencies(minimal, temp)
    if dependencies(extra_equation, temp) != eq_deps:
        raise SystemExit('realized equation ownership depends on imports')
    extra_canonical = rewrite(extra_equation, eq_deps + ['ConcreteSpec.Proofs.Slice1'])
    if matches(extra_canonical, dependencies(extra_canonical, temp)):
        raise SystemExit('unneeded realization-module import accepted')
    if not matches(rewrite(minimal, eq_deps), dependencies(rewrite(minimal, eq_deps), temp)):
        raise SystemExit('canonical equation imports rejected')
    with tempfile.TemporaryDirectory(prefix='sealed-equation-owner-') as directory:
        equation_owner_controls(Path(directory) / 'Probe.lean', good, dependencies(good, temp))
    core_header = ('import ConcreteSpec.CoreEquations\nimport ConcreteSpec.Spec.Basics\n'
                   'open ConcreteSpec\ndef coreControl : Name := ⟨"core"⟩\n')
    core_used = core_header + 'set_option linter.defProp false in def coreUse := @List.any.eq_def\n'
    if unneeded_owner_imports(core_used, temp):
        raise SystemExit('needed core-equation import control rejected')
    if unneeded_owner_imports(core_header, temp) != ['ConcreteSpec.CoreEquations']:
        raise SystemExit('unneeded core-equation import control accepted')
    deps = dependencies(good, temp)
    if not matches(good, deps):
        raise SystemExit('positive direct-import control rejected')
    extra = 'import ConcreteSpec.Spec.Authority\n' + good
    if matches(extra, dependencies(extra, temp)):
        raise SystemExit('unused-import control accepted')
    canonical = rewrite(good, deps)
    if not matches(canonical, dependencies(canonical, temp)):
        raise SystemExit('header rewrite failed')
    if '-- keep me' not in canonical or '/- between imports -/' not in canonical:
        raise SystemExit('header rewrite lost comments')
    for newline in ('\n', '\r\n'):
        header = good.replace('import ConcreteSpec.Spec.Brand\n',
                              'import ConcreteSpec.Spec.Brand -- brand comment\n')
        header = header.replace('\n', newline)
        if rewrite(header, deps) != header:
            raise SystemExit('rewrite changed canonical header bytes')
        changed = rewrite('import ConcreteSpec.Spec.Authority' + newline + header,
                          deps + ['ConcreteSpec.Spec.Slice1Syntax'])
        if not matches(changed, deps + ['ConcreteSpec.Spec.Slice1Syntax']):
            raise SystemExit('rewrite produced incorrect imports')
        if rewrite(changed, deps + ['ConcreteSpec.Spec.Slice1Syntax']) != changed:
            raise SystemExit('header rewrite is not idempotent')
        if '-- keep me' + newline not in changed or '-- brand comment' + newline not in changed:
            raise SystemExit('rewrite changed trailing comments or line endings')
    with tempfile.TemporaryDirectory(prefix='proof-path-control-') as directory:
        root = Path(directory)
        try:
            proof_paths(root)
        except SystemExit:
            pass
        else:
            raise SystemExit('empty proof population control accepted')
        nested = root / 'ConcreteSpec/Proofs/Nested/Proof.lean'
        nested.parent.mkdir(parents=True)
        nested.touch()
        fixture = root / 'ConcreteSpecEvidence/Nested/Proof.lean'
        fixture.parent.mkdir(parents=True)
        fixture.touch()
        if proof_paths(root) != [nested, fixture]:
            raise SystemExit('recursive proof population control failed')
    missing = good.replace('import ConcreteSpec.Spec.Basics', '')
    # Removing just the command retains its trailing comment and legal header.
    if matches(missing, dependencies(missing, temp)):
        raise SystemExit('missing-direct-import control accepted')
    if 'ConcreteSpec.Tactics' in MODULES:
        used_tactics = (
            'import ConcreteSpec.Spec.Basics\n'
            'import ConcreteSpec.Tactics\n'
            'open ConcreteSpec\n'
            'theorem tacticUseControl (x : Option Nat) (y : Nat)\n'
            '    (h : (do let a ← x; pure (a + 1)) = some y) : ∃ a, a + 1 = y := by\n'
            '  crush_option at h\n'
            '  exact ⟨_, h⟩\n'
            'def tacticBaseControl : Name := ⟨"t"⟩\n'
        )
        unused_tactics = 'import ConcreteSpec.Tactics\n' + good
        if not matches(used_tactics, dependencies(used_tactics, temp)):
            raise SystemExit('used ConcreteSpec.Tactics import control rejected')
        if matches(unused_tactics, dependencies(unused_tactics, temp)):
            raise SystemExit('unused ConcreteSpec.Tactics import control accepted')
    print('imports: extra, transitive-only, commented-header, tactics, equation-owner necessity and rewrite controls pass')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--write', action='store_true')
    args = parser.parse_args()
    run(['lake', 'build', 'ConcreteSpec', 'ConcreteSpecEvidence'])
    failed = False
    with tempfile.TemporaryDirectory(prefix='spec-imports-') as tmp:
        temp = Path(tmp) / 'Probe.lean'
        controls(temp)
        for path in proof_paths(ROOT):
            source = path.read_bytes().decode('utf-8')
            try:
                deps = dependencies(source, temp, '.'.join(path.relative_to(ROOT).with_suffix('').parts))
            except LexError as e:
                raise SystemExit(f'imports: {path.relative_to(ROOT)}:{e}') from None
            unneeded = unneeded_owner_imports(source, temp)
            print(f'{path.relative_to(ROOT)}: {", ".join(deps)}', flush=True)
            if not matches(source, deps) or unneeded:
                if args.write:
                    path.write_bytes(rewrite(source, deps, unneeded).encode('utf-8'))
                else:
                    failed = True
                    if unneeded:
                        print(f'  unneeded equation-owner imports: {", ".join(unneeded)}', flush=True)
                    if not matches(source, deps):
                        print('  import header differs from direct constant dependencies', flush=True)
    return int(failed)


if __name__ == '__main__':
    sys.exit(main())
