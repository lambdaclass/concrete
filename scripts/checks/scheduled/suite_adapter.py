"""Single inventory, execution and reporting contract for scheduled test modules."""
import ast
import json
import os
from pathlib import Path
import runpy
import sys
import tempfile
import unittest
from process_adapter import process_run


def inventory(suite):
    for item in suite:
        if isinstance(item, unittest.TestSuite):
            yield from inventory(item)
        else:
            yield item


def execute(namespace, module, destination):
    loaded = type(sys)(module)
    loaded.__dict__.update(namespace)
    suite = unittest.defaultTestLoader.loadTestsFromModule(loaded)
    tests = list(inventory(suite))
    def identity(test):
        parts = test.id().split('.')
        return '.'.join([module, *parts[-2:]])
    expected = sorted(identity(test) for test in tests)
    # Source definitions independently witness completeness, even if load_tests
    # truncates both execution paths in the same way.
    tree = ast.parse(Path(namespace['__file__']).read_text())
    declared = {f'{module}.{cls.name}.{method.name}' for cls in tree.body
                if isinstance(cls, ast.ClassDef) for method in cls.body
                if isinstance(method, (ast.FunctionDef, ast.AsyncFunctionDef))
                and method.name.startswith('test_')}
    class Results(unittest.TextTestResult):
        def __init__(self, *args):
            super().__init__(*args)
            self.started = []
            self.outcomes = []
        def startTest(self, test):
            self.started.append(identity(test))
            super().startTest(test)
        def stopTest(self, test):
            super().stopTest(test)
            status = ('ERROR' if any(t is test for t, _ in self.errors) else
                      'FAIL' if any(t is test for t, _ in self.failures) else 'PASS')
            if not any(row[0] == identity(test) for row in self.outcomes):
                self.outcomes.append([identity(test), status])
        def addSkip(self, test, reason):
            super().addSkip(test, reason)
            self.outcomes.append([identity(test), 'SKIP', reason])
        def addExpectedFailure(self, test, err):
            super().addExpectedFailure(test, err)
            self.outcomes.append([identity(test), 'EXPECTED_FAILURE'])
        def addUnexpectedSuccess(self, test):
            super().addUnexpectedSuccess(test)
            self.outcomes.append([identity(test), 'UNEXPECTED_SUCCESS'])
    result = unittest.TextTestRunner(resultclass=Results).run(unittest.TestSuite(tests))
    report = dict(inventory=expected, ran=sorted(result.started),
                  complete=bool(expected) and declared.issubset(expected)
                  and len(expected) == len(set(expected)),
                  outcomes=sorted(result.outcomes), success=result.wasSuccessful())
    Path(destination).write_text(json.dumps(report))
    return int(not result.wasSuccessful())


def direct_main():
    namespace = vars(sys.modules['__main__'])
    module = Path(namespace['__file__']).stem
    if len(sys.argv) == 3 and sys.argv[1] == '--scheduled-report':
        sys.exit(execute(namespace, module, sys.argv[2]))
    with tempfile.TemporaryDirectory() as scratch:
        sys.exit(execute(namespace, module, str(Path(scratch) / 'report.json')))


def check_module(path, environment):
    path = Path(path).resolve()
    module = path.stem
    reports = []
    with tempfile.TemporaryDirectory() as scratch:
        for mode in ('direct', 'discovery'):
            destination = Path(scratch) / (mode + '.json')
            argv = ([str(path), '--scheduled-report', str(destination)] if mode == 'direct'
                    else [str(Path(__file__).resolve()), '--discover', str(path), str(destination)])
            bootstrap = ('import sys, runpy; sys.path.insert(0, sys.argv[1]); '
                         'sys.argv = sys.argv[2:]; runpy.run_path(sys.argv[0], run_name="__main__")')
            result = process_run([sys.executable, '-I', '-c', bootstrap,
                                  str(Path(__file__).resolve().parent), *argv], env=environment,
                                 capture_output=True, text=True, timeout=40)
            if not destination.exists():
                raise ValueError(f'FAIL scheduled inventory: module failed {module} {mode}')
            reports.append((result.returncode, json.loads(destination.read_text())))
        direct, discovered = [report for _, report in reports]
        for mode, (rc, report) in zip(('direct', 'discovery'), reports):
            if rc or not report['success']:
                raise ValueError(f'FAIL scheduled inventory: module failed {module} {mode}')
        if (direct['inventory'] != discovered['inventory'] or
                direct['ran'] != discovered['ran']):
            raise ValueError(f'FAIL scheduled inventory: direct/discovery mismatch {module}')
        for mode, (rc, report) in zip(('direct', 'discovery'), reports):
            if not report['complete'] or report['inventory'] != report['ran']:
                raise ValueError(f'FAIL scheduled inventory: incomplete module {module} {mode}')
        if direct['outcomes'] != discovered['outcomes']:
            raise ValueError(f'FAIL scheduled inventory: direct/discovery results mismatch {module}')
        return discovered['outcomes']


if __name__ == '__main__':
    if len(sys.argv) == 3 and sys.argv[1] == '--check':
        try:
            check_module(sys.argv[2], dict(os.environ))
        except ValueError as error:
            print(str(error))
            sys.exit(1)
        sys.exit(0)
    if len(sys.argv) == 4 and sys.argv[1] == '--discover':
        path = Path(sys.argv[2])
        sys.path.insert(0, str(path.parent))
        sys.exit(execute(runpy.run_path(str(path), run_name=path.stem), path.stem, sys.argv[3]))
    from suite_adapter import direct_main
    direct_main()
