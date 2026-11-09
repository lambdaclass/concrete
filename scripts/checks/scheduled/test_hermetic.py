"""The environment control must detect changed outcomes, not merely two exits."""
from process_adapter import process_run
import unittest
from hermetic_suite import compare, compare_canary, environments, PREFIXES


class Hermeticity(unittest.TestCase):
    def test_planted_result_drift(self):
        with self.assertRaisesRegex(ValueError, '^FAIL scheduled hermeticity: clean and hostile test results differ$'):
            compare([['planted', 'PASS']], [['planted', 'FAIL']])

    def test_foreign_namespace_inventory(self):
        clean, hostile = environments({'GITHUB_NEW_KEY': 'caller', 'PATH': '/runtime'})
        self.assertEqual(clean, {'PATH': '/runtime'})
        self.assertEqual(hostile['GITHUB_NEW_KEY'], 'foreign/GITHUB_NEW_KEY')
        for key in ('GITHUB_REPOSITORY', 'GITHUB_RUN_ID', 'GITHUB_RUN_ATTEMPT',
                    'SELECTED_SHA', 'SELECTED_TIER', 'SCHEDULED_ATTEMPT_ID',
                    'SCHEDULED_OUTCOME_FILE', 'RUNNER_NAME', 'RUNNER_ENVIRONMENT'):
            self.assertEqual(hostile[key], 'foreign/' + key)
        for prefix in PREFIXES:
            self.assertEqual(hostile[prefix + 'FOREIGN_CONTROL'], 'foreign/' + prefix + 'FOREIGN_CONTROL')

    def test_entry_environment_preserves_selected_git(self):
        import os
        from pathlib import Path
        import subprocess
        import sys
        import tempfile
        with tempfile.TemporaryDirectory() as scratch:
            shim = Path(scratch) / 'git'
            shim.write_text('#!/bin/sh\nprintf "selected gate git\\n"\n')
            shim.chmod(0o755)
            environment = dict(os.environ, PATH=scratch + os.pathsep + os.environ['PATH'],
                               GIT_DIR='/foreign', SELECTED_SHA='foreign')
            program = ("import sys; sys.path.insert(0, sys.argv[1]); import protocol; "
                       "assert not hasattr(protocol, 'GIT_ENVIRONMENT'); "
                       "assert sys.stdin.buffer.read() == b''; "
                       "print(protocol.git('--version'))")
            result = process_run([sys.executable, '-I', '-c', program, str(Path(__file__).resolve().parent)],
                                    env=environment, text=True, capture_output=True, timeout=10, check=True)
            self.assertEqual(result.stdout, 'selected gate git\n')

    def test_planted_canary_index_corruption(self):
        with self.assertRaisesRegex(ValueError, '^FAIL scheduled hermeticity: canary repository changed$'):
            compare_canary({'.git/index': b'original'}, {'.git/index': b'corrupted'})


class InventoryControls(unittest.TestCase):
    def test_premature_dispatch(self):
        import os
        from pathlib import Path
        import tempfile
        from suite_adapter import check_module
        root = Path(__file__).resolve().parent
        for module, boundary in [('test_observe', 'MergeHistory'), ('test_protocol', 'ExplicitIdentity')]:
            with self.subTest(module=module), tempfile.TemporaryDirectory() as scratch:
                path = Path(scratch) / (module + '.py')
                source = (root / path.name).read_text()
                source = source.replace('class ' + boundary,
                    "if __name__ == '__main__':\n    from suite_adapter import direct_main\n    direct_main()\n\nclass " + boundary, 1)
                # The isolated source retains the real fixture imports, never edits
                # the working module or substitutes an import-only observation.
                source = 'import sys\nsys.path.insert(0, ' + repr(str(root)) + ')\n' + source
                path.write_text(source)
                import sys
                result = process_run([sys.executable, '-I', '-c',
                    'import sys, runpy; sys.path.insert(0, sys.argv[1]); sys.argv = sys.argv[2:]; runpy.run_path(sys.argv[0], run_name="__main__")',
                    str(root), str(root / 'suite_adapter.py'), '--check', str(path)],
                    env=dict(os.environ), capture_output=True, text=True, timeout=15)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertEqual(result.stdout, 'FAIL scheduled inventory: direct/discovery mismatch ' + module + '\n')
                self.assertEqual(result.stderr, '')

    def test_empty_truncated_and_failed_modules(self):
        import os
        from pathlib import Path
        import tempfile
        from suite_adapter import check_module
        cases = [('', 'incomplete module'),
                 ('class Example(unittest.TestCase):\n def test_hidden(self): pass\ndef load_tests(loader, tests, pattern): return unittest.TestSuite()\n', 'incomplete module'),
                 ('class Example(unittest.TestCase):\n def test_failure(self): self.fail("planted failure")\n', 'module failed'),
                 ('class Example(unittest.TestCase):\n def test_first(self): pass\n def test_hidden(self): pass\ndef load_tests(loader, tests, pattern): return unittest.TestSuite([Example("test_first")])\n', 'incomplete module'),
                 ('raise RuntimeError("planted import failure")\n', 'module failed')]
        root = Path(__file__).resolve().parent
        for body, diagnostic in cases:
            with self.subTest(diagnostic=diagnostic), tempfile.TemporaryDirectory() as scratch:
                path = Path(scratch) / 'test_planted.py'
                path.write_text('import sys, unittest\nsys.path.insert(0, ' + repr(str(root)) + ')\n' + body +
                    "\nif __name__ == '__main__':\n from suite_adapter import direct_main\n direct_main()\n")
                with self.assertRaisesRegex(ValueError, '^FAIL scheduled inventory: ' + diagnostic + ' test_planted direct$'):
                    check_module(path, dict(os.environ))


    def test_skips_and_normalized_ids(self):
        import os
        from pathlib import Path
        import tempfile
        from suite_adapter import check_module
        root = Path(__file__).resolve().parent
        with tempfile.TemporaryDirectory() as scratch:
            path = Path(scratch) / 'test_skipped.py'
            path.write_text('import sys, unittest\nsys.path.insert(0, ' + repr(str(root)) + ')\n' +
                'class Example(unittest.TestCase):\n @unittest.skip("planted skip")\n def test_skip(self): pass\n' +
                "\nif __name__ == '__main__':\n from suite_adapter import direct_main\n direct_main()\n")
            self.assertEqual(check_module(path, dict(os.environ)),
                [['test_skipped.Example.test_skip', 'SKIP', 'planted skip']])


if __name__ == '__main__':
    from suite_adapter import direct_main
    direct_main()
