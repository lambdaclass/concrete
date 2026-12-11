#!/usr/bin/env python3
"""Trust-boundary regressions; LEAN_LEX_PATH can select a pre-fix lexer."""
import contextlib
import importlib.util
import io
import os
import subprocess
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

spec = importlib.util.spec_from_file_location(
    "lean_lex", os.environ.get("LEAN_LEX_PATH", str(Path(__file__).with_name("lean_lex.py"))))
lexer = importlib.util.module_from_spec(spec)
spec.loader.exec_module(lexer)


class TrustLexer(unittest.TestCase):
    def test_interpolation_comment_spoof(self):
        for gap in (" ", "\n", "/- nested /- comment -/ -/", "-- comment\n"):
            for prefix in ("s!", "m!", "f!"):
                with self.subTest(prefix=prefix, gap=gap), tempfile.TemporaryDirectory() as tmp:
                    source = (f'def a := {prefix}{gap}"{{("/-")}}"\n'
                              'set_option maxRecDepth 100000 in\n'
                              'theorem bad : True := by decide +kernel\n'
                              'example : False := by sorry\n'
                              f'def b := {prefix}{gap}"{{("-/")}}"\n')
                    path = Path(tmp) / "Spoof.lean"
                    path.write_text(source)
                    output = io.StringIO()
                    with contextlib.redirect_stdout(output):
                        rc = lexer.scan(r"\b(set_option|sorry)\b", [path])
                    self.assertEqual(rc, 0)
                    self.assertIn("example : False := by sorry", output.getvalue())
                    self.assertIn("set_option", output.getvalue())
                    self.assertEqual(lexer.count_examples(source), 1)
                    with contextlib.redirect_stdout(io.StringIO()):
                        lexer.examples(tmp, str(Path(tmp) / "out"), ["Spoof.lean"])
                    self.assertIn("noncomputable abbrev", (Path(tmp) / "out/Spoof.lean").read_text())

    def test_lean_accepts_interpolation_boundaries(self):
        # Differential witness: these are Lean terms, not merely invented lexer inputs.
        fixtures = ["import Lean\n"]
        for index, (prefix, gap) in enumerate(
                (p, g) for p in ("s!", "m!", "f!")
                for g in (" ", "\n", "/- nested /- comment -/ -/", "-- comment\n")):
            fixtures.append(f'''namespace Witness{index}
 def a := {prefix}{gap}"{{("/-")}}"
 set_option maxRecDepth 100000 in
 theorem bad : True := by decide +kernel
 example : False := by sorry
 def b := {prefix}{gap}"{{("-/")}}"
end Witness{index}
'''.replace("\n ", "\n"))
        source = "".join(fixtures)
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "Witness.lean"
            path.write_text(source)
            result = subprocess.run(["lake", "env", "lean", str(path)],
                                    text=True, capture_output=True, check=False)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(lexer.count_examples(source), 12)

    def test_ambiguous_or_invalid_literals_fail_closed(self):
        for source in ('def x := "{--"', 'def x := custom "{("/-")}"',
                       'def x := "\\q"', "def x := '\\q'", "def x := 'unterminated",
                       'def x := r##"unterminated"#', 'def x := s!"{1',
                       '/- unterminated', 'def x := "\\\n\ntext"'):
            with self.subTest(source=source), self.assertRaises(lexer.LexError):
                lexer.lex(source)

    def test_literal_boundaries_and_offsets(self):
        source = ('def α\' := 1\n'
                  'def c := [\'{\', \'}\', \'\\\'\', \'\\\\\', \'"\', \'\\x41\', \'\\u0041\']\n'
                  'def d := ⟨\'"\', \'/\'⟩\n'
                  'def r := r##"{ "# /- -- }"##\n'
                  'def s := "gap\\\n  text"\n'
                  'def v := xs[i]\'(by omega)\n'
                  '/- outer /- inner -/ end -/\n'
                  'example : True := by trivial -- comment\n')
        result = lexer.lex(source)
        self.assertEqual(len(result), len(source))
        self.assertEqual([i for i, c in enumerate(source) if c == '\n'],
                         [i for i, c in enumerate(result) if c == '\n'])
        self.assertEqual(lexer.count_examples(source), 1)

    # One Lean term per QUOTE_TOKENS entry, with character literals of the same characters beside it.
    QUOTE_TOKEN_WITNESSES = {
        "]'": "example : Nat := [1, 2][1]'(by decide)",
        "Σ'": "example : Σ' n : Nat, n = n := ⟨0, rfl⟩",
        "×'": "example : Nat ×' Nat := ⟨0, 1⟩",
        "⊕'": "example : Nat ⊕' Nat := PSum.inl 0",
    }

    def test_quote_tokens_are_not_character_literals(self):
        self.assertEqual(set(self.QUOTE_TOKEN_WITNESSES), set(lexer.QUOTE_TOKENS))
        chars = "def c : List Char := [']', 'Σ', '×', '⊕', '\\'']\n"
        source = chars + "".join(w + "\n" for w in self.QUOTE_TOKEN_WITNESSES.values()) \
            + "def h (xs : List Nat) (h : 0 < xs.length) : Nat := xs[0]'h\n"
        result = lexer.lex(source)
        self.assertEqual(len(result), len(source))
        self.assertEqual(lexer.count_examples(source), len(self.QUOTE_TOKEN_WITNESSES))
        # The literals are literals: blanked with literals=False, while every token's `'` stays.
        code = lexer.lex(source, literals=False)
        first = code.splitlines()[0]
        self.assertEqual([c for c in first if c in "'Σ×⊕]"], ["]"])
        for token in lexer.QUOTE_TOKENS:
            self.assertIn(token, code)
        # Elsewhere a `'` after a non-identifier character opens a literal, as in Lean.
        for bad in ("def x := f '(1)", "def x := (1, 'ab')", "def x := 1 +' 2"):
            with self.subTest(source=bad), self.assertRaises(lexer.LexError):
                lexer.lex(bad)
        # Differential witness: Lean accepts the source with no imports, so every token is in
        # Init and so in every lexed file's scope.
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "QuoteTokens.lean"
            path.write_text(source)
            result = subprocess.run(["lake", "env", "lean", str(path)],
                                    text=True, capture_output=True, check=False)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_quote_tokens_match_the_token_table(self):
        # The token table of the library's environment (every scanned source is in the import
        # closure of these roots; Lean and Std give a superset of what any file imports).
        program = ("import Lean\nimport Std\nimport ConcreteSpec\nimport ConcreteSpecEvidence\n"
                   "import Concrete\nopen Lean in\n#eval show CoreM Unit from do\n"
                   "  for t in (Parser.getTokenTable (← getEnv)).values do IO.println s!\"TOKEN\\t{t}\"\n")
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "Tokens.lean"
            path.write_text(program)
            result = subprocess.run(["lake", "env", "lean", str(path)],
                                    text=True, capture_output=True, check=False)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        tokens = [line.split("\t", 1)[1] for line in result.stdout.splitlines()
                  if line.startswith("TOKEN\t")]
        self.assertGreater(len(tokens), 100)
        self.assertIn("]'", tokens)
        quote = {t for t in tokens
                 if any(c == "'" and not lexer._is_lean_ident_rest(t[k - 1])
                        for k, c in enumerate(t) if k > 0)}
        self.assertEqual(quote, set(lexer.QUOTE_TOKENS))
        self.assertEqual([t for t in tokens if t.startswith("'")], [])
        for token in lexer.QUOTE_TOKENS:
            with self.subTest(token=token):
                self.assertEqual(len(token), 2)
                self.assertFalse(lexer._is_lean_ident_rest(token[0]))
                self.assertEqual([t for t in tokens if token[0] in t[1:]], [])

    def test_example_renaming_line_start(self):
        source = '-- example\nexample : True := by trivial\n'
        self.assertEqual(lexer.rename_examples(source, lambda line: f'probe{line}'),
                         '-- example\nnoncomputable abbrev «probe2» : True := by trivial\n')
        for source in (' example : True := by trivial\n',
                       'set_option linter.unusedVariables false in example : True := by trivial\n'):
            with self.subTest(source=source), self.assertRaises(lexer.LexError):
                lexer.rename_examples(source, lambda line: f'probe{line}')

    def test_checks_strings_two_readings(self):
        # ConcreteChecks meta code takes unprefixed interpolated strings (`throwError "…{x}"`).
        source = 'def a := "fn main() -> u8 { return 42; }"\ndef b := throwError "v {(sorry : Nat)}"\n'
        with self.assertRaises(lexer.LexError):
            lexer.lex(source)
        self.assertEqual(lexer.lex(source, two_readings=True), source)
        code = lexer.lex(source, literals=False, two_readings=True)
        self.assertIn(" return 42; }", code)
        self.assertIn("(sorry : Nat)}", code)
        self.assertNotIn("fn main", code)
        # Readings that end apart, or an interpolated reading that fails, are refused.
        for bad in ('def c := "{"\n', 'def c := "{" ++ "}"\n', 'def c := "{"/-"}" -/\n',
                    'def c := "a { b"\n'):
            with self.subTest(bad=bad), self.assertRaises(lexer.LexError):
                lexer.lex(bad, two_readings=True)
        self.assertEqual(lexer.lex('def c := r"{" ++ "}"\n', two_readings=True), 'def c := r"{" ++ "}"\n')
        self.assertEqual(lexer.lex_options("ConcreteChecks/Certificate/Receipt.lean"),
                         {"allow_quotations": True, "two_readings": True})
        self.assertEqual(lexer.lex_options("Concrete/Certificate.lean"),
                         {"allow_quotations": False, "two_readings": False})

    def test_refusal_controls_are_listed(self):
        source = ('/-- error: Unknown identifier `nope` -/\n#guard_msgs in\nexample : Nat := nope\n'
                  '/-- warning: declaration uses `sorry` -/\n#guard_msgs in\nexample : 1 = 2 := sorry\n'
                  '/-- error: e -/\n#guard_msgs (drop warning) in\nexample : True := trivial\n'
                  '/-- warning: w\n---\nerror: e -/\n#guard_msgs in\nexample : True := trivial\n'
                  '/-- error: e -/ -- a comment between\n#guard_msgs in\nexample : True := trivial\n'
                  '#guard_msgs in\nexample : True := trivial\n'
                  'def s : String := "/-- error: e -/\n#guard_msgs in\n"\nexample : True := trivial\n')
        refusals = []
        renamed = lexer.rename_examples(source, lambda line: f"probe{line}", refusals)
        self.assertEqual(refusals, [3])
        self.assertIn("#guard_msgs in\nnoncomputable abbrev «probe3» : Nat := nope\n", renamed)
        self.assertEqual(renamed.count("noncomputable abbrev «probe"), 7)
        self.assertEqual(lexer.rename_examples(source, lambda line: f"probe{line}"), renamed)

    def test_examples_command_error_names_file(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'Bad.lean'
            path.write_text('-- header\n example : True := by trivial\n')
            result = subprocess.run(
                ['python3', lexer.__file__, 'examples', tmp, str(Path(tmp) / 'out'), 'Bad.lean'],
                text=True, capture_output=True)
            self.assertEqual(result.returncode, 3)
            self.assertIn('Bad.lean:2: an `example`', result.stderr)
            self.assertNotIn('Traceback', result.stderr)

    def test_imports_command_lexer_error_names_proof(self):
        # Stub only build/control work; the real per-file checker must catch both
        # malformed lexemes and the shared renamer's line-start rejection.
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'ConcreteSpec/Proofs/Bad.lean'
            path.parent.mkdir(parents=True)
            evidence = Path(tmp) / 'ConcreteSpecEvidence/Fixture.lean'
            evidence.parent.mkdir()
            evidence.write_text('import ConcreteSpec.Spec.Basics\n')
            for body, message in (
                    ('open ConcreteSpec\n example : True := by trivial\n', '3: an `example`'),
                    ('/- unterminated', 'unterminated comment')):
                with self.subTest(body=body):
                    path.write_text('import ConcreteSpec.Spec.Basics\n' + body)
                    code = (
                        'import sys; from pathlib import Path; '
                        f'sys.path.insert(0, {str(Path(__file__).parent)!r}); '
                        'import imports; '
                        f'imports.ROOT = Path({tmp!r}); '
                        'imports.run = lambda command: ""; '
                        'imports.controls = lambda temp: None; '
                        'sys.exit(imports.main())')
                    result = subprocess.run(['python3', '-c', code], text=True, capture_output=True)
                    self.assertNotEqual(result.returncode, 0)
                    self.assertIn('ConcreteSpec/Proofs/Bad.lean:' + message, result.stderr)
                    self.assertNotIn('Traceback', result.stderr)

    def test_module_import_word_boundaries(self):
        modules = {'ConcreteSpec.Spec.Basics'}
        source = ('import ConcreteSpec.Spec.Basics\n'
                  'def importedX := 1\ndef value :=\n  importedX\n')
        self.assertEqual(lexer.module_imports(source, modules)[0], list(modules))
        with self.assertRaises(lexer.LexError):
            lexer.module_imports(source + 'def bad := 0; import ConcreteSpec.Spec.Basics\n', modules)

    def test_trust_scan_distinguishes_import_commands_from_literals(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'Imports.lean'
            path.write_text('import ConcreteSpec.Spec.Basics\n'
                            'def keyword := "import"\n'
                            'def forbidden := "sorry"\n'
                            'import ConcreteSpec.Spec.Scalar\n')
            output = io.StringIO()
            with contextlib.redirect_stdout(output):
                self.assertEqual(lexer.scan(r'\bsorry\b', [path]), 0)
            self.assertEqual(output.getvalue().splitlines(), [
                f'{path}:3: def forbidden := "sorry"',
                f'{path}:4: import ConcreteSpec.Spec.Scalar'])

    def test_compiler_import_graph_and_banned_words(self):
        header = lexer.compiler_header()
        for module, allowed in (("Concrete.Lex", True), ("Lean.Meta.Basic", True),
                                ("LeanCompilerBackend.AMD64", True),
                                ("Std.Data.HashMap.Lemmas", True),
                                ("Std.Data.HashMap", False),
                                ("Std.Data.String.ToNat", False),
                                ("Std.Data.String.ToInt", False), ("Std", False),
                                ("Init", False), ("Lean.DoesNotExist", False),
                                ("ConcreteSpecEvidence", False), ("ConcreteSpecEvidence.Own", False),
                                ("Concrete.DoesNotExist", False)):
            self.assertEqual(bool(header.match("import " + module)), allowed, module)
        self.assertIsNone(lexer.HEADER.match("import Std.Data.HashMap.Lemmas"))
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "C.lean"
            for command in ("import Std", "import ConcreteSpecEvidence", "set_option maxRecDepth 100000", "def bad := sorry"):
                path.write_text('import Concrete.Lex\n' + command + '\n')
                output = io.StringIO()
                with contextlib.redirect_stdout(output):
                    rc = lexer.scan(r"\b(set_option|sorry)\b", [path], header)
                self.assertEqual(rc, 0)
                self.assertIn(command, output.getvalue())

    def test_package_imports_and_embedded_audit(self):
        path = "nix/PackageCli.lean"
        imports = ("import Concrete.Native.Build\nimport NativePolicy\n"
                   "import PolicyAnchor\nimport PackageVersion\n")
        body = "def main : IO Unit := pure ()\n"
        old_audit = (
            "run_cmd\n"
            "  match Concrete.Native.checkSpawnBoundary (← Lean.getEnv) #[``main] with\n"
            "  | .ok () => pure ()\n"
            "  | .error message => Lean.logError message\n"
        )
        for source, rejected in (
            (imports + body, None),
            ("import PolicyPlatform\n" + imports + body, "import PolicyPlatform"),
            (imports + "import Std\n" + body, "import Std"),
            (imports + body + old_audit, "run_cmd"),
            (imports + body + "namespace Shadow\n" + body + old_audit + "end Shadow\n",
             "run_cmd"),
            (imports + body + "#guard_msgs in\n" + old_audit, "run_cmd"),
        ):
            with self.subTest(source=source), patch.object(Path, "read_text", return_value=source):
                output = io.StringIO()
                with contextlib.redirect_stdout(output):
                    self.assertEqual(lexer.scan_compiler(r"\brun_cmd\b", [path]), 0)
                if rejected is None:
                    self.assertEqual(output.getvalue(), "")
                else:
                    self.assertTrue(any(line.startswith(f"{path}:") and rejected in line
                                        for line in output.getvalue().splitlines()))

    def test_package_import_rights_are_file_local(self):
        package_cli = "nix/PackageCli.lean"
        package_main = "nix/PackageMain.lean"
        native_policy = "nix/NativePolicy.lean"
        ordinary = "Concrete/Native/Process.lean"
        for owner, modules in ((package_cli, ("NativePolicy", "PolicyAnchor", "PackageVersion")),
                               (package_main, ("PackageCli",)),
                               (native_policy, ("PolicyPlatform",))):
            for module in modules:
                for path in (package_cli, package_main, native_policy, ordinary):
                    with self.subTest(path=path, module=module):
                        source = f"import {module}\ndef x := 0\n"
                        with patch.object(Path, "read_text", return_value=source):
                            output = io.StringIO()
                            with contextlib.redirect_stdout(output):
                                self.assertEqual(lexer.scan_compiler(r"\bsorry\b", iter([path])), 0)
                        self.assertEqual(bool(output.getvalue()), path != owner)

    def test_compiler_init_attributes(self):
        for source, rejected in (
            ("@[init] def x : IO Unit := pure ()", True),
            ("@[init f] opaque x : Unit", True),
            ("@[builtin_init] def x : IO Unit := pure ()", True),
            ("attribute [inline, /- split -/\n local «init» f] x", True),
            ("attribute [builtin_init] x", True),
            ('def x := "@[init]"', False),
            ("def init := 0\n-- attribute [init] x", False),
        ):
            with self.subTest(source=source), patch.object(Path, "read_text", return_value=source):
                output = io.StringIO()
                with contextlib.redirect_stdout(output):
                    self.assertEqual(lexer.scan_compiler(r"\bsorry\b", ["C.lean"]), 0)
                self.assertEqual(bool(output.getvalue()), rejected)

    def test_tactics_quotations_and_code_pattern(self):
        good_macro = 'namespace ConcreteSpec.Tactics\nmacro "ok_rfl" : tactic => `(tactic| rfl)\nend ConcreteSpec.Tactics\n'
        with self.assertRaises(lexer.LexError):
            lexer.lex(good_macro)
        self.assertIn("rfl", lexer.lex(good_macro, allow_quotations=True))
        for bad_q in (
            'macro "c" : tactic => `(tactic| /- comment -/ rfl)\n',
            'macro "c" : tactic => `(tactic| -- comment\n rfl)\n',
            'macro "u" : tactic => `(tactic| rfl\n',
        ):
            with self.subTest(bad_q=bad_q), self.assertRaises(lexer.LexError):
                lexer.lex(bad_q, allow_quotations=True)
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "T.lean"
            p.write_text(
                'namespace ConcreteSpec.Spec\n'
                'def bad1 : Nat := sorry\n'
                'unsafe def bad2 : Nat := 0\n'
                'def okQuoted : String := "extern"\n'
                'def «unsafe» : Nat := 1\n'
                'end ConcreteSpec.Spec\n'
            )
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                rc = lexer.scan(
                    r'\bsorry\b', [p],
                    header=lexer.HEADER,
                    code_pattern=r'\b(axiom|implemented_by|extern|unsafe)\b',
                )
            self.assertEqual(rc, 0)
            self.assertEqual(out.getvalue().splitlines(), [
                f'{p}:2: def bad1 : Nat := sorry',
                f'{p}:3: unsafe def bad2 : Nat := 0',
            ])

    def test_scan_tactics_whitelist_accepts_pure_templates(self):
        good = (
            'import ConcreteSpec.Tactics.Option\n'
            '/-! doc comment with do and Lean.Syntax.node ignored -/\n'
            'namespace ConcreteSpec.Tactics\n'
            'syntax (name := my_named) "my_named" ("[" ident,* "]")? ("at " (ident <|> "*"))? : tactic\n'
            'syntax "my_plain" ident : tactic\n'
            'macro "my_rfl" : tactic => `(tactic| rfl)\n'
            'macro "my_exact " h:ident : tactic => `(tactic| exact $h:term)\n'
            'macro_rules\n'
            '  | `(tactic| my_named) => `(tactic| rfl)\n'
            '  | `(tactic| my_named [$fs:ident,*] at $h:ident) =>\n'
            '    `(tactic| (try unfold $fs:ident* at $h:term; try simp only [$[$fs:term],*] at $h:term))\n'
            'end ConcreteSpec.Tactics\n'
        )
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "Good.lean"
            p.write_text(good)
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                rc = lexer.scan_tactics(r'\b(sorry|set_option|do)\b', [p],
                                        code_pattern=r'\b(axiom|implemented_by|extern|unsafe)\b')
            self.assertEqual(rc, 0)
            self.assertEqual(out.getvalue(), "")

    def test_scan_tactics_whitelist_refuses_meta_and_non_tactic_forms(self):
        cases = [
            ("command_macro", 'macro "c" : command => `(command| #check 0)'),
            ("command_macro_tac_rhs", 'macro "c" : command => `(tactic| rfl)'),
            ("term_macro", 'macro "t" : term => `(term| 0)'),
            ("attr_macro", 'macro "a" : attr => `(attr| simp)'),
            ("syntax_command", 'syntax "c" : command'),
            ("syntax_qualified_name", 'syntax (name := Lean.Parser.Command.eval) "c" : tactic'),
            ("elab", 'elab "e" : tactic => pure ()'),
            ("elab_rules", 'elab_rules | `(tactic| rfl) => pure ()'),
            ("do_rhs", 'macro "d" : tactic => do `(tactic| rfl)'),
            ("hand_syntax_node", 'macro "n" : tactic => pure ⟨Lean.Syntax.node .none .anonymous #[]⟩'),
            ("dot_antiquot_escape", 'macro "a" : tactic => `(tactic| $(⟨.node .none (.str .anonymous ("set_" ++ "option")) #[]⟩))'),
            ("token_antiquot", 'macro "ta" : tactic => `(tactic| rfl%$(x))'),
            ("double_backtick", 'macro "db" : tactic => ``(tactic| rfl)'),
            ("nested_quotation", 'macro "nq" : tactic => `(tactic| exact `(command| #check 0))'),
            ("unbound_rhs_var", 'macro "ub" : tactic => `(tactic| exact $x)'),
            ("trailing_rhs_combinator", 'macro "tr" : tactic => `(tactic| rfl) <|> `(tactic| trivial)'),
            ("macro_rules_cmd_lhs", 'macro_rules | `(command| c) => `(tactic| rfl)'),
            ("macro_rules_cmd_rhs", 'macro_rules | `(tactic| c) => `(command| #check 0)'),
            ("macro_rules_do_rhs", 'macro_rules | `(tactic| c) => do `(tactic| rfl)'),
            ("quot_set_option", 'macro "qo" : tactic => `(tactic| set_option maxRecDepth 10 in rfl)'),
            ("quot_eval", 'macro "qe" : tactic => `(tactic| #eval 1)'),
            ("quot_run_tac", 'macro "qt" : tactic => `(tactic| run_tac pure ())'),
            ("quot_run_cmd", 'macro "qc" : tactic => `(tactic| run_cmd pure ())'),
            ("quot_native_decide", 'macro "qn" : tactic => `(tactic| native_decide)'),
            ("quot_interp_string", 'macro "qi" : tactic => `(tactic| exact s!"{(")")}")'),
            ("unicode_prime_trailing_rhs", 'macro "up" : tactic => `(tactic| intro α\') <|> `(tactic| rfl)'),
            ("def_in_tactics", 'def helper : Nat := 0'),
            ("example_in_tactics", 'example : 1 = 1 := rfl'),
        ]
        with tempfile.TemporaryDirectory() as tmp:
            for name, body in cases:
                with self.subTest(case=name):
                    p = Path(tmp) / f"{name}.lean"
                    p.write_text(f'namespace ConcreteSpec.Tactics\n{body}\nend ConcreteSpec.Tactics\n')
                    out = io.StringIO()
                    with contextlib.redirect_stdout(out):
                        rc = lexer.scan_tactics(r'\b(sorry|native_decide|set_option|run_tac|run_cmd|do)\b|#eval\b', [p])
                    self.assertEqual(rc, 0)
                    self.assertIn("tactics whitelist:", out.getvalue(), f"{name} was not rejected by whitelist")

        for bad_imp in ('import Lean\n', 'import Lean.Elab\n', 'import Lean.Meta\n',
                        'import ConcreteSpec.Tactics\n', 'import ConcreteSpec.Spec.Basics\n'):
            with self.subTest(bad_imp=bad_imp.strip()), tempfile.TemporaryDirectory() as tmp:
                p = Path(tmp) / "BadImp.lean"
                p.write_text(bad_imp + 'namespace ConcreteSpec.Tactics\nend ConcreteSpec.Tactics\n')
                out = io.StringIO()
                with contextlib.redirect_stdout(out):
                    rc = lexer.scan_tactics(r'\bsorry\b', [p])
                self.assertEqual(rc, 0)
                self.assertTrue(out.getvalue().strip(), f"{bad_imp.strip()} was not rejected")


if __name__ == "__main__":
    unittest.main()
