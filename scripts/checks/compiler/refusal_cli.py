"""Check the citation printed by the installed driver on mixed failures."""
from pathlib import Path
from subprocess import run
from tempfile import TemporaryDirectory

driver = Path(".lake/build/bin/concrete").resolve()
cases = [
    ("main.con", "let x: u8 = 1; let x {} = x; return 0;", "Slice0Rules.AdmittedProduction@3", "file 0", "39..40", ""),
    ("main.con", "let Option {} = 1; return 0;", "Slice0Rules.AdmittedProduction@3", "file 0", "29..30", ""),
    ("main.con", "let Option {} = 1", "Slice0Rules.Parsed@1", "file 0", "36..37", "unexpected token"),
    ("main.con", "let main {} = 1; return 0;", "Slice0Rules.AdmittedProduction@3", "file 0", "27..28", ""),
    ("main.con", "let x: u8 = 255 + 1; abort();", "Slice0Rules.AdmittedProduction@3", "file 0", "39..44", "not supported in slice 0"),
    ("main.con", "return ; @", "Slice0Rules.Lexed@2", "file 0", "27..28", "unexpected character"),
    ("main.con", "return ;", "Slice0Rules.Parsed@1", "file 0", "25..26", "unexpected token"),
    ("main.con", "return missing", "Slice0Rules.Parsed@1", "file 0", "33..34", "unexpected token"),
    ("main.con", "return missing;", "Slice0Rules.LocalBound@1", "file 0", "25..32", "unknown local 'missing'"),
    ("main.con", "return 255 + 1 @", "Slice0Rules.Lexed@2", "file 0", "33..34", "unexpected character"),
    ("main.con", "return 255 + 1", "Slice0Rules.Parsed@1", "file 0", "33..34", "unexpected token"),
    ("main.con", "return 255 + 1;", "Slice0Rules.AdditionFits@1", "file 0", "29..30",
     "checker refusal: addition at 1:30 (byte 29) is not proved to fit u8"),
    ("main.con", "return 256 + 1;", "Slice0Rules.LiteralTyped@1", "file 0", "25..28",
     "checker refusal: integer literal at 1:26 (byte 25) does not fit u8"),
    # The binding is named by its spelling at the cited binding span, read from the source.
    ("main.con", "let x: u8 = 1; return 20 + 22;", "Slice0Rules.LocalsUsed@1", "file 0", "33..48",
     "checker refusal: local binding 'x' at 1:23 (byte 22) is never read"),
    ("main.con", "let x: u8 = 1; let yy: u8 = 2; return 3;", "Slice0Rules.LocalsUsed@1", "file 0", "49..58",
     "checker refusal: local binding 'yy' at 1:38 (byte 37) is never read"),
    ("main.con", "return 01;", "Slice0Rules.Lexed@2", "file 0", "26..27", "leading zero"),
    ("main.con", "return 1z;", "Slice0Rules.Lexed@2", "file 0", "26..27", "invalid integer suffix"),
    ("main.con", r'return "a\q";', "Slice0Rules.Lexed@2", "file 0", "28..29", "invalid string escape (113)"),
    ("main.con", r"return '\q';", "Slice0Rules.Lexed@2", "file 0", "27..28", "invalid byte escape (113)"),
    ("main.con", "return '!\0", "Slice0Rules.Lexed@2", "file 0", "27..28", "invalid source"),
    ("main.con", "return 1i\0", "Slice0Rules.Lexed@2", "file 0", "27..28", "invalid source"),
    ("main.con", "\ufeffreturn 42;", "Slice0Rules.Lexed@2", "file 0", "18..21", "invalid source"),
    ("main.con", "return 42u8;", "Slice0Rules.ExpectedTypeLiteral@1", "file 0", "25..29", ""),
    ("main.con", "return 0x;", "Slice0Rules.Lexed@2", "file 0", "27..28", "missing digits"),
    ("main.con", "return '!x';", "Slice0Rules.Lexed@2", "file 0", "27..28", "unterminated byte literal"),
    ("main.con", "return 'é';", "Slice0Rules.Lexed@2", "file 0", "26..28", "forbidden byte"),
    ("main.con", 'return "é\u2028";', "Slice0Rules.Lexed@2", "file 0", "28..31", "forbidden string"),
    ("main.con", r'return "é\n\q";', "Slice0Rules.Lexed@2", "file 0", "31..32", "invalid string escape"),
    ("main.con", "return 1unknown;", "Slice0Rules.Lexed@2", "file 0", "26..33", "invalid integer suffix"),
    ("main.con", "return " + "1" * 1025 + ";", "Slice0Rules.WithinLimit@1", "file 0", "1049..1050", "exceeds limit"),
    ("a b.con", "return 0;", "SourcePath.NoSpaces@1", "path", "1..2", ""),
    ("con.con", "return 0;", "SourcePath.NoReservedStem@1", "path", "0..1", ""),
]

with TemporaryDirectory() as work:
    failures = []
    for path, body, rule, domain, span, detail in cases:
        (Path(work) / path).write_text(f"fn main() -> u8 {{ {body} }}")
        result = run([driver, "build", path, "-o", "out"], cwd=work, capture_output=True, text=True)
        citation = f"[rule ConcreteSpec.Core.{rule}, {domain}, bytes {span}]"
        expected_exit = 2 if rule == "Slice0Rules.WithinLimit@1" else 1
        if (result.returncode != expected_exit or result.stdout or result.stderr.count("[rule ") != 1
                or not result.stderr.rstrip().endswith(citation) or detail not in result.stderr):
            failures.append(f"{path} ({body}): expected {detail} {citation}, got {result.stderr.strip()}")
    raw_refusals = [
        # A byte-order mark is cited as its whole scalar, as Concrete.toml's refusal cites it.
        ("bom.con", b"\xef\xbb\xbffn main() -> u8 { return 42; }\n",
         "Slice0Rules.Lexed@2", "file 0", "0..3", "invalid source"),
        ("bad_utf8.con", b"\xff\n",
         "Slice0Rules.Lexed@2", "file 0", "0..1", "invalid source"),
    ]
    for path, content, rule, domain, span, detail in raw_refusals:
        (Path(work) / path).write_bytes(content)
        result = run([driver, "build", path, "-o", "out"], cwd=work, capture_output=True, text=True)
        citation = f"[rule ConcreteSpec.Core.{rule}, {domain}, bytes {span}]"
        if (result.returncode != 1 or result.stdout or result.stderr.count("[rule ") != 1
                or not result.stderr.rstrip().endswith(citation) or detail not in result.stderr):
            failures.append(f"{path}: expected {detail} {citation}, got {result.stderr.strip()}")
    # Valid CRLF whitespace must compile on both backends and exit 42.
    (Path(work) / "crlf.con").write_bytes(b"fn main() -> u8 {\r\n  return 42;\r\n}\r\n")
    crlf_build = run([driver, "build", "crlf.con", "-o", "crlf-out"], cwd=work, capture_output=True, text=True)
    # Build stderr may carry host-toolchain warnings (the macOS nix cc-wrapper); the judgment is "no refusal".
    if crlf_build.returncode != 0 or "[rule " in crlf_build.stderr:
        failures.append(f"crlf.con: expected build success, got rc={crlf_build.returncode} stderr={crlf_build.stderr.strip()}")
    else:
        for exe in ("llvm.exe", "lcb.exe"):
            exe_res = run([Path(work) / "crlf-out" / exe], capture_output=True)
            if exe_res.returncode != 42 or exe_res.stdout or exe_res.stderr:
                failures.append(f"crlf.con ({exe}): expected exit 42 with empty streams, got rc={exe_res.returncode}")
    if failures:
        raise SystemExit("\n".join(failures))
