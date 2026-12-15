"""Check the citation printed by the installed driver on mixed failures."""
import sys
from pathlib import Path
from subprocess import run
from tempfile import TemporaryDirectory

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "lib"))
from line_column import line_column

driver = Path(".lake/build/bin/concrete").resolve()
cases = [
    ("main.con", "let x: u8 = 1; let x {} = x; return 0;", "Slice0Rules.AdmittedProduction@3", "file", "39..40", ""),
    ("main.con", "let Option {} = 1; return 0;", "Slice0Rules.AdmittedProduction@3", "file", "29..30", ""),
    ("main.con", "let Option {} = 1", "Slice0Rules.Parsed@1", "file", "36..37", "unexpected token"),
    ("main.con", "let main {} = 1; return 0;", "Slice0Rules.AdmittedProduction@3", "file", "27..28", ""),
    ("main.con", "let x: u8 = 255 + 1; abort();", "Slice0Rules.AdmittedProduction@3", "file", "39..44", "not supported in slice 0"),
    ("main.con", "return ; @", "Slice0Rules.Lexed@2", "file", "27..28", "unexpected character"),
    ("main.con", "return ;", "Slice0Rules.Parsed@1", "file", "25..26", "unexpected token"),
    ("main.con", "return missing", "Slice0Rules.Parsed@1", "file", "33..34", "unexpected token"),
    ("main.con", "return missing;", "Slice0Rules.LocalBound@1", "file", "25..32", "unknown local 'missing'"),
    ("main.con", "return 255 + 1 @", "Slice0Rules.Lexed@2", "file", "33..34", "unexpected character"),
    ("main.con", "return 255 + 1", "Slice0Rules.Parsed@1", "file", "33..34", "unexpected token"),
    ("main.con", "return 255 + 1;", "Slice0Rules.AdditionFits@1", "file", "29..30",
     "checker refusal: addition at 1:30 (byte 29) is not proved to fit u8"),
    ("main.con", "return 256 + 1;", "Slice0Rules.LiteralTyped@1", "file", "25..28",
     "checker refusal: integer literal at 1:26 (byte 25) does not fit u8"),
    # The binding is named by its spelling at the cited binding span, read from the source.
    ("main.con", "let x: u8 = 1; return 20 + 22;", "Slice0Rules.LocalsUsed@1", "file", "33..48",
     "checker refusal: local binding 'x' at 1:23 (byte 22) is never read"),
    ("main.con", "let x: u8 = 1; let yy: u8 = 2; return 3;", "Slice0Rules.LocalsUsed@1", "file", "49..58",
     "checker refusal: local binding 'yy' at 1:38 (byte 37) is never read"),
    ("main.con", "return 01;", "Slice0Rules.Lexed@2", "file", "26..27", "leading zero"),
    ("main.con", "return 1z;", "Slice0Rules.Lexed@2", "file", "26..27", "invalid integer suffix"),
    ("main.con", r'return "a\q";', "Slice0Rules.Lexed@2", "file", "28..29", "invalid string escape (113)"),
    ("main.con", r"return '\q';", "Slice0Rules.Lexed@2", "file", "27..28", "invalid byte escape (113)"),
    ("main.con", "return '!\0", "Slice0Rules.Lexed@2", "file", "27..28", "invalid source"),
    ("main.con", "return 1i\0", "Slice0Rules.Lexed@2", "file", "27..28", "invalid source"),
    ("main.con", "\ufeffreturn 42;", "Slice0Rules.Lexed@2", "file", "18..21", "invalid source"),
    ("main.con", "return 42u8;", "Slice0Rules.ExpectedTypeLiteral@1", "file", "25..29", ""),
    ("main.con", "return 0x;", "Slice0Rules.Lexed@2", "file", "27..28", "missing digits"),
    ("main.con", "return '!x';", "Slice0Rules.Lexed@2", "file", "27..28", "unterminated byte literal"),
    ("main.con", "return 'é';", "Slice0Rules.Lexed@2", "file", "26..28", "forbidden byte"),
    ("main.con", 'return "é\u2028";', "Slice0Rules.Lexed@2", "file", "28..31", "forbidden string"),
    ("main.con", r'return "é\n\q";', "Slice0Rules.Lexed@2", "file", "31..32", "invalid string escape"),
    ("main.con", "return 1unknown;", "Slice0Rules.Lexed@2", "file", "26..33", "invalid integer suffix"),
    ("main.con", "return " + "1" * 1025 + ";", "Slice0Rules.WithinLimit@1", "file", "1049..1050", "exceeds limit"),
    ("a b.con", "return 0;", "SourcePath.NoSpaces@1", "path", "1..2", ""),
    ("con.con", "return 0;", "SourcePath.NoReservedStem@1", "path", "0..1", ""),
]



def citation_of(rule, domain, path, data, span):
    """The expected citation: a file's span is named by its path, line and column, then its bytes."""
    where = f"{path}:{line_column(data, int(span.split('..')[0]))}" if domain == "file" else domain
    return f"[rule ConcreteSpec.Core.{rule}, {where}, bytes {span}]"


with TemporaryDirectory() as work:
    failures = []
    for path, body, rule, domain, span, detail in cases:
        content = f"fn main() -> u8 {{ {body} }}".encode()
        (Path(work) / path).write_bytes(content)
        result = run([driver, "build", path, "-o", "out"], cwd=work, capture_output=True, text=True)
        citation = citation_of(rule, domain, path, content, span)
        expected_exit = 2 if rule == "Slice0Rules.WithinLimit@1" else 1
        if (result.returncode != expected_exit or result.stdout or result.stderr.count("[rule ") != 1
                or not result.stderr.rstrip().endswith(citation) or detail not in result.stderr):
            failures.append(f"{path} ({body}): expected {detail} {citation}, got {result.stderr.strip()}")
    raw_refusals = [
        # A byte-order mark is cited as its whole scalar, as Concrete.toml's refusal cites it.
        ("bom.con", b"\xef\xbb\xbffn main() -> u8 { return 42; }\n",
         "Slice0Rules.Lexed@2", "file", "0..3", "invalid source"),
        ("bad_utf8.con", b"\xff\n",
         "Slice0Rules.Lexed@2", "file", "0..1", "invalid source"),
    ]
    for path, content, rule, domain, span, detail in raw_refusals:
        (Path(work) / path).write_bytes(content)
        result = run([driver, "build", path, "-o", "out"], cwd=work, capture_output=True, text=True)
        citation = citation_of(rule, domain, path, content, span)
        if (result.returncode != 1 or result.stdout or result.stderr.count("[rule ") != 1
                or not result.stderr.rstrip().endswith(citation) or detail not in result.stderr):
            failures.append(f"{path}: expected {detail} {citation}, got {result.stderr.strip()}")
    # The position itself, written out: on line 1, on a later line, after a CRLF (one line ending),
    # after a lone CR (which the lexer admits between tokens, and which is one line ending too), and
    # after a tab and a two-byte character (the column counts bytes, so 'é' moves it by two).
    positions = [
        ("line 1", b"fn main() -> u8 { return missing; }\n", "LocalBound@1", "1:26, bytes 25..32"),
        ("LF", b"fn main() -> u8 {\n  return missing;\n}\n", "LocalBound@1", "2:10, bytes 27..34"),
        ("CRLF", b"fn main() -> u8 {\r\n  return missing;\r\n}\r\n", "LocalBound@1", "2:10, bytes 28..35"),
        ("tab", b"fn main() -> u8 {\n\treturn missing;\n}\n", "LocalBound@1", "2:9, bytes 26..33"),
        ("two-byte character", 'fn main() -> u8 {\n  return "é" @;\n}\n'.encode(), "Lexed@2", "2:15, bytes 32..33"),
        ("lone CR", b"fn main() -> u8 {\r  return missing;\r}\r", "LocalBound@1", "2:10, bytes 27..34"),
    ]
    for name, content, rule, where in positions:
        (Path(work) / "src").mkdir(exist_ok=True)
        (Path(work) / "src/at.con").write_bytes(content)
        result = run([driver, "build", "src/at.con", "-o", "out"], cwd=work, capture_output=True, text=True)
        citation = f" [rule ConcreteSpec.Core.Slice0Rules.{rule}, src/at.con:{where}]\n"
        if result.returncode != 1 or result.stdout or not result.stderr.endswith(citation):
            failures.append(f"position after {name}: expected {citation.strip()}, got {result.stderr.strip()}")
    # Concrete.toml's positions are read from its own bytes, not the source file's.
    (Path(work) / "src/at.con").write_bytes(b"fn main() -> u8 { return 42; }\n")
    pin = b'language-rules-version = "0.1"'
    manifests = [
        ("LF", pin + b"\n[nope]\n", "SchemaItemKnown@4", "2:2, bytes 32..36"),
        ("CRLF", pin + b"\r\n[nope]\r\n", "SchemaItemKnown@4", "2:2, bytes 33..37"),
        ("two-byte character", pin + '\nx = ["é", 01]\n'.encode(), "SyntaxAccepted@3", "2:12, bytes 42..44"),
    ]
    for name, content, rule, where in manifests:
        (Path(work) / "Concrete.toml").write_bytes(content)
        result = run([driver, "build", "src/at.con", "-o", "out"], cwd=work, capture_output=True, text=True)
        citation = f" [rule ConcreteSpec.Project.Manifest.{rule}, Concrete.toml:{where}]\n"
        if result.returncode != 1 or result.stdout or not result.stderr.endswith(citation):
            failures.append(f"manifest position after {name}: expected {citation.strip()}, got {result.stderr.strip()}")
    (Path(work) / "Concrete.toml").unlink()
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
