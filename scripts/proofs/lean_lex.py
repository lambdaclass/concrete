#!/usr/bin/env python3
"""A lexer for Lean sources, shared by the specification and compiler trust checks.

`lex(src)` returns `src` with every comment (nested `/- -/`, `--`) blanked to spaces, newlines kept,
so offsets and line numbers are the source's. Everything else is kept, string literals included.
It follows Lean's literal forms, so no comment delimiter inside a literal starts a comment: a
string with its escapes, raw strings r"…" and r#"…"#, character literals and quoted names «…».
A `'` right after one of the QUOTE_TOKENS' first characters belongs to that token, as in Lean's
longest-match tokenizer (`xs[i]'h`, `Σ' x, p`, `α ×' β`, `α ⊕' β`); anywhere else after a
non-identifier character it opens a character literal, exactly one character or escape long.
Whether a string interpolates depends on the parser, not the lexer, so interpolation is admitted
only after `s!`, `m!` or `f!`, allowing Lean whitespace and comments. Their `{ }` code,
with its own strings and comments, is lexed recursively; and any other string holding `{` is an error. An unterminated string,
comment, interpolation or name is an error too, and so is a syntax quotation `(…) (whose comments are
syntax data; the library runs no meta code): the lexer fails closed, never skips.
`comment_spans(src)` gives the top-level comments (the owner view, scripts/spec/lean_site.py, takes
its doc blocks from them, so a doc comment inside an ordinary comment or a string is not one).

Commands (exit 3 when a source cannot be read or lexed):

  scan RE FILE...          `file:line: text` for every match of RE (over the whole lexed text,
                           reported at the line where it starts) and for every `import` outside
                           the header, which must be lines `import ConcreteSpec[.M…]`, one
                           module each, ended by a command at column 0
  examples SRC DST FILE... copies each FILE (a path relative to SRC) to DST with every `example`
                           command turned into `noncomputable abbrev «⟪example⟫FILE:LINE»` (no space,
                           so listings split on spaces stay sound), so the kernel's view of it
                           stays in the environment; prints the count. Every
                           `example` token must start a line.
"""
import json, os, re, shlex, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

EXAMPLE_MARK = "⟪example⟫"


class LexError(Exception):
    pass


# The tokens of the pinned toolchain's token table in which `'` follows a non-identifier character.
# Lean's tokenizer matches the longest token at a token start and checks for a character literal
# only at a token start, so in `xs[i]'h` the `'` is part of the token `]'`, not a literal. Each of
# these tokens is two characters long and its first character occurs in no token at a later
# position, so that character always starts a token and a `'` right after it is that token's.
# test_lean_lex.py derives the table from the toolchain and the library's environment and fails
# on any difference (a new such token, a longer one, or one that is not in every file's scope).
QUOTE_TOKENS = frozenset({"]'", "Σ'", "×'", "⊕'"})


def is_tactics_path(path):
    """True for tactic-family modules under `ConcreteSpec/Tactics/` (not the root barrel)."""
    parts = Path(path).parts
    return len(parts) >= 3 and parts[0] == "ConcreteSpec" and parts[1] == "Tactics"


def _is_lean_ident_rest(ch):
    """Init.Meta.Defs.isIdRest; Python's Unicode isalnum is broader than Lean's."""
    v = ord(ch)
    return (ch.isascii() and ch.isalnum()) or ch in "_'!?." or (
        0x3b1 <= v <= 0x3c9 and v != 0x3bb or
        0x391 <= v <= 0x3a9 and v not in (0x3a0, 0x3a3) or
        any(a <= v <= b for a, b in ((0x3ca, 0x3fb), (0x1f00, 0x1ffe),
            (0x2100, 0x214f), (0x1d49c, 0x1d59f), (0x100, 0x17f),
            (0x2080, 0x2089), (0x2090, 0x209c), (0x1d62, 0x1d6a))) or
        0xc0 <= v <= 0xff and v not in (0xd7, 0xf7) or v == 0x2c7c)


def lex(src, spans=None, literals=True, allow_quotations=False, quot_spans=None, keep_quoted_names=False):
    """`src` with its comments blanked; when `spans` is a list, each top-level comment's
    (start, end) offsets are appended to it (a comment nested in another is part of that one).
    With `literals=False`, string, character and name literals are blanked too (code tokens only).
    With `allow_quotations=True` (used only for `ConcreteSpec/Tactics/`), balanced syntax
    quotations `` `(…) `` and ``` ``(…) ``` are lexed with their code tokens kept visible and
    comments inside quotations refused fail-closed; when `quot_spans` is a list, each top-level
    quotation's exact `(start, end)` offsets are appended to it."""
    n, out = len(src), []

    def emit(text, literal=False):
        if literal and not literals:
            text = "".join("\n" if ch == "\n" else " " for ch in text)
        out.append(text)

    def ident(i):                                     # src[i] continues an identifier
        if i < 0: return False
        return _is_lean_ident_rest(src[i])

    def comment(i):                                   # at "/-": blank to the matching "-/"
        start, depth = i, 0
        while i < n:
            if src.startswith("/-", i): depth += 1; out.append("  "); i += 2
            elif src.startswith("-/", i):
                depth -= 1; out.append("  "); i += 2
                if depth == 0:
                    if spans is not None: spans.append((start, i))
                    return i
            else: out.append("\n" if src[i] == "\n" else " "); i += 1
        raise LexError("unterminated comment")

    def escape(i, in_string, interp=False):
        # Lean.Parser.Basic.quotedCharCoreFn and stringGapFn (pinned toolchain).
        j = i + 1
        if j >= n: raise LexError("unterminated escape")
        c = src[j]
        if c in "\\\"'rnt" or (interp and c == "{"): return j + 1
        width = {"x": 2, "u": 4}.get(c)
        if width is not None:
            end = j + 1 + width
            if end <= n and re.fullmatch(r"[0-9a-fA-F]+", src[j + 1:end]): return end
            raise LexError("invalid hexadecimal escape")
        if in_string and c == "\n":
            j += 1
            while j < n and src[j] in " \t\r": j += 1
            if j < n and src[j] == "\n": raise LexError("additional newline in string gap")
            return j
        raise LexError("invalid escape")

    def string(i, interp=False):                      # at '"'
        emit('"', True); i += 1
        while i < n:
            c = src[i]
            if c == "\\":
                j = escape(i, True, interp); emit(src[i:j], True); i = j
            elif c == '"': emit(c, True); return i + 1
            elif c == "{" and interp: emit(c, True); i = code(i + 1, True)
            elif c == "{": raise LexError("ambiguous interpolation in an ordinary string; use a raw string")
            else: emit(c, True); i += 1
        raise LexError("unterminated string")

    def raw(i):                                       # at 'r' of r#*"
        j = i + 1
        while j < n and src[j] == "#": j += 1
        close = '"' + "#" * (j - i - 1)
        k = src.find(close, j + 1)
        if k < 0: raise LexError("unterminated raw string")
        emit(src[i:k + len(close)], True); return k + len(close)

    def quotation(i):                                 # at "`(" or "``(": balanced parens, no comments
        start_line = src.count("\n", 0, i) + 1
        prefix_len = 2 if src.startswith("`(", i) else 3
        out.append(src[i:i + prefix_len]); i += prefix_len
        depth, prefix = 1, False
        while i < n and depth > 0:
            c = src[i]
            if not (c in " \t\r\n\"" or src.startswith(("s!", "m!", "f!"), i)):
                prefix = False
            if src.startswith("/-", i) or src.startswith("--", i):
                raise LexError(f"line {src.count(chr(10), 0, i) + 1}: comment inside syntax quotation")
            elif c in " \t\r\n": out.append(c); i += 1
            elif src[i:i + 2] in ("s!", "m!", "f!") and not ident(i - 1):
                out.append(src[i:i + 2]); i += 2; prefix = True
            elif c == '"': i = string(i, prefix); prefix = False
            elif c == "«":
                k = src.find("»", i + 1)
                if k < 0: raise LexError("unterminated «name»")
                emit(src[i:k + 1], not keep_quoted_names); i = k + 1
            elif c == "r" and not ident(i - 1) and re.match(r'r#*"', src[i:]): i = raw(i)
            elif c == "'" and i > 0 and src[i - 1] + c in QUOTE_TOKENS:
                out.append(c); i += 1; prefix = False
            elif c == "'" and not ident(i - 1):
                j = escape(i + 1, False) if i + 1 < n and src[i + 1] == "\\" else i + 2
                if j >= n or src[j] != "'": raise LexError(f"unclassified character literal at line {src.count(chr(10), 0, i) + 1}")
                emit(src[i:j + 1], True); i = j + 1; prefix = False
            elif c == "(": depth += 1; out.append(c); i += 1
            elif c == ")": depth -= 1; out.append(c); i += 1
            else: out.append(c); i += 1
        if depth != 0: raise LexError(f"line {start_line}: unterminated syntax quotation")
        return i

    def code(i, inner):                               # inner: inside an interpolation, stop at its '}'
        depth, prefix = 0, False
        while i < n:
            c = src[i]
            if not (c in " \t\r\n\"" or src.startswith(("/-", "--", "s!", "m!", "f!"), i)):
                prefix = False
            if src.startswith("/-", i): i = comment(i)
            elif src.startswith("--", i):
                j = src.find("\n", i); j = n if j < 0 else j; out.append(" " * (j - i)); i = j
            elif c in " \t\r\n": out.append(c); i += 1
            elif src[i:i + 2] in ("s!", "m!", "f!") and not ident(i - 1):
                out.append(src[i:i + 2]); i += 2; prefix = True
            elif c == '"': i = string(i, prefix); prefix = False
            elif c == "«":                            # a quoted name part: no comment inside it
                k = src.find("»", i + 1)
                if k < 0: raise LexError("unterminated «name»")
                emit(src[i:k + 1], not keep_quoted_names); i = k + 1
            elif src.startswith("`(", i) or src.startswith("``(", i):
                if allow_quotations:
                    q_start = i
                    i = quotation(i)
                    if not inner and quot_spans is not None:
                        quot_spans.append((q_start, i))
                else:
                    # A syntax quotation: its comments are syntax data, not comments of the source,
                    # and the library outside ConcreteSpec/Tactics/ runs no meta code, so refuse it.
                    raise LexError(f"line {src.count(chr(10), 0, i) + 1}: a syntax quotation")
            elif c == "r" and not ident(i - 1) and re.match(r'r#*"', src[i:]): i = raw(i)
            elif c == "'" and i > 0 and src[i - 1] + c in QUOTE_TOKENS:
                # The second character of a token such as `]'` (xs[i]'h), not a character literal.
                out.append(c); i += 1; prefix = False
            elif c == "'" and not ident(i - 1):
                j = escape(i + 1, False) if i + 1 < n and src[i + 1] == "\\" else i + 2
                if j >= n or src[j] != "'": raise LexError(f"unclassified character literal at line {src.count(chr(10), 0, i) + 1}")
                emit(src[i:j + 1], True); i = j + 1; prefix = False
            elif inner and c == "{": depth += 1; out.append(c); i += 1
            elif inner and c == "}":
                out.append(c); i += 1
                if depth == 0: return i
                depth -= 1
            else: out.append(c); i += 1
        if inner: raise LexError("unterminated interpolation")
        return i

    code(0, False)
    return "".join(out)


def comment_spans(src, allow_quotations=False):
    """The (start, end) offsets of every top-level comment of `src`, in order."""
    spans = []
    lex(src, spans, allow_quotations=allow_quotations)
    return spans


HEADER = re.compile(r"import ConcreteSpec(\.[A-Za-z0-9_]+)*\s*$")
TACTICS_HEADER = re.compile(r"import ConcreteSpec\.Tactics(\.[A-Za-z0-9_]+)+\s*$")
EVIDENCE_HEADER = re.compile(r"import ConcreteSpec(Evidence)?(\.[A-Za-z0-9_]+)*\s*$")
class ModuleHeader:
    """One import per line, drawn from the approved roots' actual module graph.

    No arbitrary module on LEAN_PATH, nor a nonexistent descendant of an approved
    root, is authorized. Closure coverage is independently checked in Lean.
    """
    def __init__(self, modules):
        self.modules = frozenset(modules)

    def match(self, line):
        return line.startswith("import ") and line[7:].rstrip() in self.modules


def module_imports(source, modules, allow_quotations=False, first_command=None):
    """Return (module names, import-line spans, header end) using source offsets.

    Comments and blank lines are legal anywhere in the header. Keep their bytes
    separate from import lines so header rewrites preserve documentation.
    """
    header = ModuleHeader(modules)
    cmd = FIRST_COMMAND if first_command is None else first_command
    lines = lex(source, literals=False, allow_quotations=allow_quotations).splitlines(keepends=True)
    deps, spans = [], []
    k = offset = 0
    while k < len(lines) and (not lines[k].strip() or header.match(lines[k])):
        if lines[k].strip():
            deps.append(lines[k][7:].strip())
            # Replace only code, retaining trailing comments and line endings.
            end = len(lines[k].rstrip())
            spans.append((offset, offset + end))
        offset += len(lines[k])
        k += 1
    if k < len(lines) and not cmd.match(lines[k]):
        raise LexError('invalid import header terminator')
    if any(re.search(r"\bimport\b", line) for line in lines[k:]):
        raise LexError('import outside header')
    return deps, spans, offset


def compiler_header():
    prefix = Path(subprocess.check_output(["lean", "--print-prefix"], text=True).strip())
    modules = set()
    for base, root in ((Path("."), "ConcreteSpec"), (Path("."), "Concrete"),
                       (prefix / "src/lean", "Lean"),
                       (Path(".lake/packages/lean-compiler-backend"), "LeanCompilerBackend")):
        if not (base / (root + ".lean")).is_file() or not (base / root).is_dir():
            raise LexError(f"missing approved module graph: {base / root}")
        modules.add(root)
        modules.update(".".join(p.relative_to(base).with_suffix("").parts)
                       for p in (base / root).rglob("*.lean"))
    # SSA's indexed slot correspondence uses this proof-bearing container from
    # the pinned toolchain. Permit this module in compiler sources only.
    hash_map_lemmas = "Std.Data.HashMap.Lemmas"
    source = prefix / "src/lean" / (hash_map_lemmas.replace(".", "/") + ".lean")
    if not source.is_file():
        raise LexError(f"missing approved module: {source}")
    modules.add(hash_map_lemmas)
    return ModuleHeader(modules)


FIRST_COMMAND = re.compile(r"(namespace|open|section|def|theorem|structure|inductive|abbrev|#guard_msgs)\b")
FIRST_COMMAND_TACTICS = re.compile(r"(namespace|syntax|macro|macro_rules)\b")

# Whitelist grammar for `ConcreteSpec/Tactics/*.lean` (pure tactic templates only):
#
#   tactics_file     ::= import_line* top_item* EOF
#   import_line      ::= "import" "ConcreteSpec.Tactics." mod_path EOL
#   mod_path         ::= simple_ident ("." simple_ident)*
#   top_item         ::= "namespace" mod_path top_item* "end" mod_path
#                      | syntax_decl
#                      | macro_decl
#                      | macro_rules_decl
#   syntax_decl      ::= "syntax" named_name? str_lit syntax_item* ":" "tactic"
#   named_name       ::= "(" "name" ":=" simple_ident ")"
#   macro_decl       ::= "macro" str_lit macro_item* ":" "tactic" "=>" tactic_quot
#   macro_rules_decl ::= "macro_rules" macro_rule_arm+
#   macro_rule_arm   ::= "|" tactic_quot "=>" tactic_quot
#   syntax_item      ::= syntax_atom ("<|>" syntax_atom)*
#   syntax_atom      ::= syntax_primary syntax_quant?
#   syntax_primary   ::= str_lit | allowed_arg_cat | "(" syntax_item+ ")"
#   syntax_quant     ::= "?" | "*" | "+" | ",*" | ",+"
#   macro_item       ::= simple_ident ":" syntax_atom   -- bound parameter (no space before ':')
#                      | syntax_item
#   tactic_quot      ::= "`(" "tactic" "|" tactic_body ")"
#
# Inside `tactic_quot`:
#   - single backtick `` `(tactic| ...) `` only (no ```` ``( ````, no non-`tactic` category);
#   - no comments (already rejected by `lex`), no nested `` `( `` / ```` ``( ````,
#     no `$(...)` term antiquotations, no `%$` token antiquotations, no `$$`,
#     no interpolated strings (`s!"`, `m!"`, `f!"`), no `#<ident>` commands;
#   - only simple variable antiquotations `$x`, `$x:cat`, `$x:cat*`, `$x:cat,*`, `$x:cat,+`
#     (plus `$_` on LHS patterns only) and splice scopes `$[...]*`, `$[...],*`, `$[...];*`;
#   - every RHS `$x` must be a simple identifier bound on the corresponding LHS;
#   - no banned keywords/meta/syntax-construction tokens anywhere inside the quotation.

TACTICS_ALLOWED_ARG_CATS = frozenset({
    "ident", "term", "tactic", "tacticSeq", "num", "str",
    "colGt", "ppSpace", "location", "simpArg", "rwRule",
    "binderIdent", "rcasesPat",
})

TACTICS_QUOT_FORBIDDEN_WORDS = frozenset({
    "set_option", "run_tac", "run_cmd", "run_elab", "run_meta",
    "native_decide", "sorry", "sorryAx", "admit",
    "do", "elab", "elab_rules", "macro", "macro_rules", "syntax",
    "axiom", "implemented_by", "extern", "unsafe",
    "import", "namespace", "end", "open", "section", "attribute",
    "initialize", "builtin_initialize", "declare_syntax_cat",
    "notation", "infix", "infixl", "infixr", "prefix", "postfix",
    "dbg_trace", "bv_decide", "stop", "sleep", "eval_tactic", "evalTactic",
    "mkIdent", "mkAtom", "mkNode", "mkNullNode", "mkIdentFrom",
    "mkCIdent", "mkNumLit", "mkStrLit",
})

TACTICS_FORBIDDEN_QUALIFIED_SUFFIXES = frozenset({
    "Syntax.node", "Syntax.atom", "Syntax.ident", "Syntax.missing",
    "Syntax.mkNumLit", "Syntax.mkStrLit", "Syntax.mkCharLit",
    "Syntax.mkNameLit", "Syntax.mkApp",
    "Name.mkStr", "Name.mkSimple", "Name.mkNum",
    "Decide.Config",
})

TACTICS_FORBIDDEN_QUALIFIED_PREFIXES = (
    "Lean.Elab", "Lean.Meta", "Lean.Syntax", "Lean.Name",
    "Lean.Macro", "Lean.MacroM", "Lean.TSyntax",
)

TACTICS_FORBIDDEN_LAST_SEGMENTS = frozenset({
    "sorryAx", "ofReduceBool", "ofReduceNat", "trustCompiler", "skipKernelTC",
    "mkIdent", "mkAtom", "mkNode", "mkNullNode", "mkIdentFrom",
    "mkCIdent", "mkNumLit", "mkStrLit", "eval_tactic", "evalTactic",
})

_SIMPLE_IDENT_RE = re.compile(r"[A-Za-z_][A-Za-z0-9_']*")
_MULTI_PUNCT = (":=", "=>", "<|>", ",*", ",+")
_SINGLE_PUNCT = frozenset("():|?*+.")


class TacticsWhitelistError(Exception):
    def __init__(self, line, message):
        super().__init__(message)
        self.line = line
        self.message = message


def _skip_string_lit(s, i):
    """Advance past a validated `"..."` string literal starting at `s[i] == '"'`."""
    n = len(s)
    i += 1
    while i < n:
        c = s[i]
        if c == "\\":
            i += 2
        elif c == '"':
            return i + 1
        else:
            i += 1
    return n


def _skip_raw_string_lit(s, i):
    """Advance past a validated `r#*"..."#*` raw string literal starting at `s[i] == 'r'`."""
    j = i + 1
    n = len(s)
    while j < n and s[j] == "#":
        j += 1
    close = '"' + "#" * (j - i - 1)
    k = s.find(close, j + 1)
    return n if k < 0 else k + len(close)


def _skip_char_lit(s, i):
    """Advance past a validated `'...'` char literal starting at `s[i] == "'"`."""
    n = len(s)
    if i + 1 < n and s[i + 1] == "\\":
        c = s[i + 2] if i + 2 < n else ""
        if c == "x":
            return min(n, i + 6)
        if c == "u":
            return min(n, i + 8)
        return min(n, i + 4)
    return min(n, i + 3)


def _tokenize_tactics(text, start_offset, start_line, quot_span_map):
    """Tokenize comment-stripped Tactics body into `(kind, value, line, space_before)` tuples.
    Quotation boundaries come directly from `lex(..., quot_spans=...)` so the lexer and
    whitelist parser can never disagree on quotation spans."""
    tokens = []
    n = len(text)
    i = start_offset
    line = start_line
    space_before = True
    while i < n:
        c = text[i]
        if c in " \t\r\n":
            if c == "\n":
                line += 1
            space_before = True
            i += 1
            continue
        if i in quot_span_map:
            end = quot_span_map[i]
            tok_text = text[i:end]
            tokens.append(("QUOT", tok_text, line, space_before))
            line += tok_text.count("\n")
            i = end
            space_before = False
            continue
        if c == '"':
            end = _skip_string_lit(text, i)
            tok_text = text[i:end]
            tokens.append(("STR", tok_text, line, space_before))
            line += tok_text.count("\n")
            i = end
            space_before = False
            continue
        matched_op = None
        for op in _MULTI_PUNCT:
            if text.startswith(op, i):
                matched_op = op
                break
        if matched_op is not None:
            tokens.append(("PUNCT", matched_op, line, space_before))
            i += len(matched_op)
            space_before = False
            continue
        if c in _SINGLE_PUNCT:
            tokens.append(("PUNCT", c, line, space_before))
            i += 1
            space_before = False
            continue
        m = _SIMPLE_IDENT_RE.match(text, i)
        if m is not None:
            tokens.append(("IDENT", m.group(0), line, space_before))
            i = m.end()
            space_before = False
            continue
        # Any other character/token (`#eval`, `@[`, `«...»`, digits, etc.) is rejected by the whitelist.
        j = i + 1
        while j < n and text[j] not in " \t\r\n()\"":
            j += 1
        tok_text = text[i:j]
        tokens.append(("OTHER", tok_text, line, space_before))
        line += tok_text.count("\n")
        i = j
        space_before = False
    tokens.append(("EOF", "", line, True))
    return tokens


def _check_dotted_ident_in_quot(ident_text, line):
    """Reject forbidden keywords, syntax/name constructors, and Lean.Elab/Lean.Meta in quotations."""
    segs = ident_text.split(".")
    if segs[0] in TACTICS_QUOT_FORBIDDEN_WORDS:
        raise TacticsWhitelistError(line, f"forbidden keyword/token '{segs[0]}' inside tactic quotation")
    if segs[-1] in TACTICS_FORBIDDEN_LAST_SEGMENTS:
        raise TacticsWhitelistError(line, f"forbidden meta/syntax token '{ident_text}' inside tactic quotation")
    for pref in TACTICS_FORBIDDEN_QUALIFIED_PREFIXES:
        if ident_text == pref or ident_text.startswith(pref + "."):
            raise TacticsWhitelistError(line, f"forbidden Lean meta reference '{ident_text}' inside tactic quotation")
    for k in range(len(segs) - 1):
        pair = segs[k] + "." + segs[k + 1]
        if pair in TACTICS_FORBIDDEN_QUALIFIED_SUFFIXES:
            raise TacticsWhitelistError(line, f"forbidden syntax/name constructor '{ident_text}' inside tactic quotation")


def _validate_tactic_quotation(quot_text, start_line, *, is_lhs, bound_vars=None):
    """Validate a single `` `(tactic| ...) `` quotation and return bound pattern vars (if `is_lhs`)."""
    if quot_text.startswith("``("):
        raise TacticsWhitelistError(start_line, "double-backtick quotation ``(...) is not allowed in Tactics")
    if not (quot_text.startswith("`(") and quot_text.endswith(")")):
        raise TacticsWhitelistError(start_line, "malformed syntax quotation in Tactics")

    inner = quot_text[2:-1]
    i, n = 0, len(inner)
    line = start_line
    while i < n and inner[i] in " \t\r\n":
        if inner[i] == "\n":
            line += 1
        i += 1
    cat_m = re.match(r"([A-Za-z_«][A-Za-z0-9_'»]*)\s*\|", inner[i:])
    if cat_m is None:
        raise TacticsWhitelistError(line, "syntax quotation must specify `(tactic| ...)")
    cat = cat_m.group(1)
    if cat != "tactic":
        raise TacticsWhitelistError(line, f"non-tactic quotation category '{cat}'; only `(tactic| ...) is allowed")
    line += cat_m.group(0).count("\n")
    i += cat_m.end()

    lhs_vars = set()
    rhs_allowed = set() if bound_vars is None else set(bound_vars)
    bracket_stack = []  # True for `$[...]` splice scopes, False for ordinary `[...]`

    while i < n:
        c = inner[i]
        if c == "\n":
            line += 1
            i += 1
            continue
        if c in " \t\r":
            i += 1
            continue
        # Disallow interpolated strings inside tactic quotations.
        if inner[i:i + 2] in ("s!", "m!", "f!") and (i == 0 or not _is_lean_ident_rest(inner[i - 1])):
            k = i + 2
            while k < n and inner[k] in " \t\r\n":
                k += 1
            if k < n and inner[k] == '"':
                raise TacticsWhitelistError(line, f"interpolated string '{inner[i:i + 2]}\"...\"' is not allowed inside `(tactic| ...)")
        if c == '"':
            end = _skip_string_lit(inner, i)
            line += inner[i:end].count("\n")
            i = end
            continue
        if c == "«":
            k = inner.find("»", i + 1)
            end = n if k < 0 else k + 1
            line += inner[i:end].count("\n")
            i = end
            continue
        if c == "r" and (i == 0 or not _is_lean_ident_rest(inner[i - 1])) and re.match(r'r#*"', inner[i:]):
            end = _skip_raw_string_lit(inner, i)
            line += inner[i:end].count("\n")
            i = end
            continue
        if inner.startswith("'(", i) and not inner.startswith("'('", i):
            i += 1
            continue
        if c == "'" and (i == 0 or not _is_lean_ident_rest(inner[i - 1])):
            end = _skip_char_lit(inner, i)
            line += inner[i:end].count("\n")
            i = end
            continue
        if inner.startswith("``(", i) or inner.startswith("`(", i):
            raise TacticsWhitelistError(line, "nested syntax quotation is not allowed inside `(tactic| ...)")
        if inner.startswith("%$", i):
            raise TacticsWhitelistError(line, "token antiquotation '%$' is not allowed in Tactics")
        if c == "$":
            if inner.startswith("$$", i):
                raise TacticsWhitelistError(line, "escaped antiquotation '$$' is not allowed in Tactics")
            if inner.startswith("$(", i):
                raise TacticsWhitelistError(line, "term antiquotation '$(...)' is not allowed in Tactics")
            if inner.startswith("$[", i):
                bracket_stack.append(True)
                i += 2
                continue
            m = _SIMPLE_IDENT_RE.match(inner, i + 1)
            if m is None:
                raise TacticsWhitelistError(line, "only simple variable antiquotations ($x, $x:cat) and splices ($[...]) are allowed in Tactics")
            var_name = m.group(0)
            j = m.end()
            if j < n and inner[j] == ".":
                raise TacticsWhitelistError(line, f"qualified antiquotation '${var_name}.*' is not allowed in Tactics")
            if var_name == "_":
                if not is_lhs:
                    raise TacticsWhitelistError(line, "wildcard antiquotation '$_' is not allowed on macro RHS")
            else:
                if var_name in TACTICS_QUOT_FORBIDDEN_WORDS:
                    raise TacticsWhitelistError(line, f"forbidden antiquotation identifier '${var_name}'")
                if is_lhs:
                    lhs_vars.add(var_name)
                elif var_name not in rhs_allowed:
                    raise TacticsWhitelistError(line, f"unbound antiquotation '${var_name}' on macro RHS")
            if j < n and inner[j] == ":":
                cat_ant = _SIMPLE_IDENT_RE.match(inner, j + 1)
                if cat_ant is None:
                    raise TacticsWhitelistError(line, f"malformed antiquotation category after '${var_name}:'")
                ant_cat = cat_ant.group(0)
                if ant_cat not in TACTICS_ALLOWED_ARG_CATS:
                    raise TacticsWhitelistError(line, f"disallowed antiquotation category '{ant_cat}'")
                j = cat_ant.end()
                for suf in (",*", ",+", "*", "+", "?"):
                    if inner.startswith(suf, j):
                        j += len(suf)
                        break
            i = j
            continue
        if c == "[":
            bracket_stack.append(False)
            i += 1
            continue
        if c == "]":
            is_splice = bracket_stack.pop() if bracket_stack else False
            i += 1
            if is_splice:
                matched_suf = None
                for suf in (",*", ";*", "*", "?"):
                    if inner.startswith(suf, i):
                        matched_suf = suf
                        break
                if matched_suf is None:
                    raise TacticsWhitelistError(line, "antiquotation splice '$[...]' must end with '*', ',*', ';*' or '?'")
                i += len(matched_suf)
            continue
        if c == "#":
            m = _SIMPLE_IDENT_RE.match(inner, i + 1)
            if m is not None:
                raise TacticsWhitelistError(line, f"command '#{m.group(0)}' is not allowed inside `(tactic| ...)")
            i += 1
            continue
        m = re.match(r"[A-Za-z_][A-Za-z0-9_']*(?:\.[A-Za-z_][A-Za-z0-9_']*)*", inner[i:])
        if m is not None:
            _check_dotted_ident_in_quot(m.group(0), line)
            i += m.end()
            continue
        i += 1

    if bracket_stack:
        raise TacticsWhitelistError(line, "unclosed '[' or '$[' inside `(tactic| ...)")
    return lhs_vars


class _TacticsWhitelistParser:
    def __init__(self, tokens):
        self.tokens = tokens
        self.pos = 0

    def peek(self, offset=0):
        idx = self.pos + offset
        if idx >= len(self.tokens):
            return self.tokens[-1]
        return self.tokens[idx]

    def advance(self):
        tok = self.peek()
        if tok[0] != "EOF":
            self.pos += 1
        return tok

    def expect(self, kind, value=None, msg=None):
        tok = self.peek()
        if tok[0] != kind or (value is not None and tok[1] != value):
            desc = msg or f"expected {value!r}" if value is not None else f"expected {kind}"
            got = tok[1] if tok[0] != "EOF" else "end of file"
            raise TacticsWhitelistError(tok[2], f"{desc}, got {got!r}")
        return self.advance()

    def parse_mod_path(self):
        first = self.expect("IDENT", msg="expected namespace identifier")
        parts = [first[1]]
        while self.peek()[0] == "PUNCT" and self.peek()[1] == "." and not self.peek()[3]:
            self.advance()
            nxt = self.peek()
            if nxt[0] != "IDENT" or nxt[3]:
                raise TacticsWhitelistError(nxt[2], f"expected identifier after '.', got {nxt[1]!r}")
            parts.append(self.advance()[1])
        return ".".join(parts)

    def parse_str_lit(self, require_nonempty=False):
        tok = self.expect("STR", msg="expected string literal")
        if require_nonempty and not tok[1][1:-1].strip():
            raise TacticsWhitelistError(tok[2], "leading tactic syntax string literal must be non-empty")
        return tok

    def parse_syntax_primary(self):
        tok = self.peek()
        if tok[0] == "STR":
            self.advance()
            return
        if tok[0] == "IDENT":
            if tok[1] not in TACTICS_ALLOWED_ARG_CATS:
                raise TacticsWhitelistError(tok[2], f"disallowed syntax argument category '{tok[1]}'")
            self.advance()
            return
        if tok[0] == "PUNCT" and tok[1] == "(":
            self.advance()
            if self.peek()[0] == "PUNCT" and self.peek()[1] == ")":
                raise TacticsWhitelistError(self.peek()[2], "empty group '()' in syntax declaration")
            while not (self.peek()[0] == "PUNCT" and self.peek()[1] == ")"):
                if self.peek()[0] == "EOF":
                    raise TacticsWhitelistError(tok[2], "unclosed '(' in syntax declaration")
                self.parse_syntax_item()
            self.expect("PUNCT", ")")
            return
        got = tok[1] if tok[0] != "EOF" else "end of file"
        raise TacticsWhitelistError(tok[2], f"unexpected token {got!r} in syntax item")

    def parse_syntax_atom(self):
        self.parse_syntax_primary()
        if self.peek()[0] == "PUNCT" and self.peek()[1] in ("?", "*", "+", ",*", ",+"):
            self.advance()

    def parse_syntax_item(self):
        self.parse_syntax_atom()
        while self.peek()[0] == "PUNCT" and self.peek()[1] == "<|>":
            self.advance()
            self.parse_syntax_atom()

    def parse_syntax_decl(self):
        self.expect("IDENT", "syntax")
        if self.peek()[0] == "PUNCT" and self.peek()[1] == "(":
            open_tok = self.advance()
            self.expect("IDENT", "name", msg="only '(name := <ident>)' option is allowed after 'syntax'")
            self.expect("PUNCT", ":=", msg="expected ':=' in '(name := <ident>)'")
            name_tok = self.expect("IDENT", msg="expected simple identifier in '(name := <ident>)'")
            if self.peek()[0] == "PUNCT" and self.peek()[1] == ".":
                raise TacticsWhitelistError(self.peek()[2], f"qualified syntax name '{name_tok[1]}.*' is not allowed in Tactics")
            if name_tok[1] in TACTICS_QUOT_FORBIDDEN_WORDS:
                raise TacticsWhitelistError(name_tok[2], f"forbidden syntax name '{name_tok[1]}'")
            self.expect("PUNCT", ")", msg=f"expected ')' closing '(name := ...)' started at line {open_tok[2]}")
        self.parse_str_lit(require_nonempty=True)
        while not (self.peek()[0] == "PUNCT" and self.peek()[1] == ":"):
            if self.peek()[0] == "EOF":
                raise TacticsWhitelistError(self.peek()[2], "expected ': tactic' to finish syntax declaration")
            self.parse_syntax_item()
        self.expect("PUNCT", ":")
        cat_tok = self.expect("IDENT", msg="expected 'tactic' category after ':'")
        if cat_tok[1] != "tactic":
            raise TacticsWhitelistError(cat_tok[2], f"non-tactic syntax category '{cat_tok[1]}'; only ': tactic' is allowed")

    def parse_macro_decl(self):
        self.expect("IDENT", "macro")
        self.parse_str_lit(require_nonempty=True)
        bound_vars = set()
        while not (self.peek()[0] == "PUNCT" and self.peek()[1] == ":"):
            if self.peek()[0] == "EOF":
                raise TacticsWhitelistError(self.peek()[2], "expected ': tactic => `(tactic| ...)' to finish macro declaration")
            t0, t1, t2, t3 = self.peek(0), self.peek(1), self.peek(2), self.peek(3)
            if (t0[0] == "IDENT" and t1[0] == "PUNCT" and t1[1] == ":" and not t1[3]
                    and not (t2[0] == "IDENT" and t3[0] == "PUNCT" and t3[1] == "=>")):
                var_tok = self.advance()
                var_name = var_tok[1]
                if var_name in TACTICS_QUOT_FORBIDDEN_WORDS:
                    raise TacticsWhitelistError(var_tok[2], f"forbidden macro parameter name '{var_name}'")
                self.advance()  # ':'
                bound_vars.add(var_name)
                self.parse_syntax_atom()
            else:
                self.parse_syntax_item()
        self.expect("PUNCT", ":")
        cat_tok = self.expect("IDENT", msg="expected 'tactic' category after ':'")
        if cat_tok[1] != "tactic":
            raise TacticsWhitelistError(cat_tok[2], f"non-tactic macro category '{cat_tok[1]}'; only ': tactic' is allowed")
        self.expect("PUNCT", "=>", msg="expected '=>' after ': tactic'")
        rhs = self.peek()
        if rhs[0] != "QUOT":
            got = rhs[1] if rhs[0] != "EOF" else "end of file"
            raise TacticsWhitelistError(rhs[2], f"macro RHS must be a single `(tactic| ...) quotation, got {got!r}")
        self.advance()
        _validate_tactic_quotation(rhs[1], rhs[2], is_lhs=False, bound_vars=bound_vars)

    def parse_macro_rules_decl(self):
        kw = self.expect("IDENT", "macro_rules")
        arms = 0
        while self.peek()[0] == "PUNCT" and self.peek()[1] == "|":
            self.advance()
            lhs = self.peek()
            if lhs[0] != "QUOT":
                got = lhs[1] if lhs[0] != "EOF" else "end of file"
                raise TacticsWhitelistError(lhs[2], f"macro_rules pattern must be a `(tactic| ...) quotation, got {got!r}")
            self.advance()
            bound_vars = _validate_tactic_quotation(lhs[1], lhs[2], is_lhs=True)
            self.expect("PUNCT", "=>", msg="expected '=>' after macro_rules pattern")
            rhs = self.peek()
            if rhs[0] != "QUOT":
                got = rhs[1] if rhs[0] != "EOF" else "end of file"
                raise TacticsWhitelistError(rhs[2], f"macro_rules RHS must be a single `(tactic| ...) quotation, got {got!r}")
            self.advance()
            _validate_tactic_quotation(rhs[1], rhs[2], is_lhs=False, bound_vars=bound_vars)
            arms += 1
        if arms == 0:
            got = self.peek()[1] if self.peek()[0] != "EOF" else "end of file"
            raise TacticsWhitelistError(self.peek()[2], f"macro_rules must start with '| `(tactic| ...)' (at line {kw[2]}), got {got!r}")

    def parse_top_items(self, ns_depth=0):
        while self.peek()[0] != "EOF":
            tok = self.peek()
            if tok[0] == "IDENT" and tok[1] == "end":
                if ns_depth > 0:
                    return
                raise TacticsWhitelistError(tok[2], "unexpected 'end' without matching 'namespace'")
            if tok[0] == "IDENT" and tok[1] == "namespace":
                self.advance()
                ns_tok = self.peek()
                ns_name = self.parse_mod_path()
                if ns_depth == 0:
                    if not (ns_name == "ConcreteSpec.Tactics" or ns_name.startswith("ConcreteSpec.Tactics.")):
                        raise TacticsWhitelistError(
                            ns_tok[2],
                            f"top-level namespace '{ns_name}' is not allowed in Tactics; use 'ConcreteSpec.Tactics' or a sub-namespace",
                        )
                elif ns_name == "_root_" or ns_name.startswith("_root_.") or ns_name == "Lean" or ns_name.startswith("Lean."):
                    raise TacticsWhitelistError(ns_tok[2], f"namespace '{ns_name}' is not allowed in Tactics")
                self.parse_top_items(ns_depth=ns_depth + 1)
                self.expect("IDENT", "end", msg=f"unclosed 'namespace {ns_name}'")
                end_name = self.parse_mod_path()
                if end_name != ns_name:
                    raise TacticsWhitelistError(tok[2], f"namespace '{ns_name}' closed by mismatched 'end {end_name}'")
                continue
            if tok[0] == "IDENT" and tok[1] == "syntax":
                self.parse_syntax_decl()
                continue
            if tok[0] == "IDENT" and tok[1] == "macro":
                self.parse_macro_decl()
                continue
            if tok[0] == "IDENT" and tok[1] == "macro_rules":
                self.parse_macro_rules_decl()
                continue
            got = tok[1] if tok[0] != "EOF" else "end of file"
            raise TacticsWhitelistError(
                tok[2],
                f"disallowed declaration/token {got!r} in ConcreteSpec/Tactics (only namespace/end, syntax : tactic, macro : tactic => `(tactic| ...), and macro_rules | `(tactic| ...) => `(tactic| ...) are permitted)",
            )


def check_tactics_whitelist(text, header_end_line, quot_spans):
    """Validate that `text` (comment-stripped via `lex(..., allow_quotations=True, quot_spans=...)`)
    after `header_end_line` (0-indexed `\n`-delimited line) obeys the pure tactic-template whitelist.
    Returns `(line, message)` on violation, or `None` when valid."""
    lines = text.split("\n")
    start_offset = sum(len(l) + 1 for l in lines[:header_end_line])
    tokens = _tokenize_tactics(text, start_offset, header_end_line + 1, dict(quot_spans))
    try:
        _TacticsWhitelistParser(tokens).parse_top_items(ns_depth=0)
    except TacticsWhitelistError as e:
        return (e.line, e.message)
    return None


def scan(pattern, paths, header=HEADER, code_pattern=None, allow_quotations=False,
         first_command=FIRST_COMMAND, tactics_whitelist=False, init_attributes=False):
    word, rc = re.compile(pattern, re.M), 0
    code_word = re.compile(code_pattern, re.M) if code_pattern else None
    for path in paths:
        try:
            source = Path(path).read_text(encoding="utf-8")
            quot_spans = [] if tactics_whitelist else None
            text = lex(source, allow_quotations=allow_quotations, quot_spans=quot_spans)
            code_text = lex(source, literals=False, allow_quotations=allow_quotations)
            if init_attributes:
                attribute_text = lex(source, literals=False, keep_quoted_names=True)
            code_lines = code_text.split("\n")
        except (OSError, UnicodeDecodeError, LexError) as e:
            print(f"error: {path}: {e}", file=sys.stderr); rc = 3; continue
        lines = text.split("\n")
        # Lean lets an import list continue (`import A B`, or B on the next line), so the first
        # line after the header must be a command at column 0.
        k = 0
        while k < len(lines) and (not lines[k].strip() or header.match(lines[k])): k += 1
        if k < len(lines) and not first_command.match(lines[k]):
            print(f"{path}:{k + 1}: {lines[k].strip()} (the import header must end in a command at column 0)")
        hits = {text.count("\n", 0, m.start()) + 1 for m in word.finditer(text)}
        if code_word is not None:
            hits |= {code_text.count("\n", 0, m.start()) + 1 for m in code_word.finditer(code_text)}
        if init_attributes:
            for attributes in INIT_ATTRIBUTE_LIST.finditer(attribute_text):
                if INIT_ATTRIBUTE.search(attributes[1]):
                    hits.add(attribute_text.count("\n", 0, attributes.start()) + 1)
        # Banned trust words include literal payloads. Imports and keyword bans are Lean code tokens.
        hits |= {j for j, line in enumerate(code_lines[k:], k + 1) if re.search(r"\bimport\b", line)}
        for j in sorted(hits):
            print(f"{path}:{j}: {lines[j - 1].strip()}")
        if tactics_whitelist:
            violation = check_tactics_whitelist(text, k, quot_spans)
            if violation is not None:
                vline, vmsg = violation
                vtext = lines[vline - 1].strip() if 1 <= vline <= len(lines) else ""
                print(f"{path}:{vline}: {vtext} (tactics whitelist: {vmsg})")
    return rc


INIT_ATTRIBUTE_LIST = re.compile(r"(?:@\s*\[|\battribute\s*\[)((?:«[^»]*»|[^\]«])*)\]")
INIT_ATTRIBUTE = re.compile(
    r"(?:^|,)\s*(?:(?:local|scoped)\s+)?-?\s*(?:«(?:builtin_)?init»|(?:builtin_)?init\b)"
)


# Package imports are built in nix/concrete.nix. Keep the extra import rights local
# to their consumers.
PACKAGE_IMPORTS = {
    "nix/NativePolicy.lean": {"PolicyPlatform"},
    "nix/PackageMain.lean": {"NativePolicy", "PolicyAnchor", "PackageVersion"},
}


def scan_compiler(pattern, paths, code_pattern=None):
    paths = tuple(os.fspath(path) for path in paths)
    header = compiler_header()
    rc = scan(pattern, (p for p in paths if p not in PACKAGE_IMPORTS),
              header, code_pattern=code_pattern, init_attributes=True)
    for path in paths:
        if path not in PACKAGE_IMPORTS:
            continue
        rc |= scan(pattern, [path], ModuleHeader(header.modules | PACKAGE_IMPORTS[path]),
                   code_pattern=code_pattern, init_attributes=True)
    return rc


def scan_tactics(pattern, paths, code_pattern=None):
    return scan(
        pattern, paths,
        header=TACTICS_HEADER,
        code_pattern=code_pattern,
        allow_quotations=True,
        first_command=FIRST_COMMAND_TACTICS,
        tactics_whitelist=True,
    )


# `example` as a command token: not part of a longer identifier (`example'`, `my.example`, `examples`)
EXAMPLE = re.compile(r"(?<![\w.'!?])example(?![\w'!?])")


def count_examples(src, allow_quotations=False):
    """The number of `example` commands in a source (code tokens only, not literal contents)."""
    return len(EXAMPLE.findall(lex(src, literals=False, allow_quotations=allow_quotations)))


def rename_examples(src, name, allow_quotations=False):
    """Retain examples as abbreviations; name maps each source line to a fresh name."""
    text = lex(src, literals=False, allow_quotations=allow_quotations)
    out, last = [], 0
    for m in EXAMPLE.finditer(text):
        line = text.count("\n", 0, m.start()) + 1
        if m.start() > 0 and text[m.start() - 1] != "\n":
            raise LexError(f"{line}: an `example` that does not start its line")
        out.append(src[last:m.start()])
        out.append(f"noncomputable abbrev «{name(line)}»")
        last = m.end()
    out.append(src[last:])
    return "".join(out)


def examples(src_dir, dst_dir, paths):
    count = 0
    for rel in paths:
        src = (Path(src_dir) / rel).read_text(encoding="utf-8")
        allow_q = is_tactics_path(rel)
        try:
            renamed = rename_examples(src, lambda line: f"{EXAMPLE_MARK}{rel}:{line}",
                                      allow_quotations=allow_q)
        except LexError as e:
            raise LexError(f"{rel}:{e}") from e
        count += count_examples(src, allow_quotations=allow_q)
        dst = os.path.join(dst_dir, rel)
        os.makedirs(os.path.dirname(dst) or ".", exist_ok=True)
        Path(dst).write_text(renamed, encoding="utf-8")
    print(count)


# Audit the translation units named by the actual Lake executable link response.
# The prebuilt, pinned Lean sysroot is the foreign boundary, so its Lean-generated
# exports are subject to the same exact allowlist as the C runtime. Clang resolves
# identifiers (including addresses in closures and static initializers), using the
# original compile flags. This sees EmitC's final externs and module initialization
# regardless of which declarations the CLI main calls.
class EmittedAuditError(Exception):
    pass


_C_DECL = re.compile(r"^.[-](FunctionDecl|VarDecl) .*? ([A-Za-z_]\w*) '")
_C_REF = re.compile(r"\bDeclRefExpr .*? (Function|Var|ParmVar|EnumConstant) (0x[0-9a-f]+) '([^']+)'")
_C_LOCAL = re.compile(r"^[| `-]+VarDecl (0x[0-9a-f]+) .*? [A-Za-z_]\w* '.*?'(.*)")
_C_BODY = re.compile(r"^[| ] (\|-|`-)CompoundStmt ")
_C_MARKER = "concrete_emitted_audit_header_end"
_C_START_DECL = "Concrete.NativePolicy.AuthorizedJob.start"
_C_PROCESS_MODULE = Path(".lake/build/ir/Concrete/Native/Process.c")
_C_PROCESS = {
    name + suffix
    for name in ("lean_io_process_spawn", "l_IO_Process_spawn", "l_IO_Process_spawn___redArg",
                 "l_IO_Process_output", "l_IO_Process_run", "l_Lean_findSysroot",
                 "lp_Lake_Lake_rawProc", "l_Lake_rawProc", "fork", "vfork",
                 "system", "popen", "posix_spawn", "posix_spawnp", "CreateProcessA", "CreateProcessW")
    for suffix in ("", "___boxed")
}
_C_DYNAMIC = {
    name + suffix
    for name in ("lean_dynlib_load", "lean_dynlib_get", "lean_dynlib_symbol_run_as_init",
                 "lean_load_dynlib", "lean_load_plugin", "lean_get_sym",
                 "l_Lean_Dynlib_load", "l_Lean_loadDynlib", "l_Lean_loadPlugin",
                 "dlopen", "dlsym", "LoadLibraryA", "LoadLibraryW", "GetProcAddress")
    for suffix in ("", "___boxed")
}


# Exact foreign interface of the pinned toolchain. Most entries are shared by
# the two executables. The CLI-specific additions below cover policy discovery
# and the development CLI's input and reference-cell operations.
_COMMON_C_SYMBOLS = frozenset("""
initialize_Init
initialize_Init_Data_Float
initialize_Init_Data_List_SplitOn_Lemmas
initialize_Lean_Data_Json
initialize_Lean_Meta_Basic
initialize_Lean_PrettyPrinter
initialize_Lean_Util_CollectAxioms
initialize_Std
initialize_Std_Data_HashMap_Lemmas
initialize_Std_Data_TreeMap_Lemmas
initialize_Std_Data_TreeSet_Lemmas
l_Array_append___redArg
l_Array_contains___at___00__private_Lean_PrettyPrinter_Delaborator_Builtins_0__Lean_PrettyPrinter_Delaborator_skippingBinders_loop_visitLambda_spec__2
l_Array_extract___redArg
l_Array_findIdx_x3f_loop___redArg
l_Array_instInhabited___redArg
l_Array_mkArray0___redArg
l_Array_ofFn___redArg
l_Array_range
l_Array_repr___at___00Prod_repr___at___00List_repr___at___00Std_Internal_instReprIndexMultiMap_repr___at___00Std_Http_instReprHeaders_repr_spec__0_spec__1_spec__5_spec__8
l_Array_repr___at___00Std_Http_Header_instReprTransferEncoding_repr_spec__0
l_Array_repr___at___00Std_Time_TimeZone_TZif_instReprTZifV1_repr_spec__1
l_Array_zipIdx___redArg
l_Array_zip___redArg
l_BitVec_add
l_BitVec_allOnes
l_BitVec_intMin
l_BitVec_mul
l_BitVec_ofInt
l_BitVec_ofNat
l_BitVec_repr
l_BitVec_sdiv
l_BitVec_shiftLeft
l_BitVec_srem
l_BitVec_sshiftRight
l_BitVec_sub
l_BitVec_toInt
l_Bool_repr___redArg
l_Bool_toNat___boxed
l_ByteArray_empty
l_ByteArray_extract
l_ByteArray_instDecidableEq___boxed
l_ByteArray_isEmpty
l_ByteArray_toList
l_Char_ofNat
l_Char_quote
l_Char_utf8Size
l_ExceptT_bind
l_ExceptT_bindCont
l_ExceptT_instMonad___redArg___lam__1
l_ExceptT_instMonad___redArg___lam__4
l_ExceptT_instMonad___redArg___lam__7
l_ExceptT_instMonad___redArg___lam__9
l_ExceptT_map
l_ExceptT_pure
l_ExceptT_tryCatch
l_Except_bind
l_Except_instMonad___redArg___lam__0
l_Except_instMonad___redArg___lam__1
l_Except_instMonad___redArg___lam__2___boxed
l_Except_instMonad___redArg___lam__3
l_Except_map
l_Except_pure
l_Function_comp
l_Function_const___boxed
l_IO_FS_DirEntry_path
l_IO_FS_createDirAll
l_IO_FS_instBEqFileType_beq
l_IO_FS_readBinFile
l_IO_FS_readBinFile___boxed
l_IO_FS_realPath___boxed
l_IO_FS_removeDirAll___boxed
l_IO_FS_rename___boxed
l_IO_Process_output
l_IO_getStderr___boxed
l_IO_getStdout___boxed
l_IO_ofExcept___at___00Lean_IO_FS_Stream_readJson_spec__0___redArg
l_IO_ofExcept___at___00Std_Async_UDP_Socket_recvSelector_spec__0___redArg
l_Id_instMonad___lam__0
l_Id_instMonad___lam__1___boxed
l_Id_instMonad___lam__2___boxed
l_Id_instMonad___lam__3
l_Id_instMonad___lam__4___boxed
l_Id_instMonad___lam__5___boxed
l_Id_instMonad___lam__6
l_Int_instDecidableEq___boxed
l_Int_negOfNat
l_Int_pow
l_Int_repr
l_Int_toNat
l_Lean_ConstantInfo_type
l_Lean_Environment_setExporting
l_Lean_Json_compress
l_Lean_Json_getNat_x3f
l_Lean_Json_getObjValAs_x3f___redArg
l_Lean_Json_getObjValD
l_Lean_Json_getObj_x3f
l_Lean_Json_getStr_x3f
l_Lean_Json_parse
l_Lean_Json_pretty
l_Lean_Name_instDecidableEq___boxed
l_Lean_Name_mkStr4
l_Lean_Name_reprPrec
l_Lean_Name_toStringWithToken___at___00Lean_Name_toString_spec__0
l_Lean_PersistentEnvExtension_getState___redArg
l_Lean_PersistentHashMap_mkEmptyEntriesArray___redArg
l_Lean_PrettyPrinter_ppExpr
l_Lean_SourceInfo_fromRef
l_Lean_Syntax_TSepArray_getElems___redArg
l_Lean_Syntax_getArg
l_Lean_Syntax_getArgs
l_Lean_Syntax_isOfKind
l_Lean_Syntax_matchesNull
l_Lean_Syntax_node1
l_Lean_Syntax_node2
l_Lean_Syntax_node3
l_Lean_Syntax_node4
l_Lean_Syntax_node5
l_Lean_Syntax_node6
l_Lean_Syntax_node7
l_Lean_addMacroScope
l_Lean_getConstInfo___at___00Lean_ParserCompiler_registerParserCompiler_spec__0
l_Lean_mkAtom
l_Lean_mkSepArray
l_List_MergeSort_Internal_mergeSortTR_u2082___redArg
l_List_all___redArg
l_List_any___redArg
l_List_appendTR___redArg
l_List_beq___at___00Lean_Syntax_instBEqPreresolved_beq_spec__0
l_List_beq___redArg
l_List_contains___boxed
l_List_decidableBAll___redArg
l_List_decidableBEx___redArg
l_List_drop___redArg
l_List_elem___at___00Lean_Meta_Occurrences_contains_spec__0
l_List_elem___at___00System_Uri_UriEscape_uriEscapeAsciiChar_spec__1
l_List_elem___at___00__private_Lean_Class_0__Lean_initFn_00___x40_Lean_Class_1274053790____hygCtx___hyg_2__spec__1
l_List_elem___redArg
l_List_eraseDupsBy___redArg
l_List_eraseDups___at___00Lean_Parser_addLeadingParser_spec__2
l_List_eraseDups___redArg
l_List_filterMapTR_go___redArg
l_List_filterTR_loop___redArg
l_List_finRange
l_List_foldl___at___00Array_appendList_spec__0___redArg
l_List_foldl___at___00Std_Time_GenericFormat_format_spec__1
l_List_foldrTR___redArg
l_List_forIn_x27_loop___redArg
l_List_getD___redArg
l_List_getLast_x21___redArg
l_List_getLast_x3f___redArg
l_List_get___redArg
l_List_get_x21Internal___redArg
l_List_get_x3fInternal___redArg
l_List_head_x21___redArg
l_List_head_x3f___redArg
l_List_instDecidableEqNil___redArg
l_List_instDecidablePairwise___redArg
l_List_intercalateTR___redArg
l_List_isEmpty___boxed
l_List_isEmpty___redArg
l_List_isPerm___redArg
l_List_isPrefixOf___redArg
l_List_lengthTR___redArg
l_List_mapM_loop___redArg
l_List_mapTR_loop___at___00Lean_findOLean_spec__0
l_List_mapTR_loop___redArg
l_List_nodupDecidable___redArg
l_List_ofFn___redArg
l_List_range
l_List_replicateTR___redArg
l_List_repr___boxed
l_List_repr___redArg
l_List_repr_x27___at___00Lean_Syntax_instReprPreresolved_repr_spec__0___redArg
l_List_reverseAux___redArg
l_List_reverse___redArg
l_List_splitAt___redArg
l_List_unzipTR___redArg
l_List_zipIdxTR___redArg
l_List_zipWith___at___00List_zip_spec__0___redArg
l_Nat_decEq___boxed
l_Nat_digitChar
l_Nat_reprFast
l_Nat_testBit
l_Nat_toDigits
l_Option_decidableEqNone___boxed
l_Option_decidableEqNone___redArg
l_Option_instBEq_beq___at___00Lean_SearchPath_findAllWithExt_spec__0
l_Option_instBEq_beq___at___00Std_Http_Header_TransferEncoding_Validate_spec__0
l_Option_instBEq_beq___at___00System_FilePath_isAbsolute_spec__1
l_Option_instBEq_beq___boxed
l_Option_instDecidableEq___redArg
l_Option_repr___at___00Lean_Meta_instReprConfig__1_repr_spec__0
l_Option_repr___at___00Std_Http_Protocol_H1_instReprEvent_repr_spec__0
l_Option_repr___at___00Std_Http_instReprURI_repr_spec__2
l_Prod_repr___boxed
l_Prod_repr___redArg
l_Repr_addAppParen
l_StateT_bind
l_StateT_instMonad___redArg___lam__1
l_StateT_instMonad___redArg___lam__4
l_StateT_instMonad___redArg___lam__7
l_StateT_instMonad___redArg___lam__9
l_StateT_map
l_StateT_pure
l_Std_DHashMap_Internal_Raw_u2080_contains___at___00__private_Std_Tactic_BVDecide_LRAT_Internal_Rat_0__Std_Tactic_BVDecide_LRAT_Internal_State_checkRatHintsExhaustive_spec__2___redArg
l_Std_DHashMap_Internal_Raw_u2080_insert___at___00Std_Tactic_BVDecide_LRAT_Internal_State_propagateHints_spec__1___redArg
l_Std_DTreeMap_Internal_Impl_Const_get_x3f___at___00__private_Std_Sync_Broadcast_0__Std_Bounded_Receiver_unsubscribe_spec__1___redArg
l_Std_DTreeMap_Internal_Impl_Const_get_x3f___redArg
l_Std_DTreeMap_Internal_Impl_contains___redArg
l_Std_DTreeMap_Internal_Impl_insert___at___00Lean_Json_mkObj_spec__0___redArg
l_Std_DTreeMap_Internal_Impl_insert___at___00__private_Std_Sync_Broadcast_0__Std_Bounded_subscribe_spec__0___redArg
l_Std_DTreeMap_Internal_Impl_insert___redArg
l_Std_DTreeMap_Internal_Impl_maxView___redArg
l_Std_DTreeMap_Internal_Impl_minView___redArg
l_Std_Format_fill
l_Std_Format_joinSep___at___00Lean_Json_render_spec__2
l_Std_Format_joinSep___at___00Lean_Syntax_formatStxAux_spec__2
l_Std_Format_joinSep___at___00List_repr_x27___at___00Lean_Syntax_instReprPreresolved_repr_spec__0_spec__0
l_Std_Format_joinSep___at___00Prod_repr___at___00Array_repr___at___00Std_Http_Protocol_H1_Reader_instReprBodyState_repr_spec__0_spec__0_spec__2
l_Std_Format_pretty
l_String_Slice_Pattern_ForwardSliceSearcher_buildTable
l_String_Slice_Pos_get_x3f
l_String_Slice_Pos_nextn
l_String_Slice_Pos_prevn
l_String_Slice_contains___at___00String_Internal_containsImpl_spec__0
l_String_Slice_posGE___redArg
l_String_Slice_posLE
l_String_Slice_pos_x21
l_String_Slice_slice_x21
l_String_Slice_toString
l_String_Slice_trimAscii
l_String_decEq___boxed
l_String_decLE___boxed
l_String_intercalate
l_String_mapAux___at___00Std_Http_Protocol_H1_Writer_shouldKeepAlive_spec__2
l_String_quote
l_String_splitOnAux
l_String_toRawSubstring_x27
l_System_FilePath_components
l_System_FilePath_extension
l_System_FilePath_fileName
l_System_FilePath_isAbsolute
l_System_FilePath_isDir
l_System_FilePath_join
l_System_FilePath_parent
l_System_FilePath_pathExists
l_System_instDecidableEqFilePath___boxed
l___private_Init_Data_Array_Basic_0__Array_anyMUnsafe_any___redArg
l___private_Init_Data_Array_Basic_0__Array_foldlMUnsafe_fold___redArg
l___private_Init_Data_Array_Basic_0__Array_forIn_x27Unsafe_loop___redArg
l___private_Init_Data_Array_Basic_0__Array_mapMUnsafe_map___redArg
l___private_Init_Data_Array_QSort_Basic_0__Array_qsort_sort___at___00__private_Lean_Util_CollectAxioms_0__Lean_CollectAxioms_collect_spec__2___redArg
l___private_Init_Data_List_Impl_0__List_flatMapTR_go___redArg
l___private_Init_Data_List_Impl_0__List_setTR_go___redArg
l___private_Init_Data_List_Impl_0__List_takeTR_go___redArg
l___private_Lean_Meta_Basic_0__Lean_Meta_Config_toKey
l___private_Lean_Util_CollectAxioms_0__Lean_CollectAxioms_collectAndGet___boxed
l___private_Lean_Util_CollectAxioms_0__Lean_CollectAxioms_runM___redArg
l___private_Lean_Util_CollectAxioms_0__Lean_ExportedAxiomsState_find_x3f___boxed
l___private_Lean_Util_CollectAxioms_0__Lean_exportedAxiomsExt
l___private_Lean_Util_CollectAxioms_0__Lean_instInhabitedExportedAxiomsState
l_id___boxed
l_instBEqOfDecidableEq___redArg___lam__0___boxed
l_instBEqProd___redArg___lam__0___boxed
l_instDecidableEqList___redArg
l_instDecidableEqNat___boxed
l_instDecidableEqProd___redArg
l_instDecidableEqSigma___redArg
l_instDecidableEqString___boxed
l_instDecidableEqUInt64___boxed
l_instDecidableEqUInt8___boxed
l_instMonadExceptOfExceptTOfMonad___redArg___lam__0
l_instReprTupleOfRepr___redArg___lam__0
l_mkPanicMessageWithDecl
l_panic___at___00String_Slice_toNat_x21_spec__0
lean_alloc_closure
lean_alloc_ctor
lean_apply_1
lean_apply_11
lean_apply_12
lean_apply_2
lean_apply_3
lean_apply_4
lean_apply_5
lean_apply_6
lean_apply_7
lean_apply_8
lean_apply_9
lean_array_fget
lean_array_fget_borrowed
lean_array_fset
lean_array_fswap
lean_array_get
lean_array_get_borrowed
lean_array_get_size
lean_array_mk
lean_array_propagate_mark
lean_array_push
lean_array_set
lean_array_size
lean_array_to_list
lean_array_uget
lean_array_uget_borrowed
lean_array_uset
lean_box
lean_box_uint32
lean_box_uint64
lean_byte_array_copy_slice
lean_byte_array_data
lean_byte_array_get
lean_byte_array_mk
lean_byte_array_push
lean_byte_array_size
lean_closure_set
lean_cstr_to_nat
lean_ctor_get
lean_ctor_get_uint32
lean_ctor_get_uint64
lean_ctor_get_uint8
lean_ctor_set
lean_ctor_set_tag
lean_ctor_set_uint32
lean_ctor_set_uint64
lean_ctor_set_uint8
lean_ctor_set_usize
lean_dec
lean_dec_ref
lean_dec_ref_known
lean_del_object
lean_finalize_task_manager
lean_float32_add
lean_float32_beq
lean_float32_decLe
lean_float32_decLt
lean_float32_div
lean_float32_isnan
lean_float32_mul
lean_float32_of_bits
lean_float32_sub
lean_float32_to_bits
lean_float32_to_float
lean_float_add
lean_float_beq
lean_float_decLe
lean_float_decLt
lean_float_div
lean_float_isnan
lean_float_mul
lean_float_of_bits
lean_float_sub
lean_float_to_bits
lean_float_to_float32
lean_get_stdin
lean_inc
lean_inc_n
lean_inc_ref
lean_inc_ref_n
lean_init_task_manager
lean_initialize
lean_initialize_runtime_module
lean_int_add
lean_int_dec_eq
lean_int_dec_le
lean_int_dec_lt
lean_int_div
lean_int_ediv
lean_int_emod
lean_int_mod
lean_int_mul
lean_int_neg
lean_int_sub
lean_internal_panic_unreachable
lean_io_create_dir
lean_io_error_to_string
lean_io_getenv
lean_io_mark_end_initialization
lean_io_prim_handle_flush
lean_io_prim_handle_mk
lean_io_prim_handle_read
lean_io_prim_handle_write
lean_io_process_get_pid
lean_io_read_dir
lean_io_realpath
lean_io_result_get_value
lean_io_result_is_error
lean_io_result_is_ok
lean_io_result_mk_ok
lean_io_result_show_error
lean_io_symlink_metadata
lean_is_exclusive
lean_mark_persistent
lean_mk_array
lean_mk_empty_array_with_capacity
lean_mk_empty_byte_array
lean_mk_string
lean_name_eq
lean_nat_abs
lean_nat_add
lean_nat_dec_eq
lean_nat_dec_le
lean_nat_dec_lt
lean_nat_div
lean_nat_land
lean_nat_log2
lean_nat_lor
lean_nat_lxor
lean_nat_mod
lean_nat_mul
lean_nat_pow
lean_nat_shiftl
lean_nat_shiftr
lean_nat_sub
lean_nat_to_int
lean_obj_once
lean_obj_tag
lean_run_main
lean_sarray_dec_eq
lean_setup_args
lean_st_mk_ref
lean_st_ref_get
lean_string_append
lean_string_compare
lean_string_data
lean_string_dec_eq
lean_string_dec_lt
lean_string_from_utf8_unchecked
lean_string_get_byte_fast
lean_string_hash
lean_string_length
lean_string_memcmp
lean_string_mk
lean_string_push
lean_string_to_utf8
lean_string_utf8_byte_size
lean_string_utf8_extract
lean_string_utf8_extract_fast
lean_string_utf8_get_fast
lean_string_utf8_next_fast
lean_string_validate_utf8
lean_uint32_add
lean_uint32_complement
lean_uint32_dec_eq
lean_uint32_dec_le
lean_uint32_dec_lt
lean_uint32_land
lean_uint32_lor
lean_uint32_shift_left
lean_uint32_shift_right
lean_uint32_sub
lean_uint32_to_nat
lean_uint32_to_uint64
lean_uint32_to_uint8
lean_uint32_xor
lean_uint64_add
lean_uint64_dec_eq
lean_uint64_dec_le
lean_uint64_dec_lt
lean_uint64_div
lean_uint64_land
lean_uint64_lor
lean_uint64_mix_hash
lean_uint64_mod
lean_uint64_mul
lean_uint64_of_nat
lean_uint64_shift_left
lean_uint64_shift_right
lean_uint64_sub
lean_uint64_to_nat
lean_uint64_to_uint32
lean_uint64_to_uint8
lean_uint64_to_usize
lean_uint64_xor
lean_uint8_dec_eq
lean_uint8_dec_lt
lean_uint8_of_nat
lean_uint8_once
lean_uint8_to_nat
lean_uint8_to_uint32
lean_uint8_to_uint64
lean_unbox
lean_unbox_uint32
lean_unbox_uint64
lean_unbox_usize
lean_unsigned_to_nat
lean_usize_add
lean_usize_dec_eq
lean_usize_dec_lt
lean_usize_land
lean_usize_of_nat
lean_usize_once
lean_usize_sub
lean_usize_to_nat
""".split())
_CLI_C_SYMBOLS = {
    "concrete": {
        "l_IO_FS_readFile",
        "lean_st_ref_swap",
    },
    "packaged-concrete": {
        "l_IO_ofExcept___at___00__private_Lean_Parser_Extension_0__Lean_Parser_addBuiltinParserCategory_spec__0___redArg",
        "lean_io_app_path",
    },
}


def _trace_command(artifact):
    if not artifact.is_file():
        raise EmittedAuditError(f"{artifact}: missing build artifact")
    trace = json.loads(artifact.with_name(artifact.name + ".trace").read_text())
    commands = [entry["message"][3:] for entry in trace["log"]
                if entry["level"] == "trace" and entry["message"].startswith(".> ")]
    if len(commands) != 1:
        raise EmittedAuditError(f"{artifact}: expected one recorded build command")
    return shlex.split(commands[0])


def _linked_c(executable):
    response = executable.with_name(executable.name + ".rsp")
    if "@" + str(response.resolve()) not in _trace_command(executable):
        raise EmittedAuditError(f"{executable}: link trace does not name {response}")
    objects = []
    link_args = iter(shlex.split(response.read_text()))
    for arg in link_args:
        if arg in ("-L", "-F", "--sysroot", "-isysroot", "-framework"):
            next(link_args)
        elif arg.endswith((".o", ".o.export")) and not arg.startswith("-"):
            objects.append(Path(arg))
        elif not arg.startswith("-") or arg.startswith("@"):
            raise EmittedAuditError(f"{executable}: unsupported linker input {arg}")
    units = {}
    for obj in objects:
        command = _trace_command(obj)
        sources = [Path(arg) for arg in command if arg.endswith(".c")]
        if len(sources) != 1 or "-c" not in command or str(obj) not in command:
            raise EmittedAuditError(f"{obj}: expected a recorded Lean C compilation")
        source = sources[0].resolve()
        if source in units:
            raise EmittedAuditError(f"{obj}: duplicate translation unit {source}")
        units[source] = command
    if not units:
        raise EmittedAuditError(f"{executable}: no linked Lean C translation units")
    return units


def _c_ast(command, header):
    """Return file-scope definitions and references keyed by their owning declaration."""
    args = command.copy()
    output = args.index("-o")
    del args[output:output + 2]
    args.remove("-c")
    args += ["-fsyntax-only", "-fno-color-diagnostics", "-include", str(header),
             "-Xclang", "-ast-dump"]
    functions, objects, refs = {}, {}, set()
    locals_ = set()
    owner = None
    started = False
    with subprocess.Popen(args, stdout=subprocess.PIPE, text=True, encoding="utf-8") as clang:
        for line in clang.stdout:
            if line.startswith(("|-", "`-")):
                match = _C_DECL.match(line)
                owner = match[2] if match else None
                if started and match is None:
                    raise EmittedAuditError(f"unsupported emitted C declaration: {line.strip()}")
                if owner == _C_MARKER:
                    started = True
                if started and match:
                    qualifiers = line.split("'", 2)[2].split()
                    internal = "static" in qualifiers
                    if match[1] == "VarDecl" and ("extern" not in qualifiers or "cinit" in qualifiers):
                        objects[owner] = internal
                continue
            if not started or owner is None:
                continue
            if (local := _C_LOCAL.match(line)) and "extern" not in local[2].split():
                locals_.add(local[1])
            if "DeclRefExpr " in line:
                match_ref = _C_REF.search(line)
                if not match_ref:
                    raise EmittedAuditError(f"{owner}: unsupported Clang declaration reference")
                kind, ident, name = match_ref.groups()
                if kind in ("Function", "Var"):
                    refs.add((owner, kind, ident, name))
            elif match[1] == "FunctionDecl" and _C_BODY.match(line):
                functions[owner] = internal
            elif "AsmLabelAttr " in line or "GCCAsmStmt " in line or "AliasAttr " in line:
                raise EmittedAuditError(f"{owner}: unsupported assembly or symbol alias")
        if clang.wait() != 0 or not started:
            raise EmittedAuditError("Clang could not inspect the emitted translation unit")
    return functions, objects, {(owner, kind, name) for owner, kind, ident, name in refs
                                if ident not in locals_}


def _inspect_units(units, header):
    with ThreadPoolExecutor(max_workers=4) as pool:
        return dict(zip(units, pool.map(lambda cmd: _c_ast(cmd, header), units.values())))


def _foreign_references(artifacts):
    external_defs = {
        (kind, name)
        for functions, objects, _ in artifacts.values()
        for kind, definitions in (("Function", functions), ("Var", objects))
        for name, internal in definitions.items() if not internal
    }
    for source, (functions, objects, refs) in artifacts.items():
        for owner, kind, symbol in sorted(refs):
            definitions = functions if kind == "Function" else objects
            if (kind, symbol) not in external_defs and symbol not in definitions:
                yield source, owner, symbol


def _start_functions(artifacts, process):
    # Name.mangle for this ASCII declaration under the Lake package prefix.
    # Pin the arity-reduction auxiliary and require its edge from the declared
    # entry. A descendant Lean name confers no authority.
    package = json.loads(process.with_suffix(".setup.json").read_text())["package"]
    entry = f"lp_{package}_{_C_START_DECL.replace('.', '_')}"
    reduced = entry + "___redArg"
    functions, _, refs = artifacts[process]
    if not {entry, reduced} <= functions.keys() or (entry, "Function", reduced) not in refs:
        raise EmittedAuditError(f"{process}: missing compiled {entry} arity-reduction edge")
    return {entry, reduced}


def _check_emitted(artifacts, root, allowlist, process):
    if root not in artifacts or not {"main", "_lean_main"} <= artifacts[root][0].keys():
        raise EmittedAuditError(f"{root}: missing executable root main")
    authorized = _start_functions(artifacts, process) if process is not None else set()
    reached_start = False
    for source, (_, _, refs) in artifacts.items():
        for owner, _, symbol in sorted(refs):
            if symbol in _C_DYNAMIC:
                raise EmittedAuditError(f"{source}: {owner}: dynamic loading {symbol}")
            if symbol in _C_PROCESS:
                if source != process or owner not in authorized:
                    raise EmittedAuditError(
                        f"{source}: {owner}: unauthorized process creation {symbol}"
                    )
                reached_start = True
    if process is not None and not reached_start:
        raise EmittedAuditError(f"{process}: no process reference in {_C_START_DECL}")
    foreign = set()
    for source, owner, symbol in _foreign_references(artifacts):
        if symbol not in allowlist:
            raise EmittedAuditError(f"{source}: {owner}: unlisted foreign symbol {symbol}")
        foreign.add(symbol)
    if stale := allowlist - foreign:
        raise EmittedAuditError(f"stale foreign symbols: {', '.join(sorted(stale))}")


# Each fixture is emitted independently by Lean and compiled with the CLI's C
# compiler and flags. The initialization controls also qualify the emitted edge
# from the module initializer. None of these executables is run.
_SPAWN = 'discard <| IO.Process.spawn { cmd := "audit-control" }'
_EXIT = "def main : IO Unit := pure ()"
_SPAWN_TYPE = "(args : IO.Process.SpawnArgs) : IO (IO.Process.Child args.toStdioConfig)"
_SAFE_BODY = ' := throw (IO.userError "audit control")'


def _emitted_controls(work, header, root, units, artifacts, allowlist):
    def compile_fixture(name, source, template=root, setup=None):
        lean_file = work / f"{name}.lean"
        c_file = lean_file.with_suffix(".c").resolve()
        obj_file = lean_file.with_suffix(".o").resolve()
        lean_file.write_text(source + "\n")
        lean_args = ["lean", "--root=" + str(work.resolve()), "-c", str(c_file),
                     "-o", str(lean_file.with_suffix(".olean"))]
        if setup is not None:
            local_setup = c_file.with_suffix(".setup.json")
            local_setup.write_bytes(setup.read_bytes())
            lean_args += ["--setup", str(local_setup)]
        subprocess.run(lean_args + [str(lean_file)], check=True,
                       env={**os.environ, "LEAN_PATH": str(work.resolve())})
        command = units[template].copy()
        command[command.index("-o") + 1] = str(obj_file)
        command[command.index(str(template))] = str(c_file)
        subprocess.run(command, check=True)
        return c_file, _c_ast(command, header)

    def rejects(name, action, expected):
        try:
            action()
        except EmittedAuditError as error:
            if not str(error).endswith(expected):
                raise EmittedAuditError(f"{name}: expected {expected}, got {error}") from error
        else:
            raise EmittedAuditError(f"{name}: audit accepted the negative control")
        print(f"ok   emitted C audit rejects {name}")

    unauthorized = "unauthorized process creation "
    spawn = unauthorized + "lean_io_process_spawn"
    replacement = '@[extern "lean_io_process_spawn"] def replacement ' + _SPAWN_TYPE + _SAFE_BODY
    fallback = "@[noinline] def fallback " + _SPAWN_TYPE + _SAFE_BODY
    csimp = ("import Lean.Compiler.CSimpAttr\n" + replacement + "\n" + fallback
             + "\n{attr}\ntheorem swap : fallback = replacement := rfl\n"
             + 'def main : IO Unit := discard <| fallback { cmd := "audit-control" }')
    controls = [
        ("Direct", f"def main : IO Unit := {_SPAWN}", " _lean_main: " + spawn, None),
        ("InitAction", f"@[init] def boot : IO Unit := {_SPAWN}\n{_EXIT}", spawn, "l_boot"),
        ("BuiltinAction", f"@[builtin_init] def boot : IO Unit := {_SPAWN}\n{_EXIT}", spawn, "l_boot"),
        ("InitOpaque", f"def boot : IO Unit := {_SPAWN}\n@[init boot] opaque value : Unit\n{_EXIT}",
         spawn, "l_boot"),
        ("Unreferenced", f"unsafe def dead : Except IO.Error Unit := unsafeIO ({_SPAWN})\n{_EXIT}",
         spawn, "_init_l_dead"),
        ("LateExtern", fallback + '\nattribute [extern "lean_io_process_spawn"] fallback\n'
         + 'def main : IO Unit := discard <| fallback { cmd := "audit-control" }',
         " l_fallback___boxed: " + spawn, None),
        ("Closure", "@[noinline] def keep (action : IO.Process.SpawnArgs → Option String → "
         "IO IO.Process.Output) := some action\ndef stored := keep @IO.Process.output\n" + _EXIT,
         unauthorized + "l_IO_Process_output___boxed", "_init_l_stored"),
        ("Partial", f"partial def cycle (n : Nat) : IO Unit := if n == 0 then {_SPAWN} "
         "else cycle (n - 1)\ndef main : IO Unit := cycle 1", spawn, None),
        ("CSimp", csimp.replace("{attr}", "@[csimp]"), " _lean_main: " + spawn, None),
        ("LocalCSimp", csimp.replace("{attr}", "section\n@[local csimp]") + "\nend",
         " _lean_main: " + spawn, None),
        ("ImplementedBy", replacement + "\n"
         + fallback.replace("@[noinline]", "@[implemented_by replacement, noinline]") + '\ndef main : IO Unit := discard <| fallback { cmd := "audit-control" }',
         " _lean_main: " + spawn, None),
        ("Dynlib", 'import Lean.LoadDynlib\ndef main : IO Unit := '
         'discard <| Lean.Dynlib.load "audit-control.so"', "dynamic loading lean_dynlib_load", None),
        ("Unlisted", '@[extern "lean_io_process_child_pid"] opaque foreignPid '
         '(child : IO.Process.Child cfg) : UInt32\n'
         'def readPid (child : IO.Process.Child cfg) := foreignPid child\n' + _EXIT,
         "unlisted foreign symbol lean_io_process_child_pid", None),
        ("Sysroot", "import Lean.Util.Path\ndef main : IO Unit := discard Lean.findSysroot",
         unauthorized + "l_Lean_findSysroot", None),
        ("Lake", 'import Lake.Util.Proc\ndef action := '
         'Lake.rawProc { cmd := "audit-control" }\n' + _EXIT,
         unauthorized + "l_IO_Process_output", None),
        ("MissingRoot", "def entry : IO Unit := pure ()", "missing executable root main", None),
    ]
    cross_module, cross_artifact = compile_fixture(
        "Worker", f"partial def Lean.auditWorker (n : Nat) : IO Unit := if n == 0 then {_SPAWN} "
        "else Lean.auditWorker (n - 1)"
    )
    controls.append(("CrossModule", "import Worker\ndef main : IO Unit := Lean.auditWorker 1",
                     " l_Lean_auditWorker: " + spawn, None))
    for name, source, expected, initializer_ref in controls:
        fixture, artifact = compile_fixture(name, source)
        compiled = {fixture: artifact}
        if name == "CrossModule":
            compiled[cross_module] = cross_artifact
            if ("_lean_main", "Function", "l_Lean_auditWorker") not in artifact[2]:
                raise EmittedAuditError("CrossModule: the root did not call the imported worker")
        if initializer_ref:
            if (f"initialize_{name}", "Function", initializer_ref) not in artifact[2]:
                raise EmittedAuditError(f"{name}: missing emitted initializer edge to {initializer_ref}")
        # Preserve all other foreign references so each fixture tests its one
        # policy violation independently of the production symbol inventory.
        permitted = {symbol for _, _, symbol in _foreign_references(compiled)}
        if name == "Unlisted":
            permitted.remove("lean_io_process_child_pid")
        rejects(name, lambda: _check_emitted(compiled, fixture, permitted, None),
                expected)
    process = _C_PROCESS_MODULE.resolve()
    process_source = Path("Concrete/Native/Process.lean").read_text()
    impostor = """
def Concrete.NativePolicy.AuthorizedJob.start.impostor (args : IO.Process.SpawnArgs) :
    IO IO.Process.Output :=
  Concrete.NativePolicy.withContext "audit-control" do
    let result ← IO.Process.output args
    return { result with stdout := result.stdout ++ "control" }

def main : IO Unit :=
  discard <| Concrete.NativePolicy.AuthorizedJob.start.impostor { cmd := "audit-control" }
"""
    spoofed, artifact = compile_fixture("Impostor", process_source + "\n" + impostor,
                                       process, process.with_suffix(".setup.json"))
    compiled = {source: emitted for source, emitted in artifacts.items()
                if source not in (process, root)}
    compiled[spoofed] = artifact
    permitted = {symbol for _, _, symbol in _foreign_references(compiled)}
    rejects("same-module AuthorizedJob.start impostor",
            lambda: _check_emitted(compiled, spoofed, permitted, spoofed),
            "_AuthorizedJob_start_impostor___lam__0: " + unauthorized + "l_IO_Process_output")
    rejects("stale allowlist",
            lambda: _check_emitted(artifacts, root, allowlist | {"stale_control"}, process),
            "stale foreign symbols: stale_control")


def audit_emitted_cli(executable, controls=False):
    roots = {"concrete": "Main.c", "packaged-concrete": "PackageMain.c"}
    root = (Path(".lake/build/ir") / roots[executable.name]).resolve()
    units = _linked_c(executable)
    with tempfile.TemporaryDirectory(prefix="emitted-audit-", dir=".lake") as work:
        header = Path(work) / "boundary.h"
        header.write_text(f"#include <lean/lean.h>\nextern int {_C_MARKER};\n")
        artifacts = _inspect_units(units, header)
        allowlist = _COMMON_C_SYMBOLS | _CLI_C_SYMBOLS[executable.name]
        _check_emitted(artifacts, root, allowlist, _C_PROCESS_MODULE.resolve())
        print(f"ok   {executable.name}: audited {len(artifacts)} emitted C translation units "
              f"and {len(allowlist)} foreign symbols")
        if controls:
            _emitted_controls(Path(work), header, root, units, artifacts, allowlist)


def _parse_scan_args(argv):
    code_re = None
    i = 2
    if i + 1 < len(argv) and argv[i] == "--code-re":
        code_re = argv[i + 1]
        i += 2
    return code_re, argv[i], argv[i + 1:]


if __name__ == "__main__":
    try:
        if sys.argv[1] == "audit-emitted-cli":
            if sys.argv[3:] not in ([], ["--controls"]):
                raise EmittedAuditError("expected EXECUTABLE [--controls]")
            audit_emitted_cli(Path(sys.argv[2]), controls="--controls" in sys.argv[3:])
            sys.exit(0)
        if sys.argv[1] == "scan-compiler":
            code_re, pat, files = _parse_scan_args(sys.argv)
            sys.exit(scan_compiler(pat, files, code_pattern=code_re))
        if sys.argv[1] == "scan-evidence":
            code_re, pat, files = _parse_scan_args(sys.argv)
            sys.exit(scan(pat, files, EVIDENCE_HEADER, code_pattern=code_re))
        if sys.argv[1] == "scan-tactics":
            code_re, pat, files = _parse_scan_args(sys.argv)
            sys.exit(scan_tactics(pat, files, code_pattern=code_re))
        if sys.argv[1] == "scan":
            code_re, pat, files = _parse_scan_args(sys.argv)
            sys.exit(scan(pat, files, code_pattern=code_re))
        if sys.argv[1] == "examples":
            examples(sys.argv[2], sys.argv[3], sys.argv[4:]); sys.exit(0)
    except (OSError, ValueError, KeyError, StopIteration, LexError, EmittedAuditError,
            subprocess.SubprocessError) as e:
        print(f"error: {e}", file=sys.stderr); sys.exit(3)
    print(f"usage: {sys.argv[0]} scan [--code-re RE] RE FILE... | scan-tactics [--code-re RE] RE FILE... | examples SRC DST FILE...", file=sys.stderr)
    sys.exit(2)
