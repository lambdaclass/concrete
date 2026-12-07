#!/usr/bin/env python3
"""Validate source coverage and the shape of the reviewed Slice 0 expectations."""

import json
import re
import sys
import tempfile
from pathlib import Path


# Source refusals cited by RefusalCause.citation and CoreContext.rule in StageInterface.lean.
SHARED_REFUSALS = {
    "encoding/Lexed", "lex/Lexed", "parse/Parsed",
    "eligibility/AdmittedProduction", "eligibility/DecimalLiteral",
    "surface/EntryName", "surface/NamedBinding", "surface/Returns",
    "surface/ReachableBody", "surface/ExpectedTypeLiteral", "surface/LocalBound",
    "surface/FreshLocal", "surface/UnreservedLocal", "core/LiteralTyped", "core/LocalsUsed",
}
# The legacy pending rows compare RefusalCause.code, which groups two surface rules
# with eligibility and the remaining surface rules with Core.
PENDING_RULES = {
    "syntax": {"encoding/Lexed", "lex/Lexed", "parse/Parsed"},
    "unsupported_form": {
        "eligibility/AdmittedProduction", "eligibility/DecimalLiteral",
        "surface/EntryName", "surface/NamedBinding",
    },
}
PENDING_RULES["checker"] = SHARED_REFUSALS - set().union(*PENDING_RULES.values()) | {
    "core/AdditionFits",
}

# Boundary probes for integerDigitLimit in Concrete/Lex.lean.
DIGIT_LIMIT = 1024
DIGITS_AT_LIMIT = "review/digits_at_limit.con"
DIGITS_OVER_LIMIT = "review/digits_over_limit.con"
SCANNER_CUTOFF = {"outcome": "incomplete", "rule": "lex/WithinLimit"}


def unique_object(pairs):
    result = dict(pairs)
    if len(result) != len(pairs):
        raise ValueError("duplicate JSON key")
    return result


def require(condition, message):
    if not condition:
        raise ValueError(message)


def agrees_with_manifest(program, expect, row):
    admitted = row["checked"] == "admit"
    match expect.split(" "):
        case ["exit", status, "-"] | ["llvm", "exit", status, "lcb", "resource", _, _, _]:
            return admitted and row["exit"] == int(status)
        case ["trap", kind, _, stderr]:
            trap = row["first_trap"]
            if trap is None or trap["kind"] != kind:
                return False
            line = (f"concrete: trap: overflow at {program[4:]}:{trap['line']}:{trap['column']}"
                    f" (site {trap['site']})\n")
            return bytes.fromhex(stderr) == line.encode("utf-8")
        case ["refuse", "1", _, citation, _, _]:
            rule = citation.split("@")[0]
            return not admitted and row["rule"].split("/")[1] == (
                "ReachableBody" if rule == "STMT-14" else rule)
        case ["pending-refusal", "1", kind]:
            return not admitted and row["rule"] in PENDING_RULES[kind]
        case _:
            return False


def check(root, inventory, manifest_rows):
    data = json.loads(inventory.read_text(encoding="utf-8"), object_pairs_hook=unique_object)
    require(isinstance(data, dict) and data.keys() == {"spec_revision", "fixtures"},
            "expected exactly spec_revision and fixtures at the top level")
    require(re.fullmatch(r"[0-9a-f]{9,40}", data["spec_revision"]), "invalid spec revision")
    rows = data["fixtures"]
    require(isinstance(rows, dict), "fixtures must be an object")
    sources = {p.relative_to(root).as_posix() for p in root.rglob("*.con") if p.is_file()}
    require(rows.keys() == sources,
            f"missing source expectations: {sorted(sources - rows.keys())}; "
            f"missing source files: {sorted(rows.keys() - sources)}")
    for name, row in rows.items():
        require(not (root / name).is_symlink(), f"{name}: source must be a regular file")
        base = {"checked", "unchecked", "value", "exit", "first_trap"}
        if name == DIGITS_OVER_LIMIT:
            require("scanner" in row, f"{name}: missing scanner cutoff expectation")
            require(row["scanner"] == SCANNER_CUTOFF,
                    f"{name}: invalid scanner cutoff expectation")
            base.add("scanner")
        else:
            require("scanner" not in row, f"{name}: unexpected scanner cutoff expectation")
        trap = row["first_trap"]
        route = row["checked"], row["unchecked"]
        if route == ("admit", "admit"):
            require(row.keys() == base and type(row["value"]) is int and type(row["exit"]) is int
                    and 0 <= row["value"] <= 255 and row["exit"] == row["value"]
                    and trap is None, f"{name}: invalid return expectation")
        elif route == ("refuse", "refuse"):
            require(row.keys() == base | {"rule"} and row["rule"] in SHARED_REFUSALS
                    and row["value"] is None and row["exit"] is None and trap is None,
                    f"{name}: invalid shared refusal expectation")
        else:
            require(route == ("refuse", "admit") and row.keys() == base | {"rule"}
                    and row["rule"] == "core/AdditionFits"
                    and row["value"] is None and row["exit"] == 134
                    and isinstance(trap, dict), f"{name}: invalid unchecked trap expectation")
            raw = (root / name).read_bytes()
            require(trap.keys() == {"kind", "start", "stop", "line", "column", "site"}
                    and trap["kind"] == "arithmeticOverflow"
                    and all(type(trap[key]) is int and trap[key] >= 0
                            for key in ("start", "stop", "line", "column", "site"))
                    and trap["stop"] == trap["start"] + 1
                    and raw[trap["start"]:trap["stop"]] == b"+",
                    f"{name}: trap span must select one plus byte")
            prefix = re.split(rb"\r\n|\r|\n", raw[:trap["start"]])
            require((trap["line"], trap["column"]) == (len(prefix), len(prefix[-1]) + 1),
                    f"{name}: trap coordinates disagree with source bytes")
    for name, digits in ((DIGITS_AT_LIMIT, DIGIT_LIMIT), (DIGITS_OVER_LIMIT, DIGIT_LIMIT + 1)):
        source = (root / name).read_bytes()
        require(re.fullmatch(rb"fn main\(\) -> u8 \{ return [1-9][0-9]{%d}; \}\n"
                             % (digits - 1), source),
                f"{name}: expected a decimal return literal with {digits} digits")
    for _, program, expect in manifest_rows:
        prefix = "con:tests/slice0/"
        if program.startswith(prefix):
            name = program[len(prefix):]
            require(agrees_with_manifest(program, expect, rows[name]),
                    f"{name}: source expectation disagrees with test manifest")
    return len(rows)


def check_controls(root, inventory, manifest_rows):
    text = inventory.read_text(encoding="utf-8")
    with tempfile.TemporaryDirectory() as directory:
        mutant = Path(directory) / "slice0-fixtures.json"
        def rejects(planted, diagnostic):
            require(planted != text, f"control changed nothing for {diagnostic!r}")
            mutant.write_text(planted, encoding="utf-8")
            try:
                check(root, mutant, manifest_rows)
            except ValueError as error:
                require(diagnostic in str(error), f"control expected {diagnostic!r}, got {error}")
            else:
                raise ValueError(f"control accepted a mutation targeting {diagnostic!r}")

        data = json.loads(text)
        rejects('{"fixtures": {},' + text.lstrip()[1:], "duplicate JSON key")
        rejects(json.dumps({**data, "extra": None}), "expected exactly")
        rejects(json.dumps({**data, "fixtures": []}), "fixtures must be an object")
        rows = data["fixtures"]
        drift = "source expectation disagrees with test manifest"
        for name, update, diagnostic in (
            ("overflow.con", {"first_trap": {**rows["overflow.con"]["first_trap"],
                                             "column": 999}}, "trap coordinates disagree"),
            ("review/arrow_split.con", {"rule": "lex/InventedRule"}, "invalid shared refusal"),
            ("zero.con", {"exit": False}, "invalid return expectation"),
            ("trap.con", {"first_trap": {**rows["trap.con"]["first_trap"], "site": 999}}, drift),
            ("after_return.con", {"rule": "surface/Returns"}, drift),
            ("syntax_error.con", {"rule": "surface/Returns"}, drift),
            ("lcb_value_limit.con", {"value": 43, "exit": 43}, drift),
            (DIGITS_OVER_LIMIT,
             {"scanner": {"outcome": "refuse", "rule": "lex/WithinLimit"}},
             "invalid scanner cutoff expectation"),
            (DIGITS_AT_LIMIT, {"scanner": SCANNER_CUTOFF}, "unexpected scanner cutoff expectation"),
            ("zero.con", {"scanner": SCANNER_CUTOFF}, "unexpected scanner cutoff expectation"),
        ):
            changed = {**rows, name: {**rows[name], **update}}
            rejects(json.dumps({**data, "fixtures": changed}), f"{name}: {diagnostic}")
        over_limit = dict(rows[DIGITS_OVER_LIMIT])
        del over_limit["scanner"]
        changed = {**rows, DIGITS_OVER_LIMIT: over_limit}
        rejects(json.dumps({**data, "fixtures": changed}),
                f"{DIGITS_OVER_LIMIT}: missing scanner cutoff expectation")


if __name__ == "__main__":
    try:
        root, inventory, manifest_rows_path = map(Path, sys.argv[1:4])
        manifest_rows = [line.split("\t") for line in manifest_rows_path.read_text().splitlines()]
        count = check(root, inventory, manifest_rows)
        if sys.argv[4] != "1":
            check_controls(root, inventory, manifest_rows)
    except (KeyError, TypeError, ValueError, OSError) as error:
        sys.exit(f"Slice 0 review inventory: {error}")
    print(f"Slice 0 review inventory covers {count} source fixtures")
