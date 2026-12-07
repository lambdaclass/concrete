#!/usr/bin/env python3
"""Validate source coverage and the shape of the reviewed Slice 0 expectations."""

import json
import re
import sys
from pathlib import Path


def unique_object(pairs):
    result = dict(pairs)
    if len(result) != len(pairs):
        raise ValueError("duplicate JSON key")
    return result


def require(condition, message):
    if not condition:
        raise ValueError(message)


def check(root, inventory):
    data = json.loads(inventory.read_text(encoding="utf-8"), object_pairs_hook=unique_object)
    require(re.fullmatch(r"[0-9a-f]{9,40}", data["spec_revision"]), "invalid spec revision")
    rows = data["fixtures"]
    sources = {p.relative_to(root).as_posix() for p in root.rglob("*.con") if p.is_file()}
    require(rows.keys() == sources,
            f"missing source expectations: {sorted(sources - rows.keys())}; "
            f"missing source files: {sorted(rows.keys() - sources)}")
    for name, row in rows.items():
        require(not (root / name).is_symlink(), f"{name}: source must be a regular file")
        base = {"checked", "unchecked", "value", "exit", "first_trap"}
        trap = row["first_trap"]
        route = row["checked"], row["unchecked"]
        if route == ("admit", "admit"):
            require(row.keys() == base and type(row["value"]) is int
                    and 0 <= row["value"] <= 255 and row["exit"] == row["value"]
                    and trap is None, f"{name}: invalid return expectation")
        elif route == ("refuse", "refuse"):
            require(row.keys() == base | {"rule"}
                    and re.fullmatch(r"(encoding|lex|parse|eligibility|surface|core)/[A-Za-z]+",
                                     row["rule"])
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
    return len(rows)


if __name__ == "__main__":
    try:
        count = check(Path(sys.argv[1]), Path(sys.argv[2]))
    except (KeyError, TypeError, ValueError, OSError) as error:
        sys.exit(f"Slice 0 review inventory: {error}")
    print(f"Slice 0 review inventory covers {count} source fixtures")
