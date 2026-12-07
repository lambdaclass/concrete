"""Qualify required policy roles independently of the flake's inventory."""

import json
from pathlib import Path
import sys


def validate_schema(policy):
    files = policy["files"]
    roles = {"clangDriver", "compiler", "assembler", "linker", "objdump", "sysroot"}
    if policy["target"].endswith("-linux"):
        roles |= {"crt1", "crti", "crtn", "libc", "inspector"}
    else:
        roles.add("libSystem")
    if files.keys() != roles:
        raise ValueError(f"policy file roles differ: {sorted(files.keys() ^ roles)}")
    if any(files[role] != files["clangDriver"] for role in ("compiler", "assembler")):
        raise ValueError("compiler and integrated assembler must identify the clang driver")
    if policy["clangWrapperConfig"] is not None or "--no-default-config" not in policy["compileFlags"]:
        raise ValueError("the unwrapped clang driver must disable default configs")


def main():
    policy = json.loads(Path(sys.argv[1]).read_text())
    validate_schema(policy)
    del policy["files"]["assembler"]
    try:
        validate_schema(policy)
    except ValueError as error:
        if str(error) != "policy file roles differ: ['assembler']":
            raise
    else:
        raise ValueError("policy without an assembler identity was accepted")
    files = policy["files"]
    files["assembler"] = files["objdump"]
    try:
        validate_schema(policy)
    except ValueError as error:
        if str(error) != "compiler and integrated assembler must identify the clang driver":
            raise
    else:
        raise ValueError("policy with a substituted assembler identity was accepted")


if __name__ == "__main__":
    main()
