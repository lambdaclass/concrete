"""Translate the current Lake-layout helper's invocations to the installed plan.

Remove this adapter with the helper in 7d.2.
"""

import json
import os
from pathlib import Path
import sys


def main():
    policy = json.loads(Path(__file__).with_name("tool-policy.json").read_text())
    files = {role: entry["path"] for role, entry in policy["files"].items()}
    # The helper always ends its invocation with the input(s), -o, and the output.
    args = sys.argv[1:]
    if len(args) < 3 or args[-2] != "-o":
        raise ValueError("invalid native helper invocation")
    if "-c" in args:
        source = args[-3]
        if not source.endswith((".ll", ".s")) or source != Path(source).name:
            raise ValueError("invalid native helper source")
        flags = [flag.replace("{stage}", os.getcwd()) for flag in policy["compileFlags"]]
        command = [files["clangDriver"], *flags, source]
    else:
        objects = [arg for arg in args[:-2] if arg.endswith(".o") and arg == Path(arg).name]
        if not objects:
            raise ValueError("native helper supplied no objects")
        command = [files["linker"], *policy["linkFlags"]]
        for role in policy["linkOrder"]:
            command.extend(objects if role == "{objects}" else [files[role]])
    os.execve(command[0], [*command, *args[-2:]],
              dict(policy["environment"], TMPDIR=os.getcwd()))


if __name__ == "__main__":
    main()
