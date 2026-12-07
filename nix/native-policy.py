"""Render and qualify the native execution plan declared by the flake."""

import copy
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys


def file_identity(path):
    resolved = Path(path).resolve(strict=True)
    if resolved.is_dir():
        digest = subprocess.check_output(
            ["nix", "--extra-experimental-features", "nix-command",
             "hash", "path", "--base16", str(resolved)], text=True
        ).strip()
        algorithm = "nar-sha256"
    else:
        with resolved.open("rb") as source:
            digest = hashlib.file_digest(source, "sha256").hexdigest()
        algorithm = "sha256"
    return dict(path=path, resolvedPath=str(resolved), algorithm=algorithm, digest=digest)


def render(plan, closure):
    identities = {path: file_identity(path) for path in sorted(set(plan["files"].values()))}
    files = {role: identities[path] for role, path in plan["files"].items()}
    for entry in files.values():
        for key in ("path", "resolvedPath"):
            if store_root(entry[key]) not in closure:
                raise ValueError(f"{entry[key]} is outside the declared Nix closure")
    return dict(plan, files=files, storeClosure=closure)


def store_root(path):
    # split('/nix/store/hash-name/subpath')[:4] identifies the owning store output.
    return "/".join(path.split("/")[:4])


def validate(candidate, expected):
    if candidate.keys() != expected.keys():
        raise ValueError("policy fields differ")
    for field in expected:
        if candidate[field] != expected[field]:
            raise ValueError(f"policy field differs: {field}")


def require_rejection(candidate, expected, field):
    try:
        validate(candidate, expected)
    except ValueError as error:
        if str(error) == f"policy field differs: {field}":
            return
        raise
    raise ValueError(f"modified {field} was accepted")


def run(args, env):
    return subprocess.check_output(args, env=env, text=True)


def smoke(policy):
    files = {role: entry["path"] for role, entry in policy["files"].items()}
    env = dict(policy["environment"], TMPDIR=os.getcwd())
    flags = [arg.replace("{stage}", os.getcwd()) for arg in policy["compileFlags"]]
    # Exercise startup, libc and process exit, including the integrated assembler.
    Path("main.ll").write_text(
        "declare void @abort()\n"
        "define i32 @main(i32 %argc, ptr %argv) {\n"
        "  %valid = icmp eq i32 %argc, 1\n"
        "  br i1 %valid, label %ok, label %fail\n"
        "ok:\n  ret i32 0\n"
        "fail:\n  call void @abort()\n  unreachable\n}\n"
    )
    run([files["clangDriver"], *flags, "main.ll", "-o", "main.o"], env)
    inputs = ["main.o" if role == "{objects}" else files[role]
              for role in policy["linkOrder"]]
    Path("repeat").mkdir()
    for output in ("smoke", "repeat/smoke"):
        run([files["linker"], *policy["linkFlags"], *inputs, "-o", output], env)
    if Path("smoke").read_bytes() != Path("repeat/smoke").read_bytes():
        raise ValueError("linking in a different output directory changed the image")
    inspect(policy, "smoke", env)
    run([os.path.abspath("smoke")], env)


def inspect(policy, path, env):
    files = {role: entry["path"] for role, entry in policy["files"].items()}
    if policy["target"].endswith("-linux"):
        image = run([files["inspector"], "-l", "-S", "-d", "-W", path], env)
        if re.search(r"\bINTERP\b|\bDYNAMIC\b|\.(?:interp|dynamic)\b", image):
            raise ValueError("static ELF contains interpreter or dynamic metadata")
    else:
        image = run([files["objdump"], "--macho", "--private-headers", path], env)
        for command in ("LC_CODE_SIGNATURE", "LC_LOAD_DYLINKER", "/usr/lib/libSystem.B.dylib"):
            if command not in image:
                raise ValueError(f"Mach-O is missing {command}")
        if "LC_UUID" in image:
            raise ValueError("Mach-O contains a UUID")


def qualify_installed(policy, cli, fixture):
    shutil.copyfile(fixture, "answer.con")
    Path("Concrete.toml").write_text('language-rules-version = "0.1"\n')
    env = dict(policy["environment"], PATH="/no-ambient-tools", HOME="/no-ambient-home",
               CONCRETE_SLICE0_CLANG="/no-ambient-clang",
               CONCRETE_SLICE0_REFERENCE_CLANG="/no-ambient-reference",
               TMPDIR=os.getcwd())
    run([cli, "help"], env)
    run([cli, "facts"], env)
    run([cli, "build", "answer.con", "-o", "out"], env)
    for backend in ("llvm", "lcb"):
        image = Path("out", backend + ".exe")
        inspect(policy, str(image), env)
        status = subprocess.run([str(image.resolve())], env=env, check=False).returncode
        if status != 42:
            raise ValueError(f"installed CLI's {backend} image exited with {status}")


def main():
    operation, output = sys.argv[1:]
    attrs = json.loads(Path(os.environ["NIX_ATTRS_JSON_FILE"]).read_text())
    closure = {entry["path"]: entry["narHash"] for entry in attrs["nativeClosure"]}
    expected = render(attrs["plan"], closure)
    out = Path(output)
    out.mkdir()
    if operation == "generate":
        (out / "tool-policy.json").write_text(json.dumps(expected, sort_keys=True, indent=2) + "\n")
        return
    candidate = json.loads(Path(attrs["candidate"]).read_text())
    validate(candidate, expected)
    installed = {entry["path"]: entry["narHash"] for entry in attrs["packageClosure"]}
    if any(installed.get(path) != digest for path, digest in closure.items()):
        raise ValueError("installed package is missing a pinned native store output")
    role = "crt1" if "crt1" in candidate["files"] else "libSystem"
    missing = copy.deepcopy(candidate)
    del missing["files"][role]
    require_rejection(missing, expected, "files")
    substituted = copy.deepcopy(candidate)
    substituted["files"][role] = candidate["files"]["objdump"]
    require_rejection(substituted, expected, "files")
    modified_digest = copy.deepcopy(candidate)
    modified_digest["files"][role]["digest"] = "0" * 64
    require_rejection(modified_digest, expected, "files")
    missing_runtime = copy.deepcopy(candidate)
    del missing_runtime["storeClosure"][next(iter(closure))]
    require_rejection(missing_runtime, expected, "storeClosure")
    reordered = copy.deepcopy(candidate)
    reordered["linkOrder"].reverse()
    require_rejection(reordered, expected, "linkOrder")
    smoke(candidate)
    qualify_installed(candidate, attrs["cli"], attrs["fixture"])
    (out / "result").write_text("Policy, negative controls and link smoke passed.\n")


if __name__ == "__main__":
    main()
