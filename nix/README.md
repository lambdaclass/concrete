# Slice 0 Nix package

Nix is the supported installation route for `x86_64-linux`, `aarch64-linux`, and
`aarch64-darwin`. Install with `nix profile add .#concrete` or run
`nix run .#concrete -- help`. The package currently provides `help`, `facts`,
`--version`, and `check-native-policy`. **Native `build` is unavailable until the 7d.2 Lean
runner lands.** The app starts the Lean executable directly.

## 7d.2 runner contract

Import [NativePolicy.lean](NativePolicy.lean). At startup, resolve the
executable's installation root and read `share/concrete/tool-policy.json`.
`load target digest path` first hashes the exact bytes with SHA-256 against
`nativePolicyDigest` from the build-generated `PolicyAnchor.lean`. The same
module supplies the compiled-in target. A policy cannot supply its own anchor.
Schema 2 uses Lean's compact JSON with sorted keys and a final LF. Its file
and NAR digests are lowercase hexadecimal SHA-256. A file entry binds the
declared path, fully resolved path, and bytes. A tool entry adds its pinned
LLVM revision. The decoder selects a typed platform with Linux musl inputs or
the macOS SDK input. The policy records the Nix reference graph's NAR hashes
and the individual shared library identities. The Darwin policy also binds the
environment launcher's declared path, resolved target and bytes, and the SDK
library stubs that can be reached through reexports.

Use `verifyFiles` before starting native jobs, and execute the same validated
policy for build and replay. The immutable Nix store provides stable path
resolution and bytes between verification and use. The Linux CLI is a static
PIE linked with pinned Nix glibc and has no ELF interpreter. Its generated Linux
programs use static musl. The pinned Lean archives depend on glibc-specific
symbols including `__fprintf_chk` and `gnu_get_libc_version`.

The **trusted macOS process startup** assumption covers dyld and Apple system
libraries loaded before Lean starts the CLI or its native tools. The Darwin CLI
rejects loader overrides it can observe before dispatch. The startup assumption
also requires the caller to exclude loader overrides before dyld starts.
Native child jobs specify their complete environment and disable inheritance.
Linux and jobs with an empty environment spawn directly. For nonempty Darwin
environments, Lean 4.35.0 sets `environ` to null before calling `setenv` in the
child. These jobs supply the environment through policy-verified GNU `env -i`
after exec. Verification requires the configured launcher path to match the
policy and checks the launcher and its Nix dylibs with the other pinned files.
The launcher rejects command paths containing `=`, which GNU `env` would
interpret as assignments. All dispatch rejects empty or malformed environment
keys before spawning. The tools and native jobs share the deployment target in
`policy-platform.nix`.

`Policy.compile` consumes LLVM IR and `Policy.assemble` consumes assembly.
Both use the pinned unwrapped clang with the integrated assembler and disable
default driver configuration. `Policy.link` receives the backend's ordered
objects and `Policy.inspect` selects the target's image inspector. Each
returns a `Job` with these fields.

| Field | Meaning |
| --- | --- |
| `executable` | Declared path used for argv dispatch, resolved executable path, byte SHA-256, tool revision |
| `argv` | Literal argument vector, excluding argv[0], with no shell parsing or late substitutions |
| `env` | Entire environment, including a deterministic locale, time zone and timestamps, with stage-local TMPDIR where needed |
| `cwd` | Absolute private stage directory |
| `outputs` | Ordered output paths relative to the stage |
| `orderedInputs` | Typed sequence of stage paths and pinned file identities in consumption order |

Linux link order is `crt1.o`, `crti.o`, the supplied objects, `libc.a`,
`crtn.o`. All four pinned inputs come from musl's runtime output.
Darwin links the supplied objects and the SDK's `libSystem.tbd`. The linked
Mach-O uses the host's `/usr/lib/dyld` and `/usr/lib/libSystem.B.dylib`.
7d.2 owns the exact execution premises for those components and their
registration in the receipt consumed by replay. The package records the
paths here without assigning premise IDs ahead of that receipt contract.

7d.2 must record the LLVM component and launcher, the LCB body and runtime SSA
input, the in-process lowering of that runtime input to assembly, and their
respective object and image bytes. Bind the complete typed jobs and their
input/output identities to build and replay. The current policy qualification
uses the registered producers and the pinned LCB library to exercise this
handoff. Publication remains part of the 7d.3 cutover.

## Qualification

Run `nix build .#concrete .#checks.<system>.native-tool-policy` on the native
host. The package builds a second installation of the same entry point with a
digest anchored to writable copies of the pinned inputs. After a successful
`check-native-policy`, it changes one input at a time and requires that command
to identify the changed path. This covers the SDK stubs reached through
reexports and, on Darwin, launcher byte substitution, symlink retargeting and
dylib byte substitution. The qualification derivation also substitutes the
policy JSON beside a copy of the release executable and checks dispatch and
loader environment controls.

Generation takes the runtime identities from the ELF loader listing or Mach-O
dylib listing. Qualification independently resolves ELF dependencies from
dynamic entries and Mach-O dependencies from the load commands. On Darwin,
generation records SDK inputs opened by ld64.lld and qualification derives
the SDK dependencies and order from the pinned TAPI stubs. The smoke checks
compare the linker's observed inputs against independently derived expectations.

Both registered producers run in two work directories. The check compares
retained files, executes the answer and overflow fixtures, checks static ELF
headers, and verifies the Darwin load commands and ad-hoc SHA-256 page hashes
in Lean. CI runs this check on each release target. Two independent hosts per
target remain the release reproducibility requirement.
