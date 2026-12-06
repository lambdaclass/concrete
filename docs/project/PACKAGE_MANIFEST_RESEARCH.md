# Package manifest research

This note records precedents from the coordinator's `Package manifest design survey.md` and
its companion research notes. The [manifest pin agreement](../decisions.md#converged-2026-12-06-pin-design)
governs Concrete's frame. The [package plan](../decisions.md#planned-2026-12-06-packages)
sets the order for later work.

## What the surveyed tools changed

| Tool | Design and lessons from its evolution |
| --- | --- |
| Cargo | Rust editions select language semantics per crate. `rust-version` declares a separate minimum compiler version. Edition 2024 removed alternate manifest spellings. Root-only profiles and explicit workspace inheritance make scope visible, while hierarchical Cargo configuration adds inputs outside the manifest. [Editions](https://doc.rust-lang.org/edition-guide/editions/index.html), [compiler minimum](https://doc.rust-lang.org/cargo/reference/rust-version.html), [removed aliases](https://doc.rust-lang.org/edition-guide/rust-2024/cargo-table-key-names.html), [workspaces](https://doc.rust-lang.org/cargo/reference/workspaces.html), [configuration](https://doc.rust-lang.org/cargo/reference/config.html) |
| Go | The `go` line selects language semantics and, since Go 1.21, enforces the compiler minimum. The advisory minimum had let old compilers fail obscurely or build code that depended on a later fix. Minimal version selection determines the build list and `go.sum` authenticates content with help from a checksum database. Fetching and building do not run dependency hooks. [Toolchains](https://go.dev/blog/toolchain), [modules](https://go.dev/ref/mod), [supply chain](https://go.dev/blog/supply-chain) |
| Zig | `build.zig.zon` records package metadata and pins dependency content hashes at fetch locations. Zig added a package fingerprint to distinguish project identity from content and location. The build runner executes dependency build code, so pinned bytes alone leave executable build inputs. [Package manifest](https://github.com/ziglang/zig/blob/master/doc/build.zig.zon.md), [0.14 release notes](https://ziglang.org/download/0.14.0/release-notes.html), [build system devlog](https://ziglang.org/devlog/2026/) |
| Gleam | `gleam.toml` declares a compiler range that is checked per package. The generated lock records resolved versions and source identities. Gleam regularized its key spellings while retaining aliases, and began refusing extra dependency fields. It also corrected a fetch path that took checksums and requirements from unsigned API data in place of verified registry metadata. [Manifest](https://gleam.run/documentation/gleam-toml-reference), [extra fields](https://github.com/gleam-lang/gleam/blob/main/changelog/v1.13.md), [key spelling](https://github.com/gleam-lang/gleam/blob/main/changelog/v1.15.md), [registry fix](https://github.com/gleam-lang/gleam/blob/main/changelog/v1.18.md) |
| Elixir and Hex | Mix declares dependencies in executable `mix.exs` and permits dependency-specific build commands. Hex uses registry metadata and checksums. Its later fixes extended verification across fetch and cache paths and bounded downloads before verification. Identical inputs can now produce identical release archives for checksum comparison. [Mix dependencies](https://mix.hexdocs.pm/Mix.Tasks.Deps.html), [Hex changelog](https://github.com/hexpm/hex/blob/main/CHANGELOG.md) |
| Elm | Applications pin exact compiler and dependency versions in `elm.json`. Packages declare ranges. Publishing enforces version increments from the public API type diff. A behavior change with identical signatures illustrates the limit of that check. [Application manifest](https://github.com/elm/compiler/blob/master/docs/elm.json/application.md), [package manifest](https://github.com/elm/compiler/blob/master/docs/elm.json/package.md), [behavior-change report](https://github.com/elm/elm-lang.org/issues/868) |
| uv | `uv.lock` records a universal resolution with platform markers. The resolver records inputs such as an `exclude-newer` cutoff so a relative date cannot silently change a locked resolution. Python's standardized `pylock.toml` separately illustrates mandatory archive hashes and an installation plan that needs no new resolution. [uv resolution](https://docs.astral.sh/uv/concepts/resolution/), [PEP 751](https://peps.python.org/pep-0751/) |
| pnpm | pnpm 11 consolidated pnpm configuration and stopped inheriting another tool's environment variables. Its lock records the resolved package-manager version while the manifest can declare a range. Dependency build scripts require approval and blocked scripts fail installation by default. [pnpm 11](https://pnpm.io/blog/releases/11.0), [supply-chain settings](https://pnpm.io/supply-chain-security) |
| Bun | Bun introduced the text `bun.lock` because binary `bun.lockb` was hard to review, and reported that the binary format was unnecessary for speed. Dependency lifecycle scripts are restricted to trusted dependencies. [Text lockfile](https://bun.com/blog/bun-lock-text-lockfile), [lifecycle scripts](https://bun.com/docs/pm/lifecycle) |
| Deno | `deno.lock` records versions and integrity hashes for remote, npm and JSR dependencies. Frozen mode refuses changes to the lock. Deno restricts npm lifecycle scripts and added dependency-age controls to limit immediate uptake of newly published versions. [Lockfile](https://docs.deno.com/examples/dependency_lockfile_tutorial/), [supply-chain controls](https://docs.deno.com/runtime/packages/supply_chain/) |

## Lessons for Concrete

- Make rule selection exact and enforce it before decoding schema fields. Define key spellings
  and refusal behavior before projects rely on accidental aliases or ignored fields. Bind the
  root manifest's exact bytes in certificates, including replay of refusals. The
  [manifest pin agreement](../decisions.md#converged-2026-12-06-pin-design) records the base Slice 0
  schema, when reserved tables can be admitted and how to test refusal precedence. The base
  schema admits `[budgets] ssa-work-ticks` for compiler work, with a default of `64000000`.
  The amendment admits `[policy] max-stack-bytes` for Slices 0 and 1, measured in bytes with a
  default of 8 MiB. Step 7d uses the same static bound from final linked binaries for build
  admission and facts reporting, and binds the resolved limit in replay, including its default.
  See the [stack-budget amendment](../decisions.md#amendment-2026-12-06-stack-budget).
- Keep dependency name and version, fetch location, and verified content identity distinct.
  Prefer a reviewable, versioned lockfile with mandatory hashes and recorded resolution inputs.
  Test that altered content and lock hashes fail, including offline and cached paths. A hash
  authenticates bytes against an expected value. Publisher provenance also requires authenticated
  metadata that binds the publisher to that value.
- Keep fetch and build free of dependency scripts and retain consumer authority over policy.
  Decide the dependency identity and provenance contract before module boundaries depend on it.
  Evaluate resolution, explicit workspace inheritance, registry controls and publishing in Phase G.
