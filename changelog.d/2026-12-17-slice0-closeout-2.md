### Slice 0 pages, records and issue rows brought up to date

Documents and records only: no code, proof or gate changes.

- The [user page](docs/slice0/README.md), [README.md](README.md) and [nix/README.md](nix/README.md) no
  longer say that every Linux image links musl (an aarch64-linux image links no libc) or that the proof
  starts at parsed source (it starts at the bytes `concrete build` reads). The verify example uses a new
  output path, since `concrete build` refuses an existing one. The cost of `concrete verify` is measured
  again, with the host, commit and memory.
- The two full exhaustive runs at 19 tokens are recorded: 410,222 programs on both routes, all agreeing, in
  9 h 38 min on aarch64-linux and 4 h 38 min on x86_64-linux
  ([record](docs/decisions.md#decided-2026-12-16-exhaustive-bound)). How many hours "one night" is stays
  with the owner.
- ISS-0124, ISS-0157, ISS-0159 and ISS-0160 state what is done and what is left. All stay open.
- The slice 0 closure rows of the ROADMAP (R-0743, R-0754, R-0756, R-0757, R-0758) state what is done and what
  is left.
