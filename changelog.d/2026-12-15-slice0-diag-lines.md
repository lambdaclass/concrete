### Refusals name their location as file:line:column

A refusal that cites a rule at a place in a source file or in `Concrete.toml` now prints
`path:line:col` before the byte range, for example
`[rule ConcreteSpec.Core.Slice0Rules.LocalBound@1, src/main.con:2:10, bytes 27..34]` where it printed
`file 0, bytes 27..34`. This is [condition 6](docs/decisions.md#closure-2026-12-07-diagnostics) of
slice 0's closure. The path, the line and the column follow the trap line: relative to the project
root, 1-based, the column counting UTF-8 bytes. Rule IDs, precedence, exit codes and the trap
line are unchanged. Messages are too, except the internal error for a token with an invalid location,
which the registered route does not reach.

`lineAt_columnAt_prefix` (`Concrete/Refusal.lean`) states, for every source and offset, the line as
one more than the number of line endings before the offset (CRLF, a lone CR or a lone LF is one) and
the column as one more than the number of bytes since the last CR or LF. `Refusal.Site.renderIn_file`
and `Refusal.Site.renderIn_manifest` state that a citation prints exactly these when the cited file
was read. `Refusal.Site.position_of_binds` states that they equal the line and column a span bound to
its file carries.

The CLIs render against the files they read (`FilesRead`), `concrete verify` included. A position in
a source file is looked up in the index the loaded file carries, which `positionInFile_eq` shows
equal to the specification's position at every offset; one in `Concrete.toml` is computed from its
bytes. `Driver.selectBuild` takes a second
callback, `onManifest`, which the manifest's reader tells the bytes it read; the theorem-chain gate
restates it. A refused `SOURCE` argument is still cited by bytes of the argument, which is not a file.
