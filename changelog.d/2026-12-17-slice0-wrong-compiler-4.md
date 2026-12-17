### Wrong-compiler catalogue, round 14 (R-0757)

Repairs to the catalogue's checks; no mutant was measured again.

- A full disk or a failed tool during the replay control gives no verdict. Before, it counted as a failed
  check, so it could have been recorded as a mutant's kill. The logs of P4, P5 and P6, the kills that rest on
  this control, show that each was stopped by the check it names.
- The published-trace check, the dual-route emitter and the manifest reader had the same fault for a file that
  exists but cannot be read. An absent file is still a failed check.
- The x86-64 frame check also requires every byte of a slot to be inside the frame and `leave` to be followed
  by `ret`. Each of its controls, and the stack bound's narrow-pop control, now fails for one rule only.
- `cliRouteKey_inert` (mutant E2 changes neither phase of `concrete build`) takes only the backend and the
  profile; it derives the two selections.
- R-0757's done-when says what happens to a mutant that changes no output of any slice-0 build (V4, E2).
- The catalogue's runner creates its scratch worktree again when a CI runner's checkout has deleted the directory and git still has its registration. The nightly x86-64 planted-bug job failed on this (run 49931517281, attempt 1).
- The controls that expect a tool failure (full disk, unreadable file or policy) and the refused-source control give no answer when the tool fails in another way; they recorded a failed check, which the catalogue's runner could read as a kill.
