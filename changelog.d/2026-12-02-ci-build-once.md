- CI: the Lean workspace is built once per run (R-0724 item 4). The Spec build job builds the
  default targets and every library, warnings refused, and publishes the build products keyed by
  the exact commit and the installed toolchain; the four proof jobs restore that build instead of
  building again. A missing, altered, out-of-date or mismatched build is refused before any proof
  check runs (`scripts/proofs/shared_build.sh`, controls in `scripts/checks/shared_build.sh`).
  Which checks run, and where, is unchanged: the external re-check still runs on every candidate.
