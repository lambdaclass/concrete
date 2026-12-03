- CI: the Lean workspace is built once per run (R-0724 item 4). A new required job, Lean build,
  builds the default targets and every library, warnings refused, and publishes the build products
  keyed by the exact commit and the installed toolchain. Spec build and the four proof jobs each
  restore that build directly instead of building again, so a failure in one never skips the
  others. A missing, altered, out-of-date or mismatched build, an archive member that is not a
  plain file or directory under the build products, a Lean or Lake override and a Lake cache are
  refused before any check runs (`scripts/proofs/shared_build.sh`, controls in
  `scripts/checks/shared_build.sh`). The workflow check refuses a reader that does not
  wait for Lean build alone, restores it conditionally or with a soft-fail, or downloads without the
  archive-name guard (`scripts/checks/lib/workflow_checks.py`). Which checks run, and where, is otherwise unchanged: the
  external re-check still runs on every candidate.
