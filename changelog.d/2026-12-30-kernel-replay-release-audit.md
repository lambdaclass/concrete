### Kernel replay is a release audit (R-0743 step 7d.4, R-0754, R-0702; ISS-0201)

Owner ruling of 2026-12-30 ([record](docs/decisions.md#decided-2026-12-30-kernel-replay-release-audit)): the Lean kernel's
replay of builds and images is an audit every release needs, not a part of every build. It amends item 4 of the
2026-12-09 bar. No theorem, receipt format or published file changes.

- `concrete verify --compiled` and the development CLI's `concrete verify-image --compiled` evaluate in compiled
  code the terms the kernel evaluates in `concrete verify` and `concrete verify-image`
  (`Concrete.Native.Verify.lcb`, `llvm`, `lcbImage`). Their verdict starts `checked … in compiled code, not by the
  Lean kernel`. Without the option both commands still have the kernel check, so no existing use became weaker.
- The installed CLI's `verify-image`, always compiled, printed `verified`; it now prints `checked in compiled code,
  not by the Lean kernel: the image's certificate`.
- `concrete facts` and the trust report state who checks a build and on which premises
  (`Concrete.Premises.buildCheckLines`), and their gates refuse a compiler-checked build worded as kernel-checked.
  The trust report's summary may now have 74 lines instead of 60.
- New workflow `.github/workflows/kernel-audit.yml`: nightly, on `v*` tags and on demand. It runs the kernel's
  replay of builds and images (`tests.sh audit`, a new shard), the kernel's check of an installed compiler's image,
  and the con-leche and nanoda re-checks. `scripts/checks/lib/workflow_checks.py` fixes its triggers, jobs and verdict.
- Landing CI runs the same controls with `--compiled` (`tests.sh verify`) and no longer runs the two external
  re-checks or the installed image's kernel check. The `leanchecker` replay of the proofs stays on every landing.
- [LANDING.md](docs/LANDING.md#release-audit) states the release rule. No automation enforces it yet (R-0516).
