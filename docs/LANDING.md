# Land a change

Push the validated branch to `origin/wip/<branch>` and send its head SHA to the
coordinator for review. Once the coordinator clears that revision, open a pull
request and enable auto-merge.

```sh
gh pr create --repo lambdaclass/concrete --base main --head wip/<branch>
gh pr merge --repo lambdaclass/concrete <PR-number> --auto --match-head-commit <reviewed-SHA>
```

GitHub queues the PR once it meets the branch requirements. The `merge_group`
run checks the candidate built on current `main` and any changes ahead of it.
The required **Landing gates** job checks the applicable jobs and matrix legs listed in
[required-checks.txt](../required-checks.txt) in that run attempt.
Every gate must succeed, on pull requests and on merge candidates. A landing checks builds in
compiled code; the Lean kernel's replay of builds and images and the con-leche and nanoda re-checks are
the [release audit](#release-audit).
If retrying CI, rerun all jobs so the attempt contains every result. Resolve
conflicts or failures on the WIP branch and requeue once it clears checks and
review. Use `gh pr checks <PR-number>` for PR checks and
`gh run list --workflow CI --event merge_group` for queue runs.

To wait for a run, use `python3 -I scripts/ci-wait.py <run-id | SHA | branch>`, never `gh run watch`.
It polls at most every 5 minutes, sleeps through a spent API rate limit, and prints one
line with the run, SHA, conclusion and failed jobs; its exit status is 0 for success, 1 for
failure and 3 when there is no verdict. Several `gh run watch` sessions, which poll every
3 seconds, exhausted the shared API budget on 2026-12-02.

## Release audit

The [kernel audit](../.github/workflows/kernel-audit.yml) runs every night on main, on every `v*` tag and on
demand. It gates no landing. **A commit is released only when all of these hold at that exact SHA:**

1. the **Kernel audit** job of a `kernel-audit` run succeeded;
2. **Landing gates** succeeded in main's CI run.

```sh
gh workflow run kernel-audit.yml --repo lambdaclass/concrete --ref <branch-or-tag-at-the-candidate>
gh run list --repo lambdaclass/concrete --workflow kernel-audit.yml --commit <candidate-SHA>
```

A skipped, cancelled, timed-out or undecided check is not a pass, and a result for another commit does not
count. No release automation enforces this yet ([R-0516](../ROADMAP.md#r-0516)): whoever releases checks it.
A red nightly audit is a defect: file it in [ISSUES.tsv](../ISSUES.tsv). The ruling and its reasons are in
[decisions.md](decisions.md#decided-2026-12-30-kernel-replay-release-audit).

## GitHub settings for the coordinator

- Enable **Allow auto-merge**. Protect exactly `main` with **Require a pull
  request before merging**, **Require merge queue**, and **Require status checks
  to pass**. Select **Landing gates** with GitHub Actions as the expected
  source. This replaces the individual gate requirements and the retired
  **Landing record** check.
- Use the **Merge** queue method and enable **Only merge non-failing pull
  requests** (called **Require all queue entries to pass required checks** in
  rulesets). Allow merge commits and leave **Require linear history** off.
  Set the check timeout to cover the full CI run, including runner wait.
- Enforce the rules for admins and apps with no bypass actors, force pushes,
  or branch deletion. The queue is the only path into `main`.
- For the cutover, protect `main` with the checks above and require the PR to
  be up to date. Merge this PR with a merge commit after CI passes on its
  current merge result. Once the workflow is on `main`, require the queue
  before admitting further PRs.

See [GitHub's merge queue settings](https://docs.github.com/en/repositories/configuring-branches-and-merges-in-your-repository/configuring-pull-request-merges/managing-a-merge-queue).
