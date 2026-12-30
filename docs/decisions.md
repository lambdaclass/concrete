# Owner Decisions

This chapter records the language questions that only the project owner decides, OD1 to OD157 of
[the decision record](#owner-decisions), and how each was answered. Every one is answered:
OD1 to OD32 and OD47 on 2026-10-29, the entries OPEN-33 to OPEN-157 on 2026-10-31 and 2026-11-01
(OD94 was withdrawn: MOD-1 already refuses its case, bug 337), and the questions raised while
recording them on 2026-11-02. The entry IDs are retired and never
reused; their anchors stay, so links to them land on the answer.

The answers of 2026-10-31, 2026-11-01 and 2026-11-02 are recorded here before the rules that carry them are written.
The chapters state these decided rules now (owner revision, 2026-11-03), before being rewritten as Lean, the only normative source of the language
([ROADMAP.md](../ROADMAP.md#phases), phases B–D); until then, where a chapter still describes
the earlier behaviour, the answer below governs, and the code follows as its new-compiler slice lands.

The shape of Core was approved provisionally on 2026-11-05 ([stage A2a](#decided-2026-11-05)): it binds the design, and the owner freezes Core at stage A2c, after the four design theorems are proved against the proposed `Spec.lean` and the integration stage A2i (2026-11-06) is accepted (freeze timing revised to 0.1 on [2026-11-22](#decided-2026-11-22-roadmap-reordering)). The project and architecture decisions are recorded here too, [below](#decided-project).

<a id="decided-2026-12-30-kernel-replay-release-audit"></a>
## Decided 2026-12-30 — Kernel replay is a release audit

Status: decided (the ruling below); how it is implemented is this change's proposal, open to owner review,
as are the questions under "Open". Amends item 4 of the [bar decision](#decided-2026-12-09-top-bar)
Source: owner (Federico), 2026-12-30, relayed to the agent in a task brief, not typed in its session. The
brief states the decision as: "kernel image replay should be a release audit, not part of every build."

Context. For a release, the owner's 2026-12-09 ruling wants every compiler output replayed in the Lean kernel.
That replay is slow and has no bound: about 41 s and 3.7 GB for the image of `return 20 + 22`, and at 32
additions, each bound by its own `let`, no answer at all ([ISS-0201](../ISSUES.tsv)). `concrete build` never ran
it; the pull-request and merge-queue CI did, on every landing.

What changes:

1. **A normal build is compiler-checked.** `concrete build` makes and checks its receipts in compiled code, as
   before. That those checks accept rests on the catalog's Lean-compiler and Lean-runtime premises, which the
   trust report and `concrete facts` now state for every published build.
2. **The kernel's replay is an audit, asked for by name.** `concrete verify`, and the development CLI's
   `concrete verify-image` for an LCB image, keep their meaning: the Lean kernel evaluates the checks. The new
   `--compiled` option of both evaluates the same terms on the same bytes in compiled code. The weaker check is
   the one that must be spelled out, so no existing use of `concrete verify` became weaker.
3. **Every release needs the audit.** A commit is released only when the
   [kernel audit](../.github/workflows/kernel-audit.yml) succeeded at that exact commit
   ([rule](LANDING.md#release-audit)). It holds the kernel's replay of builds and images, the kernel's check
   of an image the installed compiler published, and the con-leche and nanoda re-checks. It runs every night
   on main, on every `v*` tag and on demand. An undecided, timed-out or skipped check is not a pass.
4. **A landing does not need it.** Pull requests and the merge queue run the same controls through
   `--compiled`. The con-leche and nanoda re-checks leave the merge queue too, which is the cadence the
   [2026-11-22 reordering](#decided-2026-11-22-roadmap-reordering) set for them
   ([R-0702](../ROADMAP.md#r-0702)).
5. **No compiler-checked build is presented as kernel-checked.** A compiled verdict starts `checked … in
   compiled code, not by the Lean kernel`; only the kernel's starts `verified`. The installed CLI's
   `verify-image`, which has no kernel to run, printed a bare `verified` before. No published file claims a
   kernel's check.

Amendment to the bar's item 4, "`concrete verify` replays each build in the Lean kernel, so that no compiler
output depends on `P_lean_compiler`": it now holds of the outputs the audit accepts and not of every build.
Item 4 stays a closure condition of slice 0, met by the audit on the closure candidate.

What does not change:

- every theorem, and what the terms' truth establishes (`Concrete.Native.Verify.lcb_check`, `llvm_check`,
  `lcbImage_sound`): the evaluator changes, not the statement;
- the receipt formats and the published files;
- Lean's kernel on the project's own proofs: the build and the `leanchecker` replay stay on every landing;
- [R-0697](../ROADMAP.md#r-0697), which is about reused proofs, not images: a reused proof is still checked
  by the kernel on every use, and nothing here admits a proof without it.

What it costs: a landing can now carry a compiler that compiled code and the kernel judge differently, found by
the next nightly audit instead of the merge queue.

Open, for the owner:

- whether slice 0's closure needs the audit on programs beyond the fixtures, given that it does not decide every
  accepted program (ISS-0201);
- whether a failed nightly audit should stop landings until it is repaired. Today it blocks releases only;
- whether the eight-checker run on the final roots
  ([final-roots.yml](../.github/workflows/final-roots.yml), three hours on two runners for each push to main
  and each pull request that touches its inputs) moves to the audit's cadence. It is unchanged.

<a id="decided-2026-12-17-current-messages"></a>
## Decided 2026-12-17 — Slice 0 closes with its current error messages

Status: decided; amends what [R-0743](../ROADMAP.md#r-0743) (a) and [R-0758](../ROADMAP.md#r-0758) wait for
Source: owner, 2026-12-17, verbatim: "yes, close slice 0 with today's error messages"

Question (coordinator, 2026-12-17): "can slice 0 close with today's error messages? Bad programs are
refused either way. What's open is mostly wording, the exact location shown, and which rule is named. I
recommend yes, and fixing the imprecise ones just before slice 2. Waiting would add more compiler changes
and reviews before we can close."

What changes: the messages slice 0 prints today for a refused program, their wording, place and cited
rule, do not hold up its closure.

What does not change: the answer chooses no option of any open question, and accepts no difference in
which programs are accepted or in the result of an accepted one.

How the coordinator applies it (not rulings):

1. The questions of the [specification review](grammar/slice0-spec-review.md#questions-for-the-owner)
   about refused programs, and the differences F1 to F6 between the two semantics
   ([list](../ConcreteChecks/IndependentSpec/Compare.lean)), stay open and do not block slice 0.
2. The question `site-number` is about the trap line of an accepted program, which the question to the
   owner did not describe. Slice 0 keeps today's number, and the question stays open.
3. Slice 0's texts say that F1 to F6 are known differences, and do not claim that the two semantics agree
   on every refusal. Whether R-0758's comparison over [R-0756](../ROADMAP.md#r-0756)'s enumeration, which
   would have to allow for F1 to F6, must run before slice 0 closes is a separate question.

<a id="decided-2026-12-16-llvm-images-slice1"></a>
## Decided 2026-12-16 — Checking LLVM images moves to slice 1

Status: decided; amends points 1, 2 and 4 of the
[final-image checker decision](#decided-2026-12-09-final-image-checker)
Source: owner

Question (coordinator, 2026-12-16): "LLVM images: can checking them move to slice 1? Slice 0 would
then close with LLVM images marked as conditional, meaning not independently checked. I recommend
yes, because it removes a large piece of work."

Owner, 2026-12-16, verbatim: "okay tyyes to 2 and 3". The answer covers this question (2) and the
[size bound](#decided-2026-12-16-exhaustive-bound) (3).

What changes:

1. [R-0754](../ROADMAP.md#r-0754)'s checking of LLVM images moves to slice 1: part B of its
   milestone 3 (an LLVM image checked directly or proved equivalent to the checked LCB image) and
   the LLVM clauses of its done-when. Slice 0's closure no longer waits for it.
2. Slice 0's claims about LLVM images stay conditional on their named premises. Every text that
   states such a claim says so, and says that the image is not independently checked.

What does not change:

1. LCB images, on both routes, stay in slice 0 with every clause of R-0754's done-when.
2. The conditions on an equivalence proof
   ([2026-12-09](#decided-2026-12-09-final-image-checker)) apply in slice 1 as written.
3. The question did not mention the final-binary stack bound for LLVM images
   ([stack budget](#amendment-2026-12-06-stack-budget), R-0754's done-when (2)), or LLVM's part in
   [R-0756](../ROADMAP.md#r-0756) and [R-0757](../ROADMAP.md#r-0757). Those slice-0 requirements
   stand.

Findings on point 3, for the coordinator (not rulings):

- *Stack bound.* The number needs no moved work: `Arm64Check.stackDemand` computes it from an LLVM
  image's own bytes, and the kernel evaluates it on both committed LLVM images. It is defined only
  for an image `Arm64Check.check` accepts, so enforcing it runs that check on LLVM images too. That
  use gives a bound, not a claim that the image is correct.
- *Stack status in the receipt.* This clause cannot be met for an LLVM image without the moved work.
  `provedStack` and `conditionalStack` are the two forms of `Certificate.ImageClaim`, and both
  include the image's correctness (`ImageCorrect`). Slice 0 needs another way to state an LLVM
  image's stack status, or a ruling that moves this clause too.
- *R-0757.* Of its six LLVM mutants (V1 to V6), the three assigned to the image checker, V1, V2 and
  V6, can no longer count on it in slice 0. Registered rows stop V1 and V2 (round 8's measurement). Nothing stops V6 today, so slice 0 needs a test that
  does: a registered row that traps at slot 2 or later, or an R-0756 mismatch. By the enumerator's
  definition the latter needs a bound of at least 4 leaves (a trap at the third addition). These
  would be listed as stopped by tests, not by proofs.
  Done later the same day: the registered row `source_twelve_site_last_trap` stops V6
  ([round 12](slice0/WRONG_COMPILER.md#the-mutants-nothing-stopped-round-12)).
- *R-0756.* It compares native runs with the specification and needs none of the moved work.
- *Witnesses.* The [before-slice-1 agreement](#decided-2026-12-06-before-slice1) (item 3) asks for
  checked-exit and unchecked-trap witnesses on both backends before slice 0 closes. The question did
  not mention it, so it stands. R-0754's own LLVM witnesses moved, so the LLVM half of that item
  needs either its own evidence or a ruling.

<a id="decided-2026-12-16-outside-review-last"></a>
## Decided 2026-12-16 — Outside experts review slice 0 when the project's own work on it is done

Status: decided; answers when the review in the [bar decision](#decided-2026-12-09-top-bar)
(item 10) happens
Source: owner

Context (coordinator, 2026-12-16): "Can the outside review happen after slice 0 closes?", with the
recommendation that it happen after slice 0 closes and before the public release.

Owner, 2026-12-16, verbatim: "can't we do it us alone and at the end of phase 0 have people review
it".

What changes: the project finishes and closes slice 0 itself; the outside review of the finished
result ([R-0763](../ROADMAP.md#r-0763)) follows, and slice 0's closure does not wait for it. The
review is still required before the public release.

What does not change: what the reviewers read, the recording of their findings and dispositions, and
every other closure requirement. Who the reviewers are is still open.

<a id="decided-2026-12-16-exhaustive-bound"></a>
## Decided 2026-12-16 — The exhaustive test's bound is the largest that runs in one night

Status: decided; answers the size-bound question the
[bar decision](#decided-2026-12-09-top-bar) left open (item 1)
Source: owner ([same answer](#decided-2026-12-16-llvm-images-slice1), verbatim: "okay tyyes to 2
and 3")

Question (coordinator, 2026-12-16): "Exhaustive test size: is 'the largest size whose full run fits
in one night' okay? I recommend yes."

What changes: [R-0756](../ROADMAP.md#r-0756)'s bound is the largest size whose full run, with both
backends on both routes, fits in one night. The number is fixed by measurement and then recorded
with its program count. It is not measured yet, so no number is recorded here.

What does not change: the rest of R-0756's done-when, including the enumerator's kernel-checked
completeness theorem and the full run on the exact closure candidate.

Not settled by the answer: how many hours "one night" is, and on which hosts. The measurement
records both. The figures in `.github/workflows/slice0-exhaustive.yml` are extrapolations, not that
measurement.

Note, 2026-12-17 (a status note; the decision above stands as written): two full runs at 19 tokens are
measured, each with two of its eight shards at a time, and every case passed. The logs of the two runs
give the same counts:

- 820,444 cases were given to the two builders: 410,222 programs, each on the checked and the unchecked
  route.
- 803,379 of them have a refusal as the expected result (407,067 checked, 396,312 unchecked). A case
  passes if the build exits with status 1, writes nothing to stdout, leaves no output directory, and
  prints one line that ends with the rule, its revision and the place the specification gives (path,
  line, column and byte range).
- 17,065 were accepted, built by both backends, run and compared (3,155 checked, 13,910 unchecked). A
  case passes if both images give the expected exit status, an empty stdout and the expected stderr:
  empty for an exit (6,310 cases), the exact trap line for a trap (10,755 cases).

| Target | Run and commit | Host | Longest shard | Builders' start to last shard's end |
|---|---|---|---|---|
| aarch64-linux | 49806893732, `d9bbc55dbcbb784323af051886eb25521b3e0488` | GitHub `ubuntu-24.04-arm`, 4 jobs a shard | 2 h 24 min | 9 h 38 min |
| x86_64-linux | 49931517281, `8b081a3fc8f3f8fefa3db49df0a26853b77d7561` | `concrete-ci-2`, 6 jobs a shard | 1 h 06 min | 4 h 38 min |

How many hours one night is, and on which hosts, is still not settled, so this note does not say that 19
is the bound the rule gives. 19 was chosen from estimates for 8 hours; the aarch64-linux run took longer.
No run at 20 tokens (1,200,944 programs) is measured. The last column leaves out x86_64-linux's planted-bug
job, which ran after the shards, failed, and passed when it was run again; that workflow ended 5 h 22 min
after it started. The aarch64-linux run has no such job. Both runs used harness v5. The current harness,
v6, also compares the stage of a refusal and refuses v5 logs.

<a id="decided-2026-12-16-heavy-runs"></a>
## Decided 2026-12-16 — Up to four heavy runs at once on the development server

Status: decided; amends [R-0543](../ROADMAP.md#r-0543)'s limit of two heavy runs per machine, for the
development server only
Source: owner

Owner, 2026-12-16, verbatim: "yes you can run 4". The coordinator's log records it as raising the limit
on heavy runs (full suites, mutation campaigns and other CPU-heavy checks) on the development server
from two to four.

What changes: up to four heavy runs may run at the same time on the development server.

What does not change: the answer covers no other machine, so the limit of two stays on each of them.

<a id="decided-2026-12-14-toolchain-after-slice0"></a>
## Decided 2026-12-14 — The from-source toolchain (R-0761) moves to after slice 0

Status: decided; amends item 8 of the [bar decision](#decided-2026-12-09-top-bar)
Source: owner

Owner, 2026-12-14, verbatim: "yes start milestone 3, go with your recommendations". The
recommendations were the coordinator's; the same answer adopted the next two entries,
[the nixpkgs findings](#decided-2026-12-14-nixpkgs-nondeterminism) and, until the owner amended it
the same day, moving [the extra checkers](#decided-2026-12-14-more-lean-checkers) too.

1. [R-0761](../ROADMAP.md#r-0761), the toolchain built from source and byte-identical on two hosts
   of the same system, moves to after slice 0. Slice 0's closure no longer waits for it.
2. The ARM hosts for its reproducibility comparison are rented servers, not GitHub runners. They
   are not available yet (coordinator, 2026-12-15).

Until R-0761 is met, the prebuilt toolchains and the Nix bootstrap seed stay in slice 0's trusted
base. Its work so far is on `wip/slice0-toolchain-from-source`, not on main.

<a id="decided-2026-12-14-parser-fuzzing-after-slice0"></a>
## Decided 2026-12-14 — The rest of parser fuzzing moves to after slice 0; the source-byte roots stay

Status: decided; amends item 6 of the [bar decision](#decided-2026-12-09-top-bar)
Source: owner ([same answer](#decided-2026-12-14-toolchain-after-slice0), verbatim: "yes start
milestone 3, go with your recommendations")

1. The fuzzing part of [R-0760](../ROADMAP.md#r-0760) moves to after slice 0.
2. The source-byte roots stay in slice 0 and are done: `Concrete.Driver.bytes_refines`,
   `Concrete.Driver.bytes_realizes_llvm` (since 2026-12-16 `bytes_refines_llvm`), the front end's verdict on every input
   (`BuildBytes.front_total`) and the fallback check (`ConcreteChecks.FrontendFallback`) are on
   main at `c20038ae3`, with the premises and the one exception their
   [changelog entry](../changelog.d/2026-12-11-r0760-source-byte-roots.md) states.

The seeded, bounded campaign already on main (`scripts/checks/compiler/frontend_fuzz.lean`) keeps
running. It is not guided by the executable's instruction coverage; what R-0760's done-when asks
beyond it is what moves.

<a id="decided-2026-12-14-x86-hardware-after-slice0"></a>
## Decided 2026-12-14 — The x86 hardware check moves to after slice 0

Status: decided; amends item 7 of the [bar decision](#decided-2026-12-09-top-bar) and answers the
question the [2026-12-10 target decision](#decided-2026-12-10-libc-target) left open
Source: owner ([same answer](#decided-2026-12-14-toolchain-after-slice0), verbatim: "yes start
milestone 3, go with your recommendations")

1. The x86 host's run of [R-0746](../ROADMAP.md#r-0746)'s hardware conformance moves to after
   slice 0.
2. Slice 0 keeps the aarch64-linux hardware increment.

The ruling names only the x86 check. Item 7 also named the Mac mini, whose run the
[conformance record](slice0/isa-conformance.md#open) places with the aarch64-macos target
([R-0505](../ROADMAP.md#r-0505)); that placement is the record's, not part of this answer, so
until the owner rules on it the Mac mini run stays part of slice 0's hardware increment.

<a id="decided-2026-12-14-more-lean-checkers"></a>
## Decided 2026-12-14 — More independent Lean checkers, in slice 0

Status: decided; extends item 9 of the [bar decision](#decided-2026-12-09-top-bar)
Source: owner (points 1 to 3), coordinator (point 4)

Context: the recommendations the owner had adopted earlier the same day moved the checkers beyond
those already landed to after slice 0. The owner then amended that.

Owner, 2026-12-14, verbatim: "yeah i want to have more lean checkers", and "having a few kernels
and the new lean implementation is important, somebody redid". On FrankenLean, verbatim: "i can
use it with claude and openai, but openai and claude cannot own it".

1. [R-0762](../ROADMAP.md#r-0762) stays in slice 0 and grows: kefir, Tenet, nano-lean and
   FrankenLean join the five checkers already on main. None of the four is on main yet.
2. FrankenLean is run as a black box: Nix pins the exact commit, its standard cargo build builds
   it, and agents never read or copy its source, only its verdict, time and peak RSS.
3. The Lean Kernel Arena tests (98 to reject, 150 to accept) are the qualification gate for every
   checker.
4. Coordinator ruling, 2026-12-14: qualification disqualifies a checker only for a wrong verdict.
   A decline or a timeout is recorded as incomplete: it neither disqualifies the checker nor counts
   as a pass. Under this gate the nanoda revision pinned at the time accepted six unsound tests;
   upstream has fixed them (`a815a6a`), and the pin is to move.

Not settled by these records: whether closure needs each of the four added checkers to accept the
final roots, or only records the verdict of one that declines them.

<a id="decided-2026-12-14-nixpkgs-nondeterminism"></a>
## Decided 2026-12-14 — Six non-reproducible nixpkgs derivations are recorded, not patched

Status: decided
Source: owner ([same answer](#decided-2026-12-14-toolchain-after-slice0), verbatim: "yes start
milestone 3, go with your recommendations")

R-0761's rebuild on one x86_64-linux host found six nixpkgs derivations whose outputs differ from
the cached ones: bash and python (build dates), two coreutils (`version.texi`), LLVM
(`LLVMConfig.cmake`'s core count) and the bootstrap GCC (`libstdc++.a`'s member order). They are
recorded as findings and Concrete does not patch them.
[ISS-0188](../ISSUES.tsv) lists all six. A finding is never reported as a reproduced output.

<a id="decided-2026-12-14-review-rounds"></a>
## Decided 2026-12-14 — At most three rounds per item, then the coordinator rules

Status: decided; a process rule, revisable by the owner
Source: coordinator (not an owner decision), after landing train #353 took 18 review rounds

1. An item gets at most three writer and review rounds. Then the coordinator rules: accept with
   tracked follow-ups, split the item, or escalate it.
2. Every brief states the blocking threat model: what blocks is a wrong proof or specification, or
   a realistic false claim reaching a rendered page. Evasions that need a hostile writer are
   tracked, not blocking.
3. New design found in review is split off at once.

This lowers the compiler and spec cap of [R-0618](../ROADMAP.md#r-0618) from five rounds to three;
its lower cap for docs and roadmap (two) is within the limit and stays. The owner's
[2026-11-20 risk rule](#decided-2026-11-20-tooling-review-risk) and
[2026-11-22 proportion rule](#decided-2026-11-22-direction) still decide which findings block.

<a id="decided-2026-12-11-image-stack-demand"></a>
## Decided 2026-12-11 — An image's stack demand is the window its checker proves

Source: coordinator ruling (a default the owner may revise, not an owner decision) on blocking
findings 1 and 2 of Codex's and agy's reviews of R-0754 milestone 2 round 3, in the round-4 brief;
applied by the round-4 writer.

Context: round 3 stated `ImageStackAdequate` with a stack demand the witness chose, so a zero demand
satisfied it for every aarch64-linux image, and the image-validated receipt transport concluded
readiness at the profile's whole budget (8 MiB), which no launch under the Linux model provides,
so its native guarantees applied to no launch.

1. The stack demand of an image is the window its certificate proves, determined by the target's
   checker from the exact image bytes, never a number a claim's witness chooses and never the
   profile's budget. For aarch64-linux it is `Arm64Check.stackDemand`, an executable function of
   the bytes: the window of the certificate the checker computes from them
   (`Arm64Check.certificateOf`: one walk of the reference run to the first ending it reaches), when
   `Arm64Check.check` accepts that certificate, and none otherwise (`Arm64Check.demand_spec`).
   Round 4 specified it as the least accepted window, chosen classically; round 5 replaced that by
   the computed window, which the kernel evaluates on each image (coordinator, round-5 brief item
   1). That the computed window is the least `check` accepts is not proved. The target reference
   carries it (`ImageTheorem.TargetReference.stackDemand`).
2. Readiness requires the launch to provide that demand below the final stack pointer
   (`ImageTheorem.LaunchReady`, `ImageTheorem.RunReady`); the part the binary cannot determine is
   the residual environment premise `P_stack_provision`. This applies everywhere readiness is used:
   the standalone image claim (`Certificate.ImageClaim.proposition`), the image premises
   (`ImageTheorem.ImagePremises`) and the image-transport statement
   (`Premises.SourceImageObservations`) a validated receipt concludes.
3. The profile's budget (`[policy] max-stack-bytes`, or the 8 MiB default) is a separate check:
   demand ≤ budget, in `ImageStackAdequate` and in the image claim.
4. `ImageStackAdequate` (catalog premise `P_image_stack`) is stated at that demand, so a starved
   admitted launch makes it false for an image that needs stack, and a policy that provisions no
   stack cannot satisfy it: `ConcreteChecks.NativeImage.ImageClaims` proves both
   (`starved_stackInadequate`, `zeroProvisioning_stackInadequate`) beside the positive
   `provisioned_stackAdequate`.

<a id="decided-2026-12-11-image-process-spec-and-stack-provision"></a>
## Decided 2026-12-11 — The aarch64-linux process specification, and Linux's stack provisioning

Source: coordinator rulings (a default the owner may revise, not an owner decision), recorded in
the coordination plan's "2026-12-11 design rulings" on the round-1 reviews of R-0754 milestone 2
(Claude and Codex for A, agy preferring the decoded machine; a synthesis of both reviewers' answers
for B), under the owner's rule that Claude and one agreeing reviewer record a ruling.

A. **Step 5 binds the checker to a separate process specification.** The registered
   `nativeReference .aarch64Linux` gets a small process specification of its own: an exact-byte
   loading relation, the initial state, and the observable Linux behaviour, written independently
   of the checker's ELF reader and decoder, reusing only the vendored ISA step relation. A
   kernel-proved link shows that every process execution in scope is covered by the decoded
   execution (observable prefixes, faults, maximal runs, progress). The process specification is
   not defined as the decoded machine, so the image-decoding premises are discharged by that link,
   not by reflexivity. The specification's fidelity to the real operating system is a named
   residual premise of its own, distinct from `P_isa` (the machine model) and accounted for beside
   `P_loader`. The source observation the claim compares with comes from the registered evaluator,
   not fixture values, and `RunReady` is inhabited for each witness.
B. **`StackRoom` is derived from a faithful model of Linux's stack provisioning.** `LinuxEntry`
   models the initial stack as Linux builds it (`bprm_stack_limits`, `setup_arg_pages`'
   `stack_expand` clamped by `RLIMIT_STACK`, `create_elf_tables`' final stack pointer and its
   growth of the mapping): the stack mapping's bottom is fixed by the launch, not a free input.
   The stack room the checked run needs is derived where the launch provides it. What the image
   cannot determine, whether the stack rlimit and the argument sizes leave the certificate's window
   below the entry stack pointer, is the residual environment premise `P_stack_provision` in the
   premise catalog, never folded into the proved-stack claim. A negative control exhibits an
   admissible launch whose stack mapping starts at the stack pointer and whose first store below
   it faults.

<a id="decided-2026-12-11-slice1-manifest-and-suite"></a>
## Decided 2026-12-11 — Slice 1's `[policy]` keys, schema growth under 0.1 and the conformance suite format

Status: coordinator rulings (Claude, with one agreeing reviewer, under the
[delegation rule](#decided-2026-12-03-without-agy)); the owner may revisit them.
Source: the coordinator's "2026-12-11 DESIGN RULINGS" on the slice 1 spec plan's questions Q1–Q4
([plan](proposals/slice1-spec-plan.md#7-owner-or-agreement-questions-answered-2026-12-11)), from
the `decision-1211-qs` reviews by Codex and agy.

1. **Q1, `[policy]` keys.** Keys are kebab-case with exactly one spelling each and no aliases, as
   the [pin design](#converged-2026-12-06-pin-design) already requires; the snake_case names in the
   [explicit-clauses decision](#decided-2026-11-22-explicit-policy-clauses) were examples, and it
   left spellings to schema review. Clause keys are booleans and limits are bounded integers. The
   schema admits only keys the slice 1 predictable policy enforces: `no-alloc`, `no-blocking`,
   `no-foreign-calls`, `terminates` and `stack-bound` (each `true` requires the
   `ProjectPolicy.Clause` of the same name; `false` requires nothing), and the amendment's
   `max-stack-bytes` (1 through 9223372036854775807). There is no `predictable` mode word. agy's
   proposed `accepted-assumptions` key is not admitted: slice 1's policy accepts no named
   assumption (every requirement's allowance is empty), which is its explicit answer to the
   predictable-policy decision's Q13 requirement. An acceptance key waits for the first slice whose
   facts can rest on an acceptable premise.
   Lean (`ConcreteSpec/Spec/Manifest.lean`): `Manifest.PolicyKey`, the staged
   `SchemaItemKnown@4` (the amendment's revision of `SchemaItemKnown`: it takes the stage's
   admitted keys, and at the stage admitting none it knows exactly revision 3's items),
   `PolicyClauseValueAccepted@1`, `MaxStackBytesAccepted@1`, one traversal `schemaV0_1At` with
   the stages `schemaV0_1` (the compiler's) and `schemaV0_1Slice1` (every key), and `decodeWith`.
   When slice 0's closure landed on main (2026-12-11) the compiler's stage became the one that
   admits `max-stack-bytes` alone, which is the amendment's `SchemaItemKnown@4` judgment there; the
   merge kept one revision 4 for both.
2. **Q2, `[assumptions]`.** The table stays reserved, refused as an unknown item, through slice 1
   (unanimous).
3. **Q3, schema growth.** Before the freeze the language-rules 0.1 schema grows with each slice.
   Every change bumps the revisions of the rules it changes and `Core.specVersion`. 0.1 is
   unfrozen until A2c and immutable after it; later changes need a new language-rules version.
   Codex preferred a new version per schema change; Claude and agy chose growth.
   Slice 1's growth is spec version 0.2.
4. **Q4, the conformance suite.** Typed Lean data is authoritative
   (`ConcreteSpec/Conformance.lean`, `ConcreteSpec/Conformance/Slice1.lean`). Its published form is
   deterministic, versioned JSONL derived from that data: a header record with the suite schema,
   `spec_version` and the language-rules version, then one record per case with its id, rules,
   exact fixture bytes (the source and an optional `Concrete.toml`) and a tagged expectation with
   its primary span and labelled related spans. The checked-in file is gated against the Lean data
   for staleness, and the Lean semantics runner reads it.

<a id="decided-2026-12-11-trust-report-parts"></a>
## Decided 2026-12-11 — The slice-0 trust report is a one-page summary and a full appendix

Source: coordinator ruling on Codex's finding 5 of the R-0763 round-2 review (the report was 177
lines of 150 columns); applied by the round-3 writer.

Context: [R-0763](../ROADMAP.md#r-0763) requires both a report that fits on one page and one that
states every premise with its meaning. Rendering every claim and catalog statement in full takes
about 1,000 lines; a page of hand-written summaries would drift from the Lean.

1. Completeness and one page are both required, so the report has two generated parts.
2. The summary, `docs/slice0/TRUST_REPORT.txt`, has at most about 60 lines of at most 100 columns
   (the gate's budget is 60 and 100). It states the end theorem, the trusted base in one list, the
   premise counts by trust class with the few load-bearing premises named, what is tested only and
   the known open issues by id. It names the appendix.
3. The appendix, `docs/slice0/TRUST_REPORT_APPENDIX.txt`, states every claim and every premise in
   full. It has no line budget.
4. Both are generated from Lean and checked for staleness together, by one gate.
5. Applied as: each claim is rendered from the elaborated type of its declaration, pretty-printed
   with full names; staleness follows every declaration a statement reaches, by the module that
   declares it (every module outside Lean's own toolchain, private declarations included),
   function bodies included, except the bodies of the compiler under proof. A change to such a
   declaration requires regenerating both files in the same change. (Round 4: the walk followed
   names under the project's namespaces, which missed private declarations.)

<a id="decided-2026-12-10-stderr-ready-premise"></a>
## Decided 2026-12-10 — The trap claim is conditional on a launch premise

Source: coordinator default (a default the owner may revise, not an owner decision), ruling on
blocking finding 3 of agy's and Codex's reviews of R-0754 round 5; applied by the round-6 writer.

Context: with no libc, nothing in the process changes the `SIGPIPE` disposition it inherits; under
the default disposition a trap's `write` to fd 2 can kill the process (signal 13) before
`_exit(134)` when the reader has closed; with `SIGPIPE`
ignored it returns `-EPIPE` and the line is lost; and a blocking write to a full pipe nobody reads
never returns. Round 5's design claimed exit 134 after a trap with no premise, and its
`svcStep_total` (every `svc #0` has a successor, by choosing `EINTR`) read as a progress
guarantee, which it is not.

1. The trap claim is the diagnostic line on stderr, then exit 134. It rests on an environment
   premise, not on a theorem.
   The trap claim is conditional on the launch premise `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
2. The relation models the alternative outcomes of a `write` (`Arm64Svc.SvcStep.sigpipe` and every
   `-errno` return of `Syscall.WriteOutcome.Allowed`); `ConcreteChecks/NativeImage/RunControls.lean`
   exercises four of them on the LLVM `trap` image without the premise: `SIGPIPE` after an empty
   and after a ten-byte prefix, and `-EPIPE` and `-EAGAIN` returns.
3. Slice 0 adds no `sigaction` call to the entry object.
4. No theorem is presented as a progress guarantee: `svcStep_total` is removed, and the relation's
   header says that it makes no progress claim.

Revisions, all 2026-12-10, during R-0754. Each round's prose statement of the premise drifted from
the Lean definition; the statements are withdrawn, and this list records only what changed.

- Round 7 (coordinator brief, item 1): the premise was narrowed so that it admits short writes;
  delivery of a whole buffer moved to the runtime's write loop, proved for both backends.
  The write loop's theorem is `Arm64WriteAll.writeAllCall_sound`, stated with its premises in its documentation.
- Round 8 (coordinator default, applied by the round-8 writer): a descriptor property stated as
  sufficient for the premise was false for `O_NONBLOCK` (a full pipe returns `EAGAIN`) and was
  replaced; `RunControls` gained the `-EAGAIN` control and the short-write controls from the parsed
  images (`RunControls.trap_llvm_short_write_ready`, `RunControls.trap_lcb_short_write_ready`).
- Round 9 (coordinator ruling): no list of Linux descriptor properties is stated as sufficient
  any more (round 8's list admitted a socket with `SO_SNDTIMEO`); the premise is behavioural, and
  descriptor cases are examples, not guarantees. The premise restricted to full writes admits no
  short write (`RunControls.fullReady_no_short`).
- Round 10 (coordinator brief, items 1 and 2): the failed-write step predicate gained the errno
  bound, so a successful write of no bytes is not a failed write, and a running predecessor; the
  parsed UDF control (`RunControls.udf_patched_executes`) became an execution under
  the premise ending in `SIGILL`.
  The write steps `Arm64Run.ShortWrite` and `Arm64Run.FailedWrite` are stated in their documentation.
- Round 11 (coordinator brief, item 1): the premise has one statement, its Lean documentation, and
  every other text cites it. The errno validity rule is one predicate, `Syscall.ErrnoValid`, used by
  `Syscall.WriteOutcome.Allowed`, `Arm64Run.svcNext` and the failed-write step predicate. The
  zero-count control (`RunControls.delivered_zero_not_failed`) runs the parsed image's zero-count
  write through the executor (`Arm64Run.next_step`).
- Round 12 (coordinator brief): the descriptor examples moved from the catalog statement into the
  premise's documentation, and `scripts/checks/doc_links.sh` refuses a line of Markdown or of a
  Lean module header that names a watched declaration (`WATCHED`) outside an allow-listed pointer
  sentence (`POINTERS`), both in `scripts/checks/lib/doc_links.py`.
- Round 13 (coordinator brief, items 1 to 3): the premise's documentation says that the relation
  has no waiting transition, so a `write` that blocks forever is outside the model's executions and
  the launch assumption excludes it at a qualifying write. The trusted-base row states the `RunReady` conjunct and the
  aarch64-linux premise as separate predicates, their connection planned under R-0754 and not
  implemented. A line naming a watched declaration must be exactly a pointer sentence once its
  list, blockquote and comment markers are stripped, and the write-loop pointer no longer lists the
  theorem's premises.
- Round 14 (coordinator brief, items 1 and 2): the module headers of `Syscall` and `Arm64Run` and
  the no-libc proposal no longer describe the launch assumption beyond the pointer sentence. The
  launch assumption's progress part covers qualifying writes only, as the premise's documentation
  states. The fidelity statements of `Syscall` and `Arm64Svc` except both a signal sent from outside
  the process and a call that blocks forever, which the relation has no transition for. The trusted-base row names the controls stated
  under the premise, and the `RunControls.returns` documentation names its separate `readBytes`
  check.
- Round 15 (coordinator brief, items 1 and 2): the fidelity statements of `Syscall` and `Arm64Svc`
  also except a signal a `write` generates other than `SIGPIPE`, such as `SIGXFSZ` at the file's
  `RLIMIT_FSIZE` limit, which `SvcStep` has no outcome for, a seccomp filter or `ptrace` tracer, and
  (in `Arm64Svc`) a data-access fault. They list the exceptions themselves rather than pointing to
  the premise's documentation, which states the launch assumption, not the model's fidelity, and
  covers only the writes to fd 2 it calls qualifying; the changelog and the decoder plan point to the two module headers.
  The `RunControls.returns` documentation says that `goal` is evaluated on a constructed state (the
  `bl`'s landing state with the written bytes and the tail's status) and that `returns_sound`
  transfers it only through status and trace. A reread of every docstring in
  `Concrete/NativeImage/` corrected the overstatements it found in the ELF reader, the census, the
  `svc #0` relation, the executor and the symbolic-step lemmas; the census's `rax` analysis now
  counts `getsec` as an implicit `rax` writer.
- Round 16 (coordinator brief): the `WritePolicy.progress` documentation says that it selects the
  policies whose successors computed by `next` satisfy the premise; the `RunControls.returns`
  documentation states its uniqueness for the prefix through the `bl`; the `fetch_image`
  documentation says that it reads loaded executable bytes; the `SvcStep` fidelity statement runs
  in one direction; the census comments state what `formsFunctional` and `xmmReg` check.
- Round 17 (coordinator brief): an independent documentation audit listed 62 places where prose
  under `Concrete/NativeImage/`, `ConcreteChecks/NativeImage/`, the census script, the decoder plan,
  the no-libc proposal, this record, the trusted-base row and the image-checker changelog claimed
  more than, or something other than, the Lean states; each was reworded to the Lean statement or
  replaced by a pointer. Context item 2 above now names the four outcomes the controls exercise, and
  the trusted-base row says that the launch premise is indexed by page size and restricts the
  executions the controls quantify over, rather than being their premise. No definition or theorem
  changed.
- Round 18 (coordinator brief): the write-loop header states the premises of `inst_at` and
  `exit_at` (the code check, a running status, `Frame` and the program counter; no alignment); the
  `WritePolicy.progress` documentation says that readability is of the bytes each policy selects,
  so `.full` and `.upTo` can differ on a partly readable buffer; the `RunControls.returns`
  documentation describes the step sequence `detRun` computes and the uniqueness of each step when
  taken, not a prefix every execution shares; the ELF reader's accepted-image list includes the
  profile check, the magic, `e_ident[EI_VERSION]`, `e_version`, `e_ehsize` and `e_phentsize`; the
  ELF controls header separates the two synthetic reproducers from fixture-derived inputs; the
  width controls' comments give their fixed register values; the decoder plan's `safe` clause
  separates progress from fault exclusion and its `terminates` clause separates finite executions
  from maximal ones; the no-libc proposal separates attempting the trap diagnostic from delivering
  it. A second pass over the 62 audit entries corrected the remaining spots: the `codeByte_cell`
  documentation says that the machine reads the loaded byte; `decodedAt`, `llvmBody` and `lcbBody`
  are described as a decode and expected tables; the ELF controls header states how far patches
  reach and where the images are rebuilt; the run controls' `vdso0` and `runsQuiet` comments; the
  census script's per-target policies and what its `crossCheck` compares; the census's `adrp`
  page map; the decoder plan's step 3; and the entry module's claim about its lemmas. No
  definition or theorem changed.
- Round 19 (coordinator brief): the decoder plan's `safe` clause states progress through the
  three `Step` rules (a successor rules out a failed fetch, a refused non-UDF word and an
  instruction outside `inDomain` other than `svc #0`, and not a UDF word, `svc #0` or a fault) and
  lists the refused call, the vendored evaluator's faults and a UDF word as separate exclusions;
  the `decodedAt` documentation says that `svc #0` steps by its own rule; the run controls credit
  the deterministic stretch to the composed executor `Arm64Run.next`; the overlap controls move
  `e_entry` with the text, and `ElfControls.overlap_isolated` checks that the reader's rules after
  the overlap rule accept both inputs and that the text move alone would also break the entry rule;
  the truncation control is labelled a precedence check; the no-libc proposal and the failed-write
  controls state that a failed write keeps the prefix already delivered and that the controls'
  empty-stderr runs are particular runs, and the invalid-word arm reaches `SIGILL` only when its
  diagnostic does not end the process first; the failed-write step's and `systemClass`'s
  documentation and the census's length, word-class wording and `mov` control (now
  `== some .clobbers`) state what they check. New definitions: `ElfControls.laterRulesAccept`, `overlapping`, `armOverlapping`;
  new theorem: `ElfControls.overlap_isolated`.
- Round 20 (coordinator brief, on Codex's round-19 blocking finding): `laterRulesAccept` repeated
  part of `parseWith`, so `overlap_isolated` could stay green while the reader refused the overlap
  inputs for a second reason. The reader's body is now `Elf64.parseUnder overlapRule`, and
  `parseWith` is `parseUnder true`; no rule or rule order changed. `overlap_isolated` states, for
  each overlap input, that `parseWith` refuses it with `.overlap 0 1` and that `parseUnder false`
  accepts it, and for each text-only move that `parseWith` refuses it with `.overlap 0 1` and
  `parseUnder false` with `.entryNotExecutable` at the unmoved entry. `laterRulesAccept` is
  deleted; new definitions: `Elf64.parseUnder`, `ElfControls.checkWithoutOverlap`.

<a id="decided-2026-12-10-vendored-import-fidelity"></a>
## Decided 2026-12-10 — Vendored definitions under import fidelity

Source: coordinator default under the [risk rule](#decided-2026-11-20-tooling-review-risk)
(a tooling default, not an owner decision), ruling on finding 1 of R-0754 round 5; applied by the
round-6 writer.

The import-fidelity gate (ISS-0085, `scripts/checks/compiler/import_fidelity.sh`) requires every
equation lemma of a project definition to be exported by its equation owner alone. The vendored
DeepMind Arm64 modules cannot carry owner lines, because they are copied unmodified.

1. The gate treats the modules under `vendor/deepmind-arm64` as their own defining modules. The
   equation lemmas Lean realizes for their definitions in Concrete modules are allowed, and the
   gate counts them.
2. The exemption is keyed to that exact path and file list. The vendored modules are exactly the
   `.lean` rows of `vendor/deepmind-arm64/PROVENANCE`, built by the lakefile's `Arm64` library
   from `srcDir = "vendor/deepmind-arm64"`. The gate fails if that `srcDir` changes, if the list
   is not six files, or if a listed module is not part of the build.
3. Controls in the gate: `vendored-definer` (a listed definer's realizations pass and are
   counted), `non-vendored-definer` (with another module listed, the same realizations are still
   refused) and `stale-vendored` (a listed module outside the build is refused).
4. The gate's census mode is unchanged. Two modules that realize one vendored lemma with
   different bodies still fail it, so such lemmas belong in one module that the others import.

After this, Concrete proofs may use `simp`, `rw` and `unfold` on vendored names.

<a id="decided-2026-12-10-libc-target"></a>
## Decided 2026-12-10 — Slice 0's checked Linux images link no libc; aarch64-linux is the first checked target

Source: owner

Context: the [final-image checker decision](#decided-2026-12-09-final-image-checker) left two
questions open: whether slice 0's Linux images drop libc for a direct-syscall start, and which
target the checker covers first (with, raised in review, whether slice 0 waits for the later
targets). Codex and agy answered both independently and agreed on every point. Their answers are
kept outside the repository, in the coordinator's decision workspace
`concrete-coord/decision-libc-target/`: `agy.out` (whole file) and `codex.out` (the final answer,
from line 3949 to the end).

Owner, 2026-12-10, verbatim: "okay go ahead with their decisions".

Decided by the owner, adopting that recommendation:

1. Slice 0's checked Linux images link no libc. They start at a Concrete-owned `_start` and make
   the `write` and `exit_group` system calls directly. Static musl stays pinned for development
   comparisons and for later hosted slices ([R-0621](../ROADMAP.md#r-0621) and R-0705).
2. aarch64-linux is the first checked target. The checker uses the six DeepMind Arm64 ISA files
   (`Syntax`, `Decode`, `Memory`, `State`, `Float`, `Eval` under `Arm64/Trusted/ISA/`),
   unmodified: google-deepmind/code-verification at `8c8d371f1962ac73435c8eb148678991f5c3470d`,
   as vendored by upstream NoCompiler (h5i-dev) at `3b788e97279253f0fe925c74255aa281d9b0831c`.
3. Slice 0 closes on that one target. x86_64-linux comes second, adapted from the private
   LambdaClass `nocompiler-x86` once its decoder's prefix bugs are fixed, and aarch64-macos third.
   Both land alongside slice 1 under [R-0505](../ROADMAP.md#r-0505), before LP0.

This amends two earlier records. The 2026-12-07 baseline of static linking against pinned Nix
musl (owner, verbatim: "i think i prefer static") stays for unchecked development builds and for
later hosted profiles; a checked slice-0 Linux image is still static and has no `PT_INTERP`, but
contains no musl code. It also answers the open questions of the
[final-image checker decision](#decided-2026-12-09-final-image-checker) on the first target and
the libc start-up, and replaces the order recorded there (x86_64-linux, then aarch64-linux, then
aarch64-macos).

The pre-commit gate both answers required before vendoring the six files (round 5 of R-0754) is
recorded with its evidence in
[the NoCompiler research notes](project/research/2026-12-09-nocompiler/README.md#deepmind-arm64-gate-2026-12-10).

Consequence for the [bar decision](#decided-2026-12-09-top-bar)'s item 7, proposed by the
coordinator and not decided: since slice 0 closes on aarch64-linux, the x86 host's hardware
conformance run needs an x86-64 Lean model and so would wait for the x86_64-linux target. The
owner had not ruled on it when this was recorded. Answered on 2026-12-14
([record](#decided-2026-12-14-x86-hardware-after-slice0)): the x86 host's run moves to after slice 0.

<a id="decided-2026-12-09-top-bar"></a>
## Decided 2026-12-09 — Slice 0 meets the CakeML/seL4 bar

Status: decided (the owner's directive, the ten items and their place in slice 0's closure); how
each item is met (the rows' wording, including their done-when) and every rule under
"Coordinator's proposals" are the coordinator's proposals, open to owner review and reviewed when
each row lands; the questions under "Open" are not decided
Source: owner

Owner, 2026-12-09, verbatim: "slice 0 must meet the CakeML/seL4 standard, or whatever is best in
formal verification". The owner approved adding the ten items below to slice 0's closure and
starting them. This follows the [final-image checker decision](#decided-2026-12-09-final-image-checker)
of the same day, which already made [R-0754](../ROADMAP.md#r-0754) a closure condition.

Decided by the owner: slice 0 does not close before each of the ten items is met. The coordinator
proposes that an item is met when its row's done-when holds.

Amended by the owner on 2026-12-14: [item 8](#decided-2026-12-14-toolchain-after-slice0),
[item 6's fuzzing](#decided-2026-12-14-parser-fuzzing-after-slice0) and
[item 7's x86 run](#decided-2026-12-14-x86-hardware-after-slice0) move to after slice 0, and
[item 9](#decided-2026-12-14-more-lean-checkers) gains checkers. On 2026-12-16 the owner fixed
[item 1's size bound](#decided-2026-12-16-exhaustive-bound). On 2026-12-30 the owner made
[item 4's kernel replay](#decided-2026-12-30-kernel-replay-release-audit) a release audit instead of a part of every build.

1. Exhaustive differential testing: every slice-0 program up to a size bound, built by both
   backends, with the native runs compared with the specification
   ([R-0756](../ROADMAP.md#r-0756); branch `wip/slice0-exhaustive`).
2. A wrong-compiler test: a catalogue of realistic miscompilations, each stopped by a theorem or a
   check; a miscompilation that nothing stops is a finding
   ([R-0757](../ROADMAP.md#r-0757); branch `wip/slice0-wrong-compiler`).
3. An independent second semantics written only from the decision records, proved or
   exhaustively tested equal to the specification
   ([R-0758](../ROADMAP.md#r-0758); branch `wip/slice0-independent-semantics`).
4. Kernel-checked builds: `concrete verify` replays each build in the Lean kernel, so that no
   compiler output depends on `P_lean_compiler`. `concrete verify` is planned and does not exist
   today: the CLI has `build` and `facts` (and the packaged executable `check-native-policy`).
   This sharpens the goal of step 7d.4 of [R-0743](../ROADMAP.md#r-0743)
   ([amended 7d.4](#step-7d-implementation-and-whole-path-gate)).
5. Refusal soundness and completeness: the compiler refuses exactly the programs the decided
   rules forbid, each with its rule ID ([R-0759](../ROADMAP.md#r-0759)).
6. Source-byte roots (labelled T4 in the owner's list) and parser fuzzing on random bytes and
   malformed UTF-8 ([R-0760](../ROADMAP.md#r-0760)).
7. ISA model conformance against real hardware: random instruction vectors on the aarch64
   server, the Mac mini and an x86 host, compared with the Lean model, together with
   [R-0754](../ROADMAP.md#r-0754) (an increment of [R-0746](../ROADMAP.md#r-0746)).
8. A reproducible from-source toolchain: Lean and LLVM built from source through Nix on two
   different hosts, byte-identical ([R-0761](../ROADMAP.md#r-0761)).
9. More independent checkers on the final roots: lean4lean (Mario Carneiro's Lean kernel written
   in Lean) and Lean's comparator tool (statement pinning in a sandbox), in addition to
   `leanchecker`, con-leche and nanoda, with every checker run on two CPU architectures
   ([R-0762](../ROADMAP.md#r-0762)).
10. A generated one-page trust report (the end theorem in plain words, every premise, everything
    trusted) and review by outside human experts before release
    ([R-0763](../ROADMAP.md#r-0763)).

The [before-slice-1 agreement](#decided-2026-12-06-before-slice1)'s closure item 4 gains these
conditions.

Coordinator's proposals (not the owner's words; open to owner review):

- Tests are never counted as proofs. Items 1, 2, 6's fuzzing, 7 and 8 produce test evidence and
  findings; they qualify named premises or find bugs, and the trust report lists them as tests.
- Item 3 (R-0758): the owner's words allow "proved or exhaustively tested". Where the equality is
  not a kernel-checked theorem, agreement on every program of R-0756's enumeration meets item 3
  for closure; the row and the trust report then state that the equality is tested to that bound
  and not proved, and the proof stays on R-0758 as later work. Item 3 counts as proved only where
  the equality is a kernel-checked theorem.
- Item 3 (R-0758), the independent-writer rule: the second semantics is written by a writer who
  has not worked on `ConcreteSpec` or the compiler, from `docs/decisions.md`, the records it links
  and the grammar under `docs/grammar`, without reading `ConcreteSpec`, the compiler or their
  tests, and the files and commit the writer read are recorded. The rules' normative texts live in
  Lean under `ConcreteSpec` ([Lean is the specification](#decided-project-lean-is-the-spec)), so
  where a rule is stated only there, the gap is recorded as a finding and closed by a ruling added
  to the decision record, which the writer then reads.
- Item 4: the owner's words say that no compiler output depends on `P_lean_compiler`. The
  coordinator reads this as covering each replayed output only. The `concrete` executable is
  itself built by the Lean compiler, so `P_lean_compiler` stays for that executable and for a
  build that has not been replayed; the Lean kernel (`P_lean_kernel`) and whatever reads the
  compared bytes stay trusted.
- Item 5 (R-0759): each budget the slice-0 `Concrete.toml` pin enforces becomes a decided rule with
  its own ID, so that no-over-refusal can be stated. Today the post-link stack-budget refusal
  ([amendment](#amendment-2026-12-06-stack-budget)) has no recorded rule ID; the IDs await a
  ruling.
- Item 6 (R-0760): a kernel-checked theorem that on every byte sequence the lexer and parser return
  a result or a refusal with rule ID and location. In Lean `panic!` is a pure term that returns
  `default`, so the theorem alone cannot exclude it; a trust-ban check that the front end contains
  no `panic!`, `unreachable!` or default fallback accompanies the theorem.
- The roadmap gives items 1–3, 5, 6 and 8–10 their own rows because no existing row owns them:
  R-0698 and R-0272 sample programs, R-0577 compares outputs, not toolchains built from source,
  and R-0702 covers only con-leche and nanoda. The rows depend on those rows and leave their
  meaning unchanged.
- The brief named "T-gap rows" as a possible home for item 6; no row or record in the repository
  uses that label, so item 6 has its own row.

Open, not decided:

- Answered on 2026-12-14 ([record](#decided-2026-12-14-x86-hardware-after-slice0)): the x86 run
  moves to after slice 0. The question as it stood: item 7 on the x86 host (the target question it
  waited on was answered on 2026-12-10,
  [record](#decided-2026-12-10-libc-target)): an x86 host can only test an x86-64 model. No Lean x86-64 ISA model
  exists today: LCB's verified first path covers only `aarch64-apple-darwin` leaf functions and
  `x86_64-linux` goes through LCB's unverified compatibility backend, and NoCompiler has no Lean
  x86-64 model. If the first checked target is aarch64-linux (the
  [open target question](#decided-2026-12-09-final-image-checker)), the x86 run waits until an
  x86-64 Lean model exists, which the x86_64-linux target would bring. It awaits the owner with
  the target question.
- Who the outside reviewers of item 10 are. When they review was answered on 2026-12-16
  ([record](#decided-2026-12-16-outside-review-last)): after slice 0 closes, before release.
- Answered on 2026-12-16 ([record](#decided-2026-12-16-exhaustive-bound)): R-0756's size bound is
  the largest whose full run fits in one night, fixed by measurement. The question as it stood: the
  coordinator proposed the largest bound whose full run fits the nightly budget on the CI servers,
  recorded with its program count, with any later change reviewed.
- R-0759's rule IDs for the budget refusals (see the proposal above).

<a id="decided-2026-12-09-final-image-checker"></a>
## Decided 2026-12-09 — Slice 0 includes a Lean-proved checker of the exact final native image

Status: decided (the owner's answers); the questions under "Open" are not decided. Amended by the
owner on 2026-12-16: [checking LLVM images moves to slice 1](#decided-2026-12-16-llvm-images-slice1),
so points 1, 2 and 4 bind slice 0 for LCB images only
Source: owner

Context: the [2026-12-08 bar audit](project/RESEARCH_LOG.md#2026-12-09-final-image-checker), by
Codex and agy, compared slice 0 with CakeML, CompCert, seL4 translation validation, Vellvm,
CertiCoq, Bedrock2, Fiat Crypto and SPARK and ranked the final image as the largest gap. Two
questions went to the owner. The first was whether slice 0 includes a Lean-proved checker of the
exact production image, runtime included. That exceeds the endpoint the owner set on 2026-12-07
in the coordinator's notes: a proof to `LCBInput` and the LLVM modules, with the native image
conditional on named premises (verbatim: "i don't think we will prove that"). The second was
whether LLVM gets a defined semantics for the subset Concrete emits or stays unverified.

Owner's answer (2026-12-09), verbatim: "do the most long term thing". On reusing parts of
NoCompiler, verbatim: "let's add that to the repo, the fact that we need to copy some parts".

Decided by the owner:

1. Slice 0 includes a Lean-proved checker of the exact final native image. It has an ELF (later
   Mach-O) reader and ISA decoder independent of the producing toolchain and a process-entry
   model, its soundness is proved in Lean, and it validates the exact production image, runtime
   included, against the source claim. For an image it accepts, the assembler, the linker and
   LLVM's code generation leave the trusted base. [R-0754](../ROADMAP.md#r-0754) carries it,
   and slice 0 does not close before it. For checked images this revises the 2026-12-07 endpoint
   and amends [Foundation Q8](#foundation-q8).
2. LLVM IR stays unverified and opaque in slice 0's claims. LLVM's output images are covered by
   the checker like any other image. A defined semantics for the LLVM IR subset is later work,
   after slice 0, tracked by [R-0755](../ROADMAP.md#r-0755).
3. Concrete copies the parts of NoCompiler that fit instead of writing them again. R-0754 lists
   the parts and the conditions on copying them.
4. NoCompiler's equivalence checking is to be used to prove an LLVM image equivalent to the LCB
   image of the same program, so that the LCB image's proof transfers to the LLVM image. R-0754
   plans this.

Conditions added in review (by the reviewers and the coordinator, not the owner's words), which
R-0754 carries: equivalence counts only alongside the LCB image's proof, never as correctness on
its own. The transfer counts only if the exact LLVM image gets every conclusion the checked LCB
image gets (launch from its entry point, safety and allowed effects on every prefix, termination
of every maximal run, inhabited launch and readiness), by one of two equivalence paths: a
whole-image equivalence from the entry point that preserves effects on every observable prefix,
or an equivalence of the compiled bodies composed through a proved linking lemma with direct
checking of the rest of the LLVM image (start-up, runtime and trap path). A body-only
equivalence does not suffice: NoCompiler's AArch64 equivalence relates finished runs of two
functions, observes no system calls and rejects `svc`, so it covers only the body part.

Open, not decided:

- Answered on 2026-12-10 ([record](#decided-2026-12-10-libc-target)): aarch64-linux first, and
  slice 0 closes on it; the libc question below is answered there too. The question as it stood:
  which target the checker covers first, and (a question raised in review, not by the owner)
  whether slice 0 waits for the later targets. The coordinator's record of the answer lists
  x86_64-linux first, then aarch64-linux, then aarch64-macos. Starting with aarch64-linux is
  proposed, because NoCompiler's AArch64 model can be reused and NoCompiler has no Lean x86-64
  ISA model; it awaits the owner.
- Answered on 2026-12-10 ([record](#decided-2026-12-10-libc-target)): checked slice-0 Linux
  images link no libc. The question as it stood: whether slice 0's Linux images drop libc for a
  direct-syscall start. Until the owner answered, static linking against pinned Nix musl (owner,
  2026-12-07, verbatim: "i think i prefer static") was the baseline, and the checker was to cover
  the musl start-up code the image contains.

Claude recorded this as coordinator. The roadmap change had four review rounds: Codex and agy
reviewed the first draft, Claude and agy the second and the third, and Claude and agy gave the
closing review, which accepted it with non-blocking notes only (agy's third-round `total-left`
finding was the last blocking one). The revised R-0754, R-0755 and the edits to R-0299, R-0503,
R-0505, R-0508, R-0578, R-0584, R-0702, R-0743, R-0745, R-0746 and R-0749 address their findings.
The closing review's notes were taken up after landing: the evidence archive gained the Concrete
commit and build command, the LLVM IR inputs and the result-42 input, and R-0754 names the image's
entry point instead of the ELF one. R-0754 fills the
image-claim interfaces already in the tree (`TargetReference` and the `nativeReference` registry,
`ImageClaim` and image-validated receipts, the premise catalog's `ImagePremiseUse`) and re-points
the code's R-0505 owner references to itself when it lands.
Slice 0's closure plan ([before-slice-1 agreement](#decided-2026-12-06-before-slice1), item 4)
gains R-0754 as a closure condition.

<a id="decided-2026-12-07-closure-items"></a>
## Decided 2026-12-07 — Six more closure conditions for slice 0; versioning promises dropped

Status: decided; recorded here on 2026-12-15 from the coordinator's plan, where it had stayed
Source: owner

Owner, 2026-12-07, verbatim: "okay to the 7 things you said do everything". That approved seven
additions to slice 0's closure. The owner dropped the seventh the same day, verbatim: "forget the
version promises". Slice 0 does not close before each of the other six is met:

<a id="closure-2026-12-07-spec-testing"></a>
1. A review of the specification, and testing it as an interpreter against example programs.
<a id="closure-2026-12-07-differential"></a>
2. Differential random testing of the compiler against the specification.
<a id="closure-2026-12-07-release"></a>
3. A reproducible, signed `concrete` release binary with build provenance. The owner said yes to
   signing: deterministic ad-hoc signing on macOS, and in CI a Sigstore/SLSA attestation plus a
   countersignature with the owner's offline key.
<a id="closure-2026-12-07-nix-install"></a>
4. Installation via Nix only, with clang, the linker, the sysroot and the startup objects pinned;
   on macOS, dyld and libSystem are named assumptions.
<a id="closure-2026-12-07-user-page"></a>
5. A user page: what slice 0 can express, and what is proven, assumed and unsupported.
<a id="closure-2026-12-07-diagnostics"></a>
6. Diagnostics that give file, line and column.

Also decided that day (verbatim: "the rest is fine"): `concrete --version` shows 0.1.0, decoupled
from `language-rules-version`.

Dropped: versioning promises for `language-rules-version` and the certificate formats. Slice 0
makes no public compatibility commitment. The formats keep their fail-closed version fields as a
technical matter.

The conditions are tracked in [R-0743](../ROADMAP.md#r-0743)'s closure step. This entry records what
was decided, not progress: it marks none of them as met.

<a id="decided-2026-12-06-lean-build-and-chain"></a>
## Decided 2026-12-06 — Lean will own build, replay and publication; the theorem chain will be gated

Status: decided (the owner's directives); the design is a plan, not a decision
Source: owner

Owner, 2026-12-06, verbatim: "we need to make sure all teh theorems are called one aftere the other" and "we should not use build and replay plubming, we need to use lean for everything". The owner also asked for the chain gate to be added as described. Asked whether one proven theorem then connects everything, the owner answered, verbatim: "we should ahve the gate for it".

Decided by the owner: every stage theorem is composed into the end-to-end theorem in pipeline order, checked by a gate; a gate covers the whole path from source to the executable `concrete build` publishes; build orchestration, replay and publication move from Bash and Python helpers to Lean.

The [step 7d plan below](#step-7d-implementation-and-whole-path-gate) carries this out for [R-0743](../ROADMAP.md#r-0743) before slice 0 closes. It is the coordinator's plan, reviewed by Codex and agy, and is not a recorded design decision: each sub-step's design is reviewed when it lands, and any open choice that needs a ruling goes through the normal agreement of Claude, Codex and agy, or to the owner. The owner settled 7d.3’s publication commit point on 2026-12-07. The issue rows and the LLVM module contract the plan cites (ISS-0156, ISS-0157, ISS-0159, ISS-0160, `RegistryLLVMModuleBehaviors`) are pending the CLI cutover. The [before-slice-1 agreement](#decided-2026-12-06-before-slice1) sets the required claims and closure checks.

### Step 7d implementation and whole-path gate

<a id="step-7d-1-theorem-chain-gate"></a>
**7d.1** Define a reusable registered instance with typed carriers, codec interfaces and exact
claim propositions for each slice, route, backend and ordered edge. Review the typed descriptor
of expected stage propositions independently of the proofs. Derive `Premises.stageCoverage` and
the gate's expected stage inventory from that descriptor. Check stage and edge completeness
independently by reflecting over the registry fields.

For each covered slice, route and backend, require a kernel-checked witness indexed by the
actual registered instance and its intermediate artifacts. Fail if an expected edge has neither
a link in the witness nor a registered gap. Report edges covered by registered gaps as gaps.
Fail if a stage theorem registered for that route and backend is proved but absent from its
chain. The LLVM emission theorem already in `stageCoverage` belongs to the LLVM chain.
The typed witness checks proposition strength and composition in pipeline order. The number
of theorem occurrences in proof terms can change under valid refactors and gives no such check.

Derive the end-to-end theorem itself from the witness for every applicable registered route.
Require each proof to use the ordered chain and audit the derivation and its dependencies for
trust. Print the chain in the generated trusted-base statement from the same witness. Require
the four negative controls to reject a dropped stage, a reordered stage, an assumed stage and
a stage with a weakened contract.

Bind the selected slice, backend, route and target profile across build, publication and replay.
Keep slice-specific proofs and fixtures in their instances. Demonstrate a second instance
using the same build and replay engine without engine edits.

The whole-path gate follows in stages and is fully enforced when 7d.4 lands. Its endpoint is the
modeled native process of the executable `concrete build` publishes, for each backend: a typed
statement from source semantics through the CLI's exact invocation, the registry result and the
runner trace to the committed image's modeled native process, keeping the launch and run
obligations (`LaunchReady`, `RunReady`) and conditional observation progress explicit for both
backends, composed link by link with adjacent links bound to the same artifact bytes, where every
link is a proved theorem in the chain, a named premise in the premise catalog, or a typed
registered gap with a fixed proposition. `RegistryLLVMModuleBehaviors` is pending the CLI cutover.
For LCB there is no allowed gap: the conditional output-to-image link (`lcb_outputImage`) and the
source-to-image bridge (`lcb_sourceImage`) are proved in the chain under the named native premises
(amended 2026-12-07 at 7d.1 round 7; Claude, Codex and agy agree: `LCBInput.Execution` and the
selected body premise concern only the entry body, so no `additionalJobs` requirement applies to
this link). The allowed gaps are exactly: for LLVM, ISS-0156's source composition, stated
as a fixed proposition over the production run, both routes, `P_print` and the exact module pair
(including safety and event permission on the matched BIR prefix, which
`RegistryLLVMModuleBehaviors` does not supply), ISS-0157's module-to-image tool handoff, and
ISS-0159's LLVM image obligation, each separately typed. Before slice 0 closes, the
[closure agreement](#decided-2026-12-06-before-slice1) requires proofs that compose the LLVM
route through the module endpoint (its terminal-observation fact; the
matched-prefix safety and event permission stay in ISS-0156's gap unless a proof discharges them)
and establish the conditional registered LCB image link (discharging ISS-0159's LCB gap under the named
native premises); the generated chain records which links these proofs discharge and what the
native continuation still owes, and only the residual obligations they leave stay as gaps, each
still within the list above. Correspondence between the modeled process and real OS execution has
no catalog premise today (`P_isa` covers only the machine model); any real-execution claim needs
its own typed fidelity obligation under R-0505. 7d.2 and 7d.3 extend the gate as their links land;
no gap may appear or widen silently, and when a gap is proved the gate requires the proof in the
chain.

Note, 2026-12-16 (a status note; the plan above stands as written): ISS-0156's gap on this list is
proved, so the list no longer needs it. `Concrete.Slice0EndToEnd.registered_refines_llvm` composes
both LLVM routes from the source to the exact module pair under `P_registered_print`, with the safety
and event permission of the matched source prefix in its conclusion. The generated chain has no gap on
LLVM: its inventory of gaps (`Concrete.Chain.continuation .llvm`) is empty, the gate refuses any
registered one, and the module and image endpoints are proved links under named premises.

**7d.2** A typed Lean build plan and process runner (each job's role, exact executable identity,
literal argv, environment, working directory and ordered inputs and outputs), with proofs that an
accepted trace runs the required jobs in order on the registered bytes and links the exact ordered
objects, replacing the production path of `scripts/checks/lib/slice0_native.sh`.

**7d.3** Tool authorization against the authenticated Lean native policy and one publication
transaction shared by the development and installed CLIs. Owner decision, 2026-12-07:

1. Use pure Lean and the Lean runtime under `P_lean_runtime`. No C, `extern` or `unsafe`.
2. Build in a fresh temporary directory beside the destination. Refuse an existing non-empty
   `-o DIR` and any other existing entry. Replacing a published generation is refused.
3. Validate the exact file inventory, flush output and publish by a single rename to an absent
   target. `P_output_directory_exclusive` protects the resolved destination and its ancestor
   entries from destination resolution through rename or cleanup, and likewise the owned stage
   from acquisition, including edits through filesystem aliases. It covers the race between checking
   absence and renaming: an empty directory created concurrently in that interval may be
   replaced, while a non-empty directory makes rename fail and the build refuses.
4. No fsync or host-failure durability claim. Replay catches incomplete output after power loss.
   Process interruption can leave a stale stage. A later build allocates its own fresh stage.

**7d.4** The existing Lean SHA-256 (`Concrete/Artifact/Sha256.lean`, with its executable
specification and test vectors) and canonical framing (`Concrete/Artifact/Encoding.lean`),
extended with a registered typed image claim and versioned, domain-separated, kernel-evaluable BIR
and LCB codecs for authoritative replay (ISS-0157 and ISS-0160, pending the CLI cutover), with
committed carrier-substitution controls, field-coverage checks and executable/kernel agreement,
the pinned-rebuild replay through the same Lean runner, transactional receipt writing and an
offline replay checker with a soundness theorem; `P_build_orchestration` narrows to the exact
runtime and OS contract; the broad premise retires once the trace proof covers handoff and
publication, while that contract (binding the trace to actual execution and atomic publication)
and any opaque wrapper or linker-input resolution still relied on stay explicit premises, and
`P_digest_binding` remains only where a digest stands for bytes. Clang, the LLVM code generator,
the assembler, the linker and the loader stay external, under their premises: R-0517 removes
external assembly from the verified LCB path, R-0505 discharges only the obligations final-image
validation covers on the selected profile, and the LLVM code generator and the remaining loader
and OS obligations stay explicit premises. CI gate drivers may stay in Bash or Python as
independent checks.
Amended 2026-12-09 by the [owner's bar decision](#decided-2026-12-09-top-bar), item 4: the offline
replay checker is a new `concrete verify` command (planned; it does not exist today), and it
replays each build in the Lean kernel, re-running the registered compiler on the exact source by
kernel evaluation and comparing the result with the exact published carrier bytes, so that the
claim about a replayed output does not depend on `P_lean_compiler`. The owner's item says no
compiler output depends on `P_lean_compiler`; the coordinator's reading, open to owner review, is
that the premise stays for the `concrete` executable itself, which the Lean compiler builds, and
for any output that has not been replayed.
Amended 2026-12-30 by the [owner's ruling](#decided-2026-12-30-kernel-replay-release-audit): the replay is an audit every release
needs, not a part of every build, so an ordinary build's output does depend on that premise.

<a id="decided-2026-12-06-before-slice1"></a>
## Decided 2026-12-06 — Gates before slice 1 compiler work

Under the [November 25 delegation](#decided-2026-11-25-freeze-and-grammar), Claude agrees as
coordinator. Agy gave “VERDICT: AGREE” on 2026-12-06 after the revised plan addressed its
earlier DISAGREE. Codex then gave “A: VERDICT: AGREE” on 2026-12-06. The assent records
are `decide-pre-slice1-agy2` and `codex-assent`. Both cite the truncated `codex-final.txt`.
Assent to the untruncated text (coordinator record `assent-full`, 2026-12-06): agy “VERDICT: AGREE”; Codex “VERDICT: AGREE”; Claude agrees.

Codex's earlier DISAGREE noted that assent was still missing. The coordinator record with the
full revised plan and dispositions is `decide-pre-slice1-r2/codex-full.txt`.
`pre-slice1-plan` is the coordinator's summary.

B1 spec and grammar work may proceed under the [slice ordering rule](../ROADMAP.md#slice-ordering).
Reseal design and control preparation may overlap 7d. Final validation and pinning follow the
landed cutover. References here to ISS-0155–ISS-0161 are pending the CLI cutover.

**MUST before slice 1 compiler work**

1. Finish 7c. Apply the [converged manifest frame](#converged-2026-12-06-pin-design) and bind its
   identity through replay. Qualify the manifest's `[budgets]` `ssa-work-ticks` setting through
   the CLI on both backends. Reconcile ISS-0161 and correct the binding audit wording and meter scope.
   The [stack-budget amendment](#amendment-2026-12-06-stack-budget) adds the Lean analyzer through
   the 7d.2 runner, post-link enforcement and refusal replay, and `concrete facts` reporting
   in 7d before Slice 0 closes.
2. Land the [7d.1 theorem-chain gate](#step-7d-1-theorem-chain-gate) with its independent
   completeness checks, four link controls and second registered instance.
3. Land 7d.2–7d.4. Use a typed Lean build plan and runner, then tool authorization and transactional
   publication, then a registered image claim and canonical codecs for authoritative exact-byte
   replay with a sound offline checker (ISS-0157 and ISS-0160). The codecs are total, versioned and
   domain-separated over BIR, LCB functions and jobs, qualified by same-shape carrier-substitution
   controls, field-coverage checks and executable/kernel agreement; digest-to-byte reliance stays
   explicit wherever a digest stands for bytes. In 7d, version the receipt envelope
   independently and define its extension point for typed per-edge evidence. Move claim-facing
   facts and trust reporting to the registry in 7d. Implement the
   R-0582 witnesses after slice 0. ISS-0156 requires the LLVM module composition.
   Compose both registered routes to the exact component and launcher bytes under
   `P_registered_print`. Reuse `emit_sound_llvm_of_print` and prove the terminal-observation
   fact from the BIR match supplied by `P_print`, or state any remaining requirement precisely.
   The native continuation still needs module well-formedness, interpretation and
   toolchain/image premises. Report the module and native endpoints distinctly in the generated
   chain.
   The conditional registered LCB image link is proved in 7d.1 (amended 2026-12-07): the
   validated-body fact comes from the actual successful run, and no additional-jobs requirement
   applies because the link concerns only the entry body. Compose the exact assembly, runtime,
   object and image handoffs under the named native premises. Audit the
   source-to-image bridge separately within the chain; any residual prefix-safety,
   maximal-refinement or observation-progress premise must be explicit, with an exact
   proposition and owner. Publish remaining native gaps and qualify the staged whole-path gate.
   Recover checked exit and unchecked trap witnesses on both backends and test that suppressing
   launch admission invalidates the intended claim.
4. Close slice 0 on the exact candidate SHA. Slice 0 closes only after
   [R-0754](../ROADMAP.md#r-0754)'s image checker meets its done-when, for each target the owner
   requires before slice 0 closes (amended 2026-12-09 by the
   [owner's decision](#decided-2026-12-09-final-image-checker)), and only after
   [R-0756](../ROADMAP.md#r-0756) to [R-0763](../ROADMAP.md#r-0763) and
   [R-0746](../ROADMAP.md#r-0746)'s slice-0 hardware increment meet their done-whens and 7d.4's
   kernel replay is in place (amended 2026-12-09 by the
   [owner's bar decision](#decided-2026-12-09-top-bar)). Amended 2026-12-14: R-0761,
   R-0760's fuzzing and R-0746's x86 run are [no longer](#decided-2026-12-14-toolchain-after-slice0)
   closure conditions. The [six conditions of 2026-12-07](#decided-2026-12-07-closure-items) are.
   Amended 2026-12-16: R-0754's clauses for LLVM images
   [move to slice 1](#decided-2026-12-16-llvm-images-slice1).
   Check the merge-queue inventory. Extend the
   existing [external checker export](../scripts/proofs/external.sh) with explicit final compiler
   theorem roots for the published claims. Re-check them with the external checkers and verify
   root completeness, declaration fidelity, axiom policy and rejection of a corrupted proof.
   Record the external re-check's time and peak RSS before choosing its recurring cadence. Run the focused
   chain mutations, including mismatched artifacts and suppressed launch admission, and check
   each failure at its intended obligation; on the final candidate, exercise dropped, reordered,
   assumed and weakened links through the final chain. Publish what `ssa-work-ticks` actually
   meters. Follow the README on a clean host to build both
   backends on both registered routes and replay their certificates. Record compiler, kernel,
   replay and CI step times, peak RSS, binary sizes and SSA ticks with toolchain and cache context.
   Report gross and net size against R-0743's 41,677 Lean-line reference and re-plan slice budgets.
   Update R-0583. Enforce and qualify the [final-binary stack policy](#amendment-2026-12-06-stack-budget)
   on both backends before publication, including the facts and replay controls. This closes
   ISS-0155's stack half. Give the BIR ceiling its own disposition and boundary control.
   Track ISS-0124 against its full closure criteria
   with slice 0 controls at closure and slice 1 controls in reseal and production qualification.
   Obtain owner sign-off.
5. Land one combined reseal. Include the [four checker-first changes](#decided-2026-12-04-r0744-rulings),
   authoritative `classAt` and `rootType` lookup for `VirtualRootsCopy`, owner correspondence by
   parameter position and binding origin, and slice-indexed preparation and admission with
   parser-derived, project-checked diagnostic locations. Use binder occurrence and destination
   position to disambiguate shared origins. Seal the source closure contract and terminal outcome in a shared source semantics
   interface. Give the outcome its diagnostic site and project it once. Require bounded success
   values and keep ordinary return 134 distinct from a trap. Use the shared closure and outcome
   interface before adding another source execution consumer. Certify
   backend-independent zero-sized representation erasure at `ssaPasses`, accounting for layout,
   lifetime, ownership, uses and effects while preserving SSA → BIR view equality. Test
   swapped-owner rejection and acceptance after root renumbering on both routes, and qualify
   cases with multiple binders or destinations sharing an origin. Qualify
   byte spans and refusal precedence on both routes, exercising declaration, operand, return,
   fallthrough and literal locations and `.one`-arm read locations in `DiagnosticLocationsWF`.
   Test that nonzero representations are retained and
   that observable use and illegal ownership block erasure. A new elimination tag records the
   erasure and requires the proof. Fix the sealed contract and establish a representative proof
   and the negative controls before pinning. Record the semantic diff, contract owners and controls. Refresh the
   `ab680aada`-based reseal branch against the landed cutover and use the corrected
   owner-correspondence proposition in both Core → MIR spike arms. Fix the replay budget
   before running the A/B. Measure dependency-closure Lean lines and kernel time
   separately. Re-pin once dependent proofs and controls pass. The group rejected a second
   planned reseal.

<a id="step-7d-estimate"></a>
The base 7d work is estimated at 2,000–4,000 Lean lines and 500–1,200 gate lines.
It adds no foreign code. The 2026-12-07 owner decision keeps 7d.3 in pure Lean. Allow roughly 4–8 additional engineering days for proof, codec
and control work. The plan's other estimates: finishing 7c 1–3 engineering days; 7d.1 3–5 days;
exact-SHA closure 1–3 days plus CI and sign-off; the combined reseal 1–2 engineering weeks
including the spike. All estimates exclude CI queue time and review time.

**SHOULD alongside slice 1**

- Run the registered production fixture inventory across applicable routes and backends. Cover
  construction, move, consume, use-after-move, diagnostic precedence, return 134 and traps.
  Complete the production empty non-`Copy` struct fixture as Slice 1 lands.
  Migrate scalar `mirFacts` and its Slice 1 policy consumers to the registry before relying on
  those facts. Migrate native fixture handoffs, receipt claims and theorem inventories.
  Retire scalar consumers after equivalent coverage passes (ISS-0158).
- Finish source observation consumer migration. Stage SSA admission metering with the Copy-only
  guard first: meter admission or reuse checked admission evidence while preserving refusal of
  raw inputs, then meter producer operations or give them explicit measured bounds (ISS-0147,
  ISS-0154); qualify the order-preserving metered SCC change (ISS-0146).
  Start measured repository-wide import exactness enforcement immediately after reseal (ISS-0135). Keep CI timing and
  the 80% advisory. Drop duplicate-shard cleanup from the queue. Commit `9ca7d4c59`
  partitions the reserved-binder and inventory work and is pending the CLI cutover.
- Advance B0b parity, adapter proof, sanitizer and fuzzer work and publish the first qualifying
  R-0749 results. Record the manifest frame in the roadmap and research record.

**LATER**

- Implement R-0582 per-edge witnesses on the versioned interface after slice 0, before relying
  on scalable per-compilation proof replay.
- Deliver LP0, including general LCB calls and frames, and production native-model qualification.
  Scope stronger LLVM emitter or
  toolchain proofs as a separate milestone. Prove profile-indexed Memory capacity when a runtime
  guarantee requires it.
- Run broader R-0699 mutations at the nightly and release cadence. Address trace agreement when
  an affected proof needs it or events become observable. Repair the changelog checker. Decide
  dependency identity before slice 8 and deliver the package manager in Phase G.

The group rejected all-runs Memory no-exhaustion as a slice 0 gate. Memory has exhaustion
transitions and the intermediate MIR → SSA theorem takes a bound. The LCB observation type
excludes exhaustion for the execution matched to a terminating LCB run. Reuse that downstream
observation argument at endpoints where it applies. A runtime capacity
guarantee needs its own profile-indexed theorem, distinct from the compile-time SSA tick bound.

<a id="decided-2026-12-06-language-rules-pin"></a>
<a id="converged-2026-12-06-pin-design"></a>
## Decided 2026-12-06 — Manifest pin design for slices 0 and 1

Under the [November 25 delegation](#decided-2026-11-25-freeze-and-grammar), Claude agrees as
coordinator. Agy gave “VERDICT: AGREE” on 2026-12-06 after the revised design addressed its
earlier DISAGREE. Codex then gave “B: VERDICT: AGREE” on 2026-12-06. Codex's earlier
DISAGREE noted that assent was still missing. The coordinator records are
`decide-pin-key-r2` (Codex's "Proposed unified design", the text all three accept),
`decide-pin-key-agy2` (agy's AGREE) and `codex-assent` (Codex's
"B: VERDICT: AGREE" for that design); `decide-pin-key-converged` is the coordinator's summary.

1. Discover only the project root’s `Concrete.toml`. There is no parent merging, environment
   override, or CLI override of manifest meaning. An absent file selects standalone mode with
   rules `0.1` and the default SSA work limit.
2. Require `language-rules-version = "0.1"` in every present manifest. Its decoded string has
   two canonical unsigned ASCII decimal components separated by a dot. Match it exactly against
   the compiler’s declared supported set, currently only `0.1`. Each supported version selects
   its own complete schema and defaults, with no second file-level version or per-table
   versions.
3. Parse bounded TOML 1.0.0 before gating the root pin. Report a missing pin as `MANIFEST-PIN`
   at the document, an unsupported pin as `MANIFEST-PIN` at the value span, and a wrong type or
   noncanonical pin as `MANIFEST-VALUE` at the value span. Only an accepted pin reaches
   version-indexed schema decoding. Apply TOML's duplicate, redefinition and inline-table
   closure rules during parsing. Unknown keys and tables produce `MANIFEST-KEY`.
4. The base Slice 0 schema accepts the root pin and optional `[budgets]` with optional
   `ssa-work-ticks`. Accept table headers, dotted keys and closed inline tables under TOML’s
   normal rules. Validate integer syntax once: signed or unsigned decimal, unsigned
   `0x`/`0o`/`0b` forms, underscores between digits, and no leading zeros in multi-digit decimal
   forms. Require `ssa-work-ticks` to be in `1` through `9223372036854775807`, with a default of
   `64000000`. Use kebab-case keys without aliases and document their Lean mappings.
   The base design reserves `[policy]`, `[assumptions]`, `[package]`, `[dependencies]`,
   `[workspace]` and `[tool]` until their schemas are defined. Any future admitted `[tool]` data must leave
   compilation and proof obligations unchanged. Edits to admitted in-file tool data would
   still change certificate input identity. [TOML 1.0.0](https://toml.io/en/v1.0.0)
5. Record the typed language version and an explicit absent-or-present manifest identity in the
   versioned `BuildIdentity`. The present case holds the domain-separated SHA-256 of the exact
   manifest bytes. Build and replay use the same `Project.resolve` before any source or target
   result. Both backend success paths and both base refusal stages check the manifest identity and
   version. Every path with a recorded target profile also checks its effective SSA work limit.
6. Require a control in which an unsupported `0.2` pin with a reserved table returns
   `MANIFEST-PIN` and a control in which the supported `0.1` pin with the same table returns
   `MANIFEST-KEY`. Require controls for equivalent table and integer forms and for malformed
   integers. Replay controls must reject whitespace-only
   substitutions, standalone/project swaps in both directions, tampered digest or language
   version, tampered SSA limits where recorded, and missing or unsupported pins, including on
   shared source refusal replay.

See the [stack-budget amendment](#amendment-2026-12-06-stack-budget) for the extension to this
schema, the standalone default and the additional replay obligations.

<a id="amendment-2026-12-06-stack-budget"></a>
### Amendment 2026-12-06: stack budget

Under the November 25 delegation, Claude agrees as coordinator, agy proposed the accepted
alternative in `decide-stack-budget/agy.out` under “Best long-term alternative”, and Codex
gave “VERDICT: AGREE” to that proposal in `decide-stack-budget/converge.out`.
This implements the [November 7 owner decision](#decided-2026-11-07-stack-randomness).

1. For Slices 0 and 1, use `[policy] max-stack-bytes` in the root `Concrete.toml`. The `0.1` schema accepts
   a table header, `policy.max-stack-bytes`, or a closed inline table. In slice 0 it is the only
   admitted `[policy]` key: refuse other policy keys and aliases such as `max_stack_bytes` as
   `MANIFEST-KEY`. Later policy keys (such as slice 1's predictable policy) are admitted only
   when their slice lands, after their schema is approved. With an unsupported
   `0.2` pin, even a manifest containing `[policy] no-alloc = true` returns `MANIFEST-PIN`.
   Keep `[budgets]` for compiler resource limits such as `ssa-work-ticks` and a future
   `bir-frame-slots`. Use `[policy]` as the canonical home for program and artifact requirements
   checked against `concrete facts`. Reusing `max-stack-bytes` for later per-module tightening
   of the root whole-program policy is the proposed direction for R-0576, pending
   [schema approval](#decided-2026-11-22-explicit-policy-clauses). The Lean mappings are
   `Manifest.policyPath`, `Manifest.maxStackBytesPath`, `Manifest.maxStackBytes?`,
   `Manifest.Settings.maxStackBytes`, `Driver.imageStackBytesOf` and `MaxStackBytesAccepted@1`,
   with a revision of `SchemaItemKnown`.
2. Interpret explicit `max-stack-bytes` values as integer counts of bytes. Decode them using
   the full TOML integer grammar once through
   `Manifest.integer?`. Accept `1` through `9223372036854775807` inclusive. Wrong types
   and out-of-range values fail before compilation as `MANIFEST-VALUE` at the whole value
   span. Default to `8_388_608` bytes (8 MiB, `Driver.productionImageStackBytes`) when the
   manifest, table or key is absent. The proposal chose 8 MiB as the main-thread stack
   allowance for the Slice 0 targets `x86_64-linux`, `aarch64-linux` and `aarch64-macos`.
   Actual OS stack provisioning remains a separate premise.
3. Before Slice 0 closes, have `concrete build` derive the static worst-case stack bound
   from each requested backend's final linked binary before atomic publication. An unknown
   or over-budget bound is a post-link policy refusal (exit 1). Publish no new output and
   preserve any prior generation. An operational disassembler failure is `TOOL-FAILURE`
   (exit 2). Implement the fail-closed analyzer in Lean and invoke pinned `llvm-objdump`
   as its sole analysis tool through the 7d.2 typed runner. The installed CLI path uses
   no Python or Bash. Keep [the Python analyzer](../scripts/checks/lib/stack_bound.py)
   as an independent CI cross-check, and keep the dynamic CI measurement as a separate check
   that the measured depth is within the static bound.
4. Have `concrete facts` report the same derivation per backend, including the bound, its
   status and the budget verdict. Report a conditional result with the named analyzer and
   pinned disassembler dependencies, startup and external libc premises, and `P_image_stack`
   where relied on. Report an unknown bound as `notEstablished` with its blocker. State the
   scope in the facts report and trusted-base catalog. The bound covers Concrete-owned
   `main`, `concrete_body` and `concrete_rt_write_all`, plus external-call entry depths.
   Keep crt0 startup, libc's own stack use and OS stack provisioning explicit under
   R-0505, R-0584, R-0621 and R-0704 until their obligations are discharged.
5. Pass the resolved `imageStackBytes` to `Driver.productionProfile` and record it in
   `ImageTheorem.Profile.maxImageStackBytes`, including the default. Bind it in
   `ProjectMatches` with the manifest identity, language version and effective SSA work limit
   for LLVM pre-link checks (`RegistryLLVMPreLinkChecks`), LCB receipts
   (`RegistryReceiptChecks`) and profile-bearing refusal replay (`RefusalStage.ProjectMatches`).
   In 7d, add a post-link final-image refusal stage for stack policy. It checks the manifest
   identity, language version and effective limits alongside the existing replay paths.
   Require replay to reject controls that tamper only with `maxImageStackBytes`. On both backends, accept a budget equal to the established
   bound, refuse a budget one byte below it, and refuse an unanalyzable image. This qualifies
   the stack half of ISS-0155. Disposition `productionBIRSlots` separately to close the issue.

<a id="interim-2026-12-09-stack-budget"></a>
#### Interim coordinator ruling (2026-12-09): no enforcement before final-image decoding

Until the static stack bound is derived from each backend's final linked binary (requires the ELF
reader on `wip/image-checker-m1` and R-0754), the following interim rules govern Slices 0 and 1
under the 2026-12-06 stack-budget amendment:

1. **No premature acceptance or enforcement.** The compiler must **not** report a
   `[policy] max-stack-bytes` budget as accepted or enforced on either LLVM or LCB. Neither
   `concrete build --backend lcb` nor `concrete build --backend llvm` accepts or refuses a build
   on the basis of LCB's pre-emission body-frame number alone.
2. **Honest internal body-frame fact.** Keep the LCB `planFrame` analysis strictly as an internal
   artifact-level fact ("LCB `concrete_body` body frame bytes", excluding return address, saved
   frame pointer, `main`, `concrete_rt_write_all`, startup, and libc), never compared against the
   user's `[policy] max-stack-bytes` budget as if it were the final linked image's stack bound.
3. **Facts report `notEstablished` for both backends.** `concrete facts` and the driver's
   structured per-backend stack facts (`Driver.lcbStackFact`, `Driver.llvmStackFact`) report the
   whole-image `[policy] max-stack-bytes` budget as `notEstablished` for **both** LLVM and LCB.
4. **`P_image_stack` isolation.** `P_image_stack` (`ImageTheorem.ImageStackAdequate` /
   `LaunchReady`) must **not** be instantiated with the user's `[policy] max-stack-bytes` budget.
   `Driver.productionProfile` and `ImageTheorem.Profile.maxImageStackBytes` stay fixed at the
   8 MiB OS-provisioning allowance (`Driver.productionImageStackBytes`), while the manifest's
   resolved policy budget (`Driver.imageStackBytesOf`) is carried separately in
   `policyMaxStackBytes` on `Driver.Selection`, `Certificate.PreLinkCertificate`, and
   `Certificate.RefusalStage.target`, bound in replay by `Certificate.ProjectMatches` alongside
   `profile.maxImageStackBytes = Driver.productionImageStackBytes`. This suspends item 5 of the
   2026-12-06 amendment above (passing the resolved `imageStackBytes` to
   `Driver.productionProfile` and recording it in `ImageTheorem.Profile.maxImageStackBytes`)
   until the image-level round. Until then, do not thread the user budget into the profile. This
   ruling does not decide whether that round restores the threading or keeps
   `policyMaxStackBytes` separate.
5. **Final round (after the image reader merges).** Decode each backend's final linked binary in
   Lean to populate the whole-image bound covering `main`, `concrete_body`,
   `concrete_rt_write_all`, and external-call entry depths, and turn on post-link enforcement and
   the final-image refusal stage.

<a id="interim-2026-12-11-stack-budget"></a>
#### Interim coordinator ruling (2026-12-11): fail closed on an explicit budget

The 2026-12-11 slice-0 audit (finding B5) found that a manifest setting `[policy] max-stack-bytes`
built and published with no diagnostic: the 2026-12-09 ruling forbids accepting or refusing a build
on the stack bound, but it did not suspend item 3 of the amendment above ("an unknown or
over-budget bound is a post-link policy refusal (exit 1)"). Until the final-image bound is computed
(R-0754 decoder, separate branch):

1. **Refuse an explicit budget.** `concrete build` refuses a build whose manifest sets
   `[policy] max-stack-bytes`, whatever its value, with the stack-policy refusal
   (`Refusal.stackBudget backend none limit detail`: code `POLICY`, exit 1, rule
   `ConcreteSpec.Project.ClauseAccepted@1`) and the bound reported as not established
   (`Driver.stackPolicyRefusal`, `Driver.stackPolicyRefusal_spec`). The refusal comes after the
   source and target phases, so their refusals keep precedence, and before any native job and
   publication.
2. **No key, no check.** A manifest without the key, or no manifest, builds as before. The default
   8 MiB budget is not checked either: refusing every build would stop the compiler, so this ruling
   applies item 3 only where a user asked for a budget. `concrete facts` says both.
3. **Unchanged.** Items 1 through 4 of the 2026-12-09 ruling stand: no acceptance of a budget, the
   LCB body frame stays an internal fact, both stack facts report `notEstablished`, and
   `P_image_stack` stays on the 8 MiB profile allowance.
4. **Closure.** Item 5 of the 2026-12-09 ruling replaces this one: with the image decoder, a
   budget at or above the established bound is accepted, one byte below is refused with the
   measured bound, and an unanalyzable image is refused.

##### Writer notes and proposals (not part of the coordinator ruling)

These record choices made by the stack-analyzer writer while applying the ruling. The
coordinator did not rule on them.

1. **Rule ID clarification (writer's resolution).**
   `ConcreteSpec.Project.Manifest.MaxStackBytesAccepted@1` is the sole registered rule named `MaxStackBytesAccepted@1` (the `MANIFEST-VALUE` rule for
   `policy.max-stack-bytes` in `Concrete.toml`). Policy-clause stack comparison cites the
   existing registered rule `ConcreteSpec.Project.ClauseAccepted@1` (specialized to
   `Clause.maxStackBytes`).
2. **CLI spelling proposal (unapproved).** Adding a per-source facts CLI form (such as
   `concrete facts SOURCE.con [--backend llvm|lcb]`) is an owner decision and is **not** shipped
   in this interim; it is listed as a proposal awaiting owner approval. Until decided,
   `concrete facts` keeps its no-argument form.

<a id="landed-2026-12-16-stack-budget"></a>
#### Implementation note (2026-12-16): the limit is enforced on the linked image

Written by the writer of R-0743's stack-limit step; it changes no ruling above. Item 5 of the
2026-12-09 ruling and item 4 of the 2026-12-11 ruling are implemented:

1. **The bound** is the linked image's stack demand (`Driver.imageStackDemand`), which the
   final-image checker computes from the exact bytes of an aarch64-linux image of either backend
   ([an image's stack demand is the window its checker proves](#decided-2026-12-11-image-stack-demand)).
   It covers the process's user stack from the image's entry to its exit, so it includes startup and
   the library code the run reaches, which item 4 of the amendment left out of the scope.
   No disassembler runs, so item 3's `TOOL-FAILURE` case does not arise.
2. **With the key.** After linking and before publication, an image whose demand is at most the limit
   is admitted; a larger demand, and an image the checker does not accept, is refused (exit 1) and
   nothing is published (`Native.admitStack`, `Native.published_images_within`). A target with no
   final-image checker (x86_64-linux, aarch64-macos) can give no image a bound, so its builds are
   still refused before any native job, as item 1 of the 2026-12-11 ruling places the refusal.
3. **Without the key.** The 8 MiB default holds of every image with a bound, because the checker
   accepts no window above 128 KiB (`Driver.imageStackDemand_le_default`). An image without a bound is
   built and its fact says `notEstablished`. That last part is the writer's reading: item 2 of the
   2026-12-11 ruling gives its reason (refusing every build would stop the compiler), which still
   holds on the two targets without a checker, but no record rules on it after the decoder.
4. **Facts.** Each build publishes `<backend>.stack-fact` beside the image: the bound and the verdict,
   with the status, premises, scope and budget. `concrete facts` reads no source, so it prints the
   status, premises and scope per backend and target, and neither the bound nor the verdict of a build.
   Whether that split satisfies item 4 of the amendment waits for the owner's answer. The two replace
   `Driver.lcbStackFact` and `Driver.llvmStackFact`. The file is a report: no replay reads it, and
   `concrete verify` recomputes it.
5. **Replay.** A certificate of a stack-policy refusal holds the refused image's digest, the profile
   with the limit, and the manifest identity, and replays from the image's bytes (record format 10).
   The digest is recorded only where there is an image: a target without a final-image checker is refused
   before the link, and its certificate holds none.
   Replay makes `concrete build`'s checks in its order (`Certificate.BuildRefuses`), so a source the
   token or nesting limits refuse has no stack-policy certificate. It does not show that the build's
   jobs link that image. The certificate's evidence is `compilerChecked` at every stage: compiled code produces it
   and no kernel runs, and replay requires that tag (`Evidence.Replay.refusalGraph`). What a later kernel
   evaluation of the replay adds, and for which stages the controls make one, is in the header of
   `Concrete/Evidence/Replay.lean`. The evidence producer can record such a certificate
   (`Evidence.Produce.refusal`); `concrete build` does not call it, so a refused build publishes neither a
   generation nor a certificate. If removing its stage fails, the CLI reports it and the stage stays.
6. **Profile.** The limit is `ImageTheorem.Profile.maxImageStackBytes`: the manifest's, or the 8 MiB
   default. Item 3 of the ruling on
   [an image's stack demand](#decided-2026-12-11-image-stack-demand) asks for this in the image claim,
   and it restores item 5 of the amendment. The fixed 8 MiB allowance of item 4 of the 2026-12-09
   ruling, which item 3 of the 2026-12-11 interim ruling kept, held until this step (2026-12-16). The separate
   field `policyMaxStackBytes` is gone. Both replay terms and the kernel check of the published image
   (`Native.Verify.lcbImage`) take the limit from the manifest.
7. **Controls.** Equal accepted and one byte below refused run through the CLI on both backends. No
   program the CLI accepts is known to link an image the checker refuses, so that control damages the
   linked image of a real build inside the publication transaction
   (`scripts/checks/compiler/native_image_census.lean`).
8. **`productionBIRSlots`** keeps its value: no slice-0 source within the source limits reaches it
   (`Driver.NoOverRefusal.frameSlots_unreached`).

<a id="proposal-2026-12-11-audit-reseal"></a>
### Proposal 2026-12-11: one sealed change for the slice-0 audit (awaiting the coordinator)

The 2026-12-11 slice-0 audit fixes (branch `wip/slice0-audit-fixes`) put their only sealed change
in one commit (the B1 commit, item 1) that also re-pins `scripts/checks/lib/stage_interfaces.sha256`.
The coordinator decides whether it lands. Every other commit on the branch edits only unsealed
files. The commits before it stand without it; later ones may build on it (the axioms golden lists
its lemmas).

1. **B1, LLVM trap capacity (`Concrete/Interfaces/Pipeline.lean`).** On LLVM profiles
   `emitGuarded` refuses a BIR with more than `LCBInput.trapCapacity = 2 ^ 32 - 256` trap sites
   with `.resource (LCBInput.trapCapacityRefusal sites)`, first, as it already did on LCB. The
   LLVM emit stage's `refusal` contract gains that disjunct, and its feature refusal carries the
   capacity's negation. One bound, one refusal, both backends.
   - *Why sealed.* The stage contract lives in `Pipeline.lean`, and `StageEntry.Validated` makes
     every refusal of a well-formed BIR satisfy it. So no unsealed file can add the refusal; a
     check in `EmitLLVM.emitBIR` alone would break `Stage.Sound` for the emit edge.
   - *Why needed.* Without it, `P_registered_print` and `P_llvm_module_wf` quantify over registered
     outputs whose trap words wrap modulo `2 ^ 32`: from `2 ^ 32 - 255` sites a trap prints as an
     ordinary exit word, and from `2 ^ 32 + 1` sites the launcher switch has duplicate labels.
     That makes both premises false in their intended reading.
   - *What is proved.* With the guard, `ValidateEmit.registered_llvm_trap_words` shows that every
     output the registry emits comes from a BIR within the capacity. Its launcher labels are
     pairwise distinct, and each trap word is at least 256 and injective in the slot. A slot's
     word less 256 is that site's label.
   - *Control.* `ConcreteChecks/Backend/LLVMTrapCapacity.lean`.
2. **Not changed: the primary location of `LocalsUsed@1`.** The audit asked that the
   unused-local refusal cite the unused binding rather than the `return`. A one-line change to
   `StageInterface.primaryOccurrence` does that. However, the Core finish check
   (`Slice1Checker.finishChecks`) scans the context newest first, so with two unused locals it
   would cite the *last* one. That contradicts
   [refusal precedence](#decided-2026-11-28-refusal-precedence) ("the earliest primary occurrence
   wins"). Citing the first needs the finish order changed in the Core checker's specification and
   its proofs (`FinishRefused`, the metered `finishRowsWithWork`, `IndexedChecker`), and the
   location itself is finding F1 of `ConcreteChecks/IndependentSpec/Compare.lean`, recorded there
   as undecided. The branch therefore leaves the primary at the `return`, and the message names
   the binding: both CLIs render a refusal against the source they read (`Refusal.renderIn`), and
   the binding's spelling is the source text at the cited binding span (`spellingAt`), with its
   position. Without the source (other renderers) the message gives the position only. The owner
   should rule on F1 (location and which binding) before the checker changes.

### Implementation (step 7c)

`Driver.Project.decodeManifest` runs the bounded recognizer, `Manifest.pin?` and then
`Manifest.schemaOf?` in that order. `Manifest.languageRulesVersionPath` names the root key.
`Manifest.languageRulesVersion?` decodes it into `Manifest.Settings.pin`.
`Manifest.budgetsPath` names the table, and `Manifest.ssaWorkTicksPath` names the key decoded by
`Manifest.ssaWorkTicks?` into `Manifest.Settings.ssaWorkTicks`. The step 7c allowlist admits the
pin and optional `[budgets] ssa-work-ticks`. The stack-budget amendment adds
`[policy] max-stack-bytes` with its enforcement at slice 0 closure.

`LanguagePinAccepted` remains at revision 1. `SchemaItemKnown@1` already accepted `[budgets]` and `budgets.ssa-work-ticks`;
`SchemaItemKnown@2` added the root `language-rules-version` key and stopped setting `[policy]`
and `[assumptions]` apart as pending.
`SchemaItemKnown@3` also judges arrays of tables and refuses every such header, including
`[[budgets]]`. `Manifest.integer?` validates and decodes TOML integers. The bounded TOML 1.0.0
recognizer (`SyntaxAccepted@3`) handles all string forms, floats including exponents, `inf` and
`nan` (`Manifest.float?`), all four date and time forms (`Manifest.dateTime?`), nested, mixed and
multiline arrays, inline tables and arrays of tables.

The date and time parser checks calendar dates against the proleptic Gregorian calendar, hours
through 23, minutes through 59, and offsets through ±23:59. Fractional seconds require at least
one digit. It accepts second 60 in an offset date-time only when applying the offset gives
23:59 UTC on the last day of a month (`Manifest.leapSecondAt`). In a local date-time it accepts
second 60 when some offset in the allowed range could give that UTC minute: on the last day of
a month, or on its first day before 23:59 (`Manifest.leapSecondLocal`). It accepts second 60 in
any minute of a local time and uses no leap-second table. It always admits second 59 in
otherwise valid dates and times.

Manifest refusals exit with status 1 before compilation and leave prior output in place.
Value spans include the full token, including delimiters. Malformed bare values such as
`1__0`, `01`, `2023-02-29` or `1979-05-27T07:32:60Z` produce `MANIFEST-SYNTAX`
at the whole token. A syntactically valid float, date-time or array assigned to
`budgets.ssa-work-ticks` produces `MANIFEST-VALUE`.

| Input | Diagnostic | Rule | Span |
|---|---|---|---|
| Missing pin | `MANIFEST-PIN` | `LanguagePinAccepted@1` | Document start (bytes 0..0) |
| Unsupported pin | `MANIFEST-PIN` | `LanguagePinAccepted@1` | Whole pin value |
| Pin of wrong type or noncanonical text | `MANIFEST-VALUE` | `LanguageRulesVersionValueAccepted@1` | Whole pin value |
| Unknown table, array of tables or key after an accepted pin | `MANIFEST-KEY` | `SchemaItemKnown@4` (revision 3 until 2026-12-11) | Table or array-of-tables header, or key |

`Certificate.BuildIdentity.languageRules` records the effective version typed, including for
single-file builds; the canonical evidence wire format writes its major and minor components as
numbers (its canonical tree, `Concrete.Evidence.Codecs`), and `"0.1"` is only the text a manifest
pins. `Certificate.BuildIdentity.manifest` records `absent` or the evidence digest of the exact
bytes in the `manifest` domain (`Concrete.Evidence.Digest`, role `manifest`, slot 0).
`Certificate.ProjectMatches` binds these fields and the SSA work limit to `Driver.Project.resolve`
in LLVM pre-link checks, LCB receipt checks and target-stage refusal replay; the shared
(source-stage) branch of `RefusalStage.ProjectMatches` checks the manifest identity and language
version directly. The LCB receipt binds
the pre-link certificate by digest. The paths that record a target profile also bind
`ImageTheorem.Profile.maxSSAWork`. Kernel controls (of
[LCB receipts](../ConcreteChecks/Certificate/Receipt.lean),
[LLVM pre-link certificates](../ConcreteChecks/Certificate/LLVM.lean) and
[refusal certificates](../ConcreteChecks/Certificate/Refusal.lean); manifests accepted at a
[raised limit](../ConcreteChecks/Certificate/Manifest.lean), at the default
[budgets](../ConcreteChecks/Certificate/ManifestBudgets.lean) and through
[policy](../ConcreteChecks/Certificate/ManifestPolicy.lean), and
[refused](../ConcreteChecks/Certificate/ManifestRefusals.lean)) cover
whitespace-only substitutions, swaps between standalone and project mode in either direction,
and changes to the recorded digest, version or effective limit.

ISS-0161 and ISS-0162 are closed in the [issue ledger](../ISSUES.tsv).
[CLI controls](../scripts/checks/compiler/tests.sh) exercise both backends. The over-default
program builds at 200,000,000 ticks, reports version 0.1 and returns 40 when executed. At a limit
of 1,000 ticks the build exits with status 2 and reports attempted tick 1,001. Missing,
unsupported and malformed pins and unknown tables exit with status 1 and preserve output.
A valid TOML manifest with an unsupported pin reaches `MANIFEST-PIN` even when it contains
reserved tables or TOML forms outside the selected schema.

<a id="decided-2026-12-06-ssa-work-ticks"></a>
## Decided 2026-12-06 — The SSA work limit is `[budgets] ssa-work-ticks` in `Concrete.toml`

Status: decided
Source: Decided by Codex at owner delegation

Context: the [SSA work budget decision](#decided-2026-12-05-ssa-work-budget) makes the 64,000,000
tick default raiseable without naming the interface. Budgets and policies live only in
`Concrete.toml`, not in command-line flags ([row](#decided-project-concrete-toml)). The owner
delegated the spelling to Codex.

Decided:

```toml
[budgets]
ssa-work-ticks = 64000000
```

1. **Spelling.** The table `[budgets]` and the key `ssa-work-ticks` in the project root's
   `Concrete.toml`. The unit is in the key because the limit counts deterministic ticks of the SSA
   checker and has no wall-clock meaning. A dedicated table gives compiler resource limits one home
   and keeps `[policy]` for requirements checked against program facts. Renaming it later would
   force a manifest migration or a second spelling; the R-0589/R-0603 schema review
   ([language-rules pin](#decided-2026-12-06-language-rules-pin)) keeps it.
2. **Type and range.** A TOML integer from 1 through 9,223,372,036,854,775,807, the portable signed
   64-bit TOML ceiling, decoded into a `Nat` after validation. Every accepted value is a finite
   limit, and a smaller value deliberately tightens it. The default is 64,000,000 when the
   manifest, the table or the key is absent; the explicit default and the omitted key select
   identical profiles.
3. **Validation.** The root manifest is decoded once through the bounded project-file boundary,
   before compilation. Wrong types, zero, negatives, overflow, unknown keys or tables and
   redefinitions are refused with a typed manifest diagnostic naming the path and its location;
   an invalid value names `budgets.ssa-work-ticks` and its range. A float, like a date-time or any
   other well-formed value of the wrong type, is refused as `MANIFEST-VALUE` at the whole value
   (clarified 2026-12-07 with the [pin decision](#decided-2026-12-06-language-rules-pin)'s decode
   order, which parses all of TOML 1.0.0 before the pin gate; ISS-0162).
4. **Refusal.** The checker allows exactly the configured count and refuses the first excess tick
   with the typed resource rule `Profile.maxSSAWork` and status 2, for example
   ``BACKEND-LIMIT: incomplete (LCB backend: SSA checking: attempted tick 64,000,001 exceeds `budgets.ssa-work-ticks` = 64,000,000 in `Concrete.toml`)``.
   The attempted tick is the first excess, not the total work the program needs.
5. **Certificates.** The versioned certificate profile records the effective limit, also when it
   is the default. Replay derives the registered run's limit from that field for success and for
   LCB, LLVM and target-stage refusal replay, and binds it to the limit the replayed manifest
   selects: a certificate whose recorded limit differs is refused, even when both limits admit the
   program.
6. **Other bounds.** If the owner exposes the BIR frame-slot ceiling of ISS-0155, it is spelled
   `budgets.bir-frame-slots`. The image stack budget constrains the produced executable, so it
   stays with the project's stack policy and its final-image admission. The [stack-budget amendment](#amendment-2026-12-06-stack-budget)
   specifies the stack key and its enforcement at slice 0 closure.

A manifest build also requires the language-rules pin
([item 4](#decided-2026-11-25-slice1-delegated)), whose key and the slice 0 schema around this table
are [decided separately](#decided-2026-12-06-language-rules-pin): a manifest that sets
`ssa-work-ticks` also carries `language-rules-version = "0.1"`, and the certificate's recorded limit
is bound together with its recorded language-rules version.

<a id="planned-2026-12-06-packages"></a>
## Planned 2026-12-06 — Manifest frame now, dependency identity before slice 8, package manager in Phase G

The coordinator scheduled this work after the owner's request to update the research and
roadmap. The [survey note](project/PACKAGE_MANIFEST_RESEARCH.md) records the precedents.

- Now, R-0589 records the [converged file-level frame](#converged-2026-12-06-pin-design) for
  `Concrete.toml`. Step 7c qualifies version-first decoding and exact manifest identity in
  certificates.
- Before slice 8, [R-0752](../ROADMAP.md#r-0752) brings the dependency identity design for
  decision. Its brief covers content-addressed fetching, a lockfile with mandatory hashes,
  prohibition of build and install scripts, and a provenance plan.
- In Phase G, [R-0383](../ROADMAP.md#r-0383) delivers the package manager, including registry,
  publishing and provenance, resolution and workspaces, following the R-0752 decision.

<a id="decided-2026-12-06-runtime-performance"></a>
## Decided 2026-12-06 — Research the runtime speed of the generated code and compare it with C, C++, Rust and Zig

Status: decided
Source: owner

Context: the owner asked whether Concrete can generate code faster than C, C++, Rust and Zig. The
research question, as put, was whether its proved guarantees remove run-time checks and give the
optimizer facts those languages must assume or guess; the note tests that question and does not
adopt its premise. The coordinator proposed (a) a roadmap task for a runtime-speed benchmark
suite comparing Concrete's generated code with equivalent C, C++, Rust and Zig programs, growing per
slice, and (b) a research note setting the goal and the hypotheses to test. The owner approved both,
then widened the request.

Owner's answer (2026-12-06), verbatim:

> add all this to the roadmap and the research of performance for the backend and code generation due to our proven top level guarantees

Decided:

1. **The research goal** is recorded as testable hypotheses, not claims, in
   [note 07](proposals/compiler-architecture/07-performance-from-proved-guarantees.md): at or above
   safe Rust where discharged evidence removes checks (H1), parity with C and, separately, with C++
   on general code (H2), and large wins only on specific workloads through named levers (H3), with
   preregistered tolerances and thresholds and what would falsify each.
2. **The benchmark suite** is task [R-0749](../ROADMAP.md#r-0749), the single owner of
   cross-language benchmark definitions and results: harness and recording from `B0b`, under the
   note's fairness rules, equivalence requirement (complete ordered observations under matched
   scripted conditions, including trap kind, site and diagnostic, covering every measured trace;
   Concrete's own observations compared exactly, competitors' through a preregistered
   cross-language outcome mapping) and retained-work requirement (established for each emitted
   artifact, with intentional work removal qualified separately); before its first measurement it
   delivers a preregistered protocol document, reviewed like code, that satisfies every item of the
   note's
   [protocol requirements](proposals/compiler-architecture/07-performance-from-proved-guarantees.md#protocol-requirements);
   speed comparisons from slice 4, results recorded by exact SHA, route assurance and each
   competitor's actual backend, like R-0550. R-0424 keeps flagship and corpus tracking, R-0740
   displays R-0749's results, and each transform and its proof gates stay with its optimizer task.
3. **Every lever has an owning task.** Existing tasks keep the levers they own (R-0711, R-0730,
   R-0731, R-0727), each row extended with its performance hypothesis. The two levers without an
   owner become [R-0750](../ROADMAP.md#r-0750) (allocation planning from linear ownership) and
   [R-0751](../ROADMAP.md#r-0751) (bounded partial evaluation and specialization), each with its own
   eligibility evidence per candidate; no guarantee makes a lever legal by itself.

Not changed: no language rule is decided. Owner-gated items stay gated, including private layouts
under R-0731 and explicit SIMD under R-0726. Speed and size stay report-only until the owner sets a
target against C ([R-0623](../ROADMAP.md#r-0623), [speed target](#decided-2026-11-08-speed-target)).

<a id="decided-2026-12-04-r0744-rulings"></a>
## Decided 2026-12-04 — How checker-first applies in slices 0 and 1 (R-0744 design reviews)

Status: decided
Source: delegated to Claude and Codex ([rule while agy is unavailable](#decided-2026-12-03-without-agy))

Context: R-0744 required two independent design reviews before slice 1's compiler work. Claude and
Codex each compared direct proofs with proved validators for A-normalization, Memory → SSA and
Core → MIR on main plus slice 0 step 4, then converged in two further rounds. Codex's final
answer on the last open point, verbatim:

> Accept D1. Default to extending the existing row simulation in Slice 1. State the new lemmas against an explicit owner correspondence so both routes can reuse them.

Claude's final verdict: accept, with the replay budget fixed before the run (R-0550's n/8n ratio)
and Lean lines measured separately from kernel time.

Decided by Claude and Codex:
- Direct: lexer, parser, A-normalization, Core → MIR (slices 0–1), MIR → Memory, SSA → BIR (view
  equality), BIR → LCB-IR. Validated: Memory → SSA. R-0583's slice 0–1 rows follow this.
- At the reseal after R-0743 step 7: `LowersMemory` keeps behavioral refinement and its checkpoint
  conjunct becomes an internal proof technique; `ResidualAddsMatch`'s exact guard shape moves behind
  the validator; `BIR.EntryMatches` is relaxed to the behavioral clause; `PreservesOwnerMutability`
  is restated over an explicit owner correspondence, defined before slice 1's Core → MIR lemmas.
- Slice 0 step 5 builds the budgeted Memory → SSA validator with its soundness proof (including
  `checkAdds`); step 6 replaces producer-shape chain recovery with validator soundness and retires
  the producer-shape lemmas after their callers migrate; they stop growing now.
- Spikes, in order: SSA-renaming certificate kernel time at n and 8n before step 5 fixes its
  witness representation; then a Core → MIR validator A/B before slice 1's Core → MIR work, switching
  only if the validator is smaller in dependency-closure Lean lines and meets a replay budget set
  before the run. Core → MIR is re-decided at slice 2.
- Size budgets stay until step 5 is measured, then steps 5–6 and both slice totals are re-estimated.

<a id="decided-2026-12-04-merge-rule"></a>
## Decided 2026-12-04 — Proof steps merge when their theorems are true; derivable premises go to the next step's list

Status: decided
Source: owner

Context: asked how to make development faster, the coordinator reported that slice 0's step-4
review rounds had blocked on premises a lemma takes from its caller although they are derivable,
which is stricter than the [2026-11-22 blocking rule](#decided-2026-11-22-roadmap-reordering),
and proposed merging once the theorems are true with each deferred premise stated exactly on the
next step's obligation list.

Owner's answer (2026-12-04), verbatim:

> yes do 3

Decided: a proof step merges when its theorems are true and the build and checks pass; a derivable
premise left to callers is non-blocking if it is stated exactly on the next step's obligation list.
A vague, open-ended or possibly undischargeable premise still blocks.

<a id="decided-2026-12-03-without-agy"></a>
## Decided 2026-12-03 — Slices 0–1: while agy is unavailable, Claude and Codex decide

Status: decided
Source: owner

Context: agy's account ran out of credits, so under the
[December 2 rule](#decided-2026-12-02-agreement-and-freeze-points) a delegated decision would wait
or go to the owner. The coordinator reported that agy was out and that the
[unsupported-check question](#decided-2026-12-03-unsupported-check-refusal) needed an answer.

Owner's answer (2026-12-03), verbatim:

> continue without agy, use yourself to do everything and codex

Decided: for Slices 0 and 1, while agy is unavailable, Claude and Codex do the reviews and delegated
decisions agy took part in; such a decision then needs Claude and Codex to agree.

<a id="decided-2026-12-03-unsupported-check-refusal"></a>
## Decided 2026-12-03 — The SSA stage refuses an unsupported check with its own rule

Status: decided
Source: delegated to Claude and Codex ([rule while agy is unavailable](#decided-2026-12-03-without-agy))

Context: during slice 0 step 2 the old SSA producer was found to drop or misread residual checks
it cannot expand (a check on a call or another non-add operation, or an overflow check with a
discriminator the trap semantics never fires). `wip/slice0-step2` now has a preflight in the
final producer that refuses them, reported for now as a validation failure. Codex's ruling on the classification opened, verbatim:

> **Reject unsupported residual checks at the input to the registered SSA producer.** Use a dedicated `.invalidInput` rule and seal the narrow refusal clause at step 2. `Memory.HandoffWF` should continue to describe Memory well-formedness.

Codex's verdict: `SEAL-CHANGE` (the dedicated rule). Claude's verdict, stated in the question below: agree. The coordinator then put
the question to the owner (verbatim from the chat, formatting removed):

> How the "unsupported check" refusal is reported. Option 1 keeps it as "internal validation failed": safe, but it wrongly suggests a compiler bug, and no locked contract changes. Option 2 gives it its own "input has a check this stage can't handle" error, which adds one small clause to the locked contracts. Codex and I recommend option 2. It needs deciding before the contracts are re-locked.

Decided by Claude and Codex, option 2: the registered Slice 0 SSA producer refuses a residual check it cannot
expand with a dedicated `.invalidInput` rule, admitted by one narrow sealed clause at step 2; the exit
classification stays internal, `Memory.HandoffWF` is unchanged, and SSA formation stays the backstop.

<a id="decided-2026-12-03-work-limit"></a>
## Decided 2026-12-03 — Proof checkers have a fixed work limit

Status: decided
Source: owner

Context: under [checker-first](#decided-2026-12-02-checker-first), the coordinator asked (verbatim
from the chat, formatting removed):

> One question for you. With checker-first, a proof checker validates each compilation. On a very large program, the checker could take a long time.
>
> Should the checker have a fixed work limit?
> 1. Yes, with a fixed limit. The limit counts steps, not seconds, so the result is the same on every machine. If a valid program goes over it, the compiler stops with "incomplete: limit reached" (exit code 2), the same code other size limits already use. The program isn't rejected as wrong: you can raise the limit or split the code.
> 2. No limit. The checker always finishes in the end, but a huge program could take a very long time or use a lot of memory, with no clear message.
>
> I recommend 1, and Codex and agy agree. It matches how size limits already work, and nothing changes for programs under the limit.

Owner's answer (2026-12-03), verbatim:

> yes go with the fixed limit

Decided, option 1: each proof checker runs under a fixed, deterministic work limit counted in
steps, not time. A valid program that exceeds it ends as "incomplete: limit reached" with exit
code 2, like the other size limits; it is not rejected as wrong, and the limit can be raised.
Programs under the limit are unaffected.

<a id="decided-2026-12-05-ssa-work-budget"></a>
## Decided 2026-12-05 — Slice 0 SSA work budget

Status: decided
Source: owner delegation to Codex, in agreement with Claude

Context: this sets the SSA checker's instance of the [fixed work limit](#decided-2026-12-03-work-limit).

The owner delegated the choice to Codex, which chose option 1, in agreement with Claude.
The fixed, caller-raiseable SSA limit starts at 64,000,000 ticks. The regression gate
requires the 160-function checked-add benchmark (two diamonds and four live roots
per function) to validate within 48,000,000 ticks, leaving at least 25% of the default.
Function count alone does not bound CFG work. Larger programs can raise the caller
budget. A linear scaled allowance cannot track superlinear work, and a ceiling on
that allowance would still refuse larger programs.
The typed-refusal control (`ConcreteChecks/StageInterfaces/Memory/WorkLimit.lean`) pins the
boundary on a registered fixture: it validates at a limit of 12,809 ticks and is refused at
12,808 with the resource refusal naming `Profile.maxSSAWork`, measured 12,809 against limit
12,808; two known gaps remain open outside this decision, the per-block reachability search
that an SCC fallback would replace (ISS-0146) and the unmetered Copy-only admission check
(ISS-0147).

<a id="decided-2026-12-05-r0745-landing-order"></a>
## Decided 2026-12-05 — R-0745 landing order

Status: decided
Source: owner delegation to Codex 6.2

R-0745 lands before Slice 0 closes, after R-0743 steps 5, 6, and 6b land.
The source-to-Core refinement uses the registered eligibility and typing stages
without resealing their interfaces. It has no technical dependency on R-0743
step 7. R-0747 composes it with the downstream refinement using `behaviorTrans`.

<a id="decided-2026-12-02-internal-failure"></a>
## Decided 2026-12-02 — Validated compiler stages may fail internally

Status: decided
Source: owner

Context: the coordinator asked, under [checker-first](#decided-2026-12-02-checker-first) (verbatim
from the chat, formatting removed):

> Question: may the compiler stop with an "internal error" on a correct program?
>
> Today, the main compiler stages carry a proof that they always succeed on valid input. With checker-first, a checker may reject the compiler's output if the compiler has a bug. The result is an "internal compiler error" with no output file: the compiler never produces wrong code, but it can occasionally refuse a correct program.
>
> - (a) Allow it. We treat any such error as a top-priority bug, and we catch these errors through many generated test programs. What the language accepts or rejects, and the error messages, don't change. This is much less proof work.
> - (b) Don't allow it. Every stage also needs a proof that it always succeeds. That keeps today's guarantee, but it adds back a large share of the proof work checker-first saves.
>
> Codex, Gemini and I all recommend (a). Real verified compilers such as CompCert make this same trade.

Owner's answer (2026-12-02), verbatim:

> A do A

Decided, option (a): a validated compiler stage may end with an internal compiler error that
publishes no output, instead of carrying a proof that it always succeeds. Any such error is a
top-priority bug, and generated test programs search for them. What the language accepts or
rejects, and the error messages, don't change.

<a id="decided-2026-12-02-five-practices"></a>
## Decided 2026-12-02 — Five working practices

Status: decided
Source: owner

Context: asked what would make the project much better, the coordinator proposed five practices:
the checker-first strategy; one shared proof kit, built once and reused by every checker; testing
the compiler against the Lean model on generated programs before writing proofs; shorter records;
and reliable automation (one watcher service for test runs, builds done once and reused).

Owner's answer (2026-12-02), verbatim:

> go ahead with all five

Decided: all five practices are adopted. Checker-first is recorded
[separately](#decided-2026-12-02-checker-first). How each is carried out follows the standing
decision rules.

<a id="decided-2026-12-02-checker-first"></a>
## Decided 2026-12-02 — Adopt the checker-first proof strategy

Status: decided
Source: owner

Context: the coordinator described the open proposal [R-0744](../ROADMAP.md#r-0744) to the owner:

> One open question also touches the philosophy: the "checker-first" proposal. It would replace
> large hand-written proofs with a small proven checker that validates each compilation. That could
> make the proofs much smaller and easier to read, but it has real costs. It isn't decided: it waits
> for two independent design reviews and then your decision, before compiler work on slice 1 starts.

Owner's answer (2026-12-02), verbatim:

> oaky i do want this we have to do this

Decided:

1. **The project adopts the checker-first proof strategy** ([R-0744](../ROADMAP.md#r-0744)): as the
   default for the structural compiler passes, a small checker, proved sound once, validates each
   compilation's output in place of a large hand-written proof of the pass. This revises the
   *Proof per stage* default of the [2026-11-06 pipeline decision](#decided-project-pipeline-2026-11-06)
   once [R-0583](../ROADMAP.md#r-0583)'s table is revised under the rulings that follow the design
   reviews. Until then, that split remains the baseline.

Not changed: the owner was shown the summary quoted above, not the full proposal. The two
independent design reviews R-0744 required still run before slice 1's compiler work. The existing
decisions noted in R-0744 stay in force, including R-0579's
[complete adapter theorem](#decided-2026-11-08-adapter). Rulings on how the strategy is applied
follow the standing decision rules, including the
[November 25 delegation](#decided-2026-11-25-freeze-and-grammar) for slices 0 and 1.

<a id="decided-2026-12-02-agreement-and-freeze-points"></a>
## Decided 2026-12-02 — Slice 0–1 delegated decisions need all three models; freeze only a green version

Status: decided
Source: owner

Context: the coordinator asked two questions. (1) For a decision the owner delegated for slices 0
and 1 ([November 25](#decided-2026-11-25-freeze-and-grammar)), must Claude, Codex and agy all
agree, or may two Claude reviewers decide? The first version (v1) of the
[step-0 ruling](#decided-2026-12-02-step0-contents) was Claude-only and missed implementation
errors that Codex and agy later caught. (2) Should "only freeze a version whose tests pass" be a
standing rule? `wip/slice0-freeze` was never green (CI run 46609255840 failed), so step 0 had to
carry repair groups.

Owner's answers (2026-12-02), verbatim:

> require all 3

> 2. yes

Decided:

1. **For Slices 0 and 1, a delegated decision needs Claude, Codex and agy to agree**, reaffirming
   item 7 of the [November 25 delegation](#decided-2026-11-25-freeze-and-grammar). Agreement among
   fewer than all three models, such as several Claude instances, never decides. When any of the
   three is unavailable, the decision waits or goes to the owner
   (revised 2026-12-03: [while agy is unavailable](#decided-2026-12-03-without-agy)).
2. **Only a green version is frozen**, as a standing rule
   ([rule 11](../ROADMAP.md#rule-green-freeze-points)). A version is frozen only at a commit whose
   required CI ([required checks](../required-checks.txt), [landing gates](LANDING.md)) passed at
   that exact SHA, under the result semantics of [rule 8](../ROADMAP.md#rules-in-force). `wip/slice0-freeze`
   predates this rule and is not a precedent under it. Slice 0's step 0 ends in an interim seal
   that satisfies it: the [step-0 ruling](#decided-2026-12-02-step0-contents) requires full CI, a
   superset of the required checks, to pass on its exact tip.

<a id="decided-2026-12-02-slice0-landing-and-size"></a>
## Decided 2026-12-02 — Slice 0 landing order, size budgets and small landings

Status: decided
Source: owner

Context: the IR1 renaming proof for slice 0 lives only on `wip/fz-ir1`, about 116k Lean lines
outside `legacy/` beyond main. The coordinator proposed landing it in steps with size estimates, and gave two options for the
lock on the stage contract files. Option 1 seals the contract files on an interim basis in a step
landed alone first. Option 2 reseals them once, combined, at the end of porting. The coordinator also
summarized the landing size goal, per-slice size budgets, small landings, a default stop for new
checking tools and the checker-first proposal.

Owner's answers (2026-12-02), verbatim:

> ok add the size goal, and 1 for the lock

> okay udpate roadmap based on everything you just said before

1. **Slice 0's landing has priority.** The IR1 renaming proof lands on main ahead of other work in
   the steps of [R-0743](../ROADMAP.md#r-0743). Slice 1 (`B1`) may proceed in parallel within the
   limit of two slices in progress ([slice ordering](../ROADMAP.md#slice-ordering)).
2. **Landing step 0 lands alone, first, ending in an interim seal** (option 1), rather than one
   combined reseal at the end of porting. The owner decided the seal and this ordering. What step 0
   contains is the separate [step-0 ruling](#decided-2026-12-02-step0-contents)
   ([R-0743](../ROADMAP.md#r-0743)).
3. **Landing size goal.** Slice 0's landed code must be much smaller than the `wip/fz-ir1` spike.
   Under the corrected baseline below, this applies to steps 1–7 against the lines the spike adds
   beyond step 0's commits. In general a landing drops the spike's dead scaffolding.
   Each landing step reports the lines it adds, removes and nets on main against its estimate,
   split into slice-budget Lean, other Lean and non-Lean lines under `scripts/` (scripts, goldens
   and data). Net lines judge the size
   goal, and gross added and removed lines judge review size. Rough gross estimates are set before
   each landing is prepared. A step well over its estimate is a non-blocking review finding,
   escalated to the coordinator, and to the owner when the overrun is large. Each witness kept on
   main justifies a non-vacuity claim the validator cannot. The step estimates are in
   [R-0743](../ROADMAP.md#r-0743).
4. **Per-slice size budgets.** Each slice has an estimated number of net added proof, compiler and
   spec lines, excluding std and tests, in the unit the [table](../ROADMAP.md#slice-size-budgets)
   defines by directory. Slice 0 has two rows in that unit: step 0, plus the repair groups (see the
   measurement below), and steps 1–7 at +10–25k (a provisional proxy; see below). They are pre-design estimates, accurate to about a factor of two. Each slice
   reports its actual size at closure, and the budgets are re-planned once slice 0 lands.
5. **Small landings.** There are no long-lived experimental branches. A proof spike gets a small
   fixed number of writer rounds, set per slice, and then its result lands behind the normal checks.
   It may land partially, but only as self-contained, kernel-checked, `sorry`-free pieces that
   leave no dead code and no unproved pass on main ([rule 10](../ROADMAP.md#rule-small-landings)).
6. **New checking tools stop by default.** This narrows the November 25
   [Phase T restart](../ROADMAP.md#phase-t-restart-rule) exception for checking tools, including
   the paused R-0710 items: new checking-tool work proceeds only under the soundness condition of
   the [November 20 risk rule](#decided-2026-11-20-tooling-review-risk), that a missing check could
   let a wrong spec rule or a broken proof pass as correct. Other proposed checks are not built. A
   proposal that arises from a defect follows the existing issue workflow
   ([defect disposition rule](../ROADMAP.md#defect-disposition-rule)). Unaffected: bug
   fixes with regression tests inside existing checks, the approved
   [R-0724](../ROADMAP.md#r-0724) cleanup, and compiler-pass validators (R-0504, R-0583,
   [R-0732](../ROADMAP.md#r-0732)).

Baseline measurement, corrected after the owner's answer and not part of it. The coordinator's
earlier estimate (about 120–135k Lean lines after slice 0) assumed main's tree as the base. Step 0,
however, lands `wip/slice0-freeze`, which is not on main. The coordinator told the owner of the
correction. Measured from git on 2026-12-02, counting `.lean` lines outside `legacy/`:

- `wip/slice0-freeze` (`df49b8e10`) is 56 commits and +63,080/−2,412 Lean lines over its merge base
  with main. It introduces `Concrete/Interfaces/Formation.lean` and the 22-file seal; main's seal
  covers 10 files.
- `wip/slice0-step0` (`2b45e8f39`) holds 69 rebuilt step-0 commits plus the interim re-pin
  (70 commits). Main goes from 106,859 Lean lines to 181,370 there: +74,511 Lean, of which
  +55,197 is in the slice-budget unit and +19,314 is other Lean, plus +6,065 non-Lean lines under `scripts/`
  (+5,795 regenerated `.golden` files and +270 scripts and hashes).
  The repair groups add about +4–5k non-golden lines, not yet measured or split, which gives about 185–186k
  Lean lines if every repair line is Lean (an upper bound). In the slice-budget unit, step 0 is
  +55,197 through `2b45e8f39`, plus the repair groups.
- The spike adds 41,677 Lean lines beyond `2b45e8f39` (223,047 against 181,370), before the
  repair groups: 41,383 in the slice-budget unit and 294 other Lean. It also adds +4,182 non-Lean
  lines under `scripts/` (+2,028 of them `.golden` files).
- Steps 1–7 add +10–25k at the central estimate (+2k to +35k over the full range), counting Lean
  and non-Lean lines under `scripts/` together. Reading that as Lean lines is a provisional proxy.
  It assumes the steps split like the spike's remainder, where non-Lean lines are about 9% of the lines,
  so it may overstate Lean by about a tenth. Under the proxy, main has about 195–211k Lean lines
  outside `legacy/` after slice 0, or about 187–221k over the full range.
- Step 0 is a one-time catch-up landing for branches from before 2026-12-02, not a precedent under
  [rule 10](../ROADMAP.md#rule-small-landings). It is not split: `wip/slice0-freeze` was never green
  on its own (CI run 46609255840 failed), and the
  [step-0 ruling](#decided-2026-12-02-step0-contents) requires full CI to pass on the exact tip.

The checker-first proof strategy ([R-0744](../ROADMAP.md#r-0744)) was a proposal when this entry
was recorded. The owner adopted it later the same day ([record](#decided-2026-12-02-checker-first)).

<a id="decided-2026-12-02-step0-contents"></a>
## Decided 2026-12-02 — Contents of slice 0's landing step 0 (delegated ruling)

Status: decided (delegated Slice 0/1 decision). This is not the owner's own decision.
Source: delegated under the [November 25 delegation](#decided-2026-11-25-freeze-and-grammar)
(item 7: Claude, Codex and agy all agree; scoped to Slices 0 and 1). All three models (Claude, agy
and Codex) agree on the final ruling (v4 with the v6 delta), so the delegation condition is met.
Reported to the owner on 2026-12-02.

Rulers A and B were two independent Claude (Opus) agents. Each read the facts on its own, and they
agreed on the first version (v1) after three reconcile rounds. Codex and agy then reviewed the
ruling over six rounds (five revisions). They found implementation errors, and the coordinator
revised the ruling each time (v2 to v6). Durable copies of the final ruling text and the verdict
summaries are in the PR #286 discussion ([final ruling and agy/Codex
verdicts](https://github.com/lambdaclass/concrete/pull/286#issuecomment-7338423823), [independent
Claude verdict and clarifications](https://github.com/lambdaclass/concrete/pull/286#issuecomment-7338626065)).

Verdicts, all dated 2026-12-02, each bound to the revision it covered:

| reviewer | model | ruling | verdict |
|---|---|---|---|
| ruler A | Claude (Opus) | v1 | agreed jointly with ruler B after reconcile |
| ruler B | Claude (Opus) | v1 | agreed jointly with ruler A after reconcile |
| coordinator | Claude (Opus) | v2–v6 | authored the revisions, folding in the Codex and agy findings |
| agy | Gemini (gemini-4-neon-xhigh) | v4 with the v6 delta | AGREE: no new blocking problem; both v5 reviews' blockers resolved |
| Codex | gpt-6.2-sol (Codex CLI 0.166.0) | v4 with the v6 delta | AGREE-WITH-FOLLOWUPS: no new blocker; one wording follow-up in the ruling, that the probe's earlier checks apply before its reseal branch |
| independent Claude reviewer | Claude (Opus) | v4 with the v6 delta | AGREE-WITH-FOLLOWUPS: 8 clarifications and no blockers; among them, G6 moves `finite_next` unchanged and does not land `steps_append` or `finite_steps` |

The owner decided only that step 0 lands alone, first, as an interim seal
([owner record](#decided-2026-12-02-slice0-landing-and-size)). The ruling settles its contents:

1. **The seal is not split.** A pin covers a whole file byte for byte. The interim SSA-lowering
   tail of `Concrete/Interfaces/Contracts.lean` is coupled to content that survives. Its review
   covers soundness (no false, vacuous or weakened producer obligation), and it is marked interim.
2. **Commit order.** Each commit must build.
   1. The rebuilt prefix: 69 commits on `wip/slice0-freeze`, reproducing the tree of spike commit
      `9ae2db677` apart from the manifest.
   2. G1, the trust ban.
   3. G2, the External re-check, without the hunk that imports a module which never exists on
      step 0.
   4. The mutation-harness core: the final `scripts/checks/lib/mutant_build.py` and
      `module_graph.lean`.
   5. G6, the generic refinement lemmas, moved to `Concrete/Memory/RunLemmas.lean`. `finite_next`
      moves unchanged; `steps_append` and `finite_steps` do not land.
   6. G5a, the Lean module split (`Concrete/Memory/StepOutcome.lean`,
      `Concrete/Memory/TransferRollbackControl.lean` and the matching hunks). It lands here so that
      G3 sees the final set of Lean modules.
   7. G3, the equation owners, derived bottom-up on that final tree (item 3).
   8. G4, the trust-ban follow-ups.
   9. G7, the emit comparison and the Stages import.
   10. G5b, the rest of the mutation harness: its scripts and controls, the job split, the
       required checks, and peaks re-measured on step-0 CI.
   11. G8 onward if needed, one named group per further CI failure. Work stops if a fix needs proof
       content not already reviewed on `wip/fz-ir1`.
   12. Last, the re-pin of `scripts/checks/lib/stage_interfaces.sha256` and the doc changes in
       `docs/compiler/STAGE_INTERFACES.md`, keeping both the interim-seal paragraph and the
       mixed-lifetime explanation.
3. **Owner lines, derived bottom-up.** The derivation starts from empty owner bodies, an empty
   reseal ledger and an empty exceptions file. Each round runs the probe's census and owners modes
   separately, classifies every observation (definer, exporter, name), adds the owner lines and
   pins, and rebuilds. It uses the
   predicates of the reviewed probe `scripts/checks/compiler/import_fidelity.sh` at `6580b6917`.
   The probe is the authority for classification; the list below summarizes it. Each observation
   is one of:
   - a reseal pin;
   - an owner line, in the unsealed definer, in `<Root>.SealedEquations.<rest>` for a public
     name of a sealed definer, or in `ConcreteSpec/CoreEquations.lean` for a Lean-core collision between project
     modules;
   - an exceptions row;
   - unexplained, which stops the work.

   The rounds repeat until one adds nothing.
4. **Excluded.** `CheckpointSimulation.*` until its consumer lands, every `SSARenaming*` and other
   spike file, and the spike's landing-inventory rows. The emit-comparison commits are now included
   as G7.
5. **Gates on the exact tip.**
   1. Prefix and closed scope. The diff from `9ae2db677` to the prefix touches only the manifest,
      which equals its `wip/slice0-freeze` blob. The diff from `9ae2db677` to the tip touches only
      the named groups, the manifest, `docs/compiler/STAGE_INTERFACES.md` (and `docs/decisions.md`
      if touched), the regenerated goldens, and the files listed in the gate-8 evidence table,
      which carry step 0's own equation-owner wiring (clarification 5 of the independent Claude
      review).
   2. An inventory in the PR body sorts every path of that diff into exactly one class, including
      each file admitted through the gate-8 evidence table.
   3. A spike scan finds no spike name.
   4. The 22 sealed files are byte-identical to `9ae2db677`, and the seal check passes 22 of 22.
   5. The old→new SHA map has regrouped-from entries for each group.
   6. Full CI passes on the exact tip. That includes the three mutation checks, "Mutation controls
      (Lean)" and "LLVM mutation controls (${{ matrix.arch }})" for x86-64 and aarch64-macos, with
      zero re-measure warnings, measurements from step-0 CI, hook evidence and the landing gates.
   7. Review: a delta review of each group against its sources, a review of the complete PR diff
      against origin/main, and full CI on the merge-queue candidate.
   8. Owner lines. The landed owner lines equal the canonical realization lines that cover the
      cumulative owner-line demands across all rounds. The landed pins and exceptions equal the sets
      observed at the fixpoint round. No observation is unexplained. The per-round classified table
      is the evidence. The shipped `import_fidelity.sh` passes unmodified on the tip with the real
      ledgers.

   Step 0 is not split: `wip/slice0-freeze` was never green on its own (CI run 46609255840).

<a id="decided-2026-11-28-proof-tactics"></a>
## Decided 2026-11-28 — Constructive proof tactics in `ConcreteSpec/Tactics/`

Status: decided
Source: owner

Owner's answer (2026-11-28), verbatim:

> yes to tactics

This approves [R-0724](../ROADMAP.md#r-0724) item 2:

- `ConcreteSpec/Tactics/` (root import [`ConcreteSpec/Tactics.lean`](../ConcreteSpec/Tactics.lean)) may define custom constructive proof tactics strictly as a whitelist of pure tactic templates: sibling `import ConcreteSpec.Tactics.<Module>` headers, balanced `namespace ConcreteSpec.Tactics` / `end` wrappers, and only the three pure tactic forms `syntax (name := <ident>)? "..." ... : tactic`, `macro "..." ... : tactic => `(tactic| ...)`, and `macro_rules | `(tactic| ...) => `(tactic| ...)`, where every right-hand side is a single `` `(tactic| ...) `` syntax quotation with no `do`, no term-level code, and no `$(...)`/`%$`/nested-quotation escapes (only bound `$x` variable antiquotations and `$[...]` splices).
- [`scripts/proofs/trust_ban.sh`](../scripts/proofs/trust_ban.sh) (via `scan-tactics` in [`scripts/proofs/lean_lex.py`](../scripts/proofs/lean_lex.py)) enforces this pure-template whitelist in `ConcreteSpec/Tactics/` and refuses `macro`/`macro_rules`/`syntax` everywhere else, while refusing `elab`/`elab_rules` everywhere (including `ConcreteSpec/Tactics/`). Inside `ConcreteSpec/Tactics/`, it also refuses every non-`tactic` category (`command`, `term`, `attr`, etc.), `do`, hand-built syntax/name constructors (`Syntax.node`, `Syntax.atom`, `Syntax.ident`, `mkIdent`, `mkAtom`, `Name.mkStr`, `Name.mkSimple`, `mkNode`), `Lean.Elab`/`Lean.Meta` and all non-sibling imports, and — including inside quotations — `set_option`, `#eval`, `run_tac`, `run_cmd`, `native_decide`, and every other trust ban (`sorry`, `sorryAx`, `admit`, `axiom`, `implemented_by`, `extern`, `unsafe`, meta execution, options, outside imports).
- `ConcreteSpec/Spec/` stays plain, readable Lean and never imports `ConcreteSpec.Tactics` or `ConcreteSpec.Tactics.*` (enforced by [`scripts/checks/spec_imports.sh`](../scripts/checks/spec_imports.sh)); `ConcreteSpec/Proofs/`, `ConcreteSpecEvidence/`, and `Concrete/` may import `ConcreteSpec.Tactics`.
- Every tactic must elaborate to proof terms depending only on `propext` and `Quot.sound` (never `Classical.choice`, `grind`, or classical `simp` sets); Lean's kernel, `leanchecker`, `con-leche`, `nanoda`, and `#print axioms` controls continue to check every proof term.

<a id="decided-2026-11-28-refusal-precedence"></a>
## Decided 2026-11-28 — Refusal precedence (stage order)

Status: decided (delegated Slice 0/1 decision)
Source: delegated under the [November 25 delegation](#decided-2026-11-25-freeze-and-grammar) (item 7: Claude, Codex and agy all agree; reported to the owner; scoped to Slices 0 and 1).

Owner delegation and first-error rule, verbatim:

> please talk with agy and codex to decide these things, just tell me at the end what you guys decide. always do what is the best long term play

> make sure everything is LL1 and very clear and the best long term thing

> Each file is checked separately, and checking a file stops at its first error.

([29-list item 12](#recovered-29-12), answered "yes".)

Verdicts (unanimous): Claude **AGREE / ACCEPT**, Codex **AGREE / ACCEPT**, agy **AGREE / ACCEPT**.

**Decided rule:** **stage order, first violation in source order within a stage.** Each file reports the refusal of the first stage that fails, in the order lexer, then parser, then checker. Within that stage, the earliest primary occurrence wins. The phrase "first violation in source order" across stages came from coordinator briefs, not from the owner, and is retired.

### Contract shape

Compilation proceeds through the staged pipeline ([pipeline decision](#decided-project-pipeline-2026-11-06)): `Project/File` → `Encoding` → `Lexing` → `Stream Coordinates` → `Complete Recognition Parse` → `Slice Eligibility` → `Surface Preparation` → `Core Checking`.

1. **Domain-before-judgment across stages.** A later stage's judgment is defined only on a valid complete output of its predecessor. An earlier stage's failure stops compilation before any downstream stage runs, giving every refusal a reproducible audit (replay preceding stages successfully, then replay the issuing stage on their output; [PHILOSOPHY.md](PHILOSOPHY.md)). Both checked and unchecked routes share the front end identically; route-specific checking begins only on eligible, prepared input.
2. **Lexer.** Whole-file encoding validation (`checkSource` / `Surface0.SourceOk`) precedes token recognition. It stops at the first invalid UTF-8 byte sequence (truncated, invalid or unexpected continuation, overlong, surrogate, or code point above `U+10FFFF`), raw NUL (`U+0000`, `0x00`), or raw BOM (`U+FEFF`, `0xEF 0xBB 0xBF`) anywhere in source (`Slice0Rules.Lexed@2`); space (`0x20`), tab (`0x09`), LF (`0x0A`), and CR (`0x0D`, including CRLF per [source line endings](#mechanical-defaults-and-owner-veto-list)) are valid whitespace (`Surface0.Whitespace`). Token recognition then stops at the first unrecognized character, forbidden raw scalar in a literal or comment, invalid escape, malformed integer, or unterminated literal (`Slice0Rules.Lexed@2`), or at a measured resource limit (`Slice0Rules.WithinLimit@1`), preserving distinct resource refusal.
3. **Parser.** On a complete token stream, coordinate validation runs first (reporting the exact location refusal before grammar execution), followed by the certified LL(1) recognition grammar through physical EOF:
   - **Malformed** (no complete derivation in any slice): refuses with `Slice0Rules.Parsed@1` at the first unexpected token, trailing token, or zero-width physical EOF (computed from the entry file after trailing trivia). Never classified as unsupported ([slice-0 surface decision](#decided-slice0-surface-2026-11-06)).
   - **Unsupported at `source.slice`** (complete derivation exists with least admitting grammar slice `required > source.slice`, computed as the maximum across all selected rows and token forms including integer radix): refuses as unsupported carrying whole-stream `required` and the earliest out-of-slice witness in source order (tracked separately so a later increase in `required` preserves the first witness: `Slice0Rules.AdmittedProduction@3` or `Slice0Rules.DecimalLiteral@1`).
   - **Eligible** (`required ≤ source.slice`): passes the located syntax tree to elaboration.
4. **Surface preparation and Core checking.** Surface preparation checks the entry name (`Slice0Rules.EntryName@1`), then visits the body in a single left-to-right pass (earliest binder or RHS violation; immediate `Slice0Rules.ReachableBody@1` on a statement after `return`; `Slice0Rules.Returns@1` at `}` on fallthrough). Core checking inspects declarations in source order, statements left-to-right, then terminator discharge.
5. **Multi-file builds.** With modules, the same precedence applies per file. Import-dependent judgments become available once resolution has the interface it needs, and parallel scheduling does not affect which refusal a file receives.

### Expected freeze outputs

Offsets are 0-based half-open byte ranges `[start, stop)` (1-based `line:col`) in a one-line entry file starting with `fn main() -> u8 { ` (18-byte prefix). Each row applies identically to checked and unchecked routes unless noted.

| Input after the opening brace | Whole-file classification | Expected result |
|---|---|---|
| `return ; @ }` | Invalid (lexically malformed; no slice admits) | Both slices, both routes: `Slice0Rules.Lexed@2` at `@` `[27, 28)` (1:28). *(Lex-passing neighbor `return ; }` → `Slice0Rules.Parsed@1` at `;` `[25, 26)` 1:26.)* |
| `return missing }` | Malformed (no slice admits) | Both slices, both routes: `Slice0Rules.Parsed@1` at `}` `[33, 34)` (1:34). *(Complete neighbor `return missing; }` → `Slice0Rules.LocalBound@1` at `missing` `[25, 32)` 1:26.)* |
| `return 255 + 1 @ }` | Invalid (lexically malformed; no slice admits) | Both slices, both routes: `Slice0Rules.Lexed@2` at `@` `[33, 34)` (1:34); never reaches arithmetic checking or a runtime trap. *(Without `@`: `return 255 + 1 }` → `Slice0Rules.Parsed@1` at `}` `[33, 34)` 1:34. Complete neighbor `return 255 + 1; }`: checked → `Slice0Rules.AdditionFits@1` at `+` `[29, 30)` 1:30; unchecked → compiles and traps at runtime at `+` site 0, exit 134.)* |
| `let Option {} = 1; return 0; }` | Complete wider derivation; least grammar slice 1 | Slice 0 (both routes): `Slice0Rules.AdmittedProduction@3` at `{` `[29, 30)` (1:30). Slice 1 (both routes): passes parsing and reports undeclared struct `Option` at `[22, 28)` (1:23) during surface elaboration. *(Colon neighbor `let Option: u8 = 1; return Option; }` → Slice 0 `Slice0Rules.UnreservedLocal@2` at `Option` `[22, 28)` 1:23. Malformed neighbors: ending after `1` → `Slice0Rules.Parsed@1` at EOF `[35, 35)`; ending with `1 }` → `Slice0Rules.Parsed@1` at `}` `[36, 37)`; bare `let Option {} = 1` → `Slice0Rules.Parsed@1` at `let` `[0, 3)`.)* |
| `return (42); }` | Complete and eligible; least grammar slice 0 | Accepted on both routes (registry, checked driver, unchecked driver; exit 42, empty stdout and stderr). Literal `42` at `[26, 28)`, return statement `[18, 30)`, closing brace `}` at `[31, 32)`. |

<a id="decided-2026-11-27-result-position"></a>
## Decided 2026-11-27 — First slice for function result types

The owner delegated the grammar and ballot decisions on 2026-11-27.

> please talk with agy and codex to decide these things, just tell me at the end what you guys decide. always do what is the best long term play

The owner's follow-up was

> make sure everything is LL1 and very clear and the best long term thing

Claude, Codex and agy agreed. Under revised OD24, `main` returns only `u8` in every slice. Ordinary functions enter at slice 5. A non-`u8` result row therefore starts at the later of slice 5 and the type's first availability. [OD24 revision](#decided-2026-11-02-main) · [Slice schedule](../ROADMAP.md#vertical-slices)

| Type | First local annotation | First function result |
|---|---:|---:|
| `u8` | 0 | 0 |
| Named type (empty struct) | 1 | 5 |
| `i8`, `i16`, `i32`, `i64`, `u16`, `u32`, `u64` | 2 | 5 |
| `bool`, `Unit` | 3 | 5 |
| `char` | 11 | 11 |

Local annotations follow the keyword ballot for primitive types and the first empty struct for named types. Each result alternative uses one distinct keyword or the identifier token as its lookahead. [Keyword ballot](grammar/TOKEN-BALLOT.md#reservation-at-the-pre-slice-2-lock) · [Empty structs](#od65)

<a id="decided-2026-11-27-token-ballot"></a>
## Decided 2026-11-27 — Token ballot closed

The owner delegated the ballot on 2026-11-27.

> please talk with agy and codex to decide these things, just tell me at the end what you guys decide. always do what is the best long term play

The owner's follow-up was

> make sure everything is LL1 and very clear and the best long term thing

Claude, Codex and agy each agreed to all thirteen decisions after two rounds. The ballot is closed. The [slice grammar](grammar/README.md) retains the per-slice production approval procedure.

1. **Q1, primitive types and binders.** Reserve `i8`, `i16`, `i32`, `i64`, `u16`, `u32`, `u64`, `bool`, `Unit` and `char` as keyword tokens like `u8` at the pre-slice-2 lock. The draft groups these additional keywords as `PRIMITIVE`. Non-primitive builtin types such as `Option`, `Result`, `Vec`, `String` and `Heap` remain identifiers. One rule shared by `Slice0Rules.UnreservedLocal` and `Surface0.BinderLegal` refuses builtin type names, `main` and intrinsics as local binders. ISS-0121 is resolved.
2. **Q2, trust and FFI.** Reserve `trusted` and `extern` at the pre-slice-2 lock.
3. **Q3/E4, target-typed numeric intrinsics.** The lossless conversion is `widen`. Every target-typed numeric builtin takes a mandatory leading `type: T` argument. The forms are `widen(type: u32, x)`, `wrapping_add(type: u32, x, y)` and likewise for the other `wrapping_*`, `saturating_*`, `checked_*`, `truncate`, `reinterpret` and `try_convert` operations. The call supplies its target independently of its expected result type.
4. **Bitwise NOT.** Write `~x`. The `!` operator is boolean-only.
5. **Attributes.** All attributes use `#[...]`.
6. **Exact arithmetic.** Write `exact { expr }` for the boundary represented by `CTerm.exact`. Reserve `exact` at the lock. The name `math` stays available for modules.
7. **Wildcard.** The spelling `_` is a reserved identifier token distinct from ordinary identifiers.
8. **Match arms.** Every arm ends in a comma, including the last arm.
9. **Scoped borrow.** Write `borrow [mut] view = place [from lo until hi] { … }`. The binder precedes the place.
10. **Imports.** Write `import a::b::{x, y};`. Imported names remain qualified at use sites, such as `b::x`.
11. **Slice 2 literals.** Allow `_` between digits. Refuse it immediately after a radix prefix. All hexadecimal digits are lowercase. Refuse redundant type suffixes, including `255u8` where `u8` is expected. UTF-8 strings admit `\u{...}` for Unicode scalar values and refuse surrogate code points and `\xHH`. Byte escapes `'\x00'` through `'\xff'` take exactly two lowercase hexadecimal digits.
12. **E1, reservation policy.** Reserve every keyword with a decided construct and spelling at the pre-slice-2 lexer lock. This includes `if`, `else`, `mut`, `true`, `false`, `enum`, `match`, `trait`, `impl`, `defer`, `assert`, `assume`, `with`, `for`, `break`, `continue`, `pub`, `const`, `mod`, `import`, `borrow`, `exact`, `trusted`, `extern` and the primitive type names. Undecided spellings stay unreserved. After the lock, later slices add productions and never token classes.
13. **E2, stable keys.** This revises [C9](#decided-2026-11-08-c9-identities). `KeyConstruct.childScope` returns `[]`. Number each direct child among its earlier same-kind unnamed siblings under its immediate parent. A named child consumes no ordinal. A labelled unnamed child emits `.pinned label` and consumes its kind's ordinal slot. `StableKey` retains its owner and full path. Inserting a construct changes only keys of later same-kind siblings under the same parent. Implementation belongs to the separate C9 branch.

<a id="decided-2026-11-25-freeze-and-grammar"></a>
## Decided 2026-11-25: Phase T freeze, grammar approval, slice scheduling and executable evidence

Status: decided
Source: owner

~~~text
Questions asked by the coordinator on 2026-11-25 (after Codex and agy/Gemini-4-Neon reviewed the first draft; the third question, on backend size-limit diagnostics, was withdrawn because recovered-29-13 and decided-project-diagnostics-2026-11-06 already answer it and diagnostic formatting is delegated under decided-2026-11-22-direction):

1. Meta-tooling freeze. Some meta-tooling is paused "unless a real bug hits main": the review-tool launcher (R-0692), its command permissions (R-0693) and the remaining automated workflow checks (R-0710). Who restarts one? In every option, fixing a bug with its regression test inside existing checks stays allowed, and the approved proof/CI drag cleanup (R-0724) continues.
   a. (Recommended) It stays paused until the owner approves restarting that specific item.
   b. Agents may restart one when a bug on main shows it is needed, scoped to that bug.
   c. Strict freeze until a later decision.

2. Grammar approval. R-0622 says the full written grammar must be approved before any parser; slice 0 went ahead with its own small grammar under the 2026-11-22 direction, and that conflict was never resolved.
   a. (Recommended) Approve slice 0's grammar now (closes the gap); for each later slice, approve its new grammar and spellings before its parser is written, all in one shared grammar; and, without blocking slice 1, the coordinator prepares the combined slices 0–11 grammar so cross-feature LL(1) clashes (generics <T> vs <, struct literals in if heads) show up early, before slice 3, frozen at 0.1; later slices extend it.
   b. Approve the full 0.1 grammar now; slice 1 waits for it.

Owner's answer, verbatim:
1. b 2. a

--- Later on 2026-11-25. Coordinator's message (excerpt, verbatim):
Your approval of slice 0's grammar. Under your answer 2a, this is the only step that needs you. Here is the whole grammar:

program := fn NAME ( ) -> u8 { body }
body    := let NAME : u8 = expr ; body
         | return expr ; body
         | (nothing)
expr    := atom more
more    := + atom more | (nothing)
atom    := INTEGER | NAME | ( expr )

Rules the checker enforces on top of the grammar:
- the function must be `main`;
- a statement after `return` is refused;
- overflow that is known before the program runs is refused.

Forms decided for later slices, like `0x2A`, `let mut` and `if`, get "not supported in slice 0" instead of a syntax error.

If you approve the slice 0 grammar above, say "grammar ok", and I'll record it and start on slice 1.

Owner: "ok go ahead"
Coordinator: did "ok go ahead" also approve the slice 0 grammar I showed? ... Reply "grammar ok" if yes.
Owner, verbatim:
grammar okay yes but review it too always with agy and codex using agy neon if you can

--- Later on 2026-11-25. Coordinator (excerpt): the B0a audit found about three large, six medium and five small pieces left; "Your roadmap starts slice 1 only after all of slice 0 is finished ... My leaning: finish the pieces later slices build on first (the end-to-end theorem shape, certificates, the memory model). Start slice 1's spec and grammar in parallel. Leave `facts`, diagnostics and the like to fill in alongside."
Owner, verbatim:
start slice 1 in parallel
Owner, verbatim (immediately after):
but never do more than two stages in parallel
remember this

--- Later on 2026-11-25. Owner, verbatim: "can we also make sure the binary produces has the proofs so that anybody can check it and see the facts? do you think this makes sense?"
Coordinator: yes in principle; options: embed the full proof (self-contained) vs embed facts + a hash with the full proof shipped alongside; leaned self-contained pending measurement; Codex+agy review to follow.
Owner, verbatim: "i think the hash is better? what do yhou think"
Coordinator: agrees (size; the facts stay embedded; the proof file is bound by hash; reproducible builds regenerate it; one evidence format shared with R-0353); pending the Codex+agy design review.
--- Later on 2026-11-25, after the coordinator presented the slice-1 grammar, three slice-1 questions and the early-print options. Owner, verbatim: "yeah move ahead if the other LLMS tell you yes to everything"
Owner, verbatim (next message): "you odn't need me, jsut speak with them"
Owner 2026-11-25, answering whether "you odn't need me, jsut speak with them" covered all future decisions or only the slice 1 questions: "for anything in slice 0 and 1"
~~~

1. The Phase T freeze remains in effect for R-0692, R-0693 and the remaining R-0710 items.
   A recorded bug that reached `main` may justify restarting a paused item when the bug
   shows the item is needed. Agents may restart the item within the scope of that bug and
   cite its issue record in the restarting branch. Bug fixes with regression tests inside existing checks and the approved R-0724
   proof and CI drag cleanup remain allowed regardless. This supersedes the blanket freeze
   in item 2 of the [November 22 direction](#decided-2026-11-22-direction) and specifies the
   exception in item 5 of the [November 22 roadmap reordering](#decided-2026-11-22-roadmap-reordering).
2. The owner approved the Slice 0 productions shown above, which match `grammar0` in
   [`ConcreteSpec/Spec/Surface0.lean`](../ConcreteSpec/Spec/Surface0.lean), subject to review
   by Codex and agy (Gemini Neon when available). The grammar review is in progress.
   The coordinator gave one incorrect example. Under the [literal decision](#decided-2026-11-08-language-literals),
   hexadecimal digits are lowercase only. `0x2A` is a lexical error and `0x2a` receives the
   `SLICE-0` refusal. The approval covers the productions shown. Each slice’s new productions and spellings
   require approval before its parser is written. For Slices 0 and 1, approval may be given
   under the delegation in item 7. From Slice 2 onward, the owner approves. Each slice extends one
   shared Lean grammar. This supersedes the whole-grammar-before-any-parser requirement in
   the [November 8 written grammar decision](#decided-2026-11-08-written-grammar) and the
   corresponding front-end prerequisite in the [November 8 front-end decision](#decided-2026-11-08-front-end).
   Under [R-0728](../ROADMAP.md#r-0728), the coordinator drafts the combined Slices 0–11
   grammar, flags open spellings and checks it with `ll1` so cross-feature clashes surface
   “before slice 3,” as specified in answer 2a. Slice 1 proceeds on its own
   per-slice approval. The combined surface
   freezes at 0.1 alongside the Core freeze in Slice 11. Later slices extend it.
3. The owner's “start slice 1 in parallel” authorizes Slice 1 (`B1`) to start while Slice 0's
   remaining `B0a` work continues. The [November 6 sequential start requirement](#decided-project-vertical-slices-2026-11-06)
   continues to govern later starts. Each slice must still be fully proven end to end before
   it closes. The [November 22 roadmap reordering](#decided-2026-11-22-roadmap-reordering)
   describes the `B0a`/`B0b` staging.
4. The owner's standing cap is “but never do more than two stages in parallel,” followed by
   “remember this.” How the cap applies to later slices is not decided by this entry.
5. The owner required Codex and agy review of the grammar, with Gemini Neon for agy
   when available. The [standing project review rule](#decided-project-review) also applies.
   [AGENTS.md](../AGENTS.md#review) records the workflow.
6. The owner stated a preference for hash binding after the coordinator offered embedding
   the full proof or embedding facts and a hash with the full proof shipped alongside.
   The coordinator agreed, pending Codex and agy design review. The implementation design
   remains open. [R-0729](../ROADMAP.md#r-0729) tracks this Slice 0 matter, which will be
   settled under item 7 and recorded in a later decision entry before implementation.
7. For Slices 0 and 1, a matter that would otherwise require the owner's approval is decided
   when Claude, Codex and agy all agree. Record the decision with all three verdicts and
   report it to the owner. This delegation applies only to Slices 0 and 1.

The coordinator withdrew the backend size-limit diagnostics question. The
[recovered item 13](#recovered-29-13) and the
[November 6 diagnostics decision](#decided-project-diagnostics-2026-11-06) already answer it.
The [November 22 direction](#decided-2026-11-22-direction) delegates diagnostic formatting.
Implementation is tracked separately on `wip/slice0-exit-codes`.

<a id="decided-2026-11-25-slice1-delegated"></a>
## Decided 2026-11-25: Owner delegation and Slice 1

Status: decided
Source: owner delegation and unanimous agreement of Claude, Codex and agy (Gemini 4 Neon); grammar-difference rulings by Claude and Codex under the [December 3 rule](#decided-2026-12-03-without-agy)

The writer summarizes the Slice 1 grammar and recommendations that the coordinator
presented under answer 2a of the
[November 25 grammar decision](#decided-2026-11-25-freeze-and-grammar). The writer records
the owner’s 2026-11-25 reply as follows.

~~~text
yeah move ahead if the other LLMS tell you yes to everything
you odn't need me, jsut speak with them
~~~

Item 7 of the [November 25 decision](#decided-2026-11-25-freeze-and-grammar) records the
owner's clarification that the delegation covers Slices 0 and 1 and calls for recording
all three verdicts. The presented delta and the verdicts below come from the writer’s
summary in the unreviewed snapshot at `a089cdf24`. The coordinator’s verbatim message
and the raw reviewer replies are absent from the repository.

### Decided

#### 1. Slice 1 grammar

The delegation approves the Slice 1 projection of the shared grammar, including
the rulings below. The per-slice approval requirement supersedes the full-grammar prerequisite
in the [November 8 written grammar decision](#decided-2026-11-08-written-grammar). The writer
summarized the presented productions as follows.

~~~text
  program  := decls fn NAME ( ) -> u8 { body }
  decls    := struct NAME { } decls | (nothing)
  body     := let NAME letTail = expr ; body | return expr ; body | NAME ( ) ; body | (nothing)
  letTail  := : TYPE | { }
  TYPE     := u8 | NAME   (must resolve to a declared struct)
  expr     := atom more
  more     := + atom more | (nothing)
  atom     := INTEGER | NAME nameTail | ( expr ) | move NAME
  nameTail := { } | (nothing)
~~~

`struct` and `move` are keyword terminals. `abort` remains a reserved builtin identifier
that lexes as `NAME`. Shadowing it remains a `CORE-CHECK` refusal under [OD153](#od153)
and the [November 24 builtin clarification](#decided-2026-11-24-builtin-names). In Slice 1 the
`NAME ( ) ;` branch admits only a name resolving to intrinsic `abort`. The branch
generalizes to later statement calls. The decided treatment of `_` follows
[Q8.2](#decided-2026-11-05-core) and [OD62](#od62). The combined grammar keeps
`headExpr` without bare struct literals under [OD16](#od16) and [OD34](#od34) and
gets its own LL(1) check.

#### 2. Reads of named linear locals

Write a read of a named linear local as `move t`,
as in `let u: S = move t;` or `let S {} = move t;`. This reserves `move`.
Destructuring itself consumes its scrutinee, so a fresh value can be destructured directly
with `let S {} = S {};`. Field reads, rvalues and generic cases get their own review when
their slices introduce them. This resolves the [November 9 reopening](#decided-2026-11-09-older-proposals)
of [29-list item 7](#recovered-29-7).

#### 3. Abort statement

Write `abort();` as a standalone statement. This resolves the
[November 9 reopening](#decided-2026-11-09-older-proposals) of [29-list item 8](#recovered-29-8)
and supersedes its earlier `return abort();` spelling.

#### 4. Language-rules version

A project must pin its language-rules version in `Concrete.toml`.
Refuse a missing or unsupported pin. A single-file build without a project file uses and
reports the only supported version. Review the exact TOML keys and schema before implementation.
This extends the [project manifest decision](#decided-project-concrete-toml) and complements
the [runtime and `spec_version` decision](#decided-project-runtime-2026-11-06).

#### 5. Always-aborts fact

Move R-0600 from Slice 1 to Slice 5, functions and calls. This
resolves the [November 9 reopening](#decided-2026-11-09-older-proposals) of
[29-list item 10](#recovered-29-10).

#### 6. Console output

Console output stays in Slice 11 under the
[November 22 roadmap reordering](#decided-2026-11-22-roadmap-reordering).
Any future change to the slice order requires an explicit revision.

#### 7. Execution observation

Drop the proposed runner or launcher display. The trap line
and exit status are the observation under the [runtime decision](#decided-project-runtime-2026-11-06)
and the [CLI decision without a `run` command](#decided-2026-11-08-help).

### Verdicts

In round 1, Codex answered NO on items 1, 2 and 6 and YES on the rest. agy answered NO on
items 1, 6 and 7 and YES on the rest. Both required `abort` to remain a reserved builtin
identifier. Codex required explicit `move` only for reads of named linear locals because
destructuring consumes its scrutinee. The proposed console schedule conflicted with the
November 22 slice order and depended on features from Slices 8 and 9. agy found that the
runner display conflicted with the decision against a `run` command.

The coordinator revised items 1, 2, 6 and 7 to preserve the lexical class of `abort`, limit
the `move` rule to named linear local reads, keep console output in Slice 11 and drop the
runner display. In round 2, Claude recommended all seven resulting items (YES on each),
and the writer summarizes the verdicts from Codex and agy as `ALL-YES` on those seven items.

### Rulings on differences from the summarized grammar delta

Claude and Codex agree on the following rulings under the
[December 3 rule while agy is unavailable](#decided-2026-12-03-without-agy). These rulings
complete approval of the Slice 1 delta.

- **Typed wildcard let.** Keep `LetHead = WILDCARD : @Type`. This production adds the form
  `let _: TYPE = expr;` to the summarized grammar. Q8.2, OD62 and token ballot item 7
  already cover the addition. The ballot lists `let _: u8 = x;` as the decided Slice 1 form.
  [Q8.2](#decided-2026-11-05-core) · [OD62](#od62) · [Token ballot decision](#decided-2026-11-27-token-ballot) · [Ballot example](grammar/TOKEN-BALLOT.md#decided-forms) · [Lean production](../ConcreteSpec/Spec/Surface0.lean#L436) · [Generated table](grammar/slices-0-11.grammar#L36)
- **Wildcard token.** Keep `_` reserved as its own `WILDCARD` token. The writer’s summary
  uses `NAME` for ordinary identifiers and refers to the wildcard rule in prose. The
  November 27 ballot specifies the separate token. [Token ballot decision](#decided-2026-11-27-token-ballot) · [Token spelling](grammar/TOKEN-BALLOT.md#reservation-at-the-pre-slice-2-lock)
- **Declarations and result type.** Accept `Structs` and `ReturnType = u8` as non-semantic
  refactors. Renaming `Structs` to `decls` and inlining `ReturnType` recover the summarized
  program and declaration productions. [Lean productions](../ConcreteSpec/Spec/Surface0.lean#L427) · [Generated table](grammar/slices-0-11.grammar#L25)
- **Named let head.** Accept `LetHead = IDENT @LetTail` as a non-semantic refactor. Inlining
  the named head gives the summarized binding and destructuring forms, with `IDENT` for
  `NAME` and `Type` for `TYPE`. [Lean production](../ConcreteSpec/Spec/Surface0.lean#L435) · [Generated table](grammar/slices-0-11.grammar#L35)
- **Expression productions.** Accept `Product`, `ProductTail` and `SumTail` as non-semantic
  refactors. `SumTail` names the summarized `more` production. With an epsilon-only
  `ProductTail`, each `Product` reduces to the summarized `atom`.
  [Lean expression productions](../ConcreteSpec/Spec/Surface0.lean#L446) · [Lean product productions](../ConcreteSpec/Spec/Surface0.lean#L470) · [Generated table](grammar/slices-0-11.grammar#L39)
- **Head expressions.** `headExpr` belongs to the shared grammar view only and introduces
  no Slice 1 difference. The shared `headAtom` admits a bare identifier and allows a
  parenthesized full expression. [Lean shared productions](../ConcreteSpec/Spec/Surface0.lean#L463) · [Generated Slice 1 section](grammar/slices-0-11.grammar#L24)

<a id="decided-2026-11-23-slice0-and-roadmap-answers"></a>
## Decided 2026-11-23: Slice 0 and roadmap answers

Status: decided
Source: owner

~~~text
Questions as the coordinator asked them on 2026-11-23 (owner chat), in order:
1. Code after a `return` (`fn main() -> u8 { return 1; return 2; }`; the second line can never run; decisions say all written code is checked but not whether never-running code is an error; it currently gets SLICE-0): (a, recommended) refuse it with a checker error ("unreachable code"); (b) allow and check it but it never runs.
2. Old built-in names nobody re-decided (`alloc_array`, `free_array`, `vec_pop`, `byte_at`, `string_length`, ...): (a, recommended) leave them ordinary names for now, each reserved only when a later slice decides its spelling; (b) reserve them all now.
3. Slice 0 used its 5 review rounds with two small findings left (LCB's size limit refuses valid programs even when building with LLVM only; code after return gets SLICE-0): (a, recommended) one extra round to fix both, then the landing train; (b) owner sign-off as is, findings tracked as issues.
4. The enhancements branch (proposal + R-0711..R-0727) is not on main, yet main's decision records cite nine of those IDs: (a, recommended) fix the one `memory(none)` sentence (must also rule out writes), merge main, review, land; (b) remove the dangling references from main.
5. When `concrete extract-lean` comes: the owner's 2026-11-22 direction said Slice 8, the reordered roadmap says Slice 10 (new Slice 8 = modules/const); recommendation Slice 10, with the proof surface.
6. Confirm keeping both backends (LLVM and LCB) in slice 0, since the slice-0 branch already builds both, although the reordered roadmap moved LCB to B0b.
Owner reply, verbatim:
1a 2a 3a 4a 5:10 6 ok
~~~

1. **Language decision.** Slice 0 refuses statements after an unconditional return. The checker
   reports unreachable code.
2. **Language decision.** Every builtin name in the current decisions stays reserved under
   [OD153](#od153) option (a), decided 2026-11-01, including `byte_at` under
   [Q4.6](#decided-2026-11-05-core). Answer 2a applies only to names that exist solely in the
   legacy compiler and appear as builtins in no current decision, including `alloc_array`,
   `free_array`, `realloc_array`, `vec_pop` and the `string_length` variants. These remain
   ordinary identifiers until a later slice re-decides them. See the
   [November 24 clarification](#decided-2026-11-24-builtin-names).
3. **Process exception.** `wip/slice0-pipeline` receives one extra review round (round 6) to
   address the two findings in question 3. The general review cap still applies.
4. Land the enhancements branch after correcting its `memory(none)` sentence to rule out writes
   as well as reads, then merging main and reviewing it on that branch.
5. Plan the `R-0495` safe subset of `concrete extract-lean` at Slice 10 with the proof surface.
   This supersedes the Slice 8 timing in item 4 of the
   [November 22 direction](#decided-2026-11-22-direction). Approval of the safe subset,
   its representation and residual assumptions remains open.
6. The unverified BIR → LCB build already present on the slice-0 branch stays in Slice 0 beside
   LLVM. This revises the LCB build timing in the
   [November 22 roadmap reordering](#decided-2026-11-22-roadmap-reordering).
   The `R-0579` adapter proof, ASan and the differential fuzzer stay in `B0b`.

<a id="decided-2026-11-24-builtin-names"></a>
### Clarified 2026-11-24: builtin names in answer 2a

The coordinator asked the following question in owner chat after review flagged
[OD153](#od153) and [Q4.6](#decided-2026-11-05-core). The question, reply and follow-up
are quoted verbatim.

~~~text
"It's about which names a program isn't allowed to use for its own variables or functions. ... on 2026-11-01 you decided: a program may not use a built-in's name for its own things. ... a. (Recommended) `byte_at` stays reserved because it's still a built-in, and the truly dead names (`alloc_array`, `free_array`, `vec_pop`, `string_length`) become ordinary names. This is what you'd have answered if I'd asked correctly. b. All of them, `byte_at` included, become ordinary names for now. Then a program could define its own `byte_at`, which goes against your 2026-11-01 rule. In practice: with (a), `let byte_at: u8 = 1;` is refused, and `let vec_pop: u8 = 1;` is allowed."
Owner reply, verbatim:
ok so obviouisly a
Owner follow-up, verbatim (same conversation, right after):
i mean reserved words should be what we already have
~~~

<a id="pending-phase-t-real-bug-exception"></a>
**Phase T tooling and the real-bug exception.** Resolved by the
[November 25 decision](#decided-2026-11-25-freeze-and-grammar), answer 1b.

<a id="pending-slice-0-parser-prerequisite"></a>
**Slice 0 parser prerequisite.** Resolved by the
[November 25 decision](#decided-2026-11-25-freeze-and-grammar), answer 2a.

<a id="decided-2026-11-22-direction"></a>
## Decided 2026-11-22: compile slice 0 first

Status: decided

Source: owner

An outside review estimated that since November 11 about nine commits touched `Concrete/`
and about 190 touched spec, scripts or docs. Slice 0 still lacked a complete source-to-native
pipeline. Review rounds went to planted mutant construction, and mechanical defaults waited for
the owner. The coordinator asked about sequencing, review proportionality and tooling, delegated
defaults, and when to bring the reviewer's language ideas to the owner. The reply below is
quoted verbatim from the writer brief.

> Yes to 1, 2, 3, and 4, with a few clarifications:
>
> 1. Slice 0 first: Go straight to compiling real .con files end-to-end (spec just-in-time per slice, not the 50-piece foundation checklist). Also note for Slice 0: drop the LLVM.unprint injectivity plan (it's false for i8/u8 and missing sites), and fix Lex.decodeLoop (termination_by → fuel) so by decide works.
> 2. Proportion rule: Blocking = soundness bug, wrong language semantics, false theorem, or broken build. Arguments over mutant/fixture/test construction, helper factoring, or out-of-slice edge cases are non-blocking notes even inside Proofs/. No new meta-tooling, except I do want to simplify/cut existing proof drag (split Evidence/mutants out of ConcreteSpec, stop pinning internal _proof_N/_simp_N in axioms.golden, allow zero-TCB tactics in ConcreteSpec/Tactics/).
> 3. Boring defaults: Yes for mechanical/representation details (never core semantics), with a veto list. For the 5 starter defaults: yes on bool (1B, 0/1), Unit (0B), char (4B u32), and LF/CRLF line endings—fix the BOM one: do not
> allow BOM at file start; keep refusing BOM (keeping Surface0.lean's existing refusal of raw U+FEFF is fine so we don't churn code).
> 4. Language ideas: Yes, bring them once Slice 0 compiles—except bring the literal rules before Slice 2 locks the lexer, and plan concrete extract-lean for Slice 8 rather than Phase E.
> 5. Open items: Finish arithmetic (no more mutant-style rounds), park F16 ownership until borrows, land minimal source locations (empty spans ok, 1-based line/col), and land review tooling as-is only if already green (zero more
> rounds).

The [roadmap reordering](#decided-2026-11-22-roadmap-reordering) records the foundation
and Core freeze schedule. The [spec-first clarification](#decided-2026-11-22-llm-inference-showcase-and-float-order)
governs the order of specification and implementation within a slice. The
[inventory](../ConcreteSpec/landing/README.md) records landing evidence. ISS-0102 and ISS-0103
track the LLVM and lexer changes. The [November 23 answers](#decided-2026-11-23-slice0-and-roadmap-answers)
settle the backend staging and Lean extraction timing.

The proportion rule supersedes the [November 20 review risk rule](#decided-2026-11-20-tooling-review-risk)
where the earlier rule would admit additional blockers. It applies in `Proofs/`.
The [roadmap reordering](#decided-2026-11-22-roadmap-reordering) records the Phase T pause.
All three proof simplifications are covered by `R-0724` on the enhancements branch,
`wip/roadmap-enhancements-2026-11-22`.

Finish arithmetic without further mutant-style rounds, superseding the affected further rounds
in the [November 21 review allowance](#decided-2026-11-21-extra-review-rounds).
That allowance's three extra ownership review rounds are also superseded.
`wip/spec-f16-own-o3` is parked until borrows are needed. Land minimal source
locations with empty spans allowed and 1-based line and column. On file lookup, the coordinator's
delegated recommendation is to bind to exact file contents, with the file name alone insufficient.
`wip/review-evidence-fix` was not green. The landing train's review leg found that the first v2
review would block landing the tooling itself (`require_v2_tree` in
`scripts/land/train.sh`, around line 244 on that branch). The branch is parked with zero
further rounds. The review tooling on main stays in use.

Bring literal rules to the owner before slice 2 locks the lexer. Bring
field-disjoint borrows, O(1) arena reset and the other language ideas as options after slice 0 compiles.

### Mechanical defaults and owner veto list

Agents may settle mechanical and representation defaults such as sizes, encodings, edge
whitespace and diagnostic formatting. List each default here for owner veto. Core semantics
such as ownership, borrows, authority, traps, allocation and syntax removals remain owner decisions.
This delegation supersedes the [project recording rule](#decided-project-recording) and row P1 of
the [November 5 project decision](#decided-2026-11-05-project) only for mechanical and
representation defaults recorded on this veto list.

| Default | Disposition |
| --- | --- |
| Compiler CLI diagnostic codes | `BACKEND-LIMIT` reports the backend, resource, measured amount and limit. `BACKEND-PROFILE` reports unsupported backend features. `TOOL-FAILURE` reports operational failures. All three use `incomplete (reason)` and exit 2. `USAGE` reports invalid command arguments and exits 3. See the [exit-code decision](#recovered-29-13) and the [diagnostics decision](#decided-project-diagnostics-2026-11-06). |
| `bool` | One byte. False is 0, true is 1, other bytes are invalid. Boolean-to-integer conversion remains open under ISS-0069. |
| `Unit` | Zero bytes, alignment 1. |
| `char` | Four bytes as a `u32` Unicode scalar value, alignment 4. |
| Source line endings | Owner-confirmed LF or CRLF. |
| Raw U+FEFF | Owner-confirmed refusal everywhere, including at file start, as in `Surface0.lean`. |
| Bare CR in line comments | Agent default for owner veto. Retain the existing `Surface0.lean` comment termination rule through slice 0. |

These dispositions supersede the U+FEFF and bare-CR holds in the
[November 8 recovery queue](#decided-2026-11-08-recovery-queue) for slice 0.

The next branch touching each affected file reconciles its stale held-authority text:
`Spec/Surface0.lean`, `Spec/Const.lean`, `Spec/Scalar.lean`, `Spec/Exec.lean`,
`Spec/Hybrid.lean`, `Spec/Memory.lean`, `Proofs/Const.lean`, `Proofs/Exec.lean`,
`Proofs/Hybrid.lean`, `Proofs/Own.lean` and `Proofs/OwnErasure.lean`, all under
`ConcreteSpec/`. Keep unrelated holds in place. ISS-0064 tracks the source disposition,
ISS-0069 tracks the remaining conversion decision and representation reconciliation, and ISS-0076
tracks implementation and evidence for the approved layouts.

<a id="decided-2026-11-22-explicit-policy-clauses"></a>
## Decided 2026-11-22: explicit composable `[policy]` clauses (no opaque `"strict"` mode)

Status: decided
Source: owner

Provenance: owner session `c3e1f8a9-7be6-4542-83c1-3bc288de18e3` (2026-11-22). The owner asked, verbatim:

~~~text
and we could have some type of name like strict policy? what do you think
~~~

The assistant presented two options reasoned from [PHILOSOPHY.md](PHILOSOPHY.md) (Rules 2, 3, 4, 12)
and `R-0606` (no opaque ladder of levels), recommending Option 1:
- **Option 1 (recommended):** Keep `[policy]` in `Concrete.toml` as explicit, composable typed
  clauses mapping 1-to-1 to `concrete facts` fields (such as `no_alloc`, `no_blocking`, `no_ffi`,
  `no_trusted`, `no_assume`, `no_may_not_terminate`, `no_unused_permissions`, `max_stack_bytes`,
  `require_step_bounds` and per-function step/complexity budgets), keeping `predictable` only where
  already decided in `R-0576`, and using `concrete init --strict` solely as a generator that writes
  those explicit lines into `Concrete.toml` rather than an opaque `"strict"` mode word.
- **Option 2:** Two orthogonal named presets (`predictable` and `strict`), always expanded in
  `concrete facts` and never weakenable.

Owner reply, verbatim:

~~~text
ok do 1
~~~

Scope and boundaries: `[policy]` in `Concrete.toml` (`R-0576`, `R-0589`) uses explicit composable
clauses with no opaque `"strict"` policy word; `concrete init --strict` may emit explicit `[policy]`
lines as a starting template, and modules may tighten individual clauses without weakening them.
Exact TOML field spellings remain subject to `R-0589`/`R-0576` schema review.

<a id="decided-2026-11-22-llm-inference-showcase-and-float-order"></a>
## Decided 2026-11-22: local LLM inference showcase, Slice 18/19 float swap, and spec-first per slice

Status: decided
Source: owner

Provenance: owner session `c3e1f8a9-7be6-4542-83c1-3bc288de18e3` (2026-11-22). After discussing
Zig + Metal local LLM inference engines (`nanoattention`), MAP-Elites kernel search, and whether
working on slices before the whole-language freeze is safe, the owner asked what to add to the
roadmap and whether an LLM inference engine should be one of the first things built.

The assistant recommended:
1. Keep Slices 0–11 (0.1) untouched and maintain strict **spec-first per vertical slice** (never
   build Slice N in the compiler ahead of Slice N's own Lean rules in `ConcreteSpec`, while not
   blocking Slice 0 on later slices' foundation specs).
2. **Swap Slice 18 and Slice 19 in Phase D:** move `f32`/`f64` from Slice 19 to **Slice 18** and
   move function values + `R-0601` contracts from Slice 18 to **Slice 19**, leaving Slices 0–17
   (0.1, `Vec`, `HashMap`, RocksDB and earliest `LD`) unchanged.
3. **Adopt a new Phase-D showcase — local LLM inference engine (`concrete-llm`) at Slice 18:**
   Stage 1 pure-Concrete CPU minimal model (`ByteSafe` GGUF/Safetensors parser, `HeapArray` KV
   cache, proved zero-alloc decode loop under `[policy] predictable`, `Network: NONE`); Stage 2
   Concrete + Metal Apple Silicon runtime (`MappedFile` zero-copy weights, Metal FFI via
   `Kept<H>`, linear GPU buffer/command-buffer typestate, layout-verified host/shader struct
   headers, and `concrete facts` proving `Network: NONE`, narrowed read-only `Fs` weights, and 0
   heap allocations per token).
4. **Add three Phase-D/E roadmap tasks:** `R-0725` (read-only `MappedFile` `mmap` grant +
   layout-verified C/Metal shader struct headers, owner-gated), `R-0726` (`f16`/`bf16` storage &
   conversions + explicit fixed-width SIMD vectors, owner-gated), and `R-0727` (Phase-E Verified
   MAP-Elites kernel and LCB schedule superoptimization gated by Lean equivalence / `R-0299`
   translation validation with `concrete facts` as diversity axes).

Owner reply, verbatim:

~~~text
ok add everthing to the roadmap based on what we takd
~~~

Follow-up owner clarification on the spec-first-per-slice rule, verbatim:

~~~text
add this, we need to make sure we don't work on things that don't have a spec
we don't need to do the full spec of the whole language first but we do need to try thigns
and can we add the inference thing
~~~

Follow-up owner reply on enforcing per-function step/complexity budgets in `Concrete.toml` `[policy]`
and `concrete diff` ratchets (keeping cost limits strictly out of Concrete source syntax per the
[scaling and diagnostic-fixes decision](#decided-2026-11-22-scaling-and-diagnostic-fixes)), verbatim:

~~~text
ok concrete.toml should also have the the step thing
~~~

Scope and boundaries: this decision swaps Slice 18 (`f32`/`f64`) ahead of Slice 19 (function values
+ `R-0601`), adopts `concrete-llm` as a Phase-D showcase, establishes the hard **spec-first per
vertical slice** rule (no compiler implementation for constructs lacking their slice's Lean spec,
without waiting for the full-language spec before trying real slices), permits `Concrete.toml`
`[policy]` and `concrete diff` ratchets (`R-0576`, `R-0201`) to enforce per-function step/complexity
budgets from Slice 10 (with no cost annotations in Concrete source syntax), and schedules
`R-0725`–`R-0727` in [ROADMAP.md](../ROADMAP.md). It decides **no** language syntax, float/SIMD
semantics, or grant rules: `R-0725`, `R-0726`, and `R-0608`'s float observation contract all remain
explicitly owner-gated before entering `ConcreteSpec`.

<a id="decided-2026-11-22-roadmap-reordering"></a>
## Decided 2026-11-22: roadmap reordering and just-in-time foundation

Status: decided
Source: owner

Provenance: owner session `3ae15b85-7ff7-4f07-b363-ab6fedc3326a` (2026-11-22). After reviewing
[LANGUAGE_AND_COMPILER_ENHANCEMENTS.md](proposals/LANGUAGE_AND_COMPILER_ENHANCEMENTS.md) and the
scheduled task rows in [ROADMAP.md](../ROADMAP.md), the owner asked, verbatim:

~~~text
also would you change the order of anything in the roadmap?
~~~

The assistant recommended five roadmap ordering changes:

1. **Unblock Slice 0 from the full `A2i → A2c` Core freeze:** build Slices 0–5 on an unfrozen Core,
   pulling `C1–C10` foundation contracts in just-in-time at the slice that exercises them, and
   freeze Core (`A2c`) at **0.1** (after `file-copy` and `grep`) once real programs test the
   interactions.
2. **Split `B0` and move `LP0` after Slice 5:** split `B0` into `B0a` (working spine: lex/parse →
   elaborate → Core → MIR → BIR → LLVM + Lean oracle match + per-lowering proofs + unfrozen `0-dev`
   `concrete facts`) and `B0b` (in parallel with Slices 2–4: unverified LCB, `R-0579` adapter proof,
   ASan, fuzzer); move `LP0` (`R-0572`) from after Slice 1 to after Slice 5 so LCB native codegen is
   proved once on branches, loops, calls, stack frames and the multi-frame trap ABI; defer
   `con-leche`/`nanoda` double-replay (`R-0702`), spec mutation (`R-0699`), two-machine
   reproducible-build diffing (`R-0577`) and freezing the JSON schema (`R-0178`) from per-PR Slice-0
   blockers to nightly / 0.1.
3. **Reorder Phase C (Slices 6–11, formerly 6–18):** keep Slices 0–5, then land structs + enums/`match`
   + `Option`/`Result`/`checked_*` (Slice 6), borrows + arrays + `R-0712` bitmask/modulo/shift rules
   (Slice 7), minimal modules & `const` (Slice 8), generics + traits/`Destroy`/`defer` (Slice 9),
   the proof surface + `R-0495` safe-subset `concrete extract-lean` (once subset approved) + `R-0201`
   `concrete diff` (Slice 10), and authority + console/UTF-8 + files (`Fs`) + `R-0717` `concrete sim`
   (`Fs`/Time/Entropy leg) ending at **0.1 (`file-copy`, `grep`, Core freeze `A2c`, frozen JSON
   schema)** (Slice 11). DWARF (`R-0587`) and the formatter move after 0.1.
4. **Reorder Phase D (Slices 12–21, formerly 19–28):** put allocation (Slice 12), `HeapArray`
   (Slice 13), `Vec`/`String` (Slice 14), `OrderedMap`/`HashMap` (Slice 15), raw pointers/`trusted`
   (Slice 16) and FFI/RocksDB (Slice 17, earliest `LD` / `legacy/` deletion) ahead of function
   values + `R-0601` contracts (Slice 18), followed by floats (Slice 19), clock/network/web server
   (Slice 20) and concurrency (Slice 21).
5. **Pull high-leverage capabilities forward and pause new Phase T meta-tooling:** pull `R-0712`
   (Slice 7), `R-0495` safe subset (Slice 10), `R-0201` `concrete diff` (Slice 10) and `R-0717`
   `concrete sim` `Fs` leg (Slice 11 / 0.1) forward; pause new `Phase T` meta-tooling (`R-0692`,
   `R-0693`, remaining `R-0710` items) unless a real bug hits `main`.

Owner reply, verbatim:

~~~text
yes draft and change it directly and we will merge it
~~~

Scope and boundaries: this decision revises the project's phase gating, slice sequence, gate timing
and Phase T prioritization in [ROADMAP.md](../ROADMAP.md), superseding the earlier pre-Slice-0
freeze/LP0-at-1/Phase-C-and-D ordering records (which remain below as history). All `C1–C10`
foundation contracts and interaction proofs complete in `ConcreteSpec` before Core freezes (`A2c`)
at Slice 11 (separate from later Slice-12/16 compiler and surface increments); Time/clock simulation
belongs to Slice 20 where clock/time lands, so Slice 11 covers `Fs`/Entropy simulation. This
decision decides **no** language syntax or semantic rule: every owner-gated language row (`R-0713`–`R-0716`,
`R-0718`, `R-0495` functional-model subset, `R-0399` concurrency, and all open ODs) remains
explicitly owner-gated. It waives no soundness guarantee; it changes when heavy qualification gates
run (nightly / 0.1 rather than per-PR Slice-0 blockers) while keeping Lean kernel checking active on
every slice.

<a id="decided-2026-11-22-scaling-and-diagnostic-fixes"></a>
## Decided 2026-11-22: compiler scaling and diagnostic fixes

The coordinator reviewed the Zed language repository's README, STATUS and COMPLEXITY
documents and proposed (1) a same-run scaling gate for each compiler stage, to catch
regressions like legacy bug 027's quadratic SSA emission, and (2) refusals that name
their rule and show a concrete correction after the checker accepts the corrected program.

The owner asked, “what were the ideas from zed that we should add”. The coordinator asked,
“should I file items 1 and 2 as roadmap tasks (recommended)”, then refined the recommendation
to “file 1 as a roadmap task, fold the detail from 2 into the diagnostics plan, and drop 3–5”.
The owner answered, “ok 1 and 2”.

[R-0550](../ROADMAP.md#r-0550) owns the pass/fail scaling gate from the slice where each stage
first exists. This decision leaves the [2026-11-07 speed-tracking decision](#decided-2026-11-07-performance)
and its [2026-11-08 update](#decided-2026-11-08-speed-target) in force. Absolute wall time stays
report-only under that policy. [R-0479](../ROADMAP.md#r-0479) owns the corrected-source
suggestions and their acceptance controls, refining the
[2026-11-06 diagnostics decision](#decided-project-diagnostics-2026-11-06).

The proposals to refuse instead of trapping, put cost limits in source, and add units or taint
labels were recommended against and are not adopted.

<a id="decided-2026-11-21-secrets-after-1-0"></a>
## Decided 2026-11-21: secrets after 1.0

Status: decided
Source: owner

The question was whether to remove F26b from the spec and defer `Secret<T>` until after 1.0,
with a fresh specification if it returns, or remove the feature from the language entirely
by reversing the [2026-11-06 information-flow decision](#decided-project-infoflow-2026-11-06).

Owner replies, verbatim and in order:

~~~text
why do we have security i don't care about this now, right?
i would remove it
yes move secret to after 1.0
~~~

The information-flow decision remains a historical record. F26b and the associated
surface, leakage, release of secret information (declassification), constant-time,
noninterference and wiping work move to the
[after-1.0 roadmap](../ROADMAP.md#after-10). Reopening requires a fresh specification.
F26a byte and memory accounting remains in the spec under C7. The crypto examples
continue as ordinary code with functional claims.

The coordinator chose removal of `wip/spec-f26b-security` and `wip/spec-f26-leak`
and kept backups outside the repository. The older `wip/spec-f26-leak` branch combines leakage and
release of secret information (declassification) with an accounting implementation. The separately landed F26a accounting
and its evidence carry the active accounting scope on main.

<a id="decided-2026-11-21-review-sandbox-removal"></a>
## Decided 2026-11-21: review sandbox branch removal

Status: decided
Source: owner

The question was whether to park or continue `wip/review-sandbox`, the reviewer-run
sandboxing branch, after 15 rounds with four findings open. Owner reply, verbatim:

~~~text
regarding it tooling park it or remove it fi it's good to clean as you prefer
~~~

The coordinator chose removal, with a backup outside the repository. Current review
tooling on main remains in service.

Two round-15 findings also apply to main at `88acab3d0`: delta reviews lack a bound
predecessor and verdict and findings notes can be published independently. Both are
recorded in the [issue ledger](../ISSUES.tsv) as ISS-0098 and ISS-0099, respectively.
The other two findings concern patch-digest verification and review-driver locks
introduced on the abandoned branch.

<a id="decided-2026-11-21-extra-review-rounds"></a>
## Decided 2026-11-21: extra review rounds

Status: decided
Source: owner

Owner reply, verbatim:

~~~text
yes move secret to after 1.0, 2 3 more rounds, arithmethci ok 4 more rounds,
~~~

The owner granted three more focused review rounds to the ownership spec piece
(`wip/spec-f16-own-o3`) and four more to the arithmetic switch-over
(`wip/spec-f31-scalar-migration`).

<a id="decided-2026-11-13-lifecycle-refusal"></a>
## Decided 2026-11-13: lifecycle refusal

This answers the lifecycle-signature part of the [November 9 reopening](#decided-2026-11-09-older-proposals).

Assistant recommendation, verbatim. Provenance: session
`e2c54e65-31b5-4145-8101-c2d7b071b97e`, physical transcript line 151131,
2026-11-13T17:21:38.208Z (UTC):

~~~text
Both recommend the same solution: the ledger is allowed to answer **"refused"**, and the spec already does this.

How it works:
1. **The ledger has two answers.** Every time a variable is created, a function starts or ends, or a block closes, the ledger answers either "OK, here is the updated ledger" or "refused".
2. **A refusal stops the run.** It is labelled unsafe. It can never be reported as "finished normally". It is also not a trap and not a recoverable error: it means the program broke the ownership rules, which a real Concrete program can never do.
3. **The checker carries the guarantee.** It must prove that any program it accepts never gets a "refused", at every point: when a function starts, when a result is stored, and when the last block closes. The spec's safety theorem rests on that.
4. **No reasons in the spec.** The spec only says "refused". Error messages for the programmer come from the checker.

Example:
```
let x = make();
borrow x as r { ... }  // something still borrows x
}                      // block closes and frees x
```
Before the fix, the spec said "finished normally". With it, the ledger refuses, the run stops as unsafe, and the checker must have rejected this program in the first place.

Nothing changes in the language you write, and the existing rules stay as they are: destruction is always written by the programmer, closing a block never destroys anything by itself, and a trap during cleanup ends the program.

Do you approve it? If yes, I'll record your answer and start the execution spec, which unblocks about 15 pieces after it.
~~~

Owner reply, verbatim. Provenance: the same session, physical transcript line 151136,
2026-11-13T17:21:41.810Z (UTC):

~~~text
yes approve it
~~~

Decided by that approval:

- The ownership-bookkeeping (lifecycle) step answers either "OK, here is the updated ledger"
  or "refused".
- Refusal stops the run, classified unsafe; it is never normal completion, a program trap,
  or a recoverable error.
- The checker must prove that an accepted program is never refused at every lifecycle site:
  function entry, result binding, and scope exit including the final one.
- The spec carries no refusal reasons; diagnostics come from the checker.
- Unchanged: [explicit consuming destruction](#od60), with the
  [receiver-syntax revision](#decided-2026-11-08-language-revisions);
  [no synthesized destruction at scope exit, only storage teardown](#od69);
  [a trap in a deferred call ends the program and runs no further deferred call](#od68).

**NOT decided:** how refusal at initial function entry is reported versus refusal mid-run;
that a refused response to a primitive request does not roll back an already-performed
external effect (the spec only stops). These are open spec-detail questions raised by the
Codex review for the execution piece to state explicitly, not owner decisions to encode
from this record.

Evidence: `scratchpad/f08/approval.md`, `proposal.md`, `review-codex.md` and
`review-kimi.md` under session `e2c54e65-31b5-4145-8101-c2d7b071b97e`'s scratchpad
(`/tmp/claude-30035/-home-unbalancedparen-projects-concrete2/`). The primary transcript is
`~/.claude/projects/-home-unbalancedparen-projects-concrete2/e2c54e65-31b5-4145-8101-c2d7b071b97e.jsonl`.
The full proposal presents options A–F, history and sources. Codex and Kimi independently
confirmed the defect and agreed with the recommendation, both with changes
(`AGREE-WITH-CHANGES`). agy could not review because of quota.

<a id="waiting-for-the-owner"></a>
## Waiting for the owner

Links only; each item's text lives where it is linked.

1. The [remaining Core freeze obligations at Slice 11](../ROADMAP.md#the-queue).
2. The [spelling round](#decided-2026-11-08-spelling-round).
3. The remaining [SPARK review](proposals/SPARK.md) dispositions.
4. Recover or re-confirm the [unrecorded 2026-11-08 approvals](../ISSUES.tsv) (ISS-0065;
   [language record](#decided-2026-11-08-language)).
5. [Remaining language ideas after Slice 0](../ROADMAP.md#vertical-slices).
6. [Boolean-to-integer conversion](../ISSUES.tsv) (ISS-0069).
7. [Lean extraction subset, representation and assumptions](../ROADMAP.md#the-queue) (R-0495 / R-0574).
8. Answered on 2026-12-10 ([record](#decided-2026-12-10-libc-target)): the final-image checker's first target, whether slice 0 waits for later targets, and slice 0's libc start-up (R-0754).
9. [Who the outside reviewers are, R-0759's rule IDs for budget refusals, and the coordinator's proposals for the ten items](#decided-2026-12-09-top-bar) (R-0756, R-0758, R-0759, R-0760, R-0763, R-0743).

Resolved by the [November 25 decision](#decided-2026-11-25-freeze-and-grammar)

- [Phase T tooling freeze and the real-bug exception](#pending-phase-t-real-bug-exception).
- [Full surface grammar or per-slice grammar for the Slice 0 parser](#pending-slice-0-parser-prerequisite).

A decided proposal moves to `docs/archive/<topic>-<date>/`.

<a id="recent-decisions"></a>
## Recent decisions

Each row records a decision and its reason. A language rule itself is its Lean definition in
[ConcreteSpec/](../ConcreteSpec/), which governs once it lands. Older slice numbers, pre-Slice-0
Core-freeze timing, `B0`/`LP0` staging and upfront JSON schema-freeze notes in the pre-2026-11-22
bullets below are historical; current scheduling is governed by the
[2026-11-22 reordering](#decided-2026-11-22-roadmap-reordering) and
[LLM inference / float-order](#decided-2026-11-22-llm-inference-showcase-and-float-order) records.

- The core statement ([row](#decided-project-core-statement)).
- Proof infrastructure from the first commit ([row](#decided-project-proof-infrastructure)).
- No hidden traps, and termination evidence or a report of the permitted unresolved obligations ([row](#decided-project-no-hidden-traps)).
- The `checked_*`, `#[proof]` and `#[may_not_terminate]` spellings ([row](#decided-project-no-hidden-traps)).
- The per-function facts report and query ([row](#decided-project-facts-report)).
- The predictable policy ([row](#decided-project-predictable-policy)).
- Reproducible builds from slice 0 ([row](#decided-project-reproducible-builds)).
- The spec layout: one library in modules ([row](#decided-project-long-term-2026-11-06)).
- A minimal root ([row](#decided-project-lean-root)).
- The LCB joins slice 0 ([row](#decided-project-proof-infrastructure)).
- Policies and declared assumptions in `Concrete.toml` ([row](#decided-project-concrete-toml)).
- `legacy/` kept until the new compiler implements a full real program such as RocksDB or ethrex ([row](#decided-project-restart)).
- OS-level sandboxing is outside the compiler's scope ([row](#decided-project-os-sandboxing)).
- Diagnostics are checker outputs ([row](#decided-project-diagnostics-2026-11-06)).
- Heap facts and memory policies ([row](#decided-project-memory-2026-11-06)).
- Secrets, noninterference and constant time ([row](#decided-project-infoflow-2026-11-06)).
- The new compiler pipeline ([row](#decided-project-pipeline-2026-11-06)).
- Thin vertical slices and their order ([row](#decided-project-vertical-slices-2026-11-06)).
- What Concrete takes from SPARK ([row](#decided-project-spark-2026-11-06)).
- Trap line, default layout and spec version ([row](#decided-project-runtime-2026-11-06)).
- The slice-0 surface: `concrete build`, `concrete facts`, unsupported-form refusals, leading zeros ([row](#decided-slice0-surface-2026-11-06)).
- The outside readers' model-first ordering ([row](#decided-project-outside-readers)).
- Step bounds: the model at slices 4–5 and proofs at slice 8 ([row](#decided-2026-11-07-step-bounds)).
- All seven showcases and their slices ([row](#decided-2026-11-07-showcases)).
- Concurrency at final slice 28, then ethlambda and the encrypted tunnel ([row](#decided-2026-11-07-final-slices)).
- Struct invariants in source at slice 17 ([revision](#decided-project-spark-2026-11-06)).
- Test runner at slice 8, formatter at 17, LSP later ([row](#decided-2026-11-07-tools)).
- Flagship and compiler speed tracking ([row](#decided-2026-11-07-performance)).
- Stack bounds from slice 0 and randomness from slice 6 ([row](#decided-2026-11-07-stack-randomness)).
- Where the decisions and their work are tracked, with a home and a gate per item ([row](#decided-2026-11-07-tracking)).
- The trusted-base statement, differential fuzzer, sanitizers, binary-size tracking and frozen JSON schema ([row](#decided-2026-11-07-early-evidence)).
- The documentation and tooling cleanup is approved, not performed by that record ([row](#decided-2026-11-07-cleanup)).
- The shared foundation is written and frozen in Lean first, then each slice adds its rules ([row](#decided-2026-11-07-foundation-first)).
- The Lean foundation, contracts C1–C10, and the answers to its sixteen questions ([row](#decided-2026-11-08-foundation)).
- A std-per-slice table in the roadmap; no user-guide chapter per slice for now; the written grammar before the parser; a speed target against C at slice 16 ([row](#decided-2026-11-08-std-table)).
- Capabilities stay as decided, `with(...)` permission sets plus grant values; confirmed, no revision ([row](#decided-2026-11-08-capabilities-kept)).
- Every branch gets an agy review too ([row](#decided-project-review)).
- The November 12 `char` decision ([row](#decided-2026-11-12-char)).
- The source-backed language answers and limits of the surviving evidence ([row](#decided-2026-11-08-language)).
- Eleven plan and process decisions: UBSan dropped, a complete adapter theorem, smaller landing scripts, Claude's quota on the critical path, the front end now, one decisions writer, risk-capped reviews, one clones folder, a later no-libc runtime, a compile-speed budget and the termination wording ([row](#decided-2026-11-08-eleven)).
- Secrets, wiping and F26b deferred after 1.0 ([row](#decided-2026-11-21-secrets-after-1-0)).
- Compiler stage scaling gate (`R-0550`) and checker-validated fix suggestions (`R-0479`) ([row](#decided-2026-11-22-scaling-and-diagnostic-fixes)).
- Roadmap reordering (`B0a`/`B0b` split, `LP0` after Slice 5, incremental `A2i` with `A2c` Core freeze and `R-0178` JSON schema freeze at 0.1 / Slice 11, reordered Phases C & D, nightly heavy meta-gates, paused new Phase T meta-tooling) ([row](#decided-2026-11-22-roadmap-reordering)).
- Local LLM inference showcase (`concrete-llm`), Slice 18/19 float swap, hard spec-first-per-slice rule, and `Concrete.toml` per-function step/complexity budgets ([row](#decided-2026-11-22-llm-inference-showcase-and-float-order)).
- Explicit composable `[policy]` clauses in `Concrete.toml` with no opaque `"strict"` mode word (`concrete init --strict` emits explicit lines as a template) ([row](#decided-2026-11-22-explicit-policy-clauses)).

<a id="rules-a-decision-changed"></a>
## Rules a decision has changed

The chapters were brought into line on 2026-11-03 under the owner's explicit prose-cleanup
revision of the Lean-only source decision. The table records the audit and its disposition; an
undecided dependency remains explicitly linked to the target Core proposal rather than designed here.

| Rules | What the audit found | Governing decision | Disposition |
|---|---|---|---|
| TRUST-9 | `main` receives a root resource, splits it, and resources descend from it. | authority rule 12; revised OD8/38 | Fixed in prose 2026-11-03. |
| TRUST-8/9/10 | Tokens model resources, effects appear as token parameters, and there is no separate effect system. | Authority introduction and rules 1–2, 8, 11 | Fixed in prose 2026-11-03. |
| TRUST-D1/4 | Capabilities include `File`, `Console`, and `Random`. | authority rule 13 | Fixed in prose 2026-11-03. |
| TRUST-4, TYPE-D1 rationale | `Std` expands to all operational capabilities. | authority rule 6 and introduction | Fixed in prose 2026-11-03. |
| Syntax introduction | Capability names are contextual; `ghost` is contextual. | authority rule 13; OD73/81/90; OD50 | Fixed in prose 2026-11-03. |
| MEM-5, OWN-15 tables | `alloc(v)` directly returns an owned heap value. | Allocation decision | Fixed in prose 2026-11-03. Allocator identities, dependency discipline and complete failure contracts remain [undecided: see the target Core proposal](#core-allocator-identities). |
| MEM-5 and resource descriptions | Heap/container types have no allocator identity: `Heap<T>`, `Vec<T>`, `String`. | Allocation decision | Fixed in prose 2026-11-03. Allocator identities, dependency discipline and complete failure contracts remain [undecided: see the target Core proposal](#core-allocator-identities). |
| STMT-2 | OOM is terminal; recovery is a workload-gated backlog item. | Allocation decision | Fixed in prose 2026-11-03. |
| MEM-5/7, TYPE-10, OWN-15 | `free(h)` releases storage and returns its payload; a Copy result can disappear as part of consumption. | OD59; clarified OD140 | Fixed in prose 2026-11-03. Allocator identities, dependency discipline and complete failure contracts remain [undecided: see the target Core proposal](#core-allocator-identities). |
| STMT-7 | `main` takes no parameters until an implementation task lands. | authority rule 12; revised OD38 | Fixed in prose 2026-11-03. |
| STMT-7 | `main` returns `u8` or `Unit`, with `Unit` mapped to zero. | 2026-11-02 main decision | Fixed in prose 2026-11-03. |
| STMT-10 | Tests return `i32`. | Revised OD146 | Fixed in prose 2026-11-03. |
| SCOPE-2 | Types, traits, and modules are categorically “another namespace” and therefore not collisions. | Completed OD43; OD67 | Fixed in prose 2026-11-03. |
| TRAIT-D1 rationale | Impl target lookup includes a sibling submodule’s declarations as an implicit fallback. | Explicit-child decision, completed OD43 | Fixed in prose 2026-11-03. |
| Modules introduction and MOD-7 rationale; accepted examples throughout modules/types/FFI | Inline `mod m { … }` is an available module form. | OD33/61 | Fixed in prose 2026-11-03. |
| MOD-4 | Loads `X.con` or `X/mod.con`. | OD142 | Fixed in prose 2026-11-03. |
| TRUST-6 | Trusted functions, externs, and raw operations require `trusted mod`. | OD61 | Fixed in prose 2026-11-03. |
| PAT-1/6, SYN-4, scope introduction | `if let` and `while let` are supported forms with specified semantics. | OD52 | Fixed in prose 2026-11-03. |
| PAT-5/10/11, OWN-5/15 | Refutable destructuring uses `let … else`; rules explain its fallback and mutability. | OD52/85 | Fixed in prose 2026-11-03. |
| PAT-2/3/4/7/9, TYPE-5, OWN-15 | Guards affect matching, coverage, commitment, and moves. | OD55 | Fixed in prose 2026-11-03. |
| PAT-3/7, OWN-15, REF-9 rationale | Range patterns match integer intervals. | OD56/41 | Fixed in prose 2026-11-03. |
| TYPE-7/11, STMT-4/5, OWN-15;  | Struct update `..base` supplies fields, has evaluation order, and copies fields. | OD53 | Fixed in prose 2026-11-03. |
| TYPE-11/21/24, OWN-D1/15, REF-3/5, MOD-9;  | Newtypes exist, have representation rules, constructors, `.0`, casts, and imports. | OD54/123/155 | Fixed in prose 2026-11-03. |
| REF-D3, SCOPE-D1;  | Borrow blocks bind a region via `in R`. | OD57 | Fixed in prose 2026-11-03. |
| OWN-8 rationale; REF-5/12 rationale | Auto-borrowed receivers are ordinary supported places; elaboration builds implicit receiver borrows. | OD32 | Fixed in prose 2026-11-03. |
| MEM-4 accepted example; OWN-15 heap-field row | `h.f` works directly through `&Heap<S>`/`&mut Heap<S>`. | OD30/36 | Fixed in prose 2026-11-03. Exact heap-array view remains [undecided: see the target Core proposal](#core-heap-array-view). |
| TRUST-13, TRUST-4 exception; accepted example  | Reference-to-pointer conversion is safe and needs neither trust nor `Unsafe`. | OD98 | Fixed in prose 2026-11-03. |
| MEM-9, ARITH-13 | Proven runtime violations are refused only outside trusted/`Unsafe` functions. | OD118 | Fixed in prose 2026-11-03. |
| CON-3 | Contracts read parameters and `result`. | OD143 | Fixed in prose 2026-11-03. |
| STMT-11 and execution prose; OWN-13 rationale | Remaining locals “are destroyed”; storage teardown versus `Destroy` remains open. | OD69 | Fixed in prose 2026-11-03. |
| OWN-17 | Deferred Copy results are implicitly dropped. | OD140; authority rule 9 | Fixed in prose 2026-11-03. |
| OWN-5; catalog | `discard` accepts any Copy value. | OD62 | Fixed in prose 2026-11-03. |
| REF-10 | An exclusive-reference binding may go unused. | OD62 | Fixed in prose 2026-11-03. |
| SYN-1 and introduction | The external EBNF governs acceptance exactly. | OD150/77 | Fixed in prose 2026-11-03. |
| SYN-6 | A char literal is any one character; non-ASCII behavior is left open. | OD137 | Fixed in prose 2026-11-03. Revised 2026-11-12: the earlier char-literal description is superseded ([decision](#decided-2026-11-12-char)). |
| TYPE-6 | Comparisons take numbers only; bool/char support is unresolved. | OD42 | Fixed in prose 2026-11-03. Revised 2026-11-12: OD42’s mixed char/byte example is superseded ([decision](#decided-2026-11-12-char)). |
| TRAIT-6 and introduction; rationale  | Ambiguous bound-method calls are refused and qualification does not exist. | OD6, completed 2026-11-02 by the qualified call `Trait::method(&x, ...)` | Fixed in prose 2026-11-03. |
| PAT-8 and accepted examples; PASS-6; CON-4 | Rules/examples still accept or regulate C-style `for` headers. | OD47/61 | Fixed in prose 2026-11-03. |
| Conformance examples across all 15 rule chapters; e.g. | Unqualified accepted fixtures use removed aliases/forms, wrong `main` results, or unused named bindings. | Alias/main decisions; OD33/52–57/62 and others above | Fixed in prose 2026-11-03. |
| README and overview authority description | Markdown sentences are normative except where semantics later lands; the written directory is the language source. | the Lean-only source decision (ROADMAP) | Fixed in prose 2026-11-03. |


<a id="target-core-proposal"></a>
## Target Core proposal: dependencies (provisionally decided 2026-11-05)

These items were undesigned when the chapters were cleaned up on 2026-11-03. **The owner approved their design provisionally on 2026-11-05** ([the decided rows](#decided-2026-11-05-core): allocator identities Q1, allocation contracts Q1–Q2, the heap-array view Q3, static text Q4, capability inference Q5, unsafe contracts Q3.7–Q3.12, static refusal Q6, grants Q7, semantic objects Q8–Q9). Where a chapter still says **undecided: see the target Core proposal**, read the decided row; the rule is rewritten in Lean at stage A2b and frozen at A2c. The proposal is owned by
[ROADMAP: Questions for the Core session](../ROADMAP.md#questions-for-the-core-session).

- <a id="core-allocator-identities"></a>[Core-session question 1](../ROADMAP.md#questions-for-the-core-session). **Allocator identities and dependencies:** introduction, kind,
  scope, equality, packaging and repeated reset, dependency tracking across calls, containers and
  callbacks, and lifetime-safe release metadata; the allocation decision's conservation and no-live-
  allocation requirements stand, but the discipline expressing them, undecided on 2026-11-03, is provisionally decided by rows Q1.1–Q1.13 ([rows](#decided-2026-11-05-core)).
- <a id="core-allocation-contracts"></a>[Core-session question 1–2](../ROADMAP.md#questions-for-the-core-session). **Allocation contracts:** failure payload shapes and complete
  growth, reserve and multi-allocation transition contracts; applicability of container `Destroy`
  when payload cleanup needs effects beyond `Alloc`, undecided on 2026-11-03, are provisionally decided by rows Q1.8–Q1.12 and Q2.1–Q2.8 ([rows](#decided-2026-11-05-core)).
- <a id="core-heap-array-view"></a>[Core-session question 3](../ROADMAP.md#questions-for-the-core-session). **Heap-array view:** exact bounded view type, operations, lifetime,
  mutability and permitted positions, undecided on 2026-11-03, are provisionally decided by rows Q3.1–Q3.6 and Q4.7 ([rows](#decided-2026-11-05-core)); opening never yields an element reference.
- <a id="core-static-text"></a>[Core-session question 4](../ROADMAP.md#questions-for-the-core-session). **Static text:** literal type, ownership and conversion into
  allocator-branded strings, undecided on 2026-11-03, are provisionally decided by rows Q4.1–Q4.6 ([rows](#decided-2026-11-05-core)); static text requires no allocation.
- <a id="core-grants"></a>[Core-session question 7](../ROADMAP.md#questions-for-the-core-session). **Target grants:** exhaustive schemas, multiplicity, lifecycle and narrowing
  APIs, including the resource backing process services, undecided on 2026-11-03, are provisionally decided by rows Q7.1–Q7.11 ([rows](#decided-2026-11-05-core); process spawning is deferred).
- <a id="core-capability-inference"></a>[Core-session question 5](../ROADMAP.md#questions-for-the-core-session). **Capability inference:** decided 2026-11-05 (row Q5.1/Q5.4): there is
  none; capability arguments are written explicitly at every polymorphic call and checked, so no choice among
  solutions arises. Exact sets and refusal of inconsistent bindings stand.
- <a id="core-unsafe-premises"></a>[Core-session question 3, 9](../ROADMAP.md#questions-for-the-core-session). **Unsafe contracts:** the complete validity, provenance, aliasing
  and foreign-mutation taxonomy and call-only annotation syntax, undecided on 2026-11-03, are provisionally decided by rows Q3.7–Q3.12 and Q9.7 ([rows](#decided-2026-11-05-core)); OD64's confinement
  requirement stands.
- <a id="core-static-refusal"></a>[Core-session question 6](../ROADMAP.md#questions-for-the-core-session). **Static refusal:** the mandatory proof criterion and its relation
  to Core acceptance, undecided on 2026-11-03, are provisionally decided by rows Q6.1–Q6.7 ([rows](#decided-2026-11-05-core)); recorded proven-violation refusals apply in trusted code too.
- <a id="core-semantic-contract"></a>[Core-session question 8–9](../ROADMAP.md#questions-for-the-core-session). **Semantic objects:** exact events, admissible allocation oracles,
  observations, resource relations and theorem endpoint, undecided on 2026-11-03, are provisionally decided by rows Q8.1–Q8.7 and Q9.1–Q9.19 ([rows](#decided-2026-11-05-core)); technical adequacy and
  refinement obligations remain binding.


### Rules awaiting Lean formalization (listed 2026-11-03)

These rules depended on a design that was undecided on 2026-11-03. Their designs were provisionally
decided on 2026-11-05 ([decided rows](#decided-2026-11-05-core)); formalizing them in Lean remains
pending through A2b, and freezing them through A2c. This does not reopen the decisions already
recorded in their sentences.

| rules | reason |
|---|---|
| SYN-5, TYPE-3, OWN-15, REF-5 | [Static-text typing, ownership and borrowing](#core-static-text) |
| TYPE-D1, TYPE-17 | [Ambiguous set-variable inference](#core-capability-inference) |
| TYPE-10, OWN-13 | [Complete conserving failure contracts and container Destroy applicability](#core-allocation-contracts) |
| MEM-5, MEM-7 | [Allocator identity introduction, dependency discipline and release metadata](#core-allocator-identities); MEM-5 also needs [failure payload contracts](#core-allocation-contracts) |
| REF-D3, MEM-4 | [Exact bounded heap-array view](#core-heap-array-view) |
| STMT-7, TRUST-D1, TRUST-9, TRUST-10 | [Target grant schemas, lifecycle and future foreign callback permissions](#core-grants) |
| ARITH-13, MEM-9 | [Mandatory static-proof refusal criterion](#core-static-refusal) |
| TRUST-13, FFI-12 | [Complete unsafe primitive contracts and call-only annotation syntax](#core-unsafe-premises) |


<a id="decided-2026-11-05"></a>
## Owner decisions 2026-11-05: Core design (A2a provisional approval) and project rows

The owner answered every row of the 2026-11-05 decision page, in the terminal. The rows that revise a recorded rule were answered one by one: Q5.1/Q5.4, Q6.4, Q2.8, Q9.15 with P3, Q7.11 and Q4.7. Q3.12, Q9.19, Q7.10, Q1.6, P2, P4, P9, P13, P16 and P17a/b were also answered directly. The remaining Core rows were accepted as recommended, and the remaining project rows were approved on the owner's condition that Claude and Codex agree and that each is the best long-term design (both confirmed; every row carries Codex agreement). The full rows (question, options, reason, recommendation, agreement, revision and notes) are in [core_rows.json](archive/decisions-2026-11-05/core_rows.json) and [other_rows.json](archive/decisions-2026-11-05/other_rows.json); the concrete rules behind them are in [R4_RATIONALE.md](archive/decisions-2026-11-05/R4_RATIONALE.md), and where R4 and a row differ, the row governs.

**The Core rows are a provisional approval (stage A2a).** They bind the design without freezing it. Stage A2b formalizes them in a proposed `ConcreteSpec/Spec.lean` and proves the four design theorems; any row the formalization changes returns to the owner; stage A2i integrates the parts (2026-11-06); the owner freezes Core at A2c (row Q9.19 as revised). Until a rule is written in Lean, the answer below governs over any chapter text that differs.

<a id="decided-2026-11-05-revisions"></a>**Owner-approved revisions of recorded rules** (each also noted at the rule it revises):

- **OD45 and OD87** (rows Q5.1, Q5.4): capability arguments are written explicitly at every polymorphic call and checked against the callee; there is no capability inference and no inference solver. OD46 (type arguments from checked argument types) is unchanged.
- **TYPE-22@1's examples** (row Q6.4): a constant whose initializer provably fails is refused at compile time whether or not it is used (OD118); both examples, `unused-constant-never-runs` and `constant-traps-at-use`, become reject examples. When a constant is evaluated (at each use, never at start) is unchanged. Revised 2026-11-08: the [initializer answer](#decided-2026-11-08-constants) supersedes the claim that evaluation occurs only at use.
- **TRAIT-1@1** (row Q2.8): two impls with equal heads may coexist only when Copy/Destroy disjointness (OD28) makes their domains disjoint, as in `impl<T: Copy> Destroy for Vec<T, A>` beside `impl<T: Destroy> Destroy for Vec<T, A>`. No other coherence or orphan rule changes, and no disjunctive bound syntax is added.
- **The generated-chapter requirement** (rows Q9.15, P3): Lean is the specification, in one main normative file with doc comments and examples; no prose is generated from it. This confirms the [2026-11-04 decision](#decided-project-lean-is-the-spec). The "one main normative file" wording is revised 2026-11-06 by the [long-term changes](#decided-project-long-term-2026-11-06): one authoritative specification library in cohesive modules, with `ConcreteSpec/Spec.lean` as its public import.
- **Authority rules 13, 5 and 7** (row Q7.11): `Console` joins the reserved capability set, for operations on the `StdIn`, `StdOut` and `StdErr` grants; rule 5's operational list and rule 7's primitive table include it. `Device` stays for device grants.
- **The text-only slice of R4 F4.3** (row Q4.7) is replaced before it was recorded: one scoped form opens every view, `borrow [mut] source [from a until b] as view { … } [else { … }]`. Without `else` an invalid range traps, like indexing; with `else` it is handled; a proven invalid range without `else` is refused (OD118). Arrays need `a ≤ b ≤ len`; text also needs UTF-8 scalar boundaries at both byte offsets. The `as` surface is superseded by the [removed-word answer](#decided-2026-11-08-removed-words). The [2026-11-27 ballot, Q9](#decided-2026-11-27-token-ballot) supersedes that spelling with the binder-first form.
- <a id="decided-2026-11-05-q6-2-fields"></a>**Q6.2 and R4 F12, known values through structs** (owner-approved revision, 2026-11-05, made during A2b): known values propagate field by field through immutable struct construction and destructuring. The checker tracks an abstract value for each binding: unknown, a known scalar, or a constructor whose fields carry their own abstract values. Constructing a struct records each field's fact independently; an immutable binding keeps the fact; destructuring hands each field's fact, recursively, to the corresponding immutable binder; an unknown component stays unknown without discarding its known siblings; an ownership transfer keeps the facts for the receiving binding without permitting reuse of the consumed one. Q6.2's exclusions stay (mutable state, branches and paths, user-function calls, calls outside the table, elaborator temporaries). So `let S { a } = S { a: 200 }; a + 100` is refused, in trusted and unreachable code too (OD118 as revised by Q6.4). Before this revision a field bound by destructuring was not known and that program was accepted and trapped. Revised 2026-11-08 by [complementary suffix typing](#decided-2026-11-08-language-literals): the field has no suffix because it has an expected type.
- <a id="decided-2026-11-05-q9-1-reads"></a>**Q9.1, read forms** (owner-confirmed, 2026-11-05): `copy x` is allowed only when `x` has a Copy type and `move x` only when it has a non-Copy (linear) type. Each read has one form; `move` of a Copy value and `copy` of a linear value are both refused.

<a id="decided-2026-11-05-new-rules"></a>**New rules** (P4): duplicate variant names in one enum and duplicate method names in one impl are refused, like duplicate fields (bug 313); the rule gets its ID and diagnostic when it is written in Lean.

<a id="decided-2026-11-05-core"></a>**Core rows** (the answer is the row's recommendation):

- **Q1.1** What is an allocator brand? — Separate erased `Brand` kind.
- **Q1.2** How are fresh brands introduced, including loop resets? — Generative binders; existential loop state.
- **Q1.3** How are packages formed and opened? — Explicit pack; lexical unpack; repackage escapes.
- **Q1.4** How are brands compared and supplied? — Nominal brand equality; explicit brand arguments.
- **Q1.5** How are allocator dependencies tracked across calls? — Structural dependencies; checked interface summaries.
- **Q1.6** Who owns a child allocator’s backing? — Child owns backing; parent brand exposed in type. *Revises or adds: Clarify/extend allocator interface.*
- **Q1.7** Where does release information live? — Stable release state and raw context; no safe references. *Revised 2026-11-08 by the [foundation decision](#foundation-q6): release-context erasure is allowed only with a proof (release statically known, no per-instance information), including owning Text where applicable; no unconditional one-pointer claim.*
- **Q1.8** What if creating allocator state fails? — Fallible allocator construction conserving surviving inputs.
- **Q1.9** What do allocation failures contain? — `AllocFailure<T>` returns rejected `T`; operation-specific recovery.
- **Q1.10** Are capacity and addresses observable? — Observable capacity; explicit raw-address exposure.
- **Q1.11** What does “unchanged” require of allocator state? — Availability predicate plus four laws: progress, unchanged state on failure, release never reduces availability, a concrete success witness.
- **Q1.12** What rolls back around callbacks? — No rollback of callback effects; every element accounted for in a typed result.
- **Q1.13** Can resetting the system allocator return `Allocator<Sys>` again? — Fresh brand after any supported system reset.
- **Q2.1** Are storage release, destruction and resource cleanup separate? — Separate storage release, destruction and resource cleanup.
- **Q2.2** Which containers implement `Destroy`? — Exactly sixteen named Destroy impls: Array (T: Destroy); Heap, HeapArray and Vec (two each: T: Copy; T: Destroy); String (unconditional); Option (T: Destroy); Result (three: T: Destroy/E: Copy, T: Destroy/E: Destroy, T: Copy/E: Destroy); OrderedMap (four: each of K and V Copy or Destroy). HashMap excluded. <a id="q2-2-revision"></a>Revised 2026-11-06 by [information flow](#decided-project-infoflow-2026-11-06): `Secret<T>` is `Copy` only for scalar `T`; secret arrays and heap secrets are linear and their destruction wipes them.

  - **2026-11-06 wiping-on-destroy clause only.**

    Status: replaced\
    Source: owner\
    Replaced by: [2026-11-16 secret wiping answer](#decided-2026-11-16-secret-wiping)

    Only the wiping-on-destroy clause is replaced; the other decisions and historical text remain.

- **Q2.3** In what order are contents destroyed? — Index order 0..len−1, then the backing; OrderedMap in ascending key order, key then value, then the nodes.
- **Q2.4** How does a container of non-`Destroy` resources release its storage? — `drain(v, ctx, f)` with `f: fn(&mut C, T) with(K) -> Step<T, E>`; the only way to empty a container of non-Destroy elements.
- **Q2.5** What happens when drain processing fails? — On Stop, `Drained { at, survivor, rest, err }`; `map_into` returns `Stopped { done, survivor, rest, err }`.
- **Q2.6** Must `destroy` terminate and avoid traps? — Ordinary partial correctness; prove stronger guarantees separately.
- **Q2.7** Does user destruction have special execution semantics? — Ordinary consuming checked `destroy`; at most `Alloc`.
- **Q2.8** How is 'Copy or Destroy' written for container impls? — (a) separate impls for every admitted combination of Copy/Destroy payload bounds, no disjunctive-bound syntax: two each for Heap, HeapArray and Vec, three for Result, four for OrderedMap; coherence may use Copy/Destroy disjointness. *Revises or adds: TRAIT-1@1 (under OD6): equal generic impl heads allowed only when Copy/Destroy disjointness makes their domains disjoint; all other coherence and orphan rules unchanged. Option (b) would also add new bound syntax.*
- **Q3.1** What does opening a heap array produce? — Second-class shared/mutable array views; no element references.
- **Q3.2** How are views passed and lent? — Downward parameters; mutable lending freezes origin.
- **Q3.3** What is a view’s root identity? — Original owner identity plus projection path.
- **Q3.4** Which view accesses conflict? — Existing whole-root conflict rules.
- **Q3.5** What is the index type? — `u64` lengths/indices across profiles; checked target limits.
- **Q3.6** How are nested linear elements traversed without substitutes? — `drain` / `map_into` for consuming traversal; `swap_at(v, i, x) -> T` for in-place replacement.
- **Q3.7** What is the raw-memory model and validity taxonomy? — Blocks with provenance; pointer = (prov: Option<BlockId>, addr: u64); integers carry no provenance; every access needs explicit validity premises. *Generalized 2026-11-08 by the [foundation decision](#foundation-q3): the address is read from a read-only target profile; the existing 64-bit little-endian profile is unchanged, and the provenance rules and the zero-byte exception are preserved.*
- **Q3.8** How do zero-sized elements behave? — Zero-sized slots own their obligations; they occupy no bytes and may share addresses.
- **Q3.9** What do pointer equality and integer round trips mean? — `expose` records the block; `from_exposed` picks in-bounds, then one-past, else no provenance. *Generalized 2026-11-08 by the [foundation decision](#foundation-q3): over the target profile's address spaces; the reconstruction policy is unchanged.*
- **Q3.10** What happens when address space runs out? — A collision means overlapping occupied bytes; address exhaustion is part of Avail. *Generalized 2026-11-08 by the [foundation decision](#foundation-q3): the existing profile keeps the `base + size ≤ 2^64−1` one-past bound; any generalized profile needs an analogous checked bound.*
- **Q3.11** How are typed values related to raw bytes? — Structured values and raw store joined by `Rep`.
- <a id="core-q3-12"></a>**Q3.12** How are extern pointer parameters marked, and how does C keep memory past the call? — (a) `kept` parameter marker; `Kept<H>` receipt ended only by the paired extern. *Revises or adds: New design + spelling: owner decision.*
- **Q4.1** What is a literal’s type? — Copy `StaticStr`; explicit fallible dynamic conversion.
- **Q4.2** Which encoding and NUL policy apply? — UTF-8 including embedded NUL.
- **Q4.3** What do length and comparison mean? — Byte length; content equality; lexicographic byte order.
- **Q4.4** Are literal addresses observable and literals mergeable? — Content semantics; pooling allowed; no safe address identity.
- **Q4.5** What is the FFI representation? — Explicit pointer/byte-length FFI adapter.
- **Q4.6** What are dynamic string views? — Byte offsets; `byte_at` traps out of range; subviews only through the scoped borrow form of Q4.7 (`borrow t from a until b as s { … } [else { … }]`). *Revised 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): byte_at needs evidence of an in-range offset.* Revised 2026-11-08: the [removed-word answer](#decided-2026-11-08-removed-words) removes `as` from the scoped borrow form. The [2026-11-27 ballot, Q9](#decided-2026-11-27-token-ballot) supersedes that spelling with the binder-first form.
- **Q4.7** How are scoped views and range subviews introduced? — (a) borrow [mut] source [from a until b] as view { … } [else { … }]; no else = trap (like indexing); proven invalid range without else refused (OD118). *Revises or adds: Replaces R4 F4.3 text-only mandatory-else form; extends Q3.1/Q3.2 with subview formation; preserves OD36/OD118.* *Revised 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): the form without `else` needs evidence of a valid range; a provably out-of-range view index is covered by the same rule.* The `as` surface is superseded by the [removed-word answer](#decided-2026-11-08-removed-words). The [2026-11-27 ballot, Q9](#decided-2026-11-27-token-ballot) supersedes that spelling with the binder-first form.
- **Q5.1** Should capability arguments ever be inferred? — Explicit capability arguments on every polymorphic call. *Revises or adds: OD45, OD87.*
- **Q5.2** May explicit arguments contain the caller’s capability variables? — Explicit symbolic capability expressions and union.
- **Q5.3** What is capability-set equality and normal form? — Canonical semantic equality; refuse repeated names.
- **Q5.4** Is a capability inference solver still normative? — Explicit substitution checking; no inference solver. *Revises or adds: OD45, OD87.*
- **Q6.1** What determines mandatory static refusal? — Fixed Lean-defined local refusal rules. *Revised 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): static refusal widens from proven violations to unproven safety.*
- **Q6.2** Is local constant propagation mandatory? — Fixed table of statically known values: literals, immutable lets, module constants, checked ops, six named wrapping/saturating ops, lossless `as`. *Revised 2026-11-05: facts propagate field by field through immutable struct construction and destructuring ([revision](#decided-2026-11-05-q6-2-fields)).* *Revised 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): known values remain facts; refusal widens to unproven safety.* Revised 2026-11-08: the [removed-word answer](#decided-2026-11-08-removed-words) removes the `as` conversion surface. [Q3 of the 2026-11-27 token ballot](#decided-2026-11-27-token-ballot) names the lossless conversion `widen`.
- **Q6.3** Are violations rechecked after generic substitution? — Parametric checking plus substitution-time rechecking.
- **Q6.4** Does unreachable code receive static refusal checks? — Check all written code, including generic bodies. *Revises or adds: REVISES TYPE-22@1 examples.* Revised 2026-11-08: the [initializer answer](#decided-2026-11-08-constants) adds mandatory evaluation for every initializer; checking all written code remains required.
- **Q6.5** How do short-circuit operators interact with refusal? — Check both short-circuit operands; execute conditionally.
- **Q6.6** What happens when constant evaluation fails? — Separate invalid and unknown; no evaluator-resource failure. Revised 2026-11-08: the [initializer answer](#decided-2026-11-08-constants) replaces the no-resource-failure claim with refusal on exhausted fuel.
- **Q6.7** What distinguishes traps, unsafe stuckness and exhaustion? — Separate traps, unsafe stuckness, OOM and fuel exhaustion.
- **Q7.1** How are target grant schemas and multiplicities specified? — One target, linux-x86_64-hosted (Linux ≥ 5.6), with a fixed grant table; main asks for grants as parameters. *Revised 2026-11-08 by the [foundation decision](#foundation-q16): the grant table is a lawful extensible registry rather than a permanently closed one.*
- **Q7.2** How do narrowing, acquisition and splitting relate? — Narrowing consumes and intersects rights; children are acquired from a grant that stays.
- **Q7.3** What are close and close-error contracts? — close always consumes; failure is a Copy error holding no handle; listen failure returns its grant.
- **Q7.4** How does process inheritance work? — Deferred: this target offers no process spawning.
- **Q7.5** Which environment does a program observe? — Scoped immutable launch environment snapshot.
- **Q7.6** What does a clock grant specify? — Explicit clock identity, kind, resolution and guarantees.
- **Q7.7** What are network scopes? — Connect and listen grants with numeric scopes; a separate Resolver grant with explicit server, transport, suffixes and record types.
- **Q7.8** Is grant policy enforced statically or dynamically? — Static authority checks plus atomic dynamic scope checks.
- **Q7.9** How are blocking, terminal actions and delivery observed? — Split request/response events; logical terminal observations.
- **Q7.10** Do you approve the linux-x86_64-hosted grant table? — Approve R4 F6's complete grant table below as part of this row: every launch configuration, operation signature, permission, narrowing rule and ending contract. Standard-stream operations require Console (Q7.11), not Device; where the R4 F6 table says with(Device) for StdIn/StdOut/StdErr, read with(Console). A missing configured grant refuses startup with exit 125; a trap exits 134. *Revises or adds: New target contract: owner decision.* *Extended 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): the stack target contract (adequate stack excludes exhaustion, launch refusal 125 when the reservation is smaller than the bound; then a defined outcome for inadequate stack) is a future target-contract obligation, not a current guarantee.* *Revised 2026-11-08 by the [foundation decision](#foundation-q16): the grant table is a lawful extensible registry; the existing grant contracts are preserved, an unknown operation is refused, and the Entropy grant's shape waits for slice 6 ([question 14](#foundation-q14)).*
- **Q7.11** Which permission do the standard streams use? — Add a Console capability for StdIn/StdOut/StdErr operations; keep Device for device grants. *Revises or adds: Authority rule 13 (adds Console); rules 5 and 7 lists include it.*
- **Q8.1** What is the first proof endpoint? — Proved source→BIR; qualified native; conditional image claim.
- **Q8.2** What exact source subset is admitted? — A1 minimal `u8`/linear-struct component subset. <a id="q8-2-revision"></a>Confirmed 2026-11-06 by [vertical slices](#decided-project-vertical-slices-2026-11-06): this is slice 1; its defined trap is an explicit `abort()`, with the refused `200 + 56` as its known-violation control; integers are complete at slice 2.
- **Q8.3** What establishes frontend correspondence? — Independent byte-to-Core correspondence judgments.
- **Q8.4** Does the first artifact qualify as a complete executable? — Component plus bound launcher first.
- **Q8.5** What launcher ABI and observations are fixed? — Pinned launcher ABI, inputs, startup and trap mapping. *Extended 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): the stack target contract (adequate stack excludes exhaustion, launch refusal 125 when the reservation is smaller than the bound; then a defined outcome for inadequate stack) is a future target-contract obligation, not a current guarantee.*
- **Q8.6** What artifacts does the claim bind? — Bind complete retained dependency and image closure.
- **Q8.7** What prevents vacuous correctness? — Coverage, realizable witnesses and rejection controls; a spec where every allocation fails fails qualification.
- **Q9.1** What is Core’s expression and binding form? — ANF; fresh identities; explicit moves/copies; separate places. *Confirmed 2026-11-05: `copy` only for Copy types, `move` only for non-Copy types ([read forms](#decided-2026-11-05-q9-1-reads)).*
- **Q9.2** What types and declaration identities must Core represent? — Kinded nominal inventory; ordinary owning container definitions.
- **Q9.3** What is the single loop form? — Core `while L { C } do { B }`: C is a condition region re-run every iteration; the counted loop advances its counter before the body.
- **Q9.4** How are data, matching and exits represented? — Flat data/matches; structured exits; checked stores.
- **Q9.5** Are heap opening and borrowing separate user mechanisms? — One surface borrow; distinct typed Core cases.
- **Q9.6** Which operations are primitives rather than ordinary definitions? — Irreducible primitives; checked destructor bodies.
- **Q9.7** How are primitive calls specified? — One exhaustive typed primitive-contract inventory. *Revised 2026-11-08 by the [foundation decision](#foundation-q16): lawful registry instances rather than a permanently closed inventory; exhaustive coverage of the selected registry; an unknown operation is refused.*
- <a id="core-q9-8"></a>**Q9.8** Does `defer` survive in Core? — Nested deferred scopes; late reads; reverse cleanup.
- **Q9.9** What is evaluator state and execution style? — Total clock-indexed evaluator; explicit instrumented state.
- **Q9.10** How are ownership instrumentation and erasure organized? — Ghost ownership instrumentation with proved erasure.
- **Q9.11** What do contracts mean and when are they checked? — Erased logical contracts; ensures sees result and surviving parameters after cleanup; no snapshot construct. *Revised 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): a claim used for safety admission needs closed evidence.*
- **Q9.12** What evidence crosses declaration/module interfaces? — Checked semantic interfaces with reviewable declarations.
- **Q9.13** Are judgments independent of the checker and elaborator? — Independent judgments; checker/elaborator correspondence.
- **Q9.14** What must pass before Core freezes? — Provisional approval, then four kernel-checked theorems against a proposed Spec.lean, then freeze. Revised 2026-11-06 by the [long-term changes](#decided-project-long-term-2026-11-06): the integration stage A2i (interaction proofs, semantic contract, modular layout, owner view, outside-reader pass) also passes before the freeze.
- **Q9.15** Where do normative definitions and documentation live? — One main normative Lean file with doc comments. *Revises or adds: Generated-chapter requirement (philosophy rule 6 / earlier roadmap commitment): replaced by one normative Lean file with doc comments and examples, a browsable rendering of that Lean, and coverage-gated retirement of prose chapters; your decision of 2026-11-04.*
- **Q9.16** What Lean dependencies may the specification use? — Core Lean; supporting Batteries; owner exceptions for Mathlib.
- **Q9.17** May spec proofs use `native_decide`? — Kernel-only authoritative spec/A2 proofs.
- **Q9.18** How is the old compiler retained? — Frozen isolated `legacy/`; no normative fallback.
- **Q9.19** How do approval, formalization and Core freeze relate? — A2a → A2b → A2c; Spec.lean headed PROPOSED until freeze; R-0560 depends on the freeze. *Revises or adds: Process: owner decision.* Revised 2026-11-06 by the [long-term changes](#decided-project-long-term-2026-11-06): integration (A2i) comes between A2b and the A2c freeze, and the modular layout (R-0560) precedes the freeze.

<a id="decided-2026-11-05-project"></a>**Project rows:**

- **P1** Where agent discretion ends — Claude and Codex reason every question from the philosophy and recommend; they never pick a language answer through code, fixtures, diagnostics or docs. 'Important' = anything that revises a decided rule, changes observable language meaning you have not ruled on, or that you reserved. Every important decision comes to you.
- **P2** Priority order when principles conflict — Soundness and provability > transparency (with auditability, honest trust boundaries and compiler-owned identity) > one authoritative definition (checked derived views allowed) > explicitness at the use site > brevity. The philosophy guides open choices and never silently reopens decided rules.
- **P3** Lean is the spec: confirm the amendment — Lean is the specification: confirmed together with Q9.15 (revision below).
- **P4** Duplicate enum variants or methods (bug 313) — Refuse duplicate variant names in one enum and duplicate method names in one impl, with a new rule and diagnostic, the same as duplicate fields.
- **P5** legacy/ is a byte-frozen snapshot, never patched or run — legacy/ is main's tree at the move commit, byte-frozen. A root check compares its tree hash, allowing only deletions a satisfied RETENTION.tsv entry authorizes. No legacy gate ever runs. The oracle is the tag-built artifact (P13), not the legacy/ copy.
- **P6** Retention manifest gates deleting legacy/ — RETENTION.tsv at the root gives every legacy asset (corpus, regressions, examples, std, bug ledger, site, docs, research) a destination and deletion criterion. Revised 2026-11-06 ([restart row](#decided-project-restart)): nothing is deleted at B3; legacy/, the old pipeline included, is deleted way later (LD: once the new compiler implements a full real program such as RocksDB, ethrex or similar), when RETENTION.tsv has no live entry, a final ideas sweep has dispositioned every idea and the owner explicitly approves.
- **P7** Prove the new landing path before moving — T0: land beside the old tree the new root CI, required-checks.txt (enforced by train watch and land), RETENTION.tsv, the task disposition table, ORACLE.lock with the oracle artifact, and ISSUES.tsv. T1: rehearse the move on a throwaway branch: fresh clone, build, hook, exact-SHA CI, train --dry-run land; a broken build, a failing gate and a missing required check must each be refused. T2: the move in one train.
- **P8** Server services under scripts/ — Keep only landing services: train, review, hook, landing bot. The status page, work queue, fuzz farm, perf tracking and nightly campaign all stop and are recorded as archived in RETENTION.tsv; each returns only with a roadmap task.
- **P9** Website during the transition — The website goes down at the move and is redone from scratch with the new compiler; no frozen playground is served. Unpublishing the live site is an outward action whose moment the owner confirms.
- **P10** What 'closed' means for old-compiler bugs — Old-compiler defects become 'retired with the old implementation', never 'fixed'. Each keeps its reproducer, ruling and structural class; 106 reproducers feed the oracle comparisons. Bugs the frozen browser compiler still shows stay visible while the site serves it.
- **P11** Std bugs and rulings are carried — Add a 'std' class: 12 std bugs move with std as contracts plus regressions. The 112 language rulings (26 still open) keep their ruling and become conformance examples.
- **P12** Issue record from day one — From day one, ISSUES.tsv at the root: id, date, area (spec|proof|compiler|launcher|ci|migration), evidence, owner, severity, closure condition, status, with a small root check. Spec, proof, launcher, CI and migration defects go there. The full bug ledger and tool return with slice 1.
- **P13** concrete-ci-2 as the only CI host — CI runs on concrete-ci-2 (self-hosted) and on GitHub-hosted runners as a regular second pool, not only a fallback. Jobs that need ci-2 caches run there; the oracle is fetched as a release asset verified by digest; a check neither pool can run is incomplete and blocks landing. Self-hosted runners never run pull_request jobs.
- **P14** ci-3 handover: an exception to the archive requirement — Done by the owner on 2026-11-04: concrete-ci-3 was handed to stabileo; its fuzz corpus, perf history and leanprof data were not copied (an exception to the archive requirement).
- **P15** New roadmap: retiring obligations — Accept the new single-file ROADMAP.md (wip/new-roadmap, reconciled: prepare → rehearse → move, assurance wording per Q8.1, Phase E per P18, decides nothing itself): 79 tasks kept as rows, 345 folded into area tasks with their obligations, 109 deferred with triggers, 7 retired, 15 done.
- **P16** Status changes in the refusal list — Accept the new statuses in PHILOSOPHY.md. Now Permanent: operator overloading (OD26), capability hiding (authority rule 5), derived equality, mutable global state (OD8), umbrella capabilities and aliases, old/quantifiers in contracts (OD117), lexical shadowing (OD67), and ghost code that affects execution. Ghost code itself is admitted as decided (OD81). Foreign function values reopen when typed extern fn types are admitted (OD4); concurrency reopens on R-0399's trigger.
- **P17a** Default arguments — Default arguments: a Permanent refusal, reopened only by a new decision from you. They conflict with visible arguments.
- **P17b** Compile-time evaluation and broad #[cfg] — comptime and broad #[cfg]: keep evidence-based reopening, only with a workload, a proof story, phase separation and an audit report, and only by a new decision from you.
- **P18** Phase E: contracts and termination within OD115–OD117 — Phase E: no source old, quantifier, implication or snapshot construct (OD117); entry/exit and frame properties are Lean theorems (a source frame clause would be a new decision for you); spec functions have a body and are total (OD115); ordinary functions have no total category (OD116) and get per-function termination theorems where wanted. R-0524 becomes 'Frame and entry/exit theorems in Lean, no old'; R-0526 stays 'checked totality of spec functions'.
- **P19** Mutation testing for the new compiler — Retire the old mutation-harness defect work (R-0518). The new compiler gets its own mutation harness under R-0498, not a port of the old one.
- **P20** One home for binding decisions — Move the still-binding roadmap decisions (new compiler, retention contract, authority, allocation, Lean as the spec) into docs/decisions.md beside your language answers. The dated log becomes history; ROADMAP.md links to decisions.md and restates nothing.
- **P21** Retention records outlive legacy/ — RETENTION.tsv, ISSUES.tsv, required-checks.txt, scripts/oracle/ and docs/archive/roadmap-2026-11/ (with task_disposition.tsv) are part of the day-one root, outside legacy/, so they survive deleting it. *Revised 2026-11-06 (owner, verbatim: "do the whole movement"): of docs/archive/roadmap-2026-11/, the files that are decision sources or disposition records stay at the root (task_disposition.tsv, the decision log ROADMAP_DECISIONS.md, the task register ROADMAP_TASKS.md, ROADMAP_RECONCILIATION.md, ROADMAP_RESTRUCTURE.md with its table, and the archive README); the old control plane ROADMAP.md, ROADMAP_BACKLOG.md, ROADMAP_DIRECTION.md and WORK_QUEUE.md were duplicates of their frozen legacy/ copies apart from the move's mechanical rewrites, and nothing cites them as a decision source, so their root copies were removed and links point at the legacy/ copies, which stay until the legacy deletion point. The other docs/archive/ records (the site takedown record, the old bug ledger's disposition, the landing audit and the dated decision archives) stay at the root.*
- **P22** The work-queue dispatcher — Stop the dispatcher for the lean start. Agents are started by hand from the roadmap; bring the dispatcher back only when there is enough parallel work to need it.
- **P23** Precedence between decisions, rows and drafts — Recorded decisions govern. An accepted row supersedes a recorded rule only through an explicitly identified, owner-approved revision (Q5.1/Q5.4 for OD45/OD87, Q6.4 for TYPE-22, Q2.8 for TRAIT-1, Q9.15/P3 for generated chapters). R4's replacements govern conflicting draft recommendations. Before your acceptance is recorded, every passage R4 F18 lists is reconciled (capability inference, generated chapters, roadmap authority, assurance wording, restart order and retention, Phase E, freeze dependencies, superseded Core recommendations), and historical conflicting text is marked superseded.

<a id="decided-project"></a>
## Project and architecture decisions

These are the binding project and architecture decisions, moved here from the archived roadmap
decision log (decision row P20, 2026-11-05) so that language and project decisions have one home.
Each entry summarizes the decision and links its verbatim record in the
[2026-11 archive](archive/roadmap-2026-11/ROADMAP_DECISIONS.md), which stays as history; where an
entry and its archived record differ, the entry and its revision notes govern. The roadmap,
the philosophy and AGENTS.md cite these entries and restate none of them.

- <a id="decided-project-recording"></a>**Recording rule** (owner, 2026-11-02; extended 2026-11-05).
  The owner decides every language question and every important project question. Claude and Codex
  reason from the philosophy and recommend; neither chooses an answer through code, fixtures,
  diagnostics or documents (row P1). Where Claude and Codex agree that an answer is the best
  long-term decision, it is recorded as decided when the owner has given that rule for the question
  ("anything where you and codex agree that is the best decision, record the solution", 2026-11-02;
  the remaining rows of 2026-11-05 under the same condition). Every answer is written here with its
  date ([record](archive/roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-02--owner-recording-rule)).
- <a id="decided-project-precedence"></a>**Precedence** (row P23, 2026-11-05). Recorded decisions
  govern. A decided row supersedes a recorded rule only through a revision the owner approved and
  that is marked as such ([the 2026-11-05 revisions](#decided-2026-11-05-revisions)). Drafts such as
  the Core proposal and the R4 rationale are background.
- <a id="decided-project-priority"></a>**Priority when principles conflict** (row P2, 2026-11-05).
  Soundness and provability first; then transparency, with artifact-backed auditability, honest
  trust boundaries and compiler-owned identity; then one authoritative definition (checked derived
  views allowed); then explicitness at the use site; brevity last. The order guides open questions
  and never reopens a decided rule. Most code is expected to be written by language models, so the
  language is optimized for checking and reading, never for writing effort.
- <a id="decided-project-spec-first"></a>**Specification first** (owner, 2026-10-30). The spec is
  complete when it is the one normative, simple and checkable statement of the language: owner
  decisions recorded, every normative statement absorbed and audited, removals applied, one shape per
  rule, every language refusal mapped to a rule, a conformance suite, the code matching the spec,
  and the outside-reader test passed. The criteria are read through the Lean-is-the-specification
  entry below ([record](archive/roadmap-2026-11/ROADMAP_DECISIONS.md#2026-10-30--specification-first)).
- <a id="decided-project-docs-follow"></a>**Documentation follows the spec** (owner, 2026-10-30).
  Every other document cites the specification and loses any statement it contradicts; no document
  restates a rule the spec owns or describes a removed feature as current
  ([record](archive/roadmap-2026-11/ROADMAP_DECISIONS.md#2026-10-30--documentation-follows-the-spec)).
- <a id="decided-project-lean-is-the-spec"></a>**Lean is the specification** (owner, 2026-11-01,
  revised 2026-11-04, confirmed 2026-11-05 by rows Q9.15 and P3). The normative language is Lean:
  each rule is a readable definition with its rule ID, a plain-words doc comment and its conformance
  examples, in one main normative file (`ConcreteSpec/Spec.lean`; revised 2026-11-06 by the
  [long-term changes](#decided-project-long-term-2026-11-06) to one authoritative library in cohesive
  modules with `Spec.lean` as its public import); proofs and tooling import it. No
  prose is generated from Lean; the 2026-11-01 requirement to generate `SPEC.md` and the chapters is
  superseded. Derived machine views (rule registry, IDs, manifests) keep a staleness gate. Prose
  chapters retire slice by slice, each only after a browsable rendering of the Lean rules and a
  rule-by-rule coverage report show its rules in Lean. The user guide is non-normative. Core is a
  small Lean language and every surface feature is defined by its lowering into Core
  ([2026-11-01](archive/roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-01--lean-as-the-only-source),
  [2026-11-04](archive/roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-04--lean-is-the-specification)).
- <a id="decided-project-new-compiler"></a>**A new compiler from the Lean spec** (owner, 2026-11-01;
  architecture approved 2026-11-02). The old compiler is not migrated; it is frozen at the tag
  `legacy-compiler-final` and retired. `ConcreteSpec` imports nothing from any compiler and holds
  the grammar as data with its LL(1) check, Core with identities, the statics as inductive judgments
  (the only normative form) with a checker proved to correspond, the one elaborator, the
  clock-indexed evaluator (the reference interpreter) and the conformance examples. The new compiler
  imports it and builds a proved lowering chain below Core; slice 1 gets a BIR → LLVM printer
  labelled unverified, and the Lean Compiler Backend follows. Revised 2026-11-05 by
  [proof infrastructure](#decided-project-proof-infrastructure): slice 0 gets the first BIR → LLVM
  printer and slice 1 extends the same path. Revised again 2026-11-06 (same row, *Backend order*):
  the Lean Compiler Backend joins slice 0 as a second unverified backend. Std, examples and tests migrate to the
  decided language; the old pipeline is deleted after slice 1
  ([record](archive/roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-01-and-2026-11-02--new-compiler-and-retention-contract)).
  The record's "the browser compiler keeps running from the tag" is revised by row P9 below.
- <a id="decided-project-restart"></a>**The restart and the `legacy/` folder** (owner, 2026-11-04;
  details rows P5–P8, P21, P22, 2026-11-05). Everything old moves under `legacy/` on main in one
  train. `legacy/` is a byte-frozen snapshot of main's tree at the move commit, never patched and
  never run; one root check refuses any change under it except a deletion its retention row allows,
  and no legacy gate runs (P5). Every legacy asset has a row in the root `RETENTION.tsv` with a
  destination and deletion condition (P6). Revised 2026-11-06 by the owner ("i would delete legacy way later, we want to check it to see if
  we fogot any idea right?"): `legacy/` is kept much longer, as the reference for ideas the new
  design may have forgotten, and nothing is deleted after slice 1 (B3 keeps only the totality audit
  and the retirement of legacy defects). `legacy/`, the old pipeline included, is deleted way later,
  only after the ideas sweeps of `legacy/` (for the areas of phases C, D and E, each at the latest
  at that phase's start and possibly earlier, R-0591, R-0597, R-0598, and a final sweep that
  dispositions every idea as carried, planned, deferred or dropped on purpose), once every
  `RETENTION.tsv` row is resolved and with the owner's explicit approval at the time (LD, R-0590).
  The deletion point (owner, 2026-11-06: "i would delete legacy when we can implement a full program like rocksdb or ethrex or similar"): once the new compiler implements a full real program of that size, such as RocksDB, ethrex or similar; in the slice plan the earliest is the RocksDB
  acceptance program after slice 25. Until then `legacy/` stays byte-frozen. The new root's
  infrastructure lands first beside the old tree (T0: new CI, `required-checks.txt` enforced by the
  train with an explicit old-to-new transition mapping, `RETENTION.tsv`, the oracle lock, `ISSUES.tsv`),
  the move is rehearsed on the exact candidate root (T1), and only then does it land (T2) (P7). Only
  the landing services keep running; the status page, work-queue dispatcher, fuzz farm, perf tracking
  and nightly campaign are archived and return only with a roadmap task (P8, P22). The retention
  records live outside `legacy/` and survive its deletion (P21). The differential oracle is built from
  the tag in an isolated checkout, published as a release artifact verified by digest, and never
  overrides the Lean semantics.
- <a id="decided-project-oracle-release"></a>**The oracle release** (owner-approved, 2026-11-05). The
  oracle is published as the GitHub release
  [oracle-legacy-compiler-final](https://github.com/unbalancedparentheses/concrete2/releases/tag/oracle-legacy-compiler-final):
  the frozen compiler at tag `legacy-compiler-final` (commit `066c9d9b8836a2b176aa37f6c8313195a4b4ee29`),
  asset `oracle-legacy-compiler-final-x86_64-linux.tar.gz` with SHA-256
  `74d8f1e3b5214d9c64c25736a24c19458736a2dacc7977ff784506839b9f26a2`. It predates the decisions of 2026-10-29 to 2026-11-05 and is
  not the current language.
- <a id="decided-project-site"></a>**The website** (owner, row P9, 2026-11-05). The website goes down
  at the move and is rebuilt from scratch with the new compiler. No frozen playground is served in
  between. Unpublishing the live site is an outward action; the owner confirms its moment. The owner
  confirmed on 2026-11-05 that the site is taken down at the move (T2).
- <a id="decided-project-ci"></a>**CI hosts** (owner, row P13, 2026-11-05). CI runs on concrete-ci-2
  (self-hosted) and on GitHub-hosted runners as a regular second pool. Landing and oracle runs use
  separate pools with per-pool CPU and memory limits and at most two heavy runs per machine. A check
  neither pool can run is incomplete and blocks landing; it is never reported as passed. Self-hosted
  runners never run pull-request jobs.
- <a id="decided-project-bugs"></a>**Bugs across the restart** (rows P10–P12, 2026-11-05). Old-compiler
  defects are retired with the old implementation, never marked fixed; each keeps its reproducer,
  ruling and structural class, and the reproducers feed the oracle comparisons (P10). Std defects
  move with std as contracts and regressions, and the language rulings become conformance examples
  or recorded owner questions (P11). From day one `ISSUES.tsv` at the root records spec, proof,
  launcher, CI and migration defects (id, date, area, evidence, owner, severity, closure condition,
  status) with a root check (P12).
- <a id="decided-project-roadmap"></a>**The roadmap** (row P15, 2026-11-05). `ROADMAP.md` is one file
  that plans and decides nothing; the previous roadmap is archived with a disposition for each of its
  555 tasks. Mutation testing for the new compiler is a new harness, not a port (P19).
- <a id="decided-project-proof-order"></a>**Compiler proof order** (2026-11-01). The semantic contract
  and the final theorem first, with values-to-bytes a named boundary; then executable Core semantics
  (fuel exhaustion distinct from divergence) with type, ownership and effect soundness; one minimal
  end-to-end path; functional models for safe code; open-module correctness and C contracts; ghost
  permissions for trusted code; SMT-checked lowering; proof-producing equality saturation. Parsing,
  linking and native-image assumptions stay explicit; only kernel-checked proofs count; items 4–7
  are proposed to the owner before each is built
  ([record](archive/roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-01--compiler-proof-order)).
  Strengthened 2026-11-05 by [proof infrastructure](#decided-project-proof-infrastructure): the
  minimal path is built in cumulative slices, each used lowering proved as it lands.
- <a id="decided-project-proof-infrastructure"></a>**Proof infrastructure from the first commit and
  cumulative compiler slices** (owner, 2026-11-05: "i want to be able to prove from one point to the
  other things from the beginning, everything should be designed to be proven right"; "we could start
  by simple additions and things but the infra should be there"; "yes first unverified printer to llvm
  and to lean backend we created right"; "and then we can do end to end proof"; Claude and Codex agree).
  - *Slice 0.* The first executable compiler slice is slice 0: one source unit, no imports or grants,
    parameterless `main` returning `u8`, explicitly typed immutable `u8` bindings, representable decimal
    literals, local reads, grouping, checked addition and final return; other forms are refused as
    unsupported. It traverses the actual frontend and each used lowering IR to BIR and two explicitly
    unverified native builds, LLVM and the Lean Compiler Backend (revised 2026-11-06; see *Backend
    order*). Its examples include exit 42 from `20 + 22`, exit 255 at the
    representable boundary, static overflow refusal, out-of-range literal refusal, unused-binding
    refusal and malformed-input rejection; checked addition is proved over arbitrary representable
    operands at the IR boundary, overflow included. Slice 0 work may start as a provisional skeleton
    before the Core freeze (A2c), but it makes no authoritative or normative claim before the freeze.
    Slice 0 is an engineering milestone: it does not replace slice 1's ownership, component/launcher,
    accepted-trap or legacy-retirement obligations, and it does not trigger legacy deletion.
  - *Proofs as each piece lands.* Every used IR has total executable Lean semantics and
    well-formedness conditions. Every implemented lowering lands with kernel-checked preservation and
    output-invariant proofs, directly or through a proved validator; unused future passes are not
    required to exist. Frontend correspondence is stated independently; every undischarged frontend
    obligation is explicit. The shipped compiler is these Lean definitions. Before slice 0's authoritative
    claim, its actual Core fragment is connected to the frozen definitions and any instrumentation
    erasure it uses is proved; later features require integration proofs into that same Core.
  - *The composed theorem from the first slice.* Slice 0 includes a kernel-checked composed theorem
    with separately named undischarged semantic premises (the holes), exact artifact binding, minimal
    provenance and an inventory distinguishing logical axioms, implementation assumptions, execution
    trust and model/environment contracts. Authoritative proofs use no `sorry`, `native_decide` or
    axioms outside `propext`, `Quot.sound` and `Classical.choice`. CI checks both transitive axioms
    and the registered semantic-premise closure, and fails when a stage is covered by neither a
    theorem nor a registered premise. Claims with undischarged compiler implementation obligations are
    labelled conditional.
  - *The holes only shrink.* For an unchanged supported subset and target profile, no undischarged
    obligation may be added or strengthened without owner approval. Splitting, renaming or
    discharging obligations preserves recorded lineage. Extending the subset, runtime, environment or
    target profile publishes an explicit assumption diff; new or strengthened assumptions need owner
    approval.
  - *Example-driven growth.* Features extend this path cumulatively, each with rule-indexed accepted
    and refusal examples, trapping examples where admitted, semantics, checker correspondence, the
    applicable soundness and preservation proofs, a program-specific correctness theorem for its
    motivating example, transport of that theorem to the exact compiled artifact through the composed
    compiler theorem under its named premises, and classified Lean/native differential tests. Programs grow from simple
    examples to file-copy (phase C's acceptance workload) and small real programs, ordered by the
    constructs they need, then to larger real software.
  - *Two kinds of proof.* Compiler correctness (the composed theorem: the executable does what the
    source means, under its named premises) and program correctness (Lean theorems about one program:
    its functional behaviour, failure behaviour and authority) are proved separately; a program is
    fully proven only with both. A postcondition does not establish termination or freedom from
    traps; capability checking establishes allowed authority use, not application correctness.
    Inspection comes from capabilities and proofs. The legacy oracle is a differential cross-check
    only and never overrides the Lean semantics.
  - *Backend order* (revised 2026-11-06 by the owner: the LCB joins slice 0; relayed by the orchestrator from the owner session: asked
    whether the LCB should join slice 0, unverified, with its adapter proven early and an ARM CI job,
    the owner answered "yeah the lean compiler backend should be added i think right?", after stating
    "the objective is to have a first slice of the compiler fully proven with the full best pipeline
    in llvm and lean compiler backend where we prove lean compiler backend in the futgure right"). From slice 0, every
    supported example is built through two unverified backends, BIR → LLVM and BIR → LCB-IR → the
    Lean Compiler Backend, each labelled unverified. BIR is a complete backend contract designed for
    both from its first definition: no BIR construct, invariant or lowering choice depends on one
    backend. CI builds and runs each example through both and compares their full observations
    (exit status, the trap line, startup refusal, later the event traces), never exit codes alone,
    with each other and with the expected outcome; any mismatch fails. The LCB output runs natively
    on a GitHub-hosted AArch64 macOS runner, the platform of the first native proof profile
    ([targets](../ROADMAP.md#targets)), free for this public repository. Rejected: qemu-user on
    concrete-ci-2, which would add an unmodelled emulator to the execution trust and runs only Linux
    binaries; a hosted Linux AArch64 runner, which is not the proof profile's platform; and a
    self-hosted ARM machine, which does not exist (and self-hosted runners never run pull requests).
    Proofs then come in this order: the BIR → LCB-IR adapter's refinement proof is the first backend
    proof target, right after the front-end and lowering proofs; the LP0 pilot composes it with the
    LCB's theorems for the supported subset; native proof closure through the LCB for the profile
    follows the pilot. LLVM and LCB claims have separate assumption inventories, and the end-to-end
    theorem names their premises separately; proving the BIR → LCB adapter removes that adapter
    obligation only when composed with the applicable LCB theorems, and the LLVM profile stays
    unverified.
  - *What it revises.* It amends the new-compiler row (slice 0, not slice 1, gets the first
    BIR → LLVM printer; slice 1 extends the same path) and strengthens the proof-order row's minimal
    path (proofs as each used lowering lands). It adds an earlier subset before row Q8.2's slice-1
    subset and an earlier conditional image theorem before row Q8.1's slice-1 endpoint, neither of
    which upgrades native assurance; Q8.1's source-to-BIR endpoint for slice 1 stands. Rows Q8.3–Q8.7
    (independent frontend judgments, component/launcher separation, exact artifact closure,
    non-vacuity), the freeze sequence (Q9.14, Q9.19; revised 2026-11-06 to A2b → A2i → A2c by the
    [long-term changes](#decided-project-long-term-2026-11-06)), P18 and OD115–OD117 are inherited;
    early example-specific Lean proofs need no new source contract forms. The arithmetic decisions,
    grant schema, target order and retention decisions are not reopened.
  - *Revised 2026-11-06* by the [long-term changes](#decided-project-long-term-2026-11-06): the backend
    order gains a bounded BIR → LCB → native pilot after slices 0 and 1, and per-compilation
    certificates are strengthened to discharge compiler-execution trust where they cover it, any gap they
    leave staying an explicit execution assumption. Revised again on 2026-11-06
    by the owner: the LCB joins slice 0 as a second unverified backend, and its adapter is the first
    backend proof target (*Backend order* above). This revises the new-compiler row's single
    slice-0 BIR → LLVM printer in the same way.
    *Revised 2026-11-08* by [foundation question 17](#foundation-q17): the backend-order equality
    stays, with a per-native-trace Core refinement check; allocation-dependent observations are
    decided at slice 24. The [complete adapter theorem](#decided-2026-11-08-adapter) says an adapter
    error produces no artifact and success implies correctness, retiring the adapter premise (R-0579).
- <a id="decided-project-long-term-2026-11-06"></a>**Long-term changes to the plan** (owner, 2026-11-06:
  after asking "is this the best long term design", the owner was asked whether to accept all five
  changes below (A2i before the freeze, the LP0 LCB pilot, certificates, the modular specification
  with an owner view, adversarial workloads) and answered "1", option 1: accept all five of Codex's
  BEST-WITH-CHANGES recommendations; Claude and Codex agree).
  - *Integrate before freezing.* A new stage A2i comes between A2b and the A2c freeze. It connects the
    separately proved parts of the proposed spec through shared Core interfaces and one integrated
    semantics, and proves their representative interactions: a borrow across deferred cleanup, an
    allocator reset with outstanding loans, and cleanup that needs authority, together with the
    [README obligations](../ConcreteSpec/README.md) O7 (capabilities in the cleanup and brand parts) and O9 (the range-view run
    joined to the static access rules). The semantic contract (R-0496) is part of A2i. The owner then
    freezes integrated scopes, not an untested whole-language architecture; sending Core back after
    the freeze remains a recovery mechanism, not the planned sequence. This revises row Q9.19's
    A2a → A2b → A2c to A2a → A2b → A2i → A2c.
  - *Bound the LLVM hole* (revised 2026-11-06 by the owner: the LCB joins slice 0, quoted in the
    [backend order](#decided-project-proof-infrastructure)). The LCB runs
    unverified beside LLVM from slice 0, and its BIR → LCB-IR adapter is the first backend proof
    target ([backend order](#decided-project-proof-infrastructure)). After B0 and B1 (the slices
    before LP0; [vertical slices](#decided-project-vertical-slices-2026-11-06)) and before the
    language grows large, the LP0 pilot composes that adapter proof with the
    LCB's theorems for the supported subset and with the slice theorem under named premises, kept
    separate from the LLVM premises. Every remaining backend obligation has its own task and
    milestone. "The holes only shrink" prevents regression; this rule requires progress. The LLVM
    path stays unverified, as the owner ordered.
  - *Compiler-execution trust.* Proving the compiler's Lean definitions does not prove that their
    natively compiled executable computes them. Each compilation emits a certificate that the Lean
    kernel checks, connecting the exact input to the exact emitted BIR through proved judgments or
    validators, without trusting native evaluation; the backend input is bound to that BIR (a digest
    gives identity, not semantic correspondence). Wherever a certificate does not close the gap, the
    Lean compiler, runtime and toolchain are listed as explicit execution assumptions. Verifying
    programs compiled through the LCB does not by itself verify execution of the compiler. This
    strengthens R-0552 and R-0521, required from slice 0's first authoritative claim.
  - *One authoritative specification library.* The normative definitions form one library split into
    cohesive modules (for example syntax, ownership, borrows, capabilities, observations), with
    `ConcreteSpec/Spec.lean` kept as the public import; proofs stay in separate files. A browsable
    owner view, generated from the same sources, shows each rule's English doc comment, its examples,
    its dependencies and links to the proofs that cover it; it states no rule of its own. The view
    (R-0555) and the modular layout (R-0560) are delivered before the freeze. The outside-reader check
    (R-0559) runs before the freeze and again for each feature. This revises the
    [Lean-is-the-specification](#decided-project-lean-is-the-spec) row's "one main normative file".
  - *Diversify examples early.* Small adversarial workloads that combine features in difficult ways
    run alongside file-copy from the first slices on, so no single application dictates the
    architecture.
- <a id="decided-project-no-hidden-traps"></a>**No hidden traps and bounded execution** (owner,
  2026-11-06: "ok to the no hidden traps", "we also should be able to know that a function is bounded
  and doesn't have an infinite loop or recursion", "for sure i know i want to be able to know
  beforehand if a function terminates", "for sure i want to know that something can't have hidden
  traps and that we have bounded execution a la spark"). The reviewed proposal (Claude and Codex,
  three rounds, Codex AGREE) and the termination analysis (Codex verdict D-SITE) are archived in
  [no-hidden-traps-2026-11-06](archive/no-hidden-traps-2026-11-06/PROPOSAL.md); the numbers below are
  its owner questions. The owner decided questions 1, 11 and 12 explicitly and stated the
  termination requirement; questions 2–10, 13 and 14 are decided under the owner's rule (Claude and
  Codex agree it is the best long-term design). Spellings stay with the owner (see the end of this
  row). Each guarantee is published only when its evidence lands (R-0574).
  - *No hidden traps (Q1).* Accepted safe code has no reachable implicit language trap: every
    operation that could fail at run time (an index, a division or remainder, an overflowing
    arithmetic operation, a shift, a range, `byte_at` and the other indexed primitives, size and
    offset arithmetic) carries checked evidence that it cannot fail, or its failure is handled by a
    branch written in the source. An explicit `abort()` remains terminal behaviour; stack exhaustion
    and foreign behaviour are named target and trust premises. The Core semantics keeps its trap
    outcomes (an unchecked Core program can trap); admission rules them out for accepted programs,
    and the theorem is `checked_no_implicit_traps`: an accepted program's run never ends in an
    implicit trap.
  - *Evidence (Q2, Q4, Q7, Q8, Q9).* A decidable, deterministic checker whose soundness is proved in
    Lean decides integer octagons (`±x ± y ≤ c`) over typed place versions in mathematical integers,
    with exact copies, translations and sign changes, interval products and quotients, atomic
    disequalities taken from written conditions, and fixed limits that are part of the
    specification (a limit gives "not established", never a guess); the richer two-variable form
    (TVPI) comes only if workloads need it. No SMT solver, and [OD117](#od117) stands. A claim used
    to admit an operation needs closed evidence: a `#[requires]` used for safety is discharged at
    every call, including external entry points (an exported function's precondition joins its
    foreign contract; `main` relies on nothing beyond the launcher's contract); a callee's
    `#[ensures]` counts only when proved (or a named trusted assumption) for the state after all
    returning cleanup; an `#[invariant]` needs proved initialization and preservation. `assume` and
    assumed evidence cannot admit an operation in safe code, and a vacuous precondition used for
    safety is refused in every build. A generated run-time check is removed only where its
    operation has operation-specific discharged evidence (PASS-9).
  - *When the checker cannot see it (Q3, Q6).* The author writes a guard, a precondition with closed
    evidence, a named operation (wrapping or saturating, already decided, or a new checked operation
    returning `Result` for `+ - * / % << >>` and unary `-`, with distinct errors for overflow, zero
    divisor and invalid shift), or names through the evidence ledger a Lean theorem whose statement is
    exactly the generated residual obligation, bound to the typed identities, contracts, checker
    version and target. Plain `a + b` stays the normal spelling; it needs evidence.
  - *Loops (Q5).* One structural rule for both loop forms and no new loop form: the loop's write
    footprint is forgotten at the head, a counted loop's bounds are snapshotted before the first
    iteration ([OD47](#od47)), an `#[invariant]` is checked on entry and on every back edge, and the
    exit state joins every normal exit; no inferred fixpoints.
  - *Bounded execution (Q11, Q12).* Each function has separate facts in the evidence ledger, each
    proved, conditional on named trusted assumptions, or not established with its reason:
    terminates, recursion depth bound, stack bound (for the final artifact and target), may-abort,
    may allocate, may block, may call foreign code. *Bounded* is derived: terminates and a stack bound
    both established; it gives no execution-time deadline. A counted loop bounds its iterations
    (`max(0, b₀ − a₀)`); a `while` loop needs a proved `#[variant]`; a recursive cycle (including
    cycles through indirect calls, callbacks and re-entry) has one measure, written as a
    function-level `#[variant]` ([OD82](#od82) extended), decreasing on every call edge inside the
    cycle; a loop or cycle terminates only when its bounds, guards, bodies, callees and cleanup
    terminate too. A Lean termination theorem (row P18) closes termination only; depth and stack
    need their own evidence.
  - *Every function has termination evidence with its premises, or a report naming the explicitly
    permitted unresolved obligations (Q13, "d-site"; wording revised 2026-11-08,
    [ISS-0014 F7](#decided-2026-11-08-f7)).* Termination evidence is required by default.
    Every undischarged termination obligation must carry an explicit permission at its source: the
    loop, the recursive cycle, the indirect call, or the external, foreign or blocking boundary;
    otherwise the program is refused. A permission covers only its identified obligation and never
    waives a nested loop, a callee or a callback. It is a checked permission to leave that obligation
    open, not a claim that the code diverges, and not a function category, function-type
    distinction or calling convention ([OD116](#od116) stands). Summaries compose through calls,
    callbacks, cleanup and re-entry; callers need no repeated permission, and every report shows the
    source permission and the call path. So before running, every function has either termination
    evidence with its premises or an explanation naming the written permission responsible. Generic
    functions are proved parametrically under checked premises or per instance; analysis failure
    is never permission.
  - *Policies (Q13).* The other facts are derived, reported and conservative (a capability shows
    permission, not occurrence). A written module or project policy may require any of them at named
    boundaries (established termination, a recursion depth or stack bound, no abort, no allocation,
    no blocking, no foreign code), states whether named trusted assumptions are acceptable, and reads
    the same summaries as the reports, so a newly added permitted dependency cannot silently remove a
    core's guarantee. The old Predictable profile ([OD124](#od124)) is not equivalent and stays in the
    refusal chapter.
  - *Stack (Q14).* Target-contract work, not a current guarantee: first, adequate stack excludes
    exhaustion (if the reserved stack is at least the artifact's bound, no run exhausts it, and the
    launcher refuses to start with status 125 when it is smaller); second, a defined outcome for
    inadequate stack, which needs probes, failure handling and a target status of its own.
  - *Order (Q10).* Within the A2i integration, before the freeze, the spec gains the Core admission
    rules, the checker as an executable Lean definition with its correspondence and soundness proofs
    (the specification's checker is the checker the compiler runs, as for every other rule), and
    `checked_no_implicit_traps`. With the slices (phase B) follow the compiler's use of it at each
    stage, the per-function facts report and the per-compilation evidence. Slice 0 is unchanged (its
    values are all known; `slice0_never_traps` is the first instance). The spec example `add100`,
    accepted today with an input-dependent trap, becomes a refused example with accepted guarded
    variants.
  - *Rows revised.* [OD10](#od10) and ARITH-3 (checked by default with an abort becomes: evidence
    required, named forms for the rest), MEM-6 (abort out of range becomes: evidence required), MEM-9,
    ARITH-13 and [OD118](#od118) (refusal of proven violations is subsumed by refusal of unproven
    safety), Q4.6 and Q4.7 (`byte_at` and the range form without `else` need evidence; the open
    question on refusing a provably out-of-range view index disappears), Q6.1 and Q6.2 (static refusal
    widens from proven violations to unproven safety; known values remain facts), [OD97](#od97) (the
    profile option is subsumed), and ARITH-9: `#[overflow_checked]` is retired (owner, 2026-11-06, relayed by the orchestrator from
    the owner session: "ok do everything", approving the unanimous recommendation of Claude, Codex,
    agy and Kimi to retire it as obsolete under no hidden traps). Qualified: CON-2, Q9.11 and [OD125](#od125) (a claim used for safety
    admission needs closed evidence), CON-6 and [OD80](#od80) (`assume` cannot admit an operation in
    safe code), [OD120](#od120) (a vacuous precondition used for safety is refused), [OD82](#od82)
    (extended to functions), Q7.10 and Q8.5 (extended by the stack target-contract obligations of Q14, which are future target work, not current guarantees). Unchanged: STMT-1, STMT-2, OD101 (general trap semantics), Q6.3–Q6.6
    (with the interactions stated in the proposal), CON-1 and P18.
  - *Spellings* (owner, 2026-11-06: "ok agreed with the 3 decisions"; checked by Codex, agy and Kimi,
    whose shared refinements are recorded here under the owner's rule that what Claude and Codex agree
    on is recorded).
    1. *Checked operations*, in [OD99](#od99)'s family: `checked_add`, `checked_sub`, `checked_mul`,
       `checked_div`, `checked_rem`, `checked_shl`, `checked_shr` and `checked_neg`, each returning
       `Result<T, ArithmeticError>` with `ArithmeticError { Overflow, DivisionByZero, InvalidShift }`.
       Signed `MIN / -1` and `MIN % -1` give `Overflow`. `checked_shl` and `checked_shr` fail only on an
       invalid shift count (`InvalidShift`); a valid shift keeps the decided bit-discarding semantics.
       `ArithmeticError` is separate from `try_convert`'s `OutOfRange` ([OD106](#od106)).
    2. *Naming a Lean theorem*: `#[proof(path::to::theorem)]`, repeatable, on the function
       declaration. The path resolves to a typed theorem identity, never a string (rule 13), and the
       axiom and dependency checks stay mandatory. The theorem's role follows from its statement:
       (a) a statement of obligation form for this function that exactly equals a current generated
       obligation discharges it, and every discharge edge is recorded, each obligation identity with
       its own edge even when several obligations are identical, never by first match; (b) a statement
       of obligation form that matches no current obligation (stale or mistyped) is refused with a
       diagnostic, never reclassified; (c) any other statement must refer to the annotated function's
       current semantic identity or its generated semantic contract, and is recorded in the facts as a
       proven property; (d) a theorem unrelated to the function (for example one proving `True`) is
       refused.
    3. *The termination permission*: `#[may_not_terminate("reason")]`, with a mandatory, non-empty
       reason. It attaches before a `while` loop; on one designated function per recursive component,
       waiving only that component's cycle obligation (a second marker for the same component is
       refused); on an extern or blocking declaration; or as a prefix to an expression, where the
       checker requires the target to be an indirect call. It never relaxes [OD115](#od115):
       specification functions stay total. Grammar, which must stay LL(1) and is checked mechanically:
       a statement factors one leading attribute-prefix production before branching on loop or
       expression statement; an expression attribute attaches to the immediately following postfix
       expression (so `#[may_not_terminate("r")] fp(x) + g()` attaches to `fp(x)`); the checker
       classifies the targets. This extends [OD82](#od82). The grammar data in ConcreteSpec is updated
       in the spec work (A2i).
- <a id="decided-project-core-statement"></a>**The core statement** (owner, 2026-11-06: "concrete core
  idea is to be fully proven system programming language with no gc where i can know everything").
  README.md and PHILOSOPHY.md open with it: Concrete is a fully proven systems programming language
  with no garbage collector, where you can know everything a program does: what it does, what it may
  touch, whether it can fail or stop, and what is proved about it. "Fully proven" means the decided
  proof model ([proof infrastructure](#decided-project-proof-infrastructure)): compiler correctness
  is proved end to end, with every unproven step named as an explicit assumption and never silently
  trusted, and a program's own correctness is proved by Lean theorems about it. The statement says
  what the language is for, not what is proved today: each guarantee holds only as its evidence
  lands, compiler correctness and program correctness need separate proofs, and native claims remain
  conditional on their named assumptions (the unverified LLVM path among them).
- <a id="decided-project-facts-report"></a>**The per-function facts report from slice 0** (owner,
  2026-11-06: "we need to know from the start if a function is doing what etc"). The report that
  answers "what may this function do" is a slice-0 deliverable (B0, R-0575), not a phase-F addition.
  For each function it states, derived from the Lean rules and never claiming what they do not
  establish: the capabilities used and the grants and resources actually reachable; allocation and
  the allocator; trusted, foreign and opaque boundaries and the assumptions they carry; every
  operation that could fail and how it is handled (proven safe, a written branch, a checked
  operation); termination (termination evidence with its named premises, or the responsible source
  permission and the call path to it); the recursion
  depth and stack bound, or why none is established; proof status (each obligation and the theorem
  that discharges it); and whether the report is complete. Its schema is versioned and readable by
  people, CI and language models. From slice 0 the compiler also answers queries over the same facts
  (owner, 2026-11-06: "i want to have since the get go the ability to ask the compiler what a function
  can do, allocate, etc"): asked about one function or module, it returns that function's facts,
  each with its reason and evidence, both as readable text and in the versioned machine format. The
  report and the query are one fact source, not two implementations. Slice 0's facts are small, but
  the machinery exists from the first commit and grows with each feature. Revised 2026-11-07 by the
  [early-evidence decision](#decided-2026-11-07-early-evidence): the JSON schema for diagnostics and
  facts is frozen and versioned from the first front-end output, with golden tests; R-0178 keeps its
  compatibility policy. R-0494 grows this fact source into the single verdict authority, and R-0201
  builds the audit commands (`audit`, `explain`, `why`, `diff`) on the query. The query's
  command is `concrete facts` ([slice-0 surface](#decided-slice0-surface-2026-11-06)). It continues the legacy compiler's `--report` family (effects, caps, alloc, recursion,
  stack-depth), re-derived from the new rules. The design, checked by Codex, agy and Kimi (each
  ACCEPT-WITH-CHANGES, converging on the points below, recorded under the owner's rule that what
  Claude and Codex agree on is recorded):
  - *One derivation.* Every fact is a typed judgment defined in Lean, with a derivation-soundness
    theorem, and an obligation-discovery completeness theorem wherever it claims an absence. One
    derivation feeds the readable view, the machine format and every policy; the legacy compiler
    drifted with three independent producers.
  - *Closed status per fact:* established; conditional (on named assumptions, transitive debt from
    `assume`, unproved invariants, trusted or foreign contracts); refuted (with a witness path); not
    established (with the blocker and its site); not applicable. Coverage is stated per fact, not as
    one global flag, and an unknown fact never satisfies a policy.
  - *Separate vocabulary.* Empty capabilities do not mean "touches nothing": authority (`with(...)`),
    resources (handles, allocators, `Kept<H>`) and memory reads and writes through `&mut` and borrows
    are separate facts. "Can fail" is split into discharged implicit-trap sites, `Result` errors,
    explicit `abort`, allocation failure, stack exhaustion and foreign behaviour. Determinism,
    information flow, constant time and concurrency are separate future judgments; termination and
    a stack bound imply none of them.
  - *Honest numbers.* A stack number comes only from final-artifact and target evidence, never from a
    source estimate. An opaque, indirect, foreign or recursive path without sufficient evidence gives
    "not established", never a finite guess; proved depth and evidence covering every possible target
    may establish a bound using final-artifact frame sizes, while a bound relying on named trusted
    contracts stays conditional. "Bounded" never implies a wall-clock deadline.
  - *Composition.* Local and transitive summaries, module rollups and drill-down to the call site and
    obligation; transitive through indirect and opaque calls, cleanup and callbacks; fail-closed.
  - *Policies consume the same facts.* A policy such as the
    [predictable policy](#decided-project-predictable-policy) is a named, versioned bundle over these
    facts, never a second analysis or semantics mode ([OD124](#od124)); its result is satisfied,
    violated or incomplete, and only satisfied passes. Requiring termination rejects permitted
    divergence.
  - *Identities and versions.* Typed identities (module, function, instance; no bare-name
    collisions); versioned schema and semantics; units; deterministic order; machine-readable
    reasons; replay commands; every answer bound to the compiler, spec, dependency, target and
    artifact digests. An unknown version never satisfies CI.
- <a id="decided-project-predictable-policy"></a>**The predictable policy** (owner, 2026-11-06: "yes
  this is critical"). An optional policy a module or project turns on, built on the per-function facts
  ([facts report](#decided-project-facts-report)): every function in its scope allocates nothing,
  never blocks and calls no foreign code, and, where the policy demands it, has termination evidence
  and a stack bound. Where the policy is on, a violation is refused at compile time, naming the
  function, the fact and its source; the facts query reports which policy covers each function. It
  follows the slice-0 facts report and query and is required from slice 1 (R-0576), not deferred.
  Admission requires established evidence of no allocation, no blocking and no foreign calls; an
  unknown or incomplete fact is refused. The policy explicitly states whether named trusted
  assumptions are acceptable, as required by Q13. It takes up the idea of the
  legacy predictable profile and of R-0220 (PredictableV1, deferred with a trigger), replacing that
  trigger by this decision; unlike R-0220's draft it admits no allocation at all, bounded or not.
  It is a policy over reported facts, not a function category (OD116) and not a build profile that
  changes behaviour (OD124).
- <a id="decided-project-reproducible-builds"></a>**Reproducible builds from slice 0** (owner,
  2026-11-06: "yes to this too"; revised 2026-11-07: "can we have reproducible builds since the
  beginning right?" and "ok add the reproducible asap"). From slice 0, the same source, compiler
  revision, toolchain pin and target give byte-identical output: the BIR, LLVM IR text, LCB job and
  output, and final binary (R-0577). The toolchain pin covers the nix flake, LCB revision and
  LLVM/clang version. Artifacts contain no timestamps, absolute paths or host names
  (`-ffile-prefix-map`, `SOURCE_DATE_EPOCH`, deterministic link order), and compiler output never
  depends on hash-map iteration order. CI builds every slice-0 example twice in different
  directories and on two machines (a GitHub runner and concrete-ci-2), compares SHA-256 and fails on
  any difference. `concrete facts` carries the build identity: compiler SHA, toolchain pins and
  target. This moves the reproducibility half of R-0104 (merged into R-0149 in phase G) to B0;
  R-0149 keeps incremental-build equivalence. The slice-0 worker owns the work on `wip/slice0` when
  Claude capacity returns; work started on `wip/slice0-repro`.
- <a id="decided-project-concrete-toml"></a>**Policies and declared assumptions live in
  `Concrete.toml`** (owner, 2026-11-06: "concrete.toml is fine", in place of a separate policy
  file). A project's policies, such as the
  [predictable policy](#decided-project-predictable-policy), and its declared assumptions (target,
  heap, stack, foreign functions and the trusted surface) are written in the project's
  `Concrete.toml`. There is no separate policy or assumptions file.
  - *Typed, versioned data.* Policy and assumption sections are typed and versioned; an unknown
    section, key or version is refused, never ignored.
  - *Only tightening.* A module may tighten a project policy, never relax it.
  - *Dependencies.* A dependency's `Concrete.toml` never relaxes the consumer's policy: dependencies
    are checked against the consumer's policy, transitively and fail-closed.
  - *Assumptions.* Assumptions are declared only where the facts cannot derive them. The facts query
    reports each one with the facts that rely on it, and any change to the declared set is reported
    as an assumption diff that fails CI until it is recorded with the change (R-0589).
  - *Tables* (owner, 2026-11-06: "ok do everything", after Claude, Codex, agy and Kimi chose unanimously). The sections are the typed, versioned `[policy]` and `[assumptions]` tables;
    an unknown key or version is refused. Slices 7 and 19 extend them.
  - 2026-12-06. The [delegated pin design](#converged-2026-12-06-pin-design) governs the
    manifest frame for slices 0 and 1. Policy and assumption table schemas and versioning
    beyond that scope remain owner questions.
- <a id="decided-project-os-sandboxing"></a>**OS-level sandboxing is outside the compiler's scope**
  (owner, 2026-11-06: "shouldn't be even part of a compiler, that's something the user can decide"). OS-level sandboxing
  (seccomp/landlock, Capsicum, pledge/unveil) is outside the compiler's scope; users may apply it
  themselves. No task or option covers it.
- <a id="decided-project-diagnostics-2026-11-06"></a>**Diagnostics are checker outputs** (owner,
  2026-11-06: "a", option (a) on every question of the [proposal](archive/crucial-2026-11-06/DIAGNOSTICS.md), reviewed by
  Codex, agy and Kimi). The checker returns a typed result, never a Bool, and every diagnostic is
  one record rendered several ways. Rule IDs are the Lean rule's name plus that rule's own revision
  (for example `StmtOk.let_.admitted@2`), bumped when the rule's meaning changes, including through
  its dependencies, and checked; retired IDs stay in a registry (revised 2026-11-06 (owner, 2026-11-06: "ok do everything", after Claude, Codex, agy and Kimi chose unanimously), replacing
  "plus the spec version"; R-0603); there are no numeric codes. Fixes are offered only after being rechecked and
  labelled with their status; only a fix proved meaning-preserving by a lemma may be applied
  automatically. There are no warnings: weaker findings are facts, and policies may refuse them.
  Output is human text on a terminal and JSON lines otherwise, both from the one record, forced by
  `--format=human|json`. The checker result type is fixed in A2i, before the freeze (R-0592); the
  record, its JSON schema, goldens and the parser's diagnostics land in B0 (R-0593). It refines
  R-0479.
- <a id="decided-project-memory-2026-11-06"></a>**Heap facts and memory policies** (owner,
  2026-11-06: "a", option (a) on every question of the [proposal](archive/crucial-2026-11-06/MEMORY.md), reviewed by Codex,
  agy and Kimi). Each function reports, per allocator lineage, requested bytes, net change and peak
  in logical bytes, and the allocator footprint where its contract defines one; each is a sound
  bound with a status, or "not established". Bounds are polynomials with `max` over counts, lengths
  and depths. Std states a growth upper bound for each container operation. Policies may guarantee
  both logical bytes and footprint. Budgets are written only in `Concrete.toml` policies
  ([row](#decided-project-concrete-toml)). "Allocation cannot fail" is a derived fact, established
  only from an allocator success theorem. Stack stays a separate fact from target artifacts. The
  byte-accounting instrumentation is fixed in A2i (R-0592); slice 0 proves its zero-heap facts
  (R-0594); the analysis, its theorems and the policy entries come with the allocation slice
  (R-0595), not in phase E.
- <a id="decided-project-infoflow-2026-11-06"></a>**Secrets, noninterference and constant time**
  (owner, 2026-11-06: "a", option (a) on every question of the [proposal](archive/crucial-2026-11-06/INFOFLOW.md), reviewed
  by Codex, agy and Kimi). Noninterference and constant time are two separate claims (authority
  rule 14), each a theorem about the source semantics of every accepted program, holding at the
  binary only under named backend premises. The surface is the type `Secret<T>`, with `classify`,
  `declassify(x, "reason")`, `ct_select` and `ct_eq`; a `declassify` is traced in the facts like a
  `#[may_not_terminate]` permission. Control flow on a secret is refused (write `ct_select`);
  container lengths are public, and a secret length is refused. `Secret<T>` is `Copy` only for
  scalar `T`; secret arrays and heap secrets are linear and wiped on destroy, which revises
  [Q2.2](#q2-2-revision). The observer model is the baseline constant-time model (branches, exact
  addresses, variable-time operations); speculative leakage is not covered. The leakage-trace
  interface is fixed in A2i (R-0592); `Secret<T>` lands as its own slice with its proofs (R-0596).
  Its sources include the pure `classify` of a value passed in; grant-backed sources come with the
  console, files and network ([vertical slices](#decided-project-vertical-slices-2026-11-06)).
  Revised 2026-11-07 by the [randomness decision](#decided-2026-11-07-stack-randomness): the entropy capability arrives at slice 6, yields
  `Secret<T>` at slice 7 and gains fill-bytes at slice 15, with its source named as a trusted premise
  in facts.
  Extended 2026-11-08 by the [foundation decision](#foundation-q18): `Secret<T>` has exactly `T`'s
  layout; layout does not establish constant time, the information-flow rules do.

  - **2026-11-06 wiping-on-destroy clause only.**

    Status: replaced\
    Source: owner\
    Replaced by: [2026-11-16 secret wiping answer](#decided-2026-11-16-secret-wiping)

    Only the wiping-on-destroy clause is replaced; the other decisions and historical text remain.

- <a id="decided-project-pipeline-2026-11-06"></a>**The new compiler pipeline** (owner, 2026-11-06,
  relayed by the orchestrator from the owner session: the owner asked "is there any way to improve the full compiler design or pipeline?"; after
  the Codex, agy and Kimi pipeline review was reported, "did we also log that we will have the new
  compiler pipeline that we designed in this session?" and "ok decisions is fine"; the open set was
  then approved with "ok do everything"; reviewed by Claude, Codex, agy and Kimi,
  [review](proposals/MERGED.md)). It
  supersedes the pipeline of [VERIFIED_PIPELINE.md](../legacy/docs/compiler/VERIFIED_PIPELINE.md).
  The slice-0 design (`Concrete/README.md`, on branch `wip/slice0`) becomes the detailed
  description once it lands.
  - *Stages.* Bytes → lexer → LL(1) parser (the grammar is data, with a mechanical LL(1) check) →
    AST → resolve → HIR (the resolved surface only) → elaboration → Core → checker → CheckedCore
    (the single admission point, with its certificate and discharged-evidence tokens; admission
    is re-checked after Mono) → Mono Core → Place MIR (which only expands residual checks) →
    Memory CFG (layout, ABI, byte and provenance memory) → SSA → BIR. BIR is a complete backend
    contract: layout, endianness, calling convention, trap kind and site, and the frame-accounting
    handoff.
  - *Backends.* From BIR, an unverified LLVM printer, and the BIR → LCB-IR adapter (the first
    backend proof) feeding the Lean Compiler Backend on AArch64, proved later. Both run from slice
    0, and CI compares their full observations ([backend order](#decided-project-proof-infrastructure)).
  - *Proof per stage* (revised by the owner's
    [2026-12-02 checker-first adoption](#decided-2026-12-02-checker-first) once R-0583's table is
    revised; this split is the baseline until then). Direct proofs for the lexer and parser (a correspondence theorem), resolve
    and elaboration, sequencing, cleanup, representation lowering and BIR → LCB-IR. Proved
    validators for Mono, SSA (a direct proof is allowed in slice 0), optimizations, register
    allocation and linking. After slice 0, per-edge certificates replace the whole-compiler
    `decide` certificate (R-0582, R-0583).
  - *The theorem.* The end-to-end theorem has named premises, with the LLVM and LCB premises
    separate; the holes only shrink.
  - *One evidence graph.* Facts, diagnostics and source sites come from one evidence graph with
    typed site identities.
- <a id="decided-slice0-surface-2026-11-06"></a>**The slice-0 surface** (owner, 2026-11-06, relayed by the orchestrator from the owner session:
  presented as four questions with option (a) recommended, the owner answered "for the decisions a
  is okay").
  The commands are `concrete build` and `concrete facts` (the [facts query](#decided-project-facts-report)). Revised 2026-11-08: see the [CLI addition](#decided-2026-11-08-help). Revised 2026-12-12: `concrete verify` is added for the [kernel-checked builds](#decided-2026-12-09-top-bar) of item 4 (step 7d.4; [Slice 0 README](slice0/README.md#verify-a-build)). Revised 2026-12-30: `concrete verify` is the [release audit](#decided-2026-12-30-kernel-replay-release-audit), and its `--compiled` option the routine check.
  A form the language decides but the current slice does not yet support gets its own refusal,
  "not supported in this slice", distinct from a refusal of an invalid program, so the two are never
  confused. An integer literal with a leading zero (such as `007`) is refused, so no literal reads as
  octal. The trap site an executable reports is a named premise of the theorem until it is proved
  (spec obligation O4).
- <a id="decided-project-vertical-slices-2026-11-06"></a>**Thin vertical slices**
  (owner, 2026-11-06, relayed by the orchestrator from the owner session: "and let's have vertical slices where everything is proven and work
  first with integers right?", then "reorder based on what you believe is more important" and "have
  the full slices thought and ranked in order by you, codex, kimi and agy, they should decide it
  together"; the agreed order was approved with "ok do everything"). The language grows in thin vertical slices, each fully proven end to end
  (source, every stage, BIR, both backends, facts and diagnostics, conformance examples) before
  the next starts under the original schedule, so every construct is proven on the whole path as soon as it lands and no stage
  runs ahead of its proofs. "Fully proven" means proven under the named premises the
  [backend order](#decided-project-proof-infrastructure) permits: the source-to-BIR stages are
  proved; the LLVM build stays unverified and qualified by tests; the LCB path carries named premises
  until its proof lands (the adapter first, then LP0), the two backends' premises kept separate.
  The order (owner, 2026-11-06: "ok do everything", after Claude, Codex, agy and Kimi chose unanimously) is the agreed slice plan in the [roadmap](../ROADMAP.md#vertical-slices), with
  the common acceptance shape: slice 1 stays row [Q8.2](#q8-2-revision) and gains the explicit
  `abort()` (moved from slice 3), LP0 follows slice 1 before any growth, integers are complete at
  slice 2, authority comes at slice 6 and secrets at slice 7, file-copy and 0.1 at slice 18,
  RocksDB after slice 25 and ethlambda after slice 27. Slice 7's secret sources include the pure
  `classify` of a value passed in, with no wrapper duplicating it, and the entropy capability's
  `Secret<T>` output under the [randomness decision](#decided-2026-11-07-stack-randomness);
  grant-backed sources come with the console, files and network. Before RocksDB and ethlambda are accepted, their programs are
  audited, and a real need for concurrency or foreign function values goes to the owner (R-0604).
  Revised 2026-11-07 by the [final-slice decision](#decided-2026-11-07-final-slices): the approved
  order gains slice 28 for concurrency, with ethlambda and the encrypted tunnel after it. Slice 27
  keeps httpget, tcpserve and the sequential web server. The [November 25 decision](#decided-2026-11-25-freeze-and-grammar)
  authorizes Slice 1 to start alongside Slice 0. The sequential start requirement continues
  to govern later starts, and the end-to-end proof requirement applies at closure.
- <a id="decided-2026-11-07-step-bounds"></a>**Step and time bounds** (owner, 2026-11-07: "ok go
  ahead all yes then as you said right", approving the recorded recommendation). This answers when
  quantitative bounds arrive and what they mean. The step-counting cost model is built with loops at
  slice 4 and extended through calls at slice 5; proofs of step bounds are available at slice 8.
  Bounds count abstract operations in input and pattern size. A wall-clock claim needs separate
  backend evidence; a step bound is not a wall-clock deadline.
- <a id="decided-2026-11-07-showcases"></a>**All seven showcases** (owner, 2026-11-07: "showcase i
  would like everything right?"). This answers which of the proposed showcases to adopt: all seven,
  with the Codex/Kimi placements recorded in the [showcase plan](proposals/EXAMPLES.md#showcases):
  - `grep`: slices 16 → 18 → 22 for dynamic patterns;
  - image decoding: QOI at slices 19 → 21, PNG with DEFLATE at slices 21–22;
  - the EVM interpreter: slices 15 → 21 → 23;
  - the embedded key-value store: slice 23, with durability "not established" and the RocksDB
    comparison at slice 25;
  - the WebAssembly sandbox: slices 21 → 23 → 26;
  - the crypto flagship: slices 7 → 15 → the file encryptor at 18, then the encrypted tunnel after
    slice 28 and the randomness/nonce audit;
  - the static web server: sequential at slice 27, with its concurrent version after slice 28.
  Each showcase states its functional, resource, authority and backend claims separately. Codex and
  Kimi recommended all seven; agy recommended grep, QOI, EVM and the tunnel.
- <a id="decided-2026-11-07-final-slices"></a>**Concurrency is the final slice; ethlambda and the
  encrypted tunnel follow it** (owner, 2026-11-07: "concurrency i want to leave at the last task"
  and "ethlambda can't be done before conccurency"; the tunnel placement was approved with "ok go
  ahead all yes then as you said right"). This answers the concurrency and ethlambda scheduling
  questions and the follow-up about the tunnel. Slice 27 is clock, network and devices and keeps
  httpget, tcpserve and the sequential web server. Slice 28 is concurrency, the last language slice;
  ethlambda acceptance and the encrypted tunnel come after it, the tunnel after the
  randomness/nonce audit. The file encryptor at slice 18 is the encryption showcase until then.
  RocksDB after slice 25 needs no concurrency and remains the earliest full real program for the
  legacy-deletion trigger. The reviewers' suggested structured/scoped spawn-join model with linear
  ownership transfer and no shared mutable state is not an owner decision; the concurrency model
  remains to be decided when slice 28 comes.
- <a id="decided-2026-11-07-tools"></a>**Developer tools** (owner, 2026-11-07: "ok go ahead all yes
  then as you said right", approving the recorded recommendation). This answers when the tools
  arrive: the test runner lands at slice 8 with `#[test]`, extends to modules at slice 17, and the
  formatter lands at slice 17. The LSP comes later.
- <a id="decided-2026-11-07-performance"></a>**Speed tracking** (owner, 2026-11-07: "ok go ahead all
  yes then as you said right", approving the recorded recommendation). This answers when performance
  is measured and how it is reported. Flagship runtime is tracked from slice 2. Compiler wall time,
  per-stage time and memory are tracked from slice 0. Every measurement is recorded by exact SHA,
  backend and target, and is report-only until the noise is understood. Revised 2026-11-08 by the
  [compile-speed budget](#decided-2026-11-08-compile-budget) and
  [speed target](#decided-2026-11-08-speed-target): the compile-speed budget is tracked per example;
  speed and size stay report-only until the owner sets a target against C from measured data at
  the first real showcase (grep, slice 16).
- <a id="decided-2026-11-07-stack-randomness"></a>**Early stack bounds and randomness** (owner,
  2026-11-07: "1 and 2 should be done early too", referring to stack-overflow bounds and randomness
  in the coordinator's "what are we forgetting" list; then "ok let's add it", approving the
  coordinator's exact slices):
  - *Stack bounds.* From slice 0, `concrete facts` reports each program's maximum stack use,
    measured from the final binary on both backends. An unknown bound, or one over the
    `Concrete.toml` stack budget, is refused, so stack overflow is never a hidden trap. Slice 5
    (recursion) extends it with proven bounds.
    (2026-12-06 note: the current slice 0 guarantee is the conditional bound in the
    [stack budget amendment](#amendment-2026-12-06-stack-budget): Concrete-owned code and
    external-call entry depths, with crt0, libc stack use and OS provisioning as named open
    premises.)
  - *Randomness.* An explicit entropy capability, granted to `main` like the other grants, arrives
    with capabilities at slice 6. Its output is `Secret<T>` at slice 7, and fill-bytes arrives with
    arrays at slice 15. Its source (for example `getrandom`) is a named trusted premise in facts.
- <a id="decided-2026-11-07-early-evidence"></a>**Five cheap early items** (owner, 2026-11-07:
  "ok let's do 1, 2, 3, 4, 5", approving the coordinator's list):
  - *Trusted-base statement.* From slice 0, `concrete facts` states what is not proven: the Lean
    kernel, LLVM printer and LLVM, LCB's MIR→assembly step, linker, OS and named runtime premises.
  - *Differential fuzzer.* A random-program fuzzer runs against the Lean evaluator, starting with
    the slice-0 front end and growing one feature per slice. It runs on concrete-ci-2.
  - *Sanitizers.* From slice 0, every example's LLVM output is also built and run under
    AddressSanitizer and UndefinedBehaviorSanitizer in CI. Revised 2026-11-08
    ([UBSan](#decided-2026-11-08-ubsan)): UBSan is dropped, since it instruments C at clang's front
    end and checks nothing on LLVM IR input; ASan stays.
  - *Binary size.* From slice 0, binary size is tracked per example per commit next to speed
    tracking, report-only. Revised 2026-11-08 by the
    [compile-speed budget](#decided-2026-11-08-compile-budget) and
    [speed target](#decided-2026-11-08-speed-target): the compile-speed budget is also tracked per
    example; speed and size stay report-only until the owner sets a target against C from measured
    data at the first real showcase (grep, slice 16).
  - *JSON schema.* A frozen, versioned JSON schema for diagnostics and facts output, with golden
    tests, starts with the first front-end output.
- <a id="decided-2026-11-07-tracking"></a>**Where these decisions and their work are tracked** (owner,
  2026-11-07: "ok let's add all this right? where is the best place? should we track also in docs and roadmap or changelog?", after the coordinator's table of a home and a gate for each item). One home per
  fact, and no new documents:
  - `docs/decisions.md` holds the decision and the owner's quote;
  - `ROADMAP.md` holds the work and its slice and, for each item, its home (spec or tooling) and its
    gate;
  - `changelog.d/` holds what landed, written at landing time;
  - the Lean spec holds the language meaning: the stack-bound claim and the budget refusal, the
    entropy capability and its premise, the trusted-premise list, and the diagnostics and facts
    types as the source of the JSON schema;
  - `Concrete/README.md` and `required-checks.txt` hold the gate list, and the check scripts and CI
    enforce it.
  The gates are: reproducibility (two directories, two machines, hashes compared); stack (the
  final-artifact bound against the claim); a trusted-base golden; the fuzzer (short in CI, long
  nightly on concrete-ci-2); ASan (UBSan dropped 2026-11-08, [row](#decided-2026-11-08-ubsan)); speed and size, report-only; and the JSON schema
  generated from the Lean types, with goldens. All of them join `required-checks.txt` when the
  compiler lands on main.
- <a id="decided-2026-11-07-cleanup"></a>**The documentation and tooling cleanup** (owner,
  2026-11-07: "ok go ahead all yes then as you said right", approving the Codex/Kimi cleanup list).
  This answers whether that cleanup may proceed; it does not perform it. The approved scope is:
  simplify `AGENTS.md` by dropping the legacy-only `/file-bug`, `/fix-bug`, ledgers and campaigns;
  make `CLAUDE.md` a one-line import of `AGENTS.md`; simplify `SELF_HOSTED_RUNNERS.md`, `LANDING.md`,
  `ConcreteSpec/README.md`, `README.md`, `ROADMAP.md` (the dead `check_roadmap.sh` reference and
  "when wip/philosophy lands") and the `PHILOSOPHY.md` opening link; remove legacy handling from
  `train.sh`, `bot.sh`, `resolve_conflicts.py` and `gates_remote.sh`, including the false reuse
  claim; fix the stale parts of `.claude/commands/land.md` and `creview.md`; refresh proposals
  `IDEAS.md`, `MERGED.md` and `SPARK.md`; fix
  `changelog.d/2026-11-06-facts-report-readers.md` now that model-first reading is decided; remove
  the dead `prepush_record.sh` and `treestate.sh`; delete `scripts/land/legacy_move.sh` and
  `move_prereqs.py`, leaving them in git history, and the empty `required-checks-transition.tsv`,
  updating the inventory, retention and `legacy_frozen` diagnostics.
- <a id="decided-2026-11-07-foundation-first"></a>**The foundation first, then per slice** (owner,
  2026-11-07: "ok to option b then for freeze the foundation>?", answering what of the spec is
  written before the freeze with option (b), the foundation then per slice). Before slice 1 builds
  on it, the shared foundation is fully written in the Lean spec and frozen: types, values and
  layout, ownership and places, capabilities and grants, outcomes and traps, the step model's shape,
  and the diagnostics and facts types. Each later slice adds its own rules on top of that foundation
  without rewriting it. Changing a frozen foundation definition is an owner decision: the earlier
  proofs are re-run and the change is recorded here. This answers the scheduling question S1 of the
  [spec plan](proposals/SPEC_UNIFICATION.md#51-answered-scheduling-questions-coordinator-2026-11-06),
  which had proposed writing every slice's spec side before the freeze. What the foundation contains
  is the [next row](#decided-2026-11-08-foundation).
- <a id="decided-2026-11-08-foundation"></a>**The Lean foundation: contracts C1–C10 and the answers to
  its questions** (owner, 2026-11-08: "ok all recommended", answering every question of the
  [foundation proposal](proposals/FOUNDATION.md), draft 3, with its recommendation; the proposal was
  reviewed by Codex, Kimi and agy in four rounds and by Claude, and its last edit was checked by Codex
  and Kimi). The foundation is ten contracts, each an interface with its laws, written in the Lean
  spec ([C1 execution, calls and cleanup](proposals/FOUNDATION.md#c1-execution-calls-and-cleanup),
  [C2 scalars, failure and arithmetic](proposals/FOUNDATION.md#c2-scalars-failure-and-arithmetic),
  [C3 target, layout and representation](proposals/FOUNDATION.md#c3-target-layout-and-representation),
  [C4 byte memory and value validity](proposals/FOUNDATION.md#c4-byte-memory-and-value-validity),
  [C5 dynamic borrow, brands and authority](proposals/FOUNDATION.md#c5-dynamic-borrow-brands-and-authority),
  [C6 observations, environment and concurrency extension](proposals/FOUNDATION.md#c6-observations-environment-and-concurrency-extension),
  [C7 secret leakage and accounting](proposals/FOUNDATION.md#c7-secret-leakage-and-accounting),
  [C8 evaluator adequacy and termination](proposals/FOUNDATION.md#c8-evaluator-adequacy-and-termination),
  [C9 identities, primitive contracts, evidence and ghost erasure](proposals/FOUNDATION.md#c9-identities-primitive-contracts-evidence-and-ghost-erasure),
  [C10 frames and ABI](proposals/FOUNDATION.md#c10-frames-and-abi)), with the
  [pipeline and validation contract](proposals/FOUNDATION.md#3-pipeline-and-validation-contract)
  they serve. The rules themselves live only in the Lean spec; ROADMAP R-0607 to R-0616 hold the
  work, each with its home and gate. The answers, numbered as in the proposal (questions 12 and 13
  were removed as already decided by OD106 and by Q2.3 and Q3.8):
  - <a id="foundation-q1"></a>*Question 1*, [scope](proposals/FOUNDATION.md#q1): the interface and law boundary
    of C1–C10 is approved. The foundation is frozen only after its Lean implementation, its kernel
    proofs, its interaction tests, review by the four models and the owner's acceptance.
  - <a id="foundation-q2"></a>*Question 2*, [state](proposals/FOUNDATION.md#q2): one hybrid state, structured
    places for safe typed storage plus byte and provenance blocks, materialized only on raw
    address-taking, `expose` or passing an address to foreign code (C4).
  - <a id="foundation-q3"></a>*Question 3*, [target profiles](proposals/FOUNDATION.md#q3): read-only profiles
    separate address width, pointer representation, length width, byte order and address spaces.
    The existing 64-bit little-endian profile is unchanged. This generalizes Q3.7, Q3.9 and Q3.10
    and OD126's profile (noted at each).
  - <a id="foundation-q4"></a>*Question 4*, [enum layout](proposals/FOUNDATION.md#q4): the existing profile's
    `i32` enum tags stay for now; compact tags are decided at the layout slice.
  - <a id="foundation-q5"></a>*Question 5*, [niches](proposals/FOUNDATION.md#q5): option (b), tagged layout now
    and no niches; a future niche only by owner decision.
  - <a id="foundation-q6"></a>*Question 6*, [release context](proposals/FOUNDATION.md#q6): release-context
    erasure only with a preservation proof (noted at Q1.7).
  - <a id="foundation-q7"></a>*Question 7*, [`usize`](proposals/FOUNDATION.md#q7): option (c), the `u64` meaning
    everywhere per Q3.5, with proved narrower representations where bounds justify them. No source
    `usize` or `isize` is added.
  - <a id="foundation-q8"></a>*Question 8*, [native image](proposals/FOUNDATION.md#q8): R-0505's later
    native-image closure and Q8.1's conditional endpoint stay. Amended 2026-12-09 by the
    [owner's decision](#decided-2026-12-09-final-image-checker): the image theorem and checker move
    into slice 0 under R-0754, for each target the owner requires before slice 0 closes
    (aarch64-linux only, [2026-12-10](#decided-2026-12-10-libc-target); LLVM images [move to slice 1](#decided-2026-12-16-llvm-images-slice1),
    2026-12-16); images the checker has not accepted keep
    the conditional endpoint, and R-0505 keeps the later native-profile obligations.
  - <a id="foundation-q9"></a>*Question 9*, [trap kinds](proposals/FOUNDATION.md#q9): the trap kind names and
    their renderings are decided before the first slice that prints them.
  - <a id="foundation-q10"></a>*Question 10*, [columns](proposals/FOUNDATION.md#q10): source columns count bytes,
    and a tab counts one byte, with conformance tests (noted at the
    [trap line](#decided-project-runtime-2026-11-06)).
  - <a id="foundation-q11"></a>*Question 11*, [UTF-8 failures](proposals/FOUNDATION.md#q11): their classification
    is deferred to the text slice.
  - <a id="foundation-q14"></a>*Question 14*, [entropy](proposals/FOUNDATION.md#q14): its grant shape is deferred
    to slice 6.
  - <a id="foundation-q15"></a>*Question 15*, [struct invariants](proposals/FOUNDATION.md#q15): the SPARK exposure
    definition is in the spec before the freeze; the source feature comes at slice 17.
  - <a id="foundation-q16"></a>*Question 16*, [registries](proposals/FOUNDATION.md#q16): lawful extensible
    registries; an unknown operation is refused (noted at Q7.1, Q7.10 and Q9.7).
  - <a id="foundation-q17"></a>*Question 17*, [qualification](proposals/FOUNDATION.md#q17): the decided
    backend-order equality stays, plus a per-native-trace Core refinement check;
    allocation-dependent observations are decided at slice 24.
  - <a id="foundation-q18"></a>*Question 18*, [`Secret<T>`](proposals/FOUNDATION.md#q18): `Secret<T>` has `T`'s
    layout (noted at the [information-flow decision](#decided-project-infoflow-2026-11-06)).

  *Revisions of decided rows*, as the proposal's [revision register](proposals/FOUNDATION.md#4-revision-register)
  states them:
  - **OD126; Q3.7, Q3.9, Q3.10** (question 3): the address and profile interface is generalized,
    preserving the provenance rules and the zero-byte exception; the existing 64-bit little-endian
    profile is unchanged, including Q3.10's `base + size ≤ 2^64−1` one-past bound. Any generalized
    profile needs an analogous checked bound.
  - **Q1.7** (question 6): proved release-context erasure, including owning Text where applicable;
    no unconditional one-pointer claim.
  - **Q7.1, Q7.10; Q9.7** (questions 16 and 14): lawful registry instances rather than a permanently
    closed inventory; the existing grant contracts are preserved. Entropy details are deferred.
  - Retained without revision: Q3.5 and its dependents (Q1.11, Q2.4, Q4.6, TYPE-19, FFI-7) keep
    the `u64` semantics and permit only proved narrower representations (question 7); OD126 and
    FFI-7's `i32` enum tags (question 4); Q8.1, the early-evidence decision and R-0505 (question 8);
    the natural native struct layout of the [runtime decision](#decided-project-runtime-2026-11-06),
    which supersedes FFI-7/10's unspecified-layout prose, with the `repr` restrictions retained.
- <a id="decided-2026-11-08-eleven"></a>**Eleven plan and process decisions** (owner, 2026-11-08: "ok
  go ahead with all the decisions", approving the coordinator's list of eleven, each as
  recommended). The process rules (items 4, 6, 7 and 8) are stated in [AGENTS.md](../AGENTS.md#rules);
  the work is in ROADMAP.
  1. <a id="decided-2026-11-08-ubsan"></a>*UBSan leaves the slice-0 gates; ASan stays.*
     UndefinedBehaviorSanitizer instruments C at clang's front end, so on LLVM IR input it checks
     nothing; a gate that cannot fail is not kept. This revises the
     [early-evidence](#decided-2026-11-07-early-evidence) and [tracking](#decided-2026-11-07-tracking)
     rows (R-0301).
  2. <a id="decided-2026-11-08-adapter"></a>*A complete adapter theorem.* The BIR → LCB-IR adapter
     theorem is complete: an adapter error produces no artifact, and success implies correctness.
     This retires the adapter premise (R-0579).
  3. <a id="decided-2026-11-08-landing-shrink"></a>*Smaller landing scripts.* Keep the train, its
     review leg, the gates and the `legacy/` protection; drop the landing bot, notify, install-bot,
     the systemd units and duplicate helpers; the old copies move to `legacy/` (R-0617).
  4. <a id="decided-2026-11-08-quota"></a>*Claude's quota goes to the critical path:* the spec, slice 0
     and the front end. Mechanical work goes to Codex and Kimi as writers.
  5. <a id="decided-2026-11-08-front-end"></a>*The front end starts now.* The lexer and the LL(1)
     parser are written now, in parallel with the foundation (R-0620); since the later answer "ok do
     the written grammar", the parser waits for the owner-approved written grammar and its Lean
     judgment ([written grammar](#decided-2026-11-08-written-grammar), R-0622).
  6. <a id="decided-2026-11-08-one-writer"></a>*One writer for `docs/decisions.md` and `ROADMAP.md`
     at a time;* other workers send it their records.
  7. <a id="decided-2026-11-08-review-caps"></a>*Review rounds capped by risk:* docs and roadmap 2,
     scripts 3, compiler and spec 5 (R-0618). At most 3 for every item since the
     [2026-12-14 coordinator rule](#decided-2026-12-14-review-rounds).
     See the [2026-11-20 rule for blocking tooling findings](#decided-2026-11-20-tooling-review-risk).
  8. <a id="decided-2026-11-08-clones"></a>*One clones folder:* every branch's clone is
     `~/projects/clones/<branch>`, removed after the branch lands (R-0619).
  9. <a id="decided-2026-11-08-no-libc"></a>*A no-libc runtime* on the proven path comes as a later
     slice, around slices 24–25; until then libc stays a named premise (R-0621).
  10. <a id="decided-2026-11-08-compile-budget"></a>*A compile-speed budget,* tracked per example and
      report-only like binary size (R-0550).
  11. <a id="decided-2026-11-08-f7"></a>*The termination wording* (ISS-0014 F7): "every function has
      termination evidence with its premises, or a report naming the explicitly permitted
      unresolved obligations". It replaces "termination is known beforehand", which overstated what a
      d-site permission establishes, in the [no-hidden-traps row](#decided-project-no-hidden-traps),
      README.md, PHILOSOPHY.md and the pending no-hidden-traps changelog fragment.
- <a id="decided-2026-11-08-std-table"></a>**A std-per-slice table, no user-guide chapters for now, the written grammar and the speed target**
  (owner, 2026-11-08: "ok let's do 2, for now let's not do 3"). Item 2 is approved: `ROADMAP.md`
  gets a table of which standard-library module arrives in which slice, with its spec contract, its
  std source, its proof status and the showcases that need it
  ([table](../ROADMAP.md#std-per-slice)). Item 3, a user-guide chapter per slice, is not done for
  now; it has no roadmap item. Item 1 was then approved (owner, 2026-11-08: "ok do the written
  grammar"): <a id="decided-2026-11-08-written-grammar"></a>before the parser is built, the full
  surface grammar is written down for the owner's review, every construct with its decided row and
  the open spellings flagged; after approval it is encoded in Lean as the independent grammar
  judgment (row Q8.3), and only then is the parser built against it (R-0622). Item 4 was approved
  too (owner, 2026-11-08: "and yes speed target is fine"):
  <a id="decided-2026-11-08-speed-target"></a>speed and size stay report-only until the first real
  showcase (grep, slice 16); then a performance target against C is set from measured data, as an
  owner decision (R-0623).
- <a id="decided-2026-11-08-capabilities-kept"></a>**Capabilities stay as decided: `with(...)` permission
  sets plus grant values** (owner, 2026-11-08: "i don't see an isue with noisier if it's clearer").
  This confirms the existing design with no revision: the [authority rules](#decided-2026-11-02-authority)
  and the Q5 and Q7 rows stand as written, and foundation contract C5 is written to them. The
  answer closes a comparison with a capabilities-as-values-only (object-capability) model, in
  which all four reviewing models recommended keeping today's design, because `with(...)` is the
  checked ceiling in a function's signature when structs own capabilities. Follow-up for the
  allocation slice: whether destroying a collection still needs `with(Alloc)` when its release
  metadata travels with it (R-0624, raised by agy).
- <a id="decided-2026-11-12-char"></a>**`char`: no literal, explicit checked construction**
  (owner, 2026-11-12; primary source: coordinator transcript, verbatim owner quotes).
  After the [November 8 byte-literal answer](#decided-2026-11-08-language-literals),
  the coordinator asked whether to (a) drop `char`, (b) use Rust-style `'a'` for char
  and `b'a'` for byte, (c) add a second literal form for char, or (d) keep `char`
  with no char literal, every char built by an explicit check. The owner asked
  "what is the best option long term and philosophyically" (2026-11-12).
  The coordinator recommended (d); the owner answered "ok do that" (2026-11-12).
  `char` stays; there is no char literal; `'a'` stays an ASCII `u8` byte literal.
  The coordinator then recommended these spellings and contracts:
  - `char::code_point(c: char) -> u32`: always succeeds.
  - `char::from_code_point(n: u32) -> Option<char>`: `None` if `n` is not a Unicode scalar value.
  - `char::from_ascii(b: u8) -> Option<char>`: `None` if `b > 127`.

  Constants follow the same rules as everything else: no special constant rule.
  The owner answered "yes to your recommendations" (2026-11-12).
  **Open, not decided:** SPARK-style preconditions instead of `Option` were explicitly
  left for later; this record does not choose that alternative.
  **Consequence for [OD42](#od42):** with `c: char`, `c < 'z'` does not type-check
  because `'z'` is `u8`. That example is superseded; no replacement example or
  additional comparison rule is inferred.
- <a id="decided-2026-11-08-language"></a>**Language answers of 2026-11-08** (owner:
  "record, yes to all recommended"; [primary excerpts](archive/owner-language-2026-11-08/OWNER_QUOTES.md#language-approval-and-qualification)).
  The [verified recovery](#decided-2026-11-08-recovered) records the owner-shown
  recommendations and primary replies, including the historical 29-item list and the 59-item list.
  Only the [explicit remaining queue](#decided-2026-11-08-recovery-queue) lacks sufficient
  source-backed disposition (ISS-0065). Recovered older proposals reopened on November 9
  remain superseded; this recording does not make them current.
  - <a id="decided-2026-11-08-removed-words"></a>*Removed words* (items 7, 11 and 40;
    owner: "i prefer fully gone, self and as are irrelevant from what i see", then
    "record, yes to all recommended"; [source](archive/owner-language-2026-11-08/OWNER_QUOTES.md#language-approval-and-qualification)).
    Receivers and every special use of `as` are removed. `self` and `as` are ordinary identifiers,
    not reserved words. Obsolete forms get ordinary parse or resolution errors, not a dedicated
    diagnostic. Item 40's added or retained reservations are `spec`, `by`, `kept`, `Self`, `while`
    and `Entropy`; the verified [item-40 source](#recovered-59-40) names the dropped
    reservations as `in`, `newtype`, `union`, `total`. This is not the full keyword table.
    This decision left the replacement spellings open. The [2026-11-27 ballot, Q9](#decided-2026-11-27-token-ballot) subsequently settled the scoped borrow spelling.
  - <a id="decided-2026-11-08-imports-qualified"></a>*Imported uses* (item 11(b); owner:
    "i like 3"; [source](archive/owner-language-2026-11-08/OWNER_QUOTES.md#language-approval-and-qualification)).
    Imports stay item lists, preserving [MOD-2](../legacy/docs/spec/modules.md#MOD-2) and
    [OD139](#od139). Every imported item is used through its
    module's last segment in values, types, patterns and theorem paths, never bare. Same-module
    declarations and builtin types remain bare. Equal item names from different modules are
    allowed, revising [MOD-3](../legacy/docs/spec/modules.md#MOD-3); equal last module segments
    and locals shadowing those segments are refused. The source's import declaration is
    illustrative. The [November 27 ballot](#decided-2026-11-27-token-ballot) fixes the declaration spelling.
  - *Historical slice-0 approval* (item 5; owner: "record, yes to all recommended";
    [source](archive/owner-language-2026-11-08/OWNER_QUOTES.md#language-approval-and-qualification)).
    This included the earlier slice-0 commit `0e2950e7`, not any later candidate. The later
    answer (excerpt: "sign off ea5181b5") superseded it for slice 0
    with `ea5181b535fd2983abfcafe31b3ff7bf59ec6439`
    ([source](archive/owner-language-2026-11-08/OWNER_QUOTES.md#later-slice-0-sign-off)).
  - <a id="decided-2026-11-08-process"></a>*Review implementation.* The later landed
    [review-cap and sign-off implementation](REVIEW.md#the-cap) is documented there.
    The [recovered process recommendations](#decided-2026-11-08-recovered-59) supply
    owner evidence; implementation alone is not evidence of approval.
  - <a id="decided-2026-11-08-language-literals"></a>*Later literal answers* (owner,
    15:08 UTC: "ok but i said already all yes based on the best long term reviews of each agent and what we said before right?";
    15:31:48 UTC: "okay with your decisions";
    [15:08 source](archive/owner-language-2026-11-08/OWNER_QUOTES.md#2026-11-08-1508-utc-owner-verbatim-answering-the-29-questions),
    [15:31 source](archive/owner-language-2026-11-08/OWNER_QUOTES.md#2026-11-08t153148z-owner-verbatim)).
    The first answer approves ASCII `u8` single-quoted byte literals; the second approves their
    exact six escapes and printable-ASCII raw content, the raw-scalar restrictions in strings, TAB permitted in comments,  lowercase base prefixes and
    hex digits, exactly eight integer suffixes on every base, and malformed
    adjacent text refused as one token. These lexical definitions live in
    [Surface0](../ConcreteSpec/Spec/Surface0.lean); the already-landed string escape table is
    separate from the byte escape table. This record links to those definitions rather than
    maintaining a second lexical specification.
    Complementary suffix typing revises [OD31](#od31), [OD138](#od138) and
    [Q6.2](#decided-2026-11-05-q6-2-fields): a suffix is required without an expected-type
    position and refused with one; the struct example becomes `S { a: 200 }`.
    [OD48](#od48)’s loop-bound consequence is derived from that rule, not an
    owner-named revision.
    ASCII byte literals supersede [OD137](#od137)'s character-literal description.
    Revised 2026-11-12: the char-literal follow-up is resolved by the
    [char decision](#decided-2026-11-12-char). The [November 27 ballot](#decided-2026-11-27-token-ballot) records the Slice 2 literal revisions.
  - <a id="decided-2026-11-08-help"></a>*Slice-0 CLI* (owner, 15:08 UTC:
    "ok but i said already all yes based on the best long term reviews of each agent and what we said before right?";
    [source](archive/owner-language-2026-11-08/OWNER_QUOTES.md#2026-11-08-1508-utc-owner-verbatim-answering-the-29-questions)).
    `help` is included now; `run` is not. This revises the
    [slice-0 surface](#decided-slice0-surface-2026-11-06).
  - <a id="decided-2026-11-08-constants"></a>*Constant initializers* (owner, 15:08 UTC:
    "ok but i said already all yes based on the best long term reviews of each agent and what we said before right?";
    [source](archive/owner-language-2026-11-08/OWNER_QUOTES.md#2026-11-08-1508-utc-owner-verbatim-answering-the-29-questions)).
    The initializer grammar is closed, with fallible primitive operations and no calls, loops
    or effects. Every initializer is evaluated; success is kernel-checked and fuel exhaustion
    refuses. This revises TYPE-22 and the constant-evaluation portions of Q6.4 and Q6.6.
  - <a id="decided-2026-11-08-c9-identities"></a>*C9 identity* (owner, 15:31:48 UTC:
    "okay with your decisions"; [source](archive/owner-language-2026-11-08/OWNER_QUOTES.md#c9-identity)).
    `FunctionRelativeKey` is a structured path of construct-kind/name segments. Unnamed items
    use an ordinal among same-kind siblings under the nearest named ancestor, with an optional
    user label to pin one; no raw child indices. `PackageId` has structured name and version,
    without a content hash (that belongs to artifact identity); equal names and versions from
    different origins are refused at load, consistent with [OD44](#od44). A premise category
    requires a decided row, the schema is versioned, unknown categories are refused, and there
    is no open-string escape hatch. Existing work: [R-0615](../ROADMAP.md#r-0615).
    The source's Codex login approval is operational permission, not a language decision.
    <a id="decided-2026-11-27-c9-siblings"></a>**Revision, 2026-11-27.** The owner delegated
    this revision with “please talk with agy and codex to decide these things, just tell me at the end what you guys decide. always do what is the best long term play”
    and added “make sure everything is LL1 and very clear and the best long term thing”.
    Claude, Codex and agy unanimously chose numbering per immediate parent. Each path segment
    carries its construct kind. A named child emits its name and consumes no ordinal. An unnamed
    child consumes one slot among its parent's unnamed children of that kind, starting at zero.
    A pinned child emits its label in place of the ordinal. The stable key carries the owner and
    every segment. Inserting a child can therefore increment only later unpinned sibling ordinals
    of that kind. Descendants retain the path below their sibling's segment. This revises the
    November 8 ordinal scope. In the Slice 0 AST-to-Core handoff, `earlyPayload` now issues
    evidence keys by this rule while retaining the operation ID for lexical lookup. This is
    the C9 revision to the frozen [stage interface](compiler/STAGE_INTERFACES.md).
  - <a id="decided-2026-11-08-spelling-round"></a>*The spelling round* (owner: "i like 3";
    the accompanying record says "Exact spelling in the spelling round";
    [source](archive/owner-language-2026-11-08/OWNER_QUOTES.md#language-approval-and-qualification)).
    See [imported uses](#decided-2026-11-08-imports-qualified) for the import spelling's
    disposition. Other unverified examples in the archived transcription do not decide
    spellings. The separately approved
    [written-grammar work](#decided-2026-11-08-written-grammar),
    [R-0622](../ROADMAP.md#r-0622), collects open spellings for approval.
    This does not reopen `::` ([OD151](#od151)), `-> Unit` ([OD157](#od157)),
    loops ([OD47](#od47)), `defer` ([Q9.8](#core-q9-8)), `kept` and `Kept<H>`
    ([Q3.12](#core-q3-12)), the six reservations above, or the later literal answers.
    [OD96](#od96) decides foreign link-name signature agreement, not a general attribute spelling set.
  - <a id="decided-2026-11-08-language-revisions"></a>*Revision register.* Each affected
    historical row below identifies the part changed by the
    [removed-word answer](#decided-2026-11-08-removed-words),
    [imported-use answer](#decided-2026-11-08-imports-qualified), or
    [literal answers](#decided-2026-11-08-language-literals). The remaining substance of those
    rows continues to govern. The CLI and constant revisions are recorded above.
  - <a id="decided-2026-11-08-source-evidence"></a>*Source rules and authority limits.*
    [Item 30](#recovered-59-30) now has primary recommendation and approval provenance.
    [Surface0](../ConcreteSpec/Spec/Surface0.lean) cites it for UTF-8 and source-text rules.
    Its wider U+FEFF exclusion and bare-CR comment termination remain unverified authority
    claims, explicitly [queued](#decided-2026-11-08-recovery-queue); ISS-0064 remains open.
    No Lean semantics change. The spec remains PROPOSED until the Core freeze.

  *Related existing work:* [R-0618](../ROADMAP.md#r-0618) covers review caps and
  exact-commit sign-off. ISS-0065 tracks missing approvals; ISS-0064 tracks the Lean citations.


- <a id="decided-2026-11-08-recovered"></a>**Primary approvals recovered 2026-11-13.**
  Authorized by the owner on 2026-11-13 ("1. yes and 2 a"). All quotations below
  were checked against the primary JSONL, not against implementation or the recovery report.
  Transcript for every L-number below:
  `~/.claude/projects/-home-unbalancedparen-projects-concrete2/e2c54e65-31b5-4145-8101-c2d7b071b97e.jsonl`.
  Times are the source entry's UTC timestamps. Recommendations are assistant text;
  answers are owner plain-text user messages or explicitly identified human queued commands
  (`attachment.type: queued_command`, `attachment.prompt`, human origin). Task notifications
  are not owner answers. When several asks are pending, a blanket reply is recorded in that
  context; an item-specific reply is evidence only for the item it names.
  A blanket reply is not a separate per-item reply. Recovery records only the shown text;
  references such as "as proposed" do not recover an unshown proposal.

  <a id="decided-2026-11-08-recovered-29"></a>**The 29 answers.** The full recommendations
  were shown at L124574, 2026-11-08T15:05:01.527Z; the final compact restatement
  at L124693, 2026-11-08T15:08:10.131Z is also reproduced per item.
  The owner answered all of them at L124708, 2026-11-08T15:08:56.319Z:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  The final restatement also presented a separate Decision 2, sign-off of exactly
  `e997548d`, and L124700 kept both decisions pending. The reply above is a blanket
  reply to that context, not 29 separate answers; no executed sign-off is claimed here.

  No earlier literal "all yes" is recovered. The owner's reference to an earlier approval
  is not used as evidence of another utterance.

  <a id="recovered-29-1"></a>**29-list item 1: RECOVERED.**

```text
1. **Yes:** when Codex wrote a branch, Kimi or agy reviews it, never Codex itself. This is what's blocking the lexer and the C1 and C5 fixes.
```

  Final restatement:

```text
1. When Codex wrote a branch, Kimi or agy reviews it instead of Codex. This unblocks the lexer. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-2"></a>**29-list item 2: RECOVERED.**

```text
2. **Yes:** the operator and punctuation list is closed, and adding a token later takes an explicit revision.
```

  Final restatement:

```text
2. The operator and punctuation list is closed. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-3"></a>**29-list item 3: RECOVERED.**

```text
3. **`'a'` is the ASCII byte `97u8`.** It has its own small escape list, and anything non-ASCII is refused. Tests pin down both the literal and how it's told apart from labels.
```

  Final restatement:

```text
3. `'a'` is the ASCII byte 97, and anything non-ASCII is refused. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-4"></a>**29-list item 4: RECOVERED.**

```text
4. **No raw tabs or control characters inside strings;** write `\t` instead.
```

  Final restatement:

```text
4. Strings may not contain raw tabs or control characters; write `\t`. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-5"></a>**29-list item 5: RECOVERED.**

```text
5. **Numbers:**
   - suffixes such as `200u8`;
   - prefixes `0x`, `0b` and `0o`;
   - no `_` separators;
   - typos like `123u9` are refused.
```

  Final restatement:

```text
5. Numbers: `200u8`, `0x`/`0b`/`0o`, no `_`, and `123u9` is refused. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-6"></a>**29-list item 6: RECOVERED; recovered evidence superseded by the November 9 reopening (not current).**

```text
6. **The compiler accepts a stated part of the spec,** with proofs. We don't cut the spec down.
```

  Final restatement:

```text
6. Slice 1 implements a stated part of the spec, without cutting the spec down. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.
  Current authority: [November 9 reopening](#decided-2026-11-09-older-proposals); bring the full proposal before deciding.

  <a id="recovered-29-7"></a>**29-list item 7: RECOVERED; recovered evidence superseded by the November 9 reopening (not current).**

```text
7. **Consuming a value is written `move t`.**
```

  Final restatement:

```text
7. Consuming a value is written `move t`. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.
  Current authority: [November 9 reopening](#decided-2026-11-09-older-proposals); bring the full proposal before deciding.

  <a id="recovered-29-8"></a>**29-list item 8: RECOVERED; recovered evidence superseded by the November 9 reopening (not current).**

```text
8. **`abort()` appears only as `return abort();`.** It never produces a value and runs no cleanup.
```

  Final restatement:

```text
8. `abort()` is written only as `return abort();` and runs no cleanup. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.
  Current authority: [November 9 reopening](#decided-2026-11-09-older-proposals); bring the full proposal before deciding.

  <a id="recovered-29-9"></a>**29-list item 9: RECOVERED; recovered evidence superseded by the November 9 reopening (not current).**

```text
9. **`Concrete.toml`:** each table gets its own version, the policy is picked by name (for example `profile = "predictable"`), and trusted assumptions get an explicit setting. Version 1 fixes exactly what each named policy means.
```

  Final restatement:

```text
9. Each `Concrete.toml` table has its own version, the policy is chosen by name, and trusted assumptions get an explicit setting. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.
  Current authority: for slices 0 and 1, the [December 6 pin design](#converged-2026-12-06-pin-design); otherwise the [November 9 reopening](#decided-2026-11-09-older-proposals): bring the full proposal before deciding.

  2026-12-06. The [delegated pin design](#converged-2026-12-06-pin-design) governs the
  manifest frame for slices 0 and 1. The [November 9 reopening](#decided-2026-11-09-older-proposals)
  covers the entire recovered item. The [November 22 policy decision](#decided-2026-11-22-explicit-policy-clauses)
  governs policy clauses. Policy and assumption table schemas and versioning beyond slices 0
  and 1 remain owner questions.

  <a id="recovered-29-10"></a>**29-list item 10: RECOVERED; recovered evidence superseded by the November 9 reopening (not current).**

```text
10. **R-0600, the "always aborts" fact, goes in slice 5.**
```

  Final restatement:

```text
10. The "always aborts" fact (R-0600) belongs in slice 5. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.
  Current authority: [November 9 reopening](#decided-2026-11-09-older-proposals); bring the full proposal before deciding.

  <a id="recovered-29-11"></a>**29-list item 11: RECOVERED; recovered evidence superseded by the November 9 reopening (not current).**

```text
11. **NaN:**
    - operations that can create NaN need a proof, or a checked form;
    - arithmetic that does produce NaN gives the one canonical bit pattern;
    - bit conversions, `abs`, `neg` and `copysign` keep the exact bits;
    - `==` follows IEEE, and a separate `bit_eq` compares bits.
```

  Final restatement:

```text
11. NaN:
    - operations that can create NaN need a proof, or a checked form;
    - arithmetic that does produce NaN gives the one canonical bit pattern;
    - bit conversions, `abs`, `neg` and `copysign` keep the exact bits;
    - `==` follows IEEE, and a separate `bit_eq` compares bits.

    (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.
  The additional claim that this chooses S5 option (a) was not shown and is not recovered.
  Current authority: [November 9 reopening](#decided-2026-11-09-older-proposals); bring the full proposal before deciding.

  <a id="recovered-29-12"></a>**29-list item 12: RECOVERED.**

```text
12. **Each file is checked separately,** and checking a file stops at its first error.
```

  Final restatement:

```text
12. Each file is checked separately, and checking a file stops at its first error. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-13"></a>**29-list item 13: RECOVERED.**

```text
13. **Exit codes:**
    - 0 OK;
    - 1 refused;
    - 2 incomplete;
    - 3 usage error;
    - 4 internal error.

    `concrete facts` doubles as the check mode.
```

  Final restatement:

```text
13. Exit codes: 0 OK, 1 refused, 2 incomplete, 3 usage error, 4 internal error. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-14"></a>**29-list item 14: RECOVERED.**

```text
14. **`help` exists now.** `emit`, `trace` and `interp` each arrive once the data they show exists. There's **no `run` command**: building and then executing is the one way to run a program. This revises the slice-0 surface.
```

  Final restatement:

```text
14. `help` exists now, and `emit`, `trace` and `interp` arrive later. There is no `run` command. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-15"></a>**29-list item 15: RECOVERED.**

```text
15. **The formatter has `--check`, `--write` and `--stdin`,** and combining them is refused.
```

  Final restatement:

```text
15. The formatter has `--check`, `--write` and `--stdin`. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-16"></a>**29-list item 16: RECOVERED.**

```text
16. **Yes to `concrete schema` and `concrete capabilities`,** so an agent can discover what the compiler supports.
```

  Final restatement:

```text
16. Add `concrete schema` and `concrete capabilities`. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-17"></a>**29-list item 17: RECOVERED.**

```text
17. **A `[policy]` key sets the minimum proof strength for your own contracts,** and vacuous proofs are rejected.
```

  Final restatement:

```text
17. A `[policy]` key sets the minimum proof strength, and vacuous proofs are rejected. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-18"></a>**29-list item 18: RECOVERED.**

```text
18. **A constant's initializer may use primitive operations that can fail,** inside a closed grammar with no calls, loops or effects.
    - The compiler evaluates every initializer, and the kernel checks that it succeeded.
    - A failure, or running out of evaluation budget, means the constant is refused.
    - `1 + 2` is allowed.
    - This changes the TYPE-22 decision, so it gets recorded.
```

  Final restatement:

```text
18. A constant's initializer may use primitive operations that can fail, but no calls, loops or effects. The kernel checks that its evaluation succeeds, and failure means refusal. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-19"></a>**29-list item 19: RECOVERED.**

```text
19. **A constant may refer to one declared later.** Cycles are refused, and the error shows the chain.
```

  Final restatement:

```text
19. A constant may refer to one declared later, and cycles are refused. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-20"></a>**29-list item 20: RECOVERED.**

```text
20. **Bytes that aren't a whole stored pointer have no pointer meaning.** A named bytes-to-address conversion is added only when a workload needs it.
```

  Final restatement:

```text
20. Bytes that aren't a whole pointer carry no pointer meaning. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-21"></a>**29-list item 21: RECOVERED.**

```text
21. **Confirm the C1 change:** a cleanup step can be refused, and a refused step ends the run.
```

  Final restatement:

```text
21. A cleanup step can be refused, and a refused step ends the run. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-22"></a>**29-list item 22: PARTIAL; queued for owner re-confirmation.**

```text
22. **The std placement plan and O1–O12, as recommended.**
```

  Final restatement:

```text
22. The std placement plan, O1–O12. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.
  Missing: The full std-placement O1–O12 recommendations were not shown; "as recommended" does not recover their substance.

  <a id="recovered-29-23"></a>**29-list item 23: RECOVERED; recovered evidence superseded by the November 9 reopening (not current).**

```text
23. **A safe `replace` at slice 13, and `swap` at slice 15.**
```

  Final restatement:

```text
23. Safe `replace` at slice 13, `swap` at slice 15. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.
  Current authority: [November 9 reopening](#decided-2026-11-09-older-proposals); bring the full proposal before deciding.

  <a id="recovered-29-24"></a>**29-list item 24: RECOVERED.**

```text
24. **A view may lend several of its elements at once for reading only,** never two for writing.
```

  Final restatement:

```text
24. A view may lend several of its elements at once for reading only, never for writing. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-25"></a>**29-list item 25: PARTIAL; queued for owner re-confirmation; recovered evidence superseded by the November 9 reopening (not current).**

```text
25. **The stream interface is one generic function with a capability parameter.**
```

  Final restatement:

```text
25. A stream is one generic function with a capability parameter. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.
  Missing: The owner asked what item 25 meant at L124740, 2026-11-08T15:09:26.525Z. No answer to that question is recovered. The staged slice-18/per-family, slice-20/generic and D4 wording was not shown. Re-confirm the full S3 proposal.
  Current authority: [November 9 reopening](#decided-2026-11-09-older-proposals); bring the full proposal before deciding.

  <a id="recovered-29-26"></a>**29-list item 26: RECOVERED; recovered evidence superseded by the November 9 reopening (not current).**

```text
26. **Walking a structure through borrows uses the decided function pointer plus explicit context.** The design probe at slices 20–21 has the final say.
```

  Final restatement:

```text
26. Walking a structure through borrows uses a function pointer plus an explicit context. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.
  Current authority: [November 9 reopening](#decided-2026-11-09-older-proposals); bring the full proposal before deciding.

  <a id="recovered-29-27"></a>**29-list item 27: PARTIAL; queued for owner re-confirmation.**

```text
27. **Sign off the roadmap sweep `35b489e4`.**
```

  Final restatement:

```text
27. Sign off the roadmap sweep `35b489e4`. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.
  Missing: The final two lists call 35b489e4 a roadmap sweep; the earlier list called it a legacy sweep. The correction came after approval, without an owner re-confirmation. Re-confirm the intended sign-off.

  <a id="recovered-29-28"></a>**29-list item 28: RECOVERED.**

```text
28. **Approve the `main` protection settings in `d6159bf6`.** You apply them on GitHub yourself.
```

  Final restatement:

```text
28. Apply the `main` protection settings in `d6159bf6`; you do this on GitHub yourself. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="recovered-29-29"></a>**29-list item 29: RECOVERED.**

```text
29. **Yes:** sketch the showcase programs before the C1–C10 freeze, to test the design.
```

  Final restatement:

```text
29. Sketch the showcase programs before the spec freeze. (yes)
```

  Owner reply:

```text
ok but i said already all yes based on the best long term reviews of each agent and what we said before right?
```

  Provenance: recommendation L124574 / L124693; owner L124708, 2026-11-08T15:08:56.319Z.

  <a id="decided-2026-11-09-older-proposals"></a>**Current authority for reopened older proposals.**
  The assistant's agreed-list recommendation at L140586, 2026-11-09T19:56:40.977Z included exactly:

```text
- **Older questions** (lifecycle signature, standard-library coverage, slice 1, syntax spellings, NaN): bring the full proposals before deciding.
```

  The owner answered at L140591, 2026-11-09T19:58:06.514Z:

```text
ok too many questions do what all of you agree
```

  Thus 29-list items 6–10 (slice 1), 23, 25, 26 (S1/S3/S4), and 11 through S5
  (NaN) are historical recovered evidence, superseded by this requirement to bring full
  proposals. Recovery does not restore their former current status.

  Forward note: the lifecycle-signature question is answered by the
  [November 13 lifecycle-refusal decision](#decided-2026-11-13-lifecycle-refusal).
  The other reopened questions retain their existing status.

  <a id="decided-2026-11-08-recovered-59"></a>**The 59-item list.** Recommendations last shown
  in full at L119002, 2026-11-08T04:03:06.062Z. The owner answered at L119110, 2026-11-08T04:05:31.772Z
  (human queued command, `attachment.type: queued_command`, `attachment.prompt`):

```text
record, yes to all recommended
```

  Items 11 and 40 also carry the later owner-shown changes and owner qualification below.

  <a id="recovered-59-1"></a>**59-list item 1: RECOVERED.**

```text
1. When a branch reaches its review-round cap, you can approve one exact commit after all three models have reviewed it, and that approval is recorded.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-2"></a>**59-list item 2: RECOVERED.**

```text
2. A branch that mixes classes gets the highest cap.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-3"></a>**59-list item 3: RECOVERED.**

```text
3. There will be one review round on where each std item lives.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-4"></a>**59-list item 4: RECOVERED.**

```text
4. The trap names are `overflow`, `division_by_zero`, `invalid_shift`, `out_of_bounds`, `invalid_range` and `abort`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-5"></a>**59-list item 5: RECOVERED.**

```text
5. Slice 0 lands now.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-6"></a>**59-list item 6: RECOVERED.**

```text
6. Dot method calls are removed. You write `Type::f(x)` or `Trait::f(x)`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-7"></a>**59-list item 7: RECOVERED.**

```text
7. `self`, `&self` and `&mut self` are removed in favour of a typed first parameter. There is still exactly one Destroy protocol.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-8"></a>**59-list item 8: RECOVERED.**

```text
8. Constructors always write `field: value`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-9"></a>**59-list item 9: RECOVERED.**

```text
9. Patterns always write `field: binder`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-10"></a>**59-list item 10: RECOVERED.**

```text
10. Exact (mathematical) arithmetic in contracts is marked explicitly, e.g. `math { … }`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-11"></a>**59-list item 11: RECOVERED.**

```text
11. `as` is removed entirely, pending round 4:
    - casts become one named lossless conversion;
    - imports can't be renamed;
    - a borrow is written `borrow v = x { … }`;
    - an unpack is written `unpack x = p { … }`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).
  The final follow-up approval ask (L119060, 2026-11-08T04:04:18.088Z) replaced the item-11 recommendation with full removal of `as`:

```text
Yes, I recommend it. All three reviewers now agree on every item. The only part still under review is the import fix (round 5), and the most it can change is that one item.

To start, I need from you:
1. **Approve the list:** all 59 items as recommended, with item 11 as "remove `as` entirely".
2. **`self` and `as`:** reserved with no use, which I recommend, or fully gone.
3. **Slice 0:** go to land it.

The import detail in item 11b stays pending until round 5 is back; if the reviewers raise a problem, I'll bring you that one choice with examples.

Once you approve, the work goes in this order:
1. **Record now.** The spec worker writes your answer word for word and every decision into `decisions.md`, with each revised row named, and the work into ROADMAP. That's one branch through the normal train, after the branches already queued.
2. **Spec now, for the foundation-level rules.** These are the trap names, `out_of_bounds`, constants computed at compile time and Copy-only, the dead-store refusal, the `#[depends]` check, the math boundary in contracts, and receivers as typed first parameters. They go into the C1–C10 Lean work already under way, before the freeze.
3. **The spelling round next.** Exact names and punctuation come to you as before/after code: the conversion function, the move-out, `math { }`, the output and append functions, import punctuation and the item-59 sub-rules. The grammar is encoded in Lean only after you approve those.
4. **Then the parser,** built against the Lean grammar and proven to match it.

Just answer "yes, all recommended, reserved, land slice 0", or tell me which parts to change.
```
  Import qualification was separately answered by the owner at L119176, 2026-11-08T04:07:58.873Z:

```text
i like 3
```
  The options actually shown (L119171, 2026-11-08T04:07:42.215Z) were:

```text
All three reviewers rejected my recommendation (option 2). Their objection is right: under option 2, adding one import elsewhere in a module would force rewriting existing bare uses, so how a name is written would depend on something far away.

Codex and Kimi pick option 3; agy picks option 1. This is your decision, item 11b. With `as` gone there is no renaming, so the question is how code uses two imported items that share a name.

**Option 1: refuse the clash.**

```con
import std::json::{parse};
import std::csv::{parse};      // error: `parse` imported twice
```

A module can't use both `parse` functions. You split the code into two modules, one per format. Names are always bare: `parse(s)`, `Vec<u8>`.
- **For:** the simplest rule, one bare form, and every name means one thing in a module (agy).
- **Against:** a naming accident forces you to restructure your code.

**Option 3: always qualify by the module.**

```con
import std::json::{parse};
import std::csv::{parse};
import std::vec::{Vec};

fn load(a: vec::Vec<u8>, b: vec::Vec<u8>) {
    let x: json::Value = json::parse(a);
    let y: csv::Table  = csv::parse(b);
}
```

Every imported item is written `module::name` everywhere, never bare. Items defined in the same module stay bare.
- **For:** you see where every name comes from at the point of use, which is the "know everything" goal. There is only one form, clashes can't happen, and adding an import never changes other code (Codex, Kimi).
- **Against:** it's noisier everywhere, especially in types (`vec::Vec<u8>`, `option::Option<T>`). Builtin types such as `u8` and `bool` stay bare.

Two details of option 3 that would come in the spelling round:
- If two imported modules share a last segment (`a::util` and `b::util`), the clash is refused, as in option 1. That should be rare.
- A local variable named like a module (`let json = …`) is refused. This follows from the existing no-shadowing rule.

**I now recommend option 3.** You've said verbosity is fine when it's clearer, and option 3 is the most transparent choice that never forces you to restructure code. Option 1 is cleaner to read, but it lets a name collision dictate your module layout.

Which do you want: 1 or 3?
```

  <a id="recovered-59-12"></a>**59-list item 12: RECOVERED.**

```text
12. The consuming `*h` is replaced by a named move-out.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-13"></a>**59-list item 13: RECOVERED.**

```text
13. Assertions are always written `assert(e);`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-14"></a>**59-list item 14: RECOVERED.**

```text
14. Link and export names are written `#[link_name("sym")]` and `#[export_name("sym")]`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-15"></a>**59-list item 15: RECOVERED.**

```text
15. Imports use `::`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-16"></a>**59-list item 16: RECOVERED.**

```text
16. `char` is removed. Use `u8` plus explicit UTF-8 operations.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-17"></a>**59-list item 17: RECOVERED.**

```text
17. The `print`, `println` and `append` builtins are removed:
    - output becomes ordinary calls with Console;
    - append becomes an ordinary call under `with(Alloc)`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-18"></a>**59-list item 18: RECOVERED.**

```text
18. Every local has a written type, and every function has a result arrow, including `-> Unit`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-19"></a>**59-list item 19: RECOVERED.**

```text
19. OrderedMap only for now. HashMap waits until the KV store measures a need.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-20"></a>**59-list item 20: RECOVERED.**

```text
20. Process is removed if an audit of the foreign declarations shows nothing needs it.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-21"></a>**59-list item 21: RECOVERED.**

```text
21. `defer` keeps late reads.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-22"></a>**59-list item 22: RECOVERED.**

```text
22. Handwritten bodyless functions are refused. Compiler-generated interfaces, traits and `extern` keep theirs.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-23"></a>**59-list item 23: RECOVERED.**

```text
23. Packed structs are removed until a real foreign ABI needs them.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-24"></a>**59-list item 24: RECOVERED.**

```text
24. Local `assume` is removed only after its replacement is shown working.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-25"></a>**59-list item 25: RECOVERED.**

```text
25. Function values are kept: function pointer plus explicit context.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-26"></a>**59-list item 26: RECOVERED.**

```text
26. Constants are computed at compile time, their values are Copy, and the allowed operations are defined first.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-27"></a>**59-list item 27: RECOVERED.**

```text
27. Value-producing `if`/`match`, both proof scopes, and existential brands are kept.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-28"></a>**59-list item 28: RECOVERED.**

```text
28. An optional checked annotation `#[depends(result <- a, b)]` is added.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-29"></a>**59-list item 29: RECOVERED.**

```text
29. A dead store to a `mut` local is refused.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-30"></a>**59-list item 30: RECOVERED.**

```text
30. Source is UTF-8, comments are `//` only, and there are no block comments, byte-order mark, shebang or NUL bytes.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).
  Earlier fuller recommendation (L118703, 2026-11-08T03:38:31.490Z):

```text
30. Source files are UTF-8; whitespace is space, tab, LF or CR; only `//` comments; no block comments, byte-order mark, shebang or NUL bytes. **Yes.**
```
  The final restatement omits the whitespace clause; it does not name a replacement. Neither version specifies U+FEFF position scope or when CR ends a comment.

  <a id="recovered-59-31"></a>**59-list item 31: RECOVERED.**

```text
31. Identifiers are ASCII and case-sensitive.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-32"></a>**59-list item 32: RECOVERED.**

```text
32. There is one closed table of builtin names, with no aliases.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-33"></a>**59-list item 33: RECOVERED.**

```text
33. There are two escape lists, and quoted text can't contain raw newlines.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-34"></a>**59-list item 34: RECOVERED.**

```text
34. The lexer takes the longest matching token; `>>` is split only where it closes generics.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-35"></a>**59-list item 35: RECOVERED.**

```text
35. Aliases and constants are written `type N = T;` and `const N: T = e;`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-36"></a>**59-list item 36: RECOVERED.**

```text
36. The set of attributes is closed.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-37"></a>**59-list item 37: PARTIAL; queued for owner re-confirmation.**

```text
37. Borrow and defer restrictions are as proposed.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).
  Missing: OPEN-19 borrow/defer restrictions were never shown; re-confirm the complete proposal behind "as proposed".

  <a id="recovered-59-38"></a>**59-list item 38: RECOVERED.**

```text
38. Views and the constant-time APIs are ordinary calls.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-39"></a>**59-list item 39: RECOVERED.**

```text
39. There is no concurrency syntax until the concurrency model is reviewed.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-40"></a>**59-list item 40: RECOVERED.**

```text
40. The reserved words are `spec`, `by`, `kept`, `Self`, `while`, `Entropy`, and `self` (and `as`) with no use. Obsolete reservations are dropped.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).
  The dropped set was explicitly shown at L118854, 2026-11-08T03:55:58.322Z:

```text
Old reservations that no rule needs (`in`, `newtype`, `union`, `total`) are dropped.
```
  Before the blanket reply, the owner qualified `self`/`as` at L119065, 2026-11-08T04:05:14.946Z:

```text
i prefer fully gone, self and as are irrelevant from what i see
```
  The resulting recommendation shown at L119080, 2026-11-08T04:05:26.518Z:

```text
I've recorded your answer word for word: `self` and `as` are fully gone and not reserved. They're ordinary identifiers with no special meaning. The reserved words in item 40 become `spec`, `by`, `kept`, `Self`, `while` and `Entropy`.

One small consequence: Rust-style `&self` or `x as u32` now gets an ordinary syntax or name error, not a tailored message. That's fine.

Two things are still open before the spec worker starts:
1. **The rest of the list:** do you approve all 59 items as recommended, with item 11 as "remove `as` entirely"? The import detail in 11b waits for round 5.
2. **Slice 0:** may it land?
```

  <a id="recovered-59-41"></a>**59-list item 41: RECOVERED.**

```text
41. Typed number suffixes like `200u8` stay.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-42"></a>**59-list item 42: RECOVERED.**

```text
42. The old precedence table stays.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-43"></a>**59-list item 43: RECOVERED.**

```text
43. A declaration is attributes, then `pub`, then the item. Commas are required and a trailing comma is optional.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-44"></a>**59-list item 44: RECOVERED.**

```text
44. Imports are written `import a::b::{x, y};`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-45"></a>**59-list item 45: RECOVERED.**

```text
45. Specification functions are written `spec fn f(...) -> T = e;`, and proof steps `assert(e) by lemma(args);`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-46"></a>**59-list item 46: RECOVERED.**

```text
46. Type parameters come before capability parameters, written `cap C`, `+` and `{}`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-47"></a>**59-list item 47: RECOVERED.**

```text
47. Blocks keep the decided statement/value behaviour.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-48"></a>**59-list item 48: RECOVERED.**

```text
48. Match arms use qualified enum patterns, and every arm ends with a comma.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-49"></a>**59-list item 49: RECOVERED.**

```text
49. Labels work on both `while` and `for`, with `break 'label;` and `continue 'label;`.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-50"></a>**59-list item 50: RECOVERED.**

```text
50. Empty array literals are refused; empty struct literals are kept.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-51"></a>**59-list item 51: PARTIAL; queued for owner re-confirmation.**

```text
51. Brands use an explicit `exists`, `pack` and `unpack` surface.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).
  Missing: the drafted OPEN-22 exists/pack/unpack surface was never shown; re-confirm its exact grammar. Brand scope remains deferred to item 59.

  <a id="recovered-59-52"></a>**59-list item 52: RECOVERED.**

```text
52. FFI keeps `kept buf: H`, and borrowed arguments can't be kept.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-53"></a>**59-list item 53: RECOVERED.**

```text
53. `while…else` and postfix `->` are refused.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-54"></a>**59-list item 54: RECOVERED.**

```text
54. The Core freeze, once the proofs are done.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-55"></a>**59-list item 55: RECOVERED.**

```text
55. Exact names and spellings, as before/after code.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-56"></a>**59-list item 56: RECOVERED.**

```text
56. The Entropy grant's shape, at slice 6.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-57"></a>**59-list item 57: RECOVERED.**

```text
57. The concurrency model, at slice 28.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-58"></a>**59-list item 58: RECOVERED.**

```text
58. Niches and smaller enum tags, only if needed.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="recovered-59-59"></a>**59-list item 59: RECOVERED.**

```text
59. The remaining grammar sub-rules, in the spelling round.
```

  Owner reply:

```text
record, yes to all recommended
```

  Provenance: recommendation L119002, 2026-11-08T04:03:06.062Z; owner L119110, 2026-11-08T04:05:31.772Z (queued).

  <a id="decided-2026-11-08-recovered-d3"></a>**D3 primary-source chain.** The landing-plan
  prerequisites are sourced here independently of branch descriptions or later transcriptions.
  Fuel-bounded fallible constants, forward references/cycle chains and non-whole-pointer
  decoding are [29-list items 18–20](#recovered-29-18); refused cleanup is item 21.
  None of those items, C9 or C5 was in the November 9 reopening.

  **C9 identity**, recommendation L125750, 2026-11-08T15:28:04.788Z:

```text
The C9 identity questions have finished their round with all three models, so here they are. Reply "yes to all three", or name the ones you'd change.

1. **How an item inside a function is identified.** Facts, proofs and caches must still find the same item after you edit code nearby.
   - **My pick:** a path of named parts, each one a kind of construct plus its name, such as function `parse` → loop `'outer` → assert. Unnamed items get a number counted among siblings of the same kind, under the nearest named parent, and you can add a label to pin one down.
   - **Why:** this is agy's design, which also answers Codex's warning. Plain counters renumber everything when you insert an item earlier, so stored facts would point at the wrong thing.
2. **What a package ID contains.**
   - **My pick:** name and version, kept as separate fields rather than one string, with no content hash.
   - **Why:** a hash changes on every edit and would break stored proof evidence, so hashes belong to build-artifact identity instead.
   - **Codex's point:** two packages with the same name and version but different origins are refused when loading, consistent with your earlier rule against two versions coexisting (OD44).
3. **Adding new kinds of trusted assumptions later.**
   - **My pick:** a new kind is added only when a decision row names it.
   - **Also:** the schema carries a version number, and an unknown kind is refused. There is no catch-all string option. All three models agree.

**Separately:** C9 round 3 isn't accepted. Codex and agy found that several identity laws only restate their own record's shape. The identities also can't yet name trait items or obligations outside functions, such as struct invariants and constants. Round 4 will tie the laws to the operations that actually assign identities.

The spec worker has also written the tagging convention that the planned check for laws that prove nothing will use, and I've passed it to the gates worker.
```

  This shares a blanket reply with the lexer-spelling recommendations below. Before
  the answer, L125791, 2026-11-08T15:29:09.145Z restated the pending asks:

```text
Everything in that update was already in my last message. The other news: the stack-bound fix's second round is now being written, covering both reviewers' findings:
- read the segment form that GDB prints without brackets;
- refuse every register-relative `fs:` or `gs:` access;
- check the whole byte range of each access;
- refuse writes to segment registers, and refuse `gs:` outright on x86-64 Linux;
- limit `fs:` offsets using the binary's real thread-local layout instead of a fixed number.

Waiting for you:
1. **"yes codex login":** to start the Codex re-login on concrete-ci-2. This unblocks every landing.
2. **Lexer spellings:** "yes to the block, 1 permit, 2 complementary", or your own picks.
3. **The three C9 identity questions:** "yes to all three", or your changes.
```
  C9 remains an explicit pending ask; this is not a separate C9-only answer. The
  Codex-login ask is operational and is not recorded here as a language decision.

  Owner, L125820, 2026-11-08T15:31:48.674Z:

```text
okay with your decisions
```

  **Six improvements**, recommendation L121997, 2026-11-08T13:31:34.909Z:

```text
Yes. Tonight showed six things worth changing, mostly in how we work. The language design itself held up: no reviewer found a contradiction in the decided rules. The one real gap is at the edge between borrows and calls, which C5 found.

**What to fix:**

1. **"True by definition" proofs are the main spec risk.** Three contracts did it independently:
   - C5 re-checks the ownership invariant at every step, so "operations keep the invariant" holds automatically.
   - C6's preservation theorem just restated its own definition.
   - C8's termination evidence holds trivially when the program fails to start.

   The fix is a standing rule in every writer brief and reviewer checklist. Each law needs a planted counterexample that must fail. No guard may make a law true by construction, and the brief says what a law with real content looks like. This is the most important item.

2. **The approved-axioms file is noise.** Almost every new branch failed CI the first time on it: the lexer, C4, C6 and C7. C4's update removed 34 of its lines, all helper lemmas Lean generates automatically. The file compares exact lists when what we care about is a property. Simpler: check that every declaration uses only the standard axioms, and pin only the named theorems.

3. **The spec is fanning out instead of coming together.** C7 and C8 are stacked on the unreviewed C1 change, C10 is built on a merge, and nothing has been merged into `spec-core` since C1 and C2. A2i, the integration step meant to join the contracts, keeps getting further away. Simpler: merge each accepted contract into `spec-core` as soon as it is accepted, so the next one builds on a single base. C4, C6 and the C1 change could go in now.

4. **Process tooling took most of the night.** The sign-off mechanism took three review rounds plus a follow-up, and one capped branch blocked seven finished branches behind it. I'd stop building process machinery once the sign-off fix and the landing-script shrink land. I'd also stop chaining landings that don't depend on each other: the decision records never needed the sign-off fix.

5. **Workers kept stalling.** The spec worker sat idle for 1–2 hours three times, because jobs it started in the background never told it they had finished. The fix is one shared launcher that always starts a bounded watcher with each job, instead of each worker remembering to.

6. **Questions reached you before Codex, Kimi and agy had reviewed them.** You caught this on the slice-1 and lexer questions. The rule should be that every owner question gets the three-model round before it reaches you. That round is running now for the ones that missed it.

Smaller ones:
- **Writer and reviewer overlap:** the mandatory review script always uses Codex, so whenever Codex writes, it reviews its own work. Kimi now writes by default, but the script should accept any reviewer.
- **Slice scope:** the slice-1 spec covers more than slice 1 builds. Each slice brief should state up front which part of the spec the slice implements.

My recommendation is to do 1, 2, 3 and 5 now; Kimi writes and Codex and agy review, as usual. Item 4 is a policy change. Approving it means: freeze process tooling after the two landing branches, and land independent branches independently. Should I go ahead with 1, 2, 3 and 5, and do you approve 4?
```

  Owner, L122066, 2026-11-08T13:33:02.706Z:

```text
yes to 6 things
```
  Follow-up before approval (L122051, 2026-11-08T13:32:34.970Z):

```text
Agreed. I've put the two spec-quality fixes into effect now, and the spec worker is applying them alongside the running reviews.

1. **No more laws that are true by definition.**
   - **The rule:** every writer brief and every reviewer prompt now says the same thing. Each law needs a real example where it holds, and a planted bad case (a broken rule or a bad state) that it must reject. Reviewers must also check each law for this explicitly.
   - **The audit:** Codex, Kimi and agy are checking the contracts already accepted (C1, C2, C4, C6 and the C1 cleanup change) law by law. Any law that turns out to be empty goes back for a fix round.
2. **One spec instead of many branches.**
   - **Merging now:** the accepted contracts are going into the single spec branch: the C1 change, C4 and C6. Every accepted contract after that goes in as soon as it is accepted.
   - **Checks and review:** the merged result has to pass all seven checks, and agy and Kimi review the merge itself.
   - **Fix rounds:** the C5, C7, C8 and C10 fixes are then rebuilt on top of that one branch.

   This is the start of joining the contracts into one spec, the step called A2i. It is the precondition for freezing them.

I'm leaving the approved-axioms check (item 2) unchanged until you say yes: it changes what a CI gate checks.

Still waiting on you:
- item 2: may I change that check?
- item 4: freeze the process tooling and land independent branches independently;
- the sign-off of `fb097fa4`.
```

  The answer names the six improvements, so it covers those six recommendations;
  it is not used as sign-off of `fb097fa4`, the separate pending ask in the follow-up.

  **C5 loan/erasure answers**, recommendation L125401, 2026-11-08T15:20:29.681Z:

```text
The three C5 questions are about how borrows and the borrow checker are specified. Codex, Kimi and agy agree on all three.

1. **Where can a borrow point?** A borrow passed into a function can point only into the current call, or into the function being called. It can never point back up into a caller. This follows your decisions that borrows flow downward and that references are second-class. The spec adds a planted example of an upward borrow, which it refuses. (yes)

2. **Passing a variable straight into a call.** In `f(&mut x)`, the borrow of `x` lasts exactly as long as the call. You don't write a separate borrow scope, and `x` is usable again the moment `f` returns. There are two extra conditions:
   - if the call is deferred, the borrow lasts until the deferred call actually runs, not until it is scheduled;
   - an existing borrow is never ended implicitly.

   (yes)

3. **What the borrow-checker proof promises.** The spec has two versions of execution: one with the borrow-tracking machinery, and one with it erased, which is what actually runs. The proof says that every step the tracked version takes, the erased version takes too, with the same events, the same memory and the same final result. The stronger claim, "the tracked version gets stuck exactly when the erased one does", is promised only for programs the checker accepts.

   Codex has a checked example showing why it can't be promised for every program. In that example, a value used after being moved stops the tracked run, while the erased run happily returns 7. (yes)

Reply "yes to all three", or name the ones you'd change.
```

  **Intervening source-links/diagnostics context.** The owner wrote at L125406,
  2026-11-08T15:20:41.115Z:

```text
i want to have elm like errors for item 1 so we need to make sure they are good
```
  This is not recorded as a clarification of C5 question 1. The assistant interpreted it
  as the source-links item and restated three pending asks at L125426,
  2026-11-08T15:21:05.921Z:

```text
I've read "item 1" as the source-links item, since good errors depend on it. Elm-quality errors are now their own item (K13) in the same review round, which compares the design against Elm, Rust, Gleam and Roc.

What it covers:
- **Errors as data.** Each error has a title, rule ID, the main code location, labelled secondary locations ("moved here", "used again here"), a plain-language explanation and, when certain, a fix hint. The same data prints as Elm-style text for people and as JSON for agents.
- **Source links built for it.** They carry full ranges, locations that survive across passes, and where a type came from ("this is `u8` because of here"). These requirements feed back into item 1's design.
- **An explanation page for every rule,** with a failing example and its fix. A `concrete explain <rule>` command is an option, but it's new CLI, so it would come to you.
- **A message style guide.** Errors talk to you, avoid unexplained jargon, show the code and say what to do next. A hint appears only when it is certain to be right.
- **No error cascades.** Your earlier decision to stop at the first error in each file already prevents them.
- **A quality gate.** Every error message has a snapshot test, and a reviewer model scores each new or changed message against the style guide. An error without a reviewed snapshot fails the gate.

It's ranked to start before slice 1, because the lexer and parser are already writing errors. I've saved your words exactly as you wrote them.

Still waiting for you:
1. **The three C5 questions:** reply "yes to all three", or name the ones you'd change.
2. **Runner label:** reply "yes runner label" or "no".
3. **The 12 architecture items:** reply "add all 12".
```

  **Reply to the three pending asks**, owner L125431, 2026-11-08T15:21:17.612Z:

```text
yes to everythiong
```
  C5's three recommendations above are covered by this blanket answer to the pending
  asks, not by the Elm-errors clarification or the architecture-specific replies below.
  The runner-label and architecture asks are identified here only by the restatement;
  their full proposals are not recovered here, so no runner-label design or architecture
  content is inferred from this answer. Recover those proposals before recording their substance.

  **Architecture-only confirmations**, human queued commands (`attachment.prompt`,
  human origin), L125465, 2026-11-08T15:21:20.598Z:

```text
yes to adding all the 12
```
  Human queued command, L125466, 2026-11-08T15:21:23.073Z:

```text
add all 12
```
  These answer the 12-architecture-items ask, not C5. Their substance remains queued
  for recovery of the full proposal.

  **Further blanket confirmation**, human queued command, L125467,
  2026-11-08T15:21:27.008Z:

```text
the three things are all good
```
  The intervening prompt lists three pending asks, while C5 itself has three questions.
  This reply does not name either set. It is preserved in that context, without treating
  it as an additional C5-only answer or deriving any unshown proposal from it.

  **Writer revision**, owner directive with no preceding recommendation, L126064, 2026-11-08T15:37:39.012Z:

```text
can you use only kimi codex and agy to code and you just review things?
```
  It revises the earlier writer directive at L120476, 2026-11-08T05:53:40.428Z:

```text
can you have kimi, codex and agy implement things and we just review it
```

  **Lexer approval context**, recommendation L125775, 2026-11-08T15:29:01.548Z:

```text
The lexer spelling round is back, and two of the questions split the reviewers. Reply "yes to the block, 1 permit, 2 complementary", or give your own picks.

**Agreed by all three models, to approve as a block:**
- **(a) Escapes in `'a'`:** exactly `\n \t \r \0 \\ \'`. Anything else is written as a number, for example `0x1bu8`. `\xHH` is refused, because it would be a second way to write integers.
- **(b) Characters refused inside strings:**
  - every control character, which includes raw tab and newline (so no raw multiline strings; write `\t` or `\n`);
  - the Unicode line and paragraph separators;
  - the bidi reordering controls, which can make code display differently from what it does ("Trojan Source").

  These go beyond plain control characters, which is why the reviewers ask for your explicit yes. A `'a'` literal allows only printable ASCII.
- **(c) Case:** only lowercase `0x`, `0b`, `0o` and lowercase hex digits, so `0xFF` is refused and written `0xff`. A few older spec examples get updated.
- **(d) Suffixes:** exactly `i8 i16 i32 i64 u8 u16 u32 u64`, allowed on any base (`0xffu8`). A malformed suffix such as `123u9`, `200U8` or `200u8foo` is refused as one error, never split into pieces.

**The two split questions:**

1. **Raw tab inside a `//` comment.**
   - **My pick:** permit it, as Codex and agy say. Item 30 already decided that tab is whitespace, and a comment is plain text for people.
   - **Kimi:** refuse it.

2. **When a suffix like `200u8` may be written.**
   - **My pick:** a suffix only where nothing else gives the type, as Codex and agy say. Under this rule `let x: u8 = 200u8;` is refused as redundant, and so is `x + 1u8`. A suffix is needed only where no type is known, for example `id(200u8)`.
     - This keeps one way to write each thing, your firm rule.
     - The cost: it revises the literal-typing rows (OD31/OD138), and the approved example `S { a: 200u8 }` becomes `S { a: 200 }`.
   - **Kimi:** a suffix allowed anywhere, as long as it agrees with the expected type. That's simpler, but it's a recorded second way to write the same code.

**Also waiting for you:**
- **Codex login:** "yes codex login" to start it on concrete-ci-2. This unblocks all landings.
- **The three C9 identity questions.**
```

  Owner, L125820, 2026-11-08T15:31:48.674Z:

```text
okay with your decisions
```

  This proposal does not say LF/CR ends comments. The report's claim that this particular
  15:31 approval explicitly settles bare CR is not verified and is not recorded as authority.

  **Attribution audit.** The 59-list follow-up at L119080 left both the recommended
  list and slice-0 landing pending; the queued "record, yes to all recommended" at
  L119110 answers the recommendations (which already include slice 0 as item 5),
  not the import detail explicitly held open. The `self`/`as` exception and later
  import choice remain separately sourced above. The November 9 answer at L140591
  explicitly limits itself to agreement among the reviewers; it does not choose any
  of the split Q5 options in L140586. The 29-list, six-improvements and C9/lexer
  shared-ask contexts are preserved above on the same basis.

  <a id="decided-2026-11-08-recovery-queue"></a>**Remaining owner queue (ISS-0065).**
  Precisely: 29-list items 22 (O1–O12 substance), 25 (unanswered clarification and unshown
  staged S3 wording), 27 (roadmap/legacy sign-off mismatch); 59-list items 37 (OPEN-19
  restrictions) and 51 (OPEN-22 grammar); source-rule U+FEFF scope and bare-CR comment
  termination; full runner-label and 12-architecture-item proposals behind L125426
  and the Elm-quality/source-links proposal context (the owner’s words and the
  assistant’s interpretation are preserved above, without equating them).
  D4 adds the following exact held questions (ISS-0065; path details also ISS-0068):

  - Confirm or reject the ten delegated sub-rules and the R2 reopening route in the
    [D4 evidence](#decided-2026-11-13-d4-recovery). The delegation is verified; its admission
    under the recording rule is not clear. No per-item owner selection is recovered.
    **Forward disposition, 2026-11-14:** the [trap-sites and law-tests confirmation](#decided-2026-11-14-trap-sites-and-law-tests) resolves
    C6 rows 2.1–2.5 and Q-SUBJ rows 3.2–3.4 within its stated scope; the
    [constant-types confirmation](#decided-2026-11-14-constant-types) resolves C2 rows 1.4–1.5
    (with checked arithmetic retained) and confirms the R2 reopening route.
    All ten rows now have a disposition; exact R2 preconditions and the other
    questions below remain open.
  - Constants: is unit admitted? L130440 (2026-11-08T23:27:37.528Z) says
    "Constants stay int, bool or unit." L134638 instead says integers and bools.
    Is `char` admitted, given normal constant typing but the scalar restriction?
    What are the exact R2 preconditions? L130440 lists construction/elimination syntax,
    computed errors, a separate constant type and workload; L134638 does not repeat the list.
    No shown recommendation establishes revisiting `ofC_copy`. Are table/enum constants
    and the proposed one-read-only-copy opened with `borrow` admitted? Their later proposal
    has no verified approval; the unapproved proposals still require the owner’s redo.
    **Forward disposition, 2026-11-14:** [constant-types confirmation](#decided-2026-11-14-constant-types)
    settles integer/bool-only admission now, leaving char and unit for later R2
    additions when a real program needs them; exact R2 preconditions and the
    table/enum and borrow proposals above remain open.
  - Source paths: refuse single-dot or empty components (`a//b`, trailing slash)?
    Refuse drive prefixes (`C:...`)? Neither is named in the final shown options.
    Refuse or interpret backslashes? Refuse ASCII controls U+0000–U+001F/U+007F?
    Accept other Unicode unchanged, with exact-scalar identity and no normalization?
    No verified approval settles these. The owner-approved held plan at L144552,
    2026-11-11T13:33:37.630Z ("ok go ahead with" the pasted plan), expressly keeps
    backslashes and Unicode waiting for the owner. **Answered 2026-11-16 and
    2026-11-17:** the [file-path decision](#decided-2026-11-16-file-paths) settles
    these historical authority gaps with ASCII-only paths and no rewriting.
    The [file-name decision](#decided-2026-11-17-file-names) closes F03p Q1, Q2
    and Q6. See ISS-0068 for the remaining implementation and dependent evidence.
  - Classification: the taxonomy was held here because L125750 reported tagging as
    information, not a proposal for approval. **Answered 2026-11-13:** see the
    [proof-label convention](#decided-2026-11-13-proof-labels). The `(approved: ...)`
    receipt suffix and detailed tag format were not covered by that answer; their
    authority remains governed by existing records or open.

  Additional bare-CR context (ISS-0064): assistant L118779,
  2026-11-08T03:47:36.473Z, before item 30's approval, says verbatim:

```text
- If that byte is `/`, it skips everything up to LF, CR or end of file.
```

  This answers a parsing question; it is not the numbered recommendation approved at
  L119110 and does not distinguish bare CR from CRLF. It is context, not approval.
  Bare CR and U+FEFF remain PARTIAL; the other missing path/constant approvals
  are NOT FOUND, not inferred from implementation or assistant assertions. The taxonomy
  hold is resolved only within the scope of the later [answer](#decided-2026-11-13-proof-labels).

  For U+FEFF, does "no byte-order mark" prohibit only a source-leading BOM
  or every U+FEFF scalar, including comments and literals? For comments, does bare CR end
  a `//` comment? Neither answer is inferred here. The landed Lean behavior stays unchanged,
  recorded as an authority conflict pending the owner's answer. Reopened proposals above
  remain subject to November 9's full-proposal requirement, independently of recovery.

- <a id="decided-2026-11-13-d4-recovery"></a>**D4 authority recovery (2026-11-13).**
  This records primary evidence, not new language semantics. The secondary recovery report
  supplied line pointers only. The excluded assumed-yes branch was not consulted.
  All line numbers below refer to
  `~/.claude/projects/-home-unbalancedparen-projects-concrete2/e2c54e65-31b5-4145-8101-c2d7b071b97e.jsonl`;
  times are UTC. Recommendation and choice texts are assistant messages; owner replies below
  are plain-text user messages except the explicitly identified human queued command.

  **Delegated evidence; queued for owner confirmation, not recorded as decided.**
  The [recording rule](#decided-project-recording) expressly admits the owner's rule for
  Claude-and-Codex agreement on a question. It does not clearly admit this different delegation
  to the coordinator. Consequently the following ten sub-rules remain held, despite recovery
  of the delegation and the choices. This does not present the coordinator's picks as the
  owner's own picks or extend authority to later overnight proposals.

  Options and recommendations actually shown, L134638, 2026-11-09T04:51:38.623Z:

```text
### 2. C6: what happens to an invalid source location
**Background.** When a program traps, for example on overflow, the rule you decided (OD101) says it must print where it happened: file and position. Today, if a source file's path is malformed or two entries share a site key, the spec silently drops that entry. A trap there then prints no location at all.

- **(a) Make it impossible.** Every source file gets one structured, project-relative path (never empty, never `..`, never absolute), and the loader refuses bad paths or duplicate sites with an error. Every accepted program can then always report its trap location. It costs a little more spec work across C9, C10 and C6.
- **(b) Refuse only where trap sites are built.** Paths stay plain strings, and the compiler errors only when a bad one is used for a trap. That's simpler, but the raw string stays the real identity, so other places could still mishandle it. Codex calls this a shortcut.
- **(c) Keep silently dropping.** No work, but it breaks OD101 and your no-hidden-traps rule.
- **(d) Print a placeholder** such as `<unknown>`. The program doesn't break, but the trap line doesn't say where the trap happened.

**Recommendation: (a).** Codex and agy both chose it independently.
```

```text
### 3. C2: what a constant's value may be computed from
**Background.** A constant such as `const MAX: u32 = 4 * 1024` is computed at compile time.
- **Checked arithmetic** returns a `Result`: `Ok(value)`, or `Err` on overflow.
- **`try_convert`** turns a number into a smaller type, also returning a `Result`.

The question is whether constants can involve `Result` values.

**Part 1, what types constants can have:**
- **(a) Constants stay plain scalars** (integers and bools). Checked arithmetic is not allowed in a constant's formula; plain, wrapping and saturating arithmetic are. If the formula overflows, the constant is refused at compile time, so you still never get a wrong constant.
- **(b) Allow `Result`-typed constants now.** That needs new syntax for unpacking a `Result` inside a constant, and a decision on whether an `Err` can be a constant's value. Both models say it breaks rules 1 and 2 and the admission tests, and no program needs it yet.
- **(c) Later:** reopen through R2 (aggregate and enum constants) when a real program needs it, with listed preconditions. This isn't really a separate choice now; it's how (a) would be extended later.

**Part 2, what to do with `try_convert`.** The spec currently lets it appear in constants, as if it returned a plain number, but your decision OD106 says it returns a `Result`. That's an inconsistency.
- **(i)** Remove `try_convert` from constant formulas, consistent with (a).
- **(ii)** Keep it, but only if we add a separate conversion that returns a plain number and refuses the constant on failure. That would be a new language feature for you to approve.

**Recommendation: (a) with (i).** Both models agree.
```

```text
### 5. Q-SUBJ: how to test laws about step relations
**Background.** The N2 gate makes sure every law is actually tested. Each law needs a concrete example where it holds, plus a planted wrong version of the thing it's about, which must make the law fail. That proves the law says something. The convention you approved assumes the law is about a function, which N2 swaps for a broken one.

36 laws in C1 are instead about `Step`, `Steps` and `AnswerStep`, the "program takes one step" relations. These are written as inductive rules, not functions.

- **(a) Let N2 accept rules too.** The planted wrong version is then a broken set of rules with the same shape, such as "a step that never moves". Those are already written. It's the same strength of test, and it's how semantics are normally written. It's a small change to the convention you approved.
- **(b) Rewrite `Step` and the others as functions.** The convention stays as it is, but this changes how the semantics are written in every spec branch: a large change, and a less natural form.
- **(c) Restate the 36 laws in terms of the existing `step` function.** Only C1 is affected, but the laws then talk about one implementation rather than the semantics.

**Codex's related finding:** C1's two determinism laws ("a program has only one next step") are currently true just because `step` is a function, so they prove nothing. Codex suggests labelling them as facts about the representation, and proving determinism separately against independently written rules. If you pick (a), that follows naturally.

**Recommendation: (a)**, plus Codex's determinism fix.
```

  Verbatim owner delegation, L134801, 2026-11-09T05:14:16.260Z:

```text
ok tell me again the options choose the best long term options for everything
```

  The options were **not re-shown before the choice**. The coordinator's choices,
  L134888, 2026-11-09T05:18:25.409Z (verbatim rows):

```text
| 2 | C6: invalid source locations | **(a) Make them impossible** | Every source file gets one checked project-relative path, and the loader refuses bad paths and duplicate sites. Every trap can then always say where it happened. The other options either hide traps, keep a shortcut, or print a useless location. |
| 3 | C2: constants | **(a)+(i)** | Constants stay plain integers and bools, and `try_convert` comes out of constant formulas. That matches OD106, which says it returns a `Result`. Richer constants come later through R2, when a real program needs them. |
| 5 | Q-SUBJ: laws about steps | **(a)** | N2 accepts inductive rules when a broken version of the same shape is planted. That keeps the semantics in their natural form, with the same strength of test. C1's two determinism laws will also be proved against independently written rules, so they actually say something. |
```

  Scope of the ten held delegated sub-rules (report rows 1.4–1.5, 2.1–2.5, 3.2–3.4):
  scalar integer/bool constants excluding checked arithmetic; exclusion of `try_convert`
  without a new plain-valued substitute; one structured project-relative path per file with
  loader errors; nonempty paths; no `..`; no absolute paths; refusal of duplicate site keys;
  inductive law subjects with same-shape broken rules; classification of function-tautological
  determinism facts as representation facts; separate determinism proofs over independent rules.
  The recommendation includes plain/wrapping/saturating arithmetic and compile-time overflow
  refusal. The R2 reopening route appears in both the recommendation and choice, but does not
  settle the exact preconditions. Confirmation of these choices under this delegation is queued
  below; no additional path-character policy, unit/char admission, or rule granularity follows.

  Forward note: the [2026-11-14 trap-sites and law-tests confirmation](#decided-2026-11-14-trap-sites-and-law-tests) resolves only the C6 core and Q-SUBJ rows within its stated scope.
  The [constant-types confirmation](#decided-2026-11-14-constant-types) resolves C2 rows 1.4–1.5
  with checked arithmetic retained, and confirms the R2 reopening route, without
  settling its exact preconditions. These later answers dispose of all ten rows
  within their stated scopes; the historical held account above is retained.

  **Later disposition of report §3.5 (classification vocabulary).** The taxonomy hold
  is answered by the [2026-11-13 proof-label convention](#decided-2026-11-13-proof-labels),
  within that entry's stated scope. This does not resolve the ten delegated choices above.

  **Already recovered authority, independently checked; existing records retained.**
  These seven report rows need no duplicate decision or expanded scope:

  | Report row | Existing record | Primary recommendation and owner reply (UTC) |
  |---|---|---|
  | 1.1 | [Copy compile-time constants](#recovered-59-26) | L119002, 2026-11-08T04:03:06.062Z; human queued L119110, 04:05:31.772Z: "record, yes to all recommended". |
  | 1.2 | [Initializer grammar](#recovered-29-18) | L124574, 2026-11-08T15:05:01.527Z / L124693; L124708, 15:08:56.319Z: "ok but i said already all yes based on the best long term reviews of each agent and what we said before right?" |
  | 1.3 | [Forward constants/cycles](#recovered-29-19) | Same recommendation list and blanket reply as 1.2; its qualification remains in the existing record. |
  | 1.8 | [No special constant typing rule](#decided-2026-11-12-char) | L147727, 2026-11-12T18:35:40.324Z; L147901, 20:40:30.692Z: "yes to your recommendations". |
  | 2.6 | [Rendered trap paths](#decided-project-runtime-2026-11-06) | L112704, 2026-11-06T14:44:30.004Z; L112976, 16:41:07.983Z; L112979, 16:43:18.861Z: "ok do everything". Rendering with forward slashes does not decide input backslashes. |
  | 2.14 | [Function-relative identity](#decided-2026-11-08-c9-identities) | L125750, 2026-11-08T15:28:04.788Z; L125820, 15:31:48.674Z: "okay with your decisions". Construct-kind/name paths are not source-file paths. |
  | 3.1 | [Six improvements](#decided-2026-11-08-recovered-d3) | L121997, 2026-11-08T13:31:34.909Z / L122051, 13:32:34.970Z; L122066, 13:33:02.706Z: "yes to 6 things". Real examples and planted bad cases do not approve a tag vocabulary. |

- <a id="decided-2026-11-13-proof-labels"></a>**Theorem-classification vocabulary (2026-11-13).**
  The owner accepts recording the vocabulary explained below as the project convention.
  The quoted explanation is the definition of the five tags and their evidence status;
  no additional meanings or format requirements are inferred from the reply.

  Provenance: session `e2c54e65-31b5-4145-8101-c2d7b071b97e`, primary transcript
  `~/.claude/projects/-home-unbalancedparen-projects-concrete2/e2c54e65-31b5-4145-8101-c2d7b071b97e.jsonl`,
  independently checked against `scratchpad/labels/approval.md` in
  `/tmp/claude-30035/-home-unbalancedparen-projects-concrete2/e2c54e65-31b5-4145-8101-c2d7b071b97e/`.
  All timestamps below are UTC; the owner messages are human, typed user messages.

  Owner question, L151435, 2026-11-13T17:56:00.435Z:

~~~text
what do you mean theorems classifed?
~~~

  Assistant explanation and question, L151464, 2026-11-13T17:56:15.556Z:

~~~text
Every theorem in the spec carries a small tag in its comment saying what kind of proof it is. A planned check uses those tags to catch theorems that look like guarantees but prove nothing. The tags are:

- **Law:** a real guarantee about the language, for example "a refused step never finishes normally". These are what the spec promises.
- **Helper:** a stepping stone used to prove a law. It isn't a promise by itself.
- **Representation lemma:** something that is true only because of how the spec happens to be written in Lean, not a fact about the language. Example: "a program has only one next step" is automatically true when the step is written as a function, so it proves nothing about determinism.
- **Instance:** a law checked on one concrete example.
- **Planted:** a deliberately broken version of a rule, used to show the law's test would catch a wrong definition.

Only laws count as evidence. Helpers and representation lemmas don't.

**What you already approved:** the substance. Every law needs positive and negative tests. Determinism must be proved against separately written rules. Laws that hold only because of how the spec is written are relabelled as representation lemmas.

**What has no recorded approval:** the tag names and format themselves. The workers invented that vocabulary. I told you about it twice on Nov 8 as an update, but never asked you.

**The question:** is this vocabulary engineering I can just record as the convention, or do you want to approve it yourself? I recommend treating it as engineering: it changes nothing in the language, and the real rules behind it are already yours. It does block the proof pieces after the execution spec, so I need one or the other.
~~~

  Owner reply, L151469, 2026-11-13T17:56:44.839Z:

~~~text
yes it's okay
~~~

  Scope: this resolves the vocabulary hold in [D4](#decided-2026-11-13-d4-recovery),
  report §3.5, for the convention actually explained above. The `(approved: ...)`
  reviewer-receipt suffix, detailed tag argument syntax, rule granularity, and any check
  design are not covered by this answer. They remain governed by existing records or
  open; the mention of a planned check does not approve its design. The explanation's
  account of earlier approvals does not independently settle D4's held delegated choices.

- <a id="decided-2026-11-14-trap-sites-and-law-tests"></a>**Trap sites and law tests (2026-11-14).**
  The owner confirms C6 (a) and Q-SUBJ (a), with the three additions in the
  coordinator's follow-up below.

  Provenance: session `e2c54e65-31b5-4145-8101-c2d7b071b97e`, primary transcript
  `~/.claude/projects/-home-unbalancedparen-projects-concrete2/e2c54e65-31b5-4145-8101-c2d7b071b97e.jsonl`,
  recorded from `scratchpad/recq1/approval.md` in
  `/tmp/claude-30035/-home-unbalancedparen-projects-concrete2/e2c54e65-31b5-4145-8101-c2d7b071b97e/`.
  All timestamps below are UTC. The independent reviews cited by the coordinator
  are `scratchpad/recq1/review-codex.txt`, `scratchpad/recq1/review-agy.txt` and
  `scratchpad/recq1/review-kimi.txt` in that directory; authority here is the owner's
  approval of the coordinator's summary, not the reviews themselves.

  Owner question, L153852, 2026-11-14T17:04:15.652Z:

~~~text
what is the best decision, tell me what you think and have kimi, agy and codex review it
~~~

  Coordinator recommendation, L153927, 2026-11-14T17:04:59.972Z:

~~~text
My recommendation: confirm both Nov 9 choices.

1. **Where traps can happen:** make a bad source location impossible. Every source file gets one checked path inside the project. The loader refuses empty paths, paths with `..`, absolute paths and duplicates. That way every trap can always say exactly where it happened. The alternatives either hide the trap or report a useless location. Which characters a path may contain stays a separate open question.
2. **How laws are tested:** keep the step rules in their normal written form and test each law by planting a broken version of the rules with the same shape, which must make the law fail. The test is as strong as the one we use for functions, with no big rewrite. Determinism also gets a real proof against separately written rules, instead of a fact that holds only because of how the spec is written in Lean.

Codex, agy and Kimi are each reviewing this recommendation now, independently. I'll report what they say.
~~~

  Coordinator follow-up with the three reviewer additions, L153950, 2026-11-14T17:11:37.006Z:

~~~text
Codex, agy and Kimi all agree with both choices. Each one also asked for the same three additions, and I've added them to my recommendation:

1. **Trap locations:** refusing bad paths isn't enough on its own. Every place that can trap must map to exactly one valid source location, and the spec must prove it. The open path-character questions stay open, and nothing should claim paths are fully validated until you settle them.
2. **Determinism:** proving determinism of the separately written rules isn't enough either. We must also prove that those rules and the running spec agree in both directions. The proof assumes the outside world gives the same answer both times.
3. **Law tests:** the broken version must break one specific rule and be swapped in everywhere the law mentions that rule. Lean itself must check a concrete example where the law's conditions still hold but its conclusion fails. An error or a timeout doesn't count as the law failing.

This makes the proofs somewhat larger, but they become real guarantees instead of tests that can't fail.

**Your call:** do you confirm both choices with these three additions? Yes unblocks the determinism proofs and most of what follows.
~~~

  Owner reply, L153955, 2026-11-14T17:13:14.039Z:

~~~text
ok do all this
~~~

  Scope: this resolves the C6 core and Q-SUBJ held rows in
  [D4](#decided-2026-11-13-d4-recovery): report rows 2.1–2.5 (the structured
  project-relative path rules: one checked path per source file, loader errors,
  nonempty paths, no parent-traversal `..`, no absolute paths, and refusal of
  duplicate sites), 3.2 (inductive law subjects with same-shape broken rules),
  3.3 (function-tautological determinism facts classified as Representation lemmas),
  and 3.4 (separate determinism proofs over independently written rules).
  Every trapping site must map to exactly one valid source location, proved.
  The law-evidence gate accepts inductive relations as law subjects. Determinism
  must be proved against the separately written rules, with proved agreement in
  both directions between those rules and the executable step, under the same
  external answer. A planted broken version breaks one specific rule and is
  substituted everywhere the law mentions that rule; Lean must check a concrete
  counterexample where the law's premises hold and its conclusion fails. An error
  or timeout is not a failure of the law.

  This does not resolve the C2 constant restrictions (D4 report rows 1.4–1.5),
  path-character details (`./` and empty components, drive prefixes, backslash,
  control characters, Unicode identity), U+FEFF, bare CR, unit/char constants,
  or any other held item. Path-character policy stays open; nothing may claim
  complete path validation until it is decided.

  **Answered 2026-11-16 and 2026-11-17.** The
  [November 16 file-path decision](#decided-2026-11-16-file-paths) and the
  [November 17 file-name decision](#decided-2026-11-17-file-names) record the
  owner's answers. [ISS-0068](../ISSUES.tsv) tracks implementation, dependent
  evidence, and the limit on validation claims to implemented and evidenced scope.

- <a id="decided-2026-11-14-constant-types"></a>**Constant types (2026-11-14).**
  The owner approves the coordinator's revised recommendation below, not the
  earlier recommendations preserved as context.

  Provenance: session `e2c54e65-31b5-4145-8101-c2d7b071b97e`, primary transcript
  `~/.claude/projects/-home-unbalancedparen-projects-concrete2/e2c54e65-31b5-4145-8101-c2d7b071b97e.jsonl`,
  recorded from `scratchpad/c2rec/approval.md` in
  `/tmp/claude-30035/-home-unbalancedparen-projects-concrete2/e2c54e65-31b5-4145-8101-c2d7b071b97e/`.
  All timestamps below are UTC; owner messages are user messages and coordinator
  messages are assistant messages. The `scratchpad/c2rec/review-*.txt` reviews
  are background, not authority; authority is the owner's approval of the revised
  recommendation at L154255.

  Coordinator message (assistant), L154172, 2026-11-14T17:22:00.964Z:

~~~text
Two questions are still open. Here's the first:

**Constants.** Your Nov 9 choice keeps constants to plain integers and `bool`, and removes `try_convert` from constant formulas because it returns a `Result`. What's still open is whether `char` and `()` can also be constants.

- **(a) Integers, `bool`, `char` and `()` (my recommendation).** These are all simple fixed values. Since you kept `char`, a program will want a constant like `const NEWLINE: char = ...`, and leaving `char` out would be a gap nobody intended.
- **(b) Integers and `bool` only.** Smaller now, and the others get added later when a real program needs them.

I'd have Codex, agy and Kimi check this before recording it, as with the trap question.

After this, the only remaining question is one more round for the spec inventory, which I recommend.
~~~

  Owner message (user), L154177, 2026-11-14T17:22:16.329Z:

~~~text
what is the best long term thing
~~~

  Coordinator message (assistant), L154208, 2026-11-14T17:22:59.562Z:

~~~text
When I looked at this more closely, I found a problem with my earlier answer. `char` has no literal, and both ways to build one return `Option`. Constant formulas can't unwrap an `Option`, which is the same reason `try_convert` came out of them. So under today's rules, no `char` constant can actually be written, even if constants are allowed to have type `char`.

What I now think is best long term is to decide this by a principle instead of a list of types. A constant can have any simple fixed-value type, as long as its formula uses only operations that always succeed. That admits integers, `bool` and `()` today. `char` constants become possible on their own, with no special rule, if the open SPARK-style precondition question makes checked construction always succeed when its condition is proved.

Codex, agy and Kimi are reviewing this now. The roadmap changes and the decision record are also being reviewed. I'll report all three results together.
~~~

  Coordinator message (assistant), L154255, 2026-11-14T17:28:37.645Z:

~~~text
Here's where things stand.

**Constants: the reviewers disagree with me.** They're right, and I'm changing my recommendation. All three found the same flaw in my reasoning: constant formulas can't contain function calls at all. So `char` constants would not become possible on their own later. They would need a separate decision to change the formula rules. All three also said a fixed list of types is safer than an open-ended principle, because a new type should never slip in without review.

**My new recommendation is integers and `bool` only (option b).** Leave out `char`, because no `char` constant can be written today and allowing the type would promise something unusable. Leave out `()`, because a constant with only one possible value adds nothing. Two reviewers agree on `char` and one wanted to keep `()`. Both stay open to be added later through the existing route for richer constants, once a real program needs them. Checked arithmetic stays allowed in formulas: if it overflows, the compiler refuses the constant.

**Roadmap and decision record:** Codex and Kimi accept both with no findings. agy is still reviewing the roadmap. Once agy finishes, one fix round will update the two old notes that still say your Nov 9 choices are waiting.

**Determinism proofs:** still being written.

**Your call:** constants are integers and `bool` only, with the others added later through the richer-constants route?
~~~

  Owner message (user), L154260, 2026-11-14T17:28:58.331Z:

~~~text
yes do that
~~~

  Scope: this resolves [D4](#decided-2026-11-13-d4-recovery) C2 rows 1.4–1.5:
  constant types are a closed list, integers and `bool` only. `char` and `()` are
  not admitted now; both remain open to later addition through the existing
  richer-constants (R2) route when a real program needs them. Checked arithmetic
  stays allowed in constant formulas; overflow refuses the constant. This retains
  the [initializer grammar](#recovered-29-18) and
  [November 8 initializer decision](#decided-2026-11-08-constants), rather than
  adopting the checked-arithmetic exclusion in the historical D4 recommendation.
  `try_convert` stays out of constant formulas (C2 (i)).

  This confirms the R2 reopening route, not its exact preconditions or the
  unapproved table/enum and borrow-constant proposals. It does not authorize
  function calls in constant formulas, a char literal, SPARK preconditions
  (ISS-0071), or char/unit layout (ISS-0076). The
  [November 12 char decision](#decided-2026-11-12-char) remains the authority for
  char construction; this answer settles the constant-type admission question,
  without adding a special char construction rule. Other recovery holds remain open.

- <a id="decided-2026-11-15-review-followups"></a>**Review follow-ups (2026-11-15).**
  Status: decided for answers 1, 2, 3 and 5; question 4 unanswered.
  Source: verbatim owner reply relayed by the coordinator from the owner session
  (2026-11-15), question context summarized by the coordinator, recorded 2026-11-16,
  under the [recording rule](#decided-project-recording).

  Questions replied to (numbering retained from the supplied context):
  1. One more review round for the spec inventory branch?
  2. Fix the review tool that cuts files mid-file?
  3. Widen ISS-0071 from integer-to-char to all checked conversions and link it to slice 8?
  4. Add a status field to decision entries, in a format the owner approves (ISS-0083)?
  5. One extra round (round 8) for the accounting branch to fix the waiting-link
     normalization only?

  Owner reply, verbatim:

~~~text
1. yes run one more round on the spec 2. fix the review tool 3. widen the precondition issue 4. i don't understand 5. ok
~~~

  Answer 4 records lack of understanding, not a decision. Answer 5 authorizes only
  the waiting-link normalization round described in question 5. The review-tool
  repair in question 2 is tracked as ISS-0078 in [ISSUES.tsv](../ISSUES.tsv).

- <a id="decided-2026-11-16-conversions-records-gaps"></a>**Checked conversions,
  decision status and design-gap check (2026-11-16).**
  Status: decided for the three questions below, with their stated open details.
  Source: verbatim owner reply relayed by the coordinator from the owner session
  (2026-11-16), question context summarized by the coordinator, recorded 2026-11-16,
  under the [recording rule](#decided-project-recording).

  Questions replied to (supplied context):
  1. Checked conversions option C: keep `try_convert` returning
     `Result<T, OutOfRange>` ([OD106](#od106)) for values that may not fit, and add
     one named evidence-required conversion admitted only when the already-decided
     Lean-proved deterministic checker (CheckedCore evidence) or a checked Lean
     theorem discharges one shared spec-defined "fits" predicate; never a run-time
     trap. The conversion's spelling and exact acceptance rule return to the owner.
  2. Add an explicit status line to every decision entry with values
     decided / open / recovered (ISS-0083); exact format to be finalized after the
     Codex/agy format review, and any format change returns to the owner.
  3. Codex and agy check the costly-to-retrofit list for gaps, and agreed items
     become roadmap entries.

  Owner reply, verbatim:

~~~text
ok yes 1 2 3
~~~

  The chosen conversion direction is tracked by ISS-0071 in
  [ISSUES.tsv](../ISSUES.tsv), linked to [slice 8](../ROADMAP.md#vertical-slices).
  Its spelling and exact acceptance rule remain open for the owner. Question 2
  records the authorized status-line work; its format was subsequently approved in
  the [status-format decision](#decided-2026-11-16-decision-status-format).
  Implementation of ISS-0083 remains pending.
  Question 3 records the authorized gap check; it does not claim a check was run
  or any resulting roadmap item was agreed.

- <a id="decided-2026-11-16-decision-status-format"></a>**Decision status format
  (2026-11-16).**
  Status: decided for the format below; implementation of ISS-0083 pending.
  Source: verbatim owner reply relayed by the coordinator from the owner session
  (2026-11-16), question context summarized by the coordinator, recorded 2026-11-16,
  under the [recording rule](#decided-project-recording).

  Question context summarized by the coordinator: after Codex and agy reviewed
  the status-line proposal, both asked for a richer format. The coordinator asked
  the owner to approve:

~~~text
Status: decided | open | partly decided | replaced | reopened | withdrawn
Source: owner | recovered from old notes
Replaced by: <link>   (only when replaced or reopened)
~~~

  A missing or malformed line fails the check (never inferred), and every line
  is verified against the owner's words and later revisions.

  Owner reply, verbatim:

~~~text
yes
~~~

  This approves the format only. Implementation of ISS-0083 remains pending,
  tracked in [ISSUES.tsv](../ISSUES.tsv).

- <a id="decided-2026-11-16-file-paths"></a>**File paths and spec-inventory round 18
  (2026-11-16).**
  Status: decided
  Source: owner

  Provenance: verbatim owner reply relayed by the coordinator (Claude) from the
  owner session, recorded 2026-11-16 under the [recording rule](#decided-project-recording).
  Question summary by Claude, not owner wording: choose the rules Codex and agy
  both proposed (agree): ASCII only; `/` is the only separator; refuse `\`, drive
  prefixes, empty and `.` components, spaces, control characters, leading or
  trailing dots and Windows reserved names; never rewrite a path. Choose mixed
  case (mixed): uppercase A-Z allowed, but refuse two paths that differ only in
  letter case, including directory prefixes. Choose the cap (cap): at most
  100 bytes per path component and 200 bytes per whole path. This summary comes
  from Codex/agy owner-question drafts in coordinator scratch; those drafts are
  not quoted owner text. The accompanying question was whether to approve one
  more review round (round 18) for the spec-inventory branch, fixing only two leftovers.

  Owner reply, verbatim:

~~~text
agree, mixed, cap. yes to round 18
~~~

  This settles the path choices summarized above (ISS-0068) and authorizes that
  round 18 within its stated scope. It does not claim implementation or complete
  path validation; details beyond the supplied question remain unsettled.
  The [November 17 file-name decision](#decided-2026-11-17-file-names) settles
  the character whitelist and internal dots, the exact reserved-name matcher,
  and exact file/directory prefix conflicts.

- <a id="decided-2026-11-16-accounting-validator"></a>**Accounting validator:
  owner replies and coordinator action (2026-11-16).**
  Status: partly decided
  Source: owner

  Provenance: verbatim owner replies relayed by the coordinator (Claude) from the
  owner session, recorded 2026-11-16 under the [recording rule](#decided-project-recording).
  Context summarized by Claude, not owner wording: the coordinator explained that
  the accounting branch's new interim decision-status validator kept failing
  review. No preceding question text was supplied. The owner then asked, verbatim:

~~~text
i don't care about the small helper tool why do we nee di t
~~~

  The owner's subsequent reply, verbatim (no intervening question supplied):

~~~text
let's finish the spec
~~~

  Coordinator's resulting action, not an additional owner quotation or a broader
  owner decision: the new interim validator is dropped from the accounting branch;
  the accounting spec lands with main's existing checks. This records the
  coordinator's disposition, not a claim that landing has happened. The status line
  of the [approved decision-status format](#decided-2026-11-16-decision-status-format)
  remains the planned structural fix (ISS-0083); its implementation remains pending.

- <a id="decided-2026-11-16-secret-wiping"></a>**Keep Secret; defer wiping
  (2026-11-16).**
  Status: decided
  Source: owner

  Provenance: verbatim owner replies relayed by the coordinator (Claude) from the
  owner session, recorded 2026-11-16 under the [recording rule](#decided-project-recording).
  Context summarized by Claude, not owner wording: secret wiping (ISS-0072).
  No exact questions preceding the first three replies were supplied. Owner
  replies, verbatim, in order:

~~~text
i mean i don{t think the secret is important now
~~~

~~~text
we coudl even remove this from the spec
~~~

~~~text
maybe we can remove secret and add it later
~~~

  Question replied to by the final answer, summarized by Claude: choose (1) keep
  `Secret`, the no-leak rule and the constant-time rules, and drop only wiping
  from the spec; or (2) drop all of `Secret` and add it back later.

  Owner reply, verbatim:

~~~text
1 keep secret, drop wiping
~~~

  Wiping leaves the spec for now and may be added back later; reopening is the
  owner's call. `Secret`, no-leak and constant-time stay. This sets aside only
  the earlier wiping wording in the [Q2.2 revision](#q2-2-revision) and the
  [information-flow entry](#decided-project-infoflow-2026-11-06), whose history is
  retained. This record does not implement the spec change or choose a future
  wiping policy.

- <a id="decided-2026-11-17-proposals-in-lean"></a>**Design proposals and Lean rule
  registration (2026-11-17).**
  Status: decided
  Source: owner

  Provenance: verbatim owner replies relayed by the coordinator from the owner
  session, recorded 2026-11-17 under the [recording rule](#decided-project-recording).
  The coordinator asked whether to keep design proposal files off main and give
  them to writers only as instructions, with decisions living only in the Lean
  spec. Owner context, verbatim:

~~~text
wait but the decisions should be in the spec
~~~

  The coordinator recommended keeping proposals off main, registering one rule
  per distinct refusal (per check, with no composite rule per entry point), and
  repairing the inventory landing. Owner reply, verbatim:

~~~text
ok yes
~~~

  The Lean spec carries the normative decisions. The files
  `docs/proposals/ISS-0047-SITE-TABLE-OBLIGATIONS.md`,
  `docs/proposals/ISS-0050-OBLIGATION-TABLE-SEARCH.md`, and
  `docs/proposals/F03P-SOURCE-PATHS.md` stay on their WIP branches as writer briefs.
  ISS-0084 references the [site-table obligations brief](https://github.com/lambdaclass/concrete/blob/576f69780bd5ab16d9249c4991e7383ff5124d3e/docs/proposals/ISS-0047-SITE-TABLE-OBLIGATIONS.md)
  from `origin/wip/spec-redesign-0047-0050` at commit
  `576f69780bd5ab16d9249c4991e7383ff5124d3e`.
  Each distinct refusal gets its own registered rule, identified by its Lean
  declaration name and revision. The approval authorizes the inventory landing
  repair.

- <a id="decided-2026-11-27-compiler-architecture-publication"></a>**Compiler architecture research on main (2026-11-27).**
  The owner approved keeping the [compiler architecture series](proposals/compiler-architecture/README.md)
  on `main` and linking it from the READMEs, as an exception to the November 17 publication rule above.
  The series (R-0730 through R-0742) remains a set of proposals. Its implementation and language-design
  decisions retain their own approval requirements. The owner's words on 2026-11-27 were

  > can we merge the docs the readme etc

  > i want to do this, it's very important for the langauge

- <a id="decided-2026-11-17-file-names"></a>**File-name characters, reserved names and
  exact file/directory prefix conflicts (2026-11-17).**
  Status: decided
  Source: owner

  Provenance: verbatim owner replies relayed by the coordinator from the owner
  session, recorded 2026-11-17 under the [recording rule](#decided-project-recording).
  The coordinator recommended options 1a, 2a and 3a for F03p questions Q1, Q2
  and Q6, following the [November 16 file-path decision](#decided-2026-11-16-file-paths).
  Owner question, verbatim:

~~~text
what is the best
~~~

  The coordinator restated the recommendation, summarized here by question:

  - **Q1 (1a).** File-name characters are exactly `A-Z a-z 0-9 _ - .`, with
    the previously decided leading- and trailing-dot exclusions. Repeated dots
    are allowed internally. Noninitial colons and all punctuation outside the
    whitelist are refused.
  - **Q2 (2a).** Match the stem before the first dot, ignoring ASCII case,
    against the closed list `CON PRN AUX NUL COM1-COM9 LPT1-LPT9`. Only those
    spellings are reserved. For example, `con.con` is refused and `main.con`
    is valid.
  - **Q6 (3a).** The single project checker refuses an exact proper
    file/directory prefix conflict, such as file `a` beside `a/b.con`. It
    reports both occurrences under a dedicated registered rule.

  Owner reply, verbatim:

~~~text
ok go ahead
~~~

  This closes F03p's open policy questions Q1 (character whitelist and internal
  repeated dots), Q2 (exact reserved-name matcher), and Q6 (exact proper
  file/directory prefix conflicts). ISS-0068 remains open for implementation
  and dependent evidence.

- <a id="decided-2026-11-21-duplicate-project-path"></a>**Duplicate project
  paths (2026-11-21).**
  Status: decided
  Source: owner

  Provenance: the writer brief relayed the question and the owner's reply,
  dated 2026-11-21, under the [recording rule](#decided-project-recording).
  The recommendation was to refuse the duplicate.

  Question put to the owner, verbatim:

~~~text
A project lists the same file path twice: refuse it (compile error), or ignore the repeat?
~~~

  Owner reply, verbatim:

~~~text
regarding the path refuse as you reocmmended
~~~

  Project admission refuses a list that contains the same file path at two
  distinct positions.

- <a id="decided-2026-11-20-tooling-review-risk"></a>**Risk rule for review findings
  (2026-11-20).**
  Status: decided
  Source: owner

  - 2026-11-18, answering "use a risk-based stopping rule for the inventory": "ok 1 and 2 yes".
  - 2026-11-20, answering "apply the risk rule to all tooling": "ok do that".

  A tooling review finding blocks a merge only if our own agents could realistically hit it while
  working, or it could let a wrong spec rule or a broken proof pass as correct. Record every other
  tooling finding in [ISSUES.tsv](../ISSUES.tsv) with a structural owner and proceed with the merge.
  As of 2026-11-20 this applies to all tooling, including scripts, gates, inventories, landing
  tooling and review tooling. Every finding in the spec or proofs themselves still blocks the merge.

- <a id="owner-goals-2026-11-15-provability-errors"></a>**Design goals: owner
  question (2026-11-15).**
  Source: verbatim owner reply relayed by the coordinator from the owner session
  (2026-11-15), question context summarized by the coordinator, recorded 2026-11-16.
  This is an owner question/goal statement, not a new rule or an answered decision.
  No preceding question was supplied; this quotation is itself the owner's question:

~~~text
the design is done so that a) everything can be proven b) we can find get errors with good results?
~~~

- <a id="decided-project-spark-2026-11-06"></a>**What Concrete takes from SPARK** (owner, 2026-11-06: "ok do everything", after Claude, Codex, agy and Kimi chose unanimously; the
  [review](proposals/SPARK.md) items 1, 2, 3, 6, 7, 9 and 10).
  - *Function values with safety preconditions.* A function whose `#[requires]` is a safety
    precondition is refused as a function value, including through wrappers and specialization. A
    binding task designs function-type contracts, trait methods included, as a prerequisite for
    accepting slice 20 (function values), or earlier if a workload pulls it (R-0601); it is never
    broadened to non-safety contracts.
  - *Struct invariants.* `#[invariant(...)]` on a struct with private fields holds at every
    exposure. The definition is written in the spec before the freeze. Revised 2026-11-07 (owner:
    "ok go ahead all yes then as you said right", approving the recorded recommendation): the source
    feature moves from the structs slice (slice 9) to the modules slice (slice 17), where field
    privacy exists.
  - *Facts at a point.* `assert(e) by thm(...)` extends [OD79](#od79). Its role is strictly
    separate from `#[proof]`: `#[proof]` discharges the function's obligations, `assert(e) by
    thm(...)` establishes one fact at one point, and the theorem's hypotheses are fully discharged.
  - *Observable events.* Core gets an extensible observable-event kind now, which also protects
    secret wipes (R-0602); device semantics come later.
  - *Unused permissions.* A permission that justifies nothing is a fact that a `Concrete.toml`
    policy may refuse; the decided refusals (an unmatched `#[proof]`, a duplicate
    `#[may_not_terminate]`) stay.
  - *Measures.* Lexicographic measures come when a workload needs them (R-0605).
  - *Assurance.* Assurance is a set of separate named, versioned properties per module, each with
    its scope, evidence and coverage, not a ladder (R-0606).
- <a id="decided-project-runtime-2026-11-06"></a>**Trap line, default layout and spec version** (owner, 2026-11-06: "ok do everything", after Claude, Codex, agy and Kimi chose unanimously).
  - *The trap line* ([OD101](#od101)'s form, spec obligation O4): `concrete: trap: <kind> at
    <path>:<line>:<col> (site <id>)`, the path relative to the project root with forward slashes,
    line and column 1-based. Extended 2026-11-08 by the [foundation decision](#foundation-q10): a
    column counts bytes, and a tab counts one byte.
  - *Default struct layout:* declaration order, natural alignment defined exactly per target, the
    size rounded up to the alignment, and zero-sized fields taking no bytes. It is not a C ABI
    promise (R-0502).
  - *Spec version:* every output carries one `spec_version`, in one header covering every record
    (JSON lines included): 0.x before the freeze, 1.0 at A2c, bumped by every normative change and
    checked in CI. It is distinct from the product's 1.0 (R-0603).
- <a id="decided-project-lean-root"></a>**A minimal root** (owner, 2026-11-06: "keep the folders and
  root of the new compiler simple and lean"). The root and the new compiler's folders stay small:
  the top-level entries and the immediate entries under `docs/` and `scripts/` are those listed in
  [scripts/checks/root_inventory.txt](../scripts/checks/root_inventory.txt), which a root check
  enforces, and something comes back from `legacy/` only in the change that needs it. This keeps the
  [restart](#decided-project-restart)'s minimal day-one root (R-0558) after the move.
- <a id="decided-project-outside-readers"></a>**The outside readers** (owner, 2026-11-06: "me but also
  agy and codex and kimi if it's available"). The outside-reader pass (R-0559) is done by the owner and
  independent models: agy (Gemini), Codex, and Kimi when available. They read the browsable owner view of the
  integrated spec. The pass runs before the freeze (A2c) and again for each feature
  ([long-term changes](#decided-project-long-term-2026-11-06)). <a id="outside-readers-ordering"></a>*Reading
  order* (owner, 2026-11-07: "ok go ahead all yes then as you said right", approving the recorded
  recommendation): Codex, agy and Kimi read first; every point one of them finds unclear is recorded
  and resolved before the owner's formal read and before the freeze. A real design question still
  goes to the owner. Kimi's absence, when it is unavailable, is recorded rather than waited on.
- <a id="decided-project-contracts"></a>**Contracts and termination in verified growth** (row P18,
  2026-11-05). No source `old`, quantifier, implication or snapshot construct (OD117); entry, exit and
  frame properties are stated as Lean theorems (a source frame clause would be a new owner decision);
  spec functions have a body and are total (OD115); an ordinary function can get its own termination
  proof, with no total-function category (OD116).
- <a id="decided-project-refusals"></a>**The refusal list** (rows P16, P17a, P17b, 2026-11-05). The
  statuses in `PHILOSOPHY.md` stand; default arguments are a permanent refusal; compile-time
  evaluation and broad `#[cfg]` reopen only with a workload, a proof story, phase separation, an audit
  report and a new owner decision.
- <a id="decided-project-review"></a>**Review** (owner, 2026-10-18, reaffirmed 2026-11-04: "always codex
  should check everything"). Codex reviews every change, plan, specification, decision row and piece
  of infrastructure before it is published or brought to the owner. A second, independent reviewer
  (Kimi, Grok or agy/Gemini) reviews as well when one is available, as the owner required for cleanup
  branches on 2026-10-28; when none is (quota, credit or sign-in), its absence is recorded with the
  review and never assumed. A review never replaces the gates. Extended 2026-11-08 (owner: "also
  remember we have agy not only codex kimi and claude"; also on 2026-11-08: "ok but review the
  foundation with all the models right? agy, kimi and codex apart from claude that is us"; "use agy laso";
  "have everything reviewed by the other llms"): every branch gets an agy review beside the
  Codex and Kimi reviews. agy cannot read files, so its prompt carries the diff and the context it
  needs and ends with a required verdict line. (The coordinator's relay added that agy can also act
  as a writer.) Extended by the [November 25 review decision](#decided-2026-11-25-freeze-and-grammar).
- <a id="decided-project-throughput"></a>**Development throughput** (2026-10-22). The development
  feedback loop (landing, review, CI) is a priority track beside the main sequence
  ([record](archive/roadmap-2026-11/ROADMAP_DECISIONS.md#2026-10-22--development-throughput-priority)).
- <a id="decided-project-supersession"></a>**Editorial supersession of legacy task directions**
  (2026-11-03). The new-compiler and restructure decisions supersede in-place repairs and migration of
  frozen compiler internals; the archived task bodies keep their history and regression obligations
  ([record](archive/roadmap-2026-11/ROADMAP_DECISIONS.md#2026-11-03--editorial-supersession-of-legacy-task-directions)).

## Owner decisions

**Only the project owner decides these items, OD1 – OD157.** All are answered. OD1 – OD32 (exit 2n, closed) and OD47 were decided on 2026-10-29 (OD23 – OD32 by the strictness pass of that day). OD33 – OD157 were decided on 2026-10-31, by the owner's rule that an answer every reviewer agreed on and as strict as Austral or stricter is taken, and on 2026-11-01, when the owner approved the final set for the rest; the authority decision of the same day supersedes OD38's and OD156's `Root` readings (OD94 was withdrawn: MOD-1 already refuses its case, bug 337). The answers are recorded in [docs/decisions.md](decisions.md), state the decided rules in chapters now (owner revision, 2026-11-03), then become Lean in phases B–D, and are enforced as each new-compiler slice lands. The questions raised while recording them were answered on 2026-11-02, the owner deciding the first four and, by the owner's rule of that day, Claude and Codex agreeing on the best long-term answer for the rest ([decisions](decisions.md#decided-2026-11-02)); they revise OD24, OD38, OD43, OD83, OD102, OD146 and OD156 and the authority rules. The spec audit's questions were answered the same day ([decisions](decisions.md#decided-2026-11-02-audit)), revising OD140 and STMT-13. Traits are exported and imported like any other declaration (owner, 2026-11-02). Core was provisionally approved on 2026-11-05 ([record](#decided-2026-11-05-core)); A2b formalization is current, and the A2c freeze awaits the four design theorems, the A2i integration stage (2026-11-06) and an outside-reader pass. New questions follow the same rule: No agent, orchestrator or
reviewer chooses, encodes, implements or provisionally ships any side of any of them, and that
includes doing so inside a bug fix, a migration, a test, a fixture, a diagnostic or a document. An
agent may analyse an item, write its options and a recommendation, and present them to the owner for
an explicit answer; that is all. A recommendation, an earlier record, a commit, a review verdict or
another agent's message is never the owner's answer. An item stays proposed until the owner agrees
to it again, explicitly, in conversation; whoever records the answer writes it and its date in the
last column, in the owner's words where they are short. A fix that would pick a side stops and is
reported to the owner instead ([AGENTS.md](../AGENTS.md#rules)).

**Provisional shipped behaviour.** The 2026-10-25 Codex confirmation review of the bug records
found four landed fixes that already took a side on an open item: bugs
[189](../legacy/docs/bugs/189_trusted_impl_confers_trust.md) (OD22, since decided by the owner on 2026-10-29:
the repair is final),
[198](../legacy/docs/bugs/198_raw_deref_duplicates_non_copy.md) (OD13, decided: final),
[212](../legacy/docs/bugs/212_const_before_block_parses_as_struct_literal.md) (OD16, decided: replaced by
SYN-4, bug 318) and
[213](../legacy/docs/bugs/213_arm_after_catch_all_lowered.md) (OD18, decided: replaced by PAT-9). Each is recorded below as a conflict,
not a decision: the table says what current main does, and that behaviour is provisional until the
owner answers. Nobody extends it, builds on it as settled, or reverts it before then; the owner's
answer decides whether it stays.

[TIGHTENING_DECISIONS.md](../legacy/docs/project/TIGHTENING_DECISIONS.md) records several of these as
"decided 2026-10-23", and some as implemented in landing train 6. The owner paused them for
negotiation after that. That record is kept as written, as the history of what was proposed and
landed; the owner's new answer governs. A rule already on main stays as it is until the owner
answers: no agent removes, weakens or extends it. The owner's answer then decides whether it stays.
If it does not, the change that records the answer also changes the rule's home, fixtures and
diagnostics, and keeps the bugs the rule repaired repaired.

"Gates" names the exits, deliverables and tasks whose rules depend on the item. The deliverables are
those of the [prerequisites table](../legacy/docs/archive/ROADMAP_LEGACY_PLAN.md#feature-prerequisites); "every deliverable" means RocksDB slice 1,
V1a, V1b and V1c.


| decision | proposal | record today | gates | owner's answer |
|---|---|---|---|---|
| OD1 | <a id="od1"></a>References: the Austral model. A reference is formed by borrowing a variable or projecting through a reference; `&s.f` is sugar; a temporary is never a root; loans are keyed by the root variable; a raw-pointer dereference needs a trusted validity premise | D2 and §4.5; implemented in landing train 6 (REF-5, REF-11) | exit 2i (G12), so every deliverable; bug 182's repair (exit 0b); V2 (row 6) | decided 2026-10-29 by the owner: the Austral model: a reference is formed by borrowing a variable or projecting through a reference; `&s.f` is sugar; a temporary is never a root; references are second-class, never stored or returned; a raw-pointer dereference needs a trusted validity premise; loans are keyed by the root variable (confirmed by OD15 (a), decided 2026-10-29) |
| OD2 | <a id="od2"></a>`&mut` arguments: an implicit reborrow; overlapping exclusive arguments refused; a deferred call keeps its loan until it runs; one defined order for cleanup, loan end and write-back | D1 and §4.5; the reborrow implemented in landing train 6 (REF-10); the defer and exit-order rules not yet | exit 2i (G9, B1, B2), so every deliverable; R-0496 (Core reborrow form) | decided 2026-10-29 by the owner: (1) passing a `&mut` on is plain lending, each call's use ending when it returns, with no reborrow concept or syntax; (2) a call is refused when an exclusive argument overlaps any other argument (`h(r, r)`, `h(&mut x, &x)`, `h(&mut a, &mut a.f)` refused); as tightened by OD15 (a) the same day, two arguments that borrow the same root conflict whenever one is exclusive, so even `h(&mut a.f, &mut a.g)` is refused; (3) `&mut` refers to the place, a write through it is the write to that place at once, and copy-in/copy-out is not part of the language (only an optimization proven equivalent); (4) `defer` keeps OWN-12 and a borrow passed to a deferred call stays live until the call runs; (5) one exit sequence on every non-abort exit: the exit value, then the scope's deferred calls (last registered first, innermost scope first), then the scope's loans end, then the remaining locals are destroyed; an abort runs none of it **Canonical current root-based exclusivity rule: REF-11 and OD15(a); this historical overlap formulation is a reference to that rule.** |
| OD3 | <a id="od3"></a>Pattern binders through a borrowed scrutinee: the binder is always `&T`; its mode is stored in Core; the root cannot be reassigned while a binder's loan lives (the rule that reopened G17's Copy case) | D3 and §4.5; implemented in landing train 6 (REF-9), and with it the refusal of G17's Copy case (closed 2026-10-23 in the references chapter of the specification) | exits 2i (G17) and 2k (explicit match binders), so every deliverable; bug 181's repair (exit 0b); R-0496 | decided 2026-10-29 by the owner: the binder is always `&T`; its mode is stored in Core; the root cannot be reassigned while a binder's loan lives. Already enforced (REF-9, PASS-2, REF-8) |
| OD4 | <a id="od4"></a>Foreign function values: all refused now; typed `extern "C" fn` types later | D4; the refusal implemented in landing train 6 (FFI-1); the typed form not built | bug 166's repair (exit 0b), so every deliverable; R-0285's callback companion example; R-0283, R-0287 | decided 2026-10-29 by the owner: all foreign function values are refused now; typed `extern "C" fn` types may come later |
| OD5 | <a id="od5"></a>Generics: a bare `<T>` means Any; `T: Copy` is explicit; Copy for a generic struct is declared and checked, never derived | D5 (today's behaviour, made normative) and D6 with its refinement (a), under which a generic declared `Copy` is Copy when every argument is; D6 implemented 2026-10-23 (OWN-D1, TYPE-14) | R-0499 and R-0510 (the Core checker and checked specialization, row 4); V5 (row 6) | decided 2026-10-29 by the owner: a bare `<T>` means Any and `T: Copy` is explicit; Copy for a generic struct or enum is declared and checked, never derived, and a generic declared Copy is Copy when every argument is |
| OD6 | <a id="od6"></a>Traits are coherent: one impl per (trait, type), the orphan rule, an ambiguous method call must be qualified, resolution by typed identity | D7; implemented by bug 186's repair (TRAIT-1 – TRAIT-9) | bug 186's repair (exit 0b), so every deliverable; R-0548, R-0549; V5 | decided 2026-10-29 by the owner: traits are coherent: one impl per (trait, type), the orphan rule, an ambiguous method call must be qualified, resolution by typed identity. Completed 2026-11-02: qualified as `Trait::method(&x, ...)` ([decisions](decisions.md#decided-2026-11-02-audit)) **Canonical current qualification rule: this OD6 as completed by the audit below; the audit supplies syntax, not a second rule.** Revised 2026-11-08: the [removed-word answer](#decided-2026-11-08-removed-words) removes receiver forms; coherence and identity-based qualification remain. |
| OD7 | <a id="od7"></a>An unsafe-module marker in source (for example `trusted mod`), which never confers trust by itself; a gate lists the marked modules | D10; pending (TRUST-6, R-0509) | R-0509's trusted-base inventory; RocksDB slice 1 (where its `extern` declarations live); V6 | decided 2026-10-29 by the owner: an unsafe-module marker in source (for example `trusted mod`) never confers trust by itself, a gate lists the marked modules, and trust stays per method (OD22) **Revised 2026-11-03: this historical module-marker requirement was superseded by OD61 (2026-11-01), which removed `trusted mod`; trust and inventory remain per declaration.** |
| OD8 | <a id="od8"></a>Global state: immutable globals everywhere; mutable state only as declared cells in unsafe-marked modules, reached through capabilities; no `static mut` | D8; pending (TRUST-6, R-0509) | R-0509, R-0496; V6 | decided 2026-10-29 by the owner: Austral's capability model, extended. (1) Constants only: no mutable global state of any kind (no `static mut`, no cells); a constant is truly immutable, has no interior mutability and never contains a capability, token or handle. (2) Global resources are linear tokens minted at startup: `main` receives a root resource value (in the spirit of Austral's `RootCapability`) and splits it; hardware and runtime singletons (allocator arena, UART and MMIO, panic buffer, errno, C libraries with internal state) are produced or taken only by `trusted fn` wrappers returning or taking linear tokens, and a gate lists those wrappers. (3) Tokens are ordinary values: every effect shows as a token parameter, under the existing loan and exclusivity rules (OD1, OD2, OD15), with no separate effect system. (4) Interrupt handlers, FFI callbacks and future threads get only the tokens explicitly given to them, by installation, transfer or a lock granting a borrow. (5) No life before `main`, no cleanup protocol for global state, and abort runs nothing (OD10). (6) An implicit-context mechanism, if ergonomics later demands one, is a new owner decision, never a hidden global. The cell variant was rejected after the Codex and Grok reviews (interrupts, FFI re-entrancy, linear cell contents, effect polymorphism, concurrency). Now TRUST-8 to TRUST-10 (pending, R-0557) Revised 2026-11-01 – 11-02: items 2 and 3 are superseded by the authority decision (grants handed to `main`; `with(...)` plus resource values); item 5 stands ([decisions](decisions.md#decided-2026-11-02-authority)) |
| OD9 | <a id="od9"></a>Modules and interfaces: one file per module, `pub` as the interface, interface artifacts generated by the compiler, no handwritten interface files | D9; pending (TIGHTENING_DECISIONS §5, step 6) | R-0492 and R-0497 (interface data); separate compilation in V6; OD20 | decided 2026-10-29 by the owner: one file per module with `pub` as the interface; interface artifacts generated by the compiler, no handwritten interface files; a gate diffs each module's generated interface between commits so any public-API change shows in review (R-0556) |
| OD10 | <a id="od10"></a>Arithmetic: checked by default, named wrapping and saturating operations, shifts with a checked count; an abort runs no deferred call | T-ARITH, recorded as settled (today's behaviour), with §4.5's abort rule | exits 2h and 2j, so V1a, V1b and V1c (checked `+ - *` and their traps); R-0493 | decided 2026-10-29 by the owner: integer arithmetic is checked by default; wrapping and saturating arithmetic are named operations; the shift count is checked; an abort runs no deferred call **Revised 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): plain arithmetic is admitted only with evidence that it cannot fail; wrapping, saturating and checked (`Result`) forms cover the rest; overflow is still never silent.** |
| OD11 | <a id="od11"></a>Casts: `as` only when lossless by value domain; every lossy conversion is a named function | T-CAST: ARITHMETIC_POLICY §8 (2026-10-21) and §4.5's value-domain rule; not implemented | exit 2k; the V1 increment that admits casts | decided 2026-10-29 by the owner: `as` only when lossless by value domain; every lossy conversion is a named function   Revised 2026-11-08: The `as` surface is removed; the value-domain restriction remains. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD12 | <a id="od12"></a>Contracts (H27): a pure, non-consuming specification judgment, with machine and mathematical arithmetic kept distinct | T-H27 and §4.5; pending (R-0473) | R-0473 (row 12); any V1a or V1b claim stated with a contract | decided 2026-10-29 by the owner: a contract is a pure, non-consuming specification judgment, with machine and mathematical arithmetic kept distinct |
| OD13 | <a id="od13"></a>Raw-pointer ownership: `ptr::read_owned`, an explicit replace or take through `&mut T`, a trusted ownership obligation for a raw address | T-RAWDUP and §4.5; implemented in landing train 6 (TRUST-7). **Provisional (bug 198):** the current compiler refuses a by-value `*p` of a non-Copy pointee through a raw pointer (E0311) and moves the value out only with the intrinsic `read_owned(p)`, with 26 std sites migrated; provisional until the owner answers | RocksDB slice 1 (its trusted binding code); R-0509, R-0514; V6 | decided 2026-10-29 by the owner: a value moves out of raw memory only through `read_owned(p)` or an explicit replace or take through `&mut T`, and a raw address carries a trusted ownership obligation; bug 198's provisional repair is final |
| OD14 | <a id="od14"></a>Type validity (G2, G13, G15, G16): one structural well-formedness judgment before specialization; function types that return a reference refused everywhere | T-G2, T-G13, T-G15, T-G16; implemented 2026-10-23 (G13, G15 and G16 recorded closed in the references chapter of the specification) | exit 2i, so every deliverable | decided 2026-10-29 by the owner: one structural well-formedness judgment runs before specialization, and function types that return a reference are refused everywhere |
| OD15 | <a id="od15"></a>G10: whole-owner freezing under a shared borrow stays. G19: no pass assumes `&mut` exclusivity, and the operational loan rules are defined now | T-G10 (keep the freeze) and T-G19 (the policy sentence) | exit 2i (the G10 decision record), so every deliverable; R-0496, R-0505 | decided 2026-10-29 by the owner. (a) Whole-owner freezing: a live borrow of any part of a value freezes the whole owner, and loans are keyed by the root binding (REF-11 as in the current compiler); this tightens OD2's part 2: at a call, two arguments that borrow the same root conflict whenever one is exclusive, even disjoint fields (`h(&mut a.f, &mut a.g)` is refused, as in the current compiler); OD1's "keyed by the root variable" stands. (b) The strict option: the language guarantees `&mut` exclusivity, which the checker enforces (OD2, OD15a), and no compiler pass or optimization may assume or exploit it until the checker's guarantee is proven in Lean (R-0499 with the Core semantics R-0496); until then the operational loan rules are defined now, G19 included: a pointer or alias derived from a loan is valid only while that loan lives. Now REF-11@3 (partial, bug 319, which OD23 adds) and REF-14 (pending, R-0496) **Canonical current root-based exclusivity subject: REF-11 (including OD23’s re-lent case); OD2 and OD23 refer here rather than defining separate variants.** |
| OD16 | <a id="od16"></a>A struct literal in an `if`, `while` or `match` head is refused unless parenthesized | not in the record. **Provisional (bug 212):** the current compiler reads an uppercase name followed by `{` in an `if`, `while` or `match` head as the start of a struct literal, refuses `if n > LIMIT { … }` with an E0001 that suggests parentheses, and states that case rule in `grammar/concrete.ebnf` and SYN-1; provisional until the owner answers | V1c (V1's surface grammar has conditionals and loops); R-0500 | decided 2026-10-29 by the owner: refused unless parenthesized, with no exceptions; the uniform rule replaces the uppercase-name heuristic (bug 212's provisional behaviour). Now SYN-4 (pending, bug 318); whether a literal inside a call's argument list in a head counts as parenthesized is OD34 |
| OD17 | <a id="od17"></a>A field write requires a `mut` binding. Bug 216: `s.y = 1` is accepted on a binding not declared `mut`, while `&mut s.y` and `a[i] = v` are refused | not in the record; bug 216 open | bug 216's repair (class 5, R-0499); V2 (aggregates) | decided 2026-10-29 by the owner: a field write requires a `mut` binding. Now OWN-10@2 (partial; bug 216 implements it) |
| OD18 | <a id="od18"></a>Match arms: the first matching arm in source order wins; an unreachable arm is refused. Today an unguarded catch-all arm is moved to the end (bug 213) | not in the record. **Provisional (bug 213):** the current compiler first moves unguarded catch-all arms after the other arms (CoreCanonicalize), so a specific arm written after a catch-all moves before it and stays selectable; in that Core order, it accepts an arm after the first unguarded catch-all and does not lower it, and does not refuse it; provisional until the owner answers | exit 2k (the match rules) and exit 2c's differential legs; V2 (match) | decided 2026-10-29 by the owner: the first matching arm in source order wins and an unreachable arm is refused; this changes the current compiler, where CoreCanonicalize moves unguarded catch-all arms to the end (bug 213's provisional behaviour) |
| OD19 | <a id="od19"></a>Outside the language list: the scope of [PROVABLE_V1](../legacy/docs/verification/PROVABLE_V1.md), that is, whether discarded statements, guards and ranges are admitted | open; it holds the model-coverage branch (`wip/model-coverage-3`) | that branch's landing; exit 2c's model-diff coverage | decided 2026-10-29 by the owner: the provable subset admits discarded statements, guards and ranges, each entering as its Core semantics lands (this unblocks `wip/model-coverage-3`) **Revised 2026-11-03: the guards and ranges fragments were superseded by OD55 and OD56 (2026-10-31), which removed those forms; discarded statements remain subject to the decided discard rules.** |
| OD20 | <a id="od20"></a>Outside the language list: the visibility of std's internal `std.libc` bindings | bug 226 open (a std API decision) | bug 226's repair (MOD-2); OD9 | decided 2026-10-29 by the owner: std's internal `std.libc` bindings are private to std; programs cannot see them |
| OD21 | <a id="od21"></a>Representation rights of a parent over its child module (added 2026-10-25, from bug 262): when a parent module imports its child's newtype or struct, every stage lets the parent construct the newtype and read and write the struct's private fields, because Check counts the children's declarations among the module's own for construction and field rights; Resolve also lets a parent name a child's newtype as a symbol without an import. Two options: enforce TYPE-11 as written (a newtype or private field is constructed or accessed only inside the module that declares it, so a child is another module), or amend TYPE-11 to grant a parent these rights over the declarations it imports from its children | the behaviour dates from construction rights slice 1 (2026-07-18); it contradicts TYPE-11@1's wording ("outside the module that declares it"); bug 262's record names `tests/programs/module_qualified_impl` as a program that applying TYPE-11 strictly would refuse; the wider impact is not yet measured (no `scripts/tools/rule_impact.sh` scan is recorded); bug 262's record (branch `wip/newtype-ctor-stage`) leaves the question to R-0011 and makes no recommendation | R-0011; the construction-rights fixtures (`module_qualified_impl` and bug 262's `error_262_*` and `regress_262_*` fixtures); bug 262's follow-up (whether Resolve binds a child's newtype in its parent) | decided 2026-10-29 by the owner: only the declaring module; a newtype is constructed, and a private field read or written, only inside the module that declares it, and a parent module gets no rights over its child (TYPE-11 enforced as written) |
| OD22 | <a id="od22"></a>Trust on an `impl` block (added 2026-10-25, from bug 189). Bug 189's repair made the parser refuse `trusted impl` (E0001) and moved trust onto each method (`trusted fn`, 175 methods marked), while TRUST-5@1 in [the specification](../legacy/docs/spec/trusted.md#TRUST-5) still says a `trusted fn` or `trusted impl` may perform raw-pointer operations. Two options: keep the refusal and amend TRUST-5 to drop `trusted impl`, or restore `trusted impl` as TRUST-5@1 states it and revert bug 189's refusal | **Provisional (bug 189):** the current compiler refuses `trusted impl` and trusts only methods declared `trusted fn`; the specification text is unchanged, so the current compiler and TRUST-5@1 disagree; bug 189's record cites the 2026-10-23 rule that a marker never confers trust (D10, itself OD7, proposed); provisional until the owner answers | bug 189's repair (exit 0b) and its pins (`error_189_trusted_impl_refused.con`, `check_trusted_method.sh`); TRUST-5; R-0509's trusted-base inventory; OD7 | decided 2026-10-29 by the owner: trust is per method, `trusted fn` only; `trusted impl` stays refused, so bug 189's provisional repair is final   Revised 2026-11-08: Trust remains per `trusted fn` declaration and `trusted impl` remains refused; receiver terminology is historical. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD23 | <a id="od23"></a>REF-11: every argument of a call, the receiver included, is overlap-checked against its root, re-lent `&mut` bindings included (added 2026-10-29, from a Grok review of the spec) | the current compiler exempts a re-lent reference binding (REF-11@2), so `r.add(r.step)` is accepted; bug 319 | exit 2q; R-0499 | decided 2026-10-29 by the owner ("strict across the board"): every argument of a call, the receiver included, is overlap-checked against the root, including re-lent `&mut` bindings, so `r.add(r.step)` is refused; read the Copy field into a `let` first. Now REF-11@3 (partial, bug 319) **Canonical current rule: REF-11 and OD15(a); this is the historical clarification of its re-lent case.**   Revised 2026-11-08: Overlap checking still covers every argument; receiver syntax is historical. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD24 | <a id="od24"></a>STMT-7: `main` returns `u8` or `Unit` (added 2026-10-29, from a Grok review of the spec) | the current compiler accepts any result type, masks an integer to 0–255 and maps `bool` natively; bug 320 | exit 2q; V1c | decided 2026-10-29 by the owner ("strict across the board"): `main` returns `u8` or `Unit` (exit 0); no masking, no bool mapping, no other result type. Now STMT-7@3 (partial, bug 320). Revised 2026-11-02 by the owner: `u8` only ([decisions](decisions.md#decided-2026-11-02-main)) |
| OD25 | <a id="od25"></a>PAT-3/PAT-5: ignoring a payload or a field is written (added 2026-10-29, from a Grok review of the spec) | a bare variant name ignores a Copy payload and a Copy struct `let` may omit fields; bug 321 | exit 2q; exit 2k | decided 2026-10-29 by the owner ("strict across the board"): a bare variant name is legal only for a fieldless variant; ignoring a payload is written `Variant { .. }` or `field: _`; a struct `let` names every field or ignores one explicitly with `field: _`. Now PAT-3@3 and PAT-5@3 (partial, bug 321) |
| OD26 | <a id="od26"></a>TYPE-6 with TRUST-1: operators take numbers only (added 2026-10-29, from a Grok review of the spec) | trusted and `Unsafe` code may compare raw pointers and add an integer to one; bug 322 | exit 2q; R-0502 | decided 2026-10-29 by the owner ("strict across the board"): arithmetic, shifts and comparisons take numbers only; pointer offset, difference and ordering are `ptr::offset` and named functions. Now TYPE-6@2 (partial, bug 322) |
| OD27 | <a id="od27"></a>STMT-6/OWN-15: `break <expr>` is refused at parse time (added 2026-10-29, from a Grok review of the spec) | a value after `break` in a `while` or `for` statement is parsed and dropped; bug 323 | exit 2q; exit 2j | decided 2026-10-29 by the owner ("strict across the board"): `break <expr>` is refused at parse time. Now STMT-6@2 (partial, bug 323) |
| OD28 | <a id="od28"></a>TRAIT-10: a `Destroy` bound is satisfied only by an impl (added 2026-10-29, from a Grok review of the spec) | every Copy type and every array of destroyable elements counts as `Destroy`; bug 324 | exit 2q; R-0499 | decided 2026-10-29 by the owner ("strict across the board"): a `Destroy` bound is satisfied only by an impl; Copy types are not `Destroy` (discard them with `discard`); arrays get one written impl, or one language impl that is its own spec entry. Now TRAIT-10@2 (partial, bug 324); which array form is OD35 |
| OD29 | <a id="od29"></a>OWN-7: a statement expression has type `Unit` (added 2026-10-29, from a Grok review of the spec) | only a syntactically pure non-Unit Copy value is refused (E0294); a call's result is dropped silently; bug 325 | exit 2q; exit 2j | decided 2026-10-29 by the owner ("strict across the board"): a statement expression must have type `Unit`; every other unused result needs `discard(e)`; the syntactic purity heuristic is removed. Now OWN-7@3 (partial, bug 325) |
| OD30 | <a id="od30"></a>MEM-4: `e.f` requires the struct or a reference to it (added 2026-10-29, from a Grok review of the spec) | a field access opens one `Heap` layer implicitly; bug 326 | exit 2q; R-0499 | decided 2026-10-29 by the owner ("strict across the board"): `e.f` requires `e` to be the struct or a reference to it; opening a `Heap` or `HeapArray` uses an explicit non-consuming place form; `*` stays the consuming move-out. Now MEM-4@3 (pending, bug 326); the place form's spelling is OD36 |
| OD31 | <a id="od31"></a>ARITH-2: no `Int` fallback for an unconstrained literal (added 2026-10-29, from a Grok review of the spec) | an unconstrained integer literal is `Int` and a float literal `Float64`; bug 327 | exit 2q; exit 2j | decided 2026-10-29 by the owner ("strict across the board"): an integer literal takes its type from its context, as today; the fallback to `Int` where nothing is expected is removed, so an unconstrained literal is refused; suffixes are not required; float literals get an explicit rule under the same principle. Now ARITH-2@2 (partial, bug 327)   Revised 2026-11-08: The no-Int-fallback rule remains; complementary suffix typing replaces the claim that suffixes are not required. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD32 | <a id="od32"></a>OWN-15: no receiver auto-borrow (added 2026-10-29, from a Grok review of the spec) | a `&self` or `&mut self` method on an owned place borrows it implicitly; bug 328 | exit 2q; R-0499 | decided 2026-10-29 by the owner ("strict across the board"): no receiver auto-borrow: a method with `&self` or `&mut self` on an owned place is written `(&s).m()` or `(&mut s).m()`; a receiver that is already a reference is unchanged. Now OWN-15@3 (pending, bug 328)  Revised 2026-11-08: the [removed-word answer](#decided-2026-11-08-removed-words) removes receivers entirely, superseding these receiver-call forms. |
| OD33 | <a id="od33"></a>Inline submodules under OD9 (added 2026-10-29, from recording OD9): OD9's answer is one file per module, and today the language also accepts an inline submodule (`mod m { ... }` inside its parent's file, used by most specification examples and many fixtures). Two options: inline submodules stay (a module is one file or one inline block), or every module is its own file and the inline form is refused. Recommendation: every module its own file, as OD9's answer reads; the specification's examples and the fixtures move their inline modules into project examples when exit 2q migrates the corpus. Austral has one module per file pair and no inline modules Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): no inline `mod m { }`: one file per module | the current compiler accepts inline submodules; MOD-7 (pending, R-0556) records OD9 without settling this; OPEN-33 | R-0556; the specification's examples and the fixture corpus | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): No inline `mod`; one file per module |
| OD34 | <a id="od34"></a>A struct literal inside a call's argument list, an index or an array literal within an `if`, `while` or `match` head (added 2026-10-29, while recording OD16): whether it counts as parenthesized under SYN-4. Two readings: only a grouped expression `( expr )` parenthesizes, so `if same(p, P { v: 1 }) { ... }` is refused; or any enclosing bracket does, so it is accepted (Rust's reading). Recommendation: any enclosing bracket, since inside a call's parentheses the head's `{` cannot be meant, and refusing it would require parentheses inside parentheses Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): only an enclosing `(` or `[` parenthesizes, stated as one invariant: in a condition head, a `{` at bracket depth zero opens the block | not in the record; the current compiler accepts it (the uppercase heuristic reads a struct literal anywhere in a head) | bug 318's repair (SYN-4); V1c | decided 2026-11-01 by the owner (final set): Only enclosing `(`/`[` parenthesize; `{` at depth 0 opens the block |
| OD35 | <a id="od35"></a>How an array satisfies a `Destroy` bound (added 2026-10-29, while recording OD28, which allows either form): one impl written in std for `[T; N]` with `T: Destroy`, or one language impl that is its own specification entry. Recommendation: the language impl, since an array's destruction is its elements' in order and std cannot write an impl generic over the length without const generics Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): a language impl `[T; N]: Destroy` when `T: Destroy`, elements destroyed in index order, with its own identity in coherence | the current compiler counts an array of destroyable elements as `Destroy` with no impl (bug 324) | bug 324's repair (TRAIT-10) | decided 2026-11-01 by the owner (final set): Language impl `[T; N]: Destroy` when `T: Destroy`, index order |
| OD36 | <a id="od36"></a>The spelling of the explicit non-consuming place form that opens a `Heap` or `HeapArray` (added 2026-10-29, while recording OD30, which requires one and keeps `*` as the consuming move-out). Options: a borrow through the cell (`(&h).f`, `(&mut h).f`), a named projection (`h.open().f`), or a dedicated operator. Recommendation: the borrow form, which needs no new syntax and matches OD32's explicit receiver borrow Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): only through a borrow block (`borrow h as r { r.f }`), no `(&h).f`; specify the result type for `Heap<T>`, `&Heap<T>` and `&mut Heap<T>`, one heap layer per block (MEM-4), and `HeapArray` elements | the current compiler opens one heap layer implicitly (`h.f` on `Heap<S>`, bug 326) | bug 326's repair (MEM-4) | decided 2026-11-01 by the owner (final set): Only through a borrow block; no `(&h).f`   Revised 2026-11-08: Opening remains restricted to borrow blocks. The [2026-11-27 ballot, Q9](#decided-2026-11-27-token-ballot) supersedes the spelling of the example with `borrow r = h { r.f }`. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD37 | <a id="od37"></a>The names of the pointer difference and ordering functions (added 2026-10-29, while recording OD26). Options: `ptr::diff(p, q) -> Int` and `ptr::cmp(p, q) -> Ordering` beside `ptr::offset`; or no ordering at all, only `ptr::addr(p)` (via `ptr::expose`) compared as integers. Recommendation: `ptr::diff` and `ptr::cmp`, both trusted, each with its provenance premise (same allocation) stated as an obligation; Austral has no named pointer-difference or ordering functions, and its `Pointer` and `Address` types are compared with the ordering operators Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): one trusted `ptr::diff` (same-allocation premise), ordering read from its sign, no `ptr::cmp`; specify the representability of its result, one-past pointers included (Q8 is marked agreed in the picks; ROADMAP records no owner answer for it) | trusted code compares raw pointers with `==` and `<` today (bug 322) | bug 322's repair (TYPE-6, TRUST-1) | decided 2026-11-01 by the owner (final set): One trusted `ptr::diff`, ordering from its sign, no `ptr::cmp` |
| OD38 | <a id="od38"></a>The root resource API (added 2026-10-29, while recording OD8). Options: `fn main(root: Root) -> u8` with trusted splitting functions (`root.split_alloc()`, `root.split_console()`, ...) returning linear tokens; or a fixed set of token parameters `main` may declare (`fn main(alloc: Alloc, io: Console)`). Recommendation: the single `Root` value, as Austral's `RootCapability`, split by trusted functions the wrapper gate lists Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): `fn main(root: Root) -> u8` (or Unit), `Root` split into linear tokens by trusted functions; specify the split functions and how leftover authority is consumed | `main` takes no parameters today (STMT-7) | R-0557 (TRUST-9) and STMT-7 | decided 2026-11-01 by the owner (final set): Superseded by the authority decision of 2026-11-01: there is no `Root` type; `main`'s parameters are the target's singletons, hosted `fn main() with(...) -> u8` and freestanding `fn main(uart: Uart, arena: Arena) with(Device, Alloc) -> u8`; revised 2026-11-02: `main` receives the target's grants and returns `u8` only ([decisions](decisions.md#decided-2026-11-02-authority)) |
| OD39 | <a id="od39"></a>The interface artifact format (added 2026-10-29, while recording OD9). Options: a generated `.coni` text file per module beside the build output; a JSON interface in the build directory; or the `pub` declarations rendered as Concrete source. Recommendation: rendered Concrete source (declarations without bodies), deterministic and reviewable as a diff Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): the `pub` declarations rendered as Concrete source without bodies, generated by the compiler, with an API-diff gate; it also carries private layout, impl methods, attributes, constants, capabilities and generic bodies, and is not read as FFI-6 bodyless foreign bindings | the compiler has the declaration-level `FileSummary` and `--report interface`, but no persisted per-module interface artifact and no API-diff gate of the proposed form | R-0556 (MOD-7) | decided 2026-11-01 by the owner (final set): `pub` decls rendered as Concrete source, compiler-generated, API-diff gate |
| OD40 | <a id="od40"></a>PAT-9 and the fallback arm of a desugared `if let`, `let ... else` or `while let` (added 2026-10-29, while fixing bug 317). Options: the fallback arm is not a written arm and is not judged; or it is judged, so `if let` over a one-variant enum is refused as unreachable. Recommendation: not judged, since the source has no arm to delete Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): moot if OD52 removes the desugared forms | `if let` over a one-variant enum is accepted | bug 317's repair (PAT-9) | decided 2026-11-01 by the owner (final set): Moot: OD52 removed `if let`/`while let`/`let...else` |
| OD41 | <a id="od41"></a>PAT-9 and integer ranges that span their type (added 2026-10-29, while fixing bug 317). Options: a catch-all after ranges covering the whole integer type is not refused (PAT-2 still requires it); or it is refused and PAT-2 is relaxed to accept ranges that cover the type. Recommendation: not refused, keeping PAT-2 as decided Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): close as range-specific under OD56, recording in PAT-2 and PAT-9 that an integer match still needs a catch-all and that listing every literal is not coverage | such a match is accepted | bug 317's repair (PAT-9, PAT-2) | decided 2026-11-01 by the owner (final set): Close as range-specific; integer matches keep a required catch-all, listing every literal is not coverage |
| OD42 | <a id="od42"></a>Comparisons on `bool` and `char` under OD26 (added 2026-10-29, while recording OD26, whose answer says "arithmetic, shifts and comparisons take numbers only"). Two readings: numbers only, so `b == true` and `c < 'z'` are refused (a `bool` is tested directly, a `char` converted by a named function); or "numbers" excludes pointers only, and `bool` and `char` keep equality (and `char` ordering). Recommendation: keep `==` and `!=` on `bool` and `char` and ordering on `char`, and refuse only pointers, which is what OD26's alignment with TRUST-1 is about Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): keep `==` and `!=` on `bool` and `char` and ordering on `char`, refuse ordering on `bool`; amend TYPE-6 and OD26 explicitly | the current compiler compares `bool` and `char` | bug 322's repair (TYPE-6) | decided 2026-11-01 by the owner (final set): Keep `==`/`!=` on bool/char and `<` on char; refuse ordering on bool Revised 2026-11-08: the single-quoted example is now a `u8` byte literal under the [literal answers](#decided-2026-11-08-language-literals); this does not remove the `char` type. Revised 2026-11-12: the mixed char/byte example is superseded by the [char decision](#decided-2026-11-12-char). |
| OD43 | <a id="od43"></a>How a type position resolves a name (added 2026-10-29, from the spec gap bug 229's ruling found). Options: (a) the current compiler's rules: type positions search the type namespace only, a user `enum Option` is always the builtin, and a parent sees its child's newtypes; (b) a user declaration shadows a builtin of the same name, with a warning; (c) a user type may not take a builtin type's name (refused). Recommendation: (c), which removes the shadowing question entirely; Austral reserves its builtin type names the same way Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): (c) refused, for builtin-name collisions only, with the complete reserved set published (also for aliases and import renames); this answer would not retire OD43, whose type-versus-value lookup and child-module questions stay open in it. A user `struct Copy HeapArray` is treated as linear today | the current compiler follows (a) | MOD-1; bug 229's record | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse builtin-name collisions, publish reserved set. Completed 2026-11-02 by the owner: one namespace per module, and a child module's declarations only through `child::T` or an import ([decisions](decisions.md#decided-2026-11-02-namespace))  Revised 2026-11-08: [imported uses](#decided-2026-11-08-imports-qualified) must stay qualified after import; the `as` alias spelling is removed by the [removed-word answer](#decided-2026-11-08-removed-words). |
| OD44 | <a id="od44"></a>Two packages of one program that define the same top-level module name (added 2026-10-29, from bug 074's ruling). Options: (a) refused when the project loads, naming both packages (the current compiler); (b) module paths are qualified by their package, so both coexist. Recommendation: (a) until packages depend on packages (R-0440), then revisit with (b) Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): (a) refused at load, naming both packages, until packages depend on packages (R-0440) | the current compiler refuses (bug 074) | MOD-1, MOD-4; R-0440 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse at load, naming both, until R-0440 |
| OD45 | <a id="od45"></a>Capability-variable inference (added 2026-10-29, from bug 063's ruling). Main today binds a callee's `cap C` variable from the capability set of an argument's function type when its type peek (`PeekType`) can compute that type without checking the argument, and refuses a variable no argument determines (E0242, `pick_generic::<i64>()`). Options: (a) specify the current compiler's peek-based rule, listing the argument forms it covers; (b) bind from the checked type of every argument, whatever its form; (c) require an explicit capability argument whenever an argument is not a name. Recommendation: (b), so whether a call infers does not depend on the argument's spelling Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): (b) bind from the checked type of every argument; refuse unresolved or inconsistent ones; no result-context inference | the current compiler is (a) without the list | TRUST-4, TYPE-1; bug 063's record | decided 2026-11-01 by the owner (final set): Bind from checked type of every argument; no result-context. **Revised by the owner 2026-11-05 (row Q5.1/Q5.4, [revision](#decided-2026-11-05-revisions)): capability arguments are written explicitly at every polymorphic call and checked; no capability inference** |
| OD46 | <a id="od46"></a>Generic type-argument inference (added 2026-10-29, from bug 308's ruling). Main today binds each type parameter from the types its peek (`PeekType`) computes for the arguments given for it, a value `if` or `match` included since bug 308, but answers `.placeholder` for a generic call's result and some arms with binders, and refuses a parameter no argument determines; it never infers from the expected result type. Options: (a) specify the current compiler's peek-based rule, listing the forms it covers; (b) bind from the checked type of every argument, whatever its form; (c) also infer from the expected type at the call site. Recommendation: (b), local and predictable, with explicit type arguments for the rest; Austral infers type parameters from the arguments, and a `let` declaration's type can disambiguate a return-type-polymorphic call Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): (b) from checked argument types only, never from the expected result; arguments that need an expected type are refused, not defaulted | the current compiler is (a) without the list | TYPE-13, TYPE-15; bug 308's record | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): From checked argument types only |
| OD47 | <a id="od47"></a>Loops: `while` and a counted range loop (added 2026-10-29) | the current compiler has `while` and the C-style `for (init; cond; step)`, `for (cond)` and `for { }`; bug 331 | exit 2q; R-0499; V1a's loops and exits | decided 2026-10-29 by the owner: (1) the C-style `for` is removed in every form; (2) loops are `while cond { ... }` and `for i from a until b { ... }`: half-open (`a`, ..., `b - 1`, empty when `a >= b`), the index immutable in the body, `a` and `b` evaluated once before the first iteration, the index of the bounds' integer type (both bounds of one type), `break` and `continue` as usual (`continue` advances to the next index), `from` and `until` reserved (whether reserved or contextual was reopened by the reviews of that day: OD50), LL(1) as `for` IDENT `from` expr `until` expr block with the restricted head expression for `b` (OD16); (3) in Core the counted loop desugars to the one `while` form, carrying its termination measure `b - i`. Now STMT-6@3, STMT-11@2 and STMT-12 (pending, bug 331) |
| OD48 | <a id="od48"></a>The index type of a counted loop over two literals (added 2026-10-29, while recording OD47). Options: (a) refused, as OD31 refuses any literal with no expected type (write `for i from 0 until n` with a typed bound, or annotate); (b) the index is `Int` there. Recommendation: (a), consistent with OD31 Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): (a) refused, as OD31 refuses any literal with no expected type; a typed bound supplies the other bound's type, in either order | the counted loop is not in the current compiler | bug 331's repair (STMT-6) | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refused, as OD31  Derived consequence of the 2026-11-08 [literal answers](#decided-2026-11-08-language-literals): a literal-only loop needs a suffixed bound to supply its type; the other bound uses that expected type without a suffix. This is not an owner-named revision of OD48. |
| OD49 | <a id="od49"></a>The arithmetic of a counted loop's termination measure (added 2026-10-29, while recording OD47). Options: (a) the measure is a mathematical integer in the proof only, never computed at run time; (b) it is computed in the unsigned type of the bounds' width; (c) a counted loop whose `b - a` cannot be represented is refused. Recommendation: (a): the loop compares `i < b` and increments `i`, which cannot overflow below `b`, so the measure need not exist at run time Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): (a) a mathematical integer in the proof only, never computed at run time | the counted loop is not in the current compiler | bug 331's repair; the contracts chapter's loop variant | decided 2026-11-01 by the owner (final set): Mathematical integer in the proof only |
| OD50 | <a id="od50"></a>Reserved or contextual `from` and `until` (added 2026-10-29, from the reviews of OD47). Options: (a) reserved words everywhere, as OD47 first said: `let from: Int` is refused and the lexer has two more keywords; (b) contextual keywords, meaningful only between `for IDENT` and the block, so existing names stay legal. Recommendation: (a), one lexical rule and no context-dependent tokens, at the cost of two names; Austral reserves its loop words Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): (a) reserved everywhere | the current compiler has neither word (bug 331) | bug 331's repair; SYN-1 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Reserved everywhere |
| OD51 | <a id="od51"></a>Reverse, stepped and collection iteration (added 2026-10-29, from the reviews of OD47). Options: (a) none: the counted loop is ascending by one, everything else is a `while`; (b) add a descending form (`for i from a down until b`) and a step (`by k`) later, each its own decision; (c) add iteration over a collection. Recommendation: (a) now, revisiting (b) when a workload needs it; a `while` keeps the proof story at one loop construct Reviewed pick (2026-10-30, a recommendation that supersedes the recommendation above where they differ): (a) none now; each a later decision when a workload needs it | the current compiler has no counted loop (bug 331) | STMT-6 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): None now |
| OD52 | <a id="od52"></a>`if let`, `while let` and `let ... else` (added 2026-10-30, item S1 of the owner picks of that day). Question: Whether `if let`, `while let` and `let ... else` stay in the language or are removed in favour of `match`. Options: (a) keep the three forms (PAT-6, their desugaring to `match`); (b) remove them, `match` being the only refutable pattern form. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (b) remove. Austral: none of the three; `case` is the only refutable form | all three are accepted and desugar to a `match` with a catch-all arm (PAT-6) | PAT-6, PAT-8, PAT-9, OPEN-40, SYN-1 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Remove |
| OD53 | <a id="od53"></a>Struct update `..base` (added 2026-10-30, item S2 of the owner picks of that day). Question: Whether the struct update form `S { a: 1, ..base }` stays in the language. Options: (a) keep it; (b) remove it, every field written. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (b) remove. Austral: no struct update; every field is written | accepted (TYPE-7, OWN-15's value flow for `..base`) | TYPE-7, OWN-15 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Remove |
| OD54 | <a id="od54"></a>`newtype` and `.0` (added 2026-10-30, item S3 of the owner picks of that day). Question: Whether `newtype` declarations and the `.0` projection stay, or a one-field struct with a private field replaces them. Options: (a) keep `newtype` and `.0`; (b) remove both, using a one-field struct whose field is private to its module. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (b) remove. Austral: no newtype; a type is made opaque by the module interface hiding its definition (a record being one possible definition) | `newtype` declarations and `.0` are accepted; `unwrap(id)` is an intrinsic | TYPE-7, TYPE-11, ARITH-5 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Remove |
| OD55 | <a id="od55"></a>Match guards (added 2026-10-30, item S10 of the owner picks of that day). Question: Whether match guards (`pattern if cond =>`) stay in the language. Options: (a) keep them (PAT-4); (b) remove them, the condition written inside the arm. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (b) remove. Austral: no guards | guards are accepted and read-only (PAT-4) | PAT-4, PAT-2, PAT-9 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Remove |
| OD56 | <a id="od56"></a>Range patterns (added 2026-10-30, item S11 of the owner picks of that day). Question: Whether integer range patterns (`1..=9 =>`) stay in the language (this amends OD19). Options: (a) keep them (PAT-7); (b) remove them, the comparison written in the arm or an `if` chain. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (b) remove; then close OPEN-41 as range-specific, recording in PAT-2 and PAT-9 that an integer match still needs a catch-all and that listing every literal is not coverage, so that catch-all is never unreachable. Austral: no range patterns | range patterns are accepted (PAT-7) | PAT-7, PAT-2, PAT-9, OPEN-41, OD19 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Remove; close OD41 as range-specific |
| OD57 | <a id="od57"></a>The region name of a borrow block (added 2026-10-30, item S12b of the owner picks of that day). Question: Whether a borrow block keeps its region name (`borrow x as r in R { }`) or drops `in R`. Options: (a) keep `in R`; (b) drop it, the block itself being the region. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (b) drop `in R`. Austral: the borrow statement names its region (`borrow x as r in R do ... end`); anonymous borrows `&x` in call arguments name none | the region name is written and has no other use in the language | REF-8, REF-11, SCOPE-D1 | decided 2026-11-01 by the owner (final set): Drop `in R`  Revised 2026-11-08: the [removed-word answer](#decided-2026-11-08-removed-words) removes `as` from borrow syntax. The [2026-11-27 ballot, Q9](#decided-2026-11-27-token-ballot) supersedes that spelling with the binder-first form. |
| OD58 | <a id="od58"></a>Borrow blocks stay (added 2026-10-30, item S12 of the owner picks of that day). Question: Whether borrow blocks (`borrow x as r in R { }`, as written today) stay the way to hold a reference across statements. Options: (a) keep them; (b) remove them, references living only within one call's arguments. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) keep (recorded as already agreed in the picks; no owner record yet). Austral: the borrow statement is the way to hold a reference across statements | borrow blocks are accepted (REF-8, REF-11) | REF-6, REF-8, REF-11, OPEN-36 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Keep  Revised 2026-11-08: the [removed-word answer](#decided-2026-11-08-removed-words) removes `as` from borrow syntax. The [2026-11-27 ballot, Q9](#decided-2026-11-27-token-ballot) supersedes that spelling with the binder-first form. |
| OD59 | <a id="od59"></a>One way to consume a `Heap` (added 2026-10-30, item S7 of the owner picks of that day). Question: Which operations consume a `Heap<T>`: the move-out `*h` (OD30), `destroy(h)`, `free(h)` or a new `take(h)`. Options: (a) keep `*h` and `free(h)` as today; (b) `*h` as move-out-and-free and `destroy(h)` extended to a Heap, `free` deleted, no `take`; (c) `take(h)` replaces `*h` as the move-out, `destroy(h)` extended to a Heap, `free` deleted. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (b): `*h` and a `destroy(h)` extended to a Heap, no `free`, no `take` (a `take` would be another spelling of `*h`). Austral: not checked | `*h` moves out and frees and `free(h)` frees the cell and returns its value (MEM-5); `destroy(h)` on a Heap is refused (E0272: destroy() requires a named type) | MEM-5, OWN-13, OPEN-36 | decided 2026-11-01 by the owner (final set): `*h` + `destroy(h)`, no `free`, no `take` |
| OD60 | <a id="od60"></a>One consuming receiver form for `Destroy` (added 2026-10-30, item S8 of the owner picks of that day). Question: Whether `Destroy` is implemented through one consuming receiver form only. Options: (a) keep the receiver forms the current compiler accepts; (b) one consuming form (`fn destroy(self)`) only. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (b) one consuming form. Austral: no destructor trait; a linear type's module exports an ordinary consuming function | a `Destroy` impl may take `self` or `&self`; `&mut self` is refused (E0587) | OWN-13, TRAIT-9, TRAIT-10 | decided 2026-11-01 by the owner (final set): One consuming form   Revised 2026-11-08: The consuming protocol remains; its receiver syntax is removed. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD61 | <a id="od61"></a>One coordinated removal list (added 2026-10-30, item review new 7 of the owner picks of that day). Question: Whether the decided and proposed removals (inline `mod`, the C-style `for`, `if let` / `while let` / `let ... else`, `newtype`, `..base`, range patterns, guards, `in R`, `break <expr>` and the `trusted mod` marker) are migrated as one coordinated list. Options: (a) one list, migrated in exit 2q's single transition; (b) each removal on its own schedule. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) one list, including dropping TRUST-6's `trusted mod` marker, which S14 removes (S14 is marked agreed in the picks; ROADMAP records no owner answer for it). Austral: not applicable | TRUST-6 (pending) still requires the `trusted mod` marker, which S14's pick would drop (no owner answer is recorded for S14) | TRUST-6, STMT-6, PAT-6, PAT-7, PAT-4, TYPE-7, MOD-4, SYN-1 | decided 2026-11-01 by the owner (final set): One list (incl. dropping `trusted mod`) |
| OD62 | <a id="od62"></a>Unused values and variables (added 2026-10-30, item Q3 of the owner picks of that day). Question: Whether an unused local variable or parameter is refused (Go's rule) and whether an unused `Result` or `Option` may be dropped by `discard`. Options: (a) refuse only an unused `Result` or `Option` (OWN-6); (b) Go's rule: any unused local or parameter is refused (an intentionally unused parameter is named `_`), and `discard` refuses `Result` and `Option`. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (b), stated as one invariant: every name a body binds is used or is `_` (a bodyless declaration has no body, so needs no exception); `discard` and wildcard drops refuse `Result` and `Option`, Copy or not; to clarify: `_` as a loop index, and an unused `&mut` binding under REF-10. Austral: not checked | unused Copy locals and parameters are accepted; OWN-6 refuses an unused fallible result | OWN-5, OWN-6, OWN-7, REF-10 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Every bound name used or `_`; `discard` refuses Result/Option |
| OD63 | <a id="od63"></a>Float literals take their expected type (added 2026-10-30, item Q4 of the owner picks of that day). Question: Whether a float literal takes the float type its position expects and is refused where nothing is expected, as ARITH-2@2 states under OD31's note that float literals get an explicit rule under the same principle. Options: (a) yes, as ARITH-2@2 states for integers and floats alike; (b) a float literal defaults to `f64`. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a). Austral: not checked | `let x = 1.5;` is accepted as `Float64` (ARITH-2@2 is partial, bug 327) | ARITH-2, ARITH-7 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Expected type, refused where none |
| OD64 | <a id="od64"></a>Raw pointers derived from a borrow (added 2026-10-30, item G19 of the owner picks of that day). Question: What a raw pointer derived from a borrow may do: whether it is valid only while the borrow lives, may escape the borrow block, may be passed to C, and how extern parameters say so. Options: (a) valid only while the borrow lives and never escaping it; (b) the operational loan rules of REF-14 only. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a): no returning, no escaping storage (a local `let` inside the block stays allowed), no converting to an integer and no capturing in an outer `defer`; borrow-derived pointers go only to call-only `extern` parameters; C uses it only during a call (memory C keeps must come from an allocation with its own owner); `extern` parameters say call-only (the default) or kept; field pointers come from the same borrow of the whole owner; deferred calls in the block run before the borrow ends; provenance survives copies, offsets, field pointers, helpers and indirect calls; a shared borrow never yields write access; `ptr::expose` is refused on such a pointer; the annotation's syntax gets an LL(1) check. Austral: not checked | no pass assumes `&mut` exclusivity (OD15); REF-14 bounds aliases by their loan | REF-14, TRUST-1, TRUST-3, FFI-3, OWN-12 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Valid only inside the borrow; call-only extern params |
| OD65 | <a id="od65"></a>Empty structs (added 2026-10-30, item review new 1 of the owner picks of that day). Question: Whether a struct with no fields (`struct S {}`) is allowed, as a unit-like type for capability and root tokens, or refused. Options: (a) allowed; (b) refused. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): none given (raised by the review). Austral: not checked | the parser accepts `struct S {}` and `S {}`; the grammar requires at least one field | TYPE-7, TYPE-16, TRUST-9, OPEN-38 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Allow |
| OD66 | <a id="od66"></a>The unit literal `()` (added 2026-10-30, item review new 2 of the owner picks of that day). Question: Whether `()` is the unit value's literal, given that the grammar has no production for it. Options: (a) add `()` to the grammar; (b) no unit literal, Unit produced only by a statement or a Unit call. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): none given (raised by the review). Austral: the unit value is written `nil` | the grammar has no production for `()` | SYN-1, TYPE-4 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Add `()` |
| OD67 | <a id="od67"></a>Locals that reuse a top-level name (added 2026-10-30, item review new 4 (SCOPE-4) of the owner picks of that day). Question: Whether a local binding may reuse the name of a top-level function, an import alias or an intrinsic (MEMORY_SEMANTICS §15.4 also lists constants). Options: (a) allowed, as today; (b) refused, as SCOPE-1 refuses shadowing a local. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): none given (raised by the review). Austral: not checked | allowed | SCOPE-1, SCOPE-2, MOD-1 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse  Revised 2026-11-08: [imported uses](#decided-2026-11-08-imports-qualified) must stay qualified after import; the `as` alias spelling is removed by the [removed-word answer](#decided-2026-11-08-removed-words). |
| OD68 | <a id="od68"></a>Failure inside a deferred call (added 2026-10-30, item review new 5 of the owner picks of that day). Question: What OWN-12's text says about a failure inside a deferred call, given that an abort runs no deferred call (STMT-1, STMT-2). Options: (a) OWN-12 states that a trap inside a deferred call ends the program and runs no further deferred call, as STMT-2 and OD10 say for every abort; (b) the remaining deferred calls still run after a trapping one, which would amend STMT-2 and OD10. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): none given (raised by the review). Austral: not checked | failure is abort only (STMT-2); OWN-12's rationale leaves the case open | OWN-12, STMT-1, STMT-2, STMT-11 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Trap ends the program, no further deferred call |
| OD69 | <a id="od69"></a>What "the remaining locals are destroyed" means (added 2026-10-30, item review new 6 of the owner picks of that day). Question: Whether STMT-11's last exit step ("the remaining locals are destroyed") means storage teardown only, with no synthesized `Destroy` call, as OWN-13 requires. Options: (a) storage teardown only, no call, as OWN-13 requires; (b) a remaining local whose type implements `Destroy` is destroyed by a synthesized call, which would amend OWN-13. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): none given (raised by the review). Austral: no implicit destruction | nothing is destroyed implicitly (OWN-13) | STMT-11, OWN-13 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Storage teardown only |
| OD70 | <a id="od70"></a>Struct fields with no comma (added 2026-10-30, item P2 of the owner picks of that day). Question: Whether struct fields written without a separating comma (`struct S { a: i32 b: i32 }`) are refused. Options: (a) refused, the grammar wins; (b) the grammar adds the form. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) refuse. Austral: separators are required | the parser accepts it | SYN-1 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse |
| OD71 | <a id="od71"></a>Enum variants with no comma (added 2026-10-30, item P3 of the owner picks of that day). Question: Whether enum variants written without a separating comma are refused. Options: (a) refused; (b) the grammar adds the form. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) refuse. Austral: separators are required | the parser accepts it | SYN-1 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse |
| OD72 | <a id="od72"></a>An enum with no variants (added 2026-10-30, item P4 of the owner picks of that day). Question: Whether an empty enum `enum E { }` is refused or is the uninhabited type. Options: (a) refused; (b) the grammar adds it as the uninhabited type. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) refuse until a workload needs an uninhabited type. Austral: not checked | the parser accepts it | SYN-1, PAT-2 | decided 2026-11-01 by the owner (final set): Refuse until a workload needs it |
| OD73 | <a id="od73"></a>Reserved words used as identifiers (added 2026-10-30, item P5 of the owner picks of that day). Question: Whether `cap` and `type`, which the lexer reserves, are refused as identifiers where the parser lets them through. Options: (a) refused, reserved words stay reserved; (b) the grammar lets them through there. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) refuse. Austral: keywords are reserved | `expectIdent` accepts `cap` (and `type`) as a variant name | SYN-1 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse |
| OD74 | <a id="od74"></a>A raw pointer type with no qualifier (added 2026-10-30, item P6 of the owner picks of that day). Question: Whether a bare `*T` is refused or read as `*mut T`. Options: (a) refused, `*const` or `*mut` required; (b) the grammar adds `*T` as `*mut T`. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) refuse; the qualifier is the safety-relevant part. Austral: not applicable | the parser reads `*T` as `*mut T` | SYN-1, TRUST-1 | decided 2026-11-01 by the owner (final set): Refuse; qualifier required |
| OD75 | <a id="od75"></a>An empty type parameter list (added 2026-10-30, item P7 of the owner picks of that day). Question: Whether `impl<> S` (an empty type parameter list) is refused. Options: (a) refused; (b) the grammar adds it. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) refuse. Austral: not applicable | the parser accepts it | SYN-1 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse |
| OD76 | <a id="od76"></a>Unqualified struct patterns in `match` (added 2026-10-30, item G1-b of the owner picks of that day). Question: Whether an unqualified struct pattern is allowed in `match` (`match s { S { a } => ... }`), given that only `let` destructures structs today (the `if let` form follows OD52). Options: (a) refused in `match`, PAT-1's wording fixed to say so; (b) allowed. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) refuse in `match`; fix PAT-1's wording. Austral: not checked | the parser refuses it in `match` and `if let` and accepts it in `let` | PAT-1, PAT-5, SYN-1 | decided 2026-11-01 by the owner (final set): Refuse in `match`; fix PAT-1 |
| OD77 | <a id="od77"></a>Resync the grammar to the decided language (added 2026-10-30, item B of the owner picks of that day). Question: Whether `grammar/concrete.ebnf` is resynchronized for the items the language already decided: `E#V` becomes `E::V`, binding renaming, a function body with no trailing value and `;` for bodyless functions, no generic trait methods, assignment targets are places, unknown attribute names refused, and no `break <expr>`. Options: (a) approve the resync, as actual productions with a factored `place` prefix for assignment; (b) defer it, the divergences staying recorded in grammar/conformance_known.tsv (the decided language does not change either way). Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) approve, with actual productions, a `place` prefix and `break <expr>` removed. Austral: not applicable | the grammar is stale on these items (grammar/conformance_known.tsv) | SYN-1, PAT-1, STMT-6, STMT-8, OWN-8, FFI-6 | decided 2026-11-01 by the owner (final set): Approve resync with actual productions |
| OD78 | <a id="od78"></a>`mod X;` in the grammar (added 2026-10-30, item C1 (review new 3) of the owner picks of that day). Question: Whether the grammar gains `mod name;` (a module in its own file), which the parser accepts and OD33's pick would make the only module form. Options: (a) add it to the grammar; (b) keep the recorded divergence for now. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) add, item by item. Austral: each module is its own pair of files | the parser accepts it; the grammar lacks it | MOD-4, OPEN-33, SYN-1 | decided 2026-11-01 by the owner (final set): Add `mod X;` item by item |
| OD79 | <a id="od79"></a>`assert` in the grammar (added 2026-10-30, item C2 of the owner picks of that day). Question: Whether the grammar gains the proof-annotation statement `assert expr;`. Options: (a) add it to the grammar; (b) remove it from the parser, so the language loses the form; (c) keep the recorded divergence for now. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): individual review required; no pick recorded. Austral: not checked | the parser accepts it | CON-2, CON-3, SYN-1 | decided 2026-11-01 by the owner (final set): Add `assert`. Extended 2026-11-06 by `assert(e) by thm(...)` ([SPARK row](#decided-project-spark-2026-11-06)) |
| OD80 | <a id="od80"></a>`assume` in the grammar (added 2026-10-30, item C3 of the owner picks of that day). Question: Whether the grammar gains the proof-annotation statement `assume expr;`. Options: (a) add it to the grammar; (b) remove it from the parser, so the language loses the form; (c) keep the recorded divergence for now. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): individual review required; no pick recorded. Austral: not checked | the parser accepts it | CON-2, CON-3, SYN-1 | decided 2026-11-01 by the owner (final set): Keep `assume`, tracked: every claim depending on it is marked assumed **Qualified 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): `assume` cannot admit an operation in safe code.** |
| OD81 | <a id="od81"></a>`ghost let` in the grammar (added 2026-10-30, item C4 of the owner picks of that day). Question: Whether the grammar gains the proof-only binding `ghost let` (with `ghost` a contextual keyword). Options: (a) add it to the grammar; (b) remove it from the parser, so the language loses the form; (c) keep the recorded divergence for now. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): individual review required; no pick recorded. Austral: not applicable | the parser accepts it | CON-4, SYN-1 | decided 2026-11-01 by the owner (final set): Add, with `ghost` reserved |
| OD82 | <a id="od82"></a>Loop contract attributes and where attributes attach (added 2026-10-30, item C5 (R7) of the owner picks of that day). Question: Whether the grammar gains `#[invariant(e)]` and `#[variant(e)]` before a loop, and whether attributes attach by kind (declaration attributes to the next declaration, loop attributes to the next loop). Options: (a) add them to the grammar and attach attributes by kind; (b) remove them from the parser; (c) keep the recorded divergence for now. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a): attach by kind, declaration attributes to the next declaration, `#[invariant]` and `#[variant]` to the next loop. Austral: not checked | the parser accepts them | CON-2, STMT-12, SYN-1 | decided 2026-11-01 by the owner (final set): Add; attributes attach by kind **Extended 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): `#[variant]` also attaches to a function, one measure per recursive cycle; `#[may_not_terminate("reason")]` also attaches as a prefix to an expression (an indirect call), through one attribute-prefix production in statements.** |
| OD83 | <a id="od83"></a>The call-site allocator binding in the grammar (added 2026-10-30, item C6 of the owner picks of that day). Question: Whether the grammar gains the call-site allocator binding `f(...) with(Alloc = e)`. Options: (a) add it to the grammar; (b) remove it from the parser, so the language loses the form; (c) keep the recorded divergence for now. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): individual review required; no pick recorded. Austral: not checked | the parser accepts it | TRUST-4, MEM-5, SYN-1 | decided 2026-11-01 by the owner (final set): No call-site binding `f(...) with(Alloc = e)`. Under the authority decision, one allocator form per target: hosted, `with(Alloc)` and no allocator value; freestanding, an `Arena` parameter plus `with(Alloc)`. Revised 2026-11-02 by the owner's rule: one form on every target, an `Allocator<A>` value plus `with(Alloc)` ([decisions](decisions.md#decided-2026-11-02-allocation)) |
| OD84 | <a id="od84"></a>Struct destructuring `let` in the grammar (added 2026-10-30, item C7 of the owner picks of that day). Question: Whether the grammar gains struct destructuring `let S { a } = e;`. Options: (a) add it to the grammar; (b) remove it from the parser, so the language loses the form; (c) keep the recorded divergence for now. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): individual review required; no pick recorded. Austral: destructuring `let` of records exists (not checked) | the parser accepts it (PAT-5) | PAT-5, SYN-1 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Add struct-destructuring `let` |
| OD85 | <a id="od85"></a>Variant destructuring with `else` in the grammar (added 2026-10-30, item C8 of the owner picks of that day). Question: Whether the grammar gains `let E::V { a } = e else { ... };`, which OD52's pick would remove. Options: (a) add it to the grammar; (b) remove it from the parser, so the language loses the form; (c) keep the recorded divergence for now. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): follows OD52 (removed under its pick). Austral: no `let ... else` | the parser accepts it (PAT-8) | PAT-8, OPEN-52, SYN-1 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Remove (follows OD52) |
| OD86 | <a id="od86"></a>The body of an unbraced match arm (added 2026-10-30, item R1 of the owner picks of that day). Question: Whether the grammar narrows an unbraced match-arm body to an expression, a block or `return`, which is what the parser accepts (`continue;` as an unbraced body is refused). Options: (a) narrow the grammar; (b) widen the parser. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) narrow. Austral: not applicable | the parser accepts an expression, a block or `return` as an unbraced arm body and refuses other statements | SYN-1, PAT-3 | decided 2026-11-01 by the owner (final set): Narrow |
| OD87 | <a id="od87"></a>Capability arguments in an expression turbofish (added 2026-10-30, item R2/R3 of the owner picks of that day). Question: Whether capability arguments (`T + C`, `{}`) may be written in an expression or method turbofish. Options: (a) the grammar narrows to type arguments there until a workload needs them; (b) the parser adds them. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) narrow. Austral: not applicable | the parser refuses them; the grammar derives them | SYN-1, TRUST-4, OPEN-45 | decided 2026-11-01 by the owner (final set): Accept explicit capability arguments in a turbofish (inference fills omitted ones). **Revised by the owner 2026-11-05 (row Q5.1/Q5.4, [revision](#decided-2026-11-05-revisions)): explicit capability arguments are required; inference no longer fills omitted ones** |
| OD88 | <a id="od88"></a>The shape of capability arguments (added 2026-10-30, item R8 of the owner picks of that day). Question: Whether the grammar states the capability-argument shape rules the parser checks (a union of names only; type arguments before capability arguments). Options: (a) state them in the grammar; (b) leave them to the parser. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a). Austral: not applicable | the parser checks them; the grammar does not | SYN-1, TRUST-4 | decided 2026-11-01 by the owner (final set): State in grammar |
| OD89 | <a id="od89"></a>Capability parameters on a trait impl (added 2026-10-30, item R9 of the parser/grammar divergence report of 2026-10). Question: Whether a trait impl may declare capability parameters, which the grammar derives and the parser refuses. Options: (a) refused, the grammar narrowed; (b) allowed. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): none given (in the divergence report, not the picks). Austral: not applicable | the parser refuses them (declare them on an inherent impl) | SYN-1, TRAIT-9, TRUST-4 | decided 2026-11-01 by the owner (final set): Refuse; declare on inherent impl |
| OD90 | <a id="od90"></a>`struct Copy <T>` and contextual keywords (added 2026-10-30, item Copy of the owner picks of that day). Question: Whether `Copy` stays a contextual keyword, with the LL(1) checkers taught to model it, or becomes a reserved word (the other unreserved words, `self`, `repr`, `packed` and `align`, stay as they are unless decided separately). Options: (a) reserve `Copy` as a keyword, refusing it as an identifier; (b) keep it contextual, the LL(1) checkers taught to model a quoted unreserved terminal as also IDENT, each conflict found listed for the owner (letters as in the divergence report). Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): (a) reserve `Copy`: one lexical rule, consistent with OD50 (reserved `from` and `until`) and OD43 (builtin names refused as user names). Austral: its keywords are reserved | contextual; the `struct Copy <T>` conflict is invisible to the checkers' token model | SYN-1, OWN-D1 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Reserve `Copy`   Revised 2026-11-08: `Copy` remains reserved; `self` in the question is now an ordinary identifier. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD91 | <a id="od91"></a>A cast followed by `<` (added 2026-10-30, item LL(1) type\|5.2 of grammar/ll1_known_conflicts.tsv). Question: How `x as T < y` parses, given that `<` after a cast's type name may start type arguments or be the less-than operator. Options: (a) a cast's type takes no type arguments unless parenthesized (`x as (T<U>)`), so `<` is less-than; (b) the parser's reading: `<` always starts type arguments, so the comparison needs parentheses (`(x as T) < y`); (c) refuse `<` directly after a cast's type and require parentheses either way. Pick (the coordinator's pick after the Kimi, Codex and Grok review of 2026-10-30, a recommendation and not a decision): none given (in the LL(1) ledger, not the picks). Austral: a conversion is the cast expression `e : T`, which takes no type arguments after it, so the conflict does not arise | the parser always reads type arguments, so `x as T < y` is refused (grammar/ll1_known_conflicts.tsv, row type\|5.2) | SYN-1, SYN-2, ARITH-5 | decided 2026-11-01 by the owner (final set): `x as T < y` is less-than; a generic cast type needs parentheses `x as (Vec<T>)`   Revised 2026-11-08: Removal of `as` makes its cast-precedence question historical. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD92 | <a id="od92"></a>A capability set inferred from callbacks (added 2026-10-30, raised while absorbing CALLABLE_VALUES and HANDLE_CAPABILITIES). Question: Whether a combinator may write its capability set as that of its callbacks (`with(f)`), the checker computing the union of the sets of the callbacks its body calls. Bears on TYPE-D1, TYPE-17, TRUST-4. The current compiler: no such form; `with(f)` reads `f` as a capability name (an unresolved one, which MOD-1 refuses and the current compiler accepts: bug 337), so a combinator names a capability parameter (`fn map<T, U, cap C>(.., f: fn(&T) with(C) -> U) with(C)`). The callable-values design (2026-06-12, [CALLABLE_VALUES_AND_CAPABILITIES.md](../legacy/docs/archive/design-records/CALLABLE_VALUES_AND_CAPABILITIES.md) §6) recorded the shortcut as specified and not built, after [research/language/capability-polymorphism.md](../legacy/research/language/capability-polymorphism.md); no roadmap item tracks it. Options: (a) no shortcut, combinators name capability parameters; (b) add it, as set propagation and not row unification. Austral: not applicable (capabilities are values). Pick: none given (raised by the absorption of 2026-10-30). | see OPEN-92 | see OPEN-92 | decided 2026-11-01 by the owner (final set): No shortcut; name a capability parameter |
| OD93 | <a id="od93"></a>Widening a function value's capability set (added 2026-10-30, raised while absorbing CALLABLE_VALUES and HANDLE_CAPABILITIES). Question: Whether a function value converts to a function type whose capability set contains its own, implicitly by subset or by an explicit conversion. Bears on TYPE-4, TYPE-17, TRUST-4. The current compiler: refused (E0220): `fn(Int) -> Int` is not a `fn(Int) with(Console) -> Int`, nor `with(File)` a `with(Std)`, and there is no explicit conversion; a capability-polymorphic parameter accepts either by instantiating its variable. The callable-values design (§10) says there is no implicit widening, and that "widening is explicit or via lattice subsumption only", with a lattice example (`Concurrent ⊇ Async`) whose names are not capabilities; HANDLE_CAPABILITIES R7 keeps handle types invariant, as TYPE-4 does. Options: (a) exact types, as in the current compiler; (b) subsumption into a larger set; (c) an explicit conversion. Austral: not applicable (capabilities are values). Pick: none given (raised by the absorption of 2026-10-30). | see OPEN-93 | see OPEN-93 | decided 2026-11-01 by the owner (final set): Exact types **Canonical current capability-set rule: authority rule 4; this earlier exact-types answer refers to it.** |
| OD94 | <a id="od94"></a>Names in `with(...)` that are not capabilities (added 2026-10-30, raised while absorbing CALLABLE_VALUES and HANDLE_CAPABILITIES). Question: Whether a name in `with(...)` that is not a capability, a capability alias or a capability variable in scope is refused. Bears on TRUST-D1, TYPE-D1, TRUST-4. The current compiler: accepted as a capability of its own: `fn main() with(Foo) -> Int` compiles and runs, and a call to a function that requires `Foo` is refused only in a caller that does not list it (E0520). The compiler's `validCaps`, TRUST-4's rationale and [SAFETY.md](../legacy/docs/verification/SAFETY.md) name nine capabilities. Options: (a) refuse an unknown name; (b) an open vocabulary. Austral: not applicable (capabilities are values). Pick: none given (raised by the absorption of 2026-10-30). | [MOD-1](../legacy/docs/spec/modules.md#MOD-1) refuses the name; the current compiler accepts it (bug 337) | MOD-1@1 | withdrawn 2026-10-30: not an owner question; MOD-1@1 refuses the name (bug 337) |
| OD95 | <a id="od95"></a>What `Time`, `Env`, `Process` and `Alloc` mean (added 2026-10-30, raised while absorbing CALLABLE_VALUES and HANDLE_CAPABILITIES). Question: What authority each of `Time`, `Env`, `Process` and `Alloc` names. Bears on TRUST-D1, TRUST-4. The current compiler: no document states them; HANDLE_CAPABILITIES §2 defined `Console`, `File` and `Network`, and SAFETY.md `Random` (TRUST-D1). std requires `Time` for its clock and sleep functions, `Env` for environment variables and for `std.net`'s `bind` and `connect`, `Process` for exit, spawn, wait and kill, and `Alloc` for heap allocation. Options: state each as std uses it, or narrow or split it (std's `Env` on socket functions is the case to settle). Austral: not applicable (capabilities are values). Pick: none given (raised by the absorption of 2026-10-30). | see OPEN-95 | see OPEN-95 | decided 2026-11-01 by the owner (final set): State each; move socket `bind`/`connect` from `Env` to `Network` |
| OD96 | <a id="od96"></a>Two foreign bindings of one C symbol (added 2026-10-30, raised while absorbing CALLABLE_VALUES and HANDLE_CAPABILITIES). Question: Whether two foreign bindings of one C symbol (`#[link_name]`) must agree on its C signature. Bears on FFI-3, FFI-5. The current compiler: accepted: `abs_a(x: i32) with() -> i32` and `abs_b(x: i64) with() -> i64`, both bound to `abs`, compile and the binary runs, while the interpreter stops at run time on the mismatched width. HANDLE_CAPABILITIES §5 (encoding A, one binding per effect for one C symbol) planned to refuse a mismatch with a diagnostic. Options: (a) refuse; (b) allow, each binding's signature trusted on its own. Austral: not applicable. Pick: none given (raised by the absorption of 2026-10-30). | see OPEN-96 | see OPEN-96 | decided 2026-11-01 by the owner (final set): Refuse |
| OD97 | <a id="od97"></a>A build profile that omits or demands an overflow check (added 2026-10-30, raised while absorbing ARITHMETIC_POLICY and VALUE_MODEL). Question: Whether a build profile may omit the run-time check of an integer operation that no proof discharges, or refuse such an operation at compile time. Bears on ARITH-3, ARITH-9. The current compiler: every profile emits every check, and no option turns one off; ARITH-3's rationale says a profile changes reports, never code generation, and OD10 decided that arithmetic is checked "by default". The archived [ARITHMETIC_POLICY.md](../legacy/docs/archive/design-records/ARITHMETIC_POLICY.md) §3.1 instead let a release profile omit a check that is "explicitly configured off and reported", and a provable or high-integrity profile refuse an unproved overflow site. Options: (a) every profile keeps every check that no discharged proof removes; (b) a release profile may turn checks off when configured and reported, never wrapping; (c) as (a), and a profile may also refuse an operation whose no-overflow obligation is not discharged. Austral: not checked. Raised by the absorption of ARITHMETIC_POLICY.md (2026-10-30). | see OPEN-97 | see OPEN-97 | decided 2026-11-01 by the owner (final set): Keep every check; a profile may refuse undischarged ops **Subsumed 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): every build refuses an operation without discharged evidence.** |
| OD98 | <a id="od98"></a>Pointer and reference conversions written with `as` (added 2026-10-30, raised while absorbing ARITHMETIC_POLICY and VALUE_MODEL). Question: Which conversions between raw pointers and references `as` writes (`&x as *const T`, `p as &T`, `p as &mut T`, `p as *mut U`). Bears on TRUST-1, TRUST-3, REF-5, ARITH-5. The current compiler: `&x as *const T` is accepted in safe code, `p as &T` from a raw pointer is accepted in trusted or `Unsafe` code (the binary and `--interp` agree), and a reference cast between different pointee types (`a as &Int` with `a: &A`) is refused (E0553). No entry states these: TRUST-3 forms a reference from a raw pointer with `&*p`, and REF-5 lists borrowing and projection as the ways a reference is formed. The archived [ARITHMETIC_POLICY.md](../legacy/docs/archive/design-records/ARITHMETIC_POLICY.md) §8 kept `as` "the spelling of pointer and reference casts (`as *const T`, `as *mut T`, `as &K`, `as &mut V`)", 281 lines of std. Options: (a) `as` keeps every one of them; (b) `as` converts only a reference to a raw pointer, and a reference is formed from a raw pointer only by `&*p` (TRUST-3); (c) pointer conversions become named functions. Austral: not checked. Raised by the absorption of ARITHMETIC_POLICY.md (2026-10-30). | see OPEN-98 | see OPEN-98 | decided 2026-11-01 by the owner (final set): Reference to raw pointer conversion only in trusted/Unsafe code (equal to Austral)  Revised 2026-11-08: The trust and Unsafe requirements remain; the `as` surface is removed. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD99 | <a id="od99"></a>The names of the named conversions (added 2026-10-30, raised while absorbing ARITHMETIC_POLICY and VALUE_MODEL). Question: The spellings of the named conversions of ARITH-5, ARITH-10 and ARITH-11 (`try_convert`, `truncate`, `reinterpret`, the integer-to-float and `f64`-to-`f32` conversions, and the float roundings `trunc`, `round`, `floor`, `ceil`). Bears on ARITH-5, ARITH-10, ARITH-11. The current compiler: none of them exists (E0101). ARITH-5's sentence names `truncate` and `reinterpret`, while the archived [ARITHMETIC_POLICY.md](../legacy/docs/archive/design-records/ARITHMETIC_POLICY.md) §8.2 calls its spellings indicative, to be fixed by the API's owner; it names the integer-to-float and `f64`-to-`f32` conversions by their rounding only. Options: (a) the spellings above, as builtins; (b) other names, or std functions rather than builtins. Austral: not checked. Raised by the absorption of ARITHMETIC_POLICY.md (2026-10-30). | see OPEN-99 | see OPEN-99 | decided 2026-11-01 by the owner (final set): These spellings, as builtins |
| OD100 | <a id="od100"></a>Comparisons on a type parameter (added 2026-10-30, raised while absorbing ARITHMETIC_POLICY and VALUE_MODEL). Question: Whether a comparison on a value of a `Copy`-bounded type parameter is accepted and checked again at each instantiation, or refused in the generic body. Bears on TYPE-6, TYPE-9, PASS-1, OPEN-42. The current compiler: `a < b` with `a, b: T` and `T: Copy` is accepted, and an instantiation at a type with no comparison is refused after monomorphization (E0229, `post-mono`); without the `Copy` bound it is refused in the body (E0229, `check`). TYPE-9's rationale says a generic body is checked once, from its bounds, which a per-instantiation check departs from. Options: (a) keep the current compiler's per-instantiation check; (b) refuse a comparison on a type parameter until a bound states it (a comparison trait); (c) refuse it. Austral: not checked. Raised by the absorption of ARITHMETIC_POLICY.md §8a (2026-10-30). | see OPEN-100 | see OPEN-100 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse until a bound states it |
| OD101 | <a id="od101"></a>What a trap writes (added 2026-10-30, raised while absorbing ARITHMETIC_POLICY and VALUE_MODEL). Question: Whether a run-time trap writes a message naming the operation, its operands and its source location before the process ends, and in what form. Bears on STMT-2, STMT-7, ARITH-3. The current compiler: the binary writes nothing and ends by `SIGABRT`, and `--interp` reports a run-time error naming the trap (`arithmetic overflow (checked +)`). The archived [ARITHMETIC_POLICY.md](../legacy/docs/archive/design-records/ARITHMETIC_POLICY.md) §9.2 described a message `concrete: arithmetic overflow in function 'f' at file:line` with the operation, the operands and the policy. Options: (a) the binary writes nothing; (b) it writes one line naming the trap and its location; (c) the §9.2 form. Austral: not checked. Raised by the absorption of ARITHMETIC_POLICY.md (2026-10-30). | see OPEN-101 | see OPEN-101 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): One line naming the trap and location. Its form, decided 2026-11-06: [runtime row](#decided-project-runtime-2026-11-06) |
| OD102 | <a id="od102"></a>`Float32` and `Char` as type spellings (added 2026-10-30, raised while absorbing ARITHMETIC_POLICY and VALUE_MODEL). Question: Whether `Float32` and `Char` are other spellings of `f32` and `char`, as `Float64` and `Bool` are of `f64` and `bool`. Bears on TYPE-19, SYN-3. The current compiler: the parser maps `Float64` and `Bool` to `f64` and `bool` but not `Float32` or `Char`, so `fn g(x: f32) -> Float32 { return x; }` is refused (E0220) while the resolver's `tyFromName` maps all four. The archived [ARITHMETIC_POLICY.md](../legacy/docs/archive/design-records/ARITHMETIC_POLICY.md) §1 names `Float32`/`f32` as two spellings. Options: (a) `Float32` and `Char` become spellings of `f32` and `char`; (b) neither, keeping the current compiler's `Float64` and `Bool`; (c) `Float32` and `Char` decided separately. Whether every capitalized spelling (`Int`, `Uint`, `Float64`, `Bool`) is removed is a separate removal question, not asked here. Austral: not checked. Raised by the absorption of ARITHMETIC_POLICY.md (2026-10-30). | see OPEN-102 | see OPEN-102 | decided 2026-11-01 by the owner (final set): No `Float32` or `Char` aliases. Completed 2026-11-02 by the owner: the aliases `Int`, `Uint`, `Float64` and `Bool` are removed too ([decisions](decisions.md#decided-2026-11-02-aliases)) |
| OD103 | <a id="od103"></a>`as` between reference types (added 2026-10-30, raised while absorbing MEMORY_SEMANTICS). Question: Whether `as` may convert a reference type to a reference type, given that REF-5 lists borrowing and projecting as the only operations that form a reference. Bears on REF-5, REF-6, ARITH-5, TRUST-4. The current compiler: an identity cast between equal reference types is accepted and denotes the operand's place (`read(r as &Int)` with `r: &Int`, and `read(&v as &Int)`, exit 42 on both consumers); every other cast between reference types, `&mut Int as &Int` included, is E0553 at core-check under ARITH-5's tag, whose sentence covers only numeric, `bool` and `char` conversions; a cast from a reference to a raw pointer is allowed (TRUST-4). The design record (MEMORY_SEMANTICS §15.3) listed a cast of a traced reference binding (`r as &U`) among the reference-forming operations. Options: (a) refuse `as` between reference types; (b) allow the identity cast as a no-op on the operand's place. Conversions between a reference and a raw pointer are OPEN-98's, not this question's. Austral: not checked. Pick: none given (raised by the MEMORY_SEMANTICS absorption, 2026-10-30). | see OPEN-103 | see OPEN-103 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse   Revised 2026-11-08: The reference-cast refusal remains; removing `as` also removes that cast surface. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD104 | <a id="od104"></a>A `#[variant]` written on a counted loop (added 2026-10-30, from the Codex and Kimi review of the OD47 loop rules). Question: whether a `#[variant]` attribute written on a counted loop is refused, checked like any loop variant, or ignored. Options: (a) refused, the loop's own measure being its only variant; (b) allowed and checked as a loop variant (CON-2); (c) allowed and ignored. No pick given | the counted loop is not in the current compiler (bug 331) | STMT-12, CON-2 | decided 2026-11-01 by the owner (final set): Refuse |
| OD105 | <a id="od105"></a>Where a counted loop's `#[invariant]` is checked (added 2026-10-30, from the same review). Question: where an `#[invariant]` on a counted loop is checked, given that CON-2 checks a loop invariant before the loop and after every iteration. Options: (a) as CON-2 says for every loop; (b) at each entry to the body, so nothing is checked when the loop runs no iteration. No pick given; (b) needs proof requirement 2 | the counted loop is not in the current compiler (bug 331) | STMT-12, CON-2 | decided 2026-11-01 by the owner (final set): As CON-2: before the loop and after every iteration |
| OD106 | <a id="od106"></a>The result type of a checked conversion (added 2026-10-30, from the Codex and Kimi review of the absorption). Question: Whether a checked conversion (`try_convert`) reports a value it cannot preserve as `Option::None` or as a `Result` error carrying the reason. Bears on ARITH-5, ARITH-10. The current compiler: no checked conversion exists (E0101, R-0500). The archived [ARITHMETIC_POLICY.md](../legacy/docs/archive/design-records/ARITHMETIC_POLICY.md) §8.2 wrote `try_convert::<T>(x) -> Option<T>` "(or a `Result` with a reason)" and left the choice to the API's owner. Options: (a) `Option<T>`; (b) a `Result` whose error names the reason (out of range, not integral, NaN, infinite, not representable). Austral: not checked. Pick: none given (raised by the Codex and Kimi review of the absorption, 2026-10-30). | no checked conversion exists (E0101, R-0500) | ARITH-5, ARITH-10 | decided 2026-11-01 by the owner (final set): `Result<T, OutOfRange>` (failure, not absence) |
| OD107 | <a id="od107"></a>What a float-to-integer rounding gives for NaN, infinities and out-of-range values (added 2026-10-30, from the Codex and Kimi review of the absorption). Question: Whether each float-to-integer rounding operation (`trunc`, `round`, `floor`, `ceil`) gives a value or an error for NaN, an infinity or a result outside the target type's range, and which value. Bears on ARITH-1, ARITH-11. The current compiler: the rounding operations do not exist (R-0500); a float-to-integer `as` truncates toward zero and aborts on NaN, an infinity or a value out of range, natively and in `--interp`. The archived [ARITHMETIC_POLICY.md](../legacy/docs/archive/design-records/ARITHMETIC_POLICY.md) §8.2 required a stated result for every input, "either as a value or as an error". Options: (a) an error, as `try_convert` reports; (b) a value: the nearest value of the type for an out-of-range input or an infinity, and 0 for NaN; (c) a trap, as `as` does today. Austral: not checked. Pick: none given (raised by the Codex and Kimi review of the absorption, 2026-10-30). | the rounding operations do not exist; a float-to-integer `as` truncates toward zero and aborts on NaN, an infinity or a value out of range | ARITH-1, ARITH-11 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): An error, as `try_convert` |
| OD108 | <a id="od108"></a>A capability listed twice in a set (added 2026-10-30, from the Codex and Kimi review of the absorption). Question: Whether a capability set that lists one capability twice (`with(Console, Console)`) is the same set as the one that lists it once, is refused, or is a different set. Bears on TYPE-D1, TYPE-17, TYPE-4. The current compiler: accepted where it is written, and a different type: `fn(Int) with(Console) -> Int` is not a `fn(Int) with(Console, Console) -> Int`, in either direction (E0220), because `CapSet.normalize` sorts a set and does not remove a repeated name. The callable-values design ([CALLABLE_VALUES_AND_CAPABILITIES.md](../legacy/docs/archive/design-records/CALLABLE_VALUES_AND_CAPABILITIES.md)) calls the capabilities of a function type a set. Options: (a) the same set; (b) refuse a repeated capability where it is written; (c) a different set, as in the current compiler. Austral: not applicable (capabilities are values). Pick: none given (raised by the Codex and Kimi review of the absorption, 2026-10-30). | accepted, and a different set: `with(Console, Console)` is not `with(Console)` (E0220) | TYPE-D1, TYPE-17, TYPE-4 | decided 2026-11-01 by the owner (final set): Refuse a repeated capability |
| OD109 | <a id="od109"></a>Specializations that differ only in a function type's capabilities (added 2026-10-30, from the Codex and Kimi review of the absorption). Question: Whether the symbol of a generic function's instantiation includes the capability set of a function-type argument, so that two instantiations that differ only in that set have distinct symbols. Bears on TYPE-17, TYPE-18. The current compiler: one: `pick<T: Copy>` instantiated at `fn(Int) -> Int` and at `fn(Int) with(Console) -> Int` emits the single function `pick_for_Fn_T_Int_to_Int_E`, because Mono's `tyToSuffix` drops a function type's capability set while it keeps a struct's capability arguments (E0809's history), and the program runs correctly since capabilities have no run-time representation (TYPE-18). The archived [HANDLE_CAPABILITIES.md](../legacy/docs/archive/design-records/HANDLE_CAPABILITIES.md) R8 required collision-free symbol identity across instantiations and left code sharing to its own argument. Options: (a) the set is part of the symbol, as for struct capability arguments; (b) it is not, one symbol serving both, stated as erasure with its correctness argument. Whether two symbols share one body stays an implementation choice (TYPE-18). Austral: not applicable (capabilities are values). Pick: none given (raised by the Codex and Kimi review of the absorption, 2026-10-30). | one specialization: Mono's symbol drops a function type's capability set | TYPE-17, TYPE-18 | decided 2026-11-01 by the owner (final set): Set is part of the symbol |
| OD110 | <a id="od110"></a>Enums at the foreign boundary (added 2026-10-30, from the Codex and Kimi review of the absorption). Question: Whether a value of enum type may cross an `extern fn` boundary, and if so in what representation. Bears on FFI-3, FFI-7. The current compiler: refused: `extern fn f(x: E)` with `enum Copy E { A, B }` is E0574 (a non-FFI-safe parameter); only scalars, raw pointers and `repr(C)` structs cross. The design record [LAYOUT_CONTRACT.md](../legacy/docs/archive/design-records/LAYOUT_CONTRACT.md) says enums must not cross (§3.2); before it was archived it also said they cross as integers. Options: (a) refused, as in the current compiler; (b) a fieldless enum crosses as an integer of a stated width, which needs a stated discriminant for each variant. Austral: not checked. Pick: none given (raised by the Codex and Kimi review of the absorption, 2026-10-30). | refused (E0574) | FFI-3, FFI-7 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refused |
| OD111 | <a id="od111"></a>Misaligned fields of a packed struct (added 2026-10-30, from the Codex and Kimi review of the absorption). Question: Whether a `#[repr(packed)]` struct may hold a field whose alignment exceeds the alignment of its offset, and whether such a field may be borrowed. Bears on FFI-4, FFI-8, REF-5. The current compiler: both accepted: `#[repr(packed)] struct P { v: u8, l: u32 }` places `l` at offset 1, and `&p.l` is accepted and reads the field correctly in the binary and in `--interp`. [LAYOUT_CONTRACT.md](../legacy/docs/archive/design-records/LAYOUT_CONTRACT.md) §2 restricts a packed struct to fields whose alignment does not exceed their position, without saying what enforces it. Options: (a) refuse such a field; (b) accept it and refuse a reference to it; (c) accept both, as in the current compiler. Austral: not checked. Pick: none given (raised by the Codex and Kimi review of the absorption, 2026-10-30). | both accepted on both consumers | FFI-4, FFI-8, REF-5 | decided 2026-11-01 by the owner (final set): Accept field, refuse a reference to it |
| OD112 | <a id="od112"></a>Mutation through a shared reference (added 2026-10-30, from the Codex and Kimi review of the absorption). Question: Whether a value reached through a shared reference `&T` may be changed, by a write through a raw pointer derived from the reference or by a cell type. Bears on REF-10, OWN-10, TRUST-2, TRUST-5. The current compiler: safe code changes a value only through a `mut` binding or a `&mut` reference, and there is no cell type; a trusted function may convert `r: &Int` to `*mut Int` (`r as *const Int as *mut Int`) and store through it: the binary does the store, and `--interp` stops ("deref-assign through immutable ref"). The archived [MEMORY_SEMANTICS.md](../legacy/docs/archive/design-records/MEMORY_SEMANTICS.md) §12 said there is no `Cell`, `RefCell` or `UnsafeCell` equivalent and that mutation flows from `let mut` through `&mut`; the [overview](../legacy/docs/spec/overview.md) lists no interior mutability in safe code, with a later `UnsafeCell<T>` gated by `Unsafe`. Options: (a) never: a write through a pointer derived from a `&T` is undefined behaviour, a premise trusted code keeps (TRUST-2); (b) as (a), with a cell type gated by `Unsafe` as the one exception; (c) a trusted write through such a pointer is allowed. Austral: not checked. Pick: none given (raised by the Codex and Kimi review of the absorption, 2026-10-30). | safe code cannot; a trusted write through `r as *const T as *mut T` runs in the binary and stops `--interp` | REF-10, OWN-10, TRUST-2, TRUST-5 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Never; UB premise trusted code keeps |
| OD113 | <a id="od113"></a>The ownership exceptions of trusted code (added 2026-10-30, from the Codex and Kimi review of the absorption). Question: Whether trusted code keeps its two exceptions to the ownership rules, destroying a value through a reference and releasing with `vec_free` a vector whose elements are not Copy. Bears on TRUST-5, TRUST-12, OWN-5, OWN-8. The current compiler: both are accepted in trusted code only (elsewhere E0290 under OWN-8 and E0287 under OWN-5): std's collections destroy an element through `(p as &T)` in drop glue after its owner was consumed, and a trusted function may free a buffer it has emptied. The archived [MEMORY_SEMANTICS.md](../legacy/docs/archive/design-records/MEMORY_SEMANTICS.md) §11 said that `trusted` does not relax linearity, and TRUST-5's rationale says the same. Options: (a) keep both, each a named trusted operation with its premise (the owner was consumed; the vector is empty); (b) remove both, drop glue moving the element out of raw memory instead (TRUST-7); (c) keep only destruction through a reference; (d) keep only `vec_free` of an emptied vector. Austral: not checked. Pick: none given (raised by the Codex and Kimi review of the absorption, 2026-10-30). | both accepted in trusted code only (E0290, E0287 elsewhere) | TRUST-5, TRUST-12, OWN-5, OWN-8 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Remove both |
| OD114 | <a id="od114"></a>How integer division rounds (added 2026-10-30, from the Codex and Kimi review of the absorption). Question: How an integer division that does not abort rounds its quotient, and which sign a nonzero remainder takes. Bears on ARITH-3. The current compiler: the quotient is truncated toward zero and a nonzero remainder has the sign of the dividend, as C99 and LLVM's `sdiv` and `srem` give (`-7 / 2` is `-3`, `-7 % 2` is `-1`, `7 % -2` is `1`), in the binary, the interpreter and the constant folder (`IntArith.evalIntBinOp`). The archived [ARITHMETIC_POLICY.md](../legacy/docs/archive/design-records/ARITHMETIC_POLICY.md) states when division aborts (§5) but not how it rounds. Options: (a) truncation toward zero, as in the current compiler; (b) floored division, the remainder taking the divisor's sign; (c) Euclidean division, the remainder never negative. Austral: not checked. Pick: none given (raised by the Codex and Kimi review of the absorption, 2026-10-30). | the quotient is truncated toward zero and a remainder has the dividend's sign (C99) | ARITH-3 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Truncation toward zero |
| OD115 | <a id="od115"></a>The body and totality of a specification function (added 2026-10-30, raised while absorbing the verification documents). Question: Whether a `spec fn` may be declared without a body, and whether its body must be shown total. Bears on CON-3, CON-5, CON-1. The current compiler: both `spec fn big(x: Int) -> bool;` and `spec fn big(x: Int) -> bool = x > 10;` are accepted, and so is a recursive body that never terminates (`spec fn loopy(x: Int) -> bool = loopy(x + 1);`), with no check. [CONTRACTS_GUIDE.md](../legacy/docs/verification/CONTRACTS_GUIDE.md) calls a `spec fn` "an erased mathematical specification, no body"; contracts.md's examples (CON-3) give it a body; [CONTRACTS_AND_VCS.md](../legacy/docs/verification/CONTRACTS_AND_VCS.md) (Soundness Bridge) requires it to be total. Options: (a) a body is required and must be total (structural recursion or a checked measure); (b) a body is optional, a body-less one an uninterpreted function a proof must constrain, and a body must be total; (c) as in the current compiler, no totality check. Austral: not applicable. Pick: none given (raised by the absorption of docs/verification, 2026-10-30). | see OPEN-115 | see OPEN-115 | decided 2026-11-01 by the owner (final set): Body required and total |
| OD116 | <a id="od116"></a>A checked total function category (added 2026-10-30, raised while absorbing the verification documents). Question: Whether the language has a `total fn` category, a runtime function checked to terminate without trapping that contracts may then call. Bears on CON-1, CON-3, CON-5. The current compiler: there is no such category (`total fn f(..)` is a parse error, E0001); a contract clause may still call a capability-free runtime function until CON-3's judgment lands. [CONTRACTS_AND_VCS.md](../legacy/docs/verification/CONTRACTS_AND_VCS.md) (Design Principles) distinguishes `spec fn`, a checked `total fn`, ordinary and trusted functions, and admits a `total fn` into contracts once its obligations close. Options: (a) add the category; (b) no category: contracts call only `spec fn` (CON-3's full judgment). Austral: not checked. Pick: none given (raised by the absorption of docs/verification, 2026-10-30). | see OPEN-116 | see OPEN-116 | decided 2026-11-01 by the owner (final set): No category |
| OD117 | <a id="od117"></a>`old`, quantifiers and implication in contracts (added 2026-10-30, raised while absorbing the verification documents). Question: Whether contract expressions gain `old(x)`, quantifiers and an implication or equivalence operator, and with what syntax. Bears on CON-2, CON-3, SYN-1. The current compiler: `#[ensures(result == old(x))]` compiles and runs, and `--report contracts` marks the clause `invalid_contract_expression` (unknown function `old`); `forall i: Int, ...` is a parse error (E0001); there is no implication operator. [CONTRACTS_AND_VCS.md](../legacy/docs/verification/CONTRACTS_AND_VCS.md) (Contract Expression V1) lists all three as deferred. Options: (a) add each, with a syntax decided per form; (b) keep them out, a claim needing one being a Lean theorem; (c) refuse `old(..)` now as an unknown name, deciding the rest later. Austral: not checked. Pick: none given (raised by the absorption of docs/verification, 2026-10-30). | see OPEN-117 | see OPEN-117 | decided 2026-11-01 by the owner (final set): No `old`, quantifiers or implication in contracts; state such properties as Lean theorems |
| OD118 | <a id="od118"></a>A proven run-time violation in trusted code (added 2026-10-30, raised while absorbing the verification documents). Question: Whether an index the compiler proves out of bounds, or a division it proves to be by zero, is refused in `trusted` and `with(Unsafe)` code as in safe code. Bears on MEM-6, ARITH-3, TRUST-5, TRUST-12. The current compiler: `a[5]` on a `[Int; 3]`, or `x / 0`, is refused in safe code (E0900, `error[runtime-safety]`) and compiles in a `trusted fn` (the index also in a function declaring `Unsafe`), where it aborts at run time on both consumers. MEM-6 states the refusal with no exemption; [KNOWN_HOLES.md](../legacy/docs/verification/KNOWN_HOLES.md) C7 records the exemption as intended. Options: (a) refuse everywhere, as MEM-6 reads; (b) keep the exemption and state it in MEM-6. Austral: not checked. Pick: none given (raised by the absorption of docs/verification, 2026-10-30). | see OPEN-118 | see OPEN-118 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse everywhere **Subsumed 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): refusal of proven violations becomes refusal of unproven safety, everywhere.** |
| OD119 | <a id="od119"></a>Buffered output when the process aborts (added 2026-10-30, raised while absorbing the verification documents). Question: Whether output the program wrote before a trap or abort is flushed before the process ends. Bears on STMT-1, STMT-2, PASS-13, OPEN-101. The current compiler: print builtins write through C's buffered stdio, and `abort` does not flush it on glibc (a binary that prints `hello` and then traps prints nothing on Linux) while it does on Darwin; the interpreter models the same buffer and the same platform difference. STMT-2 says a failure ends the process at once and is silent on output already written, so the observable trace of a trapping program differs by platform. Recorded by [INTERPRETER_TRUST.md](../legacy/docs/verification/INTERPRETER_TRUST.md) §2. Options: (a) everything written before the trap is output (flush on abort, or unbuffered output); (b) what was written is unspecified on a trap, and PASS-13 compares output only for exiting runs. Austral: not checked. Pick: none given (raised by the absorption of docs/verification, 2026-10-30). | see OPEN-119 | see OPEN-119 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Everything written before the trap is output |
| OD120 | <a id="od120"></a>A vacuous contract (added 2026-10-30, raised while absorbing the verification documents). Question: Whether a contract whose precondition is unsatisfiable is refused by the language or only reported, under a project policy. Bears on CON-1, CON-2. The current compiler: `#[requires(x > 5 && x < 3)]` compiles; a decided-unsatisfiable precondition makes the claim `vacuous`, never `proved`, and E0613 refuses it only under the `forbid-vacuous` policy (`Concrete.Policy`), not in a plain build. [CONTRACTS_AND_VCS.md](../legacy/docs/verification/CONTRACTS_AND_VCS.md) (Soundness Bridge) states the reporting rule. Options: (a) a language refusal in every build; (b) tooling only: always reported `vacuous`, refused under a policy, as in the current compiler. Austral: not checked. Pick: none given (raised by the absorption of docs/verification, 2026-10-30). | see OPEN-120 | see OPEN-120 | decided 2026-11-01 by the owner (final set): Tooling: reported `vacuous`, refused under policy **Qualified 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): a vacuous precondition used for safety admission is refused in every build.** |
| OD121 | <a id="od121"></a>Projections from a base that is not a traceable place (added 2026-10-30, raised while absorbing the verification documents). Question: Whether a field access, index or `*` whose base is not a traceable place (an `if` or `match` value, `**r`, a reference read out of storage) is refused, or accepted once the checker can trace it. Bears on REF-5, MEM-4, MEM-8, TYPE-7. The current compiler: refused (E0238, `untraceablePlace`), whether the projection reads a Copy value or forms a reference: `(if c { a } else { b }).f`, `(**r).f`, `*w.r`. No entry states the refusal: REF-5 forbids a branch value or a stored reference as a reference's root, and MEM-4, MEM-8 and TYPE-7 do not restrict a projection's base. [KNOWN_HOLES.md](../legacy/docs/verification/KNOWN_HOLES.md) H28 calls it a deliberate restriction until R-0499's checker on Core. Options: (a) state the restriction as a rule (a projection's base is a place: a binding, its fields and elements, or `*` of a named reference); (b) accept such projections of owned values and Copy reads once the checker traces them, refusing only what REF-5 refuses. Austral: not checked. Pick: none given (raised by the absorption of docs/verification, 2026-10-30). | see OPEN-121 | see OPEN-121 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): State the restriction as a rule |
| OD122 | <a id="od122"></a>A `repr(C)` struct returned from an extern function (added 2026-10-30, raised while absorbing the platform and stdlib documents). Question: Whether a `#[repr(C)]` struct returned from an `extern fn` is returned as the platform's C calling convention returns it, at every size. Bears on FFI-2, FFI-11. The current compiler: a returned struct of at most 8 bytes comes back as one 64-bit integer, stored as 8 bytes into the struct's slot even when the struct is smaller (a 4-byte `in_addr` returned by `inet_makeaddr` reads back wrong natively); a larger one is returned as an LLVM aggregate, which matches C on x86-64 and AArch64 only for some layouts. [ABI.md](../legacy/docs/platform/ABI.md) promised returns of at most 8 bytes and listed larger ones as not promised. Options: (a) every size, as C, classified by the `Layout` authority (R-0502); (b) at most 8 bytes (or 16), a larger return refused in an `extern fn` signature; (c) none, a returned struct going through an out-pointer the binding declares. Austral: not checked. Pick: none given (raised by the absorption of docs/platform and docs/stdlib, 2026-10-30). | see OPEN-122 | see OPEN-122 | decided 2026-11-01 by the owner (final set): Every size per C ABI via `Layout` |
| OD123 | <a id="od123"></a>`as` on a newtype outside its module (added 2026-10-30, raised while absorbing the platform and stdlib documents). Question: Whether `v as N` and `n as T`, between a newtype `N` and its inner type `T`, are accepted outside the module that declares `N`, where TYPE-11 refuses `N(v)`. Bears on TYPE-11, TYPE-24, ARITH-5, OPEN-54. The current compiler: both accepted in any module, so `x as Id` builds a foreign newtype that `Id(x)` may not (E0296), and a validated wrapper's smart constructor can be bypassed. [VALIDATED_WRAPPERS.md](../legacy/docs/stdlib/VALIDATED_WRAPPERS.md) §8 describes the cast rule as guarding the wrapper contract from an `as` bypass, which holds for casts to unrelated types only. Options: (a) accepted anywhere, as in the current compiler; (b) accepted only where `N(v)` and `.0` are (TYPE-11, with R-0500's follow-on for `.0`); (c) `as` never names a newtype, the conversions being `N(v)` and `.0`. Austral: no newtype (OPEN-54's comparison). Pick: none given (raised by the absorption of docs/platform and docs/stdlib, 2026-10-30). | see OPEN-123 | see OPEN-123 | decided 2026-11-01 by the owner (final set): `as` never names a newtype   Revised 2026-11-08: The historical `as` conversion spelling is removed; this does not restore newtypes. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD124 | <a id="od124"></a>Profiles in the specification (added 2026-10-30, raised while absorbing the platform and stdlib documents). Question: Whether the profiles (the admission profiles Safe, Predictable and Proof, and the build profiles) belong to the language specification, in a chapter of their own, and whether a profile may change what an accepted program does. Bears on ARITH-9, OPEN-97, PASS-3, PASS-4. The current compiler: a profile only refuses or reports: `--check predictable` reports its five gates (no recursion, bounded loops, no allocation, no extern calls, no `File`, `Network` or `Process`), `[policy] predictable = true` in `Concrete.toml` turns a violation into E0610, and no profile changes the behaviour of a program it accepts; ARITH-9 states that for arithmetic. [PROFILES.md](../legacy/docs/platform/PROFILES.md) says a profile never changes what a program means, while OPEN-97 asks whether a build profile may omit a run-time check. Options: (a) no profiles chapter: profiles are tooling, and the spec states only that no profile changes an accepted program's behaviour; (b) a profiles chapter whose entries state each profile's admission rules as refusals, with that same guarantee; (c) as (b), with build profiles allowed to differ as OPEN-97 decides. Austral: not checked. Pick: none given (raised by the absorption of docs/platform and docs/stdlib, 2026-10-30). | see OPEN-124 | see OPEN-124 | decided 2026-11-01 by the owner (final set): Profiles chapter of refusals; no behaviour change |
| OD125 | <a id="od125"></a>Contracts at run time (added 2026-10-30, raised while absorbing the platform and stdlib documents). Question: Whether a `#[requires]`, `#[ensures]` or loop `#[invariant]` that no proof discharges is checked at run time, trapping when it fails, or is only a claim. Bears on CON-1, CON-2, STMT-2. The current compiler: contracts are erased metadata: a call that violates `#[requires(x > 0)]` runs normally, in the binary and in `--interp`, and `assert` elaborates to proof evidence only (syntax chapter introduction). [ERROR_CONVENTIONS.md](../legacy/docs/stdlib/ERROR_CONVENTIONS.md) lists contract-violation traps among the fatal failures. Options: (a) claims only, never checked at run time, as in the current compiler; (b) checked at run time and trapping unless discharged; (c) checked under a build profile only (OPEN-97, OPEN-124). Austral: not checked. Pick: none given (raised by the absorption of docs/platform and docs/stdlib, 2026-10-30). | see OPEN-125 | see OPEN-125 | decided 2026-11-01 by the owner (final set): Claims only **Qualified 2026-11-06 by [no hidden traps](#decided-project-no-hidden-traps): a claim used for safety admission needs closed evidence.** |
| OD126 | <a id="od126"></a>Target assumptions (added 2026-10-30, raised while absorbing the platform and stdlib documents). Question: Which target facts are language rules: 64-bit pointers, little-endian byte order, POSIX hosts, and the sizes of `bool`, `Unit` and pointers. Bears on FFI-2, FFI-7, TYPE-19, TYPE-20. The current compiler: one target profile: `Layout` hardcodes 8-byte pointers and references, `bool` of 1 byte, `Unit` of 0 bytes, an `i32` enum tag, and assumes little-endian POSIX hosts; FFI-2 names AAPCS64 for the native profile, and the integer types' widths follow from their names (TYPE-19). [EXECUTION_MODEL.md](../legacy/docs/platform/EXECUTION_MODEL.md) and [ABI.md](../legacy/docs/platform/ABI.md) state these as platform facts. Options: (a) language rules, a 32-bit or big-endian target being another language profile; (b) target facts, observable only through `sizeof`, `alignof` (FFI-7) and named target constants; (c) as (b), with the sizes of `bool` and `Unit` fixed by the language. Austral: not checked. Pick: none given (raised by the absorption of docs/platform and docs/stdlib, 2026-10-30). | see OPEN-126 | see OPEN-126 | decided 2026-11-01 by the owner (final set): Language rules; other targets are other profiles. Generalized 2026-11-08 by the [foundation decision](#foundation-q3): profiles are read-only and separate address width, pointer representation, length width, byte order and address spaces; the existing 64-bit little-endian profile and its `i32` enum tags are unchanged |
| OD127 | <a id="od127"></a>UTF-8 in every `String` (added 2026-10-30, raised while absorbing the platform and stdlib documents). Question: Whether every `String` value that safe code can reach holds valid UTF-8, as a language guarantee. Bears on TYPE-3, SYN-5, TRUST-2. The current compiler: literals are UTF-8 (SYN-5), but nothing keeps a `String` valid: `push_char` appends a byte unchecked, `Bytes::to_string` transfers bytes without validation, and std's `read_to_string` does not validate. [STRING_TEXT_CONTRACT.md](../legacy/docs/stdlib/STRING_TEXT_CONTRACT.md) §1 states the invariant as a target, and [UNICODE_POLICY.md](../legacy/docs/stdlib/UNICODE_POLICY.md) has a validating `Bytes::to_string` returning `Option`. Options: (a) a language guarantee, every safe constructor validating and an unchecked one being a trusted operation with that premise; (b) a std convention only, `String` being bytes to the language. Austral: not checked. Pick: none given (raised by the absorption of docs/platform and docs/stdlib, 2026-10-30). | see OPEN-127 | see OPEN-127 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Language guarantee |
| OD128 | <a id="od128"></a>`->` between a match arm's pattern and body (added 2026-10-30, raised while absorbing the compiler documents and the grammar comments). Question: Whether a match arm may separate its pattern from its body with `->` as well as `=>`. Bears on SYN-1 and PAT-7. The current compiler: the parser accepts both (`parseMatchArms`; `2 -> { return 42; }` exits 42 on both consumers), and the grammar's `match_arm` has only `=>`. The syntax freeze review (2026-04, [SYNTAX_FREEZE_REVIEW.md](../legacy/docs/archive/design-records/SYNTAX_FREEZE_REVIEW.md) §1.5) recommended `=>` as the canonical form with a warning for `->`, which also spells a return type. Options: (a) `=>` only, `->` refused; (b) both accepted; (c) both accepted, with a warning on `->`, as the freeze review recommended. Austral: not applicable. Pick: none given (raised by the absorption of docs/compiler, 2026-10-30). | see OPEN-128 | see OPEN-128 | decided 2026-11-01 by the owner (final set): `=>` only |
| OD129 | <a id="od129"></a>Type arguments of an enum literal taken from its expected type (added 2026-10-30, raised while absorbing the compiler documents and the grammar comments). Question: Whether an enum literal or variant written without type arguments (`Option::Some { value: 42 }`, `Option::None`) takes them from the type its position expects, and from which positions. Bears on TYPE-7, TYPE-15 and OPEN-46, which asks the same of a generic call's type arguments and whose pick excludes the expected result type. The current compiler: the type arguments come from the expected type of a `return` (the function's result type), of an annotated `let` and of a call argument (the parameter's type); all three exit 42 on both consumers, and spec examples rely on it (PAT-1). The syntax freeze review (§1.3, kill-list items 1, 4 and 5) proposed this inference for enum literals and for constructor calls such as `Vec::new()`. Options: (a) explicit type arguments always; (b) from the expected type in the positions the current compiler uses; (c) the answer to OPEN-46, applied to enum literals. Austral: type parameters are inferred from the arguments, and a declaration's type can disambiguate. Pick: none given (raised by the absorption of docs/compiler, 2026-10-30). | see OPEN-129 | see OPEN-129 | decided 2026-11-01 by the owner (final set): Same rule as OD46: type arguments from the arguments, otherwise explicit (`None::<i32>`) |
| OD130 | <a id="od130"></a>Unlabeled pattern binders: by position or by name (added 2026-10-30, raised while absorbing the compiler documents and the grammar comments). Question: Whether an unlabeled binder in a struct or variant pattern (`E::V { y, x }`) binds the field of its own name or the field at its position. Bears on PAT-1, PAT-3 and PAT-10. The current compiler disagrees with itself: with `enum E { V { x: Int, y: Int } }` and `E::V { x: 40, y: 2 }`, the arm `E::V { y, x } => y` gives 40 in `match` and in `if let` (binders zip the variant's fields in declaration order, `Concrete/Elab/Elab.lean` `bindings.zip ev.fields`), while the struct destructuring `let S { y, x } = s; y` gives 2 (by name); both consumers agree. PAT-1's `field: binder` form and the grammar's `binding_list` comment ("positional") point different ways. Options: (a) by name (field punning) everywhere; (b) by position everywhere; (c) refuse an unlabeled list whose order differs from the declaration. Austral: not applicable (no punning). Pick: none given (raised by the absorption of docs/compiler, 2026-10-30; the variant-pattern disagreement may also be filed as a bug). | see OPEN-130 | see OPEN-130 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): By name everywhere |
| OD131 | <a id="od131"></a>`union` declarations (added 2026-10-30, raised while absorbing the compiler documents and the grammar comments). Question: Whether the language has `union` declarations, and if so what reading a field other than the one last written means. Bears on SYN-1, TYPE-7, FFI-7 and FFI-8. The current compiler: `union U { a: Int, b: Uint }` parses (`Concrete/Frontend/Parser.lean`, as a struct whose fields share storage) and compiles; a value built as `U { a: 42 }` is linear, and `union` is neither a keyword nor in the grammar. No document specifies it. Options: (a) remove it; (b) keep it, for the foreign boundary only, with its layout and read rules specified. Austral: no unions. Pick: none given (raised by the absorption of docs/compiler, 2026-10-30). | see OPEN-131 | see OPEN-131 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Remove |
| OD132 | <a id="od132"></a>Polymorphic recursion (added 2026-10-30, raised while absorbing the compiler documents and the grammar comments). Question: Whether a generic function that calls itself at a strictly larger type argument (`f::<Box<T>>` inside `f<T>`) is refused, and by which check. Bears on TYPE-13, PASS-7 and PASS-12. The current compiler: such a program is not refused; compilation does not terminate (more than 200 s and 2 GB on 2026-10-30, natively and with `--interp`), since monomorphization specializes without a bound on function instances (the bound `closeInstances` has covers only generic type definitions). [PASSES.md](../legacy/docs/compiler/PASSES.md) §7 lists unbounded polymorphic recursion as Mono's error. Options: (a) refuse a call cycle whose type arguments grow, before Mono; (b) refuse at Mono when specialization exceeds a stated limit. Austral: not checked. Pick: none given (raised by the absorption of docs/compiler, 2026-10-30; the non-termination may also be filed as a bug). | see OPEN-132 | see OPEN-132 | decided 2026-11-01 by the owner (final set): Refuse growing call cycles before Mono |
| OD133 | <a id="od133"></a>User functions named `print`, `println` or `append` (added 2026-10-30, raised while absorbing the compiler documents and the grammar comments). Question: Whether a program may declare a function named `print`, `println` or `append`, which then replaces the builtin of that name in calls the program writes. Bears on MOD-3, MOD-8 and TYPE-10. The current compiler: accepted; with `fn print(x: Int) -> Int`, `print(42)` calls it (exit 42 on both consumers), because Elab desugars the variadic builtins only when no function of that name is visible, and MOD-3's reserved names do not include them. MOD-8 already binds the calls the compiler itself generates by identity. Options: (a) reserve the three names (MOD-3); (b) allow the replacement, as the current compiler does. Austral: not applicable. Pick: none given (raised by the absorption of docs/compiler, 2026-10-30). | see OPEN-133 | see OPEN-133 | decided 2026-11-01 by the owner (final set): Reserve the three names |
| OD134 | <a id="od134"></a>The capabilities of a container's generated destruction (added 2026-10-30, raised while reviewing the absorption of docs/stdlib). Question: Whether the destruction a generic container generates for its elements may require the capabilities of those elements' `Destroy` implementations beyond `Alloc`, or every `Destroy` implementation stays limited to `Alloc`. Bears on OWN-13, TYPE-D1 and TRUST-4. The current compiler: OWN-13 is enforced, so a `Destroy` implementation requires no capability beyond `Alloc`, and a container's generated destruction is `with(Alloc)`. [RUNTIME_COLLECTIONS.md](../legacy/docs/stdlib/RUNTIME_COLLECTIONS.md) rule 3 describes a different model, in which the generated destruction requires the union of its element, key and value destructors' capabilities, computed per instantiation, and calls today's limit a first-release restriction. Options: (a) keep OWN-13's limit, so destruction never needs more than `Alloc`; (b) lift it, so a `Destroy` implementation may require further capabilities and a container's destruction requires their union per instantiation. Austral: not assessed. Pick: none given (raised by the review of the absorption of docs/stdlib, 2026-10-30). | see OPEN-134 | see OPEN-134 | decided 2026-11-01 by the owner (final set): Keep `Alloc` limit |
| OD135 | <a id="od135"></a>A method's `Type_method` name in its module's namespace (added 2026-10-30, raised while reviewing the absorption of docs/compiler and docs/platform). Question: Whether an impl method `m` of a type `T` also occupies the name `T_m` in its module, so that a free function of that name is refused. Bears on MOD-3 and MOD-8. The current compiler: refused: a free function taking an `Int` and returning an `Int`, named by joining `P` and `get` with an underscore, beside `impl P { fn get(&self) -> Int }` is E0299 under MOD-3@2 (E0299 reported that the free function shared its name with an impl method), on both consumers, because the method is entered under its mangled name. MOD-3's reserved names are the `__` prefix, `user_main` and the builtins, which do not include such names. Options: (a) keep it, listing `T_m` among the names MOD-3 reserves; (b) stop entering methods under `T_m`, so the free function is accepted. Austral: not applicable (no methods). Pick: none given (raised by the review of the absorption of docs/compiler, 2026-10-30). | see OPEN-135 | see OPEN-135 | decided 2026-11-01 by the owner (final set): Stop entering methods under `T_m`   Revised 2026-11-08: The rule against entering methods under T_m remains; the question’s `&self` example is historical. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD136 | <a id="od136"></a>std's `process_exit` (added 2026-10-30, raised while reviewing the absorption of docs/compiler and docs/platform). Question: Whether std keeps `process_exit`, which ends the process through libc `exit` without running any deferred call or consuming the caller's owned values. Bears on STMT-7, OWN-2 and TRUST-4. The current compiler: `std.process.process_exit(code: i32) with(Process)` exists and calls libc `exit`; the language itself has no exit operation (STMT-7). The design record [MAIN_EXIT_MODEL.md](../legacy/docs/platform/MAIN_EXIT_MODEL.md) calls an exit operation deliberately absent, since in a linear language it would bypass the proof that every owned value is consumed. Options: (a) keep it, stating that it skips cleanup and that `Process` is what grants it; (b) remove it, status flowing back through `main`'s return only. Austral: not checked. Pick: none given (raised by the review of the absorption of docs/platform, 2026-10-30). | see OPEN-136 | see OPEN-136 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Remove |
| OD137 | <a id="od137"></a>Character literals outside ASCII (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Which byte a char literal denotes when its character is not ASCII. Bears on SYN-6, TYPE-20 and SYN-5. The current compiler: the literal silently takes the low byte of the character's code point: `'é'` (U+00E9) is 233, `'ā'` (U+0101) is 1 and `'€'` (U+20AC) is 172 as `u8`, on both consumers, and SYN-6 says only that a char literal is a token. Options: (a) refuse a char literal whose character is not ASCII, so every accepted literal is the one byte of its ASCII character; (b) accept U+0000 to U+00FF as that byte (Latin-1) and refuse anything above; (c) make `char` a Unicode scalar value, which changes TYPE-20's one-byte `char`. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-137 | see OPEN-137 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse non-ASCII  Revised 2026-11-08 by the [literal answers](#decided-2026-11-08-language-literals): single-quoted literals now denote ASCII `u8` bytes; non-ASCII remains refused. Revised 2026-11-12: the earlier char-literal description is superseded by the [char decision](#decided-2026-11-12-char). |
| OD138 | <a id="od138"></a>Which positions give a literal its expected type (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Which positions give an integer literal operand its expected type under ARITH-2@3 (and a float literal's, should OPEN-63 give floats the same rule). Bears on ARITH-2, TYPE-4 and TYPE-6. The current compiler: an unconstrained integer literal is typed `Int` and a float literal `Float64` (bug 327); with `x: u8`, a literal beside `x` takes `u8` as the other operand of `+`, `<` and `&` and as the count of `>>`: `x + 300`, `x < 300`, `x & 300` and `x >> 300` are each refused natively with E0227 (`integer literal 300 is out of range for type 'u8'`), and `300 as Int` is accepted, whether through `as` or the `Int` default the probe does not show. ARITH-2@3 refuses an integer literal with no expected type but does not list the positions that supply one. Options: (a) declared positions (an annotated binding, a parameter, a return, a field) and the other operand of a binary operator, as the probe shows the current compiler doing for `+`, `<`, `&` and a shift count (other operators were not probed); (b) declared positions only, so a literal beside a typed operand needs a typed binding; (c) option (a), plus the target type of an `as` for its literal operand. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-138 | see OPEN-138 | decided 2026-11-01 by the owner (final set): Declared positions + other operand of a binary op   Revised 2026-11-08: Expected-type positions remain; complementary suffix typing governs whether a suffix is permitted. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD139 | <a id="od139"></a>A qualified call to a function that is not imported (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Whether `a::f()` may call a `pub` function of another module that the caller has not imported. Bears on MOD-2, SYN-10 and MOD-4. The current compiler: accepted: `mod a { pub fn answer() -> u8 { return 42; } }` and `a::answer()` in `main` exits 42 with no import, as MOD-4's and SYN-10's accepted examples also do, while MOD-2's sentence says another module uses a declaration only by importing it. Options: (a) a qualified path to a `pub` declaration is a use in its own right, and MOD-2 says so; (b) an import is required, and the unimported qualified call is refused. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-139 | see OPEN-139 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Import required |
| OD140 | <a id="od140"></a>Implicitly dropped results of `free` and of a deferred call (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Whether the result of `free(h)` (the pointee, of type `T`) when `T` is Copy, and a deferred call's Copy result, may be dropped without `discard`, as exceptions to OWN-7@3 (OD29). Bears on OWN-7, OWN-17, MEM-5 and OWN-15. The current compiler: both accepted: `free(h);` on a `Heap<Int>` (whose result is the `Int` moved out of the cell: `let v: Int = free(h);` after `alloc(42)` gives 42 on both consumers) and `defer f();` with `fn f() -> u8` compile and run, while OWN-7@3 (decided OD29) drops a non-Unit result only through `discard(e)`. OWN-17 states the current compiler's drop of a deferred call's result, and MEM-5 and OWN-15 describe `free(h);` as a statement; neither is named as an exception in OWN-7. Options: (a) both are exceptions, stated in OWN-7; (b) neither is, so each needs `discard`; (c) `free` is an exception and a deferred call's result is not. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-140 | see OPEN-140 | decided 2026-11-01 by the owner (final set): Neither; each needs `discard`. Earlier clarification of 2026-11-02: `free` no longer exists (OD59); a deferred call's Copy result is dropped with `discard`, while a `Result` or `Option` cannot be discarded (OD62) and is handled by a named function that returns `Unit` ([decisions](decisions.md#decided-2026-11-02-authority)). Revised 2026-11-02: `defer` takes a call whose result is `Unit` ([decisions](decisions.md#decided-2026-11-02-audit)) **Canonical current deferred-result rule: the Unit-only audit rule below; the earlier discard-inside-defer fragment is superseded, and authority rule 9 refers to the Unit-only rule.** |
| OD141 | <a id="od141"></a>More than one `main` in a program (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Which function is the entry point when more than one module of a program declares `main`. Bears on STMT-7, MOD-3 and PASS-10. The current compiler: `mod a { pub fn main() -> u8 { return 7; } }` beside `mod b { pub fn main() -> u8 { return 9; } }` fails natively inside LLVM (`redefinition of global '@__concrete_argc'`) and prints 7 under `--interp`, which runs the first, also when the second `main` is the root module's; MOD-3 makes a name unique within one module only. Options: (a) only the root module's `main` is the entry point, and others are ordinary functions; (b) a program with more than one `main` is refused; (c) a `main` outside the root module is refused. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-141 | see OPEN-141 | decided 2026-11-01 by the owner (final set): A `main` outside the root module is refused |
| OD142 | <a id="od142"></a>`X.con` beside `X/mod.con` (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Which file `mod X;` loads when both `X.con` and `X/mod.con` exist. Bears on MOD-4. The current compiler: `X.con` is loaded and `X/mod.con` is ignored without a diagnostic (with `X.con` returning 7 and `X/mod.con` 9, the program exits 7 on both consumers). MOD-4 says one module is loaded from either file. Options: (a) refuse the pair; (b) `X.con` takes precedence, as the current compiler does; (c) `X/mod.con` takes precedence. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-142 | see OPEN-142 | decided 2026-11-01 by the owner (final set): One module layout: `X.con`, children in directory `X/`; no `mod.con` |
| OD143 | <a id="od143"></a>What a contract may read (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Which names each contract position (`requires`, `ensures`, `invariant`, `variant`) may read. Bears on CON-2, CON-3 and CON-4. The current compiler: CON-3 says a contract reads parameters and `result`, CON-4 lets contracts read `ghost let` bindings, and CON-2's accepted loop invariant reads the local `i`; the checker accepts all three. Options: (a) per position: `requires` the parameters, `ensures` the parameters, `result` and ghost bindings, and a loop's `invariant` and `variant` every binding in scope, with CON-3 amended; (b) every position reads every binding in scope at that point; (c) CON-3 as written, with loop contracts and ghost reads refused. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-143 | see OPEN-143 | decided 2026-11-01 by the owner (final set): A contract reads exactly the names in scope at its position, plus `result` in `ensures` |
| OD144 | <a id="od144"></a>Postconditions and deferred calls (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Whether an `ensures` clause is about the state before or after the function's deferred calls run. Bears on CON-2 and STMT-11. The current compiler: `#[ensures(result == *r)]` on a function whose `defer inc(r)` runs after the result is computed is accepted and runs (contracts are erased at run time); the probe does not show which state the postcondition's proof obligation reads, no rule says, and STMT-11 computes the result before the deferred calls run. Options: (a) after every deferred call, the state the caller sees; (b) when the result is computed, before deferred calls; (c) refuse an `ensures` in a function with a deferred call that may write what the clause reads. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-144 | see OPEN-144 | decided 2026-11-01 by the owner (final set): After every deferred call |
| OD145 | <a id="od145"></a>How a contract names machine arithmetic (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: How a contract expression names machine arithmetic, which CON-3 allows in place of its default mathematical arithmetic. Bears on CON-3 and ARITH-4. The current compiler: `#[ensures(result == wrapping_add(x, 1))]` is accepted and the program runs (contracts are erased at run time); what the proof pipeline makes of the named operation was not probed. CON-3 says a contract's integer arithmetic is mathematical unless it names a machine operation, and no rule or example names one. Options: (a) the named operations of ARITH-4 (`wrapping_add`, `saturating_add` and the rest) are the machine operations in a contract; (b) a contract-only spelling; (c) contracts have only mathematical arithmetic, and CON-3 drops the exception. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-145 | see OPEN-145 | decided 2026-11-01 by the owner (final set): ARITH-4 named operations |
| OD146 | <a id="od146"></a>The result type of a test function (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Whether a `#[test]` function returns `i32` (STMT-10) or follows `main`'s decided `u8` or `Unit` (OD24). Bears on STMT-10 and STMT-7. The current compiler: `#[test] fn t() -> Int` is refused with E0319 (`#[test] function 't' must return i32`), and a test's result is its exit status under `concrete test`. Options: (a) keep `i32`; (b) `u8` or `Unit`, as `main` (STMT-7@3); (c) `Unit` only, a failing test aborting. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-146 | see OPEN-146 | decided 2026-11-01 by the owner (final set): `u8` or `Unit`, as `main`. Revised 2026-11-02: `u8` only, as `main` ([decisions](decisions.md#decided-2026-11-02-main)) |
| OD147 | <a id="od147"></a>`repr(C, packed)` together (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Whether `#[repr(C, packed)]` is accepted, and what layout it gives. Bears on FFI-4 and FFI-8. The current compiler: accepted: `#[repr(C, packed)] struct Copy P { a: u8, b: u32 }` has size 5, so packing overrides C alignment. FFI-4 refuses only `packed` with `align(N)`, and FFI-8 states C layout and packed layout separately. Options: (a) refuse the combination; (b) accept it as C field order with no padding and alignment 1, as the current compiler does, and FFI-8 says so. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-147 | see OPEN-147 | decided 2026-11-01 by the owner (final set): Accept: C order, no padding, align 1, stated in FFI-8 |
| OD148 | <a id="od148"></a>Type parameters on a trait (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Whether a trait declaration may have type parameters, and if so what binds them at a bound and an impl. Bears on TRAIT-1, TRAIT-9 and SYN-1. The current compiler: `trait Tr<T> { fn get(&self, x: T) -> T; }` parses, but no bound or impl head can supply `T`, so `impl Tr for S { fn get(&self, x: u8) -> u8 ... }` is refused with E0582 and E0587 (`expected return type T, got u8`). OPEN-77 lists generic trait methods among the grammar's stale items; it covers only the productions, while this entry covers what the parameters mean and what binds them. Options: (a) refuse type parameters on a trait declaration; (b) allow them, with type arguments at bounds and impl heads (`impl Tr<u8> for S`). Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-148 | see OPEN-148 | decided 2026-10-31 by the owner's rule (every reviewer agreed, as strict as Austral or stricter): Refuse type parameters on a trait |
| OD149 | <a id="od149"></a>How `[e; N]` evaluates `e` (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: How many times an array repetition `[e; N]` evaluates `e`, and which `e` it accepts. Bears on STMT-4, OWN-15 and TYPE-7. The current compiler: `e` is evaluated once per element, in index order (`[bump(&mut n); 3]` gives `[1, 2, 3]` on both consumers), and whether a linear `e` is accepted was not shown (an array of a linear type that is never consumed is refused with E0208 either way). OWN-15 says only that an array literal moves each element in, and STMT-4 orders written elements. Options: (a) `e` is evaluated once and copied, so it must be Copy; (b) `e` is evaluated `N` times in index order, as the current compiler does; (c) `e` must be a constant expression. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-149 | see OPEN-149 | decided 2026-11-01 by the owner (final set): Evaluated once, must be Copy |
| OD150 | <a id="od150"></a>Which text governs the grammar until it is resynchronized (added 2026-10-30, raised by the spec quality audit of 2026-10-30). Question: Whether, until OPEN-77's resynchronization, `grammar/concrete.ebnf` or the rule entries govern where they disagree. Bears on SYN-1 and OPEN-77. The current compiler: the parser accepts forms the EBNF does not derive (`import a.{f};`, `m::f()`, `f::<T>(x)`, value `if` and `match`, `pub` fields, bodyless declarations) and the EBNF keeps forms the entries removed (`E#V`, the C-style `for`, `break <expr>`); SYN-1 calls the EBNF the grammar, and the LL(1) checkers read it. Options: (a) the rule entries govern, and the EBNF is descriptive until the resync; (b) the EBNF governs, and an entry that disagrees is pending; (c) neither: each disagreement is decided one by one under OPEN-77. Austral: not checked. Pick: none given (raised by the spec quality audit, 2026-10-30). | see OPEN-150 | see OPEN-150 | decided 2026-11-01 by the owner (final set): Rule entries govern |
| OD151 | <a id="od151"></a>Module paths of more than one level (added 2026-10-31, raised while absorbing SYNTAX_FREEZE_REVIEW §1.1). Question: Whether a qualified path may name a member of a module nested more than one level deep (`a::b::f()`). Bears on SYN-10, MOD-4 and OPEN-139. The current compiler: the parser's lowercase module-path branch accepts one qualification pair: `a::b::f()`, with `f` in `mod b` inside `mod a`, is a parse error on both consumers (E0001, `expected <, got ident(f)`), because after `a::b` it accepts only `::<` (explicit type arguments). SYNTAX_FREEZE_REVIEW §1.1 gives `std::fs::read_to_string` as an example of module qualification, which this parser does not accept. Options: (a) one qualification pair, as in the current compiler, and SYN-10 says so; (b) any depth, every segment before the last naming a module (a repetition, which stays LL(1)). Austral: not checked. Pick: none given (raised while absorbing SYNTAX_FREEZE_REVIEW §1.1, 2026-10-31). | see OPEN-151 | see OPEN-151 | decided 2026-11-01 by the owner (final set): Allow multi-level module paths `a::b::f`   Revised 2026-11-08: Multi-level paths remain in imports; see the imported-use decision for qualification at use sites. See the [language revision register](#decided-2026-11-08-language-revisions). |
| OD152 | <a id="od152"></a>Whether a path's first letter decides its syntactic form (added 2026-10-31, raised while absorbing SYNTAX_FREEZE_REVIEW §1.1). Question: Whether the first letter of a path's first segment decides the syntactic form of `X::y`, or one path form leaves to name resolution whether `X` is a type or a module. Bears on SYN-10, SYN-1 and MOD-1. The current compiler: the parser chooses by the first letter of `X`: an uppercase `X` gives an associated-function call or an enum literal, and a lowercase `X` the flattened name `X_y`, which name resolution looks up as one identifier (bug 343); a module named with an uppercase letter goes through the associated-function form, and `M::f()` on `mod M` builds and runs on both consumers. SYNTAX_FREEZE_REVIEW §1.1 presents the case split as how the parse stays LL(1). Options: (a) the first letter decides the syntactic form, as in the current compiler, and SYN-10 states it; (b) the parser reads `X::y` as one path form, which is also LL(1), and name resolution decides whether `X` is a type or a module. Austral: not checked. Pick: none given (raised while absorbing SYNTAX_FREEZE_REVIEW §1.1, 2026-10-31). | see OPEN-152 | see OPEN-152 | decided 2026-11-01 by the owner (final set): Resolve `X::y` by declaration, not by the first letter |
| OD153 | <a id="od153"></a>Program functions named like a builtin (added 2026-10-31, raised while reviewing the builtins catalog of spec readability 2). Question: Whether a program may declare a function whose name is a builtin's, other than `print`, `println` and `append` (OPEN-133) and the names MOD-3 reserves, and which function the program's calls of that name reach. Bears on MOD-3, MOD-1, MOD-8 and OPEN-133. The current compiler: a program function `string_length` is called by the program's calls on both consumers, and so are program functions named `string_len` and `String_len` (`string_len` returns 7 and `String_len` returns 9; a program that calls both exits 79 on both consumers), while `destroy`, `discard`, `abort`, `alloc`, `free`, `alloc_array`, `free_array` and `realloc_array` are reserved (E0578). The calls the compiler itself generates are bound by identity (MOD-8), so only the program's own calls change. Options: (a) reserve every remaining builtin's name, aliases included, and MOD-3 lists them (`print`, `println` and `append` stay with OPEN-133); (b) allow the declaration, and the program's own calls reach it, as the current compiler does, and MOD-3 says so; (c) allow the declaration, and a program reaches the builtin by a qualified name. Austral: not checked. Pick: none given (raised while reviewing the builtins catalog of spec readability 2, 2026-10-31). | see OPEN-153 | see OPEN-153 | decided 2026-11-01 by the owner (final set): Refuse program functions named like builtins |
| OD154 | <a id="od154"></a>Whether the string builtins require `Alloc` (added 2026-10-31, raised while reviewing the builtins catalog of spec readability 2). Question: Whether `string_concat`, `string_slice`, `string_substr`, `string_trim`, `int_to_string`, `bool_to_string`, `float_to_string`, `string_push_char`, `string_append`, `string_append_int` and `string_append_bool` require the `Alloc` capability. Bears on MEM-7, TRUST-4 and OPEN-133. The current compiler: Check gives none of these builtins a capability, and a function with no capabilities calls `string_concat` and `string_append_int` and exits 42 on both consumers (the other names were not probed). MEM-7@1 lists `string_reserve` and `append` among the builtins that require `Alloc`; `append` is accepted without `Alloc` (bug 349), and it expands into `string_append`, `string_append_int`, `string_append_bool` and `string_push_char`. MEM-7's rationale says allocation is an effect a signature shows. Options: (a) each builtin named above requires `Alloc`, and MEM-7 lists it; (b) a stated subset of them requires `Alloc`, and MEM-7 lists that subset; (c) only the builtins MEM-7 already lists require `Alloc`, so `string_reserve` and `append` do and the names above do not, and MEM-7 says so; (d) no string builtin requires `Alloc`, `string_reserve` and `append` included, and MEM-7 drops those two. Austral: not checked. Pick: none given (raised while reviewing the builtins catalog of spec readability 2, 2026-10-31). | see OPEN-154 | see OPEN-154 | decided 2026-11-01 by the owner (final set): Allocating string builtins need `Alloc` (MEM-7; closes bug 349) |
| OD155 | <a id="od155"></a>`unwrap` beside TYPE-24's conversions (added 2026-10-31, raised while reviewing the builtins catalog of spec readability 2). Question: Whether `unwrap` stays an intrinsic beside the conversions TYPE-24 lists (`n.0` and `n as T`), becomes one of those conversions, or is removed. Bears on TYPE-24, TYPE-11, TYPE-10 and OPEN-54. The current compiler: Check gives `unwrap(m)` the newtype's inner type (E0270 when the argument is not a newtype); `return unwrap(m);` exits 42 on both consumers, and `let x: Int = unwrap(m);` followed by `if x == 42` fails the native build at SSA verification (E0715, bug 345). TYPE-24 lists `n.0` and `n as T` and does not list `unwrap`. OPEN-54 decides this only if its answer removes newtypes; while newtypes stay, this question stays. Options: (a) keep `unwrap` as an intrinsic and leave it off TYPE-24's list, as the current compiler and TYPE-24 do; (b) `unwrap(n)` is a conversion, TYPE-24 lists it, and TYPE-11 restricts it as it restricts `n.0`; (c) remove `unwrap`, leaving `n.0` and `n as T`. Austral: not checked. Pick: none given (raised while reviewing the builtins catalog of spec readability 2, 2026-10-31). | see OPEN-155 | see OPEN-155 | decided 2026-11-01 by the owner (final set): No builtin `unwrap`; use `match` |
| OD156 | <a id="od156"></a>The capability of `get_args` (added 2026-10-31, raised while reviewing the builtins catalog of spec readability 2). Question: Which capability the builtin `get_args` requires, or whether the builtin is removed. Bears on TRUST-4, STMT-7, TRUST-9 and OPEN-136. The current compiler: Check gives `get_args()` the result `HeapArray<String>` and requires `Process` (E0520 with `Env` only); the builtin has no implementation on either consumer (bug 347). STMT-7's rationale says command-line arguments come from `std.args` with `Env`, and OD8 gives `main` the root resource value (TRUST-9). Options: (a) `Env`, as `std.args` requires; (b) `Process`, as the current compiler's signature says; (c) another capability, or none; (d) remove the builtin, and command-line arguments come from `std.args`. Austral: not checked. Pick: none given (raised while reviewing the builtins catalog of spec readability 2, 2026-10-31). | see OPEN-156 | see OPEN-156 | decided 2026-11-01 by the owner (final set): Superseded by the authority decision of 2026-11-01: `get_args` requires `with(Env)`, and `with(Alloc)` when it allocates. Revised 2026-11-02 by the owner's rule: it also takes the `Environment` grant, and an allocator when it allocates ([decisions](decisions.md#decided-2026-11-02-filesystem)) |
| OD157 | <a id="od157"></a>How the type `Unit` is written (added 2026-10-31, raised while reviewing the builtins catalog of spec readability 2). Question: Whether the type `Unit`, which STMT-7 names as a result type of `main` and which other rules and the builtins catalog also name, has a spelling in type positions, and which spelling. Bears on STMT-7, TYPE-4, SYN-1 and OPEN-66. The current compiler: a function with no result type returns no value, and `fn main() { return; }` exits 0; `fn main() -> Unit` and `let x: Unit = f();` are refused at resolve (E0108, unknown type 'Unit'); `fn main() -> ()` is a parse error (E0001, `expected type`). STMT-7@3 says `main`'s result type is `u8` or `Unit`. OPEN-66 concerns the unit value's literal; this entry concerns the type in type positions, and the two cross-reference each other. Options: (a) no spelling: the type is written only by omitting the result type, and STMT-7 says so; (b) `Unit` is a builtin type name, accepted wherever a type is; (c) `()` is the type's spelling; (d) both `Unit` and `()` are accepted. Austral: not checked. Pick: none given (raised while reviewing the builtins catalog of spec readability 2, 2026-10-31). | see OPEN-157 | see OPEN-157 | decided 2026-11-01 by the owner (final set): The type is written `Unit`, its value `()` |


## Decided

These entries were retired when the owner answered them; their IDs are never reused.

- **The authority design** (decided 2026-11-01, after a Codex and Grok review that concluded "adopt
  with changes"; its rules confirmed and completed on 2026-11-02, see
  [the authority rules](#decided-2026-11-02-authority)). `with(...)` is the only permission
  mechanism; it is compile-time information, not a resource. Linear values are the only resource
  mechanism: `File`, `Socket`, `Heap<T, A>`, and the grants the target hands to `main`. The concept
  "token" is dropped. An operation needs both the resource value (which thing) and the permission
  (what is allowed); in the owner's words, "one is the parameter to modify, the other the permission",
  and this is not duplication. `Std` is removed as a capability: every signature, `main` included,
  lists its real capabilities; std, examples and tests are to migrate under exit 2q, with the compiler
  suggesting the exact set needed. It supersedes OD38's and OD156's readings through a `Root` value
  and OD83's allocator token. OD8 stands except where this supersedes it: its root value and
  its split (item 2) give way to the grants the target hands to `main`, and its "every effect shows as a
  token parameter, with no separate effect system" (item 3) gives way to `with(...)` plus resource
  values. Its "no life before `main`" (item 5) stands: the target's startup and shutdown only create
  the grants, run no user code and do nothing else a program could observe beyond what the target's
  table states.

<a id="decided-2026-11-02"></a>
**Decided 2026-11-02 by the owner's rule** (the owner: "anything where you and codex agree that is the
best decision, record the solution"; each answer below is the one Claude and Codex both judged the best
long-term answer, Codex having read the repository; the owner answered the first four directly on
2026-11-01):

- <a id="decided-2026-11-02-aliases"></a>**Type-name aliases** (after OD102): the aliases `Int`,
  `Uint`, `Float64` and `Bool` are removed. A builtin type has one spelling (`i64`, `u64`, `f64`,
  `bool`, ...). Owner's answer, 2026-11-01.
- <a id="decided-2026-11-02-main"></a>**`main`'s result** (revises OD24): `main` returns `u8`, and
  only `u8`. Owner's answer, 2026-11-01. A test function's result follows it (revises OD146): `u8`
  only.
- <a id="decided-2026-11-02-namespace"></a>**One namespace per module** (completes OD43): a type and a
  value (a function or constant) in one module may not share a name. A struct literal `S { ... }` and
  a variant path `E::V` name the type itself and are not collisions. Owner's answer, 2026-11-01.
- <a id="decided-2026-11-02-child"></a>**A child module's declarations** (completes OD43) are not
  visible in its parent by bare name: the parent writes `child::T` or imports it. Owner's answer,
  2026-11-01. Revised 2026-11-08 by [import qualification](#decided-2026-11-08-imports-qualified): import no longer
  permits bare `T`.

<a id="decided-2026-11-02-authority"></a>**The authority rules** (they replace the twelve rules approved
in summary on 2026-11-01):

1. **A value is not a permission, and a permission is not a value.** Holding a value never satisfies
   a `with` requirement, and holding a permission never supplies a required value.
2. **Every operation needs both a resource value and a permission.** There are no permission-only
   operations: the target's services are values too (an `Allocator<A>`, a `Directory`, an
   `Environment`, a `Clock`, network endpoint grants, devices), each selecting what the operation may
   reach.
3. **Capability variables range over sets** of capabilities, the empty set included. A generic body is
   checked parametrically; at each instantiation the exact sets are substituted into its types and
   requirements and the instantiation is rechecked. Inconsistent bindings are refused, never merged
   into a union. No set-bound syntax is added.
4. **Function-pointer types keep their exact capability set** (canonical current rule; OD93 refers here). No conversion changes it. A function
   that calls a callback declares the callback's set plus its own effects, and a context value adds no
   authority. Foreign function values stay refused (OD4); the permissions of foreign callbacks are
   decided when they are admitted.
5. **`trusted` and `with(Unsafe)` never discharge an operational capability** (`Fs`, `Network`, `Env`,
   `Time`, `Alloc`, `Device`, `Console`, `Process`; `Console` added by the [owner revision, 2026-11-05](#decided-2026-11-05-revisions), row Q7.11). Effect checking applies inside trusted bodies and at foreign
   calls; no capability can be hidden. What native code actually does is a named assumption of the
   theorem, never an exemption.
6. **There are no umbrella capabilities** (`Std`, `Io`, `Block`). Behavioural classes such as "may
   block" are a conservative table over the capabilities, which also covers allocation, destruction
   and foreign calls; unknown foreign behaviour counts as "may block". The table never claims that a
   particular call does not block.
7. **Primitive effects come from one exhaustive table** (externs, intrinsics, compiler-generated
   operations, runtime entry, startup and shutdown); compound effects follow checked composition. A
   declaration may never understate the effects of what it calls. A body uses only its declared
   permissions, and a call requires the callee's set to be included in the caller's (TRUST-4), across
   trait dispatch, generic methods and generated cleanup alike; one Lean judgment states this. The table includes the `Console` operations on the standard-stream
   grants (row Q7.11, [owner revision, 2026-11-05](#decided-2026-11-05-revisions)).
8. **Returned values never supply permissions.** A returned `File` or function value still carries its
   ownership and its effect requirements, but no permission.
9. **Cleanup returns what survives it.** Cleanup with effects is explicit (`close(f) with(Fs)`), and
   `Destroy` requires at most `Alloc`. On every returning path, a consuming operation releases its
   input or returns every ownership obligation that remains: a cleanup that can leave a resource live
   returns it in its error. `close` on a `File` consumes the handle in every outcome only through a
   platform adapter that guarantees the descriptor is released (POSIX alone does not); a handle whose
   number may have been reused is never handed back. `defer close(f)` is written with a named function
   that returns `Unit` and handles the error (OD62, OD140, referring to the canonical Unit-only audit rule below); there is no new syntax for errors of
   deferred calls.
10. **Ownership on failure and exit.** Error branches and early returns keep every linear obligation.
    Abort runs no cleanup and a trapping deferred call stops the sequence (OD68, OD69); these are the
    only exceptions.
11. **Resources are introduced only by checked acquisition or unforgeable constructors**, and each
    grant the target creates is minted once. Every extern, intrinsic and minting wrapper is listed in
    the trusted base, with its identity preserved through interfaces, specialization and linking.
    Who may introduce them is decided [below](#decided-2026-11-02-audit).
12. **`main` receives the target's grants and consumes them.** There is no `Root` type. The target
    declares the grants it offers (its allocator, directories, environment, clock, devices); `main`'s
    parameters and `with(...)` must be within them, checked at compile time. `main` consumes every
    grant explicitly before it returns; abort is the exception. Effects outside ordinary calls (the
    trap message, flushing output, startup, shutdown) come from the target's table and appear in the
    semantics and its traces; no source code gains a hidden `Console` or `Alloc`.
13. **Capability names are reserved and differ from resource type names**: `with(Fs)` against a
    `File` value. The reserved set is `Fs`, `Network`, `Env`, `Time`, `Alloc`, `Device`, `Console`, `Process` and
    `Unsafe` (meanings per OD95; `Console` is the permission for operations on the `StdIn`, `StdOut` and
    `StdErr` grants, added by the [owner revision, 2026-11-05](#decided-2026-11-05-revisions), row Q7.11; there is no `Net` spelling and no alias). They are reserved everywhere,
    including import aliases, capability parameters and other binders. Revised 2026-11-08:
    the `as` import-alias spelling is removed by the [removed-word answer](#decided-2026-11-08-removed-words).
14. **What the theorem claims.** Effect containment, resource safety and information-flow security are
    separate claims with separate assumptions; none implies another. The trusted base is an explicit
    list of assumptions, and being listed proves nothing.

<a id="decided-2026-11-02-allocation"></a>**Allocation** (revises OD83, the former authority rule 10
of 2026-11-01 "one allocator form per target", and the terminal out-of-memory failure of STMT-2):

- **One allocation form on every target**: an allocator value plus `with(Alloc)`. A hosted target hands
  `main` the system allocator; a freestanding target hands it its arenas. There is no allocation by
  permission alone.
- **The common type is `Allocator<A>`**, whose parameter `A` is a fresh, unforgeable identity of one
  allocator domain (`Sys` for the system allocator); an arena is one kind of allocator.
- **Allocations carry their allocator's identity in their type**: `Heap<T, A>`, `Vec<T, A>`, `String<A>`.
  Each records how to release its storage (never a reference to the allocator), so `*h` and
  `destroy(h)` (OD59) need no allocator argument and `Destroy` still requires at most `Alloc`.
  Moving a value to another allocator allocates there explicitly.
- **An allocator can be given up only when nothing allocated from it is alive.** This dependency is a
  language rule that holds across function boundaries, generics, containers and callbacks, and it is
  not implemented by reference counting.
- **Allocation is fallible and conserves its input**:
  `alloc(a: &mut Allocator<A>, v: T) with(Alloc) -> Result<Heap<T, A>, AllocFailure<T>>` returns the
  value on failure. The failure value itself never allocates, and the allocator stays valid after a
  failure. A container whose growth fails is unchanged and returns the rejected element; a failed
  reserve keeps the original storage; an operation that allocates several times accounts for what it
  had already built; a consuming container operation returns the container when an obligation
  survives. Running out of memory is an ordinary error, not a terminal failure. Allocating string operations
  (OD154) take an allocator and report failure; static text needs no allocation.

<a id="decided-2026-11-02-filesystem"></a>**Filesystem, environment, time and network** (revises
the former authority rule 9 of 2026-11-01 on `get_args`, and OD156):

- **Every filesystem namespace operation takes a `Directory` value plus `with(Fs)`**: opening,
  creating, listing, probing, removing, renaming, linking and metadata lookup. Renaming and linking need
  the authority of both directories involved. A file that is opened owns its own handle, which borrows
  nothing from the directory; operations on an open file take that file. `main` receives the
  directories the target grants; a directory value can be narrowed (for example to read-only) and
  handed to a library alone.
- **A path stays inside its directory**, enforced during lookup: absolute paths, `..` components and
  symbolic links anywhere in the path are refused, confinement is enforced by the lookup primitive
  itself (never by checking a path and then opening it), and the mount-crossing policy is stated. A
  target without such a primitive refuses filesystem access.
- **The environment and the clock are grants**: an `Environment` value selects which variables and
  arguments are visible, a `Clock` value which clock and what precision. `get_args` takes the
  `Environment` and `with(Env)`, and an allocator when it allocates.
- **Network**: connecting needs a grant naming the permitted destinations, and binding or listening a
  grant naming the endpoint, each plus `with(Network)`; accepting takes the listener, and communicating
  takes the connected socket, still with `with(Network)` (holding a socket supplies no permission).
  Name resolution (DNS) needs its own stated authority contract.

<a id="decided-2026-11-02-audit"></a>**Decided 2026-11-02, the questions the spec audit raised** (same rule: Claude's proposal
and Codex's review agreed, Codex's refinement adopted where it gave one):

- **Allocator reset** is allowed under the condition for giving an allocator up: it consumes the
  allocator, requires `with(Alloc)` and no live allocation or conflicting loan from it, and returns an
  allocator whose identity the operation generates fresh (never chosen by the caller). How fresh
  identities are introduced and scoped in Core, including repeated resets in a loop, is part of the
  target Core proposal.
- **Who introduces primitives.** Any library may declare externs, in trusted code, each listed in the
  trusted base with an accurate primitive contract. Only the compiler introduces intrinsics. Only the
  target runtime mints the initial grants; ordinary libraries may acquire or narrow authority only
  from grants they already hold, and an extern never bypasses this.
- **What "every operation" covers** (authority rule 2): the operations on resources. Pure computation
  and checked traps need neither a value nor a permission. `abort()` is the same terminal trap and
  needs neither (this revises STMT-13, which required `Process`). The target's diagnostics and output
  flushing stay accounted for in traces and target assumptions, and `Unsafe` keeps its own validity
  requirements.
- **`main` declares the grants it wants**, as parameters, out of those the target offers; a grant it
  does not declare is never minted, and it consumes every grant it declares.
- **Opening a heap.** `&h` gives `&Heap<T, A>`, a reference to the heap's shell. A borrow block opens
  exactly one heap layer; opening mutably needs exclusive access, and opening through a shell
  reference keeps that reference's root and lifetime and never upgrades shared access. A `HeapArray`
  exposes a bounded element view, never an element `&T` or an extra heap layer; the view's exact type
  is part of the target Core proposal.
- **Qualified trait calls** (syntax completion of the canonical [OD6](#od6) rule): an ambiguous method call is written `Trait::method(&x, ...)`,
  a path call resolved by the trait's identity, and is refused otherwise; qualification never relaxes
  coherence. Revised 2026-11-08: receiver syntax is historical under the
  [removed-word answer](#decided-2026-11-08-removed-words); identity-based qualification remains.
- **Traits cross modules like any other declaration** (owner, 2026-11-02): a `pub` trait is exported,
  and another module imports it explicitly (OD139) to implement it, bound by it or call
  it qualified as `Trait::method(&x, ...)`. Revised 2026-11-08: see the
  [imported-use qualification](#decided-2026-11-08-imports-qualified) and the receiver revision above.
- **Mounts and name resolution.** A lookup that crosses a mount point is refused. Name resolution
  (DNS) takes a resolver grant naming the permitted service, query scope and transport, plus
  `with(Network)`, and an allocator when it allocates; resolving grants no connection, and connecting
  to a returned address still needs the destination grant.
- **`defer` takes a call whose result is `Unit`** (canonical current rule; revised OD140 and authority rule 9 refer here). Any other call is wrapped in a named
  function that returns `Unit` and consumes a linear result, handles a `Result` or `Option`, or
  discards an eligible Copy result; there is no discard form inside `defer`.
- **A projection base is a place**: a local, or a projection through a place. A call result is bound
  with `let` before it is projected.
- **Deferred arguments.** A by-value argument of a deferred call is reserved and read when the call runs
  (OWN-12, kept by OD2); a borrowed argument is a loan held until the call runs (OWN-16). Both
  restrictions apply together. Allocator dependencies are checked when the deferred call runs: an
  allocation may still be alive at registration only if the cleanup removes it before its allocator is
  consumed.
- **`_` names an unused binding.** It never discards a linear value or a `Result` or `Option` (OD62);
  those are consumed or handled explicitly.
- **Postconditions are partial correctness over normal returns.** A trap is not a return, so `ensures`
  says nothing about trapping or diverging executions, and a proved postcondition is never reported as
  freedom from traps.
- **What a function contract sees.** `requires` and `ensures` see the function's parameters, `result`
  (in `ensures` only) and the declarations they may name, such as specification functions; never the
  body's locals. `requires` reads the parameters at entry; `ensures` reads the parameters' surviving
  state after every deferred call (OD144), with no implicit entry snapshot, and a parameter the body
  consumed is not visible. Loop clauses and body assertions use their own lexical scope, permitted
  ghost locals included.
- **User capability aliases** (`cap IO = ...`) are removed: they are umbrella capabilities by another
  name. Capability parameters remain.

**Decided 2026-10-31 by the owner's rule** (every reviewer agreed, and the answer is as strict as
Austral or stricter):

- <a id="OPEN-33"></a>**OPEN-33** (OD33, Inline submodules under one file per module): See [OD33](#od33).
- <a id="OPEN-43"></a>**OPEN-43** (OD43, How a type position resolves a name): See [OD43](#od43).
- <a id="OPEN-44"></a>**OPEN-44** (OD44, Two packages with one module name): See [OD44](#od44).
- <a id="OPEN-46"></a>**OPEN-46** (OD46, Generic type-argument inference): See [OD46](#od46).
- <a id="OPEN-48"></a>**OPEN-48** (OD48, The index type of a counted loop over two literals): See [OD48](#od48).
- <a id="OPEN-50"></a>**OPEN-50** (OD50, Reserved or contextual `from` and `until`): See [OD50](#od50).
- <a id="OPEN-51"></a>**OPEN-51** (OD51, Reverse, stepped and collection iteration): See [OD51](#od51).
- <a id="OPEN-52"></a>**OPEN-52** (OD52, `if let`, `while let` and `let ... else`): See [OD52](#od52).
- <a id="OPEN-53"></a>**OPEN-53** (OD53, Struct update `..base`): See [OD53](#od53).
- <a id="OPEN-54"></a>**OPEN-54** (OD54, `newtype` and `.0`): See [OD54](#od54).
- <a id="OPEN-55"></a>**OPEN-55** (OD55, Match guards): See [OD55](#od55).
- <a id="OPEN-56"></a>**OPEN-56** (OD56, Range patterns): See [OD56](#od56).
- <a id="OPEN-58"></a>**OPEN-58** (OD58, Borrow blocks stay): See [OD58](#od58).
- <a id="OPEN-62"></a>**OPEN-62** (OD62, Unused values and variables): See [OD62](#od62).
- <a id="OPEN-63"></a>**OPEN-63** (OD63, Float literals take their expected type): See [OD63](#od63).
- <a id="OPEN-64"></a>**OPEN-64** (OD64, Raw pointers derived from a borrow): See [OD64](#od64).
- <a id="OPEN-65"></a>**OPEN-65** (OD65, Empty structs): See [OD65](#od65).
- <a id="OPEN-66"></a>**OPEN-66** (OD66, The unit literal `()`): See [OD66](#od66).
- <a id="OPEN-67"></a>**OPEN-67** (OD67, Locals that reuse a top-level name): See [OD67](#od67).
- <a id="OPEN-68"></a>**OPEN-68** (OD68, Failure inside a deferred call): See [OD68](#od68).
- <a id="OPEN-69"></a>**OPEN-69** (OD69, What "the remaining locals are destroyed" means): See [OD69](#od69).
- <a id="OPEN-70"></a>**OPEN-70** (OD70, Struct fields with no comma): See [OD70](#od70).
- <a id="OPEN-71"></a>**OPEN-71** (OD71, Enum variants with no comma): See [OD71](#od71).
- <a id="OPEN-73"></a>**OPEN-73** (OD73, Reserved words used as identifiers): See [OD73](#od73).
- <a id="OPEN-75"></a>**OPEN-75** (OD75, An empty type parameter list): See [OD75](#od75).
- <a id="OPEN-84"></a>**OPEN-84** (OD84, Struct destructuring `let` in the grammar): See [OD84](#od84).
- <a id="OPEN-85"></a>**OPEN-85** (OD85, Variant destructuring with `else` in the grammar): See [OD85](#od85).
- <a id="OPEN-90"></a>**OPEN-90** (OD90, `struct Copy <T>` and contextual keywords): See [OD90](#od90).
- <a id="OPEN-100"></a>**OPEN-100** (OD100, Comparisons on a type parameter): See [OD100](#od100).
- <a id="OPEN-101"></a>**OPEN-101** (OD101, What a trap writes): See [OD101](#od101).
- <a id="OPEN-103"></a>**OPEN-103** (OD103, `as` between reference types): See [OD103](#od103).
- <a id="OPEN-107"></a>**OPEN-107** (OD107, What a float-to-integer rounding gives for NaN, infinities and out-of-range values): See [OD107](#od107).
- <a id="OPEN-110"></a>**OPEN-110** (OD110, Enums at the foreign boundary): See [OD110](#od110).
- <a id="OPEN-112"></a>**OPEN-112** (OD112, Mutation through a shared reference): See [OD112](#od112).
- <a id="OPEN-113"></a>**OPEN-113** (OD113, The ownership exceptions of trusted code): See [OD113](#od113).
- <a id="OPEN-114"></a>**OPEN-114** (OD114, How integer division rounds): See [OD114](#od114).
- <a id="OPEN-118"></a>**OPEN-118** (OD118, A proven run-time violation in trusted code): See [OD118](#od118).
- <a id="OPEN-119"></a>**OPEN-119** (OD119, Buffered output when the process aborts): See [OD119](#od119).
- <a id="OPEN-121"></a>**OPEN-121** (OD121, Projections from a base that is not a traceable place): See [OD121](#od121).
- <a id="OPEN-127"></a>**OPEN-127** (OD127, UTF-8 in every `String`): See [OD127](#od127).
- <a id="OPEN-130"></a>**OPEN-130** (OD130, Unlabeled pattern binders: by position or by name): See [OD130](#od130).
- <a id="OPEN-131"></a>**OPEN-131** (OD131, `union` declarations): See [OD131](#od131).
- <a id="OPEN-136"></a>**OPEN-136** (OD136, std's `process_exit`): See [OD136](#od136).
- <a id="OPEN-137"></a>**OPEN-137** (OD137, Character literals outside ASCII): See [OD137](#od137).
- <a id="OPEN-139"></a>**OPEN-139** (OD139, A qualified call to a function that is not imported): See [OD139](#od139).
- <a id="OPEN-148"></a>**OPEN-148** (OD148, Type parameters on a trait): See [OD148](#od148).

**Decided 2026-11-01 by the owner** (the final set, reviewed by Claude, Codex and Grok, checked
against Austral and the no-duplication rule):

- <a id="OPEN-34"></a>**OPEN-34** (OD34, A struct literal inside brackets in a condition head): See [OD34](#od34).
- <a id="OPEN-35"></a>**OPEN-35** (OD35, How an array satisfies a `Destroy` bound): See [OD35](#od35).
- <a id="OPEN-36"></a>**OPEN-36** (OD36, The explicit place form that opens a heap cell): See [OD36](#od36).
- <a id="OPEN-37"></a>**OPEN-37** (OD37, The names of the pointer difference and ordering functions): See [OD37](#od37).
- <a id="OPEN-38"></a>**OPEN-38** (OD38, The root resource API): See [OD38](#od38).
- <a id="OPEN-39"></a>**OPEN-39** (OD39, The interface artifact format): See [OD39](#od39).
- <a id="OPEN-40"></a>**OPEN-40** (OD40, PAT-9 and the fallback arm of a desugared form): See [OD40](#od40).
- <a id="OPEN-41"></a>**OPEN-41** (OD41, PAT-9 and integer ranges that span their type): See [OD41](#od41).
- <a id="OPEN-42"></a>**OPEN-42** (OD42, Comparisons on `bool` and `char`): See [OD42](#od42).
- <a id="OPEN-45"></a>**OPEN-45** (OD45, Capability-variable inference): See [OD45](#od45).
- <a id="OPEN-49"></a>**OPEN-49** (OD49, The arithmetic of a counted loop's termination measure): See [OD49](#od49).
- <a id="OPEN-57"></a>**OPEN-57** (OD57, The region name of a borrow block): See [OD57](#od57).
- <a id="OPEN-59"></a>**OPEN-59** (OD59, One way to consume a `Heap`): See [OD59](#od59).
- <a id="OPEN-60"></a>**OPEN-60** (OD60, One consuming receiver form for `Destroy`): See [OD60](#od60).
- <a id="OPEN-61"></a>**OPEN-61** (OD61, One coordinated removal list): See [OD61](#od61).
- <a id="OPEN-72"></a>**OPEN-72** (OD72, An enum with no variants): See [OD72](#od72).
- <a id="OPEN-74"></a>**OPEN-74** (OD74, A raw pointer type with no qualifier): See [OD74](#od74).
- <a id="OPEN-76"></a>**OPEN-76** (OD76, Unqualified struct patterns in `match`): See [OD76](#od76).
- <a id="OPEN-77"></a>**OPEN-77** (OD77, Resync the grammar to the decided language): See [OD77](#od77).
- <a id="OPEN-78"></a>**OPEN-78** (OD78, `mod X;` in the grammar): See [OD78](#od78).
- <a id="OPEN-79"></a>**OPEN-79** (OD79, `assert` in the grammar): See [OD79](#od79).
- <a id="OPEN-80"></a>**OPEN-80** (OD80, `assume` in the grammar): See [OD80](#od80).
- <a id="OPEN-81"></a>**OPEN-81** (OD81, `ghost let` in the grammar): See [OD81](#od81).
- <a id="OPEN-82"></a>**OPEN-82** (OD82, Loop contract attributes and where attributes attach): See [OD82](#od82).
- <a id="OPEN-83"></a>**OPEN-83** (OD83, The call-site allocator binding in the grammar): See [OD83](#od83).
- <a id="OPEN-86"></a>**OPEN-86** (OD86, The body of an unbraced match arm): See [OD86](#od86).
- <a id="OPEN-87"></a>**OPEN-87** (OD87, Capability arguments in an expression turbofish): See [OD87](#od87).
- <a id="OPEN-88"></a>**OPEN-88** (OD88, The shape of capability arguments): See [OD88](#od88).
- <a id="OPEN-89"></a>**OPEN-89** (OD89, Capability parameters on a trait impl): See [OD89](#od89).
- <a id="OPEN-91"></a>**OPEN-91** (OD91, A cast followed by `<`): See [OD91](#od91).
- <a id="OPEN-92"></a>**OPEN-92** (OD92, A capability set inferred from callbacks): See [OD92](#od92).
- <a id="OPEN-93"></a>**OPEN-93** (OD93, Widening a function value's capability set): See [OD93](#od93).
- <a id="OPEN-95"></a>**OPEN-95** (OD95, What `Time`, `Env`, `Process` and `Alloc` mean): See [OD95](#od95).
- <a id="OPEN-96"></a>**OPEN-96** (OD96, Two foreign bindings of one C symbol): See [OD96](#od96).
- <a id="OPEN-97"></a>**OPEN-97** (OD97, A build profile that omits or demands an overflow check): See [OD97](#od97).
- <a id="OPEN-98"></a>**OPEN-98** (OD98, Pointer and reference conversions written with `as`): See [OD98](#od98).
- <a id="OPEN-99"></a>**OPEN-99** (OD99, The names of the named conversions): See [OD99](#od99).
- <a id="OPEN-102"></a>**OPEN-102** (OD102, `Float32` and `Char` as type spellings): See [OD102](#od102).
- <a id="OPEN-104"></a>**OPEN-104** (OD104, A `#[variant]` written on a counted loop): See [OD104](#od104).
- <a id="OPEN-105"></a>**OPEN-105** (OD105, Where a counted loop's `#[invariant]` is checked): See [OD105](#od105).
- <a id="OPEN-106"></a>**OPEN-106** (OD106, The result type of a checked conversion): See [OD106](#od106).
- <a id="OPEN-108"></a>**OPEN-108** (OD108, A capability listed twice in a set): See [OD108](#od108).
- <a id="OPEN-109"></a>**OPEN-109** (OD109, Specializations that differ only in a function type's capabilities): See [OD109](#od109).
- <a id="OPEN-111"></a>**OPEN-111** (OD111, Misaligned fields of a packed struct): See [OD111](#od111).
- <a id="OPEN-115"></a>**OPEN-115** (OD115, The body and totality of a specification function): See [OD115](#od115).
- <a id="OPEN-116"></a>**OPEN-116** (OD116, A checked total function category): See [OD116](#od116).
- <a id="OPEN-117"></a>**OPEN-117** (OD117, `old`, quantifiers and implication in contracts): See [OD117](#od117).
- <a id="OPEN-120"></a>**OPEN-120** (OD120, A vacuous contract): See [OD120](#od120).
- <a id="OPEN-122"></a>**OPEN-122** (OD122, A `repr(C)` struct returned from an extern function): See [OD122](#od122).
- <a id="OPEN-123"></a>**OPEN-123** (OD123, `as` on a newtype outside its module): See [OD123](#od123).
- <a id="OPEN-124"></a>**OPEN-124** (OD124, Profiles in the specification): See [OD124](#od124).
- <a id="OPEN-125"></a>**OPEN-125** (OD125, Contracts at run time): See [OD125](#od125).
- <a id="OPEN-126"></a>**OPEN-126** (OD126, Target assumptions): See [OD126](#od126).
- <a id="OPEN-128"></a>**OPEN-128** (OD128, `->` between a match arm's pattern and body): See [OD128](#od128).
- <a id="OPEN-129"></a>**OPEN-129** (OD129, Type arguments of an enum literal taken from its expected type): See [OD129](#od129).
- <a id="OPEN-132"></a>**OPEN-132** (OD132, Polymorphic recursion): See [OD132](#od132).
- <a id="OPEN-133"></a>**OPEN-133** (OD133, User functions named `print`, `println` or `append`): See [OD133](#od133).
- <a id="OPEN-134"></a>**OPEN-134** (OD134, The capabilities of a container's generated destruction): See [OD134](#od134).
- <a id="OPEN-135"></a>**OPEN-135** (OD135, A method's `Type_method` name in its module's namespace): See [OD135](#od135).
- <a id="OPEN-138"></a>**OPEN-138** (OD138, Which positions give a literal its expected type): See [OD138](#od138).
- <a id="OPEN-140"></a>**OPEN-140** (OD140, Implicitly dropped results of `free` and of a deferred call): See [OD140](#od140).
- <a id="OPEN-141"></a>**OPEN-141** (OD141, More than one `main` in a program): See [OD141](#od141).
- <a id="OPEN-142"></a>**OPEN-142** (OD142, `X.con` beside `X/mod.con`): See [OD142](#od142).
- <a id="OPEN-143"></a>**OPEN-143** (OD143, What a contract may read): See [OD143](#od143).
- <a id="OPEN-144"></a>**OPEN-144** (OD144, Postconditions and deferred calls): See [OD144](#od144).
- <a id="OPEN-145"></a>**OPEN-145** (OD145, How a contract names machine arithmetic): See [OD145](#od145).
- <a id="OPEN-146"></a>**OPEN-146** (OD146, The result type of a test function): See [OD146](#od146).
- <a id="OPEN-147"></a>**OPEN-147** (OD147, `repr(C, packed)` together): See [OD147](#od147).
- <a id="OPEN-149"></a>**OPEN-149** (OD149, How `[e; N]` evaluates `e`): See [OD149](#od149).
- <a id="OPEN-150"></a>**OPEN-150** (OD150, Which text governs the grammar until it is resynchronized): See [OD150](#od150).
- <a id="OPEN-151"></a>**OPEN-151** (OD151, Module paths of more than one level): See [OD151](#od151).
- <a id="OPEN-152"></a>**OPEN-152** (OD152, Whether a path's first letter decides its syntactic form): See [OD152](#od152).
- <a id="OPEN-153"></a>**OPEN-153** (OD153, Program functions named like a builtin): See [OD153](#od153).
- <a id="OPEN-154"></a>**OPEN-154** (OD154, Whether the string builtins require `Alloc`): See [OD154](#od154).
- <a id="OPEN-155"></a>**OPEN-155** (OD155, `unwrap` beside TYPE-24's conversions): See [OD155](#od155).
- <a id="OPEN-156"></a>**OPEN-156** (OD156, The capability of `get_args`): See [OD156](#od156).
- <a id="OPEN-157"></a>**OPEN-157** (OD157, How the type `Unit` is written): See [OD157](#od157).

**Decided 2026-10-29:**

- **OD47** (loops, decided 2026-10-29, never an open entry): `while` and the counted loop `for i from a
  until b`, the C-style `for` removed. Now STMT-6@3, STMT-11@2 and STMT-12 (pending, bug 331); OD47 left OPEN-48 to
  OPEN-51.
- **OD23 – OD32** (the strictness pass, decided 2026-10-29, never open entries): REF-11@3 (OD23),
  STMT-7@3 (OD24, revised 2026-11-02 to [`u8` only](#decided-2026-11-02-main)), PAT-3@3 and PAT-5@3 (OD25), TYPE-6@2 (OD26), STMT-6@2 (OD27), TRAIT-10@2 (OD28),
  OWN-7@3 (OD29), MEM-4@3 (OD30), ARITH-2@2 (OD31) and OWN-15@3 (OD32), each pending its bug (319 –
  328); OD28 and OD30 left OPEN-35 and OPEN-36.
- **OPEN-1** (OD1, references): decided 2026-10-29. Now REF-5 (formation, `&s.f`, no temporary root), REF-1 and REF-3 (second-class), TRUST-3 (the raw-pointer validity premise, pending) and REF-8 (loans keyed by the root variable, as OD15 (a) confirmed).
- **OPEN-4** (OD4, foreign function values): decided 2026-10-29. Now FFI-1.
- **OPEN-5** (OD5, generics and Copy): decided 2026-10-29. Now OWN-D1, TYPE-13 and TYPE-14.
- **OPEN-6** (OD6, trait coherence): decided 2026-10-29. Now TRAIT-1 to TRAIT-7.
- **OPEN-7** (OD7, an unsafe-module marker): decided 2026-10-29. Now TRUST-6@2 (pending, R-0509).
- **OPEN-10** (OD10, arithmetic): decided 2026-10-29. Now ARITH-3, ARITH-4 and STMT-2 (pending).
- **OPEN-11** (OD11, casts): decided 2026-10-29. Now ARITH-5 (partial) and TRUST-1 (pending).
- **OPEN-12** (OD12, contracts): decided 2026-10-29. Now CON-1 (pending) and CON-3 (partial).
- **OPEN-13** (OD13, raw-pointer ownership): decided 2026-10-29. Now TRUST-7.
- **OPEN-14** (OD14, type validity): decided 2026-10-29. Now REF-2 and REF-4 (the single judgment before specialization is R-0499's).
- **OPEN-18** (OD18, match arm order and unreachable arms): decided 2026-10-29. Now PAT-9 (pending, R-0500).
- **OPEN-19** (OD19, the provable subset): decided 2026-10-29. Now the scope of [PROVABLE_V1.md](../legacy/docs/verification/PROVABLE_V1.md), not a language rule.
- **OPEN-2** (OD2, `&mut` arguments, deferred loans and the exit order): decided 2026-10-29. Now
  REF-10@2 (lending), REF-11@3 (exclusivity at a call, keyed by the root as OD15 (a) tightened it), REF-13 (a `&mut` refers to the
  place), OWN-16 (a deferred call's borrow lives until it runs) and STMT-11 (one exit sequence).
- **OPEN-9** (OD9, modules and interfaces): decided 2026-10-29. Now MOD-7 (pending, R-0556).
- **OPEN-3** (OD3, pattern binders through a borrowed scrutinee): decided 2026-10-29, as enforced.
  Now REF-9 (the binder is always a reference), PASS-2 (its mode stored in Core) and REF-8 (the root
  is not reassigned while the binder's loan lives).
- **OPEN-15** (OD15, freezing and `&mut` exclusivity): decided 2026-10-29. Part (a), whole-owner
  freezing with loans keyed by the root binding, is REF-11@3 (it tightens OD2's part 2; partial, bug 319,
  for OD23's re-lent case).
  Part (b), the strict option, is REF-14 (pending, R-0496): no pass exploits `&mut` exclusivity until
  it is proved, and an alias derived from a loan is valid only while the loan lives.
- **OPEN-16** (OD16, a struct literal in a condition head): decided 2026-10-29, refused unless
  parenthesized, with no exceptions. Now SYN-4 (pending, bug 318); what counts as parenthesized inside
  a call's arguments is OPEN-34.
- **OPEN-17** (OD17, field writes and `mut`): decided 2026-10-29. Now OWN-10@2 (partial, bug 216).
- **OPEN-8** (OD8, global state): decided 2026-10-29, constants only and global resources as linear
  tokens. Now TRUST-8, TRUST-9 and TRUST-10 of [trusted.md](../legacy/docs/spec/trusted.md#TRUST-8) (pending, R-0557).

- **OPEN-20** (OD20, the visibility of std's `std.libc` bindings): decided 2026-10-29, private to std.
  Now MOD-6 of [modules.md](../legacy/docs/spec/modules.md#MOD-6) (enforced by bug 226's fix).
- **OPEN-21** (OD21, a parent module's rights over its child): decided 2026-10-29, only the declaring
  module. Now TYPE-11 of [types.md](../legacy/docs/spec/types.md#TYPE-11), enforced as written for a parent too (bug
  311's fix).
- **OPEN-22** (OD22, trust on an `impl` block): decided 2026-10-29, per method only. Now TRUST-5@2 of
  [trusted.md](../legacy/docs/spec/trusted.md#TRUST-5).
