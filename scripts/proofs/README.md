# Proof checks and axiom-check design

For theorem-comment classification, use the [owner-accepted project convention](../../docs/decisions.md#decided-2026-11-13-proof-labels), including its scope limits.

Status: current toolchain documentation (2026-11-11) and axiom-check design
(2026-11-09). The axiom-check design below does not change executable behavior.
The current P/A/G contract remains documented
in the header of `axioms.sh`, including its full per-theorem golden comparison.

The proof fixtures and planted controls build as `ConcreteSpecEvidence`, which
imports `ConcreteSpec`. The specification's import boundary excludes evidence.
The external check exports both theorem populations together and exports the
compiler's `Concrete` theorem population separately. The two exports use their
own root environments. Each includes private and generated theorems and all the
declarations they depend on. Each stream must contain every theorem in its
axiom goldens. The compiler stream must also contain the Slice 0 trusted-base
theorems and at least one theorem from each theorem-bearing Concrete source
module. The module check reads declarations directly from the per-module
kernel artifacts, including private declarations and shared realizations.

Run `bash scripts/proofs/external.sh spec` or
`bash scripts/proofs/external.sh compiler` in `nix develop .#extcheck`.
The default runs both. Each pass deletes its corruptions after their assertions
and removes the pristine stream before the next pass starts. CI runs the two
jobs in parallel after the Lean build on merge candidates. Pull requests run
the spec and evidence job.

The December 9, 2026 measurements used tree
`d2353fc58d5e5ed76bcdfd9cafb973fef70d2067` on `fede-256gb` (Linux
6.8.0-147-generic, x86-64, AMD Ryzen 9 9950X3D, 30 CPUs available), with Lean
4.35.0, `LEAN_NUM_THREADS=4`, and warm build and checker caches. GNU time recorded
elapsed time and peak process RSS for each complete invocation, including all
controls.

| Target | Selected theorems | Exported theorems | Export bytes | Elapsed (s) | Peak RSS (KiB) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Spec and evidence | 13,567 | 18,435 | 309,895,897 | 499.29 | 4,095,236 |
| Compiler | 13,197 | 22,824 | 642,806,224 | 1,000.91 | 6,660,140 |

The compiler stream covered 12,739 distinct golden names and all 146
theorem-bearing modules among 154 Concrete source modules. Its pristine export
took 20 seconds, followed by 207 seconds for con-leche and 46 seconds for
nanoda. Exported theorem counts include transitive dependencies. To repeat
the local measurements on a Linux host with GNU time, measure each target
from outside its Nix shell:

```sh
LEAN_NUM_THREADS=4 /usr/bin/time -f 'Elapsed: %e s, peak process RSS: %M KiB' \
  nix develop .#extcheck --command bash scripts/proofs/external.sh compiler
```

Use `spec` for the spec and evidence run.

The governing owner decisions are 2026-11-08, “yes to 6 things”, item 2 (the
axioms golden becomes a property check over standard axioms, with only named
theorems pinned), and 2026-11-09 (exact proof-axiom provenance comes from the
compiler). Compiler provenance is decided, not an open policy question. A one-off
manual review of the 27 unexplained golden lines cannot replace it.

## Target contract

- **P: complete population.** Retain the import-closure and source-module coverage
  checks. Enumerate every constant in the ConcreteSpec population, of every kind,
  including private declarations and every compiler-generated helper. The source
  theorem-module check supplements environment enumeration; source text and name
  patterns never select the population.
- **A: standard axioms only.** Compute transitive axioms for every constant in that
  population and require a subset of `Classical.choice`, `Quot.sound`, and
  `propext`. Check generated helpers independently, including equations not reached
  by their generating declaration and helpers generated for definitions. No
  unchanged parent row or reachability witness can exempt a constant from A.
- **G: source-named theorems only.** `axioms.golden` pins exactly the source-named
  theorems and their transitive axiom sets, including private source theorems.
  Compiler-produced provenance determines this subset. Added, removed, renamed,
  or axiom-changed source-named theorems require an explicit golden update and
  review. Generated helpers have no golden rows; helper renumbering alone needs
  no golden edit. All helpers still undergo P, A, and provenance validation.

There is no baseline-SHA removal exception in the target contract. It requires
neither an old environment nor a helper-to-parent graph to excuse a golden delta.
The generating declaration may be a definition without a golden row; an equation
may be unreachable from its generator. Neither circumstance excludes it from A.
Golden equality pins axiom accounting, not statement or proof-body equality.

## Verified Lean API evidence

`lean-toolchain` pins `leanprover/lean4:v4.35.0`. Source paths below are relative
to `$(lean --print-prefix)/src/lean/Lean`. Source inspection and successful Lean
`#check` probes establish the API names and limitations below. These existing APIs
do not supply general persistent helper provenance.

- `Lean.LocalDecl.isAuxDecl` and `Lean.LocalDecl.isImplementationDetail` take **LocalDecl**,
  not ConstantInfo (`LocalContext.lean`). They cannot certify imported theorem origin.
- `Lean.Meta.auxLemmasExt : EnvExtension AuxLemmas` is explicitly a local,
  non-olean cache in `Meta/Tactic/AuxLemma.lean`. `mkAuxLemma` creates ordinary
  theorem declarations; its cache maps type/privacy/defeq to name/universes,
  not helper to parent. Name shape, missing source ranges, and theorem kind
  are insufficient substitutes.
- `Lean.Meta.getMatcherInfoCore? : Environment → Name → Option MatcherInfo`
  reads matcher metadata (`Meta/Match/MatcherInfo.lean`). MatcherInfo describes
  parameters/alternatives, not an owning theorem. It certifies a matcher only.
- `Lean.Meta.isEqnThm? : Name → CoreM (Option Name)` reads `eqnsExt.mapInv`
  (`Meta/Eqns.lean`). This extension is also local. `getEqnsFor?` populates it
  and may realize new equations; querying it after arbitrary generation would
  change the population. `declFromEqLikeName` uses name structure and is not
  itself compiler-origin evidence. Matcher equations have a distinct route in
  `Meta/Match/MatchEqs.lean`; do not conflate these APIs.
- `Lean.privateToUserName? : Name → Option Name` understands private names
  (`PrivateName.lean`); `Lean.Expr.getUsedConstants : Expr → Array Name`
  extracts graph edges (`Util/FoldConsts.lean`).

A temporary probe checked the equation inverse after `#print equations eqParent`:
`eq-parent-before=(some eqParent)` and `eq-parent-after=(some eqParent)` after
`getEqnsFor?`. This proves a local realization case, not imported persistence.
A first graph probe using elaborator `env.find?`/`value!` panicked (Lean still
returned exit 0); it is not validation. The corrected probe used
`env.checked.get.find?` and exhaustive ConstantInfo matching, with output:

```text
’parent’ depends on axioms: [onlyHelper]
’helper’ depends on axioms: [onlyHelper]
parent-reaches-helper=true
definition-reaches-equation=false
```

(The printed declaration quotes above are typographic; the Boolean lines are
literal.) Here `axiom onlyHelper : True`, `theorem helper : True := onlyHelper`,
`theorem parent : True := helper`; `eqParent` is a two-case Bool definition.
No committed controls or acceptance claims follow from handwritten helper names.

## Compiler provenance persisted with declarations

The compiler must record structured declaration-origin facts when declarations
and helpers are created, and persist them with the declarations in oleans. Record
whether each declaration is source-named or generated, its exact structured Lean
Name, and, for each helper, the exact generating declaration and generator kind.
Record cached-helper reuse explicitly without replacing the generating declaration
with an arbitrary later user. Preserve actual multiple generation facts if a
shared artifact has them; never invent a unique owner by choosing the first user.
Every generator needs coverage, including equations, matchers, auxiliary proofs,
and helpers whose generator is itself generated.

The imported environment must retain these facts without replaying elaboration or
realizing new equations. Validate metadata completeness and consistency against
the full population before selecting G. Missing, unknown, malformed, or conflicting
origin records fail closed; they cannot silently remove a declaration from A or G.
Exact generating identities must resolve in the environment, independent of
whether their declarations are theorems or have golden rows.

Names, regexes, missing source ranges, theorem kind, handwritten annotations, and
manual review are never origin evidence. Explicit source declarations such as
`foo_proof_1` or `bar.match_2` remain source-named. Preserve structured private
scope/module components: `Lean.privateToUserName?` interprets private names but
cannot establish origin or merge identities. Use the injective `enc` identity
from `theorems.lean` for comparisons and reject ambiguous display serialization;
a printed-name collision must not merge declarations or hide a golden difference.

Transitive axioms come from `Lean.collectAxioms`, not the provenance records.
`Util/CollectAxioms.lean` traverses types and values of definitions, theorems and
opaque declarations; axiom/constructor/recursor types; and inductive types plus
constructor edges. Quotient declarations add no graph edges. Imported precomputed
axiom sets are axiom evidence, not helper ownership or reachability evidence.
The earlier graph probes above explain why reachability cannot classify origin
or replace checking independently generated equations.

## Interim state and implementation prerequisites

Until compiler provenance is available and validated across imports, keep the
current executable full-theorem golden check as an **interim** safeguard. The
axiom-check design introduces no baseline mode,
name-based filtering, manual allowlist, or helper-removal exception. The interim
full golden is not the agreed end state.

Its exit condition is a pinned compiler/toolchain providing complete persistent
origin/generating-declaration metadata, successful import and generator controls,
and a validated consumer implementing P/A/G above. The coordinator must allocate
the owning roadmap task and arrange the toolchain work; no new R ID is invented
here. Task allocation and implementation remain prerequisites, not a request to
redecide compiler provenance.

Implement compiler metadata in a separate toolchain change, then extend
`theorems.lean` to export full constant axiom facts and provenance without changing
the population during enumeration. `lib.sh` supplies isolated artifact plumbing;
`axioms.sh` validates full-population A and compares only the provenance-selected
source-theorem rows for G. Migrate `axioms.golden` by verified compiler
classification, removing generated rows while preserving all source-named rows
and checking their freshly computed axiom sets. An explicit regeneration is not
proof of provenance. Do not use manual classification of the 27 lines as the
migration mechanism.

Bind inventories, provenance and diagnostic artifacts to the exact source SHA,
pinned toolchain, enumerator version and build manifest. Refuse stale or mismatched
artifacts and preserve failure reports. Emit deterministic identities, origin,
generating declarations and transitive axioms, with separate diagnostics for A,
G and provenance failures. Infrastructure failures and resource exhaustion are
INCOMPLETE, never successful empty populations. Measure runtime and memory on
concrete-ci-2 before setting bounds; do not drop declarations to meet a budget.

## Implementation acceptance controls

Controls must first pass without their planted defect, then assert the precise
failure and offending structured declaration identity. An unrelated build failure
or timeout does not satisfy a negative control.

| Case | Required outcome |
| --- | --- |
| Genuine compiler helper renumbering between two source variants, same source-theorem axiom rows | P/A/provenance pass; G unchanged, with no helper rows |
| Generated helper uses a nonstandard axiom | A fails naming the helper, even with unchanged source-theorem rows |
| Independently generated equation not reached by its generator uses a nonstandard axiom | A fails naming the equation |
| Helper generated for a definition without a golden row | A and provenance still check it |
| Source theorem named `foo_proof_1` or `bar.match_2`, public or private | Included in G; removal or axiom change fails G |
| Source theorem added, removed, renamed, or changed to use a different standard axiom | G differs until explicit reviewed regeneration |
| Missing, unknown, conflicting, or malformed provenance | Provenance failure; no fallback to names or manual review |
| Cached reuse, nested generation, private scopes and cross-module imports | Exact compiler generation facts survive; all constants still checked |
| Duplicate identity, colliding printed names, stale manifest or missing declaration | Explicit evidence failure, never silent deduplication |
| Source module outside the root import closure | P fails |

Retain the transitivity regression evidenced above: reached helper and parent both
have exactly `[onlyHelper]`; an independently generated equation need not be
reachable from the parent. This is a graph limitation test, not permission to
skip A. Test metadata persistence in a fresh importing process, rather than only
in the environment that created the helper. Test that classification does not
realize equations or otherwise change the enumerated population.

After implementation, run the property/golden gate and focused compiler-provenance
fixtures under `nix develop` on concrete-ci-2, using `bounded_run` from
`scripts/checks/lib/bounded.sh`. Record results against the exact candidate SHA
and toolchain identity. The axiom-check design makes no runtime or implementation
acceptance claim. Compiler metadata remains within the existing compiler trust
boundary; protection against hostile metaprograms forging it is not established
by these checks.

## Lean 4.35.0 toolchain migration

The project and Nix official-release archive pin Lean 4.35.0; CI's lean-action
reads the same `lean-toolchain`. All four Nix asset hashes are the release's
published SHA-256 digests. The migration retained the existing LCB source pin.
The current LCB pin, `add88486a8582c48ee64f6e4a5814da4b6bc72d6`, builds as a
Lake dependency with Lean 4.35.0. Its standalone toolchain file declares 4.34.1.
The toolchain migration required no changes to theorem or compiler definitions.

`external.pins` pins both Lean tools' toolchains as well as their revisions.
The exporter is now the upstream v4.35.0 revision, matching our olean format.
`lake_tool.sh` compares each revision's checked-in declaration with its pin,
including on cache hits, and dispatches `elan run --install TOOLCHAIN lake build`
without rewriting the declaration. External tool installations use the cache-local
`${CONCRETE_EXT_TOOLS}/elan-<identity>` home (or `~/.cache/concrete-ext/elan-<identity>`), overriding
ambient `ELAN_HOME` only for pinned tool builds, to protect shared user toolchains
from Nix elan patching. Project builds and queries retain the caller’s `ELAN_HOME`.
Both `ELAN_TOOLCHAIN` and `LEAN_PATH` are cleared.
Use `nix develop .#extcheck` for this gate; Rust is absent from the default shell.
The shell supplies `CONCRETE_EXT_ELAN` by absolute path only; it adds no Lean,
Lake or leanchecker proxies to PATH, preserving the caller’s project toolchain.
The required root `external_toolchain.sh` control invokes the production driver
against local sources and executable stubs. It checks fresh dispatch, cache reuse,
corrupted cache declarations, pin mismatches, exporter/project agreement, and
isolation from ambient Lake, toolchain overrides and the shared elan home.
It checks the actual extcheck PATH and rejects a simulated proxy leak as a negative
control, and rejects global-home redirection, redirection after locking, premature locking
and unscoped tool builds. All post-build stubs assert the caller home and an unlocked
cache; build stubs assert the locked phase. The full driver completes, including fidelity and corruption
controls, using the production inventory reader and synthetic checker inputs. Resolved
elan path/version keys isolated homes and Lake tool trees, whose keys also include their declared toolchain.
Nanoda trees use the resolved cargo and rustc paths plus `rustc -vV`. Every tool tree includes the hash
of the self-contained `lake_tool.sh` recipes (nanoda is built unpatched; `external.sh` gives its threads
256 MiB of stack by `stack_size_bytes`). CI keys
the external cache on the pins, builder, project toolchain and both Nix flake files.

R-0208's measured-build policies and receipts under `legacy/` describe the frozen
compiler and remain historical evidence, as does `scripts/oracle/ORACLE.lock`.
They do not accept this new checker or authorize receipts for it. The current
proof gates establish axiom accounting, fresh kernel replay and independent
re-checks for the current sources; they do not inherit legacy checker acceptance.

The 4.35.0 axiom golden adds exactly the following compiler-generated theorems
under `ConcreteSpec.Surface0`. Each proves Boolean reflection for its existing
`inferInstanceAs` decidability instance in `Spec/Surface0.lean`; each has an empty
transitive axiom set. No previous row changes or disappears.

| Added suffix | Existing predicate / instance |
| --- | --- |
| `instDecidableBidiControl._proof_1` | bidirectional control character |
| `instDecidableByteEscape._proof_1` | byte escape and decoded byte |
| `instDecidableByteRaw._proof_1` | raw byte literal character |
| `instDecidableCommentRaw._proof_1` | raw comment character |
| `instDecidableControl._proof_1` | control character |
| `instDecidableForbiddenRaw._proof_1` | forbidden raw character |
| `instDecidableIdentContinue._proof_1` | identifier continuation character |
| `instDecidableIdentStart._proof_1` | identifier starting character |
| `instDecidableScalar._proof_1` | UTF-8 scalar |
| `instDecidableStringEscape._proof_1` | string escape and decoded scalar |
| `instDecidableStringRaw._proof_1` | raw string character |
| `instDecidableWhitespace._proof_1` | whitespace character |

## Local identity performance (ISS-0066)

The classifier still checks the inferred type of every elaborated subterm of
all declarations reachable from semantic roots, and checks type expressions as
carriers themselves. The cache stores results of that same classifier; it adds
no namespace, matcher, recursor, body or dependency exemption.

Ordinary fixtures use distinct module and declaration names. One imported
environment contains them and the main library, and every reachable constant is
classified once. Each target reports only roots in its own transitive module
import closure. If taint originating outside that closure could reach a target
root, it would be a dependency of that root and therefore inside the closure.
This is why sharing traversal preserves standalone outcomes. The controls check
both an unrelated clean fixture beside refused fixtures and an explicit import
of a refused fixture. Identically named declarations in different namespaces
must retain their independent verdicts.

Carrier entries containing locals, semantic-expression caches and Lean's
inferType/normalization caches share the lifetime of one declaration. Closed
carrier expressions (no free variables, metavariables or loose bound variables)
are reused across declarations, including their constructor-ancestry key. Opened binders have fresh free-variable
identities; imported expressions have no metavariables. Cache entries involving
locals are never reused in another declaration's context. Shape controls still
use independent environments because they redefine the nominal identity types.
The two Examples refusals share a separate replacement Examples environment,
with each unauthorized declaration required by name.

Reproduce scanner phase and wall timings, and peak resident memory, with:

```sh
nix develop -c bash -c 'LOCAL_IDENTITY_PROFILE=1 /usr/bin/time -v bash scripts/proofs/trust_ban.sh'
```

Measurements below are sequential, warm-build runs on Linux x86_64, AMD Ryzen 9
9950X3D, Lean 4.35.0, inside nix develop. The workstation was shared with other
sessions. Scanner invocations and fixture compilations were sequential; controls
were never profiled in parallel. Peak RSS is the maximum child resident set
reported by GNU time, not the sum of independently running processes. Baseline source:
22724c4be398ab399cef3ab3f756cfb6df72591b, with phase-timing instrumentation only.

The representative control is the original compiling lambda callback:
`def leak (vs : List ConcreteSpec.Var) : Nat := (vs.map (fun v => toString v.id)).length`.
Both versions reject specifically at `semantic diagnostics dependency: leak`.
The no-op benchmark elaborates the same scanner definitions but replaces the
entry point with `pure ()`, isolating startup/elaboration from environment work.

| Representative callback | Before | After |
| --- | ---: | ---: |
| Wall time | 18.970 s | 8.300 s |
| Import | 0.290 s | 0.372 s |
| Graph construction | 10.893 s | 0.222 s |
| Semantic traversal (1,259 declarations) | 6.260 s | 5.986 s |
| Peak RSS (KiB) | 2,190,472 | 2,071,724 |

The old no-op scanner took 1.320 s with 1,637,196 KiB peak RSS. Its process and
elaboration overhead is small beside graph construction and traversal; removing
repeated environment scans and irrelevant reverse edges addresses the measured
cause. Shape controls still start separate processes to keep incompatible
nominal declarations isolated. Scanner invocations fall from 68 to 8; the
Examples pair is compiled together but each refusal is asserted by its own name.

| Complete `trust_ban.sh` | Before | After |
| --- | ---: | ---: |
| Wall time | 27m36.59s | 5m51.34s |
| Peak RSS (KiB) | 2,744,888 | 2,132,488 |
| Result | PASS=39 FAIL=0 | PASS=39 FAIL=0 |

The final shared batch imported in 0.334 s, built its graph in 0.552 s, and
traversed 7,012 reachable declarations in 48.306 s (51.107 s process wall time).
The replacement Examples environment imported in 0.285 s, built its graph in
0.221 s, and traversed 2,010 declarations in 15.391 s (17.825 s wall time).
The batch retained 187,508 closed carrier results; Examples retained 120,787.
Context-bearing entries and Meta state were released after each declaration.
All 69 original controls remain, with the two import-isolation controls added.

The after run measures the uncommitted writer tree based on the baseline SHA
above; the harness owns its commit. Measured source SHA-256 values:

- `local_identity.py`: `b8c482adb88553bfe4d0e951b203fd63c626fde7c12a65f473c763af7d6eef72`
- `local_identity.lean`: `a7ef755d42ab43c092d87f8295af2066613a1bbd510c00ed254833be73c83a39`

## R-0700 Law applicability recovery

Run `scripts/proofs/nonvacuity.sh` inside `nix develop` for the B0b audit
or pass `--controls` for the control suite. Witnesses and controls reuse fixtures
from `ConcreteSpecEvidence`. The census compares the source tree with the
imported `ConcreteSpec` modules. It reads labels on every declaration
in those modules, including private and underscore names. Every declaration
carrying a `Law` label must be a theorem with valid coverage, including
generated declarations that carry the label.
Every explicit binder contributes to the witness proposition. For example, a
Law with binders `(n : Nat) (h : n = 0)` requires a registered theorem of type
`∃ n : Nat, n = 0 ∧ True`. Dependent proof binders remain existential so
later domains can refer to the proof. The kernel compares the complete witness
type by definitional equality. The transitive witness axiom check permits
`propext` under the existing proof policy.

The final conclusion contributes zero evidence. After exposing local syntax,
the audit accepts the heads `Eq`, `HEq`, `And`, `Or`, `Not`, `Exists`,
`True` and `False`, and saturated named relations and predicates whose
declared result is literally `Prop`. Residual implications, conditionals,
matchers, recursors, equivalences and other unsupported heads produce
`restate with explicit premises`. Definitions in the conclusion stay folded. Zero explicit
premises give the obligation `True`. A Law with satisfiable explicit premises
can therefore receive credit even when its conclusion or a premise contains
an internally vacuous proposition. This is a check of joint premise
satisfiability.

The four archived empty-list counterfeits and their projected variant are
refused as match conclusions. The recovered projection, matcher and induction
proof bodies are exercised with two registrations. The conclusion proof
itself fails the type comparison, and an independent proof of the shared
satisfiable telescope passes. Its premise is inhabited at zero by
`Nat.lt_succ_self` and `True.intro`. The packed premise is also inhabited
by its constructor and a proof of `False → True`. A packed control with an
explicit contradictory conjunct fails the axiom policy even when the supplied
witness has the exact generated type. Forged subject metadata leaves the
obligation unchanged. Census and registration controls reject synthetic example
spellings, omitted Laws and registrations outside the Law inventory.
R-0219 owns proof-body, subject and mutant provenance.

The N8a let and helper-chain controls and the reachable joint-helper
counterfeit supply exact witness types. Their transitive user axioms cause
refusal. A closed application proof has to supply a separate theorem of the
required witness type to earn audit credit.

The audit stays outside required CI while coverage is incomplete. Missing,
mismatched, unsupported or untrusted entries keep the full audit red.
[ISS-0104](../../ISSUES.tsv) tracks the remaining registrations and B0b wiring.

## R-0762 Eight checkers on slice 0's final roots, qualified on the Lean Kernel Arena

`Concrete/FinalRoots.lean` declares slice 0's final theorem roots: for each composed theorem of
`Concrete.Premises.composed`, one root stating its proposition and one stating its image step's
proposition, each proved by the theorem the catalog names, and one root for slice 0's published
end theorem (`Concrete.Premises.endTheorem`, `Concrete.Driver.bytes_refines`), stating the byte
statement of the registered chain it is the byte root of (`Concrete.Premises.endChain`,
`Concrete.Premises.Slice0BytesToLCB`) and named `<id>_bytes` after the composed theorem it restates.
`final_roots.lean` derives that set (`expectedRoots`), checks that the namespace holds exactly those
roots, refuses the roots module and the pinned statement closure without the end theorem's root (R
and S controls) and runs eight checkers on them, each in the form it checks:

| Checker | Pinned by | Form checked |
| --- | --- | --- |
| `leanchecker` | the Lean v4.35.0 release archive hash (`flake.nix`) | `--fresh Concrete.FinalRoots`: the module's `.olean` import closure from an empty kernel environment |
| lean4lean | `nix/checkers.nix`: digama0/lean4lean `396a638ba1c05439045caaefbb57d329840835bc` (the `arena-v4.35.0` branch: `b73a4e7`, the v4.35.0 toolchain bump, plus the NDJSON `--import` runner) | the same, `--fresh` |
| con-leche | `nix/checkers.nix` at `external.pins`' `CONLECHE_REV` | the roots' `leanexport` stream, `--verified --jobs=1` |
| nanoda | `nix/checkers.nix` at `external.pins`' `NANODA_REV` (`7aa17cf`, the revision the arena runs; built unpatched) | the same stream, standard axioms permitted, 256 MiB thread stacks (`stack_size_bytes`, as the arena's configuration) |
| `lake comparator` | the release archive (Lean v4.35.0 merged the standalone comparator into Lake) | inside `bwrap`, exports the already built `Concrete.FinalRoots` (its `lake build` finds it current), compares the roots' statements with `final_roots/Reference.lean`'s export, checks the axioms and replays the export through Lean's kernel, both as its own silent run and as a configured external kernel (`leanchecker --from-export` without `--silent`) whose refusal names the declaration |
| kefir | `nix/checkers.nix`: DmitryKorolev/kefir `9f2ddbe16f394b36112cb49e52bdf50e9b95d824`, Rust 1.100.1 from rust-overlay (flake input), without its PGO script | the roots' stream (`IN`), its default axiom policy; an acceptance is its report accepting after as many declarations as the stream has declaration records |
| nano-lean | `nix/checkers.nix`: sdiehl/nano-lean v0.4.8 `cd5f470d6be6cd921842e9d119eaa60cf89604ae`, Rust 1.100.0, without its PGO script | the same stream, `nl-fast -j 4` with an empty settings file, no cache and `--axioms` the standard three; every constant attempted, none failed |
| Tenet | `nix/checkers.nix`: keithadler/tenet 0.11.4 `50464880ee2ac902f0a44b7ced3a0a9b51a52363`, `buildDotnetModule` for net10.0 (no NuGet dependency; `nix/tenet-deps.json` is empty) | the same stream, `check --jobs 4` with .NET's workstation collector (`DOTNET_gcServer=0`: the server collector Tenet ships with reserves hundreds of gigabytes of address space and dies by SIGSEGV under the 12 GiB address-space limit); every declaration record checked, none failed or skipped, every constant |

kefir, nano-lean and Tenet are the revisions the Lean Kernel Arena runs; kefir has no `--help` (it
answers with an `input_error` report, `input.arguments`), so no budget setting of it is known
here. The owner's brief also named FrankenLean (Dicklesworthstone/franken_lean, a black box under
its licence: nothing of it or of its siblings is read or vendored here). Its workspace names path
dependencies outside its repository, which the Nix build log reports one at a time under
`/build/franken_lean-suite/`: `asupersync` and `fastmcp_rust`, repositories of the same owner,
pinned in `nix/checkers.nix` (`d34fc0f`, `3a1d356`) and placed there before Cargo runs. Built so,
at `ff060159741c09bf542a64a42d86f5bd17294839` with rust-overlay's nightly of 2026-12-13, it is the
flake package `franken-lean`. It is not one of the runner's checkers: its `fln --help` offers
`check-olean` and `check-source`, no reader of `lean4export` streams, so it cannot run the arena's
tests, and `fln check-olean` refuses the roots' `.olean` at its header (exit 1, outcome `error`,
class `decode`: its Reference is Lean v4.36.0, the roots are v4.35.0).

**Q: every checker is qualified on the Lean Kernel Arena's tests.** `vendor/lean-kernel-arena`
holds the arena's test sources (Apache-2.0; `NOTICE`) at commit
`96f60f68221ebfc16b0e593fe5c1cf6da4e96b36`. `nix/arena.nix` checks every vendored file against that
commit, fetched by its hash, and against `PROVENANCE`, then rebuilds the arena's CI set with the
pinned Lean release and its bundled `leanexport` as the arena's `lka.py build-test` does: static
exports copied, single-file tests built in a one-library Lake project, the tutorial's modules and
generated cases built in its project. The arena builds its tests with Lean v4.36.0 and has no
commit whose tests are at v4.35.0, so they are rebuilt here at the release this repository pins.
Left out by name, and the build fails if any other test is: the real-world corpora and the slow
test the arena's CI skips (`skip-on-ci`: cedar, con-leche, cslib, init, mathlib,
navier-stokes-euler, reachability, std, perf/gf3-matrix-product) and
`perf/grind-field-kernel-cancel`, which needs a grind certificate added after v4.35.0. That leaves
268 tests: 140 the arena prescribes accept for, 98 reject and 30 either. Every checker runs every
one, with every declared axiom permitted where it has the setting (the tests declare axioms of
their own; control A tests axiom policy); the comparator runs `lake check --from-export` in the
same sandbox, which holds axioms to the standard three. Each run is limited to five times the
arena's time limit (two minutes where it sets none; the arena itself runs a test without a limit
unless it sets one), or for an either test to the arena's limit (one minute where it sets none,
as some are inputs a checker may not finish), and to 16 GiB of address space (`arenaMemory`:
Tenet's run of `perf/magma-list-deep-n36` reaches 12.9 GB on the arena's machine). Runs are read
by the arena's exit-code protocol (0 accept, counted only with the checker's acceptance line; 1
reject; 2 decline; anything else an error; nanoda's nonzero exits but 2, below 128, are rejections
and Tenet's 4 a decline, as the arena's entries read them); lean4lean runs as the arena runs it,
at its default fuel, and its stop at a fuel bound (`(kernel) deterministic timeout`, `(kernel)
deep recursion detected`) is an exhausted bound, not a rejection; the comparator's exit 1 is a
rejection only with the kernel's reason and no message from bwrap, since a sandbox that fails to
set up makes Lake report the kernel rejecting the solution. When its kernel accepts the export and
its axiom check then refuses a nonstandard axiom, that is a refusal by axiom policy, not a kernel
verdict on the test.

Q judges each verdict: **wrong** when the checker rejects a test prescribed accept, or exits 0 on
one prescribed reject; **incomplete** when it declines, refuses by its axiom policy, times out,
exhausts a bound or errs (resource exhaustion included), since none of these can make a wrong proof pass; either tests are
recorded, not judged. One wrong verdict **disqualifies** a checker. Without one it is
**qualified** when it gave at least one correct acceptance and one correct rejection (Q saw both
verdicts from it), and **unexercised** otherwise, as a checker whose sandbox cannot start is. Only
a qualified checker's acceptance of the roots counts (its row reads COUNTED, otherwise NOT COUNTED
with its standing); its rejection of the roots fails the run. A decline, time-out, exhausted bound
or error on the roots is NO VERDICT, reported, and fails nothing by itself. The run requires a
counted acceptance from every checker of the original set (leanchecker, lean4lean, con-leche,
nanoda, comparator) that Q does not disqualify, and from at least one checker, and reports how
many acceptances count. Q's controls replace one of leanchecker's own verdicts of the run with a
real run of leanchecker through the same route: a reject test answered by its acceptance of an
accept test's export disqualifies it, naming that test alone; of the accept tests it accepted, the
one it took longest on, run again limited to one second, times out, is judged incomplete and
leaves it qualified. A third control reads the comparator's own verdicts: it must refuse at least
one accept test by its axiom policy, and those verdicts read as rejections would disqualify it on
exactly those tests (it does not run when the comparator is unexercised). The arena record (`RECORD`
with the extension `arena.tsv`) has every checker's verdict, Q's judgement, time and peak RSS on
every test.

**Results on the final roots, from CI on main.** Two final-roots runs, each successful on both
architectures (PASS=62, FAIL=0 on each leg) on GitHub's hosted runners (4 CPUs, 15 GiB of memory as
`free -g` reports it): run 49777469707 at `d4b7adde95b1918bed5916798097439190f15ba3`, and run
49806536936 at `d9bbc55dbcbb784323af051886eb25521b3e0488`. Every number in the tables is from the records
those runs uploaded (`final-roots.tsv`, `final-roots.arena.tsv`), which GitHub keeps for 90 days.
Where a cell holds two values, the first is run 49777469707's and the second run 49806536936's.
"Accept" is an acceptance that counts (COUNTED). The arena columns count the checker's 238 judged
tests of 268; every checker gave at least one correct acceptance and one correct rejection, so all
eight are qualified.

On x86-64 (`ubuntu-24.04`):

| Checker | Pinned version | Verdict on the roots | Time, s | Peak RSS, KiB | Arena: wrong | Arena: incomplete |
| --- | --- | --- | --- | --- | --- | --- |
| leanchecker | Lean (version 4.35.0, x86_64-unknown-linux-gnu, commit eb6cafb7290e8bd5f2937522d8d804f58f02bafc, Release) | accept | 208.65 / 205.06 | 2180596 / 2179156 | 0 | 0 |
| lean4lean | digama0/lean4lean 396a638ba1c05439045caaefbb57d329840835bc | accept | 296.89 / 288.26 | 2161640 / 2161140 | 0 | 9 |
| con-leche | leanprover/con-leche ae1f31983ecd085c6140d0f8d433f23ee7eab72b | accept | 76.82 / 74.99 | 1559268 / 1561204 | 0 | 11 |
| nanoda | ammkrn/nanoda_lib 7aa17cf6d5aca6a298db935f5a317076db2d1e25 | accept | 22.41 / 22.51 | 1520988 / 1540824 | 0 | 4 |
| kefir | DmitryKorolev/kefir 9f2ddbe16f394b36112cb49e52bdf50e9b95d824 | NO VERDICT: error (exit 3) (internal_error (internal.allocation) after 6874 of 25683 declarations) | 42.58 / 46.48 | 7221304 / 7221236 | 0 | 0 |
| nano-lean | sdiehl/nano-lean cd5f470d6be6cd921842e9d119eaa60cf89604ae | accept | 4.22 / 4.43 | 2142412 / 2115060 | 0 | 0 |
| Tenet | keithadler/tenet 50464880ee2ac902f0a44b7ced3a0a9b51a52363 | accept | 81.68 / 83.84 | 3100360 / 3090292 | 0 | 1 |
| comparator | lake comparator (Lake version 5.0.0-src+eb6cafb (Lean version 4.35.0)) | accept | 214.39 / 211.31 | 1115944 / 1116168 | 0 | 3 |

On aarch64 (`ubuntu-24.04-arm`):

| Checker | Pinned version | Verdict on the roots | Time, s | Peak RSS, KiB | Arena: wrong | Arena: incomplete |
| --- | --- | --- | --- | --- | --- | --- |
| leanchecker | Lean (version 4.35.0, aarch64-unknown-linux-gnu, commit eb6cafb7290e8bd5f2937522d8d804f58f02bafc, Release) | accept | 134.15 / 146.97 | 2130608 / 2138420 | 0 | 0 |
| lean4lean | digama0/lean4lean 396a638ba1c05439045caaefbb57d329840835bc | accept | 191.10 / 201.92 | 2150224 / 2145220 | 0 | 9 |
| con-leche | leanprover/con-leche ae1f31983ecd085c6140d0f8d433f23ee7eab72b | accept | 49.59 / 52.62 | 1562068 / 1561972 | 0 | 10 |
| nanoda | ammkrn/nanoda_lib 7aa17cf6d5aca6a298db935f5a317076db2d1e25 | accept | 11.55 / 12.34 | 1537624 / 1545768 | 0 | 4 |
| kefir | DmitryKorolev/kefir 9f2ddbe16f394b36112cb49e52bdf50e9b95d824 | NO VERDICT: error (exit 3) (internal_error (internal.allocation) after 6874 of 25683 declarations) | 29.07 / 31.61 | 7220520 / 7220492 | 0 | 0 |
| nano-lean | sdiehl/nano-lean cd5f470d6be6cd921842e9d119eaa60cf89604ae | accept | 1.68 / 1.87 | 1999132 / 2076188 | 0 | 0 |
| Tenet | keithadler/tenet 50464880ee2ac902f0a44b7ced3a0a9b51a52363 | accept | 42.16 / 45.16 | 2765944 / 2657824 | 0 | 1 |
| comparator | lake comparator (Lake version 5.0.0-src+eb6cafb (Lean version 4.35.0)) | accept | 145.53 / 157.35 | 1091140 / 1106680 | 0 | 3 |

The incomplete arena tests: lean4lean stops at its default fuel on nine perf tests; con-leche declines
ten tests, and on x86-64 also times out on `perf/proj-app-lazy-delta`; nanoda declines four; Tenet
exits 139 on `perf/magma-list-deep-n36`; the comparator's axiom policy refuses three tests its
kernel accepts.

Checkers with no verdict on the roots:

- **kefir**: it runs and is qualified on the arena, but on the roots it stops with
  `internal.allocation` (exit 3) after 6874 of 25683 declaration records, on both architectures,
  under the 12 GiB address-space limit. It neither accepts nor rejects them. How much memory it
  would need is not recorded. Control X does not run on it, since it did not accept the honest
  roots.
- **FrankenLean**: it is not one of the runner's eight checkers, so neither run holds a result for
  it: its verdict, time, peak RSS and arena qualification are not recorded. It is built for Lean
  v4.36.0 and refuses the roots' v4.35.0 `.olean` at the header, and it reads no `lean4export`
  stream (above).

So seven of the nine checkers [R-0762](../../ROADMAP.md#r-0762) names accept the roots on both
architectures: the original five, and two of the four added on 2026-12-14 (nano-lean and Tenet).
Whether slice 0's closure needs all four added checkers to accept is an
[open owner question](../../docs/decisions.md#decided-2026-12-14-more-lean-checkers); this record
does not answer it.

**A third run, at `58bff04f4`, and its reuse for `553c972e9`.** Final-roots run 50396879379 (event `push`,
main at `58bff04f41546b830a7ddd7d074121abeb406e99`) ended `success` on both legs, `ubuntu-24.04` (x86-64)
and `ubuntu-24.04-arm` (aarch64), each with `PROOF-FINAL-ROOTS: PASS=66 FAIL=0` (the two runs above report
62). From its logs, on each leg: the counted acceptances are 7 of 8 (leanchecker, lean4lean, con-leche,
nanoda, comparator, nano-lean, Tenet), and the required set (the original five, none disqualified) is
among them; kefir gives no verdict (`internal.allocation`, exit 3, after 6874 of 25892 declarations, under
the same 12 GiB limit); Q qualifies all eight on the 238 judged tests with 0 wrong and the incomplete
counts of the tables above; and every check of the runner passes (`FAIL=0`), its controls included. Times and peak RSS are in that run's uploaded records and are not copied
here. This record is written against main at `553c972e9`. `git diff --stat 58bff04f4 553c972e9` lists
seven files: `.github/workflows/slice0-exhaustive.yml`, `ISSUES.tsv`, `ROADMAP.md`,
`changelog.d/2026-12-19-slice0-wrong-compiler-5.md`, `docs/slice0/WRONG_COMPILER.md`,
`scripts/checks/compiler/wrong_compiler.lean` and `scripts/checks/lib/slice0_common.sh`. The job builds the
libraries `ConcreteSpec`, `ConcreteSpecEvidence` and `Concrete` in the `rootcheck` shell and runs
`scripts/proofs/final_roots.lean`; none of the seven is a module of those libraries, a file under
`scripts/proofs`, a Nix input or `final-roots.yml` (`wrong_compiler.lean` is a script outside every
`lean_lib`), so the roots, their export and the checkers are the same at `553c972e9`, and the run stands
for it. A change to any of those inputs needs a new run.

**Pending, owner questions:** kefir's missing verdict and FrankenLean, which no run checks, stay as above;
whether closure needs all four added checkers to accept is the owner's to decide.

Each checker run on the roots and the controls is limited to 12 GiB of address space (`prlimit --as`, `checkerMemory`), each run on an arena test to 16 GiB (`arenaMemory`).

**The reference is pinned apart from the checkout.** `final_roots/Reference.lean` states the five
roots by their propositions, proved by the producer's theorems (no `sorry`; elaborated with
warnings as errors), and restates the five propositions unfolded, checked by `rfl`. Built from the
checkout under test, it would agree with the roots on any definition weakened in that checkout, so
`final_roots/reference.golden` pins its statement closure: every declaration the five statements,
the standard axioms and the comparator's primitive constants name, transitively (definitions,
inductive types, constructors and recursors in full; theorems by their statements only, since a
proof does not change what a statement means), rendered in `theorems.lean`'s canonical
declaration form (`PROOF_MODE=statements`). The golden is one line per declaration with a 64-bit
hash of its rendering, to locate a change, and a first line with the SHA-256 of all renderings and
their number. Check S compares the file line for line, in order, so a reordered, repeated or
dropped row is refused, and the comparator runs only when S holds: with the digest or any line
differing, it gives no verdict and the run fails. The statements name the compiler's passes, so a change
to one changes the golden; `--update` rewrites it, and the diff is reviewed as a change to what
slice 0 publishes. `--check` runs only R, S and D, with no checker; the per-PR `Proof axioms` job
runs it, so a stale golden fails there and not first on main. Weakening
`Concrete.Slice0EndToEnd.SourceLCBRefines`, the source-to-LCB statement's conclusion, to its body
`∨ True` in the reference's environment (`PROOF_WEAKEN`) makes S differ at exactly that
declaration's line and the digest. The comparator cannot catch such a weakening, since the
reference and the roots would share it; the gate that hands it the reference (`challenge`) runs
the reference's export only when S holds, and the comparator takes its challenge only as the
`Challenge golden` that gate returns, a value carrying the proof that its closure is the golden's
text. The gate takes no path: the challenge's stream is the path its export returns (`exportModule`,
which returns the path it wrote and qualified). Lean's `private` is file-scoped, so inside `final_roots.lean` it is that proof field, not the
private constructor, that the type enforces. Control D is a stale digest: the golden's rows under
the weakened reference's digest, as a weakening whose 64-bit row hash collided would read. It
differs from the golden only in the digest, so a gate comparing the rows alone admits it (the run
checks the rows are the golden's); `challenge` must never invoke the export for it and must invoke
it once for the honest closure, whose challenge names the path that export returned.

**Exports are qualified by `external.sh`'s path.** `leanexport` must exit 0 with nothing on
standard error; then `external.sh qualify MODULE EXPORT ROOTS PREFIX` runs the same functions
`external.sh`'s own exports go through: `export_inventory.py meta` must name the pinned release and
format 3.1.0, and `export_inventory.py decls` of the stream must equal, byte for byte,
`theorems.lean`'s `PROOF_MODE=decls` rendering of the same names from the exported module
(`PROOF_EXPORT_ROOT`; the modules `final_roots.lean` elaborates itself are found through
`PROOF_MODULE_DIR`). The roots' stream and the reference's (the comparator's challenge) both pass
this; the roots' stream also holds every root as a theorem, declares only the standard axioms, and
carries `external.sh`'s F controls: a definition forged under unchanged statements (its body, or
an added universe parameter) is reported by the fidelity comparison. `export_inventory.py` refuses
a stream whose first record is not the metadata alone, or any record that repeats a key (readers
keeping the first and the last would read different records), or that is not of exactly its kind's
shape (`KINDS`: the keys of the record and of the objects in it, the metadata's and a definition's
reducibility hints included, none missing and none more, lists where its kind has them, and every
reference a natural number, so not `true` or `1.0`, which Python's dict identifies with 1),
or a name, level or expression index that is not a natural number (a negative one, or a fraction)
or is defined twice, or a name whose prefix is undefined; each refusal is named, with an N control
in `external.sh`. A reference to an undefined level or expression fails only when `decls` reaches it
while rendering a declaration, with a Python traceback rather than a named refusal. In a record no
declaration reaches, it is accepted and the output is unchanged. A line that is not a JSON object
fails with a traceback too. Apart from the references and the two words a reducibility hint can be
(`opaque`, `abbrev`), the shape check leaves values unchecked: the metadata's fields, the fields the
canonical form erases (binder annotations, `nondep`, `mdata` data, whose keys are not fixed either),
and the flags, which the canonical form renders by truth value, so `1` for `true` reads the same.

**Controls.** Each differs from the honest roots in the property it targets. A refusal counts only
with the reason it names, and a control is judged only for a checker whose acceptance of the
honest roots counts in this run; for a checker that accepted them without the acceptance counting
it runs and is reported, and for one that did not accept them it does not run.

| Control | Checkers | Refusal |
| --- | --- | --- |
| D: the golden's rows under a stale digest (above) | the comparator's challenge gate | no export invoked, no challenge |
| X: a root given another root's proof (the first two roots: the composed theorem's and its image step's), `.olean` form (`CorruptedProof`, added with kernel checking off) | `leanchecker --fresh`, lean4lean `--fresh` | type mismatch naming the root |
| X: the honest stream with one root's proof swapped (`export_inventory.py swap`, `external.sh`'s control) | con-leche, nano-lean, Tenet; comparator `--solution-from-export`; nanoda; kefir | con-leche, nano-lean and Tenet name the receiving root; the comparator compares the statements and axioms equal, then its kernel refuses the receiving root with a type mismatch, named; nanoda panics at a failed definitional-equality assertion (exit 101) and kefir's report rejects with a failed check at a theorem, neither naming a declaration: the stream differs from the one each accepts only in that root's proof |
| Y: the honest stream with the producer's theorems of X's two roots swapped the same way, a kernel refusal at a declaration other than a root | con-leche, nano-lean, Tenet; comparator `--solution-from-export` | each names the receiving producer theorem, as for X |
| W: `True ∨ Slice0SourceToLCB`, proved by the producer's proof injected (`WeakenedStatement`) | comparator | statement mismatch naming the root |
| A: the root proved from an axiom stating it (`NonstandardAxiom`) | comparator, nanoda, nano-lean (`--axioms`); con-leche declines (exit 2) | each names the axiom |

The comparator runs X, Y, W and A only under the challenge with which it accepts the honest stream
given by `--solution-from-export` the same way (T), so a sandbox that fails to start cannot pass
for a refusal. Every stream is exported with the producer's proofs of the roots as targets, so W's and
A's streams carry the honest roots' whole closure; each passes the metadata and declaration-fidelity
checks (the roots-as-theorems, axiom-allowlist and F checks run on the roots' stream only), and
`leanchecker --from-export` must replay it, so neither has a defect Lean's kernel finds. Lean's
kernel accepts both streams: a weakened statement and an axiom are not kernel
errors, so what targets them is the comparator's statement comparison (W) and the axiom policies
of the comparator, nanoda, nano-lean and con-leche (A). kefir's default policy refuses only axioms
with a `_native` name component and Tenet has no axiom allowlist, so neither targets A.

Enforcement: the run fails unless each checker whose acceptance of the roots counts refused every
control it targets, and each of X, Y, W and A has a counted refusal by some checker
(`controlGaps`). W's only target is the comparator, so no run passes without the comparator's
counted refusal of the weakened statement: if Q disqualified the comparator, the run would fail.
Two controls on the run's own outcomes: with the comparator's run on W replaced by its run on the
honest roots' stream, which it accepts, the check fails for W alone; with the comparator's
acceptance not counted, it fails for W alone.

Attribution: no control's refusal reasons, exit code included, hold for another control's refusal
by the same checker (the comparator's X, Y, W and A; con-leche's and nano-lean's X, Y and A;
nanoda's X and A; Tenet's X and Y), tried for every checker whose roots verdict counts, so
none of these refusals passes for another of them. Y makes this bite on X: a refusal of Y is a
kernel refusal at another declaration, with the comparator's exit code and its "Lean default kernel
rejected the solution", so X's reasons hold for it unless they name X's receiving root. That is
all the check covers: a refusal outside these controls is not tried. nanoda's and kefir's X
refusals name no declaration and would hold for Y, so they do not run Y; their X attribution rests
on the stream differing from the one each accepts only at the root.

Build the libraries, then run it on a Linux host where `bwrap` can create user and network
namespaces:

```sh
lake build ConcreteSpec ConcreteSpecEvidence Concrete
nix develop .#rootcheck --command lake env lean --run scripts/proofs/final_roots.lean RECORD.tsv
```

`.github/workflows/final-roots.yml` runs it on GitHub's `ubuntu-24.04` (x86-64) and
`ubuntu-24.04-arm` (aarch64) runners on pushes to main, on pull requests that change its inputs and
on demand, and uploads each architecture's record (commit, checker version, form, wall seconds,
peak RSS) and arena record as artifacts.

Limits of what this establishes:

- The comparator's statement comparison is only as independent as the golden's review: the
  reference is elaborated from the checkout, and S is what ties it to the reviewed record.
- The reference is elaborated outside the sandbox (it is the trusted side) and reaches the
  comparator by `--challenge-from-export`; the control solutions reach it by
  `--solution-from-export`. Only the honest roots are exported inside the sandbox, from a build made
  before it (the comparator's own `lake build` there finds it current).
- Whether Lean's kernel replays a stream can depend on the hash order of its names. `Lean.Replay`
  (behind `leanchecker --from-export` and the comparator's kernel run) adds each constant after
  the constants it names, in `NameSet` order, but not after the constants the kernel needs to
  expand a literal (`String.ofList`, `Char.ofNat`): a theorem whose check expands a string literal
  is refused when replayed before them. W and A streams exported without the producer's proofs
  hit this at
  `_private.ConcreteSpec.StageInterface.0.ConcreteSpec.StageInterface.sliceLanguage.match_15.eq_1`
  (a type mismatch, though the stream equals Lean's own); adding
  `Concrete.Memory.SSARenaming.CallPrologue` as one more export target made the same declarations
  replay. The honest roots' stream replays; a change to the roots' closure can turn this into a
  false refusal, never a false acceptance.
- `primitiveTargets` and `builtinTargets` repeat Lake's unexported lists of constants the
  comparator looks up; a constant a later toolchain adds makes the comparator refuse, so the lists
  fail closed.
- The toolchain also bundles a lean4lean, from the fork branch `Kha/lean4lean` `lean4-bundle-4.35`
  built with an older toolchain; it refuses v4.35.0 `.olean` files ("incompatible header"), so it
  can serve only the NDJSON form `lake comparator --paranoid` gives it.
- lean4lean `396a638` panics while printing a kernel error ("invalid environment extension has been
  accessed" in `ppExprWithInfos`); it still reports the declaration and exits 1, which is what the
  corrupted-proof control checks.
