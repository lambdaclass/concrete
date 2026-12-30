# Repository tooling

Paths are relative to `scripts/`.

## Proof soundness

- `proofs/axioms.sh` Checks theorem dependencies against the allowed axioms and recorded inventories.
- `proofs/external.sh` Rechecks Lean proof terms with independent implementations.
- `proofs/final_roots.lean` Re-checks slice 0's final theorem roots with eight checkers, counting a checker's acceptance only when it gives no wrong verdict on the Lean Kernel Arena's tests (`vendor/lean-kernel-arena`, `nix/arena.nix`), pins their reference statements (`proofs/final_roots/reference.golden`) and records each checker's time and peak RSS.
- `proofs/export_anchors.lean` Reads independent theorem anchors from Lean module artifacts and encodes checked-in names.
- `proofs/export_inventory.py` Checks that the export covers the declarations required for independent replay.
- `proofs/imports.lean` Reads actual import dependencies from Lean’s built modules.
- `proofs/imports.py` Checks compiled dependencies against the proof import policy.
- `proofs/indep_population.lean` Checks that every module of `ConcreteChecks/IndependentSpec`, at any depth, is in the import closure of its trust audit.
- `proofs/kernel_replay.sh` Replays built declarations in a fresh Lean kernel to catch invalid proof terms.
- `proofs/lake_tool.sh` Builds pinned checker tools in isolation so their identities are reproducible.
- `proofs/lean_lex.py` Reads Lean tokens so comments and strings cannot fool source checks.
- `proofs/lib.sh` Shares setup and controls so proof gates use consistent inputs.
- `proofs/local_identity.lean` Scans Lean declarations for dependence on local variable names and for forbidden diagnostic dependencies.
- `proofs/local_identity.py` Runs the local-variable identity and diagnostic separation scan and tests that it detects planted violations.
- `proofs/shared_build.sh` Builds the Lean workspace once per CI run and restores it in the proof jobs only when its commit, toolchain and bytes match and Lake finds every product current.
- `proofs/test_lean_lex.py` Exercises token handling to protect the source checks.
- `proofs/theorems.lean` Reads theorem and axiom dependencies from the built environment.
- `proofs/trust_ban.sh` Rejects proof shortcuts such as `sorry` and `native_decide`.
  Include this gate in every proof validation run.
- `proofs/validation-kernel-bench.sh` Times Lean kernel admission of metered lockstep checks with a Nat trie, association-list scan and array indexing.

## Specification

- `spec/f31_census.lean` Exports Lean declaration data for the census of the F31 legacy scalar representation migration.
- `spec/f31_census.py` Inventories the source files and Lean declarations affected by the F31 legacy scalar representation migration.
- `spec/f31_census_controls.py` Plants census errors to show that the inventory check catches them.
- `spec/landing_inventory.lean` Lists required spec declarations so missing obligations can be detected.
- `spec/landing_inventory.sh` Checks that inventory against the built specification.
- `spec/lean_site.lean` Reads built Lean declarations and documentation for the browsable spec.
- `spec/lean_site.py` Renders the spec pages and checks their links.
- `spec/lean_site.sh` Builds the browsable spec from checked Lean sources.
- `spec/own_control_ranges.lean` Exports ownership control locations so the fixtures can be traced.
- `spec/own_controls.py` Plants ownership mutations in disposable copies of Own.lean and checks that conformance observations reject them.
- `spec/rules.lean` Exports the rule registry from Lean so other tools see the same rules.
- `spec/rules.py` Validates the exported rule records against their schema.
- `spec/rules.sh` Runs the rule export, validation and controls together.
- `spec/rules_controls.py` Plants invalid rule records to test the validator.
- `spec/rules_validate.sh` Bounds registry validation so a stuck check fails visibly.
- `checks/spec_imports.sh` Enforces import boundaries so the spec stays independent of compiler code.

## Compiler

- `checks/compiler/build_identity.sh` Records source, toolchain and dependency identity and verifies Lake dependency checkouts against the manifest.
- `checks/compiler/f31_census.sh` Runs the F31 migration census controls on disposable inputs to verify that census defects are detected.
- `checks/compiler/import_fidelity.sh` Over every module the lakefile's targets build: no two modules export one declaration with different bodies (ISS-0085) except the listed exceptions (never between two unsealed project modules), and every equation lemma of a project definition is exported by its owner alone (the definer, or `<Root>.SealedEquations.<rest>` for a sealed definer), with planted and toolchain-bump controls. Every root is read from the project library, ahead of the package libraries on the search path, and the audit refuses a root found elsewhere; a control builds LCB's executable root (also named `Main`) after the audit and reruns it with both `Main.olean` files present.
- `checks/compiler/native_image_census.lean` R-0754 M1 opcode census, compiled with `native_image_census.toml` in its own workspace by `tests.sh gates` (the census) and `tests.sh audit` (`--kernel`): rebuilds the host target's slice-0 images through the build route and requires them equal to the committed images under `tests/golden/native_image/`, reads each committed image through the proved ELF64 reader (`Concrete.NativeImage.Elf64`), decodes its executable segments (`Concrete.NativeImage.Census`), closes reachability from the entry, reports each reachable system call's number, cross-checks boundaries, lengths and forms against `llvm-objdump`, and compares the census goldens and the generated whole-image fixtures (`ConcreteChecks/NativeImage/Fixtures.lean`, `LEBytes`) of the kernel-checked reader, fetch and entry-state controls (`ConcreteChecks/NativeImage/`); `--update` regenerates them. Controls: altered x86-64 and AArch64 code bytes change the census, an unknown encoding at the entry and a broken magic number are refused, and decoder unit controls fix the lengths of `REX.W` immediates and bare `REX` forms. `--kernel` has the kernel check the production images as `concrete verify` does, with refused alterations; `--kernel PROGRAM checked|unchecked` measures one image.
- `checks/compiler/replay_control.lean` Controls of the native build's replay comparison and retained-file check, compiled with `replay_control.toml` in its own workspace by `tests.sh rows`: the production selection must refuse a linker whose output differs between the build and its replay (LLVM and LCB) and one that overwrites an object file in either run; a build that fails for any other reason gives no answer.
- `checks/compiler/llvm_mutation_controls.py` Kernel-checks Lean counterexamples against deliberately mutated LLVM backend definitions.
- `checks/compiler/llvm_rendering.lean` Exercises LLVM text rendering to catch changes in emitted code.
- `checks/compiler/slice0_artifacts.sh` Reports native artifact sizes and checks sanitizers and stack bounds.
- `checks/compiler/slice0_bir.lean` Validates manifest BIR and LCB expectations and emits LLVM IR, LCB assembly and expected observations for the compiler tests.
- `checks/compiler/slice0_premise_table.lean` Renders the premise table so documentation can be checked against Lean.
- `checks/compiler/slice0_repro.sh` Compares independent builds to catch nondeterministic outputs.
- `checks/compiler/slice0_trusted_base.lean` Prints the compiler premises and axioms for baseline comparison.
- `checks/compiler/slice0_trusted_base.sh` Checks the premise table, axiom baseline, stage coverage and the built executable’s facts output.
- `checks/compiler/stage_coverage.lean` Checks the typed image premise inventory and evidence for each exact sealed registry field, with rejecting controls.
- `checks/compiler/mutation_controls.sh` Runs the named mutation-control legs: refusal (whole, or one shard `refusal:K/N` of its deterministic partition) and memory exhaustion (Lean only, CI jobs "Mutation controls (Lean, shard K of 2)", Linux) and the LLVM printer mutants (CI job "LLVM mutation controls", both platforms, which builds only its fixtures' import closure). The base build is the default targets, so it includes every `ConcreteChecks` module and a slow one delays this job, the `Tests` shards and the proof gates alike. `ConcreteChecks/NativeImage/CertificateFileControls.lean` therefore evaluates each image's digests and backend search once, in shared theorems its verdicts rewrite with: 2 min 40 s and 5.1 GB peak RSS for the file on the development host (2026-12-15), against 20 min 35 s and 12.2 GB when every verdict repeated them.
- `checks/compiler/memory_exhaustion_mutation.py` Rebuilds the transfer-rollback control against mutants of the committed step and of the placement sequence; each mutant must be killed by a compiling kernel refutation, with every other declaration intact.
- `checks/compiler/refusal_mutation_controls.py` Compares the working audit and supplied historical audits on each compiled pipeline mutation, checks the unreachable-statement fixture against a changed specification span, and checks backend-policy refusal controls against changed rule revisions, qualifies validator length-mismatch sites with an off-by-one mutant, and runs slice 1's waiver mutants, whose kills `checks/compiler/waiver_kill.lean` judges.
- `checks/compiler/waiver_kill.lean` Judges a waiver mutation control from the elaborated environment: it elaborates the control file command by command; for each targeted theorem `P = true` it elaborates the statement once, from the state the targeted command started in, and the same proof of `P = false` in isolation from that state (both discarded afterwards); a kill is a failing control whose declared type is that statement and whose negation is an axiom-clean theorem of exactly `P = false` for that statement's `P`, with every other command error-free, every other declaration (a targeted theorem's `where` declarations included) axiom-clean and, against a record of the unmutated file (`--record`, `--reference`), the file matching it command by command: every declaration but a targeted theorem and the constants Lean generates for a targeted command (a `where` declaration of a targeted theorem included) is the record's of the same name with the same kind, universe parameters, type and, except theorems, value, and, when the file wrote it (it has a declaration range, whatever its name), is added by a command with the same owner (the theorem it declares, else the least name it wrote); no such declaration of the record is missing whatever its name (a constant Lean generated under a name it reserves, as an equation lemma, aside), and each target's statement is the record's unless `--restated`. Records are keyed by a digest of their file and published without replacing another (`Records`, `records_control` in `refusal_mutation_controls.py`).
- `checks/compiler/tests.sh` Checks native LLVM and LCB execution against the test manifest; shards `gates` and `rows` run on x86-64 and aarch64-macos, `verify` (the `concrete verify --compiled` controls) on x86-64 and aarch64-linux, `audit` (the same controls with the Lean kernel, and the image census's kernel controls) on the same two in `kernel-audit.yml`, nightly and for every release, never on a landing (its kernel runs need more memory than the macOS runner has), `workspace` (import fidelity, stage-interface controls) on x86-64 Linux only, because those two gates check Lean sources and their imports, which are the same on every platform (coordinator ruling, 2026-12-10; the sealed files' hashes are compared by `checks/stage_interfaces.sh`, not by this shard). Each shard builds only the imports of the files its checks run; `verify` and `audit` build the driver but no emitter; `workspace` builds no driver, no emitter and no LCB executable (import fidelity builds the modules it reads), and runs under a 128 GiB address-space cap instead of 64, because Lean reserves a 1 GiB stack per thread and one stage-control module starts about 60 threads.
- `checks/lib/mutant_build.py` Builds every mutant of a mutation control in one bounded pool: each variant rebuilds the dependents of the mutated module from Lean's import graph with the options lakefile.toml gives them, and a variant that does not compile is a named failure, never a rejection.
- `checks/lib/repro_compare.py` Compares outputs by build stage to locate reproducibility failures.
- `checks/lib/slice0_common.sh` Shares Slice 0 setup and checks so compiler gates use consistent inputs.
- `checks/lib/slice0_native.sh` Builds and runs native artifacts with the intended tools and target.
- `checks/lib/slice0_sources.sh` Identifies the source inputs for repeatable Slice 0 checks.
- `checks/lib/stack_access.py` Evaluates stack addresses so measurements include accesses below the stack pointer.
- `checks/lib/stack_bound.py` Computes a stack bound from the machine instructions.
- `checks/lib/stack_measure.py` Measures stack use with GDB: the Concrete-owned code's on x86-64 Linux, and a whole run's on aarch64-linux, against the published stack fact.
- `checks/lib/stack_measure_lldb.py` Measures stack use with LLDB to check the macOS bound.
- `checks/lib/test_manifest.py` Validates test records and coverage so fixtures cannot go unnoticed.
- `checks/test_manifest.sh` Checks that every fixture is covered by the test manifest.
- `oracle/build.sh` Rebuilds the pinned oracle and compares digests to check reproducibility.
- `oracle/ci_check.sh` Fetches and smoke-tests the published oracle so CI knows it runs.
- `oracle/fetch.sh` Verifies the oracle artifact before installing it for comparisons.
- `oracle/lib.sh` Shares lock and artifact handling so oracle commands verify the same inputs.
- `oracle/publish.sh` Publishes the verified oracle for consumers to fetch.
- `oracle/run.sh` Runs a program with the pinned oracle to provide a reference result.

## CI and repository checks

- `checks/archived_references.sh` Checks for retired repository references so tooling uses the live repository.
- `checks/ci_wait.sh` Runs the CI run waiter's offline controls (`checks/lib/ci_wait_test.py`) to check its polling floor, deadline, rate-limit waits, lock and verdicts.
- `checks/doc_links.sh` Checks that Markdown files link to existing files and headings.
- `checks/external_toolchain.sh` Exercises the external checker’s toolchain isolation, cache handling and call-site scan after relative invocation.
- `checks/issues.sh` Checks the issue ledger’s structure and IDs so defects stay traceable.
- `checks/lake_packages.sh` Exercises pinned Lake dependency cache verification, cleanup and bounded-retry fetch controls offline.
- `checks/lean_threads.sh` Checks the Lean worker limit so builds respect their resource budget.
- `checks/legacy_frozen.sh` Checks the frozen tree and retention approvals to protect historical material.
- `checks/lib/ci_wait_test.py` Checks the CI run waiter against a fake `gh`, a fake clock and real flock(2) locks.
- `checks/lib/archived_references.py` Identifies retired references and recognizes historical exceptions.
- `checks/lib/bounded.sh` Applies command time limits and reports repeated timeouts as incomplete.
- `checks/lib/bounded_exec.py` Controls process groups so timed-out commands stop with their children.
- `checks/lib/doc_links.py` Resolves Markdown targets and headings to detect broken references.
- `checks/lib/fetch_lake_packages.sh` Verifies restored pinned Lake dependency checkouts against `lake-manifest.json` and refetches missing or mismatched packages with bounded retries.
- `checks/lib/gate_env.sh` Checks that gates have the expected environment and loads shared settings.
- `checks/lib/git_sandbox.sh` Clears inherited Git state so fixtures cannot change the caller’s repository.
- `checks/lib/has_match.sh` Checks for output matches while preserving command errors.
- `checks/lib/limited_exec.sh` Runs a command with resource limits so it stays within budget.
- `checks/lib/limits.sh` Shares worker limits so Lean jobs avoid oversubscribing the host.
- `checks/lib/retention.py` Checks retention rows and resolves which row governs each file.
- `checks/lib/shell_assignments.py` Parses Bash to catch declarations whose initializers can read stale values.
- `checks/lib/workflow_checks.py` Matches workflow job names to the gate inventory, checks dependency cache and retry wiring across workflows and local actions, checks each landing verdict, and fixes the kernel audit's triggers, jobs and verdict (`check_audit`).
- `checks/oracle_fetch.sh` Tests fetch failures so missing or corrupt oracle artifacts block CI.
- `checks/retention_manifest.sh` Checks that all files have a governing retention row.
- `checks/root_inventory.sh` Checks the permitted root layout so additions are deliberate.
- `checks/run.sh` Runs every required root check and reports all failures together.
- `checks/sandbox_isolation.sh` Tests that disposable Git repositories leave the caller’s repository intact.
- `checks/shared_build.sh` Runs the shared Lean build handoff offline with a fake Lean to check that stale, altered or mismatched builds are refused.
- `checks/shell_assignments.sh` Runs the Bash declaration check with passing and failing controls.
- `checks/workflow_yaml.sh` Checks workflow syntax, the landing job inventory and the controls for the required verdict.
- `ci-wait.py` Waits for one CI run by run id, SHA or branch, at most one API request per 5 minutes, and prints one result line.
- `worktree-new.sh` Gives each writer a separate checkout to prevent overlapping edits.
- `../.githooks/pre-push` Scans WIP commits for conflict markers before backup pushes.
