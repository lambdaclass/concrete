# Checking what survives an implementation change

This proposal supplies acceptance cases for the [existing tasks](../../ROADMAP.md#tasks)
and the [replacement experiment](../../ROADMAP.md#proposed-acceptance-experiment-replace-an-implementation).
It adds no task, language rule, CLI, storage format or release dependency. Each case belongs to
the earliest listed consumer that has its inputs. Later proof and cache checks stay in their
existing phases. The examples specify tests to build, with no claim that the gates pass today.

## Evidence across surfaces

**R-0575 with R-0593, Slices 0–1.** Test whether the same fact means the same thing to a
reader, a JSON consumer and a policy. Reuse the [facts decision](../decisions.md#decided-project-facts-report)
and its closed statuses. Match a logical obligation by resolved declaration and clause identity
(R-0492), then compare its statement separately. Bind evidence to the precise statement, body,
dependencies, checker environment and artifact it covered. A surviving logical identity permits
comparison only. A missing or ambiguous match must leave visible removals and additions.

For each fixture compare the judgment to both renderings, including its domain, observations,
endpoint, premises, evidence kind and coverage. Exercise policy only where one applies. Use
the existing [Slice 0 examples](../slice0/README.md#refused-programs),
[native controls](../../ConcreteChecks/NativeImage/RunControls.lean) and
[Slice 1 observation proofs](../../ConcreteSpec/Proofs/Observe.lean) as separate inputs.

| Input or single change | Required observation |
| --- | --- |
| Build the overflow fixture through the public checked route, then inspect the test-only trap route | The first is refused without publishing an image. A trap on the second cannot count as an admitted overflow on the first |
| Pair the full diagnostic control with the ten-byte signal prefix outside the delivery premise | Keep the premise on delivery and show the prefix as a possible execution outside it. Removing the premise from either rendering fails the comparison |
| Use a Slice 1 evaluator run with too little fuel and one with sufficient fuel | The former gives no divergence evidence. Cite the separate termination result when claiming completion |
| Keep the stack fact but swap an image receipt for a different backend or image | Reject the substituted evidence. A stack bound alone cannot discharge behavioral refinement or establish available host stack |
| Feed a sample, an exhausted finite model, an interrupted exploration and a checked theorem to the evidence consumer when supported | Preserve method and scope. Exhaustion covers only that model. Without a checked transfer, none of the first three establishes a universal program theorem |

Use R-0494 for the later cross-surface verdict check. Unsupported inputs stay visible as gaps.
A comparison passes only if it catches a planted omission as well as accepting the intact pair.

## Contract comparison

**R-0201, Slices 10–11.** Extend the [audit cases](LANGUAGE_AND_COMPILER_ENHANCEMENTS.md#comp-assurance-diff)
using [validated summaries](compiler-architecture/05-semantic-query-db-and-audit-diff.md)
from R-0556/R-0735. R-0473 supplies the typed contract where available. Respect OD39 and
leave private facts unavailable at a public boundary unless supported by that interface.

For a matched clause compare the old and new admissible inputs and environments, allowed
outcomes on those inputs, and the evidence for each. Show the changed clause and its origin.
For preservation, every old admissible case must satisfy the new requirements. On that domain,
every new outcome must satisfy the old guarantee under the same observations. Check progress
separately, since an empty outcome set satisfies inclusion. Dropping an observation requires
reporting the lost coverage before comparing any common projection.

Start with decidable cases such as finite sets, intervals and comparable bounds. For general
predicates use a checked implication or a validated counterexample. A changed expression with
neither leaves preservation unresolved. A changed premise list is reportable even where its
logical effect is unknown. Apply existing R-0576 policy separately from the change description.

| Base → candidate | Expected diff even if both proofs check |
| --- | --- |
| Accept lengths 0 through 8 → 1 through 8 | Lost input 0. Reversing the edit expands the domain if the guarantee is preserved |
| Count is exact on every error → only on disk-full errors | Lost coverage on interruption. Replay a partial write followed by interruption against the old clause |
| Same statement → equivalent rephrasing with both implications checked | Preserve coverage, bind fresh evidence. Remove the implications for an opaque predicate and require unresolved comparison |
| Trace claim → exit-code claim, or modeled image → intermediate program only | Name the lost observations or endpoint. A shared exit result cannot conceal either |
| Stack upper bound 8 → 12 KiB under a 16 KiB limit | Report a looser bound and continued compliance. Missing bound or changed metric gives no comparable cost delta |
| Change one imported assumption with unchanged public header | Show the changed dependency and reject stale evidence. In Phase G, R-0149 compares the incremental result with a clean check, including premises and current diagnostic spans |

**Authority at Slice 11.** R-0575 owns the declared permission and reachable grant facts.
R-0557 supplies launch bindings and R-0052 supplies handle-relative operations. Compare
permission sets, the graph of reachable objects and rights, and actual events independently.
At a generic boundary use parameter origins. At launch follow validated derivation edges to
the bound grants. Compare only within a common identity domain. A path spelling or handle
number alone cannot establish inclusion.

Give two launches the same filesystem permission and identical writes. In the second, widen
the grant from a directory containing only the output to its parent with an accessible sibling.
Require a reachability expansion with a path to that sibling even though observed writes match.
Renumber handles with a validated identity mapping and expect no expansion. Remove the mapping
and require uncertainty. Separately omit permission and omit possession. Neither case may
authorize the operation.

## Useful results and failure effects

**R-0573 fixtures, R-0585 proof labels and R-0219 adequacy checks.** Start with a bounded
scalar helper when calls and contracts exist. Restrict inputs to 0 through 8. Specify that inputs 0 through 7 succeed with
their successor and input 8 returns an error. Use a conditional success clause alone as a
deliberately weak control. An always-error implementation satisfies it on a feasible domain.
Adding the success requirement must expose input 0 as a witness. Also plant an impossible
precondition and a proof for only input 0. Require distinct findings for infeasibility, narrow
proof scope and a feasible but inadequate contract. In Phase F mutate the reviewed requirement
to truth and check that R-0219 detects the lost obligation even if the new proof is valid.
An API that intentionally permits refusal needs its own reviewed service promise.

**Mutable buffers, Slice 7 onward.** Use initialized storage. For an input of four bytes
and a failure after accepting two, publish which prefix was written, which region must be
preserved and which bytes remain unspecified on that exit. Run once with preservation of the
tail required and once with the tail explicitly unconstrained. A write to byte three must
fail only the former frame check, assuming it is otherwise authorized. Compare entry state
in the R-0524 Lean theorem under OD117. Reuse a checked range with an equal-length changed
buffer and require fresh evidence for any content claim even if bounds still hold. This
fixture leaves R-0713 and error-path initialization semantics open.

## File-copy controls

**R-0717, Slice 11.** Feed these cases to the [existing simulator](LANGUAGE_AND_COMPILER_ENHANCEMENTS.md#lang-dst)
and R-0586 evaluator. Use two variants of the write phase in the optional replacement
experiment, one byte per request and a buffered writer. Ordinary fault tests can run with
one writer before a second implementation or any general replacement proof exists.

Fix a stable input snapshot S, distinct already-open handles, fresh output, and a test host
with infallible close. Derive D by concatenating the prefixes actually accepted in the
host responses, independently of the program cursor. Require D = S on success. On returned
failure D must be a prefix of S and any reported committed count must equal its length.
Account for both handles exactly once on either return. With positive in-range responses
and no faults the writer must succeed. For this test allow two interruptions in total and
require a returned error on the third. Each retry spends allowance and each positive write
reduces remaining bytes. Blocking forever inside a host call lies outside this fixture.

Generate all 31 sequences of length zero through four over bytes 00 and 01. At each nonempty
request branch over every positive accepted length through the request size, hard error and
interruption. End a path at return or a witnessed budget breach. Include empty input and
full acceptance. Both correct writers must pass. Compare each against the contract, allowing
different syscall counts. For paired failures inject the error after the same number of
accepted bytes, splitting a response if necessary. Keep raw events for authority and cost.

| Plant one defect | Minimal discriminating case | Expected finding |
| --- | --- | --- |
| Advance by requested length | Request two bytes, accept one, report success | Incomplete output and wrong count |
| Restart at offset zero | Input 00 01, accept one twice | Output 00 00 violates prefix and success |
| Leak on error | Fail the first write on nonempty input | Ownership refusal or outstanding handle on return |
| Widen launch authority | Empty input, wider directory binding | Additional reachable resource despite zero writes |
| Retry without limit | Interrupt three times, observe another request | Retry budget violation, no general divergence claim |
| Reset committed count | Accept one of two, then fail | Output prefix valid but reported zero differs from one |
| Refuse every request | Empty input with a cooperative host | Missing required success even though conditional correctness holds |

A static refusal counts only for its intended reason. Record that stage and skip execution
of rejected programs. If a defect is statically excluded, use the corresponding negative
fixture instead of weakening admission. An unsupported case or a harness timeout is incomplete.

**Replay controls.** Keep the obligation identity, exact subject, engine, target, environment
model, bound grants, seed and concrete choices with the witness. Shrink only while replay
preserves the failing obligation and its premises. Replay the original and reduced cases on
the Lean driver. Change one response to an impossible length and require replay drift, then
change only the subject and reject attachment as stale. Classify disagreement as a candidate
native mismatch only under matching premises and observations. R-0599 retains its separate
bounded search for failed static obligations.

**Boundaries.** Accepted bytes imply neither durability nor atomic replacement. Test close
failure after full acceptance separately when the filesystem contract specifies it. Keep
aliasing before truncation, concurrent modification and zero-progress writes outside this
workload until their behavior is specified. At Slice 12 inject allocator refusal before and
after ownership transfer and require the documented disposition of each live resource.

**Measurements.** R-0137 records the fixed corpus, target, backend, optimization level,
throughput, call count, storage bounds and assumptions. Pair proof and review costs with
the existing replacement experiment. In Phase G measure clean and incremental checks for
a body edit, a contract edit and a transitive premise edit. Compare evidence first. Report
performance separately for different contracts or environments.
