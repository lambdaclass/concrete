import ConcreteSpec.Conformance

/-!
# Slice 1's conformance suite (R-0425, R-0499, R-0701)

The authoritative cases of slice 1's examples. Each source and manifest is the exact bytes a runner
writes to `main.con` and `Concrete.toml`; every location is a half-open byte range in one of them.

**Rule-breaking mutations (R-0499).** A case with a `base` is a one-line edit of an admitted case
(`Suite.mutationWellFormed`) that fails exactly one guard occurrence: waiving the occurrence its
first refusal reports, with that guard's ordinary effect, leaves a program every other obligation
admits. The kernel checks this for every source mutant through the producer's Core program
(`ConcreteChecks/StageInterfaces/Frontend/Slice1Mutations.lean`, `Slice1Waiver.isolated`):

* `use-after-move` (base `consume`): a second `let S {} = move t;` reads the moved `t`
  (`ReadAllowed`). Waived, the read consumes `t` again and nothing else is owed.
* `copy-of-linear` (base `consume-abort`): `let S {} = t;` reads linear `t` without `move`
  (`ReadAllowed`). Waived with a copy's effect, `t` is used and still live, which `abort();` allows
  (`AbortReady` asks only for use). In a returning body the live `t` would fail a second
  obligation, so the base ends in `abort();`.
* `move-of-copy` (base `copy-return`): `return move x;` moves the `u8` `x` (`ReadAllowed`).
  Waived, `x` is consumed, which a `Copy` local at `return` allows. (Under `return move x + 22;`
  the moved operand would carry no known value, so the addition's evidence would fail too.)
* `unused-at-return` (base `byte-return`): the `Copy` local `x` is never read before `return`
  (`ReturnDischarged`'s use clause alone).
* `unused-before-abort` (base `consume-abort`): `t` is never used before `abort();`
  (`AbortReady`). Waived, a live linear value at `abort();` is allowed.
* `linear-wildcard` (base `consume`): `let _: S = move t;` discards a linear value
  (`WildcardPermitted`). Waived, `t` is consumed and dropped.
* `overflow` (base `addition`): `200 + 56` has no evidence that it fits `u8` (`ProgramPermitted`).
  Waived, as under the runtime arithmetic policy, the program is admitted and traps.
* Manifest mutants of `pinned` and `stack-budget` edit one manifest line and keep the source:
  the reserved `[assumptions]` table (`SchemaItemKnown`), an alias key (`SchemaItemKnown`), a
  clause that is not a boolean (`PolicyClauseValueAccepted`) and a zero stack budget
  (`MaxStackBytesAccepted`). The kernel checks for each that waiving exactly the guard occurrence
  its refusal reports gives a manifest the decoder accepts
  (`ConcreteChecks/Conformance/Slice1ManifestMutations.lean`, `ManifestWaiver.isolated`).

**Refusals no one-line edit isolates in slice 1.** Four refused cases have no base, because no
slice 1 program or manifest fails their obligation alone:

* `live-at-return`: a linear local live at `return` fails `ReturnDischarged`'s consumption clause,
  and also its use clause. Slice 1's structs are empty and linear, so every read of a linear local
  is a `move`, which consumes it: a live linear local is an unused one. The kernel checks that
  waiving the consumption clause leaves the use clause failing on the same binding
  (`live_at_return_not_isolated`).
* `unknown-destructure`: every slice 1 struct name is read at least twice (a value is built by
  `S {}` and then destructured or annotated), so an undeclared struct
  (`Surface1.StructDeclared`) fails at every reference, and renaming one reference instead makes
  the types disagree.
* `missing-pin` and `noncanonical-pin`: the pin selects the whole schema, so a manifest without an
  acceptable pin has no schema to be read with. On these fixtures the kernel checks that waiving
  the pin gate selects no version (`missing_pin_not_isolated`), and that waiving the pin value
  rule leaves a document without a pin, which the pin gate refuses
  (`noncanonical_pin_not_isolated`). The plain refusal `unsupported-pin-with-policy` is checked
  the same way (`unsupported_pin_not_isolated`).

The suite has no admitted case with a predictable-policy clause set to `true`: whether a program
satisfies one is judged against R-0575's per-function facts, which slice 1 does not yet derive
(`slice1Unexercisable`). The `stack-budget` base writes the clause `no-alloc = false`, which
requires nothing. Its budget is checked against the final linked binary
(docs/decisions.md#amendment-2026-12-06-stack-budget, item 3), which is outside the Lean semantics;
its expected outcome is the program's.
-/

namespace ConcreteSpec.Conformance.Slice1
open ConcreteSpec.Core (RuleId RegisteredRule registeredRules)
open ConcreteSpec.Conformance

/-- A registered rule, checked by `decide` where it is written. -/
abbrev reg (rule : RuleId) (registered : rule ∈ registeredRules := by decide) : RegisteredRule :=
  ⟨rule, registered⟩

private def src (start stop : Nat) : Span := ⟨.source, start, stop⟩
private def toml (start stop : Nat) : Span := ⟨.manifest, start, stop⟩

private def readAllowed : RuleId := ⟨``Core.OwnershipRule.ReadAllowed, 1⟩
private def returnDischarged : RuleId := ⟨``Core.OwnershipRule.ReturnDischarged, 1⟩

/-- An admitted source case without a manifest. -/
private def admitted (id source : String) (status : Nat) : Case :=
  ⟨id, none, source, none, none, .returns status⟩

/-- A source case refused without a manifest; `base` names the admitted case it edits. -/
private def refused (id : String) (base : Option String) (source : String) (expect : Expectation) :
    Case :=
  ⟨id, base, source, none, none, expect⟩

/-- `return 20 + 22;`: the source of the manifest cases. -/
def additionSource : String := r"fn main() -> u8 {
  return 20 + 22;
}
"

/-- A case whose manifest the decoder refuses; the source is `additionSource`. -/
private def manifestRefused (id : String) (base : Option String) (manifest : String)
    (expect : Expectation) : Case :=
  ⟨id, base, additionSource, some manifest, none, expect⟩

def pinnedManifest : String := "language-rules-version = \"0.1\"\n"

def stackBudgetManifest : String :=
  "language-rules-version = \"0.1\"\n[policy]\nno-alloc = false\nmax-stack-bytes = 8_388_608\n"

def cases : List Case :=
  [admitted "zero" r"fn main() -> u8 {
  return 0;
}
" 0,
   admitted "ordinary-134" r"fn main() -> u8 {
  return 134;
}
" 134,
   admitted "maximum" r"fn main() -> u8 {
  return 255;
}
" 255,
   admitted "addition" additionSource 42,
   admitted "nested-addition" r"fn main() -> u8 {
  return (1 + 2) + (3 + 4);
}
" 10,
   admitted "copy-reuse" r"fn main() -> u8 {
  let x: u8 = 21;
  return x + x;
}
" 42,
   admitted "wildcard-copy" r"fn main() -> u8 {
  let _: u8 = 1;
  return 0;
}
" 0,
   admitted "byte-return" r"fn main() -> u8 {
  let x: u8 = 20;
  return x + 22;
}
" 42,
   admitted "copy-return" r"fn main() -> u8 {
  let x: u8 = 20;
  return x;
}
" 20,
   admitted "fresh-destructure" r"struct S {}
fn main() -> u8 {
  let S {} = S {};
  return 1;
}
" 1,
   admitted "consume" r"struct S {}
fn main() -> u8 {
  let t: S = S {};
  let S {} = move t;
  return 2;
}
" 2,
   admitted "move-chain" r"struct S {}
fn main() -> u8 {
  let t: S = S {};
  let u: S = move t;
  let S {} = move u;
  return 20 + 22;
}
" 42,
   admitted "two-structs" r"struct S {}
struct T {}
fn main() -> u8 {
  let t: S = S {};
  let u: T = T {};
  let S {} = move t;
  let T {} = move u;
  return 3;
}
" 3,
   ⟨"abort", none, r"fn main() -> u8 {
  abort();
}
", none, none, .aborts (src 20 25)⟩,
   ⟨"consume-abort", none, r"struct S {}
fn main() -> u8 {
  let t: S = S {};
  let S {} = move t;
  abort();
}
", none, none, .aborts (src 72 77)⟩,
   ⟨"add-abort", none, r"fn main() -> u8 {
  let _: u8 = 1 + 2;
  abort();
}
", none, none, .aborts (src 41 46)⟩,
   -- Refused without arithmetic evidence: the operator of the addition that may overflow.
   refused "overflow" (some "addition") r"fn main() -> u8 {
  return 200 + 56;
}
" (.refused (reg ⟨``ProgramPermitted, 1⟩) "addition-overflow-unproven" (src 31 32) []),
   refused "bound-overflow" none r"fn main() -> u8 {
  let x: u8 = 200 + 56;
  return x;
}
" (.refused (reg ⟨``ProgramPermitted, 1⟩) "addition-overflow-unproven" (src 36 37) []),
   refused "right-overflow" none r"fn main() -> u8 {
  return (1 + 2) + (200 + 56);
}
" (.refused (reg ⟨``ProgramPermitted, 1⟩) "addition-overflow-unproven" (src 42 43) []),
   refused "first-overflow" none r"fn main() -> u8 {
  return (200 + 56) + (255 + 1);
}
" (.refused (reg ⟨``ProgramPermitted, 1⟩) "addition-overflow-unproven" (src 32 33) []),
   -- Ownership and disposal mutants.
   refused "use-after-move" (some "consume") r"struct S {}
fn main() -> u8 {
  let t: S = S {};
  let S {} = move t;
  let S {} = move t;
  return 2;
}
" (.refused (reg readAllowed) "moved-binding" (src 88 89) []),
   refused "copy-of-linear" (some "consume-abort") r"struct S {}
fn main() -> u8 {
  let t: S = S {};
  let S {} = t;
  abort();
}
" (.refused (reg readAllowed) "copy-of-linear" (src 62 63) []),
   refused "move-of-copy" (some "copy-return") r"fn main() -> u8 {
  let x: u8 = 20;
  return move x;
}
" (.refused (reg readAllowed) "move-of-copy" (src 50 51) []),
   refused "unused-at-return" (some "byte-return") r"fn main() -> u8 {
  let x: u8 = 20;
  return 20 + 22;
}
" (.refused (reg returnDischarged) "unused-binding" (src 38 53) [⟨"binding", src 24 25⟩]),
   refused "unused-before-abort" (some "consume-abort") r"struct S {}
fn main() -> u8 {
  let t: S = S {};
  abort();
}
" (.refused (reg ⟨``AbortReady, 1⟩) "unused-binding" (src 51 56) [⟨"binding", src 36 37⟩]),
   refused "linear-wildcard" (some "consume") r"struct S {}
fn main() -> u8 {
  let t: S = S {};
  let _: S = move t;
  return 2;
}
" (.refused (reg ⟨``WildcardPermitted, 1⟩) "discard-linear" (src 55 56) []),
   -- Refusals no one-line edit isolates in slice 1 (see the module header).
   refused "live-at-return" none r"struct S {}
fn main() -> u8 {
  let t: S = S {};
  return 2;
}
" (.refused (reg returnDischarged) "live-linear-binding" (src 51 60) [⟨"binding", src 36 37⟩]),
   refused "unknown-destructure" none r"fn main() -> u8 {
  let S {} = S {};
  return 1;
}
" (.refused (reg Surface1.structDeclaredRule) "unknown-struct" (src 24 25) []),
   refused "unknown-destructure-after-bind" none r"fn main() -> u8 {
  let _: u8 = 0;
  let T {} = T {};
  return 0;
}
" (.refused (reg Surface1.structDeclaredRule) "unknown-struct" (src 41 42) []),
   -- The manifest: the language-rules pin, then slice 1's `[policy]` table.
   ⟨"pinned", none, additionSource, some pinnedManifest, some ⟨[], none⟩, .returns 42⟩,
   -- Refusals no one-line edit isolates (see the module header).
   manifestRefused "missing-pin" none ""
     (.refused (reg Project.languagePinRule) "missing-pin" (toml 0 0) []),
   manifestRefused "noncanonical-pin" none "language-rules-version = \"0.01\"\n"
     (.refused (reg Project.Manifest.languageRulesVersionValueRule) "language-rules-version-value"
       (toml 25 31) []),
   manifestRefused "assumptions-reserved" (some "pinned")
     "language-rules-version = \"0.1\"\n[assumptions]\n"
     (.refused (reg Project.Manifest.schemaItemRule) "unknown-item" (toml 32 43) []),
   -- The pin gate reads the pin first: an unsupported pin with a policy table is a pin refusal.
   manifestRefused "unsupported-pin-with-policy" none
     "language-rules-version = \"0.2\"\n[policy]\nno-alloc = true\n"
     (.refused (reg Project.languagePinRule) "unsupported-pin" (toml 25 30) []),
   ⟨"stack-budget", none, additionSource, some stackBudgetManifest, some ⟨[], some 8388608⟩,
     .returns 42⟩,
   manifestRefused "policy-alias" (some "stack-budget")
     "language-rules-version = \"0.1\"\n[policy]\nno-alloc = false\nmax_stack_bytes = 8_388_608\n"
     (.refused (reg Project.Manifest.schemaItemRule) "unknown-item" (toml 57 72) []),
   manifestRefused "policy-clause-not-boolean" (some "stack-budget")
     "language-rules-version = \"0.1\"\n[policy]\nno-alloc = \"false\"\nmax-stack-bytes = 8_388_608\n"
     (.refused (reg Project.Manifest.policyClauseValueRule) "policy-clause-value" (toml 51 58) []),
   manifestRefused "stack-budget-zero" (some "stack-budget")
     "language-rules-version = \"0.1\"\n[policy]\nno-alloc = false\nmax-stack-bytes = 0\n"
     (.refused (reg Project.Manifest.maxStackBytesRule) "max-stack-bytes-value" (toml 75 76) [])]

/-- Slice 1's suite. -/
def suite : Suite := ⟨1, cases⟩

/-- Distinct ids, every mutant a one-line edit of an admitted base, a policy only with a
manifest, and every expected location within its fixture's bytes. -/
theorem suite_wellFormed : suite.wellFormed = true := by decide

/-- The suite's refusals cite every rule slice 1 requires. That they are the refusals the Lean
semantics gives is the runner's check (`scripts/checks/compiler/slice1_driver.lean`) and, for the
source cases, the kernel's (`ConcreteChecks/StageInterfaces/Frontend/Slice1Mutations.lean`). -/
theorem suite_cites_required : slice1Missing suite.refusedRules = [] := by decide

/-- The coverage check requires `SchemaItemKnown@4`: without the refusals citing it, it is the
one rule missing. -/
theorem coverage_requires_schemaItem :
    slice1Missing (Suite.refusedRules ⟨1, cases.filter
      (·.refusedRule? != some Project.Manifest.schemaItemRule)⟩) =
      [Project.Manifest.schemaItemRule] := by decide

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its private case constructors, once, so every importer
-- that evaluates the cases shares one realization. A private name resolves only here.
#guard_msgs (drop info) in #print axioms admitted.eq_1
#guard_msgs (drop info) in #print axioms refused.eq_1
#guard_msgs (drop info) in #print axioms manifestRefused.eq_1
#guard_msgs (drop info) in #print axioms src.eq_1
#guard_msgs (drop info) in #print axioms toml.eq_1

end ConcreteSpec.Conformance.Slice1
