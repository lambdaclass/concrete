import ConcreteSpec.Conformance

/-!
# Slice 1's conformance suite (R-0425, R-0499, R-0701)

The authoritative cases of slice 1's examples. Each source and manifest is the exact bytes a runner
writes to `main.con` and `Concrete.toml`; every location is a half-open byte range in one of them.

**Rule-breaking mutations (R-0499).** A case with a `base` is a one-line edit of an admitted case
(`Suite.mutationWellFormed`) that breaks exactly one rule. Each mutant is chosen so that waiving
the obligation it targets, with that obligation's ordinary effect, leaves a program every other
obligation admits:

* `use-after-move` (base `consume`): a second `let S {} = move t;` reads the moved `t`
  (`ReadAllowed`). Waived, the read consumes `t` again and nothing else is owed.
* `copy-of-linear` (base `consume-abort`): `let S {} = t;` reads linear `t` without `move`
  (`ReadAllowed`). Waived with a copy's effect, `t` is used and still live, which `abort();` allows
  (`AbortReady` asks only for use). In a returning body the live `t` would fail a second
  obligation, so the base ends in `abort();`.
* `move-of-copy` (base `byte-return`): `return move x + 22;` moves the `u8` `x` (`ReadAllowed`).
  Waived, `x` is consumed, which a `Copy` local at `return` allows.
* `live-at-return` (base `consume`): without its destructure, linear `t` is live at `return`
  (`ReturnDischarged`). The rule's two clauses, consumption of linear locals and use of every
  local, fail together here: every slice 1 read of a linear local is a `move`, so a linear local
  live at `return` is also unused. Waiving the rule admits the program.
* `unused-at-return` (base `byte-return`): the `Copy` local `x` is never read before `return`
  (`ReturnDischarged`'s use clause alone).
* `unused-before-abort` (base `consume-abort`): `t` is never used before `abort();`
  (`AbortReady`). Waived, a live linear value at `abort();` is allowed.
* `linear-wildcard` (base `consume`): `let _: S = move t;` discards a linear value
  (`WildcardPermitted`). Waived, `t` is consumed and dropped.
* `unknown-destructure` (base `fresh-destructure`): erasing `struct S {}` leaves the pattern's `S`
  undeclared (`Surface1.StructDeclared`), refused at preparation. Declaring it is the base.
* `overflow` (base `addition`): `200 + 56` has no evidence that it fits `u8` (`ProgramPermitted`).
  Under the runtime arithmetic policy, which waives exactly that evidence, the program is admitted
  and traps (`ConcreteChecks/StageInterfaces/Frontend/Slice1Mutations.lean`).
* Manifest mutants of `pinned` and `stack-budget` edit one manifest line and keep the source:
  a missing pin, a noncanonical pin, the reserved `[assumptions]` table, an alias key, a clause
  that is not a boolean and a zero stack budget each fail exactly one schema rule.

The suite has no admitted case with a predictable-policy clause set to `true`: whether a program
satisfies one is judged against R-0575's per-function facts, which slice 1 does not yet derive
(`slice1Unexercisable`). The `stack-budget` case's budget is checked against the final linked
binary (docs/decisions.md#amendment-2026-12-06-stack-budget, item 3), which is outside the Lean
semantics; its expected outcome is the program's.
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

private def admitted (id source : String) (status : Nat) : Case := ⟨id, none, source, none, .returns status⟩

/-- `return 20 + 22;`: the source of the manifest cases. -/
def additionSource : String := "fn main() -> u8 {\n  return 20 + 22;\n}\n"

def pinnedManifest : String := "language-rules-version = \"0.1\"\n"

def stackBudgetManifest : String :=
  "language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = 8_388_608\n"

def cases : List Case :=
  [admitted "zero" "fn main() -> u8 {\n  return 0;\n}\n" 0,
   admitted "ordinary-134" "fn main() -> u8 {\n  return 134;\n}\n" 134,
   admitted "maximum" "fn main() -> u8 {\n  return 255;\n}\n" 255,
   admitted "addition" additionSource 42,
   admitted "nested-addition" "fn main() -> u8 {\n  return (1 + 2) + (3 + 4);\n}\n" 10,
   admitted "copy-reuse" "fn main() -> u8 {\n  let x: u8 = 21;\n  return x + x;\n}\n" 42,
   admitted "wildcard-copy" "fn main() -> u8 {\n  let _: u8 = 1;\n  return 0;\n}\n" 0,
   admitted "byte-return" "fn main() -> u8 {\n  let x: u8 = 20;\n  return x + 22;\n}\n" 42,
   admitted "fresh-destructure" "struct S {}\nfn main() -> u8 {\n  let S {} = S {};\n  return 1;\n}\n" 1,
   admitted "consume"
     "struct S {}\nfn main() -> u8 {\n  let t: S = S {};\n  let S {} = move t;\n  return 2;\n}\n" 2,
   admitted "move-chain"
     "struct S {}\nfn main() -> u8 {\n  let t: S = S {};\n  let u: S = move t;\n  let S {} = move u;\n  return 20 + 22;\n}\n"
     42,
   admitted "two-structs"
     "struct S {}\nstruct T {}\nfn main() -> u8 {\n  let t: S = S {};\n  let u: T = T {};\n  let S {} = move t;\n  let T {} = move u;\n  return 3;\n}\n"
     3,
   ⟨"abort", none, "fn main() -> u8 {\n  abort();\n}\n", none, .aborts (src 20 25)⟩,
   ⟨"consume-abort", none,
     "struct S {}\nfn main() -> u8 {\n  let t: S = S {};\n  let S {} = move t;\n  abort();\n}\n", none,
     .aborts (src 72 77)⟩,
   ⟨"add-abort", none, "fn main() -> u8 {\n  let _: u8 = 1 + 2;\n  abort();\n}\n", none,
     .aborts (src 41 46)⟩,
   -- Refused without arithmetic evidence: the operator of the addition that may overflow.
   ⟨"overflow", some "addition", "fn main() -> u8 {\n  return 200 + 56;\n}\n", none,
     .refused (reg ⟨``ProgramPermitted, 1⟩) "addition-overflow-unproven" (src 31 32) []⟩,
   ⟨"bound-overflow", none, "fn main() -> u8 {\n  let x: u8 = 200 + 56;\n  return x;\n}\n", none,
     .refused (reg ⟨``ProgramPermitted, 1⟩) "addition-overflow-unproven" (src 36 37) []⟩,
   ⟨"right-overflow", none, "fn main() -> u8 {\n  return (1 + 2) + (200 + 56);\n}\n", none,
     .refused (reg ⟨``ProgramPermitted, 1⟩) "addition-overflow-unproven" (src 42 43) []⟩,
   ⟨"first-overflow", none, "fn main() -> u8 {\n  return (200 + 56) + (255 + 1);\n}\n", none,
     .refused (reg ⟨``ProgramPermitted, 1⟩) "addition-overflow-unproven" (src 32 33) []⟩,
   -- Ownership and disposal mutants.
   ⟨"use-after-move", some "consume",
     "struct S {}\nfn main() -> u8 {\n  let t: S = S {};\n  let S {} = move t;\n  let S {} = move t;\n  return 2;\n}\n",
     none, .refused (reg readAllowed) "moved-binding" (src 88 89) []⟩,
   ⟨"copy-of-linear", some "consume-abort",
     "struct S {}\nfn main() -> u8 {\n  let t: S = S {};\n  let S {} = t;\n  abort();\n}\n", none,
     .refused (reg readAllowed) "copy-of-linear" (src 62 63) []⟩,
   ⟨"move-of-copy", some "byte-return",
     "fn main() -> u8 {\n  let x: u8 = 20;\n  return move x + 22;\n}\n", none,
     .refused (reg readAllowed) "move-of-copy" (src 50 51) []⟩,
   ⟨"live-at-return", some "consume",
     "struct S {}\nfn main() -> u8 {\n  let t: S = S {};\n  return 2;\n}\n", none,
     .refused (reg returnDischarged) "live-linear-binding" (src 51 60) [⟨"binding", src 36 37⟩]⟩,
   ⟨"unused-at-return", some "byte-return",
     "fn main() -> u8 {\n  let x: u8 = 20;\n  return 20 + 22;\n}\n", none,
     .refused (reg returnDischarged) "unused-binding" (src 38 53) [⟨"binding", src 24 25⟩]⟩,
   ⟨"unused-before-abort", some "consume-abort",
     "struct S {}\nfn main() -> u8 {\n  let t: S = S {};\n  abort();\n}\n", none,
     .refused (reg ⟨``AbortReady, 1⟩) "unused-binding" (src 51 56) [⟨"binding", src 36 37⟩]⟩,
   ⟨"linear-wildcard", some "consume",
     "struct S {}\nfn main() -> u8 {\n  let t: S = S {};\n  let _: S = move t;\n  return 2;\n}\n", none,
     .refused (reg ⟨``WildcardPermitted, 1⟩) "discard-linear" (src 55 56) []⟩,
   -- Struct declarations, refused at preparation.
   ⟨"unknown-destructure", some "fresh-destructure",
     "fn main() -> u8 {\n  let S {} = S {};\n  return 1;\n}\n", none,
     .refused (reg Surface1.structDeclaredRule) "unknown-struct" (src 24 25) []⟩,
   ⟨"unknown-destructure-after-bind", none,
     "fn main() -> u8 {\n  let _: u8 = 0;\n  let T {} = T {};\n  return 0;\n}\n", none,
     .refused (reg Surface1.structDeclaredRule) "unknown-struct" (src 41 42) []⟩,
   -- The manifest: the language-rules pin, then slice 1's `[policy]` table.
   ⟨"pinned", none, additionSource, some pinnedManifest, .returns 42⟩,
   ⟨"missing-pin", some "pinned", additionSource, some "",
     .refused (reg Project.languagePinRule) "missing-pin" (toml 0 0) []⟩,
   ⟨"noncanonical-pin", some "pinned", additionSource, some "language-rules-version = \"0.01\"\n",
     .refused (reg Project.Manifest.languageRulesVersionValueRule) "language-rules-version-value"
       (toml 25 31) []⟩,
   ⟨"assumptions-reserved", some "pinned", additionSource,
     some "language-rules-version = \"0.1\"\n[assumptions]\n",
     .refused (reg Project.Manifest.schemaItemRule) "unknown-item" (toml 32 43) []⟩,
   -- The pin gate reads the pin first: an unsupported pin with a policy table is a pin refusal.
   ⟨"unsupported-pin-with-policy", none, additionSource,
     some "language-rules-version = \"0.2\"\n[policy]\nno-alloc = true\n",
     .refused (reg Project.languagePinRule) "unsupported-pin" (toml 25 30) []⟩,
   ⟨"stack-budget", none, additionSource, some stackBudgetManifest, .returns 42⟩,
   ⟨"policy-alias", some "stack-budget", additionSource,
     some "language-rules-version = \"0.1\"\n[policy]\nmax_stack_bytes = 8_388_608\n",
     .refused (reg Project.Manifest.policyItemRule) "unknown-policy-item" (toml 40 55) []⟩,
   ⟨"policy-clause-not-boolean", some "stack-budget", additionSource,
     some "language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = 8_388_608\nno-alloc = \"true\"\n",
     .refused (reg Project.Manifest.policyClauseValueRule) "policy-clause-value" (toml 79 85) []⟩,
   ⟨"stack-budget-zero", some "stack-budget", additionSource,
     some "language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = 0\n",
     .refused (reg Project.Manifest.maxStackBytesRule) "max-stack-bytes-value" (toml 58 59) []⟩]

/-- Slice 1's suite. -/
def suite : Suite := ⟨1, cases⟩

/-- Distinct ids, and every mutant a one-line edit of an admitted base. -/
theorem suite_wellFormed : suite.wellFormed = true := by decide

/-- The suite's refusals cite every rule slice 1 requires. That they are the refusals the Lean
semantics gives is the runner's check (`scripts/checks/compiler/slice1_driver.lean`) and, for the
mutation pairs, the kernel's (`ConcreteChecks/StageInterfaces/Frontend/Slice1Mutations.lean`). -/
theorem suite_cites_required : slice1Missing suite.refusedRules = [] := by decide

end ConcreteSpec.Conformance.Slice1
