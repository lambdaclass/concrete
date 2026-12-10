import ConcreteChecks.IndependentSpec.Agreement
import ConcreteChecks.IndependentSpec.Compare
import ConcreteChecks.IndependentSpec.Grammar
import ConcreteChecks.IndependentSpec.Slice0
import ConcreteChecks.IndependentSpec.Slice0Properties
import Lean.Elab.Command
import Lean.Util.CollectAxioms
import Lean.Compiler.ImplementedByAttr

/-!
# Trust audit of the independent slice-0 semantics: the environment

`scripts/proofs/axioms.sh` and the environment checks of `scripts/proofs/trust_ban.sh` read the
three libraries `ConcreteSpec`, `ConcreteSpecEvidence` and `Concrete`; `ConcreteChecks` is outside
them. This module applies those environment checks to every module of
`ConcreteChecks/IndependentSpec` in its import closure (all of them but itself), on every build:

* **Axioms** (axioms.sh; trust_ban E and D). No audited constant, of any kind, is declared as an
  axiom, and every audited constant's transitive axioms are among `propext`, `Classical.choice`
  and `Quot.sound`. This excludes `sorryAx`, `Lean.ofReduceBool`, `Lean.ofReduceNat`,
  `Lean.trustCompiler` and generated `._native.` axioms.
* **Code** (trust_ban's code-token ban). No audited constant is `@[extern]` or has
  `@[implemented_by]`, so every `#guard` and every kernel check runs the definitions as written.

What the environment does not keep is checked by `scripts/proofs/trust_ban.sh` itself, with its
own lexer and patterns, not here: the sources of the directory (this file included) do not spell a
trust word, a code word or a `decide` configuration other than a single `+kernel`, in code or in a
string literal, so an anonymous `example` proved by `decide (config := { native := true })` or
`decide +native` fails the gate; the gate builds this module; and every other module of the
directory, at any depth, must be in this module's import closure (the population check,
`scripts/proofs/indep_population.lean`, run by the gate on the files present, so a module added
later and imported nowhere fails it even when Lake replays this module from its cache).

Controls: `violations` flags an axiom declaration (`Classical.choice`), a non-standard axiom
(`Nat.succ` supplied as a dependency of `Nat.zero`), `@[extern]` (`Nat.add`) and
`@[implemented_by]` (`Array.foldlM`), each by exactly one clause, and passes `Nat.zero` with its
own axioms.
-/

namespace ConcreteChecks.IndependentSpec.Audit

open Lean Elab Command

/-- The axioms every Lean proof may use. -/
def standardAxioms : List Name := [``propext, ``Classical.choice, ``Quot.sound]

/-- The ways one constant, with transitive axioms `axioms`, breaks the audit. -/
def violations (env : Environment) (c : Name) (axioms : Array Name) : List String :=
  (match env.find? c with
    | some (.axiomInfo _) => [s!"{c} is declared as an axiom"]
    | _ => []) ++
  ((axioms.toList.filter (· ∉ standardAxioms)).map fun ax => s!"{c} depends on {ax}") ++
  (if isExtern env c then [s!"{c} is @[extern]"] else []) ++
  (if (Compiler.implementedByAttr.getParam? env c).isSome then [s!"{c} is @[implemented_by]"]
    else [])

/-- This module. -/
def self : Name := `ConcreteChecks.IndependentSpec.Audit

/-- Whether a module is one this audit covers. -/
def audited (m : Name) : Bool :=
  (`ConcreteChecks.IndependentSpec).isPrefixOf m && m != self

/- Controls (see the module docstring). -/
run_cmd do
  let env ← getEnv
  let expect (what : String) (got : List String) (n : Nat) : CommandElabM Unit :=
    unless got.length == n do throwError m!"audit control {what}: {got}"
  expect "axiom declaration" (violations env ``Classical.choice #[``Classical.choice]) 1
  expect "non-standard axiom" (violations env ``Nat.zero #[``Nat.succ]) 1
  expect "extern" (violations env ``Nat.add #[]) 1
  expect "implemented_by" (violations env ``Array.foldlM #[]) 1
  expect "clean constant" (violations env ``Nat.zero (← liftCoreM (collectAxioms ``Nat.zero))) 0

/- The audit: every constant of every audited module in the import closure. -/
run_cmd do
  let env ← getEnv
  let modules := env.header.moduleNames.filter audited
  unless modules.size == 5 do
    throwError m!"trust audit: expected the five other modules of the directory, found {modules}"
  let mut count := 0
  for (c, _) in env.constants.map₁.toList do
    let some idx := env.getModuleIdxFor? c | continue
    unless audited env.header.moduleNames[idx.toNat]! do continue
    count := count + 1
    let bad := violations env c (← liftCoreM (collectAxioms c))
    unless bad.isEmpty do throwError m!"trust audit: {bad}"
  unless count > 0 do throwError m!"trust audit: no constants found"

end ConcreteChecks.IndependentSpec.Audit
