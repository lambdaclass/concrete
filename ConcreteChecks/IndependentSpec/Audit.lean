import ConcreteChecks.IndependentSpec.Agreement
import ConcreteChecks.IndependentSpec.Slice0Properties
import Lean.Elab.Command
import Lean.Util.CollectAxioms
import Lean.Compiler.ImplementedByAttr

/-!
# Trust audit of the independent slice-0 semantics

`scripts/proofs/axioms.sh` and `scripts/proofs/trust_ban.sh` audit the three libraries
`ConcreteSpec`, `ConcreteSpecEvidence` and `Concrete`; `ConcreteChecks` is outside both. This
module applies their checks to every module of `ConcreteChecks/IndependentSpec` other than itself,
on every build:

* **Axioms** (axioms.sh; trust_ban E and D). No audited constant, of any kind, is declared as an
  axiom, and every audited constant's transitive axioms are among `propext`, `Classical.choice`
  and `Quot.sound`. This excludes `sorryAx`, `Lean.ofReduceBool`, `Lean.ofReduceNat`,
  `Lean.trustCompiler` and generated `._native.` axioms.
* **Code** (trust_ban's code-token ban). No audited constant is `@[extern]` or has
  `@[implemented_by]`, so every `#guard` and every kernel check runs the definitions as written.
* **Sources** (trust_ban S and its code-token ban, lexically). Outside comments, the audited
  sources do not spell `sorry`, `sorryAx`, `admit`, `native_decide`, `ofReduceBool`,
  `ofReduceNat`, `trustCompiler`, `skipKernelTC` or `+native` (string literals included), nor, in
  code, `axiom`, `implemented_by`, `extern` or `unsafe`. This covers what the environment does not
  keep: an `example` is checked by the kernel and then discarded, so the axioms check cannot see
  one proved by `native_decide`. It does not check trust_ban S's other clauses (options, syntax
  extensions, meta code, imports): `ConcreteChecks` sets options and runs `#guard`.

The audited modules are exactly the `.lean` files of the directory (other than this one): a file
added there and not imported here fails the population check.

Controls: `violations` flags an axiom declaration (`Classical.choice`), a non-standard axiom
(`sorryAx` supplied as a dependency of `Nat.zero`), `@[extern]` (`Nat.add`) and
`@[implemented_by]` (`Array.foldlM`), each by exactly one clause, and passes `Nat.zero` with its
own axioms; `trustWords` flags each banned word and `+native`, a banned word inside a string, and a `'"'`
literal; it passes a code word inside a string and identifiers that only contain a banned word
(`admitted`, `externs`).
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

/-- Identifiers a trusted source never spells outside comments, string literals included
(trust_ban S). -/
def bannedWords : List String :=
  ["sorry", "sorryAx", "admit", "native_decide", "ofReduceBool", "ofReduceNat", "trustCompiler",
   "skipKernelTC"]

/-- Identifiers banned in code, outside comments and string literals (trust_ban's code-token
ban, which lets a language's keyword list spell `"extern"`). -/
def codeWords : List String := ["axiom", "implemented_by", "extern", "unsafe"]

/-- Where the scan of a source is: in code, in a string literal (after a `\` or not), in a line
comment, or in a block comment at a nesting depth. -/
inductive Mode where
  | code | string (escaped : Bool) | line | block (depth : Nat)

/-- `text` without its comments, and without the contents of its string literals unless
`keepStrings` (trust_ban reads code tokens, and for S also string literals). Nested block
comments are tracked; a `'"'` character literal would desynchronize the scan and could hide code
inside a supposed string, so `trustWords` refuses a source that spells one. -/
def strip (keepStrings : Bool) (text : String) : String :=
  let step : List Char × Mode × Option Char → Char → List Char × Mode × Option Char
    | (acc, .code, prev), c =>
      if c == '-' && prev == some '-' then (acc.drop 1, .line, none)
      else if c == '-' && prev == some '/' then (acc.drop 1, .block 1, none)
      else if c == '"' then (c :: acc, .string false, none)
      else (c :: acc, .code, some c)
    | (acc, .string true, _), c => (if keepStrings then c :: acc else acc, .string false, none)
    | (acc, .string false, _), c =>
      if c == '"' then (c :: acc, .code, none)
      else (if keepStrings then c :: acc else acc, .string (c == '\\'), none)
    | (acc, .line, _), c => if c == '\n' then (c :: acc, .code, none) else (acc, .line, none)
    | (acc, .block n, prev), c =>
      if c == '/' && prev == some '-' then
        if n == 1 then (' ' :: acc, .code, none) else (acc, .block (n - 1), none)
      else if c == '-' && prev == some '/' then (acc, .block (n + 1), none)
      else (acc, .block n, some c)
  String.ofList (text.toList.foldl step ([], .code, none)).1.reverse

/-- The whole identifiers of `text` (dotted names split at their dots). -/
def identifiers (text : String) : List String :=
  let ident (c : Char) := c.isAlphanum || c == '_' || c == '\'' || c == '.'
  (text.split (fun c => !ident c)).toList.flatMap fun w => w.toString.splitOn "."

/-- The banned words a source spells, `+native`, and a `'"'` literal (see `strip`). -/
def trustWords (text : String) : List String :=
  let withStrings := strip true text
  bannedWords.filter (identifiers withStrings).contains ++
    codeWords.filter (identifiers (strip false text)).contains ++
    (if (withStrings.splitOn "+native").length > 1 then ["+native"] else []) ++
    (if (text.splitOn "'\"'").length > 1 then ["a '\"' literal"] else [])

/-- This module. -/
def self : Name := `ConcreteChecks.IndependentSpec.Audit

/-- Whether a module is one this audit covers. -/
def audited (m : Name) : Bool :=
  (`ConcreteChecks.IndependentSpec).isPrefixOf m && m != self

/- Controls (see the module docstring). -/
run_cmd do
  let env ← getEnv
  let expect (what : String) (got : List String) (n : Nat) : CommandElabM Unit :=
    unless got.length == n do throwError "audit control {what}: {got}"
  expect "axiom declaration" (violations env ``Classical.choice #[``Classical.choice]) 1
  expect "non-standard axiom" (violations env ``Nat.zero #[``sorryAx]) 1
  expect "extern" (violations env ``Nat.add #[]) 1
  expect "implemented_by" (violations env ``Array.foldlM #[]) 1
  expect "clean constant" (violations env ``Nat.zero (← liftCoreM (collectAxioms ``Nat.zero))) 0
  for w in bannedWords ++ codeWords do
    expect s!"word {w}" (trustWords s!"x := {w} y") 1
  expect "banned word in a string" (trustWords "x := \"sorry\"") 1
  expect "code word in a string" (trustWords "x := \"extern\"") 0
  expect "banned words in comments" (trustWords "-- sorry\n/- admit /- axiom -/ extern -/ x") 0
  expect "after a comment" (trustWords "/- x -/ sorry") 1
  expect "quote literal" (trustWords "x := '\"'") 1
  expect "+native" (trustWords "by decide +native") 1
  expect "embedding" (trustWords "admitted externs sorryAxes") 0

/- The audit. -/
run_cmd do
  let env ← getEnv
  let modules := env.header.moduleNames.filter audited
  -- Population: exactly the directory's sources.
  let dir : System.FilePath := "ConcreteChecks" / "IndependentSpec"
  let files ← (← dir.readDir).filterMapM fun e => pure <|
    if e.fileName.endsWith ".lean" then some (e.fileName.dropEnd 5).toString else none
  let onDisk := files.toList.map (Name.str `ConcreteChecks.IndependentSpec) |>.filter audited
  unless onDisk.all modules.contains && modules.all (onDisk.contains ·) && !modules.isEmpty do
    throwError "audited modules {modules} differ from the directory's {onDisk}"
  -- Constants.
  let mut count := 0
  for (c, _) in env.constants.map₁.toList do
    let some idx := env.getModuleIdxFor? c | continue
    unless audited env.header.moduleNames[idx.toNat]! do continue
    count := count + 1
    let bad := violations env c (← liftCoreM (collectAxioms c))
    unless bad.isEmpty do throwError "trust audit: {bad}"
  unless count > 0 do throwError "trust audit: no constants found"
  -- Sources.
  for m in modules do
    let path := dir / s!"{m.getString!}.lean"
    let bad := trustWords (← IO.FS.readFile path)
    unless bad.isEmpty do throwError "trust audit: {path} spells {bad}"

end ConcreteChecks.IndependentSpec.Audit
