import Lean.Elab.Command
import Lean.Compiler.IR.CompilerM
import Concrete.Driver.BytesFront

/-!
# The front-end fallback ban (R-0760)

`Concrete.Driver.BuildBytes.front_total` states that on every byte sequence the front end gives a
result or a located refusal. Lean's `panic!` is a pure term that returns `default`, so that
theorem cannot exclude a panicking branch: the theorem is about the kernel value, and a panic's
value is a well-typed default. This check is about the code the compiler runs: it walks the
compiled IR (`Lean.IR.findEnvDecl`, after inlining, specialization and the `@[csimp]` and
`@[implemented_by]` substitutions) from the front end's functions (`roots`: argument admission,
the loading, manifest resolution, the lexer, the registered parser engine and its entry stage, the
surface decoder and the driver's parse), following every call (`fap`, `pap`), the Lean core's
included, and fails if

* **a panic** is reachable: a call to `panicCore` or a wrapper or specialization of it (`panic`,
  `panicWithPos`, `panicWithPosWithDecl`, which `panic!`, `unreachable!`, `assert!`, `get!`,
  `head!` and `Option.get!` reach), `outOfBounds`, or a `!` accessor whose compiled code panics
  (any callee with `!` in its name: `Array.get!InternalBorrowed`, which `xs[i]!` compiles to,
  `ByteArray.get!`, `String.get!`); or
* **a default fallback** is written: a definition of the project's libraries (`Concrete*`,
  `ConcreteSpec*`) whose compiled code is reachable and whose kernel value names
  `Inhabited.default`, other than an `Inhabited` instance itself and the closed values the
  compiler extracts (`_closed_N`), which have no branch and which common-subexpression sharing
  can attribute to an unrelated definition.

Proofs are erased from compiled code, so a definition used only inside a proof is not reached
unless the compiled code calls it. The compiler's own `unreachable` IR instruction (emitted for
branches a `False.elim` closes) is not a panic of the source and is not banned.

One exemption (`inputIndependent`), a finding: the parser table's verification, a closed value
the compiled code computes once from the fixed grammar table, reads with `xs[i]!` inside the sealed
table verifier. The check requires it to take no argument and to be reached.

Outside the roots: the diagnostic renderer (`Concrete.Refusal.render`) and the driver's refusal
conversion (`Concrete.Driver.Failure.toRefusal`) reach panics inside the Lean core's
`Lean.Name.toString` (escaping) and `Std.Format.pretty`; neither is the lexer or the parser, and
the R-0760 record names them as findings.

Controls (`#guard_msgs` below): a definition with `panic!`, one with `unreachable!`, one with
`xs[i]!` and one returning `default` in an impossible branch are each refused, naming the path;
a total definition passes.
-/

open Lean Elab Command

namespace ConcreteChecks.FrontendFallback

/-- The functions of the front end `BuildBytes.front_total` is about, as the CLI runs them. -/
def roots : List Name :=
  [``Concrete.Driver.admitArgument, ``Concrete.Driver.BuildBytes.load,
   ``Concrete.Driver.BuildBytes.loadVia, ``Concrete.Driver.Project.resolve,
   ``Concrete.Stages.Input.ofPath, ``Concrete.Lex.lexStream,
   ``Concrete.Interfaces.parserEntry, ``ConcreteSpec.StageGrammar.ParserEngine.run,
   ``ConcreteSpec.StageGrammar.sliceParser, ``Concrete.Elab.surfaceProgram,
   ``Concrete.Parse.parseForDriver]

/-- The one input-independent exemption, a finding of R-0760: the registered parser's table carries
its verification (`ConcreteSpec.StageGrammar.earlyVerification`, the table verifier of the sealed
`ConcreteSpec/Spec/TableVerifier.lean`, whose `factChecks` reads with `xs[i]!`), and the compiled
code computes it once as a closed value of the fixed grammar table, with no input. Removing the
`!` needs an edit of the sealed file. The walk does not enter it, and the check fails unless it is
a zero-parameter declaration the closure reaches. -/
def inputIndependent : List Name :=
  [Name.mkNum `_private.ConcreteSpec.StageGrammar 0 ++ `ConcreteSpec.StageGrammar.earlyVerification]

/-- The panic functions: a call to one, or to a specialization of one (`panic._at_.f.spec_n`). -/
def panicRoots : List Name :=
  [`panicCore, `panic, `panicWithPos, `panicWithPosWithDecl, `outOfBounds]

/-- A name without its `_private.<module>.0.` prefix. -/
def unprivate (n : Name) : Name :=
  match n.components with
  | `_private :: rest =>
    match rest.dropWhile (· != Name.mkNum .anonymous 0) with
    | _ :: tail => tail.foldl (fun acc c => acc ++ c) .anonymous
    | [] => n
  | _ => n

/-- A `!` accessor: a callee with `!` in its name (`Array.get!Internal`,
`Array.get!InternalBorrowed`, `ByteArray.get!`, `String.get!`, `List.head!`), whose compiled code
panics instead of refusing. -/
def isBangAccessor (n : Name) : Bool :=
  (unprivate n).components.any fun c => c.toString.contains '!'

/-- Whether a called IR declaration is a panic. -/
def isPanic (n : Name) : Bool :=
  isBangAccessor n || panicRoots.contains (unprivate n).getRoot

/-- The IR declarations a body calls. -/
partial def calls (b : IR.FnBody) (acc : Array Name) : Array Name :=
  match b with
  | .vdecl _ _ e k =>
    let acc := match e with
      | .fap c _ | .pap c _ => acc.push c
      | _ => acc
    calls k acc
  | .jdecl _ _ v k => calls k (calls v acc)
  | .case _ _ _ alts => alts.foldl (fun acc a => calls a.body acc) acc
  | b => if b.isTerminal then acc else calls b.body acc

/-- The compiled closure of `start`, in breadth-first order, with each node's caller. The walk does
not enter the `exempt` declarations. -/
def closure (env : Environment) (start : List Name) (exempt : List Name) :
    Except String (Array Name × NameMap Name) := do
  let mut seen : NameSet := start.foldl (·.insert ·) {}
  let mut parent : NameMap Name := {}
  let mut queue : Array Name := start.toArray
  let mut i := 0
  while h : i < queue.size do
    let n := queue[i]
    i := i + 1
    if exempt.contains n then continue
    match IR.findEnvDecl env n with
    | some (.fdecl _ _ _ body _) =>
      for c in calls body #[] do
        unless seen.contains c do
          seen := seen.insert c
          parent := parent.insert c n
          queue := queue.push c
    -- A declaration the runtime implements natively has no body to walk.
    | some _ => pure ()
    | none => if start.contains n then throw s!"{n}: no compiled code"
  return (queue, parent)

/-- The path from a root to `n`. -/
def pathTo (parent : NameMap Name) (n : Name) : List Name := Id.run do
  let mut path := [n]
  let mut cur := n
  for _ in [0:4096] do
    match parent.find? cur with
    | some p => path := p :: path; cur := p
    | none => break
  return path

/-- The kernel constant an IR declaration was compiled from: its longest prefix the environment
declares (`f._redArg`, `f._closed_0`, `f._lam_0` and `f.spec_0` come from `f`). -/
def kernelOf (env : Environment) (n : Name) : Option Name := Id.run do
  let mut k := n
  while !k.isAnonymous do
    if env.contains k then return some k
    k := k.getPrefix
  return none

/-- Whether a constant belongs to the project's libraries. -/
def isProject (n : Name) : Bool :=
  let r := (unprivate n).getRoot
  r == `Concrete || r == `ConcreteSpec

/-- Whether an IR declaration is a closed value the compiler extracted (`f._closed_0`). -/
def isClosed (n : Name) : Bool :=
  n.components.any fun c => c.toString.startsWith "_closed"

/-- Whether a constant's type is an `Inhabited` instance. -/
def isInhabitedInstance (info : ConstantInfo) : Bool :=
  info.type.getForallBody.isAppOf ``Inhabited

/-- The check: no panic and no written default fallback in the compiled closure of `start`. -/
def check (start : List Name) (project : Name → Bool := isProject) (exempt : List Name := []) :
    CoreM Unit := do
  let env ← getEnv
  let (nodes, parent) ← match closure env start exempt with
    | .ok r => pure r
    | .error e => throwError "front-end fallback ban: {e}"
  for n in exempt do
    unless nodes.contains n do
      throwError "front-end fallback ban: the exemption {n} is not reached"
    match IR.findEnvDecl env n with
    | some (.fdecl _ params _ _ _) =>
      unless params.isEmpty do
        throwError "front-end fallback ban: the exemption {n} takes arguments, so it may depend on the input"
    | _ => throwError "front-end fallback ban: the exemption {n} has no compiled body"
  let route (n : Name) : String := " → ".intercalate ((pathTo parent n).map toString)
  if let some bad := nodes.find? isPanic then
    throwError "front-end fallback ban: a panic is reachable: {route bad}"
  for n in nodes do
    -- A `_closed_N` declaration is a closed value the compiler extracted and may share between
    -- definitions by common subexpressions (`.literal false` and `Test`'s derived default); it
    -- has no branch, so it is no fallback.
    if !project n || isClosed n then continue
    let some k := kernelOf env n | continue
    let some info := env.find? k | continue
    if isInhabitedInstance info then continue
    let some value := info.value? (allowOpaque := true) | continue
    if value.getUsedConstants.contains ``Inhabited.default then
      throwError "front-end fallback ban: {k} returns a default fallback, reached by {route n}"

/-- `#frontend_fallback_ban [n, ...]` runs the check from the named roots, counting the
controls' own namespace as project code. -/
elab "#frontend_fallback_ban " "[" names:ident,* "]" : command => do
  let names ← names.getElems.toList.mapM fun n => liftCoreM (realizeGlobalConstNoOverloadWithInfo n.raw)
  liftCoreM (check names fun n => isProject n || (unprivate n).getRoot == `ConcreteChecks)

/-- `#frontend_fallback_ban [n, ...] except [e, ...]` runs it with the named exemptions. -/
elab "#frontend_fallback_ban " "[" names:ident,* "]" " except " "[" exempt:ident,* "]" :
    command => do
  let resolve (n : Ident) := liftCoreM (realizeGlobalConstNoOverloadWithInfo n.raw)
  let names ← names.getElems.toList.mapM resolve
  let exempt ← exempt.getElems.toList.mapM resolve
  liftCoreM (check names (fun n => isProject n || (unprivate n).getRoot == `ConcreteChecks) exempt)

/-- The production front end. -/
elab "#frontend_fallback_ban_production" : command =>
  liftCoreM (check roots (exempt := inputIndependent))

#frontend_fallback_ban_production

/-! ## Controls -/

def plantedPanic (n : Nat) : Nat := if n < 3 then n else panic! "planted"

def plantedUnreachable (n : Nat) : Nat := if n < 3 then n else unreachable!

def plantedIndex (xs : Array Nat) : Nat := xs[0]!

def plantedDefault (xs : List Nat) : Nat :=
  match xs with
  | x :: _ => x
  | [] => default

def total (xs : List Nat) : Nat := xs.foldl (· + ·) 0

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.plantedPanic → panic._at_.Lean.SubExpr.Pos.head.spec_0 -/
#guard_msgs in
#frontend_fallback_ban [plantedPanic]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.plantedUnreachable → panic._at_.Lean.SubExpr.Pos.head.spec_0 -/
#guard_msgs in
#frontend_fallback_ban [plantedUnreachable]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.plantedIndex → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [plantedIndex]

/-- error: front-end fallback ban: ConcreteChecks.FrontendFallback.plantedDefault returns a default fallback, reached by ConcreteChecks.FrontendFallback.plantedDefault -/
#guard_msgs in
#frontend_fallback_ban [plantedDefault]

#frontend_fallback_ban [total]

/-! The exemption admits only a reached declaration without arguments. -/

def plantedTable : Array Nat := #[1, 2, 3]

def plantedClosed : Nat := plantedTable[5]!

def usesClosed (n : Nat) : Nat := n + plantedClosed

def usesIndex (xs : Array Nat) : Nat := plantedIndex xs + 1

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.usesClosed → ConcreteChecks.FrontendFallback.plantedClosed → ConcreteChecks.FrontendFallback.plantedClosed._closed_0 → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [usesClosed]

#frontend_fallback_ban [usesClosed] except [plantedClosed]

/-- error: front-end fallback ban: the exemption ConcreteChecks.FrontendFallback.plantedIndex takes arguments, so it may depend on the input -/
#guard_msgs in
#frontend_fallback_ban [usesIndex] except [plantedIndex]

/-- error: front-end fallback ban: the exemption ConcreteChecks.FrontendFallback.plantedClosed is not reached -/
#guard_msgs in
#frontend_fallback_ban [total] except [plantedClosed]

end ConcreteChecks.FrontendFallback
