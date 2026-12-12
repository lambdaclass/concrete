import Lean.Elab.Command
import Lean.Compiler.IR.CompilerM
import Concrete.Driver.BytesFront

/-!
# The front-end fallback ban (R-0760)

`Concrete.Driver.BuildBytes.front_total` states that on every byte sequence the front end gives a
result or a located refusal. Lean's `panic!` is a pure term that returns `default`, so that
theorem cannot exclude a panicking branch: the theorem is about the kernel value, and a panic's
value is a well-typed default. This check is about the code the compiler runs. It walks the
compiled IR (`Lean.IR.findEnvDecl`, after inlining, specialization and the `@[csimp]` and
`@[implemented_by]` substitutions) from the front end's functions (`roots`: argument admission,
the loading, manifest resolution, the lexer, the registered parser engine and its entry stage, the
surface decoder and the driver's parse), following every call (`fap`, `pap`), the Lean core's
included, closed values (`_closed_N`) included, and fails if

* **a panic** is called from a reached declaration: `panicCore` or a wrapper or specialization of
  it (`panic`, `panicWithPos`, `panicWithPosWithDecl`, which `panic!`, `unreachable!`, `assert!`,
  `get!`, `head!` and `Option.get!` reach), `outOfBounds`, or a `!` accessor whose compiled code
  panics (any callee with `!` in its name: `Array.get!InternalBorrowed`, which `xs[i]!` compiles
  to, `ByteArray.get!`, `String.get!`). Every calling edge is checked, not only the first path to
  a callee; or
* **a default fallback** is written: a definition of the project's libraries (`Concrete*`,
  `ConcreteSpec*`), other than an `Inhabited` instance, whose kernel value names
  `Inhabited.default` and which the compiled code reaches. Reached here means: the kernel
  constant an IR declaration was compiled from (`f` for `f._closed_0`, `f._redArg`, `f.spec_0`),
  or a definition the kernel value of a reached project definition names (theorems excluded), and
  so on. The kernel walk is what catches a helper the IR no longer calls: an `@[inline]` one, or a
  zero-argument constant the compiler folded into its caller.

Proofs are erased from compiled code; theorems are not walked. The compiler's own `unreachable`
IR instruction (emitted for branches a `False.elim` closes) is not a panic of the source and is not
banned.

Two admitted accesses (`boundedAccesses`), a finding: the registered parser's table carries its
verification (`ConcreteSpec.StageGrammar.earlyVerification`), which runs the sealed table
verifier (`ConcreteSpec/Spec/TableVerifier.lean`; removing a `!` needs an edit of the sealed
file). Its `factChecks` reads `groups[a]!` and its `Layout.cellChecks` reads `groups[n]!`. Each
admission names the exact IR declarations compiled from that definition that make the call (one
specialization of `Array.mapMUnsafe.map` at `factChecks`; two of `List.flatMapTR.go` at
`cellChecks`), the callee (`Array.get!InternalBorrowed`), and a theorem
(`Concrete.Driver.factChecks_checked`, `Concrete.Driver.cellChecks_checked`) stating that the
definition equals the same value with the bounds-checked access, on every input. Every other
calling edge of a panic stays refused. The check fails if a named call is not reached, if a named
declaration does not call the callee exactly once or is not compiled from the definition, or if
the theorem is not an equation of that definition with a right side free of `!` accessors,
`panic` and `Inhabited.default`. Nothing else is exempt; closed values are walked like any
declaration.

Outside the roots: the diagnostic renderer (`Concrete.Refusal.render`) and the driver's refusal
conversion (`Concrete.Driver.Failure.toRefusal`) reach panics inside the Lean core's
`Lean.Name.toString` (escaping) and `Std.Format.pretty`; neither is the lexer or the parser, and
the R-0760 record names them as findings.

Controls (`#guard_msgs` below): a definition with `panic!`, one with `unreachable!`, one with
`xs[i]!`, one returning `default` in an impossible branch, one calling an `@[inline]` helper that
returns `default`, one using a zero-argument constant that is `default`, and one using a closed
out-of-bounds read are each refused, naming the path; a total definition passes; and the
exception's conditions (reached, called once, compiled from its definition, a theorem of that
definition without `!`) each refuse a planted exception violating only that one.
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

/-- One admitted `!` access: the kernel definition it is written in (`site`), the accessor its
compiled code calls (`callee`), the IR declarations compiled from `site` that make that call
(`callers`: the compiler can copy one source access into several specializations), and the theorem
(`bound`) stating that `site` equals a term without `!` accessors, so the access never takes its
fallback. -/
structure BoundedAccess where
  callers : List Name
  callee : Name
  site : Name
  bound : Name

/-- The admitted accesses, a finding of R-0760: the sealed table verifier's two `!` reads, which
the registered parser's table verification runs: `groups[a]!` in `factChecks` (in bounds by
`Concrete.Driver.factChecks_checked`) and `groups[n]!` in `Layout.cellChecks` (in bounds by
`Concrete.Driver.cellChecks_checked`, compiled into two specializations of `List.flatMapTR.go`). -/
def boundedAccesses : List BoundedAccess :=
  let cells := Name.mkNum `_private.Init.Data.List.Impl 0 ++
    `List.flatMapTR.go._at_.ConcreteSpec.GrammarVerification.Layout.cellChecks.spec_2
  [{ callers := [Name.mkNum `_private.Init.Data.Array.Basic 0 ++
       `Array.mapMUnsafe.map._at_.ConcreteSpec.GrammarVerification.factChecks.spec_2]
     callee := `Array.get!InternalBorrowed
     site := ``ConcreteSpec.GrammarVerification.factChecks
     bound := ``Concrete.Driver.factChecks_checked },
   { callers := [cells, Name.mkNum `_private.Init.Data.List.Impl 0 ++ `List.flatMapTR.go._at_ ++
       cells ++ `spec_2]
     callee := `Array.get!InternalBorrowed
     site := ``ConcreteSpec.GrammarVerification.Layout.cellChecks
     bound := ``Concrete.Driver.cellChecks_checked }]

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
`Array.get!InternalBorrowed`, `ByteArray.get!`, `String.get!`, `List.head!`, and the kernel's
`GetElem?.getElem!`), whose compiled code panics instead of refusing. -/
def isBangAccessor (n : Name) : Bool :=
  (unprivate n).components.any fun c => c.toString.contains '!'

/-- Whether a called IR declaration is a panic. -/
def isPanic (n : Name) : Bool :=
  isBangAccessor n || panicRoots.contains (unprivate n).getRoot

/-- The IR declarations a body calls, once per call. -/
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

/-- The calls of an IR declaration (none for one the runtime implements natively). -/
def callsOf (env : Environment) (n : Name) : Array Name :=
  match IR.findEnvDecl env n with
  | some (.fdecl _ _ _ body _) => calls body #[]
  | _ => #[]

/-- The compiled closure of `start`, in breadth-first order, with each node's first caller. -/
def closure (env : Environment) (start : List Name) :
    Except String (Array Name × NameMap Name) := do
  let mut seen : NameSet := start.foldl (·.insert ·) {}
  let mut parent : NameMap Name := {}
  let mut queue : Array Name := start.toArray
  let mut i := 0
  while h : i < queue.size do
    let n := queue[i]
    i := i + 1
    if (IR.findEnvDecl env n).isNone && start.contains n then throw s!"{n}: no compiled code"
    for c in callsOf env n do
      unless seen.contains c do
        seen := seen.insert c
        parent := parent.insert c n
        queue := queue.push c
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

/-- Whether a constant is an `Inhabited` instance (its type is `Inhabited _`) or an auxiliary
definition of one (the derived `instInhabitedT.default`, the instance's value). -/
def isInhabitedInstance (env : Environment) (k : Name) : Bool :=
  let inhabited (n : Name) := (env.find? n).any fun i => i.type.getForallBody.isAppOf ``Inhabited
  inhabited k || inhabited k.getPrefix

/-- Whether `n`'s components contain `site`'s as a contiguous run: an IR declaration compiled from
`site` (`site._redArg`) or specialized at it (`g._at_.site.spec_2`). -/
def mentions (n site : Name) : Bool :=
  let xs := n.components
  let ys := site.components
  (List.range (xs.length + 1)).any fun i => (xs.drop i).take ys.length == ys

/-- The kernel walk: from `seeds`, every project definition (theorems excluded) the kernel values
of reached project definitions name, with each one's first namer. -/
def kernelClosure (env : Environment) (project : Name → Bool) (seeds : Array Name) :
    Array Name × NameMap Name := Id.run do
  let mut seen : NameSet := seeds.foldl (·.insert ·) {}
  let mut parent : NameMap Name := {}
  let mut queue := seeds
  let mut i := 0
  while h : i < queue.size do
    let k := queue[i]
    i := i + 1
    let some info := env.find? k | continue
    if info matches .thmInfo _ then continue
    let some value := info.value? (allowOpaque := true) | continue
    for c in value.getUsedConstants do
      if project c && !seen.contains c then
        seen := seen.insert c
        parent := parent.insert c k
        queue := queue.push c
  return (queue, parent)

/-- The conditions on an admitted access. -/
def checkAccess (env : Environment) (nodes : Array Name) (a : BoundedAccess) :
    Except String Unit := do
  if a.callers.isEmpty then throw s!"the admitted access in {a.site} names no caller"
  for caller in a.callers do
    unless nodes.contains caller do
      throw s!"the admitted call {caller} → {a.callee} is not reached"
    let n := (callsOf env caller).filter (· == a.callee) |>.size
    unless n == 1 do
      throw s!"the admitted caller {caller} calls {a.callee} {n} times, not once"
    unless mentions caller a.site do
      throw s!"the admitted caller {caller} is not compiled from {a.site}"
  let some (.thmInfo t) := env.find? a.bound
    | throw s!"the admitted access's bound {a.bound} is not a theorem"
  let some (_, lhs, rhs) := t.type.getForallBody.eq?
    | throw s!"the bound {a.bound} is not an equation"
  unless lhs.getAppFn.constName? == some a.site do
    throw s!"the bound {a.bound} is not an equation of {a.site}"
  if let some bad := rhs.getUsedConstants.find? fun c => isPanic c || c == ``Inhabited.default then
    throw s!"the bound {a.bound} states {a.site} with {bad} on its right side"

/-- The check: no panic and no written default fallback in the compiled closure of `start`,
except the `admitted` accesses. -/
def check (start : List Name) (project : Name → Bool := isProject)
    (admitted : List BoundedAccess := []) : CoreM Unit := do
  let env ← getEnv
  let fail (e : String) : CoreM Unit := throwError "front-end fallback ban: {e}"
  let (nodes, parent) ← match closure env start with
    | .ok r => pure r
    | .error e => throwError "front-end fallback ban: {e}"
  for a in admitted do
    if let .error e := checkAccess env nodes a then fail e
  let route (n : Name) : String := " → ".intercalate ((pathTo parent n).map toString)
  for n in nodes do
    for c in callsOf env n do
      if isPanic c && !admitted.any (fun a => a.callers.contains n && a.callee == c) then
        fail s!"a panic is reachable: {route n} → {c}"
  let seeds := start.toArray ++ (nodes.filterMap fun n =>
    (kernelOf env n).filter fun k => project k && !start.contains k)
  let (kernel, namer) := kernelClosure env project (seeds.foldl (fun acc k =>
    if acc.contains k then acc else acc.push k) #[])
  for k in kernel do
    unless project k do continue
    let some info := env.find? k | continue
    if info matches .thmInfo _ then continue
    if isInhabitedInstance env k then continue
    let some value := info.value? (allowOpaque := true) | continue
    if value.getUsedConstants.contains ``Inhabited.default then
      let via := " → ".intercalate ((pathTo namer k).map toString)
      fail s!"{k} returns a default fallback, reached by {via}"

/-- The controls' project: the libraries' and this namespace's own definitions. -/
def controlProject (n : Name) : Bool := isProject n || (unprivate n).getRoot == `ConcreteChecks

/-- `#frontend_fallback_ban [n, ...]` runs the check from the named roots, counting the
controls' own namespace as project code. -/
elab "#frontend_fallback_ban " "[" names:ident,* "]" : command => do
  let names ← names.getElems.toList.mapM fun n => liftCoreM (realizeGlobalConstNoOverloadWithInfo n.raw)
  liftCoreM (check names controlProject)

/-- The production front end, with its admitted accesses. -/
elab "#frontend_fallback_ban_production" : command =>
  liftCoreM (check roots (admitted := boundedAccesses))

#frontend_fallback_ban_production

/-! ## Controls -/

def plantedPanic (n : Nat) : Nat := if n < 3 then n else panic! "planted"

def plantedUnreachable (n : Nat) : Nat := if n < 3 then n else unreachable!

def plantedIndex (xs : Array Nat) : Nat := xs[0]!

def plantedDefault (xs : List Nat) : Nat :=
  match xs with
  | x :: _ => x
  | [] => default

@[inline] def inlineDefault (xs : List Nat) : Nat :=
  match xs with
  | x :: _ => x
  | [] => default

def callerOfInline (xs : List Nat) : Nat := inlineDefault xs + 1

def closedDefault : Nat := default

def callerOfClosedDefault (n : Nat) : Nat := if n < 3 then n else closedDefault

def total (xs : List Nat) : Nat := xs.foldl (· + ·) 0

def plantedTable : Array Nat := #[1, 2, 3]

def plantedClosed : Nat := plantedTable[5]!

def usesClosed (n : Nat) : Nat := n + plantedClosed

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

/-- error: front-end fallback ban: ConcreteChecks.FrontendFallback.inlineDefault returns a default fallback, reached by ConcreteChecks.FrontendFallback.callerOfInline → ConcreteChecks.FrontendFallback.inlineDefault -/
#guard_msgs in
#frontend_fallback_ban [callerOfInline]

/-- error: front-end fallback ban: ConcreteChecks.FrontendFallback.closedDefault returns a default fallback, reached by ConcreteChecks.FrontendFallback.callerOfClosedDefault → ConcreteChecks.FrontendFallback.closedDefault -/
#guard_msgs in
#frontend_fallback_ban [callerOfClosedDefault]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.usesClosed → ConcreteChecks.FrontendFallback.plantedClosed → ConcreteChecks.FrontendFallback.plantedClosed._closed_0 → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [usesClosed]

#frontend_fallback_ban [total]

/-! The admitted-access conditions. `plantedBounded` reads `xs[i]!` at a proved bound, and
`plantedBounded_checked` states it without the `!`; each refused admission below violates exactly
one condition of `checkAccess`. -/

def plantedBounded (xs : Array Nat) (i : Nat) (_h : i < xs.size) : Nat := xs[i]! + 1

theorem plantedBounded_checked (xs : Array Nat) (i : Nat) (h : i < xs.size) :
    plantedBounded xs i h = xs[i] + 1 := by
  simp [plantedBounded, getElem!_pos, h]

theorem plantedBounded_bang (xs : Array Nat) (i : Nat) (h : i < xs.size) :
    plantedBounded xs i h = xs[i]! + 1 := rfl

def plantedTwice (xs : Array Nat) (i j : Nat) (_hi : i < xs.size) (_hj : j < xs.size) : Nat :=
  xs[i]! + xs[j]!

theorem plantedTwice_checked (xs : Array Nat) (i j : Nat) (hi : i < xs.size) (hj : j < xs.size) :
    plantedTwice xs i j hi hj = xs[i] + xs[j] := by
  simp [plantedTwice, getElem!_pos, hi, hj]

def usesBoth (xs : Array Nat) (i : Nat) (h : i < xs.size) : Nat :=
  plantedBounded xs i h + plantedIndex xs

/-- The admission of `plantedBounded`'s access, with one field replaced. -/
def admitBounded (caller : Name := ``plantedBounded ++ `_redArg) (site : Name := ``plantedBounded)
    (bound : Name := ``plantedBounded_checked) : BoundedAccess :=
  { callers := [caller], callee := `Array.get!InternalBorrowed, site, bound }

theorem plantedBounded_pos (xs : Array Nat) (i : Nat) (h : i < xs.size) :
    0 < plantedBounded xs i h := by
  simp [plantedBounded]

#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject [admitBounded]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.plantedBounded → ConcreteChecks.FrontendFallback.plantedBounded._redArg → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [plantedBounded]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.usesBoth → ConcreteChecks.FrontendFallback.usesBoth._redArg → ConcreteChecks.FrontendFallback.plantedIndex → Array.get!InternalBorrowed -/
#guard_msgs in
#eval show CoreM Unit from check [``usesBoth] controlProject [admitBounded]

/-- error: front-end fallback ban: the admitted access in ConcreteChecks.FrontendFallback.plantedBounded names no caller -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [{ admitBounded with callers := [] }]

/-- error: front-end fallback ban: the admitted call ConcreteChecks.FrontendFallback.plantedBounded._redArg → Array.get!InternalBorrowed is not reached -/
#guard_msgs in
#eval show CoreM Unit from check [``total] controlProject [admitBounded]

/-- error: front-end fallback ban: the admitted caller ConcreteChecks.FrontendFallback.plantedTwice._redArg calls Array.get!InternalBorrowed 2 times, not once -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedTwice] controlProject
  [admitBounded (``plantedTwice ++ `_redArg) ``plantedTwice ``plantedTwice_checked]

/-- error: front-end fallback ban: the admitted caller ConcreteChecks.FrontendFallback.plantedBounded._redArg is not compiled from ConcreteChecks.FrontendFallback.plantedTwice -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [admitBounded (site := ``plantedTwice) (bound := ``plantedTwice_checked)]

/-- error: front-end fallback ban: the admitted access's bound ConcreteChecks.FrontendFallback.plantedBounded is not a theorem -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [admitBounded (bound := ``plantedBounded)]

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedBounded_pos is not an equation -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [admitBounded (bound := ``plantedBounded_pos)]

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedTwice_checked is not an equation of ConcreteChecks.FrontendFallback.plantedBounded -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [admitBounded (bound := ``plantedTwice_checked)]

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedBounded_bang states ConcreteChecks.FrontendFallback.plantedBounded with GetElem?.getElem! on its right side -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [admitBounded (bound := ``plantedBounded_bang)]

end ConcreteChecks.FrontendFallback
