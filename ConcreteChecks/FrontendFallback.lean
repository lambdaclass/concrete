import Lean.Elab.Command
import Lean.Compiler.IR.CompilerM
import Lean.Compiler.ImplementedByAttr
import Lean.Compiler.CSimpAttr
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
* **a default fallback** is written: a definition declared in a module of the project's libraries
  (`Concrete*`, `ConcreteSpec*`; whatever its name, a private or root-level one included), other
  than an `Inhabited` instance, whose kernel value names `Inhabited.default` and which the
  compiled code reaches. Reached here means: the kernel constant an IR declaration was compiled
  from (`f` for `f._closed_0`, `f._redArg`, `f.spec_0`), or a definition the kernel value of a
  reached project definition names (theorems excluded), and so on. The kernel walk is what catches
  a helper the IR no longer calls: an `@[inline]` one, or a zero-argument constant the compiler
  folded into its caller.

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
(`Concrete.Driver.factChecks_bound`, `Concrete.Driver.cellChecks_bound`) whose statement is the
access's bound obligation, which the check generates from the definition itself (`obligations`):
for all of the definition's parameters and every binder enclosing the access, the index is valid
for the collection (for an array, below its size), where a binder that is the function parameter
of `List.map`, `List.flatMap` or `Array.map` comes with the hypothesis that it is an element of
the iterated collection and no other binder comes with any. So the theorem states the bound at
every evaluation of the site's access that `iterations`' reading covers, and no equation, alias,
hypothesis or single instance can stand in for it. That a named declaration's one call is that
access is established by elimination: the site's compiled code is its value (no
`@[implemented_by]`, `@[csimp]` replacement or `@[extern]` on the site), and the site's kernel
closure (`siteAccesses`: every definition of any module its value names, transitively, with their
`@[implemented_by]` implementations and `@[csimp]` replacements, theorems excluded) has no `!`
access but that one, so no `@[inline]` helper or library function the compiler inlines or
specializes into a declaration compiled from the site brings another. The check trusts that the
compiler builds a site's declarations from that closure only (the compiler's built-in native
implementations aside, whose panicking accessors carry a `!` in their names). Every other calling
edge of a panic stays refused. The check fails if a named call is not reached, if a named
declaration does not call the callee exactly once or is not compiled from the definition, if other
code enters code compiled from the definition that reaches a named declaration other than through
the definition's own declarations (a specialization the compiler shares with another definition,
which would run the access on that definition's arguments), if the definition is compiled from
other code than its value, if the definition has other than one `getElem!` access or its kernel
closure any other `!` access, or if the theorem does not state that obligation. The production
bounds' axioms are pinned with every `Concrete` theorem's (`scripts/proofs/axioms.sh`). Nothing
else is exempt; closed values are walked like any declaration.

Outside the roots: the diagnostic renderer (`Concrete.Refusal.render`) and the driver's refusal
conversion (`Concrete.Driver.Failure.toRefusal`) reach panics inside the Lean core's
`Lean.Name.toString` (escaping) and `Std.Format.pretty`; neither is the lexer or the parser, and
the R-0760 record names them as findings.

Controls (`#guard_msgs` below): a definition with `panic!`, one with `unreachable!`, one with
`xs[i]!`, one returning `default` in an impossible branch, one calling an `@[inline]` helper that
returns `default`, one using a zero-argument constant that is `default`, and one using a closed
out-of-bounds read are each refused, naming the path; a total definition passes. Two admissions
pass: an access at a bound the definition's callers prove (a parameter) and an access at each
element of the list a `List.map` iterates over. The exception's conditions (a caller named,
reached, called once, compiled from its definition, not entered through a shared specialization,
the definition compiled from its value (one control each for `@[implemented_by]` and
`@[csimp]`; an `@[extern]` site has none), no other `!` access in its kernel closure, a theorem,
stating the access's obligation) each refuse a planted exception violating only that one. The
kernel-closure condition's controls are the round-4 review's probe: an `@[inline]` helper's
unchecked `xs[0]!` inlined into the site's own declaration, which the admission would cover with
the bound of the site's iteration; and the same through a `@[specialize]` helper's copy
specialized at the site. The obligation condition's controls include the round-3 reviews' probes:
an equation of an unguarded access under a hypothesis its callers never prove, the bound under
such a hypothesis, a reflexive equation, an equation under `False`, an equation at the one input
where the read is out of bounds, an equation to another definition doing the same unchecked read,
and an equation whose right side writes the fallback value out; and a true bound of another list
than the one the access iterates over.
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
(`bound`) stating the access's bound obligation (`obligations`), so the access never takes its
fallback. -/
structure BoundedAccess where
  callers : List Name
  callee : Name
  site : Name
  bound : Name

/-- The admitted accesses, a finding of R-0760: the sealed table verifier's two `!` reads, which
the registered parser's table verification runs: `groups[a]!` in `factChecks` (in bounds by
`Concrete.Driver.factChecks_bound`) and `groups[n]!` in `Layout.cellChecks` (in bounds by
`Concrete.Driver.cellChecks_bound`, compiled into two specializations of `List.flatMapTR.go`). -/
def boundedAccesses : List BoundedAccess :=
  let cells := Name.mkNum `_private.Init.Data.List.Impl 0 ++
    `List.flatMapTR.go._at_.ConcreteSpec.GrammarVerification.Layout.cellChecks.spec_2
  [{ callers := [Name.mkNum `_private.Init.Data.Array.Basic 0 ++
       `Array.mapMUnsafe.map._at_.ConcreteSpec.GrammarVerification.factChecks.spec_2]
     callee := `Array.get!InternalBorrowed
     site := ``ConcreteSpec.GrammarVerification.factChecks
     bound := ``Concrete.Driver.factChecks_bound },
   { callers := [cells, Name.mkNum `_private.Init.Data.List.Impl 0 ++ `List.flatMapTR.go._at_ ++
       cells ++ `spec_2]
     callee := `Array.get!InternalBorrowed
     site := ``ConcreteSpec.GrammarVerification.Layout.cellChecks
     bound := ``Concrete.Driver.cellChecks_bound }]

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

/-- The module that declares `n`: an imported module, or the module being elaborated. -/
def moduleOf (env : Environment) (n : Name) : Name :=
  match env.getModuleIdxFor? n with
  | some i => env.header.moduleNames[i.toNat]?.getD .anonymous
  | none => env.mainModule

/-- Whether a constant is declared in a module of the project's libraries (`Concrete*`,
`ConcreteSpec*`), whatever its name: a private or root-level declaration of those modules
included. -/
def isProject (env : Environment) (n : Name) : Bool :=
  [`Concrete, `ConcreteSpec].contains (moduleOf env n).getRoot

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
def kernelClosure (env : Environment) (project : Environment → Name → Bool) (seeds : Array Name) :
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
      if project env c && !seen.contains c then
        seen := seen.insert c
        parent := parent.insert c k
        queue := queue.push c
  return (queue, parent)

/-- The iterations whose function receives only elements of their collection: `List.map f xs`,
`List.flatMap f xs` and `Array.map f xs` (four arguments each, the function third and the
collection fourth) call `f` on the elements of `xs` and on nothing else. The check trusts this
reading of the three definitions. -/
def iterations : List Name := [``List.map, ``List.flatMap, ``Array.map]

open Meta in
/-- The bound obligations of the `getElem!` accesses in `e`, closed over `args` (the site's
parameters) and the binders `binders` that enclose `e` inside the site: for each access
`coll[i]!`, `∀ args binders, valid coll i` (`valid` is the access's own validity predicate, for an
array `i < coll.size`). A binder is the function parameter of an iteration (`iterations`), which
comes with the hypothesis that it is an element of the iterated collection, or any other binder,
which comes with none; a local definition stays one (its value is walked once, where it is
written). Binders the obligation does not mention are dropped, with their hypotheses. -/
partial def obligations (args : Array Expr) (e : Expr) (binders : Array (Expr × Option Expr))
    (acc : Array Expr) : MetaM (Array Expr) := do
  match e with
  | .app .. =>
    let fn := e.getAppFn
    let xs := e.getAppArgs
    if e.isAppOfArity ``GetElem?.getElem! 8 then
      let acc ← obligations args xs[6]! binders acc
      let acc ← obligations args xs[7]! binders acc
      let goal := (mkApp2 xs[3]! xs[6]! xs[7]!).headBeta
      let mut kept : Array Expr := #[]
      for (x, h?) in binders.reverse do
        let mentioned := goal.containsFVar x.fvarId! || (← kept.anyM fun k => do
          let d ← k.fvarId!.getDecl
          return d.type.containsFVar x.fvarId! || d.value?.any (·.containsFVar x.fvarId!))
        if mentioned then
          kept := match h? with
            | some h => kept.push h |>.push x
            | none => kept.push x
      return acc.push (← mkForallFVars (args ++ kept.reverse) goal)
    if iterations.any (e.isAppOfArity · 4) then
      if let .lam n t body bi := xs[2]! then
        let acc ← obligations args xs[3]! binders acc
        return ← withLocalDecl n bi t fun x => do
          let member ← mkAppM ``Membership.mem #[xs[3]!, x]
          withLocalDeclD `h member fun h =>
            obligations args (body.instantiate1 x) (binders.push (x, some h)) acc
    xs.foldlM (fun acc a => obligations args a binders acc) (← obligations args fn binders acc)
  | .lam n t body bi =>
    withLocalDecl n bi t fun x => obligations args (body.instantiate1 x) (binders.push (x, none)) acc
  | .letE n t v body _ =>
    let acc ← obligations args v binders acc
    withLetDecl n t v fun y => obligations args (body.instantiate1 y) (binders.push (y, none)) acc
  | .mdata _ b | .proj _ _ b => obligations args b binders acc
  | _ => return acc

/-- The `!` accesses of an expression and the constants it names otherwise. An access is a
`getElem!` application (`coll[i]!`; of its arguments only the collection and the index are walked,
not the instance implementing it) or a named panic or `!` accessor (`isPanic`), which is not
walked into either. -/
partial def accessesIn (e : Expr) (st : Array String × Array Name) : Array String × Array Name :=
  match e with
  | .app .. =>
    let xs := e.getAppArgs
    if e.isAppOfArity ``GetElem?.getElem! 8 then
      accessesIn xs[7]! (accessesIn xs[6]! (st.1.push "getElem!", st.2))
    else xs.foldl (fun st a => accessesIn a st) (accessesIn e.getAppFn st)
  | .const c _ => if isPanic c then (st.1.push c.toString, st.2) else (st.1, st.2.push c)
  | .lam _ t b _ | .forallE _ t b _ => accessesIn b (accessesIn t st)
  | .letE _ t v b _ => accessesIn b (accessesIn v (accessesIn t st))
  | .mdata _ b | .proj _ _ b => accessesIn b st
  | _ => st

/-- The `!` accesses (`accessesIn`) in the kernel closure of `site`, each with the definition
written in: every definition, of any module, that `site`'s value names, transitively, including
`@[inline]` helpers and the Lean core's definitions, together with the code that replaces one in
compiled code (its `@[implemented_by]` implementation, its `@[csimp]` replacement). Theorems are
not walked. This is the code the compiler can inline or specialize into a declaration compiled
from `site`; an `@[extern]` function's native code is not walked (one that panics carries a `!`
in its name). The walk over-approximates: a `getElem!` in a type counts, and so does an instance
that implements one wherever it is named (a site that also reads `xs[i]?` names the array's
`GetElem?` instance, whose `getElem!` field calls `Array.get!Internal`), so such a site is
refused. -/
def siteAccesses (env : Environment) (site : Name) : Array (Name × String) := Id.run do
  let csimp := (Compiler.CSimp.ext.getState env).map
  let mut seen : NameSet := ({} : NameSet).insert site
  let mut queue := #[site]
  let mut found : Array (Name × String) := #[]
  let mut i := 0
  while h : i < queue.size do
    let k := queue[i]
    i := i + 1
    let some info := env.find? k | continue
    if info matches .thmInfo _ then continue
    let (accesses, named) := match info.value? (allowOpaque := true) with
      | some v => accessesIn v (#[], #[])
      | none => (#[], #[])
    found := found ++ accesses.map (k, ·)
    let replaced := (Compiler.getImplementedBy? env k).toArray ++
      ((csimp.find? k).map (·.toDeclName)).toArray
    for c in replaced ++ named do
      unless seen.contains c do
        seen := seen.insert c
        queue := queue.push c
  return found

open Meta in
/-- The conditions on an admitted access: its named callers are reached, each calls the callee
once and is compiled from the site, and code compiled from the site that reaches a named caller is
entered from other code only through the site's own declarations; the site's compiled code is its
value (no `@[implemented_by]`, `@[csimp]` replacement or `@[extern]`); the site's definition has
exactly one `getElem!` access and its kernel closure (`siteAccesses`) no other `!` access, so the
one call each named caller makes is that access, not one a helper or a library function inlined or
specialized into it; and the bound is a theorem whose statement is that access's bound obligation
(`obligations`), generated here from the site's own definition. The production bounds are theorems
of `Concrete`, whose axioms `scripts/proofs/axioms.sh` pins to the standard three. -/
def checkAccess (nodes : Array Name) (a : BoundedAccess) : MetaM (Except String Unit) := do
  let env ← getEnv
  if a.callers.isEmpty then return .error s!"the admitted access in {a.site} names no caller"
  for caller in a.callers do
    unless nodes.contains caller do
      return .error s!"the admitted call {caller} → {a.callee} is not reached"
    let n := (callsOf env caller).filter (· == a.callee) |>.size
    unless n == 1 do
      return .error s!"the admitted caller {caller} calls {a.callee} {n} times, not once"
    unless mentions caller a.site do
      return .error s!"the admitted caller {caller} is not compiled from {a.site}"
  -- Code compiled from the site that reaches an admitted caller is entered from other code only
  -- through the site's own declarations, never directly into a specialization the compiler
  -- shares with another definition (which would run the access on that definition's arguments).
  let mut reaching : NameSet := a.callers.foldl (·.insert ·) {}
  let mut grew := true
  while grew do
    grew := false
    for m in nodes do
      if !reaching.contains m && (callsOf env m).any reaching.contains then
        reaching := reaching.insert m
        grew := true
  for m in nodes do
    unless mentions m a.site do
      for n in callsOf env m do
        if reaching.contains n && mentions n a.site && kernelOf env n != some a.site then
          return .error s!"{m} enters {n}, compiled from {a.site}, other than through {a.site}"
  let some (.defnInfo site) := env.find? a.site
    | return .error s!"the admitted access's site {a.site} is not a definition"
  if (Compiler.getImplementedBy? env a.site).isSome ||
      (Compiler.CSimp.ext.getState env).map.contains a.site || isExtern env a.site then
    return .error s!"the admitted access's site {a.site} is compiled from other code than its value"
  let found ← lambdaTelescope site.value fun args body => obligations args body #[] #[]
  let #[obligation] := found
    | return .error s!"{a.site} has {found.size} getElem! accesses, not one"
  let accesses := siteAccesses env a.site
  unless accesses.size == 1 do
    let others := accesses.erase (a.site, "getElem!")
    return .error s!"{a.site} reaches other ! accesses than its own: \
      {others.toList.map fun (k, x) => s!"{x} in {k}"}"
  let some (.thmInfo t) := env.find? a.bound
    | return .error s!"the admitted access's bound {a.bound} is not a theorem"
  unless ← isDefEq t.type obligation do
    return .error s!"the bound {a.bound} does not state the bound of the access in {a.site}: \
      {← ppExpr obligation}"
  return .ok ()

/-- The check: no panic and no written default fallback in the compiled closure of `start`,
except the `admitted` accesses. -/
def check (start : List Name) (project : Environment → Name → Bool := isProject)
    (admitted : List BoundedAccess := []) : CoreM Unit := do
  let env ← getEnv
  let fail (e : String) : CoreM Unit := throwError "front-end fallback ban: {e}"
  let (nodes, parent) ← match closure env start with
    | .ok r => pure r
    | .error e => throwError "front-end fallback ban: {e}"
  for a in admitted do
    if let .error e ← (checkAccess nodes a).run' then fail e
  let route (n : Name) : String := " → ".intercalate ((pathTo parent n).map toString)
  for n in nodes do
    for c in callsOf env n do
      if isPanic c && !admitted.any (fun a => a.callers.contains n && a.callee == c) then
        fail s!"a panic is reachable: {route n} → {c}"
  let seeds := start.toArray ++ (nodes.filterMap fun n =>
    (kernelOf env n).filter fun k => project env k && !start.contains k)
  let (kernel, namer) := kernelClosure env project (seeds.foldl (fun acc k =>
    if acc.contains k then acc else acc.push k) #[])
  for k in kernel do
    unless project env k do continue
    let some info := env.find? k | continue
    if info matches .thmInfo _ then continue
    if isInhabitedInstance env k then continue
    let some value := info.value? (allowOpaque := true) | continue
    if value.getUsedConstants.contains ``Inhabited.default then
      let via := " → ".intercalate ((pathTo namer k).map toString)
      fail s!"{k} returns a default fallback, reached by {via}"

/-- The controls' project: the libraries' declarations and those of the check modules
(`ConcreteChecks*`), this one included. -/
def controlProject (env : Environment) (n : Name) : Bool :=
  isProject env n || (moduleOf env n).getRoot == `ConcreteChecks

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

end ConcreteChecks.FrontendFallback

/-- A default fallback in a private definition at a check module's root, outside every project
namespace: walked because its module is project code. -/
private def rootPrivateDefault (xs : List Nat) : Nat :=
  match xs with
  | x :: _ => x
  | [] => default

def callerOfRootPrivate (xs : List Nat) : Nat := rootPrivateDefault xs + 1

namespace ConcreteChecks.FrontendFallback

/-- error: front-end fallback ban: _private.ConcreteChecks.FrontendFallback.0.rootPrivateDefault returns a default fallback, reached by _private.ConcreteChecks.FrontendFallback.0.rootPrivateDefault -/
#guard_msgs in
#frontend_fallback_ban [callerOfRootPrivate]

#frontend_fallback_ban [total]

/-! The admitted-access conditions. `plantedBounded` reads `xs[i]!` at a bound its callers prove
(its parameter `_h`), and `plantedBounded_bound` states that access's obligation; `iterBounded`
reads `xs[i]!` at each `i` of `List.range xs.size`, and `iterBounded_bound` states its
obligation. Each refused admission below violates exactly one condition of `checkAccess`; the
round-3 reviews' probes are among them, each against `plantedIndex`'s unguarded `xs[0]!` or
`unguarded`'s `xs[i]!`, with every condition on the compiled calls met. -/

def plantedBounded (xs : Array Nat) (i : Nat) (_h : i < xs.size) : Nat := xs[i]! + 1

theorem plantedBounded_bound (xs : Array Nat) (i : Nat) (h : i < xs.size) : i < xs.size := h

def iterBounded (xs : Array Nat) : List Nat := (List.range xs.size).map fun i => xs[i]!

theorem iterBounded_bound (xs : Array Nat) : ∀ i, i ∈ List.range xs.size → i < xs.size :=
  fun _ h => List.mem_range.mp h

/-- The compiled caller of `iterBounded`'s access: its specialization of `List.mapTR.loop`. -/
def iterCaller : Name := `List.mapTR.loop._at_ ++ ``iterBounded ++ `spec_0

/-- Reads one past the end: `iterBounded_bound`, true of `List.range xs.size`, is not its
obligation (which is false). -/
def overIterated (xs : Array Nat) : List Nat := (List.range (xs.size + 1)).map fun i => xs[i]! + 1

/-- Reads one past the end with `iterBounded`'s function, so the compiler shares
`iterBounded`'s specialization of the loop (`iterCaller`) with it. -/
def sharedIterated (xs : Array Nat) : List Nat := (List.range (xs.size + 1)).map fun i => xs[i]!

def plantedTwice (xs : Array Nat) (i j : Nat) (_hi : i < xs.size) (_hj : j < xs.size) : Nat :=
  xs[i]! + xs[j]!

def usesBoth (xs : Array Nat) (i : Nat) (h : i < xs.size) : Nat :=
  plantedBounded xs i h + plantedIndex xs

/-- An access at an index nothing bounds. -/
def unguarded (xs : Array Nat) (i : Nat) : Nat := xs[i]! + 1

/-- The same unchecked read as `plantedIndex`, in another definition. -/
def hiddenBang (xs : Array Nat) : Nat := xs[0]!

/-- agy's probe: an equation of `unguarded` under a hypothesis its callers never prove. -/
theorem unguarded_checked (xs : Array Nat) (i : Nat) (h : i < xs.size) :
    unguarded xs i = xs[i] + 1 := by
  simp [unguarded, getElem!_pos, h]

/-- The bound of `unguarded`'s access under a hypothesis that is not a parameter of `unguarded`. -/
theorem unguarded_assumed (xs : Array Nat) (i : Nat) (h : i < xs.size) : i < xs.size := h

/-- agy's probe: a reflexive equation. -/
theorem plantedIndex_self (xs : Array Nat) : plantedIndex xs = plantedIndex xs := rfl

/-- agy's probe: an equation under `False`. -/
theorem plantedIndex_vacuous (xs : Array Nat) (h : False) : plantedIndex xs = 0 := h.elim

/-- agy's probe: one input, where the read is out of bounds. -/
theorem plantedIndex_empty : plantedIndex #[] = 0 := rfl

/-- Codex's and agy's probe: an equation to another definition doing the same unchecked read. -/
theorem plantedIndex_hidden (xs : Array Nat) : plantedIndex xs = hiddenBang xs := rfl

/-- An equation whose right side writes the fallback out: true, and free of `!`, `panic` and
`Inhabited.default`, but not a bound. -/
theorem plantedIndex_written (xs : Array Nat) :
    plantedIndex xs = if h : 0 < xs.size then xs[0] else 0 := by
  unfold plantedIndex
  split <;> simp [getElem!_pos, getElem!_neg, *]

/-- The admission of `site`'s access, at the compiled caller `caller` (`site` unless named). -/
def admission (site bound : Name) (caller : Name := site) : BoundedAccess :=
  { callers := [caller], callee := `Array.get!InternalBorrowed, site, bound }

#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [admission ``plantedBounded ``plantedBounded_bound (``plantedBounded ++ `_redArg)]

#guard_msgs in
#eval show CoreM Unit from check [``iterBounded] controlProject
  [admission ``iterBounded ``iterBounded_bound iterCaller]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.plantedBounded → ConcreteChecks.FrontendFallback.plantedBounded._redArg → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [plantedBounded]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.usesBoth → ConcreteChecks.FrontendFallback.usesBoth._redArg → ConcreteChecks.FrontendFallback.plantedIndex → Array.get!InternalBorrowed -/
#guard_msgs in
#eval show CoreM Unit from check [``usesBoth] controlProject
  [admission ``plantedBounded ``plantedBounded_bound (``plantedBounded ++ `_redArg)]

/-- error: front-end fallback ban: the admitted access in ConcreteChecks.FrontendFallback.plantedBounded names no caller -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [{ admission ``plantedBounded ``plantedBounded_bound (``plantedBounded ++ `_redArg) with callers := [] }]

/-- error: front-end fallback ban: the admitted call ConcreteChecks.FrontendFallback.plantedBounded._redArg → Array.get!InternalBorrowed is not reached -/
#guard_msgs in
#eval show CoreM Unit from check [``total] controlProject [admission ``plantedBounded ``plantedBounded_bound (``plantedBounded ++ `_redArg)]

/-- error: front-end fallback ban: the admitted caller ConcreteChecks.FrontendFallback.plantedTwice._redArg calls Array.get!InternalBorrowed 2 times, not once -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedTwice] controlProject
  [admission ``plantedTwice ``plantedBounded_bound (``plantedTwice ++ `_redArg)]

/-- error: front-end fallback ban: the admitted caller ConcreteChecks.FrontendFallback.plantedBounded._redArg is not compiled from ConcreteChecks.FrontendFallback.plantedTwice -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [admission ``plantedTwice ``plantedBounded_bound (``plantedBounded ++ `_redArg)]

/-- error: front-end fallback ban: the admitted access's bound ConcreteChecks.FrontendFallback.plantedBounded is not a theorem -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [admission ``plantedBounded ``plantedBounded (``plantedBounded ++ `_redArg)]

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.iterBounded_bound does not state the bound of the access in ConcreteChecks.FrontendFallback.overIterated: ∀ (xs : Array Nat) (i : Nat), i ∈ List.range (xs.size + 1) → i < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``overIterated] controlProject
  [admission ``overIterated ``iterBounded_bound (`List.mapTR.loop._at_ ++ ``overIterated ++ `spec_0)]

/-- error: front-end fallback ban: ConcreteChecks.FrontendFallback.sharedIterated enters List.mapTR.loop._at_.ConcreteChecks.FrontendFallback.iterBounded.spec_0, compiled from ConcreteChecks.FrontendFallback.iterBounded, other than through ConcreteChecks.FrontendFallback.iterBounded -/
#guard_msgs in
#eval show CoreM Unit from check [``sharedIterated] controlProject
  [admission ``iterBounded ``iterBounded_bound iterCaller]

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.unguarded_checked does not state the bound of the access in ConcreteChecks.FrontendFallback.unguarded: ∀ (xs : Array Nat) (i : Nat), i < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``unguarded] controlProject [admission ``unguarded ``unguarded_checked]

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.unguarded_assumed does not state the bound of the access in ConcreteChecks.FrontendFallback.unguarded: ∀ (xs : Array Nat) (i : Nat), i < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``unguarded] controlProject [admission ``unguarded ``unguarded_assumed]

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedIndex_self does not state the bound of the access in ConcreteChecks.FrontendFallback.plantedIndex: ∀ (xs : Array Nat), 0 < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedIndex] controlProject [admission ``plantedIndex ``plantedIndex_self]

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedIndex_vacuous does not state the bound of the access in ConcreteChecks.FrontendFallback.plantedIndex: ∀ (xs : Array Nat), 0 < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedIndex] controlProject
  [admission ``plantedIndex ``plantedIndex_vacuous]

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedIndex_empty does not state the bound of the access in ConcreteChecks.FrontendFallback.plantedIndex: ∀ (xs : Array Nat), 0 < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedIndex] controlProject [admission ``plantedIndex ``plantedIndex_empty]

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedIndex_hidden does not state the bound of the access in ConcreteChecks.FrontendFallback.plantedIndex: ∀ (xs : Array Nat), 0 < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedIndex] controlProject [admission ``plantedIndex ``plantedIndex_hidden]

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedIndex_written does not state the bound of the access in ConcreteChecks.FrontendFallback.plantedIndex: ∀ (xs : Array Nat), 0 < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedIndex] controlProject
  [admission ``plantedIndex ``plantedIndex_written]

/-! Claude's round-4 probe: an `@[inline]` helper's unchecked `xs[0]!`, inlined into the site's own
compiled declaration, whose one call to the accessor the admission would cover with the bound of
the site's own access (the iteration's `xs[i]!`). `inlinedSite #[]` panics. Every other condition
holds: each named caller calls the accessor once and is compiled from the site, the site's value
has one `getElem!`, and `inlinedSite_bound` states its obligation. The same with a
`@[specialize]` helper, whose copy specialized at the site is named after it. -/

@[inline] def inlinedHelper (xs : Array Nat) : Nat := xs[0]!

def inlinedSite (xs : Array Nat) : List Nat :=
  (List.range xs.size).map (fun i => xs[i]! + 7) ++ [inlinedHelper xs]

theorem inlinedSite_bound (xs : Array Nat) : ∀ i, i ∈ List.range xs.size → i < xs.size :=
  fun _ h => List.mem_range.mp h

@[specialize] def specializedHelper (f : Nat → Nat) (xs : Array Nat) : Nat := f xs[0]!

def specializedSite (xs : Array Nat) : List Nat :=
  (List.range xs.size).map (fun i => xs[i]! + 9) ++ [specializedHelper (· * 3) xs]

theorem specializedSite_bound (xs : Array Nat) : ∀ i, i ∈ List.range xs.size → i < xs.size :=
  fun _ h => List.mem_range.mp h

/-- error: front-end fallback ban: ConcreteChecks.FrontendFallback.inlinedSite reaches other ! accesses than its own: [getElem! in ConcreteChecks.FrontendFallback.inlinedHelper] -/
#guard_msgs in
#eval show CoreM Unit from check [``inlinedSite] controlProject
  [{ admission ``inlinedSite ``inlinedSite_bound with
     callers := [``inlinedSite, `List.mapTR.loop._at_ ++ ``inlinedSite ++ `spec_0] }]

/-- error: front-end fallback ban: ConcreteChecks.FrontendFallback.specializedSite reaches other ! accesses than its own: [getElem! in ConcreteChecks.FrontendFallback.specializedHelper] -/
#guard_msgs in
#eval show CoreM Unit from check [``specializedSite] controlProject
  [{ admission ``specializedSite ``specializedSite_bound with
     callers := [``specializedHelper ++ `_at_ ++ ``specializedSite ++ `spec_1,
                 `List.mapTR.loop._at_ ++ ``specializedSite ++ `spec_0] }]

/-- `plantedBounded` without the access, made its compiled code below: the admission's obligation
comes from `plantedBounded`'s value, which then is not the code that runs. -/
def plantedBoundedChecked (xs : Array Nat) (i : Nat) (h : i < xs.size) : Nat := xs[i] + 1

/-- error: front-end fallback ban: the admitted access's site ConcreteChecks.FrontendFallback.plantedBounded is compiled from other code than its value -/
#guard_msgs in
#eval show CoreM Unit from withoutModifyingEnv do
  modifyEnv fun env => (Compiler.implementedByAttr.setParam env ``plantedBounded
    ``plantedBoundedChecked).toOption.getD env
  check [``plantedBounded] controlProject
    [admission ``plantedBounded ``plantedBounded_bound (``plantedBounded ++ `_redArg)]

/-- `plantedBounded` and `plantedBoundedChecked` are equal, so `plantedBoundedChecked` can be made
`plantedBounded`'s `@[csimp]` replacement below. -/
theorem plantedBounded_eq_checked : @plantedBounded = @plantedBoundedChecked := by
  funext xs i h
  simp [plantedBounded, plantedBoundedChecked, getElem!_pos, h]

/-- error: front-end fallback ban: the admitted access's site ConcreteChecks.FrontendFallback.plantedBounded is compiled from other code than its value -/
#guard_msgs in
#eval show CoreM Unit from withoutModifyingEnv do
  Compiler.CSimp.add ``plantedBounded_eq_checked .global
  check [``plantedBounded] controlProject
    [admission ``plantedBounded ``plantedBounded_bound (``plantedBounded ++ `_redArg)]

end ConcreteChecks.FrontendFallback
