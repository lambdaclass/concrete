import Lean.Elab.Command
import Lean.Compiler.IR.CompilerM
import Lean.Compiler.ImplementedByAttr
import Lean.Compiler.CSimpAttr
import Concrete.Driver.BytesFront
import Concrete.Native.Policy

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

The rule is structural: no reached compiled declaration calls a panic or a `!` accessor, whatever
source it was compiled from. The IR is what the compiler produced, so it already contains every
`@[inline]` helper and instance method inlined into its caller (an instance's `getElem!` included),
every `@[specialize]` copy (named `g._at_.f.spec_n` and walked as a declaration), the compiled body
of a `partial` definition (its `_unsafe_rec` code, under the definition's own name), and the
`@[implemented_by]` and `@[csimp]` replacements; no kernel value is consulted to decide whether a
call is allowed, and no bound proof can allow one. Every calling edge of a panic is refused, with
one exception.

**The exception** (`sealedAccesses`), a finding of R-0760 for the next reseal: the registered
parser's table carries its verification (`ConcreteSpec.StageGrammar.earlyVerification`), which
runs the sealed table verifier (`ConcreteSpec/Spec/TableVerifier.lean`; rewriting a `!` read needs
an edit of the sealed file). Its `factChecks` reads `groups[a]!` and its `Layout.cellChecks` reads
`groups[n]!`; these are the only two `!` reads the roots reach. The exception names, for each
read, the exact IR declarations compiled from that definition that make the call (one
specialization of `Array.mapMUnsafe.map` at `factChecks`; two of `List.flatMapTR.go` at
`cellChecks`), each with the SHA-256 of its printed IR, so the exception covers exactly that
compiled code: a changed toolchain, inlined helper or sealed source changes the digest and fails
the check. It also names the callee (`Array.get!InternalBorrowed`) and a theorem
(`Concrete.Driver.factChecks_bound`, `Concrete.Driver.cellChecks_bound`) whose statement is the
access's bound obligation, which the check generates from the definition itself (`obligations`):
for all of the definition's parameters and every binder enclosing the access, the index is valid
for the collection (for an array, below its size), where a binder that is the function parameter
of `List.map`, `List.flatMap` or `Array.map` comes with the hypothesis that it is an element of
the iterated collection and no other binder comes with any. The check fails (`checkException`) if
the site is not a definition of a module the stage-interface manifest seals, if a named call is
not reached, if a named declaration does not call the callee exactly once, is not compiled from
the definition or is not its pinned compiled code, if other code enters code compiled from the
definition that reaches a named declaration other than through the definition's own declarations
(a specialization the compiler shares with another definition, which would run the access on that
definition's arguments), if the definition is compiled from other code than its value, if it has
other than one `getElem!` access, or if the theorem does not state that obligation. What the check
does not establish, and the trusted base names under `P_lean_compiler`: that the one call in each
pinned declaration is the sealed read the theorem bounds. That is read off the pinned IR
(`Array.get!InternalBorrowed` applied to `groups` and the iterated index), not derived. The
production bounds' axioms are pinned with every `Concrete` theorem's (`scripts/proofs/axioms.sh`).
The manifest is read when this module is elaborated (`include_str`); Lake does not track it as an
input, so a manifest change is seen by a fresh build of this module.

Outside the roots: the diagnostic renderer (`Concrete.Refusal.render`) and the driver's refusal
conversion (`Concrete.Driver.Failure.toRefusal`) reach panics inside the Lean core's
`Lean.Name.toString` (escaping) and `Std.Format.pretty`; neither is the lexer or the parser, and
the R-0760 record names them as findings.

Controls (`#guard_msgs` below): a definition with `panic!`, one with `unreachable!`, one with
`xs[i]!`, one returning `default` in an impossible branch, one calling an `@[inline]` helper that
returns `default`, one using a zero-argument constant that is `default`, and one using a closed
out-of-bounds read are each refused, naming the path; a total definition passes. The reviews'
probes are each refused by the rule: round 3's unguarded read, round 4's `@[inline]` and
`@[specialize]` helpers, and round 5's `partial` helper (also alone, where the read is only in
its compiled code) and custom `GetElem?` instance whose `getElem!` reads another array. Round 4's
`@[inline]` probe and round 5's instance probe, proposed as exceptions meeting every other
condition, are refused because their sites are not sealed. The other conditions' controls count
this module as sealed: two exceptions pass (an access at a bound the definition's callers prove,
and an access at each element of the list a `List.map` iterates over), and a caller named,
reached, called once, compiled from its definition, its pinned code, not entered through a shared
specialization, the definition compiled from its value (one control each for `@[implemented_by]`
and `@[csimp]`; an `@[extern]` site has none), a theorem, stating the access's obligation, each
refuse a planted exception violating only that one. The obligation condition's controls include
the round-3 reviews' probes: an equation of an unguarded access under a hypothesis its callers
never prove, the bound under such a hypothesis, a reflexive equation, an equation under `False`, an
equation at the one input where the read is out of bounds, an equation to another definition doing
the same unchecked read, and an equation whose right side writes the fallback value out; and a
true bound of another list than the one the access iterates over.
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

/-- A compiled declaration an exception covers: its IR name and the SHA-256, in lowercase hex, of
its printed IR (`toString` of its `Lean.IR.Decl`), which fixes its whole compiled body. -/
structure PinnedCaller where
  name : Name
  digest : String

/-- The exception for one `!` access of the sealed table verifier, which cannot be rewritten
without a sealed edit: the sealed definition it is written in (`site`), the accessor its compiled
code calls (`callee`), the IR declarations compiled from `site` that make that call, each pinned to
its compiled body (`callers`: the compiler copies one source access into several
specializations), and the theorem (`bound`) stating the access's bound obligation
(`obligations`). -/
structure SealedAccess where
  site : Name
  callee : Name
  callers : List PinnedCaller
  bound : Name

/-- The front end's one exception, a finding of R-0760 for the next reseal: the sealed table
verifier's (`ConcreteSpec/Spec/TableVerifier.lean`) two `!` reads, which the registered parser's
table verification runs. `groups[a]!` in `factChecks` is compiled into one specialization of
`Array.mapMUnsafe.map` (in bounds by `Concrete.Driver.factChecks_bound`); `groups[n]!` in
`Layout.cellChecks` into two of `List.flatMapTR.go` (in bounds by
`Concrete.Driver.cellChecks_bound`). The trusted base names it under `P_lean_compiler`. The next
reseal rewrites both reads as `groups[a]'h` and deletes this list. -/
def sealedAccesses : List SealedAccess :=
  let cells := Name.mkNum `_private.Init.Data.List.Impl 0 ++
    `List.flatMapTR.go._at_.ConcreteSpec.GrammarVerification.Layout.cellChecks.spec_2
  [{ site := ``ConcreteSpec.GrammarVerification.factChecks
     callee := `Array.get!InternalBorrowed
     callers := [⟨Name.mkNum `_private.Init.Data.Array.Basic 0 ++
       `Array.mapMUnsafe.map._at_.ConcreteSpec.GrammarVerification.factChecks.spec_2,
       "6530d1bc4614f82dd2659977cf811185ccf9c1592923a8f5c8ebbd388f0b9f6b"⟩]
     bound := ``Concrete.Driver.factChecks_bound },
   { site := ``ConcreteSpec.GrammarVerification.Layout.cellChecks
     callee := `Array.get!InternalBorrowed
     callers := [⟨cells, "3d05b1e5924077a3003480f2dcc72d1a2cd8dd2773661c1bbd1ff05d7655093d"⟩,
       ⟨Name.mkNum `_private.Init.Data.List.Impl 0 ++ `List.flatMapTR.go._at_ ++ cells ++ `spec_2,
        "487f587824a600c2106d4d61d6537bd82cb598c9e537fb268ded0384533d8444"⟩]
     bound := ``Concrete.Driver.cellChecks_bound }]

/-- The modules of the sealed sources: the Lean files the stage-interface manifest
(`scripts/checks/lib/stage_interfaces.sha256`, read when this module is elaborated) lists, one
`<digest>  <path>` line each, `ConcreteSpec/Spec/TableVerifier.lean` read as
`ConcreteSpec.Spec.TableVerifier`. `scripts/checks/stage_interfaces.sh` checks each file's
digest. -/
def sealedModules : List Name :=
  (include_str "../scripts/checks/lib/stage_interfaces.sha256").splitOn "\n" |>.filterMap fun line =>
    match line.splitOn "  " with
    | [_, path] => if path.endsWith ".lean" then
        some ((path.dropEnd 5).toString.splitOn "/" |>.foldl Name.mkStr .anonymous) else none
    | _ => none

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

/-- The SHA-256, in lowercase hex, of an IR declaration's printed body. -/
def irDigest (env : Environment) (n : Name) : Option String :=
  (IR.findEnvDecl env n).bind fun d => Concrete.NativePolicy.hexDigest (toString d).toUTF8

open Meta in
/-- The conditions on an exception: its site is a definition of a sealed module (`sealed`); its
named callers are reached, each calls the callee once, is compiled from the site and has exactly
its pinned compiled body; code compiled from the site that reaches a named caller is entered from
other code only through the site's own declarations; the site's compiled code is its value (no
`@[implemented_by]`, `@[csimp]` replacement or `@[extern]`); and the bound is a theorem whose
statement is the bound obligation (`obligations`) of the site's one `getElem!` access, generated
here from the site's own definition. The production bounds are theorems of `Concrete`, whose
axioms `scripts/proofs/axioms.sh` pins to the standard three. -/
def checkException (sealed : List Name) (nodes : Array Name) (a : SealedAccess) :
    MetaM (Except String Unit) := do
  let env ← getEnv
  unless sealed.contains (moduleOf env a.site) do
    return .error s!"the exception's site {a.site} is not in a sealed module"
  if a.callers.isEmpty then return .error s!"the exception for {a.site} names no caller"
  for ⟨caller, digest⟩ in a.callers do
    unless nodes.contains caller do
      return .error s!"the excepted call {caller} → {a.callee} is not reached"
    let n := (callsOf env caller).filter (· == a.callee) |>.size
    unless n == 1 do
      return .error s!"the excepted caller {caller} calls {a.callee} {n} times, not once"
    unless mentions caller a.site do
      return .error s!"the excepted caller {caller} is not compiled from {a.site}"
    let actual := irDigest env caller
    unless actual == some digest do
      return .error s!"the excepted caller {caller} is not its pinned compiled code: \
        SHA-256 {actual.getD "none"}"
  -- Code compiled from the site that reaches an excepted caller is entered from other code only
  -- through the site's own declarations, never directly into a specialization the compiler
  -- shares with another definition (which would run the access on that definition's arguments).
  let mut reaching : NameSet := a.callers.foldl (·.insert ·.name) {}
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
    | return .error s!"the exception's site {a.site} is not a definition"
  if (Compiler.getImplementedBy? env a.site).isSome ||
      (Compiler.CSimp.ext.getState env).map.contains a.site || isExtern env a.site then
    return .error s!"the exception's site {a.site} is compiled from other code than its value"
  let found ← lambdaTelescope site.value fun args body => obligations args body #[] #[]
  let #[obligation] := found
    | return .error s!"{a.site} has {found.size} getElem! accesses, not one"
  let some (.thmInfo t) := env.find? a.bound
    | return .error s!"the exception's bound {a.bound} is not a theorem"
  unless ← isDefEq t.type obligation do
    return .error s!"the bound {a.bound} does not state the bound of the access in {a.site}: \
      {← ppExpr obligation}"
  return .ok ()

/-- The check: no panic and no written default fallback in the compiled closure of `start`; the
only panic calls allowed are those of the `exceptions`, each a sealed module's (`sealed`) access
meeting `checkException`. -/
def check (start : List Name) (project : Environment → Name → Bool := isProject)
    (exceptions : List SealedAccess := []) (sealed : List Name := sealedModules) :
    CoreM Unit := do
  let env ← getEnv
  let fail (e : String) : CoreM Unit := throwError "front-end fallback ban: {e}"
  let (nodes, parent) ← match closure env start with
    | .ok r => pure r
    | .error e => throwError "front-end fallback ban: {e}"
  for a in exceptions do
    if let .error e ← (checkException sealed nodes a).run' then fail e
  let route (n : Name) : String := " → ".intercalate ((pathTo parent n).map toString)
  for n in nodes do
    for c in callsOf env n do
      if isPanic c && !exceptions.any (fun a => a.callers.any (·.name == n) && a.callee == c) then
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

/-- The production front end, with the sealed table verifier's exception. -/
elab "#frontend_fallback_ban_production" : command =>
  liftCoreM (check roots (exceptions := sealedAccesses))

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

/-! ### The reviews' probes

Each probe below made an earlier round's admission cover an unchecked `!` read with another read's
bound. Under the rule every one is refused at its first reached call of a `!` accessor, without
any bound being consulted: round 3's unguarded read (`unguarded`, beside `plantedIndex` above),
round 4's `@[inline]` and `@[specialize]` helpers, and round 5's `partial` helper, whose compiled
code is its `_unsafe_rec` body, and custom `GetElem?` instance, whose `getElem!` method reads
another array. -/

/-- An access at an index nothing bounds. -/
def unguarded (xs : Array Nat) (i : Nat) : Nat := xs[i]! + 1

@[inline] def inlinedHelper (xs : Array Nat) : Nat := xs[0]!

def inlinedSite (xs : Array Nat) : List Nat :=
  (List.range xs.size).map (fun i => xs[i]! + 7) ++ [inlinedHelper xs]

theorem inlinedSite_bound (xs : Array Nat) : ∀ i, i ∈ List.range xs.size → i < xs.size :=
  fun _ h => List.mem_range.mp h

@[specialize] def specializedHelper (f : Nat → Nat) (xs : Array Nat) : Nat := f xs[0]!

def specializedSite (xs : Array Nat) : List Nat :=
  (List.range xs.size).map (fun i => xs[i]! + 9) ++ [specializedHelper (· * 3) xs]

@[specialize] partial def partialHelper (f : Nat → Nat) (xs : Array Nat) (n : Nat) : Nat :=
  if n = 0 then f xs[0]! else partialHelper f xs (n - 1)

def partialSite (xs : Array Nat) : List Nat :=
  (List.range xs.size).map (fun i => xs[i]! + 11) ++ [partialHelper (· * 3) xs 2]

/-- `partialHelper` alone: the read is in its compiled (`_unsafe_rec`) code only. -/
def partialOnly (xs : Array Nat) : Nat := partialHelper (· * 3) xs 2

structure Box where
  data : Array Nat
  other : Array Nat

instance : GetElem? Box Nat Nat (fun _ _ => True) where
  getElem b i _ := b.data.getD i 0
  getElem? b i := some (b.data.getD i 0)
  getElem! b i := b.other[i]!

def boxSite (b : Box) (i : Nat) : Nat := b[i]! + 1

theorem boxSite_bound (_b : Box) (_i : Nat) : True := trivial

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.unguarded → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [unguarded]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.inlinedSite → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [inlinedSite]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.specializedSite → List.mapTR.loop._at_.ConcreteChecks.FrontendFallback.specializedSite.spec_0 → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [specializedSite]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.partialSite → List.mapTR.loop._at_.ConcreteChecks.FrontendFallback.partialSite.spec_0 → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [partialSite]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.partialOnly → ConcreteChecks.FrontendFallback.partialHelper._at_.ConcreteChecks.FrontendFallback.partialSite.spec_1 → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [partialOnly]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.boxSite → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [boxSite]

/-! ### The exception's conditions

An exception is refused unless its site is a definition of a sealed module. Round 4's `@[inline]`
probe and round 5's instance probe are refused there when proposed as exceptions meeting every
other condition: their callers pinned to their real compiled code and their bound obligation
stated. (Round 5's `partial` probe is not among them: a `partial` definition of project code is
also refused by the default-fallback walk, its kernel value being opaque and built from
`Inhabited.default`.) The other
conditions' controls below lift that one by counting this module as sealed (`controlSealed`), each
violating exactly one condition. `plantedBounded` reads `xs[i]!` at a bound its callers prove (its
parameter `_h`), and `plantedBounded_bound` states that access's obligation; `iterBounded` reads
`xs[i]!` at each `i` of `List.range xs.size`, and `iterBounded_bound` states its obligation; the
round-3 reviews' probes are bounds proposed for `plantedIndex`'s and `unguarded`'s reads. -/

/-- This module, counted as sealed for the controls of the other conditions. -/
def controlSealed : List Name := [`ConcreteChecks.FrontendFallback]

/-- The exception for `site`'s access, at the compiled callers `callers`. -/
def exception (site bound : Name) (callers : List (Name × String)) : SealedAccess :=
  { site, callee := `Array.get!InternalBorrowed, callers := callers.map fun (n, d) => ⟨n, d⟩,
    bound }

/-- error: front-end fallback ban: the exception's site ConcreteChecks.FrontendFallback.inlinedSite is not in a sealed module -/
#guard_msgs in
#eval show CoreM Unit from check [``inlinedSite] controlProject
  [exception ``inlinedSite ``inlinedSite_bound
    [(``inlinedSite, "9d768ceea6d5a23f417fe97395466316f904dda4df4b02c75908b40d10faf15d"), (`List.mapTR.loop._at_ ++ ``inlinedSite ++ `spec_0, "9395f4178f15afd0045146b9cae69d272e5cfbd39681a8788d3274ac014fe432")]]

/-- error: front-end fallback ban: the exception's site ConcreteChecks.FrontendFallback.boxSite is not in a sealed module -/
#guard_msgs in
#eval show CoreM Unit from check [``boxSite] controlProject
  [exception ``boxSite ``boxSite_bound [(``boxSite, "bc70932cd8637eb1dd706ddcb7007d5d28f3d8da09e6df5d510014cad2fba07d")]]

def plantedBounded (xs : Array Nat) (i : Nat) (_h : i < xs.size) : Nat := xs[i]! + 1

theorem plantedBounded_bound (xs : Array Nat) (i : Nat) (h : i < xs.size) : i < xs.size := h

/-- `plantedBounded`'s compiled caller, pinned. -/
def boundedCaller : Name × String := (``plantedBounded ++ `_redArg, "05fdd767b7f9de0aca0904bdae0f64366a2250c8a76cb0449ebc424cf4953b18")

def iterBounded (xs : Array Nat) : List Nat := (List.range xs.size).map fun i => xs[i]!

theorem iterBounded_bound (xs : Array Nat) : ∀ i, i ∈ List.range xs.size → i < xs.size :=
  fun _ h => List.mem_range.mp h

/-- The compiled caller of `iterBounded`'s access: its specialization of `List.mapTR.loop`. -/
def iterCaller : Name × String := (`List.mapTR.loop._at_ ++ ``iterBounded ++ `spec_0, "eb2369c68108ea9fa4966c7440e1759019efc752840d218bc909a8cb660f7816")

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

/-- `unguarded`'s and `plantedIndex`'s compiled callers, pinned. -/
def unguardedCaller : Name × String := (``unguarded, "56ccd39e597969b37d09c5462869eac793287deb2fb4ff65a4474fee1491961d")
def indexCaller : Name × String := (``plantedIndex, "a13f1134f8745555de18ad4bf2d3fb1a6f3209a15b0592801d65c918632759c7")

#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [exception ``plantedBounded ``plantedBounded_bound [boundedCaller]] controlSealed

#guard_msgs in
#eval show CoreM Unit from check [``iterBounded] controlProject
  [exception ``iterBounded ``iterBounded_bound [iterCaller]] controlSealed

/-- error: front-end fallback ban: the exception's site ConcreteChecks.FrontendFallback.plantedBounded is not in a sealed module -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [exception ``plantedBounded ``plantedBounded_bound [boundedCaller]]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.plantedBounded → ConcreteChecks.FrontendFallback.plantedBounded._redArg → Array.get!InternalBorrowed -/
#guard_msgs in
#frontend_fallback_ban [plantedBounded]

/-- error: front-end fallback ban: a panic is reachable: ConcreteChecks.FrontendFallback.usesBoth → ConcreteChecks.FrontendFallback.usesBoth._redArg → ConcreteChecks.FrontendFallback.plantedIndex → Array.get!InternalBorrowed -/
#guard_msgs in
#eval show CoreM Unit from check [``usesBoth] controlProject
  [exception ``plantedBounded ``plantedBounded_bound [boundedCaller]] controlSealed

/-- error: front-end fallback ban: the exception for ConcreteChecks.FrontendFallback.plantedBounded names no caller -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [exception ``plantedBounded ``plantedBounded_bound []] controlSealed

/-- error: front-end fallback ban: the excepted call ConcreteChecks.FrontendFallback.plantedBounded._redArg → Array.get!InternalBorrowed is not reached -/
#guard_msgs in
#eval show CoreM Unit from check [``total] controlProject
  [exception ``plantedBounded ``plantedBounded_bound [boundedCaller]] controlSealed

/-- error: front-end fallback ban: the excepted caller ConcreteChecks.FrontendFallback.plantedTwice._redArg calls Array.get!InternalBorrowed 2 times, not once -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedTwice] controlProject
  [exception ``plantedTwice ``plantedBounded_bound [(``plantedTwice ++ `_redArg, boundedCaller.2)]]
  controlSealed

/-- error: front-end fallback ban: the excepted caller ConcreteChecks.FrontendFallback.plantedBounded._redArg is not compiled from ConcreteChecks.FrontendFallback.plantedTwice -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [exception ``plantedTwice ``plantedBounded_bound [boundedCaller]] controlSealed

/-- error: front-end fallback ban: the excepted caller ConcreteChecks.FrontendFallback.plantedBounded._redArg is not its pinned compiled code: SHA-256 05fdd767b7f9de0aca0904bdae0f64366a2250c8a76cb0449ebc424cf4953b18 -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [exception ``plantedBounded ``plantedBounded_bound [(boundedCaller.1, iterCaller.2)]]
  controlSealed

/-- error: front-end fallback ban: ConcreteChecks.FrontendFallback.sharedIterated enters List.mapTR.loop._at_.ConcreteChecks.FrontendFallback.iterBounded.spec_0, compiled from ConcreteChecks.FrontendFallback.iterBounded, other than through ConcreteChecks.FrontendFallback.iterBounded -/
#guard_msgs in
#eval show CoreM Unit from check [``sharedIterated] controlProject
  [exception ``iterBounded ``iterBounded_bound [iterCaller]] controlSealed

/-- `plantedBounded` without the access, made its compiled code below: the exception's obligation
comes from `plantedBounded`'s value, which then is not the code that runs. -/
def plantedBoundedChecked (xs : Array Nat) (i : Nat) (h : i < xs.size) : Nat := xs[i] + 1

/-- error: front-end fallback ban: the exception's site ConcreteChecks.FrontendFallback.plantedBounded is compiled from other code than its value -/
#guard_msgs in
#eval show CoreM Unit from withoutModifyingEnv do
  modifyEnv fun env => (Compiler.implementedByAttr.setParam env ``plantedBounded
    ``plantedBoundedChecked).toOption.getD env
  check [``plantedBounded] controlProject
    [exception ``plantedBounded ``plantedBounded_bound [boundedCaller]] controlSealed

/-- `plantedBounded` and `plantedBoundedChecked` are equal, so `plantedBoundedChecked` can be made
`plantedBounded`'s `@[csimp]` replacement below. -/
theorem plantedBounded_eq_checked : @plantedBounded = @plantedBoundedChecked := by
  funext xs i h
  simp [plantedBounded, plantedBoundedChecked, getElem!_pos, h]

/-- error: front-end fallback ban: the exception's site ConcreteChecks.FrontendFallback.plantedBounded is compiled from other code than its value -/
#guard_msgs in
#eval show CoreM Unit from withoutModifyingEnv do
  Compiler.CSimp.add ``plantedBounded_eq_checked .global
  check [``plantedBounded] controlProject
    [exception ``plantedBounded ``plantedBounded_bound [boundedCaller]] controlSealed

/-- error: front-end fallback ban: the exception's bound ConcreteChecks.FrontendFallback.plantedBounded is not a theorem -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedBounded] controlProject
  [exception ``plantedBounded ``plantedBounded [boundedCaller]] controlSealed

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.iterBounded_bound does not state the bound of the access in ConcreteChecks.FrontendFallback.overIterated: ∀ (xs : Array Nat) (i : Nat), i ∈ List.range (xs.size + 1) → i < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``overIterated] controlProject
  [exception ``overIterated ``iterBounded_bound
    [(`List.mapTR.loop._at_ ++ ``overIterated ++ `spec_0, "2becc109ba42969ab9c5b5d5c95e0c19a449c97afb0a2e831df97f30a90187cd")]] controlSealed

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.unguarded_checked does not state the bound of the access in ConcreteChecks.FrontendFallback.unguarded: ∀ (xs : Array Nat) (i : Nat), i < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``unguarded] controlProject
  [exception ``unguarded ``unguarded_checked [unguardedCaller]] controlSealed

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.unguarded_assumed does not state the bound of the access in ConcreteChecks.FrontendFallback.unguarded: ∀ (xs : Array Nat) (i : Nat), i < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``unguarded] controlProject
  [exception ``unguarded ``unguarded_assumed [unguardedCaller]] controlSealed

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedIndex_self does not state the bound of the access in ConcreteChecks.FrontendFallback.plantedIndex: ∀ (xs : Array Nat), 0 < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedIndex] controlProject
  [exception ``plantedIndex ``plantedIndex_self [indexCaller]] controlSealed

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedIndex_vacuous does not state the bound of the access in ConcreteChecks.FrontendFallback.plantedIndex: ∀ (xs : Array Nat), 0 < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedIndex] controlProject
  [exception ``plantedIndex ``plantedIndex_vacuous [indexCaller]] controlSealed

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedIndex_empty does not state the bound of the access in ConcreteChecks.FrontendFallback.plantedIndex: ∀ (xs : Array Nat), 0 < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedIndex] controlProject
  [exception ``plantedIndex ``plantedIndex_empty [indexCaller]] controlSealed

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedIndex_hidden does not state the bound of the access in ConcreteChecks.FrontendFallback.plantedIndex: ∀ (xs : Array Nat), 0 < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedIndex] controlProject
  [exception ``plantedIndex ``plantedIndex_hidden [indexCaller]] controlSealed

/-- error: front-end fallback ban: the bound ConcreteChecks.FrontendFallback.plantedIndex_written does not state the bound of the access in ConcreteChecks.FrontendFallback.plantedIndex: ∀ (xs : Array Nat), 0 < xs.size -/
#guard_msgs in
#eval show CoreM Unit from check [``plantedIndex] controlProject
  [exception ``plantedIndex ``plantedIndex_written [indexCaller]] controlSealed

end ConcreteChecks.FrontendFallback
