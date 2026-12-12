/-
The proof population of the specification, read from the elaborated environment (not grepped from
source): every constant in the selected library. The proof-integrity checks
(scripts/proofs/axioms.sh, trust_ban.sh, external.sh) all read it from here, so they agree on what
"every ConcreteSpec theorem" means.

  lake env lean scripts/proofs/theorems.lean
      one line per theorem: `<name>\t<axiom> <axiom> …` (transitive axioms, sorted; empty when none).
      EVERY theorem constant is listed: private ones (`_private.…`) and generated ones (`proof_N`,
      `match_N.eq_N`, `eq_N`) included, so none can be dropped from the inventory or the export.
  PROOF_PKG=Concrete …
      selects compiler constants/imported modules; the default is ConcreteSpec. ConcreteSpecEvidence
      selects evidence only, and SpecAndEvidence selects both specification and evidence for export.
      An unknown package fails before any row is written. `PROOF_PKG=ConcreteChecks` selects the
      checks library (`ConcreteChecks.StageInterfaces`, every module under ConcreteChecks/). That
      library has no root module, so this file does not import it: scripts/proofs/lib.sh runs a
      temporary copy with an import of every ConcreteChecks source module added after the header.
      Arm64 selects the vendored DeepMind AArch64 model (vendor/deepmind-arm64), for the trust ban's
      axiom leg.
  PROOF_MODE=encoded …
      one line per theorem: `<name as Lean writes it>\t<encoded name>` (encoding below). The first is
      what lean4export reads on its command line; the second is what the stream is compared by.
  PROOF_ROOT_ENV=1 …
      use the export root's environment for encoded, heads and environment modes. Importing evidence alongside
      Concrete can assign shared generated equations to a different module (ISS-0085).
  PROOF_MODE=constants …
      one line per constant of ANY kind: `<name>\t<kind>\t<axioms>`. A definition, instance or
      generated helper can carry `sorryAx` or a native axiom without any theorem being about it, so
      the trust ban reads every constant.
  PROOF_MODE=modules …
      the modules that declare at least one theorem of the population, one per line.
  PROOF_MODE=generated …
      the theorems of the population that have no declaration ranges, one per line: those Lean
      generated (simp auxiliaries `_simp_<i>_<j>`, equation lemmas), never one written in a source
      file, whatever its name. scripts/proofs/axioms.sh folds only these into their parents.
  PROOF_MODE=dependents PROOF_TARGETS="<name> <name> …" …
      what can reach the named constants (scripts/proofs/trust_ban.sh's exemption of an executable-only
      `unsafe`/`implemented_by` pair). A constant can mention only constants of its own module and
      the modules it imports, so the candidates are the constants of the targets' modules, of every
      module importing one of them (transitively), and of no module (this file's). Among them a
      constant reaches a target when a constant its type or value mentions (an inductive type: its
      constructors too) is a target or reaches one, computed to a fixpoint. One line
      `uses\t<name>` per constant reaching a target that is a theorem, an `example` kept as a
      declaration (`⟪example⟫…`), or any other constant whose type is a proposition; and one line
      `impl\t<name>\t<implementation>` per candidate whose `implemented_by` names a target or that
      is one. An unknown or empty target list fails before any row is written. PROOF_PKG is ignored.
  PROOF_MODE=attributes …
      one line per compiler substitution the population declares, so that the code the compiler
      runs for a constant is its kernel value except where reviewed (scripts/proofs/trust_ban.sh):
      `csimp\t<from>\t<to>` for each `@[csimp]` theorem, `implemented_by\t<name>\t<target>` and
      `extern\t<name>`, with private names in their user-facing form.
  PROOF_MODE=imported …
      the selected source modules in the actual import closure of the selected root. With
      PROOF_LIST_ROOT=Arm64 (the only other value), the vendored modules in that closure instead.
  PROOF_MODE=environment …
      the selected source modules in the environment used for constant and theorem queries.
  PROOF_MODE=decls PROOF_NAMES=<file> PROOF_OUT=<out> …
      writes to <out> every constant whose name is listed in <file> (one per line; the declarations
      of a lean4export stream), rendered in the canonical declaration form `export_inventory.py decls` renders from
      that stream. The constants are read from the environment the export was made from: the
      export root (`ConcreteSpecEvidence` for SpecAndEvidence, else the package) imported alone,
      as lean4export imports it, not this file's header, which also imports Concrete. Two modules
      may realize the same equation lemma with different private support (ISS-0085), and the
      environment that imports both keeps whichever it loaded last.
      The two must be equal: that is the check that the exporter handed the external
      checkers the declarations Lean checked (types, definition bodies, proofs, inductive types,
      constructors and recursors), not merely declarations of the same names.
  PROOF_EXPORT_ROOT=<module> …
      with decls or statements, import <module> (found on LEAN_PATH) as the export root instead of
      the package's root: scripts/proofs/final_roots.lean exports slice 0's final roots, its
      reference and its controls, none of them a package root.
  PROOF_MODE=statements PROOF_EXPORT_ROOT=<module> PROOF_TARGETS="<name> …" PROOF_OUT=<out>
      PROOF_INDEX=<index> …
      what the targets state, with every definition the statements unfold to: their statement
      closure in <module>'s environment. From the targets, a theorem contributes its statement (its
      type, not its proof: a proof never changes what a statement means) and the constants the
      statement names; any other constant contributes itself and every constant `lake comparator`
      follows from it (`Lake.Check.runForUsedConsts`: type, value, constructors, mutual block,
      inductive type, recursor rules), to a fixpoint. Writes to <out> each declaration of the
      closure, in order of encoded names, in the canonical declaration form with its own node
      numbering, a theorem as `S\t<name>\t[<levels>]\tT=<type>`; and to <index> one line
      `<name>\t<kind>\t<hash>` per declaration, in the same order, <hash> the 64-bit hash of its
      rendering, which locates a change (final_roots.lean pins <out> by SHA-256). An unknown target
      fails before any row is written. PROOF_WEAKEN=<name> renders the closure's predicate
      definition <name> (a definition whose type ends in `Prop`, its value a λ over every binder)
      as its body `∨ True`: a statement weakened inside a definition it names, the negative control
      of final_roots.lean's pinned reference and nothing else.

CANONICAL DECLARATION FORM (shared with export_inventory.py; change both or neither). Declarations
are visited in order of their names; each field's expression is visited before the next field, and
an expression's children left to right. Every distinct expression node gets the next number the
first time it is met, and a line `<number>\t<node>` where the node names its children by number, so
the text stays linear in the size of the shared term graph. After its expressions, each declaration
is the line `D\t<name>\t<kind>\t<fields>`. Names are encoded injectively (`enc`), strings are
`<utf-8 byte length>:<bytes>`, and what the kernel ignores is erased: metadata, binder names, binder
annotations and the let `nondep` flag (lean4export shares one index among expressions equal under
`Expr` BEq, which ignores exactly those, so the export legitimately carries whichever spelling it
met first).

NEGATIVE CONTROLS. Declarations in this file under `ConcreteSpecControl`, `ConcreteSpecEvidenceControl`,
`ConcreteControl` or `ConcreteChecksControl`
belong to the corresponding package population. The checks insert their deliberately bad declarations (a `sorry`, a
`native_decide`, an extra axiom) at the marker line below, in a temporary copy, and require the run to
fail; nothing else is ever declared under that namespace.
-/
import Lean
import Lake.Check.Util
import ConcreteSpec
import ConcreteSpecEvidence
import Concrete

open Lean

def inPopulation (env : Environment) (n : Name) (pkg : Name := `ConcreteSpec) : Bool :=
  match env.getModuleIdxFor? n with
  | some i =>
    let root := env.header.moduleNames[i.toNat]?.map (·.getRoot)
    if pkg == `SpecAndEvidence then
      root == some `ConcreteSpec || root == some `ConcreteSpecEvidence
    else root == some pkg
  | none =>
    let controlPkg := if pkg == `SpecAndEvidence then `ConcreteSpec else pkg
    (Name.mkSimple (toString controlPkg ++ "Control")).isPrefixOf (privateToUserName n)

def nm : Name → String
  | .anonymous => ""
  | .str p s => if p.isAnonymous then s else nm p ++ "." ++ s
  | .num p n => if p.isAnonymous then toString n else nm p ++ "." ++ toString n

def lstr (s : String) : String := s!"{s.utf8ByteSize}:{s}"

/-- A name, injectively: each component in order, a string as `s<utf-8 length>:<bytes>` and a number
as `n<digits>:`. Joining components with `.` is not injective (`u.v` the one-component name and
`u`,`v` the two-component one print alike), and the canonical form must not let two names agree. -/
def enc : Name → String
  | .anonymous => ""
  | .str p s => enc p ++ "s" ++ lstr s
  | .num p n => enc p ++ s!"n{n}:"

def lvl : Level → String
  | .zero => "0"
  | .succ l => s!"(s {lvl l})"
  | .max a b => s!"(max {lvl a} {lvl b})"
  | .imax a b => s!"(imax {lvl a} {lvl b})"
  | .param n => s!"(p {enc n})"
  | .mvar _ => "(mvar)"

structure Dag where
  ids : Std.HashMap String Nat := {}
  memo : Std.HashMap Expr Nat := {}
  out : Array String := #[]

-- A state reference, and every lookup and update inside one `modifyGet`: the maps stay uniquely
-- referenced and are updated in place (a lookup through `get` would share them, and each insert
-- would then copy a map of hundreds of thousands of entries).
abbrev DagM := StateRefT Dag IO

/-- The number of a node, allocating the next one (and its line) the first time it is met. -/
def node (s : String) : DagM Nat :=
  modifyGet fun st => match st.ids[s]? with
    | some i => (i, st)
    | none =>
      let i := st.ids.size
      (i, { st with ids := st.ids.insert s i, out := st.out.push s!"{i}\t{s}" })

def seen (e : Expr) : DagM (Option Nat) := modifyGet fun st => (st.memo[e]?, st)

partial def dag (e : Expr) : DagM Nat := do
  if let some i ← seen e then return i
  let i ← match e with
    | .bvar i => node s!"(b {i})"
    | .sort l => node s!"(S {lvl l})"
    | .const n us => node s!"(c {enc n} [{" ".intercalate (us.map lvl)}])"
    | .app f a => do let f ← dag f; let a ← dag a; node s!"(a {f} {a})"
    | .lam _ t b _ => do let t ← dag t; let b ← dag b; node s!"(l {t} {b})"
    | .forallE _ t b _ => do let t ← dag t; let b ← dag b; node s!"(f {t} {b})"
    | .letE _ t v b _ => do let t ← dag t; let v ← dag v; let b ← dag b; node s!"(let {t} {v} {b})"
    | .lit (.natVal v) => node s!"(n {v})"
    | .lit (.strVal s) => node s!"(str {lstr s})"
    | .mdata _ e => dag e
    | .proj s i e => do let e ← dag e; node s!"(j {enc s} {i} {e})"
    | .fvar _ => node "(fvar)"
    | .mvar _ => node "(mvar)"
  modify fun st => { st with memo := st.memo.insert e i }
  return i

/-- A list of names: each encoded and terminated by `;`, so `[]` and `[anonymous]` (`enc` of the
anonymous name is empty) differ, and so do lists of different lengths. -/
def names (ns : List Name) : String := String.join (ns.map (enc · ++ ";"))
def flag (b : Bool) : String := if b then "1" else "0"

/-- The declaration line of a constant, after its expressions (canonical form, above). -/
def declLine (n : Name) (ci : ConstantInfo) : DagM String := do
  let lp := names ci.levelParams
  let t ← dag ci.type
  let row := fun (k : String) (rest : String) => s!"D\t{enc n}\t{k}\t[{lp}]\tT={t}{rest}"
  match ci with
  | .axiomInfo v => return row "axiom" s!" unsafe={flag v.isUnsafe}"
  | .defnInfo v =>
    let hints := match v.hints with
      | .opaque => "opaque" | .abbrev => "abbrev" | .regular h => s!"regular {h}"
    let safety := match v.safety with
      | .safe => "safe" | .unsafe => "unsafe" | .partial => "partial"
    return row "def" s!" V={← dag v.value} hints={hints} safety={safety} all=[{names v.all}]"
  | .thmInfo v => return row "thm" s!" V={← dag v.value} all=[{names v.all}]"
  | .opaqueInfo v => return row "opaque" s!" V={← dag v.value} unsafe={flag v.isUnsafe} all=[{names v.all}]"
  | .quotInfo v =>
    let k := match v.kind with | .type => "type" | .ctor => "ctor" | .lift => "lift" | .ind => "ind"
    return row "quot" s!" kind={k}"
  | .inductInfo v => return row "inductive" s!" params={v.numParams} indices={v.numIndices} \
      all=[{names v.all}] ctors=[{names v.ctors}] rec={flag v.isRec} unsafe={flag v.isUnsafe} \
      reflexive={flag v.isReflexive} nested={v.numNested}"
  | .ctorInfo v => return row "ctor" s!" induct={enc v.induct} cidx={v.cidx} \
      params={v.numParams} fields={v.numFields} unsafe={flag v.isUnsafe}"
  | .recInfo v =>
    let mut rules : Array String := #[]
    for r in v.rules do rules := rules.push s!"{enc r.ctor} {r.nfields} {← dag r.rhs}"
    return row "rec" s!" all=[{names v.all}] params={v.numParams} indices={v.numIndices} \
      motives={v.numMotives} minors={v.numMinors} k={flag v.k} unsafe={flag v.isUnsafe} \
      rules=[{"; ".intercalate rules.toList}]"

def kind : ConstantInfo → String
  | .axiomInfo _ => "axiom"
  | .defnInfo _ => "def"
  | .thmInfo _ => "theorem"
  | .opaqueInfo _ => "opaque"
  | .quotInfo _ => "quot"
  | .inductInfo _ => "inductive"
  | .ctorInfo _ => "ctor"
  | .recInfo _ => "recursor"

/-- Whether a name can be written into a row. Every output of this file is line-based and most are
tab-separated, and a quoted Lean name (`«a	b»`) may hold a tab or a line break, which would shift
or split a row and hide a constant from the checks that parse it. -/
def ctrlFree (s : String) : Bool := s.all fun (c : Char) => 32 ≤ c.toNat && c.toNat != 127

def rowSafe : Name → Bool
  | .anonymous => true
  | .str p s => rowSafe p && ctrlFree s
  | .num p _ => rowSafe p

/-- A predicate's value weakened to its body `∨ True`, given its type and value: as many λ as the
type has binders before `Prop` (PROOF_WEAKEN). -/
def orTrue : Expr → Expr → Option Expr
  | .forallE _ _ tb _, .lam n t b bi => (orTrue tb b).map (.lam n t · bi)
  | .sort .zero, body => some (mkApp2 (mkConst ``Or) body (mkConst ``True))
  | _, _ => none

/-- A declaration's line in the statement closure (PROOF_MODE=statements): a theorem's statement
alone, any other constant in full. -/
def statementLine (n : Name) (ci : ConstantInfo) : DagM String := do
  if ci.isTheorem then
    return s!"S\t{enc n}\t[{names ci.levelParams}]\tT={← dag ci.type}"
  declLine n ci

def hex16 (x : UInt64) : String :=
  let d := Nat.toDigits 16 x.toNat
  String.ofList (List.replicate (16 - d.length) '0' ++ d)

-- CONTROL DECLARATIONS (negative controls are inserted here, in a temporary copy only)

#eval show CoreM Unit from do
  let env ← getEnv
  let pkgString := (← IO.getEnv "PROOF_PKG").getD "ConcreteSpec"
  unless ["ConcreteSpec", "ConcreteSpecEvidence", "Concrete", "ConcreteChecks", "SpecAndEvidence",
      "Arm64"].contains pkgString do
    throwError s!"unknown PROOF_PKG '{pkgString}'"
  let pkg := Name.mkSimple pkgString
  let mode := (← IO.getEnv "PROOF_MODE").getD "theorems"
  unless ["theorems", "encoded", "constants", "modules", "generated", "imported", "environment", "decls", "heads",
      "examples", "dependents", "attributes", "statements"].contains mode do
    throwError s!"unknown PROOF_MODE '{mode}'"
  -- The checks library has no root module: its population is read only from the copy lib.sh
  -- writes, which imports every ConcreteChecks module, and an environment without one is refused.
  if pkg == `ConcreteChecks then
    if ["decls", "imported", "statements"].contains mode || (← IO.getEnv "PROOF_ROOT_ENV") == some "1" then
      throwError s!"PROOF_PKG=ConcreteChecks has no root module to import (PROOF_MODE={mode})"
    unless env.header.moduleNames.any (·.getRoot == `ConcreteChecks) do
      throwError "PROOF_PKG=ConcreteChecks: no ConcreteChecks module is imported (run through scripts/proofs/lib.sh)"
  let exportRoot := (← IO.getEnv "PROOF_EXPORT_ROOT").map String.toName
  if exportRoot.isSome && !["decls", "statements"].contains mode then
    throwError s!"PROOF_EXPORT_ROOT applies to PROOF_MODE=decls and statements, not {mode}"
  if mode == "statements" && exportRoot.isNone then
    throwError "PROOF_MODE=statements needs PROOF_EXPORT_ROOT"
  let importRoot : IO Environment := do
    let root := exportRoot.getD (if pkg == `SpecAndEvidence then `ConcreteSpecEvidence else pkg)
    let arts ← match ← IO.getEnv "PROOF_SETUP" with
      | some path => pure (← ModuleSetup.load path).importArts
      | none => pure {}
    importModules #[{ module := root }] {} (arts := arts)
  let env ← if ["decls", "imported", "statements"].contains mode ||
      ((← IO.getEnv "PROOF_ROOT_ENV") == some "1" &&
        ["encoded", "heads", "environment"].contains mode) then
    importRoot
  else pure env
  -- Fail closed, once, before any mode writes a row: every constant and module name of the
  -- environment (the population, the axioms its constants depend on, the inductive heads of
  -- `heads`, the modules) must be writable. One check covers every mode.
  for (n, _) in env.constants.map₁.toList ++ env.constants.map₂.toList do
    unless rowSafe n do
      throwError s!"theorems.lean: a constant name holds a control character, so no row can carry it: {repr (toString n)}"
  for m in env.header.moduleNames do
    unless rowSafe m do
      throwError s!"theorems.lean: a module name holds a control character: {repr (toString m)}"
  if mode == "decls" then
    let some path ← IO.getEnv "PROOF_NAMES" | throwError "PROOF_MODE=decls needs PROOF_NAMES"
    let some out ← IO.getEnv "PROOF_OUT" | throwError "PROOF_MODE=decls needs PROOF_OUT"
    let wanted : Std.HashSet String := Std.HashSet.ofList
      ((← IO.FS.lines path).toList.filter (· != ""))
    let mut found : Std.HashMap String (Name × ConstantInfo) := {}
    for (n, ci) in env.constants.map₁.toList ++ env.constants.map₂.toList do
      let s := enc n
      if wanted.contains s then
        if found.contains s then throwError s!"two constants encode as {s}"
        found := found.insert s (n, ci)
    let order := (found.toArray.map (·.1)).qsort (· < ·)
    let run : DagM Unit := do
      for s in order do
        let some (n, ci) := found[s]? | unreachable!
        let line ← declLine n ci
        modify fun st => { st with out := st.out.push line }
    let ((), st) ← (run.run {} : IO (Unit × Dag))
    -- Written to a file: `#eval` turns what it prints into a message, and a message of 400k lines
    -- took minutes to emit.
    IO.FS.writeFile out ("\n".intercalate st.out.toList ++ "\n")
    return
  if mode == "statements" then
    let targets := (((← IO.getEnv "PROOF_TARGETS").getD "").splitOn " ").filter (· != "") |>.map String.toName
    if targets.isEmpty then throwError "PROOF_MODE=statements needs PROOF_TARGETS"
    let some out ← IO.getEnv "PROOF_OUT" | throwError "PROOF_MODE=statements needs PROOF_OUT"
    let some index ← IO.getEnv "PROOF_INDEX" | throwError "PROOF_MODE=statements needs PROOF_INDEX"
    let weaken := (← IO.getEnv "PROOF_WEAKEN").map String.toName
    for t in targets do
      unless env.contains t do throwError s!"PROOF_TARGETS: no constant {t}"
    let mut closure : Std.HashMap Name ConstantInfo := {}
    let mut work := targets.toArray
    while !work.isEmpty do
      let n := work.back!
      work := work.pop
      if closure.contains n then continue
      let some ci := env.find? n | throwError s!"PROOF_MODE=statements: {n} is named but not declared"
      let ci ← if weaken != some n then pure ci else
        match ci with
        | .defnInfo v => match orTrue v.type v.value with
          | some value => pure (.defnInfo { v with value })
          | none => throwError s!"PROOF_WEAKEN: {n} is not a predicate whose value binds every argument"
        | _ => throwError s!"PROOF_WEAKEN: {n} is not a definition"
      closure := closure.insert n ci
      if ci.isTheorem then work := work ++ ci.type.getUsedConstants
      else
        let ((), used) := (Lake.Check.runForUsedConsts (m := StateM (Array Name)) ci
          fun m => modify (·.push m)).run #[]
        work := work ++ used
    if let some w := weaken then
      unless closure.contains w do throwError s!"PROOF_WEAKEN: {w} is not in the statement closure"
    let order := (closure.toArray.map fun (n, ci) => (enc n, n, ci)).qsort (·.1 < ·.1)
    let h ← IO.FS.Handle.mk out .write
    let mut lines : Array String := #[]
    for (_, n, ci) in order do
      -- Each declaration numbered on its own, so its rendering (and hash) does not depend on the
      -- rest of the closure.
      let (line, st) ← ((statementLine n ci).run {} : IO (String × Dag))
      let block := "\n".intercalate (st.out.push line).toList ++ "\n"
      h.putStr block
      lines := lines.push s!"{n}\t{kind ci}\t{hex16 (hash block)}"
    h.flush
    IO.FS.writeFile index ("\n".intercalate lines.toList ++ "\n")
    return
  let mut rows : Array String := #[]
  if mode == "examples" then
    -- The declarations scripts/proofs/lean_lex.py made from `example`s (scripts/proofs/trust_ban.sh).
    for (n, _) in env.constants.map₁.toList ++ env.constants.map₂.toList do
      if let .str _ s := n then
        if s.startsWith "⟪example⟫" then
          rows := rows.push s!"{n}\t{" ".intercalate (((← collectAxioms n).map toString).qsort (· < ·)).toList}"
  else if mode == "dependents" then
    let targets := (((← IO.getEnv "PROOF_TARGETS").getD "").splitOn " ").filter (· != "") |>.map String.toName
    if targets.isEmpty then throwError "PROOF_MODE=dependents needs PROOF_TARGETS"
    let isTarget := fun (n : Name) => targets.contains n
    let mut reach : Std.HashSet Name := {}
    for t in targets do
      unless env.contains t do throwError s!"PROOF_TARGETS: no constant {t}"
      if let some i := env.getModuleIdxFor? t then
        if let some m := env.header.moduleNames[i.toNat]? then reach := reach.insert m
    -- Every module importing a module of `reach`, to a fixpoint (no reliance on the header's order).
    let mut grown := true
    while grown do
      grown := false
      for (m, d) in env.header.moduleNames.zip env.header.moduleData do
        if !reach.contains m && d.imports.any (reach.contains ·.module) then
          reach := reach.insert m; grown := true
    let candidates := (env.constants.map₁.toList ++ env.constants.map₂.toList).filter fun (n, _) =>
      match env.getModuleIdxFor? n with
      | some i => (env.header.moduleNames[i.toNat]?.map reach.contains).getD false
      | none => true
    let mentions := fun (ci : ConstantInfo) =>
      let es := match ci with
        | .defnInfo v => #[v.type, v.value] | .thmInfo v => #[v.type, v.value]
        | .opaqueInfo v => #[v.type, v.value] | _ => #[ci.type]
      let cs := es.foldl (fun acc e => acc ++ e.getUsedConstants) #[]
      match ci with | .inductInfo v => cs ++ v.ctors.toArray | _ => cs
    let mut reaching : Std.HashSet Name := Std.HashSet.ofList targets
    grown := true
    while grown do
      grown := false
      for (n, ci) in candidates do
        if !reaching.contains n && (mentions ci).any reaching.contains then
          reaching := reaching.insert n; grown := true
    for (n, ci) in candidates do
      if reaching.contains n && !isTarget n then
        let isExample := match n with | .str _ s => s.startsWith "⟪example⟫" | _ => false
        if ci matches .thmInfo _ || isExample || (← (Meta.isProp ci.type).run') then
          rows := rows.push s!"uses\t{n}"
      if let some i := Compiler.getImplementedBy? env n then
        if isTarget n || isTarget i then rows := rows.push s!"impl\t{n}\t{i}"
  else if mode == "attributes" then
    for (_, entry) in (Compiler.CSimp.ext.getState env).map.toList do
      if inPopulation env entry.thmName pkg then
        rows := rows.push s!"csimp\t{privateToUserName entry.fromDeclName}\t{privateToUserName entry.toDeclName}"
    for (n, _) in env.constants.map₁.toList ++ env.constants.map₂.toList do
      if !inPopulation env n pkg then continue
      if let some target := Compiler.getImplementedBy? env n then
        rows := rows.push s!"implemented_by\t{privateToUserName n}\t{privateToUserName target}"
      if isExtern env n then
        rows := rows.push s!"extern\t{privateToUserName n}"
  else if mode == "imported" || mode == "environment" then
    let listRoot ← match ← IO.getEnv "PROOF_LIST_ROOT" with
      | none => pure pkg
      | some "Arm64" => pure `Arm64
      | some other => throwError s!"unknown PROOF_LIST_ROOT '{other}'"
    for m in env.header.moduleNames do
      if m.getRoot == listRoot || (listRoot == `SpecAndEvidence &&
          (m.getRoot == `ConcreteSpec || m.getRoot == `ConcreteSpecEvidence)) then
        rows := rows.push (nm m)
  else
    let consts := env.constants.map₁.toList ++ env.constants.map₂.toList
    for (n, ci) in consts do
      if !inPopulation env n pkg then continue
      let axs := fun () => do
        return " ".intercalate (((← collectAxioms n).map toString).qsort (· < ·)).toList
      if mode == "constants" then
        rows := rows.push s!"{n}\t{kind ci}\t{← axs ()}"
      else if ci matches .thmInfo _ then
        if mode == "modules" then
          if let some i := env.getModuleIdxFor? n then
            if let some m := env.header.moduleNames[i.toNat]? then rows := rows.push (nm m)
        else if mode == "generated" then
          if (← findDeclarationRanges? n).isNone then rows := rows.push s!"{n}"
        else if mode == "encoded" then
          rows := rows.push s!"{n}\t{enc n}"
        else if mode == "heads" then
          -- A universe-monomorphic theorem whose statement is, as written, an inductive type
          -- applied to arguments (no binder). Such a statement is in weak head normal form, so two
          -- statements with different inductive heads are never definitionally equal.
          if ci.levelParams.isEmpty then
            if let .const h _ := ci.type.getAppFn then
              if let some (.inductInfo _) := env.find? h then
                rows := rows.push s!"{enc n}\t{enc h}"
        else
          rows := rows.push s!"{n}\t{← axs ()}"
  for r in (rows.qsort (· < ·)).toList.eraseDups do IO.println r
