#!/usr/bin/env bash
# Import fidelity (ISS-0085), over every module the lakefile's targets build:
# - census: no two modules export one declaration with different bodies, except the rows of
#   import_fidelity_exceptions.tsv; no row is stale, and no row pairs two unsealed modules this
#   project owns (its own, or a pinned Lake package's);
# - owners: every equation lemma (any name Lean reserves for on-demand realization) of a project or
#   pinned-package definition, public or private to its definer, is exported by that definition's
#   equation owner and by no other module, except the reseal items pinned in
#   import_fidelity_reseal.tsv (one row per name); no pin is stale. A name private to its exporter
#   is skipped only as the exporter's own definition's or as another module's matcher support.
# - vendored definers: the modules of the vendored DeepMind Arm64 model (the .lean rows of
#   vendor/deepmind-arm64/PROVENANCE, built by the lakefile's Arm64 library from that directory) are
#   their own defining modules and cannot be edited to carry owner lines, so the equation lemmas Lean
#   realizes for their definitions in other project modules are admitted and counted, not refused.
#   Coordinator default under the owner risk rule, writer-applied 2026-12-10 (docs/decisions.md,
#   "Vendored definitions under import fidelity"); controls vendored-definer, non-vendored-definer
#   and stale-vendored. The census mode is unchanged: two modules realizing one vendored lemma with
#   different bodies still fail it, so such lemmas belong in one module the others import.
# - isolation (R-0746): the modules import_fidelity_isolated.tsv lists have no vendored module in
#   their import closure, read from the .olean files (probe mode `isolated`); controls
#   isolation-chain, isolation-clean, isolation-stale, isolation-id, isolation-model, isolation-plant
#   and isolation-plant-import.
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/../lib/gate_env.sh"
cd "$(dirname "${BASH_SOURCE[0]}")/../../.."
source scripts/checks/lib/git_sandbox.sh
git_sandbox
work=$(mktemp -d)
# Every tool runs through bounded_tool (lib/bounded.sh) at a registered site
# (scripts/checks/compiler/wrong_compiler.lean, `toolSites`): a tool's failure (Lake or Lean without
# a source error, a probe run that reports no answer, a failed helper) makes this gate INCOMPLETE
# (exit 3), never a failed check. The trap writes to the gate's saved stdout: a tool's failure
# exits inside bounded_tool, while its caller's redirection into a log is still in effect.
trap 'rc=$?; bounded_summary >&"${BOUNDED_STDOUT:-1}" || true
  if declare -F bounded_incomplete >/dev/null && bounded_incomplete; then
    echo "INCOMPLETE: a bounded run timed out twice or lost its runner, or a tool failed (status $rc); not a pass" >&"${BOUNDED_STDOUT:-1}"; rc=3
  fi
  rm -rf "$work"; exit "$rc"' EXIT
BOUNDED_PARENT="$work"
source scripts/checks/lib/bounded.sh
# lake_class, for bounded_tool.
source scripts/checks/lib/slice0_sources.sh
# The probed roots are every module the lakefile's targets build (libraries' roots and globs, the
# executable's root), read from lakefile.toml by mutant_build, never a hand-written list. Dynamic
# imports are invisible to Lake's import scan, so build exactly these roots first.
roots_list=$(bounded_tool fidelity:workspace-modules \
  bounded_run -i /dev/null 60 -- python3 -I scripts/checks/lib/mutant_build.py workspace-modules)
mapfile -t roots <<<"$roots_list"
[ -n "$roots_list" ] && [ "${#roots[@]}" -gt 0 ] || { echo "import fidelity: lakefile.toml names no module" >&2; exit 1; }
bounded_tool -c lake_class -l "$work/lake-build.log" fidelity:library-build \
  bounded_run -i /dev/null 1800 -- lake build "${roots[@]}" >"$work/lake-build.log" 2>&1 ||
  { tail -n 200 "$work/lake-build.log" >&2; echo "import fidelity: lake build failed" >&2; exit 1; }
# Sealed modules: the pinned stage-interface manifest (scripts/checks/stage_interfaces.sh).
awk '{ sub(/\.lean$/, "", $2); gsub("/", ".", $2); print $2 }' scripts/checks/lib/stage_interfaces.sha256 \
  >"$work/sealed.txt"
[ "$(wc -l <"$work/sealed.txt")" = 22 ] || { echo "import fidelity: sealed manifest is not 22 modules" >&2; exit 1; }
project_lib=$(pwd)/.lake/build/lib/lean
# Pinned Lake packages (lean-compiler-backend today) live under the manifest's packages directory;
# the owners mode covers their definitions too (owners in the probe below).
packages_dir=$(bounded_tool fidelity:packages-dir bounded_run -i lake-manifest.json 60 -- \
  python3 -I -c 'import json, sys; print(json.load(sys.stdin).get("packagesDir", ".lake/packages"))')
dep_root=$(pwd)/$packages_dir

# ISS-0085 import fidelity. Lean realizes a reserved name (f.eq_def, f.eq_<n>, f.eq_unfold, f.induct,
# f.fun_cases, f.match_<n>.congr_eq_<m>, ...) lazily, in the first module that needs it, often with
# match support private to that module. Two modules that do so independently export the same public
# theorem with different bodies. Rule:
# - A definition owned by this project has one equation owner, which realizes every reserved name of
#   it that any module uses, one line per name family, in core Lean:
#     #guard_msgs (drop info) in #print axioms f.<kind>
#   The owner is the module that defines it. A sealed definer is the exception: its owner is the
#   unsealed module `<Root>.SealedEquations.<rest of the definer's name>` until a reseal moves the
#   lines to the definer, and every module that uses those names imports it. A sealed module may
#   still export reserved names of another sealed module's definitions (its imports are frozen);
#   removing those needs a reseal. A private definition's equation lemmas keep its definer's private
#   prefix (`_private.<Definer>.0.f.eq_1`), so independent importers export one name: they follow
#   the same rule, and a sealed definer's private names, which its owner module cannot name, are
#   exported by whichever module realizes them until the reseal. Both reseal kinds are pinned, one
#   row `definer<TAB>exporter<TAB>name` each, in import_fidelity_reseal.tsv; the reseal removes the
#   rows it settles, one row per name. A name private to the exporting module itself
#   (`_private.<Exporter>.0.…`) cannot be exported by another module; it is skipped only when it
#   belongs to the exporter's own definitions (their lemmas and matchers) or is the matcher support
#   Lean realizes per module for another module's matcher (`<matcher>.eq_<n>`,
#   `<matcher>.splitter`). Any other one, such as an imported definition's `eq_1` realized
#   privately, fails. The owners mode enforces this with Lean's own reserved-name predicates
#   (`isReservedName`, applied to the user name of an exporter-private name), so a new realization
#   kind is covered without a list here.
# - The definitions of pinned Lake packages (lean-compiler-backend) follow the same rule with the
#   definer as owner: the package realizes every reserved name its own modules or this project use
#   in the defining module, and no other module exports one.
# - import_fidelity_exceptions.tsv lists only definitions this project cannot own, those of Lean
#   itself, realized independently by modules that cannot share an owner (a sealed module or Lean on
#   one side). A row between two unsealed modules this project owns (project or package) is
#   refused: Lean core equations that project modules need are realized once in
#   ConcreteSpec/CoreEquations.lean, which the realizing modules import. A row is not harmless in
#   itself: an environment that imports both modules keeps the realization it loaded last. The
#   external re-check (scripts/proofs/external.sh) therefore renders the declarations it compares in
#   the environment the export was made from, so no row can make its declaration-fidelity step
#   compare two realizations; that step itself fails if one ever does.

mkdir -p "$work/probe"
cat >"$work/probe/ImportFidelityProbe.lean" <<'LEAN'
module
import Lean
import all Lean.Elab.Idbg

open Lean

-- Use the private kernel data, as Lean does for a non-module import.
-- Read it directly so duplicate realizations are still attributed to their
-- exporting modules. Older, non-module files store all declarations in one part.
def readDeclarations (moduleName : Name) : IO ModuleData := do
  let path ← findOLean moduleName
  let (data, _) ← readModuleData path
  if !data.isModule then
    return data
  let parts ← readModuleDataParts #[path, OLeanLevel.server.adjustFileName path,
    OLeanLevel.private.adjustFileName path]
  let some (privateData, _) := parts[2]?
    | throw (IO.userError s!"missing private declarations for {moduleName}")
  return privateData

def bodyDigest (decl : ConstantInfo) : IO String := do
  let some body := decl.value? (allowOpaque := true)
    | throw (IO.userError s!"divergent declaration {decl.name} has no body")
  -- Serialize the expression tree, including private names and universe levels.
  -- Lean's serializer omits source metadata.
  IO.FS.withTempFile fun handle path => do
    handle.putStr (Idbg.exprToJson body).compress
    handle.flush
    let output ← IO.Process.output { cmd := "sha256sum", args := #[path.toString] }
    if output.exitCode != 0 then
      throw (IO.userError s!"cannot hash {decl.name}: {output.stderr}")
    return (output.stdout.splitOn " ").head!

def isDigest (value : String) : Bool :=
  value.length == 64 && value.toList.all (fun c => c.isDigit || ('a' ≤ c && c ≤ 'f'))

def sameTheoremStatement : ConstantInfo → ConstantInfo → Bool
  | .thmInfo left, .thmInfo right => left.levelParams == right.levelParams && left.type == right.type
  | _, _ => false

/-- A project module is one whose `.olean` Lean finds under the project library (`-`: none). -/
def isProjectModule (projectLib : String) (moduleName : Name) : IO Bool := do
  if projectLib == "-" then
    return false
  try
    let path ← findOLean moduleName
    return path.toString.startsWith (projectLib ++ "/")
  catch _ =>
    return false

/-- Whether every root is read from the project library (`-`: no check). A pinned package may have
a module of the same name (LCB's executable root `Main`, like the compiler's), which Lean would
find first on a search path listing the package library first; the audit would then read the
package's module in place of the project's. Each root read from elsewhere is named on stderr, and
the mode that asked answers 1 (refused), as for a malformed input. -/
def projectRootsHold (projectLib : String) (roots : List String) : IO Bool := do
  if projectLib == "-" then
    return true
  let mut holds := true
  for root in roots do
    unless ← isProjectModule projectLib root.toName do
      IO.eprintln s!"root {root} is read from {← findOLean root.toName}, outside the project library {projectLib}"
      holds := false
  return holds

/-- `A.B.C ↦ A.SealedEquations.B.C`: the equation owner of a sealed definer. -/
def sealedOwner (definer : Name) : Option Name :=
  match definer.components with
  | root :: next :: rest => some ((next :: rest).foldl Name.append (root ++ `SealedEquations))
  | _ => none

/-- The definer `A.B.C` an owner module `A.SealedEquations.B.C` stands for. -/
def ownerFor? (moduleName : Name) : Option Name :=
  match moduleName.components with
  | root :: `SealedEquations :: next :: rest => some ((next :: rest).foldl Name.append root)
  | _ => none

/-- The longest proper prefix of `name` that is a declaration: the definition a reserved name
belongs to (`f` for `f.eq_1`, `f.match_1` for `f.match_1.congr_eq_1`). -/
partial def baseOf (env : Environment) : Name → Option Name
  | .str p _ | .num p _ => if env.contains p then some p else baseOf env p
  | .anonymous => none

def census (projectLib depRoot : String) (sealed : NameSet) (exceptions : String)
    (roots : List String) : IO UInt32 := do
  unless ← projectRootsHold projectLib roots do return 1
  let mut pending : Std.HashSet String := {}
  let mut status : UInt32 := 0
  -- Each row names the declaration, the sorted module pair, and their respective
  -- body digests, followed by the tracking issue and an explanation.
  for line in (← IO.FS.lines exceptions) do
    let [decl, left, right, leftDigest, rightDigest, "ISS-0085", cause] := line.splitOn "\t"
      | do IO.eprintln s!"malformed ISS-0085 exception in {exceptions}: {line}"; return 1
    let key := String.intercalate "\t" [decl, left, right, leftDigest, rightDigest]
    if decl.isEmpty || left.isEmpty || left >= right || !isDigest leftDigest ||
        !isDigest rightDigest || cause.trimAscii.isEmpty || pending.contains key then
      IO.eprintln s!"invalid or duplicate ISS-0085 exception in {exceptions}: {line}"
      return 1
    -- A module this project changes: its own, or one of a pinned Lake package (`owners`).
    let unsealedOwned (m : String) : IO Bool := do
      return ((← isProjectModule projectLib m.toName) || (← isProjectModule depRoot m.toName)) &&
        !sealed.contains m.toName
    if (← unsealedOwned left) && (← unsealedOwned right) then
      IO.eprintln s!"exception row between unsealed owned modules at {key}: realize the definition's equations in one module both import"
      status := 1
    pending := pending.insert key
  let mut seen : NameSet := {}
  let mut todo := roots.map String.toName
  let mut declarations : Std.HashMap Name (List (String × ConstantInfo)) := {}
  while let moduleName :: rest := todo do
    todo := rest
    if seen.contains moduleName then
      continue
    seen := seen.insert moduleName
    let data ← readDeclarations moduleName
    todo := data.imports.toList.map (·.module) ++ todo
    let moduleLabel := moduleName.toString
    for decl in data.constants do
      let previous := declarations[decl.name]?.getD []
      for (otherLabel, other) in previous do
        if decl == other then
          continue
        let ((left, leftDecl), (right, rightDecl)) :=
          if moduleLabel < otherLabel then ((moduleLabel, decl), (otherLabel, other))
          else ((otherLabel, other), (moduleLabel, decl))
        let key := String.intercalate "\t"
          [decl.name.toString, left, right, ← bodyDigest leftDecl, ← bodyDigest rightDecl]
        if sameTheoremStatement leftDecl rightDecl && pending.contains key then
          pending := pending.erase key
        else
          IO.eprintln s!"shared declaration differs at {key}"
          status := 1
      declarations := declarations.insert decl.name ((moduleLabel, decl) :: previous)
  for key in pending do
    IO.eprintln s!"stale ISS-0085 exception at {key}"
    status := 1
  return status

/-- `_private.A.B.0.rest ↦ A.B`: the module whose private scope a private name belongs to. -/
def privateModule? (name : Name) : Option Name :=
  match privatePrefix? name with
  | some (.num p 0) => some (p.replacePrefix privateHeader .anonymous)
  | _ => none

/-- The kind of a name private to the module that exports it. -/
inductive OwnKind where
  /-- A reserved name of the exporter's own definition (public or private), or of its matchers. -/
  | definition
  /-- `<matcher>.eq_<n>` or `<matcher>.splitter` of another module's matcher `<base>.match_<k>`:
  the matcher support Lean realizes per module. -/
  | matcherSupport
  /-- Anything else: a reserved name of another module's definition, realized privately. -/
  | other (base definer : Name)

/-- Classify a reserved name private to its exporter. Its base is the longest proper prefix that is
a declaration, looked up first among the exporter's private declarations and then, with the
private prefix removed, among every module's. -/
def classifyOwn (env : Environment) (exporter : Name) (name : Name) : IO OwnKind := do
  let some base := (baseOf env name).orElse fun _ => baseOf env (privateToUserName name)
    | throw (IO.userError s!"reserved name {name} of {exporter} has no base declaration")
  let some definerIndex := env.getModuleIdxFor? base
    | throw (IO.userError s!"base {base} of {name} has no module")
  let definer := env.header.moduleNames[definerIndex.toNat]!
  if definer == exporter then
    return .definition
  let support := match privateToUserName name with
    | .str matcher "splitter" => matcher == base
    | .str matcher last => matcher == base && last.startsWith "eq_" && (last.drop 3).isNat
    | _ => false
  if support && Meta.isMatcherCore env base then
    return .matcherSupport
  return .other base definer

/-- Every reserved name a project module, or a module of a pinned Lake package, exports, attributed
to its definition's equation owner. The definitions covered are the project's and those of its
pinned Lake packages (`depRoot`, Lake's packages directory: lean-compiler-backend today, which
this project changes and pins; a package it could not change would need its own decision here),
not Lean's own. A name private to the exporting module is unique to it: it is skipped only when
it belongs to the exporter's own definition (`OwnKind.definition`) or is another module's matcher
support (`OwnKind.matcherSupport`), and fails otherwise. Every other name, public or private to
its definer, is checked. The reseal items, which no owner line can remove before a reseal, are
pinned in `pins` (rows `definer<TAB>exporter<TAB>name`, one row per name): a sealed definer's
name exported by another sealed module (both import lists are frozen), or private to a sealed
definer (its owner module cannot name it). A package definition's owner is its definer. -/
def owners (projectLib depRoot : String) (sealed vendored : NameSet) (pins : String)
    (roots : List String) : IO UInt32 := do
  unless ← projectRootsHold projectLib roots do return 1
  let mut pending : Std.HashSet String := {}
  let mut pinnedNames : Std.HashMap String String := {}
  for line in (← IO.FS.lines pins) do
    let [definer, exporter, name] := line.splitOn "\t"
      | do IO.eprintln s!"malformed reseal item in {pins}: {line}"; return 1
    if definer.isEmpty || exporter.isEmpty || name.isEmpty || pending.contains line then
      IO.eprintln s!"invalid or duplicate reseal item in {pins}: {line}"
      return 1
    -- One exporter per name: a second row for a name is a second realizer, the ISS-0085
    -- condition itself, never a reseal item.
    if let some other := pinnedNames[name]? then
      IO.eprintln s!"reseal item {name} is pinned twice in {pins}: {other} and {line}"
      return 1
    pending := pending.insert line
    pinnedNames := pinnedNames.insert name line
  -- Load the environment extensions: some reserved-name predicates read them (matcher info for
  -- `match_<n>.congr_eq_<m>`, sparse-casesOn info for `else_eq`).
  unsafe enableInitializersExecution
  let env ← importModules (roots.toArray.map ({ module := ·.toName })) {} (loadExts := true)
  let names := env.header.moduleNames
  let mut project : NameSet := {}
  let mut package : NameSet := {}
  for moduleName in names do
    if ← isProjectModule projectLib moduleName then
      project := project.insert moduleName
    else if ← isProjectModule depRoot moduleName then
      package := package.insert moduleName
  let mut status : UInt32 := 0
  -- Every vendored definer must be a module of this project's build (a stale list fails).
  for definer in vendored do
    unless project.contains definer do
      IO.eprintln s!"vendored module {definer} is not a project module of this build"
      status := 1
  let mut checked := 0
  let mut vendoredRealized := 0
  let mut packageOwned := 0
  let mut sealedPairs := 0
  let mut sealedPrivate := 0
  let mut ownDefinition := 0
  let mut matcherSupport := 0
  for h : index in [0:names.size] do
    let moduleName := names[index]
    unless project.contains moduleName || package.contains moduleName do
      continue
    if let some definer := ownerFor? moduleName then
      unless sealed.contains definer && project.contains definer do
        IO.eprintln s!"{moduleName} is an equation-owner module, but {definer} is not a sealed project module"
        status := 1
        continue
    for name in env.header.moduleData[index]!.constNames do
      -- A name private to its exporter is reserved when its user name is: Lean's predicates miss
      -- `_private.<E>.0.f.eq_1` of an imported `f` (its prefix is no declaration), the
      -- realization this check exists to catch.
      let own := privateModule? name == some moduleName
      unless isReservedName env name || (own && isReservedName env (privateToUserName name)) do
        continue
      if own then
        match ← classifyOwn env moduleName name with
        | .definition => ownDefinition := ownDefinition + 1
        | .matcherSupport => matcherSupport := matcherSupport + 1
        | .other base definer =>
          if vendored.contains definer then
            vendoredRealized := vendoredRealized + 1
            continue
          IO.eprintln s!"reserved name {name} private to {moduleName} belongs to {base} of {definer}: neither {moduleName}'s own definition nor matcher support"
          status := 1
        continue
      let some base := baseOf env name
        | throw (IO.userError s!"reserved name {name} of {moduleName} has no base declaration")
      let some definerIndex := env.getModuleIdxFor? base
        | continue
      let definer := names[definerIndex.toNat]!
      if definer == moduleName then
        if package.contains definer then packageOwned := packageOwned + 1
        continue
      if vendored.contains definer then
        vendoredRealized := vendoredRealized + 1
        continue
      if package.contains definer then
        IO.eprintln s!"equation lemma {name} of {definer} is exported by {moduleName}, not by its owner {definer}"
        status := 1
        continue
      unless project.contains definer do
        continue
      checked := checked + 1
      let owner := if sealed.contains definer then (sealedOwner definer).getD definer else definer
      if moduleName == owner then
        continue
      if sealed.contains definer && (sealed.contains moduleName || isPrivateName name) then
        let key := s!"{definer}\t{moduleName}\t{name}"
        if pending.contains key then
          pending := pending.erase key
          if sealed.contains moduleName then sealedPairs := sealedPairs + 1
          else sealedPrivate := sealedPrivate + 1
        else
          IO.eprintln s!"reseal item {name} of {definer} exported by {moduleName} is not pinned"
          status := 1
        continue
      IO.eprintln s!"equation lemma {name} of {definer} is exported by {moduleName}, not by its owner {owner}"
      status := 1
  for key in pending do
    IO.eprintln s!"stale reseal item {key}"
    status := 1
  if status == 0 then
    IO.println s!"{checked} {sealedPairs} {sealedPrivate} {ownDefinition} {matcherSupport} {packageOwned} {vendoredRealized}"
  return status

/-- The declarations each root module exports itself, except those private to the root (the
toolchain-bump fixture). -/
def exports (roots : List String) : IO UInt32 := do
  for root in roots do
    let data ← readDeclarations root.toName
    for name in data.constNames do
      unless privateModule? name == some root.toName do
        IO.println s!"{root}\t{name}"
  return 0

/-- The import closure of `root` as the `.olean` files record it: each module reached, with a
shortest import chain from `root` to it (breadth first, in each module's import order). -/
partial def importChains (root : Name) : IO (Std.HashMap Name (List Name)) := do
  let mut chains : Std.HashMap Name (List Name) := ({} : Std.HashMap Name (List Name)).insert root [root]
  let mut queue : Array Name := #[root]
  let mut next := 0
  while h : next < queue.size do
    let moduleName := queue[next]
    next := next + 1
    let (data, _) ← readModuleData (← findOLean moduleName)
    let chain := chains[moduleName]?.getD [moduleName]
    for i in data.imports do
      unless chains.contains i.module do
        chains := chains.insert i.module (chain ++ [i.module])
        queue := queue.push i.module
  return chains

/-- Import isolation (R-0746): each row `MODULE<TAB>R-NNNN<TAB>reason` of `rules` names a project
module whose import closure must hold no module of `forbiddenList` (one module name per line, the
vendored model's modules in the audit). A malformed, duplicate or reasonless row, a row whose item is
not exactly `R-` and four ASCII digits, an empty rules or forbidden list, and a row naming no
project module of this build (a stale row) are refused; so is every forbidden module a row's
closure reaches, named with a shortest import chain. A passing run prints each row's module and
closure size. -/
def isolated (projectLib forbiddenList rules : String) : IO UInt32 := do
  let forbidden := (← IO.FS.lines forbiddenList).toList
  if forbidden.isEmpty || forbidden.any (·.isEmpty) then
    IO.eprintln s!"the forbidden module list {forbiddenList} is empty or has an empty row"
    return 1
  let rows := (← IO.FS.lines rules).toList
  if rows.isEmpty then
    IO.eprintln s!"the isolation rules {rules} name no module"
    return 1
  let mut seen : NameSet := {}
  let mut modules : Array Name := #[]
  for line in rows do
    let [m, item, reason] := line.splitOn "\t"
      | do IO.eprintln s!"malformed isolation rule in {rules}: {line}"; return 1
    unless item.length == 6 && item.startsWith "R-" && (item.drop 2).all Char.isDigit do
      IO.eprintln s!"isolation rule in {rules} names no roadmap item R-NNNN: {line}"
      return 1
    if m.isEmpty || reason.trimAscii.isEmpty || seen.contains m.toName then
      IO.eprintln s!"invalid or duplicate isolation rule in {rules}: {line}"
      return 1
    -- `findOLean` names the first search-path candidate even when no `.olean` is there.
    unless (← isProjectModule projectLib m.toName) && (← (← findOLean m.toName).pathExists) do
      IO.eprintln s!"isolated module {m} is not a project module of this build"
      return 1
    seen := seen.insert m.toName
    modules := modules.push m.toName
  let mut status : UInt32 := 0
  for m in modules do
    let chains ← importChains m
    let reached := forbidden.filterMap fun f => (f, ·) <$> chains[f.toName]?
    for (f, chain) in reached do
      IO.eprintln s!"isolated module {m} reaches forbidden module {f}: {" -> ".intercalate (chain.map (·.toString))}"
    if reached.isEmpty then IO.println s!"{m}\t{chains.size}" else status := 1
  return status

public def probeMain (args : List String) : IO UInt32 := do
  initSearchPath (← findSysroot)
  match args with
  | "census" :: projectLib :: depRoot :: sealedList :: exceptions :: root :: others =>
    let sealed := (← IO.FS.lines sealedList).foldl (fun set line => set.insert line.toName) {}
    census projectLib depRoot sealed exceptions (root :: others)
  | "owners" :: projectLib :: depRoot :: sealedList :: vendoredList :: pins :: root :: others =>
    let sealed := (← IO.FS.lines sealedList).foldl (fun set line => set.insert line.toName) {}
    let vendored := (← IO.FS.lines vendoredList).foldl (fun set line => set.insert line.toName) {}
    owners projectLib depRoot sealed vendored pins (root :: others)
  | "exports" :: root :: others => exports (root :: others)
  | ["isolated", projectLib, forbiddenList, rules] => isolated projectLib forbiddenList rules
  | _ => throw (IO.userError "usage: census LIB DEPS SEALED EXCEPTIONS ROOT... | owners LIB DEPS SEALED VENDORED PINS ROOT... | exports ROOT... | isolated LIB FORBIDDEN RULES")
LEAN
# The probe is a `module` (for `import all`), which cannot import the non-module
# Concrete.CheckAnswer: it is compiled once, and run through a non-module file that reports the
# status `probeMain` returns as its answer. That status is the check's verdict: 1 for a divergence,
# a stale or missing pin, and a malformed, invalid or duplicate row of the exceptions or pins file
# it checks. An exception (an unreadable file, a module that does not load, a failed `git
# hash-object`) escapes unreported: a tool failure, never a verdict.
cat >"$work/probe/ImportFidelityRun.lean" <<'LEAN'
import ImportFidelityProbe
import Concrete.CheckAnswer

def main (args : List String) : IO UInt32 := do
  Concrete.CheckAnswer.report (← probeMain args)
LEAN
bounded_tool -c lake_class -l "$work/probe/build.log" fidelity:probe-build \
  bounded_run -i /dev/null 300 -- lake env lean --root="$work/probe" -DwarningAsError=true -DautoImplicit=false \
  -o "$work/probe/ImportFidelityProbe.olean" "$work/probe/ImportFidelityProbe.lean" >"$work/probe/build.log" 2>&1 ||
  { cat "$work/probe/build.log" >&2; echo "import fidelity: elaborating the probe failed" >&2; exit 1; }

# Keep the fixture closure small so it has no unrelated baseline divergences.
# Importing this module alone does not realize countOperand.eq_2.
cat >"$work/CensusNeither.lean" <<'LEAN'
prelude
import Init.Tactics
import Init.SimpLemmas

inductive Op where
  | plain : Bool → Op
  | wrapping : Op

def countOperand : Op → Bool
  | .plain true => true
  | _ => false
LEAN
for module in CensusReference CensusConsumer CensusThird; do
  cat >"$work/$module.lean" <<LEAN
prelude
import CensusNeither

theorem ${module}_countOperand : countOperand .wrapping = false := by
  simp only [countOperand]
LEAN
done

# Owner fixture (also the toolchain-bump fixture of the rd63 ruling): the same definitions
# (structural, non-recursive with a match, well-founded, and a private one behind a public wrapper)
# without an owner (Eq.Defs), with the owner lines for every reserved name family they have
# (Eq.Owned), and with the public ones in a sealed definer's owner module (Eq.SealedEquations.Defs),
# which cannot name the private definition; one importer of each runs every downstream use.
mkdir -p "$work/Eq/SealedEquations"
definitions() {
  cat <<LEAN
namespace $1
def len : List Nat → Nat
  | [] => 0
  | _ :: xs => len xs + 1
def pick : Nat → Bool → Nat
  | 0, _ => 1
  | n+1, true => n
  | n+1, false => n + 2
def wf (n : Nat) : Nat := if n = 0 then 0 else wf (n - 1) + 1
termination_by n
decreasing_by omega
private def hid : List Nat → Nat
  | [] => 0
  | _ :: xs => hid xs + 1
def viaHid (xs : List Nat) : Nat := hid xs
end $1
LEAN
}
public_kinds="len.eq_def len.eq_1 len.eq_unfold len.induct len.induct_unfolding len.fun_cases
  len.fun_cases_unfolding pick.eq_def pick.eq_1 pick.eq_unfold pick.fun_cases
  pick.fun_cases_unfolding pick.match_1.congr_eq_1 wf.eq_def wf.eq_1 wf.eq_unfold wf.induct
  wf.induct_unfolding wf.fun_cases wf.fun_cases_unfolding viaHid.eq_1"
private_kinds="hid.eq_def hid.eq_1"
owner_lines() {
  local namespace=$1
  local kind
  shift
  for kind in "$@"; do
    echo "#guard_msgs (drop info) in #print axioms $namespace.$kind"
  done
}
uses() {
  cat <<LEAN
theorem $1_simp : $1.len [1, 2] = 2 := by simp [$1.len]
theorem $1_unfold : $1.len [] = 0 := by unfold $1.len; rfl
theorem $1_rw (xs : List Nat) : $1.len (1::xs) = $1.len xs + 1 := by rw [$1.len.eq_def]
theorem $1_induct (xs : List Nat) : $1.len xs ≥ 0 := by induction xs using $1.len.induct <;> omega
theorem $1_induct_unfolding (xs : List Nat) : $1.len xs ≥ 0 := by
  induction xs using $1.len.induct_unfolding <;> omega
theorem $1_fun_cases (n : Nat) (b : Bool) : $1.pick n b ≥ 0 := by fun_cases $1.pick n b <;> omega
theorem $1_cases_using (n : Nat) (b : Bool) : $1.pick n b ≥ 0 := by
  cases n, b using $1.pick.fun_cases <;> simp [$1.pick]
theorem $1_pick_simp (n : Nat) : $1.pick (n+1) true = n := by simp [$1.pick]
theorem $1_pick_split (n : Nat) (b : Bool) : $1.pick n b ≥ 0 := by unfold $1.pick; split <;> omega
theorem $1_wf (n : Nat) : $1.wf n = n := by
  induction n using $1.wf.induct <;> rw [$1.wf] <;> simp_all <;> omega
theorem $1_private : $1.viaHid [1, 2] = 2 := by cbv
LEAN
}
# shellcheck disable=SC2086 # the kind lists are whitespace-separated words
{ definitions U; owner_lines U $public_kinds $private_kinds; } >"$work/Eq/Owned.lean"
definitions T >"$work/Eq/Defs.lean"
# shellcheck disable=SC2086
{ echo "import Eq.Defs"; owner_lines T $public_kinds; } >"$work/Eq/SealedEquations/Defs.lean"
{ echo "import Eq.Defs"; uses T; } >"$work/Eq/UseBare.lean"
{ echo "import Eq.Owned"; uses U; } >"$work/Eq/UseOwned.lean"
{ echo "import Eq.SealedEquations.Defs"; uses T; } >"$work/Eq/UseSealed.lean"
# A toolchain that realized an imported definition's equation lemmas privately in the importer
# (`_private.Eq.UsePlant.0.T.len.eq_1`) would export names no owner line can share. Lean 4.35 never
# does, so this module adds such names directly.
cat >"$work/Eq/UsePlant.lean" <<'LEAN'
import Lean
import Eq.Defs
open Lean Elab Command in
run_cmd liftCoreM do
  for suffix in [`eq_1, `eq_def, `induct] do
    let name := mkPrivateName (← getEnv) (`T.len ++ suffix)
    addDecl (.thmDecl { name, levelParams := [], type := mkConst ``True, value := mkConst ``True.intro })
LEAN

for module in CensusNeither CensusReference CensusConsumer CensusThird Eq/Defs Eq/Owned \
    Eq/SealedEquations/Defs Eq/UseBare Eq/UseOwned Eq/UseSealed Eq/UsePlant; do
  bounded_tool -c lake_class -l "$work/module.log" fidelity:control-module \
    bounded_run -i /dev/null 120 -- lake env bash -c '
      export LEAN_PATH="$1:$LEAN_PATH"
      exec lean --root="$1" -DwarningAsError=true -DautoImplicit=false -o "$1/$2.olean" "$1/$2.lean"
    ' _ "$work" "$module" >"$work/module.log" 2>&1 ||
    { cat "$work/module.log" >&2; echo "import fidelity: elaborating $module failed" >&2; exit 1; }
done

# Lake supplies the dependency search path, package libraries first. Put directories ahead of it
# inside the Lake environment, leaving the repository build untouched: the compiled probe always,
# and the disposable modules for the controls, or the project library for the audit itself (a
# package module of a root's name, LCB's executable root `Main`, would otherwise be read in place
# of the root; the probe refuses that).
probe=(lake env bash -c 'export LEAN_PATH="$1:$LEAN_PATH"; shift; exec lean --run "$@"' _ "$work/probe"
  "$work/probe/ImportFidelityRun.lean")
first_on_path='export LEAN_PATH="$1:$2:$LEAN_PATH"; shift 2; exec lean --run "$@"'
control_probe=(lake env bash -c "$first_on_path" _ "$work" "$work/probe" "$work/probe/ImportFidelityRun.lean")
project_probe=(lake env bash -c "$first_on_path" _ "$project_lib" "$work/probe" "$work/probe/ImportFidelityRun.lean")
expect_rejection() {
  local control=$1
  local expected=$2
  shift 2
  local rc=0
  bounded_tool -c bounded_helper_class -l "$work/control.log" fidelity:control-probe \
    bounded_run -i /dev/null 120 -- "${control_probe[@]}" "$@" >"$work/control.log" 2>&1 || rc=$?
  printf '%s\n' "$expected" | sort >"$work/expected.log"
  sort -o "$work/control.log" "$work/control.log"
  if [ "$rc" != 1 ] || ! cmp -s "$work/expected.log" "$work/control.log"; then
    cat "$work/control.log" >&2
    echo "${control_tag:-ISS-0085}: expected '$expected' (status $rc)" >&2
    exit 1
  fi
  echo "${control_tag:-ISS-0085} control: $control"
}

# The census controls treat the disposable modules as outside the project (`-`), as Lean's own
# modules are; the exception-row control below counts them as project modules.
: >"$work/empty.tsv"
: >"$work/no-sealed.txt"
: >"$work/no-vendored.txt"
census=(census - - "$work/no-sealed.txt")
equation=countOperand.eq_2
consumer_digest=2a9aac725ce467f0dd2c721c4923f78acfb51b2221ba2913f279f7f36131e5df
reference_digest=81be9b010655cb7d05c6230fd127addffeaad7ae4f7087f2fa0f0366b8e7b918
third_digest=bad5bcfdfcdbb00532fac6438e536ca37fbbb819df29da92238821f66b2007d0
pair="$equation"$'\t'"CensusConsumer"$'\t'"CensusReference"$'\t'"$consumer_digest"$'\t'"$reference_digest"
expect_rejection unlisted "shared declaration differs at $pair" \
  "${census[@]}" "$work/empty.tsv" CensusReference CensusConsumer
expect_rejection absent-from-reference "shared declaration differs at $pair" \
  "${census[@]}" "$work/empty.tsv" CensusNeither CensusReference CensusConsumer

printf '%s\tISS-0085\tDisposable modules realize the equation with distinct private support.\n' \
  "$pair" >"$work/control.tsv"
bounded_tool -c bounded_helper_class fidelity:control-census \
  bounded_run -i /dev/null 120 -- "${control_probe[@]}" "${census[@]}" "$work/control.tsv" \
  CensusReference CensusConsumer

consumer_third="$equation"$'\t'"CensusConsumer"$'\t'"CensusThird"$'\t'"$consumer_digest"$'\t'"$third_digest"
reference_third="$equation"$'\t'"CensusReference"$'\t'"CensusThird"$'\t'"$reference_digest"$'\t'"$third_digest"
expect_rejection third-realization "shared declaration differs at $consumer_third
shared declaration differs at $reference_third" \
  "${census[@]}" "$work/control.tsv" CensusReference CensusConsumer CensusThird

# With only one realization the original exception is stale.
expect_rejection stale "stale ISS-0085 exception at $pair" \
  "${census[@]}" "$work/control.tsv" CensusReference CensusReference

# A matching module pair with a different digest is both unlisted and stale.
sed "s/$reference_digest/$third_digest/" "$work/control.tsv" >"$work/wrong-digest.tsv"
wrong_pair=${pair/"$reference_digest"/"$third_digest"}
expect_rejection changed-digest "shared declaration differs at $pair
stale ISS-0085 exception at $wrong_pair" \
  "${census[@]}" "$work/wrong-digest.tsv" CensusReference CensusConsumer

# The same row between two unsealed project modules is refused; one sealed side admits it.
expect_rejection unsealed-pair "exception row between unsealed owned modules at $pair: realize the definition's equations in one module both import" \
  census "$work" - "$work/no-sealed.txt" "$work/control.tsv" CensusReference CensusConsumer
echo CensusReference >"$work/sealed-reference.txt"
bounded_tool -c bounded_helper_class fidelity:sealed-census \
  bounded_run -i /dev/null 120 -- "${control_probe[@]}" census "$work" - "$work/sealed-reference.txt" \
  "$work/control.tsv" CensusReference CensusConsumer

# Owners. An owned definition and a sealed definer's owner module leave their importers nothing,
# except the private definition's names the sealed owner module cannot name: reseal items, pinned.
echo Eq.Defs >"$work/sealed-defs.txt"
# A passing owners run prints: checked names, pinned sealed-to-sealed items, pinned private items of
# sealed definers, names private to their exporter that belong to its own definitions, those that
# are another module's matcher support (both skipped), and package definitions' names exported by
# their definer. The controls pin these counts.
expect_counts() {
  local control=$1
  local expected=$2
  shift 2
  bounded_tool -c bounded_helper_class fidelity:control-counts \
    bounded_run -i /dev/null 120 -- "${control_probe[@]}" "$@" >"$work/counts.log"
  if [ "$(cat "$work/counts.log")" != "$expected" ]; then
    echo "ISS-0085: control $control counted '$(cat "$work/counts.log")', expected '$expected'" >&2
    exit 1
  fi
  echo "ISS-0085 control: $control"
}
expect_counts owned "0 0 0 10 4 0 0" owners "$work" - "$work/no-sealed.txt" "$work/no-vendored.txt" "$work/empty.tsv" Eq.UseOwned
# The names Lean 4.35 realizes for these uses; a toolchain bump that changes them fails below.
private_names="_private.Eq.Defs.0.T.hid.eq_1 _private.Eq.Defs.0.T.hid.eq_2 _private.Eq.Defs.0.T.hid.eq_def"
public_names="T.len.eq_1 T.len.eq_2 T.len.eq_def T.len.induct T.len.induct_unfolding
  T.len.match_1.congr_eq_1 T.len.match_1.congr_eq_2 T.pick.eq_1 T.pick.eq_2 T.pick.eq_3
  T.pick.eq_def T.pick.fun_cases T.pick.fun_cases_unfolding T.pick.match_1.congr_eq_1
  T.pick.match_1.congr_eq_2 T.pick.match_1.congr_eq_3 T.viaHid.eq_1 T.wf.eq_1 T.wf.induct"
# Rows `definer<TAB>exporter<TAB>name` for the reseal pins, and the messages each check prints.
rows() {
  local exporter=$1
  local name
  shift
  for name in "$@"; do printf 'Eq.Defs\t%s\t%s\n' "$exporter" "$name"; done
}
lines() {
  local template=$1
  local name
  shift
  for name in "$@"; do echo "${template//NAME/$name}"; done
}
# shellcheck disable=SC2086
rows Eq.UseSealed $private_names >"$work/pins-private.tsv"
expect_counts sealed-owner "30 0 3 0 14 0 0" owners "$work" - "$work/sealed-defs.txt" "$work/no-vendored.txt" "$work/pins-private.tsv" Eq.UseSealed
# shellcheck disable=SC2086
expect_rejection unpinned-private-of-sealed "$(lines 'reseal item NAME of Eq.Defs exported by Eq.UseSealed is not pinned' $private_names)" \
  owners "$work" - "$work/sealed-defs.txt" "$work/no-vendored.txt" "$work/empty.tsv" Eq.UseSealed
{ cat "$work/pins-private.tsv"; printf 'Eq.Defs\tEq.UseSealed\tT.len.eq_1\n'; } >"$work/pins-stale.tsv"
expect_rejection stale-reseal-item "stale reseal item Eq.Defs"$'\t'"Eq.UseSealed"$'\t'"T.len.eq_1" \
  owners "$work" - "$work/sealed-defs.txt" "$work/no-vendored.txt" "$work/pins-stale.tsv" Eq.UseSealed
# Toolchain-bump fixture: the decided owner form must keep realizing every name the downstream uses
# need, so the importers export no declaration of the definitions' namespace, whatever Lean
# reserves; only the sealed owner's importer realizes the private names, exactly those pinned above.
bounded_tool -c bounded_helper_class fidelity:exports \
  bounded_run -i /dev/null 120 -- "${control_probe[@]}" exports Eq.UseOwned Eq.UseSealed >"$work/exports.log"
if grep -P '^Eq\.UseOwned\t(U\.|_private\.Eq\.)|^Eq\.UseSealed\t(T\.|_private\.Eq\.(?!Defs\.0\.T\.hid\.))' "$work/exports.log" >&2; then
  echo "ISS-0085: an importer of an equation owner realizes the names above itself" >&2
  exit 1
fi
grep -qP '^Eq.UseOwned\tU_wf$' "$work/exports.log" || { echo "ISS-0085: exports listing is empty" >&2; exit 1; }
# Planted violation: the importer of the ownerless definitions realizes them itself, public names
# and the private definition's names alike; the matcher support private to the importer is its own.
# shellcheck disable=SC2086
expect_rejection planted-violation "$(lines 'equation lemma NAME of Eq.Defs is exported by Eq.UseBare, not by its owner Eq.Defs' $public_names $private_names)" \
  owners "$work" - "$work/no-sealed.txt" "$work/no-vendored.txt" "$work/empty.tsv" Eq.UseBare
# shellcheck disable=SC2086
expect_rejection sealed-definer-without-owner "$(lines 'equation lemma NAME of Eq.Defs is exported by Eq.UseBare, not by its owner Eq.SealedEquations.Defs' $public_names)
$(lines 'reseal item NAME of Eq.Defs exported by Eq.UseBare is not pinned' $private_names)" \
  owners "$work" - "$work/sealed-defs.txt" "$work/no-vendored.txt" "$work/empty.tsv" Eq.UseBare
# Vendored definers (coordinator default, 2026-12-10; docs/decisions.md): with Eq.Defs listed as
# vendored, every name the importer realizes for it is admitted and counted (last column), public
# and private-to-the-definer alike. Listing another module (Eq.Owned) instead leaves the same
# realizations refused exactly as in planted-violation: the exemption covers the listed definers
# only. A listed module the build does not contain is refused.
echo Eq.Defs >"$work/vendored-defs.txt"
expect_counts vendored-definer "0 0 0 0 7 0 22" owners "$work" - "$work/no-sealed.txt" "$work/vendored-defs.txt" "$work/empty.tsv" Eq.UseBare
echo Eq.Owned >"$work/vendored-other.txt"
# shellcheck disable=SC2086
expect_rejection non-vendored-definer "$(lines 'equation lemma NAME of Eq.Defs is exported by Eq.UseBare, not by its owner Eq.Defs' $public_names $private_names)" \
  owners "$work" - "$work/no-sealed.txt" "$work/vendored-other.txt" "$work/empty.tsv" Eq.UseBare Eq.UseOwned
echo Eq.Absent >"$work/vendored-absent.txt"
expect_rejection stale-vendored "vendored module Eq.Absent is not a project module of this build" \
  owners "$work" - "$work/no-sealed.txt" "$work/vendored-absent.txt" "$work/empty.tsv" Eq.UseOwned
# Two sealed modules: every name is a reseal item; pinned, the check passes.
printf 'Eq.Defs\nEq.UseBare\n' >"$work/sealed-both.txt"
# shellcheck disable=SC2086
expect_rejection unpinned-sealed-to-sealed "$(lines 'reseal item NAME of Eq.Defs exported by Eq.UseBare is not pinned' $public_names $private_names)" \
  owners "$work" - "$work/sealed-both.txt" "$work/no-vendored.txt" "$work/empty.tsv" Eq.UseBare
# shellcheck disable=SC2086
rows Eq.UseBare $public_names $private_names >"$work/pins-both.tsv"
expect_counts pinned-sealed-to-sealed "22 22 0 0 7 0 0" owners "$work" - "$work/sealed-both.txt" "$work/no-vendored.txt" "$work/pins-both.tsv" Eq.UseBare
expect_rejection owner-of-unsealed "Eq.SealedEquations.Defs is an equation-owner module, but Eq.Defs is not a sealed project module" \
  owners "$work" - "$work/no-sealed.txt" "$work/no-vendored.txt" "$work/empty.tsv" Eq.SealedEquations.Defs
# A reserved name of another module's definition, private to its exporter, is neither the
# exporter's own nor matcher support: refused, not skipped.
expect_rejection private-realization "$(lines 'reserved name _private.Eq.UsePlant.0.NAME private to Eq.UsePlant belongs to T.len of Eq.Defs: neither Eq.UsePlant'"'"'s own definition nor matcher support' T.len.eq_1 T.len.eq_def T.len.induct)" \
  owners "$work" - "$work/no-sealed.txt" "$work/no-vendored.txt" "$work/empty.tsv" Eq.UsePlant
# One pin per name: a name pinned under two exporters is two realizers (ISS-0085), never a reseal
# item.
{ cat "$work/pins-private.tsv"; printf 'Eq.Defs\tEq.UseBare\t_private.Eq.Defs.0.T.hid.eq_1\n'; } >"$work/pins-twice.tsv"
expect_rejection name-pinned-twice "reseal item _private.Eq.Defs.0.T.hid.eq_1 is pinned twice in $work/pins-twice.tsv: Eq.Defs"$'\t'"Eq.UseSealed"$'\t'"_private.Eq.Defs.0.T.hid.eq_1 and Eq.Defs"$'\t'"Eq.UseBare"$'\t'"_private.Eq.Defs.0.T.hid.eq_1" \
  owners "$work" - "$work/sealed-defs.txt" "$work/no-vendored.txt" "$work/pins-twice.tsv" Eq.UseSealed
# Pinned-package definitions (the disposable modules as a package, `-` for the project): the owner
# is the definer, so an owned definition leaves its importer nothing and the ownerless one's
# importer is refused for every name, public or private; an exception row between two package
# modules is refused like one between two project modules.
expect_counts package-owned "0 0 0 10 4 28 0" owners - "$work" "$work/no-sealed.txt" "$work/no-vendored.txt" "$work/empty.tsv" Eq.UseOwned
# shellcheck disable=SC2086
expect_rejection package-violation "$(lines 'equation lemma NAME of Eq.Defs is exported by Eq.UseBare, not by its owner Eq.Defs' $public_names $private_names)" \
  owners - "$work" "$work/no-sealed.txt" "$work/no-vendored.txt" "$work/empty.tsv" Eq.UseBare
expect_rejection package-pair "exception row between unsealed owned modules at $pair: realize the definition's equations in one module both import" \
  census - "$work" "$work/no-sealed.txt" "$work/control.tsv" CensusReference CensusConsumer

# Vendored definers: exactly the .lean rows of vendor/deepmind-arm64/PROVENANCE (whose bytes
# scripts/proofs/vendor_bytes.lean checks), as modules of the Arm64 library built from that exact
# directory. Six files today; any other count fails.
grep -qx 'srcDir = "vendor/deepmind-arm64"' lakefile.toml ||
  { echo "import fidelity: the Arm64 library is not built from vendor/deepmind-arm64" >&2; exit 1; }
awk 'length($1) == 64 && NF == 2 && $2 ~ /^Arm64\/.*\.lean$/ { m = $2; sub(/\.lean$/, "", m); gsub("/", ".", m); print m }' \
  vendor/deepmind-arm64/PROVENANCE >"$work/vendored.txt"
[ "$(wc -l <"$work/vendored.txt")" = 6 ] ||
  { echo "import fidelity: vendor/deepmind-arm64/PROVENANCE does not list 6 Lean files" >&2; exit 1; }
# Import isolation (R-0746): each row of import_fidelity_isolated.tsv names a project module whose
# import closure, as the .olean files record it, holds no vendored module (vendored.txt), so no
# definition in it can name the vendored model: the differential generator cannot consult the
# decoder of the model it tests. Controls: on disposable modules, a forbidden module two imports
# away is refused with its chain, a clean module passes, and a stale row and a row
# whose item is not exactly R-NNNN (six spellings) are refused; on the real sources, the check
# refuses the conformance library (which runs the model), the generator with a direct Arm64.decode
# call planted in Form.random does not elaborate, and with that call and the import it needs it
# elaborates and is refused.
control_tag=R-0746
iso_compile() {
  bounded_tool -c lake_class -l "$work/module.log" fidelity:isolation-module \
    bounded_run -i /dev/null 600 -- lake env bash -c '
      export LEAN_PATH="$1:$LEAN_PATH"
      exec lean --root="$1" -DwarningAsError=true -DautoImplicit=false -o "$1/$2.olean" "$1/$2.lean"
    ' _ "$work" "$1" >"$work/module.log" 2>&1
}
mkdir -p "$work/Iso"
printf 'prelude\nimport Init.Prelude\ndef isoForbidden : Nat := 0\n' >"$work/Iso/Forbidden.lean"
printf 'prelude\nimport Iso.Forbidden\n' >"$work/Iso/Middle.lean"
printf 'prelude\nimport Iso.Middle\n' >"$work/Iso/Reaches.lean"
printf 'prelude\nimport Init.Prelude\n' >"$work/Iso/Clean.lean"
for module in Iso/Forbidden Iso/Middle Iso/Reaches Iso/Clean; do
  iso_compile "$module" || { cat "$work/module.log" >&2; echo "import fidelity: elaborating $module failed" >&2; exit 1; }
done
echo Iso.Forbidden >"$work/iso-forbidden.txt"
printf 'Iso.Reaches\tR-0746\tcontrol\n' >"$work/iso-rules.tsv"
expect_rejection isolation-chain "isolated module Iso.Reaches reaches forbidden module Iso.Forbidden: Iso.Reaches -> Iso.Middle -> Iso.Forbidden" \
  isolated "$work" "$work/iso-forbidden.txt" "$work/iso-rules.tsv"
printf 'Iso.Clean\tR-0746\tcontrol\n' >"$work/iso-clean.tsv"
bounded_tool -c bounded_helper_class fidelity:isolation-clean \
  bounded_run -i /dev/null 120 -- "${control_probe[@]}" isolated "$work" "$work/iso-forbidden.txt" "$work/iso-clean.tsv" >/dev/null
echo "R-0746 control: isolation-clean"
printf 'Iso.Absent\tR-0746\tcontrol\n' >"$work/iso-stale.tsv"
expect_rejection isolation-stale "isolated module Iso.Absent is not a project module of this build" \
  isolated "$work" "$work/iso-forbidden.txt" "$work/iso-stale.tsv"
tab=$'\t'
for item in R-bogus R-746 R-07460 r-0746 "R-0746 " R-٠746; do
  printf 'Iso.Clean\t%s\tcontrol\n' "$item" >"$work/iso-id.tsv"
  expect_rejection isolation-id "isolation rule in $work/iso-id.tsv names no roadmap item R-NNNN: Iso.Clean${tab}${item}${tab}control" \
    isolated "$work" "$work/iso-forbidden.txt" "$work/iso-id.tsv"
done
printf 'ConcreteChecks.NativeImage.IsaConformance\tR-0746\tcontrol\n' >"$work/iso-model.tsv"
rc=0
bounded_tool -c bounded_helper_class -l "$work/control.log" fidelity:isolation-model \
  bounded_run -i /dev/null 120 -- "${project_probe[@]}" isolated "$project_lib" "$work/vendored.txt" "$work/iso-model.tsv" \
  >"$work/control.log" 2>&1 || rc=$?
if [ "$rc" != 1 ] || ! grep -q '^isolated module ConcreteChecks.NativeImage.IsaConformance reaches forbidden module Arm64.Trusted.ISA.Decode: ' "$work/control.log"; then
  cat "$work/control.log" >&2; echo "R-0746: the conformance library's import of the vendored decoder is not refused (status $rc)" >&2; exit 1
fi
echo "R-0746 control: isolation-model (the conformance library reaches the vendored decoder, refused)"
# The generator copied as Iso.Plant, its admission test extended by the vendored decoder's verdict.
generator=ConcreteChecks/NativeImage/IsaGenerator.lean
admit_line='    if admission f.name c then'
[ "$(grep -cxF "$admit_line" "$generator")" = 1 ] ||
  { echo "R-0746: Form.random's admission test is not the one line the control plants into" >&2; exit 1; }
planted="    if admission f.name c \&\& (Arm64.decode (BitVec.ofNat 32 c)).isSome then"
sed "s/^$admit_line\$/$planted/" "$generator" >"$work/Iso/Plant.lean"
grep -qF '(Arm64.decode (BitVec.ofNat 32 c)).isSome' "$work/Iso/Plant.lean" ||
  { echo "R-0746: planting the decoder call failed" >&2; exit 1; }
rc=0; iso_compile Iso/Plant || rc=$?
if [ "$rc" = 0 ] || ! grep -q "Unknown identifier .Arm64.decode.\|unknown identifier .Arm64.decode." "$work/module.log"; then
  cat "$work/module.log" >&2; echo "R-0746: the generator with a direct Arm64.decode call elaborates without the vendored import (status $rc)" >&2; exit 1
fi
echo "R-0746 control: isolation-plant (Form.random calling Arm64.decode does not elaborate in the generator)"
{ echo 'import Arm64.Trusted.ISA.Decode'; cat "$work/Iso/Plant.lean"; } >"$work/Iso/PlantImport.lean"
iso_compile Iso/PlantImport || { cat "$work/module.log" >&2; echo "import fidelity: elaborating Iso/PlantImport failed" >&2; exit 1; }
printf 'Iso.PlantImport\tR-0746\tcontrol\n' >"$work/iso-plant.tsv"
expect_rejection isolation-plant-import "isolated module Iso.PlantImport reaches forbidden module Arm64.Trusted.ISA.Decode: Iso.PlantImport -> Arm64.Trusted.ISA.Decode
isolated module Iso.PlantImport reaches forbidden module Arm64.Trusted.ISA.Syntax: Iso.PlantImport -> Arm64.Trusted.ISA.Decode -> Arm64.Trusted.ISA.Syntax" \
  isolated "$work" "$work/vendored.txt" "$work/iso-plant.tsv"
unset control_tag
# The audit: the census and the owners check over every root, each read from the project library.
audit() {
  bounded_tool -c bounded_helper_class fidelity:census \
    bounded_run -i /dev/null 120 -- "${project_probe[@]}" census "$project_lib" "$dep_root" "$work/sealed.txt" \
    scripts/checks/compiler/import_fidelity_exceptions.tsv "${roots[@]}"
  echo "ok   import fidelity (ISS-0085): every shared declaration of the lakefile's modules is one realization or a listed exception"
  pins=scripts/checks/compiler/import_fidelity_reseal.tsv
  bounded_tool -c bounded_helper_class fidelity:owners \
    bounded_run -i /dev/null 120 -- "${project_probe[@]}" owners "$project_lib" "$dep_root" "$work/sealed.txt" \
    "$work/vendored.txt" "$pins" "${roots[@]}" >"$work/owners.log"
  read -r checked sealed_pairs sealed_private own_definition matcher_support package_owned vendored_realized <"$work/owners.log"
  echo "ok   import fidelity (ISS-0085): each of the $checked equation lemmas of project definitions exported outside their definer (public, or private to the definer) is exported by its owner alone, except the $((sealed_pairs + sealed_private)) reseal items pinned in $pins ($sealed_pairs exported by one sealed module for another, $sealed_private private to a sealed definer); every equation lemma of a pinned-package definition is exported by its definer alone ($package_owned there); names private to their exporter are its own definitions' ($own_definition) or per-module matcher equations and splitters of another module's matcher ($matcher_support); $vendored_realized equation lemmas of vendored definitions (vendor/deepmind-arm64/PROVENANCE) are realized outside their definer, as the coordinator default allows"
  isolation=scripts/checks/compiler/import_fidelity_isolated.tsv
  bounded_tool -c bounded_helper_class fidelity:isolation \
    bounded_run -i /dev/null 120 -- "${project_probe[@]}" isolated "$project_lib" "$work/vendored.txt" "$isolation" >"$work/isolation.log"
  echo "ok   import isolation (R-0746): no module of the vendored model (vendor/deepmind-arm64/PROVENANCE) is in the import closure of the $(wc -l <"$work/isolation.log") modules of $isolation ($(awk -F"\t" '{ printf "%s%s: %s modules", sep, $1, $2; sep = "; " }' "$work/isolation.log"))"
}
audit
# Control: LCB's executable root is also a module named `Main`. Built after the audit (this gate
# builds no LCB executable before it), its .olean sits in the package library, which Lake's search
# path lists first: read through that path, the census refuses the root `Main` (its answer 1);
# read through the audit's path, the whole audit passes again with both files present, so it
# audits the compiler's `Main`.
lcb_main=$dep_root/lean-compiler-backend/.lake/build/lib/lean/Main.olean
bounded_tool -c lake_class -l "$work/lcb-main.log" fidelity:lcb-main-build \
  bounded_run -i /dev/null 1800 -- lake build lean-compiler-backend/+Main >"$work/lcb-main.log" 2>&1 ||
  { cat "$work/lcb-main.log" >&2; echo "import fidelity: building LCB's Main failed" >&2; exit 1; }
test -s "$project_lib/Main.olean"
test -s "$lcb_main"
rc=0
bounded_tool -c bounded_helper_class -l "$work/control.log" fidelity:main-shadow \
  bounded_run -i /dev/null 120 -- "${probe[@]}" census "$project_lib" "$dep_root" "$work/sealed.txt" \
  scripts/checks/compiler/import_fidelity_exceptions.tsv Main >"$work/control.log" 2>&1 || rc=$?
expected="root Main is read from $lcb_main, outside the project library $project_lib"
if [ "$rc" != 1 ] || [ "$(cat "$work/control.log")" != "$expected" ]; then
  cat "$work/control.log" >&2
  echo "ISS-0085: expected '$expected' (status $rc)" >&2
  exit 1
fi
echo "ISS-0085 control: the package library first on the search path shadows the root Main, refused"
audit
echo "ok   import fidelity (ISS-0085): the audit reads the compiler's Main with LCB's Main.olean present"
