#!/usr/bin/env bash
# Import fidelity (ISS-0085), over every module the lakefile's targets build and every module of
# each pinned Lake package's default targets, with everything they import (a module is its .olean
# file: the project's `Main` and lean-compiler-backend's `Main` are two modules):
# - census: no two modules export one declaration with different bodies, except the rows of
#   import_fidelity_exceptions.tsv; no row is stale, and no row pairs two unsealed modules this
#   project owns (its own, or a pinned Lake package's);
# - owners: every equation lemma (any name Lean reserves for on-demand realization) of a project or
#   pinned-package definition, public or private to its definer, is exported by that definition's
#   equation owner and by no other module, except the reseal items pinned in
#   import_fidelity_reseal.tsv (one row per name); no pin is stale. A name private to its exporter
#   is skipped only as the exporter's own definition's or as another module's matcher support.
# Two files of one module name are never imported together, so the census does not compare them.
# Each check must read exactly the project and package module files the build produced, as Lake
# reports them for every module the gate builds, so that no module the gate builds goes unaudited.
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/../lib/gate_env.sh"
cd "$(dirname "${BASH_SOURCE[0]}")/../../.."
source scripts/checks/lib/git_sandbox.sh
git_sandbox
work=$(mktemp -d)
BOUNDED_PARENT="$work"
source scripts/checks/lib/bounded.sh
trap 'bounded_summary; rm -rf "$work"' EXIT
# The audited roots, read by mutant_build, never a hand-written list: every module the lakefile's
# targets build (libraries' roots and globs, the executable's root; workspace-modules) and every
# module of each pinned package's default targets (package-targets, from the package's
# lakefile.toml; for lean-compiler-backend the lcb executable's root `Main` and its imports,
# without linking it). Both checks read these roots and everything they import, and nothing else;
# select_audit_roots below turns them into the audits' arguments.
# Dynamic imports are invisible to Lake's import scan, so build exactly these roots first.
# A package module is looked up in its package's library first (the probe's `+DIR` argument): the
# project and lean-compiler-backend each have a module `Main`, and `lake env`'s LEAN_PATH, which
# lists the package library first, finds only the package's. The project's roots are therefore
# looked up in the project library first.
mapfile -t roots < <(python3 -I scripts/checks/lib/mutant_build.py workspace-modules)
[ "${#roots[@]}" -gt 0 ] || { echo "import fidelity: lakefile.toml names no module" >&2; exit 1; }
mapfile -t package_rows < <(python3 -I scripts/checks/lib/mutant_build.py package-targets)
[ "${#package_rows[@]}" -gt 0 ] || { echo "import fidelity: no pinned package target" >&2; exit 1; }
mapfile -t package_specs < <(printf '%s\n' "${package_rows[@]}" | cut -f1 | sort -u)
bounded_run -i /dev/null 1800 -- lake build "${roots[@]}" "${package_specs[@]}"
# Sealed modules: the pinned stage-interface manifest (scripts/checks/stage_interfaces.sh).
awk '{ sub(/\.lean$/, "", $2); gsub("/", ".", $2); print $2 }' scripts/checks/lib/stage_interfaces.sha256 \
  >"$work/sealed.txt"
[ "$(wc -l <"$work/sealed.txt")" = 22 ] || { echo "import fidelity: sealed manifest is not 22 modules" >&2; exit 1; }
project_lib=$(pwd)/.lake/build/lib/lean
# Pinned Lake packages (lean-compiler-backend today) live under the manifest's packages directory;
# the owners mode covers their definitions too (owners in the probe below).
dep_root=$(pwd)/$(python3 -I -c 'import json, sys; print(json.load(sys.stdin).get("packagesDir", ".lake/packages"))' <lake-manifest.json)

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

cat >"$work/import_fidelity.lean" <<'LEAN'
module
import Lean
import all Lean.Elab.Idbg

open Lean

-- Use the private kernel data, as Lean does for a non-module import.
-- Read it directly so duplicate realizations are still attributed to their
-- exporting modules. Older, non-module files store all declarations in one part.
def readDeclarations (moduleName : Name) (path : System.FilePath) : IO ModuleData := do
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

/-- Where search path `sp` finds a module's `.olean` (Lean's `findOLean` over a given path). -/
def findOLeanIn (sp : SearchPath) (moduleName : Name) : IO System.FilePath := do
  let some path ← sp.findWithExt "olean" moduleName
    | throw (IO.userError s!"no .olean of {moduleName} in {sp}")
  unless ← path.pathExists do
    throw (IO.userError s!"no .olean of {moduleName} at {path}")
  return path

/-- A file under library directory `lib` (`-`: none): a project module's `.olean` under the project
library, a pinned package's under the packages directory. -/
def isUnder (lib path : String) : Bool :=
  lib != "-" && path.startsWith (lib ++ "/")

/-- The roots grouped by the search path they are looked up in, with their imports. A root `M` is
looked up in the search path the probe starts with (the toolchain's and `LEAN_PATH`); after an
argument `+DIR`, the roots are looked up in `DIR` first, then in that path. A module is identified
by its `.olean` file, not by its name: two packages can each have a module of one name (the
project's executable root `Main` and lean-compiler-backend's), and `LEAN_PATH` alone finds only
one of them. A `+DIR` that is no directory or has no root after it is refused. -/
def populations (base : SearchPath) (roots : List String) : IO (Array (SearchPath × Array Name)) := do
  let mut groups : Array (SearchPath × Array Name) := #[(base, #[])]
  for root in roots do
    if root.startsWith "+" then
      let directory : System.FilePath := s!"{root.drop 1}"
      unless ← directory.isDir do
        throw (IO.userError s!"root directory {directory} is not a directory")
      if groups.size > 1 && groups.back!.2.isEmpty then
        throw (IO.userError s!"no root after +{groups.back!.1.head!}")
      groups := groups.push (directory :: base, #[])
    else if root.isEmpty then
      throw (IO.userError "empty root module name")
    else
      groups := groups.modify (groups.size - 1) fun (sp, names) => (sp, names.push root.toName)
  if groups.back!.2.isEmpty then
    throw (IO.userError "no root module after the last search-path argument")
  return groups.filter (!·.2.isEmpty)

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

/-- One line per file, sorted: the project and package module files a passing audit read, which
the gate compares with the files the build produced. -/
def printFiles (paths : List String) : IO Unit :=
  for path in paths.toArray.qsort (· < ·) do
    IO.println path

def census (projectLib depRoot : String) (sealed : NameSet) (exceptions : String)
    (roots : List String) : IO UInt32 := do
  let base ← searchPathRef.get
  let mut pending : Std.HashSet String := {}
  let mut rows : Array (String × String × String) := #[]
  let mut status : UInt32 := 0
  -- Each row names the declaration, the sorted module pair, and their respective
  -- body digests, followed by the tracking issue and an explanation.
  for line in (← IO.FS.lines exceptions) do
    let [decl, left, right, leftDigest, rightDigest, "ISS-0085", cause] := line.splitOn "\t"
      | throw (IO.userError s!"malformed ISS-0085 exception in {exceptions}: {line}")
    let key := String.intercalate "\t" [decl, left, right, leftDigest, rightDigest]
    if decl.isEmpty || left.isEmpty || left >= right || !isDigest leftDigest ||
        !isDigest rightDigest || cause.trimAscii.isEmpty || pending.contains key then
      throw (IO.userError s!"invalid or duplicate ISS-0085 exception in {exceptions}: {line}")
    pending := pending.insert key
    rows := rows.push (key, left, right)
  -- Every module file the roots reach, each looked up in its root's search path; `files` lists the
  -- files found for each module name.
  let mut seen : Std.HashSet String := {}
  let mut files : Std.HashMap Name (List System.FilePath) := {}
  let mut todo : List (Name × SearchPath) := []
  for (sp, names) in ← populations base roots do
    todo := todo ++ names.toList.map (·, sp)
  let mut declarations : Std.HashMap Name (List (String × ConstantInfo)) := {}
  while let (moduleName, sp) :: rest := todo do
    todo := rest
    let path ← findOLeanIn sp moduleName
    if seen.contains path.toString then
      continue
    seen := seen.insert path.toString
    files := files.insert moduleName (path :: (files[moduleName]?.getD []))
    let data ← readDeclarations moduleName path
    todo := data.imports.toList.map (·.module, sp) ++ todo
    let moduleLabel := moduleName.toString
    for decl in data.constants do
      let previous := declarations[decl.name]?.getD []
      for (otherLabel, other) in previous do
        -- Two files of one module name (each package's `Main`) are never imported together.
        if decl == other || otherLabel == moduleLabel then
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
  -- A row names modules by name, so it may not name one of two files; a row between two unsealed
  -- modules this project changes (its own, or a pinned Lake package's, as in `owners`) is refused.
  -- A module no root reaches (a stale row's) is looked up as Lean would; one that has no file is
  -- not owned.
  let unsealedOwned (m : String) : IO Bool := do
    let path? ← match files[m.toName]? with
      | some [path] => pure (some path)
      | _ => try pure (some (← findOLeanIn base m.toName)) catch _ => pure none
    let some path := path? | return false
    return (isUnder projectLib path.toString || isUnder depRoot path.toString) && !sealed.contains m.toName
  for (key, left, right) in rows do
    for m in [left, right] do
      if let some (_ :: _ :: _) := files[m.toName]? then
        IO.eprintln s!"exception row at {key} names {m}, which is more than one module file"
        status := 1
    if (← unsealedOwned left) && (← unsealedOwned right) then
      IO.eprintln s!"exception row between unsealed owned modules at {key}: realize the definition's equations in one module both import"
      status := 1
  for key in pending do
    IO.eprintln s!"stale ISS-0085 exception at {key}"
    status := 1
  -- A passing run prints how many module files it read (all, the project's, the pinned packages')
  -- and how many module names have more than one file, then each project and package file it read.
  if status == 0 then
    let paths := seen.toList
    IO.println s!"{paths.length} {(paths.filter (isUnder projectLib ·)).length} {(paths.filter (isUnder depRoot ·)).length} {(files.toList.filter (·.2.length > 1)).length}"
    printFiles (paths.filter fun path => isUnder projectLib path || isUnder depRoot path)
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
def owners (projectLib depRoot : String) (sealed : NameSet) (pins : String)
    (roots : List String) : IO UInt32 := do
  let mut pending : Std.HashSet String := {}
  let mut pinnedNames : Std.HashMap String String := {}
  for line in (← IO.FS.lines pins) do
    let [definer, exporter, name] := line.splitOn "\t"
      | throw (IO.userError s!"malformed reseal item in {pins}: {line}")
    if definer.isEmpty || exporter.isEmpty || name.isEmpty || pending.contains line then
      throw (IO.userError s!"invalid or duplicate reseal item in {pins}: {line}")
    -- One exporter per name: a second row for a name is a second realizer, the ISS-0085
    -- condition itself, never a reseal item.
    if let some other := pinnedNames[name]? then
      throw (IO.userError s!"reseal item {name} is pinned twice in {pins}: {other} and {line}")
    pending := pending.insert line
    pinnedNames := pinnedNames.insert name line
  -- Load the environment extensions: some reserved-name predicates read them (matcher info for
  -- `match_<n>.congr_eq_<m>`, sparse-casesOn info for `else_eq`).
  let mut status : UInt32 := 0
  let mut checked := 0
  let mut packageOwned := 0
  let mut sealedPairs := 0
  let mut sealedPrivate := 0
  let mut ownDefinition := 0
  let mut matcherSupport := 0
  -- The project and package module files checked, over all populations: a file two populations
  -- import is checked once.
  let mut done : Std.HashSet String := {}
  let mut projectFiles := 0
  let mut packageFiles := 0
  -- One environment per population: two modules of one name cannot be imported together.
  for (sp, rootNames) in ← populations (← searchPathRef.get) roots do
    searchPathRef.set sp
    -- Each import consumes the permission.
    unsafe enableInitializersExecution
    let env ← importModules (rootNames.map ({ module := · })) {} (loadExts := true)
    let names := env.header.moduleNames
    let mut project : NameSet := {}
    let mut package : NameSet := {}
    let mut fresh : NameSet := {}
    for moduleName in names do
      let path := (← findOLeanIn sp moduleName).toString
      if isUnder projectLib path then
        project := project.insert moduleName
      else if isUnder depRoot path then
        package := package.insert moduleName
      else
        continue
      unless done.contains path do
        done := done.insert path
        fresh := fresh.insert moduleName
        if project.contains moduleName then projectFiles := projectFiles + 1
        else packageFiles := packageFiles + 1
    for h : index in [0:names.size] do
      let moduleName := names[index]
      unless fresh.contains moduleName do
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
    IO.println s!"{checked} {sealedPairs} {sealedPrivate} {ownDefinition} {matcherSupport} {packageOwned} {projectFiles} {packageFiles}"
    printFiles done.toList
  return status

/-- The declarations each root module exports itself, except those private to the root (the
toolchain-bump fixture). -/
def exports (roots : List String) : IO UInt32 := do
  for root in roots do
    let data ← readDeclarations root.toName (← findOLean root.toName)
    for name in data.constNames do
      unless privateModule? name == some root.toName do
        IO.println s!"{root}\t{name}"
  return 0

public def main (args : List String) : IO UInt32 := do
  initSearchPath (← findSysroot)
  match args with
  | "census" :: projectLib :: depRoot :: sealedList :: exceptions :: root :: others =>
    let sealed := (← IO.FS.lines sealedList).foldl (fun set line => set.insert line.toName) {}
    census projectLib depRoot sealed exceptions (root :: others)
  | "owners" :: projectLib :: depRoot :: sealedList :: pins :: root :: others =>
    let sealed := (← IO.FS.lines sealedList).foldl (fun set line => set.insert line.toName) {}
    owners projectLib depRoot sealed pins (root :: others)
  | "exports" :: root :: others => exports (root :: others)
  | _ => throw (IO.userError "usage: census LIB DEPS SEALED EXCEPTIONS ROOT... | owners LIB DEPS SEALED PINS ROOT... | exports MODULE... (ROOT: MODULE, or +DIR to look the following roots up in DIR first)")
LEAN
probe=(lean -DwarningAsError=true -DautoImplicit=false --run "$work/import_fidelity.lean")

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

# Two more modules named Main, each in its own library as a pinned package's executable root is:
# one realizes countOperand.eq_2 (census), the other uses Eq.Defs without an owner (owners). Both
# share the declaration `sameName` with the disposable project's Main, with another body.
mkdir -p "$work/census-package" "$work/owners-package"
main_module() {
  printf 'prelude\nimport CensusNeither\n%s\ndef sameName : Bool := %s\n' "$1" "$2"
}
main_module "" true >"$work/Main.lean"
{ main_module "" false
  echo 'theorem Main_countOperand : countOperand .wrapping = false := by simp only [countOperand]'
} >"$work/census-package/Main.lean"
{ main_module "import Eq.Defs" false; uses T; } >"$work/owners-package/Main.lean"

for module in CensusNeither CensusReference CensusConsumer CensusThird Eq/Defs Eq/Owned \
    Eq/SealedEquations/Defs Eq/UseBare Eq/UseOwned Eq/UseSealed Eq/UsePlant Main \
    census-package/Main owners-package/Main; do
  library=$work
  case $module in */Main) library=$work/${module%/Main}; module=Main ;; esac
  bounded_run -i /dev/null 120 -- lake env bash -c '
    export LEAN_PATH="$1:$2:$LEAN_PATH"
    exec lean --root="$1" -DwarningAsError=true -DautoImplicit=false -o "$1/$3.olean" "$1/$3.lean"
  ' _ "$library" "$work" "$module"
done

# Lake supplies the dependency search path. Add the disposable modules to it
# inside the Lake environment, leaving the repository build untouched.
control_probe=(lake env bash -c 'export LEAN_PATH="$1:$LEAN_PATH"; shift; exec "$@"' _ "$work" "${probe[@]}")
expect_rejection() {
  local control=$1
  local expected=$2
  shift 2
  local rc=0
  bounded_run -i /dev/null 120 -- "${control_probe[@]}" "$@" >"$work/control.log" 2>&1 || rc=$?
  printf '%s\n' "$expected" | sort >"$work/expected.log"
  sort -o "$work/control.log" "$work/control.log"
  if [ "$rc" != 1 ] || ! cmp -s "$work/expected.log" "$work/control.log"; then
    cat "$work/control.log" >&2
    echo "ISS-0085: expected '$expected' (status $rc)" >&2
    exit 1
  fi
  echo "ISS-0085 control: $control"
}

# The census controls treat the disposable modules as outside the project (`-`), as Lean's own
# modules are; the exception-row control below counts them as project modules.
: >"$work/empty.tsv"
: >"$work/no-sealed.txt"
census=(census - - "$work/no-sealed.txt")
equation=countOperand.eq_2
consumer_digest=2a9aac725ce467f0dd2c721c4923f78acfb51b2221ba2913f279f7f36131e5df
reference_digest=81be9b010655cb7d05c6230fd127addffeaad7ae4f7087f2fa0f0366b8e7b918
third_digest=bad5bcfdfcdbb00532fac6438e536ca37fbbb819df29da92238821f66b2007d0
package_digest=7ba29b8c227e7f5b61f40e0be944f72669d63dad03e610ffc19b9365eaac6040
pair="$equation"$'\t'"CensusConsumer"$'\t'"CensusReference"$'\t'"$consumer_digest"$'\t'"$reference_digest"
expect_rejection unlisted "shared declaration differs at $pair" \
  "${census[@]}" "$work/empty.tsv" CensusReference CensusConsumer
expect_rejection absent-from-reference "shared declaration differs at $pair" \
  "${census[@]}" "$work/empty.tsv" CensusNeither CensusReference CensusConsumer

printf '%s\tISS-0085\tDisposable modules realize the equation with distinct private support.\n' \
  "$pair" >"$work/control.tsv"
bounded_run -i /dev/null 120 -- "${control_probe[@]}" "${census[@]}" "$work/control.tsv" \
  CensusReference CensusConsumer >"$work/pass.log"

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
bounded_run -i /dev/null 120 -- "${control_probe[@]}" census "$work" - "$work/sealed-reference.txt" \
  "$work/control.tsv" CensusReference CensusConsumer >"$work/pass.log"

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
  bounded_run -i /dev/null 120 -- "${control_probe[@]}" "$@" >"$work/counts.log"
  if [ "$(head -n1 "$work/counts.log")" != "$expected" ]; then
    echo "ISS-0085: control $control counted '$(head -n1 "$work/counts.log")', expected '$expected'" >&2
    exit 1
  fi
  echo "ISS-0085 control: $control"
}
expect_counts owned "0 0 0 10 4 0 2 0" owners "$work" - "$work/no-sealed.txt" "$work/empty.tsv" Eq.UseOwned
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
expect_counts sealed-owner "30 0 3 0 14 0 3 0" owners "$work" - "$work/sealed-defs.txt" "$work/pins-private.tsv" Eq.UseSealed
# shellcheck disable=SC2086
expect_rejection unpinned-private-of-sealed "$(lines 'reseal item NAME of Eq.Defs exported by Eq.UseSealed is not pinned' $private_names)" \
  owners "$work" - "$work/sealed-defs.txt" "$work/empty.tsv" Eq.UseSealed
{ cat "$work/pins-private.tsv"; printf 'Eq.Defs\tEq.UseSealed\tT.len.eq_1\n'; } >"$work/pins-stale.tsv"
expect_rejection stale-reseal-item "stale reseal item Eq.Defs"$'\t'"Eq.UseSealed"$'\t'"T.len.eq_1" \
  owners "$work" - "$work/sealed-defs.txt" "$work/pins-stale.tsv" Eq.UseSealed
# Toolchain-bump fixture: the decided owner form must keep realizing every name the downstream uses
# need, so the importers export no declaration of the definitions' namespace, whatever Lean
# reserves; only the sealed owner's importer realizes the private names, exactly those pinned above.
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
  owners "$work" - "$work/no-sealed.txt" "$work/empty.tsv" Eq.UseBare
# shellcheck disable=SC2086
expect_rejection sealed-definer-without-owner "$(lines 'equation lemma NAME of Eq.Defs is exported by Eq.UseBare, not by its owner Eq.SealedEquations.Defs' $public_names)
$(lines 'reseal item NAME of Eq.Defs exported by Eq.UseBare is not pinned' $private_names)" \
  owners "$work" - "$work/sealed-defs.txt" "$work/empty.tsv" Eq.UseBare
# Two sealed modules: every name is a reseal item; pinned, the check passes.
printf 'Eq.Defs\nEq.UseBare\n' >"$work/sealed-both.txt"
# shellcheck disable=SC2086
expect_rejection unpinned-sealed-to-sealed "$(lines 'reseal item NAME of Eq.Defs exported by Eq.UseBare is not pinned' $public_names $private_names)" \
  owners "$work" - "$work/sealed-both.txt" "$work/empty.tsv" Eq.UseBare
# shellcheck disable=SC2086
rows Eq.UseBare $public_names $private_names >"$work/pins-both.tsv"
expect_counts pinned-sealed-to-sealed "22 22 0 0 7 0 2 0" owners "$work" - "$work/sealed-both.txt" "$work/pins-both.tsv" Eq.UseBare
expect_rejection owner-of-unsealed "Eq.SealedEquations.Defs is an equation-owner module, but Eq.Defs is not a sealed project module" \
  owners "$work" - "$work/no-sealed.txt" "$work/empty.tsv" Eq.SealedEquations.Defs
# A reserved name of another module's definition, private to its exporter, is neither the
# exporter's own nor matcher support: refused, not skipped.
expect_rejection private-realization "$(lines 'reserved name _private.Eq.UsePlant.0.NAME private to Eq.UsePlant belongs to T.len of Eq.Defs: neither Eq.UsePlant'"'"'s own definition nor matcher support' T.len.eq_1 T.len.eq_def T.len.induct)" \
  owners "$work" - "$work/no-sealed.txt" "$work/empty.tsv" Eq.UsePlant
# One pin per name: a name pinned under two exporters is two realizers (ISS-0085), never a reseal
# item.
{ cat "$work/pins-private.tsv"; printf 'Eq.Defs\tEq.UseBare\t_private.Eq.Defs.0.T.hid.eq_1\n'; } >"$work/pins-twice.tsv"
expect_rejection name-pinned-twice "uncaught exception: reseal item _private.Eq.Defs.0.T.hid.eq_1 is pinned twice in $work/pins-twice.tsv: Eq.Defs"$'\t'"Eq.UseSealed"$'\t'"_private.Eq.Defs.0.T.hid.eq_1 and Eq.Defs"$'\t'"Eq.UseBare"$'\t'"_private.Eq.Defs.0.T.hid.eq_1" \
  owners "$work" - "$work/sealed-defs.txt" "$work/pins-twice.tsv" Eq.UseSealed
# Pinned-package definitions (the disposable modules as a package, `-` for the project): the owner
# is the definer, so an owned definition leaves its importer nothing and the ownerless one's
# importer is refused for every name, public or private; an exception row between two package
# modules is refused like one between two project modules.
expect_counts package-owned "0 0 0 10 4 28 0 2" owners - "$work" "$work/no-sealed.txt" "$work/empty.tsv" Eq.UseOwned
# shellcheck disable=SC2086
expect_rejection package-violation "$(lines 'equation lemma NAME of Eq.Defs is exported by Eq.UseBare, not by its owner Eq.Defs' $public_names $private_names)" \
  owners - "$work" "$work/no-sealed.txt" "$work/empty.tsv" Eq.UseBare
expect_rejection package-pair "exception row between unsealed owned modules at $pair: realize the definition's equations in one module both import" \
  census - "$work" "$work/no-sealed.txt" "$work/control.tsv" CensusReference CensusConsumer
# Package-aware module identity. A bare `Main` is the disposable project's (first on LEAN_PATH);
# `+DIR Main` is the package's, outside the project roots' closure, and its only violation is
# covered only when it is a root. The counts census and owners print end with the module files they read.
expect_counts census-project-main "10 3 0 0" census "$work" - "$work/no-sealed.txt" "$work/empty.tsv" \
  CensusReference Main
package_pair="$equation"$'\t'"CensusReference"$'\t'"Main"$'\t'"$reference_digest"$'\t'"$package_digest"
expect_rejection census-package-main "shared declaration differs at $package_pair" \
  census "$work" - "$work/no-sealed.txt" "$work/empty.tsv" CensusReference Main +"$work/census-package" Main
# The two Mains' `sameName` bodies differ, but no environment imports both: counted, not compared.
expect_counts census-shared-name "10 3 0 1" census "$work" - "$work/no-sealed.txt" "$work/empty.tsv" \
  Main +"$work/census-package" Main
# An exception row names modules by name, so it may not name one of two files.
printf '%s\tISS-0085\tThe package Main realizes the equation.\n' "$package_pair" >"$work/main-row.tsv"
expect_rejection census-ambiguous-row "exception row at $package_pair names Main, which is more than one module file" \
  census - - "$work/no-sealed.txt" "$work/main-row.tsv" CensusReference Main +"$work/census-package" Main
expect_counts owners-project-main "0 0 0 0 0 0 2 0" owners "$work" - "$work/no-sealed.txt" "$work/empty.tsv" Main
# shellcheck disable=SC2086
expect_rejection owners-package-main "$(lines 'equation lemma NAME of Eq.Defs is exported by Main, not by its owner Eq.Defs' $public_names $private_names)" \
  owners "$work" - "$work/no-sealed.txt" "$work/empty.tsv" Main +"$work/owners-package" Main
expect_rejection root-directory "uncaught exception: root directory $work/absent is not a directory" \
  census "$work" - "$work/no-sealed.txt" "$work/empty.tsv" Main +"$work/absent" Main
expect_rejection empty-root-group "uncaught exception: no root after +$work/census-package" \
  census "$work" - "$work/no-sealed.txt" "$work/empty.tsv" Main +"$work/census-package" +"$work/owners-package" Main

# The module files the build produced, as Lake reports them. For each module the build above builds
# (every workspace root, and every pinned-package default-target module in its own package), Lake's
# `:importArts` is the module's own .olean and `:setup` lists the .olean of every module it imports,
# both as built for it; Lake rebuilds nothing here, since the build above just built these targets.
# Rows `KIND<TAB>TARGET<TAB>FILE`, KIND `self` or `import`. A result of another shape, a module with
# no or more than one .olean among its artifacts, and an .olean outside the project and package
# libraries (Lake lists no toolchain module) are refused.
produced() {
  local query=() target
  for target in "$@"; do query+=("$target:importArts" "$target:setup"); done
  bounded_run -i /dev/null 600 -- lake query --json "${query[@]}" >"$work/query.json"
  python3 -I -c '
import json, sys
project, deps, *targets = sys.argv[1:]
results = [json.loads(line) for line in sys.stdin.read().splitlines()]
if len(results) != 2 * len(targets):
    sys.exit(f"lake query printed {len(results)} results for {2 * len(targets)} queries")
def olean(arts, where):
    if not isinstance(arts, list) or len(arts) != 1 or not isinstance(arts[0], list):
        sys.exit(f"{where}: artifacts {arts!r} are not one module")
    if not all(isinstance(path, str) for path in arts[0]):
        sys.exit(f"{where}: artifacts {arts!r} are not paths")
    files = [path for path in arts[0] if path.endswith(".olean")]
    if len(files) != 1:
        sys.exit(f"{where}: artifacts {arts!r} have no single .olean")
    if not files[0].startswith((project + "/", deps + "/")):
        sys.exit(f"{where}: {files[0]} is outside the project and package libraries")
    return files[0]
for index, target in enumerate(targets):
    own, setup = results[2 * index], results[2 * index + 1]
    print(f"self\t{target}\t{olean(own, target)}")
    if not isinstance(setup, dict) or not isinstance(setup.get("importArts"), dict):
        sys.exit(f"{target}: setup {setup!r} lists no import artifacts")
    for module, arts in setup["importArts"].items():
        where = target + " import " + module
        print(f"import\t{target}\t{olean(arts, where)}")
' "$project_lib" "$dep_root" "$@" <"$work/query.json"
}
produced "${roots[@]/#/+}" >"$work/produced-project.tsv"
# A package module as `@PACKAGE/+MODULE`, PACKAGE from its build spec (`@PACKAGE/+ROOT` or
# `PACKAGE/LIBRARY`).
mapfile -t package_modules < <(printf '%s\n' "${package_rows[@]}" |
  awk -F '\t' '{ spec = $1; sub(/^@/, "", spec); sub(/\/.*/, "", spec); print "@" spec "/+" $3 }')
produced "${package_modules[@]}" >"$work/produced-package.tsv"
cut -f3 "$work/produced-project.tsv" "$work/produced-package.tsv" | LC_ALL=C sort -u >"$work/expected.txt"
[ -s "$work/expected.txt" ] || { echo "import fidelity: the build produced no module file" >&2; exit 1; }

# The production root selection, which the controls below call too: the project's roots, looked up
# in the project library first, then each package library's default-target modules
# (`+LIBRARY MODULE...` in mutant_build's order). Sets audit_roots.
select_audit_roots() {
  local package_roots
  mapfile -t package_roots < <(printf '%s\n' "${package_rows[@]}" |
    awk -F '\t' '$2 != last { print "+" $2; last = $2 } { print $3 }')
  audit_roots=("+$project_lib" "${roots[@]}" "${package_roots[@]}")
}
pins=scripts/checks/compiler/import_fidelity_reseal.tsv
# run_audits PREFIX ROOT...: the census and the owners check over ROOT..., their output in
# PREFIX.census and PREFIX.owners. Either check's refusal ends the gate.
run_audits() {
  local prefix=$1
  shift
  bounded_run -i /dev/null 120 -- lake env "${probe[@]}" census "$project_lib" "$dep_root" "$work/sealed.txt" \
    scripts/checks/compiler/import_fidelity_exceptions.tsv "$@" >"$prefix.census"
  bounded_run -i /dev/null 120 -- lake env "${probe[@]}" owners "$project_lib" "$dep_root" "$work/sealed.txt" \
    "$pins" "$@" >"$prefix.owners"
}
# check_coverage AUDIT LOG: the project and package module files AUDIT read (LOG after its counts
# line, which must list each once, in byte order) are exactly the files the build produced.
check_coverage() {
  tail -n +2 "$2" >"$2.files"
  if ! LC_ALL=C sort -cu "$2.files" 2>/dev/null; then
    echo "import fidelity: the $1 audit's file list is not sorted or lists a file twice" >&2
    return 1
  fi
  LC_ALL=C comm -23 "$work/expected.txt" "$2.files" | sed "s|.*|import fidelity: the $1 audit did not read &, which the build produced|" >"$2.uncovered"
  LC_ALL=C comm -13 "$work/expected.txt" "$2.files" | sed "s|.*|import fidelity: the $1 audit read &, which the build did not produce|" >>"$2.uncovered"
  if [ -s "$2.uncovered" ]; then
    cat "$2.uncovered" >&2
    return 1
  fi
}
# expect_uncovered CONTROL PREFIX MISSING: both audits in PREFIX passed, and the coverage check
# refuses each for exactly the files listed in MISSING, nothing else.
expect_uncovered() {
  local control=$1 prefix=$2 missing=$3 audit rc
  for audit in census owners; do
    rc=0
    check_coverage "$audit" "$prefix.$audit" 2>"$prefix.$audit.err" || rc=$?
    sed "s|.*|import fidelity: the $audit audit did not read &, which the build produced|" "$missing" >"$prefix.$audit.expected"
    if [ "$rc" = 0 ] || ! cmp -s "$prefix.$audit.expected" "$prefix.$audit.err"; then
      cat "$prefix.$audit.err" >&2
      echo "ISS-0085: control $control: the $audit audit's coverage check did not refuse exactly the files $missing lists (exit $rc)" >&2
      exit 1
    fi
  done
  echo "ISS-0085 control: $control"
}

# Control package-roots-missing: the production selection without its package groups. Both audits
# pass and read only the package files project modules import; the coverage check refuses each for
# exactly the other package files the build produced. A production selection with no package root
# fails here. Were the project to import every package file, dropping the package roots would lose
# no coverage and this control would fail, asking for a different one.
select_audit_roots
project_group=()
in_project=0
for root in "${audit_roots[@]}"; do
  case $root in
    "+$project_lib") in_project=1 ;;
    +*) in_project=0 ;;
  esac
  [ "$in_project" = 0 ] || project_group+=("$root")
done
[ "${#project_group[@]}" -lt "${#audit_roots[@]}" ] ||
  { echo "ISS-0085: control package-roots-missing: the production audit roots select no package root" >&2; exit 1; }
cut -f3 "$work/produced-project.tsv" | LC_ALL=C sort -u | LC_ALL=C comm -23 "$work/expected.txt" - >"$work/package-only.txt"
[ -s "$work/package-only.txt" ] ||
  { echo "ISS-0085: control package-roots-missing: project modules import every package file the build produced" >&2; exit 1; }
run_audits "$work/no-package" "${project_group[@]}"
expect_uncovered package-roots-missing "$work/no-package" "$work/package-only.txt"

# Control workspace-module-missing: the production selection without one workspace root that no
# built module imports (the first in byte order; the import graph is acyclic, so one exists). Both
# audits pass, and the coverage check refuses each for exactly the files the build produced for no
# other target: that root's .olean and those of the modules only it imports.
IFS=$'\t' read -r dropped_target dropped_file < <(awk -F '\t' '
  NR == FNR { if ($1 == "import") imported[$3] = 1; next }
  $1 == "self" && !($3 in imported) { print $2 "\t" $3; exit }' \
  <(cat "$work/produced-project.tsv" "$work/produced-package.tsv") "$work/produced-project.tsv")
dropped=${dropped_target#+}
[ -n "$dropped" ] || { echo "ISS-0085: control workspace-module-missing: every workspace root is imported" >&2; exit 1; }
select_audit_roots
without_module=()
in_project=0
removed=0
for root in "${audit_roots[@]}"; do
  case $root in
    "+$project_lib") in_project=1 ;;
    +*) in_project=0 ;;
  esac
  if [ "$in_project" = 1 ] && [ "$root" = "$dropped" ]; then
    removed=$((removed + 1))
  else
    without_module+=("$root")
  fi
done
[ "$removed" = 1 ] ||
  { echo "ISS-0085: control workspace-module-missing: the production audit roots select $dropped $removed times" >&2; exit 1; }
awk -F '\t' -v dropped="$dropped_target" '$2 != dropped { print $3 }' \
  "$work/produced-project.tsv" "$work/produced-package.tsv" | LC_ALL=C sort -u |
  LC_ALL=C comm -23 "$work/expected.txt" - >"$work/dropped.txt"
grep -qxF "$dropped_file" "$work/dropped.txt" ||
  { echo "ISS-0085: control workspace-module-missing: another target imports $dropped_file" >&2; exit 1; }
run_audits "$work/no-module" "${without_module[@]}"
expect_uncovered "workspace-module-missing ($dropped)" "$work/no-module" "$work/dropped.txt"

# The production audits, over the production selection.
select_audit_roots
run_audits "$work/audit" "${audit_roots[@]}"
check_coverage census "$work/audit.census"
check_coverage owners "$work/audit.owners"

read -r census_files census_project census_package census_shared <"$work/audit.census"
read -r checked sealed_pairs sealed_private own_definition matcher_support package_owned owners_project owners_package <"$work/audit.owners"
echo "ok   import fidelity (ISS-0085): both audits read exactly the $(wc -l <"$work/expected.txt") project and pinned-package module files that Lake reports the build produced for the ${#roots[@]} lakefile modules and the ${#package_rows[@]} pinned-package default-target modules, with their imports"
echo "ok   import fidelity (ISS-0085): every shared declaration of the $census_files module files those modules import (with themselves: $census_project project, $census_package pinned-package, the rest Lean's) is one realization or a listed exception; $census_shared module names have more than one file; no environment imports two files of one name, so those are not compared with each other"
echo "ok   import fidelity (ISS-0085): over the same $owners_project project and $owners_package pinned-package module files, each of the $checked equation lemmas of project definitions exported outside their definer (public, or private to the definer) is exported by its owner alone, except the $((sealed_pairs + sealed_private)) reseal items pinned in $pins ($sealed_pairs exported by one sealed module for another, $sealed_private private to a sealed definer); every equation lemma of a pinned-package definition is exported by its definer alone ($package_owned there); names private to their exporter are its own definitions' ($own_definition) or per-module matcher equations and splitters of another module's matcher ($matcher_support)"
