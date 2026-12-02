#!/usr/bin/env bash
# Import fidelity (ISS-0085), over every module the lakefile's targets build:
# - census: no two modules export one declaration with different bodies, except the rows of
#   import_fidelity_exceptions.tsv; no row is stale, and no row pairs two unsealed project modules;
# - owners: every equation lemma (any name Lean reserves for on-demand realization) of a project
#   definition, public or private to its definer, is exported by that definition's equation owner
#   and by no other module, except the reseal items pinned in import_fidelity_reseal.tsv; no pin is
#   stale.
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/../lib/gate_env.sh"
cd "$(dirname "${BASH_SOURCE[0]}")/../../.."
source scripts/checks/lib/git_sandbox.sh
git_sandbox
work=$(mktemp -d)
BOUNDED_PARENT="$work"
source scripts/checks/lib/bounded.sh
trap 'bounded_summary; rm -rf "$work"' EXIT
# The probed roots are every module the lakefile's targets build (libraries' roots and globs, the
# executable's root), read from lakefile.toml by mutant_build, never a hand-written list. Dynamic
# imports are invisible to Lake's import scan, so build exactly these roots first.
mapfile -t roots < <(python3 -I scripts/checks/lib/mutant_build.py workspace-modules)
[ "${#roots[@]}" -gt 0 ] || { echo "import fidelity: lakefile.toml names no module" >&2; exit 1; }
bounded_run -i /dev/null 1800 -- lake build "${roots[@]}"
# Sealed modules: the pinned stage-interface manifest (scripts/checks/stage_interfaces.sh).
awk '{ sub(/\.lean$/, "", $2); gsub("/", ".", $2); print $2 }' scripts/checks/lib/stage_interfaces.sha256 \
  >"$work/sealed.txt"
[ "$(wc -l <"$work/sealed.txt")" = 22 ] || { echo "import fidelity: sealed manifest is not 22 modules" >&2; exit 1; }
project_lib=$(pwd)/.lake/build/lib/lean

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
#   rows it settles. Names private to the exporting module itself (the matcher support Lean
#   realizes per module, `_private.<Exporter>.0.…`) cannot be exported by another module. The
#   owners mode enforces this with Lean's own reserved-name predicates (`isReservedName`), so a new
#   realization kind is covered without a list here.
# - import_fidelity_exceptions.tsv lists only definitions this project cannot own: those of Lean
#   itself or of pinned dependencies, realized independently by modules that cannot share an owner
#   (a sealed module or a dependency on one side). A row between two unsealed project modules is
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

def census (projectLib : String) (sealed : NameSet) (exceptions : String) (roots : List String) :
    IO UInt32 := do
  let mut pending : Std.HashSet String := {}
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
    let unsealedProject (m : String) : IO Bool := do
      return (← isProjectModule projectLib m.toName) && !sealed.contains m.toName
    if (← unsealedProject left) && (← unsealedProject right) then
      IO.eprintln s!"exception row between unsealed project modules at {key}: realize the definition's equations in one module both import"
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

/-- Every reserved name a project module exports, attributed to its definition's equation owner.
A name private to the exporting module itself (matcher support Lean realizes per module) is unique
to that module and skipped; every other name, public or private to its definer, is checked. The
reseal items, which no owner line can remove before a reseal, are pinned in `pins` (rows
`definer<TAB>exporter<TAB>name`): a sealed definer's name exported by another sealed module (both
import lists are frozen), or private to a sealed definer (its owner module cannot name it). -/
def owners (projectLib : String) (sealed : NameSet) (pins : String) (roots : List String) :
    IO UInt32 := do
  let mut pending : Std.HashSet String := {}
  for line in (← IO.FS.lines pins) do
    let [definer, exporter, name] := line.splitOn "\t"
      | throw (IO.userError s!"malformed reseal item in {pins}: {line}")
    if definer.isEmpty || exporter.isEmpty || name.isEmpty || pending.contains line then
      throw (IO.userError s!"invalid or duplicate reseal item in {pins}: {line}")
    pending := pending.insert line
  -- Load the environment extensions: some reserved-name predicates read them (matcher info for
  -- `match_<n>.congr_eq_<m>`, sparse-casesOn info for `else_eq`).
  unsafe enableInitializersExecution
  let env ← importModules (roots.toArray.map ({ module := ·.toName })) {} (loadExts := true)
  let names := env.header.moduleNames
  let mut project : NameSet := {}
  for moduleName in names do
    if ← isProjectModule projectLib moduleName then
      project := project.insert moduleName
  let mut status : UInt32 := 0
  let mut checked := 0
  let mut sealedPairs := 0
  let mut sealedPrivate := 0
  let mut ownPrivate := 0
  for h : index in [0:names.size] do
    let moduleName := names[index]
    unless project.contains moduleName do
      continue
    if let some definer := ownerFor? moduleName then
      unless sealed.contains definer && project.contains definer do
        IO.eprintln s!"{moduleName} is an equation-owner module, but {definer} is not a sealed project module"
        status := 1
        continue
    for name in env.header.moduleData[index]!.constNames do
      unless isReservedName env name do
        continue
      if privateModule? name == some moduleName then
        ownPrivate := ownPrivate + 1
        continue
      let some base := baseOf env name
        | throw (IO.userError s!"reserved name {name} of {moduleName} has no base declaration")
      let some definerIndex := env.getModuleIdxFor? base
        | continue
      let definer := names[definerIndex.toNat]!
      if definer == moduleName || !project.contains definer then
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
    IO.println s!"{checked} {sealedPairs} {sealedPrivate} {ownPrivate}"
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

public def main (args : List String) : IO UInt32 := do
  initSearchPath (← findSysroot)
  match args with
  | "census" :: projectLib :: sealedList :: exceptions :: root :: others =>
    let sealed := (← IO.FS.lines sealedList).foldl (fun set line => set.insert line.toName) {}
    census projectLib sealed exceptions (root :: others)
  | "owners" :: projectLib :: sealedList :: pins :: root :: others =>
    let sealed := (← IO.FS.lines sealedList).foldl (fun set line => set.insert line.toName) {}
    owners projectLib sealed pins (root :: others)
  | "exports" :: root :: others => exports (root :: others)
  | _ => throw (IO.userError "usage: census LIB SEALED EXCEPTIONS ROOT... | owners LIB SEALED PINS ROOT... | exports ROOT...")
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

for module in CensusNeither CensusReference CensusConsumer CensusThird Eq/Defs Eq/Owned \
    Eq/SealedEquations/Defs Eq/UseBare Eq/UseOwned Eq/UseSealed; do
  bounded_run -i /dev/null 120 -- lake env bash -c '
    export LEAN_PATH="$1:$LEAN_PATH"
    exec lean --root="$1" -DwarningAsError=true -DautoImplicit=false -o "$1/$2.olean" "$1/$2.lean"
  ' _ "$work" "$module"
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
census=(census - "$work/no-sealed.txt")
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
expect_rejection unsealed-pair "exception row between unsealed project modules at $pair: realize the definition's equations in one module both import" \
  census "$work" "$work/no-sealed.txt" "$work/control.tsv" CensusReference CensusConsumer
echo CensusReference >"$work/sealed-reference.txt"
bounded_run -i /dev/null 120 -- "${control_probe[@]}" census "$work" "$work/sealed-reference.txt" \
  "$work/control.tsv" CensusReference CensusConsumer

# Owners. An owned definition and a sealed definer's owner module leave their importers nothing,
# except the private definition's names the sealed owner module cannot name: reseal items, pinned.
echo Eq.Defs >"$work/sealed-defs.txt"
# A passing owners run prints: checked names, pinned sealed-to-sealed items, pinned private items of
# sealed definers, and names private to their exporter (skipped). The controls pin these counts.
expect_counts() {
  local control=$1
  local expected=$2
  shift 2
  bounded_run -i /dev/null 120 -- "${control_probe[@]}" "$@" >"$work/counts.log"
  if [ "$(cat "$work/counts.log")" != "$expected" ]; then
    echo "ISS-0085: control $control counted '$(cat "$work/counts.log")', expected '$expected'" >&2
    exit 1
  fi
  echo "ISS-0085 control: $control"
}
expect_counts owned "0 0 0 14" owners "$work" "$work/no-sealed.txt" "$work/empty.tsv" Eq.UseOwned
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
expect_counts sealed-owner "30 0 3 14" owners "$work" "$work/sealed-defs.txt" "$work/pins-private.tsv" Eq.UseSealed
# shellcheck disable=SC2086
expect_rejection unpinned-private-of-sealed "$(lines 'reseal item NAME of Eq.Defs exported by Eq.UseSealed is not pinned' $private_names)" \
  owners "$work" "$work/sealed-defs.txt" "$work/empty.tsv" Eq.UseSealed
{ cat "$work/pins-private.tsv"; printf 'Eq.Defs\tEq.UseSealed\tT.len.eq_1\n'; } >"$work/pins-stale.tsv"
expect_rejection stale-reseal-item "stale reseal item Eq.Defs"$'\t'"Eq.UseSealed"$'\t'"T.len.eq_1" \
  owners "$work" "$work/sealed-defs.txt" "$work/pins-stale.tsv" Eq.UseSealed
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
  owners "$work" "$work/no-sealed.txt" "$work/empty.tsv" Eq.UseBare
# shellcheck disable=SC2086
expect_rejection sealed-definer-without-owner "$(lines 'equation lemma NAME of Eq.Defs is exported by Eq.UseBare, not by its owner Eq.SealedEquations.Defs' $public_names)
$(lines 'reseal item NAME of Eq.Defs exported by Eq.UseBare is not pinned' $private_names)" \
  owners "$work" "$work/sealed-defs.txt" "$work/empty.tsv" Eq.UseBare
# Two sealed modules: every name is a reseal item; pinned, the check passes.
printf 'Eq.Defs\nEq.UseBare\n' >"$work/sealed-both.txt"
# shellcheck disable=SC2086
expect_rejection unpinned-sealed-to-sealed "$(lines 'reseal item NAME of Eq.Defs exported by Eq.UseBare is not pinned' $public_names $private_names)" \
  owners "$work" "$work/sealed-both.txt" "$work/empty.tsv" Eq.UseBare
# shellcheck disable=SC2086
rows Eq.UseBare $public_names $private_names >"$work/pins-both.tsv"
expect_counts pinned-sealed-to-sealed "22 22 0 7" owners "$work" "$work/sealed-both.txt" "$work/pins-both.tsv" Eq.UseBare
expect_rejection owner-of-unsealed "Eq.SealedEquations.Defs is an equation-owner module, but Eq.Defs is not a sealed project module" \
  owners "$work" "$work/no-sealed.txt" "$work/empty.tsv" Eq.SealedEquations.Defs

bounded_run -i /dev/null 120 -- lake env "${probe[@]}" census "$project_lib" "$work/sealed.txt" \
  scripts/checks/compiler/import_fidelity_exceptions.tsv "${roots[@]}"
echo "ok   import fidelity (ISS-0085): every shared declaration of the lakefile's modules is one realization or a listed exception"
pins=scripts/checks/compiler/import_fidelity_reseal.tsv
bounded_run -i /dev/null 120 -- lake env "${probe[@]}" owners "$project_lib" "$work/sealed.txt" "$pins" \
  "${roots[@]}" >"$work/owners.log"
read -r checked sealed_pairs sealed_private own_private <"$work/owners.log"
echo "ok   import fidelity (ISS-0085): each of the $checked equation lemmas of project definitions exported outside their definer (public, or private to the definer) is exported by its owner alone, except the $((sealed_pairs + sealed_private)) reseal items pinned in $pins ($sealed_pairs exported by one sealed module for another, $sealed_private private to a sealed definer); names private to the exporting module (matcher support, $own_private names) are that module's own"
