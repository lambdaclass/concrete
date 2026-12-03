#!/usr/bin/env bash
# Compare checked lookup and trie insertion on dense keys. Run inside nix develop.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../.."
source scripts/checks/lib/gate_env.sh
gate_limits 64 40000
base=${1:-32}
mode=${2:-all}
[[ $# -le 2 && "$base" =~ ^[1-9][0-9]{0,4}$ && "$mode" =~ ^(all|trie)$ ]] ||
  { echo "usage: $0 [positive base size] [all|trie]" >&2; exit 2; }
work=$(mktemp -d)
trap 'bounded_summary; rm -rf "$work"' EXIT
BOUNDED_PARENT="$work"
source scripts/checks/lib/bounded.sh

bounded_run 120 -- lake build Concrete.Validation.Trie Concrete.Validation.Lockstep
cat >"$work/Bench.lean" <<'LEAN'
import Lean
import Concrete.Validation.Trie
import Concrete.Validation.Lockstep

open Lean Concrete.Validation

def checkRows (lookup : Nat → Option Nat) (keys values : List Nat) (budget : Nat) : Bool :=
  let check := forPairs () id
    (fun index key value => Checker.guard () index fun () => lookup key == some value)
    0 keys values
  match check.run budget with
  | (.ok (), used) => used == budget
  | _ => false

def directCheck (_ : Unit) := checkRows (fun key => some (key + 1))
def trieCheck (table : Trie Nat) := checkRows table.lookup
def listCheck (table : List (Nat × Nat)) := checkRows (fun key => Trie.assocLookup key table)
def arrayCheck (table : Array Nat) := checkRows (fun key => table[key]?)

def trieInsertCheck (_ : Unit) (keys values : List Nat) (budget : Nat) : Bool :=
  let check := foldPairs () id (fun index (table : Trie Nat) key value => .step fun () =>
    let table := table.insert key value
    if table.lookup key == some value then .pure table else .reject () index)
    0 Trie.empty keys values
  match check.run budget with
  | (.ok _, used) => used == budget
  | _ => false

def trieExpr : Trie Nat → Expr
  | .empty => mkApp (mkConst ``Trie.empty) (mkConst ``Nat)
  | .node value even odd =>
    mkApp4 (mkConst ``Trie.node) (mkConst ``Nat) (toExpr value) (trieExpr even) (trieExpr odd)

-- Reuse the pristine environment so each check has a new kernel reduction cache.
def measureKernel (env : Environment) (checker : Name) (table keys values budget : Expr) : IO Nat := do
  let type := mkApp3 (mkConst ``Eq [.succ .zero]) (mkConst ``Bool)
    (mkApp4 (mkConst checker) table keys values budget) (toExpr true)
  let proof := mkApp2 (mkConst ``Eq.refl [.succ .zero]) (mkConst ``Bool) (toExpr true)
  let decl := Declaration.thmDecl { name := `benchCertificate, levelParams := [], type, value := proof }
  let start ← IO.monoNanosNow
  match env.addDeclCore 0 100000 decl none with
  | .ok _ => return (← IO.monoNanosNow) - start
  | .error _ => throw <| IO.userError s!"kernel rejected {checker}"

-- Name closed payloads before timing so the kernel can share them at each use.
def payload (env : Environment) (name : Name) (type value : Expr) : IO Environment :=
  match env.addDeclCore 0 100000 (.defnDecl {
    name, levelParams := [], type, value, hints := .regular 0, safety := .safe }) none with
  | .ok env => pure env
  | .error _ => throw <| IO.userError s!"kernel rejected payload {name}"

def bench (base : Nat) (trieOnly : Bool) : Elab.Command.CommandElabM Unit := do
  let env ← getEnv
  let header := "keys,direct_ns,trie_ns,trie_insert_lookup_ns"
  let header := if trieOnly then header else header ++ ",list_ns,array_ns"
  IO.println header
  for factor in [1, 2, 4, 8] do
    let keys := List.range (base * factor)
    let entries := keys.map fun key => (key, key + 1)
    let values := entries.map Prod.snd
    let env ← payload env `benchKeys (toTypeExpr (List Nat)) (toExpr keys)
    let env ← payload env `benchValues (toTypeExpr (List Nat)) (toExpr values)
    let budget := toExpr (2 * keys.length + 1)
    let cases := [
      (``directCheck, toTypeExpr Unit, toExpr ()),
      (``trieCheck, mkApp (mkConst ``Trie) (mkConst ``Nat), trieExpr (Trie.ofAssoc entries)),
      (``trieInsertCheck, toTypeExpr Unit, toExpr ())]
    let cases := if trieOnly then cases else cases ++ [
      (``listCheck, toTypeExpr (List (Nat × Nat)), toExpr entries),
      (``arrayCheck, toTypeExpr (Array Nat), toExpr values.toArray)]
    let mut samples := cases.map fun _ => #[]
    for _ in List.range 5 do
      let mut round := []
      for (checker, type, table) in cases do
        let env ← payload env `benchTable type table
        round := round ++ [← measureKernel env checker (mkConst `benchTable)
          (mkConst `benchKeys) (mkConst `benchValues) budget]
      samples := samples.zipWith Array.push round
    let medians := samples.map fun times => toString (times.qsort (· < ·))[2]!
    IO.println (",".intercalate (toString (base * factor) :: medians))
LEAN
trie_only=false
if [ "$mode" = trie ]; then trie_only=true; fi
printf '\nrun_cmd bench %s %s\n' "$base" "$trie_only" >>"$work/Bench.lean"
bounded_run 120 -- lake env lean "$work/Bench.lean"
