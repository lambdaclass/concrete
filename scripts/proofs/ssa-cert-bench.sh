#!/usr/bin/env bash
# Compare two renaming environments on the same producer output. Run inside nix develop.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../.."
source scripts/checks/lib/gate_env.sh
gate_limits 64 40000
base=${1:-16}
width=${2:-12}
pairs=${3:-3}
diamonds=${4:-2}
[[ $# -le 4 && "$base" =~ ^[1-9][0-9]{0,3}$ && "$width" =~ ^[1-9][0-9]{0,2}$ &&
   "$pairs" =~ ^[1-5]$ && "$diamonds" =~ ^[1-9][0-9]?$ ]] ||
  { echo "usage: $0 [base functions] [live-root width] [pairs, 1–5] [diamonds per function]" >&2; exit 2; }
work=$(mktemp -d)
trap 'bounded_summary; rm -rf "$work"' EXIT
BOUNDED_PARENT="$work"
source scripts/checks/lib/bounded.sh

bounded_run 180 -- lake build +Concrete.Memory.ReferenceSSAValidation +Concrete.Memory.Lowering +Concrete.Validation.Trie
cp scripts/proofs/ssa_cert_bench.lean "$work/Bench.lean"

cat >>"$work/Bench.lean" <<'LEAN'

open Lean Concrete.Validation.Spike

def admit (env : Environment) (checker : Name) (expected : Bool) : Bool :=
  let type := mkApp3 (mkConst ``Eq [.succ .zero]) (mkConst ``Bool)
    (mkApp (mkConst checker) (mkConst `benchPayload)) (toExpr expected)
  let value := mkApp2 (mkConst ``Eq.refl [.succ .zero]) (mkConst ``Bool) (toExpr expected)
  let decl := Declaration.thmDecl { name := `benchCertificate, levelParams := [], type, value }
  match env.addDeclCore 0 100000 decl none with
  | .ok _ => true
  | .error _ => false

def installPayload (env : Environment) (payload : List Payload) : IO Environment :=
  match env.addDeclCore 0 100000 (.defnDecl {
    name := `benchPayload, levelParams := [], type := toTypeExpr (List Payload), value := toExpr payload,
    hints := .regular 0, safety := .safe }) none with
  | .ok env => pure env
  | .error _ => throw (IO.userError "kernel rejected payload definition")

def compiled (checker : List Payload → Bool) (payload : List Payload) (expected : Bool) : IO Nat := do
  let start ← IO.monoNanosNow
  unless checker payload == expected do throw (IO.userError "wrong compiled verdict")
  return (← IO.monoNanosNow) - start

def bench (functions diamonds width pair : Nat) (trie control : Bool) : Elab.Command.CommandElabM Unit := do
  let pristine ← getEnv
  let start ← IO.monoNanosNow
  let payload ← produce functions diamonds width
  let payload ←
    if control then
      match payload with
      | [] => throwError "empty control program"
      | first :: rest => match changeTrapOrigin first with
        | some changed => pure (changed :: rest)
        | none => throwError "control fixture had no overflow trap"
    else pure payload
  let produced ← IO.monoNanosNow
  let env ← installPayload pristine payload
  let installed ← IO.monoNanosNow
  let checker := if trie then checkTrie else checkAssoc
  let name := if trie then ``checkTrie else ``checkAssoc
  let compiledNs ← compiled checker payload (!control)
  let startKernel ← IO.monoNanosNow
  unless admit env name (!control) do throwError "kernel rejected {name}"
  let kernelNs := (← IO.monoNanosNow) - startKernel
  let instructions := payload.foldl (fun n f =>
    f.source.foldl (fun total b => total + b.body.length + 1) n) 0
  let msPerInst := kernelNs.toFloat / (1000000 * instructions.toFloat)
  if control then
    IO.println s!"origin control rejected by {name} in compiled Lean and the kernel"
  else if pair == 0 then
    IO.println s!"pristine origin control accepted by {name} in compiled Lean and the kernel"
  else IO.println s!"{pair},{functions},{diamonds},{width},{instructions},{if trie then "trie" else "assoc"},{produced - start},{installed - produced},{compiledNs},{kernelNs},{msPerInst}"
LEAN

printf '%s\n' 'pair,functions,diamonds_per_function,width,memory_ops_including_terminators,representation,produce_ns,quote_and_install_ns,compiled_ns,kernel_ns,kernel_ms_per_op'
for ((pair = 1; pair <= pairs; pair++)); do
  for functions in "$base" "$((8 * base))"; do
    representations=(false true)
    if ((pair % 2 == 0)); then representations=(true false); fi
    for trie in "${representations[@]}"; do
      cp "$work/Bench.lean" "$work/Run.lean"
      printf '\n#eval bench %s %s %s %s %s false\n' "$functions" "$diamonds" "$width" "$pair" "$trie" >>"$work/Run.lean"
      if [[ $(uname -s) == Linux && -x /usr/bin/time ]]; then
        bounded_run 180 -- /usr/bin/time -f "peak_rss_kib=%M (pair=$pair functions=$functions trie=$trie)" \
          lake env lean -DwarningAsError=true -DautoImplicit=false "$work/Run.lean"
      else
        bounded_run 180 -- lake env lean -DwarningAsError=true -DautoImplicit=false "$work/Run.lean"
      fi
    done
  done
done

# Run an isolated origin mutation on the same producer route. Keep it outside timed samples.
# First admit the pristine control at the same dimensions.
cp "$work/Bench.lean" "$work/Control.lean"
for trie in false true; do
  printf '\n#eval bench 1 1 %s 0 %s false\n#eval bench 1 1 %s 0 %s true\n' \
    "$width" "$trie" "$width" "$trie" >>"$work/Control.lean"
done
bounded_run 60 -- lake env lean -DwarningAsError=true -DautoImplicit=false "$work/Control.lean"
