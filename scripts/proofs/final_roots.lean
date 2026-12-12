import Concrete.FinalRoots
import Concrete.PremiseCatalog
import LeanExport.Parse
import Lean.Environment
import Lean.Util.Path

/-!
# FIVE CHECKERS ON SLICE 0'S FINAL ROOTS (ROADMAP R-0762)

    nix develop .#rootcheck --command lake env lean --run scripts/proofs/final_roots.lean RECORD

Re-checks the final theorem roots (`Concrete/FinalRoots.lean`) and their dependency closure with five
checkers, each in the form it checks, and writes RECORD: one tab-separated row per checker with the
commit, architecture, checker version, form, wall time and peak RSS. Exit 0 when every check holds,
1 when one fails, 2 when the run could not start (a tool or the clean checkout is missing).

  R  the roots: `Concrete.FinalRoots` declares exactly one theorem per published statement of
     `Concrete.Premises.composed` (`<id>` and `<id>_image`), each without universe parameters, of
     type exactly that statement's proposition constant and with exactly the catalog's theorem as
     its value up to eta (the elaborator introduces the statement's implicit binders); the reference (`final_roots/Reference.lean`) declares exactly those theorem names.
  E  the export: the toolchain's `leanexport` writes the roots and their dependency closure (with
     the constants the comparator compares, `comparatorTargets`) as one NDJSON stream. It holds every
     root as a theorem and declares only the standard axioms, and every declaration in it equals
     the one Lean built, in the kernel's view (`kernelView`; the fields scripts/proofs/theorems.lean's
     canonical form compares), parsed with the toolchain's own `LeanExport.parseStream`.
  L  `leanchecker --fresh Concrete.FinalRoots`: every constant of the roots module's `.olean`
     import closure, Lean core included, replayed into an empty kernel environment.
  4  `lean4lean --fresh Concrete.FinalRoots`: the same `.olean` closure, through lean4lean's kernel.
  C  `con-leche --verified --jobs=1` on the stream (scripts/proofs/external.sh's flags).
  K  nanoda on the stream, the standard axioms permitted, any other a hard error.
  P  `lake comparator`, sandboxed by `bwrap` (`COMPARATOR_BWRAP`; never `--inadvisably-no-sandbox`):
     it builds and exports `Concrete.FinalRoots` inside the sandbox, compares each root's statement,
     and every constant it names, with the reference's, checks the axioms against the standard three
     and replays the export through Lean's kernel. The reference is the trusted side, elaborated
     here and handed over with `--challenge-from-export`.

NEGATIVE CONTROLS, three modules under final_roots/ that differ from the honest roots in one
property, each run through every checker that targets it, with the reason checked:
  X  CorruptedProof: the source-to-LCB root added unchecked with the image root's proof. L and 4
     (`--fresh`, as the roots), C, K and P (`--solution-from-export`) refuse it.
  W  WeakenedStatement: that root states `True ∨ Slice0SourceToLCB`, honestly proved. P refuses it.
     The kernels check proofs against the stated type and do not target statements.
  A  NonstandardAxiom: that root proved from an axiom stating it. P and K refuse the axiom; C
     declines it (exit 2: con-leche does not support non-standard axioms). L and 4 replay axioms
     and do not target axiom policy.
  The control exports reach P by `--solution-from-export`; so does the honest stream (T), which P
  must accept, and P's control verdicts count only when it does, so the three refusals are the
  controls' own and not a sandbox that failed to start.
-/

open Lean

/-! ## Running tools -/

structure Tally where
  pass : Nat := 0
  fail : Nat := 0

def ok (tally : IO.Ref Tally) (msg : String) : IO Unit := do
  IO.println s!"  ok   {msg}"; tally.modify fun t => { t with pass := t.pass + 1 }

def no (tally : IO.Ref Tally) (msg : String) : IO Unit := do
  IO.println s!"  FAIL {msg}"; tally.modify fun t => { t with fail := t.fail + 1 }

/-- A run's exit code, combined output, wall seconds and peak RSS (KiB), both from GNU time. -/
structure Run where
  code : UInt32
  out : String
  seconds : String
  rssKiB : String

def requireEnv (name : String) : IO String := do
  match ← IO.getEnv name with
  | some v => if v.isEmpty then throw (IO.userError s!"{name} is empty") else pure v
  | none => throw (IO.userError s!"{name} is not set (run inside `nix develop .#rootcheck`)")

/-- Runs `cmd args` under GNU time (`CONCRETE_GNU_TIME`), which reports the child's wall time and
peak RSS into a file of its own, so the tool's output is untouched. -/
def timed (tmp : System.FilePath) (cmd : String) (args : Array String)
    (env : Array (String × Option String) := #[]) (cwd : Option System.FilePath := none) : IO Run := do
  let time ← requireEnv "CONCRETE_GNU_TIME"
  let report := tmp / "time.txt"
  let out ← IO.Process.output { cmd := time, args := #["-o", report.toString, "-f", "%e %M", cmd] ++ args, env, cwd }
  let lines := (← IO.FS.readFile report).splitOn "\n" |>.filter (· != "")
  -- GNU time writes "Command exited with non-zero status N" before the format line.
  let (seconds, rss) := match (lines.getLast?.getD "").splitOn " " with
    | [s, m] => (s, m)
    | _ => ("?", "?")
  return { code := out.exitCode, out := out.stdout ++ out.stderr, seconds, rssKiB := rss }

def capture (cmd : String) (args : Array String) (cwd : Option System.FilePath := none) : IO String := do
  let out ← IO.Process.output { cmd, args, cwd }
  unless out.exitCode == 0 do
    throw (IO.userError s!"{cmd} {args} exited with {out.exitCode}: {out.stderr}")
  return out.stdout.trimAscii.toString

def lastLines (s : String) (n : Nat := 3) : String :=
  " / ".intercalate ((s.splitOn "\n").filter (· != "") |>.reverse.take n |>.reverse)

/-! ## The roots -/

structure Root where
  name : Name
  statement : Name
  proof : Name

/-- One root per published statement of the premise catalog: each composed theorem and its image
step. -/
def expectedRoots : List Root :=
  Concrete.Premises.composed.flatMap fun (c : Concrete.Premises.ComposedTheorem) =>
    [⟨`Concrete.FinalRoots ++ .mkSimple c.id, c.proposition, c.theoremName⟩,
     ⟨`Concrete.FinalRoots ++ .mkSimple (c.id ++ "_image"), c.imageStatement, c.imageTheorem⟩]

def standardAxioms : List Name := [``propext, ``Classical.choice, ``Quot.sound]

/-- The constants `lake comparator` looks up in both exports besides the theorems and axioms it is
given: Lake's `Lake.Check.primitiveTargets` and, with `Quot.sound` permitted, `builtinTargets`
(src/lake/Lake/CLI/Check.lean of Lean v4.35.0, not exported by Lake). A constant missing here makes
the comparator refuse with "Const not found in challenge", so a longer list in a later toolchain
fails closed. -/
def comparatorTargets : List Name :=
  [``Nat.add, ``Nat.sub, ``Nat.mul, ``Nat.pow, ``Nat.gcd, ``Nat.div, ``Nat.mod, ``Nat.beq,
   ``Nat.ble, ``Nat.land, ``Nat.lor, ``Nat.xor, ``Nat.shiftLeft, ``Nat.shiftRight,
   ``String.ofList, ``Char.ofNat, ``List, ``eagerReduce, ``Nat, ``String, ``String.mk, ``Char,
   ``optParam, ``autoParam, ``semiOutParam, ``outParam, ``Quot, ``Quot.mk, ``Quot.lift, ``Quot.ind]

/-- What the kernel reads of an expression: metadata, binder names, binder annotations and the let
`nondep` flag erased, as in scripts/proofs/theorems.lean's canonical declaration form (an exporter
shares one node among expressions equal up to those, so a stream legitimately carries whichever
spelling it met first). -/
partial def kernelExpr : Expr → Expr
  | .mdata _ e => kernelExpr e
  | .app f a => .app (kernelExpr f) (kernelExpr a)
  | .lam _ t b _ => .lam .anonymous (kernelExpr t) (kernelExpr b) .default
  | .forallE _ t b _ => .forallE .anonymous (kernelExpr t) (kernelExpr b) .default
  | .letE _ t v b _ => .letE .anonymous (kernelExpr t) (kernelExpr v) (kernelExpr b) false
  | .proj s i e => .proj s i (kernelExpr e)
  | e => e

/-- A declaration in the kernel's view: every expression through `kernelExpr`, every other field
kept, so the derived equality compares exactly the fields theorems.lean's canonical form renders. -/
def kernelView : ConstantInfo → ConstantInfo
  | .axiomInfo v => .axiomInfo { v with type := kernelExpr v.type }
  | .defnInfo v => .defnInfo { v with type := kernelExpr v.type, value := kernelExpr v.value }
  | .thmInfo v => .thmInfo { v with type := kernelExpr v.type, value := kernelExpr v.value }
  | .opaqueInfo v => .opaqueInfo { v with type := kernelExpr v.type, value := kernelExpr v.value }
  | .quotInfo v => .quotInfo { v with type := kernelExpr v.type }
  | .inductInfo v => .inductInfo { v with type := kernelExpr v.type }
  | .ctorInfo v => .ctorInfo { v with type := kernelExpr v.type }
  | .recInfo v => .recInfo { v with
      type := kernelExpr v.type, rules := v.rules.map fun r => { r with rhs := kernelExpr r.rhs } }

/-- The declarations module `m` contributes to `env`. -/
def moduleDecls (env : Environment) (m : Name) : IO (Array (Name × ConstantInfo)) := do
  let some idx := env.getModuleIdx? m | throw (IO.userError s!"{m} is not in the environment")
  return (env.constants.map₁.toArray.filter fun (n, _) => env.getModuleIdxFor? n == some idx)

def main (args : List String) : IO UInt32 := do
  let [recordPath] := args
    | IO.eprintln "usage: lake env lean --run scripts/proofs/final_roots.lean RECORD"; return 2
  let tally ← IO.mkRef ({} : Tally)
  let root ← IO.currentDir
  let tmp ← IO.FS.createTempDir
  try
    -- Required tools, from the rootcheck shell.
    let lean4lean ← requireEnv "CONCRETE_LEAN4LEAN"
    let conleche ← requireEnv "CONCRETE_CONLECHE"
    let nanoda ← requireEnv "CONCRETE_NANODA"
    let bwrap ← requireEnv "COMPARATOR_BWRAP"
    discard <| requireEnv "CONCRETE_GNU_TIME"
    unless ← System.FilePath.pathExists bwrap do throw (IO.userError s!"no sandbox at {bwrap}")
    -- The record names one commit, so the checkout must be exactly that commit.
    let sha ← capture "git" #["rev-parse", "HEAD"]
    let dirty ← capture "git" #["status", "--porcelain", "--untracked-files=no"]
    unless dirty.isEmpty do
      throw (IO.userError s!"the checkout differs from {sha}; commit before recording:\n{dirty}")
    let arch ← capture "uname" #["-sm"]
    let leanVersion ← capture "lean" #["--version"]
    let lakeVersion ← capture "lake" #["--version"]
    let rev (dir : String) : IO String := return (← IO.FS.readFile (dir ++ "/rev")).trimAscii.toString
    IO.println s!"=== final roots at {sha} on {arch} ==="
    let build ← IO.Process.output { cmd := "lake", args := #["build", "Concrete.FinalRoots"] }
    unless build.exitCode == 0 do
      throw (IO.userError s!"lake build Concrete.FinalRoots failed: {lastLines build.stdout 10}")
    let leanPath := (← IO.getEnv "LEAN_PATH").getD ""
    let childEnv : Array (String × Option String) := #[("LEAN_PATH", some s!"{leanPath}:{tmp}")]
    initSearchPath (← findSysroot) [tmp]
    let roots := expectedRoots
    let rootNames := roots.map (·.name)

    IO.println "=== R: roots ==="
    let env ← importModules #[{ module := `Concrete.FinalRoots }] {}
    let declared ← moduleDecls env `Concrete.FinalRoots
    for r in roots do
      match declared.find? (·.1 == r.name) with
      | some (_, .thmInfo v) =>
        if v.levelParams.isEmpty && v.type == .const r.statement [] && v.value.eta == .const r.proof [] then
          ok tally s!"{r.name} : {r.statement} := {r.proof}"
        else no tally s!"{r.name} is not exactly `{r.statement} := {r.proof}`"
      | _ => no tally s!"Concrete.FinalRoots does not declare the theorem {r.name}"
    let extra := declared.filter fun (n, _) => !rootNames.contains n
    if extra.isEmpty then ok tally s!"Concrete.FinalRoots declares only the {roots.length} catalog roots"
    else no tally s!"Concrete.FinalRoots declares more than the roots: {extra.map (·.1)}"
    -- The reference: the trusted side of the comparator, elaborated here.
    let elaborate (name : String) : IO Bool := do
      let olean := (tmp / s!"{name}.olean").toString
      let out ← IO.Process.output
        { cmd := "lean", env := childEnv, args := #["-o", olean, s!"scripts/proofs/final_roots/{name}.lean"] }
      unless out.exitCode == 0 do no tally s!"{name}.lean does not elaborate: {lastLines (out.stdout ++ out.stderr)}"
      return out.exitCode == 0
    let targets := (rootNames ++ standardAxioms ++ comparatorTargets).toArray.map toString
    let exportModule (module : String) (path : System.FilePath) : IO Run := do
      let h ← IO.FS.Handle.mk path .write
      let out ← IO.Process.output { cmd := "leanexport", args := #[module, "--"] ++ targets, env := childEnv }
      h.putStr out.stdout
      return { code := out.exitCode, out := out.stderr, seconds := "", rssKiB := "" }
    let refPath := tmp / "reference.ndjson"
    if ← elaborate "Reference" then
      let refEnv ← importModules #[{ module := `Reference }] {}
      let refRoots := (← moduleDecls refEnv `Reference).filterMap fun (n, ci) =>
        if ci.isTheorem then some n else none
      if refRoots.qsort Name.lt == (rootNames.toArray.qsort Name.lt) then
        ok tally s!"the reference states exactly the roots {rootNames}"
      else no tally s!"the reference states {refRoots}, the roots are {rootNames}"
      let r ← exportModule "Reference" refPath
      unless r.code == 0 && r.out.isEmpty do no tally s!"leanexport Reference: {r.code} {lastLines r.out}"

    IO.println "=== E: export ==="
    let rootsPath := tmp / "roots.ndjson"
    let ex ← exportModule "Concrete.FinalRoots" rootsPath
    if ex.code == 0 && ex.out.isEmpty then ok tally s!"leanexport wrote the roots' closure ({(← rootsPath.metadata).byteSize} bytes)"
    else no tally s!"leanexport Concrete.FinalRoots: {ex.code} {lastLines ex.out}"
    let stream ← LeanExport.parseStream (.ofHandle (← IO.FS.Handle.mk rootsPath .read))
    let missing := rootNames.filter fun n => !(stream.constMap[n]?.any (·.isTheorem))
    if missing.isEmpty then ok tally "every root is a theorem of the stream" else no tally s!"roots missing from the stream: {missing}"
    let axioms := stream.constMap.toArray.filterMap fun (n, ci) => if ci matches .axiomInfo _ then some n else none
    if axioms.all standardAxioms.contains then ok tally s!"the stream declares only standard axioms ({axioms})"
    else no tally s!"the stream declares non-standard axioms: {axioms.filter (!standardAxioms.contains ·)}"
    let differ := stream.constMap.toArray.filter fun (n, ci) =>
      (env.find? n).map kernelView != some (kernelView ci)
    if differ.isEmpty then ok tally s!"all {stream.constMap.size} declarations of the stream equal Lean's own, in the kernel's view"
    else no tally s!"{differ.size} declarations differ from Lean's, first {differ.toList.take 3 |>.map (·.1)}"

    let record ← IO.mkRef (#[] : Array String)
    let row (checker version form : String) (r : Run) (verdict : String) : IO Unit :=
      record.modify (·.push s!"{sha}\t{arch}\t{checker}\t{version}\t{form}\t{r.seconds}\t{r.rssKiB}\t{verdict}")
    -- nanoda reads its configuration from a file.
    let nanodaRun (stream : System.FilePath) : IO Run := do
      let cfg := tmp / "nanoda.json"
      IO.FS.writeFile cfg (Json.compress <| Json.mkObj [
        ("export_file_path", toJson stream.toString),
        ("permitted_axioms", toJson (standardAxioms.map toString)),
        ("unpermitted_axiom_hard_error", true), ("nat_extension", true), ("string_extension", true),
        ("num_threads", (4 : Nat)), ("print_axioms", false), ("print_success_message", true)])
      timed tmp (nanoda ++ "/bin/nanoda_bin") #[cfg.toString]
    let conlecheRun (stream : System.FilePath) : IO Run :=
      timed tmp (conleche ++ "/bin/con-leche") #["--verified", "--jobs=1", stream.toString]
    let cfg := tmp / "comparator.json"
    IO.FS.writeFile cfg (Json.compress <| Json.mkObj [
      ("challenge_module", "Reference"), ("solution_module", "Concrete.FinalRoots"),
      ("theorem_names", toJson (rootNames.map toString)),
      ("permitted_axioms", toJson (standardAxioms.map toString))])
    let comparator (solution : Option System.FilePath) : IO Run :=
      timed tmp "lake" (#["comparator", s!"--config={cfg}", s!"--challenge-from-export={refPath}"] ++
        (solution.map (fun s => #[s!"--solution-from-export={s}"]) |>.getD #[]))
        (env := #[("COMPARATOR_BWRAP", some bwrap)]) (cwd := root)
    let has (r : Run) (s : String) : Bool := (r.out.splitOn s).length > 1

    IO.println "=== L, 4: the .olean closure ==="
    let lc ← timed tmp "leanchecker" #["--fresh", "Concrete.FinalRoots"] childEnv
    let lcOk := lc.code == 0 && !has lc "found a problem"
    row "leanchecker" leanVersion "olean --fresh" lc (if lcOk then "accepted" else "REFUSED")
    if lcOk then ok tally s!"leanchecker --fresh accepts Concrete.FinalRoots ({lc.seconds}s, {lc.rssKiB} KiB)"
    else no tally s!"leanchecker --fresh: {lc.code} {lastLines lc.out}"
    let l4 ← timed tmp (lean4lean ++ "/bin/lean4lean") #["--fresh", "Concrete.FinalRoots"] childEnv
    let l4Checked := (l4.out.splitOn "\n").find? (·.startsWith "checked ") |>.getD ""
    let l4Ok := l4.code == 0 && !l4Checked.isEmpty && !has l4 "found a problem"
    row "lean4lean" s!"digama0/lean4lean {← rev lean4lean}" "olean --fresh" l4 (if l4Ok then l4Checked else "REFUSED")
    if l4Ok then ok tally s!"lean4lean --fresh accepts Concrete.FinalRoots ({l4Checked}, {l4.seconds}s, {l4.rssKiB} KiB)"
    else no tally s!"lean4lean --fresh: {l4.code} {lastLines l4.out}"

    IO.println "=== C, K: the stream ==="
    let c ← conlecheRun rootsPath
    let cLine := (c.out.splitOn "\n").find? (·.startsWith "con-leche: accepted ") |>.getD ""
    let cOk := c.code == 0 && cLine.endsWith " declarations (--verified)"
    row "con-leche" s!"leanprover/con-leche {← rev conleche}" "ndjson --verified --jobs=1" c (if cOk then cLine else "REFUSED")
    if cOk then ok tally s!"{cLine} ({c.seconds}s, {c.rssKiB} KiB)" else no tally s!"con-leche: {c.code} {lastLines c.out}"
    let k ← nanodaRun rootsPath
    let kLine := (k.out.splitOn "\n").find? (·.startsWith "Checked ") |>.getD ""
    let kOk := k.code == 0 && kLine.endsWith " declarations with no errors"
    row "nanoda" s!"ammkrn/nanoda_lib {← rev nanoda}" "ndjson" k (if kOk then kLine else "REFUSED")
    if kOk then ok tally s!"nanoda: {kLine} ({k.seconds}s, {k.rssKiB} KiB)" else no tally s!"nanoda: {k.code} {lastLines k.out}"

    IO.println "=== P: comparator, sandboxed ==="
    let p ← comparator none
    let pOk := p.code == 0 && has p "Your solution is okay!" && !has p "Sandbox disabled"
    row "comparator" s!"lake comparator ({lakeVersion})" "olean, built in bwrap" p (if pOk then "accepted" else "REFUSED")
    if pOk then ok tally s!"lake comparator accepts the roots against the reference, sandboxed ({p.seconds}s, {p.rssKiB} KiB)"
    else no tally s!"lake comparator (sandboxed): {p.code} {lastLines p.out 5}"

    IO.println "=== T, X, W, A: controls ==="
    let t ← comparator rootsPath
    -- The comparator's control verdicts count only if the same route accepts the honest stream:
    -- a sandbox that cannot start also makes its kernel step "reject" (exit 1).
    let tOk := t.code == 0 && has t "Your solution is okay!"
    if tOk then ok tally "T: the comparator accepts the honest stream given as an export"
    else no tally s!"T: the comparator on the honest stream: {t.code} {lastLines t.out}"
    let refuses (label : String) (r : Run) (code : Option UInt32) (reason : String) : IO Unit :=
      if label.endsWith "comparator" && !tOk then
        no tally s!"{label}: not judged, the comparator does not accept the honest stream (T)"
      else if r.code != 0 && code.all (· == r.code) && has r reason then ok tally s!"{label}: refused ({reason})"
      else no tally s!"{label}: expected a refusal with '{reason}', got {r.code}: {lastLines r.out}"
    let root0 := rootNames.head!
    if ← elaborate "CorruptedProof" then
      let x := tmp / "corrupted.ndjson"
      discard <| exportModule "CorruptedProof" x
      refuses "X leanchecker" (← timed tmp "leanchecker" #["--fresh", "CorruptedProof"] childEnv) none
        s!"declaration type mismatch, '{root0}'"
      refuses "X lean4lean" (← timed tmp (lean4lean ++ "/bin/lean4lean") #["--fresh", "CorruptedProof"] childEnv) none
        s!"at {root0}: (kernel) declaration type mismatch"
      refuses "X con-leche" (← conlecheRun x) (some 1) s!"type mismatch in theorem {root0} "
      refuses "X nanoda" (← nanodaRun x) none "assertion failed: self.def_eq"
      refuses "X comparator" (← comparator x) (some 1) "Lean default kernel rejected the solution"
    if ← elaborate "WeakenedStatement" then
      let w := tmp / "weakened.ndjson"
      discard <| exportModule "WeakenedStatement" w
      refuses "W comparator" (← comparator w) (some 1) s!"Challenge and solution theorem statement do not match: '{root0}'"
    if ← elaborate "NonstandardAxiom" then
      let a := tmp / "axiom.ndjson"
      discard <| exportModule "NonstandardAxiom" a
      refuses "A comparator" (← comparator a) (some 1) "Illegal axiom detected: 'Concrete.FinalRootsControl.assumed'"
      refuses "A nanoda" (← nanodaRun a) none "unpermitted axiom \"Concrete.FinalRootsControl.assumed\""
      refuses "A con-leche (declines)" (← conlecheRun a) (some 2) "non-standard axiom (Concrete.FinalRootsControl.assumed)"

    let header := "sha\tarch\tchecker\tversion\tform\tseconds\tpeak_rss_kib\tverdict"
    let text := "\n".intercalate (header :: (← record.get).toList) ++ "\n"
    IO.FS.writeFile recordPath text
    IO.println s!"=== record ({recordPath}) ===\n{text}"
    let t ← tally.get
    IO.println s!"PROOF-FINAL-ROOTS: PASS={t.pass} FAIL={t.fail}"
    return if t.fail == 0 then 0 else 1
  catch e =>
    IO.eprintln s!"error: PROOF-FINAL-ROOTS could not run: {e}"
    return 2
  finally
    IO.FS.removeDirAll tmp
